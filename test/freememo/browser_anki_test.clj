(ns freememo.browser-anki-test
  "The Anki reconcile for a browser, through the routes: who can ask, the lease, the
   plan, what the page gets to write, and what the server keeps after it. The page
   and Anki are the test itself: it sends the digests that a page would read.

   Needs PostgreSQL with the server schema on `db/ds`. Each test that reads it skips
   when it is down."
  (:require [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [freememo.activity :as activity]
            [freememo.anki-digest :as digest]
            [freememo.anki-lease :as lease]
            [freememo.anki-reconcile-server :as recon]
            [freememo.anki-sync-helpers :as helpers]
            [freememo.api :as api]
            [freememo.browser-anki :as browser-anki]
            [freememo.db :as db]
            [freememo.settings :as settings]
            [freememo.undo :as undo]
            [freememo.user-state :as us]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs])
  (:import (java.io ByteArrayInputStream)))

(def ^:private opts {:builder-fn rs/as-unqualified-lower-maps})
(defn- db-up? [] (try (jdbc/execute-one! db/ds ["SELECT freememo_sync_peer()"]) true (catch Exception _ false)))
(defn- one [sql & params] (jdbc/execute-one! db/ds (into [sql] params) opts))

(defn- call [user-id method path & [body]]
  (let [[uri query] (str/split path #"\?")
        response (api/api-routes
                   {:request-method method :uri (str "/api/web/anki/" uri) :query-string query
                    :session (when user-id {:user-id user-id})
                    :headers {"content-type" "application/json"}
                    :body (some-> body json/generate-string (.getBytes "UTF-8") ByteArrayInputStream.)})]
    [(:status response) (json/parse-string (:body response))]))
(defn- ask [user-id & request] (let [[status body] (apply call user-id request)] (is (= 200 status) (pr-str request)) body))

(defn- account! []
  (let [user (:id (one "INSERT INTO users (username) VALUES (?) RETURNING id" (str "browser-anki-" (System/nanoTime))))]
    (settings/save-anki-sync-settings user {:deck "Cells" :allow-dupes false})
    user))
(defn- topic! [user title] (:id (one "INSERT INTO topics (user_id, title) VALUES (?, ?) RETURNING id" user title)))
(defn- card! [topic kind values]
  (first (db/insert-flashcards! [(merge {:topic_id topic :root_topic_id topic :kind kind} values)])))

(defn- fields
  "What Anki gives for the fields `m`, a map or pairs of a name and a text."
  [m]
  (into {} (map-indexed (fn [i [k v]] [k {:value v :order i}])) m))
(defn- digest-in-anki [kind m] (digest/anki-digest (update-keys (fields m) keyword) kind))

(defmacro ^:private with-account [[user] & body]
  `(when (db-up?)
     (let [~user (account!)]
       (try ~@body
         (finally
           (reset! (us/get-atom ~user :anki-run) {})
           (one "DELETE FROM topics WHERE user_id = ?" ~user)
           (one "DELETE FROM users WHERE id = ?" ~user))))))

(deftest each-route-needs-an-account
  (doseq [[method path] [[:get "unsynced"] [:get "settings?topic=1"] [:post "settings"] [:post "claim"] [:post "renew"] [:post "release"]
                         [:post "targets"] [:post "plan"] [:post "write"] [:post "record"] [:post "pull"] [:post "deleted"] [:post "finish"]
                         [:get "conflicts"] [:post "conflicts"]]]
    (is (= [401 {"error" "unauthorized"}] (call nil method path {})) path)))

(deftest one-run-at-a-time-holds-the-lease
  (with-account [user]
    (let [run (get (ask user :post "claim" {}) "run")]
      (is (string? run))
      (is (= {"busy" true} (ask user :post "claim" {})) "a second run of the account is refused")
      (is (true? (get (ask user :get "unsynced") "busy")))
      (is (= {"verdict" "continue"} (ask user :post "renew" {:run run})))
      (is (= {"verdict" "not-owner"} (ask user :post "renew" {:run "another"})))
      (lease/request-cancel! user run)
      (is (= {"verdict" "cancel"} (ask user :post "renew" {:run run})) "a cancel in the Electric app reaches the page")
      (is (= {"released" true "line" "Sync cancelled. 0 of 3 cards sent to Anki."}
            (ask user :post "release" {:run run :end "cancelled" :written 0 :planned 3})))
      (is (false? (lease/busy? user)))
      (is (= {"released" false "line" nil} (ask user :post "release" {:run run :end "error" :error "x"}))
        "a run that lost its lease ends no other one"))))

(deftest a-run-that-lost-its-lease-gets-no-plan-and-no-notes
  (with-account [user]
    (doseq [[path body] [["targets" {}] ["plan" {:digests {} :absent []}] ["write" {:cards []}] ["pull" {:pulls []}]
                         ["finish" {:backfill [] :conflicts [] :gone []}]]]
      (is (= {"verdict" "not-owner"} (ask user :post path (assoc body :run "old"))) path))))

(deftest a-new-card-goes-to-anki-and-reads-synced
  (with-account [user]
    (let [topic (topic! user "Cells")
          basic (card! topic "basic" {:question "<p>What is <b>DNA</b>?</p>" :answer "<p>\\(x^2\\)</p>"})
          cloze (card! topic "cloze" {:cloze "The {{c1::cell}}"})
          _ (settings/save-anki-tags-for-topic! user topic true ["biology"])
          run (get (ask user :post "claim" {}) "run")]
      (is (= #{basic cloze} (set (get (ask user :get "unsynced") "cards"))))
      (is (= [] (get (ask user :post "targets" {:run run}) "notes")))
      (let [plan (ask user :post "plan" {:run run :digests {} :absent []})]
        (is (= ["continue" false #{basic cloze}] [(plan "verdict") (plan "aborted") (set (plan "write"))])))
      (is (= {:phase "writing" :done 0 :total 2} (select-keys (lease/current user) [:phase :done :total])))
      (let [{:strs [notes models localDigests]} (ask user :post "write" {:run run :cards [basic cloze]})
            by-card (into {} (map (juxt #(get % "card") identity)) notes)
            add (get-in by-card [basic "add"])]
        (is (= #{"FreeMemo Basic" "FreeMemo Cloze"} (set (map #(get % "name") models))))
        (is (every? #(str/includes? (get % "css") ".card") models))
        (is (= ["Cells" "FreeMemo Basic" ["biology"] {"allowDuplicate" false "duplicateScope" "deck"}]
              ((juxt #(get % "deckName") #(get % "modelName") #(get % "tags") #(get % "options")) add)))
        (is (str/includes? (get-in add ["fields" "Back"]) "<anki-mathjax>x^2</anki-mathjax>"))
        (is (= "cloze" (get-in by-card [cloze "kind"])))
        (is (= {"verdict" "continue"}
              (ask user :post "record"
                {:run run :local localDigests :done 2 :total 2
                 :notes [{:card basic :note 7001 :digest (digest-in-anki "basic" {"Front" "a" "Back" "b"}) :mod 5}
                         {:card cloze :note 7002 :digest (digest-in-anki "cloze" {"Text" "c"}) :mod 5}]}))))
      (is (= [] (get (ask user :get "unsynced") "cards")))
      (let [finish (ask user :post "finish" {:run run :backfill [] :conflicts [] :gone []})]
        (is (= [true 0] [(finish "success") (get-in finish ["counts" "conflicts"])])))
      (is (= {"released" true "line" "2 sent to Anki."}
            (ask user :post "release" {:run run :end "done" :written 2 :planned 2 :counts {:pulls 0 :conflicts 0}}))))))

(deftest the-notes-of-a-batch-are-kept-after-the-lease-is-lost
  (with-account [user]
    (let [topic (topic! user "Cells")
          card (card! topic "basic" {:question "q" :answer "a"})]
      (is (= {"verdict" "not-owner"}
            (ask user :post "record" {:run "old" :local {} :done 1 :total 1 :notes [{:card card :note 7100 :digest "d" :mod 1}]})))
      (is (= 7100 (:anki_note_id (one "SELECT anki_note_id FROM flashcards WHERE id = ?" card)))
        "the note is in Anki, so without its id the next run makes a second one"))))

(deftest a-note-that-nobody-could-read-back-keeps-its-id
  (with-account [user]
    (let [topic (topic! user "Cells")
          card (card! topic "basic" {:question "q" :answer "a"})
          {:strs [run]} (ask user :post "claim" {})
          {:strs [localDigests]} (ask user :post "write" {:run run :cards [card]})]
      (is (= {"verdict" "continue"}
            (ask user :post "record" {:run run :local localDigests :done 1 :total 1 :notes [{:card card :note 7150 :digest nil :mod nil}]})))
      (is (= [card] (get (ask user :get "unsynced") "cards")) "nobody saw what Anki has, so the card is not synced")
      (let [plan (ask user :post "plan" {:run run :digests {7150 (digest-in-anki "basic" {"Front" "q" "Back" "a"})} :absent []})]
        (is (= [[] [{"card" card "note" 7150}]] [(plan "write") (plan "backfill")])
          "the next run reads the note, and it makes no second one")))))

(defn- pushed!
  "A basic card that is in Anki as note `note`, with equal sides."
  [topic note front back]
  (let [id (card! topic "basic" {:question front :answer back})
        user (:user_id (one "SELECT user_id FROM topics WHERE id = ?" topic))]
    (db/set-anki-note-ids user [[id note]])
    (db/set-card-baselines! user
      [{:card-id id :anki-digest (digest-in-anki "basic" {"Front" front "Back" back})
        :local-digest (digest/local-digest (first (db/get-cards-for-reconcile user [id])))}]
      {:restamp-current? true})
    id))

(deftest an-edit-in-anki-comes-back-and-a-deleted-card-takes-its-note
  (with-account [user]
    (let [topic (topic! user "Cells")
          edited (pushed! topic 7201 "<p>Q1</p>" "<p>A1</p>")
          deleted (pushed! topic 7202 "<p>Q2</p>" "<p>A2</p>")
          changed {"Front" "<p>Q1</p>" "Back" "<p>New in <i>Anki</i></p>"}
          _ (db/delete-user-flashcards! user [deleted])
          run (get (ask user :post "claim" {}) "run")
          {:strs [notes recipe]} (ask user :post "targets" {:run run})]
      (is (= #{[7201 "basic"] [7202 nil]} (set notes)))
      (is (= [["Front" "Back"] "basic"] [(get-in recipe ["fields" "basic"]) (get-in recipe ["kinds" "FreeMemo Basic"])]))
      (let [digests {7201 (digest-in-anki "basic" changed) 7202 (digest-in-anki "basic" {"Front" "<p>Q2</p>" "Back" "<p>A2</p>"})}
            {:strs [pull delete write]} (ask user :post "plan" {:run run :digests digests :absent []})]
        (is (= [[7202] [] [[edited 7201 "basic"]]] [delete write (mapv (juxt #(get % "card") #(get % "note") #(get % "kind")) pull)]))
        (is (= {"count" 1 "conflicts" []}
              (ask user :post "pull" {:run run :pulls [(assoc (first pull) "digest" (digests 7201) "fields" (fields changed))]})))
        (is (= "<p>New in <i>Anki</i></p>" (:answer (one "SELECT answer FROM flashcards WHERE id = ?" edited))))
        (is (= {"count" 1} (ask user :post "deleted" {:run run :notes delete})))
        (is (= [] (db/list-anki-tombstones user)))))))

(deftest a-pull-takes-the-first-fields-of-a-note-type-that-the-person-made-longer
  (with-account [user]
    (let [card (pushed! (topic! user "Cells") 7251 "<p>Q</p>" "<p>A</p>")
          run (get (ask user :post "claim" {}) "run")
          changed [["Front" "<p>Q</p>"] ["Back" "<p>New</p>"] ["Links" ""] ["Remarks" "of the person"] ["Hint" ""]
                   ["Example" ""] ["Image" ""] ["Audio" ""] ["Source" ""]]
          digest (digest-in-anki "basic" (into {} changed))
          {:strs [pull]} (ask user :post "plan" {:run run :digests {7251 digest} :absent []})]
      (ask user :post "pull" {:run run :pulls [(assoc (first pull) "digest" digest "fields" (fields changed))]})
      (is (= {:question "<p>Q</p>" :answer "<p>New</p>"} (one "SELECT question, answer FROM flashcards WHERE id = ?" card))
        "a map with more than 8 entries has no order of its own"))))

(deftest a-conflict-waits-for-the-choice-of-the-person
  (with-account [user]
    (let [topic (topic! user "Cells")
          card (pushed! topic 7301 "<p>Q</p>" "<p>A</p>")
          _ (db/update-flashcard! user card {:question "<p>Q here</p>"})
          there (digest-in-anki "basic" {"Front" "<p>Q there</p>" "Back" "<p>A</p>"})
          run (get (ask user :post "claim" {}) "run")
          plan (ask user :post "plan" {:run run :digests {7301 there} :absent []})]
      (is (= [[card] []] [(plan "conflicts") (plan "write")]))
      (ask user :post "finish" {:run run :backfill [] :conflicts [card] :gone []})
      (is (= {"released" true "line" "already in sync. 1 card needs a decision in Anki Sync."}
            (ask user :post "release" {:run run :end "done" :counts {:conflicts 1}})))
      (is (= [{"card" card "note" 7301 "kind" "basic"}] (get (ask user :get "conflicts") "conflicts")))
      (is (= {"count" 1} (ask user :post "conflicts" {:side "freememo" :cards [card] :digests {7301 there}})))
      (is (= [] (get (ask user :get "conflicts") "conflicts")))
      (is (= [card] (get (ask user :get "unsynced") "cards")) "the text of FreeMemo is not in Anki yet")
      (let [run (get (ask user :post "claim" {}) "run")]
        (is (= [card] (get (ask user :post "plan" {:run run :digests {7301 there} :absent []}) "write"))
          "the next run sends the text of FreeMemo")))))

(defn- run-without!
  "A whole run in which Anki does not have the notes `gone`. `digests` has the others. Returns the
   plan, the closing line and what waits for an answer."
  [user gone digests]
  (let [run (get (ask user :post "claim" {}) "run")
        plan (ask user :post "plan" {:run run :digests digests :absent gone})
        {:strs [counts]} (ask user :post "finish" {:run run :backfill [] :conflicts (plan "conflicts") :gone (plan "gone") :missing (plan "missing")})]
    {:plan plan
     :line (get (ask user :post "release" {:run run :end "done" :counts counts}) "line")
     :waits (mapv (juxt #(get % "card") #(get % "text")) (get (ask user :get "missing") "cards"))}))

(deftest a-card-that-was-deleted-in-anki-waits-for-the-answer-of-the-person
  (with-account [user]
    (let [topic (topic! user "Cells")
          [a b c] (map (fn [n] (pushed! topic (+ 7500 n) (str "<p>Q" n "</p>") "<p>A</p>")) [1 2 3])
          here {7502 (digest-in-anki "basic" {"Front" "<p>Q2</p>" "Back" "<p>A</p>"}) 7503 (digest-in-anki "basic" {"Front" "<p>Q3</p>" "Back" "<p>A</p>"})}
          {:keys [plan line waits]} (run-without! user [7501] here)]
      (is (= [[a] [] []] [(plan "missing") (plan "write") (plan "conflicts")]))
      (is (= "already in sync. 1 card was deleted in Anki and needs your answer in Anki Sync." line))
      (is (= [[a "Q1"]] waits))
      (is (= [a] (get (ask user :get "unsynced") "missing")))
      (is (some? (one "SELECT 1 FROM flashcards WHERE id = ?" a)) "no run deletes a card")
      (testing "the question stays, and a run that does not know about it does not take it away"
        (is (= [[a "Q1"]] (:waits (run-without! user [7501] here))))
        (let [run (get (ask user :post "claim" {}) "run")]
          (ask user :post "finish" {:run run :backfill [] :conflicts [] :gone []})
          (ask user :post "release" {:run run :end "done" :counts {}}))
        (is (= 1 (count (get (ask user :get "missing") "cards")))))
      (testing "keep: the next run makes a new note"
        (is (= {"count" 1} (ask user :post "missing" {:side "keep" :cards [a]})))
        (is (= [[] [a]] [(get (ask user :get "missing") "cards") (get (ask user :get "unsynced") "cards")]))
        (is (= [a] (get-in (run-without! user [] here) [:plan "write"]))))
      (testing "delete: only the cards that wait, and an undo brings them back with no note"
        (is (= [[b "Q2"]] (:waits (run-without! user [7502] (dissoc here 7502)))))
        (is (= {"count" 1} (ask user :post "missing" {:side "delete" :cards [b c]})))
        (is (= [nil {:anki_note_id 7503}] (mapv #(one "SELECT anki_note_id FROM flashcards WHERE id = ?" %) [b c])))
        (is (= {"count" 0} (ask user :post "missing" {:side "delete" :cards [b]})))
        (is (= [] (get (ask user :get "missing") "cards")))
        (undo/undo-entry! user (:id (first (db/get-undo-entries user))))
        (is (= {:anki_note_id nil :local_baseline_digest nil} (one "SELECT anki_note_id, local_baseline_digest FROM flashcards WHERE id = ?" b)))))))

(deftest a-card-with-an-edit-is-not-one-that-waits
  (with-account [user]
    (let [topic (topic! user "Cells")
          card (pushed! topic 7601 "<p>Q</p>" "<p>A</p>")
          {:keys [waits]} (run-without! user [7601] {})]
      (is (= [[card "Q"]] waits))
      (db/update-flashcard! user card {:answer "<p>New</p>"})
      (is (= [] (get (ask user :get "missing") "cards")) "a delete would lose the edit")
      (is (= {"count" 0} (ask user :post "missing" {:side "delete" :cards [card]})))
      (is (= [card] (get-in (run-without! user [7601] {}) [:plan "conflicts"]))))))

(deftest the-cards-of-one-image-wait-together
  (with-account [user]
    (let [topic (topic! user "Cells")
          group (:id (one "WITH image AS (INSERT INTO media (user_id, kind, bytes, mime_type, sha256, byte_size) VALUES (?, 'image', '\\x00', 'image/png', repeat('0', 64), 1) RETURNING id)
                            INSERT INTO occlusion_groups (anki_key, image_media_id, mode, geometry) SELECT 'k', id, 'hide-all', '[]' FROM image RETURNING id" user))
          [a b] (map (fn [n] (let [card (pushed! topic (+ 7700 n) (str "Q" n) "A")]
                               (one "UPDATE flashcards SET occlusion_group_id = ?, mask_ordinal = ? WHERE id = ?" group n card)
                               card)) [1 2])
          set-missing (fn [& cards] (recon/set-missing-notes! user cards nil))]
      (is (= {:success true :count 0} (set-missing a)) "the undo of a delete brings an image back as a whole")
      (is (= {:success true :count 2} (set-missing a b)))
      (is (= {"count" 2} (ask user :post "missing" {:side "keep" :cards [a]}))))))

(deftest a-run-of-a-branch-changes-no-question-of-another-branch
  (with-account [user]
    (let [[one-topic other] (map #(topic! user %) ["Cells" "Organs"])
          [a b] (map (fn [topic n] (pushed! topic n "<p>Q</p>" "<p>A</p>")) [one-topic other] [7801 7802])
          waits (fn [] (set (map #(get % "card") (get (ask user :get "missing") "cards"))))]
      (recon/set-missing-notes! user [a b] nil)
      (is (= #{a b} (waits)))
      (is (= {:success true :count 0} (recon/set-missing-notes! user [] one-topic)))
      (is (= #{b} (waits))))))

(deftest a-wrong-anki-profile-stops-the-run
  (with-account [user]
    (let [topic (topic! user "Cells")
          _ (doseq [i (range 4)] (pushed! topic (+ 7400 i) (str "Q" i) "A"))
          run (get (ask user :post "claim" {}) "run")]
      (is (= {"verdict" "continue" "aborted" true}
            (ask user :post "plan" {:run run :digests {} :absent [7400 7401 7402 7403]}))))))

(deftest a-batch-with-no-deck-names-the-document
  (with-account [user]
    (one "DELETE FROM settings WHERE user_id = ?" user)
    (let [topic (topic! user "Cells")
          card (card! topic "basic" {:question "q" :answer "a"})
          run (get (ask user :post "claim" {}) "run")]
      (is (re-find #"No Anki deck is set for \"Cells\"" (get (ask user :post "write" {:run run :cards [card]}) "error"))))))

(deftest an-image-goes-to-anki-with-the-end-of-its-type
  (with-account [user]
    (let [image (:id (one "INSERT INTO media (user_id, kind, sha256, mime_type, byte_size, bytes)
                           VALUES (?, 'image', ?, 'image/png', 1, '\\x00') RETURNING id" user (format "%064x" (System/nanoTime))))
          card (card! (topic! user "Cells") "basic" {:question (str "<img src=\"/api/media/" image "\">") :answer "a"})
          run (get (ask user :post "claim" {}) "run")
          {:strs [files notes]} (ask user :post "write" {:run run :cards [card]})]
      (is (= {(str image) (str image ".png")} files))
      (is (str/includes? (get-in notes [0 "add" "fields" "Front"]) (str "src=\"" image ".png\""))))))

(deftest a-run-that-ends-badly-tells-the-electric-app-too
  (with-account [user]
    (let [calls (atom [])]
      (with-redefs [activity/record-failure! (fn [id failure] (swap! calls conj [id (:error failure)]) 1)]
        (let [run (get (ask user :post "claim" {}) "run")]
          (is (nil? (get (ask user :post "release" {:run run :end "error" :error "Could not read Anki: no answer" :refused 2}) "line")))))
      (is (= [[user "2 cards Anki refused. Check the cards in Anki and sync again."]] @calls))
      (is (= {"collection" "Could not read Anki: no answer"} @(us/get-atom user :anki-run-errors))))))

(deftest the-settings-of-the-dialog-are-those-of-the-electric-app
  (with-account [user]
    (let [topic (topic! user "Cells")
          page (:id (one "INSERT INTO topics (parent_id, title) VALUES (?, 'Page') RETURNING id" topic))
          at (str "settings?topic=" page)]
      (is (= {"deck" "Cells" "allowDupes" false "preset" false "header" {"on" false "text" ""} "tags" {"on" false "tags" []} "busy" false}
            (ask user :get at)))
      (is (= {"ok" true} (ask user :post "settings" {:topic page :header {:on true :text "Chapter 5"}})))
      (is (= {"ok" true} (ask user :post "settings" {:topic page :tags {:on true :tags ["a" "b c"]}})))
      (is (= {"ok" true} (ask user :post "settings" {:deck "Other" :allowDupes true})))
      (is (= {:use-header true :header-text "Chapter 5"} (settings/resolve-anki-header user topic)) "the Source Document has it")
      (is (= {"deck" "Other" "allowDupes" true "preset" false "header" {"on" true "text" "Chapter 5"} "tags" {"on" true "tags" ["a" "b c"]} "busy" false}
            (ask user :get at)))
      (testing "a document of another account"
        (let [other (account!)]
          (is (= 404 (first (call other :get at))))
          (is (= 404 (first (call other :post "settings" {:topic page :header {:on true :text "x"}}))))
          (one "DELETE FROM users WHERE id = ?" other))))))

(deftest a-request-that-no-build-sends-is-refused
  (with-account [user]
    (doseq [[path body] [["renew" {}] ["plan" {:run "r" :digests [] :absent []}] ["plan" {:run "r" :digests {"x" "y"} :absent []}]
                         ["write" {:run "r" :cards ["1"]}] ["record" {:run "r" :notes [{:card 1}] :local {} :done 1 :total 1}]
                         ["conflicts" {:side "both" :cards [1]}] ["settings" {}]]]
      (is (= [400 {"error" "bad-anki"}] (call user :post path body)) (pr-str path body)))))

(deftest the-digest-of-a-note-is-the-same-on-the-page
  ;; The page makes its own digests. This file has notes with their digests, and the
  ;; test of the page reads it too. If this fails after a change of the digest, make
  ;; the file again, and bump `digest/digest-version`.
  (let [{:strs [recipe notes]} (json/parse-string (slurp "test/fixtures/anki_digests.json"))]
    (is (= recipe (json/parse-string (json/generate-string @#'browser-anki/recipe))))
    (doseq [{:strs [name kind digest] :as note} notes]
      (is (= digest (digest-in-anki kind (get note "fields"))) name))))

(deftest each-model-has-what-the-page-needs-to-make-it
  (is (= (set (keys helpers/owned-models)) (set helpers/model-order)))
  (doseq [[kind {:keys [model-name field-names]}] helpers/owned-models]
    (is (= kind (helpers/kind-by-model model-name)))
    (is (every? (set field-names) (get helpers/migrate-carry-fields kind)) kind)))
