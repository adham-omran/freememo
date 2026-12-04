(ns freememo.assistant-attached-images-db-test
  "Attached Images against PostgreSQL (plans/assistant-enable-attaching-images.md,
   ticket 03): the send writes its image rows with the user message in one
   transaction, a refused id writes nothing, rows read in position order on
   synced ids, a fork inherits its parent's images and a retry copies them.
   The provider is the one stubbed seam, as in `assistant_chat_forks_db_test`.
   Every test skips when the database is down."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [freememo.assistant :as assistant]
            [freememo.assistant-budget :as budget]
            [freememo.assistant-images :as images]
            [freememo.credits :as credits]
            [freememo.db :as db]
            [freememo.model-context :as model-context]
            [freememo.openrouter :as openrouter]
            [freememo.settings :as settings]
            [freememo.sync-schema :as sync-schema]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]))

(defn- db-up? []
  (try (jdbc/execute-one! db/ds ["SELECT 1"]) true (catch Exception _ false)))

(def ^:private opts {:builder-fn rs/as-unqualified-maps})

(defn- create-user! []
  (:id (jdbc/execute-one! db/ds
         ["INSERT INTO users (username, email) VALUES (?, ?) RETURNING id"
          (str "attached-images-test-" (random-uuid)) (str (random-uuid) "@example.test")]
         opts)))

(defn- create-topic! [user-id]
  (:id (jdbc/execute-one! db/ds
         ["INSERT INTO topics (user_id, kind, title) VALUES (?, 'basic', ?) RETURNING id"
          user-id "Attached images test"]
         opts)))

(defn- create-media!
  "One media row of `user-id` with distinct bytes. Returns its id."
  ([user-id] (create-media! user-id "image" "image/png"))
  ([user-id kind mime-type]
   (let [bytes (.getBytes (str (random-uuid)) "UTF-8")]
     (:id (jdbc/execute-one! db/ds
            ["INSERT INTO media (user_id, kind, bytes, mime_type, sha256, byte_size)
              VALUES (?, ?, ?, ?, ?, ?) RETURNING id"
             user-id kind bytes mime-type
             (str/replace (str (random-uuid) (random-uuid)) "-" "") (alength bytes)]
            opts)))))

(defmacro ^:private with-users
  "Bind `syms` to fresh users and delete them afterwards, or skip with no DB."
  [syms & body]
  `(if-not (db-up?)
     (is true "PostgreSQL is unavailable; integration assertion skipped")
     (let [~@(mapcat (fn [s] [s `(create-user!)]) syms)]
       (try ~@body
         (finally
           (jdbc/execute! db/ds (into [(str "DELETE FROM users WHERE id IN ("
                                         (str/join "," (repeat ~(count syms) "?")) ")")]
                                  [~@syms])))))))

(defn- with-provider
  "Call `f` with the provider stubbed. The first answer request throws
   `fail-first-answer` when it is given."
  [{:keys [fail-first-answer]} f]
  (let [!failed? (atom false)]
    (with-redefs [settings/get-openrouter-api-key (fn [_] "test-key")
                  credits/check-cost-billed-balance! (fn [_] {:ok true})
                  model-context/context-length (fn [_] nil)
                  budget/budget-tokens (fn [_] nil)
                  openrouter/chat-completion-stream!
                  (fn [_ _body _ on-delta on-metadata]
                    (when (and fail-first-answer (compare-and-set! !failed? false true))
                      (throw fail-first-answer))
                    (on-delta "An answer")
                    (on-metadata {})
                    {:text "An answer" :metadata {} :headers {}})]
      (f))))

(defn- settle!
  "Wait until the chat has no active run and no preparation, or fail after 10 s."
  [user-id chat-id]
  (loop [n 0]
    (cond
      (and (nil? (db/get-active-assistant-run user-id chat-id))
        (not (contains? @@#'assistant/!preparing chat-id))) true
      (> n 400) (is false (str "chat did not settle: " chat-id))
      :else (do (Thread/sleep 25) (recur (inc n))))))

(defn- send!
  "Submit `draft` with `image-ids` in `chat-id` (nil for a new chat), and wait."
  ([user-id topic-id chat-id draft image-ids]
   (send! user-id topic-id chat-id draft image-ids nil))
  ([user-id topic-id chat-id draft image-ids fork]
   (let [result (assistant/submit-chat-input! user-id topic-id topic-id chat-id "general"
                  false draft [] (str (random-uuid)) [] fork image-ids)]
     (when-let [id (:chat-id result)] (settle! user-id id))
     result)))

(defn- user-rows
  "The user rows of `chat-id`'s transcript as [content media-ids inherited?]."
  [user-id chat-id]
  (into []
    (comp (filter #(= "user" (:assistant_messages/role %)))
      (map (juxt :assistant_messages/content :assistant_messages/image_media_ids
             (comp boolean :assistant_messages/inherited?))))
    (assistant/messages* nil user-id chat-id)))

(defn- image-row-count [user-id]
  (:n (jdbc/execute-one! db/ds
        ["SELECT count(*) AS n FROM assistant_message_images i
           JOIN media m ON m.id = i.media_id WHERE m.user_id = ?" user-id]
        opts)))

(deftest a-send-stores-its-images-with-the-user-message
  (with-users [owner]
    (let [topic-id (create-topic! owner)
          [a b c] (repeatedly 3 #(create-media! owner))]
      (with-provider {}
        (fn []
          (let [r (send! owner topic-id nil "" [c a b])
                chat (:chat-id r)]
            (is (:ok r))
            (is (= "Image" (:title (jdbc/execute-one! db/ds
                                     ["SELECT title FROM assistant_chats WHERE id = ?" chat]
                                     opts))))
            (is (= [["" [c a b] false]] (user-rows owner chat)))
            (testing "the windowed transcript carries them too"
              (let [index (assistant/transcript-index* 0 owner chat)
                    rows (vals (:rows (assistant/transcript-window* owner index
                                        (range (count (:events index))))))]
                (is (some #(= [c a b] (:assistant_messages/image_media_ids %)) rows))))
            (testing "deleting the chat removes the image rows and keeps the media"
              (jdbc/execute! db/ds ["DELETE FROM assistant_chats WHERE id = ?" chat])
              (is (zero? (image-row-count owner)))
              (is (= 3 (:n (jdbc/execute-one! db/ds
                             ["SELECT count(*) AS n FROM media WHERE user_id = ?" owner]
                             opts)))))))))))

(deftest a-refused-image-writes-nothing
  (with-users [owner other]
    (let [topic-id (create-topic! owner)
          mine (create-media! owner)
          theirs (create-media! other)
          svg (create-media! owner "image" "image/svg+xml")]
      (with-provider {}
        (fn []
          (let [chat (:chat-id (send! owner topic-id nil "First" []))
                before (count (db/get-assistant-messages chat))]
            (doseq [[label ids error] [["another user's image" [mine theirs] images/unavailable-error]
                                       ["an SVG" [svg] images/unsupported-type-error]
                                       ["five images" (repeat 5 mine) images/too-many-error]]]
              (testing label
                (is (= error (:error (send! owner topic-id chat "Q" ids))))
                (is (= before (count (db/get-assistant-messages chat))))))
            (testing "the transaction refuses an id the submit check did not see"
              (let [created (db/create-assistant-answer-run!
                              chat "Q" nil
                              {:run-uuid (str (random-uuid)) :provider-session-id "s"
                               :requested-model "m" :request-snapshot {} :source-snapshot []
                               :evidence [] :image-media-ids [mine theirs]})]
                (is (= {:created false :images-refused? true} created))
                (is (= before (count (db/get-assistant-messages chat)))
                  "no user message, no assistant message")
                (is (nil? (db/get-active-assistant-run owner chat)) "no run")
                (is (zero? (image-row-count owner)))))))))))

(deftest image-rows-read-in-position-order-on-synced-ids
  (with-users [owner]
    (let [topic-id (create-topic! owner)
          [a b] (repeatedly 2 #(create-media! owner))]
      (with-provider {}
        (fn []
          (let [chat (:chat-id (send! owner topic-id nil "Two" []))
                message (:assistant_messages/id (first (db/get-assistant-messages chat)))]
            ;; A desktop row from an id block holds position 0, a later server
            ;; row a smaller id at position 1.
            (jdbc/execute! db/ds
              ["INSERT INTO assistant_message_images (id, message_id, media_id, ord)
                VALUES (?, ?, ?, 0)" (+ sync-schema/client-id-floor 7) message a])
            (jdbc/execute! db/ds
              ["INSERT INTO assistant_message_images (message_id, media_id, ord)
                VALUES (?, ?, 1)" message b])
            (is (= {message [a b]} (db/get-assistant-message-images [message])))
            (is (= [["Two" [a b] false]] (user-rows owner chat)))))))))

(deftest a-fork-carries-the-parents-images
  (with-users [owner]
    (let [topic-id (create-topic! owner)
          [a b] (repeatedly 2 #(create-media! owner))]
      (with-provider {}
        (fn []
          (let [root (:chat-id (send! owner topic-id nil "Look" [a]))
                child (:chat-id (send! owner topic-id root "/fork And this?" [b]))]
            (is (not= root child))
            (is (= [["Look" [a] true] ["And this?" [b] false]] (user-rows owner child)))))))))

(deftest a-retry-copies-the-failed-turns-images
  (with-users [owner]
    (let [topic-id (create-topic! owner)
          [a b] (repeatedly 2 #(create-media! owner))]
      (with-provider {:fail-first-answer (ex-info "Provider down" {})}
        (fn []
          (let [chat (:chat-id (send! owner topic-id nil "Why?" [b a]))
                failed (last (db/get-assistant-runs-for-chat owner chat))]
            (is (= "failed" (:status failed)))
            (is (:ok (assistant/retry-answer-run! owner (:run_uuid failed) "retry")))
            (settle! owner chat)
            (is (= [["Why?" [b a] false] ["Why?" [b a] false]] (user-rows owner chat))
              "the new user turn has the same images, in order")))))))
