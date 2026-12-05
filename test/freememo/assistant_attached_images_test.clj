(ns freememo.assistant-attached-images-test
  "A send with Attached Images, at the server's submit entry point and in the
   transcript rows (plans/assistant-enable-attaching-images.md, ticket 03).
   Runs with the database down: every read is stubbed."
  (:require [clojure.test :refer [deftest is testing]]
            [freememo.assistant :as assistant]
            [freememo.assistant-images :as images]
            [freememo.db :as db]))

(def ^:private user 7)

(def ^:private media
  "Media rows by id: 11 to 15 are the user's PNGs, 21 another user's, 31 the
   user's SVG, 41 the user's audio."
  (merge
    (into {} (for [id (range 11 16)]
               [id {:id id :user_id user :kind "image" :mime_type "image/png"}]))
    {21 {:id 21 :user_id 99 :kind "image" :mime_type "image/png"}
     31 {:id 31 :user_id user :kind "image" :mime_type "image/svg+xml"}
     41 {:id 41 :user_id user :kind "audio" :mime_type "audio/mpeg"}}))

(defn- owned-media [user-id ids]
  (into [] (keep #(let [row (media %)] (when (= user-id (:user_id row)) row))) ids))

(defmacro ^:private with-recorded-starts
  "Run `body` with every run start replaced by a recorder. `started` names an
   atom of [kind args] vectors."
  [started & body]
  `(let [~started (atom [])]
     (with-redefs [db/attachable-media-for-user owned-media
                   assistant/ensure-and-start-answer-run!
                   (fn [& args#] (swap! ~started conj [:answer (vec args#)])
                     {:ok true :chat-id 128})
                   assistant/fork-and-start-answer!
                   (fn [& args#] (swap! ~started conj [:fork (vec args#)])
                     {:ok true :chat-id 129})
                   assistant/start-compact-run!
                   (fn [& args#] (swap! ~started conj [:compact (vec args#)]) {:ok true})]
       ~@body)))

(defn- submit [chat-id draft image-ids]
  (assistant/submit-chat-input! user 77 77 chat-id "general" false draft [] "c1"
    [] nil image-ids))

(deftest a-refused-send-starts-no-run
  (with-recorded-starts started
    (testing "five images"
      (is (= images/too-many-error (:error (submit 128 "Q" [11 12 13 14 15])))))
    (testing "an image of another user"
      (is (= images/unavailable-error (:error (submit 128 "Q" [11 21])))))
    (testing "an SVG"
      (is (= images/unsupported-type-error (:error (submit 128 "Q" [31])))))
    (testing "a media row that is not an image"
      (is (= images/unsupported-type-error (:error (submit 128 "Q" [41])))))
    (testing "/compact with images"
      (is (= images/compact-error (:error (submit 128 "/compact" [11])))))
    (testing "a blank text with no image"
      (is (:error (#'assistant/start-answer-run-in-new-chat!
                   user 77 77 "general" false "" [] "c1" nil []))))
    (is (empty? @started))))

(deftest an-accepted-send-carries-its-images-in-order
  (with-recorded-starts started
    (testing "a blank text with one image is a valid send"
      (is (:ok (submit 128 "" [11])))
      (let [[kind args] (last @started)]
        (is (= :answer kind))
        (is (= "" (nth args 6)))
        (is (= [11] (last args)))))
    (testing "four images keep their order"
      (submit 128 "Compare" [14 11 13 12])
      (is (= [14 11 13 12] (last (second (last @started))))))
    (testing "/fork <question> carries the images to the fork's first turn"
      (submit 128 "/fork What is this?" [12])
      (let [[kind args] (last @started)]
        (is (= :fork kind))
        (is (= "What is this?" (nth args 4)))
        (is (= [12] (last args)))))
    (testing "a pending fork carries them too"
      (assistant/submit-chat-input! user 77 77 128 "general" false "" [] "c2"
        [] {:message-id 5} [13])
      (let [[kind args] (last @started)]
        (is (= :fork kind))
        (is (= [13] (last args)))))))

(deftest a-first-send-with-no-text-titles-the-chat-image
  (let [titles (atom [])
        answers (atom [])]
    (with-redefs [db/attachable-media-for-user owned-media
                  assistant/start-chat! (fn [_ _ _ _ title] (swap! titles conj title) 500)
                  assistant/start-answer! (fn [answer] (swap! answers conj answer) {:ok true})
                  db/mark-assistant-chat-opened! (fn [& _] nil)]
      (is (= 500 (:chat-id (submit nil "  " [11]))))
      (is (= ["Image"] @titles))
      (is (= [11] (:image-ids (last @answers))))
      (testing "a text still titles the chat from the text"
        (submit nil "Why is the sky blue?" [11])
        (is (= "Why is the sky blue?" (last @titles)))))))

(deftest start-answer-refuses-blank-text-without-images
  (with-redefs [db/get-assistant-chat (fn [& _] {:assistant_chats/id 128})
                freememo.settings/get-openrouter-api-key (fn [_] "key")]
    (is (= "Message is empty."
          (:error (#'assistant/start-answer! {:user-id user :chat-id 128 :user-text ""}))))))

(deftest answer-parameters-carry-the-images
  (is (= [11 12] (:image-ids (#'assistant/answer-parameters
                               {:user-id user :chat-id 1 :image-ids [11 12]})))))

;; ── Transcript ─────────────────────────────────────────────────────────────

(deftest messages-carry-their-images-from-one-query
  (let [reads (atom [])
        chat {:assistant_chats/id 128}
        rows [{:assistant_messages/id 1 :assistant_messages/role "user"
               :assistant_messages/content "Q1"}
              {:assistant_messages/id 2 :assistant_messages/role "assistant"
               :assistant_messages/content "A1"}
              {:assistant_messages/id 3 :assistant_messages/role "user"
               :assistant_messages/content ""}]]
    (with-redefs [db/get-assistant-chat (fn [& _] chat)
                  db/get-assistant-messages (fn [& _] rows)
                  db/get-assistant-run-summaries-for-chat (fn [& _] [])
                  db/get-cited-assistant-evidence-for-chat (fn [& _] [])
                  db/get-assistant-checkpoints (fn [& _] [])
                  db/get-assistant-checkpoints-made-for (fn [& _] [])
                  db/get-assistant-message-images
                  (fn [ids] (swap! reads conj (vec ids)) {1 [13 11] 3 [12]})]
      (let [out (assistant/messages* 0 user 128)
            by-id (into {} (map (juxt :assistant_messages/id identity)) out)]
        (is (= 1 (count @reads)) "one query for every row")
        (is (= #{1 2 3} (set (first @reads))))
        (is (= [13 11] (:assistant_messages/image_media_ids (by-id 1))))
        (is (= [12] (:assistant_messages/image_media_ids (by-id 3))))
        (is (not (contains? (by-id 2) :assistant_messages/image_media_ids)))
        (testing "the browser's row keeps the key"
          (is (= [13 11] (:assistant_messages/image_media_ids
                           (assistant/transcript-message-view (by-id 1))))))))))

(deftest a-rebuilt-retry-carries-the-failed-turns-images
  (let [answers (atom [])]
    (with-redefs [db/get-assistant-run
                  (fn [_ _] {:kind "answer" :status "failed" :chat_id 4
                             :user_message_id 8
                             :error_text @#'assistant/oversized-answer-error})
                  db/get-assistant-message (fn [_ _] {:content ""})
                  db/get-assistant-message-images
                  (fn [ids] (is (= [8] (vec ids))) {8 [12 14]})
                  assistant/start-answer! (fn [answer] (swap! answers conj answer) {:ok true})]
      (is (:ok (assistant/retry-answer-run! user "failed" "c9")))
      (is (= [12 14] (:image-ids (last @answers))))
      (is (= "failed" (:retry-of-run-uuid (last @answers)))))))
