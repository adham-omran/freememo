(ns freememo.card-page-save-test
  "What a Card Page edit sends, and what its field shows
   (plans/supermemo-like-view-of-cards.md D4, D25, D27;
   plans/supermemo-like-view-of-cards/issues/05-basic-and-cloze-card-page-edits-save-themselves.md).
   No database."
  (:require [clojure.test :refer [deftest is testing]]
            [freememo.card-page-save :as save]))

(def ^:private basic-stored {:question "<p>Q</p>" :answer "<p>A</p>" :cloze ""})
(def ^:private cloze-stored {:question "" :answer "<p>extra</p>" :cloze "<p>{{c1::x}}</p>"})

(deftest a-blank-required-field-gives-its-message-and-no-save
  (doseq [[kind stored field html message]
          [["basic" basic-stored :question "" "Question cannot be empty"]
           ["basic" basic-stored :question "<p><br></p>" "Question cannot be empty"]
           ["basic" basic-stored :answer "<p><br></p>" "Answer cannot be empty"]
           ["cloze" cloze-stored :cloze "<p><br></p>" "Cloze text cannot be empty"]]]
    (is (= {:errors {field message} :send nil}
           (save/save-decision kind stored {field html}))
        (str kind " " field " " (pr-str html)))))

(deftest a-cloze-with-no-deletion-gives-the-cloze-message
  (let [{:keys [errors send]} (save/save-decision "cloze" cloze-stored {:cloze "<p>no deletion</p>"})]
    (is (nil? send))
    (is (re-find #"^No cloze deletion" (:cloze errors)))))

(deftest a-blank-back-extra-is-sent
  (is (= {:errors {} :send {:question "" :answer "<p><br></p>" :cloze "<p>{{c1::x}}</p>"}}
         (save/save-decision "cloze" cloze-stored {:answer "<p><br></p>"}))))

(deftest a-valid-field-is-sent-with-the-stored-text-of-the-others
  (is (= {:errors {} :send {:question "<p>Q2</p>" :answer "<p>A</p>" :cloze ""}}
         (save/save-decision "basic" basic-stored {:question "<p>Q2</p>"})))
  (testing "a valid field still saves beside an invalid one, which keeps its stored text"
    (is (= {:errors {:question "Question cannot be empty"}
            :send {:question "<p>Q</p>" :answer "<p>A2</p>" :cloze ""}}
           (save/save-decision "basic" basic-stored {:question "" :answer "<p>A2</p>"})))))

;; --- the Pending Edit of one card ------------------------------------------

(def ^:private basic-view (assoc basic-stored :id 7 :kind "basic"))

(defn- edit
  [entry field html seq]
  (save/note-edit entry {:card-id 7 :kind "basic" :field field :html html
                         :client-id "c" :edit-seq seq :edit-id (str "e" seq)}))

(deftest an-edit-becomes-the-pending-edit-and-its-save-clears-it
  (let [opened (save/open-card nil basic-view)
        typed (edit opened :answer "<p>A2</p>" 1)]
    (is (save/pending? typed :answer))
    (is (= {:card-id 7 :kind "basic" :client-id "c" :edit-seq 1 :edit-id "e1" :field :answer
            :fields {:question "<p>Q</p>" :answer "<p>A2</p>" :cloze ""}}
           (:edit typed)))
    (let [saved (save/ack typed {:edit-id "e1" :success true
                                 :stored (assoc basic-stored :answer "<p>A2</p>")})]
      (is (not (save/pending? saved :answer)))
      (is (nil? (:edit saved)))
      (is (= "<p>A2</p>" (get-in saved [:basis :answer]))))))

(deftest a-blank-required-field-keeps-the-last-good-save
  (let [opened (save/open-card nil basic-view)
        good (edit opened :question "<p>Q2</p>" 1)
        blank (edit good :question "" 2)]
    (is (= "Question cannot be empty" (get-in blank [:errors :question])))
    (is (= "e1" (get-in blank [:edit :edit-id]))
        "the save in flight is not replaced by one that sends nothing")
    (is (save/pending? blank :question))))

(deftest an-older-answer-does-not-clear-a-newer-edit
  (let [typed (-> (save/open-card nil basic-view)
                  (edit :answer "<p>A2</p>" 1)
                  (edit :answer "<p>A23</p>" 2))
        old-ack (save/ack typed {:edit-id "e1" :success true :stored basic-stored})]
    (is (= "e2" (get-in old-ack [:edit :edit-id])))
    (is (save/pending? old-ack :answer))))

(deftest a-server-failure-shows-beside-the-field-it-came-from
  (let [typed (edit (save/open-card nil basic-view) :answer "<p><img src=\"data:x\"></p>" 1)
        failed (save/ack typed {:edit-id "e1" :success false
                                :error "Image could not be stored: too big"})]
    (is (= {:answer "Image could not be stored: too big"} (:errors failed)))
    (is (nil? (:edit failed)) "a failed save is not tried again until the next edit")
    (is (save/pending? failed :answer))))

(deftest a-field-without-a-pending-edit-reloads-when-the-card-changes-elsewhere
  (let [opened (save/open-card nil basic-view)
        other (save/observe opened :answer "<p>from another tab</p>")]
    (is (= {:n 1 :html "<p>from another tab</p>"} (save/field-load other :answer)))
    (is (= {:n 0 :html "<p>Q</p>"} (save/field-load other :question)))
    (testing "the same server value again does not reload"
      (is (= other (save/observe other :answer "<p>from another tab</p>")))))
  (testing "a field with a Pending Edit keeps it"
    (let [typed (edit (save/open-card nil basic-view) :answer "<p>mine</p>" 1)
          other (save/observe typed :answer "<p>from another tab</p>")]
      (is (= {:n 0 :html "<p>A</p>"} (save/field-load other :answer)))))
  (testing "the page's own save does not reload the field"
    (let [saved (-> (save/open-card nil basic-view)
                    (edit :answer "<p>mine</p>" 1)
                    (save/ack {:edit-id "e1" :success true
                               :stored (assoc basic-stored :answer "<p>mine</p>")}))]
      (is (= 0 (:n (save/field-load (save/observe saved :answer "<p>mine</p>") :answer)))))))

(deftest leaving-the-card-writes-the-pending-edit-then-ends-the-visit
  (let [left (save/leave (edit (save/open-card nil basic-view) :answer "<p>A2</p>" 1) "c")]
    (is (true? (get-in left [:edit :end-visit?])))
    (is (= "<p>A2</p>" (get-in left [:edit :fields :answer]))))
  (testing "with nothing pending, leaving only ends the visit"
    (let [left (save/leave (save/open-card nil basic-view) "c")]
      (is (= {:card-id 7 :client-id "c" :end-visit? true} (dissoc (:edit left) :edit-id)))
      (is (string? (get-in left [:edit :edit-id])))))
  (testing "a left card is forgotten once its last save is in"
    (let [left (save/leave (save/open-card nil basic-view) "c")]
      (is (nil? (save/ack left {:edit-id (get-in left [:edit :edit-id]) :success true})))))
  (testing "an invalid field is not sent on leaving"
    (let [left (save/leave (edit (save/open-card nil basic-view) :question "" 1) "c")]
      (is (nil? (get-in left [:edit :fields]))))))

(deftest pending-edits-lists-each-card-with-a-save-to-send
  (let [cards {7 (edit (save/open-card nil basic-view) :answer "<p>x</p>" 1)
               8 (save/open-card nil (assoc basic-view :id 8))}]
    (is (= ["e1"] (mapv :edit-id (save/pending-edits cards))))))

;; --- an Overlapping card (ticket 06) ---------------------------------------

(def ^:private ol-row
  {:flashcards/id 9 :flashcards/kind "overlapping"
   :flashcards/overlapping {:question "<p>Steps</p>" :items ["one" "two"]
                            :settings {:before 1 :after 0 :reveal-all? true}}})

(def ^:private ol-stored (save/card-stored-fields ol-row))

(def ^:private ol-view (assoc ol-stored :id 9 :kind "overlapping"))

(defn- ol-args
  [seq]
  {:card-id 9 :kind "overlapping" :client-id "c" :edit-seq seq :edit-id (str "e" seq)})

(deftest an-overlapping-card-stores-its-question-items-and-settings
  (is (= {:ol-question "<p>Steps</p>" :ol-items ["one" "two"] :ol-before 1 :ol-reveal true}
         ol-stored))
  (is (= [:ol-question :ol-items :ol-before :ol-reveal] (save/fields-of "overlapping")))
  (is (= [:question :answer :cloze] (save/fields-of "basic"))))

(deftest an-empty-list-gives-its-message-and-no-save
  (doseq [items [[] ["" "<p><br></p>"]]]
    (is (= {:errors {:ol-items "Add at least one list item"} :send nil}
           (save/save-decision "overlapping" ol-stored {:ol-items (save/slots->items items)}))
        (pr-str items)))
  (testing "on the Card Page: removing the last items leaves the message beside the list"
    (let [emptied (-> (save/open-card nil ol-view)
                      (save/remove-item 1 (ol-args 1))
                      (save/remove-item 0 (ol-args 2)))]
      (is (= [] (save/item-slots emptied)))
      (is (= "Add at least one list item" (get-in emptied [:errors :ol-items])))
      (is (= "e1" (get-in emptied [:edit :edit-id]))
          "the save of one item left stays; the empty list sends nothing"))))

(deftest a-list-of-one-item-saves
  (let [typed (-> (save/open-card nil ol-view)
                  (save/remove-item 1 (ol-args 1))
                  (save/note-item 0 "<p>only <b>one</b></p>" (ol-args 2)))]
    (is (= {} (:errors typed)))
    (is (= ["only <b>one</b>"] (get-in typed [:edit :fields :ol-items])))
    (is (= {:ol {:question "<p>Steps</p>" :items ["only <b>one</b>"]
                 :settings {:before 1 :after 0 :reveal-all? true}}}
           (save/write-fields "overlapping" (get-in typed [:edit :fields]))))))

(deftest the-settings-reach-the-saved-value
  (let [typed (-> (save/open-card nil ol-view)
                  (save/note-edit (assoc (ol-args 1) :field :ol-before :html 3))
                  (save/note-edit (assoc (ol-args 2) :field :ol-reveal :html false)))]
    (is (= {:ol {:question "<p>Steps</p>" :items ["one" "two"]
                 :settings {:before 3 :after 0 :reveal-all? false}}}
           (save/write-fields "overlapping" (get-in typed [:edit :fields]))))
    (is (= 3 (save/field-value typed :ol-before)))
    (is (false? (save/field-value typed :ol-reveal)))
    (testing "after its save is in, the field shows what the server stored"
      (let [saved (save/ack typed {:edit-id "e2" :success true
                                   :stored (assoc ol-stored :ol-before 3 :ol-reveal false)})]
        (is (= 3 (save/field-value saved :ol-before)))
        (is (false? (save/field-value saved :ol-reveal)))))))

(deftest each-list-item-is-its-own-field
  (let [opened (save/open-card nil ol-view)]
    (is (= ["<p>one</p>" "<p>two</p>"] (save/item-slots opened)))
    (testing "an added item is an empty field and sends nothing until it is typed in"
      (let [added (save/add-item opened)]
        (is (= ["<p>one</p>" "<p>two</p>" ""] (save/item-slots added)))
        (is (nil? (:edit added)))
        (let [typed (save/note-item added 2 "<p>three</p>" (ol-args 1))]
          (is (= ["one" "two" "three"] (get-in typed [:edit :fields :ol-items])))
          (testing "its saved echo keeps the field list as the reader sees it"
            (let [saved (save/ack typed {:edit-id "e1" :success true
                                         :stored (assoc ol-stored :ol-items ["one" "two" "three"])})]
              (is (= ["<p>one</p>" "<p>two</p>" "<p>three</p>"] (save/item-slots saved)))
              (is (not (save/pending? saved :ol-items)))
              (let [echoed (save/observe saved :ol-items ["one" "two" "three"])]
                (is (= (save/item-slots saved) (save/item-slots echoed)))
                (is (= 0 (:n (save/field-load echoed :ol-items))) "the echo remounts no field")))))))
    (testing "a line break in an item field makes two items"
      (is (= ["one" "a" "b"]
             (get-in (save/note-item opened 1 "<p>a</p><p>b</p>" (ol-args 1))
                     [:edit :fields :ol-items]))))
    (testing "removing an item remounts the item fields from the list left"
      (let [removed (save/remove-item opened 0 (ol-args 1))]
        (is (= ["<p>two</p>"] (save/item-slots removed)))
        (is (= 1 (:n (save/field-load removed :ol-items))))
        (is (= ["two"] (get-in removed [:edit :fields :ol-items])))))
    (testing "a change made elsewhere reloads the item fields"
      (let [other (save/observe opened :ol-items ["x"])]
        (is (= ["<p>x</p>"] (save/item-slots other)))
        (is (= 1 (:n (save/field-load other :ol-items))))))))

(deftest the-list-stays-within-the-item-limit
  (let [full (reduce (fn [e i] (save/note-item (save/add-item e) i (str "<p>i" i "</p>") (ol-args i)))
                     (save/open-card nil ol-view)
                     (range 2 20))]
    (is (= 20 (count (save/item-slots full))))
    (is (not (save/can-add-item? full)))
    (is (= full (save/add-item full)) "a full list adds no field")
    (is (save/can-add-item? (save/open-card nil ol-view))))
  (testing "more items than the limit, as from line breaks, give a message and no save"
    (let [{:keys [errors send]} (save/save-decision "overlapping" ol-stored
                                  {:ol-items (vec (repeat 21 "x"))})]
      (is (nil? send))
      (is (= "An Overlapping card holds at most 20 list items" (:ol-items errors))))))
