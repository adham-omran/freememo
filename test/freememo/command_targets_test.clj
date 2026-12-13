(ns freememo.command-targets-test
  (:require [clojure.test :refer [deftest is testing]]
            [freememo.command-targets :as targets]
            [freememo.commands :as commands]
            [freememo.search-result-row :as search-result-row]))

(def topic-entry {:target :topic :menu [1 1]})
(def many-entry {:target :card :arity :many :menu [9 1]})

(defn- topic-target [& subjects] {:kind :topic :subjects (vec subjects)})

(deftest applicable-matches-kind-and-arity
  (testing "the kind must match"
    (is (targets/applicable? topic-entry (topic-target {:topic-id 1})))
    (is (not (targets/applicable? topic-entry {:kind :card :subjects [{:card-id 1}]}))))
  (testing "a :one entry takes exactly one subject"
    (is (not (targets/applicable? topic-entry (topic-target {:topic-id 1} {:topic-id 2})))))
  (testing "a :many entry takes several"
    (is (targets/applicable? many-entry {:kind :card :subjects [{:card-id 1} {:card-id 2}]})))
  (testing "no subjects, no target and no :target never apply"
    (is (not (targets/applicable? topic-entry {:kind :topic :subjects []})))
    (is (not (targets/applicable? topic-entry nil)))
    (is (not (targets/applicable? {:label "x"} (topic-target {:topic-id 1}))))))

(defn- passes? [test-key subject]
  (targets/applicable? (assoc topic-entry :target-if #{test-key}) (topic-target subject)))

(deftest every-subject-test-has-a-passing-and-a-failing-subject
  (let [cases {:root               [{:root? true} {:root? false}]
               :not-root           [{:root? false} {:root? true}]
               :has-children       [{:has-children? true} {:has-children? false}]
               :dismissed          [{:dismissed? true} {:dismissed? false}]
               :not-dismissed      [{:dismissed? false} {:dismissed? true}]
               :not-done           [{:status "active"} {:status "done"}]
               :not-pdf-root       [{:root? false :topic-kind "page"} {:root? true :topic-kind "pdf"}]
               :deletable          [{:deletable? true} {:deletable? false}]
               :neoreader-syncable [{:neoreader-syncable? true} {:neoreader-syncable? false}]
               :has-topic          [{:topic-id 4} {}]
               :has-history        [{:history-scope [:card 4]} {}]
               :copyable           [{:copyable? true} {:copyable? false}]
               :cross-origin-src   [{:src "https://e.org/a.png"} {:src "/api/media/12"}]
               :pin-room           [{:pin-count 1} {:pin-count 2}]
               :looping            [{:looping? true} {:looping? false}]
               :not-looping        [{:looping? false} {:looping? true}]
               :math-ready         [{:math-ready? true} {:math-ready? false}]
               :has-selection      [{:selection-text "a"} {:selection-text " "}]
               :has-text-selection [{:selection-length 3} {:selection-length 0}]
               :no-text-selection  [{:selection-length 0} {:selection-length 3}]
               :document-editor    [{:document-editor? true} {:document-editor? false}]
               :secure-context     [{:clipboard-ok? true} {:clipboard-ok? false}]
               :clipboard-api      [{:menu-copy-ok? true} {:menu-copy-ok? false}]
               :card-gen-available [{:card-gen-available? true} {:card-gen-available? false}]
               :add-cloze-available [{:add-cloze-available? true} {:add-cloze-available? false}]
               :has-text           [{:has-text? true} {:has-text? false}]}]
    (is (= (set (keys targets/subject-tests)) (set (keys cases)))
      "every subject test has a case here")
    (doseq [[k [pass fail]] cases]
      (is (passes? k pass) (str k " passes " pass))
      (is (not (passes? k fail)) (str k " fails " fail)))))

(deftest an-absent-fact-hides-the-item
  (doseq [k [:root :not-root :dismissed :not-dismissed :not-done :not-pdf-root
             :deletable :copyable :looping :not-looping :math-ready
             :no-text-selection :document-editor]]
    (is (not (passes? k {})) (str k " hides on a subject that does not say"))))

(deftest card-actions-show-only-on-the-document-editors-caret
  ;; plans/toolbar-card-actions-fold.md §5.3.
  (let [add (assoc (commands/command :add-new-card-at-caret) :id :add-new-card-at-caret)
        gen (assoc (commands/command :generate-document-cards) :id :generate-document-cards)
        caret (fn [subject] {:kind :caret :subjects [subject]})
        card-field {:index 0 :selection-index 0 :selection-length 0 :document-editor? false}
        document {:index 0 :selection-index 0 :selection-length 0 :document-editor? true}
        selected (assoc document :selection-length 5)]
    (testing "a card field offers neither"
      (is (not (targets/applicable? add (caret card-field))))
      (is (not (targets/applicable? gen (caret card-field)))))
    (testing "the document editor with nothing selected offers both"
      (is (targets/applicable? add (caret document)))
      (is (targets/applicable? gen (caret document))))
    (testing "a selection keeps Add and drops Generate"
      (is (targets/applicable? add (caret selected)))
      (is (not (targets/applicable? gen (caret selected)))))))

(deftest a-pdf-of-unknown-position-offers-no-generate
  (is (not (passes? :not-pdf-root {:topic-kind "pdf"})))
  (is (passes? :not-pdf-root {:topic-kind "pdf" :root? false})))

(deftest a-data-uri-or-app-media-is-not-cross-origin
  (is (not (passes? :cross-origin-src {:src "data:image/png;base64,AAAA"}))))

(deftest disabled-reason-reads-enable-if
  (let [entry (assoc topic-entry :enable-if #{:pin-room})]
    (is (nil? (targets/disabled-reason entry (topic-target {:pin-count 0}))))
    (is (= "Max 2 pins. Remove one first."
          (targets/disabled-reason entry (topic-target {:pin-count 2}))))))

(deftest an-enable-test-reads-an-absent-fact-as-enabled
  (doseq [k [:pin-room :secure-context :clipboard-api :card-gen-available :add-cloze-available
             :has-text]]
    (is (passes? k {}) (str k " leaves a row enabled when the fact is absent"))))

(deftest a-copy-row-is-disabled-with-the-reason-when-the-browser-cannot-copy
  (let [registry {:copy-image {:label "Copy image" :target :image :menu [1 1]}}
        item (fn [subject]
               (first (targets/menu-items registry {:kind :image :subjects [subject]})))]
    (is (nil? (:disabled-reason (item {:src "/api/media/1"}))))
    (is (nil? (:disabled-reason (item {:clipboard-ok? true :menu-copy-ok? true}))))
    (is (= "Copying needs a secure connection. Open the app over https or on localhost."
          (:disabled-reason (item {:clipboard-ok? false :menu-copy-ok? true}))))
    (testing "an insecure page reports the connection before the missing API"
      (is (= (:secure-context targets/enable-reasons)
            (:disabled-reason (item {:clipboard-ok? false :menu-copy-ok? false})))))
    (is (= (:clipboard-api targets/enable-reasons)
          (:disabled-reason (item {:clipboard-ok? true :menu-copy-ok? false}))))))

(deftest generate-document-cards-is-disabled-without-an-owner
  (let [registry {:generate-document-cards {:label "G" :target :caret :menu [1 1]}}
        item (first (targets/menu-items registry
                      {:kind :caret :subjects [{:card-gen-available? false}]}))]
    (is (= "Card generation is not available here." (:disabled-reason item)))))

(deftest add-cloze-at-caret-follows-add-new-card-and-is-disabled-without-an-owner
  ;; Ticket 05 of plans/cmd-shift-a-with-selection-should-place-it-in-the.md.
  (let [cloze (commands/command :add-cloze-at-caret)
        document {:index 0 :selection-index 0 :selection-length 5 :document-editor? true}
        caret (fn [subject] {:kind :caret :subjects [subject]})
        ids (fn [subject] (mapv :id (targets/menu-items commands/registry (caret subject))))]
    (is (= "Add cloze card…" (:menu-label cloze)))
    (is (:palette-hidden cloze) "the palette lists :add-cloze instead")
    (testing "the row comes right after Add new card…, before Generate cards…"
      (let [v (ids (assoc document :selection-length 0))
            at #(.indexOf v %)]
        (is (= (inc (at :add-new-card-at-caret)) (at :add-cloze-at-caret)))
        (is (< (at :add-cloze-at-caret) (at :generate-document-cards)))))
    (testing "a card field does not offer it"
      (is (not (some #{:add-cloze-at-caret} (ids (assoc document :document-editor? false))))))
    (testing "disabled with a reason while no owner is mounted"
      (let [row (fn [subject] (some #(when (= :add-cloze-at-caret (:id %)) %)
                                (targets/menu-items commands/registry (caret subject))))]
        (is (nil? (:disabled-reason (row (assoc document :add-cloze-available? true)))))
        (is (= "Adding a cloze card is not available here."
              (:disabled-reason (row (assoc document :add-cloze-available? false)))))))))

(deftest chapter-draft-menus-expose-only-local-inspection
  (doseq [subject [{:row 0} {:page 25}]]
    (let [target {:kind :chapter-preview :subjects [subject]}]
      (is (= [:inspect-chapter] (mapv :id (targets/menu-items commands/registry target))))))
  (is (:palette-hidden (commands/command :inspect-chapter))))

(deftest menu-items-are-ordered-by-group-then-rank
  (let [registry {:b {:label "B" :target :topic :menu [2 1]}
                  :a {:label "A" :menu-label "Short A" :target :topic :menu [1 2]}
                  :c {:label "C" :target :topic :menu [1 1] :danger? true}
                  :x {:label "X" :target :card :menu [0 0]}}]
    (is (= [{:id :c :label "C" :group 1 :danger? true :disabled-reason nil}
            {:id :a :label "Short A" :group 1 :danger? false :disabled-reason nil}
            {:id :b :label "B" :group 2 :danger? false :disabled-reason nil}]
          (targets/menu-items registry (topic-target {:topic-id 1}))))))

(deftest wire-payload-drops-the-surface
  (is (= {:kind :topic :subjects [{:topic-id 1}] :input "x"}
        (targets/wire-payload {:kind :topic :subjects [{:topic-id 1}] :input "x"
                               :surface {:quill :not-serializable}}))))

(deftest validate-entry-rejects-bad-target-keys
  (is (empty? (targets/validate-entry :ok {:target :topic :menu [1 1] :target-if #{:root}})))
  (is (seq (targets/validate-entry :bad-kind {:target :widget :menu [1 1]})))
  (is (seq (targets/validate-entry :no-target {:target-if #{:root}})))
  (is (seq (targets/validate-entry :bad-test {:target :topic :menu [1 1] :target-if #{:nope}})))
  (is (seq (targets/validate-entry :no-reason {:target :topic :menu [1 1] :enable-if #{:root}})))
  (is (seq (targets/validate-entry :no-menu {:target :topic})))
  (is (seq (targets/validate-entry :bad-arity {:target :topic :menu [1 1] :arity :two})))
  (is (seq (targets/validate-entry :bad-input {:target :topic :menu [1 1] :menu-input {:type :date}}))))

(deftest the-registry-target-entries-are-valid
  (is (empty? (commands/validate-registry))))

(deftest a-pdf-root-offers-no-generate
  (let [entry (commands/command :generate-cards-for-topic)]
    (is (not (targets/applicable? entry (topic-target {:topic-id 1 :root? true :topic-kind "pdf"}))))
    (is (targets/applicable? entry (topic-target {:topic-id 2 :root? false :topic-kind "page"})))
    (is (targets/applicable? entry (topic-target {:topic-id 3 :root? true :topic-kind "basic"})))))

(deftest library-row-conditions
  (testing "4.2.3.1: each former RowActionsMenu item keeps its condition"
    (let [root {:topic-id 1 :root? true :has-children? true :dismissed? false
                :neoreader-syncable? true}
          child {:topic-id 2 :root? false :has-children? false :dismissed? false
                 :neoreader-syncable? false}
          applies? (fn [id s] (targets/applicable? (commands/command id) (topic-target s)))]
      (is (applies? :move-topic-to-top-level child))
      (is (not (applies? :move-topic-to-top-level root)))
      (is (applies? :review-topic root))
      (is (not (applies? :review-topic child)))
      (is (applies? :sync-topic-with-neoreader root))
      (is (not (applies? :sync-topic-with-neoreader child)))
      (is (applies? :dismiss root))
      (is (not (applies? :dismiss (assoc root :dismissed? true))))
      (is (applies? :undismiss (assoc root :dismissed? true)))
      (is (not (applies? :undismiss root)))
      (is (applies? :open-document-options root))
      (is (not (applies? :open-document-options child))))))

(deftest dismiss-acts-on-a-topic-of-any-depth
  (testing "D1, D5: any Library or Hierarchy Panel row offers the item its own flag picks"
    (let [nested {:topic-id 2 :root? false :has-children? true :dismissed? false}
          leaf {:topic-id 3 :root? false :has-children? false :dismissed? false}
          applies? (fn [id s] (targets/applicable? (commands/command id) (topic-target s)))]
      (is (applies? :dismiss nested))
      (is (not (applies? :undismiss nested)))
      (is (applies? :undismiss (assoc nested :dismissed? true)))
      (is (not (applies? :dismiss (assoc nested :dismissed? true))))
      (is (applies? :dismiss leaf))))
  (testing "D4: Search and the Learn queue state no :dismissed?, so neither item shows"
    (let [search (search-result-row/target {:id 5 :title "T" :kind "basic" :parent-id 1})
          search-root (search-result-row/target {:id 6 :title "T" :kind "basic" :parent-id nil})
          learn {:topic-id 7 :title "T" :topic-kind "basic" :root? false :status "active"
                 :deletable? true}]
      (doseq [id [:dismiss :undismiss]]
        (is (not (targets/applicable? (commands/command id) search)))
        (is (not (targets/applicable? (commands/command id) search-root)))
        (is (not (targets/applicable? (commands/command id) (topic-target learn))))))))

(deftest dismiss-palette-labels-name-the-branch
  (is (= "Dismiss topic and its extracts" (:label (commands/command :dismiss))))
  (is (= "Undismiss topic and its extracts" (:label (commands/command :undismiss))))
  (is (= "Dismiss" (:menu-label (commands/command :dismiss))))
  (is (= "Undismiss" (:menu-label (commands/command :undismiss)))))

(defn- topic-subject [id status]
  {:topic-id id :root? true :dismissed? false :status status :deletable? true})

(deftest batch-actions-act-on-the-subjects-that-qualify
  (let [registry commands/registry
        row (fn [subjects] (first (targets/batch-actions registry [:mark-topic-done] subjects)))]
    (testing "D4: a mixed selection shows Mark done for the not-done subjects, with N of M"
      (let [subjects [(topic-subject 1 "done") (topic-subject 2 "active")
                      (topic-subject 3 "active") (topic-subject 4 "done")
                      (topic-subject 5 "active")]
            r (row subjects)]
        (is (= :mark-topic-done (:id r)))
        (is (true? (:show? r)))
        (is (= [2 3 5] (mapv :topic-id (:subjects r))))
        (is (= "Mark done 3 of 5" (:label r)))))
    (testing "no subject qualifies: the command hides"
      (let [r (row [(topic-subject 1 "done") (topic-subject 2 "done")])]
        (is (false? (:show? r)))
        (is (empty? (:subjects r)))))
    (testing "every subject qualifies: the label has no \"of\""
      (let [r (row [(topic-subject 1 "active") (topic-subject 2 "active")])]
        (is (true? (:show? r)))
        (is (= "Mark done" (:label r)))))
    (testing "an empty selection shows nothing"
      (is (false? (:show? (row [])))))
    (testing "the rows keep the order of the command ids"
      (is (= [:mark-topic-done :dismiss]
             (mapv :id (targets/batch-actions registry [:mark-topic-done :dismiss]
                         [(topic-subject 1 "active")])))))))

(deftest the-context-menu-still-refuses-a-mixed-selection
  (let [entry (commands/command :mark-topic-done)]
    (is (not (targets/applicable? entry (topic-target (topic-subject 1 "done")
                                          (topic-subject 2 "active")))))
    (is (targets/applicable? entry (topic-target (topic-subject 1 "active")
                                     (topic-subject 2 "active"))))))

(deftest mark-topic-done-accepts-many-subjects
  (is (= :many (:arity (commands/command :mark-topic-done)))))

(deftest batch-actions-split-a-mixed-dismissed-selection
  ;; plans/in-documents-view-we-need-a-select-box-to-act-on-m.md D4, stories 15-17.
  (let [subjects [(topic-subject 1 "active") (assoc (topic-subject 2 "active") :dismissed? true)
                  (topic-subject 3 "active") (assoc (topic-subject 4 "active") :dismissed? true)
                  (assoc (topic-subject 5 "active") :root? false)]
        [dismiss undismiss] (targets/batch-actions commands/registry [:dismiss :undismiss] subjects)]
    (testing "Dismiss shows for the not-dismissed subjects, with N of M"
      (is (true? (:show? dismiss)))
      (is (= [1 3 5] (mapv :topic-id (:subjects dismiss))))
      (is (= "Dismiss 3 of 5" (:label dismiss))))
    (testing "Undismiss shows for the dismissed subjects, with N of M"
      (is (true? (:show? undismiss)))
      (is (= [2 4] (mapv :topic-id (:subjects undismiss))))
      (is (= "Undismiss 2 of 5" (:label undismiss))))
    (testing "the context menu still hides both for the mixed selection"
      (doseq [id [:dismiss :undismiss]]
        (is (not (targets/applicable? (commands/command id) (apply topic-target subjects))))))
    (testing "the menu offers Dismiss when every subject qualifies"
      (is (targets/applicable? (commands/command :dismiss)
            (topic-target (topic-subject 1 "active") (topic-subject 3 "active")))))))

(deftest dismiss-and-undismiss-accept-many-subjects
  (is (= :many (:arity (commands/command :dismiss))))
  (is (= :many (:arity (commands/command :undismiss)))))


(deftest set-topic-priority-reaches-every-selected-topic
  ;; plans/in-documents-view-we-need-a-select-box-to-act-on-m.md D1, story 19.
  (is (= :many (:arity (commands/command :set-topic-priority))))
  (let [subjects [(topic-subject 1 "done") (assoc (topic-subject 2 "active") :dismissed? true)
                  (assoc (topic-subject 3 "active") :root? false :deletable? false)]
        [r] (targets/batch-actions commands/registry [:set-topic-priority] subjects)]
    (testing "the Batch Bar shows it for every selection of topic rows, with no \"of\""
      (is (true? (:show? r)))
      (is (= [1 2 3] (mapv :topic-id (:subjects r))))
      (is (= "Set priority…" (:label r))))
    (testing "one topic shows it too"
      (is (true? (:show? (first (targets/batch-actions commands/registry [:set-topic-priority]
                                  [(topic-subject 7 "active")]))))))
    (testing "the context menu offers it for several subjects"
      (is (targets/applicable? (commands/command :set-topic-priority) (apply topic-target subjects))))))

(deftest a-shared-input-value-prefills-only-when-every-subject-agrees
  ;; Set priority… on many topics asks once: the field shows their common
  ;; priority, or nothing when they differ.
  (is (= 40 (targets/shared-input-value {:subjects [{:priority 40}]} :priority)))
  (is (= 40 (targets/shared-input-value {:subjects [{:priority 40} {:priority 40}]} :priority)))
  (is (nil? (targets/shared-input-value {:subjects [{:priority 40} {:priority 60}]} :priority)))
  (is (nil? (targets/shared-input-value {:subjects []} :priority))))

(deftest delete-reaches-only-the-source-documents
  ;; plans/in-documents-view-we-need-a-select-box-to-act-on-m.md D4, story 22.
  (let [doc {:topic-id 1 :root? true :dismissed? false :status "active" :deletable? true}
        extract (fn [id] {:topic-id id :root? false :dismissed? false :status "active"
                          :deletable? false})
        row (fn [subjects] (first (targets/batch-actions commands/registry [:delete-topic] subjects)))]
    (testing "one document and two extracts: Delete 1 of 3, on the document only"
      (let [r (row [doc (extract 2) (extract 3)])]
        (is (true? (:show? r)))
        (is (= "Delete 1 of 3…" (:label r)))
        (is (= [1] (mapv :topic-id (:subjects r))))))
    (testing "only extracts: Delete hides"
      (is (false? (:show? (row [(extract 2) (extract 3)])))))
    (testing "every row a document: the menu label"
      (is (= "Delete…" (:label (row [doc (assoc doc :topic-id 4)]))))))
  (testing "a label without an ellipsis keeps its plain form"
    (is (= "Mark done 3 of 5"
           (:label (first (targets/batch-actions commands/registry [:mark-topic-done]
                            (concat (map #(topic-subject % "active") [1 2 3])
                                    (map #(topic-subject % "done") [4 5])))))))))

(deftest the-delete-prompt-states-the-counts-and-the-undo-window
  ;; plans/in-documents-view-we-need-a-select-box-to-act-on-m.md D12, story 21.
  (is (= "Delete 1 document? You can undo for 12 hours."
         (targets/delete-prompt 1 0)))
  (is (= "Delete 1 document and its 12 cards? You can undo for 12 hours."
         (targets/delete-prompt 1 12)))
  (is (= "Delete 1 document and its 1 card? You can undo for 12 hours."
         (targets/delete-prompt 1 1)))
  (is (= "Delete 5 documents and their 312 cards? You can undo for 12 hours."
         (targets/delete-prompt 5 312)))
  (is (= "Delete 5 documents? You can undo for 12 hours."
         (targets/delete-prompt 5 0))))

(deftest the-menu-for-three-documents-lists-the-many-subject-commands
  ;; plans/in-documents-view-we-need-a-select-box-to-act-on-m.md ticket 07:
  ;; a right-click on a selected row of three. Generate cards stays at arity
  ;; one (D2); Review and Move to top level are for one topic.
  (let [subjects (mapv #(assoc (topic-subject % "active") :topic-kind "basic"
                          :has-children? false :title (str "T" %) :priority 50
                          :neoreader-syncable? false)
                   [1 2 3])
        ids (set (map :id (targets/menu-items commands/registry
                            {:kind :topic :subjects subjects :surface {:origin :library}})))]
    (is (every? ids [:dismiss :mark-topic-done :set-topic-priority :delete-topic]))
    (is (not-any? ids [:generate-cards-for-topic :review-topic :undismiss]))
    (is (not-any? #(re-find #"(?i)move.*top" (name %)) ids))
    (is (not-any? #(re-find #"(?i)generate|review" (name %)) ids))))
