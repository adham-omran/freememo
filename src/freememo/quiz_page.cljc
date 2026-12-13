(ns freememo.quiz-page
  "Quiz tab: three answering flows over the question bank, plus card items.

     ReviewFlow  — the FSRS due queue; grades instantly, advances the schedule,
                   keeps no session row (kg_reviews carries the answer)
     QuizActive  — a custom quiz session; frozen draw, instant feedback
     ExamActive  — a timed sitting; answers saved ungraded, graded at submit

   ReviewFlow's queue holds ITEM REFS — [:question id] or [:card flashcard-id ord] —
   and dispatches each turn on the ref's type; a card turn lives in
   freememo.quiz-card-turn. The custom quiz and the exam draw questions only
   (plans/cards-in-quiz-queue.md §8.3).

   Landing is freememo.quiz-dashboard, not a flow: tiles plus the review and
   session histories. Session state lives in kg_sessions/kg_answers, so a reload
   lands back in the active session at the first unanswered question; client atoms
   only steer the in-page flow.

   Every QUESTION turn renders the same three curation controls (Flag, Suspend &
   Skip, Edit) from freememo.question-curation. A skip suspends the question and
   writes nothing: it is not an attempt, so it never scores and never advances a
   schedule. Card items have no curation controls — those act on kg_questions and
   have no target for a card."
  (:require
   [hyperfiddle.electric3 :as e]
   [hyperfiddle.electric-dom3 :as dom]
   [hyperfiddle.electric-forms5 :as forms]
   [hyperfiddle.router5 :as r]
   [freememo.scroll :refer [Scroll-window]]
   [hyperfiddle.electric-scroll0 :refer [Tape]]
   [clojure.string :as str]
   [taoensso.telemere :as tel]
   [freememo.command-bus :as bus]
   [freememo.inline-error :as inline-error]
   [freememo.modal-shell :as modal-shell]
   [freememo.motion :as motion]
   [freememo.navigation :as nav]
   [freememo.question-curation :as curate]
   [freememo.quiz-card-turn :as card-turn]
   [freememo.quiz-dashboard :as qd]
   [freememo.quiz-feedback :as fb]
   [freememo.turn-timing :as timing]
   #?(:clj [freememo.db :as db])
   #?(:clj [freememo.kg-grade :as grade])
   #?(:clj [freememo.settings :as settings])
   #?(:clj [freememo.user-state :as us])))

;; ---------------------------------------------------------------------------
;; Server queries/effects — whole defns under #?(:clj …) so CLJS misuse warns
;; loudly instead of silently nil'ing; called only inside e/server.
;; ---------------------------------------------------------------------------

#?(:clj
   (defn quiz-docs*
     "Documents that have drawable questions. Post: [{:id :title :questions}]."
     [_kg-bump user-id]
     (let [per-doc (db/kg-questions-per-doc user-id)]
       (into []
         (keep (fn [t]
                 (let [id (:topics/id t)
                       n (get per-doc id 0)]
                   (when (pos? n)
                     {:id id :title (:topics/title t) :questions n}))))
         (db/get-root-topic-titles user-id)))))

#?(:clj
   (defn active-session*
     "The session to resume, exam first — a running exam clock outranks an
      idle quiz."
     [user-id session-id]
     (if session-id
       (db/get-active-kg-session user-id "quiz" session-id)
       (or (db/get-active-kg-session user-id "exam")
           (db/get-active-kg-session user-id "quiz")))))

#?(:clj
   (defn quiz-question*
     "The current turn's question. Takes the KG bump so an in-quiz edit or flag
      toggle re-renders the question and its control states immediately — without
      it the displayed wording would stay stale until the frame remounted."
     [_kg-bump user-id question-id]
     (db/get-kg-question-for-session user-id question-id)))

#?(:clj
   (defn start-session!*
     "Draw + freeze a session (quiz: nil time limit; exam: seconds). Post:
      session map (get-active shape), or {:error msg} when the scope yields no
      questions (the setup view shows it beside the start button)."
     [user-id kind scope-ids n time-limit-seconds]
     (let [qids (db/draw-kg-questions user-id scope-ids n)]
       (if (empty? qids)
         {:error "No questions cover the selected documents. Generate some first."}
         (let [sid (db/create-kg-session! user-id kind scope-ids qids time-limit-seconds)]
           {:id sid :kind kind :question-ids qids :answered 0
            :time-limit-seconds time-limit-seconds :elapsed-seconds 0})))))

#?(:clj
   (defn save-exam-answer!*
     "Persist one exam answer without grading (exam grading runs at submit)."
     [user-id session-id question-id position answer]
     (db/record-kg-answer! user-id session-id question-id position answer)
     :saved))

#?(:clj
   (defn finish-quiz!*
     "Close the session; return its verdict tally for the summary."
     [user-id session-id]
     (db/finish-kg-session! user-id session-id)
     (db/kg-session-verdict-counts user-id session-id)))

;; --- FSRS Review (default quiz) --------------------------------------------

#?(:clj
   (defn review-queue*
     "Ordered item refs due today, capped per the user's FSRS settings. Mixes
      questions and card items, alternating inside each capped tier.
      Post: vector of [:question id] / [:card id ord] (learning → review → new)."
     [_kg-bump user-id]
     (let [{:keys [new-per-day review-per-day]} (settings/fsrs-config user-id)]
       (db/draw-review-queue user-id new-per-day review-per-day))))

#?(:clj
   (defn card-check-queue*
     "The items of a check over `card-ids`, a known idea's cards
      (plans/known-ideas.md §4.1.1): every live ord, due or not.
      Post: vector of [:card id ord]."
     [user-id card-ids]
     (db/draw-card-check user-id card-ids)))

#?(:clj
   (defn review-answer!*
     "Grade one Review answer and advance its FSRS schedule (no session row).
      Pre:  `duration-ms` is the turn's client measurement, or nil (untimed).
      Post: {:result <grade map> :schedule {:due-today? …}|nil}."
     [user-id question-id answer duration-ms]
     (grade/review-question! user-id question-id answer duration-ms)))

;; ---------------------------------------------------------------------------
;; Views
;; ---------------------------------------------------------------------------

(def ^:private panel-style
  {:max-width "720px" :margin "0 auto" :padding "16px"})

;; Fixed row height for the virtualized material (document) list — Scroll-window
;; needs it up front and the .tape-scroll CSS consumes it as --row-height.
(def ^:private quiz-material-row-height 36)

(e/defn QuizSetup [user-id !session initial-mode !view]
  (e/client
    (let [kg-bump (e/server (e/watch (us/get-atom user-id :kg-mutations)))
          docs (e/server (e/Offload #(quiz-docs* kg-bump user-id)))
          !scope (atom #{}) scope (e/watch !scope)
          !mode (atom (or initial-mode "quiz")) mode (e/watch !mode)
          !count-str (atom (if (= initial-mode "exam") "20" "10"))
          count-str (e/watch !count-str)
          !limit-str (atom "30") limit-str (e/watch !limit-str)
          !start-error (atom nil) start-error (e/watch !start-error)]
      (dom/div
        (dom/props {:style panel-style})
        (dom/div
          (dom/props {:style {:display "flex" :justify-content "space-between"
                              :align-items "center"}})
          (dom/div
            (dom/props {:style {:display "flex" :gap "8px" :align-items "center"}})
            (dom/button
              (dom/props {:class "btn btn-sm" :aria-label "Back to the quiz dashboard"})
              (dom/text "← Dashboard")
              (dom/On "click" (fn [_] (reset! !view :dashboard)) nil))
            (dom/h2 (dom/props {:style {:font-size "18px" :margin "0"}})
              (dom/text (if (= mode "exam") "Start a Timed Quiz" "Custom quiz")))))
        ;; Mode toggle — quiz: untimed, instant feedback; exam: timed, graded at end.
        (dom/div
          (dom/props {:style {:display "flex" :gap "4px" :margin "10px 0"}})
          (e/for [[k label dflt] (e/diff-by first [["quiz" "Quiz" "10"] ["exam" "Timed Quiz" "20"]])]
            (dom/button
              (dom/props {:class (str "btn btn-sm" (when (= mode k) " btn-secondary"))
                          :style {:font-weight (if (= mode k) "600" "400")}
                          :aria-pressed (if (= mode k) "true" "false")})
              (dom/text label)
              (dom/On "click" (fn [_] (reset! !mode k) (reset! !count-str dflt)) nil))))
        (do
(when (e/server (empty? docs))
(dom/p (dom/props {:style {:color "var(--color-text-secondary)"}})
            (dom/text "No questions yet — distill a document and generate questions in Knowledge.")))
(dom/div
            ;; Virtualized 1-col material list (Scroll-window/Tape; shared by quiz+exam
            ;; modes). Bounded height gives the virtual viewport its bounds; reuses the
            ;; .tape-scroll table CSS (per-row transform via --order; --count table height).
            (dom/div
              (dom/props {:style {:max-height "40vh" :overflow-y "auto" :min-height "0"
                                  :border "1px solid var(--color-border)"
                                  :border-radius "var(--radius-sm)"}})
              (let [row-count (e/server (count docs))
                    [offset limit] (Scroll-window quiz-material-row-height row-count dom/node
                                     {:overquery-factor 1.5 :reset-key user-id})]
                (dom/props {:class "tape-scroll"
                            :style {:--count row-count
                                    :--grid-cols "1fr"
                                    :--row-height (str quiz-material-row-height "px")}})
                (dom/table
                  (dom/props {:style {:width "100%"}})
                  (e/for [i (Tape offset limit)]
                    (when-let [{:keys [id title questions]} (e/server (nth docs i nil))]
                      (dom/tr
                        (dom/props {:class (when (even? i) "row-alt")
                                    :style {:--order i
                                            :height (str quiz-material-row-height "px")}})
                        (dom/td
                          (dom/props {:style {:display "flex" :align-items "center" :gap "8px"
                                              :padding "0 4px"}})
                          (dom/label
                            (dom/props {:style {:display "flex" :align-items "center" :gap "8px"
                                                :cursor "pointer" :width "100%"}})
                            ;; Local-only (never hits the server — !scope only feeds the
                            ;; "Start quiz" command below) — still Forms5 Checkbox! for
                            ;; consistency with anki_sync_form.cljc's local-checkbox idiom.
                            ;; e/amb (not do) — Checkbox! is a tracked control sharing this
                            ;; <label> with plain text siblings.
                            (e/amb
                              (e/for [[t edit] (forms/Checkbox! id (contains? scope id))]
                                (swap! !scope (fn [s] (if (get edit id) (conj s id) (disj s id))))
                                (t))
                              (do (dom/span (dom/props {:dir "auto"}) (dom/text title))
                                (dom/span (dom/props {:style {:color "var(--color-text-secondary)"
                                                              :font-size "12px" :margin-left "auto"}})
                                  (dom/text (str questions " questions")))
                                (e/amb)))))))))))
            (dom/div
              (dom/props {:style {:display "flex" :gap "8px" :align-items "center" :margin-top "12px"}})
              (dom/label (dom/props {:style {:font-size "13px"}}) (dom/text "Questions:"))
              ;; Local-only (!count-str only feeds the "Start quiz" command below)
              ;; — Input! + inline mirror-ack, no server round-trip per keystroke.
              (e/for [[t {v :count}] (forms/Input! :count count-str :type "number" :min "1" :max "50"
                                        :class "input" :style {:width "70px"}
                                        :aria-label "Question count")]
                (reset! !count-str v)
                (t))
              (when (= mode "exam")
                (dom/label (dom/props {:style {:font-size "13px"}}) (dom/text "Minutes:"))
                (e/for [[t {v :limit}] (forms/Input! :limit limit-str :type "number" :min "1" :max "180"
                                          :class "input" :style {:width "70px"}
                                          :aria-label "Time limit in minutes")]
                  (reset! !limit-str v)
                  (t)))
              (dom/button
                (dom/props {:class "btn btn-primary" :disabled (empty? scope)})
                (dom/text (if (= mode "exam") "Start Timed Quiz" "Start quiz"))
                (let [click (dom/On "click"
                              (fn [_]
                                (let [kind @!mode
                                      n (or (parse-long (str @!count-str))
                                            (if (= kind "exam") 20 10))]
                                  {:id (str (random-uuid))
                                   :scope (vec @!scope)
                                   :kind kind
                                   :n (max 1 (min 50 n))
                                   :limit-s (when (= kind "exam")
                                              (* 60 (max 1 (min 180 (or (parse-long (str @!limit-str)) 30)))))}))
                              nil)
                      [t _] (e/Token click)]
                  (dom/props {:disabled (or (empty? scope) (some? t))})
                  (when t
                    ;; case must wait on the RESULT — a `do` is concurrent and
                    ;; would yield its constant immediately, spending the token
                    ;; and unmounting (cancelling) the Offload mid-flight.
                    (let [result (e/server
                                   (e/Offload
                                     #(start-session!* user-id (:kind click) (:scope click)
                                        (:n click) (:limit-s click))))]
                      (case result
                        (do (reset! !start-error (:error result))
                          (when-not (:error result) (reset! !session result))
                          (t)))))))
              (inline-error/InlineError start-error))))))))

(e/defn QuizActive [user-id !session session !summary !editing navigate-source!]
  (e/client
    (let [{sid :id qids :question-ids answered :answered} session
          total (count qids)
          !idx (atom answered) idx (e/watch !idx)
          !draft (atom "") draft (e/watch !draft) ; textarea mirror
          !grading? (atom false) grading? (e/watch !grading?)
          !grade-error (atom nil) grade-error (e/watch !grade-error)
          !feedback (atom nil) feedback (e/watch !feedback)
          !entity-card (atom nil) entity-card (e/watch !entity-card)
          ;; One latch for every path that ends the sitting: End quiz, Finish on the
          ;; last question, and Suspend & Skip on the last question. Without it each
          ;; path would carry its own copy of the finish call.
          !finish-req (atom nil) finish-req (e/watch !finish-req)
          finish! (fn [] (reset! !finish-req {:id (str (random-uuid))}))
          kg-bump (e/server (e/watch (us/get-atom user-id :kg-mutations)))
          qid (nth qids (min idx (dec total)) nil)
          qdata (e/server (e/Offload #(quiz-question* kg-bump user-id qid)))
          ;; Skipping the final question ends the sitting — there is nothing to
          ;; advance to, and the skip is not an answer, so the tally is unaffected.
          advance! (fn []
                     (if (>= (inc @!idx) total)
                       (finish!)
                       (do (reset! !feedback nil) (reset! !draft "")
                         (swap! !idx inc))))]
      (dom/div
        (dom/props {:data-active-session "quiz" :style panel-style})
        (if (some? finish-req)
          (do
            (dom/h3 (dom/props {:style {:font-size "16px"}}) (dom/text "Finishing…"))
            (let [counts (e/server (e/Offload #(finish-quiz!* user-id sid)))]
              (case counts ; wait on the value — do would race the transition
                (reset! !summary {:counts counts :total total}))))
          (dom/div
            ;; Cmd/Ctrl+Enter → Submit, then Next question / Finish. See QuestionTurn.
            (dom/On "keydown" modal-shell/mod-enter-click-primary! nil)
            (dom/div
              (dom/props {:style {:display "flex" :justify-content "space-between"
                                  :align-items "center"}})
              (dom/span (dom/props {:style {:font-size "13px" :color "var(--color-text-secondary)"}})
                (dom/text (str "Question " (inc idx) " / " total)))
              (dom/button
                (dom/props {:class "btn btn-sm" :aria-label "End quiz"})
                (dom/text "End quiz")
                (dom/On "click" (fn [_] (finish!)) nil)))
            (dom/h3 (dom/props {:dir "auto" :style {:font-size "16px" :margin "14px 0"}})
              (dom/text (str (:question qdata))))
            ;; One advance for both states: it clears the feedback pane and steps the
            ;; index, or finishes on the last question, so suspending after grading
            ;; moves on exactly as Next would.
            (curate/CurationBar user-id qdata advance! !editing)
            (if (nil? feedback)
              (dom/div
                ;; Forms5: Input! (tracked textarea) + Button! (tracked submit),
                ;; combined via e/amb — a `do` here would swallow whichever token
                ;; isn't last and hang that control. One inline service below:
                ;; field edits mirror into !draft and ack immediately (no server
                ;; round-trip per keystroke); the submit command grades on the server.
                (e/for [[t edit] (e/amb
                                   (forms/Input! :quiz/answer draft :as :textarea
                                     :class "input" :rows 4 :dir "auto"
                                     :placeholder "Answer in your own words…"
                                     :aria-label "Your answer"
                                     :autofocus true
                                     :style {:width "100%" :resize "vertical"})
                                   (forms/Button! [::submit]
                                     :class "btn btn-primary" :style {:margin-top "8px"}
                                     :label (if grading? "Grading…" "Submit")
                                     ;; Blank is unsubmittable: Suspend & Skip is the
                                     ;; way past a question you cannot answer.
                                     :disabled (or grading? (str/blank? (str draft)))))]
                  (if (map? edit)
                    (do (reset! !draft (:quiz/answer edit)) (t))
                    (let [answer (str/trim (str draft))]
                      (if (str/blank? answer)
                        (t) ; defence in depth — the button is disabled for this
                        (do (reset! !grading? true)
                          (reset! !grade-error nil)
                          (let [position idx
                                result (e/server
                                         (e/Offload
                                           #(grade/grade-answer! user-id sid qid position answer)))]
                            (case result ; wait on the value — do would race the token
                              (do (reset! !grading? false)
                                (reset! !grade-error (when-not (:success result)
                                                       (:error result)))
                                (when (:success result)
                                  (reset! !feedback {:result result :answer answer}))
                                (t)))))))))
                (inline-error/InlineError grade-error))
              (dom/div
                (fb/QuizFeedback (:result feedback) (:answer feedback)
                  (:entities qdata) !entity-card navigate-source!)
                (dom/button
                  (dom/props {:class "btn btn-primary" :style {:margin-top "12px"}})
                  (dom/text (if (< (inc idx) total) "Next question" "Finish"))
                  ;; Focus on mount — see QuestionTurn's Next.
                  (e/snapshot (modal-shell/focus-on-mount! dom/node))
                  (if (< (inc idx) total)
                    (dom/On "click" (fn [_]
                                      (reset! !feedback nil)
                                      (reset! !draft "")
                                      (swap! !idx inc))
                      nil)
                    (dom/On "click" (fn [_] (finish!)) nil)))))))
        ;; Sibling of the answer/feedback `if`, inside the panel div — NOT
        ;; nested in any branch: it must mount for the whole session.
        (fb/EntityCardPopover user-id !entity-card entity-card)))))

(e/defn QuizSummary [!session !summary summary]
  (e/client
    (let [{:keys [counts total]} summary
          correct (get counts "correct" 0)
          partial (get counts "partial" 0)
          incorrect (get counts "incorrect" 0)
          graded (+ correct partial incorrect)
          score (when (pos? graded) (* 100.0 (/ (+ correct (* 0.5 partial)) graded)))]
      (dom/div
        (dom/props {:style panel-style})
        (dom/h2 (dom/props {:style {:font-size "18px"}}) (dom/text "Quiz finished"))
        (dom/p (dom/props {:style {:font-size "14px"}})
          (dom/text (str "Answered " graded " of " total " — "
                      correct " correct, " partial " partial, " incorrect " incorrect"
                      (when score (str ", score " (int (+ 0.5 score)) "%")))))
        (dom/button
          (dom/props {:class "btn btn-primary"})
          (dom/text "New quiz")
          (dom/On "click" (fn [_] (reset! !summary nil) (reset! !session nil)) nil))))))

;; ---------------------------------------------------------------------------
;; Exam sitting — timed, no feedback until submitted
;; ---------------------------------------------------------------------------

;; The exam clock reads timing/start-ms — the same "epoch ms on the client, 0 on
;; the server" mark a Review turn takes. A private now-ms sat here saying exactly
;; that; two names for one reading is how the two drift.

(defn fmt-mmss
  "Seconds → m:ss."
  [s]
  (let [m (quot s 60) ss (mod s 60)]
    (str m ":" (when (< ss 10) "0") ss)))

(e/defn ExamActive
  "One exam sitting: forward-only questions, answers saved ungraded, visible
   countdown from the server's started_at (client clock only ticks display).
   Expiry auto-submits ONCE (the !submit-req atom is the latch): the current
   draft is saved if non-blank, then every saved answer grades sequentially
   and the session closes. No verdict is visible before submission.

   A blank answer can no longer be saved-and-advanced; Suspend & Skip is the escape,
   which withholds that question from future review. The frozen paper still counts
   it, so a skipped question shows as unanswered in the report."
  [user-id !session session !result-sid !editing]
  (e/client
    (let [{sid :id qids :question-ids answered :answered
           limit :time-limit-seconds elapsed :elapsed-seconds} session
          total (count qids)
          !idx (atom (min answered (dec total))) idx (e/watch !idx)
          !draft (atom "") draft (e/watch !draft)
          !now (atom (timing/start-ms)) now (e/watch !now)
          deadline (+ (timing/start-ms) (* 1000 (max 0 (- (or limit 0) (or elapsed 0)))))
          ;; e/on-unmount + let must live on BOTH peers (identical frame slots);
          ;; guarding only the JS interop keeps CLJ/CLJS frame counts in lockstep.
          ;; Wrapping e/on-unmount itself in #?(:cljs …) diverged the frames and
          ;; crashed the exam view with a frame_signal AIOOBE (modal-shell/20 rule).
          _ticker (let [iv #?(:cljs (js/setInterval (fn [] (reset! !now (js/Date.now))) 1000)
                              :clj nil)]
                    (e/on-unmount (fn [] #?(:cljs (js/clearInterval iv) :clj nil))))
          remaining (max 0 (quot (- deadline now) 1000))
          !submit-req (atom nil) submit-req (e/watch !submit-req)
          !submit-error (atom nil) submit-error (e/watch !submit-error)
          grading (e/server (e/watch (us/get-atom user-id :exam-grading)))
          kg-bump (e/server (e/watch (us/get-atom user-id :kg-mutations)))
          qid (nth qids (min idx (dec total)) nil)
          qdata (e/server (e/Offload #(quiz-question* kg-bump user-id qid)))
          ;; Skipping the last question submits the paper — the sitting is over
          ;; either way, and the skip contributes no answer.
          advance! (fn []
                     (if (>= (inc @!idx) total)
                       (when (nil? @!submit-req) (reset! !submit-req {:draft nil}))
                       (do (reset! !draft "") (swap! !idx inc))))]
      ;; Expiry latch — fires once; submit-req non-nil blocks re-entry.
      (when (and (zero? remaining) (nil? submit-req))
        (reset! !submit-req {:draft @!draft}))
      (dom/div
        (dom/props {:data-active-session "quiz" :style panel-style})
        (if (some? submit-req)
          ;; Submitted (button or expiry) — save last draft, grade everything.
          (let [[done gtotal] (get grading sid [0 nil])
                draft (:draft submit-req)
                position idx
                ;; grade-exam-session! has no :success contract of its own (a
                ;; per-answer grade failure is skipped internally), but it CAN
                ;; throw on an unexpected DB error — catch that here so a throw
                ;; can't latch "Grading…" forever with no way back.
                result (e/server
                         (e/Offload
                           #(try
                              (when-not (str/blank? draft)
                                (db/record-kg-answer! user-id sid qid position draft))
                              {:success true :counts (grade/grade-exam-session! user-id sid)}
                              (catch Exception e
                                (tel/error! {:id ::exam-grading-failed} e)
                                {:success false
                                 :error "Grading failed. Try submitting again."}))))]
            (dom/h3 (dom/props {:style {:font-size "16px"}}) (dom/text "Grading your Timed Quiz…"))
            (dom/p (dom/props {:style {:font-size "13px" :color "var(--color-text-secondary)"}})
              (dom/text (if gtotal (str done " / " gtotal " answers graded") "Preparing…")))
            (case result ; wait on the value — do would race the transition
              (if (:success result)
                (do (reset! !result-sid sid)
                  (reset! !session nil)
                  (reset! !submit-req nil))
                ;; Unlatch so the (now-expired-or-clicked) submit can retry
                ;; instead of leaving the user stuck on "Grading…" forever.
                ;; The error shows beside the answer box the unlatch brings back.
                (do (reset! !submit-error (:error result))
                  (reset! !submit-req nil)))))
          (dom/div
            ;; Cmd/Ctrl+Enter → Save & next, and on the last question Save & submit
            ;; exam. That submits the paper with no confirmation, deliberately: the
            ;; chord was typed and the button says what it does.
            (dom/On "keydown" modal-shell/mod-enter-click-primary! nil)
            (dom/div
              (dom/props {:style {:display "flex" :justify-content "space-between"
                                  :align-items "center"}})
              (dom/span (dom/props {:style {:font-size "13px" :color "var(--color-text-secondary)"}})
                (dom/text (str "Question " (inc idx) " / " total)))
              (dom/span
                (dom/props {:aria-label "Time remaining"
                            :style {:font-size "15px" :font-weight "700"
                                    :font-variant-numeric "tabular-nums"
                                    :color (if (< remaining 60)
                                             "var(--color-danger, #c62828)"
                                             "var(--color-text-primary)")}})
                (dom/text (fmt-mmss remaining)))
              (dom/button
                (dom/props {:class "btn btn-sm" :aria-label "Submit Timed Quiz now"})
                (dom/text "Submit Timed Quiz")
                (dom/On "click" (fn [_] (when (nil? @!submit-req)
                                          (reset! !submit-req {:draft @!draft})))
                  nil)))
            (dom/h3 (dom/props {:dir "auto" :style {:font-size "16px" :margin "14px 0"}})
              (dom/text (str (:question qdata))))
            (curate/CurationBar user-id qdata advance! !editing)
            ;; Forms5: Input! (tracked textarea) + Button! (tracked save), via
            ;; e/amb — never `do` here, it would swallow whichever token isn't
            ;; last and hang that control. Field edits mirror into !draft and
            ;; ack immediately (no server round-trip per keystroke); the save
            ;; command persists the answer.
            (e/for [[t edit] (e/amb
                               (forms/Input! :exam/answer draft :as :textarea
                                 :class "input" :rows 4 :dir "auto"
                                 :placeholder "Answer in your own words — graded when you submit the Timed Quiz"
                                 :aria-label "Your answer"
                                 :autofocus true
                                 :style {:width "100%" :resize "vertical"})
                               (forms/Button! [::save]
                                 :class "btn btn-primary" :style {:margin-top "8px"}
                                 :label (if (< (inc idx) total) "Save & next" "Save & submit Timed Quiz")
                                 :disabled (str/blank? (str draft))))]
              (if (map? edit)
                (do (reset! !draft (:exam/answer edit)) (t))
                (let [answer (str/trim (str draft))
                      position idx
                      last? (>= (inc idx) total)
                      r (e/server
                          (e/Offload
                            #(save-exam-answer!* user-id sid qid position answer)))]
                  (case r ; wait on the value — do would race the token
                    (do (if last?
                          (when (nil? @!submit-req)
                            (reset! !submit-req {:draft nil}))
                          (do (reset! !draft "")
                            (swap! !idx inc)))
                      (t))))))
            (inline-error/InlineError submit-error)))))))

;; ---------------------------------------------------------------------------
;; FSRS Review — a live queue of everything due today. Answers grade instantly
;; and advance the schedule (freememo.kg-grade/review-question!); a card that stays
;; due today (learning steps) is re-enqueued for this sitting. No kg_sessions row —
;; the queue is recomputed from FSRS due on every mount.
;; ---------------------------------------------------------------------------

(e/defn ReviewDone [reviewed !view]
  (e/client
    (dom/div
      (dom/props {:style {:padding "24px 8px" :text-align "center"}})
      (dom/p (dom/props {:style {:font-size "15px" :margin "0 0 6px"}})
        (dom/text (if (pos? reviewed)
                    (str "Done for today — " reviewed " reviewed.")
                    "Nothing due right now.")))
      (dom/p (dom/props {:style {:font-size "13px" :color "var(--color-text-secondary)"}})
        (dom/text "New questions and cards surface here as you generate them and as items come due."))
      (dom/div
        (dom/props {:style {:display "flex" :gap "8px" :justify-content "center" :margin-top "12px"}})
        (dom/button (dom/props {:class "btn"})
          (dom/text "Custom quiz")
          (dom/On "click" (fn [_] (reset! !view :custom)) nil))
        (dom/button (dom/props {:class "btn"})
          (dom/text "Dashboard")
          (dom/On "click" (fn [_] (reset! !view :dashboard)) nil))))))

(e/defn QuestionTurn
  "One question item's turn: the wording, the curation controls, then the answer box,
   the graded feedback, or — when the grade was refused for credits — the 1-4
   self-rating bar (freememo.quiz-card-turn/SelfRateFallback). Extracted from
   ReviewFlow so the card branch does not grow that method (`:prod` bytecode limits
   bite per method).

   `advance!` takes counted? and requeue?; `skip!` is the curation bar's
   suspend-and-skip, which is not an attempt and so never counts."
  [user-id qid !feedback feedback !draft draft !grading? grading?
   !entity-card entity-card !editing navigate-source! advance!]
  (e/client
    (let [kg-bump (e/server (e/watch (us/get-atom user-id :kg-mutations)))
          ;; e/snapshot, so a re-render — a flag toggle bumping kg-bump, say —
          ;; cannot restart the clock mid-turn. ReviewFlow's keyed frame remounts
          ;; this component per item, which is what makes the mark per-turn.
          started-at (e/snapshot (timing/start-ms))
          !grade-error (atom nil) grade-error (e/watch !grade-error)
          qdata (e/server (e/Offload #(quiz-question* kg-bump user-id qid)))
          ;; Unanswered: no tally, no return.
          skip! (fn [] (advance! false false))
          ;; Answered, then suspended: the grade counted, but a suspended question
          ;; must never be re-enqueued or it would reappear immediately.
          leave-suspended! (fn [] (advance! true false))]
      (dom/div
        ;; Cmd/Ctrl+Enter clicks whichever button is primary right now — Submit
        ;; before the grade, Next after it — so one handler serves both states with
        ;; no branch. It only sees the key while focus is inside this div, which is
        ;; why the textarea autofocuses below and the Next button focuses on mount.
        (dom/On "keydown" modal-shell/mod-enter-click-primary! nil)
        (dom/h3 (dom/props {:dir "auto" :style {:font-size "16px" :margin "14px 0"}})
          (dom/text (str (:question qdata))))
        ;; Pre-answer a suspend is a skip; post-answer the grade already counted,
        ;; so it leaves as a completed review that will not come back.
        ;; A refused grade wrote no review, so a suspend there is still a skip.
        (curate/CurationBar user-id qdata
          (if (or (nil? feedback) (some? (:self-rate feedback))) skip! leave-suspended!)
          !editing)
        (cond
          (some? (:self-rate feedback))
          (card-turn/SelfRateFallback user-id [:question qid] (:answer feedback)
            (get-in feedback [:self-rate :reference-answer]) false
            (fn [requeue?] (advance! true requeue?)) started-at)

          (nil? feedback)
          (dom/div
            ;; Forms5: Input! (tracked textarea) + Button! (tracked submit),
            ;; via e/amb — never `do` here, it would swallow whichever token
            ;; isn't last and hang that control. Field edits mirror into
            ;; !draft and ack immediately (no server round-trip per
            ;; keystroke); the submit command grades on the server.
            (e/for [[t edit] (e/amb
                               (forms/Input! :review/answer draft :as :textarea
                                 :class "input" :rows 4 :dir "auto"
                                 :placeholder "Answer in your own words…"
                                 :aria-label "Your answer"
                                 :autofocus true
                                 :style {:width "100%" :resize "vertical"})
                               (forms/Button! [::submit]
                                 :class "btn btn-primary" :style {:margin-top "8px"}
                                 :label (if grading? "Grading…" "Submit")
                                 :disabled (or grading? (str/blank? (str draft)))))]
              (if (map? edit)
                (do (reset! !draft (:review/answer edit)) (t))
                (let [answer (str/trim (str draft))]
                  (if (str/blank? answer)
                    (t) ; defence in depth — the button is disabled for this
                    (do (reset! !grading? true)
                      (reset! !grade-error nil)
                      ;; Read the clock in CLIENT scope and pass the number. Naming
                      ;; `started-at` inside the server-sited closure would make it a
                      ;; value Electric has to transfer, which is the unserializable
                      ;; crash with an empty server log (docs/electric-patterns.md).
                      (let [ms (timing/elapsed-ms started-at)
                            res (e/server
                                  (e/Offload #(review-answer!* user-id qid answer ms)))]
                        (case res ; wait on the value — do would race the token
                          (do (reset! !grading? false)
                            (reset! !grade-error (card-turn/grade-error res))
                            (reset! !feedback (card-turn/graded-feedback res answer))
                            (t)))))))))
            (inline-error/InlineError grade-error))

          :else
          (dom/div
            ;; The verdict rises in as the result of the answer. Here, not in
            ;; QuizFeedback: the dashboard history renders that too.
            (e/snapshot (motion/rise-in! dom/node))
            (fb/QuizFeedback (:result feedback) (:answer feedback)
              (:entities qdata) !entity-card navigate-source!)
            (dom/button
              (dom/props {:class "btn btn-primary" :style {:margin-top "12px"}})
              (dom/text "Next")
              ;; Focus on mount so the chord's keydown reaches the turn container,
              ;; and so plain Enter advances too — the answer box that had focus is
              ;; gone by the time this mounts.
              (e/snapshot (modal-shell/focus-on-mount! dom/node))
              (dom/On "click"
                (fn [_]
                  (advance! true (boolean (get-in feedback [:schedule :due-today?]))))
                nil))
            (inline-error/InlineError (:schedule-error feedback))))
        ;; Sibling of the answer/feedback `cond` — must mount for the whole turn.
        (fb/EntityCardPopover user-id !entity-card entity-card)))))

(e/defn ReviewFlow
  "Live FSRS due-today queue. `!queue` holds the remaining ITEM REFS; a graded item
   still due today is appended back (learning steps).

   Each turn dispatches on the ref's type: a question renders QuestionTurn, a card
   renders freememo.quiz-card-turn/CardTurn. The queue, the tally and the
   leave-the-item bookkeeping are shared — the item types differ in how they are
   asked and graded, not in how the sitting advances.

   A skipped item is dropped from the queue and not counted as reviewed — the
   `::unset` seed guard means the KG bump a suspension triggers recomputes
   `initial` without reshuffling the sitting in progress.

   With `check-card-ids`, the sitting is a check of a known idea's cards
   (plans/known-ideas.md §4.1.1): every one of them, due or not. The same
   turns grade and schedule them."
  [user-id !view !editing navigate-source! check-card-ids]
  (e/client
    (let [kg-bump (e/server (e/watch (us/get-atom user-id :kg-mutations)))
          initial (e/server (e/Offload #(if check-card-ids
                                          (card-check-queue* user-id check-card-ids)
                                          (review-queue* kg-bump user-id))))
          !queue (atom ::unset) queue (e/watch !queue)
          !feedback (atom nil) feedback (e/watch !feedback)
          !draft (atom "") draft (e/watch !draft)
          !grading? (atom false) grading? (e/watch !grading?)
          !reviewed (atom 0) reviewed (e/watch !reviewed)
          !entity-card (atom nil) entity-card (e/watch !entity-card)]
      (dom/div
        (dom/props {:data-active-session "quiz" :style panel-style})
        (dom/div
          (dom/props {:style {:display "flex" :justify-content "space-between"
                              :align-items "center"}})
          (dom/h2 (dom/props {:style {:font-size "18px" :margin "0"}}) (dom/text "Review"))
          (dom/div
            (dom/props {:style {:display "flex" :gap "6px"}})
            (dom/button (dom/props {:class "btn btn-sm"})
              (dom/text "Custom quiz")
              (dom/On "click" (fn [_] (reset! !view :custom)) nil))
            (qd/ReviewHistoryButton !view)))
        (cond
          (= ::unset queue) (do (reset! !queue (vec initial)) nil)
          (empty? queue) (ReviewDone reviewed !view)
          :else
          (let [item (first queue)
                remaining (count queue)
                ;; Every way out of the current item goes through here, so the drop
                ;; and the answer-box reset cannot drift between them.
                ;; `counted?` — the learner answered it, so it belongs in the
                ;; sitting's tally; a skip did not and must not inflate it.
                ;; `requeue?` — bring it back later today (FSRS learning steps).
                advance! (fn [counted? requeue?]
                           (let [head (first @!queue)]
                             (when counted? (swap! !reviewed inc))
                             (reset! !feedback nil)
                             (reset! !draft "")
                             (swap! !queue
                               (fn [q]
                                 (let [rest-q (into [] (rest q))]
                                   (if requeue? (conj rest-q head) rest-q))))))]
            (dom/div
              (dom/props {:style {:font-size "13px" :color "var(--color-text-secondary)"
                                  :margin "10px 0"}})
              (dom/text (str remaining (if check-card-ids " left, " " due, ")
                          reviewed " reviewed")))
            ;; Frame isolation, keyed on the item AND the tally. Every turn-local
            ;; atom (a card's revealed?/draft) must start fresh on the next item, and
            ;; the item ref alone is not enough: requeueing the only card in the queue
            ;; leaves the same ref at the head, which would keep a revealed answer
            ;; revealed. The tally changes on every answered exit, so the pair always
            ;; changes. Skips do not bump it, but they do drop the item, so the ref
            ;; changes instead.
            ;;
            ;; The body reads the frame's OWN key, never the outer `item`. The outer
            ;; value changes before the old frame unmounts, so a card frame reading it
            ;; was handed the next item — a question — and ran card-turn* with no ord,
            ;; which crashed the server process (NPE in db/live-ord?).
            (e/for-by identity [[turn-item _] [[item reviewed]]]
              (if (= :card (first turn-item))
                ;; A rating or a graded answer counts; the skip is reachable only when
                ;; the card has vanished, and must not inflate the tally.
                (card-turn/CardTurn user-id turn-item !feedback feedback
                  (fn [requeue?] (advance! true requeue?))
                  (fn [] (advance! false false)))
                (QuestionTurn user-id (second turn-item) !feedback feedback !draft draft
                  !grading? grading? !entity-card entity-card !editing
                  navigate-source! advance!)))))))))

(defonce !pending-preset
  ;; Palette → QuizPage handoff ({:mode "quiz"|"exam"} or {:view :history}),
  ;; and a known idea's check ({:card-ids [...]}, plans/known-ideas.md §4.1),
  ;; set by GlobalQuizInvokers, consumed ONCE on QuizPage mount. A resumable
  ;; session still outranks a mode preset (cond order below).
  (atom nil))

;; Plain fn (NOT inside an e/defn reactive body) so the cljs-only nested calls
;; don't compile to client-only reactive nodes the server lacks. An inline
;; #?(:cljs (first (swap-vals! …)) :clj nil) in QuizPage's let diverged the
;; CLJ/CLJS frame slot counts (client > server → frame_signal AIOOBE on /quiz).
;; Same platform-split-behind-a-defn shape as freememo.turn-timing/start-ms.
#?(:cljs
   (defn consume-pending-preset! []
     (first (swap-vals! !pending-preset (constantly nil)))))

(e/defn GlobalQuizInvokers
  "Headless; mounted once in Main. Publishes the invokers that make the
   global quiz :nav commands available from every tab (command-bus requires
   an invoker for :exec :ui-button availability)."
  [navigate!]
  (e/client
    (bus/publish-invoker! :start-quiz
      (fn [] (reset! !pending-preset {:mode "quiz"}) (navigate! :quiz)))
    (bus/publish-invoker! :start-exam
      (fn [] (reset! !pending-preset {:mode "exam"}) (navigate! :quiz)))
    (bus/publish-invoker! :quiz-history
      (fn [] (reset! !pending-preset {:view :history}) (navigate! :quiz)))
    (e/on-unmount (fn []
                    (bus/retract-invoker! :start-quiz)
                    (bus/retract-invoker! :start-exam)
                    (bus/retract-invoker! :quiz-history)))))

(e/defn QuizPage [user-id navigate!]
  (e/client
    (let [[segment route-id] r/route
          session-id (when (= "session" (some-> segment str)) (some-> route-id str parse-long))
          preset (consume-pending-preset!)
          resume (e/server (e/Offload #(active-session* user-id session-id)))
          !session (atom ::unset) session (e/watch !session)
          !summary (atom nil) summary (e/watch !summary)
          !result-sid (atom nil) result-sid (e/watch !result-sid)
          ;; The question being edited, hoisted here so one modal serves all three
          ;; flows — the flows differ in how they advance, not in how they edit.
          !editing (atom nil)
          ;; Landing is the dashboard; an explicit start-quiz/start-exam invoker
          ;; (preset :mode) jumps to the custom setup, and the history preset lands
          ;; on the dashboard it was folded into. A check (preset :card-ids,
          ;; plans/known-ideas.md §4.1) opens the review over those cards.
          !view (atom (cond (:card-ids preset) :review
                            (:mode preset) :custom
                            :else :dashboard))
          view (e/watch !view)
          ;; Cleared when the dashboard starts a plain Review, so only the first
          ;; sitting after a check preset is the check.
          !check-card-ids (atom (:card-ids preset)) check-card-ids (e/watch !check-card-ids)
          ;; Fact provenance in feedback navigates to the source document page —
          ;; the shortest route from "this question is wrong" to the material.
          navigate-source! (fn [topic-id page]
                             (navigate! :viewer (nav/nav-topic topic-id :quiz page)))]
      (curate/QuestionEditorModal user-id !editing)
      (cond
        ;; A check does not resume an open session for this mount. The session
        ;; stays in the database and resumes on the next visit with no preset
        ;; (plans/known-ideas.md §4.1.2).
        (= ::unset session) (do (reset! !session (when-not (:card-ids preset) resume)) nil)
        (some? result-sid) (qd/SessionResult user-id result-sid !result-sid)
        (some? summary) (QuizSummary !session !summary summary)
        (some? session) (if (= "exam" (:kind session))
                          (ExamActive user-id !session session !result-sid !editing)
                          (QuizActive user-id !session session !summary !editing navigate-source!))
        (= :custom view) (QuizSetup user-id !session (:mode preset) !view)
        (= :review view) (ReviewFlow user-id !view !editing navigate-source! check-card-ids)
        :else (qd/QuizDashboard user-id
                (fn [] (reset! !check-card-ids nil) (reset! !view :review))
                (fn [] (reset! !view :custom))
                navigate-source!)))))
