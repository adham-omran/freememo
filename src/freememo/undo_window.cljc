(ns freememo.undo-window
  "How long a person can undo a delete, or another action in the undo log.

   This is the only definition. Each query, each purge, each check of the deadline
   and each text of the app reads it. `undo_window_test` finds a second one.

   The server decides: `freememo.db` compares the time of an entry with the clock of
   the database. Both apps share that one window, the Electric app and the browser app. A
   Local Install has a log and a window of its own, from the release that it runs.

   Three texts cannot read this namespace. `freememo.legal-copy` and
   `freememo.landing-copy` have no requires, so `undo_window_test` compares them. The
   browser app is JavaScript, and a Node test of its own compares it.

   No requires, so both peers and the tests load it.")

(def hours
  "The length of the window. A change also needs a new date in
   `legal-copy/privacy-updated`, because the privacy policy names the length."
  24)

(def label
  "The length as a person reads it, for example in \"You can undo for 24 hours.\""
  (str hours " hours"))

(def ended
  "What an undo says after the window."
  (str "The " hours "-hour recovery window has ended."))

(def start-sql
  "SQL for the start of the window. An entry can be undone while its `occurred_at` is
   later. A purge takes the entries with an earlier one."
  (str "now() - interval '" hours " hours'"))
