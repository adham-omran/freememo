(ns freememo.jvm-locale
  "One locale for the JVM on every computer (plans/jvm-locale-pin.md).

   The JVM takes its default locale from the operating system. `format`,
   `str/lower-case`, `str/upper-case` and a date pattern all read it. On a
   Persian or Arabic Windows, `%d` writes ۱۲۳ and not 123. On a German one,
   `%.2f` writes a comma. On a Turkish one, `(str/lower-case \"TITLE\")` is
   \"tıtle\". Text that a program reads (SQL, JSON, a stored date, a file name)
   then breaks. A Local Install runs on the student's computer, so it gets
   every locale.

   The app writes English text and Western digits, so each entry point pins
   the default to en-US before it does anything else. en-US is the locale of
   the dev computers, the tests and the server image. `Locale/ROOT` is not the
   same: it writes \"Dec\" where a `MMMM` pattern writes \"December\" in en-US.

   A new `-main` calls `pin!` first. `jvm-locale-test` checks that.

   NO requires: the Local Install launcher loads this namespace before the
   server namespaces, and its own requires stay light."
  (:import [java.util Locale]))

(defn pin!
  "Post: en-US is the default locale of this JVM, for formatting and for
         display. Idempotent."
  []
  (Locale/setDefault Locale/US)
  nil)
