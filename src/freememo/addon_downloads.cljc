(ns freememo.addon-downloads
  "Where Settings sends a user to download each add-on: FreeMemo Web Capture
   (Settings → Browser Extension) and FreeMemo for Zotero (Settings → Zotero).

   Each URL names the add-on file committed under `extensions/<dir>/dist/` in
   the public GitHub repository. The file name follows the add-on's
   `build.sh`, which hardcodes the NAME and embeds the manifest `version`, so
   moving an add-on's source moves only the path. Bump the version here when
   the add-on's `manifest.json` version changes. `addon_downloads_test` fails
   until they agree and the file is in `dist/`.

   `/raw/`, not `/blob/` or `/tree/`: GitHub then serves the binary, so the
   browser saves the file instead of rendering GitHub's HTML page about it.

   `unstable`, not `main`: each Release publishes the scrubbed `unstable` to
   GitHub, and freememo.net runs it. `main` is frozen, so a file added after it
   froze is a 404 there (ADR-0009,
   `plans/put-the-correct-link-to-the-zotero-extension.md` D3).

   Plain public defs, so both peers and the test read them.")

(def ^:private repo
  "The public GitHub repository that serves the add-on files."
  "adham-omran/freememo")

(def ^:private branch
  "The GitHub branch that the download links and the Update Feed name."
  "unstable")

(defn- dist-path
  "The path of an add-on file in the repository."
  [dir file-name]
  (str "extensions/" dir "/dist/" file-name))

(defn- dist-url [dir file-name]
  (str "https://github.com/" repo "/raw/refs/heads/" branch "/" (dist-path dir file-name)))

(def web-capture-version "0.1.0")

(def web-capture-file-name
  (str "freememo-web-capture-" web-capture-version ".zip"))

(def web-capture-url
  "The FreeMemo Web Capture `.zip` for Chrome."
  (dist-url "chrome" web-capture-file-name))

(def zotero-version "0.1.2")

(def zotero-file-name
  (str "freememo-zotero-plugin-" zotero-version ".xpi"))

(def zotero-url
  "The FreeMemo for Zotero `.xpi`."
  (dist-url "zotero" zotero-file-name))

;; The Update Feed of FreeMemo for Zotero (ADR-0009). Zotero fetches it from the
;; manifest's `update_url`, and installs the highest `version` that the feed lists.
;; Zotero reads it from `raw.githubusercontent.com`, not the `/raw/` redirect the
;; download button uses. `addon_downloads_test` checks the manifest and
;; `extensions/zotero/updates.json` against these.

(def ^:private raw-content-base
  (str "https://raw.githubusercontent.com/" repo "/" branch "/"))

(def zotero-update-feed-url
  "The manifest's `update_url`: the Update Feed on `unstable`."
  (str raw-content-base "extensions/zotero/updates.json"))

(def zotero-update-link
  "The feed's `update_link` for the current version: the same `.xpi` as `zotero-url`."
  (str raw-content-base (dist-path "zotero" zotero-file-name)))
