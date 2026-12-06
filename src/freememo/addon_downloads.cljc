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

(def ^:private repo-raw-base
  "https://github.com/adham-omran/freememo/raw/refs/heads")

(def branch
  "The GitHub branch that the download links name."
  "unstable")

(defn- dist-url [dir file-name]
  (str repo-raw-base "/" branch "/extensions/" dir "/dist/" file-name))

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

(def ^:private zotero-feed-base
  (str "https://raw.githubusercontent.com/adham-omran/freememo/" branch "/extensions/zotero/"))

(def zotero-update-feed-url
  "The manifest's `update_url`: the Update Feed on `unstable`."
  (str zotero-feed-base "updates.json"))

(def zotero-update-link
  "The feed's `update_link` for the current version: the same `.xpi` as `zotero-url`."
  (str zotero-feed-base "dist/" zotero-file-name))
