# FreeMemo

FreeMemo helps you remember what you read. Import a PDF, EPUB, web article, or notes. Keep the passages that matter, then turn them into practice questions or flashcards that link back to the source.

## Get FreeMemo

- **Web** — [Use FreeMemo in your browser](https://freememo.net/).
- **Chromium** — [Install FreeMemo Web Capture](extensions/chrome/README.md#install) to save pages, selections and PDFs.
- **Desktop** — [Download the latest release](https://github.com/adham-omran/freememo/releases/latest). Under **Assets**, choose the installer for your computer.

| System | Installer |
| --- | --- |
| macOS (Apple silicon) | `.dmg` |
| Windows (x64) | `.msi` |
| Debian or Ubuntu (x64) | `.deb` |

## How it works

1. **Read in stages.** Save useful passages as you read. The reading queue brings material back when it is due and shows higher-priority items first.
2. **Practice from memory.** Answer questions in your own words and get AI feedback on what you missed. FreeMemo uses FSRS-6 to schedule review.
3. **Use your own Anki collection.** Generate and edit flashcards from your reading. If you use Anki, sync the cards through AnkiConnect and review them on your Anki schedule.

FreeMemo can turn scanned pages into editable text and import PDFs from Zotero.

## Technical details

FreeMemo uses Hyperfiddle Electric v3, Clojure, and PostgreSQL. AI features use OpenRouter. You can self-host with [Docker Compose](docker-compose.selfhost.yml) and the [example configuration](.env.example).

The source code uses the [MIT No Attribution license](LICENSE).

FreeMemo uses DB-IP Lite to estimate your country from your IP address. Credit purchases show prices in Iraqi dinars for Iraq and US dollars elsewhere. The database license requires credit to the provider. [IP Geolocation by DB-IP](https://db-ip.com/)
