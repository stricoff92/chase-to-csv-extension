# CLAUDE.md

Chrome MV3 extension ("Bank to CSV"). It runs inside the logged-in chase.com portal, drives the UI to visit each sub-account, maps each Chase account number to an accounting-system ID, and downloads a journal-entry CSV for import.

## Stack / workflow
- Vanilla JS, no build, no deps, no package.json, no automated tests. `src/static/sortable/` is vendored, so don't edit it.
- Run it with `chrome://extensions` → Load unpacked → repo root. After any change, reload the extension **and** refresh the chase tab.
- Only test is the in-page **Health Check** (`TESTS` in `chase.js`), run against the live site. It needs ≥5 sub-accounts and asks the user to confirm values.
- Distribution: users `git pull` master (GitHub Desktop) and reload. `master` is the release channel.
- **Release = bump `manifest.json` `version`.** On open, the popup fetches master's manifest from raw.githubusercontent and refuses to load if the remote version is newer, or if the fetch fails. The comparison uses `parseFloat`, so `1.10` < `1.9`. Keep versions float-comparable (e.g. 1.8, 1.9, 2.0).
- `chase-to-csv-user-guide.html` is end-user docs (~1MB of inline base64 images). Don't read it whole.

## Layout
- `src/content_scripts/chase.js`: everything that touches Chase: scrape, balance report, health check, CSV download.
- `src/popup/popup.{html,js}`: control panel. Validates the form, persists settings, sends start events to the active chase tab.
- `src/page/account-table.*`: CRUD/import/export for the Chase↔accounting ID map.
- `src/page/compare-csvs*`: offline comparison of two generated CSVs (base vs current). Shows cliffs, outflows over a threshold, and % changes. Ignores the plug account.
- `src/background.js`: only resets `onPage`/`running` on install.
- `src/keys.md`: storage keys and message events. Keep it updated.
- `docs/bugs.md`: known, unfixed bugs. Remove an entry when you fix it.

## State (`chrome.storage.local`)
- `data`: `[[chaseAccountNumber, accountingId], ...]`. The only copy of the mapping (export it before risky changes). IDs are `[A-Za-z0-9]+` and unique on both sides.
- `onPage`, `running`: popup UI state. `running=false` is the cancel signal.
- Popup settings, stored as JSON strings: `csvColumns`, `prefixColumns`, `previousTransactionFilter`, `previousAccountFilter`, `plugAccountId`. Plus `lastRun*`.

## How the scraper works (`chase.js`)
- On load it polls for the account table (`mds-data-table-for-accounts`, 20s timeout) and sets `onPage`.
- Popup sends `scrapeStarted` | `BalanceScrapeStarted` | `healthCheckStarted` via `chrome.tabs.sendMessage`. Content sends `progressBar`, `debugMessage` (every `log()`), and `*Stopped` back.
- A run is a `setTimeout` recursion over one mutable `scrapeKwargs` object. Cycle: `scrapeData` picks the next row not in `linksClicked` (keyed by row header text) → clicks it → opens the "account & routing number" modal to read the full account number → `scrapeTransactionData` → `clickAccountsButton()` (breadcrumb) → back to `scrapeData`. When no rows are left it downloads `results-<ts>.csv` plus a `.txt` notices log.
- Transaction pages: clicks "continue with activity" interstitials, waits for the loader, clicks "see more" until the oldest row is before `startDate`. Rows with a blank date inherit the previous row's date.
- Every transaction emits **two rows**: the mapped account, plus a negated offset to `plugAccountId`. Amount > 0 is dr on the account and cr on the plug. Columns come from `csvRows` (must contain `account, memo, dr, cr`), preceded by static `prefixColumns`.
- Memo = `abbreviateDescription`: last name (first word of the row header), MM/DD, then a check #, an `IND ID:`/USCIS id, or the first 15 alphanumeric characters of the description.
- Amounts are parsed to integer cents (handles the U+2212 minus and the duplicated a11y text after `\n`).
- Filters match against the lowercased, whitespace-stripped description or account name. Filter values are **not** normalized, so they must be written lowercase with no spaces. Filtered-out rows `throw` and the message ends up in notices (exceptions are used as control flow).

## Chase DOM gotchas
- Chase uses `mds-*` web components: most lookups go through `.shadowRoot` chains (modal, breadcrumb, account table).
- Add selectors to the `elementSelectors` map; don't inline them. Transaction cells are positional (`th`=date, `td:nth-of-type(1|3|4)`=desc/amount/balance), guarded by `validateTransactionTableHasExpectedColumnHeaders` (Date, Description, Type, Amount, Balance).
- When Chase changes markup, the fix is almost always a selector, shadow-root path, or header-text update. Have the user run the Health Check to confirm.

## Conventions
- CSV is built with `join(',')`, no quoting, and wrapped in `encodeURI` (a `#` or `,` in a value breaks the output). Keep emitted values comma- and `#`-free, or switch to proper escaping and `encodeURIComponent`.
- Use `alert`/`confirm` for user-facing errors. The scraper runs in the page, so refreshing the tab is the universal reset.
