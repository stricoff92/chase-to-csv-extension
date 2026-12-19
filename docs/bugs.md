# Known bugs

Found in a code review on 2026-12-19. Not yet fixed.

## High

### 1. The readme's example exclude filter drops every transaction
`src/content_scripts/chase.js:865-869` (`processRow`)

With empty `AND`, `filter(...).length == filt.AND.length` evaluates to `0 == 0`, which is true. With empty `OR`, `|| filt.OR.length == 0` is also true. So `{"TYPE":"exclude","AND":[],"OR":[]}` excludes every row. The readme shows exactly this as an example config, so anyone who copies it gets an empty CSV.

**Fix:** treat an exclude filter whose `AND` and `OR` are both empty as a no-op. Also correct the readme example.

### 2. Filter values aren't normalized
`chase.js:408` (account filters), `chase.js:860` (transaction filters)

The description or account name is lowercased and has its whitespace stripped, but the filter values are compared as typed. A filter like `"Online Transfer"` or `"SMITH"` never matches, and nothing tells the user. The user guide says matching ignores spaces and case.

**Fix:** apply the same `toLowerCase().replace(/\s/g, "")` to every filter value.

### 3. Version check compares versions as floats
`src/popup/popup.js:11` (`validateExtensionVersion`)

`parseFloat("1.10")` is `1.1`, which is less than `1.9`. Once the version reaches 1.10, users on 1.9 are no longer told to update. The current version is 1.7.

Related: if the fetch to raw.githubusercontent.com fails (offline, rate-limited, blocked), the popup refuses to load at all.

**Fix:** compare the dot-separated parts as integers. Consider allowing use with a warning when the check can't reach GitHub.

### 12. One unparseable amount silently kills the whole scrape
`chase.js:705` (`scrapeTransactionData`)

`parseChaseAmountStringToCents(amountText)` runs outside the try/catch around `processRow`. An amount cell like `Pending` or `—` throws, and because it's inside the async `setTimeout` recursion it becomes an unhandled rejection. No CSV is downloaded, nothing is alerted, and `running` stays true. Other throws in the same recursion behave the same way (`validateTransactionTableHasExpectedColumnHeaders`, and `validateRowsStartWithColumnHeadersRow` in `scrapeBalanceData`).

**Fix:** move the amount parse inside the try so the row goes to notices. Wrap each recursion step so any failure alerts the user and resets `running`.

### 13. Balance report skips accounts hidden behind "see all accounts"
`chase.js:964` (`createBalanceCSVLoopAccounts`)

`scrapeData` calls `canViewMoreAccounts()` and `clickSeeAllAccountsLinkIfItsThere()` before reading rows. The balance loop doesn't, so it only walks the rows shown by default. Missing accounts aren't mentioned in the notices.

**Fix:** copy the expand-and-retry block from `scrapeData` (around `chase.js:415`).

### 14. Balance report can report a balance from after the end date
`chase.js:1146` (`scrapeBalanceData`)

`if(isLastRow || (rowDateObj <= endDateObj))` takes the last loaded row's balance even when it's dated after `endDate` (account opened after the end date, or "see more" ran out). That balance includes later transactions, and nothing flags it.

**Fix:** only accept a row dated on or before `endDate`. Otherwise add a WARNING notice and leave the balance blank or skip the account.

### 15. An empty plug account ID produces an unbalanced CSV
`src/popup/popup.js:326`

`plugAccountId` falls back to `""` and is never validated, so every offset row is written with a blank account column.

**Fix:** require it in the popup's `errors` and check it against `[A-Za-z0-9]+`.

## Medium

### 4. Cancel doesn't stop the balance report
`chase.js:928` (`createBalanceCSVLoopAccounts`), `chase.js:1001` (`scrapeBalanceData`)

Neither function checks the `running` flag, so the balance loop keeps visiting accounts after Cancel. The transaction scrape (`scrapeData`) does check it, but only between accounts.

**Fix:** call `getRunning()` at the top of `createBalanceCSVLoopAccounts` and stop if it's false.

### 5. CSV output has no escaping, and `#` truncates the file
`chase.js:490-491` (`downloadCSVOutput`), `chase.js:1146-1147` (`outputBalanceReportCSV`), `src/page/account-table.js` (export)

Rows are joined with `,` with no quoting, and the data URI is built with `encodeURI`, which doesn't encode `#`. A `#` in any value is read as a URL fragment and cuts the file off there. A `,` shifts the columns. Likely sources: user `prefixColumns`, and the account name (`rowHeaderText`) in the balance CSV. The `.txt` notices download already uses `encodeURIComponent` and isn't affected.

**Fix:** quote and escape fields (RFC 4180) and use `encodeURIComponent`, or build a `Blob` and use `URL.createObjectURL`.

### 6. Default dates are computed in UTC
`popup.js:186`, `popup.js:256`

"Today" comes from `new Date().toISOString().slice(0, 10)`, which is the UTC date. In a US evening that's already tomorrow. The default balance end date can be a day ahead, and on the last day of a month the default "previous month" range can land on the wrong month.

**Fix:** build the date string from the local `getFullYear()`, `getMonth()` and `getDate()`.

Related: the reverse also happens. `abbreviateDescription` (memo MM/DD) and the health check's row confirmation call `toISOString()` on local-midnight dates, which shifts the date back a day for users ahead of UTC.

### 16. Refreshing the tab doesn't reset `running`
`chase.js:114` (`main`)

CLAUDE.md calls a refresh the universal reset, but `main()` never clears `running`. After refreshing a hung run, every Start / Balance / Health Check hits `if(isRunning) return;` and silently does nothing until the user clicks Cancel.

**Fix:** set `running: false` on load (and notify the popup), or have the start handlers ignore a stale flag.

### 17. Any extra CSV column empties the output
`popup.js:425`

The popup only checks that the four required columns are present. `processRow` / `processPlugRow` throw `unknown CSV column` for anything else, which is caught per row and sent to notices, so every transaction is dropped and an empty `results-*.csv` downloads.

**Fix:** in the popup, reject any `csvRows` entry not in `REQUIRED_CSV_COLUMNS`, and reject duplicates.

### 18. Polls retry forever
`chase.js:330` (`openAccountDetailsModal`), `chase.js:351`/`376` (`getChaseAccountNumberFromModal`), `chase.js:391` (`waitForElement`)

None of these polls has an attempt or time limit. A small markup change (e.g. an extra line in the account-number popup, since it requires exactly 4 lines) makes a run spin forever with only debug logs.

**Fix:** add a time limit that alerts, resets `running`, and suggests the Health Check. Loosen the account-number check to find "Account number" and take the next numeric line.

## Low

### 7. Leap-year table runs out in 2060
`popup.js:83` (`getDefaultStartEndDate`)

Leap years are a hard-coded list. After 2060 the date inputs stop autofilling. The function also returns 30 or 31 days from a hand-written month table.

**Fix:** use `new Date(year, month, 0).getDate()` for the last day of the month.

### 8. Mapping CSV import crashes on malformed rows
`src/page/account-table.js` (import handler)

`vals[1].trim()` throws on a row with only one column. Duplicates inside the imported file itself aren't detected either (it only checks against existing rows).

### 9. "Export to CSV" crashes when there's no mapping
`src/page/account-table.js` (export handler)

`results.data` is `undefined` until a mapping has been saved, so `data.unshift` throws.

**Fix:** default to `results.data || []`.

### 10. The async message listener breaks `sendResponse`
`chase.js:131`

The `onMessage` listener is `async`, so it returns a Promise rather than `true`. Chrome closes the response channel, and the `sendResponse(true)` after an `await` is dropped. The popup's callbacks still run (with `chrome.runtime.lastError` set), so this is harmless today, but it's fragile.

**Fix:** use a non-async listener that `return true`s and runs async work inside it.

### 11. Duplicate account names would be skipped
`chase.js:396`, `chase.js:944`

Visited accounts are tracked by row header text in `linksClicked`. Two sub-accounts with identical display text (name plus last 4 digits) would cause the second one to be skipped. This is unlikely, but the account number would be a safer key.

### 19. Compare tool shows the wrong sign when the base amount is negative
`src/page/compare-csvs-data-builder.js:3` (`calculatePercentDelta`)

It divides by `base`, and money movement is often negative. Base -$100 → current +$100 shows -200% in red, though movement rose. The top/bottom sort is wrong for these accounts too.

**Fix:** divide by `Math.abs(base)`.

### 20. Compare tool breaks on CSVs re-saved in Excel
`src/page/compare-csvs.js:10` (`csvToArray`)

It splits on `\n`, doesn't strip `\r`, and doesn't skip blank lines. A trailing newline becomes a fake `undefined` account. With CRLF line endings, if `account` is the last column, no account IDs match.

**Fix:** split on `/\r?\n/` and skip empty or short lines.
