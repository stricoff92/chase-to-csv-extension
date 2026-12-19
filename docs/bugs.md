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
