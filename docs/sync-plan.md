# Plan: sync the lookup table and settings with `chrome.storage.sync`

Status: proposed, not started.

## Goal

The client uses the extension on more than one computer and doesn't want to export and import the lookup table and scraper settings each time. One person uses the extension, and they have a Google account.

## Decision

Move the lookup table and the scraper settings from `chrome.storage.local` to `chrome.storage.sync`. Chrome syncs that storage through the user's Google account, so there's no server, no cost and no new login.

Alternatives we considered and rejected:
- **Our own web service:** costs money and needs hosting, auth and a management UI.
- **A private GitHub repo with a token:** too complex.
- **One sync item per mapping:** works, but caps out around 500 accounts (sync allows 512 items).
- **Filling items one after another:** deletes leave gaps, which then need compaction and rebalancing.

Requirements for the user: Chrome signed into their Google account, with sync on, including **Extensions**. If they aren't signed in, `chrome.storage.sync` acts like `chrome.storage.local`, so the extension still works on that machine and simply doesn't sync.

Privacy: Google stores the data, encrypted. If the user sets a sync passphrase in Chrome's sync settings, it's end-to-end encrypted. The client should know this.

## `chrome.storage.sync` limits

| Limit | Value | What it means for us |
|---|---|---|
| `QUOTA_BYTES` | 102,400 total | About 3,500–4,000 mappings. This is the real ceiling. |
| `QUOTA_BYTES_PER_ITEM` | 8,192 (key + JSON value) | Bucket size, see below |
| `MAX_ITEMS` | 512 | 64 buckets plus about 10 settings keys |
| `MAX_WRITE_OPERATIONS_PER_MINUTE` | 120 | Batch writes into one `set()` call |
| `MAX_WRITE_OPERATIONS_PER_HOUR` | 1,800 | Same |

Reads are served from a local copy and never wait on the network. Only writes count against the rate limits.

## Storage layout

### Lookup table: 64 hash buckets

```
"m:0"  → { "123456789": "ABC123", "555000111": "XYZ9" }
"m:1"  → {}
...
"m:63" → { ... }
```

- A mapping's bucket is `"m:" + (fnv1a32(bankId) % 64)`. Each mapping always lives in exactly one bucket, and it never moves.
- With about 200 accounts that's about 3 mappings and about 100 bytes per bucket. When sync storage is full, the average bucket is about 1.6KB, so an uneven hash can't push one past 8KB.
- **The hash function and `BUCKETS = 64` must never change.** If either ever has to change, use a new key prefix (for example `m2:`) and migrate with `replaceAll`.
- All 64 bucket keys always exist. An empty bucket is `{}`, and we never call `remove`. Every write is then a single `set()` call.
- Because bank IDs are object keys, the order of rows is lost. `getAll()` returns rows sorted by bank ID so the table always shows them in the same order.

### Settings

These move to sync, each as its own key, unchanged (they're already JSON strings):
`csvColumns`, `prefixColumns`, `previousTransactionFilter`, `previousAccountFilter`, `plugAccountId`, `lastRunCompleted`, `lastRunFrom`, `lastRunTo`.

`lastRun*` syncs as well, so the popup shows the last run whichever machine did it.

### Stays in `chrome.storage.local`

`onPage` and `running`. They describe one tab on one machine. `running=false` is the cancel signal, and if it synced, one machine could cancel or confuse a run on another.

## The abstraction: `src/storage/store.js`

This is a plain script (not an ES module) that defines globals, in the same style as the rest of the codebase. It's the only file that touches `chrome.storage.sync` for these keys.

```js
const MappingStore = {
    async getAll(),                  // → [[bankId, accId], ...] sorted by bankId
    async getMap(),                  // → Map(bankId → accId), for the scraper
    async add(bankId, accId),        // throws Error listing what's already in use
    async remove(bankId),
    async replaceAll(rows),          // import / clear: rebuilds all 64 buckets in ONE set()
    async usage(),                   // → { bytes, quota } from sync.getBytesInUse
};

const SettingsStore = {
    async get(keys),                 // wraps chrome.storage.sync.get
    async set(obj),                  // wraps chrome.storage.sync.set: ONE call per save
};
```

Details:
- **add:** call `getAll()`, check that neither the bank ID nor the accounting ID is already in use (anywhere, not just in this bucket), then read the target bucket, add the pair and `set` that one bucket.
- **remove:** read the bucket, delete the key, `set` the bucket.
- **replaceAll:** check the rows for duplicates and invalid IDs, place every row in its bucket, then `set` all 64 keys in one call. Clearing the table is `replaceAll([])`.
- **Errors:** wrap the callback API in Promises and reject on `chrome.runtime.lastError`, for example when over quota. Callers show it with `alert`.
- **Concurrency:** if two machines write the same bucket at the same moment, the last write wins. With one user and 64 buckets that's acceptable, and we won't handle it.
- **Live refresh (optional):** the account-table page listens to `chrome.storage.onChanged` for `area === "sync"` and `m:*` keys, and re-renders. That covers data arriving from another machine while the page is open.

## Changes by file

| File | Change |
|---|---|
| `manifest.json` | Add a fixed `"key"` (see Migration). Add `src/storage/store.js` to `content_scripts.js` **before** `chase.js`. Bump `version` to `1.9`. |
| `src/storage/store.js` | New, as described above. |
| `src/content_scripts/chase.js` | `getLookupTable()` → `MappingStore.getMap()`. `updateLastRunData()` → `SettingsStore.set()`. `running` calls stay on `local`. |
| `src/popup/popup.html` | Load `store.js` before `popup.js`. |
| `src/popup/popup.js` | Split the `onLoadKeys` read into `local` (`onPage`, `running`) and `SettingsStore` (everything else). Replace the five separate settings `set` calls in the start handler with **one** `SettingsStore.set({...})`. |
| `src/page/account-table.html` | Load `store.js` before `account-table.js`. |
| `src/page/account-table.js` | Render, add, delete, export, import and clear all go through `MappingStore`. The usage bar uses `MappingStore.usage()` against `chrome.storage.sync.QUOTA_BYTES`. Import keeps its current validation and also catches duplicates inside the file (it doesn't today). |
| `src/page/compare-csvs.html` / `.js` | Load `store.js`. `getBankToAccountingMapping()` → `MappingStore.getAll()`. Preload settings → `SettingsStore.get()`. |
| `src/background.js` | No change (it only resets `onPage`/`running` in local). |
| `src/keys.md` | Split into "sync keys" and "local keys". Document the `m:N` buckets and the hash. |
| `CLAUDE.md` | Update the State section. |
| `docs/changelog.md` | 1.9 entry, including the user's migration steps. |

## Migration (important)

**Adding `"key"` to the manifest changes the extension's ID on every existing install.** Chrome ties storage to the ID, so after the update the extension **can no longer see the current `local` data** (the mapping and the settings). That's unavoidable: an unpacked extension's current ID comes from its folder path, and no key can reproduce it. We need the fixed key because without it each computer's clone gets a different ID and sync never connects them.

The client is the only user, so a manual migration is the simplest approach.

1. **Before pulling 1.9**, on the main computer: open the lookup table and click **Export to CSV**. In the popup, copy the contents of the filter, column and prefix fields, and note the plug account ID, somewhere safe.
2. Pull 1.9 and reload the extension. It now has its new fixed ID and empty storage.
3. Import the CSV on the lookup table page. Paste the settings back into the popup and run (or start) a scrape so they're saved.
4. On every other computer: make sure Chrome is signed in with sync on, pull 1.9 and reload. The table and settings arrive by themselves, usually within seconds.

No code is needed to migrate `local` data, because the new ID can't read it.

Generating the key (one time, by the developer):
```sh
openssl genrsa 2048 | openssl pkcs8 -topk8 -nocrypt -out key.pem
openssl rsa -in key.pem -pubout -outform DER | base64 -w0   # → manifest "key"
```
Don't commit `key.pem`. It's only needed to pack a `.crx`, which we never do. The public key in the manifest isn't secret.

## Risks and notes

- **Sync isn't a backup.** A mistaken delete or clear now reaches every computer. Keep the "export before risky changes" habit, and consider a reminder next to the Clear button.
- **Google Workspace accounts:** an admin can turn Chrome sync off by policy. The client has a personal Google account, so this shouldn't apply, but confirm it.
- **A new computer can open the extension before the first sync arrives**, so the table looks empty for a moment. The `onChanged` refresh fixes the account-table page. The scraper reads at the start of a run, which is fine once sync has happened.
- **Settings over 8KB:** a very long filter JSON would be rejected for one key. That's unlikely; we'll let `SettingsStore.set` show the error instead of splitting values into chunks.

## Testing (manual; there are no automated tests)

1. Machine A: load 1.9 unpacked, import the exported CSV. In DevTools on the account-table page, `chrome.storage.sync.get(null, console.log)` should show `m:0`…`m:63` with the rows spread across them.
2. Add, delete, re-import a duplicate (it should be rejected), and clear. Check that the usage bar changes.
3. Machine B, same Google account: load 1.9. The table and settings appear. Add a row on B and check it shows on A (with the page open, if `onChanged` was built).
4. Run the **Health Check** and one real scrape on each machine, and compare the CSV with a pre-migration run using the compare page.
5. Cancel a run on A and check that B is unaffected (`running` stays local).
6. A profile not signed into Chrome: the extension still works, with local-only data.
