# Changelog

## 1.8 (2026-12-19)

### Fixed
- **Scrapes and balance reports stuck on the first account.** Chase redesigned the "account & routing number" popup, and the extension could no longer close it. Runs read the first account number and then stopped without an error. The extension now closes the new popup (and still handles the old one).
- **The Health Check sometimes showed an error instead of its report.** When a test failed early, on the accounts page, the report was replaced by "Cannot read properties of null". The report now always shows.

### Changed
- **Health Check reports are printed to the browser console** (F12 → Console), with the extension version and time, so you can copy and paste them. The alert box can't be copied.
- **The Health Check stops at the first error**, as it already did at the first failure, so one broken step doesn't cause misleading failures later in the run.
- **If the extension can't close the account-number popup during a run, it now shows an alert** suggesting the Health Check, instead of hanging.
