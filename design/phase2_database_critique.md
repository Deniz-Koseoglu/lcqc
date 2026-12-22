# Critique of `spec.md` (Phase 2 database), 2026-12-23

I read this as a senior engineer and as a QC lab manager. Claims about the code were checked in the repository at
8772395. Severity: **high** means wrong data or traceability lost in normal use, or a lockout. **Medium** means a
real gap, a design or test hole, or a false claim that an agent would build on. **Low** means polish or an edge
case. Totals are at the end.

---

## High

### 1. (high) The next column tested in the same session is recorded under the previous serial
**Problem.** Section 4.3 checks for the serial in this order: (1) the column linked in this session, (3) tab-9
`tpars_sn`, and only then (4) Sample ID, Sample Name and the file name. The lab's normal day is to load column A,
save it, then load column B. When B's file loads, the chip still holds A (step 1). `tpars_sn` also still says A,
because linking filled it and a new file never clears tab 9 (step 3). So B is linked to A. "Fills only empty
fields" makes it worse: tab 9 `pn`, `desc` and `bn` keep A's values, and B's PDF prints A's batch number.

Two more sources of stale values, checked in the code:
* `get_current_settings()` (`settings_server.R` l.428-440) saves `tpars_sn`, `pn`, `bn`, `desc` and `oper` in
  every method file, and the method import writes them back (l.715-721).
* So a `method_version.settings_json` frozen from a session with a column loaded carries that column's serial, lot
  and operator. *Apply method* (4.3), which uses the same import path, writes them over the values the registry
  just filled. The analyst recorded (`analyst` = `tpars_oper`) then becomes whoever created the method version.

**Fix.**
* Reset the link on every new chromatogram file (`sync$infile` file change), unless the link was made with *Test
  this column* for "the next file" and is used once.
* Fields that linking filled are tracked in `lcqc_db_link$filled`. Replace them (do not keep them) when the link
  changes, and clear them when the link is removed.
* Drop step 3, or use `tpars_sn` only when the user typed it after the file loaded.
* `lcqc_db_method_version_new()` blanks the per-column and per-run fields before it stores settings:
  `tpars_sn, pn, desc, bn, oper, dnum, bp`, the tab-8 length, i.d. and dp, and the RT range the app filled in.
* `lcqc_apply_method()` never loads those fields, and fills the registry values again afterwards.
* Add a testServer case: load A, save, load B (named with B's serial), check that the chip shows B and that tab 9
  shows B's part number and lot.

### 2. (high) A PC keeps writing to a database that was upgraded, moved or restored after its session started
**Problem.** Schema and `moved_to` are checked only in `lcqc_db_open()` / `lcqc_db_status()`, at session start. The
`lcqc_db` object then caches `schema` and `readonly`. Writes (`lcqc_db_write`, 3.1) never check them again.

* **Upgrade.** PC A upgrades to schema 2. PC B is still on the old LCQC with the app open, and keeps inserting
  under schema-1 rules: it ignores new columns, new invariants, and in Phase 4 `record_state = released` or
  signatures. That defeats the "newer = read-only" rule the whole upgrade path relies on.
* **Restore or move.** PC A restores into a new folder and sets `moved_to`. PCs B and C go on writing into the old
  file until they restart, which forks the records. If the old file was corrupt and could not be written,
  `moved_to` is never set, and B and C go on for good.

**Fix.**
* Inside every `BEGIN IMMEDIATE`, before `fun()`, read `PRAGMA user_version`,
  `meta.min_reader_schema`, `meta.moved_to` and `meta.db_uid` in one statement.
* If any of them differs from the cached `lcqc_db`, roll back and raise `lcqc_db_newer`, `lcqc_db_moved` or
  `lcqc_db_different`. The app then changes its state and offers the outbox. This costs about 1 ms.
* For restore and move, also rename the old file (`lcqc.sqlite` -> `lcqc.sqlite.moved-<UTC>`) when the folder
  can be written, and always write a `MOVED.txt` marker that `lcqc_db_status()` checks. A PC that cannot open the
  old file still sees the marker.
* Give a restored copy a new `meta.db_uid` (with `restored_from_uid`), so "different database" detection works on
  PCs that were not redirected.
* Add tests: a second connection whose cached schema is 1 fails to write after the first one migrates, and a write
  after `moved_to` is set fails.

### 3. (high) Shipping history is overwritten, so a recall misses where a column went before
**Problem.** `lc_column.order_ref` and `shipped_on` are single fields. Some transitions change them:

* `returned -> shipped` (re-ship) overwrites them.
* `shipped -> passed` ("undo shipping") is not specified: the fields are either cleared or left stale.
* A return has no date, return/RMA reference or complaint reference. Only an `event.reason` text exists.

The forward trace (4.8) and the recall list read the current row, so the first customer of a re-shipped column
drops out of the recall list. The old values are only in `event.detail` JSON, which the trace does not query. This
breaks the user's explicit "every column and where it went" requirement for a bad lot.

**Fix.** Add a table in migration 1 now. Backfilling it later from JSON would be costly.
```sql
CREATE TABLE shipment (
  shipment_id INTEGER PRIMARY KEY, uid TEXT NOT NULL UNIQUE DEFAULT (lower(hex(randomblob(16)))),
  column_id INTEGER NOT NULL REFERENCES lc_column(column_id),
  order_ref TEXT NOT NULL, shipped_on TEXT NOT NULL, shipped_by TEXT NOT NULL,
  returned_on TEXT, return_ref TEXT, return_reason TEXT,   -- complaint / RMA reference, searchable
  undone_at TEXT, undo_reason TEXT,                         -- "undo shipping" keeps the row
  created_at TEXT NOT NULL, created_by TEXT NOT NULL, row_version INTEGER NOT NULL DEFAULT 1);
CREATE INDEX ix_shipment_column ON shipment(column_id); CREATE INDEX ix_shipment_order ON shipment(order_ref COLLATE NOCASE);
```
* Keep `lc_column.order_ref` and `shipped_on` as a denormalised "current shipment".
* `lcqc_db_ship()`, return and undo write `shipment` rows.
* Forward trace and order search read `shipment`.
* Add a test: ship to order O1, return, re-ship to O2. The forward trace of the lot then lists both O1 and O2.

### 4. (high) Read-only connections cannot recover from an interrupted write, and the hot-journal check misfires
**Problem.**
* `lcqc_db_open()` opens "read-only connection first", and `lcqc_db_read()` uses `SQLITE_RO`. After a PC crashes or
  loses the network in the middle of a commit, a hot `-journal` is left. Section 7 tests this case itself with
  "cable pulled mid-run".
* Every read-only connection on every PC then fails with `SQLITE_READONLY_ROLLBACK`, because a read-only
  connection cannot roll the journal back. The app reads this as `corrupt` or an error and never opens a writable
  connection that would fix it. All PCs are locked out until someone writes with another tool.
* Separately, `hot_journal` in 3.4 is detected by "a `-journal` file exists". With `journal_mode = DELETE`, that
  file exists during every write by another PC. A read-only user who checks at that moment gets a false "a write
  was interrupted" state.

**Fix.**
* On a PC with write access, open reads with `SQLITE_RW`. Writes still happen only in `lcqc_db_write`.
* Use `SQLITE_RO` only for a database whose state is `readonly`, `newer` or `single_pc`.
* Map the SQLite error code `SQLITE_READONLY_ROLLBACK` (776) to `hot_journal`. Never decide it by the file being
  there.
* In `lcqc_db_status()`, on 776 with write access, open one RW connection and run `SELECT 1`. SQLite rolls the
  journal back. Log a `database` event `recovered`.
* Add tests: create a hot journal (copy a `-journal` from a process killed mid-transaction in a callr child), then
  check that the RO path reports `hot_journal` and the RW path recovers. Also check that a journal present during
  another connection's open write is not reported.

---

## Medium

### 5. (medium) The lock probe does not test what it claims, and two PCs probing at once lock each other out
**Problem.**
* 3.3 says two connections in one process "test the file server". With SMB2/3 leases, the Windows redirector can
  grant and check byte-range locks on the client for handles it holds a lease on. Locking between two handles on
  the same client therefore says little about locking between two PCs, which is the case that corrupts the file.
* All PCs use the same `.lcqc-lockprobe.sqlite`. Two PCs starting at 8:00 interfere: A's connection B fails for
  the wrong reason, or A's checks see B's rows. The probe then reports a failure and the database goes read-only
  (`single_pc`) for no reason.
* The Samba advice (`strict locking = yes`) is not the setting that matters. The risks are oplocks/leases and
  POSIX locking.

**Fix.**
* Name the probe file per PC and process (`.lcqc-lockprobe-<computer>-<pid>.sqlite`) and delete it afterwards.
* On a failure, probe once more before going read-only.
* Describe the probe in the help as a "basic sanity check" and make the two-PC protocol the real gate.
* IT notes: SMB 2/3, no SMB1, and for Samba `oplocks = no`, `level2 oplocks = no` and `posix locking = yes` (or
  `kernel oplocks`) on the LCQC share. Never use NFS or a cloud mount.
* Add a cross-PC check that needs no coordination: every write commits `meta.change_seq`. Each PC compares the
  sequence it last wrote with what other PCs read, and a lost update (sequence going backwards) raises an alert.

### 6. (medium) The daily `VACUUM INTO` blocks every other PC's saves on a database of realistic size
**Problem.**
* `VACUUM INTO` keeps one read transaction, so a SHARED lock, open for the whole copy.
* With a rollback journal, a writer cannot commit while any SHARED lock is held.
* The spec's own size estimate is ~80 MB/year. In year 3 that is ~250 MB read over SMB: 5-30 s on a normal LAN,
  longer over WiFi or VPN.
* The writers' 10 s busy timeout plus 2 retries (~25 s) then runs out. Every morning, the first saves on other PCs
  fail with "database busy". "Briefly delays commits … within the busy timeout" (3.5) is not true at this size.

**Fix.**
* Use the SQLite online backup API in steps: `RSQLite::sqliteCopyDatabase` has no step control, so call
  `sqlite3_backup_step` through `DBI::dbExecute`, or copy page ranges. Copy N pages per step and release the lock
  between steps. The copy restarts if the source changes, so set a maximum number of restarts.
* Or take the snapshot only when `change_seq` has not changed for 60 s and stop at 5 s of lock.
* Measure and log how long the lock was held. Warn in Settings when it is over 3 s.
* Add `test-db-maint.R`: a writer in a second process during a snapshot of a 200 MB synthetic database must
  succeed.

### 7. (medium) A share that dies while saving freezes the app; the outbox comes too late
**Problem.** The reachability probe runs at session start and after an error. *Save* (4.4) then runs
`lcqc_archive_put()`, which copies several MB over SMB, and the write, in the Shiny R process. If the share drops
between the probe and the save, the single R thread blocks for the SMB timeout (60 s or more, with redirector
retries). The window freezes. The desktop window may offer "not responding / close", which loses the unsaved
analysis. The outbox is offered only after the call returns.

**Fix.**
* Run the copy to the archive in a `callr::r_bg()` child: it is the slow, network-bound step and has no side
  effects in the database. The parent waits with a timeout and a progress modal.
* On timeout, kill the child and put the save in the outbox directly.
* Before the write transaction, run a child-process `file.exists(db)` check limited to 3 s.
* Acceptance test: with a stubbed archive copy that sleeps 30 s, Save ends in the outbox within the timeout.

### 8. (medium) The settings hash includes `lcqc_version`, so after every LCQC update no analysis matches its method
**Problem.**
* `get_current_settings()` starts with `config <- list(lcqc_version = ...)` (`settings_server.R` l.164).
* 1.5 removes only the column dimensions and the tab-9 text fields from the hash.
* After an update from 1.3.0 to 1.3.1, `settings_sha256` differs for every new analysis. `method_match` becomes 0
  and every row shows the warning icon, which trains users to ignore it.
* Other values per file or per PC may also be in the settings: the RT range the app fills in when `rt_user` is not
  passed, and PDA wavelengths chosen for one file. The spec does not say whether the hash is taken over
  `get_current_settings(…, rt_user)`, as the snapshot does, or without it.

**Fix.**
* Define `LCQC_SETTINGS_HASH_EXCLUDE` in `R/analysis_summary.R` as an explicit list of paths: `lcqc_version`, the
  `rpr$tpars_*` fields, `perf$tplate$len` and the other dimension inputs, and the dimp RT limits when not set by
  the user.
* Always hash `content$settings` as it is stored in the `.lcqc`, both at save and at method-version creation, so
  the two sides use the same input.
* Test: the same settings saved under `packageVersion` 1.3.0 and under a mocked 1.3.1 give the same hash. Two files
  with different auto-filled RT ranges give the same hash.

### 9. (medium) `lcqc_analysis_summary()` in the package reads the app's internal state layout
**Problem.**
* The package function reads `content$sync$metrics$tplate_outputs`, `sync$symmetry$outputs`,
  `state[["infile.files"]]` and other keys (2.5, 5.1). Those are internals of the Shiny modules, not a package
  contract.
* So the package is coupled to app refactors, and `fake_lcqc()` has to copy the app layout by hand.
* Phase 3 batch processing, which runs in the package without a Shiny session, cannot produce analyses at all,
  because it has no app snapshot.

**Fix.**
* Split the work. An app adapter `lcqc_results_bundle(snapshot)`, in `utils/db_link.R`, builds a neutral list:
  `list(chromatogram, peaks, tplate, asym, res, sepf, pv, retf, addmets, detect, column = list(len, id, dp, flow),
  settings, raw_files)` straight from the `chrom_*` return values.
* The package function `lcqc_analysis_summary(bundle)` works only on that list.
* The `.lcqc` stores the bundle as `content$results_bundle`, an extra field that older readers ignore. Import of
  old files rebuilds it with the adapter, which the app passes to `lcqc_db_import_analyses()`.
* Phase 3 batch builds the same bundle from `chrom_*` calls and records a "batch analysis" file format. Record
  that as a Phase 3 decision.

### 10. (medium) `injected_at` is not specified per format, and the status depends on comparing it with `saved_at`
**Problem.**
* "Acquired" comes in several forms:
  * Shimadzu binary: `"03.02.2001 04:05:06 (UTC+01:00)"`, or with no offset for `.qgd` and LCsolution files
    (`read_shim_bin.R` l.1775ff).
  * ASCII exports: in the instrument PC's locale.
  * CDF: `injection_date_time_stamp` / `YYYYMMDDHHMMSS±ZZZZ`.
  * CSV: no metadata at all.
* Metadata are read only when the tab-1 *metadata* box is ticked (default true, but a method can switch it off).
* `v_column_latest` orders by `COALESCE(injected_at, saved_at)`, which mixes the instrument PC's clock with the
  processing PC's clock. A retest saved from a CSV file (no `injected_at`) can sort before or after the original by
  accident. The "deciding" analysis, and so the column status, is then wrong.

**Fix.**
* Write a parse table `lcqc_acquired_utc(x, source)` in the package, with tests for each format.
  * Store `injected_at_raw` (text) as well.
  * Mark the time zone as unknown when the file gives none, rather than guessing.
* Decide the column status by **recording order within the column**, with the analysis relation
  (`retest_of`/`reprocess_of`) taking priority: the latest `analysis_id` among current analyses. Keep `injected_at`
  for display and trends only.
* Imported legacy analyses (`origin = 'import'`) never change the status of a column that already has analyses
  recorded in the app. Add this rule to 1.3.

### 11. (medium) The instrument is remembered per PC, so it is wrong when one PC processes files from several HPLCs
**Problem.** In 4.4 the instrument is "remembered per PC". In a small lab, one QC PC usually processes files from 2
or 3 instruments. Each analysis silently gets the last instrument used. The backward trace ("which instrument")
and Phase 3 certificates then print the wrong one, and an instrument problem (a detector fault between two dates)
traces to the wrong columns.

**Fix.**
* Add `instrument.match_text`, a list of strings matched against the raw-file metadata (Shimadzu
  "Instrument Name"/"System Name", or the folder the file came from).
* The dialog preselects from the metadata. It uses the per-PC memory only when nothing matches, and then shows an
  amber "instrument not confirmed" mark.
* Store `analysis.instrument_source` (`metadata | remembered | chosen`).

### 12. (medium) A shipped column whose deciding analysis later fails or is invalidated raises no flag
**Problem.** 1.3 says `shipped` never changes automatically. That is correct. But when the verdict of the analysis
that released a shipped column is changed to fail, or the analysis is invalidated (for example after an
instrument problem), nothing records that the shipped column now has no valid passing test. This is exactly the
list a QC manager needs for a field action.

**Fix.**
* Add `lc_column.attention` (`NULL | 'release_basis_changed'`) and an `event`. Set it inside the transaction when
  a verdict change, invalidation or re-link touches the latest current analysis of a column in `shipped` or
  `returned`.
* Show an "Attention" filter chip on the Columns page and a section in the lot's forward trace.
* Ask for a reason, with a warning that the column is shipped, before the change is saved.

### 13. (medium) Hardware lot, packing station and test-mix lot cannot be traced
**Problem.**
* A bad frit/tube lot (`hardware_lot`) or a bad packing run (station plus date) is a common recall root.
* `lcqc_db_search()` covers serial, lot, order reference and part number. The trace input (4.8) accepts lot,
  serial and order reference. The Columns filters have no station or hardware lot. `hardware_lot` has no index.
* A contaminated test-mix lot means "which columns passed using test mix lot TM-0457?". `lcqc_db_analyses()` has
  no `test_mix` argument.

**Fix.**
* Add `ix_column_hardware ON lc_column(hardware_lot COLLATE NOCASE)` and `ix_column_station ON
  lc_column(packing_station, packed_on)`.
* Add the filters `hardware_lot`, `station` and `packed_from/to` to `lcqc_db_list("column")`, and `test_mix` and
  `instrument` with a date range to `lcqc_db_analyses()`.
* Make the trace input accept a hardware lot, a test-mix lot and an instrument with dates (forward trace from those
  roots), and include them in `lcqc_db_search()`.
* Add those roots to `test-db-queries.R`.

### 14. (medium) The hash chain will break at event 100,000 because of R's number formatting
**Problem.**
* 1.7 hashes `paste(prev, id, …, entity_id, …, analysis_id, …)`.
* At write time `id <- max(event_id) + 1` is a double, and `paste(1e5)` gives `"1e+05"`.
* At check time RSQLite returns an integer, `"100000"`.
* The chain therefore fails verification from that event on. The same happens with any id that is passed as a
  double.

**Fix.**
* Write a canonical serialiser `.lcqc_hash_fields()`: integers with `formatC(x, format = "d", big.mark = "")`, NULL
  as `""`, text as UTF-8 with `enc2utf8`, and a length prefix per field (`nchar(x, "bytes")`) so `NULL` and `""`
  do not collide.
* Test with `event_id` 99,999 to 100,001, with doubles and integers mixed, and with non-ASCII reasons.

### 15. (medium) A trend "across a lot" by peak number gives wrong answers, and the default key metric is useless
**Problem.**
* 4.6 keys metrics by peak number until Phase 3. One extra impurity peak in one column shifts the numbering, so the
  lot trend mixes toluene with naphthalene without any sign of it. The user explicitly asked for the lot trend.
* The default key metric is "minimum `N_USP` across peaks". In a column test that is nearly always the void marker
  (uracil, k ≈ 0), so the column is effectively unused.

**Fix.**
* Without waiting for Phase 3, offer "peak by retention": a target tR ± tolerance (or relative to the largest peak)
  in the trend and key-metric picker. It is resolved in SQL over `analysis_peak.rt`, and the row is flagged when
  0 or more than 1 peak falls in the window.
* Default key metrics should leave out peaks with `k < 1` (or the first peak when `k` is missing).
* Store the chosen window in the preferences with the key-metric choice.

### 16. (medium) The interfaces between work packages are not closed
**Problem.**
* WP3's column card has *Open* and *Overlay* actions that call WP4 functions. WP3's *Load into the app* on the
  methods page needs `lcqc_apply_method()`, which is WP4.
* WP3 and WP4 both edit `app.R`, `status_bar_ui.R`/`status_bar_server.R` (dot vs chip) and `test-shiny-db.R`.
* The automatic recomputation of column status is used by `lcqc_db_record` (WP2) but its rules are in WP1's
  `db_codes`/`set_status`, and no one owns it.
* `lcqc_db_check()` is split between WP1 and WP2 with no hook.

**Fix.**
* M1 also delivers `.lcqc_db_column_recompute(con, ctx, column_id, analysis_id = NULL)` and the
  `status_transition` seeds. Only WP1 owns them.
* `lcqc_db_check()` takes a list of check functions, `.lcqc_db_checks`. WP2 adds `archive` to it.
* WP3's day-one push includes `session$userData$lcqc_db_actions`, a list of stubs (`open(analysis_id)`,
  `overlay(ids)`, `apply_method(version_id)`, `link(column_id)`), which WP4 replaces.
* Move `lcqc_apply_method()` into the WP3 day-one push. It is a refactor of the existing import body.
* Split the tests into `test-shiny-db-registry.R` (WP3) and `test-shiny-db-record.R` (WP4).
* `status_bar_ui.R` gets two placeholder `uiOutput`s (`db_dot`, `db_chip`) in the day-one push, and each WP fills
  only its own.

### 17. (medium) False claim: there is no "must-have check" in the build, so a build can ship without RSQLite
**Problem.**
* 6 says "Add DBI, RSQLite and readxl to the build's must-have check". `desktop/build_desktop.R` has no such check.
* A referenced package that is not installed is only reported: `"referenced but not installed (ignored)"`
  (l.453-454).
* The app is designed to start without DBI/RSQLite. A build machine that lacks RSQLite therefore produces an
  installer in which the Database tab says "not available", and nothing fails.

**Fix.**
* Add `required_pkgs <- c("shiny", …, "DBI", "RSQLite", "readxl", "callr", "jsonlite")` and
  `stop()` when any is missing from the closure.
* `selftest.R` checks `requireNamespace()` for each, and runs the database round trip already planned in 6.

### 18. (medium) New i18n files will silently change existing translations, and words with two meanings collide
**Problem.**
* `merge_translation_jsons()` (`helper.R` l.217-245) keeps the **first** file's entry for an English key. Files are
  read in `list.files()` order, alphabetical.
* `db.json` and `db_record.json` sort before `export_*`, `main.json`, `messages_*` and `tab*.json`. Any English
  string they share ("Status", "Open", "Save", "Lot", "Date", "Close") will replace the existing RU/TR translation
  across the whole app, without any message.
* The same English key cannot carry two meanings: "Open" (button, TR "Aç") vs lot status "open" (TR "Açık"),
  "Passed", "Closed".

**Fix.**
* Rule: new files never repeat an English key that already exists. Statuses and codes use distinct English labels
  ("Lot open", "Column passed").
* Add a test that fails when one English key appears in two JSON files with different `ru`/`tr` values.
* Name the files `zz_db*.json`, or change the merge so existing files win.

### 19. (medium) Users with non-ASCII names on PCs without 8.3 names lose the database path at every start
**Problem.**
* 3.7: when `LCQC_DATA_DIR` cannot be given an ASCII 8.3 form it is not set.
* `lcqc_home()` then falls back to `tempdir()` with `home = FALSE`, so preferences are "kept for the session only".
* The launcher's own comment says managed PCs often have no short names. Those users must choose the database at
  every start, and a shared network database then gets used inconsistently. LCQC 1.1.1 was released for exactly
  these users.

**Fix.**
* The launcher, written in C#, handles Unicode, so it can create an ASCII per-user folder:
  `%ProgramData%\LCQC\users\<first 16 hex of SHA-256(user SID)>`, with an ACL for that user only. Pass that, or
  `LCQC_PREFS_JSON` = the preferences content through a UTF-8 temp file with an ASCII name.
* Or keep the preferences in `HKCU\Software\LCQC`, which the launcher reads and passes as env vars, with paths
  encoded in base64.
* Add a sandbox test with a user named `Türker Ayan` and 8.3 names disabled (`fsutil 8dot3name set 1`).

### 20. (medium) "Open read-only" is not read-only, and opening discards unsaved work without warning
**Problem.**
* The plan says "open any past analysis read-only in the app exactly as saved".
* The restore (`session_state.R`) gives a fully editable session. After the user changes a setting and re-runs a
  step, the banner "Opened from the database: A-000124" still shows. A PDF report generated then shows modified
  results under the archived identity, and may be sent to a customer.
* *Open* reloads the page (data loaded) and loses the current analysis. The only confirmation is a generic
  "replaces the analysis open now", with no word on whether that analysis was saved to the database. The Database
  tab's filters and selection are lost on reload too.

**Fix.**
* Keep `origin$settings_sha256` and `origin$results_digest` (a hash of the stored summary). On any step completion
  or settings change, compare, and switch the chip to "Modified from A-000124 (not saved)" in amber. The tab-9 PDF
  footer then prints "modified from A-000124".
* The *Open* confirmation says "The current analysis is not saved to the database" when `lcqc_db_link$saved_sha`
  is missing or the session has changed since.
* Carry the history filters in the pending-token entry and restore them after the reload.

### 21. (medium) The acceptance criteria cannot be checked as written
**Problem.**
* "Every action reachable with the click counts of 4.1" (WP3): nobody can test it.
* "Overlay of 30 analyses < 2 s" (WP4): testServer does not render plotly, so this measures only the query.
* "PDF renders without missing glyphs" (WP2): `pdftools` text extraction does not show missing glyphs.
* "The network-share protocol passes" (WP5) needs 2-3 Windows PCs and a share. The developer may not have them.

**Fix.**
* Turn 4.1 into a checklist of testServer scenarios, one per row, that assert the outputs and modals reached.
* Measure the overlay as "`lcqc_db_traces()` for 30 ids < 300 ms, plotly figure built < 1 s".
* Check glyphs with `pdftools::pdf_fonts()` (all fonts embedded) and compare `pdf_text()` with the expected RU/TR
  strings.
* For the share, define an approximation that runs on one machine: two processes writing through a loopback SMB
  share (`\\localhost\lcqcshare`) plus Windows Sandbox with a mapped host folder. The real two-PC run is listed as
  a user-run step with a fixed checklist (Q5 below).

### 22. (medium) Phase 4 gap: a signature over the file hash does not cover what the database says about the record
**Problem.**
* Planned migration 0003 signs `record_sha256`. For an analysis, that is the `.lcqc` SHA-256.
* The meaning of the record (verdict, column link, purpose, invalidation, method version) is in mutable `analysis`
  columns that the file hash does not cover.
* Phase 4 requires that "a changed record shows as unsigned". A verdict changed after signing would still verify.

**Fix.**
* Define in Phase 2: `lcqc_record_manifest(con, analysis_id)` gives canonical JSON of the file SHA-256, column
  uid, verdict, purpose, method version uid, relation uids and invalidation, and `record_sha256` is the SHA-256 of
  that JSON.
* Store it now in `analysis.record_sha256`, recomputed in every write that touches those fields, with an event. It
  costs nothing, and Phase 4 signs it without a migration of meaning.

---

## Low

### 23. (low) The real fixture `example.lcqc` has no defined generator
Building a complete `.lcqc` needs the whole app pipeline. Browser tests are guarded off, and testServer cannot
drive all 9 tabs. **Fix:**
* Add `tests/testthat/fixtures/db/make_example.R`, run by hand: shinytest2, or a script that calls the
  `chrom_*` functions plus the item-9 adapter.
* Record the LCQC version in the fixture name. Add a test that fails with "regenerate the fixture" when the state
  layout version changes.

### 24. (low) A wrong relation cannot be corrected, and an invalidated row blocks recording the same file again
`retest_of` and `reprocess_of` are frozen by trigger. `file_sha256` is UNIQUE even for invalidated rows. A
mistaken "Re-processing of A-812" hides A-812 permanently unless the new one is invalidated. The same file can then
never be recorded correctly: it is a duplicate of the invalidated row. **Fix:**
* Allow a relation change with a reason, logged, while no Phase-4 signature exists.
* Or allow `lcqc_db_record()` to reuse the file of an invalidated analysis (`UNIQUE (file_sha256) WHERE
  invalidated_at IS NULL` as a partial unique index, with the FK kept).
* Leave invalidated rows out of the raw-duplicate warnings.

### 25. (low) Cloud-folder detection by substring causes false refusals
"Containing `Box`" matches `\\srv\QC\Toolbox`, `Inbox` and `Sandbox`. **Fix:**
* Compare whole path components against known sync roots (`%OneDrive*%`, and the Dropbox `info.json` path, the
  Google Drive and Box Drive roots from their registry keys or default folders).
* Check `FILE_ATTRIBUTE_RECALL_ON_DATA_ACCESS` / `OFFLINE` with `file.info()`, or with PowerShell through the
  launcher.

### 26. (low) The 3 s reachability limit includes R start-up
A `callr::r_bg()` child of the bundled R takes 0.5-2 s to start on a PC with on-access antivirus. A 3 s total limit
therefore reports `unreachable` when the share is fine. **Fix:**
* The child writes a "started" marker first, and the 3 s limit applies from the marker.
* Or keep one probe child per session (`callr::r_session`) and reuse it.

### 27. (low) Case-insensitive search and uniqueness are ASCII-only
`COLLATE NOCASE` and `LIKE` fold only ASCII. Order references in Cyrillic or Turkish ("ЗАКАЗ-12" vs "заказ-12",
"İ"/"i") are not found case-insensitively, and duplicate serials that differ only in Cyrillic case are accepted.
**Fix:**
* Store `*_key` columns (`serial_key`, `order_key`) normalised in R: NFC, `tolower` with the locale-independent
  `casefold`, Turkish dotted/dotless I folded to `i`, whitespace and dashes unified.
* Make them unique and indexed, and search on them.

### 28. (low) `header$registry` goes stale after a re-link or a serial edit
The archived file keeps the old serial and lot for good, and *Download .lcqc* hands out a file that names the wrong
column. **Fix:**
* On open from the database, the database link always overrides `header$registry`, with a note when they differ.
* *Download* writes a fresh copy whose `header$registry` reflects the database, with `archived_sha256` pointing to
  the original. Opening a file whose registry serial differs from the database warns.

### 29. (low) `conditions_json` lists keys that do not exist
`wl`, `tmix` and `bp_max` are not tab-9 `tpars` (the real ones are `sn, pn, desc, bn, mp, flow, temp, inj, bp,
oper, dnum, sp, unitc`), and the report has no wavelength field. **Fix:** list only the existing keys now. Wavelength
and test mix come from the Phase 3 certificate template.

### 30. (low) Help file names break the existing convention
Existing help files are `<name>_help_<lang>.md`, with keys in `www/i18n/helpfiles.json` (`tab1_help_en`). **Fix:**
use `db_registry_help_en.md` and so on, and add the keys to `helpfiles.json`. Note that helpfiles.json goes
through the same first-wins merge as item 18.

### 31. (low) There is no state for "database configured, but DBI or RSQLite not installed"
This happens when running from source R, not the desktop app. **Fix:** add state `no_driver` to 3.4, with the
install command shown. Wrap `requireNamespace` in `.lcqc_db_pkgs_ok()`, so that `test-shiny-modules.R` can mock it.
testthat cannot mock `base::requireNamespace` cleanly.

### 32. (low) `v_column_latest` ignores `purpose`
A `reference` or `system_check` analysis linked to a column decides its status. **Fix:** add `AND a.purpose =
'column_test'` to the latest/count subqueries.

### 33. (low) Archive paths can exceed MAX_PATH
`<UNC base>\lcqc-archive\analyses\3f\<64 hex>.lcqc`, and `tmp\<64 hex>-<pid>-<rand>.part`, add about 120
characters to the base. Deep department shares go over 260, and long paths are off by default on Windows 10.
**Fix:**
* At create or open, check `nchar(base) + 130 < 255`. Refuse to create, and warn on open.
* Name temp files `tmp\<first 16 hex>-<pid>.part`.

### 34. (low) "A server backend changes three files" is overstated
Business rules sit in SQLite triggers (transitions, append-only, frozen identities) and in `RAISE` messages that R
parses. **Fix:**
* State that a server port re-implements the triggers in that dialect.
* Match on a stable error prefix (`lcqc:<code>:`) rather than on whole messages, so the R mapping survives a port.

### 35. (low) An old LCQC reading a newer database cannot show new codes
"Codes are never shown raw" conflicts with forward compatibility. A Phase-3 status `released` read by a Phase-2
LCQC (read-only "newer" mode) has no translation. **Fix:** show the raw code in grey when no label exists, and test
that.

### 36. (low) A document points to one analysis
A Phase 3 certificate built from replicate injections, or a lot CoA combining many columns, needs many analyses.
**Fix:**
* Add `document_link(document_id, entity, entity_id, role)` now. Keep the four FK columns as the "primary"
  subject.
* Or plan it explicitly in 0002, so Phase 3 does not have two ways to link.

### 37. (low) The outbox and its edge cases
* An outbox entry must carry `db_uid`, and *Save now* must refuse an entry for another database.
* When `lcqc_data_dir()` is "none", there is no outbox. Say so in the dialog, and do not offer *Keep it and save
  later*.
* Each entry is saved through the normal dialog, prefilled, because reasons may be needed.

### 38. (low) Restore copies the whole archive
Archive files are immutable and named by content. Copying tens of GB to restore a corrupt database is slow and not
needed. **Fix:** a restore uses the existing archive in place: an absolute `meta.archive_dir` is allowed, or the
restored database is put in the same folder with a new file name. Copying stays an option for disk loss.

---

## Questions the user must answer (add to section 9)

* **Q5.** Can the two-PC network-share test (item 21) be run before go-live on your real share? Who runs it, on
  which share or NAS model? If not, the release notes must say that sharing is "validated on loopback SMB only".
* **Q6.** When a released (shipped) column's test is later invalidated or failed (item 12), who must be told, and
  is a recall review a formal step? This decides whether "attention" is just a flag or a required close-out with
  a reason.

---

**Totals:** high 4 (items 1-4), medium 18 (items 5-22), low 16 (items 23-38).
