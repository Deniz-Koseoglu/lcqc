# LCQC Phase 2: column, lot and analysis database — final specification

## For you: what Phase 2 gives you (one page)

**What you get.** LCQC keeps its own records. Every product (SKU), packing lot, column serial number and saved
analysis goes into one database. From a lot you can list every column packed from it, every test of each column,
every report or CoA filed with it, and every order it was shipped against, including the earlier shipments of a
column that came back. From a serial number you can go back to its lot, product, test method version, instrument,
test mix and analyst. Past analyses open in the app exactly as they were saved. Nothing is deleted: mistakes are
corrected with a reason, and every change records who, when and why.

**The screens.** A new **Database** tab after tab 9 has a search box (type or scan a serial, lot, order reference or
part number) and these pages:
* **Columns**: a lot's columns as coloured tiles (packed, in test, passed, failed, shipped, returned). *New columns*
  takes a first serial and a count. *Ship* takes an order reference and scanned serials. Each column has a card with
  its full history. An **Attention** list shows shipped columns whose release test was later failed or invalidated.
* **Analyses** (the history viewer): filter by SKU, lot, serial, date, result, analyst, instrument, test mix or order
  reference. Open an analysis, overlay chromatograms, compare results side by side, or trend one result (for example
  N of the toluene peak) across a lot.
* **Lots**, **Products & methods** (product lines with their serial patterns, approved test method versions),
  **Registers** (instruments, test mixes), **Trace** (forward and backward trace report, PDF or CSV, for complaints
  and recalls) and **Settings** (where the database is, backups, integrity checks).
* In the main window: a **Save to database** button and a column chip in the status bar. When the file name or Sample
  ID of a chromatogram contains a registered serial, LCQC links the analysis to that column and fills the report
  fields (part number, lot, dimensions). Saving asks for the verdict (pass, fail or decide later) and takes 3-4 clicks.
* Products, lots and columns can be imported from CSV or Excel. Old `.lcqc` files can be imported into the history.

**Where the data lives.** One file, `lcqc.sqlite`, in a folder (default `Documents\LCQC Database`). Next to it are
`lcqc-archive`, which keeps every saved analysis file unchanged and named by its fingerprint (SHA-256), so a swapped
or damaged file is detected when it is opened, and `lcqc-backups`, with automatic daily copies (14 days plus 12
months). To share it between a few PCs, put the folder on a Windows file share and point each PC at it (*Settings >
Change*). No server is needed. With no database set up, LCQC works exactly as it does today.

**Limits.** Sharing works for a handful of PCs on an office network (a Windows server, or a NAS set up as section 3.3
describes). It does not work on OneDrive, Dropbox or Google Drive folders, or over a VPN or WAN. We strongly
recommend a second backup target (another disk or server) or IT backing up the folder. LCQC reminds you every week
until one is set.

**Questions for you.** Everything else is decided in this document, with the reasons in section 9.
1. *Decided by you on 2026-12-23:* serial numbers are unique across the whole company, so a scanned serial finds
   exactly one column.
2. *Decided by you on 2026-12-23:* one lot level is enough. The media (bulk packing material) lot goes on reports and
   certificates, with the packing run described by its date and packing station.
3. **Can someone run a 30-minute test with two PCs on your real network share before go-live?** We supply the script
   and checklist. Please also tell us which share or NAS will hold the database. Without this test, the release notes
   will say that shared use was validated only on a test setup.

Decided for you (tell us only if this is wrong): a repacked column keeps its serial. A shipped column whose release
test is later failed or invalidated goes on the Attention list, and someone must close it with a reason. If
Documents is synced to OneDrive, the database goes to `C:\Users\<you>\LCQC Database` instead.

---

Status: final design for implementation, 2026-12-23, revised after the critique (`critique.md`: every high and medium
item and every low item resolved; mapping in section 10). Target release: LCQC 1.3.0.
Inputs: `plan_phase2.txt` (Phase 2, with Phases 3-4 for context), the binding user decisions, and three independent
designs (`design_mvp.md`, `design_integrity.md`, `design_workflow.md`). The repository was read, not changed.
The DDL in section 1 was executed as written on RSQLite 2.4.3 / SQLite 3.50.4 (script `spec_check/run.R`, which
extracts every `sql` block of this file; see the note at the end of 1.2).

Binding user decisions: one SQLite file, Documents by default, can live on a shared network folder, no server, DBI
kept; free-text serial and lot numbers with an optional pattern per product line (checked on entry, used to read
serials from file names); no ERP link (created in LCQC, CSV/Excel import); customers only as an optional free-text
order/delivery reference per column, searchable; every lot of every SKU traceable; a previous-analysis viewer.

---

## Design decisions

### Scores of the three designs (1 = poor, 5 = best)

| Criterion | MVP | Integrity | Workflow |
|---|---|---|---|
| Traceability completeness | 4 — product, lot, column, analysis, results, events; no method versions, instruments, test mixes, lot properties or documents | 5 — everything, incl. raw-file hashes, documents, certificate table | 5 — method versions, instruments, test mixes, lot properties, documents, shipping, child lots |
| Robustness on a network share | 4 — rollback journal, connection per operation, `BEGIN IMMEDIATE`, retry, lock test, daily backup; no outbox, no protection against a dead share freezing the single-threaded app, backups only next to the DB | 5 — all of MVP plus child-process reachability probe, outbox, backups to a separate target with manifest, restore only into a new folder, cloud folders refused | 4 — like MVP plus outbox, child-process probe, "different database" detection, change polling; restore overwrites the live file |
| Ease of use for a small QC lab | 4 — one "Save to database" dialog, manual verdict | 2 — eight sub-screens, reasons and confirmations everywhere, status as an event stream | 5 — designed from the lab's day: serial found on file load, one-click column batches, ship modal, tile board per lot |
| Room for Phases 3-4 without rewrites | 3 — additive migrations listed, but the audit chain would start mid-life and many registers come later | 5 — uid on every row, users, hash-chained change log, certificate table | 4 — methods/specs/documents ready; but only columns have a history (product/lot edits unlogged) |
| Implementation size and risk (5 = small, safe) | 5 — 9 tables, ~30 functions | 2 — generated triggers, JSON row replay, sealing, anchors, single-user writer lock | 3 — ~20 tables, spec parsing and evaluation, large UI |
| Fit with the existing code (claims checked) | 5 — correct state keys; it alone noticed that `sync$infile$metadata` is declared but never filled | 4 — accurate, minor slips (`lcqc_get_volumes()` uses callr, not processx) | 4 — accurate facts list (incl. RSQLite's `synchronous = "off"` default); assumes Sample ID is available on file load, which needs tab 1 work |
| **Total** | **25** | **23** | **25** |

### What this specification takes from each

* **Base: MVP** for the core: conventions, connection and transaction discipline, one generic `event` table written
  by R in the same transaction, content-addressed archive, the long results table, the package/app split, and its
  rule "no CHECK constraints on extensible code lists".
* **From Workflow**: the domain model (product lines with patterns, products, method versions, instruments, test
  mixes, lot properties, optional parent lot, `lc_column` with shipping fields, documents), the transition table
  enforced by triggers, `v_analysis_current` / `v_column_latest` (a re-processing supersedes the analysis it repeats),
  and nearly all of the UX: serial found on file load, column chip, Apply method, the Columns page with a tile board,
  New columns by first serial + count, Ship, column card, change polling, "different database" detection.
* **From Integrity**: `archive_file` as the single registry of every archived file, raw-file SHA-256 per analysis
  (a chromatogram registered under a second serial needs a reason), random `uid` on every record, child-process
  reachability probe, outbox, cloud folders refused for new databases, lock probe on a scratch file, backup
  snapshots, backups to a separate target with manifest, restore into a new database file, quick/full/deep check, and a
  **hash chain over the `event` table from day one** (cheap here because R writes every event inside a serialised
  write transaction).

### Conflicts resolved

| Conflict | Decision | Why |
|---|---|---|
| Status as a field (MVP, Workflow) or derived from an event stream (Integrity) | Field on the row + `event` row with `from_status/to_status` in the same transaction; allowed pairs in `status_transition`, enforced by triggers | One indexed field keeps queries simple; the history is still complete; the trigger stops invalid changes even from outside tools |
| CHECK lists for statuses (Workflow) vs validation in R (MVP) | No CHECK on status/kind/purpose columns; statuses are validated by the transition table (data, not DDL) | New statuses in Phases 3-4 are new seed rows, never a table rebuild |
| Audit: triggers + sealed `change_log` (Integrity), `event` by R (MVP), `column_event` only (Workflow) | One `event` table for all entities, written by R with old/new values and reason, append-only by trigger, hash-chained | Covers every entity (Workflow did not log product/lot edits); far smaller than trigger-generated JSON logs; Phase 4 adds outside-edit capture additively |
| Users as `app_user` rows (Integrity) vs text | Text: `by_login` (`DOMAIN\user`) + display name; Phase 4 creates `app_user` from the distinct logins | No accounts exist before Phase 4; text loses nothing |
| `STRICT` tables (Integrity) | Not used | DB Browser for SQLite before 3.13 cannot open STRICT schemas, and IT will inspect the file; LCQC is the only writer and validates types |
| Method versions: none (MVP), settings only (Integrity), settings + specs + automatic verdict (Workflow) | `test_method` + `method_version` (frozen settings and test conditions, draft/approved/retired), product default method, Apply method, `method_match` per analysis. **Specifications and automatic pass/fail stay in Phase 3** | The plan's Phase 2 needs "selects the product's approved test method" and "every analysis records the version it used"; spec parsing of free text is the riskiest piece and belongs with Phase 3 named peaks |
| Verdict | Manual (Pass / Fail / Decide later); the Save dialog shows the key results next to the tab-9 specification texts | Specs are free text today |
| Lot levels | One level in the UI; `lot.kind` and `lot.parent_lot_id` exist now (nullable) | Costs nothing; Q2 (decided 2026-12-23: one level) keeps packing batches out of the UI, the columns stay for later |
| Results: raw column names (MVP), metric codes + `metric_def` table (Integrity), curated codes (Workflow) | Canonical codes from one R mapping table (`lcqc_metric_map()`); any unmapped numeric column stored as `<source>.<column>`; per-peak identity in `analysis_peak` | Lossless, no migration for new metrics, readable codes for Phase 3 specs; labels live in R/i18n, not in the DB |
| Results seal `results_sha256` (Integrity) | Not in Phase 2; result tables are append-only by trigger and the deep check re-extracts from the archived file | The archived `.lcqc` is the record; the seal can be added in Phase 4 |
| Trace points | 1,500 points, min/max buckets, float32, stored as a small immutable archive file (`traces/`), indexed by `analysis_trace`; cached per PC | Between the three proposals; ~12 KB per analysis. Kept out of the database file so the file stays ~25 MB/year and the daily snapshot holds its lock for about a second (critique 6) |
| Which analysis decides a column's status | The latest current `column_test` analysis recorded in LCQC, by `saved_at` (the processing PC's clock, always present), with relations taking priority; imported legacy analyses decide only when the column has no other analyses | `injected_at` mixes instrument and processing clocks and is missing for CSV files (critique 10). `analysis_id` order would let an outbox entry saved late override a newer test |
| Input of the result summary | A neutral **results bundle** (`content$results_bundle` in new `.lcqc` files); a frozen legacy reader in the package for files saved before 1.3.0 | The package must not read the Shiny modules' internal state (critique 9); Phase 3 batch builds the same bundle |
| "Open read-only" | The restore stays editable (as today). LCQC detects any change against the stored settings hash and results digest, marks the chip *Modified from A-000124*, and the PDF footer says so. Released records that cannot be edited come with Phase 4 | A locked UI would touch all 9 tabs. Marking the change gives the protection that matters (no modified result under an archived identity) |
| Busy timeout | 10 s + 2 retries with 0.5-2 s random back-off | The app is single-threaded; worst case ~25 s, then a clear message |
| Cloud folders | Refuse to create, strong warning to open | Sync clients break SQLite locking |
| Restore | Into a new database file: by default in the same folder under a new name, using the archive in place. A new folder (copying the archive) is used only after disk loss. The old file is marked in three ways: `meta.moved_to`, a `MOVED.txt` marker and a rename. Every write re-checks identity inside its transaction | Overwriting a live shared file (Workflow) can lose another PC's work. A PC whose session is already open must stop writing to the old file at once (critique 2) |
| Daily backup | First writable PC of the day, in a background R process. It waits for a quiet moment, then makes a raw copy of the file under a read lock (lock time measured and logged) into `<db folder>/lcqc-backups/`. External target optional; a server-side scheduled task is recommended for large databases | Protects against bad edits and corruption without setup. A raw copy holds the lock far shorter than `VACUUM INTO` (critique 6). The external target covers disk loss |
| Header field in `.lcqc` | `header$registry` | One name; see 2.6 |
| Dependencies in Imports (MVP, Workflow) or Suggests (Integrity) | **Suggests** for DBI, RSQLite, readxl, digest | Every app dependency (shiny, DT, plotly, jsonlite, callr) is in Suggests today; the analysis package stays light; the desktop build bundles anything called as `pkg::` |
| SHA-256: openssl, digest or base | `tools::sha256sum()` (R >= 4.5; the bundle ships R 4.5.1); digest as fallback on older R | No new hashing dependency; R 4.2+ on Windows is UTF-8 native, so non-ASCII paths work |
| Preferences folder | `LCQC_DATA_DIR` (set by the launcher: `%LOCALAPPDATA%\LCQC`, its 8.3 form, or a private `%ProgramData%\LCQC\users\<SID>` folder) > `<Documents>/LCQC` > none | Per-PC settings belong in `%LOCALAPPDATA%`. The launcher (C#, Unicode-safe) always finds an ASCII folder, so users with non-ASCII names keep their database path even on PCs without 8.3 names (critique 19) |
| Repacking | Keeps the serial (`failed`/`returned` -> `packed` with a reason). Decided, not asked | History stays on one record. A lab that issues new serials scraps the old one and creates a new column, with the old serial in its notes |
| Identifier uniqueness and search | `*_key` columns (NFC, Unicode case fold, Turkish I folded, dashes and spaces unified) carry UNIQUE and the search indexes; the typed text is kept for display | `NOCASE` and `LIKE` fold ASCII only (critique 27); stringi is already installed through stringr |
| Shipping history | `shipment` table, one row per shipment (with return and undo); `lc_column.order_ref`/`shipped_on` mirror the open shipment | Re-shipping must not erase the first customer from a recall list (critique 3) |
| Verdict changes before Phase 4 | Anyone, with a reason, logged | Phase 4 accounts restrict it; blocking would push errors into new analyses |

### Facts checked in the repository (and corrections to the designs)

* `.lcqc` = `saveRDS(list(header, payload = serialize(content), md5), compress = "xz")`;
  `header$saved_at` is **local time with offset** (`"%Y-%m-%dT%H:%M:%S%z"`), not UTC: converted when stored.
  `header$files` holds name + MD5 of each chromatogram; the bytes are in `content$state[["infile.files"]]`.
* `lcqc_analysis_read()` mixes the file checks with app upgrades (`lcqc_analysis_upgrade()` uses `plate_keys_fix()`
  from `settings_server.R`): only the file-format core moves to the package.
* `session$userData$lcqc_open_analysis(path, name)` has no origin argument; the pending-token entry
  (`.lcqc_pending_analyses`) must carry it through the page reload.
* `sync$infile$metadata` is declared in `app.R` but **never set** by tab 1 (only `chromatogram`, `completed`,
  `rt_user`): tab 1 must publish the metadata (Sample Name, Sample ID, Acquired) for serial detection.
* Result names verified: `N_<method>`, `HETP_<method>` (chrom_tplate), `Tf`, `As` (chrom_asym), `res_W50_1`,
  `res_W50_2`, `res_Wtan`, `res_W0`, `res_seprt` (chrom_res), `sep_factor` (chrom_sepf), `pv`, `Hp`, `Hv` (chrom_pv),
  `k`, `r`, `rG` (chrom_retf), `sn_ratio` (chrom_detect `Peak_Extents`). State keys: `sync$metrics$tplate_outputs`,
  `res_outputs`, `pv_outputs`, `retf_outputs`, `sepf_outputs`, `addmets_outputs`, `sync$symmetry$outputs`,
  `sync$integration$outputs`, `sync$peak_detection$outputs`, `sync$baseline$corrected_data`.
* Tab 9 report fields: `rep-tpars_sn, pn, desc, bn, mp, flow, temp, inj, bp, oper, dnum, sp`.
* `RSQLite::dbConnect()` defaults to `synchronous = "off"`: must be set to `"full"`.
* `lcqc_home()` (utils/helper.R) returns Documents (R's `~`) with `attr(, "home")`; the launcher sets `HOME`/`R_USER`
  to the 8.3 short form when the Documents path is not ASCII. The launcher also sets `LCQC_DESKTOP_DATA`
  (`%LOCALAPPDATA%\LCQC\desktop`, not shortened, unused by R).
* `lcqc_get_volumes()` already probes drives in a `callr::r_bg()` child with a time limit: the same pattern is used
  for the database folder.
* `desktop/build_desktop.R` finds packages from `library()/requireNamespace()/pkg::` in `R/` and `inst/shiny-app/`
  and bundles their Depends/Imports closure. Installed here: DBI 1.2.3, RSQLite 2.4.3, digest 0.6.37, readxl 1.4.5,
  callr 3.7.6, R 4.5.1 (`tools::sha256sum(files, bytes)` exists).
* i18n JSON files in `www/i18n/` are merged at start by `merge_translation_jsons()`; `translation.json` stays
  append-only. The merge keeps the **first** file's entry for an English key, in `list.files()` (alphabetical)
  order, so a new file that sorts early would silently replace existing RU/TR translations (6).
* `get_current_settings(main_input, i18n, rt_user)` (`settings_server.R`) starts with `lcqc_version` and includes the
  tab-9 per-column fields `tpars_sn, pn, desc, bn, oper, dnum, bp`; the method import writes them back. `tpars_sp`
  is the *Shipment Phase* (a product property), not a per-run value.
* Tab 1 reads files through `fileInput()` (browser upload): the original folder of a file is **not** known, only its
  name. Tab 1 already computes a file identity `paste(name, md5)`.
* `desktop/build_desktop.R` only *reports* a referenced package that is not installed ("referenced but not installed
  (ignored)"); it has no must-have list. The launcher already creates private per-user folders under
  `%ProgramData%\LCQC\...\<SID>` (`CreatePrivateDir`, used for R's temp folder).
* Checked on RSQLite 2.4.3 (`exp/hot.R`): after an interrupted write leaves a hot journal, a **read-only** connection
  fails even a plain `SELECT` with "attempt to write a readonly database". A read-write connection rolls the journal
  back on its first read. The extended code (776) is not exposed by RSQLite. With `flags = SQLITE_RO`,
  `synchronous` must be `NULL` (setting it warns). `SELECT user_version FROM pragma_user_version` works inside a
  transaction.
* `stringr` is in Imports, so `stringi` (NFC, Unicode case folding) is always installed.

---

## 1. Schema

### 1.1 Conventions

* SQLite through DBI/RSQLite. All SQL lives in `R/db_*.R` with `?` parameters; SQLite specifics (PRAGMAs, raw-file
  snapshots, partial indexes, triggers) are confined to `R/db_connect.R`, `R/db_schema.R`, `R/db_maint.R`. A later
  server backend must re-implement the triggers (transitions, append-only, frozen identities) in its own dialect and
  its own connection/lock layer; R code above `lcqc_db_read/write` stays. To keep the R side portable, every rule
  violation raised by the database starts with a stable prefix `lcqc:<code>:` (for example
  `lcqc:status_change: ...`); R maps on `<code>`, never on the rest of the message.
* Types `INTEGER`, `REAL`, `TEXT`, `BLOB`. Booleans `INTEGER` 0/1 with a CHECK.
* Times: `TEXT` UTC `YYYY-MM-DDTHH:MM:SS.sssZ` from `lcqc_now_utc()` (R); shown in local time. Business dates
  (packing, manufacture, expiry, shipping): `TEXT 'YYYY-MM-DD'` with a `GLOB` check.
* Keys: `INTEGER PRIMARY KEY` for joins, plus `uid` (32 hex, `randomblob(16)`) on every business record: the stable
  identity used in `.lcqc` headers, trace reports, Phase 3 certificates/QR codes and a later server move.
* Every editable registry row: `created_at, created_by, updated_at, updated_by, row_version`. `*_by` is the login
  (`USERDOMAIN\USERNAME`, or `USERNAME`).
* User-typed identifiers (serial, lot number, part number, order and return references, names) are trimmed and
  stripped of control characters, and stored as typed. Serial, lot number, part number and order reference also get
  a `*_key` column from `lcqc_key(x)` (R): `stringi::stri_trans_nfc`, Turkish `İ`/`ı` -> `i`, then
  `stringi::stri_trans_tolower(locale = "en")`, any Unicode dash -> `-`, runs of whitespace -> one space. UNIQUE
  constraints and searches use the key (Cyrillic and Turkish case-insensitive). Names (lines, methods, instruments)
  use `COLLATE NOCASE`, which is enough for them.
* No CHECK on status, kind, purpose, policy or origin codes: they are validated in R (`R/db_codes.R`) and, for
  statuses, by `status_transition` + triggers.
* Nothing is hard-deleted: DELETE is blocked by triggers on every business table. Mistakes are fixed by an edit
  (logged), or by void / retire / close / invalidate with a reason. Only `lot_property` rows can be removed.
* `PRAGMA foreign_keys = ON`, `PRAGMA application_id = 1279480131` ('LCQC'), `PRAGMA user_version = <schema>`.

### 1.2 DDL (schema version 1, migration `0001_init`)

Bookkeeping and history:

```sql
CREATE TABLE meta (                       -- key/value, written by R; changes logged as 'database' events
  key   TEXT PRIMARY KEY,
  value TEXT NOT NULL
) WITHOUT ROWID;
-- keys: db_uid (32 hex; new for a restored copy), genesis_uid (db_uid of the first database, never changed: the
--       event-chain genesis), restored_from_uid / restored_from_snapshot / restored_at (restored copies only),
--       db_name, created_at, created_by, created_lcqc,
--       min_reader_schema ('1'), archive_dir ('lcqc-archive'; relative, or absolute for a restore that uses the
--       archive in place), backup_dir ('lcqc-backups'),
--       change_seq (+1 in every write transaction; polled by other PCs), moved_to (set when moved/restored),
--       backup_target (optional external folder, UNC preferred), it_backup ('0'/'1': IT backs up this folder),
--       last_snapshot ('YYYY-MM-DD'), last_snapshot_lock_ms

CREATE TABLE schema_version (             -- one row per migration applied; MAX(version) = user_version
  version      INTEGER PRIMARY KEY,
  name         TEXT NOT NULL,             -- '0001_init'
  applied_at   TEXT NOT NULL,
  applied_by   TEXT NOT NULL,
  computer     TEXT NOT NULL,
  lcqc_version TEXT NOT NULL,
  backup_file  TEXT                       -- relative path of the pre-upgrade snapshot (NULL for 1)
);

CREATE TABLE status_transition (          -- allowed status changes; seeded and changed only by migrations
  entity       TEXT NOT NULL,             -- column | lot | method_version | record (product, line, instrument, test mix)
  from_status  TEXT NOT NULL,             -- '' = initial status of a new row
  to_status    TEXT NOT NULL,
  mode         TEXT NOT NULL DEFAULT 'manual',   -- manual | auto (recomputed from analyses) | ship | import
  needs_reason INTEGER NOT NULL DEFAULT 0 CHECK (needs_reason IN (0,1)),
  PRIMARY KEY (entity, from_status, to_status)
) WITHOUT ROWID;

CREATE TABLE event (                      -- append-only, hash-chained history of every change made by LCQC
  event_id     INTEGER PRIMARY KEY,
  at           TEXT NOT NULL,             -- UTC
  tz_offset    TEXT,                      -- '+03:00' of the PC
  by_login     TEXT NOT NULL,
  by_name      TEXT,                      -- display name from the preferences
  computer     TEXT,
  lcqc_version TEXT,
  tx_id        TEXT NOT NULL,             -- one random id per write transaction
  entity       TEXT NOT NULL,             -- product_line | product | method | method_version | lot | column |
                                          -- instrument | test_mix | analysis | document | database
  entity_id    INTEGER,
  action       TEXT NOT NULL,             -- create | update | status | link | relation | verdict | invalidate |
                                          -- ship | return | unship | repack | attention | attention_resolved |
                                          -- import | migrate | backup | check | move | restore | recovered |
                                          -- went_back | archive_issue
  from_status  TEXT,
  to_status    TEXT,
  analysis_id  INTEGER,                   -- the analysis behind an automatic status change
  detail       TEXT,                      -- JSON: create = new row; update = {"field": [old, new]}; others free
  reason       TEXT,
  prev_hash    TEXT NOT NULL,             -- hash of the previous event (genesis: sha256('lcqc-genesis' + genesis_uid))
  hash         TEXT NOT NULL UNIQUE       -- sha256 over the fields above (section 1.7)
);
CREATE INDEX ix_event_entity ON event(entity, entity_id, event_id);
CREATE INDEX ix_event_at     ON event(at);
CREATE INDEX ix_event_tx     ON event(tx_id);
```

Products, test methods, lots, columns, registers:

```sql
CREATE TABLE product_line (               -- e.g. "C18 classic": holds the number patterns
  line_id        INTEGER PRIMARY KEY,
  uid            TEXT NOT NULL UNIQUE DEFAULT (lower(hex(randomblob(16)))),
  name           TEXT NOT NULL COLLATE NOCASE UNIQUE CHECK (length(trim(name)) > 0),
  serial_pattern TEXT,                    -- template (C18-YYYY######) or 're:<regex>'; NULL = no check
  lot_pattern    TEXT,
  pattern_policy TEXT NOT NULL DEFAULT 'warn',   -- warn | refuse
  status         TEXT NOT NULL DEFAULT 'active', -- active | retired
  notes          TEXT,
  created_at TEXT NOT NULL, created_by TEXT NOT NULL, updated_at TEXT, updated_by TEXT,
  row_version    INTEGER NOT NULL DEFAULT 1
);

CREATE TABLE test_method (                -- a named test, e.g. "RP standard test 150 mm"
  method_id   INTEGER PRIMARY KEY,
  uid         TEXT NOT NULL UNIQUE DEFAULT (lower(hex(randomblob(16)))),
  name        TEXT NOT NULL COLLATE NOCASE UNIQUE CHECK (length(trim(name)) > 0),
  description TEXT,
  created_at TEXT NOT NULL, created_by TEXT NOT NULL, updated_at TEXT, updated_by TEXT,
  row_version INTEGER NOT NULL DEFAULT 1
);

CREATE TABLE method_version (             -- frozen once approved; a change is a new version
  version_id      INTEGER PRIMARY KEY,
  uid             TEXT NOT NULL UNIQUE DEFAULT (lower(hex(randomblob(16)))),
  method_id       INTEGER NOT NULL REFERENCES test_method(method_id),
  version_no      INTEGER NOT NULL CHECK (version_no >= 1),
  status          TEXT NOT NULL DEFAULT 'draft',  -- draft | approved | retired
  settings_json   TEXT NOT NULL,          -- get_current_settings(..., rt_user) with LCQC_METHOD_PER_RUN_FIELDS blanked (1.5)
  settings_sha256 TEXT NOT NULL CHECK (length(settings_sha256) = 64),   -- lcqc_settings_hash(): LCQC_SETTINGS_HASH_EXCLUDE removed
  conditions_json TEXT,                   -- test conditions printed on reports: existing tpars keys mp, flow, temp, inj, sp
                                          -- (wavelength and test mix come with the Phase 3 certificate template)
  change_note     TEXT,
  lcqc_version    TEXT NOT NULL,
  approved_at TEXT, approved_by TEXT, retired_at TEXT, retired_by TEXT,
  created_at TEXT NOT NULL, created_by TEXT NOT NULL, updated_at TEXT, updated_by TEXT,
  row_version     INTEGER NOT NULL DEFAULT 1,
  UNIQUE (method_id, version_no)
);
CREATE UNIQUE INDEX ux_method_one_approved ON method_version(method_id) WHERE status = 'approved';

CREATE TABLE product (                    -- the SKU
  product_id   INTEGER PRIMARY KEY,
  uid          TEXT NOT NULL UNIQUE DEFAULT (lower(hex(randomblob(16)))),
  part_number  TEXT NOT NULL CHECK (length(trim(part_number)) > 0),
  part_key     TEXT NOT NULL UNIQUE,      -- lcqc_key(part_number)
  name         TEXT NOT NULL,
  line_id      INTEGER REFERENCES product_line(line_id),   -- NULL: no line (no pattern)
  phase        TEXT,                      -- phase chemistry, e.g. 'C18, endcapped'
  length_mm    REAL CHECK (length_mm   IS NULL OR length_mm   > 0),
  id_mm        REAL CHECK (id_mm       IS NULL OR id_mm       > 0),
  particle_um  REAL CHECK (particle_um IS NULL OR particle_um > 0),
  pore_A       REAL CHECK (pore_A      IS NULL OR pore_A      > 0),
  hardware     TEXT,
  default_method_id     INTEGER REFERENCES test_method(method_id),
  reference_analysis_id INTEGER REFERENCES analysis(analysis_id),   -- the product's reference chromatogram
  status       TEXT NOT NULL DEFAULT 'active',  -- active | retired
  notes        TEXT,
  created_at TEXT NOT NULL, created_by TEXT NOT NULL, updated_at TEXT, updated_by TEXT,
  row_version  INTEGER NOT NULL DEFAULT 1
);
CREATE INDEX ix_product_line ON product(line_id);

CREATE TABLE lot (                        -- packing lot = bulk media batch (one media batch can feed several SKUs)
  lot_id          INTEGER PRIMARY KEY,
  uid             TEXT NOT NULL UNIQUE DEFAULT (lower(hex(randomblob(16)))),
  lot_number      TEXT NOT NULL CHECK (length(trim(lot_number)) > 0),
  lot_key         TEXT NOT NULL UNIQUE,   -- lcqc_key(lot_number)
  kind            TEXT NOT NULL DEFAULT 'media',  -- media | packing (packing batches: see Q2)
  parent_lot_id   INTEGER REFERENCES lot(lot_id),
  line_id         INTEGER REFERENCES product_line(line_id),  -- intended line, for the lot pattern; NULL = any
  material        TEXT,
  manufactured_on TEXT CHECK (manufactured_on IS NULL OR manufactured_on GLOB '[0-9][0-9][0-9][0-9]-[0-1][0-9]-[0-3][0-9]'),
  supplier        TEXT,
  supplier_lot    TEXT,
  status          TEXT NOT NULL DEFAULT 'open',   -- open | blocked | closed
  pattern_ok      INTEGER NOT NULL DEFAULT 1 CHECK (pattern_ok IN (0,1)),
  notes           TEXT,
  created_at TEXT NOT NULL, created_by TEXT NOT NULL, updated_at TEXT, updated_by TEXT,
  row_version     INTEGER NOT NULL DEFAULT 1,
  CHECK (parent_lot_id IS NULL OR parent_lot_id <> lot_id)
);
CREATE INDEX ix_lot_parent ON lot(parent_lot_id);
CREATE INDEX ix_lot_line   ON lot(line_id);

CREATE TABLE lot_property (               -- the lot's own CoA data, open-ended
  lot_id     INTEGER NOT NULL REFERENCES lot(lot_id),
  name       TEXT NOT NULL,               -- canonical: psd_d10_um, psd_d50_um, psd_d90_um, psd_span, surface_area_m2g,
                                          -- pore_size_A, pore_volume_mLg, carbon_pct, coverage_umol_m2, metal_<El>_ppm
  value_num  REAL,
  value_text TEXT,
  unit       TEXT,
  method     TEXT,                        -- e.g. 'laser diffraction', 'BET'
  updated_at TEXT NOT NULL, updated_by TEXT NOT NULL,
  PRIMARY KEY (lot_id, name),
  CHECK (value_num IS NOT NULL OR value_text IS NOT NULL)
) WITHOUT ROWID;

CREATE TABLE lc_column (                  -- one physical column ('column' is an SQL keyword)
  column_id       INTEGER PRIMARY KEY,
  uid             TEXT NOT NULL UNIQUE DEFAULT (lower(hex(randomblob(16)))),
  serial          TEXT NOT NULL CHECK (length(trim(serial)) > 0),
  serial_key      TEXT NOT NULL UNIQUE,   -- lcqc_key(serial): unique company-wide (Q1)
  product_id      INTEGER NOT NULL REFERENCES product(product_id),
  lot_id          INTEGER REFERENCES lot(lot_id),   -- required by the app; NULL only for legacy imports ("no lot")
  packed_on       TEXT CHECK (packed_on IS NULL OR packed_on GLOB '[0-9][0-9][0-9][0-9]-[0-1][0-9]-[0-3][0-9]'),
  packing_station TEXT,
  packed_by       TEXT,
  hardware_lot    TEXT,
  hardware_key    TEXT,                   -- lcqc_key(hardware_lot)
  status          TEXT NOT NULL DEFAULT 'packed',   -- section 1.3
  order_ref       TEXT,                   -- mirror of the open shipment (NULL when none); history in `shipment`
  shipped_on      TEXT CHECK (shipped_on IS NULL OR shipped_on GLOB '[0-9][0-9][0-9][0-9]-[0-1][0-9]-[0-3][0-9]'),
  attention       TEXT,                   -- NULL | release_basis_changed (1.3); cleared only with a reason
  attention_at    TEXT,
  pattern_ok      INTEGER NOT NULL DEFAULT 1 CHECK (pattern_ok IN (0,1)),   -- 0: accepted against a 'warn' pattern
  notes           TEXT,
  created_at TEXT NOT NULL, created_by TEXT NOT NULL, updated_at TEXT, updated_by TEXT,
  row_version     INTEGER NOT NULL DEFAULT 1
);
CREATE INDEX ix_column_product  ON lc_column(product_id);
CREATE INDEX ix_column_lot      ON lc_column(lot_id);
CREATE INDEX ix_column_status   ON lc_column(status);
CREATE INDEX ix_column_packed   ON lc_column(packed_on);
CREATE INDEX ix_column_hardware ON lc_column(hardware_key) WHERE hardware_key IS NOT NULL;
CREATE INDEX ix_column_station  ON lc_column(packing_station COLLATE NOCASE, packed_on);
CREATE INDEX ix_column_attn     ON lc_column(attention) WHERE attention IS NOT NULL;

CREATE TABLE shipment (                   -- every shipment of a column; rows are never deleted
  shipment_id   INTEGER PRIMARY KEY,
  uid           TEXT NOT NULL UNIQUE DEFAULT (lower(hex(randomblob(16)))),
  column_id     INTEGER NOT NULL REFERENCES lc_column(column_id),
  order_ref     TEXT NOT NULL CHECK (length(trim(order_ref)) > 0),   -- order / delivery reference, free text
  order_key     TEXT NOT NULL,            -- lcqc_key(order_ref)
  shipped_on    TEXT NOT NULL CHECK (shipped_on GLOB '[0-9][0-9][0-9][0-9]-[0-1][0-9]-[0-3][0-9]'),
  shipped_by    TEXT NOT NULL,
  returned_on   TEXT CHECK (returned_on IS NULL OR returned_on GLOB '[0-9][0-9][0-9][0-9]-[0-1][0-9]-[0-3][0-9]'),
  return_ref    TEXT,                     -- RMA / complaint reference, searchable
  return_key    TEXT,                     -- lcqc_key(return_ref)
  return_reason TEXT,
  undone_at     TEXT,                     -- "undo shipping" (entered by mistake): the row stays, marked
  undo_reason   TEXT,
  created_at TEXT NOT NULL, created_by TEXT NOT NULL, updated_at TEXT, updated_by TEXT,
  row_version   INTEGER NOT NULL DEFAULT 1,
  CHECK ((undone_at IS NULL) = (undo_reason IS NULL)),
  CHECK (returned_on IS NULL OR undone_at IS NULL)
);
CREATE INDEX ix_shipment_column ON shipment(column_id, shipped_on);
CREATE INDEX ix_shipment_order  ON shipment(order_key);
CREATE INDEX ix_shipment_return ON shipment(return_key) WHERE return_key IS NOT NULL;
CREATE UNIQUE INDEX ux_shipment_open ON shipment(column_id) WHERE returned_on IS NULL AND undone_at IS NULL;

CREATE TABLE instrument (
  instrument_id INTEGER PRIMARY KEY,
  uid           TEXT NOT NULL UNIQUE DEFAULT (lower(hex(randomblob(16)))),
  name          TEXT NOT NULL COLLATE NOCASE UNIQUE CHECK (length(trim(name)) > 0),   -- 'HPLC-2 (Nexera)'
  model TEXT, serial_no TEXT, location TEXT,
  match_text    TEXT,                     -- one string per line, matched (case-insensitive substring) against the raw
                                          -- file's instrument/system name metadata and the file name (4.4)
  status        TEXT NOT NULL DEFAULT 'active',   -- active | retired
  notes TEXT,
  created_at TEXT NOT NULL, created_by TEXT NOT NULL, updated_at TEXT, updated_by TEXT,
  row_version   INTEGER NOT NULL DEFAULT 1
);

CREATE TABLE test_mix (
  test_mix_id INTEGER PRIMARY KEY,
  uid         TEXT NOT NULL UNIQUE DEFAULT (lower(hex(randomblob(16)))),
  name        TEXT NOT NULL COLLATE NOCASE,       -- 'RP test mix 1'
  lot_number  TEXT NOT NULL COLLATE NOCASE,
  expires_on  TEXT CHECK (expires_on IS NULL OR expires_on GLOB '[0-9][0-9][0-9][0-9]-[0-1][0-9]-[0-3][0-9]'),
  composition TEXT,                               -- 'uracil; toluene; naphthalene'
  status      TEXT NOT NULL DEFAULT 'active',     -- active | retired
  notes TEXT,
  created_at TEXT NOT NULL, created_by TEXT NOT NULL, updated_at TEXT, updated_by TEXT,
  row_version INTEGER NOT NULL DEFAULT 1,
  UNIQUE (name, lot_number)
);
CREATE INDEX ix_test_mix_lot ON test_mix(lot_number COLLATE NOCASE);
```

Archive, analyses, results, documents:

```sql
CREATE TABLE archive_file (               -- every file in the managed archive; append-only
  sha256        TEXT PRIMARY KEY CHECK (length(sha256) = 64 AND sha256 NOT GLOB '*[^0-9a-f]*'),
  kind          TEXT NOT NULL,            -- analysis | document | import | trace
  rel_path      TEXT NOT NULL UNIQUE,     -- 'analyses/3f/3fa2...e1.lcqc', '/' separators, relative to the archive root
  size_bytes    INTEGER NOT NULL CHECK (size_bytes > 0),
  original_name TEXT,
  added_at      TEXT NOT NULL,
  added_by      TEXT NOT NULL,
  added_on      TEXT                      -- computer
) WITHOUT ROWID;

CREATE TABLE analysis (                   -- one archived complete analysis (.lcqc)
  analysis_id       INTEGER PRIMARY KEY,  -- shown as A-000124
  uid               TEXT NOT NULL UNIQUE, -- generated before the file is written (it is in header$registry)
  file_sha256       TEXT NOT NULL REFERENCES archive_file(sha256),   -- unique among valid rows (ux_analysis_file)
  column_id         INTEGER REFERENCES lc_column(column_id),   -- NULL: not linked yet, or not a column test
  purpose           TEXT NOT NULL DEFAULT 'column_test',       -- column_test | reference | system_check | other
  method_version_id INTEGER REFERENCES method_version(version_id),
  method_name       TEXT,                 -- name of the method in use (status bar)
  settings_sha256   TEXT NOT NULL CHECK (length(settings_sha256) = 64),
  method_match      INTEGER CHECK (method_match IN (0,1)),     -- 1: settings equal the version's; NULL: no version
  instrument_id     INTEGER REFERENCES instrument(instrument_id),
  instrument_source TEXT,                 -- metadata | remembered | chosen (4.4)
  test_mix_id       INTEGER REFERENCES test_mix(test_mix_id),
  analyst           TEXT,                 -- chosen in the Save dialog (display name by default)
  sample_name       TEXT,                 -- raw file metadata
  sample_id         TEXT,
  injected_at       TEXT,                 -- 'Acquired' of the raw file from lcqc_acquired_utc(): UTC when the file gives
                                          -- a time zone, else the instrument PC's local time as written (no 'Z')
  injected_tz_known INTEGER CHECK (injected_tz_known IN (0,1)),
  injected_at_raw   TEXT,                 -- the text as the file gives it
  saved_at          TEXT NOT NULL,        -- header saved_at, converted to UTC; orders a column's analyses (1.3)
  saved_by          TEXT,
  saved_on          TEXT,                 -- header computer
  lcqc_version      TEXT NOT NULL,
  r_version         TEXT,
  format_version    INTEGER NOT NULL,
  results_status    TEXT NOT NULL,        -- current | outdated (saved before 1.2.0) | none (steps not run)
  report_fields     TEXT,                 -- JSON of the tab-9 tpars as saved
  origin            TEXT NOT NULL DEFAULT 'app',   -- app | import | outbox
  verdict           TEXT CHECK (verdict IN ('pass','fail')),   -- NULL = not decided
  verdict_by        TEXT,
  verdict_at        TEXT,
  verdict_note      TEXT,
  retest_of         INTEGER REFERENCES analysis(analysis_id),   -- a new injection repeating that test
  reprocess_of      INTEGER REFERENCES analysis(analysis_id),   -- the same injection processed again
  invalidated_at    TEXT,
  invalidated_by    TEXT,
  invalid_reason    TEXT,
  comment           TEXT,
  record_sha256     TEXT NOT NULL CHECK (length(record_sha256) = 64),   -- SHA-256 of lcqc_record_manifest() (1.7)
  created_at TEXT NOT NULL, created_by TEXT NOT NULL, updated_at TEXT, updated_by TEXT,
  row_version       INTEGER NOT NULL DEFAULT 1,
  CHECK (retest_of IS NULL OR reprocess_of IS NULL),
  CHECK (retest_of IS NULL OR retest_of <> analysis_id),
  CHECK (reprocess_of IS NULL OR reprocess_of <> analysis_id),
  CHECK ((invalidated_at IS NULL) = (invalid_reason IS NULL))
);
CREATE UNIQUE INDEX ux_analysis_file ON analysis(file_sha256) WHERE invalidated_at IS NULL;
CREATE INDEX ix_analysis_file     ON analysis(file_sha256);
CREATE INDEX ix_analysis_column   ON analysis(column_id, saved_at);
CREATE INDEX ix_analysis_injected ON analysis(injected_at);
CREATE INDEX ix_analysis_saved    ON analysis(saved_at);
CREATE INDEX ix_analysis_version  ON analysis(method_version_id);
CREATE INDEX ix_analysis_instr    ON analysis(instrument_id, saved_at);
CREATE INDEX ix_analysis_testmix  ON analysis(test_mix_id, saved_at);
CREATE INDEX ix_analysis_retest   ON analysis(retest_of)    WHERE retest_of    IS NOT NULL;
CREATE INDEX ix_analysis_reproc   ON analysis(reprocess_of) WHERE reprocess_of IS NOT NULL;

CREATE TABLE analysis_raw_file (          -- the raw vendor files inside the .lcqc
  analysis_id INTEGER NOT NULL REFERENCES analysis(analysis_id),
  seq         INTEGER NOT NULL,
  role        TEXT NOT NULL,              -- chromatogram | blank | other
  file_name   TEXT NOT NULL,
  size_bytes  INTEGER,
  md5         TEXT NOT NULL,              -- as in header$files
  sha256      TEXT NOT NULL CHECK (length(sha256) = 64),
  PRIMARY KEY (analysis_id, seq)
) WITHOUT ROWID;
CREATE INDEX ix_raw_sha ON analysis_raw_file(sha256);

CREATE TABLE analysis_peak (              -- the final peak table (after exclusions)
  analysis_id INTEGER NOT NULL REFERENCES analysis(analysis_id),
  peak_no     INTEGER NOT NULL,           -- the peak number LCQC shows
  peak_name   TEXT,                       -- Compound name when the analysis has one (Phase 3: RT windows)
  rt          REAL,
  rt_start    REAL,
  rt_end      REAL,
  height      REAL,
  area        REAL,
  area_pct    REAL,
  PRIMARY KEY (analysis_id, peak_no)
) WITHOUT ROWID;
CREATE INDEX ix_peak_name ON analysis_peak(peak_name COLLATE NOCASE) WHERE peak_name IS NOT NULL;

CREATE TABLE analysis_result (            -- summary results, long format (section 2.5)
  analysis_id INTEGER NOT NULL REFERENCES analysis(analysis_id),
  metric      TEXT NOT NULL,              -- canonical code (N_USP, Tf, Rs_USP, ...) or '<source>.<column>'
  peak_no     INTEGER NOT NULL DEFAULT 0, -- 0 = column-level value
  peak2_no    INTEGER NOT NULL DEFAULT 0, -- second peak of a pair metric, else 0
  value       REAL,                       -- NULL when LCQC gave NA
  value_text  TEXT,
  PRIMARY KEY (analysis_id, metric, peak_no, peak2_no)
) WITHOUT ROWID;
CREATE INDEX ix_result_metric ON analysis_result(metric, peak_no, analysis_id);

CREATE TABLE analysis_trace (             -- down-sampled chromatogram for fast overlays (derived; the .lcqc is the record)
  analysis_id  INTEGER PRIMARY KEY REFERENCES analysis(analysis_id),
  kind         TEXT NOT NULL,             -- corrected | raw
  n            INTEGER NOT NULL,
  trace_sha256 TEXT NOT NULL REFERENCES archive_file(sha256),   -- the trace file 'traces/<ab>/<sha>.trace' (2.1):
                                          -- 'LCQCTRC1', n (int32), then n float32 times and n float32 signals, little-endian
  signal_unit  TEXT
);

CREATE TABLE document (                   -- report PDFs, CoAs, trace reports now; certificates in Phase 3
  document_id   INTEGER PRIMARY KEY,
  uid           TEXT NOT NULL UNIQUE DEFAULT (lower(hex(randomblob(16)))),
  kind          TEXT NOT NULL,            -- test_report | lot_coa | media_coa | trace_report | other
                                          -- (Phase 3: column_certificate | lot_certificate)
  file_sha256   TEXT NOT NULL REFERENCES archive_file(sha256),
  number        TEXT,                     -- certificate number (Phase 3); NULL for plain documents
  revision      INTEGER NOT NULL DEFAULT 0,
  title         TEXT,
  analysis_id   INTEGER REFERENCES analysis(analysis_id),
  column_id     INTEGER REFERENCES lc_column(column_id),
  lot_id        INTEGER REFERENCES lot(lot_id),
  product_id    INTEGER REFERENCES product(product_id),
  status        TEXT NOT NULL DEFAULT 'issued',   -- issued | superseded | void
  supersedes_id INTEGER REFERENCES document(document_id),
  issued_at     TEXT NOT NULL,
  issued_by     TEXT NOT NULL,
  lcqc_version  TEXT,
  void_reason   TEXT,
  row_version   INTEGER NOT NULL DEFAULT 1,
  CHECK (analysis_id IS NOT NULL OR column_id IS NOT NULL OR lot_id IS NOT NULL OR product_id IS NOT NULL)
);
CREATE INDEX ix_doc_analysis ON document(analysis_id);
CREATE INDEX ix_doc_column   ON document(column_id);
CREATE INDEX ix_doc_lot      ON document(lot_id);
CREATE UNIQUE INDEX ux_doc_number ON document(kind, number, revision) WHERE number IS NOT NULL;

CREATE TABLE document_link (              -- further subjects of a document (replicate analyses of a certificate, the
                                          -- columns of a lot CoA); the four FK columns of `document` are the primary subject
  document_id INTEGER NOT NULL REFERENCES document(document_id),
  entity      TEXT NOT NULL,              -- analysis | column | lot | product
  entity_id   INTEGER NOT NULL,
  role        TEXT NOT NULL DEFAULT 'subject',   -- subject | replicate | reference (Phase 3 adds roles as needed)
  PRIMARY KEY (document_id, entity, entity_id)
) WITHOUT ROWID;
CREATE INDEX ix_doclink_entity ON document_link(entity, entity_id);
```

Views:

```sql
-- Analyses that count: not invalidated and not superseded by a valid re-processing.
CREATE VIEW v_analysis_current AS
SELECT a.* FROM analysis a
 WHERE a.invalidated_at IS NULL
   AND NOT EXISTS (SELECT 1 FROM analysis b
                    WHERE b.reprocess_of = a.analysis_id AND b.invalidated_at IS NULL);

-- The analysis that decides a column's status (1.3): among its current column tests that no current retest
-- repeats, the latest recorded in LCQC (saved_at, then analysis_id); imported legacy analyses only when the
-- column has nothing else, the latest by injection (else saved) time.
CREATE VIEW v_column_latest AS
SELECT c.column_id,
       (SELECT a.analysis_id FROM v_analysis_current a
         WHERE a.column_id = c.column_id AND a.purpose = 'column_test'
           AND NOT EXISTS (SELECT 1 FROM v_analysis_current r WHERE r.retest_of = a.analysis_id)
         ORDER BY (a.origin = 'import'),
                  CASE WHEN a.origin = 'import' THEN COALESCE(a.injected_at, a.saved_at) ELSE a.saved_at END DESC,
                  a.analysis_id DESC
         LIMIT 1) AS analysis_id,
       (SELECT COUNT(*) FROM analysis a
         WHERE a.column_id = c.column_id AND a.invalidated_at IS NULL AND a.purpose = 'column_test') AS n_analyses,
       (SELECT COUNT(*) FROM analysis a
         WHERE a.column_id = c.column_id AND a.invalidated_at IS NULL AND a.purpose = 'column_test'
           AND a.retest_of IS NOT NULL) AS n_retests
  FROM lc_column c;
```

Triggers (append-only history and results, no hard deletes, frozen identities, status transitions). Every message
starts with `lcqc:<code>:` (1.1):

```sql
CREATE TRIGGER event_no_update BEFORE UPDATE ON event
BEGIN SELECT RAISE(ABORT, 'lcqc:history_immutable: the history cannot be changed'); END;
CREATE TRIGGER event_no_delete BEFORE DELETE ON event
BEGIN SELECT RAISE(ABORT, 'lcqc:history_immutable: the history cannot be deleted'); END;
CREATE TRIGGER archive_file_no_update BEFORE UPDATE ON archive_file
BEGIN SELECT RAISE(ABORT, 'lcqc:archive_immutable: archived files cannot be changed'); END;
CREATE TRIGGER archive_file_no_delete BEFORE DELETE ON archive_file
BEGIN SELECT RAISE(ABORT, 'lcqc:archive_immutable: archived files cannot be deleted'); END;

CREATE TRIGGER analysis_no_delete BEFORE DELETE ON analysis
BEGIN SELECT RAISE(ABORT, 'lcqc:no_delete: analyses cannot be deleted; invalidate them'); END;
CREATE TRIGGER analysis_identity_frozen
BEFORE UPDATE OF uid, file_sha256, settings_sha256, saved_at, saved_by, lcqc_version, format_version, origin,
                 created_at, created_by ON analysis
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: the identity of a saved analysis cannot be changed'); END;
CREATE TRIGGER analysis_no_revalidate BEFORE UPDATE OF invalidated_at ON analysis
WHEN OLD.invalidated_at IS NOT NULL
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: an invalidation cannot be undone'); END;
CREATE TRIGGER analysis_result_no_update BEFORE UPDATE ON analysis_result
BEGIN SELECT RAISE(ABORT, 'lcqc:results_immutable: saved results cannot be changed'); END;
CREATE TRIGGER analysis_result_no_delete BEFORE DELETE ON analysis_result
BEGIN SELECT RAISE(ABORT, 'lcqc:results_immutable: saved results cannot be deleted'); END;
CREATE TRIGGER analysis_peak_no_update BEFORE UPDATE ON analysis_peak
BEGIN SELECT RAISE(ABORT, 'lcqc:results_immutable: saved results cannot be changed'); END;
CREATE TRIGGER analysis_peak_no_delete BEFORE DELETE ON analysis_peak
BEGIN SELECT RAISE(ABORT, 'lcqc:results_immutable: saved results cannot be deleted'); END;
CREATE TRIGGER analysis_raw_no_update BEFORE UPDATE ON analysis_raw_file
BEGIN SELECT RAISE(ABORT, 'lcqc:results_immutable: saved results cannot be changed'); END;
CREATE TRIGGER analysis_raw_no_delete BEFORE DELETE ON analysis_raw_file
BEGIN SELECT RAISE(ABORT, 'lcqc:results_immutable: saved results cannot be deleted'); END;
CREATE TRIGGER analysis_trace_no_update BEFORE UPDATE ON analysis_trace
BEGIN SELECT RAISE(ABORT, 'lcqc:results_immutable: saved results cannot be changed'); END;
CREATE TRIGGER analysis_trace_no_delete BEFORE DELETE ON analysis_trace
BEGIN SELECT RAISE(ABORT, 'lcqc:results_immutable: saved results cannot be deleted'); END;
CREATE TRIGGER document_identity_frozen
BEFORE UPDATE OF uid, kind, file_sha256, number, revision, issued_at, issued_by ON document
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: the identity of a document cannot be changed'); END;
CREATE TRIGGER document_no_delete BEFORE DELETE ON document
BEGIN SELECT RAISE(ABORT, 'lcqc:no_delete: documents cannot be deleted; void them'); END;
CREATE TRIGGER document_link_no_update BEFORE UPDATE ON document_link
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: document links cannot be changed'); END;
CREATE TRIGGER document_link_no_delete BEFORE DELETE ON document_link
BEGIN SELECT RAISE(ABORT, 'lcqc:no_delete: document links cannot be deleted; void the document'); END;
CREATE TRIGGER shipment_no_delete BEFORE DELETE ON shipment
BEGIN SELECT RAISE(ABORT, 'lcqc:no_delete: shipments cannot be deleted; undo them'); END;
CREATE TRIGGER shipment_identity_frozen
BEFORE UPDATE OF uid, column_id, order_ref, order_key, shipped_on, shipped_by, created_at, created_by ON shipment
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: a shipment cannot be changed; undo it and ship again'); END;
CREATE TRIGGER shipment_closed BEFORE UPDATE OF returned_on, undone_at ON shipment
WHEN OLD.returned_on IS NOT NULL OR OLD.undone_at IS NOT NULL
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: a returned or undone shipment cannot be changed'); END;

CREATE TRIGGER product_line_no_delete BEFORE DELETE ON product_line
BEGIN SELECT RAISE(ABORT, 'lcqc:no_delete: records are never deleted; retire them'); END;
CREATE TRIGGER product_no_delete BEFORE DELETE ON product
BEGIN SELECT RAISE(ABORT, 'lcqc:no_delete: records are never deleted; retire them'); END;
CREATE TRIGGER lot_no_delete BEFORE DELETE ON lot
BEGIN SELECT RAISE(ABORT, 'lcqc:no_delete: records are never deleted; close the lot'); END;
CREATE TRIGGER column_no_delete BEFORE DELETE ON lc_column
BEGIN SELECT RAISE(ABORT, 'lcqc:no_delete: records are never deleted; void or scrap the column'); END;
CREATE TRIGGER instrument_no_delete BEFORE DELETE ON instrument
BEGIN SELECT RAISE(ABORT, 'lcqc:no_delete: records are never deleted; retire them'); END;
CREATE TRIGGER test_mix_no_delete BEFORE DELETE ON test_mix
BEGIN SELECT RAISE(ABORT, 'lcqc:no_delete: records are never deleted; retire them'); END;
CREATE TRIGGER test_method_no_delete BEFORE DELETE ON test_method
BEGIN SELECT RAISE(ABORT, 'lcqc:no_delete: records are never deleted'); END;
CREATE TRIGGER method_version_no_delete BEFORE DELETE ON method_version
BEGIN SELECT RAISE(ABORT, 'lcqc:no_delete: method versions are never deleted; retire them'); END;
CREATE TRIGGER method_version_frozen BEFORE UPDATE ON method_version
WHEN OLD.status <> 'draft' AND (NEW.settings_json IS NOT OLD.settings_json OR NEW.settings_sha256 IS NOT OLD.settings_sha256
  OR NEW.conditions_json IS NOT OLD.conditions_json OR NEW.method_id IS NOT OLD.method_id OR NEW.version_no IS NOT OLD.version_no)
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: an approved or retired method version cannot be changed'); END;

CREATE TRIGGER column_status_ins BEFORE INSERT ON lc_column
WHEN NOT EXISTS (SELECT 1 FROM status_transition WHERE entity = 'column' AND from_status = '' AND to_status = NEW.status)
BEGIN SELECT RAISE(ABORT, 'lcqc:status_initial: status not allowed'); END;
CREATE TRIGGER column_status_upd BEFORE UPDATE OF status ON lc_column
WHEN OLD.status <> NEW.status AND NOT EXISTS (SELECT 1 FROM status_transition
      WHERE entity = 'column' AND from_status = OLD.status AND to_status = NEW.status)
BEGIN SELECT RAISE(ABORT, 'lcqc:status_change: status change not allowed'); END;
CREATE TRIGGER lot_status_ins BEFORE INSERT ON lot
WHEN NOT EXISTS (SELECT 1 FROM status_transition WHERE entity = 'lot' AND from_status = '' AND to_status = NEW.status)
BEGIN SELECT RAISE(ABORT, 'lcqc:status_initial: status not allowed'); END;
CREATE TRIGGER lot_status_upd BEFORE UPDATE OF status ON lot
WHEN OLD.status <> NEW.status AND NOT EXISTS (SELECT 1 FROM status_transition
      WHERE entity = 'lot' AND from_status = OLD.status AND to_status = NEW.status)
BEGIN SELECT RAISE(ABORT, 'lcqc:status_change: status change not allowed'); END;
CREATE TRIGGER method_version_status_ins BEFORE INSERT ON method_version
WHEN NOT EXISTS (SELECT 1 FROM status_transition WHERE entity = 'method_version' AND from_status = '' AND to_status = NEW.status)
BEGIN SELECT RAISE(ABORT, 'lcqc:status_initial: status not allowed'); END;
CREATE TRIGGER method_version_status_upd BEFORE UPDATE OF status ON method_version
WHEN OLD.status <> NEW.status AND NOT EXISTS (SELECT 1 FROM status_transition
      WHERE entity = 'method_version' AND from_status = OLD.status AND to_status = NEW.status)
BEGIN SELECT RAISE(ABORT, 'lcqc:status_change: status change not allowed'); END;
CREATE TRIGGER product_status_upd BEFORE UPDATE OF status ON product
WHEN OLD.status <> NEW.status AND NOT EXISTS (SELECT 1 FROM status_transition
      WHERE entity = 'record' AND from_status = OLD.status AND to_status = NEW.status)
BEGIN SELECT RAISE(ABORT, 'lcqc:status_change: status change not allowed'); END;
CREATE TRIGGER product_line_status_upd BEFORE UPDATE OF status ON product_line
WHEN OLD.status <> NEW.status AND NOT EXISTS (SELECT 1 FROM status_transition
      WHERE entity = 'record' AND from_status = OLD.status AND to_status = NEW.status)
BEGIN SELECT RAISE(ABORT, 'lcqc:status_change: status change not allowed'); END;
CREATE TRIGGER instrument_status_upd BEFORE UPDATE OF status ON instrument
WHEN OLD.status <> NEW.status AND NOT EXISTS (SELECT 1 FROM status_transition
      WHERE entity = 'record' AND from_status = OLD.status AND to_status = NEW.status)
BEGIN SELECT RAISE(ABORT, 'lcqc:status_change: status change not allowed'); END;
CREATE TRIGGER test_mix_status_upd BEFORE UPDATE OF status ON test_mix
WHEN OLD.status <> NEW.status AND NOT EXISTS (SELECT 1 FROM status_transition
      WHERE entity = 'record' AND from_status = OLD.status AND to_status = NEW.status)
BEGIN SELECT RAISE(ABORT, 'lcqc:status_change: status change not allowed'); END;
```

`retest_of` and `reprocess_of` are not frozen: a wrong relation can be corrected with a reason
(`lcqc_db_set_relation()`, event `relation`), which also recomputes `record_sha256` (critique 24). Phase 4 freezes
them for signed records.

Seed rows (section 1.3 explains them):

```sql
INSERT INTO status_transition (entity, from_status, to_status, mode, needs_reason) VALUES
 ('record','active','retired','manual',1), ('record','retired','active','manual',1),
 ('lot','','open','manual',0), ('lot','','closed','import',0),
 ('lot','open','blocked','manual',1), ('lot','open','closed','manual',0),
 ('lot','blocked','open','manual',1), ('lot','blocked','closed','manual',1), ('lot','closed','open','manual',1),
 ('method_version','','draft','manual',0),
 ('method_version','draft','approved','manual',0), ('method_version','draft','retired','manual',1),
 ('method_version','approved','retired','manual',1),
 ('column','','packed','manual',0),
 ('column','','passed','import',0), ('column','','failed','import',0),
 ('column','','shipped','import',0), ('column','','scrapped','import',0),
 ('column','packed','in_test','auto',0), ('column','packed','passed','auto',0), ('column','packed','failed','auto',0),
 ('column','packed','scrapped','manual',1), ('column','packed','void','manual',1),
 ('column','in_test','passed','auto',0), ('column','in_test','failed','auto',0), ('column','in_test','packed','auto',0),
 ('column','in_test','scrapped','manual',1),
 ('column','passed','in_test','auto',0), ('column','passed','failed','auto',0), ('column','passed','packed','auto',0),
 ('column','passed','shipped','ship',0), ('column','passed','scrapped','manual',1),
 ('column','failed','in_test','auto',0), ('column','failed','passed','auto',0), ('column','failed','packed','auto',0),
 ('column','failed','scrapped','manual',1),
 ('column','shipped','returned','manual',1), ('column','shipped','passed','manual',1),
 ('column','returned','in_test','auto',0), ('column','returned','passed','auto',0), ('column','returned','failed','auto',0),
 ('column','returned','shipped','ship',1), ('column','returned','scrapped','manual',1),
 ('column','returned','packed','repack',1);
```

Repacking keeps the serial (decided, section 9): `returned -> packed` is a `repack` row; `failed -> packed` is the
same pair as the automatic fallback after an invalidation, so one row serves both (the primary key is the pair). The
trigger checks only the pair; `lcqc_db_repack()` always requires a reason and writes action `repack`, while the
automatic recomputation writes action `status` with the analysis behind it. A lab that issues a new serial on
repacking scraps the old column and creates a new one (the old serial goes into its notes); no schema change.

Note on the check: `spec_check/run.R` creates a file database, runs every `sql` block of this document (one
transaction per statement), then exercises the rules: NOCASE uniqueness, initial-status and transition triggers,
append-only and no-delete triggers, frozen analysis identity, frozen approved method version, invalidation needing a
reason, `v_column_latest` with a re-processing, and the document target CHECK. Re-run after the critique revision
(`spec_check/run.R` extended): `*_key` uniqueness, shipment history (ship O1, return, re-ship O2: both rows kept, a
second open shipment refused, a returned shipment frozen), the partial unique index on `analysis.file_sha256`
(re-recording the file of an invalidated analysis allowed), relation correction allowed, an invalidation that cannot
be undone, `v_column_latest` ordering (saved_at, retest priority, imports last, purpose filter), `document_link`, the
`lcqc:<code>:` prefix on every trigger message, and `SELECT user_version FROM pragma_user_version` inside a
transaction.

Size: 5,000 analyses/year x ~80 result rows = 400,000 small rows (~20 MB) plus peaks, events and registry rows: about
25 MB per year in the database file. Traces (5,000 x 12 KB = 60 MB/year) and the archive (0.3-5 MB per `.lcqc`,
more with PDA data) live outside it, as immutable files that need no snapshot.

### 1.3 Status values and transitions

**Column** (`lc_column.status`): `packed`, `in_test`, `passed`, `failed`, `shipped`, `returned`, `scrapped`, `void`.

| from \ to | packed | in_test | passed | failed | shipped | returned | scrapped | void |
|---|---|---|---|---|---|---|---|---|
| packed | | auto | auto | auto | | | R | R (no analyses) |
| in_test | auto | | auto | auto | | | R | |
| passed | auto | auto | | auto | ship | | R | |
| failed | auto / repack R | auto | auto | | | | R | |
| shipped | | | R (undo shipping) | | | R | | |
| returned | repack R | auto | auto | auto | ship R | | R | |
| scrapped, void | terminal | | | | | | | |

* **auto**: after any change to a column's analyses (new analysis, verdict change, invalidation, re-link, relation
  change), inside the same transaction, `.lcqc_db_column_recompute(con, ctx, column_id, analysis_id = NULL)` (WP1,
  the only owner of these rules) gives a column in `packed | in_test | passed | failed` the status of its deciding
  analysis (`v_column_latest`): verdict `pass` -> `passed`, `fail` -> `failed`, none -> `in_test`; no current column
  test -> `packed`. A `returned` column moves only when a new analysis is recorded after the return.
  `shipped`, `scrapped` and `void` never change automatically; the Save dialog says so and refuses to record against
  `scrapped`/`void`, and asks to mark a `shipped` column `returned` first. Each automatic change writes an `event`
  with `analysis_id`.
* **Deciding analysis** (`v_column_latest`): only `purpose = 'column_test'`, only current analyses
  (`v_analysis_current`: not invalidated, not superseded by a re-processing), never one that a current retest
  repeats (the relation has priority over any clock). Among the rest: the latest `saved_at` (UTC, the processing PC's
  clock, present in every `.lcqc`; outbox entries keep their original `saved_at`, so a test saved offline at 10:00
  does not override a retest saved at 11:00 when it reaches the database at 12:00), ties by `analysis_id`.
  `injected_at` is for display and trends only: it mixes the instrument PC's clock with the processing PC's and is
  missing for CSV files. Imported legacy analyses (`origin = 'import'`) decide only when the column has no other
  current column test, and then by `COALESCE(injected_at, saved_at)`: importing old files never changes the status
  of a column already tested in LCQC.
* **ship**: only through `lcqc_db_ship()`: latest current verdict must be `pass`, the lot (and its parent) must not
  be `blocked`; inserts a `shipment` row and mirrors `order_ref`/`shipped_on` on the column.
  **Return** (`lcqc_db_return()`, `shipped -> returned`, reason): fills `returned_on`, `return_ref` (RMA/complaint
  reference) and `return_reason` on the open shipment and clears the mirror. **Undo shipping**
  (`lcqc_db_unship()`, `shipped -> passed`, reason): fills `undone_at`/`undo_reason` (the row stays and is shown
  struck through) and clears the mirror. **Re-ship** (`returned -> shipped`, reason): a new `shipment` row. Forward
  trace, recall list and order search read `shipment`, so every customer a column ever went to is found.
* **Attention** (`lc_column.attention = 'release_basis_changed'`): when a verdict change, invalidation, re-link or
  relation change touches the deciding analysis of a column in `shipped` or `returned` (or leaves it without a
  current passing column test), the same transaction sets `attention`, `attention_at` and writes an `event`
  (`attention`, with the analysis). The Save/verdict/invalidate dialogs warn first ("C18-... was shipped on
  2026-12-02 to order 4711; this change removes its passing test") and need a reason. The flag is cleared only by
  `lcqc_db_attention_resolve(db, serial, reason)` (event `attention_resolved`): a required close-out with a reason
  (decided, section 9). Columns page filter chip *Attention*; a section in the lot's forward trace.
* **R**: reason required. `void` only for a column with no analyses (checked in R): the fix for a mistyped serial.
* "Retested" is not a status: a badge "retest x n" from `v_column_latest.n_retests`.

**Lot**: `open -> blocked (R) | closed`; `blocked -> open (R) | closed (R)`; `closed -> open (R)`. New columns
from a blocked lot need a reason (warning); from a closed lot they are refused (reopen first). Phase 3 adds
`released` (lot certificate) as seed rows.

**Method version**: `draft -> approved -> retired (R)`, `draft -> retired (R)` (withdrawn). Approving version n
retires the approved one before it in the same transaction (`ux_method_one_approved`).

**Product, product line, instrument, test mix** (`record`): `active <-> retired (R)`. A retired product gets no new
columns; a retired instrument or test mix is not offered; an expired test mix (`expires_on` < today) is offered with
a warning and needs a reason.

**Analysis**: `verdict` NULL -> pass/fail; a later change needs a reason (`event` action `verdict`). Invalidation:
one way, reason required; the analysis stays visible (struck through), is excluded from status computation, trends,
overlays and "latest" by default, and its file may be recorded again correctly (`ux_analysis_file` covers valid rows
only). Re-link to another column and relation correction (`retest_of` / `reprocess_of`): reason required. Every
change to verdict, column, purpose, method version, relations or invalidation recomputes `analysis.record_sha256`
(1.7) in the same transaction.

### 1.4 Serial and lot patterns

`product_line.serial_pattern` / `lot_pattern` hold a **template** or `re:<regex>` (PCRE).

| Template | Meaning |
|---|---|
| `#` | one digit |
| `@` | one letter |
| `?` | one letter or digit |
| `YYYY` | year `(19|20)\d\d` |
| `YY` | two digits |
| `MM` | month `0[1-9]|1[0-2]` |
| `WW` | week `0[1-9]|[1-4]\d|5[0-3]` |
| `*` | one or more of `[A-Za-z0-9_-]` |
| `\x` | the literal character x |

Everything else is literal; matching ignores case. `C18-YYYY######` -> `^C18-(19|20)\d\d\d{6}$`.

* **On entry** (forms, New columns, import, Save dialog): full match. Policy per line: `warn` (default) shows the
  mismatch next to the field, the user confirms, the row is stored with `pattern_ok = 0` (filter "serials not
  matching their pattern"); `refuse` blocks the entry. Why warn by default: serials are free text by decision, legacy
  numbers and rework suffixes exist, and a logged exception is better than a workaround. A pattern change never
  touches existing rows. The lot pattern uses `lot.line_id`, or the line of the product when a lot is created from a
  column form.
* **Reading from text**: the same regex unanchored, bounded by `(?<![[:alnum:]])...(?![[:alnum:]])`, all active
  lines tried (`lcqc_pattern_find()`), candidates then looked up in the registry (section 4.3).

### 1.5 Test method versions

* `test_method` = a named test; `product.default_method_id` points to the one a SKU uses (a method can serve many
  SKUs).
* `method_version` freezes the method file (`settings_json`), its hash, and the test conditions printed on reports
  (`conditions_json`: the existing tab-9 keys `mp, flow, temp, inj, sp`). Triggers make an approved or retired
  version immutable.
* **Per-run fields never travel with a method.** `get_current_settings()` also saves the tab-9 per-column fields
  and the RT range the app filled in. `lcqc_db_method_version_new()` therefore blanks `LCQC_METHOD_PER_RUN_FIELDS`
  before storing `settings_json`: `rpr$tpars_sn, tpars_pn, tpars_desc, tpars_bn, tpars_oper, tpars_dnum,
  tpars_bp`, the tab-8 column length, i.d. and particle size (`perf$tplate` and `perf$addmets` inputs), and the
  `dimp` RT limits unless set by the user (the app passes `rt_user`, as the snapshot does). `lcqc_apply_method()`
  never loads those fields, and after loading re-applies the column link's registry values (4.3), so the analyst,
  serial and lot of the session that created the method can never reach a new analysis (critique 1).
* `lcqc_settings_hash(settings)`: SHA-256 of canonical JSON (`jsonlite::toJSON(auto_unbox = TRUE, digits = NA,
  null = "null")` after sorting list names recursively) of the settings minus `LCQC_SETTINGS_HASH_EXCLUDE`, an
  explicit list of paths in `R/analysis_summary.R`: `lcqc_version`, every `rpr$tpars_*` field, the report layout
  fields (`rpr$fontsize, asprat, asprat_tpa, expath`), the tab-8 column dimensions (length, i.d., particle size;
  flow stays in: it is a method condition), and the `dimp` RT limits
  when not user-set. The input is always `content$settings` exactly as stored in the `.lcqc` (at save) and the same
  `get_current_settings(..., rt_user)` result (at method-version creation), so both sides hash the same thing. An
  LCQC update therefore does not turn every analysis into a "settings differ" warning.
* Each analysis stores `method_version_id` (the approved version linked at save time, or NULL), `method_name`,
  `settings_sha256` and `method_match` (1 when equal to the version's hash). A mismatch is allowed and shown with a
  warning icon (a technician who adjusted integration is not blocked); Phase 4 compliance mode can forbid it.
* Phase 3 adds by migration `method_spec` (version_id, metric, peak by name or number, min, max, unit, label), named
  peaks by RT window (`method_peak`), certificate template, and the automatic verdict. No existing column changes.

### 1.6 Schema versioning and migrations

* `R/db_schema.R` holds `LCQC_DB_SCHEMA <- 1L` and
  `.lcqc_db_migrations <- list(list(version = 1L, name = "0001_init", min_reader = 1L, sql = c(<one statement per element>), r = NULL))`.
  One statement per element avoids splitting trigger bodies; `r` is an optional `function(con)` for data backfills.
  The DDL of 1.2 is the content of version 1.
* `PRAGMA user_version` mirrors `MAX(schema_version.version)`; `meta.min_reader_schema` is the lowest LCQC schema
  that can still read the file.
* `lcqc_db_open()` (runs `lcqc_db_status()` first, never creates a file; connection flags per 3.1):
  * `db == app`: open.
  * `db < app`: "upgrade needed" state; the database opens **read-only** until the user clicks *Upgrade* (needs write
    access). `lcqc_db_upgrade()`: snapshot (3.5 method) to `lcqc-backups/before-schema-<to>-<UTC>.sqlite`,
    `integrity_check` on the snapshot, `BEGIN EXCLUSIVE`, re-read `user_version` (another PC may have upgraded),
    apply each step, insert `schema_version`, set `user_version` and `min_reader_schema`, one `event` (`database`,
    `migrate`), `COMMIT`. Any error: `ROLLBACK`, database unchanged, the snapshot stays, the error is shown. The
    dialog says that PCs with an older LCQC then open the database read-only. PCs whose session is already open
    learn it at their next write: the in-transaction identity check (3.1) sees the new `user_version`, rolls back
    and raises `lcqc_db_newer`; the app switches to read-only and offers the outbox for the unsaved analysis.
  * `db > app` and `min_reader_schema <= app`: **read-only**, banner "made by a newer LCQC; update LCQC to edit".
  * `min_reader_schema > app`: refused ("this database needs LCQC x.y or later").
* Rule: migrations are additive (new tables, nullable or defaulted columns, indexes, seed rows, re-created
  triggers). A rebuild raises `min_reader_schema` and is called out in the release notes.
* Planned additive migrations (they show the room):
  * 0002 (Phase 3): `method_spec`, `method_peak`, `certificate_template`, `batch_run`; `analysis.batch_id`;
    `document` certificate kinds (multi-analysis certificates and lot CoAs use the existing `document_link`) and a
    `cert_counter` table; lot `released` transitions; `analysis_result.spec_id`, `pass`. Phase 3 also decides the
    file format of a batch-processed analysis (it builds the same results bundle, 2.5).
  * 0003 (Phase 4): `app_user` (from the distinct logins), `signature(record_kind, record_id, record_sha256, user_id,
    meaning, signed_at, tz_offset)` signing the existing `analysis.record_sha256` (1.7), so "a changed record shows
    as unsigned" needs no change of meaning; `audit_review`, `access_log`; `analysis.record_state`
    (open/reviewed/released) with its transitions and triggers freezing relations and verdicts of signed records;
    `*_user_id` columns next to the text logins; optional audit triggers capturing edits made outside LCQC;
    `meta.compliance_mode`.

### 1.7 The event hash chain

`.lcqc_db_log(con, ctx, entity, entity_id, action, detail = NULL, reason = NULL, from_status = NULL, to_status = NULL, analysis_id = NULL)`
runs inside the write transaction (writers are serialised by `BEGIN IMMEDIATE`):

1. `prev <- SELECT event_id, hash FROM event ORDER BY event_id DESC LIMIT 1` (genesis:
   `sha256("lcqc-genesis\x1f" + meta.genesis_uid)`, so a restored copy with a new `db_uid` still verifies);
   `id <- as.integer(prev_id) + 1L`.
2. `hash <- sha256(.lcqc_hash_fields(prev, id, at, tz_offset, by_login, by_name, computer, lcqc_version, tx_id,
   entity, entity_id, action, from_status, to_status, analysis_id, detail, reason))`.
3. `INSERT` with that `event_id`.

`.lcqc_hash_fields(...)` is the one canonical serialiser (critique 14), also used by `lcqc_record_manifest()`. Each
field becomes `<tag><byte length>:<bytes>`:
* NULL/NA -> tag `N`, no length or bytes (so NULL and `""` never collide);
* integer-valued numbers (integer or double, e.g. ids) -> tag `I`, `formatC(x, format = "d", big.mark = "")`
  (never `"1e+05"`); stop if a double is not a whole number;
* other numbers -> tag `R`, `sprintf("%.17g", x)`;
* text -> tag `T`, `enc2utf8(x)`, length `nchar(x, "bytes")`.
Fields are concatenated in the order given, with no separator (the length prefixes delimit them).

`lcqc_db_check(scope = "full")` recomputes the chain. Limit, stated plainly: anyone with write access to the file can
change data with another tool without an event, or rewrite the chain; Phase 2 detects a changed or deleted event, not
an outside edit of data. Phase 4 adds trigger capture and external anchors.

**Record hash for Phase 4 signatures** (critique 22). `lcqc_record_manifest(con, analysis_id)` returns the canonical
JSON (sorted keys, `auto_unbox`, `digits = NA`) of what the record *means*: `file_sha256`, analysis `uid`, column
`uid` and serial, `purpose`, `verdict`, `verdict_by`, `verdict_at`, method version `uid`, `method_match`, instrument
and test-mix `uid`, `analyst`, the `uid`s of `retest_of` / `reprocess_of`, `invalidated_at` and `invalid_reason`.
`analysis.record_sha256` = SHA-256 of that JSON. Every write that touches one of those fields recomputes it in the same
transaction; the event of that change carries the old and new hash in its `detail`. The full check verifies
every `record_sha256`. Phase 4 signs `record_sha256`; a verdict changed after signing then shows as unsigned.

---

## 2. Archive

### 2.1 Layout

```
<database folder>\                       e.g. \\qc-server\QC\LCQC\  or  Documents\LCQC Database\
    lcqc.sqlite                          the database (name free; default lcqc.sqlite)
    lcqc.sqlite-journal                  exists only during a write (rollback journal)
    MOVED.txt                            only after a move or restore (3.5): JSON {"<old file name>": "<new path>", ...}
    .lcqc-lockprobe-<PC>-<pid>.sqlite    scratch file of the lock probe, deleted afterwards (3.3)
    lcqc-archive\
        analyses\3f\3f9a...e1.lcqc       SHA-256 of the file; first two hex digits as sub-folder
        traces\a0\a07c...19.trace        down-sampled chromatograms for overlays (analysis_trace)
        documents\b0\b07c...44.pdf       report PDFs, CoAs, trace reports
        imports\9c\9c01...77.csv         imported registry spreadsheets (provenance)
        tmp\                             partial copies <first 16 hex>-<pid>.part, cleaned by the check
    lcqc-backups\                        automatic daily snapshots and pre-upgrade snapshots
```

The archive root and backup folder are stored relative in `meta` (absolute only for a restore that uses an existing
archive in place), `archive_file.rel_path` is relative to the root with `/`: the folder can be moved or reached
through another drive letter or UNC path.

**Path length** (critique 33): the longest archive path is the base folder + ~95 characters
(`\lcqc-archive\analyses\3f\<64 hex>.lcqc`). `lcqc_db_create()` refuses a folder with `nchar(dir) > 150` and
`lcqc_db_status()` warns above that (long paths are off by default on Windows 10), with "choose a shorter folder or
map a drive letter to it".

### 2.2 Writing (`lcqc_archive_put()`), outside any transaction, in the I/O process

The copy is the slow, network-bound step, so the app runs it in the per-session background I/O process (3.3), never
in the Shiny process. The package function itself is synchronous (scripts and tests call it directly).

1. `sha <- lcqc_sha256(file)` of the local file (the temp `.lcqc`, the trace file or the chosen document).
2. `dest <- <root>/<kind>/<sha[1:2]>/<sha>.<ext>`. If `dest` exists: hash it; equal -> reuse (duplicate content);
   different -> `lcqc_archive_mismatch` (an archive file was altered), nothing written.
3. Copy to `<root>/tmp/<sha[1:16]>-<pid>.part`, hash the copy (proves the network copy), `file.rename()` to `dest`
   (atomic on the same volume/share). If the rename fails because another PC just wrote the same file, re-hash
   `dest`; equal -> fine.
4. Set read-only (`Sys.chmod(dest, "0444")`). Return `list(sha256, rel_path, size, existed)`.
5. Only then the short write transaction inserts `archive_file` and the rows that use it. If it fails, the file is an
   orphan (harmless; the check lists it and *Record it* adopts it). A row pointing to a missing file cannot arise
   from LCQC.

### 2.3 Integrity on open and on demand

* **Open** (`lcqc_archive_get(db, sha)`, in the I/O process with a time limit): copy the archive file to
  `tempdir()`, hash the **local copy** (one network read, not two), compare with the name and the row. Missing ->
  `lcqc_archive_missing`; different -> `lcqc_archive_mismatch` with expected and found hash, plus an `event`
  (`database`, `archive_issue`). Then the `.lcqc` reader checks its internal MD5. Only then is the local copy given
  to the restore. Trace files are verified the same way and cached per PC in `<data dir>/cache/traces/<sha>.trace`
  (immutable by name, so the cache never goes stale; pruned to 200 MB).
* **Check** (`lcqc_db_check()`): runs the check functions registered in `.lcqc_db_checks` (a named list; WP1
  registers `sqlite`, `chain`, `records`, `backups`; WP2 adds `archive` and `summaries`), each
  `function(db, scope, progress) -> data.frame(check, severity, object, detail)`.

| Scope | Checks | When |
|---|---|---|
| quick | `PRAGMA quick_check`; `foreign_key_check`; chain from the last checked event; files added since the last check exist | at first open of a session by a writable PC (only the quick part that is cheap: `quick_check` + last 100 events) and after each backup |
| full | quick + `integrity_check`; the whole event chain; every `record_sha256`; SHA-256 of every archive file; orphans in the archive; stale `tmp/*.part` (> 1 day) deleted | Database > Settings button; reminded monthly |
| deep | full + re-extract the summary of every archived `.lcqc` and compare with `analysis_peak`/`analysis_result`; missing trace files rebuilt | on demand (slow) |

Each run writes one `event` (`database`, `check`) with the counts and the problem list (JSON); the result table is
exportable as CSV.

### 2.4 Duplicates

| Situation | Detection | Behaviour |
|---|---|---|
| The same `.lcqc` again | `ux_analysis_file` (valid rows) | Not recorded twice: "Already saved as A-000812 (C18-..., PASS, 2026-12-20)"; offer to link it if it has no column. If the earlier row is invalidated: "saved as A-000812 and invalidated (reason); record it again?" |
| The same injection processed again, same column | `analysis_raw_file.sha256` match among valid analyses | *Re-processing of A-000812* preselected; the old analysis stays visible and stops counting (`v_analysis_current`) |
| The same injection under another serial | raw SHA-256 match among valid analyses, other column | Red warning "this chromatogram is already saved for C18-..."; going on needs a reason (logged). Invalidated analyses never raise this warning |
| A new injection on a column that has analyses | column has current analyses | *Retest of <deciding analysis>* preselected; may be unticked |
| Opened from the database and saved again | session origin | *Re-processing of <origin>* preselected |

### 2.5 Summary results stored in the database

**The results bundle** (critique 9). The package never reads the Shiny modules' state. Its input is a neutral,
versioned list built from the `chrom_*` return values:

```
bundle <- list(
  bundle_version = 1L,
  chromatogram = data.frame(time, signal, corrected),    # baseline-corrected signal when present, else NA
  signal_unit  = "mAU",
  peaks   = data.frame(peak_no, peak_name, rt, rt_start, rt_end, height, area, area_pct),  # final table (after exclusions)
  detect  = <chrom_detect Peak_Extents>, tplate = <chrom_tplate results>, asym = <chrom_asym results>,
  res = <chrom_res results>, sepf = <chrom_sepf results>, pv = <chrom_pv results>, retf = <chrom_retf results>,
  addmets = <chrom_addmets results>,                    # each NULL when the step was not run
  column = list(len_mm, id_mm, dp_um, flow),            # tab 8 inputs
  conditions = list(mp, flow, temp, inj, sp, bp),       # tab 9 tpars
  metadata = list(sample_name, sample_id, acquired_raw, acquired_source, instrument_name),
  raw_files = data.frame(seq, role, file_name, size_bytes, md5, sha256),   # hashes only; bytes stay in the state
  settings = <content$settings>)
```

* **New files**: the app builds it with `lcqc_results_bundle(snapshot)` (`utils/db_link.R`) and stores it in the
  `.lcqc` as `content$results_bundle` (an extra field that older readers ignore; `format_version` stays 1).
* **Files saved before 1.3.0** (and any file without a bundle): the package's
  `lcqc_results_bundle_legacy(content)` reads the state layout those versions wrote (`content$sync$metrics$...`,
  `sync$symmetry$outputs`, `state[["infile.files"]]`). That layout is frozen history, so the package depends on old
  files, never on the live app. Today the app's `lcqc_results_bundle()` simply calls it on the snapshot; when the app's
  state changes, only the app adapter changes. Script imports (`lcqc_db_import_analyses()`) work without Shiny.
* **Phase 3 batch processing** builds the same bundle from its `chrom_*` calls (decision recorded in 1.6).

`lcqc_analysis_summary(bundle, header)` (package, pure; the same code for a live save and an import):

* `analysis_peak` from `bundle$peaks`: peak_no, name (`Compound` when present), rt, start, end, height, area, area %.
* `analysis_result` from `lcqc_metric_map()`, the single mapping table (bundle element, column -> metric code, scope,
  label key, unit):

| metric | scope | bundle element |
|---|---|---|
| `k`, `r`, `rG` | peak | `retf` (`k`, `r`, `rG`) |
| `N_USP`, `N_TAN`, `N_AH`, `N_S5`, `N_EMG`, ... | peak | `tplate` `N_<method>` (whichever were calculated) |
| `HETP_<m>`, `h_<m>`, `E_<m>`, `W50` | peak | `tplate` |
| `Nm_<m>` | peak | N / column length in m (computed when `column$len_mm` is known) |
| `Tf`, `As` (+ TPA numerics) | peak | `asym` |
| `SN` | peak | `detect` `sn_ratio` |
| `Rs_USP` (`res_W50_1`), `Rs_W50_2`, `Rs_TAN` (`res_Wtan`), `Rs_W0`, `Rs_seprt` | pair | `res` (`id1`, `id2`) |
| `alpha` | pair | `sepf` `sep_factor` |
| `pv`, `Hp`, `Hv` | pair | `pv` |
| `t0`, `linvel`, `porosity`, `flowres`, `permeability`, ... | column (peak 0) | `retf`, `addmets` |
| `len_mm`, `id_mm`, `dp_um`, `flow`, `temp`, `bp` | column | `column`, `conditions` |
| `n_peaks` | column | count |

  Every numeric column not in the map is stored as `<element>.<column>` (no migration for new metrics, nothing
  dropped). Missing pieces are skipped, never fatal. WP2 confirms each source against the real fixture.
* `analysis_raw_file` from `bundle$raw_files` (and the blank file when tab 4 holds one).
* Trace: `corrected` if present, else `signal`; min/max per bucket down to 1,500 points (keeps apexes); written as a
  `.trace` file (format in 1.2) and archived (kind `trace`) before the transaction; `analysis_trace` indexes it.
* Header-level fields: `saved_at` (to UTC), `saved_by`, `computer`, `lcqc_version`, `r_version`, `format_version`,
  `results_status` (`outdated` when `header$lcqc_version` < 1.2.0, the same test as the app's
  `lcqc_analysis_upgrade()`; `none` when tab 8 was not run), report fields JSON, method name, `settings_sha256`
  (1.5), sample name/ID.
* **Injection time** (critique 10): `lcqc_acquired_utc(x, source)` -> `list(at, tz_known, raw)`, one parser per
  format with its own test:

| Source | Example | Result |
|---|---|---|
| Shimadzu binary (`.lcd`) | `03.02.2001 04:05:06 (UTC+01:00)` | UTC, `tz_known = 1` |
| Shimadzu `.qgd`, LCsolution | `03.02.2001 04:05:06` | local time as written, `tz_known = 0` |
| ASCII export | instrument PC's locale (`dd.mm.yyyy`, `m/d/yyyy`, 12/24 h) | parsed with the formats tried in order; ambiguous day/month -> `NA` with the raw text kept |
| CDF | `injection_date_time_stamp` `YYYYMMDDHHMMSS±ZZZZ` | UTC, `tz_known = 1` (no offset -> 0) |
| CSV, or metadata switched off in tab 1 | none | `NA` |

  Never guessed: an unknown zone stays local and is shown with "(instrument PC time)".
* Files saved before 1.2.0 (`results_status = 'outdated'`): no results (the restore refuses them too); chromatogram,
  raw hashes, trace and header fields are stored.

### 2.6 What a saved file says about itself

When an analysis is saved to the database, the app adds before writing and hashing:

```
header$registry <- list(db_uid, analysis_uid, serial, part_number, lot_number,
                        method = "<name> v<no>", method_version_uid, instrument, test_mix, analyst,
                        registered_by, registered_at)
```

The header is outside the payload MD5 but inside the file's SHA-256, so it is protected in the archive. Older
readers ignore unknown header fields; `format_version` stays 1. `analysis_uid` comes from `lcqc_db_new_uid()`
(SQLite `randomblob`, not R's RNG, which analysis code may seed). A plain Save/load download while a column is
linked carries the same field with `analysis_uid = NULL`, so a file opened elsewhere still names its column. Imported
legacy files are never rewritten.

**`header$registry` is a snapshot, the database is the truth** (critique 28). After a re-link or a serial edit the
archived file keeps the old values for good. Therefore:
* Opening from the database links the column the database names; when `header$registry` differs, a one-line note
  says so ("this file was saved for C18-...; it is now linked to C18-...").
* *Download .lcqc* writes a fresh copy whose `header$registry` reflects the database now, plus
  `header$registry$archived_sha256` (the original). The payload and its MD5 are unchanged.
* Opening any `.lcqc` whose `header$registry$serial` differs from what the database says for that `analysis_uid`
  shows a warning.

### 2.7 Files saved before Phase 2

Database > Settings > *Import analyses*: choose files or a folder (recursive `*.lcqc`). For each file: read (format,
MD5), SHA-256, duplicate check, `lcqc_results_bundle_legacy()`, serial guess (`header$registry$serial`,
`rep-tpars_sn`, Sample ID, Sample Name, file name with the line patterns), `results_status`. A review table shows
file, saved at/by, LCQC version, guessed serial (editable, type-ahead), product, state (new / duplicate / damaged /
newer format / outdated results) and an optional verdict. *Import* archives each file unchanged and records it
(`origin = 'import'`, one short transaction per file); unknown serials are imported unlinked and listed under
Analyses > "Not linked". Imported analyses never change the status of a column already tested in LCQC (1.3). One
`event` (`database`, `import`) summarises the batch. The original files stay where they were.

## 3. Concurrency and robustness on a network share

### 3.1 Connections

Every connection (`.lcqc_db_connect(db, write)`):

```
rw  <- !db$readonly                     # read-write flags for every connection of a writable database (reads too)
con <- DBI::dbConnect(RSQLite::SQLite(), enc2utf8(path),
                      flags = if (rw) RSQLite::SQLITE_RW else RSQLite::SQLITE_RO,   # never RWC: no silent creation
                      synchronous = if (rw) "full" else NULL)    # RSQLite's default is "off"; NULL avoids a warning on RO
RSQLite::sqliteSetBusyHandler(con, getOption("lcqc.db_busy_ms", 10000L))
PRAGMA foreign_keys = ON;  PRAGMA temp_store = MEMORY;  PRAGMA mmap_size = 0;  PRAGMA trusted_schema = OFF
```

* **Read-write flags for reads on a writable database** (critique 4). After a PC crashes or loses the network in the
  middle of a commit, a hot `-journal` is left. A read-only connection cannot roll it back and fails even a `SELECT`
  ("attempt to write a readonly database", verified). Every PC that may write therefore opens all its connections
  with `SQLITE_RW`; the first read rolls the journal back. Writes still happen only in `lcqc_db_write()`.
  `SQLITE_RO` is used only when the state is `readonly`, `newer`, `single_pc` or `corrupt`.
* **Rollback journal (`journal_mode = DELETE`), never WAL**: WAL needs shared memory between processes, which network
  file systems do not provide. Set at creation; checked at open: if someone switched it to `wal` with another tool,
  LCQC switches it back when it can get an exclusive lock, otherwise opens read-only and says why.
* **One connection per operation**: `lcqc_db_read(db, fun)` / `lcqc_db_write(db, fun)` open, run, close. No
  connection or lock is held while a user looks at a dialog; a sleeping PC or a dropped network leaves nothing behind;
  each operation sees other PCs' commits. Cost ~20-50 ms per open over SMB. A screen that needs several queries runs
  them in one `lcqc_db_read()` inside `BEGIN` ... `COMMIT` for a consistent snapshot.
* **Writes**: `lcqc_db_write(db, fun, reason)`:
  1. `MOVED.txt` in the database folder naming this file -> `lcqc_db_moved` before connecting.
  2. `BEGIN IMMEDIATE` (takes the write lock up front: no deadlock on lock upgrade).
  3. **Identity check** (critique 2), one statement inside the transaction, ~1 ms:
     `SELECT (SELECT user_version FROM pragma_user_version), (SELECT value FROM meta WHERE key = 'min_reader_schema'),
     (SELECT value FROM meta WHERE key = 'moved_to'), (SELECT value FROM meta WHERE key = 'db_uid')`.
     Compared with the cached `lcqc_db` object: schema higher -> `lcqc_db_newer`; `moved_to` set ->
     `lcqc_db_moved`; `db_uid` different -> `lcqc_db_different`. Any mismatch: `ROLLBACK`, raise; the app changes its
     state (3.4) and offers the outbox for unsaved work. A PC whose session started before an upgrade, move or
     restore therefore never writes into the wrong file or under old rules.
  4. A context `ctx` (tx_id, actor, computer, tz offset, LCQC version), `fun(con, ctx)` (reads current state such as
     status and `row_version` inside the transaction, never from the screen).
  5. `UPDATE meta SET value = value + 1 WHERE key = 'change_seq'` and read it back; `COMMIT`; `ROLLBACK` on any
     error. The committed `change_seq` is remembered in the PC's preferences per `db_uid` (3.2).
* **Short transactions**: reading and hashing files, result extraction, down-sampling and the archive copy all run
  *before* `BEGIN`. Target < 200 ms of lock per write on a LAN; bulk imports commit 500 rows per transaction.
* **Busy**: on "database is locked/busy" after the busy timeout, roll back, wait 0.5-2 s (random), retry up to 2
  times; then `lcqc_db_busy`: "The database is busy (another computer is saving). Nothing was saved. Try again." The
  dialog keeps the user's input. `fun` has no side effects outside the database, so a retry is safe.
* **Reads** that fail with busy are retried twice after 200 ms (a reader can see "no such table" while another
  connection holds an exclusive lock during a migration).
* **Hot journal**: a read on an `SQLITE_RO` connection failing with "attempt to write a readonly database" means a hot
  journal (a pure read can only need a write to roll one back; RSQLite does not expose the extended code 776). It is
  never inferred from a `-journal` file being there: with `journal_mode = DELETE` that file exists during every
  write by another PC.

### 3.2 Two PCs at once

* Same serial created on two PCs: the UNIQUE index on `serial_key` refuses the second -> `lcqc_db_duplicate` ("C18-...
  already exists, created by X at 10:42 on QC-PC2"); the dialog switches to the existing column.
* Same record edited on two PCs: `UPDATE ... SET ..., row_version = row_version + 1 WHERE id = ? AND row_version = ?`;
  0 rows -> `lcqc_db_conflict` ("changed on another computer; the current values are shown") and the form reloads.
* Status changes re-read the status inside the transaction and the trigger checks it again: "ship" on PC A and "mark
  failed" on PC B cannot both apply silently.
* Two analyses for the same column from two PCs: both succeed; the status is recomputed inside each transaction.
* The same `.lcqc` archived by two PCs: same SHA-256 name; one `archive_file` row; the second gets the duplicate
  message.
* **Seeing other PCs' changes**: while the Database tab is visible, the app polls `meta.change_seq` every 30 s (one
  tiny read) and on every tab activation; a change refreshes the visible lists.
* **Lost-update / time-travel detection** (critique 5): each PC keeps, per `db_uid`, the highest `change_seq` it has
  committed or read. If a later read finds a lower value, the database went back in time (a copy put over the live
  file, a file-server snapshot restored, or a write lost by broken locking). State `went_back`: a red banner
  "This database is older than what this PC saw on <date> (change <n>, now <m>). Changes may have been lost. Ask the
  administrator before saving." Saving needs an explicit *Continue anyway* (logged as `database`, `went_back`). This
  catches, without any coordination between PCs, the failure the lock probe cannot test.

### 3.3 Network-share safeguards

* **Lock probe** (`lcqc_db_lock_probe(dir)`), a basic sanity check, when a database is created or chosen and once per
  app start, on a scratch file named per PC and process (`.lcqc-lockprobe-<COMPUTERNAME>-<pid>.sqlite`, deleted
  afterwards, so PCs starting together never meet): connection A takes `BEGIN EXCLUSIVE` and writes a row;
  connection B (busy timeout 0) must fail `BEGIN IMMEDIATE`; A commits; B must then read the row. On failure it runs
  once more after 2 s before reporting. It proves that the folder supports byte-range locks and that the journal can
  be created; with SMB leases two handles of one client may be arbitrated by the client itself, so it does **not**
  prove locking between PCs. That is what the two-PC protocol (7, Q3) and the `change_seq` check (3.2) are for; the
  help says so. Failure: "File locking does not work in this folder; the database can be used safely from one PC
  only." The database then opens read-only unless the user ticks *This database is used from this PC only* (stored
  in the PC's preferences).
* **Background I/O process** (critiques 7 and 26): when a database is configured, the app starts one persistent
  `callr::r_session` per Shiny session (`utils/db_io.R`, started without waiting, so R start-up never counts against
  a time limit). All file work on the database folder that can block runs there as a job with a time limit, polled
  from Shiny every 200 ms (`later`), with a progress modal: reachability probe (3 s), archive put (20 s + 2 s per
  MB), archive get (same), the trace-cache fill. On timeout the job's process is killed and a new one is started;
  the caller gets `lcqc_io_timeout`. The Shiny process itself touches the share only through the short SQLite
  connections of 3.1.
* **Reachability without freezing the app**: before the first connection of a session, after any connection
  error, and right before each save's write transaction, `lcqc_db_status()`'s file checks run as an I/O job with a
  3 s limit (counted from the job start in the already-running process). Timeout -> state `unreachable`. Residual
  risk: a share that dies within the ~200 ms of a write transaction can still stall the app for the SMB timeout;
  SQLite then rolls back (the journal makes that safe).
* **Cloud-sync folders** (critique 25): a path is a sync folder when one of its leading path segments equals a known
  sync root: `%OneDrive%`, `%OneDriveCommercial%`, `%OneDriveConsumer%`; the Dropbox paths listed in
  `%APPDATA%\Dropbox\info.json` and `%LOCALAPPDATA%\Dropbox\info.json`; `%USERPROFILE%\Google Drive`, a drive or
  folder whose name is exactly `My Drive` or `Google Drive`; `%USERPROFILE%\iCloudDrive`; `%USERPROFILE%\Box`. Whole
  path segments are compared, never substrings (`\\srv\QC\Toolbox` is fine). Creating a database there is refused;
  opening one shows a permanent warning.
* **Same path, different database**: the PC's preferences remember `db_uid`; a different uid at the same path
  (old copy, wrong mapped drive) -> warning with *Use it* / *Choose another*. When the new file's
  `meta.restored_from_uid` equals the remembered uid, the message is instead "This database was restored on <date>
  from the backup of <date>; work saved after that backup is not in it."
* **Moved databases**: `MOVED.txt` naming the file, or `meta.moved_to` set -> "this database was moved to <path>;
  open that one?"; the old one opens read-only.
* **Guidance for IT** (help and `desktop/DEVELOPER.md`): a Windows file share or a NAS speaking SMB 2 or 3 (SMB1
  disabled); for Samba, on the LCQC share: `oplocks = no`, `level2 oplocks = no`, `kernel oplocks = no` and
  `posix locking = yes` (SMB2 leases follow the oplock settings); never NFS, WebDAV or a cloud mount; a UNC path
  (`\\server\share\LCQC\lcqc.sqlite`) rather than a mapped letter; Modify rights on the database folder (SQLite
  creates the journal next to the file); keep the folder path under 150 characters; optional hardening of
  `lcqc-archive` (create files without delete); exclude `*-journal` from on-access virus scanning if writes become
  slow; never replicate the folder with DFS-R or sync software; same LCQC version on all PCs; a handful of writing
  PCs (beyond ~5 regular writers or across a WAN: a server database, which DBI leaves open).

### 3.4 Problem states and what the app does

`lcqc_db_status(path)` returns one state and changes nothing on disk, except the hot-journal recovery noted below.

| State | Detected by | Behaviour |
|---|---|---|
| `none` | no path in preferences / environment / site file | Today's app. Database tab: setup card (*Create in Documents*, *Open existing*, *Work without a database*). The *Save to database* button and the column chip are hidden. |
| `no_driver` | a path is configured but `.lcqc_db_pkgs_ok()` is FALSE (DBI or RSQLite missing: running from source R) | Database tab explains and shows `install.packages(c("DBI", "RSQLite"))`; everything else as `none`. |
| `unreachable` | I/O job times out, or the folder does not exist | Status dot red, "Database offline". Browsing disabled. *Save to database* offers the **outbox** (3.6). *Retry*. |
| `missing` | folder reachable, file absent, no `MOVED.txt` entry | **Never created silently** (it would fork the records). "No database at <path>": *Retry*, *Locate it*, *Create a new empty database here* (explicit). |
| `not_lcqc` | `application_id` is not LCQC | Refused. |
| `cloud` | path check | Create refused; open with a permanent warning. |
| `readonly` | no write access to the file, or a probe file cannot be created in the folder | Read-only: search, open, overlay, trend, trace reports work; saving and editing disabled with the reason. |
| `hot_journal` | an `SQLITE_RO` read fails with "attempt to write a readonly database" | With write access: `lcqc_db_status()` opens one `SQLITE_RW` connection and runs `SELECT 1` (SQLite rolls the journal back), then logs `database`/`recovered` and re-checks. Without write access: "A write was interrupted; a PC with write access must open the database once." |
| `locked` | busy after timeout and retries | Message; the action can be repeated; saving can go to the outbox. |
| `upgrade` | schema < app | Read-only until *Upgrade database* (1.6). |
| `newer` | schema > app, `min_reader <= app`; also raised by the write identity check | Read-only with "update LCQC to edit". |
| `too_new` | `min_reader > app` | Refused with the version needed. |
| `corrupt` | `quick_check` not ok, or "malformed" | Read-only if readable; pointed to *Restore* with the list of snapshots; never auto-repaired. |
| `different` | `db_uid` differs from the one remembered (at open or by the write identity check) | Warning, *Use it* / *Choose another*; the restored-copy wording when `restored_from_uid` matches. |
| `moved` | `MOVED.txt` names the file, or `meta.moved_to` set (at open or by the write identity check) | Offer the new path; the old file opens read-only. |
| `went_back` | `change_seq` lower than this PC has seen (3.2) | Red banner; saving needs *Continue anyway* (logged). |
| `single_pc` | lock probe failed twice | Read-only unless "this PC only" is ticked. |
| archive missing | `lcqc-archive` absent next to a readable database | Records shown; opening an analysis fails with the path; the check lists it. |

Codes that this LCQC version has no label for (a newer database read in `newer` mode, e.g. a Phase 3 status
`released`) are shown raw in grey, never hidden (critique 35).

### 3.5 Backups and restore

* **Snapshot method** (`.lcqc_db_snapshot(db, dest)`, critique 6). With a rollback journal a writer cannot commit
  while any reader holds a SHARED lock, so a snapshot must hold its lock briefly:
  1. Wait for a quiet moment: poll `change_seq` every 10 s until it has not changed for 30 s (at most 15 minutes,
     then go on).
  2. Open a read-write connection, `BEGIN`, read `meta` (takes the SHARED lock; any hot journal has been rolled back),
     copy the database **file** to a local temp file (`file.copy`, a sequential read, much faster than `VACUUM INTO`,
     which rebuilds the database while holding the same lock), `COMMIT`. The copy is consistent because no writer can
     change the file while the SHARED lock is held. For files over 1 GiB (SQLite's lock bytes sit at offset 1 GiB,
     and Windows would refuse to read them) it uses `RSQLite::sqliteCopyDatabase()` instead.
  3. Measure the lock time. `integrity_check` and SHA-256 on the local copy (no lock), then copy it to the target
     (`.part`, then rename).
  With traces outside the database (about 25 MB per year), the lock lasts ~0.3 s per 25 MB on a gigabit LAN and
  ~2 s per 25 MB on 100 Mbit/s: in year 3 (75 MB) about 1 s and 6 s, inside the writers' 10 s busy timeout plus
  retries (and the quiet-moment wait makes a collision unlikely). The lock time is stored in
  `meta.last_snapshot_lock_ms` and in the `backup` event. Settings shows it and warns above 3 s, recommending a
  scheduled task on the file server, where the copy is local and fast:
  `Rscript -e "lcqc::lcqc_db_backup(lcqc::lcqc_db_open('D:/QC/LCQC/lcqc.sqlite'))"`.
* **Automatic daily snapshot**: the first PC with write access that opens the database on a day starts a background
  R process (`callr::r_bg()`, so the UI never waits) that snapshots into `lcqc-backups/lcqc-YYYY-MM-DD.sqlite`
  (skipped if today's exists). Kept: 14 daily and the first of each of the last 12 months. The archive needs no
  daily copy: its files never change. One `event` (`database`, `backup`).
* **Back up now / scheduled external backup** (`lcqc_db_backup(db, target)`): to a folder on another disk or server
  (`meta.backup_target`): a snapshot as above to `<target>/db/lcqc-<UTC>.sqlite`, an incremental mirror of the
  archive (copies only missing files, verifies each hash, never deletes), and `<target>/db/lcqc-<UTC>.manifest.json`
  (db uid, name, schema, LCQC version, snapshot SHA-256, archive file count and bytes, last event hash, who, PC,
  when). If a target is set, it runs with the daily snapshot every `backup_every_days` (default 7). Also usable from
  a Windows scheduled task (command above, with a target).
* **Reminder**: if neither `backup_target` is set nor `it_backup = 1` ("IT backs up this folder") is ticked, the
  Database tab shows a weekly reminder.
* **Restore** (`lcqc_db_restore(db_or_path, snapshot, archive = c("in_place", "copy"), new_dir = NULL)`, critiques
  2 and 38): the live file is never overwritten.
  * `in_place` (default, for a bad edit or a corrupt database file): the snapshot is copied into the **same folder**
    as `lcqc-restored-<UTC>.sqlite`, so it uses the existing archive, which is immutable and content-addressed (no
    copying of gigabytes). `copy` (disk loss): into the empty `new_dir`, copying the referenced archive files from a
    backup mirror.
  * The restored copy gets a new `meta.db_uid`, with `restored_from_uid`, `restored_from_snapshot`, `restored_at`
    (`genesis_uid` unchanged, so the event chain still verifies). Full check there.
  * The old database is marked three ways, each a fallback for the one before: `meta.moved_to` (when it can still be
    written); `MOVED.txt` in its folder, `{"lcqc.sqlite": "<new path>"}` (always written; seen by `lcqc_db_status()`
    and by every write before it connects, even when the old file cannot be opened); and a rename to
    `lcqc.sqlite.moved-<UTC>` when no other PC holds it open. PCs with an open session stop at their next write
    (identity check, 3.1); all PCs are redirected at their next start. One `event` in the new database (`database`,
    `restore`).
  * This PC switches to the new file; `different`/`restored` wording on the other PCs (3.3).
* **Copy and use the copy** (`lcqc_db_move(db, new_dir)`, e.g. from Documents to a network share when a second PC
  joins): snapshot + archive copy into the new folder + switch + the same three marks on the old one.
* The help warns that copying `lcqc.sqlite` with Explorer while someone writes, or without its `-journal` after a
  crash, gives a broken copy; IT's nightly share backup is fine as a second layer.

### 3.6 Outbox

If *Save to database* cannot reach the database (`unreachable`, `missing`, `locked`, an I/O timeout during the
archive copy, or the identity check failing), the dialog offers *Keep it and save later*: the `.lcqc` (with
`header$registry`) and the form values (JSON) go to `<data dir>/outbox/<UTC>-<uid>/`, together with the target
`db_uid` (critique 37). When the database is reachable again, a banner says "2 analyses wait to be saved". *Save
now* opens each entry in the normal Save dialog, prefilled, so new warnings and reasons are handled as for a live
save (`origin = 'outbox'`, `saved_at` original, `created_at` now). An entry for another database is refused, except
for the restored copy of its database (`meta.restored_from_uid` equals the entry's `db_uid`). *Discard* moves an entry
to `outbox/discarded/`. When `lcqc_data_dir()` is "none" (3.7) there is no outbox: the dialog says so and offers
*Download the .lcqc* instead of *Keep it and save later*.

### 3.7 Location and preferences

* **Per-PC data folder** `lcqc_data_dir()` (critique 19): `LCQC_DATA_DIR` if set and usable, else
  `file.path(lcqc_home(), "LCQC")` when `attr(lcqc_home(), "home")` is TRUE, else none (preferences kept for the
  session only, with a notice; no outbox). The desktop launcher (C#, Unicode-safe) always sets `LCQC_DATA_DIR` to an
  ASCII path: `%LOCALAPPDATA%\LCQC` if it is ASCII, else its 8.3 short form, else a private
  `%ProgramData%\LCQC\users\<user SID>` created with the existing `CreatePrivateDir` (only this user, SYSTEM and
  administrators; the same pattern the launcher already uses for R's temp folder). So "none" happens only when R is
  run from source. It holds `preferences.json`, `outbox/` and `cache/`.
* `preferences.json`: `db_path`, `db_uid_seen`, `change_seq_seen` (per uid), `display_name`, `instrument_id`,
  `test_mix_id`, `single_pc`, `history_columns`, `key_metrics` (with their peak selectors, 4.6), `no_database`. Not
  in method files, `.lcqc` files or `config/default_settings.json`: a method file sent to a customer must not carry
  a server path.
* **Database path precedence**: user preference > `LCQC_DB_PATH` environment variable > `site-settings.json` in
  `LCQC_INSTALL_DIR` (`{"db_path": "\\\\srv\\QC\\LCQC\\lcqc.sqlite"}`, for IT) > none.
* **Default for "Create in Documents"**: `<Documents>\LCQC Database\lcqc.sqlite`. The launcher passes the Documents
  path as `LCQC_DOCUMENTS_B64` (base64 of UTF-8), so the default works for non-ASCII user names whose Documents has
  no short form; R 4.5 handles the non-ASCII path itself. Without the launcher, `lcqc_home()` is used when its
  `home` attribute is TRUE, else there is no default (the user must choose). If Documents is inside a OneDrive/sync
  folder the default becomes `%USERPROFILE%\LCQC Database\lcqc.sqlite`, and the dialog explains why (decided,
  section 9).
* Tuning constants are package options (`lcqc.db_busy_ms`, `lcqc.db_poll_s`, `lcqc.db_trace_points`,
  `lcqc.db_backup_keep_days`, `lcqc.db_backup_keep_months`, `lcqc.db_snapshot_quiet_s`, `lcqc.db_io_probe_s`), not
  app config.

## 4. App UX

### 4.1 The lab's day and the clicks it costs

| Task | With Phase 2 | Clicks beyond today |
|---|---|---|
| A media lot arrives / is made | Lots > *New lot* (or import), properties grid, *Attach CoA* | form |
| N columns of SKU S are packed from lot L | Columns > *New columns*: SKU, lot, first serial (suggested) + count -> *Create N columns* | 2 + fields |
| A column is tested | load the file (serial found by itself, chip shows the column, dimensions filled) -> *Apply method* if offered -> steps as today -> *Save to database* -> verdict -> *Save* | 3-4 |
| Retest / re-processing | relation preselected in the dialog | 0 |
| "Which columns of lot L are untested or failed?" | Columns, lot filter: tile board coloured by status | 1-2 |
| Ship against an order | Columns > *Ship*: order reference, scan serials or "all passed of lot L" | 2 + scans |
| Lot review | Lots > lot > Results: current result of every column, stats, trend, CSV | 2 |
| Complaint about serial X | search box -> column card -> *Trace report*; open the original analysis; overlay with the lot or the product reference | 3 |
| Recall of lot L (or of a hardware lot, a test-mix lot, an instrument period) | Trace input -> *Forward trace*: every column, status, every order it was ever shipped against -> CSV/PDF | 2 |
| A column comes back | scan serial -> card -> *Return*: date, RMA reference, reason | 3 |
| A shipped column's test is later failed or invalidated | Columns > *Attention* chip -> card -> *Resolve* with a reason (after the field action) | 3 |
| Backup / integrity proof | Database > Settings > *Back up now* / *Check* | 1 |

Each row of this table is an acceptance scenario of WP3/WP4 (8): a testServer test drives the inputs named here and
asserts the outputs and modals reached, so "minimal clicks" is checked, not just claimed.

### 4.2 Where it lives

* **New top-level tab "Database"** after "9. Reporting" (`value = "db"`, database icon, not numbered), never disabled
  (not in `distab_vec`, not in `lcqc_tab_needs`). At the top a **search box** (serial, lot, order reference, return
  reference, part number, hardware lot, test-mix lot; Enter = go; keyboard-wedge barcode scanners work) and pills:
  **Columns** (landing page), **Analyses** (history viewer), **Lots**, **Products & methods**, **Registers**
  (instruments, test mixes), **Trace**, **Settings** (the database itself).
* **Header button "Save to database"** (icon `database`) between *Save/load* and the language picker; shown when a
  writable database (or the outbox) is available; enabled once peak detection is done.
* **Status bar** (`status_bar_ui.R` gets two placeholders on WP3's first day: `uiOutput("db_dot")`, filled by WP3,
  and `uiOutput("db_chip")`, filled by WP4): a **column chip** next to the file name:
  `C18-2026000123 · 50015-150 · lot L2612 · passed (2)`; click -> column card; `x` -> unlink; when nothing is linked:
  `No column · Link...` (a serial field). After *Open* from the history the chip reads `A-000124 · C18-...`; once
  anything differs from the stored analysis it turns amber: `Modified from A-000124 (not saved)` (4.6). A database
  dot (green read/write, grey read-only, red offline, amber `went_back`) with the state and reason on hover; click ->
  Database > Settings.
* **Tab 9**: Enter in the Serial Number field looks the serial up and links it (an explicit link, 4.3); the last PDF
  report generated is remembered and offered as an attachment in the Save dialog. `lcqc_report_pdf()` gets an
  optional `footer_note` argument (package, `R/report_pdf.R`): "A-000124" for an unchanged analysis opened from the
  database, "Modified from A-000124 (not saved to the database)" for a changed one.
* **No database configured**: the Database tab shows only the setup card; the button and chip are hidden; nothing
  else changes, and DBI/RSQLite are never loaded (the app starts without them).

### 4.3 Linking an analysis to a column

**The link belongs to one chromatogram file** (critique 1). The lab's normal day is: load column A, save, load
column B. So:

* Tab 1 publishes `sync$infile$file_id` (the existing `paste(name, md5)`) and `sync$infile$metadata` (Sample Name,
  Sample ID, Acquired, instrument/system name when the reader has it) after every file read; new in WP4.
* **Every new `file_id` resets the link** (`lcqc_db_link$column_id <- NULL`, `origin <- NULL`) before detection
  runs, unless the user armed *Test this column* on a column card: that link is consumed by exactly the next file.
* **Fields filled by a link are tracked**: `lcqc_db_link$filled` = named list `input id -> value written`. When the
  link changes or is reset, each tracked field whose current value still equals what the link wrote is replaced by
  the new column's value, or cleared when there is no new link. A tracked field the user has edited since is kept,
  and listed in the notice below.
* **Report fields left over from the previous file** (typed by hand or loaded from a method file before this file):
  `tpars_sn, pn, desc, bn` that are not empty after the reset produce a one-line notice "Report fields kept from the
  previous file: Serial Number, Batch Number [Clear them] [Keep]". The Save dialog also refuses silently mismatched
  values: when tab-9 `tpars_sn` differs from the linked serial it shows "The report says X, the analysis is saved for
  Y [Use Y in the report]" and needs a click.

Detection on a new file, `lcqc_db_find_column(db, texts, armed = NULL, origin = NULL)`, first hit wins:

1. the column armed with *Test this column* (one-shot);
2. the column of the analysis being restored (origin; only during *Open*);
3. Sample ID, Sample Name, then file name without extension: (a) exact registered serial (whole text or a token split
   on `_`, space, `.`, `-`... boundaries), (b) serials found by the active line patterns and registered, (c) the
   longest registered serial (>= 5 characters) contained in the text;
4. a pattern match that is not registered: the chip offers *Register C18-2026000777 (line C18)*;
5. nothing: `No column · Link...`.

Tab-9 `tpars_sn` is no longer a detection source: it is a link only when the user presses Enter in it after the file
loaded. Several hits at one level: the chip asks to choose.

**Linking fills what the registry knows** (and tracks it): tab 9 `tpars_sn` = serial, `tpars_pn` = part number,
`tpars_desc` = product name + "L x i.d. mm, dp um, pore A", `tpars_bn` = lot number (Q2), `tpars_oper` = the PC's
display name when empty; tab 8 column length, i.d., particle size (`tplate` and `addmets` inputs). A field that
holds a different value typed by the user after this file loaded is not overwritten; a notice offers *Use registry
values*.

**Apply method**: when the product has an approved default method version and the current settings' hash differs,
the chip shows `Method: RP standard v3 [Apply]`. *Apply* loads `settings_json` through `lcqc_apply_method(settings,
name)` (the Save/load method import body, refactored on WP3's first day), which skips `LCQC_METHOD_PER_RUN_FIELDS`
(1.5), then fills `conditions_json` into tab 9 (`tpars_mp`, `tpars_flow`, `tpars_temp`, `tpars_inj`, `tpars_sp`) and
tab 8 flow, then re-applies the link's registry values. If steps were already run, the existing "settings changed ->
later steps reset" behaviour applies and the user is told. A method file loaded by hand through Save/load while a
column is linked is followed by the same re-application of registry values, with a notice.

**Instrument** (critique 11): `instrument.match_text` lines are matched (case-insensitive substring) against the raw
file's instrument/system name metadata, then against the file name (tab 1 uses `fileInput()`, so the source folder is
not known). One match -> preselected (`instrument_source = 'metadata'`). No match -> the PC's last instrument,
shown with an amber "instrument not confirmed" mark (`remembered`), and the user's pick is stored as `chosen`. Several
matches -> the user chooses.

### 4.4 Save to database dialog

```
Column      [C18-2026000123 ▾]   50015-150 · lot L2612 · status: failed (1 analysis)
            (unknown serial: Product [▾ preselected from the pattern]  Lot [type-ahead / new]  Packed on [today])
Relation    (•) Retest of A-000812 (2026-12-20, FAIL)   ( ) Re-processing of ...   ( ) None
Method      RP standard 150 mm v3 (approved)   ✓ settings match  |  ⚠ settings differ from the method
Instrument  [HPLC-2 ▾] ✓ from the file   Test mix [RP mix 1 · lot TM-0457, exp. 2027-03 ▾]   Analyst [A. Analyst ▾]
Results     peak          tR     N (USP)   Tf     Rs (USP)    spec text (tab 9)
            toluene       3.21   14 210    1.05   —           N: ≥ 12 000
            naphthalene   4.88   15 030    1.12   6.1         Tf: ≤ 1.3
Verdict     ( ) PASS   ( ) FAIL   (•) Decide later
Attach      [✓] the PDF report made in tab 9 at 10:41
Purpose     column test ▾   (reference / system check / other: column optional)
Comment     [__________]
Warnings    shown here before the click; those that need a reason show a reason box
                                                                         [Cancel]  [Save]
```

* Prefills: serial per 4.3; relation per 2.4; method from the link; instrument per 4.3; test mix remembered per PC;
  analyst = the PC's display name (editable list of recent names; `tpars_oper` is shown when it differs, never
  taken silently, because method files and earlier files can leave a stale value there).
* Warnings (before the click): raw file already saved under another serial (reason), blocked lot (reason), expired
  test mix (reason), pattern mismatch (confirm or refused), method settings differ (info), instrument not confirmed
  (info), tab-9 serial differs from the linked column (click), column shipped (refused: mark returned first),
  scrapped/void (refused), a change that removes the passing test of a shipped column (reason, sets *Attention*,
  1.3).
* *Save*, as a small state machine with a progress modal:
  1. Shiny process: snapshot -> `lcqc_results_bundle()` -> temp `.lcqc` with `header$registry` and
     `content$results_bundle` -> `lcqc_analysis_summary()` -> trace file.
  2. I/O process (3.3): reachability probe, `lcqc_archive_put()` of the `.lcqc`, the trace and the PDF, with the time
     limit. On timeout or error the process is killed and the save goes to the outbox (3.6) directly, with a message;
     the app never freezes on the copy.
  3. Shiny process: one `lcqc_db_write()` (identity check, then column (if new), analysis, peaks, results, raw files,
     trace row, document, status recomputation, attention, `record_sha256`, events).
  Toast: "Saved as A-000813. C18-... passed." with *Show*. The session remembers the analysis
  (`lcqc_db_link$saved_sha`), so a second save after changes is offered as *Re-processing of A-000813*.
* Database unreachable, busy, moved, newer or different: *Keep it and save later* (outbox).
* The ordinary Save/load download is unchanged.

### 4.5 Columns page

* Filters: SKU, lot (type-ahead), status chips, *Attention*, packed date range, packing station, hardware lot,
  "pattern mismatch", order reference (any shipment, not only the current one).
* When one lot is chosen: a summary line (`Lot L2612 · 50015-150 · 24 columns: 3 packed · 1 in test · 18 passed · 2
  failed · 0 shipped`) and a **tile board** (one tile per serial, colour = status, retest mark, attention mark; click
  = column card). Table view toggle: serial, SKU, lot, status, latest verdict, two key metrics, tested on, order ref.
* **New columns** (modal): SKU (type-ahead/scan, shows dimensions), lot (type-ahead; *new lot* inline with its
  number only), packed on (today), station, hardware lot, packed by; then **First serial + count** (first serial
  suggested = the line's highest serial + 1; `lcqc_serial_range()` increments the last digit run keeping its width)
  or **List** (paste or scan one per line). Live preview per serial: ✓ / ⚠ pattern / ✗ exists. *Create n columns*
  (one transaction).
* **Ship** (modal): order reference (required), shipped on (today); scan serials one by one (each line shows ✓ or
  why not: not passed, lot blocked, already shipped, attention open) or *Add all passed columns of lot ...*. *Ship n
  columns*; refused serials stay listed. **Return** (from the card or by scanning): returned on, RMA/complaint
  reference, reason. **Undo shipping** (card): reason.
* **Column card** (large modal): header (serial, status badge, attention banner with *Resolve* (reason), SKU +
  dimensions, lot link, packed on/station/hardware lot/packed by); **shipments** (every shipment: order ref, shipped
  on/by, returned on + RMA ref + reason, undone ones struck through); **timeline** (events and analyses in one
  list); **analyses** (date, verdict, method version + match icon, instrument (+ source), analyst, retest/reprocess
  marks; *Open*, *Download .lcqc*, *Invalidate*); **documents**; actions *Change status* (only allowed transitions,
  from `status_transition`; reason when needed), *Edit* (with `row_version`), *Test this column*, *Trace report*,
  *Overlay with lot*, *Overlay with product reference*. *Open* and *Overlay* call
  `session$userData$lcqc_db_actions$open(analysis_id)` / `$overlay(ids)` (stubs from WP3's first day, replaced by
  WP4).
* *Import* (columns): the import wizard (4.9).

### 4.6 Analyses page (history viewer)

* Filters: free text (serial, lot, order ref, part number, sample name), product, lot (includes child lots), date
  range (saved date by default, or injection date; default last 30 days), verdict (pass / fail / undecided), analyst,
  instrument, test mix (name or lot), method version, toggles *current only* (default on; off shows re-processed,
  invalidated and retested-over analyses greyed with the reason) and *not linked only*.
* Table (DT, server-side, 50 rows per page): A-number, date, serial, SKU, lot, verdict badge, retest/reprocess icon,
  method version + match, instrument, analyst, LCQC version, and up to 4 key-metric columns, each "metric x peak
  selector" (critique 15). A **peak selector** is one of:
  * `rt`: a target retention time ± tolerance (default ± 3 %), resolved per analysis over `analysis_peak.rt`;
  * `rrt`: a relative retention time to the largest peak by area ± tolerance;
  * `name`: a peak name (when analyses have names; Phase 3 names peaks by RT window);
  * `no`: the peak number (offered, with the note that numbers shift when one run has an extra peak);
  * `min` / `max` over the peaks with `k >= 1` (or all but the first peak when `k` is missing), for column-wide
    figures.
  A cell whose window matches no peak or more than one peak is shown empty or flagged "2 peaks", never filled from
  the wrong peak. Picking a peak in the overlay or in the product's reference analysis fills an `rt` selector
  (tR ± 3 %). Default key metrics: `N_USP` min, `Tf` max, `Rs_USP` min, all over peaks with `k >= 1`, so the void
  marker (uracil, k ≈ 0) does not decide them. Choices and windows are remembered per PC (`key_metrics`).
  Multi-select.
* Actions:
  * **Open** (1 row): the confirmation says what will be lost: "The analysis open now is not saved to the database"
    when `lcqc_db_link$saved_sha` is missing or the session changed after the last save, else "replaces the analysis
    open now". Then `lcqc_db_analysis_file()` (verified local copy, I/O process) and
    `session$userData$lcqc_open_analysis(path, name, origin = list(analysis_id, uid, sha256, settings_sha256,
    results_digest, history_filters))`. The pending-token entry carries `origin`, including the history page's
    filters and selection, which are restored after the reload. After the restore the column is linked and the
    banner says "Opened from the database: A-000124 (C18-..., 2026-12-20). Saving it again creates a new analysis
    linked as a re-processing."
  * **Modified detection** (critique 20): `results_digest` = SHA-256 of the stored `analysis_peak` and
    `analysis_result` rows in canonical form (values rounded to 10 significant digits). After any step completes or
    a setting changes (debounced 1 s), the app recomputes the live bundle -> summary -> digest and
    `lcqc_settings_hash()`; any difference turns the chip amber (`Modified from A-000124 (not saved)`) and sets the
    tab-9 PDF footer note (4.2). A PDF can no longer show changed results under the archived identity unmarked.
  * **Overlay** (2-50 rows): plotly overlay from the trace files (`lcqc_db_traces()`, cached per PC); legend =
    serial + date; normalise (none / max = 1 / height of a chosen peak), offset stack, *add product reference*
    (dashed), *full resolution* (reads the archive files, progress bar).
  * **Compare**: side-by-side table (rows = metric x peak selector, columns = analyses); CSV.
  * **Trend**: one metric x peak selector over the selection, or over a whole lot or product; x = saved date,
    injection date or serial order; points coloured by verdict; flagged points (no or two peaks in the window) shown
    as hollow; mean and ±3 SD lines; stats (n, mean, SD, RSD %, min, max); CSV. (Control charts: Phase 6.)
  * **Set verdict**, **Invalidate**, **Link to column / Re-link**, **Correct relation** (reason each; a warning and
    *Attention* when the column is shipped), **Set as product reference**, **Download .lcqc** (fresh
    `header$registry`, 2.6), **Export CSV** (table or long results), **Trace report** (columns of the selection).

### 4.7 Lots, Products & methods, Registers

* **Lots**: list (status, line, date filters), *New lot*, *Import*. Lot page: header (number, material, line,
  dates, supplier lot, parent if any, status with *Change status*), **Properties** grid (canonical names offered,
  free names allowed, units, method), **Documents** (*Attach CoA*, archived under `documents/`, kind `media_coa`),
  **Columns** (tile board), **Results** (current result of every column: metric x peak-selector table, stats row,
  trend, CSV; the product's reference peaks offered as `rt` selectors), **Forward trace**.
* **Products & methods**: product lines (name, serial and lot patterns with a live "type a number to test" box,
  policy warn/refuse); products (part number, name, line, phase, L, i.d., dp, pore, hardware, default method,
  reference analysis, status; detail lists the lots used for it with column counts: "every lot of every SKU");
  methods: list -> versions (status badges) -> *New version from current settings* (takes
  `get_current_settings(..., rt_user)` with per-run fields blanked, 1.5, and the tab-9 conditions; change note
  required), *Approve* (confirm; retires the previous approved one), *Retire*, *Load into the app*
  (`session$userData$lcqc_db_actions$apply_method(version_id)` -> `lcqc_apply_method()`). Approved versions are
  read-only.
* **Registers**: instruments (with *match text*, one line per name the files use, and a "test with the loaded file"
  button) and test mixes, simple editable tables with *Retire*.
* Every editable form sends `row_version`; editing a record that is in use (a product with columns, a column with
  analyses) asks for a reason; *History* shows the record's events (old and new values, who, when, reason).

### 4.8 Trace

One scanner-friendly input (critique 13). `lcqc_db_search()` resolves what was typed: lot number, serial, order
reference, return reference, hardware lot, test-mix lot, or, through a picker, an instrument or a packing station
with a date range. Ambiguous input lists the candidates by kind.

* **Forward** from a root to every column it touched, then as for a lot:
  * lot (including child lots): lot (properties, CoA documents) -> products packed from it -> columns;
  * hardware lot: the columns with that `hardware_lot`;
  * packing station + dates: the columns packed there in the range;
  * test-mix lot: the analyses that used it -> their columns ("which columns passed with test mix TM-0457?");
  * instrument + dates: the analyses run on it in the range -> their columns.
  Columns are listed with status, attention, latest verdict, test date and **every shipment** (order reference,
  shipped on, returned on, RMA reference, undone ones marked); then analyses (date, verdict, relation, key metrics,
  file hash) and documents (certificates in Phase 3, through `document` and `document_link`). It ends with the
  **recall list**: every order reference any of these columns was ever shipped against (from `shipment`), and a
  section **Attention** (shipped columns whose release basis changed, 1.3).
* **Backward** (serial; an order or return reference lists its columns first): column -> product and line -> lot
  (and parent) with properties and CoA -> every analysis (date, method version + match, instrument + source, test
  mix + lot + expiry, analyst, verdict + who/when/note, relation, file and raw-file hashes, `record_sha256`, LCQC
  version) -> documents -> shipments -> full event history.
* **Export**: CSV (one UTF-8-with-BOM file with a `section` column, opens in Excel) and PDF (A4, grid helpers of
  `R/report_pdf.R`, EN/RU/TR, footer with LCQC version, database uid and name, last event hash at report time, who
  and when). The PDF can be filed as a `trace_report` document.

### 4.9 Import wizard (products, lines, lots, columns, instruments, test mixes; old analyses use 2.7)

1. Choose a file (`.csv`, `.txt`, `.xlsx`, `.xls`); for Excel the sheet and header row.
2. CSV is sniffed for delimiter (`,` `;` tab), decimal mark and encoding (UTF-8 with or without BOM, else the Windows
   code page, reusing the encoding fallback of `R/read_chrom.R`): Russian and Turkish Excel saves `;` and decimal
   commas.
3. Column mapping: headers matched automatically with EN/RU/TR synonyms (Serial, S/N, Seri No, Серийный номер ...),
   each mapping changeable. A *Download template* button writes the expected headers.
4. Options: existing rows *skip* or *fill empty fields*; create missing lots (off by default); default product; date
   format (ISO, `dd.mm.yyyy`, `dd/mm/yyyy`, Excel serial dates).
5. Preview of every row: OK / warning (pattern, blocked lot) / error (duplicate serial, unknown product, invalid date),
   with the message.
6. *Import valid rows*: 500 rows per transaction; the source file is archived (`imports/`, kind `import`); one
   `event` (`database`, `import`) with the file hash, mapping and counts; each created record's `create` event
   carries the import tx_id. Skipped rows downloadable as CSV with the reason.

Legacy columns can be imported with a status (`passed`, `failed`, `shipped`, `scrapped`; mode `import`) and without a
lot ("no lot", flagged).

### 4.10 Settings page (the database)

Path and state (state chip, schema, db name and uid, restored-from note, file size, archive size, counts, last daily
snapshot and its lock time (amber above 3 s, with the server scheduled-task advice), last external backup, last
check, lock probe result, path length warning), *Change...* (path field accepting UNC + *Browse* through
`lcqc_roots()`), *Create new database here...*, *Upgrade* (when needed), *Copy and use the copy...*, backup target +
interval + "IT backs up this folder", *Back up now*, *Restore...* (snapshot list; *in this folder* (default) or *into
a new folder after disk loss*), *Check* (quick / full / deep, with the latest results), *Import analyses...*, outbox,
"your name in records" (display name), *This database is used from this PC only* (only after a failed lock probe),
*Continue anyway* (only in `went_back`), *Disconnect* (back to no database).

---

## 5. R package API vs app code

All database functions call `.lcqc_need_db()`, which uses `.lcqc_db_pkgs_ok()` (a wrapper around
`requireNamespace()` for DBI, RSQLite, jsonlite, so tests can mock it; critique 31) and raises `lcqc_db_no_driver`
with the install command. Errors are classed conditions (`rlang::abort(class = ...)`, English messages with data
fields); the app translates them by class. Errors raised by triggers are mapped by their `lcqc:<code>:` prefix
(`.lcqc_db_map_error()`), never by message text. Write functions take `reason` where 1.3 requires one and return ids
invisibly.

### 5.1 Package (`R/`), exported unless marked internal

`R/analysis_file.R` (the `.lcqc` format layer moves out of `inst/shiny-app/utils/session_state.R`; same bytes)

```
lcqc_analysis_file_write(snapshot, file)        # body of today's lcqc_analysis_write()
lcqc_analysis_file_read(file)                   # format, MD5 and format-version checks -> list(header, content); no app upgrades
```

The app's `lcqc_analysis_write()` calls the first; `lcqc_analysis_read()` = `lcqc_analysis_file_read()` +
`lcqc_analysis_upgrade()` + `lcqc_pdet_mode_fill()` (both stay in the app with `plate_keys_fix()`).

`R/analysis_summary.R`

```
lcqc_results_bundle_legacy(content)  # frozen reader of the state layout of files saved by LCQC <= 1.3.0 -> bundle (2.5)
lcqc_analysis_summary(bundle, header, trace_points = getOption("lcqc.db_trace_points", 1500L))
    # -> list(meta = list(...header-level fields of 2.5...), peaks = df, results = df(metric, peak_no, peak2_no, value, value_text),
    #         raw_files = df(seq, role, file_name, size_bytes, md5, sha256), trace = list(kind, n, time_min, signal, signal_unit))
lcqc_metric_map()                    # data.frame(element, column, metric, scope, label, unit): the single mapping table
lcqc_trace_downsample(x, y, n = 1500L)   # min/max per bucket, keeps apexes
lcqc_trace_write(trace, file); lcqc_trace_read(file)   # the .trace format of 1.2
lcqc_acquired_utc(x, source)         # -> list(at, tz_known, raw); one parser per format (2.5)
lcqc_settings_hash(settings)         # SHA-256 of canonical settings JSON minus LCQC_SETTINGS_HASH_EXCLUDE
LCQC_SETTINGS_HASH_EXCLUDE           # list of setting paths (1.5)
LCQC_METHOD_PER_RUN_FIELDS           # list of setting paths blanked in method versions (1.5)
lcqc_results_digest(peaks, results)  # canonical SHA-256 of a summary (4.6 modified detection)
lcqc_sha256(path = NULL, text = NULL)    # tools::sha256sum on R >= 4.5, digest::digest otherwise (internal)
lcqc_key(x)                          # normalised identifier key (1.1)
```

`R/db_connect.R`, `R/db_schema.R`, `R/db_codes.R`

```
lcqc_db_status(path, timeout = 3)    # never writes (except the hot-journal recovery); list(state, path, dir, db_uid,
                                     #   db_name, schema, app_schema, min_reader, readonly_reason, cloud, moved_to,
                                     #   restored_from_uid, change_seq, path_warning, detail); state per 3.4
lcqc_db_create(path, db_name = NULL, actor = lcqc_db_actor())   # refuses an existing file, cloud folders, long paths
lcqc_db_open(path, readonly = FALSE, actor = lcqc_db_actor(), seen = NULL)
    # -> S3 'lcqc_db': list(path, dir, archive, backups, uid, genesis_uid, name, schema, min_reader, readonly,
    #   readonly_reason, actor); seen = list(db_uid, change_seq) from the PC's preferences (3.2); never migrates
lcqc_db_upgrade(db)                  # 1.6
lcqc_db_actor(login = NULL, name = NULL)   # list(login, name, computer, tz_offset, lcqc_version)
lcqc_db_lock_probe(dir)              # list(ok, detail, attempts); per-PC/process scratch file (3.3)
lcqc_db_read(db, fun)                # @keywords internal: fun(con) on a connection with flags per 3.1
lcqc_db_write(db, fun, reason = NULL, retries = 2L)   # @keywords internal: MOVED.txt check, BEGIN IMMEDIATE,
                                     #   identity check, fun(con, ctx), change_seq; 3.1
lcqc_db_change_seq(db)               # for polling and went_back detection
lcqc_db_new_uid(db)                  # 32 hex from SQLite randomblob
lcqc_db_codes()                      # code lists (statuses, kinds, purposes, verdicts) for the UI
lcqc_db_allowed_status(db, entity, from)   # rows of status_transition usable manually
lcqc_now_utc()                       # internal
.lcqc_db_pkgs_ok()                   # internal; mockable
.lcqc_db_connect(db, write)          # internal; 3.1
.lcqc_db_map_error(e)                # internal; trigger messages -> condition classes by lcqc:<code>:
.lcqc_hash_fields(...)               # internal; canonical serialiser (1.7)
.lcqc_db_log(con, ctx, entity, entity_id, action, detail = NULL, reason = NULL,
             from_status = NULL, to_status = NULL, analysis_id = NULL)   # internal; 1.7
.lcqc_db_column_recompute(con, ctx, column_id, analysis_id = NULL)   # internal; status + attention rules of 1.3
.lcqc_db_record_rehash(con, ctx, analysis_id)   # internal; recomputes analysis.record_sha256
lcqc_record_manifest(con, analysis_id)          # canonical JSON of 1.7 (exported for Phase 4 and the validation package)
.lcqc_db_migrations; .lcqc_db_migrate(con, migrations = .lcqc_db_migrations, actor)   # internal; tests inject a list
```

`R/db_patterns.R`

```
lcqc_pattern_regex(pattern, anchored = TRUE)   # template or 're:' -> PCRE; error class lcqc_bad_pattern
lcqc_pattern_check(x, pattern)                 # logical vector; NA pattern -> TRUE
lcqc_pattern_find(text, patterns)              # data.frame(text, match, pattern, line_id)
lcqc_serial_range(first, n)                    # increments the last digit run, keeps its width; error when no digits
```

`R/db_registry.R`

```
lcqc_db_line_save(db, values, id = NULL, row_version = NULL, reason = NULL)
lcqc_db_product_save(db, values, id = NULL, row_version = NULL, reason = NULL)
lcqc_db_lot_save(db, values, id = NULL, row_version = NULL, properties = NULL, accept_pattern = FALSE, reason = NULL)
lcqc_db_columns_add(db, serials, product, lot, packed_on = Sys.Date(), station = NULL, hardware_lot = NULL,
                    packed_by = NULL, accept_pattern = FALSE, reason = NULL)
    # vectorised, one transaction; -> data.frame(serial, column_id, ok, problem)
lcqc_db_column_save(db, values, id, row_version, reason = NULL)          # edit
lcqc_db_register_save(db, table = c("instrument", "test_mix"), values, id = NULL, row_version = NULL)
lcqc_db_set_status(db, entity, id, to, reason = NULL, row_version = NULL)   # manual transitions of any entity
lcqc_db_ship(db, serials, order_ref, shipped_on = Sys.Date(), reason = NULL)   # -> data.frame(serial, ok, problem)
lcqc_db_return(db, serial, returned_on = Sys.Date(), return_ref = NULL, reason)
lcqc_db_unship(db, serial, reason)
lcqc_db_attention_resolve(db, serial, reason)
lcqc_db_repack(db, serial, reason, lot = NULL, packed_on = Sys.Date(), station = NULL)
lcqc_db_get(db, entity, id = NULL, key = NULL)        # key: serial / lot number / part number / name (matched by lcqc_key)
lcqc_db_list(db, entity, filters = list(), include_inactive = FALSE, limit = 5000L)
    # column filters: product, lot, status, attention, packed_from, packed_to, station, hardware_lot, order_ref,
    #                 pattern_mismatch
lcqc_db_column(db, serial)       # card: list(column, product, line, lot, shipments, analyses, documents, events, allowed_status)
lcqc_db_search(db, text)         # data.frame(kind, id, label): serial, lot, order ref, return ref, part number,
                                 #   hardware lot, test-mix lot
lcqc_db_find_column(db, texts, armed = NULL, origin = NULL)
    # texts = named c(sample_id, sample_name, file_name) -> data.frame(serial, column_id, part_number, source, how, registered)
lcqc_db_find_instrument(db, texts)   # texts = named c(instrument_name, file_name) -> data.frame(instrument_id, name, how)
lcqc_db_history(db, entity, id)  # events of one record
```

`R/db_methods.R`

```
lcqc_db_method_save(db, name, description = NULL, id = NULL, row_version = NULL)
lcqc_db_method_version_new(db, method, settings, conditions = list(), change_note)
    # draft, version_no + 1; blanks LCQC_METHOD_PER_RUN_FIELDS; conditions limited to mp, flow, temp, inj, sp
lcqc_db_method_version_status(db, version_id, to, reason = NULL)    # approve retires the previous approved version
lcqc_db_method_for(db, product)  # the approved version of the product's default method, or NULL
```

`R/db_import.R`

```
lcqc_read_table(file, sheet = 1, header_row = 1)   # csv/txt (sniffed) or xlsx/xls (readxl, Suggests) -> data.frame of character
lcqc_import_mapping(names, what)                   # automatic header mapping (EN/RU/TR synonyms)
lcqc_db_import(db, data, what = c("lines", "products", "lots", "columns", "instruments", "test_mixes"),
               mapping = NULL, existing = c("skip", "fill_empty"), create_lots = FALSE,
               source_file = NULL, dry_run = TRUE)  # -> data.frame(row, key, action, problem, id)
lcqc_import_template(what, file)
```

`R/db_archive.R`

```
lcqc_archive_put(db, file, kind = c("analysis", "document", "import", "trace"), original_name = basename(file))
    # 2.2; -> list(sha256, rel_path, size, existed)
lcqc_archive_get(db, sha256, dest = tempfile(fileext = ...))   # 2.3; verified local copy
```

`R/db_analysis.R`

```
lcqc_db_record_check(db, file, column = NULL, summary = NULL)
    # dry run for the dialog: list(duplicate, invalidated_duplicate, raw_duplicates, suggested_relation, method_version,
    #   method_match, column_problems, lot_problems, test_mix_problems, attention_risk)
lcqc_db_record(db, file, column = NULL, new_column = NULL, purpose = "column_test", method_version = NULL,
               instrument = NULL, instrument_source = NULL, test_mix = NULL, analyst = NULL, verdict = NA,
               verdict_note = NULL, retest_of = NULL, reprocess_of = NULL, comment = NULL, documents = list(),
               origin = "app", reasons = list(), summary = NULL, uid = NULL, archived = NULL)
    # archived = results of lcqc_archive_put() done earlier (the app does the copy in the I/O process); NULL -> put here.
    # one transaction; -> list(analysis_id, uid, sha256, column_status, attention)
    # conditions: lcqc_db_duplicate ($existing), lcqc_db_raw_duplicate ($existing), lcqc_db_transition, lcqc_db_reason_needed
lcqc_db_analyses(db, text = NULL, product = NULL, lot = NULL, serial = NULL, order_ref = NULL, from = NULL, to = NULL,
                 date_field = c("saved", "injected"), verdict = NULL, analyst = NULL, instrument = NULL,
                 test_mix = NULL, test_mix_lot = NULL, method_version = NULL, current_only = TRUE,
                 unlinked = FALSE, key_metrics = NULL, limit = 5000L)
    # key_metrics = list(list(metric = "N_USP", peak = list(by = "rt", rt = 4.88, tol = 0.03, rel = TRUE)), ...)
lcqc_db_peak_select(db, ids, peak)   # -> data.frame(analysis_id, peak_no, n_match); by = rt | rrt | name | no | min | max
lcqc_db_results(db, ids, metrics = NULL, wide = FALSE)
lcqc_db_traces(db, ids, cache_dir = NULL)   # long data.frame(analysis_id, time_min, signal); verified trace files
lcqc_db_trend(db, metric, peak, lot = NULL, product = NULL, ids = NULL, include_invalid = FALSE)
lcqc_db_analysis_file(db, id)        # = lcqc_archive_get() of its file
lcqc_db_analysis_digest(db, id)      # list(settings_sha256, results_digest) for the modified detection
lcqc_db_set_verdict(db, id, verdict, reason = NULL, row_version)   # reason required when changing a verdict
lcqc_db_invalidate(db, id, reason, row_version)
lcqc_db_link(db, id, column, reason, row_version)
lcqc_db_set_relation(db, id, retest_of = NULL, reprocess_of = NULL, reason, row_version)
lcqc_db_add_document(db, file, kind, analysis = NULL, column = NULL, lot = NULL, product = NULL, title = NULL,
                     links = NULL)   # links = data.frame(entity, entity_id, role) -> document_link
lcqc_db_import_analyses(db, files, serials = NULL, verdicts = NULL, dry_run = TRUE)   # 2.7, uses lcqc_results_bundle_legacy()
```

`R/db_trace.R`

```
lcqc_db_trace(db, lot = NULL, serial = NULL, order_ref = NULL, return_ref = NULL, hardware_lot = NULL,
              test_mix_lot = NULL, instrument = NULL, station = NULL, from = NULL, to = NULL)
    # exactly one root; -> list(direction, root, lots, columns, shipments, analyses, documents, events, recall, attention)
lcqc_trace_report(trace, file, format = c("pdf", "csv"), lang = c("en", "ru", "tr"))
```

`R/db_maint.R`

```
lcqc_db_backup(db, target = NULL, archive = TRUE)   # NULL target = the daily snapshot into lcqc-backups; 3.5
lcqc_db_backup_daily(db)            # internal; called by the app in a callr::r_bg() child
.lcqc_db_snapshot(db, dest, quiet_s = getOption("lcqc.db_snapshot_quiet_s", 30), max_wait_s = 900)
    # internal; raw copy under a SHARED lock (sqliteCopyDatabase above 1 GiB); -> list(file, sha256, lock_ms)
lcqc_db_restore(db_or_path, snapshot, archive = c("in_place", "copy"), new_dir = NULL)   # -> lcqc_db of the new copy
lcqc_db_move(db, new_dir)           # copy and use the copy; marks the old one (moved_to, MOVED.txt, rename)
lcqc_db_check(db, scope = c("quick", "full", "deep"), progress = NULL)   # runs .lcqc_db_checks; -> list(summary, problems)
.lcqc_db_checks                     # internal named list of check functions (2.3); WP2 adds archive and summaries
```

`R/report_pdf.R`: `lcqc_report_pdf()` gains an optional `footer_note = NULL` (4.2).

Condition classes: `lcqc_db_no_driver`, `lcqc_db_missing`, `lcqc_db_unreachable`, `lcqc_db_readonly`,
`lcqc_db_not_lcqc`, `lcqc_db_newer`, `lcqc_db_too_new`, `lcqc_db_upgrade_needed`, `lcqc_db_corrupt`,
`lcqc_db_hot_journal`, `lcqc_db_moved`, `lcqc_db_different`, `lcqc_db_went_back`, `lcqc_db_cloud_path`,
`lcqc_db_path_too_long`, `lcqc_db_busy`, `lcqc_db_conflict`, `lcqc_db_duplicate`, `lcqc_db_raw_duplicate`,
`lcqc_db_transition`, `lcqc_db_reason_needed`, `lcqc_db_rule` (any other `lcqc:<code>:` trigger error, with
`$code`), `lcqc_db_pattern` (with `$policy`), `lcqc_db_not_found`, `lcqc_bad_pattern`, `lcqc_archive_missing`,
`lcqc_archive_mismatch`, `lcqc_io_timeout` (app).

Why in the package: testable without Shiny, usable from scripts (scheduled backups, bulk loads, Phase 3 batch
processing), and what the Phase 5 validation package cites.

### 5.2 App (`inst/shiny-app/`)

| File | Content |
|---|---|
| `utils/db_prefs.R` | `lcqc_data_dir()` (incl. `LCQC_DOCUMENTS_B64` decoding), `lcqc_prefs_get(key)`, `lcqc_prefs_set(key, value)`, `lcqc_db_path_resolve()` (3.7 precedence) |
| `utils/db_io.R` | the per-session background I/O process (`callr::r_session`): `db_io_start()`, `db_io_job(fun, args, timeout, on_done, on_timeout)` polled with `later`, kill and restart on timeout (3.3) |
| `utils/db_app.R` | session state: `session$userData$lcqc_db` (reactiveVal: `lcqc_db` object or NULL), `session$userData$lcqc_db_state` (reactiveVal: list(state, reason)), `session$userData$lcqc_db_rev` (reactiveVal counter, bumped after each write and on `change_seq` change); `db_call(fun, ..., write = FALSE, success = NULL)` (runs a package call, maps condition classes to translated alerts and to state changes for `newer`/`moved`/`different`/`went_back`, bumps `rev`, records `change_seq_seen`); the 30 s poll; the daily-backup trigger; outbox read/write; `session$userData$lcqc_db_actions` (list of stubs `open(analysis_id)`, `overlay(ids)`, `apply_method(version_id)`, `link(column_id)`, defined by WP3 on day one and replaced by WP4) |
| `utils/db_link.R` | `session$userData$lcqc_db_link` (reactiveValues: column_id, serial, armed_column_id, origin, filled, saved_sha, method_version_id, last_report_pdf, modified); link reset on `file_id` change, detection, tracked prefill of tabs 8/9, instrument detection, `lcqc_results_bundle(snapshot)`, modified detection, `header$registry` builder |
| `utils/db_method.R` | `lcqc_apply_method(settings, name)` (the Save/load method import body, moved here on WP3's first day; skips `LCQC_METHOD_PER_RUN_FIELDS`) |
| `ui_modules/db_ui.R`, `server_modules/db_server.R` | tab shell, search box, pills, setup card; calls the page modules |
| `server_modules/db_columns_server.R` (+ ui) | Columns page, New columns, Ship / Return / Undo, Attention, column card |
| `server_modules/db_analyses_server.R` (+ ui) | history viewer, peak selectors, overlay, compare, trend |
| `server_modules/db_lots_server.R`, `db_products_server.R`, `db_registers_server.R` (+ ui) | the other registry pages |
| `server_modules/db_trace_server.R` (+ ui) | trace page and exports |
| `server_modules/db_settings_server.R` (+ ui) | database settings, backup, restore, check, move, outbox, old-analysis import |
| `server_modules/db_import_server.R` | the import wizard (registry files) |
| `server_modules/db_save_server.R`, `ui_modules/db_save_modal_ui.R` | header button and Save dialog (state machine of 4.4); argument `snapshot_fun` (default `function() lcqc_analysis_snapshot(main_session, main_input, sync, get_current_settings(...))`) and `io_fun` (default `db_io_job`) so testServer can inject a snapshot and a slow or failing copy |
| changes | `app.R` (tab, header button, module calls; `distab_vec` unchanged); `status_bar_ui.R` (two placeholders `db_dot`, `db_chip` on WP3's first day; WP3 fills the dot, WP4 the chip); `session_state.R` (package file functions; `open(path, name, origin = NULL)` keeps `origin` (incl. history filters) in the pending-token entry and sets `lcqc_db_link$origin` after the restore; `lcqc_analysis_snapshot(..., registry = NULL, results_bundle = NULL)` puts them in the header and content); `settings_server.R` (method import body moved to `utils/db_method.R`; `header$registry` on download when linked; registry values re-applied after a manual method import while linked); `tab1_infile_read_server.R` (publishes `sync$infile$file_id` and `sync$infile$metadata` after a file is read; triggers the link reset and detection); `tab9_report_server.R` (remembers the last PDF path; Enter on the serial field links; passes `footer_note`) |

The app never builds SQL; all SQL is in the package and parameterised.

## 6. i18n, help, settings, desktop

* **i18n** (critique 18): `merge_translation_jsons()` keeps the first file's entry for an English key, in alphabetical
  file order. New files are therefore named so they sort **after** every existing file, and each is owned by one work
  package: `zz_db.json`, `zz_db_messages.json`, `zz_db_tables.json` (WP3: shell, registry, settings, condition-class
  messages, status / kind / verdict names, metric labels), `zz_db_record.json`, `zz_db_record_messages.json`,
  `zz_db_record_tables.json` (WP4: chip, Save dialog, history, trace). Rules:
  * A new file never repeats an English key that already exists in another file; it reuses the existing key (and so
    its translation) or uses a more specific one.
  * Codes get distinct English labels, never a bare word that already means something else: "Lot open" (TR "Lot
    açık") vs the button "Open" (TR "Aç"), "Column passed", "Lot closed", "Verdict: pass".
  * A new test in the i18n completeness suite fails when one English key appears in two JSON files with different
    `ru` or `tr` values, and lists the files.
  * A code with no label (a newer database read by this version) is shown raw in grey (3.4); tested.
  EN, RU and TR are written with the strings; WP5 reviews them. `translation.json` stays append-only. Estimate ~450
  strings.
* **Help** (critique 30; existing convention `<name>_help_<lang>.md`, keys in `www/i18n/helpfiles.json`):
  `db_registry_help_{en,ru,tr}.md` (lines and patterns, products, methods, lots, columns, shipping and returns,
  attention, import formats), `db_record_help_{en,ru,tr}.md` (linking and how the link follows the file, Apply
  method, saving, verdicts, retest vs re-processing, outbox), `db_history_help_{en,ru,tr}.md` (search, open,
  modified marking, peak selectors, overlay, compare, trend, trace reports), `db_admin_help_{en,ru,tr}.md` (where the
  file lives, sharing on a network folder and its rules, the lock probe as a basic check only, backups and the lock
  time, restore, checks, upgrades, what the hash chain proves and what it does not). New keys `db_registry_help_en`
  ... are appended to `helpfiles.json`; they collide with no existing key. Per-field help icons for the path,
  patterns, peak selectors and import.
* **Settings**: section 3.7 (per-PC preferences, IT overrides, package options). Nothing added to method files or
  `default_settings.json`.
* **DESCRIPTION**: Suggests gains `DBI (>= 1.2.0)`, `RSQLite (>= 2.3.0)`, `readxl (>= 1.4.0)`, `digest
  (>= 0.6.30)` (SHA-256 fallback on R < 4.5; already in the bundle through htmltools) and `stringi` (always installed
  through stringr; declared because `lcqc_key()` calls it directly). jsonlite, callr (`r_session`, `r_bg`) and
  processx are already suggested; `later` comes with shiny. Imports unchanged. Not added: openssl (not needed with
  `tools::sha256sum`), pool/dbplyr (connections are short by design), openxlsx (no Excel writing; exports are CSV).
* **Desktop bundle**:
  * `build_desktop.R` picks up DBI, RSQLite, readxl, digest and stringi from their `pkg::` calls; the closure adds
    bit, bit64, blob, memoise, plogr, pkgconfig, cpp11, cellranger, rematch, progress, hms, prettyunits (~10 MB).
    **New must-have check** (critique 17; the script has none today and only reports missing packages):
    `required_pkgs <- c("shiny", "DT", "plotly", "jsonlite", "callr", "processx", "later", "DBI", "RSQLite", "readxl",
    "digest", "stringi")`; `stop()` when any is missing from the bundled closure. `--freeze` records them.
  * Launcher (`LCQC-launcher.cs`, `SetupEnvironment`, critique 19): set `LCQC_DATA_DIR` to `%LOCALAPPDATA%\LCQC` when
    ASCII, else its 8.3 short form, else `%ProgramData%\LCQC\users\<user SID>` created with `CreatePrivateDir` (as
    for the temp folder); set `LCQC_DOCUMENTS_B64` (base64 of the UTF-8 Documents path); pass `LCQC_DB_PATH` through
    if IT set it. Nothing for WebView2.
  * `desktop/app/selftest.R`: `requireNamespace()` for each of `required_pkgs`, then a "database" check in
    `tempdir()`: create, add a line/product/lot/column, save a small synthetic `.lcqc`, open it back verified, lock
    probe, daily snapshot, full check; delete.
  * `desktop/README.md`: "Database" section (where it lives, sharing it, backups, what not to do). `DEVELOPER.md`:
    IT notes (3.3), `LCQC_DB_PATH`, `site-settings.json`, the server scheduled-task backup. Uninstall never touches
    the database folders or `%ProgramData%\LCQC\users`.

---

## 7. Test plan

All tests use temporary folders (`withr::local_tempdir()`); no browser tests. New helper
`tests/testthat/helper-db.R`: `local_test_db()` (temp folder + `lcqc_db_create()`), `fake_bundle()` (a results
bundle built from real `chrom_*` calls on the bundled example chromatogram, so its shapes cannot drift), `fake_lcqc(serial
= NA, raw = random bytes, version = "1.3.0", results = TRUE, bundle = TRUE)` (a minimal snapshot written with
`lcqc_analysis_file_write()`, with or without `content$results_bundle`), `make_hot_journal(path)` (copies a database
and its `-journal` while a transaction with `cache_size = 1` has spilled pages: the recipe verified in `exp/hot.R`),
and the real fixtures below.

**Fixtures** (critique 23): `tests/testthat/fixtures/db/make_example.R`, run by hand, never by the test suite: it
drives the app with shinytest2 (headless Chrome, so a developer step, not a test) through tabs 1-9 on the bundled
example chromatogram and downloads the `.lcqc` through Save/load. Output names carry the LCQC version:
`example-1.3.0.lcqc` (with bundle) and the existing pre-1.3 example kept as `example-1.2.0.lcqc` (legacy layout). A test
compares the state-layout keys of `lcqc_analysis_snapshot()` (from a testServer session) with those of the newest
fixture and fails with "the state layout changed: regenerate the fixture with make_example.R and extend
lcqc_results_bundle_legacy() if old files are affected".

| File | Covers |
|---|---|
| `test-db-schema.R` | create: tables, indexes, triggers, views, seeds, `application_id`, `user_version`, `journal_mode = delete`, `synchronous = 2`, `foreign_keys = 1`; every no-delete / append-only / frozen trigger and its `lcqc:<code>:` prefix; status triggers on insert and update; `*_key` uniqueness incl. `ЗАКАЗ-12`/`заказ-12`, `İSTANBUL`/`istanbul`, en dash vs hyphen; date GLOB checks; creation in a folder with Cyrillic and Turkish letters; refusal of a folder path over 150 characters |
| `test-db-migration.R` | injected migration 2 (table + column + backfill): snapshot made, data kept, `schema_version` rows, event written; failing migration rolls back to 1; read-only file needing upgrade -> `upgrade` state, read-only; schema 99 with `min_reader` 1 -> `newer`, read-only; `min_reader` 99 -> `too_new`; concurrent upgrade from two connections -> applied once; **a second `lcqc_db` object opened at schema 1 fails to write (`lcqc_db_newer`) after the first one migrates** |
| `test-db-states.R` | `lcqc_db_status()` for none, no_driver (`.lcqc_db_pkgs_ok` mocked), missing (nothing created), unreachable (stubbed slow I/O job), not_lcqc, cloud path (whole-segment matching: `\\srv\QC\Toolbox` and `Inbox` are not cloud, `%OneDrive%\x` is), read-only file and read-only folder, **hot journal: the RO path reports `hot_journal`, the RW path recovers and logs `recovered`, and a `-journal` present during another connection's open write is not reported**, corrupt (truncated file), different uid, restored copy (`restored_from_uid` wording), moved_to, `MOVED.txt` with an unreadable old file, went_back (`change_seq` lower than seen), WAL switched back; the I/O probe limit counts from job start (stubbed 2 s process start not counted) |
| `test-db-events.R` | every write writes its events in the same transaction (forced error -> no row, no event); hash chain verifies; a changed or deleted event (triggers dropped in the test) is found by the full check; **`.lcqc_hash_fields()` with event ids 99,999 to 100,001 as doubles and integers mixed gives identical hashes, NULL vs `""` differ, non-ASCII reasons (Cyrillic, Turkish) round-trip**; a restored copy (new `db_uid`, same `genesis_uid`) still verifies; `record_sha256` recomputed on verdict, link, relation and invalidation changes and verified by the full check |
| `test-db-patterns.R` | template -> regex table (`YYYY`, `YY`, `MM`, `WW`, `#`, `@`, `?`, `*`, `\x`, metacharacters escaped), `re:`; full vs embedded match with boundaries; warn vs refuse; `pattern_ok`; `lcqc_serial_range` (width kept, 0099 -> 0100, no digits -> error); `lcqc_db_find_column` order (armed, origin, Sample ID, Sample Name, file name, pattern, ambiguous; `tpars_sn` is not a source); `lcqc_db_find_instrument` (metadata match, file-name match, none, several) |
| `test-db-registry.R` | lines/products/lots/columns/instruments/test mixes CRUD; `row_version` conflict; every allowed and refused transition through the API; void only without analyses; retired product refused; blocked lot needs a reason; closed lot refused; ship (not passed, blocked lot, blocked parent, returned needs reason); **ship to O1, return with RMA R1, re-ship to O2: two `shipment` rows, order search finds the column under O1 and O2, return search under R1; undo shipping keeps the row marked; a second open shipment refused**; attention set when the deciding analysis of a shipped column is invalidated, resolve needs a reason; repack; events with old/new values |
| `test-db-methods.R` | version lifecycle; approve retires the previous; approved version frozen; **`lcqc_db_method_version_new()` blanks every `LCQC_METHOD_PER_RUN_FIELDS` path; `lcqc_settings_hash` gives the same hash for settings saved under a mocked `packageVersion` 1.3.0 and 1.3.1, and for two files with different auto-filled RT ranges; a changed integration setting changes it**; `lcqc_db_method_for` |
| `test-db-import.R` | CSV with `,` and `;`, decimal comma, UTF-8 BOM, Windows-1251, xlsx (skip without readxl); header synonyms; dry run report; skip vs fill_empty; error rows reported, valid rows committed; 1,200 rows in 500-row transactions; source file archived; legacy status import |
| `test-analysis-file.R` | `lcqc_analysis_file_write/read` byte-identical to the old app functions; the existing `test-session-state.R` still passes; `header$registry` and `content$results_bundle` round trip; an old reader ignores both; damaged / foreign / later-version files refused |
| `test-analysis-summary.R` | summary of `fake_bundle()` equals the chrom_* outputs (tolerance 1e-9) for every mapped metric; `lcqc_results_bundle_legacy()` on `example-1.2.0.lcqc` gives the same summary as the bundle stored in `example-1.3.0.lcqc` for the same chromatogram; unmapped numeric column stored as `<element>.<column>`; outdated file -> no results; missing pieces skipped; down-sampling keeps apex values and <= 1,500 points; trace file write/read round trip; raw-file SHA-256; **`lcqc_acquired_utc()` per format** (Shimadzu with offset -> UTC; `.qgd` without offset -> `tz_known = 0`; ASCII in `dd.mm.yyyy` and `m/d/yyyy h:mm:ss AM`; ambiguous day/month -> NA with raw kept; CDF with and without offset; CSV -> NA) |
| `test-db-archive.R` | put/get round trip; hash naming; short tmp names; read-only attribute; duplicate reuse; tampered archive file -> open refused (`lcqc_archive_mismatch`) and event written; deleted file -> `lcqc_archive_missing`; orphan found and adoptable; crash between copy and transaction leaves no row; trace cache hit after first read, cache file tampered -> re-fetched |
| `test-db-record.R` | record -> rows in every table, column status; same file twice -> duplicate; **same file after invalidation -> allowed, raw-duplicate warning not raised by the invalidated row**; same raw under the same column -> reprocess suggestion, under another column -> reason required; retest suggestion; `v_analysis_current` with re-processing; **deciding analysis: an outbox entry with an earlier `saved_at` recorded after a later retest does not decide; a retest decides over the analysis it repeats; a `reference`-purpose analysis never decides; importing an old failed analysis into a passed column leaves it passed**; status after verdict change and invalidation (falls back, then `packed`); relation correction with a reason; shipped column refused; documents attached with `document_link` rows; import of old analyses (linked, unlinked, outdated) |
| `test-db-queries.R` | every filter of `lcqc_db_analyses()` (incl. test mix, test-mix lot, instrument + date range, date field); current_only; **peak selectors: `rt` window resolves the toluene peak although one analysis has an extra impurity peak before it; 0 and 2 peaks in the window are flagged; `min`/`max` skip `k < 1`**; results wide/long; traces; trend; forward trace from a lot, a hardware lot, a packing station + dates, a test-mix lot and an instrument + dates; backward trace; recall list includes every shipment; attention section; `lcqc_db_search()` kinds; fixture: 2 lines, 3 products, 2 lots with a child, 8 columns, 12 analyses incl. a retest, a re-processing, an invalidation, a re-shipped column; CSV columns; PDF in EN/RU/TR: `pdftools::pdf_fonts()` shows every font embedded, and `pdf_text()` contains the expected RU and TR strings |
| `test-db-concurrency.R` | (a) two connections in one process: A holds `BEGIN IMMEDIATE`, B's `lcqc_db_write()` with a 200 ms busy timeout fails with `lcqc_db_busy` after its retries, and succeeds once A commits; (b) two `callr::r_bg()` processes each adding 300 columns (some serials shared) and recording 30 analyses: all distinct rows present, shared serials exactly once with clean `lcqc_db_duplicate` on the loser, `integrity_check` ok, event chain verifies, `change_seq` = committed transactions; (c) the same archive file put by two processes -> one file, one row; (d) lost-update test with `row_version`; (e) lock probe ok on a local folder, and two probes started together in two processes do not interfere; (f) a write after another process set `moved_to` or replaced the file with a restored copy fails (`lcqc_db_moved`, `lcqc_db_different`). Skipped on CRAN; small N in the default run |
| `test-db-maint.R` | daily snapshot once per day, pruning (14 + 12); **snapshot of a 200 MB synthetic database while a second process writes every 500 ms: every write succeeds, the lock time is recorded, the snapshot passes `integrity_check`**; quiet-moment wait (stubbed clock); external backup: snapshot + incremental mirror + manifest, second run copies only new files; restore in place (new file name in the same folder, archive shared, `MOVED.txt`, old file renamed when free, new `db_uid` with `restored_from_uid`, chain verifies) and into a new folder (archive copied, refuses a non-empty target); move marks the old one; quick/full/deep check results through `.lcqc_db_checks` |
| `test-shiny-db-registry.R` (WP3, testServer) | with `LCQC_DATA_DIR` = temp: no database -> setup card output, Save button hidden, other modules unaffected; `no_driver` message with `.lcqc_db_pkgs_ok` mocked; create through the settings module; add a line, product, lot and 24 columns through the inputs; ship / return / undo; attention resolve; the 4.1 scenarios of WP3 (one `test_that` per row: lot arrives, columns packed, untested/failed board, ship, lot review, backup/check, return, attention) asserting the outputs and modals reached; read-only, offline, upgrade, newer and went_back states disable edit buttons with their messages; busy condition -> translated message |
| `test-shiny-db-record.R` (WP4, testServer) | Save dialog with an injected snapshot -> analysis row, column status, toast; **load column A's file, save, load column B's file (named with B's serial): the chip shows B, tab 9 shows B's part number and lot, the fields A's link filled are replaced, a hand-typed A value is reported in the notice, and the Save dialog flags a tab-9 serial that differs**; *Apply method* never writes `tpars_sn/pn/bn/oper`; instrument preselected from metadata, amber mark when remembered; history filter -> rows; Open calls a stubbed `lcqc_open_analysis` with a verified path and origin incl. filters; after a setting change the chip reads "Modified from" and the footer note is set; the Open confirmation names an unsaved session; **a stubbed archive copy that sleeps 30 s ends in the outbox within its time limit, and the UI stays responsive (another input is processed meanwhile)**; unreachable -> outbox entry, saved after the path is fixed through the prefilled dialog; an outbox entry for another `db_uid` refused; the 4.1 scenarios of WP4 (test a column, retest, complaint) |
| existing | `test-session-state.R` extended (origin through the pending token); `test-shiny-syntax.R` picks up the new files; i18n completeness test extended to the new JSON files plus the new cross-file conflict test; unknown codes shown raw; `test-shiny-modules.R` with `.lcqc_db_pkgs_ok` mocked FALSE: the app still starts |

**Network share** (cannot run in CI; critique 21): `inst/validation/db_network_share.md` +
`inst/validation/db_share_stress.R` (random registry writes, saves and reads for 10 minutes against one UNC path,
then `integrity_check`, full check, row counts and the `change_seq`/event reconciliation).
* **Developer approximation on one machine** (WP5, required): the host shares a folder over SMB; process 1 on the
  host writes through `\\<hostname>\lcqcshare`; process 2 runs inside Windows Sandbox
  (`desktop/sandbox/`, networking on) and writes through `\\<host IP>\lcqcshare`. These are two separate SMB clients
  (two OS instances), so this tests cross-client locking, which two processes on one client do not. During the run
  the sandbox's network adapter is disabled once (the "cable pull"); expected: no corruption, the cut side gets
  unreachable/busy and its outbox keeps its saves, `went_back` never fires.
* **User-run step** (Q3): the same script on two or three real lab PCs against the production share, with a fixed
  checklist (share path, server/NAS model and SMB version, LCQC version, start/end counts, results of the full
  check, the cable pull). If it is not run before go-live, the release notes say "shared use validated on a
  two-client SMB test setup only".

---

## 8. Implementation plan (work packages)

The interfaces between packages are fixed by this document: the DDL (1.2), the function signatures and condition
classes (5.1), and the app contracts (5.2: `session$userData$lcqc_db`, `lcqc_db_state`, `lcqc_db_rev`,
`lcqc_db_link`, `lcqc_db_actions`, `db_call()`, `db_io_job()`). Ownership of shared pieces (critique 16):

| Shared piece | Owner | Others |
|---|---|---|
| Status and attention rules (`.lcqc_db_column_recompute`, `status_transition` seeds, `db_codes`) | WP1 (in M1) | WP2's `lcqc_db_record`, `set_verdict`, `invalidate`, `link`, `set_relation` call it; never re-implement |
| `lcqc_db_check()` and `.lcqc_db_checks` | WP1 | WP2 registers `archive` and `summaries` |
| `.lcqc_hash_fields`, `lcqc_record_manifest`, `.lcqc_db_record_rehash` | WP1 (in M1) | WP2 calls them |
| `lcqc_apply_method()` (`utils/db_method.R`) | WP3, day one | WP4 calls it from the chip |
| `status_bar_ui.R` placeholders `db_dot`, `db_chip` | WP3, day one | WP3 fills `db_dot`, WP4 fills `db_chip` |
| `session$userData$lcqc_db_actions` stubs | WP3, day one | WP4 replaces `open`, `overlay`, `link`; WP3 implements `apply_method` |
| `utils/db_io.R` | WP3, day one | WP4's save and open use it |
| `app.R` | WP3 (tab, module calls, header button placeholder) | WP4 adds only its module calls in a marked block |
| testServer files | `test-shiny-db-registry.R` = WP3, `test-shiny-db-record.R` = WP4 | |
| i18n files | `zz_db*.json` = WP3, `zz_db_record*.json` = WP4 | |

**Order: WP1 milestone M1 -> (WP1 rest ∥ WP2) -> (WP3 ∥ WP4) -> WP5.** WP3's day-one push (shell, `db_app.R`,
`db_io.R`, `db_method.R`, placeholders, stubs) must be merged before WP4 starts its UI.

### WP1 — Database core, registry, maintenance (package)

* **M1 (first, blocking, small)**: `R/db_schema.R` (migration 1 = the DDL of 1.2, seeds), `R/db_connect.R`
  (`lcqc_db_status`, `create`, `open`, `read`, `write` with the identity check, `.lcqc_db_log` with the chain,
  `.lcqc_hash_fields`, `.lcqc_db_map_error`, `actor`, `new_uid`, `change_seq`, `lcqc_now_utc`, `.lcqc_db_pkgs_ok`),
  `R/db_codes.R` with `.lcqc_db_column_recompute` and `lcqc_record_manifest`, `lcqc_sha256`, `lcqc_key`,
  DESCRIPTION Suggests, `helper-db.R` (`local_test_db`, `make_hot_journal`), `test-db-schema.R`. Merged before WP2
  starts.
* Rest: `R/db_patterns.R`, `R/db_registry.R` (incl. ship/return/unship/attention), `R/db_methods.R`,
  `R/db_import.R`, `R/db_maint.R` (snapshot, backup, daily, restore, move, check framework), `lcqc_db_upgrade`,
  `lcqc_db_lock_probe`; tests `migration, states, events, patterns, registry, methods, import, maint, concurrency
  (a)(b)(d)(e)(f)`.
* Acceptance: listed tests pass; `R CMD check` clean for the new files; opening a missing path never creates a file;
  connection PRAGMAs and flags verified (RW for reads on a writable database); a write after an upgrade, move or
  restore by another connection is refused; 1,000 synthetic writes then a full check reports 0 problems; median write
  transaction < 50 ms on a local disk; 5,000 columns imported from CSV and xlsx in < 5 s; snapshot of a 200 MB
  database with a concurrent writer: all writes succeed.

### WP2 — Analyses, archive, queries, trace (package) — parallel with WP1 after M1

* `R/analysis_file.R` (move the format layer; app wrappers in `session_state.R`), `R/analysis_summary.R` (bundle
  legacy reader, metric map, summary, down-sampling, trace files, `lcqc_acquired_utc`, settings hash and exclude
  lists, results digest), `R/db_archive.R`, `R/db_analysis.R` (incl. peak selectors, `set_relation`,
  `analysis_digest`), `R/db_trace.R` (all roots, recall list, data, CSV, PDF), `footer_note` in `R/report_pdf.R`, the
  `archive` and `summaries` checks; fixtures (`make_example.R`, `example-1.3.0.lcqc`, `example-1.2.0.lcqc`),
  `fake_bundle()`, `fake_lcqc()`; tests `analysis-file, analysis-summary, archive, record, queries, concurrency (c)`.
  Needs from WP1 only M1 (fixtures may insert registry rows with direct SQL through `lcqc_db_write` until WP1's
  registry functions land).
* Acceptance: `fake_bundle()`'s summary equals the chrom_* outputs for every metric tab 8 shows; the legacy reader
  and the stored bundle give the same summary for the fixtures; tampered and missing archive files detected; an LCQC
  1.1.x file imports as `outdated`; existing session-state tests pass after the move; `lcqc_db_analyses()` with all
  filters < 300 ms on 10,000 synthetic analyses; `lcqc_db_traces()` for 30 ids < 300 ms from a warm cache and < 1.5 s
  cold on a local disk; the trace PDF in EN/RU/TR has all fonts embedded and contains the expected RU/TR strings
  (`pdftools::pdf_fonts()`, `pdf_text()`).

### WP3 — App: shell, settings, registry screens — after WP1; parallel with WP4

* **Day-one push**: `utils/db_prefs.R`, `utils/db_app.R` (state, `db_call`, poll, daily-backup trigger, outbox
  store, `lcqc_db_actions` stubs), `utils/db_io.R`, `utils/db_method.R` (`lcqc_apply_method()` refactor), `db_ui.R` /
  `db_server.R` (shell, search, pills, setup card), `status_bar_ui.R` placeholders, `app.R` tab.
* Then: Columns page (board, table, filters, New columns, Ship / Return / Undo, Attention, column card; *Open* and
  *Overlay* through the stubs), Lots, Products & methods, Registers (instrument match text), Settings page (create,
  open, upgrade, lock probe, move, backup with lock time, restore in place / new folder, check, outbox list,
  went_back), import wizard; status-bar database dot; i18n `zz_db*.json`; help `db_registry_help_*`,
  `db_admin_help_*`; `test-shiny-db-registry.R`.
* Acceptance: with no preferences the app behaves exactly as 1.2.0 (existing app tests unchanged); every WP3 row of
  4.1 passes as a testServer scenario; read-only, offline, upgrade, newer, moved, different and went_back states show
  their messages and disable edits; the i18n conflict test passes.

### WP4 — App: link, save, history, trace — after WP2 and WP3's day-one push

* `utils/db_link.R` (link lifecycle per file, detection, tracked prefill, instrument detection, results bundle
  adapter, modified detection, header builder), tab 1 `file_id` and metadata publication, column chip,
  `db_save_server.R` + modal (state machine with the I/O process, outbox fallback), tab 9 (serial Enter, last PDF,
  footer note), `session_state.R` (origin incl. filters through the pending token, banner), Analyses page (filters,
  peak selectors, table, Open, Overlay, Compare, Trend, verdict / invalidate / link / relation, exports), Trace page
  (all roots), old-analysis import wizard, the real `lcqc_db_actions` (`open`, `overlay`, `link`); i18n
  `zz_db_record*.json`; help `db_record_help_*`, `db_history_help_*`; `test-shiny-db-record.R`.
* Acceptance (testServer): every WP4 row of 4.1 passes as a scenario; the A-then-B session case of 7 passes; a
  fixture file named with a serial -> linked, tracked tab 8/9 fields filled -> *Apply method* -> save -> column
  `passed`; second save of the same injection -> re-processing; open from history restores (stub) after the hash
  check and refuses a tampered copy; a change after Open marks the chip and the footer; overlay of 30 analyses:
  `lcqc_db_traces()` < 300 ms (warm cache) and the plotly figure object built < 1 s; an old 1.1.x `.lcqc` imports as
  `outdated`; a 30 s archive copy ends in the outbox within its limit; unreachable database -> outbox -> saved later.

### WP5 — Release integration — last (translation review can start when WP3/WP4 freeze strings)

* RU/TR review of all new keys; help files complete; launcher `LCQC_DATA_DIR` (with the ProgramData fallback),
  `LCQC_DOCUMENTS_B64`, `LCQC_DB_PATH`; build `required_pkgs` check; `selftest.R` package and database checks;
  `desktop/README.md`, `DEVELOPER.md`, NEWS; `inst/validation/db_network_share.md` + stress script; the one-machine
  two-client SMB run (host + Windows Sandbox); the user-run checklist handed over (Q3); version 1.3.0.
* Acceptance: no untranslated key; the desktop build fails when one of `required_pkgs` is removed and succeeds
  otherwise; the self-test passes in a clean sandbox (`desktop/sandbox/Test-InSandbox.ps1`), for a non-ASCII Windows
  user with 8.3 names (database in Documents) **and for a user named `Türker Ayan` with 8.3 names disabled
  (`fsutil 8dot3name set 1` before the profile is created): the preferences survive a restart in
  `%ProgramData%\LCQC\users\<SID>` and "Create in Documents" proposes the real Documents path**; the two-client SMB
  run passes; full test suite green.

---

## 9. Risks and open questions

### Decided here (with reasons)

* Rollback journal, `synchronous = FULL`, `BEGIN IMMEDIATE`, connection per operation, busy timeout + retry,
  read-write flags on writable databases (hot-journal recovery), an identity check inside every write, lock probe as
  a basic check, `change_seq` time-travel detection, background I/O process: the safe subset of SQLite on SMB for a
  few PCs.
* Status on the row + history in `event` + transition table enforced by triggers: one source of truth for queries,
  full history, invalid changes refused even from outside tools, new statuses without rebuilds.
* The deciding analysis is chosen by recording time and relations, never by instrument time; legacy imports never
  override.
* The column link belongs to one file; fields it fills are tracked and replaced; per-run fields never travel with a
  method version.
* Shipping history in its own table; re-shipping, returns and undo keep every customer on the recall list.
* *Attention* for shipped columns whose release basis changes: a flag plus a required close-out with a reason (who
  must be told is the lab's SOP; LCQC makes the list impossible to miss). Replaces Q6 of the critique.
* Hash-chained `event` table from day one, with a canonical serialiser; `record_sha256` per analysis now, so Phase 4
  signs a record's meaning without a migration.
* Method versions in Phase 2 (frozen settings, approval, Apply), specifications and automatic verdicts in Phase 3.
* Results in long format with canonical codes and an automatic fallback: no migration for new metrics; the input is
  a neutral bundle, not the app's state.
* Key metrics by retention window now, by name in Phase 3; void marker excluded by default.
* Down-sampled traces as immutable archive files, cached per PC: instant overlays, small database, short snapshots.
* Patterns `warn` by default, `refuse` per line.
* No deletes; void / retire / close / invalidate / undo with reasons.
* Verdict changes, invalidation and relation corrections before Phase 4: anyone, with a reason, logged.
* Opening from the history stays editable; any change is marked on the chip and the PDF (released records that open
  read-only come with Phase 4).
* The archive keeps every `.lcqc` whole, PDA data included: the raw file is the original record (Phase 4, MHRA);
  the Settings page shows the archive size.
* Backups: daily snapshot automatic; an external target or "IT backs up this folder" is recommended with a weekly
  reminder, not required (many labs rely on server backups). Restore uses the archive in place by default.
* Archive folder without delete rights for users: documented as optional hardening, not required (LCQC never needs
  to delete or change archive files).
* DBI/RSQLite/readxl/digest/stringi in Suggests, consistent with every other app dependency; the desktop build
  refuses to build without them.
* **Repacking keeps the serial** (former Q2, decided): history stays on one record; a lab issuing new serials
  scraps the old one and creates a new column, with no schema change.
* **Documents synced to OneDrive** (former Q4, decided): the default becomes `%USERPROFILE%\LCQC Database` with an
  explanation, because a sync client breaks SQLite locking; the user can still choose another folder.

### Risks

1. **SMB locking quality varies** (old NAS firmware, SMB1, client caching, oplocks on Samba). Mitigation: documented
   IT settings, lock probe, `change_seq` time-travel detection, the two-client test and the user's two-PC run before
   go-live (Q3), daily snapshots, quick check at start. Beyond ~5 regular writers or a WAN: a server database through
   DBI (not built now; it re-implements the triggers in its dialect).
2. **A share that dies inside a write transaction** (~200 ms) can still stall the app for the SMB timeout; the
   journal makes the rollback safe. Every slower file operation runs in the I/O process with a time limit.
3. **Summary mapping drift**: if chrom_* output columns are renamed, stored metric codes change silently.
   Mitigation: `fake_bundle()` is built from live chrom_* calls and compared; unmapped columns are still stored.
4. **Moving the `.lcqc` format layer** touches Phase 0 code; byte-identity tests and the existing session-state tests
   limit the risk. The legacy bundle reader must follow any change of the state layout (fixture test, 7).
5. **Wrong PC clocks** give wrong times and could misorder two analyses of one column saved on two PCs. Required check
   (WP1): after a commit, compare the PC's UTC time with the database file's modification time set by the server;
   above 2 minutes the database dot turns amber with "this PC's clock is off by n minutes" and the event records it.
6. **Shared Windows logins** ("QC-PC") make "who" meaningless until Phase 4; Settings warns when several display
   names are used under one login.
7. **Size of the work**: 22 tables and ~80 functions. The work packages keep the core (WP1 M1) small and blocking
   only for a few days; the UI is split along the two daily paths (registry vs save/history) with the shared pieces
   owned explicitly (8).

### Questions for the user (each has the default this design uses)

* **Q1. Serial numbers unique company-wide, or only within a SKU?** DECIDED by the user on 2026-12-23: unique
  company-wide (the default below). Default: company-wide (ignoring case), so a
  scanned serial identifies one column. If two SKUs can share a serial, the key becomes (part number, serial) and
  every serial entry also needs the SKU.
* **Q2. One lot level, or packing batches too: which lot number goes on reports and certificates?** DECIDED by the
  user on 2026-12-23: one lot level, the media lot (the default below). Default: one
  level, the media lot, filled into the tab-9 Batch Number; the packing run is described by packing date and station
  on each column; the lot is required for new columns (only legacy imports may lack it). The schema already allows
  packing batches under a media lot (`kind`, `parent_lot_id`); say if customers or certificates need a packing-batch
  number, or if some columns (e.g. bought-in pre-packed ones) have no known lot.
* **Q3. Can the two-PC test be run on your real share before go-live, and on which share or NAS?** OPEN. The script and a
  30-minute checklist are supplied (7). If not, the release notes say shared use was validated on a two-client test
  setup only.

---

## 10. Critique resolution

Each item of `critique.md` and what changed. All high and medium items and all low items are resolved; none was
rejected outright. Three were resolved differently from the critique's suggested fix, with the reason given.

| # | Sev. | Item | Resolution | Where |
|---|---|---|---|---|
| 1 | high | Next column recorded under the previous serial | The link belongs to one file: reset on every new `file_id` (one-shot *Test this column* excepted); filled fields tracked in `lcqc_db_link$filled` and replaced or cleared; `tpars_sn` dropped as a detection source (only Enter after the file loaded links); leftover report fields reported; Save dialog flags a tab-9 serial that differs; `LCQC_METHOD_PER_RUN_FIELDS` blanked in method versions and skipped by `lcqc_apply_method()`, which re-applies registry values; analyst no longer taken from `tpars_oper`; A-then-B testServer case | 1.5, 4.3, 4.4, 7 |
| 2 | high | PCs keep writing after upgrade/move/restore | Identity check inside every `BEGIN IMMEDIATE` (`user_version`, `min_reader_schema`, `moved_to`, `db_uid`); `MOVED.txt` checked before connecting; old file renamed when free; restored copy gets a new `db_uid` with `restored_from_uid` (`genesis_uid` keeps the chain valid); tests in migration and concurrency (f) | 1.2 meta, 1.6, 1.7, 3.1, 3.5, 7 |
| 3 | high | Shipping history overwritten | `shipment` table in migration 1 (return date, RMA/complaint reference, undo kept); column fields mirror the open shipment; ship/return/unship functions; trace, recall list and order search read `shipment`; O1/return/O2 test | 1.2, 1.3, 4.5, 4.8, 5.1, 7 |
| 4 | high | Read-only connections cannot recover a hot journal; false hot-journal detection | `SQLITE_RW` for all connections of a writable database, `SQLITE_RO` only for readonly/newer/single_pc/corrupt; hot journal detected from the failing RO read (verified on RSQLite 2.4.3: "attempt to write a readonly database"; code 776 is not exposed, so the class is mapped from the read failure), never from the file's presence; recovery via one RW `SELECT 1` with a `recovered` event; tests with a reproducible hot journal | Facts, 3.1, 3.4, 7 |
| 5 | medium | Lock probe tests the wrong thing; probes collide | Per-PC/process probe file, deleted; one retry; documented as a basic check only; Samba oplock/lease and POSIX locking settings, SMB1 off, no NFS/cloud; `change_seq` time-travel detection as the coordination-free cross-PC check | 2.1, 3.2, 3.3, 3.4 |
| 6 | medium | Daily `VACUUM INTO` blocks other PCs | **Different fix**: the stepped backup API is not reachable from RSQLite (`sqliteCopyDatabase` has no step control, and `sqlite3_backup_step` cannot be called through `dbExecute`). Instead: traces moved out of the database (≈25 MB/year instead of ≈80), snapshot = raw file copy under a SHARED lock (sequential read, far shorter than `VACUUM INTO`; `sqliteCopyDatabase` above 1 GiB), started at a quiet moment, lock time measured, logged and warned above 3 s, server-side scheduled task recommended; 200 MB test with a concurrent writer | 1.2, 2.1, 3.5, 7 |
| 7 | medium | A dying share freezes the app during Save | Per-session background I/O process (`callr::r_session`) for archive copy/get and probes, polled with a progress modal; on timeout the process is killed and the save goes to the outbox; reachability probe right before the write; 30 s stubbed-copy test with a responsive UI | 2.2, 2.3, 3.3, 4.4, 5.2, 7 |
| 8 | medium | `lcqc_version` in the settings hash | `LCQC_SETTINGS_HASH_EXCLUDE` explicit (`lcqc_version`, all `tpars_*`, report layout, column dimensions, auto RT limits); the hash always takes `content$settings` as stored / the same `get_current_settings(..., rt_user)`; version-mock and RT-range tests | 1.5, 5.1, 7 |
| 9 | medium | Package reads the app's internal state | Neutral results bundle stored as `content$results_bundle`; package summary works on the bundle only; app adapter `lcqc_results_bundle()`. **Refinement**: the legacy reader for older files lives in the package (`lcqc_results_bundle_legacy()`), because the layout of already-written files is frozen history and script imports must work without Shiny; the live app depends only on its own adapter. Phase 3 batch format decision recorded in 1.6 | 1.6, 2.5, 5.1, 5.2 |
| 10 | medium | `injected_at` per format; status by mixed clocks | `lcqc_acquired_utc()` parse table with tests; `injected_at_raw`, `injected_tz_known`, no guessing; status decided by relations, then `saved_at`, then id. **Different from the critique's `analysis_id`**: recording order would let an outbox entry saved late override a newer retest; `saved_at` is always present and from the processing PCs (clock check in risk 5). Imports never override | 1.2, 1.3, 2.5, 7 |
| 11 | medium | Instrument remembered per PC | `instrument.match_text`, matched against metadata and file name (tab 1 has no folder: `fileInput`); per-PC memory only as fallback with an amber mark; `analysis.instrument_source` | 1.2, 4.3, 4.4, 5.1 |
| 12 | medium | No flag when a shipped column's release basis changes | `lc_column.attention`, set inside the transaction; warning + reason before the change; *Attention* chip, card banner, forward-trace section; required close-out with a reason (also answers the critique's Q6) | 1.2, 1.3, 4.5, 4.8, 9 |
| 13 | medium | Hardware lot, station, test-mix lot not traceable | Indexes on hardware key, station + date, test-mix lot, analysis test mix/instrument + date; filters in `lcqc_db_list`/`lcqc_db_analyses`; trace roots and search kinds; tests | 1.2, 4.5, 4.6, 4.8, 5.1, 7 |
| 14 | medium | Hash chain breaks at event 100,000 | `.lcqc_hash_fields()`: tagged, length-prefixed fields, integers via `formatC(format = "d")`, NULL distinct from `""`, UTF-8; ids as integers; tests 99,999-100,001 mixed types and non-ASCII | 1.7, 7 |
| 15 | medium | Lot trend by peak number; useless default key metric | Peak selectors `rt`/`rrt`/`name`/`no`/`min`/`max`, resolved over `analysis_peak.rt`, 0 or 2 matches flagged; defaults over peaks with `k >= 1`; reference peaks offered as windows; stored in preferences; impurity-peak test | 4.6, 4.7, 5.1, 7 |
| 16 | medium | Work-package interfaces not closed | Ownership table; `.lcqc_db_column_recompute` and manifest in M1; `.lcqc_db_checks` list; WP3 day-one push with `lcqc_db_actions` stubs, `db_io.R`, `lcqc_apply_method()`, status-bar placeholders; split testServer and i18n files | 5.2, 8 |
| 17 | medium | No must-have check in the build | `required_pkgs` + `stop()`; `selftest.R` checks each; acceptance: build fails without one | 6, 8 |
| 18 | medium | i18n first-wins merge | Files named `zz_db*.json` (sort last); no repeated English keys; distinct code labels; cross-file conflict test | 6, 7 |
| 19 | medium | Non-ASCII users without 8.3 names lose preferences | Launcher always gives an ASCII `LCQC_DATA_DIR` (`%ProgramData%\LCQC\users\<SID>` via the existing `CreatePrivateDir`); `LCQC_DOCUMENTS_B64` for the default database folder; sandbox test with 8.3 names disabled | 3.7, 6, 8 |
| 20 | medium | "Open read-only" is editable; Open loses work | Modified detection (settings hash + results digest) with an amber chip and a PDF footer note; Open confirmation names an unsaved session; history filters carried through the reload. A locked read-only UI is left to Phase 4 (decided in Design decisions) | 4.2, 4.6, 5.1, 7 |
| 21 | medium | Acceptance criteria not checkable | 4.1 rows are testServer scenarios; overlay measured as query + figure build; glyphs via `pdf_fonts()` + expected strings; share test approximated by two SMB clients on one machine (host + Windows Sandbox over the network, stronger than the critique's loopback suggestion, which stays one client) and a user-run checklist (Q3) | 4.1, 7, 8 |
| 22 | medium | Signature would not cover the record's meaning | `lcqc_record_manifest()` and `analysis.record_sha256` now, recomputed with every meaning change and verified by the full check; Phase 4 signs it | 1.2, 1.6, 1.7 |
| 23 | low | No generator for the real fixture | `make_example.R` (shinytest2, run by hand), versioned fixture names, layout-change test | 7 |
| 24 | low | Wrong relation cannot be fixed; invalidated row blocks re-recording | Relations not frozen; `lcqc_db_set_relation()` with a reason; partial unique index on valid rows; invalidated rows excluded from raw-duplicate warnings | 1.2, 1.3, 2.4, 5.1 |
| 25 | low | Cloud detection by substring | Whole-path-segment comparison with known sync roots (OneDrive env vars, Dropbox `info.json`, Google Drive, iCloud, Box roots). The attribute check through the launcher was not added: the root list covers the folders LCQC can be pointed at, and the warning on open remains | 3.3, 7 |
| 26 | low | 3 s limit includes R start-up | Persistent I/O process started early; limits count from job start | 3.3 |
| 27 | low | ASCII-only case folding | `*_key` columns from `lcqc_key()` (NFC, Unicode fold, Turkish I, dashes, spaces) carry uniqueness and search | 1.1, 1.2, 7 |
| 28 | low | `header$registry` goes stale | The database link wins on open, with a note; *Download* writes a fresh header with `archived_sha256`; mismatch warning | 2.6 |
| 29 | low | `conditions_json` lists missing keys | Only existing keys `mp, flow, temp, inj, sp`; wavelength and test mix in the Phase 3 template | 1.2, 1.5, 4.3 |
| 30 | low | Help file names | `db_*_help_<lang>.md`, keys appended to `helpfiles.json` | 6 |
| 31 | low | No `no_driver` state | State `no_driver`, `.lcqc_db_pkgs_ok()` mockable | 3.4, 5, 7 |
| 32 | low | `v_column_latest` ignores purpose | `purpose = 'column_test'` in the view and counts | 1.2 |
| 33 | low | Archive paths over MAX_PATH | Folder path limit 150 characters (refuse on create, warn on open); short tmp names | 2.1, 2.2 |
| 34 | low | "Three files" overstated | Stated that a server port re-implements triggers; stable `lcqc:<code>:` prefix and `.lcqc_db_map_error()` | 1.1, 1.2, 5 |
| 35 | low | Old LCQC cannot label new codes | Raw code in grey; tested | 3.4, 6 |
| 36 | low | A document points to one analysis | `document_link` table now | 1.2, 1.6, 5.1 |
| 37 | low | Outbox edge cases | Entry carries `db_uid` (restored copy accepted); no outbox without a data folder (download offered); each entry through the prefilled dialog | 3.6 |
| 38 | low | Restore copies the whole archive | Restore in place by default (new file in the same folder, archive shared); copy only after disk loss | 3.5 |
| Q5 | question | Two-PC test before go-live | Kept as user question Q3 | 9 |
| Q6 | question | Who is told when a shipped column's test changes | Decided: flag + required close-out with a reason; notification is the lab's SOP | 1.3, 9 |
