# LCQC Phase 3: product test methods, batch processing and certificates — specification

## For you: what Phase 3 gives you (one page)

**What you get.** A product's test method stops being only a settings file. It now also knows the test mix by
name: which peak is uracil (the void marker), which is toluene and which is naphthalene, found by a retention-time
window. It also holds the specifications (for example N of naphthalene ≥ 12 000, symmetry factor 0.90–1.30, back
pressure ≤ 180 bar, Rs ≥ 2.0). LCQC then:
* judges each test against the specifications by itself. The Save dialog shows every specification with its value and
  PASS/FAIL, and the verdict is preselected. The operator can **change a specification on the fly**: either save it
  as a new specification (a new method version) or leave it unsaved, and the column is then marked as tested against
  a **one-off specification** inside LCQC (nobody is notified). The certificate prints the limits that were actually
  applied (Q11, decided 2026-12-23). Every column ships with a certificate.
* processes a whole folder of test files in one go (a **batch**). Each file is matched to its column serial number
  from the Sample ID, the Sample Name, the file name or a pasted list; when two of these disagree, LCQC stops and
  asks. Several files of the same serial count as replicate injections, with %RSD of retention time and area checked
  against limits. You get a summary table with PASS/FAIL per column and every doubtful point flagged, look at any
  file, then save everything with one click and **request** the certificates in the same click.
* lets an approver (a person registered with their Windows login) **approve** the requested certificates from one
  list. Only then is a numbered **column test certificate** (PDF) made per serial number: company logo, name and
  address, column and test conditions, test chromatogram, named peak table, specification table with PASS/FAIL,
  overall result, analyst and approver, decision rule and a verification code. English, Russian, Turkish or two
  languages side by side; another language can be added later under the same number.
* keeps every certificate in the database. A certificate is made only from saved analyses that passed by
  themselves, so it always traces back to the raw file. It can be reissued (the old one stays, marked superseded) or
  voided (with a reason), but never deleted. Numbers have no unexplained gaps. When anything behind a certificate
  changes later, the column is marked "certificate to review".
* (1.4.1, see Q6) issues a numbered **lot certificate** from the column tests of a lot: statistics over all the lot's
  tested columns, against a lot specification. LCQC is for column quality control only: no packing-material
  (sorbent) data on any certificate (decided 2026-12-23).
* lets each manufacturer lay out its own certificates: a **layout editor** with a live preview, where blocks (header,
  column data, conditions, chromatogram, tables, text, QR code...) are added, removed and dragged into order, and
  templates can be saved, versioned, exported and imported (5.3; wanted by the user 2026-12-23: LCQC is for all
  column manufacturers, so layouts must be as flexible as possible).

**What it saves.** Testing and certifying 20 columns of a lot takes about 470-500 clicks, 40 typed fields and 20
judgements by eye today. With Phase 3 it takes about 10 clicks for the analyst and 3 for the approver, plus the
exceptions (section 6.1).

**The screens.** Database tab: a new **Batches** page and an **Approvals** list. *Products & methods* gets the peak
table, the specifications and the certificate settings of each method version, plus **Certificate templates** and
**Lot specifications**. The column card gets a **Certificates** section. In the main window, a **Run all steps**
button runs tabs 2-8 at once after *Apply method*. Tabs 1-9 otherwise stay as they are.

**Questions for you** (section 12 has all ten, Q1-Q10). Each has a default, and nothing waits for the answers:
1. **Certificate numbers.** DECIDED 2026-12-23: `CC-2027-00001` for columns and `LC-2027-0001` for lots, restarting
   each year in your company's time zone.
2. **Who approves.** DECIDED 2026-12-23: people you register by Windows login; a second person is not required, also
   not for deviations and concessions (self-approval is recorded). "Always a second person" stays a setting, off.
3. **Online lookup.** DECIDED 2026-12-23: a lookup link printed as text, an export of PDFs named for upload, and a QR
   code (wanted by the user: moved into 1.4.0).
4. **Shipping without a certificate.** DECIDED 2026-12-23: not allowed. Every column ships with an issued certificate,
   on every product line. A failed column is released by changing the specification on the fly (saved as a new
   specification, or kept as a one-off specification for that column, marked inside LCQC only), never by printing a
   false result (Q11).
5. **Branding and samples.** DECIDED 2026-12-23: LCQC is a general system for all column manufacturers and ships
   only with placeholder templates (placeholder logo, company block, form number and statements), which each maker
   adjusts and saves as its own templates. No company's branding is built in.
6. **Release split.** Default: 1.4.0 = test methods, batches and column certificates with QR code; 1.4.1 = lot
   certificate, reference overlay and Letter paper. The database change is made once, in 1.4.0.
7. **1.3.0 before release.** Default: a small guard goes into 1.3.0 before it ships, so that a 1.3.0 PC can still read
   a 1.4.0 database.
8. **Lot certificates.** Default: at least 3 tested columns; statistics over all tested columns, with n passed and
   failed printed.
9. **Russian wording.** Default: "Паспорт хроматографической колонки", "Соответствует / Не соответствует"; your
   QC reviewer confirms.

---

Status: design for implementation, revised 2026-12-23 after two critiques (`design/phase3_certificates_critique.md`:
feasibility F1-F30, QC/regulatory R1-R28; every finding has a disposition there). Target release: **LCQC 1.4.0**
(and 1.4.1, Q6). Database schema 1 -> 2 (migration `0002_certificates`, additive). New analysis file format version
2, used only for files made by the batch engine. Inputs: the production plan (Phase 3 section and "Decisions
needed"), the Phase 2 specification (`design/phase2_database_spec.md`) and its critique, a code map of the
repository at b53d250, research into vendor certificates, CDS batch processing and the pharmacopoeia replicate
rules, and a UX survey of the app. The DDL in 1.2 was run on SQLite 3.50.4 (the version in RSQLite 2.4.3) on top of
the 103 `0001_init` statements extracted from `R/db_schema.R`, with the checks listed at the end of 1.2. R was not
run for this document.

Binding user decisions (from Phases 0-2): serial and lot numbers are free text with an optional pattern; serials are
unique company-wide; one lot level (the media lot); no ERP (entry in LCQC, CSV/Excel import); the order/delivery
reference is optional free text; the database is one SQLite file, possibly on a network share. 2026-12-22:
certificates may print both asymmetry definitions, each labelled by its height, and each product's test method
picks one. S/N may use an optional blank injection.

---

## Design decisions

### Choices made (with reasons)

| Question | Decision | Why |
|---|---|---|
| Where batch processing lives | A new Database page **Batches** (plus entry points on the lot page and the Columns toolbar). Tabs 1-9 stay the single-file workbench | A batch needs the database (method versions, serials, saving, certificates). A numbered tab would break the gating model (`lcqc_tab_needs`) |
| How a batch processes a file | A **headless engine** in the package (`lcqc_process()`), built on one settings-to-arguments mapper (`lcqc_step_args()`) that reads the method settings JSON. The tab servers are **not** refactored in 1.4.0 | The tab code is 11,800 lines that read Shiny inputs. Refactoring it is the largest risk and does not block batches. Drift between the two paths is caught by an equivalence test on every reference chromatogram (3.3) (F3, F4) |
| *Run all steps* in the app | Triggers the existing apply observers of tabs 2-8 in order and waits for each step's completion flag | Uses the code the lab trusts today; no setters needed (F4) |
| What a batch-made analysis file contains | **Format version 2** (`content$kind = "engine"`): raw file bytes, the settings, the method definition, the per-run values, the results bundle and the run log. No Shiny state | The engine has no Shiny state. LCQC 1.3.0 refuses format 2 cleanly ("saved by a later version") |
| Opening a batch-made file | **Lazy**: the analysis page shows the stored results read-only. *Open in workbench* replays it (raw file, settings, arm, Run all steps) and compares the results digest | Opening stays instant; replay only when asked (F5) |
| Peak identification | By RT window or relative-retention window against an anchor peak. One void marker and one reference per method. Several candidates: **flag** by default (none chosen until resolved), or the largest, or the nearest (both flagged) | Every vendor test mix is defined this way. A wrong name must never pass silently (R3) |
| Where identification is stored | `analysis_ident` rows of an `evaluation`; names read through `v_analysis_peak_named`. `analysis_peak.peak_name` stays the vendor's name | Keeps the Phase 2 results digest and "modified" detection valid; old analyses get names by a later evaluation (F2) |
| Specifications | Structured rows `method_spec` (metric code, peak / pair / column / replicate, lower, upper, inclusive flags, decimals, label per language, release or info), frozen with the method version | Free-text specs cannot be evaluated. Codes come from `lcqc_metric_map()`, so Phase 6 trends and specs share a vocabulary |
| Evaluation storage | A numbered, append-only `evaluation` (per analysis or group) with its identification and spec rows. A later evaluation (late back pressure, a resolved identification, a new version) is a new row with a reason; the latest is current | Every correction is on the record and nothing is overwritten (F16, F20, R8) |
| Comparing a value with a limit | Rounded half-up to the spec's `decimals`, then compared; the certificate prints that rounded value and states the rule (simple acceptance, no guard band) | The pharmacopoeial convention, and ISO/IEC 17025 7.8.6 asks for the decision rule to be stated (R7) |
| Automatic verdict | `pass` when every release spec passes; `fail` when any fails (a missing required peak fails its specs); `incomplete` when nothing fails but something could not be evaluated | Missing data must not pass or fail a column by accident |
| Overriding the verdict | Superseded by Q11 (decided 2026-12-23): fail -> pass is done by **changing the specification on the fly** (2.3: a new method version, or a one-off specification for that analysis), so the automatic verdict against the specification actually applied decides and the certificate prints those limits. A manual verdict override remains only pass -> fail (an operator may always reject a column). Earlier text, kept for the record: Allowed with a reason (`verdict_source = 'override'`). **A certificate needs an automatic pass.** Every column ships with an issued certificate (Q4, decided 2026-12-23), and the operator may override a fail: the column is marked *Overridden* inside LCQC only, nobody is notified, no second person (Q4 as clarified 2026-12-23); it can then be certified and shipped, with the certificate truthful about the measured values (Q11). No concessions. | ISO 9001 8.7: release of nonconforming output needs a concession by a relevant authority (R9) |
| Replicates | Injections of one serial form a **replicate group**. Per-peak metrics on the group mean by default (`each` = every injection must pass). %RSD of tR, area and height per named peak with fixed limits; the harmonised %RSDmax rule only on %RSD of area (or height when quantified by height). Each member keeps its own evaluation; the group's verdict is the decision | The CDS model; the pharmacopoeia rule applies to responses in assays only (R5, F8) |
| Release of a certificate | **Request** (analyst; number reserved) then **approve** (a registered signatory's Windows login; the printed name comes from the register). Self-approval allowed and recorded, also with a deviation (Q2, decided 2026-12-23); refused only when the "always a second person" setting is on | A typed approver name is a false release record waiting to happen (R1, R10) |
| Certificate storage | `document` (kinds `column_certificate`, `lot_certificate`) + `certificate` with the frozen, language-neutral **payload**, its SHA-256 and a printed verification code; `certificate_test` (one row in 1.4.0); `certificate_file` per language rendition | The payload makes the PDF reproducible and gives verification a hash; languages are renditions, not reissues (R14, R18) |
| Numbering | `cert_number(kind, period, seq)`, `MAX(seq) + 1` under `BEGIN IMMEDIATE`; reserved at request, used at approval or lapsed with the reason; the year is the company time zone's | A gap is never unexplained (F24, R21) |
| One issued certificate per column / per lot | Partial unique indexes. Reissue = same number, revision + 1, the old one `superseded`; void = reason, number never reused | Matches the existing `document.number/revision/supersedes_id` design |
| Templates | `cert_template` + `cert_template_version` (draft -> approved -> retired, approved frozen), assigned per product line, overridable per method version; snapshotted in each payload | A certificate template is a controlled form (ISO 9001 7.5.3) (R11) |
| Lot release criteria | `lot_spec_version` per product line, versioned and frozen like method versions; minimum number of columns; statistics over all tested columns by default, per method version | Release limits must not change with a template edit; a CoA on one column or on passed columns only is biased (R11, R13) |
| Blocking flags | Every doubtful point (ambiguous or unassigned peak, serial conflict, injection gap, wrong instrument, …) blocks the certificate request until acknowledged per row with a reason | Review flags that do not stop automatic issue do not protect anyone (R2, R3, R4) |
| QR codes | In 1.4.0 (an encoder in the package, no dependency), besides the lookup URL as text | The user wants them (Q3, decided 2026-12-23) |
| PDF engine | grid on `cairo_pdf`, reusing the `.rpt_*` helpers of `R/report_pdf.R`; A4 only in 1.4.0; fonts `sans`/`serif` | The Quarto engine is unavailable on the desktop (F28) |
| Batch without a database | The package functions work without a database. The app's Batches page needs one | Certificates, serials and method versions live in the database |
| Excluded and failed injections | Every file of a saved batch is recorded (`batch_item`), including excluded ones (reason required), failed ones (error text) and refused duplicates | Prevents "testing into compliance" (R4) |
| New dependencies | **None.** `pdftools` is used in tests only | `build_desktop.R` puts every `pkg::` found in `R/` into the bundle (F13) |

### Facts checked in the repository (b53d250)

* Specifications today are free text per metric (`rep-spec_*`, `metrics_spec()` in `tab9_report_server.R:968-1022`).
  Nothing evaluates them. The Save dialog shows them and the verdict is chosen by hand (`db_save_server.R:118-134`).
* Peak names are positional: `chrom_detect(pnms = )` attaches names by position, and the app passes `pnms = NA`
  (tab 4 server `:1215`, `NULL` in Target mode `:1225`). `analysis_peak.peak_name` holds only vendor Compound names
  (`lcqc_results_bundle_legacy()`, `analysis_summary.R:290-301`), and `lcqc_results_digest()` hashes it (`:928`); the
  database digest reads it back (`db_analysis.R:1266-1270`). `analysis_peak` is append-only (`db_schema.R:432-435`).
* Metric arguments take peak numbers. `get_current_settings()` stores them in the method settings:
  `perf$res|pv|sepf$peaks1_manual/peaks2_manual`, `perf$retf$t0_peak_index`, `perf$retf$ref`,
  `perf$tplate$t0_peak_index`, `rpr$peak_indices`, `which_pks`, `pnms`, `pcons` (`settings_server.R:327-426`); the
  RRT reference is added by `db_link.R:435`. `LCQC_SETTINGS_HASH_EXCLUDE` (`analysis_summary.R:41-47`) excludes none
  of them.
* Settings reach the `chrom_*` calls only through Shiny inputs: `update_*_inputs()` (`settings_server.R:450-790`)
  and their observers fill the inputs; `detect_mode_params(input, config)` (tab 4:57) and the `chrom_detect` call
  (tab 4:1205-1230) read `input$pdet_mode`, `rej_*`, `apex_pars_*`, `mpts_*`, `crosspts_*`, `sn_win`,
  `blank_state()$data` and `smoothing_temp$smooth`; `user_rt_window` is a closure inside the tab-1 server (:951).
  Tabs 1-8 are 11,791 lines (tab 1 2,346; tab 4 2,724; tab 8 3,267).
* CSV files are read by the app's `read_data()` (`utils/data_loading.R:25`) and `csv_table_start()` (:145), not by the
  package. Shimadzu ASCII, binary and ANDI metadata (Sample Name, Sample ID, Acquired, Instrument) are read by
  `.lcqc_raw_file_metadata(entry)` (`analysis_summary.R:161`), which takes an archive entry.
* `LCQC_ANALYSIS_FORMAT_VERSION <- 1L` in the package (`analysis_file.R:15`, the highest version read; a higher one
  gives `lcqc_analysis_newer`) and, separately, in the app (`session_state.R:38`, what the app writes).
  `lcqc_analysis_file_read()` refuses content without `$state` (`lcqc_analysis_empty`, `analysis_file.R:88`).
* `document` has `number`, `revision`, `status (issued | superseded | void)`, `supersedes_id`, NOT NULL `issued_at`
  and `file_sha256`, a subject CHECK (analysis, column, lot or product, `db_schema.R:372`) and the identity trigger
  `document_identity_frozen`; `document_link.role` has `subject | replicate | reference`. Nothing changes a document's
  status yet.
* Phase 2 only *suggests* a retest relation (`db_analysis.R:240-246`); `v_column_latest` picks the latest by
  `saved_at` among analyses no retest points to (`db_schema.R:396-410`). No retest reason is stored.
* `lcqc_db_set_verdict()` needs a reason only when a verdict already exists (`db_analysis.R:613-633`).
* Lot pickers and filters know only `open | blocked | closed` (`db_columns_server.R:794`, `db_lots_server.R:88`,
  `db_import.R:577`). `lot_property` (PK `lot_id, name`) is overwritten or deleted in place (`db_registry.R:547`) and
  has `method` but no source reference.
* `instrument` has `model`, `serial_no`, `location` and no qualification fields (`db_schema.R:217-228`); `test_mix`
  has `lot_number` and `expires_on`.
* `lcqc_record_manifest()` hashes a fixed field list (`.lcqc_manifest_fields`, `db_codes.R:231`); the only verifier is
  the full check (`db_maint.R:195`).
* `PRAGMA foreign_keys = ON` on every connection (`db_connect.R:290`); writes run under `BEGIN IMMEDIATE` (`:876`).
* Archive kinds are `analysis | document | import | trace` (`db_archive.R:9-28, 58`); `.lcqc_db_status_entity()`
  accepts only registry entities (`db_codes.R:58-62`).
* `db_bg_task()` (`utils/db_pages.R:316-366`) runs one callr worker and delivers one result; no progress channel,
  no cancel.
* Only `db_*.R` files in `utils/`, `ui_modules/` and `server_modules/` are sourced automatically (`app.R:110-116`).
* `build_desktop.R:466-476` adds every `pkg::` and `requireNamespace()` found in `R/` and the app to the bundle.
* `.rpt_geom()` is a fixed A4 geometry (`report_pdf.R:68`).
* Timestamps are `lcqc_now_utc()` = `%Y-%m-%dT%H:%M:%OS3Z` (`db_connect.R:74`), which SQLite's
  `strftime('%Y-%m-%dT%H:%M:%fZ')` reproduces.
* The i18n merge keeps the first file's entry in alphabetical order; the last file today is `zz_db_tables.json`.

---

## 1. Data model

### 1.1 Conventions (additions to Phase 2, 1.1)

All Phase 2 conventions hold: no CHECK on code lists (validated in R, `R/db_codes.R`), statuses through
`status_transition` and triggers, nothing hard-deleted, `lcqc:<code>:` prefixes on trigger errors, every write with
its `event` rows in the same transaction. New:
* Method peaks and specifications belong to one method version and follow its freeze. Template versions and lot
  specification versions have the same draft -> approved -> retired cycle (their transitions are copied from
  `method_version`) and freeze the same way.
* Result-like rows (`evaluation`, `analysis_ident`, `analysis_spec_result`, `replicate_spec_result`, `batch_item`,
  `certificate`, `certificate_test`, `certificate_file`, `lot_property_history`) are append-only by trigger. A
  current-evaluation pointer (`analysis.eval_id`, `replicate_group.eval_id`) only moves forward.
* Identities that print or decide are bound to Windows logins (`signatory`), never to typed names.
* New event entities: `cert_template`, `lot_spec`, `batch`, `replicate_group`, `cert_request`, `signatory`
  (certificates use the existing `document`). New actions: `evaluate`, `amend`, `resolve`, `group`,
  `batch_save`, `reserve`, `lapse`, `request`, `approve`, `reject`, `withdraw`, `issue`, `render`, `supersede`,
  `void`. (No concessions: Q4, decided 2026-12-23.)

### 1.2 DDL (schema version 2, migration `0002_certificates`)

`LCQC_DB_SCHEMA <- 2L`; `.lcqc_db_migrations` gains `list(version = 2L, name = "0002_certificates", min_reader = 1L,
sql = c(<the statements below, one per element>), r = function(con) <sets meta.company_tz to Sys.timezone(), or 'UTC'
when unknown>)`. Everything is additive (new tables, nullable or defaulted columns, indexes, seed rows, re-created
triggers). `min_reader_schema` stays 1 **only if WP0 is in 1.3.0** (1.6, Q7); otherwise it is 2.

*Implementation note (WP1):* `.lcqc_db_sql_0002` in `R/db_schema.R` is the SQL between the markers below as of commit
4b0e1cc (135 statements, generated by the same splitter as `design/phase3_check_ddl.py`). A comment after the `;` of an
`ALTER TABLE` line is an R comment above its element there, because RSQLite warns about text after the statement.
When this DDL changes, regenerate the vector rather than editing it by hand.

<!-- 0002 begin -->

Signatories, templates, lot specifications and new register columns:

```sql
CREATE TABLE signatory (                   -- Windows logins that may approve certificates, deviations and concessions (5.5)
  login        TEXT PRIMARY KEY COLLATE NOCASE CHECK (length(trim(login)) > 0),
  display_name TEXT NOT NULL CHECK (length(trim(display_name)) > 0),   -- printed as the approver; never typed at approval
  title        TEXT,                       -- e.g. 'QC Manager', printed under the name
  title_ru     TEXT,
  title_tr     TEXT,
  status       TEXT NOT NULL DEFAULT 'active',   -- active | retired
  created_at TEXT NOT NULL, created_by TEXT NOT NULL, updated_at TEXT, updated_by TEXT,
  row_version  INTEGER NOT NULL DEFAULT 1
) WITHOUT ROWID;
CREATE TABLE cert_template (               -- a certificate template; its versions hold the layout (5.3)
  template_id INTEGER PRIMARY KEY,
  uid         TEXT NOT NULL UNIQUE DEFAULT (lower(hex(randomblob(16)))),
  name        TEXT NOT NULL COLLATE NOCASE UNIQUE CHECK (length(trim(name)) > 0),
  kind        TEXT NOT NULL DEFAULT 'column',   -- column | lot
  status      TEXT NOT NULL DEFAULT 'active',   -- active | retired
  notes       TEXT,
  created_at TEXT NOT NULL, created_by TEXT NOT NULL, updated_at TEXT, updated_by TEXT,
  row_version INTEGER NOT NULL DEFAULT 1
);
CREATE TABLE cert_template_version (       -- draft -> approved -> retired, as method_version; approved = frozen (5.3)
  tversion_id INTEGER PRIMARY KEY,
  uid         TEXT NOT NULL UNIQUE DEFAULT (lower(hex(randomblob(16)))),
  template_id INTEGER NOT NULL REFERENCES cert_template(template_id),
  version_no  INTEGER NOT NULL CHECK (version_no >= 1),
  status      TEXT NOT NULL DEFAULT 'draft',
  layout_json TEXT NOT NULL,               -- 5.3: company block, languages, sections, statements, lookup, decimals
  logo_sha256 TEXT REFERENCES archive_file(sha256),   -- archive kind 'asset' (PNG/JPEG)
  change_note TEXT,
  approved_at TEXT, approved_by TEXT, retired_at TEXT, retired_by TEXT,
  created_at TEXT NOT NULL, created_by TEXT NOT NULL, updated_at TEXT, updated_by TEXT,
  row_version INTEGER NOT NULL DEFAULT 1,
  UNIQUE (template_id, version_no)
);
CREATE UNIQUE INDEX ux_tversion_approved ON cert_template_version(template_id) WHERE status = 'approved';
CREATE TABLE lot_spec_version (            -- lot release specification of a product line (5.2); frozen once approved
  lspec_id    INTEGER PRIMARY KEY,
  uid         TEXT NOT NULL UNIQUE DEFAULT (lower(hex(randomblob(16)))),
  line_id     INTEGER NOT NULL REFERENCES product_line(line_id),
  version_no  INTEGER NOT NULL CHECK (version_no >= 1),
  status      TEXT NOT NULL DEFAULT 'draft',
  items_json  TEXT NOT NULL,               -- property and statistic items with limits (5.2), validated in R
  method_id   INTEGER REFERENCES test_method(method_id),   -- the test the column statistics come from
  equivalent_versions TEXT,                -- JSON array of method_version uids whose results may be pooled; NULL: one
  basis       TEXT NOT NULL DEFAULT 'tested',   -- tested | passed
  min_columns INTEGER NOT NULL DEFAULT 3 CHECK (min_columns >= 1),
  change_note TEXT,
  approved_at TEXT, approved_by TEXT, retired_at TEXT, retired_by TEXT,
  created_at TEXT NOT NULL, created_by TEXT NOT NULL, updated_at TEXT, updated_by TEXT,
  row_version INTEGER NOT NULL DEFAULT 1,
  UNIQUE (line_id, version_no)
);
CREATE UNIQUE INDEX ux_lspec_approved ON lot_spec_version(line_id) WHERE status = 'approved';
ALTER TABLE product_line ADD COLUMN cert_template_id INTEGER REFERENCES cert_template(template_id);
ALTER TABLE product_line ADD COLUMN lot_template_id INTEGER REFERENCES cert_template(template_id);
ALTER TABLE product ADD COLUMN storage_solvent TEXT;       -- printed on certificates
ALTER TABLE product ADD COLUMN usp_class TEXT;             -- USP L-designation of the phase, e.g. 'L1'
ALTER TABLE instrument ADD COLUMN qualified_until TEXT CHECK (qualified_until IS NULL OR qualified_until GLOB '[0-9][0-9][0-9][0-9]-[0-1][0-9]-[0-3][0-9]');
ALTER TABLE instrument ADD COLUMN qualification_ref TEXT;  -- OQ/PQ report number, printed
CREATE TABLE lot_property_history (        -- every replaced or removed lot_property row (a lot attribute a template may print), written by trigger (5.9)
  lot_id     INTEGER NOT NULL REFERENCES lot(lot_id),
  name       TEXT NOT NULL,
  value_num  REAL,
  value_text TEXT,
  unit       TEXT,
  method     TEXT,
  valid_from TEXT NOT NULL,                -- the old row's updated_at
  changed_at TEXT NOT NULL,                -- when it was replaced or removed
  changed_by TEXT,
  change     TEXT NOT NULL                 -- update | delete
);
CREATE INDEX ix_lot_property_history ON lot_property_history(lot_id, changed_at);
```

Method versions, named peaks and specifications:

```sql
ALTER TABLE method_version ADD COLUMN cert_template_id INTEGER REFERENCES cert_template(template_id);  -- NULL: the line's
ALTER TABLE method_version ADD COLUMN steps TEXT;             -- steps the engine runs (2.1); NULL: derived
ALTER TABLE method_version ADD COLUMN asym_metric TEXT;       -- Tf | As (codes of lcqc_spec_metrics()); NULL: no asymmetry column
ALTER TABLE method_version ADD COLUMN plate_metric TEXT;      -- N_USP | N_TAN | N_EP | N_AH | N_S5 | N_EMG; NULL: none
ALTER TABLE method_version ADD COLUMN plates_per TEXT NOT NULL DEFAULT 'column';   -- column | m | both
ALTER TABLE method_version ADD COLUMN res_metric TEXT;        -- Rs_USP | Rs_TAN | ...; NULL: none
ALTER TABLE method_version ADD COLUMN replicates INTEGER NOT NULL DEFAULT 1 CHECK (replicates BETWEEN 1 AND 20);
ALTER TABLE method_version ADD COLUMN replicate_stat TEXT NOT NULL DEFAULT 'mean';  -- mean | each
ALTER TABLE method_version ADD COLUMN reference_analysis_id INTEGER REFERENCES analysis(analysis_id);   -- frozen basis of rt_dev_ref (2.3)
ALTER TABLE method_version ADD COLUMN unassigned_max_pct REAL CHECK (unassigned_max_pct IS NULL OR unassigned_max_pct >= 0);  -- 2.2; NULL: 0.5
CREATE TABLE method_peak (                 -- the named peak table of a method version (2.2); frozen with the version
  peak_id        INTEGER PRIMARY KEY,
  uid            TEXT NOT NULL UNIQUE DEFAULT (lower(hex(randomblob(16)))),
  lineage_uid    TEXT NOT NULL,            -- the same across versions (copied by copy_from); matches peaks for lot statistics and trends
  version_id     INTEGER NOT NULL REFERENCES method_version(version_id),
  seq            INTEGER NOT NULL CHECK (seq >= 1),     -- peak number on the certificate, and order
  name           TEXT NOT NULL COLLATE NOCASE CHECK (length(trim(name)) > 0),
  name_ru        TEXT,
  name_tr        TEXT,
  role           TEXT NOT NULL DEFAULT 'analyte',       -- void | reference | analyte
  id_by          TEXT NOT NULL DEFAULT 'rt',            -- rt (window in min) | rrt (window in relative retention)
  target         REAL NOT NULL CHECK (target > 0),
  lo             REAL NOT NULL CHECK (lo > 0),
  hi             REAL NOT NULL,
  anchor_id      INTEGER REFERENCES method_peak(peak_id),   -- id_by = 'rrt': the peak the window is relative to
  pick           TEXT NOT NULL DEFAULT 'flag',          -- flag | largest | nearest (several candidates in the window)
  required       INTEGER NOT NULL DEFAULT 1 CHECK (required IN (0,1)),
  on_certificate INTEGER NOT NULL DEFAULT 1 CHECK (on_certificate IN (0,1)),
  conc_text      TEXT,                                  -- printed concentration, e.g. '0.05 mg/mL'
  UNIQUE (version_id, seq),
  UNIQUE (version_id, name),
  UNIQUE (version_id, lineage_uid),
  CHECK (lo <= target AND target <= hi),
  CHECK ((id_by = 'rrt') = (anchor_id IS NOT NULL)),
  CHECK (anchor_id IS NULL OR anchor_id <> peak_id)
);
CREATE UNIQUE INDEX ux_method_peak_void ON method_peak(version_id) WHERE role = 'void';
CREATE UNIQUE INDEX ux_method_peak_ref  ON method_peak(version_id) WHERE role = 'reference';
CREATE INDEX ix_method_peak_lineage ON method_peak(lineage_uid);
CREATE TABLE method_spec (                 -- specifications of a method version (2.3); frozen with the version
  spec_id        INTEGER PRIMARY KEY,
  uid            TEXT NOT NULL UNIQUE DEFAULT (lower(hex(randomblob(16)))),
  version_id     INTEGER NOT NULL REFERENCES method_version(version_id),
  seq            INTEGER NOT NULL CHECK (seq >= 1),
  metric         TEXT NOT NULL,             -- a code of lcqc_spec_metrics() (2.3)
  scope          TEXT NOT NULL,             -- peak | pair | column | replicate
  peak_id        INTEGER REFERENCES method_peak(peak_id),
  peak2_id       INTEGER REFERENCES method_peak(peak_id),
  lower          REAL,
  upper          REAL,
  lower_incl     INTEGER NOT NULL DEFAULT 1 CHECK (lower_incl IN (0,1)),
  upper_incl     INTEGER NOT NULL DEFAULT 1 CHECK (upper_incl IN (0,1)),
  decimals       INTEGER NOT NULL CHECK (decimals BETWEEN 0 AND 6),   -- printed and compared digits (2.3)
  limit_rule     TEXT NOT NULL DEFAULT 'fixed',   -- fixed | rsdmax | jp_reduced (2.4)
  rule_b         REAL CHECK (rule_b IS NULL OR rule_b > 0),           -- rsdmax: B in %
  label          TEXT,
  label_ru       TEXT,
  label_tr       TEXT,
  unit           TEXT,
  severity       TEXT NOT NULL DEFAULT 'release',  -- release (decides the verdict) | info (printed only)
  on_certificate INTEGER NOT NULL DEFAULT 1 CHECK (on_certificate IN (0,1)),
  UNIQUE (version_id, seq),
  CHECK (lower IS NOT NULL OR upper IS NOT NULL OR limit_rule <> 'fixed' OR severity = 'info'),  -- info: limits optional (2026-12-25)
  CHECK (lower IS NULL OR upper IS NULL OR lower <= upper),
  CHECK (limit_rule <> 'rsdmax' OR rule_b IS NOT NULL),
  CHECK (limit_rule <> 'jp_reduced' OR upper IS NOT NULL),
  CHECK (limit_rule = 'fixed' OR (scope = 'replicate' AND metric IN ('rsd_area', 'rsd_height') AND decimals = 2)),
  CHECK (scope NOT IN ('peak', 'replicate') OR (peak_id IS NOT NULL AND peak2_id IS NULL)),
  CHECK (scope <> 'pair' OR (peak_id IS NOT NULL AND peak2_id IS NOT NULL AND peak_id <> peak2_id)),
  CHECK (scope <> 'column' OR (peak_id IS NULL AND peak2_id IS NULL))
);
CREATE INDEX ix_method_spec_version ON method_spec(version_id, seq);
```

Batches, replicate groups, evaluations and the new analysis columns:

```sql
CREATE TABLE batch_run (                   -- one saved batch (4.4); shown as B-000012
  batch_id           INTEGER PRIMARY KEY,
  uid                TEXT NOT NULL UNIQUE,  -- made when the batch starts on the PC; in every file it produced
  method_version_id  INTEGER NOT NULL REFERENCES method_version(version_id),
  settings_sha256    TEXT NOT NULL CHECK (length(settings_sha256) = 64),
  product_id         INTEGER REFERENCES product(product_id),
  lot_id             INTEGER REFERENCES lot(lot_id),
  instrument_id      INTEGER REFERENCES instrument(instrument_id),
  test_mix_id        INTEGER REFERENCES test_mix(test_mix_id),
  analyst            TEXT,
  source             TEXT,                  -- folder as chosen, or 'upload'
  n_files            INTEGER NOT NULL CHECK (n_files >= 1),
  n_columns          INTEGER NOT NULL,
  n_pass             INTEGER NOT NULL DEFAULT 0,
  n_fail             INTEGER NOT NULL DEFAULT 0,
  n_incomplete       INTEGER NOT NULL DEFAULT 0,
  n_excluded         INTEGER NOT NULL DEFAULT 0,
  started_at         TEXT NOT NULL,         -- processing start (UTC)
  processed_on       TEXT,                  -- computer
  lcqc_version       TEXT NOT NULL,
  r_version          TEXT,
  summary_sha256     TEXT REFERENCES archive_file(sha256),       -- batch summary JSON (archive kind 'batch')
  report_document_id INTEGER REFERENCES document(document_id),   -- batch_report PDF
  status             TEXT NOT NULL DEFAULT 'saving',  -- saving | saved | abandoned
  comment            TEXT,
  created_at TEXT NOT NULL, created_by TEXT NOT NULL, updated_at TEXT, updated_by TEXT,
  row_version        INTEGER NOT NULL DEFAULT 1
);
CREATE INDEX ix_batch_lot     ON batch_run(lot_id, started_at);
CREATE INDEX ix_batch_version ON batch_run(method_version_id);
CREATE TABLE replicate_group (             -- injections of one column evaluated together (2.4); shown as G-000034
  group_id          INTEGER PRIMARY KEY,
  uid               TEXT NOT NULL UNIQUE DEFAULT (lower(hex(randomblob(16)))),
  column_id         INTEGER NOT NULL REFERENCES lc_column(column_id),
  method_version_id INTEGER NOT NULL REFERENCES method_version(version_id),
  batch_id          INTEGER REFERENCES batch_run(batch_id),
  n                 INTEGER NOT NULL CHECK (n >= 2),
  members           TEXT NOT NULL,         -- JSON array of the member analysis uids in injection order
  stats_json        TEXT NOT NULL,         -- per named peak and quantity: n, mean, sd, rsd, min, max
  eval_id           INTEGER,               -- the current evaluation (set in the same transaction)
  auto_verdict      TEXT,                  -- pass | fail | incomplete: of the current evaluation
  verdict           TEXT CHECK (verdict IN ('pass','fail')),   -- the group's decision; members carry it (2.4)
  verdict_source    TEXT,                  -- auto | override
  verdict_by        TEXT,
  verdict_at        TEXT,
  verdict_reason    TEXT,
  record_sha256     TEXT NOT NULL CHECK (length(record_sha256) = 64),   -- 1.5
  invalidated_at    TEXT,
  invalidated_by    TEXT,
  invalid_reason    TEXT,
  created_at TEXT NOT NULL, created_by TEXT NOT NULL, updated_at TEXT, updated_by TEXT,
  row_version       INTEGER NOT NULL DEFAULT 1,
  CHECK ((invalidated_at IS NULL) = (invalid_reason IS NULL))
);
CREATE INDEX ix_group_column ON replicate_group(column_id);
CREATE TABLE evaluation (                  -- one evaluation of an analysis or a group against a method version (2.3)
  eval_id      INTEGER PRIMARY KEY,
  uid          TEXT NOT NULL UNIQUE DEFAULT (lower(hex(randomblob(16)))),
  analysis_id  INTEGER REFERENCES analysis(analysis_id),
  group_id     INTEGER REFERENCES replicate_group(group_id),
  eval_no      INTEGER NOT NULL CHECK (eval_no >= 1),   -- 1, 2, ... per analysis or group; the highest is current
  version_id   INTEGER NOT NULL REFERENCES method_version(version_id),
  cause        TEXT NOT NULL,             -- record | evaluate | amend | resolve | group
  run_values   TEXT,                      -- JSON of the per-run values used, e.g. {"bp": 165, "bp_unit": "bar"}
  ident_choice TEXT,                      -- JSON {method peak uid: peak_no} chosen by hand (cause 'resolve')
  flags        TEXT,                      -- JSON array of flag codes (4.3)
  acks         TEXT,                      -- JSON {flag: reason} acknowledged when saved
  reason       TEXT,                      -- required for evaluate (when a verdict exists), amend and resolve
  auto_verdict TEXT NOT NULL,             -- pass | fail | incomplete
  results_sha256 TEXT NOT NULL CHECK (length(results_sha256) = 64),   -- identification + spec rows, canonical (1.5)
  evaluated_at TEXT NOT NULL,
  evaluated_by TEXT NOT NULL,
  lcqc_version TEXT NOT NULL,
  CHECK ((analysis_id IS NULL) <> (group_id IS NULL)),
  UNIQUE (analysis_id, eval_no),
  UNIQUE (group_id, eval_no)
);
ALTER TABLE analysis ADD COLUMN batch_id INTEGER REFERENCES batch_run(batch_id);
ALTER TABLE analysis ADD COLUMN group_id INTEGER REFERENCES replicate_group(group_id);
ALTER TABLE analysis ADD COLUMN injection_no INTEGER CHECK (injection_no IS NULL OR injection_no >= 1);
ALTER TABLE analysis ADD COLUMN eval_id INTEGER REFERENCES evaluation(eval_id);   -- the current evaluation; NULL: none
ALTER TABLE analysis ADD COLUMN auto_verdict TEXT;        -- of the current evaluation: pass | fail | incomplete
ALTER TABLE analysis ADD COLUMN verdict_source TEXT;      -- auto | manual | override | group (NULL before 1.4.0)
ALTER TABLE analysis ADD COLUMN retest_reason TEXT;       -- code of retest_reason (2.4); required with retest_of from 1.4.0
ALTER TABLE analysis ADD COLUMN manifest_version INTEGER NOT NULL DEFAULT 1;   -- 1.5
CREATE INDEX ix_analysis_batch ON analysis(batch_id) WHERE batch_id IS NOT NULL;
CREATE INDEX ix_analysis_group ON analysis(group_id) WHERE group_id IS NOT NULL;
CREATE TABLE batch_item (                  -- every file of a saved batch, excluded and failed ones included (4.5)
  batch_id      INTEGER NOT NULL REFERENCES batch_run(batch_id),
  seq           INTEGER NOT NULL,
  file_name     TEXT NOT NULL,
  raw_sha256    TEXT NOT NULL CHECK (length(raw_sha256) = 64),
  sample_name   TEXT,
  sample_id     TEXT,
  acquired_at   TEXT,                      -- injection time as lcqc_acquired_utc() gives it
  sequence_no   TEXT,                      -- vial / injection / sequence position when the format has it (4.1)
  serial_text   TEXT,                      -- the serial used
  serial_source TEXT,                      -- pasted | sample_id | sample_name | file_name | chosen
  serial_candidates TEXT,                  -- JSON {pasted, sample_id, sample_name, file_name}: every source as resolved
  column_id     INTEGER REFERENCES lc_column(column_id),
  group_id      INTEGER REFERENCES replicate_group(group_id),
  injection_no  INTEGER,
  role          TEXT NOT NULL DEFAULT 'test',   -- test | blank
  state         TEXT NOT NULL,             -- saved | excluded | error
  source        TEXT,                      -- engine | app (a row processed by hand, linked by raw SHA-256, 4.3)
  analysis_id   INTEGER REFERENCES analysis(analysis_id),
  flags         TEXT,                      -- JSON array of flag codes (4.3)
  acks          TEXT,                      -- JSON {flag: reason}: blocking flags acknowledged in the review
  reason        TEXT,                      -- why excluded, or the processing error
  PRIMARY KEY (batch_id, seq),
  CHECK ((state = 'saved') = (analysis_id IS NOT NULL)),
  CHECK (state <> 'excluded' OR reason IS NOT NULL)
) WITHOUT ROWID;
CREATE INDEX ix_batch_item_analysis ON batch_item(analysis_id) WHERE analysis_id IS NOT NULL;
CREATE INDEX ix_batch_item_raw      ON batch_item(raw_sha256);
```

Identification and specification results (append-only, keyed by evaluation):

```sql
CREATE TABLE analysis_ident (              -- which detected peak each method peak was given (2.2)
  eval_id      INTEGER NOT NULL REFERENCES evaluation(eval_id),
  peak_id      INTEGER NOT NULL REFERENCES method_peak(peak_id),
  peak_no      INTEGER,                    -- NULL: not found
  n_candidates INTEGER NOT NULL CHECK (n_candidates >= 0),
  flag         TEXT,                       -- NULL | missing | optional_absent | ambiguous | contested | anchor_missing | resolved
  PRIMARY KEY (eval_id, peak_id)
) WITHOUT ROWID;
CREATE TABLE analysis_spec_result (        -- one row per specification of an analysis evaluation (2.3)
  eval_id       INTEGER NOT NULL REFERENCES evaluation(eval_id),
  spec_id       INTEGER NOT NULL REFERENCES method_spec(spec_id),
  value         REAL,                      -- unrounded
  value_printed TEXT,                      -- rounded to the spec's decimals, as compared; '.' decimal (formatted per language when printed)
  limit_lower   REAL,                      -- effective limits (computed for rsdmax / jp_reduced)
  limit_upper   REAL,
  pass          INTEGER CHECK (pass IN (0,1)),   -- NULL: not evaluated (see problem)
  problem       TEXT,                      -- missing_peak | optional_absent | ambiguous | no_value | rsd_n | no_reference
  detail        TEXT,                      -- JSON, e.g. {"n":5,"B":2,"t":2.132} or {"reference":"A-000101"}
  PRIMARY KEY (eval_id, spec_id)
) WITHOUT ROWID;
CREATE TABLE replicate_spec_result (       -- the specifications of a group evaluation (2.4); same columns
  eval_id       INTEGER NOT NULL REFERENCES evaluation(eval_id),
  spec_id       INTEGER NOT NULL REFERENCES method_spec(spec_id),
  value         REAL,
  value_printed TEXT,
  limit_lower   REAL,
  limit_upper   REAL,
  pass          INTEGER CHECK (pass IN (0,1)),
  problem       TEXT,
  detail        TEXT,
  PRIMARY KEY (eval_id, spec_id)
) WITHOUT ROWID;
CREATE VIEW v_analysis_peak_named AS        -- named peaks of the current evaluation (2.2); peak_name stays the vendor's
SELECT a.analysis_id, a.column_id, e.eval_id, e.version_id, mp.peak_id, mp.lineage_uid, mp.seq, mp.name, mp.role,
       i.peak_no, i.flag, p.rt, p.height, p.area, p.area_pct
  FROM analysis a
  JOIN evaluation e     ON e.eval_id = a.eval_id
  JOIN analysis_ident i ON i.eval_id = e.eval_id
  JOIN method_peak mp   ON mp.peak_id = i.peak_id
  LEFT JOIN analysis_peak p ON p.analysis_id = a.analysis_id AND p.peak_no = i.peak_no;
```

Certificates, requests and numbering:

```sql
CREATE TABLE cert_number (                 -- every number ever handed out; a gap is always explained (5.4)
  kind          TEXT NOT NULL,             -- column_certificate | lot_certificate
  period        TEXT NOT NULL,             -- '2027' when the format has {YYYY}/{YY} (company time zone), else ''
  seq           INTEGER NOT NULL CHECK (seq >= 1),   -- MAX(seq) + 1 within (kind, period), under BEGIN IMMEDIATE
  number        TEXT NOT NULL,
  reserved_at   TEXT NOT NULL,
  reserved_by   TEXT NOT NULL,
  computer      TEXT,
  document_id   INTEGER REFERENCES document(document_id),   -- set when the certificate is issued
  lapsed_at     TEXT,                      -- reserved but never issued
  lapsed_reason TEXT,
  PRIMARY KEY (kind, number),
  UNIQUE (kind, period, seq),
  CHECK (document_id IS NULL OR lapsed_at IS NULL),
  CHECK ((lapsed_at IS NULL) = (lapsed_reason IS NULL))
) WITHOUT ROWID;
CREATE TABLE cert_request (                -- a certificate asked for and waiting for approval (5.5)
  request_id    INTEGER PRIMARY KEY,
  uid           TEXT NOT NULL UNIQUE DEFAULT (lower(hex(randomblob(16)))),
  kind          TEXT NOT NULL,             -- column_certificate | lot_certificate
  number        TEXT NOT NULL,             -- reserved when asked for
  revision      INTEGER NOT NULL DEFAULT 0,
  supersedes_id INTEGER REFERENCES document(document_id),   -- a reissue
  column_id     INTEGER REFERENCES lc_column(column_id),
  lot_id        INTEGER REFERENCES lot(lot_id),
  tversion_id   INTEGER NOT NULL REFERENCES cert_template_version(tversion_id),
  lspec_id      INTEGER REFERENCES lot_spec_version(lspec_id),
  langs         TEXT NOT NULL,             -- renditions asked for, comma-separated: 'en', 'en,ru', 'en+ru'
  basis_json    TEXT NOT NULL,             -- uids of the analyses / groups / evaluations / reference; checked again at approval
  acks          TEXT,                      -- JSON {flag: reason} for blocking flags not acknowledged at save
  deviation_ref TEXT,                      -- 5.5 rule 4
  deviation_reason TEXT,
  reason        TEXT,                      -- why (reissue; re-certifying a shipped column)
  requested_at  TEXT NOT NULL,
  requested_by  TEXT NOT NULL,             -- login
  status        TEXT NOT NULL DEFAULT 'pending',   -- pending | approved | rejected | withdrawn
  decided_at    TEXT,
  decided_by    TEXT,                      -- login
  decision_reason TEXT,
  document_id   INTEGER REFERENCES document(document_id),
  row_version   INTEGER NOT NULL DEFAULT 1,
  CHECK ((column_id IS NULL) <> (lot_id IS NULL)),
  CHECK ((deviation_ref IS NULL) = (deviation_reason IS NULL)),
  CHECK ((status = 'approved') = (document_id IS NOT NULL))
);
CREATE UNIQUE INDEX ux_request_column ON cert_request(column_id) WHERE status = 'pending' AND column_id IS NOT NULL;
CREATE UNIQUE INDEX ux_request_lot    ON cert_request(lot_id)    WHERE status = 'pending' AND lot_id IS NOT NULL;
CREATE UNIQUE INDEX ux_request_number ON cert_request(kind, number, revision);
CREATE TABLE certificate (                 -- the certificate part of a document of kind *_certificate (5.6)
  document_id       INTEGER PRIMARY KEY REFERENCES document(document_id),
  request_id        INTEGER NOT NULL UNIQUE REFERENCES cert_request(request_id),
  tversion_id       INTEGER NOT NULL REFERENCES cert_template_version(tversion_id),
  lspec_id          INTEGER REFERENCES lot_spec_version(lspec_id),
  test_date         TEXT,                  -- injection date of the (first) analysis, company time zone, date only
  analyst           TEXT,
  requested_by      TEXT NOT NULL,         -- login
  approved_by       TEXT NOT NULL,         -- login (a signatory)
  approved_name     TEXT NOT NULL,         -- signatory display name at approval, printed
  approved_at       TEXT NOT NULL,         -- = document.issued_at = payload issued_at
  self_approved     INTEGER NOT NULL CHECK (self_approved IN (0,1)),
  deviation_ref     TEXT,
  deviation_reason  TEXT,
  payload_json      TEXT NOT NULL,         -- canonical JSON of everything printed, all languages (5.6)
  payload_sha256    TEXT NOT NULL UNIQUE CHECK (length(payload_sha256) = 64),
  verify_code       TEXT NOT NULL UNIQUE   -- 'XXXX-XXXX-XX' from payload_sha256, printed
);
CREATE TABLE certificate_test (            -- the tests a certificate rests on; 1.4.0 writes one row (5.6)
  document_id       INTEGER NOT NULL REFERENCES document(document_id),
  seq               INTEGER NOT NULL CHECK (seq >= 1),
  method_version_id INTEGER NOT NULL REFERENCES method_version(version_id),
  analysis_id       INTEGER REFERENCES analysis(analysis_id),
  group_id          INTEGER REFERENCES replicate_group(group_id),
  eval_id           INTEGER NOT NULL REFERENCES evaluation(eval_id),
  PRIMARY KEY (document_id, seq),
  CHECK ((analysis_id IS NULL) <> (group_id IS NULL))
) WITHOUT ROWID;
CREATE TABLE certificate_file (            -- one PDF per language rendition of the same number and revision (5.6)
  document_id INTEGER NOT NULL REFERENCES document(document_id),
  lang        TEXT NOT NULL,               -- en | ru | tr | en+ru | en+tr | ru+en | tr+en
  sha256      TEXT NOT NULL UNIQUE REFERENCES archive_file(sha256),
  created_at  TEXT NOT NULL,
  created_by  TEXT NOT NULL,
  PRIMARY KEY (document_id, lang)
) WITHOUT ROWID;
CREATE UNIQUE INDEX ux_doc_column_cert ON document(column_id) WHERE kind = 'column_certificate' AND status = 'issued';
CREATE UNIQUE INDEX ux_doc_lot_cert    ON document(lot_id)    WHERE kind = 'lot_certificate'    AND status = 'issued';
CREATE INDEX ix_doc_number ON document(number) WHERE number IS NOT NULL;
CREATE VIEW v_certificate_basis AS          -- 5.9: an issued certificate whose basis changed has changed > 0
SELECT d.document_id, d.kind, d.number, d.revision, d.column_id, d.lot_id, d.issued_at,
       (SELECT COUNT(*) FROM document_link l JOIN analysis a ON a.analysis_id = l.entity_id
         WHERE l.document_id = d.document_id AND l.entity = 'analysis' AND l.role IN ('subject', 'replicate', 'basis')
           AND (a.invalidated_at IS NOT NULL OR a.verdict IS NOT 'pass'
                OR EXISTS (SELECT 1 FROM analysis b WHERE b.reprocess_of = a.analysis_id AND b.invalidated_at IS NULL)))
         AS n_analyses_changed,
       CASE WHEN d.kind = 'column_certificate' THEN
         (SELECT COUNT(*) FROM v_column_latest v
           WHERE v.column_id = d.column_id
             AND (v.analysis_id IS NULL OR NOT EXISTS (SELECT 1 FROM document_link l
                   WHERE l.document_id = d.document_id AND l.entity = 'analysis' AND l.entity_id = v.analysis_id
                     AND l.role IN ('subject', 'replicate'))))
       ELSE
         (SELECT COUNT(*) FROM document_link c JOIN v_column_latest v ON v.column_id = c.entity_id
           WHERE c.document_id = d.document_id AND c.entity = 'column' AND c.role = 'subject'
             AND (v.analysis_id IS NULL OR NOT EXISTS (SELECT 1 FROM document_link l
                   WHERE l.document_id = d.document_id AND l.entity = 'analysis' AND l.entity_id = v.analysis_id
                     AND l.role = 'basis')))
       END AS n_deciders_moved,
       CASE WHEN d.kind = 'lot_certificate' THEN
         (SELECT COUNT(*) FROM lot_property_history h WHERE h.lot_id = d.lot_id AND h.changed_at > d.issued_at)
       ELSE 0 END AS n_properties_changed
  FROM document d
 WHERE d.kind IN ('column_certificate', 'lot_certificate') AND d.status = 'issued';
```

Triggers (re-created ones first):

```sql
DROP TRIGGER method_version_frozen;
CREATE TRIGGER method_version_frozen BEFORE UPDATE ON method_version
WHEN OLD.status <> 'draft' AND (NEW.settings_json IS NOT OLD.settings_json OR NEW.settings_sha256 IS NOT OLD.settings_sha256
  OR NEW.conditions_json IS NOT OLD.conditions_json OR NEW.method_id IS NOT OLD.method_id OR NEW.version_no IS NOT OLD.version_no
  OR NEW.cert_template_id IS NOT OLD.cert_template_id OR NEW.steps IS NOT OLD.steps OR NEW.asym_metric IS NOT OLD.asym_metric
  OR NEW.plate_metric IS NOT OLD.plate_metric OR NEW.plates_per IS NOT OLD.plates_per OR NEW.res_metric IS NOT OLD.res_metric
  OR NEW.replicates IS NOT OLD.replicates OR NEW.replicate_stat IS NOT OLD.replicate_stat
  OR NEW.reference_analysis_id IS NOT OLD.reference_analysis_id OR NEW.unassigned_max_pct IS NOT OLD.unassigned_max_pct)
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: an approved or retired method version cannot be changed'); END;
DROP TRIGGER analysis_identity_frozen;
CREATE TRIGGER analysis_identity_frozen
BEFORE UPDATE OF uid, file_sha256, settings_sha256, saved_at, saved_by, lcqc_version, format_version, origin,
                 created_at, created_by, batch_id ON analysis
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: the identity of a saved analysis cannot be changed'); END;
CREATE TRIGGER analysis_manifest_forward BEFORE UPDATE OF manifest_version ON analysis
WHEN NEW.manifest_version < OLD.manifest_version
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: the manifest version of an analysis only goes forward'); END;
CREATE TRIGGER analysis_group_move BEFORE UPDATE OF group_id ON analysis
WHEN OLD.group_id IS NOT NULL AND NEW.group_id IS NOT OLD.group_id
 AND (SELECT invalidated_at FROM replicate_group WHERE group_id = OLD.group_id) IS NULL
BEGIN SELECT RAISE(ABORT, 'lcqc:grouped: an analysis leaves a replicate group only when the group is invalidated'); END;
CREATE TRIGGER analysis_eval_forward BEFORE UPDATE OF eval_id ON analysis
WHEN NEW.eval_id IS NULL OR (SELECT analysis_id FROM evaluation WHERE eval_id = NEW.eval_id) IS NOT NEW.analysis_id
  OR (OLD.eval_id IS NOT NULL AND (SELECT eval_no FROM evaluation WHERE eval_id = NEW.eval_id)
                                  <= (SELECT eval_no FROM evaluation WHERE eval_id = OLD.eval_id))
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: the current evaluation only moves to a newer evaluation of the same analysis'); END;
CREATE TRIGGER group_eval_forward BEFORE UPDATE OF eval_id ON replicate_group
WHEN NEW.eval_id IS NULL OR (SELECT group_id FROM evaluation WHERE eval_id = NEW.eval_id) IS NOT NEW.group_id
  OR (OLD.eval_id IS NOT NULL AND (SELECT eval_no FROM evaluation WHERE eval_id = NEW.eval_id)
                                  <= (SELECT eval_no FROM evaluation WHERE eval_id = OLD.eval_id))
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: the current evaluation only moves to a newer evaluation of the same group'); END;
CREATE TRIGGER method_peak_frozen_ins BEFORE INSERT ON method_peak
WHEN (SELECT status FROM method_version WHERE version_id = NEW.version_id) IS NOT 'draft'
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: the peaks of an approved or retired method version cannot be changed'); END;
CREATE TRIGGER method_peak_frozen_upd BEFORE UPDATE ON method_peak
WHEN (SELECT status FROM method_version WHERE version_id = OLD.version_id) IS NOT 'draft'
  OR NEW.version_id IS NOT OLD.version_id OR NEW.uid IS NOT OLD.uid OR NEW.lineage_uid IS NOT OLD.lineage_uid
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: the peaks of an approved or retired method version cannot be changed'); END;
CREATE TRIGGER method_peak_frozen_del BEFORE DELETE ON method_peak
WHEN (SELECT status FROM method_version WHERE version_id = OLD.version_id) IS NOT 'draft'
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: the peaks of an approved or retired method version cannot be changed'); END;
CREATE TRIGGER method_peak_anchor BEFORE INSERT ON method_peak
WHEN NEW.anchor_id IS NOT NULL AND (SELECT version_id FROM method_peak WHERE peak_id = NEW.anchor_id) IS NOT NEW.version_id
BEGIN SELECT RAISE(ABORT, 'lcqc:spec_peak: the anchor must be a peak of the same method version'); END;
CREATE TRIGGER method_peak_anchor_upd BEFORE UPDATE OF anchor_id ON method_peak
WHEN NEW.anchor_id IS NOT NULL AND (SELECT version_id FROM method_peak WHERE peak_id = NEW.anchor_id) IS NOT NEW.version_id
BEGIN SELECT RAISE(ABORT, 'lcqc:spec_peak: the anchor must be a peak of the same method version'); END;
CREATE TRIGGER method_spec_frozen_ins BEFORE INSERT ON method_spec
WHEN (SELECT status FROM method_version WHERE version_id = NEW.version_id) IS NOT 'draft'
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: the specifications of an approved or retired method version cannot be changed'); END;
CREATE TRIGGER method_spec_frozen_upd BEFORE UPDATE ON method_spec
WHEN (SELECT status FROM method_version WHERE version_id = OLD.version_id) IS NOT 'draft' OR NEW.version_id IS NOT OLD.version_id
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: the specifications of an approved or retired method version cannot be changed'); END;
CREATE TRIGGER method_spec_frozen_del BEFORE DELETE ON method_spec
WHEN (SELECT status FROM method_version WHERE version_id = OLD.version_id) IS NOT 'draft'
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: the specifications of an approved or retired method version cannot be changed'); END;
CREATE TRIGGER method_spec_peaks BEFORE INSERT ON method_spec
WHEN (NEW.peak_id IS NOT NULL AND (SELECT version_id FROM method_peak WHERE peak_id = NEW.peak_id) IS NOT NEW.version_id)
  OR (NEW.peak2_id IS NOT NULL AND (SELECT version_id FROM method_peak WHERE peak_id = NEW.peak2_id) IS NOT NEW.version_id)
BEGIN SELECT RAISE(ABORT, 'lcqc:spec_peak: a specification must name peaks of its own method version'); END;
CREATE TRIGGER method_spec_peaks_upd BEFORE UPDATE OF peak_id, peak2_id ON method_spec
WHEN (NEW.peak_id IS NOT NULL AND (SELECT version_id FROM method_peak WHERE peak_id = NEW.peak_id) IS NOT NEW.version_id)
  OR (NEW.peak2_id IS NOT NULL AND (SELECT version_id FROM method_peak WHERE peak_id = NEW.peak2_id) IS NOT NEW.version_id)
BEGIN SELECT RAISE(ABORT, 'lcqc:spec_peak: a specification must name peaks of its own method version'); END;
CREATE TRIGGER tversion_frozen BEFORE UPDATE ON cert_template_version
WHEN OLD.status <> 'draft' AND (NEW.layout_json IS NOT OLD.layout_json OR NEW.logo_sha256 IS NOT OLD.logo_sha256
  OR NEW.template_id IS NOT OLD.template_id OR NEW.version_no IS NOT OLD.version_no)
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: an approved or retired template version cannot be changed'); END;
CREATE TRIGGER tversion_status_ins BEFORE INSERT ON cert_template_version
WHEN NOT EXISTS (SELECT 1 FROM status_transition WHERE entity = 'template_version' AND from_status = '' AND to_status = NEW.status)
BEGIN SELECT RAISE(ABORT, 'lcqc:status_initial: status not allowed'); END;
CREATE TRIGGER tversion_status_upd BEFORE UPDATE OF status ON cert_template_version
WHEN OLD.status <> NEW.status AND NOT EXISTS (SELECT 1 FROM status_transition
      WHERE entity = 'template_version' AND from_status = OLD.status AND to_status = NEW.status)
BEGIN SELECT RAISE(ABORT, 'lcqc:status_change: status change not allowed'); END;
CREATE TRIGGER tversion_no_delete BEFORE DELETE ON cert_template_version
BEGIN SELECT RAISE(ABORT, 'lcqc:no_delete: records are never deleted; retire them'); END;
CREATE TRIGGER lspec_frozen BEFORE UPDATE ON lot_spec_version
WHEN OLD.status <> 'draft' AND (NEW.items_json IS NOT OLD.items_json OR NEW.line_id IS NOT OLD.line_id
  OR NEW.version_no IS NOT OLD.version_no OR NEW.method_id IS NOT OLD.method_id
  OR NEW.equivalent_versions IS NOT OLD.equivalent_versions OR NEW.basis IS NOT OLD.basis OR NEW.min_columns IS NOT OLD.min_columns)
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: an approved or retired lot specification cannot be changed'); END;
CREATE TRIGGER lspec_status_ins BEFORE INSERT ON lot_spec_version
WHEN NOT EXISTS (SELECT 1 FROM status_transition WHERE entity = 'lot_spec_version' AND from_status = '' AND to_status = NEW.status)
BEGIN SELECT RAISE(ABORT, 'lcqc:status_initial: status not allowed'); END;
CREATE TRIGGER lspec_status_upd BEFORE UPDATE OF status ON lot_spec_version
WHEN OLD.status <> NEW.status AND NOT EXISTS (SELECT 1 FROM status_transition
      WHERE entity = 'lot_spec_version' AND from_status = OLD.status AND to_status = NEW.status)
BEGIN SELECT RAISE(ABORT, 'lcqc:status_change: status change not allowed'); END;
CREATE TRIGGER lspec_no_delete BEFORE DELETE ON lot_spec_version
BEGIN SELECT RAISE(ABORT, 'lcqc:no_delete: records are never deleted; retire them'); END;
CREATE TRIGGER cert_template_no_delete BEFORE DELETE ON cert_template
BEGIN SELECT RAISE(ABORT, 'lcqc:no_delete: records are never deleted; retire them'); END;
CREATE TRIGGER cert_template_status_upd BEFORE UPDATE OF status ON cert_template
WHEN OLD.status <> NEW.status AND NOT EXISTS (SELECT 1 FROM status_transition
      WHERE entity = 'record' AND from_status = OLD.status AND to_status = NEW.status)
BEGIN SELECT RAISE(ABORT, 'lcqc:status_change: status change not allowed'); END;
CREATE TRIGGER signatory_no_delete BEFORE DELETE ON signatory
BEGIN SELECT RAISE(ABORT, 'lcqc:no_delete: records are never deleted; retire them'); END;
CREATE TRIGGER signatory_login_frozen BEFORE UPDATE OF login ON signatory
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: a signatory login cannot be changed; retire it and add the new one'); END;
CREATE TRIGGER signatory_status_upd BEFORE UPDATE OF status ON signatory
WHEN OLD.status <> NEW.status AND NOT EXISTS (SELECT 1 FROM status_transition
      WHERE entity = 'record' AND from_status = OLD.status AND to_status = NEW.status)
BEGIN SELECT RAISE(ABORT, 'lcqc:status_change: status change not allowed'); END;
CREATE TRIGGER lot_property_keep_upd AFTER UPDATE ON lot_property
BEGIN INSERT INTO lot_property_history (lot_id, name, value_num, value_text, unit, method,
                                        valid_from, changed_at, changed_by, change)
      VALUES (OLD.lot_id, OLD.name, OLD.value_num, OLD.value_text, OLD.unit, OLD.method,
              OLD.updated_at, NEW.updated_at, NEW.updated_by, 'update'); END;
CREATE TRIGGER lot_property_keep_del AFTER DELETE ON lot_property
BEGIN INSERT INTO lot_property_history (lot_id, name, value_num, value_text, unit, method,
                                        valid_from, changed_at, changed_by, change)
      VALUES (OLD.lot_id, OLD.name, OLD.value_num, OLD.value_text, OLD.unit, OLD.method,
              OLD.updated_at, strftime('%Y-%m-%dT%H:%M:%fZ', 'now'), NULL, 'delete'); END;
CREATE TRIGGER lot_property_history_no_update BEFORE UPDATE ON lot_property_history
BEGIN SELECT RAISE(ABORT, 'lcqc:results_immutable: property history cannot be changed'); END;
CREATE TRIGGER lot_property_history_no_delete BEFORE DELETE ON lot_property_history
BEGIN SELECT RAISE(ABORT, 'lcqc:results_immutable: property history cannot be deleted'); END;
CREATE TRIGGER evaluation_no_update BEFORE UPDATE ON evaluation
BEGIN SELECT RAISE(ABORT, 'lcqc:results_immutable: saved results cannot be changed'); END;
CREATE TRIGGER evaluation_no_delete BEFORE DELETE ON evaluation
BEGIN SELECT RAISE(ABORT, 'lcqc:results_immutable: saved results cannot be deleted'); END;
CREATE TRIGGER analysis_ident_no_update BEFORE UPDATE ON analysis_ident
BEGIN SELECT RAISE(ABORT, 'lcqc:results_immutable: saved results cannot be changed'); END;
CREATE TRIGGER analysis_ident_no_delete BEFORE DELETE ON analysis_ident
BEGIN SELECT RAISE(ABORT, 'lcqc:results_immutable: saved results cannot be deleted'); END;
CREATE TRIGGER analysis_spec_result_no_update BEFORE UPDATE ON analysis_spec_result
BEGIN SELECT RAISE(ABORT, 'lcqc:results_immutable: saved results cannot be changed'); END;
CREATE TRIGGER analysis_spec_result_no_delete BEFORE DELETE ON analysis_spec_result
BEGIN SELECT RAISE(ABORT, 'lcqc:results_immutable: saved results cannot be deleted'); END;
CREATE TRIGGER replicate_spec_result_no_update BEFORE UPDATE ON replicate_spec_result
BEGIN SELECT RAISE(ABORT, 'lcqc:results_immutable: saved results cannot be changed'); END;
CREATE TRIGGER replicate_spec_result_no_delete BEFORE DELETE ON replicate_spec_result
BEGIN SELECT RAISE(ABORT, 'lcqc:results_immutable: saved results cannot be deleted'); END;
CREATE TRIGGER replicate_group_frozen
BEFORE UPDATE OF uid, column_id, method_version_id, batch_id, n, members, stats_json, created_at, created_by ON replicate_group
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: a replicate group cannot be changed; invalidate it and form a new one'); END;
CREATE TRIGGER replicate_group_no_revalidate BEFORE UPDATE OF invalidated_at ON replicate_group
WHEN OLD.invalidated_at IS NOT NULL
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: an invalidation cannot be undone'); END;
CREATE TRIGGER replicate_group_no_delete BEFORE DELETE ON replicate_group
BEGIN SELECT RAISE(ABORT, 'lcqc:no_delete: replicate groups cannot be deleted; invalidate them'); END;
CREATE TRIGGER batch_item_no_update BEFORE UPDATE ON batch_item
BEGIN SELECT RAISE(ABORT, 'lcqc:results_immutable: a saved batch cannot be changed'); END;
CREATE TRIGGER batch_item_no_delete BEFORE DELETE ON batch_item
BEGIN SELECT RAISE(ABORT, 'lcqc:results_immutable: a saved batch cannot be changed'); END;
CREATE TRIGGER batch_run_no_delete BEFORE DELETE ON batch_run
BEGIN SELECT RAISE(ABORT, 'lcqc:no_delete: batches cannot be deleted; abandon them'); END;
CREATE TRIGGER batch_run_frozen
BEFORE UPDATE OF uid, method_version_id, settings_sha256, started_at, lcqc_version, created_at, created_by ON batch_run
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: the identity of a batch cannot be changed'); END;
CREATE TRIGGER batch_status_ins BEFORE INSERT ON batch_run
WHEN NOT EXISTS (SELECT 1 FROM status_transition WHERE entity = 'batch' AND from_status = '' AND to_status = NEW.status)
BEGIN SELECT RAISE(ABORT, 'lcqc:status_initial: status not allowed'); END;
CREATE TRIGGER batch_status_upd BEFORE UPDATE OF status ON batch_run
WHEN OLD.status <> NEW.status AND NOT EXISTS (SELECT 1 FROM status_transition
      WHERE entity = 'batch' AND from_status = OLD.status AND to_status = NEW.status)
BEGIN SELECT RAISE(ABORT, 'lcqc:status_change: status change not allowed'); END;
CREATE TRIGGER cert_request_frozen
BEFORE UPDATE OF uid, kind, number, revision, supersedes_id, column_id, lot_id, tversion_id, lspec_id, langs, basis_json,
                 acks, deviation_ref, deviation_reason, reason, requested_at, requested_by ON cert_request
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: a certificate request cannot be changed; withdraw it and ask again'); END;
CREATE TRIGGER cert_request_status_ins BEFORE INSERT ON cert_request
WHEN NOT EXISTS (SELECT 1 FROM status_transition WHERE entity = 'cert_request' AND from_status = '' AND to_status = NEW.status)
BEGIN SELECT RAISE(ABORT, 'lcqc:status_initial: status not allowed'); END;
CREATE TRIGGER cert_request_status_upd BEFORE UPDATE OF status ON cert_request
WHEN OLD.status <> NEW.status AND NOT EXISTS (SELECT 1 FROM status_transition
      WHERE entity = 'cert_request' AND from_status = OLD.status AND to_status = NEW.status)
BEGIN SELECT RAISE(ABORT, 'lcqc:status_change: status change not allowed'); END;
CREATE TRIGGER cert_request_no_delete BEFORE DELETE ON cert_request
BEGIN SELECT RAISE(ABORT, 'lcqc:no_delete: certificate requests cannot be deleted; withdraw them'); END;
CREATE TRIGGER certificate_no_update BEFORE UPDATE ON certificate
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: a certificate cannot be changed; reissue or void it'); END;
CREATE TRIGGER certificate_no_delete BEFORE DELETE ON certificate
BEGIN SELECT RAISE(ABORT, 'lcqc:no_delete: certificates cannot be deleted; void them'); END;
CREATE TRIGGER certificate_test_no_update BEFORE UPDATE ON certificate_test
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: a certificate cannot be changed; reissue or void it'); END;
CREATE TRIGGER certificate_test_no_delete BEFORE DELETE ON certificate_test
BEGIN SELECT RAISE(ABORT, 'lcqc:no_delete: certificates cannot be deleted; void them'); END;
CREATE TRIGGER certificate_file_no_update BEFORE UPDATE ON certificate_file
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: a certificate file cannot be changed'); END;
CREATE TRIGGER certificate_file_no_delete BEFORE DELETE ON certificate_file
BEGIN SELECT RAISE(ABORT, 'lcqc:no_delete: certificate files cannot be deleted'); END;
CREATE TRIGGER cert_number_no_delete BEFORE DELETE ON cert_number
BEGIN SELECT RAISE(ABORT, 'lcqc:no_delete: certificate numbers cannot be deleted'); END;
CREATE TRIGGER cert_number_closed BEFORE UPDATE ON cert_number
WHEN OLD.document_id IS NOT NULL OR OLD.lapsed_at IS NOT NULL
  OR NEW.kind IS NOT OLD.kind OR NEW.number IS NOT OLD.number OR NEW.period IS NOT OLD.period OR NEW.seq IS NOT OLD.seq
  OR NEW.reserved_at IS NOT OLD.reserved_at OR NEW.reserved_by IS NOT OLD.reserved_by
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: a certificate number is used or lapsed only once'); END;
CREATE TRIGGER document_status_ins BEFORE INSERT ON document
WHEN NOT EXISTS (SELECT 1 FROM status_transition WHERE entity = 'document' AND from_status = '' AND to_status = NEW.status)
BEGIN SELECT RAISE(ABORT, 'lcqc:status_initial: status not allowed'); END;
CREATE TRIGGER document_status_upd BEFORE UPDATE OF status ON document
WHEN OLD.status <> NEW.status AND NOT EXISTS (SELECT 1 FROM status_transition
      WHERE entity = 'document' AND from_status = OLD.status AND to_status = NEW.status)
BEGIN SELECT RAISE(ABORT, 'lcqc:status_change: status change not allowed'); END;
```

Seed rows:

```sql
INSERT INTO status_transition (entity, from_status, to_status, mode, needs_reason) VALUES
 ('document','','issued','manual',0),
 ('document','issued','superseded','certificate',1), ('document','issued','void','manual',1),
 ('cert_request','','pending','manual',0), ('cert_request','pending','approved','certificate',0),
 ('cert_request','pending','rejected','manual',1), ('cert_request','pending','withdrawn','manual',1),
 ('batch','','saving','manual',0), ('batch','saving','saved','auto',0), ('batch','saving','abandoned','manual',1);
INSERT INTO status_transition (entity, from_status, to_status, mode, needs_reason)
SELECT 'template_version', from_status, to_status, mode, needs_reason FROM status_transition WHERE entity = 'method_version';
INSERT INTO status_transition (entity, from_status, to_status, mode, needs_reason)
SELECT 'lot_spec_version', from_status, to_status, mode, needs_reason FROM status_transition WHERE entity = 'method_version';
INSERT OR IGNORE INTO meta (key, value) VALUES
 ('cert_format_column', 'CC-{YYYY}-{#####}'), ('cert_format_lot', 'LC-{YYYY}-{####}'),
 ('company_tz', 'UTC'), ('cert_four_eyes', '0'), ('default_cert_template_uid', '');
```


<!-- 0002 end -->

Checked on SQLite 3.50.4 after the 103 `0001_init` statements of `R/db_schema.R` (script
`design/phase3_check_ddl.py`, which reads the SQL from this document): all 142 statements run in one transaction; `foreign_key_check` and
`integrity_check` are clean; and the triggers and constraints refuse each of the following:
* a second void marker in a version; a peak name that differs from an existing one only by case;
* an `rsdmax` spec without B, on `rsd_rt`, or with decimals other than 2; a non-replicate spec with a rule; a spec
  naming a peak of another version; an anchor in another version;
* on an approved version: a changed window, a changed `lineage_uid`, a deleted or a new spec, a changed
  `asym_metric`, a changed `reference_analysis_id`;
* the current evaluation moving back; a second evaluation with the same number; an evaluation of neither an
  analysis nor a group; a changed identification row; a changed `batch_id`;
* leaving a valid group; changed group statistics; un-invalidating a group;
* an approved template version or lot specification edited; a template version inserted as approved; a changed
  signatory login;
* a second pending request for one column; a request inserted as approved; a changed request basis; a document
  inserted as void; a used number lapsed; a second issued certificate for one column; a changed certificate;
  `void -> issued`.

It also showed `lot_property_history` filled by an update, and `v_certificate_basis` reporting the basis changed
while the linked analysis has no `pass`, clean after it passes, and `n_deciders_moved = 1` after a later test is
saved for the column without a retest relation (F6). WP1 adds the same SQL to `R/db_schema.R` and repeats these
checks in `test-db-schema.R`.

Notes on the DDL:
* `method_peak.pick` defaults to `flag`; `largest` and `nearest` are explicit choices (R3).
* `method_spec`: `rsdmax` and `jp_reduced` only on `rsd_area`/`rsd_height`, always 2 decimals (R5).
* `replicate_group.eval_id` and `evaluation.group_id` refer to each other; the group row is inserted first, then its
  evaluation, then `eval_id` is set (F8).
* `cert_request.number` is reserved in `cert_number` when the request is written; `document` and `certificate` rows
  exist only from approval on (R1). `ux_request_number` keeps one request per number and revision.
* `v_certificate_basis`: a certificate needs review when `n_analyses_changed + n_deciders_moved +
  n_properties_changed > 0` (5.9).
* `meta.cert_four_eyes`, `meta.require_qualification` (not seeded = 0)
  and `meta.company_tz` are database-wide settings (6.11).

*Implementation note (PE4, 2026-12-25; peak editor spec 6.2):* migration 0002 (unreleased, amended in place) also
adds `analysis.n_peaks_edited` and `analysis.n_peaks_excluded` (INTEGER >= 0; NULL = recorded before 1.4.0, 0 = none;
the edited count is `lcqc_peak_edit_summary()$n_peaks`, not log rows), `analysis.peak_edits_sha256` (64 hex characters
or NULL: SHA-256 of `.lcqc_canonical_json()` of the log's computing columns action, rt_apex, limit, rt_to, how, rt_lo,
rt_hi, rt_new; record-only columns change nothing) and `evaluation.flag_detail` (canonical JSON object or NULL: the
detail of the hand-edit flags, 4.3). The three analysis columns are in the 0002 `analysis_identity_frozen` trigger. A
schema-2 development database made before this change lacks them and must be made again (no add-column step, since
0002 is unreleased).

### 1.3 Status values and transitions (additions)

**Lot**: unchanged (`open | blocked | closed`). "Certified" is a derived badge: the lot has an issued
`lot_certificate` (F7).

**Certificate request** (`cert_request`): `pending` on insert -> `approved` (only by the approval function, which
writes the document in the same transaction) | `rejected` (approver, reason) | `withdrawn` (requester or anyone,
reason). Rejected and withdrawn lapse the reserved number in the same transaction.

**Document**: `issued` on insert; `issued -> superseded` only by a reissue (mode `certificate`, reason); `issued ->
void` with a reason. Superseded and void are final. Existing document kinds follow the same rules; nothing changes
their status today.

**Template version, lot specification version**: as `method_version` (`draft -> approved`, `draft -> retired`
(reason), `approved -> retired` (reason)); one approved version per template / per product line. Approving a new
version retires the previous approved one in the same transaction.

**Batch**: `saving` (created at the first save action of a batch) -> `saved` (every item written) or `abandoned`
(reason). A batch left in `saving` by a crash is resumed from its working folder (4.4).

**Analysis**: Phase 2 verdict rules hold. New: `auto_verdict` (the current evaluation's result, own to the analysis),
`verdict_source`: `auto` (verdict = automatic), `manual` (no specifications), `override` (set against the automatic
one, reason), `group` (mirrors its replicate group's verdict; changed only through the group). Each new evaluation
writes an `evaluate`, `amend` or `resolve` event and moves `eval_id`; when the analysis's verdict was `auto`, it
follows the new automatic verdict (event `verdict`); an `override` verdict stays and the dialog shows the new
automatic result.

**Replicate group**: valid -> invalidated (reason). Invalidating one member analysis invalidates the group in the
same transaction (reason "member A-000412 invalidated: <reason>"). The other members' verdicts revert to their own
automatic verdict (`verdict` = their `auto_verdict` when pass or fail, else NULL; `verdict_source = 'auto'`; event
`verdict`), so the column falls back through the existing recomputation, and the Attention rules apply when the column has shipped. The user forms a new group (6.9).

### 1.4 Codes and code lists (`lcqc_db_codes()` additions)

`document_kind` + `column_certificate`, `lot_certificate`, `batch_report`; `archive_kind` + `asset`, `batch` (with
`.lcqc_archive_dirs` `assets`/`batches`, `.lcqc_archive_ext` `.png|.jpg` and `.json`, the `lcqc_archive_put()` kind
argument and the archive check); `link_role` + `basis`; `transition_mode` + `certificate`; `event_entity` +
`cert_template`, `lot_spec`, `batch`, `replicate_group`, `cert_request`, `signatory`; `event_action` +
`evaluate`, `amend`, `resolve`, `group`, `batch_save`, `reserve`, `lapse`, `request`, `approve`, `reject`,
`withdraw`, `issue`, `render`, `supersede`, `void`.
New lists: `peak_role` (void, reference, analyte), `ident_by` (rt, rrt), `ident_pick` (flag, largest, nearest),
`ident_flag` (missing, optional_absent, ambiguous, contested, anchor_missing, resolved), `spec_scope` (peak, pair,
column, replicate), `limit_rule` (fixed, rsdmax, jp_reduced), `spec_severity` (release, info), `spec_problem`
(missing_peak, optional_absent, ambiguous, no_value, rsd_n, no_reference), `auto_verdict` (pass, fail, incomplete),
`verdict_source` (auto, manual, override, group), `eval_cause` (record, evaluate, amend, resolve, group),
`retest_reason` (instrument_fault, equilibration, injection_error, oos_investigation, other), `plates_per` (column, m, both), `replicate_stat` (mean, each), `asym_metric` (Tf, As),
`plate_metric` (N_USP, N_TAN, N_EP, N_AH, N_S5, N_EMG), `res_metric` (Rs_USP, Rs_TAN, Rs_W50_2, Rs_W0),
`batch_status` (saving, saved, abandoned), `batch_item_state` (saved, excluded, error), `batch_item_role` (test,
blank), `batch_item_source` (engine, app), `template_kind` (column, lot), `request_status` (pending, approved,
rejected, withdrawn), `lot_basis` (tested, passed), `cert_lang` (en, ru, tr, en+ru, en+tr, ru+en, tr+en), `flag`
(4.3, with `blocking` TRUE/FALSE). `.lcqc_db_status_entity()` gains `document`, `batch`, `cert_request`,
`template_version`, `lot_spec_version`. Every code gets a distinct label in `lcqc_labels()` (8).

*Implementation note (WP1):* besides the lists above, `lcqc_db_codes()` has `template_version_status` (draft,
approved, retired) and `cert_kind` (column_certificate, lot_certificate), so that every status and kind the new tables
hold is a code list with labels. `.lcqc_db_status_entity()` also accepts the table names `batch_run`,
`cert_template_version`, `cert_template` and `signatory` (the last two -> `record`). `lcqc_archive_put()` takes
`asset` only as `.png`/`.jpg`/`.jpeg` (stored `.png` or `.jpg`) and stores `batch` as `.json`; the creation of a database
does not make the `assets`/`batches` folders (they are made on first use).

*Implementation note (WP1, database side):* `eval_cause` and `event_action` also have `acknowledge`: an
acknowledgement outside a batch or a request (`lcqc_db_acknowledge()`) is a new evaluation with the same rows and
`results_sha256` and the acknowledgements added, because evaluations are never changed (4.3). Both have labels in
`lcqc_labels()` (RU/TR for the WP6 review).

*Implementation note (PE4 and WP5, 2026-12-25):* list `flag` gains `peak_edit` (blocking, stage processing),
`peaks_excluded` (information) and `peaks_excluded_unclaimed` (blocking): three codes instead of the peak editor spec's
one `peaks_excluded` whose blocking is decided per row, because the flag table holds one blocking value per code (4.3).
Label groups added for the app: `db_rule` (the `lcqc_db_rule` refusal codes `override_pass`, `spec_new`,
`spec_identity`, `spec_unchanged`, `spec_set`, `group_spec`, `version_not_current`, `draft_exists`, `draft_older`,
`four_eyes_edit`, with `{login}`), `cert_state` (issued, review, pending, none, passed_none) and `method_check` (the
codes of `lcqc_method_check()`, 7.1); `cert_rule` gains `four_eyes_edit`. The lot certificate labels
(`document_kind`, `cert_kind`) name a lot of columns (column QC only). The refusal codes of a replicate group preview
(group_n, invalidated, not_current, same_injection, group_column, not_evaluated, group_version, grouped, group_spec,
group_incomplete) have no label group: the Analyses page words them itself.

### 1.5 Record manifests (version 2)

`analysis.manifest_version` selects the field list of `lcqc_record_manifest()`. Version 1 is unchanged, so the
`record_sha256` of every existing analysis stays valid. Version 2 = version 1 + `auto_verdict`, `verdict_source`,
`retest_reason`, `batch_uid`, `group_uid`, `injection_no`, `eval_uid` and `eval_results_sha256` (the current
evaluation's `results_sha256`: SHA-256 of its `analysis_ident` rows in `peak_id` order and its spec rows in
`spec_id` order, canonical through `.lcqc_hash_fields()`). Every analysis recorded by 1.4.0 is written with version
2; an existing analysis moves to version 2 when a 1.4.0 write changes one of its version-2 fields (for example a new
evaluation). `analysis_manifest_forward` stops it from moving back. The full check verifies each record by its own
version.

`replicate_group.record_sha256` = SHA-256 of `{uid, column_uid, method_version_uid, members, stats_json, eval_uid,
eval_results_sha256, verdict, verdict_source, invalidated_at}`, recomputed whenever one of them changes, and checked
by the full check (F16).

*Implementation note (WP1):* `.lcqc_manifest_rows()` reads `manifest_version` (1 on a schema-1 database) and
`.lcqc_manifest_json()` uses the field list of each row's version; `lcqc_record_manifest()` keeps its signature. The
group manifest hashes `members` and `stats_json` as the stored JSON text. `results_sha256` of an evaluation is
`.lcqc_eval_results_sha256(ident, specs)` over `.lcqc_hash_fields()`: per identification row (by `peak_id`) the method
peak uid, `peak_no`, `n_candidates`, `flag`; per spec row (by `spec_id`) the spec uid, `value`, `value_printed`, the
two limits, `pass`, `problem`, `detail` (ids instead of uids when no uid is given). The group hashes are a check of
their own (`groups`, after `records`). *Adversarial review:* the record and group hashes cover only the stored
`results_sha256` text, so the full check also recomputes `results_sha256` of every evaluation from its
identification and specification rows (`records` for analyses, `groups` for groups; object `evaluation <id>`). No
BEFORE INSERT trigger on the result tables was added (the DDL of 1.2 is unchanged); the recomputed hash finds a row
added to an old evaluation. From WP1 rest on, `lcqc_db_record()` writes every new analysis with manifest
version 2 (with or without an evaluation), and every Phase 3 write that sets a version-2 field (verdict source,
evaluation, group) moves the analysis to version 2 in the same statement.

*Implementation note (PE4, 2026-12-25):* manifest version 2 also holds `n_peaks_edited`, `n_peaks_excluded` and
`peak_edits_sha256` (likewise in `.lcqc_manifest_v2_only`); every new record writes them (0, 0, NA without edits), so
the record hash covers the edits themselves. An evaluation's `flag_detail`, when not NULL, is hashed into its
`results_sha256` after the spec rows, and the full check recomputes it (`.lcqc_db_eval_hash_bad`).

### 1.6 What LCQC 1.3.0 sees

* With **WP0** in 1.3.0 (Q7 default): the upgraded database opens read-only with "made by a newer LCQC" (Phase 2,
  1.6); the full check skips record hashes ("made by a newer LCQC: not checked") instead of reporting version-2
  records as altered. Without WP0, `min_reader = 2` and 1.3.0 refuses the database with "needs a newer LCQC".
* Analyses, verdicts, peaks and results show as before; new codes (`column_certificate`, `basis`) show raw in grey.
* A format-2 analysis file is refused on *Open* with the existing "saved by a later version of LCQC" message.
  App-made 1.4.0 files stay format 1 and open in 1.3.0 (the identification element of the bundle is ignored).

---

## 2. Product test methods

### 2.1 What a method version holds (additions)

| Part | Where | Set in |
|---|---|---|
| Processing settings (all modules) | `settings_json` (as in 1.3.0) | *New version from current settings* |
| Test conditions | `conditions_json`: `mp, flow, temp, inj, sp` + **`wl`** (detection, e.g. "UV 254 nm") + **`mix`** (name of the expected test mix) + **`bp_unit`** (bar, psi, MPa; default bar) + **`bp_corrected`** (TRUE when system pressure is subtracted) | the same, and the Certificate section |
| Steps the engine runs | `steps`: comma list of `baseline, smooth, detect, integ, dconv, psym, tplate, res, pv, retf, sepf, addmets, visc` | the steps completed in the session that made the version, editable while draft. NULL (1.3.0 versions) = derived: `baseline, detect, integ, tplate` + every step a spec or a certificate column needs + `smooth` when smoothing is not "none" |
| Named peaks | `method_peak` (2.2) | Peaks section |
| Specifications | `method_spec` (2.3) | Specifications section |
| Certificate choices | `asym_metric` (`Tf` = symmetry factor at 5 % height, `As` = asymmetry factor b/a at 10 % height), `plate_metric` + `plates_per` (column, m or both), `res_metric`, `cert_template_id`, `replicates`, `replicate_stat`, `reference_analysis_id` (frozen basis of `rt_dev_ref`), `unassigned_max_pct` | Certificate section |

**Per-run values never travel with a method** (Phase 2, 1.5): serial, part number, lot, operator, document number,
back pressure and the column dimensions are blanked.

**Peak-number fields** (F1). New exported constant `LCQC_PEAK_NUMBER_FIELDS` lists the settings paths that hold peak
numbers: `perf$res$peaks1_manual`, `perf$res$peaks2_manual`, `perf$pv$peaks1_manual`, `perf$pv$peaks2_manual`,
`perf$sepf$peaks1_manual`, `perf$sepf$peaks2_manual`, `perf$retf$t0_peak_index`, `perf$retf$ref`,
`perf$tplate$t0_peak_index`, `rpr$peak_indices`, `rpr$which_pks`, `rpr$pnms`, `rpr$pcons`. When the version has a
peak table:
* the engine and the app's arming **override** these fields from the identification at run time; mode fields (t0
  mode, pair mode) come from the version and are never changed by arming;
* `method_match` compares `.lcqc_settings_hash_core(settings)` (the settings hash with `LCQC_SETTINGS_HASH_EXCLUDE`
  **and** `LCQC_PEAK_NUMBER_FIELDS` removed; since 2026-12-25 also tab 9's specification texts `rpr$spec_*`, see the
  WP5 arming note in 6.5) of the analysis and of the version. `lcqc_settings_hash()` and the stored
  `settings_sha256` values are unchanged, so Phase 2 hashes stay valid. Without a peak table, `method_match` is
  computed as in 1.3.0.
* the record step, the batch save and the Save dialog all use `lcqc_method_match(settings, version)`, so the batch and
  the app give the same answer for the same file.

*Implementation note (WP2 stage A, `design/phase3_engine_inventory.md` 14.2):* `perf$res$ks_peak_index` and
`perf$sepf$ks_peak_index` (the dead-time peak of Rs and α in "peak" mode) are peak numbers too and belong in
`LCQC_PEAK_NUMBER_FIELDS`; the `peaks*_manual` fields have no effect today (every new detection overwrites them with
adjacent pairs / all peaks).

*Implementation note (WP1):* `LCQC_PEAK_NUMBER_FIELDS` has the 13 paths above plus `perf$res$ks_peak_index`,
`perf$sepf$ks_peak_index` (as the WP2 note says) and `perf$retf$peaks_manual` (the peaks of the k table). Without a
peak table, `lcqc_method_match()` also accepts the version's stored `settings_sha256` instead of its settings; any
other text (the stored `settings_json`, say) is refused, so that it cannot silently give 0 (review of M1).

**Approval checks** (`lcqc_db_method_version_status(..., "approved")`, refused with `lcqc_db_rule`, code
`method_incomplete`, listing the problems; items marked *confirm* can be approved with a confirmation recorded in the
event):
* every spec's peaks exist; an `rrt` peak's anchor is an `rt` peak; at most one void marker and one reference;
* windows of required peaks do not overlap (*confirm* when they do);
* a peak named by a release spec has `pick = 'flag'` (*confirm* otherwise, R3);
* the detection mode is not Target Peaks when the version has release specs (*confirm*, R16);
* `asym_metric`, `plate_metric` and `res_metric` match the steps;
* `replicate`-scope specs need `replicates >= 2`, or `>= 3` for `rsdmax`/`jp_reduced`; `rsd_height` with a rule
  needs the "quantified by height" confirmation (R5);
* an `rt_dev_ref` spec needs `reference_analysis_id` (R17);
* `wl` is filled.

*Implementation note (WP1, database side):* the checks apply to a version with named peaks or specifications; a
version without either (a 1.3.0-style method) is approved as before, so `wl` is not required there (the ship gate of
WP4 needs specifications anyway). Problems are returned as `data.frame(code, confirm, detail)` in `$problems` of the
condition (class `lcqc_method_incomplete` and `lcqc_db_rule`, code `method_incomplete`) and in
`lcqc_db_method_definition()$problems`; codes: `anchor_not_rt`, `spec_peak`, `void_count`, `reference_count`,
`window_overlap`*, `pick_not_flag`*, `target_mode`*, `steps`, `replicates`, `rsd_height`*, `reference_missing`,
`wl_missing` (* = confirmable). `lcqc_db_method_version_status()` gains `confirm = NULL` (codes, or `TRUE` for all);
the confirmed codes go into the status event (`detail.confirmed`). Window overlap is checked among required `rt`
peaks and among required `rrt` peaks of the same anchor. The steps are checked only when the version has its own list
(derived steps contain what the specs need). Conditions `wl`, `mix`, `bp_unit` (bar, psi, MPa; refused otherwise) and
`bp_corrected` (stored as JSON `true`/`false`) are accepted by `lcqc_db_method_version_new()` and by the `cert` list
of `lcqc_db_method_definition_save()`. `copy_from` also copies these four conditions when `conditions` does not give
them, not the steps (they belong to the session that made the version); `copy_from = FALSE` copies nothing. In
`lcqc_db_method_definition_save()` a peak window given only as `target` is target ± 3 % (the editor's default), and
`anchor` names another row of the table by uid or name; kept peaks are parked on temporary seq/name/role values inside
the transaction so that renumbering or swapping names never trips the unique indexes. `lcqc_db_method_definition()`
also returns `steps_derived` and `problems`.

### 2.2 Named peaks and identification

| Field | Meaning |
|---|---|
| `role` | `void`: the void marker (uracil, thiourea); it becomes t0 for k, and is named in the k column header. `reference`: the peak relative retention r is computed against. `analyte`: every other peak |
| `id_by = 'rt'` | absolute window `[lo, hi]` in minutes. The editor offers "target ± %" (default ± 3 %) and "from-to" |
| `id_by = 'rrt'` | window in relative retention to `anchor_id` (an `rt` peak) |
| `pick` | several candidates in the window: `flag` (default: none chosen, flag `ambiguous`, specs on this peak `incomplete` until resolved), `largest` (by area, flagged `ambiguous`), `nearest` (to the target, flagged `ambiguous`) |
| `required` | a required peak not found fails its specs (`missing_peak`); an optional one not found is `optional_absent`: left out of the certificate, its specs do not take part in the verdict (F9) |
| `lineage_uid` | the same peak across versions (copied by `copy_from`), used for lot statistics and trends |
| `on_certificate`, `seq`, `conc_text` | printed peak table: number, order and concentration |

`lcqc_identify_peaks(peaks, method_peaks, choice = NULL)` (package, pure):
1. Identify the `rt` peaks first. Candidates are the detected peaks whose apex `rt` lies in `[lo, hi]` (inclusive).
   Several candidates are resolved by `pick`.
2. A detected peak goes to one method peak only. When two windows claim the same peak, the method peak whose target is
   nearer keeps it; the other falls back to its next candidate under its own `pick` rule and is flagged `contested`,
   or is missing when none is left (F21).
3. Then the `rrt` peaks, `rrt = rt / rt(anchor)`, with the same rules. A missing anchor gives `anchor_missing`.
4. `choice` (a list method-peak uid -> peak number, from *Resolve identification*, 2.3) overrides steps 1-3 for the
   peaks it names, flagged `resolved`.
5. **Unassigned peaks**: every detected peak no method peak took, whose area % is at least `unassigned_max_pct`
   (default 0.5), is returned in `attr(, "unassigned")` and gives the blocking flag `unassigned_peak` (R16).
6. The result is `data.frame(peak_id, uid, lineage_uid, seq, name, role, peak_no, rt, n_candidates, flag)`.

Where it runs: in the **engine** after integration (3.1); in the **app** after integration when a version with peaks
is armed (6.5); at **record time** from the final peak table (the stored result). All three are the same function on
the same peak table; the record step compares its result with `bundle$ident` when present and adds the blocking flag
`ident_mismatch` when they differ.

The detection mode is the method's own setting. Target Peaks hides extra and split peaks, so it is not suggested for
certification methods (approval needs a confirmation, 2.1).

*Implementation note (WP1):* rules the text above leaves open, as built: (a) a candidate of an undecided (`flag`)
window that another method peak definitely picked is dropped from the undecided window (contested); a definite pick
is never taken away by an undecided window; (b) the candidates of an undecided window are not also reported as
unassigned (the blocking `ambiguous` flag covers them; after *Resolve* the unchosen ones are); (c) the peaks of
`choice` are taken first and every other window competes for the rest; (d) `n_candidates` counts the candidates left
after contested ones were dropped; (e) an `rrt` peak whose anchor is not an `rt` peak (nor chosen) is `anchor_missing`;
(f) a wrong `choice` (unknown uid, a peak not in the table) is refused with class `lcqc_ident_choice`. The result also
carries `attr(, "candidates")` (method peak uid -> candidate peak numbers) and `attr(, "flags")`.

*Implementation note (WP1, review of M1):* (g) window bounds are compared with a relative tolerance of 1e-9, because
an `rrt` is a quotient (3.45 / 3 is just above 1.15 in binary); (h) rule (a) also holds across the rounds: an
undecided `rt` window drops a candidate an `rrt` peak picked (contested) and is decided again among the rest, and an
`rrt` peak anchored on it is then placed; (i) every wrong `choice` (unnamed, a uid twice, one peak for two method
peaks, not a whole peak number) has class `lcqc_ident_choice`; (j) `required`, `lower_incl` and `upper_incl` given as
text or logical are read as 1/0 (`"1"`, `"true"`, ...), anything else (NA included) is refused instead of read as 0.

### 2.3 Specifications and their evaluation

**Metrics a specification can use** (`lcqc_spec_metrics()`, built from `lcqc_metric_map()` plus four peak-table
codes, the replicate codes and one reference code):

| Scope | Codes |
|---|---|
| peak | `rt`, `area`, `height`, `area_pct` (from `analysis_peak`); `k`, `r` (RRT), `N_<m>`, `Nm_<m>`, `h_<m>`, `W50`, `Tf`, `As`, `SN` (from `analysis_result`); `rt_dev_ref` (100·(tR − tR,ref)/tR,ref against the same peak, by `lineage_uid`, in the version's `reference_analysis_id`) |
| pair | `Rs_USP`, `Rs_TAN`, `Rs_W50_2`, `Rs_W0`, `alpha`, `pv` (stored as (earlier, later); looked up in either order) |
| column | `bp`, `t0`, `linvel`, `porosity`, `flowres`, `permeability`, `spermeability`, `n_peaks` |
| replicate | `rsd_rt`, `rsd_area`, `rsd_height` (2.4) |

**Limits.** `lower`/`upper` with inclusive flags (≥ / > / ≤ / <). `decimals` is required: taken from the limit as
typed (`0.90` -> 2, `12 000` -> 0), editable, and fixed at 2 for `rsdmax`/`jp_reduced`.

**Evaluation** (`lcqc_spec_eval(summary, ident, specs, run_values = list(), reference = NULL)`, pure; the same in the
app, the engine and the record step):
1. Value: by scope, from the summary through the identification, or from `run_values` for `bp`. `Nm_*` needs the
   column length (`no_value` without one).
2. `value_printed = lcqc_round_half_up(value, decimals)`, as a string with a decimal point (halves away from zero, with
   a 1e-9 relative tolerance so that 1.25 stored as 1.2499999999 still rounds to 1.3).
3. `pass` = the printed value against the limits. `NULL` with a `problem` when there is no value, the peak is
   `ambiguous` under `pick = flag`, or the peak is `optional_absent`. A missing required peak gives `pass = 0`,
   `missing_peak`.
4. Overall (`lcqc_spec_verdict()`), over `severity = 'release'` rows that are not `optional_absent`: any `0` ->
   `fail`; else any `NULL` -> `incomplete`; else `pass`. `info` rows are printed and never decide.
5. Flags (4.3) are collected with the result: identification flags, `unassigned_peak`, `ident_mismatch`.

**Free text from tab 9.** `lcqc_spec_parse(text)` reads the forms in use: `>10000`, `≥ 12 000`, `>= 12000`, `NLT
12000`, `0.8-1.2`, `0,80–1,20` (decimal comma, en dash), `NMT 1.5`, `<= 2.0 %`, and the RU/TR forms `не менее 12000`,
`не более 1,5`, `en az 12000`, `en fazla 1,5` (F29). A comma followed by exactly three digits and nothing else
("1,500", "12,000") is refused with reason `ambiguous_comma`, and the editor asks which was meant (R20). It returns
`list(lower, upper, lower_incl, upper_incl, decimals)`, or `NULL` with the reason. *Take specs from tab 9* (6.3)
uses it to propose rows; nothing parses free text at run time.

**When an evaluation is stored** (each one an `evaluation` row with its identification and spec rows,
`results_sha256`, flags and acknowledgements; the newest is current):
* **At record time** (`cause = 'record'`): when the analysis is linked to a version with specifications, in the same
  transaction as the analysis. The Save dialog requires back pressure when a `bp` spec exists (F20).
* **Later** (`lcqc_db_evaluate(db, id, version, reason)`, `cause = 'evaluate'`): an analysis saved before 1.4.0, without
  a version link, or against a newer version. The values come from `analysis_peak` and `analysis_result`; a reason is
  needed when the analysis already has a verdict.
* **Amend run value** (`lcqc_db_amend_run_values(db, id, values, reason)`, `cause = 'amend'`): back pressure or another
  per-run value given late; the new values are stored in `run_values`.
* **Resolve identification** (`lcqc_db_resolve_ident(db, id, choice, reason)`, `cause = 'resolve'`): an ambiguous
  peak resolved by choosing one of its candidates (only peaks of the analysis's own peak table can be chosen).

* **One-off specification** (Q11, decided 2026-12-23; `lcqc_db_spec_one_off(db, id, specs, reason)`,
  `cause = 'one_off'`): the operator changes this test's specification on the fly (limits, decimals, a row set to
  info or removed). The evaluation stores the complete specification set it applied (`evaluation.spec_json`, a frozen
  copy of the version's specifications with the changes) and is evaluated against it; the version itself is
  unchanged. The analysis is marked `spec_source = 'one_off'` and the column shows a "One-off spec" mark inside LCQC.
  The certificate prints the applied set. *Save as new specification* instead creates a new method version with the
  changed specifications (approved by the operator's login, recorded) and re-evaluates the analysis against it
  (`cause = 'evaluate'`).

Amend and resolve are corrections on the record, not processing deviations: they keep `method_match`, need a reason,
and are listed in the certificate payload (`tests[].evaluation = {no, cause, reason}`), printed only when the
template asks for it (R8).

`method_match = 0` (the settings were adjusted) does not stop the evaluation. A certificate then needs a deviation
reference and a reason (5.5; no second login, Q2).

*Implementation note (WP1):* `lcqc_spec_eval()` gives a `replicate` spec on a single analysis `pass = NA`, problem
`rsd_n`, detail `{"n":1}` (a member's own evaluation is then `incomplete`; the group's evaluation decides). A `bp` spec
takes `run_values[["bp"]]` (exact name) and otherwise the summary's own `bp` (tab 9, a bare number taken as bar), the
latter only when `run_values$bp_unit` is `"bar"`, with detail `{"source":"file"}` (review of M1: a method in psi must
not compare a bar value with its limit; the caller passes the method's `bp_unit`); with neither, `no_value` and the
flag `no_bp`. Rounding (step 2) uses a 1e-10 relative tolerance, not 1e-9: 1e-9 rounds 12000.49999 up to 12001, and
1e-10 still rounds 1.2499999999 to 1.3. *Adversarial review:* a relative tolerance alone also rounds large values up
(10000000.4995 -> 10000001 at 0 decimals: areas, N per metre), so the tolerance is 1e-10 of the value but at most 1e-9
absolute, and at least 64 units in the last place: τ = max(min(1e-10·y, 1e-9·10^d), 64·ε·y) with y = |x|·10^d. The
"1.2499999999" example is not a binary-representation error (it is 1e-10 below the half); it is kept as a value
computed with ten significant digits. `spermeability` (stored in mm², about 4e-8) is evaluated and printed in
10⁻¹⁴ m² (value × 1e8, unit code `1e-14 m2`), since `decimals` is at most 6. A spec
on a peak with `anchor_missing` is `no_value` with detail `{"flag":"anchor_missing"}`; for a pair the worse problem of
its two peaks counts (`missing_peak` before `optional_absent`, `ambiguous`, `no_value`). `lcqc_spec_verdict()` with no
deciding row (no release spec, or all `optional_absent`) is `incomplete`. A spec row's unit is not converted (a
`bp_unit` other than the limit's is the method editor's concern).

*Implementation note (WP1, database side):* (a) a draft version can still change, so `lcqc_db_record()` does not
evaluate against it and `lcqc_db_evaluate()` refuses it (`version_draft`); a version without specifications is refused
too (`no_specs`). (b) At record time `verdict = NA` takes the automatic verdict (pass or fail; `incomplete` leaves it
undecided); another verdict is an override and needs `verdict_reason` (code `verdict_override`); the reason is in the
event detail (`analysis` has no reason column). (c) For a later evaluation the rule of 1.3 is applied as follows: `auto`
(or no verdict) follows, `override` stays, a member of a valid group keeps the group's verdict, and a verdict set by
hand before 1.4.0 (`verdict_source` NULL or `manual`) is kept and marked `auto` when it agrees, `override` when it does
not (re-evaluating history never changes a column's status by itself; the reason the evaluation needs is that
override's reason). (d) A later evaluation keeps the run values and (same version only) the identification choices of
the current one, merged with the new ones, and its acknowledgements of flags still raised; flags it cannot recompute
from the stored results (`ident_mismatch`, `target_short`, plan flags) are carried within the same version, except
`ident_mismatch` after a resolve. (e) `lcqc_db_resolve_ident()` is refused for a member of a valid replicate group
(`grouped`): `stats_json` is frozen, so the group must be invalidated and formed again. (f) The analysis's
`method_version_id` is not changed by an evaluation against another version (it records the settings used; the
evaluation row records the version evaluated against). (g) `lcqc_db_record_check()` gains `run_values = NULL` and
returns `evaluation` (what the record step would store) for the Save dialog.

*Implementation note (WP1, parse and format):* `lcqc_spec_parse()` (`R/spec_format.R`) refuses a text with a condition
of class `lcqc_spec_parse` carrying `$reason` (`empty`, `ambiguous_comma`, `no_operator`, `unrecognised`, `reversed`,
`decimals`) and `$text`, instead of returning `NULL` with an attribute (R cannot set an attribute on `NULL`); the
editor catches it per row. Besides the forms above it reads `=>`/`=<`, `not less/more than`, `min`/`max`, `не ниже`,
`свыше`, `более`/`менее` (strict), `en çok`, `asgari`/`azami`, ranges `a to b`, `a...b`, `between a and b`, `от a до
b`, `a ile b arası`, and `a ± b`; thousands grouped by spaces (also no-break and thin), apostrophes, or commas/points
when a decimal mark of the other kind or several groups make it unambiguous (`12,000.5`, `1.000,5`, `1,000,000`);
a comma after a leading 0 (`0,800`) is a decimal comma. A bare number is refused (`no_operator`: minimum or
maximum?). The unit typed after the number is returned as `attr(, "unit")`, not converted. `lcqc_spec_format(spec,
lang = "en", basis = FALSE)` has a third argument: `basis = TRUE` appends the rule basis ("(Harmonised %RSDmax, n =
6, B = 2.0)", the template's `print_rule_basis`); the rule name comes from `lcqc_labels(lang, "limit_rule")`. It
writes thousands with a thin space (U+2009) from five integer digits on ("12 000", but "5000"), a minus sign
(U+2212), an en dash for an inclusive range (spaced when a limit is negative), "> a and ≤ b" (и / ve) when a bound is
exclusive, the unit label of `lcqc_labels(lang, "unit")` (the spec's `unit`, else the metric's), and "%RSD area" /
"%RSD площади" / "%RSD alan" (tR, height) before a replicate limit. A rule limit comes from `limit_upper` (an
evaluation's effective limit), else is computed for `spec$n`; without either it prints "≤ %RSDmax" or the n = 6
limit with "(n = 6)". The number format is the internal `.lcqc_format_number(x, decimals, lang)`, meant to be reused
by `.cert_number_format()` of WP4.

*Implementation note (WP1 follow-up, Q10/Q11, 2026-12-24):*
(a) **DDL** (migration `0002`, changed in place since it is not released; the DDL text of 1.2 above is not edited):
`evaluation.spec_json TEXT` (NULL: the version's own specifications; else the complete set applied, canonical JSON:
an array in `seq` order, one object per specification with `uid`, `seq`, `metric`, `scope`, `peak_uid`, `peak2_uid`
and the editable fields `lower`, `upper`, `lower_incl`, `upper_incl`, `decimals`, `limit_rule`, `rule_b`, `severity`,
`unit`, `label`, `label_ru`, `label_tr`, `on_certificate`). Codes: `eval_cause` and `event_action` + `one_off`; a new
code list `spec_source` (`version`, `one_off`), labels EN/RU/TR ("One-off spec" / "Разовая спецификация" / "Tek
seferlik spesifikasyon"; RU/TR for the WP6 review).
(b) **No `analysis.spec_source` column** (deviation): the mark is derived from the current evaluation
(`spec_json IS NULL` -> `version`, else `one_off`; no evaluation -> NA), so it has one source and the record hash
covers it through `eval_results_sha256`. It is exposed as `spec_source` by `lcqc_db_analyses()` (also a filter
`spec_source =`), `lcqc_db_column()$analyses`, `lcqc_db_list(db, "column")` (of the deciding analysis; filter
`spec_source`), `lcqc_db_evaluations()` and `lcqc_db_spec_results()` (whose limits, inclusive flags, decimals, rule,
unit and severity are then the set's; a removed specification has no row; result rows still reference the version's
`method_spec` rows, so a one-off set can change and remove specifications but not add one).
(c) **Hash:** `results_sha256` of an evaluation with `spec_json` hashes `("applied", spec_json)` after its rows; an
evaluation without it hashes as before (no WP1 hash changes). The full check recomputes it with the stored text.
(d) **`lcqc_db_spec_one_off(db, id, specs, reason)`** (`id` an analysis or `"G-000034"`): `specs` is the table of
`lcqc_db_method_definition()$specs`, rows by `uid` (or `spec_id`); columns left out keep the version's values; a row
not given is removed for this test. Refused: a row naming no specification of the version (`spec_new`: a new
specification needs a new version), a changed metric, scope or peak (`spec_identity`), the editor's rules
(`.lcqc_def_specs_in()`, `definition`) and approval checks of 2.1 that the change breaks and that cannot be confirmed,
no row (`no_specs`), the set already applied (`spec_unchanged`), a member of a valid group (`grouped`: apply it to the
group). The version is the current evaluation's (else the analysis's). The set equal to the version's own ends a
one-off specification (cause `evaluate`). An amendment or a resolved identification under the same version keeps
the set; an acknowledgement copies it; `lcqc_db_evaluate()` is always against the version's own specifications. The
event (`one_off`) carries `spec_changes` (per changed specification: field -> [old, new], or `removed`).
(e) **Group:** every valid member is evaluated again against the set (cause `one_off`, identification, choices and
run values unchanged, so `stats_json` stays valid and the group stays valid; the member keeps the group's verdict),
then the group (cause `one_off`); the group's verdict follows its new automatic verdict unless it was overridden.
`lcqc_db_group_save()` forms a group only when the members' current evaluations applied the same set (code
`group_spec`) and evaluates the group against it.
(f) **`lcqc_db_spec_save_version(db, id, specs, reason, confirm = NULL)`**: the same set rules; only from the
method's approved version (`version_not_current`). In one transaction: a new version copied from it (settings,
conditions, certificate choices, named peaks), the specifications changed, change note "Specification changed from
A-000124: reason", approved by the operator's login (previous approved version retired; the `status` event detail has
`self_approved`, `saved_from`, `source_version_id`; approval checks the source version had are confirmed, new ones
need `confirm`), then the analysis evaluated against it (cause `evaluate`, identification choices carried by peak
lineage and the run's flags kept, since the version is a copy). A group is invalidated ("specification saved as
version N: reason"), its members are evaluated against the new version and the group is formed again with the same
members (result `replaced_group`).
(g) **Overrides (Q11):** a verdict set by hand against the automatic verdict may only reject: `"pass"` against a
`fail` or `incomplete` evaluation is refused by `lcqc_db_record()`, `lcqc_db_set_verdict()` and
`lcqc_db_group_set_verdict()` (`lcqc_db_rule`, code `override_pass`); `"fail"` (or undecided) against it stays an
override with a reason. Old records are read as they are: a stored `override` pass stays, and a verdict set by hand
before 1.4.0 that disagrees with a later evaluation is still kept and marked `override` (rule (c) of the WP1 note),
because re-evaluating history never changes a column's status by itself; WP4's rule 1 (`verdict_source = 'auto'`)
keeps it from being certified.
(h) **Instrument (Q10):** `lcqc_db_record()` never needed an instrument (unchanged; documented). New:
`lcqc_db_default_instrument(db)` (the only active instrument, else NULL), `lcqc_db_record_check()$instrument_default`,
and for WP3/WP4 the internal `.lcqc_instrument_mismatch(con, instrument_id, instrument_name)` (TRUE only with an
instrument chosen that has a match text and a file naming an instrument none of its lines finds) and
`.lcqc_instrument_qualification(con, instrument_id, on)` (NULL unless `meta.require_qualification = '1'` and an
instrument is chosen; then `instrument_unqualified` without `qualified_until`, `instrument_qualification_expired`
when it is before `on`).

### 2.4 Replicate injections and %RSD

* **Group.** Injections of one column with one method version, n ≥ 2, formed by a batch (files that resolve to the
  same serial, 4.1) or by hand on the Analyses page (6.9). The injection order is the injection time, else the
  sequence number, else the file order.
* **No selection of injections** (R4). A group formed by hand must contain every current analysis of that column under
  that version that is not in a valid group; any left out are invalidated with a reason in the same transaction.
  A batch group contains every test file of that serial (exclusions need a reason and stay in `batch_item`).
* **Statistics** (`lcqc_replicate_stats()`): for each named peak (by `lineage_uid`) and each of `rt`, `area` and
  `height`: n, mean, SD (n − 1), %RSD = 100·SD/mean, min, max; stored as `stats_json`.
* **Per-peak specs** in a group, by `replicate_stat`: `mean` (default: evaluated on the mean, the certificate prints
  the mean) or `each` (every injection must pass; the certificate prints the worst value with "n = 5, all within").
  Each member also keeps its own evaluation (`cause = 'record'`), so its own results never contradict what it shows.
* **Replicate specs** (`scope = 'replicate'`, one named peak):
  * `fixed`: `upper` is the %RSD limit (e.g. tR ≤ 0.5 %, area ≤ 2.0 %). These are in-house limits.
  * `rsdmax` (only `rsd_area`, or `rsd_height` with the "quantified by height" confirmation): %RSDmax = K·B·√n /
    t(90 %, n−1), K = 0.349, B = `rule_b` (upper limit of the content definition minus 100), t = `stats::qt(0.95,
    n − 1)`. For 3 ≤ n ≤ 6 as in the pharmacopoeia table; for n > 6 the n = 6 limit is applied with `detail.note =
    "n > 6: limit for n = 6"` (conservative, never a dead end); n < 3 gives `rsd_n`. Rounded to 2 decimals and stored
    in `limit_upper` with `detail = {"n", "B", "t", "K"}`. Test: B = 2.0/2.5/3.0 × n = 3-6 (0.41 … 1.27) exactly.
  * `jp_reduced`: `upper` is the limit for n = 6, converted to the actual n as `upper · √(χ²(0.05, n−1)/(n−1)) /
    √(χ²(0.05, 5)/5)`. Test: the JP table (1 % -> 0.88 / 0.72 / 0.47 for n = 5 / 4 / 3 … 10 % -> 8.81 / 7.16 / 4.73).
    **WP1 checks that this table is still in the current JP** after the JP adopted the harmonised chromatography
    text, and drops `jp_reduced` (code list and CHECK) if it is not.
  * The method editor states that %RSDmax is meant for the system suitability of an **assay** (peak response of the
    reference solution) and that a column test mix has no monograph content limit, so B is the lab's choice. The
    certificate prints "%RSD area ≤ 0.85" and adds "(harmonised %RSDmax, n = 6, B = 2.0)" only when the template's
    `print_rule_basis` is on (default off) (R5).
  * The formulas, the table tests and the exact clauses and editions they cite (Ph. Eur. 2.2.46, USP <621>
    System suitability, JP 2.01) go into `inst/validation/formula_specification.md`.
* **Group evaluation and verdict** (F8): the group's evaluation (`cause = 'group'`) holds the replicate specs and the
  per-peak specs under `replicate_stat`; `replicate_group.auto_verdict` is its result. The group's `verdict` (auto, or
  override with a reason) is the decision: every member's `analysis.verdict` mirrors it with `verdict_source =
  'group'`, so Phase 2's column status (from the deciding analysis's verdict) works unchanged. A member's own verdict
  cannot be set (`lcqc_db_set_verdict()` refuses with code `grouped`); `lcqc_db_group_set_verdict(db, group, verdict,
  reason)` changes the group and every member in one transaction.
* **Hint, not a rule:** when a fixed %RSD limit is ≤ 2.0 % and n < 5, the editor and the review show "USP <621>
  System suitability: five replicate injections when the RSD requirement is 2.0 % or less, six above". WP1 confirms
  the wording against the current USP edition or drops the hint.

*Implementation note (WP1, replicates):* `R/replicates.R`.
* **JP check:** the reduced-n table is still in the JP after the harmonised text: it is in General Information G1
  *System Suitability* <G1-2-181>, 2.1.2 (not in 2.01 itself, which says "in principle 6" and allows fewer injections
  with an equivalent limit), in the revision made with the harmonised JP 2.00 (PMDA English text 001-2111eng, 2021).
  `jp_reduced` stays (code list and CHECK unchanged). A later JP edition was not checked.
* **JP rounding:** the JP tabulates the limit times the factor rounded to 4 decimals (0.8807, 0.7155, 0.4732); with
  the exact factor of the formula above, 10 % at n = 4 is 7.15 where the table says 7.16. `lcqc_rsd_limit()` rounds
  the factor to 4 decimals, which reproduces all 18 values. `jp_reduced` with n = 6 gives `upper`; n > 6 gives `upper`
  with the note "n > 6: limit for n = 6", as `rsdmax` does.
* **%RSDmax:** checked against the harmonised text in the PMDA's English JP 2.00 ("System repeatability – assay of an
  active substance or an excipient", Table 2.00-1); K = 0.349 as printed, t = `qt(0.95, n - 1)`, detail `t` rounded
  to 3 decimals. All 12 values are reproduced with the exact computation.
* **USP hint: dropped for now.** The "five / six injections" sentence is USP national text; it could not be checked
  against the official USP–NF (subscription; USP's PDF of the harmonised chapter could not be downloaded). Secondary
  sources (an instrument-vendor note of 2024) still quote it. WP5 does not show the hint until someone with USP–NF
  access confirms the wording (then it can be added with that citation). Recorded in `formula_specification.md`, open
  items.
* `lcqc_rsd_limit(rule, n, b, limit6)` returns `list(limit, problem, detail)`; for `fixed`, `limit6` is the limit
  itself (needs n ≥ 2).
* `lcqc_replicate_stats()` returns a data.frame (`peak_id`, `lineage_uid`, `name`, `quantity`, `n`, `n_total`, `mean`,
  `sd`, `rsd`, `min`, `max`) with `attr(, "values")` (one column per injection).
* `lcqc_replicate_eval(summaries, idents, specs, stat, run_values = NULL, reference = NULL)` has two more arguments
  than 7.1 (per-injection back pressure, the reference for `rt_dev_ref`), which the member evaluations need. It
  returns the columns of `lcqc_spec_eval()` with `attr(, "flags")` and `attr(, "stats")`. `each` shows the injection
  with the smallest margin to a limit (furthest outside when one fails), detail `{"stat","n","injection",
  "all_within"}`; `mean` the mean of the unrounded values, detail `{"stat","n"}`. A required peak missing in any
  injection fails (`missing_peak`, detail `{"injections":[...]}`); an optional peak absent from every injection is
  `optional_absent`; absent from some only, `no_value`.

*Implementation note (WP1, database side):* `lcqc_db_group_save()` passes each member's run values (from its current
evaluation, with the method's `bp_unit`) and the version's reference analysis to `lcqc_replicate_eval()`, and stores
its `attr(, "stats")` (without the per-injection values) as `stats_json`. Members: valid column tests of one column
whose current evaluations are of one version (codes `group_n`, `group_column`, `group_version`, `not_evaluated`,
`grouped`, `invalidated`); completeness counts every current column test of that column evaluated under that version
(or linked to it and not evaluated) that is in no valid group (`group_incomplete` with `$missing`). Hand-made groups
are ordered by `injected_at`, then the order given (no sequence number is stored for an analysis), and set
`injection_no`. Fewer members than `replicates` gives the group flag `replicates_n`. `lcqc_db_record(group = )` joins a
group only when its `members` already list the new analysis's uid (the batch writes the group after its members' uids
are fixed, F8; code `group_member`), and refuses a verdict given for a member (`grouped`). A group override reason is
stored in `replicate_group.verdict_reason`.

*Implementation note (WP1, adversarial review):* (a) While a group is valid its members are frozen with it:
`lcqc_db_evaluate()`, `lcqc_db_amend_run_values()` and `lcqc_db_resolve_ident()` refuse a member (`grouped`; the check
is in `.lcqc_db_reevaluate()`), and so does `lcqc_db_link()` (a member would otherwise decide another column's status
with the group's verdict). Invalidate the group, correct the analysis, form the group again. (b) Members must be
current (`not_current`: an analysis superseded by a valid re-processing) and of different injections (`same_injection`:
two members with the same raw chromatogram SHA-256 would count one injection twice). (c) The stored identification
rows carry no flags, so each member's current evaluation flags are passed to `lcqc_replicate_eval()` as the flags of
its identification and the group's evaluation raises them all (`unassigned_peak`, `ambiguous:x`, `ident_mismatch`,
...); a flag that every member raising it has acknowledged is acknowledged on the group with the members' reasons
(`"A-000124: reason; A-000125: reason"`). (d) `lcqc_db_acknowledge()` refuses an evaluation of an invalidated analysis
or group (`invalidated`). (e) The back-pressure unit is always the method's (`.lcqc_eval_compute()` sets it);
`lcqc_db_record()` and `lcqc_db_record_check()` check `run_values` as `lcqc_db_amend_run_values()` does (no
`bp_unit`; `bp` a positive number, code `number`; `NA` means not given at record time).

*Implementation note (WP1 follow-up, group rule):* a re-processing of a member of a valid group supersedes it (the
member is no longer current), so, as for an invalidated member (1.3), the group is invalidated in the same
transaction, by `lcqc_db_record(reprocess_of = )` and by `lcqc_db_set_relation(reprocess_of = )`, with the reason
"member A-000412 superseded by re-processing A-000415: <reason>"; the other members go back to their own automatic
verdicts and the result (and the event) carries `group_invalidated`. Invalidating was chosen over refusing because the
group rule of 1.3 already treats a member that stops counting this way, and a re-processing is a correction the
analyst should not have to prepare by hand; the group is then formed again (6.9) with the re-processing. A retest
supersedes nothing (no change). A re-processing that would join the very group of the member it supersedes
(`lcqc_db_record(group = , reprocess_of = )`) is refused (`grouped`).

*Implementation note (review of the WP1 follow-up, 2026-12-24):*
(a) **Manual pass.** A `manual` pass (set by hand on an analysis without an evaluation) that a later evaluation does
not confirm follows the automatic verdict (`fail`, or undecided for `incomplete`; source `auto`; a `verdict` event with
the evaluation's reason): under 1.4.0 a pass is never set by hand against an evaluation (`override_pass`). Only a
verdict set before 1.4.0 (`verdict_source` NULL) is kept as an `override` (note (g) above); a `manual` fail stays as
an override.
(b) **Save as new specification from a group** carries the group's override (verdict, `verdict_reason`, who and when)
onto the group formed again, with a `verdict` event (`carried_from`), as the one-off path keeps it. It is refused while
a draft of the method is open (`draft_exists`, with `draft_id` / `draft_no`): approving that draft later would retire
the saved version. Approving a draft numbered below the approved version needs `confirm` with `draft_older` (refused
otherwise, code `draft_older`).
(c) **Group rule, other direction.** An analysis whose re-processing is unlinked, pointed elsewhere
(`lcqc_db_set_relation()`) or invalidated (`lcqc_db_invalidate()`) is current again; a valid group of its column and
version without it is invalidated in the same transaction ("A-000412 current again (re-processing A-000415
unlinked): reason"); both functions return `groups_invalidated_current`.
(d) **`evaluation.spec_json`** has `CHECK (spec_json IS NULL OR (json_valid(spec_json) AND json_type(spec_json) =
'array' AND json_array_length(spec_json) > 0))` (0002 changed in place); `.lcqc_eval_results_sha256()` hashes any
stored text, `''` included. A database made by e82a894 (schema 2 without `spec_json`) is not repaired: that build was
never released.
(e) **Editing again.** Columns left out of `specs` keep the values of the set applied now (a one-off specification),
else the version's; `lcqc_db_spec_set(db, id)` returns the set applied in the shape of
`lcqc_db_method_definition()$specs` (attributes `version_id`, `spec_source`). The rows evaluated are read back from
the stored JSON (no precision lost between the group's evaluation and its members'). Ending a one-off that removed a
specification reports it in `spec_changes` with `added`.
(f) **Preview and the Save dialog.** `lcqc_db_spec_preview(db, id, specs, run_values = NULL)` computes what
`lcqc_db_spec_one_off()` would store, read-only (`applied`, `spec_source`, `unchanged`, `changes`, `results`,
`auto_verdict`, `flags`, `verdict`, `verdict_source`, `problems`). `lcqc_db_record(..., specs, spec_reason, spec_save =
c("one_off", "version"))` applies a set changed in the Save dialog in the record's own transaction (the record
evaluation stores the set and `spec_reason`; `"version"` saves and approves the new version first and links the
analysis to it); `lcqc_db_record_check(..., specs)` previews it.
(g) **`group_spec`** names the analyses and their sets in the message and carries `$analyses` (`analysis_id`,
`a_number`, `spec_source`, `spec_set`); `lcqc_db_spec_set()` of one member given to `lcqc_db_spec_one_off()` of the
others puts them on one set. An unknown `spec_source` filter value is refused.

### 2.5 Making a test method from the workbench

1. Process one good test chromatogram in tabs 1-8 as today, and type the peak names in tab 9.
2. *Products & methods > method > New version from current settings* (Phase 2). It copies peaks (with their
   `lineage_uid`), specs and certificate choices of the newest earlier version when there is one.
3. **Peaks** > *Take peaks from the loaded chromatogram*: one row per peak in tab 9's peak indices, named from tab
   9's names, window tR ± 3 %, `pick = flag`. The void marker is preselected as the first peak with k < 0.3.
4. **Specifications** > *Take specs from tab 9*: rows parsed from the `spec_*` texts. Missing types are added from
   the metric list: k, Rs, α, p/v, `n_peaks`, tR window and back pressure.
5. **Certificate**: asymmetry, plates (per column, per metre or both), resolution method, template, expected
   replicates, wavelength, test mix, pressure unit, reference analysis (when `rt_dev_ref` is used).
6. *Try on files…*: a dry-run batch (4.2) on any files, without saving: identification, flags and spec results per
   file, to check windows against real lot-to-lot drift.
7. *Approve* (2.1 checks).

---

## 3. Headless engine

### 3.1 Inventory first, then one mapping from settings to `chrom_*` arguments

**Engine inventory** (first deliverable of WP2, `design/phase3_engine_inventory.md`, F3). For each step (read,
baseline, smooth, detect, integ, dconv, psym, tplate, res, pv, retf, sepf, addmets, visc) a table of: every `input$`
id the tab code reads for the `chrom_*` call; its settings path in `get_current_settings()` (or "not in settings");
the reactive state it comes from (`sync$…`, `smoothing_temp`, `blank_state()`, closures such as `user_rt_window`);
its default; and the observer or `update_*_inputs()` branch that fills it, including the automatic ones (smoothing
auto-estimate, RT auto-fill, PDA wavelength, m/z). Known entries to start from: tab 4 `detect_mode_params()`
(`pdet_mode`, `rej_*`), the `chrom_detect` call (`apex_pars_*`, `mpts_*`, `crosspts_*`, `sn_win`,
`blank_state()$data`, `smoothing_temp$smooth`), tab 1 `user_rt_window`, `ad_read_shim()`, `read_data()`. Every
"not in settings" entry gets a decision: derived in the engine the way the observer derives it, or added to the
method settings with a default that reproduces today's behaviour (recorded as a settings upgrade in
`lcqc_settings_upgrade()`). The inventory is reviewed before any builder is written.

*Implementation note (WP2 stage A):* the inventory is written (`design/phase3_engine_inventory.md`; its section 13
proposes a decision for each "not in settings" entry, section 14 lists where this section and 2.1 differ from the
code). In short: baseline and smoothing only provide `chrom_detect()` arguments (detection redoes both) and both
always run in the app; symmetry uses baseline-resolved peaks, not "all"; Target mode reads the installed
`default_settings.json`, not the method; the chromatogram choice and the time/intensity columns are not in the
settings; Rs/α/p-v/k/addmets have no completion flag in `sync`; deconvolution and viscosity do not reach the bundle or
the digest; the ctx$column/conditions mapping (back pressure, viscosity, addmets t0) needs a decision.

New `R/engine_args.R`, internal except the entry point. Each step has a builder that takes the method settings
(after `lcqc_settings_upgrade()`) and a context, and returns the function and its arguments:

```
lcqc_step_args(settings, step, ctx = list())
    # step: read | baseline | smooth | detect | integ | dconv | psym | tplate | res | pv | retf | sepf | addmets | visc
    # ctx:  chrom (the read data), prev (outputs of earlier steps), ident (2.2), column = list(len_mm, id_mm, dp_um),
    #       conditions = list(flow, bp, ...), blank (blank chromatogram for S/N), smoothing_applied
    # -> list(fun = "chrom_detect", args = list(...), notes = character())   # notes: e.g. "t0 from the void marker uracil"
```

What moves into the package (the app then calls the package versions; behaviour unchanged):
* `legacy_method_fix()`, `plate_keys_fix()`, `setting_or_default()` -> `lcqc_settings_upgrade(settings)`;
* `read_data()` and `csv_table_start()` (`utils/data_loading.R`) -> `R/read_csv.R` (`lcqc_read_csv()`, without the
  `session` argument; the app wrapper keeps its notifications);
* the pure parts of `ad_read_shim()` (data source, PDA wavelength, m/z) and of `user_rt_window` (the rule, not the
  closure).

Everything else is **re-implemented** in the builders from the settings JSON, following the inventory, and the tabs
keep their own code in 1.4.0 (F4). The equivalence test (3.3) is what keeps the two identical.

**Named peaks override numbers** when `ctx$ident` is given (only the `LCQC_PEAK_NUMBER_FIELDS`):
* t0 = the void marker's peak number when the settings' t0 mode is "peak";
* `ref` = the reference peak;
* pairs for Rs, α and p/v = consecutive **detected** peaks for the peak table's Rs column (F22), plus every pair a
  spec names (by named peaks);
* `which_peaks` stays `"all"`, so unnamed peaks get results too.

A missing void marker with t0 mode "peak" gives no k (`no_value`), never a k computed from the wrong peak.

*Implementation note (WP2):* stage B, as built (decisions of the inventory, section 15):
* `R/settings_upgrade.R`: `lcqc_settings_upgrade(settings, legacy = TRUE, fill = TRUE, from_version =
  settings$lcqc_version, defaults)` (not `(settings)`): `legacy` as decided in 15.5; `fill = FALSE` gives only the
  version upgrades, which is what the app's loader applies before it sets the inputs (the app calls it so:
  `utils/db_method.R` `lcqc_apply_method()`); `fill = TRUE` adds what a fresh session holds after loading the file
  (`coerce_num()` of the number boxes of inventory 0.2 when their module is in the file, the `rej` rule, the defaults
  of `sn_win`, the p/v width, detection mode, target and ranking, `reprs_emg` exact/approx, `retf$ref`, then every
  missing or `null` setting from `default_settings.json`). The attributes `legacy`, `legacy_changed`, `plates_changed`
  are kept for the app's notes. `legacy_method_fix()`, `plate_keys_fix()`, `setting_or_default()`, `coerce_num()`,
  `rej_box_value()` and `app_default_settings()` stay in `settings_server.R` as one-line wrappers of the package's
  internals (`.lcqc_legacy_method_fix()` ...; `.lcqc_default_settings()` is the one reader of the defaults file,
  also for Target mode, R2).
* `R/read_csv.R`: `lcqc_read_csv(file_path, header = TRUE, sep = ",", dec = ".", name = basename(file_path), tr =
  identity)`. Its messages are classed conditions carrying the English `template` and `args`: error
  `lcqc_read_csv`, message `lcqc_read_csv_note`, warning `lcqc_read_csv_warning`; the app's `read_data()` is a wrapper
  that shows them translated as before. `csv_table_start()` and `detect_shimadzu_mode()` moved with it
  (`.lcqc_csv_table_start()`, `.lcqc_detect_mode()`; the app's names are wrappers). The other app helpers of 14.6
  (`csv_default_cols()`, `csv_time_unit_hint()`, `parse_num_list()`, `detect_rej_param()`, `detect_zscore_pars()` /
  `detect_mode_params()`, `decon_eligible_peaks()`, `parse_peak_indices()`) are re-implemented in `R/engine_args.R`
  (tabs unchanged, F4); the fixtures catch drift.
* `R/engine_args.R`: `lcqc_step_args(settings, step, ctx)` returns `list(fun, args, notes, refused)`: `fun = NULL`
  for no call (baseline None, signal smoothing None) and for the silent refusals of R8 (`refused` = the reason, notes
  `refused:<step> (...)`). Extra fields: read `format`, `rt_window`, `select`, `time_unit`; smooth `width` (the
  `chrom_width()` call; `args$pts`/`passes` are `"auto"` until it ran) and `applied`; baseline `applied`. The read
  itself (two reads when the RT window cuts a text/ANDI file, the chromatogram and columns, the CSV unit and window)
  is `.lcqc_engine_read(step)`; the blank `.lcqc_engine_blank()` (R11); `ctx$blank` may be a data frame or a path.
  Range checks of the app's badges (static and data-dependent) are applied by the builders: out of range stops with
  `lcqc_engine_step` (`$step`, `$code = "range"`); in tab 8 a **blank** box is a refusal instead (R8: the app's blank
  manual dead time, blank column values), an out-of-range number an error. Settings that were not upgraded are
  upgraded (method file) once and marked (attribute `lcqc_upgraded`), so the plate renaming never runs twice. (Review
  fix: `lcqc_settings_upgrade(fill = TRUE)` also sets `lcqc_version` to the running version, so its own output, also
  after a trip through JSON or the database, is not upgraded again; `fill = FALSE` keeps the file's version.)
* Named roles (3.1): dead time in mode "peak" (tplate, retf, res and sepf `ks`) = the position of the `void` peak of
  `ctx$ident`; a void marker named but not found refuses the step (`refused = "no void marker"`); `retf` `ref` = the
  `reference` peak (none when not found); pairs of Rs/alpha/p-v = consecutive detected peaks plus the pairs of
  `ctx$specs` (metrics `Rs_*` -> res, `alpha` -> sepf, `pv` -> pv) mapped through `ctx$ident`, appended in spec order.
  Symmetry keeps the resolved peaks (R4; a fused named peak gets a note).
* Column values (R10, extended): `ctx$column` / `ctx$conditions$flow`, else the settings' value **when it is a
  number** (a method file loaded with Save/load carries them; a database version has them blanked), else the default.
* Binary files: the engine reads `read_shim_bin(..., pda = FALSE, trange = c(lo, hi))` directly; the app decodes once
  with `pda = TRUE` and cuts the decoded data. Equal chromatogram passed on (fixture `lcd_legacy`); the reader
  arguments themselves are not compared for binary files.
* New keys of 15.4: the engine side is built (`""` = the app's rule; a missing name stops the read step with
  `lcqc_engine_step` code `chromatogram`/`column`), `lcqc_settings_upgrade()` adds them as `""`, and
  `lcqc_settings_hash()` drops them while `""` or absent (`.lcqc_settings_hash_optional`). The app side (saving the
  chosen chromatogram and columns, applying a wanted name) is not built yet: stage C / WP5.
* F1 is fixed in the app (tab 6 renders `crit_w_d`, tab 7 `crit_w_s`). A1 (`pv_outputs` in the clear lists of tabs 1
  and 2) is left for stage C with *Run all steps*.
* Fixtures (`tests/testthat/fixtures/engine/`, script `make_engine_fixtures.R`): `upgrade_<v>.rds` from the app's
  loader as it was at 9365608 (read with `git show`) for `method_1.0.0.json` (v1.0.0 defaults), `method_1.1.1.json`,
  `method_1.2.0.json`; `steps_<case>.rds` from tabs 1-8 run together under `shiny::testServer()` for four cases
  (`csv_default`, `shim_window`, `csv_seconds_target` with a blank and Target mode, `lcd_legacy` with the 1.0.0
  method file). The capture's "fresh session" is the defaults loaded with `update_selected_inputs()`, not the
  renderUI defaults; the reference-peak select is taken from its rendered HTML; the viscosity fractions as the
  renderUI sets them; deconvolution records the job's arguments (`plotset = "none"`) without running it.
  `testServer()` presses buttons the browser shows disabled: the one such case (Apply Deconvolution with nothing to
  deconvolve) is a refusal in the engine and in the test. `test-engine.R` compares with `expect_equal()` after
  integer/double normalisation; every captured call of the four cases matches.

### 3.2 `lcqc_process()`

```
lcqc_process(file, settings, method = NULL, column = list(), conditions = list(), blank = NULL, steps = NULL,
             format = "auto", progress = NULL, peak_edits = NULL)          # peak_edits: PE4
    # method = lcqc_db_method_definition() or list(peaks, specs, version fields); NULL = settings only
    # -> S3 'lcqc_run': list(file = list(name, sha256, md5, size, bytes), metadata, chrom, outputs = <named list of
    #    chrom_* return values>, ident, unassigned, summary, spec = <lcqc_spec_eval() result or NULL>, auto_verdict,
    #    flags, log = data.frame(step, fun, seconds, notes, warning), settings_sha256, match_sha256, results_digest,
    #    lcqc_version)
lcqc_run_bundle(run)      # results bundle version 2 (Phase 2 bundle + ident + run info; peaks$peak_name unchanged)
lcqc_run_write(run, file, registry = NULL, batch = NULL)   # format-2 .lcqc (3.4)
lcqc_file_meta(file, format = "auto")   # list(sample_name, sample_id, acquired_raw, acquired_utc, acquired_source,
                                        #      instrument_name, acq_method, sequence_no, bp_hint)
```

* `steps` defaults to the version's `steps` (2.1), run in the fixed order. A step that errors stops the run and
  returns `flags = "error:<step>"` with the message; the item is recorded as `error` (4.5).
* Warnings from the `chrom_*` functions go to `log$warning`. Nothing is printed: `cat()` output is captured.
* The bundle gains `bundle_version = 2L`, `ident` (data.frame), `unassigned`, `conditions$wl` and `run = list(engine
  = TRUE, batch_uid, item_seq, flags)`. `peaks$peak_name` stays the vendor name, so `lcqc_results_digest()` means what
  it meant in 1.3.0 (F2). `lcqc_analysis_summary()` reads bundle versions 1 and 2.
* `lcqc_file_meta()` builds an archive-style entry from the file and calls `.lcqc_raw_file_metadata()` (F26); per
  format it adds the acquisition method name and the sequence / vial / injection number where the format has them
  (WP2 checks Shimadzu ASCII and binary, ANDI, CSV: none for CSV), and the pressure hint.

*Implementation note (PE4, 2026-12-25; peak editor spec 6.3; `R/engine.R`, `R/analysis_summary.R`,
`test-engine-peak-edits.R`):* `peak_edits` is a peak-edit log or the bundle element of that name. After
`chrom_detect()` the engine calls `lcqc_peak_edit(det, log, match = "exact", on_fail = "error", blank = <the
detection's blank>, plot = FALSE)`, raises `target_short` from the base, adds flag `peak_edit` and writes one
`peak edit: <text>` line per row into the notes of the `detect` log row. It is a per-run input, never part of the
settings or `settings_sha256`. A table that is not a log, or a row that does not apply at detection, is refused with
`lcqc_process_args` (`arg = "peak_edits"`). `lcqc_run_replay()` passes `bundle$peak_edits$log`.
* Bundle (`lcqc_results_bundle_legacy()`), each element only when non-empty: `peak_edits = list(log, map, counts)`
  (changed from "the log": the flag detail needs the map; `counts = lcqc_peak_edit_summary()`), `peaks_excluded`
  (count) and `peaks_excluded_peaks = data.frame(peak_no, rt, area_pct)`, the area share among all detected peaks from
  the detection's `top_pa` (not from tab 5, which drops excluded peaks). The digest definition is unchanged.
* `lcqc_analysis_summary()`: `meta$n_peaks_edited`, `meta$n_peaks_excluded` (0 none), `meta$peak_edits_sha256` (NA
  none); `summary$peak_edits` and `summary$peaks_excluded` when present.
* Internals for the app: `.lcqc_content_run_inputs(content, dir)` (raw files, settings, method, column, conditions,
  blank, steps and edits of a format-1 or format-2 content), `.lcqc_unedited_run(content, method)` and
  `.lcqc_app_file_process(content, method, steps)`.

### 3.3 The app: Run all steps, and the equivalence test

* **Run all steps** (status bar, next to the method chip; enabled once a file is loaded). In
  `utils/db_engine_run.R`, `run_all_steps(session)` triggers the existing apply observers of tabs 2-8 in the method's
  step order and waits for each step's completion flag in `sync` before the next (a reactive state machine, not a
  loop that blocks). A step that fails stops the chain and shows which. Steps already done are run again; when the
  session has peak exclusions or hand-picked pairs, a confirmation lists what will be lost. With an armed version,
  this is the single-file path of 6.5. Without a database it works the same (the button is not a database feature).
* **No tab refactor in 1.4.0.** The tab servers keep their argument building and state writes. Refactoring them onto
  `lcqc_step_args()` is listed for a later release (12).
* **Equivalence test** (WP2 acceptance, `test-engine-equivalence.R`). For every reference chromatogram (the bundled
  examples, the Phase 2 fixtures and the Phase 3 synthetic test mixes, 9), tabs 1-8 driven through the app harness
  (9, `helper-app-harness.R`) and `lcqc_process()` on the same settings give the same `lcqc_results_digest()`; *Run
  all steps* after *Apply* gives the same digest as pressing the buttons. Any later change to a tab or a builder that
  breaks this fails the suite.

*Implementation note (WP5 and PE4, 2026-12-25; `utils/db_engine_run.R`, the status bar, `test-shiny-run-all.R`,
`test-peak-editor-tab4.R`):*
* Entry point `session$userData$lcqc_run_all_steps(from = NULL, keep_edits = NULL, confirm = TRUE, on_done = NULL,
  steps = NULL)` (TRUE when started or the confirmation is shown); state `lcqc_run_all_state` (running, step,
  failed_step, done_steps, review, stopped). Root inputs `lcqc_run_all_*` are never saved with an analysis.
* Each press is sent after the flush that finished the step before, so refilled fields (tab 8, an armed method) reach
  the browser first; while an arming fill is pending (`lcqc_db_link$fill_pending`, 6.5) the chain waits. A step's own
  result is cleared before its press: a press that leaves no result fails the step, one with no answer within 30 s
  fails with "did not start". Viscosity counts as done once pressed. Deconvolution waits for its job and stops at once
  on a failed, refused or cancelled job (tab 6's `ud$lcqc_decon_state`); tab 6's long-run question is answered
  "Run anyway" once, since the confirmation already gave the estimate.
* Steps: the armed version's steps, else `.lcqc_method_steps_of(NULL)`, in both cases plus every step done on this
  chromatogram; baseline and smooth always; `from = "integ"` keeps the steps from integ on.
* The confirmation appears only when something is lost (exclusions; tab-8 pairs and lists that differ from what a new
  detection fills in; held manual peak edits) or deconvolution is a step. With manual edits it asks **keep** (default:
  the log is replayed exactly on the new detection; when a row no longer applies, the chain stops after tab 4 with the
  editor open on the extent-matched log, `review = TRUE`) or **discard**. Tab 4 seams: `lcqc_pe$run_start()`,
  `replay(log)`, `run_end(log)`, `review_open()`.
* After every Apply in the peak editor the notice offers **Recompute integration and the later steps now** =
  `lcqc_run_all_steps(from = "integ")`. Tab 4 passes the database login (`lcqc_db_actor()$login`, `DOMAIN\user`) as the
  edit rows' `by`, which the four-eyes rule compares (5.5).
* Harness: `app_harness_run(..., run_all, run_all_from, keep_edits, peak_edits, before_run_all, extra_files,
  extra_server)` and `app_harness_run(workbench =)` (3.4). Tested: Run all steps = the buttons, keep = Apply + buttons,
  discard = unedited, Recompute from integ = Apply + buttons, a log that does not replay stops after tab 4. The
  equivalence test on an edited file (harness with `peak_edits` against `lcqc_process(peak_edits =)`) is added to
  `test-engine-equivalence.R` in WP5's last wave. *Built in wave 4:* "engine == app on an edited file"
  (`LCQC_FULL_TESTS`, `LCQC_EQUIV_FILES = "edited"`; the split test mix with its last peak deleted and the split
  naphthalene merged): same digest, peak table, results and every step's table. It found that tab 8 dropped the pair
  "merged peak / next peak" after Apply (fixed; peak editor spec 5.5 note). While Run all steps waits (for example for
  the fields an armed version fills) the harness lets the session's time pass (`session$elapse(1000)`, up to 30 s).

### 3.4 Batch-made analysis files (format 2) and opening them

```
header  = list(format = "lcqc-analysis", format_version = 2L, lcqc_version, saved_at, saved_by, computer, r_version,
               files = <name + md5>, registry = <Phase 2 header$registry>, batch = list(uid, seq, group))
content = list(kind = "engine", raw_files = list(list(name, bytes, md5, role)), settings, per_run = list(column,
               conditions, serial, run_values), method = list(version_uid, peaks, specs, cert), results_bundle,
               run_log, results_digest)
```

* The package's `LCQC_ANALYSIS_FORMAT_VERSION` (the highest version read) becomes `2L`. The app keeps writing its own
  `LCQC_ANALYSIS_FORMAT_VERSION <- 1L` (`session_state.R:38`): app files keep their Shiny state and stay format 1,
  with a version-2 bundle. `lcqc_analysis_file_read()` accepts format 1 and 2, and accepts content without `$state`
  when `content$kind == "engine"` (F5).
* **Opening is lazy** (F5). *Open* on a format-2 analysis (from the database, the batch review or Save/load) shows the
  **analysis page**: header, named peaks, spec results, flags, the chromatogram from the bundle's trace, and the run
  log, all read-only from the stored file. Nothing is recomputed.
* **Open in workbench** replays it, in `utils/session_state.R` after the clean-session reload of Phase 0:
  1. the raw file goes into tab 1 as the restore does;
  2. `settings` through `lcqc_apply_method()`, then `per_run` (the tracked fields of the Phase 2 link), then the
     method peaks (armed);
  3. *Run all steps* (3.3), with the time estimate shown first (deconvolution can take minutes);
  4. `lcqc_results_digest()` compared with the stored one. Equal: "Opened from the database: A-000124". Different:
     the chip turns amber ("This LCQC computes different results from the saved ones (saved with LCQC 1.4.0)"). The
     database keeps the saved results.
* A replayed analysis saved again is a re-processing of the original (Phase 2, 2.4).

*Implementation note (WP2 stage C, 3.2-3.4):* as built, in `R/engine.R`:
* `lcqc_process(file, settings, method, column, conditions, blank, steps, format, progress)` as specified; `settings`
  may also be the path of a method file. Steps: read, baseline and smooth always run (inventory 15.5); `steps = NULL`
  is the version's list, else the derived one of 2.1 (`.lcqc_method_steps_of()`), also without a method (baseline,
  detect, integ, tplate). An error in read/baseline/smooth/detect/integ stops the run (no bundle, no summary, digest
  `NA`); an error in a later step gives `error:<step>` and the other steps run (15.5). A refusal is a
  `refused:<step> (...)` note and no output. Warnings go to `log$warning`, messages to `log$notes`, `cat()` output is
  captured (`expect_silent()` holds). `target_short` is raised from the peak table (rows < target), never from text.
* The run object has the fields of 3.2 plus `bundle` (the v2 bundle), `settings` (as given) and `settings_used`
  (upgraded and filled), `method` (`list(version_uid, peaks, specs, cert, conditions, steps)`), `column`,
  `conditions` (the method's conditions, then the run's), `blank` (name, bytes, md5, sha256), `steps`, `format`,
  `inputs` (the tab-8 column values and tab-9 conditions as the app's inputs would hold them), `seconds`,
  `r_version`, `started_at`; `metadata` is `lcqc_file_meta()`. `match_sha256` is `.lcqc_settings_hash_core()` of the
  given settings when the method has named peaks, else `settings_sha256` (`lcqc_settings_hash()` of the given
  settings, so a run of a version's own `settings_json` matches it).
* The identification is made from the final peak table (the bundle's rule) after integ, before the first later step,
  so that the overrides of 3.1 apply; `lcqc_spec_eval()` gets `run_values = list(bp = conditions$bp, bp_unit =
  method conditions' bp_unit or "bar")`; `auto_verdict = lcqc_spec_verdict()`; flags = those of the evaluation (or of
  the identification without specs), `target_short`, `error:<step>`.
* `lcqc_run_bundle(run)` builds the bundle with the **same function as the app**: `lcqc_results_bundle_legacy()` over
  the content the app would hold (`sync` from the step outputs, the file entry in `state`, the column and condition
  inputs), then `bundle_version = 2L`, `ident` (without its attributes), `unassigned`, `conditions$wl` and `run`;
  `settings` is the settings as given. `lcqc_analysis_summary()` reads it unchanged (no code change needed).
* `lcqc_file_meta()` returns, besides the fields of 3.2, `file_name`, `format`, `acquired_tz_known`, `signal_unit`,
  `acq_method_path` (as written; `acq_method` is its file name), `vial`, `injection_no`, `bp_hint_unit`,
  `bp_hint_source`. Per format: Shimadzu ASCII `Method File`, `Vial#`, `Injection Count` (GC exports), pressure =
  median of a status-trace section whose name says pressure (e.g. `[LC Status Trace(Pump A Pressure)]`, times its
  intensity multiplier, in its unit; none of the example files has one, the test adds one); Shimadzu binary `Method
  File`, `Vial#`, no pressure (status traces are not decoded); ANDI `detection_method_name`, `autosampler_position`,
  `injection_number` / `sequence_number` when present; CSV nothing. **LabSolutions writes no batch line number into
  the data file**: `sequence_no` is `NA` for Shimadzu files, so the plan's order (4.1) falls back to injection time
  or the natural file-name sort. `.lcqc_raw_file_metadata()` now also returns the reader's whole metadata list as
  attribute `raw` (its fields unchanged).
* Format 2: `LCQC_ANALYSIS_FORMAT_VERSION` (package) is `2L`; `lcqc_analysis_file_read()` accepts content without
  `$state` when `kind == "engine"` and `raw_files` is a list. `lcqc_run_write(run, file, registry, batch)` writes the
  layout above with `content$steps` (the steps run after smooth) and `method$steps`; `raw_files` holds the blank
  (role `blank`; `type` `"file"`, or `"data.frame"` for a blank given as a data frame, whose bytes are its R
  serialization, review fix: the replay uses it); `per_run$serial` comes from `registry$serial`, `run_values` holds `bp`.
  A run without results is refused (`lcqc_run_failed`). New `lcqc_run_replay(file)` is the package side of *Open in
  workbench* (3.4 steps 1-4 at once: raw file and blank written under their own names, the given settings, per-run
  values and method through `lcqc_process()`): `list(run, saved_digest, digest, same, saved_with, header)`; an app
  file (format 1) is refused with `lcqc_run_not_engine`. **Until WP5**, the app's `lcqc_analysis_read()`
  (`utils/session_state.R`: *Open*, the reload after *Open*, *Load only its settings*) refuses a format-2 file
  (`content$kind == "engine"`) with "This analysis was made by a batch. It cannot be opened in the app yet."
  (translated) instead of reporting an empty restore as success; WP5 must route it to the analysis page.
* Review fixes (stage D): `lcqc_process()` refuses arguments it cannot use with class `lcqc_process_args` (field
  `arg`); "read" is accepted among `steps` (it always runs); a Shimadzu blank's reader output is captured; the
  caller's random-number state is kept around the `chrom_*` calls (deconvolution runs in-process, the app's in a
  callr process); tab 6's rule for "all" with other models or optimisers (dropped) is applied; the Russian words of
  `R/engine_args.R` are `\u` escapes (code ASCII).
* App harness (`tests/testthat/helper-app-harness.R`, spec 9): `app_harness_run(file, settings, blank, steps)` and
  `app_harness_settings(file, base)` (the defaults or a method, with the data source the file needs and
  `lcqc_version` "1.3.0" when missing). Fresh session = defaults through `update_selected_inputs()`, then the method
  through the real `lcqc_apply_method(skip_per_run = FALSE, legacy = TRUE, notify = FALSE)` (Save/load), then the
  file; the report module (`rpr`) is not loaded (tab 9 is not run; its conditions come from the settings on both
  sides). The deconvolution job runs in the test process with the job's arguments (no `Modeled Peaks` plot). Results:
  `lcqc_analysis_snapshot()` -> `lcqc_results_bundle_legacy()` -> summary -> digest, as the app's Save. *Run all
  steps after Apply* is not tested: *Run all steps* is WP5.
* Equivalence (`test-engine-equivalence.R`, `LCQC_FULL_TESTS=true`; `LCQC_EQUIV_FILES` selects cases): every step but
  dconv on the 33 files of `inst/extdata` with the default settings (`synthetic_delim.csv` with `;` and `,`, and once
  with the defaults, where both fail at read), the four stage-B cases (with the blank, Target mode, the 1.0.0 method),
  the Phase 2 example analysis (its raw file and settings), three test mixes (plain, impurity, split) and one case
  with deconvolution: identical digests, peak tables, results, chromatograms and step tables (tolerance 1e-12). The
  app needs about 10 s per file, the engine 0.3-3 s (`exgc_shim1.txt`, 195 peaks: 34 s).
* A1 is done (tabs 1 and 2 clear `pv_outputs`). `lcqc_settings_upgrade(list())` now gives the defaults (an empty
  list stayed empty). `fake_run()` is in `helper-p3.R`.
* Performance (spec 9, no deconvolution, this PC): `lcqc_process()` on the synthetic test mix with the test-mix method
  (9 steps) median 0.36 s (max 2.4 s), 20 files in sequence 9.7 s; with every step but dconv median 0.36 s. The
  target (median < 3 s) is a test (`test-engine.R`).

*Implementation note (WP5, 2026-12-25; `utils/db_replay.R`, `server_modules/db_stored_server.R`,
`utils/session_state.R`, `test-shiny-db-stored.R`):*
* The **stored-results page** is a large dialog, action `open_stored(analysis_id, file, name, origin)`, so that it opens
  from Save/load and the batch review too, which have no page area. Header (serial, files, saved at/by/computer, LCQC
  version, batch uid, seq and group, method version uid, steps, automatic verdict), the chromatogram of the bundle's
  trace with the named peaks, flags, named peaks, specification results and the run log, all read from the file; the
  specification results are `lcqc_spec_eval()` of the stored summary with the file's method and back pressure, so they
  equal the run's `auto_verdict`. Opened from the batch wizard it has *Back to the batch*. *Open* of a format-2 file
  (Save/load, database) routes here; a format-1 file given to it goes to the usual Open.
  `lcqc_analysis_read(file, engine = TRUE)` reads format 2 (the default still refuses, as before).
* **Open in workbench** (`open_in_workbench(analysis_id, file, batch, origin)` -> `ud$lcqc_open_workbench()`): asks
  first when data are loaded, does the clean-session reload, then four stages: (1) the file's settings through
  `lcqc_apply_method(legacy = TRUE)`, the data source taken from the raw file's format; (2) the raw file to tab 1 and the
  blank to tab 4 (a blank given to the batch as a data frame cannot go there: the final alert says so); (3) per-run
  values to the tab 8/9 inputs (not tracked as link fields) and the method armed: `arm_version()` when the open
  database has the file's version uid, else an arming from the file itself (`from_file = TRUE`, version id NA, which
  the Save dialog ignores); (4) Run all steps with the file's steps (confirmation only with deconvolution). The live
  digest is then compared with `content$results_digest`.
* Chip: `link$replay = list(a_number, same, saved_with)` is set when the results differ or the analysis came from the
  database (blue "Opened from the database: A-…", amber "This LCQC computes different results …"); a file from outside
  the database with the same results sets none. The origin's settings hash becomes the replayed analysis's, so a save
  is a re-processing of it. `link$batch_row` was removed in wave 4 (nothing read it): the batch save finds a
  hand-processed row by its raw SHA-256 (4.3, `lcqc_db_batch_hand_rows()`). The `batch` argument of Open in workbench
  stays (the stored-results page's "Back to the batch").
* *Load only its settings* of a format-2 file loads its settings, upgraded as a method file.

---

## 4. Batch processing

### 4.1 Plan: files, serials, roles, replicates

`lcqc_batch_plan(files, serials = NULL, run_values = NULL, db = NULL, lot = NULL, product = NULL, version = NULL,
replicates = NULL, blank_pattern = getOption("lcqc.batch_blank_pattern"))` builds one row per file:
* **Files.** A folder (desktop: the existing `lcqc_roots()` browser, local or UNC; every file of the tab-1 types, not
  recursive) or a list. **Order**: by injection time when every file has one, else by sequence number, else by a
  natural sort of the file name (`col2` before `col10`) (R2). The SHA-256 of each file is computed.
* **Duplicates** (R4). Two files with the same SHA-256 in one batch: the second is refused (`state = 'error'`,
  reason "same file as row n") and stays in the record. A file already recorded as a valid analysis gets the blocking
  flag `duplicate`. Two files with the same injection time get `same_injection`.
* **Metadata** with `lcqc_file_meta()`: Sample Name, Sample ID, acquired time, instrument name, acquisition method,
  sequence number, pressure hint.
* **Serial: every source is resolved** (R2). For each row: the pasted serial (one per line, matched to the test rows
  in the order above), Sample ID, Sample Name and file name, each through `lcqc_db_find_column()` (Phase 2, 4.3).
  * A pasted list whose length differs from the number of test rows is **refused**, with both counts shown.
  * All non-empty results agree -> that serial; `serial_source` = the first in the order pasted, Sample ID, Sample
    Name, file name.
  * Two non-empty sources disagree -> blocking flag `serial_conflict`: *Next* stays blocked until the row's serial is
    chosen by hand (`serial_source = 'chosen'`) with a reason (stored in `acks`).
  * Every candidate is stored in `batch_item.serial_candidates`.
  * The preview shows file name, Sample ID, Sample Name, pasted serial and the result side by side, with ✓
    (registered, in the chosen lot or product), ⚠ (a flag) or ✗ (unknown, scrapped or void), and *Register…* inline.
* **Run values** (back pressure): pasted as two columns `serial <TAB> value` (matched by serial), or one column with
  exactly one value per test row (else refused), or typed per row, or the file's hint. Shown next to the serial.
* **Role:** `test`, or `blank` when the name or Sample Name matches the blank pattern (default `blank`, `бланк`,
  `boş`, `kör`). The blank is used for S/N of the following injections when the method's S/N uses a blank.
* **Groups:** rows that resolve to the same serial form a replicate group, `injection_no` from the order above. A
  group size different from the version's `replicates` gives `replicates_n`; a gap in the sequence numbers of one
  serial gives `injection_gap` (R4).
* **Consistency** (R26): `instrument_mismatch` (only when an instrument is chosen and has a match text: the file's
  instrument name does not match it; Q10), `method_not_linked` (the version's method is not the serial's product's default method),
  `mixed_acq_method` (more than one acquisition method name in the batch), `retest` (the column already has a
  deciding analysis: a retest reason code is needed, R28), `status_shipped` (re-certifying a shipped or returned
  column needs a reason, R23).

### 4.2 Run, and the background job

`lcqc_batch_run(plan, method, workdir, run_values = NULL, progress = NULL)`:
* Runs `lcqc_process()` for each `test` row. `method = lcqc_db_method_definition(db, version)`. Column dimensions come
  from each serial's product, flow from the version's conditions, run values from the plan.
* Writes each run as a format-2 `.lcqc` into `workdir` (`<data dir>/batches/<batch uid>/<seq>.lcqc`) as soon as it
  is done, plus `plan.json`, `state.json` (per item: done, error, flags) and `summary.json`. Memory holds only
  summaries. A run continues from `state.json` after an interruption, and stops cleanly between items when a `STOP`
  file appears in `workdir`.
* Then computes the replicate statistics and group evaluations (2.4) and the per-item evaluations (2.3).
* *Try on files…* (2.5) is the same run on a draft version with a temporary workdir; it never saves.

**`db_bg_job()`** (new, `utils/db_pages.R`, F11). `db_bg_task()` stays for short tasks.

```
db_bg_job(kind, workdir, fun, args, session, on_done = NULL, on_error = NULL)   # -> job handle
    # one callr::r_bg worker per job; no modal
    # progress: the app polls workdir/state.json (written by the worker with a write-then-rename) every second
    #           and updates the status-bar badge "Batch B-…: 7/20" and the open wizard
    # cancel:   db_bg_job_cancel(job) writes workdir/STOP; the worker finishes the current item and exits
    # resume:   a new job on the same workdir skips the items state.json marks done
    # one running job per kind and session; closing the wizard does not stop it
    # test mode (option lcqc.bg_sync = TRUE): runs synchronously and writes the same files
```

One worker by default (`lcqc.batch_workers`); deconvolution makes runs slow, and the estimate shown before *Run* says
so. When the app closes, the worker ends with it; the batch is resumed from its folder.

### 4.3 Review and flags

`lcqc_batch_summary(batch, lang)` gives one row per column (a group or a single injection): serial, product, lot,
number of injections, retest count and the previous result; each release spec as value + PASS/FAIL (the mean for
groups) with the %RSD columns; `auto_verdict`; flags.

**Flags** (code list `flag`, each with its label and help text in `lcqc_labels()`):

| Flag | Blocking | Meaning |
|---|---|---|
| `missing:<peak>`, `optional_absent:<peak>` | no | a required peak not found (its specs fail) / an optional one |
| `ambiguous:<peak>`, `contested:<peak>`, `anchor_missing:<peak>` | yes | several candidates; a peak claimed by two windows; anchor not found |
| `unassigned_peak` | yes | a detected peak above `unassigned_max_pct` that no window claimed (impurity, split or extra peak) |
| `ident_mismatch` | yes | the record-time identification differs from the run's |
| `target_short` | yes | Target Peaks found fewer peaks than asked |
| `replicates_n`, `injection_gap`, `same_injection`, `duplicate` | yes | 4.1 |
| `serial_conflict`, `serial_other_lot`, `status_shipped`, `retest` | yes | 4.1 |
| `instrument_mismatch`, `method_not_linked` | yes | 4.1 |
| `serial_unknown` | blocks *Next* | the row must be registered, chosen or excluded |
| `mixed_acq_method` | no | 4.1 |
| `no_bp` | no | a back-pressure spec but no value: the verdict is `incomplete` until a value is given |
| `peak_edit` | yes | peaks edited by hand in tab 4 (PE4; app saves only, batches never edit); detail in `evaluation.flag_detail` |
| `peaks_excluded` | no | peaks excluded by hand (PE4), each with its area share |
| `peaks_excluded_unclaimed` | yes | an excluded peak with an area share >= `unassigned_max_pct` that no method window claims (PE4) |
| `error:<step>` | (item not saved) | processing error |

A **blocking** flag needs an acknowledgement on that row with a reason before a certificate can be requested for it
(R3). Acknowledgements made in the review are stored in `batch_item.acks` and in the evaluation's `acks`; later ones
in the request (`cert_request.acks`). `retest` needs a `retest_reason` code, `status_shipped` the reason for
re-certifying. Saving does not need acknowledgements; requesting a certificate does.

Per row: *Open* (the stored-results page, 3.4) and *Open in workbench* (replay; the batch row is remembered in the
session), *Exclude* (reason), *Set serial* (reason), *Acknowledge* (flag, reason), a run-value cell, and a thumbnail of
the trace over the product reference.

**A row processed by hand.** When the analyst opens a row in the workbench, changes something and saves it from the
Save dialog (a normal 1.3.0 save, linked to the column), the batch save later finds that analysis by the row's raw
SHA-256 (`analysis_raw_file`, valid, same column, saved after the batch started) and uses it for the row
(`source = 'app'`) instead of the engine file (F26). The review shows "processed by hand: A-000131".

*Implementation note (WP3 Build A, 4.1-4.3; `R/batch.R`, `R/batch_job.R`, `tests/testthat/test-db-batch.R`):*
* **Signatures.** `lcqc_batch_plan()` has one more argument at the end, `instrument = NULL` (Q10: `instrument_mismatch`
  needs the chosen instrument; `NULL` = with a database the only registered instrument,
  `lcqc_db_default_instrument()`, else none; `NA` = none chosen; otherwise id, uid or name). New exported
  `lcqc_batch_plan_set(plan, seq, serial = NULL, run_value = NULL, exclude = NULL, role = NULL, reason = NULL, db = NULL)`:
  the review actions before the run (*Set serial* with a reason, a typed run value, *Exclude* with a reason or take
  it back, change the role); the plan is derived again (groups, injection numbers, flags). The other signatures are
  those of 7.1; `progress` of `lcqc_batch_run()` is called before each test injection with `(done, total, seq,
  file_name)`.
* **Plan** = a `data.frame` in plan order (columns in `?lcqc_batch_plan`: file data, `state` `ok`/`error`/`excluded`
  with `reason_code` and `reason`, every serial source in `serial_candidates` (JSON `{pasted, sample_id,
  sample_name, file_name}`: a serial, an array when one source finds several, or null), `serial`, `serial_source`,
  the column with its product, lot, dimensions, status and earlier tests (`prior_analysis_id`, `prior_verdict`,
  `prior_tests`), `duplicate_of`, run values `bp_typed`/`bp_pasted`/`bp_hint` -> `bp` + `bp_source`, `group`,
  `group_n`, `injection_no`, `blank_seq`, `flags` and `acks` (list columns), `mark` (✓ `ok`, ⚠ `warn`, ✗
  `unknown`), `blocks_next`); attribute `batch` (what it was made with: lot, product, version, method, replicates,
  bp unit, instrument, database uid, order rule, blank pattern, pasted run values).
* **Refusals**: class `lcqc_batch_plan` with `$code`: `no_files`, `file_missing`, `serial_count` (`n_pasted`,
  `n_test`), `run_value_count` (same), `run_value_format`, `run_value_number` (`line`, `text`), `reason_needed`,
  `row_refused`; class `lcqc_batch_resume` (7.1) with `other_method`, `running`, `no_batch`. Their words, the item
  reasons, the review headings and the run statuses are new `lcqc_labels()` groups `batch_refusal` (parameters in
  braces), `batch_reason`, `batch_summary`, `batch_run_status` (EN/RU/TR; `test-spec.R` lists the groups).
* **Decided where 4.1 is silent:** the test rows a pasted list must match are the test files that are not refused
  (a refused copy of a file is no injection). Each source is resolved on its own through `lcqc_db_find_column()`
  (several serials from one source are a conflict too); a pasted serial the register does not know stays the row's
  serial (`serial_unknown`, *Register…*). A conflicting row has no serial (no group) until one is chosen. Without a
  database (headless use) texts are compared by `lcqc_key()` and the file name counts only when no other source
  gives a serial. The reason of a chosen serial goes into the row's `acks` under the flag it settles
  (`serial_conflict`, `serial_unknown`), else under `serial_chosen` (not a flag; kept as it is). `serial_other_lot`
  is also raised for a column of another product when the batch is for a product. `method_not_linked` is also raised
  when the product has no default method. `same_injection` ignores refused copies. `injection_gap`: a sequence number
  between a serial's first and last that is no row of the batch, or a gap in the files' injection numbers (Shimadzu
  GC `Injection Count`); LabSolutions files carry no sequence number (WP2), so for them the flag fires only on
  injection counts. `mixed_acq_method` looks at every file that is not refused, blanks included. Run values are in
  the version's `bp_unit` (bar without a version); a file's pressure hint is converted from bar, MPa, kPa, psi or atm
  (another unit: not used); typed beats pasted beats the file.
* **Blank:** LCQC has no method setting that says whether S/N uses a blank (tab 4 uses one whenever it is loaded),
  so every test row uses the last blank row before it (`blank_seq`; change a row's role to change that). Blank rows
  are not run and not saved as analyses; each analysis file keeps the blank it was made with (`raw_files`, role
  `blank`).
* **Run:** `method` is `lcqc_db_method_definition()` (or a list with `settings` and the fields `lcqc_process()` takes;
  `replicate_stat` from `method$version`); *Try on files* is the same call with a draft's definition and a temporary
  folder. Column dimensions come from the product (an empty one: the settings'/defaults), `bp` from the plan. Folder:
  `plan.json` and `method.json` (both `jsonlite::serializeJSON`, exact, so that a batch loads and resumes without
  the database), `state.json` (per item `pending`/`done`/`error`/`excluded`/`blank`, flags, verdict, analysis uid,
  item key; `n_total`, `n_done`, `n_error`, `current`, `status` `running`/`stopped`/`done`), `summary.json` (items,
  spec results per item and group, group statistics; the archive copy of 4.4), `<seq>.lcqc`, `STOP`, `RUNNING` (lock
  with the pid; a live other process -> `running`). JSON is written to a temporary file and renamed. A `STOP` file is
  checked before each item; one older than the last stop is removed when the batch runs again (so *Stop* then
  *Resume* works, and a *Stop* pressed before a job started is still honoured).
* **Resume:** a done item is kept when its key (raw SHA-256, column dimensions, `bp`, blank SHA-256, serial, column
  uid, group, injection number) is unchanged and its `.lcqc` exists; anything else is run again with a new analysis
  uid (a changed serial, a changed run value, a file written but not marked done when the worker was killed, and
  errors, whose cause may have passed). Another method version or settings in the same folder is refused.
* **Each analysis file:** `header$batch = list(uid, seq, group, injection_no, analysis_uid)`, `header$registry =
  list(db_uid, analysis_uid, serial, part_number, lot_number, method_version_uid)`; the analysis uid is made when the
  item runs (pass it to `lcqc_db_record(uid = )`). An item whose run stopped (read, baseline, smooth, detect or
  integ failed, or `lcqc_process()` refused its arguments) is `error` with the engine's message and has no file.
* **Memory:** `batch$runs` keeps per done item the summary (with its down-sampled trace), identification,
  specification results, flags, log, column, conditions and blank hash; no step outputs, plots, chromatogram or raw
  bytes (a 6-file batch object is well under 5 MB). `lcqc_batch_load()` rebuilds the same from the files (summary
  from the bundle, specifications evaluated again; nothing processed) and reports `interrupted` for a `running`
  state whose process is gone.
* **Groups (2.4):** `batch$groups` per serial with two or more test rows: `lcqc_replicate_eval()` of the done members
  (`stat` = the version's `replicate_stat`), its statistics, automatic verdict and the members' flags; a group with a
  member not done also gets `replicates_n`.
* **Review (4.3):** `lcqc_batch_summary()` gives one row per column as specified, with `spec_<id>` /
  `spec_<id>_pass` for every release specification (replicate ones included: the %RSD columns), `state` and
  `blocking`; attribute `labels` = the headings in the language. Excluded and refused files are not columns (they
  stay in `batch$items`).
* **Background job:** `db_bg_job()` belongs in the app (`utils/db_pages.R`) and the app is WP5's, so WP3 built the
  package side it wraps: `lcqc_job_start(kind, workdir, fun, args, sync = getOption("lcqc.bg_sync", FALSE))` (one
  `callr::r_bg` worker, supervised; it loads the same lcqc sources as the caller when lcqc was loaded with
  `pkgload::load_all()`; `fun` an lcqc function name or a function), `lcqc_job_status(job)` (running, finished, ok,
  error, `state.json`, done/total), `lcqc_job_result(job, wait, timeout)` (the value; the error raised again),
  `lcqc_job_cancel(job or workdir)` (writes `STOP`). The worker keeps its result in `<workdir>/<kind>.result.rds`.
  `db_bg_job()` = `lcqc_job_start()` + a `later` poll of `lcqc_job_status()` every second (badge "Batch B-…: 7/20",
  the wizard) + `on_done`/`on_error`; one running job per kind and session is the app's rule.
* **Performance** (this PC, one process, no deconvolution): a 20-file synthetic batch from plan to review table
  8.9 s (`lcqc_process()` median 0.36-0.39 s per file, analysis files written with xz); target < 90 s
  (`test-db-batch.R`). A real `callr` worker runs the same batch with identical digests (`LCQC_FULL_TESTS=true`).

*Implementation note (PE4, 2026-12-25; `R/db_eval.R`, `R/db_analysis.R`, `test-db-peak-edits.R`):*
* The three hand-edit flags are raised in `.lcqc_eval_compute()`, so only with an evaluation (a linked version with
  specifications). Re-evaluations (amend, resolve, evaluate, one-off, also against another version) carry them from the
  previous evaluation's detail; an analysis first evaluated after saving gets `peak_edit` / `peaks_excluded` from its
  row counts (automatic verdict not available, reason `not_recorded`). A replicate group takes its members' flags; the
  group evaluation has no detail of its own (the members' evaluations keep it).
* `peaks_excluded_unclaimed`: an excluded peak blocks when `area_pct >= unassigned_max_pct` of the version (NULL:
  never) and no method window claims its rt (rt windows as given, rrt windows on the identified anchor's rt).
* **Automatic verdict** (record and record check, outside the write transaction): when the summary has edits and the
  version has specifications and is not a draft, `lcqc_process()` runs on the file's raw chromatogram, settings, blank
  and per-run values with the version's definition and `peak_edits = NULL`, evaluated against the same specification
  set. Cached per (file SHA-256, version uid), 20 entries, so the Save dialog's repeated checks evaluate only the
  specifications. A version whose steps include `dconv`: not available (`deconvolution`); any failure: not available
  (`processing`).
* `evaluation.flag_detail` (canonical JSON, keys sorted): `peak_edit` = `{n, counts {moved, merged, deleted, joined,
  separated, split, added}, by [logins], reasons, lines (lcqc_peak_edit_text(), EN), peaks [{old, new, fate, into,
  area_share (0-1), ht_ratio, valley_ratio, possible_split, sn_own}], automatic {verdict, failing [{spec_uid, metric,
  value_printed, limit_lower, limit_upper, problem}]} | "not_available", automatic_reason (deconvolution, processing,
  not_run, other_version, not_recorded), edited_verdict, fail_to_pass (sticky across re-evaluations),
  with_exclusions}`; `peaks_excluded` = `{n, unassigned_max_pct, peaks [{peak_no, rt, area_pct (percent), claimed,
  blocking}]}`. A fail -> pass may also come from exclusions or hand-picked pairs (the engine has neither):
  `with_exclusions` says when exclusions exist, and the detail text says "edits or exclusions" then. The Apply reasons
  (`peak_edit$reasons`) are the default text of the acknowledgement everywhere. `lcqc_db_record_check()` returns the
  detail parsed and `peak_edits = list(n_peaks, moved, merged, deleted, joined, separated, split, added, n_excluded)`;
  `lcqc_db_evaluations()` and `lcqc_db_record()` return it as JSON text.

*Implementation note (WP5 wave 3, 2026-12-25):* the review's "processed by hand: A-…" is built:
`lcqc_db_batch_hand_rows(db, batch)` (exported; `batch` = an `lcqc_batch` or its working folder) returns
`data.frame(seq, serial, column_id, analysis_id, a_number)` with exactly the rule of `lcqc_db_batch_save()` (both call
`.lcqc_batch_hand_con()`): the row's raw chromatogram saved as a valid analysis of its column after the batch started,
outside any batch and not used by another batch. The wizard reads it again after every database write and shows it in
the Decision column.

### 4.4 Save (and request certificates)

`lcqc_db_batch_save(db, batch, instrument, test_mix, analyst, decisions = NULL, reasons = list(), acks = list(),
retest_reasons = list(), request = FALSE, langs = NULL, progress = NULL)` runs as one `db_bg_job`, with the Phase 2
discipline: archive copies outside transactions, short write transactions.
1. The `batch_run` row is written (status `saving`) unless it exists (resume).
2. Each column group: one archive put of its files (`analyses/`), then one write transaction with the analyses (the
   Phase 2 `lcqc_db_record` internals, with `batch_id`, `injection_no`, `retest_of` set to the column's prior
   deciding analysis with its `retest_reason` (F6), the evaluation, the verdicts), then the `replicate_group` row,
   its evaluation and the members' `group_id` (group first, F8), the `batch_item` rows, the status recomputation,
   `record_sha256` (manifest v2) and the events.
   * Decisions from the review (an overridden verdict, an excluded file, a chosen serial) need their reasons.
   * The analysis `uid` was made when the item ran, so a resumed save skips items already written.
3. A final transaction writes the excluded and error items, the counts, the archived `summary.json` (kind `batch`),
   the batch report PDF (`lcqc_batch_report()`, kind `batch_report`, subject = the first saved analysis plus the lot
   or product when the batch has only one; no document when nothing was saved, F19) and `saving -> saved`.
4. With `request = TRUE`: a certificate **request** (5.5) for every group or single analysis whose `auto_verdict` is
   `pass` and whose blocking flags are all acknowledged; the others are listed with the reason. Each request reserves
   its number. Nothing is issued here: the approver approves from the Approvals list (6.7).

The working folder is deleted after `saved`, once its files are verified in the archive. A batch left in `saving`
shows on the Batches page with *Resume* (needs its working folder) or *Abandon* (reason).

### 4.5 What the record keeps

* Every file of a saved batch is a `batch_item`: saved (with its analysis and source), excluded (reason) or error
  (message, including refused duplicates), with all serial candidates, flags and acknowledgements. The batch report
  lists them; the forward trace of a lot lists the batches and their excluded items.
* Each engine-made analysis keeps its own `.lcqc` (format 2) with the raw bytes.
* The batch's `settings_sha256` is the version's. Each analysis's `method_match` is computed by
  `lcqc_method_match()` (2.1), the same way for engine and hand-processed rows.
* (PE4) A hand-processed row with peak edits keeps them like any app save: `analysis.n_peaks_edited`,
  `n_peaks_excluded`, `peak_edits_sha256` (in manifest v2), the flags with their detail in the evaluation, and the edit
  log in the `.lcqc` file's results bundle. Engine-made rows never have edits (0, 0, NA).

*Implementation note (WP3 Build B, 4.4-4.5; `R/db_batch.R`, `R/batch_report.R`, `tests/testthat/test-db-batch.R`,
`tests/testthat/test-batch-report.R`):*
* **Signatures** as in 7.1. `lcqc_db_batch_save()` also takes the batch's working folder for `batch`; `instrument =
  NULL` is the instrument the plan was made with (Q10: `NA` = none; `instrument_mismatch` is computed again for the
  instrument given, `instrument_source = 'chosen'`). `decisions` = a list of decisions, each naming a row (`seq`) or a
  column (`serial`) with `verdict = "fail"`, `exclude = TRUE` or `specs` (a set as for `lcqc_db_spec_one_off()`) and
  its `reason`, or a `data.frame(seq|serial, verdict, exclude, reason)`. `acks` and `retest_reasons` are named by row
  (`seq`) or serial (a serial's value applies to each of its rows, a row's wins); one unnamed retest reason applies to
  every column tested before. `reasons` (`raw_duplicate`, `blocked_lot`, `test_mix_expired`) holds for the whole
  batch. `langs[1]` is also the language of the batch report (default English). `progress(done, total, serial)` is
  called after each column. The result: `batch_id`, `number` (`B-000012`), `uid`, `status`, `stopped`, `written`,
  `skipped` (serials), `items`, the counts, `document_id`, `requests`.
* **Refusals before anything is written**, class `lcqc_batch_save` with `$code`: `problems` (with `$problems`:
  `seq`, `serial`, `code`, `message`, every problem of every column at once: `serial_unknown`, `column_shipped`,
  `column_closed`, `blocked_lot`, `raw_duplicate`, `test_mix_expired`, `retest_reason`, `retest_code`,
  `reason_needed`, `decision_row`, `override_pass`, `ack_flag`, `hand_version`, `hand_grouped`), and on their own
  `not_done` (a batch stopped or interrupted), `other_database`, `no_version`, `version_draft` (*Try on files* is
  never saved), `already_saved`, `abandoned`, `spec_version`, `file_missing`. Their words are the new
  `lcqc_labels()` group `batch_save`; the report's words the group `batch_report` (EN/RU/TR; `test-spec.R` lists both).
* **One column = one transaction** (a group or a single injection), after the archive copies of its files (outside any
  transaction). `lcqc_db_record()` was split without a change of behaviour: `.lcqc_record_prep()` checks, reads,
  summarises and archives, and returns the write as a `function(con, ctx)`; the batch runs one per injection inside
  the column's transaction (with `batch`, the uid made when the item ran, `injection_no`, `run_values = list(bp)`,
  `retest_of`/`retest_reason`, the review's acknowledgements of the flags it carries, and the new internal argument
  `extra_flags`). Inside the transaction the analyses come first (each with its own evaluation), then the group row
  with its members' uids, its evaluation (`.lcqc_group_eval_con()`, as a hand-made group), `eval_id`, and only then
  the members' `group_id`/`injection_no` and mirrored verdict: "group first" (F8) is the group row before the members'
  `group_id`; the transaction makes it atomic. A batch group has no completeness rule (2.4: it holds every saved test
  file of its serial); a group verdict decision uses `.lcqc_group_set_verdict_con()`, split out of
  `lcqc_db_group_set_verdict()` without a change of behaviour. A version without specifications forms no group (its
  injections are saved one by one with their `injection_no`).
* **Flags and acknowledgements.** The plan's and the run's flags of a row (without `error:*`, `serial_unknown`,
  `serial_conflict`) are added to its evaluation's flags, so that they are acknowledged there and carried by later
  evaluations (`.lcqc_eval_carried_flags()` already keeps such flags); the evaluation's `acks` are the review's
  acknowledgements of those flags, `batch_item.acks` all of the row's (the plan's, e.g. a serial chosen by hand, and
  the review's). A group acknowledges a flag every member raising it acknowledged (as in 2.4), plus the review's for
  the group's own flags (`replicates_n`).
* **Retest** (F6, R28): `retest_of` = the column's deciding analysis when the column is saved (`v_column_latest`), or
  the plan's prior analysis when the deciding one is a row of this batch processed by hand; every injection of a group
  gets the same `retest_of` and `retest_reason`.
* **Rows processed by hand** (F26): the newest valid analysis of the row's column whose chromatogram has the row's raw
  SHA-256, with no batch, created after the batch started. It is used as it is (`source = 'app'`; its `duplicate`
  flag is dropped; its `batch_id` stays NULL, frozen by `analysis_identity_frozen`); in a group it must be evaluated
  against the batch's version and in no valid group (`hand_version`, `hand_grouped`); a one-off specification decision
  for its column is refused (change it on that analysis).
* **One-off specification in the review** (Q11): applied to every analysis of the column in its record transaction
  (`spec_save = "one_off"`, reason required), so the group is evaluated against the same set; it stays one-off (marked
  inside LCQC only; the report marks it with an asterisk). Saving it as a new version from the batch is refused
  (`spec_version`): the method editor or the column card does that.
* **Blank rows** are batch items with `state = 'excluded'`, `role = 'blank'` and the reason "blank injection" (the
  CHECK allows only saved, excluded and error); they do not count in `n_excluded`.
* **The last step is two transactions**: (1) the items not saved (excluded, refused, failed, blank) and the counts;
  then the report is drawn from `lcqc_db_batch()` (so that it lists every item) and archived with the summary outside
  any transaction; (2) the archive rows, the `batch_report` document (title "Batch report B-000012", subject the first
  saved analysis, lot and product of the batch row: the plan's, else the only one), `summary_sha256`,
  `report_document_id` and `saving -> saved` (event `status`). Each column writes an event `batch_save`; the batch row
  an event `create`. A resume after a stop between the two finds the items written and goes on.
* **Resume and STOP**: the batch row is found by its uid; columns whose batch items exist are skipped (the uid and file
  checks of `lcqc_db_record()` would refuse a second copy anyway). A `STOP` file honoured by the save is one written
  after the save started (a `STOP` left by a stopped run is not); the save then returns `status = "saving"`,
  `stopped = TRUE`. Progress goes to `save.json` in the working folder (`state.json` keeps the run's state for
  `lcqc_batch_load()`). The working folder is deleted after `saved` once each engine analysis file is found in the
  archive with its SHA-256 (option `lcqc.batch_keep_workdir = TRUE` keeps it); the job worker makes the folder again
  to keep its `<kind>.result.rds`.
* **Requests** (step 4): a hook only. A column (group or single analysis) is a candidate when its automatic verdict and
  verdict are pass and every blocking flag of its items and group is acknowledged; WP4's
  `lcqc_db_certificate_request(db, column =, langs =, acks =)` is called for each candidate when it exists, else the
  candidates are listed with `problem = "not_available"` (`requests`: `serial`, `column_id`, `analysis_id`,
  `group_id`, `eligible`, `problem` (`not_passed`, `unacknowledged`, `not_available`, or the refusal code),
  `request_id`, `number`).
* **Abandon** (`lcqc_db_batch_abandon()`): reason required (`lcqc_db_reason_needed`), only from `saving`
  (`lcqc_db_transition`, code `batch_status`); the reason goes to `batch_run.comment` and the `status` event; the
  columns saved before stay saved.
* **Queries**: `lcqc_db_batches()` adds `number`; `lot` takes child lots and also finds batches that tested a column of
  the lot (likewise `product`). `lcqc_db_batch()` (class `lcqc_db_batch`) also returns `spec_results` (the rows of the
  current evaluation of each group and of each single analysis) and `specs` (the version's, with peak names), which
  the report needs; items carry `serial`, `part_number`, `lot_number`, `a_number`, `g_number`.
* **`lcqc_batch_report()`** lives in `R/batch_report.R` (7.1 puts it in `R/cert_pdf.R`, which is WP4's). It takes a
  batch run and not saved (marked "Not saved (review copy)") or `lcqc_db_batch()`: summary and counts, results per
  column (at most 7 specifications per table, values outside their limits in bold dark red), the files, the flags with
  their acknowledgements; numbers through `.lcqc_format_number()` (decimal comma in RU/TR); no logo or company block.
* **Trace** (added after the review): `lcqc_db_trace()` returns `batches` (the batches that tested the traced
  columns, and in a forward trace those made for the lots: number, status, start, counts and `not_saved`, the test
  files not saved with their state and reason); the trace PDF and CSV print them.
* **Performance** (this PC, one process): a 20-column synthetic batch saves in 2.1 s with its report (target < 30 s,
  `test-db-batch.R`; the run from plan to review 8.2 s).

*Implementation note (WP3 review fixes; each with a regression test in `test-db-batch.R` or `test-batch-report.R`):*

* **Working folder**: `lcqc_batch_run()` refuses a folder that holds anything but a batch's own files (`plan.json`,
  `method.json`, `state.json`, `summary.json`, `save.json`, `<seq>.lcqc`, `RUNNING`, `STOP`, their temporary files),
  e.g. the folder of the raw files (code `workdir_foreign`). The save removes only those files, and the folder only when
  it is then empty; a save refused as `already_saved` cleans a folder a crash left behind. A job's result is kept
  beside its folder (`.<folder>.<kind>.result.rds`), also in the synchronous mode, and stays with the job handle.
* **Lock**: `RUNNING` and `state.json` hold the process id, its start time and the computer; a process id used again
  by another program is no lock; a lock of another computer is held until `lcqc_batch_unlock()` (new, exported)
  breaks it. A `STOP` file older than the end of the last run is removed by the next run.
* **Plan**: a file that cannot be read (no SHA-256, e.g. held by the acquisition software) or a text file with no table
  of numbers (fewer than three lines with two numbers in its first 256 kB) is refused as `unreadable`, silently; no two
  files without a SHA-256 are "the same file". Plan order by injection time only when every time knows its time zone
  alike; `same_injection` also for the same name with another extension (an `.lcd` and its ASCII export) and for the
  same Sample Name and vial within a minute. A column of a child lot of the batch's lot is not `serial_other_lot`. A
  serial chosen by hand is kept in the plan's `chosen` column (it survives blank and back); cleared, its
  acknowledgement goes. Run values: a back pressure is a positive number (0 or less refused, `run_value_number`; a
  file's hint of 0 is none); an empty cell after a serial is no value; a unit after the number (bar, MPa, kPa, psi,
  atm) is converted to the method's; a value for a serial not in the batch is refused (`run_value_serial`). Once a
  save has started (`save.json`), a run with other files, rows, roles or serials is refused (`save_started`).
* **Save, names**: in `decisions`, `seq` is a row and `serial` a serial number (digits only included); names of `acks`
  and `retest_reasons` are serials when a row has that serial, else row numbers.
* **Save, checks before writing** (new codes `run_value`, `analysis_exists`, `plan_changed`, `already_written`):
  every needed `<seq>.lcqc` exists and is not saved already (by uid or file SHA-256); back pressures are positive; a
  verdict for a single row processed by hand is refused (set on its analysis); on a resume the rows saved by the
  earlier save must hold the same files, and their exclusion, verdict, one-off specification and acknowledgements
  cannot change. A row whose chromatogram a valid analysis of the same column already holds gets `duplicate`; a row
  processed by hand is used by one batch only. A group that lost a member excluded in the review is judged (pass set
  by hand, the review) on the verdict of the injections saved. A version without specifications: acknowledgements stay
  in the batch items, a verdict of the review goes to each analysis, and the injections of one column count as one
  column.
* **Save, in the write**: the column's deciding analysis is compared with the one checked; a test saved meanwhile
  (another computer) stops the save before that column (`changed`), and the next save asks for the retest reason. A
  refused copy of a blank is an `error` item with its reason. A single row processed by hand keeps no injection number.
  An instrument offered because it is the only active one is recorded as `metadata` only for the rows whose file names
  it, otherwise without a source; a chosen one is `chosen`.
* **Report**: the copy filed with the batch says `saved`. Tables wrap every cell and heading to its column (nothing is
  cut); a column is at least as wide as its longest word and its limit line; at most 5 specifications per table.

---

## 5. Certificates

### 5.1 Column test certificate: content (default layout)

A4 portrait (Letter in 1.4.1). One page in the normal case; the peak and specification tables continue on page 2
when long. Every item below is a template switch (5.3).

1. **Header**: logo (left, up to 45 × 18 mm); company block (right: name, address lines, phone, web, e-mail); title
   (5.10 "Terms", editable per language); certificate number and revision ("Rev. 1, supersedes CC-2027-00012 rev. 0"
   when reissued), issue date.
2. **Column**: product name, part number, phase, USP class (`usp_class`, e.g. L1), dimensions (L × i.d. mm), particle
   size (µm), pore size (Å), serial number, lot number, packing date, storage solvent. Any further product, column or
   lot attribute the manufacturer keeps can be printed with a *Field* block (5.3). No packing-material (sorbent)
   data by default: LCQC is for column QC (2026-12-23).
3. **Test conditions**: mobile phase, flow (mL/min), temperature (°C), detection (`wl`), injection volume (µL), test mix
   with its lot and expiry, instrument with its qualification reference, test date (**date only**, company time zone,
   R22), back pressure in the method's unit with "system pressure subtracted" when `bp_corrected`, method name and
   version, number of injections.
4. **Chromatogram**: the column's chromatogram at full resolution (from the analysis file; the 1,500-point trace only
   as a fallback), named peaks numbered by `seq`. For a group, injection 1, and the caption says so. (Reference overlay:
   1.4.1, 5.8.)
5. **Peak table**: No., name (in the rendition's language), tR (min), k (header names the t0 marker: "k (t0: uracil)"),
   N per column and/or per metre (`plates_per`, the label naming the method: "N (USP, half height)/column"),
   asymmetry ("Symmetry factor, 5 % height" or "Asymmetry factor b/a, 10 % height", R6), Rs to the adjacent
   detected peak (marked † when that peak is unnamed, F22), α when the template asks, concentration when given. Values
   use the spec's decimals wherever a spec exists for that metric and peak, else the template's (R20). For a group the
   values are means, and an extra block gives %RSD of tR and area per peak.
6. **Specifications**: analyte, parameter, specification ("≥ 12 000", "0.90–1.30", "≤ 180 bar", "%RSD area ≤ 0.85"),
   result as printed, Conforms / Does not conform per row. Info rows are marked "for information".
7. **Result**: a boxed overall result in the rendition's verdict wording (5.10).
8. **Statements**: free text per language from the template. The default block (editable) contains the decision rule
   ("Results are rounded to the number of digits of the limit and compared directly with it (simple acceptance, no
   guard band)") and "The results relate only to the column identified above" (ISO/IEC 17025 7.8.6, 7.8.2.1, R7),
   plus "The column was tested under the conditions above; results under other conditions may differ".
9. **Release**: tested by (analyst, test date); approved by (the signatory's registered name and title, approval date
   and time, company time zone). Optional blank lines for a handwritten signature.
10. **Footer, on every page**: certificate number and revision, "page x of y", form number with the template version
    ("QA-F-012 · template v3"), "Electronically generated; verify with code 3FA2-91C0-7B" (R27), the lookup URL as
    text when set, and "LCQC 1.4.0 · A-000124 · record 3fa291c0…". With a deviation, "Deviation ref. DV-0042" when the
    template asks (R10).

### 5.2 Lot certificate (1.4.1 by default, Q6)

Decided 2026-12-23: LCQC is for **column** quality control only. A lot certificate summarises the **column tests** of
one lot (the lot printed on the columns' certificates); it holds no packing-material (sorbent) data: no particle size
distribution, surface area, %C or metals. Its layout is a template of kind `lot` (5.3), so the same blocks and editor
apply. The criteria come from the product line's approved `lot_spec_version` (R11), whose `items_json` holds only
statistics of column test results:

```
[ {"type": "stat", "metric": "k", "peak_lineage": "<lineage_uid of toluene>", "stat": "mean",
   "lower": 2.8, "upper": 3.4, "decimals": 2, "severity": "release"},
  {"type": "stat", "metric": "N_USP", "peak_lineage": "<naphthalene>", "stat": "rsd", "upper": 8, "decimals": 1,
   "severity": "info"} ]
```

1. **Lot**: lot number, product(s) packed in it, manufactured on; further lot attributes through *Field* blocks.
2. **Column test statistics** (`lcqc_db_lot_stats()`): one row per `stat` item: metric × named peak (by
   `lineage_uid`) × statistic (n, mean, SD, %RSD, min, max) over the basis columns' deciding analyses (group means for
   groups). Basis: **every tested column** (`basis = 'tested'`; `passed` is an option), and the certificate always
   prints "n tested / passed / failed" (R13, Q8 decided). Statistics are per method version; deciding analyses under
   different versions are refused unless the lot specification lists those versions in `equivalent_versions`. Fewer
   basis columns than `min_columns` (default 3, Q8) is refused.
3. **Columns** (optional appendix page): serial, product, test date, verdict and certificate number.
4. **Overlay** (optional): up to 30 of the lot's chromatograms overlaid or offset-stacked (Phase 2 trace files).
5. **Result**: issued only when every release item conforms. A failing lot gives a downloadable, unnumbered "lot
   report" marked "Not a certificate".

The payload freezes the basis: the request links every basis column (`subject`) and its deciding analysis (`basis`)
(R12), and the value of every lot attribute a *Field* block prints. Columns tested after issue give an informational
notice ("n columns tested since"), not a basis change (R13).

### 5.3 Templates and the layout editor

Wanted by the user (2026-12-23): LCQC serves **all** column manufacturers, so each must be able to lay out its own
certificates and save the layouts as templates, as flexibly as possible. A template (`cert_template`, kind `column`
or `lot`) has versions (`cert_template_version`): draft (editable) -> approved (frozen by trigger; only approved
versions issue) -> retired (R11). *Edit* on an approved version makes a new draft copy; approving it retires the
previous one. Product lines point to a template; a method version can point to another one; issue uses that
template's approved version.

**Layout model: a flow of blocks.** `layout_json` holds page settings, the company data, and an ordered list of
**blocks**. Blocks are laid out top to bottom; a block is `full` or `half` width, and two consecutive half blocks
share a row (left, right). A block that does not fit on the page moves to the next page; tables split across pages
with their header row repeated; `keep_with_next` keeps a heading with what follows. Free positioning on a canvas
(x/y coordinates) is **not** used: texts are about 30 % longer in Russian than in English, and tables grow with the
number of peaks, so absolutely placed boxes would overlap; a flow of blocks keeps every language and every test mix
printable from one layout, and still lets each maker order, add, remove and size the parts as it likes.

```
{ "page": {"size": "A4", "margins_mm": [15, 15, 15, 15], "font_size": 9, "accent": "#1F4E79",
           "header_repeat": true, "footer": {"number_rev_page": true, "form_number": "QA-F-012"}},
  "languages": {"default": "en", "allowed": ["en","ru","tr","en+ru","en+tr"]},
  "company": {"name": {"en": "...", "ru": "...", "tr": "..."}, "address": {"en": ["...", "..."], ...},
              "phone": "...", "web": "...", "email": "...", "logo_sha256": "..."},
  "blocks": [
    {"type": "header", "width": "full", "logo": "left", "title": {"en": "Column Test Certificate", "ru": "...", "tr": "..."}},
    {"type": "column", "width": "half", "fields": ["product", "part_number", "serial", "lot", "dimensions", "particle_size",
              "pore_size", "phase", "usp_class", "packing_date", "storage_solvent"]},
    {"type": "conditions", "width": "half", "fields": ["mobile_phase", "flow", "temperature", "detection", "injection_volume",
              "test_mix", "instrument", "test_date", "back_pressure", "method"]},
    {"type": "chromatogram", "width": "full", "height_mm": 70, "label_peaks": "name", "reference_overlay": false},
    {"type": "peaks", "width": "full", "columns": ["name", "rt", "k", "N", "N_per_m", "Tf5", "Rs"]},
    {"type": "specs", "width": "full", "columns": ["parameter", "peak", "spec", "result", "conforms"], "print_rule_basis": false},
    {"type": "result", "width": "full"},
    {"type": "text", "width": "full", "text": {"en": ["<decision rule>", "<results relate only to>"], "ru": [...], "tr": [...]}},
    {"type": "field", "width": "half", "label": {"en": "Shipping solvent", ...}, "source": "product.storage_solvent"},
    {"type": "release", "width": "half", "signature_lines": false},
    {"type": "qr", "width": "half", "size_mm": 22, "with_url": true} ],
  "lookup": {"url": "https://www.example.com/coa?pn={part_number}&sn={serial}"},
  "deviation_print": "ref" | "none", "evaluation_print": false, "retest_after_return_print": true,
  "decimals": {"rt": 3, "k": 2, "N": 0, "asym": 2, "Rs": 2, "alpha": 2} }
```

* **Block types** (1.4.0): `header` (logo, company block, title, number/revision/date), `column`, `conditions`
  (each with a chosen, ordered list of fields), `chromatogram` (height, peak labels by name or number, axis ranges
  from the method or automatic), `peaks` and `specs` (chosen, ordered columns; per-column label override per
  language), `result` (overall PASS/FAIL), `text` (free text per language; tokens such as `{serial}`, `{lot}`,
  `{part_number}`, `{test_date}` are filled in), `field` (one labelled value from any stored product, product line,
  column, lot (`lot_property`), method or instrument attribute, so a maker can print what its own customers expect
  without a code change), `image` (an archived PNG/JPEG, e.g. an accreditation mark), `release` (analyst and approver
  with role and date; optional signature lines), `qr` (QR code with or without the URL under it), `spacer`,
  `page_break`. Lot templates add `lot_stats` and `lot_columns`. Every block has `width`, `keep_with_next` and an
  optional heading per language. The texts of the fixed terms (titles, column headers, PASS/FAIL words) come from
  `lcqc_labels()` and can be overridden per template and language (5.10).
* **Validation** (`lcqc_template_validate()`): known block types and fields, required blocks present once (`header`,
  `result`, `release`; `specs` for column certificates), every allowed language has its texts (missing ones fall back
  to EN with a warning in the editor), fills in defaults. A layout that cannot be drawn is refused with the reason.
* **Templates as files.** *Export* writes a `.lcqctemplate` file (the JSON with the logo and images embedded, UTF-8,
  with its SHA-256), and *Import* creates a new draft from one, so makers, sites and LCQC itself can share layouts.
  LCQC ships a few starting layouts (compact one-page, detailed with appendix, two-language side by side), each a
  file the user imports and adapts.
* **Which template.** Column certificate: the method version's `cert_template_id`, else the product line's, else
  the template whose uid is `meta.default_cert_template_uid` (F25). The app creates "LCQC default" (draft) on first
  use and asks for it to be completed and approved. Lot certificate: the line's `lot_template_id`.
* **Logo and images.** PNG or JPEG, archived as kind `asset`, referenced by SHA-256, read with `magick` and scaled to
  at most 800 px. SVG and PDF are refused, with the reason.
* **Editing** a draft goes through `row_version`, with an event holding the old and new JSON; approval and retirement
  through `lcqc_db_template_status()`.
* **Preview** (`lcqc_certificate_pdf(..., preview = TRUE)`) draws "PREVIEW – NOT A CERTIFICATE" and no number, from a
  chosen saved analysis (default: the newest passing analysis of a product using the template) or from a built-in
  synthetic payload. The PDF and the editor's live preview are drawn by the same grid code (5.10), so what the editor
  shows is what prints.
* `page.size` other than A4 is refused until 1.4.1 (F28).

**The layout editor** (app, 6.4): three panes.
* **Blocks** (left): the block types; drag one into the layout, or click *Add*.
* **Layout** (middle): the template's blocks as a list of cards; **drag to reorder** (HTML5 drag and drop in a small
  JavaScript file of the app, `www/js/lcqc-sortable.js`, about 150 lines, keyboard alternative *Move up / Move down*
  for accessibility; no new dependency), a width toggle (full / half), *Remove*, and the block's settings (fields and
  columns as checklists that can themselves be dragged into order, texts per language, sizes).
* **Preview** (right): the page as it will print, redrawn about half a second after each change
  (`renderImage` of the same grid drawing at screen resolution), with a language selector, a page selector, the
  sample analysis selector and *Open PDF*. Clicking a block in the preview selects its card.
Undo/redo of the last 50 edits in the editor session; *Save draft* writes the version (with the event); leaving with
unsaved changes asks first.

**Analysis reports (tab 9) on the same engine (1.4.1).** The user also asked to save report templates: the analysis
report of tab 9 gets the same block model and editor in 1.4.1 (its sections become blocks; the current report is the
first shipped layout), so one layout engine serves reports and certificates. Until then tab 9 keeps its section
switches.

### 5.4 Numbering

* Formats are database-wide in `meta` (`cert_format_column`, `cert_format_lot`), edited on the Settings page. Tokens:
  `{YYYY}`, `{YY}`, `{#…}` (a zero-padded counter of that width) and literal text. A format with `{YYYY}` or `{YY}`
  restarts each calendar year **in the company time zone** (`meta.company_tz`, R21); the period is that year.
* **Reserve** (`.lcqc_cert_reserve(con, kind, at)`, inside the request transaction): `INSERT INTO cert_number … SELECT
  COALESCE(MAX(seq), 0) + 1 … WHERE kind = ? AND period = ?` under `BEGIN IMMEDIATE` (F24), with a `reserve` event.
* **Use** at approval (the issue transaction sets `cert_number.document_id`), or **lapse** with the reason when the
  request is rejected or withdrawn (same transaction). A failure while drawing, archiving or writing at approval does
  not consume the number: nothing was written, the request stays pending with its number, and the approval can be
  repeated (renditions already archived are content-addressed and are simply found again).
* The quick check lists pending requests older than 30 days (a reminder, not an error). The Settings page lists
  lapsed numbers. Every number is on a certificate, on a pending request, or lapsed with a reason. Numbers are never
  reused; changing the format renumbers nothing.

### 5.5 Request, approve, reissue, void

**Rules** (`.lcqc_cert_rules(con, request)`, one function used by the dry run `lcqc_db_certificate_check()`, by the
request, and again at approval, where the basis may have changed). Each rule
returns a code, a state (ok / warn / refuse) and parameters; the text comes from `lcqc_labels()`. For a **column
certificate**:
1. The basis analyses are current (not invalidated, not superseded by a re-processing) and recorded for this column;
   for a group, the group is valid. The basis is either one analysis with `verdict_source = 'auto'`, or one group with
   group `verdict_source = 'auto'`.
2. The basis evaluation's `auto_verdict` is `pass`, and the column's deciding analysis (`v_column_latest`) is in the
   basis (a later retest means requesting from the retest).
3. Every blocking flag of the basis evaluations is acknowledged with a reason (at save or in the request) (R3).
4. The column is not `scrapped` or `void`; the lot is not `blocked` (a blocked lot needs a reason). A `shipped` or
   `returned` column needs a reason, and the template may print "Re-test after return" (R23).
5. `method_match = 1`, or a **deviation**: a deviation reference (`DV-…`, the lab's own number) and a reason; the
   approver must then be a different login (R10).
6. The test mix was not expired on the injection date (a refusal unless handled as a deviation). Instrument
   qualification (Q10, decided 2026-12-23: optional and off) is checked only when `meta.require_qualification = 1`
   and an instrument is chosen; choosing an instrument is optional.
7. An approved template version resolves (5.3), and every requested language is allowed.
8. There is no issued certificate and no pending request for the column (else this is a reissue, or the request is
   refused by the unique index).

Lot certificates: the lot is not blocked; an approved lot specification exists; at least `min_columns` basis columns;
one method version or declared-equivalent versions; every release item conforms.

**Approval rules** (at approval only): the approving login is an active `signatory`; when `meta.cert_four_eyes = 1`,
it differs from the requester's login and from the `saved_by` login of every basis analysis. Otherwise (the default,
also when the request has a deviation: Q2, decided 2026-12-23) self-approval is allowed and recorded
(`certificate.self_approved = 1`, printed nowhere).

* **Request** (`lcqc_db_certificate_request(db, column | lot, basis = NULL, langs, deviation = NULL, acks = list(),
  reason = NULL)`): the rules; then one write transaction: reserve the number, insert `cert_request` (`pending`) with
  the frozen basis (uids of analyses, group, evaluations), the `request` event. Refusals are returned with their
  rules; nothing is written.
* **Approve** (`lcqc_db_certificate_approve(db, requests, reason = NULL)`, one request at a time inside, F10):
  1. re-check the rules and the approval rules (refuse: the request stays pending and shows why);
  2. build the payload with `issued_at` = `approved_at` = now, the signatory's name and title, and the number;
  3. hash it; derive the verify code (first 10 hex digits) and check it against the database (read); on a clash use
     12 digits;
  4. draw every requested rendition (5.10) to temporary files;
  5. `lcqc_archive_put(kind = "document")` for each;
  6. one write transaction: the `document` row (kind, number, revision, `column_id`/`lot_id`, `analysis_id` = the
     first basis analysis, `file_sha256` = the first rendition, `issued_at` from the payload), `certificate`,
     `certificate_test`, `certificate_file` rows, `document_link` rows (basis analyses as `subject`, group members as
     `replicate`, for a lot every column as `subject` and its deciding analysis as `basis`), the `cert_number` link,
     `cert_request` -> `approved`, for a reissue the old document `issued -> superseded`, and the `approve` and
     `issue` events. A verify-code clash found here (a race) retries this step once with the longer code.
  A failure in 4-6 leaves the request pending with its number (5.4); the error is shown and logged.
* **Reject** (`lcqc_db_certificate_reject(db, request, reason)`) and **withdraw** (`…_withdraw()`): status, reason,
  number lapsed, event.
* **Reissue** (`lcqc_db_certificate_reissue(db, id, reason, basis = NULL, langs = NULL)`): a request for the same
  number with revision + 1 and `supersedes_id`, built from the current basis and the current approved template
  version; approved like any request. Typical reasons: a template correction, a retest, a column re-certified after
  return. **Another language is not a reissue** (5.6).
* **Void** (`lcqc_db_certificate_void(db, id, reason, customer_notified = NULL)`): `issued -> void`; the number stays
  used. For a shipped column the dialog lists its shipments and order references and records "customer notified
  (date, how)" in the event (R23). The column card shows void certificates struck through.

Dialog guide line (R24): *Reissue* = the certificate was wrong but the test is right (typo, template, retest); *Void* =
the certificate must not exist (wrong column, wrong data); *Retest* = a new injection; *Add language* = another
rendition of the same certificate.

*Implementation note (PE4, 2026-12-25; peak editor spec 6.1, Q5):* four-eyes for hand edits. With
`meta.cert_four_eyes = 1` and `fail_to_pass` in the `peak_edit` detail, an acknowledgement of `peak_edit` by a login
listed in the detail's `by` is refused (`lcqc_db_record(acks =)`, `lcqc_db_acknowledge()`: class `lcqc_db_rule`, code
`four_eyes_edit`, field `login`), and rule 3 refuses (`flags`, code `four_eyes_edit`, parameter `login`) when every
acknowledgement of it comes from an editor: evaluation acknowledgements count as given by that evaluation's
`evaluated_by`, request acknowledgements by `cert_request.requested_by` (passed to `.lcqc_cert_request_in()` for new
requests, dry runs, reissues and at approval); unknown counts as an editor. A group evaluation's acknowledgement is
checked against every member's detail. Logins compare case-insensitively, and `DOMAIN\user` equals `user` when one
side has no domain. With four-eyes off (the default) nothing changes. Acknowledgements of the three hand-edit flags are
left out of the payload's `flags_acknowledged` (5.6): hand edits are never printed (Q2 of the peak editor spec).

*Implementation note (WP5, 2026-12-25):* `lcqc_db_certificate_requests(..., product = NULL)` adds per request
`auto_verdict`, `verdict`, `flags` (blocking flags of the basis evaluations and batch items), `acks` (merged from the
evaluation, batch item and request; the request's own JSON text is now `request_acks`), `flag_detail` (parsed),
`analysis_numbers`, `group_number`, `batch_numbers`, `self_approval` and `four_eyes_block`; built from the stored
`basis_json` with a few IN queries (200 pending requests: 0.23-0.31 s). `lcqc_db_certificate_preview(db, request,
column, basis, payload, lang, file, template, as = c("pdf", "png"), page, dpi)` draws any payload, request, column or
template version (drafts included) un-numbered: number, dates, verification code and payload hash removed.

### 5.6 Payload, renditions and verification

The payload is the canonical JSON (sorted keys, `auto_unbox`, `digits = NA`, the canonicaliser of the settings hash)
of everything any rendition prints, plus what makes it traceable. It is **language-neutral**: names, labels, titles and
statements are stored for every language, and numbers as values plus printed strings with a decimal point.

```
{ "payload_version": 1, "kind": "column_certificate", "number": "CC-2027-00012", "revision": 0,
  "supersedes": null | {"number", "revision", "reason"}, "issued_at": "...Z", "company_tz": "Europe/Istanbul",
  "template": {"uid", "name", "version_no", "layout": {...}, "logo_sha256"},
  "labels": {"en": {...}, "ru": {...}, "tr": {...}},          # lcqc_labels() as used
  "column": {"uid", "serial", "part_number", "product_name", "phase", "usp_class", "length_mm", "id_mm", "particle_um",
             "pore_A", "lot_number", "packed_on", "storage_solvent", "lot_block": null | {...}},
  "tests": [ {"seq": 1, "method": {"name", "version_no", "uid", "settings_sha256", "match"},
              "analyses": [{"uid", "number": "A-000124", "record_sha256", "file_sha256", "injection_no"}],
              "group": null | {"uid", "n", "stats", "record_sha256"},
              "evaluation": {"uid", "no", "cause", "reason", "results_sha256"},
              "flags_acknowledged": [{"flag", "reason", "by"}],
              "test_date", "analyst", "instrument": {"name", "model", "serial_no", "qualification_ref", "qualified_until"},
              "test_mix": {"name", "lot_number", "expires_on"}, "conditions": {...}, "bp": {"value", "unit", "corrected"},
              "peaks": [{"seq", "name": {"en","ru","tr"}, "rt", "k", "N", "Nm", "asym", "Rs", "Rs_adjacent_named",
                         "alpha", "conc"}],
              "specs": [{"seq", "label": {...}, "metric", "peak", "peak2", "scope", "lower", "upper", "lower_incl",
                         "upper_incl", "decimals", "unit", "rule", "value", "printed", "pass", "severity", "detail"}] } ],
  "verdict": "pass",
  "figure": {"analysis_file_sha256", "reference": null | {"analysis_uid", "file_sha256"}},
  "release": {"analyst", "requested_by", "approved_by": "<login>", "approved_name", "approved_title", "approved_at",
              "self_approved"},
  "deviation": null | {"ref", "reason"}, "retest_after_return": false, "order_ref": null,
  "lookup": {"url": "https://...&sn=C18-2026000123"},
  "software": {"lcqc_version", "r_version", "db_uid", "db_name"} }
```

* `payload_sha256` = SHA-256 of that JSON; `verify_code` = the first 10 hex digits upper-case as `XXXX-XXXX-XX` (12
  digits on a clash). One code per certificate, whatever the language.
* **Renditions** (R14). Each language (`en`, `ru`, `tr`, or a pair) is drawn from the same payload and stored as a
  `certificate_file` row. *Add language* (`lcqc_db_certificate_render(db, id, lang)`) adds a rendition to an issued
  certificate later, without a reissue (event `render`; no approval needed because nothing new is certified).
* **Verification.**
  * By number or code: the search box finds certificate numbers and verification codes (`lcqc_db_search()` kinds).
  * By file: *Trace > Verify a certificate PDF* (`lcqc_db_certificate_verify(db, file = …)`) hashes a PDF and
    compares it with every rendition. "Genuine: CC-2027-00012 rev 0 (Russian), issued 2027-01-14, status issued";
    "not issued by this database"; or, when the number in the file exists but the hash differs, "not the issued
    copy (re-saved, stamped or altered): check by the verification code". The help explains that the code is the
    main check (R27).
* **Reproducibility.** A rendition is drawn only from the payload, the analysis files (by hash) and the logo (by hash).
  The deep check (Phase 2, 2.3) re-draws a sample with `.cert_draw(..., dump = TRUE)`, which returns the list of text
  strings the drawing code placed, and compares it with a dump made the same way from the stored payload; it also
  re-hashes the payload. No `pdftools` in package code (F13).

### 5.7 Lookup URL and QR code

* `lookup.url` tokens: `{serial}`, `{part_number}`, `{lot}`, `{number}`, `{revision}`, `{verify}`, `{uid}`, URL-encoded
  (UTF-8). LCQC does not host anything. Printed as text in the footer when `print_url` is on.
* `lookup.qr = true` (1.4.0, Q3 decided 2026-12-23) draws a QR code (byte mode, level M, versions 1-10, up to 213 bytes) with an encoder in
  `R/qr.R` (Reed-Solomon over GF(256), about 300 lines, no dependency), tested against reference matrices made once
  with the CRAN `qrcode` package on the developer's PC (F27).
* **Export for web upload** (`lcqc_db_certificate_export(db, ids, dir, lang = NULL,
  name = "{part_number}_{serial}_{number}_r{revision}_{lang}.pdf")`): copies issued renditions out of the archive,
  plus `index.csv` (serial, part number, lot, number, revision, language, status, issued at, verification code,
  file). Superseded and void certificates are listed with their status. Pending requests are never exported.

### 5.8 Overlay against the reference chromatogram (1.4.1 by default)

* The overlay reference is `product.reference_analysis_id` at issue time, stored as a `reference` link and in the
  payload. It is a picture, never judged.
* The `rt_dev_ref` **criterion** uses the version's frozen `reference_analysis_id` instead (R17).
* Drawing: both chromatograms at full resolution, the reference dashed grey, the column solid in the accent colour,
  no normalisation by default ("max = 1" is a template option). The caption names the reference serial and number.
* Batch review thumbnails use the 1,500-point traces (fast, cached per PC); they are in 1.4.0.

### 5.9 Shipping, concessions and changes after issue

* **Ship gate** (`lcqc_db_ship()`). DECIDED 2026-12-23 (Q4): a column must always ship with a certificate, on every
  product line. A column without an issued certificate, or whose certificate is under review (basis changed), is
  refused, with the reason; there is no per-line policy and no confirmation to ship anyway (`product_line.cert_policy`
  does not exist). Consequences:
  * every line needs an approved column template: a line without its own uses the company default template
    (*Settings*, 6.11); with no approved template at all, shipping is refused with "set up a certificate template";
  * a certificate needs an automatic pass against the specification actually applied (the method version's, or a
    one-off specification, 2.3), so every product's approved test method needs specifications (a method without
    them gives `manual` verdicts, which cannot be certified);
  * a column tested against a **one-off specification** (Q11, decided 2026-12-23) is certified and shipped like any
    other; its certificate prints the one-off limits it was judged against. Inside LCQC only it carries a
    **One-off spec** mark: a badge on the column tile and card, a filter on the Columns and Analyses pages, the
    changed limits and the reason in its history and trace reports. Nobody is notified and no second person is
    involved;
  * columns shipped before 1.4.0 keep their shipped state; re-shipping a returned one needs a certificate (an older
    analysis can be evaluated against the method version's specifications, `lcqc_db_evaluate()`, 2.3).
* **Concession**: not built in 1.4.0. With Q4 (every column ships with a certificate) and certificates never issued on
  an override, a concession could not open the ship gate. The user confirmed (2026-12-23) that out-of-spec columns are
  never shipped, so there is no concession table, function or dialog.
* **Basis changed** (`v_certificate_basis`): an analysis behind the certificate was invalidated, re-processed or given
  another verdict; the column's deciding analysis is no longer in the basis (a retest saved with or without the
  relation, F6); for a lot, a basis column's deciding analysis moved, or a lot property changed after issue (R12). The
  column card shows a red banner "Certificate CC-2027-00012 no longer matches the record: reissue or void"; the
  Columns page gets the chip "Certificate to review"; for a shipped column the Phase 2 Attention flag is set through
  the same recompute. The change itself warns first ("this analysis is the basis of certificate CC-…") and needs a
  reason.

### 5.10 Rendering, labels and number formats

* `R/cert_pdf.R` uses the `.rpt_*` flow layout (headings, key-value columns, tables, plots, pagination, frame) and adds
  a two-column header with logo and company block, a result box, signature lines, the every-page footer and bilingual
  labels ("Serial number / Серийный номер" on one line, or two lines when it does not fit). A4 only in 1.4.0.
* **Labels** come from `lcqc_labels(lang)` (8): metric names, units, roles, problems, flags, rule codes, verdict words,
  section titles; non-ASCII escaped in the R source. The payload stores the labels it used.
* **Number format** (`.cert_number_format(lang)`, F14, R19): EN decimal point; RU and TR decimal comma; thousands
  separated by a thin space in all three ("12 000", "1,25" in RU). A bilingual rendition uses its first language's
  rule throughout. Payload strings always use a decimal point; formatting happens only when drawing.
* **Terms** (defaults, confirmed by the native-speaker QC review in WP6, editable per template):
  * column: "Column Test Certificate" / "Паспорт хроматографической колонки" / "Kolon Test Sertifikası";
  * lot (column tests of a lot, 5.2): "Lot Certificate" / "Паспорт партии колонок" / "Kolon Lotu Sertifikası"
    (user decision 2026-12-25: LCQC's certificate is "паспорт" in Russian everywhere, Turkish lot is "lot");
  * overall and per row: "Conforms" / "Соответствует" / "Uygun"; "Does not conform" / "Не соответствует" / "Uygun
    değil";
  * asymmetry: "Symmetry factor, 5 % height (USP T, Ph. Eur. As)" and "Asymmetry factor b/a, 10 % height", with a
    footnote giving the formulas, in every language; never a bare "As" or "Tf" (R6).
* Fonts: `sans`/`serif` on `cairo_pdf` (Arial and Times New Roman on Windows, which cover Cyrillic and Turkish; DejaVu
  or Liberation on Linux). Brand fonts are not supported.
* The chromatogram is a small ggplot from the bundle's corrected signal and the named peaks (`.cert_chrom_plot()`).
* Files are drawn to a temporary path and copied (the existing workaround for '%' in paths). Default name
  `CC-2027-00012_r0_C18-2026000123_en.pdf`.

*Implementation note (WP4, certificate records; `R/db_cert.R` settings, numbering, signatories and templates,
`R/db_cert_payload.R` basis, rules, payload and the call of the drawing code, `R/db_cert_issue.R` request to check,
`R/cert_template.R` the layout model without a database, `R/cert_labels.R` the certificate words; tests
`tests/testthat/test-db-cert.R`):*
* **Payload.** As 5.6 with these differences: `tests[[1]].evaluation` is `{uid, no, results_sha256}` without the cause
  and reason (a one-off specification is a mark inside LCQC only, Q4; `evaluation_print` of the layout is accepted and
  dropped); the lookup is stored as `lookup = {url_template, qr, print_url, values}`, because the verification code is
  derived from the payload's hash and `{verify}` cannot be inside it; peak values are `{value, printed}` objects (also
  `area`, `area_pct`, `height`, and `rsd_rt`, `rsd_area` for a group), each specification row carries the applied
  set's `lower`/`upper` and the effective `limit_lower`/`limit_upper` (and `n`, `rule_b` for computed %RSD limits);
  `fields` maps each Field block's source to its value; `labels` holds the groups `cert_*`, `metric`, `unit` and the
  code lists used, with the template's `terms` overrides applied; `tests[[1]].metrics` names the plate, asymmetry and
  resolution metrics and `t0_marker` the void peak. The payload is built only from database rows, so the peak editor's
  edit log (in the analysis file) never reaches it.
* **The drawing code receives** the parsed payload plus `verify_code`, `payload_sha256` and `lookup$url` (filled in,
  URL-encoded), through `.lcqc_cert_render()`, which calls `lcqc_certificate_pdf(payload, file, lang, chrom,
  ref_chrom = NULL, logo, preview, images)` by name (`chrom` = `data.frame(time, signal)` of the analysis file's
  corrected signal, else the stored trace, or `NULL`; `logo` a verified local PNG/JPEG or `NULL`; `images` a list named
  by SHA-256). Without it the approval is refused (`lcqc_cert_render`, code `renderer_missing`) and the request stays
  pending. A verification-code clash found while writing draws the renditions again with the 12-digit code.
* **Rules** return rows `(rule, code, state, params)`, one `ok` row per rule that passed (rule names `basis`,
  `verdict`, `flags`, `column`, `method`, `materials`, `template`, `unique`, `specs`). Added codes: `basis_changed`
  (at approval the basis identity, which includes the evaluation uid, differs from the request's: an acknowledgement
  or an amended run value after the request means requesting again), `no_evaluation`, `template_invalid`, `no_langs`,
  `conform_mismatch` (the
  firm rule: a row with a pass whose printed value is outside its printed limits, judged as printed),
  `lot_certificate` (1.4.1), `not_pending`, `lang_exists`, `render_failed`, and for numbers (class `lcqc_cert_number`)
  `number_format`, `number_used`, `number_lapse`, `number_closed`. R10's "a deviation needs another approver" is not
  built (Q2). Requests without `langs` get the template's default language.
* **Templates.** `lcqc_db_template_save(id = )` takes a template *version*; saving on an approved or retired version
  makes the new draft (one draft per template, else `draft_exists`). Approval refuses errors (`lcqc_template_invalid`)
  and the placeholder company data unless `confirm = "placeholder"`, and stores the layout as validated. Added:
  `lcqc_db_templates()`, `lcqc_db_template_assign()` (product line), `lcqc_db_template_export()` /
  `lcqc_db_template_import()`, `lcqc_template_layout()` (the starting layouts compact, detailed, bilingual, as
  functions; `lcqc_template_write()` writes any of them as a file), `lcqc_template_read()`. `lcqc_db_cert_settings()`
  reads and changes the meta settings (with a reason, logged). Signatory events have no `entity_id` (the login is the
  key; it is in the detail).
* **Ship gate.** `lcqc_db_ship()` problems `no_certificate`, `certificate_review`, `no_template` (9's "ship gate
  none/warn/require" is obsolete under Q4). The Phase 2 shipping tests switch the gate off with
  `local_ship_gate_off()` (helper-db.R, a mock of `.lcqc_ship_gate`); they were updated, not deleted.
* **Verification by file** recognises a certificate number in the file name or in uncompressed PDF text (no pdftools
  in package code); the deep check re-draws a sample only when `.cert_draw()` exists.
* **Queries added:** `lcqc_db_certificate(db, id)` (one certificate with payload, files, tests, links, basis, events);
  `lcqc_db_certificate_check()` also takes `acks` and `reason`; `lcqc_db_column()` returns `certificates` and
  `requests`; `lcqc_db_trace()` returns `certificates` and `requests` (and prints the certificates); `lcqc_db_search()`
  kinds `certificate` and `verify_code`; `lcqc_db_add_document()` refuses the certificate kinds (code
  `certificate_kind`).

*Implementation note (WP4, drawing; `R/cert_pdf.R`, tests `tests/testthat/test-cert-pdf.R`):*
* **Engine.** Each block becomes items measured on the open device: atomic items (drawn whole) and table items (rows
  split between pages, heading and column header repeated with "(continued)", at least two rows with the heading, no
  last row left alone). Two consecutive half blocks form one row (a row taller than a page is drawn as two full-width
  blocks). `keep_with_next`, `page_break` and `page.header_repeat` as in 5.3. Footnotes (the asymmetry formula, †)
  move with their table. The `.rpt_*` helpers of `R/report_pdf.R` are reused for text widths, wrapping, rules and
  logos; the drawing is grid on `cairo_pdf` (without cairo the rendition is refused, `render_failed`: the `pdf`
  device's fonts lose Cyrillic and Turkish letters) or `png`, not ggplot (the chromatogram is drawn with grid: no edit
  marks can reach it).
* **API.** `lcqc_certificate_pdf(payload, file, lang, chrom, ref_chrom, logo, preview, images)` (exported; the
  interface of the records); `lcqc_cert_preview(template, payload = NULL, lang, page, file, dpi, chrom, logo, images,
  as = "png" | "raster")` (exported; for the editor of WP5: the PNG with attributes `pages`, `page`, `boxes` (block
  ids with x/y/w/h in mm from the top left, for click-to-select) and `page_mm`; `template` may be a layout or a
  `lcqc_template_read()` result, whose logo and images are used); `lcqc_cert_sample_payload(layout, verdict, group)`
  (exported; the built-in synthetic payload: made-up four-peak test, placeholder names, no company);
  `.cert_draw(payload, lang, ..., device = "pdf" | "png", page, dpi, dump)` (internal; `dump = TRUE` returns
  `data.frame(page, block, text)`, used by the deep check).
* **Differences from 5.10.** The chromatogram is drawn with grid, not ggplot (`.cert_chrom_plot()` does not exist);
  peak labels too wide for the figure are replaced by the peak's number. Labels of the drawing are `cert_*` groups of
  `lcqc_labels()`; a payload's stored labels win, then the current table (so a payload from before a label was added
  still draws). Conditions text (mobile phase, flow, ...) is printed as stored in the method, not localised. The
  compact layout uses 8 pt, 10/12 mm margins and a 40 mm chromatogram so that a four-peak test prints on one page in
  every language (Russian the longest); detailed and bilingual layouts may take two or three pages.
* **Seams for 1.4.1.** `ref_chrom` is accepted and not drawn (5.8); `.cert_page_sizes` holds A4 only (Letter is
  refused by `.cert_page_mm()` and by the validation); a payload of kind `lot_certificate` is refused with code
  `lot_certificate`, and the `lot`, `lot_stats` and `lot_columns` blocks draw nothing yet.

*Implementation note (WP4, after the three reviews of 2026-12-24):*
* **Method version.** The method a certificate names is the evaluation's version (5.9: an older test may be
  evaluated against the current version). Rule 5 compares each basis analysis with *that* version: its own match when
  it was recorded with it; else a match when it matched its own version and both versions have the same settings
  hash, or when its settings hash is the version's (a test saved by 1.3.0); else `method_mismatch` (a deviation is
  needed). `no_method_version` only when no version is named at all. The payload's `method.match` is this match.
* **A pass set before 1.4.0** (verdict source `override`) becomes `auto` once an evaluation confirms it (an automatic
  pass), so that an old test completed with its run values can be certified (`.lcqc_verdict_follow()`).
* **Template version.** A request is approved only under the template version it was made under; another version
  approved since refuses (`template_changed`: withdraw and request again). `certificate.tversion_id` is the version
  in the payload.
* **The firm rule has one judge**, `.lcqc_cert_inside_printed()` (value and limits rounded half up to the printed
  decimals), used by the request and approval rules and by the drawing code. Saving an exclusive fixed limit with
  more decimals than are printed is refused (method editor and one-off specifications), so a pass can no longer print
  beside a limit that prints differently.
* **Approval in the write.** The approval rules run again inside the transaction that issues the certificate; a
  signatory retired, four-eyes switched on, or the signatory's printed name or title changed while the renditions were
  drawn refuses (`not_signatory`, `four_eyes`, `approval_changed`). Self-approval (`certificate.self_approved`) is
  the approver having requested the certificate *or saved a test it rests on* (the persons four-eyes excludes).
* **Reject and withdraw.** A signatory rejects (`not_signatory` otherwise); the requester or a signatory withdraws
  (`not_own_request`), as 6.2 gives the screens.
* **5.9 review.** `v_certificate_basis` has `n_evaluations_changed` (the certificate's evaluation is no longer the
  analysis's or group's current one: run values amended, a one-off specification or a re-evaluation after issue);
  `needs_review`, the ship gate and the check add it (migration 0002, not yet released, changed in place).
* **Verification** returns `superseded` or `void` (not `genuine`) for a certificate that is no longer valid, by
  number, code or file (labels `cert_verify`).
* **Numbers.** Column and lot certificates may not use the same number format (`number_formats_same`), and a number
  of either kind is never reserved again (`number_used`).
* **QR code.** A request whose lookup URL, filled in with its values and a 12-digit code, is over 213 bytes is refused
  (`lookup_too_long`); the drawing refuses a symbol over version 10 (a preview draws it). The symbol grows from the
  block's size to keep its modules at least 0.33 mm, within the block's width. The template check estimates the
  URL's length with typical values (warning `url_long` over 180 bytes). The encoder refuses an empty text, a
  fraction for the version, mask or quiet zone, and a bad level, with `lcqc_qr_invalid`; a level in lower case is
  accepted. `test-qr.R` compares two whole symbols made by zxing-cpp 2.4.6 and the ABCDE123 1-H codewords.
* **Drawing.** Peak labels are placed above the trace under their whole width and above any label they would touch,
  at most three deep (deeper: the peak's number, else left out), inside the frame; the y range rises for them while
  the trace keeps half the height. The footer puts the form number and template version on the first line, before
  "page x of y", so the verification line keeps 7 pt (wrapping if it must). A peak-table column without a value for
  any peak is left out. A note kept with its table takes the table's last two rows to the next page (when four or
  more rows are on the page) rather than the whole table. The sample payload's peak table uses the specification's
  decimals and names every peak's neighbour.
* **Deep check.** Each sampled rendition is drawn again from its stored payload (it must show the number and
  verification code) and its archived copy is read back (hash verified) as a PDF of as many pages.

---

## 6. App UX

### 6.1 The lab's day and the clicks it costs

| Task | With Phase 3 | Clicks |
|---|---|---|
| Set up a product's test method (once per method version) | Process one test file in tabs 1-8 -> *New version from current settings* -> **Peaks** *Take peaks from the loaded chromatogram* -> **Specifications** *Take specs from tab 9*, add k / Rs / bp rows -> **Certificate** choices -> *Try on files…* -> *Approve* | one-off form |
| Test the 20 columns of lot L and request certificates | Lot page -> *Test columns of this lot…* -> choose the folder -> check the side-by-side serial list (fix any ⚠/✗) -> *Run* -> review -> acknowledge any blocking flags (reason per row) -> *Save and request certificates* | 8-10 + exceptions |
| Approve them (approver) | Approvals -> filter "batch B-…" -> check the list (values, flags, acknowledgements) -> *Approve 20* -> *Download* (zip) | 3-4 |
| One column, one file | load the file (chip links it) -> *Apply* method -> *Run all steps* -> *Save to database* (specs shown, verdict preselected, [✓] Request certificate) -> *Save*; the approver approves | 4-5 + 2 |
| 5 replicate injections of one column | batch with 5 files of that serial (as above), or Analyses: select the column's analyses -> *Replicate statistics* -> *Save as group* -> *Request certificate* | 8 / 4 |
| Back pressure forgotten / ambiguous peak | Analyses -> row -> *Amend run value* or *Resolve identification* -> value or peak -> reason | 3-4 |
| Lot certificate (1.4.1) | Lot page -> *Lot certificate…* (items from the lot specification) -> *Preview* -> *Request*; the approver approves | 3-4 + 2 |
| Reissue after a template correction | column card -> certificate -> *Reissue* -> reason -> *Request*; the approver approves | 3 + 2 |
| Add a Russian copy of an issued certificate | column card -> certificate -> *Add language* -> RU | 3 |
| Void a certificate | column card -> certificate -> *Void* -> reason (and "customer notified" for a shipped column) | 2-3 |
| A customer sends a certificate | search box: the number or the verification code -> column card; or Trace -> *Verify a certificate PDF* | 2 |
| Ship passed columns | as Phase 2; refused when the column has no issued certificate or it is under review (every line, Q4); an overridden fail never gets one | 0 |
| Find columns that passed but have no certificate | Columns -> lot filter -> chip "Passed, no certificate" -> *Request certificates…* | 3 |

Each row is an acceptance scenario of WP5 (9), driven with testServer, as in Phase 2.

*Implementation note (WP5, 2026-12-25):* where each row is tested (unit tests; every 1.4.0 row also end to end over
the real modules in `test-shiny-p3-scenarios.R`, WP5 wave 4):

| Row | Unit tests |
|---|---|
| Set up a product's test method | `test-shiny-db-method.R` |
| Test the 20 columns of lot L and request certificates | `test-shiny-db-batch.R` (from `batch_wizard(lot =)`) |
| Approve them | `test-shiny-db-cert.R` |
| One column, one file | `test-shiny-db-arm.R` (Apply), `test-shiny-run-all.R` (Run all steps), `test-shiny-db-save-p3.R` (Save and request) |
| 5 replicate injections | `test-shiny-db-batch.R` (batch), `test-shiny-db-pages-analyses.R` (Analyses) |
| Back pressure forgotten / ambiguous peak | `test-shiny-db-pages-analyses.R` |
| Reissue after a template correction | `test-shiny-db-template.R` (template), `test-shiny-db-cert.R` (reissue), `test-shiny-db-pages-cols.R` (card) |
| Add a Russian copy; Void a certificate | `test-shiny-db-cert.R`, `test-shiny-db-pages-cols.R` |
| A customer sends a certificate | `test-shiny-p3-foundation.R` (search), `test-shiny-db-pages-cols.R` (card), `test-shiny-db-pages-analyses.R` and `test-shiny-db-cert.R` (verify from Trace) |
| Ship passed columns | `test-shiny-db-pages-cols.R` |
| Find columns that passed but have no certificate | `test-shiny-db-pages-cols.R` (chip), `test-shiny-db-cert.R` (bulk request) |
| Lot certificate | 1.4.1 (Q6) |

*Implementation note (WP5 wave 4, 2026-12-25; `test-shiny-p3-scenarios.R`):* end to end, one testServer session runs
the Save dialog and the whole Database tab (`db_server("db")`: every page and the shared certificate dialogs), so the
clicks go through the pages' own actions; drawing is mocked and jobs run synchronously; no browser.
* "6.1 lot L from the Lot page ...": test the columns of lot L (3 columns, not 20, to keep it short) and approve them:
  Lot page -> wizard -> run -> review; one row saved by hand from the Save dialog with the batch's raw file ->
  "Processed by hand: A-..." in the review -> *Save and request* -> Approvals filtered by the batch -> *Approve* ->
  zip; then the hand row's request without the filter (the batch filter leaves it out: that request rests on the
  hand-saved analysis, not one the batch saved).
* "6.1 one column, one file ...": the app harness with the database's link: chip *Apply* arms the version, Run all
  steps fills the peak-number fields and waits for them, *Save* with the request; the column card's *Ship* is refused
  ("No issued certificate") until Approvals -> *Approve*, then ships (the row "Ship passed columns").
* "6.1 replicates, back pressure forgotten and passed without a certificate ...": Analyses -> group -> *Request
  certificate* (basis = the group); *Amend run value* -> pass; chip "Passed, no certificate" -> *Request
  certificates...* -> bulk request; approve. The "ambiguous peak" half of that row (*Resolve identification*) is
  tested on the Analyses page module only (`test-shiny-db-pages-analyses.R`).
* "6.1 column card: reissue ..., add a Russian copy, void a shipped column; a customer's certificate by search and by
  Verify": template v2 approved -> *Reissue* (request on template v2) -> approve (superseded / issued); *Add language*
  RU; *Void* with "customer notified"; the search box with the number finds both revisions (the issued one is picked)
  and opens the card with it marked; Trace -> *Verify a certificate PDF* -> genuine.
* "no database: ..." (the Database tab offers the setup, Phase 3 actions refuse, Save is hidden, Run all steps works)
  and "a database of LCQC 1.3.0 (the real fixture): ..." (`fixtures/db/db-1.3.0.sqlite`: the "Database upgrade
  needed" banner and Settings' *Upgrade*; Batches and Approvals show the note and refuse; Trace hides *Verify*; Columns
  without the Phase 3 toolbar or chips; search opens the card without a certificate section).
* "tab 9 Preview certificate with an analysis file's own method armed uses the product's approved version".
* Not built (not asked by 6.1 or 6.2 for 1.4.0): *Change specification...* on the column card (it is on the Analyses
  page and in the Save dialog) and selecting rows for *Request certificates...* (the chip's list is requested).

### 6.2 Where it lives

* **Database > Batches** (new page after Columns in `LCQC_DB_PAGES`, icon `layer-group`): the batches (number, date,
  lot, product, method version, files, pass/fail/incomplete/excluded, status) and the unsaved batches on this PC
  (from the working folders); *New batch…*; detail view with items, groups, flags and acknowledgements, report and
  certificates; *Resume* / *Abandon* for `saving`.
* **Database > Approvals** (new page, icon `stamp`; a count badge on the tab when the signed-in login is a signatory
  and requests are pending): pending requests (column or lot, basis, verdict, flags and acknowledgements, deviation,
  requester, age), filters by batch, lot and product; *Preview* (watermarked); *Approve* (one or many), *Reject*
  (reason). Non-signatories see the list read-only, with *Withdraw* for their own requests.
* **Products & methods**: the version detail gets **Peaks**, **Specifications** and **Certificate** sections; sub-tabs
  **Certificate templates** and **Lot specifications** (1.4.1 for the latter's use; the editor is in 1.4.0 only if
  Q6 keeps lot certificates in 1.4.0).
* **Columns**: toolbar *Test a batch…* and *Request certificates…*; a certificate mark on tiles (✓ issued, ⧗ pending,
  ! to review); chips "Passed, no certificate", "Pending approval" and "Certificate to review". **Column card**: a
  **Certificates** section (number, revision, status, renditions, issued at/by, verification code; *Download*, *Add
  language*, *Reissue*, *Void*), pending requests, and *Request certificate* when the rules allow it.
* **Lots**: lot page header *Test columns of this lot…* and (1.4.1) *Lot certificate…*; the "certified" badge.
* **Analyses**: *Replicate statistics*, *Evaluate against method version…*, *Amend run value*, *Resolve
  identification*, *Request certificate*; verdict-source icons (auto / manual / override / group) and a popover with
  the current evaluation's spec results, flags and earlier evaluations. A format-2 row opens the stored-results page;
  *Open in workbench* replays it (3.4).
* **Trace**: *Verify a certificate PDF*; certificates, requests and batches in forward and backward traces; search
  kinds for certificate number, verification code and batch number.
* **Settings**: a *Certificates* card (6.11).
* **Main window**: *Run all steps* in the status bar; on the chip, `Method: RP standard v3 · 4 named peaks [Apply]`;
  in tab 9, *Preview certificate* when the linked version has a peak table and a template. The tab-9 report itself is
  unchanged.

*Implementation note (WP5, 2026-12-25; B1, U-ARM, U-PAGESA, U-PAGESB):*
* **Shell.** `LCQC_DB_PAGES`: columns, batches, analyses, approvals (`badge = TRUE`), lots, products, registers, trace,
  settings. A page server may return `list(badge = reactive(n))`; `db_server()` renders the count (nothing for NULL, NA
  or 0). Shared modules `LCQC_DB_SHARED = c("cert_dialogs", "stored")` have a UI slot below the pills and a server
  started after the pages. Page actions are a registry, `session$userData$lcqc_db_actions` (batch_wizard, batch_show,
  job_show, cert_request, cert_bulk_request, cert_reissue, cert_void, cert_add_language, cert_download, cert_preview,
  cert_approve, cert_reject, cert_withdraw, cert_verify_file, open_stored, open_in_workbench, arm_version); a module
  that handles only some `job_show` kinds passes the others to the one registered before it. Every Phase 3 element
  shows only on a schema-2 database (`db_p3_ready()`; a 1.3.0-schema database shows the upgrade note instead).
* **Columns.** Tiles: ✓ / ⧗ / ! from `lcqc_db_list(db, "column")$cert_state` (issued; pending; review = issued but the
  basis changed) and "1×" for a one-off specification. Chips filter `cert_state` (passed_none, pending, review) and
  `spec_source = "one_off"`. *Request certificates…* takes the **listed** columns in state passed_none (the table has
  no multi-select); none: a warning, no dialog. Card: a red banner per issued certificate to review (Reissue, Void),
  the Certificates section and pending requests (Withdraw), "✎ Edited (n)" and "1× One-off spec" per analysis. The
  Ship dialog checks the ship gate first and names no_certificate / certificate_review / no_template per column.
  "Change specification…" is on the Analyses page, not on the card.
* **Lots**: *Test columns of this lot…*. **Registers**: instrument `qualified_until`, `qualification_ref`.
* **Analyses**: a second toolbar row (Replicate statistics, Evaluate against method version…, Amend run value, Resolve
  identification, Acknowledge flags, Change specification…, Invalidate group, Request certificate, Open in workbench);
  filter "One-off specification only"; marks after the A-number (edited, one-off, G-, B-). The "popover" is a modal
  opened by the verdict-source icon (DT cells re-render). The certificate-basis warning of 5.9 (red) appears in every
  dialog that changes a certificate's basis. Resolve identification reads the current evaluation's identification
  with read-only SQL in the app (no exported function returns it with the windows). A format-2 row opens the
  stored-results page without the replace confirmation.
* **Trace**: *Verify a certificate PDF*; search kinds certificate, verification code and batch (a batch traces its lot;
  without a lot its columns, one by one); sections Batches, Certificates (superseded and void struck through),
  Certificate requests and Evaluations.
* **Main window chip** (`utils/db_link.R`): `Method: <label> · <k> named peaks [Apply]` until a version with named peaks
  is armed, then green without the button; an identification line (`4/4 peaks named`, `3/4 · naphthalene missing · 1
  unassigned peak`, ambiguous peaks); `Edited by hand (N)`; the replay line of 3.4. `db_link_method_match()` uses
  `lcqc_method_match(named = TRUE)` for a version with named peaks. The batch badge (`db_job_badge`) sits in the status
  bar next to *Run all steps*.

### 6.3 Method editor (version detail)

* **Peaks**: an editable table (seq, name, RU name, TR name, role, by rt/rrt, target, from, to, anchor, pick,
  required, on certificate, concentration), *Take peaks from the loaded chromatogram*, *Add peak*. A plot of the
  loaded chromatogram shows the windows as shaded bands labelled by name, and unassigned peaks in red. Validation
  runs on every edit (overlaps, missing anchor, second void marker, a release-spec peak whose pick is not `flag`).
* **Specifications**: an editable table (seq, analyte, metric, second analyte for pairs, lower, upper, ≥/>, ≤/<,
  decimals, rule, B, label EN/RU/TR, unit, release/info, on certificate), *Take specs from tab 9*, *Add*. The metric
  picker is grouped by scope, with labels from `lcqc_labels()`. A live column shows the value on the loaded, armed
  chromatogram with its result. %RSD rows show "limit at n = 3/4/5/6"; choosing `rsdmax` shows the note on assays
  (2.4) and forces 2 decimals.
* **Certificate**: asymmetry (radio: "Symmetry factor, 5 % height (USP T, Ph. Eur. As)" / "Asymmetry factor b/a,
  10 % height"), plates (method; per column / per metre / both), resolution method, template, expected injections and
  statistic (mean / each), detection `wl`, test mix name, pressure unit and "system pressure subtracted", unassigned
  peak threshold, reference analysis (picker; needed for `rt_dev_ref`). *Preview certificate*.
* *Try on files…* opens the batch wizard in dry-run mode with this draft.
* Approved versions are read-only. *New version from current settings* copies these sections (with lineage).

*Implementation note (WP5, 2026-12-25; `db_method_editor_server.R`, hosted by the Products page,
`test-shiny-db-method.R`):*
* **Limits are one text cell** read by `lcqc_spec_parse()` (">= 12000", "0.90-1.30", "< 2", "<= 180 bar"; a unit after
  the number fills an empty unit) instead of the lower, upper, ≥/> and ≤/< columns above; stored limits are shown with
  `lcqc_spec_format()` in the session language. Steps are not editable (the package derives them).
* Checks: `lcqc_method_check()` on every edit, plus unreadable limits, in three groups: before saving (Save refuses
  only these, as the package does), before approval (detection, replicates, reference analysis, steps, anchor not by
  rt) and confirmations (warnings, confirmed in a dialog at *Approve*; the confirmations are recorded).
* *Take peaks*: tab 9's selection (empty or "all": every peak), names (missing: "Peak <n>"), concentrations; windows
  target ± 3 %; pick `flag`; the void marker is the first peak with k < 0.3; a row with a known name keeps its uid and
  lineage. *Take specs*: tab 9's ticked metrics split per peak; RS is between a peak and the one before it; the void
  marker gets none; missing types (k, Rs, alpha, p-v, n_peaks, rt, bp) are added with empty limits to fill or remove.
* The live column uses the analysis loaded in the workbench whether or not the version is armed. The reference
  analysis picker lists the 300 newest current analyses. Save is refused on a stale `row_version` (conflict alert;
  *Undo changes* reloads); a reload from another computer replaces the model only without unsaved edits.
* *Try on files…* = `batch_wizard(version =, dry_run = TRUE)`; *Preview certificate* = the loaded analysis of a linked
  column under the saved definition, else `lcqc_cert_sample_payload()` with the version's template.
* The Products page also has the line's certificate template, the product's USP class and storage solvent, and the
  sub-tab *Certificate templates* (6.4).

### 6.4 Template and lot specification editors

**Templates** (a list of templates with their versions and statuses; *New* (blank or from a shipped layout),
*Import*, *Export*; the editor works on a draft version): the **layout editor** of 5.3 (blocks, drag to reorder, live
preview), plus the template settings: company block per language (*copy EN to RU/TR* as a start), logo, accent
colour, fonts size, margins, form number, allowed languages, lookup URL with a "test with serial …" box that shows the
expanded URL, decimals, deviation and evaluation printing. *Approve* (reason optional) / *Retire* (reason); *New
version* from an approved one. Templates are assigned on the product line form (column template, lot template).

**Lot specifications** (per product line): the items table (metric, peak by name -> lineage, statistic, limits,
decimals, release/info), the method and equivalent versions, the basis (tested / passed) and the
minimum number of columns; *Approve* / *Retire*; *New version*.

*Implementation note (WP5, 2026-12-25; `db_templates_server.R`, `www/js/lcqc-sortable.js`,
`test-shiny-db-template.R`):*
* The editor (`db_templates_ui/server`) is the Products page's *Certificate templates* sub-tab. List: *New template…*
  (Blank = the required blocks only, since an empty block list validates to the compact layout; Compact; Detailed;
  Two languages side by side; column templates only, lot templates come with 1.4.1), *Import…*, *Open*. On first use
  of a writable schema-2 database without a column template, "LCQC default" (compact, draft) is created and made the
  default template; a banner stays until a template is approved.
* Blocks are added by drag or *Add* (after the selected block), reordered by drag, Alt+Up/Down or Move up/down, set
  to half width, removed; each settings input is bound once to its path in the layout, and the panels re-render only on
  selection, undo/redo, add/remove and load, so typing is not interrupted. Undo/redo: 50 layout states (logo, name
  and change note are pending fields cleared by Save). Preview: debounced 0.5 s, PNG at 96 dpi through
  `lcqc_db_certificate_preview(template = list(layout, logo, images))`; sample = the newest passing column that uses
  this template, else synthetic; a layout with errors is not drawn; a click on the page selects the block.
* **Evaluation printing is not offered**: `lcqc_template_validate()` drops `evaluation_print` (Q4: a one-off
  specification stays a mark inside LCQC). Deviation printing (reference / nothing) and the retest-after-return note
  are offered. *Approve* needs a saved draft; errors open a list; the placeholder confirmation is asked only while the
  layout still has the placeholder company data. *Export* writes the stored version. Leaving with unsaved changes asks
  first (also the browser on close). Drag and drop and the keys have no browser test (9); testServer covers the input
  protocol, and a manual check belongs to WP6.

### 6.5 The single-file path

* **Apply** on the chip also arms the version's peak table. After integration the app identifies the peaks
  (`lcqc_identify_peaks()`) and:
  * fills only the `LCQC_PEAK_NUMBER_FIELDS` inputs (tab 8's t0 peak, Rs/α/p-v pairs and RRT reference, tab 9's
    peak indices and names). Each field is tracked like the Phase 2 link fields: a field the user changed is kept,
    and a notice lists it. Mode fields are never touched, so `method_match` stays 1 (F1);
  * shows a chip line `4/4 peaks named` or `3/4 · naphthalene missing · 1 unassigned peak`.
* **Run all steps** runs the rest (3.3).
* **Save dialog** when the linked version has specifications:
  * the results table becomes the specification table (analyte, parameter, specification, value as printed, result,
    problem), with the flags; blocking flags can be acknowledged here (reason per flag);
  * the verdict is preselected from `auto_verdict`; `incomplete` shows "Incomplete" and leaves the verdict undecided.
    *Change specification…* (Q11) opens the specification table of this test for editing (limits, decimals, a row
    switched to info or off), re-evaluates at once, and offers **Save as new specification** (a new approved method
    version, approved by the operator's login and recorded; later tests use it) or **Use for this column only** (a
    one-off specification; reason required); choosing *Fail* against an automatic pass opens a reason box;
  * back pressure is **required** when a `bp` spec exists and tab 9 has no value (F20);
  * a retest relation needs a retest reason code (R28);
  * "[✓] Request a certificate after saving (template …, languages …)" appears when the rules of 5.5 would pass;
    otherwise it is greyed, with the reasons.

  Without specifications the dialog is as in 1.3.0.
* Tab 9's spec text fields show "from method v3" when filled from the version (they are still only report texts).

*Implementation note (WP5, 2026-12-25; arming in `utils/db_method.R`, `utils/db_link.R`, `test-shiny-db-arm.R`):*
* Arming (`session$userData$lcqc_db_link$armed`: version id and uid, label, peaks, specs, cert, steps,
  `unassigned_max_pct`, settings, conditions, `db_uid`) is set by Apply and by the action `arm_version(version_id)`; it
  stays across new files and is cleared when another database opens. After each integration the fill writes tab 8's
  four dead-time fields (the void marker), `retf_ref` (the reference peak), `retf_peaks_manual` (every kept peak), the
  Rs / p-v / alpha pairs (consecutive kept peaks plus every pair a specification names, the engine's own
  `.lcqc_engine_pairs`) and tab 9's peak indices, names (in the session language) and concentrations. A field is
  written when blank, unchanged since the arming wrote it, or holding a value the app writes itself; otherwise it is
  kept and listed on the chip with *Use method values* / *Keep*. After an editor Apply (renumbering) a fill writes
  nothing. `fill_pending` is TRUE until every written value came back as an input (or 5 s), and Run all steps waits for
  it. The peak editor gets the armed windows (`ud$lcqc_pe_method_windows(det)`).
* ~~Deviation: tab 9's specification fields are not written.~~ **Decided 2026-12-25 (user): tab 9's specification
  fields are filled from the armed method so that they match it.** `.lcqc_settings_hash_core()` now leaves
  `rpr$spec_*` (every `rpr` name starting `spec_`; an `rpr` left empty by that goes as a whole) out as well as
  `LCQC_PEAK_NUMBER_FIELDS`, so the **named-version** comparison (`lcqc_method_match(named = TRUE)`, the record step,
  `lcqc_db_record_check()`, the Save dialog, the chip's `db_link_method_match()`, the engine's `match_sha256`) ignores
  them on both sides; the 1.3.0 comparison (`lcqc_settings_hash()`, versions without named peaks, stored
  `settings_sha256` values) is unchanged and still counts them. `db_arm_spec_fill_safe()` is therefore TRUE and the
  arming (`db_arm_fill()`) writes `rep-spec_<metric>` (`DB_ARM_SPEC_FIELDS`, the texts of `db_arm_spec_texts()` in the
  session language) for a version **with** named peaks, also before the first integration, with the tracking of the
  other fields: a text changed by hand is kept and listed on the chip ("Fields changed by hand were kept …",
  *Use method values* / *Keep*). A metric unticked in tab 9 gets its text in tab 9's stash only (filled when the metric
  is ticked; not waited for by Run all steps). Tab 9 lists the texts as "Specification texts filled from method …"
  (named) or "Specifications from method …" (without named peaks: listed only, never written). No stored hash changes
  (the core hash is never stored; the batch resume key uses the full `lcqc_settings_hash()`). Tests:
  `test-spec.R`, `test-shiny-db-arm.R`, `test-db-record.R`.
  *Gate (2026-12-25), review findings.* (1) The texts written are not the listing of `db_arm_spec_texts()` (with
  peak names, which tab 9's `.rpt_spec()` cannot read and `.rpt_split_spec()` copied to every peak or refused as a
  count mismatch) but `db_arm_spec_slots()`: one limit per tab-9 peak (the named peaks found, in peak order, as
  `rep-peak_indices`), `; `-separated, `-` for a peak without a limit (an empty last slot would be dropped), one text
  when every peak has the same limit; only limits `.rpt_spec()` reads (>, >=, <, <=, range); a pair specification
  (Rs) on its second peak. So the texts are written after an identification (not before the first integration);
  the note above the metrics keeps the listing. (2) `.lcqc_settings_hash_core()` also drops the fields of
  `LCQC_SETTINGS_HASH_EXCLUDE` and `rpr$tpars_*` before it removes an empty `rpr`, so an `rpr` holding only spec
  texts plus the font size no longer compares as different from one without (false deviation, never a false pass).
  Tests: `test-shiny-db-arm.R` (slots read back by `.rpt_split_spec()`, EN and RU), `test-spec.R`.
* Tab 9's **Preview certificate** (shown for a linked column whose version has peaks, specifications and a template)
  is a button and a dialog with *Download*: snapshot -> `lcqc_cert_payload_file(run_values = list(bp = tab 9),
  method_version =)` -> `lcqc_db_certificate_preview(payload =)`. `lcqc_cert_payload_file()` evaluates the unsaved
  analysis itself (`.lcqc_eval_compute()`, one read) so that an explicit version works; the payload is marked
  `sample`, `preview_unsaved`, and an unsaved payload without a chromatogram is drawn with the "no chromatogram" box.
  (Wave 4: an arming from an analysis file's own method, which has no version id, previews against the product's
  approved version, as the Save dialog does; `db_arm_preview_version()`.)

*Implementation note (WP5, 2026-12-25; Save dialog, `db_save_server.R`, `utils/db_flag_detail.R`,
`test-shiny-db-save-p3.R`):*
* **Version**: the dialog checks and records against the version armed in this session (`link$armed$version_id`, when
  armed on this database and not from a file), shown "(applied version)"; else the approved version of the product's
  default method, "(approved version)". `lcqc_db_record_check(method_version =)` takes it (a draft is reported and
  matched but not evaluated; an unknown version is `lcqc_db_not_found`). An outbox entry keeps its own version and its
  changed specification: on reopening, *Change specification* opens at once with the entry's values.
* Verdict preselected from `auto_verdict`; incomplete -> "Decide later" with the note; the preselection follows the
  automatic verdict until the user picks another. PASS against an automatic fail or incomplete is refused in the
  dialog; FAIL against PASS needs a reason. Back pressure is shown when the set has a `bp` specification and required
  when the evaluation's bp result is `no_value` (so a psi method with a bar value in tab 9 also asks).
* *Change specification…*: every change re-runs the record check with `specs =` (the automatic-verdict cache makes the
  unedited run once per file and version); a set the rules refuse keeps the previous table and blocks Save.
* Flags: `db_acks_ui()` per blocking flag; `peak_edit` pre-filled with the Apply reasons (an untouched pre-filled box
  counts as given); with four-eyes on, `fail_to_pass` and this login among the editors, the box is disabled with the
  `four_eyes_edit` text and the flag is not sent. `db_flag_detail_text(flag, detail, lang)` writes the detail lines
  (counts, verdict without and with the edits, failing specifications, changed peaks, exclusions) in the session's
  language, also used by the certificate dialogs and the Analyses page. The edited-peaks line appears on every save,
  also without specifications and outbox-only.
* *Request a certificate after saving* approximates 5.5 before the analysis exists (automatic pass, no FAIL chosen,
  purpose test, a column without problems, lot not blocked, flags acknowledged, `method_match` not FALSE and the test
  mix not expired, a template resolves); the languages are the template's allowed ones. A refusal after saving is a
  warning ("The analysis is saved, but the certificate was not requested: …"). The 5.9 warning appears when the
  retest or re-processing replaces a certificate's basis; no reason is asked (`lcqc_db_record()` has no field for it).
* A retest relation needs the `retest_reason` select. A 1.3.0-schema database shows the 1.3.0 dialog with the
  edited-peaks line.

### 6.6 Batches page and wizard

A large `db_modal` in five steps, with *Back* at every step:
1. **Files**: folder (desktop: the `lcqc_roots()` browser) or upload (web: `fileInput(multiple = TRUE)`); the count
   and types; the method version, preselected from the lot's or product's approved default (any approved version; a
   draft only in *Try on files*).
2. **Serials and roles**: the plan table (4.1): file name, Sample ID, Sample Name, pasted serial and the result side by
   side, ✓/⚠/✗, source, role, group, injection and sequence columns. *Paste serials…* (refused when the count differs),
   *Register…*, per-row edits. *Next* is blocked while any row is ✗ or has an unresolved `serial_conflict`, unless
   excluded.
3. **Run settings**: instrument (from the files' match text), test mix (remembered per PC; expired on the injection
   date -> it can only be used as a deviation, 5.5), analyst, run values (type or paste, 4.1), the blank file, the
   time estimate. *Run*.
4. **Progress**: rows fill in as they finish (`db_bg_job`). The modal can be closed and the work goes on; the badge
   brings it back. *Cancel* stops after the current file; *Resume* continues.
5. **Review**: the summary table (4.3) with colours, flags, thumbnails, *Open*, *Open in workbench*, *Exclude*,
   *Acknowledge*, *Override verdict* (reason). Then *Save* or *Save and request certificates* (languages). *Batch
   report* (PDF) before and after saving; before saving it is marked "not saved".

*Implementation note (WP5, 2026-12-25; `utils/db_batch_wizard.R`, `db_batches_server.R`, `test-shiny-db-batch.R`):*
* Action `batch_wizard(lot, product, version, dry_run, files, workdir)`; `version` NULL = the approved version of the
  default method of the product (or of the lot's first column's product). `dry_run` (*Try on files*): drafts offered, a
  folder under `tempdir()`, no Save buttons, a read-only database allowed. No database, schema 1, or a read-only
  database (not dry): an alert, no dialog.
* Jobs: `db_bg_job("batch_run", …, "lcqc_batch_run")` and `db_bg_job("batch_save", …, "lcqc_db_batch_save")` (package
  function names only: the worker loads lcqc without the app). `lcqc_job_status()` reads `save.json` for kind
  `batch_save`, so the badge shows the save's own progress. Working folders `<batch_workdir>/<time>-<pid>-<n>`; the
  review (decisions, acknowledgements, retest reasons, run settings, languages) is kept beside the folder in
  `.<folder>.review.rds`, because the package refuses foreign files inside it and a resumed save needs the same
  decisions; removed once saved.
* Deviations: row edits are an inline panel under the plan table (a second modal would replace the wizard); run values
  typed in step 3 go to `lcqc_batch_run(run_values =)` so the hand edits of step 2 are kept, and a value changed in the
  review re-runs only that item; the instrument is preselected from the files' instrument names (one hit) else the
  default instrument; thumbnails are inline SVG of the run's traces (group members overlaid), not drawn over the
  product reference (no reference trace without a saved reference analysis). Batch-wide reasons (`raw_duplicate`,
  `blocked_lot`, `test_mix_expired`) are asked only after a refusal names them; the test-mix deviation reference is
  asked by the request dialog (5.5 rule 6), not here.
* Not built: a one-off specification per column in the review (change it after saving, on the Analyses page).
* The method read back from a working folder's `method.json` does not give the same batch method key, so the app
  resumes a folder with the version's definition read from the database by its uid (package fix pending).

### 6.7 Certificate dialogs and the Approvals page

Shared by the card, the Columns toolbar (bulk), the Save dialog, the batch review and the Approvals page
(`server_modules/db_cert_server.R`):
* **Request**: the dry-run checks (✓/⚠/✗ per rule of 5.5, from codes), template version, languages, acknowledgements
  still missing (reason per flag), deviation reference and reason when needed, a reason when re-certifying a shipped
  column, *Preview*, *Request*. No approver field: the approver is whoever approves.
* **Bulk request**: one row per selected column with its check; *Request n certificates*; rows that cannot be
  requested are listed with the reason.
* **Approve** (Approvals page): one or many selected requests; the dialog shows, per request, the verdict, the flags
  and their acknowledgements, any deviation, and self-approval when it applies. *Approve*
  runs in a `db_bg_job` with progress; *Download* at the end (zip of the renditions). Shown only to active signatories.
* **Reject**, **Withdraw**, **Reissue**, **Void**, **Add language**: a reason (`db_reason_modal`) where needed; the
  guide line of 5.5 at the top of each.
* **Concession**: not in 1.4.0 (Q4, 5.9).

*Implementation note (WP5, 2026-12-25; `db_cert_server.R` (shared module `cert_dialogs`), `db_approvals_server.R`,
`test-shiny-db-cert.R`):*
* `cert_request(column_id, basis, acks, langs, reason, on_done)`: the dry run per rule, template and version, the
  template's allowed languages (default preselected), reason boxes for flags not acknowledged yet (sticky once shown,
  pre-filled with the Apply reasons), the automatic-verdict line of hand edits, deviation reference and reason when a
  deviation code appears or something was typed, a reason for `shipped_reason` / `lot_blocked`; *Check again*,
  *Preview*, **Send the request** (the English key "Request" is a noun elsewhere). A refusal replaces the shown rules.
* `cert_bulk_request(column_ids)`: one check per column, "Request n certificates", per row the number or the refusal.
* `cert_reissue`, `cert_void` (shipments listed, "Customer notified (date and how)"), `cert_add_language` (allowed
  languages minus the renditions): only for issued certificates, the 5.5 guide line on top. `cert_download`,
  `cert_preview` (`preview_<…>.pdf`), `cert_reject`, `cert_withdraw(request_id, column_id, again)` ("Request again after
  withdrawing", for `basis_changed` / `template_changed`), `cert_verify_file()` (file and/or number or code; results
  labelled by `lcqc_labels(lang, "cert_verify")`).
* `cert_approve(request_ids)`: active signatories only; one card per request (automatic verdict, basis, batch,
  requester, deviation, reason, blocking flags with acknowledgement and detail lines, self-approval or the four-eyes
  block, the specification results); *Approve (n)* runs `lcqc_db_certificate_approve()` in `db_bg_job("cert_approve")`;
  the results list number, serial, issued or the refusing rule, and the verification code; *Download* =
  `lcqc_db_certificate_export(zip =)` (renditions and `index.csv`, stored zip written in R, `R/zip.R`). Four-eyes-blocked
  requests are sent too; the package refuses them and they stay pending.
* Approvals page: `lcqc_db_certificate_requests(status = "pending")` read once per database change (also the badge,
  NULL for non-signatories and schema 1), filtered in memory by batch ("B-000012", "b12", "12"), lot number (no child
  lots) and part number. Preview, Approve and Reject for signatories; Withdraw and "Withdraw and request again" for
  one's own requests or any for a signatory. `db_navigate("approvals", kind = "batch", label =)` fills the batch filter.
  200 pending requests: first render 0.36 s, a filter change 55 ms.

### 6.8 Lot certificate dialog (1.4.1 by default)

Lot header and status; the lot specification's items with current values and results; missing properties as links
to the Properties grid (with source and date fields); the basis (n tested / passed / failed, method versions) and
its minimum; languages; *Preview*; *Request* (only when every release item conforms; otherwise *Download lot report*,
unnumbered).

### 6.9 Replicate statistics (Analyses page)

Select analyses of one column -> a table per named peak: n, mean, SD, %RSD of tR, area and height. When they share a
method version with replicate specs, those specs are shown with their limits and results. *Save as replicate group*
(`lcqc_db_group_save()`) checks the completeness rule (2.4): any current analysis of that column and version that is
not selected and not in a valid group is listed, and must be added or invalidated with a reason in the same step. A
reason is needed when any member's existing verdict changes. Then *Request certificate*. Analyses of different
versions or columns are refused, with the reason.

*Implementation note (WP5, 2026-12-25; `db_analyses_server.R`, `test-shiny-db-pages-analyses.R`):* the dialog reads
`lcqc_db_group_preview(db, analyses)` (exported: `ok`, `problems` by code, `missing`, the stats, the specifications with
their results, flags, automatic verdict; stats are given even when only `group_incomplete` is in the way). Each missing
analysis gets add / invalidate (none preselected) and a reason; *Check again* previews with the added ones; *Save as
replicate group* = `lcqc_db_group_save(analyses, invalidate = list(A-number = reason), reason)`, an undecided one left
to the package's `group_incomplete` refusal. After the save: the G-number and *Request certificate* with basis "G-…".
*Invalidate group* and a member's *Set verdict* go through `lcqc_db_group_invalidate()` /
`lcqc_db_group_set_verdict()`.

### 6.10 Trace, search and verification

* The forward trace of a lot lists its batches (number, date, items, excluded items with reasons), the certificates
  and requests of its columns and of the lot. The backward trace of a serial shows the certificates
  (number, revision, status, renditions, verification code, requested by, approved by and at), superseded and void
  ones struck through, and every evaluation with its cause.
* `lcqc_db_search()` kinds: `certificate_number`, `verify_code`, `batch_number` (B-…), `group_number` (G-…).
* *Verify a certificate PDF* (5.6).

*Implementation note (WP5, 2026-12-25):* the search kinds are named `certificate` (id = document_id; a certificate
number or verification code typed: label "Certificate number" / "Verification code"), `batch` (id = batch_id; label
"B-000012 (n_columns / n_files)") and `group` (id = group_id; label "G-000034 (serial, n = 3)"), exact only; "B-000012",
"b12" and "G 34" are accepted; the app also routes `certificate_number`, `verify_code`, `batch_number` and
`group_number`. Routing: certificate -> the column's card with the row marked (a lot certificate -> the lot), batch ->
Batches detail, group -> Analyses with the members selected. `lcqc_db_trace()` returns `evaluations` (every
evaluation of the traced analyses and their groups: test, cause, version, automatic verdict, flags, acks, flag
detail, results hash, when, by, current, spec source), `certificates` with lot certificates, requester, approver and
time, self-approval, deviation reference and superseded number, and `requests` with kind, lot, languages, supersedes
and document; the trace PDF and CSV print evaluations and requests, labelled in the report's language
(`test-db-trace-p3.R`). A batch has no trace root of its own. (Wave 4: *Verify a certificate PDF* works only on a
schema-2 database: on a 1.3.0 database the button is hidden and a click gives the upgrade note; a read-only 1.4.0
database still verifies.)

### 6.11 Settings

*Certificates* card: number formats (with a live example and the next number), company time zone, the **signatory
register** (login, display name, title per language, active; adding, editing or retiring one needs a reason and is
logged; the current login is offered as a new entry), "always a second person" (`cert_four_eyes`), "instrument
qualification required" (`require_qualification`), the default template, lapsed numbers. "Batch working folder"
(default `<data dir>/batches`) and the number of batch workers are per-PC preferences. There is no "approver name on
this PC" (R1).

*Implementation note (WP5, 2026-12-25; `db_settings_server.R` `db_setc_card()`, `test-shiny-db-settings-cert.R`):* the
card shows the number formats with the next number (`lcqc_db_cert_next_number(format = typed)`), time zone, the two
switches (four-eyes and qualification; no other compliance switch), the default template, the signatory register
(add, edit, retire, reactivate with a reason) and the numbers: lapsed ones with reason and time, and numbers reserved
without a pending request, which can be lapsed here (`lcqc_db_cert_lapse()`, the only ones it accepts). Only changed
values are sent, with one reason. The per-PC preferences are `batch_workdir` (NULL = `<lcqc_data_dir()>/batches`),
`batch_workers` (1-16) and `batch_test_mix` (the test mix last used). A 1.3.0-schema database shows the upgrade note;
the batch preferences stay.

---

## 7. R package API vs app code

Same conventions as Phase 2 (5): classed conditions, write functions take `reason`, all SQL in the package and
parameterised, every database function behind `.lcqc_need_db()`.

### 7.1 Package (`R/`), exported unless marked internal

`R/method_spec.R`, `R/labels.R` (WP1)

```
LCQC_PEAK_NUMBER_FIELDS                   # 2.1
lcqc_method_match(settings, version_settings, named = FALSE)   # 1/0; named = TRUE drops LCQC_PEAK_NUMBER_FIELDS and rpr$spec_* too
.lcqc_settings_hash_core(settings)        # internal
lcqc_labels(lang = "en", what = NULL)     # 8: metrics, units, roles, problems, flags, rules, verdicts, sections, codes
lcqc_spec_metrics()                       # data.frame(metric, scope, unit, source); labels via lcqc_labels()
lcqc_spec_parse(text)                     # -> list(lower, upper, lower_incl, upper_incl, decimals) or NULL + attr(reason)
lcqc_spec_format(spec, lang = "en")       # "≥ 12 000", "0,90–1,30" (ru), "≤ 180 bar", "%RSD area ≤ 0.85"
lcqc_round_half_up(x, digits)
lcqc_identify_peaks(peaks, method_peaks, choice = NULL, unassigned_max_pct = 0.5)   # 2.2
lcqc_spec_eval(summary, ident, specs, run_values = list(), reference = NULL)        # 2.3 -> data.frame + attr(flags)
lcqc_spec_verdict(results, specs)         # pass | fail | incomplete
lcqc_replicate_stats(summaries, idents, quantities = c("rt", "area", "height"))   # 2.4
lcqc_replicate_eval(summaries, idents, specs, stat = c("mean", "each"))
lcqc_rsd_limit(rule = c("fixed", "rsdmax", "jp_reduced"), n, b = NULL, limit6 = NULL)
lcqc_flags()                              # data.frame(flag, blocking, help_key): the flag list of 4.3
```

`R/db_methods.R` (WP1, additions)

```
lcqc_db_method_version_new(db, method, settings, conditions = list(), change_note, copy_from = NULL, steps = NULL)
    # conditions keys + wl, mix, bp_unit, bp_corrected; copy_from (default: the newest earlier version) copies peaks
    # (with lineage_uid, anchors remapped), specs (peaks remapped) and certificate choices
lcqc_db_method_definition_save(db, version_id, peaks = NULL, specs = NULL, cert = NULL, row_version)
    # draft only; one transaction: peaks updated in place by uid, new ones inserted (anchors first), specs remapped by
    # peak uid, removed rows deleted after their specs; bumps method_version.row_version (F15)
lcqc_db_method_definition(db, version_id) # list(version, settings, conditions, steps, peaks, specs, cert): engine input
```

`R/db_eval.R` (WP1)

```
lcqc_db_evaluate(db, id, version = NULL, reason = NULL)          # 2.3, cause 'evaluate'
lcqc_db_amend_run_values(db, id, values, reason)                 # cause 'amend'
lcqc_db_resolve_ident(db, id, choice, reason)                    # cause 'resolve'
lcqc_db_evaluations(db, id)                                      # every evaluation of an analysis or group
lcqc_db_spec_results(db, ids, current = TRUE)                    # long data.frame for the Analyses page, exports, Phase 6
lcqc_db_group_save(db, analyses, invalidate = list(), reason = NULL)   # 2.4, 6.9; completeness rule
lcqc_db_group_set_verdict(db, id, verdict, reason)
lcqc_db_group_invalidate(db, id, reason)
lcqc_db_acknowledge(db, eval_id, flags, reasons)                 # acknowledgements outside a batch or request
```

`R/read_csv.R`, `R/engine_args.R`, `R/engine.R`, `R/batch.R` (WP2, WP3)

```
lcqc_read_csv(file_path, header, sep, dec, tr = identity)   # moved from utils/data_loading.R (read_data, csv_table_start)
lcqc_settings_upgrade(settings)           # legacy_method_fix + plate_keys_fix + setting_or_default, moved from the app
lcqc_step_args(settings, step, ctx = list())          # 3.1
lcqc_process(file, settings, method = NULL, column = list(), conditions = list(), blank = NULL, steps = NULL,
             format = "auto", progress = NULL)        # 3.2 -> 'lcqc_run'
lcqc_run_bundle(run); lcqc_run_write(run, file, registry = NULL, batch = NULL)
lcqc_file_meta(file, format = "auto")
lcqc_batch_plan(files, serials = NULL, run_values = NULL, db = NULL, lot = NULL, product = NULL, version = NULL,
                replicates = NULL, blank_pattern = getOption("lcqc.batch_blank_pattern"))   # 4.1 -> data.frame
lcqc_batch_run(plan, method, workdir, run_values = NULL, progress = NULL)    # 4.2 -> 'lcqc_batch'
lcqc_batch_load(workdir)                  # resume / review an unsaved batch
lcqc_batch_summary(batch, lang = "en")    # 4.3
```

`R/analysis_file.R`, `R/analysis_summary.R` (WP2): format version 2 read/write (content kind `engine` accepted);
bundle version 2 in `lcqc_analysis_summary()` (with `ident`; `peak_name` unchanged).

`R/db_batch.R` (WP3)

```
lcqc_db_batch_save(db, batch, instrument = NULL, test_mix = NULL, analyst = NULL, decisions = NULL, reasons = list(),
                   acks = list(), retest_reasons = list(), request = FALSE, langs = NULL, progress = NULL)  # 4.4
lcqc_db_batch_abandon(db, id, reason)
lcqc_db_batches(db, lot = NULL, product = NULL, from = NULL, to = NULL, status = NULL)
lcqc_db_batch(db, id)                     # list(run, items, groups, analyses, requests, documents)
```

`R/db_cert.R`, `R/db_lot_cert.R` (WP4)

```
lcqc_template_validate(layout)            # defaults filled, problems listed
lcqc_db_template_save(db, values, id = NULL, row_version = NULL, logo = NULL, reason = NULL)   # draft versions
lcqc_db_template_status(db, version_id, status, reason = NULL)    # approve / retire
lcqc_db_template_for(db, column = NULL, lot = NULL, version = NULL)   # -> approved template version
lcqc_db_signatory_save(db, login, display_name, title = list(), status = "active", reason)
lcqc_db_signatories(db, status = "active")
lcqc_db_certificate_check(db, column = NULL, basis = NULL, lot = NULL, langs = NULL, deviation = NULL)   # dry run
lcqc_db_certificate_request(db, column = NULL, basis = NULL, lot = NULL, langs, deviation = NULL, acks = list(),
                            reason = NULL)            # -> list(request_id, number) or a classed refusal
lcqc_db_certificate_approve(db, requests, reason = NULL, progress = NULL)   # -> data.frame(request, document, ok, error)
lcqc_db_certificate_reject(db, request, reason); lcqc_db_certificate_withdraw(db, request, reason)
lcqc_db_certificate_requests(db, status = "pending", column = NULL, lot = NULL, batch = NULL)
lcqc_db_certificate_payload(db, request)  # -> list (5.6), no write (preview)
lcqc_db_certificate_reissue(db, id, reason, basis = NULL, langs = NULL)    # -> a request
lcqc_db_certificate_void(db, id, reason, customer_notified = NULL)
lcqc_db_certificate_render(db, id, lang)  # add a language rendition
lcqc_db_certificates(db, column = NULL, lot = NULL, status = NULL, from = NULL, to = NULL)
lcqc_db_certificate_file(db, id, lang = NULL)   # verified local copy (= lcqc_archive_get)
lcqc_db_certificate_verify(db, text = NULL, file = NULL)
lcqc_db_certificate_export(db, ids, dir, lang = NULL, name = "{part_number}_{serial}_{number}_r{revision}_{lang}.pdf")
(lcqc_db_concession() and lcqc_db_concession_withdraw(): not in 1.4.0, Q4)
lcqc_db_cert_lapse(db, kind, number, reason)
lcqc_db_lot_spec_save(db, line, values, id = NULL, row_version = NULL, reason = NULL)    # 1.4.1 use
lcqc_db_lot_spec_status(db, id, status, reason = NULL)
lcqc_db_lot_stats(db, lot, lspec = NULL)
.lcqc_cert_reserve(con, kind, at); .lcqc_cert_rules(con, request); .lcqc_cert_number_format(format, n, date, tz)
```

`R/cert_pdf.R` (WP4)

```
lcqc_certificate_pdf(payload, file, lang, chrom = NULL, ref_chrom = NULL, logo = NULL, preview = FALSE)
lcqc_batch_report(batch, file, lang = "en")          # batch summary PDF (also from a saved batch)
.cert_draw(payload, lang, ..., dump = FALSE); .cert_number_format(lang); .cert_chrom_plot(chrom, peaks, ref, accent)
```

Changes to Phase 2 functions:
* `lcqc_db_record()` gains `batch = NULL`, `group = NULL`, `injection_no = NULL`, `run_values = NULL`, `acks = NULL`,
  `retest_reason = NULL` (required with `retest_of`), `verdict_reason = NULL`; it evaluates when the version has
  specs and computes `method_match` with `lcqc_method_match()`.
* `lcqc_db_set_verdict()` sets `verdict_source`, needs a reason against `auto_verdict`, refuses grouped analyses
  (code `grouped`).
* `lcqc_db_invalidate()` applies the group rule (1.3) and the basis warning (5.9).
* `lcqc_db_ship()` refuses a column without an issued certificate, or with one under review (5.9, Q4).
* `lcqc_db_add_document()` refuses the certificate kinds.
* `lcqc_db_column()` returns `certificates` and `requests`; `lcqc_db_search()` gets the new kinds.
* `lcqc_db_trace()` returns `batches`, `requests`, `certificates`, `evaluations`, and the trace PDF and CSV print them.
* `lcqc_record_manifest()` is versioned (1.5); `.lcqc_manifest_rows()` by version; group record hashes.
* `lcqc_db_check()` registers `certificates` (pending requests older than 30 days, payload hashes, renditions present
  in the archive, deep re-draw sample by text dump) and `groups` (record hashes).
* `lcqc_archive_put()` kinds `asset`, `batch`; `.lcqc_archive_dirs`, `.lcqc_archive_ext`, the archive check.
* `.lcqc_db_status_entity()` gains `document`, `batch`, `cert_request`, `template_version`, `lot_spec_version`.
* Products: `storage_solvent`, `usp_class` in `lcqc_db_product_save()` and the product import mapping; instruments:
  `qualified_until`, `qualification_ref` (in the save functions and the import).

New condition classes: `lcqc_spec_parse` (with `$reason`), `lcqc_method_incomplete`, `lcqc_engine_step` (with
`$step`), `lcqc_batch_resume`, `lcqc_cert_rules` (with `$rules`), `lcqc_cert_approval` (with `$rules`),
`lcqc_cert_number`. Rule and refusal results carry codes and parameters; their text comes from `lcqc_labels()`.

*Implementation note (WP1, database side):* signatures as built: `lcqc_db_method_version_status(db, version_id, to,
reason = NULL, confirm = NULL)`; `lcqc_db_method_definition_save()` requires `row_version` (`NULL` skips the check)
and returns `list(version_id, row_version, peaks, specs)`; `lcqc_db_record_check(..., run_values = NULL)` returns
`evaluation`; `lcqc_db_record()` returns `eval_id`, `auto_verdict`, `verdict`, `verdict_source` and `flags` besides
the 1.3.0 fields, and accepts `uid` (as before) for a batch member; `lcqc_db_invalidate()` returns
`group_invalidated` and `certificates` (numbers of issued certificates whose basis is the analysis: the warning of
5.9); `lcqc_db_evaluations(db, id)` takes an analysis or a group (`"G-000034"` or its uid);
`lcqc_db_spec_results(db, ids, current = TRUE)` covers analyses (group results: `replicate_spec_result` via
`lcqc_db_evaluations()`). `lcqc_db_set_relation()` is unchanged: a relation corrected later has no `retest_reason`
(it has its own reason). The app's Save dialog (`db_save_server.R:566`) does not pass `retest_reason` yet, so a retest
saved from it is refused with `lcqc_db_reason_needed` (code `retest_reason`) until WP5 adds the field
(`test-shiny-db-record.R` scenario "a new injection on the same column" fails until then).

*Implementation note (WP1 follow-up, specification on the fly, 2026-12-24):* new exported functions
`lcqc_db_spec_one_off(db, id, specs, reason)`, `lcqc_db_spec_save_version(db, id, specs, reason, confirm = NULL)`,
`lcqc_db_spec_set(db, id)`, `lcqc_db_spec_preview(db, id, specs, run_values = NULL)` and
`lcqc_db_default_instrument(db)`; `lcqc_db_record()` gains `specs`, `spec_reason`, `spec_save` (and returns
`spec_source`, `version_id`, `version_no`), `lcqc_db_record_check()` gains `specs`. New `lcqc_db_rule` codes:
`override_pass`, `spec_new`, `spec_identity`, `spec_unchanged`, `spec_set`, `group_spec`, `version_not_current`,
`draft_exists`, `draft_older` (no labels yet for refusal codes: WP5/WP6). See the notes of 2.3 and 2.4.

*Implementation note (PE4 and WP5, 2026-12-25):* API added or changed for the app (labels for the refusal codes are
now in `lcqc_labels(lang, "db_rule")`, 1.4):
```
lcqc_process(..., peak_edits = NULL)                         # 3.2
lcqc_db_record_check(db, file, column, summary, new_column, run_values, specs, method_version = NULL)
                                                             # -> also peak_edits, evaluation$flag_detail (4.3)
lcqc_db_certificate_preview(db, request = NULL, column = NULL, basis = NULL, payload = NULL, lang = NULL,
                            file = NULL, template = NULL, as = c("pdf", "png"), page = 1L, dpi = 96)   # un-numbered
lcqc_cert_payload_file(db, file, column, run_values = NULL, specs = NULL, langs = NULL, summary = NULL,
                       method_version = NULL, instrument = NULL, test_mix = NULL, analyst = NULL)   # unsaved analysis
lcqc_db_certificate_requests(..., product = NULL)            # + verdicts, flags, acks, flag_detail, numbers (5.5)
lcqc_db_certificate_export(db, ids, dir = NULL, lang = NULL, name = ..., zip = NULL)   # dir optional with zip
lcqc_db_cert_next_number(db, kind = c("column_certificate", "lot_certificate"), format = NULL, at = Sys.time())
lcqc_db_cert_numbers(db, kind = NULL, status = NULL)         # used / reserved / lapsed, newest first
lcqc_db_group_preview(db, analyses)                          # 6.9
lcqc_method_check(peaks, specs = NULL, cert = NULL)          # data.frame(code, severity, table, row, field, message)
lcqc_db_batch_hand_rows(db, batch)                           # 4.3
lcqc_job_status(job)                                         # + save (save.json of a batch_save job)
lcqc_db_list(db, "column")                                   # + cert_state, cert_number; filter cert_state
lcqc_db_column(db, id)$analyses                              # + verdict source, group, batch, eval, edit counts,
                                                             #   cert_numbers (issued certificates on the analysis)
lcqc_db_search()                                             # + kinds batch, group (6.10)
lcqc_db_trace()                                              # + evaluations; requests and certificates widened
lcqc_db_analyses() / .lcqc_analysis_select()                 # + format_version, auto_verdict, verdict_source,
                                                             #   group, batch, injection_no, eval_id, edit counts
```
`lcqc_cert_payload_file()` duplicates the peak-value and spec-row logic of `R/db_cert_payload.R` for the unsaved
analysis (an equality test guards it). Zip files are written by `.lcqc_zip_store()` (`R/zip.R`, stored entries,
CRC-32 through `digest` when installed, else in R).

### 7.2 App (`inst/shiny-app/`)

| File | Content |
|---|---|
| `utils/db_engine_run.R` (new; sourced automatically as a `db_*` file) | `run_all_steps()` (the observer chain of 3.3), the replay helpers of 3.4 |
| `utils/db_pages.R` | `db_bg_job()`, `db_bg_job_cancel()` (4.2) |
| `utils/db_method.R` | arming after *Apply* (`lcqc_apply_method`, `db_apply_method_version`): fills only `LCQC_PEAK_NUMBER_FIELDS`, tracked like the link fields (6.5) |
| `utils/db_link.R` | `method_match` through `lcqc_method_match()`; the batch row of an *Open in workbench* |
| `utils/data_loading.R` | `read_data()` becomes a wrapper of `lcqc_read_csv()` (notifications kept) |
| `utils/session_state.R` | lazy open and replay of format-2 files (3.4); keeps writing format 1 |
| `server_modules/settings_server.R` | uses `lcqc_settings_upgrade()` from the package |
| `server_modules/db_batches_server.R`, `ui_modules/db_batches_ui.R` (new) | Batches page, wizard (6.6), review, resume/abandon, the status-bar badge |
| `server_modules/db_approvals_server.R`, `ui_modules/db_approvals_ui.R` (new) | Approvals page (6.2, 6.7) |
| `server_modules/db_method_editor_server.R` (new) | Peaks / Specifications / Certificate sections, called from `db_products_server.R` |
| `server_modules/db_templates_server.R` (new) | Certificate templates and Lot specifications sub-tabs and editors |
| `server_modules/db_cert_server.R` (new) | request / bulk request / approve / reject / withdraw / reissue / void / add language / lot certificate dialogs |
| `server_modules/db_save_server.R` | specification table, flags and acknowledgements, automatic verdict with override reason, required back pressure, retest reason, *Request certificate after saving* (6.5) |
| `db_columns_server.R`, `db_lots_server.R`, `db_analyses_server.R`, `db_trace_server.R`, `db_settings_server.R`, `db_products_server.R`, `db_registers_server.R` | the additions of 6.2 and 6.11; product, instrument and lot-property fields |
| `status_bar_ui.R` / `status_bar_server.R` | *Run all steps* button, batch badge |
| `tab9_report_server.R` | *Preview certificate* |
| `ui_modules/db_ui.R` | two `LCQC_DB_PAGES` entries (`batches`, `approvals`) |
| tab servers 1-8 | unchanged in 1.4.0 (F4) |

`app.R` is not edited: every new app file is a `db_*` file, found by name (`app.R:110-116`); pages are found through
`LCQC_DB_PAGES`. The functional test harness sources a fixed list (`test-shiny-functional.R:307-309`); the new
`helper-app-harness.R` sources what it needs itself.

*Implementation note (WP5, 2026-12-25):* the files as built differ from the table:
* `utils/db_jobs.R` (new) holds `db_bg_job()`, `db_bg_job_cancel()`, `db_bg_jobs()`, `db_job_progress()` and the
  status-bar badge `db_job_badge_server()` (not `db_pages.R` or the Batches page). `utils/db_p3.R` (new) holds the
  shared helpers (`db_lang`, `db_lbl`, `db_flag_text`, `db_rule_rows_ui`, `db_acks_ui` / `db_acks_value`,
  `db_verdict_source_icon`, `db_cert_mark`, `db_fmt_num`, `db_p3_ready`, `db_p3_upgrade_note`);
  `utils/db_flag_detail.R` (new) `db_flag_detail_text()` and `db_save_tr()`.
* `utils/db_engine_run.R` holds Run all steps only; the replay helpers are in `utils/db_replay.R` (new) with the
  stored-results dialog in `server_modules/db_stored_server.R` / `ui_modules/db_stored_ui.R` (new, shared module
  `stored`), and the workbench stages in `utils/session_state.R`.
* `utils/db_batch_wizard.R` (new) holds the wizard; `db_batches_server.R` the page. The method editor is
  `server_modules/db_method_editor_server.R` + `ui_modules/db_method_editor_ui.R`; the template editor
  `db_templates_server.R` + `db_templates_ui.R` (no lot specification editor: 1.4.1); the certificate dialogs
  `db_cert_server.R` + `db_cert_ui.R` (shared module `cert_dialogs`, no lot certificate dialog: 1.4.1).
* `tab6_deconvolution_server.R` changed after all (a job-state reactive for Run all steps), and `tab4_peak_detect_server.R`
  (the Run all steps seams, Recompute now, the login); `utils/data_loading.R` was changed in WP2, not in WP5.
* `www/i18n`: `zz_p3_common`, `_run`, `_arm`, `_batch`, `_cert`, `_method`, `_save`, `_template`, `_stored`,
  `_pages_cols`, `_pages_analyses`, `_a3` (`.json`), reconciled in wave 4: no `zz_p3_*` key is in another file or
  twice (`test-shiny-p3-i18n.R`); 86 English keys of the pre-1.4.0 files repeat across files with identical texts and
  stay. The shipped `translation.json` was regenerated with the app's `merge_translation_jsons(output_dir = www/i18n)`:
  it lacked 1 777 of the 3 612 keys (the app merges at start into a temporary folder, so it was not affected).

---

## 8. i18n, help, desktop, dependencies

* **Labels in the package** (F14). `lcqc_labels(lang)` (`R/labels.R`) is the one table for metric names, units,
  roles, problems, flags with their help texts, rule codes, verdict words, section titles and code labels used on
  certificates and in the Phase 3 screens; the app's Phase 3 modules call it instead of repeating these strings in
  JSON. Non-ASCII is escaped in the source. The i18n completeness test checks that every code of 1.4 has EN, RU and TR.
* **App strings.** New files sort after `zz_db_tables.json`: `zz_p3_batch.json`, `zz_p3_cert.json`,
  `zz_p3_method.json`, `zz_p3_messages.json`. The Phase 2 rules hold: no repeated English key across files, distinct
  labels for codes, the cross-file conflict test. About 350 strings (fewer than the draft's 400, because code labels
  moved to `lcqc_labels()`).
* **Terms** (fixed once, used everywhere; certificate wording in 5.10): "Incomplete" / "Не завершено" / "Eksik" is the
  one word for the undecided automatic result, in the Save dialog, the review, the Analyses page and the help (R24);
  "Request certificate", "Approve", "Rendition / language copy" get one term each in each language.
* **Number formats**: 5.10.
* **Help.** `db_method_help_{en,ru,tr}.md` (peak tables, windows, pick rules, unassigned peaks, specifications,
  rounding and the decision rule, %RSD rules and their limits of use, making a method), `db_batch_help_{en,ru,tr}.md`
  (plans, serial sources and conflicts, replicates and completeness, flags and acknowledgements, exclusions, resume),
  `db_cert_help_{en,ru,tr}.md` (templates and their versions, signatories, request and approval, numbering, issue
  rules, deviations, reissue/void/add language, verification and what "not the issued copy" means, lot
  certificates). Keys appended to `helpfiles.json`.
* **Validation documents.** `inst/validation/formula_specification.md` gains %RSD, %RSDmax (clause and edition, n > 6
  rule), JP reduced-n (if kept), the rounding and decision rule, and the identification rules.
  `inst/validation/certificates.md` is new: content, request/approval and its limits (Windows login only, the
  signatory register editable by anyone with a logged reason), numbering, verification.
* **Dependencies: none new.** Imports unchanged; `pdftools` (Suggests) is used only under `tests/`, never in `R/` or
  the app, so `build_desktop.R` does not bundle it (F13). The desktop `required_pkgs` and the frozen bundle are
  unchanged.
* **Desktop self-test** (`desktop/app/selftest.R`) gains: draw a synthetic certificate in EN, RU, TR and EN+RU in
  `tempdir()` and check that each PDF opens and is non-empty and that the text dump contains the number and the
  verdict word; run `lcqc_process()` on the bundled example with a two-peak method.
* **Desktop README / DEVELOPER.md**: certificates (where the PDFs are, export for the website), signatories, batch
  working folders (in `LCQC_DATA_DIR`, per user; uninstall leaves them).

*Implementation note (WP1):* `lcqc_labels(lang, what)` returns, for one group, a named character vector code ->
label, else a named list of them. Groups: every code list of `lcqc_db_codes()` (Phase 2 lists included, their RU/TR
taken from the app's `zz_db_*.json` where it had them), `metric` (the codes of `lcqc_spec_metrics()`), `unit` and
`flag_help`. `lcqc_flags()` has two extra columns, `suffix` (`peak`, `step` or empty) and `stage`; `serial_unknown`
and `error` are marked blocking. Certificate words (sections, decision rule) are left to WP4.

*Implementation note (WP5, 2026-12-25):* app strings are in twelve `zz_p3_*.json` files (7.2). Help: besides the three
files above, `db_template_help_{en,ru,tr}.md` (templates, layout editor, placeholders) is a fourth Phase 3 file, so
signatories, numbering and the Certificates card are in `db_admin_help`; `db_record_help` (Save dialog with
specifications, applied version, outbox), `db_registry_help` (Columns, Lots, Registers additions), `db_history_help`
(Analyses and Trace additions), `tab4_help` (Run all steps, Recompute now) and `tab9_help` (method specifications,
Preview certificate) gained sections. Fixed terms as used in the screens and help: "Incomplete" / "Не завершено" /
"Eksik"; certificate = "паспорт" / "sertifika"; Request certificate = "Запросить паспорт" / "Sertifika talep et";
Approve = "Утвердить" / "Onayla"; rendition = "языковая версия" / "dil kopyası"; batch = "пакет" / "toplu iş". The
help states the user's decisions: every column ships with a certificate, templates ship with placeholders only, no
second person is required (`cert_four_eyes` optional, off), hand peak edits never appear on the PDF report or the
certificate, column QC only.

*Terms decided by the user, 2026-12-25 (manual_checks_1.4.0.md check 1; enforced by `test-i18n-consistency.R`):*

| EN | RU | TR |
|---|---|---|
| Certificate (LCQC's own, column and lot) | паспорт everywhere: "Паспорт хроматографической колонки", "Паспорт партии колонок", "Паспорт №", watermark "Не является паспортом" | sertifika: "Kolon Test Sertifikası", "Kolon Lotu Sertifikası" |
| A supplier's certificate (CoA) of a lot or of the media | сертификат (the only use left) | sertifika |
| Injection, blank injection, injection volume | ввод (ввод пробы), холостой ввод, повторные вводы, число вводов, объём пробы; never "инжекция" | enjeksiyon |
| Acknowledge (a flag) | подтвердить | kabul et (Kabul et..., İşaretleri kabul et, kabul edildi, kabul edilmedi) |
| Approve (a certificate, a method or template version) | утвердить | onayla ("teyit" for the method-approval confirmations) |
| Lot | партия | lot (lot numarası, lotun, lota, lottan); never "parti" |
| Release (certificate section, release test, release specification) | выпуск | serbest bırakma |
| Request certificates (several columns) | Запросить паспорта | Sertifikaları talep et |


---

## 9. Test plan

All tests use temporary folders; no browser tests. Helpers:
* `helper-p3.R`: `fake_testmix(serial, shift = 0, impurity = FALSE, split = FALSE, noise = 0.2, format = "csv",
  acquired = NULL, seq_no = NULL)` writes a synthetic test-mix chromatogram (EMG peaks for uracil, toluene,
  naphthalene and biphenyl; optional impurity between toluene and naphthalene, optional split peak; Sample ID =
  serial) whose N, Tf, As and Rs are known analytically (as the Phase 1 conformance tests do); `fake_method(db)` makes
  an approved version with 4 peaks, 8 specs and replicates = 1, an approved template version and one signatory;
  `local_test_db()` comes from Phase 2; `as_login(login, code)` runs code under another actor login; `fake_run(serial,
  method, verdict = "pass", flags = character())` builds an `lcqc_run` with known results without the engine, so
  WP3 and WP4 can be built and tested before WP2 lands.
* `helper-app-harness.R` (F12, WP2, about 0.5 session): one `testServer()` over a wrapper server that calls the tab
  1-8 module servers with a shared `sync`; an echo loop that applies the `update*Input` messages sent by the modules
  back to their inputs (generalising `fn_module_env`/`fn_echo` of `test-shiny-functional.R`); helpers to load a file,
  set inputs, click a tab's apply button and wait for its completion flag; *Apply method* through the real
  `lcqc_apply_method()` with its input updates echoed. It sources the app files it needs itself.

*Implementation note (WP1 M1):* `helper-p3.R` has `fake_testmix()` (CSV only so far), `fake_testmix_peaks()`,
`fake_testmix_summary()`, `fake_method_peaks()`, `fake_method_specs()`, `fake_method(db)` (written with SQL until the
definition editor exists) and `as_login(db, login, code)`; `fake_run()` waits for the run object of WP2. The 1.3.0
fixture `fixtures/db/db-1.3.0.sqlite` was made by `make_db_1.3.0.R` from the 1.3.0 sources of commit f77a376 (no
`v1.3.0` tag exists yet).


| File | Covers |
|---|---|
| `test-db-schema.R` (extended) | migration 2 statements; every refusal of the list at the end of 1.2 with its `lcqc:<code>:` prefix; partial unique indexes; `lot_property_history` on update and delete; `v_certificate_basis` for an invalidated, re-processed, verdict-changed basis, a later test with and without `retest_of`, a lot basis column whose decider moved, and a lot property changed after issue |
| `test-db-migration.R` (extended) | a 1.3.0 database fixture (`fixtures/db/db-1.3.0.sqlite`, made once on LCQC 1.3.0 by the hand-run script `fixtures/db/make_db_1.3.0.R`) upgraded to 2: data kept, every v1 `record_sha256` verifies, event chain verifies, `company_tz` set; a 1.3.0-schema connection (schema mocked) opens it read-only and its record check reports "not checked" (WP0) |
| `test-spec.R` | `lcqc_spec_parse` on 30+ strings (EN/RU/TR forms "не менее", "не более", "en az", "en fazla", decimal commas, ≥ ≤ NLT NMT, en-dash ranges, units, `ambiguous_comma` for "1,500" and "12,000", invalid strings with reasons); `lcqc_round_half_up` (1.25 -> 1.3, 2.675 -> 2.68, 1.24 -> 1.2, -1.25 -> -1.3); evaluation per scope; inclusive/exclusive bounds at the printed value; verdict pass/fail/incomplete; `info` and `optional_absent` never decide; `.cert_number_format` per language and bilingual |
| `test-rsd.R` | `lcqc_rsd_limit("rsdmax")` reproduces B 2.0/2.5/3.0 × n 3-6 exactly; n = 2 -> `rsd_n`; n = 7 and 10 -> the n = 6 limit with the note; `jp_reduced` reproduces the JP table (if kept); `lcqc_replicate_stats` against hand-computed values; `mean` vs `each` |
| `test-ident.R` | rt and rrt windows; `flag` (default), `largest`, `nearest` (each flagged `ambiguous`); one peak claimed by two windows: the nearer keeps it, the other falls back to its next candidate (`contested`) or is missing; missing required vs optional (`optional_absent`); missing anchor; `choice` (`resolved`); **the impurity case: numbers shift, names do not, and `unassigned_peak` is raised**; split peak -> `ambiguous` or `unassigned_peak`; same result from bundle peaks and from `analysis_peak` |
| `test-engine.R` | `lcqc_settings_upgrade` on 1.0.0, 1.1.x and 1.2.0 method files (same results as the app's functions before the move); `lcqc_read_csv` runs without Shiny on the CSV fixtures (F30); `lcqc_step_args` per step on fixture settings (argument lists captured once from the tab code into `fixtures/engine/args-<step>.rds` by a hand-run script); named roles override only `LCQC_PEAK_NUMBER_FIELDS`; `lcqc_process` on the synthetic test mixes gives the analytic N/Tf/As/Rs within the Phase 1 tolerances; an error in a step gives `error:<step>`; nothing printed (`expect_silent`); `lcqc_file_meta` per format (sequence numbers where present) |
| `test-engine-equivalence.R` (harness) | for each reference chromatogram: tabs 1-8 driven through their buttons vs `lcqc_process()` -> identical `lcqc_results_digest()`; *Run all steps* after *Apply* gives the same digest as the buttons |
| `test-analysis-file.R` (extended) | format 2 round trip; content kind `engine` without `$state` accepted; the 1.3.0 reader (a frozen copy kept in the test) refuses format 2 with `lcqc_analysis_newer`; app files of 1.4.0 are still format 1 and open in it |
| `test-db-methods.R` (extended) | definition save on a draft (peaks updated in place, specs remapped, removed peak with its specs, anchors first) under `foreign_keys = ON`; frozen after approval; `copy_from` keeps `lineage_uid` and remaps anchors and spec peaks; approval checks incl. the *confirm* items; `method_match`: arm, save -> 1; change a mode field -> 0; Phase 2 hashes unchanged |
| `test-db-eval.R` | evaluation at record; `lcqc_db_evaluate` on a pre-1.4.0 analysis names its peaks through `v_analysis_peak_named` while its results digest is unchanged (F2); amend back pressure -> new evaluation, verdict follows when `auto`, stays when `override`; resolve identification; manifest v2 and `results_sha256` change with each evaluation; v1 records untouched |
| `test-db-group.R` | group verdict mirrored to members (`verdict_source = 'group'`), each member keeps its own evaluation; member-level verdict refused (`grouped`); group verdict override needs a reason; completeness rule (a left-out analysis must be added or invalidated); invalidating a member invalidates the group and reverts the others -> column status recomputed; group record hash |
| `test-db-batch.R` | plan: natural sort and injection-time order; every serial source resolved; conflict -> `serial_conflict`; pasted list of the wrong length refused; run values by serial and by row count; duplicates in one batch refused, `same_injection`, `injection_gap`; blank role; replicate grouping; consistency flags; run + save of 6 columns with one 3-injection group, one failed column, one excluded file, one refused duplicate and one processing error: rows in every table, statuses, `batch_item` for all files with candidates and acks, counts; `retest_of` and `retest_reason` set for a column tested before; a hand-processed row linked by raw SHA-256; **resume after a forced stop between two group transactions writes nothing twice**; `STOP` file honoured; abandon needs a reason |
| `test-db-cert.R` | request reserves a number (per year in the company time zone, stubbed clock across New Year in UTC+3); approval creates document, certificate, test, renditions, links; reject/withdraw lapse the number; a failed draw leaves the request pending with its number; one pending request and one issued certificate per column; **two connections requesting the same column at once: one is refused and no number is consumed** (F30); every rule of 5.5 refused with its code (not passed, `incomplete`, override, unacknowledged blocking flag, invalidated analysis, newer retest, scrapped column, blocked lot, shipped column without a reason, deviation without a reference, unqualified instrument, expired test mix, no approved template); approval rules (non-signatory refused; deviation approved by the requester allowed and recorded as self-approval (Q2); four-eyes on: self-approval refused; off: recorded); reissue: same number, revision + 1, old superseded; add language without reissue; void keeps the number; payload hash and verify code (clash -> 12 digits); verify by number, code and every rendition (genuine, not the issued copy, unknown); export names and `index.csv`; ship gate none/warn/require and the default from the template; ship refused for a column without an issued certificate on every line (with and without its own template), for one under review, and for an overridden fail; refused with no approved template at all; (no concession tests: not in 1.4.0); basis changed after invalidation, re-processing and retest; trace and search include certificates |
| `test-cert-pdf.R` | column certificates in en, ru, tr, en+ru: `pdftools::pdf_fonts()` all embedded, `pdf_text()` contains the expected RU/TR strings, the number on every page, the verification code and the verdict word; decimal comma in ru and tr; one page for 4 peaks and 10 specs; long tables paginate with the footer on every page; preview watermark and no number; logo in PNG and JPEG; `.cert_draw(dump = TRUE)` equals the text of the drawn PDF |
| `test-shiny-db-batch.R` (WP5, testServer) | the wizard on a temporary folder of synthetic files: side-by-side plan, paste serials (and a wrong count), conflicts, register inline, run (`db_bg_job` synchronous), review flags, acknowledge, exclude, save, save and request; the 6.1 rows "test 20 columns", "approve them" and "replicates" as scenarios |
| `test-shiny-db-cert.R` (WP5, testServer) | method editor (take peaks, take specs, edit, approve with confirmations); template editor (draft, preview, approve, new version); signatory register; Save dialog with specs (preselected verdict, override reason, required back pressure, acknowledgements, request after saving); Approvals page (approve many, reject, self-approval and deviation rules); card reissue / void / add language; the remaining 6.1 rows |
| existing | `test-shiny-syntax.R` picks up the new files; the i18n completeness and cross-file conflict tests cover `zz_p3_*.json` and `lcqc_labels()`; `test-session-state.R` covers lazy open and replay; every Phase 2 test passes unchanged except where this document changes a rule (ship gate, verdict source, retest reason), and those tests are updated, not deleted |

**Performance acceptance** (developer PC, local disk, one worker, no deconvolution): `lcqc_process()` median < 3 s per
synthetic test-mix file; a 20-file batch < 90 s from *Run* to review; save of 20 columns < 30 s; 20 certificates
approved (EN, one rendition each) < 60 s; one certificate drawn < 2 s; the Batches and Approvals pages open < 300 ms
with 500 saved batches and 200 pending requests.

**Manual checks in WP6**: a certificate printed on paper in RU and TR and read by a native speaker who knows QC (terms
of 5.10); a 20-column batch on the network-share test setup of Phase 2 (two clients), with one client approving while
the other saves; the approval flow with two Windows logins.

*Implementation note (PE4 and WP5, 2026-12-25):* the WP5 tests were split by screen instead of the two files of the
table: `test-shiny-p3-foundation.R` (pages, badges, actions, search routing, condition texts, jobs),
`test-shiny-run-all.R` and `test-peak-editor-tab4.R` (Run all steps, keep/discard, Recompute now),
`test-shiny-db-arm.R` (arming, chip, tab 9 preview), `test-shiny-db-method.R`, `test-shiny-db-template.R`,
`test-shiny-db-settings-cert.R`, `test-shiny-db-save-p3.R`, `test-shiny-db-batch.R`, `test-shiny-db-cert.R` (dialogs and
Approvals), `test-shiny-db-stored.R` (format 2, Open in workbench), `test-shiny-db-pages-cols.R`,
`test-shiny-db-pages-analyses.R`, and in wave 4 `test-shiny-p3-scenarios.R` (the 6.1 rows end to end, no database,
1.3.0 schema; 6.1 note), `test-shiny-p3-i18n.R` (zz_p3_* keys, literals of the Phase 3 and Database files, help keys
and files) and the edited-file case of `test-engine-equivalence.R` (3.3 note). Package side: `test-engine-peak-edits.R`,
`test-db-peak-edits.R` (bundle, summary, schema, manifest, the three flags, automatic verdict, four-eyes),
`test-db-cert-preview.R`, `test-db-p3-app-queries.R`, `test-db-trace-p3.R`, `test-batch-job-save.R`, and additions to
`test-db-record.R` and `test-db-batch.R`. Each screen unit has a schema-1 smoke test (some with the
`fixtures/db/db-1.3.0.sqlite` file, others with a database object marked schema 1). Measured: 200 pending requests
list in 0.23-0.31 s and the Approvals page renders in 0.36 s (above the 300 ms target); the page timings with 500
saved batches and 200 pending requests were not built in WP5 (heavy on memory) and are left to WP6.

---

## 10. Work packages

Interfaces are fixed by this document: the DDL (1.2), the function signatures and condition classes (7.1), the app
contracts (7.2). Every work package can be built on the defaults of section 12; none waits for an answer.

**Order:** WP0 (before 1.3.0 ships) -> WP1 M1 -> (WP1 rest ∥ WP2) -> WP3 (needs M1 and `lcqc_process()`; develops
against `fake_run()` until WP2 lands) -> WP4 (needs WP1; WP3 only for "request after batch save") -> WP5 (needs the
WP1-4 interfaces; the method and template editors can start after WP1) -> WP6.

**Ownership of shared pieces:**

| Shared piece | Owner | Others |
|---|---|---|
| Migration 0002, codes, `lcqc_labels()`, manifest v2, `lcqc_identify_peaks()`, `lcqc_spec_eval()`, `lcqc_method_match()`, `lcqc_flags()` | WP1 (in M1) | everyone calls them |
| `lcqc_step_args()`, `lcqc_process()`, `lcqc_read_csv()`, bundle v2, format 2, the app harness | WP2 | WP3 consumes runs; WP5's Run all steps and replay |
| `db_bg_job()` | WP3 | WP4/WP5 (bulk approval, batch wizard) |
| `.lcqc_cert_rules()`, the request/approval functions | WP4 | WP5 shows their results |
| `db_cert_server.R` dialogs | WP5 | the card, Columns, Lots, Analyses, Save dialog, batch review, Approvals |
| i18n | `zz_p3_*.json` = WP5 | `lcqc_labels()` = WP1 (codes) and WP4 (certificate words) |

### WP0 — 1.3.0 pre-release guard — about 0.1 session
* `lcqc_db_check()` record check (`db_maint.R:195`): when the database schema is newer than `LCQC_DB_SCHEMA`, skip the
  record hashes and report "made by a newer LCQC: not checked". Test with a mocked schema 2.
* **Acceptance**: the test; nothing else in 1.3.0 changes. (If 1.3.0 has shipped without it, WP1 sets `min_reader = 2`
  instead, Q7.)

*Implementation note (WP0):* built together with M1 in the working tree (1.3.0 is not tagged): `records` and the new
`groups` check report one `info` row "made by a newer LCQC: not checked" when `PRAGMA user_version` is above
`LCQC_DB_SCHEMA`, and verify nothing else; the shipment part of `records` still runs. `min_reader` of 0002 stays 1.
Tests: `test-db-maint.R` (schema mocked one lower) and `test-db-migration.R` (the upgraded 1.3.0 fixture opened with
`LCQC_DB_SCHEMA = 1`).

*Implementation note (WP0, review of M1):* the guard in this working tree is mixed into schema-2 code, so it cannot
ship in 1.3.0 as it is, and b53d250 (1.3.0 without the guard) reports every version-2 record of an upgraded database
as "changed outside LCQC". `design/phase3_wp0_for_1.3.0.patch` is the WP0-only change against b53d250: `records` reads
`PRAGMA user_version` inline (no `groups` check, nothing else of M1), and the deep `summaries` check lists analyses of
a later file format (`analysis.format_version` above `LCQC_ANALYSIS_FORMAT_VERSION`, or `lcqc_analysis_newer` from the
file) in one `info` note "made by a newer LCQC: not checked" instead of an error per analysis; with its tests
(`test-db-maint.R`, `test-db-archive.R`: 187 expectations pass on b53d250). Release order: apply it on b53d250, release
and tag v1.3.0 from that commit, then put M1 on top. `min_reader = 1L` of 0002 is safe only then; if 1.3.0 ships
without the patch, set it to 2 (Q7). The same deep-check guard is in this tree. The records check also reports, per
analysis, an unknown manifest version (class `lcqc_db_manifest_version`; the other records are still checked) and a
version-1 record with a version-2 field set (`auto_verdict`, `verdict_source`, `retest_reason`, `batch_id`,
`group_id`, `injection_no`, `eval_id`), which no hash covers.

### WP1 — Schema, methods, identification, evaluation (package) — about 2.5 sessions
* **M1 (first, blocking)**: migration 0002 in `R/db_schema.R` (with its `r` step), codes and status entities in
  `R/db_codes.R`, archive kinds, manifest v2 and group record hashes, `lcqc_labels()` with every code, `lcqc_flags()`,
  `LCQC_PEAK_NUMBER_FIELDS` and `lcqc_method_match()`, `lcqc_identify_peaks()`, `lcqc_spec_eval()`,
  `lcqc_spec_verdict()`, `lcqc_round_half_up()`, `lcqc_spec_metrics()`, `helper-p3.R`, `test-db-schema.R` additions,
  `test-db-migration.R` with the 1.3.0 fixture.
* Rest: `lcqc_spec_parse()`, `lcqc_spec_format()`, `lcqc_rsd_limit()` (and the JP and USP edition checks of 2.4),
  `lcqc_replicate_stats()`, `lcqc_replicate_eval()`; `lcqc_db_method_definition_save()`, `copy_from`, approval checks,
  definition; evaluation inside `lcqc_db_record()` (with `retest_reason`, acks, run values); `R/db_eval.R` (evaluate,
  amend, resolve, groups, acknowledgements); verdict sources in `lcqc_db_set_verdict()`; the group rule in
  `lcqc_db_invalidate()`; product/instrument/lot-property fields in the save and import functions; the formula
  specification pages; tests `spec`, `rsd`, `ident`, `db-methods`, `db-eval`, `db-group`.
* **Acceptance**: listed tests green; the pharmacopoeia tables reproduced; a 1.3.0 database upgrades with every record
  hash valid; `R CMD check` clean for the new files.

### WP2 — Headless engine (package; no tab refactor) — about 3-4 sessions
* Stage A (about 0.5): the engine inventory (`design/phase3_engine_inventory.md`, 3.1), reviewed before any builder;
  argument fixtures captured from the tab code by the hand-run script.
* Stage B: `lcqc_settings_upgrade()` and `lcqc_read_csv()` moved (the app calls them); `lcqc_step_args()` for read,
  baseline, smooth, detect, integ, then dconv, psym, tplate, res, pv, retf, sepf, addmets, visc; named-role overrides.
* Stage C: `lcqc_process()`, bundle v2, format 2 read/write, `lcqc_file_meta()` per format (sequence numbers,
  acquisition method, pressure hint); the app harness (0.5) and `test-engine-equivalence.R`.
* **Acceptance**: `test-engine.R` and `test-engine-equivalence.R` green on every reference chromatogram; every
  existing tab, shinytest2 and testServer test passes unchanged; `lcqc_process()` performance target of 9.

### WP3 — Batches (package + job runner) — about 2 sessions
* `lcqc_batch_plan/run/load/summary` (serial resolution, ordering, flags, run values, groups, consistency checks);
  `db_bg_job()`; `R/db_batch.R` (save with groups first, retest relation, acks, hand-processed rows, resume, abandon,
  queries); `lcqc_batch_report()`; tests `db-batch`.
* **Acceptance**: listed tests green; a 20-column synthetic batch runs and saves within the targets; a forced stop and
  resume write nothing twice.

### WP4 — Certificates (package) — about 3.5 sessions, with the block layout engine of 5.3 (+1 for the lot certificate if Q6 keeps it in 1.4.0)
* `R/db_cert.R` (templates and versions, signatories, rules, request, approval, reject/withdraw, reissue, void,
  renditions, lapse, payload, verify, export, ship gate, basis view use, template export/import as `.lcqctemplate`
  files and the shipped starting layouts); `R/cert_pdf.R` (the block layout engine of 5.3: flow of full/half blocks,
  page breaks, split tables, every block type, the same drawing for the PDF and the editor preview; labels and number
  formats, footer, figure, text dump); `lcqc_template_validate()`; the QR encoder (`R/qr.R`, `test-qr.R`, Q3); Phase 2 changes of 7.1 (ship, search, trace,
  check); `inst/validation/certificates.md`; tests `db-cert`, `cert-pdf`.
* 1.4.1 part (or here, per Q6): `R/db_lot_cert.R` (lot specifications, `lcqc_db_lot_stats()`, lot certificate
  request and drawing), the reference overlay, Letter geometry.
* **Acceptance**: listed tests green; fonts embedded and RU/TR strings present; 20 approvals within the target; a
  failed draw leaves a pending request with its number; verification recognises a genuine, a re-saved and a foreign
  PDF.

### WP5 — App — about 4-4.5 sessions
* Method editor, the **layout editor** of 5.3 (block palette, drag-to-reorder cards with keyboard alternative,
  block settings, live preview redrawn after each change, undo/redo, import/export; `www/js/lcqc-sortable.js`) and
  the template settings (and lot specification editor per Q6), signatory register and Certificates card,
  Batches page and wizard with the badge, Approvals page, certificate dialogs, Save dialog changes, column card,
  Columns/Lots/Analyses/Trace additions, arming after Apply, *Run all steps* (observer chain), lazy open and replay of
  format-2 files, tab-9 preview; `zz_p3_*.json`; help files; `test-shiny-db-batch.R`, `test-shiny-db-cert.R`.
* **Acceptance**: every 1.4.0 row of 6.1 passes as a testServer scenario; with no database the app behaves as 1.3.0
  (Run all steps still works); with a 1.3.0-schema database the upgrade prompt appears and nothing else changes; the
  i18n conflict test passes.

*Implementation note (WP5, 2026-12-25):* built in four waves with PE4: wave 1 the package gaps (bundle, schema and
flags of the hand edits, previews, queries, labels), the app foundation (pages, actions, jobs, shared helpers) and Run
all steps (12db991); wave 2 the template editor and Certificates card, certificate dialogs and Approvals, trace
additions, Batches page and wizard, Save dialog, arming and tab 9 preview, method editor and Products page (6ff70c3);
wave 3 format-2 stored results and Open in workbench, Columns / Lots / Registers and Analyses / Trace additions, the
armed version in the Save dialog and the batch hand rows (14ce174); wave 4 the 6.1 scenarios end to end (6.1 note),
the i18n reconciliation and the regenerated `translation.json`, the edited-file equivalence test (which found and
fixed tab 8's pair lists after Apply), *Verify* only on a schema-2 database, the tab-9 preview of a file's own method,
`link$batch_row` removed, and these notes. Left to WP6: the page timings of 9. Not built (1.4.1, Q6): lot certificate dialog, lot specification editor, lot
"certified" badge, reference overlay. See the notes of 3.3-3.4, 4.3, 5.5 and 6.x for deviations.

### WP6 — Release integration — about 1 session
* RU/TR review of all new keys and of `lcqc_labels()` and the certificate terms by a QC-literate native speaker; help
  complete; self-test additions; desktop README and DEVELOPER notes; NEWS (verdicts become automatic when specs
  exist; certificates need approval by a registered signatory; every column ships with a certificate; overridden
  fails are marked inside LCQC and can ship; certificate numbering); the manual checks of 9; version 1.4.0.
* **Acceptance**: no untranslated key; the self-test passes in a clean Windows Sandbox for an ASCII and a non-ASCII
  user; the manual checks recorded in `inst/validation/`.

*Implementation note (WP6, 2026-12-25):* NEWS (upgrading from 1.3.0, Phase 3, the peak editor), desktop README and
DEVELOPER notes, Phase 6 mentions on the help pages, RU/TR term fixes with `translation.json` regenerated, and
`test-i18n-consistency.R` (machine checks of every RU/TR text: none empty, placeholders kept, no mixed scripts, 15
fixed terms). The NEWS line "overridden fails are marked inside LCQC and can ship" follows Q11 instead: a fail is
released through a one-off or new specification, and a verdict set by hand can only turn a pass into a fail. The
upgrade keeps `min_reader_schema` at 1, so LCQC 1.3.0 opens an upgraded database read-only. Self-test: five 1.4.0
checks (schema-2 database in a non-ASCII folder, an engine-processed analysis recorded with its automatic pass, a
certificate approved and verified by file and code, control chart, CSV/JSON/ANDI exports, test-mix presets; about
4 s), passed in a developer run (`LCQC_SELFTEST_LIB`); `Test-InSandbox.ps1 -UserTests` requires them. The page timings
of 9 are met (`inst/validation/performance_1.4.0.md`, `bench/p3_perf_bench.R`, `test-perf-pages.R`); the request
list now normalises the logins once (Approvals page 0.13 s median with 200 pending requests). Full suite
(`test_local`, LCQC_FULL_TESTS) 117 files, 1341 tests, 33591 passed, 0 failed, 0 errors, 15 skipped; the new and
changed test files also pass under `test_file()`. Left for the user: the RU/TR native review and the other checks of
`inst/validation/manual_checks_1.4.0.md`, the version bump, the desktop build and the Windows Sandbox run.

**Size.** 1.4.0 as recommended (Q6): WP0 0.1 + WP1 2.5 + WP2 3-4 + WP3 2 + WP4 3.5 + WP5 4-4.5 + WP6 1 = **about
16-17 sessions** (QR code moved in, about +0.5; concessions dropped, about -0.3; block layout engine in WP4 about +0.7
and the layout editor with live preview in WP5 about +1). 1.4.1 (lot certificate and lot specifications, reference
overlay, Letter, tab-9 reports on the layout engine): **about 2.5-3 sessions**, with no migration. The plan's estimate was 5-8; the difference is the engine's real size (F3), the
two-step release and the flag discipline (R1-R4), and numbered evaluations (R8). Further cuts that keep the schema:
*Try on files* (use a normal batch and abandon it, -0.3), replicate groups formed by hand (batch groups only, -0.3),
the stored-results page for format 2 (open always replays, -0.3). The engine, the request/approval split and the
blocking flags must not be cut.

---

## 11. (removed)

The hooks for Phase 4 (electronic signatures, compliance mode) were removed on 2026-12-25: the user dropped Phases 4 and 5. Kept: the hashes that verification uses, the frozen records, and the optional switches `cert_four_eyes` (Q2) and `require_qualification` (Q10).

---

## 12. Risks and open questions

### Decided here (with reasons)

* The engine reads the settings JSON through one mapper; the tabs are not refactored in 1.4.0; equivalence is tested
  on every reference chromatogram; *Run all steps* is the observer chain.
* Batch-made files are format 2, opened lazily (stored results), replayed only on request with a digest check.
* Identification by RT or RRT window, `flag` by default, explicit rules for contested, missing and unassigned peaks;
  names stored per evaluation; `analysis_peak.peak_name` stays the vendor's.
* Specifications are structured, frozen with the method version and evaluated on the value rounded as printed; the
  decision rule is printed. Evaluations are numbered and never overwritten.
* Replicates are complete groups; the pharmacopoeia %RSDmax rule only on responses; each member keeps its own result
  and mirrors the group's decision.
* Certificates are requested, then approved by a registered login; the payload is language-neutral; languages are
  renditions; numbers are reserved at request and lapse only with a reason.
* Templates and lot specifications are versioned and frozen on approval.
* Every blocking flag needs an acknowledgement with a reason before a certificate can be requested.
* Every column ships with an issued certificate (Q4); a fail is released by changing the specification on the fly
  (new specification, or one-off specification marked inside LCQC), and the certificate prints the limits actually
  applied (Q11).
* No new dependencies; grid PDF only; A4 in 1.4.0.

### Later (not in 1.4.x)

* Refactoring tabs 1-8 onto `lcqc_step_args()` (removes the duplicate argument building; the equivalence test makes
  it safe).
* A product-line test plan with several methods per certificate (R18; the schema is ready).
* A "no shoulder" criterion (needs a validated shoulder detector, R16).

### Risks

1. **Engine and tab code drift.** Two implementations of the argument building exist until the refactor. Mitigation:
   the inventory, argument fixtures captured from the tabs, the equivalence test on every reference chromatogram, and
   a rule that a tab change touching a `chrom_*` call updates the builder in the same commit (stated in DEVELOPER.md).
2. **Wrong peak named -> wrong certificate.** Mitigation: `pick = flag` by default; `unassigned_peak`, `contested`
   and `ident_mismatch` block until acknowledged; *Try on files* before approval; the certificate prints tR.
3. **Approval fatigue** (the approver clicks *Approve 20* without looking). Mitigation: the Approvals page shows flags,
   acknowledgements and deviations per row before the button, and approval is logged per certificate.
4. **The signatory register is editable by anyone with write access.** Mitigation: every change is logged with login
   and reason and appears in the trace; the limit is stated in `certificates.md`.
5. **Rounding disputes.** Mitigation: the decision rule is printed; the unrounded value is kept; `decimals` is
   editable per spec.
6. **Engine differences between LCQC versions.** Mitigation: the replay digest check marks them; stored results stay
   what the certificate printed; NEWS lists numeric changes.
7. **Network share during bulk approval.** Mitigation: Phase 2 discipline (archive copies outside transactions, short
   transactions); a failed approval leaves the request pending with its number.
8. **Size** (14-15 sessions for 1.4.0 against a 5-8 estimate). The deferrable parts are named in 10.

### Questions for the user (each has the default this design uses; none blocks a work package)

* **Q1. Certificate number format.** DECIDED 2026-12-23 (the default): `CC-{YYYY}-{#####}` (columns), `LC-{YYYY}-{####}` (lots), yearly restart
  in the company time zone. A setting (6.11), changeable before the first certificate. Affects WP4 (default only).
* **Q2. Approval.** DECIDED 2026-12-23: approval is a separate action by a registered signatory (Windows login);
  a second person is not required, also not for deviations and concessions (self-approval allowed and recorded);
  "always a second person" (`cert_four_eyes`) stays a setting, off.
  Handwritten signature lines off. Affects WP4 (approval rules, a setting) and WP5 (Approvals page).
* **Q3. Online lookup.** DECIDED 2026-12-23: the lookup URL printed as text when configured, *Export for web upload*,
  and the QR code, which moves into 1.4.0 (WP4).
* **Q4. Shipping without a certificate.** DECIDED 2026-12-23: never allowed. Every column on every line ships with an
  issued certificate (5.9); no per-line policy; no concessions. Clarified the same day: a failed specification is handled
  by changing the specification on the fly (Q11). Affects WP4 (ship gate, certificate rules) and WP5.
* **Q11. Changing a specification on the fly.** DECIDED 2026-12-23 (the user: "no need to overcomplicate"): the
  operator can change the specification of a test on the fly (Save dialog, batch review, column card). It is then
  either saved as a new specification (a new method version, approved by the operator's own login and recorded; no
  second person, Q2) or, if not saved, kept as a **one-off specification** for that analysis (reason required); the
  column is marked "One-off spec" inside LCQC only, nobody is notified. The test is re-evaluated against the
  specification actually applied, so the certificate is always true: it prints those limits and the result against
  them. Fail -> pass verdict overrides are replaced by this; pass -> fail stays. Affects WP1 (evaluation with
  `cause = 'one_off'` and a frozen spec set), WP4 (certificate prints the applied spec) and WP5 (dialogs, marks).
* **Q5. Branding and samples.** DECIDED 2026-12-23: LCQC ships only with placeholder templates ("LCQC default" and the
  starting layouts of 5.3, with a placeholder logo, company block, form number and generic statements in EN/RU/TR);
  each manufacturer adjusts them and saves its own templates. No company's branding or sample certificate is built
  in or needed. Affects WP4/WP6 (placeholder content only).
* **Q6. Release split.** Default: 1.4.0 = test methods, identification, specifications, evaluations, batches, column
  certificates with request/approval, the QR code (Q3) and the layout editor with live preview and template files
  (5.3, the user's wish of 2026-12-23); 1.4.1 = lot certificate and lot specifications, reference overlay, Letter
  paper, and tab-9 analysis reports on the same layout engine (schema already in 0002, no migration). Affects WP4 and
  WP5 scope.
* **Q7. 1.3.0 guard.** DECIDED 2026-12-23 (the default): WP0 goes into 1.3.0 before it ships, so a 1.3.0 PC can open a 1.4.0 database
  read-only. If 1.3.0 ships first, `min_reader = 2` (1.3.0 PCs then refuse the upgraded database). Affects WP0 and
  WP1 M1.
* **Q8. Lot certificate basis.** DECIDED 2026-12-23 (the default): all tested columns, at least 3, n tested / passed / failed printed, one
  method version unless declared equivalent. Per lot specification. Affects WP4 (1.4.1 part).
* **Q9. Russian (and Turkish) wording.** Default: "Паспорт хроматографической колонки" (column certificate),
  "Паспорт партии колонок" (lot certificate: column tests of a lot; the earlier "партии сорбента", sorbent, was
  wrong: LCQC is for column QC only, 2026-12-23; "Сертификат партии колонок" replaced by the user's decision of
  2026-12-25: "паспорт" everywhere), "Соответствует / Не соответствует"; "Kolon Test Sertifikası",
  "Kolon Lotu Sertifikası", "Uygun / Uygun değil"; decimal comma on RU and TR renditions. Confirmed by a QC-literate native speaker in WP6; editable per
  template. Affects WP4 (labels) and WP6.
* **Q10. Instrument qualification.** DECIDED 2026-12-23: optional and off. `qualified_until` is an optional field
  that is only printed when filled; no warning when empty, no refusal (rule 6 checks only the test mix expiry);
  `require_qualification` stays a setting, off. **Choosing an instrument is optional too** (some labs have one): with
  one registered instrument it is preselected; with none, nothing is asked and `instrument_mismatch` never fires.
  Affects WP4 (rule 6) and WP5.
