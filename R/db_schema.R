#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#DATABASE SCHEMA: migrations of the LCQC column, lot and analysis database (Phase 2)
#Migration 1 ('0001_init') is the DDL of section 1.2 of design/phase2_database_spec.md, statement for statement
#(one statement per element, so trigger bodies are never split), including the seed rows of status_transition.
#Migrations are additive (new tables, nullable or defaulted columns, indexes, seed rows, re-created triggers);
#a rebuild raises min_reader. Each migration: list(version, name, min_reader, sql = c(...), r = NULL | function(con)).
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#The schema version this LCQC writes and reads (PRAGMA user_version = MAX(schema_version.version)).
LCQC_DB_SCHEMA <- 1L

#PRAGMA application_id of an LCQC database ('LCQC' as a 32-bit big-endian integer).
.lcqc_db_application_id <- 1279480131L

#Migration 1 ('0001_init'): the DDL of section 1.2, unchanged (comments between statements kept as R comments).
.lcqc_db_sql_0001 <- c(
  r"---(CREATE TABLE meta (                       -- key/value, written by R; changes logged as 'database' events
  key   TEXT PRIMARY KEY,
  value TEXT NOT NULL
) WITHOUT ROWID;)---",
  # keys: db_uid (32 hex; new for a restored copy), genesis_uid (db_uid of the first database, never changed: the
  #       event-chain genesis), restored_from_uid / restored_from_snapshot / restored_at (restored copies only),
  #       db_name, created_at, created_by, created_lcqc,
  #       min_reader_schema ('1'), archive_dir ('lcqc-archive'; relative, or absolute for a restore that uses the
  #       archive in place), backup_dir ('lcqc-backups'),
  #       change_seq (+1 in every write transaction; polled by other PCs), moved_to (set when moved/restored),
  #       backup_target (optional external folder, UNC preferred), it_backup ('0'/'1': IT backs up this folder),
  #       last_snapshot ('YYYY-MM-DD'), last_snapshot_lock_ms
  r"---(CREATE TABLE schema_version (             -- one row per migration applied; MAX(version) = user_version
  version      INTEGER PRIMARY KEY,
  name         TEXT NOT NULL,             -- '0001_init'
  applied_at   TEXT NOT NULL,
  applied_by   TEXT NOT NULL,
  computer     TEXT NOT NULL,
  lcqc_version TEXT NOT NULL,
  backup_file  TEXT                       -- relative path of the pre-upgrade snapshot (NULL for 1)
);)---",
  r"---(CREATE TABLE status_transition (          -- allowed status changes; seeded and changed only by migrations
  entity       TEXT NOT NULL,             -- column | lot | method_version | record (product, line, instrument, test mix)
  from_status  TEXT NOT NULL,             -- '' = initial status of a new row
  to_status    TEXT NOT NULL,
  mode         TEXT NOT NULL DEFAULT 'manual',   -- manual | auto (recomputed from analyses) | ship | import
  needs_reason INTEGER NOT NULL DEFAULT 0 CHECK (needs_reason IN (0,1)),
  PRIMARY KEY (entity, from_status, to_status)
) WITHOUT ROWID;)---",
  r"---(CREATE TABLE event (                      -- append-only, hash-chained history of every change made by LCQC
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
);)---",
  r"---(CREATE INDEX ix_event_entity ON event(entity, entity_id, event_id);)---",
  r"---(CREATE INDEX ix_event_at     ON event(at);)---",
  r"---(CREATE INDEX ix_event_tx     ON event(tx_id);)---",
  r"---(CREATE TABLE product_line (               -- e.g. "C18 classic": holds the number patterns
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
);)---",
  r"---(CREATE TABLE test_method (                -- a named test, e.g. "RP standard test 150 mm"
  method_id   INTEGER PRIMARY KEY,
  uid         TEXT NOT NULL UNIQUE DEFAULT (lower(hex(randomblob(16)))),
  name        TEXT NOT NULL COLLATE NOCASE UNIQUE CHECK (length(trim(name)) > 0),
  description TEXT,
  created_at TEXT NOT NULL, created_by TEXT NOT NULL, updated_at TEXT, updated_by TEXT,
  row_version INTEGER NOT NULL DEFAULT 1
);)---",
  r"---(CREATE TABLE method_version (             -- frozen once approved; a change is a new version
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
);)---",
  r"---(CREATE UNIQUE INDEX ux_method_one_approved ON method_version(method_id) WHERE status = 'approved';)---",
  r"---(CREATE TABLE product (                    -- the SKU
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
);)---",
  r"---(CREATE INDEX ix_product_line ON product(line_id);)---",
  r"---(CREATE TABLE lot (                        -- packing lot = bulk media batch (one media batch can feed several SKUs)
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
);)---",
  r"---(CREATE INDEX ix_lot_parent ON lot(parent_lot_id);)---",
  r"---(CREATE INDEX ix_lot_line   ON lot(line_id);)---",
  r"---(CREATE TABLE lot_property (               -- the lot's own CoA data, open-ended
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
) WITHOUT ROWID;)---",
  r"---(CREATE TABLE lc_column (                  -- one physical column ('column' is an SQL keyword)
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
);)---",
  r"---(CREATE INDEX ix_column_product  ON lc_column(product_id);)---",
  r"---(CREATE INDEX ix_column_lot      ON lc_column(lot_id);)---",
  r"---(CREATE INDEX ix_column_status   ON lc_column(status);)---",
  r"---(CREATE INDEX ix_column_packed   ON lc_column(packed_on);)---",
  r"---(CREATE INDEX ix_column_hardware ON lc_column(hardware_key) WHERE hardware_key IS NOT NULL;)---",
  r"---(CREATE INDEX ix_column_station  ON lc_column(packing_station COLLATE NOCASE, packed_on);)---",
  r"---(CREATE INDEX ix_column_attn     ON lc_column(attention) WHERE attention IS NOT NULL;)---",
  r"---(CREATE TABLE shipment (                   -- every shipment of a column; rows are never deleted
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
);)---",
  r"---(CREATE INDEX ix_shipment_column ON shipment(column_id, shipped_on);)---",
  r"---(CREATE INDEX ix_shipment_order  ON shipment(order_key);)---",
  r"---(CREATE INDEX ix_shipment_return ON shipment(return_key) WHERE return_key IS NOT NULL;)---",
  r"---(CREATE UNIQUE INDEX ux_shipment_open ON shipment(column_id) WHERE returned_on IS NULL AND undone_at IS NULL;)---",
  r"---(CREATE TABLE instrument (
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
);)---",
  r"---(CREATE TABLE test_mix (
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
);)---",
  r"---(CREATE INDEX ix_test_mix_lot ON test_mix(lot_number COLLATE NOCASE);)---",
  r"---(CREATE TABLE archive_file (               -- every file in the managed archive; append-only
  sha256        TEXT PRIMARY KEY CHECK (length(sha256) = 64 AND sha256 NOT GLOB '*[^0-9a-f]*'),
  kind          TEXT NOT NULL,            -- analysis | document | import | trace
  rel_path      TEXT NOT NULL UNIQUE,     -- 'analyses/3f/3fa2...e1.lcqc', '/' separators, relative to the archive root
  size_bytes    INTEGER NOT NULL CHECK (size_bytes > 0),
  original_name TEXT,
  added_at      TEXT NOT NULL,
  added_by      TEXT NOT NULL,
  added_on      TEXT                      -- computer
) WITHOUT ROWID;)---",
  r"---(CREATE TABLE analysis (                   -- one archived complete analysis (.lcqc)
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
);)---",
  r"---(CREATE UNIQUE INDEX ux_analysis_file ON analysis(file_sha256) WHERE invalidated_at IS NULL;)---",
  r"---(CREATE INDEX ix_analysis_file     ON analysis(file_sha256);)---",
  r"---(CREATE INDEX ix_analysis_column   ON analysis(column_id, saved_at);)---",
  r"---(CREATE INDEX ix_analysis_injected ON analysis(injected_at);)---",
  r"---(CREATE INDEX ix_analysis_saved    ON analysis(saved_at);)---",
  r"---(CREATE INDEX ix_analysis_version  ON analysis(method_version_id);)---",
  r"---(CREATE INDEX ix_analysis_instr    ON analysis(instrument_id, saved_at);)---",
  r"---(CREATE INDEX ix_analysis_testmix  ON analysis(test_mix_id, saved_at);)---",
  r"---(CREATE INDEX ix_analysis_retest   ON analysis(retest_of)    WHERE retest_of    IS NOT NULL;)---",
  r"---(CREATE INDEX ix_analysis_reproc   ON analysis(reprocess_of) WHERE reprocess_of IS NOT NULL;)---",
  r"---(CREATE TABLE analysis_raw_file (          -- the raw vendor files inside the .lcqc
  analysis_id INTEGER NOT NULL REFERENCES analysis(analysis_id),
  seq         INTEGER NOT NULL,
  role        TEXT NOT NULL,              -- chromatogram | blank | other
  file_name   TEXT NOT NULL,
  size_bytes  INTEGER,
  md5         TEXT NOT NULL,              -- as in header$files
  sha256      TEXT NOT NULL CHECK (length(sha256) = 64),
  PRIMARY KEY (analysis_id, seq)
) WITHOUT ROWID;)---",
  r"---(CREATE INDEX ix_raw_sha ON analysis_raw_file(sha256);)---",
  r"---(CREATE TABLE analysis_peak (              -- the final peak table (after exclusions)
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
) WITHOUT ROWID;)---",
  r"---(CREATE INDEX ix_peak_name ON analysis_peak(peak_name COLLATE NOCASE) WHERE peak_name IS NOT NULL;)---",
  r"---(CREATE TABLE analysis_result (            -- summary results, long format (section 2.5)
  analysis_id INTEGER NOT NULL REFERENCES analysis(analysis_id),
  metric      TEXT NOT NULL,              -- canonical code (N_USP, Tf, Rs_USP, ...) or '<source>.<column>'
  peak_no     INTEGER NOT NULL DEFAULT 0, -- 0 = column-level value
  peak2_no    INTEGER NOT NULL DEFAULT 0, -- second peak of a pair metric, else 0
  value       REAL,                       -- NULL when LCQC gave NA
  value_text  TEXT,
  PRIMARY KEY (analysis_id, metric, peak_no, peak2_no)
) WITHOUT ROWID;)---",
  r"---(CREATE INDEX ix_result_metric ON analysis_result(metric, peak_no, analysis_id);)---",
  r"---(CREATE TABLE analysis_trace (             -- down-sampled chromatogram for fast overlays (derived; the .lcqc is the record)
  analysis_id  INTEGER PRIMARY KEY REFERENCES analysis(analysis_id),
  kind         TEXT NOT NULL,             -- corrected | raw
  n            INTEGER NOT NULL,
  trace_sha256 TEXT NOT NULL REFERENCES archive_file(sha256),   -- the trace file 'traces/<ab>/<sha>.trace' (2.1):
                                          -- 'LCQCTRC1', n (int32), then n float32 times and n float32 signals, little-endian
  signal_unit  TEXT
);)---",
  r"---(CREATE TABLE document (                   -- report PDFs, CoAs, trace reports now; certificates in Phase 3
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
);)---",
  r"---(CREATE INDEX ix_doc_analysis ON document(analysis_id);)---",
  r"---(CREATE INDEX ix_doc_column   ON document(column_id);)---",
  r"---(CREATE INDEX ix_doc_lot      ON document(lot_id);)---",
  r"---(CREATE UNIQUE INDEX ux_doc_number ON document(kind, number, revision) WHERE number IS NOT NULL;)---",
  r"---(CREATE TABLE document_link (              -- further subjects of a document (replicate analyses of a certificate, the
                                          -- columns of a lot CoA); the four FK columns of `document` are the primary subject
  document_id INTEGER NOT NULL REFERENCES document(document_id),
  entity      TEXT NOT NULL,              -- analysis | column | lot | product
  entity_id   INTEGER NOT NULL,
  role        TEXT NOT NULL DEFAULT 'subject',   -- subject | replicate | reference (Phase 3 adds roles as needed)
  PRIMARY KEY (document_id, entity, entity_id)
) WITHOUT ROWID;)---",
  r"---(CREATE INDEX ix_doclink_entity ON document_link(entity, entity_id);)---",
  # Analyses that count: not invalidated and not superseded by a valid re-processing.
  r"---(CREATE VIEW v_analysis_current AS
SELECT a.* FROM analysis a
 WHERE a.invalidated_at IS NULL
   AND NOT EXISTS (SELECT 1 FROM analysis b
                    WHERE b.reprocess_of = a.analysis_id AND b.invalidated_at IS NULL);)---",
  # The analysis that decides a column's status (1.3): among its current column tests that no current retest
  # repeats, the latest recorded in LCQC (saved_at, then analysis_id); imported legacy analyses only when the
  # column has nothing else, the latest by injection (else saved) time.
  r"---(CREATE VIEW v_column_latest AS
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
  FROM lc_column c;)---",
  r"---(CREATE TRIGGER event_no_update BEFORE UPDATE ON event
BEGIN SELECT RAISE(ABORT, 'lcqc:history_immutable: the history cannot be changed'); END;)---",
  r"---(CREATE TRIGGER event_no_delete BEFORE DELETE ON event
BEGIN SELECT RAISE(ABORT, 'lcqc:history_immutable: the history cannot be deleted'); END;)---",
  r"---(CREATE TRIGGER archive_file_no_update BEFORE UPDATE ON archive_file
BEGIN SELECT RAISE(ABORT, 'lcqc:archive_immutable: archived files cannot be changed'); END;)---",
  r"---(CREATE TRIGGER archive_file_no_delete BEFORE DELETE ON archive_file
BEGIN SELECT RAISE(ABORT, 'lcqc:archive_immutable: archived files cannot be deleted'); END;)---",
  r"---(CREATE TRIGGER analysis_no_delete BEFORE DELETE ON analysis
BEGIN SELECT RAISE(ABORT, 'lcqc:no_delete: analyses cannot be deleted; invalidate them'); END;)---",
  r"---(CREATE TRIGGER analysis_identity_frozen
BEFORE UPDATE OF uid, file_sha256, settings_sha256, saved_at, saved_by, lcqc_version, format_version, origin,
                 created_at, created_by ON analysis
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: the identity of a saved analysis cannot be changed'); END;)---",
  r"---(CREATE TRIGGER analysis_no_revalidate BEFORE UPDATE OF invalidated_at ON analysis
WHEN OLD.invalidated_at IS NOT NULL
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: an invalidation cannot be undone'); END;)---",
  r"---(CREATE TRIGGER analysis_result_no_update BEFORE UPDATE ON analysis_result
BEGIN SELECT RAISE(ABORT, 'lcqc:results_immutable: saved results cannot be changed'); END;)---",
  r"---(CREATE TRIGGER analysis_result_no_delete BEFORE DELETE ON analysis_result
BEGIN SELECT RAISE(ABORT, 'lcqc:results_immutable: saved results cannot be deleted'); END;)---",
  r"---(CREATE TRIGGER analysis_peak_no_update BEFORE UPDATE ON analysis_peak
BEGIN SELECT RAISE(ABORT, 'lcqc:results_immutable: saved results cannot be changed'); END;)---",
  r"---(CREATE TRIGGER analysis_peak_no_delete BEFORE DELETE ON analysis_peak
BEGIN SELECT RAISE(ABORT, 'lcqc:results_immutable: saved results cannot be deleted'); END;)---",
  r"---(CREATE TRIGGER analysis_raw_no_update BEFORE UPDATE ON analysis_raw_file
BEGIN SELECT RAISE(ABORT, 'lcqc:results_immutable: saved results cannot be changed'); END;)---",
  r"---(CREATE TRIGGER analysis_raw_no_delete BEFORE DELETE ON analysis_raw_file
BEGIN SELECT RAISE(ABORT, 'lcqc:results_immutable: saved results cannot be deleted'); END;)---",
  r"---(CREATE TRIGGER analysis_trace_no_update BEFORE UPDATE ON analysis_trace
BEGIN SELECT RAISE(ABORT, 'lcqc:results_immutable: saved results cannot be changed'); END;)---",
  r"---(CREATE TRIGGER analysis_trace_no_delete BEFORE DELETE ON analysis_trace
BEGIN SELECT RAISE(ABORT, 'lcqc:results_immutable: saved results cannot be deleted'); END;)---",
  r"---(CREATE TRIGGER document_identity_frozen
BEFORE UPDATE OF uid, kind, file_sha256, number, revision, issued_at, issued_by ON document
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: the identity of a document cannot be changed'); END;)---",
  r"---(CREATE TRIGGER document_no_delete BEFORE DELETE ON document
BEGIN SELECT RAISE(ABORT, 'lcqc:no_delete: documents cannot be deleted; void them'); END;)---",
  r"---(CREATE TRIGGER document_link_no_update BEFORE UPDATE ON document_link
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: document links cannot be changed'); END;)---",
  r"---(CREATE TRIGGER document_link_no_delete BEFORE DELETE ON document_link
BEGIN SELECT RAISE(ABORT, 'lcqc:no_delete: document links cannot be deleted; void the document'); END;)---",
  r"---(CREATE TRIGGER shipment_no_delete BEFORE DELETE ON shipment
BEGIN SELECT RAISE(ABORT, 'lcqc:no_delete: shipments cannot be deleted; undo them'); END;)---",
  r"---(CREATE TRIGGER shipment_identity_frozen
BEFORE UPDATE OF uid, column_id, order_ref, order_key, shipped_on, shipped_by, created_at, created_by ON shipment
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: a shipment cannot be changed; undo it and ship again'); END;)---",
  r"---(CREATE TRIGGER shipment_closed BEFORE UPDATE OF returned_on, undone_at ON shipment
WHEN OLD.returned_on IS NOT NULL OR OLD.undone_at IS NOT NULL
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: a returned or undone shipment cannot be changed'); END;)---",
  r"---(CREATE TRIGGER product_line_no_delete BEFORE DELETE ON product_line
BEGIN SELECT RAISE(ABORT, 'lcqc:no_delete: records are never deleted; retire them'); END;)---",
  r"---(CREATE TRIGGER product_no_delete BEFORE DELETE ON product
BEGIN SELECT RAISE(ABORT, 'lcqc:no_delete: records are never deleted; retire them'); END;)---",
  r"---(CREATE TRIGGER lot_no_delete BEFORE DELETE ON lot
BEGIN SELECT RAISE(ABORT, 'lcqc:no_delete: records are never deleted; close the lot'); END;)---",
  r"---(CREATE TRIGGER column_no_delete BEFORE DELETE ON lc_column
BEGIN SELECT RAISE(ABORT, 'lcqc:no_delete: records are never deleted; void or scrap the column'); END;)---",
  r"---(CREATE TRIGGER instrument_no_delete BEFORE DELETE ON instrument
BEGIN SELECT RAISE(ABORT, 'lcqc:no_delete: records are never deleted; retire them'); END;)---",
  r"---(CREATE TRIGGER test_mix_no_delete BEFORE DELETE ON test_mix
BEGIN SELECT RAISE(ABORT, 'lcqc:no_delete: records are never deleted; retire them'); END;)---",
  r"---(CREATE TRIGGER test_method_no_delete BEFORE DELETE ON test_method
BEGIN SELECT RAISE(ABORT, 'lcqc:no_delete: records are never deleted'); END;)---",
  r"---(CREATE TRIGGER method_version_no_delete BEFORE DELETE ON method_version
BEGIN SELECT RAISE(ABORT, 'lcqc:no_delete: method versions are never deleted; retire them'); END;)---",
  r"---(CREATE TRIGGER method_version_frozen BEFORE UPDATE ON method_version
WHEN OLD.status <> 'draft' AND (NEW.settings_json IS NOT OLD.settings_json OR NEW.settings_sha256 IS NOT OLD.settings_sha256
  OR NEW.conditions_json IS NOT OLD.conditions_json OR NEW.method_id IS NOT OLD.method_id OR NEW.version_no IS NOT OLD.version_no)
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: an approved or retired method version cannot be changed'); END;)---",
  r"---(CREATE TRIGGER column_status_ins BEFORE INSERT ON lc_column
WHEN NOT EXISTS (SELECT 1 FROM status_transition WHERE entity = 'column' AND from_status = '' AND to_status = NEW.status)
BEGIN SELECT RAISE(ABORT, 'lcqc:status_initial: status not allowed'); END;)---",
  r"---(CREATE TRIGGER column_status_upd BEFORE UPDATE OF status ON lc_column
WHEN OLD.status <> NEW.status AND NOT EXISTS (SELECT 1 FROM status_transition
      WHERE entity = 'column' AND from_status = OLD.status AND to_status = NEW.status)
BEGIN SELECT RAISE(ABORT, 'lcqc:status_change: status change not allowed'); END;)---",
  r"---(CREATE TRIGGER lot_status_ins BEFORE INSERT ON lot
WHEN NOT EXISTS (SELECT 1 FROM status_transition WHERE entity = 'lot' AND from_status = '' AND to_status = NEW.status)
BEGIN SELECT RAISE(ABORT, 'lcqc:status_initial: status not allowed'); END;)---",
  r"---(CREATE TRIGGER lot_status_upd BEFORE UPDATE OF status ON lot
WHEN OLD.status <> NEW.status AND NOT EXISTS (SELECT 1 FROM status_transition
      WHERE entity = 'lot' AND from_status = OLD.status AND to_status = NEW.status)
BEGIN SELECT RAISE(ABORT, 'lcqc:status_change: status change not allowed'); END;)---",
  r"---(CREATE TRIGGER method_version_status_ins BEFORE INSERT ON method_version
WHEN NOT EXISTS (SELECT 1 FROM status_transition WHERE entity = 'method_version' AND from_status = '' AND to_status = NEW.status)
BEGIN SELECT RAISE(ABORT, 'lcqc:status_initial: status not allowed'); END;)---",
  r"---(CREATE TRIGGER method_version_status_upd BEFORE UPDATE OF status ON method_version
WHEN OLD.status <> NEW.status AND NOT EXISTS (SELECT 1 FROM status_transition
      WHERE entity = 'method_version' AND from_status = OLD.status AND to_status = NEW.status)
BEGIN SELECT RAISE(ABORT, 'lcqc:status_change: status change not allowed'); END;)---",
  r"---(CREATE TRIGGER product_status_upd BEFORE UPDATE OF status ON product
WHEN OLD.status <> NEW.status AND NOT EXISTS (SELECT 1 FROM status_transition
      WHERE entity = 'record' AND from_status = OLD.status AND to_status = NEW.status)
BEGIN SELECT RAISE(ABORT, 'lcqc:status_change: status change not allowed'); END;)---",
  r"---(CREATE TRIGGER product_line_status_upd BEFORE UPDATE OF status ON product_line
WHEN OLD.status <> NEW.status AND NOT EXISTS (SELECT 1 FROM status_transition
      WHERE entity = 'record' AND from_status = OLD.status AND to_status = NEW.status)
BEGIN SELECT RAISE(ABORT, 'lcqc:status_change: status change not allowed'); END;)---",
  r"---(CREATE TRIGGER instrument_status_upd BEFORE UPDATE OF status ON instrument
WHEN OLD.status <> NEW.status AND NOT EXISTS (SELECT 1 FROM status_transition
      WHERE entity = 'record' AND from_status = OLD.status AND to_status = NEW.status)
BEGIN SELECT RAISE(ABORT, 'lcqc:status_change: status change not allowed'); END;)---",
  r"---(CREATE TRIGGER test_mix_status_upd BEFORE UPDATE OF status ON test_mix
WHEN OLD.status <> NEW.status AND NOT EXISTS (SELECT 1 FROM status_transition
      WHERE entity = 'record' AND from_status = OLD.status AND to_status = NEW.status)
BEGIN SELECT RAISE(ABORT, 'lcqc:status_change: status change not allowed'); END;)---",
  r"---(INSERT INTO status_transition (entity, from_status, to_status, mode, needs_reason) VALUES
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
 ('column','returned','packed','repack',1);)---"
)

#The list of migrations, in version order. Tests inject their own list into .lcqc_db_migrate().
.lcqc_db_migrations <- list(
  list(version = 1L, name = "0001_init", min_reader = 1L, sql = .lcqc_db_sql_0001, r = NULL)
)

#Apply every migration newer than the database's user_version, inside the CALLER's transaction
#(lcqc_db_create() and lcqc_db_upgrade() hold BEGIN EXCLUSIVE around it, so an error leaves the file unchanged).
#Per step: run the statements, then the optional R backfill r(con), insert the schema_version row, set
#PRAGMA user_version and raise meta.min_reader_schema to the step's min_reader. No event is written here: the caller
#logs one ('database', 'create' or 'migrate'). Returns data.frame(version, name) of the steps applied, invisibly.
.lcqc_db_migrate <- function(con, migrations = .lcqc_db_migrations, actor = lcqc_db_actor(), backup_file = NULL) {
  vers <- vapply(migrations, function(m) as.integer(m$version), integer(1))
  if (anyDuplicated(vers) || is.unsorted(vers) || any(is.na(vers) | vers < 1L)) {
    stop("Migrations must have unique, increasing versions starting at 1.", call. = FALSE)
  }
  current <- as.integer(DBI::dbGetQuery(con, "SELECT user_version AS v FROM pragma_user_version")$v)
  todo <- migrations[vers > current]
  applied <- data.frame(version = integer(), name = character(), stringsAsFactors = FALSE)
  for (m in todo) {
    for (s in m$sql) DBI::dbExecute(con, s)
    if (is.function(m$r)) m$r(con)
    DBI::dbExecute(con, "INSERT INTO schema_version (version, name, applied_at, applied_by, computer, lcqc_version,
                         backup_file) VALUES (?, ?, ?, ?, ?, ?, ?)",
                   params = list(as.integer(m$version), as.character(m$name), lcqc_now_utc(),
                                 .lcqc_chr(actor$login), .lcqc_chr(actor$computer),
                                 .lcqc_chr(actor$lcqc_version %||% .lcqc_version()), .lcqc_chr(backup_file)))
    DBI::dbExecute(con, sprintf("PRAGMA user_version = %d", as.integer(m$version)))
    mr <- DBI::dbGetQuery(con, "SELECT value FROM meta WHERE key = 'min_reader_schema'")$value
    mr <- max(c(suppressWarnings(as.integer(mr)), as.integer(m$min_reader %||% 1L)), na.rm = TRUE)
    DBI::dbExecute(con, "INSERT INTO meta (key, value) VALUES ('min_reader_schema', ?)
                         ON CONFLICT(key) DO UPDATE SET value = excluded.value", params = list(as.character(mr)))
    applied[nrow(applied) + 1L, ] <- list(as.integer(m$version), as.character(m$name))
  }
  invisible(applied)
}

#' @title Upgrade an LCQC database to the schema of this LCQC
#'
#' @description Applies the database migrations this version of LCQC has and the database has not, after a snapshot.
#' A database that needs an upgrade opens read-only (reason \code{"upgrade"}) until it is upgraded.
#'
#' @param db An open database (\code{\link{lcqc_db_open}}) with \code{readonly_reason = "upgrade"} (or writable).
#' @param migrations The migrations to apply (default: those of this LCQC; tests give their own list).
#'
#' @return The database opened again after the upgrade (an \code{lcqc_db} object), with the attribute
#' \code{applied}: a \code{data.frame} of the steps applied (\code{version}, \code{name}); zero rows when another
#' computer upgraded the database first.
#'
#' @details The steps: a snapshot (see \code{\link{lcqc_db_backup}}) to
#' \code{lcqc-backups/before-schema-<version>-<UTC time>.sqlite}, which must pass SQLite's integrity check; then, in
#' one exclusive transaction, the schema version is read again (another computer may have upgraded meanwhile), each
#' step is applied, \code{schema_version}, \code{PRAGMA user_version} and \code{meta.min_reader_schema} are updated
#' and the event \code{database}/\code{migrate} is written. Any error rolls everything back: the database is unchanged
#' and the snapshot stays. Computers with an older LCQC then open the database read-only; a computer whose session was
#' opened before the upgrade gets \code{lcqc_db_newer} at its next write.
#'
#' Refused with \code{lcqc_db_readonly} when the database cannot be written from this computer or is open read-only
#' for another reason.
#'
#' @seealso \code{\link{lcqc_db_open}}, \code{\link{lcqc_db_status}}
#' @export
lcqc_db_upgrade <- function(db, migrations = .lcqc_db_migrations) {
  .lcqc_need_db()
  .lcqc_check_db(db)
  if (!isTRUE(db$rw) || (isTRUE(db$readonly) && !identical(db$readonly_reason, "upgrade"))) {
    .lcqc_db_abort_readonly(db)
  }
  target <- max(vapply(migrations, function(m) as.integer(m$version), integer(1)))
  st <- lcqc_db_status(db$path)
  if (!identical(st$db_uid, db$uid)) {
    .lcqc_abort("lcqc_db_different", "The file is no longer the database that was opened.", path = db$path)
  }
  none <- data.frame(version = integer(), name = character(), stringsAsFactors = FALSE)
  reopen <- function(applied) {
    out <- lcqc_db_open(db$path, actor = db$actor)
    attr(out, "applied") <- applied
    out
  }
  if (isTRUE(st$schema >= target)) return(reopen(none))
  dir.create(db$backups, recursive = TRUE, showWarnings = FALSE)
  bname <- sprintf("before-schema-%d-%s.sqlite", target, .lcqc_stamp())
  snap <- .lcqc_db_snapshot(db, file.path(db$backups, bname), quiet_s = 0)
  rel <- if (startsWith(snap$file, paste0(db$dir, "/"))) substring(snap$file, nchar(db$dir) + 2L) else snap$file
  con <- .lcqc_db_connect_path(db$path, rw = TRUE)
  on.exit(try(DBI::dbDisconnect(con), silent = TRUE), add = TRUE)
  in_tx <- FALSE
  res <- tryCatch({
    DBI::dbExecute(con, "BEGIN EXCLUSIVE")
    in_tx <- TRUE
    id <- DBI::dbGetQuery(con, "SELECT (SELECT user_version FROM pragma_user_version) AS uv,
                                       (SELECT value FROM meta WHERE key = 'moved_to') AS mv,
                                       (SELECT value FROM meta WHERE key = 'db_uid') AS uid")
    if (!is.na(id$mv) && nzchar(id$mv)) {
      .lcqc_abort("lcqc_db_moved", paste0("The database was moved to ", id$mv, "."), path = db$path, moved_to = id$mv)
    }
    if (!identical(id$uid, db$uid)) .lcqc_abort("lcqc_db_different", "The file is no longer the database that was opened.",
                                               path = db$path)
    from <- as.integer(id$uv)
    if (from >= target) {
      DBI::dbExecute(con, "ROLLBACK")
      in_tx <- FALSE
      none
    } else {
      applied <- .lcqc_db_migrate(con, migrations, actor = db$actor, backup_file = rel)
      ctx <- .lcqc_db_ctx(con, db, reason = "upgrade")
      .lcqc_db_log(con, ctx, "database", NULL, "migrate",
                   detail = list(from = from, to = target, steps = applied$name, backup_file = rel,
                                 backup_sha256 = snap$sha256))
      DBI::dbExecute(con, "UPDATE meta SET value = CAST(value AS INTEGER) + 1 WHERE key = 'change_seq'")
      DBI::dbExecute(con, "COMMIT")
      in_tx <- FALSE
      applied
    }
  }, error = function(e) {
    if (in_tx) try(DBI::dbExecute(con, "ROLLBACK"), silent = TRUE)
    .lcqc_db_map_error(e, write = TRUE)
  })
  if (inherits(res, "condition")) stop(res)
  DBI::dbDisconnect(con)
  on.exit()
  reopen(res)
}
