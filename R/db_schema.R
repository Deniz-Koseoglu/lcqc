#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#DATABASE SCHEMA: migrations of the LCQC column, lot and analysis database (Phase 2, Phase 3)
#Migration 1 ('0001_init') is the DDL of section 1.2 of design/phase2_database_spec.md, statement for statement
#(one statement per element, so trigger bodies are never split), including the seed rows of status_transition.
#Migration 2 ('0002_certificates') is the DDL of section 1.2 of design/phase3_certificates_spec.md, the same way.
#Migration 3 ('0003_instrument_dispersion', LCQC 1.5.0) adds the instrument's extra-column volume and variance.
#Migrations are additive (new tables, nullable or defaulted columns, indexes, seed rows, re-created triggers);
#a rebuild raises min_reader. Each migration: list(version, name, min_reader, sql = c(...), r = NULL | function(con)).
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#The schema version this LCQC writes and reads (PRAGMA user_version = MAX(schema_version.version)).
LCQC_DB_SCHEMA <- 3L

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

#Migration 2 ('0002_certificates', Phase 3): the DDL of section 1.2 of design/phase3_certificates_spec.md, statement
#for statement (the SQL between its '0002 begin' and '0002 end' markers, in order): signatories, certificate templates,
#lot specifications and new register columns; named peaks and specifications of method versions; batches, replicate
#groups, evaluations and the new analysis columns; identification and specification results; certificates, requests
#and numbering; the re-created and new triggers; the seed rows. Additive only, so min_reader stays 1 (LCQC 1.3.0
#opens an upgraded database read-only and its full check skips the record hashes it cannot verify, WP0).
.lcqc_db_sql_0002 <- c(
  r"---(CREATE TABLE signatory (                   -- Windows logins that may approve certificates, deviations and concessions (5.5)
  login        TEXT PRIMARY KEY COLLATE NOCASE CHECK (length(trim(login)) > 0),
  display_name TEXT NOT NULL CHECK (length(trim(display_name)) > 0),   -- printed as the approver; never typed at approval
  title        TEXT,                       -- e.g. 'QC Manager', printed under the name
  title_ru     TEXT,
  title_tr     TEXT,
  status       TEXT NOT NULL DEFAULT 'active',   -- active | retired
  created_at TEXT NOT NULL, created_by TEXT NOT NULL, updated_at TEXT, updated_by TEXT,
  row_version  INTEGER NOT NULL DEFAULT 1
) WITHOUT ROWID;)---",
  r"---(CREATE TABLE cert_template (               -- a certificate template; its versions hold the layout (5.3)
  template_id INTEGER PRIMARY KEY,
  uid         TEXT NOT NULL UNIQUE DEFAULT (lower(hex(randomblob(16)))),
  name        TEXT NOT NULL COLLATE NOCASE UNIQUE CHECK (length(trim(name)) > 0),
  kind        TEXT NOT NULL DEFAULT 'column',   -- column | lot
  status      TEXT NOT NULL DEFAULT 'active',   -- active | retired
  notes       TEXT,
  created_at TEXT NOT NULL, created_by TEXT NOT NULL, updated_at TEXT, updated_by TEXT,
  row_version INTEGER NOT NULL DEFAULT 1
);)---",
  r"---(CREATE TABLE cert_template_version (       -- draft -> approved -> retired, as method_version; approved = frozen (5.3)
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
);)---",
  r"---(CREATE UNIQUE INDEX ux_tversion_approved ON cert_template_version(template_id) WHERE status = 'approved';)---",
  r"---(CREATE TABLE lot_spec_version (            -- lot release specification of a product line (5.2); frozen once approved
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
);)---",
  r"---(CREATE UNIQUE INDEX ux_lspec_approved ON lot_spec_version(line_id) WHERE status = 'approved';)---",
  r"---(ALTER TABLE product_line ADD COLUMN cert_template_id INTEGER REFERENCES cert_template(template_id);)---",
  r"---(ALTER TABLE product_line ADD COLUMN lot_template_id INTEGER REFERENCES cert_template(template_id);)---",
  # printed on certificates
  r"---(ALTER TABLE product ADD COLUMN storage_solvent TEXT;)---",
  # USP L-designation of the phase, e.g. 'L1'
  r"---(ALTER TABLE product ADD COLUMN usp_class TEXT;)---",
  r"---(ALTER TABLE instrument ADD COLUMN qualified_until TEXT CHECK (qualified_until IS NULL OR qualified_until GLOB '[0-9][0-9][0-9][0-9]-[0-1][0-9]-[0-3][0-9]');)---",
  # OQ/PQ report number, printed
  r"---(ALTER TABLE instrument ADD COLUMN qualification_ref TEXT;)---",
  r"---(CREATE TABLE lot_property_history (        -- every replaced or removed lot_property row (a lot attribute a template may print), written by trigger (5.9)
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
);)---",
  r"---(CREATE INDEX ix_lot_property_history ON lot_property_history(lot_id, changed_at);)---",
  # NULL: the line's
  r"---(ALTER TABLE method_version ADD COLUMN cert_template_id INTEGER REFERENCES cert_template(template_id);)---",
  # steps the engine runs (2.1); NULL: derived
  r"---(ALTER TABLE method_version ADD COLUMN steps TEXT;)---",
  # Tf | As (codes of lcqc_spec_metrics()); NULL: no asymmetry column
  r"---(ALTER TABLE method_version ADD COLUMN asym_metric TEXT;)---",
  # N_USP | N_TAN | N_EP | N_AH | N_S5 | N_EMG; NULL: none
  r"---(ALTER TABLE method_version ADD COLUMN plate_metric TEXT;)---",
  # column | m | both
  r"---(ALTER TABLE method_version ADD COLUMN plates_per TEXT NOT NULL DEFAULT 'column';)---",
  # Rs_USP | Rs_TAN | ...; NULL: none
  r"---(ALTER TABLE method_version ADD COLUMN res_metric TEXT;)---",
  r"---(ALTER TABLE method_version ADD COLUMN replicates INTEGER NOT NULL DEFAULT 1 CHECK (replicates BETWEEN 1 AND 20);)---",
  # mean | each
  r"---(ALTER TABLE method_version ADD COLUMN replicate_stat TEXT NOT NULL DEFAULT 'mean';)---",
  # frozen basis of rt_dev_ref (2.3)
  r"---(ALTER TABLE method_version ADD COLUMN reference_analysis_id INTEGER REFERENCES analysis(analysis_id);)---",
  # 2.2; NULL: 0.5
  r"---(ALTER TABLE method_version ADD COLUMN unassigned_max_pct REAL CHECK (unassigned_max_pct IS NULL OR unassigned_max_pct >= 0);)---",
  r"---(CREATE TABLE method_peak (                 -- the named peak table of a method version (2.2); frozen with the version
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
);)---",
  r"---(CREATE UNIQUE INDEX ux_method_peak_void ON method_peak(version_id) WHERE role = 'void';)---",
  r"---(CREATE UNIQUE INDEX ux_method_peak_ref  ON method_peak(version_id) WHERE role = 'reference';)---",
  r"---(CREATE INDEX ix_method_peak_lineage ON method_peak(lineage_uid);)---",
  r"---(CREATE TABLE method_spec (                 -- specifications of a method version (2.3); frozen with the version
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
  -- a release spec needs a limit; an info spec may have none (a test-mix parameter: value stored, no pass or fail)
  CHECK (lower IS NOT NULL OR upper IS NOT NULL OR limit_rule <> 'fixed' OR severity = 'info'),
  CHECK (lower IS NULL OR upper IS NULL OR lower <= upper),
  CHECK (limit_rule <> 'rsdmax' OR rule_b IS NOT NULL),
  CHECK (limit_rule <> 'jp_reduced' OR upper IS NOT NULL),
  CHECK (limit_rule = 'fixed' OR (scope = 'replicate' AND metric IN ('rsd_area', 'rsd_height') AND decimals = 2)),
  CHECK (scope NOT IN ('peak', 'replicate') OR (peak_id IS NOT NULL AND peak2_id IS NULL)),
  CHECK (scope <> 'pair' OR (peak_id IS NOT NULL AND peak2_id IS NOT NULL AND peak_id <> peak2_id)),
  CHECK (scope <> 'column' OR (peak_id IS NULL AND peak2_id IS NULL))
);)---",
  r"---(CREATE INDEX ix_method_spec_version ON method_spec(version_id, seq);)---",
  r"---(CREATE TABLE batch_run (                   -- one saved batch (4.4); shown as B-000012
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
);)---",
  r"---(CREATE INDEX ix_batch_lot     ON batch_run(lot_id, started_at);)---",
  r"---(CREATE INDEX ix_batch_version ON batch_run(method_version_id);)---",
  r"---(CREATE TABLE replicate_group (             -- injections of one column evaluated together (2.4); shown as G-000034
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
);)---",
  r"---(CREATE INDEX ix_group_column ON replicate_group(column_id);)---",
  r"---(CREATE TABLE evaluation (                  -- one evaluation of an analysis or a group against a method version (2.3)
  eval_id      INTEGER PRIMARY KEY,
  uid          TEXT NOT NULL UNIQUE DEFAULT (lower(hex(randomblob(16)))),
  analysis_id  INTEGER REFERENCES analysis(analysis_id),
  group_id     INTEGER REFERENCES replicate_group(group_id),
  eval_no      INTEGER NOT NULL CHECK (eval_no >= 1),   -- 1, 2, ... per analysis or group; the highest is current
  version_id   INTEGER NOT NULL REFERENCES method_version(version_id),
  cause        TEXT NOT NULL,             -- record | evaluate | amend | resolve | group | acknowledge | one_off
  spec_json    TEXT,                      -- one-off specification (2.3, Q11): the complete set applied, canonical JSON;
                                          -- NULL: the version's own specifications
  run_values   TEXT,                      -- JSON of the per-run values used, e.g. {"bp": 165, "bp_unit": "bar"}
  ident_choice TEXT,                      -- JSON {method peak uid: peak_no} chosen by hand (cause 'resolve')
  flags        TEXT,                      -- JSON array of flag codes (4.3)
  acks         TEXT,                      -- JSON {flag: reason} acknowledged when saved
  flag_detail  TEXT,                      -- JSON object keyed by flag: what a flag needs shown (PE4: peak_edit with the
                                          -- automatic verdict of the unedited analysis, peaks_excluded); NULL: none
  reason       TEXT,                      -- required for evaluate (when a verdict exists), amend, resolve and one_off
  auto_verdict TEXT NOT NULL,             -- pass | fail | incomplete
  results_sha256 TEXT NOT NULL CHECK (length(results_sha256) = 64),   -- identification + spec rows, canonical (1.5)
  evaluated_at TEXT NOT NULL,
  evaluated_by TEXT NOT NULL,
  lcqc_version TEXT NOT NULL,
  CHECK ((analysis_id IS NULL) <> (group_id IS NULL)),
  CHECK (flag_detail IS NULL OR (json_valid(flag_detail) AND json_type(flag_detail) = 'object')),
  CHECK (spec_json IS NULL OR (json_valid(spec_json) AND json_type(spec_json) = 'array'
                               AND json_array_length(spec_json) > 0)),
  UNIQUE (analysis_id, eval_no),
  UNIQUE (group_id, eval_no)
);)---",
  r"---(ALTER TABLE analysis ADD COLUMN batch_id INTEGER REFERENCES batch_run(batch_id);)---",
  r"---(ALTER TABLE analysis ADD COLUMN group_id INTEGER REFERENCES replicate_group(group_id);)---",
  r"---(ALTER TABLE analysis ADD COLUMN injection_no INTEGER CHECK (injection_no IS NULL OR injection_no >= 1);)---",
  # the current evaluation; NULL: none
  r"---(ALTER TABLE analysis ADD COLUMN eval_id INTEGER REFERENCES evaluation(eval_id);)---",
  # of the current evaluation: pass | fail | incomplete
  r"---(ALTER TABLE analysis ADD COLUMN auto_verdict TEXT;)---",
  # auto | manual | override | group (NULL before 1.4.0)
  r"---(ALTER TABLE analysis ADD COLUMN verdict_source TEXT;)---",
  # code of retest_reason (2.4); required with retest_of from 1.4.0
  r"---(ALTER TABLE analysis ADD COLUMN retest_reason TEXT;)---",
  # 1.5
  r"---(ALTER TABLE analysis ADD COLUMN manifest_version INTEGER NOT NULL DEFAULT 1;)---",
  # PE4 (peak editor spec 6.2): peaks edited by hand (lcqc_peak_edit_summary()$n_peaks) and peaks excluded by hand;
  # NULL = recorded before LCQC 1.4.0, 0 = none
  r"---(ALTER TABLE analysis ADD COLUMN n_peaks_edited INTEGER CHECK (n_peaks_edited IS NULL OR n_peaks_edited >= 0);)---",
  r"---(ALTER TABLE analysis ADD COLUMN n_peaks_excluded INTEGER CHECK (n_peaks_excluded IS NULL OR n_peaks_excluded >= 0);)---",
  # SHA-256 of the canonical JSON of the computing columns of the edit log; NULL without edits
  r"---(ALTER TABLE analysis ADD COLUMN peak_edits_sha256 TEXT CHECK (peak_edits_sha256 IS NULL OR length(peak_edits_sha256) = 64);)---",
  r"---(CREATE INDEX ix_analysis_batch ON analysis(batch_id) WHERE batch_id IS NOT NULL;)---",
  r"---(CREATE INDEX ix_analysis_group ON analysis(group_id) WHERE group_id IS NOT NULL;)---",
  r"---(CREATE TABLE batch_item (                  -- every file of a saved batch, excluded and failed ones included (4.5)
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
) WITHOUT ROWID;)---",
  r"---(CREATE INDEX ix_batch_item_analysis ON batch_item(analysis_id) WHERE analysis_id IS NOT NULL;)---",
  r"---(CREATE INDEX ix_batch_item_raw      ON batch_item(raw_sha256);)---",
  r"---(CREATE TABLE analysis_ident (              -- which detected peak each method peak was given (2.2)
  eval_id      INTEGER NOT NULL REFERENCES evaluation(eval_id),
  peak_id      INTEGER NOT NULL REFERENCES method_peak(peak_id),
  peak_no      INTEGER,                    -- NULL: not found
  n_candidates INTEGER NOT NULL CHECK (n_candidates >= 0),
  flag         TEXT,                       -- NULL | missing | optional_absent | ambiguous | contested | anchor_missing | resolved
  PRIMARY KEY (eval_id, peak_id)
) WITHOUT ROWID;)---",
  r"---(CREATE TABLE analysis_spec_result (        -- one row per specification of an analysis evaluation (2.3)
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
) WITHOUT ROWID;)---",
  r"---(CREATE TABLE replicate_spec_result (       -- the specifications of a group evaluation (2.4); same columns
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
) WITHOUT ROWID;)---",
  r"---(CREATE VIEW v_analysis_peak_named AS        -- named peaks of the current evaluation (2.2); peak_name stays the vendor's
SELECT a.analysis_id, a.column_id, e.eval_id, e.version_id, mp.peak_id, mp.lineage_uid, mp.seq, mp.name, mp.role,
       i.peak_no, i.flag, p.rt, p.height, p.area, p.area_pct
  FROM analysis a
  JOIN evaluation e     ON e.eval_id = a.eval_id
  JOIN analysis_ident i ON i.eval_id = e.eval_id
  JOIN method_peak mp   ON mp.peak_id = i.peak_id
  LEFT JOIN analysis_peak p ON p.analysis_id = a.analysis_id AND p.peak_no = i.peak_no;)---",
  r"---(CREATE TABLE cert_number (                 -- every number ever handed out; a gap is always explained (5.4)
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
) WITHOUT ROWID;)---",
  r"---(CREATE TABLE cert_request (                -- a certificate asked for and waiting for approval (5.5)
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
);)---",
  r"---(CREATE UNIQUE INDEX ux_request_column ON cert_request(column_id) WHERE status = 'pending' AND column_id IS NOT NULL;)---",
  r"---(CREATE UNIQUE INDEX ux_request_lot    ON cert_request(lot_id)    WHERE status = 'pending' AND lot_id IS NOT NULL;)---",
  r"---(CREATE UNIQUE INDEX ux_request_number ON cert_request(kind, number, revision);)---",
  r"---(CREATE TABLE certificate (                 -- the certificate part of a document of kind *_certificate (5.6)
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
);)---",
  r"---(CREATE TABLE certificate_test (            -- the tests a certificate rests on; 1.4.0 writes one row (5.6, 11)
  document_id       INTEGER NOT NULL REFERENCES document(document_id),
  seq               INTEGER NOT NULL CHECK (seq >= 1),
  method_version_id INTEGER NOT NULL REFERENCES method_version(version_id),
  analysis_id       INTEGER REFERENCES analysis(analysis_id),
  group_id          INTEGER REFERENCES replicate_group(group_id),
  eval_id           INTEGER NOT NULL REFERENCES evaluation(eval_id),
  PRIMARY KEY (document_id, seq),
  CHECK ((analysis_id IS NULL) <> (group_id IS NULL))
) WITHOUT ROWID;)---",
  r"---(CREATE TABLE certificate_file (            -- one PDF per language rendition of the same number and revision (5.6)
  document_id INTEGER NOT NULL REFERENCES document(document_id),
  lang        TEXT NOT NULL,               -- en | ru | tr | en+ru | en+tr | ru+en | tr+en
  sha256      TEXT NOT NULL UNIQUE REFERENCES archive_file(sha256),
  created_at  TEXT NOT NULL,
  created_by  TEXT NOT NULL,
  PRIMARY KEY (document_id, lang)
) WITHOUT ROWID;)---",
  r"---(CREATE UNIQUE INDEX ux_doc_column_cert ON document(column_id) WHERE kind = 'column_certificate' AND status = 'issued';)---",
  r"---(CREATE UNIQUE INDEX ux_doc_lot_cert    ON document(lot_id)    WHERE kind = 'lot_certificate'    AND status = 'issued';)---",
  r"---(CREATE INDEX ix_doc_number ON document(number) WHERE number IS NOT NULL;)---",
  r"---(CREATE VIEW v_certificate_basis AS          -- 5.9: an issued certificate whose basis changed has changed > 0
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
       ELSE 0 END AS n_properties_changed,
       (SELECT COUNT(*) FROM certificate_test t
          LEFT JOIN analysis a ON a.analysis_id = t.analysis_id
          LEFT JOIN replicate_group g ON g.group_id = t.group_id
         WHERE t.document_id = d.document_id
           AND t.eval_id IS NOT (CASE WHEN t.group_id IS NOT NULL THEN g.eval_id ELSE a.eval_id END))
         AS n_evaluations_changed
  FROM document d
 WHERE d.kind IN ('column_certificate', 'lot_certificate') AND d.status = 'issued';)---",
  r"---(DROP TRIGGER method_version_frozen;)---",
  r"---(CREATE TRIGGER method_version_frozen BEFORE UPDATE ON method_version
WHEN OLD.status <> 'draft' AND (NEW.settings_json IS NOT OLD.settings_json OR NEW.settings_sha256 IS NOT OLD.settings_sha256
  OR NEW.conditions_json IS NOT OLD.conditions_json OR NEW.method_id IS NOT OLD.method_id OR NEW.version_no IS NOT OLD.version_no
  OR NEW.cert_template_id IS NOT OLD.cert_template_id OR NEW.steps IS NOT OLD.steps OR NEW.asym_metric IS NOT OLD.asym_metric
  OR NEW.plate_metric IS NOT OLD.plate_metric OR NEW.plates_per IS NOT OLD.plates_per OR NEW.res_metric IS NOT OLD.res_metric
  OR NEW.replicates IS NOT OLD.replicates OR NEW.replicate_stat IS NOT OLD.replicate_stat
  OR NEW.reference_analysis_id IS NOT OLD.reference_analysis_id OR NEW.unassigned_max_pct IS NOT OLD.unassigned_max_pct)
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: an approved or retired method version cannot be changed'); END;)---",
  r"---(DROP TRIGGER analysis_identity_frozen;)---",
  r"---(CREATE TRIGGER analysis_identity_frozen
BEFORE UPDATE OF uid, file_sha256, settings_sha256, saved_at, saved_by, lcqc_version, format_version, origin,
                 created_at, created_by, batch_id, n_peaks_edited, n_peaks_excluded, peak_edits_sha256 ON analysis
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: the identity of a saved analysis cannot be changed'); END;)---",
  r"---(CREATE TRIGGER analysis_manifest_forward BEFORE UPDATE OF manifest_version ON analysis
WHEN NEW.manifest_version < OLD.manifest_version
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: the manifest version of an analysis only goes forward'); END;)---",
  r"---(CREATE TRIGGER analysis_group_move BEFORE UPDATE OF group_id ON analysis
WHEN OLD.group_id IS NOT NULL AND NEW.group_id IS NOT OLD.group_id
 AND (SELECT invalidated_at FROM replicate_group WHERE group_id = OLD.group_id) IS NULL
BEGIN SELECT RAISE(ABORT, 'lcqc:grouped: an analysis leaves a replicate group only when the group is invalidated'); END;)---",
  r"---(CREATE TRIGGER analysis_eval_forward BEFORE UPDATE OF eval_id ON analysis
WHEN NEW.eval_id IS NULL OR (SELECT analysis_id FROM evaluation WHERE eval_id = NEW.eval_id) IS NOT NEW.analysis_id
  OR (OLD.eval_id IS NOT NULL AND (SELECT eval_no FROM evaluation WHERE eval_id = NEW.eval_id)
                                  <= (SELECT eval_no FROM evaluation WHERE eval_id = OLD.eval_id))
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: the current evaluation only moves to a newer evaluation of the same analysis'); END;)---",
  r"---(CREATE TRIGGER group_eval_forward BEFORE UPDATE OF eval_id ON replicate_group
WHEN NEW.eval_id IS NULL OR (SELECT group_id FROM evaluation WHERE eval_id = NEW.eval_id) IS NOT NEW.group_id
  OR (OLD.eval_id IS NOT NULL AND (SELECT eval_no FROM evaluation WHERE eval_id = NEW.eval_id)
                                  <= (SELECT eval_no FROM evaluation WHERE eval_id = OLD.eval_id))
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: the current evaluation only moves to a newer evaluation of the same group'); END;)---",
  r"---(CREATE TRIGGER method_peak_frozen_ins BEFORE INSERT ON method_peak
WHEN (SELECT status FROM method_version WHERE version_id = NEW.version_id) IS NOT 'draft'
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: the peaks of an approved or retired method version cannot be changed'); END;)---",
  r"---(CREATE TRIGGER method_peak_frozen_upd BEFORE UPDATE ON method_peak
WHEN (SELECT status FROM method_version WHERE version_id = OLD.version_id) IS NOT 'draft'
  OR NEW.version_id IS NOT OLD.version_id OR NEW.uid IS NOT OLD.uid OR NEW.lineage_uid IS NOT OLD.lineage_uid
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: the peaks of an approved or retired method version cannot be changed'); END;)---",
  r"---(CREATE TRIGGER method_peak_frozen_del BEFORE DELETE ON method_peak
WHEN (SELECT status FROM method_version WHERE version_id = OLD.version_id) IS NOT 'draft'
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: the peaks of an approved or retired method version cannot be changed'); END;)---",
  r"---(CREATE TRIGGER method_peak_anchor BEFORE INSERT ON method_peak
WHEN NEW.anchor_id IS NOT NULL AND (SELECT version_id FROM method_peak WHERE peak_id = NEW.anchor_id) IS NOT NEW.version_id
BEGIN SELECT RAISE(ABORT, 'lcqc:spec_peak: the anchor must be a peak of the same method version'); END;)---",
  r"---(CREATE TRIGGER method_peak_anchor_upd BEFORE UPDATE OF anchor_id ON method_peak
WHEN NEW.anchor_id IS NOT NULL AND (SELECT version_id FROM method_peak WHERE peak_id = NEW.anchor_id) IS NOT NEW.version_id
BEGIN SELECT RAISE(ABORT, 'lcqc:spec_peak: the anchor must be a peak of the same method version'); END;)---",
  r"---(CREATE TRIGGER method_spec_frozen_ins BEFORE INSERT ON method_spec
WHEN (SELECT status FROM method_version WHERE version_id = NEW.version_id) IS NOT 'draft'
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: the specifications of an approved or retired method version cannot be changed'); END;)---",
  r"---(CREATE TRIGGER method_spec_frozen_upd BEFORE UPDATE ON method_spec
WHEN (SELECT status FROM method_version WHERE version_id = OLD.version_id) IS NOT 'draft' OR NEW.version_id IS NOT OLD.version_id
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: the specifications of an approved or retired method version cannot be changed'); END;)---",
  r"---(CREATE TRIGGER method_spec_frozen_del BEFORE DELETE ON method_spec
WHEN (SELECT status FROM method_version WHERE version_id = OLD.version_id) IS NOT 'draft'
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: the specifications of an approved or retired method version cannot be changed'); END;)---",
  r"---(CREATE TRIGGER method_spec_peaks BEFORE INSERT ON method_spec
WHEN (NEW.peak_id IS NOT NULL AND (SELECT version_id FROM method_peak WHERE peak_id = NEW.peak_id) IS NOT NEW.version_id)
  OR (NEW.peak2_id IS NOT NULL AND (SELECT version_id FROM method_peak WHERE peak_id = NEW.peak2_id) IS NOT NEW.version_id)
BEGIN SELECT RAISE(ABORT, 'lcqc:spec_peak: a specification must name peaks of its own method version'); END;)---",
  r"---(CREATE TRIGGER method_spec_peaks_upd BEFORE UPDATE OF peak_id, peak2_id ON method_spec
WHEN (NEW.peak_id IS NOT NULL AND (SELECT version_id FROM method_peak WHERE peak_id = NEW.peak_id) IS NOT NEW.version_id)
  OR (NEW.peak2_id IS NOT NULL AND (SELECT version_id FROM method_peak WHERE peak_id = NEW.peak2_id) IS NOT NEW.version_id)
BEGIN SELECT RAISE(ABORT, 'lcqc:spec_peak: a specification must name peaks of its own method version'); END;)---",
  r"---(CREATE TRIGGER tversion_frozen BEFORE UPDATE ON cert_template_version
WHEN OLD.status <> 'draft' AND (NEW.layout_json IS NOT OLD.layout_json OR NEW.logo_sha256 IS NOT OLD.logo_sha256
  OR NEW.template_id IS NOT OLD.template_id OR NEW.version_no IS NOT OLD.version_no)
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: an approved or retired template version cannot be changed'); END;)---",
  r"---(CREATE TRIGGER tversion_status_ins BEFORE INSERT ON cert_template_version
WHEN NOT EXISTS (SELECT 1 FROM status_transition WHERE entity = 'template_version' AND from_status = '' AND to_status = NEW.status)
BEGIN SELECT RAISE(ABORT, 'lcqc:status_initial: status not allowed'); END;)---",
  r"---(CREATE TRIGGER tversion_status_upd BEFORE UPDATE OF status ON cert_template_version
WHEN OLD.status <> NEW.status AND NOT EXISTS (SELECT 1 FROM status_transition
      WHERE entity = 'template_version' AND from_status = OLD.status AND to_status = NEW.status)
BEGIN SELECT RAISE(ABORT, 'lcqc:status_change: status change not allowed'); END;)---",
  r"---(CREATE TRIGGER tversion_no_delete BEFORE DELETE ON cert_template_version
BEGIN SELECT RAISE(ABORT, 'lcqc:no_delete: records are never deleted; retire them'); END;)---",
  r"---(CREATE TRIGGER lspec_frozen BEFORE UPDATE ON lot_spec_version
WHEN OLD.status <> 'draft' AND (NEW.items_json IS NOT OLD.items_json OR NEW.line_id IS NOT OLD.line_id
  OR NEW.version_no IS NOT OLD.version_no OR NEW.method_id IS NOT OLD.method_id
  OR NEW.equivalent_versions IS NOT OLD.equivalent_versions OR NEW.basis IS NOT OLD.basis OR NEW.min_columns IS NOT OLD.min_columns)
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: an approved or retired lot specification cannot be changed'); END;)---",
  r"---(CREATE TRIGGER lspec_status_ins BEFORE INSERT ON lot_spec_version
WHEN NOT EXISTS (SELECT 1 FROM status_transition WHERE entity = 'lot_spec_version' AND from_status = '' AND to_status = NEW.status)
BEGIN SELECT RAISE(ABORT, 'lcqc:status_initial: status not allowed'); END;)---",
  r"---(CREATE TRIGGER lspec_status_upd BEFORE UPDATE OF status ON lot_spec_version
WHEN OLD.status <> NEW.status AND NOT EXISTS (SELECT 1 FROM status_transition
      WHERE entity = 'lot_spec_version' AND from_status = OLD.status AND to_status = NEW.status)
BEGIN SELECT RAISE(ABORT, 'lcqc:status_change: status change not allowed'); END;)---",
  r"---(CREATE TRIGGER lspec_no_delete BEFORE DELETE ON lot_spec_version
BEGIN SELECT RAISE(ABORT, 'lcqc:no_delete: records are never deleted; retire them'); END;)---",
  r"---(CREATE TRIGGER cert_template_no_delete BEFORE DELETE ON cert_template
BEGIN SELECT RAISE(ABORT, 'lcqc:no_delete: records are never deleted; retire them'); END;)---",
  r"---(CREATE TRIGGER cert_template_status_upd BEFORE UPDATE OF status ON cert_template
WHEN OLD.status <> NEW.status AND NOT EXISTS (SELECT 1 FROM status_transition
      WHERE entity = 'record' AND from_status = OLD.status AND to_status = NEW.status)
BEGIN SELECT RAISE(ABORT, 'lcqc:status_change: status change not allowed'); END;)---",
  r"---(CREATE TRIGGER signatory_no_delete BEFORE DELETE ON signatory
BEGIN SELECT RAISE(ABORT, 'lcqc:no_delete: records are never deleted; retire them'); END;)---",
  r"---(CREATE TRIGGER signatory_login_frozen BEFORE UPDATE OF login ON signatory
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: a signatory login cannot be changed; retire it and add the new one'); END;)---",
  r"---(CREATE TRIGGER signatory_status_upd BEFORE UPDATE OF status ON signatory
WHEN OLD.status <> NEW.status AND NOT EXISTS (SELECT 1 FROM status_transition
      WHERE entity = 'record' AND from_status = OLD.status AND to_status = NEW.status)
BEGIN SELECT RAISE(ABORT, 'lcqc:status_change: status change not allowed'); END;)---",
  r"---(CREATE TRIGGER lot_property_keep_upd AFTER UPDATE ON lot_property
BEGIN INSERT INTO lot_property_history (lot_id, name, value_num, value_text, unit, method,
                                        valid_from, changed_at, changed_by, change)
      VALUES (OLD.lot_id, OLD.name, OLD.value_num, OLD.value_text, OLD.unit, OLD.method,
              OLD.updated_at, NEW.updated_at, NEW.updated_by, 'update'); END;)---",
  r"---(CREATE TRIGGER lot_property_keep_del AFTER DELETE ON lot_property
BEGIN INSERT INTO lot_property_history (lot_id, name, value_num, value_text, unit, method,
                                        valid_from, changed_at, changed_by, change)
      VALUES (OLD.lot_id, OLD.name, OLD.value_num, OLD.value_text, OLD.unit, OLD.method,
              OLD.updated_at, strftime('%Y-%m-%dT%H:%M:%fZ', 'now'), NULL, 'delete'); END;)---",
  r"---(CREATE TRIGGER lot_property_history_no_update BEFORE UPDATE ON lot_property_history
BEGIN SELECT RAISE(ABORT, 'lcqc:results_immutable: property history cannot be changed'); END;)---",
  r"---(CREATE TRIGGER lot_property_history_no_delete BEFORE DELETE ON lot_property_history
BEGIN SELECT RAISE(ABORT, 'lcqc:results_immutable: property history cannot be deleted'); END;)---",
  r"---(CREATE TRIGGER evaluation_no_update BEFORE UPDATE ON evaluation
BEGIN SELECT RAISE(ABORT, 'lcqc:results_immutable: saved results cannot be changed'); END;)---",
  r"---(CREATE TRIGGER evaluation_no_delete BEFORE DELETE ON evaluation
BEGIN SELECT RAISE(ABORT, 'lcqc:results_immutable: saved results cannot be deleted'); END;)---",
  r"---(CREATE TRIGGER analysis_ident_no_update BEFORE UPDATE ON analysis_ident
BEGIN SELECT RAISE(ABORT, 'lcqc:results_immutable: saved results cannot be changed'); END;)---",
  r"---(CREATE TRIGGER analysis_ident_no_delete BEFORE DELETE ON analysis_ident
BEGIN SELECT RAISE(ABORT, 'lcqc:results_immutable: saved results cannot be deleted'); END;)---",
  r"---(CREATE TRIGGER analysis_spec_result_no_update BEFORE UPDATE ON analysis_spec_result
BEGIN SELECT RAISE(ABORT, 'lcqc:results_immutable: saved results cannot be changed'); END;)---",
  r"---(CREATE TRIGGER analysis_spec_result_no_delete BEFORE DELETE ON analysis_spec_result
BEGIN SELECT RAISE(ABORT, 'lcqc:results_immutable: saved results cannot be deleted'); END;)---",
  r"---(CREATE TRIGGER replicate_spec_result_no_update BEFORE UPDATE ON replicate_spec_result
BEGIN SELECT RAISE(ABORT, 'lcqc:results_immutable: saved results cannot be changed'); END;)---",
  r"---(CREATE TRIGGER replicate_spec_result_no_delete BEFORE DELETE ON replicate_spec_result
BEGIN SELECT RAISE(ABORT, 'lcqc:results_immutable: saved results cannot be deleted'); END;)---",
  r"---(CREATE TRIGGER replicate_group_frozen
BEFORE UPDATE OF uid, column_id, method_version_id, batch_id, n, members, stats_json, created_at, created_by ON replicate_group
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: a replicate group cannot be changed; invalidate it and form a new one'); END;)---",
  r"---(CREATE TRIGGER replicate_group_no_revalidate BEFORE UPDATE OF invalidated_at ON replicate_group
WHEN OLD.invalidated_at IS NOT NULL
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: an invalidation cannot be undone'); END;)---",
  r"---(CREATE TRIGGER replicate_group_no_delete BEFORE DELETE ON replicate_group
BEGIN SELECT RAISE(ABORT, 'lcqc:no_delete: replicate groups cannot be deleted; invalidate them'); END;)---",
  r"---(CREATE TRIGGER batch_item_no_update BEFORE UPDATE ON batch_item
BEGIN SELECT RAISE(ABORT, 'lcqc:results_immutable: a saved batch cannot be changed'); END;)---",
  r"---(CREATE TRIGGER batch_item_no_delete BEFORE DELETE ON batch_item
BEGIN SELECT RAISE(ABORT, 'lcqc:results_immutable: a saved batch cannot be changed'); END;)---",
  r"---(CREATE TRIGGER batch_run_no_delete BEFORE DELETE ON batch_run
BEGIN SELECT RAISE(ABORT, 'lcqc:no_delete: batches cannot be deleted; abandon them'); END;)---",
  r"---(CREATE TRIGGER batch_run_frozen
BEFORE UPDATE OF uid, method_version_id, settings_sha256, started_at, lcqc_version, created_at, created_by ON batch_run
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: the identity of a batch cannot be changed'); END;)---",
  r"---(CREATE TRIGGER batch_status_ins BEFORE INSERT ON batch_run
WHEN NOT EXISTS (SELECT 1 FROM status_transition WHERE entity = 'batch' AND from_status = '' AND to_status = NEW.status)
BEGIN SELECT RAISE(ABORT, 'lcqc:status_initial: status not allowed'); END;)---",
  r"---(CREATE TRIGGER batch_status_upd BEFORE UPDATE OF status ON batch_run
WHEN OLD.status <> NEW.status AND NOT EXISTS (SELECT 1 FROM status_transition
      WHERE entity = 'batch' AND from_status = OLD.status AND to_status = NEW.status)
BEGIN SELECT RAISE(ABORT, 'lcqc:status_change: status change not allowed'); END;)---",
  r"---(CREATE TRIGGER cert_request_frozen
BEFORE UPDATE OF uid, kind, number, revision, supersedes_id, column_id, lot_id, tversion_id, lspec_id, langs, basis_json,
                 acks, deviation_ref, deviation_reason, reason, requested_at, requested_by ON cert_request
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: a certificate request cannot be changed; withdraw it and ask again'); END;)---",
  r"---(CREATE TRIGGER cert_request_status_ins BEFORE INSERT ON cert_request
WHEN NOT EXISTS (SELECT 1 FROM status_transition WHERE entity = 'cert_request' AND from_status = '' AND to_status = NEW.status)
BEGIN SELECT RAISE(ABORT, 'lcqc:status_initial: status not allowed'); END;)---",
  r"---(CREATE TRIGGER cert_request_status_upd BEFORE UPDATE OF status ON cert_request
WHEN OLD.status <> NEW.status AND NOT EXISTS (SELECT 1 FROM status_transition
      WHERE entity = 'cert_request' AND from_status = OLD.status AND to_status = NEW.status)
BEGIN SELECT RAISE(ABORT, 'lcqc:status_change: status change not allowed'); END;)---",
  r"---(CREATE TRIGGER cert_request_no_delete BEFORE DELETE ON cert_request
BEGIN SELECT RAISE(ABORT, 'lcqc:no_delete: certificate requests cannot be deleted; withdraw them'); END;)---",
  r"---(CREATE TRIGGER certificate_no_update BEFORE UPDATE ON certificate
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: a certificate cannot be changed; reissue or void it'); END;)---",
  r"---(CREATE TRIGGER certificate_no_delete BEFORE DELETE ON certificate
BEGIN SELECT RAISE(ABORT, 'lcqc:no_delete: certificates cannot be deleted; void them'); END;)---",
  r"---(CREATE TRIGGER certificate_test_no_update BEFORE UPDATE ON certificate_test
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: a certificate cannot be changed; reissue or void it'); END;)---",
  r"---(CREATE TRIGGER certificate_test_no_delete BEFORE DELETE ON certificate_test
BEGIN SELECT RAISE(ABORT, 'lcqc:no_delete: certificates cannot be deleted; void them'); END;)---",
  r"---(CREATE TRIGGER certificate_file_no_update BEFORE UPDATE ON certificate_file
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: a certificate file cannot be changed'); END;)---",
  r"---(CREATE TRIGGER certificate_file_no_delete BEFORE DELETE ON certificate_file
BEGIN SELECT RAISE(ABORT, 'lcqc:no_delete: certificate files cannot be deleted'); END;)---",
  r"---(CREATE TRIGGER cert_number_no_delete BEFORE DELETE ON cert_number
BEGIN SELECT RAISE(ABORT, 'lcqc:no_delete: certificate numbers cannot be deleted'); END;)---",
  r"---(CREATE TRIGGER cert_number_closed BEFORE UPDATE ON cert_number
WHEN OLD.document_id IS NOT NULL OR OLD.lapsed_at IS NOT NULL
  OR NEW.kind IS NOT OLD.kind OR NEW.number IS NOT OLD.number OR NEW.period IS NOT OLD.period OR NEW.seq IS NOT OLD.seq
  OR NEW.reserved_at IS NOT OLD.reserved_at OR NEW.reserved_by IS NOT OLD.reserved_by
BEGIN SELECT RAISE(ABORT, 'lcqc:identity_frozen: a certificate number is used or lapsed only once'); END;)---",
  r"---(CREATE TRIGGER document_status_ins BEFORE INSERT ON document
WHEN NOT EXISTS (SELECT 1 FROM status_transition WHERE entity = 'document' AND from_status = '' AND to_status = NEW.status)
BEGIN SELECT RAISE(ABORT, 'lcqc:status_initial: status not allowed'); END;)---",
  r"---(CREATE TRIGGER document_status_upd BEFORE UPDATE OF status ON document
WHEN OLD.status <> NEW.status AND NOT EXISTS (SELECT 1 FROM status_transition
      WHERE entity = 'document' AND from_status = OLD.status AND to_status = NEW.status)
BEGIN SELECT RAISE(ABORT, 'lcqc:status_change: status change not allowed'); END;)---",
  r"---(INSERT INTO status_transition (entity, from_status, to_status, mode, needs_reason) VALUES
 ('document','','issued','manual',0),
 ('document','issued','superseded','certificate',1), ('document','issued','void','manual',1),
 ('cert_request','','pending','manual',0), ('cert_request','pending','approved','certificate',0),
 ('cert_request','pending','rejected','manual',1), ('cert_request','pending','withdrawn','manual',1),
 ('batch','','saving','manual',0), ('batch','saving','saved','auto',0), ('batch','saving','abandoned','manual',1);)---",
  r"---(INSERT INTO status_transition (entity, from_status, to_status, mode, needs_reason)
SELECT 'template_version', from_status, to_status, mode, needs_reason FROM status_transition WHERE entity = 'method_version';)---",
  r"---(INSERT INTO status_transition (entity, from_status, to_status, mode, needs_reason)
SELECT 'lot_spec_version', from_status, to_status, mode, needs_reason FROM status_transition WHERE entity = 'method_version';)---",
  r"---(INSERT OR IGNORE INTO meta (key, value) VALUES
 ('cert_format_column', 'CC-{YYYY}-{#####}'), ('cert_format_lot', 'LC-{YYYY}-{####}'),
 ('company_tz', 'UTC'), ('cert_four_eyes', '0'), ('default_cert_template_uid', '');)---"
)

#The R step of migration 2: the company time zone (meta.company_tz, seeded 'UTC') becomes this computer's time zone,
#when R knows it; it decides the yearly period of certificate numbers and the printed dates (spec 5.4, R21) and can be
#changed later in the database settings.
.lcqc_db_r_0002 <- function(con) {
  tz <- tryCatch(Sys.timezone(), error = function(e) NA_character_)
  if (length(tz) != 1L || is.na(tz) || !nzchar(tz) || !(tz %in% OlsonNames())) tz <- "UTC"
  DBI::dbExecute(con, "UPDATE meta SET value = ? WHERE key = 'company_tz'", params = list(tz))
  invisible(tz)
}

#Migration 3 ('0003_instrument_dispersion', LCQC 1.5.0): the instrument's own band broadening, measured with a
#zero-dead-volume union in place of the column (lcqc_system_dispersion()): its extra-column volume (uL) and variance
#(uL^2), the flow rate it was measured at and the date. The corrected plate numbers (Nc, chrom_tplate()) of a batch
#run on the instrument use them. Additive only (nullable columns), so min_reader stays 1: LCQC 1.4.0 opens an upgraded
#database read-only.
.lcqc_db_sql_0003 <- c(
  r"---(ALTER TABLE instrument ADD COLUMN ec_volume_ul REAL CHECK (ec_volume_ul IS NULL OR ec_volume_ul >= 0);)---",
  r"---(ALTER TABLE instrument ADD COLUMN ec_variance_ul2 REAL CHECK (ec_variance_ul2 IS NULL OR ec_variance_ul2 >= 0);)---",
  r"---(ALTER TABLE instrument ADD COLUMN ec_flow_ml_min REAL CHECK (ec_flow_ml_min IS NULL OR ec_flow_ml_min > 0);)---",
  r"---(ALTER TABLE instrument ADD COLUMN ec_measured_on TEXT CHECK (ec_measured_on IS NULL OR ec_measured_on GLOB '[0-9][0-9][0-9][0-9]-[0-1][0-9]-[0-3][0-9]');)---"
)

#The list of migrations, in version order. Tests inject their own list into .lcqc_db_migrate().
.lcqc_db_migrations <- list(
  list(version = 1L, name = "0001_init", min_reader = 1L, sql = .lcqc_db_sql_0001, r = NULL),
  list(version = 2L, name = "0002_certificates", min_reader = 1L, sql = .lcqc_db_sql_0002, r = .lcqc_db_r_0002),
  list(version = 3L, name = "0003_instrument_dispersion", min_reader = 1L, sql = .lcqc_db_sql_0003, r = NULL)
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
