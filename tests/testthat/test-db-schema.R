#Schema of the LCQC database (migration 1 = section 1.2 of design/phase2_database_spec.md, migration 2 = section 1.2
#of design/phase3_certificates_spec.md): creation, PRAGMAs, objects, seeds, triggers and their lcqc:<code>: prefixes,
#status triggers, *_key uniqueness, date checks, folders. The Phase 3 refusals are in test-db-schema-p3 below.

test_that("a new database has every table, index, trigger, view and seed row of migrations 1 to 3", {
  db <- local_test_db()
  expect_s3_class(db, "lcqc_db")
  expect_false(db$readonly)
  expect_identical(db$state, "ok")
  expect_identical(db$schema, 3L)
  expect_identical(LCQC_DB_SCHEMA, 3L)
  objs <- lcqc_db_read(db, function(con) {
    DBI::dbGetQuery(con, "SELECT type, name FROM sqlite_master WHERE sql IS NOT NULL ORDER BY type, name")
  })
  #every CREATE statement of the migrations is in the file, nothing else (dropped triggers are created again)
  sql <- c(.lcqc_db_sql_0001, .lcqc_db_sql_0002, .lcqc_db_sql_0003)
  created <- regmatches(sql, regexpr("CREATE (UNIQUE )?(TABLE|INDEX|TRIGGER|VIEW) [a-z_0-9]+", sql))
  created <- unique(sub("^CREATE (UNIQUE )?(TABLE|INDEX|TRIGGER|VIEW) ", "", created))
  expect_setequal(objs$name, created)
  tables <- c("meta", "schema_version", "status_transition", "event", "product_line", "test_method",
              "method_version", "product", "lot", "lot_property", "lc_column", "shipment", "instrument", "test_mix",
              "archive_file", "analysis", "analysis_raw_file", "analysis_peak", "analysis_result", "analysis_trace",
              "document", "document_link",
              "signatory", "cert_template", "cert_template_version", "lot_spec_version", "lot_property_history",
              "method_peak", "method_spec", "batch_run", "replicate_group", "evaluation", "batch_item",
              "analysis_ident", "analysis_spec_result", "replicate_spec_result", "cert_number",
              "cert_request", "certificate", "certificate_test", "certificate_file")
  expect_setequal(objs$name[objs$type == "table"], tables)
  expect_setequal(objs$name[objs$type == "view"], c("v_analysis_current", "v_column_latest", "v_analysis_peak_named",
                                                    "v_certificate_basis"))
  expect_identical(sum(objs$type == "trigger"), 41L + 62L)
  expect_true(all(c("ux_analysis_file", "ux_method_one_approved", "ux_shipment_open", "ux_doc_number",
                    "ix_event_entity", "ix_column_hardware", "ix_result_metric", "ux_method_peak_void",
                    "ux_doc_column_cert", "ux_request_column", "ix_analysis_batch") %in% objs$name))
  seeds <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT * FROM status_transition"))
  expect_identical(nrow(seeds), 44L + 18L)
  codes <- lcqc_db_codes()
  expect_true(all(seeds$mode %in% codes$transition_mode))
  expect_true(all(seeds$to_status[seeds$entity == "column"] %in% codes$column_status))
  expect_setequal(seeds$to_status[seeds$entity == "cert_request"], codes$request_status)
  expect_setequal(seeds$to_status[seeds$entity == "batch"], codes$batch_status)
  expect_setequal(seeds$to_status[seeds$entity == "document"], codes$document_status)
  expect_setequal(seeds$to_status[seeds$entity == "template_version"], codes$template_version_status)
  #every status_transition entity is one .lcqc_db_status_entity() knows
  expect_true(all(vapply(unique(seeds$entity), .lcqc_db_status_entity, "") == unique(seeds$entity)))
  meta <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT key, value FROM meta"))
  meta <- stats::setNames(meta$value, meta$key)
  expect_identical(meta[["cert_format_column"]], "CC-{YYYY}-{#####}")
  expect_identical(meta[["cert_four_eyes"]], "0")
  expect_true(meta[["company_tz"]] %in% OlsonNames())
})

test_that("PRAGMAs: application_id, user_version, rollback journal, synchronous FULL, foreign keys", {
  db <- local_test_db()
  pr <- lcqc_db_read(db, function(con) {
    DBI::dbGetQuery(con, "SELECT (SELECT application_id FROM pragma_application_id) AS app,
                                 (SELECT user_version FROM pragma_user_version) AS uv,
                                 (SELECT journal_mode FROM pragma_journal_mode) AS jm,
                                 (SELECT synchronous FROM pragma_synchronous) AS sync,
                                 (SELECT foreign_keys FROM pragma_foreign_keys) AS fk,
                                 (SELECT trusted_schema FROM pragma_trusted_schema) AS ts")
  })
  expect_identical(as.numeric(pr$app), 1279480131)
  expect_identical(as.integer(pr$uv), LCQC_DB_SCHEMA)
  expect_identical(pr$jm, "delete")
  expect_identical(as.integer(pr$sync), 2L)
  expect_identical(as.integer(pr$fk), 1L)
  expect_identical(as.integer(pr$ts), 0L)
  expect_false(file.exists(paste0(db$path, "-wal")))
})

test_that("creation writes meta, schema_version, the first event and the folders", {
  db <- local_test_db(actor = test_db_actor(name = "A. Analyst"))
  x <- lcqc_db_read(db, function(con) {
    list(meta = DBI::dbGetQuery(con, "SELECT key, value FROM meta"),
         sv = DBI::dbGetQuery(con, "SELECT * FROM schema_version"),
         ev = DBI::dbGetQuery(con, "SELECT * FROM event"))
  })
  meta <- stats::setNames(x$meta$value, x$meta$key)
  expect_match(meta[["db_uid"]], "^[0-9a-f]{32}$")
  expect_identical(meta[["genesis_uid"]], meta[["db_uid"]])
  expect_identical(meta[["db_uid"]], db$uid)
  expect_identical(meta[["min_reader_schema"]], "1")
  expect_identical(meta[["archive_dir"]], "lcqc-archive")
  expect_identical(meta[["backup_dir"]], "lcqc-backups")
  expect_identical(meta[["change_seq"]], "1")
  expect_identical(meta[["created_by"]], "TESTDOM\\tester")
  expect_identical(meta[["db_name"]], "LCQC Database")
  expect_identical(x$sv$version, 1:3)
  expect_identical(x$sv$name, c("0001_init", "0002_certificates", "0003_instrument_dispersion"))
  expect_identical(nrow(x$ev), 1L)
  expect_identical(x$ev$entity, "database")
  expect_identical(x$ev$action, "create")
  expect_identical(x$ev$by_name, "A. Analyst")
  expect_match(x$ev$at, "^\\d{4}-\\d\\d-\\d\\dT\\d\\d:\\d\\d:\\d\\d\\.\\d{3}Z$")
  expect_true(all(dir.exists(file.path(db$archive, c("analyses", "traces", "documents", "imports", "tmp")))))
  expect_true(dir.exists(db$backups))
  expect_identical(normalizePath(db$archive), normalizePath(file.path(dirname(db$path), "lcqc-archive")))
  #no temporary files left behind
  expect_setequal(list.files(dirname(db$path), all.files = TRUE, no.. = TRUE),
                  c("lcqc.sqlite", "lcqc-archive", "lcqc-backups"))
})

test_that("migrations already applied are not applied again", {
  db <- local_test_db()
  applied <- lcqc_db_write(db, function(con, ctx) .lcqc_db_migrate(con, actor = test_db_actor()))
  expect_identical(nrow(applied), 0L)
  expect_identical(lcqc_db_read(db, function(con) nrow(DBI::dbGetQuery(con, "SELECT * FROM schema_version"))), 3L)
})

test_that("every trigger message starts with lcqc:<code>:", {
  db <- local_test_db()
  trg <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT name, sql FROM sqlite_master WHERE type = 'trigger'"))
  #the two history triggers of lot properties (migration 2) insert rows and raise nothing
  raise <- grepl("RAISE(ABORT", trg$sql, fixed = TRUE)
  expect_setequal(trg$name[!raise], c("lot_property_keep_upd", "lot_property_keep_del"))
  trg <- trg[raise, ]
  msgs <-regmatches(trg$sql, regexpr("RAISE\\(ABORT, '[^']*'", trg$sql))
  expect_identical(length(msgs), nrow(trg))
  expect_true(all(grepl("^RAISE\\(ABORT, 'lcqc:[a-z_]+: ", msgs)))
})

test_that("append-only, no-delete and frozen-identity triggers refuse changes with their codes", {
  db <- local_test_db()
  ids <- db_test_seed(db)
  a <- lcqc_db_write(db, function(con, ctx) {
    a <- db_test_analysis(con, ctx, column_id = ids$columns[1], verdict = "pass")
    DBI::dbExecute(con, "INSERT INTO analysis_result (analysis_id, metric, value) VALUES (?, 'N_USP', 12000)",
                   params = list(a))
    DBI::dbExecute(con, "INSERT INTO analysis_peak (analysis_id, peak_no, rt) VALUES (?, 1, 4.88)", params = list(a))
    DBI::dbExecute(con, "INSERT INTO analysis_raw_file (analysis_id, seq, role, file_name, md5, sha256)
                         VALUES (?, 1, 'chromatogram', 'x.lcd', 'abc', ?)", params = list(a, strrep("c", 64)))
    sha <- DBI::dbGetQuery(con, "SELECT file_sha256 FROM analysis WHERE analysis_id = ?", params = list(a))[[1]]
    DBI::dbExecute(con, "INSERT INTO analysis_trace (analysis_id, kind, n, trace_sha256) VALUES (?, 'corrected', 10, ?)",
                   params = list(a, sha))
    DBI::dbExecute(con, "INSERT INTO document (kind, file_sha256, analysis_id, issued_at, issued_by)
                         VALUES ('test_report', ?, ?, ?, ?)", params = list(sha, a, ctx$at, ctx$login))
    DBI::dbExecute(con, "INSERT INTO document_link (document_id, entity, entity_id) VALUES (1, 'column', ?)",
                   params = list(ids$columns[1]))
    DBI::dbExecute(con, "UPDATE lc_column SET status = 'passed' WHERE column_id = ?", params = list(ids$columns[1]))
    DBI::dbExecute(con, "UPDATE lc_column SET status = 'shipped' WHERE column_id = ?", params = list(ids$columns[1]))
    DBI::dbExecute(con, "INSERT INTO shipment (column_id, order_ref, order_key, shipped_on, shipped_by, created_at,
                         created_by) VALUES (?, 'O-1', 'o-1', '2026-12-01', 'x', ?, 'x')",
                   params = list(ids$columns[1], ctx$at))
    a
  })
  n_ev0 <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT count(*) AS n FROM event")$n)
  try_sql <- function(sql, ...) lcqc_db_write(db, function(con, ctx) db_exec(con, sql, ...))
  expect_db_error(try_sql("UPDATE event SET reason = 'x'"), "lcqc_db_rule", "history_immutable")
  expect_db_error(try_sql("DELETE FROM event"), "lcqc_db_rule", "history_immutable")
  expect_db_error(try_sql("UPDATE archive_file SET original_name = 'x'"), "lcqc_db_rule", "archive_immutable")
  expect_db_error(try_sql("DELETE FROM archive_file"), "lcqc_db_rule", "archive_immutable")
  expect_db_error(try_sql("DELETE FROM analysis"), "lcqc_db_rule", "no_delete")
  for (f in c("uid", "file_sha256", "settings_sha256", "saved_at", "saved_by", "lcqc_version", "format_version",
              "origin", "created_at", "created_by")) {
    expect_db_error(try_sql(sprintf("UPDATE analysis SET %s = %s", f, f)), "lcqc_db_rule", "identity_frozen")
  }
  for (t in c("analysis_result", "analysis_peak", "analysis_raw_file", "analysis_trace")) {
    expect_db_error(try_sql(sprintf("UPDATE %s SET analysis_id = analysis_id", t)), "lcqc_db_rule", "results_immutable")
    expect_db_error(try_sql(sprintf("DELETE FROM %s", t)), "lcqc_db_rule", "results_immutable")
  }
  expect_db_error(try_sql("UPDATE document SET number = 'C-1'"), "lcqc_db_rule", "identity_frozen")
  expect_db_error(try_sql("DELETE FROM document"), "lcqc_db_rule", "no_delete")
  expect_db_error(try_sql("UPDATE document_link SET role = 'replicate'"), "lcqc_db_rule", "identity_frozen")
  expect_db_error(try_sql("DELETE FROM document_link"), "lcqc_db_rule", "no_delete")
  expect_db_error(try_sql("DELETE FROM shipment"), "lcqc_db_rule", "no_delete")
  expect_db_error(try_sql("UPDATE shipment SET order_ref = 'O-2'"), "lcqc_db_rule", "identity_frozen")
  for (t in c("product_line", "product", "lot", "lc_column", "instrument", "test_mix", "test_method",
              "method_version")) {
    expect_db_error(try_sql(sprintf("DELETE FROM %s", t)), "lcqc_db_rule", "no_delete")
  }
  #allowed: editable fields, relation correction, a returned shipment is then frozen
  expect_no_error(try_sql("UPDATE analysis SET comment = 'ok', verdict = 'fail' WHERE analysis_id = ?", a))
  expect_no_error(try_sql("UPDATE shipment SET returned_on = '2026-12-10', return_ref = 'R1'"))
  expect_db_error(try_sql("UPDATE shipment SET returned_on = '2026-12-11'"), "lcqc_db_rule", "identity_frozen")
  expect_no_error(try_sql("INSERT INTO shipment (column_id, order_ref, order_key, shipped_on, shipped_by, created_at,
                           created_by) VALUES (?, 'O-2', 'o-2', '2026-12-12', 'x', 'x', 'x')", ids$columns[1]))
  expect_db_error(try_sql("INSERT INTO shipment (column_id, order_ref, order_key, shipped_on, shipped_by, created_at,
                           created_by) VALUES (?, 'O-3', 'o-3', '2026-12-13', 'x', 'x', 'x')", ids$columns[1]),
                  "lcqc_db_duplicate")
  #invalidation needs a reason and cannot be undone
  expect_db_error(try_sql("UPDATE analysis SET invalidated_at = 'x' WHERE analysis_id = ?", a), "lcqc_db_rule", "check")
  expect_no_error(try_sql("UPDATE analysis SET invalidated_at = 'x', invalid_reason = 'bad' WHERE analysis_id = ?", a))
  expect_db_error(try_sql("UPDATE analysis SET invalidated_at = NULL, invalid_reason = NULL WHERE analysis_id = ?", a),
                  "lcqc_db_rule", "identity_frozen")
  #nothing of the refused writes reached the history
  n_ev <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT count(*) AS n FROM event")$n)
  expect_identical(as.integer(n_ev), as.integer(n_ev0))
})

test_that("an approved method version is frozen; one approved version per method", {
  db <- local_test_db()
  ids <- db_test_seed(db)
  w <- function(sql, ...) lcqc_db_write(db, function(con, ctx) db_exec(con, sql, ...))
  expect_no_error(w("UPDATE method_version SET settings_json = '{\"a\":1}' WHERE version_id = ?", ids$version))
  expect_no_error(w("UPDATE method_version SET status = 'approved' WHERE version_id = ?", ids$version))
  expect_db_error(w("UPDATE method_version SET settings_json = '{}' WHERE version_id = ?", ids$version),
                  "lcqc_db_rule", "identity_frozen")
  expect_no_error(w("UPDATE method_version SET change_note = 'note' WHERE version_id = ?", ids$version))
  w("INSERT INTO method_version (method_id, version_no, settings_json, settings_sha256, lcqc_version, created_at,
     created_by) VALUES (?, 2, '{}', ?, '1.3.0', 'x', 'x')", ids$method, strrep("d", 64))
  expect_db_error(w("UPDATE method_version SET status = 'approved' WHERE version_no = 2"), "lcqc_db_duplicate")
  expect_db_error(w("UPDATE method_version SET status = 'draft' WHERE version_id = ?", ids$version),
                  "lcqc_db_transition", "status_change")
})

test_that("status triggers check the initial status and every change against status_transition", {
  db <- local_test_db()
  ids <- db_test_seed(db)
  w <- function(sql, ...) lcqc_db_write(db, function(con, ctx) db_exec(con, sql, ...))
  col_ins <- "INSERT INTO lc_column (serial, serial_key, product_id, status, created_at, created_by)
              VALUES (?, ?, ?, ?, 'x', 'x')"
  expect_db_error(w(col_ins, "S-1", "s-1", ids$product, "in_test"), "lcqc_db_transition", "status_initial")
  expect_no_error(w(col_ins, "S-2", "s-2", ids$product, "shipped"))   #legacy import of a shipped column
  expect_db_error(w("UPDATE lc_column SET status = 'shipped' WHERE column_id = ?", ids$columns[1]),
                  "lcqc_db_transition", "status_change")
  expect_db_error(w("UPDATE lc_column SET status = 'bogus' WHERE column_id = ?", ids$columns[1]),
                  "lcqc_db_transition", "status_change")
  expect_no_error(w("UPDATE lc_column SET status = 'in_test' WHERE column_id = ?", ids$columns[1]))
  expect_no_error(w("UPDATE lc_column SET status = 'in_test', notes = 'same status' WHERE column_id = ?", ids$columns[1]))
  expect_no_error(w("UPDATE lc_column SET status = 'scrapped' WHERE column_id = ?", ids$columns[1]))
  expect_db_error(w("UPDATE lc_column SET status = 'packed' WHERE column_id = ?", ids$columns[1]),
                  "lcqc_db_transition", "status_change")   #scrapped is terminal
  expect_db_error(w("INSERT INTO lot (lot_number, lot_key, status, created_at, created_by)
                     VALUES ('L-2', 'l-2', 'blocked', 'x', 'x')"), "lcqc_db_transition", "status_initial")
  expect_no_error(w("UPDATE lot SET status = 'blocked' WHERE lot_id = ?", ids$lot))
  expect_no_error(w("UPDATE lot SET status = 'closed' WHERE lot_id = ?", ids$lot))
  expect_db_error(w("UPDATE lot SET status = 'blocked' WHERE lot_id = ?", ids$lot), "lcqc_db_transition")
  expect_db_error(w("INSERT INTO method_version (method_id, version_no, status, settings_json, settings_sha256,
                     lcqc_version, created_at, created_by) VALUES (?, 5, 'approved', '{}', ?, '1', 'x', 'x')",
                    ids$method, strrep("e", 64)), "lcqc_db_transition", "status_initial")
  for (t in c("product", "product_line", "instrument", "test_mix")) {
    expect_db_error(w(sprintf("UPDATE %s SET status = 'open'", t)), "lcqc_db_transition", "status_change")
    expect_no_error(w(sprintf("UPDATE %s SET status = 'retired'", t)))
    expect_no_error(w(sprintf("UPDATE %s SET status = 'active'", t)))
  }
})

test_that("*_key columns make identifiers unique across case, alphabets, dashes and spaces", {
  db <- local_test_db()
  ids <- db_test_seed(db)
  col <- function(serial) {
    lcqc_db_write(db, function(con, ctx) {
      DBI::dbExecute(con, "INSERT INTO lc_column (serial, serial_key, product_id, created_at, created_by)
                           VALUES (?, ?, ?, 'x', 'x')", params = list(serial, lcqc_key(serial), ids$product))
    })
  }
  expect_no_error(col("\u0417\u0410\u041a\u0410\u0417-12"))                         #ZAKAZ-12 in Cyrillic capitals
  e <- expect_db_error(col("\u0437\u0430\u043a\u0430\u0437-12"), "lcqc_db_duplicate")   #lower case
  expect_identical(e$table, "lc_column")
  expect_identical(e$columns, "serial_key")
  expect_no_error(col("C18-2026-0001"))
  expect_db_error(col("C18\u20132026\u20130001"), "lcqc_db_duplicate")                #en dashes
  expect_db_error(col(" c18-2026-0001 "), "lcqc_db_duplicate")
  lot <- function(n) {
    lcqc_db_write(db, function(con, ctx) {
      DBI::dbExecute(con, "INSERT INTO lot (lot_number, lot_key, created_at, created_by) VALUES (?, ?, 'x', 'x')",
                     params = list(n, lcqc_key(n)))
    })
  }
  expect_no_error(lot("\u0130STANBUL-7"))                                           #Turkish capital dotted I
  expect_db_error(lot("istanbul-7"), "lcqc_db_duplicate")
  expect_db_error(lot("\u0131stanbul-7"), "lcqc_db_duplicate")                     #dotless i
  #the typed text is kept as typed
  serials <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT serial FROM lc_column")$serial)
  expect_true("\u0417\u0410\u041a\u0410\u0417-12" %in% serials)
  #names are unique ignoring (ASCII) case
  expect_db_error(lcqc_db_write(db, function(con, ctx) {
    DBI::dbExecute(con, "INSERT INTO product_line (name, created_at, created_by) VALUES ('c18 CLASSIC', 'x', 'x')")
  }), "lcqc_db_duplicate")
})

test_that("business dates must be YYYY-MM-DD; foreign keys are enforced", {
  db <- local_test_db()
  ids <- db_test_seed(db)
  w <- function(sql, ...) lcqc_db_write(db, function(con, ctx) db_exec(con, sql, ...))
  expect_db_error(w("UPDATE lot SET manufactured_on = '2026/12/01' WHERE lot_id = ?", ids$lot), "lcqc_db_rule", "check")
  expect_db_error(w("UPDATE lc_column SET packed_on = '1.12.2026' WHERE column_id = ?", ids$columns[1]),
                  "lcqc_db_rule", "check")
  expect_no_error(w("UPDATE lc_column SET packed_on = '2026-12-01' WHERE column_id = ?", ids$columns[1]))
  expect_db_error(w("UPDATE lc_column SET lot_id = 999 WHERE column_id = ?", ids$columns[1]),
                  "lcqc_db_rule", "foreign_key")
})

test_that("a database can be created and used in a folder with Cyrillic and Turkish letters", {
  skip_if_no_db()
  base <- withr::local_tempdir()
  dir <- file.path(base, "\u0411\u0430\u0437\u0430 \u015e\u0131\u011f\u00fc\u00e7\u00f6 \u0130")
  db <- lcqc_db_create(file.path(dir, "lcqc.sqlite"), actor = test_db_actor())
  expect_identical(lcqc_db_status(db$path)$state, "ok")
  db2 <- lcqc_db_open(file.path(dir, "lcqc.sqlite"), actor = test_db_actor())
  expect_false(db2$readonly)
  lcqc_db_write(db2, function(con, ctx) {
    .lcqc_db_log(con, ctx, "database", NULL, "check", reason = "\u041f\u0440\u043e\u0432\u0435\u0440\u043a\u0430")
  })
  expect_identical(lcqc_db_change_seq(db2), 2)
  expect_true(dir.exists(file.path(dir, "lcqc-archive", "analyses")))
})

test_that("creation is refused for a long folder path, an existing file, a cloud folder or a moved path", {
  skip_if_no_db()
  base <- withr::local_tempdir()
  long <- file.path(base, strrep("x", max(1L, 151L - nchar(base))))
  expect_db_error(lcqc_db_create(file.path(long, "lcqc.sqlite")), "lcqc_db_path_too_long")
  expect_false(dir.exists(long))
  db <- lcqc_db_create(file.path(base, "a", "lcqc.sqlite"), actor = test_db_actor())
  expect_db_error(lcqc_db_create(db$path), "lcqc_db_exists")
  #a folder given instead of a file: lcqc.sqlite in it
  dir.create(file.path(base, "b"))
  db_b <- lcqc_db_create(file.path(base, "b"), actor = test_db_actor())
  expect_identical(basename(db_b$path), "lcqc.sqlite")
  withr::local_envvar(OneDrive = file.path(base, "OneDrive"))
  expect_db_error(lcqc_db_create(file.path(base, "OneDrive", "QC", "lcqc.sqlite")), "lcqc_db_cloud_path")
  expect_false(dir.exists(file.path(base, "OneDrive")))
  dir.create(file.path(base, "m"))
  writeLines('{"lcqc.sqlite": "D:/new/lcqc.sqlite"}', file.path(base, "m", "MOVED.txt"))
  expect_db_error(lcqc_db_create(file.path(base, "m", "lcqc.sqlite")), "lcqc_db_moved")
})

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Migration 2 (Phase 3): the refusals listed at the end of spec 1.2, the partial unique indexes, lot property history,
#v_certificate_basis, manifest version 2, group record hashes and evaluation results hashes.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#A schema-2 database with a registry and one analysis (analysis 1 on column C18-0001, method version 'version'), and a
#raw connection with foreign keys on. Returns list(db, con, ids, a1, T).
p3_schema_db <- function(env = parent.frame()) {
  db <- local_test_db(env = env)
  ids <- db_test_seed(db)
  a1 <- lcqc_db_write(db, function(con, ctx) db_test_analysis(con, ctx, column_id = ids$columns[1],
                                                                 method_version_id = ids$version))
  con <- raw_db_con(db$path, env = env)
  DBI::dbExecute(con, "PRAGMA foreign_keys = ON")
  list(db = db, con = con, ids = ids, a1 = a1, T = "2027-01-14T10:00:00.000Z")
}
sql_ok <- function(con, sql, ...) db_exec(con, sql, ...)
sql_refused <- function(con, sql, pattern, ...) testthat::expect_error(db_exec(con, sql, ...), pattern)

test_that("migration 2: method peaks and specifications refuse what spec 1.2 lists, and freeze with the version", {
  x <- p3_schema_db()
  con <- x$con
  v <- x$ids$version
  sql_ok(con, "INSERT INTO method_peak (lineage_uid, version_id, seq, name, role, target, lo, hi)
               VALUES ('L-u', ?, 1, 'uracil', 'void', 1.0, 0.9, 1.1)", v)
  sql_ok(con, "INSERT INTO method_peak (lineage_uid, version_id, seq, name, target, lo, hi)
               VALUES ('L-t', ?, 2, 'toluene', 5.0, 4.8, 5.2)", v)
  sql_ok(con, "INSERT INTO method_peak (lineage_uid, version_id, seq, name, id_by, anchor_id, target, lo, hi)
               VALUES ('L-n', ?, 3, 'naphthalene', 'rrt', 2, 1.4, 1.35, 1.45)", v)
  sql_refused(con, "INSERT INTO method_peak (lineage_uid, version_id, seq, name, role, target, lo, hi)
                    VALUES ('L-x', ?, 4, 'thiourea', 'void', 1.0, 0.9, 1.1)", "UNIQUE", v)
  sql_refused(con, "INSERT INTO method_peak (lineage_uid, version_id, seq, name, target, lo, hi)
                    VALUES ('L-y', ?, 5, 'TOLUENE', 5.0, 4.8, 5.2)", "UNIQUE", v)
  sql_refused(con, "INSERT INTO method_peak (lineage_uid, version_id, seq, name, target, lo, hi)
                    VALUES ('L-z', ?, 6, 'z', 5.0, 5.1, 5.2)", "CHECK", v)
  sql_refused(con, "INSERT INTO method_peak (lineage_uid, version_id, seq, name, id_by, target, lo, hi)
                    VALUES ('L-z', ?, 6, 'z', 'rrt', 1.4, 1.3, 1.5)", "CHECK", v)
  sql_ok(con, "INSERT INTO method_spec (version_id, seq, metric, scope, peak_id, lower, decimals)
               VALUES (?, 1, 'N_USP', 'peak', 3, 12000, 0)", v)
  sql_ok(con, "INSERT INTO method_spec (version_id, seq, metric, scope, peak_id, limit_rule, rule_b, decimals)
               VALUES (?, 2, 'rsd_area', 'replicate', 3, 'rsdmax', 2.0, 2)", v)
  sql_refused(con, "INSERT INTO method_spec (version_id, seq, metric, scope, peak_id, limit_rule, decimals)
                    VALUES (?, 3, 'rsd_area', 'replicate', 3, 'rsdmax', 2)", "CHECK", v)
  sql_refused(con, "INSERT INTO method_spec (version_id, seq, metric, scope, peak_id, limit_rule, rule_b, decimals)
                    VALUES (?, 3, 'rsd_rt', 'replicate', 3, 'rsdmax', 2.0, 2)", "CHECK", v)
  sql_refused(con, "INSERT INTO method_spec (version_id, seq, metric, scope, peak_id, limit_rule, rule_b, decimals)
                    VALUES (?, 3, 'rsd_area', 'replicate', 3, 'rsdmax', 2.0, 3)", "CHECK", v)
  sql_refused(con, "INSERT INTO method_spec (version_id, seq, metric, scope, peak_id, limit_rule, rule_b, decimals)
                    VALUES (?, 3, 'N_USP', 'peak', 3, 'rsdmax', 2.0, 2)", "CHECK", v)
  sql_refused(con, "INSERT INTO method_spec (version_id, seq, metric, scope, peak_id, peak2_id, lower, decimals)
                    VALUES (?, 3, 'Rs_USP', 'pair', 2, 2, 2, 1)", "CHECK", v)
  sql_refused(con, "INSERT INTO method_spec (version_id, seq, metric, scope, decimals) VALUES (?, 3, 'bp', 'column', 0)",
              "CHECK", v)
  v2 <- lcqc_db_method_version_new(x$db, x$ids$method, list(lcqc_version = "1.4.0"), change_note = "second")
  sql_refused(con, "INSERT INTO method_spec (version_id, seq, metric, scope, peak_id, lower, decimals)
                    VALUES (?, 1, 'k', 'peak', 2, 1, 1)", "lcqc:spec_peak:", v2)
  sql_refused(con, "INSERT INTO method_peak (lineage_uid, version_id, seq, name, id_by, anchor_id, target, lo, hi)
                    VALUES ('L-n', ?, 1, 'n', 'rrt', 2, 1.4, 1.3, 1.5)", "lcqc:spec_peak:", v2)
  #a draft can be edited; an approved version cannot
  sql_ok(con, "UPDATE method_peak SET hi = 5.25 WHERE peak_id = 2")
  #(the approval checks of 2.1, WP1 rest: the rsdmax spec needs 3 replicates, the version a detection)
  sql_ok(con, "UPDATE method_version SET replicates = 3, conditions_json = '{\"wl\":\"UV 254 nm\"}'
               WHERE version_id = ?", v)
  lcqc_db_method_version_status(x$db, v, "approved")
  sql_refused(con, "UPDATE method_peak SET hi = 5.3 WHERE peak_id = 2", "lcqc:identity_frozen:")
  sql_refused(con, "UPDATE method_peak SET lineage_uid = 'z' WHERE peak_id = 2", "lcqc:identity_frozen:")
  sql_refused(con, "DELETE FROM method_peak WHERE peak_id = 3", "lcqc:identity_frozen:")
  sql_refused(con, "DELETE FROM method_spec WHERE spec_id = 1", "lcqc:identity_frozen:")
  sql_refused(con, "INSERT INTO method_spec (version_id, seq, metric, scope, lower, decimals)
                    VALUES (?, 9, 'bp', 'column', 1, 0)", "lcqc:identity_frozen:", v)
  sql_refused(con, "UPDATE method_version SET asym_metric = 'Tf' WHERE version_id = ?", "lcqc:identity_frozen:", v)
  sql_refused(con, "UPDATE method_version SET reference_analysis_id = ? WHERE version_id = ?", "lcqc:identity_frozen:",
              x$a1, v)
  #the Phase 2 freeze still holds
  sql_refused(con, "UPDATE method_version SET settings_json = '{}' WHERE version_id = ?", "lcqc:identity_frozen:", v)
})

test_that("migration 2: evaluations, identification rows and replicate groups are append-only and move forward", {
  x <- p3_schema_db()
  con <- x$con
  v <- x$ids$version
  T <- x$T
  sql_ok(con, "INSERT INTO method_peak (lineage_uid, version_id, seq, name, target, lo, hi)
               VALUES ('L-t', ?, 1, 'toluene', 5.0, 4.8, 5.2)", v)
  ins_eval <- function(no, cause, verdict, h, reason = NA) {
    sql_ok(con, "INSERT INTO evaluation (analysis_id, eval_no, version_id, cause, reason, auto_verdict, results_sha256,
                 evaluated_at, evaluated_by, lcqc_version) VALUES (?, ?, ?, ?, ?, ?, ?, ?, 'u', '1.4.0')",
           x$a1, no, v, cause, reason, verdict, strrep(h, 64), T)
  }
  ins_eval(1L, "record", "incomplete", "e")
  sql_ok(con, "UPDATE analysis SET eval_id = 1, auto_verdict = 'incomplete' WHERE analysis_id = ?", x$a1)
  sql_ok(con, "INSERT INTO analysis_ident (eval_id, peak_id, peak_no, n_candidates) VALUES (1, 1, 1, 1)")
  ins_eval(2L, "amend", "pass", "f", "bp typed")
  sql_ok(con, "UPDATE analysis SET eval_id = 2, auto_verdict = 'pass' WHERE analysis_id = ?", x$a1)
  sql_refused(con, "UPDATE analysis SET eval_id = 1 WHERE analysis_id = ?", "lcqc:identity_frozen:", x$a1)
  sql_refused(con, "UPDATE analysis SET eval_id = NULL WHERE analysis_id = ?", "lcqc:identity_frozen:", x$a1)
  expect_error(ins_eval(2L, "evaluate", "pass", "f"), "UNIQUE")
  sql_refused(con, "INSERT INTO evaluation (eval_no, version_id, cause, auto_verdict, results_sha256, evaluated_at,
                    evaluated_by, lcqc_version) VALUES (1, ?, 'record', 'pass', ?, ?, 'u', '1.4.0')", "CHECK",
              v, strrep("f", 64), T)
  sql_refused(con, "UPDATE analysis_ident SET peak_no = 5", "lcqc:results_immutable:")
  sql_refused(con, "DELETE FROM analysis_ident", "lcqc:results_immutable:")
  sql_refused(con, "UPDATE evaluation SET reason = 'x'", "lcqc:results_immutable:")
  sql_refused(con, "UPDATE analysis SET batch_id = NULL WHERE analysis_id = ?", "lcqc:identity_frozen:", x$a1)
  sql_refused(con, "UPDATE analysis SET manifest_version = 0 WHERE analysis_id = ?", "lcqc:identity_frozen:", x$a1)
  sql_ok(con, "UPDATE analysis SET manifest_version = 2 WHERE analysis_id = ?", x$a1)
  #the named-peak view reads the current evaluation only (its identification row comes with evaluation 2)
  expect_identical(nrow(DBI::dbGetQuery(con, "SELECT * FROM v_analysis_peak_named")), 0L)
  sql_ok(con, "INSERT INTO analysis_ident (eval_id, peak_id, peak_no, n_candidates) VALUES (2, 1, 1, 1)")
  nv <- DBI::dbGetQuery(con, "SELECT * FROM v_analysis_peak_named")
  expect_identical(c(nv$eval_id, nv$peak_no), c(2L, 1L))
  expect_identical(c(nv$name, nv$lineage_uid), c("toluene", "L-t"))
  #groups
  sql_ok(con, "INSERT INTO replicate_group (column_id, method_version_id, n, members, stats_json, record_sha256,
               created_at, created_by) VALUES (?, ?, 2, '[]', '{}', ?, ?, 'u')", x$ids$columns[1], v, strrep("9", 64), T)
  sql_ok(con, "UPDATE analysis SET group_id = 1 WHERE analysis_id = ?", x$a1)
  sql_refused(con, "UPDATE analysis SET group_id = NULL WHERE analysis_id = ?", "lcqc:grouped:", x$a1)
  sql_refused(con, "UPDATE replicate_group SET stats_json = '{\"a\":1}'", "lcqc:identity_frozen:")
  sql_refused(con, "DELETE FROM replicate_group", "lcqc:no_delete:")
  sql_ok(con, "UPDATE replicate_group SET invalidated_at = ?, invalidated_by = 'u', invalid_reason = 'r'", T)
  sql_ok(con, "UPDATE analysis SET group_id = NULL WHERE analysis_id = ?", x$a1)
  sql_refused(con, "UPDATE replicate_group SET invalidated_at = NULL, invalid_reason = NULL", "lcqc:identity_frozen:")
  expect_identical(nrow(DBI::dbGetQuery(con, "PRAGMA foreign_key_check")), 0L)
})

test_that("migration 2: templates, lot specifications, signatories and lot property history", {
  x <- p3_schema_db()
  con <- x$con
  T <- x$T
  sql_ok(con, "INSERT INTO cert_template (name, created_at, created_by) VALUES ('LCQC default', ?, 'u')", T)
  sql_ok(con, "INSERT INTO cert_template_version (template_id, version_no, layout_json, created_at, created_by)
               VALUES (1, 1, '{}', ?, 'u')", T)
  sql_ok(con, "UPDATE cert_template_version SET layout_json = '{\"draft\":1}' WHERE tversion_id = 1")
  sql_ok(con, "UPDATE cert_template_version SET status = 'approved' WHERE tversion_id = 1")
  sql_refused(con, "UPDATE cert_template_version SET layout_json = '{\"a\":1}' WHERE tversion_id = 1",
              "lcqc:identity_frozen:")
  sql_refused(con, "INSERT INTO cert_template_version (template_id, version_no, status, layout_json, created_at,
                    created_by) VALUES (1, 2, 'approved', '{}', ?, 'u')", "lcqc:status_initial:", T)
  sql_ok(con, "INSERT INTO cert_template_version (template_id, version_no, layout_json, created_at, created_by)
               VALUES (1, 2, '{}', ?, 'u')", T)
  sql_refused(con, "UPDATE cert_template_version SET status = 'approved' WHERE tversion_id = 2", "UNIQUE")
  sql_refused(con, "DELETE FROM cert_template_version WHERE tversion_id = 2", "lcqc:no_delete:")
  sql_refused(con, "UPDATE cert_template_version SET status = 'draft' WHERE tversion_id = 1", "lcqc:status_change:")
  sql_ok(con, "INSERT INTO lot_spec_version (line_id, version_no, items_json, created_at, created_by)
               VALUES (?, 1, '[]', ?, 'u')", x$ids$line, T)
  sql_ok(con, "UPDATE lot_spec_version SET status = 'approved' WHERE lspec_id = 1")
  sql_refused(con, "UPDATE lot_spec_version SET min_columns = 1 WHERE lspec_id = 1", "lcqc:identity_frozen:")
  sql_ok(con, "INSERT INTO signatory (login, display_name, created_at, created_by) VALUES ('DOM\\qcm', 'A. Manager', ?, 'u')", T)
  sql_refused(con, "INSERT INTO signatory (login, display_name, created_at, created_by) VALUES ('dom\\QCM', 'B', ?, 'u')",
              "UNIQUE", T)
  sql_refused(con, "UPDATE signatory SET login = 'x'", "lcqc:identity_frozen:")
  sql_refused(con, "UPDATE signatory SET status = 'gone'", "lcqc:status_change:")
  sql_refused(con, "DELETE FROM signatory", "lcqc:no_delete:")
  #instrument qualification date and lot property dates are checked like other business dates
  sql_refused(con, "UPDATE instrument SET qualified_until = '31.12.2027'", "CHECK")
  #lot property history: an update and a delete each keep the old row
  sql_ok(con, "INSERT INTO lot_property (lot_id, name, value_num, updated_at, updated_by) VALUES (?, 'carbon_pct', 17.1, ?, 'u')",
         x$ids$lot, T)
  sql_ok(con, "UPDATE lot_property SET value_num = 17.4, method = 'CHN', updated_at = '2027-02-01T00:00:00.000Z',
               updated_by = 'v'")
  sql_ok(con, "DELETE FROM lot_property")
  h <- DBI::dbGetQuery(con, "SELECT * FROM lot_property_history ORDER BY rowid")
  expect_identical(h$change, c("update", "delete"))
  expect_identical(h$value_num, c(17.1, 17.4))
  expect_identical(h$method, c(NA, "CHN"))
  expect_identical(h$valid_from, c(T, "2027-02-01T00:00:00.000Z"))
  expect_identical(h$changed_by, c("v", NA))
  sql_refused(con, "UPDATE lot_property_history SET value_num = 1", "lcqc:results_immutable:")
  sql_refused(con, "DELETE FROM lot_property_history", "lcqc:results_immutable:")
})

test_that("migration 2: numbers, requests, certificates and v_certificate_basis", {
  x <- p3_schema_db()
  con <- x$con
  T <- x$T
  col <- x$ids$columns[1]
  sql_ok(con, "INSERT INTO cert_template (name, created_at, created_by) VALUES ('LCQC default', ?, 'u')", T)
  sql_ok(con, "INSERT INTO cert_template_version (template_id, version_no, layout_json, created_at, created_by)
               VALUES (1, 1, '{}', ?, 'u')", T)
  sql_ok(con, "INSERT INTO cert_number (kind, period, seq, number, reserved_at, reserved_by)
               SELECT 'column_certificate', '2027', COALESCE(MAX(seq), 0) + 1, 'CC-2027-00001', ?, 'u'
                 FROM cert_number WHERE kind = 'column_certificate' AND period = '2027'", T)
  sql_ok(con, "INSERT INTO cert_request (kind, number, column_id, tversion_id, langs, basis_json, requested_at,
               requested_by) VALUES ('column_certificate', 'CC-2027-00001', ?, 1, 'en', '{}', ?, 'tech')", col, T)
  sql_refused(con, "INSERT INTO cert_request (kind, number, revision, column_id, tversion_id, langs, basis_json,
                    requested_at, requested_by) VALUES ('column_certificate', 'CC-2027-00002', 0, ?, 1, 'en', '{}', ?,
                    'tech')", "UNIQUE", col, T)
  sql_refused(con, "INSERT INTO cert_request (kind, number, lot_id, tversion_id, langs, basis_json, requested_at,
                    requested_by, status) VALUES ('lot_certificate', 'LC-1', ?, 1, 'en', '{}', ?, 'tech', 'approved')",
              "lcqc:status_initial:", x$ids$lot, T)
  sql_refused(con, "UPDATE cert_request SET basis_json = '{\"x\":1}'", "lcqc:identity_frozen:")
  sql_refused(con, "UPDATE cert_request SET status = 'approved'", "CHECK")   #approval needs its document
  sql_refused(con, "INSERT INTO document (kind, file_sha256, status, column_id, issued_at, issued_by)
                    VALUES ('column_certificate', ?, 'void', ?, ?, 'u')", "lcqc:status_initial:",
              strrep("c", 64), col, T)
  sql_ok(con, "INSERT INTO archive_file (sha256, kind, rel_path, size_bytes, added_at, added_by)
               VALUES (?, 'document', 'documents/cc/x.pdf', 10, ?, 'u')", strrep("c", 64), T)
  sql_ok(con, "INSERT INTO document (kind, file_sha256, number, column_id, issued_at, issued_by)
               VALUES ('column_certificate', ?, 'CC-2027-00001', ?, ?, 'qcm')", strrep("c", 64), col, T)
  d <- DBI::dbGetQuery(con, "SELECT MAX(document_id) AS d FROM document")$d
  sql_ok(con, "UPDATE cert_request SET status = 'approved', decided_at = ?, decided_by = 'qcm', document_id = ?", T, d)
  sql_ok(con, "UPDATE cert_number SET document_id = ? WHERE number = 'CC-2027-00001'", d)
  sql_ok(con, "INSERT INTO evaluation (analysis_id, eval_no, version_id, cause, auto_verdict, results_sha256,
               evaluated_at, evaluated_by, lcqc_version) VALUES (?, 1, ?, 'record', 'pass', ?, ?, 'u', '1.4.0')",
         x$a1, x$ids$version, strrep("e", 64), T)
  sql_ok(con, "INSERT INTO certificate (document_id, request_id, tversion_id, requested_by, approved_by, approved_name,
               approved_at, self_approved, payload_json, payload_sha256, verify_code)
               VALUES (?, 1, 1, 'tech', 'qcm', 'A. Manager', ?, 0, '{}', ?, 'ABCD-EF01-23')", d, T, strrep("7", 64))
  sql_ok(con, "INSERT INTO certificate_test (document_id, seq, method_version_id, analysis_id, eval_id)
               VALUES (?, 1, ?, ?, 1)", d, x$ids$version, x$a1)
  sql_ok(con, "INSERT INTO certificate_file (document_id, lang, sha256, created_at, created_by) VALUES (?, 'en', ?, ?, 'qcm')",
         d, strrep("c", 64), T)
  sql_ok(con, "INSERT INTO document_link (document_id, entity, entity_id, role) VALUES (?, 'analysis', ?, 'subject')",
         d, x$a1)
  sql_refused(con, "UPDATE cert_number SET lapsed_at = ?, lapsed_reason = 'x' WHERE number = 'CC-2027-00001'",
              "lcqc:identity_frozen:", T)
  sql_refused(con, "DELETE FROM cert_number", "lcqc:no_delete:")
  sql_refused(con, "INSERT INTO document (kind, file_sha256, number, revision, column_id, issued_at, issued_by)
                    VALUES ('column_certificate', ?, 'CC-2027-00001', 1, ?, ?, 'qcm')", "UNIQUE",
              strrep("c", 64), col, T)
  sql_refused(con, "UPDATE certificate SET approved_name = 'X'", "lcqc:identity_frozen:")
  sql_refused(con, "DELETE FROM certificate_file", "lcqc:no_delete:")
  #the basis: the deciding analysis has no verdict yet -> changed
  basis <- function() DBI::dbGetQuery(con, "SELECT n_analyses_changed AS a, n_deciders_moved AS m,
                                                   n_properties_changed AS p FROM v_certificate_basis")
  expect_identical(unlist(basis()), c(a = 1L, m = 0L, p = 0L))
  sql_ok(con, "UPDATE analysis SET verdict = 'pass', verdict_source = 'auto' WHERE analysis_id = ?", x$a1)
  expect_identical(unlist(basis()), c(a = 0L, m = 0L, p = 0L))
  #a later test of the column saved without a retest relation moves the decider
  lcqc_db_write(x$db, function(con2, ctx) db_test_analysis(con2, ctx, column_id = col, verdict = "fail",
                                                           saved_at = "2027-03-01T00:00:00.000Z"))
  expect_identical(unlist(basis()), c(a = 0L, m = 1L, p = 0L))
  #void ends the basis view's interest; void is final
  sql_ok(con, "UPDATE document SET status = 'void', void_reason = 'wrong column' WHERE document_id = ?", d)
  expect_identical(nrow(basis()), 0L)
  sql_refused(con, "UPDATE document SET status = 'issued' WHERE document_id = ?", "lcqc:status_change:", d)
  expect_identical(nrow(DBI::dbGetQuery(con, "PRAGMA foreign_key_check")), 0L)
  expect_identical(DBI::dbGetQuery(con, "PRAGMA integrity_check")[[1]], "ok")
})

test_that("existing documents keep working under the document status triggers", {
  db <- local_test_db()
  ids <- db_test_seed(db)
  pdf <- tempfile(fileext = ".pdf")
  writeBin(charToRaw("%PDF-1.4 test"), pdf)
  d <- lcqc_db_add_document(db, pdf, kind = "other", column = ids$columns[1], title = "note")
  expect_false(is.null(d))
})

test_that("manifest version 2: version-1 records keep their hash, version 2 adds the evaluation", {
  x <- p3_schema_db()
  con <- x$con
  m1 <- lcqc_db_read(x$db, function(c) lcqc_record_manifest(c, x$a1))
  expect_setequal(names(jsonlite::fromJSON(m1)), .lcqc_manifest_fields)
  stored <- DBI::dbGetQuery(con, "SELECT record_sha256 FROM analysis WHERE analysis_id = ?", params = list(x$a1))[[1]]
  expect_identical(stored, lcqc_sha256(text = m1))
  expect_identical(.lcqc_manifest_fields_for(NA), .lcqc_manifest_fields)
  expect_error(.lcqc_manifest_fields_for(3L), "not known")
  #an evaluation and the move to version 2 (no rows: its results_sha256 is that of an empty evaluation, which the
  #full check recomputes)
  rs <- .lcqc_eval_results_sha256(NULL, NULL)
  sql_ok(con, "INSERT INTO evaluation (analysis_id, eval_no, version_id, cause, auto_verdict, results_sha256,
               evaluated_at, evaluated_by, lcqc_version) VALUES (?, 1, ?, 'record', 'pass', ?, ?, 'u', '1.4.0')",
         x$a1, x$ids$version, rs, x$T)
  sql_ok(con, "UPDATE analysis SET eval_id = 1, auto_verdict = 'pass', verdict_source = 'auto', injection_no = 2,
               manifest_version = 2 WHERE analysis_id = ?", x$a1)
  m2 <- jsonlite::fromJSON(lcqc_db_read(x$db, function(c) lcqc_record_manifest(c, x$a1)))
  expect_setequal(names(m2), .lcqc_manifest_fields_v2)
  expect_identical(m2$eval_results_sha256, rs)
  expect_identical(m2$injection_no, 2L)
  expect_identical(m2$auto_verdict, "pass")
  expect_null(m2$batch_uid)
  #the full check reports the stale hash, then accepts it after the rehash
  ck <- lcqc_db_check(x$db, "full")
  expect_identical(ck$problems$object[ck$problems$check == "records"], paste("analysis", x$a1))
  lcqc_db_write(x$db, function(c, ctx) .lcqc_db_record_rehash(c, ctx, x$a1))
  ck <- lcqc_db_check(x$db, "full")
  expect_identical(nrow(ck$problems[ck$problems$check %in% c("records", "groups"), ]), 0L)
})

test_that("group record hashes: computed from the manifest, recomputed, checked by the full check", {
  x <- p3_schema_db()
  con <- x$con
  sql_ok(con, "INSERT INTO replicate_group (column_id, method_version_id, n, members, stats_json, record_sha256,
               created_at, created_by) VALUES (?, ?, 2, '[\"a\",\"b\"]', '{\"rt\":1.5}', ?, ?, 'u')",
         x$ids$columns[1], x$ids$version, strrep("0", 64), x$T)
  r <- lcqc_db_write(x$db, function(c, ctx) .lcqc_db_group_rehash(c, ctx, 1))
  expect_true(r$changed)
  j <- jsonlite::fromJSON(lcqc_db_read(x$db, function(c) .lcqc_group_manifest(c, 1)))
  expect_setequal(names(j), .lcqc_group_manifest_fields)
  expect_null(j$verdict)
  expect_identical(j$members, "[\"a\",\"b\"]")
  ck <- lcqc_db_check(x$db, "full")
  expect_identical(nrow(ck$problems[ck$problems$check == "groups", ]), 0L)
  expect_identical(ck$summary$status[ck$summary$check == "groups"], "ok")
  #a verdict changed outside LCQC is reported
  sql_ok(con, "UPDATE replicate_group SET verdict = 'pass'")
  ck <- lcqc_db_check(x$db, "full")
  expect_identical(ck$problems$object[ck$problems$check == "groups"], "replicate group 1")
  expect_true(lcqc_db_write(x$db, function(c, ctx) .lcqc_db_group_rehash(c, ctx, 1))$changed)
  expect_db_error(lcqc_db_read(x$db, function(c) .lcqc_group_manifest(c, 99)), "lcqc_db_not_found")
})

test_that("evaluation results hash: canonical, order-independent, sensitive to every field", {
  id <- data.frame(peak_id = c(2, 1), uid = c("u2", "u1"), peak_no = c(3L, 1L), n_candidates = c(1L, 2L),
                   flag = c(NA, "ambiguous"))
  sp <- data.frame(spec_id = c(1, 2), value = c(15000.4, NA), value_printed = c("15000", NA), limit_lower = c(12000, NA),
                   limit_upper = c(NA, 1.3), pass = c(1L, NA), problem = c(NA, "ambiguous"), detail = NA)
  h <- .lcqc_eval_results_sha256(id, sp)
  expect_match(h, "^[0-9a-f]{64}$")
  expect_identical(.lcqc_eval_results_sha256(id[2:1, ], sp[2:1, ]), h)
  sp2 <- sp
  sp2$value_printed[1] <- "15001"
  expect_false(identical(.lcqc_eval_results_sha256(id, sp2), h))
  id2 <- id
  id2$flag[2] <- "resolved"
  expect_false(identical(.lcqc_eval_results_sha256(id2, sp), h))
  expect_false(identical(.lcqc_eval_results_sha256(NULL, NULL), h))
  #ids are used when there is no uid
  expect_false(identical(.lcqc_eval_results_sha256(id[, -2], sp), h))
})
