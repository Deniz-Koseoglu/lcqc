#Schema of the LCQC database (migration 1 = section 1.2 of design/phase2_database_spec.md): creation, PRAGMAs,
#objects, seeds, triggers and their lcqc:<code>: prefixes, status triggers, *_key uniqueness, date checks, folders.

test_that("a new database has every table, index, trigger, view and seed row of migration 1", {
  db <- local_test_db()
  expect_s3_class(db, "lcqc_db")
  expect_false(db$readonly)
  expect_identical(db$state, "ok")
  expect_identical(db$schema, 1L)
  objs <- lcqc_db_read(db, function(con) {
    DBI::dbGetQuery(con, "SELECT type, name FROM sqlite_master WHERE sql IS NOT NULL ORDER BY type, name")
  })
  #every CREATE statement of the migration is in the file, nothing else
  created <- regmatches(.lcqc_db_sql_0001, regexpr("CREATE (UNIQUE )?(TABLE|INDEX|TRIGGER|VIEW) [a-z_0-9]+",
                                                    .lcqc_db_sql_0001))
  created <- sub("^CREATE (UNIQUE )?(TABLE|INDEX|TRIGGER|VIEW) ", "", created)
  expect_setequal(objs$name, created)
  tables <- c("meta", "schema_version", "status_transition", "event", "product_line", "test_method",
              "method_version", "product", "lot", "lot_property", "lc_column", "shipment", "instrument", "test_mix",
              "archive_file", "analysis", "analysis_raw_file", "analysis_peak", "analysis_result", "analysis_trace",
              "document", "document_link")
  expect_setequal(objs$name[objs$type == "table"], tables)
  expect_setequal(objs$name[objs$type == "view"], c("v_analysis_current", "v_column_latest"))
  expect_identical(sum(objs$type == "trigger"), 41L)
  expect_true(all(c("ux_analysis_file", "ux_method_one_approved", "ux_shipment_open", "ux_doc_number",
                    "ix_event_entity", "ix_column_hardware", "ix_result_metric") %in% objs$name))
  seeds <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT * FROM status_transition"))
  expect_identical(nrow(seeds), 44L)
  expect_true(all(seeds$mode %in% lcqc_db_codes()$transition_mode))
  expect_true(all(seeds$to_status[seeds$entity == "column"] %in% lcqc_db_codes()$column_status))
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
  expect_identical(as.integer(pr$uv), 1L)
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
  expect_identical(x$sv$version, 1L)
  expect_identical(x$sv$name, "0001_init")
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
  expect_identical(lcqc_db_read(db, function(con) nrow(DBI::dbGetQuery(con, "SELECT * FROM schema_version"))), 1L)
})

test_that("every trigger message starts with lcqc:<code>:", {
  db <- local_test_db()
  trg <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT name, sql FROM sqlite_master WHERE type = 'trigger'"))
  msgs <- regmatches(trg$sql, regexpr("RAISE\\(ABORT, '[^']*'", trg$sql))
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
