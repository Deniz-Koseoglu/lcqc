#Schema versions and migrations (Phase 2 spec 1.6; Phase 3 spec 1.6 and 9: the 1.3.0 fixture upgraded to schema 2, and
#with LCQC 1.5.0 to schema 3)

#An injected migration 4 (one after this LCQC's last, schema 3): a new table, a new column and an R backfill.
test_migration_2 <- function(sql = NULL) {
  list(version = 4L, name = "0004_test", min_reader = 1L,
       sql = sql %||% c("CREATE TABLE zz_new (id INTEGER PRIMARY KEY, x TEXT)",
                        "ALTER TABLE lc_column ADD COLUMN zz_flag INTEGER"),
       r = function(con) DBI::dbExecute(con, "UPDATE lc_column SET zz_flag = 1"))
}

test_that("an injected migration 4: snapshot first, data kept, schema_version rows, one migrate event", {
  db <- local_test_db()
  ids <- db_test_seed(db)
  local_mocked_bindings(LCQC_DB_SCHEMA = 4L)
  migs <- c(.lcqc_db_migrations, list(test_migration_2()))
  st <- lcqc_db_status(db$path)
  expect_identical(st$state, "upgrade")
  old <- lcqc_db_open(db$path, actor = test_db_actor())
  expect_true(old$readonly)
  expect_identical(old$readonly_reason, "upgrade")
  expect_error(lcqc_db_write(old, function(con, ctx) NULL), class = "lcqc_db_readonly")
  up <- lcqc_db_upgrade(old, migrations = migs)
  expect_identical(attr(up, "applied")$version, 4L)
  expect_identical(up$schema, 4L)
  expect_false(up$readonly)
  #the snapshot passed its integrity check and stays
  snap <- list.files(db$backups, pattern = "^before-schema-4-.*\\.sqlite$", full.names = TRUE)
  expect_length(snap, 1L)
  expect_identical(.lcqc_db_with_con(snap, rw = FALSE, function(con) {
    c(DBI::dbGetQuery(con, "PRAGMA integrity_check")[[1]], DBI::dbGetQuery(con, "PRAGMA user_version")[[1]])
  }), c("ok", "3"))
  sv <- lcqc_db_read(up, function(con) DBI::dbGetQuery(con, "SELECT * FROM schema_version ORDER BY version"))
  expect_identical(sv$version, 1:4)
  expect_identical(sv$name, c("0001_init", "0002_certificates", "0003_instrument_dispersion", "0004_test"))
  expect_identical(sv$backup_file[4], paste0("lcqc-backups/", basename(snap)))
  data <- lcqc_db_read(up, function(con) DBI::dbGetQuery(con, "SELECT serial, zz_flag FROM lc_column ORDER BY serial"))
  expect_identical(data$serial, c("C18-0001", "C18-0002", "C18-0003"))
  expect_identical(data$zz_flag, c(1L, 1L, 1L))
  ev <- lcqc_db_read(up, function(con) DBI::dbGetQuery(con, "SELECT * FROM event WHERE action = 'migrate'"))
  expect_identical(nrow(ev), 1L)
  d <- jsonlite::fromJSON(ev$detail)
  expect_identical(c(d$from, d$to), c(3L, 4L))
  expect_identical(d$steps, "0004_test")
  expect_identical(lcqc_db_read(up, .lcqc_db_chain_verify)$problem, character())
  expect_identical(lcqc_db_status(db$path)$state, "ok")
  #nothing left to do: a second upgrade changes nothing
  again <- lcqc_db_upgrade(up, migrations = migs)
  expect_identical(nrow(attr(again, "applied")), 0L)
})

test_that("a failing migration rolls everything back to schema 3; the snapshot stays", {
  db <- local_test_db()
  db_test_seed(db)
  local_mocked_bindings(LCQC_DB_SCHEMA = 4L)
  bad <- test_migration_2(sql = c("CREATE TABLE zz_new (id INTEGER PRIMARY KEY)", "ALTER TABLE no_such_table ADD x"))
  old <- lcqc_db_open(db$path, actor = test_db_actor())
  n_ev <- nrow(lcqc_db_read(old, function(con) DBI::dbGetQuery(con, "SELECT * FROM event")))
  expect_error(lcqc_db_upgrade(old, migrations = c(.lcqc_db_migrations, list(bad))), "no such table")
  st <- lcqc_db_status(db$path)
  expect_identical(st$schema, 3L)
  expect_identical(st$state, "upgrade")
  tabs <- lcqc_db_read(old, function(con) DBI::dbListTables(con))
  expect_false("zz_new" %in% tabs)
  expect_identical(nrow(lcqc_db_read(old, function(con) DBI::dbGetQuery(con, "SELECT * FROM event"))), n_ev)
  expect_length(list.files(db$backups, pattern = "^before-schema-4-"), 1L)
})

test_that("read-only file needing an upgrade: state upgrade, read-only, upgrade refused", {
  db <- local_test_db()
  local_mocked_bindings(LCQC_DB_SCHEMA = 4L, .lcqc_db_can_write = function(path) FALSE)
  st <- lcqc_db_status(db$path)
  expect_identical(st$state, "upgrade")
  expect_false(st$writable)
  ro <- lcqc_db_open(db$path, actor = test_db_actor())
  expect_true(ro$readonly)
  expect_false(ro$rw)
  expect_error(lcqc_db_upgrade(ro, migrations = c(.lcqc_db_migrations, list(test_migration_2()))),
               class = "lcqc_db_readonly")
  expect_identical(lcqc_db_status(db$path)$schema, 3L)
})

test_that("newer schema with min_reader 1 opens read-only; min_reader above this LCQC is refused", {
  db <- local_test_db()
  con <- raw_db_con(db$path)
  DBI::dbExecute(con, "PRAGMA user_version = 99")
  nw <- lcqc_db_open(db$path, actor = test_db_actor())
  expect_identical(c(nw$state, nw$readonly_reason), c("newer", "newer"))
  expect_error(lcqc_db_upgrade(nw), class = "lcqc_db_readonly")
  DBI::dbExecute(con, "UPDATE meta SET value = '99' WHERE key = 'min_reader_schema'")
  expect_identical(lcqc_db_status(db$path)$state, "too_new")
  expect_error(lcqc_db_open(db$path), class = "lcqc_db_too_new")
})

test_that("concurrent upgrades apply the migration once; an old session cannot write after the upgrade", {
  db <- local_test_db()
  db_test_seed(db)
  local_mocked_bindings(LCQC_DB_SCHEMA = 4L)
  migs <- c(.lcqc_db_migrations, list(test_migration_2()))
  a <- lcqc_db_open(db$path, actor = test_db_actor("DOM\\a"))
  b <- lcqc_db_open(db$path, actor = test_db_actor("DOM\\b"))
  #a session opened at schema 3 before the upgrade (state ok under schema 3)
  local({
    local_mocked_bindings(LCQC_DB_SCHEMA = 3L)
    old_session <<- lcqc_db_open(db$path, actor = test_db_actor("DOM\\old"))
  })
  expect_false(old_session$readonly)
  lcqc_db_upgrade(a, migrations = migs)
  #b checked the status before a's upgrade: its status check is stale, the re-read inside the lock stops it
  real_status <- lcqc_db_status
  local_mocked_bindings(lcqc_db_status = function(path, timeout = 3) {
    st <- real_status(path, timeout)
    st$schema <- 3L
    st
  })
  rb <- lcqc_db_upgrade(b, migrations = migs)
  expect_identical(nrow(attr(rb, "applied")), 0L)
  sv <- lcqc_db_read(a, function(con) DBI::dbGetQuery(con, "SELECT version FROM schema_version"))
  expect_identical(sv$version, 1:4)
  ev <- lcqc_db_read(a, function(con) DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM event WHERE action = 'migrate'"))
  expect_identical(ev$n, 1L)
  #the session opened before the upgrade is refused at its next write
  expect_error(lcqc_db_write(old_session, function(con, ctx) .lcqc_db_log(con, ctx, "database", NULL, "check")),
               class = "lcqc_db_newer")
})

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Phase 3: a database written by LCQC 1.3.0 (fixtures/db/db-1.3.0.sqlite, made by fixtures/db/make_db_1.3.0.R)
#upgraded to schema 2 by migration 0002_certificates (and to schema 3 by 0003_instrument_dispersion, LCQC 1.5.0).
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#A copy of the 1.3.0 fixture in a temporary database folder. Returns its path.
local_db_130 <- function(env = parent.frame()) {
  skip_if_no_db()
  src <- db_fixture("db-1.3.0.sqlite")
  testthat::skip_if_not(file.exists(src), "fixtures/db/db-1.3.0.sqlite not made yet (make_db_1.3.0.R)")
  dir <- file.path(withr::local_tempdir(pattern = "lcqc130", .local_envir = env), "LCQC Database")
  dir.create(file.path(dir, "lcqc-archive"), recursive = TRUE)
  dir.create(file.path(dir, "lcqc-backups"))
  stopifnot(file.copy(src, file.path(dir, "lcqc.sqlite")))
  file.path(dir, "lcqc.sqlite")
}

#Every record hash of a database against its manifest: the ids whose stored hash differs.
bad_record_hashes <- function(db) {
  lcqc_db_read(db, function(con) {
    rows <- .lcqc_manifest_rows(con)
    stored <- DBI::dbGetQuery(con, "SELECT analysis_id, record_sha256 FROM analysis")
    h <- lcqc_sha256(text = vapply(seq_len(nrow(rows)), function(i) .lcqc_manifest_json(rows[i, , drop = FALSE]), ""))
    rows$analysis_id[h != stored$record_sha256[match(rows$analysis_id, stored$analysis_id)]]
  })
}

test_that("the 1.3.0 fixture is a schema-1 database with records; it opens for upgrade", {
  path <- local_db_130()
  st <- lcqc_db_status(path)
  expect_identical(c(st$schema, st$state), c("1", "upgrade"))
  old <- lcqc_db_open(path, actor = test_db_actor())
  expect_identical(old$readonly_reason, "upgrade")
  n <- lcqc_db_read(old, function(con) DBI::dbGetQuery(con, "SELECT (SELECT COUNT(*) FROM analysis) AS a,
                                                                    (SELECT COUNT(*) FROM lc_column) AS c"))
  expect_gte(n$a, 8L)
  expect_identical(n$c, 8L)
  #the record check reads a schema-1 database with manifest version 1
  expect_identical(bad_record_hashes(old), integer())
})

test_that("upgrading the 1.3.0 fixture keeps the data, every record hash and the event chain; company_tz is set", {
  path <- local_db_130()
  old <- lcqc_db_open(path, actor = test_db_actor())
  snap_before <- lcqc_db_read(old, function(con) {
    list(analysis = DBI::dbGetQuery(con, "SELECT analysis_id, uid, verdict, record_sha256, invalidated_at, retest_of,
                                          reprocess_of FROM analysis ORDER BY analysis_id"),
         columns = DBI::dbGetQuery(con, "SELECT column_id, serial, status FROM lc_column ORDER BY column_id"),
         events = DBI::dbGetQuery(con, "SELECT event_id, hash FROM event ORDER BY event_id"),
         documents = DBI::dbGetQuery(con, "SELECT document_id, status FROM document"))
  })
  up <- lcqc_db_upgrade(old)
  expect_identical(attr(up, "applied")$name, c("0002_certificates", "0003_instrument_dispersion"))
  expect_identical(up$schema, 3L)
  expect_false(up$readonly)
  after <- lcqc_db_read(up, function(con) {
    list(analysis = DBI::dbGetQuery(con, "SELECT analysis_id, uid, verdict, record_sha256, invalidated_at, retest_of,
                                          reprocess_of FROM analysis ORDER BY analysis_id"),
         columns = DBI::dbGetQuery(con, "SELECT column_id, serial, status FROM lc_column ORDER BY column_id"),
         events = DBI::dbGetQuery(con, "SELECT event_id, hash FROM event ORDER BY event_id"),
         documents = DBI::dbGetQuery(con, "SELECT document_id, status FROM document"),
         mv = DBI::dbGetQuery(con, "SELECT DISTINCT manifest_version FROM analysis")$manifest_version,
         meta = DBI::dbGetQuery(con, "SELECT key, value FROM meta"),
         new_cols = DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM analysis WHERE eval_id IS NOT NULL
                                          OR batch_id IS NOT NULL OR verdict_source IS NOT NULL")$n)
  })
  expect_identical(after$analysis, snap_before$analysis)
  expect_identical(after$columns, snap_before$columns)
  expect_identical(after$documents, snap_before$documents)
  expect_identical(after$events[seq_len(nrow(snap_before$events)), ], snap_before$events)
  expect_identical(nrow(after$events), nrow(snap_before$events) + 1L)
  expect_identical(after$mv, 1L)
  expect_identical(after$new_cols, 0L)
  meta <- stats::setNames(after$meta$value, after$meta$key)
  expect_true(meta[["company_tz"]] %in% OlsonNames())
  expect_identical(meta[["min_reader_schema"]], "1")
  expect_identical(meta[["cert_format_column"]], "CC-{YYYY}-{#####}")
  #every v1 record hash verifies, the chain verifies, the full check finds nothing in the records
  expect_identical(bad_record_hashes(up), integer())
  expect_identical(lcqc_db_read(up, .lcqc_db_chain_verify)$problem, character())
  ck <- lcqc_db_check(up, "full")
  expect_identical(nrow(ck$problems[ck$problems$check %in% c("sqlite", "chain", "records", "groups"), ]), 0L)
  #the upgraded database is written to as usual
  ids <- lcqc_db_read(up, function(con) DBI::dbGetQuery(con, "SELECT column_id FROM lc_column WHERE serial = 'C18-0005'"))
  rec <- db_rec(up, ids$column_id)
  expect_identical(bad_record_hashes(up), integer())
  #(schema 3: the instrument's extra-column values; none yet after the upgrade)
  cols <- lcqc_db_read(up, function(con) DBI::dbGetQuery(con, "PRAGMA table_info(instrument)")$name)
  expect_true(all(c("ec_volume_ul", "ec_variance_ul2", "ec_flow_ml_min", "ec_measured_on") %in% cols))
})

test_that("schema 3: an instrument's extra-column values are saved, checked, kept in its history and read back", {
  db <- local_test_db()
  id <- lcqc_db_register_save(db, "instrument", list(name = "HPLC-1", ec_volume_ul = 12.5, ec_variance_ul2 = 4.2,
                                                      ec_flow_ml_min = 1, ec_measured_on = "2026-12-20"))
  v <- lcqc_db_instrument_dispersion(db, "HPLC-1")
  expect_identical(c(v$ec_vol, v$ec_var, v$flow), c(12.5, 4.2, 1))
  expect_identical(v$measured_on, "2026-12-20")
  expect_identical(v$instrument_id, as.numeric(id))
  #(an instrument without a variance has none to give; a volume alone is not enough)
  id2 <- lcqc_db_register_save(db, "instrument", list(name = "HPLC-2", ec_volume_ul = 10))
  expect_null(lcqc_db_instrument_dispersion(db, id2))
  #a negative value, a flow rate of zero and a bad date are refused
  expect_error(lcqc_db_register_save(db, "instrument", list(ec_variance_ul2 = -1), id = id), class = "lcqc_db_rule")
  expect_error(lcqc_db_register_save(db, "instrument", list(ec_flow_ml_min = 0), id = id), class = "lcqc_db_rule")
  expect_error(lcqc_db_register_save(db, "instrument", list(ec_measured_on = "20.12.2026"), id = id), class = "lcqc_db_rule")
  #zero is allowed (a negligible volume); a blank clears the variance, and the change is in the history
  lcqc_db_register_save(db, "instrument", list(ec_volume_ul = 0), id = id)
  expect_identical(lcqc_db_instrument_dispersion(db, id)$ec_vol, 0)
  lcqc_db_register_save(db, "instrument", list(ec_variance_ul2 = ""), id = id)
  expect_null(lcqc_db_instrument_dispersion(db, id))
  h <- lcqc_db_history(db, "instrument", id)
  expect_true(any(grepl("ec_variance_ul2", h$detail, fixed = TRUE) & h$action == "update"))
})

test_that("schema 3: a database not yet upgraded has no extra-column values and refuses to store them", {
  db <- local_test_db()
  id <- lcqc_db_register_save(db, "instrument", list(name = "HPLC-1"))
  #(the same database as a schema-2 one: the read gives nothing, a write of the values is refused)
  local_mocked_bindings(.lcqc_con_schema = function(con) 2L)
  expect_null(lcqc_db_instrument_dispersion(db, id))
  expect_error(lcqc_db_register_save(db, "instrument", list(ec_variance_ul2 = 4), id = id), class = "lcqc_db_rule")
  expect_no_error(lcqc_db_register_save(db, "instrument", list(model = "Nexera"), id = id))
})

test_that("WP0: LCQC 1.3.0 opens the upgraded database read-only and does not check its record hashes", {
  path <- local_db_130()
  up <- lcqc_db_upgrade(lcqc_db_open(path, actor = test_db_actor()))
  #a version-2 record, which 1.3.0 cannot verify
  lcqc_db_write(up, function(con, ctx) {
    DBI::dbExecute(con, "UPDATE analysis SET manifest_version = 2, auto_verdict = 'pass' WHERE analysis_id = 1")
    .lcqc_db_record_rehash(con, ctx, 1)
  })
  local_mocked_bindings(LCQC_DB_SCHEMA = 1L)
  st <- lcqc_db_status(path)
  expect_identical(st$state, "newer")
  old <- lcqc_db_open(path, actor = test_db_actor())
  expect_true(old$readonly)
  expect_identical(old$readonly_reason, "newer")
  ck <- lcqc_db_check(old, "full")
  rec <- ck$problems[ck$problems$check %in% c("records", "groups"), ]
  expect_identical(rec$severity, c("info", "info"))
  expect_identical(rec$detail, rep("made by a newer LCQC: not checked", 2))
  expect_false(any(ck$problems$severity == "error" & ck$problems$check %in% c("records", "groups", "chain")))
  expect_false(ck$logged)
})
