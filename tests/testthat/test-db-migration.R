#Schema versions and migrations (spec 1.6)

#An injected migration 2: a new table, a new column and an R backfill.
test_migration_2 <- function(sql = NULL) {
  list(version = 2L, name = "0002_test", min_reader = 1L,
       sql = sql %||% c("CREATE TABLE zz_new (id INTEGER PRIMARY KEY, x TEXT)",
                        "ALTER TABLE lc_column ADD COLUMN zz_flag INTEGER"),
       r = function(con) DBI::dbExecute(con, "UPDATE lc_column SET zz_flag = 1"))
}

test_that("an injected migration 2: snapshot first, data kept, schema_version rows, one migrate event", {
  db <- local_test_db()
  ids <- db_test_seed(db)
  local_mocked_bindings(LCQC_DB_SCHEMA = 2L)
  migs <- c(.lcqc_db_migrations, list(test_migration_2()))
  st <- lcqc_db_status(db$path)
  expect_identical(st$state, "upgrade")
  old <- lcqc_db_open(db$path, actor = test_db_actor())
  expect_true(old$readonly)
  expect_identical(old$readonly_reason, "upgrade")
  expect_error(lcqc_db_write(old, function(con, ctx) NULL), class = "lcqc_db_readonly")
  up <- lcqc_db_upgrade(old, migrations = migs)
  expect_identical(attr(up, "applied")$version, 2L)
  expect_identical(up$schema, 2L)
  expect_false(up$readonly)
  #the snapshot passed its integrity check and stays
  snap <- list.files(db$backups, pattern = "^before-schema-2-.*\\.sqlite$", full.names = TRUE)
  expect_length(snap, 1L)
  expect_identical(.lcqc_db_with_con(snap, rw = FALSE, function(con) {
    c(DBI::dbGetQuery(con, "PRAGMA integrity_check")[[1]], DBI::dbGetQuery(con, "PRAGMA user_version")[[1]])
  }), c("ok", "1"))
  sv <- lcqc_db_read(up, function(con) DBI::dbGetQuery(con, "SELECT * FROM schema_version ORDER BY version"))
  expect_identical(sv$version, 1:2)
  expect_identical(sv$name, c("0001_init", "0002_test"))
  expect_identical(sv$backup_file[2], paste0("lcqc-backups/", basename(snap)))
  data <- lcqc_db_read(up, function(con) DBI::dbGetQuery(con, "SELECT serial, zz_flag FROM lc_column ORDER BY serial"))
  expect_identical(data$serial, c("C18-0001", "C18-0002", "C18-0003"))
  expect_identical(data$zz_flag, c(1L, 1L, 1L))
  ev <- lcqc_db_read(up, function(con) DBI::dbGetQuery(con, "SELECT * FROM event WHERE action = 'migrate'"))
  expect_identical(nrow(ev), 1L)
  d <- jsonlite::fromJSON(ev$detail)
  expect_identical(c(d$from, d$to), c(1L, 2L))
  expect_identical(d$steps, "0002_test")
  expect_identical(lcqc_db_read(up, .lcqc_db_chain_verify)$problem, character())
  expect_identical(lcqc_db_status(db$path)$state, "ok")
  #nothing left to do: a second upgrade changes nothing
  again <- lcqc_db_upgrade(up, migrations = migs)
  expect_identical(nrow(attr(again, "applied")), 0L)
})

test_that("a failing migration rolls everything back to schema 1; the snapshot stays", {
  db <- local_test_db()
  db_test_seed(db)
  local_mocked_bindings(LCQC_DB_SCHEMA = 2L)
  bad <- test_migration_2(sql = c("CREATE TABLE zz_new (id INTEGER PRIMARY KEY)", "ALTER TABLE no_such_table ADD x"))
  old <- lcqc_db_open(db$path, actor = test_db_actor())
  n_ev <- nrow(lcqc_db_read(old, function(con) DBI::dbGetQuery(con, "SELECT * FROM event")))
  expect_error(lcqc_db_upgrade(old, migrations = c(.lcqc_db_migrations, list(bad))), "no such table")
  st <- lcqc_db_status(db$path)
  expect_identical(st$schema, 1L)
  expect_identical(st$state, "upgrade")
  tabs <- lcqc_db_read(old, function(con) DBI::dbListTables(con))
  expect_false("zz_new" %in% tabs)
  expect_identical(nrow(lcqc_db_read(old, function(con) DBI::dbGetQuery(con, "SELECT * FROM event"))), n_ev)
  expect_length(list.files(db$backups, pattern = "^before-schema-2-"), 1L)
})

test_that("read-only file needing an upgrade: state upgrade, read-only, upgrade refused", {
  db <- local_test_db()
  local_mocked_bindings(LCQC_DB_SCHEMA = 2L, .lcqc_db_can_write = function(path) FALSE)
  st <- lcqc_db_status(db$path)
  expect_identical(st$state, "upgrade")
  expect_false(st$writable)
  ro <- lcqc_db_open(db$path, actor = test_db_actor())
  expect_true(ro$readonly)
  expect_false(ro$rw)
  expect_error(lcqc_db_upgrade(ro, migrations = c(.lcqc_db_migrations, list(test_migration_2()))),
               class = "lcqc_db_readonly")
  expect_identical(lcqc_db_status(db$path)$schema, 1L)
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
  local_mocked_bindings(LCQC_DB_SCHEMA = 2L)
  migs <- c(.lcqc_db_migrations, list(test_migration_2()))
  a <- lcqc_db_open(db$path, actor = test_db_actor("DOM\\a"))
  b <- lcqc_db_open(db$path, actor = test_db_actor("DOM\\b"))
  #a session opened at schema 1 before the upgrade (state ok under schema 1)
  local({
    local_mocked_bindings(LCQC_DB_SCHEMA = 1L)
    old_session <<- lcqc_db_open(db$path, actor = test_db_actor("DOM\\old"))
  })
  expect_false(old_session$readonly)
  lcqc_db_upgrade(a, migrations = migs)
  #b checked the status before a's upgrade: its status check is stale, the re-read inside the lock stops it
  real_status <- lcqc_db_status
  local_mocked_bindings(lcqc_db_status = function(path, timeout = 3) {
    st <- real_status(path, timeout)
    st$schema <- 1L
    st
  })
  rb <- lcqc_db_upgrade(b, migrations = migs)
  expect_identical(nrow(attr(rb, "applied")), 0L)
  sv <- lcqc_db_read(a, function(con) DBI::dbGetQuery(con, "SELECT version FROM schema_version"))
  expect_identical(sv$version, 1:2)
  ev <- lcqc_db_read(a, function(con) DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM event WHERE action = 'migrate'"))
  expect_identical(ev$n, 1L)
  #the session opened before the upgrade is refused at its next write
  expect_error(lcqc_db_write(old_session, function(con, ctx) .lcqc_db_log(con, ctx, "database", NULL, "check")),
               class = "lcqc_db_newer")
})
