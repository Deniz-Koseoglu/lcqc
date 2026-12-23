#Package functions added for the app's Settings and Lots pages (WP3): lcqc_db_info(), lcqc_db_backup_settings(),
#lcqc_db_lot() and the multi-serial column filter of lcqc_db_list().

test_that("lcqc_db_info() gives sizes, counts, meta and the snapshot files", {
  db <- local_test_db()
  ids <- db_test_seed(db)
  info <- lcqc_db_info(db)
  expect_identical(info$uid, db$uid)
  expect_gt(info$file_size, 0)
  expect_identical(info$counts$columns, 3)
  expect_identical(info$counts$products, 1)
  expect_identical(info$counts$attention, 0)
  expect_identical(info$meta$it_backup, "0")
  expect_identical(nrow(info$snapshots), 0L)
  file.copy(db$path, file.path(db$backups, "lcqc-2026-12-01.sqlite"))
  file.copy(db$path, file.path(db$backups, "before-schema-2-20261201T101010Z.sqlite"))
  s <- lcqc_db_info(db)$snapshots
  expect_setequal(s$kind, c("daily", "before_schema"))
})

test_that("lcqc_db_backup_settings() writes meta values with one event; refuses the database folder and bad intervals", {
  db <- local_test_db()
  target <- withr::local_tempdir()
  ch <- lcqc_db_backup_settings(db, target = target, every_days = 3, it_backup = TRUE)
  expect_setequal(names(ch), c("backup_target", "backup_every_days", "it_backup"))
  m <- lcqc_db_info(db, snapshots = FALSE)$meta
  expect_identical(m$backup_every_days, "3")
  expect_identical(m$it_backup, "1")
  expect_identical(m$backup_target, gsub("\\\\", "/", target))
  ev <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT action, detail FROM event WHERE entity = 'database'
                                                             AND action = 'update'"))
  expect_identical(nrow(ev), 1L)
  #nothing changed: no event
  expect_length(lcqc_db_backup_settings(db, every_days = 3), 0)
  #removing the target
  lcqc_db_backup_settings(db, target = "")
  expect_null(lcqc_db_info(db, snapshots = FALSE)$meta$backup_target)
  expect_db_error(lcqc_db_backup_settings(db, target = db$dir), "lcqc_db_rule", "backup_target")
  expect_db_error(lcqc_db_backup_settings(db, every_days = 0), "lcqc_db_rule", "backup_every_days")
  ro <- lcqc_db_open(db$path, readonly = TRUE, actor = test_db_actor())
  expect_error(lcqc_db_backup_settings(ro, it_backup = FALSE), class = "lcqc_db_readonly")
})

test_that("lcqc_db_lot() returns the lot with properties, documents, child lots, products and columns", {
  db <- local_test_db()
  ids <- db_test_seed(db)
  lcqc_db_lot_save(db, list(lot_number = "L-001"), id = ids$lot,
                   properties = data.frame(name = "Carbon load", value_num = 17.2, unit = "%"))
  child <- lcqc_db_lot_save(db, list(lot_number = "L-001-P1", parent_lot = ids$lot, kind = "packing"))
  lcqc_db_columns_add(db, "C18-0010", ids$product, child)
  x <- lcqc_db_lot(db, "L-001")
  expect_identical(x$lot$lot_number, "L-001")
  expect_identical(x$properties$name, "Carbon load")
  expect_equal(x$properties$value_num, 17.2)
  expect_identical(x$children$lot_number, "L-001-P1")
  expect_identical(x$products$n_columns, 4L)
  expect_setequal(x$columns$serial, c("C18-0001", "C18-0002", "C18-0003", "C18-0010"))
  expect_identical(nrow(x$documents), 0L)
  expect_error(lcqc_db_lot(db, "nope"), class = "lcqc_db_not_found")
})

test_that("lcqc_db_list(): the serial filter takes several serial numbers", {
  db <- local_test_db()
  db_test_seed(db)
  x <- lcqc_db_list(db, "column", filters = list(serial = c("c18-0001", "C18\u20130003", "nope")))
  expect_setequal(x$serial, c("C18-0001", "C18-0003"))
  expect_identical(nrow(lcqc_db_list(db, "column", filters = list(serial = character()))), 0L)
  expect_identical(lcqc_db_list(db, "column", filters = list(serial = "C18-0002"))$serial, "C18-0002")
})
