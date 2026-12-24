#Registry import from CSV and Excel (spec 4.9)

#Write lines as a file with the given encoding (bytes), optionally with a UTF-8 byte-order mark.
write_bytes <- function(lines, file, encoding = "UTF-8", bom = FALSE) {
  txt <- paste0(paste(lines, collapse = "\r\n"), "\r\n")
  b <- if (encoding == "UTF-8") charToRaw(enc2utf8(txt)) else iconv(txt, "UTF-8", encoding, toRaw = TRUE)[[1]]
  if (bom) b <- c(as.raw(c(0xEF, 0xBB, 0xBF)), b)
  writeBin(b, file)
  file
}

#A minimal .xlsx (inline strings) written with the zip program, or NULL when there is none.
write_xlsx_min <- function(df, file) {
  if (!nzchar(Sys.which("zip"))) return(NULL)
  d <- tempfile("xlsx")
  dir.create(file.path(d, "_rels"), recursive = TRUE)
  dir.create(file.path(d, "xl", "_rels"), recursive = TRUE)
  dir.create(file.path(d, "xl", "worksheets"), recursive = TRUE)
  esc <- function(x) gsub(">", "&gt;", gsub("<", "&lt;", gsub("&", "&amp;", x, fixed = TRUE), fixed = TRUE), fixed = TRUE)
  cell <- function(v) if (is.na(v)) "<c/>" else paste0('<c t="inlineStr"><is><t>', esc(v), "</t></is></c>")
  rows <- c(paste0("<row>", paste(vapply(names(df), cell, ""), collapse = ""), "</row>"),
            vapply(seq_len(nrow(df)), function(i) paste0("<row>", paste(vapply(df[i, ], function(v) cell(as.character(v)), ""),
                                                                       collapse = ""), "</row>"), ""))
  w <- function(path, x) writeLines(enc2utf8(x), file.path(d, path), useBytes = TRUE)
  w("[Content_Types].xml", paste0('<?xml version="1.0" encoding="UTF-8"?><Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">',
                                  '<Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/>',
                                  '<Default Extension="xml" ContentType="application/xml"/>',
                                  '<Override PartName="/xl/workbook.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.sheet.main+xml"/>',
                                  '<Override PartName="/xl/worksheets/sheet1.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml"/></Types>'))
  w("_rels/.rels", paste0('<?xml version="1.0" encoding="UTF-8"?><Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">',
                          '<Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument" Target="xl/workbook.xml"/></Relationships>'))
  w("xl/workbook.xml", paste0('<?xml version="1.0" encoding="UTF-8"?><workbook xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main" ',
                              'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"><sheets><sheet name="Columns" sheetId="1" r:id="rId1"/></sheets></workbook>'))
  w("xl/_rels/workbook.xml.rels", paste0('<?xml version="1.0" encoding="UTF-8"?><Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">',
                                         '<Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/worksheet" Target="worksheets/sheet1.xml"/></Relationships>'))
  w("xl/worksheets/sheet1.xml", paste0('<?xml version="1.0" encoding="UTF-8"?><worksheet xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main"><sheetData>',
                                       paste(rows, collapse = ""), "</sheetData></worksheet>"))
  old <- setwd(d)
  on.exit(setwd(old), add = TRUE)
  file <- normalizePath(file, mustWork = FALSE)
  utils::zip(file, c("[Content_Types].xml", "_rels/.rels", "xl/workbook.xml", "xl/_rels/workbook.xml.rels",
                     "xl/worksheets/sheet1.xml"), flags = "-q -X")
  if (file.exists(file)) file else NULL
}

#A database with a line, a product and a lot for column imports.
import_db <- function(env = parent.frame()) {
  db <- local_test_db(env = env)
  lcqc_db_line_save(db, list(name = "C18 classic", serial_pattern = "C18-####"))
  lcqc_db_product_save(db, list(part_number = "50015-150", line = "C18 classic"))
  lcqc_db_lot_save(db, list(lot_number = "L-001", line = "C18 classic"))
  db
}

test_that("CSV: comma, semicolon with decimal comma, UTF-8 BOM, Windows-1251; headers mapped by synonyms", {
  dir <- withr::local_tempdir()
  f1 <- write_bytes(c("Serial,Part No.,Lot,Packed on,Notes", "C18-0001,50015-150,L-001,2026-12-01,\"a, b\""),
                    file.path(dir, "a.csv"))
  x <- lcqc_read_table(f1)
  expect_identical(attr(x, "delimiter"), ",")
  expect_identical(x$Notes, "a, b")
  m <- lcqc_import_mapping(names(x), "columns")
  expect_identical(unname(m[c("serial", "product", "lot", "packed_on", "notes")]),
                   c("Serial", "Part No.", "Lot", "Packed on", "Notes"))
  ru <- c("\u0421\u0435\u0440\u0438\u0439\u043d\u044b\u0439 \u043d\u043e\u043c\u0435\u0440", "\u0410\u0440\u0442\u0438\u043a\u0443\u043b",
          "\u041f\u0430\u0440\u0442\u0438\u044f", "\u0414\u043b\u0438\u043d\u0430")
  f2 <- write_bytes(c(paste(ru, collapse = ";"), "C18-0002;50015-150;L-001;150,5"), file.path(dir, "ru.csv"),
                    encoding = "CP1251")
  y <- lcqc_read_table(f2)
  expect_identical(attr(y, "delimiter"), ";")
  expect_identical(attr(y, "decimal"), ",")
  expect_identical(attr(y, "encoding"), "CP1251")
  expect_identical(names(y), ru)
  m <- lcqc_import_mapping(names(y), "columns")
  expect_identical(unname(m[c("serial", "product", "lot")]), ru[1:3])
  tr <- c("Seri No", "\u00dcr\u00fcn Kodu", "Parti No", "Sevk Tarihi")
  f3 <- write_bytes(c(paste(tr, collapse = "\t"), "C18-0003\t50015-150\tL-001\t01.12.2026"), file.path(dir, "tr.txt"),
                    bom = TRUE)
  z <- lcqc_read_table(f3)
  expect_identical(attr(z, "delimiter"), "\t")
  expect_identical(names(z), tr)
  m <- lcqc_import_mapping(names(z), "columns")
  expect_identical(unname(m[c("serial", "product", "lot", "shipped_on")]), tr)
  #a product table with decimal commas imports the numbers
  f4 <- write_bytes(c("Part number;Name;Length;ID;Particle size", "50015-250;C18 250;250;4,6;3,5"),
                    file.path(dir, "p.csv"))
  db <- local_test_db()
  r <- lcqc_db_import(db, lcqc_read_table(f4), "products", dry_run = FALSE)
  expect_identical(r$action, "create")
  p <- lcqc_db_get(db, "product", key = "50015-250")
  expect_identical(c(p$length_mm, p$id_mm, p$particle_um), c(250, 4.6, 3.5))
  expect_identical(lcqc_import_mapping(c("x", "y"), "lots"), stats::setNames(rep(NA_character_, 10),
                                                                              .lcqc_import_fields$lots))
})

test_that("dry run reports every row; errors are reported and valid rows committed; skip vs fill_empty", {
  db <- import_db()
  lcqc_db_columns_add(db, "C18-0001", "50015-150", "L-001")
  d <- data.frame(serial = c("C18-0001", "C18-0002", "C18-0003", "", "C18-0004", "C18-0002", "X-1", "C18-0005"),
                  product = c("50015-150", "50015-150", "nope", "50015-150", "50015-150", "50015-150", "50015-150",
                              "50015-150"),
                  lot = c("L-001", "L-001", "L-001", "L-001", "L-404", "L-001", "L-001", "L-001"),
                  packed_on = c("2026-12-01", "01.12.2026", NA, NA, NA, NA, "31/12/2026", "45992"),
                  packing_station = c("S2", NA, NA, NA, NA, NA, NA, "bad date?"),
                  stringsAsFactors = FALSE)
  d$packed_on[8] <- "13.13.2026"
  r <- lcqc_db_import(db, d, "columns")
  expect_named(r, c("row", "key", "action", "problem", "id"))
  expect_identical(r$action, c("skip", "create", "error", "error", "error", "error", "create", "error"))
  expect_match(r$problem[3], "unknown product: nope")
  expect_match(r$problem[4], "missing serial")
  expect_match(r$problem[5], "unknown lot: L-404")
  expect_match(r$problem[6], "duplicate in the file")
  expect_match(r$problem[7], "pattern")
  expect_match(r$problem[8], "not a date")
  expect_identical(nrow(lcqc_db_list(db, "column")), 1L)
  w <- lcqc_db_import(db, d, "columns", dry_run = FALSE)
  expect_identical(w$action, r$action)
  cols <- lcqc_db_list(db, "column")
  expect_identical(cols$serial, c("C18-0001", "C18-0002", "X-1"))
  expect_identical(cols$packed_on, c(format(Sys.Date()), "2026-12-01", "2026-12-31"))
  expect_identical(cols$pattern_ok, c(1L, 1L, 0L))
  #fill_empty fills only empty fields and logs the change
  f <- lcqc_db_import(db, d[1, ], "columns", existing = "fill_empty", dry_run = FALSE)
  expect_identical(f$action, "update")
  c1 <- lcqc_db_get(db, "column", key = "C18-0001")
  expect_identical(c(c1$packed_on, c1$packing_station), c(format(Sys.Date()), "S2"))
  h <- lcqc_db_history(db, "column", "C18-0001")
  expect_identical(h$action, c("create", "update"))
  expect_match(h$detail[2], "import_id")
  expect_identical(lcqc_db_import(db, d[1, ], "columns", existing = "fill_empty")$action, "skip")
  #create_lots creates a missing lot with its number
  r2 <- lcqc_db_import(db, data.frame(serial = "C18-0009", product = "50015-150", lot = "L-777"), "columns",
                       create_lots = TRUE)
  expect_identical(r2$action, "create")
  expect_match(r2$problem, "lot created")
  lcqc_db_import(db, data.frame(serial = "C18-0009", product = "50015-150", lot = "L-777"), "columns",
                 create_lots = TRUE, dry_run = FALSE)
  expect_identical(lcqc_db_get(db, "column", key = "C18-0009")$lot_id, lcqc_db_get(db, "lot", key = "L-777")$lot_id)
  expect_identical(lcqc_db_read(db, function(con) .lcqc_db_chain_verify(con))$problem, character())
})

test_that("serial numbers are unique across the company: a serial of another product is an error, never skipped or filled", {
  db <- import_db()
  lcqc_db_product_save(db, list(part_number = "50015-250", line = "C18 classic"))
  lcqc_db_lot_save(db, list(lot_number = "L-002", line = "C18 classic"))
  #a legacy column without a lot (fields left empty, so a fill would show)
  expect_identical(lcqc_db_import(db, data.frame(serial = "C18-0001", product = "50015-150"), "columns",
                                  dry_run = FALSE)$action, "create")
  d <- data.frame(serial = c("c18-0001", "C18-0001"), product = c("50015-250", "50015-150"), lot = c("L-002", "L-001"),
                  packing_station = c("S9", "S2"), stringsAsFactors = FALSE)
  for (ex in c("skip", "fill_empty")) {
    r <- lcqc_db_import(db, d[1, ], "columns", existing = ex, dry_run = FALSE)
    expect_identical(r$action, "error")
    expect_match(r$problem, "serial already registered for product 50015-150", fixed = TRUE)
    expect_match(r$problem, "unique across the company", fixed = TRUE)
  }
  #nothing of the other product's row reached the column
  c1 <- lcqc_db_get(db, "column", key = "C18-0001")
  expect_true(is.na(c1$lot_id))
  expect_true(is.na(c1$packing_station))
  expect_identical(lcqc_db_history(db, "column", "C18-0001")$action, "create")
  #the same product: skipped or filled as before
  expect_identical(lcqc_db_import(db, d[2, ], "columns")$action, "skip")
  expect_identical(lcqc_db_import(db, d[2, ], "columns", existing = "fill_empty", dry_run = FALSE)$action, "update")
  expect_identical(lcqc_db_get(db, "column", key = "C18-0001")$packing_station, "S2")
  #and lcqc_db_columns_add() refuses it for any product
  a <- lcqc_db_columns_add(db, "C18-0001", "50015-250", "L-002")
  expect_identical(a$problem, "exists")
})

test_that("legacy columns: statuses passed, failed, shipped (with shipment), scrapped; no lot", {
  local_ship_gate_off()  # (Phase 3, Q4: these Phase 2 shipping steps have no certificates)
  db <- import_db()
  d <- data.frame(serial = c("C18-0101", "C18-0102", "C18-0103", "C18-0104", "C18-0105", "C18-0106"),
                  product = "50015-150", lot = c("L-001", NA, "L-001", "L-001", "L-001", "L-001"),
                  status = c("Passed", "failed", "shipped", "scrapped", "in_test", "shipped"),
                  order = c(NA, NA, "4711", NA, NA, "4712"), shipped_on = c(NA, NA, "2025-05-01", NA, NA, NA),
                  stringsAsFactors = FALSE)
  r <- lcqc_db_import(db, d, "columns", dry_run = FALSE)
  expect_identical(r$action, c("create", "create", "create", "create", "error", "error"))
  expect_match(r$problem[2], "no lot")
  expect_match(r$problem[6], "shipped_on is needed")
  cl <- lcqc_db_list(db, "column", include_inactive = TRUE)
  expect_identical(cl$status, c("passed", "failed", "shipped", "scrapped"))
  expect_true(is.na(cl$lot_id[2]))
  sh <- lcqc_db_column(db, "C18-0103")$shipments
  expect_identical(c(sh$order_ref, sh$shipped_on), c("4711", "2025-05-01"))
  expect_identical(lcqc_db_list(db, "column", list(order_ref = "4711"))$serial, "C18-0103")
  #a legacy passed column without analyses can be shipped
  expect_true(lcqc_db_ship(db, "C18-0101", "4800")$ok)
  #lots as open or closed; every other table
  lcqc_db_import(db, data.frame(lot = c("L-900", "L-901", "L-902"), status = c("closed", NA, "blocked"),
                                parent = c(NA, "L-900", NA), stringsAsFactors = FALSE), "lots", dry_run = FALSE)
  expect_identical(lcqc_db_get(db, "lot", key = "L-900")$status, "closed")
  expect_identical(lcqc_db_get(db, "lot", key = "L-901")$parent_lot_id, lcqc_db_get(db, "lot", key = "L-900")$lot_id)
  expect_error(lcqc_db_get(db, "lot", key = "L-902"), class = "lcqc_db_not_found")
  lcqc_db_import(db, data.frame(name = "C8 line", `serial pattern` = "C8-####", check.names = FALSE), "lines",
                 dry_run = FALSE)
  expect_identical(lcqc_db_get(db, "product_line", key = "c8 line")$serial_pattern, "C8-####")
  lcqc_db_import(db, data.frame(instrument = "HPLC-9", `match text` = "Nexera-9;LC-9", check.names = FALSE),
                 "instruments", dry_run = FALSE)
  expect_identical(lcqc_db_get(db, "instrument", key = "HPLC-9")$match_text, "Nexera-9\nLC-9")
  lcqc_db_import(db, data.frame(`test mix` = "RP mix", lot = "TM-1", expiry = "31.03.2027", check.names = FALSE),
                 "test_mixes", dry_run = FALSE)
  expect_identical(lcqc_db_get(db, "test_mix", key = "TM-1")$expires_on, "2027-03-31")
})

test_that("1,200 rows go in 500-row transactions; the source file is archived; one import event", {
  db <- import_db()
  dir <- withr::local_tempdir()
  n <- 1200L
  f <- write_bytes(c("serial;product;lot;packed_on", sprintf("C18-%04d;50015-150;L-001;2026-12-01", seq_len(n))),
                   file.path(dir, "columns.csv"))
  t0 <- Sys.time()
  r <- lcqc_db_import(db, f, "columns", dry_run = FALSE)
  el <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  expect_identical(sum(r$action == "create"), n)
  ev <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT * FROM event WHERE entity = 'database'
                                                              AND action = 'import'"))
  expect_identical(nrow(ev), 1L)
  d <- jsonlite::fromJSON(ev$detail)
  expect_length(d$transactions, 3L)
  expect_identical(d$counts$create, n)
  creates <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT tx_id, COUNT(*) AS n FROM event
                                                                    WHERE entity = 'column' AND action = 'create'
                                                                    GROUP BY tx_id ORDER BY MIN(event_id)"))
  expect_identical(creates$n, c(500L, 500L, 200L))
  expect_identical(creates$tx_id, d$transactions)
  expect_identical(d$sha256, lcqc_sha256(f))
  af <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT * FROM archive_file WHERE kind = 'import'"))
  expect_identical(af$sha256, d$sha256)
  expect_true(file.exists(file.path(db$archive, af$rel_path)))
  expect_lt(el, 30)
})

test_that("Excel files are read as text (skipped without readxl or a zip program)", {
  skip_if_not_installed("readxl")
  x <- lcqc_read_table(readxl::readxl_example("datasets.xlsx"), sheet = "mtcars")
  expect_true(all(vapply(x, is.character, logical(1))))
  expect_identical(attr(x, "decimal"), ".")
  db <- import_db()
  f <- write_xlsx_min(data.frame(`Serial No` = c("C18-0001", "C18-0002"), SKU = "50015-150", Lot = "L-001",
                                 `Packing date` = c("46000", "2026-12-02"), check.names = FALSE),
                      file.path(withr::local_tempdir(), "cols.xlsx"))
  skip_if(is.null(f), "no zip program to write an .xlsx")
  y <- lcqc_read_table(f)
  expect_identical(names(y), c("Serial No", "SKU", "Lot", "Packing date"))
  r <- lcqc_db_import(db, y, "columns", dry_run = FALSE)
  expect_identical(r$action, c("create", "create"))
  expect_identical(lcqc_db_list(db, "column")$packed_on, c("2025-12-09", "2026-12-02"))
})

test_that("templates hold the expected headers", {
  f <- lcqc_import_template("columns", tempfile(fileext = ".csv"))
  x <- lcqc_read_table(f)
  expect_identical(names(x), .lcqc_import_fields$columns)
  expect_identical(nrow(x), 0L)
  expect_identical(readBin(f, "raw", 3L), as.raw(c(0xEF, 0xBB, 0xBF)))
})

test_that("5,000 columns import from CSV and xlsx in under 5 s each (LCQC_FULL_TESTS)", {
  skip_unless_full_tests()
  for (kind in c("csv", "xlsx")) {
    db <- import_db()
    dir <- withr::local_tempdir()
    n <- 5000L
    df <- data.frame(serial = sprintf("C18-%04d", seq_len(n) - 1L), product = "50015-150", lot = "L-001",
                     packed_on = "2026-12-01", stringsAsFactors = FALSE)
    f <- if (kind == "csv") write_bytes(c("serial,product,lot,packed_on", do.call(paste, c(df, sep = ","))),
                                        file.path(dir, "c.csv")) else write_xlsx_min(df, file.path(dir, "c.xlsx"))
    if (is.null(f)) next
    t0 <- Sys.time()
    r <- lcqc_db_import(db, f, "columns", dry_run = FALSE)
    el <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
    expect_identical(sum(r$action == "create"), n)
    expect_lt(el, 5)
  }
})
