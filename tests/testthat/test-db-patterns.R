#Serial and lot patterns, serial ranges, column and instrument detection (spec 1.4, 4.3)

test_that("templates become regular expressions; regex characters are escaped; 're:' is used as it is", {
  expect_identical(lcqc_pattern_regex("C18-YYYY######"), "^C18-(19|20)\\d\\d\\d{6}$")
  expect_identical(lcqc_pattern_regex("YY-MM-WW"), "^\\d\\d-(0[1-9]|1[0-2])-(0[1-9]|[1-4]\\d|5[0-3])$")
  expect_identical(lcqc_pattern_regex("#@?*"), "^\\d\\p{L}[\\p{L}\\d][A-Za-z0-9_-]+$")
  expect_identical(lcqc_pattern_regex("A.B(1)+[x]"), "^A\\.B\\(1\\)\\+\\[x\\]$")
  expect_identical(lcqc_pattern_regex("\\#\\YYYY#"), "^#Y\\d\\dY\\d$")
  expect_identical(lcqc_pattern_regex("re:^L[0-9]{4}$"), "^(?:L[0-9]{4})$")
  expect_identical(lcqc_pattern_regex("C18-#", anchored = FALSE), "(?<![\\p{L}\\p{N}])C18-\\d(?![\\p{L}\\p{N}])")
  expect_true(is.na(lcqc_pattern_regex(NA)))
  expect_true(is.na(lcqc_pattern_regex("")))
  expect_error(lcqc_pattern_regex("re:[unclosed"), class = "lcqc_bad_pattern")
  expect_error(lcqc_pattern_regex("re:"), class = "lcqc_bad_pattern")
  expect_error(lcqc_pattern_regex("ABC\\"), class = "lcqc_bad_pattern")
})

test_that("full match ignores case; years, months and weeks are checked; no pattern accepts everything", {
  p <- "C18-YYYY######"
  expect_identical(lcqc_pattern_check(c("C18-2026000123", "c18-2026000123", "C18-1826000123", "C18-202600012",
                                        "C18-2026000123x", " C18-2026000123 ", NA, ""), p),
                   c(TRUE, TRUE, FALSE, FALSE, FALSE, TRUE, FALSE, FALSE))
  expect_identical(lcqc_pattern_check(c("L-26-13", "L-26-12", "L-26-00"), "L-YY-MM"), c(FALSE, TRUE, FALSE))
  expect_identical(lcqc_pattern_check(c("W53", "W54", "W00", "W07"), "\\WWW"), c(TRUE, FALSE, FALSE, TRUE))
  expect_identical(lcqc_pattern_check(c("A1", "11"), "@#"), c(TRUE, FALSE))
  expect_true(lcqc_pattern_check("\u0416\u04167", "@@#"))
  expect_true(lcqc_pattern_check("LOT-x_y-1", "LOT-*"))
  expect_identical(lcqc_pattern_check(c("anything", NA), NA), c(TRUE, TRUE))
  expect_identical(lcqc_pattern_check("L1234", "re:^L[0-9]{4}$"), TRUE)
})

test_that("embedded matches need non-alphanumeric boundaries", {
  f <- lcqc_pattern_find(c("Run_C18-2026000123_inj2", "XC18-2026000123", "C18-20260001234", "a C18-2026000124.lcd"),
                         c("7" = "C18-YYYY######"))
  expect_identical(f$match, c("C18-2026000123", "C18-2026000124"))
  expect_identical(f$line_id, c(7, 7))
  expect_identical(nrow(lcqc_pattern_find("nothing here", c("1" = "C18-####"))), 0L)
  pf <- lcqc_pattern_find("L-0001 and C18-0002", data.frame(pattern = c("C18-####", NA, "L-####"), line_id = 1:3))
  expect_setequal(pf$match, c("C18-0002", "L-0001"))
})

test_that("lcqc_serial_range counts up the last digit run and keeps its width", {
  expect_identical(lcqc_serial_range("C18-2026000098", 3), c("C18-2026000098", "C18-2026000099", "C18-2026000100"))
  expect_identical(lcqc_serial_range("A-0099-X", 2), c("A-0099-X", "A-0100-X"))
  expect_identical(lcqc_serial_range("S99", 2), c("S99", "S100"))
  expect_identical(lcqc_serial_range("Z-123456789012345678", 2), c("Z-123456789012345678", "Z-123456789012345679"))
  expect_identical(lcqc_serial_range("Z-999999999999999999", 2)[2], "Z-1000000000000000000")
  expect_identical(lcqc_serial_range("12-ab", 1), "12-ab")
  expect_error(lcqc_serial_range("ABC-X", 2), class = "lcqc_bad_serial")
  expect_error(lcqc_serial_range("A1", 0))
})

test_that("warn vs refuse policies and pattern_ok", {
  db <- local_test_db()
  lcqc_db_line_save(db, list(name = "Warn line", serial_pattern = "W-####", lot_pattern = "LW-##"))
  lcqc_db_line_save(db, list(name = "Refuse line", serial_pattern = "R-####", lot_pattern = "LR-##",
                             pattern_policy = "refuse"))
  expect_error(lcqc_db_line_save(db, list(name = "Bad", serial_pattern = "re:[x")), class = "lcqc_bad_pattern")
  lcqc_db_product_save(db, list(part_number = "PW", line = "Warn line"))
  lcqc_db_product_save(db, list(part_number = "PR", line = "refuse LINE"))
  e <- expect_error(lcqc_db_lot_save(db, list(lot_number = "X1", line = "Warn line")), class = "lcqc_db_pattern")
  expect_identical(e$policy, "warn")
  lw <- lcqc_db_lot_save(db, list(lot_number = "X1", line = "Warn line"), accept_pattern = TRUE)
  expect_identical(lcqc_db_get(db, "lot", lw)$pattern_ok, 0L)
  e <- expect_error(lcqc_db_lot_save(db, list(lot_number = "X2", line = "Refuse line"), accept_pattern = TRUE),
                    class = "lcqc_db_pattern")
  expect_identical(e$policy, "refuse")
  lr <- lcqc_db_lot_save(db, list(lot_number = "LR-01", line = "Refuse line"))
  expect_identical(lcqc_db_get(db, "lot", lr)$pattern_ok, 1L)
  r <- lcqc_db_columns_add(db, c("W-0001", "bad1"), "PW", "X1")
  expect_identical(r$problem, c(NA, "pattern"))
  r <- lcqc_db_columns_add(db, "bad1", "PW", "X1", accept_pattern = TRUE)
  expect_true(r$ok)
  expect_identical(lcqc_db_list(db, "column", list(pattern_mismatch = TRUE))$serial, "bad1")
  r <- lcqc_db_columns_add(db, c("R-0001", "bad2"), "PR", "LR-01", accept_pattern = TRUE)
  expect_identical(r$problem, c(NA, "pattern_refused"))
  #a pattern change never touches existing rows
  lcqc_db_line_save(db, list(serial_pattern = "Q-####"), id = "Warn line")
  expect_identical(lcqc_db_get(db, "column", key = "W-0001")$pattern_ok, 1L)
})

test_that("lcqc_db_find_column: armed, origin, Sample ID, Sample Name, file name, pattern, ambiguous", {
  db <- local_test_db()
  ids <- db_test_seed(db)   #C18-0001..3, pattern C18-####
  lcqc_db_columns_add(db, c("C18-0004", "LONGSERIAL77"), ids$product, ids$lot, accept_pattern = TRUE)
  a <- lcqc_db_write(db, function(con, ctx) db_test_analysis(con, ctx, column_id = ids$columns[3]))
  fc <- function(...) lcqc_db_find_column(db, ...)
  t <- c(sample_id = "C18-0001", sample_name = "C18-0002", file_name = "C18-0004.lcd")
  expect_identical(fc(t, armed = "C18-0003")[, c("serial", "how")],
                   data.frame(serial = "C18-0003", how = "armed", stringsAsFactors = FALSE))
  expect_identical(fc(t, origin = list(analysis_id = a))$how, "origin")
  expect_identical(fc(t, origin = a)$serial, "C18-0003")
  r <- fc(t)
  expect_identical(r$serial, "C18-0001")
  expect_identical(r$source, "sample_id")
  expect_identical(fc(c(sample_id = NA, sample_name = "col c18-0002 test"))$source, "sample_name")
  r <- fc(c(sample_id = "", sample_name = "", file_name = "D:/data/run_C18-0004_inj1.lcd"))
  expect_identical(r[, c("serial", "source", "how")],
                   data.frame(serial = "C18-0004", source = "file_name", how = "exact", stringsAsFactors = FALSE))
  #a pattern match inside other text (not a token)
  expect_identical(fc(c(file_name = "xC18-0001y_run"))$how, "contains")
  expect_identical(fc(c(file_name = "run(C18-0002)"))$how, "exact")
  expect_identical(fc(c(sample_name = "zzLONGSERIAL77zz"))[, c("serial", "how")],
                   data.frame(serial = "LONGSERIAL77", how = "contains", stringsAsFactors = FALSE))
  #ambiguous: two registered serials in one text
  r <- fc(c(sample_name = "C18-0001 and C18-0002"))
  expect_setequal(r$serial, c("C18-0001", "C18-0002"))
  #a pattern match that is not registered
  r <- fc(c(file_name = "C18-0999_run.lcd"))
  expect_identical(r[, c("serial", "how", "registered")],
                   data.frame(serial = "C18-0999", how = "unregistered", registered = FALSE, stringsAsFactors = FALSE))
  expect_identical(nrow(fc(c(sample_id = "blank", file_name = "blank_01"))), 0L)
  #the tab-9 serial is not a source
  expect_identical(nrow(fc(c(tpars_sn = "C18-0001"))), 0L)
})

test_that("lcqc_db_find_instrument: metadata, file name, none, several", {
  db <- local_test_db()
  lcqc_db_register_save(db, "instrument", list(name = "HPLC-1", match_text = "Nexera-1\nLC-2030 #1"))
  lcqc_db_register_save(db, "instrument", list(name = "HPLC-2", match_text = c("Nexera-2", "LC-2030")))
  lcqc_db_register_save(db, "instrument", list(name = "HPLC-3"))
  fi <- function(...) lcqc_db_find_instrument(db, c(...))
  r <- fi(instrument_name = "Shimadzu NEXERA-1 system", file_name = "x.lcd")
  expect_identical(r$name, "HPLC-1")
  expect_identical(r$how, "metadata")
  r <- fi(instrument_name = NA, file_name = "2026_nexera-2_run.lcd")
  expect_identical(r[, c("name", "how")], data.frame(name = "HPLC-2", how = "file_name", stringsAsFactors = FALSE))
  expect_identical(nrow(fi(instrument_name = "Agilent 1260", file_name = "run.lcd")), 0L)
  expect_setequal(fi(instrument_name = "LC-2030 #1")$name, c("HPLC-1", "HPLC-2"))
})

test_that("An empty match text is stored empty, not as the text 'NA'; a legacy 'NA' line matches nothing", {
  db <- local_test_db()
  # (the app passes NA for an empty Match text box, new and edited instruments alike, and the CSV import too)
  i1 <- lcqc_db_register_save(db, "instrument", list(name = "HPLC-1", match_text = NA_character_))
  i2 <- lcqc_db_register_save(db, "instrument", list(name = "HPLC-2", match_text = c("Nexera-2", NA)))
  x <- lcqc_db_list(db, "instrument")
  expect_true(is.na(x$match_text[x$name == "HPLC-1"]))
  expect_identical(x$match_text[x$name == "HPLC-2"], "Nexera-2")
  lcqc_db_register_save(db, "instrument", list(name = "HPLC-1", match_text = NA_character_), id = i1)
  x <- lcqc_db_list(db, "instrument")
  expect_true(is.na(x$match_text[x$name == "HPLC-1"]))
  # a database written by LCQC 1.4.0 / 1.5.0: "NA" stored for an empty match text; "Tanaka" and "Analysis" contain "na"
  lcqc_db_write(db, function(con, ctx) DBI::dbExecute(con, "UPDATE instrument SET match_text = 'NA' WHERE instrument_id = ?",
                                                      params = list(as.numeric(i1))))
  expect_identical(nrow(lcqc_db_find_instrument(db, c(instrument_name = NA, file_name = "DC18-0004-tanaka-run1.cdf"))), 0L)
  expect_identical(nrow(lcqc_db_find_instrument(db, c(instrument_name = "Analysis PC", file_name = "x.lcd"))), 0L)
  expect_identical(lcqc_db_find_instrument(db, c(instrument_name = "Nexera-2 Analysis", file_name = "x.lcd"))$name, "HPLC-2")
})
