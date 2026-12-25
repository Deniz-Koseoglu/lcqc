#The translations of the Phase 3 screens (WP5 wave 4, unit U-SCEN; design/phase3_certificates_spec.md 8): every key of
#the zz_p3_*.json files has English, Russian and Turkish texts; no English key of a Phase 3 file is in another file (or
#twice in one); any English key found in several files has one Russian and one Turkish text (the merge keeps the first
#file in alphabetical order); every literal text the Phase 3 files translate (tr(), trs(), trp(), i18n$t()) is a key;
#the help files the Phase 3 screens open exist in three languages.

i18n_entries <- function(dir) {
  files <- setdiff(list.files(dir, "[.]json$"), "translation.json")
  one <- function(x) if (is.null(x) || !length(x)) NA_character_ else as.character(x)[1]
  do.call(rbind, lapply(files, function(f) {
    tr <- jsonlite::read_json(file.path(dir, f), simplifyVector = FALSE)$translation
    if (!length(tr)) return(NULL)
    data.frame(file = f, en = vapply(tr, function(x) one(x$en), ""), ru = vapply(tr, function(x) one(x$ru), ""),
               tr = vapply(tr, function(x) one(x$tr), ""), stringsAsFactors = FALSE)
  }))
}

#The literal texts of calls of tr(), trs(), trp(), tr0() and i18n$t() in a file
i18n_literals <- function(f) {
  code <- paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  m <- regmatches(code, gregexpr('\\b(tr|trs|trp|tr0|i18n\\$t)\\(\\s*"((?:[^"\\\\]|\\\\.)*)"', code, perl = TRUE))[[1]]
  txt <- sub('"$', "", sub('^[^"]*"', "", m))
  unique(vapply(txt, function(s) eval(parse(text = paste0('"', s, '"'))), "", USE.NAMES = FALSE))
}

#The app files of Phase 3 and the Database tab (all db_* files, the status bar's Run all steps, tab 9's Preview
#certificate and the Open in workbench of session_state.R)
i18n_p3_files <- function(app) {
  c(list.files(file.path(app, "server_modules"), "^db_.*[.]R$", full.names = TRUE),
    list.files(file.path(app, "ui_modules"), "^db_.*[.]R$", full.names = TRUE),
    list.files(file.path(app, "utils"), "^db_.*[.]R$", full.names = TRUE),
    file.path(app, c("server_modules/status_bar_server.R", "server_modules/tab9_report_server.R",
                     "utils/session_state.R")))
}

test_that("every zz_p3_* and zz_p6_* key has EN, RU and TR texts and is in no other file; repeated keys have one text per language", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  dir <- file.path(shiny_app_dir, "www", "i18n")
  #every i18n file parses and is not empty
  for (f in list.files(dir, "[.]json$", full.names = TRUE)) {
    expect_gt(length(jsonlite::read_json(f, simplifyVector = FALSE)$translation), 0L, label = basename(f))
  }
  ent <- i18n_entries(dir)
  #(Phase 6, design/phase6_trending_exports_testmixes_spec.md: the zz_p6_* files follow the same rules)
  expect_true(all(c("zz_p6_trends.json", "zz_p6_export.json", "zz_p6_testmix.json") %in% ent$file))
  p3 <- ent[grepl("^zz_p[36]_", ent$file), , drop = FALSE]
  expect_gt(nrow(p3), 0L)
  bad <- p3[is.na(p3$ru) | !nzchar(p3$ru) | is.na(p3$tr) | !nzchar(p3$tr) | is.na(p3$en) | !nzchar(p3$en), , drop = FALSE]
  expect_identical(nrow(bad), 0L, info = paste(bad$file, bad$en, collapse = " | "))
  #a Phase 3 or Phase 6 key is in one file, once
  dup <- p3$en[duplicated(p3$en)]
  other <- intersect(p3$en, ent$en[!grepl("^zz_p[36]_", ent$file)])
  expect_length(dup, 0L)
  expect_length(other, 0L)
  if (length(c(dup, other))) message("Phase 3 keys in more than one place: ", paste(unique(c(dup, other)), collapse = " | "))
  #any key found more than once: one Russian and one Turkish text
  multi <- vapply(split(ent, ent$en), function(x) length(unique(x$ru)) > 1L || length(unique(x$tr)) > 1L, TRUE)
  expect_length(names(multi)[multi], 0L)
})

test_that("every literal text of the Phase 3 and Database files is a key; Phase 3 help files exist in three languages", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  dir <- file.path(shiny_app_dir, "www", "i18n")
  keys <- unique(i18n_entries(dir)$en)
  src <- i18n_p3_files(shiny_app_dir)
  expect_true(all(file.exists(src)))
  missing <- unlist(lapply(src, function(f) {
    m <- setdiff(i18n_literals(f), keys)
    if (length(m)) paste0(basename(f), ": ", m)
  }))
  expect_length(missing, 0L)
  if (length(missing)) message("Missing translations: ", paste(missing, collapse = " | "))
  #(the old Trace label of Phase 2 is gone with its last screen)
  expect_false("Lot, serial, order or return reference, hardware lot or test-mix lot" %in% keys)
  #the help keys these files open: listed in helpfiles.json, one file per language
  code <- paste(unlist(lapply(src, readLines, warn = FALSE, encoding = "UTF-8")), collapse = "\n")
  hk <- unique(sub('^db_help_icon\\(\\s*"', "", regmatches(code, gregexpr('db_help_icon\\(\\s*"[a-z0-9_]+', code))[[1]]))
  expect_true(all(c("db_method_help", "db_batch_help", "db_cert_help", "db_template_help",
                    "db_trends_help", "db_export_help", "db_testmix_help") %in% hk))
  hf <- jsonlite::read_json(file.path(dir, "helpfiles.json"))$translation
  hf_en <- vapply(hf, function(x) as.character(x$en %||% ""), "")
  for (k in hk) {
    expect_true(paste0(k, "_en") %in% hf_en, info = k)
    for (l in c("en", "ru", "tr")) {
      expect_true(file.exists(file.path(shiny_app_dir, "help_mds", paste0(k, "_", l, ".md"))), info = paste(k, l))
    }
  }
})
