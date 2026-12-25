#Machine checks of the translations for LCQC 1.4.0 (Phase 3 WP6, design/phase3_certificates_spec.md 8 and 10): over every
#www/i18n/*.json file (not translation.json, which is built from them, nor helpfiles.json, which holds file names) and
#over the label table of lcqc_labels(): no empty Russian or Turkish text; no Russian or Turkish text identical to a long
#English one (names, units and codes are allowed below); the same {placeholders} and sprintf conversions in every
#language; no Cyrillic in Turkish and no Turkish letters in Russian (also in the help pages); and the fixed terms of 8
#(certificate, batch, approve, acknowledge, lot, Incomplete, rendition, ...) translated the same way wherever the
#English term is used; and the words the user ruled out are nowhere (Russian "inzhektsiya", Russian "sertifikat" for
#LCQC's own certificate, Turkish "parti").
#These checks do not replace the review by a QC-literate native speaker (inst/validation/manual_checks_1.4.0.md).
#The file is ASCII: a non-ASCII character is written as <hhhh> (its Unicode code point) and turned into the character
#by i18n_u().

i18n_u <- function(x) {
  m <- gregexpr("<[0-9a-f]{4}>", x)
  regmatches(x, m) <- lapply(regmatches(x, m), function(h) {
    vapply(h, function(s) intToUtf8(strtoi(substr(s, 2L, 5L), 16L)), "", USE.NAMES = FALSE)
  })
  enc2utf8(x)
}

i18n_cons_rows <- function() {
  dir <- file.path(shiny_app_dir, "www", "i18n")
  files <- setdiff(list.files(dir, "[.]json$"), c("translation.json", "helpfiles.json"))
  one <- function(x) if (is.null(x) || !length(x)) NA_character_ else as.character(x)[1]
  json <- do.call(rbind, lapply(files, function(f) {
    tr <- jsonlite::read_json(file.path(dir, f), simplifyVector = FALSE)$translation
    if (!length(tr)) return(NULL)
    data.frame(src = f, en = vapply(tr, function(x) one(x$en), ""), ru = vapply(tr, function(x) one(x$ru), ""),
               tr = vapply(tr, function(x) one(x$tr), ""), stringsAsFactors = FALSE)
  }))
  tab <- get(".lcqc_label_table", envir = asNamespace("lcqc"))()
  lab <- data.frame(src = paste0("lcqc_labels:", tab$what, ":", tab$code), en = enc2utf8(tab$en),
                    ru = enc2utf8(tab$ru), tr = enc2utf8(tab$tr), stringsAsFactors = FALSE)
  rbind(json, lab)
}

#Russian and Turkish texts that may equal the English text: names, units and codes
i18n_cons_same_ok <- c("Savitzky-Golay", "Broyden-Fletcher-Goldfarb-Shanno (BFGS)", "5-Sigma (S5)", "Rev. {revision}",
                       "k (t0: {marker})")

#The placeholders of a text: {name} fields, and sprintf conversions (positional %1$d counts as %d)
i18n_cons_placeholders <- function(x) {
  curly <- regmatches(x, gregexpr("[{][A-Za-z0-9_#]+[}]", x, perl = TRUE))[[1]]
  fmt <- regmatches(x, gregexpr("%(?:[0-9]+[$])?[-+0#]*[0-9]*(?:[.][0-9]+)?[sdfi]", x, perl = TRUE))[[1]]
  fmt <- sub("^.*([sdfi])$", "%\\1", fmt)
  sort(c(curly, fmt))
}

i18n_cons_cyrillic <- i18n_u("[<0400>-<04ff>]")
i18n_cons_turkish <- i18n_u("[<011f><011e><0131><0130><015f><015e><00e7><00c7><00f6><00d6><00fc><00dc>]")
#In the help pages only the letters that are Turkish alone (o, u and c with marks are in German names such as
#Landolt-Boernstein), and quoted foreign words are allowed: the Russian column name the import recognises
i18n_cons_turkish_only <- i18n_u("[<011f><011e><0131><0130><015f><015e>]")
i18n_cons_help_quoted <- i18n_u("<0421><0435><0440><0438><0439><043d><044b><0439> <043d><043e><043c><0435><0440>")

test_that("every Russian and Turkish text is there and differs from a long English text", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  rows <- i18n_cons_rows()
  expect_gt(nrow(rows), 3000L)
  for (lang in c("ru", "tr")) {
    empty <- rows[!is.na(rows$en) & nzchar(trimws(rows$en)) & (is.na(rows[[lang]]) | !nzchar(trimws(rows[[lang]]))), ]
    expect_identical(nrow(empty), 0L, info = paste(lang, empty$src, empty$en, collapse = " | "))
    same <- rows[!is.na(rows[[lang]]) & rows[[lang]] == rows$en & nchar(rows$en) >= 12L &
                   grepl("[A-Za-z]{4}", rows$en) & !rows$en %in% i18n_cons_same_ok, ]
    expect_identical(nrow(same), 0L, info = paste(lang, same$src, same$en, collapse = " | "))
  }
})

test_that("placeholders are the same in English, Russian and Turkish", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  rows <- i18n_cons_rows()
  expect_identical(i18n_cons_placeholders("%1$d of %2$s {lot} and %d%% {#####}"), sort(c("%d", "%s", "{lot}", "%d", "{#####}")))
  bad <- character()
  for (i in seq_len(nrow(rows))) {
    p <- i18n_cons_placeholders(rows$en[i])
    for (lang in c("ru", "tr")) {
      if (!identical(p, i18n_cons_placeholders(rows[[lang]][i]))) bad <- c(bad, paste(lang, rows$src[i], rows$en[i]))
    }
  }
  expect_length(bad, 0L)
  if (length(bad)) message("Placeholders differ: ", paste(bad, collapse = " | "))
})

test_that("Turkish has no Cyrillic and Russian has no Turkish letters (texts, labels and help pages)", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  expect_identical(utf8ToInt(i18n_u("a<0131>b")), c(97L, 305L, 98L))
  rows <- i18n_cons_rows()
  cyr <- rows$src[grepl(i18n_cons_cyrillic, rows$tr, perl = TRUE)]
  tur <- rows$src[grepl(i18n_cons_turkish, rows$ru, perl = TRUE)]
  expect_length(cyr, 0L)
  expect_length(tur, 0L)
  help <- file.path(shiny_app_dir, "help_mds")
  read <- function(f) paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  tr_files <- list.files(help, "_tr[.]md$", full.names = TRUE)
  ru_files <- list.files(help, "_ru[.]md$", full.names = TRUE)
  expect_gt(length(tr_files), 20L)
  expect_gt(length(ru_files), 20L)
  for (f in tr_files) {
    expect_false(grepl(i18n_cons_cyrillic, gsub(i18n_cons_help_quoted, "", read(f), fixed = TRUE), perl = TRUE),
                 label = basename(f))
  }
  for (f in ru_files) expect_false(grepl(i18n_cons_turkish_only, read(f), perl = TRUE), label = basename(f))
})

#The fixed terms (spec 8 and 5.10; Phase 6 spec 6): an English pattern, the Russian and Turkish stem every translation
#of it must contain, English texts left out (with the reason), and an optional maximum length (labels only, where a
#sentence may shorten the term).
i18n_cons_terms <- list(
  list(term = "certificate", en = "\\bcertificates?\\b", ru = "<043f><0430><0441><043f><043e><0440><0442>",
       tr = "sertifika",
       #LCQC's own certificate is "pasport" in Russian everywhere (column and lot); only a supplier's certificate
       #(CoA) of a lot or of the media keeps "sertifikat" (i18n_cons_ru_cert_ok)
       skip = "(?i)\\b(media|CoA)\\b|^Attach a certificate|^The certificate was attached"),
  list(term = "request certificate", en = "\\brequest (a |the )?certificates?\\b",
       ru = "<0437><0430><043f><0440><043e><0441>", tr = "talep"),
  list(term = "batch", en = "\\bbatch(es)?\\b", ru = "<043f><0430><043a><0435><0442>", tr = "toplu",
       #the batch number of the report (tab 9) is the lot number of the column
       skip = "(?i)batch numbers?|part and batch"),
  list(term = "approve", en = "\\bapprov", ru = "<0443><0442><0432><0435><0440>", tr = "onay"),
  list(term = "Incomplete", en = "^incomplete$|\\bincomplete result",
       ru = "<043d><0435> ?<0437><0430><0432><0435><0440><0448>", tr = "eksik"),
  list(term = "rendition", en = "\\brenditions?\\b", ru = "<044f><0437><044b><043a>", tr = "kopya"),
  list(term = "one-off specification", en = "\\bone-off\\b", ru = "<0440><0430><0437><043e><0432>", tr = "tek seferlik"),
  list(term = "release", en = "\\brelease\\b", ru = "<0432><044b><043f><0443><0441><043a>", tr = "serbest"),
  #Acknowledge (a flag) is not Approve (a certificate or a method version): Turkish "kabul et", never "onayla"
  list(term = "acknowledge", en = "\\backnowledg", ru = "<043f><043e><0434><0442><0432><0435><0440>", tr = "kabul",
       tr_not = "onay"),
  list(term = "lot", en = "\\blots?\\b", ru = "<043f><0430><0440><0442><0438>", tr = "\\blot"),
  list(term = "signatory", en = "\\bsignator", ru = "<043f><043e><0434><043f><0438><0441><0430><043d><0442>",
       tr = "mza yetkili"),
  list(term = "verdict", en = "\\bverdicts?\\b", ru = "<0437><0430><043a><043b><044e><0447><0435><043d><0438>",
       tr = "karar"),
  list(term = "test mix", en = "\\btest[- ]mix", ru = "<0442><0435><0441><0442><043e><0432>[^ ]* <0441><043c><0435><0441>",
       tr = "test kar<0131><015f><0131>m"),
  list(term = "named peak", en = "\\bnamed peaks?\\b", ru = "<0438><043c><0435><043d><043e><0432><0430><043d><043d>",
       tr = "adland<0131>r<0131>lm<0131><015f>", max = 40L),
  list(term = "replicate group", en = "\\breplicate groups?\\b",
       ru = "<043f><043e><0432><0442><043e><0440><043d><044b><0445> <0432><0432><043e><0434><043e><0432>",
       tr = "tekrar enjeksiyon"),
  list(term = "control chart", en = "\\bcontrol charts?\\b",
       ru = "<043a><043e><043d><0442><0440><043e><043b><044c><043d>[^ ]* <043a><0430><0440><0442>", tr = "kontrol kart"),
  list(term = "capability", en = "\\bcapability\\b",
       ru = "<0432><043e><0441><043f><0440><043e><0438><0437><0432><043e><0434><0438><043c><043e><0441><0442>",
       tr = "yeterlili")
)

test_that("the fixed terms are translated the same way wherever they are used", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  rows <- i18n_cons_rows()
  rows <- rows[!is.na(rows$en), ]
  low <- function(x) tolower(enc2utf8(x))
  for (t in i18n_cons_terms) {
    hit <- grepl(t$en, rows$en, ignore.case = TRUE, perl = TRUE)
    if (!is.null(t$skip)) hit <- hit & !grepl(t$skip, rows$en, perl = TRUE)
    if (!is.null(t$max)) hit <- hit & nchar(rows$en) <= t$max
    expect_gt(sum(hit), 0L, label = paste("uses of", t$term))
    r <- rows[hit, ]
    bad_ru <- r[!grepl(low(i18n_u(t$ru)), low(r$ru), perl = TRUE), ]
    ok_tr <- if (is.null(t$skip_tr)) FALSE else grepl(t$skip_tr, r$en, perl = TRUE)
    not_tr <- if (is.null(t$tr_not)) FALSE else grepl(t$tr_not, low(r$tr), perl = TRUE)
    bad_tr <- r[(!grepl(low(i18n_u(t$tr)), low(r$tr), perl = TRUE) & !ok_tr) | not_tr, ]
    expect_identical(nrow(bad_ru), 0L, info = paste0(t$term, " (ru): ", paste(bad_ru$src, bad_ru$en, bad_ru$ru, sep = " = ",
                                                                             collapse = " | ")))
    expect_identical(nrow(bad_tr), 0L, info = paste0(t$term, " (tr): ", paste(bad_tr$src, bad_tr$en, bad_tr$tr, sep = " = ",
                                                                             collapse = " | ")))
  }
})

#Words that must not be used (the user's decisions for 1.4.0, inst/validation/manual_checks_1.4.0.md check 1):
#Russian injection is "vvod" (never "inzhektsiya" or "inektsiya"); LCQC's certificate is "pasport" in Russian, and
#"sertifikat" is left only for a supplier's certificate (CoA) of a lot or of the media; Turkish lot is "lot" (never
#"parti"; "partikul" is the particle).
i18n_cons_ru_inject <- i18n_u("<0438><043d><0436><0435><043a><0446>|<0438><043d><044a><0435><043a><0446>")
i18n_cons_ru_cert <- i18n_u("<0441><0435><0440><0442><0438><0444><0438><043a><0430><0442>")
i18n_cons_ru_cert_ok <- "(?i)\\bCoA\\b|\\bmedia\\b|^Attach a certificate|^The certificate was attached"
i18n_cons_tr_parti <- i18n_u("\\bparti(?!k<00fc>l)")
#the help sentence on attaching a supplier's CoA to a lot (db_registry_help_ru.md)
i18n_cons_ru_help_coa <- i18n_u("[*][*]<041f><0440><0438><043a><0440><0435><043f><0438><0442><044c> <0441><0435><0440><0442><0438><0444><0438><043a><0430><0442>[*][*][^.]*[.]")

test_that("Russian never says inzhektsiya and keeps sertifikat for a supplier's CoA; Turkish never says parti", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  expect_true(grepl(i18n_cons_tr_parti, i18n_u("Parti numaras<0131>"), ignore.case = TRUE, perl = TRUE))
  expect_false(grepl(i18n_cons_tr_parti, i18n_u("partik<00fc>l boyutu"), ignore.case = TRUE, perl = TRUE))
  rows <- i18n_cons_rows()
  low <- function(x) tolower(enc2utf8(x))
  inj <- rows[!is.na(rows$ru) & grepl(i18n_cons_ru_inject, low(rows$ru), perl = TRUE), ]
  expect_identical(nrow(inj), 0L, info = paste(inj$src, inj$ru, collapse = " | "))
  cert <- rows[!is.na(rows$ru) & grepl(i18n_cons_ru_cert, low(rows$ru), perl = TRUE) &
                 !grepl(i18n_cons_ru_cert_ok, rows$en, perl = TRUE), ]
  expect_identical(nrow(cert), 0L, info = paste(cert$src, cert$en, cert$ru, collapse = " | "))
  parti <- rows[!is.na(rows$tr) & grepl(i18n_cons_tr_parti, rows$tr, ignore.case = TRUE, perl = TRUE), ]
  expect_identical(nrow(parti), 0L, info = paste(parti$src, parti$tr, collapse = " | "))
  help <- file.path(shiny_app_dir, "help_mds")
  read <- function(f) paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  for (f in list.files(help, "_ru[.]md$", full.names = TRUE)) {
    txt <- low(gsub(i18n_cons_ru_help_coa, "", read(f), perl = TRUE))
    expect_false(grepl(i18n_cons_ru_inject, txt, perl = TRUE), label = paste(basename(f), "injection"))
    expect_false(grepl(i18n_cons_ru_cert, txt, perl = TRUE), label = paste(basename(f), "certificate"))
  }
  for (f in list.files(help, "_tr[.]md$", full.names = TRUE)) {
    expect_false(grepl(i18n_cons_tr_parti, read(f), ignore.case = TRUE, perl = TRUE), label = basename(f))
  }
})
