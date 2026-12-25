#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#LABELS of the standard test mixes (Phase 6 part 3, design/phase6_trending_exports_testmixes_spec.md 4, 6): the
#group "testmix" (preset and run titles, solute names, parameter labels), in English, Russian and Turkish. Rows are added to
#lcqc_labels() by .lcqc_label_table() (R/labels.R). Non-ASCII characters are escaped (\uXXXX) so the source stays
#ASCII.
#
#Codes: "preset:<preset>", "run:<preset>/<run>", "solute:<solute key>", "param:<parameter key>", "axis:<parameter
#key>" (the short radar axis label of a Tanaka parameter) and "term:<word>" (the words of the profile report). The
#names of the presets, runs, solutes and parameters are kept once, in the preset files (inst/testmixes/*.json, UTF-8),
#and read from there; a solute or parameter key used by several presets (uracil, toluene, k_EB...) is one code with
#the same names everywhere (a test checks it). The report words are below.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#The words of the profile report (lcqc_testmix_report()) and of the radar plot.
.lcqc_testmix_terms <- function() {
  v <- c(
    "term:profile", "Test-mix profile", "\u041f\u0440\u043e\u0444\u0438\u043b\u044c \u0442\u0435\u0441\u0442\u043e\u0432\u043e\u0439 \u0441\u043c\u0435\u0441\u0438", "Test kar\u0131\u015f\u0131m\u0131 profili",
    "term:parameter", "Parameter", "\u041f\u0430\u0440\u0430\u043c\u0435\u0442\u0440", "Parametre",
    "term:column", "Column", "\u041a\u043e\u043b\u043e\u043d\u043a\u0430", "Kolon",
    "term:reference", "reference", "\u044d\u0442\u0430\u043b\u043e\u043d", "referans",
    "term:not_measured", "not measured", "\u043d\u0435 \u0438\u0437\u043c\u0435\u0440\u0435\u043d\u043e", "\u00f6l\u00e7\u00fclmedi",
    "term:scale_auto", "Each axis from 0 to 1.1 \u00d7 the largest value shown", "\u041a\u0430\u0436\u0434\u0430\u044f \u043e\u0441\u044c \u043e\u0442 0 \u0434\u043e 1,1 \u00d7 \u043d\u0430\u0438\u0431\u043e\u043b\u044c\u0448\u0435\u0433\u043e \u043f\u043e\u043a\u0430\u0437\u0430\u043d\u043d\u043e\u0433\u043e \u0437\u043d\u0430\u0447\u0435\u043d\u0438\u044f", "Her eksen 0'dan g\u00f6sterilen en b\u00fcy\u00fck de\u011ferin 1,1 kat\u0131na kadar",
    "term:scale_fixed", "Fixed axis ranges", "\u0424\u0438\u043a\u0441\u0438\u0440\u043e\u0432\u0430\u043d\u043d\u044b\u0435 \u0434\u0438\u0430\u043f\u0430\u0437\u043e\u043d\u044b \u043e\u0441\u0435\u0439", "Sabit eksen aral\u0131klar\u0131",
    "term:analyses", "Analyses used", "\u0418\u0441\u043f\u043e\u043b\u044c\u0437\u043e\u0432\u0430\u043d\u043d\u044b\u0435 \u0430\u043d\u0430\u043b\u0438\u0437\u044b", "Kullan\u0131lan analizler",
    "term:created", "Created", "\u0421\u043e\u0437\u0434\u0430\u043d", "Olu\u015fturuldu",
    "term:run", "Run", "\u0410\u043d\u0430\u043b\u0438\u0437", "Analiz",
    "term:page", "Page", "\u0421\u0442\u0440\u0430\u043d\u0438\u0446\u0430", "Sayfa"
  )
  m <- matrix(v, ncol = 4L, byrow = TRUE)
  data.frame(what = "testmix", code = m[, 1], en = m[, 2], ru = m[, 3], tr = m[, 4], stringsAsFactors = FALSE)
}

#The rows: data.frame(what, code, en, ru, tr), as .lcqc_label_rows(): the names of the preset files, then the report
#words. A code met again (a solute or parameter of several presets) keeps its first names.
.lcqc_testmix_label_rows <- function() {
  rows <- list()
  add <- function(code, x) {
    rows[[length(rows) + 1L]] <<- data.frame(what = "testmix", code = code, en = .lcqc_tm_txt(x$en),
                                            ru = .lcqc_tm_txt(x$ru %||% x$en), tr = .lcqc_tm_txt(x$tr %||% x$en),
                                            stringsAsFactors = FALSE)
  }
  for (p in .lcqc_testmix_all()) {
    add(paste0("preset:", p$preset), p$title)
    for (r in p$runs) {
      add(paste0("run:", p$preset, "/", r$run), r$title)
      for (s in r$solutes) add(paste0("solute:", s$key), s$name)
      for (q in r$params) {
        add(paste0("param:", q$key), q$label)
        if (!is.null(q$short)) add(paste0("axis:", q$key), q$short)
      }
    }
  }
  out <- if (length(rows)) do.call(rbind, rows) else
    data.frame(what = character(), code = character(), en = character(), ru = character(), tr = character(),
               stringsAsFactors = FALSE)
  out <- rbind(out, .lcqc_testmix_terms())
  out <- out[!duplicated(out$code), , drop = FALSE]
  rownames(out) <- NULL
  out
}

#One text (UTF-8) from a JSON value; NA when missing.
.lcqc_tm_txt <- function(x) {
  x <- unlist(x)
  if (!length(x) || is.na(x[1])) return(NA_character_)
  enc2utf8(as.character(x[1]))
}
