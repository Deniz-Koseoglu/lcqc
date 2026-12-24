#Peak editor PE3, build 2 (design/peak_editor_spec.md 4.7, 4.12, 5.5, 5.6, 5.9 and the app tests of section 8): the marks of manual
#peak edits inside LCQC and nowhere else. "4*" labels on the plot of the peak markers (chrom_plot(lab = ), .detect_plot()), the
#"Edited" column of the tab 4 peak table, the Target Peaks line, the information lines and their translation (info_translator.R,
#info_lines.json, translation.json), the export section, the peak numbers of tabs 8 and 9 carried over after Apply, the words in
#EN/RU/TR and the tab 4 help; and the PDF report of an edited analysis, which carries no edit mark (the user's decision Q2). There is
#no certificate yet (Phase 3 WP4): the report is the only printed document. Bundled data and synthetic chromatograms only.

pe3b_q <- function(e) suppressWarnings(suppressMessages({ o <- NULL; invisible(utils::capture.output(o <- e)); o }))
pe3b_skip <- function(...) {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  for (p in c("shiny", "shinyjs", "shinyhelper", "plotly", "DT", "htmlwidgets", "htmltools", "jsonlite", ...)) skip_if_not_installed(p)
}
#Gaussian peaks c(rt, height, sd) on white noise
pe3b_gch <- function(pk, n = 2500, dt = 0.002, noise = 0.05, seed = 1) {
  set.seed(seed)
  t <- seq(0, by = dt, length.out = n)
  data.frame(Time = t, Signal = rowSums(sapply(pk, function(p) p[2] * exp(-0.5 * ((t - p[1]) / p[3])^2))) + stats::rnorm(n, sd = noise))
}
#peak 1 alone, a fused pair (2.0, 2.075), a small peak at 2.8, peaks at 3.5 and 4.3 alone: the Target mode (4 peaks) reports the pair
#as one peak and leaves out the small one; the manual mode finds the pair
pe3b_chrom <- function() pe3b_gch(list(c(1.0, 100, 0.02), c(2.0, 100, 0.02), c(2.075, 60, 0.02), c(2.8, 2, 0.02), c(3.5, 80, 0.025), c(4.3, 50, 0.03)))
pe3b_cache <- new.env()
pe3b_det <- function(key = "target") {
  if (is.null(pe3b_cache[[key]])) pe3b_cache[[key]] <- pe3b_q(switch(key,
    target = chrom_detect(pe3b_chrom(), npeaks = 4, tp_escalate = FALSE, plotset = "make"),
    manual = chrom_detect(pe3b_chrom(), plotset = "make")))
  pe3b_cache[[key]]
}
pe3b_pk <- function(x) (if (is.list(x$results)) x$results else x)$Peak_Extents
#The edit log of the Target result with a moved end (peak at 3.5), a split (the pair at its valley) and an added peak (at 2.8)
pe3b_log <- function(det = pe3b_det("target")) {
  pe <- pe3b_pk(det)
  i2 <- which.min(abs(pe$rt_finmax - 2.0)); i5 <- which.min(abs(pe$rt_finmax - 3.5))
  add <- lcqc_peak_edit_candidate(det, rt_click = 2.8, span = 2)
  skip_if(!isTRUE(add$ok), "the small peak is not offered for adding")
  lcqc_peak_edits(rbind(
    data.frame(action = "set", rt_apex = pe$rt_finmax[i5], limit = "end", rt_to = pe$rt_ends[i5] - 0.02, how = NA_character_, rt_lo = NA_real_,
               rt_hi = NA_real_, rt_new = NA_real_, stringsAsFactors = FALSE),
    data.frame(action = "split", rt_apex = pe$rt_finmax[i2], limit = NA_character_, rt_to = 2.042, how = NA_character_, rt_lo = NA_real_,
               rt_hi = NA_real_, rt_new = NA_real_, stringsAsFactors = FALSE),
    as.data.frame(add$row)[, c("action", "rt_apex", "limit", "rt_to", "how", "rt_lo", "rt_hi", "rt_new")]))
}
pe3b_edited <- function() {
  if (is.null(pe3b_cache$edited)) pe3b_cache$edited <- pe3b_q(lcqc_peak_edit(pe3b_det("target"), pe3b_log()))
  pe3b_cache$edited
}
#The labels of the peak apices as the app shows them (ggplotly of the plot of the peak markers)
pe3b_plot_labels <- function(p) {
  b <- plotly::plotly_build(pe3b_q(plotly::ggplotly(p)))
  unlist(lapply(b$x$data, function(d) if (!is.null(d$mode) && grepl("text", d$mode)) as.character(d$text)))
}
#The translations of the app's word files (the per-tab JSON files, as the app merges them)
pe3b_words <- function(files = NULL) {
  fs <- if (is.null(files)) setdiff(list.files(file.path(shiny_app_dir, "www", "i18n"), "[.]json$", full.names = TRUE),
                                    file.path(shiny_app_dir, "www", "i18n", "translation.json")) else file.path(shiny_app_dir, "www", "i18n", files)
  tr <- unlist(lapply(fs, function(f) jsonlite::read_json(f)$translation), recursive = FALSE)
  d <- data.frame(en = vapply(tr, function(x) as.character(x$en), ""), ru = vapply(tr, function(x) as.character(x$ru %||% NA), ""),
                  tr = vapply(tr, function(x) as.character(x$tr %||% NA), ""), stringsAsFactors = FALSE)
  d[!duplicated(d$en), ]
}
pe3b_i18n <- function(lang = "en") {
  if (lang == "en") return(list(t = function(x, ...) x))
  w <- pe3b_words()
  list(t = function(x, ...) { j <- match(x, w$en); if (is.na(j) || is.na(w[[lang]][j])) x else w[[lang]][j] })
}
pe3b_n_s <- function(s) sum(gregexpr("%s", s, fixed = TRUE)[[1]] > 0)

# ---- "4*" on the plot of the peak markers (5.6) -------------------------------------------------------------------------------------

test_that("chrom_plot(lab = ): NULL changes nothing; labels per row are shown, the peaks still selected and highlighted by their IDs", {
  skip_if_not_installed("ggplot2")
  det <- pe3b_det("manual"); r <- det$results
  args <- list(chrom_df = r$Chromatogram, ptab = r$Peak_Extents, chrom_vars = colnames(r$Chromatogram)[1:2], norm_chrom = FALSE, id = "peak",
               apex = "ind_finmax", inf = c("ind_linf", "ind_rinf"), bound = c("ind_starts", "ind_ends"), lablim = NA, draw = FALSE)
  p0 <- pe3b_q(do.call(chrom_plot, args))
  p1 <- pe3b_q(do.call(chrom_plot, c(args, list(lab = NULL))))
  expect_equal(ggplot2::ggplot_build(p1)$data, ggplot2::ggplot_build(p0)$data)
  n <- nrow(r$Peak_Extents)
  lab <- paste0(r$Peak_Extents$peak, c("*", rep("", n - 1)))
  expect_no_warning(p2 <- pe3b_q(do.call(chrom_plot, c(args, list(lab = lab, hlt = 2, which_peaks = 1:2)))))
  expect_setequal(pe3b_plot_labels(p2), c("1*", "2"))
  #(the same peaks and markers, the highlighted apex in its colour, as the plot labelled by the IDs)
  p3 <- pe3b_q(do.call(chrom_plot, c(args, list(hlt = 2, which_peaks = 1:2))))
  k <- which(vapply(p2$layers, function(l) inherits(l$geom, "GeomPoint"), TRUE))
  expect_equal(ggplot2::ggplot_build(p2)$data[[k]][, c("x", "y", "colour")], ggplot2::ggplot_build(p3)$data[[k]][, c("x", "y", "colour")])
  expect_setequal(pe3b_plot_labels(p3), c("1", "2"))
  expect_error(pe3b_q(do.call(chrom_plot, c(args, list(lab = "1*")))), "one label for each row")
})

test_that("the plot of the peak markers labels the peaks an edit changed \"4*\" (not those only re-measured); an unedited plot is unchanged", {
  pe3b_skip()
  tp <- pe3b_det("target"); ed <- pe3b_edited()
  expect_null(lcqc:::.detect_plot_lab(tp$results$Peak_Extents))
  expect_identical(pe3b_plot_labels(tp$plots$Chromatogram), as.character(tp$results$Peak_Extents$peak))
  #(the plot drawn again from an unedited result is the detection's own)
  expect_equal(ggplot2::ggplot_build(pe3b_q(lcqc:::.detect_plot(tp$results)))$data, ggplot2::ggplot_build(tp$plots$Chromatogram)$data)
  pe <- ed$results$Peak_Extents
  want <- paste0(pe$peak, ifelse(!is.na(pe$edit) & pe$edit != "recomputed", "*", ""))
  expect_identical(lcqc:::.detect_plot_lab(pe), want)
  expect_true(any(grepl("\\*$", want))); expect_true(any(!grepl("\\*$", want)))
  expect_identical(pe3b_plot_labels(ed$plots$Chromatogram), want)
  #only re-measured: no star; only re-measured everywhere: the plain numbers (NULL)
  x <- pe; x$edit <- ifelse(is.na(x$edit), NA_character_, "recomputed")
  expect_null(lcqc:::.detect_plot_lab(x))
  x$edit[1] <- "moved,joined"
  expect_identical(lcqc:::.detect_plot_lab(x)[1], "1*")
})

# ---- export (5.6) --------------------------------------------------------------------------------------------------------------------

test_that("the export holds a MANUAL PEAK EDITS section with the edits in words and the log; an unedited export has none", {
  tp <- pe3b_det("target"); ed <- pe3b_edited()
  rd <- function(x) {
    d <- tempfile("pe3x_"); dir.create(d); on.exit(unlink(d, recursive = TRUE))
    pe3b_q(chrom_export(list(pks = x), expath = d, plot_format = "pdf"))
    f <- list.files(d, "LCQC_Results[.]tab$", recursive = TRUE, full.names = TRUE)
    readLines(f, warn = FALSE, encoding = "UTF-8")
  }
  a <- rd(tp); b <- rd(ed)
  expect_false(any(grepl("MANUAL PEAK EDITS", a, fixed = TRUE)))
  i <- grep("^MANUAL PEAK EDITS", b)
  expect_length(i, 1)
  expect_gt(i, grep("^PEAK TABLE", b))
  expect_lt(i, grep("^CHROMATOGRAM", b))
  for (l in lcqc_peak_edit_text(ed)) expect_true(l %in% b, info = l)
  h <- grep("^Edit log", b)
  expect_match(b[h + 1], "^action\trt_apex\t", perl = TRUE)
  expect_identical(length(strsplit(b[h + 2], "\t")[[1]]), ncol(ed$results$Peak_Edits$log) - 1L)   #(the row in words left out)
  expect_identical(sum(nzchar(b[(h + 2):(h + 1 + nrow(ed$results$Peak_Edits$log))])), nrow(ed$results$Peak_Edits$log))
  expect_match(b[h + 2], "^set\t")
})

# ---- information lines (4.7) and their translation -----------------------------------------------------------------------------------

test_that("every information line of manual edits is translated with its values (EN/RU/TR) and is in the shipped translation.json", {
  pe3b_skip()
  e <- new.env(); sys.source(file.path(shiny_app_dir, "utils", "info_translator.R"), envir = e)
  rd <- function(f) jsonlite::fromJSON(file.path(shiny_app_dir, "www", "i18n", f))$translation
  info <- rd("info_lines.json"); merged <- rd("translation.json")
  #the templates of R/peak_edit.R (4.7), each once
  src <- paste(readLines(test_path("..", "..", "R", "peak_edit.R"), warn = FALSE), collapse = "\n")
  pats <- e$peak_edit_info_patterns
  expect_length(pats, 13)
  vals <- list(c("4"), c("5", "1", "2", "2", "0"), c("3.500", "3.614", "3.594"), c("3.500", "3.614", "3.594"), c("2.000", "2.074", "2.030", "2.042"),
               c("2.000", "2.074", "2.042"), c("2.000", "2.074", "1.916"), c("2.074", "2.000"), c("1.000"), c("2.000", "2.042", "2.074", "F"),
               c("2.800", "2.732", "2.858", "B", "16.32"), c("2"), character(0))
  for (k in seq_along(pats)) {
    key <- pats[[k]]$key
    expect_true(grepl(key, src, fixed = TRUE), info = key)           # the package writes this sentence
    row <- info[info$en == key, ]
    expect_equal(nrow(row), 1, info = key)
    expect_true(key %in% merged$en, info = key)                      # in the shipped translation.json too
    expect_equal(pe3b_n_s(key), length(vals[[k]]), info = key)
    line <- if (length(vals[[k]])) do.call(sprintf, c(list(key), as.list(vals[[k]]))) else key
    expect_true(grepl(e$peak_edit_info_start, line), info = key)
    keys <- character(0)
    expect_identical(e$translate_info_line(line, list(t = function(s) { keys <<- c(keys, s); s })), line, info = key)
    expect_identical(keys, key)
    for (l in c("ru", "tr")) {
      expect_equal(pe3b_n_s(row[[l]]), pe3b_n_s(key), info = paste(l, key))
      tl <- list(t = function(s) { j <- match(s, info$en); if (is.na(j)) s else info[[l]][j] })
      tx <- e$translate_info_line(line, tl)
      expect_identical(tx, if (length(vals[[k]])) do.call(sprintf, c(list(row[[l]]), as.list(vals[[k]]))) else row[[l]], info = paste(l, key))
      expect_false(identical(tx, line), info = paste(l, key))
      for (v in vals[[k]]) expect_true(grepl(v, tx, fixed = TRUE), info = paste(l, key, v))
    }
  }
  #the lines of a real edited result (a move, a split and an added peak) are all matched; a translation that lost a value is not used
  ed <- pe3b_edited()
  il <- strsplit(ed$results$information, "\n")[[1]]
  el <- il[grepl(e$peak_edit_info_start, il)]
  expect_gte(length(el), 6)
  for (line in el) {
    keys <- character(0)
    e$translate_info_line(line, list(t = function(s) { keys <<- c(keys, s); s }))
    expect_true(length(keys) == 1 && keys %in% info$en, info = line)
  }
  bad <- list(t = function(s) if (startsWith(s, "Peak at %s min: end moved")) "Peak moved." else s)
  l3 <- sprintf(pats[[4]]$key, "3.500", "3.614", "3.594")
  expect_identical(e$translate_info_line(l3, bad), l3)
  #the other information lines are not taken for edit lines
  for (line in strsplit(pe3b_det("target")$results$information, "\n")[[1]]) expect_false(grepl(e$peak_edit_info_start, line) &&
                                                                                    !is.null(e$translate_peak_edit_line(line, list(t = identity))), info = line)
})

# ---- the words of 4.12 and 5.9, and the help -----------------------------------------------------------------------------------------

test_that("every refusal of the package and every word of the editor and its displays has Russian and Turkish with the same values", {
  pe3b_skip()
  w <- pe3b_words("zz_peak_editor.json")
  keys <- unlist(lcqc:::.PE_KEYS)
  for (k in c(keys, lcqc:::.PE_TAGS, "Edited", "Edit peaks…", "Peaks edited by hand: %s", "Number of peaks after manual edits: %s (target %s)",
              "Split the peak here", "Add a peak here", "Peak %s split at %s min; the new peak %s has its top at %s min.",
              "Peak %s added, top at %s min (S/N %s).",
              "Peak %s was deleted or merged by the manual peak edits, so the field %s was cleared: choose another peak.",
              "Peaks deleted or merged by the manual peak edits were taken out of the peak lists: %s.",
              "Peaks deleted or merged by the manual peak edits were taken out of the report selection, with their names and concentrations: %s.")) {
    j <- match(k, w$en)
    expect_false(is.na(j), info = k)
    if (is.na(j)) next
    for (l in c("ru", "tr")) {
      expect_true(!is.na(w[[l]][j]) && nzchar(w[[l]][j]) && w[[l]][j] != k, info = paste(l, k))
      expect_equal(pe3b_n_s(w[[l]][j]), pe3b_n_s(k), info = paste(l, k))
    }
  }
  #the keys added by the review of PE1 (4.13) among them
  expect_true(all(c("no_start", "no_end", "no_drop", "no_nb_left", "no_nb_right", "invalid", "invalid_row", "nb_sep_left", "nb_sep_right",
                    "split_done", "click_room", "last") %in% names(lcqc:::.PE_KEYS)))
  #the words of the labels the tabs compose their notices with
  w8 <- pe3b_words()
  for (k in c("Dead Time Peak", "Theoretical Plates", "Retention Factors", "Resolution", "Separation Factors", "Peak-to-Valley Ratio",
              "Reference Peak (Relative Retention)")) expect_false(is.na(match(k, w8$en)), info = k)
})

test_that("the tab 4 help describes the editor in all three languages, after Manual Peak Filtering", {
  pe3b_skip()
  heads <- c(en = "#### Editing peaks by hand (Edit peaks…)",
             ru = "#### Ручная правка пиков (Редактировать пики…)",
             tr = "#### Pikleri elle düzenleme (Pikleri düzenle…)")
  mpf <- c(en = "#### Manual Peak Filtering", ru = "#### Ручной отбор пиков",
           tr = "#### Manuel Pik Filtreleme")
  for (lang in names(heads)) {
    txt <- readLines(file.path(shiny_app_dir, "help_mds", sprintf("tab4_help_%s.md", lang)), warn = FALSE, encoding = "UTF-8")
    h <- grep("^#### ", txt)
    i <- which(txt == heads[[lang]])
    expect_length(i, 1)
    expect_identical(txt[h[which(h == i) - 1]], mpf[[lang]], info = lang)
    sec <- paste(txt[i:(h[which(h == i) + 1] - 1)], collapse = " ")
    for (x in c("4*", "Ctrl+Z", "Ctrl+Y", "S/N", "MANUAL PEAK EDITS", "PDF")) expect_true(grepl(x, sec, fixed = TRUE), info = paste(lang, x))
    #(right after the section on Manual Peak Filtering, which keeps its place before the references)
    expect_identical(which(h == i), length(h) - 1L, info = lang)
  }
})

# ---- tab 4: the peak table, the Target Peaks line, the information (5.6) -------------------------------------------------------------

#Tab 4 with the app's utilities and the peak editor (their source() lines left out), notices and dialogs collected
pe3b_t4_env <- function() {
  suppressPackageStartupMessages({ library(shiny); library(shinyjs); library(shinyhelper); library(plotly); library(DT) })
  e <- new.env(parent = globalenv())
  for (f in c("utils/tag_utils.R", "utils/messages.R", "utils/helper.R", "utils/session_state.R", "utils/input_help.R", "utils/range_badges.R",
              "utils/help_buttons.R", "utils/lcqc_adapter.R", "utils/info_translator.R", "utils/peak_editor.R",
              "server_modules/tab4_peak_detect_server.R")) {
    code <- readLines(file.path(shiny_app_dir, f), warn = FALSE, encoding = "UTF-8")
    suppressPackageStartupMessages(eval(parse(text = code[!grepl("^\\s*source\\(", code)], encoding = "UTF-8"), envir = e))
  }
  e$notes <- character(0)
  e$showNotification <- function(ui, ..., type = "default") { e$notes <- c(e$notes, paste(as.character(ui), collapse = " ")); invisible("id") }
  e$showModal <- function(ui, ...) invisible(); e$removeModal <- function(...) invisible()
  e$withProgress <- function(expr, ...) expr; e$incProgress <- function(...) invisible(); e$Sys.sleep <- function(...) invisible()
  e
}
pe3b_proxy <- function(env) structure(list(env = env), class = "pe3bproxy")
`$.pe3bproxy` <- function(x, name) get(name, envir = .subset2(x, "env"))
#Runs tab 4 with the stand-in detection 'det' and the translator 'i18n': expr_fun(env, session, sync, e, output)
pe3b_t4_run <- function(expr_fun, det, i18n = list(t = function(x, ...) x)) {
  e <- pe3b_t4_env()
  cfg <- jsonlite::read_json(file.path(shiny_app_dir, "config", "default_settings.json"))
  rv <- shiny::reactiveValues
  sync <- rv(infile = rv(chromatogram = NULL, completed = TRUE), baseline = rv(completed = TRUE), smoothing = rv(completed = TRUE),
             peak_detection = rv(completed = FALSE, outputs = NULL), integration = rv(completed = FALSE, outputs = NULL),
             deconvolution = rv(completed = FALSE, outputs = NULL), symmetry = rv(completed = FALSE, outputs = NULL),
             metrics = rv(completed = FALSE, tplate_outputs = NULL), status_bar = rv(file_name = "run1.txt"))
  e$chrom_detect_call <- function(params) det
  pe3b_q(shiny::testServer(e$peak_detect_server, args = list(sync = sync, main_input = list(), config = cfg, i18n = i18n), {
    session$setInputs(pdet_mode = "target", target_npeaks = 4, target_by = "area", mpts_signal = 3, mpts_deriv = 3, apex_pars_liftoff = 0,
                      apex_pars_touchdown = 0.1, crosspts_signal = 2, crosspts_deriv = 2, use_manual_amp_thres = TRUE, manual_amp_thres = NA,
                      amp_thres_method = character(0), sens_fd = 50, sens_sd = 1, enable_fast_chrom = FALSE, sn_win = 5)
    sync$infile$chromatogram <- pe3b_chrom()
    session$flushReact()
    session$setInputs(apply_peak_detection = 1)
    expr_fun(pe3b_proxy(environment()), session, sync, e, output)
  }))
  invisible(e)
}
pe3b_html <- function(x) paste(as.character(if (is.list(x) && !is.null(x$html)) x$html else x), collapse = " ")

test_that("tab 4 after Apply: the Edited column in words, \"4*\" on the plot, the edit lines in the information and the Target line; none before", {
  pe3b_skip()
  tp <- pe3b_det("target"); lg <- pe3b_log(tp); ed <- pe3b_q(lcqc_peak_edit(tp, lg))
  mark <- list(t = function(x, ...) if (x %in% c(lcqc:::.PE_TAGS, "Edited", "Number of peaks after manual edits: %s (target %s)")) paste0("~", x) else x)
  pe3b_t4_run(function(env, session, sync, e, output) {
    expect_identical(sync$peak_detection$outputs, tp)
    tb0 <- pe3b_html(output$peak_extents_table)
    expect_false(grepl("~Edited", tb0, fixed = TRUE))
    expect_false(grepl("~", pe3b_html(output$peak_info_text), fixed = TRUE))
    expect_false(grepl("lcqc-pe-target-note", pe3b_html(output$target_table), fixed = TRUE))
    pl0 <- pe3b_html(output$peak_plot)
    expect_false(grepl("[0-9]\\*", pl0))
    expect_true(env$pe_on_apply(lg, integer(0))); session$flushReact()
    expect_identical(sync$peak_detection$outputs$results, ed$results)
    tb <- pe3b_html(output$peak_extents_table)
    expect_match(tb, "~Edited", fixed = TRUE)
    #(the cells come from the server: the words are those of pe_t4_edit_words())
    expect_identical(e$pe_t4_edit_words(c(NA, "split", "moved,joined"), mark$t), c("", "~split", "~moved, ~joined"))
    #(the column right after Excluded)
    expect_true(regexpr("Excluded<", tb, fixed = TRUE) < regexpr("~Edited<", tb, fixed = TRUE))
    expect_true(regexpr("~Edited<", tb, fixed = TRUE) < regexpr("Group ID<", tb, fixed = TRUE))
    pl <- pe3b_html(output$peak_plot)
    for (lab in lcqc:::.detect_plot_lab(ed$results$Peak_Extents)[grepl("\\*", lcqc:::.detect_plot_lab(ed$results$Peak_Extents))]) {
      expect_match(pl, paste0("\"", gsub("*", "\\\\*", lab, fixed = TRUE), "\""), info = lab)
    }
    inf <- pe3b_html(output$peak_info_text)
    for (l in lcqc_peak_edit_text(ed)) expect_match(inf, l, fixed = TRUE)
    expect_match(inf, "After manual edits: 6 peaks", fixed = TRUE)
    tt <- pe3b_html(output$target_table)
    expect_match(tt, "~Number of peaks after manual edits: 6 (target 4)", fixed = TRUE)
    #(the Target notice of Apply)
  }, det = tp, i18n = mark)
})

test_that("the information of an edited result is shown in Russian and Turkish, with its values", {
  pe3b_skip()
  tp <- pe3b_det("target"); lg <- pe3b_log(tp); ed <- pe3b_q(lcqc_peak_edit(tp, lg))
  ev <- new.env(); sys.source(file.path(shiny_app_dir, "utils", "info_translator.R"), envir = ev)
  for (lang in c("ru", "tr")) {
    i18n <- pe3b_i18n(lang)
    pe3b_t4_run(function(env, session, sync, e, output) {
      env$pe_on_apply(lg, integer(0)); session$flushReact()
      inf <- pe3b_html(output$peak_info_text)
      for (l in lcqc_peak_edit_text(ed)) {
        expect_false(grepl(l, inf, fixed = TRUE), info = paste(lang, l))
        tx <- ev$translate_info_line(l, i18n)
        expect_false(identical(tx, l), info = paste(lang, l))
        expect_true(grepl(tx, inf, fixed = TRUE), info = paste(lang, tx))
      }
      tb <- pe3b_html(output$peak_extents_table)
      expect_match(tb, paste0(i18n$t("Edited"), "<"), fixed = TRUE)
      expect_identical(e$pe_t4_edit_words("added,moved", i18n$t), paste(i18n$t("added"), i18n$t("moved"), sep = ", "))
    }, det = tp, i18n = i18n)
  }
})

# ---- tabs 8 and 9: the peak numbers after Apply (5.5) --------------------------------------------------------------------------------

#Tab 8 (Performance Metrics) or tab 9 (Report) with the app's utilities, notices and the updates of its inputs collected
pe3b_mod_env <- function(module_file) {
  suppressWarnings(suppressPackageStartupMessages({ library(shiny); library(shinyjs); library(shinyhelper); library(plotly); library(DT); library(ggplot2) }))
  e <- new.env(parent = globalenv())
  for (f in c(module_file, "utils/lcqc_adapter.R", "utils/messages.R", "utils/helper.R", "utils/session_state.R", "utils/info_translator.R",
              "utils/tag_utils.R", "utils/range_badges.R", "utils/peak_picker_modal.R", "utils/peak_indices_badge.R",
              "utils/empty_state.R", "utils/input_help.R", "utils/help_buttons.R")) {
    code <- readLines(file.path(shiny_app_dir, f), warn = FALSE, encoding = "UTF-8")
    suppressPackageStartupMessages(eval(parse(text = code[!grepl("^\\s*source\\(", code)], encoding = "UTF-8"), envir = e))
  }
  e$notes <- character(0); e$queue <- list(); e$sel <- list()
  e$showNotification <- function(ui, ..., type = "default") { e$notes <- c(e$notes, paste(as.character(ui), collapse = " ")); invisible("id") }
  up <- function(session, inputId, label = NULL, value = NULL, ...) { if (!is.null(value)) e$queue[[length(e$queue) + 1]] <- list(id = inputId, value = value); invisible() }
  e$updateTextInput <- up; e$updateNumericInput <- up
  e$updateSelectInput <- function(session, inputId, label = NULL, choices = NULL, selected = NULL, ...) {
    if (!is.null(selected)) e$sel[[length(e$sel) + 1]] <- list(id = inputId, selected = selected); invisible() }
  e$shinyDirChoose <- function(...) invisible()
  e
}
#Flushes and sends the updated values back as the browser would
pe3b_echo <- function(e, session) {
  for (k in 1:10) { session$flushReact(); if (!length(e$queue)) break
    q <- e$queue; e$queue <- list(); vals <- list(); for (it in q) vals[[it$id]] <- it$value; do.call(session$setInputs, vals) }
}
pe3b_sync <- function(det, excl = integer(0)) {
  rv <- shiny::reactiveValues
  rv(infile = rv(completed = TRUE), peak_detection = rv(outputs = det, completed = TRUE, excluded_peaks = excl),
     integration = rv(outputs = NULL, completed = FALSE), deconvolution = rv(completed = FALSE), symmetry = rv(completed = FALSE),
     metrics = rv(completed = FALSE))
}

test_that("tab 8 after Apply: every peak-number field keeps its peaks under the new numbers; gone peaks are cleared with a notice; a detection refills", {
  pe3b_skip()
  base <- pe3b_det("manual"); pe <- base$results$Peak_Extents
  skip_if(nrow(pe) < 6, "unexpected peaks")
  #delete peak 2 (alone? whichever: by its top) and merge peak 4 into its fused neighbour when there is one; here: delete 2 and 4
  lg <- lcqc_peak_edits(data.frame(action = "delete", rt_apex = pe$rt_finmax[c(2, 4)]))
  ed <- pe3b_q(lcqc_peak_edit(base, lg))
  map <- lcqc_peak_renumber(seq_len(nrow(pe)), base, to = ed)
  expect_true(is.na(map[2]) && is.na(map[4]))
  e <- pe3b_mod_env("server_modules/tab8_performance_metrics_server.R")
  cfg <- jsonlite::read_json(file.path(shiny_app_dir, "config", "default_settings.json"))
  s <- pe3b_sync(base)
  pe3b_q(shiny::testServer(e$performance_metrics_server, args = list(sync = s, config = cfg, i18n = list(t = function(x, ...) x)), {
    session$setInputs(tplate_t0_peak_index = 1, retf_t0_peak_index = 2, res_ks_peak_index = 3, sepf_ks_peak_index = 5,
                      retf_peaks_manual = "", res_peaks1_manual = "", res_peaks2_manual = "", pv_peaks1_manual = "", pv_peaks2_manual = "",
                      sepf_peaks1_manual = "", sepf_peaks2_manual = "")
    pe3b_echo(e, session)
    #(the refill of a detection: all peaks, neighbouring pairs)
    ids <- as.character(seq_len(nrow(pe)))
    expect_identical(input$retf_peaks_manual, paste(ids, collapse = ","))
    session$setInputs(retf_peaks_manual = "3,4,5,6", res_peaks1_manual = "1,3,5", res_peaks2_manual = "2,5,6", pv_peaks1_manual = "3",
                      pv_peaks2_manual = "5", sepf_peaks1_manual = "4", sepf_peaks2_manual = "5")
    session$userData$perf_set_retf_ref("6"); pe3b_echo(e, session)
    s$metrics$tplate_outputs <- list(x = 1)
    e$notes <- character(0); e$queue <- list()
    #Apply in tab 4: the renumbering first, then the edited result
    session$userData$lcqc_pe_renumber <- list(seq = 1L, map = map, excluded = integer(0))
    s$peak_detection$outputs <- ed
    pe3b_echo(e, session)
    expect_null(s$metrics$tplate_outputs)                                       # cleared as after a detection
    expect_equal(input$tplate_t0_peak_index, map[1])
    expect_true(is.na(input$retf_t0_peak_index))                                # peak 2 gone: cleared
    expect_equal(input$res_ks_peak_index, map[3])
    expect_equal(input$sepf_ks_peak_index, map[5])
    expect_identical(input$retf_peaks_manual, paste(map[c(3, 5, 6)], collapse = ","))
    expect_identical(input$res_peaks1_manual, paste(map[c(3, 5)], collapse = ","))
    expect_identical(input$res_peaks2_manual, paste(map[c(5, 6)], collapse = ","))
    expect_identical(input$pv_peaks1_manual, as.character(map[3])); expect_identical(input$pv_peaks2_manual, as.character(map[5]))
    #(the separation factor pair had a gone peak: the box left empty is filled again with the neighbouring pairs, as any empty box)
    ide <- seq_len(nrow(ed$results$Peak_Extents))
    expect_identical(input$sepf_peaks1_manual, paste(utils::head(ide, -1), collapse = ","))
    expect_identical(input$sepf_peaks2_manual, paste(ide[-1], collapse = ","))
    expect_identical(retf_ref_wanted(), as.character(map[6]))
    nt <- paste(e$notes, collapse = " ")
    expect_match(nt, "Peak 2 was deleted or merged by the manual peak edits, so the field Dead Time Peak (Retention Factors) was cleared", fixed = TRUE)
    expect_match(nt, "Retention Factors (4)", fixed = TRUE)
    expect_match(nt, "Resolution (2)", fixed = TRUE)
    expect_match(nt, "Separation Factors (4)", fixed = TRUE)
    #the same Apply seen again (e.g. another flush) changes nothing; another exclusion afterwards rebuilds the lists as before
    e$queue <- list(); session$flushReact(); expect_length(e$queue, 0)
    s$peak_detection$excluded_peaks <- 1L; pe3b_echo(e, session)
    left <- setdiff(seq_len(nrow(ed$results$Peak_Extents)), 1L)
    expect_identical(input$retf_peaks_manual, paste(left, collapse = ","))
    #a new detection (no renumbering): the lists are refilled as before
    session$userData$lcqc_pe_renumber <- NULL
    s$peak_detection$excluded_peaks <- integer(0)
    s$peak_detection$outputs <- base; pe3b_echo(e, session)
    expect_identical(input$retf_peaks_manual, paste(ids, collapse = ","))
    expect_identical(input$res_peaks1_manual, paste(utils::head(ids, -1), collapse = ","))
  }))
})

test_that("tab 8: exclusions renumbered by the same Apply do not rebuild the lists carried over; the excluded peaks are taken out of them", {
  pe3b_skip()
  base <- pe3b_det("manual"); pe <- base$results$Peak_Extents
  lg <- lcqc_peak_edits(data.frame(action = "delete", rt_apex = pe$rt_finmax[2]))
  ed <- pe3b_q(lcqc_peak_edit(base, lg))
  map <- lcqc_peak_renumber(seq_len(nrow(pe)), base, to = ed)
  e <- pe3b_mod_env("server_modules/tab8_performance_metrics_server.R")
  cfg <- jsonlite::read_json(file.path(shiny_app_dir, "config", "default_settings.json"))
  s <- pe3b_sync(base, excl = 6L)
  pe3b_q(shiny::testServer(e$performance_metrics_server, args = list(sync = s, config = cfg, i18n = list(t = function(x, ...) x)), {
    session$setInputs(retf_peaks_manual = "", res_peaks1_manual = "", res_peaks2_manual = "", pv_peaks1_manual = "", pv_peaks2_manual = "",
                      sepf_peaks1_manual = "", sepf_peaks2_manual = "")
    pe3b_echo(e, session)
    session$setInputs(retf_peaks_manual = "1,3,4", res_peaks1_manual = "3,4", res_peaks2_manual = "4,5")
    #Apply: peak 6 (excluded) is now 5, and the editor excluded the peak now numbered 3 (was 4)
    session$userData$lcqc_pe_renumber <- list(seq = 7L, map = map, excluded = c(map[4], map[6]))
    s$peak_detection$outputs <- ed
    s$peak_detection$excluded_peaks <- c(map[4], map[6])
    pe3b_echo(e, session)
    expect_identical(input$retf_peaks_manual, paste(map[c(1, 3)], collapse = ","))
    #(both pairs hold an excluded peak: the boxes left empty are filled again with the neighbouring pairs of the peaks left, as any
    #empty box)
    left <- setdiff(seq_len(nrow(ed$results$Peak_Extents)), c(map[4], map[6]))
    expect_identical(input$res_peaks1_manual, paste(utils::head(left, -1), collapse = ","))
    expect_identical(input$res_peaks2_manual, paste(left[-1], collapse = ","))
  }))
})

test_that("tab 9 after Apply: the report selection keeps its names and concentrations under the new numbers; gone peaks leave with theirs", {
  pe3b_skip("shinyFiles")
  base <- pe3b_det("manual"); pe <- base$results$Peak_Extents
  lg <- lcqc_peak_edits(data.frame(action = "delete", rt_apex = pe$rt_finmax[3]))
  ed <- pe3b_q(lcqc_peak_edit(base, lg))
  map <- lcqc_peak_renumber(seq_len(nrow(pe)), base, to = ed)
  suppressPackageStartupMessages(library(shinyFiles))
  e <- pe3b_mod_env("server_modules/tab9_report_server.R")
  cfg <- jsonlite::read_json(file.path(shiny_app_dir, "config", "default_settings.json"))
  s <- pe3b_sync(base)
  pe3b_q(shiny::testServer(e$report_server, args = list(sync = s, config = cfg, i18n = list(t = function(x, ...) x)), {
    session$setInputs(which_chart = "Peak Integration", peak_indices = "1,3,5", pnms = "Uracil; Toluene; Anisole", pconcs = "10,,30")
    pe3b_echo(e, session)
    e$queue <- list(); e$notes <- character(0)
    session$userData$lcqc_pe_renumber <- list(seq = 1L, map = map, excluded = integer(0))
    s$peak_detection$outputs <- ed
    pe3b_echo(e, session)
    expect_identical(input$peak_indices, paste(map[c(1, 5)], collapse = ","))
    expect_identical(input$pnms, "Uracil; Anisole")
    expect_identical(input$pconcs, "10,30")
    expect_match(paste(e$notes, collapse = " "), "taken out of the report selection, with their names and concentrations: 3.", fixed = TRUE)
    #renumbered only (no peak gone): the numbers change, names and concentrations stay
    session$setInputs(peak_indices = "4,5", pnms = "A; B", pconcs = "1,2")
    m2 <- lcqc_peak_renumber(seq_len(nrow(ed$results$Peak_Extents)), ed, to = base)
    session$userData$lcqc_pe_renumber <- list(seq = 2L, map = m2, excluded = integer(0))
    s$peak_detection$outputs <- base
    pe3b_echo(e, session)
    expect_identical(input$peak_indices, paste(m2[4:5], collapse = ","))
    expect_identical(input$pnms, "A; B"); expect_identical(input$pconcs, "1,2")
    #"all" stays all
    session$setInputs(peak_indices = "all")
    session$userData$lcqc_pe_renumber <- list(seq = 3L, map = map, excluded = integer(0))
    s$peak_detection$outputs <- ed
    e$queue <- list(); pe3b_echo(e, session)
    expect_identical(input$peak_indices, "all")
  }))
})

# ---- the fixes of the PE3 reviews ------------------------------------------------------------------------------------------------------

test_that("review 1, defect 4: the report selection \"all\" with names and concentrations carries them over peak by peak after Apply", {
  pe3b_skip("shinyFiles")
  tp <- pe3b_det("target"); pe <- tp$results$Peak_Extents
  skip_if(nrow(pe) != 4, "unexpected peaks")
  add <- lcqc_peak_edit_candidate(tp, rt_click = 2.8, span = 2)
  skip_if(!isTRUE(add$ok), "the small peak is not offered for adding")
  cols <- c("action", "rt_apex", "limit", "rt_to", "how", "rt_lo", "rt_hi", "rt_new")
  del1 <- data.frame(action = "delete", rt_apex = pe$rt_finmax[1], limit = NA_character_, rt_to = NA_real_, how = NA_character_,
                     rt_lo = NA_real_, rt_hi = NA_real_, rt_new = NA_real_, stringsAsFactors = FALSE)
  ed <- pe3b_q(lcqc_peak_edit(tp, lcqc_peak_edits(rbind(del1, as.data.frame(add$row)[, cols]))))
  map <- lcqc_peak_renumber(seq_len(nrow(pe)), tp, to = ed)
  expect_identical(map, c(NA, 1L, 3L, 4L))                            # peak 1 deleted, the added peak is the new peak 2
  suppressPackageStartupMessages(library(shinyFiles))
  e <- pe3b_mod_env("server_modules/tab9_report_server.R")
  cfg <- jsonlite::read_json(file.path(shiny_app_dir, "config", "default_settings.json"))
  s <- pe3b_sync(tp)
  pe3b_q(shiny::testServer(e$report_server, args = list(sync = s, config = cfg, i18n = list(t = function(x, ...) x)), {
    session$setInputs(which_chart = "Peak Integration", peak_indices = "all", pnms = "P@1; P@2; P@3.5; P@4.3", pconcs = "1,2,3,4")
    pe3b_echo(e, session); e$queue <- list(); e$notes <- character(0)
    session$userData$lcqc_pe_renumber <- list(seq = 1L, map = map, excluded = integer(0), excluded_before = integer(0))
    s$peak_detection$outputs <- ed
    pe3b_echo(e, session)
    expect_identical(input$peak_indices, "all")
    expect_identical(input$pnms, "P@2; ; P@3.5; P@4.3")                # (before: "P@1" on the peak at 2.0, "P@2" on the added one)
    expect_identical(input$pconcs, "2,,3,4")
    nt <- paste(e$notes, collapse = " ")
    expect_match(nt, "taken out of the report selection, with their names and concentrations: 1.", fixed = TRUE)
    expect_match(nt, "New peaks made by the manual peak edits (added or split off) have no name or concentration in the report yet: 2.", fixed = TRUE)
    #(the report reads them as 4 names, the new peak's empty: labelled "Peak 2" there)
    expect_identical(split_peak_names(input$pnms, 4), c("P@2", "", "P@3.5", "P@4.3"))
    #the same peaks under the same numbers (e.g. only a limit moved): the names are left as typed
    session$setInputs(pnms = "A,B,C,D", pconcs = "1,2,3,4")
    e$queue <- list(); e$notes <- character(0)
    session$userData$lcqc_pe_renumber <- list(seq = 2L, map = 1:4, excluded = integer(0), excluded_before = integer(0))
    s$peak_detection$outputs <- tp
    pe3b_echo(e, session)
    expect_identical(input$pnms, "A,B,C,D"); expect_identical(input$pconcs, "1,2,3,4")
    expect_length(e$notes, 0)
    #a new detection (no renumbering) leaves them as before
    session$userData$lcqc_pe_renumber <- NULL
    s$peak_detection$outputs <- ed; pe3b_echo(e, session)
    expect_identical(input$pnms, "A,B,C,D")
  }))
  #with exclusions: "all" named the peaks left after them; the exclusions before Apply say which
  ed2 <- pe3b_q(lcqc_peak_edit(tp, lcqc_peak_edits(del1)))
  m2 <- lcqc_peak_renumber(seq_len(nrow(pe)), tp, to = ed2)
  expect_identical(m2, c(NA, 1L, 2L, 3L))
  s <- pe3b_sync(tp, excl = 4L)
  pe3b_q(shiny::testServer(e$report_server, args = list(sync = s, config = cfg, i18n = list(t = function(x, ...) x)), {
    session$setInputs(which_chart = "Peak Integration", peak_indices = "", pnms = "A; B; C", pconcs = "")
    pe3b_echo(e, session); e$queue <- list(); e$notes <- character(0)
    session$userData$lcqc_pe_renumber <- list(seq = 1L, map = m2, excluded = 3L, excluded_before = 4L)
    s$peak_detection$outputs <- ed2
    s$peak_detection$excluded_peaks <- 3L
    pe3b_echo(e, session)
    expect_identical(input$pnms, "B; C")
    expect_identical(input$pconcs, "")
    expect_match(paste(e$notes, collapse = " "), "with their names and concentrations: 1.", fixed = TRUE)
  }))
})

test_that("review 1, defect 1: what tab 4 now publishes for Detect and review then Apply (two results, no map) keeps tab 9's and tab 8's numbers on their peaks", {
  pe3b_skip("shinyFiles")
  base <- pe3b_det("manual"); pe <- base$results$Peak_Extents
  skip_if(nrow(pe) < 6, "unexpected peaks")
  ed <- pe3b_q(lcqc_peak_edit(base, lcqc_peak_edits(data.frame(action = "delete", rt_apex = pe$rt_finmax[2]))))
  cfg <- jsonlite::read_json(file.path(shiny_app_dir, "config", "default_settings.json"))
  suppressPackageStartupMessages(library(shinyFiles))
  e <- pe3b_mod_env("server_modules/tab9_report_server.R")
  s <- pe3b_sync(ed)
  pe3b_q(shiny::testServer(e$report_server, args = list(sync = s, config = cfg, i18n = list(t = function(x, ...) x)), {
    session$setInputs(which_chart = "Peak Integration", peak_indices = "2,3", pnms = "Toluene; Anisole", pconcs = "10,20")
    pe3b_echo(e, session); e$queue <- list(); e$notes <- character(0)
    session$userData$lcqc_pe_renumber <- NULL
    s$peak_detection$outputs <- base; pe3b_echo(e, session)          # the review publishes the new detection
    s$peak_detection$outputs <- ed; pe3b_echo(e, session)            # its Apply completes it (no map)
    expect_identical(input$peak_indices, "2,3")
    expect_identical(input$pnms, "Toluene; Anisole"); expect_identical(input$pconcs, "10,20")
    expect_length(e$notes, 0)
  }))
  e8 <- pe3b_mod_env("server_modules/tab8_performance_metrics_server.R")
  s8 <- pe3b_sync(ed)
  pe3b_q(shiny::testServer(e8$performance_metrics_server, args = list(sync = s8, config = cfg, i18n = list(t = function(x, ...) x)), {
    session$setInputs(tplate_t0_peak_index = 2, retf_t0_peak_index = 2, res_ks_peak_index = 2, sepf_ks_peak_index = 2,
                      retf_peaks_manual = "", res_peaks1_manual = "", res_peaks2_manual = "", pv_peaks1_manual = "", pv_peaks2_manual = "",
                      sepf_peaks1_manual = "", sepf_peaks2_manual = "")
    pe3b_echo(e8, session); e8$queue <- list(); e8$notes <- character(0)
    session$userData$lcqc_pe_renumber <- NULL
    s8$peak_detection$outputs <- base; pe3b_echo(e8, session)
    s8$peak_detection$outputs <- ed; pe3b_echo(e8, session)
    expect_equal(input$tplate_t0_peak_index, 2)
    expect_equal(input$retf_t0_peak_index, 2)
    expect_length(e8$notes, 0)
    #(the lists refilled from the result, as after any detection)
    expect_identical(input$retf_peaks_manual, paste(seq_len(nrow(ed$results$Peak_Extents)), collapse = ","))
  }))
})

test_that("review 2, defects 3 and 4: every word of PE3's notices has RU and TR with the same values; no count before a plural noun; Turkish says entegrasyon", {
  pe3b_skip()
  w <- pe3b_words()
  src <- readLines(file.path(shiny_app_dir, "server_modules", "tab4_peak_detect_server.R"), warn = FALSE, encoding = "UTF-8")
  keys <- unique(unlist(regmatches(src, gregexpr("pe_tr\\(\"[^\"]+\"\\)", src))))
  keys <- substr(keys, 8, nchar(keys) - 2)
  keys <- keys[grepl("[A-Za-z]", keys)]
  expect_true(length(keys) >= 20)
  keys <- c(keys, "Apply (changes: %s)", "deleted", "Edited", "Number of peaks after manual edits: %s (target %s)",
            "New peaks made by the manual peak edits (added or split off) have no name or concentration in the report yet: %s.")
  for (k in keys) {
    j <- match(k, w$en)
    expect_false(is.na(j), info = k)
    if (is.na(j)) next
    for (l in c("ru", "tr")) {
      expect_true(!is.na(w[[l]][j]) && nzchar(w[[l]][j]) && w[[l]][j] != k, info = paste(l, k))
      expect_equal(pe3b_n_s(w[[l]][j]), pe3b_n_s(k), info = paste(l, k))
    }
  }
  #no "1 peaks", "1 manual peak edits", "1 changes": a count is written after a colon or in brackets (EN); the one exception is the
  #editor's line of PE2, which its own test holds
  zz <- pe3b_words("zz_peak_editor.json")
  en <- setdiff(zz$en, "Left out of the results on Apply: %s peaks.")
  expect_false(any(grepl("%s (peaks|manual|excluded|changes|edits|of the %s)\\b", en)), info = paste(en[grepl("%s (peaks|manual|excluded|changes|edits|of the %s)\\b", en)], collapse = " | "))
  #(Russian: no plural verb after a count of edits)
  expect_false(any(grepl("%s из %s [^:]*подходят", zz$ru)))
  #Turkish: "entegrasyon" as in the rest of the app and the tab name "5. Entegrasyon"; "Hariç Tut" as the button
  expect_false(any(grepl("integrasyon|İntegrasyon", zz$tr)))
  expect_false(any(grepl("Hariç tut([^a-zçğıöşü]|$)", zz$tr, perl = TRUE)))
  expect_true(any(grepl("entegrasyon", zz$tr, fixed = TRUE)))
})

# ---- the PDF report of an edited analysis carries no edit mark (Q2; section 8) -------------------------------------------------------

test_that("the PDF report of an edited analysis (a moved limit, a split, an added peak) is that of the same peaks without edits: no edit mark", {
  skip_on_cran(); skip_if(!capabilities("cairo"), "no cairo PDF device"); skip_if_not_installed("pdftools")
  ed <- pe3b_edited()
  expect_identical(sort(unique(unlist(strsplit(stats::na.omit(ed$results$Peak_Extents$edit), ",")))), c("added", "moved", "split"))
  #the twin: the same peaks as a result that was never edited (no log, no 'edit' column, the information of the detection)
  tw <- ed
  tw$results$Peak_Edits <- NULL
  tw$results$Peak_Extents$edit <- NULL
  tw$results$information <- pe3b_det("target")$results$information
  tw$results$Target_Peaks$candidates$edit <- NULL
  tw$plots$Chromatogram <- pe3b_q(lcqc:::.detect_plot(tw$results))
  rep_of <- function(det) {
    ints <- pe3b_q(chrom_skim(det))
    tpl <- pe3b_q(chrom_tplate(det, method = c("USP", "EP", "AH"), pa = ints$integ_res$pa, len = 250, dp = 5, t0 = 0.5, t0_mode = "manual"))
    sym <- pe3b_q(chrom_asym(det, method = c("As", "Tf")))
    d <- tempfile("pe3r_"); dir.create(d)
    f <- pe3b_q(lcqc_render(tpl = tpl, cplot = ints$plot, sym = sym, mets = c("EP", "AH", "As", "Tf", "SN"), det = det, expath = d,
                            tpars = c(sn = "SN-1", pn = "PN-1", desc = "Column", bn = "B-1", dnum = "D-1", oper = "Tester", mp = "MeOH",
                                      sp = "IPA", bp = "100 bar", flow = "1 mL/min", temp = "30 C", inj = "5 uL", unitc = "ppm", tform = "default")))
    list(text = pdftools::pdf_text(f), ints = ints, file = f)
  }
  a <- rep_of(ed); b <- rep_of(tw)
  expect_identical(a$ints$integ_res, b$ints$integ_res)
  #(the date and time of printing masked)
  msk <- function(x) gsub("[0-9]{1,4}[-./][0-9]{1,2}[-./][0-9]{2,4}|[0-9]{1,2}:[0-9]{2}(:[0-9]{2})?", "#", x)
  expect_identical(msk(a$text), msk(b$text))
  tx <- paste(a$text, collapse = " ")
  expect_false(grepl("[0-9]\\*", tx))
  for (w in c("edit", "Edit", "manual", "Manual", "by hand", "moved", "recomputed", "MANUAL")) expect_false(grepl(w, tx, fixed = TRUE), info = w)
  #none of the editor's sentences or words (EN) appears
  zz <- pe3b_words("zz_peak_editor.json")$en
  frag <- unique(trimws(unlist(strsplit(zz, "%s", fixed = TRUE))))
  frag <- frag[nchar(frag) >= 12]
  for (f in frag) expect_false(grepl(f, tx, fixed = TRUE), info = f)
  #the report's plot is the integration plot (no "4*" labels): its labels are the plain peak numbers
  lab <- unlist(lapply(ggplot2::ggplot_build(a$ints$plot)$data, function(d) if ("label" %in% names(d)) as.character(d$label)))
  expect_false(any(grepl("\\*", lab)))
})

# ---- PE5 browser check (design/peak_editor_spec.md 5.13) -----------------------------------------------------------------------------

test_that("PE5: the editor's style sizes its modal and right-click menu under the app's Bootstrap 3, and a changed style gets a new version", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  skip_if_not_installed("htmltools")
  css <- paste(readLines(file.path(shiny_app_dir, "www", "lcqc-peak-editor.css"), warn = FALSE), collapse = "\n")
  #Bootstrap 3 has no .modal-xl (the modal was 600 px wide) and no .dropdown-item (the menu's items stood in a row as buttons)
  expect_match(css, "\\.modal-dialog\\.modal-xl\\s*\\{[^}]*width:")
  expect_match(css, "\\.modal-xl \\.modal-footer\\s*\\{[^}]*display:\\s*flex")
  expect_match(css, "\\.pe-menu \\.dropdown-item\\s*\\{[^}]*display:\\s*block")
  #the modal of the editor is the only one of size "xl" in the app, so the rule changes no other window
  rfiles <- list.files(shiny_app_dir, pattern = "\\.R$", recursive = TRUE, full.names = TRUE)
  xl <- rfiles[vapply(rfiles, function(f) any(grepl("size = \"xl\"", readLines(f, warn = FALSE), fixed = TRUE)), logical(1))]
  expect_identical(basename(xl), "peak_editor.R")
  #the version of the script-and-style dependency follows the later of the two files
  e <- new.env()
  sys.source(file.path(shiny_app_dir, "utils", "peak_editor.R"), envir = e, keep.source = FALSE)
  www <- system.file("shiny-app", "www", package = "lcqc")
  mt <- max(as.integer(file.mtime(file.path(www, c("js/lcqc-peak-editor.js", "lcqc-peak-editor.css")))))
  expect_identical(sub("^.*\\.", "", e$.pe_dep()$version), as.character(mt))
})
