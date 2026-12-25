# utils/db_replay.R
#
# Batch-made analysis files (format 2, content$kind "engine"; design/phase3_certificates_spec.md 3.4): the helpers of
# the stored-results page (server_modules/db_stored_server.R) and of Open in workbench (utils/session_state.R).
# Build plan WP5 unit U-F2; local helpers carry the prefix db_f2_.
#
#   db_f2_is_engine(a)                 TRUE for the content of a format-2 file (lcqc_analysis_file_read())
#   db_f2_data_source(entry)           "Shimadzu TXT" or "CSV File": the tab-1 data source the raw file needs
#   db_f2_settings(a)                  the file's settings with that data source (Open in workbench loads them)
#   db_f2_files_state(a)               list(files = the "infile.files" state, blank = the "peak_detect.blank" state or
#                                      NULL, blank_data = TRUE when the blank was given as data (cannot go to tab 4))
#   db_f2_per_run_inputs(a)            the per-run values as app inputs: list(num = tab-8 ids -> number, text = tab-9
#                                      ids -> text) (column length / i.d. / particle size / flow, test conditions, serial)
#   db_f2_armed(a, label)              link$armed (contract C6) from the file's own method (NULL without named peaks)
#   db_f2_version_id(session, uid)     the method version of the database with that uid (NULL when none / no database)
#   db_f2_live(snapshot)               list(digest, settings_sha256) of the analysis open now (snapshot of the Save)
#   db_f2_view_data(a, lang)           what the stored-results page shows, read from the file (nothing recomputed; the
#                                      specifications are evaluated on the stored results with the file's method)
#   db_f2_view_ui(d, tr, lang, ns)     the page itself (header, verdict, flags, named peaks, specifications, run log)
#   db_f2_plot(d, tr)                  the chromatogram of the bundle's trace (plotly), the named peaks marked

`%||%` <- function(x, y) if (is.null(x)) y else x

.db_f2_txt <- function(x) {
  if (is.null(x) || !length(x)) return(NA_character_)
  x <- unlist(x)
  if (!length(x) || is.na(x[1])) return(NA_character_)
  v <- trimws(as.character(x[1]))
  if (nzchar(v)) v else NA_character_
}

# A number from a value or the first number of a text such as "1.0 mL/min" (NULL when there is none)
.db_f2_num <- function(x) {
  if (is.null(x) || !length(x)) return(NULL)
  x <- unlist(x)[1]
  if (is.character(x)) {
    m <- regmatches(x, regexpr("[-+]?[0-9]+([.,][0-9]+)?([eE][-+]?[0-9]+)?", x))
    x <- if (length(m)) sub(",", ".", m, fixed = TRUE) else NA
  }
  v <- suppressWarnings(as.numeric(x))
  if (length(v) == 1L && is.finite(v)) v else NULL
}

db_f2_is_engine <- function(a) is.list(a) && is.list(a$content) && identical(a$content$kind, "engine")

# The raw file of a role ("chromatogram" or "blank"), NULL when the file has none
.db_f2_raw <- function(a, role) {
  for (f in a$content$raw_files %||% list()) if (identical(f$role, role)) return(f)
  NULL
}

db_f2_data_source <- function(entry) {
  if (!is.list(entry) || !is.raw(entry$bytes)) return("CSV File")
  ext <- tools::file_ext(entry$name %||% "")
  tmp <- tempfile(pattern = "lcqc_f2_", fileext = if (nzchar(ext)) paste0(".", ext) else "")
  on.exit(unlink(tmp))
  writeBin(entry$bytes, tmp)
  fmt <- tryCatch(lcqc::chrom_format(tmp), error = function(e) NA_character_)
  if (isTRUE(fmt %in% c("shimadzu_ascii", "shimadzu_bin", "andi"))) "Shimadzu TXT" else "CSV File"
}

db_f2_settings <- function(a) {
  s <- a$content$settings
  if (!is.list(s)) s <- list()
  if (!is.list(s$dimp)) s$dimp <- list()
  s$dimp$dataSource <- list(selected = db_f2_data_source(.db_f2_raw(a, "chromatogram")))
  s
}

db_f2_files_state <- function(a) {
  ch <- .db_f2_raw(a, "chromatogram")
  bl <- .db_f2_raw(a, "blank")
  entry <- function(f) list(name = as.character(f$name), type = "", src = "restored", bytes = f$bytes,
                            md5 = as.character(f$md5 %||% ""))
  files <- if (is.null(ch)) NULL else if (identical(db_f2_data_source(ch), "CSV File")) list(csv = entry(ch)) else list(shim = entry(ch))
  blank_data <- !is.null(bl) && identical(bl$type, "data.frame")
  blank <- if (!is.null(bl) && !blank_data) list(name = as.character(bl$name), file = entry(bl), channel = NULL)
  list(files = files, blank = blank, blank_data = blank_data)
}

db_f2_per_run_inputs <- function(a) {
  pr <- a$content$per_run
  if (!is.list(pr)) pr <- list()
  col <- if (is.list(pr$column)) pr$column else list()
  cond <- if (is.list(pr$conditions)) pr$conditions else list()
  num <- list(`performance-tplate_len` = .db_f2_num(col$len_mm), `performance-addmets_len` = .db_f2_num(col$len_mm),
              `performance-tplate_dp` = .db_f2_num(col$dp_um), `performance-addmets_dp` = .db_f2_num(col$dp_um),
              `performance-addmets_id` = .db_f2_num(col$id_mm), `performance-addmets_flow` = .db_f2_num(cond$flow))
  text <- list()
  for (k in c("mp", "flow", "temp", "inj", "sp", "bp")) {
    v <- .db_f2_txt(cond[[k]])
    if (k == "bp" && is.na(v)) v <- .db_f2_txt(pr$run_values$bp)
    if (!is.na(v)) text[[paste0("rep-tpars_", k)]] <- v
  }
  sn <- .db_f2_txt(pr$serial)
  if (!is.na(sn)) text[["rep-tpars_sn"]] <- sn
  list(num = Filter(Negate(is.null), num), text = text)
}

db_f2_armed <- function(a, label) {
  m <- a$content$method
  if (!is.list(m) || !is.data.frame(m$peaks) || !nrow(m$peaks)) return(NULL)
  list(version_id = NA_real_, uid = .db_f2_txt(m$version_uid), version_no = NA_integer_, method_name = "",
       label = label, peaks = m$peaks, specs = m$specs, cert = m$cert, steps = m$steps %||% a$content$steps,
       unassigned_max_pct = .db_f2_num(m$cert$unassigned_max_pct) %||% NA_real_, named = TRUE,
       n_named = nrow(m$peaks), settings = a$content$settings,
       conditions = if (is.list(m$conditions)) m$conditions else list(), db_uid = NULL, from_file = TRUE)
}

db_f2_version_id <- function(session, uid) {
  uid <- .db_f2_txt(uid)
  if (is.na(uid) || !exists("db_link_db", mode = "function")) return(NULL)
  db <- db_link_db(session)
  if (is.null(db) || !isTRUE(suppressWarnings(as.integer(db$schema %||% NA)) >= 2L)) return(NULL)
  v <- tryCatch(lcqc::lcqc_db_list(db, "method_version", filters = list(uid = uid)), error = function(e) NULL)
  if (!NROW(v)) return(NULL)
  as.numeric(v$version_id[1])
}

db_f2_live <- function(snapshot) {
  s <- snapshot
  if (is.list(s$content$state)) s$content$state[["infile.files"]] <- NULL
  b <- lcqc::lcqc_results_bundle_legacy(s$content)
  sm <- lcqc::lcqc_analysis_summary(b, s$header, trace_points = 10L)
  list(digest = lcqc::lcqc_results_digest(sm$peaks, sm$results), settings_sha256 = lcqc::lcqc_settings_hash(s$content$settings))
}

# ---- the stored-results page --------------------------------------------------------------------------------------------

db_f2_view_data <- function(a, lang = "en") {
  h <- a$header
  ct <- a$content
  b <- ct$results_bundle
  sm <- tryCatch(lcqc::lcqc_analysis_summary(b, h), error = function(e) NULL)
  m <- if (is.list(ct$method)) ct$method else NULL
  ident <- if (is.list(b) && is.data.frame(b$ident)) b$ident else NULL
  pr <- if (is.list(ct$per_run)) ct$per_run else list()
  specs <- NULL
  verdict <- NA_character_
  if (!is.null(m) && NROW(m$specs) && is.data.frame(ident) && !is.null(sm)) {
    rv <- list(bp = .db_f2_num(pr$run_values$bp) %||% .db_f2_num(pr$conditions$bp),
               bp_unit = .db_f2_txt(m$conditions$bp_unit) %|f2|% "bar")
    rv <- Filter(Negate(is.null), rv)
    specs <- tryCatch(lcqc::lcqc_spec_eval(sm[c("peaks", "results")], ident, m$specs, run_values = rv),
                      error = function(e) NULL)
    if (!is.null(specs)) verdict <- tryCatch(as.character(lcqc::lcqc_spec_verdict(specs, m$specs))[1], error = function(e) NA_character_)
  }
  flags <- unique(c(as.character(unlist(if (is.list(b$run)) b$run$flags)), as.character(attr(specs, "flags"))))
  flags <- flags[!is.na(flags) & nzchar(flags)]
  ch <- .db_f2_raw(a, "chromatogram")
  bl <- .db_f2_raw(a, "blank")
  bt <- if (is.list(h$batch)) h$batch else NULL
  list(file_name = .db_f2_txt(ch$name), blank_name = .db_f2_txt(bl$name),
       serial = .db_f2_txt(pr$serial) %|f2|% .db_f2_txt(h$registry$serial),
       saved_at = .db_f2_txt(h$saved_at), saved_by = .db_f2_txt(h$saved_by), computer = .db_f2_txt(h$computer),
       lcqc_version = .db_f2_txt(h$lcqc_version), batch_uid = .db_f2_txt(bt$uid), batch_seq = .db_f2_txt(bt$seq),
       batch_group = .db_f2_txt(bt$group), method_uid = .db_f2_txt(m$version_uid),
       steps = as.character(unlist(ct$steps)), digest = .db_f2_txt(ct$results_digest),
       peaks = if (is.list(sm)) sm$peaks else NULL, ident = ident, method_peaks = if (is.list(m)) m$peaks else NULL,
       specs = specs, spec_defs = if (is.list(m)) m$specs else NULL, verdict = verdict, flags = flags,
       log = if (is.data.frame(ct$run_log)) ct$run_log else NULL, trace = if (is.list(sm)) sm$trace else NULL,
       lang = lang)
}

`%|f2|%` <- function(x, y) if (is.null(x) || !length(x) || is.na(x[1])) y else x

# The text of one specification: metric, peak (or pair) names
.db_f2_spec_label <- function(sd, mp, lang) {
  nm <- function(id) {
    if (is.null(id) || is.na(id) || !is.data.frame(mp)) return(NA_character_)
    v <- mp$name[mp$peak_id %in% id]
    if (length(v)) as.character(v[1]) else NA_character_
  }
  vapply(seq_len(nrow(sd)), function(i) {
    p1 <- nm(sd$peak_id[i])
    p2 <- if ("peak2_id" %in% names(sd)) nm(sd$peak2_id[i]) else NA_character_
    peaks <- paste(c(p1, p2)[!is.na(c(p1, p2))], collapse = " / ")
    paste0(db_lbl(lang, "metric", sd$metric[i]), if (nzchar(peaks)) paste0(" (", peaks, ")") else "")
  }, character(1))
}

.db_f2_limits <- function(lo, hi, lo_in, hi_in) {
  ge <- ifelse(lo_in %in% 0L, ">", "\u2265")
  le <- ifelse(hi_in %in% 0L, "<", "\u2264")
  ifelse(is.na(lo) & is.na(hi), "",
         ifelse(is.na(hi), paste(ge, format(lo, trim = TRUE)),
                ifelse(is.na(lo), paste(le, format(hi, trim = TRUE)),
                       paste0(format(lo, trim = TRUE), " \u2013 ", format(hi, trim = TRUE)))))
}

# Tables of the page as data frames (the tests read them; the page shows them through db_html_table())
db_f2_tables <- function(d, tr = function(x) x) {
  lang <- d$lang %||% "en"
  out <- list(ident = NULL, specs = NULL, log = NULL)
  idn <- d$ident
  if (is.data.frame(idn) && nrow(idn)) {
    df <- data.frame(a = as.character(idn$name), b = db_lbl(lang, "peak_role", as.character(idn$role %||% NA)),
                     c = ifelse(is.na(idn$peak_no), "\u2014", as.character(idn$peak_no)),
                     d = ifelse(is.na(idn$rt), "", format(round(as.numeric(idn$rt), 3), nsmall = 3, trim = TRUE)),
                     e = ifelse(is.na(idn$flag), "", db_flag_text(ifelse(is.na(idn$flag), "missing", idn$flag), lang)),
                     stringsAsFactors = FALSE)
    names(df) <- c(tr("Peak"), tr("Role"), tr("Peak no."), tr("Retention time (min)"), tr("Flags"))
    out$ident <- df
  }
  sp <- d$specs
  sd <- d$spec_defs
  if (is.data.frame(sp) && nrow(sp) && is.data.frame(sd)) {
    sd <- sd[match(sp$spec_id, sd$spec_id), , drop = FALSE]
    res <- ifelse(is.na(sp$pass), ifelse(is.na(sp$problem), tr("Not evaluated"), db_lbl(lang, "spec_problem", sp$problem)),
                  ifelse(sp$pass %in% 1L, "\u2713", "\u2717"))
    df <- data.frame(a = .db_f2_spec_label(sd, d$method_peaks, lang),
                     b = .db_f2_limits(sp$limit_lower, sp$limit_upper, sd$lower_incl %||% rep(1L, nrow(sd)),
                                       sd$upper_incl %||% rep(1L, nrow(sd))),
                     c = ifelse(is.na(sp$value_printed), "", sp$value_printed), e = res, stringsAsFactors = FALSE)
    names(df) <- c(tr("Specification"), tr("Limits"), tr("Result"), tr("Conforms"))
    out$specs <- df
    attr(out$specs, "pass") <- sp$pass
  }
  lg <- d$log
  if (is.data.frame(lg) && nrow(lg)) {
    col <- function(n) if (n %in% names(lg)) as.character(lg[[n]]) else rep("", nrow(lg))
    secs <- if ("seconds" %in% names(lg)) format(round(as.numeric(lg$seconds), 2), nsmall = 2, trim = TRUE) else ""
    df <- data.frame(a = col("step"), b = secs, c = col("notes"), e = col("warning"), stringsAsFactors = FALSE)
    df[is.na(df)] <- ""
    names(df) <- c(tr("Step"), tr("Seconds"), tr("Notes"), tr("Warnings"))
    out$log <- df
  }
  out
}

.db_f2_kv <- function(label, value) {
  value <- value[!is.na(value) & nzchar(value)]
  if (!length(value)) return(NULL)
  tags$div(class = "lcqc-f2-kv", tags$span(class = "lcqc-f2-k", label), " ", tags$span(paste(value, collapse = ", ")))
}

db_f2_view_ui <- function(d, tr = function(x) x, lang = "en", ns = function(x) x) {
  t <- db_f2_tables(d, tr)
  vtxt <- if (is.na(d$verdict)) "\u2014" else db_lbl(lang, "auto_verdict", d$verdict)
  batch <- if (!is.na(d$batch_uid)) paste0(d$batch_uid, if (!is.na(d$batch_seq)) paste0(" \u00b7 #", d$batch_seq),
                                         if (!is.na(d$batch_group)) paste0(" \u00b7 ", d$batch_group)) else NA_character_
  saved <- paste0(d$saved_at %|f2|% "?", " (", d$saved_by %|f2|% "?", if (!is.na(d$computer)) paste0(", ", d$computer), ")")
  fl <- d$flags
  flags_ui <- if (length(fl)) {
    blk <- db_flag_blocking(fl)
    tags$ul(class = "lcqc-f2-flags", lapply(seq_along(fl), function(i) {
      tags$li(`data-flag` = fl[i], if (blk[i]) tags$strong(db_flag_text(fl[i], lang)) else db_flag_text(fl[i], lang))
    }))
  } else tags$div(class = "lcqc-db-muted", tr("No flags."))
  tagList(
    tags$div(class = "lcqc-db-banner lcqc-db-banner-info", icon("lock"), " ",
             tr("Made by a batch: the results are shown as they were saved, nothing is computed again. Open in workbench processes the file again in the app.")),
    tags$div(class = "lcqc-f2-head",
             .db_f2_kv(tr("Column Serial Number"), d$serial),
             .db_f2_kv(tr("Chromatogram file"), d$file_name),
             .db_f2_kv(tr("Blank injection"), d$blank_name),
             .db_f2_kv(tr("Saved"), saved),
             .db_f2_kv(tr("LCQC version"), d$lcqc_version),
             .db_f2_kv(tr("Batch"), batch),
             .db_f2_kv(tr("Method version"), d$method_uid),
             .db_f2_kv(tr("Steps"), paste(d$steps, collapse = ", ")),
             .db_f2_kv(tr("Automatic verdict"), vtxt)),
    plotly::plotlyOutput(ns("plot"), height = "280px"),
    tags$h5(tags$strong(tr("Flags"))), flags_ui,
    if (!is.null(t$ident)) tagList(tags$h5(tags$strong(tr("Named peaks"))), db_html_table(t$ident)),
    if (!is.null(t$specs)) tagList(tags$h5(tags$strong(tr("Specification results"))), db_html_table(t$specs)),
    if (!is.null(t$log)) tags$details(tags$summary(tr("Run log")), db_html_table(t$log))
  )
}

db_f2_plot <- function(d, tr = function(x) x) {
  tc <- d$trace
  if (!is.data.frame(tc) || !nrow(tc)) return(NULL)
  x <- as.numeric(tc$time_min %||% tc$time)
  y <- as.numeric(tc$signal)
  p <- plotly::plot_ly(x = x, y = y, type = "scatter", mode = "lines", name = tr("Signal"),
                       line = list(color = "#1f5f99", width = 1), hoverinfo = "x+y")
  idn <- d$ident
  if (is.data.frame(idn) && nrow(idn) && is.data.frame(d$peaks)) {
    k <- !is.na(idn$peak_no)
    if (any(k)) {
      pk <- d$peaks[match(idn$peak_no[k], d$peaks$peak_no), , drop = FALSE]
      ya <- stats::approx(x, y, xout = as.numeric(pk$rt), rule = 2)$y
      p <- plotly::add_markers(p, x = as.numeric(pk$rt), y = ya, text = as.character(idn$name[k]), name = tr("Named peaks"),
                               marker = list(color = "#c62828", size = 7), hoverinfo = "text+x")
    }
  }
  plotly::layout(p, showlegend = FALSE, margin = list(l = 50, r = 10, t = 10, b = 40),
                 xaxis = list(title = tr("Time (min)")), yaxis = list(title = tr("Signal")))
}
