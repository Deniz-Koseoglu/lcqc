# server_modules/db_analyses_server.R
#
# Database > Analyses, the history viewer (design/phase2_database_spec.md 4.6; critiques 15 and 20), and the actions
# other pages call (session$userData$lcqc_db_actions):
#   open(analysis_id, history_filters = NULL)  Open: a confirmation that says what will be lost, the verified local copy
#                                              of the archived file (background I/O process), then
#                                              session$userData$lcqc_open_analysis(path, name, origin)
#   overlay(ids)                               the overlay of the analyses' traces (this page's dialog)
# Phase 3 (WP5 unit U-PAGESB): Replicate statistics -> Save as replicate group -> Request certificate, Evaluate against
# method version..., Amend run value, Resolve identification, Acknowledge flags, Change specification..., Invalidate
# group, Request certificate, Open in workbench (format 2), the One-off specification filter, the verdict-source icons
# with the evaluation popover, the edited / one-off / group / batch marks, a format-2 row opening the stored-results
# page, Set verdict of a grouped member through its group, the certificate-basis warning (5.9) and search hits of kind
# "group" (its members selected). See db_analyses_p3() at the end of this file.
#
# Functions (also used by tests):
#   db_key_metrics_default()          N (USP) min, Tf max, Rs (USP) min over the peaks with k >= 1
#   db_key_metrics(), db_key_metrics_set(km)   the key metrics remembered per PC (preferences 'key_metrics')
#   db_selector_label(peak, tr)       "rt 4.88 +/- 3 %", "min", ...
#   db_open_analysis(root, analysis_id, history_filters, confirm)   the Open action
#   db_overlay_figure(traces, labels, normalise, offset, ref, peak_rt)   the plotly overlay
#   db_trend_figure(trend, x, tr)     the plotly trend (verdict colours, flagged points hollow, mean and +/- 3 SD)
# Phase 6: the Trend dialog offers k_ratio and the named peak of the method (db_trend_named_peaks() of the selection's
# products, server_modules/db_trends_server.R); Open as control chart goes to the Trends page with that chart.
#   db_lcqc_fresh_header(db, id, file, dest)   Download .lcqc: the archived file with header$registry as the database
#                                     says now (2.6), payload and its MD5 unchanged
#   db_lcqc_prepare(root, id, on_done)   the archived file fetched in the I/O process, then given its fresh header

`%||%` <- function(x, y) if (is.null(x)) y else x

# ---- key metrics and peak selectors ------------------------------------------------------------------------------------

db_key_metrics_default <- function() {
  list(list(metric = "N_USP", peak = list(by = "min")),
       list(metric = "Tf", peak = list(by = "max")),
       list(metric = "Rs_USP", peak = list(by = "min")))
}

# The key metrics of this PC (at most 4), as lcqc::lcqc_db_analyses(key_metrics = ) takes them.
db_key_metrics <- function() {
  km <- lcqc_prefs_get("key_metrics")
  if (!is.list(km) || !length(km)) return(db_key_metrics_default())
  out <- lapply(km, function(k) {
    m <- as.character(unlist(k$metric))[1]
    p <- k$peak
    if (is.null(m) || is.na(m) || !nzchar(m)) return(NULL)
    p <- if (is.list(p)) lapply(p, function(v) { v <- unlist(v); if (length(v) == 1L) v else v }) else list(by = "min")
    for (n in c("rt", "rrt", "tol", "no", "k_min")) if (!is.null(p[[n]])) p[[n]] <- suppressWarnings(as.numeric(p[[n]]))
    if (!is.null(p$rel)) p$rel <- isTRUE(as.logical(p$rel))
    list(metric = m, peak = p)
  })
  out <- Filter(Negate(is.null), out)
  if (!length(out)) db_key_metrics_default() else utils::head(out, 4)
}
db_key_metrics_set <- function(km) lcqc_prefs_set("key_metrics", km)

db_selector_label <- function(peak, tr = function(x) x) {
  by <- peak$by %||% "min"
  tol <- if (!is.null(peak$tol)) peak$tol else 0.03
  tol_txt <- if (isFALSE(peak$rel)) paste0("\u00b1 ", format(tol), " ", tr("min")) else paste0("\u00b1 ", format(100 * tol), " %")
  switch(by,
         rt = paste0("tR ", format(signif(peak$rt, 5)), " ", tol_txt),
         rrt = paste0("RRT ", format(signif(peak$rrt, 5)), " ", tol_txt),
         name = paste0(tr("peak named"), " \"", peak$name, "\""),
         no = paste0(tr("peak no."), " ", peak$no),
         min = tr("min over peaks with k \u2265 1"),
         max = tr("max over peaks with k \u2265 1"),
         by)
}

# The column name lcqc::lcqc_db_analyses() gives a key metric (same rule as the package).
db_key_metric_col <- function(km) {
  p <- km$peak %||% list(by = "min")
  by <- p$by %||% "min"
  lab <- switch(by, rt = sprintf("rt %s", format(signif(p$rt, 6))), rrt = sprintf("rrt %s", format(signif(p$rrt, 6))),
                name = paste("name", p$name), no = paste("peak", p$no), by)
  paste0(km$metric, " [", lab, "]")
}

db_metric_label <- function(metric, tr = function(x) x) {
  m <- lcqc::lcqc_metric_map()
  l <- m$label[m$metric == metric]
  if (length(l)) return(as.character(tr(l[1])))
  # (metrics outside the map, e.g. k_ratio of LCQC 1.4.0: the package's label in the app's language)
  l <- tryCatch(db_lbl(db_lang(shiny::getDefaultReactiveDomain()), "metric", metric), error = function(e) NULL)
  if (length(l) && !is.na(l[1])) l[1] else metric
}

# ---- the Open action (4.6) ------------------------------------------------------------------------------------------------

db_open_analysis <- function(root, analysis_id, history_filters = NULL, confirm = TRUE, io_fun = NULL) {
  if (is.function(root$rootScope)) root <- root$rootScope()
  ud <- root$userData
  tr <- db_tr(root)
  link <- db_link_init(root)
  if (is.null(io_fun)) io_fun <- ud$lcqc_db_io_fun %||% db_io_job
  db <- shiny::isolate(ud$lcqc_db())
  if (is.null(db)) {
    db_alert(root, tr("Database"), tr("No database is open."), "warning")
    return(invisible(FALSE))
  }
  a <- db_call(function(d, id) {
    r <- lcqc::lcqc_db_get(d, "analysis", id = id)
    s <- if (!is.na(r$column_id)) lcqc::lcqc_db_get(d, "column", id = r$column_id)$serial else NA_character_
    list(row = r, serial = s, digest = lcqc::lcqc_db_analysis_digest(d, id))
  }, analysis_id, session = root)
  if (is.null(a)) return(invisible(FALSE))
  r <- a$row
  a_number <- sprintf("A-%06d", as.integer(r$analysis_id))
  origin <- list(analysis_id = as.numeric(r$analysis_id), uid = r$uid, a_number = a_number, sha256 = r$file_sha256,
                 settings_sha256 = a$digest$settings_sha256, results_digest = a$digest$results_digest,
                 serial = a$serial, saved_at = r$saved_at, history_filters = history_filters)
  go <- function() {
    dest <- tempfile(pattern = "lcqc_db_open_", fileext = ".lcqc")
    io_fun(function(db, sha, dest) lcqc::lcqc_archive_get(db, sha, dest), args = list(db = db, sha = r$file_sha256, dest = dest),
           timeout = getOption("lcqc.db_io_get_s", 30), label = "archive copy", session = root,
           on_done = function(path) {
             reg <- tryCatch(lcqc::lcqc_analysis_file_read(path)$header$registry, error = function(e) NULL)
             origin$file_serial <- reg$serial
             opener <- ud$lcqc_open_analysis
             if (is.function(opener)) opener(path, paste0(a_number, ".lcqc"), origin = origin)
           },
           on_timeout = function(cnd) db_handle_condition(cnd, root, alert = TRUE, state_change = FALSE),
           on_error = function(cnd) db_handle_condition(cnd, root, alert = TRUE, state_change = FALSE))
    invisible(TRUE)
  }
  sync <- ud$lcqc_sync
  loaded <- !is.null(sync) && (isTRUE(shiny::isolate(sync$infile$completed)) || !is.null(shiny::isolate(sync$infile$chromatogram)))
  if (!loaded || !isTRUE(confirm)) return(go())
  # what will be lost: an analysis never saved to the database, or changed since its last save
  saved <- shiny::isolate(link$saved)
  unsaved <- is.null(shiny::isolate(link$saved_sha)) || is.null(saved)
  if (!unsaved) {
    live <- tryCatch(db_link_live(ud$lcqc_db_snapshot_fun()), error = function(e) NULL)
    unsaved <- is.null(live) || !identical(live$settings_sha256, saved$settings_sha256) ||
      !identical(live$results_digest, saved$results_digest)
  }
  text <- if (unsaved) tr("The analysis open now is not saved to the database. Opening another analysis replaces it.")
          else tr("Opening this analysis replaces the analysis open now.")
  ud$lcqc_db_open_confirm <- list(analysis_id = analysis_id, unsaved = unsaved, text = text)
  hook <- ud$lcqc_db_confirm_hook
  if (is.function(hook)) {
    if (isTRUE(hook(text))) go()
    return(invisible(NA))
  }
  shinyalert::shinyalert(sprintf(tr("Open %s?"), a_number), text, type = "warning", showCancelButton = TRUE,
                         confirmButtonText = tr("Open"), cancelButtonText = tr("Cancel"), session = root,
                         callbackR = function(ok) if (isTRUE(ok)) go())
  invisible(NA)
}

# ---- figures ------------------------------------------------------------------------------------------------------------------

# Overlay of traces (lcqc::lcqc_db_traces()): labels = named character (analysis_id -> legend), normalise = "none" |
# "max" | "peak" (the height near peak_rt, +/- 3 %), offset = TRUE stacks the traces, ref = optional trace data.frame
# of the product's reference (dashed).
db_overlay_figure <- function(traces, labels, normalise = "none", offset = FALSE, ref = NULL, peak_rt = NA,
                              ylab = "Signal", xlab = "Time (min)", plot_id = "db_overlay") {
  p <- plotly::plot_ly(source = plot_id)
  ids <- unique(traces$analysis_id)
  scale1 <- function(d) {
    y <- d$signal
    if (identical(normalise, "max")) { m <- max(abs(y), na.rm = TRUE); if (is.finite(m) && m > 0) y <- y / m }
    if (identical(normalise, "peak") && is.finite(peak_rt)) {
      w <- abs(d$time_min - peak_rt) <= 0.03 * abs(peak_rt)
      m <- if (any(w)) max(y[w], na.rm = TRUE) else NA
      if (is.finite(m) && m > 0) y <- y / m
    }
    y
  }
  ys <- lapply(ids, function(i) scale1(traces[traces$analysis_id == i, , drop = FALSE]))
  step <- if (isTRUE(offset)) 0.1 * max(vapply(ys, function(y) max(abs(y), na.rm = TRUE), numeric(1)), na.rm = TRUE) else 0
  if (!is.finite(step)) step <- 0
  for (k in seq_along(ids)) {
    d <- traces[traces$analysis_id == ids[k], , drop = FALSE]
    p <- plotly::add_lines(p, x = d$time_min, y = ys[[k]] + (k - 1) * step, name = labels[[as.character(ids[k])]] %||% as.character(ids[k]),
                           line = list(width = 1.2), hoverinfo = "x+y+name")
  }
  if (!is.null(ref) && NROW(ref)) {
    p <- plotly::add_lines(p, x = ref$time_min, y = scale1(ref), name = attr(ref, "label") %||% "reference",
                           line = list(dash = "dash", width = 1.2, color = "#444"))
  }
  plotly::layout(p, xaxis = list(title = xlab), yaxis = list(title = ylab), legend = list(orientation = "h"))
}

# Trend (lcqc::lcqc_db_trend()): x = "saved" | "injected" | "serial".
db_trend_figure <- function(trend, x = "saved", tr = function(x) x, ylab = "") {
  pts <- trend$points
  st <- trend$stats
  xv <- switch(x, injected = pts$injected_at, serial = pts$serial, pts$saved_at)
  if (x != "serial") xv <- substr(xv, 1, 19)
  col <- ifelse(pts$verdict %in% "pass", "#2e7d32", ifelse(pts$verdict %in% "fail", "#c62828", "#757575"))
  y <- pts$value
  flagged <- pts$flagged | is.na(y)
  yplot <- ifelse(flagged, st$mean %||% NA, y)
  hover <- paste0(pts$a_number, " ", pts$serial, "<br>", ifelse(flagged, tr("no single peak in the window"), format(signif(y, 6))))
  p <- plotly::plot_ly()
  p <- plotly::add_markers(p, x = xv, y = yplot, text = hover, hoverinfo = "text",
                           marker = list(color = ifelse(flagged, "rgba(0,0,0,0)", col), size = 9,
                                         line = list(color = col, width = 1.5)), name = ylab, showlegend = FALSE)
  if (is.finite(st$mean %||% NA)) {
    lines <- c(st$mean, if (is.finite(st$sd %||% NA)) c(st$mean + 3 * st$sd, st$mean - 3 * st$sd))
    dash <- c("solid", "dash", "dash")[seq_along(lines)]
    for (i in seq_along(lines)) {
      p <- plotly::add_lines(p, x = range(xv, na.rm = TRUE), y = rep(lines[i], 2), line = list(dash = dash[i], color = "#888", width = 1),
                             hoverinfo = "none", showlegend = FALSE)
    }
  }
  plotly::layout(p, xaxis = list(title = switch(x, serial = tr("Serial number"), injected = tr("Injection date"), tr("Date saved"))),
                 yaxis = list(title = ylab))
}

# ---- Download .lcqc with the registry as the database says now (2.6) ---------------------------------------------------------

db_lcqc_fresh_header <- function(db, id, file, dest) {
  obj <- readRDS(file)
  a <- lcqc::lcqc_db_get(db, "analysis", id = id)
  col <- if (!is.na(a$column_id)) lcqc::lcqc_db_column(db, a$column_id)$column else NULL
  mv <- if (!is.na(a$method_version_id)) lcqc::lcqc_db_get(db, "method_version", id = a$method_version_id) else NULL
  ins <- if (!is.na(a$instrument_id)) lcqc::lcqc_db_get(db, "instrument", id = a$instrument_id)$name
  tm <- if (!is.na(a$test_mix_id)) { t <- lcqc::lcqc_db_get(db, "test_mix", id = a$test_mix_id); paste(t$name, t$lot_number) }
  nn <- function(x) if (is.null(x) || !length(x) || is.na(x[1])) NULL else x[1]
  reg <- list(db_uid = db$uid, analysis_uid = a$uid, serial = nn(col$serial), part_number = nn(col$part_number),
              lot_number = nn(col$lot_number), method = nn(a$method_name), method_version_uid = nn(mv$uid),
              instrument = nn(ins), test_mix = nn(tm), analyst = nn(a$analyst), registered_by = a$created_by,
              registered_at = a$created_at, archived_sha256 = a$file_sha256)
  obj$header$registry <- Filter(Negate(is.null), reg)
  saveRDS(obj, dest, compress = "xz")
  invisible(dest)
}

# Download .lcqc in two steps, so the share is never read inside a downloadHandler: the archived file is copied to this
# computer in the I/O process (time limit), given its fresh header here, then on_done(path) (the page clicks its
# hidden download button, whose handler serves the local file).
db_lcqc_prepare <- function(root, id, on_done, io_fun = NULL) {
  if (is.function(root$rootScope)) root <- root$rootScope()
  ud <- root$userData
  if (is.null(io_fun)) io_fun <- ud$lcqc_db_io_fun %||% db_io_job
  db <- shiny::isolate(ud$lcqc_db())
  sha <- db_call(function(d, id) lcqc::lcqc_db_get(d, "analysis", id = id)$file_sha256, id, session = root)
  if (is.null(db) || is.null(sha)) return(invisible(FALSE))
  local <- tempfile(pattern = "lcqc_db_get_", fileext = ".lcqc")
  io_fun(function(db, sha, dest) lcqc::lcqc_archive_get(db, sha, dest), args = list(db = db, sha = sha, dest = local),
         timeout = getOption("lcqc.db_io_get_s", 30), label = "archive copy", session = root,
         on_done = function(path) {
           out <- tempfile(pattern = "lcqc_db_dl_", fileext = ".lcqc")
           ok <- db_call(function(d) db_lcqc_fresh_header(d, id, path, out), alert = TRUE, session = root)
           unlink(path)
           if (!is.null(ok)) on_done(out)
         },
         on_timeout = function(cnd) db_handle_condition(cnd, root, alert = TRUE, state_change = FALSE),
         on_error = function(cnd) db_handle_condition(cnd, root, alert = TRUE, state_change = FALSE))
  invisible(TRUE)
}

# ---- the page -----------------------------------------------------------------------------------------------------------------

db_analyses_server <- function(id, i18n, sync, config, main_input, main_session, active, ...) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    root <- if (!is.null(main_session)) main_session else session$rootScope()
    ud <- session$userData
    db_app_init(root)
    link <- db_link_init(root)
    tr <- function(x) i18n$t(x)
    trs <- db_tr(root)
    km <- reactiveVal(db_key_metrics())
    sel_ids <- reactiveVal(numeric(0))
    restore_sel <- reactiveVal(NULL)

    output$help <- renderUI(if (exists("db_help_icon", mode = "function")) db_help_icon("db_history_help", i18n))
    # The edit buttons: greyed out with the reason when the database is read-only (3.4).
    output$ro_note <- renderUI(db_readonly_note(root, trs))
    output$write_buttons <- renderUI({
      ud$lcqc_db()
      ud$lcqc_db_state()
      wb <- function(bid, label, icon_name) db_write_button(ns(bid), tr(label), icon_name, session = root, tr = trs)
      tagList(wb("verdict_set", "Set verdict", "gavel"), wb("invalidate", "Invalidate", "ban"),
              wb("relink", "Link to column", "link"), wb("relation", "Correct relation", "code-branch"),
              wb("reference", "Set as product reference", "star"))
    })

    # ---- choices of the filters ----
    observe({
      ud$lcqc_db_rev()
      db <- ud$lcqc_db()
      if (is.null(db)) return()
      isolate({
        pr <- db_call(lcqc::lcqc_db_list, "product", include_inactive = TRUE, alert = FALSE, session = root)
        ins <- db_call(lcqc::lcqc_db_list, "instrument", include_inactive = TRUE, alert = FALSE, session = root)
        tm <- db_call(lcqc::lcqc_db_list, "test_mix", include_inactive = TRUE, alert = FALSE, session = root)
        mv <- db_call(lcqc::lcqc_db_list, "method_version", include_inactive = TRUE, alert = FALSE, session = root)
        all <- c(stats::setNames("", tr("(all)")))
        keep <- function(id) input[[id]] %||% ""
        if (NROW(pr)) updateSelectInput(session, "product", choices = c(all, stats::setNames(as.character(pr$product_id), paste(pr$part_number, pr$name))), selected = keep("product"))
        if (NROW(ins)) updateSelectInput(session, "instrument", choices = c(all, stats::setNames(as.character(ins$instrument_id), ins$name)), selected = keep("instrument"))
        if (NROW(tm)) updateSelectInput(session, "test_mix", choices = c(all, stats::setNames(as.character(tm$test_mix_id), paste(tm$name, tm$lot_number))), selected = keep("test_mix"))
        if (NROW(mv)) updateSelectInput(session, "method_version", choices = c(all, stats::setNames(as.character(mv$version_id), paste0(mv$method_name, " v", mv$version_no, " (", mv$status, ")"))), selected = keep("method_version"))
      })
    })

    # ---- the filters (also carried through an Open) ----
    filters <- reactive({
      d <- input$dates
      list(text = input$text %||% "", product = input$product %||% "", lot = input$lot %||% "",
           from = if (length(d) >= 1 && !is.na(d[1])) format(d[1]) else NULL,
           to = if (length(d) >= 2 && !is.na(d[2])) format(d[2]) else NULL,
           date_field = input$date_field %||% "saved", verdict = input$verdict, analyst = input$analyst %||% "",
           instrument = input$instrument %||% "", test_mix = input$test_mix %||% "", method_version = input$method_version %||% "",
           current_only = !isFALSE(input$current_only), unlinked = isTRUE(input$unlinked), one_off = isTRUE(input$one_off))
    })
    filters_d <- debounce(filters, 400)

    query <- function(f, key_metrics = km(), limit = 5000L) {
      nz <- function(x) if (is.null(x) || !length(x) || !nzchar(x[1])) NULL else x[1]
      num <- function(x) { v <- nz(x); if (is.null(v)) NULL else as.numeric(v) }
      # (One-off specification only: a database of LCQC 1.4.0, schema 2)
      d <- isolate(ud$lcqc_db())
      one_off <- isTRUE(f$one_off) && isTRUE(suppressWarnings(as.integer(d$schema %||% NA)) >= 2L)
      db_call(lcqc::lcqc_db_analyses, spec_source = if (one_off) "one_off", text = nz(f$text), product = num(f$product), lot = nz(trimws(f$lot %||% "")),
              from = f$from, to = f$to, date_field = f$date_field %||% "saved", verdict = f$verdict,
              analyst = nz(f$analyst), instrument = num(f$instrument), test_mix = num(f$test_mix),
              method_version = num(f$method_version), current_only = !isFALSE(f$current_only),
              unlinked = isTRUE(f$unlinked), key_metrics = key_metrics, limit = limit, alert = FALSE, session = root)
    }
    rows <- reactive({
      ud$lcqc_db_rev()
      if (is.null(ud$lcqc_db())) return(NULL)
      query(filters_d())
    })
    ud$lcqc_db_history_rows <- function() isolate(rows())

    # analysts seen in the rows (the analyst filter offers them)
    observe({
      r <- rows()
      if (!NROW(r)) return()
      a <- sort(unique(stats::na.omit(r$analyst)))
      isolate(updateSelectizeInput(session, "analyst", choices = c(stats::setNames("", tr("(all)")), a), selected = input$analyst %||% ""))
    })

    output$key_metrics_label <- renderUI({
      k <- km()
      tags$span(style = "color: #666; font-size: 12px;",
                paste(vapply(k, function(x) paste0(db_metric_label(x$metric, tr), " (", db_selector_label(x$peak, tr), ")"), ""), collapse = "; "))
    })

    table_data <- reactive({
      r <- rows()
      if (is.null(r)) return(NULL)
      k <- km()
      badge <- function(v) {
        cls <- ifelse(v %in% "pass", "pass", ifelse(v %in% "fail", "fail", "none"))
        sprintf('<span class="lcqc-db-badge lcqc-db-badge-%s">%s</span>', cls,
                vapply(v, function(x) htmltools::htmlEscape(db_rec_verdict_label(x, tr)), ""))
      }
      rel <- ifelse(!is.na(r$retest_of), paste0("\u21bb ", sprintf("A-%06d", as.integer(r$retest_of))),
                    ifelse(!is.na(r$reprocess_of), paste0("\u27f2 ", sprintf("A-%06d", as.integer(r$reprocess_of))), ""))
      mv <- ifelse(is.na(r$method), ifelse(is.na(r$method_name), "", r$method_name), paste0(r$method, " v", r$method_version_no))
      mv <- paste0(mv, ifelse(r$method_match %in% TRUE, " \u2713", ifelse(r$method_match %in% FALSE, " \u26a0", "")))
      date <- substr(if (identical(isolate(input$date_field), "injected")) r$injected_at else r$saved_at, 1, 16)
      state <- ifelse(!is.na(r$invalidated_at), paste0(tr("invalidated"), ": ", r$invalid_reason),
                      ifelse(!r$is_current, tr("re-processed"), ifelse(r$retested, tr("retested"), "")))
      # (Phase 3: the A-number carries the edited / one-off / group / batch marks; the verdict its source icon, a link to
      # the evaluation popover)
      d <- data.frame(id = r$analysis_id, a = paste0(htmltools::htmlEscape(r$a_number), db_hist_marks_html(r, tr)),
                      date = date, serial = ifelse(is.na(r$serial), "", r$serial),
                      sku = ifelse(is.na(r$part_number), "", r$part_number), lot = ifelse(is.na(r$lot_number), "", r$lot_number),
                      verdict = paste0(badge(r$verdict), db_hist_vsrc_html(r, db_lang(root), ns("ev_info"))),
                      relation = rel, method = mv,
                      instrument = ifelse(is.na(r$instrument), "", r$instrument), analyst = ifelse(is.na(r$analyst), "", r$analyst),
                      version = r$lcqc_version, state = state, current = r$is_current & is.na(r$invalidated_at),
                      stringsAsFactors = FALSE, check.names = FALSE)
      heads <- c("id", "A", tr("Date"), tr("Serial number"), "SKU", tr("Lot"), tr("Verdict"), tr("Relation"),
                 tr("Method"), tr("Instrument"), tr("Analyst"), "LCQC", tr("State"), "current")
      for (x in k) {
        cn <- db_key_metric_col(x)
        v <- r[[cn]]
        fl <- r[[paste0(cn, " flag")]]
        d[[cn]] <- if (is.null(v)) "" else ifelse(!is.na(fl), paste0("<span style='color:#c62828;'>", htmltools::htmlEscape(fl), "</span>"),
                                                 ifelse(is.na(v), "", format(signif(v, 5), big.mark = " ")))
        heads <- c(heads, paste0(db_metric_label(x$metric, tr), " (", db_selector_label(x$peak, tr), ")"))
      }
      attr(d, "heads") <- heads
      d
    })

    output$table <- DT::renderDT({
      d <- table_data()
      if (is.null(d)) return(NULL)
      heads <- attr(d, "heads")
      dt <- DT::datatable(d, rownames = FALSE, escape = FALSE, colnames = heads, selection = "multiple",
                          options = list(pageLength = 50, dom = "tip", scrollX = TRUE,
                                         columnDefs = list(list(visible = FALSE, targets = c(0, 13))),
                                         rowCallback = DT::JS("function(row, data) { if (data[13] === false) $(row).addClass('lcqc-db-not-current'); }")))
      dt
    }, server = TRUE)

    output$summary <- renderUI({
      r <- rows()
      if (is.null(r)) return(NULL)
      tags$p(style = "color: #666; font-size: 12px; margin: 2px 0;", sprintf(tr("%d analyses"), nrow(r)))
    })

    observeEvent(input$table_rows_selected, {
      d <- table_data()
      i <- input$table_rows_selected
      sel_ids(if (is.null(d) || !length(i)) numeric(0) else as.numeric(d$id[i]))
    }, ignoreNULL = FALSE)
    ud$lcqc_db_history_select <- function(ids) sel_ids(as.numeric(ids))

    selected <- function(min = 1L, max = Inf) {
      ids <- isolate(sel_ids())
      if (length(ids) < min || length(ids) > max) {
        msg <- if (max == 1L) trs("Select one analysis in the table.") else if (min > 1L) sprintf(trs("Select %d to %d analyses in the table."), as.integer(min), as.integer(min(max, 50)))
               else trs("Select analyses in the table.")
        db_alert(root, trs("Analyses"), msg, "info")
        return(NULL)
      }
      ids
    }
    sel_rows <- function(ids) {
      r <- isolate(rows())
      if (is.null(r)) return(NULL)
      r[match(ids, r$analysis_id), , drop = FALSE]
    }
    # Phase 3 actions (replicate statistics, evaluate, amend, resolve, acknowledge, change specification, invalidate
    # group, request certificate, open in workbench, the evaluation popover)
    p3 <- db_analyses_p3(input, output, session, root, tr, trs, rows, sel_ids, selected, sel_rows)
    # Phase 6: the test-mix parameters of the selection (utils/db_testmix.R)
    db_testmix_analyses_server(input, output, session, root, i18n, function() selected(1L, 50L))

    # ---- restoring the filters after an Open (4.6) ----
    observeEvent(ud$lcqc_db_history_restore(), {
      f <- ud$lcqc_db_history_restore()
      if (is.null(f)) return()
      updateTextInput(session, "text", value = f$text %||% "")
      updateTextInput(session, "lot", value = f$lot %||% "")
      if (!is.null(f$from) || !is.null(f$to)) updateDateRangeInput(session, "dates", start = f$from, end = f$to)
      updateRadioButtons(session, "date_field", selected = f$date_field %||% "saved")
      updateCheckboxGroupInput(session, "verdict", selected = unlist(f$verdict) %||% character(0))
      updateCheckboxInput(session, "current_only", value = !isFALSE(f$current_only))
      updateCheckboxInput(session, "unlinked", value = isTRUE(f$unlinked))
      updateCheckboxInput(session, "one_off", value = isTRUE(f$one_off))
      for (k in c("product", "instrument", "test_mix", "method_version")) if (nzchar(f[[k]] %||% "")) updateSelectInput(session, k, selected = f[[k]])
      if (length(f$selected)) sel_ids(as.numeric(unlist(f$selected)))
      ud$lcqc_db_history_restore(NULL)
    })

    # ---- Open ----
    ud$lcqc_db_actions$open <- function(analysis_id, history_filters = NULL, ...) {
      db_open_analysis(root, analysis_id, history_filters = history_filters, ...)
    }
    observeEvent(input$open, {
      ids <- selected(1L, 1L)
      if (is.null(ids)) return()
      # an analysis made by a batch (format 2) opens on the stored-results page: nothing in the workbench is replaced,
      # so no confirmation (Phase 3, 3.4)
      r <- sel_rows(ids)
      if (NROW(r) && isTRUE(suppressWarnings(as.integer(r$format_version[1])) == 2L)) {
        return(ud$lcqc_db_actions$open_stored(analysis_id = as.numeric(ids)))
      }
      f <- filters()
      f$selected <- as.list(ids)
      ud$lcqc_db_actions$open(ids, history_filters = f)
    })

    # ---- Overlay ----
    ov <- reactiveValues(ids = NULL, traces = NULL, labels = NULL, ref = NULL, problems = NULL, full = NULL)
    click_obs <- FALSE
    # The traces are read (and the local cache filled from the archive) in the I/O process, with a time limit (3.3).
    db_traces_job <- function(ids, on_done) {
      db <- shiny::isolate(ud$lcqc_db())
      if (is.null(db)) {
        db_call(function(d) NULL, alert = TRUE, session = root)
        return(invisible(FALSE))
      }
      cache <- { d <- lcqc_data_dir(); if (is.na(d)) NULL else file.path(d, "cache", "traces") }
      (ud$lcqc_db_io_fun %||% db_io_job)(function(db, ids, cache) lcqc::lcqc_db_traces(db, ids, cache_dir = cache),
        args = list(db = db, ids = ids, cache = cache), timeout = getOption("lcqc.db_io_get_s", 30) + length(ids),
        label = "traces", session = root,
        on_done = function(trc) shiny::withReactiveDomain(session, on_done(trc)),
        on_timeout = function(cnd) db_handle_condition(cnd, root, state_change = FALSE),
        on_error = function(cnd) db_handle_condition(cnd, root))
      invisible(TRUE)
    }
    show_overlay <- function(ids) {
      ids <- unique(as.numeric(ids))
      if (length(ids) > 50) ids <- ids[1:50]
      t0 <- Sys.time()
      db_traces_job(ids, function(trc) show_overlay_done(ids, trc, t0))
    }
    show_overlay_done <- function(ids, trc, t0) {
      if (is.null(trc)) return(invisible(FALSE))
      meta <- db_call(lcqc::lcqc_db_analyses, current_only = FALSE, limit = 1e6L, alert = FALSE, session = root)
      m <- if (NROW(meta)) meta[match(ids, meta$analysis_id), , drop = FALSE] else NULL
      labels <- stats::setNames(if (!is.null(m)) paste0(ifelse(is.na(m$serial), m$a_number, m$serial), " \u00b7 ", substr(m$saved_at, 1, 10)) else as.character(ids),
                                as.character(ids))
      ov$ids <- ids
      ov$traces <- trc
      ov$labels <- labels
      ov$ref <- NULL
      ov$full <- NULL
      ov$problems <- attr(trc, "problems")
      ov$products <- if (!is.null(m)) unique(stats::na.omit(m$product_id)) else NULL
      ov$query_s <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
      if (!click_obs) {
        # (created with the first overlay: the click source exists only once the plot is drawn)
        click_obs <<- TRUE
        observeEvent(suppressWarnings(plotly::event_data("plotly_click", source = "db_overlay", session = session)), {
          e <- suppressWarnings(plotly::event_data("plotly_click", source = "db_overlay", session = session))
          x <- suppressWarnings(as.numeric(e$x[1]))
          if (is.na(x)) return()
          k <- km()
          k[[1]] <- list(metric = k[[1]]$metric, peak = list(by = "rt", rt = round(x, 4), tol = 0.03, rel = TRUE))
          km(k)
          db_key_metrics_set(k)
          showNotification(sprintf(trs("The first key metric now uses the peak at tR %s min."), format(round(x, 3))), type = "message")
        }, ignoreInit = TRUE)
      }
      showModal(modalDialog(
        title = tagList(icon("layer-group"), " ", tr("Overlay")), size = "l", easyClose = TRUE,
        div(style = "display: flex; gap: 14px; flex-wrap: wrap; align-items: center;",
            radioButtons(ns("ov_norm"), tr("Normalise"), inline = TRUE,
                         choices = stats::setNames(c("none", "max", "peak"), c(tr("no normalisation"), tr("max = 1"), tr("height of a peak")))),
            numericInput(ns("ov_peak_rt"), tr("Peak tR (min)"), value = NA, width = "120px"),
            checkboxInput(ns("ov_offset"), tr("Offset (stack)"), value = FALSE),
            checkboxInput(ns("ov_ref"), tr("Add the product reference"), value = FALSE),
            actionButton(ns("ov_full"), tr("Full resolution"), icon = icon("magnifying-glass-plus"), class = "btn-sm")),
        uiOutput(ns("ov_problems")),
        plotly::plotlyOutput(ns("ov_plot"), height = "460px"),
        tags$p(style = "font-size: 11px; color: #777;", tr("Click a peak to use its retention time as a key-metric peak (tR \u00b1 3 %).")),
        footer = modalButton(tr("Close"))))
      invisible(TRUE)
    }
    ud$lcqc_db_overlay_show <- show_overlay
    ud$lcqc_db_actions$overlay <- function(ids, ...) {
      db_navigate("analyses", session = root)
      show_overlay(ids)
    }
    observeEvent(input$overlay, {
      ids <- selected(2L, 50L)
      if (!is.null(ids)) show_overlay(ids)
    })
    observeEvent(input$ov_ref, {
      if (!isTRUE(input$ov_ref)) { ov$ref <- NULL; return() }
      pid <- ov$products
      if (!length(pid)) return()
      pr <- db_call(lcqc::lcqc_db_get, "product", id = pid[1], alert = FALSE, session = root)
      rid <- pr$reference_analysis_id
      if (!NROW(pr) || is.na(rid)) {
        db_alert(root, trs("Overlay"), trs("The product has no reference analysis."), "info")
        return()
      }
      db_traces_job(rid, function(r) {
        if (NROW(r)) attr(r, "label") <- paste(trs("reference"), sprintf("A-%06d", as.integer(rid)))
        ov$ref <- r
      })
    })
    observeEvent(input$ov_full, {
      ids <- ov$ids
      db <- ud$lcqc_db()
      if (!length(ids) || is.null(db)) return()
      rs <- db_call(function(d, ids) vapply(ids, function(i) lcqc::lcqc_db_get(d, "analysis", id = i)$file_sha256, ""), ids, session = root)
      if (is.null(rs)) return()
      withProgress(message = tr("Reading the archived analyses..."), value = 0.2, {
        (ud$lcqc_db_io_fun %||% db_io_job)(function(db, shas, ids) {
          out <- lapply(seq_along(shas), function(k) {
            p <- lcqc::lcqc_archive_get(db, shas[k])
            a <- lcqc::lcqc_analysis_file_read(p)
            b <- a$content$results_bundle
            if (!is.list(b)) b <- lcqc::lcqc_results_bundle_legacy(a$content)
            ch <- b$chromatogram
            y <- if (any(!is.na(ch$corrected))) ch$corrected else ch$signal
            data.frame(analysis_id = ids[k], time_min = ch$time, signal = y)
          })
          do.call(rbind, out)
        }, args = list(db = db, shas = unname(rs), ids = ids), timeout = getOption("lcqc.db_io_get_s", 30) * length(ids),
        label = "full resolution", session = root,
        on_done = function(d) ov$traces <- d,
        on_timeout = function(cnd) db_handle_condition(cnd, root, state_change = FALSE),
        on_error = function(cnd) db_handle_condition(cnd, root, state_change = FALSE))
      })
    })
    output$ov_problems <- renderUI({
      pr <- ov$problems
      if (!NROW(pr)) return(NULL)
      tags$p(style = "color: #8a6d00; font-size: 12px;", icon("triangle-exclamation"), " ",
             sprintf(tr("Not shown: %s"), paste(sprintf("A-%06d (%s)", as.integer(pr$analysis_id), pr$problem), collapse = ", ")))
    })
    ov_figure <- reactive({
      req(ov$traces)
      db_overlay_figure(ov$traces, ov$labels, normalise = input$ov_norm %||% "none", offset = isTRUE(input$ov_offset),
                        ref = ov$ref, peak_rt = suppressWarnings(as.numeric(input$ov_peak_rt)),
                        ylab = tr("Signal"), xlab = tr("Time (min)"))
    })
    ud$lcqc_db_overlay_figure <- function() isolate(ov_figure())
    output$ov_plot <- plotly::renderPlotly({
      p <- ov_figure()
      plotly::event_register(plotly::layout(p, clickmode = "event"), "plotly_click")
    })

    # ---- Compare (rows = metric x selector, columns = analyses) ----
    compare_data <- function(ids) {
      r <- sel_rows(ids)
      if (is.null(r)) return(NULL)
      k <- km()
      out <- data.frame(metric = vapply(k, function(x) paste0(db_metric_label(x$metric, trs), " (", db_selector_label(x$peak, trs), ")"), ""),
                        stringsAsFactors = FALSE, check.names = FALSE)
      for (j in seq_len(nrow(r))) {
        nm <- paste0(r$a_number[j], if (!is.na(r$serial[j])) paste0(" ", r$serial[j]))
        out[[nm]] <- vapply(k, function(x) {
          cn <- db_key_metric_col(x)
          v <- r[[cn]][j]; fl <- r[[paste0(cn, " flag")]][j]
          if (!is.null(fl) && !is.na(fl)) fl else if (is.null(v) || is.na(v)) "" else format(signif(v, 6))
        }, "")
      }
      out
    }
    cmp <- reactiveVal(NULL)
    observeEvent(input$compare, {
      ids <- selected(2L, 50L)
      if (is.null(ids)) return()
      cmp(compare_data(ids))
      showModal(modalDialog(title = tagList(icon("table-columns"), " ", tr("Compare")), size = "l", easyClose = TRUE,
                            DT::DTOutput(ns("cmp_table")),
                            footer = tagList(downloadButton(ns("cmp_csv"), tr("Export CSV")), modalButton(tr("Close")))))
    })
    output$cmp_table <- DT::renderDT(DT::datatable(cmp(), rownames = FALSE, options = list(dom = "t", scrollX = TRUE, pageLength = 50)))
    output$cmp_csv <- downloadHandler(filename = function() paste0("lcqc-compare-", format(Sys.Date()), ".csv"),
                                      content = function(file) db_write_csv(cmp(), file))
    ud$lcqc_db_compare_data <- compare_data

    # ---- Trend ----
    trend <- reactiveVal(NULL)
    run_trend <- function(metric, peak, scope, ids) {
      r <- sel_rows(ids)
      lot <- if (identical(scope, "lot") && NROW(r)) stats::na.omit(r$lot_id)[1] else NULL
      product <- if (identical(scope, "product") && NROW(r)) stats::na.omit(r$product_id)[1] else NULL
      if (identical(scope, "lot") && (is.null(lot) || is.na(lot))) return(NULL)
      if (identical(scope, "product") && (is.null(product) || is.na(product))) return(NULL)
      db_call(lcqc::lcqc_db_trend, metric, peak, lot = lot, product = product, ids = if (identical(scope, "selection")) ids,
              session = root)
    }
    # (Phase 6: the named peaks of the selection's products, followed across method versions by lineage)
    observeEvent(input$trend, {
      ids <- selected(1L)
      if (is.null(ids)) return()
      k <- km()
      metrics <- unique(c(vapply(k, `[[`, "", "metric"), "N_USP", "Tf", "As", "Rs_USP", "alpha", "k", "k_ratio", "SN", "W50", "HETP_USP", "pv", "t0"))
      r <- sel_rows(ids)
      pk <- db_trend_named_peaks(if (NROW(r)) r$product_id, db_lang(root), root)
      pch <- if (nrow(pk)) stats::setNames(pk$lineage, pk$name) else character(0)
      showModal(modalDialog(
        title = tagList(icon("chart-line"), " ", tr("Trend")), size = "l", easyClose = TRUE,
        div(style = "display: flex; gap: 12px; flex-wrap: wrap;",
            selectInput(ns("tr_metric"), tr("Metric"), choices = stats::setNames(metrics, vapply(metrics, db_metric_label, "", tr = tr)), width = "200px"),
            selectInput(ns("tr_by"), tr("Peak"), width = "200px", selected = k[[1]]$peak$by %||% "min",
                        choices = stats::setNames(c("min", "max", "rt", "rrt", "name", "no", if (length(pch)) "named"),
                                                  c(tr("min over peaks with k \u2265 1"), tr("max over peaks with k \u2265 1"), "tR \u00b1 %", "RRT \u00b1 %", tr("peak name"), tr("peak no."),
                                                    if (length(pch)) tr("Named peak of the method")))),
            if (length(pch)) conditionalPanel(sprintf("input['%s'] == 'named'", ns("tr_by")), style = "display: flex; gap: 12px;",
                                              selectInput(ns("tr_named"), tr("Named peak"), choices = pch, width = "180px"),
                                              selectInput(ns("tr_named2"), tr("Second peak"), choices = c(stats::setNames("", tr("(none)")), pch), width = "180px")),
            textInput(ns("tr_value"), tr("tR, RRT, name or no."), value = as.character(k[[1]]$peak$rt %||% ""), width = "140px"),
            radioButtons(ns("tr_scope"), tr("Over"), inline = TRUE,
                         choices = stats::setNames(c("selection", "lot", "product"), c(tr("the selection"), tr("the lot"), tr("the product")))),
            radioButtons(ns("tr_x"), "x", inline = TRUE,
                         choices = stats::setNames(c("saved", "injected", "serial"), c(tr("Date saved"), tr("Injection date"), tr("Serial number"))))),
        plotly::plotlyOutput(ns("tr_plot"), height = "380px"),
        uiOutput(ns("tr_stats")),
        footer = tagList(actionButton(ns("tr_cc"), tr("Open as control chart"), icon = icon("chart-area")),
                         downloadButton(ns("tr_csv"), tr("Export CSV")), modalButton(tr("Close")))))
    })
    trend_peak <- function(by, value, named = NULL, named2 = NULL) {
      v <- trimws(value %||% "")
      if (identical(by, "named")) {
        p <- list(by = "named", lineage = named)
        if (nzchar(named2 %||% "")) p$lineage2 <- named2
        return(p)
      }
      switch(by, rt = list(by = "rt", rt = as.numeric(v), tol = 0.03), rrt = list(by = "rrt", rrt = as.numeric(v), tol = 0.03),
             name = list(by = "name", name = v), no = list(by = "no", no = as.integer(v)), list(by = by))
    }
    observe({
      req(input$tr_metric, input$tr_by, input$tr_scope)
      by <- input$tr_by
      if (by %in% c("rt", "rrt", "no", "name") && !nzchar(trimws(input$tr_value %||% ""))) return()
      if (identical(by, "named") && !nzchar(input$tr_named %||% "")) return()
      ids <- isolate(sel_ids())
      trend(tryCatch(run_trend(input$tr_metric, trend_peak(by, input$tr_value, input$tr_named, input$tr_named2), input$tr_scope, ids),
                     error = function(e) NULL))
    })
    # Open as control chart: the Trends page with the product of the selection and this metric and named peak(s)
    observeEvent(input$tr_cc, {
      r <- sel_rows(isolate(sel_ids()))
      pid <- if (NROW(r)) stats::na.omit(r$product_id)[1] else NA
      metric <- input$tr_metric %||% ""
      column <- identical(db_trend_metric_scope(metric), "column")
      named <- identical(input$tr_by, "named") && nzchar(input$tr_named %||% "")
      if (is.na(pid)) return(db_alert(root, trs("Trend"), trs("The selected analyses belong to no product."), "info"))
      if (!column && !named) {
        return(db_alert(root, trs("Trend"), trs("A control chart follows a named peak of the method: choose Named peak of the method."), "info"))
      }
      ud$lcqc_db_trend_open <- list(metric = metric, peak_lineage = if (!column) input$tr_named,
                                    peak2_lineage = if (!column && nzchar(input$tr_named2 %||% "")) input$tr_named2)
      removeModal()
      db_navigate("trends", kind = "product", id = as.numeric(pid), session = root)
    })
    output$tr_plot <- plotly::renderPlotly({
      t <- trend()
      req(t)
      db_trend_figure(t, input$tr_x %||% "saved", tr, ylab = db_metric_label(input$tr_metric, tr))
    })
    output$tr_stats <- renderUI({
      t <- trend()
      req(t)
      s <- t$stats
      f <- function(x) if (is.null(x) || is.na(x)) "\u2014" else format(signif(x, 5))
      tags$p(style = "font-size: 12px;", sprintf("n = %d \u00b7 %s %s \u00b7 SD %s \u00b7 RSD %s %% \u00b7 min %s \u00b7 max %s",
                                                 as.integer(s$n), tr("mean"), f(s$mean), f(s$sd), f(s$rsd), f(s$min), f(s$max)))
    })
    output$tr_csv <- downloadHandler(filename = function() paste0("lcqc-trend-", format(Sys.Date()), ".csv"),
                                     content = function(file) db_write_csv(trend()$points, file))
    ud$lcqc_db_trend_run <- run_trend

    # ---- changes: verdict, invalidate, link, relation, product reference (reason each, 1.3) ----
    change <- reactiveValues(kind = NULL, row = NULL)
    shipped_note <- function(r) {
      if (!r$column_status %in% c("shipped", "returned")) return(NULL)
      div(class = "lcqc-db-warn lcqc-db-warn-red", style = "padding: 4px 8px; border-radius: 4px; background: #fdecea; margin-bottom: 6px;",
          icon("triangle-exclamation"), " ",
          sprintf(tr("%s was shipped: this change can remove its passing test. A reason is needed and the column is put on the Attention list."), r$serial))
    }
    open_change <- function(kind) {
      if (!db_writable(root)) return(db_call(function(d) NULL, write = TRUE, session = root))
      ids <- selected(1L, 1L)
      if (is.null(ids)) return()
      r <- sel_rows(ids)
      if (!NROW(r)) return()
      change$kind <- kind
      change$row <- r
      # (Phase 3: a member of a valid replicate group gets its verdict through the group (critique 13); a change of a
      # certificate's basis warns first (5.9))
      change$group <- if (identical(kind, "verdict") && isTRUE(p3$is_v2())) p3$group_of(r)
      p3_note <- tagList(
        if (kind %in% c("verdict", "invalidate", "link", "relation") && isTRUE(p3$is_v2())) p3$basis_warning(r),
        if (!is.null(change$group)) div(class = "lcqc-db-warn", `data-group` = change$group, style = "margin-bottom: 6px;",
                                        icon("layer-group"), " ",
                                        sprintf(tr("%s is in the replicate group %s: the verdict is set for the whole group."),
                                                r$a_number, change$group)))
      body <- switch(kind,
        verdict = radioButtons(ns("ch_verdict"), tr("Verdict"), inline = TRUE, selected = if (is.na(r$verdict)) "none" else r$verdict,
                               choices = stats::setNames(c("pass", "fail", "none"), c(tr("PASS"), tr("FAIL"), tr("undecided")))),
        invalidate = tags$p(tr("The analysis stays visible but no longer counts (status, trends, overlays). This cannot be undone.")),
        link = textInput(ns("ch_serial"), tr("Serial number (empty: not linked)"), value = if (is.na(r$serial)) "" else r$serial),
        relation = radioButtons(ns("ch_rel_type"), tr("Relation"), inline = TRUE,
                                selected = if (!is.na(r$retest_of)) "retest" else if (!is.na(r$reprocess_of)) "reprocess" else "none",
                                choices = stats::setNames(c("none", "retest", "reprocess"), c(tr("None"), tr("Retest of"), tr("Re-processing of")))),
        reference = tags$p(sprintf(tr("%s becomes the reference analysis of %s."), r$a_number, r$part_number %||% "-")))
      extra <- if (identical(kind, "relation")) textInput(ns("ch_rel_of"), tr("Analysis (A-number)"),
        value = if (!is.na(r$retest_of)) sprintf("A-%06d", as.integer(r$retest_of)) else if (!is.na(r$reprocess_of)) sprintf("A-%06d", as.integer(r$reprocess_of)) else "")
      title <- switch(kind, verdict = "Set verdict", invalidate = "Invalidate", link = "Link to column", relation = "Correct relation",
                      reference = "Set as product reference")
      showModal(modalDialog(
        title = paste0(tr(title), ": ", r$a_number, if (!is.na(r$serial)) paste0(" (", r$serial, ")")),
        if (kind %in% c("verdict", "invalidate", "link", "relation")) shipped_note(r),
        p3_note, body, extra,
        textInput(ns("ch_reason"), tr("Reason"), width = "100%"),
        footer = tagList(modalButton(tr("Cancel")), actionButton(ns("ch_go"), tr("Save the change"), class = "btn-primary")),
        easyClose = TRUE))
    }
    for (k in c("verdict", "invalidate", "link", "relation", "reference")) local({
      kind <- k
      btn_id <- switch(kind, verdict = "verdict_set", invalidate = "invalidate", link = "relink", relation = "relation", reference = "reference")
      observeEvent(input[[btn_id]], open_change(kind))
    })
    parse_a <- function(x) {
      x <- trimws(x %||% "")
      if (!nzchar(x)) return(NULL)
      as.numeric(sub("^[Aa]-?0*", "", x))
    }
    observeEvent(input$ch_go, {
      r <- change$row
      kind <- change$kind
      if (is.null(r) || is.null(kind)) return()
      reason <- trimws(input$ch_reason %||% "")
      reason <- if (nzchar(reason)) reason else NULL
      id <- as.numeric(r$analysis_id)
      rv <- r$row_version
      ok <- switch(kind,
        verdict = {
          v <- input$ch_verdict
          if (!is.null(change$group)) {
            db_call(lcqc::lcqc_db_group_set_verdict, change$group, if (identical(v, "none")) NA else v, reason = reason, write = TRUE, session = root)
          } else {
            db_call(lcqc::lcqc_db_set_verdict, id, if (identical(v, "none")) NA else v, reason = reason, row_version = rv, write = TRUE, session = root)
          }
        },
        invalidate = db_call(lcqc::lcqc_db_invalidate, id, reason = reason, row_version = rv, write = TRUE, session = root),
        link = {
          s <- trimws(input$ch_serial %||% "")
          db_call(lcqc::lcqc_db_link, id, if (nzchar(s)) s else NULL, reason = reason, row_version = rv, write = TRUE, session = root)
        },
        relation = {
          of <- parse_a(input$ch_rel_of)
          t <- input$ch_rel_type %||% "none"
          db_call(lcqc::lcqc_db_set_relation, id, retest_of = if (identical(t, "retest")) of, reprocess_of = if (identical(t, "reprocess")) of,
                  reason = reason, row_version = rv, write = TRUE, session = root)
        },
        reference = {
          pr <- db_call(lcqc::lcqc_db_get, "product", id = r$product_id, session = root)
          if (is.null(pr)) NULL else
            db_call(lcqc::lcqc_db_product_save, list(reference_analysis = id), id = r$product_id, row_version = pr$row_version,
                    reason = reason, write = TRUE, session = root)
        })
      if (is.null(ok)) return()
      removeModal()
      if (is.list(ok) && isTRUE(ok$attention)) {
        db_alert(root, trs("Analyses"), trs("The column was put on the Attention list: its release basis changed."), "warning")
      } else {
        showNotification(trs("The change was saved."), type = "message", duration = 4)
      }
    })

    # ---- exports ----
    output$download_lcqc <- downloadHandler(
      filename = function() {
        r <- sel_rows(isolate(sel_ids()))
        if (!NROW(r)) return("analysis.lcqc")
        paste0(r$a_number[1], if (!is.na(r$serial[1])) paste0("_", gsub("[^A-Za-z0-9._-]", "_", r$serial[1])), ".lcqc")
      },
      content = function(file) {
        p <- isolate(dl_file())
        if (is.null(p) || !file.exists(p)) stop(trs("Select one analysis in the table."))
        file.copy(p, file, overwrite = TRUE)
      })
    dl_file <- reactiveVal(NULL)
    observeEvent(input$download_lcqc_prep, {
      ids <- selected(1L, 1L)
      if (is.null(ids)) return()
      db_lcqc_prepare(root, ids, function(path) {
        dl_file(path)
        shinyjs::click(ns("download_lcqc"), asis = TRUE)
      })
    })
    output$export_table <- downloadHandler(
      filename = function() paste0("lcqc-analyses-", format(Sys.Date()), ".csv"),
      content = function(file) {
        r <- isolate(rows())
        keep <- setdiff(names(r), c("uid", "record_sha256", "row_version"))
        db_write_csv(r[, keep, drop = FALSE], file)
      })
    output$export_results <- downloadHandler(
      filename = function() paste0("lcqc-results-", format(Sys.Date()), ".csv"),
      content = function(file) {
        ids <- isolate(sel_ids())
        if (!length(ids)) ids <- isolate(rows())$analysis_id
        d <- lcqc::lcqc_db_results(isolate(ud$lcqc_db()), ids)
        d$a_number <- sprintf("A-%06d", as.integer(d$analysis_id))
        db_write_csv(d[, c("a_number", setdiff(names(d), "a_number"))], file)
      })
    # Phase 6: LIMS export of the selection or of every row of the current filter (utils/db_lims_export.R)
    db_lims_export_server(input, output, session, tr = tr, i18n = i18n,
                          scopes = function() db_lims_scopes_rows(sel_ids(), rows()$analysis_id, tr),
                          stem = function() format(Sys.Date()))

    # ---- Trace report of the selection's columns ----
    observeEvent(input$trace_report, {
      ids <- selected(1L)
      if (is.null(ids)) return()
      r <- sel_rows(ids)
      serials <- unique(stats::na.omit(r$serial))
      if (!length(serials)) {
        db_alert(root, trs("Trace"), trs("The selected analyses are not linked to a column."), "info")
        return()
      }
      db_navigate("trace", kind = "serials", id = serials, label = paste(serials, collapse = ", "), session = root)
    })

    # ---- key metrics ----
    observeEvent(input$key_metrics, {
      k <- km()
      metrics <- unique(c("N_USP", "N_TAN", "N_EP", "Tf", "As", "Rs_USP", "Rs_TAN", "alpha", "k", "SN", "W50", "HETP_USP", "pv", "t0"))
      mch <- stats::setNames(c("", metrics), c(tr("(none)"), vapply(metrics, db_metric_label, "", tr = tr)))
      bych <- stats::setNames(c("min", "max", "rt", "rrt", "name", "no"),
                              c(tr("min over peaks with k \u2265 1"), tr("max over peaks with k \u2265 1"), "tR \u00b1 %", "RRT \u00b1 %", tr("peak name"), tr("peak no.")))
      row <- function(i) {
        x <- if (i <= length(k)) k[[i]] else list(metric = "", peak = list(by = "min"))
        p <- x$peak
        val <- switch(p$by %||% "min", rt = p$rt, rrt = p$rrt, name = p$name, no = p$no, "")
        div(style = "display: flex; gap: 8px; align-items: flex-end;",
            selectInput(ns(paste0("km_metric_", i)), if (i == 1) tr("Metric") else NULL, choices = mch, selected = x$metric, width = "200px"),
            selectInput(ns(paste0("km_by_", i)), if (i == 1) tr("Peak") else NULL, choices = bych, selected = p$by %||% "min", width = "200px"),
            textInput(ns(paste0("km_value_", i)), if (i == 1) tr("tR, RRT, name or no.") else NULL, value = as.character(val %||% ""), width = "120px"),
            numericInput(ns(paste0("km_tol_", i)), if (i == 1) tr("Tolerance (%)") else NULL, value = 100 * (p$tol %||% 0.03), width = "110px"))
      }
      showModal(modalDialog(title = tr("Key metrics"), size = "l", easyClose = TRUE,
                            tags$p(style = "font-size: 12px; color: #666;",
                                   tr("Each key metric is a result of one peak, found in every analysis by the peak selector: a retention time (tR) or relative retention (RRT) with a tolerance, a peak name or number, or the smallest / largest value over the peaks with k \u2265 1 (so the void marker does not decide). A window that matches no peak or two peaks leaves the cell empty and flagged.")),
                            lapply(1:4, row),
                            footer = tagList(actionButton(ns("km_default"), tr("Default")), modalButton(tr("Cancel")),
                                             actionButton(ns("km_go"), tr("Apply"), class = "btn-primary"))))
    })
    observeEvent(input$km_go, {
      out <- list()
      for (i in 1:4) {
        m <- input[[paste0("km_metric_", i)]] %||% ""
        if (!nzchar(m)) next
        by <- input[[paste0("km_by_", i)]] %||% "min"
        v <- trimws(input[[paste0("km_value_", i)]] %||% "")
        tol <- suppressWarnings(as.numeric(input[[paste0("km_tol_", i)]])) / 100
        if (is.na(tol)) tol <- 0.03
        if (by %in% c("rt", "rrt", "no") && is.na(suppressWarnings(as.numeric(v)))) next
        if (identical(by, "name") && !nzchar(v)) next
        peak <- switch(by, rt = list(by = "rt", rt = as.numeric(v), tol = tol, rel = TRUE),
                       rrt = list(by = "rrt", rrt = as.numeric(v), tol = tol, rel = TRUE),
                       name = list(by = "name", name = v), no = list(by = "no", no = as.integer(v)), list(by = by))
        out[[length(out) + 1L]] <- list(metric = m, peak = peak)
      }
      if (!length(out)) out <- db_key_metrics_default()
      km(out)
      db_key_metrics_set(out)
      removeModal()
    })
    observeEvent(input$km_default, {
      km(db_key_metrics_default())
      db_key_metrics_set(NULL)
      removeModal()
    })

    # ---- old analyses ----
    observeEvent(input$import_old, {
      f <- ud$lcqc_db_actions$import_analyses
      if (is.function(f)) f()
    })

    # ---- navigation (search hits, Save toast 'Show') ----
    observeEvent(ud$lcqc_db_nav(), {
      nav <- ud$lcqc_db_nav()
      if (!identical(nav$page, "analyses")) return()
      if (identical(nav$kind, "analysis") && length(nav$id)) {
        updateCheckboxInput(session, "current_only", value = FALSE)
        updateDateRangeInput(session, "dates", start = Sys.Date() - 3650, end = Sys.Date())
        sel_ids(as.numeric(nav$id))
      } else if (identical(nav$kind, "serial") && length(nav$label)) {
        updateTextInput(session, "text", value = nav$label)
      } else if (isTRUE(nav$kind %in% c("group", "group_number")) && length(nav$id)) {
        # a replicate group found by the search: its members are selected
        ids <- db_call(function(d, g) lcqc::lcqc_db_read(d, function(con) {
          DBI::dbGetQuery(con, "SELECT analysis_id FROM analysis WHERE group_id = ? ORDER BY injection_no, analysis_id",
                          params = list(g))$analysis_id
        }), as.numeric(nav$id[1]), alert = FALSE, session = root)
        updateCheckboxInput(session, "current_only", value = FALSE)
        updateDateRangeInput(session, "dates", start = Sys.Date() - 3650, end = Sys.Date())
        sel_ids(as.numeric(ids %||% numeric(0)))
      }
    }, ignoreInit = TRUE)
    invisible(NULL)
  })
}

# A CSV that Excel reads (UTF-8 with a byte-order mark).
db_write_csv <- function(d, file) {
  con <- file(file, open = "wb")
  on.exit(close(con))
  writeBin(as.raw(c(0xef, 0xbb, 0xbf)), con)
  txt <- utils::capture.output(utils::write.csv(d, row.names = FALSE, na = "", fileEncoding = ""))
  writeBin(charToRaw(enc2utf8(paste0(paste(txt, collapse = "\r\n"), "\r\n"))), con)
  invisible(file)
}

# ---- Phase 3 (WP5 unit U-PAGESB; design/phase3_certificates_spec.md 2.3, 2.4, 5.9, 6.2 Analyses, 6.9) ----------------------
#
#   DB_GROUP_PROBLEMS                 texts of the codes that refuse a replicate group (lcqc_db_group_preview()$problems)
#   db_json_chr(x), db_json_list(x)   a stored JSON text (flags; acks, run values, flag detail) as a vector / a list
#   db_hist_marks_html(r, tr)         the marks after the A-number: peaks edited by hand, one-off specification, group and
#                                     batch numbers
#   db_hist_vsrc_html(r, lang, input_id)   the verdict-source icon of each row, a link that opens the evaluation popover
#   db_row_group(db, r)               the G-number of the row's replicate group when the group is valid, else NULL
#   db_ident_choices(db, id)          list(evaluated, peaks): the ambiguous (or contested) method peaks of the current
#                                     evaluation, each with its candidates (detected peaks inside the window)
#   db_basis_certs(db, r)             the issued certificates the analysis is the basis of ("CC-2027-00012 rev. 0") or NULL
#   db_basis_warning(certs, a_number, tr)   the 5.9 warning shown before a change of a certificate's basis
#   db_eval_info(db, id), db_eval_info_ui(info, r, lang, tr)   the evaluation popover: current specification results,
#                                     flags with their detail and acknowledgements, every evaluation
#   db_group_preview_ui(pv, input, ns, lang, tr)   the body of the Replicate statistics dialog
#   db_analyses_p3(...)               the Phase 3 actions of the page (called by db_analyses_server())

DB_GROUP_PROBLEMS <- c(
  group_n = "A replicate group needs at least two analyses.",
  invalidated = "An analysis is invalidated.",
  not_current = "An analysis was processed again later: select the current one.",
  same_injection = "Two analyses are of the same injection.",
  group_column = "The analyses are of different columns.",
  not_evaluated = "An analysis has no evaluation against a method version.",
  group_version = "The analyses were evaluated against different method versions.",
  grouped = "An analysis is already in a replicate group.",
  group_spec = "The analyses were evaluated against different specification sets.",
  group_incomplete = "Other current analyses of this column and method version must join the group or be invalidated."
)

db_json_chr <- function(x) {
  if (is.null(x) || !length(x) || is.na(x[1]) || !nzchar(x[1])) return(character(0))
  v <- tryCatch(jsonlite::fromJSON(x[1], simplifyVector = TRUE), error = function(e) NULL)
  if (is.null(v)) character(0) else as.character(unlist(v))
}

db_json_list <- function(x) {
  if (is.list(x)) return(x)
  if (is.null(x) || !length(x) || is.na(x[1]) || !nzchar(x[1])) return(list())
  v <- tryCatch(jsonlite::fromJSON(x[1], simplifyVector = FALSE), error = function(e) NULL)
  if (is.list(v)) v else list()
}

db_hist_marks_html <- function(r, tr = function(x) x) {
  n <- NROW(r)
  if (!n) return(character(0))
  col <- function(f) if (is.null(r[[f]])) rep(NA, n) else r[[f]]
  esc <- function(x) htmltools::htmlEscape(as.character(x))
  ed <- suppressWarnings(as.integer(col("n_peaks_edited")))
  ex <- suppressWarnings(as.integer(col("n_peaks_excluded")))
  edited <- (!is.na(ed) & ed > 0L) | (!is.na(ex) & ex > 0L)
  out <- ifelse(edited, sprintf(' <span class="lcqc-db-hist-mark" data-mark="edited" title="%s">\u270e</span>',
                                esc(tr("Peaks edited by hand"))), "")
  out <- paste0(out, ifelse(col("spec_source") %in% "one_off",
                            sprintf(' <span class="lcqc-db-hist-mark" data-mark="one_off" title="%s">1\u00d7</span>',
                                    esc(tr("One-off spec"))), ""))
  g <- col("g_number")
  out <- paste0(out, ifelse(!is.na(g), sprintf(' <span class="lcqc-db-hist-sub" data-mark="group">%s</span>', esc(g)), ""))
  b <- col("b_number")
  paste0(out, ifelse(!is.na(b), sprintf(' <span class="lcqc-db-hist-sub" data-mark="batch">%s</span>', esc(b)), ""))
}

db_hist_vsrc_html <- function(r, lang = "en", input_id = NULL) {
  n <- NROW(r)
  if (!n) return(character(0))
  vs <- if (is.null(r$verdict_source)) rep(NA_character_, n) else as.character(r$verdict_source)
  ev <- if (is.null(r$eval_id)) rep(NA, n) else r$eval_id
  icons <- list()
  out <- character(n)
  for (i in seq_len(n)) {
    s <- vs[i]
    has <- !is.na(s) && nzchar(s)
    if (!has && is.na(ev[i])) next
    key <- if (has) s else "none"
    if (is.null(icons[[key]])) {
      icons[[key]] <- if (has) as.character(db_verdict_source_icon(s, lang)) else as.character(icon("circle-info"))
    }
    out[i] <- if (is.null(input_id)) paste0(" ", icons[[key]]) else
      sprintf(' <a href="#" class="lcqc-db-ev-link" data-id="%s" onclick="Shiny.setInputValue(\'%s\', %s, {priority: \'event\'}); return false;">%s</a>',
              format(r$analysis_id[i], scientific = FALSE), input_id, format(r$analysis_id[i], scientific = FALSE), icons[[key]])
  }
  out
}

db_row_group <- function(db, r) {
  g <- suppressWarnings(as.numeric(r$group_id[1]))
  if (is.null(db) || !length(g) || is.na(g)) return(NULL)
  x <- tryCatch(lcqc::lcqc_db_read(db, function(con) {
    DBI::dbGetQuery(con, "SELECT invalidated_at FROM replicate_group WHERE group_id = ?", params = list(g))
  }), error = function(e) NULL)
  if (!NROW(x) || !is.na(x$invalidated_at[1])) return(NULL)
  sprintf("G-%06d", as.integer(g))
}

db_ident_choices <- function(db, id) {
  lcqc::lcqc_db_read(db, function(con) {
    a <- DBI::dbGetQuery(con, "SELECT analysis_id, eval_id FROM analysis WHERE analysis_id = ?", params = list(as.numeric(id)))
    if (!nrow(a) || is.na(a$eval_id)) return(list(evaluated = FALSE, peaks = list()))
    idn <- DBI::dbGetQuery(con, "SELECT mp.peak_id, mp.uid, mp.name, mp.id_by, mp.lo, mp.hi, mp.anchor_id, i.flag, i.peak_no
                                   FROM analysis_ident i JOIN method_peak mp ON mp.peak_id = i.peak_id
                                  WHERE i.eval_id = ? ORDER BY mp.seq", params = list(a$eval_id))
    pk <- DBI::dbGetQuery(con, "SELECT peak_no, rt, area_pct FROM analysis_peak WHERE analysis_id = ? ORDER BY peak_no",
                          params = list(a$analysis_id))
    amb <- idn[idn$flag %in% c("ambiguous", "contested"), , drop = FALSE]
    peaks <- lapply(seq_len(nrow(amb)), function(k) {
      m <- amb[k, ]
      lo <- m$lo
      hi <- m$hi
      if (identical(m$id_by, "rrt")) {
        art <- pk$rt[match(idn$peak_no[match(m$anchor_id, idn$peak_id)], pk$peak_no)]
        lo <- lo * art
        hi <- hi * art
      }
      cand <- if (length(lo) && !is.na(lo) && !is.na(hi)) pk[!is.na(pk$rt) & pk$rt >= lo & pk$rt <= hi, , drop = FALSE] else pk[0, ]
      if (!nrow(cand)) cand <- pk
      list(uid = m$uid, name = m$name, flag = m$flag, cand = cand)
    })
    list(evaluated = TRUE, peaks = peaks)
  })
}

db_basis_certs <- function(db, r) {
  cid <- suppressWarnings(as.numeric(r$column_id[1]))
  if (is.null(db) || !length(cid) || is.na(cid)) return(NULL)
  an <- tryCatch(lcqc::lcqc_db_column(db, cid)$analyses, error = function(e) NULL)
  if (!NROW(an) || is.null(an$cert_numbers)) return(NULL)
  v <- an$cert_numbers[match(as.numeric(r$analysis_id[1]), as.numeric(an$analysis_id))]
  if (length(v) && !is.na(v) && nzchar(v)) v else NULL
}

db_basis_warning <- function(certs, a_number, tr = function(x) x) {
  if (is.null(certs)) return(NULL)
  div(class = "lcqc-db-warn lcqc-db-warn-red", `data-basis` = certs,
      style = "padding: 4px 8px; border-radius: 4px; background: #fdecea; margin-bottom: 6px;",
      icon("triangle-exclamation"), " ",
      sprintf(tr("%s is the basis of certificate %s: after this change the certificate must be reviewed (reissued or voided)."),
              a_number, certs))
}

db_eval_info <- function(db, id) {
  ev <- lcqc::lcqc_db_evaluations(db, id)
  list(evals = ev, specs = if (NROW(ev)) lcqc::lcqc_db_spec_results(db, id) else NULL)
}

db_eval_limits <- function(sp, lang = "en") {
  f <- function(x, d) ifelse(is.na(x), "", db_fmt_num(x, lang, d))
  lo <- f(sp$lower, sp$decimals)
  hi <- f(sp$upper, sp$decimals)
  ifelse(nzchar(lo) & nzchar(hi), paste0(lo, " \u2013 ", hi), ifelse(nzchar(lo), paste0("\u2265 ", lo),
                                                                      ifelse(nzchar(hi), paste0("\u2264 ", hi), "")))
}

db_eval_info_ui <- function(info, r, lang = "en", tr = function(x) x) {
  ev <- info$evals
  if (!NROW(ev)) {
    return(tags$p(class = "lcqc-db-muted", tr("This analysis has no evaluation against a method version yet.")))
  }
  cur <- ev[ev$current %in% TRUE, , drop = FALSE]
  if (!nrow(cur)) cur <- ev[nrow(ev), , drop = FALSE]
  vs <- if (is.null(r$verdict_source)) NA else r$verdict_source[1]
  head <- tags$p(`data-auto` = cur$auto_verdict,
                 tags$strong(tr("Automatic verdict")), ": ", db_lbl(lang, "auto_verdict", cur$auto_verdict),
                 if (!is.na(vs)) tagList(" \u00b7 ", tags$strong(tr("Verdict")), ": ", db_rec_verdict_label(r$verdict, tr),
                                         " (", db_lbl(lang, "verdict_source", vs), ")"),
                 " \u00b7 ", paste0(cur$method_name, " v", cur$version_no),
                 if (identical(cur$spec_source, "one_off")) tagList(" \u00b7 ", tr("One-off spec")))
  sp <- info$specs
  if (NROW(sp)) sp <- sp[sp$eval_id == cur$eval_id, , drop = FALSE]
  spec_ui <- if (NROW(sp)) {
    pk <- ifelse(is.na(sp$peak), "", sp$peak)
    pk <- ifelse(is.na(sp$peak2), pk, paste0(pk, " / ", sp$peak2))
    pass <- suppressWarnings(as.logical(sp$pass))
    d <- data.frame(db_lbl(lang, "metric", sp$metric), pk, db_eval_limits(sp, lang),
                    ifelse(is.na(sp$value_printed), "", sp$value_printed),
                    ifelse(is.na(pass), ifelse(is.na(sp$problem), "", sp$problem), ifelse(pass, "\u2713", "\u2717")),
                    stringsAsFactors = FALSE)
    names(d) <- c(tr("Metric"), tr("Peak"), tr("Limits"), tr("Value"), tr("Conforms"))
    tagList(tags$h5(tags$strong(tr("Specification results"))),
            db_html_table(d, row_style = ifelse(pass %in% FALSE, "color: #c62828;", "")))
  }
  fl <- db_json_chr(cur$flags)
  acks <- db_json_list(cur$acks)
  flag_ui <- if (length(fl)) {
    tagList(tags$h5(tags$strong(tr("Flags"))),
            tags$ul(class = "lcqc-db-ev-flags", lapply(fl, function(f) {
              tags$li(`data-flag` = f, db_flag_text(f, lang),
                      if (!is.null(acks[[f]])) tags$span(class = "lcqc-db-muted", " \u00b7 ", tr("Acknowledged:"), " ",
                                                         paste(as.character(unlist(acks[[f]])), collapse = " ")),
                      lapply(db_flag_detail_text(f, cur$flag_detail, lang), function(l) {
                        tags$div(class = "lcqc-db-muted", style = "font-size: 12px;", l)
                      }))
            })))
  }
  e2 <- ev[order(-ev$eval_no), , drop = FALSE]
  hist <- data.frame(paste0("#", e2$eval_no, ifelse(e2$current %in% TRUE, " \u2022", "")),
                     db_lbl(lang, "eval_cause", e2$cause), paste0(e2$method_name, " v", e2$version_no),
                     db_lbl(lang, "auto_verdict", e2$auto_verdict), substr(e2$evaluated_at, 1, 16),
                     ifelse(is.na(e2$evaluated_by), "", e2$evaluated_by), ifelse(is.na(e2$reason), "", e2$reason),
                     stringsAsFactors = FALSE)
  names(hist) <- c("#", tr("Cause"), tr("Method version"), tr("Automatic verdict"), tr("When"), tr("By"), tr("Reason"))
  tagList(head, spec_ui, flag_ui, tags$h5(tags$strong(tr("Evaluations"))), db_html_table(hist))
}

db_group_preview_ui <- function(pv, input, ns, lang = "en", tr = function(x) x) {
  if (is.null(pv)) return(NULL)
  pr <- pv$problems
  prob_ui <- if (NROW(pr)) {
    tags$ul(class = "lcqc-db-group-problems", style = "color: #c62828;",
            lapply(seq_len(nrow(pr)), function(i) {
              code <- as.character(pr$code[i])
              txt <- if (code %in% names(DB_GROUP_PROBLEMS)) tr(DB_GROUP_PROBLEMS[[code]]) else code
              an <- paste(as.character(unlist(pr$analyses[[i]])), collapse = ", ")
              tags$li(`data-code` = code, txt, if (nzchar(an)) paste0(" (", an, ")"))
            }))
  }
  st <- pv$stats
  stats_ui <- if (NROW(st)) {
    q <- as.character(st$quantity)
    ql <- ifelse(q == "rt", tr("Retention time"), ifelse(q == "area", tr("Area"), ifelse(q == "height", tr("Height"), q)))
    num <- function(x) db_fmt_num(x, lang)
    d <- data.frame(st$name, ql, as.integer(st$n), num(st$mean), num(st$sd), num(st$rsd), stringsAsFactors = FALSE)
    names(d) <- c(tr("Peak"), tr("Quantity"), "n", tr("Mean"), tr("SD"), "%RSD")
    db_html_table(d)
  }
  sp <- pv$specs
  spec_ui <- if (NROW(sp)) {
    pass <- suppressWarnings(as.logical(sp$pass))
    d <- data.frame(db_lbl(lang, "metric", sp$metric), ifelse(is.na(sp$peak_name), "", sp$peak_name),
                    db_eval_limits(sp, lang), ifelse(is.na(sp$value_printed), "", sp$value_printed),
                    ifelse(is.na(pass), ifelse(is.na(sp$problem), "", sp$problem), ifelse(pass, "\u2713", "\u2717")),
                    stringsAsFactors = FALSE)
    names(d) <- c(tr("Metric"), tr("Peak"), tr("Limits"), tr("Value"), tr("Conforms"))
    tagList(tags$h5(tags$strong(tr("Specifications")),
                    if (!is.null(pv$auto_verdict)) tags$span(`data-auto` = pv$auto_verdict, " \u00b7 ", tr("Automatic verdict"), ": ",
                                                             db_lbl(lang, "auto_verdict", pv$auto_verdict))),
            db_html_table(d, row_style = ifelse(pass %in% FALSE, "color: #c62828;", "")))
  }
  fl <- as.character(unlist(pv$flags))
  flag_ui <- if (length(fl)) tags$p(tags$strong(tr("Flags")), ": ", paste(db_flag_text(fl, lang), collapse = "; "))
  m <- pv$missing
  miss_ui <- if (NROW(m)) {
    tagList(tags$h5(tags$strong(tr("Other current analyses of this column and method version"))),
            tags$p(class = "lcqc-db-muted", tr("Each one must join the group or be invalidated with a reason, in the same step.")),
            lapply(seq_len(nrow(m)), function(i) {
              a <- m$analysis_id[i]
              cid <- paste0("grp_m_", a)
              div(class = "lcqc-db-group-missing", `data-analysis` = m$a_number[i],
                  style = "display: flex; gap: 10px; align-items: center; flex-wrap: wrap;",
                  tags$strong(m$a_number[i]),
                  radioButtons(ns(cid), NULL, inline = TRUE, selected = shiny::isolate(input[[cid]]) %||% character(0),
                               choiceValues = c("add", "invalidate"),
                               choiceNames = list(tr("Add to the group"), tr("Invalidate"))),
                  textInput(ns(paste0("grp_r_", a)), NULL, value = shiny::isolate(input[[paste0("grp_r_", a)]]) %||% "",
                            placeholder = db_ui_text(tr("Reason")), width = "300px"))
            }))
  }
  sel <- pv$analyses
  tagList(
    if (NROW(sel)) tags$p(tags$strong(tr("Analyses")), ": ", paste(sel$a_number, collapse = ", ")),
    prob_ui, stats_ui, spec_ui, flag_ui, miss_ui,
    textAreaInput(ns("grp_reason"), tr("Reason (needed when a member's verdict changes)"), width = "100%", rows = 2))
}

db_analyses_p3 <- function(input, output, session, root, tr, trs, rows, sel_ids, selected, sel_rows) {
  ns <- session$ns
  ud <- session$userData
  lang <- function() db_lang(root)
  cur_db <- function() shiny::isolate(ud$lcqc_db())
  is_v2 <- function(d = cur_db()) !is.null(d) && isTRUE(suppressWarnings(as.integer(d$schema %||% NA)) >= 2L)
  nz <- function(x) { x <- trimws(as.character(x %||% "")); if (length(x) && nzchar(x[1])) x[1] else NULL }
  alert <- function(text, type = "info") db_alert(root, trs("Analyses"), text, type)
  done <- function(res = NULL) {
    db_modal_close(session)
    if (is.list(res) && isTRUE(res$attention)) {
      alert(trs("The column was put on the Attention list: its release basis changed."), "warning")
    } else {
      showNotification(trs("The change was saved."), type = "message", duration = 4)
    }
  }
  need_v2 <- function() {
    if (is_v2()) return(TRUE)
    alert(trs("Certificates, batches and method specifications need the database upgrade of LCQC 1.4.0 (Database > Settings > Upgrade)."))
    FALSE
  }
  need_write <- function() {
    if (!need_v2()) return(FALSE)
    if (db_writable(root)) return(TRUE)
    db_call(function(d) NULL, write = TRUE, session = root)
    FALSE
  }
  one_row <- function() {
    ids <- selected(1L, 1L)
    if (is.null(ids)) return(NULL)
    r <- sel_rows(ids)
    if (!NROW(r) || is.na(r$analysis_id[1])) NULL else r[1, , drop = FALSE]
  }
  st <- reactiveValues(row = NULL, target = NULL, ident = NULL, ack = NULL, spec = NULL, spec_pv = NULL)
  ud$lcqc_db_p3_state <- st

  output$p3_buttons <- renderUI({
    ud$lcqc_db()
    ud$lcqc_db_state()
    if (is.null(ud$lcqc_db())) return(NULL)
    if (!is_v2(ud$lcqc_db())) return(div(style = "display: inline-block;", db_p3_upgrade_note(tr)))
    wb <- function(bid, label, icon_name) db_write_button(ns(bid), tr(label), icon_name, session = root, tr = trs)
    tagList(actionButton(ns("p3_stats"), tr("Replicate statistics"), icon = icon("layer-group"), class = "btn-default btn-sm"),
            wb("p3_evaluate", "Evaluate against method version...", "list-check"),
            wb("p3_amend", "Amend run value", "pen-to-square"),
            wb("p3_resolve", "Resolve identification", "crosshairs"),
            wb("p3_ack", "Acknowledge flags", "flag"),
            wb("p3_spec", "Change specification\u2026", "sliders"),
            wb("p3_group_inv", "Invalidate group", "ban"),
            wb("p3_request", "Request certificate", "certificate"),
            actionButton(ns("p3_workbench"), tr("Open in workbench"), icon = icon("play"), class = "btn-default btn-sm"))
  })

  # ---- the evaluation popover (verdict-source icon of a row) ----
  observeEvent(input$ev_info, {
    id <- suppressWarnings(as.numeric(input$ev_info))
    if (!length(id) || is.na(id)) return()
    r <- sel_rows(id)
    if (!NROW(r) || is.na(r$analysis_id[1])) return()
    info <- db_call(db_eval_info, id, session = root)
    if (is.null(info)) return()
    ud$lcqc_db_eval_info <- info
    db_modal(session, modalDialog(
      title = paste0(tr("Evaluation"), ": ", r$a_number, if (!is.na(r$serial)) paste0(" (", r$serial, ")")),
      size = "l", easyClose = TRUE, db_eval_info_ui(info, r, lang(), tr), footer = modalButton(tr("Close"))), "db_eval_info")
  })

  # ---- Replicate statistics -> Save as replicate group -> Request certificate (6.9) ----
  grp <- reactiveValues(ids = NULL, pv = NULL, saved = NULL)
  ud$lcqc_db_group_state <- grp
  grp_preview <- function(ids) grp$pv <- db_call(lcqc::lcqc_db_group_preview, ids, session = root)
  observeEvent(input$p3_stats, {
    if (!need_v2()) return()
    ids <- selected(2L, 50L)
    if (is.null(ids)) return()
    grp$ids <- ids
    grp$saved <- NULL
    grp_preview(ids)
    if (is.null(grp$pv)) return()
    db_modal(session, modalDialog(title = tagList(icon("layer-group"), " ", tr("Replicate statistics")), size = "l",
                                  easyClose = FALSE, uiOutput(ns("grp_body")), footer = uiOutput(ns("grp_footer"))), "db_group")
  })
  output$grp_body <- renderUI({
    s <- grp$saved
    if (!is.null(s)) {
      return(tags$p(`data-group` = s$g_number, icon("circle-check"), " ",
                    sprintf(tr("The replicate group %s was saved (n = %d, automatic verdict: %s)."), s$g_number,
                            as.integer(s$n %||% NA), db_lbl(lang(), "auto_verdict", s$auto_verdict %||% NA))))
    }
    db_group_preview_ui(grp$pv, input, ns, lang(), tr)
  })
  output$grp_footer <- renderUI({
    if (!is.null(grp$saved)) {
      return(tagList(modalButton(tr("Close")),
                     db_write_button(ns("grp_request"), tr("Request certificate"), "certificate", session = root, tr = trs,
                                     class = "btn-primary")))
    }
    tagList(modalButton(tr("Cancel")),
            if (NROW(grp$pv$missing)) actionButton(ns("grp_check"), tr("Check again")),
            db_write_button(ns("grp_save"), tr("Save as replicate group"), "floppy-disk", session = root, tr = trs,
                            class = "btn-primary"))
  })
  grp_choices <- function() {
    m <- shiny::isolate(grp$pv$missing)
    out <- list(add = numeric(0), inv = list(), blank = character(0))
    for (i in seq_len(NROW(m))) {
      a <- m$analysis_id[i]
      ch <- input[[paste0("grp_m_", a)]]
      if (identical(ch, "add")) out$add <- c(out$add, a)
      if (identical(ch, "invalidate")) {
        rs <- nz(input[[paste0("grp_r_", a)]])
        if (is.null(rs)) out$blank <- c(out$blank, m$a_number[i]) else out$inv[[m$a_number[i]]] <- rs
      }
    }
    out
  }
  observeEvent(input$grp_check, {
    ch <- grp_choices()
    grp$ids <- unique(c(grp$ids, ch$add))
    grp_preview(grp$ids)
  })
  observeEvent(input$grp_save, {
    ch <- grp_choices()
    if (length(ch$blank)) {
      return(alert(sprintf(trs("Give a reason for each analysis to invalidate: %s"), paste(ch$blank, collapse = ", ")), "warning"))
    }
    members <- unique(c(grp$ids, ch$add))
    res <- db_call(lcqc::lcqc_db_group_save, members, invalidate = ch$inv, reason = nz(input$grp_reason), write = TRUE,
                   session = root)
    if (is.null(res)) return()
    res$g_number <- sprintf("G-%06d", as.integer(res$group_id))
    res$column_id <- grp$pv$column_id
    grp$saved <- res
  })
  observeEvent(input$grp_request, {
    s <- grp$saved
    if (is.null(s)) return()
    db_modal_close(session)
    ud$lcqc_db_actions$cert_request(s$column_id, basis = s$g_number)
  })

  # ---- Evaluate against method version... ----
  observeEvent(input$p3_evaluate, {
    if (!need_write()) return()
    r <- one_row()
    if (is.null(r)) return()
    mv <- db_call(lcqc::lcqc_db_list, "method_version", include_inactive = TRUE, session = root)
    mv <- if (NROW(mv)) mv[mv$status %in% c("approved", "retired"), , drop = FALSE] else mv
    if (!NROW(mv)) return(alert(trs("There is no approved method version to evaluate against.")))
    st$row <- r
    sel <- if (!is.na(r$method_version_id) && r$method_version_id %in% mv$version_id) as.character(r$method_version_id)
    db_modal(session, modalDialog(
      title = paste0(tr("Evaluate against method version..."), " ", r$a_number), easyClose = FALSE,
      selectInput(ns("ev_version"), tr("Method version"), selected = sel, width = "100%",
                  choices = stats::setNames(as.character(mv$version_id), paste0(mv$method_name, " v", mv$version_no, " (", mv$status, ")"))),
      tags$p(class = "lcqc-db-muted", tr("The analysis is evaluated from its stored results; earlier evaluations stay as they are.")),
      db_basis_warning(db_basis_certs(cur_db(), r), r$a_number, tr),
      db_reason_ui(ns, "ev_reason", "Reason", tr = tr, required = !is.na(r$verdict)),
      footer = tagList(modalButton(tr("Cancel")), actionButton(ns("ev_go"), tr("Evaluate"), class = "btn-primary"))), "db_evaluate")
  })
  observeEvent(input$ev_go, {
    r <- st$row
    if (is.null(r)) return()
    v <- suppressWarnings(as.numeric(input$ev_version))
    res <- db_call(lcqc::lcqc_db_evaluate, r$analysis_id, version = if (length(v) && !is.na(v)) v, reason = nz(input$ev_reason),
                   write = TRUE, session = root)
    if (!is.null(res)) done(res)
  })

  # ---- Amend run value (the back pressure given late) ----
  observeEvent(input$p3_amend, {
    if (!need_write()) return()
    r <- one_row()
    if (is.null(r)) return()
    ev <- db_call(lcqc::lcqc_db_evaluations, r$analysis_id, session = root)
    if (is.null(ev)) return()
    if (!nrow(ev)) return(alert(trs("This analysis has no evaluation against a method version yet: evaluate it first.")))
    cur <- ev[ev$current %in% TRUE, , drop = FALSE]
    if (!nrow(cur)) cur <- ev[nrow(ev), , drop = FALSE]
    bp <- suppressWarnings(as.numeric(unlist(db_json_list(cur$run_values)$bp))[1])
    st$row <- r
    db_modal(session, modalDialog(
      title = paste0(tr("Amend run value"), ": ", r$a_number), easyClose = FALSE,
      numericInput(ns("am_bp"), tr("Back pressure"), value = if (length(bp) && !is.na(bp)) bp else NA, min = 0),
      db_basis_warning(db_basis_certs(cur_db(), r), r$a_number, tr),
      db_reason_ui(ns, "am_reason", "Reason", tr = tr),
      footer = tagList(modalButton(tr("Cancel")), actionButton(ns("am_go"), tr("Save the change"), class = "btn-primary"))), "db_amend")
  })
  observeEvent(input$am_go, {
    r <- st$row
    if (is.null(r)) return()
    v <- suppressWarnings(as.numeric(input$am_bp))
    if (!length(v) || is.na(v)) return(alert(trs("Enter the back pressure."), "warning"))
    res <- db_call(lcqc::lcqc_db_amend_run_values, r$analysis_id, list(bp = v), reason = nz(input$am_reason), write = TRUE,
                   session = root)
    if (!is.null(res)) done(res)
  })

  # ---- Resolve identification (an ambiguous peak chosen by hand) ----
  observeEvent(input$p3_resolve, {
    if (!need_write()) return()
    r <- one_row()
    if (is.null(r)) return()
    amb <- db_call(db_ident_choices, r$analysis_id, session = root)
    if (is.null(amb)) return()
    if (!isTRUE(amb$evaluated)) return(alert(trs("This analysis has no evaluation against a method version yet: evaluate it first.")))
    if (!length(amb$peaks)) return(alert(trs("No peak of this analysis needs resolving.")))
    st$row <- r
    st$ident <- amb$peaks
    l <- lang()
    pick <- lapply(seq_along(amb$peaks), function(k) {
      p <- amb$peaks[[k]]
      cd <- p$cand
      lab <- paste0(trs("Peak"), " ", cd$peak_no, ": ", sprintf(trs("tR %s min"), db_fmt_num(cd$rt, l, 3)), ", ",
                    db_fmt_num(cd$area_pct, l, 2), " %")
      selectInput(ns(paste0("rs_", k)), paste0(p$name, " (", db_lbl(l, "flag", p$flag), ")"), width = "100%",
                  choices = stats::setNames(as.character(cd$peak_no), lab))
    })
    db_modal(session, modalDialog(
      title = paste0(tr("Resolve identification"), ": ", r$a_number), easyClose = FALSE,
      tags$p(class = "lcqc-db-muted", tr("Choose the detected peak for each method peak that could not be identified.")),
      pick, db_basis_warning(db_basis_certs(cur_db(), r), r$a_number, tr),
      db_reason_ui(ns, "rs_reason", "Reason", tr = tr),
      footer = tagList(modalButton(tr("Cancel")), actionButton(ns("rs_go"), tr("Save the change"), class = "btn-primary"))), "db_resolve")
  })
  observeEvent(input$rs_go, {
    r <- st$row
    pk <- st$ident
    if (is.null(r) || !length(pk)) return()
    choice <- list()
    for (k in seq_along(pk)) {
      v <- suppressWarnings(as.integer(input[[paste0("rs_", k)]]))
      if (length(v) && !is.na(v)) choice[[pk[[k]]$uid]] <- v
    }
    if (!length(choice)) return()
    res <- db_call(lcqc::lcqc_db_resolve_ident, r$analysis_id, choice, reason = nz(input$rs_reason), write = TRUE, session = root)
    if (!is.null(res)) done(res)
  })

  # ---- Acknowledge flags (of the current evaluation; of the group when the analysis is in a valid one) ----
  observeEvent(input$p3_ack, {
    if (!need_write()) return()
    r <- one_row()
    if (is.null(r)) return()
    target <- db_row_group(cur_db(), r) %||% r$a_number
    ev <- db_call(lcqc::lcqc_db_evaluations, target, session = root)
    if (is.null(ev)) return()
    if (!nrow(ev)) return(alert(trs("This analysis has no evaluation against a method version yet: evaluate it first.")))
    cur <- ev[ev$current %in% TRUE, , drop = FALSE]
    if (!nrow(cur)) cur <- ev[nrow(ev), , drop = FALSE]
    fl <- db_json_chr(cur$flags)
    todo <- fl[db_flag_blocking(fl) & !fl %in% names(db_json_list(cur$acks))]
    if (!length(todo)) return(alert(trs("No flag of this evaluation needs an acknowledgement.")))
    fd <- db_json_list(cur$flag_detail)
    def <- if (!is.null(fd$peak_edit$reasons)) list(peak_edit = unlist(fd$peak_edit$reasons))
    st$ack <- list(eval_id = cur$eval_id, flags = todo, target = target)
    l <- lang()
    detail <- lapply(todo, function(f) {
      lines <- db_flag_detail_text(f, cur$flag_detail, l)
      if (length(lines)) tags$div(class = "lcqc-db-muted", style = "font-size: 12px; margin-bottom: 4px;",
                                  tags$strong(db_flag_text(f, l)), lapply(lines, tags$div))
    })
    db_modal(session, modalDialog(
      title = paste0(tr("Acknowledge flags"), ": ", target), easyClose = FALSE, detail,
      db_acks_ui(ns, todo, l, id = "ak", default = def, tr = tr),
      footer = tagList(modalButton(tr("Cancel")), actionButton(ns("ak_go"), tr("Acknowledge flags"), class = "btn-primary"))), "db_acknowledge")
  })
  observeEvent(input$ak_go, {
    a <- st$ack
    if (is.null(a)) return()
    vals <- db_acks_value(input, a$flags, id = "ak")
    if (length(vals) < length(a$flags)) return(alert(trs("Give a reason for each flag."), "warning"))
    res <- db_call(lcqc::lcqc_db_acknowledge, a$eval_id, names(vals), unname(vals), write = TRUE, session = root)
    if (!is.null(res)) done(res)
  })

  # ---- Change specification (a one-off specification for this test; critique 12) ----
  observeEvent(input$p3_spec, {
    if (!need_write()) return()
    r <- one_row()
    if (is.null(r)) return()
    target <- db_row_group(cur_db(), r) %||% r$a_number
    sp <- db_call(lcqc::lcqc_db_spec_set, target, session = root)
    if (is.null(sp)) return()
    if (!nrow(sp)) return(alert(trs("The method version has no specifications.")))
    st$spec <- list(target = target, set = sp, row = r)
    st$spec_pv <- NULL
    l <- lang()
    pk <- if (is.null(sp$peak_name)) rep(NA, nrow(sp)) else sp$peak_name
    pk2 <- if (is.null(sp$peak2_name)) rep(NA, nrow(sp)) else sp$peak2_name
    lab <- paste0(db_lbl(l, "metric", sp$metric), ifelse(is.na(pk), "", paste0(" \u00b7 ", pk)),
                  ifelse(is.na(pk2), "", paste0(" / ", pk2)))
    tab <- lapply(seq_len(nrow(sp)), function(i) {
      div(style = "display: flex; gap: 8px; align-items: center;", `data-spec` = sp$uid[i],
          div(style = "flex: 0 0 60px;", checkboxInput(ns(paste0("sp_use_", i)), tr("Use"), value = TRUE)),
          div(style = "flex: 1 1 220px;", lab[i]),
          div(style = "flex: 0 0 120px;", numericInput(ns(paste0("sp_lo_", i)), if (i == 1) tr("Lower limit") else NULL, value = sp$lower[i])),
          div(style = "flex: 0 0 120px;", numericInput(ns(paste0("sp_hi_", i)), if (i == 1) tr("Upper limit") else NULL, value = sp$upper[i])))
    })
    db_modal(session, modalDialog(
      title = paste0(tr("Change specification"), ": ", target), size = "l", easyClose = FALSE,
      tags$p(class = "lcqc-db-muted", tr("The test is evaluated again at once against the changed specification.")),
      tab, uiOutput(ns("sp_preview")), db_basis_warning(db_basis_certs(cur_db(), r), r$a_number, tr),
      db_reason_ui(ns, "sp_reason", "Reason", tr = tr),
      footer = tagList(modalButton(tr("Cancel")), actionButton(ns("sp_check"), tr("Check again")),
                       actionButton(ns("sp_go"), tr("Use for this column only"), class = "btn-primary"))), "db_spec")
  })
  spec_table <- function() {
    s <- st$spec$set
    n <- nrow(s)
    keep <- vapply(seq_len(n), function(i) !isFALSE(input[[paste0("sp_use_", i)]]), logical(1))
    num <- function(id, old) { v <- input[[id]]; if (is.null(v)) old else suppressWarnings(as.numeric(v)) }
    s$lower <- vapply(seq_len(n), function(i) num(paste0("sp_lo_", i), s$lower[i]), numeric(1))
    s$upper <- vapply(seq_len(n), function(i) num(paste0("sp_hi_", i), s$upper[i]), numeric(1))
    s[keep, , drop = FALSE]
  }
  observeEvent(input$sp_check, {
    if (is.null(st$spec)) return()
    st$spec_pv <- db_call(lcqc::lcqc_db_spec_preview, st$spec$target, spec_table(), session = root)
  })
  output$sp_preview <- renderUI({
    pv <- st$spec_pv
    if (is.null(pv)) return(NULL)
    tags$p(`data-auto` = pv$auto_verdict %||% NA,
           tags$strong(tr("Automatic verdict")), ": ", db_lbl(lang(), "auto_verdict", pv$auto_verdict %||% NA),
           if (isTRUE(pv$unchanged)) tagList(" \u00b7 ", tr("This is the specification applied now.")))
  })
  observeEvent(input$sp_go, {
    s <- st$spec
    if (is.null(s)) return()
    res <- db_call(lcqc::lcqc_db_spec_one_off, s$target, spec_table(), reason = nz(input$sp_reason), write = TRUE, session = root)
    if (!is.null(res)) done(res)
  })

  # ---- Invalidate group ----
  observeEvent(input$p3_group_inv, {
    if (!need_write()) return()
    r <- one_row()
    if (is.null(r)) return()
    g <- db_row_group(cur_db(), r)
    if (is.null(g)) return(alert(trs("The selected analysis is not in a valid replicate group.")))
    st$row <- r
    st$target <- g
    db_reason_modal(session, ns, "db_group_invalidate", paste0(tr("Invalidate group"), ": ", g),
                    tr("The members go back to their own automatic verdicts; a new group can then be formed. This cannot be undone."),
                    "gi_go", tr("Invalidate group"), tr = tr, reason_id = "gi_reason",
                    extra = db_basis_warning(db_basis_certs(cur_db(), r), r$a_number, tr))
  })
  observeEvent(input$gi_go, {
    if (is.null(st$target)) return()
    res <- db_call(lcqc::lcqc_db_group_invalidate, st$target, reason = nz(input$gi_reason), write = TRUE, session = root)
    if (!is.null(res)) done(res)
  })

  # ---- Request certificate (C1 cert_request; the basis is the row's valid group, else the analysis) ----
  observeEvent(input$p3_request, {
    if (!need_v2()) return()
    r <- one_row()
    if (is.null(r)) return()
    if (is.na(r$column_id)) return(alert(trs("The selected analyses are not linked to a column.")))
    ud$lcqc_db_actions$cert_request(r$column_id, basis = db_row_group(cur_db(), r) %||% r$a_number)
  })

  # ---- Open in workbench (an analysis made by a batch: format 2; C1 open_in_workbench) ----
  observeEvent(input$p3_workbench, {
    r <- one_row()
    if (is.null(r)) return()
    if (!isTRUE(suppressWarnings(as.integer(r$format_version)) == 2L)) {
      return(alert(trs("Open in workbench replays an analysis made by a batch. Use Open for this analysis.")))
    }
    ud$lcqc_db_actions$open_in_workbench(analysis_id = as.numeric(r$analysis_id))
  })

  list(is_v2 = is_v2, group_of = function(r) db_row_group(cur_db(), r),
       basis_warning = function(r) db_basis_warning(db_basis_certs(cur_db(), r), r$a_number, tr))
}
