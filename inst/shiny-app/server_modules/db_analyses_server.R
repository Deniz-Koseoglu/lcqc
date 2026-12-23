# server_modules/db_analyses_server.R
#
# Database > Analyses, the history viewer (design/phase2_database_spec.md 4.6; critiques 15 and 20), and the actions
# other pages call (session$userData$lcqc_db_actions):
#   open(analysis_id, history_filters = NULL)  Open: a confirmation that says what will be lost, the verified local copy
#                                              of the archived file (background I/O process), then
#                                              session$userData$lcqc_open_analysis(path, name, origin)
#   overlay(ids)                               the overlay of the analyses' traces (this page's dialog)
#
# Functions (also used by tests):
#   db_key_metrics_default()          N (USP) min, Tf max, Rs (USP) min over the peaks with k >= 1
#   db_key_metrics(), db_key_metrics_set(km)   the key metrics remembered per PC (preferences 'key_metrics')
#   db_selector_label(peak, tr)       "rt 4.88 +/- 3 %", "min", ...
#   db_open_analysis(root, analysis_id, history_filters, confirm)   the Open action
#   db_overlay_figure(traces, labels, normalise, offset, ref, peak_rt)   the plotly overlay
#   db_trend_figure(trend, x, tr)     the plotly trend (verdict colours, flagged points hollow, mean and +/- 3 SD)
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
  if (length(l)) as.character(tr(l[1])) else metric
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
           current_only = !isFALSE(input$current_only), unlinked = isTRUE(input$unlinked))
    })
    filters_d <- debounce(filters, 400)

    query <- function(f, key_metrics = km(), limit = 5000L) {
      nz <- function(x) if (is.null(x) || !length(x) || !nzchar(x[1])) NULL else x[1]
      num <- function(x) { v <- nz(x); if (is.null(v)) NULL else as.numeric(v) }
      db_call(lcqc::lcqc_db_analyses, text = nz(f$text), product = num(f$product), lot = nz(trimws(f$lot %||% "")),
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
      d <- data.frame(id = r$analysis_id, a = r$a_number, date = date, serial = ifelse(is.na(r$serial), "", r$serial),
                      sku = ifelse(is.na(r$part_number), "", r$part_number), lot = ifelse(is.na(r$lot_number), "", r$lot_number),
                      verdict = badge(r$verdict), relation = rel, method = mv,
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
    observeEvent(input$trend, {
      ids <- selected(1L)
      if (is.null(ids)) return()
      k <- km()
      metrics <- unique(c(vapply(k, `[[`, "", "metric"), "N_USP", "Tf", "As", "Rs_USP", "alpha", "k", "SN", "W50", "HETP_USP", "pv", "t0"))
      showModal(modalDialog(
        title = tagList(icon("chart-line"), " ", tr("Trend")), size = "l", easyClose = TRUE,
        div(style = "display: flex; gap: 12px; flex-wrap: wrap;",
            selectInput(ns("tr_metric"), tr("Metric"), choices = stats::setNames(metrics, vapply(metrics, db_metric_label, "", tr = tr)), width = "200px"),
            selectInput(ns("tr_by"), tr("Peak"), width = "200px", selected = k[[1]]$peak$by %||% "min",
                        choices = stats::setNames(c("min", "max", "rt", "rrt", "name", "no"),
                                                  c(tr("min over peaks with k \u2265 1"), tr("max over peaks with k \u2265 1"), "tR \u00b1 %", "RRT \u00b1 %", tr("peak name"), tr("peak no.")))),
            textInput(ns("tr_value"), tr("tR, RRT, name or no."), value = as.character(k[[1]]$peak$rt %||% ""), width = "140px"),
            radioButtons(ns("tr_scope"), tr("Over"), inline = TRUE,
                         choices = stats::setNames(c("selection", "lot", "product"), c(tr("the selection"), tr("the lot"), tr("the product")))),
            radioButtons(ns("tr_x"), "x", inline = TRUE,
                         choices = stats::setNames(c("saved", "injected", "serial"), c(tr("Date saved"), tr("Injection date"), tr("Serial number"))))),
        plotly::plotlyOutput(ns("tr_plot"), height = "380px"),
        uiOutput(ns("tr_stats")),
        footer = tagList(downloadButton(ns("tr_csv"), tr("Export CSV")), modalButton(tr("Close")))))
    })
    trend_peak <- function(by, value) {
      v <- trimws(value %||% "")
      switch(by, rt = list(by = "rt", rt = as.numeric(v), tol = 0.03), rrt = list(by = "rrt", rrt = as.numeric(v), tol = 0.03),
             name = list(by = "name", name = v), no = list(by = "no", no = as.integer(v)), list(by = by))
    }
    observe({
      req(input$tr_metric, input$tr_by, input$tr_scope)
      by <- input$tr_by
      if (by %in% c("rt", "rrt", "no", "name") && !nzchar(trimws(input$tr_value %||% ""))) return()
      ids <- isolate(sel_ids())
      trend(tryCatch(run_trend(input$tr_metric, trend_peak(by, input$tr_value), input$tr_scope, ids), error = function(e) NULL))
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
        body, extra,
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
          db_call(lcqc::lcqc_db_set_verdict, id, if (identical(v, "none")) NA else v, reason = reason, row_version = rv, write = TRUE, session = root)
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
