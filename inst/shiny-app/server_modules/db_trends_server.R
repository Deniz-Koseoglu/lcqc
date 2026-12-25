# server_modules/db_trends_server.R
#
# Database > Trends (design/phase6_trending_exports_testmixes_spec.md 2.5; LCQC 1.4.0): control charts of a product,
# one point per tested column (its deciding test; the mean of a valid replicate group) or one per lot, from
# lcqc::lcqc_db_control_chart(). Charts are saved on the database with lcqc::lcqc_db_trend_charts() (meta key
# trend:<product uid>, no schema change); a chart made here and not saved yet lives in this session only. Set limits
# fixes the control limits from the baseline points shown (cc$freeze, with points left out and the reason); Clear limits
# goes back to trial limits; both are logged as a 'database' event by the package. A read-only database shows the
# charts with their saved (frozen) limits too, trial limits only when none are saved (decided 2026-12-25), and its
# write buttons are off (db_write_button()). Propose specification limits... (a chart of the columns whose metric and
# peak(s) match a specification of the product's approved method version, cc$spec_target): limits from the data
# (lcqc::lcqc_spc_propose_limits(): natural process limits centre +/- 3 sigma within, or the observed range), edited by
# the user, written as a draft method version with lcqc::lcqc_db_method_spec_limits() (approved in Products & methods).
#
# Other pages open a chart here with db_navigate("trends", kind = "product", id = <product_id>) after setting
#   session$userData$lcqc_db_trend_open <- list(metric, peak_lineage, peak2_lineage, lot)
# (all optional): the chart of that metric and peak(s) is selected (added when the product has none), 'lot' is
# highlighted. Used by the Products page (Trends), the Lots page (In product trend) and the Analyses page's Trend
# dialog (Open as control chart).
#
# Functions (also used by the Analyses and Lots pages and by tests):
#   db_trend_named_peaks(product_ids, lang, session)   named peaks of the products' default methods, one row per lineage
#   db_trend_metric_scope(metric)                      "peak", "pair", "column" or "replicate" (lcqc_spec_metrics())
#   db_trend_metric_choices(lang, tr)                  the metric picker, grouped by scope
#   db_trend_chart_peak(chart)                         the peak selector of a chart (named; none for column metrics)
#   db_trend_new_chart(metric, peak_lineage, peak2_lineage)   a new chart (not saved)
#   db_trend_chart_label(chart, peaks, lang)           "Retention time - naphthalene"
#   db_trend_cc_figure(cc, lang, hl_lot), db_trend_mr_figure(cc, lang)   the plotly I chart and MR chart
#   db_trend_csv(cc)                                   the points of a control chart for the CSV
#   db_trend_spec_text(target, lang)                   the limits of cc$spec_target as printed ("none" when it has none)

`%||%` <- function(x, y) if (is.null(x)) y else x

# ---- helpers ----------------------------------------------------------------------------------------------------------

# The named peaks of the method versions of the products' default test methods: data.frame(lineage, name, seq), one
# row per lineage, named as in the newest version that has it (Russian / Turkish names when given).
db_trend_named_peaks <- function(product_ids, lang = "en", session = shiny::getDefaultReactiveDomain()) {
  out <- data.frame(lineage = character(), name = character(), seq = numeric(), stringsAsFactors = FALSE)
  ids <- unique(stats::na.omit(suppressWarnings(as.numeric(product_ids))))
  rows <- list()
  for (pid in ids) {
    p <- db_call(lcqc::lcqc_db_get, "product", id = pid, session = session, alert = FALSE)
    mid <- suppressWarnings(as.numeric(p$default_method_id))
    if (!length(mid) || is.na(mid[1])) next
    vs <- db_call(lcqc::lcqc_db_list, "method_version", filters = list(method_id = mid[1]), include_inactive = TRUE,
                  session = session, alert = FALSE)
    if (is.null(vs) || !nrow(vs)) next
    for (vid in vs$version_id[order(-vs$version_no)]) {
      pk <- db_call(lcqc::lcqc_db_method_definition, vid, session = session, alert = FALSE)$peaks
      if (is.null(pk) || !nrow(pk) || is.null(pk$lineage_uid)) next
      nm <- as.character(pk$name)
      loc <- pk[[paste0("name_", lang)]]
      if (!is.null(loc)) nm <- ifelse(is.na(loc) | !nzchar(loc), nm, as.character(loc))
      rows[[length(rows) + 1L]] <- data.frame(lineage = as.character(pk$lineage_uid), name = nm,
                                              seq = as.numeric(pk$seq), stringsAsFactors = FALSE)
    }
  }
  if (!length(rows)) return(out)
  x <- do.call(rbind, rows)
  x <- x[!is.na(x$lineage) & !duplicated(x$lineage), , drop = FALSE]
  x <- x[order(x$seq), , drop = FALSE]
  rownames(x) <- NULL
  x
}

db_trend_metric_scope <- function(metric) {
  m <- tryCatch(lcqc::lcqc_spec_metrics(), error = function(e) NULL)
  s <- if (is.null(m)) NA_character_ else m$scope[match(as.character(metric)[1], m$metric)]
  if (!length(s) || is.na(s)) "peak" else s
}

# The metrics a chart can show, grouped by scope (peak, pair of peaks, column) for selectInput().
db_trend_metric_choices <- function(lang = "en", tr = function(x) x) {
  m <- tryCatch(lcqc::lcqc_spec_metrics(), error = function(e) NULL)
  if (is.null(m) || !nrow(m)) return(c(rt = "rt"))
  m <- m[m$scope %in% c("peak", "pair", "column"), , drop = FALSE]
  groups <- c(peak = "Peak", pair = "Pair of peaks", column = "Column")
  out <- lapply(names(groups), function(s) {
    x <- m[m$scope == s, , drop = FALSE]
    stats::setNames(x$metric, paste0(db_lbl(lang, "metric", x$metric), " (", x$metric, ")"))
  })
  names(out) <- vapply(unname(groups), function(g) as.character(tr(g)), "")
  out
}

.db_trend_blank <- function(v) is.null(v) || !length(v) || is.na(v[1]) || !nzchar(as.character(v[1]))

db_trend_chart_peak <- function(ch) {
  if (identical(db_trend_metric_scope(ch$metric), "column") || .db_trend_blank(ch$peak_lineage)) return(list(by = "min"))
  p <- list(by = "named", lineage = as.character(ch$peak_lineage[1]))
  if (!.db_trend_blank(ch$peak2_lineage)) p$lineage2 <- as.character(ch$peak2_lineage[1])
  p
}

db_trend_new_chart <- function(metric, peak_lineage = NULL, peak2_lineage = NULL, chart = "columns") {
  one <- function(v) if (.db_trend_blank(v)) NA_character_ else as.character(v[1])
  list(uid = lcqc::lcqc_db_new_uid(), metric = as.character(metric)[1], peak_lineage = one(peak_lineage),
       peak2_lineage = one(peak2_lineage), chart = chart, x = "date", rules = c(1L, 2L, 3L), include_failed = TRUE,
       spec_override = NULL, limits = NULL, saved = FALSE)
}

.db_trend_same <- function(a, b) {
  k <- function(v) if (.db_trend_blank(v)) "" else as.character(v[1])
  identical(a$metric, b$metric) && identical(k(a$peak_lineage), k(b$peak_lineage)) &&
    identical(k(a$peak2_lineage), k(b$peak2_lineage))
}

db_trend_chart_label <- function(ch, peaks = NULL, lang = "en") {
  nm <- function(l) {
    if (.db_trend_blank(l)) return(NULL)
    j <- if (is.null(peaks)) NA else match(l, peaks$lineage)
    if (is.na(j)) substr(l, 1, 8) else peaks$name[j]
  }
  p1 <- nm(ch$peak_lineage)
  p2 <- nm(ch$peak2_lineage)
  pk <- if (identical(ch$metric, "k_ratio") && length(p1) && length(p2)) paste0("k(", p2, ") / k(", p1, ")") else
    paste(c(p1, p2), collapse = "/")
  paste0(db_lbl(lang, "metric", ch$metric), if (nzchar(pk)) paste0(" \u2014 ", pk))
}

.db_trend_num <- function(v, lang, decimals = NA) {
  v <- suppressWarnings(as.numeric(v))
  out <- db_fmt_num(v, lang, decimals)
  out[!is.finite(v)] <- "\u2014"
  out
}

# The I chart (or the lot means chart) of lcqc::lcqc_db_control_chart(): lots as alternating bands (the highlighted
# lot in yellow), method version changes as vertical lines, control limits (dashed while provisional), zones and
# specification limits; points orange when out of control, red when out of specification, hollow when flagged.
db_trend_cc_figure <- function(cc, lang = "en", hl_lot = NULL) {
  st <- function(code) db_lbl(lang, "spc_stat", code)
  p <- cc$points
  lim <- cc$limits
  lots <- identical(cc$chart, "lots")
  n <- NROW(p)
  ylab <- paste0(db_lbl(lang, "metric", cc$metric), if (!is.null(cc$peak_label[[lang]])) paste0(" (", cc$peak_label[[lang]], ")"))
  fig <- if (n) plotly::plot_ly() else plotly::plotly_empty(type = "scatter", mode = "markers")
  if (!n) return(plotly::layout(fig, yaxis = list(title = ylab), xaxis = list(title = st("point"))))
  x <- p$i
  y <- p$value
  na <- is.na(y)
  flagged <- na | (if (!is.null(p$flagged)) p$flagged %in% TRUE else FALSE)
  col <- ifelse(p$oos %in% TRUE, "#c62828", ifelse(p$ooc %in% TRUE, "#ef6c00", "#1f5f99"))
  col[na] <- "#9e9e9e"
  mid <- if (is.finite(lim$center %||% NA)) lim$center else mean(y, na.rm = TRUE)
  yplot <- ifelse(na, mid, y)
  hl <- if (length(hl_lot) && !is.null(p$lot_id)) p$lot_id %in% hl_lot else rep(FALSE, n)
  num <- function(v) .db_trend_num(v, lang)
  rules <- ifelse(nzchar(p$rules %||% ""), paste0("<br>", st("rule_no"), ": ", p$rules), "")
  oos <- ifelse(p$oos %in% TRUE, paste0("<br>", st("out_of_spec")), "")
  hover <- if (lots) {
    paste0(st("lot"), ": ", p$lot_number, "<br>", st("n_columns"), ": ", p$n_columns, "<br>", st("mean"), ": ", num(y),
           rules)
  } else {
    gn <- ifelse(is.na(p$g_number), "", paste0(" \u00b7 ", p$g_number))
    paste0(p$serial, " \u00b7 ", st("lot"), " ", ifelse(is.na(p$lot_number), "\u2014", p$lot_number), "<br>",
           p$a_number, gn, "<br>", substr(p$tested_at, 1, 10), " \u00b7 ", ifelse(is.na(p$version_label), "", p$version_label),
           "<br>", st("value"), ": ", ifelse(na, ifelse(is.na(p$flag), "\u2014", p$flag), num(y)),
           ifelse(!na & flagged & !is.na(p$flag), paste0(" (", p$flag, ")"), ""), rules, oos)
  }
  ok <- !na
  if (sum(ok) > 1L) {
    fig <- plotly::add_trace(fig, x = x[ok], y = y[ok], type = "scatter", mode = "lines",
                             line = list(color = "#b0bec5", width = 1), hoverinfo = "none", showlegend = FALSE)
  }
  fig <- plotly::add_trace(fig, x = x, y = yplot, type = "scatter", mode = "markers", text = hover, hoverinfo = "text",
                           showlegend = FALSE,
                           marker = list(color = ifelse(flagged, "rgba(0,0,0,0)", col), size = ifelse(hl, 12, 9),
                                         symbol = ifelse(p$excluded %in% TRUE, "diamond", "circle"),
                                         line = list(color = ifelse(hl, "#000000", col), width = ifelse(hl, 2.5, 1.5))))
  shapes <- list()
  ann <- list()
  hline <- function(yv, color, dash, width = 1.2, label = NULL) {
    if (is.null(yv) || !length(yv) || !is.finite(yv)) return(invisible())
    shapes[[length(shapes) + 1L]] <<- list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = yv, y1 = yv,
                                           line = list(color = color, dash = dash, width = width))
    if (!is.null(label)) ann[[length(ann) + 1L]] <<- list(xref = "paper", x = 1, xanchor = "left", y = yv, text = label,
                                                         showarrow = FALSE, font = list(size = 10, color = color))
  }
  if (isTRUE(lim$shown)) {
    dash <- if (isTRUE(lim$provisional)) "dash" else "solid"
    for (z in c("z1_lower", "z1_upper", "z2_lower", "z2_upper")) hline(lim[[z]], "#cfd8dc", "dot", 0.8)
    hline(lim$center, "#455a64", "solid", label = "CL")
    hline(lim$ucl, "#ef6c00", dash, label = "UCL")
    hline(lim$lcl, "#ef6c00", dash, label = "LCL")
  } else hline(mid, "#90a4ae", "dot")
  if (!lots) {
    hline(cc$spec$lower, "#c62828", "dashdot", label = "LSL")
    hline(cc$spec$upper, "#c62828", "dashdot", label = "USL")
    #lots as alternating bands (runs of the same lot in the order of the points)
    key <- ifelse(is.na(p$lot_id), "", as.character(p$lot_id))
    r <- rle(key)
    if (length(r$lengths) <= 60L) {
      ends <- cumsum(r$lengths)
      starts <- ends - r$lengths + 1L
      for (k in seq_along(ends)) {
        is_hl <- any(hl[starts[k]:ends[k]])
        fill <- if (is_hl) "rgba(255,213,79,0.30)" else if (k %% 2L == 0L) "rgba(120,144,156,0.10)" else NULL
        if (!is.null(fill)) {
          shapes[[length(shapes) + 1L]] <- list(type = "rect", xref = "x", yref = "paper", x0 = x[starts[k]] - 0.5,
                                                x1 = x[ends[k]] + 0.5, y0 = 0, y1 = 1, fillcolor = fill,
                                                line = list(width = 0), layer = "below")
        }
        if (length(ends) <= 25L && nzchar(r$values[k])) {
          ann[[length(ann) + 1L]] <- list(xref = "x", yref = "paper", x = (x[starts[k]] + x[ends[k]]) / 2, y = 1,
                                          yanchor = "bottom", text = p$lot_number[starts[k]], showarrow = FALSE,
                                          font = list(size = 9, color = "#78909c"))
        }
      }
    }
    for (v in cc$version_changes) {
      if (v < 1L || v > n) next
      shapes[[length(shapes) + 1L]] <- list(type = "line", xref = "x", yref = "paper", x0 = x[v] - 0.5, x1 = x[v] - 0.5,
                                            y0 = 0, y1 = 1, line = list(color = "#7e57c2", dash = "dot", width = 1.5))
      ann[[length(ann) + 1L]] <- list(xref = "x", yref = "paper", x = x[v] - 0.5, y = 0, xanchor = "left",
                                      yanchor = "bottom", text = p$version_label[v], showarrow = FALSE,
                                      font = list(size = 9, color = "#7e57c2"))
    }
  }
  xaxis <- list(title = if (lots) st("lot") else if (identical(cc$x, "serial")) st("serial") else st("point"),
                zeroline = FALSE)
  if (lots || n <= 40L) {
    xaxis$tickvals <- x
    xaxis$ticktext <- if (lots) p$lot_number else if (identical(cc$x, "serial")) p$serial else substr(p$tested_at, 1, 10)
  }
  plotly::layout(fig, title = list(text = st(if (lots) "lot_chart" else "i_chart"), font = list(size = 13), x = 0),
                 xaxis = xaxis, yaxis = list(title = ylab, zeroline = FALSE), shapes = shapes, annotations = ann,
                 hovermode = "closest", margin = list(r = 45, t = 40))
}

db_trend_mr_figure <- function(cc, lang = "en") {
  st <- function(code) db_lbl(lang, "spc_stat", code)
  p <- cc$points
  lim <- cc$limits
  ok <- if (NROW(p)) !is.na(p$mr) else logical(0)
  fig <- if (any(ok)) plotly::plot_ly() else plotly::plotly_empty(type = "scatter", mode = "markers")
  if (any(ok)) {
    col <- ifelse(p$mr_out %in% TRUE, "#ef6c00", "#1f5f99")
    fig <- plotly::add_trace(fig, x = p$i[ok], y = p$mr[ok], type = "scatter", mode = "lines+markers",
                             line = list(color = "#b0bec5", width = 1), marker = list(color = col[ok], size = 7),
                             text = paste0("MR: ", .db_trend_num(p$mr[ok], lang)), hoverinfo = "text", showlegend = FALSE)
  }
  shapes <- list()
  hl <- function(yv, color, dash) {
    if (is.null(yv) || !length(yv) || !is.finite(yv)) return(invisible())
    shapes[[length(shapes) + 1L]] <<- list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = yv, y1 = yv,
                                           line = list(color = color, dash = dash, width = 1.2))
  }
  if (isTRUE(lim$shown)) {
    hl(lim$mr_bar, "#455a64", "solid")
    hl(lim$mr_ucl, "#ef6c00", if (isTRUE(lim$provisional)) "dash" else "solid")
  }
  plotly::layout(fig, title = list(text = st("mr_chart"), font = list(size = 13), x = 0), shapes = shapes,
                 xaxis = list(title = "", zeroline = FALSE), yaxis = list(title = "MR", rangemode = "tozero"),
                 margin = list(r = 45, t = 40))
}

# The points of a control chart for the CSV, with the limits in every row.
db_trend_csv <- function(cc) {
  if (is.null(cc) || !NROW(cc$points)) return(data.frame())
  p <- cc$points
  keep <- if (identical(cc$chart, "lots")) {
    c("i", "lot_number", "n_columns", "n", "value", "sd", "n_failed", "first_tested_at", "last_tested_at", "baseline",
      "excluded", "mr", "rules", "ooc", "oos")
  } else {
    c("i", "serial", "lot_number", "a_number", "g_number", "n_inj", "tested_at", "version_label", "verdict", "value",
      "flag", "baseline", "excluded", "mr", "rules", "ooc", "oos")
  }
  d <- p[, intersect(keep, names(p)), drop = FALSE]
  lim <- cc$limits
  num <- function(v) if (is.null(v) || !length(v)) NA_real_ else suppressWarnings(as.numeric(v[1]))
  d$metric <- cc$metric
  d$center <- num(lim$center)
  d$ucl <- num(lim$ucl)
  d$lcl <- num(lim$lcl)
  d$lsl <- num(cc$spec$lower)
  d$usl <- num(cc$spec$upper)
  d$limits <- if (isTRUE(lim$frozen)) "fixed" else "trial"
  d
}

# The limits of a chart's specification (cc$spec_target) as printed, or NA when it has none.
db_trend_spec_text <- function(target, lang = "en") {
  if (is.null(target)) return(NA_character_)
  out <- tryCatch(lcqc::lcqc_spec_format(list(lower = target$lower, upper = target$upper,
                                              lower_incl = as.integer(isTRUE(target$lower_incl)),
                                              upper_incl = as.integer(isTRUE(target$upper_incl)),
                                              decimals = target$decimals, metric = target$metric,
                                              unit = target$unit), lang = lang),
                  error = function(e) NA_character_)
  as.character(out)[1]
}

# ---- the page -----------------------------------------------------------------------------------------------------------

db_trends_server <- function(id, i18n, sync, config, main_input, main_session = NULL, active = reactive(TRUE), ...) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    ud <- session$userData
    db_app_init(session)
    tr <- function(x) i18n$t(x)
    has_db <- reactive(!is.null(ud$lcqc_db()))
    rev <- reactive(ud$lcqc_db_rev())
    lang <- reactive(db_lang(session))
    st <- function(code) db_lbl(lang(), "spc_stat", code)
    notify <- function(text) {
      tryCatch(showNotification(text, duration = 6, session = session), error = function(e) NULL)
      ud$lcqc_db_last_note <- text
    }
    output$help <- renderUI(db_help_icon("db_trends_help", i18n))
    output$ro_note <- renderUI(db_readonly_note(session, tr))

    # ---- product, charts ----
    products <- reactive({
      req(active(), has_db())
      rev()
      db_call(lcqc::lcqc_db_list, "product", include_inactive = TRUE, limit = 100000L, session = session, alert = FALSE)
    })
    prod <- reactiveVal(NULL)
    drafts <- reactiveVal(list())   # charts made in this session, not saved yet
    cur_uid <- reactiveVal(NULL)
    hl_lot <- reactiveVal(NULL)
    set_product <- function(pid) {
      pid <- suppressWarnings(as.numeric(pid))
      pid <- if (!length(pid) || is.na(pid[1])) NULL else pid[1]
      if (identical(pid, isolate(prod()))) return(invisible(FALSE))
      prod(pid)
      drafts(list())
      cur_uid(NULL)
      hl_lot(NULL)
      invisible(TRUE)
    }
    observe({
      p <- products()
      req(!is.null(p))
      ch <- if (nrow(p)) stats::setNames(as.character(p$product_id), paste0(p$part_number, " \u2014 ", db_txt(p$name))) else character(0)
      updateSelectizeInput(session, "product", choices = c(stats::setNames("", tr("Choose a product")), ch),
                           selected = as.character(isolate(prod()) %||% ""))
    })
    observeEvent(input$product, set_product(input$product), ignoreInit = TRUE)

    peaks <- reactive({
      pid <- prod()
      req(!is.null(pid), has_db())
      rev()
      db_trend_named_peaks(pid, lang(), session)
    })
    saved <- reactive({
      pid <- prod()
      req(!is.null(pid), has_db())
      rev()
      r <- db_call(lcqc::lcqc_db_trend_charts, pid, session = session, alert = FALSE)
      lapply(r$charts %||% list(), function(x) { x$saved <- TRUE; x })
    })
    uids <- function(cs) vapply(cs, function(x) as.character(x$uid), "")
    charts <- reactive({
      s <- saved()
      su <- uids(s)
      c(s, Filter(function(x) !(x$uid %in% su), drafts()))
    })
    observe({
      cs <- tryCatch(charts(), error = function(e) list())
      u <- cur_uid()
      us <- uids(cs)
      if (length(us) && (is.null(u) || !(u %in% us))) cur_uid(us[1])
    })
    cur <- reactive({
      cs <- charts()
      u <- cur_uid()
      req(!is.null(u))
      j <- match(u, uids(cs))
      req(!is.na(j))
      cs[[j]]
    })
    observeEvent(input$pick, cur_uid(as.character(input$pick)))
    observeEvent(cur_uid(), {
      ch <- tryCatch(isolate(cur()), error = function(e) NULL)
      if (is.null(ch)) return()
      updateRadioButtons(session, "kind", selected = ch$chart)
      updateRadioButtons(session, "xo", selected = ch$x)
      updateCheckboxGroupInput(session, "rules", selected = as.character(ch$rules))
      updateCheckboxInput(session, "failed", value = isTRUE(ch$include_failed))
    })
    # new charts (from Add chart, the specifications or another page): a chart already listed is selected instead
    add_drafts <- function(new) {
      cs <- tryCatch(isolate(charts()), error = function(e) list())
      first <- NULL
      add <- list()
      for (ch in new) {
        dup <- Filter(function(o) .db_trend_same(o, ch), c(cs, add))
        if (length(dup)) {
          first <- first %||% dup[[1]]$uid
          next
        }
        add[[length(add) + 1L]] <- ch
        first <- first %||% ch$uid
      }
      if (length(add)) drafts(c(isolate(drafts()), add))
      if (!is.null(first)) cur_uid(first)
      length(add)
    }

    output$left_buttons <- renderUI({
      req(!is.null(prod()))
      div(class = "lcqc-db-toolbar",
          actionButton(ns("add"), tr("Add chart"), icon = icon("plus"), class = "btn-success btn-sm"),
          actionButton(ns("preset"), tr("Charts from the specifications"), icon = icon("list-check"), class = "btn-default btn-sm"))
    })
    output$charts <- renderUI({
      req(!is.null(prod()))
      cs <- charts()
      u <- cur_uid()
      L <- lang()
      pk <- peaks()
      if (!length(cs)) return(tags$p(class = "lcqc-db-muted", tr("No charts yet: Add chart, or Charts from the specifications.")))
      lapply(cs, function(ch) {
        tags$button(type = "button", class = paste("btn btn-default btn-sm lcqc-trend-item", if (identical(ch$uid, u)) "active"),
                    `data-uid` = ch$uid,
                    onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'})", ns("pick"), ch$uid),
                    db_trend_chart_label(ch, pk, L),
                    if (identical(ch$chart, "lots")) tags$span(class = "lcqc-db-muted", paste0(" \u00b7 ", st("per_lot"))),
                    if (!is.null(ch$limits)) tags$span(title = st("frozen"), " ", icon("lock")),
                    if (!isTRUE(ch$saved)) tags$span(class = "lcqc-db-muted", paste0(" (", tr("not saved"), ")")))
      })
    })

    # ---- Add chart, Charts from the specifications ----
    observeEvent(input$add, {
      if (is.null(isolate(prod()))) return()
      pk <- isolate(peaks())
      pch <- if (nrow(pk)) stats::setNames(pk$lineage, pk$name) else character(0)
      db_modal(session, modalDialog(
        title = tr("Add chart"), easyClose = TRUE,
        selectInput(ns("add_metric"), tr("Metric"), choices = db_trend_metric_choices(isolate(lang()), tr), selected = "rt",
                    width = "100%"),
        selectInput(ns("add_peak"), tr("Peak"), choices = c(stats::setNames("", tr("(none)")), pch), width = "100%"),
        selectInput(ns("add_peak2"), tr("Second peak"), choices = c(stats::setNames("", tr("(none)")), pch), width = "100%"),
        tags$p(class = "lcqc-db-muted", style = "font-size: 12px;",
               tr("The peaks are the named peaks of the product's test method, followed across its versions. A pair metric needs the second peak (without it: the pair that ends at the peak); k_ratio is k(second peak) / k(peak). Column metrics need no peak.")),
        if (!nrow(pk)) tags$p(class = "lcqc-db-warn", tr("The product's test method has no named peaks: only column metrics can be charted.")),
        footer = tagList(modalButton(tr("Cancel")), actionButton(ns("add_ok"), tr("Add chart"), class = "btn-primary"))
      ), "trend_add")
    })
    observeEvent(input$add_ok, {
      m <- input$add_metric %||% ""
      sc <- db_trend_metric_scope(m)
      p1 <- input$add_peak %||% ""
      p2 <- input$add_peak2 %||% ""
      if (!nzchar(m)) return()
      if (sc != "column" && !nzchar(p1)) return(db_alert(session, tr("Add chart"), tr("Choose a peak."), "info"))
      if (identical(m, "k_ratio") && !nzchar(p2)) {
        return(db_alert(session, tr("Add chart"), tr("k_ratio needs a second peak."), "info"))
      }
      add_drafts(list(db_trend_new_chart(m, if (sc != "column") p1, if (sc == "pair") p2)))
      db_modal_close(session)
    })
    observeEvent(input$preset, {
      pid <- isolate(prod())
      if (is.null(pid)) return()
      title <- tr("Charts from the specifications")
      mv <- db_call(lcqc::lcqc_db_method_for, pid, session = session, alert = FALSE)
      if (is.null(mv) || !nrow(mv)) return(db_alert(session, title, tr("The product has no approved test method version."), "info"))
      mv <- mv[order(-mv$version_no), , drop = FALSE][1, , drop = FALSE]
      sp <- db_call(lcqc::lcqc_db_method_definition, mv$version_id, session = session, alert = FALSE)$specs
      # release and information specifications (the parameters of a test mix, whose limits are set from these charts)
      if (!is.null(sp)) sp <- sp[sp$scope %in% c("peak", "pair", "column"), , drop = FALSE]
      if (is.null(sp) || !nrow(sp)) return(db_alert(session, title, tr("The approved method version has no specifications to chart."), "info"))
      new <- lapply(seq_len(nrow(sp)), function(i) {
        db_trend_new_chart(sp$metric[i], if (sp$scope[i] != "column") sp$peak_lineage[i],
                           if (sp$scope[i] == "pair") sp$peak2_lineage[i])
      })
      n <- add_drafts(new)
      notify(sprintf(tr("%d charts added from the specifications of %s."), as.integer(n), paste0(mv$name, " v", mv$version_no)))
    })

    # ---- controls ----
    output$controls <- renderUI({
      req(!is.null(prod()))
      L <- lang()
      ch <- tryCatch(isolate(cur()), error = function(e) NULL)
      rl <- db_lbl(L, "spc_rule", as.character(1:8))
      iv <- function(id) isolate(input[[id]])
      div(class = "lcqc-db-filters",
          radioButtons(ns("kind"), NULL, inline = TRUE, selected = iv("kind") %||% ch$chart %||% "columns",
                       choices = stats::setNames(c("columns", "lots"), c(st("per_column"), st("per_lot")))),
          radioButtons(ns("xo"), tr("Order"), inline = TRUE, selected = iv("xo") %||% ch$x %||% "date",
                       choices = stats::setNames(c("date", "serial"), c(tr("Test date"), st("serial")))),
          db_date_input(ns("from"), tr("From"), value = iv("from") %||% NA, width = "130px"),
          db_date_input(ns("to"), tr("To"), value = iv("to") %||% NA, width = "130px"),
          checkboxInput(ns("failed"), tr("Include failed columns"), value = iv("failed") %||% isTRUE(ch$include_failed %||% TRUE)),
          checkboxGroupInput(ns("rules"), st("rules"), inline = TRUE, selected = iv("rules") %||% as.character(ch$rules %||% 1:3),
                             choiceValues = as.character(1:8),
                             choiceNames = lapply(1:8, function(k) tags$span(title = rl[k], k))))
    })
    settings <- reactive({
      ch <- cur()
      day <- function(v) {
        d <- tryCatch(as.Date(v[1]), error = function(e) NA)
        if (!length(v) || is.na(d)) NULL else format(d)
      }
      list(chart = input$kind %||% ch$chart, x = input$xo %||% ch$x,
           rules = if (length(input$rules)) as.integer(input$rules) else as.integer(ch$rules),
           include_failed = if (is.null(input$failed)) isTRUE(ch$include_failed) else isTRUE(input$failed),
           from = day(input$from), to = day(input$to))
    })

    # ---- the control chart ----
    # (saved limits for the kind of chart they were set on, on a read-only database as well; trial limits otherwise)
    make_cc <- function(ch, s, pid, use_limits = TRUE, excluded = NULL) {
      lim <- if (use_limits && identical(s$chart, ch$chart)) ch$limits else NULL
      if (is.null(lim) && length(excluded)) lim <- list(excluded = excluded)
      err <- NULL
      x <- db_call(lcqc::lcqc_db_control_chart, pid, ch$metric, db_trend_chart_peak(ch), chart = s$chart, from = s$from,
                   to = s$to, include_failed = s$include_failed, x = s$x, rules = s$rules, limits = lim,
                   spec = ch$spec_override, session = session, alert = FALSE,
                   error = function(cnd) { err <<- conditionMessage(cnd); TRUE })
      list(cc = x, error = err)
    }
    ccr <- reactive({
      ch <- cur()
      pid <- prod()
      req(active(), has_db())
      rev()
      ud$lcqc_db()
      make_cc(ch, settings(), pid)
    })
    cc <- reactive(ccr()$cc)

    output$head <- renderUI({
      r <- ccr()
      if (!is.null(r$error)) return(div(class = "lcqc-db-err", icon("triangle-exclamation"), " ", r$error))
      x <- r$cc
      req(!is.null(x))
      L <- lang()
      lim <- x$limits
      sp <- x$spec
      f <- function(v) .db_trend_num(v, L)
      spec_txt <- if (identical(sp$source, "none")) st("spec_none") else {
        paste0(f(sp$lower), " \u2013 ", f(sp$upper), " (",
               if (identical(sp$source, "override")) tr("limits of this chart") else sp$version_label, ")")
      }
      lim_txt <- if (isTRUE(lim$frozen)) {
        ls <- x$limits_set
        paste0(st("frozen"), " \u00b7 ", st("limits_set"), " ", ls$set_by %||% "", ", ", substr(ls$set_at %||% "", 1, 10),
               if (!is.null(ls$reason) && !is.na(ls$reason)) paste0(" \u00b7 ", ls$reason))
      } else st("trial")
      hl <- hl_lot()
      hl_num <- if (length(hl)) x$lots$lot_number[x$lots$lot_id %in% hl]
      div(
        tags$h4(style = "margin-bottom: 4px;", x$product$part_number, " \u2014 ", db_lbl(L, "metric", x$metric),
                if (!is.null(x$peak_label[[L]])) paste0(" (", x$peak_label[[L]], ")")),
        div(class = "lcqc-db-kv",
            tags$span(st("spec_source")), tags$span(spec_txt),
            tags$span(st("limits")), tags$span(lim_txt),
            tags$span(paste0(st("center"), " / UCL / LCL")),
            tags$span(paste(f(lim$center), f(lim$ucl), f(lim$lcl), sep = " / "), " \u00b7 ", st("sigma_within"), " ", f(lim$sigma)),
            tags$span(st("baseline")), tags$span(as.character(lim$n %||% 0L), " \u00b7 ", st("n"), " ", sum(!is.na(x$points$value)))),
        if (length(hl)) div(class = "lcqc-trend-note", icon("highlighter"), " ", tr("Lot highlighted:"), " ",
                            if (length(hl_num)) paste(hl_num, collapse = ", ") else tr("no tested column of this lot in the chart"),
                            " ", actionLink(ns("hl_clear"), tr("Clear"))),
        lapply(x$notes, function(k) div(class = "lcqc-trend-note", icon("circle-info"), " ", st(k))))
    })
    observeEvent(input$hl_clear, hl_lot(NULL))
    output$i_plot <- plotly::renderPlotly({
      x <- cc()
      req(!is.null(x))
      db_trend_cc_figure(x, lang(), hl_lot())
    })
    output$mr_plot <- plotly::renderPlotly({
      x <- cc()
      req(!is.null(x))
      db_trend_mr_figure(x, lang())
    })
    output$cap <- renderUI({
      x <- cc()
      req(!is.null(x))
      L <- lang()
      cp <- x$capability
      head <- tags$h5(tags$strong(st("capability")))
      if (is.null(cp)) return(div(head, tags$p(class = "lcqc-db-muted", st(if ("spec_rule" %in% x$notes) "spec_rule" else "spec_none"))))
      f <- function(v, d = NA) .db_trend_num(v, L, d)
      ci <- if (is.finite(cp$cpk_lower %||% NA)) paste0(f(cp$cpk_lower, 2), " \u2013 ", f(cp$cpk_upper, 2)) else "\u2014"
      rows <- list(c(st("n"), as.character(cp$n)), c(st("mean"), f(cp$mean)), c(st("sd"), f(cp$sd)),
                   c(st("sigma_within"), f(cp$sigma_within)), c(st("cp"), f(cp$cp, 2)), c(st("cpk"), f(cp$cpk, 2)),
                   c(paste0(st("cpk_ci"), " (95 %)"), ci), c(st("pp"), f(cp$pp, 2)), c(st("ppk"), f(cp$ppk, 2)),
                   c(st("observed_oos"), paste0(cp$n_oos, " (", f(cp$pct_oos, 1), " %)")),
                   c(st("expected_ppm"), f(cp$ppm, 0)), c(st("shapiro_p"), f(cp$shapiro_p, 3)))
      df <- data.frame(vapply(rows, `[`, "", 1), vapply(rows, `[`, "", 2), stringsAsFactors = FALSE)
      names(df) <- c(st("result"), st("value"))
      div(head, db_html_table(df))
    })
    output$hits <- renderUI({
      x <- cc()
      req(!is.null(x))
      L <- lang()
      p <- x$points
      head <- tags$h5(tags$strong(st("rule_hits")))
      hit <- which(p$ooc %in% TRUE | p$oos %in% TRUE)
      if (!length(hit)) return(div(head, tags$p(class = "lcqc-db-muted", st("none"))))
      lots <- identical(x$chart, "lots")
      rl <- db_lbl(L, "spc_rule", as.character(1:8))
      rows <- lapply(hit, function(k) {
        id <- if (lots) p$lot_id[k] else p$analysis_id[k]
        rn <- as.integer(strsplit(p$rules[k] %||% "", ",", fixed = TRUE)[[1]])
        tags$tr(class = "lcqc-trend-hit", `data-id` = id,
                onclick = sprintf("Shiny.setInputValue('%s', %s, {priority: 'event'})", ns(if (lots) "hit_lot" else "hit"), id),
                tags$td(p$i[k]), tags$td(if (lots) p$lot_number[k] else paste(p$serial[k], p$a_number[k])),
                tags$td(.db_trend_num(p$value[k], L)),
                tags$td(title = paste(rl[rn[!is.na(rn) & rn >= 1 & rn <= 8]], collapse = "; "), p$rules[k]),
                tags$td(if (isTRUE(p$oos[k])) tags$span(class = "lcqc-db-err", st("out_of_spec"))
                        else tags$span(class = "lcqc-db-warn", st("out_of_control"))))
      })
      div(head, tags$table(class = "table table-condensed lcqc-db-table",
                           tags$thead(tags$tr(tags$th(st("point")), tags$th(if (lots) st("lot") else st("serial")),
                                              tags$th(st("value")), tags$th(st("rule_no")), tags$th(""))),
                           tags$tbody(rows)))
    })
    observeEvent(input$hit, db_navigate("analyses", kind = "analysis", id = as.numeric(input$hit), session = session))
    observeEvent(input$hit_lot, db_navigate("lots", kind = "lot", id = as.numeric(input$hit_lot), session = session))
    output$lots <- renderUI({
      x <- cc()
      req(!is.null(x))
      L <- lang()
      lt <- x$lots
      if (is.null(lt) || !nrow(lt)) return(NULL)
      f <- function(v) .db_trend_num(v, L)
      df <- data.frame(lt$lot_number, as.character(lt$n_columns), as.character(lt$n), f(lt$mean), f(lt$sd), f(lt$rsd),
                       f(lt$min), f(lt$max), as.character(lt$n_failed), stringsAsFactors = FALSE)
      names(df) <- c(st("lot"), st("n_columns"), st("n"), st("mean"), st("sd"), st("rsd"), st("min"), st("max"), st("n_failed"))
      hl <- hl_lot()
      v <- x$variance
      div(class = "lcqc-db-section", tags$h5(tags$strong(st("lot_table"))),
          db_html_table(df, row_style = ifelse(lt$lot_id %in% hl, "background: #fff3c4;", "")),
          if (!is.null(v)) tags$p(style = "font-size: 12px;", paste0(st("sd_within"), ": ", f(v$sd_within), " \u00b7 ",
                                                                     st("sd_between"), ": ", f(v$sd_between))))
    })

    # ---- actions: save, limits, remove, CSV, PDF ----
    output$actions <- renderUI({
      ch <- cur()
      ud$lcqc_db()
      x <- tryCatch(cc(), error = function(e) NULL)
      wb <- function(id, label, icon_name, cls = "btn-default btn-sm") db_write_button(ns(id), label, icon_name, session, tr, class = cls)
      div(class = "lcqc-db-toolbar",
          wb("save", tr("Save chart..."), "floppy-disk"),
          wb("set_limits", tr("Set limits..."), "lock", "btn-primary btn-sm"),
          if (!is.null(ch$limits)) wb("clear_limits", tr("Clear limits..."), "lock-open"),
          if (!is.null(x$spec_target) && identical(x$chart, "columns")) wb("propose", tr("Propose specification limits..."), "ruler-vertical"),
          if (isTRUE(ch$saved)) wb("remove", tr("Remove chart..."), "trash") else
            actionButton(ns("remove"), tr("Remove chart..."), icon = icon("trash"), class = "btn-default btn-sm"),
          downloadButton(ns("csv"), tr("Export CSV"), class = "btn-default btn-sm"),
          downloadButton(ns("pdf"), tr("PDF report"), class = "btn-default btn-sm"))
    })
    payload <- function(ch, s, limits) {
      list(uid = ch$uid, metric = ch$metric, peak_lineage = ch$peak_lineage, peak2_lineage = ch$peak2_lineage,
           chart = s$chart, x = s$x, rules = s$rules, include_failed = s$include_failed, spec_override = ch$spec_override,
           limits = limits)
    }
    reason_of <- function() {
      r <- trimws(isolate(input$reason) %||% "")
      if (nzchar(r)) r else NULL
    }
    write_charts <- function(charts, done_text) {
      res <- db_call(lcqc::lcqc_db_trend_charts, isolate(prod()), charts, reason = reason_of(), write = TRUE, session = session)
      if (!is.null(res)) {
        # (a chart written is the saved one from now on: its unsaved copy goes)
        drafts(Filter(function(x) !identical(x$uid, charts$uid), isolate(drafts())))
        db_modal_close(session)
        notify(done_text)
      }
      invisible(res)
    }
    refuse_readonly <- function() {
      if (db_writable(session)) return(FALSE)
      db_call(function(d) NULL, write = TRUE, session = session)
      TRUE
    }
    observeEvent(input$save, {
      if (refuse_readonly()) return()
      db_reason_modal(session, ns, "trend_save", tr("Save chart"),
                      tr("The chart is saved for the product with its settings, for everyone who uses this database."),
                      "save_ok", tr("Save"), tr = tr)
    })
    observeEvent(input$save_ok, {
      ch <- isolate(cur())
      s <- isolate(settings())
      write_charts(payload(ch, s, if (identical(s$chart, ch$chart)) ch$limits), tr("The chart is saved."))
    })
    observeEvent(input$set_limits, {
      if (refuse_readonly()) return()
      x <- isolate(cc())
      if (is.null(x)) return()
      if (!isTRUE((x$freeze$n %||% 0L) >= 8L)) return(db_alert(session, tr("Set limits"), st("no_limits"), "info"))
      p <- x$points
      b <- which(p$baseline %in% TRUE | p$excluded %in% TRUE)
      lab <- if (identical(x$chart, "lots")) p$lot_number[b] else paste(p$serial[b], p$a_number[b])
      ex <- vapply(x$freeze$excluded %||% list(), function(e) as.character(e$uid %||% NA), "")
      db_reason_modal(session, ns, "trend_limits", tr("Set limits"),
                      sprintf(tr("The control limits are fixed from the baseline points shown (%d points: centre %s, sigma within %s). Later points are checked against them."),
                              as.integer(x$freeze$n), .db_trend_num(x$limits$center, lang()), .db_trend_num(x$limits$sigma, lang())),
                      "limits_ok", tr("Set limits"), tr = tr,
                      extra = selectizeInput(ns("lim_excl"), tr("Leave out of the baseline (for the reason below)"),
                                             choices = stats::setNames(p$uid[b], lab), selected = ex, multiple = TRUE,
                                             width = "100%"))
    })
    observeEvent(input$limits_ok, {
      ch <- isolate(cur())
      s <- isolate(settings())
      r <- reason_of()
      ex <- lapply(as.character(input$lim_excl %||% character(0)), function(u) list(uid = u, reason = r %||% NA_character_))
      x <- make_cc(ch, s, isolate(prod()), use_limits = FALSE, excluded = ex)$cc
      if (is.null(x)) return()
      if (!isTRUE((x$freeze$n %||% 0L) >= 8L)) return(db_alert(session, tr("Set limits"), st("no_limits"), "info"))
      write_charts(payload(ch, s, x$freeze), tr("The control limits are set."))
    })
    observeEvent(input$clear_limits, {
      if (refuse_readonly()) return()
      db_reason_modal(session, ns, "trend_clear", tr("Clear limits"),
                      tr("The chart goes back to trial limits from its first points."), "clear_ok", tr("Clear limits"), tr = tr)
    })
    observeEvent(input$clear_ok, {
      ch <- isolate(cur())
      write_charts(payload(ch, isolate(settings()), NULL), tr("The control limits are cleared."))
    })
    observeEvent(input$remove, {
      ch <- isolate(cur())
      if (!isTRUE(ch$saved)) {
        drafts(Filter(function(x) !identical(x$uid, ch$uid), isolate(drafts())))
        cur_uid(NULL)
        return()
      }
      if (refuse_readonly()) return()
      db_reason_modal(session, ns, "trend_remove", tr("Remove chart"),
                      tr("The saved chart and its limits are removed for everyone who uses this database."), "remove_ok",
                      tr("Remove chart"), tr = tr, ok_class = "btn-danger")
    })
    observeEvent(input$remove_ok, {
      ch <- isolate(cur())
      res <- write_charts(list(uid = ch$uid, delete = TRUE), tr("The chart is removed."))
      if (!is.null(res)) cur_uid(NULL)
    })
    output$csv <- downloadHandler(
      filename = function() {
        x <- isolate(cc())
        paste0("lcqc-trend-", gsub("[^A-Za-z0-9_.-]", "_", x$product$part_number %||% "product"), "-", x$metric %||% "",
               "-", format(Sys.Date()), ".csv")
      },
      content = function(file) db_write_csv(db_trend_csv(isolate(cc())), file))
    # the PDF report: every chart of the list with its own settings (the shown chart as shown) and the page's dates
    output$pdf <- downloadHandler(
      filename = function() {
        x <- isolate(cc())
        paste0("lcqc-trend-report-", gsub("[^A-Za-z0-9_.-]", "_", x$product$part_number %||% "product"), "-",
               format(Sys.Date()), ".pdf")
      },
      content = function(file) {
        isolate({
          pid <- prod()
          cu <- cur_uid()
          s <- settings()
          ccs <- lapply(charts(), function(ch) {
            sc <- if (identical(ch$uid, cu)) s else list(chart = ch$chart, x = ch$x, rules = ch$rules,
                                                         include_failed = ch$include_failed, from = s$from, to = s$to)
            make_cc(ch, sc, pid)$cc
          })
          ccs <- Filter(Negate(is.null), ccs)
          res <- tryCatch(lcqc::lcqc_trend_report(ccs, file, lang = lang()), error = function(e) e)
          if (inherits(res, "error")) db_alert(session, tr("PDF report"), conditionMessage(res), "error")
        })
      })

    # ---- Propose specification limits (LCQC 1.4.0): limits from the data -> a draft method version ----
    pl <- reactiveValues(cc = NULL, draft = NULL, prop = NULL)
    pl_basis <- function(p) {
      paste0(if (identical(p$type, "range")) "observed range" else "natural process limits (centre +/- 3 sigma within)",
             ", ", p$n, " columns", if (isTRUE(p$provisional)) ", provisional")
    }
    pl_why <- function(e, x) {
      if (identical(e$reason, "too_few")) sprintf(tr("Limits need at least %d points (the chart has %d)."), 8L, as.integer(e$n %||% 0L))
      else if (identical(e$reason, "lots")) tr("Specification limits are proposed from a chart of the columns, not of the lot means.")
      else conditionMessage(e)
    }
    observeEvent(input$propose, {
      if (refuse_readonly()) return()
      title <- tr("Propose specification limits")
      x <- tryCatch(isolate(cc()), error = function(e) NULL)
      if (is.null(x) || is.null(x$spec_target)) {
        return(db_alert(session, title, tr("The chart matches no specification of the product's approved method version."), "info"))
      }
      p <- tryCatch(lcqc::lcqc_spc_propose_limits(x), error = function(e) e)
      if (inherits(p, "error")) return(db_alert(session, title, pl_why(p, x), "info"))
      tg <- x$spec_target
      L <- isolate(lang())
      vr <- db_call(lcqc::lcqc_db_get, "method_version", id = tg$version_id, session = session, alert = FALSE)
      vs <- if (!is.null(vr$method_id)) db_call(lcqc::lcqc_db_list, "method_version", filters = list(method_id = vr$method_id),
                                               include_inactive = TRUE, session = session, alert = FALSE)
      dr <- if (NROW(vs)) vs[vs$status %in% "draft", , drop = FALSE] else NULL
      pl$cc <- x
      pl$prop <- p
      pl$draft <- if (NROW(dr)) dr[order(-dr$version_no), , drop = FALSE][1, , drop = FALSE] else NULL
      cur_txt <- db_trend_spec_text(tg, L)
      step <- 10^(-p$decimals)
      db_modal(session, modalDialog(
        title = title, size = "l", easyClose = FALSE,
        div(class = "lcqc-db-kv",
            tags$span(tr("Specification")), tags$span(db_trend_chart_label(isolate(cur()), isolate(peaks()), L)),
            tags$span(tr("Method version")), tags$span(tg$version_label %||% ""),
            tags$span(tr("Limits now")), tags$span(if (is.na(cur_txt)) tr("none (information only)") else
              paste0(cur_txt, " (", db_lbl(L, "spec_severity", tg$severity), ")"))),
        radioButtons(ns("pl_type"), tr("Limits from"), inline = FALSE, selected = "natural",
                     choices = stats::setNames(c("natural", "range"),
                                               c(tr("Natural process limits: centre \u00b1 3 sigma (within) of the chart"),
                                                 tr("Observed range: the smallest and the largest value")))),
        radioButtons(ns("pl_sides"), tr("Sides"), inline = TRUE, selected = "both",
                     choices = stats::setNames(c("both", "lower", "upper"),
                                               c(tr("Lower and upper"), tr("Lower limit only"), tr("Upper limit only")))),
        fluidRow(column(6, numericInput(ns("pl_lower"), tr("Lower limit"), value = p$lower, step = step, width = "100%")),
                 column(6, numericInput(ns("pl_upper"), tr("Upper limit"), value = p$upper, step = step, width = "100%"))),
        uiOutput(ns("pl_note")),
        radioButtons(ns("pl_sev"), tr("Use"), inline = FALSE, selected = "release",
                     choices = stats::setNames(c("release", "info"),
                                               c(tr("Release: the limits decide pass or fail"),
                                                 tr("Information: printed and trended only")))),
        checkboxInput(ns("pl_cert"), tr("On certificate"), value = TRUE),
        db_reason_ui(ns, "pl_reason", "Reason", tr = tr),
        tags$p(class = "lcqc-db-muted", style = "font-size: 12px;",
               tr("Natural process limits describe what the process gives, not what the use of the column needs: check them before you use them for release. The draft version is approved in Products & methods.")),
        if (!is.null(pl$draft)) tags$p(class = "lcqc-db-warn", icon("triangle-exclamation"), " ",
                                       sprintf(tr("The method has a draft version (v%s): the limits are written into it."),
                                               pl$draft$version_no)),
        footer = tagList(modalButton(tr("Cancel")),
                         db_write_button(ns("pl_ok"), if (is.null(pl$draft)) tr("Create draft version") else
                           sprintf(tr("Write into draft v%s"), pl$draft$version_no), "code-branch", session, tr,
                           class = "btn-primary"))), "trend_propose")
    })
    observeEvent(list(input$pl_type, input$pl_sides), {
      x <- pl$cc
      req(!is.null(x), !is.null(input$pl_type), !is.null(input$pl_sides))
      p <- tryCatch(lcqc::lcqc_spc_propose_limits(x, type = input$pl_type, sides = input$pl_sides), error = function(e) e)
      if (inherits(p, "error")) {
        pl$prop <- NULL
        return()
      }
      pl$prop <- p
      # (an empty box for the side not asked)
      updateNumericInput(session, "pl_lower", value = if (is.na(p$lower)) "" else p$lower)
      updateNumericInput(session, "pl_upper", value = if (is.na(p$upper)) "" else p$upper)
    }, ignoreInit = TRUE)
    output$pl_note <- renderUI({
      p <- pl$prop
      if (is.null(p)) return(tags$p(class = "lcqc-db-warn", pl_why(list(reason = "too_few", n = 0L), NULL)))
      L <- lang()
      f <- function(v) .db_trend_num(v, L)
      tags$p(class = "lcqc-db-muted", style = "font-size: 12px;",
             sprintf(tr("From %d points: centre %s, sigma within %s; rounded to %d decimals."), as.integer(p$n), f(p$center),
                     f(p$sigma), as.integer(p$decimals)),
             if (isTRUE(p$provisional)) tags$span(class = "lcqc-db-warn", " ", st("provisional")),
             if ("no_variation" %in% p$notes) tags$span(class = "lcqc-db-warn", " ", st("no_variation")))
    })
    observeEvent(input$pl_ok, {
      x <- pl$cc
      p <- pl$prop
      if (is.null(x) || is.null(p)) return()
      num <- function(v) { v <- suppressWarnings(as.numeric(v)); if (!length(v)) NA_real_ else v[1] }
      sides <- input$pl_sides %||% "both"
      lo <- if (identical(sides, "upper")) NA_real_ else num(input$pl_lower)
      hi <- if (identical(sides, "lower")) NA_real_ else num(input$pl_upper)
      sev <- if (identical(input$pl_sev, "info")) "info" else "release"
      dr <- pl$draft
      # (into an open draft: the draft's own decimals stay - it may have changed them; the limits are rounded to the
      # approved version's decimals, which an inclusive limit takes safely)
      db_call(lcqc::lcqc_db_method_spec_limits, x$spec_target$spec_uid, lower = lo, upper = hi,
              decimals = if (is.null(dr)) p$decimals,
              severity = sev, on_certificate = isTRUE(input$pl_cert), reason = input$pl_reason, basis = pl_basis(p),
              into_draft = !is.null(dr), write = TRUE, session = session, success = function(res) {
                db_modal_close(session)
                pl$cc <- NULL
                notify(sprintf(tr("Draft version v%s of %s has the new limits: approve it in Products & methods."),
                               res$version_no, res$method_name))
              })
    })

    # ---- navigation: Products (Trends), Lots (In product trend), Analyses (Open as control chart) ----
    observeEvent(ud$lcqc_db_nav(), {
      nav <- ud$lcqc_db_nav()
      if (!identical(nav$page, "trends")) return()
      rq <- ud$lcqc_db_trend_open
      ud$lcqc_db_trend_open <- NULL
      pid <- suppressWarnings(as.numeric(nav$id %||% rq$product))[1]
      if (!length(pid) || is.na(pid)) return()
      set_product(pid)
      updateSelectizeInput(session, "product", selected = as.character(pid))
      if (!is.null(rq$lot)) hl_lot(as.numeric(rq$lot))
      if (!.db_trend_blank(rq$metric)) add_drafts(list(db_trend_new_chart(rq$metric, rq$peak_lineage, rq$peak2_lineage)))
    }, ignoreInit = TRUE)
    invisible(NULL)
  })
}
