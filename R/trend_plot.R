#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#THE CONTROL CHART PLOT (Phase 6 part 1, design/phase6_trending_exports_testmixes_spec.md 2.4-2.5): a ggplot of the
#individuals chart over the moving-range chart (one plot, two facets), lots as alternating bands, method version
#changes as vertical lines, out-of-control points orange and out-of-specification points red (marked separately),
#provisional limits dashed. At most 5000 points are drawn (the last ones, with a note).
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.lcqc_cc_colours <- c(ok = "#2F3B4C", excluded = "#8C96A3", ooc = "#E07B00", oos = "#B00020")

#Axis labels in the number format of the language (decimal comma in Russian and Turkish).
.lcqc_cc_axis_labels <- function(lang) {
  function(b) {
    s <- format(b, trim = TRUE, scientific = FALSE, drop0trailing = TRUE)
    s[is.na(b)] <- ""
    if (lang %in% c("ru", "tr")) s <- sub(".", ",", s, fixed = TRUE)
    s
  }
}

#Decimals to print values of a chart: the specification's, else about four significant digits.
.lcqc_cc_decimals <- function(cc) {
  d <- suppressWarnings(as.integer(cc$spec$decimals))
  if (length(d) && !is.na(d)) return(d)
  v <- cc$points$value[is.finite(cc$points$value)]
  if (!length(v)) return(2L)
  m <- stats::median(abs(v))
  if (!is.finite(m) || m == 0) return(2L)
  as.integer(min(6, max(0, 3 - floor(log10(m)))))
}

#The title of a chart in a language: "<metric label>, <peak names>".
.lcqc_cc_title <- function(cc, lang) {
  ml <- lcqc_labels(lang, "metric")
  m <- if (cc$metric %in% names(ml)) ml[[cc$metric]] else cc$metric
  pk <- cc$peak_label[[lang]] %||% cc$peak_label$en
  if (is.null(pk) || !nzchar(pk)) m else paste0(m, ", ", pk)
}

#' @title Plot a control chart
#'
#' @description Draws a control chart of \code{\link{lcqc_db_control_chart}}: the individuals chart (or the lot means
#' chart) over the moving-range chart, with the centre line, control limits (dashed while provisional), the
#' specification limits, lots as alternating bands and method version changes as vertical lines. Points out of
#' control (a run rule) are orange, points out of specification red, points excluded from the baseline grey.
#'
#' @param cc A control chart (\code{\link{lcqc_db_control_chart}}).
#' @param lang \code{"en"}, \code{"ru"} or \code{"tr"}: the words and the number format of the axes.
#' @param max_points At most this many points are drawn (the last ones; default 5000), with a note.
#'
#' @return A \code{ggplot} object.
#'
#' @seealso \code{\link{lcqc_trend_report}}
#' @export
#'
#' @examples
#' \dontrun{
#' cc <- lcqc_db_control_chart(db, "P-150", "Tf", list(by = "named", lineage = "3f2a..."))
#' print(lcqc_control_chart_plot(cc, lang = "ru"))
#' }
lcqc_control_chart_plot <- function(cc, lang = "en", max_points = 5000L) {
  if (!inherits(cc, "lcqc_control_chart")) stop("'cc' must be a control chart (lcqc_db_control_chart()).", call. = FALSE)
  lang <- sub("[+].*$", "", tolower(as.character(lang)[1]))
  if (!lang %in% c("en", "ru", "tr")) stop("'lang' must be \"en\", \"ru\" or \"tr\".", call. = FALSE)
  lab <- lcqc_labels(lang, "spc_stat")
  p <- cc$points
  n <- nrow(p)
  capped <- n > max_points
  if (capped) p <- p[(n - max_points + 1L):n, , drop = FALSE]
  lim <- cc$limits
  pan <- c(if (cc$chart == "lots") lab[["lot_chart"]] else lab[["i_chart"]], lab[["mr_chart"]])
  status <- ifelse(p$oos, "oos", ifelse(p$ooc, "ooc", ifelse(p$excluded, "excluded", "ok")))
  d <- rbind(data.frame(panel = pan[1], i = p$i, y = p$value, status = status, stringsAsFactors = FALSE),
             data.frame(panel = pan[2], i = p$i, y = p$mr, status = ifelse(p$mr_out, "ooc", "ok"),
                        stringsAsFactors = FALSE))
  d$panel <- factor(d$panel, levels = pan)
  d <- d[is.finite(d$y), , drop = FALSE]
  #horizontal lines: centre, control limits, specification limits; MR-bar and the MR upper limit
  hl <- data.frame(panel = character(), y = numeric(), kind = character(), stringsAsFactors = FALSE)
  add <- function(panel, y, kind) if (length(y) && is.finite(y)) hl[nrow(hl) + 1L, ] <<- list(panel, y, kind)
  if (isTRUE(lim$shown)) {
    add(pan[1], lim$center, "center")
    add(pan[1], lim$ucl, "limit")
    add(pan[1], lim$lcl, "limit")
    add(pan[2], lim$mr_bar, "center")
    add(pan[2], lim$mr_ucl, "limit")
  }
  if (cc$chart == "columns") {
    add(pan[1], cc$spec$lower, "spec")
    add(pan[1], cc$spec$upper, "spec")
  }
  hl$panel <- factor(hl$panel, levels = pan)
  lt_limit <- if (isTRUE(lim$provisional)) "dashed" else "solid"
  g <- ggplot2::ggplot(d, ggplot2::aes(x = .data$i, y = .data$y))
  #lots as alternating bands (columns chart)
  if (cc$chart == "columns" && nrow(p) && "lot_number" %in% names(p)) {
    key <- ifelse(is.na(p$lot_number), "", p$lot_number)
    r <- rle(key)
    ends <- cumsum(r$lengths)
    starts <- ends - r$lengths + 1L
    bands <- data.frame(xmin = p$i[starts] - 0.5, xmax = p$i[ends] + 0.5, alt = seq_along(starts) %% 2L == 0L)
    bands <- bands[bands$alt, , drop = FALSE]
    if (nrow(bands)) {
      g <- g + ggplot2::geom_rect(data = bands, ggplot2::aes(xmin = .data$xmin, xmax = .data$xmax), ymin = -Inf,
                                  ymax = Inf, inherit.aes = FALSE, fill = "#EEF1F5", colour = NA)
    }
  }
  vc <- cc$version_changes
  vc <- vc[vc <= n & vc > n - nrow(p)]
  if (length(vc)) {
    g <- g + ggplot2::geom_vline(xintercept = cc$points$i[vc] - 0.5, colour = "#6A4C93", linetype = "dotdash",
                                 linewidth = 0.4)
  }
  if (nrow(hl)) {
    for (k in c("center", "limit", "spec")) {
      h <- hl[hl$kind == k, , drop = FALSE]
      if (!nrow(h)) next
      g <- g + ggplot2::geom_hline(data = h, ggplot2::aes(yintercept = .data$y),
                                   colour = switch(k, center = "#2E7D32", limit = "#4A6A8A", spec = "#B00020"),
                                   linetype = switch(k, center = "solid", limit = lt_limit, spec = "dotted"),
                                   linewidth = if (k == "spec") 0.6 else 0.45)
    }
  }
  cnt <- table(d$panel)
  dl <- d[d$panel %in% names(cnt)[cnt >= 2L], , drop = FALSE]
  if (nrow(dl)) g <- g + ggplot2::geom_line(data = dl, colour = "#9AA5B1", linewidth = 0.35, na.rm = TRUE)
  g <- g +
    ggplot2::geom_point(ggplot2::aes(colour = .data$status, shape = .data$status), size = 1.8, na.rm = TRUE) +
    ggplot2::scale_colour_manual(values = .lcqc_cc_colours, guide = "none") +
    ggplot2::scale_shape_manual(values = c(ok = 16, excluded = 1, ooc = 17, oos = 15), guide = "none") +
    ggplot2::scale_y_continuous(labels = .lcqc_cc_axis_labels(lang)) +
    ggplot2::scale_x_continuous(breaks = function(l) { b <- pretty(l); b[b == round(b) & b >= 1] },
                                labels = .lcqc_cc_axis_labels(lang)) +
    ggplot2::facet_grid(panel ~ ., scales = "free_y") +
    ggplot2::theme_bw(base_size = 10) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank(), strip.background = ggplot2::element_rect(fill = "#F4F6F8"))
  state <- if (isTRUE(lim$frozen)) lab[["frozen"]] else lab[["trial"]]
  if (isTRUE(lim$provisional)) state <- paste0(state, "; ", lab[["provisional"]])
  if (!isTRUE(lim$shown)) state <- lab[["no_limits"]]
  notes <- intersect(cc$notes, c("baseline_changed", "no_variation", "spec_rule"))
  cap <- c(if (capped) gsub("{n}", format(max_points, scientific = FALSE), lab[["plot_capped"]], fixed = TRUE),
           unname(lab[notes]))
  g + ggplot2::labs(title = .lcqc_cc_title(cc, lang),
                    subtitle = paste0(cc$product$part_number, " \u2014 ", state),
                    x = lab[["point"]], y = NULL, caption = if (length(cap)) paste(cap, collapse = "\n"))
}
