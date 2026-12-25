#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#THE TREND REPORT (Phase 6 part 1, design/phase6_trending_exports_testmixes_spec.md 2.4): a PDF in English, Russian or
#Turkish with, per control chart, the plot (lcqc_control_chart_plot()), the control limits, the specification limits,
#the capability, the lot table with variance components and the points with run-rule signals or out of
#specification. Drawn with grid on the cairo PDF device and the "sans" family, as the certificates (R/cert_pdf.R): the
#pdf() device's Type 1 fonts have no Cyrillic and no Turkish letters. Numbers in the format of the language (decimal
#comma in Russian and Turkish).
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#A page writer on the open device: A4 portrait, margins in inches, a cursor from the top. Returns an environment
#with text(), table(), plot(), space() and newpage().
.lcqc_tr_writer <- function(W = 8.27, H = 11.69, margin = 0.6) {
  st <- new.env()
  st$y <- H - margin
  st$fresh <- TRUE
  bottom <- margin
  inner <- W - 2 * margin
  gp <- function(size, face = "plain", col = "black") grid::gpar(fontsize = size, fontface = face, fontfamily = "sans", col = col)
  lh <- function(size) size / 72 * 1.35
  st$newpage <- function() {
    if (!st$fresh) grid::grid.newpage()
    st$y <- H - margin
    st$fresh <- TRUE
  }
  need <- function(h) if (st$y - h < bottom && !st$fresh) st$newpage()
  st$text <- function(s, size = 9, face = "plain", col = "black") {
    for (line in s) {
      need(lh(size))
      grid::grid.text(line, x = grid::unit(margin, "inches"), y = grid::unit(st$y, "inches"), just = c("left", "top"),
                      gp = gp(size, face, col))
      st$y <- st$y - lh(size)
      st$fresh <- FALSE
    }
  }
  st$space <- function(h = 0.12) st$y <- st$y - h
  st$plot <- function(g, h = 5.4) {
    need(h)
    print(g, vp = grid::viewport(x = grid::unit(margin, "inches"), y = grid::unit(st$y, "inches"),
                                 width = grid::unit(inner, "inches"), height = grid::unit(h, "inches"),
                                 just = c("left", "top")))
    st$y <- st$y - h
    st$fresh <- FALSE
  }
  #a table: header (character), rows (character matrix), widths (relative), align ("l"/"r" per column)
  st$table <- function(header, rows, widths, align = NULL, size = 8) {
    rows <- as.matrix(rows)
    if (!nrow(rows)) return(invisible(NULL))
    w <- widths / sum(widths) * inner
    x0 <- margin + c(0, cumsum(w)[-length(w)])
    align <- align %||% rep("l", length(w))
    h <- lh(size)
    tw <- function(s, g) grid::convertWidth(grid::grobWidth(grid::textGrob(s, gp = g)), "inches", valueOnly = TRUE)
    row <- function(cells, face) {
      for (j in seq_along(cells)) {
        r <- align[j] == "r"
        s <- cells[j] %|na|% ""
        #a cell that does not fit: the font shrinks down to 5.5 pt, then the text is cut
        fs <- size
        room <- w[j] - 0.06
        while (fs > 5.5 && tw(s, gp(fs, face)) > room) fs <- fs - 0.5
        while (nchar(s) > 2L && tw(s, gp(fs, face)) > room) s <- paste0(substr(s, 1L, nchar(s) - 2L), "\u2026")
        grid::grid.text(s, x = grid::unit(x0[j] + if (r) w[j] - 0.04 else 0, "inches"),
                        y = grid::unit(st$y, "inches"), just = c(if (r) "right" else "left", "top"), gp = gp(fs, face))
      }
      st$y <- st$y - h
      st$fresh <- FALSE
    }
    rule <- function() grid::grid.lines(x = grid::unit(c(margin, margin + inner), "inches"),
                                        y = grid::unit(rep(st$y + 0.03, 2), "inches"),
                                        gp = grid::gpar(col = "#9AA5B1", lwd = 0.5))
    need(2 * h)
    row(header, "bold")
    rule()
    for (i in seq_len(nrow(rows))) {
      if (st$y - h < bottom) {
        st$newpage()
        row(header, "bold")
        rule()
      }
      row(rows[i, ], "plain")
    }
  }
  st
}

#One chart of the report.
.lcqc_tr_chart <- function(wr, cc, lang) {
  lab <- lcqc_labels(lang, "spc_stat")
  rl <- lcqc_labels(lang, "spc_rule")
  dash <- "\u2014"
  dec <- .lcqc_cc_decimals(cc)
  f <- function(x, d = dec) {
    x <- suppressWarnings(as.numeric(x))
    if (!length(x) || is.na(x[1]) || !is.finite(x[1])) dash else .lcqc_format_number(x[1], d, lang)
  }
  fv <- function(x, d = dec) vapply(x, f, "", d = d)
  nz <- function(v) ifelse(is.na(v), dash, as.character(v))
  pr <- cc$product
  wr$text(paste0(lab[["report_title"]], ": ", pr$part_number, if (!is.na(.lcqc_txt1(pr$name))) paste0(" \u2014 ", pr$name)),
          size = 14, face = "bold")
  wr$text(.lcqc_cc_title(cc, lang), size = 11, face = "bold")
  tt <- c(cc$points$tested_at, cc$points$first_tested_at, cc$points$last_tested_at)
  tt <- tt[!is.na(tt)]
  per <- c(cc$from %|na|% (if (length(tt)) substr(min(tt), 1, 10) else NA), cc$to %|na|% (if (length(tt)) substr(max(tt), 1, 10) else NA))
  #dates as the certificates print them: ISO in English, DD.MM.YYYY in Russian and Turkish
  day <- function(d) {
    if (is.na(d)) return("")
    if (lang %in% c("ru", "tr")) paste(substr(d, 9, 10), substr(d, 6, 7), substr(d, 1, 4), sep = ".") else d
  }
  info <- c(paste0(lab[["control_chart"]], ": ", if (cc$chart == "lots") lab[["per_lot"]] else lab[["per_column"]]),
            if (!all(is.na(per))) paste0(lab[["period"]], ": ", day(per[1]), " \u2013 ", day(per[2])),
            if (!is.na(cc$spec$version_label)) paste0(lab[["method_version"]], ": ", cc$spec$version_label),
            paste0(lab[["rules"]], ": ", paste(cc$rules, collapse = ", ")),
            paste0(lab[["generated"]], ": ", day(format(Sys.time(), "%Y-%m-%d", tz = "UTC")), " ",
                   format(Sys.time(), "%H:%M UTC", tz = "UTC")))
  wr$text(info, size = 9)
  wr$space()
  wr$plot(lcqc_control_chart_plot(cc, lang = lang) + ggplot2::labs(title = NULL))
  wr$space()
  #limits
  lim <- cc$limits
  #(provisional and too few points are listed with the notes below)
  state <- if (isTRUE(lim$frozen)) lab[["frozen"]] else lab[["trial"]]
  ls <- cc$limits_set
  rows <- rbind(c(lab[["limits"]], state),
                c(lab[["center"]], f(lim$center)), c(lab[["ucl"]], f(lim$ucl)), c(lab[["lcl"]], f(lim$lcl)),
                c(lab[["sigma_within"]], f(lim$sigma, dec + 1L)), c(lab[["mr_bar"]], f(lim$mr_bar, dec + 1L)),
                c(lab[["mr_ucl"]], f(lim$mr_ucl, dec + 1L)), c(lab[["baseline"]], as.character(lim$n)),
                if (!is.null(ls) && !is.na(.lcqc_txt1(ls$set_by))) {
                  c(lab[["limits_set"]], paste0(ls$set_by, ", ", .lcqc_txt1(ls$set_at) %|na|% ""))
                },
                if (!is.null(ls) && !is.na(.lcqc_txt1(ls$reason))) c(lab[["reason"]], ls$reason),
                c(lab[["lsl"]], f(cc$spec$lower)), c(lab[["usl"]], f(cc$spec$upper)))
  wr$table(c(lab[["control_chart"]], ""), rows, c(1.4, 1), c("l", "l"))
  wr$space()
  #capability
  cap <- cc$capability
  if (!is.null(cap)) {
    ci <- if (is.na(cap$cpk_lower)) dash else paste0(f(cap$cpk_lower, 2L), " \u2013 ", f(cap$cpk_upper, 2L))
    rows <- rbind(c(lab[["n"]], as.character(cap$n)), c(lab[["mean"]], f(cap$mean)), c(lab[["sd"]], f(cap$sd, dec + 1L)),
                  c(lab[["sigma_within"]], f(cap$sigma_within, dec + 1L)), c(lab[["cp"]], f(cap$cp, 2L)),
                  c(lab[["cpk"]], f(cap$cpk, 2L)), c(paste0(lab[["cpk_ci"]], " (", f(100 * cap$conf, 0L), " %)"), ci),
                  c(lab[["pp"]], f(cap$pp, 2L)), c(lab[["ppk"]], f(cap$ppk, 2L)),
                  c(lab[["observed_oos"]], paste0(cap$n_oos, " (", f(cap$pct_oos, 1L), " %)")),
                  c(lab[["expected_ppm"]], f(cap$ppm, 0L)), c(lab[["shapiro_p"]], f(cap$shapiro_p, 3L)))
    wr$table(c(lab[["capability"]], ""), rows, c(1.4, 1), c("l", "l"))
  }
  nt <- intersect(cc$notes, names(lab))
  if (length(nt)) wr$text(paste0("\u2022 ", unname(lab[nt])), size = 8, col = "#8B0000")
  wr$space()
  #lots
  lt <- cc$lots
  if (nrow(lt)) {
    wr$text(lab[["lot_table"]], size = 10, face = "bold")
    rows <- cbind(nz(lt$lot_number), lt$n_columns, lt$n, fv(lt$mean), fv(lt$sd, dec + 1L), fv(lt$rsd, 2L),
                  fv(lt$min), fv(lt$max), lt$n_failed)
    wr$table(c(lab[["lot"]], lab[["n_columns"]], lab[["n"]], lab[["mean"]], lab[["sd"]], lab[["rsd"]], lab[["min"]],
               lab[["max"]], lab[["n_failed"]]), rows, c(1.7, 1, 0.6, 1.1, 1.1, 1, 1.1, 1.1, 2),
             c("l", rep("r", 8)))
    vc <- cc$variance
    if (!is.null(vc) && !is.na(vc$sd_within)) {
      wr$text(paste0(lab[["sd_within"]], ": ", f(vc$sd_within, dec + 1L), "; ", lab[["sd_between"]], ": ",
                     f(vc$sd_between, dec + 1L)), size = 8)
    }
    wr$space()
  }
  #points with signals
  p <- cc$points
  hit <- p[p$ooc | p$oos, , drop = FALSE]
  wr$text(lab[["rule_hits"]], size = 10, face = "bold")
  if (nrow(hit)) {
    id <- if (cc$chart == "lots") hit$lot_number else hit$serial
    rows <- cbind(hit$i, nz(id), if (cc$chart == "lots") rep("", nrow(hit)) else nz(hit$lot_number),
                  fv(hit$value), hit$rules, ifelse(hit$oos, lab[["out_of_spec"]], ""))
    wr$table(c(lab[["point"]], if (cc$chart == "lots") lab[["lot"]] else lab[["serial"]],
               if (cc$chart == "lots") "" else lab[["lot"]], lab[["value"]], lab[["rule_no"]], lab[["out_of_spec"]]),
             rows, c(0.7, 1.6, 1.4, 1.1, 1.2, 1.6), c("r", "l", "l", "r", "l", "l"))
  } else wr$text(lab[["none"]], size = 8)
  wr$space(0.06)
  wr$text(paste0(cc$rules, ": ", unname(rl[as.character(cc$rules)])), size = 7.5, col = "#4A6A8A")
}

#' @title Trend report (PDF)
#'
#' @description Writes control charts of \code{\link{lcqc_db_control_chart}} to a PDF report in English, Russian or
#' Turkish: per chart the plot (\code{\link{lcqc_control_chart_plot}}), the control and specification limits, the
#' capability, the lot table with the variance components, and the points with run-rule signals or out of
#' specification.
#'
#' @param charts A control chart, or a list of them.
#' @param file The PDF file to write.
#' @param lang \code{"en"}, \code{"ru"} or \code{"tr"} (numbers with a decimal comma in Russian and Turkish).
#'
#' @return \code{file}, invisibly. Without R's cairo graphics the report is refused (class
#' \code{lcqc_trend_report}, code \code{"render_failed"}): the plain PDF device would lose Cyrillic and Turkish
#' letters.
#'
#' @seealso \code{\link{lcqc_db_control_chart}}
#' @export
#'
#' @examples
#' \dontrun{
#' cc <- lcqc_db_control_chart(db, "P-150", "Tf", list(by = "named", lineage = "3f2a..."))
#' lcqc_trend_report(cc, "trend_P-150.pdf", lang = "tr")
#' }
lcqc_trend_report <- function(charts, file, lang = c("en", "ru", "tr")) {
  lang <- match.arg(lang)
  if (inherits(charts, "lcqc_control_chart")) charts <- list(charts)
  if (!length(charts) || !all(vapply(charts, inherits, TRUE, "lcqc_control_chart"))) {
    stop("'charts' must be a control chart (lcqc_db_control_chart()) or a list of them.", call. = FALSE)
  }
  if (missing(file) || !is.character(file) || length(file) != 1L || !nzchar(file)) stop("'file' must be a file path.", call. = FALSE)
  n_dev <- length(grDevices::dev.list())
  if (.cert_cairo_ok()) {
    tryCatch(grDevices::cairo_pdf(filename = file, width = 8.27, height = 11.69, onefile = TRUE),
             error = function(e) NULL, warning = function(w) NULL)
  }
  if (length(grDevices::dev.list()) == n_dev) {
    .lcqc_abort("lcqc_trend_report", "The trend report could not be drawn: R's cairo graphics are not available on this computer.",
                code = "render_failed")
  }
  dev <- grDevices::dev.cur()
  on.exit(if (dev %in% grDevices::dev.list()) grDevices::dev.off(dev), add = TRUE)
  wr <- .lcqc_tr_writer()
  for (k in seq_along(charts)) {
    if (k > 1L) wr$newpage()
    .lcqc_tr_chart(wr, charts[[k]], lang)
  }
  grDevices::dev.off(dev)
  invisible(file)
}
