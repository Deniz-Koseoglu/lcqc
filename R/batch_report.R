#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#BATCH REPORT (design/phase3_certificates_spec.md 4.4, 4.5, 7.1; WP3): the PDF summary of a batch, from a batch run
#and not yet saved (lcqc_batch_run(), a review copy) or from a saved batch (lcqc_db_batch(), the copy filed with the
#batch as a document of kind 'batch_report'). A4, drawn with grid on the cairo PDF device like the column report
#(R/report_pdf.R) and the trace report (R/db_trace.R), in English, Russian or Turkish with the number format of the
#language. Placeholders only: no logo, no company block (each manufacturer's branding belongs to its certificate
#templates, WP4).
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#A label with its parameters in braces filled in ("Page {page} of {total}")
.lcqc_fill <- function(txt, ...) {
  p <- list(...)
  for (k in names(p)) txt <- gsub(paste0("{", k, "}"), as.character(p[[k]]), txt, fixed = TRUE)
  txt
}

#A stored UTC time as printed: "2026-12-24 10:02 UTC"
.lcqc_brep_time <- function(x) {
  x <- .lcqc_txt1(x)
  if (is.na(x)) return(NA_character_)
  paste(sub("T", " ", substr(x, 1, 16)), "UTC")
}

#A flag as printed: its label, with the peak or step after a colon ("Missing: uracil")
.lcqc_brep_flag <- function(f, lab) {
  base <- sub(":.*$", "", f)
  sfx <- ifelse(grepl(":", f, fixed = TRUE), sub("^[^:]*:", "", f), "")
  l <- unname(lab[base])
  l[is.na(l)] <- base[is.na(l)]
  ifelse(nzchar(sfx), paste0(l, ": ", sfx), l)
}

#The release specifications of a report: spec_id, the heading lines (metric and peaks; the limit), decimals
.lcqc_brep_specs <- function(specs, peak_name, lang) {
  if (is.null(specs) || !nrow(specs)) return(NULL)
  rel <- specs[is.na(specs$severity) | specs$severity == "release", , drop = FALSE]
  if (!nrow(rel)) return(NULL)
  ml <- lcqc_labels(lang, "metric")
  h1 <- vapply(seq_len(nrow(rel)), function(k) {
    s <- rel[k, , drop = FALSE]
    m <- ml[s$metric]
    if (is.na(m)) m <- s$metric
    pk <- c(peak_name(s, 1L), peak_name(s, 2L))
    pk <- pk[!is.na(pk)]
    paste(c(m, if (length(pk)) paste(pk, collapse = "/")), collapse = " ")
  }, character(1))
  lim <- vapply(seq_len(nrow(rel)), function(k) {
    x <- tryCatch(lcqc_spec_format(rel[k, , drop = FALSE], lang = lang), error = function(e) NA_character_)
    if (is.na(x)) "" else x
  }, character(1))
  data.frame(spec_id = rel$spec_id, head = h1, limit = lim, decimals = suppressWarnings(as.integer(rel$decimals)),
             stringsAsFactors = FALSE)
}

#The cells of one column's specification results: printed values in the language and pass (1/0/NA)
.lcqc_brep_values <- function(res, sp, lang) {
  val <- rep("", nrow(sp))
  pass <- rep(NA_integer_, nrow(sp))
  if (!is.data.frame(res) || !nrow(res)) return(list(val = val, pass = pass))
  for (k in seq_len(nrow(sp))) {
    h <- match(sp$spec_id[k], res$spec_id)
    if (is.na(h)) next
    v <- suppressWarnings(as.numeric(res$value[h]))
    p <- .lcqc_format_number(v, sp$decimals[k], lang)
    if (is.na(p)) p <- .lcqc_txt1(res$value_printed[h]) %|na|% ""
    val[k] <- p
    pass[k] <- suppressWarnings(as.integer(res$pass[h]))
  }
  list(val = val, pass = pass)
}

#The report data of a batch that is not saved (lcqc_batch): list(head, specs, units, files, flags)
.lcqc_brep_mem <- function(batch, lang) {
  lab <- lcqc_labels(lang, c("batch_report", "batch_item_state", "batch_item_role", "batch_run_status", "flag"))
  pl <- batch$plan
  it <- batch$items
  m <- .lcqc_run_method(batch$method)
  pk <- m$peaks
  pname <- function(s, k) {
    id <- if (k == 1L) s$peak_id else if ("peak2_id" %in% names(s)) s$peak2_id else NA
    if (is.null(id) || is.na(id) || is.null(pk)) NA_character_ else pk$name[match(id, pk$peak_id)]
  }
  sp <- .lcqc_brep_specs(m$specs, pname, lang)
  sm <- lcqc_batch_summary(batch, lang)
  units <- lapply(seq_len(nrow(sm)), function(u) {
    seqs <- as.integer(strsplit(sm$rows[u], ", ", fixed = TRUE)[[1]])
    g <- if (!is.na(sm$group[u])) batch$groups[[as.character(sm$group[u])]] else NULL
    res <- if (!is.null(g)) g$spec else batch$runs[[as.character(seqs[1])]]$spec
    c(list(serial = sm$serial[u], part_number = sm$part_number[u], lot_number = sm$lot_number[u],
           injections = sm$injections[u], analyses = paste(seqs, collapse = ", "), auto_verdict = sm$auto_verdict[u],
           verdict = NA_character_, one_off = FALSE),
      if (!is.null(sp)) .lcqc_brep_values(res, sp, lang) else list(val = character(), pass = integer()))
  })
  st <- c(done = lab$batch_report[["state_done"]], pending = lab$batch_report[["state_pending"]],
          blank = lab$batch_report[["state_blank"]], excluded = lab$batch_item_state[["excluded"]],
          error = lab$batch_item_state[["error"]])
  files <- data.frame(seq = it$seq, file_name = it$file_name, serial = ifelse(is.na(it$serial), "", it$serial),
                      role = unname(lab$batch_item_role[it$role]), state = unname(st[it$state]), analysis = "",
                      reason = ifelse(is.na(it$reason), "", it$reason), stringsAsFactors = FALSE)
  flags <- do.call(rbind, lapply(seq_len(nrow(it)), function(i) {
    f <- as.character(it$flags[[i]])
    ak <- pl$acks[[match(it$seq[i], pl$seq)]]
    keys <- unique(c(f, names(ak)))
    if (!length(keys)) return(NULL)
    data.frame(seq = it$seq[i], serial = .lcqc_txt1(it$serial[i]) %|na|% "", flag = keys,
               ack = vapply(keys, function(k) .lcqc_txt1(ak[[k]]) %|na|% "", ""), stringsAsFactors = FALSE)
  }))
  cnt <- function(v) sum(sm$auto_verdict %in% v)
  head <- list(number = NA_character_, uid = batch$uid,
               status = lab$batch_run_status[batch$status] %|na|% batch$status,
               method = .lcqc_brep_method(batch$method, lang), started = .lcqc_brep_time(batch$started_at),
               analyst = NA_character_, instrument = NA_character_, test_mix = NA_character_,
               lot = paste(unique(stats::na.omit(sm$lot_number)), collapse = ", "),
               product = paste(unique(stats::na.omit(sm$part_number)), collapse = ", "),
               n_files = nrow(it), n_columns = nrow(sm), n_pass = cnt("pass"), n_fail = cnt("fail"),
               n_incomplete = nrow(sm) - cnt("pass") - cnt("fail"),
               n_excluded = sum(it$state == "excluded" & it$role == "test"), saved = FALSE)
  list(head = head, specs = sp, units = units, files = files, flags = flags)
}

#The method of a batch as printed: its name and version (a database definition), else the version uid
.lcqc_brep_method <- function(method, lang) {
  v <- method$version
  if (is.data.frame(v) && nrow(v) && !is.null(v$method_name)) {
    return(.lcqc_fill(lcqc_labels(lang, "batch_report")[["method_version"]], name = v$method_name[1], no = v$version_no[1]))
  }
  .lcqc_txt1(.lcqc_run_method(method)$version_uid) %|na|% "\u2013"
}

#The report data of a saved batch (lcqc_db_batch)
.lcqc_brep_db <- function(x, lang) {
  lab <- lcqc_labels(lang, c("batch_report", "batch_item_state", "batch_item_role", "batch_status"))
  r <- x$run
  it <- x$items
  pname <- function(s, k) .lcqc_txt1(if (k == 1L) s$peak_name else s$peak2_name)
  sp <- .lcqc_brep_specs(x$specs, pname, lang)
  sv <- it[it$state == "saved", , drop = FALSE]
  ukey <- ifelse(is.na(sv$group_id), paste0("a", sv$analysis_id), paste0("g", sv$group_id))
  units <- lapply(unique(ukey), function(k) {
    rows <- sv[ukey == k, , drop = FALSE]
    gid <- .lcqc_num1(rows$group_id[1])
    if (!is.na(gid)) {
      g <- x$groups[x$groups$group_id == gid, , drop = FALSE]
      ev <- g$eval_id
      auto <- g$auto_verdict
      verdict <- g$verdict
      one_off <- identical(g$spec_source, "one_off")
      what <- paste0(g$g_number, " (", paste(rows$a_number, collapse = ", "), ")")
      res <- x$spec_results[x$spec_results$group_id %in% gid, , drop = FALSE]
    } else {
      a <- x$analyses[x$analyses$analysis_id == rows$analysis_id[1], , drop = FALSE]
      ev <- a$eval_id
      auto <- a$auto_verdict
      verdict <- a$verdict
      one_off <- identical(a$spec_source, "one_off")
      what <- rows$a_number[1]
      res <- x$spec_results[x$spec_results$eval_id %in% ev & is.na(x$spec_results$group_id), , drop = FALSE]
    }
    c(list(serial = .lcqc_txt1(rows$serial[1]) %|na|% .lcqc_txt1(rows$serial_text[1]),
           part_number = .lcqc_txt1(rows$part_number[1]), lot_number = .lcqc_txt1(rows$lot_number[1]),
           injections = nrow(rows), analyses = what, auto_verdict = .lcqc_txt1(auto), verdict = .lcqc_txt1(verdict),
           one_off = one_off),
      if (!is.null(sp)) .lcqc_brep_values(res, sp, lang) else list(val = character(), pass = integer()))
  })
  state <- ifelse(it$role == "blank", lab$batch_report[["state_blank"]], unname(lab$batch_item_state[it$state]))
  files <- data.frame(seq = it$seq, file_name = it$file_name,
                      serial = ifelse(is.na(it$serial), ifelse(is.na(it$serial_text), "", it$serial_text), it$serial),
                      role = unname(lab$batch_item_role[it$role]), state = state,
                      analysis = ifelse(is.na(it$a_number), "", it$a_number),
                      reason = ifelse(is.na(it$reason) | it$role == "blank", "", it$reason), stringsAsFactors = FALSE)
  rows <- list()
  for (i in seq_len(nrow(it))) {
    f <- .lcqc_eval_flags_of(it$flags[i])
    ak <- .lcqc_json_read(it$acks[i], simplify = FALSE) %||% list()
    keys <- unique(c(f, names(ak)))
    if (!length(keys)) next
    rows[[length(rows) + 1L]] <- data.frame(seq = it$seq[i], serial = .lcqc_txt1(it$serial[i]) %|na|% "", flag = keys,
                                            ack = vapply(keys, function(k) .lcqc_txt1(ak[[k]]) %|na|% "", ""),
                                            stringsAsFactors = FALSE)
  }
  for (k in seq_len(nrow(x$groups))) {
    g <- x$groups[k, , drop = FALSE]
    f <- .lcqc_eval_flags_of(g$flags)
    ak <- .lcqc_json_read(g$acks, simplify = FALSE) %||% list()
    mem <- unique(unlist(lapply(it$flags[it$group_id %in% g$group_id], .lcqc_eval_flags_of)))
    f <- setdiff(f, mem)
    if (!length(f)) next
    rows[[length(rows) + 1L]] <- data.frame(seq = NA_integer_, serial = paste0(.lcqc_txt1(g$serial) %|na|% "", " (", g$g_number, ")"),
                                            flag = f, ack = vapply(f, function(z) .lcqc_txt1(ak[[z]]) %|na|% "", ""),
                                            stringsAsFactors = FALSE)
  }
  flags <- if (length(rows)) do.call(rbind, rows) else NULL
  head <- list(number = r$number, uid = r$uid, status = lab$batch_status[r$status] %|na|% r$status,
               method = .lcqc_fill(lab$batch_report[["method_version"]], name = r$method_name, no = r$version_no),
               started = .lcqc_brep_time(r$started_at), analyst = .lcqc_txt1(r$analyst), instrument = .lcqc_txt1(r$instrument),
               test_mix = .lcqc_txt1(r$test_mix_lot),
               lot = .lcqc_txt1(r$lot_number) %|na|% paste(unique(stats::na.omit(it$lot_number)), collapse = ", "),
               product = .lcqc_txt1(r$part_number) %|na|% paste(unique(stats::na.omit(it$part_number)), collapse = ", "),
               n_files = r$n_files, n_columns = r$n_columns, n_pass = r$n_pass, n_fail = r$n_fail,
               n_incomplete = r$n_incomplete, n_excluded = r$n_excluded, saved = TRUE)
  list(head = head, specs = sp, units = units, files = files, flags = flags)
}

#Header and footer of a batch report page
.lcqc_brep_frame <- function(page, total, L, head, subtitle) {
  G <- .rpt_geom()
  .rpt_text_fit(L[["title"]], G$x, G$ph - 0.57, G$w, size = 14, family = "sans")
  .rpt_text_fit(subtitle, G$x, G$ph - 0.80, G$w, size = 10, family = "sans")
  .rpt_line(G$x, G$x + G$w, G$head_rule, lwd = 0.6)
  .rpt_line(G$x, G$x + G$w, G$foot_rule, lwd = 0.6)
  gp <- .rpt_gp(8)
  l1 <- paste0(L[["batch"]], " ", head$number %|na|% "", if (!is.na(head$number)) " \u00b7 " else "", head$uid)
  l2 <- .lcqc_fill(L[["generated"]], when = .lcqc_brep_time(lcqc_now_utc()), version = .lcqc_version() %|na|% "")
  y <- G$foot_rule - 0.18
  for (l in c(l1, l2)) {
    grid::grid.text(l, x = grid::unit(G$x, "in"), y = grid::unit(y, "in"), just = c("left", "bottom"), gp = gp)
    y <- y - 0.17
  }
  grid::grid.text(.lcqc_fill(L[["page"]], page = page, total = total), x = grid::unit(G$x + G$w, "in"),
                  y = grid::unit(G$foot_rule - 0.18, "in"), just = c("right", "bottom"), gp = gp)
}

#Column widths of a report table, filling the page width 'width': each column at least as wide as its longest word
#(of its cells, in bold as a failing value is printed, and of its heading) and as its unbreakable heading lines (a
#specification's limit, e.g. "<= 180 bar"), words capped at 1.3 in (a longer word, e.g. a file name, is broken over
#lines); the rest of the width goes to the columns whose whole texts need more (review of WP3: in Russian and Turkish
#headings broke inside words and limits, reasons and file names were cut)
.lcqc_brep_widths <- function(body, head, keep, width, gp, gpb, pad) {
  tw <- function(x, g) if (length(x)) max(vapply(x, .rpt_tw, numeric(1), gp = g)) else 0
  words <- function(x) { w <- unlist(strsplit(x[nzchar(x)], "[[:space:]]+")); w[nzchar(w)] }
  nc <- ncol(body)
  minw <- vapply(seq_len(nc), function(k) {
    max(min(tw(words(body[, k]), gpb), 1.3), min(tw(words(head[[k]]), gpb), 1.3), tw(keep[[k]], gpb)) + 2 * pad
  }, numeric(1))
  full <- vapply(seq_len(nc), function(k) {
    max(min(tw(body[nzchar(body[, k]), k], gpb), 2.6) + 2 * pad, minw[k])
  }, numeric(1))
  if (sum(full) <= width) return(full * width / sum(full))
  if (sum(minw) <= width) return(minw + (full - minw) * (width - sum(minw)) / sum(full - minw))
  minw * width / sum(minw)
}

#A table block of the report (the interface of .rpt_table() for .rpt_paginate()): every cell and heading wrapped to
#its column, nothing cut; head entries are lists of lines, each line wrapped at spaces except those in 'keep'
#(lines kept whole, e.g. a limit); fail: cells printed in bold dark red
.lcqc_brep_table <- function(body, head, size, fail = NULL, keep = NULL) {
  G <- .rpt_geom()
  gp <- .rpt_gp(size)
  gpb <- .rpt_gp(size, "bold")
  gpf <- .rpt_gp(size, "bold", col = .rpt_fail_col)
  body <- as.matrix(body)
  storage.mode(body) <- "character"
  body[is.na(body)] <- ""
  nr <- nrow(body)
  nc <- ncol(body)
  fail <- if (is.null(fail)) matrix(FALSE, nr, nc) else { f <- as.matrix(fail); f[is.na(f)] <- FALSE; f }
  hl <- lapply(head, function(h) as.character(unlist(h)))
  keep <- if (is.null(keep)) vector("list", nc) else keep
  keep <- lapply(seq_len(nc), function(k) intersect(as.character(unlist(keep[[k]])), hl[[k]]))
  pad <- 0.05
  w <- .lcqc_brep_widths(body, hl, keep, G$w, gp, gpb, pad)
  hd <- lapply(seq_len(nc), function(k) {
    unlist(lapply(hl[[k]], function(t) if (!nzchar(t) || t %in% keep[[k]]) t else .rpt_wrap(t, w[k] - 2 * pad, gpb)))
  })
  cells <- lapply(seq_len(nr), function(i) lapply(seq_len(nc), function(k) {
    if (!nzchar(body[i, k])) "" else .rpt_wrap(body[i, k], w[k] - 2 * pad, if (fail[i, k]) gpb else gp)
  }))
  lh <- size / 72 * 1.15
  padv <- size / 72 * 0.35
  row_h <- vapply(cells, function(r) max(1L, lengths(r)) * lh + padv, numeric(1))
  nh <- max(1L, lengths(hd))
  hh <- nh * lh + padv + 0.03
  list(type = "table", split = TRUE, n = nr, row_h = row_h, rows_together = TRUE, head_h = hh + 0.05,
       h = hh + 0.05 + sum(row_h) + 0.05,
       draw_rows = function(i, j, x, top, width, first = TRUE) {
         xs <- x + c(0, cumsum(w))
         tw <- sum(w)
         y <- top
         .rpt_line(x, x + tw, y - 0.01, lwd = 1.3)
         for (k in seq_len(nc)) {
           ln <- hd[[k]]
           cy <- y - 0.02 - hh / 2
           for (m in seq_along(ln)) {
             grid::grid.text(ln[m], x = grid::unit((xs[k] + xs[k + 1]) / 2, "in"),
                             y = grid::unit(cy + lh * ((length(ln) + 1) / 2 - m), "in"), gp = gpb)
           }
         }
         y <- y - hh - 0.02
         .rpt_line(x, x + tw, y, lwd = 0.7)
         y <- y - 0.03
         for (r in i:j) {
           for (k in seq_len(nc)) {
             ln <- cells[[r]][[k]]
             for (m in seq_along(ln)) {
               if (!nzchar(ln[m])) next
               grid::grid.text(ln[m], x = grid::unit((xs[k] + xs[k + 1]) / 2, "in"),
                               y = grid::unit(y - padv / 2 - lh * (m - 0.5), "in"), gp = if (fail[r, k]) gpf else gp)
             }
           }
           y <- y - row_h[r]
         }
         .rpt_line(x, x + tw, y - 0.02, lwd = 1.3)
       })
}

#' @title Batch report (PDF)
#'
#' @description Writes the summary of a batch as a PDF report (A4): the batch, its method version and counts, the
#' results per column tested (each release specification, the automatic verdict and the verdict), every file of the
#' batch with its state, and the flags with their acknowledgements (design/phase3_certificates_spec.md 4.4, 4.5).
#'
#' @param batch A batch run and not saved (\code{\link{lcqc_batch_run}}, \code{\link{lcqc_batch_load}}: the report is
#' marked "not saved") or a saved batch (\code{\link{lcqc_db_batch}}: the report filed with the batch).
#' @param file The path of the PDF to write.
#' @param lang \code{"en"} (default), \code{"ru"} or \code{"tr"}: the language of the words and of the numbers
#' (decimal comma in Russian and Turkish).
#'
#' @return \code{file}, invisibly.
#'
#' @details The report is drawn with \code{grid} on the cairo PDF device (fonts embedded, Cyrillic and Turkish
#' letters included), as the column report and the trace report. Values outside their specification are printed in
#' bold dark red; a column evaluated against a one-off specification is marked with an asterisk and a note. The
#' report carries no logo or company details: it is a record of LCQC, not a document for customers (those are the
#' certificates).
#'
#' @seealso \code{\link{lcqc_db_batch_save}}, \code{\link{lcqc_batch_summary}}
#' @export
lcqc_batch_report <- function(batch, file, lang = "en") {
  lang <- sub("[+].*$", "", tolower(as.character(lang)[1]))
  if (is.na(lang) || !lang %in% c("en", "ru", "tr")) stop("'lang' must be \"en\", \"ru\" or \"tr\".", call. = FALSE)
  d <- if (inherits(batch, "lcqc_db_batch")) .lcqc_brep_db(batch, lang) else
    if (inherits(batch, "lcqc_batch")) .lcqc_brep_mem(batch, lang) else
      stop("'batch' must be a batch (lcqc_batch_run(), lcqc_batch_load()) or a saved batch (lcqc_db_batch()).", call. = FALSE)
  labs <- lcqc_labels(lang, c("batch_report", "auto_verdict", "spec_source", "flag"))
  L <- labs$batch_report
  fl <- lcqc_flags()
  G <- .rpt_geom()
  tmp <- tempfile("lcqc_batch_", fileext = ".pdf")
  n_dev <- length(grDevices::dev.list())
  tryCatch(grDevices::cairo_pdf(filename = tmp, width = G$pw, height = G$ph, onefile = TRUE),
           error = function(e) NULL, warning = function(w) NULL)
  if (length(grDevices::dev.list()) == n_dev) grDevices::pdf(file = tmp, width = G$pw, height = G$ph, onefile = TRUE)
  dev <- grDevices::dev.cur()
  on.exit({
    if (dev %in% grDevices::dev.list()) grDevices::dev.off(dev)
    unlink(tmp)
  }, add = TRUE)
  size <- 7.5
  h <- d$head
  blocks <- list()
  push <- function(b) blocks[[length(blocks) + 1L]] <<- b
  heading <- function(txt) { hb <- .rpt_heading(txt, size = 10.5); hb$keep_next <- TRUE; push(hb) }
  dash <- function(x) if (is.null(x) || !length(x) || is.na(x) || !nzchar(as.character(x))) "\u2013" else as.character(x)
  num <- function(x) .lcqc_format_number(x, 0L, lang)

  #the batch
  subtitle <- paste0(if (isTRUE(h$saved)) paste(L[["batch"]], h$number) else L[["not_saved"]], " \u00b7 ", h$method)
  left <- .rpt_kv_col(L[["summary"]],
                      c(L[["batch"]], L[["status"]], L[["method"]], L[["started"]], L[["analyst"]], L[["instrument"]],
                        L[["test_mix"]], L[["lot"]], L[["product"]]),
                      c(dash(if (isTRUE(h$saved)) h$number else L[["not_saved"]]), dash(h$status), dash(h$method),
                        dash(h$started), dash(h$analyst), dash(h$instrument), dash(h$test_mix), dash(h$lot), dash(h$product)),
                      G$w / 2 - 0.1, size = 8.5)
  right <- .rpt_kv_col(L[["counts"]],
                       c(L[["n_files"]], L[["n_columns"]], L[["n_pass"]], L[["n_fail"]], L[["n_incomplete"]], L[["n_excluded"]]),
                       c(num(h$n_files), num(h$n_columns), num(h$n_pass), num(h$n_fail), num(h$n_incomplete),
                         num(h$n_excluded)), G$w / 2 - 0.1, size = 8.5)
  push(.rpt_kv_pair(left, right, G$w))
  push(.rpt_spacer(0.08))

  #results per column (at most 5 specifications per table, so that each keeps its limit on one line; the serial
  #number repeated)
  heading(L[["sec_columns"]])
  if (!length(d$units)) {
    push(.rpt_note(L[["none"]], G$w, size = size))
  } else {
    sp <- d$specs
    vlab <- labs$auto_verdict
    vtxt <- function(v) if (is.na(v)) "\u2013" else unname(vlab[v]) %|na|% v
    chunks <- if (is.null(sp)) list(integer()) else split(seq_len(nrow(sp)), ceiling(seq_len(nrow(sp)) / 5))
    any_one_off <- FALSE
    for (ci in seq_along(chunks)) {
      ks <- chunks[[ci]]
      last <- ci == length(chunks)
      body <- do.call(rbind, lapply(d$units, function(u) {
        star <- if (isTRUE(u$one_off)) "*" else ""
        c(paste0(dash(u$serial), star), if (ci == 1L) c(num(u$injections), dash(u$analyses)),
          u$val[ks], if (last) c(vtxt(u$auto_verdict), if (isTRUE(h$saved)) vtxt(u$verdict)))
      }))
      any_one_off <- any_one_off || any(vapply(d$units, function(u) isTRUE(u$one_off), logical(1)))
      head <- c(list(L[["serial"]]), if (ci == 1L) list(L[["injections"]], L[["analyses"]]),
                lapply(ks, function(k) list(sp$head[k], sp$limit[k])),
                if (last) c(list(L[["auto_verdict"]]), if (isTRUE(h$saved)) list(L[["verdict"]])))
      fail <- matrix(FALSE, nrow(body), ncol(body))
      off <- 1L + if (ci == 1L) 2L else 0L
      for (r in seq_along(d$units)) {
        p <- d$units[[r]]$pass[ks]
        fail[r, off + seq_along(ks)] <- !is.na(p) & p == 0L
        if (last) {
          vc <- ncol(body) - if (isTRUE(h$saved)) 1L else 0L
          fail[r, vc] <- identical(d$units[[r]]$auto_verdict, "fail")
          if (isTRUE(h$saved)) fail[r, ncol(body)] <- identical(d$units[[r]]$verdict, "fail")
        }
      }
      keep <- c(list(NULL), if (ci == 1L) list(NULL, NULL), lapply(ks, function(k) sp$limit[k]),
                if (last) c(list(NULL), if (isTRUE(h$saved)) list(NULL)))
      push(.lcqc_brep_table(body, head, size, fail = fail, keep = keep))
      push(.rpt_spacer(0.06))
    }
    if (any_one_off) push(.rpt_note(paste0("* ", labs$spec_source[["one_off"]]), G$w, size = size))
  }
  push(.rpt_spacer(0.08))

  #the files
  heading(L[["sec_files"]])
  f <- d$files
  push(.lcqc_brep_table(cbind(as.character(f$seq), f$file_name, f$serial, f$role, f$state, f$analysis, f$reason),
                        list(L[["row"]], L[["file"]], L[["serial"]], L[["role"]], L[["state"]], L[["analysis"]], L[["reason"]]),
                        size))
  push(.rpt_spacer(0.08))

  #flags and acknowledgements
  heading(L[["sec_flags"]])
  x <- d$flags
  if (is.null(x) || !nrow(x)) {
    push(.rpt_note(L[["none"]], G$w, size = size))
  } else {
    blk <- sub(":.*$", "", x$flag) %in% fl$flag[fl$blocking]
    isflag <- sub(":.*$", "", x$flag) %in% fl$flag
    ack <- ifelse(nzchar(x$ack), x$ack, ifelse(blk, L[["not_acknowledged"]], ""))
    body <- cbind(ifelse(is.na(x$seq), "", as.character(x$seq)), x$serial,
                  ifelse(isflag, .lcqc_brep_flag(x$flag, labs$flag), x$flag), ifelse(blk, L[["yes"]], ""), ack)
    fail <- matrix(FALSE, nrow(body), ncol(body))
    fail[, 5] <- blk & !nzchar(x$ack)
    push(.lcqc_brep_table(body, list(L[["row"]], L[["serial"]], L[["flag"]], L[["blocking"]], L[["acknowledgement"]]),
                          size, fail = fail))
  }

  pages <- .rpt_paginate(blocks)
  total <- max(1L, length(pages))
  for (p in seq_len(total)) {
    if (p > 1) grid::grid.newpage()
    .lcqc_brep_frame(p, total, L, h, subtitle)
    top <- G$top
    for (b in pages[[p]]) { b$draw(G$x, top, G$w); top <- top - b$h - G$gap }
  }
  grDevices::dev.off(dev)
  if (!isTRUE(file.copy(tmp, file, overwrite = TRUE))) {
    stop("The batch report could not be saved in the folder '", dirname(file), "'.", call. = FALSE)
  }
  invisible(file)
}
