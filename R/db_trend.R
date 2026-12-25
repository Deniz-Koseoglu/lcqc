#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#TRENDS (Phase 6 part 1, design/phase6_trending_exports_testmixes_spec.md 2.1): one metric with a peak selector over
#the analyses of a lot or a product, one point per analysis or one per column (the column's deciding test; the mean of
#a valid replicate group), with the named-peak selector (a method peak's lineage, through the analysis' current
#evaluation) and the derived pair metric k_ratio. The per-column core .lcqc_trend_column_values() is also the basis
#of the statistics of the lot certificate (lcqc_db_lot_stats(), 1.4.1), so it is not written twice.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#The lineages of a named-peak selector list(by = "named", lineage, lineage2): list(l1, l2), l2 NA without a second
#peak.
.lcqc_named_lineages <- function(peak) {
  l1 <- .lcqc_txt1(peak$lineage)
  if (is.na(l1)) stop("A \"named\" peak selector needs 'lineage' (the lineage_uid of a method peak).", call. = FALSE)
  list(l1 = l1, l2 = .lcqc_txt1(peak$lineage2))
}

#The detected peaks the current evaluation of each analysis gave to the method peak(s) of a named selector:
#data.frame(analysis_id, peak_no, peak2_no, n_match, eval_id, version_id, flag). flag: NA (found), "no evaluation"
#(none, or a schema-1 database) or "peak not found" (the evaluation did not identify the peak, or its version has no
#method peak of that lineage). peak2_no is the second peak (lineage2), else 0.
.lcqc_named_peaks <- function(con, ids, peak) {
  ids <- unique(as.numeric(ids))
  ln <- .lcqc_named_lineages(peak)
  n <- length(ids)
  out <- data.frame(analysis_id = ids, peak_no = rep(NA_integer_, n), peak2_no = rep(0L, n), n_match = rep(0L, n),
                    eval_id = rep(NA_real_, n), version_id = rep(NA_real_, n), flag = rep("no evaluation", n),
                    stringsAsFactors = FALSE)
  if (!n || !isTRUE(.lcqc_con_schema(con) >= 2L)) return(out)
  idl <- .lcqc_id_list(ids)
  ev <- DBI::dbGetQuery(con, paste0("SELECT a.analysis_id, a.eval_id, e.version_id FROM analysis a
                                     JOIN evaluation e ON e.eval_id = a.eval_id WHERE a.analysis_id IN (", idl, ")"))
  nm <- DBI::dbGetQuery(con, paste0("SELECT analysis_id, lineage_uid, peak_no FROM v_analysis_peak_named
                                     WHERE analysis_id IN (", idl, ") AND lineage_uid IN (?, ?)"),
                        params = list(ln$l1, ln$l2 %|na|% ln$l1))
  m <- match(ids, ev$analysis_id)
  has <- !is.na(m)
  out$eval_id[has] <- ev$eval_id[m[has]]
  out$version_id[has] <- ev$version_id[m[has]]
  find <- function(l) {
    s <- nm[nm$lineage_uid == l, , drop = FALSE]
    as.integer(s$peak_no[match(ids, s$analysis_id)])
  }
  p1 <- find(ln$l1)
  p2 <- if (is.na(ln$l2)) rep(0L, n) else find(ln$l2)
  ok <- has & !is.na(p1) & !is.na(p2)
  out$flag[has] <- "peak not found"
  out$flag[ok] <- NA_character_
  out$peak_no[ok] <- p1[ok]
  out$peak2_no[ok] <- p2[ok]
  out$n_match[ok] <- 1L
  out
}

#Values of one metric with a named-peak selector (and of k_ratio with any selector), in the shape of
#.lcqc_key_metric(): data.frame(analysis_id, value, peak_no, peak2_no, n_match, flag). A column metric ignores the
#peak. Peak metrics read the stored result of the named peak (rt, area, height and area_pct: its peak table row);
#a pair metric the stored pair (lineage, lineage2) in either order, or without lineage2 the pair that ends at the
#named peak; k_ratio is k(lineage2) / k(lineage). flag: "no evaluation", "peak not found", "needs two named peaks"
#(k_ratio without lineage2 or with another selector), "no value".
.lcqc_named_values <- function(con, ids, metric, peak) {
  ids <- unique(as.numeric(ids))
  n <- length(ids)
  out <- data.frame(analysis_id = ids, value = rep(NA_real_, n), peak_no = rep(NA_integer_, n), peak2_no = rep(0L, n),
                    n_match = rep(0L, n), flag = rep(NA_character_, n), stringsAsFactors = FALSE)
  if (!n) return(out)
  idl <- .lcqc_id_list(ids)
  scope <- .lcqc_metric_scope(con, metric)
  if (scope == "column") {
    v <- DBI::dbGetQuery(con, paste0("SELECT analysis_id, value FROM analysis_result WHERE metric = ? AND peak_no = 0
                                      AND peak2_no = 0 AND analysis_id IN (", idl, ")"), params = list(metric))
    m <- match(ids, v$analysis_id)
    out$value <- suppressWarnings(as.numeric(v$value[m]))
    out$peak_no <- 0L
    out$n_match <- ifelse(is.na(m), 0L, 1L)
    out$flag <- ifelse(is.na(out$value), "no value", NA_character_)
    return(out)
  }
  if (!identical(peak$by, "named") || (metric == "k_ratio" && is.na(.lcqc_named_lineages(peak)$l2))) {
    out$flag <- "needs two named peaks"
    return(out)
  }
  sel <- .lcqc_named_peaks(con, ids, peak)
  out$flag <- sel$flag
  ok <- is.na(sel$flag)
  out$peak_no[ok] <- sel$peak_no[ok]
  out$peak2_no[ok] <- sel$peak2_no[ok]
  out$n_match[ok] <- 1L
  table_metric <- metric %in% c("rt", "area", "height", "area_pct")
  if (table_metric) {
    pt <- DBI::dbGetQuery(con, paste0("SELECT analysis_id, peak_no, rt, area, height, area_pct FROM analysis_peak
                                       WHERE analysis_id IN (", idl, ")"))
  } else {
    res <- DBI::dbGetQuery(con, paste0("SELECT analysis_id, peak_no, peak2_no, value FROM analysis_result
                                        WHERE metric = ? AND analysis_id IN (", idl, ")"),
                           params = list(if (metric == "k_ratio") "k" else metric))
    res$value <- suppressWarnings(as.numeric(res$value))
  }
  one <- function(v) if (length(v) && !is.na(v[1]) && is.finite(v[1])) v[1] else NA_real_
  for (i in which(ok)) {
    a <- ids[i]
    p1 <- out$peak_no[i]
    p2 <- out$peak2_no[i]
    if (table_metric) {
      out$value[i] <- one(suppressWarnings(as.numeric(pt[[metric]][pt$analysis_id == a & pt$peak_no == p1])))
      next
    }
    r <- res[res$analysis_id == a & !is.na(res$value), , drop = FALSE]
    if (metric == "k_ratio") {
      out$value[i] <- one(one(r$value[r$peak_no == p2 & r$peak2_no == 0]) / one(r$value[r$peak_no == p1 & r$peak2_no == 0]))
    } else if (scope == "pair" && p2 > 0L) {
      out$value[i] <- one(r$value[(r$peak_no == p1 & r$peak2_no == p2) | (r$peak_no == p2 & r$peak2_no == p1)])
    } else if (scope == "pair") {
      #without lineage2: the pair that ends at the named peak (as the other selectors), else one that starts at it
      j <- which(r$peak2_no == p1)
      if (!length(j)) j <- which(r$peak_no == p1 & r$peak2_no > 0)
      if (length(j)) {
        out$value[i] <- one(r$value[j[1]])
        out$peak_no[i] <- as.integer(r$peak_no[j[1]])
        out$peak2_no[i] <- as.integer(r$peak2_no[j[1]])
      }
    } else {
      out$value[i] <- one(r$value[r$peak_no == p1 & r$peak2_no == 0])
    }
  }
  out$flag[ok & is.na(out$value)] <- "no value"
  out
}

#The top parent lot of lots: data.frame(lot_id, top_lot_id, top_lot_number) (a lot without a parent is its own top).
.lcqc_top_lots <- function(con, lot_ids) {
  ids <- unique(as.numeric(lot_ids[!is.na(lot_ids)]))
  if (!length(ids)) return(data.frame(lot_id = numeric(), top_lot_id = numeric(), top_lot_number = character(),
                                      stringsAsFactors = FALSE))
  r <- DBI::dbGetQuery(con, paste0("
    WITH RECURSIVE up(lot_id, cur, parent, depth) AS (
      SELECT lot_id, lot_id, parent_lot_id, 0 FROM lot WHERE lot_id IN (", .lcqc_id_list(ids), ")
      UNION ALL
      SELECT up.lot_id, l.lot_id, l.parent_lot_id, up.depth + 1 FROM up JOIN lot l ON l.lot_id = up.parent
       WHERE up.depth < 100)
    SELECT up.lot_id, up.cur AS top_lot_id, l.lot_number AS top_lot_number, up.depth
      FROM up JOIN lot l ON l.lot_id = up.cur
     ORDER BY up.lot_id, up.depth DESC"))
  r <- r[!duplicated(r$lot_id), c("lot_id", "top_lot_id", "top_lot_number"), drop = FALSE]
  rownames(r) <- NULL
  r
}

#Test time as seconds (UTC text -> number; NA when not readable), for ordering.
.lcqc_utc_seconds <- function(x) {
  x <- sub("Z$", "", as.character(x))
  as.numeric(as.POSIXct(x, format = "%Y-%m-%dT%H:%M:%OS", tz = "UTC"))
}

#One value per column (2.1, D1), inside a read transaction: the column's deciding analysis (v_column_latest: its
#current column tests, retests resolved); when that analysis belongs to a valid replicate group, the mean of the
#values of the group's current members (no value when any member has none, as the group evaluation; the flag of the
#first member without one). Every given column is returned, a column without a deciding analysis with
#flag "no test". Columns: column_id, serial, product_id, part_number, lot_id, lot_number (the column's own lot),
#top_lot_id, top_lot_number (its top parent lot), analysis_id, a_number (the deciding analysis), group_id, g_number
#(NA unless a valid group), n_inj (injections averaged: the group's members, else 1; 0 without a test), version_id,
#version_uid, version_label ("<method> v<no>": the group's method version, else the evaluation's, else the
#analysis'), saved_at, injected_at, tested_at (injected_at when known, else saved_at; UTC text), verdict, value,
#peak_no, peak2_no, n_match, flagged, flag. Ordered by column_id. Reused by lcqc_db_lot_stats() (lot certificate).
.lcqc_trend_column_values <- function(con, columns, metric, peak) {
  cols <- unique(as.numeric(columns))
  cols <- cols[!is.na(cols)]
  v2 <- isTRUE(.lcqc_con_schema(con) >= 2L)
  d <- DBI::dbGetQuery(con, paste0("
    SELECT c.column_id, c.serial, c.product_id, p.part_number, c.lot_id, l.lot_number, v.analysis_id,
           a.saved_at, a.injected_at, a.verdict, a.method_version_id, ",
    if (v2) "a.group_id, e.version_id AS eval_version_id, g.method_version_id AS group_version_id,
             (g.group_id IS NOT NULL AND g.invalidated_at IS NULL) AS group_valid"
    else "NULL AS group_id, NULL AS eval_version_id, NULL AS group_version_id, 0 AS group_valid", "
      FROM lc_column c
      JOIN v_column_latest v ON v.column_id = c.column_id
      LEFT JOIN analysis a   ON a.analysis_id = v.analysis_id
      LEFT JOIN product p    ON p.product_id = c.product_id
      LEFT JOIN lot l        ON l.lot_id = c.lot_id",
    if (v2) "
      LEFT JOIN evaluation e ON e.eval_id = a.eval_id
      LEFT JOIN replicate_group g ON g.group_id = a.group_id", "
     WHERE c.column_id IN (", .lcqc_id_list(cols), ")
     ORDER BY c.column_id"))
  n <- nrow(d)
  num <- function(x) suppressWarnings(as.numeric(x))
  d$group_id <- num(d$group_id)
  valid <- !is.na(d$group_id) & num(d$group_valid) %in% 1
  d$group_id[!valid] <- NA_real_
  #values of the deciding analyses and of the members of their groups
  gids <- unique(d$group_id[valid])
  mem <- if (length(gids)) {
    DBI::dbGetQuery(con, paste0("SELECT a.analysis_id, a.group_id FROM analysis a WHERE a.group_id IN (",
                                .lcqc_id_list(gids), ") AND ", .lcqc_sql_current("a"), " ORDER BY a.analysis_id"))
  } else data.frame(analysis_id = numeric(), group_id = numeric())
  all_ids <- unique(c(d$analysis_id[!is.na(d$analysis_id)], mem$analysis_id))
  vals <- .lcqc_key_metric(con, all_ids, metric, peak)
  m <- match(d$analysis_id, vals$analysis_id)
  d$value <- vals$value[m]
  d$peak_no <- as.integer(vals$peak_no[m])
  d$peak2_no <- as.integer(vals$peak2_no[m])
  d$n_match <- as.integer(vals$n_match[m])
  d$flag <- vals$flag[m]
  d$n_inj <- ifelse(is.na(d$analysis_id), 0L, 1L)
  for (i in which(valid)) {
    mi <- mem$analysis_id[mem$group_id == d$group_id[i]]
    if (!length(mi)) next
    mv <- vals[match(mi, vals$analysis_id), , drop = FALSE]
    d$n_inj[i] <- length(mi)
    if (all(!is.na(mv$value))) {
      d$value[i] <- mean(mv$value)
      d$flag[i] <- NA_character_
    } else {
      d$value[i] <- NA_real_
      bad <- mv$flag[!is.na(mv$flag)]
      d$flag[i] <- if (length(bad)) bad[1] else "no value"
    }
  }
  d$flag[is.na(d$analysis_id)] <- "no test"
  d$n_match[is.na(d$analysis_id)] <- 0L
  #the method version: the group's, else the evaluation's, else the analysis'
  d$version_id <- ifelse(valid, num(d$group_version_id),
                         ifelse(!is.na(num(d$eval_version_id)), num(d$eval_version_id), num(d$method_version_id)))
  vids <- unique(d$version_id[!is.na(d$version_id)])
  vv <- if (length(vids)) {
    DBI::dbGetQuery(con, paste0("SELECT mv.version_id, mv.uid, mv.version_no, m.name FROM method_version mv
                                 JOIN test_method m ON m.method_id = mv.method_id
                                 WHERE mv.version_id IN (", .lcqc_id_list(vids), ")"))
  } else data.frame(version_id = numeric(), uid = character(), version_no = integer(), name = character())
  mv <- match(d$version_id, vv$version_id)
  top <- .lcqc_top_lots(con, d$lot_id)
  mt <- match(d$lot_id, top$lot_id)
  out <- data.frame(column_id = d$column_id, serial = d$serial, product_id = d$product_id, part_number = d$part_number,
                    lot_id = d$lot_id, lot_number = d$lot_number, top_lot_id = top$top_lot_id[mt],
                    top_lot_number = top$top_lot_number[mt], analysis_id = d$analysis_id,
                    a_number = .lcqc_a_number(d$analysis_id), group_id = d$group_id,
                    g_number = .lcqc_g_number(d$group_id), n_inj = as.integer(d$n_inj), version_id = d$version_id,
                    version_uid = vv$uid[mv],
                    version_label = ifelse(is.na(mv), NA_character_, paste0(vv$name[mv], " v", vv$version_no[mv])),
                    saved_at = d$saved_at, injected_at = d$injected_at,
                    tested_at = ifelse(is.na(d$injected_at), d$saved_at, d$injected_at), verdict = d$verdict,
                    value = num(d$value), peak_no = d$peak_no, peak2_no = d$peak2_no, n_match = d$n_match,
                    flagged = !is.na(d$flag), flag = d$flag, stringsAsFactors = FALSE)
  if (!n) out <- out[0, , drop = FALSE]
  rownames(out) <- NULL
  out
}

#The columns a trend covers: those of a product and/or a lot (child lots included), and/or of given analyses.
.lcqc_trend_columns <- function(con, lot = NULL, product = NULL, ids = NULL) {
  if (is.null(lot) && is.null(product) && is.null(ids)) return(numeric())
  w <- character()
  p <- list()
  if (!is.null(product)) {
    w <- c(w, "c.product_id = ?")
    p <- c(p, list(.lcqc_ref_id(con, product, "product", "product_id", keycol = "part_key", entity = "product")))
  }
  if (!is.null(lot)) {
    tree <- .lcqc_lot_tree(con, .lcqc_ref_id(con, lot, "lot", "lot_id", keycol = "lot_key", entity = "lot"))
    w <- c(w, paste0("c.lot_id IN (", .lcqc_id_list(tree), ")"))
  }
  if (!is.null(ids)) {
    w <- c(w, paste0("c.column_id IN (SELECT column_id FROM analysis WHERE analysis_id IN (", .lcqc_id_list(ids), "))"))
  }
  sql <- paste0("SELECT c.column_id FROM lc_column c WHERE ", paste(w, collapse = " AND "), " ORDER BY c.column_id")
  as.numeric(do.call(.lcqc_q, c(list(con, sql), p))$column_id)
}

#n, mean, SD, %RSD, min and max of the values of trend points.
.lcqc_trend_stats <- function(values) {
  v <- values[!is.na(values)]
  sd <- if (length(v) > 1) stats::sd(v) else NA_real_
  list(n = length(v), mean = if (length(v)) mean(v) else NA_real_, sd = sd,
       rsd = if (length(v) > 1 && mean(v) != 0) 100 * sd / abs(mean(v)) else NA_real_,
       min = if (length(v)) min(v) else NA_real_, max = if (length(v)) max(v) else NA_real_)
}

#' @title Trend of a result
#'
#' @description One metric with a peak selector over a set of analyses or columns: the analyses of a lot or a
#' product (their current column tests) or given ones, one point per analysis or one per column, with summary
#' statistics.
#'
#' @param db An open database (\code{\link{lcqc_db_open}}).
#' @param metric The metric code (e.g. \code{"N_USP"}; see \code{\link{lcqc_metric_map}} and
#' \code{\link{lcqc_spec_metrics}}; \code{"k_ratio"} needs the named selector with two peaks).
#' @param peak The peak selector (\code{\link{lcqc_db_peak_select}}), including the named selector
#' \code{list(by = "named", lineage = "<lineage_uid>", lineage2 = NULL)}: the peak the analysis' current evaluation
#' gave to that method peak, so that one trend follows the same peak across method versions.
#' @param lot A lot (id or number, child lots included), or \code{NULL}.
#' @param product A product (id or part number), or \code{NULL}.
#' @param ids Analyses (\code{analysis_id}s), or \code{NULL}. With \code{per = "column"}: the columns of these
#' analyses.
#' @param include_invalid \code{TRUE} to include analyses that do not count (invalidated, re-processed, retested over).
#' Only with \code{per = "analysis"}: a column's deciding analysis always counts.
#' @param per \code{"analysis"} (default): one point per analysis. \code{"column"}: one point per tested column, its
#' deciding analysis (the latest current column test that no retest repeats); when that analysis belongs to a valid
#' replicate group, the mean of the group members' values.
#' @param lot_level With \code{per = "column"}: \code{"own"} (default) gives each point the column's own lot,
#' \code{"top"} its top parent lot (\code{lot_id}, \code{lot_number}), to group the points by lot.
#' @param x The order of the points: \code{"date"} (default) or \code{"serial"} (by serial number, then by date). With
#' \code{per = "analysis"} the date is the time saved (as in LCQC 1.3.0); with \code{per = "column"} it is the test
#' time, the injection time (UTC) when known, else the time saved.
#'
#' @return A \code{list(points, stats)}. With \code{per = "analysis"}, \code{points} is a
#' \code{data.frame(analysis_id, a_number, serial, saved_at, injected_at, verdict, value, peak_no, n_match, flagged,
#' flag)}. With \code{per = "column"}: \code{data.frame(column_id, serial, lot_id, lot_number, product_id,
#' part_number, analysis_id, a_number, g_number, n_inj, version_label, version_uid, saved_at, injected_at, tested_at,
#' verdict, value, peak_no, peak2_no, n_match, flagged, flag)} (\code{g_number}: the replicate group whose mean the
#' value is, \code{n_inj} its injections, else 1; \code{version_label}: \code{"<method> v<no>"}, the method version
#' evaluated). \code{flagged} points have no value and \code{flag} says why: no peak or \code{"<n> peaks"} in the
#' window, \code{"no evaluation"} or \code{"peak not found"} (named selector), \code{"needs two named peaks"}
#' (\code{k_ratio}), \code{"no value"}. \code{stats} has \code{n}, \code{mean}, \code{sd}, \code{rsd} (percent),
#' \code{min} and \code{max} of the values.
#'
#' @details Analyses recorded before LCQC 1.4.0 have no evaluation until they are evaluated against a method version,
#' so the named selector gives them no value until then.
#'
#' @seealso \code{\link{lcqc_db_peak_select}}, \code{\link{lcqc_db_analyses}}
#' @export
#'
#' @examples
#' \dontrun{
#' db <- lcqc_db_open("LCQC Database/lcqc.sqlite")
#' lcqc_db_trend(db, "N_USP", list(by = "named", lineage = "3f2a..."), product = "P-150", per = "column")
#' lcqc_db_trend(db, "k_ratio", list(by = "named", lineage = "<toluene>", lineage2 = "<naphthalene>"), lot = "L-A")
#' }
lcqc_db_trend <- function(db, metric, peak, lot = NULL, product = NULL, ids = NULL, include_invalid = FALSE,
                          per = c("analysis", "column"), lot_level = c("own", "top"), x = c("date", "serial")) {
  .lcqc_need_db()
  per <- match.arg(per)
  lot_level <- match.arg(lot_level)
  x <- match.arg(x)
  if (per == "analysis") {
    base <- lcqc_db_analyses(db, lot = lot, product = product, current_only = !isTRUE(include_invalid), limit = 1e6L)
    if (!is.null(ids)) base <- base[base$analysis_id %in% as.numeric(ids), , drop = FALSE]
    if (is.null(lot) && is.null(product) && is.null(ids)) base <- base[0, , drop = FALSE]
    if (is.null(ids)) base <- base[base$purpose == "column_test", , drop = FALSE]
    vals <- lcqc_db_read(db, function(con) .lcqc_key_metric(con, base$analysis_id, metric, peak))
    m <- match(base$analysis_id, vals$analysis_id)
    pts <- data.frame(analysis_id = base$analysis_id, a_number = base$a_number, serial = base$serial,
                      saved_at = base$saved_at, injected_at = base$injected_at, verdict = base$verdict,
                      value = vals$value[m], peak_no = vals$peak_no[m], n_match = vals$n_match[m],
                      flagged = !is.na(vals$flag[m]), flag = vals$flag[m], stringsAsFactors = FALSE)
    o <- if (x == "serial") order(pts$serial, pts$saved_at, pts$analysis_id) else order(pts$saved_at, pts$analysis_id)
  } else {
    pts <- lcqc_db_read(db, function(con) {
      .lcqc_trend_column_values(con, .lcqc_trend_columns(con, lot = lot, product = product, ids = ids), metric, peak)
    })
    pts <- pts[!is.na(pts$analysis_id), , drop = FALSE]
    if (lot_level == "top") {
      top <- !is.na(pts$top_lot_id)
      pts$lot_id[top] <- pts$top_lot_id[top]
      pts$lot_number[top] <- pts$top_lot_number[top]
    }
    pts <- pts[, c("column_id", "serial", "lot_id", "lot_number", "product_id", "part_number", "analysis_id",
                   "a_number", "g_number", "n_inj", "version_label", "version_uid", "saved_at", "injected_at",
                   "tested_at", "verdict", "value", "peak_no", "peak2_no", "n_match", "flagged", "flag"), drop = FALSE]
    ts <- .lcqc_utc_seconds(pts$tested_at)
    o <- if (x == "serial") order(pts$serial, ts, pts$tested_at, pts$column_id) else
      order(ts, pts$tested_at, pts$serial, pts$column_id)
  }
  pts <- pts[o, , drop = FALSE]
  rownames(pts) <- NULL
  list(points = pts, stats = .lcqc_trend_stats(pts$value))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#CONTROL CHARTS of a product (2.2-2.4): one point per column (or per lot), the I-MR statistics of R/trend_spc.R, the
#specification limits of the product's current approved method version, and the saved charts with frozen limits in
#the meta key trend:<product uid> (JSON version 1; no schema change).
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#The release specification of a version matching a metric and a peak selector (inside a read transaction): one row
#of method_spec with peak_lineage / peak2_lineage, or NULL. Column metrics: the spec without peaks; named selector:
#the same lineage(s) (a pair in either order except k_ratio, which is directed; without lineage2 the pair that ends at
#the named peak, as the trend's values). any = TRUE: a specification of any severity (a release one first), the one
#whose limits can be proposed from the chart (spec_target).
.lcqc_cc_spec_row <- function(con, version_id, metric, peak, scope, any = FALSE) {
  if (is.na(version_id) || !isTRUE(.lcqc_con_schema(con) >= 2L)) return(NULL)
  s <- .lcqc_q(con, paste0("SELECT s.*, p1.lineage_uid AS peak_lineage, p2.lineage_uid AS peak2_lineage FROM method_spec s
                      LEFT JOIN method_peak p1 ON p1.peak_id = s.peak_id
                      LEFT JOIN method_peak p2 ON p2.peak_id = s.peak2_id
                     WHERE s.version_id = ? AND s.metric = ?", if (!any) " AND s.severity = 'release'",
                           " ORDER BY s.severity = 'release' DESC, s.seq"),
               version_id, metric)
  if (!nrow(s)) return(NULL)
  pick <- if (scope == "column") which(is.na(s$peak_lineage)) else if (identical(peak$by, "named")) {
    l1 <- .lcqc_txt1(peak$lineage)
    l2 <- .lcqc_txt1(peak$lineage2)
    if (scope == "pair") {
      if (!is.na(l2)) {
        j <- which(s$peak_lineage %in% l1 & s$peak2_lineage %in% l2)
        if (!length(j) && metric != "k_ratio") j <- which(s$peak_lineage %in% l2 & s$peak2_lineage %in% l1)
        j
      } else which(s$peak2_lineage %in% l1)
    } else which(s$peak_lineage %in% l1 & is.na(s$peak2_lineage))
  } else integer()
  if (length(pick)) s[pick[1], , drop = FALSE] else NULL
}

#The names of the lineages of a named selector in EN/RU/TR (the latest method peak of each lineage): list(en, ru, tr),
#"a/b" for two peaks; NULL without a named selector.
.lcqc_cc_peak_label <- function(con, peak) {
  if (!identical(peak$by, "named") || !isTRUE(.lcqc_con_schema(con) >= 2L)) return(NULL)
  ls <- c(.lcqc_txt1(peak$lineage), .lcqc_txt1(peak$lineage2))
  ls <- ls[!is.na(ls)]
  nm <- lapply(ls, function(l) {
    r <- .lcqc_q(con, "SELECT name, name_ru, name_tr FROM method_peak WHERE lineage_uid = ? ORDER BY version_id DESC
                       LIMIT 1", l)
    if (!nrow(r)) return(c(en = l, ru = l, tr = l))
    c(en = r$name, ru = .lcqc_txt1(r$name_ru) %|na|% r$name, tr = .lcqc_txt1(r$name_tr) %|na|% r$name)
  })
  list(en = paste(vapply(nm, `[[`, "", "en"), collapse = "/"), ru = paste(vapply(nm, `[[`, "", "ru"), collapse = "/"),
       tr = paste(vapply(nm, `[[`, "", "tr"), collapse = "/"))
}

#A date limit (Date, POSIXct or "YYYY-MM-DD..." text) as "YYYY-MM-DD", or NA.
.lcqc_cc_day <- function(d) {
  if (is.null(d) || !length(d) || is.na(d[1])) return(NA_character_)
  if (inherits(d, "POSIXt")) return(format(d[1], "%Y-%m-%d", tz = "UTC"))
  s <- substr(as.character(d[1]), 1, 10)
  if (!grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", s)) stop("'from' and 'to' must be dates (YYYY-MM-DD).", call. = FALSE)
  s
}

#' @title Control chart of a product
#'
#' @description The individuals and moving-range control chart of one result of a product: one point per tested
#' column (its deciding test, the mean of a valid replicate group) or one per lot (the lot means), with control limits
#' and run rules (\code{\link{lcqc_spc}}), the specification limits of the product's current approved method version,
#' the lot table with variance components (\code{\link{lcqc_trend_lots}}) and the process capability
#' (\code{\link{lcqc_capability}}).
#'
#' @param db An open database (\code{\link{lcqc_db_open}}).
#' @param product A product (id or part number).
#' @param metric The metric code (see \code{\link{lcqc_db_trend}}).
#' @param peak The peak selector, normally the named selector \code{list(by = "named", lineage, lineage2 = NULL)}
#' (the specification limits are found only through it, or for a column metric).
#' @param chart \code{"columns"} (default: one point per column) or \code{"lots"} (one point per lot, the lot means as
#' an I-MR chart).
#' @param from,to Only columns tested on or after / on or before these days (UTC; \code{Date} or
#' \code{"YYYY-MM-DD"}). \code{NULL}: no limit.
#' @param include_failed \code{FALSE} to leave out columns whose deciding test failed.
#' @param x The order of the points: \code{"date"} (test time) or \code{"serial"}.
#' @param rules The run rules checked (Nelson numbering, 1 to 8); \code{NULL}: 1, 2 and 3.
#' @param limits \code{NULL} (trial limits from the first 25 points), a saved chart's frozen limits
#' (\code{list(center, sigma, mr_bar, n, baseline_uids, excluded)}, see \code{\link{lcqc_db_trend_charts}}), or for
#' trial limits \code{list(excluded = list(list(uid, reason), ...))} and/or \code{baseline_uids}. Point uids are those
#' of the deciding analyses (\code{chart = "columns"}) or of the lots (\code{"lots"}).
#' @param spec \code{NULL} (the release specification of the product's current approved method version with the same
#' metric and lineage(s)), or an override \code{list(lower, upper, decimals)} (e.g. internal limits).
#' @param lot_level \code{"own"} (default) or \code{"top"} (group the columns by their top parent lot).
#'
#' @return An object of class \code{lcqc_control_chart}: a list with \code{product} (\code{product_id}, \code{uid},
#' \code{part_number}, \code{name}), \code{metric}, \code{peak}, \code{peak_label} (\code{list(en, ru, tr)} names of
#' the named peaks, or \code{NULL}), \code{chart}, \code{x}, \code{rules}, \code{include_failed}, \code{from},
#' \code{to}, \code{spec} (\code{list(lower, upper, lower_incl, upper_incl, decimals, limit_rule, source, spec_uid,
#' version_uid, version_label)}; \code{source} \code{"method"}, \code{"override"} or \code{"none"}),
#' \code{spec_target} (the specification of the current approved version with the same metric and peak(s), of any
#' severity, a release one first: \code{list(spec_uid, seq, severity, metric, scope, lower, upper, lower_incl,
#' upper_incl, decimals, limit_rule, unit, on_certificate, version_id, version_uid, version_label)}, whose limits
#' \code{\link{lcqc_spc_propose_limits}} and \code{\link{lcqc_db_method_spec_limits}} can set from the data;
#' \code{NULL} when there is none), \code{points}
#' (the trend's points of \code{\link{lcqc_db_trend}} with \code{per = "column"}, or one row per lot, plus \code{uid},
#' \code{i}, \code{baseline}, \code{excluded}, \code{mr}, \code{mr_out}, \code{rules}, \code{ooc}, \code{oos}),
#' \code{spc} (\code{\link{lcqc_spc}}), \code{limits} (its limits), \code{capability} (of the column values; \code{NULL}
#' without usable specification limits), \code{lots} (\code{\link{lcqc_trend_lots}} of the columns), \code{variance}
#' (its variance components), \code{version_changes} (the points where the method version changes), \code{notes}
#' (codes of \code{lcqc_labels(lang, "spc_stat")}), \code{freeze} (the limits as they would be saved: \code{list(center,
#' sigma, mr_bar, n, baseline_uids, excluded)}), \code{n_total} (columns with a value before the filters) and
#' \code{limits_set} (\code{list(set_by, set_at, reason)} of frozen limits, else \code{NULL}).
#'
#' @details Specifications whose limit rule is not \code{fixed} give no limits and no capability (note
#' \code{"spec_rule"}). With frozen limits whose baseline points are no longer all there (a baseline analysis was
#' invalidated or retested, or a lot lost its values) the limits stay as they are and the note
#' \code{"baseline_changed"} is added.
#'
#' @seealso \code{\link{lcqc_db_trend_charts}}, \code{\link{lcqc_control_chart_plot}}, \code{\link{lcqc_trend_report}}
#' @export
#'
#' @examples
#' \dontrun{
#' db <- lcqc_db_open("LCQC Database/lcqc.sqlite")
#' cc <- lcqc_db_control_chart(db, "P-150", "Tf", list(by = "named", lineage = "3f2a..."))
#' cc$limits[c("center", "ucl", "lcl")]
#' lcqc_control_chart_plot(cc, lang = "en")
#' }
lcqc_db_control_chart <- function(db, product, metric, peak, chart = c("columns", "lots"), from = NULL, to = NULL,
                                  include_failed = TRUE, x = c("date", "serial"), rules = NULL, limits = NULL,
                                  spec = NULL, lot_level = c("own", "top")) {
  .lcqc_need_db()
  chart <- match.arg(chart)
  x <- match.arg(x)
  lot_level <- match.arg(lot_level)
  rules <- .lcqc_spc_rules_arg(rules %||% c(1, 2, 3))
  d_from <- .lcqc_cc_day(from)
  d_to <- .lcqc_cc_day(to)
  info <- lcqc_db_read(db, function(con) {
    pid <- .lcqc_db_find_id(con, "product", product)
    pr <- .lcqc_q(con, "SELECT product_id, uid, part_number, name, default_method_id FROM product WHERE product_id = ?", pid)
    ver <- .lcqc_q(con, "SELECT v.version_id, v.uid, v.version_no, m.name FROM method_version v
                          JOIN test_method m ON m.method_id = v.method_id
                         WHERE v.method_id = ? AND v.status = 'approved' ORDER BY v.version_no DESC",
                   .lcqc_int(pr$default_method_id))
    scope <- .lcqc_metric_scope(con, metric)
    list(product = pr, version = ver, scope = scope,
         spec = if (nrow(ver)) .lcqc_cc_spec_row(con, ver$version_id[1], metric, peak, scope),
         target = if (nrow(ver) && scope %in% c("peak", "pair", "column")) {
           .lcqc_cc_spec_row(con, ver$version_id[1], metric, peak, scope, any = TRUE)
         },
         peak_label = .lcqc_cc_peak_label(con, peak))
  })
  pr <- info$product
  tr <- lcqc_db_trend(db, metric, peak, product = pr$product_id, per = "column", lot_level = lot_level, x = x)
  all <- tr$points
  uids <- lcqc_db_read(db, function(con) {
    list(a = .lcqc_q(con, paste0("SELECT analysis_id, uid FROM analysis WHERE analysis_id IN (",
                                 .lcqc_id_list(all$analysis_id), ")")),
         l = .lcqc_q(con, paste0("SELECT lot_id, uid FROM lot WHERE lot_id IN (", .lcqc_id_list(all$lot_id), ")")))
  })
  all$uid <- uids$a$uid[match(all$analysis_id, uids$a$analysis_id)]
  all$lot_uid <- uids$l$uid[match(all$lot_id, uids$l$lot_id)]
  n_total <- sum(!is.na(all$value))
  pts <- all
  if (!isTRUE(include_failed)) pts <- pts[!(pts$verdict %in% "fail"), , drop = FALSE]
  day <- substr(pts$tested_at, 1, 10)
  if (!is.na(d_from)) pts <- pts[!is.na(day) & day >= d_from, , drop = FALSE]
  day <- substr(pts$tested_at, 1, 10)
  if (!is.na(d_to)) pts <- pts[!is.na(day) & day <= d_to, , drop = FALSE]
  rownames(pts) <- NULL
  #specification limits
  ver <- info$version
  sp <- list(lower = NA_real_, upper = NA_real_, lower_incl = TRUE, upper_incl = TRUE, decimals = NA_integer_,
             limit_rule = NA_character_, source = "none", spec_uid = NA_character_,
             version_uid = if (nrow(ver)) ver$uid[1] else NA_character_,
             version_label = if (nrow(ver)) paste0(ver$name[1], " v", ver$version_no[1]) else NA_character_)
  notes <- character()
  s <- info$spec
  if (!is.null(s)) {
    sp$spec_uid <- s$uid
    sp$limit_rule <- s$limit_rule
    sp$decimals <- as.integer(s$decimals)
    if (identical(s$limit_rule, "fixed")) {
      sp$lower <- suppressWarnings(as.numeric(s$lower))
      sp$upper <- suppressWarnings(as.numeric(s$upper))
      sp$lower_incl <- isTRUE(as.integer(s$lower_incl) == 1L)
      sp$upper_incl <- isTRUE(as.integer(s$upper_incl) == 1L)
      sp$source <- "method"
    } else notes <- c(notes, "spec_rule")
  }
  if (!is.null(spec)) {
    num1 <- function(v) suppressWarnings(as.numeric(unlist(v))[1]) %|na|% NA_real_
    sp$lower <- num1(spec$lower)
    sp$upper <- num1(spec$upper)
    if (!is.null(spec$decimals)) sp$decimals <- suppressWarnings(as.integer(num1(spec$decimals)))
    sp$lower_incl <- sp$upper_incl <- TRUE
    sp$source <- if (is.na(sp$lower) && is.na(sp$upper)) "none" else "override"
    notes <- setdiff(notes, "spec_rule")
  }
  #the specification whose limits can be proposed from this chart (Propose specification limits, any severity)
  tg <- info$target
  target <- if (!is.null(tg)) {
    num1 <- function(v) suppressWarnings(as.numeric(v))
    list(spec_uid = tg$uid, seq = as.integer(tg$seq), severity = tg$severity, metric = tg$metric, scope = tg$scope,
         lower = num1(tg$lower), upper = num1(tg$upper), lower_incl = isTRUE(as.integer(tg$lower_incl) == 1L),
         upper_incl = isTRUE(as.integer(tg$upper_incl) == 1L), decimals = as.integer(tg$decimals),
         limit_rule = tg$limit_rule, unit = .lcqc_txt1(tg$unit), on_certificate = as.integer(tg$on_certificate),
         version_id = as.numeric(ver$version_id[1]), version_uid = ver$uid[1], version_label = sp$version_label)
  }
  has_spec <- sp$source != "none"
  if (!has_spec && !"spec_rule" %in% notes) notes <- c(notes, "spec_none")
  #lots and chart points
  lots <- lcqc_trend_lots(pts)
  if (chart == "lots") {
    cp <- data.frame(lot_id = lots$lot_id, lot_number = lots$lot_number,
                     uid = pts$lot_uid[lots$first], n_columns = lots$n_columns, n = lots$n, value = lots$mean,
                     sd = lots$sd, n_failed = lots$n_failed, first_tested_at = pts$tested_at[lots$first],
                     last_tested_at = pts$tested_at[lots$last], stringsAsFactors = FALSE)
    all_uids <- unique(all$lot_uid[!is.na(all$value)])
  } else {
    cp <- pts
    all_uids <- all$uid[!is.na(all$value)]
  }
  #baseline and exclusions
  frozen <- !is.null(limits) && !is.null(limits$center)
  ex <- limits$excluded %||% list()
  if (is.data.frame(ex)) ex <- lapply(seq_len(nrow(ex)), function(i) as.list(ex[i, , drop = FALSE]))
  ex_uids <- vapply(ex, function(e) .lcqc_txt1(if (is.list(e)) e$uid else e) %|na|% "", "")
  b_uids <- as.character(unlist(limits$baseline_uids))
  exclude <- which(cp$uid %in% ex_uids)
  baseline <- if (length(b_uids)) which(cp$uid %in% b_uids) else NULL
  if (frozen && is.null(baseline)) baseline <- integer()
  if (frozen && length(b_uids) && !all(b_uids %in% all_uids)) notes <- c(notes, "baseline_changed")
  sc <- lcqc_spc(cp$value, baseline = baseline, limits = if (frozen) limits else NULL, rules = rules,
                 lower = if (chart == "columns") sp$lower else NA, upper = if (chart == "columns") sp$upper else NA,
                 decimals = sp$decimals, exclude = exclude, lower_incl = sp$lower_incl, upper_incl = sp$upper_incl)
  cp <- cbind(cp, sc$points[, c("i", "baseline", "excluded", "mr", "mr_out", "rules", "ooc", "oos")])
  cap <- if (!has_spec) NULL else if (chart == "columns") sc$capability else
    lcqc_capability(pts$value, lower = sp$lower, upper = sp$upper, decimals = sp$decimals,
                    lower_incl = sp$lower_incl, upper_incl = sp$upper_incl)
  vc <- integer()
  if (chart == "columns" && nrow(cp) > 1L) {
    vl <- cp$version_label
    vc <- which(c(FALSE, !is.na(vl[-1]) & !is.na(vl[-nrow(cp)]) & vl[-1] != vl[-nrow(cp)]))
  }
  notes <- unique(c(sc$notes, if (!is.null(cap)) cap$notes, notes))
  freeze <- list(center = sc$limits$center, sigma = sc$limits$sigma, mr_bar = sc$limits$mr_bar, n = sc$limits$n,
                 baseline_uids = cp$uid[cp$baseline], excluded = ex)
  structure(list(product = list(product_id = pr$product_id, uid = pr$uid, part_number = pr$part_number, name = pr$name),
                 metric = metric, peak = peak, peak_label = info$peak_label, chart = chart, x = x, rules = rules,
                 include_failed = isTRUE(include_failed), from = d_from, to = d_to, spec = sp, spec_target = target,
                 points = cp, spc = sc,
                 limits = sc$limits, capability = cap, lots = lots, variance = attr(lots, "variance"),
                 version_changes = vc, notes = notes, freeze = freeze, n_total = n_total,
                 limits_set = if (frozen) list(set_by = .lcqc_txt1(limits$set_by), set_at = .lcqc_txt1(limits$set_at),
                                               reason = .lcqc_txt1(limits$reason))),
            class = "lcqc_control_chart")
}

#One saved chart checked and put into the stored shape (JSON version 1, spec 2.3). New charts get a uid.
.lcqc_trend_chart_norm <- function(ch, con) {
  ch <- as.list(ch)
  txt <- function(v) .lcqc_txt1(v)
  num <- function(v) suppressWarnings(as.numeric(unlist(v))[1]) %|na|% NA_real_
  metric <- txt(ch$metric)
  if (is.na(metric)) stop("A saved chart needs a 'metric'.", call. = FALSE)
  chart <- txt(ch$chart) %|na|% "columns"
  if (!chart %in% c("columns", "lots")) stop("A chart is \"columns\" or \"lots\".", call. = FALSE)
  xo <- txt(ch$x) %|na|% "date"
  if (!xo %in% c("date", "serial")) stop("'x' of a chart is \"date\" or \"serial\".", call. = FALSE)
  rules <- .lcqc_spc_rules_arg(if (is.null(ch$rules)) c(1, 2, 3) else ch$rules)
  so <- ch$spec_override
  so <- if (is.null(so) || (is.na(num(so$lower)) && is.na(num(so$upper)))) NULL else {
    lo <- num(so$lower)
    up <- num(so$upper)
    if (!is.na(lo) && !is.na(up) && lo > up) stop("The lower specification limit is above the upper one.", call. = FALSE)
    list(lower = lo, upper = up)
  }
  lim <- ch$limits
  if (!is.null(lim) && length(lim)) {
    center <- num(lim$center)
    sigma <- num(lim$sigma)
    mr_bar <- num(lim$mr_bar)
    if (is.na(sigma) && !is.na(mr_bar)) sigma <- mr_bar / .lcqc_spc_d2
    if (is.na(mr_bar) && !is.na(sigma)) mr_bar <- sigma * .lcqc_spc_d2
    n <- suppressWarnings(as.integer(num(lim$n)))
    if (!is.finite(center) || !is.finite(sigma) || sigma < 0) {
      stop("Frozen limits need a centre and a sigma (zero or more).", call. = FALSE)
    }
    if (is.na(n) || n < 8L) stop("Limits can be set only from 8 baseline points or more.", call. = FALSE)
    ex <- lim$excluded %||% list()
    if (is.data.frame(ex)) ex <- lapply(seq_len(nrow(ex)), function(i) as.list(ex[i, , drop = FALSE]))
    ex <- lapply(ex, function(e) {
      if (!is.list(e)) e <- list(uid = e)
      u <- txt(e$uid)
      if (is.na(u)) stop("An excluded point needs its 'uid'.", call. = FALSE)
      list(uid = u, reason = txt(e$reason))
    })
    lim <- list(center = center, sigma = sigma, mr_bar = mr_bar, n = n,
                baseline_uids = as.character(stats::na.omit(unlist(lim$baseline_uids))), excluded = ex,
                set_by = txt(lim$set_by), set_at = txt(lim$set_at), reason = txt(lim$reason))
  } else lim <- NULL
  list(uid = txt(ch$uid) %|na|% .lcqc_uid(con), metric = metric, peak_lineage = txt(ch$peak_lineage),
       peak2_lineage = txt(ch$peak2_lineage), chart = chart, x = xo, rules = rules,
       include_failed = if (is.null(ch$include_failed)) TRUE else isTRUE(as.logical(unlist(ch$include_failed)[1])),
       spec_override = so, limits = lim)
}

#The saved charts of a meta value (JSON) as a list of normalised charts; unreadable or empty -> list().
.lcqc_trend_charts_parse <- function(txt, con) {
  if (is.na(txt) || !nzchar(trimws(txt))) return(list())
  j <- tryCatch(jsonlite::fromJSON(txt, simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(j) || is.null(j$charts)) return(list())
  out <- lapply(j$charts, function(ch) tryCatch(.lcqc_trend_chart_norm(ch, con), error = function(e) NULL))
  Filter(Negate(is.null), out)
}

#The stored JSON of saved charts (version 1).
.lcqc_trend_charts_json <- function(charts) {
  ch <- lapply(charts, function(c) {
    c$rules <- I(as.integer(c$rules))
    if (!is.null(c$limits)) c$limits$baseline_uids <- I(as.character(c$limits$baseline_uids))
    c
  })
  as.character(jsonlite::toJSON(list(version = 1L, charts = ch), auto_unbox = TRUE, null = "null", na = "null",
                                digits = NA))
}

#The limits of a chart without who set them, to compare.
.lcqc_trend_limits_core <- function(l) if (is.null(l)) NULL else l[c("center", "sigma", "mr_bar", "n", "baseline_uids", "excluded")]

#' @title Saved control charts and frozen limits of a product
#'
#' @description Reads, or changes, the control charts saved for a product on the database, with their frozen
#' control limits. They are kept in the database's settings (meta key \code{trend:<product uid>}, JSON version 1), not
#' in a table of their own.
#'
#' @param db An open database (\code{\link{lcqc_db_open}}).
#' @param product A product (id or part number).
#' @param charts \code{NULL} to read. Otherwise one chart or a list of charts to save, merged by \code{uid} into the
#' saved ones (read, changed and written in one write transaction): a chart with a new or no \code{uid} is added, one
#' with a saved \code{uid} replaces it, \code{list(uid = "...", delete = TRUE)} removes it. A chart is
#' \code{list(uid, metric, peak_lineage, peak2_lineage, chart = "columns" | "lots", x = "date" | "serial", rules,
#' include_failed, spec_override = NULL | list(lower, upper), limits)}; \code{limits} \code{NULL} (trial limits) or
#' frozen limits \code{list(center, sigma, mr_bar, n, baseline_uids, excluded = list(list(uid, reason), ...))}, e.g.
#' the \code{freeze} element of \code{\link{lcqc_db_control_chart}} (at least 8 baseline points).
#' @param reason The reason, needed for a change (logged).
#'
#' @return \code{list(product_uid, key, version, charts)}: the saved charts after the change. Frozen limits carry
#' \code{set_by}, \code{set_at} (UTC) and \code{reason}, filled in when they are set or changed.
#'
#' @details Frozen limits stay what was set, even when a baseline analysis is later invalidated
#' (\code{\link{lcqc_db_control_chart}} then notes \code{"baseline_changed"}). Each change is logged as a
#' \code{database} event with the reason and what changed (charts added, changed, removed; limits set or cleared, with
#' their numbers). A read-only database refuses a change (\code{lcqc_db_readonly}); its charts are read and shown
#' with their saved limits.
#'
#' @seealso \code{\link{lcqc_db_control_chart}}
#' @export
#'
#' @examples
#' \dontrun{
#' db <- lcqc_db_open("LCQC Database/lcqc.sqlite")
#' cc <- lcqc_db_control_chart(db, "P-150", "Tf", list(by = "named", lineage = "3f2a..."))
#' lcqc_db_trend_charts(db, "P-150", list(metric = "Tf", peak_lineage = "3f2a...", limits = cc$freeze),
#'                      reason = "limits from the first 25 columns")
#' lcqc_db_trend_charts(db, "P-150")$charts
#' }
lcqc_db_trend_charts <- function(db, product, charts = NULL, reason = NULL) {
  .lcqc_need_db()
  key_of <- function(con) {
    pid <- .lcqc_db_find_id(con, "product", product)
    u <- .lcqc_q(con, "SELECT uid FROM product WHERE product_id = ?", pid)$uid
    list(uid = u, key = paste0("trend:", u))
  }
  read <- function(con) {
    k <- key_of(con)
    list(product_uid = k$uid, key = k$key, version = 1L,
         charts = .lcqc_trend_charts_parse(.lcqc_db_meta_get(con, k$key), con))
  }
  if (is.null(charts) || !length(charts)) return(lcqc_db_read(db, read))
  if (!is.null(names(charts)) && any(c("uid", "metric", "delete") %in% names(charts))) charts <- list(charts)
  .lcqc_db_need_reason(reason, "changing the saved control charts")
  reason <- .lcqc_db_reason(reason)
  lcqc_db_write(db, function(con, ctx) {
    k <- key_of(con)
    old <- .lcqc_trend_charts_parse(.lcqc_db_meta_get(con, k$key), con)
    cur <- old
    uids <- function() vapply(cur, `[[`, "", "uid")
    changes <- list()
    for (ch in charts) {
      ch <- as.list(ch)
      if (isTRUE(as.logical(unlist(ch$delete)[1]))) {
        u <- .lcqc_txt1(ch$uid)
        j <- match(u, uids())
        if (is.na(j)) stop("No saved chart has the uid '", u, "'.", call. = FALSE)
        cur <- cur[-j]
        changes[[length(changes) + 1L]] <- list(uid = u, action = "deleted")
        next
      }
      nc <- .lcqc_trend_chart_norm(ch, con)
      j <- match(nc$uid, uids())
      before <- if (is.na(j)) NULL else cur[[j]]
      if (!is.null(nc$limits)) {
        same <- !is.null(before) && identical(.lcqc_trend_limits_core(before$limits), .lcqc_trend_limits_core(nc$limits))
        if (same) {
          nc$limits[c("set_by", "set_at", "reason")] <- before$limits[c("set_by", "set_at", "reason")]
        } else {
          nc$limits$set_by <- ctx$login
          nc$limits$set_at <- ctx$at
          nc$limits$reason <- nc$limits$reason %|na|% reason
        }
      }
      if (identical(nc, before)) next
      act <- if (is.null(before)) "added" else "changed"
      lim_act <- if (!identical(.lcqc_trend_limits_core(before$limits), .lcqc_trend_limits_core(nc$limits))) {
        if (is.null(nc$limits)) "cleared" else "set"
      }
      changes[[length(changes) + 1L]] <- c(list(uid = nc$uid, action = act, metric = nc$metric),
                                           if (!is.null(lim_act)) list(limits = lim_act),
                                           if (identical(lim_act, "set")) nc$limits[c("center", "sigma", "mr_bar", "n")])
      if (is.na(j)) cur[[length(cur) + 1L]] <- nc else cur[[j]] <- nc
    }
    if (length(changes)) {
      .lcqc_db_meta_set(con, k$key, if (length(cur)) .lcqc_trend_charts_json(cur) else NULL)
      .lcqc_db_log(con, ctx, "database", NULL, "update", detail = list(key = k$key, charts = changes), reason = reason)
    }
    invisible(NULL)
  }, reason = reason)
  lcqc_db_read(db, read)
}
