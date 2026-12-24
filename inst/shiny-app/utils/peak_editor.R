# utils/peak_editor.R
# The peak editor of tab 4 (design/peak_editor_spec.md, sections 5.1-5.4): a modal window with its own plotly figure, in which the
# analyst moves the start and end of a group of peaks and the drop lines between fused peaks, joins and separates groups, merges,
# deletes, splits and adds peaks, with undo, redo and reset; Apply hands the edit log to the caller (tab 4 publishes
# lcqc_peak_edit(base, log), PE3). The package does every computation (lcqc_peak_edit(), lcqc_peak_edit_bounds(),
# lcqc_peak_edit_candidate() and their internal rules, R/peak_edit.R); this file only turns gestures into rows of the edit log,
# clamps and snaps a dragged limit with the package's own bounds, and draws the result. A refused edit leaves the log as it was and
# gives one message in the app language.
#
# Ported and adapted from the simdisR peak editor (simdisR: R/app_peak_editor.R and inst/app/www/peak_editor.js; copied, not shared).
# The browser side is www/js/lcqc-peak-editor.js (no words of its own: every text comes from here) with www/lcqc-peak-editor.css.
#
# Protocol (spec 5.4). The browser sends ONE input, <ns>-ev = {type, ..., seq, gen, nonce} (event priority). 'gen' is the
# generation of the view the gesture was made on (every update carries it; it changes whenever the peaks change): a move, a
# command, or a selection of a handle or a peak by its number made on an older view is not applied (its numbers may now name another
# handle or peak; the server says so and sends the current state back). Every event the server does not act on is answered with
# the current state.
#   move   {handle: "start:<g>" | "end:<g>" | "drop:<p>", x, px, join}  a handle dragged and released: x the pointer's time (not
#          clamped), px the time of one pixel, join TRUE when an end was dragged onto the next group's start (or a start onto the
#          previous group's end)
#   select {x} | {handle} | {peak} | {}                               a click: in a peak's range, on a handle, on a label; {} clears
#   cmd    {name: "delete" | "merge" | "separate" | "join" | "split" | "add", side: "left" | "right", x}  a toolbar button or a
#          right-click menu item (x: where the menu was opened; the peak there is selected first)
#   mode   {name: "select" | "split" | "add" | "draw"}
#   split  {x, px}    add {x, xmin, xmax}    draw {x0, x1, px}       (each only in its own mode; the right-click menu sends cmd)
#   undo, redo, reset, refresh (the integration preview), apply {reason}, cancel, redetect
#   snap {on}  auto {on}  nudge {dir: -1 | 1, steps | big}  dlg {choice}       dlg: a button of the editor's own dialog; nudge:
#          'steps' points (the browser adds up the arrow keys pressed while one nudge is on its way), else 1 (big: 10)
# While the editor's own dialog is shown only dlg, snap and auto count; cancel then answers the dialog with "cancel".
# The server answers with the custom message "lcqc-pe-update" {plot, seq, gen, traces, shapes, sel, active, mode, snap, auto, ro,
# view, ui} (see .pe_payload()), applied in place with Plotly.restyle/relayout (the zoom stays).
#
# The figure's traces, in a fixed order (the browser addresses them by number; every trace is present even when empty):
.pe_traces <- c(signal = 0L, baselines = 1L, skims = 2L, fill = 3L, fill_sel = 4L, edited = 5L, auto = 6L, labels = 7L, tops = 8L,
                gesture = 9L)

# Colours of the editor
.pe_col <- c(trace = "#1f2d3d", baseline = "#c0392b", skim = "#8e44ad", fill = "rgba(31,119,180,0.18)",
             fill_sel = "rgba(31,119,180,0.42)", edited = "#e67e22", auto = "#9aa0a6", handle = "#2c3e50",
             active = "#d35400", selected = "#1f77b4", top = "#2b8cbe", join = "#16a085")

# The split-peak warning thresholds of a merge (spec 4.4, Q8): the package's constants
.pe_split_ht <- function() tryCatch(lcqc:::.PE_SPLIT_HT, error = function(e) 0.10)
.pe_split_valley <- function() tryCatch(lcqc:::.PE_SPLIT_VALLEY, error = function(e) 0.50)

.pe_or <- function(a, b) if (is.null(a) || !length(a)) b else a

# The integration preview runs at once after an edit (no delay) when the last full integration of the round took at most this many
# seconds: on an ordinary chromatogram the figure never shows the straight-line stand-in between an edit and its integration
.pe_sync_secs <- 0.15

# The value of an argument of the module that may be given as a reactive (or a function without arguments) or as a value
.pe_val <- function(x) if (shiny::is.reactive(x) || is.function(x)) x() else x

# A number of an event (NA when it is missing or not a finite number)
.pe_evnum <- function(ev, k) {
  z <- suppressWarnings(as.numeric(ev[[k]]))
  if (length(z) == 1 && is.finite(z)) z else NA_real_
}

# The 'results' element of a detection result (given whole or as its results)
.pe_res <- function(det) if (is.list(det) && is.list(det[["results"]])) det[["results"]] else det

# The index of the data point nearest to each time 'x' (the earlier one on a tie, as the package's .pe_idx())
.pe_ix <- function(tt, x) {
  j <- findInterval(x, tt, all.inside = TRUE)
  as.integer(ifelse(abs(tt[j + 1] - x) < abs(x - tt[j]), j + 1, j))
}

# ---- numbers and words ----------------------------------------------------------------------------------------------------------

# The decimal mark of the app language (a comma in Russian and Turkish, as the tables of the app show numbers there)
.pe_dec <- function(lang) if (isTRUE(lang %in% c("ru", "tr"))) "," else "."

# A number as text with 'd' decimals (d = NA: as the detection's information writes it, .info_num()), with the decimal mark of
# 'lang'; a whole number stays whole; NA or Inf as "-"
.pe_num <- function(x, d = NA, lang = "en") {
  vapply(as.numeric(x), function(v) {
    if (!is.finite(v)) return("-")
    s <- if (!is.na(d)) formatC(v, format = "f", digits = d) else if (v == round(v) && abs(v) < 1e9) format(v, scientific = FALSE)
         else lcqc:::.info_num(v)
    if (.pe_dec(lang) == ",") sub(".", ",", s, fixed = TRUE) else s
  }, character(1))
}

# The kind of each value of a message template: "t" (a retention time: followed by " min", or joined by " and ", " to " or a dash
# to a time that is) or "n" (a peak number, an S/N ratio, a row number). The refusal keys of the package hold only numbers (spec 4.13),
# so the kind of a value is read from its template.
.pe_arg_kinds <- function(key) {
  parts <- strsplit(paste0(key, "\001"), "%s", fixed = TRUE)[[1]]
  n <- length(parts) - 1L
  if (n < 1) return(character(0))
  after <- sub("\001$", "", parts[-1])
  k <- ifelse(startsWith(after, " min"), "t", "n")
  if (n > 1) for (i in (n - 1):1) if (k[i] == "n" && grepl("^( and | to |–|-)$", after[i]) && k[i + 1] == "t") k[i] <- "t"
  k
}

# A message template 'key' translated with 'tr' and filled with the values 'args': times with 'tdig' decimals, other numbers as the
# detection's information writes them, both with the decimal mark of 'lang'. A translation that lost a '%s' falls back to English.
.pe_say <- function(key, args = list(), tr = identity, lang = "en", tdig = 2L) {
  k <- .pe_arg_kinds(key)
  vals <- if (length(args)) vapply(seq_along(args), function(i) {
    v <- args[[i]]
    if (is.numeric(v)) paste(.pe_num(v, if (isTRUE(k[i] == "t")) tdig else NA, lang), collapse = ", ") else paste(as.character(v), collapse = ", ")
  }, character(1)) else character(0)
  tk <- tr(key)
  if (length(.pe_arg_kinds(tk)) != length(vals)) tk <- key
  if (!length(vals)) return(tk)
  do.call(sprintf, c(list(gsub("%(?!s)", "%%", tk, perl = TRUE)), as.list(vals)))
}

# The text of a refusal (a condition of class lcqc_peak_edit_error, or a list with key and args, as lcqc_peak_edit_candidate()
# returns it) in the app language; times with the decimals of the refusal (its 'tdigits'), else 'tdig'
.pe_refusal <- function(e, tr, lang, tdig) {
  td <- suppressWarnings(as.integer(e$tdigits))
  if (!length(td) || is.na(td)) td <- tdig
  .pe_say(e$key, .pe_or(e$args, list()), tr, lang, td)
}

# ---- what the editor shows of a result ------------------------------------------------------------------------------------------

# The view of a detection result (edited or not) 'det': the trace, the peaks, the groups and where each handle may go (the bounds of
# the package, .pe_bounds_idx(), the rule lcqc_peak_edit() validates with; the split ranges, .pe_split_idx()), all as indices of the
# chromatogram. One context of the package (.pe_ctx) serves every bound, so a view of 200 peaks on 90 000 points costs milliseconds.
.pe_view <- function(det) {
  r <- .pe_res(det)
  ctx <- lcqc:::.pe_ctx(r, NULL)
  pe <- r[["Peak_Extents"]]
  pk <- lcqc:::.pe_state(pe)$pk
  np <- nrow(pe); n <- ctx$n
  s <- as.integer(pe$ind_starts); e <- as.integer(pe$ind_ends); a <- as.integer(pe$ind_finmax)
  first <- if (np) c(TRUE, e[-np] != s[-1]) else logical(0)
  last <- if (np) c(e[-np] != s[-1], TRUE) else logical(0)
  grp <- cumsum(first)
  G <- if (np) max(grp) else 0L
  gi1 <- which(first); gi2 <- which(last)
  bidx <- function(i, kind) as.integer(lcqc:::.pe_bounds_idx(pk, n, i, kind))
  b_start <- if (G) t(vapply(gi1, bidx, integer(2), kind = "start")) else matrix(integer(0), 0, 2)
  b_end <- if (G) t(vapply(gi2, bidx, integer(2), kind = "end")) else matrix(integer(0), 0, 2)
  b_drop <- matrix(NA_integer_, np, 2)
  for (i in which(!last)) b_drop[i, ] <- bidx(i, "drop")
  sp <- matrix(NA_integer_, np, 4)
  for (i in seq_len(np)) {
    m <- lcqc:::.pe_split_idx(s[i], e[i], a[i])
    if (m[1, 1] <= m[1, 2]) sp[i, 1:2] <- m[1, ]
    if (m[2, 1] <= m[2, 2]) sp[i, 3:4] <- m[2, ]
  }
  col <- function(nm, def) if (nm %in% names(pe)) pe[[nm]] else rep(def, np)
  list(res = r, ctx = ctx, t = ctx$t, y = ctx$csig, ys = ctx$ssig, n = n, dt = ctx$dt, tdig = ctx$tdig, np = np,
       s = s, e = e, a = a, first = first, last = last, grp = grp, G = G, gi1 = gi1, gi2 = gi2,
       b_start = b_start, b_end = b_end, b_drop = b_drop, split = sp,
       ptype = as.character(col("ptype", NA)), lb = as.character(col("lb_type", NA)), rb = as.character(col("rb_type", NA)),
       edit = as.character(col("edit", NA)), name = as.character(col("Compound", NA)),
       target = is.list(r[["Target_Peaks"]]), edited = is.list(r[["Peak_Edits"]]))
}

# The peak of a handle of view 'v' ('kind' "start", "end" or "drop", 'num' its number: a group for a start or an end, a peak for a
# drop line): the group's first or last peak, or the peak left of the drop line; NA when the view has no such handle (a number
# from an older view, a drop line that is now a group's end)
.pe_handle_peak <- function(v, kind, num) {
  num <- suppressWarnings(as.integer(num))
  if (length(num) != 1 || is.na(num) || num < 1 || length(kind) != 1 || is.na(kind)) return(NA_integer_)
  if (kind == "start" && num <= v$G) return(as.integer(v$gi1[num]))
  if (kind == "end" && num <= v$G) return(as.integer(v$gi2[num]))
  if (kind == "drop" && num < v$np && !v$last[num]) return(num)
  NA_integer_
}

# The peak of view 'v' at time 'x' (its start and end enclose x; at a shared limit the one with the nearer top), or NA
.pe_peak_at <- function(v, x, strict = FALSE) {
  if (!is.finite(x) || !v$np) return(NA_integer_)
  k <- .pe_ix(v$t, x)
  i <- if (strict) which(v$s < k & v$e > k) else which(v$s <= k & v$e >= k)
  if (!length(i)) return(NA_integer_)
  i[which.min(abs(v$a[i] - k))]
}

# Snapping (spec 5.3). A drop line dropped at index 'k' goes, within its bounds 'bnd' (c(lo, hi)), to the lowest point of the
# smoothed signal within 'w' points (6 px) of where it was dropped.
.pe_snap_drop <- function(v, k, bnd, w) {
  k0 <- min(max(k, bnd[1]), bnd[2])
  rg <- max(bnd[1], k0 - w):min(bnd[2], k0 + w)
  rg[which.min(v$ys[rg])]
}
# A split line clicked at index 'k' inside peak 'i' goes to the lowest valley (a local minimum of the smoothed signal: lower than both
# neighbouring points) within 'w' points; on a flank, with no valley there, it stays where it was clicked.
.pe_snap_split <- function(v, i, k, w) {
  lo <- max(v$s[i] + 1L, k - w); hi <- min(v$e[i] - 1L, k + w)
  if (lo > hi) return(k)
  rg <- lo:hi
  vl <- rg[v$ys[rg] < v$ys[rg - 1L] & v$ys[rg] < v$ys[rg + 1L]]
  if (length(vl)) vl[which.min(v$ys[vl])] else k
}
# The ends of a drawn baseline, in order: an end within 'tol' (6 px, in time) of a group's outer limit goes onto it (the start of
# the new peak onto a group's end, its end onto a group's start), so that the new peak shares that limit and fuses with the group
.pe_draw_ends <- function(v, x0, x1, tol) {
  if (x0 > x1) { z <- x0; x0 <- x1; x1 <- z }
  if (v$G) {
    ge <- v$t[v$e[v$gi2]]; gs <- v$t[v$s[v$gi1]]
    d0 <- abs(ge - x0); if (min(d0) <= tol) x0 <- ge[which.min(d0)]
    d1 <- abs(gs - x1); if (min(d1) <= tol) x1 <- gs[which.min(d1)]
  }
  c(x0, x1)
}

# The baselines the integration will draw: chrom_skim() with tab 5's settings 'ia' (list(method, skim, dyson, crit_w); spec 5.2),
# as data for the figure (group baselines, skim lines, the baseline under each data point) and the live table (peak, RT, area,
# area %, height, integration type). Returns NULL (with the error as attribute) when the integration fails.
.pe_skim <- function(det, ia) {
  ia <- .pe_integ_args(ia)
  t0 <- proc.time()[["elapsed"]]
  sk <- tryCatch({
    o <- NULL
    invisible(utils::capture.output(o <- suppressWarnings(suppressMessages(
      chrom_skim(det, method = ia$method, skim = ia$skim, dyson = ia$dyson, crit_w = ia$crit_w, plotset = "none")))))
    o
  }, error = function(e) structure(list(), error = conditionMessage(e)))
  secs <- proc.time()[["elapsed"]] - t0
  if (!length(sk)) return(structure(list(secs = secs, ok = FALSE), error = attr(sk, "error")))
  r <- .pe_res(det); n <- nrow(r$Chromatogram)
  gb <- sk$grp_bln; ib <- sk$indiv_bln; ir <- sk$integ_res
  bl_at <- rep(NA_real_, n)
  if (is.data.frame(gb) && nrow(gb)) bl_at[gb$ind] <- gb$bline
  brk <- function(d, by, xcol, ycol) {
    if (!is.data.frame(d) || !nrow(d)) return(list(x = NA_real_, y = NA_real_))
    sp <- split(seq_len(nrow(d)), d[[by]])
    list(x = unlist(lapply(sp, function(k) c(d[[xcol]][k], NA)), use.names = FALSE),
         y = unlist(lapply(sp, function(k) c(d[[ycol]][k], NA)), use.names = FALSE))
  }
  bl <- brk(gb, "group", "x", "bline")
  skl <- list(x = NA_real_, y = NA_real_)
  if (is.data.frame(ib) && nrow(ib)) {
    sk_rows <- ib[!ib$type %in% "PD", , drop = FALSE]
    if (nrow(sk_rows)) {
      sk_rows$yy <- sk_rows$y + bl_at[sk_rows$ind]
      skl <- brk(sk_rows, "combo_id", "x", "yy")
    }
  }
  pa <- as.numeric(ir$pa)
  tab <- data.frame(peak = as.integer(ir$peak), rt = as.numeric(ir$apex_rt), area = pa,
                    pct = if (isTRUE(sum(pa, na.rm = TRUE) > 0)) 100 * pa / sum(pa, na.rm = TRUE) else NA_real_,
                    height = as.numeric(ir$pk_ht), type = as.character(ir$integ_type), stringsAsFactors = FALSE)
  list(ok = TRUE, full = TRUE, bl = bl, skim = skl, bl_at = bl_at, table = tab, secs = secs, ia = ia)
}

# A fast stand-in for .pe_skim() on long chromatograms (spec 4.9): straight group baselines between the group's start and end on
# the trace (the line the detection measures heights from), drop lines, and trapezoid areas above them. Marked full = FALSE.
.pe_quick <- function(v) {
  n <- v$n; bl_at <- rep(NA_real_, n)
  bx <- numeric(0); by <- numeric(0)
  area <- rep(NA_real_, v$np); ht <- rep(NA_real_, v$np)
  for (g in seq_len(v$G)) {
    i1 <- v$gi1[g]; i2 <- v$gi2[g]; s <- v$s[i1]; e <- v$e[i2]
    k <- s:e
    b <- if (e > s) v$y[s] + (v$y[e] - v$y[s]) * (v$t[k] - v$t[s]) / (v$t[e] - v$t[s]) else rep(v$y[s], length(k))
    bl_at[k] <- b
    bx <- c(bx, v$t[s], v$t[e], NA); by <- c(by, v$y[s], v$y[e], NA)
  }
  for (i in seq_len(v$np)) {
    k <- v$s[i]:v$e[i]
    h <- pmax(v$y[k] - bl_at[k], 0)
    area[i] <- if (length(k) > 1) sum(diff(v$t[k]) * (h[-1] + h[-length(h)]) / 2) else 0
    ht[i] <- v$y[v$a[i]] - bl_at[v$a[i]]
  }
  pa <- area
  tab <- data.frame(peak = seq_len(v$np), rt = v$t[v$a], area = pa,
                    pct = if (isTRUE(sum(pa, na.rm = TRUE) > 0)) 100 * pa / sum(pa, na.rm = TRUE) else NA_real_,
                    height = ht, type = ifelse(v$first & v$last, "B", "PD"), stringsAsFactors = FALSE)
  list(ok = TRUE, full = FALSE, bl = list(x = if (length(bx)) bx else NA_real_, y = if (length(by)) by else NA_real_),
       skim = list(x = NA_real_, y = NA_real_), bl_at = bl_at, table = tab, secs = 0)
}

# Tab 5's integration settings as chrom_skim() arguments (method, skim, dyson, crit_w), with the app's defaults where one is missing
# (pdrop, 10, 10, "auto": config integ.*; spec 5.2). PE3 passes lcqc_integ_args(input, config) of tab 5.
.pe_integ_args <- function(ia) {
  ia <- if (is.list(ia)) ia else list()
  cw <- ia$crit_w
  if (is.null(cw) || (length(cw) == 1 && is.na(cw))) cw <- "auto"
  list(method = as.character(.pe_or(ia$method, "pdrop"))[1], skim = suppressWarnings(as.numeric(.pe_or(ia$skim, 10)))[1],
       dyson = suppressWarnings(as.numeric(.pe_or(ia$dyson, 10)))[1], crit_w = if (identical(cw, "auto")) "auto" else suppressWarnings(as.numeric(cw))[1])
}

# The words of an integration method (the keys of tab 5)
.pe_method_word <- c(pdrop = "Perpendicular Drop", tskim = "Tangent Skim", exskim = "Exponential Skim", gskim = "Gaussian Skim")

# A polygon per peak (NA-separated, at most 'maxp' points per peak), between the trace and the baseline under it ('bl_at'; the
# straight group line where it is missing), for the peaks 'rows' of view 'v': fill = "toself" closes each
.pe_polys <- function(v, rows, bl_at, maxp = 240) {
  px <- list(); py <- list()
  for (i in rows) {
    k <- v$s[i]:v$e[i]
    if (length(k) < 2) next
    if (length(k) > maxp) k <- unique(round(seq(v$s[i], v$e[i], length.out = maxp)))
    b <- bl_at[k]
    if (anyNA(b)) {
      g <- v$grp[i]; s <- v$s[v$gi1[g]]; e <- v$e[v$gi2[g]]
      lin <- if (e > s) v$y[s] + (v$y[e] - v$y[s]) * (v$t[k] - v$t[s]) / (v$t[e] - v$t[s]) else rep(v$y[s], length(k))
      b[is.na(b)] <- lin[is.na(b)]
    }
    yy <- v$y[k]
    px[[length(px) + 1L]] <- c(v$t[k], rev(v$t[k]), NA)
    py[[length(py) + 1L]] <- c(yy, rev(pmin(yy, b)), NA)
  }
  if (!length(px)) return(list(x = NA_real_, y = NA_real_))
  list(x = unlist(px), y = unlist(py))
}

# The handles (shapes "pe:start:<g>", "pe:end:<g>", "pe:drop:<p>"): upright bars at the limits, at least 8 % of the plot height
# (spec 5.2). A group's start and end sit on the trace (a baseline end always lies there); a drop line runs from the baseline under
# it up to the trace. 'sel' the selected peak, 'act' the active handle ("start:<g>" ...), 'ro' read-only (no handles to take).
.pe_shapes <- function(v, bl_at, sel = NA, act = NULL, yr = NULL) {
  if (!v$np) return(list())
  if (is.null(yr)) yr <- range(v$y, na.rm = TRUE)
  hh <- 0.08 * diff(yr); if (!is.finite(hh) || hh <= 0) hh <- 1
  sh <- list()
  bar <- function(name, k, y0, y1, on, ac) list(type = "line", xref = "x", yref = "y", name = name, x0 = v$t[k], x1 = v$t[k],
                                                y0 = y0, y1 = y1, editable = FALSE, layer = "above",
                                                line = list(color = if (ac) .pe_col[["active"]] else if (on) .pe_col[["selected"]] else .pe_col[["handle"]],
                                                            width = if (ac) 4 else if (on) 3.5 else 2.5))
  selg <- if (!is.na(sel) && sel <= v$np) v$grp[sel] else NA
  for (g in seq_len(v$G)) {
    k1 <- v$s[v$gi1[g]]; k2 <- v$e[v$gi2[g]]
    on <- isTRUE(selg == g)
    sh[[length(sh) + 1L]] <- bar(paste0("pe:start:", g), k1, v$y[k1] - hh / 2, v$y[k1] + hh / 2, on, identical(act, paste0("start:", g)))
    sh[[length(sh) + 1L]] <- bar(paste0("pe:end:", g), k2, v$y[k2] - hh / 2, v$y[k2] + hh / 2, on, identical(act, paste0("end:", g)))
  }
  for (i in which(!v$last)) {
    k <- v$e[i]
    b <- bl_at[k]
    if (!is.finite(b)) {
      g <- v$grp[i]; s <- v$s[v$gi1[g]]; e <- v$e[v$gi2[g]]
      b <- v$y[s] + (v$y[e] - v$y[s]) * (v$t[k] - v$t[s]) / (v$t[e] - v$t[s])
    }
    on <- isTRUE(sel == i || sel == i + 1)
    sh[[length(sh) + 1L]] <- bar(paste0("pe:drop:", i), k, b, max(v$y[k], b + hh), on, identical(act, paste0("drop:", i)))
  }
  sh
}

# The label of each peak: its number, "4*" when edited by hand (not when only re-measured), and its priority for the label thinning
# of the browser (0 = always: selected, edited, named; 1: a peak the Target mode kept; 2: the others)
.pe_labels <- function(v, sel = NA) {
  ed <- !is.na(v$edit) & v$edit != "recomputed"
  txt <- paste0(seq_len(v$np), ifelse(ed, "*", ""))
  prio <- ifelse(ed | !is.na(v$name) | seq_len(v$np) %in% sel, 0L, if (v$target) 1L else 2L)
  list(text = txt, prio = as.integer(prio))
}

# The data of the editor's traces (apart from the signal, which is sent once), its shapes and the peaks for the browser: what a
# "lcqc-pe-update" message carries and what .pe_plot() draws. 'pv' the preview (.pe_skim or .pe_quick), 'auto' the automatic
# integration (list(x, y) of the grey lines, or NULL), 'tops' the suggested tops (times; shown in Add mode), 'sel' the selected peak,
# 'act' the active handle.
.pe_payload <- function(v, pv, sel = NA, act = NULL, auto = NULL, tops = NULL, yr = NULL) {
  a <- function(z) as.list(z)
  bl_at <- if (!is.null(pv$bl_at)) pv$bl_at else rep(NA_real_, v$n)
  # (what a message carries stays small on long chromatograms: about 12 000 points of shaded areas in all, at most 240 per peak, and
  # the coordinates rounded to what a pixel can show; the handles and bounds keep the exact times of the data points)
  maxp <- max(24L, min(240L, as.integer(floor(12000 / max(1L, v$np)))))
  rd <- function(z) list(x = round(z$x, v$tdig + 2L), y = signif(z$y, 6))
  fill <- rd(.pe_polys(v, seq_len(v$np), bl_at, maxp))
  fsel <- if (!is.na(sel) && sel <= v$np) rd(.pe_polys(v, sel, bl_at)) else list(x = NA_real_, y = NA_real_)
  ed <- which(!is.na(v$edit) & v$edit != "recomputed")
  thin <- function(i) { k <- v$s[i]:v$e[i]; if (length(k) > maxp) unique(round(seq(v$s[i], v$e[i], length.out = maxp))) else k }
  eo <- if (length(ed)) rd(list(x = unlist(lapply(ed, function(i) c(v$t[thin(i)], NA))),
                                y = unlist(lapply(ed, function(i) c(v$y[thin(i)], NA))))) else list(x = NA_real_, y = NA_real_)
  lab <- .pe_labels(v, sel)
  tp <- if (length(tops)) {
    kk <- .pe_ix(v$t, tops)
    inside <- vapply(kk, function(k) any(v$s <= k & v$e >= k), logical(1))
    kk <- kk[!inside]
    if (length(kk)) list(x = v$t[kk], y = v$y[kk]) else list(x = NA_real_, y = NA_real_)
  } else list(x = NA_real_, y = NA_real_)
  tm <- function(k) v$t[k]
  # (where each handle may go, as times: the browser holds a dragged handle there; for an end, 'nx' the next group's start, where a
  # drag joins the groups, for a start 'pv' the previous group's end)
  bounds <- list()
  for (g in seq_len(v$G)) {
    i1 <- v$gi1[g]; i2 <- v$gi2[g]
    bs <- list(lo = tm(v$b_start[g, 1]), hi = tm(v$b_start[g, 2]))
    if (g > 1) bs$pv <- tm(v$e[v$gi2[g - 1]])
    be <- list(lo = tm(v$b_end[g, 1]), hi = tm(v$b_end[g, 2]))
    if (g < v$G) be$nx <- tm(v$s[v$gi1[g + 1]])
    bounds[[paste0("start:", g)]] <- bs; bounds[[paste0("end:", g)]] <- be
  }
  for (i in which(!v$last)) bounds[[paste0("drop:", i)]] <- list(lo = tm(v$b_drop[i, 1]), hi = tm(v$b_drop[i, 2]))
  sp <- lapply(seq_len(v$np), function(i) as.list(ifelse(is.na(v$split[i, ]), NA, v$t[pmax(1, v$split[i, ])])))
  list(
    traces = list(baselines = rd(pv$bl), skims = rd(pv$skim), fill = fill, fill_sel = fsel, edited = eo,
                  auto = if (is.null(auto)) list(x = NA_real_, y = NA_real_) else rd(auto),
                  labels = list(x = v$t[v$a], y = v$y[v$a], text = lab$text, prio = lab$prio, customdata = seq_len(v$np)),
                  tops = tp, gesture = list(x = NA_real_, y = NA_real_)),
    shapes = .pe_shapes(v, bl_at, sel, act, yr),
    view = list(p = a(seq_len(v$np)), s = a(v$t[v$s]), e = a(v$t[v$e]), apex = a(v$t[v$a]), g = a(v$grp), first = a(v$first),
                last = a(v$last), split = sp, bounds = bounds,
                gs = a(if (v$G) v$t[v$s[v$gi1]] else numeric(0)), ge = a(if (v$G) v$t[v$e[v$gi2]] else numeric(0))))
}

# The figure: plot_ly() (not ggplotly), the traces in the order of .pe_traces, each with uid "pe-<name>", the shapes, the zoom kept
# across updates of the same chromatogram and base (uirevision), no layout transition (simdisR 74ce94e); the browser script attaches
# on render with 'cfg' (plot and event ids, mode, snap, words of the menus, the payload's view).
.pe_plot <- function(v, pl, cfg, tr = identity, lang = "en", uirev = "pe") {
  sig <- list(x = v$t, y = v$y)
  if (v$n > 60000) {
    # min/max thinning: the highest and lowest point of each bucket, so that no peak top is lost
    nb <- 30000; b <- ceiling(seq_len(v$n) / ceiling(v$n / nb))
    k <- sort(unique(c(tapply(seq_len(v$n), b, function(i) i[which.max(v$y[i])]), tapply(seq_len(v$n), b, function(i) i[which.min(v$y[i])]))))
    sig <- list(x = v$t[k], y = v$y[k])
  }
  # (rounded to what a pixel can show: the widget's JSON is written with up to 50 digits, slow and large for 90 000 points)
  sig <- list(x = round(sig$x, v$tdig + 1L), y = signif(sig$y, 6))
  yr <- range(v$y, na.rm = TRUE); yr <- yr + c(-0.04, 0.12) * diff(yr)
  # (the plot is built with two points of the signal and gets the whole signal afterwards: plotly would also keep it in the widget's
  # 'attrs' and write a hover setting per point, three times the JSON)
  p <- plotly::plot_ly(type = "scattergl", mode = "lines", x = sig$x[1:2], y = sig$y[1:2], name = tr("Signal"),
                       line = list(color = .pe_col[["trace"]], width = 1), hoverinfo = "x+y", showlegend = FALSE)
  p <- plotly::layout(p, shapes = pl$shapes, xaxis = list(title = tr("Retention Time (min)"), zeroline = FALSE),
                      yaxis = list(title = tr("Signal"), range = yr, zeroline = FALSE), dragmode = "zoom", hovermode = "closest",
                      margin = list(l = 60, r = 15, t = 10, b = 45), uirevision = uirev, showlegend = FALSE)
  p <- plotly::config(p, displaylogo = FALSE, locale = if (isTRUE(lang %in% c("ru", "tr"))) lang else "en",
                      modeBarButtonsToRemove = c("select2d", "lasso2d", "autoScale2d", "toggleSpikelines"))
  b <- plotly::plotly_build(p)
  t <- pl$traces
  # (I(): a vector stays an array in JSON whatever its length, without the cost of a list of scalars)
  a <- function(z) I(as.vector(z))
  more <- list(
    list(type = "scatter", mode = "lines", x = a(t$baselines$x), y = a(t$baselines$y), line = list(color = .pe_col[["baseline"]], width = 1.5), hoverinfo = "skip"),
    list(type = "scatter", mode = "lines", x = a(t$skims$x), y = a(t$skims$y), line = list(color = .pe_col[["skim"]], width = 1.5, dash = "dot"), hoverinfo = "skip"),
    list(type = "scatter", mode = "lines", x = a(t$fill$x), y = a(t$fill$y), fill = "toself", fillcolor = .pe_col[["fill"]], line = list(width = 0), hoverinfo = "skip"),
    list(type = "scatter", mode = "lines", x = a(t$fill_sel$x), y = a(t$fill_sel$y), fill = "toself", fillcolor = .pe_col[["fill_sel"]], line = list(width = 0), hoverinfo = "skip"),
    list(type = "scatter", mode = "lines", x = a(t$edited$x), y = a(t$edited$y), line = list(color = .pe_col[["edited"]], width = 2.5), hoverinfo = "skip"),
    list(type = "scatter", mode = "lines", x = a(t$auto$x), y = a(t$auto$y), line = list(color = .pe_col[["auto"]], width = 1.5, dash = "dash"),
         hoverinfo = "skip", visible = isTRUE(cfg$auto)),
    list(type = "scatter", mode = "markers+text", x = a(t$labels$x), y = a(t$labels$y), text = a(t$labels$text), customdata = a(t$labels$customdata),
         meta = a(t$labels$prio), textposition = "top center", cliponaxis = FALSE, textfont = list(size = 12, color = .pe_col[["trace"]]),
         marker = list(color = .pe_col[["selected"]], size = 7), hovertemplate = paste0(tr("Peak"), " %{text}<br>%{x:.3f} min<extra></extra>")),
    list(type = "scatter", mode = "markers", x = a(t$tops$x), y = a(t$tops$y), marker = list(symbol = "circle-open", size = 12, color = .pe_col[["top"]], line = list(width = 2)),
         visible = identical(cfg$mode, "add"), hovertemplate = "%{x:.3f} min<extra></extra>"),
    list(type = "scatter", mode = "lines", x = list(NA), y = list(NA), line = list(color = .pe_col[["active"]], width = 2, dash = "dash"), hoverinfo = "skip"))
  more <- lapply(more, function(z) c(z, list(showlegend = FALSE, xaxis = "x", yaxis = "y")))
  s1 <- b$x$data[[1]]
  s1$x <- sig$x; s1$y <- sig$y; s1$hoverinfo <- "x+y"
  b$x$data <- c(list(s1), more)
  for (k in seq_along(b$x$data)) b$x$data[[k]]$uid <- paste0("pe-", names(.pe_traces)[k])
  htmlwidgets::onRender(b, "function(el, x, cfg){ if (window.lcqcPE) window.lcqcPE.attach(el, cfg); }", data = cfg)
}

# ---- the user interface ---------------------------------------------------------------------------------------------------------

# The editor's script and style (www/js/lcqc-peak-editor.js, www/lcqc-peak-editor.css), carried by the modal; the version includes
# the later modification time of the script and the style, so that a browser never keeps an old copy (simdisR pitfall 12)
.pe_dep <- function() {
  www <- system.file("shiny-app", "www", package = "lcqc")
  mt <- suppressWarnings(max(as.integer(file.mtime(file.path(www, c("js/lcqc-peak-editor.js", "lcqc-peak-editor.css")))), na.rm = TRUE))
  if (!is.finite(mt)) mt <- NA_integer_
  htmltools::htmlDependency("lcqc-peak-editor", paste0(as.character(utils::packageVersion("lcqc")), ".", if (is.na(mt)) 0L else mt),
                            src = c(file = www), script = "js/lcqc-peak-editor.js", stylesheet = "lcqc-peak-editor.css",
                            all_files = FALSE)
}

# The modal window of the editor (spec 5.1): the hint line, the toolbar (role "toolbar"; each button's title names its key), the
# figure with the editor's own dialog over it, the live table beside it, the caption naming the integration, the selected peak and
# the edits in words; in the footer the reason, Cancel and Apply. 'ns' the module's namespace; 'tr' translates; 'ro' read-only
# (no edit tools, no Apply); 'reason' the reason prefilled; 'reason_required' whether the reason must be given (a database is
# connected); 'redetect' whether to offer "Detect again" (read-only, base not available).
.pe_modal <- function(ns, tr, title, ro = FALSE, reason = "", reason_required = FALSE, redetect = FALSE) {
  plot <- ns("plot")
  btn <- function(act, val, icon, key, kbd = NULL, cls = "", lab = NULL)
    shiny::tags$button(type = "button", class = paste("btn btn-sm btn-outline-secondary pe-btn", cls),
                       `data-pe` = plot, `data-pe-act` = act, `data-pe-val` = val,
                       title = paste0(tr(key), if (!is.null(kbd)) paste0(" (", kbd, ")")), `aria-label` = tr(key),
                       shiny::icon(icon), if (!is.null(lab)) shiny::tags$span(class = "pe-btn-lab", tr(lab)))
  grp <- function(...) shiny::div(class = "btn-group btn-group-sm", role = "group", ...)
  modes <- grp(btn("mode", "select", "arrow-pointer", "Select a peak or a limit; drag a limit sideways to move it", "Esc", "active", "Select"),
               btn("mode", "split", "scissors", "Split a peak: click inside it where the drop line should go (it snaps to the valley)", lab = "Split"),
               btn("mode", "add", "circle-plus", "Add a peak: click near its top; its start and end go to the valleys either side", lab = "Add a peak"),
               btn("mode", "draw", "pen", "Draw a baseline: drag from where the peak starts to where it ends", lab = "Draw a baseline"))
  cmds <- grp(btn("cmd", "delete", "trash", "Delete the selected peak", "Del", "pe-need-sel"),
              btn("cmd", "merge:left", "angles-left", "Merge with the left neighbour (the taller top survives)", cls = "pe-need-sel"),
              btn("cmd", "merge:right", "angles-right", "Merge with the right neighbour (the taller top survives)", cls = "pe-need-sel"),
              btn("cmd", "separate:right", "arrows-left-right-to-line", "Separate baselines (valley to valley) at the right boundary of the selected peak", cls = "pe-need-sel"),
              btn("cmd", "join:right", "link", "Join with the next group (one common baseline)", cls = "pe-need-sel"))
  hist <- grp(btn("undo", "", "rotate-left", "Undo", "Ctrl+Z"), btn("redo", "", "rotate-right", "Redo", "Ctrl+Y"),
              btn("reset", "", "arrows-rotate", "Reset to the automatic detection (can be undone)"))
  togg <- grp(btn("snap", "", "magnet", "Snap drop lines to the valley", cls = "active pe-snap"),
              btn("auto", "", "eye", "Show automatic integration", cls = "pe-auto", lab = "Automatic"))
  bar <- shiny::div(class = "pe-toolbar", role = "toolbar", `aria-label` = tr("Peak editor tools"),
                    if (!ro) modes, if (!ro) cmds, if (!ro) hist, togg)
  body <- shiny::div(class = paste("pe-card", if (ro) "pe-ro"), `data-pe` = plot, tabindex = "-1",
    shiny::div(class = "pe-hint-line",
               tr("Baseline ends follow the trace; move them sideways. Delete removes a peak; Exclude (Manual Peak Filtering) keeps the integration and leaves a peak out of the results.")),
    if (ro) shiny::div(class = "alert alert-warning pe-ro-note",
                       tr("These edits were made on a detection result that is not available any more. The editor shows them read-only; run the detection again to edit the peaks.")),
    bar,
    shiny::div(class = "pe-main",
               shiny::div(class = "pe-fig", plotly::plotlyOutput(plot, height = "470px"), shiny::uiOutput(ns("dialog"), class = "pe-dialog-host")),
               shiny::div(class = "pe-side", shiny::uiOutput(ns("table")))),
    shiny::uiOutput(ns("caption"), class = "pe-caption"),
    shiny::uiOutput(ns("status"), class = "pe-status"),
    shiny::uiOutput(ns("edits"), class = "pe-edits"),
    shiny::tags$p(class = "pe-note", tr("Deleting or merging the narrowest peak can change the automatic critical width, and so the baselines of other groups.")))
  foot <- shiny::tagList(
    if (!ro) shiny::div(class = "pe-reason",
                        shiny::textInput(ns("reason"), label = NULL, value = reason, width = "100%",
                                         placeholder = tr(if (reason_required) "Reason for the edits (required)" else "Reason for the edits (optional)"))),
    if (redetect) shiny::tags$button(type = "button", class = "btn btn-default", `data-pe` = plot, `data-pe-act` = "redetect", tr("Detect again")),
    shiny::tags$button(type = "button", class = "btn btn-default", `data-pe` = plot, `data-pe-act` = "cancel", tr(if (ro) "Close" else "Cancel")),
    if (!ro) shiny::tags$button(type = "button", class = "btn btn-primary pe-apply", `data-pe` = plot, `data-pe-act` = "apply", disabled = "disabled",
                                tr("Apply")))
  htmltools::attachDependencies(
    shiny::modalDialog(body, title = title, size = "xl", easyClose = FALSE, footer = foot),
    .pe_dep(), append = TRUE)
}

# ---- the server ------------------------------------------------------------------------------------------------------------------

# The editor's server (a Shiny module; spec 5.4). Created once by tab 4 (PE3); open() shows the modal and starts a round of edits.
#   id            the module's id ("lcqc_pe": its inputs never enter the saved state, spec 5.1)
#   base          a reactive (or value): the unedited chrom_detect() result the edits apply to (NULL: none; read-only)
#   applied_log   a reactive (or value): the edit log of the published result (NULL or zero rows: not edited)
#   integ_args    a reactive (or value): tab 5's integration settings, list(method, skim, dyson, crit_w) (PE3 passes
#                 lcqc_integ_args(); here never read from tab 5)
#   excluded      a reactive (or value): the peaks excluded by Manual Peak Filtering, numbers of the published result
#   published     a reactive (or value): the published result (to place 'excluded' and to show a read-only result)
#   i18n          the app's translator (an object with $t()); lang: the app language (reactive or value) for the decimal mark
#   on_apply      function(log, exclude): publishes the edits (exclude: numbers of the edited result to add to the exclusions);
#                 may stop with an lcqc_peak_edit_error (the editor stays open with the message) or return FALSE
#   on_cancel     function(): the round was left without applying
#   on_redetect   function() or NULL: "Detect again" in read-only mode
#   read_only     reactive (or value): TRUE when the base is not available (spec 3.4)
#   reason_required reactive (or value): TRUE when a database is connected (spec 5.4, Q4)
#   method_windows function(det) or NULL: data.frame(name, lo, hi, peak) of a linked Phase 3 method's windows on the result 'det'
#                 (peak: the peak a window claims, NA when it claims none); for the warnings of 5.3
#   tr_info       function(lines) translating the information lines of the edits (PE3: the app's information translator)
#   blank         the blank of the S/N ratios, as in lcqc_peak_edit()
#   notify        function(text, type) showing a notice (default: showNotification)
#   preview_delay milliseconds after the last edit before the integration preview runs (0: at once, as in the tests)
#   fast_secs     an integration slower than this (seconds) is previewed with straight group baselines until Refresh (spec 4.9)
#   now, login    the clock (nudges within 1 s are one edit) and the login written into the rows (record only; login may be a
#                 reactive: the database login can change during a session)
#   file_name     the chromatogram's file name for the title "Edit peaks — <file name>" (a reactive or a value: tab 4 creates the
#                 module once, the file changes)
# Returns list(open(log = NULL, unapplied = FALSE, stale = FALSE), close(), is_open, log, result, selected, mode, seq, dialog, state)
# (unapplied: the rows of 'log' count as changes; stale: the published result is to be replaced, so Apply is on even with no
# edits left, spec 3.4 step 2).
.pe_server <- function(id = "lcqc_pe", base, applied_log = NULL, integ_args = NULL, excluded = NULL, published = NULL,
                       i18n = NULL, lang = "en", on_apply = NULL, on_cancel = NULL, on_redetect = NULL, read_only = FALSE,
                       reason_required = FALSE, method_windows = NULL, tr_info = identity, blank = "auto", notify = NULL,
                       preview_delay = 300, fast_secs = 0.5, now = Sys.time, login = NULL, file_name = NULL) {
  if (is.null(notify)) notify <- function(text, type = "message")
    shiny::showNotification(text, type = type, duration = if (identical(type, "message")) 4 else 8)
  shiny::moduleServer(id, function(input, output, session) {
    plot_id <- session$ns("plot")
    tr <- function(x) {
      if (is.null(i18n)) return(x)
      r <- tryCatch(suppressWarnings(i18n$t(x)), error = function(e) x)
      if (!length(r) || is.na(r[1]) || !nzchar(r[1])) x else as.character(r[1])
    }
    lng <- function() as.character(.pe_or(shiny::isolate(.pe_val(lang)), "en"))[1]
    say <- function(text, type = "message") notify(text, type)
    stamp <- function() format(now(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
    who <- function() {
      lo <- tryCatch(as.character(unlist(shiny::isolate(.pe_val(login)))), error = function(e) character(0))
      w <- c(lo, Sys.getenv("USERNAME"), Sys.getenv("USER"))
      w <- w[!is.na(w) & nzchar(w)]
      if (length(w)) as.character(w[1]) else NA_character_
    }

    # The state of one round of edits
    st <- shiny::reactiveValues(open = FALSE, ro = FALSE, base = NULL, applied = NULL, log = NULL, cur = NULL, view = NULL,
                                undo = list(), redo = list(), sel = NA_integer_, act = NULL, mode = "select", snap = TRUE,
                                auto = FALSE, excl0 = numeric(0), excl_new = numeric(0), dlg = NULL, pend = NULL,
                                prev = NULL, prev_key = NULL, auto_prev = NULL, fast = FALSE, tops = NULL, seq = 0L, open_n = 0L,
                                nudge = NULL, applied_n = 0L, gen = 0L, skim_secs = NA_real_)
    cache <- new.env(parent = emptyenv())
    I <- shiny::isolate
    lg_empty <- function() lcqc_peak_edits()
    core <- function(lg) { lg <- lcqc_peak_edits(lg); lg[, setdiff(names(lg), lcqc:::.PE_RECORD_COLS), drop = FALSE] }
    td <- function() .pe_or(I(st$view)$tdig, 2L)

    # the result of the log 'lg' on the base (or the refusal: a condition)
    replay <- function(lg) {
      b <- I(st$base)
      if (!nrow(lg)) return(b)
      tryCatch(lcqc_peak_edit(b, lg, plot = FALSE, blank = blank),
               lcqc_peak_edit_error = function(e) e, lcqc_peak_edit_invariant = function(e) e, error = function(e) e)
    }
    tell_refusal <- function(e) {
      if (inherits(e, "lcqc_peak_edit_error") || (is.list(e) && !is.null(e$key) && !inherits(e, "condition")))
        say(.pe_refusal(e, tr, lng(), td()), "warning")
      else say(paste(tr("The edit could not be applied:"), conditionMessage(e)), "error")
    }
    # the integration preview of the current result: the full chrom_skim() with tab 5's settings, or (fast mode, spec 4.9) straight
    # group baselines until Refresh
    preview_now <- function(force = FALSE) {
      v <- I(st$view); if (is.null(v)) return(invisible())
      key <- list(I(st$log), I(.pe_val(integ_args)))
      if (!force && identical(I(st$prev_key), key) && isTRUE(I(st$prev)$full)) return(invisible())
      if (I(st$fast) && !force) { st$prev <- .pe_quick(v); st$prev_key <- NULL; return(invisible()) }
      pv <- .pe_skim(I(st$cur), I(.pe_val(integ_args)))
      if (!isTRUE(pv$ok)) {
        say(paste(tr("The integration preview failed:"), .pe_or(attr(pv, "error"), "")), "warning")
        # (kept for this log: the straight lines are what there is, not a stand-in waiting for the integration)
        st$prev <- .pe_quick(v); st$prev_key <- key; return(invisible())
      }
      st$skim_secs <- pv$secs
      if (pv$secs > fast_secs && !I(st$fast)) {
        st$fast <- TRUE
        say(.pe_say("The integration of this chromatogram takes %s s: the baselines are drawn as straight lines between the group limits until you press Refresh.",
                    list(round(pv$secs, 1)), tr, lng()), "message")
      }
      st$prev <- pv; st$prev_key <- key
      invisible()
    }
    prev_trigger <- shiny::reactiveVal(0L)
    prev_deb <- if (preview_delay > 0) shiny::debounce(shiny::reactive(prev_trigger()), preview_delay) else NULL
    if (!is.null(prev_deb)) shiny::observeEvent(prev_deb(), {
      if (!I(st$open) || I(st$fast)) return()
      preview_now(); push()
    }, ignoreInit = TRUE)
    # the preview that matches the current result: the last one made for this log (full, or straight lines where the integration
    # failed), else straight group baselines; these are marked 'pending' when the full integration is on its way (after the delay;
    # not in fast mode), so that the table and the caption say "updating" rather than offering Refresh
    cur_prev <- function() {
      p <- I(st$prev)
      if (!is.null(p) && identical(I(st$prev_key), list(I(st$log), I(.pe_val(integ_args))))) return(p)
      q <- .pe_quick(I(st$view)); q$pending <- !isTRUE(I(st$fast)); q
    }
    # the grey automatic integration (spec 5.2, trace 6): the base's baselines and limits, computed once per round
    auto_lines <- function() {
      if (!I(st$auto)) return(NULL)
      if (is.null(I(st$auto_prev))) {
        b <- I(st$base); if (is.null(b)) b <- I(st$cur)
        vb <- .pe_view(b)
        pb <- if (I(st$fast)) .pe_quick(vb) else { z <- .pe_skim(b, I(.pe_val(integ_args))); if (isTRUE(z$ok)) z else .pe_quick(vb) }
        bl_at <- pb$bl_at
        lim <- sort(unique(c(vb$s, vb$e)))
        ticks_x <- unlist(lapply(lim, function(k) c(vb$t[k], vb$t[k], NA)))
        ticks_y <- unlist(lapply(lim, function(k) { b0 <- bl_at[k]; if (!is.finite(b0)) b0 <- vb$y[k]; c(b0, vb$y[k], NA) }))
        st$auto_prev <- list(x = c(pb$bl$x, NA, ticks_x), y = c(pb$bl$y, NA, ticks_y), table = pb$table, a = vb$a)
      }
      I(st$auto_prev)[c("x", "y")]
    }
    # the automatic table (values of the unedited detection, for the highlighting of the live table), at the level of the values it
    # is compared with: the full integration ('full' TRUE: the preview shown is full, also in fast mode after Refresh) or straight
    # group baselines; each computed once per round
    auto_table <- function(full) {
      nm <- if (isTRUE(full)) "full" else "quick"
      key <- list(I(st$open_n), I(.pe_val(integ_args)))
      if (is.null(cache$auto_tab[[nm]]) || !identical(cache$auto_tab_key[[nm]], key)) {
        b <- I(st$base); if (is.null(b)) b <- I(st$cur)
        vb <- .pe_view(b)
        pb <- if (isTRUE(full)) { z <- .pe_skim(b, I(.pe_val(integ_args))); if (isTRUE(z$ok)) z else .pe_quick(vb) } else .pe_quick(vb)
        if (is.null(cache$auto_tab)) cache$auto_tab <- list()
        if (is.null(cache$auto_tab_key)) cache$auto_tab_key <- list()
        cache$auto_tab[[nm]] <- list(table = pb$table, a = vb$a); cache$auto_tab_key[[nm]] <- key
      }
      cache$auto_tab[[nm]]
    }
    # the yrange of the figure (the handles' height)
    yr <- function(v) range(v$y, na.rm = TRUE)
    # what the buttons can do now (the browser greys the others)
    can <- function() {
      v <- I(st$view); s <- I(st$sel); ro <- I(st$ro)
      ok <- !ro && !is.null(v) && !is.na(s) && s <= v$np
      sep_ok <- function(i) isTRUE(!v$last[i] && v$b_drop[i, 2] > v$e[i])
      list(delete = ok && v$np > 1,
           `merge:left` = ok && s > 1 && !v$first[s], `merge:right` = ok && !v$last[s],
           `separate:right` = ok && sep_ok(s), `separate:left` = ok && s > 1 && !v$first[s] && sep_ok(s - 1),
           `join:right` = ok && v$grp[s] < v$G,
           split = ok && any(!is.na(v$split[s, ])),
           undo = !ro && length(I(st$undo)) > 0, redo = !ro && length(I(st$redo)) > 0,
           reset = !ro && (nrow(.pe_or(I(st$log), lg_empty())) > 0 || length(I(st$excl_new)) > 0))
    }
    # the exclusions chosen in this round that still name a peak of the current result and are not excluded already
    excl_live <- function() {
      v <- I(st$view); ex <- I(st$excl_new)
      if (is.null(v) || !length(ex)) return(numeric(0))
      ex[ex %in% v$t[v$a] & !ex %in% I(st$excl0)]
    }
    # the changes since the applied log: the compacted working log against the applied one (rows that differ, counted from the
    # first row that differs), and whether there is anything to apply. A round opened 'stale' (the published result is to be
    # replaced, spec 3.4 step 2) has at least one change, also with no edits left (Reset: Apply publishes the unedited result).
    changes <- function() {
      if (I(st$ro)) return(0L)
      lg <- I(st$log); ap <- I(st$applied)
      cl <- if (nrow(lg)) tryCatch(lcqc:::.peak_edit_compact(I(st$base), lg, check = FALSE, blank = blank), error = function(e) lg) else lg
      a <- core(cl); b <- core(ap)
      m <- min(nrow(a), nrow(b)); k <- 0L
      while (k < m && isTRUE(all.equal(a[k + 1, , drop = FALSE], b[k + 1, , drop = FALSE], check.attributes = FALSE))) k <- k + 1L
      n <- as.integer(max(nrow(a), nrow(b)) - k + length(excl_live()))
      if (isTRUE(I(st$stale))) max(n, 1L) else n
    }
    ui_state <- function() {
      n <- changes()
      list(apply = if (n > 0) .pe_say("Apply (changes: %s)", list(n), tr, lng()) else tr("Apply"), apply_on = n > 0, can = can())
    }
    # the update of the browser: the payload of the current view, with the preview that matches it
    push <- function() {
      v <- I(st$view); if (is.null(v)) return(invisible())
      st$seq <- I(st$seq) + 1L
      pv <- cur_prev()
      pl <- .pe_payload(v, pv, I(st$sel), I(st$act), auto_lines(), if (identical(I(st$mode), "add")) I(st$tops), yr(v))
      session$sendCustomMessage("lcqc-pe-update", list(plot = plot_id, seq = I(st$seq), gen = I(st$gen), traces = pl$traces, shapes = pl$shapes,
                                                       sel = if (is.na(I(st$sel))) NULL else I(st$sel), active = I(st$act),
                                                       mode = I(st$mode), snap = I(st$snap), auto = I(st$auto), ro = I(st$ro),
                                                       view = pl$view, ui = ui_state(), dialog = !is.null(I(st$dlg))))
      invisible()
    }
    # after a change of the result: the preview at once (no delay, or the last integration was quick: .pe_sync_secs) or after the
    # delay
    refresh_preview <- function() {
      if (preview_delay <= 0 || (!isTRUE(I(st$fast)) && isTRUE(I(st$skim_secs) <= .pe_sync_secs))) preview_now()
      else prev_trigger(I(prev_trigger()) + 1L)
    }
    # the result 'r' of the log 'lg' becomes the current one: the selection and the active handle follow their peaks by their tops;
    # a new generation of the view (gestures made on the older one no longer name the same handles and peaks)
    set_current <- function(lg, r, sel_a = NULL) {
      v0 <- I(st$view); s0 <- I(st$sel); act0 <- I(st$act)
      a_sel <- if (!is.null(sel_a)) sel_a else if (!is.null(v0) && !is.na(s0) && s0 <= v0$np) v0$a[s0] else NA
      act_a <- NULL
      if (!is.null(act0) && !is.null(v0)) {
        h <- strsplit(act0, ":", fixed = TRUE)[[1]]
        i <- .pe_handle_peak(v0, h[1], h[2])
        if (!is.na(i)) act_a <- list(kind = h[1], a = v0$a[i])
      }
      st$log <- lg; st$cur <- r; st$gen <- I(st$gen) + 1L
      v <- .pe_view(r); st$view <- v
      ns <- match(a_sel, v$a); st$sel <- if (length(ns) && !is.na(ns)) as.integer(ns) else NA_integer_
      st$act <- NULL
      if (!is.null(act_a)) {
        i <- match(act_a$a, v$a)
        if (!is.na(i)) {
          h <- switch(act_a$kind, start = if (v$first[i]) paste0("start:", v$grp[i]), end = if (v$last[i]) paste0("end:", v$grp[i]),
                      drop = if (!v$last[i]) paste0("drop:", i))
          st$act <- h
        }
      }
    }
    # a step of the history (undo, redo): the working log and the exclusions chosen in the dialog
    hist_entry <- function(lg = I(st$log), excl = I(st$excl_new)) list(log = lg, excl = excl)
    # a new working log: replayed from the base; kept when the package takes it (undo can bring back the one before); 'excl' (not
    # NULL) the exclusions that go with it (Reset clears them)
    commit <- function(lg, undoable = TRUE, sel_a = NULL, r = NULL, excl = NULL) {
      lg <- lcqc_peak_edits(lg)
      if (is.null(r)) r <- replay(lg)
      if (inherits(r, "condition")) { tell_refusal(r); push(); return(NULL) }
      out <- if (nrow(lg)) lcqc_peak_edits(.pe_res(r)$Peak_Edits$log) else lg
      if (undoable) { st$undo <- c(I(st$undo), list(hist_entry())); st$redo <- list() }
      if (!is.null(excl)) st$excl_new <- excl
      st$nudge <- NULL
      set_current(out, r, sel_a)
      refresh_preview(); push()
      r
    }
    # a row made now: the time and the login of the gesture (record only)
    row_of <- function(...) {
      z <- lcqc_peak_edits(data.frame(..., stringsAsFactors = FALSE))
      z$at <- stamp(); z$by <- who(); z
    }
    add_row <- function(row, ...) commit(rbind(I(st$log), row), ...)
    # the last row of the log that the package returned for 'r' (with its resolved values)
    last_row <- function(r) { lg <- .pe_res(r)$Peak_Edits$log; lg[nrow(lg), , drop = FALSE] }
    # a confirmation in the editor's own dialog before an edit is committed: 'run' commits it
    confirm <- function(text, run, ok_label = tr("Continue")) {
      st$pend <- run
      st$dlg <- list(kind = "confirm", text = text,
                     buttons = list(list(choice = "ok", label = ok_label, cls = "btn-primary"), list(choice = "cancel", label = tr("Cancel"), cls = "btn-default")))
      push()
    }
    # the method windows of a linked Phase 3 method on the result 'r' (NULL: none)
    windows <- function(r) {
      if (is.null(method_windows)) return(NULL)
      w <- tryCatch(method_windows(r), error = function(e) NULL)
      if (is.data.frame(w) && nrow(w)) w else NULL
    }
    claimed <- function(i, v = I(st$view)) {
      w <- windows(I(st$cur)); if (is.null(w)) return(NA_character_)
      k <- which(!is.na(w$peak) & w$peak == i)
      if (length(k)) as.character(w$name[k[1]]) else NA_character_
    }
    # the warnings before a peak is deleted or merged away (spec 5.3): a peak the Target mode kept, a peak a method window claims
    loss_warnings <- function(i) {
      v <- I(st$view); out <- character(0)
      if (v$target) out <- c(out, .pe_say("Peak %s is one of the peaks kept by the target number of peaks.", list(i), tr, lng()))
      nm <- claimed(i)
      if (!is.na(nm)) out <- c(out, .pe_say("Peak %s is claimed by the method window of %s.", list(i, nm), tr, lng()))
      out
    }
    open_round <- function(log = NULL, unapplied = FALSE, stale = FALSE) {
      b <- I(.pe_val(base)); ro <- isTRUE(I(.pe_val(read_only))) || is.null(b)
      pub <- I(.pe_val(published))
      ap <- lcqc_peak_edits(.pe_or(I(.pe_val(applied_log)), NULL))
      if (ro && is.null(pub)) { say(tr("There is no peak detection result to edit."), "warning"); return(invisible(FALSE)) }
      lg <- if (!is.null(log)) lcqc_peak_edits(log) else ap
      st$base <- b; st$ro <- ro; st$applied <- if (unapplied) lg_empty() else ap; st$stale <- isTRUE(stale) && !ro
      st$undo <- list(); st$redo <- list(); st$sel <- NA_integer_; st$act <- NULL; st$mode <- "select"; st$dlg <- NULL; st$pend <- NULL
      st$excl_new <- numeric(0); st$prev <- NULL; st$prev_key <- NULL; st$auto_prev <- NULL; st$fast <- FALSE; st$tops <- NULL; st$nudge <- NULL
      st$view <- NULL; st$log <- NULL; st$skim_secs <- NA_real_
      if (ro) {
        r <- pub; lg <- lcqc_peak_edits(.pe_or(.pe_res(pub)$Peak_Edits$log, NULL))
      } else {
        r <- replay(lg)
        if (inherits(r, "condition")) {
          tell_refusal(r)
          say(tr("The edits could not be replayed on this detection; the editor opens without them."), "warning")
          lg <- lg_empty(); r <- b
        }
      }
      if (!ro && !is.null(log) && nrow(lg)) lg <- lcqc_peak_edits(.pe_res(r)$Peak_Edits$log)
      st$log <- lg; st$cur <- r; st$view <- .pe_view(r); st$gen <- I(st$gen) + 1L
      # (history = every prefix of the applied log, so that its edits can be undone one by one; a re-applied log has none)
      if (!ro && !unapplied && nrow(lg)) st$undo <- lapply(seq_len(nrow(lg)) - 1L, function(k) hist_entry(lg[seq_len(k), , drop = FALSE], numeric(0)))
      # (the exclusions, kept by the tops of their peaks across the edits)
      ex <- suppressWarnings(as.integer(.pe_or(I(.pe_val(excluded)), integer(0))))
      src <- if (!is.null(pub)) .pe_res(pub) else .pe_res(r)
      pe <- src$Peak_Extents
      ex <- ex[!is.na(ex) & ex >= 1 & ex <= nrow(pe)]
      st$excl0 <- src$Chromatogram[[1]][pe$ind_finmax[ex]]
      st$open <- TRUE; st$open_n <- I(st$open_n) + 1L
      st$applied_n <- nrow(ap)
      cache$auto_tab_key <- NULL; cache$auto_tab <- NULL
      preview_now()
      fn <- tryCatch(as.character(unlist(I(.pe_val(file_name))))[1], error = function(e) NA_character_)
      title <- if (length(fn) && !is.na(fn) && nzchar(fn)) paste0(tr("Edit peaks"), " — ", fn) else tr("Edit peaks")
      rsn <- ap$reason[!is.na(ap$reason) & nzchar(ap$reason)]
      shiny::showModal(.pe_modal(session$ns, tr, title, ro = ro, reason = if (length(rsn)) rsn[length(rsn)] else "",
                                 reason_required = isTRUE(I(.pe_val(reason_required))), redetect = ro && !is.null(on_redetect)))
      invisible(TRUE)
    }
    close_round <- function() {
      st$open <- FALSE; st$dlg <- NULL; st$pend <- NULL
      shiny::removeModal()
    }

    output$plot <- plotly::renderPlotly({
      shiny::req(st$open_n > 0)
      v <- I(st$view); shiny::req(!is.null(v))
      st$seq <- I(st$seq) + 1L
      pv <- cur_prev()
      pl <- .pe_payload(v, pv, I(st$sel), I(st$act), auto_lines(), if (identical(I(st$mode), "add")) I(st$tops), yr(v))
      b <- I(st$base); src <- if (is.null(b)) I(st$cur) else b
      tt <- v$t
      words <- list(menu = list(delete = tr("Delete"), merge_left = tr("Merge with left neighbour"), merge_right = tr("Merge with right neighbour"),
                                sep_left = tr("Separate baselines from the left neighbour"), sep_right = tr("Separate baselines from the right neighbour"),
                                join = tr("Join with the next group"), split = tr("Split the peak here"), add = tr("Add a peak here")),
                    join = tr("Join with the next group"), join_prev = tr("Join with the previous group"))
      cfg <- list(plot = plot_id, ev = session$ns("ev"), reason = session$ns("reason"), seq = I(st$seq), gen = I(st$gen), mode = I(st$mode), snap = I(st$snap),
                  auto = I(st$auto), ro = I(st$ro), sel = if (is.na(I(st$sel))) NULL else I(st$sel), active = I(st$act), view = pl$view,
                  ui = ui_state(), words = words, col = as.list(.pe_col))
      .pe_plot(v, pl, cfg, tr, lng(), uirev = paste("pe", length(tt), paste(signif(range(tt), 7), collapse = "-"),
                                                     nrow(.pe_res(src)$Peak_Extents), sep = ":"))
    })

    # ---- the browser's events ----
    shiny::observeEvent(input$ev, {
      ev <- input$ev; typ <- as.character(.pe_or(ev$type, ""))
      if (!I(st$open)) return()
      v <- I(st$view)
      # (while the editor's own dialog is shown, only its buttons count; the footer's Cancel answers it with "cancel"; anything else
      # gets the current state back, so that the browser never waits for an answer that does not come)
      if (!is.null(I(st$dlg)) && !typ %in% c("dlg", "snap", "auto")) { if (typ == "cancel") do_dlg("cancel") else push(); return() }
      edit_types <- c("move", "cmd", "split", "add", "draw", "undo", "redo", "reset", "nudge", "apply")
      if (I(st$ro) && typ %in% edit_types) { say(tr("The editor is read-only here: run the detection again to edit the peaks."), "warning"); push(); return() }
      # (a gesture that names handles or peaks by number, made on an older view: those numbers may now name others; a toolbar
      # command clicked twice before the first answer came is one of these)
      g_ev <- .pe_evnum(ev, "gen")
      if (is.finite(g_ev) && g_ev != I(st$gen) &&
          (typ %in% c("move", "cmd") || (typ == "select" && (!is.null(ev$handle) || !is.null(ev$peak))))) {
        if (typ != "select") say(tr("The peaks changed before this gesture arrived; it was not applied. Try again."), "warning")
        push(); return()
      }
      # (a split, an add or a draw only in its own mode: a click that came after the mode was left, or a second click of a double
      # click after the first one's edit returned to selecting)
      if (typ %in% c("split", "add", "draw") && !identical(I(st$mode), typ)) { push(); return() }
      tt <- v$t
      px <- .pe_evnum(ev, "px"); if (!is.finite(px) || px <= 0) px <- v$dt
      tm <- function(k) tt[k]
      switch(typ,
        mode = {
          m <- as.character(.pe_or(ev$name, "select"))
          if (!m %in% c("select", "split", "add", "draw")) { push(); return() }
          st$mode <- m
          if (m == "add" && is.null(I(st$tops))) st$tops <- suggested_tops()
          push()
        },
        snap = { st$snap <- isTRUE(ev$on); push() },
        auto = { st$auto <- isTRUE(ev$on); push() },
        refresh = { preview_now(force = TRUE); push() },
        select = {
          i <- NA_integer_; act <- NULL
          if (!is.null(ev$handle) && nzchar(as.character(ev$handle)[1])) {
            h <- strsplit(as.character(ev$handle)[1], ":", fixed = TRUE)[[1]]
            i <- .pe_handle_peak(v, h[1], h[2])
            if (!is.na(i)) act <- paste0(h[1], ":", as.integer(h[2]))
          } else if (!is.null(ev$peak)) {
            i <- suppressWarnings(as.integer(ev$peak)); if (!isTRUE(i >= 1 && i <= v$np)) i <- NA_integer_
          } else if (!is.null(ev$x)) i <- .pe_peak_at(v, .pe_evnum(ev, "x"))
          st$sel <- as.integer(i); st$act <- act; push()
        },
        move = do_move(ev, v, px),
        nudge = do_nudge(ev, v),
        cmd = do_cmd(ev, v, px),
        split = do_split(.pe_evnum(ev, "x"), px, v),
        add = do_add(.pe_evnum(ev, "x"), .pe_evnum(ev, "xmax") - .pe_evnum(ev, "xmin"), v),
        draw = do_draw(.pe_evnum(ev, "x0"), .pe_evnum(ev, "x1"), px, v),
        undo = {
          h <- I(st$undo)
          if (!length(h)) { say(tr("Nothing to undo.")); push(); return() }
          prev <- h[[length(h)]]
          r <- replay(prev$log)
          if (inherits(r, "condition")) { tell_refusal(r); push(); return() }
          st$redo <- c(I(st$redo), list(hist_entry())); st$undo <- h[-length(h)]; st$nudge <- NULL
          st$excl_new <- prev$excl
          set_current(prev$log, r); refresh_preview(); push()
        },
        redo = {
          h <- I(st$redo)
          if (!length(h)) { say(tr("Nothing to redo.")); push(); return() }
          nxt <- h[[length(h)]]
          r <- replay(nxt$log)
          if (inherits(r, "condition")) { tell_refusal(r); push(); return() }
          st$undo <- c(I(st$undo), list(hist_entry())); st$redo <- h[-length(h)]; st$nudge <- NULL
          st$excl_new <- nxt$excl
          set_current(nxt$log, r); refresh_preview(); push()
        },
        reset = {
          if (!nrow(I(st$log)) && !length(I(st$excl_new))) { say(tr("There are no edits to reset.")); push(); return() }
          if (!is.null(commit(lg_empty(), excl = numeric(0)))) say(tr("Back to the automatic detection (Undo brings the edits back)."))
        },
        dlg = do_dlg(as.character(.pe_or(ev$choice, ""))),
        apply = do_apply(as.character(.pe_or(.pe_or(ev$reason, I(input$reason)), ""))),
        cancel = do_cancel(),
        redetect = { if (!is.null(on_redetect)) { close_round(); on_redetect() } else push() },
        push())
    })

    # a handle dragged and released (spec 5.3): clamped to the package's bounds (a notice says where it held, only after the edit is
    # in), a drop line snapped to the lowest point of the smoothed signal within 6 px when snap is on; an end dragged onto the next
    # group's start (a start onto the previous group's end) joins the two groups
    do_move <- function(ev, v, px) {
      h <- strsplit(as.character(.pe_or(ev$handle, ""))[1], ":", fixed = TRUE)[[1]]
      num <- suppressWarnings(as.integer(h[2])); kind <- h[1]
      x <- .pe_evnum(ev, "x")
      i <- .pe_handle_peak(v, kind, num)
      if (is.na(i) || !is.finite(x)) { push(); return() }
      st$sel <- i; st$act <- paste0(kind, ":", num)
      if (isTRUE(ev$join)) {
        j <- if (kind == "end") i else if (kind == "start" && v$grp[i] > 1) v$gi2[v$grp[i] - 1] else NA
        if (is.na(j)) { push(); return() }
        r <- add_row(row_of(action = "join", rt_apex = tm_v(v, v$a[j]), rt_from = tm_v(v, v$e[j])), sel_a = v$a[i])
        if (!is.null(r)) say(.pe_say("Groups joined at %s min: one common baseline.", list(last_row(r)$rt_to), tr, lng(), v$tdig))
        return()
      }
      k <- .pe_ix(v$t, x)
      bnd <- switch(kind, start = v$b_start[num, ], end = v$b_end[num, ], drop = v$b_drop[i, ])
      cur <- if (kind == "start") v$s[i] else v$e[i]
      if (kind == "drop" && isTRUE(I(st$snap))) k <- .pe_snap_drop(v, k, bnd, max(1L, as.integer(round(6 * px / v$dt))))
      held <- NULL
      if (k < bnd[1]) { held <- if (kind == "start") "nb" else "top"; k <- bnd[1] }
      if (k > bnd[2]) { held <- if (kind == "end") "nb" else "top"; k <- bnd[2] }
      if (k == cur) {
        if (!is.null(held)) say(held_text(held, k, v), "warning")
        push(); return()
      }
      r <- add_row(row_of(action = "set", rt_apex = v$t[v$a[i]], limit = kind, rt_to = v$t[k], rt_from = v$t[cur]))
      if (!is.null(r) && !is.null(held)) say(held_text(held, k, v), "warning")
    }
    tm_v <- function(v, k) v$t[k]
    held_text <- function(held, k, v) {
      key <- if (held == "nb") "Held at %s min: the limit cannot run into the neighbouring peak." else "Held at %s min: the limit cannot enter the upper part of the peak."
      .pe_say(key, list(v$t[k]), tr, lng(), v$tdig)
    }
    # the active handle moved by 'steps' points (the arrow keys pressed while the last nudge was on its way, added up by the browser;
    # else one point, Shift: 10); nudges of the same handle within one second are one edit (the last row is replaced, no new undo
    # step)
    do_nudge <- function(ev, v) {
      act <- I(st$act)
      if (is.null(act)) { say(tr("Select a limit first: click a start, an end or a drop line."), "warning"); push(); return() }
      h <- strsplit(act, ":", fixed = TRUE)[[1]]; num <- suppressWarnings(as.integer(h[2])); kind <- h[1]
      i <- .pe_handle_peak(v, kind, num)
      if (is.na(i)) { st$act <- NULL; say(tr("Select a limit first: click a start, an end or a drop line."), "warning"); push(); return() }
      bnd <- switch(kind, start = v$b_start[num, ], end = v$b_end[num, ], drop = v$b_drop[i, ])
      if (anyNA(bnd)) { push(); return() }
      cur <- if (kind == "start") v$s[i] else v$e[i]
      dir <- .pe_evnum(ev, "dir"); if (is.na(dir) || dir == 0) dir <- 1
      steps <- .pe_evnum(ev, "steps")
      d <- as.integer(sign(dir)) * (if (is.finite(steps) && steps >= 1) as.integer(min(round(steps), 1e6)) else if (isTRUE(ev$big)) 10L else 1L)
      k <- cur + d; held <- NULL
      if (k < bnd[1]) { held <- if (kind == "start") "nb" else "top"; k <- bnd[1] }
      if (k > bnd[2]) { held <- if (kind == "end") "nb" else "top"; k <- bnd[2] }
      if (k == cur) { if (!is.null(held)) say(held_text(held, k, v), "warning"); push(); return() }
      lg <- I(st$log); nd <- I(st$nudge); t_now <- as.numeric(now())
      same <- !is.null(nd) && identical(nd$act, act) && (t_now - nd$t) < 1 && nrow(lg) > 0 &&
        identical(lg$action[nrow(lg)], "set") && identical(lg$limit[nrow(lg)], kind) && isTRUE(lg$rt_apex[nrow(lg)] == v$t[v$a[i]])
      row <- row_of(action = "set", rt_apex = v$t[v$a[i]], limit = kind, rt_to = v$t[k], rt_from = v$t[cur])
      if (same) {
        row$rt_from <- lg$rt_from[nrow(lg)]
        r <- commit(rbind(lg[-nrow(lg), , drop = FALSE], row), undoable = FALSE)
      } else r <- add_row(row)
      if (!is.null(r)) {
        st$nudge <- list(act = act, t = t_now)
        if (!is.null(held)) say(held_text(held, k, v), "warning")
      }
    }
    # a command of the toolbar or of the right-click menu (x: where the menu was opened)
    do_cmd <- function(ev, v, px) {
      nm <- as.character(.pe_or(ev$name, "")); side <- as.character(.pe_or(ev$side, "right"))
      x <- .pe_evnum(ev, "x")
      if (is.finite(x)) {
        if (nm == "add") return(do_add(x, .pe_evnum(ev, "xmax") - .pe_evnum(ev, "xmin"), v))
        if (nm == "split") return(do_split(x, px, v))
        # (a menu opened where no peak is: never the selection made earlier)
        i <- .pe_peak_at(v, x)
        if (is.na(i)) { say(tr("Select a peak first."), "warning"); push(); return() }
        st$sel <- i; st$act <- NULL
      }
      s <- I(st$sel)
      if (is.na(s) || s > v$np) { say(tr("Select a peak first."), "warning"); push(); return() }
      rt <- v$t[v$a[s]]
      switch(nm,
        delete = do_delete(s, v),
        merge = {
          row <- tryCatch(lcqc:::.peak_edit_merge_row(I(st$cur), rt, side), lcqc_peak_edit_error = function(e) e)
          if (inherits(row, "condition")) { tell_refusal(row); push(); return() }
          row$at <- stamp(); row$by <- who()
          do_merge(row, s, v)
        },
        separate = {
          j <- if (side == "left") s - 1L else s
          if (j < 1 || v$last[j]) {
            say(.pe_say(if (side == "left") "The peak at %s min is not fused with its neighbour on the left." else lcqc:::.PE_KEYS$no_drop,
                        list(rt), tr, lng(), v$tdig), "warning"); push(); return()
          }
          r <- add_row(row_of(action = "separate", rt_apex = v$t[v$a[j]], rt_from = v$t[v$e[j]]))
          if (!is.null(r)) say(.pe_say("Peaks %s and %s given separate baselines.", list(j, j + 1L), tr, lng()))
        },
        join = {
          j <- v$gi2[v$grp[s]]
          r <- add_row(row_of(action = "join", rt_apex = v$t[v$a[j]], rt_from = v$t[v$e[j]]))
          if (!is.null(r)) say(.pe_say("Groups joined at %s min: one common baseline.", list(last_row(r)$rt_to), tr, lng(), v$tdig))
        },
        { push() })
    }
    # delete (spec 5.3): a peak on its own becomes baseline; a fused peak opens the choice merge / leave as baseline / exclude, with
    # the neighbours' area change of each (from the preview); warnings for a Target or a claimed peak
    do_delete <- function(s, v) {
      rt <- v$t[v$a[s]]
      if (v$np < 2) { say(.pe_say(lcqc:::.PE_KEYS$last, list(), tr, lng()), "warning"); push(); return() }
      row <- row_of(action = "delete", rt_apex = rt)
      warn <- loss_warnings(s)
      if (v$first[s] && v$last[s]) {
        run <- function() { r <- add_row(row); if (!is.null(r)) say(.pe_say("Peak %s deleted; its range is now baseline.", list(s), tr, lng())) }
        if (length(warn)) confirm(paste(c(warn, tr("Delete it anyway?")), collapse = " "), run, tr("Delete")) else run()
        return()
      }
      # a fused peak: the choice
      nb <- c(if (!v$first[s]) s - 1L, if (!v$last[s]) s + 1L)
      taller <- nb[which.max(v$ys[v$a[nb]])]
      # (merging keeps the taller top: offered only when the peak to delete is the lower one, so that it is the one that goes, as
      # .peak_edit_merge_row() decides; a peak taller than its neighbours would survive its own deletion, PE5)
      hs <- v$ys[v$a[s]]; ht <- v$ys[v$a[taller]]
      goes <- hs < ht || (hs == ht && s > taller)
      mrow <- if (goes) tryCatch(lcqc:::.peak_edit_merge_row(I(st$cur), rt, if (taller < s) "left" else "right"), lcqc_peak_edit_error = function(e) NULL)
      if (!is.null(mrow)) { mrow$at <- stamp(); mrow$by <- who() }
      lg <- I(st$log)
      rm <- if (!is.null(mrow)) replay(rbind(lg, mrow)) else NULL
      rd <- replay(rbind(lg, row))
      # (like with like: both from the full integration, or both from straight group baselines in fast mode or while the full
      # preview is not there)
      pc <- cur_prev(); full <- isTRUE(pc$full) && !isTRUE(I(st$fast))
      pv0 <- (if (full) pc else .pe_quick(v))$table
      area_line <- function(r) {
        if (is.null(r) || inherits(r, "condition")) return(tr("Not possible here."))
        v1 <- .pe_view(r)
        pv1 <- if (full) .pe_skim(r, I(.pe_val(integ_args))) else NULL
        if (!isTRUE(pv1$ok)) { pv1 <- .pe_quick(v1); if (full) pv0 <- .pe_quick(v)$table }
        parts <- vapply(nb, function(j) {
          j1 <- match(v$a[j], v1$a)
          if (is.na(j1)) return(.pe_say("peak %s merged", list(j), tr, lng()))
          a0 <- pv0$area[match(j, pv0$peak)]; a1 <- pv1$table$area[match(j1, pv1$table$peak)]
          .pe_say("peak %s: area %s → %s (%s %)", list(j, signif(a0, 4), signif(a1, 4), round(100 * (a1 - a0) / a0, 1)), tr, lng())
        }, character(1))
        paste(parts, collapse = "; ")
      }
      st$pend <- list(merge = if (!is.null(mrow) && !inherits(rm, "condition")) list(row = mrow, r = rm) else NULL,
                      baseline = if (!inherits(rd, "condition")) list(row = row, r = rd) else NULL, peak = s, rt = rt)
      btns <- list()
      if (!is.null(I(st$pend)$merge))
        btns[[length(btns) + 1L]] <- list(choice = "merge", label = .pe_say("Merge with peak %s (the taller top survives)", list(taller), tr, lng()),
                                          cls = "btn-primary", detail = area_line(rm))
      if (!is.null(I(st$pend)$baseline))
        btns[[length(btns) + 1L]] <- list(choice = "baseline", label = tr("Leave as baseline (the neighbours' baselines change)"),
                                          cls = if (length(btns)) "btn-default" else "btn-primary", detail = area_line(rd))
      btns[[length(btns) + 1L]] <- list(choice = "exclude", label = tr("Keep the baseline, leave it out of the results"), cls = "btn-default",
                                        detail = tr("No other peak changes (Manual Peak Filtering)."))
      btns[[length(btns) + 1L]] <- list(choice = "cancel", label = tr("Cancel"), cls = "btn-default")
      st$dlg <- list(kind = "fused", text = paste(c(.pe_say("Peak %s is fused with its neighbours. What do you want to do?", list(s), tr, lng()), warn), collapse = " "),
                     buttons = btns)
      push()
    }
    # merge (spec 4.4, 5.3): a possible split peak, a Target or claimed peak warn first
    do_merge <- function(row, s, v, r = NULL) {
      lg <- I(st$log)
      if (is.null(r)) r <- replay(rbind(lg, row))
      if (inherits(r, "condition")) { tell_refusal(r); push(); return() }
      lost <- match(row$rt_apex, v$t[v$a])
      warn <- if (!is.na(lost)) loss_warnings(lost) else character(0)
      mp <- .pe_res(r)$Peak_Edits$map; mp0 <- if (is.list(.pe_res(I(st$cur))$Peak_Edits)) .pe_res(I(st$cur))$Peak_Edits$map else NULL
      flag <- function(m) if (is.null(m)) 0L else sum(m$fate %in% "merged" & ((!is.na(m$ht_ratio) & m$ht_ratio >= .pe_split_ht()) | (!is.na(m$valley_ratio) & m$valley_ratio >= .pe_split_valley())))
      if (flag(mp) > flag(mp0)) warn <- c(tr("This may be a split peak (a sign of a column void or a damaged bed). Merging hides it from the plate count and asymmetry."), warn)
      surv <- .pe_res(r)$Peak_Edits$log$peak; surv <- surv[length(surv)]
      run <- function() {
        rr <- commit(rbind(lg, row), r = r)
        if (!is.null(rr)) say(.pe_say("Peak %s merged into peak %s.", list(lost, surv), tr, lng()))
      }
      if (length(warn)) confirm(paste(c(warn, tr("Merge anyway?")), collapse = " "), run, tr("Merge")) else run()
    }
    # split (spec 4.10, 5.3): inside a peak; with snap on, the drop line goes to the lowest local minimum (a valley) of the smoothed
    # signal within 6 px, else it stays where clicked; never clamped (the package refuses a line outside the split bounds)
    do_split <- function(x, px, v) {
      if (!is.finite(x)) { push(); return() }
      i <- .pe_peak_at(v, x, strict = TRUE)
      if (is.na(i)) { say(tr("Click inside a peak to split it."), "warning"); push(); return() }
      k <- .pe_ix(v$t, x)
      if (isTRUE(I(st$snap))) k <- .pe_snap_split(v, i, k, max(1L, as.integer(round(6 * px / v$dt))))
      row <- row_of(action = "split", rt_apex = v$t[v$a[i]], rt_to = v$t[k])
      lg <- I(st$log)
      r <- replay(rbind(lg, row))
      if (inherits(r, "condition")) { tell_refusal(r); push(); return() }
      nm <- claimed(i)
      run <- function() {
        rr <- commit(rbind(lg, row), r = r, sel_a = NULL)
        if (is.null(rr)) return()
        lr <- last_row(rr); v1 <- I(st$view)
        nw <- match(.pe_ix(v1$t, lr$rt_new), v1$a); kept <- lr$peak
        st$mode <- "select"; st$sel <- as.integer(nw); st$act <- NULL
        say(.pe_say("Peak %s split at %s min; the new peak %s has its top at %s min.", list(kept, lr$rt_to, nw, lr$rt_new), tr, lng(), v1$tdig))
        push()
      }
      if (!is.na(nm)) confirm(.pe_say("Peak %s (%s) is claimed by a method window; after the split, the part with its top keeps it.", list(i, nm), tr, lng()), run, tr("Split"))
      else run()
    }
    # add by a click near its top (spec 4.11): lcqc_peak_edit_candidate() finds the limits and runs the noise test
    do_add <- function(x, span, v) {
      if (!is.finite(x)) { push(); return() }
      cand <- tryCatch(lcqc_peak_edit_candidate(I(st$cur), rt_click = x, blank = blank, span = if (is.finite(span) && span > 0) span else NA),
                       error = function(e) e)
      add_cand(cand, v)
    }
    # add by drawing its baseline: the ends snap to data points; an end within 6 px of a group's outer limit goes onto it (the new
    # peak then shares that limit and fuses with the group)
    do_draw <- function(x0, x1, px, v) {
      if (!is.finite(x0) || !is.finite(x1)) { push(); return() }
      xx <- .pe_draw_ends(v, x0, x1, 6 * px); x0 <- xx[1]; x1 <- xx[2]
      cand <- tryCatch(lcqc_peak_edit_candidate(I(st$cur), rt_lo = x0, rt_hi = x1, blank = blank), error = function(e) e)
      add_cand(cand, v)
    }
    add_cand <- function(cand, v) {
      if (inherits(cand, "condition")) { tell_refusal(cand); push(); return() }
      if (!isTRUE(cand$ok)) { tell_refusal(cand); push(); return() }
      row <- cand$row; row$at <- stamp(); row$by <- who()
      lg <- I(st$log)
      r <- replay(rbind(lg, row))
      if (inherits(r, "condition")) { tell_refusal(r); push(); return() }
      w <- windows(r)
      wn <- if (!is.null(w)) { k <- which(is.na(w$peak) & w$lo <= cand$rt_new & w$hi >= cand$rt_new); if (length(k)) as.character(w$name[k[1]]) else NA } else NA
      run <- function() {
        rr <- commit(rbind(lg, row), r = r)
        if (is.null(rr)) return()
        v1 <- I(st$view); nw <- match(.pe_ix(v1$t, cand$rt_new), v1$a)
        st$mode <- "select"; st$sel <- as.integer(nw); st$act <- NULL
        say(.pe_say("Peak %s added, top at %s min (S/N %s).", list(nw, cand$rt_new, round(cand$sn_own, 1)), tr, lng(), v1$tdig))
        push()
      }
      if (!is.na(wn)) confirm(.pe_say("This peak lies in the window of %s; LCQC will identify it as %s.", list(wn, wn), tr, lng()), run, tr("Add a peak"))
      else run()
    }
    # the suggested tops of Add mode (spec 5.3, trace 8): Target candidates returned to the baseline or removed by a filter, and local
    # maxima of the smoothed signal outside every peak of the base that pass the noise test; at most 200, once per round (a peak
    # added later hides its top: the payload leaves out tops inside a peak)
    suggested_tops <- function() {
      b <- I(st$base); if (is.null(b)) return(numeric(0))
      r <- .pe_res(b); v <- .pe_view(b)
      out <- numeric(0)
      tp <- r$Target_Peaks
      if (is.list(tp) && is.data.frame(tp$candidates) && all(c("status", "rt") %in% names(tp$candidates))) {
        cd <- tp$candidates
        out <- c(out, as.numeric(cd$rt[cd$status %in% c("baseline", "filtered") & is.finite(cd$rt)]))
      }
      ys <- v$ys; n <- v$n
      m <- which(diff(sign(diff(ys))) == -2) + 1L
      if (length(m) && v$np) {
        cov <- integer(n + 1)
        for (i in seq_len(v$np)) { cov[v$s[i]] <- cov[v$s[i]] + 1L; cov[v$e[i] + 1] <- cov[v$e[i] + 1] - 1L }
        inpk <- cumsum(cov)[seq_len(n)] > 0
        m <- m[!inpk[m]]
      }
      if (length(m)) {
        B <- v$ctx$block_pts
        hb <- lcqc:::.pe_noise_block(ys, B)
        prom <- vapply(m, function(k) ys[k] - min(ys[max(1, k - B):min(n, k + B)]), numeric(1))
        h <- v$ctx$h
        ok <- prom >= 3 * hb & (!is.finite(h) | 2 * prom / h >= 3)
        m <- m[ok][order(-prom[ok])]
        m <- utils::head(m, 200)
        t0 <- proc.time()[["elapsed"]]
        for (k in m) {
          if (proc.time()[["elapsed"]] - t0 > 1.5) break
          c1 <- tryCatch(lcqc_peak_edit_candidate(b, rt_click = v$t[k], blank = blank, span = 0), error = function(e) NULL)
          if (isTRUE(c1$ok)) out <- c(out, c1$rt_new)
        }
      }
      utils::head(unique(out), 200)
    }
    # the editor's dialog: the choice for a fused peak, a confirmation, or "Discard your changes?"
    do_dlg <- function(choice) {
      d <- I(st$dlg); p <- I(st$pend)
      if (is.null(d)) { push(); return() }
      st$dlg <- NULL; st$pend <- NULL
      if (d$kind == "confirm") { if (choice == "ok" && is.function(p)) p() else push(); return() }
      if (d$kind == "discard") {
        if (choice == "discard") { close_round(); if (!is.null(on_cancel)) on_cancel() } else push()
        return()
      }
      if (d$kind == "fused") {
        v <- I(st$view)
        if (choice == "merge" && !is.null(p$merge)) { do_merge(p$merge$row, p$peak, v, r = p$merge$r); return() }
        if (choice == "baseline" && !is.null(p$baseline)) {
          r <- commit(rbind(I(st$log), p$baseline$row), r = p$baseline$r)
          if (!is.null(r)) say(.pe_say("Peak %s deleted; its range is now baseline.", list(p$peak), tr, lng()))
          return()
        }
        if (choice == "exclude") {
          # (a step of the history: Undo takes it back, Reset clears it)
          st$undo <- c(I(st$undo), list(hist_entry())); st$redo <- list(); st$nudge <- NULL
          st$excl_new <- unique(c(I(st$excl_new), p$rt))
          say(.pe_say("Peak %s will be left out of the results (Manual Peak Filtering) when you apply.", list(p$peak), tr, lng()))
          push(); return()
        }
        push()
      }
    }
    # Apply (spec 5.4): the log compacted (3.1), the reason on the new rows (required with a database), the exclusions chosen in the
    # dialog as numbers of the edited result; on_apply publishes. A refusal keeps the editor open with its message.
    do_apply <- function(reason) {
      reason <- trimws(as.character(reason)[1]); if (is.na(reason)) reason <- ""
      if (isTRUE(I(.pe_val(reason_required))) && !nzchar(reason)) { say(tr("Give a reason for the edits (a database is connected)."), "warning"); push(); return() }
      if (changes() == 0L) { say(tr("There are no changes to apply.")); push(); return() }
      b <- I(st$base); lg <- I(st$log)
      cl <- if (nrow(lg)) tryCatch(lcqc:::.peak_edit_compact(b, lg, check = TRUE, blank = blank), error = function(e) e) else lg
      if (inherits(cl, "condition")) { tell_refusal(cl); push(); return() }
      ap <- core(I(st$applied)); cc <- core(cl)
      k <- 0L; m <- min(nrow(ap), nrow(cc))
      while (k < m && isTRUE(all.equal(cc[k + 1, , drop = FALSE], ap[k + 1, , drop = FALSE], check.attributes = FALSE))) k <- k + 1L
      if (nrow(cl) > k) {
        new <- (k + 1L):nrow(cl)
        # (as 'at' and 'by': a row that already has a reason keeps it, e.g. an edit re-applied to a new detection or offered again
        # after the restore check; the reason typed now goes to the rows without one)
        r0 <- as.character(cl$reason[new])
        cl$reason[new] <- ifelse(is.na(r0) | !nzchar(trimws(r0)), if (nzchar(reason)) reason else NA_character_, r0)
        cl$at[new][is.na(cl$at[new])] <- stamp(); cl$by[new][is.na(cl$by[new])] <- who()
      }
      r <- replay(cl)
      if (inherits(r, "condition")) { tell_refusal(r); push(); return() }
      rr <- .pe_res(r)
      ex <- which(rr$Chromatogram[[1]][rr$Peak_Extents$ind_finmax] %in% I(st$excl_new))
      res <- tryCatch({ if (is.null(on_apply)) TRUE else on_apply(cl, ex) },
                      lcqc_peak_edit_error = function(e) e, error = function(e) e)
      if (inherits(res, "condition")) { tell_refusal(res); push(); return() }
      if (isFALSE(res)) { push(); return() }
      st$applied <- cl
      close_round()
    }
    do_cancel <- function() {
      if (!I(st$ro) && changes() > 0L) {
        st$dlg <- list(kind = "discard", text = tr("Discard your changes?"),
                       buttons = list(list(choice = "discard", label = tr("Discard"), cls = "btn-danger"),
                                      list(choice = "keep", label = tr("Keep editing"), cls = "btn-default")))
        push(); return()
      }
      close_round(); if (!is.null(on_cancel)) on_cancel()
    }

    # ---- beside and under the figure ----
    output$dialog <- shiny::renderUI({
      d <- st$dlg
      if (is.null(d)) return(NULL)
      shiny::div(class = "pe-dialog", role = "dialog", `aria-modal` = "true",
                 shiny::tags$p(class = "pe-dialog-text", d$text),
                 shiny::div(class = "pe-dialog-buttons", lapply(d$buttons, function(b)
                   shiny::div(class = "pe-dialog-choice",
                              shiny::tags$button(type = "button", class = paste("btn btn-sm", b$cls), `data-pe` = plot_id, `data-pe-act` = "dlg",
                                                 `data-pe-val` = b$choice, b$label),
                              if (!is.null(b$detail)) shiny::tags$span(class = "pe-dialog-detail", b$detail)))))
    })
    output$table <- shiny::renderUI({
      st$seq
      v <- I(st$view); shiny::req(!is.null(v))
      pv <- cur_prev(); at <- auto_table(isTRUE(pv$full))
      tab <- pv$table; ln <- lng()
      ex <- v$t[v$a] %in% c(I(st$excl0), I(st$excl_new))
      j <- match(v$a, at$a)
      diff_of <- function(x, y) is.na(y) || !is.finite(x) || abs(x - y) > 1e-9 * max(1, abs(y))
      words <- c(moved = "moved", merged = "merged", joined = "joined", separated = "separated", split = "split", added = "added", recomputed = "recomputed")
      ew <- vapply(v$edit, function(z) if (is.na(z)) "" else paste(vapply(strsplit(z, ",", fixed = TRUE)[[1]], function(w) tr(.pe_or(words[w], w)), ""), collapse = ", "), "")
      rows <- lapply(seq_len(nrow(tab)), function(i) {
        a0 <- if (is.na(j[i])) NA else at$table$area[j[i]]; h0 <- if (is.na(j[i])) NA else at$table$height[j[i]]
        cls <- paste(if (ex[i]) "pe-excl", if (isTRUE(i == I(st$sel))) "pe-row-sel")
        cell <- function(val, ref, d) shiny::tags$td(class = if (isTRUE(diff_of(val, ref))) "pe-diff", .pe_num(val, d, ln))
        shiny::tags$tr(class = cls, `data-pe-peak` = i,
                       shiny::tags$td(paste0(i, if (!is.na(v$edit[i]) && v$edit[i] != "recomputed") "*" else "")),
                       shiny::tags$td(.pe_num(tab$rt[i], 3, ln)),
                       cell(tab$area[i], a0, 2), shiny::tags$td(.pe_num(tab$pct[i], 2, ln)), cell(tab$height[i], h0, 2),
                       shiny::tags$td(ew[i]))
      })
      shiny::tagList(
        shiny::tags$table(class = "table table-sm pe-table",
                          shiny::tags$thead(shiny::tags$tr(shiny::tags$th(tr("Peak")), shiny::tags$th(tr("RT (min)")), shiny::tags$th(tr("Area")),
                                                           shiny::tags$th(tr("Area, %")), shiny::tags$th(tr("Height")), shiny::tags$th(tr("Edited")))),
                          shiny::tags$tbody(rows)),
        if (isTRUE(pv$pending)) shiny::div(class = "pe-fast pe-updating", shiny::tags$span(tr("Updating the integration…")))
        else if (!isTRUE(pv$full)) shiny::div(class = "pe-fast",
                                         shiny::tags$span(tr("Values from straight group baselines (the integration of tab 5 is slow on this chromatogram).")),
                                         shiny::tags$button(type = "button", class = "btn btn-sm btn-outline-secondary", `data-pe` = plot_id,
                                                            `data-pe-act` = "refresh", tr("Refresh"))))
    })
    output$caption <- shiny::renderUI({
      st$seq
      v <- I(st$view); shiny::req(!is.null(v))
      ia <- .pe_integ_args(I(.pe_val(integ_args)))
      cw <- if (identical(ia$crit_w, "auto")) {
        w <- suppressWarnings(min(as.numeric(v$res$Peak_Extents$inf_wd), na.rm = TRUE))
        .pe_say("automatic (%s points)", list(if (is.finite(w)) w else NA), tr, lng())
      } else .pe_say("%s points", list(ia$crit_w), tr, lng())
      pv <- cur_prev()
      txt <- if (isTRUE(pv$full) || isTRUE(pv$pending)) sprintf(gsub("%(?!s)", "%%", tr("Integration: %s, critical width %s (tab 5 settings)."), perl = TRUE),
                                                  tr(.pe_or(.pe_method_word[ia$method], ia$method)), cw)
             else tr("Integration preview: straight baselines between the group limits; press Refresh for the integration of tab 5.")
      shiny::tags$span(txt)
    })
    output$status <- shiny::renderUI({
      st$seq
      v <- I(st$view); s <- I(st$sel); m <- I(st$mode)
      hint <- switch(m, split = tr("Click inside a peak where it should be split. Esc: back to selecting."),
                     add = tr("Click near the top of the peak to add (circles: tops that no peak holds). Esc: back to selecting."),
                     draw = tr("Drag from the start to the end of the peak; the ends follow the trace. Esc: back to selecting."),
                     tr("Click a peak to select it; drag a start, an end or a drop line sideways; right-click a peak for its commands. Keys: Del, Ctrl+Z, Ctrl+Y, arrows."))
      if (is.null(v) || is.na(s) || s > v$np) return(shiny::tags$span(class = "pe-hint", hint))
      g <- v$grp[s]; p1 <- v$gi1[g]; p2 <- v$gi2[g]; ln <- lng()
      txt <- .pe_say("Peak %s · %s min · %s–%s min · type %s · group %s (peaks %s–%s)",
                     list(s, v$t[v$a[s]], v$t[v$s[s]], v$t[v$e[s]], .pe_or(v$ptype[s], "-"), g, p1, p2), tr, ln, v$tdig)
      shiny::tagList(shiny::tags$span(class = "pe-sel", txt), shiny::tags$span(class = "pe-hint", hint))
    })
    output$edits <- shiny::renderUI({
      st$seq
      r <- I(st$cur); shiny::req(!is.null(r))
      lines <- tryCatch(lcqc_peak_edit_text(r), error = function(e) character(0))
      ex <- excl_live()
      if (!length(lines) && !length(ex)) return(shiny::tags$span(class = "pe-none", tr("No manual edits.")))
      lines <- tryCatch(tr_info(lines), error = function(e) lines)
      shiny::tags$details(class = "pe-edit-list", open = NA,
                          shiny::tags$summary(.pe_say("Manual edits: %s", list(length(lines)), tr, lng())),
                          shiny::tags$ol(lapply(lines, shiny::tags$li)),
                          if (length(ex)) shiny::tags$p(.pe_say("Left out of the results on Apply: %s peaks.", list(length(ex)), tr, lng())))
    })

    list(open = function(log = NULL, unapplied = FALSE, stale = FALSE) open_round(log, unapplied, stale),
         close = function() close_round(),
         is_open = shiny::reactive(st$open),
         log = shiny::reactive(st$log),
         result = shiny::reactive(st$cur),
         selected = shiny::reactive(st$sel),
         mode = shiny::reactive(st$mode),
         seq = shiny::reactive(st$seq),
         dialog = shiny::reactive(st$dlg),
         state = st)
  })
}
