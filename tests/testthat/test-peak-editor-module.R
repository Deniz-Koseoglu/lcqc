#Peak editor PE2 (design/peak_editor_spec.md, sections 5.1-5.4 and 8, "Module"): the editor's Shiny module
#(inst/shiny-app/utils/peak_editor.R), driven through its input protocol with shiny::testServer() and a notify stub (simdisR
#pattern): every command, the clamps and their single notice, join by drag, separate, merge from either peak, the fused-peak
#delete choice, the split-peak, Target and method-window warnings, snapping, refusals with one message, undo, redo, reset, nudge
#coalescing, history rebuilt on opening, read-only mode, Apply and Cancel, the integration preview against chrom_skim(), the
#modes with split, add and draw, the suggested tops, the words in the app language (zz_peak_editor.json) and the prefix rule of
#4.8 (each prefix of the editor's log, replayed from the base, is the editor's state after that many gestures). The browser side
#(www/js/lcqc-peak-editor.js) is checked in a real browser (PE5).

pe2_q <- function(e) suppressWarnings(suppressMessages({ o <- NULL; invisible(utils::capture.output(o <- e)); o }))
pe2_skip <- function() {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  for (p in c("shiny", "plotly", "htmlwidgets", "htmltools", "jsonlite")) skip_if_not_installed(p)
}
#The module, sourced into its own environment (as the app sources utils/*.R)
pe2_env <- local({ e <- NULL; function() {
  if (is.null(e)) { e <<- new.env(); sys.source(file.path(shiny_app_dir, "utils", "peak_editor.R"), envir = e, keep.source = FALSE) }
  e
} })
#Synthetic chromatograms (as in test-peak-edit.R): Gaussian peaks c(rt, height, sd) on white noise
pe2_gch <- function(pk, n = 2500, dt = 0.002, noise = 0.05, seed = 1) {
  set.seed(seed)
  t <- seq(0, by = dt, length.out = n)
  y <- rowSums(sapply(pk, function(p) p[2]*exp(-0.5*((t - p[1])/p[3])^2))) + stats::rnorm(n, sd = noise)
  data.frame(Time = t, Signal = y)
}
pe2_cache <- new.env()
pe2_det <- function(key) {
  if (is.null(pe2_cache[[key]])) pe2_cache[[key]] <- pe2_q(switch(key,
    pair = chrom_detect(pe2_gch(list(c(1.0, 100, 0.02), c(2.0, 100, 0.02), c(2.075, 60, 0.02), c(3.5, 80, 0.025))), plotset = "none"),
    pair_tp = chrom_detect(pe2_gch(list(c(1.0, 100, 0.02), c(2.0, 100, 0.02), c(2.075, 60, 0.02), c(3.5, 80, 0.025))), npeaks = 3,
                           tp_escalate = FALSE, plotset = "none"),
    small = chrom_detect(pe2_gch(list(c(1.0, 100, 0.02), c(2.0, 1.5, 0.02), c(3.5, 80, 0.025))), amp_thres = 10, plotset = "none"),
    simlc1 = chrom_detect(lcqc::simlc1, plotset = "none")))
  pe2_cache[[key]]
}
pe2_pk <- function(x) (if (is.list(x[["results"]])) x[["results"]] else x)[["Peak_Extents"]]
pe2_tt <- function(x) (if (is.list(x[["results"]])) x[["results"]] else x)[["Chromatogram"]][[1]]
#The part of a result the edits decide (as .pe_core(), without the edit lines)
pe2_core <- function(x) { r <- if (is.list(x[["results"]])) x[["results"]] else x; r$Peak_Edits <- NULL; r$information <- NULL; r }
#A translator for the app language 'lang' from the per-tab JSON files (the app merges them the same way); "en": the keys
pe2_tr <- function(lang = "en") {
  if (lang == "en") return(list(t = function(x) x))
  fs <- setdiff(list.files(file.path(shiny_app_dir, "www", "i18n"), "[.]json$", full.names = TRUE),
                file.path(shiny_app_dir, "www", "i18n", "translation.json"))
  tab <- unlist(lapply(fs, function(f) {
    tr <- jsonlite::read_json(f)$translation
    stats::setNames(vapply(tr, function(x) as.character(x[[lang]] %||% x$en), ""), vapply(tr, function(x) x$en, ""))
  }))
  tab <- tab[!duplicated(names(tab))]
  list(t = function(x) { h <- unname(tab[x]); ifelse(is.na(h), x, h) })
}
#The module's arguments: 'told' collects the notices (text and type), 'got' what on_apply and on_cancel received
pe2_args <- function(det, ..., lang = "en", rec = new.env()) {
  rec$told <- character(0); rec$types <- character(0); rec$applied <- NULL; rec$cancelled <- 0L
  #(fast_secs = Inf: a busy test machine never switches the preview to straight baselines, except where a test asks for it)
  utils::modifyList(list(id = "lcqc_pe", base = det, preview_delay = 0, fast_secs = Inf, i18n = pe2_tr(lang), lang = lang,
                         notify = function(t, type = "message") { rec$told <- c(rec$told, t); rec$types <- c(rec$types, type) },
                         on_apply = function(log, exclude) { rec$applied <- list(log = log, exclude = exclude); TRUE },
                         on_cancel = function() rec$cancelled <- rec$cancelled + 1L, login = "tester"),
                    list(...))
}
#An event of the browser
pe2_ev <- local({ k <- 0L; function(session, ...) { k <<- k + 1L; session$setInputs(ev = c(list(...), list(nonce = k))) } })

# ---- helpers of the module ------------------------------------------------------------------------------------------------------

test_that("the view holds the package's own bounds for every handle and split range; message values are formatted by kind", {
  pe2_skip(); e <- pe2_env()
  det <- pe2_det("simlc1"); v <- e$.pe_view(det); pe <- pe2_pk(det); tt <- pe2_tt(det)
  expect_identical(v$np, nrow(pe))
  for (g in seq_len(v$G)) {
    expect_identical(unname(tt[v$b_start[g, ]]), unname(lcqc_peak_edit_bounds(det, pe$rt_finmax[v$gi1[g]], "start")))
    expect_identical(unname(tt[v$b_end[g, ]]), unname(lcqc_peak_edit_bounds(det, pe$rt_finmax[v$gi2[g]], "end")))
  }
  for (i in which(!v$last)) expect_identical(unname(tt[v$b_drop[i, ]]), unname(lcqc_peak_edit_bounds(det, pe$rt_finmax[i], "drop")))
  for (i in seq_len(v$np)) {
    sb <- lcqc_peak_edit_bounds(det, pe$rt_finmax[i], "split")
    expect_identical(ifelse(is.na(v$split[i, ]), NA, tt[pmax(1, v$split[i, ])]), c(sb["left", ], sb["right", ]), ignore_attr = TRUE)
  }
  #the kinds of the values of a template: times (followed by " min", or joined to one by "and", "to" or a dash) and numbers
  expect_identical(e$.pe_arg_kinds(lcqc:::.PE_KEYS$b_start), c("t", "t", "t"))
  expect_identical(e$.pe_arg_kinds(lcqc:::.PE_KEYS$sn), c("t", "n", "n"))
  expect_identical(e$.pe_arg_kinds(lcqc:::.PE_KEYS$in_peak), "n")
  expect_identical(e$.pe_arg_kinds("Peak %s · %s min · %s–%s min"), c("n", "t", "t", "t"))
  expect_identical(e$.pe_arg_kinds(lcqc:::.PE_KEYS$detected), c("t", "t", "n"))
  #times with the decimals of the sampling interval, the decimal comma in Russian and Turkish, peak numbers whole
  expect_identical(e$.pe_say(lcqc:::.PE_KEYS$sn, list(2.0421, 1.8, 3), lang = "en", tdig = 3L),
                   "The signal at 2.042 min does not rise clearly above the noise (S/N 1.8; at least 3 is needed).")
  ru <- pe2_tr("ru")$t
  expect_identical(e$.pe_say(lcqc:::.PE_KEYS$sn, list(2.0421, 1.8, 3), ru, "ru", 3L),
                   "Сигнал при 2,042 мин не поднимается явно над шумом (S/N 1,8; нужно не менее 3).")
  #a translation that lost a value falls back to English
  expect_identical(e$.pe_say("Peak %s merged into peak %s.", list(2, 3), function(x) "Peak merged.", "en"), "Peak 2 merged into peak 3.")
})

test_that("the figure: the traces in a fixed order with their uids, handles for every limit; the modal carries its script and words", {
  pe2_skip(); e <- pe2_env()
  det <- pe2_det("pair"); v <- e$.pe_view(det)
  pl <- e$.pe_payload(v, e$.pe_quick(v), sel = 2L, act = "drop:2")
  w <- e$.pe_plot(v, pl, cfg = list(mode = "select"))
  expect_identical(vapply(w$x$data, function(d) d$uid, ""), paste0("pe-", names(e$.pe_traces)))
  expect_identical(w$x$data[[1]]$type, "scattergl")
  nm <- vapply(pl$shapes, function(s) s$name, "")
  expect_setequal(nm, c(paste0("pe:start:", 1:3), paste0("pe:end:", 1:3), "pe:drop:2"))
  #(upright bars, at least 8 % of the height: sideways handles)
  for (s in pl$shapes) { expect_identical(s$x0, s$x1); expect_true(abs(s$y1 - s$y0) >= 0.08 * diff(range(v$y)) - 1e-9) }
  expect_identical(pl$traces$labels$text, c("1", "2", "3", "4"))
  #the modal: role toolbar, the editor's own script and style, no edit tools when read-only
  md <- e$.pe_modal(shiny::NS("lcqc_pe"), identity, "Edit peaks")
  html <- as.character(md)
  expect_match(html, 'role="toolbar"', fixed = TRUE)
  expect_match(html, 'data-pe-act="cmd" data-pe-val="merge:left"', fixed = TRUE)
  dep <- htmltools::findDependencies(md)
  expect_true(any(vapply(dep, function(d) identical(d$name, "lcqc-peak-editor") && "js/lcqc-peak-editor.js" %in% d$script, logical(1))))
  expect_true(file.exists(file.path(shiny_app_dir, "www", "js", "lcqc-peak-editor.js")))
  expect_true(file.exists(file.path(shiny_app_dir, "www", "lcqc-peak-editor.css")))
  ro <- as.character(e$.pe_modal(shiny::NS("lcqc_pe"), identity, "Edit peaks", ro = TRUE))
  expect_false(grepl('data-pe-act="cmd"', ro, fixed = TRUE)); expect_false(grepl('data-pe-act="apply"', ro, fixed = TRUE))
})

test_that("snapping: a drop line to the lowest smoothed point within 6 px, a split line to a valley or where clicked, drawn ends onto outer limits", {
  pe2_skip(); e <- pe2_env()
  det <- pe2_det("pair"); v <- e$.pe_view(det)
  k <- v$e[2]; b <- v$b_drop[2, ]
  got <- e$.pe_snap_drop(v, k + 3L, b, 6L)
  rg <- max(b[1], k + 3L - 6L):min(b[2], k + 3L + 6L)
  expect_identical(got, rg[which.min(v$ys[rg])])
  #a split line: the valley of the pair merged by the Target mode, and a flank without valley (stays)
  tp <- pe2_det("pair_tp"); vt <- e$.pe_view(tp)
  i <- which.min(abs(vt$t[vt$a] - 2.0)); dv <- v$e[2]
  s <- e$.pe_snap_split(vt, i, dv + 4L, 6L)
  expect_true(abs(s - dv) <= 2)
  expect_true(vt$ys[s] < vt$ys[s - 1L] && vt$ys[s] < vt$ys[s + 1L])
  fl <- vt$a[i] - 8L
  expect_identical(e$.pe_snap_split(vt, i, fl, 3L), fl)
  #drawn ends
  ge <- v$t[v$e[v$gi2[1]]]; gs <- v$t[v$s[v$gi1[3]]]
  expect_identical(e$.pe_draw_ends(v, gs - 0.004, ge + 0.006, 0.012), c(ge, gs))
  expect_identical(e$.pe_draw_ends(v, 1.5, 1.6, 0.012), c(1.5, 1.6))
})

# ---- the module through its input protocol -------------------------------------------------------------------------------------

test_that("a dragged limit is clamped with one notice; a drag onto the next group joins; separate; refusals give one message and no row", {
  pe2_skip(); e <- pe2_env(); rec <- new.env()
  det <- pe2_det("pair"); pe <- pe2_pk(det); tt <- pe2_tt(det)
  shiny::testServer(e$.pe_server, args = pe2_args(det, rec = rec), {
    session$returned$open(); st <- session$returned$state
    expect_true(shiny::isolate(st$open))
    #the end of group 1 dragged far right (without the join gesture): held at its highest index, one notice after the edit
    hi <- lcqc_peak_edit_bounds(det, pe$rt_finmax[1], "end")[["hi"]]
    pe2_ev(session, type = "move", handle = "end:1", x = 1.98, px = 0.002, join = FALSE)
    lg <- shiny::isolate(st$log)
    expect_identical(nrow(lg), 1L); expect_identical(lg$action, "set"); expect_identical(lg$limit, "end"); expect_identical(lg$rt_to, hi)
    expect_identical(lg$rt_from, pe$rt_ends[1]); expect_identical(lg$by, "tester"); expect_false(is.na(lg$at))
    expect_identical(rec$told, "Held at 1.914 min: the limit cannot run into the neighbouring peak.")
    expect_identical(shiny::isolate(st$sel), 1L); expect_identical(shiny::isolate(st$act), "end:1")
    #the start of group 1 dragged into the peak's upper part
    rec$told <- character(0)
    pe2_ev(session, type = "move", handle = "start:1", x = 1.0, px = 0.002)
    expect_identical(shiny::isolate(st$log)$rt_to[2], lcqc_peak_edit_bounds(det, pe$rt_finmax[1], "start")[["hi"]])
    expect_match(rec$told, "the limit cannot enter the upper part of the peak", fixed = TRUE)
    #join by dragging the end of group 1 onto the start of group 2: one group, one common baseline
    rec$told <- character(0)
    pe2_ev(session, type = "move", handle = "end:1", x = pe$rt_starts[2], px = 0.002, join = TRUE)
    lg <- shiny::isolate(st$log)
    expect_identical(lg$action[3], "join"); expect_false(is.na(lg$rt_to[3]))
    expect_identical(pe2_pk(shiny::isolate(st$cur))$group[1:3], c(1, 1, 1))
    expect_match(rec$told, "^Groups joined at ")
    #separate the pair (peaks 2 and 3 now): valley to valley
    pe2_ev(session, type = "select", x = 2.0)
    expect_identical(shiny::isolate(st$sel), 2L)
    pe2_ev(session, type = "cmd", name = "separate", side = "right")
    p <- pe2_pk(shiny::isolate(st$cur))
    expect_identical(shiny::isolate(st$log)$action[4], "separate")
    expect_true(p$ind_ends[2] + 1L == p$ind_starts[3]); expect_identical(p$rb_type[2], "B")
    #a refusal: merge of a peak with a neighbour in another group gives one message, no row, the state as it was
    n0 <- nrow(shiny::isolate(st$log)); rec$told <- character(0); rec$types <- character(0)
    pe2_ev(session, type = "cmd", name = "merge", side = "right")
    expect_identical(nrow(shiny::isolate(st$log)), n0)
    expect_identical(rec$told, sprintf(lcqc:::.PE_KEYS$nb_sep_right, "2.000"))
    expect_identical(rec$types, "warning")
    #a command with nothing selected
    pe2_ev(session, type = "select")
    rec$told <- character(0)
    pe2_ev(session, type = "cmd", name = "delete")
    expect_identical(rec$told, "Select a peak first.")
  })
})

test_that("merge from either peak gives the same row; the split-peak warning asks first; undo, redo, reset and undoing the reset", {
  pe2_skip(); e <- pe2_env(); rec <- new.env()
  det <- pe2_det("pair"); pe <- pe2_pk(det)
  rows <- list()
  for (from in c("left", "right")) shiny::testServer(e$.pe_server, args = pe2_args(det, rec = rec), {
    session$returned$open(); st <- session$returned$state
    pe2_ev(session, type = "select", x = if (from == "left") 2.0 else 2.075)
    pe2_ev(session, type = "cmd", name = "merge", side = if (from == "left") "right" else "left")
    d <- shiny::isolate(st$dlg)
    expect_identical(d$kind, "confirm")
    expect_match(d$text, "This may be a split peak", fixed = TRUE)
    expect_identical(nrow(shiny::isolate(st$log)), 0L)
    pe2_ev(session, type = "dlg", choice = "ok")
    rows[[from]] <<- shiny::isolate(st$log)[, c("action", "rt_apex", "how")]
    expect_identical(nrow(pe2_pk(shiny::isolate(st$cur))), 3L)
    if (from == "right") {
      #undo, redo, reset and the reset undone
      pe2_ev(session, type = "undo"); expect_identical(nrow(shiny::isolate(st$log)), 0L)
      rec$told <- character(0)
      pe2_ev(session, type = "undo"); expect_identical(rec$told, "Nothing to undo.")
      pe2_ev(session, type = "redo"); expect_identical(nrow(shiny::isolate(st$log)), 1L)
      pe2_ev(session, type = "reset"); expect_identical(nrow(shiny::isolate(st$log)), 0L)
      expect_identical(pe2_core(shiny::isolate(st$cur)), pe2_core(det))
      pe2_ev(session, type = "undo"); expect_identical(nrow(shiny::isolate(st$log)), 1L)
      #a cancelled warning commits nothing
      pe2_ev(session, type = "select", x = 1.0)
      pe2_ev(session, type = "move", handle = "end:1", x = 1.2, px = 0.002)
      expect_identical(nrow(shiny::isolate(st$log)), 2L)
      expect_length(shiny::isolate(st$redo), 0)
    }
  })
  expect_identical(rows$left, rows$right)
  expect_identical(rows$left$how, "left"); expect_identical(rows$left$rt_apex, pe$rt_finmax[3])
})

test_that("delete: a peak on its own becomes baseline; a fused peak opens the choice, and each choice gives its result", {
  pe2_skip(); e <- pe2_env(); rec <- new.env()
  det <- pe2_det("pair"); pe <- pe2_pk(det)
  run <- function(choice) shiny::testServer(e$.pe_server, args = pe2_args(det, rec = rec), {
    session$returned$open(); st <- session$returned$state
    pe2_ev(session, type = "select", x = 2.075)
    pe2_ev(session, type = "cmd", name = "delete")
    d <- shiny::isolate(st$dlg)
    expect_identical(d$kind, "fused")
    expect_identical(vapply(d$buttons, function(b) b$choice, ""), c("merge", "baseline", "exclude", "cancel"))
    #(the neighbours' area change of each choice, from the preview)
    expect_match(d$buttons[[2]]$detail, "^peak 2: area ")
    pe2_ev(session, type = "dlg", choice = choice)
    if (choice == "merge") { expect_identical(shiny::isolate(st$dlg)$kind, "confirm"); pe2_ev(session, type = "dlg", choice = "ok") }
    lg <- shiny::isolate(st$log)
    switch(choice,
      merge = { expect_identical(lg$action, "merge"); expect_identical(lg$rt_apex, pe$rt_finmax[3]) },
      baseline = { expect_identical(lg$action, "delete"); expect_identical(pe2_pk(shiny::isolate(st$cur))$rb_type[2], "B") },
      exclude = {
        expect_identical(nrow(lg), 0L)
        pe2_ev(session, type = "apply", reason = "")
        expect_identical(nrow(rec$applied$log), 0L); expect_identical(rec$applied$exclude, 3L)
        expect_false(shiny::isolate(st$open))
      },
      cancel = { expect_identical(nrow(lg), 0L); expect_null(shiny::isolate(st$dlg)) })
    if (choice == "baseline") {
      #the lone peak 1: deleted at once
      pe2_ev(session, type = "select", x = 1.0); pe2_ev(session, type = "cmd", name = "delete")
      expect_null(shiny::isolate(st$dlg))
      expect_identical(shiny::isolate(st$log)$action, c("delete", "delete"))
      expect_identical(nrow(pe2_pk(shiny::isolate(st$cur))), 2L)
    }
  })
  for (ch in c("merge", "baseline", "exclude", "cancel")) run(ch)
})

test_that("warnings: a peak kept by the Target mode, a peak claimed by a method window (delete, split), an add in an empty window", {
  pe2_skip(); e <- pe2_env(); rec <- new.env()
  tp <- pe2_det("pair_tp"); pe <- pe2_pk(tp); tt <- pe2_tt(tp)
  i2 <- which.min(abs(pe$rt_finmax - 2.0))
  win <- function(r) data.frame(name = c("caffeine", "theobromine"), lo = c(1.95, 2.9), hi = c(2.2, 3.1), peak = c(i2, NA))
  shiny::testServer(e$.pe_server, args = pe2_args(tp, rec = rec, method_windows = win), {
    session$returned$open(); st <- session$returned$state
    pe2_ev(session, type = "select", x = 1.0); pe2_ev(session, type = "cmd", name = "delete")
    d <- shiny::isolate(st$dlg)
    expect_identical(d$kind, "confirm"); expect_match(d$text, "kept by the target number of peaks", fixed = TRUE)
    pe2_ev(session, type = "dlg", choice = "cancel"); expect_identical(nrow(shiny::isolate(st$log)), 0L)
    #a split of the claimed peak (at the valley of the pair) names the window
    v <- shiny::isolate(st$view)
    pe2_ev(session, type = "mode", name = "split")
    pe2_ev(session, type = "split", x = 2.042, px = 0.002)
    d <- shiny::isolate(st$dlg)
    expect_identical(d$kind, "confirm"); expect_match(d$text, "(caffeine) is claimed by a method window", fixed = TRUE)
    pe2_ev(session, type = "dlg", choice = "ok")
    lg <- shiny::isolate(st$log)
    expect_identical(lg$action, "split")
    expect_identical(shiny::isolate(st$mode), "select")
    expect_match(utils::tail(rec$told, 1), "^Peak 2 split at 2\\.04[0-9] min; the new peak 3 has its top at 2\\.07[0-9] min\\.$")
    expect_identical(shiny::isolate(st$sel), 3L)
  })
  #an add in a window that claims no peak names the window and asks first
  sm <- pe2_det("small")
  win2 <- function(r) data.frame(name = "theobromine", lo = 1.9, hi = 2.1, peak = NA_integer_)
  shiny::testServer(e$.pe_server, args = pe2_args(sm, rec = rec, method_windows = win2), {
    session$returned$open(); st <- session$returned$state
    pe2_ev(session, type = "mode", name = "add")
    pe2_ev(session, type = "add", x = 2.006, xmin = 1.5, xmax = 2.5)
    d <- shiny::isolate(st$dlg)
    expect_identical(d$kind, "confirm")
    expect_identical(d$text, "This peak lies in the window of theobromine; LCQC will identify it as theobromine.")
    expect_identical(nrow(shiny::isolate(st$log)), 0L)
    pe2_ev(session, type = "dlg", choice = "ok")
    expect_identical(shiny::isolate(st$log)$action, "add")
  })
})

test_that("a slow integration falls back to straight group baselines until Refresh; the automatic integration on request; the widget", {
  pe2_skip(); e <- pe2_env(); rec <- new.env()
  det <- pe2_det("pair")
  shiny::testServer(e$.pe_server, args = pe2_args(det, rec = rec, fast_secs = -1), {
    session$returned$open(); st <- session$returned$state
    expect_true(shiny::isolate(st$fast))
    expect_length(grep("takes .* s: the baselines are drawn as straight lines", rec$told), 1L)
    pe2_ev(session, type = "move", handle = "end:1", x = 1.2, px = 0.002)
    pv <- shiny::isolate(st$prev)
    expect_false(pv$full)
    expect_match(as.character(output$table$html), 'data-pe-act="refresh"', fixed = TRUE)
    expect_match(as.character(output$caption$html), "straight baselines between the group limits", fixed = TRUE)
    #(the straight group line: from the trace at the group's start to the trace at its end)
    v <- shiny::isolate(st$view)
    expect_identical(pv$bl$y[1:2], v$y[c(v$s[1], v$e[1])])
    pe2_ev(session, type = "refresh")
    expect_true(shiny::isolate(st$prev)$full)
    #the automatic integration: grey lines of the base, shown on request
    expect_null(shiny::isolate(st$auto_prev))
    pe2_ev(session, type = "auto", on = TRUE)
    ap <- shiny::isolate(st$auto_prev)
    expect_true(sum(!is.na(ap$x)) > 0)
    expect_equal(ap$a, pe2_pk(det)$ind_finmax)
    #the widget: the editor's traces and the browser hook
    w <- output$plot
    expect_match(w, "lcqcPE.attach", fixed = TRUE)
    expect_match(w, '"uid":"pe-gesture"', fixed = TRUE)
  })
})

test_that("split: outside the bounds one message and no row; snapping to the valley only with snap on", {
  pe2_skip(); e <- pe2_env(); rec <- new.env()
  tp <- pe2_det("pair_tp"); pe <- pe2_pk(tp); tt <- pe2_tt(tp)
  i2 <- which.min(abs(pe$rt_finmax - 2.0)); a <- pe$ind_finmax[i2]
  shiny::testServer(e$.pe_server, args = pe2_args(tp, rec = rec), {
    session$returned$open(); st <- session$returned$state
    pe2_ev(session, type = "snap", on = FALSE)
    pe2_ev(session, type = "mode", name = "split")
    rec$told <- character(0)
    pe2_ev(session, type = "split", x = tt[a + 1L], px = 0.002)
    expect_identical(nrow(shiny::isolate(st$log)), 0L)
    expect_length(rec$told, 1L)
    expect_identical(rec$told, sprintf(lcqc:::.PE_KEYS$split_b, formatC(tt[a], format = "f", digits = 3), formatC(tt[a + 1L], format = "f", digits = 3)))
    #with snap off the line stays where clicked (if the part there is a peak); with snap on it goes to the valley
    dv <- pe2_pk(pe2_det("pair"))$ind_ends[2]
    pe2_ev(session, type = "split", x = tt[dv + 3L], px = 0.002)
    lg <- shiny::isolate(st$log)
    if (nrow(lg)) expect_identical(lg$rt_to, tt[dv + 3L])
    pe2_ev(session, type = "undo")
    pe2_ev(session, type = "snap", on = TRUE)
    pe2_ev(session, type = "mode", name = "split")
    pe2_ev(session, type = "split", x = tt[dv + 3L], px = 0.002)
    lg <- shiny::isolate(st$log)
    expect_identical(nrow(lg), 1L)
    v <- e$.pe_view(tp)
    expect_identical(lg$rt_to, tt[e$.pe_snap_split(v, i2, dv + 3L, 6L)])
    #a click outside every peak
    pe2_ev(session, type = "mode", name = "split")
    rec$told <- character(0)
    pe2_ev(session, type = "split", x = 0.3, px = 0.002)
    expect_identical(rec$told, "Click inside a peak to split it.")
  })
})

test_that("add: a click near a missed top (the visible span as tolerance), refusals on noise in the app language, draw onto an outer limit", {
  pe2_skip(); e <- pe2_env(); rec <- new.env()
  sm <- pe2_det("small"); pe <- pe2_pk(sm); tt <- pe2_tt(sm)
  shiny::testServer(e$.pe_server, args = pe2_args(sm, rec = rec), {
    session$returned$open(); st <- session$returned$state
    pe2_ev(session, type = "mode", name = "add")
    expect_identical(shiny::isolate(st$mode), "add")
    #suggested tops: computed once per round, the missed peak among them
    tops <- shiny::isolate(st$tops)
    expect_true(any(abs(tops - 2.0) < 0.01))
    st$tops <- -1
    pe2_ev(session, type = "mode", name = "select"); pe2_ev(session, type = "mode", name = "add")
    expect_identical(shiny::isolate(st$tops), -1)
    #a click near the top, with the visible span
    cd <- lcqc_peak_edit_candidate(sm, rt_click = 2.006, span = 1)
    pe2_ev(session, type = "add", x = 2.006, xmin = 1.5, xmax = 2.5)
    lg <- shiny::isolate(st$log)
    expect_identical(lg$action, "add"); expect_identical(lg$how, "click")
    expect_identical(c(lg$rt_lo, lg$rt_hi, lg$rt_new), c(cd$rt_lo, cd$rt_hi, cd$rt_new))
    expect_identical(shiny::isolate(st$mode), "select"); expect_identical(shiny::isolate(st$sel), 2L)
    expect_identical(utils::tail(rec$told, 1), sprintf("Peak 2 added, top at %s min (S/N %s).", formatC(cd$rt_new, format = "f", digits = 3),
                                                       format(round(cd$sn_own, 1), nsmall = 0)))
    #the flat baseline: refused by the noise test, one message, no row (Add mode again: an add returns to selecting)
    pe2_ev(session, type = "mode", name = "add")
    rec$told <- character(0)
    pe2_ev(session, type = "add", x = 2.6, xmin = 0, xmax = 5)
    expect_identical(nrow(shiny::isolate(st$log)), 1L)
    expect_length(rec$told, 1L); expect_match(rec$told, "does not rise clearly above the noise", fixed = TRUE)
    #a click inside a peak
    rec$told <- character(0)
    pe2_ev(session, type = "add", x = 1.0, xmin = 0.5, xmax = 1.5)
    expect_identical(rec$told, "That top lies inside peak 1; use Split to separate it.")
    #draw: an end within 6 px of a group's outer limit goes onto it
    pe2_ev(session, type = "undo")
    pe2_ev(session, type = "mode", name = "draw")
    rec$told <- character(0)
    pe2_ev(session, type = "draw", x0 = 2.07, x1 = pe$rt_ends[1] + 0.006, px = 0.002)
    lg <- shiny::isolate(st$log)
    cd2 <- lcqc_peak_edit_candidate(sm, rt_lo = pe$rt_ends[1], rt_hi = 2.07)
    if (isTRUE(cd2$ok)) {
      expect_identical(lg$how, "draw"); expect_identical(lg$rt_lo, pe$rt_ends[1])
      expect_identical(pe2_pk(shiny::isolate(st$cur))$group[1:2], c(1, 1))
    } else {
      expect_identical(nrow(lg), 0L)
      expect_identical(rec$told, e$.pe_refusal(cd2, identity, "en", 3L))
    }
    #a drawn line that ends on nothing keeps its ends (on data points)
    pe2_ev(session, type = "undo"); pe2_ev(session, type = "mode", name = "draw")
    pe2_ev(session, type = "draw", x0 = 2.0703, x1 = 1.9298, px = 0.002)
    lg <- shiny::isolate(st$log)
    expect_identical(c(lg$rt_lo, lg$rt_hi), tt[c(which.min(abs(tt - 1.93)), which.min(abs(tt - 2.07)))])
  })
  #the same refusal in Russian
  shiny::testServer(e$.pe_server, args = pe2_args(sm, rec = rec, lang = "ru"), {
    session$returned$open()
    pe2_ev(session, type = "mode", name = "add")
    rec$told <- character(0)
    pe2_ev(session, type = "add", x = 2.6, xmin = 0, xmax = 5)
    expect_length(rec$told, 1L)
    expect_match(rec$told, "^Сигнал при 2,[56][0-9]* мин")
    expect_false(grepl("[A-Za-z]{4,}", gsub("S/N", "", rec$told)))
  })
})

test_that("nudges of the active handle: one point (Shift: 10), consecutive nudges within one second are one edit", {
  pe2_skip(); e <- pe2_env(); rec <- new.env()
  det <- pe2_det("pair"); pe <- pe2_pk(det); tt <- pe2_tt(det)
  clock <- 1000
  shiny::testServer(e$.pe_server, args = pe2_args(det, rec = rec, now = function() as.POSIXct(clock, origin = "1970-01-01", tz = "UTC")), {
    session$returned$open(); st <- session$returned$state
    pe2_ev(session, type = "nudge", dir = 1)
    expect_identical(rec$told, "Select a limit first: click a start, an end or a drop line.")
    pe2_ev(session, type = "select", handle = "drop:2")
    expect_identical(shiny::isolate(st$act), "drop:2"); expect_identical(shiny::isolate(st$sel), 2L)
    pe2_ev(session, type = "nudge", dir = -1)
    clock <<- clock + 0.4
    expect_identical(shiny::isolate(st$log)$rt_to, tt[pe$ind_ends[2] - 1L])
    rec$told <- character(0)
    pe2_ev(session, type = "nudge", dir = -1, big = TRUE)
    lg <- shiny::isolate(st$log)
    expect_identical(nrow(lg), 1L)
    #(10 points to the left would enter the upper part of peak 2: held at the bound, with its notice)
    expect_identical(lg$rt_to, lcqc_peak_edit_bounds(det, pe$rt_finmax[2], "drop")[["lo"]]); expect_identical(lg$rt_from, pe$rt_ends[2])
    expect_match(rec$told, "^Held at ")
    expect_length(shiny::isolate(st$undo), 1L)
    clock <<- clock + 2
    pe2_ev(session, type = "nudge", dir = 1)
    expect_identical(nrow(shiny::isolate(st$log)), 2L)
    expect_identical(shiny::isolate(st$act), "drop:2")
    #snap does not move a group's start or end: the start goes to the point dropped on
    pe2_ev(session, type = "move", handle = "start:1", x = tt[pe$ind_starts[1] + 3L] + 0.0004, px = 0.002)
    expect_identical(utils::tail(shiny::isolate(st$log)$rt_to, 1), tt[pe$ind_starts[1] + 3L])
  })
})

test_that("opening with a saved log rebuilds the history; read-only mode refuses edits; Apply and Cancel", {
  pe2_skip(); e <- pe2_env(); rec <- new.env()
  det <- pe2_det("pair"); pe <- pe2_pk(det)
  saved <- lcqc_peak_edits(list(action = c("set", "delete"), rt_apex = pe$rt_finmax[c(1, 4)], limit = c("end", NA),
                                rt_to = c(lcqc_peak_edit_bounds(det, pe$rt_finmax[1], "end")[["hi"]], NA), reason = c("first", "first")))
  ed <- lcqc_peak_edit(det, saved)
  #history = every prefix of the applied log; Apply is off until something changes; the reason is required with a database
  shiny::testServer(e$.pe_server, args = pe2_args(det, rec = rec, applied_log = saved, reason_required = TRUE, published = ed, excluded = 2L), {
    session$returned$open(); st <- session$returned$state
    expect_identical(pe2_core(shiny::isolate(st$cur)), pe2_core(ed))
    expect_length(shiny::isolate(st$undo), 2L)
    expect_identical(shiny::isolate(st$excl0), pe$rt_finmax[2])
    rec$told <- character(0)
    pe2_ev(session, type = "apply", reason = "x")
    expect_identical(rec$told, "There are no changes to apply."); expect_null(rec$applied)
    pe2_ev(session, type = "undo")
    expect_identical(nrow(shiny::isolate(st$log)), 1L)
    rec$told <- character(0)
    pe2_ev(session, type = "apply", reason = "  ")
    expect_identical(rec$told, "Give a reason for the edits (a database is connected)."); expect_true(shiny::isolate(st$open))
    #Cancel with changes asks; "keep editing" stays
    pe2_ev(session, type = "cancel")
    expect_identical(shiny::isolate(st$dlg)$kind, "discard")
    pe2_ev(session, type = "dlg", choice = "keep"); expect_true(shiny::isolate(st$open))
    pe2_ev(session, type = "apply", reason = "peak 4 is a system peak")
    expect_false(shiny::isolate(st$open))
    expect_identical(rec$applied$log$action, "set")
    expect_identical(rec$applied$log$reason, "first")        #(an unchanged row keeps the reason of its own Apply)
  })
  #a new row gets the new reason; consecutive moves of a limit are compacted to the last
  shiny::testServer(e$.pe_server, args = pe2_args(det, rec = rec), {
    session$returned$open(); st <- session$returned$state
    pe2_ev(session, type = "move", handle = "end:1", x = 1.2, px = 0.002)
    pe2_ev(session, type = "move", handle = "end:1", x = 1.3, px = 0.002)
    expect_identical(nrow(shiny::isolate(st$log)), 2L)
    pe2_ev(session, type = "apply", reason = "tail cut")
    expect_identical(nrow(rec$applied$log), 1L)
    expect_identical(rec$applied$log$reason, "tail cut"); expect_identical(rec$applied$log$rt_from, pe$rt_ends[1])
    expect_identical(pe2_core(lcqc_peak_edit(det, rec$applied$log)), pe2_core(lcqc_peak_edit(det, shiny::isolate(st$log))))
  })
  #Cancel without changes returns nothing
  rec$applied <- NULL
  shiny::testServer(e$.pe_server, args = pe2_args(det, rec = rec), {
    session$returned$open(); st <- session$returned$state
    pe2_ev(session, type = "cancel")
    expect_false(shiny::isolate(st$open)); expect_identical(rec$cancelled, 1L); expect_null(rec$applied)
  })
  #an on_apply that refuses keeps the editor open with the message
  shiny::testServer(e$.pe_server, args = pe2_args(det, rec = rec, on_apply = function(log, exclude) lcqc:::.pe_stop(lcqc:::.PE_KEYS$other)), {
    session$returned$open(); st <- session$returned$state
    pe2_ev(session, type = "move", handle = "end:1", x = 1.2, px = 0.002)
    rec$told <- character(0)
    pe2_ev(session, type = "apply", reason = "")
    expect_true(shiny::isolate(st$open)); expect_identical(rec$told, lcqc:::.PE_KEYS$other)
  })
  #read-only (base not available): the published result is shown, every edit is refused with a notice
  shiny::testServer(e$.pe_server, args = pe2_args(NULL, rec = rec, published = ed, read_only = TRUE, on_redetect = function() rec$redetect <- TRUE), {
    session$returned$open(); st <- session$returned$state
    expect_true(shiny::isolate(st$ro)); expect_identical(nrow(shiny::isolate(st$log)), 2L)
    for (ev in list(list(type = "move", handle = "end:1", x = 1.2), list(type = "cmd", name = "delete", x = 1.0),
                    list(type = "undo"), list(type = "reset"), list(type = "apply"))) {
      rec$told <- character(0)
      do.call(pe2_ev, c(list(session), ev))
      expect_identical(rec$told, "The editor is read-only here: run the detection again to edit the peaks.")
    }
    expect_identical(nrow(shiny::isolate(st$log)), 2L)
    pe2_ev(session, type = "redetect")
    expect_true(isTRUE(rec$redetect)); expect_false(shiny::isolate(st$open))
  })
})

test_that("the integration preview is chrom_skim() with the settings passed (pdrop automatic and manual width, tangent skim)", {
  pe2_skip(); e <- pe2_env(); rec <- new.env()
  det <- pe2_det("simlc1")
  for (ia in list(list(method = "pdrop", crit_w = "auto"), list(method = "pdrop", crit_w = 5), list(method = "tskim", skim = 10, dyson = 10, crit_w = "auto")))
    shiny::testServer(e$.pe_server, args = pe2_args(det, rec = rec, integ_args = ia), {
      session$returned$open(); st <- session$returned$state
      pe2_ev(session, type = "move", handle = "end:5", x = 8.7, px = 0.002)
      cur <- shiny::isolate(st$cur)
      sk <- pe2_q(chrom_skim(cur, method = ia$method, skim = ia$skim %||% 10, dyson = ia$dyson %||% 10, crit_w = ia$crit_w, plotset = "none"))
      pv <- shiny::isolate(st$prev)
      expect_true(pv$full)
      expect_identical(pv$bl$y[!is.na(pv$bl$y)], sk$grp_bln$bline)
      expect_identical(pv$table$area, sk$integ_res$pa)
      expect_identical(pv$table$height, sk$integ_res$pk_ht)
      if (ia$method == "tskim") {
        ib <- sk$indiv_bln[sk$indiv_bln$type != "PD", ]
        expect_identical(sum(!is.na(pv$skim$x)), nrow(ib))
      }
      #(the caption names the integration)
      expect_match(as.character(output$caption$html), if (ia$method == "pdrop") "Perpendicular Drop" else "Tangent Skim", fixed = TRUE)
    })
})

test_that("each prefix of the editor's log, replayed from the base, is the editor's state after that many gestures (4.8)", {
  pe2_skip(); e <- pe2_env(); rec <- new.env()
  det <- pe2_det("pair"); pe <- pe2_pk(det); tt <- pe2_tt(det)
  states <- list()
  shiny::testServer(e$.pe_server, args = pe2_args(det, rec = rec), {
    session$returned$open(); st <- session$returned$state
    keep <- function() states[[length(states) + 1L]] <<- list(log = shiny::isolate(st$log), cur = shiny::isolate(st$cur))
    pe2_ev(session, type = "snap", on = FALSE)
    pe2_ev(session, type = "move", handle = "end:1", x = 1.15, px = 0.002); keep()
    pe2_ev(session, type = "move", handle = "drop:2", x = 2.036, px = 0.002); keep()
    pe2_ev(session, type = "select", x = 3.5); pe2_ev(session, type = "cmd", name = "delete"); keep()
    pe2_ev(session, type = "move", handle = "end:1", x = pe$rt_starts[2], px = 0.002, join = TRUE); keep()
    pe2_ev(session, type = "select", x = 2.075); pe2_ev(session, type = "cmd", name = "separate", side = "left"); keep()
  })
  expect_length(states, 5L)
  lg <- states[[5]]$log
  expect_identical(nrow(lg), 5L)
  for (k in seq_along(states)) {
    expect_identical(states[[k]]$log, lg[seq_len(k), , drop = FALSE], ignore_attr = TRUE)
    expect_identical(pe2_core(lcqc_peak_edit(det, lg[seq_len(k), , drop = FALSE], plot = FALSE)), pe2_core(states[[k]]$cur))
  }
})

# ---- the protocol's guards (PE2 review fixes) ------------------------------------------------------------------------------------

test_that("a gesture made on an older view is not applied: a stale drag, a doubled command, a stale selection by number", {
  pe2_skip(); e <- pe2_env(); rec <- new.env()
  det <- pe2_det("pair"); pe <- pe2_pk(det)
  shiny::testServer(e$.pe_server, args = pe2_args(det, rec = rec), {
    session$returned$open(); st <- session$returned$state
    g0 <- shiny::isolate(st$gen)
    expect_true(is.numeric(g0) && g0 >= 1)
    #Del on the lone peak 1, then a drag of the old group 2's end made before the answer came (old numbering: peaks 2-3)
    pe2_ev(session, type = "select", x = 1.0, gen = g0)
    pe2_ev(session, type = "cmd", name = "delete", gen = g0)
    expect_identical(shiny::isolate(st$log)$action, "delete")
    g1 <- shiny::isolate(st$gen); expect_true(g1 > g0)
    rec$told <- character(0)
    pe2_ev(session, type = "move", handle = "end:2", x = 2.2, px = 0.002, join = FALSE, gen = g0)
    expect_identical(nrow(shiny::isolate(st$log)), 1L)
    expect_identical(pe2_pk(shiny::isolate(st$cur))$rt_ends[3], pe$rt_ends[4])
    expect_identical(rec$told, "The peaks changed before this gesture arrived; it was not applied. Try again.")
    #the same drag on the current view (now group 1 holds the pair) is applied
    pe2_ev(session, type = "move", handle = "end:1", x = 2.2, px = 0.002, join = FALSE, gen = g1)
    lg <- shiny::isolate(st$log)
    expect_identical(lg$action, c("delete", "set")); expect_identical(lg$rt_apex[2], pe$rt_finmax[3])
    #a selection by number from the older view leaves the selection as it was
    s0 <- shiny::isolate(st$sel); a0 <- shiny::isolate(st$act)
    pe2_ev(session, type = "select", peak = 3L, gen = g0)
    expect_identical(shiny::isolate(st$sel), s0)
    pe2_ev(session, type = "select", handle = "drop:1", gen = g0)
    expect_identical(shiny::isolate(st$act), a0)
  })
  #a toolbar command clicked twice before the first answer came: one edit
  shiny::testServer(e$.pe_server, args = pe2_args(det, rec = rec), {
    session$returned$open(); st <- session$returned$state
    g <- shiny::isolate(st$gen)
    pe2_ev(session, type = "select", x = 1.0, gen = g)
    pe2_ev(session, type = "cmd", name = "join", gen = g)
    rec$told <- character(0)
    pe2_ev(session, type = "cmd", name = "join", gen = g)
    expect_identical(shiny::isolate(st$log)$action, "join")
    expect_identical(pe2_pk(shiny::isolate(st$cur))$group, c(1, 1, 1, 2))
    expect_identical(rec$told, "The peaks changed before this gesture arrived; it was not applied. Try again.")
    #a menu opened where no peak is never acts on the earlier selection
    pe2_ev(session, type = "select", x = 3.5)
    rec$told <- character(0)
    pe2_ev(session, type = "cmd", name = "delete", x = 2.8)
    expect_identical(rec$told, "Select a peak first."); expect_identical(nrow(shiny::isolate(st$log)), 1L)
  })
})

test_that("a drop line that became a group's end is no handle: selecting it and nudging leave the session running", {
  pe2_skip(); e <- pe2_env(); rec <- new.env()
  det <- pe2_det("pair"); pe <- pe2_pk(det); tt <- pe2_tt(det)
  expect_identical(e$.pe_handle_peak(e$.pe_view(det), "drop", 2L), 2L)
  expect_true(is.na(e$.pe_handle_peak(e$.pe_view(det), "drop", 1L)))
  expect_true(is.na(e$.pe_handle_peak(e$.pe_view(det), "end", 0L)))
  expect_true(is.na(e$.pe_handle_peak(e$.pe_view(det), "start", NA)))
  shiny::testServer(e$.pe_server, args = pe2_args(det, rec = rec), {
    session$returned$open(); st <- session$returned$state
    pe2_ev(session, type = "select", x = 2.0)
    pe2_ev(session, type = "cmd", name = "separate", side = "right")
    expect_identical(shiny::isolate(st$log)$action, "separate")
    pe2_ev(session, type = "select", handle = "drop:2")
    expect_null(shiny::isolate(st$act))
    rec$told <- character(0)
    pe2_ev(session, type = "nudge", dir = 1)
    expect_identical(rec$told, "Select a limit first: click a start, an end or a drop line.")
    #(an active handle that no longer exists: cleared, no error)
    st$act <- "drop:2"
    pe2_ev(session, type = "nudge", dir = 1)
    expect_null(shiny::isolate(st$act)); expect_identical(nrow(shiny::isolate(st$log)), 1L)
    #the browser's added-up arrow keys: 'steps' points at once
    pe2_ev(session, type = "undo")
    pe2_ev(session, type = "select", handle = "drop:2")
    pe2_ev(session, type = "nudge", dir = 1, steps = 3)
    b <- lcqc_peak_edit_bounds(det, pe$rt_finmax[2], "drop")
    expect_identical(shiny::isolate(st$log)$rt_to, min(tt[pe$ind_ends[2] + 3L], b[["hi"]]))
  })
})

test_that("split, add and draw only in their own mode; a double click in Add mode adds one peak without a second message", {
  pe2_skip(); e <- pe2_env(); rec <- new.env()
  sm <- pe2_det("small")
  shiny::testServer(e$.pe_server, args = pe2_args(sm, rec = rec), {
    session$returned$open(); st <- session$returned$state
    pe2_ev(session, type = "mode", name = "draw"); pe2_ev(session, type = "mode", name = "select")
    rec$told <- character(0)
    pe2_ev(session, type = "draw", x0 = 1.93, x1 = 2.07, px = 0.002)
    pe2_ev(session, type = "split", x = 1.0, px = 0.002)
    pe2_ev(session, type = "add", x = 2.006, xmin = 1.5, xmax = 2.5)
    expect_identical(nrow(shiny::isolate(st$log)), 0L); expect_length(rec$told, 0L)
    pe2_ev(session, type = "mode", name = "add")
    pe2_ev(session, type = "add", x = 2.006, xmin = 1.5, xmax = 2.5)
    pe2_ev(session, type = "add", x = 2.006, xmin = 1.5, xmax = 2.5)
    expect_identical(shiny::isolate(st$log)$action, "add")
    expect_length(rec$told, 1L); expect_match(rec$told, "^Peak 2 added")
  })
})

test_that("an exclusion is a step of the history (undo, redo, reset) and counts only while its peak exists", {
  pe2_skip(); e <- pe2_env(); rec <- new.env()
  det <- pe2_det("pair"); pe <- pe2_pk(det)
  fused_excl <- function(session) {
    pe2_ev(session, type = "select", x = 2.075); pe2_ev(session, type = "cmd", name = "delete")
    pe2_ev(session, type = "dlg", choice = "exclude")
  }
  shiny::testServer(e$.pe_server, args = pe2_args(det, rec = rec), {
    session$returned$open(); st <- session$returned$state
    fused_excl(session)
    expect_identical(shiny::isolate(st$excl_new), pe$rt_finmax[3])
    expect_match(as.character(output$edits$html), "Left out of the results on Apply: 1 peaks.", fixed = TRUE)
    pe2_ev(session, type = "undo"); expect_length(shiny::isolate(st$excl_new), 0L)
    pe2_ev(session, type = "redo"); expect_identical(shiny::isolate(st$excl_new), pe$rt_finmax[3])
    rec$told <- character(0)
    pe2_ev(session, type = "reset")
    expect_length(shiny::isolate(st$excl_new), 0L)
    expect_identical(rec$told, "Back to the automatic detection (Undo brings the edits back).")
    pe2_ev(session, type = "undo"); expect_identical(shiny::isolate(st$excl_new), pe$rt_finmax[3])
    #the excluded peak merged away: the exclusion no longer counts (Apply counts the merge only and excludes nothing)
    pe2_ev(session, type = "select", x = 2.0); pe2_ev(session, type = "cmd", name = "merge", side = "right")
    pe2_ev(session, type = "dlg", choice = "ok")
    expect_identical(shiny::isolate(st$log)$action, "merge")
    expect_false(grepl("Left out of the results", as.character(output$edits$html), fixed = TRUE))
    pe2_ev(session, type = "apply", reason = "")
    expect_identical(rec$applied$log$action, "merge"); expect_identical(rec$applied$exclude, integer(0))
  })
})

test_that("while the editor's dialog is shown the footer's Cancel answers it and Apply waits; read-only with a base present", {
  pe2_skip(); e <- pe2_env(); rec <- new.env()
  det <- pe2_det("pair"); pe <- pe2_pk(det)
  shiny::testServer(e$.pe_server, args = pe2_args(det, rec = rec), {
    session$returned$open(); st <- session$returned$state
    pe2_ev(session, type = "move", handle = "end:1", x = 1.2, px = 0.002)
    pe2_ev(session, type = "select", x = 2.075); pe2_ev(session, type = "cmd", name = "delete")
    expect_identical(shiny::isolate(st$dlg)$kind, "fused")
    s0 <- shiny::isolate(st$seq)
    pe2_ev(session, type = "apply", reason = "x")
    expect_identical(shiny::isolate(st$dlg)$kind, "fused"); expect_null(rec$applied)
    expect_true(shiny::isolate(st$seq) > s0)                    #(answered with the current state)
    pe2_ev(session, type = "cancel")
    expect_null(shiny::isolate(st$dlg)); expect_true(shiny::isolate(st$open)); expect_identical(rec$cancelled, 0L)
    expect_identical(nrow(shiny::isolate(st$log)), 1L)
  })
  ed <- lcqc_peak_edit(det, lcqc_peak_edits(list(action = "delete", rt_apex = pe$rt_finmax[4])))
  shiny::testServer(e$.pe_server, args = pe2_args(det, rec = rec, published = ed, read_only = TRUE), {
    session$returned$open(); st <- session$returned$state
    expect_true(shiny::isolate(st$ro))
    rec$told <- character(0)
    pe2_ev(session, type = "move", handle = "end:1", x = 1.2, px = 0.002)
    pe2_ev(session, type = "cmd", name = "delete", x = 1.0)
    expect_identical(unique(rec$told), "The editor is read-only here: run the detection again to edit the peaks.")
    expect_identical(nrow(shiny::isolate(st$log)), 1L)
  })
})

test_that("file name and login may be reactives; the recorded login follows the session", {
  pe2_skip(); e <- pe2_env(); rec <- new.env()
  det <- pe2_det("pair")
  fn <- shiny::reactiveVal("a.txt"); lgn <- shiny::reactiveVal("bob")
  shiny::testServer(e$.pe_server, args = pe2_args(det, rec = rec, file_name = fn, login = shiny::reactive(lgn())), {
    expect_true(session$returned$open()); st <- session$returned$state
    pe2_ev(session, type = "move", handle = "end:1", x = 1.2, px = 0.002)
    lgn("carol")
    pe2_ev(session, type = "move", handle = "end:1", x = 1.3, px = 0.002)
    expect_identical(shiny::isolate(st$log)$by, c("bob", "carol"))
  })
})

test_that("the preview: like with like after Refresh in fast mode; no straight-line state between an edit and a quick integration", {
  pe2_skip(); e <- pe2_env(); rec <- new.env()
  det <- pe2_det("pair"); pe <- pe2_pk(det)
  #fast mode, Refresh: the table compares full values with full values (nothing marked changed without an edit)
  shiny::testServer(e$.pe_server, args = pe2_args(det, rec = rec, fast_secs = -1), {
    session$returned$open(); st <- session$returned$state
    pe2_ev(session, type = "refresh")
    expect_true(shiny::isolate(st$prev)$full)
    expect_false(grepl("pe-diff", as.character(output$table$html), fixed = TRUE))
    #the delete choice of a fused peak: straight lines before and after (fast mode)
    pe2_ev(session, type = "select", x = 2.075); pe2_ev(session, type = "cmd", name = "delete")
    v <- e$.pe_view(det); a0 <- e$.pe_quick(v)$table$area[2]
    rd <- lcqc_peak_edit(det, lcqc_peak_edits(list(action = "delete", rt_apex = pe$rt_finmax[3])), plot = FALSE)
    a1 <- e$.pe_quick(e$.pe_view(rd))$table$area[2]
    d <- shiny::isolate(st$dlg)
    expect_identical(d$buttons[[2]]$detail, e$.pe_say("peak %s: area %s → %s (%s %)", list(2, signif(a0, 4), signif(a1, 4), round(100 * (a1 - a0) / a0, 1))))
  })
  #with the delay: a quick integration runs at once (never the straight-line state); a slow one shows "updating", not Refresh
  shiny::testServer(e$.pe_server, args = pe2_args(det, rec = rec, preview_delay = 300), {
    session$returned$open(); st <- session$returned$state
    expect_true(is.finite(shiny::isolate(st$skim_secs)))
    st$skim_secs <- 0.01                                        #(as on an ordinary chromatogram, whatever this machine's load)
    pe2_ev(session, type = "move", handle = "end:1", x = 1.2, px = 0.002)
    expect_true(shiny::isolate(st$prev)$full)
    expect_identical(shiny::isolate(st$prev_key)[[1]], shiny::isolate(st$log))
    expect_false(grepl("pe-fast", as.character(output$table$html), fixed = TRUE))
    st$skim_secs <- 10
    pe2_ev(session, type = "move", handle = "end:1", x = 1.25, px = 0.002)
    html <- as.character(output$table$html)
    expect_match(html, "Updating the integration…", fixed = TRUE)
    expect_false(grepl('data-pe-act="refresh"', html, fixed = TRUE))
    expect_match(as.character(output$caption$html), "Integration: Perpendicular Drop", fixed = TRUE)
  })
})

# ---- words ----------------------------------------------------------------------------------------------------------------------

test_that("i18n: every text of the editor and every refusal key has EN/RU/TR with the same values; no English key has two RU or TR texts", {
  pe2_skip()
  i18n <- file.path(shiny_app_dir, "www", "i18n")
  mine <- jsonlite::read_json(file.path(i18n, "zz_peak_editor.json"))$translation
  en <- vapply(mine, function(x) x$en, "")
  expect_false(anyDuplicated(en) > 0)
  nps <- function(x) lengths(regmatches(x, gregexpr("%s", x, fixed = TRUE)))
  for (x in mine) {
    expect_true(nzchar(x$ru) && nzchar(x$tr), info = x$en)
    expect_identical(nps(x$ru), nps(x$en), info = x$en); expect_identical(nps(x$tr), nps(x$en), info = x$en)
    expect_false(identical(x$ru, x$en), info = x$en)
  }
  #every refusal of the package is translated, and shown in the app language with its values in place
  expect_identical(setdiff(unname(unlist(lcqc:::.PE_KEYS)), en), character(0))
  e <- pe2_env(); ru <- pe2_tr("ru")$t; tk <- pe2_tr("tr")$t
  for (k in unname(unlist(lcqc:::.PE_KEYS))) {
    args <- as.list(seq_len(nps(k)) + 0.25)
    r <- e$.pe_say(k, args, ru, "ru", 3L); tt <- e$.pe_say(k, args, tk, "tr", 3L)
    kinds <- e$.pe_arg_kinds(k)
    vals <- vapply(seq_along(args), function(i) e$.pe_num(args[[i]], if (kinds[i] == "t") 3L else NA, "ru"), "")
    expect_identical(r, if (length(vals)) do.call(sprintf, c(list(gsub("%(?!s)", "%%", ru(k), perl = TRUE)), as.list(vals))) else ru(k), info = k)
    expect_true(grepl("[Ѐ-ӿ]", r, perl = TRUE), info = k)
    expect_false(identical(tt, e$.pe_say(k, args, identity, "tr", 3L)), info = k)
    expect_false(grepl("%s", r, fixed = TRUE) || grepl("%s", tt, fixed = TRUE), info = k)
    if (length(args)) expect_true(grepl(",25", r, fixed = TRUE) && grepl(",25", tt, fixed = TRUE), info = k)
  }
  #every literal text the module translates is a key (here or in another file)
  others <- setdiff(list.files(i18n, "[.]json$", full.names = TRUE), file.path(i18n, c("translation.json", "zz_peak_editor.json")))
  ent <- do.call(rbind, lapply(c(others, file.path(i18n, "zz_peak_editor.json")), function(f) {
    tr <- jsonlite::read_json(f)$translation
    one <- function(x) if (is.null(x) || !length(x)) NA_character_ else as.character(x)[1]
    data.frame(file = basename(f), en = vapply(tr, function(x) one(x$en), ""), ru = vapply(tr, function(x) one(x$ru), ""),
               tr = vapply(tr, function(x) one(x$tr), ""), stringsAsFactors = FALSE)
  }))
  code <- paste(readLines(file.path(shiny_app_dir, "utils", "peak_editor.R"), encoding = "UTF-8", warn = FALSE), collapse = "\n")
  pat <- paste0("(\\btr|\\.pe_say)\\(\\s*\"((?:[^\"\\\\]|\\\\.)*)\"")
  lit <- regmatches(code, gregexpr(pat, code, perl = TRUE))[[1]]
  lit <- stringi::stri_unescape_unicode(sub("\"$", "", sub("^[^\"]*\"", "", lit)))
  expect_identical(setdiff(lit, ent$en), character(0))
  #(and the method words of the caption, from tab 5)
  expect_identical(setdiff(unname(pe2_env()$.pe_method_word), ent$en), character(0))
  #no English key with two different RU or TR texts across the files
  multi <- vapply(split(ent, ent$en), function(x) length(unique(x$ru)) > 1 || length(unique(x$tr)) > 1, TRUE)
  expect_identical(names(multi)[multi], character(0))
  #the browser script has no words of its own: its string literals are identifiers, selectors, keys and colours
  js <- paste(readLines(file.path(shiny_app_dir, "www", "js", "lcqc-peak-editor.js"), warn = FALSE), collapse = "\n")
  js <- gsub("//[^\n]*", "", js)
  strs <- unlist(regmatches(js, gregexpr("'[^'\n]*'", js)))
  expect_false(any(grepl("[A-Za-z]+ [A-Za-z]+ [A-Za-z]+", strs)), info = paste(strs[grepl("[A-Za-z]+ [A-Za-z]+ [A-Za-z]+", strs)], collapse = " | "))
})

test_that("PE5: deleting a fused peak taller than its neighbours offers no merge (the merge would keep it and remove the neighbour)", {
  pe2_skip(); e <- pe2_env(); rec <- new.env()
  det <- pe2_det("pair"); pe <- pe2_pk(det)
  shiny::testServer(e$.pe_server, args = pe2_args(det, rec = rec), {
    session$returned$open(); st <- session$returned$state
    #peak 2 (height 100) is fused only with peak 3 (height 60)
    pe2_ev(session, type = "select", x = 2.0)
    pe2_ev(session, type = "cmd", name = "delete")
    d <- shiny::isolate(st$dlg)
    expect_identical(d$kind, "fused")
    expect_identical(vapply(d$buttons, function(b) b$choice, ""), c("baseline", "exclude", "cancel"))
    expect_identical(d$buttons[[1]]$cls, "btn-primary")
    expect_null(shiny::isolate(st$pend)$merge)
    pe2_ev(session, type = "dlg", choice = "baseline")
    lg <- shiny::isolate(st$log)
    expect_identical(lg$action, "delete"); expect_identical(lg$rt_apex, pe$rt_finmax[2])
    #(the lower peak 3 still offers the merge into peak 2, as before: see "delete: a peak on its own becomes baseline ...")
  })
})
