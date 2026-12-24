#Peak editor PE3, build 1 (design/peak_editor_spec.md 3.4, 5.1, 5.5, 5.7, 5.8 and the app tests of section 8): the editor wired
#into tab 4 (inst/shiny-app/server_modules/tab4_peak_detect_server.R), driven with shiny::testServer(): publishing on Apply (the
#exclusions follow their peaks, the peak numbers of the last Apply), the state keys of an analysis and the restore with its check,
#the edits set aside when the result is cleared from outside (tabs 1-3) or a detection fails, the re-detection dialog, the Target
#notice, the input pattern of the editor and tab 5's integration settings through lcqc_integ_args(). The detection itself is a
#stand-in (a chrom_detect() result of a synthetic chromatogram), as in the other tab 4 tests.

pe3_q <- function(e) suppressWarnings(suppressMessages({ o <- NULL; invisible(utils::capture.output(o <- e)); o }))
pe3_skip <- function() {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  for (p in c("shiny", "shinyjs", "shinyhelper", "plotly", "DT", "htmlwidgets", "htmltools", "jsonlite")) skip_if_not_installed(p)
}
#Tab 4 with the app's utilities and the peak editor in one environment (their source() lines left out), notices and modal dialogs
#collected, progress boxes and pauses left out
pe3_env <- function() {
  suppressPackageStartupMessages({ library(shiny); library(shinyjs); library(shinyhelper); library(plotly); library(DT) })
  e <- new.env(parent = globalenv())
  for (f in c("utils/tag_utils.R", "utils/messages.R", "utils/helper.R", "utils/session_state.R", "utils/input_help.R", "utils/range_badges.R",
              "utils/help_buttons.R", "utils/lcqc_adapter.R", "utils/info_translator.R", "utils/peak_editor.R",
              "server_modules/tab4_peak_detect_server.R")) {
    code <- readLines(file.path(shiny_app_dir, f), warn = FALSE, encoding = "UTF-8")
    suppressPackageStartupMessages(eval(parse(text = code[!grepl("^\\s*source\\(", code)], encoding = "UTF-8"), envir = e))
  }
  e$notes <- character(0); e$modals <- list(); e$removed <- 0L
  e$showNotification <- function(ui, ..., type = "default") { e$notes <- c(e$notes, paste(as.character(ui), collapse = " ")); invisible("id") }
  e$showModal <- function(ui, ...) { e$modals <- c(e$modals, list(ui)); invisible() }
  e$removeModal <- function(...) { e$removed <- e$removed + 1L; invisible() }
  e$withProgress <- function(expr, ...) expr
  e$incProgress <- function(...) invisible()
  e$Sys.sleep <- function(...) invisible()
  e
}
#Gaussian peaks c(rt, height, sd) on white noise: peak 1 alone, a fused pair (2, 3), peak 4 alone
pe3_chrom <- function(seed = 1, shift = 0) {
  set.seed(seed)
  t <- seq(0, by = 0.002, length.out = 2500)
  pk <- list(c(1.0, 100, 0.02), c(2.0 + shift, 100, 0.02), c(2.075 + shift, 60, 0.02), c(3.5, 80, 0.025))
  data.frame(Time = t, Signal = rowSums(sapply(pk, function(p) p[2] * exp(-0.5 * ((t - p[1]) / p[3])^2))) + stats::rnorm(length(t), sd = 0.05))
}
pe3_cache <- new.env()
pe3_det <- function(key = "base") {
  if (is.null(pe3_cache[[key]])) pe3_cache[[key]] <- pe3_q(switch(key,
    base = chrom_detect(pe3_chrom(), plotset = "none"),
    other = chrom_detect(pe3_chrom(), sens = c(1.5, 1, 3), plotset = "none"),
    target = chrom_detect(pe3_chrom(), npeaks = 4, tp_escalate = FALSE, plotset = "none")))
  #(tab 4 takes a result with a list of plots, as plotset = "make" gives; none are needed here)
  if (!is.list(pe3_cache[[key]]$plots)) pe3_cache[[key]]$plots <- list()
  pe3_cache[[key]]
}
pe3_sync <- function(chrom) {
  rv <- shiny::reactiveValues
  rv(infile = rv(chromatogram = chrom, completed = TRUE), baseline = rv(completed = TRUE), smoothing = rv(completed = TRUE),
     peak_detection = rv(completed = FALSE, outputs = NULL), integration = rv(completed = FALSE, outputs = NULL),
     deconvolution = rv(completed = FALSE, outputs = NULL), symmetry = rv(completed = FALSE, outputs = NULL),
     metrics = rv(completed = FALSE, tplate_outputs = NULL), status_bar = rv(file_name = "run1.txt"))
}
#Inputs under which Detect is allowed (Target mode: the stand-in ignores the settings)
pe3_valid <- function(session) {
  session$setInputs(pdet_mode = "target", target_npeaks = 4, target_by = "area", mpts_signal = 3, mpts_deriv = 3,
                    apex_pars_liftoff = 0, apex_pars_touchdown = 0.1, crosspts_signal = 2, crosspts_deriv = 2,
                    use_manual_amp_thres = TRUE, manual_amp_thres = NA, amp_thres_method = character(0), sens_fd = 50, sens_sd = 1,
                    enable_fast_chrom = FALSE, sn_win = 5)
}
#The local variables of the module (testServer evaluates in a child of the module's environment): x$name finds them there
pe3_proxy <- function(env) structure(list(env = env), class = "pe3proxy")
`$.pe3proxy` <- function(x, name) get(name, envir = .subset2(x, "env"))
#Runs tab 4 under testServer with the stand-in detection 'det' (a function returning the result to give, or NULL for a failure):
#expr_fun(env, session, sync, e, input, output), env giving the module's variables. The chromatogram arrives after the session has
#started (as from tab 1), so nothing is detected before Detect is pressed.
pe3_run <- function(expr_fun, det = function() pe3_det("base"), chrom = pe3_chrom(), e = pe3_env()) {
  cfg <- jsonlite::read_json(file.path(shiny_app_dir, "config", "default_settings.json"))
  sync <- pe3_sync(NULL)
  e$calls <- 0L
  e$chrom_detect_call <- function(params) {
    e$calls <- e$calls + 1L
    r <- det()
    if (is.null(r)) stop(structure(class = c("lcqc_detect_error", "error", "condition"), list(message = "No peaks were found.", call = NULL)))
    r
  }
  pe3_q(shiny::testServer(e$peak_detect_server, args = list(sync = sync, main_input = list(), config = cfg, i18n = list(t = function(x) x)), {
    pe3_valid(session)
    sync$infile$chromatogram <- chrom
    session$flushReact()
    expr_fun(pe3_proxy(environment()), session, sync, e, input, output)
  }))
  invisible(e)
}
#An event of the editor's browser side (module 'lcqc_pe' inside tab 4)
pe3_ev <- local({ k <- 0L; function(session, ...) { k <<- k + 1L; session$setInputs(`lcqc_pe-ev` = c(list(...), list(nonce = k))) } })
pe3_rt <- function(x, i) (if (is.list(x$results)) x$results else x)$Peak_Extents$rt_finmax[i]
pe3_del <- function(x, i) lcqc_peak_edits(data.frame(action = "delete", rt_apex = pe3_rt(x, i)))

# ---- publishing and Apply (5.5) ---------------------------------------------------------------------------------------------------

test_that("a detection publishes the unedited result itself; Apply publishes lcqc_peak_edit() of it with the peak-number map, and the exclusions follow their peaks", {
  pe3_skip()
  base <- pe3_det("base")
  skip_if(nrow(base$results$Peak_Extents) != 4, "unexpected peaks")
  pe3_run(function(env, session, sync, e, input, output) {
    session$setInputs(apply_peak_detection = 1)
    expect_identical(sync$peak_detection$outputs, base)
    expect_identical(env$current_base(), base)
    expect_null(env$pending_edits())
    expect_true(sync$peak_detection$completed)
    reg <- session$userData$lcqc_state
    expect_identical(reg[["peak_detect.outputs"]]$get(), base)    # the published result
    expect_null(reg[["peak_detect.unedited"]]$get())               # no edits: no base kept
    expect_null(reg[["peak_detect.state"]]$get()$pending_edits)
    expect_null(output$edited_peaks_badge)
    # exclusions 2 and 4 (by number); delete peak 2, exclude (in the editor) the peak now numbered 1
    env$excluded_peaks(c(2L, 4L)); session$flushReact()
    e$notes <- character(0)
    lg <- pe3_del(base, 2)
    expect_true(env$pe_on_apply(lg, exclude = 1L))
    session$flushReact()
    ed <- lcqc_peak_edit(base, lg)
    expect_identical(sync$peak_detection$outputs, ed)
    expect_identical(env$current_base(), base)                     # the base stays
    expect_identical(env$excluded_peaks(), c(1L, 3L))              # 4 -> 3, 2 deleted, 1 added
    expect_true(any(grepl("Excluded peaks that the edits deleted or merged (no longer excluded): 1.", e$notes, fixed = TRUE)))
    rn <- session$userData$lcqc_pe_renumber
    expect_identical(rn$seq, 1L)
    expect_identical(rn$map, c(1L, NA, 2L, 3L))
    expect_identical(sync$peak_detection$excluded_peaks, c(1L, 3L))
    expect_identical(reg[["peak_detect.outputs"]]$get(), ed)
    expect_identical(reg[["peak_detect.unedited"]]$get(), base)
    expect_match(as.character(output$edited_peaks_badge$html), "Peaks edited by hand: 1", fixed = TRUE)
    # a second Apply: the map runs from the published numbers of the first one; an empty log publishes the base again
    expect_true(env$pe_on_apply(lcqc_peak_edits(), integer(0)))
    session$flushReact()
    expect_identical(sync$peak_detection$outputs, base)
    expect_identical(session$userData$lcqc_pe_renumber$seq, 2L)
    expect_identical(session$userData$lcqc_pe_renumber$map, c(1L, 3L, 4L))
    expect_identical(env$excluded_peaks(), c(1L, 4L))
    expect_null(reg[["peak_detect.unedited"]]$get())
    # a refused log publishes nothing (the editor shows the refusal)
    bad <- lcqc_peak_edits(data.frame(action = "delete", rt_apex = 0.5))
    expect_error(env$pe_on_apply(bad, integer(0)), class = "lcqc_peak_edit_error")
    expect_identical(sync$peak_detection$outputs, base)
    # excluding every peak is refused
    env$excluded_peaks(c(1L, 2L, 3L)); session$flushReact()
    expect_false(env$pe_on_apply(lcqc_peak_edits(), 4L))
    expect_identical(sync$peak_detection$outputs, base)
  })
})

test_that("the editor opens from tab 4 and its Apply publishes the edits; the Edit button follows the published result", {
  pe3_skip()
  base <- pe3_det("base")
  pe3_run(function(env, session, sync, e, input, output) {
    expect_false(is.null(env$pe_mod))
    session$setInputs(open_peak_editor = 1)                        # no result yet: a notice, no editor
    expect_false(shiny::isolate(env$pe_mod$is_open()))
    session$setInputs(apply_peak_detection = 1)
    session$setInputs(`lcqc_pe-open` = 1)                          # the badge's input (also: open_peak_editor)
    st <- env$pe_mod$state
    expect_true(shiny::isolate(st$open))
    expect_false(shiny::isolate(st$ro))
    expect_identical(shiny::isolate(st$base), base)
    pe3_ev(session, type = "select", peak = 4)
    pe3_ev(session, type = "cmd", name = "delete")
    expect_identical(nrow(shiny::isolate(st$log)), 1L)
    pe3_ev(session, type = "apply", reason = "baseline drift")
    expect_false(shiny::isolate(st$open))
    out <- sync$peak_detection$outputs
    expect_identical(nrow(out$results$Peak_Extents), 3L)
    lg <- out$results$Peak_Edits$log
    expect_identical(lg$action, "delete"); expect_identical(lg$reason, "baseline drift")
    expect_equal(lg$rt_apex, pe3_rt(base, 4))
    # opened again: the applied log, its history (undo) and nothing to apply
    session$setInputs(open_peak_editor = 2)
    expect_true(shiny::isolate(st$open))
    expect_identical(nrow(shiny::isolate(st$log)), 1L)
    expect_length(shiny::isolate(st$undo), 1L)
    pe3_ev(session, type = "cancel")
    expect_false(shiny::isolate(st$open))
    # the "Edit peaks" button is enabled only with a published result (shinyjs message)
    expect_true(is.function(session$userData$lcqc_pe$open))
  })
})

# ---- blocker 1: a result cleared from outside is never published again (5.5, 5.7) ------------------------------------------------

test_that("tabs 2-3 re-run: the result stays cleared and its edits are kept for the next detection; Detect asks, and review re-applies them in the editor", {
  pe3_skip()
  base <- pe3_det("base")
  pe3_run(function(env, session, sync, e, input, output) {
    session$setInputs(apply_peak_detection = 1)
    lg <- pe3_del(base, 1)
    env$pe_on_apply(lg, integer(0)); session$flushReact()
    e$notes <- character(0)
    # tab 3 applies another smoothing: the later steps are cleared from outside
    sync$peak_detection$outputs <- NULL; sync$peak_detection$completed <- FALSE
    session$flushReact()
    expect_null(sync$peak_detection$outputs)                       # never published again
    expect_null(env$current_base())
    p <- env$pending_edits()
    expect_identical(nrow(p), 1L); expect_equal(p$rt_apex, pe3_rt(base, 1))
    expect_true(any(grepl("The peak detection result was cleared; its manual peak edits (1) are kept", e$notes, fixed = TRUE)))
    expect_true(any(grepl("deleted; its range is now baseline", e$notes, fixed = TRUE)))   # (the notice names the edits)
    expect_identical(shiny::isolate(session$userData$lcqc_state[["peak_detect.state"]]$get()$pending_edits), p)
    expect_match(as.character(output$edited_peaks_badge$html), "Manual peak edits kept for the next detection: 1", fixed = TRUE)
    session$flushReact()
    expect_null(sync$peak_detection$outputs)
    # Detect: the dialog first, nothing detected yet
    n0 <- e$calls; m0 <- length(e$modals)
    session$setInputs(apply_peak_detection = 2)
    expect_identical(e$calls, n0)
    expect_identical(length(e$modals), m0 + 1L)
    dlg <- paste(as.character(e$modals[[length(e$modals)]]), collapse = "")
    expect_match(dlg, "This chromatogram has manual peak edits (1). A new detection replaces the peaks they were made on.", fixed = TRUE)
    expect_match(dlg, "Detect and review the edits", fixed = TRUE); expect_match(dlg, "Detect and discard the edits", fixed = TRUE)
    # review: the unedited new detection is published, the editor opens with the re-applied edits as unapplied changes
    session$setInputs(pe_redetect_review = 1)
    expect_identical(e$calls, n0 + 1L)
    expect_identical(sync$peak_detection$outputs, base)
    expect_null(env$pending_edits())
    st <- env$pe_mod$state
    expect_true(shiny::isolate(st$open))
    expect_identical(nrow(shiny::isolate(st$log)), 1L)
    expect_identical(nrow(shiny::isolate(st$applied)), 0L)        # unapplied: Apply counts it
    pe3_ev(session, type = "apply", reason = "")
    expect_identical(sync$peak_detection$outputs$results$Peak_Edits$log$action, "delete")
    expect_identical(nrow(sync$peak_detection$outputs$results$Peak_Extents), 3L)
  })
})

test_that("the re-detection dialog: discard detects without the edits, Cancel changes nothing, review with Cancel in the editor leaves the new detection unedited", {
  pe3_skip()
  base <- pe3_det("base")
  pe3_run(function(env, session, sync, e, input, output) {
    session$setInputs(apply_peak_detection = 1)
    env$pe_on_apply(pe3_del(base, 1), integer(0)); session$flushReact()
    ed <- sync$peak_detection$outputs
    # Cancel (the dialog's modalButton): nothing happens
    n0 <- e$calls
    session$setInputs(apply_peak_detection = 2)
    expect_identical(e$calls, n0)
    expect_identical(sync$peak_detection$outputs, ed)
    # discard
    session$setInputs(pe_redetect_discard = 1)
    expect_identical(e$calls, n0 + 1L)
    expect_identical(sync$peak_detection$outputs, base)
    expect_null(env$pending_edits())
    expect_false(shiny::isolate(env$pe_mod$state$open))
    # review, then Cancel in the editor (after "Discard your changes?"): the new detection stays unedited, the edits are gone
    env$pe_on_apply(pe3_del(base, 1), integer(0)); session$flushReact()
    session$setInputs(apply_peak_detection = 3)
    session$setInputs(pe_redetect_review = 1)
    st <- env$pe_mod$state
    expect_true(shiny::isolate(st$open))
    pe3_ev(session, type = "cancel")
    expect_identical(shiny::isolate(st$dlg)$kind, "discard")
    pe3_ev(session, type = "dlg", choice = "discard")
    expect_false(shiny::isolate(st$open))
    expect_identical(sync$peak_detection$outputs, base)
    expect_null(env$pending_edits())
    # Detect with no edits: no dialog, as before
    m0 <- length(e$modals); n1 <- e$calls
    session$setInputs(apply_peak_detection = 4)
    expect_identical(length(e$modals), m0)
    expect_identical(e$calls, n1 + 1L)
    expect_identical(sync$peak_detection$outputs, base)
  })
})

test_that("review on another detection: the rows that no longer fit are listed and left out; the others are re-applied by extent", {
  pe3_skip()
  base <- pe3_det("base")
  pe <- base$results$Peak_Extents
  skip_if(pe$rt_ends[2] != pe$rt_starts[3], "peaks 2 and 3 are not fused")
  # the new detection: the fused pair found as one peak (a stand-in made by merging them, then taken as unedited)
  other <- lcqc_peak_edit(base, lcqc:::.peak_edit_merge_row(base, pe$rt_finmax[3], "left"), plot = FALSE)
  other$results$Peak_Edits <- NULL; other$results$Peak_Extents$edit <- NULL
  other$results$information <- base$results$information
  # the edits: peak 4 deleted (fits the new detection), the drop line between 2 and 3 moved (no drop line there any more)
  b <- lcqc_peak_edit_bounds(base, pe$rt_finmax[2], "drop")
  to <- if (b[["lo"]] != pe$rt_ends[2]) b[["lo"]] else b[["hi"]]
  lg <- lcqc_peak_edits(data.frame(action = c("delete", "set"), rt_apex = pe$rt_finmax[c(4, 2)], limit = c(NA, "drop"), rt_to = c(NA, to)))
  which_det <- "base"
  pe3_run(det = function() if (which_det == "base") base else other, function(env, session, sync, e, input, output) {
    session$setInputs(apply_peak_detection = 1)
    expect_true(env$pe_on_apply(lg, integer(0))); session$flushReact()
    which_det <<- "other"
    e$notes <- character(0)
    session$setInputs(apply_peak_detection = 2)
    session$setInputs(pe_redetect_review = 1)
    expect_identical(sync$peak_detection$outputs, other)
    expect_true(any(grepl("Manual peak edits that do not fit the new detection and were left out: 1 of 2.", e$notes, fixed = TRUE)))
    expect_true(any(grepl("is not fused with a next peak, so it has no boundary with it.", e$notes, fixed = TRUE)))
    st <- env$pe_mod$state
    expect_true(shiny::isolate(st$open))
    expect_identical(shiny::isolate(st$base), other)
    w <- shiny::isolate(st$log)
    expect_identical(w$action, "delete")
    expect_equal(w$rt_apex, pe3_rt(other, nrow(other$results$Peak_Extents)))
    pe3_ev(session, type = "apply", reason = "")
    expect_identical(nrow(sync$peak_detection$outputs$results$Peak_Extents), nrow(other$results$Peak_Extents) - 1L)
  })
  # the list of rows left out, in words (their values read back from the English message)
  e <- pe3_env()
  sk <- data.frame(action = "split", key = "The peak at %s min is already split near %s min.",
                   message = "The peak at 2.042 min is already split near 2.06 min.", stringsAsFactors = FALSE)
  expect_identical(e$pe_t4_skip_text(sk), "The peak at 2.042 min is already split near 2.06 min.")
  ru <- function(x) if (x == sk$key) "Пик при %s мин уже разделён около %s мин." else x
  expect_identical(e$pe_t4_skip_text(sk, ru, "ru"), "Пик при 2,042 мин уже разделён около 2,06 мин.")
  sk$message <- "something else"
  expect_identical(e$pe_t4_skip_text(sk, ru, "ru"), "something else")
})

test_that("a detection that fails keeps the edits for the next one; another chromatogram in tab 1 clears applied and pending edits", {
  pe3_skip()
  base <- pe3_det("base")
  fail <- FALSE
  pe3_run(det = function() if (fail) NULL else pe3_det("base"), function(env, session, sync, e, input, output) {
    session$setInputs(apply_peak_detection = 1)
    env$pe_on_apply(pe3_del(base, 2), integer(0)); session$flushReact()
    fail <<- TRUE
    e$notes <- character(0)
    session$setInputs(apply_peak_detection = 2)
    session$setInputs(pe_redetect_review = 1)
    expect_null(sync$peak_detection$outputs)
    expect_false(sync$peak_detection$completed)
    expect_identical(nrow(env$pending_edits()), 1L)
    expect_true(any(grepl("The manual peak edits (1) are kept and offered again at the next detection.", e$notes, fixed = TRUE)))
    # the next detection works: the dialog again, review
    fail <<- FALSE
    session$setInputs(apply_peak_detection = 3)
    session$setInputs(pe_redetect_review = 2)
    expect_true(shiny::isolate(env$pe_mod$state$open))
    pe3_ev(session, type = "apply", reason = "")
    expect_false(is.null(sync$peak_detection$outputs$results$Peak_Edits))
    # tab 1 loads another chromatogram: the result and its edits go
    sync$infile$chromatogram <- pe3_chrom(seed = 2)
    sync$peak_detection$outputs <- NULL; sync$peak_detection$completed <- FALSE
    session$flushReact()
    expect_null(sync$peak_detection$outputs)
    expect_null(env$pending_edits())
    expect_null(env$current_base())
    # pending edits also go with their chromatogram
    sync$infile$chromatogram <- pe3_chrom(seed = 1); session$flushReact()
    session$setInputs(apply_peak_detection = 4)
    env$pe_on_apply(pe3_del(base, 2), integer(0)); session$flushReact()
    sync$peak_detection$outputs <- NULL; session$flushReact()          # tab 2
    expect_identical(nrow(env$pending_edits()), 1L)
    sync$infile$chromatogram <- pe3_chrom(seed = 3); session$flushReact()   # tab 1
    expect_null(env$pending_edits())
  })
})

test_that("a detection started without the dialog keeps the edits of the result before it for the next detection", {
  pe3_skip()
  base <- pe3_det("base")
  pe3_run(function(env, session, sync, e, input, output) {
    session$setInputs(apply_peak_detection = 1)
    env$pe_on_apply(pe3_del(base, 2), integer(0)); session$flushReact()
    env$peak_detect_trigger(shiny::isolate(env$peak_detect_trigger()) + 1)   # (e.g. Phase 3 "Run all steps", PE4)
    session$flushReact()
    expect_identical(sync$peak_detection$outputs, base)
    expect_identical(nrow(env$pending_edits()), 1L)
  })
})

# ---- files and restore (3.4) ---------------------------------------------------------------------------------------------------------

#Saves tab 4's state after 'make' and opens it in a new session as the restore does (keys set, the shared results put back while
#lcqc_restoring(), then the checks); returns what the new session has ('after': run instead of the default opening of the editor,
#its value in $after)
pe3_roundtrip <- function(make, alter = NULL, after = NULL) {
  saved <- NULL
  pe3_run(function(env, session, sync, e, input, output) {
    make(env, session, sync, e, input, output)
    reg <- session$userData$lcqc_state
    saved <<- list(state = lapply(stats::setNames(nm = sort(ls(reg))), function(k) reg[[k]]$get()),
                   sync = shiny::isolate(shiny::reactiveValuesToList(sync$peak_detection)))
  })
  if (!is.null(alter)) saved <- alter(saved)
  got <- NULL
  pe3_run(function(env, session, sync, e, input, output) {
    e$calls <- 0L
    session$userData$lcqc_restoring <- TRUE
    reg <- session$userData$lcqc_state
    for (k in names(saved$state)) if (exists(k, envir = reg, inherits = FALSE)) reg[[k]]$set(saved$state[[k]])
    for (f in names(saved$sync)) sync$peak_detection[[f]] <- saved$sync[[f]]
    session$flushReact()
    session$userData$lcqc_restoring <- FALSE
    notes <- e$lcqc_after_restore_run(session)
    session$flushReact()
    got <<- list(saved = saved, published = sync$peak_detection$outputs, base = env$current_base(), notes = notes, calls = e$calls,
                 mismatch = shiny::isolate(env$pe_flags$mismatch), block = shiny::isolate(session$userData$lcqc_pe$save_block()),
                 pending = env$pending_edits(), badge = as.character(output$edited_peaks_badge$html))
    if (!is.null(after)) {
      got$after <<- after(env, session, sync, e, input, output)
    } else if (!is.null(got$published)) {
      session$setInputs(open_peak_editor = 1)
      st <- env$pe_mod$state
      got$ro <<- shiny::isolate(st$ro); got$open_log <<- shiny::isolate(st$log); got$open_applied <<- shiny::isolate(st$applied)
      if (isTRUE(got$mismatch)) {
        pe3_ev(session, type = "apply", reason = "")
        got$after_apply <<- list(mismatch = shiny::isolate(env$pe_flags$mismatch), block = shiny::isolate(session$userData$lcqc_pe$save_block()),
                                 published = sync$peak_detection$outputs)
      }
    }
  })
  got
}

test_that("an edited analysis is saved with the published result and its base, and opens unchanged (nothing recomputed, nothing cleared)", {
  pe3_skip()
  base <- pe3_det("base")
  lg <- pe3_del(base, 2)
  got <- pe3_roundtrip(function(env, session, sync, e, input, output) {
    session$setInputs(apply_peak_detection = 1)
    env$pe_on_apply(lg, integer(0)); session$flushReact()
  })
  ed <- lcqc_peak_edit(base, lg)
  expect_identical(got$saved$state[["peak_detect.outputs"]], ed)
  expect_identical(got$saved$state[["peak_detect.unedited"]], base)
  expect_identical(got$published, ed)          # the saved object itself
  expect_identical(got$base, base)
  expect_identical(got$notes, character(0))   # the check passes
  expect_false(got$mismatch); expect_null(got$block)
  expect_identical(got$calls, 0L)             # no detection run
  expect_false(got$ro)
  expect_identical(nrow(got$open_log), 1L)
  expect_match(got$badge, "Peaks edited by hand: 1", fixed = TRUE)
})

test_that("an analysis without edits keeps no value under the new keys and opens as before", {
  pe3_skip()
  base <- pe3_det("base")
  got <- pe3_roundtrip(function(env, session, sync, e, input, output) session$setInputs(apply_peak_detection = 1))
  expect_identical(got$saved$state[["peak_detect.outputs"]], base)
  expect_null(got$saved$state[["peak_detect.unedited"]])
  expect_null(got$saved$state[["peak_detect.state"]]$pending_edits)
  expect_null(got$saved$state[["peak_detect.outputs"]]$results$Peak_Edits)
  expect_identical(got$published, base)
  expect_identical(got$base, base)
  expect_identical(got$notes, character(0))
  expect_identical(got$badge, character(0))
})

test_that("a restore whose replay differs keeps the saved result, says so and refuses the database Save until Apply", {
  pe3_skip()
  base <- pe3_det("base")
  pe <- base$results$Peak_Extents
  b <- lcqc_peak_edit_bounds(base, pe$rt_finmax[4], "end")
  lg <- lcqc_peak_edits(data.frame(action = "set", rt_apex = pe$rt_finmax[4], limit = "end", rt_to = b[["hi"]], rt_from = pe$rt_ends[4]))
  # (a saved log whose replay in this version gives another end: the stored row says one point less)
  got <- pe3_roundtrip(function(env, session, sync, e, input, output) {
    session$setInputs(apply_peak_detection = 1)
    env$pe_on_apply(lg, integer(0)); session$flushReact()
  }, alter = function(s) {
    tt <- base$results$Chromatogram[[1]]
    k <- match(b[["hi"]], tt)
    s$state[["peak_detect.outputs"]]$results$Peak_Edits$log$rt_to <- tt[k - 1]
    s$sync$outputs <- s$state[["peak_detect.outputs"]]
    s
  })
  expect_true(got$mismatch)
  expect_identical(got$notes, "The manual edits give slightly different peaks in this LCQC version. Open the editor and press Apply to update the analysis.")
  expect_identical(got$block, got$notes)
  expect_identical(got$published, got$saved$state[["peak_detect.outputs"]])   # the saved result stays
  expect_match(got$badge, "badge-danger", fixed = TRUE)
  # the editor offers the saved edits as changes: Apply publishes their replay and lifts the block
  expect_identical(nrow(got$open_applied), 0L)
  expect_identical(nrow(got$open_log), 1L)
  expect_false(got$after_apply$mismatch); expect_null(got$after_apply$block)
  expect_identical(got$after_apply$published$results$Peak_Extents$rt_ends[4], got$saved$state[["peak_detect.outputs"]]$results$Peak_Edits$log$rt_to)
})

test_that("an analysis saved again by LCQC 1.3.0 (no unedited result) opens as edited, base not available: read-only editor offering Detect again", {
  pe3_skip()
  base <- pe3_det("base")
  got <- pe3_roundtrip(function(env, session, sync, e, input, output) {
    session$setInputs(apply_peak_detection = 1)
    env$pe_on_apply(pe3_del(base, 2), integer(0)); session$flushReact()
  }, alter = function(s) { s$state[["peak_detect.unedited"]] <- NULL; s })
  expect_false(is.null(got$published$results$Peak_Edits))   # a 1.3.0-style read: the edited result
  expect_null(got$base)
  expect_length(got$notes, 1L)
  expect_match(got$notes, "without the unedited detection result", fixed = TRUE)
  expect_false(got$mismatch); expect_null(got$block)         # the database Save is allowed
  expect_true(got$ro)
  expect_match(got$badge, "Peaks edited by hand: 1", fixed = TRUE)
  # "Detect again" in the read-only editor: the re-detection dialog
  pe3_run(function(env, session, sync, e, input, output) {
    session$userData$lcqc_restoring <- TRUE
    reg <- session$userData$lcqc_state
    reg[["peak_detect.outputs"]]$set(got$published); sync$peak_detection$outputs <- got$published; sync$peak_detection$completed <- TRUE
    session$flushReact(); session$userData$lcqc_restoring <- FALSE; session$flushReact()
    expect_null(env$current_base())
    session$setInputs(open_peak_editor = 1)
    expect_true(shiny::isolate(env$pe_mod$state$ro))
    m0 <- length(e$modals)
    pe3_ev(session, type = "redetect")
    expect_identical(length(e$modals), m0 + 1L)
    session$setInputs(pe_redetect_review = 1)
    expect_identical(sync$peak_detection$outputs, base)
    expect_true(shiny::isolate(env$pe_mod$state$open))
    expect_false(shiny::isolate(env$pe_mod$state$ro))
  })
})

test_that("pending edits are saved with the analysis and come back for the next detection", {
  pe3_skip()
  base <- pe3_det("base")
  got <- pe3_roundtrip(function(env, session, sync, e, input, output) {
    session$setInputs(apply_peak_detection = 1)
    env$pe_on_apply(pe3_del(base, 2), integer(0)); session$flushReact()
    sync$peak_detection$outputs <- NULL; session$flushReact()
  })
  expect_identical(nrow(got$saved$state[["peak_detect.state"]]$pending_edits), 1L)
  expect_null(got$saved$state[["peak_detect.outputs"]])
  expect_null(got$published)
  expect_identical(nrow(got$pending), 1L)
})

# ---- Target Peaks (5.8) ----------------------------------------------------------------------------------------------------------------

test_that("Target Peaks: deleting below the target is allowed and said; the editor warns before deleting a kept peak", {
  pe3_skip()
  tp <- pe3_det("target")
  skip_if(is.null(tp$results$Target_Peaks), "no Target result")
  n <- nrow(tp$results$Peak_Extents)
  pe3_run(det = function() pe3_det("target"), function(env, session, sync, e, input, output) {
    session$setInputs(apply_peak_detection = 1)
    e$notes <- character(0)
    session$setInputs(open_peak_editor = 1)
    st <- env$pe_mod$state
    pe3_ev(session, type = "select", peak = n)
    pe3_ev(session, type = "cmd", name = "delete")
    expect_identical(shiny::isolate(st$dlg)$kind, "confirm")     # a kept peak: confirmation first
    pe3_ev(session, type = "dlg", choice = "ok")
    pe3_ev(session, type = "apply", reason = "")
    expect_identical(nrow(sync$peak_detection$outputs$results$Peak_Extents), n - 1L)
    expect_true(any(grepl(sprintf("Number of peaks now: %s; the target was %s.", n - 1L, tp$results$Target_Peaks$summary$npeaks), e$notes, fixed = TRUE)))
  })
})

# ---- inputs, settings and tab 5 --------------------------------------------------------------------------------------------------------

test_that("the editor's inputs are never saved with an analysis", {
  pe3_skip()
  env <- new.env(); sys.source(file.path(shiny_app_dir, "utils", "session_state.R"), envir = env)
  for (id in c("peak_detect-lcqc_pe-ev", "peak_detect-lcqc_pe-reason", "peak_detect-lcqc_pe-open", "lcqc_pe-snap", "lcqc_pe-reason"))
    expect_false(env$lcqc_input_saved(id, "x"), info = id)
  expect_true(env$lcqc_input_saved("peak_detect-sens_fd", 2))
  expect_true(env$lcqc_input_saved("peak_detect-xlcqc_pe-x", 2))   # (only the module's own ids)
  pe3_run(function(env2, session, sync, e, input, output) {
    session$setInputs(`lcqc_pe-reason` = "why", `lcqc_pe-ev` = list(type = "snap", on = TRUE, nonce = 1))
    snap <- e$lcqc_input_snapshot(input)
    expect_false(any(grepl("lcqc_pe", names(snap), fixed = TRUE)))
    expect_true("sens_fd" %in% names(snap))
  })
})

test_that("lcqc_integ_args(): tab 5's inputs, else the defaults of the configuration; tab 5 integrates an edited detection with them", {
  pe3_skip()
  e <- pe3_env()
  cfg <- jsonlite::read_json(file.path(shiny_app_dir, "config", "default_settings.json"))
  expect_identical(e$lcqc_integ_args(list(), cfg), list(method = "pdrop", skim = 10L, dyson = 10L, crit_w = "auto"))
  inp <- list(`integration-integration_method` = "tskim", `integration-integration_skim` = 5, `integration-integration_dyson` = 20,
              `integration-auto_crit_width_int` = FALSE, `integration-manual_width_int` = 7)
  expect_identical(e$lcqc_integ_args(inp, cfg, ns = "integration-"), list(method = "tskim", skim = 5, dyson = 20, crit_w = 7))
  expect_identical(e$lcqc_integ_args(list(auto_crit_width_int = TRUE, integration_method = "exskim"), cfg)$crit_w, "auto")
  # tab 5 on an edited result: the same as chrom_skim() with those settings
  e5 <- new.env(parent = globalenv())
  for (f in c("server_modules/tab5_integration_server.R", "utils/lcqc_adapter.R", "utils/messages.R", "utils/helper.R", "utils/session_state.R",
              "utils/info_translator.R", "utils/tag_utils.R", "utils/range_badges.R", "utils/peak_picker_modal.R", "utils/peak_indices_badge.R",
              "utils/empty_state.R", "utils/input_help.R", "utils/help_buttons.R")) {
    code <- readLines(file.path(shiny_app_dir, f), warn = FALSE, encoding = "UTF-8")
    suppressPackageStartupMessages(eval(parse(text = code[!grepl("^\\s*source\\(", code)], encoding = "UTF-8"), envir = e5))
  }
  e5$showNotification <- function(...) invisible("id"); e5$Sys.sleep <- function(...) invisible()
  e5$withProgress <- function(expr, ...) expr; e5$incProgress <- function(...) invisible()
  base <- pe3_q(chrom_detect(pe3_chrom(), plotset = "make"))
  ed <- pe3_q(lcqc_peak_edit(base, pe3_del(base, 2)))
  rv <- shiny::reactiveValues
  sync <- rv(infile = rv(completed = TRUE), peak_detection = rv(outputs = NULL, completed = FALSE, excluded_peaks = integer(0)),
             integration = rv(outputs = NULL, completed = FALSE), deconvolution = rv(completed = FALSE), symmetry = rv(completed = FALSE),
             metrics = rv(completed = FALSE))
  res <- NULL
  pe3_q(shiny::testServer(e5$integration_server, args = list(sync = sync, config = cfg, i18n = list(t = function(x) x)), {
    session$setInputs(integration_method = "pdrop", integration_skim = 10, integration_dyson = 10, auto_crit_width_int = TRUE, manual_width_int = 5)
    sync$peak_detection$outputs <- ed; sync$peak_detection$completed <- TRUE; session$flushReact()
    session$setInputs(apply_integration = 1)
    res <<- sync$integration$outputs
  }))
  ref <- pe3_q(chrom_skim(ed, method = "pdrop", skim = 10, dyson = 10, crit_w = "auto", asprat = 0.75, plotset = "make"))
  expect_identical(res$integ_res, ref$integ_res)
  expect_identical(nrow(res$integ_res), 3L)
})

pe3_html <- function(x) paste(as.character(if (is.list(x) && !is.null(x$html)) x$html else x), collapse = " ")

# ---- the fixes of the PE3 reviews -------------------------------------------------------------------------------------------------------

test_that("review 1, defects 1 and 2: Detect and review, then Apply, completes the new detection (no peak-number map) and keeps the reasons; the next Apply has its map again", {
  pe3_skip()
  base <- pe3_det("base")
  pe3_run(function(env, session, sync, e, input, output) {
    session$setInputs(apply_peak_detection = 1)
    lg <- pe3_del(base, 2)
    lg$reason <- "baseline drift"; lg$by <- "anna"; lg$at <- "2026-12-24T10:00:00Z"
    expect_true(env$pe_on_apply(lg, integer(0))); session$flushReact()
    ed <- sync$peak_detection$outputs
    expect_identical(session$userData$lcqc_pe_renumber$map, c(1L, NA, 2L, 3L))   # an ordinary Apply: its map
    expect_identical(session$userData$lcqc_pe_renumber$excluded_before, integer(0))
    # detect again and review: the unedited new detection is published as a detection (no map), and so is the Apply that
    # completes it (a map from the unedited detection would move the numbers of tabs 8 and 9, which still name the peaks of the
    # edited result before it, onto other peaks)
    session$setInputs(apply_peak_detection = 2)
    session$setInputs(pe_redetect_review = 1)
    expect_identical(sync$peak_detection$outputs, base)
    expect_null(session$userData$lcqc_pe_renumber)
    expect_true(env$pe_mem$review_open)
    pe3_ev(session, type = "apply", reason = "")
    out <- sync$peak_detection$outputs
    expect_identical(out$results$Peak_Extents, ed$results$Peak_Extents)
    expect_null(session$userData$lcqc_pe_renumber)
    expect_false(env$pe_mem$review_open)
    # (the record of the re-applied edit is kept, its reason too: it was lost before)
    lg2 <- out$results$Peak_Edits$log
    expect_identical(lg2$reason, "baseline drift"); expect_identical(lg2$by, "anna"); expect_identical(lg2$at, "2026-12-24T10:00:00Z")
    # the next Apply is an ordinary one: its map; the earlier edit keeps its reason, the new one gets the reason typed now
    session$setInputs(open_peak_editor = 1)
    pe3_ev(session, type = "select", peak = 1); pe3_ev(session, type = "cmd", name = "delete")
    pe3_ev(session, type = "apply", reason = "second")
    expect_identical(session$userData$lcqc_pe_renumber$map, c(NA, 1L, 2L))
    lg3 <- sync$peak_detection$outputs$results$Peak_Edits$log
    expect_identical(nrow(lg3), 2L)
    expect_identical(lg3$reason[match(pe3_rt(base, c(1, 2)), lg3$rt_apex)], c("second", "baseline drift"))
    # a review left with Cancel: the new detection stays unedited, and the next Apply has its map
    session$setInputs(apply_peak_detection = 3)
    session$setInputs(pe_redetect_review = 2)
    expect_true(env$pe_mem$review_open)
    pe3_ev(session, type = "cancel"); pe3_ev(session, type = "dlg", choice = "discard")
    expect_false(env$pe_mem$review_open)
    expect_identical(sync$peak_detection$outputs, base)
    expect_true(env$pe_on_apply(pe3_del(base, 4), integer(0))); session$flushReact()
    expect_identical(session$userData$lcqc_pe_renumber$map, c(1L, 2L, 3L, NA))
  })
})

#The edit of the restore test above: the end of peak 4 moved; the saved row says one point less than this version gives
pe3_mismatch <- function(base, reason = NA_character_) {
  pe <- base$results$Peak_Extents
  b <- lcqc_peak_edit_bounds(base, pe$rt_finmax[4], "end")
  lg <- lcqc_peak_edits(data.frame(action = "set", rt_apex = pe$rt_finmax[4], limit = "end", rt_to = b[["hi"]], rt_from = pe$rt_ends[4]))
  lg$reason <- reason
  list(make = function(env, session, sync, e, input, output) {
         session$setInputs(apply_peak_detection = 1)
         env$pe_on_apply(lg, integer(0)); session$flushReact()
       },
       alter = function(s) {
         tt <- base$results$Chromatogram[[1]]
         s$state[["peak_detect.outputs"]]$results$Peak_Edits$log$rt_to <- tt[match(b[["hi"]], tt) - 1]
         s$sync$outputs <- s$state[["peak_detect.outputs"]]
         s
       })
}

test_that("review 1, defects 2 and 3: after a restore check that found other peaks, Reset then Apply publishes the unedited result; Apply keeps the saved reasons", {
  pe3_skip()
  base <- pe3_det("base")
  m <- pe3_mismatch(base, reason = "tail cut")
  got <- pe3_roundtrip(m$make, m$alter, after = function(env, session, sync, e, input, output) {
    session$setInputs(open_peak_editor = 1)
    st <- env$pe_mod$state
    pe3_ev(session, type = "reset")
    n_log <- nrow(shiny::isolate(st$log))
    pe3_ev(session, type = "apply", reason = "")
    list(n_log = n_log, open = shiny::isolate(st$open), published = sync$peak_detection$outputs, mismatch = shiny::isolate(env$pe_flags$mismatch),
         block = shiny::isolate(session$userData$lcqc_pe$save_block()), notes = e$notes)
  })
  expect_true(got$mismatch)
  expect_identical(got$after$n_log, 0L)
  expect_false(got$after$open)                                         # applied (before: "There are no changes to apply.")
  expect_false(any(grepl("There are no changes to apply.", got$after$notes, fixed = TRUE)))
  expect_identical(got$after$published, base)                           # the unedited result
  expect_false(got$after$mismatch); expect_null(got$after$block)        # the database Save is allowed again
  # Apply of the saved edits as offered: their reason stays (before: NA)
  got2 <- pe3_roundtrip(m$make, m$alter, after = function(env, session, sync, e, input, output) {
    session$setInputs(open_peak_editor = 1)
    pe3_ev(session, type = "apply", reason = "")
    sync$peak_detection$outputs$results$Peak_Edits$log
  })
  expect_true(got2$mismatch)
  expect_identical(got2$after$reason, "tail cut")
  # (with a reason typed, as a database requires: the saved reason still stays)
  got3 <- pe3_roundtrip(m$make, m$alter, after = function(env, session, sync, e, input, output) {
    session$setInputs(open_peak_editor = 1)
    pe3_ev(session, type = "apply", reason = "updated to LCQC 1.4.0")
    sync$peak_detection$outputs$results$Peak_Edits$log
  })
  expect_identical(got3$after$reason, "tail cut")
  # an ordinary round is not stale: with nothing changed, Apply has nothing to apply
  pe3_run(function(env, session, sync, e, input, output) {
    session$setInputs(apply_peak_detection = 1)
    session$setInputs(open_peak_editor = 1)
    expect_false(isTRUE(shiny::isolate(env$pe_mod$state$stale)))
    pe3_ev(session, type = "apply", reason = "")
    expect_true(shiny::isolate(env$pe_mod$state$open))
    expect_true(any(grepl("There are no changes to apply.", e$notes, fixed = TRUE)))
  })
})

test_that("review 2, defect 1: a Target result that found fewer peaks than the target is not blamed on the edits", {
  pe3_skip()
  tp <- pe3_det("target")
  skip_if(is.null(tp$results$Target_Peaks), "no Target result")
  n <- nrow(tp$results$Peak_Extents)
  skip_if(!identical(as.integer(tp$results$Target_Peaks$summary$n_kept), n), "n_kept is not the number of peaks")
  # (the detection kept n peaks of a target of n + 2)
  short <- tp; short$results$Target_Peaks$summary$npeaks <- n + 2L
  pe <- tp$results$Peak_Extents
  b <- lcqc_peak_edit_bounds(tp, pe$rt_finmax[n], "end")
  mv <- lcqc_peak_edits(data.frame(action = "set", rt_apex = pe$rt_finmax[n], limit = "end", rt_to = b[["hi"]], rt_from = pe$rt_ends[n]))
  pe3_run(det = function() short, function(env, session, sync, e, input, output) {
    session$setInputs(apply_peak_detection = 1)
    e$notes <- character(0)
    # a moved end: no notice, no line above the Target table
    expect_true(env$pe_on_apply(mv, integer(0))); session$flushReact()
    expect_identical(nrow(sync$peak_detection$outputs$results$Peak_Extents), n)
    expect_false(any(grepl("the target was", e$notes, fixed = TRUE)))
    expect_null(e$pe_t4_target_note(sync$peak_detection$outputs))
    # a deletion lowers the number: said, and the line shows
    both <- lcqc_peak_edits(rbind(mv, pe3_del(tp, 1)))
    expect_true(env$pe_on_apply(both, integer(0))); session$flushReact()
    expect_true(any(grepl(sprintf("Number of peaks now: %s; the target was %s.", n - 1L, n + 2L), e$notes, fixed = TRUE)))
    expect_identical(e$pe_t4_target_note(sync$peak_detection$outputs), sprintf("Number of peaks after manual edits: %s (target %s)", n - 1L, n + 2L))
    # a later Apply that does not change the number again: no notice
    e$notes <- character(0)
    expect_true(env$pe_on_apply(pe3_del(tp, 1), integer(0))); session$flushReact()
    expect_false(any(grepl("the target was", e$notes, fixed = TRUE)))
  })
  # (a result without edits never has the line)
  e <- pe3_env()
  expect_null(e$pe_t4_target_note(short))
})

test_that("review 2, defect 2: the Target Peaks table says which kept candidates were edited (column Edited after Status); none without edits", {
  pe3_skip()
  tp <- pe3_det("target")
  skip_if(is.null(tp$results$Target_Peaks), "no Target result")
  ed <- lcqc_peak_edit(tp, pe3_del(tp, 1), plot = FALSE)
  cand <- ed$results$Target_Peaks$candidates
  skip_if(!"edit" %in% names(cand), "no edit column in the candidates")
  e <- pe3_env()
  mark <- function(x) paste0("<", x, ">")
  d <- e$target_candidates_display(cand, mark)
  expect_identical(colnames(d)[match("status", colnames(d)) + 1L], "edit")
  expect_identical(sort(setdiff(colnames(d), "edit")), sort(intersect(names(e$target_candidate_headers), colnames(cand))))
  k <- which(cand$edit %in% "deleted")
  expect_length(k, 1L)
  expect_identical(d$edit[k], "<deleted>")
  expect_identical(d$status[k], "<Kept>")
  expect_true(all(d$edit[-k] == "-"))
  expect_identical(e$target_candidate_header("edit"), "Edited")
  expect_identical(e$target_candidate_header("status"), "Status")
  expect_identical(unname(e$target_candidate_edit_words), c("deleted", "merged", "split"))
  # without edits: no such column (as before)
  expect_false("edit" %in% colnames(e$target_candidates_display(tp$results$Target_Peaks$candidates, mark)))
  # in tab 4
  pe3_run(det = function() tp, function(env, session, sync, e, input, output) {
    session$setInputs(apply_peak_detection = 1)
    expect_false(grepl("Edited", pe3_html(output$target_table), fixed = TRUE))
    expect_true(env$pe_on_apply(pe3_del(tp, 1), integer(0))); session$flushReact()
    tt <- pe3_html(output$target_table)
    expect_match(tt, "Edited", fixed = TRUE)
    expect_match(tt, "{\"name\":\"edit\",\"targets\":9}", fixed = TRUE)   # (the rows are sent by the server: their words are tested above)
  })
})

# ---- Phase 3 Run all steps: the tab 4 seams (5.7; utils/db_engine_run.R) ----------------------------------------------------------

test_that("Run all steps seams: run_start takes the edits (no dialog at the detection), replay applies them exactly or opens the review, run_end keeps an unused log", {
  pe3_skip()
  base <- pe3_det("base")
  skip_if(nrow(base$results$Peak_Extents) != 4, "unexpected peaks")
  pe3_run(function(env, session, sync, e, input, output) {
    pe <- session$userData$lcqc_pe
    for (f in c("run_start", "replay", "run_end", "review_open")) expect_true(is.function(pe[[f]]), info = f)
    session$setInputs(apply_peak_detection = 1)
    lg <- pe3_del(base, 2)
    expect_true(env$pe_on_apply(lg, integer(0)))
    session$flushReact()
    #(the notice after Apply offers Recompute now only where Run all steps exists)
    expect_false(any(grepl("Recompute integration and the later steps now", e$notes, fixed = TRUE)))
    #run_start: the applied log is taken; the detection that follows opens no dialog and keeps nothing for later
    held <- pe$run_start()
    expect_identical(nrow(held), 1L)
    m0 <- length(e$modals); n0 <- e$calls
    session$setInputs(apply_peak_detection = 2)
    expect_identical(length(e$modals), m0)
    expect_identical(e$calls, n0 + 1L)
    expect_identical(sync$peak_detection$outputs, base)
    expect_null(env$pending_edits())
    #replay: applied exactly, published as the detection (as Apply does)
    expect_true(pe$replay(held))
    session$flushReact()
    expect_identical(sync$peak_detection$outputs, lcqc_peak_edit(base, held))
    expect_null(session$userData$lcqc_pe_renumber)
    pe$run_end(NULL)
    expect_false(isTRUE(env$pe_mem$chain))
    #a log that does not replay exactly (another detection): the editor opens for review, FALSE
    other <- pe3_det("other")
    held <- pe$run_start()
    env$current_base(other)
    bad <- lcqc_peak_edits(data.frame(action = "delete", rt_apex = 0.5))
    expect_false(pe$replay(bad))
    pe$run_end(NULL)
    #run_end with a log the chain did not use: kept for the next detection, with the notice
    e$notes <- character(0)
    pe$run_end(held)
    expect_identical(nrow(env$pending_edits()), 1L)
    expect_true(any(grepl("are kept and offered again at the next detection", e$notes, fixed = TRUE)))
  })
})

test_that("the editor's rows carry the database login (DOMAIN\\user) for the four-eyes rule; Recompute now calls Run all steps from tab 5", {
  pe3_skip()
  src <- paste(readLines(file.path(shiny_app_dir, "server_modules", "tab4_peak_detect_server.R"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect_match(src, "login = function() tryCatch(lcqc::lcqc_db_actor()$login", fixed = TRUE)
  base <- pe3_det("base")
  pe3_run(function(env, session, sync, e, input, output) {
    calls <- list()
    session$userData$lcqc_run_all_steps <- function(...) calls[[length(calls) + 1]] <<- list(...)
    session$setInputs(apply_peak_detection = 1)
    e$notes <- character(0)
    expect_true(env$pe_on_apply(pe3_del(base, 2), integer(0)))
    expect_true(any(grepl("Recompute integration and the later steps now", e$notes, fixed = TRUE)))
    session$setInputs(`lcqc_pe-recompute` = 1)
    expect_identical(calls, list(list(from = "integ")))
  })
})
