# utils/db_engine_run.R
# Run all steps (design/phase3_certificates_spec.md 3.3; design/peak_editor_spec.md 5.5, 5.7).
#
# The button in the status bar presses the Apply / Calculate buttons of tabs 2-8 again, in the order of the steps, each
# after the step before it has finished: a reactive state machine, not a loop that blocks. Each press is sent after the
# flush that finished the step before it (session$onFlushed), so that the inputs the step needs (peak lists refilled by
# a new detection, values filled by an armed method) have come back from the browser first. A step that does not
# complete stops the chain and is named. Without a database it works the same (not a database feature).
#
# Contract C2 (design/wp5_notes/U-RUN.md):
#   session$userData$lcqc_run_all_steps(from = NULL, keep_edits = NULL, confirm = TRUE, on_done = NULL, steps = NULL)
#   session$userData$lcqc_run_all_state   reactiveVal list(running, step, failed_step, done_steps, review, stopped)
# Tab 4 seams used (server_modules/tab4_peak_detect_server.R): session$userData$lcqc_pe$run_start(), $replay(log),
# $run_end(log).

# The steps in their order: the button pressed, the name shown (a key of the app's translation files), and whether the
# step finishes later than its press (the deconvolution runs as a background job)
db_run_step_table <- list(
  baseline = list(button = "baseline-calculate_baseline", label = "Baseline Correction"),
  smooth = list(button = "smoothing-apply_smoothing", label = "Smoothing"),
  detect = list(button = "peak_detect-apply_peak_detection", label = "Peak Detection"),
  integ = list(button = "integration-apply_integration", label = "Integration"),
  dconv = list(button = "deconvolution-apply_deconvolution", label = "Deconvolution", async = TRUE),
  psym = list(button = "symmetry-apply_symmetry", label = "Peak Symmetry"),
  tplate = list(button = "performance-apply_tplate", label = "Theoretical Plates"),
  res = list(button = "performance-apply_resolution", label = "Resolution"),
  pv = list(button = "performance-apply_pv", label = "Peak-to-Valley Ratio"),
  retf = list(button = "performance-apply_retention_factor", label = "Retention Factors"),
  sepf = list(button = "performance-apply_separation_factor", label = "Separation Factors"),
  addmets = list(button = "performance-apply_addmets", label = "Additional Performance Metrics"),
  visc = list(button = "performance-visc_calc", label = "Dynamic Viscosity")
)
db_run_order <- names(db_run_step_table)

# Has the step a result now? TRUE / FALSE; NA for the viscosity, which writes nothing to 'sync' (done once pressed)
db_run_done <- function(sync, step) {
  rv <- function(name) { x <- sync[[name]]; if (shiny::is.reactivevalues(x)) x else NULL }
  switch(step,
    baseline = isTRUE(rv("baseline")$completed),
    smooth = isTRUE(rv("smoothing")$completed),
    detect = isTRUE(rv("peak_detection")$completed) && !is.null(rv("peak_detection")$outputs),
    integ = isTRUE(rv("integration")$completed),
    dconv = isTRUE(rv("deconvolution")$completed),
    psym = isTRUE(rv("symmetry")$completed),
    visc = NA,
    !is.null(rv("metrics")[[paste0(step, "_outputs")]]))
}

# Clears the result of a step about to be run again, so that only a result of this press counts (a step that stops
# with an error, or refuses its inputs, then leaves no result). Detection, integration, deconvolution and symmetry as
# tab 2 clears them after a new baseline; the metrics one by one.
db_run_clear <- function(sync, step) {
  shiny::isolate({
    grp <- switch(step, detect = "peak_detection", integ = "integration", dconv = "deconvolution", psym = "symmetry", NULL)
    if (!is.null(grp)) {
      rv <- sync[[grp]]
      if (shiny::is.reactivevalues(rv)) { rv$completed <- FALSE; rv$outputs <- NULL }
    } else if (step %in% c("tplate", "res", "pv", "retf", "sepf", "addmets")) {
      rv <- sync$metrics
      if (shiny::is.reactivevalues(rv)) rv[[paste0(step, "_outputs")]] <- NULL
    }
  })
  invisible()
}

# The steps of a chain, in order: those of the armed method version (link$armed$steps, contract C6) when one is armed,
# else those every analysis needs (lcqc:::.lcqc_method_steps_of() without a method: baseline, detection, integration,
# plate numbers), together with every step done on this chromatogram ('seen'); baseline and smoothing always (the
# engine always runs them). 'from': the first step (e.g. "integ").
db_run_plan <- function(armed = NULL, seen = character(0), from = NULL) {
  base <- if (length(armed)) as.character(unlist(armed)) else
    tryCatch(lcqc:::.lcqc_method_steps_of(NULL), error = function(e) c("baseline", "detect", "integ", "tplate"))
  st <- db_run_order[db_run_order %in% unique(c("baseline", "smooth", base, seen))]
  if (!is.null(from) && from %in% db_run_order) st <- st[match(st, db_run_order) >= match(from, db_run_order)]
  st
}

# The peak lists and pairs of tab 8 that differ from those a new detection fills in (every kept peak; consecutive
# pairs): they were chosen by hand and are refilled when the peaks are detected again. Returns the metric names.
db_run_hand_pairs <- function(input, sync) {
  pe <- shiny::isolate(sync$peak_detection$outputs$results$Peak_Extents)
  if (is.null(pe) || !NROW(pe)) return(character(0))
  ex <- shiny::isolate(as.integer(sync$peak_detection$excluded_peaks))
  ids <- if ("peak" %in% colnames(pe)) pe$peak else seq_len(nrow(pe))
  ids <- ids[!ids %in% ex]
  norm <- function(x) gsub("\\s+", "", paste(as.character(unlist(x)), collapse = ","))
  def <- list(retf = paste(ids, collapse = ","),
              p1 = if (length(ids) >= 2) paste(ids[-length(ids)], collapse = ",") else "",
              p2 = if (length(ids) >= 2) paste(ids[-1], collapse = ",") else "")
  out <- character(0)
  v <- shiny::isolate(input[["performance-retf_peaks_manual"]])
  if (!is.null(v) && !identical(norm(v), def$retf)) out <- c(out, "Retention Factors")
  for (m in list(c("res", "Resolution"), c("pv", "Peak-to-Valley Ratio"), c("sepf", "Separation Factors"))) {
    a <- shiny::isolate(input[[paste0("performance-", m[1], "_peaks1_manual")]])
    b <- shiny::isolate(input[[paste0("performance-", m[1], "_peaks2_manual")]])
    if ((!is.null(a) && !identical(norm(a), def$p1)) || (!is.null(b) && !identical(norm(b), def$p2))) out <- c(out, m[2])
  }
  out
}

# The estimated time of the deconvolution (seconds) with tab 6's settings on the current peaks; NA when there are none
db_run_decon_sec <- function(input, sync) {
  if (!exists("decon_fit_plan", mode = "function")) return(NA_real_)
  pe <- shiny::isolate(sync$peak_detection$outputs$results$Peak_Extents)
  if (is.null(pe) || !NROW(pe)) return(NA_real_)
  g <- function(id) shiny::isolate(input[[paste0("deconvolution-", id)]])
  modres <- g("deconvolution_modres")
  peaks <- decon_eligible_peaks(pe, modres, shiny::isolate(sync$peak_detection$excluded_peaks))
  plan <- tryCatch(decon_fit_plan(pe, peaks, g("deconvolution_method"), g("deconvolution_optmet"), modres,
                                  speed = if (exists("decon_speed", mode = "function")) decon_speed() else 1),
                   error = function(e) NULL)
  if (is.null(plan)) NA_real_ else sum(plan$sec)
}

# An armed method still filling its fields (contract C6 / critique 3: U-ARM sets link$fill_pending)
db_run_fill_pending <- function(session) {
  link <- session$userData$lcqc_db_link
  shiny::is.reactivevalues(link) && isTRUE(shiny::isolate(link$fill_pending))
}

# The state of tab 6's deconvolution job (server_modules/tab6_deconvolution_server.R: list(state, seq); NULL when tab 6
# is not running). Read reactively unless isolated by the caller.
db_run_decon_state <- function(session) {
  f <- session$userData$lcqc_decon_state
  if (is.function(f)) tryCatch(f(), error = function(e) NULL) else NULL
}
# Has the job failed (or been cancelled) since the press whose counter was 'seq0'?
db_run_decon_failed <- function(ds, seq0) {
  is.list(ds) && isTRUE(ds$state %in% c("failed", "cancelled")) && isTRUE(as.integer(ds$seq) > as.integer(seq0 %||% -1L))
}

# The status-bar part and the state machine. Root input/output/session (called from status_bar_server()). 'click':
# presses a button by its full id (the browser's click; tests pass their own); 'timeout': seconds a pressed button may
# take to answer before the chain stops ("did not start": a locked or disabled button).
run_all_steps_server <- function(input, output, session, sync, i18n, click = NULL, timeout = 30) {
  if (is.null(click)) click <- function(id) shiny::withReactiveDomain(session, shinyjs::click(id, asis = TRUE))
  tr <- function(x) {
    r <- tryCatch(suppressWarnings(i18n$t(x)), error = function(e) x)
    if (!length(r) || is.na(r[1]) || !nzchar(r[1])) x else as.character(r[1])
  }
  ud <- session$userData
  idle <- list(running = FALSE, step = NULL, failed_step = NULL, done_steps = character(0), review = FALSE, stopped = FALSE)
  state <- shiny::reactiveVal(idle)
  ud$lcqc_run_all_state <- state
  # (not reactive: the chain in progress, the request waiting for the confirmation, the steps done on this chromatogram)
  mem <- new.env(parent = emptyenv())
  mem$phase <- "idle"
  mem$seen <- character(0)
  mem$n_click <- 0L

  # Steps done on this chromatogram (also those whose results a later change cleared), for the plan; a new chromatogram
  # starts again
  shiny::observe({
    d <- vapply(db_run_order, function(s) isTRUE(db_run_done(sync, s)), logical(1))
    if (any(d)) mem$seen <- union(mem$seen, db_run_order[d])
  })
  shiny::observeEvent(input[[db_run_step_table$visc$button]], mem$seen <- union(mem$seen, "visc"), ignoreInit = TRUE)
  shiny::observeEvent(sync$infile$chromatogram, mem$seen <- character(0), ignoreNULL = FALSE, ignoreInit = TRUE)

  pe <- function() { x <- ud$lcqc_pe; if (is.list(x)) x else NULL }
  pe_held <- function() {
    p <- pe()
    if (is.null(p)) return(NULL)
    lg <- tryCatch(shiny::isolate(p$log()), error = function(e) NULL)
    if (!NROW(lg)) lg <- tryCatch(shiny::isolate(p$pending()), error = function(e) NULL)
    if (NROW(lg)) lg else NULL
  }
  label <- function(s) tr(db_run_step_table[[s]]$label)
  note <- function(text, type = "message", duration = 8) showNotification(text, type = type, duration = duration)

  finish <- function(failed = NULL, review = FALSE, stopped = FALSE) {
    st <- shiny::isolate(state())
    if (!isTRUE(st$running)) return(invisible())
    # (edits taken at the start and not yet replayed - the chain stopped before the detection - are kept for the next one)
    p <- pe()
    if (isTRUE(mem$pe_started) && is.function(p$run_end)) p$run_end(if (isTRUE(mem$keep)) mem$log_held else NULL)
    mem$pe_started <- FALSE
    mem$log_held <- NULL
    mem$phase <- "idle"
    res <- list(running = FALSE, step = if (review) "detect" else NULL, failed_step = failed, done_steps = st$done_steps,
                review = review, stopped = stopped)
    state(res)
    if (!is.null(failed)) {
      note(sprintf(tr(if (identical(mem$why, "start")) "Run all steps stopped at %s: the step did not start (its button is not available yet)."
                      else "Run all steps stopped at %s: the step did not complete. Check its settings and messages, then run it again."),
                   label(failed)), "error", 15)
    } else if (review) {
      note(tr("Run all steps stopped after peak detection: the manual peak edits do not all fit the new peaks. Check them in the peak editor and press Apply, then run the later steps again."), "warning", 20)
    } else if (stopped) {
      note(tr("Run all steps was stopped."), "warning")
    } else {
      note(sprintf(tr("Run all steps finished. Steps run: %s."), length(st$done_steps)), "message")
    }
    f <- mem$on_done
    mem$on_done <- NULL
    if (is.function(f)) f(res)
    invisible(res)
  }
  fail <- function(step, why = "complete") { mem$why <- why; finish(failed = step) }

  # Presses the button of the current step after this flush (or waits while an armed method fills its fields)
  send <- function() {
    s <- mem$steps[mem$i]
    if (db_run_fill_pending(session)) { mem$phase <- "hold"; return(invisible()) }
    mem$phase <- "clicked"
    mem$ticks <- 0L
    mem$n_click <- mem$n_click + 1L
    # (the deconvolution job's counter before this press: a failure after it stops the chain)
    if (isTRUE(db_run_step_table[[s]]$async)) mem$dconv_seq <- shiny::isolate(db_run_decon_state(session))$seq %||% 0L
    k <- mem$n_click
    session$onFlushed(function() {
      if (identical(mem$n_click, k) && identical(mem$phase, "clicked")) click(db_run_step_table[[s]]$button)
    }, once = TRUE)
  }
  advance <- function() {
    st <- shiny::isolate(state())
    if (!isTRUE(st$running)) return(invisible())
    mem$i <- mem$i + 1L
    if (mem$i > length(mem$steps)) return(finish())
    s <- mem$steps[mem$i]
    db_run_clear(sync, s)
    st$step <- s
    state(st)
    send()
  }
  # The step's result after its press: done -> the next; none -> stops (the deconvolution: waits for its job)
  check <- function(s) {
    d <- db_run_done(sync, s)
    if (is.na(d) || isTRUE(d)) return(step_done(s))
    if (isTRUE(db_run_step_table[[s]]$async)) {
      # (the job failed at once: refused inputs, no data)
      if (db_run_decon_failed(shiny::isolate(db_run_decon_state(session)), mem$dconv_seq)) return(fail(s))
      mem$phase <- "wait"
      # (a long deconvolution asks first in tab 6; the confirmation of Run all steps already showed its time)
      sec <- db_run_decon_sec(input, sync)
      if (s == "dconv" && exists("DECON_LONG_SEC") && is.finite(sec) && sec > DECON_LONG_SEC && !isTRUE(mem$dconv_asked)) {
        mem$dconv_asked <- TRUE
        session$onFlushed(function() if (identical(mem$phase, "wait")) click("deconvolution-decon_run_anyway"), once = TRUE)
      }
      return(invisible())
    }
    fail(s)
  }
  step_done <- function(s) {
    st <- shiny::isolate(state())
    st$done_steps <- c(st$done_steps, s)
    state(st)
    # Manual peak edits kept (5.7): replayed exactly on the new detection; when a row does not fit, the chain stops after
    # tab 4 with the editor open for review
    if (s == "detect" && !is.null(mem$log_held)) {
      lg <- mem$log_held
      mem$log_held <- NULL
      p <- pe()
      if (isTRUE(mem$keep) && is.function(p$replay)) {
        ok <- isTRUE(tryCatch(p$replay(lg), error = function(e) FALSE))
        if (!ok) return(finish(review = TRUE))
      }
    }
    advance()
  }

  # The answer to each press, after the tab's own observers (low priority)
  for (s0 in db_run_order) local({
    s <- s0
    shiny::observeEvent(input[[db_run_step_table[[s]]$button]], {
      st <- shiny::isolate(state())
      if (isTRUE(st$running) && identical(st$step, s) && identical(mem$phase, "clicked")) check(s)
    }, ignoreInit = TRUE, priority = -100)
  })
  # A step that finishes later (the deconvolution job)
  shiny::observe({
    st <- state()
    if (!isTRUE(st$running) || is.null(st$step) || !isTRUE(db_run_step_table[[st$step]]$async)) return()
    d <- db_run_done(sync, st$step)
    ds <- db_run_decon_state(session)
    if (identical(mem$phase, "wait") && isTRUE(d)) shiny::isolate(step_done(st$step))
    else if (identical(mem$phase, "wait") && db_run_decon_failed(ds, mem$dconv_seq)) shiny::isolate(fail(st$step))
  }, priority = -100)
  shiny::observeEvent(input[["deconvolution-cancel_deconvolution"]], {
    st <- shiny::isolate(state())
    if (isTRUE(st$running) && identical(st$step, "dconv")) fail("dconv")
  }, ignoreInit = TRUE, priority = -100)
  # A press that is not answered within 'timeout' seconds (a locked button), and the wait for an armed method's fields
  # (checked every second; a long step runs inside the flush its press starts, so it is answered before the next check)
  shiny::observe({
    if (!isTRUE(state()$running)) return()
    shiny::invalidateLater(1000)
    if (identical(mem$phase, "hold") && !db_run_fill_pending(session)) return(send())
    if (!identical(mem$phase, "clicked")) return()
    mem$ticks <- mem$ticks + 1L
    if (mem$ticks > timeout) fail(shiny::isolate(state())$step, "start")
  }, priority = -200)

  start <- function(steps, keep, on_done) {
    mem$steps <- steps
    mem$i <- 0L
    mem$keep <- isTRUE(keep)
    mem$on_done <- on_done
    mem$why <- NULL
    mem$dconv_asked <- FALSE
    mem$log_held <- NULL
    # (a detection in the chain: the tab-4 edits are taken now - none of them is offered by the re-detection dialog - and
    # replayed after the detection when kept)
    p <- pe()
    mem$pe_started <- FALSE
    if ("detect" %in% steps && is.function(p$run_start)) {
      mem$pe_started <- TRUE
      lg <- p$run_start()
      mem$log_held <- if (NROW(lg)) lg else NULL
    }
    state(list(running = TRUE, step = NULL, failed_step = NULL, done_steps = character(0), review = FALSE, stopped = FALSE))
    advance()
    invisible(TRUE)
  }

  # What a new run loses: exclusions, hand-picked pairs and edits go with a new detection
  losses <- function(steps) {
    if (!"detect" %in% steps) return(list(excl = integer(0), pairs = character(0), edits = 0L))
    list(excl = shiny::isolate(as.integer(sync$peak_detection$excluded_peaks)),
         pairs = db_run_hand_pairs(input, sync), edits = NROW(pe_held()))
  }
  confirm_ui <- function(steps, lost) {
    decon <- if ("dconv" %in% steps) {
      sec <- db_run_decon_sec(input, sync)
      est <- if (!is.finite(sec)) NULL else if (decon_minutes(sec) == 0) tr("Estimated time: under 1 min")
             else sprintf(tr("Estimated time: about %d min"), decon_minutes(sec))
      tags$p(class = "text-warning", icon("clock"), " ", tr("Deconvolution is one of the steps; it can take several minutes."), " ", est)
    }
    items <- list()
    if (length(lost$excl)) items <- c(items, list(tags$li(sprintf(tr("Peaks excluded by hand (Manual Peak Filtering): %s"), paste(sort(lost$excl), collapse = ", ")))))
    if (length(lost$pairs)) items <- c(items, list(tags$li(sprintf(tr("Peak pairs or peak lists chosen by hand in tab 8: %s"),
                                                                     paste(vapply(lost$pairs, tr, ""), collapse = ", ")))))
    modalDialog(
      title = tr("Run all steps"),
      tags$p(sprintf(tr("These steps are run again, in order: %s."), paste(vapply(steps, label, ""), collapse = ", "))),
      if (length(items)) tagList(tags$p(tr("Running the steps again loses:")), tags$ul(items)),
      if (lost$edits > 0) tagList(
        tags$p(sprintf(tr("Manual peak edits: %s"), lost$edits)),
        radioButtons("lcqc_run_all_edits", NULL, selected = "keep",
                     choiceNames = list(tr("Keep the edits: apply them again to the new peaks"), tr("Discard the edits")),
                     choiceValues = list("keep", "discard"))),
      decon,
      footer = tagList(modalButton(tr("Cancel")), actionButton("lcqc_run_all_go", tr("Continue"), class = "btn-primary")),
      easyClose = FALSE)
  }

  run_all <- function(from = NULL, keep_edits = NULL, confirm = TRUE, on_done = NULL, steps = NULL) {
    if (isTRUE(shiny::isolate(state())$running)) {
      note(tr("Run all steps is already running."), "warning")
      return(invisible(FALSE))
    }
    if (is.null(shiny::isolate(sync$infile$chromatogram))) {
      note(tr("No chromatogram data loaded. Please load a file first."), "warning")
      return(invisible(FALSE))
    }
    if (is.null(steps)) {
      link <- ud$lcqc_db_link
      armed <- if (shiny::is.reactivevalues(link)) tryCatch(shiny::isolate(link$armed$steps), error = function(e) NULL) else NULL
      steps <- db_run_plan(armed, mem$seen, from)
    } else {
      steps <- db_run_order[db_run_order %in% unique(c("baseline", "smooth", steps))]
      if (!is.null(from) && from %in% db_run_order) steps <- steps[match(steps, db_run_order) >= match(from, db_run_order)]
    }
    lost <- losses(steps)
    ask <- isTRUE(confirm) && (length(lost$excl) || length(lost$pairs) || lost$edits > 0 || "dconv" %in% steps)
    if (!ask) return(start(steps, if (is.null(keep_edits)) TRUE else keep_edits, on_done))
    mem$req <- list(steps = steps, keep = keep_edits, on_done = on_done, edits = lost$edits)
    ud$lcqc_run_all_modal <- "confirm"
    showModal(confirm_ui(steps, lost))
    invisible(TRUE)
  }
  ud$lcqc_run_all_steps <- run_all

  shiny::observeEvent(input$lcqc_run_all_go, {
    rq <- mem$req
    mem$req <- NULL
    removeModal()
    ud$lcqc_run_all_modal <- NULL
    if (is.null(rq)) return()
    keep <- if (rq$edits > 0) !identical(input$lcqc_run_all_edits, "discard") else if (is.null(rq$keep)) TRUE else rq$keep
    start(rq$steps, keep, rq$on_done)
  })
  shiny::observeEvent(input$lcqc_run_all_btn, run_all())
  shiny::observeEvent(input$lcqc_run_all_stop, finish(stopped = TRUE))

  output$lcqc_run_all <- shiny::renderUI({
    input$selected_language
    st <- state()
    if (isTRUE(st$running)) {
      n <- length(shiny::isolate(mem$steps))
      k <- length(st$done_steps) + 1L
      return(tags$span(class = "lcqc-run-all", style = "margin-left: 12px;",
                       icon("spinner", class = "fa-spin"), " ",
                       sprintf(tr("Running: %s (%s of %s)"), if (is.null(st$step)) "" else label(st$step), k, n), " ",
                       actionButton("lcqc_run_all_stop", tr("Stop"), icon = icon("stop"), class = "btn-xs btn-warning")))
    }
    b <- actionButton("lcqc_run_all_btn", tr("Run all steps"), icon = icon("forward"), class = "btn-xs btn-default",
                      title = tr("Runs the steps of tabs 2-8 again, in order, with the current settings"),
                      style = "margin-left: 12px;")
    if (is.null(sync$infile$chromatogram)) b <- shiny::tagAppendAttributes(b, disabled = "disabled")
    b
  })
  invisible(run_all)
}
