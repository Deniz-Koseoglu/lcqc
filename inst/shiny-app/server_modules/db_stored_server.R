# server_modules/db_stored_server.R
#
# Batch-made analyses (format 2; design/phase3_certificates_spec.md 3.4, 4.3 Open, 6.2 Analyses; build plan WP5 unit
# U-F2). A shared module (LCQC_DB_SHARED, contract C5) that registers two actions (contract C1) in
# session$userData$lcqc_db_actions:
#   open_stored(analysis_id = NULL, file = NULL, name = NULL, origin = NULL)
#       the stored-results page (a dialog): header, automatic verdict, flags, the chromatogram of the bundle's trace,
#       named peaks, specification results and the run log, all read from the file; nothing is computed again. From
#       the database (analysis_id: the archived file is fetched first), the batch review (file) or Save/load (file,
#       routed here by utils/session_state.R). A file of the app (format 1) is opened as usual instead. Opened from the
#       batch wizard, the dialog has "Back to the batch" (job_show("batch_run") shows the wizard again).
#   open_in_workbench(analysis_id = NULL, file = NULL, batch = NULL, origin = NULL)
#       replays the file in the workbench (utils/session_state.R, session$userData$lcqc_open_workbench): after a
#       confirmation when an analysis is open, the raw file, its settings, per-run values and method, then Run all
#       steps and the results digest compared with the saved one (link$replay). 'batch' = list(workdir, seq, uid): the
#       batch row it came from (not kept: the package finds a row processed by hand by its raw file).
# Test hooks: session$userData$lcqc_f2_stored (list(file, name, analysis_id, origin, batch, data)) and the dialog name
# "stored" in session$userData$lcqc_db_modal.

db_stored_server <- function(id, i18n = NULL, sync = NULL, config = NULL, main_input = NULL, main_session = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    ud <- session$userData
    root <- if (!is.null(main_session)) main_session else session$rootScope()
    tr <- db_tr(session)
    st <- new.env(parent = emptyenv())
    shown <- reactiveVal(0L)
    alert <- function(text, type = "error") db_alert(session, tr("Stored results"), text, type)

    # the archived file of a saved analysis, fetched in the I/O process: on_done(path, name, origin)
    fetch <- function(analysis_id, on_done) {
      db <- isolate(ud$lcqc_db())
      if (is.null(db)) {
        alert(tr("No database is open."), "warning")
        return(invisible(FALSE))
      }
      a <- db_call(function(d, id) {
        r <- lcqc::lcqc_db_get(d, "analysis", id = id)
        s <- if (!is.na(r$column_id)) lcqc::lcqc_db_get(d, "column", id = r$column_id)$serial else NA_character_
        list(row = r, serial = s, digest = lcqc::lcqc_db_analysis_digest(d, id))
      }, analysis_id, alert = TRUE, session = session)
      if (is.null(a)) return(invisible(FALSE))
      r <- a$row
      a_number <- sprintf("A-%06d", as.integer(r$analysis_id))
      origin <- list(analysis_id = as.numeric(r$analysis_id), uid = r$uid, a_number = a_number, sha256 = r$file_sha256,
                     settings_sha256 = a$digest$settings_sha256, results_digest = a$digest$results_digest,
                     serial = a$serial, saved_at = r$saved_at)
      io_fun <- ud$lcqc_db_io_fun %||% db_io_job
      dest <- tempfile(pattern = "lcqc_db_f2_", fileext = ".lcqc")
      io_fun(function(db, sha, dest) lcqc::lcqc_archive_get(db, sha, dest), args = list(db = db, sha = r$file_sha256, dest = dest),
             timeout = getOption("lcqc.db_io_get_s", 30), label = "archive copy", session = session,
             on_done = function(path) {
               reg <- tryCatch(lcqc::lcqc_analysis_file_read(path)$header$registry, error = function(e) NULL)
               origin$file_serial <- reg$serial
               on_done(path, paste0(a_number, ".lcqc"), origin)
             },
             on_timeout = function(cnd) db_handle_condition(cnd, session, alert = TRUE, state_change = FALSE),
             on_error = function(cnd) db_handle_condition(cnd, session, alert = TRUE, state_change = FALSE))
      invisible(TRUE)
    }

    show <- function(path, name, analysis_id = NULL, origin = NULL, from_wizard = FALSE) {
      a <- tryCatch(lcqc::lcqc_analysis_file_read(path), error = function(e) e)
      if (inherits(a, "error")) {
        alert(paste(tr("Failed to open the analysis:"), tr(conditionMessage(a))))
        return(invisible(FALSE))
      }
      if (!db_f2_is_engine(a)) {
        # an analysis of the app (format 1): the usual Open
        opener <- ud$lcqc_open_analysis
        if (is.function(opener)) return(invisible(opener(path, name, origin = origin)))
        return(invisible(FALSE))
      }
      keep <- tempfile(pattern = "lcqc_f2_", fileext = ".lcqc")
      file.copy(path, keep, overwrite = TRUE)
      if (!is.null(st$file) && !identical(st$file, keep)) unlink(st$file)
      lang <- db_lang(session)
      d <- db_f2_view_data(a, lang)
      bt <- a$header$batch
      st$file <- keep
      st$name <- name
      aid <- analysis_id %||% origin$analysis_id
      st$analysis_id <- if (is.null(aid)) NULL else as.numeric(aid)
      st$origin <- origin
      st$back <- isTRUE(from_wizard)
      # (opened from the batch review: the row of the batch is remembered by Open in workbench)
      st$batch <- if (isTRUE(from_wizard) && is.null(origin) && is.list(bt)) list(workdir = dirname(path), seq = bt$seq, uid = bt$uid)
      st$data <- d
      ud$lcqc_f2_stored <- list(file = keep, name = name, analysis_id = st$analysis_id, origin = origin, batch = st$batch,
                                data = d)
      shown(isolate(shown()) + 1L)
      title <- paste0(tr("Stored results"), ": ", if (!is.null(origin$a_number)) origin$a_number else name)
      db_modal(session, tags$div(class = "lcqc-f2", modalDialog(
        title = title, size = "l", easyClose = TRUE,
        db_f2_view_ui(d, tr, lang, ns),
        footer = tagList(
          if (st$back) actionButton(ns("back"), tr("Back to the batch"), icon = icon("arrow-left")),
          actionButton(ns("wb"), tr("Open in workbench"), icon = icon("play"), class = "btn-primary"),
          actionButton(ns("close"), tr("Close")))
      )), "stored")
      invisible(TRUE)
    }

    output$plot <- plotly::renderPlotly({
      shown()
      d <- st$data
      if (is.null(d)) return(NULL)
      db_f2_plot(d, tr)
    })

    open_stored <- function(analysis_id = NULL, file = NULL, name = NULL, origin = NULL, ...) {
      from_wizard <- identical(ud$lcqc_db_modal, "batch_wizard")
      if (!is.null(file)) return(invisible(show(file, name %||% basename(file), analysis_id, origin, from_wizard)))
      if (is.null(analysis_id)) return(invisible(FALSE))
      fetch(analysis_id, function(path, nm, o) {
        show(path, nm, analysis_id, o, from_wizard)
        unlink(path)
      })
    }

    open_in_workbench <- function(analysis_id = NULL, file = NULL, batch = NULL, origin = NULL, ...) {
      go <- function(path, name, o) {
        wb <- ud$lcqc_open_workbench
        if (!is.function(wb)) {
          alert(tr("This action is not available yet."), "warning")
          return(invisible(FALSE))
        }
        wb(path, name, origin = o, batch = batch)
      }
      start <- function() {
        if (!is.null(file)) return(invisible(go(file, basename(file), origin)))
        fetch(analysis_id, go)
      }
      if (is.null(file) && is.null(analysis_id)) return(invisible(FALSE))
      if (identical(ud$lcqc_db_modal, "stored")) db_modal_close(session)
      sy <- sync %||% ud$lcqc_sync
      loaded <- !is.null(sy) && (isTRUE(isolate(sy$infile$completed)) || !is.null(isolate(sy$infile$chromatogram)))
      if (!loaded) return(start())
      text <- tr("Opening this analysis replaces the analysis open now.")
      hook <- ud$lcqc_db_confirm_hook
      if (is.function(hook)) {
        if (isTRUE(hook(text))) start()
        return(invisible(NA))
      }
      label <- if (!is.null(origin$a_number)) origin$a_number else if (!is.null(file)) basename(file) else
        sprintf("A-%06d", as.integer(analysis_id))
      shinyalert::shinyalert(sprintf(tr("Open %s?"), label), text, type = "warning", showCancelButton = TRUE,
                             confirmButtonText = tr("Open in workbench"), cancelButtonText = tr("Cancel"), session = root,
                             callbackR = function(ok) if (isTRUE(ok)) start())
      invisible(NA)
    }

    acts <- ud$lcqc_db_actions
    acts$open_stored <- open_stored
    acts$open_in_workbench <- open_in_workbench
    ud$lcqc_db_actions <- acts

    observeEvent(input$wb, {
      # (the file shown; a saved analysis keeps its origin, so the workbench links it as Open from the database does)
      open_in_workbench(file = st$file, batch = st$batch, origin = st$origin)
    })
    observeEvent(input$close, db_modal_close(session))
    observeEvent(input$back, {
      db_modal_close(session)
      js <- ud$lcqc_db_actions$job_show
      if (is.function(js)) js("batch_run")
    })
    session$onSessionEnded(function() if (!is.null(st$file)) unlink(st$file))
    invisible(NULL)
  })
}
