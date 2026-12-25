# inst/shiny-app/utils/session_state.R
#
# Complete analyses (*.lcqc files): the whole state of the app, saved so that an
# analysis can be opened again later exactly as it was left, without the
# chromatogram files and without running any step again.
#
# An analysis file holds
#   * the chromatogram file(s) themselves (their bytes, name and MD5), so the
#     analysis is complete on its own and its raw data travel with it;
#   * the method (the same settings a method file holds), so that the settings
#     of an analysis can also be loaded alone, module by module;
#   * the value of every input of the app;
#   * the results of every step (the shared 'sync' values and the results each
#     tab keeps for itself), registered by the tabs with lcqc_state_register();
#   * who saved it, when, and with which LCQC and R version.
# It is an R serialization (readRDS): list(header, payload, md5), where payload
# is the serialized content and md5 its checksum, checked before it is opened.
#
# Opening an analysis replaces the analysis open in the app. When the app
# already holds data, the page is reloaded first (a new, empty session), so no
# result of the earlier analysis can survive into the restored one; the file
# waits on the server under a one-time token until the new session asks for it.
#
# The restore runs in stages, each one after the page has settled (the browser
# has applied the updates of the stage before and the server is idle; see
# 'lcqc_restore_ping' in www/js/lcqc-core.js):
#   1. the chromatogram files are given to the Data Import tab (as a new file);
#   2.-3. every input is set (twice: reading a file and other steps fill some
#      inputs themselves, so the second pass puts the saved values back);
#   4. the chromatogram the Data Import tab now passes on is compared with the
#      saved one; when they are identical, the results of all steps are put
#      back. Observers that clear results when the data they were made from
#      change do nothing while this runs (lcqc_restoring());
#   5. every input is set once more (some were refilled by stage 4), then the
#      saved tab is shown.

LCQC_ANALYSIS_FORMAT <- "lcqc-analysis"
LCQC_ANALYSIS_FORMAT_VERSION <- 1L

# Analyses waiting for the reloaded page (token -> path of a copy of the file).
# Kept in the R process, which outlives the browser session that was reloaded.
.lcqc_pending_analyses <- new.env(parent = emptyenv())

# ---- registry of the results kept by the tabs ------------------------------

# Registers a piece of state under 'key' (unique in the app, e.g.
# "peak_detect.excluded"): get() returns it (called with no reactive context
# needed), set(value) puts it back.
lcqc_state_register <- function(key, get, set, session = shiny::getDefaultReactiveDomain()) {
  ud <- session$userData
  if (is.null(ud$lcqc_state)) ud$lcqc_state <- new.env(parent = emptyenv())
  assign(key, list(get = get, set = set), envir = ud$lcqc_state)
  invisible(NULL)
}

# Registers reactiveVals (a named list of them) under one key.
lcqc_state_vals <- function(key, vals, session = shiny::getDefaultReactiveDomain()) {
  lcqc_state_register(key, session = session,
    get = function() lapply(vals, function(v) shiny::isolate(v())),
    set = function(st) for (n in intersect(names(st), names(vals))) vals[[n]](st[[n]]))
}

# Registers a reactiveValues object under one key.
lcqc_state_rv <- function(key, rv, session = shiny::getDefaultReactiveDomain()) {
  lcqc_state_register(key, session = session,
    get = function() shiny::isolate(shiny::reactiveValuesToList(rv, all.names = TRUE)),
    set = function(st) for (n in names(st)) rv[[n]] <- st[[n]])
}

# For a result made by an eventReactive (a button click): lets a restored value
# take the place of a calculation. Use as
#   er_rst <- lcqc_event_restore("baseline.data", function() input$calculate_baseline)
#   x <- eventReactive(er_rst$event(), { if (er_rst$hit()) return(er_rst$value()); ...calculation... })
#   er_rst$register(x)
# event() is the button's value as before until a value is restored, so the
# eventReactive behaves exactly as it did; a restore makes it fire once more
# and return the restored value. A later click calculates again.
lcqc_event_restore <- function(key, trigger, session = shiny::getDefaultReactiveDomain()) {
  rst <- shiny::reactiveVal(NULL)
  n <- 0L
  list(
    event = function() {
      t <- trigger()
      r <- rst()
      if (is.null(r)) t else list(t, r$n)
    },
    hit = function() {
      r <- shiny::isolate(rst())
      !is.null(r) && identical(shiny::isolate(trigger()), r$trigger)
    },
    value = function() shiny::isolate(rst())$value,
    register = function(er) lcqc_state_register(key, session = session,
      get = function() tryCatch(shiny::isolate(er()), error = function(e) NULL),
      set = function(v) {
        n <<- n + 1L
        rst(list(value = v, trigger = shiny::isolate(trigger()), n = n))
      })
  )
}

# TRUE while an analysis is being restored: observers that clear the results
# of a step when the data it was made from change must then do nothing.
lcqc_restoring <- function(session = shiny::getDefaultReactiveDomain()) {
  !is.null(session) && isTRUE(session$userData$lcqc_restoring)
}

# A check of the restored results that runs once the restore has finished
# (lcqc_restoring() is FALSE again) and the results of every step were put
# back: fun() returns a notice to add to the message of the restore, or NULL.
# Used by tab 4 for the manual peak edits (design/peak_editor_spec.md 3.4).
lcqc_after_restore <- function(key, fun, session = shiny::getDefaultReactiveDomain()) {
  ud <- session$userData
  if (is.null(ud$lcqc_after_restore)) ud$lcqc_after_restore <- new.env(parent = emptyenv())
  assign(key, fun, envir = ud$lcqc_after_restore)
  invisible(NULL)
}

# Runs the checks of lcqc_after_restore(); returns their notices.
lcqc_after_restore_run <- function(session = shiny::getDefaultReactiveDomain()) {
  reg <- session$userData$lcqc_after_restore
  if (!is.environment(reg)) return(character(0))
  out <- character(0)
  for (key in sort(ls(reg))) {
    r <- tryCatch(reg[[key]](), error = function(e) { message("LCQC: the check '", key, "' of the restored analysis failed: ", conditionMessage(e)); NULL })
    if (is.character(r) && length(r)) out <- c(out, r[nzchar(r)])
  }
  out
}

# ---- inputs ------------------------------------------------------------------

# Inputs that are not saved: buttons (click counters), file uploads, the
# language, the dialogs (settings, export, peak picker), the Database tab and
# the other database controls (ids starting with 'db-' or 'db_': they belong to
# the database, not to an analysis), the peak editor of tab 4 (module 'lcqc_pe':
# its edits are kept in the detection result, never as inputs) and the inputs
# that tables and plots report about themselves.
lcqc_input_saved <- function(id, v) {
  if (is.null(v) || !is.atomic(v) || is.data.frame(v)) return(FALSE)
  if (inherits(v, "shinyActionButtonValue")) return(FALSE)
  !grepl(paste0("^\\.|^selected_language$|^settings-|^export-|^lcqc_|(^|-)lcqc_pe-|^db[-_]|picker|plotly_|",
                "_rows_(selected|current|all)$|_columns_selected$|_cells?_(clicked|selected|info)$|",
                "_search(_columns)?$|_state$"), id)
}

lcqc_input_snapshot <- function(input) {
  vals <- shiny::isolate(shiny::reactiveValuesToList(input, all.names = TRUE))
  vals[vapply(names(vals), function(n) lcqc_input_saved(n, vals[[n]]), logical(1))]
}

# Sets the inputs to the saved values (every standard Shiny input takes
# 'value'; a value the input already has changes nothing). The main tab is set
# at the end of the restore, when the tabs are open.
lcqc_input_restore <- function(session, vals) {
  for (id in setdiff(names(vals), "main_tabs")) {
    v <- vals[[id]]
    if (is.numeric(v) && length(v) == 1 && is.na(v)) v <- NA   # a blank number box
    session$sendInputMessage(id, list(value = v))
  }
}

# The ids whose value differs from the saved one (for the log).
lcqc_input_mismatches <- function(input, vals) {
  now <- shiny::isolate(shiny::reactiveValuesToList(input, all.names = TRUE))
  ids <- setdiff(names(vals), "main_tabs")
  ids[!vapply(ids, function(id) {
    a <- now[[id]]; b <- vals[[id]]
    isTRUE(all.equal(a, b, check.attributes = FALSE)) ||
      (length(a) == 0 && length(b) == 0) ||
      (is.null(a) && length(b) == 1 && is.na(b))
  }, logical(1))]
}

# ---- the chromatogram files ---------------------------------------------------

# A file of the Data Import tab (a fileInput-shaped list) as kept in an
# analysis: its name, type, how it was chosen ('src': upload or example), its
# bytes and their MD5. NULL when there is none or it can no longer be read.
lcqc_file_entry <- function(f, src) {
  if (is.null(f) || is.null(f$datapath) || !file.exists(f$datapath)) return(NULL)
  size <- file.size(f$datapath)
  list(name = as.character(f$name), type = as.character(f$type %||% ""), src = src,
       bytes = readBin(f$datapath, what = "raw", n = size),
       md5 = unname(tools::md5sum(f$datapath)))
}

# Writes a saved file to a temporary file and returns the fileInput-shaped list
# the Data Import tab reads.
lcqc_file_staged <- function(entry) {
  ext <- tools::file_ext(entry$name)
  tmp <- tempfile(pattern = "lcqc_analysis_", fileext = if (nzchar(ext)) paste0(".", ext) else "")
  writeBin(entry$bytes, tmp)
  list(name = entry$name, size = length(entry$bytes), type = entry$type, datapath = tmp)
}

# ---- the file ----------------------------------------------------------------

# The whole state of the app: list(header, content). 'settings' is the method
# (get_current_settings()). With a database (Phase 2): 'registry' (what the
# file says about its column, design/phase2_database_spec.md 2.6) goes into
# header$registry and 'results_bundle' (2.5) into content$results_bundle; both
# are left out when NULL (the file is then as before).
lcqc_analysis_snapshot <- function(session, input, sync, settings, registry = NULL, results_bundle = NULL) {
  reg <- session$userData$lcqc_state
  state <- list()
  if (is.environment(reg)) for (key in sort(ls(reg))) state[[key]] <- reg[[key]]$get()
  sync_vals <- shiny::isolate(lapply(stats::setNames(nm = names(sync)), function(s) {
    rv <- sync[[s]]
    if (shiny::is.reactivevalues(rv)) shiny::reactiveValuesToList(rv, all.names = TRUE) else rv
  }))
  files <- state[["infile.files"]]
  header <- list(
    format = LCQC_ANALYSIS_FORMAT,
    format_version = LCQC_ANALYSIS_FORMAT_VERSION,
    lcqc_version = as.character(utils::packageVersion("lcqc")),
    r_version = R.version.string,
    saved_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
    saved_by = Sys.info()[["user"]],
    computer = Sys.info()[["nodename"]],
    files = Filter(Negate(is.null), lapply(files, function(f) if (!is.null(f)) list(name = f$name, md5 = f$md5))),
    steps_done = names(Filter(isTRUE, lapply(sync_vals, function(s) s$completed)))
  )
  if (!is.null(registry)) header$registry <- registry
  content <- list(settings = settings, inputs = lcqc_input_snapshot(input),
                  state = state, sync = sync_vals,
                  # (the Database tab is not part of an analysis)
                  main_tab = if (!identical(shiny::isolate(input$main_tabs), "db")) shiny::isolate(input$main_tabs))
  if (!is.null(results_bundle)) content$results_bundle <- results_bundle
  list(header = header, content = content)
}

# The file format itself (serialization, checksum, format checks) is in the
# package: lcqc::lcqc_analysis_file_write() / lcqc_analysis_file_read() (the
# same bytes as before). The app adds its upgrades of older files on reading.
lcqc_analysis_write <- function(snapshot, file) {
  lcqc::lcqc_analysis_file_write(snapshot, file)
}

# Reads an analysis file: list(header, content). Stops with a message for a
# file that is not an LCQC analysis, is damaged, or comes from a later format.
# An analysis made by a batch (the headless engine, format 2: content$kind
# "engine") holds no state of the app to restore: it is refused with a message
# unless 'engine' is TRUE, when it is returned as read (no upgrade: its
# settings are the settings as the batch was given them, which are upgraded as
# a method file when loaded). Open shows it on the stored-results page and
# Open in workbench replays it (Phase 3 WP5, design/phase3_certificates_spec.md
# 3.4; utils/db_replay.R, server_modules/db_stored_server.R).
lcqc_analysis_read <- function(file, engine = FALSE) {
  a <- lcqc::lcqc_analysis_file_read(file)
  if (identical(a$content$kind, "engine")) {
    if (isTRUE(engine)) return(a)
    stop("This analysis was made by a batch. It cannot be opened in the app yet.", call. = FALSE)
  }
  lcqc_pdet_mode_fill(lcqc_analysis_upgrade(a))
}

# An analysis saved before the detection mode existed (Manual settings, or a
# target number of peaks) has no input for it: the defaults are added, Manual
# settings and a target of 5 peaks ranked by area (as for method files), so that
# the restore always sets the mode and an earlier choice in the open session
# does not stay. Whatever the version of the file; saved values are kept.
lcqc_pdet_mode_fill <- function(a) {
  inp <- a$content$inputs
  if (!is.list(inp)) return(a)
  if (is.null(inp[["peak_detect-pdet_mode"]])) inp[["peak_detect-pdet_mode"]] <- "manual"
  if (is.null(inp[["peak_detect-target_npeaks"]])) inp[["peak_detect-target_npeaks"]] <- 5
  if (is.null(inp[["peak_detect-target_by"]])) inp[["peak_detect-target_by"]] <- "area"
  a$content$inputs <- inp
  a
}

# An analysis saved before LCQC 1.2.0, where the plate number 'USP' was the
# tangent method (now 'TAN') and 'EP' the half-height one (now 'USP'): its
# settings and inputs are renamed accordingly (as plate_keys_fix() does for
# method files), and its results are not restored ('results_outdated'), since
# they were calculated with the earlier meanings.
lcqc_analysis_upgrade <- function(a) {
  current <- tryCatch(isTRUE(numeric_version(as.character(a$header$lcqc_version)[1]) >= "1.2.0"), error = function(e) FALSE)
  if (current) return(a)
  a$header$results_outdated <- TRUE
  inp <- a$content$inputs
  m <- inp[["performance-tplate_method"]]
  if (length(m)) inp[["performance-tplate_method"]] <- unique(ifelse(m == "USP", "TAN", ifelse(m == "EP", "USP", m)))
  old <- inp[c("rep-metric_USP", "rep-spec_USP", "rep-metric_EP", "rep-spec_EP")]
  inp[c("rep-metric_USP", "rep-spec_USP", "rep-metric_EP", "rep-spec_EP")] <- NULL
  inp[["rep-metric_TAN"]] <- old[["rep-metric_USP"]]
  inp[["rep-spec_TAN"]] <- old[["rep-spec_USP"]]
  inp[["rep-metric_USP"]] <- old[["rep-metric_EP"]]
  inp[["rep-spec_USP"]] <- old[["rep-spec_EP"]]
  a$content$inputs <- inp
  if (is.list(a$content$settings)) {
    a$content$settings <- plate_keys_fix(a$content$settings)
    attr(a$content$settings, "plates_changed") <- NULL
    a$content$settings$lcqc_version <- "1.2.0"  # (renamed: not to be renamed again when loaded)
  }
  a
}

# TRUE when 'file' is an analysis file (by its content, not its name).
lcqc_is_analysis_file <- function(file) {
  obj <- tryCatch(suppressWarnings(readRDS(file)), error = function(e) NULL)
  is.list(obj) && identical(obj$header$format, LCQC_ANALYSIS_FORMAT)
}

# ---- restoring -----------------------------------------------------------------

# The server part: saving is done by the settings dialog (lcqc_analysis_snapshot()
# and lcqc_analysis_write()); this opens analyses. Returns a function
# open(path, name, origin = NULL) that opens the analysis in the file 'path'
# (the dialog's upload): restored here when the app holds no data yet,
# otherwise after the page is reloaded. 'origin' (an analysis opened from the
# database, design/phase2_database_spec.md 4.6): list(analysis_id, uid,
# a_number, sha256, settings_sha256, results_digest, serial, saved_at,
# history_filters, ...); it travels with the pending token through the reload,
# links the restored analysis to its column (utils/db_link.R) and gives the
# history page its filters back.
#
# A batch-made analysis (format 2) is not restored: open() shows it on the
# stored-results page (session$userData$lcqc_db_actions$open_stored). Open in
# workbench is session$userData$lcqc_open_workbench(path, name, origin = NULL,
# batch = NULL), set here (design/phase3_certificates_spec.md 3.4): the same
# clean-session reload when data are loaded, then in stages after the page has
# settled:
#   1. the file's settings (lcqc_apply_method(), the data source the raw file
#      needs), then
#   2. the raw file to the Data Import tab and its blank to tab 4, then
#   3. the per-run values (column, test conditions, serial) into the inputs and
#      the method armed (the database's version with the file's version uid,
#      else link$armed from the file's own method), then
#   4. Run all steps (the file's steps; its confirmation shows the time when
#      deconvolution is a step), and the results digest compared with the saved
#      one: link$replay = list(a_number, same, saved_with). 'batch' (list(workdir,
#      seq, uid), a row of the batch review) is not kept: the package finds a
#      row processed by hand by its raw file (lcqc_db_batch_hand_rows()).
# Test hooks: session$userData$lcqc_restore_job (the stages: $stage, $mode) and
# session$userData$lcqc_f2_replay (list(same, digest, saved_digest, steps)).
lcqc_analysis_server <- function(input, session, sync, i18n) {
  tr <- function(x) as.character(i18n$t(x))
  job <- new.env(parent = emptyenv())   # the restore under way: analysis, stage
  session$userData$lcqc_restore_job <- job

  ping <- function(stage) {
    job$stage <- stage
    session$sendCustomMessage("lcqc_restore_ping", list(stage = stage))
  }

  # 'checks': run the checks of the restored results (lcqc_after_restore()); a notice of theirs is added to the message
  finish <- function(ok, msg, checks = FALSE) {
    session$userData$lcqc_restoring <- FALSE
    job$analysis <- NULL
    job$stage <- NULL
    notes <- if (checks) lcqc_after_restore_run(session) else character(0)
    if (length(notes)) { msg <- paste(c(msg, notes), collapse = " "); ok <- FALSE }
    shiny::removeModal()
    session$sendCustomMessage("lcqc_restore_done", list())
    shinyalert::shinyalert(if (ok) tr("Success!") else tr("Warning"), msg, type = if (ok) "success" else "warning")
  }

  # The analysis opened from the database: handed to the link before the files are
  # given to the Data Import tab (the new file then links the column the database
  # names), and the history page's filters are restored.
  set_origin <- function(origin) {
    job$origin <- origin
    ud <- session$userData
    if (is.null(origin)) return(invisible(NULL))
    if (is.environment(ud) && shiny::is.reactivevalues(ud$lcqc_db_link)) ud$lcqc_db_link$origin_pending <- origin
    if (is.environment(ud) && is.function(ud$lcqc_db_history_restore) && !is.null(origin$history_filters)) {
      ud$lcqc_db_history_restore(origin$history_filters)
    }
    invisible(NULL)
  }

  start <- function(a, name, origin = NULL) {
    job$analysis <- a
    job$name <- name
    job$mode <- NULL
    set_origin(origin)
    shiny::showModal(shiny::modalDialog(
      title = tr("Opening the analysis"),
      shiny::tags$p(shiny::icon("spinner", class = "fa-spin"), " ",
                    tr("The chromatogram, the settings and the results are being restored...")),
      footer = NULL, easyClose = FALSE))
    st <- a$content$state
    # 1. the chromatogram files
    f <- session$userData$lcqc_state[["infile.files"]]
    if (!is.null(f) && !is.null(st[["infile.files"]])) f$set(st[["infile.files"]])
    ping(1L)
  }

  open <- function(path, name, origin = NULL) {
    a <- tryCatch(lcqc_analysis_read(path, engine = TRUE), error = function(e) e)
    if (inherits(a, "error")) {
      shinyalert::shinyalert(tr("Error"), paste(tr("Failed to open the analysis:"), tr(conditionMessage(a))), type = "error")
      return(invisible(FALSE))
    }
    # a batch-made analysis: the stored-results page (nothing replaced, nothing computed)
    if (identical(a$content$kind, "engine")) {
      shiny::removeModal()
      act <- session$userData$lcqc_db_actions$open_stored
      if (is.function(act)) return(invisible(act(file = path, name = name, origin = origin)))
      wb_alert(tr("Error"), tr("This analysis was made by a batch. It cannot be opened in the app yet."), "error")
      return(invisible(FALSE))
    }
    # (a file saved to the database and opened from elsewhere: warns when the
    # database now links its analysis to another column, utils/db_link.R)
    reg_check <- session$userData$lcqc_db_registry_check
    if (is.null(origin) && is.function(reg_check)) tryCatch(reg_check(a$header$registry), error = function(e) NULL)
    if (isTRUE(shiny::isolate(sync$infile$completed)) || !is.null(shiny::isolate(sync$infile$chromatogram))) {
      # Data are loaded: reload the page and restore in the new, empty session
      token <- paste(sample(c(letters, 0:9), 24, replace = TRUE), collapse = "")
      keep <- tempfile(pattern = "lcqc_pending_", fileext = ".lcqc")
      file.copy(path, keep, overwrite = TRUE)
      assign(token, list(path = keep, name = name, origin = origin), envir = .lcqc_pending_analyses)
      shiny::removeModal()
      session$sendCustomMessage("lcqc_open_restore", list(token = token))
    } else {
      shiny::removeModal()
      start(a, name, origin)
    }
    invisible(TRUE)
  }

  # A page reloaded to open an analysis (see open())
  shiny::observeEvent(session$clientData$url_search, once = TRUE, handlerExpr = {
    q <- shiny::parseQueryString(session$clientData$url_search %||% "")
    token <- q$lcqc_restore
    if (is.null(token) || !exists(token, envir = .lcqc_pending_analyses, inherits = FALSE)) return()
    p <- get(token, envir = .lcqc_pending_analyses)
    rm(list = token, envir = .lcqc_pending_analyses)
    wb <- identical(p$mode, "workbench")
    a <- tryCatch(lcqc_analysis_read(p$path, engine = wb), error = function(e) e)
    unlink(p$path)
    if (inherits(a, "error")) {
      session$sendCustomMessage("lcqc_restore_done", list())
      shinyalert::shinyalert(tr("Error"), paste(tr("Failed to open the analysis:"), tr(conditionMessage(a))), type = "error")
      return()
    }
    if (wb) wb_start(a, p$name, p$origin, p$batch) else start(a, p$name, p$origin)
  })

  # ---- Open in workbench (format 2) ----
  wb_alert <- function(title, text, type) {
    hook <- session$userData$lcqc_db_alert_hook
    if (is.function(hook)) return(invisible(hook(title, text, type)))
    shinyalert::shinyalert(title, text, type = type)
  }
  wb_link <- function() if (exists("db_link_init", mode = "function")) db_link_init(session) else NULL

  workbench <- function(path, name, origin = NULL, batch = NULL) {
    a <- tryCatch(lcqc_analysis_read(path, engine = TRUE), error = function(e) e)
    if (inherits(a, "error")) {
      wb_alert(tr("Error"), paste(tr("Failed to open the analysis:"), tr(conditionMessage(a))), "error")
      return(invisible(FALSE))
    }
    # (an analysis of the app is opened as it was saved)
    if (!identical(a$content$kind, "engine")) return(open(path, name, origin))
    if (isTRUE(shiny::isolate(sync$infile$completed)) || !is.null(shiny::isolate(sync$infile$chromatogram))) {
      token <- paste(sample(c(letters, 0:9), 24, replace = TRUE), collapse = "")
      keep <- tempfile(pattern = "lcqc_pending_", fileext = ".lcqc")
      file.copy(path, keep, overwrite = TRUE)
      assign(token, list(path = keep, name = name, origin = origin, batch = batch, mode = "workbench"),
             envir = .lcqc_pending_analyses)
      shiny::removeModal()
      session$sendCustomMessage("lcqc_open_restore", list(token = token))
    } else {
      shiny::removeModal()
      wb_start(a, name, origin, batch)
    }
    invisible(TRUE)
  }
  session$userData$lcqc_open_workbench <- workbench

  wb_start <- function(a, name, origin = NULL, batch = NULL) {
    job$analysis <- a
    job$name <- name
    job$mode <- "workbench"
    job$batch <- batch
    set_origin(origin)
    shiny::showModal(shiny::modalDialog(
      title = tr("Opening the analysis in the workbench"),
      shiny::tags$p(shiny::icon("spinner", class = "fa-spin"), " ",
                    tr("The chromatogram, the settings and the method of the analysis are being loaded; then every step is run again.")),
      footer = NULL, easyClose = FALSE))
    # 1. the settings (as a method file: every module, the per-run fields too)
    lcqc_apply_method(db_f2_settings(a), tools::file_path_sans_ext(basename(name %||% "analysis")), session = session,
                      i18n = i18n, sync = sync, modules = names(get_module_names()), skip_per_run = FALSE, legacy = TRUE,
                      notify = FALSE, origin = "file")
    ping(1L)
  }

  wb_stage <- function(stage) {
    a <- job$analysis
    ud <- session$userData
    if (stage == 1L) {
      # 2. the raw file (a new file of the Data Import tab) and the blank injection of tab 4
      fs <- db_f2_files_state(a)
      reg <- ud$lcqc_state
      f <- if (is.environment(reg)) reg[["infile.files"]]
      if (!is.null(f) && !is.null(fs$files)) f$set(fs$files)
      b <- if (is.environment(reg)) reg[["peak_detect.blank"]]
      if (!is.null(b) && !is.null(fs$blank)) b$set(fs$blank)
      job$blank_data <- fs$blank_data
      ping(2L)
    } else if (stage == 2L) {
      # 3. the per-run values, then the method armed
      pr <- db_f2_per_run_inputs(a)
      for (id in names(pr$num)) shiny::updateNumericInput(session, id, value = pr$num[[id]])
      for (id in names(pr$text)) shiny::updateTextAreaInput(session, id, value = pr$text[[id]])
      m <- a$content$method
      if (is.list(m) && is.data.frame(m$peaks) && nrow(m$peaks)) {
        vid <- db_f2_version_id(session, m$version_uid)
        armed <- FALSE
        act <- ud$lcqc_db_actions$arm_version
        if (!is.null(vid) && is.function(act)) armed <- isTRUE(tryCatch(act(vid, fill = TRUE), error = function(e) FALSE))
        link <- wb_link()
        if (!armed && !is.null(link)) {
          link$armed <- db_f2_armed(a, tr("method of the analysis file"))
          if (exists("db_arm_windows", mode = "function")) {
            ud$lcqc_pe_method_windows <- function(det) db_arm_windows(shiny::isolate(link$armed), det)
          }
        }
      }
      ping(3L)
    } else if (stage == 3L) {
      # 4. Run all steps, then the digest compared
      job$stage <- NULL
      shiny::removeModal()
      session$sendCustomMessage("lcqc_restore_done", list())
      run <- ud$lcqc_run_all_steps
      steps <- unique(c("baseline", "smooth", setdiff(as.character(unlist(a$content$steps)), c("read", "baseline", "smooth"))))
      job$steps <- steps
      # (nothing of this fresh session can be lost: the confirmation only shows the time of a deconvolution)
      ok <- if (is.function(run)) run(confirm = "dconv" %in% steps, steps = steps, on_done = wb_done) else FALSE
      if (!isTRUE(ok)) wb_finish(NULL)
    }
  }

  wb_done <- function(res) {
    ok <- is.list(res) && is.null(res$failed_step) && !isTRUE(res$stopped) && !isTRUE(res$review)
    wb_finish(if (ok) res else NULL)
  }

  wb_finish <- function(res) {
    a <- job$analysis
    o <- job$origin
    steps <- job$steps
    job$analysis <- NULL
    job$mode <- NULL
    job$origin <- NULL
    job$batch <- NULL
    job$stage <- NULL
    if (is.null(a)) return(invisible(NULL))
    ud <- session$userData
    link <- wb_link()
    saved <- a$content$results_digest
    saved_with <- a$header$lcqc_version %||% "?"
    if (is.null(res)) {
      ud$lcqc_f2_replay <- list(same = NA, digest = NA_character_, saved_digest = saved, steps = steps)
      wb_alert(tr("Warning"), tr("Run all steps did not complete: the results were not compared with the saved ones."), "warning")
      return(invisible(NULL))
    }
    snap_fun <- ud$lcqc_db_snapshot_fun
    err <- NULL
    live <- tryCatch(shiny::isolate({
      snap <- if (is.function(snap_fun)) snap_fun() else {
        # (the settings count for the settings hash only, not for the digest)
        cur <- tryCatch(get_current_settings(input, i18n, rt_user = sync$infile$rt_user), error = function(e) list())
        lcqc_analysis_snapshot(session, input, sync, cur)
      }
      db_f2_live(snap)
    }), error = function(e) { err <<- conditionMessage(e); NULL })
    same <- !is.null(live) && identical(live$digest, saved)
    ud$lcqc_f2_replay <- list(same = same, digest = live$digest %||% NA_character_, saved_digest = saved, steps = steps,
                              error = err)
    if (!is.null(link)) {
      # (the chip: blue "Opened from the database" when this LCQC computes the saved results, amber when not; a file
      # opened from outside the database says nothing on the chip when the results are the same)
      link$replay <- if (!same || !is.null(o$a_number)) list(a_number = o$a_number, same = same, saved_with = saved_with)
      # the analysis as replayed is the base of the modified detection (its settings are the app's, not the batch's)
      lo <- shiny::isolate(link$origin)
      if (!is.null(lo) && !is.null(live)) {
        lo$settings_sha256 <- live$settings_sha256
        link$origin <- lo
        if (exists("db_link_check_live", mode = "function")) tryCatch(db_link_check_live(session), error = function(e) NULL)
      }
    }
    note <- if (isTRUE(job$blank_data)) paste0(" ", tr("The blank injection was given to the batch as data: it is not loaded in tab 4.")) else ""
    job$blank_data <- NULL
    if (same) {
      wb_alert(tr("Success!"), paste0(tr("The analysis was processed again in the workbench: this LCQC computes the saved results."), note), "success")
    } else {
      wb_alert(tr("Warning"), paste0(sprintf(tr("This LCQC computes different results from the saved ones (saved with LCQC %s)"), saved_with), ". ",
                                     tr("The saved results are kept."), note), "warning")
    }
    invisible(same)
  }

  # The page has settled after a stage: run the next one
  shiny::observeEvent(input$lcqc_restore_pong, {
    a <- job$analysis
    if (is.null(a) || !identical(as.integer(input$lcqc_restore_pong), job$stage)) return()
    if (identical(job$mode, "workbench")) return(wb_stage(job$stage))
    cont <- a$content
    stage <- job$stage
    if (stage %in% c(1L, 2L)) {
      # 2.-3. every input
      lcqc_input_restore(session, cont$inputs)
      ping(stage + 1L)
    } else if (stage == 3L) {
      # 4. the results, when the chromatogram is the one they were made from
      job$data_ok <- identical(shiny::isolate(sync$infile$chromatogram), cont$sync$infile$chromatogram)
      job$outdated <- isTRUE(a$header$results_outdated)
      if (job$outdated) job$data_ok <- FALSE
      if (isTRUE(job$data_ok)) {
        session$userData$lcqc_restoring <- TRUE
        reg <- session$userData$lcqc_state
        for (key in setdiff(names(cont$state), "infile.files")) {
          if (exists(key, envir = reg, inherits = FALSE)) {
            tryCatch(reg[[key]]$set(cont$state[[key]]),
                     error = function(e) message("LCQC: could not restore '", key, "': ", conditionMessage(e)))
          }
        }
        # the shared results (the Data Import tab passes its own on; the
        # status bar shows the file in use)
        for (s in setdiff(names(cont$sync), c("infile", "status_bar"))) {
          rv <- sync[[s]]
          if (!shiny::is.reactivevalues(rv)) next
          vals <- cont$sync[[s]]
          for (f in names(vals)) rv[[f]] <- vals[[f]]
        }
      }
      ping(4L)
    } else if (stage == 4L) {
      # 5. the inputs once more (some were refilled by the results)
      lcqc_input_restore(session, cont$inputs)
      ping(5L)
    } else if (stage == 5L) {
      bad <- lcqc_input_mismatches(input, cont$inputs)
      if (length(bad)) message("LCQC: inputs not restored exactly: ", paste(bad, collapse = ", "))
      if (!is.null(cont$main_tab) && isTRUE(job$data_ok)) shiny::updateTabsetPanel(session, "main_tabs", selected = cont$main_tab)
      sync$settings$name <- tools::file_path_sans_ext(basename(job$name %||% ""))
      h <- a$header
      when <- paste0(tr("Saved"), " ", h$saved_at %||% "?", " (LCQC ", h$lcqc_version %||% "?", ")")
      # an analysis opened from the database says so (4.6)
      o <- job$origin
      job$origin <- NULL
      from_db <- if (!is.null(o)) paste0(" ", sprintf(tr("Opened from the database: %s (%s, %s). Saving it again creates a new analysis linked as a re-processing."),
                                                      o$a_number %||% "", o$serial %||% "-", substr(o$saved_at %||% "", 1, 10))) else ""
      if (isTRUE(job$data_ok)) {
        finish(TRUE, paste0(tr("The analysis was opened as it was saved."), " ", when, ".", from_db), checks = TRUE)
      } else if (isTRUE(job$outdated)) {
        finish(FALSE, paste0(tr("This analysis was saved with an LCQC version before 1.2.0, where the plate numbers had other names, so the results of the steps were not restored. The chromatogram and all settings were: run the steps again."), " ", when, ".", from_db))
      } else {
        finish(FALSE, paste0(tr("The chromatogram was read differently from when the analysis was saved (another LCQC version?), so the results of the steps were not restored. The chromatogram and all settings were: run the steps again."), " ", when, ".", from_db))
      }
    }
  })

  open
}
