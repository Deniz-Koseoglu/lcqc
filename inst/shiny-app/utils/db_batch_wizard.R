# utils/db_batch_wizard.R
#
# The batch wizard of the Database tab (design/phase3_certificates_spec.md 4.1-4.4, 6.6; WP5 unit U-BATCH): a large
# dialog in five steps with Back at each step, then the saved result.
#   1 Files        a folder (path or the lcqc_roots() browser) or uploaded files; the method version, preselected from
#                  the lot's or product's approved default method (drafts only in Try on files)
#   2 Serials      lcqc_batch_plan() side by side (file, Sample ID, Sample Name, pasted serial, result with its mark);
#                  Paste serials, Set serial (reason), Exclude (reason) / Include, Test / blank, Run value, Register;
#                  Next stays blocked while a row is unknown or in conflict (blocks_next)
#   3 Run settings instrument (from the files' match text, else the only one), test mix (remembered on this PC:
#                  preference batch_test_mix), analyst, run values (pasted), the blanks, the time estimate; Run
#   4 Progress     lcqc_batch_run() as db_bg_job(kind = "batch_run"); the dialog can be closed (the status-bar badge
#                  brings it back: job_show); Stop writes STOP, Resume runs the same folder again (done items kept)
#   5 Review       lcqc_batch_summary(): values and results, flags (acknowledged ones marked), thumbnails of the
#                  traces, Open / Open in workbench (actions of U-F2), Exclude, Acknowledge, Override verdict (fail,
#                  with a reason), Retest reason, Run value (runs that file again); Batch report ("not saved"); Save
#                  or Save and request certificates (languages): lcqc_db_batch_save() as db_bg_job(kind =
#                  "batch_save"); a refusal lists its problems per row
#   6 Saved        number, counts, certificate requests, the batch report, Open the batch
# Try on files (dry run): a draft version, a temporary folder, never saved.
#
# The working folder of a batch is <batch_workdir>/<time-pid> (preference batch_workdir, default <data folder>/batches).
# The review's decisions, acknowledgements and retest reasons are kept beside it in .<folder>.review.rds (the package
# refuses foreign files inside the folder), so that a stopped save can be resumed from the Batches page with the same
# decisions.
#
#   db_batw_root()                    the folder of the working folders of this PC
#   db_batw_example_root()            where "Use the example files" copies the chosen example set
#   db_batw_example_choices(lang)     the example sets a batch can run (DB_BATW_EXAMPLE_LOTS: set -> demo lot)
#   db_batw_folders(root)             the unsaved working folders (data.frame)
#   db_batw_thumb(traces)             a small SVG of one or more down-sampled traces
#   db_batw_server(id, i18n)          the wizard (a module of the Batches page). Registers the actions batch_wizard and
#                                     job_show (kinds batch_run, batch_save; other kinds go to the earlier job_show).
#                                     Returns list(open_folder(workdir), resume_save(workdir)).
# Test hook: session$userData$lcqc_batw = list(w = <reactiveValues of the wizard>).

DB_BATW_KINDS <- c("batch_run", "batch_save")
DB_BATW_LANGS <- c(English = "en", "\u0420\u0443\u0441\u0441\u043a\u0438\u0439" = "ru", "T\u00fcrk\u00e7e" = "tr")
DB_BATW_MARKS <- c(ok = "\u2713", warn = "\u26a0", unknown = "\u2717")
DB_BATW_ITEM_STATES <- list(pending = "Waiting", done = "Done", error = "Error", excluded = "Excluded",
                            blank = "Blank injection")
DB_BATW_REQUEST_PROBLEMS <- list(not_passed = "Not passed", unacknowledged = "Blocking flags not acknowledged",
                                 not_available = "Certificates are not available")
# The acknowledgements given for one serial (none for a row without a serial).
.db_batw_of <- function(x, serial) if (is.null(serial) || !length(serial) || is.na(serial)) NULL else x[[serial]]
.db_batw_count <- new.env(parent = emptyenv())

db_batw_root <- function() {
  p <- as.character(unlist(lcqc_prefs_get("batch_workdir")))
  if (length(p) && !is.na(p[1]) && nzchar(trimws(p[1]))) return(gsub("\\\\", "/", trimws(p[1])))
  d <- lcqc_data_dir()
  if (is.na(d)) file.path(gsub("\\\\", "/", tempdir()), "lcqc-batches") else file.path(d, "batches")
}

# Where "Use the example files" copies the chosen example set (a writable place, outside the working folders:
# <data folder>/examples, else the session's temporary folder).
db_batw_example_root <- function() {
  d <- lcqc_data_dir()
  if (is.na(d)) file.path(gsub("\\\\", "/", tempdir()), "lcqc-examples") else file.path(d, "examples")
}

# The example sets a batch can run (set -> its lot in the demo database) and their choices, titled in 'lang'
# (lcqc::lcqc_examples(); the tanaka set is not a batch: four runs of one column would be one replicate group)
DB_BATW_EXAMPLE_LOTS <- list("srm870-lot-A" = "DEMO-A", "srm870-replicates" = "DEMO-3")
db_batw_example_choices <- function(lang = "en") {
  ex <- tryCatch(lcqc::lcqc_examples(lang), error = function(e) NULL)
  sets <- names(DB_BATW_EXAMPLE_LOTS)
  if (!is.data.frame(ex)) return(stats::setNames(sets, sets))
  stats::setNames(sets, ex$title[match(sets, ex$name)])
}

db_batw_new_workdir <- function(dry = FALSE) {
  .db_batw_count$n <- (.db_batw_count$n %||% 0L) + 1L
  name <- paste0(format(Sys.time(), "%Y%m%d-%H%M%S"), "-", Sys.getpid(), "-", .db_batw_count$n)
  root <- if (isTRUE(dry)) file.path(gsub("\\\\", "/", tempdir()), "lcqc-try") else db_batw_root()
  file.path(root, name)
}

db_batw_review_path <- function(workdir) file.path(dirname(workdir), paste0(".", basename(workdir), ".review.rds"))

db_batw_review_read <- function(workdir) {
  p <- db_batw_review_path(workdir)
  if (!file.exists(p)) return(NULL)
  tryCatch(readRDS(p), error = function(e) NULL)
}

db_batw_folders <- function(root = db_batw_root()) {
  empty <- data.frame(workdir = character(), name = character(), uid = character(), status = character(),
                      n_done = numeric(), n_total = numeric(), saving = logical(), updated = character(),
                      stringsAsFactors = FALSE)
  if (is.na(root) || !dir.exists(root)) return(empty)
  dirs <- list.dirs(root, recursive = FALSE, full.names = TRUE)
  rows <- lapply(dirs, function(d) {
    sp <- file.path(d, "state.json")
    if (!file.exists(sp) && !file.exists(file.path(d, "plan.json"))) return(NULL)
    st <- tryCatch(jsonlite::read_json(sp, simplifyVector = FALSE), error = function(e) list())
    one <- function(x, na = NA_character_) if (is.null(x) || !length(x)) na else unlist(x)[1]
    data.frame(workdir = normalizePath(d, winslash = "/", mustWork = FALSE), name = basename(d),
               uid = as.character(one(st$uid)), status = as.character(one(st$status, "pending")),
               n_done = as.numeric(one(st$n_done, NA_real_)), n_total = as.numeric(one(st$n_total, NA_real_)),
               saving = file.exists(file.path(d, "save.json")),
               updated = as.character(one(st$updated_at, format(file.mtime(d), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"))),
               stringsAsFactors = FALSE)
  })
  rows <- Filter(Negate(is.null), rows)
  if (!length(rows)) return(empty)
  out <- do.call(rbind, rows)
  out[order(out$updated, decreasing = TRUE), , drop = FALSE]
}

# Chromatogram files of a folder (the types tab 1 reads), not recursive.
db_batw_files <- function(folder) {
  if (is.null(folder) || is.na(folder) || !nzchar(folder) || !dir.exists(folder)) return(character(0))
  ext <- tryCatch(lcqc:::.lcqc_batch_ext, error = function(e) c("csv", "txt", "tsv", "lcd", "gcd", "qgd", "cdf"))
  f <- list.files(folder, full.names = TRUE)
  f[!dir.exists(f) & tolower(tools::file_ext(f)) %in% ext]
}

# A small SVG of down-sampled traces (one polyline each; the maximum per bin keeps the peaks).
db_batw_thumb <- function(traces, w = 120, h = 30) {
  traces <- Filter(function(t) is.list(t) && length(t$signal) > 1, traces)
  if (!length(traces)) return("")
  xs <- lapply(traces, function(t) as.numeric(t$time_min %||% t$time))
  ys <- lapply(traces, function(t) as.numeric(t$signal))
  xr <- range(unlist(xs), finite = TRUE)
  yr <- range(unlist(ys), finite = TRUE)
  cols <- c("#1565c0", "#6a1b9a", "#00838f", "#ef6c00", "#2e7d32")
  lines <- vapply(seq_along(traces), function(k) {
    x <- xs[[k]]
    y <- ys[[k]]
    ok <- is.finite(x) & is.finite(y)
    x <- x[ok]
    y <- y[ok]
    if (length(x) < 2) return("")
    if (length(x) > 240) {
      bin <- cut(seq_along(x), 240, labels = FALSE)
      x <- as.numeric(tapply(x, bin, mean))
      y <- as.numeric(tapply(y, bin, max))
    }
    px <- (x - xr[1]) / max(diff(xr), 1e-9) * (w - 2) + 1
    py <- h - 1 - (y - yr[1]) / max(diff(yr), 1e-9) * (h - 2)
    sprintf('<polyline fill="none" stroke="%s" stroke-width="1" points="%s"/>', cols[(k - 1) %% length(cols) + 1],
            paste(sprintf("%.1f,%.1f", px, py), collapse = " "))
  }, "")
  sprintf('<svg class="lcqc-batw-thumb" width="%d" height="%d" viewBox="0 0 %d %d">%s</svg>', w, h, w, h,
          paste(lines, collapse = ""))
}

# Flags as labels (blocking ones in bold, acknowledged ones with a check mark).
db_batw_flags_html <- function(flags, lang = "en", acked = character(0)) {
  flags <- flags[!is.na(flags) & nzchar(flags)]
  if (!length(flags)) return("")
  b <- db_flag_blocking(flags)
  txt <- htmltools::htmlEscape(db_flag_text(flags, lang))
  paste(ifelse(b, ifelse(flags %in% acked, paste0('<span class="lcqc-db-ok">\u2713 ', txt, "</span>"),
                         paste0('<strong class="lcqc-db-err">', txt, "</strong>")), txt), collapse = "; ")
}

db_batw_verdict_html <- function(v, lang = "en") {
  if (is.null(v) || !length(v) || is.na(v)) return("")
  col <- switch(as.character(v), pass = "#2e7d32", fail = "#c62828", incomplete = "#b26a00", "#757575")
  sprintf('<span class="lcqc-db-badge" style="background:%s;" data-verdict="%s">%s</span>', col, v,
          htmltools::htmlEscape(db_lbl(lang, "auto_verdict", v)))
}

db_batw_css <- function() {
  tags$style(HTML(paste0(
    ".lcqc-batw .modal-lg { width: 94%; max-width: 1500px; }",
    ".lcqc-batw-steps { display: flex; gap: 4px; margin-bottom: 10px; flex-wrap: wrap; }",
    ".lcqc-batw-steps span { padding: 2px 10px; border-radius: 10px; background: #eee; color: #777; font-size: 12px; }",
    ".lcqc-batw-steps span.on { background: #1565c0; color: #fff; }",
    ".lcqc-batw-edit { background: #f8f9fb; border: 1px solid #dee2e6; border-radius: 6px; padding: 8px 12px; margin: 8px 0; }",
    ".lcqc-batw-acts { display: flex; flex-wrap: wrap; gap: 6px; margin: 6px 0; }",
    ".lcqc-batw-thumb { background: #fafafa; border: 1px solid #eee; }"
  )))
}

db_batw_server <- function(id, i18n) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    ud <- session$userData
    db_app_init(session)
    tr <- function(x) i18n$t(x)
    trp <- db_tr(session)
    lang <- function() db_lang(session)
    db <- function() isolate(ud$lcqc_db())
    w <- reactiveValues(step = 0L, dry = FALSE, lot = NULL, product = NULL, version = NULL, files = NULL,
                        upload_dir = NULL, plan = NULL, workdir = NULL, method = NULL, batch = NULL, settings = list(),
                        decisions = list(), acks = list(), retest = list(), reasons = list(), saved = NULL,
                        problems = NULL, run_state = NULL, edit = NULL, rev = 0L, request = FALSE, langs = "en")
    ud$lcqc_batw <- list(w = w)
    bump <- function() w$rev <- isolate(w$rev) + 1L
    note <- function(text, type = "warning") db_alert(session, trp("Batches"), text, type)

    # ---- opening ----------------------------------------------------------------------------------------------------
    show <- function() {
      db_modal(session, tags$div(class = "lcqc-batw", modalDialog(
        title = uiOutput(ns("title"), inline = TRUE), size = "l", easyClose = FALSE,
        db_batw_css(), uiOutput(ns("body")), uiOutput(ns("edit")),
        footer = uiOutput(ns("footer"))
      )), "batch_wizard")
    }
    reset <- function() {
      for (k in c("lot", "product", "version", "files", "upload_dir", "plan", "workdir", "method", "batch", "saved",
                  "problems", "run_state", "edit")) w[[k]] <- NULL
      w$settings <- list()
      w$decisions <- list()
      w$acks <- list()
      w$retest <- list()
      w$reasons <- list()
      w$request <- FALSE
      w$langs <- "en"
    }
    product_of_lot <- function(lot) {
      cols <- db_call(lcqc::lcqc_db_list, "column", filters = list(lot_id = as.numeric(lot)), limit = 1L,
                      alert = FALSE, session = session)
      if (NROW(cols)) cols$product_id[1] else NULL
    }
    default_version <- function(lot = NULL, product = NULL) {
      if (is.null(product) && !is.null(lot) && !is.na(lot)) product <- product_of_lot(lot)
      if (is.null(product) || is.na(product)) return(NULL)
      v <- db_call(lcqc::lcqc_db_method_for, product, alert = FALSE, session = session)
      if (NROW(v)) as.character(v$version_id[1]) else NULL
    }
    open_wizard <- function(lot = NULL, product = NULL, version = NULL, dry_run = FALSE, files = NULL, workdir = NULL,
                            ...) {
      if (!is.null(workdir)) return(open_folder(workdir))
      ok <- db_p3_ready(session, trp)
      if (!isTRUE(ok) && !(isTRUE(dry_run) && identical(attr(ok, "why"), "readonly"))) {
        note(as.character(ok))
        return(invisible(FALSE))
      }
      # (a batch not saved yet stays in its working folder: the Batches page lists it under the unsaved batches)
      reset()
      w$dry <- isTRUE(dry_run)
      w$lot <- if (!is.null(lot)) as.character(lot)
      w$product <- if (!is.null(product)) as.character(product)
      w$version <- if (!is.null(version)) as.character(version) else default_version(lot, product)
      if (!is.null(files)) w$files <- as.character(files)
      w$step <- 1L
      bump()
      show()
      invisible(TRUE)
    }
    open_folder <- function(workdir) {
      b <- tryCatch(lcqc::lcqc_batch_load(workdir), error = function(e) e)
      if (inherits(b, "condition")) {
        db_handle_condition(b, session, state_change = FALSE)
        return(invisible(FALSE))
      }
      reset()
      w$dry <- FALSE
      w$workdir <- normalizePath(workdir, winslash = "/", mustWork = FALSE)
      w$batch <- b
      w$plan <- b$plan
      # (a run resumes with the method of the folder's method.json, exactly the one it started with; the version's id
      # in this database comes from its uid)
      vuid <- tryCatch(lcqc:::.lcqc_run_method(b$method)$version_uid, error = function(e) NULL)
      def <- if (length(vuid) && !is.na(vuid[1])) db_call(lcqc::lcqc_db_method_definition, vuid[1], alert = FALSE, session = session)
      w$method <- b$method %||% def
      w$version <- if (!is.null(def)) as.character(def$version$version_id[1])
      rv <- db_batw_review_read(workdir)
      if (is.list(rv)) for (k in c("decisions", "acks", "retest", "reasons", "settings", "request", "langs")) {
        if (!is.null(rv[[k]])) w[[k]] <- rv[[k]]
      }
      w$run_state <- b$status
      w$step <- if (identical(b$status, "done")) 5L else 4L
      bump()
      show()
      invisible(TRUE)
    }
    persist <- function() {
      wd <- isolate(w$workdir)
      if (isTRUE(isolate(w$dry)) || is.null(wd)) return(invisible(NULL))
      x <- list(decisions = isolate(w$decisions), acks = isolate(w$acks), retest = isolate(w$retest),
                reasons = isolate(w$reasons), settings = isolate(w$settings), request = isolate(w$request),
                langs = isolate(w$langs))
      dir.create(dirname(wd), recursive = TRUE, showWarnings = FALSE)
      tryCatch(suppressWarnings(saveRDS(x, db_batw_review_path(wd))), error = function(e) NULL)
      invisible(NULL)
    }

    acts <- ud$lcqc_db_actions
    prev_job_show <- acts$job_show
    acts$batch_wizard <- open_wizard
    acts$job_show <- function(kind, ...) {
      if (isTRUE(kind %in% DB_BATW_KINDS)) {
        if (isolate(w$step) > 0L) show()
        return(invisible(TRUE))
      }
      if (is.function(prev_job_show)) prev_job_show(kind, ...) else invisible(FALSE)
    }
    ud$lcqc_db_actions <- acts

    # ---- choices --------------------------------------------------------------------------------------------------
    choices <- function(entity, label, value, filters = list()) {
      x <- db_call(lcqc::lcqc_db_list, entity, filters = filters, limit = 100000L, alert = FALSE, session = session)
      if (!NROW(x)) return(c(stats::setNames("", "\u2014")))
      c(stats::setNames("", "\u2014"), stats::setNames(as.character(x[[value]]), x[[label]]))
    }
    version_choices <- function(dry) {
      st <- if (isTRUE(dry)) c("approved", "draft") else "approved"
      v <- db_call(lcqc::lcqc_db_list, "method_version", filters = list(status = st), limit = 100000L, alert = FALSE,
                   session = session)
      if (!NROW(v)) return(character(0))
      lab <- paste0(v$method_name, " v", v$version_no,
                    ifelse(v$status == "approved", "", paste0(" (", vapply(v$status, function(s) db_code_text("method_version", s, tr), ""), ")")))
      stats::setNames(as.character(v$version_id), lab)
    }
    files_now <- function() {
      if (!is.null(w$files)) return(w$files)
      if (!is.null(w$upload_dir)) return(db_batw_files(w$upload_dir))
      db_batw_files(trimws(input$folder %||% ""))
    }

    # ---- title, step marks, footer ------------------------------------------------------------------------------
    step_names <- c("Files", "Serials and roles", "Run settings", "Progress", "Review")
    output$title <- renderUI({
      st <- w$step
      tagList(if (isTRUE(w$dry)) tr("Try on files") else tr("Test a batch of columns"),
              if (!is.null(w$saved)) paste0(" \u00b7 ", w$saved$number))
    })
    steps_ui <- function(st) {
      div(class = "lcqc-batw-steps", lapply(seq_along(step_names), function(i) {
        tags$span(class = if (i == st) "on", `data-step` = i, paste0(i, ". ", tr(step_names[i])))
      }))
    }
    btn <- function(id, label, icon_name = NULL, class = "btn-default", disabled = NULL) {
      b <- actionButton(ns(id), tr(label), icon = if (!is.null(icon_name)) icon(icon_name), class = class)
      if (!is.null(disabled)) b <- htmltools::tagAppendAttributes(b, disabled = "disabled", title = disabled)
      b
    }
    output$footer <- renderUI({
      st <- w$step
      w$rev
      blocked <- next_blocked()
      close <- btn("close", "Close")
      switch(as.character(st),
        "1" = tagList(close, btn("next1", "Next", "arrow-right", "btn-primary")),
        "2" = tagList(btn("back", "Back", "arrow-left"), close,
                      btn("next2", "Next", "arrow-right", "btn-primary", disabled = blocked)),
        "3" = tagList(btn("back", "Back", "arrow-left"), close, btn("run", "Run", "play", "btn-primary")),
        "4" = {
          running <- isTRUE(job_running("batch_run"))
          tagList(close, if (running) btn("stop", "Stop", "stop", "btn-warning"),
                  if (!running && isTRUE(w$run_state %in% c("stopped", "interrupted", "error"))) btn("resume", "Resume", "play", "btn-primary"))
        },
        "5" = {
          saving <- isTRUE(job_running("batch_save"))
          tagList(btn("back", "Back", "arrow-left"), close,
                  downloadButton(ns("report_dl"), tr("Batch report"), class = "btn-default"),
                  if (!isTRUE(w$dry)) tagList(
                    db_write_button(ns("save"), tr("Save"), "floppy-disk", session, tr, class = "btn-success"),
                    db_write_button(ns("save_req"), tr("Save and request certificates"), "stamp", session, tr,
                                    class = "btn-primary")),
                  if (saving) tags$span(icon("spinner", class = "fa-spin"), " ", tr("Saving the batch")))
        },
        "6" = tagList(close, downloadButton(ns("report_dl"), tr("Batch report"), class = "btn-default"),
                      btn("show_batch", "Open the batch", "layer-group", "btn-primary")),
        close)
    })
    observeEvent(input$close, db_modal_close(session))
    observeEvent(input$back, {
      st <- isolate(w$step)
      w$edit <- NULL
      w$step <- if (st == 5L) 3L else max(1L, st - 1L)
      bump()
    })
    job_running <- function(kind) {
      j <- db_bg_jobs(session)[[kind]]
      !is.null(j) && isTRUE(j$running)
    }

    # ---- the body of each step ----------------------------------------------------------------------------------------
    output$body <- renderUI({
      st <- w$step
      w$rev
      isolate({
        dry_note <- if (isTRUE(w$dry)) div(class = "lcqc-db-banner lcqc-db-banner-info", icon("flask"), " ",
                                           tr("Try on files: the files are processed in a temporary folder and nothing is saved."))
        tagList(if (st %in% 1:5) steps_ui(st), dry_note, switch(as.character(st),
          "1" = step1_ui(), "2" = step2_ui(), "3" = step3_ui(), "4" = step4_ui(), "5" = step5_ui(), "6" = step6_ui(),
          NULL))
      })
    })

    # ---- step 1: files ------------------------------------------------------------------------------------------------
    step1_ui <- function() {
      tagList(
        fluidRow(
          column(4, selectInput(ns("lot"), tr("Lot"), choices = choices("lot", "lot_number", "lot_id", list(status = c("open", "blocked"))),
                                selected = w$lot %||% "", width = "100%")),
          column(4, selectInput(ns("product"), tr("Product"), choices = choices("product", "part_number", "product_id"),
                                selected = w$product %||% "", width = "100%")),
          column(4, selectInput(ns("version"), paste(tr("Method version"), "*"), choices = c(stats::setNames("", "\u2014"), version_choices(w$dry)),
                                selected = w$version %||% "", width = "100%"))),
        if (is.null(w$files)) tagList(
          div(style = "display: flex; gap: 8px; align-items: flex-end;",
              div(style = "flex: 1;", textInput(ns("folder"), tr("Folder of the chromatogram files"), width = "100%")),
              div(style = "margin-bottom: 15px; display: flex; gap: 6px;",
                  shinyFiles::shinyDirButton(ns("browse"), tr("Browse..."), tr("Choose the folder")))),
          div(style = "display: flex; gap: 8px; align-items: flex-end;",
              div(style = "flex: 1;", selectInput(ns("example_set"), tr("Example files of the demo database"),
                                                  choices = db_batw_example_choices(lang()), width = "100%")),
              div(style = "margin-bottom: 15px;",
                  actionButton(ns("use_examples"), tr("Use the example files"), icon = icon("flask"),
                               title = tr("Copies the chosen example set (synthetic data) to a folder of yours and uses it")))),
          fileInput(ns("upload"), tr("Or upload the files"), multiple = TRUE, width = "100%")),
        uiOutput(ns("files_info"))
      )
    }
    shinyFiles::shinyDirChoose(input, "browse", roots = function() lcqc_roots(), session = session)
    observeEvent(input$browse, {
      p <- tryCatch(shinyFiles::parseDirPath(lcqc_roots(), input$browse), error = function(e) character(0))
      if (length(p) && nzchar(p[1])) updateTextInput(session, "folder", value = as.character(p[1]))
    })
    # The example files (inst/examples, lcqc::lcqc_example_path()): the chosen set (srm870-lot-A, the default, or
    # srm870-replicates) as a writable copy, so that nothing is written next to the installed package; the set's lot of
    # the demo database (DEMO-A, DEMO-3) is chosen when there is one and no lot is chosen yet.
    observeEvent(input$use_examples, {
      set <- input$example_set %||% "srm870-lot-A"
      if (!set %in% names(DB_BATW_EXAMPLE_LOTS)) set <- "srm870-lot-A"
      dest <- tryCatch(lcqc::lcqc_example_path(set, copy_to = db_batw_example_root()), error = function(e) e)
      if (inherits(dest, "condition")) return(note(conditionMessage(dest)))
      w$upload_dir <- NULL
      updateTextInput(session, "folder", value = gsub("\\\\", "/", dest))
      if (is.null(w$lot)) {
        lot <- db_call(lcqc::lcqc_db_get, "lot", key = DB_BATW_EXAMPLE_LOTS[[set]], alert = FALSE, session = session)
        if (NROW(lot)) updateSelectInput(session, "lot", selected = as.character(lot$lot_id[1]))
      }
    })
    observeEvent(input$upload, {
      u <- input$upload
      if (is.null(u) || !nrow(u)) return()
      d <- file.path(tempdir(), paste0("lcqc-upload-", format(Sys.time(), "%H%M%S"), "-", sample.int(1e6, 1)))
      dir.create(d, recursive = TRUE, showWarnings = FALSE)
      file.copy(u$datapath, file.path(d, basename(u$name)), overwrite = TRUE)
      w$upload_dir <- d
    })
    observeEvent(input$lot, {
      lot <- db_val(input$lot)
      if (is.na(lot) || identical(lot, w$lot)) return()
      w$lot <- lot
      v <- default_version(lot, db_val(input$product) %|na|% NULL)
      if (!is.null(v)) {
        w$version <- v
        updateSelectInput(session, "version", selected = v)
      }
    }, ignoreInit = TRUE)
    observeEvent(input$product, {
      p <- db_val(input$product)
      if (is.na(p) || identical(p, w$product)) return()
      w$product <- p
      v <- default_version(NULL, p)
      if (!is.null(v)) {
        w$version <- v
        updateSelectInput(session, "version", selected = v)
      }
    }, ignoreInit = TRUE)
    output$files_info <- renderUI({
      f <- files_now()
      if (!length(f)) return(tags$p(class = "lcqc-db-muted", tr("No chromatogram files chosen yet.")))
      ext <- table(toupper(tools::file_ext(f)))
      tags$p(icon("file-lines"), " ", sprintf(tr("%d files"), length(f)), " (",
             paste(paste(as.integer(ext), names(ext)), collapse = ", "), ")")
    })
    observeEvent(input$next1, {
      v <- db_val(input$version)
      if (is.na(v)) return(note(trp("Choose the method version.")))
      f <- files_now()
      if (!length(f)) return(note(trp("Choose the folder of the chromatogram files, or upload them.")))
      w$version <- v
      w$lot <- db_val(input$lot) %|na|% NULL
      w$product <- db_val(input$product) %|na|% NULL
      w$method <- NULL
      if (make_plan(f)) {
        w$files <- f
        w$step <- 2L
        bump()
      }
    })
    make_plan <- function(files, serials = NULL) {
      d <- db()
      # (the lot and product are ids kept as text, as the select inputs give them: passed as numbers, since a text is
      # looked up as a lot or part number)
      id <- function(x) if (is.null(x) || !length(x) || is.na(x[1]) || !nzchar(x[1])) NULL else as.numeric(x[1])
      p <- db_call(lcqc::lcqc_batch_plan, files, serials = serials, db = d, lot = id(isolate(w$lot)),
                   product = id(isolate(w$product)), version = as.numeric(isolate(w$version)), use_db = FALSE,
                   session = session)
      if (is.null(p)) return(FALSE)
      w$plan <- p
      TRUE
    }

    # ---- step 2: serials and roles ------------------------------------------------------------------------------------
    next_blocked <- reactive({
      pl <- w$plan
      if (is.null(pl)) return(NULL)
      if (!any(pl$role == "test" & pl$state == "ok")) return(tr("No test injection to run."))
      if (any(pl$blocks_next & pl$state == "ok")) return(tr("Every row must have a known serial number: choose, register or exclude the rows marked \u2717."))
      NULL
    })
    step2_ui <- function() {
      tagList(
        uiOutput(ns("plan_note")),
        DT::dataTableOutput(ns("plan_table")),
        div(class = "lcqc-batw-acts",
            btn("p_serial", "Set serial...", "pen"), btn("p_register", "Register...", "plus"),
            btn("p_exclude", "Exclude...", "ban"), btn("p_include", "Include again", "rotate-left"),
            btn("p_role", "Test / blank", "right-left"), btn("p_bp", "Run value...", "gauge")),
        tags$details(tags$summary(tr("Paste serials...")),
                     textAreaInput(ns("paste_serials"), tr("Serial numbers, one per line, in the order of the test injections"),
                                   rows = 6, width = "100%"),
                     btn("paste_go", "Use these serials", "paste"))
      )
    }
    output$plan_note <- renderUI({
      pl <- w$plan
      req(pl)
      n_test <- sum(pl$role == "test" & pl$state == "ok")
      tags$p(sprintf(tr("%d files: %d test injections, %d blanks, %d refused, %d excluded."), nrow(pl), n_test,
                     sum(pl$role == "blank"), sum(pl$state == "error"), sum(pl$state == "excluded")),
             if (!is.null(next_blocked())) tags$span(class = "lcqc-db-err", " ", next_blocked()))
    })
    plan_df <- function(pl, lg) {
      mark <- unname(DB_BATW_MARKS[pl$mark])
      mark[is.na(mark)] <- ""
      st <- ifelse(pl$state == "ok", "", paste0(htmltools::htmlEscape(pl$state), ": ", htmltools::htmlEscape(db_txt(pl$reason))))
      df <- data.frame(
        pl$seq, htmltools::htmlEscape(pl$file_name), htmltools::htmlEscape(db_txt(pl$sample_id)),
        htmltools::htmlEscape(db_txt(pl$sample_name)), htmltools::htmlEscape(db_txt(pl$pasted)),
        paste0('<span data-mark="', db_txt(pl$mark), '">', mark, "</span> ", htmltools::htmlEscape(db_txt(pl$serial))),
        db_txt(pl$serial_source), db_txt(pl$role),
        ifelse(is.na(pl$group), "", paste0(pl$group, " / ", pl$injection_no)),
        db_num(pl$bp), vapply(seq_len(nrow(pl)), function(i) db_batw_flags_html(pl$flags[[i]], lg, names(pl$acks[[i]])), ""),
        st, stringsAsFactors = FALSE)
      names(df) <- c("#", tr("File"), tr("Sample ID"), tr("Sample Name"), tr("Pasted serial"), tr("Serial number"),
                     tr("Source"), tr("Role"), tr("Group / injection"), tr("Back pressure"), tr("Flags"), tr("State"))
      df
    }
    output$plan_table <- DT::renderDataTable({
      pl <- w$plan
      req(pl)
      db_dt(plan_df(pl, lang()), escape = FALSE, page_length = 50)
    })
    sel_rows <- function(id) {
      i <- input[[paste0(id, "_rows_selected")]]
      if (!length(i)) note(trp("Select a row first."), "info")
      i
    }
    plan_seq <- function() {
      i <- sel_rows("plan_table")
      if (!length(i)) return(NULL)
      isolate(w$plan)$seq[i[1]]
    }
    plan_set <- function(seq, ...) {
      p <- db_call(function(d) lcqc::lcqc_batch_plan_set(isolate(w$plan), seq, ..., db = d), session = session)
      if (is.null(p)) return(FALSE)
      w$plan <- p
      TRUE
    }
    edit_open <- function(kind, seq = NULL, unit = NULL) {
      w$edit <- list(kind = kind, seq = seq, unit = unit)
    }
    observeEvent(input$p_serial, { s <- plan_seq(); if (!is.null(s)) edit_open("serial", s) })
    observeEvent(input$p_register, { s <- plan_seq(); if (!is.null(s)) edit_open("register", s) })
    observeEvent(input$p_exclude, { s <- plan_seq(); if (!is.null(s)) edit_open("exclude", s) })
    observeEvent(input$p_bp, { s <- plan_seq(); if (!is.null(s)) edit_open("bp", s) })
    observeEvent(input$p_include, {
      s <- plan_seq()
      if (!is.null(s)) plan_set(s, exclude = FALSE)
    })
    observeEvent(input$p_role, {
      s <- plan_seq()
      if (is.null(s)) return()
      pl <- isolate(w$plan)
      plan_set(s, role = if (identical(pl$role[pl$seq == s], "blank")) "test" else "blank")
    })
    observeEvent(input$paste_go, {
      s <- db_lines(input$paste_serials)
      if (!length(s)) return(note(trp("Paste the serial numbers first, one per line.")))
      make_plan(isolate(w$files), serials = s)
    })

    # ---- the edit panel (steps 2 and 5) -------------------------------------------------------------------------------
    output$edit <- renderUI({
      e <- w$edit
      if (is.null(e)) return(NULL)
      isolate({
        pl <- w$plan
        row <- if (!is.null(e$seq)) pl[pl$seq == e$seq[1], , drop = FALSE]
        head <- if (!is.null(e$unit)) paste(tr("Column"), e$unit$serial) else paste(tr("Row"), e$seq[1], "\u00b7", row$file_name)
        ok <- btn("edit_ok", "OK", "check", "btn-primary")
        cancel <- btn("edit_cancel", "Cancel")
        reason <- db_reason_ui(ns, "e_reason", "Reason", tr = tr)
        body <- switch(e$kind,
          serial = tagList(textInput(ns("e_serial"), tr("Serial number"), value = db_txt(row$serial)), reason),
          register = {
            cand <- db_txt(row$serial)
            if (!nzchar(cand)) cand <- db_txt(row$pasted)
            prod <- w$product %||% (if (!is.null(w$lot)) as.character(product_of_lot(w$lot)))
            tagList(textInput(ns("e_serial"), tr("Serial number"), value = cand),
                    selectInput(ns("e_product"), tr("Product"), choices = choices("product", "part_number", "product_id"),
                                selected = prod %||% ""),
                    selectInput(ns("e_lot"), tr("Lot"), choices = choices("lot", "lot_number", "lot_id", list(status = c("open", "blocked"))),
                                selected = w$lot %||% ""))
          },
          exclude = if (!is.null(e$unit)) tagList(
            checkboxGroupInput(ns("e_rows"), tr("Rows to exclude"), choices = as.character(e$unit$rows),
                               selected = as.character(e$unit$rows), inline = TRUE), reason) else reason,
          bp = tagList(
            if (!is.null(e$unit)) selectInput(ns("e_rows"), tr("Row"), choices = as.character(e$unit$rows)),
            textInput(ns("e_bp"), tr("Back pressure"), value = db_num(row$bp)),
            tags$p(class = "lcqc-db-muted", tr("Empty clears the typed value."))),
          override = tagList(tags$p(tr("The verdict of this column is set to fail.")), reason),
          ack = db_acks_ui(ns, e$unit$flags, lang(), id = "e_ack", default = w$acks[[e$unit$serial]], tr = tr),
          retest = selectInput(ns("e_retest"), tr("Retest reason"),
                               choices = {
                                 l <- tryCatch(lcqc::lcqc_labels(lang(), "retest_reason"), error = function(e) character(0))
                                 stats::setNames(names(l), unname(l))
                               }, selected = w$retest[[e$unit$serial]] %||% ""),
          NULL)
        div(class = "lcqc-batw-edit", `data-edit` = e$kind, tags$strong(head), body, div(class = "lcqc-batw-acts", ok, cancel))
      })
    })
    observeEvent(input$edit_cancel, w$edit <- NULL)
    observeEvent(input$edit_ok, {
      e <- isolate(w$edit)
      if (is.null(e)) return()
      reason <- db_val(input$e_reason)
      done <- switch(e$kind,
        serial = {
          s <- db_val(input$e_serial)
          if (is.na(s)) plan_set(e$seq, serial = NA) else plan_set(e$seq, serial = s, reason = reason %|na|% NULL)
        },
        register = register_row(e$seq),
        exclude = {
          if (is.na(reason)) { note(trp("A reason is needed.")); FALSE } else if (!is.null(e$unit)) {
            rows <- as.integer(input$e_rows)
            for (s in rows) set_decision(list(seq = s, exclude = TRUE, reason = reason))
            TRUE
          } else plan_set(e$seq, exclude = TRUE, reason = reason)
        },
        bp = {
          v <- db_val(input$e_bp)
          num <- if (is.na(v)) NA_real_ else suppressWarnings(as.numeric(sub(",", ".", v, fixed = TRUE)))
          if (!is.na(v) && (is.na(num) || num <= 0)) { note(trp("The back pressure must be a positive number.")); FALSE } else {
            s <- if (!is.null(e$unit)) as.integer(input$e_rows %||% e$unit$rows[1]) else e$seq
            ok <- plan_set(s, run_value = num)
            if (ok && !is.null(e$unit)) start_run()
            ok
          }
        },
        override = {
          if (is.na(reason)) { note(trp("A reason is needed.")); FALSE } else {
            set_decision(list(serial = e$unit$serial, verdict = "fail", reason = reason))
            TRUE
          }
        },
        ack = {
          a <- db_acks_value(input, e$unit$flags, id = "e_ack")
          ak <- isolate(w$acks)
          ak[[e$unit$serial]] <- if (length(a)) a
          w$acks <- ak
          TRUE
        },
        retest = {
          rr <- isolate(w$retest)
          rr[[e$unit$serial]] <- db_val(input$e_retest) %|na|% NULL
          w$retest <- rr
          TRUE
        },
        FALSE)
      if (isTRUE(done)) {
        w$edit <- NULL
        persist()
      }
    })
    register_row <- function(seq) {
      s <- db_val(input$e_serial)
      p <- db_val(input$e_product)
      l <- db_val(input$e_lot)
      if (is.na(s) || is.na(p) || is.na(l)) {
        note(trp("The serial number, product and lot are needed to register a column."))
        return(FALSE)
      }
      res <- db_call(lcqc::lcqc_db_columns_add, s, product = as.numeric(p), lot = as.numeric(l), write = TRUE,
                     session = session)
      if (is.null(res)) return(FALSE)
      if (is.data.frame(res) && !is.null(res$ok) && !all(res$ok)) {
        bad <- res$problem[!res$ok]
        note(paste(trp("The column was not registered:"),
                   paste(vapply(bad, function(p) db_code_text("add_problem", p, trp), ""), collapse = ", ")))
        return(FALSE)
      }
      plan_set(seq, serial = NA)
    }
    set_decision <- function(d) {
      dec <- isolate(w$decisions)
      same <- vapply(dec, function(x) {
        if (!is.null(d$seq)) identical(x$seq, d$seq) else identical(x$serial, d$serial) && is.null(x$seq)
      }, logical(1))
      w$decisions <- c(dec[!same], list(d))
    }
    observeEvent(input$next2, {
      if (!is.null(isolate(next_blocked()))) return(note(isolate(next_blocked())))
      w$edit <- NULL
      w$step <- 3L
      bump()
    })

    # ---- step 3: run settings -------------------------------------------------------------------------------------------
    instrument_default <- function(pl) {
      ins <- unique(stats::na.omit(pl$instrument_name))
      for (x in ins) {
        f <- db_call(lcqc::lcqc_db_find_instrument, list(instrument_name = x), alert = FALSE, session = session)
        if (NROW(f) == 1L) return(as.character(f$instrument_id[1]))
      }
      d <- db_call(lcqc::lcqc_db_default_instrument, alert = FALSE, session = session)
      if (NROW(d)) as.character(d$instrument_id[1]) else ""
    }
    step3_ui <- function() {
      pl <- w$plan
      s <- w$settings
      ins <- db_call(lcqc::lcqc_db_list, "instrument", alert = FALSE, session = session)
      ins_ch <- c(stats::setNames("", "\u2014"), if (NROW(ins)) stats::setNames(as.character(ins$instrument_id), ins$name))
      mixes <- db_call(lcqc::lcqc_db_list, "test_mix", alert = FALSE, session = session)
      mix_ch <- c(stats::setNames("", "\u2014"), if (NROW(mixes)) stats::setNames(as.character(mixes$test_mix_id),
        paste0(mixes$name, " \u00b7 ", mixes$lot_number,
               ifelse(as.logical(mixes$expired) %in% TRUE, paste0(" (", tr("expired"), ")"), ""))))
      mix_sel <- s$test_mix %||% as.character(unlist(lcqc_prefs_get("batch_test_mix"))[1] %||% "")
      if (!mix_sel %in% mix_ch) mix_sel <- ""
      me <- s$analyst %||% as.character(unlist(lcqc_prefs_get("display_name"))[1] %||% (db()$actor$name %||% ""))
      n_test <- sum(pl$role == "test" & pl$state == "ok")
      def <- method_def()
      slow <- !is.null(def) && "dconv" %in% (def$steps %||% character(0))
      blanks <- pl$seq[pl$role == "blank" & pl$state != "error"]
      tagList(
        fluidRow(
          column(4, selectInput(ns("instrument"), tr("Instrument"), choices = ins_ch,
                                selected = s$instrument %||% instrument_default(pl), width = "100%")),
          column(4, selectInput(ns("test_mix"), tr("Test mix"), choices = mix_ch, selected = mix_sel, width = "100%")),
          column(4, textInput(ns("analyst"), tr("Analyst"), value = me, width = "100%"))),
        textAreaInput(ns("run_values"), tr("Back pressures (one per test injection, or serial and value per line)"),
                      value = s$run_values %||% "", rows = 4, width = "100%"),
        tags$p(tr("Blank injections:"), " ",
               if (length(blanks)) paste(tr("rows"), paste(blanks, collapse = ", ")) else tr("none")),
        tags$p(icon("clock"), " ", sprintf(tr("%d test injections. Estimated time: %s."), n_test,
               if (slow) tr("several minutes per file (deconvolution is a step of this method)") else
                 sprintf(tr("about %d s"), max(5L, as.integer(ceiling(n_test * 0.6))))))
      )
    }
    method_def <- function() {
      if (!is.null(isolate(w$method))) return(isolate(w$method))
      def <- db_call(lcqc::lcqc_db_method_definition, as.numeric(isolate(w$version)), session = session)
      w$method <- def
      def
    }
    observeEvent(input$run, {
      s <- list(instrument = db_val(input$instrument) %|na|% "", test_mix = db_val(input$test_mix) %|na|% "",
                analyst = db_val(input$analyst) %|na|% "", run_values = input$run_values %||% "")
      w$settings <- s
      if (nzchar(s$test_mix)) lcqc_prefs_set("batch_test_mix", s$test_mix)
      rv <- trimws(s$run_values)
      if (nzchar(rv)) {
        # (checked here as the run will read them: a wrong count or format is refused before anything runs)
        pl <- isolate(w$plan)
        unit <- isolate(method_def())$conditions$bp_unit %||% "bar"
        chk <- tryCatch(lcqc:::.lcqc_batch_run_values_in(rv, sum(pl$role == "test" & pl$state == "ok"), unit = unit),
                        error = function(e) e)
        if (inherits(chk, "condition")) return(db_handle_condition(chk, session, state_change = FALSE))
      }
      start_run()
    })
    start_run <- function() {
      def <- method_def()
      if (is.null(def)) return(invisible(FALSE))
      wd <- isolate(w$workdir) %||% db_batw_new_workdir(isolate(w$dry))
      w$workdir <- wd
      # (the instrument's extra-column volume and variance belong to the instrument, not to the method version: those
      # the database holds for the batch's instrument (schema 3), else tab 8's values, go with the run as conditions,
      # for the corrected plate numbers)
      root <- if (is.function(session$rootScope)) session$rootScope() else session
      ec <- vapply(c(ec_vol = "performance-tplate_ec_vol", ec_var = "performance-tplate_ec_var"),
                   function(id) suppressWarnings(as.numeric(isolate(root$input[[id]]))[1] %||% NA_real_), numeric(1))
      ins <- suppressWarnings(as.numeric(db_val(isolate(w$settings$instrument))))
      ins_ec <- if (length(ins) == 1L && !is.na(ins)) db_call(lcqc::lcqc_db_instrument_dispersion, ins, alert = FALSE, session = session)
      if (!is.null(ins_ec)) ec <- c(ec_vol = ins_ec$ec_vol, ec_var = ins_ec$ec_var)
      if (isTRUE(ec[["ec_var"]] >= 0)) {
        def$conditions$ec_var <- ec[["ec_var"]]
        if (isTRUE(ec[["ec_vol"]] >= 0)) def$conditions$ec_vol <- ec[["ec_vol"]]
      }
      args <- list(plan = isolate(w$plan), method = def, workdir = wd)
      rv <- trimws(isolate(w$settings$run_values) %||% "")
      if (nzchar(rv)) args$run_values <- rv
      w$step <- 4L
      w$run_state <- "running"
      w$edit <- NULL
      bump()
      persist()
      db_bg_job("batch_run", wd, "lcqc_batch_run", args, session = session,
                label = if (isTRUE(isolate(w$dry))) trp("Try on files") else trp("Batch (not saved yet)"),
                on_done = function(b) {
                  w$batch <- b
                  w$plan <- b$plan
                  w$run_state <- b$status
                  if (identical(b$status, "done")) w$step <- 5L
                  bump()
                },
                on_error = function(cnd) {
                  w$run_state <- "error"
                  bump()
                  db_handle_condition(cnd, session, state_change = FALSE)
                })
      invisible(TRUE)
    }

    # ---- step 4: progress -----------------------------------------------------------------------------------------------
    step4_ui <- function() uiOutput(ns("progress"))
    output$progress <- renderUI({
      jobs <- db_bg_jobs(session)
      j <- jobs$batch_run
      wd <- w$workdir
      req(wd)
      sp <- file.path(wd, "state.json")
      st <- if (file.exists(sp)) tryCatch(jsonlite::read_json(sp, simplifyVector = TRUE), error = function(e) NULL)
      done <- as.numeric(st$n_done %||% j$done %||% 0)
      total <- as.numeric(st$n_total %||% j$total %||% NA)
      status <- if (isTRUE(j$running)) "running" else (w$run_state %||% st$status %||% "running")
      items <- st$items
      lg <- lang()
      tab <- if (is.data.frame(items) && nrow(items)) {
        av <- if (is.null(items$auto_verdict)) rep(NA_character_, nrow(items)) else as.character(unlist(lapply(items$auto_verdict, function(v) if (length(v)) v[1] else NA)))
        df <- data.frame(items$seq, db_txt(items$file_name), db_txt(as.character(unlist(lapply(items$serial, function(v) if (length(v)) v[1] else NA)))),
                         vapply(items$state, function(s) tr(DB_BATW_ITEM_STATES[[s]] %||% s), ""),
                         ifelse(is.na(av), "", db_lbl(lg, "auto_verdict", av)), stringsAsFactors = FALSE)
        names(df) <- c("#", tr("File"), tr("Serial number"), tr("State"), tr("Automatic verdict"))
        div(style = "max-height: 420px; overflow-y: auto;", db_html_table(df))
      }
      tagList(
        tags$h4(`data-status` = status, if (identical(status, "running")) icon("spinner", class = "fa-spin"),
                " ", if (identical(status, "error")) tr("Error") else db_lbl(lg, "batch_run_status", status), ": ",
                if (is.na(total)) "" else paste0(done, "/", total)),
        if (identical(status, "running")) tags$p(class = "lcqc-db-muted",
          tr("The dialog can be closed: the work goes on, and the badge in the status bar brings it back.")),
        tab)
    })
    observeEvent(input$stop, db_bg_job_cancel("batch_run", session))
    observeEvent(input$resume, start_run())

    # ---- step 5: review ---------------------------------------------------------------------------------------------------
    summary_df <- reactive({
      b <- w$batch
      req(b)
      lcqc::lcqc_batch_summary(b, lang())
    })
    unit_of <- function(i) {
      sm <- isolate(summary_df())
      if (is.null(i) || !length(i) || i[1] > nrow(sm)) return(NULL)
      i <- i[1]
      f <- if (is.na(sm$flags[i])) character(0) else strsplit(sm$flags[i], "; ", fixed = TRUE)[[1]]
      list(serial = sm$serial[i], rows = as.integer(strsplit(sm$rows[i], ",\\s*")[[1]]), flags = f,
           auto_verdict = sm$auto_verdict[i])
    }
    # the rows processed by hand in the workbench and saved from the app (lcqc_db_batch_hand_rows(), the rule of the
    # save: the save keeps that analysis for the row); NULL without a database of LCQC 1.4.0
    hand_rows <- function() {
      d <- db()
      b <- isolate(w$batch)
      if (is.null(d) || is.null(b) || !isTRUE(suppressWarnings(as.integer(d$schema %||% NA)) >= 2L)) return(NULL)
      db_call(lcqc::lcqc_db_batch_hand_rows, b, alert = FALSE, session = session)
    }
    decision_text <- function(u, hand = NULL) {
      dec <- w$decisions
      out <- character(0)
      ex <- Filter(function(d) isTRUE(d$exclude) && isTRUE(d$seq %in% u$rows), dec)
      if (length(ex)) out <- c(out, paste0(tr("Excluded:"), " ", paste(vapply(ex, function(d) as.character(d$seq), ""), collapse = ", ")))
      ov <- Filter(function(d) identical(d$serial, u$serial) && identical(d$verdict, "fail"), dec)
      if (length(ov)) out <- c(out, tr("Fail set by hand"))
      rr <- .db_batw_of(w$retest, u$serial)
      if (!is.null(rr)) out <- c(out, paste0(tr("Retest reason"), ": ", db_lbl(lang(), "retest_reason", rr)))
      h <- if (NROW(hand)) hand[hand$seq %in% u$rows, , drop = FALSE]
      if (NROW(h)) out <- c(out, paste(tr("Processed by hand:"), paste(h$a_number, collapse = ", ")))
      htmltools::htmlEscape(paste(out, collapse = "; "))
    }
    review_df <- function(sm, lg, hand = NULL) {
      lab <- attr(sm, "labels") %||% list()
      specs <- grep("^spec_[0-9]+$", names(sm), value = TRUE)
      b <- w$batch
      units <- lapply(seq_len(nrow(sm)), unit_of)
      thumbs <- vapply(units, function(u) {
        db_batw_thumb(lapply(u$rows, function(s) b$runs[[as.character(s)]]$summary$trace))
      }, "")
      df <- data.frame(htmltools::htmlEscape(db_txt(sm$serial)), sm$rows, sm$injections,
                       paste0(sm$prior_tests, ifelse(is.na(sm$prior_verdict), "", paste0(" \u00b7 ", sm$prior_verdict))),
                       stringsAsFactors = FALSE)
      names(df) <- c(tr("Serial number"), tr("Rows"), tr("Injections"), tr("Earlier tests"))
      for (k in specs) {
        p <- sm[[paste0(k, "_pass")]]
        col <- ifelse(is.na(p), "#757575", ifelse(p == "pass", "#2e7d32", "#c62828"))
        df[[as.character(lab[[k]] %||% k)]] <- ifelse(is.na(sm[[k]]), "", sprintf('<span style="color:%s;" data-pass="%s">%s</span>',
                                                                                 col, db_txt(p), htmltools::htmlEscape(sm[[k]])))
      }
      df[[tr("Automatic verdict")]] <- vapply(sm$auto_verdict, db_batw_verdict_html, "", lang = lg)
      df[[tr("Flags")]] <- vapply(seq_along(units), function(i) {
        db_batw_flags_html(units[[i]]$flags, lg, names(.db_batw_of(w$acks, units[[i]]$serial)))
      }, "")
      df[[tr("Trace")]] <- thumbs
      df[[tr("Decision")]] <- vapply(units, decision_text, "", hand = hand)
      df
    }
    step5_ui <- function() {
      tagList(
        uiOutput(ns("review_note")),
        DT::dataTableOutput(ns("review_table")),
        div(class = "lcqc-batw-acts",
            btn("r_open", "Open", "eye"), btn("r_workbench", "Open in workbench", "up-right-from-square"),
            btn("r_exclude", "Exclude...", "ban"), btn("r_ack", "Acknowledge...", "check-double"),
            btn("r_override", "Override verdict...", "hand"), btn("r_retest", "Retest reason...", "rotate"),
            btn("r_bp", "Run value...", "gauge"), btn("r_clear", "Clear decisions", "eraser")),
        if (!isTRUE(w$dry)) uiOutput(ns("save_panel"))
      )
    }
    output$review_note <- renderUI({
      sm <- summary_df()
      v <- sm$auto_verdict
      bl <- 0L
      for (i in seq_len(nrow(sm))) {
        u <- unit_of(i)
        f <- u$flags[db_flag_blocking(u$flags)]
        if (length(setdiff(f, names(.db_batw_of(w$acks, u$serial))))) bl <- bl + 1L
      }
      tags$p(sprintf(tr("%d columns: %d pass, %d fail, %d incomplete, %d not processed."), nrow(sm), sum(v %in% "pass"),
                     sum(v %in% "fail"), sum(v %in% "incomplete"), sum(is.na(v))),
             if (bl) tags$span(class = "lcqc-db-warn", " ",
                               sprintf(tr("%d columns have blocking flags not acknowledged: they get no certificate request."), bl)))
    })
    output$review_table <- DT::renderDataTable({
      sm <- summary_df()
      w$decisions
      w$acks
      w$retest
      # (a save from the workbench writes to the database: the rows processed by hand are read again)
      if (is.function(ud$lcqc_db_rev)) ud$lcqc_db_rev()
      db_dt(review_df(sm, lang(), hand_rows()), escape = FALSE, page_length = 50)
    })
    review_unit <- function() {
      i <- sel_rows("review_table")
      if (!length(i)) return(NULL)
      unit_of(i)
    }
    item_file <- function(u) {
      b <- isolate(w$batch)
      it <- b$items[b$items$seq %in% u$rows & b$items$state == "done", , drop = FALSE]
      if (!nrow(it)) {
        note(trp("This column has no analysis file: its processing failed."))
        return(NULL)
      }
      list(file = file.path(b$workdir %||% isolate(w$workdir), it$lcqc_file[1]), seq = it$seq[1])
    }
    observeEvent(input$r_open, {
      u <- review_unit()
      if (is.null(u)) return()
      f <- item_file(u)
      if (!is.null(f)) ud$lcqc_db_actions$open_stored(file = f$file)
    })
    observeEvent(input$r_workbench, {
      u <- review_unit()
      if (is.null(u)) return()
      f <- item_file(u)
      if (is.null(f)) return()
      db_modal_close(session)
      ud$lcqc_db_actions$open_in_workbench(file = f$file, batch = list(workdir = isolate(w$workdir), seq = f$seq,
                                                                       uid = isolate(w$batch)$uid))
    })
    for (k in c("exclude", "ack", "override", "retest", "bp")) local({
      kind <- k
      observeEvent(input[[paste0("r_", kind)]], {
        u <- review_unit()
        if (is.null(u)) return()
        if (kind %in% c("ack", "override", "retest") && is.na(u$serial)) return(note(trp("This row has no serial number."), "info"))
        if (identical(kind, "ack") && !any(db_flag_blocking(u$flags))) return(note(trp("This column has no blocking flag."), "info"))
        if (identical(kind, "retest") && !"retest" %in% sub(":.*$", "", u$flags)) {
          return(note(trp("This column was not tested before: no retest reason is needed."), "info"))
        }
        if (identical(kind, "override") && (is.na(u$auto_verdict) || identical(u$auto_verdict, "fail"))) {
          return(note(trp("This column has failed already: only a pass or an incomplete result can be set to fail."), "info"))
        }
        edit_open(kind, seq = u$rows, unit = u)
      })
    })
    observeEvent(input$r_clear, {
      u <- review_unit()
      if (is.null(u)) return()
      w$decisions <- Filter(function(d) !(isTRUE(d$seq %in% u$rows) || identical(d$serial, u$serial)), isolate(w$decisions))
      if (is.na(u$serial)) return(persist())
      ak <- isolate(w$acks)
      ak[[u$serial]] <- NULL
      w$acks <- ak
      rr <- isolate(w$retest)
      rr[[u$serial]] <- NULL
      w$retest <- rr
      persist()
    })

    # ---- saving ---------------------------------------------------------------------------------------------------------
    output$save_panel <- renderUI({
      pr <- w$problems
      need <- intersect(c("raw_duplicate", "blocked_lot", "test_mix_expired"), pr$code %||% character(0))
      lg <- lang()
      tagList(
        div(class = "lcqc-db-section",
            checkboxGroupInput(ns("langs"), tr("Certificate languages"), choices = DB_BATW_LANGS,
                               selected = isolate(w$langs), inline = TRUE)),
        if (!is.null(pr) && nrow(pr)) div(class = "lcqc-db-banner lcqc-db-banner-red", `data-problems` = nrow(pr),
          tags$strong(tr("The batch was not saved. Correct these rows and save again:")),
          tags$ul(lapply(seq_len(nrow(pr)), function(i) {
            tags$li(`data-code` = pr$code[i], paste0(if (!is.na(pr$seq[i])) paste0(tr("Row"), " ", pr$seq[i], ", "),
                                                    db_txt(pr$serial[i]), ": "),
                    db_lbl(lg, "batch_save", pr$code[i]), tags$span(class = "lcqc-db-muted", paste0(" (", pr$message[i], ")")))
          })),
          lapply(need, function(k) textAreaInput(ns(paste0("rs_", k)), paste0(tr("Reason"), ": ", db_lbl(lg, "batch_save", k), " *"),
                                                 width = "100%", rows = 2)))
      )
    })
    do_save <- function(request) {
      if (isTRUE(isolate(w$dry))) return(invisible(FALSE))
      if (!db_write_check(session)) return(invisible(FALSE))
      wd <- isolate(w$workdir)
      s <- isolate(w$settings)
      reasons <- isolate(w$reasons)
      for (k in c("raw_duplicate", "blocked_lot", "test_mix_expired")) {
        v <- db_val(input[[paste0("rs_", k)]])
        if (!is.na(v)) reasons[[k]] <- v
      }
      w$reasons <- reasons
      langs <- input$langs %||% isolate(w$langs)
      if (!length(langs)) langs <- "en"
      w$langs <- langs
      w$request <- isTRUE(request)
      persist()
      ins <- db_val(s$instrument)
      tm <- db_val(s$test_mix)
      args <- list(db = db(), batch = wd, instrument = if (is.na(ins)) NA else as.numeric(ins),
                   test_mix = if (is.na(tm)) NULL else as.numeric(tm), analyst = db_val(s$analyst) %|na|% NULL,
                   decisions = isolate(w$decisions), reasons = reasons, acks = isolate(w$acks),
                   retest_reasons = isolate(w$retest), request = isTRUE(request), langs = langs)
      bump()
      db_bg_job("batch_save", wd, "lcqc_db_batch_save", args, session = session, label = trp("Saving the batch"),
                on_done = function(res) {
                  w$problems <- NULL
                  w$saved <- res
                  db_rev_bump(session)
                  if (identical(res$status, "saved")) {
                    unlink(db_batw_review_path(wd))
                    w$step <- 6L
                  } else {
                    note(trp("The save was stopped. Resume it from the Batches page."), "info")
                  }
                  bump()
                },
                on_error = function(cnd) {
                  db_rev_bump(session)
                  bump()
                  if (inherits(cnd, "lcqc_batch_save") && identical(cnd$code, "problems") && is.data.frame(cnd$problems)) {
                    w$problems <- cnd$problems
                    return(invisible(NULL))
                  }
                  db_handle_condition(cnd, session, state_change = FALSE)
                })
      invisible(TRUE)
    }
    observeEvent(input$save, do_save(FALSE))
    observeEvent(input$save_req, do_save(TRUE))
    resume_save <- function(workdir) {
      if (!isTRUE(open_folder(workdir))) return(invisible(FALSE))
      do_save(isolate(w$request))
    }

    # ---- step 6: saved ----------------------------------------------------------------------------------------------------
    step6_ui <- function() {
      r <- w$saved
      lg <- lang()
      rq <- r$requests
      tagList(
        tags$h4(icon("circle-check", class = "lcqc-db-ok"), " ", sprintf(tr("Batch %s saved."), r$number)),
        tags$p(sprintf(tr("%d columns: %d pass, %d fail, %d incomplete; %d files excluded."), as.integer(r$n_columns),
                       as.integer(r$n_pass), as.integer(r$n_fail), as.integer(r$n_incomplete), as.integer(r$n_excluded))),
        if (is.data.frame(rq) && nrow(rq)) {
          df <- data.frame(db_txt(rq$serial), ifelse(is.na(rq$number), "", rq$number),
                           vapply(rq$problem, function(p) {
                             if (is.na(p)) return(tr("Requested"))
                             if (!is.null(DB_BATW_REQUEST_PROBLEMS[[p]])) return(tr(DB_BATW_REQUEST_PROBLEMS[[p]]))
                             l <- db_lbl(lg, "cert_rule", p)
                             if (identical(l, p)) db_lbl(lg, "batch_save", p) else l
                           }, "", USE.NAMES = FALSE), stringsAsFactors = FALSE)
          names(df) <- c(tr("Serial number"), tr("Certificate number"), tr("Request"))
          tagList(tags$h5(tags$strong(tr("Certificate requests"))), db_html_table(df))
        }
      )
    }
    observeEvent(input$show_batch, {
      id <- isolate(w$saved$batch_id)
      db_modal_close(session)
      ud$lcqc_db_actions$batch_show(id)
    })

    # ---- batch report ---------------------------------------------------------------------------------------------------
    output$report_dl <- downloadHandler(
      filename = function() {
        r <- isolate(w$saved)
        paste0(if (!is.null(r)) r$number else "batch-not-saved", "-", lang(), ".pdf")
      },
      content = function(file) {
        r <- isolate(w$saved)
        x <- if (!is.null(r)) lcqc::lcqc_db_batch(db(), r$batch_id) else isolate(w$batch)
        lcqc::lcqc_batch_report(x, file, lang = lang())
      })

    # (test hooks: the tables as data frames; DT sends its rows to the browser separately)
    ud$lcqc_batw$plan_df <- function(lg = "en") isolate(plan_df(w$plan, lg))
    ud$lcqc_batw$review_df <- function(lg = "en", hand = hand_rows()) isolate(review_df(summary_df(), lg, hand))
    ud$lcqc_batw$hand_rows <- hand_rows
    list(open_folder = open_folder, resume_save = resume_save, wizard = open_wizard)
  })
}
