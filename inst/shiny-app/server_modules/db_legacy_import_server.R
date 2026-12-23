# server_modules/db_legacy_import_server.R
#
# Import of analyses saved before the database (design/phase2_database_spec.md 2.7): choose .lcqc files (or a folder,
# searched recursively), review them (lcqc::lcqc_db_import_analyses(dry_run = TRUE): saved at / by, LCQC version,
# guessed serial (editable), state new / duplicate / damaged / newer format / outdated results, optional verdict),
# then import: each file is archived unchanged and recorded with origin 'import' in a short transaction of its own;
# unknown serials are imported unlinked (Analyses > Not linked only). The import runs in the background I/O process
# (utils/db_io.R): the archive copies never block the app.
#
#   db_legacy_import_server(input, output, session, i18n, io_fun = NULL)   root level (app.R, WP4 block). Sets the action
#       session$userData$lcqc_db_actions$import_analyses() (Database > Settings > Import analyses, Analyses page), and
#       for tests session$userData$lcqc_db_import_review(files) / lcqc_db_import_run().

db_legacy_import_server <- function(input, output, session, i18n, io_fun = NULL) {
  db_app_init(session)
  ud <- session$userData
  tr <- function(x) i18n$t(x)
  trs <- db_tr(session)
  if (is.null(io_fun)) io_fun <- db_io_job
  review <- reactiveVal(NULL)   # data.frame of the dry run, with the user's serials and verdicts
  files <- reactiveVal(character(0))

  ud$lcqc_db_actions$import_analyses <- function(...) {
    db <- shiny::isolate(ud$lcqc_db())
    if (is.null(db) || isTRUE(db$readonly)) {
      db_alert(session, trs("Import analyses"), trs("The database is not available for saving now."), "warning")
      return(invisible(FALSE))
    }
    review(NULL)
    files(character(0))
    showModal(modalDialog(
      title = tagList(icon("file-import"), " ", tr("Import analyses saved before the database")), size = "l", easyClose = FALSE,
      tags$p(style = "font-size: 12px; color: #555;",
             tr("Analysis files (.lcqc) saved with Save/load are archived unchanged and recorded in the history. The original files stay where they are. Imported analyses never change the status of a column already tested in LCQC.")),
      div(style = "display: flex; gap: 10px; align-items: flex-end; flex-wrap: wrap;",
          div(style = "flex: 1 1 300px;", fileInput("db_imp_files", tr("Analysis files (.lcqc)"), multiple = TRUE, accept = ".lcqc", width = "100%")),
          div(style = "flex: 1 1 300px;", textInput("db_imp_folder", tr("or a folder (searched with its subfolders)"), width = "100%")),
          actionButton("db_imp_review", tr("Review"), icon = icon("list-check"), style = "margin-bottom: 15px;")),
      uiOutput("db_imp_summary"),
      DT::DTOutput("db_imp_table"),
      footer = tagList(modalButton(tr("Close")), actionButton("db_imp_go", tr("Import"), icon = icon("file-import"), class = "btn-primary"))))
    invisible(TRUE)
  }

  do_review <- function(paths) {
    paths <- paths[!is.na(paths) & nzchar(paths)]
    if (!length(paths)) {
      db_alert(session, trs("Import analyses"), trs("Choose analysis files or a folder first."), "info")
      return(invisible(NULL))
    }
    r <- db_call(lcqc::lcqc_db_import_analyses, paths, dry_run = TRUE, session = session)
    if (is.null(r)) return(invisible(NULL))
    r$serial_given <- ifelse(is.na(r$serial), "", r$serial)
    r$verdict_given <- ifelse(is.na(r$verdict), "", r$verdict)
    files(r$file)
    review(r)
    invisible(r)
  }
  ud$lcqc_db_import_review <- function(paths) do_review(paths)

  observeEvent(input$db_imp_review, {
    paths <- character(0)
    up <- input$db_imp_files
    if (NROW(up)) {
      # (uploads get temporary names: copied under their own names, which the serial guess reads)
      d <- tempfile("lcqc_import_")
      dir.create(d)
      for (i in seq_len(nrow(up))) {
        sub <- file.path(d, i)
        dir.create(sub)
        dest <- file.path(sub, up$name[i])
        file.copy(up$datapath[i], dest)
        paths <- c(paths, dest)
      }
    }
    fo <- trimws(input$db_imp_folder %||% "")
    if (nzchar(fo)) paths <- c(paths, fo)
    do_review(paths)
  })

  state_label <- function(s, rs) {
    lab <- c(new = "new file", duplicate = "already in the database", damaged = "damaged", newer_format = "newer format",
             not_lcqc = "not an LCQC analysis", imported = "imported", failed = "import failed")
    out <- ifelse(s %in% names(lab), vapply(s, function(x) as.character(tr(lab[[x]] %||% x)), ""), s)
    ifelse(s == "new" & rs %in% "outdated", paste0(out, " (", tr("outdated results"), ")"), out)
  }
  output$db_imp_table <- DT::renderDT({
    r <- review()
    if (is.null(r)) return(NULL)
    d <- data.frame(file = basename(r$file), saved_at = substr(r$saved_at, 1, 16), saved_by = r$saved_by,
                    version = r$lcqc_version, serial = r$serial_given,
                    how = ifelse(is.na(r$how), "", r$how), state = state_label(r$state, r$results_status),
                    verdict = r$verdict_given, problem = ifelse(is.na(r$problem), "", r$problem), stringsAsFactors = FALSE)
    DT::datatable(d, rownames = FALSE, selection = "none",
                  colnames = c(tr("File"), tr("Saved at"), tr("Saved by"), "LCQC", tr("Serial number"), tr("Found by"),
                               tr("State"), tr("Verdict (pass / fail)"), tr("Problem")),
                  editable = list(target = "cell", disable = list(columns = c(0, 1, 2, 3, 5, 6, 8))),
                  options = list(dom = "tp", pageLength = 15, scrollX = TRUE))
  })
  observeEvent(input$db_imp_table_cell_edit, {
    e <- input$db_imp_table_cell_edit
    r <- review()
    if (is.null(r) || !NROW(e)) return()
    for (k in seq_len(nrow(e))) {
      i <- e$row[k]
      col <- e$col[k]
      v <- trimws(as.character(e$value[k]))
      if (col == 4) r$serial_given[i] <- v
      if (col == 7) r$verdict_given[i] <- if (tolower(v) %in% c("pass", "fail")) tolower(v) else ""
    }
    review(r)
  })
  output$db_imp_summary <- renderUI({
    r <- review()
    if (is.null(r)) return(NULL)
    n <- table(factor(r$state, levels = c("new", "duplicate", "damaged", "newer_format", "not_lcqc", "imported", "failed")))
    tags$p(sprintf(tr("%d files: %d new, %d already in the database, %d refused."), nrow(r), n[["new"]], n[["duplicate"]],
                   n[["damaged"]] + n[["newer_format"]] + n[["not_lcqc"]]),
           if (n[["imported"]] + n[["failed"]] > 0) tags$strong(sprintf(tr(" Imported: %d, failed: %d."), n[["imported"]], n[["failed"]])))
  })

  run_import <- function() {
    r <- shiny::isolate(review())
    db <- shiny::isolate(ud$lcqc_db())
    if (is.null(r) || is.null(db)) return(invisible(NULL))
    if (!any(r$state == "new")) {
      db_alert(session, trs("Import analyses"), trs("There is nothing new to import."), "info")
      return(invisible(NULL))
    }
    serials <- ifelse(r$serial_given == ifelse(is.na(r$serial), "", r$serial), NA_character_, r$serial_given)
    verdicts <- ifelse(nzchar(r$verdict_given), r$verdict_given, NA_character_)
    showModal(db_save_progress_modal(tr, tr("The analyses are archived and recorded...")))
    io_fun(function(db, files, serials, verdicts) lcqc::lcqc_db_import_analyses(db, files, serials = serials, verdicts = verdicts, dry_run = FALSE),
           args = list(db = db, files = r$file, serials = serials, verdicts = verdicts),
           timeout = getOption("lcqc.db_import_io_s", 60 + 20 * nrow(r)), label = "import", session = session,
           on_done = function(out) {
             out$serial_given <- ifelse(is.na(out$serial), "", out$serial)
             out$verdict_given <- ifelse(is.na(out$verdict), "", out$verdict)
             review(out)
             seq <- tryCatch(lcqc::lcqc_db_change_seq(db), error = function(e) NA)
             if (!is.na(seq)) lcqc_prefs_seen_set(db$uid, seq)
             db_rev_bump(session)
             removeModal()
             db_alert(session, trs("Import analyses"),
                      sprintf(trs("%d analyses imported, %d failed; %d imported without a column (Analyses > Not linked only)."),
                              sum(out$state == "imported"), sum(out$state == "failed"),
                              sum(out$state == "imported" & is.na(out$column_id))), "success")
             ud$lcqc_db_import_last <- out
           },
           on_timeout = function(cnd) { removeModal(); db_handle_condition(cnd, session, state_change = FALSE) },
           on_error = function(cnd) { removeModal(); db_handle_condition(cnd, session) })
    invisible(TRUE)
  }
  ud$lcqc_db_import_run <- run_import
  observeEvent(input$db_imp_go, run_import())
  invisible(NULL)
}
