# server_modules/db_settings_server.R
#
# Database > Settings (design/phase2_database_spec.md 1.6, 3.2-3.7, 4.10).
#   The database:  path, state, name and identity, schema, restored-from note, file and archive size, counts, last
#                  daily snapshot and its lock time (amber above 3 s, with the scheduled-task advice), last second
#                  backup, last check, lock probe (Test again), path and cloud warnings; Change... (open another),
#                  Create new database here..., Upgrade (when needed), Copy and use the copy... (lcqc_db_move()).
#   Backups:       second backup target (another disk or server), interval, "IT backs up this folder"
#                  (lcqc_db_backup_settings()); Back up now (lcqc_db_backup(), lock time shown); Restore... (snapshot
#                  list; in this folder (default) or into a new folder after the loss of the disk; a snapshot of
#                  another database only after an explicit "restore it anyway").
#   Checks:        quick / full / deep (lcqc_db_check()), with the latest results.
#   Outbox:        the analyses waiting to be saved (Save, Discard).
#   This computer: your name in records, "This database is used from this PC only" (after a failed lock probe),
#                  Continue anyway (went_back), Import analyses... (WP4), Disconnect.
# Long tasks (backup, check, restore, move, upgrade) run in their own background R process (db_bg_task()).

# The help text of the database path (3.3, 3.7).
DB_PATH_HELP <- "The database file lcqc.sqlite, or the folder that holds it. On a network share use the server path (\\\\server\\share\\LCQC\\lcqc.sqlite) rather than a mapped drive letter; keep the folder path under 150 characters; never a OneDrive, Dropbox, Google Drive, iCloud or Box folder. Every user needs Modify rights on the folder."

db_settings_server <- function(id, i18n, sync, config, main_input, main_session = NULL, active = reactive(TRUE), ...) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    ud <- session$userData
    db_app_init(session)
    tr <- function(x) i18n$t(x)
    trp <- db_tr(session)
    has_db <- reactive(!is.null(ud$lcqc_db()))
    rev <- reactive(ud$lcqc_db_rev())
    wb <- function(id, label, icon_name, cls = "btn-default btn-sm") db_write_button(ns(id), label, icon_name, session, tr, class = cls)
    notify <- function(text) {
      tryCatch(showNotification(text, duration = 8, session = session), error = function(e) NULL)
      ud$lcqc_db_last_note <- text
    }
    last <- reactiveValues(backup = NULL, check = NULL, restore_force = FALSE, restore_msg = NULL, snaps = NULL)
    output$help <- renderUI(db_help_icon("db_admin_help", i18n))
    output$ro_note <- renderUI(db_readonly_note(session, tr))

    info <- reactive({
      req(active(), has_db())
      rev()
      # (the snapshot folders, possibly on another server, are listed only for Restore..., in the I/O process: 3.3)
      db_call(lcqc::lcqc_db_info, snapshots = FALSE, session = session, alert = FALSE)
    })
    db_now <- function() isolate(ud$lcqc_db())

    # ==== the database ====
    output$info <- renderUI({
      x <- info()
      st <- ud$lcqc_db_state()
      db <- ud$lcqc_db()
      req(!is.null(x), !is.null(db))
      m <- x$meta
      tx <- db_state_text(st, tr)
      col <- switch(tx$color, green = "#2e7d32", red = "#c62828", amber = "#f0a500", "#757575")
      if (isTRUE(db$readonly) && identical(tx$color, "green")) col <- "#757575"
      app_schema <- tryCatch(lcqc:::LCQC_DB_SCHEMA, error = function(e) NA)
      lock_ms <- suppressWarnings(as.numeric(m$last_snapshot_lock_ms %||% NA))
      probe <- st$lock_probe
      kv <- function(k, ...) tagList(tags$span(k), tags$span(...))
      tagList(
        tags$h4(icon("database"), " ", tr("The database")),
        div(class = "lcqc-db-kv",
            kv(tr("Path"), tags$code(x$path)),
            kv(tr("State"), tags$span(class = "lcqc-db-badge", style = paste0("background:", col, ";"), tx$title), " ", tx$text),
            kv(tr("Name"), db_txt(x$name)),
            kv(tr("Identity"), tags$code(db_txt(x$uid))),
            kv(tr("Schema"), paste0(db_txt(x$schema), " (", tr("this LCQC:"), " ", app_schema, ")")),
            if (!is.null(m$restored_from_uid)) kv(tr("Restored"), paste0(db_fmt_time(m$restored_at), " ", tr("from"), " ",
                                                                         db_txt(m$restored_from_snapshot))),
            kv(tr("File size"), db_fmt_bytes(x$file_size)),
            kv(tr("Archive"), if (!isTRUE(x$archive$exists)) tags$span(class = "lcqc-db-err", tr("The archive folder is missing:"), " ", tags$code(x$archive$dir))
               else paste0(x$archive$files, " ", tr("files"), ", ", db_fmt_bytes(x$archive$bytes))),
            kv(tr("Records"), sprintf(tr("%s products, %s lots, %s columns, %s analyses, %s events"), x$counts$products,
                                      x$counts$lots, x$counts$columns, x$counts$analyses, x$counts$events)),
            kv(tr("Last daily snapshot"), if (is.null(m$last_snapshot)) tr("none yet") else tagList(
              db_txt(m$last_snapshot), if (!is.na(lock_ms)) tagList(" \u00b7 ", tr("database held for"), " ",
                tags$span(class = if (lock_ms > 3000) "lcqc-db-warn" else NULL, sprintf("%.1f s", lock_ms / 1000))))),
            kv(tr("Last second backup"), if (is.null(m$last_external_backup)) tr("none yet") else db_fmt_time(m$last_external_backup)),
            kv(tr("Last check"), if (is.null(m$last_check)) tr("none yet") else paste0(
              db_fmt_time(m$last_check), " (", m$last_check_scope %||% "", "), ", m$last_check_problems %||% "0", " ", tr("problems"))),
            kv(tr("Lock probe"), if (is.null(probe)) tr("not run") else if (isTRUE(probe$ok))
              tags$span(class = "lcqc-db-ok", "\u2713 ", tr("file locking works in this folder (a basic check only)"))
              else tags$span(class = "lcqc-db-err", "\u2717 ", tr("file locking failed in this folder"), " ", db_txt(probe$detail)),
              " ", actionLink(ns("probe"), tr("Test again")))),
        if (!is.na(lock_ms) && lock_ms > 3000) div(class = "lcqc-db-banner lcqc-db-banner-amber", style = "margin-top: 8px;",
          tr("The daily snapshot held the database for more than 3 seconds. Other computers wait that long to save. Ask IT to run the backup as a scheduled task on the file server:"),
          tags$pre(style = "margin: 6px 0 0 0;", sprintf('Rscript -e "lcqc::lcqc_db_backup(lcqc::lcqc_db_open(\'%s\'))"', x$path))),
        if (identical(st$path_warning, "path_too_long")) div(class = "lcqc-db-banner lcqc-db-banner-amber",
          tr("The database folder path is longer than 150 characters: archive file paths may exceed the Windows limit. Move the database to a shorter path.")),
        if (isTRUE(st$cloud)) div(class = "lcqc-db-banner lcqc-db-banner-amber",
          tr("The database is in a cloud-sync folder (OneDrive, Dropbox, Google Drive, iCloud or Box). Sync software can damage it: move it to a local or network folder (Settings > Copy and use the copy).")),
        div(class = "lcqc-db-toolbar", style = "margin-top: 10px;",
            actionButton(ns("change"), tr("Change..."), icon = icon("folder-open"), class = "btn-default btn-sm"),
            actionButton(ns("create"), tr("Create new database here..."), icon = icon("plus"), class = "btn-default btn-sm"),
            if (identical(st$state, "upgrade") || identical(db$readonly_reason, "upgrade"))
              actionButton(ns("upgrade"), tr("Upgrade the database"), icon = icon("circle-up"), class = "btn-warning btn-sm"),
            wb("move", tr("Copy and use the copy..."), "copy"))
      )
    })

    # ---- lock probe again ----
    observeEvent(input$probe, {
      db <- db_now()
      if (is.null(db)) return()
      db_io_job(function(dir) lcqc::lcqc_db_lock_probe(dir), list(dir = db$dir), timeout = 20, label = "lock probe",
                session = session,
                on_done = function(p) {
                  .db_app_cache$probe[[db$dir]] <- p
                  db_state_set(session, isolate(ud$lcqc_db_state())$state, lock_probe = p, keep = TRUE)
                  notify(if (isTRUE(p$ok)) trp("File locking works in this folder.") else trp("File locking failed in this folder."))
                },
                on_timeout = function(cnd) db_handle_condition(cnd, session, state_change = FALSE),
                on_error = function(cnd) db_handle_condition(cnd, session, state_change = FALSE))
    })

    # ---- change / create (the open form of the shell) ----
    shinyFiles::shinyFileChoose(input, "browse_db", roots = function() lcqc_roots(), session = session,
                                filetypes = c("sqlite", "db"))
    observeEvent(input$browse_db, {
      f <- tryCatch(shinyFiles::parseFilePaths(lcqc_roots(), input$browse_db), error = function(e) NULL)
      if (!is.null(f) && nrow(f)) updateTextInput(session, "open_path", value = as.character(f$datapath[1]))
    })
    observeEvent(input$change, {
      db_modal(session, modalDialog(title = trp("Open another database"), db_open_form(ns, i18n, ""), easyClose = TRUE,
                                    footer = modalButton(trp("Cancel"))), "change")
    })
    observeEvent(input$create, {
      db_modal(session, modalDialog(title = trp("Create a new database"), easyClose = TRUE,
                                    textInput(ns("open_path"), tagList(trp("Database file (lcqc.sqlite) or its folder"), " ",
                                                                      input_help(content = trp(DB_PATH_HELP), title = trp("Path"))), width = "100%"),
                                    textInput(ns("create_name"), trp("Name of the database (shown on reports)"), width = "100%"),
                                    tags$p(class = "lcqc-db-muted", trp("A database is never created in a cloud-sync folder. On a network share, use the server path rather than a mapped drive letter.")),
                                    footer = tagList(modalButton(trp("Cancel")), actionButton(ns("create_at"), trp("Create"), class = "btn-primary"))),
               "create")
    })
    open_path <- function() {
      p <- trimws(input$open_path %||% "")
      if (!nzchar(p)) {
        db_alert(session, trp("Database"), trp("Enter the path of the database file or its folder."), "warning")
        return(NULL)
      }
      p
    }
    observeEvent(input$open_go, {
      p <- open_path()
      if (is.null(p)) return()
      db_modal_close(session)
      db_app_connect(session, p, alert = TRUE, remember = TRUE, seen = NULL)
    })
    observeEvent(input$create_at, {
      p <- open_path()
      if (is.null(p)) return()
      db_modal_close(session)
      db_app_create(session, p, db_name = db_val(input$create_name) %|na|% NULL)
    })

    # ---- upgrade ----
    observeEvent(input$upgrade, {
      db_reason_modal(session, ns, "upgrade", trp("Upgrade the database"),
                      trp("A snapshot is made first. After the upgrade, computers with an older LCQC can only read the database: update LCQC on every computer."),
                      "upgrade_ok", trp("Upgrade the database"), tr = trp, reason = FALSE, ok_class = "btn-warning")
    })
    observeEvent(input$upgrade_ok, {
      db <- db_now()
      db_bg_task(function(db) { lcqc::lcqc_db_upgrade(db); db$path }, list(db = db), session = session,
                 label = trp("Upgrading the database..."),
                 on_done = function(path) {
                   notify(trp("The database was upgraded."))
                   db_app_connect(session, path, alert = TRUE, remember = identical(isolate(ud$lcqc_db_state())$source, "user"),
                                  src = isolate(ud$lcqc_db_state())$source)
                 },
                 on_error = function(cnd) db_handle_condition(cnd, session, state_change = FALSE))
    })

    # ---- copy and use the copy ----
    shinyFiles::shinyDirChoose(input, "browse_move", roots = function() lcqc_roots(), session = session)
    shinyFiles::shinyDirChoose(input, "browse_target", roots = function() lcqc_roots(), session = session)
    shinyFiles::shinyDirChoose(input, "browse_newdir", roots = function() lcqc_roots(), session = session)
    dir_from <- function(id, target) {
      observeEvent(input[[id]], {
        d <- tryCatch(shinyFiles::parseDirPath(lcqc_roots(), input[[id]]), error = function(e) character(0))
        if (length(d)) updateTextInput(session, target, value = as.character(d[1]))
      })
    }
    dir_from("browse_move", "move_dir")
    dir_from("browse_target", "bk_target")
    dir_from("browse_newdir", "rs_newdir")
    observeEvent(input$move, {
      db_modal(session, modalDialog(
        title = trp("Copy the database and use the copy"), easyClose = FALSE,
        tags$p(trp("The database and its archive are copied into a new, empty folder (for example on a network share when a second computer starts to use it). From then on, every computer uses the copy; the old database is marked as moved and opens read-only.")),
        textInput(ns("move_dir"), paste(trp("New folder"), "*"), width = "100%"),
        shinyFiles::shinyDirButton(ns("browse_move"), trp("Browse..."), trp("Choose the new folder")),
        footer = tagList(modalButton(trp("Cancel")), db_write_button(ns("move_ok"), trp("Copy and use the copy"), "copy",
                                                                     session, trp, class = "btn-primary"))
      ), "move")
    })
    observeEvent(input$move_ok, {
      d <- db_val(input$move_dir)
      if (is.na(d)) return(db_alert(session, trp("Database"), trp("Enter the new folder."), "warning"))
      db <- db_now()
      db_bg_task(function(db, dir) lcqc::lcqc_db_move(db, dir)$path, list(db = db, dir = d), session = session,
                 label = trp("Copying the database and its archive..."),
                 on_done = function(path) {
                   notify(paste(trp("The database now is:"), path))
                   db_app_connect(session, path, alert = TRUE, remember = TRUE)
                 },
                 on_error = function(cnd) db_handle_condition(cnd, session, state_change = FALSE))
    })

    # ==== backups ====
    output$backup <- renderUI({
      x <- info()
      req(!is.null(x))
      ud$lcqc_db()
      m <- x$meta
      every <- suppressWarnings(as.numeric(m$backup_every_days %||% 7))
      b <- last$backup
      tagList(
        tags$h4(icon("shield-halved"), " ", tr("Backups")),
        tags$p(class = "lcqc-db-muted", tr("A snapshot of the database is made every day by the first computer that opens it (14 daily and 12 monthly snapshots are kept in lcqc-backups next to it). We strongly recommend a second backup on another disk or server, or that IT backs up the database folder.")),
        div(class = "lcqc-db-filters",
            textInput(ns("bk_target"), tr("Second backup folder (another disk or server)"), value = db_txt(m$backup_target), width = "380px"),
            shinyFiles::shinyDirButton(ns("browse_target"), tr("Browse..."), tr("Choose the backup folder")),
            numericInput(ns("bk_every"), tr("Every (days)"), value = if (is.na(every)) 7 else every, min = 1, max = 365, width = "110px")),
        checkboxInput(ns("bk_it"), tr("IT backs up this folder"), value = identical(m$it_backup, "1")),
        div(class = "lcqc-db-toolbar",
            wb("bk_save", tr("Save the backup settings"), "floppy-disk", "btn-primary btn-sm"),
            actionButton(ns("bk_now"), tr("Back up now"), icon = icon("shield-halved"), class = "btn-default btn-sm"),
            actionButton(ns("restore"), tr("Restore..."), icon = icon("clock-rotate-left"), class = "btn-default btn-sm")),
        if (!is.null(b)) div(class = "lcqc-db-banner lcqc-db-banner-info",
                             icon("check"), " ", tr("Backup made:"), " ", tags$code(db_txt(b$file)), " \u00b7 ",
                             tr("database held for"), " ", sprintf("%.1f s", (b$lock_ms %||% NA) / 1000),
                             if (!is.null(b$archive)) paste0(" \u00b7 ", sprintf(tr("%s archive files copied"), b$archive$copied %||% 0))))
    })
    observeEvent(input$bk_save, {
      every <- suppressWarnings(as.numeric(input$bk_every))
      db_call(lcqc::lcqc_db_backup_settings, target = input$bk_target %||% "", every_days = if (is.na(every)) NULL else every,
              it_backup = isTRUE(input$bk_it), write = TRUE, session = session,
              success = function(ch) notify(trp("The backup settings were saved.")))
    })
    observeEvent(input$bk_now, {
      db <- db_now()
      target <- db_val(isolate(info())$meta$backup_target)
      db_bg_task(function(db, target) {
        r <- lcqc::lcqc_db_backup(db, target = if (is.na(target)) NULL else target)
        r$check <- NULL
        r
      }, list(db = db, target = target), session = session, label = trp("Backing up (waiting for a quiet moment first)..."),
      on_done = function(r) {
        last$backup <- r
        db_after_write(session)
        notify(trp("The backup was made."))
      }, on_error = function(cnd) db_handle_condition(cnd, session, state_change = FALSE))
    })

    # ---- restore ----
    restore_modal <- function() {
      s <- isolate(last$snaps)
      if (is.null(s)) s <- data.frame(file = character(), path = character(), kind = character(), size = numeric(),
                                      modified = as.POSIXct(character()))
      ch <- if (nrow(s)) stats::setNames(s$path, paste0(s$file, " \u2014 ", vapply(s$kind, function(k) db_code_text("snapshot_kind", k, trp), ""),
                                                        " \u2014 ", format(s$modified, "%Y-%m-%d %H:%M"), " \u2014 ",
                                                        vapply(s$size, db_fmt_bytes, ""))) else character(0)
      db_modal(session, modalDialog(
        title = trp("Restore the database from a snapshot"), size = "l", easyClose = FALSE,
        tags$p(trp("The live database file is never overwritten: the snapshot becomes a new database file, which every computer uses from then on. Work saved after the snapshot was taken is not in it.")),
        if (length(ch)) radioButtons(ns("rs_snap"), trp("Snapshot"), choices = ch, width = "100%")
        else tags$p(class = "lcqc-db-muted", trp("No snapshot found in the backup folders.")),
        textInput(ns("rs_other"), trp("Or the path of another snapshot file"), width = "100%"),
        radioButtons(ns("rs_mode"), trp("Where"), choiceValues = c("in_place", "copy"),
                     choiceNames = list(trp("In this folder, using the archive in place (after a bad edit or a damaged file)"),
                                        trp("Into a new, empty folder, copying the archive from the backup (after the loss of the disk)"))),
        conditionalPanel(sprintf("input['%s'] == 'copy'", ns("rs_mode")),
                         textInput(ns("rs_newdir"), trp("New folder"), width = "100%"),
                         shinyFiles::shinyDirButton(ns("browse_newdir"), trp("Browse..."), trp("Choose the new folder"))),
        uiOutput(ns("rs_force_ui")),
        footer = tagList(modalButton(trp("Cancel")), actionButton(ns("rs_go"), trp("Restore"), icon = icon("clock-rotate-left"),
                                                                  class = "btn-danger"))
      ), "restore")
    }
    observeEvent(input$restore, {
      last$restore_force <- FALSE
      last$restore_msg <- NULL
      last$snaps <- NULL
      db <- db_now()
      if (is.null(db)) return(restore_modal())
      (ud$lcqc_db_io_fun %||% db_io_job)(function(db) lcqc::lcqc_db_info(db, snapshots = TRUE)$snapshots, list(db = db),
        timeout = getOption("lcqc.db_io_get_s", 30), label = "snapshots", session = session,
        on_done = function(s) {
          last$snaps <- s
          restore_modal()
        },
        on_timeout = function(cnd) restore_modal(),
        on_error = function(cnd) restore_modal())
    })
    output$rs_force_ui <- renderUI({
      if (!isTRUE(last$restore_force)) return(NULL)
      div(class = "lcqc-db-banner lcqc-db-banner-red",
          tags$strong(tr("This snapshot is of another database.")), " ", last$restore_msg %||% "",
          checkboxInput(ns("rs_force"), tr("Restore it anyway (it replaces this database for every computer)")))
    })
    observeEvent(input$rs_go, {
      snap <- db_val(input$rs_other)
      if (is.na(snap)) snap <- db_val(input$rs_snap)
      if (is.na(snap)) return(db_alert(session, trp("Database"), trp("Choose the snapshot."), "warning"))
      mode <- input$rs_mode %||% "in_place"
      nd <- if (identical(mode, "copy")) db_val(input$rs_newdir) else NA_character_
      if (identical(mode, "copy") && is.na(nd)) return(db_alert(session, trp("Database"), trp("Enter the new folder."), "warning"))
      db <- db_now()
      force <- isTRUE(last$restore_force) && isTRUE(input$rs_force)
      db_bg_task(function(db, snap, mode, nd, force) {
        r <- lcqc::lcqc_db_restore(db, snap, archive = mode, new_dir = if (is.na(nd)) NULL else nd, force = force)
        list(path = r$path, check = attr(r, "check")$summary)
      }, list(db = db, snap = snap, mode = mode, nd = nd, force = force), session = session,
      label = trp("Restoring the database..."),
      on_done = function(r) {
        last$restore_force <- FALSE
        notify(paste(trp("The database was restored:"), r$path))
        db_app_connect(session, r$path, alert = TRUE, remember = TRUE, seen = NULL)
      },
      on_error = function(cnd) {
        if (inherits(cnd, "lcqc_db_different") && !force) {
          last$restore_force <- TRUE
          last$restore_msg <- trp("Its history does not continue this database's history.")
          restore_modal()
        } else {
          db_handle_condition(cnd, session, state_change = FALSE)
        }
      })
    })

    # ==== checks ====
    output$check <- renderUI({
      x <- info()
      req(!is.null(x))
      r <- last$check
      tagList(
        tags$h4(icon("list-check"), " ", tr("Integrity checks")),
        div(class = "lcqc-db-filters",
            radioButtons(ns("ck_scope"), NULL, inline = TRUE, choiceValues = c("quick", "full", "deep"),
                         choiceNames = list(tr("Quick (seconds)"), tr("Full (history chain and records)"),
                                            tr("Deep (also re-reads every archived analysis)"))),
            actionButton(ns("ck_go"), tr("Check"), icon = icon("list-check"), class = "btn-default btn-sm")),
        if (!is.null(r)) {
          sm <- r$summary
          df <- data.frame(sm$check, vapply(sm$status, function(s) as.character(db_badge("check_status", s, tr)), ""),
                           sm$n_errors, sm$n_warnings, sm$n_info, sprintf("%.1f", sm$seconds), stringsAsFactors = FALSE)
          names(df) <- c(tr("Check"), tr("Result"), tr("Errors"), tr("Warnings"), tr("Notes"), tr("Seconds"))
          pr <- r$problems
          tagList(
            tags$p(paste0(tr("Check run:"), " ", db_fmt_time(r$at), " (", r$scope, ")")),
            tags$table(class = "table table-condensed lcqc-db-table", tags$thead(tags$tr(lapply(names(df), tags$th))),
                       tags$tbody(lapply(seq_len(nrow(df)), function(i) tags$tr(lapply(seq_along(df), function(j)
                         tags$td(if (j == 2) HTML(df[i, j]) else df[i, j])))))),
            if (nrow(pr)) {
              p2 <- data.frame(pr$check, vapply(pr$severity, function(s) db_code_text("severity", s, tr), ""), db_txt(pr$object),
                               db_txt(pr$detail), stringsAsFactors = FALSE)
              names(p2) <- c(tr("Check"), tr("Severity"), tr("Object"), tr("Detail"))
              div(style = "max-height: 300px; overflow-y: auto;", db_html_table(p2))
            } else tags$p(class = "lcqc-db-ok", "\u2713 ", tr("No problems found.")))
        }
      )
    })
    observeEvent(input$ck_go, {
      db <- db_now()
      scope <- input$ck_scope %||% "quick"
      db_bg_task(function(db, scope) lcqc::lcqc_db_check(db, scope), list(db = db, scope = scope), session = session,
                 label = trp("Checking the database..."),
                 on_done = function(r) {
                   last$check <- r
                   if (isTRUE(r$logged)) db_after_write(session)
                 },
                 on_error = function(cnd) db_handle_condition(cnd, session, state_change = FALSE))
    })

    # ==== outbox ====
    output$outbox <- renderUI({
      req(has_db())
      ud$lcqc_db_outbox_rev()
      db <- ud$lcqc_db()
      o <- db_outbox_dir()
      tagList(
        tags$h4(icon("inbox"), " ", tr("Outbox")),
        if (is.na(o)) tags$p(class = "lcqc-db-muted", tr("This computer has no LCQC data folder: preferences are kept only until LCQC is closed, and there is no outbox."))
        else {
          x <- db_outbox_list()
          if (!nrow(x)) tags$p(class = "lcqc-db-muted", tr("No analyses wait to be saved."))
          else {
            ok <- vapply(seq_len(nrow(x)), function(i) db_outbox_accepts(x$db_uid[i], db), logical(1))
            act <- function(input_id, id, label) sprintf(
              "<a href='#' onclick=\"Shiny.setInputValue('%s', '%s', {priority: 'event'}); return false;\">%s</a>",
              ns(input_id), id, htmltools::htmlEscape(label))
            tags$table(class = "table table-condensed lcqc-db-table",
                       tags$thead(tags$tr(tags$th(tr("Kept on")), tags$th(tr("Serial number")), tags$th(tr("File")), tags$th(""), tags$th(""))),
                       tags$tbody(lapply(seq_len(nrow(x)), function(i) tags$tr(
                         tags$td(db_fmt_time(x$created_at[i])), tags$td(db_txt(x$serial[i])), tags$td(db_txt(x$name[i])),
                         tags$td(if (ok[i]) tr("for this database") else tags$span(class = "lcqc-db-warn", tr("for another database"))),
                         tags$td(HTML(paste(c(if (ok[i] && db_writable(session)) act("ob_save", x$id[i], tr("Save")),
                                              act("ob_discard", x$id[i], tr("Discard"))), collapse = " \u00b7 ")))))))
          }
        })
    })
    observeEvent(input$ob_save, ud$lcqc_db_actions$save_outbox(input$ob_save))
    observeEvent(input$ob_discard, {
      ud$lcqc_db_ob_discard <- input$ob_discard
      db_reason_modal(session, ns, "outbox_discard", trp("Discard this analysis?"),
                      trp("It is moved to the folder outbox/discarded and is not saved to the database."), "ob_discard_ok",
                      trp("Discard"), tr = trp, reason = FALSE, ok_class = "btn-danger")
    })
    observeEvent(input$ob_discard_ok, {
      db_outbox_discard(ud$lcqc_db_ob_discard, session = session)
      db_modal_close(session)
    })

    # ==== this computer ====
    output$pc <- renderUI({
      st <- ud$lcqc_db_state()
      req(has_db())
      me <- unlist(lcqc_prefs_get("display_name"))
      single <- isTRUE(as.logical(unlist(lcqc_prefs_get("single_pc", FALSE)))[1])
      probe_failed <- !is.null(st$lock_probe) && !isTRUE(st$lock_probe$ok)
      tagList(
        tags$h4(icon("desktop"), " ", tr("This computer")),
        div(class = "lcqc-db-filters",
            textInput(ns("pc_name"), tr("Your name in records"), value = if (length(me)) as.character(me[1]) else "", width = "260px"),
            actionButton(ns("pc_name_save"), tr("Save"), icon = icon("floppy-disk"), class = "btn-default btn-sm")),
        tags$p(class = "lcqc-db-muted", style = "font-size: 12px;", tr("Records also keep your Windows login and the computer name.")),
        if (probe_failed || single) checkboxInput(ns("pc_single"), tr("This database is used from this PC only"), value = single),
        if (identical(st$state, "went_back")) div(class = "lcqc-db-banner lcqc-db-banner-red",
          db_state_text(st, tr)$text, " ",
          actionButton(ns("pc_continue"), tr("Continue anyway"), icon = icon("triangle-exclamation"), class = "btn-danger btn-sm")),
        div(class = "lcqc-db-toolbar",
            actionButton(ns("pc_import_analyses"), tr("Import analyses..."), icon = icon("file-import"), class = "btn-default btn-sm"),
            actionButton(ns("pc_disconnect"), tr("Disconnect"), icon = icon("plug-circle-xmark"), class = "btn-default btn-sm"))
      )
    })
    observeEvent(input$pc_name_save, {
      nm <- db_val(input$pc_name)
      lcqc_prefs_set("display_name", if (is.na(nm)) NULL else nm)
      db <- db_now()
      if (!is.null(db)) {
        db$actor <- db_app_actor()
        ud$lcqc_db(db)
      }
      notify(trp("Your name was saved."))
    })
    observeEvent(input$pc_single, {
      cur <- isTRUE(as.logical(unlist(lcqc_prefs_get("single_pc", FALSE)))[1])
      if (!identical(cur, isTRUE(input$pc_single))) db_app_single_pc(session, isTRUE(input$pc_single))
    }, ignoreInit = TRUE)
    observeEvent(input$pc_continue, {
      db_reason_modal(session, ns, "continue_anyway", trp("Continue anyway?"),
                      trp("Changes saved before the database went back may have been lost. Continuing is recorded in the database history."),
                      "pc_continue_ok", trp("Continue anyway"), tr = trp, reason = FALSE, ok_class = "btn-danger")
    })
    observeEvent(input$pc_continue_ok, {
      db_modal_close(session)
      db_app_continue_anyway(session)
    })
    observeEvent(input$pc_import_analyses, {
      f <- ud$lcqc_db_actions$import_analyses
      if (is.function(f)) f() else db_alert(session, trp("Database"), trp("This action is not available yet."), "info")
    })
    observeEvent(input$pc_disconnect, {
      db_reason_modal(session, ns, "disconnect", trp("Disconnect from the database?"),
                      trp("LCQC then works without a database on this computer, until a database is set up again. The database itself is not changed."),
                      "pc_disconnect_ok", trp("Disconnect"), tr = trp, reason = FALSE)
    })
    observeEvent(input$pc_disconnect_ok, {
      db_modal_close(session)
      db_app_disconnect(session, no_database = TRUE)
    })
    invisible(NULL)
  })
}
