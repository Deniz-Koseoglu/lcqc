# server_modules/db_server.R
#
# The Database tab shell (design/phase2_database_spec.md 3.4, 4.2): setup card when no database is configured,
# problem card when the configured one cannot be opened, banners for the read-only and warning states, the search
# box, the pills, the 30 s change poll, and the page modules (db_<page>_server(), found by name; see db_ui.R).
# Also the root-level pieces of the main window that belong to the shell: the database dot of the status bar
# (db_status_dot_server()) and the visibility of the header button "Save to database" (db_save_button_server(); its
# click and the Save dialog are WP4's db_save_server()).

# Page and label of a search hit kind (lcqc::lcqc_db_search()).
# Phase 3: a certificate number or verification code opens the card of the certificate's column (id = the
# document id; the Columns page maps it), a batch number the Batches page, a replicate group the Analyses page (id =
# batch_id / group_id). 6.10 names them certificate_number, batch_number and group_number: both spellings route.
db_search_page <- function(kind) {
  switch(kind, serial = "columns", lot = "lots", order_ref = "columns", return_ref = "columns",
         part_number = "products", hardware_lot = "columns", test_mix_lot = "registers",
         certificate = , certificate_number = , verify_code = "columns",
         batch = , batch_number = "batches", group = , group_number = "analyses", "columns")
}
db_kind_label <- function(kind) {
  switch(kind, serial = "Serial number", lot = "Lot", order_ref = "Order reference", return_ref = "Return reference",
         part_number = "Part number", hardware_lot = "Hardware lot", test_mix_lot = "Test-mix lot",
         certificate = , certificate_number = "Certificate number", verify_code = "Verification code",
         batch = , batch_number = "Batch number", group = , group_number = "Replicate group", kind)
}

# The form to open (or create) a database at a path: used in the setup card and in the "Choose another" dialog.
db_open_form <- function(ns, i18n, path = "") {
  tagList(
    textInput(ns("open_path"), i18n$t("Database file (lcqc.sqlite) or its folder"), value = path, width = "100%"),
    div(style = "display: flex; gap: 8px; flex-wrap: wrap;",
        shinyFiles::shinyFilesButton(ns("browse_db"), i18n$t("Browse..."), i18n$t("Choose the database file"),
                                     multiple = FALSE, icon = icon("folder-open")),
        actionButton(ns("open_go"), i18n$t("Open this database"), icon = icon("plug"), class = "btn-primary"),
        actionButton(ns("create_at"), i18n$t("Create a new database here"), icon = icon("plus"))),
    tags$p(style = "font-size: 12px; color: #777; margin-top: 6px;",
           i18n$t("On a network share, use the server path rather than a mapped drive letter, for example:"), " ",
           tags$code("\\\\server\\share\\LCQC\\lcqc.sqlite"))
  )
}

# The demo database (lcqc::lcqc_db_demo(): synthetic data that go with the example files of inst/examples, help page
# examples_help): its default folder (Documents/LCQC demo, or the user folder when Documents is synced to the cloud;
# NA when neither is known), what a folder holds (lcqc:::.lcqc_demo_where(): state "new", "demo", "other" - a database
# that is not a demo, never replaced - or "not_empty" - other files, never built there), and the block of the setup
# card that offers it.
db_demo_default_dir <- function() {
  p <- lcqc_db_default_path()
  if (is.na(p)) return(NA_character_)
  file.path(dirname(dirname(as.vector(p))), "LCQC demo")
}
db_demo_where <- function(path) {
  x <- lcqc:::.lcqc_demo_where(as.character(path %||% "")[1])
  list(state = x$state, file = x$file)
}
db_demo_block <- function(ns, tr, i18n) {
  tagList(
    tags$h5(tags$strong(tr("Try LCQC with the demo database")), db_help_icon("examples_help", i18n)),
    tags$p(tr("A database with a product, its test methods, three tested lots with certificates and control charts, and a new lot to test with the example files. All data are synthetic; your own database is not touched.")),
    actionButton(ns("demo"), tr("Open the demo database..."), icon = icon("graduation-cap")))
}

db_server <- function(id, sync, config, main_input, main_session = NULL, i18n) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    db_app_init(session, i18n = i18n, sync = sync)
    ud <- session$userData
    root <- if (!is.null(main_session)) main_session else session$rootScope()
    tr <- function(x) i18n$t(x)

    db_state <- reactive(ud$lcqc_db_state())
    has_db <- reactive(!is.null(ud$lcqc_db()))
    show_setup <- reactiveVal(FALSE)   # "Set up a database" pressed after "Work without a database"

    # The pages, or the setup / problem card
    observe({
      if (has_db()) {
        shinyjs::hide("setup_area")
        shinyjs::show("main_area")
      } else {
        shinyjs::show("setup_area")
        shinyjs::hide("main_area")
      }
    })

    output$setup_card <- renderUI({
      st <- db_state()
      state <- st$state %||% "none"
      if (has_db()) return(NULL)
      if (identical(state, "checking")) {
        return(div(class = "lcqc-db-card", icon("spinner", class = "fa-spin"), " ", tr("Connecting to the database...")))
      }
      if (identical(state, "no_driver")) {
        return(div(class = "lcqc-db-card",
                   tags$h4(icon("triangle-exclamation"), " ", tr("Database packages missing")),
                   tags$p(tr("The database needs the R packages DBI, RSQLite and jsonlite. Install them in R with:")),
                   tags$pre('install.packages(c("DBI", "RSQLite", "jsonlite"))'),
                   tags$p(tr("Everything else in LCQC works without them.")),
                   actionButton(ns("no_db"), tr("Work without a database"), icon = icon("ban"))))
      }
      if (identical(state, "none")) {
        if (identical(st$source, "user_none") && !show_setup()) {
          return(div(class = "lcqc-db-card",
                     tags$p(icon("circle-info"), " ", tr("LCQC is working without a database.")),
                     div(style = "display: flex; gap: 8px; flex-wrap: wrap;",
                         actionButton(ns("show_setup"), tr("Set up a database"), icon = icon("database")),
                         actionButton(ns("demo"), tr("Open the demo database..."), icon = icon("graduation-cap")))))
        }
        def <- lcqc_db_default_path()
        return(div(
          class = "lcqc-db-card", style = "max-width: 820px;",
          tags$h4(icon("database"), " ", tr("Set up the database")),
          tags$p(tr("LCQC can keep a database of your products, lots, columns and saved analyses, with their full history. Without one, LCQC works as before.")),
          tags$hr(),
          tags$h5(tags$strong(tr("Create in Documents"))),
          if (is.na(def)) tags$p(style = "color: #777;", tr("No default folder is known on this computer: choose a path below.")) else tagList(
            tags$p(tags$code(as.vector(def))),
            if (identical(attr(def, "reason"), "cloud"))
              tags$p(style = "color: #8a6d00;", tr("Your Documents folder is synced to the cloud, which can damage a database: it goes to your user folder instead.")),
            actionButton(ns("create_docs"), tr("Create the database"), icon = icon("plus"), class = "btn-success")),
          tags$hr(),
          tags$h5(tags$strong(tr("Open an existing database"))),
          db_open_form(ns, i18n, ""),
          tags$hr(),
          db_demo_block(ns, tr, i18n),
          tags$hr(),
          actionButton(ns("no_db"), tr("Work without a database"), icon = icon("ban"))
        ))
      }
      # a configured database that cannot be opened
      tx <- db_state_text(st, tr)
      div(class = "lcqc-db-card", style = "max-width: 820px;",
          tags$h4(icon("triangle-exclamation", style = "color: #c62828;"), " ", tx$title),
          tags$p(tx$text),
          if (!is.na(st$path %||% NA)) tags$p(tr("Path:"), " ", tags$code(st$path)),
          if (!is.na(st$moved_to %||% NA)) tags$p(tr("New place:"), " ", tags$code(st$moved_to)),
          div(style = "display: flex; gap: 8px; flex-wrap: wrap; margin-bottom: 10px;",
              actionButton(ns("retry"), tr("Retry"), icon = icon("rotate")),
              if (!is.na(st$moved_to %||% NA)) actionButton(ns("open_moved"), tr("Open the new database"), icon = icon("share")),
              if (identical(state, "missing")) actionButton(ns("create_here"), tr("Create a new empty database here"), icon = icon("plus")),
              if (state %in% c("corrupt", "missing")) actionButton(ns("restore_card"), tr("Restore..."), icon = icon("clock-rotate-left")),
              actionButton(ns("no_db"), tr("Work without a database"), icon = icon("ban"))),
          tags$h5(tags$strong(tr("Locate the database"))),
          db_open_form(ns, i18n, ""))
    })

    # Banners above the pages: read-only and warning states, the outbox, the backup reminder
    output$banner <- renderUI({
      st <- db_state()
      ud$lcqc_db_outbox_rev()
      db <- ud$lcqc_db()
      if (is.null(db)) return(NULL)
      tx <- db_state_text(st, tr)
      items <- list()
      btn <- function(id, label, icon_name, cls = "btn-default btn-sm") actionButton(ns(id), tr(label), icon = icon(icon_name), class = cls)
      if (!identical(tx$state, "ok") || isTRUE(db$readonly)) {
        acts <- switch(tx$state,
          upgrade = btn("go_settings", "Database settings", "gear"),
          corrupt = btn("go_settings", "Database settings", "gear"),
          moved = if (!is.na(st$moved_to %||% NA)) btn("open_moved", "Open the new database", "share"),
          different = tagList(btn("use_it", "Use it", "check"), btn("choose_other", "Choose another", "folder-open")),
          went_back = btn("continue_anyway", "Continue anyway", "triangle-exclamation", "btn-danger btn-sm"),
          single_pc = btn("single_pc", "This database is used from this PC only", "desktop"),
          NULL)
        col <- switch(tx$color, red = "red", amber = "amber", "grey")
        if (identical(tx$state, "went_back")) col <- "red"
        items[[length(items) + 1]] <- div(class = paste0("lcqc-db-banner lcqc-db-banner-", col),
                                          tags$strong(tx$title), " ", tx$text, acts)
      }
      if (identical(st$path_warning, "path_too_long")) {
        items[[length(items) + 1]] <- div(class = "lcqc-db-banner lcqc-db-banner-amber",
          tr("The database folder path is longer than 150 characters: archive file paths may exceed the Windows limit. Move the database to a shorter path."))
      }
      if (!isTRUE(db$readonly)) {
        n <- nrow(db_outbox_list(db))
        if (n > 0) {
          items[[length(items) + 1]] <- div(class = "lcqc-db-banner lcqc-db-banner-info",
            icon("inbox"), " ", sprintf(tr("%d analyses wait to be saved to the database."), n),
            btn("outbox_save", "Save now", "floppy-disk", "btn-primary btn-sm"))
        }
        meta <- st$meta %||% list()
        target <- as.character(unlist(meta$backup_target))
        it <- as.character(unlist(meta$it_backup))
        last <- suppressWarnings(as.Date(as.character(unlist(lcqc_prefs_get("backup_reminder_at")))[1]))
        due <- !length(last) || is.na(last) || as.numeric(Sys.Date() - last) >= 7
        if ((!length(target) || !nzchar(target[1])) && !identical(it[1], "1") && due) {
          items[[length(items) + 1]] <- div(class = "lcqc-db-banner lcqc-db-banner-info",
            icon("shield-halved"), " ",
            tr("No second backup is set up. We strongly recommend a backup target on another disk or server, or that IT backs up the database folder."),
            btn("go_settings", "Database settings", "gear"), btn("remind_later", "Remind me next week", "clock"))
        }
      }
      if (is.na(lcqc_data_dir())) {
        items[[length(items) + 1]] <- div(class = "lcqc-db-banner lcqc-db-banner-grey",
          tr("This computer has no LCQC data folder: preferences are kept only until LCQC is closed, and there is no outbox."))
      }
      if (!length(items)) return(NULL)
      tagList(items)
    })

    # ---- setup and problem actions ----
    shinyFiles::shinyFileChoose(input, "browse_db", roots = function() lcqc_roots(), session = session,
                                filetypes = c("sqlite", "db"))
    observeEvent(input$browse_db, {
      f <- tryCatch(shinyFiles::parseFilePaths(lcqc_roots(), input$browse_db), error = function(e) NULL)
      if (!is.null(f) && nrow(f)) updateTextInput(session, "open_path", value = as.character(f$datapath[1]))
    })
    open_path <- function() {
      p <- trimws(input$open_path %||% "")
      if (!nzchar(p)) {
        db_alert(session, db_tr(session)("Database"), db_tr(session)("Enter the path of the database file or its folder."), "warning")
        return(NULL)
      }
      p
    }
    observeEvent(input$open_go, {
      p <- open_path()
      if (is.null(p)) return()
      removeModal()
      db_app_connect(session, p, alert = TRUE, remember = TRUE, seen = NULL)
    })
    observeEvent(input$create_at, {
      p <- open_path()
      if (is.null(p)) return()
      removeModal()
      db_app_create(session, p)
    })
    observeEvent(input$create_docs, {
      def <- lcqc_db_default_path()
      if (!is.na(def)) db_app_create(session, as.vector(def))
    })
    observeEvent(input$create_here, {
      p <- isolate(db_state()$path)
      if (!is.na(p %||% NA)) db_app_create(session, p)
    })
    # Restore from the problem card (a damaged or missing database cannot be opened, so the Settings page is not
    # reachable): the snapshots of lcqc-backups next to it, or another snapshot file (spec 3.4, 3.5)
    restore_force <- reactiveVal(FALSE)
    restore_card_modal <- function() {
      p <- isolate(db_state()$path)
      d <- file.path(dirname(p %||% ""), "lcqc-backups")
      f <- if (!is.na(p %||% NA) && dir.exists(d)) list.files(d, pattern = "[.]sqlite$", full.names = TRUE) else character(0)
      f <- f[order(file.mtime(f), decreasing = TRUE)]
      db_modal(session, modalDialog(
        title = tr("Restore the database from a snapshot"), size = "l", easyClose = FALSE,
        tags$p(tr("The live database file is never overwritten: the snapshot becomes a new database file, which every computer uses from then on. Work saved after the snapshot was taken is not in it.")),
        if (length(f)) radioButtons(ns("rc_snap"), tr("Snapshot"), width = "100%",
                                    choices = stats::setNames(f, paste0(basename(f), " \u2014 ", format(file.mtime(f), "%Y-%m-%d %H:%M"))))
        else tags$p(class = "lcqc-db-muted", tr("No snapshot found in the backup folders.")),
        textInput(ns("rc_other"), tr("Or the path of another snapshot file"), width = "100%"),
        if (isTRUE(restore_force())) div(class = "lcqc-db-banner lcqc-db-banner-red",
                                         tags$strong(tr("This snapshot is of another database.")),
                                         checkboxInput(ns("rc_force"), tr("Restore it anyway (it replaces this database for every computer)"))),
        footer = tagList(modalButton(tr("Cancel")), actionButton(ns("rc_go"), tr("Restore"), icon = icon("clock-rotate-left"),
                                                                class = "btn-danger"))
      ), "restore")
    }
    observeEvent(input$restore_card, {
      restore_force(FALSE)
      restore_card_modal()
    })
    observeEvent(input$rc_go, {
      snap <- trimws(input$rc_other %||% "")
      if (!nzchar(snap)) snap <- input$rc_snap %||% ""
      if (!nzchar(snap)) return(db_alert(session, db_tr(session)("Database"), db_tr(session)("Choose the snapshot."), "warning"))
      p <- isolate(db_state()$path)
      force <- isTRUE(restore_force()) && isTRUE(input$rc_force)
      db_bg_task(function(path, snap, force) lcqc::lcqc_db_restore(path, snap, force = force)$path,
                 list(path = p, snap = snap, force = force), session = session,
                 label = db_tr(session)("Restoring the database..."),
                 on_done = function(new_path) db_app_connect(session, new_path, alert = TRUE, remember = TRUE, seen = NULL),
                 on_error = function(cnd) {
                   if (inherits(cnd, "lcqc_db_different") && !force) {
                     restore_force(TRUE)
                     restore_card_modal()
                   } else {
                     db_handle_condition(cnd, session, state_change = FALSE)
                   }
                 })
    })
    observeEvent(input$retry, {
      st <- isolate(db_state())
      if (!is.na(st$path %||% NA)) db_app_connect(session, st$path, alert = TRUE, remember = identical(st$source, "user"),
                                                  src = st$source)
    })
    observeEvent(input$open_moved, {
      mv <- isolate(db_state()$moved_to)
      if (!is.na(mv %||% NA)) db_app_connect(session, mv, alert = TRUE, remember = TRUE, seen = NULL)
    })
    observeEvent(input$no_db, {
      show_setup(FALSE)
      db_app_disconnect(session, no_database = TRUE)
    })
    observeEvent(input$show_setup, show_setup(TRUE))
    # The demo database: a folder (default Documents/LCQC demo); a new one is built in a background process
    # (lcqc::lcqc_db_demo(), about a minute) and opened; a demo already there is opened or built again (replaced); a
    # folder holding another database is refused. Opened like any database chosen here (remembered).
    observeEvent(input$demo, {
      d <- db_demo_default_dir()
      db_modal(session, modalDialog(
        title = tagList(tr("Open the demo database"), db_help_icon("examples_help", i18n)), easyClose = FALSE,
        tags$p(tr("LCQC builds the demo database in this folder and opens it (synthetic data; it takes about a minute). Its help (?) walks you through it: test a new lot with the example files, request and approve certificates, trends and exports.")),
        textInput(ns("demo_path"), tr("Folder of the demo database"), value = if (is.na(d)) "" else d, width = "100%"),
        uiOutput(ns("demo_found")),
        footer = uiOutput(ns("demo_footer"))), "demo")
    })
    output$demo_found <- renderUI({
      x <- db_demo_where(input$demo_path)
      switch(x$state,
        demo = div(class = "lcqc-db-banner lcqc-db-banner-info",
                   tr("A demo database is already in this folder: open it, or build it again to start afresh (the demo database there is replaced).")),
        other = div(class = "lcqc-db-banner lcqc-db-banner-amber",
                    tr("This folder holds a database that is not a demo database: choose another folder.")),
        not_empty = div(class = "lcqc-db-banner lcqc-db-banner-amber",
                        tr("This folder is not empty: the demo database is built only in a new or empty folder. Choose another folder.")),
        NULL)
    })
    output$demo_footer <- renderUI({
      x <- db_demo_where(input$demo_path)
      tagList(modalButton(tr("Cancel")),
              if (identical(x$state, "demo")) actionButton(ns("demo_open"), tr("Open it"), icon = icon("plug")),
              if (x$state %in% c("new", "demo"))
                actionButton(ns("demo_go"), tr(if (identical(x$state, "demo")) "Build again" else "Build and open"),
                             icon = icon("hammer"), class = "btn-success"))
    })
    observeEvent(input$demo_open, {
      x <- db_demo_where(input$demo_path)
      if (!identical(x$state, "demo")) return()
      db_modal_close(session)
      db_app_connect(session, x$file, alert = TRUE, remember = TRUE, seen = NULL)
    })
    observeEvent(input$demo_go, {
      x <- db_demo_where(input$demo_path)
      if (!x$state %in% c("new", "demo")) return()
      db_bg_task(function(path, overwrite) lcqc::lcqc_db_demo(path, overwrite = overwrite)$path,
                 list(path = x$file, overwrite = identical(x$state, "demo")), session = session,
                 label = db_tr(session)("Building the demo database (about a minute)..."),
                 on_done = function(f) db_app_connect(session, f, alert = TRUE, remember = TRUE, seen = NULL),
                 on_error = function(cnd) db_handle_condition(cnd, session, state_change = FALSE))
    })
    observeEvent(input$use_it, db_app_use_different(session))
    observeEvent(input$choose_other, {
      showModal(modalDialog(title = tr("Choose another database"), db_open_form(ns, i18n, ""),
                            footer = modalButton(tr("Cancel")), easyClose = TRUE))
    })
    observeEvent(input$continue_anyway, {
      shinyalert::shinyalert(
        tr("Continue anyway?"),
        tr("Changes saved before the database went back may have been lost. Continuing is recorded in the database history."),
        type = "warning", showCancelButton = TRUE, confirmButtonText = tr("Continue anyway"), cancelButtonText = tr("Cancel"),
        callbackR = function(ok) if (isTRUE(ok)) db_app_continue_anyway(session))
    })
    observeEvent(input$single_pc, db_app_single_pc(session, TRUE))
    observeEvent(input$go_settings, db_navigate("settings", session = session))
    observeEvent(input$remind_later, {
      lcqc_prefs_set("backup_reminder_at", format(Sys.Date()))
      ud$lcqc_db_outbox_rev(isolate(ud$lcqc_db_outbox_rev()) + 1L)   # (redraws the banners)
    })
    observeEvent(input$outbox_save, ud$lcqc_db_actions$save_outbox())

    # ---- search ----
    hits <- reactiveVal(NULL)
    run_search <- function(text) {
      text <- trimws(as.character(text %||% ""))
      if (!nzchar(text)) return(invisible(NULL))
      res <- db_call(lcqc::lcqc_db_search, text, session = session)
      if (is.null(res)) return(invisible(NULL))
      if (nrow(res) == 1L) {
        hits(NULL)
        db_navigate(db_search_page(res$kind[1]), kind = res$kind[1], id = res$id[1], label = res$label[1], session = session)
      } else {
        hits(list(text = text, rows = res))
      }
    }
    observeEvent(input$search_go, run_search(input$search))
    observeEvent(input$search_submit, run_search(input$search_submit))
    output$search_hits <- renderUI({
      h <- hits()
      if (is.null(h)) return(NULL)
      if (!nrow(h$rows)) return(tags$p(style = "color: #777;", tr("Nothing found for"), " ", tags$strong(h$text)))
      div(style = "margin-bottom: 8px;",
          tags$span(style = "color: #555;", tr("Found:")), " ",
          lapply(seq_len(nrow(h$rows)), function(i) {
            tags$button(type = "button", class = "btn btn-default btn-xs lcqc-db-hit",
                        onclick = sprintf("Shiny.setInputValue('%s', %d, {priority: 'event'});", ns("pick"), i),
                        tags$span(style = "color: #777;", tr(db_kind_label(h$rows$kind[i]))), " ", h$rows$label[i])
          }))
    })
    observeEvent(input$pick, {
      h <- hits()
      i <- as.integer(input$pick)
      if (is.null(h) || is.na(i) || i < 1 || i > nrow(h$rows)) return()
      hits(NULL)
      db_navigate(db_search_page(h$rows$kind[i]), kind = h$rows$kind[i], id = h$rows$id[i], label = h$rows$label[i],
                  session = session)
    })

    # ---- navigation (db_navigate(): from the search, the status dot, other pages and other tabs) ----
    observeEvent(ud$lcqc_db_nav(), {
      nav <- ud$lcqc_db_nav()
      if (!is.null(nav$page)) updateTabsetPanel(session, "page", selected = nav$page)
      updateTabsetPanel(root, "main_tabs", selected = "db")
    }, ignoreInit = TRUE)

    # ---- seeing other computers' changes ----
    db_poll_server(session, main_input)

    # ---- the pages ----
    # (a page server may return list(badge = reactive(<integer or NULL>)): the count in the title of a badge page)
    for (p in LCQC_DB_PAGES) local({
      page <- p$value
      srv <- db_page_fun(page, "server")
      if (is.function(srv)) {
        res <- srv(page, i18n = i18n, sync = sync, config = config, main_input = main_input, main_session = root,
                   active = reactive(identical(main_input$main_tabs, "db") && identical(input$page, page)))
        if (is.list(res) && is.function(res$badge)) {
          output[[paste0(page, "_badge")]] <- renderUI({
            n <- suppressWarnings(as.integer(res$badge()))
            if (!length(n) || is.na(n[1]) || n[1] <= 0L) return(NULL)
            tags$span(class = "badge lcqc-db-pill-badge", `data-count` = n[1], n[1])
          })
        }
      }
    })

    # ---- shared modules (LCQC_DB_SHARED, db_ui.R): called when defined ----
    for (s in LCQC_DB_SHARED) local({
      srv <- db_page_fun(s, "server")
      if (is.function(srv)) srv(s, i18n = i18n, sync = sync, config = config, main_input = main_input, main_session = root)
    })

    invisible(NULL)
  })
}

# The database dot of the status bar (uiOutput("db_dot") in ui_modules/status_bar_ui.R): green read and write, grey
# read-only, red offline or not usable, amber went back or another database; the state and reason on hover; a click
# opens Database > Settings. Nothing when no database is configured. Called in app.R with the root input/output.
db_status_dot_server <- function(input, output, session, i18n) {
  db_app_init(session)
  output$db_dot <- renderUI({
    st <- session$userData$lcqc_db_state()
    if (is.null(st) || isTRUE(st$state %in% c("none", "no_driver"))) return(NULL)  # (no_driver: the Database tab only)
    tx <- db_state_text(st, function(x) i18n$t(x))
    db <- session$userData$lcqc_db()
    color <- tx$color
    if (identical(color, "green") && !is.null(db) && isTRUE(db$readonly)) color <- "grey"
    col <- switch(color, green = "#2e7d32", red = "#c62828", amber = "#f0a500", "#9e9e9e")
    hover <- paste0(tx$title, ". ", tx$text, if (!is.na(st$path %||% NA)) paste0(" (", st$path, ")"))
    tags$a(href = "#", class = "lcqc-db-dot", title = hover,
           style = "margin-left: 10px; text-decoration: none; color: #555; font-weight: normal;",
           onclick = "Shiny.setInputValue('db_dot_click', Date.now(), {priority: 'event'}); return false;",
           if (identical(st$state, "checking")) icon("spinner", class = "fa-spin", style = paste0("color: ", col, ";"))
           else icon("circle", style = paste0("color: ", col, "; font-size: 0.8em;")),
           " ", i18n$t("Database"))
  })
  observeEvent(input$db_dot_click, db_navigate("settings", session = session))
}

# The header button "Save to database" (actionButton "db_save_button" in app.R, hidden at start): shown while a
# writable database (or, with a database configured, the outbox) is available; enabled once peak detection is done.
# Its click is handled by WP4's Save dialog (observeEvent(input$db_save_button, ...)).
db_save_button_server <- function(input, session, sync) {
  db_app_init(session)
  observe({
    if (db_save_available(session)) shinyjs::show("db_save_button") else shinyjs::hide("db_save_button")
    if (isTRUE(sync$peak_detection$completed)) shinyjs::enable("db_save_button") else shinyjs::disable("db_save_button")
  })
}
