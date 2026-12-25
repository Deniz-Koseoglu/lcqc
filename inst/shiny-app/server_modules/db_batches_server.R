# server_modules/db_batches_server.R
#
# Database > Batches (design/phase3_certificates_spec.md 4.4, 4.5, 6.2, 6.6; WP5 unit U-BATCH).
#   * New batch... opens the wizard (utils/db_batch_wizard.R, nested module "wiz"; actions batch_wizard, job_show).
#   * Saved batches: lcqc_db_batches(db, lot, product, from, to, status) with number, date, lot, product, method
#     version, files, pass / fail / incomplete / excluded and status; a row opens its detail.
#   * Unsaved batches of this computer: the working folders under the preference batch_workdir (state.json): Open
#     (review or progress in the wizard), Resume save (a save that stopped), Unlock (lcqc_batch_unlock(): a lock left by
#     a crash or by another computer), Discard (deletes the folder; asks first).
#   * Detail (lcqc_db_batch()): header, items (file, serial, role, state, source, A- and G-numbers, flags with their
#     acknowledgements, reason), replicate groups, certificate requests, the batch report (PDF, in the language of the
#     app); Resume / Abandon (reason) for a batch left in "saving".
#   * Export for LIMS... (Phase 6, utils/db_lims_export.R): the batch's analyses as CSV / JSON / ANDI zip.
#   * Navigation: kind "batch" (search hits B-000012, id = batch_id) shows that batch; the action batch_show(id) does
#     the same from other pages.
# A database not yet upgraded to LCQC 1.4.0 shows the upgrade note only.

db_batches_server <- function(id, i18n, sync, config, main_input, main_session = NULL, active = reactive(TRUE), ...) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    ud <- session$userData
    db_app_init(session)
    tr <- function(x) i18n$t(x)
    trp <- db_tr(session)
    lang <- function() db_lang(session)
    has_db <- reactive(!is.null(ud$lcqc_db()))
    rev <- reactive(ud$lcqc_db_rev())
    folders_rev <- reactiveVal(0L)
    bump_folders <- function() folders_rev(isolate(folders_rev()) + 1L)
    ready <- reactive({
      ud$lcqc_db()
      db_p3_ready(session, tr)
    })
    upgrade <- reactive(identical(attr(ready(), "why"), "upgrade"))
    usable <- reactive(has_db() && !upgrade())

    wiz <- db_batw_server("wiz", i18n)
    acts <- ud$lcqc_db_actions
    acts$batch_show <- function(id, ...) {
      db_navigate("batches", kind = "batch", id = id, session = session)
      invisible(TRUE)
    }
    ud$lcqc_db_actions <- acts

    output$help <- renderUI(db_help_icon("db_batch_help", i18n))
    output$ro_note <- renderUI({
      if (!has_db()) return(NULL)
      if (upgrade()) return(db_p3_upgrade_note(tr))
      db_readonly_note(session, tr)
    })
    output$toolbar <- renderUI({
      req(usable())
      ud$lcqc_db()
      db_write_button(ns("new"), tr("New batch..."), "plus", session, tr, class = "btn-success btn-sm")
    })
    observeEvent(input$new, ud$lcqc_db_actions$batch_wizard())

    # ---- saved batches ------------------------------------------------------------------------------------------------
    output$filters <- renderUI({
      req(usable(), active())
      lg <- lang()
      lots <- db_call(lcqc::lcqc_db_list, "lot", include_inactive = TRUE, limit = 100000L, alert = FALSE, session = session)
      prods <- db_call(lcqc::lcqc_db_list, "product", include_inactive = TRUE, limit = 100000L, alert = FALSE, session = session)
      st <- c("saving", "saved", "abandoned")
      isolate(div(class = "lcqc-db-filters",
        selectizeInput(ns("f_lot"), tr("Lot"), choices = c(stats::setNames("", "\u2014"),
                       if (NROW(lots)) stats::setNames(as.character(lots$lot_id), lots$lot_number)),
                       selected = input$f_lot %||% "", width = "180px"),
        selectizeInput(ns("f_product"), tr("Product"), choices = c(stats::setNames("", "\u2014"),
                       if (NROW(prods)) stats::setNames(as.character(prods$product_id), prods$part_number)),
                       selected = input$f_product %||% "", width = "180px"),
        checkboxGroupInput(ns("f_status"), tr("Status"), inline = TRUE, choiceValues = st,
                           choiceNames = as.list(db_lbl(lg, "batch_status", st)), selected = input$f_status %||% st),
        db_date_input(ns("f_from"), tr("From"), value = input$f_from %||% NA, width = "130px"),
        db_date_input(ns("f_to"), tr("To"), value = input$f_to %||% NA, width = "130px")))
    })
    batches <- reactive({
      req(active(), usable())
      rev()
      st <- input$f_status %||% c("saving", "saved", "abandoned")
      if (!length(st)) return(NULL)
      d <- function(x) if (length(x) && !is.na(x)) format(as.Date(x)) else NULL
      db_call(lcqc::lcqc_db_batches, lot = db_val(input$f_lot) %|na|% NULL, product = db_val(input$f_product) %|na|% NULL,
              from = d(input$f_from), to = d(input$f_to), status = st, alert = FALSE, session = session)
    })
    output$table <- DT::renderDataTable({
      x <- batches()
      req(!is.null(x))
      lg <- lang()
      df <- data.frame(x$number, db_fmt_time(x$started_at), db_txt(x$lot_number), db_txt(x$part_number),
                       paste0(x$method_name, " v", x$version_no), x$n_files,
                       paste(x$n_pass, x$n_fail, x$n_incomplete, x$n_excluded, sep = " / "),
                       db_lbl(lg, "batch_status", x$status), stringsAsFactors = FALSE)
      names(df) <- c(tr("Batch number"), tr("Started"), tr("Lot"), tr("Product"), tr("Method version"), tr("Files"),
                     tr("Pass / fail / incomplete / excluded"), tr("Status"))
      db_dt(df)
    })
    sel <- reactiveVal(NULL)
    observeEvent(input$table_rows_selected, {
      x <- isolate(batches())
      i <- input$table_rows_selected
      if (length(i) && !is.null(x) && i[1] <= nrow(x)) sel(x$batch_id[i[1]])
    })
    observeEvent(ud$lcqc_db_nav(), {
      nav <- ud$lcqc_db_nav()
      if (identical(nav$page, "batches") && isTRUE(nav$kind %in% c("batch", "batch_number")) && length(nav$id) == 1L &&
          !is.na(nav$id)) sel(as.numeric(nav$id))
    }, ignoreInit = TRUE)

    # ---- unsaved batches of this computer --------------------------------------------------------------------------
    folders <- reactive({
      req(usable(), active())
      folders_rev()
      db_bg_jobs(session)
      rev()
      db_batw_folders()
    })
    output$folders <- renderUI({
      f <- folders()
      if (!nrow(f)) return(NULL)
      lg <- lang()
      a <- function(act, i, label, icon_name) {
        tags$button(type = "button", class = "btn btn-default btn-xs", `data-act` = act,
                    onclick = sprintf("Shiny.setInputValue('%s', '%s:%d', {priority: 'event'});", ns("folder_act"), act, i),
                    icon(icon_name), " ", tr(label))
      }
      rows <- lapply(seq_len(nrow(f)), function(i) {
        st <- if (isTRUE(f$saving[i])) tr("Save started") else db_lbl(lg, "batch_run_status", f$status[i])
        tags$tr(`data-workdir` = f$name[i],
                tags$td(db_fmt_time(f$updated[i])), tags$td(st),
                tags$td(if (is.na(f$n_total[i])) "" else paste0(f$n_done[i] %|na|% 0, "/", f$n_total[i])),
                tags$td(f$name[i]),
                tags$td(a("open", i, "Open", "eye"), " ",
                        if (isTRUE(f$saving[i])) a("save", i, "Resume save", "floppy-disk"), " ",
                        a("unlock", i, "Unlock", "lock-open"), " ", a("discard", i, "Discard", "trash")))
      })
      div(class = "lcqc-db-section",
          tags$h5(tags$strong(tr("Unsaved batches on this computer"))),
          tags$table(class = "table table-condensed lcqc-db-table",
                     tags$thead(tags$tr(tags$th(tr("Updated")), tags$th(tr("State")), tags$th(tr("Done")),
                                        tags$th(tr("Working folder")), tags$th(""))),
                     tags$tbody(rows)))
    })
    pending_discard <- reactiveVal(NULL)
    observeEvent(input$folder_act, {
      p <- strsplit(as.character(input$folder_act), ":", fixed = TRUE)[[1]]
      f <- isolate(folders())
      i <- suppressWarnings(as.integer(p[2]))
      if (is.na(i) || i > nrow(f)) return()
      wd <- f$workdir[i]
      switch(p[1],
        open = wiz$open_folder(wd),
        save = wiz$resume_save(wd),
        unlock = {
          r <- tryCatch(lcqc::lcqc_batch_unlock(wd), error = function(e) e)
          if (inherits(r, "condition")) db_handle_condition(r, session, state_change = FALSE) else
            db_alert(session, trp("Batches"), if (isTRUE(r)) trp("The lock was removed.") else trp("The folder had no lock."), "info")
          bump_folders()
        },
        discard = {
          pending_discard(wd)
          db_modal(session, modalDialog(
            title = tr("Discard this unsaved batch?"), easyClose = FALSE,
            tags$p(tr("Its working folder and its analysis files are deleted. Nothing saved in the database changes.")),
            if (isTRUE(f$saving[i])) tags$p(class = "lcqc-db-err",
              tr("Its save has started: the batch can then only be abandoned, not resumed.")),
            tags$p(tags$code(wd)),
            footer = tagList(modalButton(tr("Cancel")), actionButton(ns("discard_ok"), tr("Discard"), class = "btn-danger"))
          ), "batch_discard")
        })
    })
    observeEvent(input$discard_ok, {
      wd <- isolate(pending_discard())
      if (is.null(wd)) return()
      unlink(wd, recursive = TRUE)
      unlink(db_batw_review_path(wd))
      pending_discard(NULL)
      db_modal_close(session)
      bump_folders()
    })

    # ---- detail ---------------------------------------------------------------------------------------------------------
    detail <- reactive({
      id <- sel()
      req(!is.null(id), usable())
      rev()
      db_call(lcqc::lcqc_db_batch, id, session = session)
    })
    output$detail <- renderUI({
      x <- detail()
      req(x)
      lg <- lang()
      r <- x$run
      it <- x$items
      saving <- identical(r$status, "saving")
      flag_cell <- function(fl, ak) {
        f <- tryCatch(as.character(unlist(jsonlite::fromJSON(fl %|na|% "[]"))), error = function(e) character(0))
        a <- tryCatch(jsonlite::fromJSON(ak %|na|% "{}", simplifyVector = FALSE), error = function(e) list())
        HTML(db_batw_flags_html(f, lg, names(a)))
      }
      items <- if (nrow(it)) {
        df <- data.frame(it$seq, it$file_name, db_txt(it$serial_text), db_txt(it$role),
                         db_txt(it$state), db_txt(it$source), db_txt(it$a_number), db_txt(it$g_number),
                         stringsAsFactors = FALSE)
        df$flags <- lapply(seq_len(nrow(it)), function(i) list(flag_cell(it$flags[i], it$acks[i])))
        df$reason <- db_txt(it$reason)
        names(df) <- c("#", tr("File"), tr("Serial number"), tr("Role"), tr("State"), tr("Source"), tr("Analysis"),
                       tr("Replicate group"), tr("Flags"), tr("Reason"))
        div(style = "max-height: 420px; overflow-y: auto;", db_html_table(df))
      }
      groups <- if (nrow(x$groups)) {
        g <- x$groups
        df <- data.frame(g$g_number, db_txt(g$serial), g$n, db_lbl(lg, "auto_verdict", db_txt(g$auto_verdict)),
                         db_txt(g$verdict), stringsAsFactors = FALSE)
        names(df) <- c(tr("Replicate group"), tr("Serial number"), tr("Injections"), tr("Automatic verdict"), tr("Verdict"))
        tagList(tags$h5(tags$strong(tr("Replicate groups"))), db_html_table(df))
      }
      rq <- x$requests
      requests <- if (NROW(rq)) {
        ser <- it$serial_text[match(rq$column_id, it$column_id)]
        df <- data.frame(rq$number, db_txt(ser), db_lbl(lg, "request_status", rq$status), db_fmt_time(rq$requested_at),
                         stringsAsFactors = FALSE)
        names(df) <- c(tr("Certificate number"), tr("Serial number"), tr("Status"), tr("Requested"))
        tagList(tags$h5(tags$strong(tr("Certificate requests"))), db_html_table(df))
      }
      div(class = "lcqc-db-card lcqc-db-section", `data-batch` = r$number,
          tags$h4(icon("layer-group"), " ", r$number, " ", tags$small(db_lbl(lg, "batch_status", r$status))),
          div(class = "lcqc-db-kv",
              tags$span(tr("Started")), tags$span(db_fmt_time(r$started_at)),
              tags$span(tr("Method version")), tags$span(paste0(r$method_name, " v", r$version_no)),
              tags$span(tr("Lot")), tags$span(db_txt(r$lot_number)),
              tags$span(tr("Product")), tags$span(db_txt(r$part_number)),
              tags$span(tr("Instrument")), tags$span(db_txt(r$instrument)),
              tags$span(tr("Test mix")), tags$span(db_txt(r$test_mix_lot)),
              tags$span(tr("Analyst")), tags$span(db_txt(r$analyst)),
              tags$span(tr("Pass / fail / incomplete / excluded")),
              tags$span(paste(r$n_pass, r$n_fail, r$n_incomplete, r$n_excluded, sep = " / ")),
              if (!is.na(r$comment)) tagList(tags$span(tr("Comment")), tags$span(r$comment))),
          div(class = "lcqc-db-toolbar",
              if (identical(r$status, "saved")) downloadButton(ns("report_dl"), tr("Batch report"), class = "btn-default btn-sm"),
              # (Phase 6: the batch's analyses for a LIMS, utils/db_lims_export.R)
              if (any(!is.na(it$a_number))) db_lims_button(ns("lims"), tr),
              if (saving) tagList(
                db_write_button(ns("resume"), tr("Resume save"), "floppy-disk", session, tr, class = "btn-primary btn-sm"),
                db_write_button(ns("abandon"), tr("Abandon..."), "ban", session, tr, class = "btn-danger btn-sm"))),
          tags$h5(tags$strong(tr("Files"))), items, groups, requests)
    })
    db_lims_export_server(input, output, session, tr = tr, i18n = i18n, scopes = function() {
      x <- detail()
      n <- sum(!is.na(x$items$a_number))
      list(batch = db_lims_scope("batch", sprintf(tr("Every analysis of this batch (%d)"), n),
                                 filter = list(batch = as.numeric(x$run$batch_id)), n = n, ask_current = TRUE))
    }, stem = function() detail()$run$number)
    output$report_dl <- downloadHandler(
      filename = function() paste0(isolate(detail())$run$number, "-", lang(), ".pdf"),
      content = function(file) lcqc::lcqc_batch_report(isolate(detail()), file, lang = lang()))
    observeEvent(input$resume, {
      x <- isolate(detail())
      f <- isolate(folders())
      i <- match(x$run$uid, f$uid)
      if (is.na(i)) {
        return(db_alert(session, trp("Batches"),
                        trp("The working folder of this batch is not on this computer: resume it on the computer that ran it, or abandon it."),
                        "warning"))
      }
      wiz$resume_save(f$workdir[i])
    })
    observeEvent(input$abandon, {
      db_reason_modal(session, ns, "batch_abandon", tr("Abandon this batch?"),
                      tr("The columns saved before stay saved; the rest of the batch is not saved. The reason is recorded."),
                      "abandon_ok", tr("Abandon"), tr = tr, ok_class = "btn-danger")
    })
    observeEvent(input$abandon_ok, {
      reason <- db_val(input$reason)
      if (is.na(reason)) return(db_alert(session, trp("Batches"), trp("A reason is needed."), "warning"))
      x <- isolate(detail())
      db_call(lcqc::lcqc_db_batch_abandon, x$run$batch_id, reason = reason, write = TRUE, session = session,
              success = function(v) db_modal_close(session))
    })

    invisible(NULL)
  })
}
