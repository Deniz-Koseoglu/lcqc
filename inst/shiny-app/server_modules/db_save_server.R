# server_modules/db_save_server.R
#
# The header button "Save to database" and its dialog (design/phase2_database_spec.md 4.4, 2.4, 2.6, 3.6). Saving is a
# small state machine, so the app never waits for the network:
#   1. Shiny process: snapshot -> lcqc_results_bundle() -> temporary .lcqc with header$registry and
#      content$results_bundle -> lcqc::lcqc_analysis_summary() -> trace file;
#   2. background I/O process (utils/db_io.R): reachability check, lcqc::lcqc_archive_put() of the .lcqc, the trace and
#      the PDF report, with a time limit. On a time limit or an error the save goes to the outbox at once, with a
#      message;
#   3. Shiny process: one lcqc::lcqc_db_record() (one short write transaction).
# Before the click the dialog shows what lcqc::lcqc_db_record_check() says (same file saved before, same raw
# chromatogram under this or another column, suggested retest / re-processing, method match, column and lot problems,
# serial pattern) and the warnings that need a reason or a click.
#
#   db_save_server(id, sync, config, main_input, main_session, i18n, snapshot_fun = NULL, io_fun = NULL)
#     snapshot_fun  function() returning the analysis (lcqc_analysis_snapshot()); default: the session's
#                   lcqc_db_snapshot_fun (utils/db_link.R)
#     io_fun        the I/O job runner (default db_io_job; tests inject a slow or failing copy)
#   Also sets session$userData$lcqc_db_save_open(entry = NULL) (opens the dialog; an outbox entry prefills it) and the
#   action session$userData$lcqc_db_actions$save_outbox(entry_id = NULL).
#   Options: lcqc.db_save_io_s (time limit of the archive copy; default 20 s + 2 s per MB).

db_save_server <- function(id = "db_save", sync, config, main_input, main_session = NULL, i18n, snapshot_fun = NULL,
                           io_fun = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    root <- if (!is.null(main_session)) main_session else session$rootScope()
    db_app_init(root)
    link <- db_link_init(root)
    ud <- session$userData
    trs <- db_tr(root)
    tr <- function(x) i18n$t(x)
    if (is.null(io_fun)) io_fun <- db_io_job
    job <- new.env(parent = emptyenv())   # the save under way
    chk <- reactiveVal(NULL)              # lcqc_db_record_check() of the current form
    col <- reactiveVal(NULL)              # the column of the serial typed (lcqc_db_get row), or NULL
    serial_ok <- reactiveVal(FALSE)       # the tab-9 serial mismatch was answered
    dlg <- reactiveVal(0L)                # bumped when a dialog opens (its outputs depend on it)

    snap_fun <- function() {
      f <- snapshot_fun %||% ud$lcqc_db_snapshot_fun
      if (is.function(f)) f() else lcqc_analysis_snapshot(root, main_input, sync, db_current_settings(main_input, sync, i18n, root))
    }
    db_now <- function() shiny::isolate(ud$lcqc_db())
    alert <- function(text, type = "error") db_alert(root, trs("Save to database"), text, type)

    # ---- the file ----
    # Writes the analysis with header$registry (and its results bundle): the path of a temporary .lcqc.
    write_file <- function(snap, registry) {
      if (is.null(snap$content$results_bundle)) snap$content$results_bundle <- lcqc_results_bundle(snap)
      snap$header$registry <- registry
      f <- tempfile(pattern = "lcqc_save_", fileext = ".lcqc")
      lcqc_analysis_write(snap, f)
      f
    }
    summarise <- function(file) {
      a <- lcqc::lcqc_analysis_file_read(file)
      b <- a$content$results_bundle
      if (!is.list(b)) b <- lcqc::lcqc_results_bundle_legacy(a$content)
      list(header = a$header, summary = lcqc::lcqc_analysis_summary(b, a$header))
    }

    # ---- opening the dialog ----
    open_dialog <- function(entry = NULL) shiny::isolate(open_dialog_(entry))
    open_dialog_ <- function(entry = NULL) {
      job$entry <- entry
      job$snap <- NULL
      job$saving <- FALSE
      serial_ok(FALSE)
      db <- db_now()
      st <- shiny::isolate(ud$lcqc_db_state())
      writable <- !is.null(db) && !isTRUE(db$readonly)
      form <- if (!is.null(entry)) entry$form else list()
      if (is.null(entry)) {
        snap <- tryCatch(snap_fun(), error = function(e) e)
        if (inherits(snap, "error")) {
          alert(paste(trs("The analysis could not be prepared:"), conditionMessage(snap)))
          return(invisible(FALSE))
        }
        job$snap <- snap
        job$file <- tryCatch(write_file(snap, db_registry_header(root)), error = function(e) e)
      } else {
        job$file <- tempfile(pattern = "lcqc_outbox_", fileext = ".lcqc")
        file.copy(entry$lcqc, job$file, overwrite = TRUE)
      }
      if (inherits(job$file, "error")) {
        alert(paste(trs("The analysis could not be prepared:"), conditionMessage(job$file)))
        return(invisible(FALSE))
      }
      sm <- tryCatch(summarise(job$file), error = function(e) e)
      if (inherits(sm, "error")) {
        alert(paste(trs("The analysis could not be prepared:"), conditionMessage(sm)))
        return(invisible(FALSE))
      }
      job$header <- sm$header
      job$summary <- sm$summary
      # choices from the registers (only with an open database)
      ins <- if (!is.null(db)) db_call(lcqc::lcqc_db_list, "instrument", alert = FALSE, session = root)
      mixes <- if (!is.null(db)) db_call(lcqc::lcqc_db_list, "test_mix", alert = FALSE, session = root)
      ins_ch <- if (NROW(ins)) stats::setNames(as.character(ins$instrument_id), ins$name) else character(0)
      mix_ch <- if (NROW(mixes)) stats::setNames(as.character(mixes$test_mix_id),
        paste0(mixes$name, " \u00b7 ", tolower(trs("Lot")), " ", mixes$lot_number,
               ifelse(is.na(mixes$expires_on), "", paste0(", ", trs("exp."), " ", mixes$expires_on)),
               ifelse(as.logical(mixes$expired) %in% TRUE, paste0(" (", trs("expired"), ")"), ""))) else character(0)
      li <- shiny::isolate(link$instrument)
      ins_sel <- as.character(form$instrument_id %||% li$id %||% "")
      if (!is.null(li$choices) && is.null(form$instrument_id)) ins_sel <- ""
      mix_sel <- as.character(form$test_mix_id %||% unlist(lcqc_prefs_get("test_mix_id"))[1] %||% "")
      if (!mix_sel %in% mix_ch) mix_sel <- ""
      if (!ins_sel %in% ins_ch) ins_sel <- ""
      me <- as.character(unlist(lcqc_prefs_get("display_name"))[1] %||% (db$actor$name %||% NA))
      if (is.na(me)) me <- ""
      recent <- as.character(unlist(lcqc_prefs_get("analysts")))
      analysts <- unique(c(form$analyst, me, recent))
      analysts <- analysts[!is.na(analysts) & nzchar(analysts)]
      oper <- .db_txt1(db_link_get(root, "rep-tpars_oper"))
      oper_note <- if (!is.na(oper) && !oper %in% analysts[1]) sprintf(trs("The report's operator (tab 9) is %s."), oper)
      specs <- c(`N (USP)` = .db_txt1(main_input[["rep-spec_USP"]]), `N (TAN)` = .db_txt1(main_input[["rep-spec_TAN"]]),
                 Tf = .db_txt1(main_input[["rep-spec_Tf"]]), As = .db_txt1(main_input[["rep-spec_As"]]),
                 `S/N` = .db_txt1(main_input[["rep-spec_SN"]]))
      specs <- specs[!is.na(specs)]
      rep <- shiny::isolate(link$last_report_pdf)
      if (!is.null(entry)) rep <- if (length(entry$files)) list(path = entry$files[1], at = file.mtime(entry$files[1]))
      serial <- form$serial %||% shiny::isolate(link$serial) %||% {
        u <- shiny::isolate(link$unregistered)
        if (NROW(u)) u$serial[1] else ""
      }
      no_outbox <- is.na(db_outbox_dir())
      outbox_only <- !writable
      reason <- if (outbox_only) {
        tx <- db_state_text(st, trs)
        paste0(tx$title, ". ", trs("The analysis can be kept on this computer and saved to the database later."))
      }
      x <- list(serial = serial, verdict = form$verdict, purpose = form$purpose, comment = form$comment,
                analyst = form$analyst %||% analysts[1], analysts = analysts, oper_note = oper_note,
                instruments = ins_ch, instrument = ins_sel, test_mixes = mix_ch, test_mix = mix_sel,
                report = rep, attach = form$attach, results = db_save_results_table(job$summary), specs = specs,
                outbox_only = outbox_only, outbox_reason = reason, no_outbox = no_outbox, entry = entry$id,
                help = if (exists("db_help_icon", mode = "function")) tryCatch(db_help_icon("db_record_help", i18n), error = function(e) NULL))
      job$x <- x
      dlg(shiny::isolate(dlg()) + 1L)
      showModal(db_save_modal(ns, tr, x))
      refresh_column(serial)
      invisible(TRUE)
    }
    ud$lcqc_db_save_open <- function(entry = NULL) open_dialog(entry)

    observeEvent(main_input$db_save_button, {
      if (!db_link_configured(root)) {
        alert(trs("No database is open."), "warning")
        return()
      }
      open_dialog()
    }, ignoreInit = TRUE)

    # ---- the column and the dry run ----
    refresh_column <- function(serial) {
      serial <- trimws(as.character(serial %||% ""))
      db <- db_now()
      if (is.null(db) || !nzchar(serial)) {
        col(NULL)
      } else {
        r <- db_call(function(d, s) tryCatch(lcqc::lcqc_db_list(d, "column", filters = list(serial = s), include_inactive = TRUE),
                                             error = function(e) NULL), serial, alert = FALSE, session = root)
        col(if (NROW(r)) r[1, , drop = FALSE] else NULL)
      }
      run_check()
    }
    run_check <- function() {
      db <- db_now()
      if (is.null(db) || is.null(job$file)) { chk(NULL); return(invisible(NULL)) }
      c1 <- shiny::isolate(col())
      serial <- trimws(inp("serial", job$x$serial %||% ""))
      nc <- NULL
      prod <- inp("nc_product", job$entry$form$new_column$product)
      if (is.null(c1) && nzchar(serial) && !.db_blank(prod)) nc <- list(serial = serial, product = as.numeric(prod))
      r <- db_call(lcqc::lcqc_db_record_check, job$file, column = if (!is.null(c1)) as.numeric(c1$column_id),
                   summary = job$summary, new_column = nc, alert = FALSE, session = root)
      chk(r)
      invisible(r)
    }
    observeEvent(input$serial, {
      if (is.null(job$x)) return()
      refresh_column(input$serial)
    }, ignoreInit = TRUE)
    observeEvent(input$nc_product, run_check(), ignoreInit = TRUE)

    output$column_facts <- renderUI({
      dlg()
      c1 <- col()
      serial <- trimws(input$serial %||% job$x$serial %||% "")
      if (is.null(db_now())) return(NULL)
      if (!nzchar(serial)) return(tags$span(style = "color: #777;", tr("No column: the analysis is saved without a column.")))
      if (is.null(c1)) return(tags$span(style = "color: #8a6d00;", icon("circle-plus"), " ", tr("Unknown serial: the column is registered with the analysis.")))
      tags$span(paste(c(c1$part_number, if (!is.na(c1$lot_number)) paste(tolower(tr("Lot")), c1$lot_number),
                        paste0(tr("status:"), " ", db_rec_status_label(c1$status, tr),
                               " (", sprintf(tr("%d analyses"), as.integer(c1$n_analyses %||% 0L)), ")")),
                      collapse = " \u00b7 "))
    })

    output$new_column <- renderUI({
      dlg()
      c1 <- col()
      serial <- trimws(input$serial %||% job$x$serial %||% "")
      db <- db_now()
      if (is.null(db) || !is.null(c1) || !nzchar(serial)) return(NULL)
      prods <- db_call(lcqc::lcqc_db_list, "product", alert = FALSE, session = root)
      ch <- if (NROW(prods)) stats::setNames(as.character(prods$product_id), paste(prods$part_number, prods$name)) else character(0)
      sel <- shiny::isolate(input$nc_product) %||% job$entry$form$new_column$product
      if (is.null(sel) && NROW(prods)) {
        lines <- db_call(lcqc::lcqc_db_list, "product_line", alert = FALSE, session = root)
        hit <- if (NROW(lines)) tryCatch(lcqc::lcqc_pattern_find(serial, data.frame(line_id = lines$line_id, pattern = lines$serial_pattern)),
                                         error = function(e) NULL)
        if (NROW(hit)) {
          p <- prods[prods$line_id %in% hit$line_id[1], , drop = FALSE]
          if (NROW(p)) sel <- as.character(p$product_id[1])
        }
      }
      div(style = "display: flex; gap: 8px; flex-wrap: wrap; margin-top: 4px;",
          div(style = "flex: 1 1 220px;", selectInput(ns("nc_product"), tr("Product"), choices = c(stats::setNames("", tr("(choose)")), ch),
                                                      selected = sel %||% "", width = "100%")),
          div(style = "flex: 1 1 160px;", textInput(ns("nc_lot"), tr("Lot number"), value = job$entry$form$new_column$lot %||% "", width = "100%")),
          div(style = "flex: 0 0 150px;", dateInput(ns("nc_packed"), tr("Packed on"), value = job$entry$form$new_column$packed_on %||% Sys.Date())))
    })

    # relation choices: the suggestion of the dry run; an analysis opened from (or saved in) this session is a
    # re-processing (2.4)
    relation_choices <- reactive({
      dlg()
      r <- chk()
      ch <- c()
      label <- function(type, id) {
        a <- sprintf("A-%06d", as.integer(id))
        if (identical(type, "retest")) sprintf(tr("Retest of %s"), a) else sprintf(tr("Re-processing of %s"), a)
      }
      sel <- "none"
      o <- shiny::isolate(link$origin)
      s <- shiny::isolate(link$saved)
      if (!is.null(s)) { k <- paste0("reprocess:", s$analysis_id); ch[label("reprocess", s$analysis_id)] <- k; sel <- k }
      else if (!is.null(o)) { k <- paste0("reprocess:", o$analysis_id); ch[label("reprocess", o$analysis_id)] <- k; sel <- k }
      sr <- r$suggested_relation
      if (!is.null(sr)) {
        k <- paste0(sr$type, ":", sr$of)
        if (!k %in% ch) ch[label(sr$type, sr$of)] <- k
        if (identical(sel, "none")) sel <- k
      }
      f <- job$entry$form$relation
      if (!is.null(f) && nzchar(f)) {
        if (!f %in% ch && grepl("^(retest|reprocess):[0-9]+$", f)) ch[label(sub(":.*", "", f), sub(".*:", "", f))] <- f
        sel <- f
      }
      ch[tr("None")] <- "none"
      list(choices = ch, selected = sel)
    })
    output$relation <- renderUI({
      rc <- relation_choices()
      radioButtons(ns("relation"), NULL, choices = rc$choices, selected = rc$selected, inline = TRUE)
    })

    output$method <- renderUI({
      r <- chk()
      mv <- r$method_version
      if (is.null(mv)) return(tags$span(style = "color: #777;", tr("No approved method for this product.")))
      ok <- isTRUE(r$method_match)
      tags$span(paste0(mv$name, " v", mv$version_no, " (", tr("approved version"), ")  "),
                if (ok) tags$span(style = "color: #2e7d32;", icon("check"), " ", tr("settings match"))
                else tags$span(style = "color: #8a6d00;", icon("triangle-exclamation"), " ", tr("settings differ from the method")))
    })

    output$instrument_mark <- renderUI({
      dlg()
      li <- link$instrument
      sel <- input$instrument %||% job$x$instrument %||% ""
      if (!nzchar(sel)) return(NULL)
      if (!is.null(li$id) && identical(as.character(li$id), sel)) {
        if (identical(li$source, "metadata")) return(tags$div(style = "font-size: 11px; color: #2e7d32;", icon("check"), " ", tr("Instrument from the file")))
        if (identical(li$source, "remembered")) return(tags$div(class = "lcqc-db-instrument-unconfirmed", style = "font-size: 11px; color: #f0a500;",
                                                                icon("triangle-exclamation"), " ", tr("Instrument not confirmed")))
      }
      NULL
    })

    # ---- warnings (before the click) ----
    warn_state <- reactive({
      dlg()
      r <- chk()
      c1 <- col()
      w <- list()
      add <- function(level, text, need = NULL, refuse = FALSE, key = NULL) {
        w[[length(w) + 1L]] <<- list(level = level, text = text, need = need, refuse = refuse, key = key)
      }
      if (!is.null(r)) {
        if (!is.null(r$duplicate)) {
          d <- r$duplicate
          add("red", sprintf(tr("Already saved as %s (%s, %s, %s)."), d$a_number, d$serial %||% "-",
                             db_rec_verdict_label(d$verdict, tr), substr(d$saved_at %||% "", 1, 10)), refuse = TRUE, key = "duplicate")
        } else if (NROW(r$invalidated_duplicate)) {
          d <- r$invalidated_duplicate[1, ]
          add("info", sprintf(tr("This file was saved as %s and invalidated (%s): it is recorded again."), d$a_number, d$invalid_reason %||% ""))
        }
        other <- r$raw_duplicates[!(r$raw_duplicates$same_column %in% TRUE), , drop = FALSE]
        if (NROW(other)) add("red", sprintf(tr("This chromatogram is already saved for %s: a reason is needed to save it for this column too."),
                                         paste(unique(stats::na.omit(other$serial)), collapse = ", ")), need = "raw_duplicate")
        if ("shipped" %in% r$column_problems) add("red", tr("The column is shipped: mark it returned before saving a new analysis."), refuse = TRUE)
        if (any(c("scrapped", "void") %in% r$column_problems)) add("red", tr("The column is scrapped or void: no analyses can be saved for it."), refuse = TRUE)
        if (any(c("blocked", "parent_blocked") %in% r$lot_problems)) add("amber", tr("The column's lot is blocked: a reason is needed."), need = "blocked_lot")
        if ("closed" %in% r$lot_problems) add("info", tr("The column's lot is closed."))
        if (isTRUE(r$attention_risk) && !("shipped" %in% r$column_problems))
          add("amber", tr("The column was shipped before: this analysis can change its release basis (Attention)."))
        sp <- r$serial_pattern
        if (!is.null(sp) && !isTRUE(sp$ok)) {
          if (identical(sp$policy, "refuse")) add("red", sprintf(tr("The serial number does not match the pattern %s of its product line: refused."), sp$pattern), refuse = TRUE)
          else add("amber", sprintf(tr("The serial number does not match the pattern %s of its product line."), sp$pattern), need = "pattern")
        }
        if (!is.null(r$method_version) && isFALSE(r$method_match)) add("info", tr("The settings differ from the product's approved method."))
      }
      # manual peak edits that this LCQC version replays differently (tab 4; design/peak_editor_spec.md 3.4): refused until
      # they are applied again, the peaks detected again or the edits reset
      pe <- session$userData$lcqc_pe
      pe_block <- if (is.list(pe) && is.function(pe$save_block)) pe$save_block() else NULL
      if (!is.null(pe_block)) add("red", tr(pe_block), refuse = TRUE, key = "peak_edits")
      # expired test mix
      tm <- input$test_mix %||% job$x$test_mix %||% ""
      if (nzchar(tm) && grepl(paste0("(", trs("expired"), ")"), names(job$x$test_mixes)[match(tm, job$x$test_mixes)] %||% "", fixed = TRUE))
        add("amber", tr("The test mix has expired: a reason is needed."), need = "test_mix_expired")
      # instrument not confirmed
      li <- link$instrument
      if (!is.null(li) && identical(li$source, "remembered") && identical(as.character(li$id), input$instrument %||% job$x$instrument %||% ""))
        add("info", tr("The instrument was not found in the file: this computer's last instrument is preselected (not confirmed)."))
      # tab-9 serial
      rep_sn <- .db_txt1(db_link_get(root, "rep-tpars_sn"))
      serial <- .db_txt1(input$serial %||% job$x$serial)
      if (!is.na(serial) && !is.na(rep_sn) && !identical(lcqc::lcqc_key(rep_sn), lcqc::lcqc_key(serial)) && !serial_ok()) {
        add("amber", sprintf(tr("The report says %s, the analysis is saved for %s."), rep_sn, serial), need = "serial_click", key = "serial")
      }
      w
    })
    output$warnings <- renderUI({
      w <- warn_state()
      if (!length(w)) return(NULL)
      tagList(lapply(w, function(x) {
        div(class = paste0("lcqc-db-warn lcqc-db-warn-", x$level),
            icon(if (x$level == "info") "circle-info" else "triangle-exclamation"), " ", x$text,
            if (identical(x$need, "serial_click")) tagList(
              actionButton(ns("use_serial"), sprintf(tr("Use %s in the report"), trimws(input$serial %||% job$x$serial %||% "")), class = "btn-xs btn-primary"),
              actionButton(ns("keep_serial"), tr("Keep the report as it is"), class = "btn-xs")),
            if (identical(x$need, "pattern")) checkboxInput(ns("accept_pattern"), tr("Save it with this serial number anyway"),
                                                            value = isTRUE(job$x$accept_pattern)),
            if (isTRUE(x$need %in% c("raw_duplicate", "blocked_lot", "test_mix_expired")))
              textInput(ns(paste0("reason_", x$need)), tr("Reason"), value = job$x$reasons[[x$need]] %||% "", width = "100%"))
      }))
    })
    observeEvent(input$use_serial, {
      s <- trimws(input$serial %||% job$x$serial %||% "")
      if (nzchar(s)) db_link_update(root, "rep-tpars_sn", s)
      serial_ok(TRUE)
    })
    observeEvent(input$keep_serial, serial_ok(TRUE))

    output$status <- renderUI({
      m <- job_msg()
      if (is.null(m)) return(NULL)
      div(class = "lcqc-db-warn lcqc-db-warn-red", icon("circle-xmark"), " ", m)
    })
    job_msg <- reactiveVal(NULL)

    # ---- the form ----
    # (an input the browser has not sent yet has the value the dialog was opened with)
    inp <- function(id, default = NULL) {
      v <- shiny::isolate(input[[id]])
      if (is.null(v)) default else v
    }
    form_values <- function() {
      c1 <- shiny::isolate(col())
      x <- job$x %||% list()
      rel <- inp("relation", shiny::isolate(relation_choices())$selected %||% "none")
      reasons <- list()
      for (k in c("raw_duplicate", "blocked_lot", "test_mix_expired")) {
        v <- trimws(inp(paste0("reason_", k), ""))
        if (nzchar(v)) reasons[[k]] <- v
      }
      serial <- trimws(inp("serial", x$serial %||% ""))
      li <- shiny::isolate(link$instrument)
      ins <- inp("instrument", x$instrument %||% "")
      src <- if (!nzchar(ins)) NULL else if (!is.null(li$id) && identical(as.character(li$id), ins)) li$source else "chosen"
      mix <- inp("test_mix", x$test_mix %||% "")
      nc <- if (is.null(c1) && nzchar(serial)) list(serial = serial, product = inp("nc_product", job$entry$form$new_column$product),
                                                     lot = trimws(inp("nc_lot", job$entry$form$new_column$lot %||% "")),
                                                     packed_on = format(as.Date(inp("nc_packed", Sys.Date()))),
                                                     accept_pattern = isTRUE(inp("accept_pattern", FALSE)))
      list(serial = serial, column_id = if (!is.null(c1)) as.numeric(c1$column_id), new_column = nc,
           relation = rel, verdict = inp("verdict", x$verdict %||% "later"),
           purpose = inp("purpose", x$purpose %||% "column_test"), comment = inp("comment", x$comment %||% ""),
           analyst = inp("analyst", x$analyst %||% ""), instrument_id = if (nzchar(ins)) ins,
           instrument_source = src, test_mix_id = if (nzchar(mix)) mix,
           attach = isTRUE(inp("attach", !is.null(x$report) && !isFALSE(x$attach))), reasons = reasons,
           method_version_id = shiny::isolate(chk())$method_version$version_id)
    }
    # The dialog shown again (after an error): with what the user entered, not the values it was opened with.
    reshow_dialog <- function() {
      f <- form_values()
      x <- job$x
      x$serial <- f$serial
      x$verdict <- f$verdict
      x$purpose <- f$purpose
      x$comment <- f$comment
      if (nzchar(f$analyst %||% "")) {
        x$analyst <- f$analyst
        x$analysts <- unique(c(f$analyst, x$analysts))
      }
      x$instrument <- f$instrument_id %||% ""
      x$test_mix <- f$test_mix_id %||% ""
      x$attach <- f$attach
      x$reasons <- f$reasons
      x$accept_pattern <- isTRUE(f$new_column$accept_pattern)
      job$x <- x
      showModal(db_save_modal(ns, tr, x))
    }
    report_path <- function(form) {
      rep <- job$x$report
      if (isTRUE(form$attach) && !is.null(rep) && file.exists(rep$path)) rep$path else NULL
    }

    # ---- the outbox (3.6) ----
    to_outbox <- function(message = NULL) {
      form <- form_values()
      if (is.na(db_outbox_dir())) {
        # no outbox: the dialog again, with Download the .lcqc
        job$x$no_outbox <- TRUE
        job$x$outbox_only <- TRUE
        job$x$outbox_reason <- paste(c(message, trs("The analysis was not saved.")), collapse = " ")
        reshow_dialog()
        alert(trs("This computer has no LCQC data folder, so there is no outbox: download the analysis file and save it later."), "warning")
        return(invisible(NULL))
      }
      st <- shiny::isolate(ud$lcqc_db_state())
      db <- db_now()
      uid <- db_outbox_target_uid(db, st)
      file <- job$file
      if (is.null(job$entry) && !is.null(job$snap)) {
        reg <- db_registry_header(root, analysis_uid = tryCatch(lcqc::lcqc_db_new_uid(NULL), error = function(e) NULL), form = form_registry(form))
        file <- tryCatch(write_file(job$snap, reg), error = function(e) job$file)
      }
      id <- tryCatch(db_outbox_put(file, form = form, db_uid = uid, name = paste0(form$serial %||% "analysis", ".lcqc"),
                                   files = report_path(form) %||% character(0), session = root),
                     error = function(e) { alert(conditionMessage(e)); NULL })
      if (is.null(id)) return(invisible(NULL))
      if (!is.null(job$entry)) db_outbox_remove(job$entry$id, session = root)
      job$entry <- NULL
      removeModal()
      txt <- paste(c(message, trs("The analysis is kept on this computer (outbox) and can be saved when the database is available again (Database > Save now).")),
                   collapse = " ")
      db_alert(root, trs("Save to database"), txt, "warning")
      invisible(id)
    }
    observeEvent(input$to_outbox, to_outbox())

    output$download_lcqc <- downloadHandler(
      filename = function() paste0(trimws(input$serial %||% "") %||% "analysis", ".lcqc"),
      content = function(file) file.copy(job$file, file, overwrite = TRUE))

    form_registry <- function(form) {
      ins <- job$x$instruments
      mix <- job$x$test_mixes
      list(serial = form$serial, instrument = if (!is.null(form$instrument_id)) names(ins)[match(form$instrument_id, ins)],
           test_mix = if (!is.null(form$test_mix_id)) names(mix)[match(form$test_mix_id, mix)], analyst = form$analyst)
    }

    # ---- Save ----
    observeEvent(input$save, {
      if (isTRUE(job$saving)) return()
      job_msg(NULL)
      db <- db_now()
      if (is.null(db) || isTRUE(db$readonly)) { to_outbox(); return() }
      w <- shiny::isolate(warn_state())
      form <- form_values()
      if (any(vapply(w, function(x) isTRUE(x$refuse), logical(1)))) {
        job_msg(trs("This analysis cannot be saved: see the warnings above."))
        return()
      }
      for (x in w) {
        if (identical(x$need, "serial_click")) { job_msg(trs("Answer the warning about the report's serial number first.")); return() }
        if (identical(x$need, "pattern") && !isTRUE(form$new_column$accept_pattern)) {
          job_msg(trs("Confirm the serial number that does not match its pattern, or correct it.")); return()
        }
        if (isTRUE(x$need %in% c("raw_duplicate", "blocked_lot", "test_mix_expired")) && is.null(form$reasons[[x$need]])) {
          job_msg(trs("A reason is needed for the warnings above.")); return()
        }
      }
      if (!is.null(form$new_column) && .db_blank(form$new_column$product)) {
        job_msg(trs("Choose the product of the new column.")); return()
      }
      job$saving <- TRUE
      job$form <- form
      # 1. the final file (registry with the analysis uid), its summary and trace
      uid <- tryCatch(lcqc::lcqc_db_new_uid(db), error = function(e) NULL)
      file <- job$file
      if (is.null(job$entry) && !is.null(job$snap)) {
        reg <- db_registry_header(root, analysis_uid = uid, form = form_registry(form))
        file <- tryCatch(write_file(job$snap, reg), error = function(e) e)
        if (inherits(file, "error")) { job$saving <- FALSE; job_msg(conditionMessage(file)); return() }
      } else {
        uid <- tryCatch(lcqc::lcqc_analysis_file_read(file)$header$registry$analysis_uid, error = function(e) NULL) %||% uid
      }
      sm <- tryCatch(summarise(file), error = function(e) e)
      if (inherits(sm, "error")) { job$saving <- FALSE; job_msg(conditionMessage(sm)); return() }
      job$final <- file
      job$final_summary <- sm$summary
      job$uid <- uid
      trace <- NULL
      if (!is.null(sm$summary$trace) && isTRUE(sm$summary$trace$n > 0)) {
        trace <- tempfile(fileext = ".trace")
        lcqc::lcqc_trace_write(sm$summary$trace, trace)
      }
      pdf <- report_path(form)
      showModal(db_save_progress_modal(tr, tr("The analysis is copied into the database archive...")))
      mb <- sum(file.size(c(file, trace, pdf)), na.rm = TRUE) / 1e6
      limit <- getOption("lcqc.db_save_io_s", 20 + 2 * mb)
      # 2. the archive copy in the background process
      io_fun(function(db, file, trace, pdf) {
        if (!dir.exists(db$dir)) {
          stop(structure(class = c("lcqc_db_unreachable", "lcqc_db_error", "lcqc_error", "error", "condition"),
                         list(message = "The database folder cannot be reached.", call = NULL, path = db$dir)))
        }
        out <- list(analysis = lcqc::lcqc_archive_put(db, file, "analysis", original_name = basename(file)))
        if (!is.null(trace)) out$trace <- lcqc::lcqc_archive_put(db, trace, "trace", original_name = NA_character_)
        if (!is.null(pdf)) out$documents <- list(lcqc::lcqc_archive_put(db, pdf, "document", original_name = basename(pdf)))
        out
      }, args = list(db = db, file = file, trace = trace, pdf = pdf), timeout = limit, label = "archive copy",
      session = root,
      on_done = function(archived) record(archived, pdf),
      on_timeout = function(cnd) {
        job$saving <- FALSE
        db_handle_condition(cnd, root, alert = FALSE, state_change = FALSE)
        to_outbox(trs("The database folder did not answer in time."))
      },
      on_error = function(cnd) {
        job$saving <- FALSE
        if (inherits(cnd, c("lcqc_db_unreachable", "lcqc_io_timeout", "lcqc_db_busy"))) {
          db_handle_condition(cnd, root, alert = FALSE)
          to_outbox(db_condition_text(cnd, trs)$text)
        } else {
          reshow_dialog()
          job_msg(db_condition_text(cnd, trs)$text)
        }
      })
    })

    # 3. the record (one write transaction)
    record <- function(archived, pdf) {
      form <- job$form
      rel <- form$relation %||% "none"
      rt <- if (grepl("^retest:", rel)) as.numeric(sub("^retest:", "", rel))
      rp <- if (grepl("^reprocess:", rel)) as.numeric(sub("^reprocess:", "", rel))
      nc <- form$new_column
      if (!is.null(nc)) {
        nc$product <- as.numeric(nc$product)
        if (!nzchar(nc$lot %||% "")) nc$lot <- NULL
      }
      verdict <- if (form$verdict %in% c("pass", "fail")) form$verdict else NA
      docs <- if (!is.null(pdf)) list(list(file = pdf, kind = "test_report", title = basename(pdf))) else list()
      outbox_cls <- c("lcqc_db_unreachable", "lcqc_db_busy", "lcqc_db_moved", "lcqc_db_newer", "lcqc_db_different",
                      "lcqc_db_went_back", "lcqc_db_readonly", "lcqc_io_timeout", "lcqc_db_missing", "lcqc_db_hot_journal")
      failed <- NULL
      res <- db_call(lcqc::lcqc_db_record, job$final, column = form$column_id, new_column = nc, purpose = form$purpose,
                     method_version = form$method_version_id,
                     instrument = if (!is.null(form$instrument_id)) as.numeric(form$instrument_id),
                     instrument_source = form$instrument_source,
                     test_mix = if (!is.null(form$test_mix_id)) as.numeric(form$test_mix_id),
                     analyst = if (nzchar(form$analyst %||% "")) form$analyst, verdict = verdict,
                     retest_of = rt, reprocess_of = rp,
                     # a retest says why (Phase 3, R28); the dialog asks for it from WP5 on, until then "other"
                     retest_reason = if (!is.null(rt)) form$retest_reason %||% "other",
                     comment = if (nzchar(form$comment %||% "")) form$comment,
                     documents = docs, origin = if (!is.null(job$entry)) "outbox" else "app", reasons = form$reasons,
                     summary = job$final_summary, uid = job$uid, archived = archived, write = TRUE,
                     error = function(cnd) { failed <<- cnd; TRUE }, session = root)
      job$saving <- FALSE
      if (!is.null(failed)) {
        if (inherits(failed, outbox_cls)) {
          to_outbox(db_condition_text(failed, trs)$text)
        } else {
          reshow_dialog()
          job_msg(db_condition_text(failed, trs)$text)
        }
        return(invisible(NULL))
      }
      saved(res, form)
    }

    saved <- function(res, form) {
      removeModal()
      a <- sprintf("A-%06d", as.integer(res$analysis_id))
      sha <- res$sha256
      link$saved_sha <- sha
      live <- tryCatch(db_link_live(list(header = job$header, content = job$snap$content)), error = function(e) NULL)
      link$saved <- list(analysis_id = res$analysis_id, a_number = a, uid = res$uid, sha256 = sha,
                         settings_sha256 = live$settings_sha256, results_digest = live$results_digest)
      # an analysis opened from the database and saved again: the chip and the report footer now name the new record
      o <- shiny::isolate(link$origin)
      if (is.null(job$entry) && !is.null(o)) {
        link$origin <- utils::modifyList(o, list(analysis_id = as.numeric(res$analysis_id), uid = res$uid, a_number = a,
                                                 sha256 = sha, settings_sha256 = live$settings_sha256,
                                                 results_digest = live$results_digest, serial = form$serial,
                                                 file_serial = form$serial, saved_at = NULL))
        link$modified <- FALSE
      }
      # preferences of this PC
      if (!is.null(form$instrument_id)) lcqc_prefs_set("instrument_id", as.numeric(form$instrument_id))
      if (!is.null(form$test_mix_id)) lcqc_prefs_set("test_mix_id", as.numeric(form$test_mix_id))
      if (nzchar(form$analyst %||% "")) {
        recent <- unique(c(form$analyst, as.character(unlist(lcqc_prefs_get("analysts")))))
        lcqc_prefs_set("analysts", as.list(utils::head(recent, 10)))
      }
      # the link follows the column saved (a new column registered by the dialog is linked now)
      cid <- if (!is.null(form$column_id)) form$column_id else {
        db_call(function(d, s) tryCatch(lcqc::lcqc_db_get(d, "column", key = s)$column_id, error = function(e) NULL),
                form$serial, alert = FALSE, session = root)
      }
      if (length(cid) && !is.na(cid[1]) && is.null(job$entry)) db_link_set(root, cid[1], how = shiny::isolate(link$how) %||% "chosen", prefill = FALSE)
      if (!is.null(job$entry)) db_outbox_remove(job$entry$id, session = root)
      status <- if (!is.na(res$column_status %||% NA)) paste0(" ", form$serial, ": ", db_rec_status_label(res$column_status, trs), ".") else ""
      msg <- paste0(sprintf(trs("Saved as %s."), a), status)
      if (isTRUE(res$attention)) msg <- paste(msg, trs("The column needs attention: its release basis changed."))
      job$last <- res
      tryCatch(showNotification(msg, type = "message", duration = 8, session = root,
                                action = tags$a(href = "#", onclick = sprintf(
                                  "Shiny.setInputValue('%s', %d, {priority: 'event'}); return false;", ns("show"),
                                  as.integer(res$analysis_id)), trs("Show"))),
               error = function(e) NULL)
      ud$lcqc_db_last_saved <- list(analysis_id = res$analysis_id, a_number = a, message = msg)
      # the next waiting outbox entry, if any
      if (!is.null(job$entry)) {
        job$entry <- NULL
        if (length(job$queue)) {
          nxt <- job$queue[1]
          job$queue <- job$queue[-1]
          open_entry(nxt)
        }
      }
      invisible(res)
    }
    observeEvent(input$show, db_navigate("analyses", kind = "analysis", id = as.numeric(input$show), session = root))

    # ---- saving the outbox (3.6): each entry through the prefilled dialog ----
    open_entry <- function(id) {
      e <- db_outbox_get(id)
      if (is.null(e)) return(invisible(FALSE))
      db <- db_now()
      if (!db_outbox_accepts(e, db)) {
        alert(trs("This analysis was kept for another database: it cannot be saved here."), "warning")
        return(invisible(FALSE))
      }
      open_dialog(e)
    }
    ud$lcqc_db_actions$save_outbox <- function(entry_id = NULL, ...) {
      db <- db_now()
      if (is.null(db) || isTRUE(db$readonly)) {
        alert(trs("The database is not available for saving now."), "warning")
        return(invisible(FALSE))
      }
      ids <- if (!is.null(entry_id)) entry_id else db_outbox_list(db)$id
      if (!length(ids)) {
        if (is.null(entry_id)) alert(trs("No analysis waits in the outbox for this database."), "info")
        else open_entry(entry_id)
        return(invisible(FALSE))
      }
      job$queue <- ids[-1]
      open_entry(ids[1])
    }
    invisible(NULL)
  })
}
