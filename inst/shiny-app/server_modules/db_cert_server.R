# server_modules/db_cert_server.R
#
# The certificate dialogs shared by the column card, the Columns toolbar, the Save dialog, the batch review and the
# Approvals page (design/phase3_certificates_spec.md 5.5-5.7, 6.7, 6.10; WP5 unit U-CERT). db_cert_dialogs_server()
# is the shared module "cert_dialogs" (LCQC_DB_SHARED, called by db_server()); it registers the certificate actions of
# contract C1 in session$userData$lcqc_db_actions:
#
#   cert_request(column_id, basis = NULL, acks = list(), langs = NULL, reason = NULL, on_done = NULL)
#       the Request dialog: the dry-run checks of lcqc_db_certificate_check() per rule, template and languages,
#       reasons for blocking flags not acknowledged yet (pre-filled with the Apply reasons of hand peak edits),
#       deviation reference and reason when the checks need them, a reason for a shipped or returned column or a
#       blocked lot, Preview and Request; a refusal shows its rules in the dialog. on_done(result) after a request.
#   cert_bulk_request(column_ids)        one row per column with its check; "Request n certificates"; refused rows
#                                        listed with the reason
#   cert_reissue(document_id)            reason, languages (and acknowledgements / deviation when refused for them)
#   cert_void(document_id)               reason; for a shipped column its shipments and "customer notified"
#   cert_add_language(document_id)       a rendition in another language allowed by the template
#   cert_download(document_id, lang = NULL)   the stored rendition (verified copy) as a download
#   cert_preview(request = NULL, column = NULL, basis = NULL, lang = NULL)   an unnumbered, watermarked PDF
#   cert_approve(request_ids)            per request: verdict, flags with acknowledgements and flag detail, the
#                                        specification results, deviation, self-approval / four-eyes; then the
#                                        approval runs as background job "cert_approve" (db_bg_job) and ends with the
#                                        results and a zip of the renditions
#   cert_reject(request_id) / cert_withdraw(request_id, column_id = NULL, again = FALSE)   with a reason
#   cert_verify_file()                   Verify a certificate PDF (or a number or verification code)
#   job_show(kind)                       kind "cert_approve" here; other kinds go to the action registered before
#
# Test hooks (session$userData): lcqc_db_modal (the open dialog's name), lcqc_cert_download (list(path, name) of the
# last file offered), lcqc_cert_approve_result (the data.frame of lcqc_db_certificate_approve()), lcqc_cert_state (the
# reactiveValues of the dialogs).
#
# Helpers: db_cert_flag_lines(flag, flag_detail, lang, tr), db_cert_is_signatory(db), db_cert_verify_text(row, lang),
# db_cert_zip(db, ids, file), db_cert_request_card(row, specs, tr, lang).

`%||%` <- function(x, y) if (is.null(x)) y else x

# The codes of the checks that a deviation (reference and reason) can turn into warnings, and those that need a reason.
DB_CERT_DEV_CODES <- c("method_mismatch", "deviation_incomplete", "test_mix_expired", "instrument_unqualified",
                       "instrument_qualification_expired")
DB_CERT_REASON_CODES <- c("shipped_reason", "lot_blocked")

# The worker of the approval job: self-contained (lcqc:: only), run by lcqc_job_start() in a background R process.
.db_cert_approve_job <- function(db, requests, reason = NULL, progress = NULL) {
  lcqc::lcqc_db_certificate_approve(db, requests, reason = reason, progress = progress)
}
environment(.db_cert_approve_job) <- globalenv()

# TRUE when the database's login is an active signatory (the approval rule compares the login as stored).
db_cert_is_signatory <- function(db) {
  if (is.null(db)) return(FALSE)
  login <- db$actor$login %||% NA_character_
  s <- tryCatch(lcqc::lcqc_db_signatories(db, status = "active"), error = function(e) NULL)
  !is.na(login) && !is.null(s) && NROW(s) > 0 && login %in% s$login
}

# The lines shown for a flag: its label, and what its detail says (the automatic verdict of a test whose peaks were
# edited by hand, the excluded peaks): the label first, then utils/db_flag_detail.R's db_flag_detail_text() lines.
# 'flag_detail' is the evaluation's whole detail (keys peak_edit, peaks_excluded; peaks_excluded_unclaimed reads
# peaks_excluded). ('tr' is kept for the callers.)
db_cert_flag_lines <- function(flag, flag_detail = NULL, lang = "en", tr = function(x) x) {
  txt <- tryCatch(db_flag_detail_text(flag, flag_detail, lang), error = function(e) NULL)
  c(db_flag_text(flag, lang), as.character(unlist(txt)))
}

# The text of a verification result in a language (lcqc_labels(lang, "cert_verify") with its values filled in).
db_cert_verify_text <- function(row, lang = "en") {
  res <- as.character(row$result)
  key <- if (identical(res, "genuine") && (is.null(row$lang) || is.na(row$lang))) "found" else res
  txt <- db_lbl(lang, "cert_verify", key)
  vals <- list(number = row$number, revision = row$revision,
               lang = if (!is.null(row$lang) && !is.na(row$lang)) db_lbl(lang, "cert_lang", row$lang) else "",
               issued = substr(as.character(row$issued_at %||% ""), 1, 10),
               status = if (!is.null(row$status) && !is.na(row$status)) db_lbl(lang, "document_status", row$status) else "")
  for (k in names(vals)) {
    v <- vals[[k]]
    v <- if (is.null(v) || !length(v) || is.na(v[1])) "" else as.character(v[1])
    txt <- gsub(paste0("{", k, "}"), v, txt, fixed = TRUE)
  }
  txt
}

# The zip of the renditions of issued certificates (the "Download" at the end of an approval).
db_cert_zip <- function(db, ids, file) {
  lcqc::lcqc_db_certificate_export(db, ids, zip = file)
  invisible(file)
}

# The card of one pending request in the Approve dialog: number, column, verdict, flags with their acknowledgements
# and detail, deviation, self-approval or the four-eyes block, and the specification results of the basis.
db_cert_request_card <- function(row, specs = NULL, tr = function(x) x, lang = "en") {
  fl <- unlist(row$flags)
  ak <- if (is.list(row$acks)) row$acks[[1]] else list()
  if (!is.list(ak)) ak <- list()
  fd <- if (is.list(row$flag_detail)) row$flag_detail[[1]] else NULL
  flags_ui <- if (length(fl)) {
    tags$ul(class = "lcqc-db-cert-flags", lapply(fl, function(f) {
      lines <- db_cert_flag_lines(f, fd, lang, tr)
      a <- ak[[f]]
      tags$li(`data-flag` = f, tags$strong(lines[1]),
              if (length(lines) > 1L) tags$div(class = "lcqc-db-muted", lapply(lines[-1], tags$div)),
              tags$div(if (!is.null(a) && length(a) && !is.na(a[1]) && nzchar(a[1])) {
                tagList(icon("circle-check", class = "lcqc-db-ok"), " ", tr("Acknowledged:"), " ", a[1])
              } else {
                tagList(icon("circle-xmark", class = "lcqc-db-err"), " ", tr("Not acknowledged"))
              }))
    }))
  } else {
    tags$div(class = "lcqc-db-muted", tr("No blocking flags."))
  }
  # (an edited test with no blocking flag left still shows its automatic-verdict line)
  if (!length(fl) && is.list(fd) && !is.null(fd$peak_edit)) {
    flags_ui <- tagList(flags_ui, tags$div(class = "lcqc-db-muted", lapply(db_cert_flag_lines("peak_edit", fd, lang, tr)[-1], tags$div)))
  }
  sp <- NULL
  if (!is.null(specs) && NROW(specs)) {
    an <- trimws(strsplit(as.character(row$analysis_numbers %||% ""), ",", fixed = TRUE)[[1]])
    s <- specs[specs$a_number %in% an, , drop = FALSE]
    if (nrow(s)) {
      lim <- ifelse(is.na(s$limit_lower) & is.na(s$limit_upper), "",
                    paste0(ifelse(is.na(s$limit_lower), "", s$limit_lower), " \u2013 ", ifelse(is.na(s$limit_upper), "", s$limit_upper)))
      df <- data.frame(a = paste0(s$metric, ifelse(is.na(s$peak), "", paste0(" ", s$peak))),
                       b = ifelse(is.na(s$value_printed), "", s$value_printed), c = lim,
                       d = ifelse(is.na(s$pass), "\u2014", ifelse(s$pass %in% c(1L, TRUE), "\u2713", "\u2717")),
                       stringsAsFactors = FALSE)
      names(df) <- c(tr("Specification"), tr("Result"), tr("Limits"), tr("Conforms"))
      sp <- tags$details(tags$summary(tr("Specification results")), db_html_table(df))
    }
  }
  verdict <- if (!is.na(row$auto_verdict %||% NA)) db_lbl(lang, "auto_verdict", row$auto_verdict) else "\u2014"
  div(class = "lcqc-db-card lcqc-db-cert-req", `data-request` = row$request_id,
      tags$h5(tags$strong(paste0(row$number, if (isTRUE(row$revision > 0)) paste0(" rev. ", row$revision))), " \u00b7 ",
              row$serial %||% "", " \u00b7 ", row$part_number %||% ""),
      db_cert_kv(tr("Automatic verdict"), verdict),
      db_cert_kv(tr("Basis"), c(row$analysis_numbers, if (!is.na(row$group_number %||% NA)) row$group_number)),
      db_cert_kv(tr("Batch"), row$batch_numbers),
      db_cert_kv(tr("Requested by"), paste0(row$requested_by, " (", substr(row$requested_at, 1, 10), ")")),
      if (!is.na(row$deviation_ref %||% NA)) db_cert_kv(tr("Deviation"), paste0(row$deviation_ref, ": ", row$deviation_reason %||% "")),
      if (!is.na(row$reason %||% NA)) db_cert_kv(tr("Reason"), row$reason),
      flags_ui,
      if (isTRUE(row$four_eyes_block)) {
        div(class = "lcqc-db-banner lcqc-db-banner-red", `data-four-eyes` = "block", icon("user-lock"), " ",
            tr("Always a second person is on: you requested this certificate or saved a test it rests on, so you cannot approve it."))
      } else if (isTRUE(row$self_approval)) {
        div(class = "lcqc-db-banner lcqc-db-banner-amber", `data-self` = "1", icon("user-check"), " ",
            tr("You requested this certificate or saved a test it rests on: your approval is recorded as a self-approval."))
      },
      sp)
}

db_cert_dialogs_server <- function(id, i18n, sync, config, main_input, main_session) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    root <- if (!is.null(main_session)) main_session else session$rootScope()
    ud <- session$userData
    db_app_init(root)
    tr <- function(x) i18n$t(x)
    trs <- db_tr(root)
    lang <- function() db_lang(root)
    cur_db <- function() shiny::isolate(ud$lcqc_db())
    st <- reactiveValues(req = NULL, bulk = NULL, ri = NULL, vo = NULL, al = NULL, rj = NULL, wd = NULL, vf = NULL,
                         ap = NULL, ap_result = NULL)
    ud$lcqc_cert_state <- st
    dl <- reactiveVal(NULL)

    alert <- function(text, type = "warning", title = trs("Certificate")) db_alert(root, title, text, type)
    ready <- function(title) {
      r <- shiny::isolate(db_p3_ready(root, trs))
      if (isTRUE(r)) return(TRUE)
      alert(as.character(r), "warning", title)
      FALSE
    }
    txt <- function(x) { x <- if (is.null(x) || !length(x)) "" else as.character(x[1]); if (is.na(x)) "" else trimws(x) }
    val_or_null <- function(x) { x <- txt(x); if (nzchar(x)) x else NULL }

    # ---- downloads (a file offered by any dialog; the link is in db_cert_dialogs_ui()) ----
    output$dl <- downloadHandler(
      filename = function() shiny::isolate(dl())$name %||% "certificate.pdf",
      content = function(file) file.copy(shiny::isolate(dl())$path, file, overwrite = TRUE)
    )
    outputOptions(output, "dl", suspendWhenHidden = FALSE)
    offer <- function(path, name) {
      if (is.null(path) || !file.exists(path)) return(invisible(FALSE))
      x <- list(path = path, name = name)
      ud$lcqc_cert_download <- x
      dl(x)
      shinyjs::runjs(sprintf("setTimeout(function() { var a = document.getElementById('%s'); if (a) a.click(); }, 150);",
                             ns("dl")))
      invisible(TRUE)
    }
    safe_name <- function(x) gsub("[^A-Za-z0-9._+-]+", "-", as.character(x))

    # ---- preview ----
    do_preview <- function(request = NULL, column = NULL, basis = NULL, lang = NULL, name = NULL) {
      f <- db_call(lcqc::lcqc_db_certificate_preview, request = request, column = column, basis = basis,
                   lang = lang, as = "pdf", session = root)
      if (is.null(f)) return(invisible(NULL))
      offer(f, paste0("preview_", safe_name(name %||% request %||% column %||% "certificate"),
                      if (!is.null(lang)) paste0("_", lang), ".pdf"))
      invisible(f)
    }

    # ---- what a request dialog shows about a column ----
    column_info <- function(d, column, basis = NULL) {
      card <- tryCatch(lcqc::lcqc_db_column(d, column), error = function(e) NULL)
      pl <- tryCatch(lcqc::lcqc_db_certificate_payload(d, column = column, basis = basis), error = function(e) NULL)
      info <- list(serial = card$column$serial %||% as.character(column), part_number = card$column$part_number,
                   lot = card$column$lot_number, allowed = lcqc::lcqc_db_codes()$cert_lang[1:3],
                   default_langs = "en", template_label = NULL, basis_label = NULL, flag_detail = NULL,
                   column_status = card$column$status)
      if (!is.null(pl)) {
        lay <- pl$template$layout
        al <- as.character(unlist(lay$languages$allowed))
        if (length(al)) info$allowed <- al
        df <- as.character(unlist(lay$languages$default))
        if (length(df)) info$default_langs <- df
        info$template_label <- paste0(pl$template$name, " v", pl$template$version_no)
        t1 <- pl$tests[[1]]
        info$basis_label <- c(vapply(t1$analyses, function(a) as.character(a$number %||% ""), ""),
                              if (!is.null(t1$group$uid)) paste0("n = ", t1$group$n))
        # (the basis evaluation's flag detail: the Apply reasons of hand peak edits pre-fill the acknowledgement)
        an <- as.character(t1$analyses[[1]]$number %||% NA)
        if (is.null(t1$group$uid) && !is.na(an)) {
          ev <- tryCatch(lcqc::lcqc_db_evaluations(d, an), error = function(e) NULL)
          if (NROW(ev)) {
            j <- ev$flag_detail[ev$current]
            if (length(j) && !is.na(j[1])) info$flag_detail <- tryCatch(jsonlite::fromJSON(j[1], simplifyVector = FALSE),
                                                                         error = function(e) NULL)
          }
        }
      }
      info
    }
    open_flags <- function(chk) {
      if (!is.data.frame(chk) || !nrow(chk)) return(character())
      i <- which(chk$code == "unacknowledged")
      if (!length(i)) return(character())
      as.character(unlist(chk$params[[i[1]]]$flags))
    }
    ack_defaults <- function(flags, given = list(), fd = NULL, prefix) {
      out <- list()
      for (k in seq_along(flags)) {
        f <- flags[k]
        typed <- shiny::isolate(input[[paste0(prefix, "_", k)]])
        reasons <- if (identical(sub(":.*$", "", f), "peak_edit") && is.list(fd$peak_edit)) {
          paste(unique(as.character(unlist(fd$peak_edit$reasons))), collapse = "; ")
        }
        out[[f]] <- if (!is.null(typed) && nzchar(typed)) typed else given[[f]] %||% reasons %||% ""
      }
      out
    }
    deviation_of <- function(ref_id, reason_id) {
      ref <- txt(input[[ref_id]])
      rs <- txt(input[[reason_id]])
      if (!nzchar(ref) && !nzchar(rs)) return(NULL)
      list(ref = if (nzchar(ref)) ref else NA_character_, reason = if (nzchar(rs)) rs else NA_character_)
    }
    extra_ui <- function(chk, flags, given, fd, prefix, dev_ids, reason_id = NULL) {
      codes <- if (is.data.frame(chk)) chk$code else character()
      dev_on <- any(codes %in% DB_CERT_DEV_CODES) || nzchar(txt(shiny::isolate(input[[dev_ids[1]]])))
      tagList(
        if (length(flags)) db_acks_ui(ns, flags, lang(), id = prefix, default = ack_defaults(flags, given, fd, prefix), tr = tr),
        if (dev_on) {
          div(class = "lcqc-db-cert-dev",
              textInput(ns(dev_ids[1]), tr("Deviation reference (e.g. DV-0042)"),
                        value = txt(shiny::isolate(input[[dev_ids[1]]])), width = "100%"),
              textAreaInput(ns(dev_ids[2]), tr("Deviation reason"), value = txt(shiny::isolate(input[[dev_ids[2]]])),
                            width = "100%", rows = 2, resize = "vertical"))
        },
        if (!is.null(reason_id) && any(codes %in% DB_CERT_REASON_CODES)) {
          db_reason_ui(ns, reason_id, "Reason (a shipped or returned column, a blocked lot)",
                       value = txt(shiny::isolate(input[[reason_id]])), tr = tr)
        }
      )
    }

    # ---- Request ----
    req_values <- function() {
      s <- st$req
      list(langs = input$req_langs, deviation = deviation_of("req_dev_ref", "req_dev_reason"),
           acks = utils::modifyList(s$acks %||% list(), db_acks_value(input, s$ack_flags, id = "req_ack")),
           reason = val_or_null(input$req_reason) %||% s$reason)
    }
    req_set_check <- function(chk) {
      s <- shiny::isolate(st$req)
      if (is.null(s)) return(invisible(NULL))
      s$check <- chk
      s$ack_flags <- unique(c(s$ack_flags, open_flags(chk)))
      st$req <- s
      invisible(chk)
    }
    req_recheck <- function() {
      s <- shiny::isolate(st$req)
      v <- shiny::isolate(req_values())
      chk <- db_call(lcqc::lcqc_db_certificate_check, column = s$column, basis = s$basis, langs = v$langs,
                     deviation = v$deviation, acks = v$acks, reason = v$reason, session = root)
      if (!is.null(chk)) req_set_check(chk)
      invisible(chk)
    }
    req_open <- function(column_id, basis = NULL, acks = list(), langs = NULL, reason = NULL, on_done = NULL, ...) {
      if (!ready(trs("Request certificate"))) return(invisible(FALSE))
      d <- cur_db()
      info <- column_info(d, column_id, basis)
      st$req <- list(column = column_id, basis = basis, acks = as.list(acks %||% list()), reason = reason,
                     on_done = on_done, info = info, check = NULL, ack_flags = character())
      db_modal(session, db_cert_request_ui(ns, tr, info, langs, lang()), "cert_request")
      req_recheck()
      invisible(TRUE)
    }
    output$req_checks <- renderUI({
      s <- st$req
      if (is.null(s) || is.null(s$check)) return(NULL)
      ok <- !any(s$check$state == "refuse")
      tagList(db_rule_rows_ui(s$check, tr, lang()),
              tags$p(`data-ok` = if (ok) "1" else "0", class = if (ok) "lcqc-db-ok" else "lcqc-db-err",
                     if (ok) tr("The certificate can be requested.") else tr("The certificate cannot be requested yet: see the checks marked as refused.")))
    })
    output$req_detail <- renderUI({
      s <- st$req
      fd <- s$info$flag_detail
      if (is.null(s) || !is.list(fd) || is.null(fd$peak_edit)) return(NULL)
      div(class = "lcqc-db-banner lcqc-db-banner-amber", lapply(db_cert_flag_lines("peak_edit", fd, lang(), tr), tags$div))
    })
    output$req_extra <- renderUI({
      s <- st$req
      if (is.null(s)) return(NULL)
      extra_ui(s$check, s$ack_flags, s$acks, s$info$flag_detail, "req_ack", c("req_dev_ref", "req_dev_reason"), "req_reason")
    })
    observeEvent(input$req_check, req_recheck())
    observeEvent(input$req_preview, {
      s <- st$req
      if (is.null(s)) return()
      do_preview(column = s$column, basis = s$basis, lang = input$req_langs[1], name = s$info$serial)
    })
    observeEvent(input$req_go, {
      s <- st$req
      if (is.null(s)) return()
      v <- req_values()
      db_call(lcqc::lcqc_db_certificate_request, column = s$column, basis = s$basis, langs = v$langs,
              deviation = v$deviation, acks = v$acks, reason = v$reason, write = TRUE, session = root,
              success = function(res) {
                db_modal_close(session)
                st$req <- NULL
                alert(paste(trs("Certificate requested; it waits for approval:"), res$number), "success",
                      trs("Request certificate"))
                if (is.function(s$on_done)) s$on_done(res)
              },
              error = function(cnd) {
                if (inherits(cnd, "lcqc_cert_rules") && is.data.frame(cnd$rules)) {
                  req_set_check(cnd$rules)
                  return(TRUE)
                }
                FALSE
              })
    })

    # ---- Bulk request ----
    bulk_open <- function(column_ids, ...) {
      if (!ready(trs("Request certificates"))) return(invisible(FALSE))
      d <- cur_db()
      ids <- unique(as.character(unlist(column_ids)))
      if (!length(ids)) { alert(trs("Select the columns first.")); return(invisible(FALSE)) }
      cols <- tryCatch(lcqc::lcqc_db_list(d, "column", include_inactive = TRUE), error = function(e) NULL)
      rows <- lapply(ids, function(id) {
        serial <- if (!is.null(cols) && id %in% as.character(cols$column_id)) cols$serial[match(id, as.character(cols$column_id))] else id
        chk <- tryCatch(lcqc::lcqc_db_certificate_check(d, column = if (grepl("^[0-9]+$", id)) as.numeric(id) else id),
                        error = function(e) e)
        if (inherits(chk, "error")) {
          return(data.frame(column = id, serial = serial, ok = FALSE, why = conditionMessage(chk), stringsAsFactors = FALSE))
        }
        bad <- chk[chk$state == "refuse", , drop = FALSE]
        why <- if (nrow(bad)) paste(vapply(seq_len(nrow(bad)), function(i) .db_rule_text(bad$code[i], bad$params[[i]], lang()), ""),
                                    collapse = " ") else ""
        data.frame(column = id, serial = serial, ok = isTRUE(attr(chk, "ok")), why = why, stringsAsFactors = FALSE)
      })
      rows <- do.call(rbind, rows)
      st$bulk <- list(rows = rows, results = NULL)
      db_modal(session, db_cert_bulk_ui(ns, tr, sum(rows$ok)), "cert_bulk_request")
      invisible(TRUE)
    }
    output$bulk_body <- renderUI({
      b <- st$bulk
      if (is.null(b)) return(NULL)
      r <- b$rows
      res <- b$results
      df <- data.frame(a = r$serial,
                       b = if (is.null(res)) ifelse(r$ok, tr("Can be requested"), tr("Cannot be requested")) else
                         ifelse(!is.na(res$number), paste(tr("Requested:"), res$number),
                                ifelse(r$ok, tr("Not requested"), tr("Cannot be requested"))),
                       c = if (is.null(res)) r$why else ifelse(is.na(res$number), ifelse(nzchar(res$why), res$why, r$why), ""),
                       stringsAsFactors = FALSE)
      names(df) <- c(tr("Serial number"), tr("Status"), tr("Reason"))
      done <- !is.null(res)
      tagList(
        tags$p(if (done) sub("{n}", sum(!is.na(res$number)), tr("{n} certificates requested; they wait for approval."), fixed = TRUE)
               else sub("{n}", sum(r$ok), sub("{m}", nrow(r), tr("{n} of {m} columns can be requested now."), fixed = TRUE), fixed = TRUE)),
        div(style = "max-height: 420px; overflow-y: auto;",
            db_html_table(df, row_style = ifelse((if (done) !is.na(res$number) else r$ok), "", "background: #fdecea;"))))
    })
    observeEvent(input$bulk_go, {
      b <- st$bulk
      if (is.null(b) || !is.null(b$results)) return()
      r <- b$rows
      res <- data.frame(number = rep(NA_character_, nrow(r)), why = rep("", nrow(r)), stringsAsFactors = FALSE)
      for (i in which(r$ok)) {
        id <- r$column[i]
        db_call(lcqc::lcqc_db_certificate_request, column = if (grepl("^[0-9]+$", id)) as.numeric(id) else id,
                write = TRUE, alert = FALSE, session = root,
                success = function(x) res$number[i] <<- x$number,
                error = function(cnd) {
                  res$why[i] <<- if (inherits(cnd, "lcqc_cert_rules") && is.data.frame(cnd$rules)) {
                    bad <- cnd$rules[cnd$rules$state == "refuse", , drop = FALSE]
                    paste(vapply(seq_len(nrow(bad)), function(k) .db_rule_text(bad$code[k], bad$params[[k]], lang()), ""), collapse = " ")
                  } else db_condition_text(cnd, trs, lang())$text
                  TRUE
                })
      }
      b$results <- res
      st$bulk <- b
      shinyjs::disable("bulk_go")
    })

    # ---- certificates: reissue, void, add language, download ----
    cert_info <- function(document_id) {
      d <- cur_db()
      x <- db_call(lcqc::lcqc_db_certificate, document_id, session = root)
      if (is.null(x)) return(NULL)
      p <- x$payload
      list(id = x$document$document_id, number = x$document$number, revision = x$document$revision,
           status = x$document$status, column_id = x$document$column_id, serial = p$column$serial %||% NA_character_,
           langs = as.character(x$files$lang), allowed = as.character(unlist(p$template$layout$languages$allowed)))
    }
    ri_open <- function(document_id, ...) {
      if (!ready(trs("Reissue certificate"))) return(invisible(FALSE))
      cert <- cert_info(document_id)
      if (is.null(cert)) return(invisible(FALSE))
      if (!identical(cert$status, "issued")) {
        alert(trs("Only an issued certificate can be reissued, voided or given another language."))
        return(invisible(FALSE))
      }
      st$ri <- list(cert = cert, check = NULL, ack_flags = character())
      db_modal(session, db_cert_reissue_ui(ns, tr, cert, lang()), "cert_reissue")
      invisible(TRUE)
    }
    output$ri_extra <- renderUI({
      s <- st$ri
      if (is.null(s) || is.null(s$check)) return(NULL)
      tagList(db_rule_rows_ui(s$check, tr, lang(), only_problems = TRUE),
              extra_ui(s$check, s$ack_flags, list(), NULL, "ri_ack", c("ri_dev_ref", "ri_dev_reason")))
    })
    observeEvent(input$ri_go, {
      s <- st$ri
      if (is.null(s)) return()
      reason <- txt(input$ri_reason)
      if (!nzchar(reason)) { alert(trs("Give a reason."), "warning", trs("Reissue certificate")); return() }
      db_call(lcqc::lcqc_db_certificate_reissue, s$cert$id, reason = reason, langs = input$ri_langs,
              deviation = deviation_of("ri_dev_ref", "ri_dev_reason"), acks = db_acks_value(input, s$ack_flags, id = "ri_ack"),
              write = TRUE, session = root,
              success = function(res) {
                db_modal_close(session)
                st$ri <- NULL
                alert(paste0(trs("Reissue requested; it waits for approval:"), " ", res$number, " rev. ", res$revision),
                      "success", trs("Reissue certificate"))
              },
              error = function(cnd) {
                if (inherits(cnd, "lcqc_cert_rules") && is.data.frame(cnd$rules)) {
                  s2 <- shiny::isolate(st$ri)
                  s2$check <- cnd$rules
                  s2$ack_flags <- unique(c(s2$ack_flags, open_flags(cnd$rules)))
                  st$ri <- s2
                  return(TRUE)
                }
                FALSE
              })
    })

    vo_open <- function(document_id, ...) {
      if (!ready(trs("Void certificate"))) return(invisible(FALSE))
      cert <- cert_info(document_id)
      if (is.null(cert)) return(invisible(FALSE))
      if (!identical(cert$status, "issued")) {
        alert(trs("Only an issued certificate can be reissued, voided or given another language."))
        return(invisible(FALSE))
      }
      card <- tryCatch(lcqc::lcqc_db_column(cur_db(), cert$column_id), error = function(e) NULL)
      sh <- card$shipments
      if (!is.null(sh) && nrow(sh) && "undone_at" %in% names(sh)) sh <- sh[is.na(sh$undone_at), , drop = FALSE]
      st$vo <- list(cert = cert, shipments = sh)
      db_modal(session, db_cert_void_ui(ns, tr, cert, sh), "cert_void")
      invisible(TRUE)
    }
    observeEvent(input$vo_go, {
      s <- st$vo
      if (is.null(s)) return()
      reason <- txt(input$vo_reason)
      if (!nzchar(reason)) { alert(trs("Give a reason."), "warning", trs("Void certificate")); return() }
      db_call(lcqc::lcqc_db_certificate_void, s$cert$id, reason = reason, customer_notified = val_or_null(input$vo_notified),
              write = TRUE, session = root,
              success = function(res) {
                db_modal_close(session)
                st$vo <- NULL
                alert(paste(trs("The certificate was voided:"), s$cert$number), "success", trs("Void certificate"))
              })
    })

    al_open <- function(document_id, ...) {
      if (!ready(trs("Add language"))) return(invisible(FALSE))
      cert <- cert_info(document_id)
      if (is.null(cert)) return(invisible(FALSE))
      if (!identical(cert$status, "issued")) {
        alert(trs("Only an issued certificate can be reissued, voided or given another language."))
        return(invisible(FALSE))
      }
      free <- setdiff(cert$allowed, cert$langs)
      if (!length(free)) {
        alert(trs("The certificate has a rendition in every language its template allows."), "info", trs("Add language"))
        return(invisible(FALSE))
      }
      st$al <- list(cert = cert)
      db_modal(session, db_cert_add_language_ui(ns, tr, cert, free, lang()), "cert_add_language")
      invisible(TRUE)
    }
    observeEvent(input$al_go, {
      s <- st$al
      if (is.null(s) || !nzchar(txt(input$al_lang))) return()
      db_call(lcqc::lcqc_db_certificate_render, s$cert$id, input$al_lang, write = TRUE, session = root,
              success = function(res) {
                db_modal_close(session)
                st$al <- NULL
                alert(paste0(trs("The rendition was added:"), " ", s$cert$number, " (", toupper(res$lang), ")"), "success",
                      trs("Add language"))
              })
    })

    do_download <- function(document_id, lang = NULL, ...) {
      if (is.null(cur_db())) { alert(trs("No database is open.")); return(invisible(FALSE)) }
      cert <- cert_info(document_id)
      if (is.null(cert)) return(invisible(FALSE))
      l <- lang %||% cert$langs[1]
      f <- db_call(lcqc::lcqc_db_certificate_file, cert$id, lang = l, session = root)
      if (is.null(f)) return(invisible(FALSE))
      offer(f, paste0(safe_name(cert$number), "_r", cert$revision, "_", safe_name(sub("+", "-", l, fixed = TRUE)), ".pdf"))
    }

    # ---- Approve ----
    ap_open <- function(request_ids, ...) {
      if (!ready(trs("Approve certificates"))) return(invisible(FALSE))
      d <- cur_db()
      if (!db_cert_is_signatory(d)) {
        alert(trs("Only active signatories approve certificates."), "warning", trs("Approve certificates"))
        return(invisible(FALSE))
      }
      ids <- as.numeric(unlist(request_ids))
      rq <- db_call(lcqc::lcqc_db_certificate_requests, status = "pending", session = root)
      if (is.null(rq)) return(invisible(FALSE))
      rq <- rq[rq$request_id %in% ids, , drop = FALSE]
      if (!nrow(rq)) {
        alert(trs("Select the pending requests to approve."), "warning", trs("Approve certificates"))
        return(invisible(FALSE))
      }
      an <- unique(trimws(unlist(strsplit(stats::na.omit(rq$analysis_numbers), ",", fixed = TRUE))))
      specs <- if (length(an)) tryCatch(lcqc::lcqc_db_spec_results(d, an), error = function(e) NULL)
      if (!is.null(specs) && nrow(specs)) specs$a_number <- sprintf("A-%06d", as.integer(specs$analysis_id))
      st$ap <- list(ids = rq$request_id, rows = rq)
      body <- tagList(
        if (any(rq$four_eyes_block)) {
          tags$p(class = "lcqc-db-err", tr("Requests you cannot approve (always a second person) are refused and stay pending."))
        },
        div(style = "max-height: 60vh; overflow-y: auto;",
            lapply(seq_len(nrow(rq)), function(i) db_cert_request_card(rq[i, , drop = FALSE], specs, tr, lang()))))
      db_modal(session, db_cert_approve_ui(ns, tr, nrow(rq), body), "cert_approve")
      invisible(TRUE)
    }
    ap_result_ui <- function(r) {
      res <- r$res
      rows <- r$rows
      why <- vapply(seq_len(nrow(res)), function(i) {
        if (isTRUE(res$ok[i])) return("")
        cd <- res$code[i]
        t <- if (!is.na(cd)) .db_rule_text(cd, list(), lang()) else NA_character_
        if (is.na(t) || identical(t, cd)) res$error[i] %||% cd else t
      }, "")
      serial <- rows$serial[match(res$request_id, rows$request_id)]
      df <- data.frame(a = paste0(res$number, ifelse(!is.na(res$revision) & res$revision > 0, paste0(" rev. ", res$revision), "")),
                       b = db_txt(serial), c = ifelse(res$ok, paste("\u2713", tr("Issued")), paste("\u2717", tr("Not issued"))),
                       d = ifelse(res$ok, db_txt(res$verify_code), why), stringsAsFactors = FALSE)
      names(df) <- c(tr("Certificate"), tr("Serial number"), tr("Result"), tr("Verification code or reason"))
      again <- any(res$code %in% c("basis_changed", "template_changed"))
      tagList(
        tags$p(sub("{n}", sum(res$ok), sub("{m}", nrow(res), tr("{n} of {m} certificates issued."), fixed = TRUE), fixed = TRUE)),
        div(style = "max-height: 50vh; overflow-y: auto;",
            db_html_table(df, row_style = ifelse(res$ok, "", "background: #fdecea;"))),
        if (again) tags$p(class = "lcqc-db-muted", tr("A request whose test or template changed since it was made must be withdrawn and requested again (Approvals page: Withdraw and request again).")))
    }
    ap_show_result <- function() {
      r <- shiny::isolate(st$ap_result)
      if (is.null(r)) return(invisible(FALSE))
      ok <- r$res$document_id[r$res$ok]
      db_modal(session, modalDialog(
        title = tr("Approve certificates"), size = "l", easyClose = TRUE,
        ap_result_ui(r),
        footer = tagList(if (length(ok)) downloadButton(ns("dl_zip"), tr("Download the certificates (zip)")),
                         modalButton(tr("Close")))
      ), "cert_approve_result")
      invisible(TRUE)
    }
    output$dl_zip <- downloadHandler(
      filename = function() paste0("certificates_", format(Sys.time(), "%Y%m%d_%H%M"), ".zip"),
      content = function(file) {
        r <- shiny::isolate(st$ap_result)
        db_cert_zip(shiny::isolate(ud$lcqc_db()), r$res$document_id[r$res$ok], file)
      }
    )
    ap_done <- function(res, rows) {
      db_after_write(root)
      ud$lcqc_cert_approve_result <- res
      st$ap_result <- list(res = res, rows = rows)
      ap_show_result()
    }
    observeEvent(input$ap_go, {
      s <- st$ap
      if (is.null(s)) return()
      d <- cur_db()
      if (!db_write_check(root)) return()
      note <- val_or_null(input$ap_note)
      rows <- s$rows
      st$ap <- NULL
      db_modal_close(session)
      wd <- tempfile("lcqc_cert_approve_")
      job <- db_bg_job("cert_approve", wd, .db_cert_approve_job,
                       args = list(db = d, requests = as.numeric(s$ids), reason = note, progress = db_job_progress(wd)),
                       session = root, label = paste0(trs("Approving certificates"), " (", length(s$ids), ")"),
                       on_done = function(res) ap_done(res, rows),
                       on_error = function(cnd) { db_after_write(root); db_handle_condition(cnd, root, state_change = FALSE) })
      if (!is.null(job) && !is.null(job$process)) {
        db_modal(session, modalDialog(
          title = tr("Approve certificates"), easyClose = TRUE,
          tags$p(icon("spinner", class = "fa-spin"), " ",
                 tr("The certificates are being approved and drawn in the background. You can go on working; the results are shown when it ends (or click the task in the status bar).")),
          footer = modalButton(tr("Close"))
        ), "cert_approve_running")
      }
    })
    job_show_cert <- function() {
      j <- shiny::isolate(db_bg_jobs(root))[["cert_approve"]]
      if (!is.null(j) && isTRUE(j$running)) {
        db_modal(session, modalDialog(
          title = tr("Approve certificates"), easyClose = TRUE,
          tags$p(icon("spinner", class = "fa-spin"), " ", db_job_badge_text(j, trs)),
          footer = modalButton(tr("Close"))
        ), "cert_approve_running")
        return(invisible(TRUE))
      }
      if (!ap_show_result()) alert(trs("No approval has run in this session."), "info", trs("Approve certificates"))
      invisible(TRUE)
    }

    # ---- Reject, Withdraw ----
    rj_open <- function(request_id, ...) {
      if (!ready(trs("Reject"))) return(invisible(FALSE))
      st$rj <- list(id = request_id)
      db_reason_modal(session, ns, "cert_reject", tr("Reject"),
                      tr("The request is closed and its number lapses. The requester sees your reason."),
                      "rj_go", tr("Reject"), tr = tr, reason_id = "rj_reason", ok_class = "btn-danger")
      invisible(TRUE)
    }
    observeEvent(input$rj_go, {
      s <- st$rj
      if (is.null(s)) return()
      reason <- txt(input$rj_reason)
      if (!nzchar(reason)) { alert(trs("Give a reason."), "warning", trs("Reject")); return() }
      db_call(lcqc::lcqc_db_certificate_reject, s$id, reason = reason, write = TRUE, session = root,
              success = function(res) { db_modal_close(session); st$rj <- NULL })
    })
    wd_open <- function(request_id, column_id = NULL, again = FALSE, ...) {
      if (!ready(trs("Withdraw"))) return(invisible(FALSE))
      st$wd <- list(id = request_id, column = column_id)
      db_reason_modal(session, ns, "cert_withdraw", tr("Withdraw"),
                      tr("The request is closed; a new certificate's number lapses."), "wd_go", tr("Withdraw"), tr = tr,
                      reason_id = "wd_reason",
                      extra = if (!is.null(column_id)) checkboxInput(ns("wd_again"), tr("Request again after withdrawing"), value = isTRUE(again)))
      invisible(TRUE)
    }
    observeEvent(input$wd_go, {
      s <- st$wd
      if (is.null(s)) return()
      reason <- txt(input$wd_reason)
      if (!nzchar(reason)) { alert(trs("Give a reason."), "warning", trs("Withdraw")); return() }
      again <- isTRUE(input$wd_again) && !is.null(s$column)
      db_call(lcqc::lcqc_db_certificate_withdraw, s$id, reason = reason, write = TRUE, session = root,
              success = function(res) {
                db_modal_close(session)
                st$wd <- NULL
                if (again) req_open(s$column)
              })
    })

    # ---- Verify a certificate PDF ----
    vf_open <- function(...) {
      if (is.null(cur_db())) { alert(trs("No database is open.")); return(invisible(FALSE)) }
      st$vf <- NULL
      db_modal(session, db_cert_verify_ui(ns, tr), "cert_verify")
      invisible(TRUE)
    }
    observeEvent(input$vf_go, {
      f <- input$vf_file
      path <- if (!is.null(f) && NROW(f)) f$datapath[1] else NULL
      text <- val_or_null(input$vf_text)
      if (is.null(path) && is.null(text)) { alert(trs("Choose a PDF file or type a number or verification code.")); return() }
      res <- db_call(lcqc::lcqc_db_certificate_verify, text = text, file = path, session = root)
      if (!is.null(res)) st$vf <- res
    })
    output$vf_result <- renderUI({
      r <- st$vf
      if (is.null(r) || !nrow(r)) return(NULL)
      l <- lang()
      tags$ul(class = "lcqc-db-cert-verify", style = "list-style: none; padding-left: 0;",
              lapply(seq_len(nrow(r)), function(i) {
                res <- r$result[i]
                ic <- switch(res, genuine = icon("circle-check", class = "lcqc-db-ok"),
                             unknown = icon("circle-xmark", class = "lcqc-db-err"),
                             altered_record = icon("circle-xmark", class = "lcqc-db-err"),
                             icon("triangle-exclamation", class = "lcqc-db-warn"))
                tags$li(`data-result` = res, ic, " ", db_cert_verify_text(r[i, , drop = FALSE], l),
                        if (!is.na(r$verify_code[i])) tags$span(class = "lcqc-db-muted", paste0(" (", r$verify_code[i], ")")))
              }))
    })

    # ---- the actions (contract C1) ----
    acts <- ud$lcqc_db_actions
    prev_job_show <- acts$job_show
    acts$cert_request <- function(column_id, basis = NULL, acks = list(), langs = NULL, reason = NULL, on_done = NULL, ...) {
      req_open(column_id, basis = basis, acks = acks, langs = langs, reason = reason, on_done = on_done)
    }
    acts$cert_bulk_request <- function(column_ids, ...) bulk_open(column_ids)
    acts$cert_reissue <- function(document_id, ...) ri_open(document_id)
    acts$cert_void <- function(document_id, ...) vo_open(document_id)
    acts$cert_add_language <- function(document_id, ...) al_open(document_id)
    acts$cert_download <- function(document_id, lang = NULL, ...) do_download(document_id, lang)
    acts$cert_preview <- function(request = NULL, column = NULL, basis = NULL, lang = NULL, ...) {
      if (is.null(cur_db())) { alert(trs("No database is open.")); return(invisible(NULL)) }
      do_preview(request = request, column = column, basis = basis, lang = lang)
    }
    acts$cert_approve <- function(request_ids, ...) ap_open(request_ids)
    acts$cert_reject <- function(request_id, ...) rj_open(request_id)
    acts$cert_withdraw <- function(request_id, column_id = NULL, again = FALSE, ...) wd_open(request_id, column_id, again)
    acts$cert_verify_file <- function(...) vf_open()
    acts$job_show <- function(kind, ...) {
      if (identical(kind, "cert_approve")) return(job_show_cert())
      if (is.function(prev_job_show)) prev_job_show(kind, ...) else invisible(FALSE)
    }
    ud$lcqc_db_actions <- acts
    invisible(NULL)
  })
}
