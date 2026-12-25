# server_modules/db_approvals_server.R
#
# Database > Approvals (design/phase3_certificates_spec.md 6.2, 6.7; WP5 unit U-CERT). The pending certificate requests
# (lcqc::lcqc_db_certificate_requests(status = "pending"), read once per database change and filtered here by batch
# number, lot and product), with automatic verdict, blocking flags and how many are acknowledged, deviation, requester,
# age, batch and self-approval. Buttons call the shared certificate dialogs (session$userData$lcqc_db_actions, contract
# C1): Preview, Approve (one or many, active signatories only), Reject (signatories), Withdraw and "Withdraw and request
# again" (the requester or a signatory; for a request refused at approval because its test or template changed). The
# page returns list(badge = reactive(n pending)) for active signatories (contract C4); the count follows the database
# change counter, so requests made on other computers appear with the 30 s poll. A database without the 1.4.0 upgrade
# shows the upgrade note and no badge. Other pages open it filtered with db_navigate("approvals", kind = "batch",
# label = "B-000012").
#
#   db_approvals_rows(rq, batch, lot, product)   the rows of rq that match the filters
#   db_approvals_table(rq, tr, lang)             the table shown (one row per request)

`%||%` <- function(x, y) if (is.null(x)) y else x

db_approvals_rows <- function(rq, batch = NULL, lot = NULL, product = NULL) {
  if (is.null(rq) || !nrow(rq)) return(rq)
  keep <- rep(TRUE, nrow(rq))
  b <- trimws(as.character(batch %||% ""))
  if (length(b) && nzchar(b[1])) {
    dg <- gsub("[^0-9]", "", b[1])
    num <- if (nzchar(dg)) sprintf("B-%06d", as.integer(dg)) else toupper(b[1])
    keep <- keep & vapply(rq$batch_numbers, function(x) num %in% trimws(strsplit(as.character(x %||% ""), ",", fixed = TRUE)[[1]]),
                          logical(1))
  }
  if (!is.null(lot) && length(lot) && nzchar(lot[1])) keep <- keep & rq$lot_number %in% lot
  if (!is.null(product) && length(product) && nzchar(product[1])) keep <- keep & rq$part_number %in% product
  rq[keep, , drop = FALSE]
}

db_approvals_table <- function(rq, tr = function(x) x, lang = "en") {
  n <- NROW(rq)
  if (!n) return(data.frame())
  flags <- vapply(seq_len(n), function(i) {
    fl <- as.character(unlist(rq$flags[[i]]))
    if (!length(fl)) return("")
    ak <- rq$acks[[i]]
    nack <- sum(vapply(fl, function(f) { a <- ak[[f]]; !is.null(a) && length(a) && !is.na(a[1]) && nzchar(a[1]) }, logical(1)))
    paste0(paste(db_flag_text(fl, lang), collapse = "; "), " [", nack, "/", length(fl), " ", tr("acknowledged"), "]")
  }, "")
  df <- data.frame(
    a = paste0(rq$number, ifelse(!is.na(rq$revision) & rq$revision > 0, paste0(" rev. ", rq$revision), "")),
    b = db_txt(rq$serial), c = db_txt(rq$part_number), d = db_txt(rq$lot_number),
    e = ifelse(is.na(rq$auto_verdict), "\u2014", db_lbl(lang, "auto_verdict", rq$auto_verdict)),
    f = flags,
    g = ifelse(is.na(rq$deviation_ref), "", paste0(rq$deviation_ref, ifelse(is.na(rq$deviation_reason), "", paste0(": ", rq$deviation_reason)))),
    h = db_txt(rq$requested_by), i = db_fmt_num(round(rq$age_days, 1), lang, 1),
    j = db_txt(rq$batch_numbers),
    k = ifelse(rq$four_eyes_block, tr("Second person needed"), ifelse(rq$self_approval, tr("Self-approval"), "")),
    stringsAsFactors = FALSE)
  names(df) <- c(tr("Certificate"), tr("Serial number"), tr("Product"), tr("Lot"), tr("Automatic verdict"), tr("Flags"),
                 tr("Deviation"), tr("Requested by"), tr("Age (days)"), tr("Batch"), tr("Approval"))
  df
}

db_approvals_server <- function(id, i18n, sync, config, main_input, main_session, active, ...) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    root <- if (!is.null(main_session)) main_session else session$rootScope()
    ud <- session$userData
    db_app_init(root)
    tr <- function(x) i18n$t(x)
    trs <- db_tr(root)
    lang <- function() db_lang(root)
    act <- function(name) ud$lcqc_db_actions[[name]]

    output$help <- renderUI(if (exists("db_help_icon", mode = "function")) db_help_icon("db_cert_help", i18n))

    state <- reactive({
      ud$lcqc_db()
      ud$lcqc_db_state()
      r <- db_p3_ready(root, tr)
      list(ok = isTRUE(r), why = attr(r, "why") %||% "", text = as.character(r))
    })
    readable <- reactive({ s <- state(); s$ok || identical(s$why, "readonly") })
    signatory <- reactive({
      ud$lcqc_db_rev()
      readable() && db_cert_is_signatory(ud$lcqc_db())
    })
    pending <- reactive({
      ud$lcqc_db_rev()
      if (!readable()) return(NULL)
      db_call(lcqc::lcqc_db_certificate_requests, status = "pending", alert = FALSE, session = root)
    })
    shown <- reactive(db_approvals_rows(pending(), input$f_batch, input$f_lot, input$f_product))

    # (the lot and product filters offer what the pending requests have)
    observe({
      p <- pending()
      lots <- if (NROW(p)) sort(unique(stats::na.omit(p$lot_number))) else character()
      prods <- if (NROW(p)) sort(unique(stats::na.omit(p$part_number))) else character()
      updateSelectizeInput(session, "f_lot", choices = c("", lots), selected = intersect(shiny::isolate(input$f_lot), lots))
      updateSelectizeInput(session, "f_product", choices = c("", prods),
                           selected = intersect(shiny::isolate(input$f_product), prods))
    })
    observeEvent(input$f_clear, {
      updateTextInput(session, "f_batch", value = "")
      updateSelectizeInput(session, "f_lot", selected = "")
      updateSelectizeInput(session, "f_product", selected = "")
    })
    # (opened from another page for a batch: db_navigate("approvals", kind = "batch", label = "B-000012"))
    observeEvent(ud$lcqc_db_nav(), {
      nav <- ud$lcqc_db_nav()
      if (identical(nav$page, "approvals") && identical(nav$kind, "batch")) {
        updateTextInput(session, "f_batch", value = as.character(nav$label %||% nav$id %||% ""))
      }
    }, ignoreInit = TRUE)

    output$note <- renderUI({
      s <- state()
      if (s$ok) return(NULL)
      if (identical(s$why, "upgrade")) return(db_p3_upgrade_note(tr))
      if (identical(s$why, "readonly")) return(db_readonly_note(root, tr))
      div(class = "lcqc-db-readonly-note", icon("circle-info"), " ", s$text)
    })
    output$count <- renderUI({
      if (!readable()) return(NULL)
      p <- pending()
      n <- NROW(p)
      m <- NROW(shown())
      tagList(
        tags$p(`data-count` = n, if (!n) tr("No certificate requests are waiting for approval.") else
          sub("{n}", n, sub("{m}", m, tr("{n} requests waiting for approval ({m} shown)."), fixed = TRUE), fixed = TRUE)),
        if (!signatory()) {
          tags$p(class = "lcqc-db-muted", `data-signatory` = "0", icon("lock"), " ",
                 tr("Only active signatories approve or reject. You can withdraw your own requests."))
        })
    })
    output$actions <- renderUI({
      if (!readable()) return(NULL)
      sig <- signatory()
      div(style = "display: flex; gap: 6px; flex-wrap: wrap; margin-bottom: 8px;",
          actionButton(ns("preview"), tr("Preview"), icon = icon("eye"), class = "btn-default btn-sm"),
          if (sig) db_write_button(ns("approve"), tr("Approve"), "stamp", root, tr, class = "btn-primary btn-sm"),
          if (sig) db_write_button(ns("reject"), tr("Reject"), "ban", root, tr),
          db_write_button(ns("withdraw"), tr("Withdraw"), "rotate-left", root, tr),
          db_write_button(ns("withdraw_again"), tr("Withdraw and request again"), "rotate", root, tr))
    })
    output$list <- DT::renderDT({
      df <- db_approvals_table(shown(), tr, lang())
      if (!nrow(df)) return(NULL)
      db_dt(df, selection = "multiple", page_length = 50, order = list(list(8, "desc")))
    })

    selected <- function() {
      s <- shown()
      i <- input$list_rows_selected
      if (is.null(s) || !length(i)) return(s[0, , drop = FALSE])
      s[i[i <= nrow(s)], , drop = FALSE]
    }
    one <- function(title) {
      s <- selected()
      if (nrow(s) != 1L) {
        db_alert(root, title, trs("Select one request."), "warning")
        return(NULL)
      }
      s
    }
    observeEvent(input$preview, {
      s <- one(trs("Preview"))
      if (!is.null(s)) act("cert_preview")(request = s$request_id)
    })
    observeEvent(input$approve, {
      s <- selected()
      if (!nrow(s)) return(db_alert(root, trs("Approve certificates"), trs("Select the pending requests to approve."), "warning"))
      act("cert_approve")(s$request_id)
    })
    observeEvent(input$reject, {
      s <- one(trs("Reject"))
      if (!is.null(s)) act("cert_reject")(s$request_id)
    })
    withdraw <- function(again) {
      s <- one(trs("Withdraw"))
      if (is.null(s)) return()
      d <- ud$lcqc_db()
      own <- isTRUE(tryCatch(lcqc:::.lcqc_login_same(s$requested_by, d$actor$login), error = function(e) FALSE))
      if (!own && !signatory()) {
        return(db_alert(root, trs("Withdraw"), trs("You can withdraw only your own requests."), "warning"))
      }
      act("cert_withdraw")(s$request_id, column_id = s$column_id, again = again)
    }
    observeEvent(input$withdraw, withdraw(FALSE))
    observeEvent(input$withdraw_again, withdraw(TRUE))

    list(badge = reactive({
      if (!signatory()) return(NULL)
      NROW(pending())
    }))
  })
}
