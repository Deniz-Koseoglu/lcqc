# ui_modules/db_cert_ui.R
#
# The certificate dialogs of the Database tab (design/phase3_certificates_spec.md 5.5-5.7, 6.7, 6.10 verify; WP5 unit
# U-CERT). db_cert_dialogs_ui() is the shared module's UI (LCQC_DB_SHARED, placed below the pages by db_ui()): a hidden
# download link the dialogs use. The dialog builders below are called by server_modules/db_cert_server.R; every input
# id is in the module's namespace (db-cert_dialogs-...), so nothing here is saved with an analysis.
#
#   db_cert_dialogs_ui(id, i18n)                  the hidden download link
#   db_cert_guide_ui(tr)                          the guide line of 5.5 (R24): reissue / void / retest / add language
#   db_cert_lang_choices(codes, lang)             rendition codes named by their labels (lcqc_labels "cert_lang")
#   db_cert_request_ui(ns, tr, info, langs)       the Request dialog (checks, languages, acknowledgements, deviation)
#   db_cert_bulk_ui(ns, tr, n_ok)                 the bulk request dialog
#   db_cert_reissue_ui / db_cert_void_ui / db_cert_add_language_ui / db_cert_verify_ui / db_cert_approve_ui

DB_CERT_GUIDE <- paste("Reissue: the certificate was wrong but the test is right (a typo, the template, a retest).",
                       "Void: the certificate must not exist (wrong column, wrong data). Retest: a new injection.",
                       "Add language: another rendition of the same certificate.")

db_cert_dialogs_ui <- function(id, i18n) {
  ns <- NS(id)
  div(class = "lcqc-db-cert-dialogs", style = "display: none;", downloadLink(ns("dl"), "download"))
}

db_cert_guide_ui <- function(tr) {
  div(class = "lcqc-db-banner lcqc-db-banner-info lcqc-db-cert-guide", icon("circle-info"), " ", tr(DB_CERT_GUIDE))
}

db_cert_lang_choices <- function(codes, lang = "en") {
  codes <- as.character(codes)
  if (!length(codes)) return(character(0))
  stats::setNames(codes, paste0(db_lbl(lang, "cert_lang", codes), " (", toupper(codes), ")"))
}

# A line "label: value" of a dialog's header.
db_cert_kv <- function(label, value) {
  if (is.null(value) || !length(value) || all(is.na(value)) || !nzchar(paste(value, collapse = ""))) return(NULL)
  tags$div(class = "lcqc-db-cert-kv", tags$span(class = "lcqc-db-muted", paste0(label, ":")), " ",
           tags$strong(paste(value, collapse = ", ")))
}

db_cert_request_ui <- function(ns, tr, info, langs = NULL, lang = "en") {
  choices <- db_cert_lang_choices(info$allowed, lang)
  modalDialog(
    title = tr("Request certificate"), size = "l", easyClose = FALSE,
    div(class = "lcqc-db-cert-head",
        db_cert_kv(tr("Serial number"), info$serial),
        db_cert_kv(tr("Product"), info$part_number),
        db_cert_kv(tr("Basis"), info$basis_label),
        db_cert_kv(tr("Template"), info$template_label)),
    tags$h5(tr("Checks")),
    uiOutput(ns("req_checks")),
    uiOutput(ns("req_detail")),
    if (length(choices)) {
      selectizeInput(ns("req_langs"), tr("Languages"), choices = choices, selected = langs %||% info$default_langs,
                     multiple = TRUE, width = "100%")
    },
    uiOutput(ns("req_extra")),
    footer = tagList(modalButton(tr("Cancel")),
                     actionButton(ns("req_check"), tr("Check again"), icon = icon("rotate")),
                     actionButton(ns("req_preview"), tr("Preview"), icon = icon("eye")),
                     actionButton(ns("req_go"), tr("Send the request"), icon = icon("stamp"), class = "btn-primary"))
  )
}

db_cert_bulk_ui <- function(ns, tr, n_ok) {
  modalDialog(
    title = tr("Request certificates"), size = "l", easyClose = FALSE,
    uiOutput(ns("bulk_body")),
    footer = tagList(modalButton(tr("Close")),
                     actionButton(ns("bulk_go"), sub("{n}", n_ok, tr("Request {n} certificates"), fixed = TRUE),
                                  icon = icon("stamp"), class = "btn-primary",
                                  disabled = if (n_ok < 1L) "disabled"))
  )
}

# The header of a certificate in the reissue, void and add-language dialogs.
db_cert_doc_head <- function(tr, cert) {
  div(class = "lcqc-db-cert-head",
      db_cert_kv(tr("Certificate"), paste0(cert$number, " rev. ", cert$revision)),
      db_cert_kv(tr("Serial number"), cert$serial),
      db_cert_kv(tr("Languages"), toupper(cert$langs)))
}

db_cert_reissue_ui <- function(ns, tr, cert, lang = "en") {
  modalDialog(
    title = tr("Reissue certificate"), size = "l", easyClose = FALSE,
    db_cert_guide_ui(tr),
    db_cert_doc_head(tr, cert),
    tags$p(tr("A new revision with the same number is requested from the current test and the current template; it is approved like any request, and its approval replaces this revision.")),
    selectizeInput(ns("ri_langs"), tr("Languages"), choices = db_cert_lang_choices(cert$allowed, lang),
                   selected = cert$langs, multiple = TRUE, width = "100%"),
    uiOutput(ns("ri_extra")),
    db_reason_ui(ns, "ri_reason", "Reason", tr = tr),
    footer = tagList(modalButton(tr("Cancel")), actionButton(ns("ri_go"), tr("Reissue"), class = "btn-primary"))
  )
}

db_cert_void_ui <- function(ns, tr, cert, shipments = NULL) {
  sh <- if (!is.null(shipments) && nrow(shipments)) {
    df <- data.frame(a = db_txt(shipments$order_ref), b = db_txt(shipments$shipped_on), c = db_txt(shipments$returned_on),
                     stringsAsFactors = FALSE)
    names(df) <- c(tr("Order reference"), tr("Shipped on"), tr("Returned on"))
    tagList(tags$h5(tr("Shipments of this column")), db_html_table(df),
            textInput(ns("vo_notified"), tr("Customer notified (date and how)"), width = "100%"))
  }
  modalDialog(
    title = tr("Void certificate"), size = "l", easyClose = FALSE,
    db_cert_guide_ui(tr),
    db_cert_doc_head(tr, cert),
    tags$p(tr("The certificate becomes void and its number stays used. The column needs a new certificate before it can be shipped again.")),
    sh,
    db_reason_ui(ns, "vo_reason", "Reason", tr = tr),
    footer = tagList(modalButton(tr("Cancel")), actionButton(ns("vo_go"), tr("Void"), class = "btn-danger"))
  )
}

db_cert_add_language_ui <- function(ns, tr, cert, free, lang = "en") {
  modalDialog(
    title = tr("Add language"), easyClose = FALSE,
    db_cert_guide_ui(tr),
    db_cert_doc_head(tr, cert),
    tags$p(tr("The new rendition is drawn from the stored certificate: it states exactly what the certificate states, with the same number and verification code.")),
    selectInput(ns("al_lang"), tr("Language"), choices = db_cert_lang_choices(free, lang), width = "100%"),
    footer = tagList(modalButton(tr("Cancel")), actionButton(ns("al_go"), tr("Add language"), class = "btn-primary"))
  )
}

db_cert_verify_ui <- function(ns, tr) {
  modalDialog(
    title = tr("Verify a certificate PDF"), size = "l", easyClose = FALSE,
    tags$p(tr("The verification code printed on the certificate is the main check: a re-saved or stamped PDF is no longer the issued file, but its code still finds the certificate.")),
    fileInput(ns("vf_file"), tr("Certificate PDF"), accept = c(".pdf", "application/pdf"), width = "100%"),
    textInput(ns("vf_text"), tr("Or a certificate number or verification code"), width = "100%"),
    uiOutput(ns("vf_result")),
    footer = tagList(modalButton(tr("Close")),
                     actionButton(ns("vf_go"), tr("Verify"), icon = icon("magnifying-glass"), class = "btn-primary"))
  )
}

db_cert_approve_ui <- function(ns, tr, n, body) {
  modalDialog(
    title = tr("Approve certificates"), size = "l", easyClose = FALSE,
    body,
    textAreaInput(ns("ap_note"), tr("Approval note (optional)"), width = "100%", rows = 2, resize = "vertical"),
    footer = tagList(modalButton(tr("Cancel")),
                     actionButton(ns("ap_go"), paste0(tr("Approve"), " (", n, ")"), icon = icon("stamp"),
                                  class = "btn-primary"))
  )
}
