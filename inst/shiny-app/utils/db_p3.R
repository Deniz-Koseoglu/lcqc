# utils/db_p3.R
#
# Shared pieces of the Phase 3 screens of the Database tab (design/phase3_certificates_spec.md 6, 8; WP5 unit B1).
# Later units use these and keep their own helpers in their own files (prefixed db_<unit>_). Code labels come from
# the package (lcqc::lcqc_labels()), never from the JSON files.
#
#   db_lang(session)                 the session's language ("en", "ru" or "tr": the root input selected_language);
#                                    a language code given instead of a session is returned as it is
#   db_lbl(lang, group, code)        label(s) of package code(s) (lcqc_labels(), cached); the raw code when this LCQC
#                                    has no label (also when the group does not exist yet)
#   db_flag_text(flag, lang)         label of a stored flag; "<flag>:<peak>" gives "<label> (<peak>)"
#   db_flag_blocking(flags)          TRUE for the flags that need an acknowledgement (lcqc_flags(); unknown: TRUE)
#   db_rule_rows_ui(check, tr, lang, only_problems)   the rows of lcqc_db_certificate_check() (or a refusal's $rules)
#                                    with OK / warning / refused icons and their messages in the language
#   db_acks_ui(ns, flags, lang, id, default, tr)   one reason box per blocking flag (default: reasons by flag)
#   db_acks_value(input, flags, id)  the reasons typed, a list named by flag (empty boxes left out)
#   db_verdict_source_icon(vsrc, lang)     the icon of a verdict source (auto, manual, override, group) with its label
#   db_cert_mark(cert_state, tr)     the certificate mark of a column (issued, pending, review); NULL otherwise
#   db_fmt_num(x, lang, decimals)    a number for the screen: decimal comma in RU and TR, thin-space thousands
#   db_p3_ready(session, tr)         TRUE when the database is open, schema 2 (LCQC 1.4.0) and writable; otherwise
#                                    the reason (text) with attr(, "why") = "none", "upgrade" or "readonly"
#   db_p3_upgrade_note(tr)           the note shown on Phase 3 screens of a database not yet upgraded

`%||%` <- function(x, y) if (is.null(x)) y else x

.db_p3_cache <- new.env(parent = emptyenv())

db_lang <- function(session = shiny::getDefaultReactiveDomain()) {
  if (is.character(session)) {
    l <- tolower(session[1])
    return(if (!is.na(l) && l %in% c("en", "ru", "tr")) l else "en")
  }
  if (is.null(session)) return("en")
  root <- tryCatch(session$rootScope(), error = function(e) session)
  get <- function() root$input$selected_language
  l <- tryCatch(get(), error = function(e) tryCatch(shiny::isolate(get()), error = function(e) NULL))
  l <- if (is.null(l) || !length(l)) NA_character_ else tolower(as.character(l[1]))
  if (!is.na(l) && l %in% c("en", "ru", "tr")) l else "en"
}

# The labels of one group in one language (named character; empty when the group is unknown to this LCQC).
.db_labels <- function(lang, group) {
  key <- paste(lang, group)
  if (is.null(.db_p3_cache[[key]])) {
    .db_p3_cache[[key]] <- tryCatch(lcqc::lcqc_labels(lang, group),
                                    error = function(e) stats::setNames(character(0), character(0)))
  }
  .db_p3_cache[[key]]
}

db_lbl <- function(lang, group, code) {
  lang <- db_lang(lang)
  code <- as.character(code)
  if (!length(code)) return(character(0))
  lab <- .db_labels(lang, group)
  out <- unname(lab[code])
  miss <- is.na(out)
  out[miss] <- code[miss]
  out
}

db_flag_text <- function(flag, lang = "en") {
  flag <- as.character(flag)
  if (!length(flag)) return(character(0))
  base <- sub(":.*$", "", flag)
  sfx <- ifelse(grepl(":", flag, fixed = TRUE), sub("^[^:]*:", "", flag), NA_character_)
  lab <- db_lbl(lang, "flag", base)
  ifelse(is.na(sfx) | !nzchar(sfx), lab, paste0(lab, " (", sfx, ")"))
}

db_flag_blocking <- function(flags) {
  flags <- as.character(flags)
  if (!length(flags)) return(logical(0))
  tab <- tryCatch(lcqc::lcqc_flags(), error = function(e) NULL)
  base <- sub(":.*$", "", flags)
  if (is.null(tab)) return(rep(TRUE, length(flags)))
  b <- tab$blocking[match(base, tab$flag)]
  b[is.na(b)] <- TRUE
  as.logical(b)
}

# The text of a certificate rule row in a language (parameters filled in), as the package words it.
.db_rule_text <- function(code, params = list(), lang = "en") {
  txt <- tryCatch(lcqc:::.lcqc_cert_rule_text(code, params %||% list(), lang = lang), error = function(e) NULL)
  if (is.null(txt) || !length(txt) || is.na(txt[1])) code else as.character(txt[1])
}

db_rule_rows_ui <- function(check, tr = function(x) x, lang = "en", only_problems = FALSE) {
  if (is.null(check) || !is.data.frame(check) || !nrow(check)) return(NULL)
  lang <- db_lang(lang)
  rows <- check
  if (isTRUE(only_problems)) rows <- rows[rows$state != "ok", , drop = FALSE]
  if (!nrow(rows)) return(NULL)
  params <- if (!is.null(rows$params)) rows$params else rep(list(list()), nrow(rows))
  tags$ul(class = "lcqc-db-rules", style = "list-style: none; padding-left: 0; margin: 4px 0;",
          lapply(seq_len(nrow(rows)), function(i) {
            st <- as.character(rows$state[i])
            ic <- switch(st, ok = icon("circle-check", class = "lcqc-db-ok"),
                         warn = icon("triangle-exclamation", class = "lcqc-db-warn"),
                         refuse = icon("circle-xmark", class = "lcqc-db-err"),
                         icon("circle-question", class = "lcqc-db-muted"))
            word <- switch(st, ok = tr("OK"), warn = tr("Warning"), refuse = tr("Refused"), st)
            tags$li(`data-state` = st, `data-code` = rows$code[i], title = word,
                    ic, " ", .db_rule_text(rows$code[i], params[[i]], lang))
          }))
}

db_acks_ui <- function(ns, flags, lang = "en", id = "ack", default = NULL, tr = function(x) x) {
  flags <- unique(as.character(flags))
  flags <- flags[db_flag_blocking(flags)]
  if (!length(flags)) return(NULL)
  lang <- db_lang(lang)
  div(class = "lcqc-db-acks",
      tags$p(tags$strong(tr("Flags to acknowledge")), " ",
             tags$span(class = "lcqc-db-muted", tr("Give a reason for each flag."))),
      lapply(seq_along(flags), function(i) {
        val <- if (!is.null(default)) default[[flags[i]]] %||% "" else ""
        textAreaInput(ns(paste0(id, "_", i)), paste0(db_flag_text(flags[i], lang), " *"),
                      value = paste(as.character(unlist(val)), collapse = " "), width = "100%", rows = 2,
                      resize = "vertical")
      }))
}

db_acks_value <- function(input, flags, id = "ack") {
  flags <- unique(as.character(flags))
  flags <- flags[db_flag_blocking(flags)]
  out <- list()
  for (i in seq_along(flags)) {
    v <- input[[paste0(id, "_", i)]]
    v <- if (is.null(v) || !length(v)) "" else trimws(as.character(v[1]))
    if (nzchar(v)) out[[flags[i]]] <- v
  }
  out
}

db_verdict_source_icon <- function(vsrc, lang = "en") {
  # (the argument is not called 'source': test-shiny-syntax.R counts every 'source' symbol as a nested source() call)
  if (is.null(vsrc) || !length(vsrc) || is.na(vsrc[1]) || !nzchar(vsrc[1])) return(NULL)
  s <- as.character(vsrc[1])
  ic <- switch(s, auto = "gears", manual = "hand", override = "hand-point-up", group = "layer-group", "circle-question")
  tags$span(class = paste0("lcqc-db-vsrc lcqc-db-vsrc-", s), title = db_lbl(lang, "verdict_source", s),
            `data-source` = s, icon(ic))
}

DB_CERT_MARKS <- list(
  issued = list(sym = "\u2713", label = "Certificate issued", cls = "lcqc-db-cert-issued"),
  pending = list(sym = "\u29d7", label = "Certificate waiting for approval", cls = "lcqc-db-cert-pending"),
  review = list(sym = "!", label = "Certificate to review", cls = "lcqc-db-cert-review")
)

db_cert_mark <- function(cert_state, tr = function(x) x) {
  if (is.null(cert_state) || !length(cert_state) || is.na(cert_state[1])) return(NULL)
  m <- DB_CERT_MARKS[[as.character(cert_state[1])]]
  if (is.null(m)) return(NULL)
  tags$span(class = paste("lcqc-db-tile-mark lcqc-db-cert-mark", m$cls), title = tr(m$label),
            `data-cert` = as.character(cert_state[1]), m$sym)
}

db_fmt_num <- function(x, lang = "en", decimals = NA) {
  x <- suppressWarnings(as.numeric(x))
  if (!length(x)) return(character(0))
  lang <- db_lang(lang)
  d <- rep_len(suppressWarnings(as.integer(decimals)), length(x))
  v <- ifelse(is.na(d), signif(x, 4), x)
  out <- tryCatch(lcqc:::.lcqc_format_number(v, d, lang), error = function(e) NULL)
  if (is.null(out)) {
    out <- format(v, trim = TRUE, scientific = FALSE)
    if (lang %in% c("ru", "tr")) out <- sub(".", ",", out, fixed = TRUE)
  }
  out[is.na(x)] <- ""
  out
}

db_p3_upgrade_note <- function(tr = function(x) x) {
  div(class = "lcqc-db-readonly-note", icon("circle-up"), " ",
      tr("Certificates, batches and method specifications need the database upgrade of LCQC 1.4.0 (Database > Settings > Upgrade)."))
}

db_p3_ready <- function(session = shiny::getDefaultReactiveDomain(), tr = function(x) x) {
  ud <- session$userData
  db <- if (is.function(ud$lcqc_db)) ud$lcqc_db() else NULL
  why <- function(text, code) structure(text, why = code)
  if (is.null(db)) return(why(tr("No database is open."), "none"))
  schema <- suppressWarnings(as.integer(db$schema %||% NA))
  if (is.na(schema) || schema < 2L) {
    return(why(tr("Certificates, batches and method specifications need the database upgrade of LCQC 1.4.0 (Database > Settings > Upgrade)."),
               "upgrade"))
  }
  r <- db_readonly_reason(session, tr)
  if (!is.null(r)) return(why(r, "readonly"))
  TRUE
}
