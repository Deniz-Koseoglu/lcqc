# utils/db_pages.R
#
# Shared pieces of the registry pages of the Database tab (Columns, Lots, Products & methods, Registers, Settings;
# design/phase2_database_spec.md 4.5, 4.7, 4.10): code labels (shown raw in grey when this LCQC has no label, 3.4),
# status badges and colours, the tile board, small tables, dates, the modal bookkeeping (so tests see which dialog
# is open), edit buttons that are disabled with the reason on a read-only database, and the long background tasks
# (backup, check, restore, move, upgrade) that must not hold up the app.
#
#   db_code_text(kind, code, tr)   label of a code (status, verdict, kind, event action, problem code, ...)
#   db_badge(kind, code, tr)       a coloured badge (unknown codes: the raw code in grey)
#   db_tile_board(cols, ns_input, tr)   one tile per column (colour = status, retest and attention marks)
#   db_lot_summary(cols, lot, tr)  "Lot L2612 \u00b7 50015-150 \u00b7 24 columns: 3 packed \u00b7 1 in test \u00b7 ..."
#   db_write_button(ns_id, label, icon, session, tr, class)   an edit button, disabled with the reason when read-only
#   db_readonly_note(session, tr)  the reason why editing is off (NULL when writable)
#   db_modal(session, ui, name) / db_modal_close(session)   showModal/removeModal that remember the open dialog's
#                                  name in session$userData$lcqc_db_modal (tests read it)
#   db_reason_ui(ns, id, label, value)   a reason box
#   db_fmt_date(x), db_fmt_time(x), db_fmt_bytes(x), db_num(x)
#   db_bg_task(fun, args, on_done, on_error, session, label)   a long package call in its own background R process
#                                  (callr::r_bg) with a progress modal; at once in this process with lcqc.db_io_sync

`%||%` <- function(x, y) if (is.null(x)) y else x
`%|na|%` <- function(x, y) if (is.null(x) || !length(x) || is.na(x[1])) y else x

# English labels (translation keys in zz_db_tables.json) of the codes the database stores.
DB_CODE_LABELS <- list(
  column = c(packed = "Column packed", in_test = "Column in test", passed = "Column passed", failed = "Column failed",
             shipped = "Column shipped", returned = "Column returned", scrapped = "Column scrapped",
             void = "Column void"),
  lot = c(open = "Lot open", blocked = "Lot blocked", closed = "Lot closed"),
  method_version = c(draft = "Version draft", approved = "Version approved", retired = "Version retired"),
  record = c(active = "Record active", retired = "Record retired"),
  verdict = c(pass = "Verdict: pass", fail = "Verdict: fail", none = "Verdict: undecided"),
  policy = c(warn = "Pattern policy: warn", refuse = "Pattern policy: refuse"),
  lot_kind = c(media = "Media lot", packing = "Packing lot"),
  attention = c(release_basis_changed = "Release basis changed"),
  document_kind = c(test_report = "Test report document", lot_coa = "Lot certificate (CoA)",
                    media_coa = "Media certificate (CoA)", trace_report = "Trace report document",
                    other = "Other document", column_certificate = "Column test certificate",
                    lot_certificate = "Lot certificate of analysis", batch_report = "Batch report"),
  purpose = c(column_test = "Purpose: column test", reference = "Purpose: reference",
              system_check = "Purpose: system check", other = "Purpose: other"),
  instrument_source = c(metadata = "Instrument from the file", remembered = "Instrument not confirmed",
                        chosen = "Instrument chosen"),
  action = c(create = "Record created", update = "Record changed", status = "Status changed",
             link = "Analysis linked", relation = "Relation corrected", verdict = "Verdict changed",
             invalidate = "Analysis invalidated", ship = "Column shipped (event)", `return` = "Column returned (event)",
             unship = "Shipping undone", repack = "Column repacked", attention = "Attention raised",
             attention_resolved = "Attention resolved", import = "Records imported", migrate = "Database upgraded",
             backup = "Database backed up", check = "Database checked", move = "Database moved (event)",
             restore = "Database restored", recovered = "Interrupted write recovered",
             went_back = "Continued after the database went back", archive_issue = "Archive problem found"),
  ship_problem = c(not_found = "Serial not in the database", duplicate_input = "Scanned twice",
                   already_shipped = "Already shipped", not_passed = "Not passed",
                   lot_blocked = "Lot or parent lot blocked", attention = "Attention not resolved",
                   reason_needed = "Returned column: a reason is needed",
                   no_certificate = "No issued certificate", certificate_review = "Certificate to review",
                   no_template = "No certificate template"),
  add_problem = c(empty = "Empty serial", duplicate_input = "Listed twice", exists = "Exists already",
                  pattern = "Does not match the serial pattern", pattern_refused = "Refused by the serial pattern"),
  snapshot_kind = c(daily = "Daily snapshot", before_schema = "Snapshot before an upgrade",
                    external = "Second backup snapshot", other = "Other snapshot"),
  import_action = c(create = "Import: new record", update = "Import: fill empty fields",
                    skip = "Import: skip (exists)", error = "Import: error"),
  check_status = c(ok = "Check passed", problems = "Problems found", failed = "Check could not run"),
  severity = c(error = "Severity: error", warning = "Severity: warning", info = "Severity: note")
)

# Colours of the column statuses (tiles, badges) and of the other codes.
DB_STATUS_COLORS <- c(packed = "#9e9e9e", in_test = "#1976d2", passed = "#2e7d32", failed = "#c62828",
                      shipped = "#6a1b9a", returned = "#ef6c00", scrapped = "#424242", void = "#bdbdbd",
                      open = "#2e7d32", blocked = "#c62828", closed = "#757575", draft = "#1976d2",
                      approved = "#2e7d32", retired = "#757575", active = "#2e7d32", pass = "#2e7d32",
                      fail = "#c62828", none = "#9e9e9e", ok = "#2e7d32", problems = "#ef6c00", failed_check = "#c62828",
                      error = "#c62828", warning = "#ef6c00", info = "#1976d2")

db_known_code <- function(kind, code) {
  !is.null(code) && length(code) == 1L && !is.na(code) && !is.null(DB_CODE_LABELS[[kind]]) &&
    code %in% names(DB_CODE_LABELS[[kind]])
}

# Kinds whose codes without an app label take the package's label (lcqc_labels(), Phase 3: e.g. the event actions
# evaluate, request, approve, issue, void, ...).
DB_CODE_GROUPS <- c(action = "event_action", document_kind = "document_kind")

# The translated label of a code; a code this LCQC has no label for is returned as it is (shown raw, 3.4).
db_code_text <- function(kind, code, tr = function(x) x, lang = NULL) {
  if (is.null(code) || !length(code) || is.na(code[1]) || !nzchar(code[1])) return("\u2014")
  code <- as.character(code[1])
  if (db_known_code(kind, code)) return(tr(DB_CODE_LABELS[[kind]][[code]]))
  if (kind %in% names(DB_CODE_GROUPS)) {
    return(db_lbl(lang %||% db_lang(shiny::getDefaultReactiveDomain()), DB_CODE_GROUPS[[kind]], code))
  }
  code
}

db_badge <- function(kind, code, tr = function(x) x) {
  if (is.null(code) || !length(code) || is.na(code[1])) return(tags$span(class = "lcqc-db-raw", "\u2014"))
  code <- as.character(code[1])
  if (!db_known_code(kind, code)) return(tags$span(class = "lcqc-db-raw lcqc-db-badge-raw", title = code, code))
  col <- if (identical(kind, "check_status") && identical(code, "failed")) DB_STATUS_COLORS[["failed_check"]] else
    DB_STATUS_COLORS[code] %||% "#757575"
  if (is.na(col)) col <- "#757575"
  tags$span(class = "lcqc-db-badge", style = paste0("background:", col, ";"), db_code_text(kind, code, tr))
}

# ---- formatting ---------------------------------------------------------------------------------------------------

db_fmt_date <- function(x) {
  x <- as.character(x)
  out <- ifelse(is.na(x) | !nzchar(x), "", substr(x, 1, 10))
  out
}

# A stored UTC time ("2026-12-20T10:41:02.123Z") in this computer's time zone, to the minute.
db_fmt_time <- function(x) {
  x <- as.character(x)
  t <- suppressWarnings(as.POSIXct(sub("Z$", "", sub("T", " ", x)), tz = "UTC", format = "%Y-%m-%d %H:%M:%OS"))
  ifelse(is.na(t), ifelse(is.na(x), "", x), format(t, "%Y-%m-%d %H:%M", tz = ""))
}

db_fmt_bytes <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  if (!length(x) || is.na(x)) return("\u2014")
  u <- c("B", "KB", "MB", "GB", "TB")
  i <- if (x < 1) 1 else min(length(u), floor(log(x, 1024)) + 1)
  paste(format(round(x / 1024^(i - 1), if (i == 1) 0 else 1), nsmall = if (i == 1) 0 else 1), u[i])
}

db_num <- function(x, digits = 4) {
  x <- suppressWarnings(as.numeric(x))
  ifelse(is.na(x), "", format(signif(x, digits), big.mark = "", scientific = FALSE, trim = TRUE))
}

db_txt <- function(x) {
  x <- as.character(x)
  ifelse(is.na(x), "", x)
}

# A text input value as NA when empty.
db_val <- function(x) {
  x <- if (is.null(x) || !length(x)) NA_character_ else trimws(as.character(x[1]))
  if (is.na(x) || !nzchar(x)) NA_character_ else x
}
db_date_val <- function(x) {
  if (is.null(x) || !length(x) || is.na(x[1])) return(NA_character_)
  format(as.Date(x[1]))
}

# A date input that may start empty (value = NA; shiny warns about NA although it shows an empty box, as wanted).
db_date_input <- function(inputId, label, value = NA, ...) suppressWarnings(dateInput(inputId, label, value = value, ...))

# The lines of a text box (scanned or pasted serial numbers), trimmed, without empty lines.
db_lines <- function(x) {
  if (is.null(x) || !length(x) || is.na(x[1])) return(character(0))
  l <- trimws(unlist(strsplit(as.character(x), "[\r\n]+")))
  l[nzchar(l)]
}

# ---- read-only state, edit buttons ----------------------------------------------------------------------------------

# Why nothing can be edited now (translated), or NULL when the database is writable.
db_readonly_reason <- function(session, tr = function(x) x) {
  ud <- session$userData
  db <- if (is.function(ud$lcqc_db)) ud$lcqc_db() else NULL
  if (is.null(db)) return(tr("No database is open."))
  if (!isTRUE(db$readonly)) return(NULL)
  st <- if (is.function(ud$lcqc_db_state)) ud$lcqc_db_state() else list(state = "readonly")
  tx <- db_state_text(st, tr)
  paste0(tx$title, ": ", tx$text)
}

db_readonly_note <- function(session, tr = function(x) x) {
  r <- db_readonly_reason(session, tr)
  if (is.null(r)) return(NULL)
  div(class = "lcqc-db-readonly-note", icon("lock"), " ", tr("Editing is off."), " ", r)
}

# An action button that changes the database: disabled, with the reason as its tooltip, when the database is
# read-only (the server refuses such a write anyway, db_call(write = TRUE)).
db_write_button <- function(id, label, icon_name = NULL, session, tr = function(x) x, class = "btn-default btn-sm",
                            ...) {
  reason <- db_readonly_reason(session, tr)
  b <- actionButton(id, label, icon = if (!is.null(icon_name)) icon(icon_name), class = class, ...)
  if (!is.null(reason)) {
    b <- htmltools::tagAppendAttributes(b, disabled = "disabled", title = reason, class = "lcqc-db-locked")
  }
  b
}

# ---- modals --------------------------------------------------------------------------------------------------------

db_modal <- function(session, ui, name) {
  session$userData$lcqc_db_modal <- name
  showModal(ui, session = session)
  invisible(name)
}
db_modal_close <- function(session) {
  session$userData$lcqc_db_modal <- NULL
  removeModal(session = session)
  invisible(NULL)
}

db_reason_ui <- function(ns, id = "reason", label = "Reason", value = "", tr = function(x) x, required = TRUE) {
  textAreaInput(ns(id), if (required) paste0(tr(label), " *") else tr(label), value = value, width = "100%",
                rows = 2, resize = "vertical")
}

# A prompt for a reason (and confirmation) before a change: shows a modal with the text and a reason box; the button
# ns(ok_id) is observed by the caller, which reads input[[reason_id]].
db_reason_modal <- function(session, ns, name, title, text, ok_id, ok_label, tr = function(x) x, reason = TRUE,
                            extra = NULL, ok_class = "btn-primary", reason_id = "reason") {
  db_modal(session, modalDialog(
    title = title, easyClose = FALSE,
    if (!is.null(text)) tags$p(text),
    extra,
    if (isTRUE(reason)) db_reason_ui(ns, reason_id, "Reason", tr = tr),
    footer = tagList(modalButton(tr("Cancel")), actionButton(ns(ok_id), ok_label, class = ok_class))
  ), name)
}

# ---- tile board and lot summary --------------------------------------------------------------------------------------

# One tile per column of 'cols' (lcqc_db_list(db, "column") rows): colour = status; a retest mark (n_retests), an
# attention mark, the certificate mark (cert_state: issued, pending, review; db_cert_mark()) and the One-off spec mark
# (spec_source "one_off"), each when the column is there. A click sets the input 'input_id' to the column id.
db_tile_board <- function(cols, input_id, tr = function(x) x) {
  if (is.null(cols) || !nrow(cols)) return(tags$p(class = "lcqc-db-muted", tr("No columns.")))
  tiles <- lapply(seq_len(nrow(cols)), function(i) {
    st <- as.character(cols$status[i])
    col <- DB_STATUS_COLORS[st]
    if (is.na(col)) col <- "#bdbdbd"
    att <- !is.null(cols$attention) && !is.na(cols$attention[i])
    nre <- suppressWarnings(as.numeric(cols$n_retests[i] %||% 0))
    cs <- if (!is.null(cols$cert_state)) as.character(cols$cert_state[i]) else NA_character_
    cmark <- db_cert_mark(cs, tr)
    oneoff <- !is.null(cols$spec_source) && identical(as.character(cols$spec_source[i]), "one_off")
    tip <- paste0(cols$serial[i], " \u00b7 ", db_code_text("column", st, tr),
                  if (!is.null(cols$latest_verdict)) paste0(" \u00b7 ", db_code_text("verdict", cols$latest_verdict[i], tr)),
                  if (att) paste0(" \u00b7 ", tr("Attention")),
                  if (!is.null(cmark)) paste0(" \u00b7 ", tr(DB_CERT_MARKS[[cs]]$label)),
                  if (oneoff) paste0(" \u00b7 ", tr("One-off spec")))
    tags$button(
      type = "button", class = paste("lcqc-db-tile", if (att) "lcqc-db-tile-att"), title = tip,
      style = paste0("background:", col, ";"), `data-status` = st, `data-serial` = cols$serial[i],
      onclick = sprintf("Shiny.setInputValue('%s', %s, {priority: 'event'});", input_id,
                        format(cols$column_id[i], scientific = FALSE)),
      cols$serial[i],
      if (!is.na(nre) && nre > 0) tags$span(class = "lcqc-db-tile-mark", title = tr("Retested"), paste0("\u21bb", nre)),
      if (att) tags$span(class = "lcqc-db-tile-mark", icon("triangle-exclamation")),
      cmark,
      if (oneoff) tags$span(class = "lcqc-db-tile-mark lcqc-db-oneoff-mark", title = tr("One-off spec"), "1\u00d7")
    )
  })
  div(class = "lcqc-db-board", tiles)
}

# The counts of a lot's columns by status, in the order of the status codes.
db_status_counts <- function(cols) {
  codes <- names(DB_CODE_LABELS$column)
  st <- as.character(cols$status %||% character(0))
  n <- vapply(codes, function(s) sum(st == s), integer(1))
  extra <- setdiff(unique(st), codes)
  if (length(extra)) n <- c(n, vapply(extra, function(s) sum(st == s), integer(1)))
  n
}

db_lot_summary <- function(cols, lot_number, tr = function(x) x) {
  n <- db_status_counts(cols)
  pn <- unique(stats::na.omit(as.character(cols$part_number)))
  shown <- n[n > 0 | names(n) %in% c("packed", "in_test", "passed", "failed", "shipped")]
  parts <- vapply(names(shown), function(s) paste(shown[[s]], db_code_text("column", s, tr)), "")
  paste0(tr("Lot"), " ", lot_number, if (length(pn)) paste0(" \u00b7 ", paste(pn, collapse = ", ")), " \u00b7 ",
         sprintf(tr("%d columns:"), nrow(cols)), " ", paste(parts, collapse = " \u00b7 "))
}

# ---- tables -----------------------------------------------------------------------------------------------------------

# A plain DT table (one row selectable by default).
db_dt <- function(df, selection = "single", page_length = 25, escape = TRUE, dom = "ftip", order = list(),
                  ...) {
  DT::datatable(df, rownames = FALSE, selection = selection, escape = escape,
                options = list(pageLength = page_length, dom = dom, order = order, autoWidth = FALSE,
                               scrollX = TRUE, ...))
}

# A simple HTML table of a data.frame (in modals and cards; no DT needed).
db_html_table <- function(df, class = "table table-condensed lcqc-db-table", row_style = NULL) {
  if (is.null(df) || !nrow(df)) return(NULL)
  tags$table(class = class,
             tags$thead(tags$tr(lapply(names(df), tags$th))),
             tags$tbody(lapply(seq_len(nrow(df)), function(i) {
               tags$tr(style = if (!is.null(row_style)) row_style[i],
                       lapply(df[i, , drop = TRUE], function(v) tags$td(if (is.list(v)) v[[1]] else v)))
             })))
}

# The events of a record as a table (History): when, who, what, from -> to, reason, details.
db_history_table <- function(ev, tr = function(x) x) {
  if (is.null(ev) || !nrow(ev)) return(tags$p(class = "lcqc-db-muted", tr("No recorded changes.")))
  det <- vapply(ev$detail, function(d) {
    if (is.na(d) || !nzchar(d)) return("")
    x <- tryCatch(jsonlite::fromJSON(d, simplifyVector = FALSE), error = function(e) NULL)
    if (!is.list(x)) return(substr(d, 1, 200))
    one <- function(v) if (is.null(v)) "\u2205" else paste(unlist(v), collapse = ", ")
    s <- vapply(names(x), function(k) {
      v <- x[[k]]
      if (is.list(v) && length(v) == 2L && is.null(names(v))) paste0(k, ": ", one(v[[1]]), " \u2192 ", one(v[[2]]))
      else paste0(k, ": ", one(v))
    }, "")
    substr(paste(s, collapse = "; "), 1, 400)
  }, "", USE.NAMES = FALSE)
  who <- ifelse(is.na(ev$by_name) | !nzchar(ev$by_name), ev$by_login, paste0(ev$by_name, " (", ev$by_login, ")"))
  st <- ifelse(is.na(ev$to_status), "", paste0(db_txt(ev$from_status), " \u2192 ", ev$to_status))
  df <- data.frame(a = db_fmt_time(ev$at), b = who, c = vapply(ev$action, function(a) db_code_text("action", a, tr), "", USE.NAMES = FALSE),
                   d = st, e = db_txt(ev$reason), f = det, stringsAsFactors = FALSE, row.names = NULL)
  names(df) <- c(tr("When"), tr("Who"), tr("What"), tr("Status"), tr("Reason"), tr("Details"))
  div(style = "max-height: 420px; overflow-y: auto;", db_html_table(df))
}

# ---- help icon ------------------------------------------------------------------------------------------------------

# The help icon of a page (help_mds/<key>_<lang>.md through helpfiles.json).
db_help_icon <- function(key, i18n) {
  input_help(title = i18n$t("Help"), markdown_file = i18n$t(paste0(key, "_en")), size = "l", width = 22)
}

# ---- long tasks in a background R process ------------------------------------------------------------------------------

# Backups, checks, restores, moves and upgrades can take minutes (a backup first waits for a quiet moment): they run
# in a separate callr::r_bg() process, so neither the app nor the session's I/O queue (saves, probes) waits for them.
# 'fun' is self-contained (lcqc:: names only). A progress modal is shown while it runs. Exactly one of on_done(value)
# / on_error(cnd) is called (isolated, in the session's domain); the condition keeps its class. With the option
# lcqc.db_io_sync = TRUE (tests, no callr) the task runs at once in this process.
db_bg_task <- function(fun, args = list(), on_done = NULL, on_error = NULL, session = shiny::getDefaultReactiveDomain(),
                       label = NULL, progress = TRUE) {
  tr <- db_tr(session)
  deliver <- function(cb, x) {
    tryCatch(shiny::isolate(shiny::withReactiveDomain(session, {
      if (isTRUE(progress)) db_modal_close(session)
      if (is.function(cb)) cb(x) else if (inherits(x, "condition")) db_handle_condition(x, session)
    })), error = function(e) message("LCQC: error in a database task callback: ", conditionMessage(e)))
  }
  if (isTRUE(progress)) {
    db_modal(session, modalDialog(
      title = tr("Please wait"), footer = NULL, easyClose = FALSE,
      tags$p(icon("spinner", class = "fa-spin"), " ", label %||% tr("Working on the database..."))
    ), "progress")
  }
  if (.db_io_sync()) {
    res <- .db_io_wrap(fun, args)
    if (isTRUE(res$ok)) deliver(on_done, res$value) else deliver(on_error, res$error)
    return(invisible(NULL))
  }
  if (is.function(fun) && !is.primitive(fun) && !isNamespace(environment(fun))) environment(fun) <- globalenv()
  dev <- .db_io_dev_path()
  proc <- tryCatch(callr::r_bg(function(fun, args, dev, wrap) {
    if (!is.null(dev)) suppressMessages(pkgload::load_all(dev, quiet = TRUE, helpers = FALSE, attach_testthat = FALSE))
    wrap(fun, args)
  }, args = list(fun = fun, args = args, dev = dev, wrap = .db_io_wrap_bg), supervise = TRUE),
  error = function(e) e)
  if (inherits(proc, "condition")) {
    deliver(on_error, proc)
    return(invisible(NULL))
  }
  poll <- function() {
    if (proc$is_alive()) return(later::later(poll, 0.5))
    res <- tryCatch(proc$get_result(), error = function(e) list(ok = FALSE, error = e))
    if (isTRUE(res$ok)) deliver(on_done, res$value) else deliver(on_error, res$error)
  }
  later::later(poll, 0.5)
  if (is.function(session$onSessionEnded)) session$onSessionEnded(function() try(proc$kill(), silent = TRUE))
  invisible(proc)
}
# (the wrapper sent to the background process: no reference to the app's environment)
.db_io_wrap_bg <- function(fun, args) {
  tryCatch(list(ok = TRUE, value = do.call(fun, args)), error = function(e) list(ok = FALSE, error = e))
}
environment(.db_io_wrap_bg) <- globalenv()

# After a write that ran outside db_call() (a background task or an I/O job): the change_seq seen and the refresh.
db_after_write <- function(session, db = shiny::isolate(session$userData$lcqc_db())) {
  if (!is.null(db)) {
    seq <- tryCatch(lcqc:::.lcqc_db_last_seq(db), error = function(e) NA_real_)
    seen <- lcqc_prefs_seen(db$uid)
    if (.db_went_back(session, db, seen, seq)) {
      db_handle_condition(.db_went_back_cnd(seen, seq), session)
    } else if (!is.na(seq)) {
      session$userData$lcqc_db_seq <- seq
      lcqc_prefs_seen_set(db$uid, seq)
    }
  }
  db_rev_bump(session)
  invisible(NULL)
}

# The CSS of the registry pages (added once by db_pages_css() in each page's UI; duplicates are harmless).
db_pages_css <- function() {
  tags$style(HTML(paste0(
    ".lcqc-db-badge { display: inline-block; padding: 1px 7px; border-radius: 9px; color: #fff; font-size: 11.5px; white-space: nowrap; }",
    ".lcqc-db-badge-raw { font-style: italic; }",
    ".lcqc-db-muted { color: #888; }",
    ".lcqc-db-board { display: flex; flex-wrap: wrap; gap: 5px; margin: 8px 0 12px 0; }",
    ".lcqc-db-tile { border: 0; border-radius: 5px; color: #fff; padding: 6px 8px; min-width: 112px; font-size: 12px; text-align: left; cursor: pointer; }",
    ".lcqc-db-tile:hover { filter: brightness(1.12); }",
    ".lcqc-db-tile-att { outline: 3px solid #f0a500; }",
    ".lcqc-db-tile-mark { margin-left: 6px; font-weight: bold; }",
    ".lcqc-db-toolbar { display: flex; flex-wrap: wrap; gap: 6px; align-items: center; margin: 6px 0 10px 0; }",
    ".lcqc-db-filters { display: flex; flex-wrap: wrap; gap: 10px; align-items: flex-end; }",
    ".lcqc-db-filters .form-group { margin-bottom: 4px; }",
    ".lcqc-db-readonly-note { background: #f4f5f7; border: 1px solid #dee2e6; border-radius: 6px; padding: 6px 10px; margin: 6px 0; color: #555; }",
    ".lcqc-db-section { border-top: 1px solid #eee; margin-top: 12px; padding-top: 8px; }",
    ".lcqc-db-table td, .lcqc-db-table th { padding: 3px 8px !important; font-size: 12.5px; }",
    ".lcqc-db-struck { text-decoration: line-through; color: #999; }",
    ".lcqc-db-ok { color: #2e7d32; } .lcqc-db-warn { color: #b26a00; } .lcqc-db-err { color: #c62828; }",
    ".lcqc-db-kv { display: grid; grid-template-columns: max-content auto; gap: 2px 14px; font-size: 13px; }",
    ".lcqc-db-kv > :nth-child(odd) { color: #666; }",
    ".lcqc-db-att-banner { background: #fff8e1; border: 1px solid #ffe08a; border-radius: 6px; padding: 8px 12px; margin-bottom: 8px; }",
    ".lcqc-db-locked { cursor: not-allowed; }",
    ".lcqc-db-cert-mark { display: inline-block; min-width: 14px; text-align: center; border-radius: 7px; background: rgba(255,255,255,0.25); }",
    ".lcqc-db-cert-review { background: #f0a500; color: #000; }"
  )))
}
