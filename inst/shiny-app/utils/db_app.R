# utils/db_app.R
#
# Database state of a Shiny session and the one way the app calls the package (design/phase2_database_spec.md 3.2,
# 3.4, 3.6, 5.2). All SQL is in the package; the app calls lcqc::lcqc_db_*() through db_call() or, for file work on
# the database folder, through db_io_job() (utils/db_io.R).
#
# Session contract (session$userData, shared by every module of the session):
#   lcqc_db         reactiveVal: the open 'lcqc_db' object (lcqc::lcqc_db_open()) or NULL. NULL whenever browsing is
#                   impossible (no database, offline, missing, ...). A read-only database is an object with
#                   readonly = TRUE and readonly_reason.
#   lcqc_db_state   reactiveVal: list(state, reason, detail, path, source, db_uid, db_name, moved_to, restored, cloud,
#                   path_warning, schema, meta, lock_probe, seen_seq, now_seq). 'state' is one of the states of 3.4
#                   (none, no_driver, checking, ok, cloud, readonly, upgrade, newer, too_new, corrupt, moved,
#                   different, went_back, single_pc, unreachable, missing, not_lcqc, hot_journal, locked);
#                   'reason' is the database's readonly_reason (NA when writable).
#   lcqc_db_rev     reactiveVal (integer): bumped after every write through db_call(write = TRUE), after a new
#                   database is opened and when the 30 s poll sees a change made by another computer. Every list
#                   that shows database content depends on it: x <- reactive({ session$userData$lcqc_db_rev(); ... })
#   lcqc_db_nav     reactiveVal: the last navigation request list(page, kind, id, label, n) (db_navigate()); the
#                   Database tab switches to 'page', and the page module acts on kind/id (e.g. opens a column card).
#   lcqc_db_outbox_rev  reactiveVal (integer): bumped when the outbox changes.
#   lcqc_db_actions list of functions open(analysis_id), overlay(ids), apply_method(version_id), link(column_id),
#                   save_outbox(entry_id): stubs here; WP4 replaces open, overlay, link and save_outbox, e.g.
#                   session$userData$lcqc_db_actions$open <- function(analysis_id, ...) {...}
#                   apply_method is implemented (utils/db_method.R). Phase 3 (WP5) adds the stubs batch_wizard,
#                   batch_show, job_show, cert_request, cert_bulk_request, cert_reissue, cert_void, cert_add_language,
#                   cert_download, cert_preview, cert_approve, cert_reject, cert_withdraw, cert_verify_file,
#                   open_stored, open_in_workbench and arm_version (db_actions_stubs()), replaced by their units.
#   lcqc_jobs, lcqc_jobs_rev   the background jobs of the session (utils/db_jobs.R)
#   lcqc_i18n, lcqc_sync  the app's translator and shared 'sync' values (for helpers called without them).
#   lcqc_db_alert_hook    optional function(title, text, type) used instead of shinyalert (tests).
#
# Functions:
#   db_app_init(session, i18n, sync)   creates the above (idempotent; app.R calls it first)
#   db_app_start(session)              resolves the configured path (prefs, LCQC_DB_PATH, site file) and connects;
#                                      nothing at all (no DBI, no process) when none is configured
#   db_app_connect(session, path, alert, remember, seen, readonly, src, on_done)   status (I/O job, 3 s), lock probe + open (I/O job)
#   db_app_create(session, path, db_name)   creates a database (I/O job), then connects to it
#   db_app_use_different(session) / db_app_continue_anyway(session) / db_app_disconnect(session)
#   db_app_single_pc(session, on = TRUE)   "This database is used from this PC only"
#   db_call(fun, ..., write, success, error, alert, use_db, session)   see below
#   db_handle_condition(cnd, session, alert, state_change)   condition class -> state change + translated alert
#   db_condition_text(cnd, tr) / db_state_text(state, tr, ...)   translated texts
#   db_poll_server(session, main_input) / db_poll_once(session)   the 30 s change_seq poll
#   db_backup_daily_trigger(db)        the daily snapshot in a background R process (first writable open of the day)
#   db_outbox_*                        the outbox store (3.6)
#   db_navigate(page, kind, id, label, session)
#   db_writable(session), db_save_available(session), db_rev_bump(session), db_state_set(session, state, ...)

.db_app_cache <- new.env(parent = emptyenv())   # per R process: lock probes per folder, daily backups started

`%||%` <- function(x, y) if (is.null(x)) y else x

# ---- session state -------------------------------------------------------------

db_app_init <- function(session = shiny::getDefaultReactiveDomain(), i18n = NULL, sync = NULL) {
  ud <- session$userData
  if (!is.null(i18n)) ud$lcqc_i18n <- i18n
  if (!is.null(sync)) ud$lcqc_sync <- sync
  if (is.null(ud$lcqc_db)) {
    ud$lcqc_db <- shiny::reactiveVal(NULL)
    ud$lcqc_db_state <- shiny::reactiveVal(list(state = "none", reason = NA_character_, detail = NA_character_,
                                                path = NA_character_, source = "none"))
    ud$lcqc_db_rev <- shiny::reactiveVal(0L)
    ud$lcqc_db_nav <- shiny::reactiveVal(NULL)
    ud$lcqc_db_outbox_rev <- shiny::reactiveVal(0L)
    ud$lcqc_db_seq <- NA_real_
  }
  if (is.null(ud$lcqc_db_actions)) ud$lcqc_db_actions <- db_actions_stubs(session)
  invisible(session)
}

# A translation function for alerts and messages (isolated: also usable in 'later' callbacks).
db_tr <- function(session = shiny::getDefaultReactiveDomain()) {
  i18n <- if (!is.null(session)) session$userData$lcqc_i18n
  function(x) {
    if (is.null(i18n)) return(x)
    as.character(shiny::isolate(i18n$t(x)))
  }
}

db_state_set <- function(session, state, ..., keep = FALSE) {
  ud <- session$userData
  old <- shiny::isolate(ud$lcqc_db_state()) %||% list()
  new <- list(...)
  st <- if (keep) old else old[intersect(names(old), c("path", "source"))]
  st[names(new)] <- new
  st$state <- state
  if (is.null(st$reason)) st$reason <- NA_character_
  st$at <- Sys.time()
  ud$lcqc_db_state(st)
  invisible(st)
}

db_rev_bump <- function(session = shiny::getDefaultReactiveDomain()) {
  rv <- session$userData$lcqc_db_rev
  if (is.function(rv)) rv(shiny::isolate(rv()) + 1L)
  invisible(NULL)
}

db_writable <- function(session = shiny::getDefaultReactiveDomain()) {
  db <- session$userData$lcqc_db
  if (!is.function(db)) return(FALSE)
  d <- db()
  !is.null(d) && !isTRUE(d$readonly)
}

# The Save to database button is shown when a writable database is open, or when a database is configured and the
# outbox can keep the analysis for later.
db_save_available <- function(session = shiny::getDefaultReactiveDomain()) {
  ud <- session$userData
  if (!is.function(ud$lcqc_db_state)) return(FALSE)
  st <- ud$lcqc_db_state()$state
  if (is.null(st) || st %in% c("none", "no_driver", "checking")) return(FALSE)
  db_writable(session) || !is.na(db_outbox_dir())
}

# The database object made read-only (an identity check or another condition said so).
.db_mark_readonly <- function(session, reason, state = reason) {
  ud <- session$userData
  db <- shiny::isolate(ud$lcqc_db())
  if (!is.null(db)) {
    db$readonly <- TRUE
    db$readonly_reason <- reason
    db$state <- state
    ud$lcqc_db(db)
  }
  invisible(db)
}

db_navigate <- function(page, kind = NULL, id = NULL, label = NULL, session = shiny::getDefaultReactiveDomain()) {
  nav <- session$userData$lcqc_db_nav
  if (!is.function(nav)) return(invisible(NULL))
  old <- shiny::isolate(nav())
  nav(list(page = page, kind = kind, id = id, label = label, n = (old$n %||% 0L) + 1L))
  invisible(NULL)
}

# ---- alerts and texts --------------------------------------------------------------

db_alert <- function(session, title, text, type = "error") {
  hook <- if (!is.null(session)) session$userData$lcqc_db_alert_hook
  if (is.function(hook)) return(invisible(hook(title, text, type)))
  tryCatch(shinyalert::shinyalert(title, text, type = type, session = session),
           error = function(e) message("LCQC: ", title, ": ", text))
  invisible(NULL)
}

# English texts (translation keys, zz_db_messages.json) of the condition classes, in order of precedence.
.db_cnd_texts <- c(
  lcqc_db_no_driver = "The database needs the R packages DBI, RSQLite and jsonlite. Install them in R with:",
  lcqc_db_missing = "There is no database file at this path.",
  lcqc_db_unreachable = "The database folder cannot be reached (network or drive offline?). Nothing was saved.",
  lcqc_db_readonly = "The database is open read-only: nothing can be saved or changed.",
  lcqc_db_not_lcqc = "This file is not an LCQC database.",
  lcqc_db_newer = "The database was upgraded by a newer LCQC. Nothing was saved. Update LCQC to edit it.",
  lcqc_db_too_new = "This database needs a newer LCQC version, even to read it.",
  lcqc_db_upgrade_needed = "The database must be upgraded before it can be edited (Database > Settings > Upgrade).",
  lcqc_db_corrupt = "The database file is damaged. Restore it from a backup (Database > Settings > Restore).",
  lcqc_db_hot_journal = "A write to the database was interrupted. A computer with write access must open the database once.",
  lcqc_db_moved = "This database was moved to another place. Nothing was saved here.",
  lcqc_db_different = "The file is no longer the database that was opened. Nothing was saved.",
  lcqc_db_went_back = "This database is older than what this computer saw before. Changes may have been lost. Ask the administrator before saving.",
  lcqc_db_cloud_path = "This folder is in a cloud-sync folder (OneDrive, Dropbox, Google Drive, iCloud or Box), which breaks database locking. Choose another folder.",
  lcqc_db_path_too_long = "The folder path is too long (at most 150 characters). Choose a shorter folder or map a drive letter to it.",
  lcqc_db_exists = "A file already exists at this path.",
  lcqc_db_busy = "The database is busy (another computer is saving). Nothing was saved. Try again.",
  lcqc_db_conflict = "This record was changed on another computer. The current values are shown: make your change again.",
  lcqc_db_raw_duplicate = "This chromatogram file is already saved under another column. A reason is needed to save it again.",
  lcqc_db_duplicate = "This record already exists.",
  lcqc_db_transition = "This status change is not allowed.",
  lcqc_db_reason_needed = "A reason is needed for this change.",
  lcqc_db_pattern = "The number does not match the pattern of its product line.",
  lcqc_db_rule = "The database refused the change.",
  lcqc_db_not_found = "The record was not found in the database.",
  lcqc_bad_pattern = "The pattern is not valid.",
  lcqc_bad_serial = "The serial number is not valid.",
  lcqc_archive_missing = "The archived file is missing from the archive folder.",
  lcqc_archive_mismatch = "The archived file was changed or damaged (its fingerprint does not match).",
  lcqc_analysis_damaged = "The analysis file is damaged.",
  lcqc_analysis_not_lcqc = "This file is not an LCQC analysis.",
  lcqc_analysis_newer = "The analysis file was saved by a newer LCQC.",
  lcqc_analysis_empty = "The analysis file is empty.",
  lcqc_trace_invalid = "The trace file is not valid.",
  lcqc_io_timeout = "The database folder did not answer in time. Nothing was saved.",
  lcqc_db_none = "No database is open.",
  # Phase 3 (WP5): their $code, $rules and $problems are shown through lcqc_labels() (db_cnd_detail())
  lcqc_cert_rules = "The certificate rules do not allow this.",
  lcqc_cert_approval = "The request cannot be approved.",
  lcqc_cert_number = "The certificate number could not be given.",
  lcqc_cert_render = "The certificate could not be drawn.",
  lcqc_cert_error = "The certificate action failed.",
  lcqc_template_invalid = "The certificate template is not valid.",
  lcqc_template_file = "The template file cannot be read.",
  lcqc_batch_plan = "The batch plan cannot be used.",
  lcqc_batch_save = "The batch cannot be saved.",
  lcqc_batch_resume = "The batch cannot be continued.",
  lcqc_process_args = "The processing settings are not valid.",
  lcqc_method_incomplete = "The method version is not complete yet.",
  lcqc_spec_parse = "The specification limit cannot be read.",
  lcqc_run_failed = "The run has no results: it cannot be saved."
)

# The label group of the $code of a Phase 3 condition class (lcqc_labels(); a group this LCQC does not have yet, or a
# code without a label, shows the raw code).
.db_cnd_code_groups <- c(lcqc_cert_number = "cert_rule", lcqc_cert_render = "cert_rule", lcqc_cert_error = "cert_rule",
                         lcqc_template_invalid = "template_problem", lcqc_template_file = "template_problem",
                         lcqc_batch_plan = "batch_refusal", lcqc_batch_resume = "batch_refusal",
                         lcqc_batch_save = "batch_save", lcqc_method_incomplete = "db_rule", lcqc_db_rule = "db_rule",
                         lcqc_db_transition = "db_rule")
.db_cnd_warning <- c("lcqc_cert_rules", "lcqc_cert_approval", "lcqc_batch_plan", "lcqc_batch_save",
                     "lcqc_method_incomplete", "lcqc_spec_parse", "lcqc_template_invalid")

# The detail lines of a Phase 3 condition in a language: the refusing rules ($rules), the problems ($problems: the
# label of each code, else its message) or the code ($code, its {parameters} filled from the condition's fields).
db_cnd_detail <- function(cnd, cls, lang = "en", tr = function(x) x) {
  fill <- function(txt) {
    for (k in setdiff(names(cnd), c("message", "call", "rules", "problems"))) {
      v <- cnd[[k]]
      if (is.atomic(v) && length(v) >= 1L && length(v) <= 20L) {
        txt <- gsub(paste0("{", k, "}"), paste(as.character(v), collapse = ", "), txt, fixed = TRUE)
      }
    }
    txt
  }
  if (cls %in% c("lcqc_cert_rules", "lcqc_cert_approval") && is.data.frame(cnd$rules) && nrow(cnd$rules)) {
    r <- cnd$rules[cnd$rules$state == "refuse", , drop = FALSE]
    pr <- if (!is.null(r$params)) r$params else rep(list(list()), nrow(r))
    return(vapply(seq_len(nrow(r)), function(i) paste0("\u2022 ", .db_rule_text(r$code[i], pr[[i]], lang)), ""))
  }
  grp <- .db_cnd_code_groups[cls]
  if (is.data.frame(cnd$problems) && nrow(cnd$problems)) {
    p <- cnd$problems
    if (!is.null(p$severity)) p <- p[is.na(p$severity) | p$severity == "error", , drop = FALSE]
    msg <- if (!is.null(p$message)) as.character(p$message) else if (!is.null(p$detail)) as.character(p$detail) else
      rep(NA_character_, nrow(p))
    lab <- if (!is.na(grp) && !is.null(p$code)) db_lbl(lang, grp, p$code) else rep(NA_character_, nrow(p))
    use_lab <- !is.na(lab) & lab != as.character(p$code %||% "") & !grepl("{", lab, fixed = TRUE)
    txt <- ifelse(use_lab, lab, ifelse(is.na(msg), as.character(p$code %||% ""), msg))
    return(paste0("\u2022 ", unique(txt[nzchar(txt)])))
  }
  if (identical(cls, "lcqc_process_args") && length(cnd$arg)) return(paste(tr("Setting:"), as.character(cnd$arg[1])))
  if (identical(cls, "lcqc_spec_parse")) return(conditionMessage(cnd))
  code <- cnd$code
  if (is.null(code) || !length(code) || is.na(code[1]) || !nzchar(code[1])) return(character(0))
  lab <- if (!is.na(grp)) db_lbl(lang, grp, code[1]) else code[1]
  if (identical(lab, code[1])) return(paste(tr("Rule:"), code[1]))
  fill(lab)
}

# Title, text and alert type of a condition, translated by its CLASS (never by its message). Data fields of the
# condition (path, moved_to, code, existing, install) are added as details.
db_condition_text <- function(cnd, tr = function(x) x, lang = "en") {
  cls <- intersect(class(cnd), names(.db_cnd_texts))
  known <- length(cls) > 0
  text <- if (known) tr(.db_cnd_texts[[cls[1]]]) else
    paste(tr("The database operation failed:"), conditionMessage(cnd))
  det <- character(0)
  one <- function(x) if (is.null(x) || !length(x) || is.na(x[1]) || !nzchar(as.character(x[1]))) NULL else as.character(x[1])
  if (!is.null(one(cnd$install))) det <- c(det, one(cnd$install))
  if (!is.null(one(cnd$moved_to))) det <- c(det, paste(tr("New place:"), one(cnd$moved_to)))
  else if (!is.null(one(cnd$path)) && known && cls[1] %in% c("lcqc_db_missing", "lcqc_db_unreachable", "lcqc_db_exists",
                                                             "lcqc_db_cloud_path", "lcqc_db_path_too_long", "lcqc_db_not_lcqc"))
    det <- c(det, paste(tr("Path:"), one(cnd$path)))
  if (!is.null(one(cnd$code)) && known && cls[1] %in% c("lcqc_db_rule", "lcqc_db_transition")) {
    lab <- db_lbl(lang, "db_rule", one(cnd$code))
    det <- c(det, if (identical(lab, one(cnd$code))) paste(tr("Rule:"), one(cnd$code)) else lab)
  }
  p3 <- c(setdiff(names(.db_cnd_code_groups), c("lcqc_db_rule", "lcqc_db_transition")),
          "lcqc_cert_rules", "lcqc_cert_approval", "lcqc_process_args", "lcqc_spec_parse")
  if (known && cls[1] %in% p3) det <- c(det, db_cnd_detail(cnd, cls[1], db_lang(lang), tr))
  ex <- cnd$existing
  if (is.data.frame(ex) && nrow(ex)) {
    who <- one(ex$created_by)
    when <- one(ex$created_at)
    if (!is.null(who)) det <- c(det, paste(tr("Created by:"), who, if (!is.null(when)) paste0("(", when, ")")))
  }
  type <- if (known && cls[1] %in% c("lcqc_db_busy", "lcqc_db_conflict", "lcqc_db_reason_needed", "lcqc_db_duplicate",
                                     "lcqc_db_raw_duplicate", "lcqc_db_pattern", "lcqc_db_readonly",
                                     .db_cnd_warning)) "warning" else "error"
  list(title = tr("Database"), text = paste(c(text, det), collapse = "\n"), type = type,
       class = if (known) cls[1] else NA_character_)
}

# Title, text and colour of a database state (banner, status dot). 'st' is the state list of lcqc_db_state.
db_state_text <- function(st, tr = function(x) x) {
  state <- st$state %||% "none"
  reason <- st$reason %||% NA_character_
  if (state %in% c("ok", "cloud") && !is.na(reason) && reason %in% c("requested", "wal", "single_pc")) {
    state <- if (identical(reason, "single_pc")) "single_pc" else "readonly"
  }
  x <- switch(state,
    none = list("No database", "LCQC works without a database.", "none"),
    no_driver = list("Database packages missing", "The database needs the R packages DBI, RSQLite and jsonlite. Install them in R with:", "red"),
    checking = list("Connecting to the database...", "The database folder is being checked.", "grey"),
    ok = list("Database connected", "Read and write.", "green"),
    cloud = list("Database in a cloud-sync folder", "The database is in a cloud-sync folder (OneDrive, Dropbox, Google Drive, iCloud or Box). Sync software can damage it: move it to a local or network folder (Settings > Copy and use the copy).", "green"),
    readonly = list("Database read-only", "This computer cannot write to the database file or its folder: you can search and open, but not save or change.", "grey"),
    upgrade = list("Database upgrade needed", "The database was made by an older LCQC and must be upgraded before it can be edited (Settings > Upgrade). Until then it is read-only.", "grey"),
    newer = list("Database made by a newer LCQC", "The database was made or upgraded by a newer LCQC: it is read-only here. Update LCQC to edit it.", "grey"),
    too_new = list("Database needs a newer LCQC", "This database needs a newer LCQC version, even to read it.", "red"),
    corrupt = list("Database damaged", "The database file is damaged. It is read-only when it can be read; restore it from a backup (Settings > Restore).", "red"),
    moved = list("Database moved", "This database was moved to another place. It is read-only here.", "grey"),
    different = list("Another database at this path", if (isTRUE(st$restored))
      "This database was restored from a backup. Work saved after that backup is not in it." else
      "The file at this path is not the database this computer used before (an old copy, or another drive mapped to the same letter?).", "amber"),
    went_back = list("Database older than before", "This database is older than what this computer saw before. Changes may have been lost. Ask the administrator before saving.", "amber"),
    single_pc = list("Database read-only (file locking)", "File locking does not work in this folder: the database can be used safely from one PC only. It is read-only unless it is used from this PC only.", "grey"),
    unreachable = list("Database offline", "The database folder cannot be reached (network or drive offline?).", "red"),
    missing = list("No database at this path", "There is no database file at this path. A database is never created without asking.", "red"),
    not_lcqc = list("Not an LCQC database", "The file at this path is not an LCQC database.", "red"),
    hot_journal = list("Interrupted write", "A write to the database was interrupted. A computer with write access must open the database once.", "red"),
    locked = list("Database busy", "The database is busy (another computer is saving). Try again.", "red"),
    list(state, "", "grey"))
  text <- tr(x[[2]])
  if (identical(state, "readonly") && identical(reason, "wal"))
    text <- tr("Another program switched the database to WAL mode: it is read-only until LCQC can switch it back.")
  if (identical(state, "readonly") && identical(reason, "requested")) text <- tr("The database was opened read-only.")
  if (identical(state, "went_back") && !is.null(st$seen_seq) && !is.na(st$seen_seq))
    text <- paste0(text, " (", tr("changes seen before:"), " ", st$seen_seq, ", ", tr("now:"), " ", st$now_seq %||% "?", ")")
  list(title = if (identical(x[[1]], state) && !state %in% names(.db_state_known)) state else tr(x[[1]]), text = text,
       color = x[[3]], state = state)
}
.db_state_known <- c(none = 1, no_driver = 1, checking = 1, ok = 1, cloud = 1, readonly = 1, upgrade = 1, newer = 1,
                     too_new = 1, corrupt = 1, moved = 1, different = 1, went_back = 1, single_pc = 1, unreachable = 1,
                     missing = 1, not_lcqc = 1, hot_journal = 1, locked = 1)

# A condition from the package: changes the state where the class says so (3.4), then shows the translated alert.
db_handle_condition <- function(cnd, session = shiny::getDefaultReactiveDomain(), alert = TRUE, state_change = TRUE) {
  ud <- session$userData
  cls <- class(cnd)
  has <- function(x) x %in% cls
  if (state_change && is.function(ud$lcqc_db)) {
    path <- shiny::isolate(ud$lcqc_db_state()$path)
    if (has("lcqc_db_newer")) {
      .db_mark_readonly(session, "newer")
      db_state_set(session, "newer", reason = "newer", keep = TRUE)
    } else if (has("lcqc_db_moved")) {
      .db_mark_readonly(session, "moved")
      db_state_set(session, "moved", reason = "moved", moved_to = cnd$moved_to %||% NA_character_, keep = TRUE)
    } else if (has("lcqc_db_different")) {
      .db_mark_readonly(session, "different")
      db_state_set(session, "different", reason = "different", keep = TRUE)
    } else if (has("lcqc_db_went_back")) {
      .db_mark_readonly(session, "went_back")
      db_state_set(session, "went_back", reason = "went_back", keep = TRUE)
    } else if (has("lcqc_db_readonly") && !is.null(shiny::isolate(ud$lcqc_db())) &&
               !isTRUE(shiny::isolate(ud$lcqc_db())$readonly)) {
      .db_mark_readonly(session, "readonly")
      db_state_set(session, "readonly", reason = "readonly", keep = TRUE)
    } else {
      gone <- c(lcqc_db_unreachable = "unreachable", lcqc_io_timeout = "unreachable", lcqc_db_hot_journal = "hot_journal",
                lcqc_db_no_driver = "no_driver", lcqc_db_missing = "missing", lcqc_db_not_lcqc = "not_lcqc",
                lcqc_db_too_new = "too_new")
      hit <- intersect(names(gone), cls)
      if (length(hit)) {
        ud$lcqc_db(NULL)
        db_state_set(session, gone[[hit[1]]], path = path, detail = conditionMessage(cnd))
      } else if (has("lcqc_db_corrupt")) {
        if (is.null(shiny::isolate(ud$lcqc_db()))) db_state_set(session, "corrupt", path = path, keep = TRUE)
        else {
          .db_mark_readonly(session, "corrupt")
          db_state_set(session, "corrupt", reason = "corrupt", keep = TRUE)
        }
      }
    }
  }
  if (alert) {
    m <- db_condition_text(cnd, db_tr(session), lang = db_lang(session))
    db_alert(session, m$title, m$text, m$type)
  }
  invisible(cnd)
}

# ---- calling the package -------------------------------------------------------------

# TRUE (and the state went_back, the database read-only) when change_seq 'now' is lower than 'seen', the highest
# value this PC has seen of this database.
.db_went_back <- function(session, db, seen, now) {
  if (is.na(seen %||% NA) || is.na(now %||% NA) || now >= seen) return(FALSE)
  .db_mark_readonly(session, "went_back")
  db_state_set(session, "went_back", reason = "went_back", seen_seq = seen, now_seq = now, keep = TRUE)
  TRUE
}
.db_went_back_cnd <- function(seen, now) {
  structure(class = c("lcqc_db_went_back", "lcqc_db_error", "lcqc_error", "error", "condition"),
            list(message = "The database has fewer changes than this computer saw before.", call = NULL,
                 seen = seen, change_seq = now))
}

# Runs a package function: fun(<db>, ...) with the open database as first argument (use_db = FALSE: fun(...)).
#   write = TRUE   refused at once (translated message) when the database is read-only; after success the session's
#                  lcqc_db_rev is bumped and the change_seq this PC has seen is stored (preferences, per db_uid).
#   success        function(value) called after success.
#   error          function(cnd) called first on failure; return TRUE when it handled the condition (no alert).
#   alert          FALSE: no alert (the state still changes per the condition class).
# Returns the value of fun, or invisible NULL on failure. Condition classes are mapped by db_handle_condition():
# newer / moved / different / went_back / readonly make the database read-only and change the state; unreachable,
# hot_journal, missing, ... close it (state changes, browsing stops); busy, conflict, duplicate, transition, ... only
# give their message.
# Example (a page module): db_call(lcqc::lcqc_db_ship, serials, order_ref, write = TRUE, success = function(res) ...)
db_call <- function(fun, ..., write = FALSE, success = NULL, error = NULL, alert = TRUE, use_db = TRUE,
                    session = shiny::getDefaultReactiveDomain()) {
  ud <- session$userData
  fail <- function(cnd) {
    handled <- if (is.function(error)) isTRUE(error(cnd)) else FALSE
    db_handle_condition(cnd, session, alert = alert && !handled)
    invisible(NULL)
  }
  db <- if (use_db && is.function(ud$lcqc_db)) shiny::isolate(ud$lcqc_db()) else NULL
  if (use_db && is.null(db)) {
    return(fail(structure(class = c("lcqc_db_none", "lcqc_error", "error", "condition"),
                          list(message = "No database is open.", call = NULL))))
  }
  if (write && use_db && isTRUE(db$readonly)) {
    return(fail(structure(class = c("lcqc_db_readonly", "lcqc_db_error", "lcqc_error", "error", "condition"),
                          list(message = "The database is open read-only.", call = NULL, reason = db$readonly_reason))))
  }
  # Before a write: the database must not have gone back in time since this PC last saw it (3.2). A failed read is
  # left to the write itself.
  seen0 <- NA_real_
  if (write && use_db) {
    seen0 <- lcqc_prefs_seen(db$uid)
    now <- tryCatch(lcqc::lcqc_db_change_seq(db), error = function(e) NA_real_)
    if (.db_went_back(session, db, seen0, now)) return(fail(.db_went_back_cnd(seen0, now)))
  }
  res <- tryCatch(list(ok = TRUE, value = if (use_db) fun(db, ...) else fun(...)),
                  error = function(e) list(ok = FALSE, error = e))
  if (!isTRUE(res$ok)) return(fail(res$error))
  if (write) {
    if (use_db) {
      seq <- tryCatch(lcqc:::.lcqc_db_last_seq(db), error = function(e) NA_real_)
      if (.db_went_back(session, db, seen0, seq)) {
        # written, but the database had gone back in time meanwhile: read-only from now on
        db_handle_condition(.db_went_back_cnd(seen0, seq), session, alert = alert)
      } else if (!is.na(seq)) {
        ud$lcqc_db_seq <- seq
        lcqc_prefs_seen_set(db$uid, seq)
      }
    }
    db_rev_bump(session)
  }
  if (is.function(success)) success(res$value)
  res$value
}

# For writes that run outside db_call() (in the I/O process): FALSE, with the translated message, when the database
# is read-only or has gone back in time since this PC last saw it (3.2).
db_write_check <- function(session = shiny::getDefaultReactiveDomain()) {
  ud <- session$userData
  db <- if (is.function(ud$lcqc_db)) shiny::isolate(ud$lcqc_db()) else NULL
  if (is.null(db) || isTRUE(db$readonly)) {
    db_call(function(d) NULL, write = TRUE, session = session)
    return(FALSE)
  }
  seen <- lcqc_prefs_seen(db$uid)
  now <- tryCatch(lcqc::lcqc_db_change_seq(db), error = function(e) NA_real_)
  if (.db_went_back(session, db, seen, now)) {
    db_handle_condition(.db_went_back_cnd(seen, now), session)
    return(FALSE)
  }
  TRUE
}

# ---- connecting ---------------------------------------------------------------------------

.db_pkgs_ok <- function() isTRUE(tryCatch(lcqc:::.lcqc_db_pkgs_ok(), error = function(e) FALSE))

db_app_actor <- function() {
  nm <- unlist(lcqc_prefs_get("display_name"))
  lcqc::lcqc_db_actor(name = if (length(nm)) as.character(nm[1]) else NULL)
}

# What this PC remembers of the database at the configured path (lcqc_db_open(seen = ...)).
db_app_seen <- function() {
  uid <- unlist(lcqc_prefs_get("db_uid_seen"))
  if (!length(uid) || is.na(uid[1]) || !nzchar(uid[1])) return(NULL)
  list(db_uid = as.character(uid[1]), change_seq = lcqc_prefs_seen(uid[1]))
}

# At the start of a session: connect to the configured database, or stay in the state 'none' (nothing loaded).
db_app_start <- function(session = shiny::getDefaultReactiveDomain()) {
  db_app_init(session)
  path <- lcqc_db_path_resolve()
  src <- attr(path, "source")
  if (is.na(path)) {
    db_state_set(session, "none", path = NA_character_, source = src)
    return(invisible("none"))
  }
  db_app_connect(session, path, alert = FALSE, remember = FALSE, src = src)
  invisible(shiny::isolate(session$userData$lcqc_db_state()$state))
}

db_app_connect <- function(session, path, alert = TRUE, remember = TRUE, seen = db_app_seen(), readonly = FALSE,
                           src = if (remember) "user" else NA_character_, on_done = NULL) {
  db_app_init(session)
  ud <- session$userData
  tr <- db_tr(session)
  path <- enc2utf8(trimws(as.character(path)))
  if (!.db_pkgs_ok()) {
    ud$lcqc_db(NULL)
    db_state_set(session, "no_driver", path = path, source = src)
    return(invisible(FALSE))
  }
  db_io_start(session)
  ud$lcqc_db(NULL)
  db_state_set(session, "checking", path = path, source = src)
  fail_state <- function(state, detail = NA_character_, ...) {
    ud$lcqc_db(NULL)
    db_state_set(session, state, path = path, source = src, detail = detail, ...)
    if (alert) {
      m <- db_state_text(list(state = state), tr)
      db_alert(session, m$title, m$text, "error")
    }
  }
  open_job <- function(st) {
    dir <- st$dir
    probe <- .db_app_cache$probe[[dir]]
    need_probe <- st$state %in% c("ok", "cloud") && is.null(probe)
    single <- isTRUE(as.logical(unlist(lcqc_prefs_get("single_pc", FALSE)))[1])
    db_io_job(function(path, dir, need_probe, probe, single_pc, readonly, actor, seen) {
      if (need_probe) probe <- lcqc::lcqc_db_lock_probe(dir)
      ro <- readonly
      if (isFALSE(readonly) && !is.null(probe) && !isTRUE(probe$ok) && !isTRUE(single_pc)) ro <- "single_pc"
      list(db = lcqc::lcqc_db_open(path, readonly = ro, actor = actor, seen = seen), probe = probe)
    }, list(path = path, dir = dir, need_probe = need_probe, probe = probe, single_pc = single, readonly = readonly,
            actor = db_app_actor(), seen = seen),
    timeout = getOption("lcqc.db_io_open_s", 20), label = "open",
    on_done = function(res) {
      db <- res$db
      if (!is.null(res$probe)) .db_app_cache$probe[[dir]] <- res$probe
      state <- if (identical(db$readonly_reason, "single_pc")) "single_pc" else db$state
      if (remember) {
        lcqc_prefs_set("db_path", path)
        lcqc_prefs_set("no_database", NULL)
      }
      if (!state %in% c("different")) {
        lcqc_prefs_set("db_uid_seen", db$uid)
        tryCatch(db_outbox_adopt(db, session), error = function(e) NULL)
      }
      if (!state %in% c("different", "went_back")) lcqc_prefs_seen_set(db$uid, db$change_seq)
      ud$lcqc_db_seq <- db$change_seq
      ud$lcqc_db(db)
      db_state_set(session, state, path = path, source = src, reason = db$readonly_reason, detail = st$detail,
                   db_uid = db$uid, db_name = db$name, moved_to = db$moved_to, restored = isTRUE(db$restored),
                   restored_from_uid = db$restored_from_uid, cloud = isTRUE(db$cloud), path_warning = db$path_warning,
                   schema = db$schema, meta = st$meta, lock_probe = .db_app_cache$probe[[dir]],
                   seen_seq = seen$change_seq %||% NA_real_, now_seq = db$change_seq)
      db_rev_bump(session)
      if (!isTRUE(db$readonly)) db_backup_daily_trigger(db)
      if (is.function(on_done)) on_done(db)
    },
    on_timeout = function(cnd) fail_state("unreachable", conditionMessage(cnd)),
    on_error = function(cnd) {
      db_state_set(session, "checking", path = path, source = src)
      db_handle_condition(cnd, session, alert = alert)
      if (identical(shiny::isolate(ud$lcqc_db_state()$state), "checking")) {
        db_state_set(session, if (inherits(cnd, "lcqc_db_busy")) "locked" else "unreachable", path = path,
                     source = src, detail = conditionMessage(cnd))
      }
    })
  }
  # (a folder: the database file lcqc.sqlite in it)
  db_io_job(function(path) {
    if (dir.exists(path)) path <- file.path(path, "lcqc.sqlite")
    lcqc::lcqc_db_status(path)
  }, list(path = path),
            timeout = getOption("lcqc.db_io_probe_s", 3), label = "status",
            on_done = function(st) {
              if (!is.null(st$path) && !is.na(st$path)) path <<- st$path
              if (st$state %in% c("none", "no_driver", "unreachable", "missing", "not_lcqc", "too_new", "hot_journal",
                                  "locked") || (st$state %in% c("corrupt", "moved") && is.na(st$db_uid))) {
                fail_state(st$state, st$detail, moved_to = st$moved_to)
              } else {
                open_job(st)
              }
            },
            on_timeout = function(cnd) fail_state("unreachable", conditionMessage(cnd)),
            on_error = function(cnd) fail_state("unreachable", conditionMessage(cnd)))
  invisible(TRUE)
}

# Creates a new database at 'path' (a file, or a folder for lcqc.sqlite in it) and connects to it.
db_app_create <- function(session, path, db_name = NULL, on_done = NULL) {
  db_app_init(session)
  if (!.db_pkgs_ok()) {
    db_state_set(session, "no_driver", path = path)
    return(invisible(FALSE))
  }
  db_io_start(session)
  db_io_job(function(path, db_name, actor) lcqc::lcqc_db_create(path, db_name = db_name, actor = actor)$path,
            list(path = enc2utf8(trimws(path)), db_name = db_name, actor = db_app_actor()),
            timeout = getOption("lcqc.db_io_create_s", 30), label = "create",
            on_done = function(new_path) db_app_connect(session, new_path, alert = TRUE, remember = TRUE, seen = NULL,
                                                        on_done = on_done),
            on_timeout = function(cnd) db_handle_condition(cnd, session, alert = TRUE, state_change = FALSE),
            on_error = function(cnd) db_handle_condition(cnd, session, alert = TRUE, state_change = FALSE))
  invisible(TRUE)
}

# "Use it": the database now at the path is accepted (state different).
db_app_use_different <- function(session = shiny::getDefaultReactiveDomain()) {
  st <- shiny::isolate(session$userData$lcqc_db_state())
  lcqc_prefs_set("db_uid_seen", NULL)
  db_app_connect(session, st$path, alert = TRUE, remember = identical(st$source, "user"), seen = NULL,
                 src = st$source)
}

# "Continue anyway" (state went_back): writes are allowed again; logged by the package (database / went_back).
db_app_continue_anyway <- function(session = shiny::getDefaultReactiveDomain()) {
  st <- shiny::isolate(session$userData$lcqc_db_state())
  seen <- db_app_seen()
  if (is.null(seen)) return(invisible(FALSE))
  seen$continue <- TRUE
  db_app_connect(session, st$path, alert = TRUE, remember = identical(st$source, "user"), seen = seen,
                 src = st$source, on_done = function(db) lcqc_prefs_seen_set(db$uid, db$change_seq, max = FALSE))
}

# "This database is used from this PC only" (after a failed lock probe).
db_app_single_pc <- function(session = shiny::getDefaultReactiveDomain(), on = TRUE) {
  lcqc_prefs_set("single_pc", if (isTRUE(on)) TRUE else NULL)
  st <- shiny::isolate(session$userData$lcqc_db_state())
  if (!is.na(st$path %||% NA)) db_app_connect(session, st$path, alert = TRUE, remember = identical(st$source, "user"),
                                              src = st$source)
  invisible(TRUE)
}

# "Disconnect" / "Work without a database": back to the state none, remembered for the next start.
db_app_disconnect <- function(session = shiny::getDefaultReactiveDomain(), no_database = TRUE) {
  ud <- session$userData
  lcqc_prefs_set("db_path", NULL)
  lcqc_prefs_set("no_database", if (isTRUE(no_database)) TRUE else NULL)
  if (is.function(ud$lcqc_db)) ud$lcqc_db(NULL)
  db_state_set(session, "none", path = NA_character_, source = if (isTRUE(no_database)) "user_none" else "none")
  db_io_stop(session)
  db_rev_bump(session)
  invisible(TRUE)
}

# ---- seeing other PCs' changes (3.2) ------------------------------------------------------------

# One read of meta.change_seq: a higher value than this session knows bumps lcqc_db_rev; a value lower than this PC
# has seen before gives the state went_back (read-only until "Continue anyway").
db_poll_once <- function(session = shiny::getDefaultReactiveDomain()) {
  ud <- session$userData
  db <- shiny::isolate(ud$lcqc_db())
  if (is.null(db)) return(invisible(NULL))
  seq <- tryCatch(lcqc::lcqc_db_change_seq(db), error = function(e) e)
  if (inherits(seq, "condition")) {
    db_handle_condition(seq, session, alert = FALSE)
    return(invisible(NULL))
  }
  seen <- lcqc_prefs_seen(db$uid)
  if (!is.na(seen) && seq < seen && !identical(db$readonly_reason, "went_back")) {
    .db_mark_readonly(session, "went_back")
    db_state_set(session, "went_back", reason = "went_back", seen_seq = seen, now_seq = seq, keep = TRUE)
    return(invisible(seq))
  }
  last <- ud$lcqc_db_seq %||% NA_real_
  if (is.na(last) || seq != last) {
    ud$lcqc_db_seq <- seq
    if (!is.na(last)) db_rev_bump(session)
  }
  if (!identical(db$readonly_reason, "went_back")) lcqc_prefs_seen_set(db$uid, seq)
  invisible(seq)
}

# While the Database tab is visible: a poll every lcqc.db_poll_s seconds (30) and at every activation of the tab.
db_poll_server <- function(session, main_input, interval_s = getOption("lcqc.db_poll_s", 30)) {
  ud <- session$userData
  shiny::observe({
    shiny::req(identical(main_input$main_tabs, "db"))
    shiny::req(!is.null(ud$lcqc_db()))
    shiny::invalidateLater(interval_s * 1000)
    shiny::isolate(db_poll_once(session))
  })
}

# ---- the daily snapshot (3.5) ------------------------------------------------------------------------

# The first writable open of the day starts lcqc_db_backup_daily() in a background R process (the UI never waits).
# Option lcqc.app_daily_backup = FALSE turns it off (tests).
db_backup_daily_trigger <- function(db) {
  if (!isTRUE(getOption("lcqc.app_daily_backup", TRUE)) || is.null(db) || isTRUE(db$readonly)) return(invisible(FALSE))
  if (!requireNamespace("callr", quietly = TRUE)) return(invisible(FALSE))
  today <- format(Sys.Date())
  key <- paste(db$uid, today)
  if (is.null(.db_app_cache$backup)) .db_app_cache$backup <- list()
  if (!is.null(.db_app_cache$backup[[key]])) return(invisible(FALSE))
  if (isTRUE(tryCatch(file.exists(file.path(db$backups, paste0("lcqc-", today, ".sqlite"))), error = function(e) TRUE))) {
    .db_app_cache$backup[[key]] <- "exists"
    return(invisible(FALSE))
  }
  dev <- .db_io_dev_path()
  .db_app_cache$backup[[key]] <- tryCatch(callr::r_bg(function(path, actor, dev) {
    if (!is.null(dev)) suppressMessages(pkgload::load_all(dev, quiet = TRUE, helpers = FALSE, attach_testthat = FALSE))
    db <- lcqc::lcqc_db_open(path, actor = actor)
    lcqc::lcqc_db_backup_daily(db)
    TRUE
  }, args = list(path = db$path, actor = db$actor, dev = dev), supervise = TRUE), error = function(e) "failed")
  invisible(TRUE)
}

# ---- the outbox (3.6) ----------------------------------------------------------------------------

# <data dir>/outbox (NA when there is no data folder: then there is no outbox and the Save dialog offers to
# download the .lcqc instead).
db_outbox_dir <- function(create = FALSE) {
  d <- lcqc_data_dir(create = create)
  if (is.na(d)) return(NA_character_)
  o <- file.path(d, "outbox")
  if (create) dir.create(o, recursive = TRUE, showWarnings = FALSE)
  o
}

# Keeps an analysis for a later save: the .lcqc (with header$registry), the Save dialog's values ('form', saved as
# JSON) and optional extra files (e.g. the PDF report) go to <outbox>/<UTC>-<id>/, with the target database's uid.
# Returns the entry id (the folder name), or NULL when there is no outbox.
db_outbox_put <- function(file, form = list(), db_uid = NA_character_, name = basename(file), files = character(0),
                          session = shiny::getDefaultReactiveDomain()) {
  o <- db_outbox_dir(create = TRUE)
  if (is.na(o)) return(NULL)
  id <- paste0(format(Sys.time(), "%Y%m%dT%H%M%SZ", tz = "UTC"), "-",
               paste(sample(c(0:9, letters[1:6]), 8, replace = TRUE), collapse = ""))
  d <- file.path(o, id)
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  ok <- file.copy(file, file.path(d, "analysis.lcqc"))
  if (!isTRUE(ok)) {
    unlink(d, recursive = TRUE)
    stop("The analysis could not be copied to the outbox.", call. = FALSE)
  }
  extra <- character(0)
  for (f in files[file.exists(files)]) {
    if (file.copy(f, file.path(d, basename(f)))) extra <- c(extra, basename(f))
  }
  jsonlite::write_json(form, file.path(d, "form.json"), auto_unbox = TRUE, pretty = TRUE, digits = NA, null = "null")
  info <- list(id = id, db_uid = db_uid, name = name, created_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
               serial = form$serial %||% NA_character_, files = as.list(extra),
               lcqc_version = as.character(utils::packageVersion("lcqc")))
  jsonlite::write_json(info, file.path(d, "entry.json"), auto_unbox = TRUE, pretty = TRUE, digits = NA, null = "null")
  .db_outbox_bump(session)
  id
}

.db_outbox_bump <- function(session) {
  rv <- if (!is.null(session)) session$userData$lcqc_db_outbox_rev
  if (is.function(rv)) rv(shiny::isolate(rv()) + 1L)
}

# The waiting entries (oldest first): data.frame(id, dir, db_uid, name, created_at, serial). 'db' given: only the
# entries this database accepts (db_outbox_accepts()).
db_outbox_list <- function(db = NULL) {
  empty <- data.frame(id = character(), dir = character(), db_uid = character(), name = character(),
                      created_at = character(), serial = character(), stringsAsFactors = FALSE)
  o <- db_outbox_dir()
  if (is.na(o) || !dir.exists(o)) return(empty)
  ds <- list.dirs(o, recursive = FALSE)
  ds <- ds[basename(ds) != "discarded" & file.exists(file.path(ds, "entry.json"))]
  if (!length(ds)) return(empty)
  rows <- lapply(sort(ds), function(d) {
    e <- tryCatch(jsonlite::read_json(file.path(d, "entry.json"), simplifyVector = FALSE), error = function(x) list())
    s <- function(v) if (is.null(v) || !length(v)) NA_character_ else as.character(unlist(v)[1])
    data.frame(id = basename(d), dir = d, db_uid = s(e$db_uid), name = s(e$name), created_at = s(e$created_at),
               serial = s(e$serial), stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  if (!is.null(db)) out <- out[vapply(seq_len(nrow(out)), function(i) db_outbox_accepts(out$db_uid[i], db), logical(1)), ,
                               drop = FALSE]
  rownames(out) <- NULL
  out
}

# One entry: list(id, dir, lcqc (path of the analysis file), form, info, files (paths of the extra files)); NULL when
# it does not exist.
db_outbox_get <- function(id) {
  o <- db_outbox_dir()
  if (is.na(o)) return(NULL)
  d <- file.path(o, id)
  if (!file.exists(file.path(d, "entry.json"))) return(NULL)
  info <- jsonlite::read_json(file.path(d, "entry.json"), simplifyVector = FALSE)
  form <- tryCatch(jsonlite::read_json(file.path(d, "form.json"), simplifyVector = FALSE), error = function(e) list())
  list(id = id, dir = d, lcqc = file.path(d, "analysis.lcqc"), form = form, info = info,
       files = file.path(d, as.character(unlist(info$files))))
}

# An entry is saved into its own database, or into the restored copy of it (meta.restored_from_uid = its uid).
db_outbox_accepts <- function(entry_uid, db) {
  if (is.list(entry_uid)) entry_uid <- entry_uid$info$db_uid %||% entry_uid$db_uid
  entry_uid <- as.character(unlist(entry_uid))[1]
  if (is.null(db) || .db_uid_blank(entry_uid)) return(FALSE)
  identical(entry_uid, db$uid) || identical(entry_uid, db$restored_from_uid)
}

.db_uid_blank <- function(x) {
  x <- as.character(unlist(x))
  !length(x) || is.na(x[1]) || !nzchar(x[1]) || identical(x[1], "NA")
}

# The database an outbox entry is meant for: the open database, unless it is an unexpected one found at the path
# (state different); then the one this PC remembers (db_uid_seen). NA when none is known yet (first start offline):
# db_outbox_adopt() fills it in at the next successful connect.
db_outbox_target_uid <- function(db, st = list()) {
  if (!is.null(db) && !identical(db$readonly_reason, "different") && !.db_uid_blank(db$uid)) return(db$uid)
  seen <- db_app_seen()$db_uid
  if (!.db_uid_blank(seen)) return(seen)
  if (!identical(st$state, "different") && !.db_uid_blank(st$db_uid)) return(as.character(st$db_uid))
  NA_character_
}

# Entries kept before any database was known (db_uid NA) belong to the database this PC connects to first.
db_outbox_adopt <- function(db, session = NULL) {
  o <- db_outbox_dir()
  if (is.null(db) || .db_uid_blank(db$uid) || is.na(o) || !dir.exists(o)) return(invisible(0L))
  ent <- db_outbox_list()
  ent <- ent[vapply(ent$db_uid, .db_uid_blank, logical(1)), , drop = FALSE]
  for (d in ent$dir) {
    f <- file.path(d, "entry.json")
    info <- tryCatch(jsonlite::read_json(f, simplifyVector = FALSE), error = function(e) NULL)
    if (is.null(info)) next
    info$db_uid <- db$uid
    jsonlite::write_json(info, f, auto_unbox = TRUE, pretty = TRUE, digits = NA, null = "null")
  }
  if (nrow(ent)) .db_outbox_bump(session)
  invisible(nrow(ent))
}

# "Discard": the entry is moved to outbox/discarded/ (never deleted).
db_outbox_discard <- function(id, session = shiny::getDefaultReactiveDomain()) {
  o <- db_outbox_dir()
  if (is.na(o) || !dir.exists(file.path(o, id))) return(invisible(FALSE))
  dir.create(file.path(o, "discarded"), showWarnings = FALSE)
  ok <- file.rename(file.path(o, id), file.path(o, "discarded", id))
  .db_outbox_bump(session)
  invisible(ok)
}

# After the entry was saved to the database: it is removed.
db_outbox_remove <- function(id, session = shiny::getDefaultReactiveDomain()) {
  o <- db_outbox_dir()
  if (is.na(o) || !nzchar(id)) return(invisible(FALSE))
  ok <- unlink(file.path(o, id), recursive = TRUE) == 0
  .db_outbox_bump(session)
  invisible(ok)
}

# ---- actions shared between the pages (stubs; WP4 replaces open, overlay, link, save_outbox) -------------------

db_actions_stubs <- function(session) {
  later_note <- function() {
    tr <- db_tr(session)
    db_alert(session, tr("Database"), tr("This action is not available yet."), "info")
    invisible(FALSE)
  }
  list(
    open = function(analysis_id, ...) later_note(),
    overlay = function(ids, ...) later_note(),
    apply_method = function(version_id, ...) db_apply_method_version(version_id, session = session, ...),
    link = function(column_id, ...) later_note(),
    save_outbox = function(entry_id = NULL, ...) later_note(),
    # Phase 3 (WP5, contract C1 of the build plan): each owning unit replaces its own
    batch_wizard = function(lot = NULL, product = NULL, version = NULL, dry_run = FALSE, files = NULL, workdir = NULL,
                            ...) later_note(),
    batch_show = function(id, ...) later_note(),
    job_show = function(kind, ...) later_note(),
    cert_request = function(column_id, basis = NULL, acks = list(), langs = NULL, ...) later_note(),
    cert_bulk_request = function(column_ids, ...) later_note(),
    cert_reissue = function(document_id, ...) later_note(),
    cert_void = function(document_id, ...) later_note(),
    cert_add_language = function(document_id, ...) later_note(),
    cert_download = function(document_id, lang = NULL, ...) later_note(),
    cert_preview = function(request = NULL, column = NULL, basis = NULL, lang = NULL, ...) later_note(),
    cert_approve = function(request_ids, ...) later_note(),
    cert_reject = function(request_id, ...) later_note(),
    cert_withdraw = function(request_id, ...) later_note(),
    cert_verify_file = function(...) later_note(),
    open_stored = function(analysis_id = NULL, file = NULL, ...) later_note(),
    open_in_workbench = function(analysis_id = NULL, file = NULL, batch = NULL, ...) later_note(),
    arm_version = function(version_id, ...) later_note()
  )
}
