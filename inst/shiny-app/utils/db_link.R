# utils/db_link.R
#
# The link of the analysis open in the app to a column of the database (design/phase2_database_spec.md 4.3, 4.2, 2.5,
# 2.6, 4.6 modified detection; critique 1). The link belongs to ONE chromatogram file: every new file (tab 1 publishes
# sync$infile$file_id and sync$infile$metadata) resets it before the column is detected again, and the report fields
# a link filled are tracked, so the next column is never saved or reported under the previous serial.
#
# Session contract (session$userData):
#   lcqc_db_link   reactiveValues: column_id, serial, column (the chip's facts of the column: list(column_id, serial,
#                  part_number, product_id, product_name, lot_number, status, n_analyses, line_name)), how (armed,
#                  origin, exact, pattern, contains, entered, chosen, card), armed_column_id (Test this column: used by
#                  exactly the next file), origin (the analysis opened from the database: list(analysis_id, uid,
#                  a_number, sha256, settings_sha256, results_digest, serial, saved_at, history_filters)),
#                  origin_pending (set by Open before the reload; consumed by the next file), filled (named list:
#                  input id -> list(value = what the link wrote, before = the value before)), saved_sha / saved (the
#                  analysis saved last in this session: list(analysis_id, a_number, uid, sha256, settings_sha256,
#                  results_digest)), method (the product's approved method version: list(version_id, name, version_no,
#                  settings_sha256, label)), method_match (TRUE / FALSE / NA), last_report_pdf (list(path, at)),
#                  modified (TRUE when the analysis differs from origin, NA without origin), candidates (several
#                  columns match: data.frame), unregistered (a serial found by a pattern but not registered:
#                  data.frame), instrument (list(id, name, source, choices)), notice (list(kept, conflicts)),
#                  file_id, file_name, metadata, registry_note. Phase 3 (build plan contract C6, utils/db_method.R):
#                  armed, ident, fill_pending, arm_filled, arm_pending, arm_notice (the arming), replay (list(a_number,
#                  same, saved_with): an analysis opened in the workbench, set by Open in workbench; cleared by a new
#                  file that is not an Open). method also holds named, n_named and settings (the version's settings:
#                  the method match of a version with named peaks leaves the peak-number fields out).
#   lcqc_db_history_restore   reactiveVal: the history page's filters to restore after an Open (4.6).
#   lcqc_db_footer_note()     the footer of the tab-9 PDF: "A-000124" (unchanged analysis opened from the database),
#                             "Modified from A-000124 (not saved to the database)", or NULL.
#   lcqc_db_report_made(path) tab 9 tells the last report it made (offered as an attachment in the Save dialog).
#   lcqc_db_registry_header(analysis_uid = NULL, ...)   header$registry of an analysis file (2.6).
#   lcqc_db_snapshot_fun()    the complete analysis as the Save dialog writes it (tests inject another).
#
# Functions:
#   db_link_server(input, output, session, sync, i18n, snapshot_fun)   root level: the column chip (output$db_chip),
#       the link lifecycle, Enter on the tab-9 serial field, Apply method, the modified detection, the actions
#       lcqc_db_actions$link / $arm.
#   db_link_new_file(session, file_id, metadata, file_name)   reset + detection for a new chromatogram file
#   db_link_set(session, column_id, how, prefill)   link a column (tracked prefill of tabs 8 and 9)
#   db_link_unlink(session)                           remove the link (tracked fields cleared)
#   db_link_refill(session, values, leftover)         the tracked prefill itself
#   db_link_find_instrument(session)                  instrument from the file's metadata / name, or remembered
#   lcqc_results_bundle(snapshot)                     the results bundle of an analysis (2.5): the app's adapter
#   db_link_live(snapshot)                            settings hash + results digest of an analysis (4.6)
#   db_registry_header(session, analysis_uid, form)   header$registry (2.6)
#   db_current_settings(main_input, sync, i18n, session)   the settings as Save/load writes them in an analysis

# The fields a link fills (input id -> kind). Tab 9: serial, part number, description, batch (lot) number, operator
# (only when empty); tab 8: column length, inner diameter and particle size.
LCQC_DB_LINK_FIELDS <- c(
  "rep-tpars_sn" = "text", "rep-tpars_pn" = "text", "rep-tpars_desc" = "text", "rep-tpars_bn" = "text",
  "rep-tpars_oper" = "text",
  "performance-tplate_len" = "num", "performance-tplate_dp" = "num", "performance-addmets_len" = "num",
  "performance-addmets_id" = "num", "performance-addmets_dp" = "num")

# The report fields that a new file checks for leftovers (input id -> label key of tab 9).
LCQC_DB_REPORT_FIELDS <- c("rep-tpars_sn" = "Column Serial Number", "rep-tpars_pn" = "Column Part Number",
                           "rep-tpars_desc" = "Column Description", "rep-tpars_bn" = "Batch Number")

`%||%` <- function(x, y) if (is.null(x)) y else x

# ---- small helpers ----------------------------------------------------------------------------------------------

.db_blank <- function(x) is.null(x) || !length(x) || all(is.na(x)) || !nzchar(trimws(paste(as.character(x), collapse = "")))

.db_txt1 <- function(x) {
  if (is.null(x) || !length(x)) return(NA_character_)
  if (is.list(x)) x <- unlist(x)
  if (!length(x) || is.na(x[1])) return(NA_character_)
  v <- trimws(as.character(x[1]))
  if (nzchar(v)) v else NA_character_
}

# Two input values are the same (text trimmed; numbers to 1e-9).
.db_same <- function(a, b) {
  if (.db_blank(a) && .db_blank(b)) return(TRUE)
  if (.db_blank(a) || .db_blank(b)) return(FALSE)
  na <- suppressWarnings(as.numeric(a[1]))
  nb <- suppressWarnings(as.numeric(b[1]))
  if (!is.na(na) && !is.na(nb)) return(abs(na - nb) < 1e-9)
  identical(trimws(as.character(a[1])), trimws(as.character(b[1])))
}

# The tab-8 column dimensions of a fresh session (config/default_settings.json): a field that still holds its default
# was not typed by the user, so a link fills it (the app starts with length 120 mm, i.d. 8 mm, dp 5 um).
LCQC_DB_LINK_DEFAULT_PATHS <- list(
  "performance-tplate_len" = c("perf", "tplate", "len", "value"), "performance-tplate_dp" = c("perf", "tplate", "dp", "value"),
  "performance-addmets_len" = c("perf", "addmets", "len", "value"), "performance-addmets_id" = c("perf", "addmets", "id", "value"),
  "performance-addmets_dp" = c("perf", "addmets", "dp", "value"))
.db_link_is_default <- function(id, value) {
  path <- LCQC_DB_LINK_DEFAULT_PATHS[[id]]
  if (is.null(path) || .db_blank(value)) return(FALSE)
  cfg <- tryCatch(jsonlite::read_json(system.file("shiny-app", "config", "default_settings.json", package = "lcqc")),
                  error = function(e) NULL)
  def <- tryCatch(cfg[[path]], error = function(e) NULL)
  !is.null(def) && .db_same(value, def)
}

.db_num_txt <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  if (!length(x) || is.na(x[1])) return(NA_character_)
  format(x[1], trim = TRUE, drop0trailing = TRUE)
}

# The open database of the session (NULL when none).
db_link_db <- function(session) {
  db <- if (!is.null(session)) session$userData$lcqc_db
  if (is.function(db)) shiny::isolate(db()) else NULL
}

# A database is configured (a path, even if it cannot be opened now): the link machinery is active. Without one,
# nothing of this file acts (the app as LCQC 1.2.0).
db_link_configured <- function(session) {
  st <- if (!is.null(session)) session$userData$lcqc_db_state
  if (!is.function(st)) return(FALSE)
  s <- shiny::isolate(st())$state %||% "none"
  !s %in% c("none", "no_driver")
}

db_link_init <- function(session = shiny::getDefaultReactiveDomain()) {
  ud <- session$userData
  if (is.null(ud$lcqc_db_link)) {
    ud$lcqc_db_link <- shiny::reactiveValues(
      column_id = NULL, serial = NULL, column = NULL, how = NULL, armed_column_id = NULL, origin = NULL,
      origin_pending = NULL, filled = list(), saved_sha = NULL, saved = NULL, method = NULL, method_match = NA,
      last_report_pdf = NULL, modified = NA, candidates = NULL, unregistered = NULL, instrument = NULL, notice = NULL,
      file_id = NULL, file_name = NULL, metadata = NULL, registry_note = NULL, method_version_id = NULL,
      # Phase 3 (contract C6; utils/db_method.R, arming): the armed version, the identification, the replay state of an
      # analysis opened in the workbench (U-F2), the fill in progress and the fields it wrote
      armed = NULL, ident = NULL, replay = NULL, fill_pending = FALSE, arm_filled = list(), arm_pending = NULL,
      arm_notice = NULL)
  }
  if (is.null(ud$lcqc_db_history_restore)) ud$lcqc_db_history_restore <- shiny::reactiveVal(NULL)
  invisible(ud$lcqc_db_link)
}

# The current value of a (root-level) input of the app.
db_link_get <- function(session, id) {
  inp <- session$userData$lcqc_db_main_input
  if (is.null(inp)) return(NULL)
  shiny::isolate(inp[[id]])
}

# Writes an input of the app (root-level id, e.g. "rep-tpars_sn"). Tests replace this function to see the writes.
db_link_update <- function(session, id, value) {
  if (!is.null(session) && is.function(session$rootScope)) session <- session$rootScope()
  if (identical(unname(LCQC_DB_LINK_FIELDS[id]), "num")) value <- suppressWarnings(as.numeric(value))
  if (is.null(value) || (length(value) == 1L && is.na(value) && !is.numeric(value))) value <- ""
  session$sendInputMessage(id, list(value = value))
  invisible(NULL)
}

# ---- registry values ---------------------------------------------------------------------------------------------

# "C18 150 x 4.6 mm (150 x 4.6 mm, 5 um, 100 A)": the product name with its dimensions (tab-9 description).
db_link_desc <- function(product) {
  if (is.null(product) || !NROW(product)) return(NA_character_)
  p <- as.list(product[1, , drop = FALSE])
  nm <- .db_txt1(p$name)
  dims <- character(0)
  l <- .db_num_txt(p$length_mm)
  i <- .db_num_txt(p$id_mm)
  if (!is.na(l) && !is.na(i)) dims <- c(dims, paste0(l, " x ", i, " mm"))
  else if (!is.na(l)) dims <- c(dims, paste0(l, " mm"))
  d <- .db_num_txt(p$particle_um)
  if (!is.na(d)) dims <- c(dims, paste0(d, " \u00b5m"))
  pa <- .db_num_txt(p$pore_A)
  if (!is.na(pa)) dims <- c(dims, paste0(pa, " \u00c5"))
  if (!length(dims)) return(nm)
  paste0(if (is.na(nm)) "" else paste0(nm, " "), "(", paste(dims, collapse = ", "), ")")
}

# The values a link writes (input id -> value) from a column card (lcqc::lcqc_db_column()).
db_link_registry_values <- function(card) {
  if (is.null(card)) return(list())
  col <- as.list(card$column[1, , drop = FALSE])
  pr <- card$product
  num <- function(x) { v <- suppressWarnings(as.numeric(x)); if (!length(v) || is.na(v[1])) NULL else v[1] }
  txt <- function(x) { v <- .db_txt1(x); if (is.na(v)) NULL else v }
  p <- if (NROW(pr)) as.list(pr[1, , drop = FALSE]) else list()
  v <- list(`rep-tpars_sn` = txt(col$serial), `rep-tpars_pn` = txt(col$part_number), `rep-tpars_desc` = txt(db_link_desc(pr)),
            `rep-tpars_bn` = txt(col$lot_number),
            `performance-tplate_len` = num(p$length_mm), `performance-addmets_len` = num(p$length_mm),
            `performance-tplate_dp` = num(p$particle_um), `performance-addmets_dp` = num(p$particle_um),
            `performance-addmets_id` = num(p$id_mm))
  Filter(Negate(is.null), v)
}

# The facts of a column shown on the chip (from its card).
db_link_column_facts <- function(card) {
  if (is.null(card) || !NROW(card$column)) return(NULL)
  c1 <- as.list(card$column[1, , drop = FALSE])
  list(column_id = as.numeric(c1$column_id), serial = c1$serial, part_number = .db_txt1(c1$part_number),
       product_id = as.numeric(c1$product_id), product_name = .db_txt1(c1$product_name),
       lot_number = .db_txt1(c1$lot_number), status = .db_txt1(c1$status),
       n_analyses = suppressWarnings(as.integer(c1$n_analyses %||% 0L)),
       attention = .db_txt1(c1$attention),
       line_name = if (NROW(card$line)) .db_txt1(card$line$name) else NA_character_,
       product = card$product, lot = card$lot)
}

# The column card, or NULL (a problem goes through the database's condition handling, without an alert).
db_link_card <- function(session, column_id) {
  db_call(lcqc::lcqc_db_column, column_id, alert = FALSE, session = session)
}

# ---- the tracked prefill (4.3) ---------------------------------------------------------------------------------------

# Writes 'values' (input id -> value) into the fields, tracking what it wrote:
#   * a field the link (or the previous link) wrote and the user has not changed since is replaced, or cleared (text)
#     / put back to its value before (numbers) when 'values' has nothing for it;
#   * an empty field is filled; a field holding the same value is just tracked;
#   * a field the user has typed into is kept: a conflict ('Use registry values').
# leftover = TRUE (a new file): the report fields that are not empty afterwards and were not written now are listed
# ('Report fields kept from the previous file').
db_link_refill <- function(session, values = list(), leftover = FALSE) {
  link <- db_link_init(session)
  filled <- shiny::isolate(link$filled) %||% list()
  ids <- unique(c(names(values), names(filled)))
  before <- lapply(stats::setNames(nm = unique(c(ids, names(LCQC_DB_REPORT_FIELDS)))), function(id) db_link_get(session, id))
  written <- character(0)
  cleared <- character(0)
  conflicts <- list()
  for (id in ids) {
    cur <- before[[id]]
    newv <- values[[id]]
    tr <- filled[[id]]
    unchanged <- !is.null(tr) && .db_same(cur, tr$value)
    if (!is.null(newv)) {
      if (.db_same(cur, newv)) {
        filled[[id]] <- list(value = newv, before = if (!is.null(tr)) tr$before else cur)
        written <- c(written, id)
      } else if (unchanged || .db_blank(cur) || .db_link_is_default(id, cur)) {
        db_link_update(session, id, newv)
        filled[[id]] <- list(value = newv, before = if (unchanged) tr$before else cur)
        written <- c(written, id)
      } else {
        # typed by the user (after the earlier link, or before this one): kept
        conflicts[[id]] <- newv
        filled[[id]] <- NULL
      }
    } else if (!is.null(tr)) {
      if (unchanged) {
        back <- if (identical(unname(LCQC_DB_LINK_FIELDS[id]), "num")) tr$before else ""
        db_link_update(session, id, back)
        cleared <- c(cleared, id)
      }
      filled[[id]] <- NULL
    }
  }
  link$filled <- filled
  kept <- character(0)
  if (isTRUE(leftover)) {
    # report fields that still hold something no link wrote now: typed by hand, from a method file or edited
    for (id in names(LCQC_DB_REPORT_FIELDS)) {
      if (!.db_blank(before[[id]]) && !(id %in% c(written, cleared))) kept <- c(kept, id)
    }
  }
  kept <- unique(c(kept, intersect(names(conflicts), names(LCQC_DB_REPORT_FIELDS))))
  link$notice <- if (length(kept) || length(conflicts)) list(kept = kept, conflicts = conflicts) else NULL
  invisible(list(written = written, conflicts = conflicts, kept = kept))
}

# The operator (tab 9) is the PC's display name when the field is empty, or still holds what an earlier link wrote
# (tracked like the other fields; otherwise the refill would clear it on the next link).
db_link_operator <- function(session) {
  nm <- unlist(lcqc_prefs_get("display_name"))
  if (!length(nm) || .db_blank(nm[1])) return(list())
  cur <- db_link_get(session, "rep-tpars_oper")
  tracked <- shiny::isolate(db_link_init(session)$filled)[["rep-tpars_oper"]]
  if (!.db_blank(cur) && !(!is.null(tracked) && .db_same(cur, tracked$value))) return(list())
  list(`rep-tpars_oper` = as.character(nm[1]))
}

# ---- linking --------------------------------------------------------------------------------------------------------

# Links the analysis to a column (an id or serial) and fills what the registry knows (prefill = TRUE). 'how': armed,
# origin, exact, pattern, contains, entered (Enter in the serial field), chosen (one of several), card (Test this
# column / an action), registered (created from the chip).
db_link_set <- function(session, column_id, how = "chosen", prefill = TRUE, leftover = FALSE) {
  link <- db_link_init(session)
  card <- db_link_card(session, column_id)
  if (is.null(card)) return(invisible(FALSE))
  facts <- db_link_column_facts(card)
  link$column_id <- facts$column_id
  link$serial <- facts$serial
  link$column <- facts
  link$how <- how
  link$candidates <- NULL
  link$unregistered <- NULL
  # the product's approved method version (Apply method)
  mv <- if (!is.na(facts$product_id)) db_call(lcqc::lcqc_db_method_for, facts$product_id, alert = FALSE, session = session)
  link$method <- if (NROW(mv)) {
    m <- list(version_id = as.numeric(mv$version_id[1]), name = mv$name[1],
              version_no = as.integer(mv$version_no[1]), settings_sha256 = mv$settings_sha256[1],
              label = paste0(mv$name[1], " v", mv$version_no[1]), named = FALSE, n_named = 0L, settings = NULL)
    # (Phase 3: a version with named peaks is compared without its peak-number fields; schema 1 has none)
    d <- db_arm_definition(m$version_id, session)
    if (!is.null(d)) { m$named <- d$named; m$n_named <- d$n_named; m$settings <- d$settings }
    m
  } else NULL
  link$method_version_id <- if (NROW(mv)) as.numeric(mv$version_id[1]) else NULL
  if (isTRUE(prefill)) {
    db_link_refill(session, c(db_link_registry_values(card), db_link_operator(session)), leftover = leftover)
  }
  invisible(TRUE)
}

# Removes the link ('x' on the chip): the fields it filled and nobody changed are cleared.
db_link_unlink <- function(session) {
  link <- db_link_init(session)
  link$column_id <- NULL
  link$serial <- NULL
  link$column <- NULL
  link$how <- NULL
  link$method <- NULL
  link$method_version_id <- NULL
  link$candidates <- NULL
  db_link_refill(session, list(), leftover = FALSE)
  link$notice <- NULL
  invisible(TRUE)
}

# The texts a column is detected from (lcqc::lcqc_db_find_column()).
db_link_texts <- function(metadata, file_name) {
  md <- if (is.list(metadata)) metadata else list()
  c(sample_id = .db_txt1(md$sample_id), sample_name = .db_txt1(md$sample_name),
    file_name = .db_txt1(file_name %||% md$file_name))
}

# Detection for the current file; links when exactly one registered column is found (no reset here).
db_link_detect <- function(session, armed = NULL, origin = NULL, prefill = TRUE, leftover = FALSE) {
  link <- db_link_init(session)
  if (is.null(db_link_db(session))) {
    if (isTRUE(leftover)) db_link_refill(session, list(), leftover = TRUE)
    return(invisible(NULL))
  }
  texts <- db_link_texts(shiny::isolate(link$metadata), shiny::isolate(link$file_name))
  found <- db_call(lcqc::lcqc_db_find_column, texts, armed = armed, origin = origin, alert = FALSE, session = session)
  reg <- if (NROW(found)) found[found$registered %in% TRUE, , drop = FALSE] else NULL
  if (NROW(reg) == 1L) {
    db_link_set(session, reg$column_id[1], how = reg$how[1], prefill = prefill, leftover = leftover)
  } else {
    if (NROW(reg) > 1L) link$candidates <- reg
    else if (NROW(found)) link$unregistered <- found
    if (isTRUE(prefill) || isTRUE(leftover)) db_link_refill(session, list(), leftover = leftover)
  }
  db_link_find_instrument(session)
  invisible(found)
}

# A new chromatogram file (tab 1 published a new sync$infile$file_id): the link of the previous file is reset (an
# armed column, or the analysis being opened, is consumed), then the column is detected for this file.
db_link_new_file <- function(session, file_id, metadata = NULL, file_name = NULL) {
  link <- db_link_init(session)
  if (identical(file_id, shiny::isolate(link$file_id))) return(invisible(FALSE))
  link$file_id <- file_id
  link$metadata <- metadata
  link$last_report_pdf <- NULL  # (a report belongs to the file it was made for)
  link$file_name <- file_name %||% (if (is.list(metadata)) metadata$file_name)
  if (!db_link_configured(session)) return(invisible(FALSE))
  armed <- shiny::isolate(link$armed_column_id)
  origin <- shiny::isolate(link$origin_pending)
  if (is.null(file_id)) origin <- NULL
  if (!is.null(file_id)) {
    link$armed_column_id <- NULL
    link$origin_pending <- NULL
  }
  # reset (the tracked fields stay tracked: the refill below replaces or clears them)
  link$column_id <- NULL
  link$serial <- NULL
  link$column <- NULL
  link$how <- NULL
  link$origin <- NULL
  link$candidates <- NULL
  link$unregistered <- NULL
  link$notice <- NULL
  link$method <- NULL
  link$method_version_id <- NULL
  link$method_match <- NA
  link$saved <- NULL
  link$saved_sha <- NULL
  link$modified <- NA
  link$instrument <- NULL
  link$registry_note <- NULL
  # (Phase 3: the armed version stays armed - its settings stay loaded - but the identification and the fill belong to
  # the previous chromatogram; the replay state to the analysis opened, unless this file is that analysis)
  link$ident <- NULL
  link$arm_notice <- NULL
  link$arm_pending <- NULL
  link$fill_pending <- FALSE
  if (is.null(origin)) link$replay <- NULL
  if (is.null(file_id)) {
    db_link_refill(session, list(), leftover = FALSE)
    link$notice <- NULL
    return(invisible(TRUE))
  }
  if (!is.null(origin)) {
    # an analysis opened from the database: its own values are restored, the link follows the database
    link$origin <- origin
    link$filled <- list()
    db_link_detect(session, origin = list(analysis_id = origin$analysis_id), prefill = FALSE)
    db_link_registry_note(session, origin)
    return(invisible(TRUE))
  }
  db_link_detect(session, armed = armed, prefill = TRUE, leftover = TRUE)
  invisible(TRUE)
}

# After Open: the archived file named another column than the database names now (2.6).
db_link_registry_note <- function(session, origin) {
  link <- db_link_init(session)
  was <- .db_txt1(origin$file_serial)
  now <- .db_txt1(shiny::isolate(link$serial))
  link$registry_note <- if (!is.na(was) && !identical(lcqc::lcqc_key(was), lcqc::lcqc_key(now %||% ""))) {
    list(was = was, now = now)
  } else NULL
  invisible(NULL)
}

# Instrument of the file (4.3, critique 11): match_text against the instrument name of the file, then its name; one
# match = preselected ('metadata'); none = the PC's last instrument ('remembered', amber); several = the user chooses.
db_link_find_instrument <- function(session) {
  link <- db_link_init(session)
  if (is.null(db_link_db(session))) return(invisible(NULL))
  md <- shiny::isolate(link$metadata)
  texts <- c(instrument_name = .db_txt1(if (is.list(md)) md$instrument_name), file_name = .db_txt1(shiny::isolate(link$file_name)))
  hits <- db_call(lcqc::lcqc_db_find_instrument, texts, alert = FALSE, session = session)
  out <- NULL
  if (NROW(hits) == 1L) {
    out <- list(id = as.numeric(hits$instrument_id[1]), name = hits$name[1], source = "metadata", choices = NULL)
  } else if (NROW(hits) > 1L) {
    out <- list(id = NULL, name = NULL, source = "chosen", choices = stats::setNames(as.numeric(hits$instrument_id), hits$name))
  } else {
    last <- suppressWarnings(as.numeric(unlist(lcqc_prefs_get("instrument_id")))[1])
    if (length(last) && !is.na(last)) out <- list(id = last, name = NULL, source = "remembered", choices = NULL)
  }
  link$instrument <- out
  invisible(out)
}

# ---- the analysis as a file (2.5, 2.6) --------------------------------------------------------------------------------

# The results bundle of an analysis (the app's adapter, 2.5): today the package's reader of the state layout this app
# writes. When the app's state layout changes, only this function changes.
lcqc_results_bundle <- function(snapshot) {
  lcqc::lcqc_results_bundle_legacy(snapshot$content)
}

# The settings of the analysis, exactly as Save/load writes them in an analysis file (settings_server.R).
db_current_settings <- function(main_input, sync, i18n, session = shiny::getDefaultReactiveDomain()) {
  shiny::isolate({
    s <- get_current_settings(main_input, i18n,
                              rt_user = list(shim = sync$infile$rt_user, csv = sync$infile$csv_rt_user))
    ud <- if (!is.null(session)) session$userData
    if (is.environment(ud) && is.function(ud$perf_get_retf_ref)) s$perf$retf$ref$selected <- ud$perf_get_retf_ref()
    s
  })
}

# Settings hash and results digest of an analysis (snapshot) for the modified detection (4.6). The chromatogram files
# are not read (they do not count for the digest).
db_link_live <- function(snapshot) {
  s <- snapshot
  if (is.list(s$content$state)) s$content$state[["infile.files"]] <- NULL
  b <- lcqc_results_bundle(s)
  sm <- lcqc::lcqc_analysis_summary(b, s$header, trace_points = 10L)
  list(settings_sha256 = lcqc::lcqc_settings_hash(s$content$settings),
       results_digest = lcqc::lcqc_results_digest(sm$peaks, sm$results), settings = s$content$settings)
}

# The method match of the live analysis ('live' of db_link_live()) with a method version (link$method): as the record
# step decides it (lcqc::lcqc_method_match): a version with named peaks leaves the peak-number fields out on both sides
# (they are filled from the identification), else the settings hashes are compared. TRUE / FALSE.
db_link_method_match <- function(live, mv) {
  if (isTRUE(mv$named) && is.list(mv$settings) && is.list(live$settings)) {
    m <- tryCatch(lcqc::lcqc_method_match(live$settings, mv$settings, named = TRUE), error = function(e) NA_integer_)
    return(identical(m, 1L))
  }
  identical(live$settings_sha256, mv$settings_sha256)
}

# header$registry (2.6): what a saved file says about itself. 'form' (the Save dialog) overrides the link's values.
db_registry_header <- function(session, analysis_uid = NULL, form = list()) {
  link <- db_link_init(session)
  db <- db_link_db(session)
  col <- shiny::isolate(link$column)
  mv <- shiny::isolate(link$method)
  st <- shiny::isolate(session$userData$lcqc_db_state())
  pick <- function(a, b) { v <- .db_txt1(a); if (is.na(v)) .db_txt1(b) else v }
  reg <- list(
    db_uid = pick(if (!is.null(db)) db$uid, st$db_uid),
    analysis_uid = analysis_uid,
    serial = pick(form$serial, col$serial),
    part_number = pick(form$part_number, col$part_number),
    lot_number = pick(form$lot_number, col$lot_number),
    method = pick(form$method, mv$label),
    method_version_uid = .db_txt1(form$method_version_uid),
    instrument = .db_txt1(form$instrument),
    test_mix = .db_txt1(form$test_mix),
    analyst = .db_txt1(form$analyst),
    registered_by = if (!is.null(db)) .db_txt1(db$actor$login) else .db_txt1(lcqc::lcqc_db_actor()$login),
    registered_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"))
  reg <- lapply(reg, function(v) if (is.null(v) || (length(v) == 1L && is.na(v))) NULL else v)
  reg$analysis_uid <- analysis_uid
  reg
}

# ---- the chip (output$db_chip) -------------------------------------------------------------------------------------

# A button of the chip: sets the root input 'db_chip_act' to list(action, arg).
.db_chip_btn <- function(label, action, arg = "", cls = "btn btn-default btn-xs", title = NULL, style = NULL) {
  tags$button(type = "button", class = cls, title = title, style = paste("margin-left: 4px;", style %||% ""),
              onclick = sprintf("Shiny.setInputValue('db_chip_act', {action: '%s', arg: %s, n: Date.now()}, {priority: 'event'}); return false;",
                                action, jsonlite::toJSON(as.character(arg), auto_unbox = TRUE)),
              label)
}

db_chip_ui <- function(session, i18n) {
  link <- db_link_init(session)
  tr <- function(x) i18n$t(x)
  if (!db_link_configured(session)) return(NULL)
  col <- link$column
  origin <- link$origin
  db <- session$userData$lcqc_db()
  parts <- list()
  if (!is.null(origin)) {
    a <- origin$a_number %||% ""
    if (isTRUE(link$modified)) {
      parts[[length(parts) + 1]] <- tags$span(class = "lcqc-db-chip-origin", title = tr("The analysis differs from the one stored in the database."),
        style = "background: #fff3cd; color: #8a6d00; border: 1px solid #ffe08a; border-radius: 10px; padding: 1px 8px; margin-left: 8px;",
        icon("pen"), " ", sprintf(tr("Modified from %s (not saved)"), a))
    } else {
      parts[[length(parts) + 1]] <- tags$span(class = "lcqc-db-chip-origin", title = tr("Opened from the database"),
        style = "background: #e8f4fd; border: 1px solid #b6dcf7; border-radius: 10px; padding: 1px 8px; margin-left: 8px;",
        icon("database"), " ", a)
    }
  }
  chip_style <- "border-radius: 10px; padding: 1px 8px; margin-left: 8px; font-weight: normal;"
  if (!is.null(col)) {
    status <- col$status
    txt <- paste(c(col$serial, if (!is.na(col$part_number)) col$part_number,
                   if (!is.na(col$lot_number)) paste(tolower(tr("Lot")), col$lot_number),
                   paste0(db_rec_status_label(status, tr), " (", col$n_analyses %||% 0L, ")")), collapse = " \u00b7 ")
    parts[[length(parts) + 1]] <- tags$span(
      class = "lcqc-db-chip", style = paste(chip_style, "background: #eef7ee; border: 1px solid #b7dfb9;"),
      tags$a(href = "#", style = "color: #2c6e31; text-decoration: none;", title = tr("Open the column card"),
             onclick = "Shiny.setInputValue('db_chip_act', {action: 'card', n: Date.now()}, {priority: 'event'}); return false;",
             icon("link"), " ", txt),
      if (!is.na(col$attention %||% NA)) tags$span(style = "color: #c62828; margin-left: 4px;", title = tr("Attention: the release basis of this shipped column changed"), icon("triangle-exclamation")),
      tags$a(href = "#", title = tr("Unlink"), style = "margin-left: 6px; color: #888; text-decoration: none;",
             onclick = "Shiny.setInputValue('db_chip_act', {action: 'unlink', n: Date.now()}, {priority: 'event'}); return false;",
             HTML("&times;")))
  } else if (NROW(link$candidates)) {
    cand <- link$candidates
    parts[[length(parts) + 1]] <- tags$span(
      class = "lcqc-db-chip", style = paste(chip_style, "background: #fff8e1; border: 1px solid #ffe08a;"),
      tr("Several columns match:"),
      lapply(seq_len(nrow(cand)), function(i) .db_chip_btn(cand$serial[i], "pick", cand$column_id[i])))
  } else if (NROW(link$unregistered) && !is.null(db)) {
    u <- link$unregistered
    parts[[length(parts) + 1]] <- tags$span(
      class = "lcqc-db-chip", style = paste(chip_style, "background: #fff8e1; border: 1px solid #ffe08a;"),
      tr("No column"), " \u00b7 ",
      .db_chip_btn(sprintf(tr("Register %s"), u$serial[1]), "register", u$serial[1], cls = "btn btn-warning btn-xs"),
      .db_chip_btn(tr("Link..."), "link_form"))
  } else {
    parts[[length(parts) + 1]] <- tags$span(
      class = "lcqc-db-chip", style = paste(chip_style, "background: #f4f5f7; border: 1px solid #dee2e6; color: #666;"),
      tr("No column"), " \u00b7 ",
      if (!is.null(db)) tags$input(type = "text", class = "lcqc-db-chip-serial", placeholder = tr("Link..."),
                                   title = tr("Type or scan a serial number and press Enter"),
                                   style = "width: 130px; height: 20px; font-size: 12px; padding: 0 4px; border: 1px solid #ccc; border-radius: 3px;",
                                   onkeydown = "if (event.key === 'Enter') { Shiny.setInputValue('db_chip_act', {action: 'link_serial', arg: this.value, n: Date.now()}, {priority: 'event'}); return false; }")
      else tags$span(style = "color: #999;", tr("database not available")))
  }
  mv <- link$method
  armed <- link$armed
  named_txt <- function(x) if (isTRUE(x$named) && isTRUE(x$n_named > 0)) paste0(" \u00b7 ", sprintf(tr("%s named peaks"), x$n_named))
  # (Phase 3: a version with named peaks also offers Apply until it is armed, as Apply arms it)
  need_arm <- !is.null(mv) && isTRUE(mv$named) && !identical(armed$version_id, mv$version_id)
  if (!is.null(mv) && (isFALSE(link$method_match) || need_arm)) {
    parts[[length(parts) + 1]] <- tags$span(
      style = "margin-left: 8px; color: #555;", tr("Method:"), " ", mv$label, named_txt(mv),
      .db_chip_btn(tr("Apply"), "apply_method", mv$version_id, cls = "btn btn-primary btn-xs",
                   title = tr("Load the approved settings of this product's test method")))
  } else if (!is.null(armed)) {
    parts[[length(parts) + 1]] <- tags$span(
      class = "lcqc-db-chip-armed", style = "margin-left: 8px; color: #2c6e31;",
      title = tr("The named peaks of this method version fill the peak numbers after each integration"),
      icon("crosshairs"), " ", tr("Method:"), " ", armed$label, named_txt(armed))
  }
  n_ed <- db_link_edited(session)
  if (n_ed > 0) {
    parts[[length(parts) + 1]] <- tags$span(
      class = "lcqc-db-chip-edited", title = tr("Peaks of this analysis were edited by hand in the peak editor (tab 4)"),
      style = "background: #fff3cd; color: #8a6d00; border: 1px solid #ffe08a; border-radius: 10px; padding: 1px 8px; margin-left: 8px;",
      icon("pen"), " ", sprintf(tr("Edited by hand (%s)"), n_ed))
  }
  rp <- link$replay
  if (is.list(rp)) {
    parts[[length(parts) + 1]] <- if (isFALSE(rp$same)) {
      tags$span(class = "lcqc-db-chip-replay",
                style = "background: #fff3cd; color: #8a6d00; border: 1px solid #ffe08a; border-radius: 10px; padding: 1px 8px; margin-left: 8px;",
                icon("triangle-exclamation"), " ",
                sprintf(tr("This LCQC computes different results from the saved ones (saved with LCQC %s)"), rp$saved_with %||% "-"))
    } else {
      tags$span(class = "lcqc-db-chip-replay",
                style = "background: #e8f4fd; border: 1px solid #b6dcf7; border-radius: 10px; padding: 1px 8px; margin-left: 8px;",
                icon("database"), " ", sprintf(tr("Opened from the database: %s"), rp$a_number %||% "-"))
    }
  }
  idn <- link$ident
  if (!is.null(armed) && is.list(idn)) {
    bad <- length(idn$missing) || length(idn$ambiguous) || isTRUE(idn$n_unassigned > 0)
    parts[[length(parts) + 1]] <- tags$div(
      class = "lcqc-db-chip-ident", `data-state` = if (bad) "flag" else "ok",
      style = paste("display: block; margin-top: 3px; padding: 1px 8px; font-weight: normal;",
                    if (bad) "color: #8a6d00;" else "color: #2c6e31;"),
      icon(if (bad) "triangle-exclamation" else "check"), " ", db_arm_ident_text(idn, tr))
  }
  an <- link$arm_notice
  if (!is.null(an)) {
    # (the peak-number fields and tab 9's specification texts: utils/db_method.R db_arm_field_label())
    labels <- vapply(an$kept, function(id) db_arm_field_label(id, tr), character(1))
    only_peaks <- all(an$kept %in% names(DB_ARM_FIELDS))
    parts[[length(parts) + 1]] <- tags$div(
      class = "lcqc-db-chip-arm-notice",
      style = "display: block; margin-top: 3px; padding: 2px 8px; background: #fff8e1; border: 1px solid #ffe08a; border-radius: 4px; font-weight: normal;",
      icon("triangle-exclamation", style = "color: #f0a500;"), " ",
      if (only_peaks) tr("Peak fields changed by hand were kept (not filled from the method):")
      else tr("Fields changed by hand were kept (not filled from the method):"), " ", paste(labels, collapse = ", "),
      .db_chip_btn(tr("Use method values"), "arm_use", cls = "btn btn-primary btn-xs"),
      .db_chip_btn(tr("Keep"), "arm_keep"))
  }
  if (!is.null(link$registry_note)) {
    n <- link$registry_note
    parts[[length(parts) + 1]] <- tags$span(style = "margin-left: 8px; color: #8a6d00;", icon("circle-info"), " ",
      sprintf(tr("This file was saved for %s; it is now linked to %s."), n$was, n$now %||% "-"))
  }
  nt <- link$notice
  if (!is.null(nt)) {
    labels <- vapply(nt$kept, function(id) as.character(tr(LCQC_DB_REPORT_FIELDS[[id]])), character(1))
    parts[[length(parts) + 1]] <- tags$div(
      class = "lcqc-db-chip-notice",
      style = "display: block; margin-top: 3px; padding: 2px 8px; background: #fff8e1; border: 1px solid #ffe08a; border-radius: 4px; font-weight: normal;",
      icon("triangle-exclamation", style = "color: #f0a500;"), " ",
      if (length(labels)) tagList(tr("Report fields kept from the previous file:"), " ", paste(labels, collapse = ", "))
      else tr("The registry has other values for some fields."),
      if (length(nt$conflicts)) .db_chip_btn(tr("Use registry values"), "use_registry", cls = "btn btn-primary btn-xs"),
      if (length(nt$kept)) .db_chip_btn(tr("Clear them"), "clear_kept"),
      .db_chip_btn(tr("Keep"), "keep_kept"))
  }
  tags$span(id = "db_chip_area", tagList(parts))
}

# The number of peaks edited by hand in the published detection (the peak editor, tab 4; 0 when none)
db_link_edited <- function(session) {
  det <- session$userData$lcqc_sync$peak_detection$outputs
  if (!is.list(det)) return(0L)
  n <- tryCatch(lcqc::lcqc_peak_edit_summary(det)$n_peaks, error = function(e) 0L)
  if (length(n) && !is.na(n[1])) as.integer(n[1]) else 0L
}

# The chip's line of an identification: "4/4 peaks named", or "3/4 . naphthalene missing . 1 unassigned peak"
db_arm_ident_text <- function(idn, tr = function(x) x) {
  ok <- !length(idn$missing) && !length(idn$ambiguous)
  bits <- if (ok) sprintf(tr("%s/%s peaks named"), idn$n_named, idn$n_total) else paste0(idn$n_named, "/", idn$n_total)
  for (nm in idn$missing) bits <- c(bits, sprintf(tr("%s missing"), nm))
  for (nm in idn$ambiguous) bits <- c(bits, sprintf(tr("%s ambiguous"), nm))
  n <- as.integer(idn$n_unassigned %||% 0L)
  if (isTRUE(n == 1L)) bits <- c(bits, tr("1 unassigned peak")) else if (isTRUE(n > 1L)) bits <- c(bits, sprintf(tr("%s unassigned peaks"), n))
  paste(bits, collapse = " \u00b7 ")
}

# ---- the server part ----------------------------------------------------------------------------------------------------

# Root level (app.R, WP4 block): input/output/session of the app.
db_link_server <- function(input, output, session, sync, i18n, snapshot_fun = NULL) {
  db_app_init(session)
  link <- db_link_init(session)
  ud <- session$userData
  ud$lcqc_db_main_input <- input
  if (is.null(ud$lcqc_sync)) ud$lcqc_sync <- sync
  if (is.null(snapshot_fun)) {
    snapshot_fun <- function() lcqc_analysis_snapshot(session, input, sync, db_current_settings(input, sync, i18n, session))
  }
  ud$lcqc_db_snapshot_fun <- snapshot_fun
  tr <- db_tr(session)

  # the footer of the tab-9 report and the last report made
  ud$lcqc_db_footer_note <- function() {
    o <- shiny::isolate(link$origin)
    if (is.null(o) || !db_link_configured(session)) return(NULL)
    if (isTRUE(shiny::isolate(link$modified))) sprintf(tr("Modified from %s (not saved to the database)"), o$a_number) else o$a_number
  }
  ud$lcqc_db_report_made <- function(path) {
    if (!db_link_configured(session) || is.null(path) || !length(path) || !nzchar(path[1])) return(invisible(NULL))
    if (grepl("[.]pdf$", path[1], ignore.case = TRUE) && file.exists(path[1])) link$last_report_pdf <- list(path = path[1], at = Sys.time())
    invisible(NULL)
  }
  ud$lcqc_db_registry_header <- function(analysis_uid = NULL, form = list()) db_registry_header(session, analysis_uid, form)
  # an analysis file opened through Save/load that names an analysis of this database: the database is the truth (2.6)
  ud$lcqc_db_registry_check <- function(registry) {
    uid <- .db_txt1(if (is.list(registry)) registry$analysis_uid)
    if (is.na(uid) || is.null(db_link_db(session))) return(invisible(NULL))
    a <- db_call(function(d, u) tryCatch(lcqc::lcqc_db_get(d, "analysis", key = u), error = function(e) NULL), uid,
                 alert = FALSE, session = session)
    if (!NROW(a)) return(invisible(NULL))
    now <- if (!is.na(a$column_id[1])) db_call(function(d, id) lcqc::lcqc_db_get(d, "column", id = id)$serial, a$column_id[1],
                                               alert = FALSE, session = session) else NA_character_
    was <- .db_txt1(registry$serial)
    if (!identical(lcqc::lcqc_key(was %||% ""), lcqc::lcqc_key(now %||% ""))) {
      db_alert(session, tr("Database"), sprintf(tr("This file was saved for %s; the database now links its analysis %s to %s."),
                                                if (is.na(was)) "-" else was, sprintf("A-%06d", as.integer(a$analysis_id[1])),
                                                if (is.null(now) || is.na(now)) "-" else now), "warning")
      return(invisible(TRUE))
    }
    invisible(FALSE)
  }

  # every new chromatogram file: reset + detection (4.3)
  observeEvent(sync$infile$file_id, {
    md <- shiny::isolate(sync$infile$metadata)
    db_link_new_file(session, sync$infile$file_id, md, if (is.list(md)) md$file_name)
  }, ignoreNULL = FALSE)

  # a database that becomes available while a file is loaded: detection for that file (no reset)
  observeEvent(ud$lcqc_db(), {
    db <- ud$lcqc_db()
    session$sendCustomMessage("lcqc_db_on", list(on = !is.null(db)))
    # (a version armed from another database is not this database's)
    a <- shiny::isolate(link$armed)
    if (!is.null(a) && !is.null(db) && !identical(a$db_uid, db$uid)) db_arm_clear(session)
    if (!is.null(db) && !is.null(shiny::isolate(link$file_id)) && is.null(shiny::isolate(link$column_id))) {
      # (an analysis opened from the database while the connection was still being made: its column now)
      o <- shiny::isolate(link$origin)
      if (is.null(o)) db_link_detect(session, prefill = TRUE, leftover = FALSE)
      else {
        db_link_detect(session, origin = list(analysis_id = o$analysis_id), prefill = FALSE)
        db_link_registry_note(session, o)
      }
    }
  }, ignoreNULL = FALSE)

  output$db_chip <- renderUI({
    ud$lcqc_db_state()
    db_chip_ui(session, i18n)
  })

  link_serial <- function(serial, how = "entered") {
    serial <- trimws(as.character(serial %||% ""))
    if (!nzchar(serial)) return(invisible(FALSE))
    if (is.null(db_link_db(session))) return(invisible(FALSE))
    hit <- db_call(function(db, s) tryCatch(lcqc::lcqc_db_get(db, "column", key = s), error = function(e) NULL), serial,
                   alert = FALSE, session = session)
    if (!NROW(hit)) {
      db_alert(session, tr("Database"), sprintf(tr("The serial number %s is not registered."), serial), "warning")
      return(invisible(FALSE))
    }
    db_link_set(session, hit$column_id[1], how = how, prefill = TRUE)
  }

  # the chip's buttons
  observeEvent(input$db_chip_act, {
    a <- input$db_chip_act
    act <- a$action %||% ""
    arg <- a$arg
    if (identical(act, "unlink")) db_link_unlink(session)
    else if (identical(act, "card")) {
      cid <- shiny::isolate(link$column_id)
      if (!is.null(cid)) db_navigate("columns", kind = "serial", id = cid, label = shiny::isolate(link$serial), session = session)
    } else if (identical(act, "pick")) db_link_set(session, as.numeric(arg), how = "chosen", prefill = TRUE)
    else if (identical(act, "link_serial")) link_serial(arg)
    else if (identical(act, "link_form")) {
      showModal(modalDialog(title = tr("Link to a column"),
                            textInput("db_chip_serial", tr("Serial number"), value = ""),
                            footer = tagList(modalButton(tr("Cancel")), actionButton("db_chip_serial_go", tr("Link"), class = "btn-primary")),
                            easyClose = TRUE))
    } else if (identical(act, "register")) db_link_register_modal(session, arg, tr)
    else if (identical(act, "apply_method")) {
      vid <- suppressWarnings(as.numeric(arg))
      if (!is.na(vid)) ud$lcqc_db_actions$apply_method(vid)
    } else if (identical(act, "use_registry")) {
      nt <- shiny::isolate(link$notice)
      filled <- shiny::isolate(link$filled)
      for (id in names(nt$conflicts)) {
        db_link_update(session, id, nt$conflicts[[id]])
        filled[[id]] <- list(value = nt$conflicts[[id]], before = db_link_get(session, id))
      }
      link$filled <- filled
      link$notice <- NULL
    } else if (identical(act, "clear_kept")) {
      nt <- shiny::isolate(link$notice)
      for (id in nt$kept) db_link_update(session, id, "")
      link$notice <- NULL
    } else if (identical(act, "keep_kept")) link$notice <- NULL
    else if (identical(act, "arm_use")) db_arm_use_values(session)
    else if (identical(act, "arm_keep")) link$arm_notice <- NULL
  })
  observeEvent(input$db_chip_serial_go, {
    removeModal()
    link_serial(input$db_chip_serial)
  })

  # Enter in the tab-9 Serial Number field (an explicit link, 4.2)
  observeEvent(input$db_serial_enter, {
    if (is.null(shiny::isolate(link$file_id))) return()
    link_serial(input$db_serial_enter$value %||% input$db_serial_enter)
  })

  # register an unknown serial found by a pattern (the chip's Register)
  observeEvent(input$db_reg_go, {
    serial <- trimws(input$db_reg_serial %||% "")
    prod <- input$db_reg_product
    lot <- trimws(input$db_reg_lot %||% "")
    if (!nzchar(serial) || .db_blank(prod)) {
      db_alert(session, tr("Database"), tr("Enter the serial number and choose the product."), "warning")
      return()
    }
    res <- db_call(lcqc::lcqc_db_columns_add, serial, product = as.numeric(prod), lot = if (nzchar(lot)) lot else NULL,
                   packed_on = input$db_reg_packed %||% Sys.Date(), accept_pattern = TRUE,
                   write = TRUE, session = session)
    if (is.null(res)) return()
    if (!isTRUE(res$ok[1])) {
      db_alert(session, tr("Database"), paste(tr("The column was not registered:"), res$problem[1]), "warning")
      return()
    }
    removeModal()
    db_link_set(session, res$column_id[1], how = "registered", prefill = TRUE)
  })

  # a method loaded while a column is linked: the registry values are written again (4.3, 1.5)
  ud$lcqc_db_method_applied <- function(config, name, origin) {
    if (is.null(shiny::isolate(link$column_id))) return(invisible(NULL))
    card <- db_link_card(session, shiny::isolate(link$column_id))
    if (is.null(card)) return(invisible(NULL))
    filled <- shiny::isolate(link$filled)
    vals <- db_link_registry_values(card)
    for (id in names(vals)) {
      db_link_update(session, id, vals[[id]])
      filled[[id]] <- list(value = vals[[id]], before = filled[[id]]$before %||% "")
    }
    link$filled <- filled
    if (identical(origin, "file")) {
      shiny::showNotification(tr("The column's registry values (serial, part and batch numbers, dimensions) were written again after the method was loaded."),
                              type = "message", duration = 8)
    }
    invisible(NULL)
  }

  # actions of the database pages: link a column now, or arm it for the next file (Test this column)
  ud$lcqc_db_actions$link <- function(column_id, arm = FALSE, armed = NULL, ...) {
    if (isTRUE(arm) || isTRUE(armed) || is.null(shiny::isolate(link$file_id))) {
      link$armed_column_id <- column_id
      shiny::showNotification(tr("The next chromatogram file you load is linked to this column."), type = "message", duration = 6)
      return(invisible("armed"))
    }
    db_link_set(session, column_id, how = "card", prefill = TRUE)
    invisible("linked")
  }
  ud$lcqc_db_actions$arm <- function(column_id, ...) ud$lcqc_db_actions$link(column_id, arm = TRUE)
  # Phase 3 (contract C1): arm a method version without loading its settings (an analysis opened in the workbench keeps
  # its own settings); its named peaks fill the peak-number fields after the next integration (now, when one exists)
  ud$lcqc_db_actions$arm_version <- function(version_id, fill = TRUE, ...) db_arm_version(version_id, session = session, fill = fill)
  db_arm_server(input, session, sync)

  # ---- modified detection and the method match (4.6, 4.3), debounced 1 s ----
  live_trigger <- reactive({
    if (is.null(link$origin) && is.null(link$method)) return(NULL)
    vals <- shiny::reactiveValuesToList(input)
    list(vals[vapply(names(vals), function(n) lcqc_input_saved(n, vals[[n]]), logical(1))],
         lapply(c("baseline", "smoothing", "peak_detection", "integration", "deconvolution", "symmetry", "metrics"),
                function(s) if (shiny::is.reactivevalues(sync[[s]])) sync[[s]]$completed),
         sync$metrics$tplate_outputs, sync$metrics$res_outputs, sync$symmetry$outputs, sync$peak_detection$outputs)
  })
  live_d <- debounce(live_trigger, getOption("lcqc.db_modified_debounce_ms", 1000))
  observe({
    if (is.null(live_d())) return()
    if (lcqc_restoring(session)) return()
    shiny::isolate(db_link_check_live(session))
  })
  invisible(NULL)
}

# Compares the analysis open now with the analysis it was opened from (modified) and with the linked method version.
db_link_check_live <- function(session) {
  link <- db_link_init(session)
  origin <- link$origin
  mv <- link$method
  if (is.null(origin) && is.null(mv)) return(invisible(NULL))
  fun <- session$userData$lcqc_db_snapshot_fun
  live <- tryCatch(db_link_live(fun()), error = function(e) NULL)
  if (is.null(live)) return(invisible(NULL))
  if (!is.null(origin)) {
    link$modified <- !identical(live$settings_sha256, origin$settings_sha256) ||
      !identical(live$results_digest, origin$results_digest)
  }
  link$method_match <- if (!is.null(mv)) db_link_method_match(live, mv) else NA
  invisible(live)
}

# The chip's Register: a small form (product preselected from the line whose pattern found the serial, lot, packed on).
db_link_register_modal <- function(session, serial, tr) {
  prods <- db_call(lcqc::lcqc_db_list, "product", alert = FALSE, session = session)
  choices <- if (NROW(prods)) stats::setNames(as.character(prods$product_id), paste(prods$part_number, prods$name)) else character(0)
  sel <- NULL
  db <- db_link_db(session)
  if (NROW(prods) && !is.null(db)) {
    lines <- db_call(lcqc::lcqc_db_list, "product_line", alert = FALSE, session = session)
    if (NROW(lines)) {
      hit <- tryCatch(lcqc::lcqc_pattern_find(serial, data.frame(line_id = lines$line_id, pattern = lines$serial_pattern)),
                      error = function(e) NULL)
      if (NROW(hit)) {
        p <- prods[prods$line_id %in% hit$line_id[1], , drop = FALSE]
        if (NROW(p)) sel <- as.character(p$product_id[1])
      }
    }
  }
  showModal(modalDialog(
    title = tr("Register a column"),
    textInput("db_reg_serial", tr("Serial number"), value = serial),
    selectInput("db_reg_product", tr("Product"), choices = choices, selected = sel),
    textInput("db_reg_lot", tr("Lot number"), value = ""),
    dateInput("db_reg_packed", tr("Packed on"), value = Sys.Date()),
    footer = tagList(modalButton(tr("Cancel")), actionButton("db_reg_go", tr("Register and link"), class = "btn-primary")),
    easyClose = TRUE))
}

# ---- code labels (shown raw in grey when unknown, 3.4) ----------------------------------------------------------------

# The labels are those of the registry pages (DB_CODE_LABELS of utils/db_pages.R, translated in zz_db_tables.json);
# the same English keys are used here when that file is not loaded.
.db_rec_status_labels <- c(packed = "Column packed", in_test = "Column in test", passed = "Column passed",
                           failed = "Column failed", shipped = "Column shipped", returned = "Column returned",
                           scrapped = "Column scrapped", void = "Column void")
.db_rec_verdict_labels <- c(pass = "Verdict: pass", fail = "Verdict: fail", none = "Verdict: undecided")

db_rec_status_label <- function(code, tr = function(x) x) {
  code <- .db_txt1(code)
  if (is.na(code)) return("")
  if (exists("db_code_text", mode = "function")) return(as.character(db_code_text("column", code, tr)))
  if (code %in% names(.db_rec_status_labels)) as.character(tr(.db_rec_status_labels[[code]])) else code
}
db_rec_verdict_label <- function(code, tr = function(x) x) {
  code <- .db_txt1(code)
  if (is.na(code)) code <- "none"
  if (exists("db_code_text", mode = "function")) return(as.character(db_code_text("verdict", code, tr)))
  if (code %in% names(.db_rec_verdict_labels)) as.character(tr(.db_rec_verdict_labels[[code]])) else code
}
