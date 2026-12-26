# utils/db_method.R
#
# Applying a method (a set of LCQC settings) to the app: the body of the Save/load method import, shared by the
# Save/load dialog (settings_server.R), "Load into the app" on the Products & methods page and "Apply" on the column
# chip (design/phase2_database_spec.md 1.5, 4.3, 4.7).
#
#   lcqc_apply_method(settings, name, session, i18n, sync, modules, skip_per_run = TRUE, legacy = TRUE,
#                     notify = TRUE, origin = "database")
#       settings     the settings as read from a method file / an analysis / method_version.settings_json (a list)
#       name         shown as "Loaded Settings" in the status bar
#       session      any session of the app (the root session is used: the inputs have their full ids)
#       modules      the modules to load (default all); those the settings do not hold are left as they are
#       skip_per_run TRUE: the per-run fields (lcqc::LCQC_METHOD_PER_RUN_FIELDS: serial, part and batch numbers,
#                    description, operator, document number, back pressure, column dimensions) are never written.
#                    The Save/load dialog passes FALSE (method files load everything, as in LCQC 1.2.0).
#       legacy       TRUE: method files of LCQC 1.0.0 or earlier are loaded as that version used them
#                    (legacy_method_fix()); the Save/load dialog passes FALSE for the settings of an analysis.
#       notify       TRUE: the success / error alerts of the Save/load dialog
#     Returns invisibly list(ok, loaded, missing, message, note). After loading, the optional hook
#     session$userData$lcqc_db_method_applied(config, name, origin) is called (WP4: re-applies the registry values
#     of a linked column, with a notice).
#   db_apply_method_version(version_id, session)   lcqc_apply_method() for an approved method version of the
#     database, then its test conditions (conditions_json: tab 9 mp, flow, temp, inj, sp; tab 8 flow rate), then the
#     arming of the version (Phase 3: db_arm_version(), below). This is session$userData$lcqc_db_actions$apply_method.
#   db_arm_*   arming (named peaks fill the peak-number fields after each integration), the tab-9 specification texts
#     and certificate preview (Phase 3 WP5; see the section below). lcqc_apply_method() itself stays free of them.

# Removes the setting paths (lists of names) from a settings list, keeping its attributes.
db_settings_drop <- function(x, paths) {
  drop1 <- function(x, p) {
    if (!is.list(x) || !length(p) || is.null(names(x)) || !(p[1] %in% names(x))) return(x)
    if (length(p) == 1L) x[[p[1]]] <- NULL else x[[p[1]]] <- drop1(x[[p[1]]], p[-1])
    x
  }
  for (p in paths) x <- drop1(x, p)
  x
}

lcqc_apply_method <- function(settings, name, session = shiny::getDefaultReactiveDomain(), i18n = NULL, sync = NULL,
                              modules = names(get_module_names()), skip_per_run = TRUE, legacy = TRUE, notify = TRUE,
                              origin = "database") {
  if (!is.null(session) && is.function(session$rootScope)) session <- session$rootScope()
  ud <- if (!is.null(session)) session$userData
  if (is.null(i18n)) i18n <- ud$lcqc_i18n
  if (is.null(sync)) sync <- ud$lcqc_sync
  module_names <- get_module_names()
  # (the version upgrades of lcqc_settings_upgrade(): a file of LCQC 1.0.0 or earlier, plate numbers before 1.2.0)
  config <- lcqc::lcqc_settings_upgrade(settings, legacy = legacy, fill = FALSE)
  if (skip_per_run) config <- db_settings_drop(config, lcqc::LCQC_METHOD_PER_RUN_FIELDS)

  # Only the selected modules the settings hold are loaded
  loaded_modules <- modules_in_file(config, modules)
  if (length(loaded_modules) == 0) {
    if (notify) {
      shinyalert(i18n$t("Error"),
                 i18n$t("The file holds no LCQC settings for the selected modules (it may not be an LCQC method file). Nothing was loaded."),
                 type = "error")
    }
    return(invisible(list(ok = FALSE, loaded = character(0), missing = modules, message = NULL, note = NULL)))
  }

  update_selected_inputs(session, config, loaded_modules, i18n)

  # Update status bar
  if (!is.null(sync)) shiny::isolate(sync$settings$name <- name)

  # The message names the modules loaded (and the selected ones the settings do not hold)
  mod_names <- function(ms) paste(vapply(ms, function(m) as.character(i18n$t(module_names[[m]])), character(1)), collapse = ", ")
  import_message <- paste(i18n$t("Settings imported successfully for:"), mod_names(loaded_modules))
  missing_modules <- setdiff(modules, loaded_modules)
  if (length(missing_modules)) {
    import_message <- paste0(import_message, ". ", i18n$t("Not in the file (left as they were):"), " ", mod_names(missing_modules))
  }
  # (said only when a module whose settings were changed is loaded, and only for the changes in the modules loaded)
  legacy_note <- legacy_method_note(config, loaded_modules, function(x) as.character(i18n$t(x)))
  plates_note <- plate_keys_note(config, loaded_modules, function(x) as.character(i18n$t(x)))
  if (!is.null(plates_note)) legacy_note <- paste(c(legacy_note, plates_note), collapse = " ")
  is_legacy <- !is.null(legacy_note)
  if (is_legacy) import_message <- paste0(import_message, ". ", legacy_note)

  if (notify) {
    if (is_legacy || length(missing_modules)) {
      shinyalert(i18n$t("Success!"), import_message, type = "success")
    } else {
      shinyalert(i18n$t("Success!"), import_message, type = "success",
                 timer = 3000, showConfirmButton = FALSE)
    }
  }
  hook <- if (!is.null(ud)) ud$lcqc_db_method_applied
  if (is.function(hook)) {
    tryCatch(hook(config, name, origin), error = function(e) message("LCQC: after loading a method: ", conditionMessage(e)))
  }
  invisible(list(ok = TRUE, loaded = loaded_modules, missing = missing_modules, message = import_message,
                 note = legacy_note))
}

# The first number in a text such as "1.0 mL/min" or "0,8" (NA when there is none).
db_first_number <- function(x) {
  x <- as.character(unlist(x))[1]
  if (is.na(x)) return(NA_real_)
  m <- regmatches(x, regexpr("[0-9]+([.,][0-9]+)?", x))
  if (!length(m)) return(NA_real_)
  suppressWarnings(as.numeric(sub(",", ".", m, fixed = TRUE)))
}

# The test conditions of a method version into tab 9 (and the flow rate into tab 8).
db_apply_conditions <- function(conditions, session) {
  if (is.character(conditions) && length(conditions) == 1L && !is.na(conditions) && nzchar(conditions)) {
    conditions <- tryCatch(jsonlite::fromJSON(conditions, simplifyVector = FALSE), error = function(e) list())
  }
  if (!is.list(conditions) || !length(conditions)) return(invisible(character(0)))
  names(conditions) <- sub("^tpars_", "", names(conditions))
  done <- character(0)
  for (k in intersect(c("mp", "flow", "temp", "inj", "sp"), names(conditions))) {
    v <- as.character(unlist(conditions[[k]]))[1]
    if (is.na(v)) next
    updateTextAreaInput(session, paste0("rep-tpars_", k), value = v)
    done <- c(done, k)
  }
  fl <- db_first_number(conditions$flow)
  if (!is.na(fl)) updateNumericInput(session, "performance-addmets_flow", value = fl)
  invisible(done)
}

# Loads an approved method version of the database into the app (Products & methods > Load into the app; the
# "Apply" of the column chip calls it through session$userData$lcqc_db_actions$apply_method(version_id)).
db_apply_method_version <- function(version_id, session = shiny::getDefaultReactiveDomain(), notify = TRUE, ...) {
  if (!is.null(session) && is.function(session$rootScope)) session <- session$rootScope()
  tr <- db_tr(session)
  v <- db_call(function(db, id) lcqc::lcqc_db_list(db, "method_version", filters = list(version_id = id),
                                                   include_inactive = TRUE),
               version_id, session = session)
  if (is.null(v) || !nrow(v)) return(invisible(FALSE))
  settings <- tryCatch(jsonlite::fromJSON(v$settings_json[1], simplifyVector = FALSE), error = function(e) NULL)
  if (!is.list(settings)) {
    db_alert(session, tr("Database"), tr("The settings of this method version cannot be read."), "error")
    return(invisible(FALSE))
  }
  nm <- paste0(v$method_name[1] %||% "", " v", v$version_no[1])
  res <- lcqc_apply_method(settings, trimws(nm), session = session, notify = notify, origin = "database")
  if (isTRUE(res$ok)) {
    db_apply_conditions(v$conditions_json[1], session)
    # Phase 3: Apply also arms the version (its named peaks fill the peak-number fields after each integration)
    db_arm_version(version_id, session = session, fill = TRUE, force = TRUE)
  }
  invisible(isTRUE(res$ok))
}

# ---- arming (Phase 3 WP5: design/phase3_certificates_spec.md 6.5, 6.2; build plan contract C6) ------------------------
#
# Apply on the chip (db_apply_method_version) also ARMS the version: its definition (named peaks, specifications,
# certificate choices, steps) is kept in the link. After every integration the peaks are identified
# (lcqc::lcqc_identify_peaks(), as the record step and the batch engine do) and only the peak-number fields
# (lcqc::LCQC_PEAK_NUMBER_FIELDS) are filled, with the values the engine uses for an identification (lcqc_step_args):
# tab 8's dead-time peaks = the void marker, the reference peak of relative retention, the peak lists (every peak) and
# pairs (consecutive peaks plus every pair a specification names); tab 9's peaks, names and concentrations = the named
# peaks found. Tab 9's specification texts (rpr$spec_*, DB_ARM_SPEC_FIELDS) are filled from the version's
# specifications, one limit per tab-9 peak (db_arm_spec_slots()): the named method match leaves them out (decided
# 2026-12-25).
# Mode fields are never touched, so the method match (named = TRUE) stays 1. Each field is tracked: a field the user
# changed since (not blank, not what the arming or the app itself writes) is kept and listed in a notice.
#
# Session contract (session$userData$lcqc_db_link, utils/db_link.R):
#   armed         NULL or list(version_id, uid, label, version_no, method_name, peaks, specs, cert, steps,
#                 unassigned_max_pct, named, n_named, settings, conditions, db_uid)
#   ident         NULL or list(ident, n_named, n_total, missing, ambiguous, n_unassigned)
#   fill_pending  TRUE from a fill until the written values have come back as inputs (or lcqc.arm_fill_timeout seconds,
#                 default 5): Run all steps (utils/db_engine_run.R) waits before it presses the next step
#   arm_filled    input id -> list(value): what the arming wrote; arm_pending list(values, at); arm_notice NULL or
#                 list(kept = input ids, values = the method's values for them)
# session$userData$lcqc_pe_method_windows(det)   data.frame(name, lo, hi, peak) of the armed windows on a detection result
#                                                (the peak editor's warnings, design/peak_editor_spec.md 5.10)
# session$userData$lcqc_db_actions$arm_version(version_id, fill = TRUE)   arms without loading the settings (C1)

# The peak-number fields the arming fills (input id -> the settings path of LCQC_PEAK_NUMBER_FIELDS, a label key and
# the section key of the notice). which_pks of the report settings is derived from peak_indices (no input of its own).
DB_ARM_FIELDS <- list(
  "performance-tplate_t0_peak_index" = list(path = c("perf", "tplate", "t0_peak_index"), label = "Dead Time Peak", section = "Theoretical Plates"),
  "performance-retf_t0_peak_index" = list(path = c("perf", "retf", "t0_peak_index"), label = "Dead Time Peak", section = "Retention Factors"),
  "performance-res_ks_peak_index" = list(path = c("perf", "res", "ks_peak_index"), label = "Dead Time Peak", section = "Resolution"),
  "performance-sepf_ks_peak_index" = list(path = c("perf", "sepf", "ks_peak_index"), label = "Dead Time Peak", section = "Separation Factors"),
  "performance-retf_ref" = list(path = c("perf", "retf", "ref"), label = "Reference Peak (Relative Retention)", section = "Retention Factors"),
  "performance-retf_peaks_manual" = list(path = c("perf", "retf", "peaks_manual"), label = "Retention Factors", section = NULL),
  "performance-res_peaks1_manual" = list(path = c("perf", "res", "peaks1_manual"), label = "Peaks 1", section = "Resolution"),
  "performance-res_peaks2_manual" = list(path = c("perf", "res", "peaks2_manual"), label = "Peaks 2", section = "Resolution"),
  "performance-pv_peaks1_manual" = list(path = c("perf", "pv", "peaks1_manual"), label = "Peaks 1", section = "Peak-to-Valley Ratio"),
  "performance-pv_peaks2_manual" = list(path = c("perf", "pv", "peaks2_manual"), label = "Peaks 2", section = "Peak-to-Valley Ratio"),
  "performance-sepf_peaks1_manual" = list(path = c("perf", "sepf", "peaks1_manual"), label = "Peaks 1", section = "Separation Factors"),
  "performance-sepf_peaks2_manual" = list(path = c("perf", "sepf", "peaks2_manual"), label = "Peaks 2", section = "Separation Factors"),
  "rep-peak_indices" = list(path = c("rpr", "peak_indices"), label = "Enter Peak Indices", section = "Reporting"),
  "rep-pnms" = list(path = c("rpr", "pnms"), label = "Enter Peak Names", section = "Reporting"),
  "rep-pconcs" = list(path = c("rpr", "pcons"), label = "Enter Peak Concentrations", section = "Reporting"))
DB_ARM_T0_FIELDS <- c("performance-tplate_t0_peak_index", "performance-retf_t0_peak_index",
                      "performance-res_ks_peak_index", "performance-sepf_ks_peak_index")
# The metrics whose named pairs go into the peak pairs of each tab-8 step (as lcqc_step_args)
DB_ARM_PAIR_METRICS <- list(res = c("Rs_USP", "Rs_TAN", "Rs_W50_2", "Rs_W0"), pv = "pv", sepf = "alpha")

# A value of a settings list at 'path' ($value / $selected of an input, or a plain value), NULL when absent
db_arm_setting <- function(settings, path) {
  v <- settings
  for (k in path) { if (!is.list(v) || is.null(v[[k]])) return(NULL); v <- v[[k]] }
  if (is.list(v)) v <- v$value %||% v$selected
  if (is.null(v) || !length(v)) NULL else unlist(v)
}

# The definition of a method version, as kept in link$armed (NULL when it cannot be read: no database, schema 1)
db_arm_definition <- function(version_id, session) {
  db <- db_link_db(session)
  if (is.null(db) || !isTRUE(suppressWarnings(as.integer(db$schema %||% NA)) >= 2L)) return(NULL)
  d <- db_call(lcqc::lcqc_db_method_definition, version_id, alert = FALSE, session = session)
  if (is.null(d) || !NROW(d$version)) return(NULL)
  v <- as.list(d$version[1, , drop = FALSE])
  pk <- if (is.data.frame(d$peaks)) d$peaks else NULL
  list(version_id = as.numeric(v$version_id), uid = v$uid, version_no = as.integer(v$version_no),
       method_name = v$method_name %||% "", label = trimws(paste0(v$method_name %||% "", " v", v$version_no)),
       peaks = pk, specs = d$specs, cert = d$cert, steps = d$steps,
       unassigned_max_pct = suppressWarnings(as.numeric(d$cert$unassigned_max_pct %||% NA)),
       named = NROW(pk) > 0, n_named = NROW(pk), settings = d$settings, conditions = d$conditions, db_uid = db$uid)
}

# Arms a method version (contract C6): its definition goes into link$armed; the peak editor gets its windows; the
# fields are filled now when an integration result exists (force: also over fields changed by hand - Apply loads the
# version's settings anyway). Returns TRUE when armed.
db_arm_version <- function(version_id, session = shiny::getDefaultReactiveDomain(), fill = TRUE, force = FALSE) {
  if (!is.null(session) && is.function(session$rootScope)) session <- session$rootScope()
  link <- db_link_init(session)
  a <- db_arm_definition(version_id, session)
  if (is.null(a)) return(invisible(FALSE))
  link$armed <- a
  link$arm_notice <- NULL
  session$userData$lcqc_pe_method_windows <- function(det) db_arm_windows(shiny::isolate(link$armed), det)
  if (isTRUE(fill)) db_arm_fill(session, force = force)
  invisible(TRUE)
}

# Nothing armed any more (the link's x, another database)
db_arm_clear <- function(session) {
  link <- db_link_init(session)
  link$armed <- NULL
  link$ident <- NULL
  link$arm_notice <- NULL
  link$arm_pending <- NULL
  link$fill_pending <- FALSE
  session$userData$lcqc_pe_method_windows <- NULL
  invisible(TRUE)
}

# The peaks of the analysis now, as the record step reads them (the bundle's rule: the integration, else the detection;
# excluded peaks left out): list(peaks, pe (the detection's Peak_Extents), excluded); NULL without a detection
db_arm_live <- function(sync, det = NULL, integ = NULL) {
  if (is.null(det)) det <- shiny::isolate(sync$peak_detection$outputs)
  if (is.null(integ) && !is.null(sync)) integ <- shiny::isolate(sync$integration$outputs)
  pe <- if (is.list(det) && is.list(det$results)) det$results$Peak_Extents else NULL
  if (!is.data.frame(pe) || !nrow(pe)) return(NULL)
  excl <- if (!is.null(sync)) suppressWarnings(as.integer(shiny::isolate(sync$peak_detection$excluded_peaks))) else integer(0)
  excl <- excl[!is.na(excl)]
  b <- tryCatch(lcqc::lcqc_results_bundle_legacy(list(sync = list(
    peak_detection = list(outputs = det, excluded_peaks = excl), integration = list(outputs = integ)))),
    error = function(e) NULL)
  pk <- if (is.list(b) && is.data.frame(b$peaks)) b$peaks else NULL
  if (is.null(pk)) return(NULL)
  list(peaks = pk, pe = pe, excluded = excl)
}

# The identification of the armed peaks on a peak table, and the chip's summary of it (contract C6 link$ident)
db_arm_ident <- function(armed, peaks) {
  if (is.null(armed) || !isTRUE(armed$named) || !is.data.frame(peaks)) return(NULL)
  thr <- armed$unassigned_max_pct
  id <- tryCatch(lcqc::lcqc_identify_peaks(peaks, armed$peaks, unassigned_max_pct = if (is.null(thr) || is.na(thr)) 0.5 else thr),
                 error = function(e) NULL)
  if (!is.data.frame(id)) return(NULL)
  found <- !is.na(id$peak_no)
  fl <- as.character(id$flag)
  un <- attr(id, "unassigned")
  list(ident = id, n_named = sum(found), n_total = nrow(id),
       missing = as.character(id$name[!found & !fl %in% c("ambiguous", "optional_absent")]),
       ambiguous = as.character(id$name[fl %in% "ambiguous"]),
       n_unassigned = if (is.data.frame(un)) nrow(un) else 0L)
}

# The values the arming writes (input id -> value) for an identification on the detection 'pe' (excluded peaks left
# out), as lcqc_step_args() overrides the peak-number fields for an identification. 'lang': the report's peak names.
db_arm_values <- function(armed, ident, pe, excluded = integer(0), lang = "en") {
  out <- list()
  if (!is.data.frame(ident) || !nrow(ident) || !is.data.frame(pe) || !nrow(pe)) return(out)
  ids <- if ("peak" %in% names(pe)) as.integer(pe$peak) else seq_len(nrow(pe))
  kept <- ids[!ids %in% excluded]
  role_no <- function(role) {
    r <- ident[!is.na(ident$role) & ident$role == role, , drop = FALSE]
    if (!nrow(r)) NULL else as.integer(r$peak_no[1])
  }
  # the dead-time peak of every step: the void marker's position in the peak table (a missing marker: left alone, the
  # step is refused as the engine refuses it)
  v <- role_no("void")
  if (!is.null(v) && !is.na(v) && !is.na(match(v, ids))) for (id in DB_ARM_T0_FIELDS) out[[id]] <- match(v, ids)
  # the reference peak of relative retention (none when the named reference was not found)
  r <- role_no("reference")
  if (!is.null(r)) out[["performance-retf_ref"]] <- if (!is.na(r) && r %in% kept) as.character(r) else "none"
  # the peak lists: every peak; the pairs: consecutive peaks plus the pairs the specifications name
  out[["performance-retf_peaks_manual"]] <- paste(kept, collapse = ",")
  ctx <- list(ident = ident, specs = armed$specs)
  for (m in names(DB_ARM_PAIR_METRICS)) {
    pr <- tryCatch(lcqc:::.lcqc_engine_pairs(kept, ctx, DB_ARM_PAIR_METRICS[[m]]), error = function(e) NULL)
    if (is.null(pr)) next
    out[[paste0("performance-", m, "_peaks1_manual")]] <- paste(pr$p1, collapse = ",")
    out[[paste0("performance-", m, "_peaks2_manual")]] <- paste(pr$p2, collapse = ",")
  }
  # tab 9: the named peaks found, in peak order, with their names (in the report's language) and concentrations
  f <- ident[!is.na(ident$peak_no) & ident$peak_no %in% kept, , drop = FALSE]
  f <- f[order(f$peak_no), , drop = FALSE]
  if (nrow(f)) {
    mp <- armed$peaks[match(f$peak_id, armed$peaks$peak_id), , drop = FALSE]
    nm <- as.character(f$name)
    alt <- paste0("name_", lang)
    if (lang %in% c("ru", "tr") && alt %in% names(mp)) {
      a <- as.character(mp[[alt]])
      use <- !is.na(a) & nzchar(trimws(a))
      nm[use] <- a[use]
    }
    out[["rep-peak_indices"]] <- paste(f$peak_no, collapse = ",")
    out[["rep-pnms"]] <- paste(nm, collapse = "; ")
    if ("conc_text" %in% names(mp)) {
      cc <- vapply(mp$conc_text, db_first_number, numeric(1))
      if (any(!is.na(cc))) {
        out[["rep-pconcs"]] <- paste(ifelse(is.na(cc), "", format(cc, trim = TRUE, drop0trailing = TRUE)), collapse = ",")
      }
    }
  }
  out
}

# Is 'cur' a value the app writes in this field by itself (so not a change by hand): blank, the value of a fresh
# session, what tab 8 fills in after a detection (every kept peak; consecutive pairs; "all"), or the armed version's
# own setting (Apply loaded it)?
db_arm_auto <- function(id, cur, armed, kept = integer(0)) {
  if (.db_blank(cur)) return(TRUE)
  f <- db_arm_field(id)
  own <- if (!is.null(f)) db_arm_setting(armed$settings, f$path)
  if (!is.null(own) && .db_same(cur, own)) return(TRUE)
  if (id %in% DB_ARM_T0_FIELDS) return(.db_same(cur, 1))
  if (identical(id, "performance-retf_ref")) return(.db_same(cur, "none"))
  if (!grepl("_manual$", id)) return(FALSE)
  norm <- function(x) gsub("\\s+", "", paste(as.character(unlist(x)), collapse = ","))
  if (identical(tolower(norm(cur)), "all")) return(TRUE)
  def <- if (grepl("retf_peaks", id)) paste(kept, collapse = ",")
         else if (grepl("peaks1", id)) { if (length(kept) >= 2) paste(kept[-length(kept)], collapse = ",") else "" }
         else { if (length(kept) >= 2) paste(kept[-1], collapse = ",") else "" }
  identical(norm(cur), def)
}

# Writes one field (the reference peak through tab 8, which keeps the peak wanted until its choices are drawn)
db_arm_write <- function(session, id, value) {
  if (identical(id, "performance-retf_ref") && is.function(session$userData$perf_set_retf_ref)) {
    session$userData$perf_set_retf_ref(as.character(value))
    return(invisible(NULL))
  }
  db_link_update(session, id, value)
}

# The fill after an integration (or at Apply: force). Identifies the peaks (link$ident) and writes the fields; after an
# Apply in the peak editor (session$userData$lcqc_pe_renumber set: tab 8 and tab 9 carried the fields over to the new
# peak numbers) nothing is written - the renumber wins - and the fields' new values are tracked as the arming's.
# Tab 9's specification texts are filled with the same tracking, one limit per tab-9 peak (db_arm_spec_slots()), so
# they too wait for an identification. Returns invisible list(written, kept, renumbered).
db_arm_fill <- function(session, force = FALSE) {
  link <- db_link_init(session)
  ud <- session$userData
  armed <- shiny::isolate(link$armed)
  none <- list(written = character(0), kept = character(0), renumbered = FALSE)
  if (is.null(armed)) return(invisible(none))
  lang <- if (exists("db_lang", mode = "function")) db_lang(session) else "en"
  sync <- ud$lcqc_sync
  live <- if (!is.null(sync) && isTRUE(shiny::isolate(sync$integration$completed))) db_arm_live(sync) else NULL
  idn <- if (!is.null(live)) db_arm_ident(armed, live$peaks)
  link$ident <- idn
  if (is.null(idn)) return(invisible(none))
  spec <- db_arm_spec_values(session, armed, lang, idn$ident, live$pe, live$excluded)
  db_arm_spec_stash(session, armed, spec$stash)
  vals <- c(db_arm_values(armed, idn$ident, live$pe, live$excluded, lang), spec$write)
  filled <- shiny::isolate(link$arm_filled) %||% list()
  rn <- ud$lcqc_pe_renumber
  if (!isTRUE(force) && is.list(rn) && !is.null(rn$map)) {
    for (id in names(filled)) {
      cur <- db_link_get(session, id)
      if (!is.null(cur)) filled[[id]] <- list(value = cur)
    }
    link$arm_filled <- filled
    return(invisible(list(written = character(0), kept = character(0), renumbered = TRUE)))
  }
  kept_ids <- integer(0)
  if (!is.null(live)) {
    ids <- if ("peak" %in% names(live$pe)) as.integer(live$pe$peak) else seq_len(nrow(live$pe))
    kept_ids <- ids[!ids %in% live$excluded]
  }
  written <- list()
  kept <- list()
  for (id in names(vals)) {
    newv <- vals[[id]]
    cur <- db_link_get(session, id)
    trk <- filled[[id]]
    if (!is.null(cur) && .db_same(cur, newv)) {
      filled[[id]] <- list(value = newv)
    } else if (isTRUE(force) || is.null(cur) || (!is.null(trk) && .db_same(cur, trk$value)) ||
               db_arm_auto(id, cur, armed, kept_ids)) {
      db_arm_write(session, id, newv)
      filled[[id]] <- list(value = newv)
      written[[id]] <- newv
    } else {
      kept[[id]] <- newv
    }
  }
  link$arm_filled <- filled
  link$arm_notice <- if (length(kept)) list(kept = names(kept), values = kept) else NULL
  if (length(written)) {
    link$arm_pending <- list(values = written, at = Sys.time())
    link$fill_pending <- TRUE
  }
  invisible(list(written = names(written), kept = names(kept), renumbered = FALSE))
}

# 'Use method values' on the chip's notice: the kept fields get the method's values
db_arm_use_values <- function(session) {
  link <- db_link_init(session)
  nt <- shiny::isolate(link$arm_notice)
  if (is.null(nt)) return(invisible(FALSE))
  filled <- shiny::isolate(link$arm_filled) %||% list()
  for (id in names(nt$values)) {
    db_arm_write(session, id, nt$values[[id]])
    filled[[id]] <- list(value = nt$values[[id]])
  }
  link$arm_filled <- filled
  link$arm_notice <- NULL
  link$arm_pending <- list(values = nt$values, at = Sys.time())
  link$fill_pending <- TRUE
  invisible(TRUE)
}

# The windows of the armed peaks on a detection result (the peak editor's warnings): data.frame(name, lo, hi, peak), a
# window with 'peak' claims that peak. Relative-retention windows are placed by their anchor's peak on this result.
db_arm_windows <- function(armed, det) {
  if (is.null(armed) || !isTRUE(armed$named)) return(NULL)
  live <- db_arm_live(NULL, det = det)
  if (is.null(live)) return(NULL)
  idn <- db_arm_ident(armed, live$peaks)
  if (is.null(idn)) return(NULL)
  mp <- armed$peaks
  id <- idn$ident
  lo <- suppressWarnings(as.numeric(mp$lo))
  hi <- suppressWarnings(as.numeric(mp$hi))
  rrt <- !is.na(mp$id_by) & mp$id_by == "rrt"
  for (i in which(rrt)) {
    a <- id$peak_no[match(mp$anchor_id[i], id$peak_id)]
    art <- if (length(a) && !is.na(a)) live$peaks$rt[match(a, live$peaks$peak_no)] else NA_real_
    lo[i] <- lo[i] * art
    hi[i] <- hi[i] * art
  }
  data.frame(name = as.character(mp$name), lo = lo, hi = hi,
             peak = as.integer(id$peak_no[match(mp$peak_id, id$peak_id)]), stringsAsFactors = FALSE)
}

# Root level (called by db_link_server): the fill after every integration (high priority: before Run all steps looks at
# the finished step, so that it waits for the fields) and the end of fill_pending once the written values came back.
db_arm_server <- function(input, session, sync) {
  link <- db_link_init(session)
  shiny::observeEvent(sync$integration$completed, {
    if (!isTRUE(sync$integration$completed) || is.null(shiny::isolate(link$armed))) return()
    if (lcqc_restoring(session)) return()  # an analysis being opened brings its own fields
    db_arm_fill(session)
  }, ignoreInit = TRUE, priority = 50)
  shiny::observe({
    p <- link$arm_pending
    if (is.null(p)) return()
    back <- vapply(names(p$values), function(id) .db_same(input[[id]], p$values[[id]]), logical(1))
    late <- difftime(Sys.time(), p$at, units = "secs") > getOption("lcqc.arm_fill_timeout", 5)
    if (all(back) || isTRUE(late)) {
      link$arm_pending <- NULL
      link$fill_pending <- FALSE
    } else shiny::invalidateLater(250)
  })
  invisible(NULL)
}

# ---- tab 9: specification texts and the certificate preview -------------------------------------------------------------

# The tab-9 report metric of a specification metric (only per-peak metrics print in the report's table)
DB_ARM_REPORT_METRICS <- c(N_USP = "USP", N_TAN = "TAN", N_AH = "AH", N_S5 = "S5", N_EMG = "EMG", As = "As", Tf = "Tf",
                           SN = "SN", Nm_USP = "NM", r = "RRT", k = "K", Rs_USP = "RS",
                           N_MOM = "MOM", Nc_USP = "NC_USP", Nc_MOM = "NC_MOM")

# The specification texts of the armed version for the tab-9 metrics: list(metric -> text), e.g. USP = ">= 12 000
# (naphthalene)". Several peaks with the same limit give one text; different limits are listed by peak.
db_arm_spec_texts <- function(armed, lang = "en") {
  sp <- armed$specs
  if (!is.data.frame(sp) || !nrow(sp)) return(list())
  sp <- sp[sp$metric %in% names(DB_ARM_REPORT_METRICS) & !(sp$severity %in% "off"), , drop = FALSE]
  out <- list()
  for (m in unique(sp$metric)) {
    rows <- sp[sp$metric == m, , drop = FALSE]
    txt <- vapply(seq_len(nrow(rows)), function(i) {
      tryCatch(as.character(lcqc::lcqc_spec_format(rows[i, , drop = FALSE], lang = lang))[1], error = function(e) NA_character_)
    }, character(1))
    ok <- !is.na(txt) & nzchar(txt)
    if (!any(ok)) next
    rows <- rows[ok, , drop = FALSE]
    txt <- txt[ok]
    nm <- as.character(rows$peak_name)
    out[[DB_ARM_REPORT_METRICS[[m]]]] <- if (length(unique(txt)) == 1L) {
      paste0(txt[1], if (any(!is.na(nm))) paste0(" (", paste(stats::na.omit(nm), collapse = ", "), ")"))
    } else paste(paste0(ifelse(is.na(nm), "", paste0(nm, ": ")), txt), collapse = "; ")
  }
  out
}

# May the tab-9 specification fields be written from the version? Only when the method match of a version with named
# peaks leaves them out: they are part of the settings hash (LCQC_SETTINGS_HASH_EXCLUDE does not list rpr spec_*), so
# without that, writing them would change the method match to 0 (spec 6.5, F1). lcqc 1.4.0 leaves them out of the
# named comparison (.lcqc_settings_hash_core(), decided 2026-12-25); the check stays so that an older package never
# turns a match into a deviation. A version without named peaks compares them (as LCQC 1.3.0): never filled.
db_arm_spec_fill_safe <- function() {
  a <- list(rpr = list(spec_USP = ""))
  b <- list(rpr = list(spec_USP = ">= 1"))
  isTRUE(tryCatch(lcqc::lcqc_method_match(a, b, named = TRUE) == 1L, error = function(e) FALSE))
}

# The tab-9 specification fields the arming fills (input id -> settings path, the metric and the notice's label);
# DB_ARM_SPEC_LABELS: the metric as tab 9 names it.
DB_ARM_SPEC_LABELS <- c(USP = "USP", TAN = "TAN", AH = "AH", S5 = "S5", EMG = "EMG", As = "As", Tf = "Tf", SN = "S/N",
                        NM = "N/m", RRT = "RRT", K = "k", RS = "Rs", MOM = "MOM", NC_USP = "Nc (USP)", NC_MOM = "Nc (MOM)")
DB_ARM_SPEC_FIELDS <- stats::setNames(
  lapply(names(DB_ARM_SPEC_LABELS), function(m) list(path = c("rpr", paste0("spec_", m)), metric = m,
                                                     label = "Specification", section = "Reporting")),
  paste0("rep-spec_", names(DB_ARM_SPEC_LABELS)))

# A field of the arming (a peak-number field or a specification field), NULL for another id
db_arm_field <- function(id) DB_ARM_FIELDS[[id]] %||% DB_ARM_SPEC_FIELDS[[id]]

# The notice's name of a field: "Peaks 1 (Resolution)", "Specification USP (Reporting)" ('tr' translates)
db_arm_field_label <- function(id, tr = identity) {
  f <- db_arm_field(id)
  if (is.null(f)) return(id)
  lbl <- tr(f$label)
  if (!is.null(f$metric)) lbl <- paste(lbl, DB_ARM_SPEC_LABELS[[f$metric]])
  paste0(lbl, if (!is.null(f$section)) paste0(" (", tr(f$section), ")"))
}

# The specification texts the arming writes into tab 9's fields: list(metric -> text) with one limit per tab-9 peak
# (the named peaks found, in peak order, as db_arm_values() writes rep-peak_indices), separated by "; ", "-" for a peak
# without a limit (so that .rpt_split_spec() of R/report_pdf.R reads exactly one slot per peak; an empty last slot
# would be dropped), or one text when every peak has the same limit. Only limits tab 9 can read and judge
# (.rpt_spec(): >, >=, <, <= or a range; an information specification without limits gives none). A pair
# specification (Rs) sits on its second peak: tab 9's Rs of a peak is its resolution to the peak before it. Empty
# without an identification (the texts depend on which named peaks were found). db_arm_spec_texts() is the listing
# shown above the fields.
db_arm_spec_slots <- function(armed, ident, pe, excluded = integer(0), lang = "en") {
  sp <- armed$specs
  if (!is.data.frame(sp) || !nrow(sp) || !is.data.frame(ident) || !nrow(ident) || !is.data.frame(pe) || !nrow(pe)) {
    return(list())
  }
  ids <- if ("peak" %in% names(pe)) as.integer(pe$peak) else seq_len(nrow(pe))
  kept <- ids[!ids %in% excluded]
  f <- ident[!is.na(ident$peak_no) & ident$peak_no %in% kept, , drop = FALSE]
  f <- f[order(f$peak_no), , drop = FALSE]
  if (!nrow(f)) return(list())
  sp <- sp[sp$metric %in% names(DB_ARM_REPORT_METRICS) & !(sp$severity %in% "off") & sp$scope %in% c("peak", "pair"), ,
           drop = FALSE]
  out <- list()
  for (m in unique(sp$metric)) {
    rows <- sp[sp$metric == m, , drop = FALSE]
    key <- DB_ARM_REPORT_METRICS[[m]]
    at <- ifelse(rows$scope == "pair", rows$peak2_id, rows$peak_id)
    slot <- vapply(f$peak_id, function(pid) {
      i <- which(!is.na(at) & at == pid)
      if (!length(i)) return("-")
      i <- i[order(rows$severity[i] != "release")][1]          #(a release specification before an information one)
      txt <- tryCatch(as.character(lcqc::lcqc_spec_format(rows[i, , drop = FALSE], lang = lang))[1],
                      error = function(e) NA_character_)
      if (is.na(txt) || !nzchar(txt)) return("-")
      ty <- tryCatch(lcqc:::.rpt_spec(txt, lang, key %in% lcqc:::.rpt_int_mets)$type, error = function(e) "text")
      if (ty %in% c("gt", "ge", "lt", "le", "range")) txt else "-"
    }, character(1))
    if (all(slot == "-")) next
    out[[key]] <- if (length(unique(slot)) == 1L) slot[1] else paste(slot, collapse = "; ")
  }
  out
}

# The specification texts the arming fills (a version with named peaks, when db_arm_spec_fill_safe(), after an
# identification: db_arm_spec_slots()): list(write = input id -> text for the metrics ticked in tab 9 (or not known),
# stash = metric -> text for the unticked ones: an unticked metric's field is blank and disabled, so its text goes to
# tab 9's stash, which fills the field when the metric is ticked).
db_arm_spec_values <- function(session, armed, lang = "en", ident = NULL, pe = NULL, excluded = integer(0)) {
  out <- list(write = list(), stash = list())
  if (is.null(armed) || !isTRUE(armed$named) || !isTRUE(db_arm_spec_fill_safe())) return(out)
  tx <- db_arm_spec_slots(armed, ident, pe, excluded, lang)
  for (m in names(tx)) {
    on <- suppressWarnings(as.logical(unlist(db_link_get(session, paste0("rep-metric_", m))))[1])
    if (isFALSE(on)) out$stash[[m]] <- tx[[m]] else out$write[[paste0("rep-spec_", m)]] <- tx[[m]]
  }
  out
}

# The texts of unticked metrics into tab 9's stash (session$userData$rpr_set_spec_stash), once per version and text
# (so that a text stashed by the user is not overwritten at every integration)
db_arm_spec_stash <- function(session, armed, stash) {
  ud <- session$userData
  if (!length(stash) || !is.function(ud$rpr_set_spec_stash)) return(invisible(FALSE))
  key <- list(version_id = armed$version_id, uid = armed$uid, stash = stash)
  if (identical(ud$lcqc_arm_spec_stashed, key)) return(invisible(FALSE))
  ud$lcqc_arm_spec_stashed <- key
  ud$rpr_set_spec_stash(stash)
  invisible(TRUE)
}

# The method version of the linked column for the certificate preview: the armed one, else the product's approved one
# (an arming from an analysis file's own method, whose version is not in this database, has no version id: the
# product's approved version is used, as the Save dialog does)
db_arm_preview_version <- function(link) {
  a <- link$armed
  vid <- if (!is.null(a)) suppressWarnings(as.numeric(a$version_id %||% NA)) else NA_real_
  if (length(vid) == 1L && !is.na(vid)) return(a$version_id)
  link$method$version_id
}

# Can tab 9 offer 'Preview certificate'? A linked column, its version with named peaks and specifications, and an
# approved certificate template for it. (Reactive on the link and the database revision.)
db_arm_preview_ok <- function(session) {
  ud <- session$userData
  link <- ud$lcqc_db_link
  if (!shiny::is.reactivevalues(link) || !is.function(ud$lcqc_db)) return(FALSE)
  db <- ud$lcqc_db()
  cid <- link$column_id
  vid <- db_arm_preview_version(link)
  if (is.function(ud$lcqc_db_rev)) ud$lcqc_db_rev()
  if (is.null(db) || is.null(cid) || is.null(vid) || !isTRUE(suppressWarnings(as.integer(db$schema %||% NA)) >= 2L)) return(FALSE)
  isTRUE(tryCatch(lcqc::lcqc_db_read(db, function(con) {
    n <- DBI::dbGetQuery(con, "SELECT (SELECT COUNT(*) FROM method_peak WHERE version_id = ?) AS np,
                                      (SELECT COUNT(*) FROM method_spec WHERE version_id = ?) AS ns",
                         params = list(vid, vid))
    n$np[1] > 0 && n$ns[1] > 0 && !is.null(lcqc:::.lcqc_cert_template_for_con(con, cid, vid))
  }), error = function(e) FALSE))
}

# 'Preview certificate' (tab 9): the analysis as the Save dialog would write it, to a temporary .lcqc file, then its
# certificate payload (lcqc_cert_payload_file) drawn as a watermarked, un-numbered PDF (lcqc_db_certificate_preview).
# Returns the PDF path, or NULL (the refusal or error is shown as the database's messages are).
db_arm_cert_preview <- function(session, lang = NULL, file = NULL) {
  if (!is.null(session) && is.function(session$rootScope)) session <- session$rootScope()
  ud <- session$userData
  link <- db_link_init(session)
  cid <- shiny::isolate(link$column_id)
  vid <- shiny::isolate(db_arm_preview_version(link))
  snap_fun <- ud$lcqc_db_snapshot_fun
  if (is.null(cid) || is.null(vid) || !is.function(snap_fun)) return(invisible(NULL))
  tmp <- tempfile(fileext = ".lcqc")
  on.exit(unlink(tmp), add = TRUE)
  ok <- tryCatch({ lcqc_analysis_write(snap_fun(), tmp); TRUE }, error = function(e) { db_handle_condition(e, session); FALSE })
  if (!ok) return(invisible(NULL))
  bp <- db_first_number(db_link_get(session, "rep-tpars_bp"))
  db_call(function(db) {
    p <- lcqc::lcqc_cert_payload_file(db, tmp, cid, run_values = list(bp = bp), method_version = vid)
    lcqc::lcqc_db_certificate_preview(db, payload = p, lang = lang, file = file, as = "pdf")
  }, session = session)
}
