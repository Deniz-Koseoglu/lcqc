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
#     database, then its test conditions (conditions_json: tab 9 mp, flow, temp, inj, sp; tab 8 flow rate). This is
#     session$userData$lcqc_db_actions$apply_method.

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
  if (isTRUE(res$ok)) db_apply_conditions(v$conditions_json[1], session)
  invisible(isTRUE(res$ok))
}
