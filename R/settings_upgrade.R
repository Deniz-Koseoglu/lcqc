#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#METHOD SETTINGS: UPGRADE AND DEFAULTS (design/phase3_certificates_spec.md 3.1, WP2; decisions in
#design/phase3_engine_inventory.md 15.5). The upgrades the app applied to a loaded method file (settings_server.R:
#legacy_method_fix(), plate_keys_fix(), setting_or_default(), coerce_num(), rej_box_value()) live here, so that the app
#and the headless engine read a method file the same way. The app calls these functions (its own names are thin
#wrappers); the engine also fills what a file does not hold from the default settings, as a fresh app session does.
#Pure functions: no Shiny, no database.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#The app's default settings (inst/shiny-app/config/default_settings.json, read as the app reads it: jsonlite lists,
#no simplification); NULL when the file cannot be read. The app's app_default_settings() calls this, and Target-mode
#detection takes its settings from it (inventory 15.3 R2), so app and engine use the same file.
.lcqc_default_settings <- function() {
  f <- system.file("shiny-app", "config", "default_settings.json", package = "lcqc")
  if (!nzchar(f)) return(NULL)
  tryCatch(jsonlite::read_json(f), error = function(e) NULL)
}

#A value of a nested list by its path (a character vector of names); NULL when any level is missing.
.lcqc_path_get <- function(x, path) {
  for (p in path) {
    if (!is.list(x) || is.null(names(x)) || !(p %in% names(x))) return(NULL)
    x <- x[[p]]
  }
  x
}

#Set a value of a nested list by its path, creating the levels that are missing. 'value' may be NULL (kept as a NULL
#element, as jsonlite reads a JSON null).
.lcqc_path_set <- function(x, path, value) {
  if (!is.list(x)) x <- list()
  if (length(path) == 1L) {
    x[path] <- list(value)
    return(x)
  }
  sub <- if (!is.null(names(x)) && path[1] %in% names(x)) x[[path[1]]] else NULL
  x[path[1]] <- list(.lcqc_path_set(if (is.list(sub)) sub else list(), path[-1], value))
  x
}

#A saved value as a number (the app's coerce_num()). Method files saved before the Critical Width fields became
#number boxes may hold text such as "auto": anything that is not a number gives NA (an empty box). NULL gives NA.
.lcqc_coerce_num <- function(x) {
  if (is.null(x) || (length(x) == 1 && is.na(x))) return(NA_real_)
  if (is.numeric(x)) return(as.numeric(x))
  suppressWarnings(as.numeric(x))
}

#Saved value of a peak filter box of Peak Detection (Signal/Noise 'sn', Minimum Height 'ht', Peak Width 'wd', Peak Area
#= 'pa'; config$pdet$rej$<key>), the app's rej_box_value(). A blank box is saved as null (or "NA" / {} by some versions)
#and means 'not filtered', like the 'auto' Peak Width older versions saved: all give NA. A number is kept; older files
#may hold it directly instead of in 'value'. A file without the entry gives NULL (the box is left as it is).
.lcqc_rej_box_value <- function(config, key) {
  if (!key %in% names(config$pdet$rej)) return(NULL)
  x <- config$pdet$rej[[key]]
  if (is.list(x)) x <- x$value
  v <- suppressWarnings(as.numeric(unlist(x)))
  if (length(v) == 1 && is.finite(v)) v else NA_real_
}

#A setting of a loaded file ('path': the names leading to it, e.g. c("rpr", "metric_USP")), or its default when the
#file does not hold it (the app's setting_or_default()). Used for settings that files saved before they existed cannot
#hold: such a file is loaded with the default, as a new session starts. A value the file holds is kept.
.lcqc_setting_or_default <- function(config, path, defaults = .lcqc_default_settings()) {
  get <- function(x) tryCatch(x[[path]], error = function(e) NULL)
  v <- if (is.list(config)) get(config) else NULL
  if (is.null(v) && is.list(defaults)) v <- get(defaults)
  v
}

#Method files saved before LCQC 1.0.1 carry no version and no 'fast_chrom_auto' entry in their Peak Detection block.
#In those versions the FastChrom switch had no effect, and signal smoothing 'None' was not passed on to peak detection,
#which then smoothed with its own defaults (Triangular, points and passes estimated automatically from 7 points and 1
#pass). Such a file is loaded as it worked then: FastChrom off, and 'None' as those defaults. Returns the config, with
#the attribute 'legacy' TRUE when it is such a file, and 'legacy_changed' naming the modules whose settings were changed
#('pdet' only when the file had FastChrom on). (The app's legacy_method_fix().) 'version_missing': whether the LCQC
#version that saved the file is unknown (default: the file holds none).
.lcqc_legacy_method_fix <- function(config, version_missing = is.null(config$lcqc_version)) {
  legacy <- is.list(config) && isTRUE(version_missing) && is.list(config$pdet) &&
    !"fast_chrom_auto" %in% names(config$pdet)
  if (!legacy) return(config)
  fc <- config$pdet$enable_fast_chrom
  changed <- if (isFALSE(as.logical(unlist(if (is.list(fc)) fc$value else fc))[1])) character(0) else "pdet"
  config$pdet$enable_fast_chrom <- list(value = FALSE)
  if (is.list(config$smooth) && identical(config$smooth$signal_method, "None")) {
    config$smooth$signal_method <- "tri"
    config$smooth$deriv_method <- "tri"
    config$smooth$autosmooth <- TRUE
    config$smooth$start_smooth <- list(pts = 7, passes = 1)
    changed <- c(changed, "smooth")
  }
  attr(config, "legacy") <- TRUE
  attr(config, "legacy_changed") <- changed  # the modules whose settings were changed
  config
}

#Plate numbers in method files saved before LCQC 1.2.0 (and files without a version): there 'USP' was the
#tangent-width plate number, which is now 'TAN', and 'EP' the half-height plate number, which is now 'USP' (the
#harmonized USP <621> / Ph. Eur. 2.2.46 / JP definition). Such a file is loaded as it worked then: in the Theoretical
#Plates methods and in the metrics of the report, 'USP' becomes 'TAN' and 'EP' becomes 'USP' (with their
#specifications). Returns the config with the attribute 'plates_changed' naming the modules changed ('perf', 'rpr'), if
#any. (The app's plate_keys_fix().) 'version': the LCQC version that saved the file (default: the one it holds).
.lcqc_plate_keys_fix <- function(config, version = config$lcqc_version) {
  if (!is.list(config)) return(config)
  current <- tryCatch(isTRUE(numeric_version(as.character(unlist(version))[1]) >= "1.2.0"), error = function(e) FALSE)
  if (current) return(config)
  changed <- character(0)
  m <- unlist(config$perf$tplate$method$selected)
  if (length(m) && any(m %in% c("USP", "EP"))) {
    m <- unique(ifelse(m == "USP", "TAN", ifelse(m == "EP", "USP", m)))
    config$perf$tplate$method$selected <- as.list(m)
    changed <- c(changed, "perf")
  }
  r <- config$rpr
  if (is.list(r) && any(c("metric_USP", "metric_EP", "spec_USP", "spec_EP") %in% names(r))) {
    old <- r[c("metric_USP", "spec_USP", "metric_EP", "spec_EP")]
    r[c("metric_USP", "spec_USP", "metric_EP", "spec_EP")] <- list(NULL)
    r$metric_TAN <- old$metric_USP %||% FALSE
    r$spec_TAN <- old$spec_USP %||% ""
    r$metric_USP <- old$metric_EP %||% FALSE
    r$spec_USP <- old$spec_EP %||% ""
    config$rpr <- r
    if (isTRUE(as.logical(unlist(old$metric_USP))[1]) || isTRUE(as.logical(unlist(old$metric_EP))[1])) changed <- c(changed, "rpr")
  }
  attr(config, "plates_changed") <- changed
  config
}

#The modules of the settings (in the order of the app's module list)
.lcqc_settings_modules <- c("dimp", "bline", "smooth", "pdet", "integ", "dconv", "psym", "perf", "rpr")

#Number boxes that the app loads through coerce_num() whenever their module is in the file (settings_server.R,
#update_<module>_inputs()): a missing or text value gives an empty box (NA), not the box's earlier value.
.lcqc_upgrade_num_paths <- list(
  c("pdet", "fast_chrom_critical_width", "value"), c("integ", "crit_w", "value"), c("dconv", "crit_w_d", "value"),
  c("psym", "crit_w_s", "value"), c("perf", "res", "ks_manual", "value"), c("perf", "res", "crit_w_res", "value"),
  c("perf", "retf", "t0_manual", "value"), c("perf", "retf", "crit_w_retf", "value"),
  c("perf", "sepf", "ks_manual", "value"), c("perf", "sepf", "crit_w_sepf", "value"),
  c("perf", "tplate", "crit_w_tplate", "value"), c("perf", "tplate", "t0_manual", "value")
)
#Number boxes loaded through coerce_num(setting_or_default()): a value missing from the file is the default.
.lcqc_upgrade_num_default_paths <- list(
  c("pdet", "sn_win", "value"), c("perf", "pv", "crit_w_pv", "value")
)

#Fill what 'x' does not hold (missing names, or NULL values: the app leaves such an input as it was, which in a fresh
#session is its default) from 'd', recursively through named lists. Unnamed lists (choices such as
#selected = ["As", "Tf"]) are values, not levels.
.lcqc_settings_fill <- function(x, d) {
  named <- function(v) is.list(v) && length(v) && !is.null(names(v)) && all(nzchar(names(v)))
  if (!named(d)) return(if (is.null(x)) d else x)
  if (is.null(x)) return(d)
  if (!named(x)) return(x)
  for (k in names(d)) {
    if (!k %in% names(x) || is.null(x[[k]])) {
      x[k] <- list(d[[k]])
    } else if (named(d[[k]]) && named(x[[k]])) {
      x[[k]] <- .lcqc_settings_fill(x[[k]], d[[k]])
    }
  }
  x
}

#' @title Upgrade method settings to the current LCQC
#'
#' @description Reads a set of LCQC method settings (a method file, the \code{settings_json} of a method version, or
#' the \code{content$settings} of an analysis) the way the app loads it into a new session: the upgrades of earlier
#' LCQC versions are applied and, with \code{fill = TRUE}, every setting the file does not hold takes its default.
#' The app (Save/load dialog, \emph{Load into the app}, the column chip) and the headless engine
#' (\code{\link{lcqc_step_args}}) both call it, so they read a file the same way.
#'
#' @param settings A \code{list}: the settings as \code{jsonlite::read_json()} (or \code{fromJSON(simplifyVector =
#' FALSE)}) reads the JSON written by the app's \code{get_current_settings()}.
#' @param legacy \code{TRUE} (method files and database versions): a file of LCQC 1.0.0 or earlier is loaded as that
#' version used it. \code{FALSE} for the settings of an analysis, which were saved with the settings in force.
#' @param fill \code{TRUE}: fill what the file does not hold from \code{defaults} and apply the app's loading rules to
#' the values (see Details), as a fresh app session that loads the file has them. \code{FALSE}: only the version
#' upgrades (what the app's loader does before it sets the inputs).
#' @param from_version The LCQC version that saved the settings; by default the \code{lcqc_version} the settings hold
#' (\code{NULL}: unknown, a file of LCQC 1.0.0 or earlier).
#' @param defaults The default settings (default: the app's \code{config/default_settings.json}).
#'
#' @return The upgraded settings (a \code{list}). Attributes as the app uses them for its notes: \code{legacy}
#' (\code{TRUE} for a file of LCQC 1.0.0 or earlier, with \code{legacy = TRUE}), \code{legacy_changed} (modules whose
#' settings were changed for it) and \code{plates_changed} (modules whose plate numbers were renamed).
#'
#' @details The upgrades, in order:
#' \enumerate{
#'   \item With \code{legacy = TRUE}, a file without a version and without the FastChrom automatic-width setting
#'   (LCQC 1.0.0 or earlier) gets FastChrom off, and signal smoothing \code{"None"} becomes Triangular with points and
#'   passes estimated from 7 and 1 (what that version did).
#'   \item In files of LCQC 1.1 or earlier the plate numbers are renamed: \code{USP} (the tangent method then) becomes
#'   \code{TAN}, \code{EP} becomes \code{USP} (the harmonized half-height plate number), in tab 8 and in the report
#'   metrics with their specifications.
#'   \item With \code{fill = TRUE}, for every module the file holds: the number boxes that the app loads as numbers
#'   (critical widths, manual dead times, the FastChrom width) become \code{NA} when they hold text such as
#'   \code{"auto"} or nothing; the peak filters (\code{pdet$rej}) become a number or \code{NA}; the noise window, the
#'   peak-to-valley critical width, the detection mode, the target number of peaks and its ranking take their default
#'   when missing or invalid; the EMG representation \code{exact}/\code{approx} becomes \code{emg1}/\code{emg2}; the
#'   reference peak of relative retention is \code{"none"} when missing. Then every setting still missing (a module the
#'   file does not hold, a setting added after the file was saved, a JSON \code{null}) takes its default.
#' }
#' The result equals what a fresh app session holds after loading the file (the app keeps the earlier values of the
#' inputs instead of the defaults, so the two agree only for a fresh session; inventory 15.5).
#'
#' With \code{fill = TRUE} the result's \code{lcqc_version} is the running version of LCQC (it holds what this version
#' holds), so that upgrading it again changes nothing: its output can be passed to \code{\link{lcqc_step_args}} and
#' \code{\link{lcqc_process}}, or saved and read back, without the plate numbers being renamed a second time. With
#' \code{fill = FALSE} the version the settings hold is kept (the app's loader applies the result once).
#'
#' @seealso \code{\link{lcqc_step_args}}, \code{\link{lcqc_settings_hash}}
#' @export
#'
#' @examples
#' old <- list(smooth = list(signal_method = "None"), pdet = list(enable_fast_chrom = list(value = TRUE)),
#'             perf = list(tplate = list(method = list(selected = list("USP", "EP")))))
#' s <- lcqc_settings_upgrade(old)
#' s$smooth$signal_method                     # "tri": as LCQC 1.0.0 smoothed
#' unlist(s$perf$tplate$method$selected)      # "TAN" "USP"
#' s$integ$method$selected                    # the default: "pdrop"
lcqc_settings_upgrade <- function(settings, legacy = TRUE, fill = TRUE, from_version = settings$lcqc_version,
                                  defaults = .lcqc_default_settings()) {
  if (is.null(settings)) settings <- list()
  if (!is.list(settings)) stop("'settings' must be a list.", call. = FALSE)
  config <- if (isTRUE(legacy)) .lcqc_legacy_method_fix(settings, version_missing = is.null(from_version)) else settings
  config <- .lcqc_plate_keys_fix(config, version = from_version)
  if (!isTRUE(fill)) return(config)
  keep <- attributes(config)[setdiff(names(attributes(config)), "names")]
  #(the modules the app loads: those the file holds settings for, settings_server.R modules_in_file())
  held <- .lcqc_settings_modules[vapply(.lcqc_settings_modules, function(m) is.list(config[[m]]) && length(config[[m]]) > 0,
                                        logical(1))]
  for (p in .lcqc_upgrade_num_paths) {
    if (p[1] %in% held) config <- .lcqc_path_set(config, p, .lcqc_coerce_num(.lcqc_path_get(config, p)))
  }
  for (p in .lcqc_upgrade_num_default_paths) {
    if (p[1] %in% held) {
      v <- .lcqc_setting_or_default(config, p, defaults)
      config <- .lcqc_path_set(config, p, .lcqc_coerce_num(unlist(v)))
    }
  }
  if ("pdet" %in% held) {
    for (k in c("sn", "ht", "wd", "pa")) {
      v <- .lcqc_rej_box_value(config, k)
      if (!is.null(v)) config$pdet$rej[[k]] <- list(value = v)
    }
    mode <- unlist(.lcqc_setting_or_default(config, c("pdet", "mode", "selected"), defaults))
    config$pdet$mode <- list(selected = if (length(mode) == 1 && mode %in% c("manual", "target")) mode else "manual")
    tn <- .lcqc_coerce_num(unlist(.lcqc_setting_or_default(config, c("pdet", "target_n", "value"), defaults)))
    config$pdet$target_n <- list(value = if (length(tn) == 1 && is.finite(tn)) tn else 5)
    tb <- unlist(.lcqc_setting_or_default(config, c("pdet", "target_by", "selected"), defaults))
    config$pdet$target_by <- list(selected = if (length(tb) == 1 && tb %in% c("area", "height")) tb else "area")
  }
  if ("dconv" %in% held) {
    r <- as.character(unlist(config$dconv$reprs_emg$value %||% "emg1"))[1]
    config$dconv$reprs_emg <- list(value = switch(r, exact = "emg1", approx = "emg2", emg2 = "emg2", "emg1"))
  }
  if ("perf" %in% held) {
    ref <- .lcqc_setting_or_default(config, c("perf", "retf", "ref", "selected"), defaults) %||% "none"
    config <- .lcqc_path_set(config, c("perf", "retf", "ref", "selected"), ref)
  }
  if ("dimp" %in% held && is.null(.lcqc_path_get(config, c("dimp", "csvTimeUnit", "selected")))) {
    config <- .lcqc_path_set(config, c("dimp", "csvTimeUnit", "selected"), "min")
  }
  #(no settings at all: the defaults, as a fresh session holds them)
  config <- if (length(config)) .lcqc_settings_fill(config, defaults) else defaults
  #(the new keys of 15.4: "" = the app's rule)
  for (k in c("chromatogram", "time_col", "signal_col")) {
    if (is.null(.lcqc_path_get(config, c("dimp", k, "selected")))) config <- .lcqc_path_set(config, c("dimp", k, "selected"), "")
  }
  #(the settings now hold what this version holds: marked with its version, so that upgrading them again, here, in
  #lcqc_step_args() or lcqc_process(), even after a trip through JSON or the database, changes nothing. Without the
  #mark the version of the file stays, and a second upgrade renames the plate numbers of a file before 1.2.0 again:
  #USP, already the half-height number, would become TAN. lcqc_version is no part of the settings hash.)
  config$lcqc_version <- as.character(utils::packageVersion("lcqc"))
  for (a in names(keep)) attr(config, a) <- keep[[a]]
  config
}
