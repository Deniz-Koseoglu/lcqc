#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#TEST METHODS AND METHOD VERSIONS (section 1.5 of design/phase2_database_spec.md): a named test method, its versions
#(frozen settings and test conditions; draft -> approved -> retired), the method a product uses.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#The test conditions a method version stores: the tab-9 keys (mobile phase, flow, temperature, injection volume,
#shipment phase) and, from Phase 3 (design/phase3_certificates_spec.md 2.1), the detection (wl, e.g. "UV 254 nm"), the
#name of the expected test mix (mix), the unit of the back pressure (bp_unit: bar, psi or MPa; bar when not given)
#and whether the system pressure is subtracted from it (bp_corrected, TRUE/FALSE).
.lcqc_method_conditions <- c("mp", "flow", "temp", "inj", "sp", "wl", "mix", "bp_unit", "bp_corrected")
.lcqc_method_bp_units <- c("bar", "psi", "MPa")

#The conditions that belong to the Certificate section of a method version (2.5): copied by copy_from when a new
#version does not give them.
.lcqc_method_cert_conditions <- c("wl", "mix", "bp_unit", "bp_corrected")

#The steps the headless engine can run, in their order (2.1), and the step each metric of a specification needs.
.lcqc_method_steps <- c("baseline", "smooth", "detect", "integ", "dconv", "psym", "tplate", "res", "pv", "retf", "sepf",
                        "addmets", "visc")
.lcqc_metric_step <- function(metric) {
  out <- rep(NA_character_, length(metric))
  out[metric %in% c("k", "r", "t0", "k_ratio")] <- "retf"
  out[grepl("^(N|Nm|h|Nc)_", metric) | metric %in% c("W50", "pcap")] <- "tplate"
  out[metric %in% c("Tf", "As")] <- "psym"
  out[metric == "SN" | metric == "n_peaks"] <- "detect"
  out[grepl("^Rs_", metric)] <- "res"
  out[metric == "alpha"] <- "sepf"
  out[metric == "pv"] <- "pv"
  out[metric %in% c("linvel", "porosity", "flowres", "permeability", "spermeability")] <- "addmets"
  out[metric %in% c("rt", "area", "height", "area_pct", "rt_dev_ref", "rsd_rt", "rsd_area", "rsd_height")] <- "integ"
  out
}

#The steps of a method version as stored: NULL/NA -> NA (derived at run time), else the known steps in their order as
#one comma-separated text. Accepts a character vector or one comma-separated text.
.lcqc_method_steps_text <- function(steps) {
  if (is.null(steps) || !length(steps) || all(is.na(steps))) return(NA_character_)
  s <- trimws(unlist(strsplit(as.character(steps[!is.na(steps)]), ",", fixed = TRUE)))
  s <- s[nzchar(s)]
  bad <- setdiff(s, .lcqc_method_steps)
  if (length(bad)) {
    .lcqc_abort("lcqc_db_rule", paste0("Unknown step(s): ", paste(bad, collapse = ", "), ". Steps: ",
                                       paste(.lcqc_method_steps, collapse = ", "), "."), code = "code", field = "steps")
  }
  if (!length(s)) return(NA_character_)
  paste(.lcqc_method_steps[.lcqc_method_steps %in% s], collapse = ",")
}

#The steps a version runs: its own list, or (NULL, versions of 1.3.0) the derived one of spec 2.1: baseline, detect,
#integ, tplate, every step a specification or a certificate column needs (asymmetry, plates, resolution, k when the
#version has a void marker), and smooth when the signal smoothing of the settings is not "none".
.lcqc_method_steps_of <- function(steps, specs = NULL, cert = list(), peaks = NULL, settings = NULL) {
  if (!is.null(steps) && length(steps) && !is.na(steps[1]) && nzchar(steps[1])) {
    return(strsplit(steps[1], ",", fixed = TRUE)[[1]])
  }
  need <- c("baseline", "detect", "integ", "tplate")
  if (is.data.frame(specs) && nrow(specs)) need <- c(need, .lcqc_metric_step(specs$metric))
  if (!.lcqc_blank(cert$asym_metric)) need <- c(need, "psym")
  if (!.lcqc_blank(cert$plate_metric)) need <- c(need, "tplate")
  if (!.lcqc_blank(cert$res_metric)) need <- c(need, "res")
  if (is.data.frame(peaks) && any(peaks$role %in% "void")) need <- c(need, "retf")
  sm <- if (is.list(settings) && is.list(settings$smooth)) .lcqc_setting_val(settings$smooth$signal_method) else NULL
  if (is.null(sm) || !length(sm) || is.na(sm[1]) || !identical(tolower(as.character(sm[1])), "none")) {
    need <- c(need, "smooth")
  }
  .lcqc_method_steps[.lcqc_method_steps %in% need]
}

#Clean test conditions (a named list; names may carry the tab-9 prefix tpars_): unknown names are refused, empty
#values dropped, bp_unit checked (bar, psi, MPa), bp_corrected read as TRUE/FALSE, the others kept as text.
.lcqc_method_conditions_clean <- function(conditions) {
  if (is.null(conditions) || !length(conditions)) return(list())
  conditions <- as.list(conditions)
  nm <- sub("^tpars_", "", names(conditions))
  if (is.null(names(conditions)) || any(!nzchar(nm))) stop("'conditions' must be a named list.", call. = FALSE)
  bad <- setdiff(nm, .lcqc_method_conditions)
  if (length(bad)) {
    stop("Unknown test condition(s): ", paste(bad, collapse = ", "), ". Allowed: ",
         paste(.lcqc_method_conditions, collapse = ", "), ".", call. = FALSE)
  }
  names(conditions) <- nm
  out <- lapply(nm, function(k) {
    v <- conditions[[k]]
    if (is.null(v) || !length(v) || is.na(v[1]) || (is.character(v) && !nzchar(trimws(v[1])))) return(NULL)
    if (k == "bp_corrected") {
      return(as.logical(.lcqc_bool01(v[1], "bp_corrected")))
    }
    if (k == "bp_unit") {
      u <- .lcqc_method_bp_units[match(tolower(trimws(as.character(v[1]))), tolower(.lcqc_method_bp_units))]
      if (is.na(u)) {
        .lcqc_abort("lcqc_db_rule", paste0("'", v[1], "' is not a back-pressure unit (bar, psi, MPa)."), code = "code",
                    field = "bp_unit", value = as.character(v[1]))
      }
      return(u)
    }
    enc2utf8(as.character(v[1]))
  })
  names(out) <- nm
  out[!vapply(out, is.null, logical(1))]
}

#The stored conditions of a version as a list (NULL/invalid JSON -> empty list).
.lcqc_method_conditions_read <- function(json) {
  if (is.null(json) || !length(json) || is.na(json[1]) || !nzchar(json[1])) return(list())
  out <- tryCatch(jsonlite::fromJSON(json[1], simplifyVector = FALSE), error = function(e) list())
  if (is.list(out)) out else list()
}

#Blank one path of the settings: a plain value becomes "", a list(value = ...) / list(selected = ...) gets "" there.
.lcqc_path_blank <- function(x, path) {
  if (!is.list(x) || !length(path) || is.null(names(x)) || !(path[1] %in% names(x))) return(x)
  if (length(path) == 1L) {
    v <- x[[path[1]]]
    if (is.list(v)) {
      for (k in intersect(c("value", "selected"), names(v))) v[k] <- list("")
      if (!any(c("value", "selected") %in% names(v))) v <- ""
    } else {
      v <- ""
    }
    x[path[1]] <- list(v)
    return(x)
  }
  sub <- x[[path[1]]]
  if (is.list(sub)) x[path[1]] <- list(.lcqc_path_blank(sub, path[-1]))
  x
}

#The settings with every per-run field blanked (LCQC_METHOD_PER_RUN_FIELDS, 1.5).
.lcqc_settings_blank <- function(settings, paths = LCQC_METHOD_PER_RUN_FIELDS) {
  for (p in paths) settings <- .lcqc_path_blank(settings, if (is.list(p)) unlist(p) else p)
  settings
}

#' @title Test methods and their versions
#'
#' @description \code{lcqc_db_method_save()} creates or renames a test method (a named test, e.g. "RP standard test
#' 150 mm"). \code{lcqc_db_method_version_new()} stores the current LCQC settings as a new draft version of a method.
#' \code{lcqc_db_method_version_status()} approves or retires a version. \code{lcqc_db_method_for()} returns the
#' approved version of a product's default method.
#'
#' @param db An open database (\code{\link{lcqc_db_open}}); writable for the functions that change it.
#' @param name The method's name (unique, letter case ignored).
#' @param description An optional description.
#' @param id \code{NULL} to create a method, or its id (or name) to edit it.
#' @param row_version When editing: the \code{row_version} the form was filled from (\code{lcqc_db_conflict} when it
#' changed meanwhile).
#' @param method The method: its id or name.
#' @param settings The LCQC settings (a \code{list} as the app's \code{get_current_settings(..., rt_user)} returns it,
#' or that list as JSON text).
#' @param conditions The test conditions printed on reports: a named \code{list} with any of \code{mp} (mobile phase),
#' \code{flow}, \code{temp}, \code{inj} (injection volume), \code{sp} (shipment phase), \code{wl} (detection, e.g.
#' \code{"UV 254 nm"}), \code{mix} (the expected test mix), \code{bp_unit} (\code{"bar"}, \code{"psi"} or
#' \code{"MPa"}; bar when not given) and \code{bp_corrected} (\code{TRUE} when the system pressure is subtracted); the
#' names may also carry the tab-9 prefix \code{tpars_}.
#' @param change_note What changed in this version (required).
#' @param copy_from The version whose definition the new version starts from (id or uid): its named peaks (with their
#' \code{lineage_uid}, anchors remapped), its specifications (peaks remapped), its certificate choices
#' (\code{cert_template_id}, \code{asym_metric}, \code{plate_metric}, \code{plates_per}, \code{res_metric},
#' \code{replicates}, \code{replicate_stat}, \code{reference_analysis_id}, \code{unassigned_max_pct}) and the
#' certificate conditions (\code{wl}, \code{mix}, \code{bp_unit}, \code{bp_corrected}) that \code{conditions} does not
#' give. \code{NULL} (default): the newest earlier version of the method, when there is one. \code{FALSE}: nothing.
#' @param steps The steps the headless engine runs for this version (\code{"baseline"}, \code{"smooth"},
#' \code{"detect"}, \code{"integ"}, \code{"dconv"}, \code{"psym"}, \code{"tplate"}, \code{"res"}, \code{"pv"},
#' \code{"retf"}, \code{"sepf"}, \code{"addmets"}, \code{"visc"}): the steps completed in the session that made the
#' version. \code{NULL}: derived from the definition when it runs (see \code{\link{lcqc_db_method_definition}}).
#' @param version_id The id of the method version.
#' @param to The new status: \code{"approved"} or \code{"retired"}.
#' @param reason The reason; required to retire a version.
#' @param confirm For approval: the codes of the approval checks the user confirmed (\code{"window_overlap"},
#' \code{"pick_not_flag"}, \code{"target_mode"}, \code{"rsd_height"}, \code{"draft_older"}), or \code{TRUE} for all
#' of them. They are recorded in the event.
#' @param product A product: its id or part number.
#'
#' @return \code{lcqc_db_method_save()}, \code{lcqc_db_method_version_new()}, \code{lcqc_db_method_version_status()}:
#' the id, invisibly. \code{lcqc_db_method_for()}: a one-row \code{data.frame} of the approved version (with the
#' method's \code{name}), or \code{NULL} when the product has no default method or the method has no approved version.
#'
#' @details A new version gets the next \code{version_no} of its method and the status \code{"draft"}. Its settings are
#' stored with every per-run field blanked (\code{\link{LCQC_METHOD_PER_RUN_FIELDS}}: serial, part and batch numbers,
#' description, operator, document number, back pressure and the column dimensions), so that the serial, lot and
#' analyst of the session that made the method can never reach another analysis. Its \code{settings_sha256} is
#' \code{\link{lcqc_settings_hash}} of the settings: an analysis processed with these settings has the same hash.
#' The named peaks, specifications and certificate choices are edited with
#' \code{\link{lcqc_db_method_definition_save}} while the version is a draft.
#'
#' Approving a version retires the approved version before it in the same transaction (one approved version per
#' method). A draft numbered below the approved version (made before it, e.g. before a specification was saved from a
#' test with \code{\link{lcqc_db_spec_save_version}}) would drop the newer version's changes: it is refused
#' (\code{lcqc_db_rule}, code \code{"draft_older"}) unless \code{confirm} includes \code{"draft_older"}.
#' An approved or retired version cannot be changed (the database refuses it). Retiring needs a reason.
#' Every change is recorded as an event.
#'
#' A version with named peaks or specifications (LCQC 1.4.0) is approved only when its definition is complete
#' (design/phase3_certificates_spec.md 2.1): every \code{rrt} peak is anchored on an \code{rt} peak; the windows of
#' required peaks do not overlap (*); a peak a release specification names has \code{pick = "flag"} (*); the detection
#' mode is not Target Peaks when the version has release specifications (*); the asymmetry, plate and resolution
#' choices and the specifications match the steps; \code{replicate} specifications have \code{replicates >= 2}
#' (\code{>= 3} with a \%RSDmax or JP rule) and \code{rsd_height} with a rule is confirmed as quantified by height (*);
#' an \code{rt_dev_ref} specification has a reference analysis; and the detection (\code{wl}) is filled. Otherwise the
#' approval is refused with a condition of class \code{lcqc_method_incomplete} (also \code{lcqc_db_rule}, code
#' \code{"method_incomplete"}) whose \code{$problems} lists them (\code{code}, \code{confirm}, \code{detail}); the
#' items marked (*) can be approved with \code{confirm}. A version without named peaks and specifications is approved
#' as in LCQC 1.3.0.
#'
#' @seealso \code{\link{lcqc_settings_hash}}, \code{\link{lcqc_db_product_save}},
#' \code{\link{lcqc_db_method_definition_save}}
#' @noMd
#' @export
lcqc_db_method_save <- function(db, name, description = NULL, id = NULL, row_version = NULL) {
  row <- list()
  if (!missing(name) && !is.null(name)) {
    row$name <- .lcqc_clean_text(name)[1]
    if (is.na(row$name)) stop("A test method needs a name.", call. = FALSE)
  } else if (is.null(id)) {
    stop("A test method needs a name.", call. = FALSE)
  }
  if (!is.null(description)) row$description <- .lcqc_db_note(description)
  res <- lcqc_db_write(db, function(con, ctx) {
    id2 <- if (is.null(id)) NULL else .lcqc_db_find_id(con, "method", id)
    .lcqc_db_save_row(con, ctx, .lcqc_db_entity("method"), row, id2, row_version)
  })
  invisible(res$id)
}

#The certificate choices of a method version (columns of method_version, 2.1) that copy_from copies.
.lcqc_method_cert_fields <- c("cert_template_id", "asym_metric", "plate_metric", "plates_per", "res_metric",
                              "replicates", "replicate_stat", "reference_analysis_id", "unassigned_max_pct")

#Copy the named peaks and specifications of version 'from' into the new version 'to' (inside a write): peaks with new
#uids and the same lineage_uid, anchors remapped (anchors inserted first), specifications with their peaks remapped.
#Returns list(peaks, specs) (counts).
.lcqc_method_copy_definition <- function(con, from, to) {
  pk <- DBI::dbGetQuery(con, "SELECT * FROM method_peak WHERE version_id = ? ORDER BY seq, peak_id", params = list(from))
  map <- stats::setNames(numeric(), character())
  left <- seq_len(nrow(pk))
  while (length(left)) {
    ready <- left[is.na(pk$anchor_id[left]) | as.character(pk$anchor_id[left]) %in% names(map)]
    if (!length(ready)) stop("The anchors of the method peaks form a loop; nothing was copied.", call. = FALSE)
    for (i in ready) {
      p <- pk[i, ]
      new <- .lcqc_db_insert(con, "method_peak", list(
        lineage_uid = p$lineage_uid, version_id = to, seq = p$seq, name = p$name, name_ru = p$name_ru,
        name_tr = p$name_tr, role = p$role, id_by = p$id_by, target = p$target, lo = p$lo, hi = p$hi,
        anchor_id = if (is.na(p$anchor_id)) NA else map[[as.character(p$anchor_id)]], pick = p$pick,
        required = p$required, on_certificate = p$on_certificate, conc_text = p$conc_text))
      map[[as.character(p$peak_id)]] <- new
    }
    left <- setdiff(left, ready)
  }
  sp <- DBI::dbGetQuery(con, "SELECT * FROM method_spec WHERE version_id = ? ORDER BY seq", params = list(from))
  for (i in seq_len(nrow(sp))) {
    s <- sp[i, ]
    pid <- function(x) if (is.na(x)) NA else map[[as.character(x)]]
    .lcqc_db_insert(con, "method_spec", list(
      version_id = to, seq = s$seq, metric = s$metric, scope = s$scope, peak_id = pid(s$peak_id),
      peak2_id = pid(s$peak2_id), lower = s$lower, upper = s$upper, lower_incl = s$lower_incl,
      upper_incl = s$upper_incl, decimals = s$decimals, limit_rule = s$limit_rule, rule_b = s$rule_b, label = s$label,
      label_ru = s$label_ru, label_tr = s$label_tr, unit = s$unit, severity = s$severity,
      on_certificate = s$on_certificate))
  }
  list(peaks = nrow(pk), specs = nrow(sp))
}

#A new draft version of method mid (inside a write): settings as JSON text and its SHA-256, conditions (a cleaned
#list; the certificate conditions of the source version are added when not given), change note, steps text,
#copy_from (NULL: the newest earlier version; FALSE: none; else a version id or uid) whose certificate choices and
#definition (named peaks, specifications) are copied. Returns the new version id.
.lcqc_method_version_new_con <- function(con, ctx, mid, json, sha, cond_in, note, steps_txt, copy_from = NULL) {
  no_copy <- isFALSE(copy_from)
  no <- DBI::dbGetQuery(con, "SELECT COALESCE(MAX(version_no), 0) + 1 AS n FROM method_version WHERE method_id = ?",
                        params = list(mid))$n
  #the version the definition is copied from: given, or the newest earlier version of the method
  src <- if (no_copy) NA_integer_ else if (is.null(copy_from)) {
    s <- DBI::dbGetQuery(con, "SELECT version_id FROM method_version WHERE method_id = ? ORDER BY version_no DESC
                               LIMIT 1", params = list(mid))$version_id
    if (length(s)) .lcqc_id(s) else NA_integer_
  } else {
    .lcqc_ref_id(con, copy_from, "method_version", "version_id", entity = "method version")
  }
  srow <- if (is.na(src)) NULL else .lcqc_db_row(con, .lcqc_db_entity("method_version"), src)
  cond <- cond_in
  if (!is.null(srow)) {
    sc <- .lcqc_method_conditions_read(srow$conditions_json)
    for (k in setdiff(intersect(.lcqc_method_cert_conditions, names(sc)), names(cond))) cond[[k]] <- sc[[k]]
  }
  cjson <- if (length(cond)) .lcqc_canonical_json(cond) else NA_character_
  row <- list(method_id = mid, version_no = as.integer(no), status = "draft", settings_json = json,
              settings_sha256 = sha, conditions_json = cjson, change_note = note, steps = steps_txt,
              lcqc_version = ctx$lcqc_version %||% .lcqc_version(), created_at = ctx$at, created_by = ctx$login)
  if (!is.null(srow)) for (f in .lcqc_method_cert_fields) row[[f]] <- srow[[f]]
  vid <- .lcqc_db_insert(con, "method_version", row)
  copied <- if (is.null(srow)) NULL else .lcqc_method_copy_definition(con, src, vid)
  .lcqc_db_log(con, ctx, "method_version", vid, "create", to_status = "draft",
               detail = list(method_id = mid, version_no = as.integer(no), settings_sha256 = sha,
                             conditions_json = if (is.na(cjson)) NULL else cjson, change_note = note,
                             steps = if (is.na(steps_txt)) NULL else steps_txt,
                             copy_from = if (is.na(src)) NULL else src,
                             peaks = copied$peaks, specs = copied$specs))
  vid
}

#' @rdname lcqc_db_method_save
#' @export
lcqc_db_method_version_new <- function(db, method, settings, conditions = list(), change_note, copy_from = NULL,
                                       steps = NULL) {
  if (missing(change_note)) change_note <- NULL
  note <- .lcqc_db_note(change_note)
  if (is.na(note)) .lcqc_abort("lcqc_db_reason_needed", "A change note is needed for a new method version.",
                               what = "change_note")
  if (is.character(settings) && length(settings) == 1L) settings <- jsonlite::fromJSON(settings, simplifyVector = FALSE)
  if (!is.list(settings) || !length(settings)) stop("'settings' must be the LCQC settings (a list).", call. = FALSE)
  settings <- .lcqc_settings_blank(settings)
  sha <- lcqc_settings_hash(settings)
  json <- as.character(jsonlite::toJSON(settings, auto_unbox = TRUE, digits = NA, null = "null", na = "null"))
  cond_in <- .lcqc_method_conditions_clean(conditions)
  steps_txt <- .lcqc_method_steps_text(steps)
  no_copy <- isFALSE(copy_from) || (length(copy_from) == 1L && is.na(copy_from))
  res <- lcqc_db_write(db, function(con, ctx) {
    .lcqc_method_version_new_con(con, ctx, .lcqc_db_find_id(con, "method", method), json, sha, cond_in, note,
                                 steps_txt, if (no_copy) FALSE else copy_from)
  })
  invisible(res)
}

#' @rdname lcqc_db_method_save
#' @export
lcqc_db_method_version_status <- function(db, version_id, to, reason = NULL, confirm = NULL) {
  to <- as.character(to)
  res <- lcqc_db_write(db, function(con, ctx) {
    .lcqc_method_version_status_con(con, ctx, version_id, to, reason, confirm)
  }, reason = reason)
  invisible(res)
}

#The status change of a method version inside a write (lcqc_db_method_version_status(), and the approval of a version
#saved from an analysis by lcqc_db_spec_save_version()): the transition and its reason, the approval checks of spec
#2.1 (confirm: TRUE or the codes confirmed), the approved version before it retired. detail: more fields for its
#event ('status'). Returns the version id.
.lcqc_method_version_status_con <- function(con, ctx, version_id, to, reason = NULL, confirm = NULL, detail = NULL) {
  vid <- .lcqc_db_find_id(con, "method_version", version_id)
  v <- DBI::dbGetQuery(con, "SELECT method_id, version_no, status FROM method_version WHERE version_id = ?",
                       params = list(vid))
  if (identical(v$status, to)) return(vid)
  tr <- .lcqc_db_transition_row(con, "method_version", v$status, to)
  if (isTRUE(tr$needs_reason == 1)) .lcqc_db_need_reason(reason, paste0("method version ", v$status, " -> ", to))
  rs <- .lcqc_db_reason(reason)
  confirmed <- NULL
  if (to == "approved") {
    #the approval checks of spec 2.1 (only for a version with named peaks or specifications)
    pr <- .lcqc_method_problems(.lcqc_method_def_con(con, vid))
    if (nrow(pr)) {
      ok <- if (isTRUE(confirm)) pr$confirm else pr$confirm & pr$code %in% as.character(confirm)
      if (!all(ok)) {
        left <- pr[!ok, , drop = FALSE]
        .lcqc_abort(c("lcqc_method_incomplete", "lcqc_db_rule"),
                    paste0("The method version cannot be approved yet: ", paste(left$detail, collapse = "; "), "."),
                    code = "method_incomplete", problems = left,
                    confirm = unique(left$code[left$confirm]))
      }
      confirmed <- unique(pr$code)
    }
    prev <- DBI::dbGetQuery(con, "SELECT version_id, version_no FROM method_version WHERE method_id = ?
                                  AND status = 'approved'", params = list(v$method_id))
    #a draft older than the approved version was made before it: approving it would retire the newer version and
    #drop its changes (a specification saved from a test, for example), so it is confirmed explicitly (review of the
    #WP1 follow-up, finding 2)
    newer <- prev$version_no[prev$version_no > v$version_no]
    if (length(newer) && !isTRUE(confirm) && !("draft_older" %in% as.character(unlist(confirm)))) {
      .lcqc_abort("lcqc_db_rule", paste0("Version ", v$version_no, " is older than the approved version ",
                                         paste(newer, collapse = ", "), ": approving it retires that version and its ",
                                         "changes. Confirm (draft_older) to approve it anyway."),
                  code = "draft_older", confirm = "draft_older", approved_no = as.integer(newer))
    }
    if (length(newer)) confirmed <- unique(c(confirmed, "draft_older"))
    for (i in seq_len(nrow(prev))) {
      DBI::dbExecute(con, "UPDATE method_version SET status = 'retired', retired_at = ?, retired_by = ?,
                           updated_at = ?, updated_by = ?, row_version = row_version + 1 WHERE version_id = ?",
                     params = list(ctx$at, ctx$login, ctx$at, ctx$login, prev$version_id[i]))
      .lcqc_db_log(con, ctx, "method_version", prev$version_id[i], "status", from_status = "approved",
                   to_status = "retired", reason = paste0("superseded by version ", v$version_no),
                   detail = list(superseded_by = vid))
    }
    DBI::dbExecute(con, "UPDATE method_version SET status = 'approved', approved_at = ?, approved_by = ?,
                         updated_at = ?, updated_by = ?, row_version = row_version + 1 WHERE version_id = ?",
                   params = list(ctx$at, ctx$login, ctx$at, ctx$login, vid))
  } else if (to == "retired") {
    DBI::dbExecute(con, "UPDATE method_version SET status = 'retired', retired_at = ?, retired_by = ?,
                         updated_at = ?, updated_by = ?, row_version = row_version + 1 WHERE version_id = ?",
                   params = list(ctx$at, ctx$login, ctx$at, ctx$login, vid))
  } else {
    DBI::dbExecute(con, "UPDATE method_version SET status = ?, updated_at = ?, updated_by = ?,
                         row_version = row_version + 1 WHERE version_id = ?", params = list(to, ctx$at, ctx$login, vid))
  }
  det <- c(if (length(confirmed)) list(confirmed = as.list(confirmed)), detail)
  .lcqc_db_log(con, ctx, "method_version", vid, "status", from_status = v$status, to_status = to, reason = rs,
               detail = if (length(det)) det)
  vid
}

#' @rdname lcqc_db_method_save
#' @export
lcqc_db_method_for <- function(db, product) {
  lcqc_db_read(db, function(con) {
    pid <- .lcqc_db_find_id(con, "product", product)
    r <- DBI::dbGetQuery(con, "SELECT v.*, m.name FROM product p JOIN test_method m ON m.method_id = p.default_method_id
                               JOIN method_version v ON v.method_id = m.method_id AND v.status = 'approved'
                               WHERE p.product_id = ?", params = list(pid))
    if (nrow(r)) r else NULL
  })
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#The definition of a method version (Phase 3, design/phase3_certificates_spec.md 2.1-2.4 and 7.1): named peaks
#(method_peak), specifications (method_spec) and certificate choices, edited while the version is a draft and frozen
#with it on approval (the triggers of migration 0002 refuse any change afterwards).
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#A method version given by id or uid (inside a transaction).
.lcqc_version_ref <- function(con, x) .lcqc_ref_id(con, x, "method_version", "version_id", entity = "method version")

#The definition of a version read inside a transaction: list(version (one-row data.frame, with method_name),
#settings (list, NULL when unreadable), conditions (list), peaks (method_peak rows in seq order, with anchor_uid and
#anchor_name), specs (method_spec rows in seq order, with peak_uid, peak_name, peak2_uid, peak2_name), cert (the
#certificate choices, a list)).
.lcqc_method_def_con <- function(con, vid) {
  v <- DBI::dbGetQuery(con, "SELECT v.*, m.name AS method_name FROM method_version v
                               JOIN test_method m ON m.method_id = v.method_id WHERE v.version_id = ?",
                       params = list(.lcqc_id(vid)))
  if (!nrow(v)) .lcqc_abort("lcqc_db_not_found", paste0("Method version ", vid, " does not exist."),
                            entity = "method_version", id = vid)
  peaks <- DBI::dbGetQuery(con, "SELECT p.*, a.uid AS anchor_uid, a.name AS anchor_name FROM method_peak p
                                   LEFT JOIN method_peak a ON a.peak_id = p.anchor_id
                                  WHERE p.version_id = ? ORDER BY p.seq, p.peak_id", params = list(.lcqc_id(vid)))
  specs <- DBI::dbGetQuery(con, "SELECT s.*, p1.uid AS peak_uid, p1.name AS peak_name, p1.lineage_uid AS peak_lineage,
                                        p2.uid AS peak2_uid, p2.name AS peak2_name, p2.lineage_uid AS peak2_lineage
                                   FROM method_spec s
                                   LEFT JOIN method_peak p1 ON p1.peak_id = s.peak_id
                                   LEFT JOIN method_peak p2 ON p2.peak_id = s.peak2_id
                                  WHERE s.version_id = ? ORDER BY s.seq, s.spec_id", params = list(.lcqc_id(vid)))
  settings <- tryCatch(jsonlite::fromJSON(v$settings_json, simplifyVector = FALSE), error = function(e) NULL)
  cert <- as.list(v[1, .lcqc_method_cert_fields, drop = FALSE])
  cert$reference_analysis_uid <- if (is.na(v$reference_analysis_id)) NA_character_ else
    DBI::dbGetQuery(con, "SELECT uid FROM analysis WHERE analysis_id = ?", params = list(v$reference_analysis_id))$uid
  list(version = v, settings = settings, conditions = .lcqc_method_conditions_read(v$conditions_json), peaks = peaks,
       specs = specs, cert = cert)
}

#The approval checks of spec 2.1 on a definition (.lcqc_method_def_con): data.frame(code, confirm, detail), empty
#when the version can be approved without confirmation. Nothing is checked for a version without named peaks and
#specifications (a method as in LCQC 1.3.0). confirm = TRUE: the item may be approved with a confirmation.
.lcqc_method_problems <- function(def) {
  out <- data.frame(code = character(), confirm = logical(), detail = character(), stringsAsFactors = FALSE)
  pk <- def$peaks
  sp <- def$specs
  v <- def$version
  if (!nrow(pk) && !nrow(sp)) return(out)
  add <- function(code, confirm, detail) {
    out <<- rbind(out, data.frame(code = code, confirm = confirm, detail = detail, stringsAsFactors = FALSE))
  }
  nm <- function(id) pk$name[match(id, pk$peak_id)]
  #anchors: an rrt peak is relative to an rt peak of the version
  for (i in which(pk$id_by == "rrt")) {
    a <- match(pk$anchor_id[i], pk$peak_id)
    if (is.na(a) || pk$id_by[a] != "rt") {
      add("anchor_not_rt", FALSE, paste0("the anchor of ", pk$name[i], " is not a peak identified by retention time"))
    }
  }
  #the peaks a specification names
  need <- sp$scope %in% c("peak", "pair", "replicate")
  bad <- need & (is.na(sp$peak_id) | !(sp$peak_id %in% pk$peak_id) |
                   (sp$scope == "pair" & (is.na(sp$peak2_id) | !(sp$peak2_id %in% pk$peak_id))))
  for (i in which(bad)) add("spec_peak", FALSE, paste0("specification ", sp$seq[i], " (", sp$metric[i], ") names no peak"))
  if (sum(pk$role == "void") > 1L) add("void_count", FALSE, "more than one void marker")
  if (sum(pk$role == "reference") > 1L) add("reference_count", FALSE, "more than one reference peak")
  #windows of required peaks: rt windows among themselves, rrt windows per anchor
  req <- pk[pk$required %in% 1L, , drop = FALSE]
  grp <- ifelse(req$id_by == "rt", "rt", paste0("rrt:", req$anchor_id))
  for (g in unique(grp)) {
    r <- req[grp == g, , drop = FALSE]
    if (nrow(r) < 2L) next
    for (i in seq_len(nrow(r) - 1L)) for (j in (i + 1L):nrow(r)) {
      if (r$lo[j] <= r$hi[i] && r$lo[i] <= r$hi[j]) {
        add("window_overlap", TRUE, paste0("the windows of ", r$name[i], " and ", r$name[j], " overlap"))
      }
    }
  }
  #a peak named by a release specification is not picked automatically (R3)
  rel <- sp[sp$severity == "release", , drop = FALSE]
  rel_ids <- unique(stats::na.omit(c(rel$peak_id, rel$peak2_id)))
  for (i in which(pk$peak_id %in% rel_ids & pk$pick != "flag")) {
    add("pick_not_flag", TRUE, paste0(pk$name[i], " is picked automatically (", pk$pick[i], ") although a release ",
                                      "specification names it"))
  }
  #Target Peaks hides extra and split peaks (R16)
  mode <- if (is.list(def$settings) && is.list(def$settings$pdet)) .lcqc_setting_val(def$settings$pdet$mode) else NULL
  if (nrow(rel) && length(mode) && identical(tolower(as.character(mode[[1]])), "target")) {
    add("target_mode", TRUE, "the detection mode is Target Peaks")
  }
  #the certificate columns and the specifications need their steps (only when the steps are given; derived steps
  #always contain them)
  if (!.lcqc_blank(v$steps)) {
    st <- strsplit(v$steps, ",", fixed = TRUE)[[1]]
    chk <- c(asym_metric = "psym", plate_metric = "tplate", res_metric = "res")
    for (f in names(chk)) {
      if (!.lcqc_blank(v[[f]]) && !(chk[[f]] %in% st)) {
        add("steps", FALSE, paste0(f, " ", v[[f]], " needs the step ", chk[[f]]))
      }
    }
    ms <- .lcqc_metric_step(sp$metric)
    for (s in setdiff(unique(stats::na.omit(ms)), st)) {
      add("steps", FALSE, paste0("the specifications of ", paste(unique(sp$metric[ms %in% s]), collapse = ", "),
                                 " need the step ", s))
    }
  }
  #replicate specifications (R5)
  rp <- sp[sp$scope == "replicate", , drop = FALSE]
  if (nrow(rp)) {
    n_need <- if (any(rp$limit_rule != "fixed")) 3L else 2L
    if (!isTRUE(v$replicates >= n_need)) {
      add("replicates", FALSE, paste0("replicate specifications need at least ", n_need, " replicates (the version has ",
                                      v$replicates, ")"))
    }
    if (any(rp$metric == "rsd_height" & rp$limit_rule != "fixed")) {
      add("rsd_height", TRUE, "a pharmacopoeial %RSD rule on height: confirm that the peaks are quantified by height")
    }
  }
  if (any(sp$metric == "rt_dev_ref") && is.na(v$reference_analysis_id)) {
    add("reference_missing", FALSE, "an rt_dev_ref specification needs a reference analysis")
  }
  if (.lcqc_blank(def$conditions$wl)) add("wl_missing", FALSE, "the detection (wavelength) is not filled")
  out
}

#A table of definition rows: a data.frame, or a list of named lists (one per row).
.lcqc_def_table <- function(x, what) {
  if (is.data.frame(x)) return(x)
  if (!is.list(x)) stop("'", what, "' must be a data.frame or a list of rows.", call. = FALSE)
  if (!length(x)) return(data.frame())
  cols <- unique(unlist(lapply(x, names)))
  out <- lapply(cols, function(k) {
    unlist(lapply(x, function(r) if (is.null(r[[k]]) || !length(r[[k]])) NA else r[[k]][[1]]))
  })
  names(out) <- cols
  as.data.frame(out, stringsAsFactors = FALSE)
}

#Stop with the problems of a definition (lcqc_db_rule, code 'definition').
.lcqc_def_abort <- function(problems, what) {
  .lcqc_abort("lcqc_db_rule", paste0(what, ": ", paste(problems, collapse = "; "), "."), code = "definition",
              problems = problems)
}

#Whole positive sequence numbers: given, or 1..n when none is given.
.lcqc_def_seq <- function(x, n, problems, what) {
  if (is.null(x) || all(is.na(x))) return(list(seq = seq_len(n), problems = problems))
  s <- suppressWarnings(as.numeric(x))
  if (anyNA(s) || any(s < 1 | s != round(s))) problems <- c(problems, paste0("every ", what, " needs a whole seq >= 1"))
  else if (anyDuplicated(s)) problems <- c(problems, paste0("two ", what, "s have the same seq"))
  list(seq = as.integer(s), problems = problems)
}

#The named peaks given to lcqc_db_method_definition_save(), checked (without the database): one row per peak with
#uid (NA: new), lineage_uid, seq, name, name_ru, name_tr, role, id_by, target, lo, hi, anchor_row (the row of the
#anchor), pick, required, on_certificate, conc_text. A window not given is target +/- 3 %.
.lcqc_def_peaks_in <- function(peaks) {
  d <- .lcqc_def_table(peaks, "peaks")
  n <- nrow(d)
  g <- function(k, def = NA) if (k %in% names(d)) d[[k]] else rep(def, n)
  txt <- function(x) { x <- as.character(x); x[!is.na(x) & !nzchar(trimws(x))] <- NA_character_; x }
  codes <- lcqc_db_codes()
  p <- character()
  out <- data.frame(uid = tolower(txt(g("uid"))), lineage_uid = txt(g("lineage_uid")), stringsAsFactors = FALSE)
  s <- .lcqc_def_seq(if ("seq" %in% names(d)) d$seq else NULL, n, p, "peak")
  p <- s$problems
  out$seq <- s$seq
  out$name <- if (n) .lcqc_clean_text(g("name")) else character()
  out$name_ru <- if (n) .lcqc_clean_text(g("name_ru")) else character()
  out$name_tr <- if (n) .lcqc_clean_text(g("name_tr")) else character()
  dflt <- function(x, d) { x <- txt(x); x[is.na(x)] <- d; x }
  out$role <- dflt(g("role"), "analyte")
  out$id_by <- dflt(g("id_by"), "rt")
  out$pick <- dflt(g("pick"), "flag")
  out$target <- suppressWarnings(as.numeric(g("target")))
  out$lo <- suppressWarnings(as.numeric(g("lo")))
  out$hi <- suppressWarnings(as.numeric(g("hi")))
  w <- is.na(out$lo) & is.na(out$hi) & !is.na(out$target)
  out$lo[w] <- out$target[w] * 0.97
  out$hi[w] <- out$target[w] * 1.03
  t <- is.na(out$target) & !is.na(out$lo) & !is.na(out$hi)
  out$target[t] <- (out$lo[t] + out$hi[t]) / 2
  bool <- function(k) {
    x <- g(k, 1L)
    x[is.na(x)] <- 1L
    tryCatch(.lcqc_bool01(x, k), error = function(e) { p <<- c(p, paste0("'", k, "' must be 1 or 0")); rep(1L, n) })
  }
  out$required <- bool("required")
  out$on_certificate <- bool("on_certificate")
  out$conc_text <- if (n) .lcqc_clean_text(g("conc_text")) else character()
  anchor <- txt(if ("anchor" %in% names(d)) d$anchor else g("anchor_uid"))
  if (anyNA(out$name)) p <- c(p, "every peak needs a name")
  dup <- unique(out$name[!is.na(out$name) & duplicated(tolower(out$name))])
  if (length(dup)) p <- c(p, paste0("two peaks are named ", paste(dup, collapse = ", ")))
  if (!all(out$role %in% codes$peak_role)) p <- c(p, paste0("unknown role: ", paste(setdiff(out$role, codes$peak_role), collapse = ", ")))
  if (!all(out$id_by %in% codes$ident_by)) p <- c(p, paste0("unknown id_by: ", paste(setdiff(out$id_by, codes$ident_by), collapse = ", ")))
  if (!all(out$pick %in% codes$ident_pick)) p <- c(p, paste0("unknown pick: ", paste(setdiff(out$pick, codes$ident_pick), collapse = ", ")))
  win <- is.finite(out$target) & is.finite(out$lo) & is.finite(out$hi) & out$target > 0 & out$lo > 0 &
    out$lo <= out$target & out$target <= out$hi
  for (i in which(!win)) p <- c(p, paste0("the window of ", out$name[i] %|na|% paste("peak", i), " needs 0 < lo <= target <= hi"))
  if (sum(out$role == "void") > 1L) p <- c(p, "more than one void marker")
  if (sum(out$role == "reference") > 1L) p <- c(p, "more than one reference peak")
  if (anyDuplicated(stats::na.omit(out$uid))) p <- c(p, "two peaks have the same uid")
  if (anyDuplicated(stats::na.omit(out$lineage_uid))) p <- c(p, "two peaks have the same lineage_uid")
  #anchors: by uid or name of another row
  out$anchor_row <- NA_integer_
  for (i in seq_len(n)) {
    if (is.na(anchor[i])) {
      if (out$id_by[i] == "rrt") p <- c(p, paste0(out$name[i], " is identified by relative retention and needs an anchor"))
      next
    }
    if (out$id_by[i] != "rrt") {
      p <- c(p, paste0(out$name[i], " is identified by retention time and has no anchor"))
      next
    }
    a <- match(tolower(anchor[i]), out$uid)
    if (is.na(a)) a <- match(tolower(anchor[i]), tolower(out$name))
    if (is.na(a) || a == i) p <- c(p, paste0("the anchor of ", out$name[i], " is not another peak of the table"))
    else out$anchor_row[i] <- a
  }
  if (length(p)) .lcqc_def_abort(unique(p), "Named peaks")
  out
}

#The number of decimals of a limit as a number (0.9 -> 1, 12000 -> 0).
.lcqc_decimals_of <- function(x) {
  x <- x[!is.na(x)]
  if (!length(x)) return(NA_integer_)
  d <- vapply(x, function(v) {
    s <- format(v, scientific = FALSE, drop0trailing = TRUE, digits = 15)
    if (grepl(".", s, fixed = TRUE)) nchar(sub("^[^.]*[.]", "", s)) else 0L
  }, numeric(1))
  as.integer(min(6, max(d)))
}

#The specifications given to lcqc_db_method_definition_save(), checked (without the database): one row per
#specification with uid (NA: new), seq, metric, scope, peak and peak2 (references: a peak uid or name, or the
#peak_id of an existing peak), lower, upper, lower_incl, upper_incl, decimals, limit_rule, rule_b, label, label_ru,
#label_tr, unit, severity, on_certificate. Defaults: scope and unit of the metric (lcqc_spec_metrics()), inclusive
#limits, rule 'fixed', severity 'release', decimals of the limits (2 for the %RSD rules).
.lcqc_def_specs_in <- function(specs) {
  d <- .lcqc_def_table(specs, "specs")
  n <- nrow(d)
  g <- function(k, def = NA) if (k %in% names(d)) d[[k]] else rep(def, n)
  txt <- function(x) { x <- as.character(x); x[!is.na(x) & !nzchar(trimws(x))] <- NA_character_; x }
  first <- function(...) { for (k in c(...)) if (k %in% names(d)) return(txt(d[[k]])); rep(NA_character_, n) }
  codes <- lcqc_db_codes()
  metrics <- lcqc_spec_metrics()
  p <- character()
  out <- data.frame(uid = tolower(txt(g("uid"))), stringsAsFactors = FALSE)
  s <- .lcqc_def_seq(if ("seq" %in% names(d)) d$seq else NULL, n, p, "specification")
  p <- s$problems
  out$seq <- s$seq
  out$metric <- txt(g("metric"))
  ms <- metrics$scope[match(out$metric, metrics$metric)]
  out$scope <- txt(g("scope"))
  out$scope[is.na(out$scope)] <- ms[is.na(out$scope)]
  out$peak <- first("peak", "peak_uid", "peak_name", "peak_id")
  out$peak2 <- first("peak2", "peak2_uid", "peak2_name", "peak2_id")
  out$lower <- suppressWarnings(as.numeric(g("lower")))
  out$upper <- suppressWarnings(as.numeric(g("upper")))
  bool <- function(k) {
    x <- g(k, 1L)
    x[is.na(x)] <- 1L
    tryCatch(.lcqc_bool01(x, k), error = function(e) { p <<- c(p, paste0("'", k, "' must be 1 or 0")); rep(1L, n) })
  }
  out$lower_incl <- bool("lower_incl")
  out$upper_incl <- bool("upper_incl")
  out$limit_rule <- txt(g("limit_rule"))
  out$limit_rule[is.na(out$limit_rule)] <- "fixed"
  out$rule_b <- suppressWarnings(as.numeric(g("rule_b")))
  out$decimals <- suppressWarnings(as.numeric(g("decimals")))
  for (i in which(is.na(out$decimals))) {
    out$decimals[i] <- if (out$limit_rule[i] != "fixed") 2L else .lcqc_decimals_of(c(out$lower[i], out$upper[i]))
  }
  out$label <- if (n) .lcqc_clean_text(g("label")) else character()
  out$label_ru <- if (n) .lcqc_clean_text(g("label_ru")) else character()
  out$label_tr <- if (n) .lcqc_clean_text(g("label_tr")) else character()
  out$unit <- txt(g("unit"))
  mu <- metrics$unit[match(out$metric, metrics$metric)]
  out$unit[is.na(out$unit) & !is.na(mu) & nzchar(mu)] <- mu[is.na(out$unit) & !is.na(mu) & nzchar(mu)]
  out$severity <- txt(g("severity"))
  out$severity[is.na(out$severity)] <- "release"
  out$on_certificate <- bool("on_certificate")
  for (i in seq_len(n)) {
    lab <- paste0("specification ", out$seq[i], " (", out$metric[i] %|na|% "no metric", ")")
    if (is.na(out$metric[i]) || is.na(ms[i])) { p <- c(p, paste0(lab, ": unknown metric")); next }
    if (!identical(out$scope[i], ms[i])) p <- c(p, paste0(lab, ": the scope of ", out$metric[i], " is ", ms[i]))
    if (!(out$limit_rule[i] %in% codes$limit_rule)) p <- c(p, paste0(lab, ": unknown rule ", out$limit_rule[i]))
    if (!(out$severity[i] %in% codes$spec_severity)) p <- c(p, paste0(lab, ": unknown severity ", out$severity[i]))
    dec <- out$decimals[i]
    if (is.na(dec) || dec != round(dec) || dec < 0 || dec > 6) p <- c(p, paste0(lab, ": decimals must be 0 to 6"))
    #an exclusive limit with more decimals than are printed would print as another limit (< 150.4 printed '< 150'
    #beside a pass of 150): refused, so that a certificate never prints a pass outside its printed limit (Q4; review 1
    #of WP4, finding 3). An inclusive one rounds safely (a value at or inside it prints at or inside its rounding).
    if (!is.na(dec) && dec == round(dec) && dec >= 0 && dec <= 6 && out$limit_rule[i] == "fixed") {
      for (side in c("lower", "upper")) {
        lim <- out[[side]][i]
        if (!is.na(lim) && out[[paste0(side, "_incl")]][i] == 0L &&
            abs(lcqc_round_half_up(lim, dec) - lim) > 1e-9 * max(1, abs(lim))) {
          p <- c(p, paste0(lab, ": the exclusive ", side, " limit ", format(lim, digits = 15), " has more decimals than the ",
                           dec, " printed"))
        }
      }
    }
    #an information specification may have no limit (a test-mix parameter whose limits are not known yet: its value
    #is stored and trended, never judged); a release one always needs one
    if (out$limit_rule[i] == "fixed" && is.na(out$lower[i]) && is.na(out$upper[i]) && !identical(out$severity[i], "info")) {
      p <- c(p, paste0(lab, ": needs a lower or an upper limit"))
    }
    if (!is.na(out$lower[i]) && !is.na(out$upper[i]) && out$lower[i] > out$upper[i]) p <- c(p, paste0(lab, ": lower > upper"))
    if (out$limit_rule[i] != "fixed") {
      if (!(out$scope[i] == "replicate" && out$metric[i] %in% c("rsd_area", "rsd_height"))) {
        p <- c(p, paste0(lab, ": the rule ", out$limit_rule[i], " applies only to rsd_area or rsd_height"))
      }
      if (!is.na(dec) && dec != 2) p <- c(p, paste0(lab, ": the rule ", out$limit_rule[i], " needs 2 decimals"))
      if (out$limit_rule[i] == "rsdmax" && !isTRUE(out$rule_b[i] > 0)) p <- c(p, paste0(lab, ": rsdmax needs B > 0"))
      if (out$limit_rule[i] == "jp_reduced" && is.na(out$upper[i])) p <- c(p, paste0(lab, ": jp_reduced needs the upper limit for n = 6"))
    }
    one <- out$scope[i] %in% c("peak", "replicate")
    if (one && (is.na(out$peak[i]) || !is.na(out$peak2[i]))) p <- c(p, paste0(lab, ": names one peak"))
    if (out$scope[i] == "pair" && (is.na(out$peak[i]) || is.na(out$peak2[i]))) p <- c(p, paste0(lab, ": names two peaks"))
    if (out$scope[i] == "column" && (!is.na(out$peak[i]) || !is.na(out$peak2[i]))) p <- c(p, paste0(lab, ": names no peak"))
  }
  out$decimals <- as.integer(out$decimals)
  if (anyDuplicated(stats::na.omit(out$uid))) p <- c(p, "two specifications have the same uid")
  if (length(p)) .lcqc_def_abort(unique(p), "Specifications")
  out
}

#The certificate choices given to lcqc_db_method_definition_save(): list(fields (method_version columns -> value),
#refs (reference_analysis, cert_template: resolved in the transaction), conditions (cleaned values), drop (condition
#keys to remove)).
.lcqc_def_cert_in <- function(cert) {
  cert <- as.list(cert)
  nm <- names(cert)
  if (length(cert) && (is.null(nm) || any(!nzchar(nm)))) stop("'cert' must be a named list.", call. = FALSE)
  nm[nm == "reference_analysis_id"] <- "reference_analysis"
  nm[nm == "cert_template_id"] <- "cert_template"
  names(cert) <- nm
  cond_keys <- c(.lcqc_method_conditions, paste0("tpars_", .lcqc_method_conditions))
  allowed <- c("steps", "asym_metric", "plate_metric", "plates_per", "res_metric", "replicates", "replicate_stat",
               "reference_analysis", "unassigned_max_pct", "cert_template", cond_keys)
  bad <- setdiff(nm, allowed)
  if (length(bad)) stop("Unknown certificate choice(s): ", paste(bad, collapse = ", "), ".", call. = FALSE)
  codes <- lcqc_db_codes()
  empty <- function(v) is.null(v) || !length(v) || is.na(v[1]) || (is.character(v) && !nzchar(trimws(v[1])))
  f <- list()
  if ("steps" %in% nm) f$steps <- .lcqc_method_steps_text(cert$steps)
  for (k in c("asym_metric", "plate_metric", "res_metric")) {
    if (k %in% nm) f[[k]] <- .lcqc_db_code(if (empty(cert[[k]])) NA else cert[[k]], codes[[k]], k)
  }
  for (k in c("plates_per", "replicate_stat")) {
    if (k %in% nm) {
      if (empty(cert[[k]])) stop("'", k, "' cannot be empty.", call. = FALSE)
      f[[k]] <- .lcqc_db_code(cert[[k]], codes[[k]], k)
    }
  }
  if ("replicates" %in% nm) {
    r <- suppressWarnings(as.numeric(cert$replicates[1]))
    if (is.na(r) || r != round(r) || r < 1 || r > 20) {
      .lcqc_abort("lcqc_db_rule", "'replicates' must be a whole number from 1 to 20.", code = "number", field = "replicates")
    }
    f$replicates <- as.integer(r)
  }
  if ("unassigned_max_pct" %in% nm) {
    u <- if (empty(cert$unassigned_max_pct)) NA_real_ else suppressWarnings(as.numeric(cert$unassigned_max_pct[1]))
    if (!empty(cert$unassigned_max_pct) && (is.na(u) || u < 0)) {
      .lcqc_abort("lcqc_db_rule", "'unassigned_max_pct' must be a number >= 0.", code = "number",
                  field = "unassigned_max_pct")
    }
    f$unassigned_max_pct <- u
  }
  ck <- nm[nm %in% cond_keys]
  given <- cert[ck]
  names(given) <- sub("^tpars_", "", ck)
  drop <- names(given)[vapply(given, empty, logical(1))]
  list(fields = f, refs = cert[intersect(c("reference_analysis", "cert_template"), nm)],
       conditions = .lcqc_method_conditions_clean(given[setdiff(names(given), drop)]), drop = drop)
}

#An analysis given by id, uid or its number "A-000101" (inside a transaction).
.lcqc_a_ref <- function(con, x) {
  if (is.character(x) && length(x) == 1L && grepl("^A-[0-9]+$", trimws(x))) x <- as.numeric(sub("^A-", "", trimws(x)))
  .lcqc_analysis_ref(con, x)
}

#' @title The definition of a method version: named peaks, specifications and certificate choices
#'
#' @description \code{lcqc_db_method_definition_save()} saves the named peaks, the specifications and the
#' certificate choices of a draft method version (the Peaks, Specifications and Certificate sections of the method
#' editor). \code{lcqc_db_method_definition()} reads the whole definition of a version, as the headless engine, the
#' record step and the editor use it.
#'
#' @param db An open database (\code{\link{lcqc_db_open}}); writable for \code{lcqc_db_method_definition_save()}.
#' @param version_id The method version (id or uid).
#' @param peaks \code{NULL} (leave the peak table as it is), or the whole peak table: a \code{data.frame} (or a list
#' of named lists) with one row per named peak and the columns \code{uid} (an existing peak of this version, updated
#' in place; \code{NA} for a new peak), \code{name} (required, unique ignoring letter case), \code{name_ru},
#' \code{name_tr}, \code{seq} (default: row order), \code{role} (\code{"void"}, \code{"reference"} or
#' \code{"analyte"}, the default), \code{id_by} (\code{"rt"}, the default, or \code{"rrt"}), \code{target}, \code{lo},
#' \code{hi} (the window; when only \code{target} is given, target \eqn{\pm} 3 %), \code{anchor} (for \code{"rrt"}:
#' the uid or name of another peak of the table), \code{pick} (\code{"flag"}, the default, \code{"largest"} or
#' \code{"nearest"}), \code{required} (1/0, default 1), \code{on_certificate} (1/0, default 1), \code{conc_text} and,
#' for a new peak, \code{lineage_uid} (the same peak in another version; default a new lineage). Peaks of the
#' version not in the table are removed, after their specifications.
#' @param specs \code{NULL} (leave the specifications as they are, except those of removed peaks, which go with
#' them), or the whole table of specifications: one row per specification with \code{uid} (an existing one, updated
#' in place, or \code{NA}), \code{seq}, \code{metric} (a code of \code{\link{lcqc_spec_metrics}}), \code{scope}
#' (default: the metric's), \code{peak} and \code{peak2} (a peak's uid or name in the new peak table), \code{lower},
#' \code{upper}, \code{lower_incl}, \code{upper_incl} (1: \eqn{\ge}/\eqn{\le}, the default; 0: >/<),
#' \code{decimals} (0-6; default: the decimals of the limits, 2 for the %RSD rules), \code{limit_rule}
#' (\code{"fixed"}, \code{"rsdmax"}, \code{"jp_reduced"}), \code{rule_b}, \code{label}, \code{label_ru},
#' \code{label_tr}, \code{unit}, \code{severity} (\code{"release"}, the default, or \code{"info"}) and
#' \code{on_certificate}. A release specification with the \code{fixed} rule needs a lower or an upper limit; an
#' information specification may have none (its value is stored and trended, never judged: a test-mix parameter
#' whose limits are not known yet; give \code{decimals} then).
#' @param cert \code{NULL}, or a named \code{list} of certificate choices to set: \code{steps}, \code{asym_metric}
#' (\code{"Tf"}, \code{"As"}), \code{plate_metric} (\code{"N_USP"}, ...), \code{plates_per} (\code{"column"},
#' \code{"m"}, \code{"both"}), \code{res_metric}, \code{replicates} (1-20), \code{replicate_stat} (\code{"mean"},
#' \code{"each"}), \code{reference_analysis} (id, uid or \code{"A-000101"}: the frozen basis of \code{rt_dev_ref}),
#' \code{unassigned_max_pct}, \code{cert_template} (id or name), and the test conditions \code{wl}, \code{mix},
#' \code{bp_unit}, \code{bp_corrected}, \code{mp}, \code{flow}, \code{temp}, \code{inj}, \code{sp} (\code{NA} or
#' \code{""} removes a choice).
#' @param row_version The \code{row_version} of the method version the editor was filled from
#' (\code{lcqc_db_conflict} when it changed meanwhile); \code{NULL} skips the check.
#'
#' @return \code{lcqc_db_method_definition_save()}: invisibly, a \code{list} with \code{version_id},
#' \code{row_version} (the new one), \code{peaks} (\code{data.frame(peak_id, uid, name)}) and \code{specs}
#' (\code{data.frame(spec_id, uid, seq)}). \code{lcqc_db_method_definition()}: a \code{list} with \code{version} (the
#' \code{method_version} row with the method's name), \code{settings} (a \code{list}), \code{conditions} (a
#' \code{list}), \code{steps} (the steps the engine runs: the version's own, or derived), \code{peaks}
#' (\code{method_peak} rows in \code{seq} order, with \code{anchor_uid} and \code{anchor_name}), \code{specs}
#' (\code{method_spec} rows in \code{seq} order, with the uids, names and lineages of their peaks), \code{cert} (the
#' certificate choices), \code{steps_derived} (\code{TRUE} when \code{steps} was derived) and \code{problems} (the
#' approval checks that do not pass yet: \code{data.frame(code, confirm, detail)}, see
#' \code{\link{lcqc_db_method_version_status}}).
#'
#' @details Only a draft version can be changed; an approved or retired version is frozen together with its peaks
#' and specifications (\code{lcqc_db_rule}, code \code{"identity_frozen"}). Everything is written in one transaction:
#' peaks are updated in place by uid (their uid and \code{lineage_uid} never change), new peaks are inserted, the
#' specifications are mapped to the peaks by uid or name, removed rows are deleted after the specifications that name
#' them, and \code{method_version.row_version} goes up by one. A wrong table is refused with \code{lcqc_db_rule}
#' (code \code{"definition"}, the list in \code{$problems}). Every save is logged as an \code{update} event of the
#' version with the counts of added, updated and removed rows and the changed choices.
#'
#' The steps derived for a version without its own list (versions of LCQC 1.3.0) are \code{baseline}, \code{detect},
#' \code{integ}, \code{tplate}, every step a specification or a certificate column needs, \code{retf} when the
#' version has a void marker, and \code{smooth} unless the signal smoothing of the settings is \code{"none"}.
#'
#' @seealso \code{\link{lcqc_db_method_version_new}}, \code{\link{lcqc_identify_peaks}}, \code{\link{lcqc_spec_eval}}
#' @export
lcqc_db_method_definition_save <- function(db, version_id, peaks = NULL, specs = NULL, cert = NULL, row_version) {
  .lcqc_need_db()
  if (missing(row_version)) {
    stop("'row_version' is needed: the row_version of the method version the editor was filled from (NULL skips ",
         "the check).", call. = FALSE)
  }
  pk_in <- if (is.null(peaks)) NULL else .lcqc_def_peaks_in(peaks)
  sp_in <- if (is.null(specs)) NULL else .lcqc_def_specs_in(specs)
  cert_in <- if (is.null(cert)) NULL else .lcqc_def_cert_in(cert)
  ids <- function(x) paste0("(", .lcqc_id_list(x), ")")
  res <- lcqc_db_write(db, function(con, ctx) {
    vid <- .lcqc_version_ref(con, version_id)
    v <- .lcqc_db_row(con, .lcqc_db_entity("method_version"), vid)
    if (!identical(v$status, "draft")) {
      .lcqc_abort("lcqc_db_rule", paste0("Version ", v$version_no, " is ", v$status, ": only the definition of a ",
                                         "draft can be changed; make a new version."),
                  code = "identity_frozen", version_id = vid)
    }
    if (!is.null(row_version) && !isTRUE(as.numeric(row_version) == as.numeric(v$row_version))) {
      .lcqc_abort("lcqc_db_conflict", "The method version was changed on another computer; the current values are shown.",
                  entity = "method_version", id = vid, row_version = v$row_version)
    }
    old_pk <- DBI::dbGetQuery(con, "SELECT * FROM method_peak WHERE version_id = ?", params = list(vid))
    old_sp <- DBI::dbGetQuery(con, "SELECT * FROM method_spec WHERE version_id = ?", params = list(vid))
    detail <- list()
    #1. the peak table after the save (kept rows by uid, new rows)
    removed <- numeric()
    kept <- integer()
    if (!is.null(pk_in)) {
      unknown <- setdiff(stats::na.omit(pk_in$uid), old_pk$uid)
      if (length(unknown)) .lcqc_def_abort(paste0("no peak of this version has the uid ", unknown), "Named peaks")
      kept <- match(pk_in$uid, old_pk$uid)
      lin_old <- old_pk$lineage_uid[kept]
      moved <- !is.na(kept) & !is.na(pk_in$lineage_uid) & pk_in$lineage_uid != lin_old
      if (any(moved)) .lcqc_def_abort(paste0("the lineage of ", pk_in$name[moved], " cannot change"), "Named peaks")
      pk_in$lineage_uid[!is.na(kept)] <- lin_old[!is.na(kept)]
      for (i in which(is.na(pk_in$lineage_uid))) pk_in$lineage_uid[i] <- .lcqc_uid(con)
      if (anyDuplicated(pk_in$lineage_uid)) .lcqc_def_abort("two peaks have the same lineage_uid", "Named peaks")
      removed <- old_pk$peak_id[!(old_pk$uid %in% pk_in$uid)]
    }
    #2. specifications that go: not in the new table, or (table not given) on a removed peak
    if (!is.null(sp_in)) {
      unknown <- setdiff(stats::na.omit(sp_in$uid), old_sp$uid)
      if (length(unknown)) .lcqc_def_abort(paste0("no specification of this version has the uid ", unknown),
                                           "Specifications")
      drop_sp <- old_sp$spec_id[!(old_sp$uid %in% sp_in$uid)]
    } else {
      drop_sp <- old_sp$spec_id[old_sp$peak_id %in% removed | old_sp$peak2_id %in% removed]
    }
    if (length(drop_sp)) DBI::dbExecute(con, paste("DELETE FROM method_spec WHERE spec_id IN", ids(drop_sp)))
    #3. peaks: kept rows parked on temporary values (no unique seq/name/role or anchor stands in the way), new rows
    #inserted the same way; the final values are written in step 5
    peak_ids <- old_pk$peak_id
    if (!is.null(pk_in)) {
      keep_ids <- old_pk$peak_id[stats::na.omit(kept)]
      if (length(keep_ids)) {
        DBI::dbExecute(con, paste("UPDATE method_peak SET seq = seq + 1000000, name = '~' || peak_id || '~',
                                   role = 'analyte', id_by = 'rt', anchor_id = NULL WHERE peak_id IN", ids(keep_ids)))
      }
      peak_ids <- numeric(nrow(pk_in))
      peak_ids[!is.na(kept)] <- old_pk$peak_id[kept[!is.na(kept)]]
      for (i in which(is.na(kept))) {
        peak_ids[i] <- .lcqc_db_insert(con, "method_peak", list(
          lineage_uid = pk_in$lineage_uid[i], version_id = vid, seq = 2000000L + i, name = paste0("~new", i, "~"),
          role = "analyte", id_by = "rt", target = pk_in$target[i], lo = pk_in$lo[i], hi = pk_in$hi[i]))
      }
    }
    #the peaks a specification can name: the new table (or the old one)
    ref <- if (is.null(pk_in)) {
      data.frame(peak_id = old_pk$peak_id, uid = old_pk$uid, name = old_pk$name, stringsAsFactors = FALSE)
    } else {
      u <- DBI::dbGetQuery(con, paste("SELECT peak_id, uid FROM method_peak WHERE peak_id IN", ids(peak_ids)))
      data.frame(peak_id = peak_ids, uid = u$uid[match(peak_ids, u$peak_id)], name = pk_in$name,
                 stringsAsFactors = FALSE)
    }
    #4. specifications: kept rows parked on temporary seq numbers, then updated in place; new rows inserted
    if (!is.null(sp_in)) {
      resolve <- function(x, lab) {
        if (is.na(x)) return(NA_real_)
        num <- suppressWarnings(as.numeric(x))
        i <- if (!is.na(num) && num %in% ref$peak_id) match(num, ref$peak_id) else match(tolower(x), ref$uid)
        if (is.na(i)) i <- match(tolower(x), tolower(ref$name))
        if (is.na(i)) .lcqc_def_abort(paste0(lab, " names the peak '", x, "', which is not in the peak table"),
                                      "Specifications")
        ref$peak_id[i]
      }
      ks <- match(sp_in$uid, old_sp$uid)
      ks_ids <- old_sp$spec_id[stats::na.omit(ks)]
      if (length(ks_ids)) DBI::dbExecute(con, paste("UPDATE method_spec SET seq = seq + 1000000 WHERE spec_id IN", ids(ks_ids)))
      sp_ids <- numeric(nrow(sp_in))
      for (i in seq_len(nrow(sp_in))) {
        lab <- paste0("specification ", sp_in$seq[i])
        row <- list(seq = sp_in$seq[i], metric = sp_in$metric[i], scope = sp_in$scope[i],
                    peak_id = resolve(sp_in$peak[i], lab), peak2_id = resolve(sp_in$peak2[i], lab),
                    lower = sp_in$lower[i], upper = sp_in$upper[i], lower_incl = sp_in$lower_incl[i],
                    upper_incl = sp_in$upper_incl[i], decimals = sp_in$decimals[i], limit_rule = sp_in$limit_rule[i],
                    rule_b = sp_in$rule_b[i], label = sp_in$label[i], label_ru = sp_in$label_ru[i],
                    label_tr = sp_in$label_tr[i], unit = sp_in$unit[i], severity = sp_in$severity[i],
                    on_certificate = sp_in$on_certificate[i])
        if (!is.na(row$peak_id) && identical(row$peak_id, row$peak2_id)) {
          .lcqc_def_abort(paste0(lab, " names the same peak twice"), "Specifications")
        }
        if (is.na(ks[i])) {
          sp_ids[i] <- .lcqc_db_insert(con, "method_spec", c(list(version_id = vid), row))
        } else {
          sp_ids[i] <- old_sp$spec_id[ks[i]]
          DBI::dbExecute(con, paste0("UPDATE method_spec SET ", paste0(names(row), " = ?", collapse = ", "),
                                     " WHERE spec_id = ?"),
                         params = c(unname(lapply(row, .lcqc_param)), list(sp_ids[i])))
        }
      }
      detail$specs <- list(added = sum(is.na(ks)), updated = sum(!is.na(ks)), removed = length(drop_sp))
    } else if (length(drop_sp)) {
      detail$specs <- list(added = 0L, updated = 0L, removed = length(drop_sp))
    }
    #5. peaks: removed rows go (nothing names them now), the others get their final values
    if (!is.null(pk_in)) {
      if (length(removed)) DBI::dbExecute(con, paste("DELETE FROM method_peak WHERE peak_id IN", ids(removed)))
      for (i in seq_len(nrow(pk_in))) {
        p <- pk_in[i, ]
        DBI::dbExecute(con, "UPDATE method_peak SET seq = ?, name = ?, name_ru = ?, name_tr = ?, role = ?, id_by = ?,
                             target = ?, lo = ?, hi = ?, anchor_id = ?, pick = ?, required = ?, on_certificate = ?,
                             conc_text = ? WHERE peak_id = ?",
                       params = list(p$seq, p$name, p$name_ru, p$name_tr, p$role, p$id_by, p$target, p$lo, p$hi,
                                     if (is.na(p$anchor_row)) NA_real_ else peak_ids[p$anchor_row], p$pick,
                                     p$required, p$on_certificate, p$conc_text, peak_ids[i]))
      }
      detail$peaks <- list(added = sum(is.na(kept)), updated = sum(!is.na(kept)), removed = length(removed))
    }
    #6. certificate choices and test conditions
    if (!is.null(cert_in)) {
      f <- cert_in$fields
      if ("reference_analysis" %in% names(cert_in$refs)) {
        x <- cert_in$refs$reference_analysis
        f$reference_analysis_id <- if (.lcqc_blank(x)) NA_real_ else .lcqc_a_ref(con, x)
      }
      if ("cert_template" %in% names(cert_in$refs)) {
        x <- cert_in$refs$cert_template
        f$cert_template_id <- if (.lcqc_blank(x)) NA_real_ else
          .lcqc_ref_id(con, x, "cert_template", "template_id", namecol = "name", entity = "certificate template")
      }
      cond <- .lcqc_method_conditions_read(v$conditions_json)
      cond <- cond[setdiff(names(cond), cert_in$drop)]
      for (k in names(cert_in$conditions)) cond[[k]] <- cert_in$conditions[[k]]
      cj <- if (length(cond)) .lcqc_canonical_json(cond) else NA_character_
      if (!.lcqc_same(cj, v$conditions_json)) f$conditions_json <- cj
      changes <- list()
      for (k in names(f)) if (!.lcqc_same(v[[k]], f[[k]])) changes[[k]] <- list(v[[k]], f[[k]])
      if (length(changes)) {
        DBI::dbExecute(con, paste0("UPDATE method_version SET ", paste0(names(changes), " = ?", collapse = ", "),
                                   " WHERE version_id = ?"),
                       params = c(unname(lapply(f[names(changes)], .lcqc_param)), list(vid)))
        detail$cert <- changes
      }
    }
    DBI::dbExecute(con, "UPDATE method_version SET updated_at = ?, updated_by = ?, row_version = row_version + 1
                         WHERE version_id = ?", params = list(ctx$at, ctx$login, vid))
    .lcqc_db_log(con, ctx, "method_version", vid, "update", detail = c(list(definition = TRUE), detail))
    out_pk <- DBI::dbGetQuery(con, "SELECT peak_id, uid, name FROM method_peak WHERE version_id = ? ORDER BY seq",
                              params = list(vid))
    out_sp <- DBI::dbGetQuery(con, "SELECT spec_id, uid, seq FROM method_spec WHERE version_id = ? ORDER BY seq",
                              params = list(vid))
    list(version_id = vid, row_version = v$row_version + 1L, peaks = out_pk, specs = out_sp)
  })
  invisible(res)
}

#' @rdname lcqc_db_method_definition_save
#' @export
lcqc_db_method_definition <- function(db, version_id) {
  .lcqc_need_db()
  lcqc_db_read(db, function(con) {
    vid <- .lcqc_version_ref(con, version_id)
    def <- .lcqc_method_def_con(con, vid)
    steps <- .lcqc_method_steps_of(def$version$steps, def$specs, def$cert, def$peaks, def$settings)
    list(version = def$version, settings = def$settings, conditions = def$conditions, steps = steps,
         peaks = def$peaks, specs = def$specs, cert = def$cert, steps_derived = .lcqc_blank(def$version$steps),
         problems = .lcqc_method_problems(def))
  })
}

#' @title Set the limits of a specification as a new draft method version
#'
#' @description Makes a draft version of a method from its approved version with the limits of one specification
#' changed: the way limits measured on real columns (Database > Trends, \emph{Propose specification limits},
#' \code{\link{lcqc_spc_propose_limits}}) become a method version. Everything else of the approved version is copied
#' (settings, conditions, certificate choices, named peaks with their lineages, the other specifications). The draft is
#' approved in Products & methods as any other.
#'
#' @param db An open, writable database (\code{\link{lcqc_db_open}}).
#' @param spec The specification: its \code{uid} (as \code{\link{lcqc_db_method_definition}} or
#' \code{cc$spec_target$spec_uid} of \code{\link{lcqc_db_control_chart}} give it), of the method's approved version.
#' @param lower,upper The new limits (\code{NA}: none on that side). A release specification needs at least one.
#' @param lower_incl,upper_incl Whether a value equal to the limit is inside (default \code{TRUE}).
#' @param decimals The decimals printed and compared (0 to 6); \code{NULL}: the specification's.
#' @param severity \code{"release"} (the limits decide the verdict) or \code{"info"} (printed and trended only);
#' \code{NULL}: the specification's.
#' @param on_certificate 1/0 (or \code{TRUE}/\code{FALSE}); \code{NULL}: printed on certificates when the
#' specification becomes a release one with limits, else unchanged.
#' @param reason The reason (required, \code{lcqc_db_reason_needed}); it becomes part of the change note.
#' @param basis What the limits were computed from, for the change note and the event (e.g. "natural process limits,
#' 24 columns"); optional.
#' @param into_draft \code{FALSE} (default): refused while the method has a draft (code \code{"draft_exists"}, with
#' \code{draft_id} and \code{draft_no}), since approving either draft later would drop the other's changes.
#' \code{TRUE}: the limits are written into that draft instead (its specification with the same metric and peak
#' lineages; code \code{"spec_not_in_draft"} when it has none). The draft's own row is then what changes: its
#' decimals, severity and \code{on_certificate} stay unless given, and \code{changes} lists its old values.
#'
#' @return Invisibly, a \code{list}: \code{version_id}, \code{version_no} (the draft), \code{method_name},
#' \code{created} (\code{TRUE}: a new draft; \code{FALSE}: the open draft was changed), \code{spec_uid} (the
#' specification in the draft) and \code{changes} (field -> \code{list(old, new)}).
#'
#' @details One write transaction. Refused (\code{lcqc_db_rule}): a specification of a version that is not the
#' method's approved one (\code{"version_not_current"}), a rule other than \code{fixed} (\code{"spec_rule"}), limits
#' the method editor would refuse (\code{"definition"}: e.g. a release specification without a limit, lower above
#' upper, an exclusive limit with more decimals than printed) and nothing changed (\code{"spec_unchanged"}). The new
#' draft's change note is "Specification limits from measured data (basis): reason"; an \code{update} event of the
#' draft records the change, the basis and the reason. Natural process limits describe the process, not the use:
#' they are a proposal to check, and the approval stays a separate step.
#'
#' @seealso \code{\link{lcqc_spc_propose_limits}}, \code{\link{lcqc_db_control_chart}},
#' \code{\link{lcqc_db_method_version_status}}, \code{\link{lcqc_testmix_specs}}
#' @export
#'
#' @examples
#' \dontrun{
#' cc <- lcqc_db_control_chart(db, "P-150", "k_ratio", list(by = "named", lineage = l1, lineage2 = l2))
#' p <- lcqc_spc_propose_limits(cc)
#' lcqc_db_method_spec_limits(db, cc$spec_target$spec_uid, lower = p$lower, upper = p$upper, severity = "release",
#'                            reason = "Limits from the first 30 production columns", basis = "natural process limits")
#' }
lcqc_db_method_spec_limits <- function(db, spec, lower = NA, upper = NA, lower_incl = TRUE, upper_incl = TRUE,
                                       decimals = NULL, severity = NULL, on_certificate = NULL, reason, basis = NULL,
                                       into_draft = FALSE) {
  .lcqc_need_db()
  if (missing(reason)) reason <- NULL
  reason <- .lcqc_need_reason(reason, "spec_limits", "Setting specification limits needs a reason (it becomes the change note).")
  basis <- if (.lcqc_blank(basis)) NA_character_ else .lcqc_clean_text(basis)[1]
  num1 <- function(v) if (is.null(v) || !length(v)) NA_real_ else suppressWarnings(as.numeric(v[1]))
  out <- lcqc_db_write(db, function(con, ctx) {
    s0 <- DBI::dbGetQuery(con, "SELECT version_id FROM method_spec WHERE uid = ?", params = list(tolower(as.character(spec)[1])))
    if (!nrow(s0)) .lcqc_abort("lcqc_db_not_found", paste0("Specification ", spec, " does not exist."),
                               entity = "method_spec", id = spec)
    def <- .lcqc_method_def_con(con, s0$version_id[1])
    v <- def$version
    if (!identical(v$status, "approved")) {
      .lcqc_abort("lcqc_db_rule", paste0("Version ", v$version_no, " of ", v$method_name, " is ", v$status, ": limits ",
                                         "are set from the method's approved version only."),
                  code = "version_not_current", version_id = .lcqc_id(v$version_id))
    }
    j <- match(tolower(as.character(spec)[1]), def$specs$uid)
    s <- def$specs[j, , drop = FALSE]
    if (!identical(s$limit_rule, "fixed")) {
      .lcqc_abort("lcqc_db_rule", paste0("The specification uses the rule ", s$limit_rule, ": its limits are not set ",
                                         "from a control chart."), code = "spec_rule")
    }
    mid <- .lcqc_id(v$method_id)
    dr <- DBI::dbGetQuery(con, "SELECT version_id, version_no FROM method_version WHERE method_id = ? AND status = 'draft'
                                ORDER BY version_no DESC", params = list(mid))
    label <- paste0(s$metric, if (!is.na(s$peak_name)) paste0(" ", s$peak_name), if (!is.na(s$peak2_name)) paste0("/", s$peak2_name))
    if (nrow(dr) && !isTRUE(into_draft)) {
      .lcqc_abort("lcqc_db_rule", paste0("Version ", paste(dr$version_no, collapse = ", "), " of ", v$method_name,
                                         " is a draft: approving either draft later would drop the other's changes. ",
                                         "Write the limits into that draft, or approve or retire it first."),
                  code = "draft_exists", draft_id = as.integer(dr$version_id[1]), draft_no = as.integer(dr$version_no[1]))
    }
    created <- !nrow(dr)
    #the row the new values replace: the approved version's (copied into a new draft), or the open draft's own one
    #(its specification with the same metric and peak lineages), so that the draft's own changes (decimals, severity,
    #on certificate) are the defaults and the change list says what the draft had
    b <- s
    if (!created) {
      tid <- .lcqc_id(dr$version_id[1])
      td <- .lcqc_method_def_con(con, tid)
      same <- function(a, b) (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & a == b)
      k <- which(td$specs$metric == s$metric & same(td$specs$peak_lineage, s$peak_lineage) &
                   same(td$specs$peak2_lineage, s$peak2_lineage))
      if (!length(k)) {
        .lcqc_abort("lcqc_db_rule", paste0("The draft version ", dr$version_no[1], " has no specification ", label, "."),
                    code = "spec_not_in_draft", draft_id = as.integer(tid))
      }
      b <- td$specs[k[1], , drop = FALSE]
      if (!identical(b$limit_rule, "fixed")) {
        .lcqc_abort("lcqc_db_rule", "The draft's specification uses another rule.", code = "spec_rule")
      }
    }
    #the new values, checked as the method editor checks them
    new <- list(lower = num1(lower), upper = num1(upper), lower_incl = .lcqc_bool01(if (is.null(lower_incl)) 1L else lower_incl, "lower_incl"),
                upper_incl = .lcqc_bool01(if (is.null(upper_incl)) 1L else upper_incl, "upper_incl"),
                decimals = if (is.null(decimals)) as.integer(b$decimals) else suppressWarnings(as.integer(num1(decimals))),
                severity = if (is.null(severity)) b$severity else as.character(severity)[1])
    new$on_certificate <- if (!is.null(on_certificate)) .lcqc_bool01(on_certificate, "on_certificate") else
      if (identical(new$severity, "release") && (!is.na(new$lower) || !is.na(new$upper))) 1L else as.integer(b$on_certificate)
    chk <- data.frame(seq = b$seq, metric = b$metric, scope = b$scope, peak = b$peak_name, peak2 = b$peak2_name,
                      lower = new$lower, upper = new$upper, lower_incl = new$lower_incl, upper_incl = new$upper_incl,
                      decimals = new$decimals, limit_rule = "fixed", severity = new$severity,
                      on_certificate = new$on_certificate, stringsAsFactors = FALSE)
    .lcqc_def_specs_in(chk)                                             #lcqc_db_rule, code "definition"
    fields <- c("lower", "upper", "lower_incl", "upper_incl", "decimals", "severity", "on_certificate")
    changes <- list()
    for (f in fields) if (!.lcqc_same(.lcqc_param(b[[f]]), .lcqc_param(new[[f]]))) changes[[f]] <- list(b[[f]], new[[f]])
    if (!length(changes)) {
      .lcqc_abort("lcqc_db_rule", "These are the specification's limits already: nothing to change.", code = "spec_unchanged")
    }
    if (created) {
      note <- paste0("Specification limits from measured data (", label, if (!is.na(basis)) paste0("; ", basis), "): ",
                     reason)
      tid <- .lcqc_method_version_new_con(con, ctx, mid, v$settings_json, v$settings_sha256, def$conditions, note,
                                          .lcqc_chr(v$steps), copy_from = .lcqc_id(v$version_id))
      tsp <- DBI::dbGetQuery(con, "SELECT spec_id, uid FROM method_spec WHERE version_id = ? AND seq = ?",
                             params = list(tid, s$seq))
    } else {
      tsp <- b[, c("spec_id", "uid"), drop = FALSE]
    }
    DBI::dbExecute(con, paste0("UPDATE method_spec SET ", paste0(fields, " = ?", collapse = ", "), " WHERE spec_id = ?"),
                   params = c(unname(lapply(new[fields], .lcqc_param)), list(tsp$spec_id[1])))
    DBI::dbExecute(con, "UPDATE method_version SET updated_at = ?, updated_by = ?, row_version = row_version + 1
                         WHERE version_id = ?", params = list(ctx$at, ctx$login, tid))
    .lcqc_db_log(con, ctx, "method_version", tid, "update", reason = reason,
                 detail = list(definition = TRUE, spec_limits = list(uid = tsp$uid[1], metric = s$metric,
                                                                     changes = lapply(changes, function(x) lapply(x, .lcqc_param))),
                               source_version_id = .lcqc_id(v$version_id), basis = if (!is.na(basis)) basis))
    no <- DBI::dbGetQuery(con, "SELECT version_no FROM method_version WHERE version_id = ?", params = list(tid))$version_no
    list(version_id = tid, version_no = as.integer(no), method_name = v$method_name, created = created,
         spec_uid = tsp$uid[1], changes = changes)
  }, reason = reason)
  invisible(out)
}
