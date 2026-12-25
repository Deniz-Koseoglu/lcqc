#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# LIVE CHECK OF A METHOD DEFINITION (Phase 3 WP5, design/phase3_certificates_spec.md 2.1, 2.5 and 6.3): the method
# editor marks the problems of its peak and specification tables while they are edited, row by row, with the same
# rules lcqc_db_method_definition_save() and lcqc_db_method_version_status() apply (the input checks of
# .lcqc_def_peaks_in(), .lcqc_def_specs_in() and .lcqc_def_cert_in(), and the approval checks of
# .lcqc_method_problems(), R/db_methods.R). Nothing here touches a database.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# The problems of one input checker: the texts of its lcqc_db_rule (code 'definition') refusal, or character() when
# it accepts; other errors as one text.
.lcqc_mcheck_run <- function(fun, x) {
  r <- tryCatch(list(ok = TRUE, value = fun(x)), error = function(e) {
    list(ok = FALSE, problems = if (!is.null(e$problems)) as.character(e$problems) else conditionMessage(e))
  })
  r
}

#' @title Check a method definition while it is edited
#'
#' @description Checks the named peaks, the specifications and the certificate choices of a method version as the
#' method editor holds them, without a database, and lists every problem with the row and field it concerns, so that
#' the editor can mark the cells: errors (\code{lcqc_db_method_definition_save()} refuses the table, or the version
#' cannot be approved) and warnings (the version can be approved with a confirmation).
#'
#' @param peaks The peak table (a \code{data.frame} or a list of rows, as for
#' \code{\link{lcqc_db_method_definition_save}}).
#' @param specs The specification table, or \code{NULL}.
#' @param cert The certificate choices (a named \code{list}), or \code{NULL}: then the checks that need them (steps,
#' replicates, detection wavelength, reference analysis) are left out.
#'
#' @return A \code{data.frame} with \code{code}, \code{severity} (\code{"error"} or \code{"warning"}), \code{table}
#' (\code{"peaks"}, \code{"specs"} or \code{"cert"}), \code{row} (the row of that table, \code{NA} for the table as a
#' whole), \code{field} (the column concerned, or \code{NA}) and \code{message} (English). No rows: nothing to
#' correct.
#'
#' @details Codes of the input checks: \code{name_missing}, \code{name_duplicate}, \code{window} (0 < lo <= target <=
#' hi), \code{void_count} (a second void marker), \code{reference_count}, \code{anchor_missing} (a peak identified by
#' relative retention without an anchor), \code{anchor_not_found}, \code{anchor_not_rrt} (an anchor given to a peak
#' identified by retention time), \code{role}, \code{id_by}, \code{pick}, \code{uid_duplicate}; for specifications
#' \code{metric}, \code{scope}, \code{limit_decimals} (an exclusive fixed limit with more decimals than are printed:
#' it would print as another limit), \code{limits} (none given for a release specification, or lower > upper), \code{decimals}, \code{rule},
#' \code{severity}, \code{peaks_spec} (the number of peaks a scope names) and \code{peak_unknown} (a peak not in the
#' peak table); \code{peaks}, \code{specs} and \code{cert} for any other problem of a table or of the certificate
#' choices. Codes of the approval checks (\code{\link{lcqc_db_method_version_status}}):
#' \code{window_overlap} and \code{pick_not_flag} (a peak named by a release specification is not
#' \code{pick = "flag"}) are warnings; \code{anchor_not_rt}, \code{spec_peak}, \code{steps}, \code{replicates},
#' \code{rsd_height} (a warning), \code{reference_missing} and \code{wl_missing} as there. Labels of the codes:
#' \code{lcqc_labels(lang, "method_check")}.
#'
#' @seealso \code{\link{lcqc_db_method_definition_save}}, \code{\link{lcqc_db_method_version_status}}
#' @export
#'
#' @examples
#' pk <- data.frame(name = c("uracil", "toluene", "uracil 2"), role = c("void", "analyte", "void"),
#'                  target = c(1, 4, 4.05))
#' lcqc_method_check(pk)
lcqc_method_check <- function(peaks, specs = NULL, cert = NULL) {
  rows <- list()
  add <- function(code, severity, table, row = NA_integer_, field = NA_character_, message) {
    rows[[length(rows) + 1L]] <<- data.frame(code = code, severity = severity, table = table, row = as.integer(row),
                                             field = field, message = message, stringsAsFactors = FALSE)
  }
  pd <- .lcqc_def_table(peaks %||% data.frame(), "peaks")
  np <- nrow(pd)
  pnames <- if ("name" %in% names(pd)) as.character(pd$name) else rep(NA_character_, np)
  prow <- function(nm) {
    i <- which(!is.na(pnames) & tolower(trimws(pnames)) == tolower(trimws(nm)))
    if (length(i)) i[1] else NA_integer_
  }

  # 1. the input checks of the peak table, row by row
  pr <- .lcqc_mcheck_run(.lcqc_def_peaks_in, pd)
  if (!pr$ok) {
    for (m in unique(pr$problems)) {
      g <- function(re) regmatches(m, regexec(re, m))[[1]]
      if (identical(m, "every peak needs a name")) {
        for (i in which(is.na(pnames) | !nzchar(trimws(pnames)))) add("name_missing", "error", "peaks", i, "name", m)
      } else if (length(x <- g("^two peaks are named (.*)$"))) {
        for (nm in strsplit(x[2], ", ", fixed = TRUE)[[1]]) {
          i <- which(!is.na(pnames) & tolower(trimws(pnames)) == tolower(nm))
          for (j in i[-1]) add("name_duplicate", "error", "peaks", j, "name", m)
        }
      } else if (length(x <- g("^the window of (.*) needs 0 < lo <= target <= hi$"))) {
        i <- prow(x[2])
        if (is.na(i) && grepl("^peak [0-9]+$", x[2])) i <- as.integer(sub("^peak ", "", x[2]))
        add("window", "error", "peaks", i, "target", m)
      } else if (identical(m, "more than one void marker") || identical(m, "more than one reference peak")) {
        role <- if (grepl("void", m)) "void" else "reference"
        rr <- if ("role" %in% names(pd)) which(as.character(pd$role) %in% role) else integer()
        for (j in rr[-1]) add(paste0(role, "_count"), "error", "peaks", j, "role", m)
      } else if (length(x <- g("^(.*) is identified by relative retention and needs an anchor$"))) {
        add("anchor_missing", "error", "peaks", prow(x[2]), "anchor", m)
      } else if (length(x <- g("^(.*) is identified by retention time and has no anchor$"))) {
        add("anchor_not_rrt", "error", "peaks", prow(x[2]), "anchor", m)
      } else if (length(x <- g("^the anchor of (.*) is not another peak of the table$"))) {
        add("anchor_not_found", "error", "peaks", prow(x[2]), "anchor", m)
      } else if (grepl("^unknown (role|id_by|pick): ", m)) {
        f <- sub("^unknown ([a-z_]+): .*$", "\\1", m)
        bad <- trimws(strsplit(sub("^[^:]*: ", "", m), ", ", fixed = TRUE)[[1]])
        rr <- if (f %in% names(pd)) which(as.character(pd[[f]]) %in% bad) else integer()
        if (!length(rr)) rr <- NA_integer_
        for (j in rr) add(f, "error", "peaks", j, f, m)
      } else if (grepl("same (uid|lineage_uid)$", m)) {
        add("uid_duplicate", "error", "peaks", NA_integer_, if (grepl("lineage", m)) "lineage_uid" else "uid", m)
      } else {
        add("peaks", "error", "peaks", NA_integer_, NA_character_, m)
      }
    }
  }

  # 2. the input checks of the specifications
  sd <- if (is.null(specs)) NULL else .lcqc_def_table(specs, "specs")
  sr <- if (!is.null(sd) && nrow(sd)) .lcqc_mcheck_run(.lcqc_def_specs_in, sd) else list(ok = TRUE, value = NULL)
  if (!sr$ok) {
    sseq <- if ("seq" %in% names(sd)) suppressWarnings(as.integer(sd$seq)) else seq_len(nrow(sd))
    if (anyNA(sseq)) sseq <- seq_len(nrow(sd))
    for (m in unique(sr$problems)) {
      x <- regmatches(m, regexec("^specification ([0-9]+) \\([^)]*\\): (.*)$", m))[[1]]
      if (!length(x)) {
        add("specs", "error", "specs", NA_integer_, NA_character_, m)
        next
      }
      i <- match(as.integer(x[2]), sseq)
      what <- x[3]
      cf <- if (grepl("^unknown metric", what)) c("metric", "metric")
        else if (grepl("^the scope of", what)) c("scope", "scope")
        else if (grepl("^the exclusive (lower|upper) limit", what)) c("limit_decimals", sub("^the exclusive (lower|upper).*$", "\\1", what))
        else if (grepl("^needs a lower or an upper limit|^lower > upper", what)) c("limits", "lower")
        else if (grepl("^decimals", what)) c("decimals", "decimals")
        else if (grepl("^unknown rule|^the rule|^rsdmax|^jp_reduced", what)) c("rule", "limit_rule")
        else if (grepl("^unknown severity", what)) c("severity", "severity")
        else if (grepl("^names (one|two|no) peak", what)) c("peaks_spec", "peak")
        else c("specs", NA_character_)
      add(cf[1], "error", "specs", i, cf[2], m)
    }
  }

  # 3. the certificate choices
  cr <- if (!is.null(cert)) .lcqc_mcheck_run(.lcqc_def_cert_in, cert) else list(ok = TRUE, value = NULL)
  if (!cr$ok) for (m in unique(cr$problems)) add("cert", "error", "cert", NA_integer_, NA_character_, m)

  # 4. the approval checks on a definition built from the tables (only when the tables themselves are valid)
  if (pr$ok && sr$ok) {
    pk <- pr$value
    pk$peak_id <- seq_len(nrow(pk))
    pk$anchor_id <- pk$anchor_row
    sp <- sr$value
    if (is.null(sp)) {
      sp <- data.frame(seq = integer(), metric = character(), scope = character(), peak_id = integer(),
                       peak2_id = integer(), severity = character(), limit_rule = character(), stringsAsFactors = FALSE)
    } else {
      ref <- function(x) {
        if (is.na(x)) return(NA_integer_)
        i <- match(tolower(x), pk$uid)
        if (is.na(i)) i <- match(tolower(trimws(x)), tolower(pk$name))
        if (is.na(i) && grepl("^[0-9]+$", x)) i <- match(as.integer(x), pk$peak_id)
        i
      }
      sp$peak_id <- vapply(sp$peak, ref, integer(1))
      sp$peak2_id <- vapply(sp$peak2, ref, integer(1))
      for (i in which((!is.na(sp$peak) & is.na(sp$peak_id)) | (!is.na(sp$peak2) & is.na(sp$peak2_id)))) {
        add("peak_unknown", "error", "specs", i, if (!is.na(sp$peak[i]) && is.na(sp$peak_id[i])) "peak" else "peak2",
            paste0("specification ", sp$seq[i], " (", sp$metric[i], "): its peak is not in the peak table"))
      }
    }
    cv <- if (cr$ok && !is.null(cr$value)) cr$value$fields else list()
    v <- data.frame(steps = if (!is.null(cv$steps)) cv$steps else NA_character_,
                    asym_metric = cv$asym_metric %||% NA_character_, plate_metric = cv$plate_metric %||% NA_character_,
                    res_metric = cv$res_metric %||% NA_character_,
                    # (without the choices, the checks that need them pass: replicates and reference unknown)
                    replicates = if (is.null(cert)) 20L else cv$replicates %||% 1L,
                    reference_analysis_id = if (is.null(cert) || (!is.null(cert$reference_analysis %||% cert$reference_analysis_id) &&
                                                  !.lcqc_blank(cert$reference_analysis %||% cert$reference_analysis_id))) 1L else NA_integer_,
                    stringsAsFactors = FALSE)
    cond <- if (cr$ok && !is.null(cr$value)) cr$value$conditions else list()
    def <- list(peaks = pk, specs = sp, version = v, settings = NULL,
                conditions = if (!is.null(cert) && length(cond$wl %||% NULL)) cond else if (!is.null(cert)) list(wl = NA) else list(wl = "-"))
    mp <- tryCatch(.lcqc_method_problems(def), error = function(e) NULL)
    for (i in seq_len(if (is.null(mp)) 0L else nrow(mp))) {
      cd <- mp$code[i]
      det <- mp$detail[i]
      sev <- if (isTRUE(mp$confirm[i])) "warning" else "error"
      if (cd %in% c("spec_peak") && !is.null(sr$value)) next   # (reported above as peak_unknown, by row)
      if (cd %in% c("void_count", "reference_count")) next     # (reported by the input check)
      if (cd == "window_overlap") {
        nm <- regmatches(det, regexec("^the windows of (.*) and (.*) overlap$", det))[[1]]
        for (j in unique(c(prow(nm[2]), prow(nm[3])))) add(cd, sev, "peaks", j, "lo", paste0(det, ""))
      } else if (cd == "pick_not_flag") {
        add(cd, sev, "peaks", prow(sub(" is picked automatically.*$", "", det)), "pick", det)
      } else if (cd == "anchor_not_rt") {
        add(cd, sev, "peaks", prow(sub("^the anchor of (.*) is not a peak.*$", "\\1", det)), "anchor", det)
      } else if (cd %in% c("replicates", "rsd_height", "reference_missing", "wl_missing", "steps")) {
        add(cd, sev, if (cd == "rsd_height") "specs" else "cert", NA_integer_,
            switch(cd, replicates = "replicates", reference_missing = "reference_analysis", wl_missing = "wl",
                   steps = "steps", NA_character_), det)
      } else {
        add(cd, sev, "specs", NA_integer_, NA_character_, det)
      }
    }
  }
  if (!length(rows)) {
    return(data.frame(code = character(), severity = character(), table = character(), row = integer(),
                      field = character(), message = character(), stringsAsFactors = FALSE))
  }
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}
