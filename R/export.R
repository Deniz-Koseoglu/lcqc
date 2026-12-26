#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#EXPORTS FOR A LIMS (Phase 6 part 2, design/phase6_trending_exports_testmixes_spec.md 3.1-3.3): one internal export
#object of the chosen analyses ("lcqc-results", schema version 1) written as JSON (one object per analysis) or as a
#long CSV (one row per value), both documented in inst/schemas/; and the chromatograms of recorded analyses as ANDI
#netCDF files (lcqc_write_andi(), R/netcdf_write.R), one file each, in a folder or a zip.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#The CSV columns of schema version 1, in their order (3.1). New columns are only ever added at the end.
.lcqc_export_csv_cols <- c("schema_version", "analysis_uid", "a_number", "serial", "part_number", "lot_number",
                           "method_name", "method_version", "batch_number", "group_number", "injection_no",
                           "injected_at", "saved_at", "verdict", "verdict_source", "row_type", "peak_no", "peak2_no",
                           "peak_name", "peak_lineage_uid", "peak2_name", "peak2_lineage_uid", "metric", "value",
                           "unit", "value_printed", "spec_lower", "spec_upper", "pass", "problem", "severity")

#The peak-table fields of a peak (JSON fields; CSV rows of row_type "peak" with these metric codes) and their units.
.lcqc_export_peak_fields <- c(rt = "min", rt_start = "min", rt_end = "min", height = "", area = "", area_pct = "%")

#The schema versions this LCQC writes.
.lcqc_export_versions <- 1L

.lcqc_export_check_version <- function(version) {
  v <- suppressWarnings(as.integer(version))
  if (length(v) != 1L || is.na(v) || !v %in% .lcqc_export_versions) {
    stop("This LCQC writes the export layout of schema version ", paste(.lcqc_export_versions, collapse = ", "),
         " only.", call. = FALSE)
  }
  v
}

#' @title The documentation of the LCQC results export layout
#'
#' @description The path of the shipped document that describes a layout of \code{\link{lcqc_db_export}}: the JSON
#' Schema (2020-12) of the JSON export, or the description of the CSV columns (Markdown), for a LIMS or IT department
#' that maps the export once.
#'
#' @param format \code{"json"} (default): the JSON Schema (\code{lcqc-results-1.schema.json} for version 1);
#' \code{"csv"}: the description of the CSV columns (\code{lcqc-results-1.csv.md}).
#' @param version The schema version (\code{1}).
#'
#' @return The path of the document (in the installed package).
#'
#' @seealso \code{\link{lcqc_db_export}}
#' @export
#'
#' @examples
#' f <- lcqc_export_schema("json")
#' basename(f)
#' s <- jsonlite::fromJSON(f, simplifyVector = FALSE)
#' s$required
#' head(readLines(lcqc_export_schema("csv")), 3)
lcqc_export_schema <- function(format = c("json", "csv"), version = 1L) {
  format <- match.arg(format)
  v <- .lcqc_export_check_version(version)
  name <- sprintf(if (format == "json") "lcqc-results-%d.schema.json" else "lcqc-results-%d.csv.md", v)
  f <- system.file("schemas", name, package = "lcqc")
  if (!nzchar(f)) stop("The schema document '", name, "' is not installed.", call. = FALSE)
  f
}

#' @title Export results of analyses for a LIMS (CSV or JSON)
#'
#' @description Writes the results of the chosen analyses of the database in the published, versioned layout
#' \code{"lcqc-results"} (\code{schema_version = 1}), as JSON (one object per analysis) or as a long CSV (one row per
#' value). Both are written from one export object, so they hold the same values. The layouts are documented in
#' \code{\link{lcqc_export_schema}} (a JSON Schema and a description of the CSV columns).
#'
#' @details \strong{Selection.} The analyses given by \code{ids}, and/or those of a product, lot (with its child
#' lots), batch, column or date range (all conditions together); with no condition, every analysis. With
#' \code{current_only = TRUE} (default) only analyses that count: not invalidated, not superseded by a
#' re-processing, not repeated by a current retest. Analyses are written in the order they were saved.
#'
#' \strong{JSON} (UTF-8 without BOM): \code{schema}, \code{schema_version}, \code{exported_at}, \code{exported_by},
#' \code{lcqc_version}, \code{database_uid}, \code{units} (the unit of every stored metric and peak field written)
#' and \code{analyses}: per analysis its identity, column, method version, batch and replicate group, verdict,
#' flags of the current evaluation, conditions, column dimensions, peaks (with the named peak of the current
#' evaluation and the per-peak results), pairs, column results, specification results of the current evaluation,
#' files and certificate. Numbers are JSON numbers with 15 significant digits; a missing value is \code{null}. An
#' analysis with plate numbers corrected for the instrument (\code{Nc_<method>}) or a gradient peak capacity
#' (\code{pcap}) also gives, among its column results, what they were calculated with (LCQC 1.5.2):
#' \code{ec_vol} (uL) and \code{ec_var} (uL2), the instrument's extra-column volume and variance (the run's values of
#' a batch, else those of the settings), and \code{tg} (min), the gradient time. They are read from the analysis'
#' archived file, which is opened only for such analyses.
#'
#' \strong{CSV} (RFC 4180; UTF-8 without BOM unless \code{bom = TRUE}; CRLF line ends; \code{.} decimal point; an
#' empty field is a missing value): one row per value, with the fixed columns of schema version 1 in this order:
#' \code{schema_version, analysis_uid, a_number, serial, part_number, lot_number, method_name, method_version,
#' batch_number, group_number, injection_no, injected_at, saved_at, verdict, verdict_source, row_type, peak_no,
#' peak2_no, peak_name, peak_lineage_uid, peak2_name, peak2_lineage_uid, metric, value, unit, value_printed,
#' spec_lower, spec_upper, pass, problem, severity}. \code{row_type} is \code{peak} (peak-table values \code{rt},
#' \code{rt_start}, \code{rt_end}, \code{height}, \code{area}, \code{area_pct} and the results of a peak),
#' \code{pair}, \code{column} or \code{spec} (one row per specification result).
#'
#' Times are ISO 8601: \code{saved_at} and \code{exported_at} in UTC (\code{Z}); \code{injected_at} in UTC
#' (\code{Z}) when the raw file gave its time zone, else the instrument computer's clock time without a zone (the
#' JSON field \code{injected_tz_known} tells which).
#'
#' \strong{Versioning.} Optional JSON fields, new metric codes and new CSV columns at the end are added within
#' version 1; removing, renaming or changing the meaning of a field makes version 2.
#'
#' @param db An open database (\code{\link{lcqc_db_open}}).
#' @param file The path of the file to write.
#' @param format \code{"csv"} (default) or \code{"json"}.
#' @param ids Analyses (\code{analysis_id}s, uids or numbers such as \code{"A-000124"}).
#' @param product A product (id, uid or part number).
#' @param lot A lot (id, uid or lot number); its child lots are included.
#' @param batch A batch (id, uid or number such as \code{"B-000012"}).
#' @param serial One or more columns (ids or serial numbers).
#' @param from,to A range of days on the time saved (\code{Date} or \code{"YYYY-MM-DD"}, both ends included; days of
#' this computer's time zone).
#' @param current_only \code{TRUE} (default): only analyses that count (see Details).
#' @param sep The CSV field separator: \code{","} (default) or e.g. \code{";"}. The decimal point stays \code{.}.
#' @param bom \code{TRUE}: the CSV starts with a UTF-8 byte order mark (for spreadsheet programs). JSON never has
#' one.
#' @param schema_version The layout version to write (\code{1}).
#'
#' @return The path of the file, invisibly, with the attribute \code{"n_analyses"}.
#'
#' @seealso \code{\link{lcqc_export_schema}}, \code{\link{lcqc_db_export_andi}}
#' @export
#'
#' @examples
#' \dontrun{
#' db <- lcqc_db_open("path/to/lcqc.sqlite")
#' lcqc_db_export(db, "lot_L-A.csv", lot = "L-A")
#' lcqc_db_export(db, "lot_L-A.json", format = "json", lot = "L-A")
#' }
lcqc_db_export <- function(db, file, format = c("csv", "json"), ids = NULL, product = NULL, lot = NULL, batch = NULL,
                           serial = NULL, from = NULL, to = NULL, current_only = TRUE, sep = ",", bom = FALSE,
                           schema_version = 1L) {
  .lcqc_need_db()
  format <- match.arg(format)
  .lcqc_export_check_version(schema_version)
  if (!is.character(file) || length(file) != 1L || is.na(file)) stop("'file' must be one path.", call. = FALSE)
  if (!is.character(sep) || length(sep) != 1L || nchar(sep) != 1L || sep %in% c("\"", "\r", "\n", ".")) {
    stop("'sep' must be one character other than a quote, a line end or the decimal point.", call. = FALSE)
  }
  x <- .lcqc_db_export_object(db, ids = ids, product = product, lot = lot, batch = batch, serial = serial,
                              from = from, to = to, current_only = current_only)
  bytes <- if (format == "csv") .lcqc_export_csv(x, sep = sep, bom = isTRUE(bom)) else .lcqc_export_json(x)
  writeBin(bytes, file)
  invisible(structure(file, n_analyses = length(x$analyses)))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#The export object
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#The analysis ids of a selection (inside a read), ordered by the time saved.
.lcqc_export_select <- function(con, v2, ids = NULL, product = NULL, lot = NULL, batch = NULL, serial = NULL,
                                from = NULL, to = NULL, current_only = TRUE) {
  w <- character()
  p <- list()
  add <- function(cond, ...) { w <<- c(w, cond); p <<- c(p, list(...)) }
  if (!is.null(ids)) {
    aids <- vapply(as.list(ids), function(x) as.numeric(.lcqc_a_ref(con, x)), numeric(1))
    w <- c(w, paste0("a.analysis_id IN (", .lcqc_id_list(aids), ")"))
  }
  if (!is.null(product)) {
    add("c.product_id = ?", .lcqc_ref_id(con, product, "product", "product_id", keycol = "part_key", entity = "product"))
  }
  if (!is.null(lot)) {
    lid <- .lcqc_ref_id(con, lot, "lot", "lot_id", keycol = "lot_key", entity = "lot")
    w <- c(w, paste0("c.lot_id IN (", .lcqc_id_list(.lcqc_lot_tree(con, lid)), ")"))
  }
  if (!is.null(batch)) {
    if (!v2) w <- c(w, "0") else add("a.batch_id = ?", .lcqc_batch_ref(con, batch))
  }
  if (!is.null(serial)) {
    cids <- vapply(as.list(serial), function(s) as.numeric(.lcqc_column_id(con, s)), numeric(1))
    w <- c(w, paste0("a.column_id IN (", .lcqc_id_list(cids), ")"))
  }
  if (!is.null(.lcqc_day(from))) add("a.saved_at >= ?", .lcqc_day_utc(from))
  if (!is.null(.lcqc_day(to))) add("a.saved_at < ?", .lcqc_day_utc(to, end = TRUE))
  if (isTRUE(current_only)) {
    w <- c(w, .lcqc_sql_current("a"),
           paste0("NOT EXISTS (SELECT 1 FROM analysis r WHERE r.retest_of = a.analysis_id AND ", .lcqc_sql_current("r"), ")"))
  }
  sql <- paste0("SELECT a.analysis_id FROM analysis a LEFT JOIN lc_column c ON c.column_id = a.column_id",
                if (length(w)) paste0(" WHERE ", paste(w, collapse = " AND ")), " ORDER BY a.saved_at, a.analysis_id")
  do.call(.lcqc_q, c(list(con, sql), p))$analysis_id
}

#Every row the export needs for the analyses 'aids' (inside a read): list(a, peaks, named, results, specs, files,
#certs); a schema-1 database has no evaluations, batches, groups or certificates.
.lcqc_export_rows <- function(con, v2, aids) {
  inl <- .lcqc_id_list(aids)
  ver <- if (v2) "COALESCE(e.version_id, a.method_version_id)" else "a.method_version_id"
  a <- .lcqc_q(con, paste0("
    SELECT a.analysis_id, a.uid, a.purpose, a.saved_at, a.injected_at, a.injected_tz_known, a.sample_name, a.sample_id,
           a.analyst, a.verdict, a.file_sha256, a.report_fields, a.method_name AS a_method_name,
           ", .lcqc_sql_current("a"), " AS is_current,
           EXISTS (SELECT 1 FROM analysis r WHERE r.retest_of = a.analysis_id AND ", .lcqc_sql_current("r"), ") AS retested,
           i.name AS instrument, t.name AS tm_name, t.lot_number AS tm_lot,
           c.uid AS column_uid, c.serial, p.part_number, p.name AS product_name, p.length_mm, p.id_mm, p.particle_um,
           l.lot_number, l.uid AS lot_uid, f.original_name AS file_name,
           ", if (v2) "a.verdict_source, a.auto_verdict, a.batch_id, b.uid AS batch_uid, a.group_id, g.uid AS group_uid,
                       a.injection_no, a.eval_id, e.flags, CASE WHEN e.eval_id IS NULL THEN NULL
                       WHEN e.spec_json IS NULL THEN 'version' ELSE 'one_off' END AS spec_source"
              else "NULL AS verdict_source, NULL AS auto_verdict, NULL AS batch_id, NULL AS batch_uid, NULL AS group_id,
                    NULL AS group_uid, NULL AS injection_no, NULL AS eval_id, NULL AS flags, NULL AS spec_source", ",
           ", ver, " AS version_id, mv.version_no, mv.uid AS version_uid, mv.settings_sha256 AS version_sha256,
           mv.conditions_json, m.name AS method_name
      FROM analysis a
      LEFT JOIN lc_column c      ON c.column_id = a.column_id
      LEFT JOIN product p        ON p.product_id = c.product_id
      LEFT JOIN lot l            ON l.lot_id = c.lot_id
      LEFT JOIN instrument i     ON i.instrument_id = a.instrument_id
      LEFT JOIN test_mix t       ON t.test_mix_id = a.test_mix_id
      LEFT JOIN archive_file f   ON f.sha256 = a.file_sha256",
    if (v2) "
      LEFT JOIN evaluation e      ON e.eval_id = a.eval_id
      LEFT JOIN batch_run b       ON b.batch_id = a.batch_id
      LEFT JOIN replicate_group g ON g.group_id = a.group_id", "
      LEFT JOIN method_version mv ON mv.version_id = ", ver, "
      LEFT JOIN test_method m     ON m.method_id = mv.method_id
     WHERE a.analysis_id IN (", inl, ")"))
  a <- a[match(aids, a$analysis_id), , drop = FALSE]
  peaks <- .lcqc_q(con, paste0("SELECT analysis_id, peak_no, peak_name, rt, rt_start, rt_end, height, area, area_pct
                                  FROM analysis_peak WHERE analysis_id IN (", inl, ") ORDER BY analysis_id, peak_no"))
  results <- .lcqc_q(con, paste0("SELECT analysis_id, metric, peak_no, peak2_no, value FROM analysis_result
                                    WHERE analysis_id IN (", inl, ") ORDER BY analysis_id, peak_no, peak2_no, metric"))
  files <- .lcqc_q(con, paste0("SELECT analysis_id, seq, role, file_name, sha256 FROM analysis_raw_file
                                  WHERE analysis_id IN (", inl, ") ORDER BY analysis_id, seq"))
  named <- specs <- certs <- NULL
  if (v2) {
    named <- .lcqc_q(con, paste0("SELECT analysis_id, peak_no, seq, name, lineage_uid, role FROM v_analysis_peak_named
                                    WHERE analysis_id IN (", inl, ") ORDER BY analysis_id, seq"))
    specs <- .lcqc_export_specs(con, inl)
    certs <- .lcqc_q(con, paste0("
      SELECT ct.analysis_id, ct.group_id, d.number, d.revision, d.status, d.issued_at, ce.verify_code
        FROM certificate_test ct
        JOIN document d     ON d.document_id = ct.document_id
        JOIN certificate ce ON ce.document_id = d.document_id
       WHERE ct.analysis_id IN (", inl, ")
          OR ct.group_id IN (SELECT group_id FROM analysis WHERE analysis_id IN (", inl, ") AND group_id IS NOT NULL)"))
  }
  list(a = a, peaks = peaks, named = named, results = results, specs = specs, files = files, certs = certs)
}

#The specification results of the current evaluations (as lcqc_db_spec_results(current = TRUE), inside the read):
#a one-off specification's own limits, decimals and severity replace the version's.
.lcqc_export_specs <- function(con, inl) {
  out <- .lcqc_q(con, paste0("
    SELECT a.analysis_id, e.version_id, e.spec_json, s.spec_id, s.seq, s.metric, s.scope,
           p1.name AS peak_name, p1.lineage_uid AS peak_lineage, p2.name AS peak2_name, p2.lineage_uid AS peak2_lineage,
           s.lower, s.upper, s.lower_incl, s.upper_incl, s.decimals, s.limit_rule, s.unit, s.severity,
           r.value, r.value_printed, r.limit_lower, r.limit_upper, r.pass, r.problem
      FROM analysis a
      JOIN evaluation e ON e.eval_id = a.eval_id
      JOIN analysis_spec_result r ON r.eval_id = e.eval_id
      JOIN method_spec s ON s.spec_id = r.spec_id
      LEFT JOIN method_peak p1 ON p1.peak_id = s.peak_id
      LEFT JOIN method_peak p2 ON p2.peak_id = s.peak2_id
     WHERE a.analysis_id IN (", inl, ")
     ORDER BY a.analysis_id, s.seq"))
  for (e in unique(out$spec_json[!is.na(out$spec_json)])) {
    w <- which(out$spec_json %in% e)
    def <- .lcqc_method_def_con(con, out$version_id[w[1]])
    ap <- .lcqc_spec_set_apply(def$specs, e)
    k <- match(out$spec_id[w], ap$spec_id)
    for (f in c("lower", "upper", "lower_incl", "upper_incl", "decimals", "limit_rule", "unit", "severity")) {
      out[[f]][w] <- ap[[f]][k]
    }
  }
  sm <- lcqc_spec_metrics()
  miss <- is.na(out$unit) | !nzchar(out$unit)
  out$unit[miss] <- sm$unit[match(out$metric[miss], sm$metric)]
  #the limits compared: the effective ones (computed for rsdmax / jp_reduced), else the specification's
  out$spec_lower <- ifelse(is.na(out$limit_lower), out$lower, out$limit_lower)
  out$spec_upper <- ifelse(is.na(out$limit_upper), out$upper, out$limit_upper)
  out
}

#The unit of each stored metric code (lcqc_metric_map(); "<source>.<column>" codes and unknown codes: "").
.lcqc_export_units <- function(metrics) {
  map <- lcqc_metric_map()
  u <- map$unit[match(metrics, map$metric)]
  u[is.na(u)] <- ""
  stats::setNames(u, metrics)
}

#An empty JSON object.
.lcqc_json_obj <- function(x = NULL) if (length(x)) x else structure(list(), names = character(0))

#A value for the JSON object: NA -> NULL-like (written as null), numbers kept.
.lcqc_jv <- function(x) if (is.null(x) || !length(x) || (length(x) == 1L && is.na(x))) NA else x[[1]]
.lcqc_jl <- function(x) if (is.null(x) || !length(x) || is.na(x[1])) NA else as.logical(x[1])

#The column-level codes of the values the results were calculated with (LCQC 1.5.2) and their units: the instrument's
#extra-column volume and variance of the corrected plate numbers (Nc_<method>) and the gradient time of the peak
#capacity (pcap). The flow rate of the correction is the run's 'flow'.
.lcqc_export_plate_units <- c(ec_vol = "uL", ec_var = "uL2", tg = "min")

#The values of .lcqc_export_plate_units that an analysis' results were calculated with: the database stores the
#results, not these inputs, so they are read from the archived file of each analysis that has corrected plate numbers
#or a peak capacity (the others are not opened). The extra-column values are taken as lcqc_process() takes them (the
#run's conditions saved in the file, e.g. a batch's instrument values, else the settings; an analysis saved by the app
#has its settings only), the gradient time is the setting the peak capacity is calculated from
#(lcqc_analysis_summary()).
#Returns a list by analysis id of named numbers (only the values found). A file that cannot be read gives nothing:
#the export goes on with the results.
.lcqc_export_plate_inputs <- function(db, a, results) {
  if (is.null(results) || !nrow(results) || is.null(a) || !nrow(a)) return(list())
  has_nc <- unique(results$analysis_id[startsWith(results$metric, "Nc_")])
  has_pc <- unique(results$analysis_id[results$metric == "pcap"])
  out <- list()
  for (id in union(has_nc, has_pc)) {
    sha <- a$file_sha256[a$analysis_id == id][1]
    if (is.na(sha)) next
    b <- tryCatch({
      local <- lcqc_archive_get(db, sha)
      f <- tryCatch(lcqc_analysis_file_read(local), finally = unlink(local))
      list(bundle = if (is.list(f$content$results_bundle)) f$content$results_bundle else lcqc_results_bundle_legacy(f$content),
           content = f$content)
    }, error = function(e) NULL)
    if (!is.list(b$bundle)) next
    v <- .lcqc_plate_inputs_of(b$bundle, b$content)
    if (!id %in% has_nc) v <- v[setdiff(names(v), c("ec_vol", "ec_var"))]
    if (!id %in% has_pc) v <- v[setdiff(names(v), "tg")]
    v <- v[is.finite(v)]
    if (length(v)) out[[as.character(id)]] <- v
  }
  out
}

#The extra-column volume and variance of an analysis (its results bundle and file content) and its gradient time, NA
#when not given: as the plate step of lcqc_process() takes them (.lcqc_args_tplate: the run's conditions, else
#the settings perf$tplate$ec_vol / ec_var), the gradient time from the settings.
.lcqc_plate_inputs_of <- function(bundle, content = NULL) {
  cond <- if (is.list(content$per_run$conditions)) content$per_run$conditions else list()
  sv <- function(key) .lcqc_num1(.lcqc_setting_val(.lcqc_path_get(bundle$settings, c("perf", "tplate", key))))
  ecv <- function(key) {
    v <- .lcqc_num1(cond[[key]])
    if (!is.finite(v)) v <- sv(key)
    if (isTRUE(v >= 0)) v else NA_real_
  }
  tg <- sv("tg")
  c(ec_vol = ecv("ec_vol"), ec_var = ecv("ec_var"), tg = if (isTRUE(tg > 0)) tg else NA_real_)
}

#The export object of a selection: list(schema, schema_version, exported_at, exported_by, lcqc_version, database_uid,
#units, analyses). Used by lcqc_db_export() and by the app's export dialog.
.lcqc_db_export_object <- function(db, ids = NULL, product = NULL, lot = NULL, batch = NULL, serial = NULL,
                                   from = NULL, to = NULL, current_only = TRUE) {
  .lcqc_need_db()
  d <- lcqc_db_read(db, function(con) {
    DBI::dbExecute(con, "BEGIN")
    on.exit(try(DBI::dbExecute(con, "COMMIT"), silent = TRUE), add = TRUE)
    v2 <- isTRUE(.lcqc_con_schema(con) >= 2L)
    aids <- .lcqc_export_select(con, v2, ids = ids, product = product, lot = lot, batch = batch, serial = serial,
                                from = from, to = to, current_only = current_only)
    .lcqc_export_rows(con, v2, aids)
  })
  #(outside the read: the archived files of the analyses with corrected plate numbers or a peak capacity)
  plate <- .lcqc_export_plate_inputs(db, d$a, d$results)
  by <- function(df) if (is.null(df) || !nrow(df)) list() else split(df, factor(df$analysis_id, levels = unique(df$analysis_id)))
  sp <- list(peaks = by(d$peaks), named = by(d$named), results = by(d$results), specs = by(d$specs),
             files = by(d$files))
  get <- function(k, id) { x <- sp[[k]][[as.character(id)]]; if (is.null(x)) NULL else x }
  analyses <- lapply(seq_len(nrow(d$a)), function(i) {
    a <- d$a[i, , drop = FALSE]
    id <- a$analysis_id
    .lcqc_export_analysis(a, peaks = get("peaks", id), named = get("named", id), results = get("results", id),
                          specs = get("specs", id), files = get("files", id), certs = d$certs,
                          plate = plate[[as.character(id)]])
  })
  metrics <- unique(d$results$metric)
  units <- c(as.list(.lcqc_export_peak_fields), as.list(.lcqc_export_units(metrics)))
  pin <- unique(unlist(lapply(plate, names)))
  if (length(pin)) units[pin] <- as.list(.lcqc_export_plate_units[pin])
  actor <- db$actor %||% lcqc_db_actor()
  list(schema = "lcqc-results", schema_version = 1L, exported_at = lcqc_now_utc(),
       exported_by = .lcqc_chr(actor$login), lcqc_version = .lcqc_version(), database_uid = .lcqc_chr(db$uid),
       units = units, analyses = analyses)
}

#The JSON-shaped list of one analysis.
.lcqc_export_analysis <- function(a, peaks, named, results, specs, files, certs, plate = NULL) {
  jv <- .lcqc_jv
  num <- function(x) if (is.null(x) || !length(x) || is.na(x[1])) NA else as.numeric(x[1])
  int <- function(x) if (is.null(x) || !length(x) || is.na(x[1])) NA else as.integer(x[1])
  res_obj <- function(r) .lcqc_json_obj(stats::setNames(lapply(r$value, num), r$metric))
  #peaks with their named peak and results
  pk <- list()
  if (!is.null(peaks)) {
    pres <- if (is.null(results)) NULL else results[results$peak_no > 0 & results$peak2_no == 0, , drop = FALSE]
    pk <- lapply(seq_len(nrow(peaks)), function(j) {
      p <- peaks[j, , drop = FALSE]
      nm <- if (is.null(named)) NULL else named[!is.na(named$peak_no) & named$peak_no == p$peak_no, , drop = FALSE]
      np <- if (is.null(nm) || !nrow(nm)) NULL else
        list(seq = int(nm$seq[1]), name = jv(nm$name[1]), lineage_uid = jv(nm$lineage_uid[1]), role = jv(nm$role[1]))
      r <- if (is.null(pres)) NULL else pres[pres$peak_no == p$peak_no, , drop = FALSE]
      list(peak_no = int(p$peak_no), vendor_name = jv(p$peak_name), named_peak = np, rt = num(p$rt),
           rt_start = num(p$rt_start), rt_end = num(p$rt_end), height = num(p$height), area = num(p$area),
           area_pct = num(p$area_pct), results = if (is.null(r)) .lcqc_json_obj() else res_obj(r))
    })
  }
  pairs <- list()
  colres <- .lcqc_json_obj()
  if (!is.null(results)) {
    pr <- results[results$peak2_no > 0, , drop = FALSE]
    if (nrow(pr)) {
      key <- paste(pr$peak_no, pr$peak2_no)
      pairs <- lapply(unique(key), function(k) {
        r <- pr[key == k, , drop = FALSE]
        list(peak_no = int(r$peak_no[1]), peak2_no = int(r$peak2_no[1]), results = res_obj(r))
      })
    }
    cr <- results[results$peak_no == 0 & results$peak2_no == 0, , drop = FALSE]
    if (nrow(cr)) colres <- res_obj(cr)
  }
  #(the values the corrected plate numbers and the peak capacity were calculated with, LCQC 1.5.2)
  if (length(plate)) colres <- c(colres, lapply(plate, num))
  lin_no <- function(lin) {
    if (is.null(named) || is.na(lin)) return(NA)
    k <- which(named$lineage_uid == lin)[1]
    if (is.na(k)) NA else int(named$peak_no[k])
  }
  sp <- list()
  if (!is.null(specs)) {
    sp <- lapply(seq_len(nrow(specs)), function(j) {
      s <- specs[j, , drop = FALSE]
      list(seq = int(s$seq), metric = jv(s$metric), scope = jv(s$scope), peak_lineage = jv(s$peak_lineage),
           peak2_lineage = jv(s$peak2_lineage), lower = num(s$spec_lower), upper = num(s$spec_upper),
           lower_incl = .lcqc_jl(s$lower_incl), upper_incl = .lcqc_jl(s$upper_incl), unit = jv(s$unit),
           decimals = int(s$decimals), value = num(s$value), value_printed = jv(s$value_printed),
           pass = .lcqc_jl(s$pass), problem = jv(s$problem), severity = jv(s$severity),
           peak_name = jv(s$peak_name), peak2_name = jv(s$peak2_name), peak_no = lin_no(s$peak_lineage),
           peak2_no = lin_no(s$peak2_lineage), limit_rule = jv(s$limit_rule))
    })
  }
  fl <- list(list(name = jv(a$file_name %|na|% paste0(a$uid, ".lcqc")), sha256 = jv(a$file_sha256), role = "analysis"))
  if (!is.null(files)) {
    fl <- c(fl, lapply(seq_len(nrow(files)), function(j) {
      list(name = jv(files$file_name[j]), sha256 = jv(files$sha256[j]), role = jv(files$role[j]))
    }))
  }
  cert <- NULL
  if (!is.null(certs) && nrow(certs)) {
    m <- certs[(!is.na(certs$analysis_id) & certs$analysis_id == a$analysis_id) |
                 (!is.na(certs$group_id) & !is.na(a$group_id) & certs$group_id == a$group_id), , drop = FALSE]
    if (nrow(m)) {
      m <- m[order(m$status != "issued", -m$revision, -xtfrm(m$issued_at)), , drop = FALSE]
      cert <- list(number = jv(m$number[1]), revision = int(m$revision[1]), status = jv(m$status[1]),
                   verification_code = jv(m$verify_code[1]))
    }
  }
  cond <- .lcqc_method_conditions_read(a$conditions_json)
  if (!length(cond)) {
    rf <- .lcqc_json_read(a$report_fields, simplify = FALSE)
    if (is.list(rf)) {
      rf <- rf[intersect(names(rf), .lcqc_method_conditions)]
      cond <- Filter(function(v) is.atomic(v) && length(v) == 1L, rf)
    }
  }
  flags <- .lcqc_json_read(a$flags, simplify = FALSE)
  tzk <- suppressWarnings(as.integer(a$injected_tz_known))
  list(analysis_uid = jv(a$uid), a_number = .lcqc_a_number(a$analysis_id), purpose = jv(a$purpose),
       current = isTRUE(as.logical(a$is_current)) && !isTRUE(as.logical(a$retested)),
       saved_at = jv(a$saved_at), injected_at = jv(a$injected_at),
       injected_tz_known = if (is.na(tzk)) NA else tzk == 1L,
       sample_name = jv(a$sample_name), sample_id = jv(a$sample_id), analyst = jv(a$analyst),
       instrument = jv(a$instrument), test_mix = list(name = jv(a$tm_name), lot_number = jv(a$tm_lot)),
       column = list(column_uid = jv(a$column_uid), serial = jv(a$serial), part_number = jv(a$part_number),
                     product_name = jv(a$product_name), lot_number = jv(a$lot_number), lot_uid = jv(a$lot_uid)),
       method = if (is.na(a$version_id)) NULL else
         list(name = jv(a$method_name), version_no = int(a$version_no), version_uid = jv(a$version_uid),
              settings_sha256 = jv(a$version_sha256)),
       batch = if (is.na(a$batch_id)) NULL else
         list(b_number = .lcqc_b_number(as.integer(a$batch_id)), batch_uid = jv(a$batch_uid)),
       group = if (is.na(a$group_id)) NULL else
         list(g_number = .lcqc_g_number(as.integer(a$group_id)), group_uid = jv(a$group_uid),
              injection_no = int(a$injection_no)),
       verdict = jv(a$verdict), verdict_source = jv(a$verdict_source), auto_verdict = jv(a$auto_verdict),
       spec_source = jv(a$spec_source), flags = if (length(flags)) as.list(unlist(flags)) else list(),
       conditions = .lcqc_json_obj(cond),
       column_dimensions = list(len_mm = num(a$length_mm), id_mm = num(a$id_mm), dp_um = num(a$particle_um)),
       peaks = pk, pairs = pairs, column_results = colres, specs = sp, files = fl, certificate = cert)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Writers
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#JSON (UTF-8, no BOM): 15 significant digits, null for missing values. Returns raw bytes.
.lcqc_export_json <- function(x) {
  txt <- jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", na = "null", digits = I(15), pretty = TRUE)
  charToRaw(enc2utf8(paste0(as.character(txt), "\n")))
}

#A number in the CSV: 15 significant digits, "" when missing.
.lcqc_csv_num <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  out <- rep("", length(x))
  ok <- is.finite(x)
  out[ok] <- sprintf("%.15g", x[ok])
  out
}

#The CSV rows (a data.frame of texts, columns .lcqc_export_csv_cols) of the export object.
.lcqc_export_csv_rows <- function(x) {
  txt <- function(v) if (is.null(v) || !length(v) || is.na(v[1])) "" else as.character(v[1])
  units <- x$units
  rows <- lapply(x$analyses, function(a) {
    fixed <- c(schema_version = as.character(x$schema_version), analysis_uid = txt(a$analysis_uid),
               a_number = txt(a$a_number), serial = txt(a$column$serial), part_number = txt(a$column$part_number),
               lot_number = txt(a$column$lot_number), method_name = txt(a$method$name),
               method_version = txt(a$method$version_no), batch_number = txt(a$batch$b_number),
               group_number = txt(a$group$g_number), injection_no = txt(a$group$injection_no),
               injected_at = txt(a$injected_at), saved_at = txt(a$saved_at), verdict = txt(a$verdict),
               verdict_source = txt(a$verdict_source))
    #the name and lineage of a peak number: the named peak of the current evaluation, else the vendor's name
    pno <- vapply(a$peaks, function(p) as.integer(p$peak_no), integer(1))
    pname <- function(no) {
      k <- match(no, pno)
      if (is.na(k)) return(c("", ""))
      p <- a$peaks[[k]]
      if (!is.null(p$named_peak)) c(txt(p$named_peak$name), txt(p$named_peak$lineage_uid)) else c(txt(p$vendor_name), "")
    }
    out <- list()
    one <- function(row_type, peak_no = NA, peak2_no = NA, peak_name = "", peak_lineage = "", peak2_name = "",
                    peak2_lineage = "", metric, value, unit, value_printed = "", lower = NA, upper = NA, pass = NA,
                    problem = "", severity = "") {
      n <- length(metric)
      if (!n) return(invisible(NULL))
      out[[length(out) + 1L]] <<- data.frame(
        row_type = row_type, peak_no = ifelse(is.na(peak_no), "", as.character(peak_no)),
        peak2_no = ifelse(is.na(peak2_no), "", as.character(peak2_no)), peak_name = peak_name,
        peak_lineage_uid = peak_lineage, peak2_name = peak2_name, peak2_lineage_uid = peak2_lineage, metric = metric,
        value = .lcqc_csv_num(value), unit = unit, value_printed = value_printed, spec_lower = .lcqc_csv_num(lower),
        spec_upper = .lcqc_csv_num(upper), pass = ifelse(is.na(pass), "", ifelse(pass, "true", "false")),
        problem = problem, severity = severity, stringsAsFactors = FALSE)
    }
    ures <- function(m) vapply(m, function(k) txt(units[[k]]), character(1))
    for (p in a$peaks) {
      nm <- pname(p$peak_no)
      f <- names(.lcqc_export_peak_fields)
      m <- c(f, names(p$results))
      v <- c(vapply(f, function(k) if (is.na(p[[k]])) NA_real_ else as.numeric(p[[k]]), numeric(1)),
             vapply(p$results, function(r) if (is.na(r)) NA_real_ else as.numeric(r), numeric(1)))
      one("peak", p$peak_no, NA, nm[1], nm[2], metric = m, value = v,
          unit = c(unname(.lcqc_export_peak_fields), ures(names(p$results))))
    }
    for (p in a$pairs) {
      n1 <- pname(p$peak_no)
      n2 <- pname(p$peak2_no)
      v <- vapply(p$results, function(r) if (is.na(r)) NA_real_ else as.numeric(r), numeric(1))
      one("pair", p$peak_no, p$peak2_no, n1[1], n1[2], n2[1], n2[2], metric = names(p$results), value = v,
          unit = ures(names(p$results)))
    }
    if (length(a$column_results)) {
      v <- vapply(a$column_results, function(r) if (is.na(r)) NA_real_ else as.numeric(r), numeric(1))
      one("column", metric = names(a$column_results), value = v, unit = ures(names(a$column_results)))
    }
    for (s in a$specs) {
      one("spec", s$peak_no, s$peak2_no, txt(s$peak_name), txt(s$peak_lineage), txt(s$peak2_name),
          txt(s$peak2_lineage), metric = txt(s$metric), value = if (is.na(s$value)) NA_real_ else s$value,
          unit = txt(s$unit), value_printed = txt(s$value_printed), lower = s$lower, upper = s$upper,
          pass = if (is.na(s$pass)) NA else s$pass, problem = txt(s$problem), severity = txt(s$severity))
    }
    if (!length(out)) return(NULL)
    r <- do.call(rbind, out)
    cbind(as.data.frame(as.list(fixed), stringsAsFactors = FALSE)[rep(1L, nrow(r)), , drop = FALSE], r,
          stringsAsFactors = FALSE)
  })
  rows <- rows[!vapply(rows, is.null, logical(1))]
  if (!length(rows)) {
    d <- as.data.frame(stats::setNames(rep(list(character()), length(.lcqc_export_csv_cols)), .lcqc_export_csv_cols),
                       stringsAsFactors = FALSE)
    return(d)
  }
  d <- do.call(rbind, rows)
  rownames(d) <- NULL
  d[, .lcqc_export_csv_cols, drop = FALSE]
}

#CSV text (RFC 4180, CRLF) of a data.frame of texts: a field is quoted when it holds the separator, a quote or a line
#end. Returns raw UTF-8 bytes (with a BOM when bom = TRUE).
.lcqc_csv_bytes <- function(d, sep = ",", bom = FALSE) {
  q <- function(v) {
    v <- enc2utf8(as.character(v))
    v[is.na(v)] <- ""
    need <- grepl(sep, v, fixed = TRUE) | grepl("[\"\r\n]", v)
    v[need] <- paste0("\"", gsub("\"", "\"\"", v[need], fixed = TRUE), "\"")
    v
  }
  lines <- paste(q(names(d)), collapse = sep)
  if (nrow(d)) lines <- c(lines, do.call(paste, c(lapply(d, q), sep = sep)))
  out <- charToRaw(enc2utf8(paste0(paste(lines, collapse = "\r\n"), "\r\n")))
  if (bom) c(as.raw(c(0xEF, 0xBB, 0xBF)), out) else out
}

.lcqc_export_csv <- function(x, sep = ",", bom = FALSE) .lcqc_csv_bytes(.lcqc_export_csv_rows(x), sep = sep, bom = bom)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Chromatograms as ANDI files (3.2)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#The chromatogram of an analysis file's content: signal = "raw" (the channel the analysis used as LCQC read it, in
#its retention-time window, before baseline correction and smoothing) or "processed" (LCQC's baseline-corrected and,
#when the settings smooth, smoothed signal). Returns list(chrom = data.frame(time, signal), source_file, detector,
#unit).
.lcqc_export_chrom <- function(ct, signal = c("raw", "processed")) {
  signal <- match.arg(signal)
  dir <- tempfile("lcqc_andi_")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  inp <- .lcqc_content_run_inputs(ct, dir)
  sa <- lcqc_step_args(inp$settings, "read", list(file = inp$file))
  rd <- .lcqc_run_quiet(function() .lcqc_engine_read(sa))$value
  md <- if (is.list(rd$raw$metadata)) rd$raw$metadata else list()
  det <- .lcqc_txt1(rd$used$chromatogram) %|na|% (.lcqc_txt1(md[["Detector"]]) %|na|% NA_character_)
  unit <- .lcqc_txt1(md[["Detector Unit"]])
  if (signal == "raw") {
    ch <- data.frame(time = rd$chrom[[1]], signal = rd$chrom[[2]])
  } else {
    run <- .lcqc_run_quiet(function() {
      lcqc_process(inp$file, inp$settings, column = inp$column, conditions = inp$conditions, blank = inp$blank,
                   steps = "baseline")
    })$value
    sm <- run$outputs$smooth
    bl <- run$outputs$baseline
    if (is.data.frame(sm) && "Smoothed_Signal" %in% names(sm)) {
      ch <- data.frame(time = sm$Time, signal = sm$Smoothed_Signal)
    } else if (is.data.frame(bl) && "Corrected_Signal" %in% names(bl)) {
      ch <- data.frame(time = bl$Time, signal = bl$Corrected_Signal)
    } else {
      stop("The processed signal could not be made.", call. = FALSE)
    }
  }
  list(chrom = ch, source_file = basename(inp$file), detector = det, unit = unit)
}

#A file name from a template "{a_number}_{serial}.cdf": fields of the analysis; characters a file name cannot hold
#replaced by "_".
.lcqc_export_file_name <- function(template, fields) {
  out <- template
  for (k in names(fields)) {
    v <- .lcqc_txt1(fields[[k]]) %|na|% (if (k == "serial") "unlinked" else "")
    out <- gsub(paste0("{", k, "}"), v, out, fixed = TRUE)
  }
  out <- gsub("[<>:\"/\\\\|?*[:cntrl:]]", "_", out)
  out <- trimws(out)
  if (!nzchar(out)) out <- "chromatogram.cdf"
  if (!grepl("\\.cdf$", out, ignore.case = TRUE)) out <- paste0(out, ".cdf")
  out
}

#' @title Export the chromatograms of analyses as ANDI files (.cdf)
#'
#' @description Writes the chromatogram of each analysis as an ANDI chromatography file (ASTM E1947,
#' \code{\link{lcqc_write_andi}}) with LCQC's final peak table: the peaks named by the named peaks of the current
#' evaluation (else by the vendor's name). The files go to a folder, or into one zip file.
#'
#' @details The signal is read again from the analysis file kept in the archive: \code{signal = "raw"} (default)
#' writes the channel the analysis used as LCQC read it (in the retention-time window of its settings), before
#' baseline correction and smoothing; \code{"processed"} writes LCQC's baseline-corrected (and smoothed) signal.
#' Peak times and areas are those stored for the analysis. The global attributes carry the sample name and ID, the
#' analyst, the injection time, the method name and version, the detector and the original file name. An analysis
#' whose file cannot be read is listed with its problem and the others are written.
#'
#' @param db An open database (\code{\link{lcqc_db_open}}).
#' @param ids The analyses (\code{analysis_id}s, uids or numbers such as \code{"A-000124"}).
#' @param dir The folder to write the files to (created when missing). \code{NULL}: a new temporary folder (or the
#' zip only, with \code{zip}).
#' @param zip The path of a zip file that receives the files (\code{NULL}: no zip).
#' @param signal \code{"raw"} (default) or \code{"processed"}.
#' @param name The file name template; \code{\{a_number\}}, \code{\{serial\}}, \code{\{sample_name\}},
#' \code{\{sample_id\}}, \code{\{analysis_uid\}}, \code{\{part_number\}} and \code{\{lot_number\}} are replaced. Names that
#' repeat get \code{_2}, \code{_3}, ... appended.
#'
#' @return A \code{data.frame} (the index) with one row per analysis: \code{analysis_id}, \code{a_number},
#' \code{serial}, \code{sample_name}, \code{file} (the file name; \code{NA} when not written), \code{path} (the full
#' path in the folder, \code{NA} when only zipped or not written), \code{n_points}, \code{n_peaks} and
#' \code{problem} (\code{NA} when written). With \code{zip}, the attribute \code{"zip"} holds its path.
#'
#' @seealso \code{\link{lcqc_write_andi}}, \code{\link{lcqc_db_export}}
#' @export
#'
#' @examples
#' \dontrun{
#' db <- lcqc_db_open("path/to/lcqc.sqlite")
#' idx <- lcqc_db_export_andi(db, c("A-000124", "A-000125"), zip = "chromatograms.zip")
#' idx[, c("a_number", "file", "problem")]
#' }
lcqc_db_export_andi <- function(db, ids, dir = NULL, zip = NULL, signal = c("raw", "processed"),
                                name = "{a_number}_{serial}.cdf") {
  .lcqc_need_db()
  signal <- match.arg(signal)
  if (!length(ids)) stop("Give the analyses to export ('ids').", call. = FALSE)
  rows <- lcqc_db_read(db, function(con) {
    DBI::dbExecute(con, "BEGIN")
    on.exit(try(DBI::dbExecute(con, "COMMIT"), silent = TRUE), add = TRUE)
    v2 <- isTRUE(.lcqc_con_schema(con) >= 2L)
    aids <- unique(vapply(as.list(ids), function(x) as.numeric(.lcqc_a_ref(con, x)), numeric(1)))
    .lcqc_export_rows(con, v2, aids)
  })
  keep_dir <- !is.null(dir)
  if (is.null(dir)) dir <- tempfile("lcqc_andi_export_")
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  a <- rows$a
  idx <- data.frame(analysis_id = a$analysis_id, a_number = .lcqc_a_number(a$analysis_id), serial = a$serial,
                    sample_name = a$sample_name, file = NA_character_, path = NA_character_, n_points = NA_integer_,
                    n_peaks = NA_integer_, problem = NA_character_, stringsAsFactors = FALSE)
  used <- character()
  for (i in seq_len(nrow(a))) {
    r <- a[i, , drop = FALSE]
    id <- r$analysis_id
    res <- tryCatch({
      f <- lcqc_db_analysis_file(db, id)
      ct <- lcqc_analysis_file_read(f)$content
      ch <- .lcqc_export_chrom(ct, signal)
      pk <- rows$peaks[rows$peaks$analysis_id == id, , drop = FALSE]
      if (nrow(pk)) {
        nm <- if (is.null(rows$named)) NULL else rows$named[rows$named$analysis_id == id & !is.na(rows$named$peak_no), ]
        k <- if (is.null(nm)) rep(NA_integer_, nrow(pk)) else match(pk$peak_no, nm$peak_no)
        pk$name <- ifelse(is.na(k), pk$peak_name, if (is.null(nm)) NA_character_ else nm$name[k])
      }
      fname <- .lcqc_export_file_name(name, list(a_number = .lcqc_a_number(id), serial = r$serial,
                                                 sample_name = r$sample_name, sample_id = r$sample_id,
                                                 analysis_uid = r$uid, part_number = r$part_number,
                                                 lot_number = r$lot_number))
      base <- sub("\\.cdf$", "", fname, ignore.case = TRUE)
      j <- 1L
      while (tolower(fname) %in% tolower(used)) {
        j <- j + 1L
        fname <- paste0(base, "_", j, ".cdf")
      }
      used <- c(used, fname)
      meth <- if (is.na(r$method_name)) .lcqc_txt1(r$a_method_name) else
        paste0(r$method_name, if (!is.na(r$version_no)) paste0(" v", r$version_no))
      path <- file.path(dir, fname)
      lcqc_write_andi(ch$chrom, path, peaks = if (nrow(pk)) pk else NULL,
                      meta = list(sample_name = r$sample_name, sample_id = r$sample_id, operator_name = r$analyst,
                                  injection_date_time_stamp = r$injected_at,
                                  experiment_title = paste(stats::na.omit(c(.lcqc_a_number(id), .lcqc_txt1(r$serial))),
                                                           collapse = " "),
                                  company_method_name = meth %|na|% "", sample_type = r$purpose,
                                  detector_name = ch$detector, detector_unit = ch$unit,
                                  source_file_reference = ch$source_file))
      list(file = fname, path = path, n_points = nrow(ch$chrom), n_peaks = nrow(pk), problem = NA_character_)
    }, error = function(e) list(file = NA_character_, path = NA_character_, n_points = NA_integer_,
                                n_peaks = NA_integer_, problem = conditionMessage(e)))
    idx$file[i] <- res$file
    idx$path[i] <- res$path
    idx$n_points[i] <- as.integer(res$n_points)
    idx$n_peaks[i] <- as.integer(res$n_peaks)
    idx$problem[i] <- res$problem
  }
  if (!is.null(zip)) {
    ok <- !is.na(idx$path)
    if (any(ok)) .lcqc_zip_store(zip, idx$path[ok], names = idx$file[ok])
    if (!keep_dir) {
      unlink(dir, recursive = TRUE)
      idx$path <- NA_character_
    }
    attr(idx, "zip") <- if (any(ok)) zip else NA_character_
  }
  idx
}
