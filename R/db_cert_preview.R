#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# CERTIFICATE PREVIEWS FOR THE APP (Phase 3 WP5, design/phase3_certificates_spec.md 5.3, 5.6, 6.3, 6.7): the
# watermarked preview of a request, of a column's current basis or of any payload, with a template replaced on the
# fly (the template editor), and the payload of an analysis file not yet saved (the Save dialog, tab 9 and the method
# editor). A preview is never numbered and carries no verification code.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# The chromatogram of the certificate figure from a results bundle: the baseline-corrected signal at full
# resolution, else the signal; data.frame(time, signal) or NULL (as .lcqc_cert_chrom() reads an archived file).
.lcqc_cert_chrom_bundle <- function(bundle) {
  x <- if (is.list(bundle)) bundle$chromatogram else NULL
  if (!is.data.frame(x) || !nrow(x) || !all(c("time", "signal") %in% names(x))) return(NULL)
  y <- if ("corrected" %in% names(x) && any(!is.na(x$corrected))) x$corrected else x$signal
  data.frame(time = as.numeric(x$time), signal = as.numeric(y))
}

# A payload made a preview: no number, issue time, verification code or hash; the lookup URL without them.
.lcqc_cert_unnumber <- function(p) {
  p$number <- NULL
  p$issued_at <- NULL
  p$verify_code <- NA_character_
  p$payload_sha256 <- NA_character_
  if (is.list(p$lookup)) {
    if (is.list(p$lookup$values)) p$lookup$values["number"] <- list(NULL)
    p$lookup$url <- .lcqc_cert_lookup_url(p, NA)
  }
  if (is.list(p$release)) {
    p$release["approved_at"] <- list(NULL)
  }
  p
}

# A template given to a preview, as list(layout, logo, images, version (the cert_template_version row or NULL)): a
# layout (list or JSON), a template read by lcqc_template_read(), or a template version of the database (id or uid).
.lcqc_cert_preview_template <- function(db, template) {
  if (is.null(template)) return(NULL)
  if (is.list(template) && !is.null(template$layout) && is.null(template$blocks)) {
    imgs <- if (length(template$images)) {
      stats::setNames(lapply(template$images, `[[`, "path"), vapply(template$images, `[[`, "", "sha256"))
    }
    return(list(layout = .lcqc_cert_layout(template$layout, kind = "column")$layout, logo = template$logo$path,
                images = imgs, version = NULL))
  }
  is_layout <- is.list(template) || (is.character(template) && length(template) == 1L && grepl("^\\s*\\{", template))
  if (is_layout) return(list(layout = .lcqc_cert_layout(template, kind = "column")$layout, version = NULL))
  tv <- lcqc_db_read(db, function(con) {
    id <- .lcqc_cert_tversion_ref(con, template)
    .lcqc_q(con, "SELECT v.*, t.name AS template_name, t.uid AS template_uid FROM cert_template_version v
                  JOIN cert_template t ON t.template_id = v.template_id WHERE v.tversion_id = ?", id)
  })
  list(layout = .lcqc_cert_layout(tv$layout_json, kind = "column")$layout, version = tv)
}

#' @title Preview a certificate from the database
#'
#' @description Draws the watermarked preview ("PREVIEW - NOT A CERTIFICATE") of a column certificate: of a pending
#' request, of a column's current basis (what a request would issue), or of a payload given (for example the payload
#' of an analysis not yet saved, \code{\link{lcqc_cert_payload_file}}), as a PDF or as one page image. The template
#' can be replaced by another one (the template editor's preview of a draft). A preview is never numbered and carries
#' no verification code or QR code value; nothing is written to the database.
#'
#' @param db An open database (\code{\link{lcqc_db_open}}); read-only is enough.
#' @param request A certificate request (id, uid or number), or \code{NULL}.
#' @param column Instead of \code{request}: a column (id or serial number) whose current basis is previewed.
#' @param basis With \code{column}: the analysis or replicate group to certify (\code{NULL}: the deciding one).
#' @param payload Instead of \code{request} and \code{column}: a payload (a \code{list} or its JSON).
#' @param lang The language of the preview (default: the template's default language).
#' @param file The file to write (default: a temporary file).
#' @param template \code{NULL} (the payload's template), a layout (a \code{list} or its JSON), a template read by
#' \code{\link{lcqc_template_read}} (with its logo and images) or a template version of the database (id or uid).
#' @param as \code{"pdf"} (every page) or \code{"png"} (one page, with the block boxes of
#' \code{\link{lcqc_cert_preview}}).
#' @param page,dpi For \code{"png"}: the page and the resolution.
#'
#' @return The file's path with the attributes \code{pages} (the number of pages), \code{lang}, and for
#' \code{"png"} \code{page}, \code{boxes} and \code{page_mm} as \code{\link{lcqc_cert_preview}} gives them. The payload
#' drawn is attribute \code{payload}.
#'
#' @details The chromatogram is the basis analysis's file from the archive (or the one a payload of
#' \code{\link{lcqc_cert_payload_file}} carries), the logo and images come from the archive (or the template file).
#' A request or a column that cannot give a payload is refused as \code{\link{lcqc_db_certificate_payload}} refuses it
#' (class \code{lcqc_cert_rules}).
#'
#' @seealso \code{\link{lcqc_cert_payload_file}}, \code{\link{lcqc_db_certificate_payload}},
#' \code{\link{lcqc_cert_preview}}
#' @export
lcqc_db_certificate_preview <- function(db, request = NULL, column = NULL, basis = NULL, payload = NULL, lang = NULL,
                                        file = NULL, template = NULL, as = c("pdf", "png"), page = 1L, dpi = 96) {
  .lcqc_need_db()
  as <- match.arg(as)
  chrom <- NULL
  if (!is.null(payload)) {
    chrom <- attr(payload, "chrom")
    if (is.character(payload)) payload <- jsonlite::fromJSON(payload, simplifyVector = FALSE)
  } else if (!is.null(request) || !is.null(column)) {
    payload <- lcqc_db_certificate_payload(db, request = request, column = column, basis = basis)
  } else {
    stop("Give a request, a column or a payload to preview.", call. = FALSE)
  }
  p <- .lcqc_cert_unnumber(payload)
  tp <- .lcqc_cert_preview_template(db, template)
  if (!is.null(tp)) {
    p$template$layout <- tp$layout
    if (!is.null(tp$version)) {
      p$template$uid <- tp$version$template_uid
      p$template$name <- tp$version$template_name
      p$template$version_uid <- tp$version$uid
      p$template$version_no <- as.integer(tp$version$version_no)
      p$template$logo_sha256 <- .lcqc_pl_txt(tp$version$logo_sha256)
    }
    p$labels <- .lcqc_cert_payload_labels(tp$layout)
    p$lookup$url_template <- if (nzchar(tp$layout$lookup$url %||% "")) tp$layout$lookup$url else NULL
    p$lookup$qr <- isTRUE(tp$layout$lookup$qr)
    p$lookup$print_url <- isTRUE(tp$layout$lookup$print_url)
    p$lookup$url <- .lcqc_cert_lookup_url(p, NA)
  }
  lay <- p$template$layout
  lang <- lang %||% (if (is.list(lay)) lay$languages$default) %||% "en"
  if (is.null(chrom) && !isTRUE(p$sample)) chrom <- .lcqc_cert_chrom(db, p$figure$analysis_file_sha256)
  # (an unsaved file without a chromatogram shows the "no chromatogram" box, never the synthetic sample trace)
  if (is.null(chrom) && isTRUE(p$preview_unsaved)) chrom <- data.frame(time = numeric(), signal = numeric())
  as_db <- .lcqc_cert_assets(db, p)
  on.exit(unlink(c(as_db$logo, unlist(as_db$images))), add = TRUE)
  logo <- if (!is.null(tp$logo)) tp$logo else as_db$logo
  images <- c(tp$images, as_db$images[setdiff(names(as_db$images), names(tp$images))])
  if (as == "pdf") {
    out <- file %||% tempfile("lcqc_preview_", fileext = ".pdf")
    # (through the dispatcher the records use, so that a test stand-in covers previews too)
    .lcqc_cert_render(p, out, lang, chrom = chrom, logo = logo, images = images, preview = TRUE)
    attr(out, "pages") <- tryCatch(.lcqc_pdf_pages(out), error = function(e) NA_integer_)
  } else {
    out <- lcqc_cert_preview(lay, payload = p, lang = lang, page = page, file = file, dpi = dpi, chrom = chrom,
                             logo = logo, images = images)
  }
  attr(out, "lang") <- lang
  attr(out, "payload") <- p
  out
}

#' @title The certificate payload of an analysis file not yet saved
#'
#' @description Builds the payload a certificate would carry if the analysis file were saved for the column now and
#' certified (the Save dialog's and tab 9's preview, the method editor's sample): the column, product and lot from
#' the database, the column's certificate template, and the test from the file's summary evaluated against the method
#' version's specifications, with the values in the version's certificate metrics. Nothing is written. Draw it with
#' \code{\link{lcqc_db_certificate_preview}} (\code{payload = }).
#'
#' @param db An open database (\code{\link{lcqc_db_open}}).
#' @param file The \code{.lcqc} file.
#' @param column The column (id or serial number) it would be saved for.
#' @param run_values The per-run values (\code{list(bp = )}), as for \code{\link{lcqc_db_record}}.
#' @param specs A specification set changed in the dialog, as for \code{\link{lcqc_db_record_check}}, or \code{NULL}.
#' @param langs The languages the certificate would be drawn in (default: the template's default language).
#' @param summary The file's summary when already at hand (\code{\link{lcqc_analysis_summary}}), or \code{NULL}.
#' @param method_version The method version (id or uid; default: the approved version of the product's default
#' method, as the Save dialog offers it).
#' @param instrument,test_mix,analyst What the dialog would save with the analysis (optional).
#'
#' @return A payload (a \code{list}, as \code{\link{lcqc_db_certificate_payload}} gives it) with
#' \code{sample = TRUE} and \code{preview_unsaved = TRUE}, without analysis or evaluation records (their uids,
#' numbers and hashes are \code{NULL}); the attributes \code{chrom} (the file's chromatogram), \code{langs} and
#' \code{evaluation} (identification, results, flags and automatic verdict).
#'
#' @details Refused (class \code{lcqc_cert_rules}, the rule rows in \code{$rules}) when the column has no method
#' version with specifications (code \code{"no_evaluation"}) or no approved template (\code{"no_template"}). The peak
#' values, decimals and specification rows are built as for a saved analysis, so that the preview shows what the
#' certificate will show once the file is saved.
#'
#' @seealso \code{\link{lcqc_db_certificate_preview}}, \code{\link{lcqc_db_record_check}}
#' @export
lcqc_cert_payload_file <- function(db, file, column, run_values = NULL, specs = NULL, langs = NULL, summary = NULL,
                                   method_version = NULL, instrument = NULL, test_mix = NULL, analyst = NULL) {
  .lcqc_need_db()
  if (missing(column) || is.null(column)) stop("Give the column the file would be saved for.", call. = FALSE)
  run_values <- .lcqc_run_values_in(run_values, na_ok = TRUE)
  fsha <- lcqc_sha256(path = file)
  rd <- .lcqc_read_for_record(file, summary)
  sm <- rd$summary
  bundle <- rd$bundle
  out <- lcqc_db_read(db, function(con) {
    DBI::dbExecute(con, "BEGIN")
    on.exit(try(DBI::dbExecute(con, "COMMIT"), silent = TRUE), add = TRUE)
    cid <- .lcqc_column_id(con, column)
    refuse <- function(rule, code) .lcqc_cert_refuse(.lcqc_cert_rule_rows(rule, code, "refuse"))
    col <- .lcqc_q(con, "SELECT c.column_id, c.uid, c.serial, c.status, c.packed_on, c.lot_id, c.product_id, p.part_number,
                                p.name AS product_name, p.phase, p.usp_class, p.length_mm, p.id_mm, p.particle_um, p.pore_A,
                                p.storage_solvent, p.line_id, p.default_method_id, pl.name AS line_name, l.lot_number,
                                l.status AS lot_status
                           FROM lc_column c JOIN product p ON p.product_id = c.product_id
                           LEFT JOIN product_line pl ON pl.line_id = p.line_id LEFT JOIN lot l ON l.lot_id = c.lot_id
                          WHERE c.column_id = ?", cid)
    vid <- if (!is.null(method_version)) .lcqc_version_ref(con, method_version) else {
      v <- .lcqc_q(con, "SELECT version_id FROM method_version WHERE method_id = ? AND status = 'approved'",
                   .lcqc_int(col$default_method_id))$version_id
      if (length(v)) v[1] else NA
    }
    if (is.na(vid)) refuse("basis", "no_evaluation")
    def <- .lcqc_method_def_con(con, vid)
    if (!nrow(def$specs)) refuse("basis", "no_evaluation")
    plan <- if (!is.null(specs)) .lcqc_spec_plan(def, specs, NA_character_, refuse_same = FALSE)
    if (!is.null(plan)) def$specs <- plan$applied
    ev <- .lcqc_eval_compute(con, sm, def, run_values %||% list(), run_ident = sm$ident %||% bundle$ident,
                             spec_json = if (!is.null(plan)) plan$sj)
    tv <- .lcqc_cert_template_for_con(con, cid, vid)
    if (is.null(tv)) refuse("template", "no_template")
    layout <- lcqc_template_validate(tv$layout_json, kind = "column")$layout
    meta <- .lcqc_cert_meta(con)
    v <- def$version
    cond <- def$conditions
    metrics <- list(plate = .lcqc_txt1(v$plate_metric) %|na|% "N_USP", plates_per = .lcqc_txt1(v$plates_per) %|na|% "column",
                    asym = .lcqc_txt1(v$asym_metric) %|na|% "Tf", res = .lcqc_txt1(v$res_metric) %|na|% "Rs_USP")

    # the specification rows as .lcqc_cert_spec_rows() reads them for a saved evaluation
    res <- ev$results
    sp <- NULL
    if (is.data.frame(res) && nrow(res)) {
      k <- match(res$spec_id, def$specs$spec_id)
      sp <- def$specs[k, , drop = FALSE]
      for (f in c("value", "value_printed", "limit_lower", "limit_upper", "pass", "problem", "detail")) {
        sp[[f]] <- if (f %in% names(res)) res[[f]] else NA
      }
      sp$pass <- suppressWarnings(as.integer(sp$pass))
      sp$spec_uid <- sp$uid
      pk_of <- function(id, f) def$peaks[[f]][match(id, def$peaks$peak_id)]
      for (s in c("", "2")) {
        id <- sp[[paste0("peak", s, "_id")]]
        sp[[paste0("peak", s, "_lineage")]] <- pk_of(id, "lineage_uid")
        sp[[paste0("peak", s, "_name")]] <- pk_of(id, "name")
        sp[[paste0("peak", s, "_name_ru")]] <- pk_of(id, "name_ru")
        sp[[paste0("peak", s, "_name_tr")]] <- pk_of(id, "name_tr")
      }
      sp <- sp[order(sp$seq, sp$spec_id), , drop = FALSE]
      rownames(sp) <- NULL
    }

    # the peak values as .lcqc_cert_peak_values() reads them for a saved analysis
    idt <- ev$ident
    mp <- def$peaks
    pk <- if (is.data.frame(idt) && nrow(idt)) {
      j <- match(idt$peak_id, mp$peak_id)
      data.frame(seq = mp$seq[j], peak_id = mp$peak_id[j], lineage_uid = mp$lineage_uid[j], role = mp$role[j],
                 name = mp$name[j], name_ru = mp$name_ru[j], name_tr = mp$name_tr[j], on_certificate = mp$on_certificate[j],
                 conc_text = mp$conc_text[j], peak_no = suppressWarnings(as.integer(idt$peak_no)), stringsAsFactors = FALSE)
    } else data.frame(seq = integer(), peak_id = integer(), lineage_uid = character(), role = character(), name = character(),
                      name_ru = character(), name_tr = character(), on_certificate = integer(), conc_text = character(),
                      peak_no = integer(), stringsAsFactors = FALSE)
    pk <- pk[order(pk$seq, pk$peak_id), , drop = FALSE]
    pt <- sm$peaks
    rs <- sm$results
    pcol <- function(f) {
      if (!is.data.frame(pt) || !nrow(pt) || !(f %in% names(pt))) return(rep(NA_real_, nrow(pk)))
      as.numeric(pt[[f]][match(pk$peak_no, pt$peak_no)])
    }
    pk$rt <- pcol("rt"); pk$area <- pcol("area"); pk$area_pct <- pcol("area_pct"); pk$height <- pcol("height")
    one <- function(m, p) {
      if (is.na(m) || is.na(p) || !is.data.frame(rs) || !nrow(rs)) return(NA_real_)
      x <- rs$value[rs$metric == m & rs$peak_no == p & rs$peak2_no == 0L]
      if (length(x)) as.numeric(x[1]) else NA_real_
    }
    pair <- function(m, a, b) {
      if (is.na(m) || is.na(a) || is.na(b) || a < 1 || !is.data.frame(rs) || !nrow(rs)) return(NA_real_)
      x <- rs$value[rs$metric == m & ((rs$peak_no == a & rs$peak2_no == b) | (rs$peak_no == b & rs$peak2_no == a))]
      if (length(x)) as.numeric(x[1]) else NA_real_
    }
    named <- pk$peak_no[!is.na(pk$peak_no)]
    nm_metric <- if (!is.na(metrics$plate)) sub("^N_", "Nm_", metrics$plate) else NA_character_
    pk$k <- vapply(pk$peak_no, function(p) one("k", p), 0)
    pk$N <- vapply(pk$peak_no, function(p) one(metrics$plate, p), 0)
    pk$Nm <- vapply(pk$peak_no, function(p) one(nm_metric, p), 0)
    if (!is.na(col$length_mm) && col$length_mm > 0) {
      miss <- is.na(pk$Nm) & !is.na(pk$N)
      pk$Nm[miss] <- pk$N[miss] / (col$length_mm / 1000)
    }
    pk$asym <- vapply(pk$peak_no, function(p) one(metrics$asym, p), 0)
    pk$Rs <- vapply(pk$peak_no, function(p) pair(metrics$res, p - 1L, p), 0)
    pk$alpha <- vapply(pk$peak_no, function(p) pair("alpha", p - 1L, p), 0)
    pk$Rs_named <- !is.na(pk$peak_no) & (pk$peak_no - 1L) %in% named

    dd <- layout$decimals
    spc <- if (!is.null(sp) && nrow(sp)) sp[sp$on_certificate %in% 1L, , drop = FALSE] else sp
    t0 <- pk$name[pk$role %in% "void"][1]
    peaks <- lapply(which(pk$on_certificate %in% 1L), function(i) {
      L <- pk$lineage_uid[i]
      dN <- .lcqc_cert_decimals(sp, metrics$plate, L, dd$N)
      list(seq = as.integer(pk$seq[i]), lineage = L, role = pk$role[i], found = !is.na(pk$peak_no[i]),
           peak_no = if (!is.na(pk$peak_no[i])) as.integer(pk$peak_no[i]),
           name = .lcqc_pl_names(pk$name[i], pk$name_ru[i], pk$name_tr[i]), conc = .lcqc_pl_txt(pk$conc_text[i]),
           rt = .lcqc_pl_value(pk$rt[i], .lcqc_cert_decimals(sp, "rt", L, dd$rt)),
           k = .lcqc_pl_value(pk$k[i], .lcqc_cert_decimals(sp, "k", L, dd$k)),
           N = .lcqc_pl_value(pk$N[i], dN),
           Nm = .lcqc_pl_value(pk$Nm[i], .lcqc_cert_decimals(sp, sub("^N_", "Nm_", metrics$plate), L, dN)),
           asym = .lcqc_pl_value(pk$asym[i], .lcqc_cert_decimals(sp, metrics$asym, L, dd$asym)),
           Rs = .lcqc_pl_value(pk$Rs[i], .lcqc_cert_decimals(sp, metrics$res, L, dd$Rs)),
           Rs_adjacent_named = isTRUE(pk$Rs_named[i]),
           alpha = .lcqc_pl_value(pk$alpha[i], .lcqc_cert_decimals(sp, "alpha", L, dd$alpha)),
           area = .lcqc_pl_value(pk$area[i], .lcqc_cert_decimals(sp, "area", L, 2L)),
           area_pct = .lcqc_pl_value(pk$area_pct[i], .lcqc_cert_decimals(sp, "area_pct", L, 2L)),
           height = .lcqc_pl_value(pk$height[i], .lcqc_cert_decimals(sp, "height", L, 2L)),
           rsd_rt = NULL, rsd_area = NULL)
    })
    specs_pl <- lapply(seq_len(if (is.null(spc)) 0L else nrow(spc)), function(i) {
      r <- spc[i, , drop = FALSE]
      det <- .lcqc_json_read(r$detail, simplify = FALSE)
      list(seq = as.integer(r$seq), uid = r$spec_uid, metric = r$metric, scope = r$scope,
           label = .lcqc_pl_names(r$label, r$label_ru, r$label_tr),
           peak = if (!is.na(r$peak_lineage)) list(lineage = r$peak_lineage, name = .lcqc_pl_names(r$peak_name, r$peak_name_ru, r$peak_name_tr)),
           peak2 = if (!is.na(r$peak2_lineage)) list(lineage = r$peak2_lineage, name = .lcqc_pl_names(r$peak2_name, r$peak2_name_ru, r$peak2_name_tr)),
           lower = .lcqc_pl_num(r$lower), upper = .lcqc_pl_num(r$upper),
           lower_incl = isTRUE(r$lower_incl == 1L), upper_incl = isTRUE(r$upper_incl == 1L),
           limit_lower = .lcqc_pl_num(r$limit_lower), limit_upper = .lcqc_pl_num(r$limit_upper),
           decimals = as.integer(r$decimals), unit = .lcqc_pl_txt(r$unit), rule = .lcqc_txt1(r$limit_rule) %|na|% "fixed",
           rule_b = .lcqc_pl_num(r$rule_b), n = .lcqc_pl_num(det$n), value = .lcqc_pl_num(r$value),
           printed = .lcqc_pl_txt(r$value_printed), pass = if (is.na(r$pass)) NULL else isTRUE(r$pass == 1L),
           severity = r$severity, problem = .lcqc_pl_txt(r$problem), detail = det)
    })

    bp <- .lcqc_num1(ev$run_values$bp)
    ins_id <- if (!is.null(instrument)) .lcqc_db_find_id(con, "instrument", instrument) else NA
    tm_id <- if (!is.null(test_mix)) .lcqc_db_find_id(con, "test_mix", test_mix) else NA
    ins <- if (!is.na(ins_id)) .lcqc_q(con, "SELECT name, model, serial_no, qualification_ref, qualified_until
                                              FROM instrument WHERE instrument_id = ?", ins_id) else NULL
    tm <- if (!is.na(tm_id)) .lcqc_q(con, "SELECT name, lot_number, expires_on FROM test_mix WHERE test_mix_id = ?", tm_id) else NULL
    m <- sm$meta %||% list()
    tz <- meta$company_tz
    test_date <- .lcqc_cert_day(.lcqc_txt1(m$injected_at), tz) %|na|% .lcqc_cert_day(.lcqc_txt1(m$saved_at), tz)
    an <- .lcqc_pl_txt(analyst)
    mm <- .lcqc_record_match(bundle$settings %||% rd$content$settings, m$settings_sha256 %||% NA_character_, v,
                             nrow(def$peaks) > 0)
    test <- list(
      seq = 1L,
      method = list(name = v$method_name, version_no = as.integer(v$version_no), uid = v$uid,
                    settings_sha256 = v$settings_sha256, match = isTRUE(mm == 1L)),
      metrics = metrics,
      t0_marker = if (!is.na(t0)) .lcqc_pl_names(t0, pk$name_ru[pk$role %in% "void"][1], pk$name_tr[pk$role %in% "void"][1]),
      analyses = list(list(uid = NULL, number = NULL, record_sha256 = NULL, file_sha256 = fsha, injection_no = NULL)),
      group = NULL,
      evaluation = list(uid = NULL, no = NULL, results_sha256 = ev$results_sha256),
      flags_acknowledged = list(),
      test_date = test_date, analyst = an,
      instrument = if (!is.null(ins) && nrow(ins)) list(name = ins$name, model = .lcqc_pl_txt(ins$model), serial_no = .lcqc_pl_txt(ins$serial_no),
                                                       qualification_ref = .lcqc_pl_txt(ins$qualification_ref),
                                                       qualified_until = .lcqc_pl_txt(ins$qualified_until)),
      test_mix = if (!is.null(tm) && nrow(tm)) list(name = tm$name, lot_number = tm$lot_number, expires_on = .lcqc_pl_txt(tm$expires_on)),
      conditions = list(mobile_phase = .lcqc_pl_txt(cond$mp), flow = .lcqc_pl_txt(cond$flow), temperature = .lcqc_pl_txt(cond$temp),
                        detection = .lcqc_pl_txt(cond$wl), injection_volume = .lcqc_pl_txt(cond$inj),
                        test_mix_text = .lcqc_pl_txt(cond$mix), sample = .lcqc_pl_txt(cond$sp)),
      injections = 1L,
      bp = list(value = .lcqc_pl_num(bp), printed = if (!is.na(bp)) .lcqc_spec_printed(bp, .lcqc_cert_decimals(sp, "bp", NA, 0L)),
                unit = .lcqc_txt1(cond$bp_unit) %|na|% "bar", corrected = isTRUE(as.logical(cond$bp_corrected))),
      peaks = peaks, specs = specs_pl)

    ids <- list(product_id = col$product_id, line_id = col$line_id, column_id = col$column_id, lot_id = col$lot_id,
                version_id = vid, instrument_id = ins_id, test_mix_id = tm_id)
    fields <- list()
    for (bl in layout$blocks) if (identical(bl$type, "field") && !is.null(bl$source)) fields[[bl$source]] <- .lcqc_cert_field_value(con, bl$source, ids)
    pl <- list(
      payload_version = 1L, kind = "column_certificate", sample = TRUE, preview_unsaved = TRUE, number = NULL,
      revision = 0L, supersedes = NULL, issued_at = NULL, company_tz = tz,
      template = list(uid = tv$template_uid, name = tv$template_name, version_uid = tv$uid,
                      version_no = as.integer(tv$version_no), logo_sha256 = .lcqc_pl_txt(tv$logo_sha256), layout = layout),
      labels = .lcqc_cert_payload_labels(layout),
      column = list(uid = col$uid, serial = col$serial, part_number = col$part_number, product_name = col$product_name,
                    line = .lcqc_pl_txt(col$line_name), phase = .lcqc_pl_txt(col$phase), usp_class = .lcqc_pl_txt(col$usp_class),
                    length_mm = .lcqc_pl_num(col$length_mm), id_mm = .lcqc_pl_num(col$id_mm),
                    particle_um = .lcqc_pl_num(col$particle_um), pore_A = .lcqc_pl_num(col$pore_A),
                    lot_number = .lcqc_pl_txt(col$lot_number), packed_on = .lcqc_pl_txt(col$packed_on),
                    storage_solvent = .lcqc_pl_txt(col$storage_solvent),
                    lot_block = if (identical(col$lot_status, "blocked")) list(status = "blocked")),
      tests = list(test),
      verdict = ev$auto_verdict,
      figure = list(analysis_file_sha256 = NULL, reference = NULL),
      release = list(analyst = an, requested_by = NULL, approved_by = NULL, approved_name = NULL, approved_title = NULL,
                     approved_at = NULL, self_approved = FALSE),
      deviation = NULL,
      retest_after_return = col$status %in% c("shipped", "returned"),
      order_ref = NULL,
      lookup = list(url_template = .lcqc_pl_txt(layout$lookup$url), qr = isTRUE(layout$lookup$qr),
                    print_url = isTRUE(layout$lookup$print_url),
                    values = list(serial = col$serial, part_number = col$part_number, lot = .lcqc_pl_txt(col$lot_number),
                                  number = NULL, revision = 0L, uid = col$uid)),
      fields = fields,
      software = list(lcqc_version = .lcqc_version(), r_version = R.version.string, db_uid = .lcqc_pl_txt(db$uid),
                      db_name = .lcqc_pl_txt(db$name)),
      verify_code = NA_character_, payload_sha256 = NA_character_)
    attr(pl, "langs") <- if (length(langs)) as.character(langs) else layout$languages$default
    attr(pl, "evaluation") <- list(version_id = .lcqc_id(vid), ident = ev$ident, results = ev$results, flags = ev$flags,
                                   auto_verdict = ev$auto_verdict, run_values = ev$run_values,
                                   spec_source = if (is.na(ev$spec_json)) "version" else "one_off")
    pl
  })
  attr(out, "chrom") <- .lcqc_cert_chrom_bundle(bundle)
  out
}
