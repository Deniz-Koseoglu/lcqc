#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# CERTIFICATE TEMPLATES WITHOUT A DATABASE (Phase 3 WP4, design/phase3_certificates_spec.md 5.3, decisions Q5 and Q6):
# the block-flow layout model of a certificate template, its validation (lcqc_template_validate()), the starting
# layouts LCQC ships (placeholders only: no company name, logo, address or branding of anyone), and template files
# (.lcqctemplate: the layout as UTF-8 JSON with its logo and images embedded and its SHA-256).
#
# A layout is a list (stored as JSON in cert_template_version.layout_json):
#   layout_version  1 (the version of this layout model; a newer one is refused)
#   kind            "column" | "lot"
#   page            size ("A4" only in 1.4.0), margins_mm [top, right, bottom, left], font_size, accent, fail_col,
#                   limit_col, header_repeat, footer = {form_number, number_rev_page, template_version, verify_line,
#                   url, software}
#   languages       default, allowed (codes of lcqc_db_codes()$cert_lang)
#   company         name {lang: text}, address {lang: [lines]}, phone, web, email (placeholders by default)
#   blocks          the ordered flow of blocks (.lcqc_cert_blocks): each with id, type, width ("full" | "half"; two
#                   consecutive half blocks share a row), keep_with_next, heading {lang: text} and its own settings
#   lookup          url (tokens of 5.7), qr (draw the QR code of the URL), print_url (print the URL in the footer)
#   deviation_print "ref" | "none"; retest_after_return_print TRUE/FALSE
#   decimals        rt, k, N, asym, Rs, alpha: digits of the peak table where no specification gives them
#   terms           {lang: {code of lcqc_labels(lang, "cert_term"): text}}: the fixed words, overridden per template
# The drawing code (R/cert_pdf.R) reads a validated layout only, so it never meets an unknown key or a missing default.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# The version of the layout model this LCQC writes and reads.
LCQC_LAYOUT_VERSION <- 1L
# The version of the .lcqctemplate file format.
LCQC_TEMPLATE_FILE_VERSION <- 1L

# The fields a column, conditions or lot block can list, and the columns of the peaks and specs tables (in the
# default order). Packing-material (sorbent) data is not among them: LCQC is for column QC only (Q9).
.lcqc_cert_column_fields <- c("product", "part_number", "serial", "lot", "dimensions", "particle_size", "pore_size",
                              "phase", "usp_class", "packing_date", "storage_solvent", "line")
.lcqc_cert_conditions_fields <- c("mobile_phase", "flow", "temperature", "detection", "injection_volume", "test_mix",
                                  "instrument", "test_date", "back_pressure", "method", "injections")
.lcqc_cert_lot_fields <- c("lot_number", "products", "manufactured_on", "n_tested")
.lcqc_cert_peak_cols <- c("no", "name", "rt", "k", "N", "N_per_m", "asym", "Rs", "alpha", "conc", "area", "area_pct",
                          "height")
.lcqc_cert_spec_cols <- c("parameter", "peak", "spec", "result", "conforms")
.lcqc_cert_lot_stat_cols <- c("metric", "peak", "stat", "n", "mean", "sd", "rsd", "min", "max", "spec", "conforms")
.lcqc_cert_lot_column_cols <- c("serial", "product", "test_date", "verdict", "number")
# The entities a field block can read, as '<entity>.<column>' (lot_property.<name> for a lot attribute).
.lcqc_cert_field_entities <- c("product", "line", "column", "lot", "lot_property", "method", "instrument", "test_mix")
# Tokens of a lookup URL (5.7) and of a text block.
.lcqc_cert_url_tokens <- c("serial", "part_number", "lot", "number", "revision", "verify", "uid")
.lcqc_cert_text_tokens <- c("serial", "part_number", "lot", "number", "revision", "test_date", "product", "verify")
# The standard statements of the default text block (codes of lcqc_labels(lang, "cert_term")).
.lcqc_cert_statement_terms <- c("decision_rule", "relates_only", "conditions_note")

# The block types: the template kinds they belong to, whether one is required / allowed once, and their own settings
# with defaults (NULL = no default). The common settings (id, type, width, keep_with_next, heading) are not listed.
.lcqc_cert_blocks <- function() {
  list(
    header = list(kinds = c("column", "lot"), required = TRUE, once = TRUE,
                  opts = list(logo = "left", title = NULL, show_company = TRUE)),
    column = list(kinds = "column", once = FALSE, opts = list(fields = .lcqc_cert_column_fields[1:11])),
    conditions = list(kinds = "column", once = FALSE, opts = list(fields = .lcqc_cert_conditions_fields)),
    lot = list(kinds = "lot", once = FALSE, opts = list(fields = .lcqc_cert_lot_fields)),
    chromatogram = list(kinds = c("column", "lot"), once = FALSE,
                        opts = list(height_mm = 70, label_peaks = "name", x_range = "auto", reference_overlay = FALSE,
                                    caption = TRUE)),
    peaks = list(kinds = "column", once = FALSE,
                 opts = list(columns = c("no", "name", "rt", "k", "N", "asym", "Rs"), labels = list(),
                             rsd_block = TRUE)),
    specs = list(kinds = "column", required = TRUE, once = TRUE,
                 opts = list(columns = .lcqc_cert_spec_cols, labels = list(), print_rule_basis = FALSE)),
    lot_stats = list(kinds = "lot", required = TRUE, once = TRUE,
                     opts = list(columns = .lcqc_cert_lot_stat_cols, labels = list())),
    lot_columns = list(kinds = "lot", once = TRUE, opts = list(columns = .lcqc_cert_lot_column_cols, labels = list())),
    result = list(kinds = c("column", "lot"), required = TRUE, once = TRUE, opts = list()),
    text = list(kinds = c("column", "lot"), once = FALSE, opts = list(text = NULL, terms = NULL)),
    field = list(kinds = c("column", "lot"), once = FALSE, opts = list(label = NULL, source = NULL)),
    image = list(kinds = c("column", "lot"), once = FALSE,
                 opts = list(sha256 = NULL, width_mm = 30, height_mm = 15, align = "left")),
    release = list(kinds = c("column", "lot"), required = TRUE, once = TRUE,
                   opts = list(signature_lines = FALSE, show_analyst = TRUE)),
    qr = list(kinds = c("column", "lot"), once = TRUE, opts = list(size_mm = 22, with_url = TRUE)),
    spacer = list(kinds = c("column", "lot"), once = FALSE, opts = list(height_mm = 5)),
    page_break = list(kinds = c("column", "lot"), once = FALSE, opts = list())
  )
}

# The placeholder texts of a new template (Q5): the manufacturer replaces them before approving.
.lcqc_cert_placeholder_company <- function() {
  lab <- function(l, k) lcqc_labels(l, "cert_term")[[k]]
  langs <- c("en", "ru", "tr")
  list(name = stats::setNames(lapply(langs, lab, k = "placeholder_company"), langs),
       address = stats::setNames(lapply(langs, function(l) c(lab(l, "placeholder_address1"),
                                                            lab(l, "placeholder_address2"))), langs),
       phone = "+00 000 000 0000", web = "www.example.com", email = "qc@example.com")
}

# The default layout settings other than the blocks.
.lcqc_cert_layout_defaults <- function(kind = "column") {
  list(layout_version = LCQC_LAYOUT_VERSION, kind = kind,
       page = list(size = "A4", margins_mm = c(15, 15, 15, 15), font_size = 9, accent = "#4A6A8A", fail_col = "#8B0000",
                   limit_col = "#4A6A8A", header_repeat = TRUE,
                   footer = list(form_number = "", number_rev_page = TRUE, template_version = TRUE, verify_line = TRUE,
                                 url = TRUE, software = TRUE)),
       languages = list(default = "en", allowed = c("en", "ru", "tr", "en+ru", "en+tr")),
       company = .lcqc_cert_placeholder_company(),
       blocks = list(),
       lookup = list(url = "", qr = TRUE, print_url = TRUE),
       deviation_print = "ref", retest_after_return_print = TRUE,
       decimals = list(rt = 3L, k = 2L, N = 0L, asym = 2L, Rs = 2L, alpha = 2L),
       terms = list())
}

#' @title Starting layouts of certificate templates
#'
#' @description Returns one of the layouts LCQC ships as a starting point for a manufacturer's own certificate
#' template. They hold placeholders only (company name, address, contact data, form number and a logo box): every
#' manufacturer replaces them with its own and saves its own templates.
#'
#' @param style \code{"compact"} (one page: header, column and test conditions side by side, chromatogram, peak and
#' specification tables, result, statements, release and QR code), \code{"detailed"} (the same with a taller
#' chromatogram, every peak column and a page for the statements) or \code{"bilingual"} (the compact layout printed in
#' two languages side by side, English with Russian by default).
#' @param kind \code{"column"} (column test certificate) or \code{"lot"} (lot certificate, LCQC 1.4.1).
#'
#' @return A layout (a \code{list}), already validated by \code{\link{lcqc_template_validate}}.
#'
#' @seealso \code{\link{lcqc_template_validate}}, \code{\link{lcqc_template_write}}, \code{\link{lcqc_db_template_save}}
#' @export
#'
#' @examples
#' l <- lcqc_template_layout("compact")
#' vapply(l$blocks, `[[`, "", "type")
lcqc_template_layout <- function(style = c("compact", "detailed", "bilingual"), kind = c("column", "lot")) {
  style <- match.arg(style)
  kind <- match.arg(kind)
  b <- function(type, width = "full", ...) c(list(type = type, width = width), list(...))
  blocks <- if (kind == "lot") {
    list(b("header"), b("lot"), b("lot_stats"), b("lot_columns"), b("result"), b("text", terms = .lcqc_cert_statement_terms),
         b("release", "half"), b("qr", "half"))
  } else if (style == "detailed") {
    list(b("header"), b("column", "half"), b("conditions", "half"), b("chromatogram", height_mm = 95),
         b("peaks", columns = c("no", "name", "rt", "k", "N", "N_per_m", "asym", "Rs", "alpha", "conc")),
         b("specs", keep_with_next = TRUE), b("result"), b("release", "half"), b("qr", "half"), b("page_break"),
         b("text", terms = .lcqc_cert_statement_terms))
  } else {
    # (one A4 page with a four-peak test mix in every language, Russian the longest: 8 pt, 10/12 mm margins, the
    # main fields, a 40 mm chromatogram)
    list(b("header"), b("column", "half", fields = .lcqc_cert_column_fields[1:9]),
         b("conditions", "half", fields = c("mobile_phase", "flow", "temperature", "detection", "injection_volume",
                                            "test_mix", "test_date", "back_pressure", "method")),
         b("chromatogram", height_mm = 40), b("peaks"), b("specs"), b("result"),
         b("text", terms = .lcqc_cert_statement_terms), b("release", "half"), b("qr", "half", size_mm = 18))
  }
  l <- .lcqc_cert_layout_defaults(kind)
  if (kind == "column" && style != "detailed") {
    l$page$font_size <- 8
    l$page$margins_mm <- c(10, 12, 10, 12)
  }
  l$blocks <- blocks
  if (style == "bilingual") l$languages <- list(default = "en+ru", allowed = c("en+ru", "en+tr", "en", "ru", "tr"))
  v <- lcqc_template_validate(l, kind = kind)
  v$layout
}

# A problem of a layout: one row of the problem table.
.lcqc_tpl_problem <- function(code, severity, block = NA_integer_, field = NA_character_, message) {
  data.frame(code = code, severity = severity, block = as.integer(block), field = as.character(field),
             message = message, stringsAsFactors = FALSE)
}

# A setting given as a language list {en: ..., ru: ...} (or one text for every language): a named list by language
# code (en, ru, tr), each a character vector. NULL stays NULL.
.lcqc_tpl_langtext <- function(x) {
  if (is.null(x) || !length(x)) return(NULL)
  if (is.character(x) && is.null(names(x))) return(list(en = enc2utf8(x)))
  x <- as.list(x)
  if (is.null(names(x)) || any(!nzchar(names(x)))) return(NA)
  out <- lapply(x, function(v) if (is.null(v)) character() else enc2utf8(as.character(unlist(v))))
  out[vapply(out, length, 1L) > 0L]
}

# The single languages of a list of rendition codes ("en+ru" -> "en", "ru").
.lcqc_cert_single_langs <- function(langs) unique(unlist(strsplit(as.character(langs), "+", fixed = TRUE)))

# A colour #RRGGBB?
.lcqc_is_colour <- function(x) is.character(x) && length(x) == 1L && !is.na(x) && grepl("^#[0-9A-Fa-f]{6}$", x)

#' @title Check a certificate template layout
#'
#' @description Checks the layout of a certificate template (the block flow of design/phase3_certificates_spec.md
#' 5.3), fills in every default, and lists the problems. A layout with errors cannot be drawn and cannot be
#' approved.
#'
#' @param layout The layout: a \code{list} or its JSON text. An empty layout (\code{list()} or \code{"{}"}) is
#' completed into the compact starting layout of \code{\link{lcqc_template_layout}}.
#' @param kind \code{"column"} or \code{"lot"}; by default the layout's own \code{kind} (else \code{"column"}).
#'
#' @return A \code{list} with \code{layout} (the layout with every default filled in, unknown keys removed, and an
#' \code{id} for every block), \code{problems} (a \code{data.frame} with \code{code}, \code{severity}
#' (\code{"error"} or \code{"warning"}), \code{block} (the block's position, \code{NA} for the page), \code{field} and
#' \code{message}) and \code{ok} (\code{TRUE} when there is no error).
#'
#' @details Errors: a layout that is not an object or of a newer layout version (\code{layout_version}), a page size
#' other than A4 (\code{page_size}: Letter comes with LCQC 1.4.1), an unknown block type (\code{unknown_block}), a
#' block of the other template kind (\code{block_kind}), a required block missing (\code{missing_block}: \code{header},
#' \code{result} and \code{release}, and \code{specs} on column certificates or \code{lot_stats} on lot certificates)
#' or given twice (\code{duplicate_block}), an unknown field or column (\code{unknown_field}, \code{unknown_column}),
#' a value out of range (\code{bad_value}), an unknown language (\code{lang_unknown}), a default language not among the
#' allowed ones (\code{lang_default}), a text block without English text (\code{text_missing_en}), a field block
#' without a valid source (\code{field_source}), an image block without an archived image (\code{image_missing}), a
#' lookup URL that is not http(s) or names an unknown token (\code{url_scheme}, \code{url_token}).
#'
#' Warnings: an unknown key (removed, \code{unknown_key}), a text missing in an allowed language (it falls back to
#' English, \code{text_missing}), a reference overlay asked for (LCQC 1.4.1; drawn without it,
#' \code{reference_overlay}), a QR block without a lookup URL (nothing is drawn, \code{qr_no_url}), a URL longer
#' than a version-10 QR code holds (\code{url_long}), and placeholder company data (\code{placeholder}): the
#' placeholders LCQC ships must be replaced before a template is approved.
#'
#' @seealso \code{\link{lcqc_template_layout}}, \code{\link{lcqc_db_template_save}}
#' @export
#'
#' @examples
#' v <- lcqc_template_validate(list(blocks = list(list(type = "header"), list(type = "nonsense"))))
#' v$problems[, c("code", "severity")]
lcqc_template_validate <- function(layout, kind = NULL) {
  probs <- list()
  add <- function(code, severity, message, block = NA_integer_, field = NA_character_) {
    probs[[length(probs) + 1L]] <<- .lcqc_tpl_problem(code, severity, block, field, message)
  }
  finish <- function(l) {
    p <- if (length(probs)) do.call(rbind, probs) else .lcqc_tpl_problem(character(), character(), integer(),
                                                                         character(), character())
    rownames(p) <- NULL
    list(layout = l, problems = p, ok = !any(p$severity == "error"))
  }
  if (is.character(layout) && length(layout) == 1L) {
    layout <- tryCatch(jsonlite::fromJSON(layout, simplifyVector = FALSE), error = function(e) e)
    if (inherits(layout, "error")) {
      add("not_object", "error", paste0("The layout is not valid JSON: ", conditionMessage(layout)))
      return(finish(NULL))
    }
  }
  if (is.null(layout)) layout <- list()
  if (!is.list(layout) || (length(layout) && is.null(names(layout)))) {
    add("not_object", "error", "The layout must be an object (a named list).")
    return(finish(NULL))
  }
  lv <- suppressWarnings(as.integer(.lcqc_num1(layout$layout_version)))
  if (!is.na(lv) && lv > LCQC_LAYOUT_VERSION) {
    add("layout_version", "error", paste0("The layout was made by a newer LCQC (layout version ", lv, ")."))
    return(finish(NULL))
  }
  kind <- .lcqc_txt1(kind) %|na|% (.lcqc_txt1(layout$kind) %|na|% "column")
  if (!kind %in% c("column", "lot")) {
    add("bad_value", "error", "The template kind must be \"column\" or \"lot\".", field = "kind")
    kind <- "column"
  }
  def <- .lcqc_cert_layout_defaults(kind)
  if (!length(layout$blocks)) layout$blocks <- lcqc_template_layout("compact", kind)$blocks
  known <- names(def)
  for (k in setdiff(names(layout), c(known, "evaluation_print"))) {
    add("unknown_key", "warning", paste0("Unknown setting '", k, "' removed."), field = k)
  }
  # (evaluation_print of the spec draft: the evaluation's cause and reason are not printed, so a one-off
  # specification stays a mark inside LCQC, Q4; the key is accepted and dropped)
  out <- def
  out$kind <- kind
  num_in <- function(x, lo, hi, field, default, block = NA_integer_, whole = FALSE) {
    if (is.null(x) || !length(x)) return(default)
    v <- suppressWarnings(as.numeric(unlist(x)[1]))
    if (is.na(v) || v < lo || v > hi || (whole && v != round(v))) {
      add("bad_value", "error", paste0("'", field, "' must be a number from ", lo, " to ", hi, "."), block, field)
      return(default)
    }
    if (whole) as.integer(v) else v
  }
  lgl_in <- function(x, field, default, block = NA_integer_) {
    if (is.null(x) || !length(x)) return(default)
    v <- unlist(x)[1]
    if (is.logical(v) && !is.na(v)) return(v)
    if (is.numeric(v) && v %in% c(0, 1)) return(as.logical(v))
    add("bad_value", "error", paste0("'", field, "' must be TRUE or FALSE."), block, field)
    default
  }
  chr_in <- function(x, choices, field, default, block = NA_integer_) {
    if (is.null(x) || !length(x)) return(default)
    v <- as.character(unlist(x)[1])
    if (!is.null(choices) && !(v %in% choices)) {
      add("bad_value", "error", paste0("'", field, "' must be one of ", paste(choices, collapse = ", "), "."), block, field)
      return(default)
    }
    enc2utf8(v)
  }

  # page
  pg <- layout$page
  if (!is.null(pg) && !is.list(pg)) { add("bad_value", "error", "'page' must be an object.", field = "page"); pg <- list() }
  pg <- pg %||% list()
  for (k in setdiff(names(pg), names(def$page))) add("unknown_key", "warning", paste0("Unknown page setting '", k, "' removed."), field = paste0("page.", k))
  size <- .lcqc_txt1(pg$size) %|na|% "A4"
  if (!identical(toupper(size), "A4")) {
    add("page_size", "error", paste0("Page size ", size, " is not available yet: LCQC 1.4.0 prints on A4 (Letter comes with 1.4.1)."),
        field = "page.size")
  }
  out$page$size <- "A4"
  if (!is.null(pg$margins_mm)) {
    m <- suppressWarnings(as.numeric(unlist(pg$margins_mm)))
    if (length(m) == 1L) m <- rep(m, 4)
    if (length(m) != 4L || anyNA(m) || any(m < 5 | m > 40)) {
      add("bad_value", "error", "'page.margins_mm' must be four numbers from 5 to 40 (top, right, bottom, left).",
          field = "page.margins_mm")
    } else out$page$margins_mm <- m
  }
  out$page$font_size <- num_in(pg$font_size, 7, 12, "page.font_size", def$page$font_size)
  for (k in c("accent", "fail_col", "limit_col")) {
    if (!is.null(pg[[k]])) {
      if (.lcqc_is_colour(.lcqc_txt1(pg[[k]]))) out$page[[k]] <- toupper(.lcqc_txt1(pg[[k]]))
      else add("bad_value", "error", paste0("'page.", k, "' must be a colour #RRGGBB."), field = paste0("page.", k))
    }
  }
  out$page$header_repeat <- lgl_in(pg$header_repeat, "page.header_repeat", TRUE)
  ft <- pg$footer %||% list()
  if (!is.list(ft)) ft <- list()
  for (k in setdiff(names(ft), names(def$page$footer))) add("unknown_key", "warning", paste0("Unknown footer setting '", k, "' removed."), field = paste0("page.footer.", k))
  out$page$footer$form_number <- .lcqc_clean_text(.lcqc_txt1(ft$form_number)) %|na|% ""
  for (k in c("number_rev_page", "template_version", "verify_line", "url", "software")) {
    out$page$footer[[k]] <- lgl_in(ft[[k]], paste0("page.footer.", k), def$page$footer[[k]])
  }
  # (the number, revision and page and the verification line are what identifies a certificate: always printed)
  out$page$footer$number_rev_page <- TRUE
  out$page$footer$verify_line <- TRUE

  # languages
  codes <- lcqc_db_codes()$cert_lang
  lg <- layout$languages %||% list()
  allowed <- if (is.null(lg$allowed)) def$languages$allowed else unique(as.character(unlist(lg$allowed)))
  bad <- setdiff(allowed, codes)
  if (length(bad)) add("lang_unknown", "error", paste0("Unknown language(s): ", paste(bad, collapse = ", "), "."), field = "languages.allowed")
  allowed <- intersect(allowed, codes)
  if (!length(allowed)) allowed <- "en"
  dl <- .lcqc_txt1(lg$default) %|na|% allowed[1]
  if (!dl %in% allowed) {
    add("lang_default", "error", paste0("The default language ", dl, " is not among the allowed ones."), field = "languages.default")
    dl <- allowed[1]
  }
  out$languages <- list(default = dl, allowed = allowed)
  singles <- .lcqc_cert_single_langs(allowed)
  check_langs <- function(txt, what, block = NA_integer_, field = NA_character_, need_en = FALSE) {
    if (is.null(txt)) return(invisible(NULL))
    if (identical(txt, NA)) {
      add("bad_value", "error", paste0(what, ": give the text per language (en, ru, tr)."), block, field)
      return(invisible(NULL))
    }
    unk <- setdiff(names(txt), c("en", "ru", "tr"))
    if (length(unk)) add("lang_unknown", "error", paste0(what, ": unknown language(s) ", paste(unk, collapse = ", "), "."), block, field)
    if (need_en && is.null(txt$en)) {
      add("text_missing_en", "error", paste0(what, ": the English text is missing (it is the fallback of every language)."), block, field)
    }
    miss <- setdiff(singles, names(txt))
    if (length(miss) && !is.null(txt$en)) {
      add("text_missing", "warning", paste0(what, ": no text in ", paste(miss, collapse = ", "), " (English is printed instead)."), block, field)
    }
    invisible(NULL)
  }

  # company
  co <- layout$company %||% list()
  if (!is.list(co)) co <- list()
  for (k in setdiff(names(co), c(names(def$company), "logo_sha256"))) add("unknown_key", "warning", paste0("Unknown company setting '", k, "' removed."), field = paste0("company.", k))
  if (!is.null(co$name)) {
    nm <- .lcqc_tpl_langtext(co$name)
    check_langs(nm, "Company name", field = "company.name", need_en = TRUE)
    if (!identical(nm, NA)) out$company$name <- lapply(nm, function(v) v[1])
  }
  if (!is.null(co$address)) {
    ad <- .lcqc_tpl_langtext(co$address)
    check_langs(ad, "Company address", field = "company.address", need_en = TRUE)
    if (!identical(ad, NA)) out$company$address <- ad
  }
  for (k in c("phone", "web", "email")) if (!is.null(co[[k]])) out$company[[k]] <- .lcqc_clean_text(.lcqc_txt1(co[[k]])) %|na|% ""
  ph <- .lcqc_cert_placeholder_company()
  if (any(unlist(out$company$name) %in% unlist(ph$name)) || any(unlist(out$company$address) %in% unlist(ph$address))) {
    add("placeholder", "warning", "The company name or address is still the placeholder LCQC ships: replace it with your own.",
        field = "company")
  }

  # blocks
  types <- .lcqc_cert_blocks()
  bl <- layout$blocks
  if (!is.list(bl)) { add("bad_value", "error", "'blocks' must be a list of blocks.", field = "blocks"); bl <- list() }
  blocks <- list()
  ids <- character()
  for (i in seq_along(bl)) {
    x <- bl[[i]]
    if (!is.list(x) || is.null(names(x))) { add("bad_value", "error", "A block must be an object.", i); next }
    ty <- .lcqc_txt1(x$type)
    if (is.na(ty) || is.null(types[[ty]])) {
      add("unknown_block", "error", paste0("Unknown block type '", ty %|na|% "", "'."), i, "type")
      next
    }
    t <- types[[ty]]
    if (!kind %in% t$kinds) {
      add("block_kind", "error", paste0("A ", ty, " block belongs to a ", paste(t$kinds, collapse = "/"), " certificate, not a ", kind, " certificate."), i, "type")
      next
    }
    common <- c("id", "type", "width", "keep_with_next", "heading")
    extra <- if (ty == "image") "file" else character()
    for (k in setdiff(names(x), c(common, names(t$opts), extra))) {
      add("unknown_key", "warning", paste0("Unknown setting '", k, "' of the ", ty, " block removed."), i, k)
    }
    id <- .lcqc_txt1(x$id)
    if (is.na(id) || id %in% ids || !grepl("^[A-Za-z0-9_-]{1,40}$", id)) id <- NA_character_
    o <- list(id = id, type = ty, width = chr_in(x$width, c("full", "half"), "width", "full", i),
              keep_with_next = lgl_in(x$keep_with_next, "keep_with_next", FALSE, i))
    if (ty == "page_break") o$width <- "full"
    if (!is.null(x$heading)) {
      h <- .lcqc_tpl_langtext(x$heading)
      check_langs(h, paste0("The heading of the ", ty, " block"), i, "heading", need_en = TRUE)
      o$heading <- if (identical(h, NA)) NULL else lapply(h, function(v) v[1])
    } else o["heading"] <- list(NULL)
    for (k in names(t$opts)) o[k] <- list(t$opts[[k]])
    pick <- function(k, allowed, what) {
      if (is.null(x[[k]])) return(invisible(NULL))
      v <- unique(as.character(unlist(x[[k]])))
      bad <- setdiff(v, allowed)
      if (length(bad)) add(what, "error", paste0("Unknown ", sub("unknown_", "", what), "(s) of the ", ty, " block: ", paste(bad, collapse = ", "), "."), i, k)
      o[[k]] <<- intersect(v, allowed)
    }
    lab_in <- function(allowed) {
      if (is.null(x$labels) || !length(x$labels)) return(invisible(NULL))
      lb <- x$labels
      if (!is.list(lb) || is.null(names(lb))) { add("bad_value", "error", "'labels' must name columns.", i, "labels"); return(invisible(NULL)) }
      bad <- setdiff(names(lb), allowed)
      if (length(bad)) add("unknown_column", "error", paste0("Labels of unknown column(s): ", paste(bad, collapse = ", "), "."), i, "labels")
      res <- list()
      for (k in intersect(names(lb), allowed)) {
        tx <- .lcqc_tpl_langtext(lb[[k]])
        check_langs(tx, paste0("The label of column ", k), i, "labels")
        if (!identical(tx, NA) && !is.null(tx)) res[[k]] <- lapply(tx, function(v) v[1])
      }
      o$labels <<- res
    }
    switch(ty,
      header = {
        o$logo <- chr_in(x$logo, c("left", "right", "none"), "logo", "left", i)
        if (!is.null(x$title)) {
          tt <- .lcqc_tpl_langtext(x$title)
          check_langs(tt, "The title", i, "title", need_en = TRUE)
          o$title <- if (identical(tt, NA)) NULL else lapply(tt, function(v) v[1])
        }
        o$show_company <- lgl_in(x$show_company, "show_company", TRUE, i)
      },
      column = pick("fields", .lcqc_cert_column_fields, "unknown_field"),
      conditions = pick("fields", .lcqc_cert_conditions_fields, "unknown_field"),
      lot = pick("fields", .lcqc_cert_lot_fields, "unknown_field"),
      chromatogram = {
        o$height_mm <- num_in(x$height_mm, 30, 150, "height_mm", 70, i)
        o$label_peaks <- chr_in(x$label_peaks, c("name", "number", "none"), "label_peaks", "name", i)
        o$x_range <- chr_in(x$x_range, c("auto", "method"), "x_range", "auto", i)
        o$caption <- lgl_in(x$caption, "caption", TRUE, i)
        if (isTRUE(lgl_in(x$reference_overlay, "reference_overlay", FALSE, i))) {
          add("reference_overlay", "warning", "The reference overlay comes with LCQC 1.4.1: the chromatogram is drawn without it.", i, "reference_overlay")
        }
        o$reference_overlay <- FALSE
      },
      peaks = { pick("columns", .lcqc_cert_peak_cols, "unknown_column"); lab_in(.lcqc_cert_peak_cols)
                o$rsd_block <- lgl_in(x$rsd_block, "rsd_block", TRUE, i) },
      specs = { pick("columns", .lcqc_cert_spec_cols, "unknown_column"); lab_in(.lcqc_cert_spec_cols)
                o$print_rule_basis <- lgl_in(x$print_rule_basis, "print_rule_basis", FALSE, i) },
      lot_stats = { pick("columns", .lcqc_cert_lot_stat_cols, "unknown_column"); lab_in(.lcqc_cert_lot_stat_cols) },
      lot_columns = { pick("columns", .lcqc_cert_lot_column_cols, "unknown_column"); lab_in(.lcqc_cert_lot_column_cols) },
      text = {
        if (!is.null(x$terms)) {
          tm <- unique(as.character(unlist(x$terms)))
          bad <- setdiff(tm, names(lcqc_labels("en", "cert_term")))
          if (length(bad)) add("unknown_field", "error", paste0("Unknown statement(s): ", paste(bad, collapse = ", "), "."), i, "terms")
          o$terms <- setdiff(tm, bad)
        }
        if (!is.null(x$text)) {
          tx <- .lcqc_tpl_langtext(x$text)
          check_langs(tx, "The text block", i, "text", need_en = TRUE)
          o$text <- if (identical(tx, NA)) NULL else tx
        }
        if (is.null(o$text) && !length(o$terms)) add("bad_value", "error", "A text block needs a text or statements.", i, "text")
      },
      field = {
        src <- .lcqc_txt1(x$source)
        parts <- if (is.na(src)) character() else strsplit(src, ".", fixed = TRUE)[[1]]
        if (length(parts) != 2L || !parts[1] %in% .lcqc_cert_field_entities || !grepl("^[A-Za-z0-9_ -]{1,60}$", parts[2])) {
          add("field_source", "error", paste0("A field block reads '<entity>.<attribute>' with the entity one of ",
                                              paste(.lcqc_cert_field_entities, collapse = ", "), "."), i, "source")
        } else o$source <- src
        lb <- .lcqc_tpl_langtext(x$label)
        if (is.null(lb)) add("bad_value", "error", "A field block needs a label.", i, "label")
        check_langs(lb, "The label of the field block", i, "label", need_en = TRUE)
        o$label <- if (identical(lb, NA) || is.null(lb)) NULL else lapply(lb, function(v) v[1])
      },
      image = {
        sha <- .lcqc_txt1(x$sha256)
        if (is.na(sha) && !is.null(x$file)) sha <- NA_character_
        if (!.lcqc_is_sha(sha) && is.null(x$file)) add("image_missing", "error", "An image block needs an archived image (PNG or JPEG).", i, "sha256")
        o$sha256 <- if (.lcqc_is_sha(sha)) sha else NULL
        if (!is.null(x$file)) o$file <- as.character(unlist(x$file))[1]
        o$width_mm <- num_in(x$width_mm, 5, 180, "width_mm", 30, i)
        o$height_mm <- num_in(x$height_mm, 5, 120, "height_mm", 15, i)
        o$align <- chr_in(x$align, c("left", "center", "right"), "align", "left", i)
      },
      release = {
        o$signature_lines <- lgl_in(x$signature_lines, "signature_lines", FALSE, i)
        o$show_analyst <- lgl_in(x$show_analyst, "show_analyst", TRUE, i)
      },
      qr = {
        o$size_mm <- num_in(x$size_mm, 15, 40, "size_mm", 22, i)
        o$with_url <- lgl_in(x$with_url, "with_url", TRUE, i)
      },
      spacer = { o$height_mm <- num_in(x$height_mm, 1, 100, "height_mm", 5, i) },
      NULL)
    blocks[[length(blocks) + 1L]] <- o
    attr(blocks[[length(blocks)]], "pos") <- i
    if (!is.na(id)) ids <- c(ids, id)
  }
  # ids for the blocks without one (the editor selects blocks by id)
  k <- 0L
  for (j in seq_along(blocks)) {
    if (is.na(blocks[[j]]$id)) {
      repeat { k <- k + 1L; cand <- paste0("b", k); if (!cand %in% ids) break }
      blocks[[j]]$id <- cand
      ids <- c(ids, cand)
    }
    attr(blocks[[j]], "pos") <- NULL
  }
  btypes <- vapply(blocks, `[[`, "", "type")
  for (ty in names(types)) {
    t <- types[[ty]]
    if (!kind %in% t$kinds) next
    n <- sum(btypes == ty)
    if (isTRUE(t$required) && n == 0L) add("missing_block", "error", paste0("A ", kind, " certificate needs a ", ty, " block."), field = ty)
    if (isTRUE(t$once) && n > 1L) add("duplicate_block", "error", paste0("The ", ty, " block can appear only once."), field = ty)
  }
  out$blocks <- blocks

  # lookup URL
  lk <- layout$lookup %||% list()
  if (!is.list(lk)) lk <- list()
  for (k in setdiff(names(lk), names(def$lookup))) add("unknown_key", "warning", paste0("Unknown lookup setting '", k, "' removed."), field = paste0("lookup.", k))
  url <- .lcqc_txt1(lk$url) %|na|% ""
  if (nzchar(url)) {
    if (!grepl("^https?://[^ ]+$", url)) add("url_scheme", "error", "The lookup URL must start with http:// or https:// and hold no spaces.", field = "lookup.url")
    tk <- regmatches(url, gregexpr("\\{[^}]*\\}", url))[[1]]
    bad <- setdiff(gsub("[{}]", "", tk), .lcqc_cert_url_tokens)
    if (length(bad)) add("url_token", "error", paste0("Unknown token(s) in the lookup URL: ", paste(bad, collapse = ", "), "."), field = "lookup.url")
    # (its length with typical values in the tokens: a request whose own URL is longer than the QR code holds, 213
    # bytes, is refused (lookup_too_long); review 2 of WP4, finding 2)
    est <- url
    typical <- c(serial = 20L, part_number = 20L, lot = 16L, number = 15L, revision = 2L, verify = 14L, uid = 32L)
    for (k in names(typical)) est <- gsub(paste0("{", k, "}"), strrep("x", typical[[k]]), est, fixed = TRUE)
    if (nchar(est, "bytes") > 180L) {
      add("url_long", "warning", paste0("The lookup URL is long (about ", nchar(est, "bytes"), " bytes with typical values): ",
                                        "a QR code holds at most 213, and a request whose URL is longer is refused."),
          field = "lookup.url")
    }
  }
  out$lookup <- list(url = url, qr = lgl_in(lk$qr, "lookup.qr", TRUE), print_url = lgl_in(lk$print_url, "lookup.print_url", TRUE))
  if (!nzchar(url) && "qr" %in% btypes && isTRUE(out$lookup$qr)) {
    add("qr_no_url", "warning", "The QR block prints nothing until a lookup URL is set.", field = "lookup.url")
  }
  out$deviation_print <- chr_in(layout$deviation_print, c("ref", "none"), "deviation_print", "ref")
  out$retest_after_return_print <- lgl_in(layout$retest_after_return_print, "retest_after_return_print", TRUE)
  dc <- layout$decimals %||% list()
  if (!is.list(dc)) dc <- list()
  for (k in setdiff(names(dc), names(def$decimals))) add("unknown_key", "warning", paste0("Unknown decimals setting '", k, "' removed."), field = paste0("decimals.", k))
  for (k in names(def$decimals)) out$decimals[[k]] <- num_in(dc[[k]], 0, 6, paste0("decimals.", k), def$decimals[[k]], whole = TRUE)
  # terms: overrides of the fixed words per language
  tm <- layout$terms %||% list()
  if (length(tm)) {
    if (!is.list(tm) || is.null(names(tm))) {
      add("bad_value", "error", "'terms' must be given per language.", field = "terms")
    } else {
      known_terms <- names(lcqc_labels("en", "cert_term"))
      res <- list()
      for (l in names(tm)) {
        if (!l %in% c("en", "ru", "tr")) { add("lang_unknown", "error", paste0("Unknown language of 'terms': ", l, "."), field = "terms"); next }
        v <- tm[[l]]
        if (!is.list(v) && !is.character(v)) next
        v <- as.list(v)
        bad <- setdiff(names(v), known_terms)
        if (length(bad)) add("unknown_field", "error", paste0("Unknown term(s) of 'terms': ", paste(bad, collapse = ", "), "."), field = "terms")
        keep <- v[intersect(names(v), known_terms)]
        keep <- lapply(keep, function(s) enc2utf8(as.character(unlist(s))[1]))
        keep <- keep[!is.na(unlist(keep)) & nzchar(unlist(keep))]
        if (length(keep)) res[[l]] <- keep
      }
      out$terms <- res
    }
  }
  finish(out)
}

# The validated layout of a template version (JSON text or list); stops with lcqc_template_invalid when it has errors
# (error = TRUE) or returns the result.
.lcqc_cert_layout <- function(layout, kind = NULL, error = TRUE) {
  v <- lcqc_template_validate(layout, kind = kind)
  if (error && !v$ok) {
    e <- v$problems[v$problems$severity == "error", , drop = FALSE]
    .lcqc_abort(c("lcqc_template_invalid", "lcqc_db_rule"),
                paste0("The certificate template cannot be drawn: ", paste(e$message, collapse = " ")),
                code = "template_invalid", problems = v$problems)
  }
  v
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Images (logo and image blocks): PNG or JPEG, at most 800 px (5.3)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# The image type of a file by its first bytes: "png", "jpg", or NA (with attr(, "found"): "svg", "pdf" or "other").
.lcqc_cert_image_type <- function(file) {
  b <- tryCatch(readBin(file, "raw", 16L), error = function(e) raw())
  if (length(b) >= 8L && identical(b[1:8], as.raw(c(0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A)))) return("png")
  if (length(b) >= 3L && identical(b[1:3], as.raw(c(0xFF, 0xD8, 0xFF)))) return("jpg")
  txt <- tolower(rawToChar(b[b != as.raw(0)]))
  found <- if (startsWith(txt, "%pdf")) "pdf" else if (grepl("<svg|<\\?xml", txt)) "svg" else "other"
  structure(NA_character_, found = found)
}

# A logo or image file ready for the archive: PNG or JPEG (SVG and PDF refused with the reason), scaled to at most
# 800 px on its longer side (a scaled image is written as PNG to a temporary file). Returns list(path, ext, scaled).
.lcqc_cert_image_prepare <- function(file, what = "logo") {
  if (!is.character(file) || length(file) != 1L || is.na(file) || !file.exists(file) || dir.exists(file)) {
    stop("The ", what, " file was not found: ", file, call. = FALSE)
  }
  ty <- .lcqc_cert_image_type(file)
  if (is.na(ty)) {
    why <- switch(attr(ty, "found"), svg = "an SVG drawing", pdf = "a PDF", "not a PNG or JPEG image")
    .lcqc_abort("lcqc_db_rule", paste0("The ", what, " is ", why, ": give a PNG or JPEG image (SVG and PDF cannot be ",
                                       "embedded the same way in every PDF viewer and on every computer)."),
                code = "image_format", found = attr(ty, "found"))
  }
  img <- tryCatch(magick::image_read(file), error = function(e) NULL)
  if (is.null(img)) {
    .lcqc_abort("lcqc_db_rule", paste0("The ", what, " image cannot be read."), code = "image_format", found = ty)
  }
  info <- magick::image_info(img)
  if (max(info$width, info$height) > 800) {
    out <- tempfile(fileext = ".png")
    magick::image_write(magick::image_scale(img, "800x800"), out, format = "png")
    return(list(path = out, ext = "png", scaled = TRUE))
  }
  list(path = file, ext = ty, scaled = FALSE)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Template files (.lcqctemplate)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# An embedded image of a template file: list(sha256, type, base64) from a file.
.lcqc_tpl_embed <- function(path) {
  ty <- .lcqc_cert_image_type(path)
  if (is.na(ty)) stop("Only PNG and JPEG images can be embedded: ", path, call. = FALSE)
  raw <- readBin(path, "raw", file.size(path))
  list(sha256 = lcqc_sha256(path = path), type = ty, base64 = jsonlite::base64_enc(raw))
}

#' @title Write and read certificate template files
#'
#' @description \code{lcqc_template_write()} writes a certificate template as a \code{.lcqctemplate} file (UTF-8 JSON
#' with the logo and images embedded and the SHA-256 of its content), so that templates can be shared between
#' databases, sites and manufacturers. \code{lcqc_template_read()} reads and checks one.
#'
#' @param layout The layout (a \code{list} or its JSON), checked with \code{\link{lcqc_template_validate}}.
#' @param file The file to write or read.
#' @param name The template's name.
#' @param kind \code{"column"} or \code{"lot"}.
#' @param logo A PNG or JPEG file of the logo, or \code{NULL}.
#' @param images A named \code{list} or \code{character} vector of PNG or JPEG files, named by the SHA-256 the image
#' blocks of the layout give (\code{\link{lcqc_db_template_export}} fills it from the archive), or \code{NULL}.
#' @param notes Optional notes kept with the template.
#'
#' @return \code{lcqc_template_write()}: \code{file}, invisibly. \code{lcqc_template_read()}: a \code{list} with
#' \code{name}, \code{kind}, \code{notes}, \code{layout} (validated), \code{problems} (of the validation),
#' \code{logo} and \code{images} (each \code{list(sha256, type, path)} with \code{path} a verified temporary copy),
#' \code{lcqc_version} and \code{exported_at}.
#'
#' @details The file is the JSON object \code{\{"format": "lcqctemplate", "format_version": 1, "name", "kind",
#' "notes", "layout", "logo", "images", "lcqc_version", "exported_at", "sha256"\}}, where \code{sha256} is the SHA-256
#' of the canonical JSON of everything else. Reading refuses (class \code{lcqc_template_file}, with \code{$code}) a
#' file that is not a template (\code{"format"}), of a newer file format (\code{"newer"}), whose content does not
#' match its SHA-256 (\code{"checksum"}: it was changed after it was written), with an embedded image that does not
#' match its own SHA-256 (\code{"image"}), or whose layout has errors (\code{"layout"}, with \code{$problems}).
#'
#' @seealso \code{\link{lcqc_db_template_export}}, \code{\link{lcqc_db_template_import}}
#' @export
lcqc_template_write <- function(layout, file, name, kind = c("column", "lot"), logo = NULL, images = NULL,
                                notes = NULL) {
  kind <- match.arg(kind)
  name <- .lcqc_clean_text(name)[1]
  if (is.na(name)) stop("A template file needs a name.", call. = FALSE)
  v <- .lcqc_cert_layout(layout, kind = kind)
  l <- v$layout
  shas <- unique(unlist(lapply(l$blocks, function(b) if (identical(b$type, "image")) b$sha256)))
  imgs <- list()
  images <- as.list(images %||% list())
  for (s in shas) {
    p <- images[[s]]
    if (is.null(p)) stop("The image ", substr(s, 1, 12), "... of an image block was not given.", call. = FALSE)
    e <- .lcqc_tpl_embed(p)
    if (!identical(e$sha256, s)) stop("The file given for image ", substr(s, 1, 12), "... has other content.", call. = FALSE)
    imgs[[length(imgs) + 1L]] <- e
  }
  lg <- if (!is.null(logo)) .lcqc_tpl_embed(logo) else NULL
  body <- list(format = "lcqctemplate", format_version = LCQC_TEMPLATE_FILE_VERSION, name = name, kind = kind,
               notes = .lcqc_db_note(notes), layout = l, logo = lg, images = imgs,
               lcqc_version = .lcqc_version(), exported_at = lcqc_now_utc())
  body$sha256 <- lcqc_sha256(text = .lcqc_canonical_json(body))
  txt <- .lcqc_canonical_json(body)
  con <- file(file, open = "wb")
  on.exit(close(con), add = TRUE)
  writeBin(charToRaw(enc2utf8(txt)), con)
  invisible(file)
}

#' @rdname lcqc_template_write
#' @export
lcqc_template_read <- function(file) {
  bad <- function(code, msg, ...) .lcqc_abort("lcqc_template_file", msg, code = code, path = file, ...)
  if (!file.exists(file)) stop("File not found: ", file, call. = FALSE)
  txt <- tryCatch(rawToChar(readBin(file, "raw", file.size(file))), error = function(e) "")
  Encoding(txt) <- "UTF-8"
  x <- tryCatch(jsonlite::fromJSON(txt, simplifyVector = FALSE), error = function(e) NULL)
  if (!is.list(x) || !identical(x$format, "lcqctemplate")) bad("format", "This is not an LCQC certificate template file.")
  fv <- suppressWarnings(as.integer(.lcqc_num1(x$format_version)))
  if (is.na(fv) || fv > LCQC_TEMPLATE_FILE_VERSION) {
    bad("newer", "The template file was written by a newer LCQC. Update LCQC to import it.", format_version = fv)
  }
  sha <- .lcqc_txt1(x$sha256)
  body <- x
  body$sha256 <- NULL
  if (is.na(sha) || !identical(lcqc_sha256(text = .lcqc_canonical_json(body)), sha)) {
    bad("checksum", "The template file was changed after it was written (its SHA-256 does not match).")
  }
  unpack <- function(e) {
    if (is.null(e)) return(NULL)
    ty <- .lcqc_txt1(e$type)
    if (!ty %in% c("png", "jpg")) bad("image", "An embedded image is not PNG or JPEG.")
    p <- tempfile(fileext = paste0(".", ty))
    writeBin(jsonlite::base64_dec(as.character(e$base64)), p)
    if (!identical(lcqc_sha256(path = p), .lcqc_txt1(e$sha256))) bad("image", "An embedded image does not match its SHA-256.")
    list(sha256 = .lcqc_txt1(e$sha256), type = ty, path = p)
  }
  logo <- unpack(x$logo)
  images <- lapply(x$images %||% list(), unpack)
  kind <- .lcqc_txt1(x$kind) %|na|% "column"
  v <- lcqc_template_validate(x$layout, kind = kind)
  if (!v$ok) {
    bad("layout", paste0("The layout of the template file has errors: ",
                         paste(v$problems$message[v$problems$severity == "error"], collapse = " ")), problems = v$problems)
  }
  have <- vapply(images, `[[`, "", "sha256")
  need <- unique(unlist(lapply(v$layout$blocks, function(b) if (identical(b$type, "image")) b$sha256)))
  if (length(setdiff(need, have))) bad("image", "An image block of the layout has no embedded image.")
  list(name = .lcqc_txt1(x$name), kind = kind, notes = .lcqc_txt1(x$notes), layout = v$layout, problems = v$problems,
       logo = logo, images = images, lcqc_version = .lcqc_txt1(x$lcqc_version), exported_at = .lcqc_txt1(x$exported_at))
}
