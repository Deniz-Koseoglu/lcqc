# server_modules/db_method_editor_server.R
#
# The method editor (design/phase3_certificates_spec.md 2.1-2.5, 6.3; WP5 unit U-METHOD): the version detail of
# Database > Products & methods > Test methods gets three sections.
#   Peaks           an editable table of the named peaks (seq, names EN/RU/TR, role, by rt/rrt, target, from, to,
#                   anchor, pick, required, on certificate, concentration); Take peaks from the loaded chromatogram
#                   (tab 9's peaks and names, window tR +/- 3 %, pick = flag, the void marker preselected as the first
#                   peak with k < 0.3); Add peak; a plot of the loaded chromatogram with the windows as shaded bands
#                   and the unassigned peaks in red (lcqc_identify_peaks()).
#   Specifications  an editable table (seq, metric grouped by scope, peak, second peak, limits typed as text and read
#                   by lcqc_spec_parse(), decimals, rule, B, labels EN/RU/TR, unit, release/info, on certificate);
#                   Take specs from tab 9 (its spec_* texts per peak, plus rows of the missing types: k, Rs, alpha,
#                   p/v, number of peaks, tR window, back pressure); Add; the value and result of each row on the
#                   loaded chromatogram (lcqc_spec_eval()); "%RSD limit at n = 3/4/5/6" (lcqc_rsd_limit()); the rsdmax
#                   note and its 2 decimals.
#   Certificate     asymmetry, plates and per, resolution, template, injections and statistic, detection, test mix,
#                   pressure unit and "system pressure subtracted", unassigned peak threshold, reference analysis;
#                   Preview certificate; Try on files...
# Every edit is checked at once with lcqc_method_check() (problems listed, cells marked); Save writes the three
# sections with lcqc_db_method_definition_save() and the row_version the editor was filled from. Approved and retired
# versions (and a read-only database) are shown read-only. Approve, Retire and New version stay on the products page.
#
# db_method_editor_server(id, i18n, version, active, main_input, main_session, sync, current_fun)
#   version      reactive: the version id shown (NULL: none)
#   current_fun  function() -> NULL or list(summary, bundle, tab9, column_id, file, snapshot): the analysis loaded in
#                the workbench (default db_meth_current(): the snapshot of the Save dialog, tab 9's inputs and the
#                linked column). Tests inject their own.
# Returns list(dirty = reactive(TRUE when there are unsaved edits), seed(version_id, peaks): the named peaks (with their
# lineages) a version made from a test mix gets as unsaved edits when it is opened, Phase 6 E3);
# "Add the preset's parameters" (Specifications; utils/db_testmix.R) adds the parameters of the test-mix preset whose
# lineages the named peaks hold and that are not specifications yet, as information specifications (limits optional:
# they can only be determined experimentally; LCQC 1.4.0). A seeded version (peaks not saved) gets them with its peaks. session$userData$lcqc_meth holds the model's
# reactives (peaks, specs, cert, problems, live, dirty) for tests.

`%||%` <- function(x, y) if (is.null(x)) y else x

# Editable fields: id -> kind (num, text, select, chk).
DB_METH_PK_FIELDS <- c(seq = "num", name = "text", name_ru = "text", name_tr = "text", role = "select",
                       id_by = "select", target = "num", lo = "num", hi = "num", anchor = "text", pick = "select",
                       required = "chk", on_certificate = "chk", conc_text = "text")
DB_METH_SP_FIELDS <- c(seq = "num", metric = "select", peak = "select", peak2 = "select", limits = "text",
                       decimals = "num", limit_rule = "select", rule_b = "num", label = "text", label_ru = "text",
                       label_tr = "text", unit = "text", severity = "select", on_certificate = "chk")
DB_METH_PK_HEAD <- c(seq = "No.", name = "Name", name_ru = "Name (RU)", name_tr = "Name (TR)", role = "Role",
                     id_by = "Identified by", target = "Target", lo = "From", hi = "To", anchor = "Anchor peak",
                     pick = "Several candidates", required = "Required", on_certificate = "On certificate",
                     conc_text = "Concentration")
DB_METH_SP_HEAD <- c(seq = "No.", metric = "Metric", peak = "Peak", peak2 = "Second peak", limits = "Limits",
                     decimals = "Decimals", limit_rule = "Rule", rule_b = "B", label = "Label", label_ru = "Label (RU)",
                     label_tr = "Label (TR)", unit = "Unit", severity = "Use", on_certificate = "On certificate")
# Certificate inputs: input id -> field of the editor's certificate list.
DB_METH_CERT_INPUTS <- c(cf_asym = "asym_metric", cf_plate = "plate_metric", cf_per = "plates_per",
                         cf_res = "res_metric", cf_template = "cert_template", cf_replicates = "replicates",
                         cf_stat = "replicate_stat", cf_wl = "wl", cf_mix = "mix", cf_bp_unit = "bp_unit",
                         cf_bp_corr = "bp_corrected", cf_unassigned = "unassigned_max_pct", cf_reference = "reference_analysis")
# Tab 9's report metrics -> specification metrics ("res": the version's resolution metric, between a peak and the
# peak before it).
DB_METH_TAB9 <- c(USP = "N_USP", TAN = "N_TAN", AH = "N_AH", S5 = "N_S5", EMG = "N_EMG", As = "As", Tf = "Tf",
                  SN = "SN", NM = "Nm_USP", RRT = "r", K = "k", RS = "res")
# Codes of lcqc_method_check() that only the approval checks (not a save) refuse.
DB_METH_APPROVAL_CODES <- c("window_overlap", "pick_not_flag", "anchor_not_rt", "steps", "replicates", "rsd_height",
                            "reference_missing", "wl_missing", "target_mode")
DB_METH_RSDMAX_NOTE <- "%RSDmax (harmonised pharmacopoeias) is meant for the system suitability of an assay: for a column test mix there is no content limit, so B is the laboratory's choice. A computed %RSD limit is printed with 2 decimals."

# ---- the editor's model ---------------------------------------------------------------------------------------------

.db_meth_blank <- function(x) is.null(x) || !length(x) || is.na(x[1]) || (is.character(x) && !nzchar(trimws(x[1])))
.db_meth_chr <- function(x) { x <- as.character(x); x[is.na(x)] <- ""; x }

db_meth_pk_empty <- function() {
  data.frame(key = integer(), uid = character(), lineage_uid = character(), seq = numeric(), name = character(),
             name_ru = character(), name_tr = character(), role = character(), id_by = character(), target = numeric(),
             lo = numeric(), hi = numeric(), anchor = character(), pick = character(), required = logical(),
             on_certificate = logical(), conc_text = character(), stringsAsFactors = FALSE)
}
db_meth_sp_empty <- function() {
  data.frame(key = integer(), uid = character(), seq = numeric(), metric = character(), peak = character(),
             peak2 = character(), limits = character(), decimals = numeric(), limit_rule = character(),
             rule_b = numeric(), label = character(), label_ru = character(), label_tr = character(),
             unit = character(), severity = character(), on_certificate = logical(), stringsAsFactors = FALSE)
}

# One new peak row (defaults of the package: analyte, by rt, pick flag, required, on the certificate).
db_meth_pk_row <- function(key, seq, name = "", target = NA_real_, role = "analyte", conc = "", uid = NA_character_,
                           lineage = NA_character_) {
  data.frame(key = as.integer(key), uid = uid, lineage_uid = lineage, seq = as.numeric(seq), name = name, name_ru = "",
             name_tr = "", role = role, id_by = "rt", target = target,
             lo = if (is.na(target)) NA_real_ else signif(target * 0.97, 6),
             hi = if (is.na(target)) NA_real_ else signif(target * 1.03, 6), anchor = "", pick = "flag",
             required = TRUE, on_certificate = TRUE, conc_text = conc, stringsAsFactors = FALSE)
}
db_meth_sp_row <- function(key, seq, metric = "", peak = "", peak2 = "", limits = "") {
  data.frame(key = as.integer(key), uid = NA_character_, seq = as.numeric(seq), metric = metric, peak = peak,
             peak2 = peak2, limits = limits, decimals = NA_real_, limit_rule = "fixed", rule_b = NA_real_, label = "",
             label_ru = "", label_tr = "", unit = "", severity = "release", on_certificate = TRUE,
             stringsAsFactors = FALSE)
}

# The model from lcqc_db_method_definition().
db_meth_pk_from_def <- function(p, keys) {
  if (!NROW(p)) return(db_meth_pk_empty())
  data.frame(key = as.integer(keys), uid = p$uid, lineage_uid = p$lineage_uid, seq = as.numeric(p$seq), name = p$name,
             name_ru = .db_meth_chr(p$name_ru), name_tr = .db_meth_chr(p$name_tr), role = p$role, id_by = p$id_by,
             target = as.numeric(p$target), lo = as.numeric(p$lo), hi = as.numeric(p$hi),
             anchor = .db_meth_chr(p$anchor_name), pick = p$pick, required = p$required %in% 1,
             on_certificate = p$on_certificate %in% 1, conc_text = .db_meth_chr(p$conc_text), stringsAsFactors = FALSE)
}
db_meth_sp_from_def <- function(s, keys, lang = "en") {
  if (!NROW(s)) return(db_meth_sp_empty())
  lim <- tryCatch(lcqc::lcqc_spec_format(data.frame(lower = s$lower, upper = s$upper, lower_incl = s$lower_incl,
                                                     upper_incl = s$upper_incl, decimals = s$decimals), lang = lang),
                  error = function(e) rep(NA_character_, nrow(s)))
  data.frame(key = as.integer(keys), uid = s$uid, seq = as.numeric(s$seq), metric = s$metric,
             peak = .db_meth_chr(s$peak_name), peak2 = .db_meth_chr(s$peak2_name), limits = .db_meth_chr(lim),
             decimals = as.numeric(s$decimals), limit_rule = s$limit_rule, rule_b = as.numeric(s$rule_b),
             label = .db_meth_chr(s$label), label_ru = .db_meth_chr(s$label_ru), label_tr = .db_meth_chr(s$label_tr),
             unit = .db_meth_chr(s$unit), severity = s$severity, on_certificate = s$on_certificate %in% 1,
             stringsAsFactors = FALSE)
}
db_meth_cert_from_def <- function(d) {
  c0 <- d$cert %||% list()
  cn <- d$conditions %||% list()
  v <- function(x) if (.db_meth_blank(x)) NA else x
  list(asym_metric = v(c0$asym_metric), plate_metric = v(c0$plate_metric), plates_per = c0$plates_per %||% "column",
       res_metric = v(c0$res_metric), cert_template = v(c0$cert_template_id), replicates = c0$replicates %||% 1L,
       replicate_stat = c0$replicate_stat %||% "mean", wl = v(cn$wl), mix = v(cn$mix), bp_unit = cn$bp_unit %||% "bar",
       bp_corrected = isTRUE(as.logical(unlist(cn$bp_corrected))[1]), unassigned_max_pct = v(c0$unassigned_max_pct),
       reference_analysis = v(c0$reference_analysis_id))
}

# The tables lcqc_db_method_definition_save() and lcqc_method_check() take.
db_meth_pk_table <- function(pk) {
  txt <- function(x) { x <- as.character(x); x[!is.na(x) & !nzchar(trimws(x))] <- NA_character_; x }
  data.frame(uid = txt(pk$uid), lineage_uid = txt(pk$lineage_uid), seq = pk$seq, name = txt(pk$name),
             name_ru = txt(pk$name_ru), name_tr = txt(pk$name_tr), role = pk$role, id_by = pk$id_by,
             target = pk$target, lo = pk$lo, hi = pk$hi, anchor = txt(pk$anchor), pick = pk$pick,
             required = as.integer(pk$required %in% TRUE), on_certificate = as.integer(pk$on_certificate %in% TRUE),
             conc_text = txt(pk$conc_text), stringsAsFactors = FALSE)
}
# The specification table with the limits read from their texts: list(table, problems = data.frame(row, message)).
db_meth_sp_table <- function(sp) {
  n <- NROW(sp)
  txt <- function(x) { x <- as.character(x); x[!is.na(x) & !nzchar(trimws(x))] <- NA_character_; x }
  lower <- upper <- rep(NA_real_, n)
  li <- ui <- rep(1L, n)
  dec <- as.numeric(sp$decimals)
  unit <- txt(sp$unit)
  bad <- list()
  for (i in seq_len(n)) {
    t <- sp$limits[i]
    if (.db_meth_blank(t)) next
    r <- tryCatch(lcqc::lcqc_spec_parse(t), error = function(e) e)
    if (inherits(r, "condition")) {
      bad[[length(bad) + 1L]] <- data.frame(row = i, message = paste0("'", t, "': ", r$reason %||% conditionMessage(r)),
                                            stringsAsFactors = FALSE)
      next
    }
    lower[i] <- r$lower
    upper[i] <- r$upper
    li[i] <- r$lower_incl
    ui[i] <- r$upper_incl
    if (is.na(dec[i])) dec[i] <- r$decimals
    u <- attr(r, "unit")
    if (is.na(unit[i]) && !is.null(u) && !is.na(u)) unit[i] <- u
  }
  tab <- data.frame(uid = txt(sp$uid), seq = sp$seq, metric = txt(sp$metric), peak = txt(sp$peak),
                    peak2 = txt(sp$peak2), lower = lower, upper = upper, lower_incl = li, upper_incl = ui,
                    decimals = dec, limit_rule = txt(sp$limit_rule), rule_b = as.numeric(sp$rule_b),
                    label = txt(sp$label), label_ru = txt(sp$label_ru), label_tr = txt(sp$label_tr), unit = unit,
                    severity = txt(sp$severity), on_certificate = as.integer(sp$on_certificate %in% TRUE),
                    stringsAsFactors = FALSE)
  list(table = tab, problems = if (length(bad)) do.call(rbind, bad) else data.frame(row = integer(), message = character()))
}
# The certificate choices as lcqc_db_method_definition_save() takes them (NA removes a choice).
db_meth_cert_list <- function(cert) {
  v <- function(x, d = NA) if (.db_meth_blank(x)) d else x
  num <- function(x) { x <- suppressWarnings(as.numeric(x)); if (!length(x)) NA_real_ else x[1] }
  # ids come from the selects as text: a number is an id (a text would be read as a name)
  id <- function(x) if (.db_meth_blank(x)) NA else { n <- suppressWarnings(as.numeric(x[1])); if (is.na(n)) x[1] else n }
  list(asym_metric = v(cert$asym_metric), plate_metric = v(cert$plate_metric), plates_per = v(cert$plates_per, "column"),
       res_metric = v(cert$res_metric), replicates = v(num(cert$replicates), 1), replicate_stat = v(cert$replicate_stat, "mean"),
       reference_analysis = id(cert$reference_analysis), unassigned_max_pct = num(cert$unassigned_max_pct),
       cert_template = id(cert$cert_template), wl = v(cert$wl), mix = v(cert$mix), bp_unit = v(cert$bp_unit),
       bp_corrected = isTRUE(cert$bp_corrected))
}

# Every problem of the editor's tables: lcqc_method_check() plus limit texts that cannot be read.
db_meth_check <- function(pk, sp, cert) {
  st <- db_meth_sp_table(sp)
  pr <- tryCatch(lcqc::lcqc_method_check(db_meth_pk_table(pk), st$table, db_meth_cert_list(cert)),
                 error = function(e) data.frame(code = "peaks", severity = "error", table = "peaks", row = NA_integer_,
                                                field = NA_character_, message = conditionMessage(e),
                                                stringsAsFactors = FALSE))
  if (nrow(st$problems)) {
    pr <- rbind(pr, data.frame(code = "limit_text", severity = "error", table = "specs", row = st$problems$row,
                               field = "limits", message = st$problems$message, stringsAsFactors = FALSE))
  }
  pr$field[pr$table == "specs" & pr$field %in% c("lower", "upper")] <- "limits"
  pr$field[pr$table == "specs" & pr$field %in% "scope"] <- "metric"
  pr
}

# The input id of a cell (without the namespace) for a problem row, or NA.
db_meth_cell_id <- function(table, row, field, pk, sp) {
  if (is.na(row) || is.na(field)) {
    if (identical(table, "cert")) {
      i <- match(field, DB_METH_CERT_INPUTS)
      return(if (is.na(i)) NA_character_ else names(DB_METH_CERT_INPUTS)[i])
    }
    return(NA_character_)
  }
  if (table == "peaks" && row <= NROW(pk) && field %in% names(DB_METH_PK_FIELDS)) return(paste0("pk_", field, "_", pk$key[row]))
  if (table == "specs" && row <= NROW(sp) && field %in% names(DB_METH_SP_FIELDS)) return(paste0("sp_", field, "_", sp$key[row]))
  NA_character_
}

# Two cell values the same (NA and "" alike; numbers compared as numbers).
.db_meth_same <- function(a, b) {
  ea <- .db_meth_blank(a)
  eb <- .db_meth_blank(b)
  if (ea || eb) return(ea && eb)
  if (is.numeric(a) || is.numeric(b)) {
    x <- suppressWarnings(as.numeric(a))
    y <- suppressWarnings(as.numeric(b))
    return(!is.na(x) && !is.na(y) && isTRUE(all.equal(x, y)))
  }
  identical(as.character(a), as.character(b))
}
.db_meth_coerce <- function(kind, v) {
  if (kind == "num") { v <- suppressWarnings(as.numeric(v)); return(if (length(v)) v[1] else NA_real_) }
  if (kind == "chk") return(isTRUE(as.logical(v)))
  v <- as.character(v)
  if (!length(v)) "" else v[1]
}

# ---- the loaded analysis ----------------------------------------------------------------------------------------------

# Tab 9's inputs the editor takes peaks and specifications from.
db_meth_tab9 <- function(main_input) {
  g <- function(id) tryCatch(shiny::isolate(main_input[[id]]), error = function(e) NULL)
  mets <- names(DB_METH_TAB9)
  list(indices = g("rep-peak_indices"), names = g("rep-pnms"), concs = g("rep-pconcs"),
       metrics = stats::setNames(vapply(mets, function(m) isTRUE(as.logical(unlist(g(paste0("rep-metric_", m))))[1]), TRUE), mets),
       specs = stats::setNames(vapply(mets, function(m) { x <- g(paste0("rep-spec_", m)); if (.db_meth_blank(x)) "" else as.character(x[1]) }, ""), mets))
}

# The analysis loaded in the workbench: list(snapshot, bundle, summary, tab9, column_id) or NULL without peaks.
db_meth_current <- function(session, main_input) {
  ud <- session$userData
  f <- ud$lcqc_db_snapshot_fun
  if (!is.function(f)) return(NULL)
  snap <- tryCatch(f(), error = function(e) NULL)
  if (!is.list(snap)) return(NULL)
  b <- tryCatch(lcqc_results_bundle(snap), error = function(e) NULL)
  if (!is.list(b) || !is.data.frame(b$peaks) || !nrow(b$peaks)) return(NULL)
  sm <- tryCatch(lcqc::lcqc_analysis_summary(b, snap$header, trace_points = 10L), error = function(e) NULL)
  if (is.null(sm)) return(NULL)
  link <- ud$lcqc_db_link
  list(snapshot = snap, bundle = b, summary = sm, tab9 = db_meth_tab9(main_input),
       column_id = if (!is.null(link)) shiny::isolate(link$column_id))
}

# Tab 9's peak selection as peak numbers of 'peak_no' (empty or "all": every peak).
db_meth_tab9_peaks <- function(text, peak_no) {
  if (.db_meth_blank(text) || identical(tolower(trimws(text)), "all")) return(peak_no)
  idx <- tryCatch(parse_peak_indices(as.character(text), max(peak_no), keep_order = TRUE), error = function(e) NULL)
  idx <- idx[idx %in% peak_no]
  if (length(idx)) idx else peak_no
}
.db_meth_split <- function(x) {
  if (.db_meth_blank(x)) return(character(0))
  trimws(strsplit(as.character(x), ";", fixed = TRUE)[[1]])
}

# The retention factor of each peak (results 'k', else from t0).
db_meth_k <- function(summary, peak_no, rt) {
  res <- summary$results
  k <- rep(NA_real_, length(peak_no))
  if (is.data.frame(res) && nrow(res)) {
    kk <- res[res$metric == "k", , drop = FALSE]
    k <- kk$value[match(peak_no, kk$peak_no)]
    t0 <- res$value[res$metric == "t0"]
    t0 <- if (length(t0)) t0[1] else NA_real_
    if (!is.na(t0) && t0 > 0) k[is.na(k)] <- ((rt - t0) / t0)[is.na(k)]
  }
  k
}

# Identification and specification values of the editor's tables on a summary: list(ident, eval (one row per
# specification row of the editor, NA where it cannot be evaluated), mp) or NULL.
db_meth_live <- function(summary, pk, sp, cert) {
  if (is.null(summary) || !NROW(pk)) return(NULL)
  pin <- tryCatch(lcqc:::.lcqc_def_peaks_in(db_meth_pk_table(pk)), error = function(e) NULL)
  if (is.null(pin)) return(NULL)
  mp <- pin
  mp$peak_id <- seq_len(nrow(mp))
  mp$anchor_id <- mp$anchor_row
  mp$uid <- NULL
  um <- suppressWarnings(as.numeric(cert$unassigned_max_pct))
  id <- tryCatch(lcqc::lcqc_identify_peaks(summary$peaks, mp, unassigned_max_pct = if (length(um) && !is.na(um)) um else 0.5),
                 error = function(e) NULL)
  if (is.null(id)) return(NULL)
  st <- db_meth_sp_table(sp)$table
  n <- NROW(sp)
  ev <- data.frame(row = seq_len(n), value = rep(NA_real_, n), value_printed = rep(NA_character_, n),
                   pass = rep(NA_integer_, n), problem = rep(NA_character_, n), ok = rep(FALSE, n),
                   stringsAsFactors = FALSE)
  rows <- list()
  for (i in seq_len(nrow(st))) {
    r <- tryCatch(lcqc:::.lcqc_def_specs_in(st[i, , drop = FALSE]), error = function(e) NULL)
    if (is.null(r)) next
    r$spec_id <- i
    r$peak_id <- match(tolower(r$peak), tolower(mp$name))
    r$peak2_id <- match(tolower(r$peak2), tolower(mp$name))
    if ((!is.na(r$peak) && is.na(r$peak_id)) || (!is.na(r$peak2) && is.na(r$peak2_id))) next
    rows[[length(rows) + 1L]] <- r
  }
  if (length(rows)) {
    sin <- do.call(rbind, rows)
    e <- tryCatch(lcqc::lcqc_spec_eval(summary, id, sin, run_values = list(bp_unit = cert$bp_unit %||% "bar")),
                  error = function(e) NULL)
    if (!is.null(e)) {
      j <- match(e$spec_id, ev$row)
      ev$value[j] <- e$value
      ev$value_printed[j] <- e$value_printed
      ev$pass[j] <- e$pass
      ev$problem[j] <- e$problem
      ev$ok[j] <- TRUE
    }
  }
  list(ident = id, eval = ev, mp = mp)
}

# "%RSD limit at n = 3/4/5/6" of a replicate row.
db_meth_rsd_limits <- function(rule, b, upper, lang = "en") {
  rule <- if (.db_meth_blank(rule)) "fixed" else rule
  vals <- vapply(3:6, function(n) {
    r <- tryCatch(lcqc::lcqc_rsd_limit(rule, n, b = if (is.na(b)) NULL else b, limit6 = if (is.na(upper)) NULL else upper),
                  error = function(e) NULL)
    if (is.null(r) || is.na(r$limit)) NA_real_ else r$limit
  }, 0)
  if (all(is.na(vals))) return("")
  paste(ifelse(is.na(vals), "\u2014", db_fmt_num(vals, lang, 2)), collapse = " / ")
}

# The rows tab 9's specification texts give (peak metrics per peak; Rs between a peak and the one before), and rows
# of the missing types (empty limits, to be filled or removed). 'pk': the editor's peaks in tab 9's order.
db_meth_tab9_specs <- function(tab9, pk, res_metric = NA, lang = "en", have = db_meth_sp_empty()) {
  out <- list()
  key <- function(m, p, p2) tolower(paste(m, p, p2, sep = "\r"))
  seen <- key(have$metric, have$peak, have$peak2)
  add <- function(metric, peak = "", peak2 = "", limits = "") {
    k <- key(metric, peak, peak2)
    if (k %in% seen) return(invisible(NULL))
    seen <<- c(seen, k)
    out[[length(out) + 1L]] <<- list(metric = metric, peak = peak, peak2 = peak2, limits = limits)
  }
  rm <- if (.db_meth_blank(res_metric)) "Rs_USP" else res_metric
  n <- NROW(pk)
  skipped <- character(0)
  if (n) {
    for (m in names(DB_METH_TAB9)) {
      txt <- tab9$specs[[m]] %||% ""
      if (!isTRUE(tab9$metrics[[m]]) || !nzchar(trimws(txt))) next
      lim <- tryCatch(lcqc:::.rpt_split_spec(txt, n, lang = lang, m = m)$limits, error = function(e) NULL)
      if (is.null(lim)) { skipped <- c(skipped, m); next }
      met <- if (DB_METH_TAB9[[m]] == "res") rm else DB_METH_TAB9[[m]]
      for (i in seq_len(n)) {
        if (!nzchar(trimws(lim[i])) || identical(pk$role[i], "void")) next
        if (DB_METH_TAB9[[m]] == "res") {
          if (i > 1) add(met, pk$name[i - 1], pk$name[i], trimws(lim[i]))
        } else add(met, pk$name[i], "", trimws(lim[i]))
      }
    }
  }
  # the missing types (2.5 step 4): k, Rs, alpha, p/v, number of peaks, tR window, back pressure
  an <- pk$name[pk$role != "void"]
  have_m <- c(have$metric, vapply(out, `[[`, "", "metric"))
  if (length(an) && !"k" %in% have_m) add("k", an[1])
  if (length(an) >= 2) {
    if (!any(grepl("^Rs_", have_m))) add(rm, an[1], an[2])
    if (!"alpha" %in% have_m) add("alpha", an[1], an[2])
    if (!"pv" %in% have_m) add("pv", an[1], an[2])
  }
  if (!"n_peaks" %in% have_m) add("n_peaks")
  if (n && !"rt" %in% have_m) add("rt", pk$name[1])
  if (!"bp" %in% have_m) add("bp")
  structure(out, skipped = skipped)
}

# ---- the module -------------------------------------------------------------------------------------------------------

db_method_editor_server <- function(id, i18n, version = shiny::reactive(NULL), active = shiny::reactive(TRUE),
                                    main_input = NULL, main_session = NULL, sync = NULL, current_fun = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    ud <- session$userData
    db_app_init(session)
    tr <- function(x) i18n$t(x)
    trp <- db_tr(session)
    lang <- function() db_lang(main_session %||% session)
    root <- main_session %||% session
    if (is.null(current_fun)) current_fun <- function() db_meth_current(root, main_input %||% root$input)
    notify <- function(text) {
      tryCatch(showNotification(text, duration = 6, session = session), error = function(e) NULL)
      ud$lcqc_db_last_note <- text
    }
    title <- function() trp("Method definition")

    ed <- reactiveValues(vid = NULL, row_version = NULL, remote_rv = NULL, status = NULL, name = NULL,
                         pk = db_meth_pk_empty(), sp = db_meth_sp_empty(), cert = list(), dirty = FALSE,
                         pk_struct = 0L, sp_struct = 0L, cert_struct = 0L)
    keys <- local({ n <- 0L; function(k = 1L) { out <- n + seq_len(k); n <<- n + k; out } })
    seed_env <- new.env(parent = emptyenv())
    seen <- new.env(parent = emptyenv())

    db_now <- reactive(ud$lcqc_db())
    schema_ok <- reactive({
      db <- db_now()
      !is.null(db) && isTRUE(suppressWarnings(as.integer(db$schema %||% NA)) >= 2L)
    })
    def <- reactive({
      vid <- version()
      req(active(), !is.null(vid), schema_ok())
      ud$lcqc_db_rev()
      db_call(lcqc::lcqc_db_method_definition, vid, session = session, alert = FALSE)
    })
    load_def <- function(d) {
      ed$vid <- d$version$version_id
      ed$row_version <- d$version$row_version
      ed$remote_rv <- d$version$row_version
      ed$status <- d$version$status
      ed$name <- paste0(d$version$method_name, " v", d$version$version_no)
      ed$pk <- db_meth_pk_from_def(d$peaks, keys(NROW(d$peaks)))
      ed$sp <- db_meth_sp_from_def(d$specs, keys(NROW(d$specs)), lang())
      ed$cert <- db_meth_cert_from_def(d)
      ed$dirty <- FALSE
      # Phase 6 (E3): a version just made from a test mix whose peaks were not saved gets them here, with their
      # lineages, as unsaved edits (db_testmix_method_server() -> seed())
      sd <- seed_env$x
      if (!is.null(sd) && identical(as.numeric(sd$vid), as.numeric(d$version$version_id))) {
        seed_env$x <- NULL
        if (!NROW(d$peaks) && NROW(sd$peaks)) {
          ed$pk <- db_testmix_pk_model(sd$peaks, keys(NROW(sd$peaks)))
          # ... and the preset's parameters as information specifications without limits (LCQC 1.4.0)
          if (!NROW(d$specs)) {
            rows <- tryCatch(db_testmix_info_rows(ed$pk, NULL, lang()), error = function(e) NULL)
            if (NROW(rows)) ed$sp <- db_testmix_param_sp(rows, keys(nrow(rows)), 1)
          }
          ed$dirty <- TRUE
        }
      }
      ed$pk_struct <- ed$pk_struct + 1L
      ed$sp_struct <- ed$sp_struct + 1L
      ed$cert_struct <- ed$cert_struct + 1L
    }
    observeEvent(def(), {
      d <- def()
      if (is.null(d)) return()
      same <- identical(as.numeric(d$version$version_id), as.numeric(isolate(ed$vid)))
      if (!same || !isTRUE(isolate(ed$dirty))) load_def(d) else {
        ed$status <- d$version$status
        ed$remote_rv <- d$version$row_version
      }
    })
    observeEvent(version(), if (is.null(version())) ed$vid <- NULL, ignoreNULL = FALSE)

    editable <- reactive({
      identical(ed$status, "draft") && is.null(db_readonly_reason(session, tr))
    })
    current <- reactive({
      req(active(), !is.null(ed$vid))
      input$refresh
      if (!is.null(sync)) {
        tryCatch({ sync$integration$completed; sync$metrics$completed }, error = function(e) NULL)
      }
      tryCatch(current_fun(), error = function(e) NULL)
    })
    problems <- reactive({
      req(!is.null(ed$vid))
      db_meth_check(ed$pk, ed$sp, ed$cert)
    })
    live <- reactive({
      cur <- current()
      if (is.null(cur$summary)) return(NULL)
      db_meth_live(cur$summary, ed$pk, ed$sp, ed$cert)
    })
    ud$lcqc_meth <- list(peaks = reactive(ed$pk), specs = reactive(ed$sp), cert = reactive(ed$cert),
                         problems = problems, live = live, dirty = reactive(ed$dirty), current = current)

    # ---- layout ----
    output$body <- renderUI({
      vid <- version()
      if (is.null(vid) || !isTRUE(active())) return(NULL)
      if (!schema_ok()) return(div(class = "lcqc-meth", db_p3_upgrade_note(tr)))
      req(!is.null(ed$vid))
      ro <- !editable()
      div(class = "lcqc-meth",
          div(class = "lcqc-db-toolbar",
              tags$strong(tr("Method definition")), " ", db_help_icon("db_method_help", i18n), " ",
              if (!ro) tagList(db_write_button(ns("save"), tr("Save the definition"), "floppy-disk", session, tr,
                                               class = "btn-primary btn-sm"),
                               actionButton(ns("revert"), tr("Undo changes"), icon = icon("rotate-left"),
                                            class = "btn-default btn-sm")),
              actionButton(ns("preview"), tr("Preview certificate"), icon = icon("file-pdf"), class = "btn-default btn-sm"),
              if (!ro) actionButton(ns("try_files"), tr("Try on files..."), icon = icon("vial"), class = "btn-default btn-sm")),
          uiOutput(ns("state_note")),
          uiOutput(ns("problems")),
          tabsetPanel(id = ns("sec"), type = "pills",
                      tabPanel(tr("Peaks"), value = "peaks",
                               if (!ro) div(class = "lcqc-db-toolbar",
                                            actionButton(ns("pk_take"), tr("Take peaks from the loaded chromatogram"),
                                                         icon = icon("arrow-down"), class = "btn-default btn-sm"),
                                            actionButton(ns("pk_add"), tr("Add peak"), icon = icon("plus"),
                                                         class = "btn-default btn-sm")),
                               div(class = "lcqc-meth-scroll", uiOutput(ns("pk_grid"))),
                               uiOutput(ns("pk_ident")),
                               plotOutput(ns("pk_plot"), height = "260px")),
                      tabPanel(tr("Specifications"), value = "specs",
                               if (!ro) div(class = "lcqc-db-toolbar",
                                            actionButton(ns("sp_take"), tr("Take specs from tab 9"),
                                                         icon = icon("arrow-down"), class = "btn-default btn-sm"),
                                            actionButton(ns("sp_add"), tr("Add specification"), icon = icon("plus"),
                                                         class = "btn-default btn-sm"),
                                            uiOutput(ns("sp_tm_btn"), inline = TRUE)),
                               div(class = "lcqc-meth-scroll", uiOutput(ns("sp_grid"))),
                               uiOutput(ns("sp_live"))),
                      tabPanel(tr("Certificate"), value = "cert", uiOutput(ns("cert_form")))))
    })
    output$state_note <- renderUI({
      req(!is.null(ed$vid))
      notes <- list()
      if (!identical(ed$status, "draft")) {
        notes <- c(notes, list(tags$p(class = "lcqc-db-muted", icon("lock"), " ",
                                      tr("An approved version cannot be changed: make a new version."))))
      } else if (!is.null(db_readonly_reason(session, tr))) {
        notes <- c(notes, list(tags$p(class = "lcqc-db-muted", icon("lock"), " ", db_readonly_reason(session, tr))))
      }
      if (isTRUE(ed$dirty)) notes <- c(notes, list(tags$p(class = "lcqc-meth-note", icon("pen"), " ", tr("Unsaved changes."))))
      if (isTRUE(ed$dirty) && !identical(as.numeric(ed$remote_rv), as.numeric(ed$row_version))) {
        notes <- c(notes, list(tags$p(class = "lcqc-db-err", tr("This version was changed on another computer. Undo changes shows the current values."))))
      }
      tagList(notes)
    })

    # ---- problems: the list and the marked cells ----
    output$problems <- renderUI({
      pr <- problems()
      if (!nrow(pr)) return(div(class = "lcqc-meth-problems lcqc-db-ok", icon("check"), " ", tr("No problems found.")))
      L <- lang()
      save_err <- pr$severity == "error" & !pr$code %in% DB_METH_APPROVAL_CODES
      appr <- pr$severity == "error" & !save_err
      where <- function(i) {
        t <- switch(pr$table[i], peaks = tr("Peaks"), specs = tr("Specifications"), cert = tr("Certificate"), pr$table[i])
        if (is.na(pr$row[i])) t else paste0(t, ", ", tr("row"), " ", pr$row[i])
      }
      item <- function(i, cls) tags$li(class = cls, tags$strong(where(i)), ": ", db_lbl(L, "method_check", pr$code[i]),
                                       tags$span(class = "lcqc-db-muted", paste0(" (", pr$message[i], ")")))
      grp <- function(sel, head, cls) if (any(sel)) tagList(tags$div(tags$strong(head)),
                                                            tags$ul(lapply(which(sel), item, cls = cls)))
      div(class = "lcqc-meth-problems",
          grp(save_err, tr("To correct before saving:"), "lcqc-meth-err"),
          grp(appr, tr("To correct before approval:"), "lcqc-meth-err"),
          grp(pr$severity == "warning", tr("Approval asks for a confirmation:"), "lcqc-meth-warn"))
    })
    output$marks <- renderUI({
      req(!is.null(ed$vid))
      pr <- problems()
      if (!nrow(pr)) return(NULL)
      ids <- vapply(seq_len(nrow(pr)), function(i) db_meth_cell_id(pr$table[i], pr$row[i], pr$field[i], ed$pk, ed$sp), "")
      ok <- !is.na(ids)
      if (!any(ok)) return(NULL)
      css <- paste0("#", ns(ids[ok]), " { border: 2px solid ", ifelse(pr$severity[ok] == "error", "#d9534f", "#f0ad4e"),
                    " !important; }", collapse = "\n")
      tags$style(HTML(css))
    })

    # ---- grids ----
    cell <- function(prefix, field, kind, key, value, choices = NULL, ro = FALSE) {
      id <- paste0(prefix, field, "_", key)
      if (ro) {
        txt <- if (kind == "chk") (if (isTRUE(value)) "\u2713" else "") else
          if (kind == "select" && !is.null(choices)) {
            ch <- unlist(choices)
            nm <- names(ch)[match(.db_meth_chr(value), ch)]
            if (length(nm) && !is.na(nm) && nzchar(nm)) nm else .db_meth_chr(value)
          } else if (kind == "num") (if (is.na(value)) "" else format(value, digits = 6)) else .db_meth_chr(value)
        return(tags$td(txt))
      }
      w <- switch(kind,
                  num = div(class = if (field == "seq") "lcqc-meth-seq" else "lcqc-meth-num",
                            numericInput(ns(id), NULL, value = if (is.na(value)) NA else value, step = "any")),
                  text = div(class = "lcqc-meth-txt", textInput(ns(id), NULL, value = .db_meth_chr(value))),
                  select = {
                    v <- .db_meth_chr(value)
                    flat <- unlist(choices)
                    if (!v %in% flat) choices <- c(if (is.list(choices)) stats::setNames(list(v), v) else stats::setNames(v, v), choices)
                    selectInput(ns(id), NULL, choices = choices, selected = v, selectize = FALSE)
                  },
                  chk = checkboxInput(ns(id), NULL, value = isTRUE(value)))
      tags$td(w)
    }
    code_choices <- function(group, codes, blank = FALSE) {
      ch <- stats::setNames(codes, db_lbl(lang(), group, codes))
      if (blank) c(stats::setNames("", "\u2014"), ch) else ch
    }
    metric_choices <- function() {
      m <- lcqc::lcqc_spec_metrics()
      L <- lang()
      out <- lapply(unique(m$scope), function(s) {
        mm <- m$metric[m$scope == s]
        stats::setNames(mm, db_lbl(L, "metric", mm))
      })
      names(out) <- db_lbl(L, "spec_scope", unique(m$scope))
      c(list("\u2014" = ""), out)
    }
    del_button <- function(input_id, key) {
      tags$td(tags$button(type = "button", class = "lcqc-meth-del", title = tr("Remove"),
                          onclick = sprintf("Shiny.setInputValue('%s', %d, {priority: 'event'})", ns(input_id), key),
                          icon("xmark")))
    }
    output$pk_grid <- renderUI({
      ed$pk_struct
      ro <- !editable()
      pk <- isolate(ed$pk)
      if (!nrow(pk)) return(tags$p(class = "lcqc-db-muted", tr("No named peaks yet.")))
      codes <- lcqc::lcqc_db_codes()
      ch <- list(role = code_choices("peak_role", codes$peak_role), id_by = code_choices("ident_by", codes$ident_by),
                 pick = code_choices("ident_pick", codes$ident_pick))
      tags$table(class = "lcqc-meth-grid",
                 tags$thead(tags$tr(lapply(DB_METH_PK_HEAD, function(h) tags$th(tr(h))), if (!ro) tags$th())),
                 tags$tbody(lapply(seq_len(nrow(pk)), function(i) {
                   tags$tr(lapply(names(DB_METH_PK_FIELDS), function(f) {
                     cell("pk_", f, DB_METH_PK_FIELDS[[f]], pk$key[i], pk[[f]][i], ch[[f]], ro)
                   }), if (!ro) del_button("pk_del", pk$key[i]))
                 })))
    })
    pk_names <- reactive(ed$pk$name)
    output$sp_grid <- renderUI({
      ed$sp_struct
      nm <- pk_names()
      ro <- !editable()
      sp <- isolate(ed$sp)
      if (!nrow(sp)) return(tags$p(class = "lcqc-db-muted", tr("No specifications yet.")))
      codes <- lcqc::lcqc_db_codes()
      pch <- c(stats::setNames("", "\u2014"), stats::setNames(nm[nzchar(nm)], nm[nzchar(nm)]))
      ch <- list(metric = metric_choices(), peak = pch, peak2 = pch,
                 limit_rule = code_choices("limit_rule", codes$limit_rule),
                 severity = code_choices("spec_severity", codes$spec_severity))
      tags$table(class = "lcqc-meth-grid",
                 tags$thead(tags$tr(lapply(DB_METH_SP_HEAD, function(h) tags$th(tr(h))), if (!ro) tags$th())),
                 tags$tbody(lapply(seq_len(nrow(sp)), function(i) {
                   tags$tr(lapply(names(DB_METH_SP_FIELDS), function(f) {
                     cell("sp_", f, DB_METH_SP_FIELDS[[f]], sp$key[i], sp[[f]][i], ch[[f]], ro)
                   }), if (!ro) del_button("sp_del", sp$key[i]))
                 })))
    })

    # Cell edits -> the model (only inputs whose value changed since they were drawn or last read).
    # A run caused by a new drawing of the grid (rows added, removed or reloaded) only notes the values the inputs
    # hold ('rebind'): until the browser has drawn the grid again they may still hold the values of the rows drawn
    # before. Later runs take every input whose value differs from the one noted.
    apply_cells <- function(prefix, fields, model, rebind = FALSE) {
      m <- model
      changed <- character(0)
      for (i in seq_len(nrow(m))) for (f in names(fields)) {
        id <- paste0(prefix, f, "_", m$key[i])
        v <- input[[id]]
        if (is.null(v)) next
        if (exists(id, envir = seen, inherits = FALSE) && identical(v, seen[[id]])) next
        seen[[id]] <- v
        if (rebind) next
        v <- .db_meth_coerce(fields[[f]], v)
        if (.db_meth_same(m[[f]][i], v)) next
        changed <- c(changed, paste0(i, ":", f, ":", .db_meth_chr(m[[f]][i])))
        m[[f]][i] <- v
      }
      list(model = m, changed = changed)
    }
    drawn <- new.env(parent = emptyenv())
    redrawn <- function(what, token) {
      new <- !identical(drawn[[what]], token)
      drawn[[what]] <- token
      new
    }
    observe({
      tok <- paste(ed$pk_struct, editable())
      req(nrow(isolate(ed$pk)) > 0, editable())
      for (f in names(DB_METH_PK_FIELDS)) for (k in isolate(ed$pk$key)) input[[paste0("pk_", f, "_", k)]]
      rb <- redrawn("pk", tok)
      r <- apply_cells("pk_", DB_METH_PK_FIELDS, isolate(ed$pk), rebind = rb)
      if (!length(r$changed)) return()
      # a renamed peak keeps its specifications and anchors
      sp <- isolate(ed$sp)
      pk <- r$model
      sp_ch <- FALSE
      for (ch in r$changed) {
        p <- strsplit(ch, ":", fixed = TRUE)[[1]]
        if (p[2] != "name") next
        old <- paste(p[-(1:2)], collapse = ":")
        new <- pk$name[as.integer(p[1])]
        if (!nzchar(old)) next
        hit <- function(x) !is.na(x) & nzchar(x) & tolower(x) == tolower(old)
        if (any(hit(sp$peak)) || any(hit(sp$peak2))) {
          sp$peak[hit(sp$peak)] <- new
          sp$peak2[hit(sp$peak2)] <- new
          sp_ch <- TRUE
        }
        pk$anchor[hit(pk$anchor)] <- new
      }
      ed$pk <- pk
      if (sp_ch) ed$sp <- sp
      ed$dirty <- TRUE
    })
    observe({
      tok <- paste(ed$sp_struct, paste(pk_names(), collapse = "|"), editable())
      req(nrow(isolate(ed$sp)) > 0, editable())
      for (f in names(DB_METH_SP_FIELDS)) for (k in isolate(ed$sp$key)) input[[paste0("sp_", f, "_", k)]]
      rb <- redrawn("sp", tok)
      r <- apply_cells("sp_", DB_METH_SP_FIELDS, isolate(ed$sp), rebind = rb)
      if (!length(r$changed)) return()
      sp <- r$model
      # a computed %RSD rule needs 2 decimals (2.4): set them
      for (i in which(sp$limit_rule %in% c("rsdmax", "jp_reduced") & !(sp$decimals %in% 2))) {
        sp$decimals[i] <- 2
        updateNumericInput(session, paste0("sp_decimals_", sp$key[i]), value = 2)
      }
      ed$sp <- sp
      ed$dirty <- TRUE
    })
    observe({
      tok <- paste(ed$cert_struct, editable())
      req(editable())
      for (id in names(DB_METH_CERT_INPUTS)) input[[id]]
      rebind <- redrawn("cert", tok)
      cert <- isolate(ed$cert)
      changed <- FALSE
      for (id in names(DB_METH_CERT_INPUTS)) {
        v <- input[[id]]
        if (is.null(v)) next
        if (exists(id, envir = seen, inherits = FALSE) && identical(v, seen[[id]])) next
        seen[[id]] <- v
        if (rebind) next
        f <- DB_METH_CERT_INPUTS[[id]]
        if (f == "bp_corrected") v <- isTRUE(v)
        if (f %in% c("replicates", "unassigned_max_pct")) v <- suppressWarnings(as.numeric(v))
        if (.db_meth_same(cert[[f]], v)) next
        cert[[f]] <- if (.db_meth_blank(v)) NA else v
        changed <- TRUE
      }
      if (changed) {
        ed$cert <- cert
        ed$dirty <- TRUE
      }
    })
    observeEvent(input$pk_del, {
      req(editable())
      ed$pk <- ed$pk[ed$pk$key != input$pk_del, , drop = FALSE]
      ed$pk_struct <- ed$pk_struct + 1L
      ed$dirty <- TRUE
    })
    observeEvent(input$sp_del, {
      req(editable())
      ed$sp <- ed$sp[ed$sp$key != input$sp_del, , drop = FALSE]
      ed$sp_struct <- ed$sp_struct + 1L
      ed$dirty <- TRUE
    })
    next_seq <- function(x) if (length(x) && any(!is.na(x))) max(x, na.rm = TRUE) + 1 else 1
    observeEvent(input$pk_add, {
      req(editable())
      ed$pk <- rbind(ed$pk, db_meth_pk_row(keys(), next_seq(ed$pk$seq)))
      ed$pk_struct <- ed$pk_struct + 1L
      ed$dirty <- TRUE
    })
    observeEvent(input$sp_add, {
      req(editable())
      ed$sp <- rbind(ed$sp, db_meth_sp_row(keys(), next_seq(ed$sp$seq)))
      ed$sp_struct <- ed$sp_struct + 1L
      ed$dirty <- TRUE
    })

    # ---- Take peaks / Take specs ----
    no_file <- function() db_alert(session, title(), trp("Load a chromatogram and process it in tabs 1-8 first."), "warning")
    observeEvent(input$pk_take, {
      req(editable())
      cur <- current()
      pk <- cur$summary$peaks
      if (!is.data.frame(pk) || !nrow(pk)) return(no_file())
      t9 <- cur$tab9 %||% list()
      no <- db_meth_tab9_peaks(t9$indices, pk$peak_no)
      rt <- pk$rt[match(no, pk$peak_no)]
      nms <- .db_meth_split(t9$names)
      conc <- .db_meth_split(t9$concs)
      k <- db_meth_k(cur$summary, no, rt)
      void <- which(!is.na(k) & k < 0.3)[1]
      old <- isolate(ed$pk)
      kk <- keys(length(no))
      rows <- lapply(seq_along(no), function(i) {
        nm <- if (i <= length(nms) && nzchar(nms[i])) nms[i] else paste(trp("Peak"), no[i])
        j <- match(tolower(nm), tolower(old$name))
        db_meth_pk_row(kk[i], i, nm, rt[i], role = if (!is.na(void) && i == void) "void" else "analyte",
                       conc = if (i <= length(conc)) conc[i] else "", uid = if (is.na(j)) NA_character_ else old$uid[j],
                       lineage = if (is.na(j)) NA_character_ else old$lineage_uid[j])
      })
      ed$pk <- do.call(rbind, rows)
      ed$pk_struct <- ed$pk_struct + 1L
      ed$dirty <- TRUE
      notify(sprintf(trp("%s peaks taken from the loaded chromatogram."), length(no)))
    })
    observeEvent(input$sp_take, {
      req(editable())
      pk <- isolate(ed$pk)
      if (!nrow(pk)) return(db_alert(session, title(), trp("Take the peaks first: the specifications name them."), "warning"))
      cur <- current()
      t9 <- cur$tab9 %||% db_meth_tab9(main_input %||% root$input)
      pk <- pk[order(pk$seq, pk$key), , drop = FALSE]
      add <- db_meth_tab9_specs(t9, pk, isolate(ed$cert$res_metric), lang(), isolate(ed$sp))
      sp <- isolate(ed$sp)
      s0 <- next_seq(sp$seq)
      kk <- keys(length(add))
      for (i in seq_along(add)) {
        a <- add[[i]]
        sp <- rbind(sp, db_meth_sp_row(kk[i], s0 + i - 1, a$metric, a$peak, a$peak2, a$limits))
      }
      ed$sp <- sp
      ed$sp_struct <- ed$sp_struct + 1L
      ed$dirty <- TRUE
      sk <- attr(add, "skipped")
      notify(paste(sprintf(trp("%s specifications added."), length(add)),
                   if (length(sk)) paste(trp("Not read (the number of values does not match the peaks):"), paste(sk, collapse = ", "))))
    })

    # ---- live values: identification, plot, specification values ----
    output$pk_ident <- renderUI({
      lv <- live()
      if (is.null(lv)) return(tags$p(class = "lcqc-meth-note", tr("Load and process a chromatogram to see the windows and the values on it.")))
      id <- lv$ident
      un <- attr(id, "unassigned")
      L <- lang()
      fl <- attr(id, "flags")
      tags$p(class = "lcqc-meth-note",
             sprintf(tr("Named peaks found: %s of %s. Unassigned peaks: %s."), sum(!is.na(id$peak_no)), nrow(id),
                     if (is.null(un)) 0L else nrow(un)),
             if (length(fl)) tags$span(" ", paste(db_flag_text(fl, L), collapse = "; ")))
    })
    output$pk_plot <- renderPlot({
      cur <- current()
      ch <- cur$bundle$chromatogram %||% cur$chromatogram
      req(is.data.frame(ch), nrow(ch))
      y <- if ("corrected" %in% names(ch) && any(!is.na(ch$corrected))) ch$corrected else ch$signal
      graphics::par(mar = c(3, 3, 1, 1), mgp = c(1.8, 0.6, 0))
      graphics::plot(ch$time, y, type = "n", xlab = "min", ylab = "", bty = "l")
      lv <- live()
      pk <- ed$pk
      usr <- graphics::par("usr")
      if (!is.null(lv)) {
        id <- lv$ident
        for (i in seq_len(nrow(pk))) {
          lo <- pk$lo[i]
          hi <- pk$hi[i]
          if (identical(pk$id_by[i], "rrt")) {
            a <- match(tolower(pk$anchor[i]), tolower(pk$name))
            art <- if (!is.na(a)) id$rt[a] else NA
            if (is.na(art)) next
            lo <- lo * art
            hi <- hi * art
          }
          if (is.na(lo) || is.na(hi)) next
          graphics::rect(lo, usr[3], hi, usr[4], col = grDevices::adjustcolor("#337ab7", 0.18), border = NA)
          graphics::text((lo + hi) / 2, usr[4], pk$name[i], pos = 1, cex = 0.75, col = "#245580")
        }
      }
      graphics::lines(ch$time, y, col = "grey25")
      if (!is.null(lv)) {
        un <- attr(lv$ident, "unassigned")
        if (NROW(un)) {
          yy <- stats::approx(ch$time, y, un$rt)$y
          graphics::points(un$rt, yy, col = "#d9534f", pch = 19)
          graphics::text(un$rt, yy, un$peak_no, pos = 3, col = "#d9534f", cex = 0.75)
        }
      }
    })
    output$sp_live <- renderUI({
      sp <- ed$sp
      if (!nrow(sp)) return(NULL)
      lv <- live()
      L <- lang()
      st <- db_meth_sp_table(sp)$table
      rsd <- grepl("^rsd_", sp$metric)
      res_txt <- function(i) {
        if (is.null(lv) || !isTRUE(lv$eval$ok[i])) return("")
        e <- lv$eval[i, ]
        if (!is.na(e$pass)) {
          return(as.character(tags$span(class = if (e$pass == 1) "lcqc-meth-pass" else "lcqc-meth-fail",
                                        if (e$pass == 1) paste("\u2713", db_lbl(L, "verdict", "pass")) else paste("\u2717", db_lbl(L, "verdict", "fail")))))
        }
        if (!is.na(e$problem)) db_lbl(L, "spec_problem", e$problem) else ""
      }
      lims <- tryCatch(lcqc::lcqc_spec_format(data.frame(lower = st$lower, upper = st$upper, lower_incl = st$lower_incl,
                                                          upper_incl = st$upper_incl,
                                                          decimals = ifelse(is.na(st$decimals), 0, st$decimals)), lang = L),
                       error = function(e) rep(NA_character_, nrow(st)))
      df <- data.frame(seq = sp$seq,
                       metric = ifelse(nzchar(sp$metric), db_lbl(L, "metric", sp$metric), ""),
                       peaks = ifelse(nzchar(sp$peak2), paste(sp$peak, "/", sp$peak2), sp$peak),
                       limits = .db_meth_chr(lims),
                       value = if (is.null(lv)) "" else ifelse(is.na(lv$eval$value), "",
                                                                db_fmt_num(lv$eval$value, L, st$decimals)),
                       result = vapply(seq_len(nrow(sp)), res_txt, ""),
                       rsd = ifelse(rsd, vapply(seq_len(nrow(sp)), function(i) db_meth_rsd_limits(st$limit_rule[i], st$rule_b[i], st$upper[i], L), ""), ""),
                       stringsAsFactors = FALSE)
      head <- c(tr("No."), tr("Metric"), tr("Peak"), tr("Limits"), tr("Value on the loaded chromatogram"), tr("Result"),
                tr("%RSD limit at n = 3 / 4 / 5 / 6"))
      tagList(
        tags$h5(tags$strong(tr("Values on the loaded chromatogram"))),
        if (is.null(lv)) tags$p(class = "lcqc-meth-note", tr("Load and process a chromatogram to see the windows and the values on it.")),
        tags$table(class = "table table-condensed lcqc-db-table",
                   tags$thead(tags$tr(lapply(head, tags$th))),
                   tags$tbody(lapply(seq_len(nrow(df)), function(i) tags$tr(
                     tags$td(df$seq[i]), tags$td(df$metric[i]), tags$td(df$peaks[i]), tags$td(df$limits[i]),
                     tags$td(df$value[i]), tags$td(HTML(df$result[i])), tags$td(df$rsd[i]))))),
        if (any(sp$limit_rule %in% "rsdmax")) tags$p(class = "lcqc-meth-note", icon("circle-info"), " ", tr(DB_METH_RSDMAX_NOTE)))
    })

    # ---- certificate section ----
    templates <- reactive({
      req(!is.null(ed$vid))
      ud$lcqc_db_rev()
      db_call(lcqc::lcqc_db_templates, kind = "column", status = "approved", session = session, alert = FALSE)
    })
    output$cert_form <- renderUI({
      ed$cert_struct
      ro <- !editable()
      cert <- isolate(ed$cert)
      L <- lang()
      codes <- lcqc::lcqc_db_codes()
      tv <- templates()
      tch <- c(stats::setNames("", tr("Default template")),
               if (NROW(tv)) stats::setNames(as.character(tv$template_id), tv$name))
      an <- db_call(lcqc::lcqc_db_analyses, limit = 300L, session = session, alert = FALSE)
      ach <- c(stats::setNames("", "\u2014"),
               if (NROW(an)) stats::setNames(as.character(an$analysis_id),
                                             paste0(sprintf("A-%06d", as.integer(an$analysis_id)), " \u00b7 ",
                                                    .db_meth_chr(an$serial))))
      ref <- if (.db_meth_blank(cert$reference_analysis)) "" else as.character(cert$reference_analysis)
      if (nzchar(ref) && !ref %in% ach) ach <- c(ach, stats::setNames(ref, sprintf("A-%06d", as.integer(ref))))
      chr <- function(x, d = "") if (.db_meth_blank(x)) d else as.character(x)
      if (ro) {
        kv <- list(
          c(tr("Asymmetry"), db_lbl(L, "asym_metric", chr(cert$asym_metric, "\u2014"))),
          c(tr("Plates"), paste(db_lbl(L, "plate_metric", chr(cert$plate_metric, "\u2014")), "\u00b7",
                               db_lbl(L, "plates_per", chr(cert$plates_per, "column")))),
          c(tr("Resolution"), db_lbl(L, "res_metric", chr(cert$res_metric, "\u2014"))),
          c(tr("Certificate template"), { n <- names(tch)[match(chr(cert$cert_template), tch)]; if (is.na(n)) chr(cert$cert_template, "\u2014") else n }),
          c(tr("Expected injections"), paste(chr(cert$replicates, "1"), "\u00b7", db_lbl(L, "replicate_stat", chr(cert$replicate_stat, "mean")))),
          c(tr("Detection"), chr(cert$wl, "\u2014")), c(tr("Test mix"), chr(cert$mix, "\u2014")),
          c(tr("Pressure unit"), paste0(chr(cert$bp_unit, "bar"), if (isTRUE(cert$bp_corrected)) paste0(" (", tr("system pressure subtracted"), ")") else "")),
          c(tr("Unassigned peak threshold (area %)"), chr(cert$unassigned_max_pct, "0.5")),
          c(tr("Reference analysis"), if (nzchar(ref)) sprintf("A-%06d", as.integer(ref)) else "\u2014"))
        return(div(class = "lcqc-db-kv", lapply(kv, function(x) tagList(tags$span(x[1]), tags$span(x[2])))))
      }
      tagList(
        fluidRow(
          column(6,
                 radioButtons(ns("cf_asym"), tr("Asymmetry"), choiceValues = codes$asym_metric,
                              choiceNames = as.list(db_lbl(L, "asym_metric", codes$asym_metric)), selected = chr(cert$asym_metric)),
                 selectInput(ns("cf_plate"), tr("Plates"), choices = code_choices("plate_metric", codes$plate_metric, blank = TRUE),
                             selected = chr(cert$plate_metric), selectize = FALSE),
                 radioButtons(ns("cf_per"), tr("Plates are printed"), choiceValues = codes$plates_per,
                              choiceNames = as.list(db_lbl(L, "plates_per", codes$plates_per)), selected = chr(cert$plates_per, "column"),
                              inline = TRUE),
                 selectInput(ns("cf_res"), tr("Resolution"), choices = code_choices("res_metric", codes$res_metric, blank = TRUE),
                             selected = chr(cert$res_metric), selectize = FALSE),
                 selectInput(ns("cf_template"), tr("Certificate template"), choices = tch, selected = chr(cert$cert_template),
                             selectize = FALSE),
                 numericInput(ns("cf_replicates"), tr("Expected injections"), value = as.numeric(chr(cert$replicates, "1")),
                              min = 1, max = 20, step = 1),
                 radioButtons(ns("cf_stat"), tr("Value printed for several injections"), choiceValues = codes$replicate_stat,
                              choiceNames = as.list(db_lbl(L, "replicate_stat", codes$replicate_stat)),
                              selected = chr(cert$replicate_stat, "mean"), inline = TRUE)),
          column(6,
                 textInput(ns("cf_wl"), paste(tr("Detection"), "*"), value = chr(cert$wl), placeholder = "UV 254 nm", width = "100%"),
                 textInput(ns("cf_mix"), tr("Test mix"), value = chr(cert$mix), width = "100%"),
                 selectInput(ns("cf_bp_unit"), tr("Pressure unit"), choices = c("bar", "psi", "MPa"),
                             selected = chr(cert$bp_unit, "bar"), selectize = FALSE),
                 checkboxInput(ns("cf_bp_corr"), tr("System pressure subtracted"), value = isTRUE(cert$bp_corrected)),
                 numericInput(ns("cf_unassigned"), tr("Unassigned peak threshold (area %)"),
                              value = suppressWarnings(as.numeric(chr(cert$unassigned_max_pct, NA))), min = 0, step = 0.1),
                 tags$p(class = "lcqc-meth-note", tr("Empty: 0.5 %. Peaks no window takes from this share of the area on are flagged.")),
                 selectInput(ns("cf_reference"), tr("Reference analysis (for the retention time deviation)"),
                             choices = ach, selected = ref, selectize = FALSE))))
    })
    # ---- Save, Undo ----
    observeEvent(input$save, {
      req(editable(), !is.null(ed$vid))
      pr <- isolate(problems())
      bad <- pr[pr$severity == "error" & !pr$code %in% DB_METH_APPROVAL_CODES, , drop = FALSE]
      if (nrow(bad)) {
        return(db_alert(session, title(), paste(trp("Correct the marked problems first:"),
                                                paste(unique(db_lbl(lang(), "method_check", bad$code)), collapse = "; ")),
                        "warning"))
      }
      st <- db_meth_sp_table(isolate(ed$sp))$table
      db_call(lcqc::lcqc_db_method_definition_save, isolate(ed$vid), peaks = db_meth_pk_table(isolate(ed$pk)),
              specs = st, cert = db_meth_cert_list(isolate(ed$cert)), row_version = isolate(ed$row_version),
              write = TRUE, session = session, success = function(r) {
                ed$dirty <- FALSE
                ed$row_version <- r$row_version
                notify(paste(trp("Method definition saved:"), isolate(ed$name)))
              })
    })
    observeEvent(input$revert, {
      d <- db_call(lcqc::lcqc_db_method_definition, isolate(ed$vid), session = session)
      if (!is.null(d)) load_def(d)
    })

    # ---- Preview certificate, Try on files ----
    output$preview_pdf <- downloadHandler(
      filename = function() "lcqc-certificate-preview.pdf",
      content = function(file) file.copy(ud$lcqc_meth_preview, file, overwrite = TRUE))
    observeEvent(input$preview, {
      req(!is.null(ed$vid))
      cur <- current()
      vid <- isolate(ed$vid)
      cert <- isolate(ed$cert)
      tv <- isolate(templates())
      tvid <- if (!.db_meth_blank(cert$cert_template) && NROW(tv)) tv$tversion_id[match(as.character(cert$cert_template), as.character(tv$template_id))] else NA
      file <- cur$file
      if (is.null(file) && !is.null(cur$snapshot)) {
        file <- tryCatch({
          s <- cur$snapshot
          if (is.null(s$content$results_bundle)) s$content$results_bundle <- lcqc_results_bundle(s)
          f <- tempfile(pattern = "lcqc_meth_", fileext = ".lcqc")
          lcqc_analysis_write(s, f)
          f
        }, error = function(e) NULL)
      }
      p <- NULL
      if (!is.null(file) && !is.null(cur$column_id)) {
        p <- db_call(lcqc::lcqc_cert_payload_file, file, cur$column_id, method_version = vid, session = session, alert = FALSE)
      }
      sample <- is.null(p)
      if (sample) p <- tryCatch(lcqc::lcqc_cert_sample_payload(), error = function(e) NULL)
      out <- db_call(lcqc::lcqc_db_certificate_preview, payload = p, template = if (!sample || is.na(tvid)) NULL else tvid,
                     lang = lang(), session = session)
      if (is.null(out)) return()
      ud$lcqc_meth_preview <- as.character(out)
      db_modal(session, modalDialog(
        title = trp("Certificate preview"), easyClose = TRUE,
        tags$p(if (sample) trp("A sample certificate: link a column to the loaded analysis to preview its own certificate.")
               else trp("The certificate of the loaded analysis under the saved definition of this version (not numbered).")),
        if (isTRUE(isolate(ed$dirty))) tags$p(class = "lcqc-db-err", trp("Unsaved changes are not in the preview: save first.")),
        footer = tagList(downloadButton(ns("preview_pdf"), trp("Download")), modalButton(trp("Close")))), "method_preview")
    })
    observeEvent(input$try_files, {
      req(!is.null(ed$vid))
      if (isTRUE(isolate(ed$dirty))) {
        return(db_alert(session, title(), trp("Save the changes first: the trial runs the saved definition."), "warning"))
      }
      ud$lcqc_db_actions$batch_wizard(version = isolate(ed$vid), dry_run = TRUE)
    })

    # ---- Phase 6: Add the preset's parameters (named peaks of a test-mix preset; information specs, limits optional) ----
    tm <- reactiveValues(rows = NULL, gen = 0L)
    output$sp_tm_btn <- renderUI({
      ed$pk_struct
      if (!editable() || !nrow(db_testmix_info_rows(isolate(ed$pk)))) return(NULL)
      actionButton(ns("sp_tm"), tr("Add the preset's parameters"), icon = icon("flask"), class = "btn-default btn-sm")
    })
    observeEvent(input$sp_tm, {
      req(editable())
      rows <- db_testmix_info_rows(isolate(ed$pk), isolate(ed$sp), lang())
      if (!nrow(rows)) return(db_alert(session, title(), trp("The named peaks hold no parameters of a test-mix preset."), "info"))
      if (all(rows$exists)) return(db_alert(session, title(), trp("Every parameter of the test mix is a specification already."), "info"))
      tm$rows <- rows
      tm$gen <- tm$gen + 1L
      db_modal(session, db_testmix_info_modal(ns, rows, tm$gen, trp, lang()), "method_testmix_specs")
    })
    observeEvent(input$sp_tm_ok, {
      req(editable(), !is.null(tm$rows))
      rows <- tm$rows
      lim <- vapply(seq_len(nrow(rows)), function(i) {
        v <- input[[paste0("tm_lim_", tm$gen, "_", i)]]
        if (.db_meth_blank(v) || isTRUE(rows$exists[i])) "" else trimws(as.character(v[1]))
      }, "")
      # every parameter not yet a specification; the limits are optional
      use <- which(!(rows$exists %in% TRUE))
      if (!length(use)) return(db_alert(session, title(), trp("Every parameter of the test mix is a specification already."), "info"))
      sp <- isolate(ed$sp)
      ed$sp <- rbind(sp, db_testmix_param_sp(rows[use, , drop = FALSE], keys(length(use)), next_seq(sp$seq), lim[use]))
      ed$sp_struct <- ed$sp_struct + 1L
      ed$dirty <- TRUE
      tm$rows <- NULL
      db_modal_close(session)
      updateTabsetPanel(session, "sec", selected = "specs")
      notify(sprintf(trp("%s specifications added."), length(use)))
    })

    list(dirty = reactive(isTRUE(ed$dirty)),
         seed = function(vid, peaks) { seed_env$x <- list(vid = vid, peaks = peaks); invisible(TRUE) })
  })
}
