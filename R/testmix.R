#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#STANDARD TEST MIXES (Phase 6 part 3, design/phase6_trending_exports_testmixes_spec.md 4): built-in presets (NIST
#SRM 870, the Engelhardt test, the Tanaka test) as data files inst/testmixes/<preset>.json, deterministic lineages of
#their solutes, a test method made from a preset (named peaks, conditions, the preset's parameters as information
#specifications without limits: evaluated, never a pass, until limits are set from measured data), the parameters
#of one analysis (through the derived pair metric k_ratio for the selectivities), the profile of columns from the
#database (per run the newest current analysis that holds the run's lineages; replicate group means), the Tanaka
#radar plot and a PDF profile report in English, Russian and Turkish. No schema change: the lineage of a solute is
#the same in every method made from the preset, so parameters and profiles are found by lineage.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.lcqc_testmix_cache <- new.env(parent = emptyenv())

#The presets in their order of presentation (others follow alphabetically).
.lcqc_testmix_order <- c("srm870", "engelhardt", "tanaka")

#Read and check one preset file (format_version 1). Lineages are not computed here (they need SHA-256).
.lcqc_testmix_read <- function(file) {
  p <- jsonlite::read_json(file, simplifyVector = FALSE)
  bad <- function(msg) stop("Test-mix preset ", basename(file), ": ", msg, ".", call. = FALSE)
  if (!identical(as.integer(p$format_version %||% NA), 1L)) bad("unknown format_version (1 is read)")
  for (k in c("preset", "title", "kind", "reference", "runs")) if (is.null(p[[k]])) bad(paste0("'", k, "' is missing"))
  if (!p$kind %in% c("release", "characterisation")) bad("'kind' must be \"release\" or \"characterisation\"")
  three <- function(x, what) {
    if (!is.list(x) || any(vapply(c("en", "ru", "tr"), function(l) is.na(.lcqc_tm_txt(x[[l]])), logical(1)))) {
      bad(paste0(what, " needs en, ru and tr"))
    }
  }
  three(p$title, "the title")
  sm <- lcqc_spec_metrics()
  runs <- vapply(p$runs, function(r) as.character(r$run %||% NA), "")
  if (anyNA(runs) || anyDuplicated(runs)) bad("every run needs its own 'run'")
  for (r in p$runs) {
    w <- paste0("run ", r$run)
    three(r$title, paste0("the title of ", w))
    cn <- names(r$conditions)
    if (length(setdiff(cn, .lcqc_method_conditions))) bad(paste0(w, ": unknown condition ", setdiff(cn, .lcqc_method_conditions)[1]))
    keys <- vapply(r$solutes, function(s) as.character(s$key %||% NA), "")
    if (!length(keys) || anyNA(keys) || anyDuplicated(keys)) bad(paste0(w, ": every solute needs its own 'key'"))
    roles <- vapply(r$solutes, function(s) as.character(s$role %||% NA), "")
    if (!all(roles %in% c("void", "analyte")) || sum(roles == "void") != 1L) bad(paste0(w, ": one void marker, the others analytes"))
    ord <- vapply(r$solutes, function(s) as.numeric(s$order %||% NA), 0)
    if (anyNA(ord) || anyDuplicated(ord)) bad(paste0(w, ": every solute needs its own 'order'"))
    for (s in r$solutes) three(s$name, paste0("the name of ", s$key))
    for (q in r$params) {
      m <- match(q$metric %||% NA, sm$metric)
      if (is.na(m) || !sm$scope[m] %in% c("peak", "pair")) bad(paste0(w, ": parameter ", q$key, " needs a peak or pair metric"))
      need <- c(q$peak, if (sm$scope[m] == "pair") q$peak2 %||% NA)
      if (length(need) != (if (sm$scope[m] == "pair") 2L else 1L) || !all(need %in% keys)) {
        bad(paste0(w, ": parameter ", q$key, " names a solute that is not in the run"))
      }
      three(q$label, paste0("the label of ", q$key))
    }
  }
  p
}

#Every preset (parsed, cached): a named list in the order of presentation.
.lcqc_testmix_all <- function() {
  if (is.null(.lcqc_testmix_cache$all)) {
    d <- system.file("testmixes", package = "lcqc")
    f <- if (nzchar(d)) list.files(d, pattern = "\\.json$", full.names = TRUE) else character()
    all <- lapply(f, .lcqc_testmix_read)
    names(all) <- vapply(all, function(p) as.character(p$preset), "")
    o <- c(intersect(.lcqc_testmix_order, names(all)), sort(setdiff(names(all), .lcqc_testmix_order)))
    .lcqc_testmix_cache$all <- all[o]
  }
  .lcqc_testmix_cache$all
}

#One preset (parsed), or stop.
.lcqc_testmix_get <- function(preset) {
  all <- .lcqc_testmix_all()
  key <- tolower(as.character(preset)[1])
  if (is.na(key) || !key %in% names(all)) {
    stop("Unknown test-mix preset '", preset, "': use one of ", paste(names(all), collapse = ", "), ".", call. = FALSE)
  }
  all[[key]]
}

#list(p = the preset, r = one of its runs), or stop.
.lcqc_testmix_run <- function(preset, run) {
  p <- .lcqc_testmix_get(preset)
  runs <- vapply(p$runs, function(r) as.character(r$run), "")
  i <- match(as.character(run)[1], runs)
  if (is.na(i)) stop("The preset ", p$preset, " has no run '", run, "' (runs: ", paste(runs, collapse = ", "), ").",
                     call. = FALSE)
  list(p = p, r = p$runs[[i]])
}

#The solutes of a run in their expected order, with lineages: data.frame(solute, name, name_ru, name_tr, cas, role,
#order, lineage_uid).
.lcqc_testmix_solutes <- function(p, r) {
  s <- r$solutes
  d <- data.frame(solute = vapply(s, function(x) as.character(x$key), ""),
                  name = vapply(s, function(x) .lcqc_tm_txt(x$name$en), ""),
                  name_ru = vapply(s, function(x) .lcqc_tm_txt(x$name$ru), ""),
                  name_tr = vapply(s, function(x) .lcqc_tm_txt(x$name$tr), ""),
                  cas = vapply(s, function(x) .lcqc_tm_txt(x$cas), ""),
                  role = vapply(s, function(x) as.character(x$role), ""),
                  order = vapply(s, function(x) as.numeric(x$order), 0), stringsAsFactors = FALSE)
  d <- d[order(d$order), , drop = FALSE]
  d$lineage_uid <- lcqc_testmix_lineage(p$preset, r$run, d$solute)
  rownames(d) <- NULL
  d
}

#The parameters of a run: data.frame(param, metric, scope, peak, peak2, decimals, radar, label, lineage, lineage2).
.lcqc_testmix_param_rows <- function(p, r) {
  q <- r$params
  sm <- lcqc_spec_metrics()
  if (!length(q)) {
    return(data.frame(param = character(), metric = character(), scope = character(), peak = character(),
                      peak2 = character(), decimals = integer(), radar = integer(), label = character(),
                      lineage = character(), lineage2 = character(), stringsAsFactors = FALSE))
  }
  d <- data.frame(param = vapply(q, function(x) as.character(x$key), ""),
                  metric = vapply(q, function(x) as.character(x$metric), ""),
                  peak = vapply(q, function(x) as.character(x$peak), ""),
                  peak2 = vapply(q, function(x) .lcqc_tm_txt(x$peak2), ""),
                  decimals = vapply(q, function(x) as.integer(x$decimals %||% 3L), 0L),
                  radar = vapply(q, function(x) as.integer(x$radar %||% NA_integer_), 0L),
                  label = vapply(q, function(x) .lcqc_tm_txt(x$label$en), ""), stringsAsFactors = FALSE)
  d$scope <- sm$scope[match(d$metric, sm$metric)]
  d$lineage <- lcqc_testmix_lineage(p$preset, r$run, d$peak)
  d$lineage2 <- ifelse(is.na(d$peak2), NA_character_, lcqc_testmix_lineage(p$preset, r$run, ifelse(is.na(d$peak2), "", d$peak2)))
  d[, c("param", "metric", "scope", "peak", "peak2", "decimals", "radar", "label", "lineage", "lineage2")]
}

#' @title Standard test mixes: presets and lineages
#'
#' @description The built-in standard test mixes (Phase 6): NIST SRM 870 (column performance test mixture), the
#' Engelhardt test and the Tanaka test (four runs). A preset gives, per run, the test conditions, the solutes (names
#' in English, Russian and Turkish, CAS number, void marker or analyte, expected elution order) and the parameters
#' LCQC computes from them.
#'
#' @param preset The preset: \code{"srm870"}, \code{"engelhardt"} or \code{"tanaka"}.
#' @param run The run (\code{"1"} to \code{"4"} for Tanaka, \code{"1"} for the others); \code{NULL}: every run.
#' @param solute The key of a solute (e.g. \code{"pentylbenzene"}); a vector gives one lineage per key.
#' @param lang The language of the titles: \code{"en"}, \code{"ru"} or \code{"tr"}.
#'
#' @return \code{lcqc_testmix_presets()}: a \code{data.frame} with one row per run: \code{preset}, \code{run},
#' \code{title} (of the run), \code{preset_title}, \code{kind} (\code{"release"}: it can be a product's QC test;
#' \code{"characterisation"}: recorded with purpose \code{"other"}, never a column's deciding test), \code{n_solutes},
#' \code{n_params}, \code{reference} (the citation) and \code{confirm} (\code{TRUE} when a value of the run still
#' waits for a check against the primary source; the items are in the preset's \code{confirm}).
#' \code{lcqc_testmix_preset()}: the parsed preset (a \code{list}: \code{preset}, \code{title}, \code{kind},
#' \code{reference}, \code{sources}, \code{notes}, \code{confirm}, \code{cert} (certificate choices the method gets)
#' and \code{runs}, each with \code{run}, \code{title}, \code{conditions} (method condition keys), \code{solutes} and
#' \code{params} (\code{key}, \code{metric}, \code{peak}, \code{peak2}, \code{decimals}, \code{label}, \code{meaning},
#' for Tanaka \code{radar} (the axis number) and \code{short})); with \code{run}, only that run, and every solute
#' carries its \code{lineage_uid}. \code{lcqc_testmix_lineage()}: the lineages (32 lowercase hexadecimal characters).
#'
#' @details The lineage of a solute is the first 32 hexadecimal characters of the SHA-256 of
#' \code{"lcqc-testmix/<preset>/<run>/<solute>"}. Every method made from a preset (\code{\link{lcqc_db_method_from_testmix}})
#' in any product carries the same lineage for that solute and run, so that parameters, profiles and trends find the
#' peak by lineage (named-peak selector of \code{\link{lcqc_db_trend}}). The selectivities are \code{k_ratio}
#' parameters, \eqn{k(peak2) / k(peak)} (see \code{\link{lcqc_spec_metrics}}).
#'
#' The preset files are \code{inst/testmixes/<preset>.json} (UTF-8, \code{format_version} 1). Values that could not
#' be checked against the primary source are listed in the preset's \code{confirm} and in the run's \code{confirm}
#' (the condition keys concerned); the methods made from them stay editable.
#'
#' @seealso \code{\link{lcqc_testmix_peaks}}, \code{\link{lcqc_db_method_from_testmix}},
#' \code{\link{lcqc_testmix_params}}, \code{\link{lcqc_db_testmix_profile}}
#' @export
#'
#' @examples
#' lcqc_testmix_presets()[, c("preset", "run", "kind", "n_solutes")]
#' lcqc_testmix_lineage("tanaka", "1", c("butylbenzene", "pentylbenzene"))
#' str(lcqc_testmix_preset("srm870", "1")$runs[[1]]$conditions)
lcqc_testmix_presets <- function(lang = "en") {
  lang <- .lcqc_tm_lang(lang)
  rows <- lapply(.lcqc_testmix_all(), function(p) {
    do.call(rbind, lapply(p$runs, function(r) {
      data.frame(preset = p$preset, run = as.character(r$run), title = .lcqc_tm_txt(r$title[[lang]]),
                 preset_title = .lcqc_tm_txt(p$title[[lang]]), kind = p$kind, n_solutes = length(r$solutes),
                 n_params = length(r$params), reference = .lcqc_tm_txt(p$reference),
                 confirm = length(r$confirm) > 0L, stringsAsFactors = FALSE)
    }))
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

#' @rdname lcqc_testmix_presets
#' @export
lcqc_testmix_preset <- function(preset, run = NULL) {
  p <- .lcqc_testmix_get(preset)
  if (is.null(run)) return(p)
  x <- .lcqc_testmix_run(preset, run)
  r <- x$r
  lin <- lcqc_testmix_lineage(p$preset, r$run, vapply(r$solutes, function(s) as.character(s$key), ""))
  for (i in seq_along(r$solutes)) r$solutes[[i]]$lineage_uid <- lin[i]
  p$runs <- list(r)
  p
}

#' @rdname lcqc_testmix_presets
#' @export
lcqc_testmix_lineage <- function(preset, run, solute) {
  txt <- paste0("lcqc-testmix/", tolower(as.character(preset)[1]), "/", as.character(run)[1], "/", as.character(solute))
  vapply(txt, function(s) substr(.lcqc_sha256_raw(charToRaw(enc2utf8(s))), 1L, 32L), "", USE.NAMES = FALSE)
}

#The language code ("en", "ru", "tr"), or stop.
.lcqc_tm_lang <- function(lang) {
  lang <- tolower(as.character(lang)[1])
  if (is.na(lang) || !lang %in% c("en", "ru", "tr")) stop("'lang' must be \"en\", \"ru\" or \"tr\".", call. = FALSE)
  lang
}

#The detected peak given to each solute (in expected order; roles 'void'/'analyte') from a summary: the void marker is
#the first peak (by retention) with k < 0.3 (k from the stored results, else from t0; without either the first
#peak); the analytes are the largest peaks after it (by area, else height), taken in retention order and given to the
#solutes in their expected order. Returns integer peak numbers (NA: no peak left).
.lcqc_testmix_match <- function(summary, role) {
  out <- rep(NA_integer_, length(role))
  pk <- if (is.list(summary) && is.data.frame(summary$peaks)) summary$peaks else NULL
  if (is.null(pk) || !nrow(pk) || !all(c("peak_no", "rt") %in% names(pk))) return(out)
  num <- function(x) suppressWarnings(as.numeric(x))
  pk$rt <- num(pk$rt)
  pk <- pk[is.finite(pk$rt) & pk$rt > 0, , drop = FALSE]
  pk <- pk[order(pk$rt), , drop = FALSE]
  if (!nrow(pk)) return(out)
  res <- if (is.data.frame(summary$results)) summary$results else data.frame(metric = character(), peak_no = integer(),
                                                                              value = numeric())
  if (!"peak2_no" %in% names(res)) res$peak2_no <- rep(0L, nrow(res))
  kr <- res[res$metric == "k" & res$peak2_no == 0, , drop = FALSE]
  k <- num(kr$value[match(pk$peak_no, kr$peak_no)])
  if (!any(is.finite(k))) {
    t0 <- num(res$value[res$metric == "t0" & res$peak_no == 0])
    t0 <- t0[is.finite(t0) & t0 > 0]
    k <- if (length(t0)) (pk$rt - t0[1]) / t0[1] else rep(NA_real_, nrow(pk))
  }
  vi <- if (any(is.finite(k))) which(is.finite(k) & k < 0.3)[1] else 1L
  rest <- pk
  if (!is.na(vi)) {
    out[role == "void"] <- as.integer(pk$peak_no[vi])
    rest <- pk[-seq_len(vi), , drop = FALSE]
  }
  an <- which(role != "void")
  size <- if ("area" %in% names(rest) && any(is.finite(num(rest$area)))) num(rest$area) else
    if ("height" %in% names(rest)) num(rest$height) else rep(1, nrow(rest))
  size[!is.finite(size)] <- -Inf
  take <- sort(utils::head(order(-size), length(an)))
  out[an[seq_along(take)]] <- as.integer(rest$peak_no[take])
  out
}

#' @title Named peaks of a test method from a standard test mix
#'
#' @description The named-peak table of one run of a preset, ready for \code{\link{lcqc_db_method_definition_save}}:
#' one row per solute in its expected elution order, with the preset's names in English, Russian and Turkish, the void
#' marker and the solute's deterministic lineage. With the results of one good run, the windows are set from it.
#'
#' @param preset,run The preset and its run (see \code{\link{lcqc_testmix_presets}}).
#' @param summary \code{NULL}, or the results of a run of the mix (\code{peaks}: \code{data.frame(peak_no, rt, area)}
#' and optionally \code{results} with \code{k} per peak or \code{t0}, as \code{\link{lcqc_analysis_summary}} gives
#' them).
#'
#' @return A \code{data.frame}: \code{seq}, \code{solute} (key), \code{name}, \code{name_ru}, \code{name_tr},
#' \code{role} (\code{"void"} or \code{"analyte"}), \code{id_by} (\code{"rt"}), \code{target}, \code{lo}, \code{hi}
#' (\code{NA} without a summary or without a peak for the solute), \code{pick} (\code{"flag"}), \code{required} (1),
#' \code{on_certificate} (1), \code{lineage_uid}, \code{cas} and \code{peak_no} (the detected peak taken). Attribute
#' \code{unmatched}: the solutes without a window.
#'
#' @details Matching (spec 4.2): the void marker is the first peak with \eqn{k < 0.3} (from the stored retention
#' factors, else from \code{t0}; without either, the first peak); the analytes are the largest peaks after it (by area),
#' taken in retention order and given to the solutes in their expected order. Windows are \eqn{t_R \pm 3} %. The user
#' confirms them in the method editor: on an unusual column (amitriptyline and quinizarin of SRM 870 change places;
#' benzylamine of Tanaka run 4 elutes near the void) a window may have to be moved.
#'
#' @seealso \code{\link{lcqc_db_method_from_testmix}}
#' @export
#'
#' @examples
#' s <- list(peaks = data.frame(peak_no = 1:5, rt = c(1.0, 2.9, 4.1, 5.6, 7.8), area = c(5, 40, 35, 20, 30)),
#'           results = data.frame(metric = "t0", peak_no = 0, value = 1.0))
#' lcqc_testmix_peaks("srm870", "1", s)[, c("solute", "role", "target", "lo", "hi")]
lcqc_testmix_peaks <- function(preset, run, summary = NULL) {
  x <- .lcqc_testmix_run(preset, run)
  s <- .lcqc_testmix_solutes(x$p, x$r)
  n <- nrow(s)
  out <- data.frame(seq = seq_len(n), solute = s$solute, name = s$name, name_ru = s$name_ru, name_tr = s$name_tr,
                    role = s$role, id_by = rep("rt", n), target = rep(NA_real_, n), lo = rep(NA_real_, n),
                    hi = rep(NA_real_, n), pick = rep("flag", n), required = rep(1L, n), on_certificate = rep(1L, n),
                    lineage_uid = s$lineage_uid, cas = s$cas, peak_no = rep(NA_integer_, n), stringsAsFactors = FALSE)
  if (!is.null(summary)) {
    out$peak_no <- .lcqc_testmix_match(summary, s$role)
    rt <- suppressWarnings(as.numeric(summary$peaks$rt[match(out$peak_no, summary$peaks$peak_no)]))
    out$target <- rt
    out$lo <- rt * 0.97
    out$hi <- rt * 1.03
  }
  attr(out, "unmatched") <- out$solute[is.na(out$target)]
  out
}

#' @title Specifications of a standard test mix (its parameters, without limits)
#'
#' @description The parameters of one run of a preset (retention factor, selectivities as \code{k_ratio}, plates,
#' asymmetry, resolution) as information specifications without limits, ready for
#' \code{\link{lcqc_db_method_definition_save}}: a method version that carries them is evaluated (each value is
#' stored, trended and profiled) but never decides pass or fail. The limits are the manufacturer's and can only be
#' determined experimentally: set them later from measured data (Database > Trends, \emph{Propose specification
#' limits}, \code{\link{lcqc_spc_propose_limits}}, \code{\link{lcqc_db_method_spec_limits}}).
#'
#' @param preset,run The preset and its run (see \code{\link{lcqc_testmix_presets}}).
#'
#' @return A \code{data.frame}, one row per parameter of the run in the preset's order: \code{seq}, \code{param} (the
#' parameter key), \code{metric}, \code{scope} (\code{"peak"} or \code{"pair"}), \code{peak} and \code{peak2} (the
#' English names of the solutes, as \code{\link{lcqc_testmix_peaks}} names the method peaks; \code{NA} for a peak
#' metric), \code{lower} and \code{upper} (\code{NA}), \code{decimals} (the preset's), \code{limit_rule}
#' (\code{"fixed"}), \code{severity} (\code{"info"}), \code{label}, \code{label_ru}, \code{label_tr} (the parameter's
#' names) and \code{on_certificate} (0: a value without a limit is not printed on certificates until it gets one).
#'
#' @seealso \code{\link{lcqc_db_method_from_testmix}}, \code{\link{lcqc_testmix_params}}
#' @export
#'
#' @examples
#' lcqc_testmix_specs("srm870", "1")[, c("param", "metric", "peak", "peak2", "decimals", "severity")]
lcqc_testmix_specs <- function(preset, run) {
  x <- .lcqc_testmix_run(preset, run)
  q <- x$r$params
  s <- .lcqc_testmix_solutes(x$p, x$r)
  nm <- function(key) s$name[match(key, s$solute)]
  q_txt <- function(f) vapply(q, f, "")
  n <- length(q)
  if (!n) {
    return(data.frame(seq = integer(), param = character(), metric = character(), scope = character(),
                      peak = character(), peak2 = character(), lower = numeric(), upper = numeric(),
                      decimals = integer(), limit_rule = character(), severity = character(), label = character(),
                      label_ru = character(), label_tr = character(), on_certificate = integer(),
                      stringsAsFactors = FALSE))
  }
  sm <- lcqc_spec_metrics()
  metric <- q_txt(function(z) as.character(z$metric))
  data.frame(seq = seq_len(n), param = q_txt(function(z) as.character(z$key)), metric = metric,
             scope = sm$scope[match(metric, sm$metric)], peak = nm(q_txt(function(z) as.character(z$peak))),
             peak2 = nm(q_txt(function(z) .lcqc_tm_txt(z$peak2))), lower = NA_real_, upper = NA_real_,
             decimals = vapply(q, function(z) as.integer(z$decimals %||% 3L), 0L), limit_rule = "fixed",
             severity = "info", label = q_txt(function(z) .lcqc_tm_txt(z$label$en)),
             label_ru = q_txt(function(z) .lcqc_tm_txt(z$label$ru %||% z$label$en)),
             label_tr = q_txt(function(z) .lcqc_tm_txt(z$label$tr %||% z$label$en)), on_certificate = 0L,
             stringsAsFactors = FALSE)
}

#' @title A test method from a standard test mix
#'
#' @description Creates a test method and its first (draft) version from a run of a preset: the current settings, the
#' preset's test conditions, its certificate choices (asymmetry, plate and resolution metrics), the named peaks with
#' their lineages and the preset's parameters as information specifications without limits
#' (\code{\link{lcqc_testmix_specs}}): once approved, the version's tests are evaluated (values stored, trended and
#' profiled) but never pass automatically until release limits are set from measured data.
#'
#' @param db An open, writable database (\code{\link{lcqc_db_open}}).
#' @param preset,run The preset and its run (see \code{\link{lcqc_testmix_presets}}).
#' @param name The method's name; \code{NULL}: the preset's title (and run), made unique with " (2)", " (3)"...
#' @param settings The LCQC settings of the version (as for \code{\link{lcqc_db_method_version_new}}).
#' @param summary \code{NULL}, or the results of a good run of the mix: the windows of the named peaks are set from
#' it (\code{\link{lcqc_testmix_peaks}}).
#' @param conditions Test conditions that replace the preset's (a named \code{list} of method condition keys:
#' \code{mp}, \code{flow}, \code{temp}, \code{inj}, \code{wl}, \code{mix}...).
#' @param test_mix \code{NULL}, or a test mix to register (\code{\link{lcqc_db_register_save}}): a \code{list} with
#' \code{lot_number} (required), \code{expires_on}, \code{name} (default: the preset's title) and \code{notes}; its
#' composition is the run's solutes. Its name becomes the version's \code{mix} condition.
#' @param change_note The change note of the version (default: "From the test mix preset ...").
#'
#' @return Invisibly, a \code{list}: \code{method_id}, \code{version_id}, \code{name}, \code{peaks} (the table of
#' \code{\link{lcqc_testmix_peaks}}), \code{peaks_saved} (\code{TRUE} when every solute had a window and the peaks
#' were saved into the version), \code{specs} (the table of \code{\link{lcqc_testmix_specs}}), \code{specs_saved}
#' (\code{TRUE} when they were saved with the peaks), \code{unmatched} (the solutes without a window) and
#' \code{test_mix_id}.
#'
#' @details The method, its version and its definition are written one after the other (each its own transaction,
#' logged as usual). The named peaks are saved only when every solute has a window (all or nothing), and the
#' specifications with them (they name the peaks): otherwise \code{peaks} (with the lineages) and \code{specs} are
#' returned for the method editor, which saves them with their \code{lineage_uid}. The specifications are the preset's
#' parameters with \code{severity = "info"} and no limits: limits of a column test can only be determined
#' experimentally, so an approved version made here evaluates its tests (identification and values stored: trends,
#' \code{\link{lcqc_db_testmix_profile}}) with the automatic verdict \code{"incomplete"} and the flag
#' \code{"no_release_spec"}, never a pass, until release limits are set (\code{\link{lcqc_db_method_spec_limits}}).
#' Characterisation presets (\code{kind}) are recorded with purpose \code{"other"}, so they never decide a column.
#'
#' @seealso \code{\link{lcqc_db_method_definition_save}}, \code{\link{lcqc_db_method_version_status}}
#' @export
#'
#' @examples
#' \dontrun{
#' db <- lcqc_db_open("LCQC Database/lcqc.sqlite", rw = TRUE)
#' m <- lcqc_db_method_from_testmix(db, "tanaka", "1", settings = settings, summary = summary)
#' lcqc_db_method_definition(db, m$version_id)$peaks
#' }
lcqc_db_method_from_testmix <- function(db, preset, run, name = NULL, settings, summary = NULL, conditions = NULL,
                                        test_mix = NULL, change_note = NULL) {
  .lcqc_need_db()
  x <- .lcqc_testmix_run(preset, run)
  p <- x$p
  r <- x$r
  pk <- lcqc_testmix_peaks(p$preset, r$run, summary)
  saved <- !anyNA(pk$target)
  sp <- lcqc_testmix_specs(p$preset, r$run)
  if (saved) {
    .lcqc_def_peaks_in(pk)                                              #refused here, before anything is written
    if (nrow(sp)) .lcqc_def_specs_in(sp)
  }
  cond <- lapply(r$conditions, function(v) .lcqc_tm_txt(v))
  if (!is.null(conditions)) {
    conditions <- as.list(conditions)
    names(conditions) <- sub("^tpars_", "", names(conditions))
    for (k in names(conditions)) cond[[k]] <- conditions[[k]]
  }
  multi <- length(p$runs) > 1L
  title <- paste0(.lcqc_tm_txt(p$title$en), if (multi) paste0(", run ", r$run))
  nm <- if (is.null(name)) NA_character_ else .lcqc_clean_text(name)[1]
  if (is.na(nm)) {
    have <- lcqc_db_read(db, function(con) tolower(DBI::dbGetQuery(con, "SELECT name FROM test_method")$name))
    nm <- title
    i <- 1L
    while (tolower(nm) %in% have) {
      i <- i + 1L
      nm <- paste0(title, " (", i, ")")
    }
  }
  tm_id <- NA_real_
  if (!is.null(test_mix)) {
    tm <- as.list(test_mix)
    if (.lcqc_blank(tm$lot_number)) stop("'test_mix' needs a lot_number.", call. = FALSE)
    tm$name <- .lcqc_tm_txt(tm$name) %|na|% .lcqc_tm_txt(p$title$en)
    tm$composition <- paste(pk$name, collapse = "; ")
    tm_id <- lcqc_db_register_save(db, "test_mix", values = tm[intersect(names(tm), c("name", "lot_number", "expires_on",
                                                                                        "composition", "notes"))])
    if (is.null(conditions$mix)) cond$mix <- tm$name
  }
  note <- .lcqc_tm_txt(change_note) %|na|% paste0("From the test mix preset ", title, " (", p$preset, ", run ", r$run, ")")
  desc <- paste0(title, ". ", .lcqc_tm_txt(p$reference))
  mid <- lcqc_db_method_save(db, nm, description = desc)
  vid <- lcqc_db_method_version_new(db, mid, settings, conditions = cond, change_note = note, copy_from = FALSE)
  cert <- if (length(p$cert)) lapply(p$cert, .lcqc_tm_txt) else NULL
  cols <- c("seq", "name", "name_ru", "name_tr", "role", "id_by", "target", "lo", "hi", "pick", "required",
            "on_certificate", "lineage_uid")
  sp_cols <- c("seq", "metric", "scope", "peak", "peak2", "lower", "upper", "decimals", "limit_rule", "severity",
               "label", "label_ru", "label_tr", "on_certificate")
  sp_save <- saved && nrow(sp) > 0L
  if (saved || !is.null(cert)) {
    lcqc_db_method_definition_save(db, vid, peaks = if (saved) pk[, cols] else NULL,
                                   specs = if (sp_save) sp[, sp_cols] else NULL, cert = cert, row_version = NULL)
  }
  invisible(list(method_id = mid, version_id = vid, name = nm, peaks = pk, peaks_saved = saved, specs = sp,
                 specs_saved = sp_save, unmatched = attr(pk, "unmatched"), test_mix_id = tm_id))
}

#' @title Parameters of a standard test mix from one analysis
#'
#' @description Computes the parameters of the preset runs an analysis was identified under (k, selectivities as
#' \code{k_ratio}, plates, asymmetry, resolution), through the identification of its named peaks by lineage.
#'
#' @param summary The results of the analysis (\code{peaks} and \code{results}, as for \code{\link{lcqc_spec_eval}}).
#' @param ident Its identification (\code{\link{lcqc_identify_peaks}}) under a method made from a preset: it needs the
#' columns \code{peak_id} and \code{lineage_uid}.
#' @param preset \code{NULL} (every preset whose lineages the identification holds), or one preset.
#'
#' @return A \code{data.frame}, one row per parameter of each run found: \code{preset}, \code{run}, \code{param},
#' \code{label} (English; other languages: \code{lcqc_labels(lang, "testmix")[paste0("param:", param)]}),
#' \code{metric}, \code{peak}, \code{peak2} (solute keys), \code{peaks} (\code{"peak"} or \code{"peak/peak2"}),
#' \code{value}, \code{decimals} (for printing) and \code{problem} (\code{NA}; \code{"not_in_method"} when the
#' method has no peak of that lineage; else the problem of \code{\link{lcqc_spec_eval}}: \code{"missing_peak"},
#' \code{"ambiguous"}, \code{"no_value"}...).
#'
#' @details A run is found when the identification holds at least one lineage of it. The values are those of
#' \code{\link{lcqc_spec_eval}} with an information specification without limits per parameter, so a parameter is
#' exactly what a specification of the same metric would evaluate.
#'
#' @seealso \code{\link{lcqc_db_testmix_profile}}
#' @export
#'
#' @examples
#' pk <- lcqc_testmix_peaks("tanaka", "2")
#' mp <- data.frame(peak_id = 1:3, uid = paste0("u", 1:3), lineage_uid = pk$lineage_uid, seq = 1:3, name = pk$name,
#'                  role = pk$role, lo = c(0.9, 2.8, 4.8), hi = c(1.1, 3.2, 5.2))
#' s <- list(peaks = data.frame(peak_no = 1:3, rt = c(1, 3, 5), area = c(5, 50, 40)),
#'           results = data.frame(metric = "k", peak_no = 1:3, peak2_no = 0, value = c(0, 2, 4)))
#' lcqc_testmix_params(s, lcqc_identify_peaks(s$peaks, mp))
lcqc_testmix_params <- function(summary, ident, preset = NULL) {
  if (!is.data.frame(ident) || !all(c("peak_id", "lineage_uid") %in% names(ident))) {
    stop("'ident' must be an identification (lcqc_identify_peaks()) with peak_id and lineage_uid.", call. = FALSE)
  }
  presets <- if (is.null(preset)) .lcqc_testmix_all() else stats::setNames(list(.lcqc_testmix_get(preset)), preset)
  rows <- list()
  for (p in presets) for (r in p$runs) {
    q <- .lcqc_testmix_param_rows(p, r)
    lin_run <- .lcqc_testmix_solutes(p, r)$lineage_uid
    if (!nrow(q) || !any(lin_run %in% ident$lineage_uid)) next
    pid <- function(l) ident$peak_id[match(l, ident$lineage_uid)]
    sp <- data.frame(spec_id = seq_len(nrow(q)), metric = q$metric, scope = q$scope, peak_id = pid(q$lineage),
                     peak2_id = ifelse(q$scope == "pair", pid(q$lineage2), NA), lower = NA_real_, upper = NA_real_,
                     lower_incl = 1L, upper_incl = 1L, decimals = 6L, severity = "info", stringsAsFactors = FALSE)
    ev <- lcqc_spec_eval(summary, ident, sp)
    prob <- ev$problem
    prob[is.na(sp$peak_id) | (q$scope == "pair" & is.na(sp$peak2_id))] <- "not_in_method"
    rows[[length(rows) + 1L]] <- data.frame(
      preset = p$preset, run = as.character(r$run), param = q$param, label = q$label, metric = q$metric, peak = q$peak,
      peak2 = q$peak2, peaks = ifelse(is.na(q$peak2), q$peak, paste0(q$peak, "/", q$peak2)), value = ev$value,
      decimals = q$decimals, problem = prob, stringsAsFactors = FALSE)
  }
  if (!length(rows)) {
    return(data.frame(preset = character(), run = character(), param = character(), label = character(),
                      metric = character(), peak = character(), peak2 = character(), peaks = character(),
                      value = numeric(), decimals = integer(), problem = character(), stringsAsFactors = FALSE))
  }
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

#The parameters of run r of preset p for analyses without an evaluation (inside a read): the stored peak table and
#results identified with the named peaks of the analysis' method version (lcqc_identify_peaks(), no resolved
#choices), as lcqc_testmix_params(). data.frame(analysis_id, param, value, flag); flag as .lcqc_named_values():
#"no evaluation" (no method version, or it has no peak of the run), "peak not found" (not identified), "no value".
.lcqc_testmix_unevaluated <- function(con, ids, p, r) {
  q <- .lcqc_testmix_param_rows(p, r)
  ids <- unique(as.numeric(ids))
  out <- expand.grid(param = q$param, analysis_id = ids, stringsAsFactors = FALSE)
  out$value <- NA_real_
  out$flag <- "no evaluation"
  if (!length(ids)) return(out[, c("analysis_id", "param", "value", "flag")])
  idl <- .lcqc_id_list(ids)
  a <- DBI::dbGetQuery(con, paste0("SELECT analysis_id, method_version_id FROM analysis WHERE analysis_id IN (", idl, ")"))
  pk <- DBI::dbGetQuery(con, paste0("SELECT analysis_id, peak_no, rt, height, area, area_pct FROM analysis_peak
                                     WHERE analysis_id IN (", idl, ")"))
  res <- DBI::dbGetQuery(con, paste0("SELECT analysis_id, metric, peak_no, peak2_no, value FROM analysis_result
                                      WHERE analysis_id IN (", idl, ")"))
  res$value <- suppressWarnings(as.numeric(res$value))
  for (i in seq_len(nrow(a))) {
    mv <- a$method_version_id[i]
    if (is.na(mv)) next
    mp <- DBI::dbGetQuery(con, "SELECT peak_id, uid, lineage_uid, seq, name, role, id_by, target, lo, hi, anchor_id,
                                       pick, required FROM method_peak WHERE version_id = ? ORDER BY seq",
                          params = list(mv))
    if (!nrow(mp)) next
    aid <- a$analysis_id[i]
    sm <- list(peaks = pk[pk$analysis_id == aid, setdiff(names(pk), "analysis_id"), drop = FALSE],
               results = res[res$analysis_id == aid, setdiff(names(res), "analysis_id"), drop = FALSE])
    ident <- lcqc_identify_peaks(sm$peaks, mp)
    pr <- lcqc_testmix_params(sm, ident, p$preset)
    pr <- pr[pr$run == as.character(r$run), , drop = FALSE]
    if (!nrow(pr)) next
    w <- which(out$analysis_id == aid)
    m <- match(out$param[w], pr$param)
    out$value[w] <- pr$value[m]
    out$flag[w] <- ifelse(!is.na(pr$value[m]), NA_character_,
                          ifelse(pr$problem[m] %in% c("no_value", "rsd_n"), "no value", "peak not found"))
  }
  out[, c("analysis_id", "param", "value", "flag")]
}

#' @title Test-mix profile of columns
#'
#' @description The parameters of a standard test mix for columns, from the database: per column and run, the newest
#' current analysis whose evaluation holds that run's lineages (the mean of its replicate group when it belongs to a
#' valid one).
#'
#' @param db An open database (\code{\link{lcqc_db_open}}).
#' @param columns Columns: ids or serial numbers.
#' @param preset The preset (\code{"tanaka"}, \code{"srm870"}, \code{"engelhardt"}).
#'
#' @return A \code{data.frame}, one row per column and parameter (columns in the order given, parameters in the
#' preset's order): \code{column_id}, \code{serial}, \code{preset}, \code{run}, \code{param}, \code{label}
#' (English), \code{metric}, \code{peak}, \code{peak2}, \code{value}, \code{decimals}, \code{n_inj} (injections
#' averaged; 0 when the run has no analysis), \code{analysis_id}, \code{a_number}, \code{g_number},
#' \code{tested_at} (injection time, else the time saved; UTC text) and \code{flag} (\code{NA}; \code{"no analysis"}
#' when the column has no analysis of the run; \code{"no evaluation"}, \code{"peak not found"}, \code{"no value"} as
#' in \code{\link{lcqc_db_trend}}).
#'
#' @details Any purpose counts (characterisation runs are recorded with purpose \code{"other"}). "Current" means not
#' invalidated and not replaced by a reprocessing. The newest analysis is the one with the latest injection time
#' (else saved time) among those whose current evaluation has at least one method peak of the run's lineages, or,
#' without an evaluation (a draft version, or a version without specifications, is not evaluated when recorded), whose
#' method version has one: such an analysis is identified here from its stored peak table with the version's named
#' peaks. A valid replicate group gives the mean of its current members, with no value when a member has none. A
#' database of schema 1 gives \code{"no analysis"} everywhere.
#'
#' @seealso \code{\link{lcqc_testmix_radar}}, \code{\link{lcqc_testmix_report}}, \code{\link{lcqc_testmix_params}}
#' @export
#'
#' @examples
#' \dontrun{
#' pr <- lcqc_db_testmix_profile(db, c("C18-0001", "C18-0002"), "tanaka")
#' lcqc_testmix_radar(pr)
#' }
lcqc_db_testmix_profile <- function(db, columns, preset) {
  .lcqc_need_db()
  p <- .lcqc_testmix_get(preset)
  lcqc_db_read(db, function(con) {
    cids <- vapply(as.list(columns), function(x) as.numeric(.lcqc_db_find_id(con, "column", x)), 0)
    cols <- DBI::dbGetQuery(con, paste0("SELECT column_id, serial FROM lc_column WHERE column_id IN (",
                                        .lcqc_id_list(cids), ")"))
    v2 <- isTRUE(.lcqc_con_schema(con) >= 2L)
    num <- function(x) suppressWarnings(as.numeric(x))
    rows <- list()
    for (r in p$runs) {
      q <- .lcqc_testmix_param_rows(p, r)
      lin <- .lcqc_testmix_solutes(p, r)$lineage_uid
      qm <- paste(rep("?", length(lin)), collapse = ", ")
      cand <- if (v2 && length(cids)) {
        DBI::dbGetQuery(con, paste0(
          "SELECT a.analysis_id, a.column_id, a.group_id, a.saved_at, a.injected_at,
                  (g.group_id IS NOT NULL AND g.invalidated_at IS NULL) AS group_valid
             FROM analysis a LEFT JOIN replicate_group g ON g.group_id = a.group_id
            WHERE a.column_id IN (", .lcqc_id_list(cids), ") AND ", .lcqc_sql_current("a"), "
              AND (EXISTS (SELECT 1 FROM v_analysis_peak_named n WHERE n.analysis_id = a.analysis_id
                           AND n.lineage_uid IN (", qm, "))
                   OR (a.eval_id IS NULL AND EXISTS (SELECT 1 FROM method_peak mp WHERE mp.version_id = a.method_version_id
                                                     AND mp.lineage_uid IN (", qm, "))))"),
          params = as.list(c(lin, lin)))
      } else data.frame(analysis_id = numeric(), column_id = numeric(), group_id = numeric(), saved_at = character(),
                        injected_at = character(), group_valid = integer())
      cand$tested_at <- ifelse(is.na(cand$injected_at), cand$saved_at, cand$injected_at)
      cand <- cand[order(-.lcqc_utc_seconds(cand$tested_at), -num(cand$analysis_id)), , drop = FALSE]
      pick <- cand[!duplicated(cand$column_id), , drop = FALSE]
      pick$group_id[!(num(pick$group_valid) %in% 1)] <- NA
      gids <- unique(num(pick$group_id[!is.na(pick$group_id)]))
      mem <- if (length(gids)) {
        DBI::dbGetQuery(con, paste0("SELECT a.analysis_id, a.group_id FROM analysis a WHERE a.group_id IN (",
                                    .lcqc_id_list(gids), ") AND ", .lcqc_sql_current("a"), " ORDER BY a.analysis_id"))
      } else data.frame(analysis_id = numeric(), group_id = numeric())
      ids <- unique(c(pick$analysis_id, mem$analysis_id))
      fb <- NULL
      for (j in seq_len(nrow(q))) {
        sel <- list(by = "named", lineage = q$lineage[j], lineage2 = if (q$scope[j] == "pair") q$lineage2[j] else NULL)
        vals <- .lcqc_named_values(con, ids, q$metric[j], sel)
        #analyses without an evaluation (a draft version, or a version without specifications): identified here
        ne <- which(vals$flag %in% "no evaluation")
        if (length(ne)) {
          if (is.null(fb)) fb <- .lcqc_testmix_unevaluated(con, vals$analysis_id[ne], p, r)
          f <- fb[fb$param == q$param[j], , drop = FALSE]
          m <- match(vals$analysis_id[ne], f$analysis_id)
          vals$value[ne] <- f$value[m]
          vals$flag[ne] <- f$flag[m]
        }
        for (cid in cids) {
          i <- match(cid, pick$column_id)
          row <- list(value = NA_real_, n_inj = 0L, analysis_id = NA_real_, group_id = NA_real_, tested_at = NA_character_,
                      flag = "no analysis")
          if (!is.na(i)) {
            a <- num(pick$analysis_id[i])
            g <- num(pick$group_id[i])
            mi <- if (!is.na(g)) num(mem$analysis_id[num(mem$group_id) == g]) else a
            if (!length(mi)) mi <- a
            mv <- vals[match(mi, vals$analysis_id), , drop = FALSE]
            ok <- all(!is.na(mv$value))
            bad <- mv$flag[!is.na(mv$flag)]
            row <- list(value = if (ok) mean(mv$value) else NA_real_, n_inj = length(mi), analysis_id = a,
                        group_id = g, tested_at = pick$tested_at[i],
                        flag = if (ok) NA_character_ else if (length(bad)) bad[1] else "no value")
          }
          rows[[length(rows) + 1L]] <- data.frame(
            column_id = cid, serial = cols$serial[match(cid, cols$column_id)], preset = p$preset,
            run = as.character(r$run), param = q$param[j], label = q$label[j], metric = q$metric[j], peak = q$peak[j],
            peak2 = q$peak2[j], value = row$value, decimals = q$decimals[j], n_inj = as.integer(row$n_inj),
            analysis_id = row$analysis_id, a_number = .lcqc_a_number(row$analysis_id),
            g_number = .lcqc_g_number(row$group_id), tested_at = row$tested_at, flag = row$flag,
            stringsAsFactors = FALSE)
        }
      }
    }
    out <- if (length(rows)) do.call(rbind, rows) else NULL
    if (is.null(out)) {
      out <- data.frame(column_id = numeric(), serial = character(), preset = character(), run = character(),
                        param = character(), label = character(), metric = character(), peak = character(),
                        peak2 = character(), value = numeric(), decimals = integer(), n_inj = integer(),
                        analysis_id = numeric(), a_number = character(), g_number = character(),
                        tested_at = character(), flag = character(), stringsAsFactors = FALSE)
    } else {
      #columns in the order given, parameters in the preset's order
      po <- unlist(lapply(p$runs, function(r) vapply(r$params, function(x) as.character(x$key), "")))
      out <- out[order(match(out$column_id, cids), match(out$param, po)), , drop = FALSE]
    }
    rownames(out) <- NULL
    out
  })
}

#The colours of up to 8 columns (Okabe-Ito, colour-blind safe).
.lcqc_testmix_colours <- c("#0072B2", "#D55E00", "#009E73", "#CC79A7", "#E69F00", "#56B4E9", "#000000", "#F0E442")

#The radar data of a profile: data.frame(column, param, axis, axis_no, value, lo, hi, scaled, reference), one row
#per column and axis (axes: the parameters with a 'radar' number of the profile's presets).
.lcqc_testmix_radar_data <- function(profile, scale = "auto", ranges = NULL, lang = "en", reference = NULL) {
  if (!is.data.frame(profile) || !all(c("param", "value") %in% names(profile))) {
    stop("'profile' must be a test-mix profile (lcqc_db_testmix_profile()).", call. = FALSE)
  }
  who <- if ("serial" %in% names(profile)) as.character(profile$serial) else
    if ("column_id" %in% names(profile)) as.character(profile$column_id) else rep("column", nrow(profile))
  presets <- if ("preset" %in% names(profile)) unique(profile$preset) else names(.lcqc_testmix_all())
  ax <- do.call(rbind, lapply(.lcqc_testmix_all()[intersect(names(.lcqc_testmix_all()), presets)], function(p) {
    do.call(rbind, lapply(p$runs, function(r) .lcqc_testmix_param_rows(p, r)))
  }))
  ax <- ax[!is.na(ax$radar), , drop = FALSE]
  ax <- ax[order(ax$radar), , drop = FALSE]
  if (!nrow(ax)) stop("The profile has no parameters of a radar plot (the Tanaka test has them).", call. = FALSE)
  cols <- unique(who)
  if (length(cols) > 8L) stop("A radar plot shows at most 8 columns (", length(cols), " given).", call. = FALSE)
  lab <- lcqc_labels(lang, "testmix")
  d <- expand.grid(axis_no = seq_len(nrow(ax)), k = seq_along(cols))
  d$column <- cols[d$k]
  d$param <- ax$param[d$axis_no]
  d$axis <- unname(lab[paste0("axis:", d$param)])
  d$value <- vapply(seq_len(nrow(d)), function(i) {
    v <- suppressWarnings(as.numeric(profile$value[who == d$column[i] & profile$param == d$param[i]]))
    v <- v[is.finite(v)]
    if (length(v)) mean(v) else NA_real_
  }, 0)
  d$lo <- 0
  d$hi <- NA_real_
  for (a in unique(d$param)) {
    w <- d$param == a
    rg <- if (scale == "fixed" && !is.null(ranges)) .lcqc_testmix_range(ranges, a) else NULL
    if (!is.null(rg)) {
      d$lo[w] <- rg[1]
      d$hi[w] <- rg[2]
    } else {
      m <- suppressWarnings(max(d$value[w], na.rm = TRUE))
      d$hi[w] <- if (is.finite(m) && m > 0) 1.1 * m else 1
    }
  }
  d$scaled <- pmin(pmax((d$value - d$lo) / (d$hi - d$lo), 0), 1)
  d$reference <- d$column %in% as.character(reference)
  d$k <- NULL
  d[, c("column", "param", "axis", "axis_no", "value", "lo", "hi", "scaled", "reference")]
}

#The fixed range c(lo, hi) of one axis from 'ranges' (a named list param -> c(lo, hi), or a data.frame(param, min,
#max)); NULL when not given.
.lcqc_testmix_range <- function(ranges, param) {
  rg <- if (is.data.frame(ranges)) {
    i <- match(param, ranges$param)
    if (is.na(i)) NULL else c(ranges$min[i], ranges$max[i])
  } else ranges[[param]]
  rg <- suppressWarnings(as.numeric(rg))
  if (length(rg) != 2L || anyNA(rg) || rg[2] <= rg[1]) {
    if (!is.null(ranges[[param]]) || (is.data.frame(ranges) && param %in% ranges$param)) {
      stop("The range of ", param, " must be two numbers, the first smaller.", call. = FALSE)
    }
    return(NULL)
  }
  rg
}

#' @title Radar plot of the Tanaka test
#'
#' @description Draws the six Tanaka parameters (\eqn{k_{PB}}, \eqn{\alpha_{CH2}}, \eqn{\alpha_{T/O}},
#' \eqn{\alpha_{C/P}}, \eqn{\alpha_{B/P}} pH 7.6, \eqn{\alpha_{B/P}} pH 2.7) of up to 8 columns as a radar (spider)
#' plot, the reference column dashed.
#'
#' @param profile A profile (\code{\link{lcqc_db_testmix_profile}}), or any \code{data.frame} with \code{param},
#' \code{value} and \code{serial} (or \code{column_id}).
#' @param scale \code{"auto"}: each axis from 0 to 1.1 times the largest value plotted; \code{"fixed"}: the ranges of
#' \code{ranges} (an axis not given there is scaled automatically).
#' @param ranges For \code{"fixed"}: a named \code{list} (parameter key -> \code{c(min, max)}) or a
#' \code{data.frame(param, min, max)}.
#' @param lang The language of the labels: \code{"en"}, \code{"ru"} or \code{"tr"} (decimal comma in Russian and
#' Turkish).
#' @param reference The serial(s) (or ids) of the reference column(s), drawn dashed.
#'
#' @return A \code{ggplot} object; its attribute \code{"lcqc_radar"} holds the data drawn (\code{column}, \code{param},
#' \code{axis}, \code{axis_no}, \code{value}, \code{lo}, \code{hi}, \code{scaled} (0-1, clamped) and
#' \code{reference}).
#'
#' @details Values outside a fixed range are drawn at its edge. A missing value breaks the outline of its column and
#' is listed in the caption.
#'
#' @seealso \code{\link{lcqc_testmix_report}}
#' @export
#'
#' @examples
#' pr <- data.frame(serial = rep(c("C18-0001", "C18-0002"), each = 6),
#'                  param = rep(c("k_PB", "alpha_CH2", "alpha_TO", "alpha_CP", "alpha_BP76", "alpha_BP27"), 2),
#'                  value = c(6.1, 1.48, 1.45, 0.45, 0.35, 0.08, 4.2, 1.41, 1.7, 0.6, 0.9, 0.12))
#' lcqc_testmix_radar(pr, reference = "C18-0001")
lcqc_testmix_radar <- function(profile, scale = c("auto", "fixed"), ranges = NULL, lang = "en", reference = NULL) {
  scale <- match.arg(scale)
  lang <- .lcqc_tm_lang(lang)
  .data <- rlang::.data                                                 #the data-mask pronoun (no global variable)
  d <- .lcqc_testmix_radar_data(profile, scale, ranges, lang, reference)
  na <- max(d$axis_no)
  th <- pi / 2 - 2 * pi * (d$axis_no - 1) / na
  d$x <- d$scaled * cos(th)
  d$y <- d$scaled * sin(th)
  cols <- unique(d$column)
  lab <- lcqc_labels(lang, "testmix")
  leg <- ifelse(cols %in% as.character(reference), paste0(cols, " (", lab[["term:reference"]], ")"), cols)
  d$series <- factor(leg[match(d$column, cols)], levels = leg)
  #closed outlines: the first axis again at the end of each column
  path <- do.call(rbind, lapply(split(d, d$column), function(z) rbind(z[order(z$axis_no), ], z[z$axis_no == 1, ])))
  path$lt <- ifelse(path$reference, "reference", "column")
  #grid: rings and spokes
  ang <- pi / 2 - 2 * pi * (seq_len(na) - 1) / na
  rings <- do.call(rbind, lapply(c(0.25, 0.5, 0.75, 1), function(r) {
    data.frame(ring = r, x = r * cos(c(ang, ang[1])), y = r * sin(c(ang, ang[1])))
  }))
  spokes <- data.frame(x = 0, y = 0, xend = cos(ang), yend = sin(ang))
  ax <- d[!duplicated(d$axis_no), , drop = FALSE]
  ax <- ax[order(ax$axis_no), , drop = FALSE]
  fmt <- function(v) .lcqc_format_number(signif(v, 3), NA, lang)
  ax$text <- paste0(ax$axis, "\n", fmt(ax$lo), "\u2013", fmt(ax$hi))
  ax$tx <- 1.2 * cos(ang)
  ax$ty <- 1.13 * sin(ang)
  miss <- d[is.na(d$value), , drop = FALSE]
  cap <- lab[[if (scale == "fixed" && !is.null(ranges)) "term:scale_fixed" else "term:scale_auto"]]
  if (nrow(miss)) {
    cap <- paste0(cap, "\n", lab[["term:not_measured"]], ": ",
                  paste(unique(paste0(miss$column, " ", miss$axis)), collapse = ", "))
  }
  p <- ggplot2::ggplot() +
    ggplot2::geom_path(data = rings, ggplot2::aes(x = .data$x, y = .data$y, group = .data$ring), colour = "grey80",
                       linewidth = 0.3) +
    ggplot2::geom_segment(data = spokes, ggplot2::aes(x = .data$x, y = .data$y, xend = .data$xend, yend = .data$yend),
                          colour = "grey80", linewidth = 0.3) +
    ggplot2::geom_path(data = path, ggplot2::aes(x = .data$x, y = .data$y, colour = .data$series,
                                                 linetype = .data$lt, group = .data$series),
                       linewidth = 0.8, na.rm = TRUE) +
    ggplot2::geom_point(data = d, ggplot2::aes(x = .data$x, y = .data$y, colour = .data$series), size = 1.8,
                        na.rm = TRUE) +
    ggplot2::geom_text(data = ax, ggplot2::aes(x = .data$tx, y = .data$ty, label = .data$text), size = 3,
                       lineheight = 0.9, family = "sans") +
    ggplot2::scale_colour_manual(values = stats::setNames(.lcqc_testmix_colours[seq_along(leg)], leg), name = NULL) +
    ggplot2::scale_linetype_manual(values = c(column = "solid", reference = "dashed"), guide = "none") +
    ggplot2::coord_equal(xlim = c(-1.45, 1.45), ylim = c(-1.3, 1.3), clip = "off") +
    ggplot2::labs(caption = cap) +
    ggplot2::theme_void(base_family = "sans") +
    ggplot2::theme(legend.position = "bottom", plot.caption = ggplot2::element_text(size = 8, hjust = 0),
                   plot.margin = ggplot2::margin(6, 6, 6, 6))
  attr(p, "lcqc_radar") <- d[, c("column", "param", "axis", "axis_no", "value", "lo", "hi", "scaled", "reference")]
  p
}

#' @title PDF report of a test-mix profile
#'
#' @description Writes the profile of columns (\code{\link{lcqc_db_testmix_profile}}) as an A4 PDF in English,
#' Russian or Turkish: per preset its title and reference, the radar plot (Tanaka) and the table of parameters by
#' column, and the analyses used.
#'
#' @param profile The profile (\code{\link{lcqc_db_testmix_profile}}).
#' @param file The PDF file to write.
#' @param lang The language: \code{"en"}, \code{"ru"} or \code{"tr"} (decimal comma in Russian and Turkish, dates
#' DD.MM.YYYY).
#' @param reference The serial(s) of the reference column(s) (dashed in the radar plot, marked in the table).
#' @param scale,ranges The scaling of the radar plot (\code{\link{lcqc_testmix_radar}}).
#'
#' @return \code{file}, invisibly.
#'
#' @details Drawn on R's cairo PDF device with the font family "sans" (as the certificates), so Cyrillic and
#' Turkish letters are kept; without cairo graphics the report is refused. A table shows up to 8 columns; more
#' columns continue on further pages.
#'
#' @seealso \code{\link{lcqc_testmix_radar}}
#' @export
#'
#' @examples
#' \dontrun{
#' pr <- lcqc_db_testmix_profile(db, c("C18-0001", "C18-0002"), "tanaka")
#' lcqc_testmix_report(pr, "tanaka_profile.pdf", lang = "ru", reference = "C18-0001")
#' }
lcqc_testmix_report <- function(profile, file, lang = c("en", "ru", "tr"), reference = NULL,
                                scale = c("auto", "fixed"), ranges = NULL) {
  lang <- .lcqc_tm_lang(match.arg(lang))
  scale <- match.arg(scale)
  if (!is.data.frame(profile) || !all(c("preset", "param", "value") %in% names(profile))) {
    stop("'profile' must be a test-mix profile (lcqc_db_testmix_profile()).", call. = FALSE)
  }
  if (!isTRUE(capabilities("cairo"))) {
    stop("The report could not be drawn: R's cairo graphics are not available on this computer.", call. = FALSE)
  }
  lab <- lcqc_labels(lang, "testmix")
  L <- function(code, default = code) {
    v <- lab[code]
    ifelse(is.na(v), default, v)
  }
  who <- if ("serial" %in% names(profile)) as.character(profile$serial) else as.character(profile$column_id)
  profile$who <- who
  n_dev <- length(grDevices::dev.list())
  grDevices::cairo_pdf(filename = file, width = 210 / 25.4, height = 297 / 25.4, onefile = TRUE)
  if (length(grDevices::dev.list()) == n_dev) stop("The PDF device could not be opened.", call. = FALSE)
  dev <- grDevices::dev.cur()
  on.exit(if (dev %in% grDevices::dev.list()) grDevices::dev.off(dev), add = TRUE)
  gp <- function(size, face = "plain", col = "black") grid::gpar(fontsize = size, fontface = face, fontfamily = "sans",
                                                                 col = col)
  day <- format(Sys.Date(), "%Y-%m-%d")
  if (lang %in% c("ru", "tr")) day <- format(Sys.Date(), "%d.%m.%Y")
  page <- 0L
  wrap <- function(x, width) paste(strwrap(x, width), collapse = "\n")
  for (pz in unique(profile$preset)) {
    pp <- .lcqc_testmix_get(pz)
    d <- profile[profile$preset == pz, , drop = FALSE]
    params <- unique(d$param)
    cols <- unique(d$who)
    chunks <- split(cols, ceiling(seq_along(cols) / 8))
    radar <- tryCatch(lcqc_testmix_radar(d, scale = scale, ranges = ranges, lang = lang, reference = reference),
                      error = function(e) NULL)
    for (ci in seq_along(chunks)) {
      cc <- chunks[[ci]]
      page <- page + 1L
      grid::grid.newpage()
      y <- 0.96
      grid::grid.text(paste0(L("term:profile"), ": ", L(paste0("preset:", pz), pz)), x = 0.07, y = y, just = c(0, 1),
                      gp = gp(14, "bold"))
      y <- y - 0.03
      grid::grid.text(wrap(.lcqc_tm_txt(pp$reference), 120), x = 0.07, y = y, just = c(0, 1), gp = gp(7, col = "grey30"))
      y <- y - 0.045
      grid::grid.text(paste0(L("term:created"), ": ", day), x = 0.07, y = y, just = c(0, 1), gp = gp(8))
      y <- y - 0.02
      if (!is.null(radar) && ci == 1L) {
        vp <- grid::viewport(x = 0.5, y = y, width = 0.86, height = 0.42, just = c(0.5, 1))
        print(radar, vp = vp, newpage = FALSE)
        y <- y - 0.44
      }
      #the table: parameters by column
      x0 <- 0.07
      w_lab <- 0.36
      w_col <- (0.86 - w_lab) / length(cc)
      rh <- 0.022
      grid::grid.text(L("term:parameter"), x = x0, y = y, just = c(0, 1), gp = gp(8, "bold"))
      for (j in seq_along(cc)) {
        h <- cc[j]
        if (h %in% as.character(reference)) h <- paste0(h, "\n(", L("term:reference"), ")")
        grid::grid.text(h, x = x0 + w_lab + (j - 0.5) * w_col, y = y, just = c(0.5, 1), gp = gp(7, "bold"))
      }
      y <- y - rh - 0.008
      grid::grid.lines(x = c(x0, 0.93), y = c(y + 0.004, y + 0.004), gp = grid::gpar(col = "grey60", lwd = 0.6))
      for (q in params) {
        lq <- wrap(L(paste0("param:", q), q), 62)
        nl <- length(strsplit(lq, "\n", fixed = TRUE)[[1]])
        grid::grid.text(lq, x = x0, y = y, just = c(0, 1), gp = gp(7.5))
        for (j in seq_along(cc)) {
          r <- d[d$who == cc[j] & d$param == q, , drop = FALSE]
          v <- if (nrow(r)) suppressWarnings(as.numeric(r$value[1])) else NA_real_
          dec <- if ("decimals" %in% names(r)) r$decimals[1] else 3L
          s <- if (is.finite(v)) .lcqc_format_number(v, dec, lang) else "\u2013"
          grid::grid.text(s, x = x0 + w_lab + (j - 0.5) * w_col, y = y, just = c(0.5, 1), gp = gp(7.5))
        }
        y <- y - rh * max(1, 0.75 * nl)
        if (y < 0.12) break
      }
      #the analyses used
      y <- y - 0.015
      grid::grid.text(L("term:analyses"), x = x0, y = y, just = c(0, 1), gp = gp(8, "bold"))
      y <- y - 0.02
      for (h in cc) {
        r <- d[d$who == h, , drop = FALSE]
        if ("a_number" %in% names(r)) {
          u <- r[!is.na(r$a_number) & !duplicated(r$run), , drop = FALSE]
          txt <- if (nrow(u)) paste0(L("term:run"), " ", u$run, ": ", ifelse(is.na(u$g_number), u$a_number, u$g_number),
                                     collapse = "; ") else L("term:not_measured")
        } else txt <- "\u2013"
        grid::grid.text(wrap(paste0(h, ": ", txt), 120), x = x0, y = y, just = c(0, 1), gp = gp(7))
        y <- y - 0.017
        if (y < 0.05) break
      }
      grid::grid.text(paste(L("term:page"), page), x = 0.93, y = 0.025, just = c(1, 0), gp = gp(7, col = "grey40"))
    }
  }
  if (!page) {
    grid::grid.newpage()
    grid::grid.text(L("term:not_measured"), gp = gp(10))
  }
  invisible(file)
}
