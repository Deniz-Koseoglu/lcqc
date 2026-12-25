# utils/db_flag_detail.R
#
# The flag detail of an evaluation as display lines (WP5 unit U-SAVE; used by the Save dialog, the certificate
# dialogs and the batch review). The detail is evaluation.flag_detail as R/db_eval.R stores it
# (design/wp5_notes/A1.md, "flag_detail JSON shape"): JSON text (lcqc_db_evaluations(), lcqc_db_record(),
# lcqc_db_certificate_requests()) or the parsed list (lcqc_db_record_check()$evaluation$flag_detail).
#
#   db_flag_detail_text(flag, detail, lang = "en")
#     flag     "peak_edit", "peaks_excluded" or "peaks_excluded_unclaimed" ("<flag>:<suffix>" is accepted); any other
#              flag has no detail: character(0)
#     detail   the whole flag detail (keys peak_edit, peaks_excluded) as JSON text or list, or the detail of the flag
#              alone; NULL / NA / "" give character(0)
#     lang     "en", "ru" or "tr" (or a session: db_lang())
#     Returns plain text lines in that language: codes through lcqc_labels() (db_lbl()), the words through
#     www/i18n (zz_p3_save.json) read on the server (db_save_tr()), numbers with the language's decimal comma.
#     The edit log lines (lcqc_peak_edit_text(), English only) are given as they were recorded.
#
#   db_save_tr(lang)   function(x) translating an English key of www/i18n/*.json into 'lang' on the server (the
#                      first file in alphabetical order wins, as merge_translation_jsons() merges them); unknown keys
#                      stay English. For text that is built on the server and shown as plain text.

.db_fd_cache <- new.env(parent = emptyenv())

.db_fd_i18n_dir <- function() {
  cand <- c(getOption("lcqc.i18n_dir", ""), file.path(getwd(), "www", "i18n"),
            tryCatch(system.file("shiny-app", "www", "i18n", package = "lcqc"), error = function(e) ""))
  for (d in cand) if (nzchar(d) && file.exists(file.path(d, "zz_p3_save.json"))) return(d)
  NA_character_
}

db_save_tr <- function(lang = "en") {
  lang <- db_lang(lang)
  if (identical(lang, "en")) return(function(x) x)
  if (is.null(.db_fd_cache[[lang]])) {
    d <- .db_fd_i18n_dir()
    tab <- character(0)
    if (!is.na(d)) {
      files <- sort(setdiff(list.files(d, "[.]json$", full.names = TRUE), file.path(d, "translation.json")))
      for (f in files) {
        rows <- tryCatch(jsonlite::read_json(f)$translation, error = function(e) NULL)
        for (r in rows) {
          en <- r$en
          tx <- r[[lang]]
          if (is.character(en) && length(en) == 1L && is.character(tx) && length(tx) == 1L && nzchar(tx) &&
              !en %in% names(tab)) tab[[en]] <- tx
        }
      }
    }
    .db_fd_cache[[lang]] <- tab
  }
  tab <- .db_fd_cache[[lang]]
  function(x) {
    x <- as.character(x)
    out <- unname(tab[x])
    out[is.na(out)] <- x[is.na(out)]
    out
  }
}

# A value of the parsed JSON (NULL, {} or a list for null) as one number / text / logical.
.db_fd_num <- function(x) {
  if (is.null(x) || !length(x) || is.list(x)) return(NA_real_)
  suppressWarnings(as.numeric(x[1]))
}
.db_fd_chr <- function(x) {
  if (is.null(x) || !length(x) || is.list(x)) return(NA_character_)
  as.character(x[1])
}
# Rows (a data.frame or a list of named lists) as a list of named lists.
.db_fd_rows <- function(x) {
  if (is.data.frame(x)) return(lapply(seq_len(nrow(x)), function(i) as.list(x[i, , drop = FALSE])))
  if (is.list(x)) return(Filter(is.list, x))
  list()
}

db_flag_detail_text <- function(flag, detail, lang = "en") {
  lang <- db_lang(lang)
  flag <- sub(":.*$", "", as.character(flag %||% "")[1])
  if (is.na(flag) || !flag %in% c("peak_edit", "peaks_excluded", "peaks_excluded_unclaimed")) return(character(0))
  if (is.character(detail)) {
    if (!length(detail) || is.na(detail[1]) || !nzchar(detail[1])) return(character(0))
    detail <- tryCatch(jsonlite::fromJSON(detail[1], simplifyVector = FALSE), error = function(e) NULL)
  }
  if (!is.list(detail) || !length(detail)) return(character(0))
  key <- if (identical(flag, "peak_edit")) "peak_edit" else "peaks_excluded"
  d <- if (!is.null(detail[[key]])) detail[[key]] else if (!is.null(detail$n)) detail else NULL
  if (!is.list(d)) return(character(0))
  tr <- db_save_tr(lang)
  num <- function(x, dec = NA) db_fmt_num(x, lang, dec)
  if (identical(key, "peak_edit")) .db_fd_peak_edit(d, lang, tr, num) else .db_fd_excluded(d, flag, lang, tr, num)
}

# "Peaks edited by hand: 2 (merged 1, ...)" from n and counts (also used by the Save dialog's line).
.db_fd_counts_text <- function(n, counts, tr, n_excluded = NA) {
  words <- c(moved = tr("limits moved"), merged = tr("merged"), deleted = tr("deleted"), joined = tr("joined"),
             separated = tr("separated"), split = tr("split"), added = tr("added"))
  parts <- character(0)
  for (k in names(words)) {
    v <- .db_fd_num(counts[[k]])
    if (!is.na(v) && v > 0) parts <- c(parts, paste(words[[k]], format(as.integer(v))))
  }
  n <- .db_fd_num(n)
  if (is.na(n)) n <- 0
  out <- sprintf(tr("Peaks edited by hand: %s"), format(as.integer(n)))
  if (length(parts)) out <- paste0(out, " (", paste(parts, collapse = ", "), ")")
  out
}

.db_fd_limit <- function(lo, hi, num) {
  lo <- .db_fd_num(lo)
  hi <- .db_fd_num(hi)
  if (!is.na(lo) && !is.na(hi)) return(paste0(num(lo), " \u2013 ", num(hi)))
  if (!is.na(lo)) return(paste0("\u2265 ", num(lo)))
  if (!is.na(hi)) return(paste0("\u2264 ", num(hi)))
  ""
}

.db_fd_peak_edit <- function(d, lang, tr, num) {
  out <- .db_fd_counts_text(d$n, d$counts %||% list(), tr)
  # the automatic verdict of the analysis processed again without the edits
  au <- d$automatic
  if (is.list(au) && !is.null(au$verdict)) {
    v <- .db_fd_chr(au$verdict)
    out <- c(out, sprintf(tr("Verdict without the manual edits: %s"), db_lbl(lang, "auto_verdict", v)))
    fl <- .db_fd_rows(au$failing)
    if (length(fl)) {
      items <- vapply(fl, function(r) {
        m <- .db_fd_chr(r$metric)
        lab <- if (is.na(m)) "" else db_lbl(lang, "metric", m)
        val <- .db_fd_chr(r$value_printed)
        pr <- .db_fd_chr(r$problem)
        lim <- .db_fd_limit(r$limit_lower, r$limit_upper, num)
        txt <- paste0(lab, if (!is.na(val)) paste0(" ", val), if (nzchar(lim)) paste0(" (", lim, ")"))
        if (!is.na(pr)) txt <- paste0(txt, ": ", db_lbl(lang, "spec_problem", pr))
        trimws(txt)
      }, "")
      out <- c(out, sprintf(tr("Not met without the edits: %s"), paste(items, collapse = "; ")))
    }
  } else if (identical(.db_fd_chr(au), "not_available")) {
    why <- .db_fd_chr(d$automatic_reason)
    reason <- switch(.db_fd_or(why, ""),
                     deconvolution = tr("the method uses deconvolution"),
                     processing = tr("the analysis could not be processed again"),
                     other_version = tr("it was computed for another method version"),
                     not_recorded = tr("it was not recorded when the analysis was saved"),
                     tr("it was not computed"))
    out <- c(out, sprintf(tr("Verdict without the manual edits: not available (%s)"), reason))
  }
  ev <- .db_fd_chr(d$edited_verdict)
  if (!is.na(ev)) out <- c(out, sprintf(tr("Verdict with the manual edits: %s"), db_lbl(lang, "auto_verdict", ev)))
  if (isTRUE(as.logical(.db_fd_chr(d$fail_to_pass)))) {
    out <- c(out, if (isTRUE(as.logical(.db_fd_chr(d$with_exclusions))))
      tr("The manual edits or the excluded peaks turned a fail into a pass.")
      else tr("The manual edits turned a fail into a pass."))
  }
  # the peaks the edits changed (PE 6.1: shares, height and valley ratios, possible split, own S/N)
  for (r in .db_fd_rows(d$peaks)) {
    fate <- .db_fd_chr(r$fate)
    no <- .db_fd_num(r$old)
    if (is.na(no)) no <- .db_fd_num(r$new)
    what <- switch(.db_fd_or(fate, ""),
                   deleted = tr("deleted"),
                   merged = if (!is.na(.db_fd_num(r$into))) sprintf(tr("merged into peak %s"), format(.db_fd_num(r$into)))
                            else tr("merged"),
                   split = tr("split"), added = tr("added"), .db_fd_or(fate, ""))
    facts <- character(0)
    sh <- .db_fd_num(r$area_share)
    if (!is.na(sh)) facts <- c(facts, sprintf(tr("%s %% of the peak area"), num(100 * sh, 1)))
    hr <- .db_fd_num(r$ht_ratio)
    if (!is.na(hr)) facts <- c(facts, sprintf(tr("height ratio %s"), num(hr, 2)))
    vr <- .db_fd_num(r$valley_ratio)
    if (!is.na(vr)) facts <- c(facts, sprintf(tr("valley ratio %s"), num(vr, 2)))
    sn <- .db_fd_num(r$sn_own)
    if (!is.na(sn)) facts <- c(facts, sprintf(tr("S/N %s"), num(sn, 1)))
    if (isTRUE(as.logical(.db_fd_chr(r$possible_split)))) facts <- c(facts, tr("possible split peak"))
    out <- c(out, paste0(sprintf(tr("Peak %s"), if (is.na(no)) "?" else format(no)), ": ", what,
                         if (length(facts)) paste0(" (", paste(facts, collapse = ", "), ")")))
  }
  # the edit log as recorded (English: lcqc_peak_edit_text())
  ln <- as.character(unlist(d$lines))
  ln <- ln[!is.na(ln) & nzchar(ln)]
  if (length(ln)) out <- c(out, paste0("\u2022 ", ln))
  by <- as.character(unlist(d$by))
  by <- by[!is.na(by) & nzchar(by)]
  if (length(by)) out <- c(out, sprintf(tr("Edited by: %s"), paste(by, collapse = ", ")))
  rs <- as.character(unlist(d$reasons))
  rs <- rs[!is.na(rs) & nzchar(rs)]
  if (length(rs)) out <- c(out, paste0(tr("Reason"), ": ", paste(rs, collapse = "; ")))
  out
}

.db_fd_excluded <- function(d, flag, lang, tr, num) {
  n <- .db_fd_num(d$n)
  mx <- .db_fd_num(d$unassigned_max_pct)
  rows <- .db_fd_rows(d$peaks)
  unclaimed <- identical(flag, "peaks_excluded_unclaimed")
  if (unclaimed) rows <- Filter(function(r) isTRUE(as.logical(.db_fd_chr(r$blocking))), rows)
  out <- if (unclaimed) {
    sprintf(tr("Excluded peaks in no method window above the limit for unassigned peaks (%s %%): %s"),
            if (is.na(mx)) "?" else num(mx), format(length(rows)))
  } else {
    c(sprintf(tr("Peaks excluded by hand: %s"), format(as.integer(if (is.na(n)) length(rows) else n))),
      if (!is.na(mx)) sprintf(tr("Limit for unassigned peaks: %s %%"), num(mx)))
  }
  for (r in rows) {
    no <- .db_fd_num(r$peak_no)
    facts <- character(0)
    rt <- .db_fd_num(r$rt)
    if (!is.na(rt)) facts <- c(facts, sprintf(tr("tR %s min"), num(rt, 2)))
    ap <- .db_fd_num(r$area_pct)
    if (!is.na(ap)) facts <- c(facts, sprintf(tr("%s %% of the peak area"), num(ap, 2)))
    where <- if (isTRUE(as.logical(.db_fd_chr(r$claimed)))) tr("in a method window") else tr("in no method window")
    if (isTRUE(as.logical(.db_fd_chr(r$blocking)))) where <- paste0(where, ", ", tr("above the limit for unassigned peaks"))
    out <- c(out, paste0(sprintf(tr("Peak %s"), if (is.na(no)) "?" else format(no)),
                         if (length(facts)) paste0(" (", paste(facts, collapse = ", "), ")"), ": ", where))
  }
  out
}

.db_fd_or <- function(x, y) if (is.null(x) || !length(x) || is.na(x[1])) y else x
