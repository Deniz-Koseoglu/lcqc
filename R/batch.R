#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#BATCHES (design/phase3_certificates_spec.md section 4, WP3): a folder of chromatograms of column tests becomes a plan
#(one row per file: order, SHA-256, what the file says about itself, the serial of its column from every source,
#its role, run values, replicate groups and the review flags of 4.1), the plan is run through the headless engine
#(lcqc_process(), one analysis file of format 2 per injection in a working folder, resumable and stoppable between
#items), and the result is reviewed per column (4.3). Saving to the database is R/db_batch.R.
#
#The working folder of a batch (4.2): plan.json (the plan, exact: jsonlite::serializeJSON), method.json (the method
#definition run, exact), state.json (per item: pending, done, error, ...; the progress the app polls), summary.json
#(the review data once the run ends or stops), <seq>.lcqc (one analysis per test injection, written as soon as it is
#done), STOP (written to stop the run between items), RUNNING (the lock of the process running it). Every JSON file is
#written to a temporary file first and then renamed, so that a reader never sees half a file.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#The file types of tab 1 that a batch folder is searched for (not recursive)
.lcqc_batch_ext <- c("csv", "txt", "tsv", "lcd", "gcd", "qgd", "cdf")

#The default pattern of a blank injection (file name or Sample Name, case ignored): blank, Russian blank, Turkish
#empty and blind
.lcqc_batch_blank_default <- "blank|\u0431\u043b\u0430\u043d\u043a|bo\u015f|k\u00f6r"

#The serial sources in the order of 4.1 (the first that has the serial is its source)
.lcqc_batch_sources <- c("pasted", "sample_id", "sample_name", "file_name")

#Back-pressure units a file's hint may have, in bar
.lcqc_batch_bp_factor <- c(bar = 1, mpa = 10, kpa = 0.01, psi = 0.0689475729, atm = 1.01325)

#The files of a batch's working folder
.lcqc_batch_path <- function(workdir, what) {
  file.path(workdir, switch(what, plan = "plan.json", method = "method.json", state = "state.json",
                            summary = "summary.json", save = "save.json", stop = "STOP", lock = "RUNNING", what))
}

#Whether a file name is one a batch writes into its working folder: its JSON files, <seq>.lcqc, the lock and stop
#files, the temporary files of a write-then-rename, and the result of a job of an older version. Nothing else may be in
#a working folder (lcqc_batch_run() refuses it), and the save removes exactly these files (review of WP3: a working
#folder that was the folder of the raw files lost them).
.lcqc_batch_own_file <- function(name) {
  grepl(paste0("^(plan|method|state|summary|save)[.]json$|^[0-9]+[.]lcqc$|^RUNNING$|^STOP$",
               "|^[.](plan|method|state|summary|save)[.]json_[0-9a-f]+$|^[.][0-9]+[.]lcqc_[0-9a-f]+$",
               "|^[A-Za-z0-9_]+[.]result[.]rds([.]tmp)?$"), name)
}

#The entries of a working folder that a batch did not write (files and subfolders)
.lcqc_batch_foreign <- function(workdir) {
  f <- list.files(workdir, all.files = TRUE, no.. = TRUE)
  f[!.lcqc_batch_own_file(f) | dir.exists(file.path(workdir, f))]
}

#Remove the files of a batch from its working folder, and the folder when nothing else is left in it
.lcqc_batch_clean <- function(workdir) {
  if (is.null(workdir) || is.na(workdir) || !dir.exists(workdir)) return(invisible(FALSE))
  f <- list.files(workdir, all.files = TRUE, no.. = TRUE)
  own <- f[.lcqc_batch_own_file(f) & !dir.exists(file.path(workdir, f))]
  unlink(file.path(workdir, own))
  if (!length(list.files(workdir, all.files = TRUE, no.. = TRUE))) unlink(workdir, recursive = TRUE)
  invisible(!dir.exists(workdir))
}

#The lock of a working folder (RUNNING, state.json): the process id, its start time and the computer, so that a
#process id used again by another program after a crash, or a lock written on another computer, is not taken for
#the batch's own process (review of WP3)
.lcqc_host <- function() toupper(as.character(Sys.info()[["nodename"]]))
.lcqc_pid_created <- function(pid) {
  if (!requireNamespace("ps", quietly = TRUE)) return(NA_real_)
  tryCatch(as.numeric(ps::ps_create_time(ps::ps_handle(as.integer(pid)))), error = function(e) NA_real_)
}
.lcqc_lock_me <- function() {
  list(pid = Sys.getpid(), pid_created = .lcqc_pid_created(Sys.getpid()), host = .lcqc_host())
}
# Whether a lock (pid, pid_created, host; a lock of one line holds the process id only) is held by a live process: on
# another computer it cannot be checked and counts as held (lcqc_batch_unlock() breaks it)
.lcqc_lock_alive <- function(pid, created = NA, host = NA) {
  pid <- suppressWarnings(as.integer(unlist(pid))[1])
  if (!length(pid) || is.na(pid)) return(FALSE)
  host <- .lcqc_txt1(host)
  if (!is.na(host) && nzchar(host) && !identical(toupper(host), .lcqc_host())) return(TRUE)
  if (!.lcqc_pid_alive(pid)) return(FALSE)
  created <- suppressWarnings(as.numeric(unlist(created))[1])
  if (!length(created) || is.na(created)) return(TRUE)
  now <- .lcqc_pid_created(pid)
  is.na(now) || abs(now - created) < 2
}
.lcqc_lock_read <- function(path) {
  x <- tryCatch(readLines(path, warn = FALSE), error = function(e) character())
  list(pid = x[1], pid_created = if (length(x) >= 2L) x[2] else NA, host = if (length(x) >= 3L) x[3] else NA)
}

#Refuse a batch plan (class lcqc_batch_plan, with $code and the parameters of the message; the text of the code is in
#lcqc_labels(lang, "batch_refusal"))
.lcqc_batch_refuse <- function(code, message, ...) {
  .lcqc_abort("lcqc_batch_plan", message, code = code, ...)
}

#Refuse to run or load a working folder (class lcqc_batch_resume, with $code)
.lcqc_batch_resume_refuse <- function(code, message, ...) {
  .lcqc_abort("lcqc_batch_resume", message, code = code, ...)
}

#Natural order of texts: "col2" before "col10", case ignored (ICU collation with numeric ordering)
.lcqc_natural_order <- function(x) {
  x <- enc2utf8(as.character(x))
  x[is.na(x)] <- ""
  stringi::stri_order(x, opts_collator = stringi::stri_opts_collator(locale = "en_US", numeric = TRUE, strength = 2))
}

#A back pressure in another unit (NA when a unit is not known; a value without a unit is taken as in 'to')
.lcqc_batch_bp_convert <- function(value, from, to) {
  #(a back pressure is a positive number: 0 or less is no value)
  if (is.na(value) || value <= 0) return(NA_real_)
  if (is.na(from) || !nzchar(trimws(from))) return(value)
  f <- .lcqc_batch_bp_factor[tolower(trimws(from))]
  t <- .lcqc_batch_bp_factor[tolower(trimws(to))]
  if (is.na(f) || is.na(t)) return(NA_real_)
  unname(value * f / t)
}

#A number as typed: decimal comma accepted ("165,5"), thousands not
.lcqc_batch_number <- function(x) {
  x <- trimws(as.character(x))
  x <- ifelse(grepl("^[+-]?[0-9]*,[0-9]+$", x), sub(",", ".", x, fixed = TRUE), x)
  suppressWarnings(as.numeric(x))
}

#Lines of a pasted text (a vector of lines, or one text with line breaks): trimmed; empty lines at the start and end
#dropped, empty lines inside kept as NA (a row without a value)
.lcqc_batch_lines <- function(x) {
  if (is.null(x) || !length(x)) return(character())
  x <- unlist(strsplit(enc2utf8(as.character(x)), "\r?\n"))
  x <- trimws(x)
  x[is.na(x)] <- ""
  keep <- which(nzchar(x))
  if (!length(keep)) return(character())
  x <- x[min(keep):max(keep)]
  x[!nzchar(x)] <- NA_character_
  x
}

#The files of a batch: a folder (its files of the tab-1 types, not recursive) or the paths of files. Normalised paths.
.lcqc_batch_files <- function(files) {
  if (!is.character(files) || !length(files) || anyNA(files)) {
    .lcqc_batch_refuse("no_files", "'files' must be a folder or the paths of chromatogram files.")
  }
  if (length(files) == 1L && dir.exists(files)) {
    f <- list.files(files, full.names = TRUE, recursive = FALSE, include.dirs = FALSE)
    f <- f[!dir.exists(f) & tolower(tools::file_ext(f)) %in% .lcqc_batch_ext]
    if (!length(f)) .lcqc_batch_refuse("no_files", "No chromatogram files were found.", folder = files)
    files <- f
  }
  for (f in files) {
    if (!file.exists(f) || dir.exists(f)) .lcqc_batch_refuse("file_missing", paste0("The file does not exist: ", f), file = f)
  }
  normalizePath(files, winslash = "/", mustWork = TRUE)
}

#The units a pasted back pressure may carry after its number ("150 bar", "15 MPa"; review of WP3)
.lcqc_batch_unit_re <- "([0-9.,])[[:space:]]*(bar|mpa|kpa|psi|atm)[[:space:]]*$"

#One pasted value as a number in the method's unit 'to': NA for an empty cell; a unit after the number is converted;
#list(value, ok) (ok = FALSE: not a number, or not a positive one)
.lcqc_batch_value <- function(txt, to) {
  txt <- trimws(as.character(txt))
  if (is.na(txt) || !nzchar(txt)) return(list(value = NA_real_, ok = TRUE))
  unit <- NA_character_
  if (grepl(.lcqc_batch_unit_re, txt, ignore.case = TRUE)) {
    unit <- tolower(sub(paste0("^.*", .lcqc_batch_unit_re), "\\2", txt, ignore.case = TRUE))
    txt <- trimws(sub(.lcqc_batch_unit_re, "\\1", txt, ignore.case = TRUE))
  }
  v <- .lcqc_batch_number(txt)
  if (is.na(v) || v <= 0) return(list(value = NA_real_, ok = FALSE))
  list(value = if (is.na(unit)) v else .lcqc_batch_bp_convert(v, unit, to), ok = TRUE)
}

#The pasted run values (4.1): list(mode = "none" | "row" | "serial", values). 'x': NULL; numbers (one per test row);
#a data.frame(serial, value) (or bp); text (lines): one value per line (one per test row) or 'serial <TAB> value'
#per line (a tab, a semicolon or spaces between them; a serial without a value, e.g. an empty Excel cell, has none).
#A value is a positive number, with a decimal point or comma, and may carry a unit after it (bar, MPa, kPa, psi,
#atm), converted to 'unit' (the method's).
.lcqc_batch_run_values_in <- function(x, n_test, unit = "bar") {
  none <- list(mode = "none", values = NULL)
  if (is.null(x) || !length(x)) return(none)
  unit <- .lcqc_txt1(unit) %|na|% "bar"
  refuse_value <- function(line, text) {
    .lcqc_batch_refuse("run_value_number", sprintf("Not a back pressure in line %d: %s", line, text), line = line,
                       text = text)
  }
  values <- function(v) {
    out <- numeric(length(v))
    for (k in seq_along(v)) {
      r <- .lcqc_batch_value(v[k], unit)
      if (!r$ok) refuse_value(k, v[k])
      out[k] <- r$value
    }
    out
  }
  by_row <- function(v) {
    if (length(v) != n_test) {
      .lcqc_batch_refuse("run_value_count", sprintf("The pasted list has %d values for %d test injections.", length(v), n_test),
                         n_pasted = length(v), n_test = n_test)
    }
    list(mode = "row", values = as.numeric(v))
  }
  if (is.data.frame(x)) {
    vcol <- intersect(c("value", "bp"), names(x))
    if (!"serial" %in% names(x) || !length(vcol)) {
      .lcqc_batch_refuse("run_value_format", "A table of run values needs the columns 'serial' and 'value'.")
    }
    v <- x[[vcol[1]]]
    v <- values(if (is.numeric(v)) ifelse(is.na(v), "", format(v, digits = 15, trim = TRUE)) else as.character(v))
    s <- trimws(as.character(x$serial))
    return(list(mode = "serial", values = data.frame(serial = s, key = lcqc_key(s), value = v, stringsAsFactors = FALSE)))
  }
  if (is.numeric(x)) {
    bad <- which(!is.na(x) & x <= 0)
    if (length(bad)) refuse_value(bad[1], as.character(x[bad[1]]))
    return(by_row(x))
  }
  lines <- unlist(strsplit(enc2utf8(as.character(x)), "\r?\n"))
  lines[is.na(lines)] <- ""
  #(a byte-order mark, a no-break space or a zero-width space from a copied cell is a space)
  lines <- gsub("[\u00a0\u200b\ufeff]", " ", lines)
  filled <- which(nzchar(trimws(lines)))
  if (!length(filled)) return(none)
  lines <- lines[min(filled):max(filled)]
  parts <- lapply(lines, function(l) {
    if (!nzchar(trimws(l))) return(character())
    sep <- if (grepl("\t", l, fixed = TRUE)) "\t" else if (grepl(";", l, fixed = TRUE)) ";" else NA_character_
    if (is.na(sep)) {
      #(spaces: a unit after the number belongs to the number)
      p <- strsplit(trimws(l), "[[:space:]]+")[[1]]
      n <- length(p)
      if (n >= 2L && grepl("^(bar|mpa|kpa|psi|atm)$", p[n], ignore.case = TRUE) && grepl("[0-9.,]$", p[n - 1L])) {
        p <- c(p[seq_len(n - 2L)], paste(p[n - 1L], p[n]))
      }
      return(p)
    }
    #(a cell left empty at the end of the line is a serial without a value)
    p <- trimws(c(strsplit(l, sep, fixed = TRUE)[[1]], if (grepl(paste0("[", sep, "][ ]*$"), l)) ""))
    while (length(p) > 2L && !nzchar(p[length(p)])) p <- p[-length(p)]
    p
  })
  np <- lengths(parts)
  if (all(np <= 1L)) {
    v <- vapply(parts, function(p) if (length(p)) p else "", character(1))
    return(by_row(values(v)))
  }
  #(serial and value per line; a line with a serial only is ambiguous unless its value cell is there, empty)
  if (all(np[np > 0L] == 2L)) {
    keep <- which(np > 0L)
    s <- vapply(parts[keep], `[`, "", 1L)
    v <- vapply(parts[keep], function(p) if (length(p) == 2L) p[2] else "", "")
    num <- numeric(length(keep))
    for (k in seq_along(keep)) {
      r <- .lcqc_batch_value(v[k], unit)
      if (!r$ok) refuse_value(keep[k], v[k])
      num[k] <- r$value
    }
    return(list(mode = "serial", values = data.frame(serial = s, key = lcqc_key(s), value = num, stringsAsFactors = FALSE)))
  }
  .lcqc_batch_refuse("run_value_format", "Paste one value per test injection, or a serial number and a value per line.")
}

#A run value pasted for a serial number that no test row of the plan has (a typing error) is refused (review of
#WP3: it was dropped without notice)
.lcqc_batch_rv_check <- function(pl) {
  rv <- attr(pl, "batch")$run_values
  if (!identical(rv$mode, "serial") || !is.data.frame(rv$values) || !nrow(rv$values)) return(invisible(TRUE))
  test <- pl$role == "test" & pl$state != "error"
  known <- c(pl$serial[test], unlist(lapply(pl$serial_candidates[test], function(j) {
    if (is.na(j)) character() else unlist(.lcqc_batch_cand_read(j))
  })))
  known <- unique(lcqc_key(known[!is.na(known)]))
  bad <- which(!(rv$values$key %in% known))
  if (length(bad)) {
    s <- rv$values$serial[bad[1]]
    .lcqc_batch_refuse("run_value_serial", paste0("A run value is pasted for a serial number that is not in the batch: ", s, "."),
                       serial = s)
  }
  invisible(TRUE)
}

#The rows of a plan that take pasted values: test injections that are not refused
.lcqc_batch_test_rows <- function(plan) which(plan$role == "test" & plan$state != "error")

#The serials one source gives, through lcqc_db_find_column() (several: ambiguous; an unregistered serial found by a
#line pattern counts, as the app offers to register it). Without a database: the text itself. list(serials,
#registered (logical per serial), column_id).
.lcqc_batch_find <- function(db, text, source, cache) {
  none <- list(serials = character(), registered = logical(), column_id = numeric())
  if (.lcqc_blank(text)) return(none)
  text <- trimws(as.character(text))
  if (is.null(db)) {
    s <- .lcqc_clean_text(if (source == "file_name") sub("\\.[A-Za-z0-9]{1,5}$", "", basename(text)) else text)
    return(if (is.na(s)) none else list(serials = s, registered = NA, column_id = NA_real_))
  }
  ck <- paste(source, text, sep = "\r")
  if (!is.null(cache[[ck]])) return(cache[[ck]])
  key <- if (source == "file_name") "file_name" else if (source == "sample_name") "sample_name" else "sample_id"
  r <- lcqc_db_find_column(db, stats::setNames(text, key))
  out <- if (nrow(r)) {
    u <- !duplicated(lcqc_key(r$serial))
    list(serials = r$serial[u], registered = r$registered[u], column_id = r$column_id[u])
  } else if (source == "pasted") {
    #(a pasted serial that is not registered stays the user's serial: serial_unknown, Register...)
    s <- .lcqc_clean_text(text)
    if (is.na(s)) none else list(serials = s, registered = FALSE, column_id = NA_real_)
  } else none
  cache[[ck]] <- out
  out
}

#The serial of a row from its candidates (4.1): the sources in the order pasted, Sample ID, Sample Name, file name.
#Without a database the file name is used only when no other source gives a serial (a file name is no serial
#without the register to check it against). list(serial, source, conflict).
.lcqc_batch_resolve <- function(cand, with_db) {
  got <- Filter(function(s) length(cand[[s]]) > 0L, .lcqc_batch_sources)
  if (!with_db && length(got) > 1L) got <- setdiff(got, "file_name")
  if (!length(got)) return(list(serial = NA_character_, source = NA_character_, conflict = FALSE))
  all_s <- unlist(lapply(got, function(s) cand[[s]]))
  keys <- unique(lcqc_key(all_s))
  if (length(keys) > 1L) return(list(serial = NA_character_, source = NA_character_, conflict = TRUE))
  list(serial = all_s[1], source = got[1], conflict = FALSE)
}

#Candidates as stored in batch_item.serial_candidates: JSON {pasted, sample_id, sample_name, file_name}, each a
#serial, a list of serials (ambiguous) or null
.lcqc_batch_cand_json <- function(cand) {
  x <- lapply(.lcqc_batch_sources, function(s) {
    v <- cand[[s]]
    if (!length(v)) NULL else if (length(v) == 1L) v else I(v)
  })
  names(x) <- .lcqc_batch_sources
  as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", na = "null"))
}
.lcqc_batch_cand_read <- function(json) {
  x <- tryCatch(jsonlite::fromJSON(json, simplifyVector = TRUE), error = function(e) list())
  out <- lapply(.lcqc_batch_sources, function(s) { v <- x[[s]]; if (is.null(v)) character() else as.character(v) })
  names(out) <- .lcqc_batch_sources
  out
}

#' @title Plan a batch of column tests
#'
#' @description Builds the plan of a batch (design/phase3_certificates_spec.md 4.1): one row per chromatogram file,
#' in injection order, with its SHA-256, what the file says about itself (\code{\link{lcqc_file_meta}}), the serial
#' number of its column resolved from every source, its role (test injection or blank), its run value (back
#' pressure), its replicate group and injection number, and the review flags of the plan.
#'
#' @param files A folder (every file of the types tab 1 reads, not in subfolders) or the paths of the files.
#' @param serials \code{NULL}, or serial numbers pasted one per line (a text with line breaks, or a vector), matched
#' to the test injections in the order of the plan. A list of another length than the number of test injections is
#' refused.
#' @param run_values \code{NULL}, or the back pressures (in the method's unit): numbers (one per test injection),
#' pasted text (one value per line, one per test injection; or \code{serial <TAB> value} per line, matched by serial
#' number), or a \code{data.frame(serial, value)}. A decimal comma is read.
#' @param db \code{NULL}, or the open database (\code{\link{lcqc_db_open}}): serials are then resolved through
#' \code{\link{lcqc_db_find_column}} and the flags that need the register are raised.
#' @param lot,product \code{NULL}, or the lot or product the batch is for (id, uid or number): a column of another
#' lot or product is flagged \code{serial_other_lot}.
#' @param version \code{NULL}, or the method version run (id or uid): its number of replicates, the unit of its back
#' pressure, and the \code{method_not_linked} flag.
#' @param replicates \code{NULL} (the version's), or the number of injections each column should have.
#' @param blank_pattern A regular expression (case ignored) that marks a blank injection by its file name or Sample
#' Name; \code{NULL} (option \code{lcqc.batch_blank_pattern} unset): \code{blank} and the Russian and Turkish words
#' for a blank injection.
#' @param instrument \code{NULL} (with a database: the only registered instrument, as
#' \code{\link{lcqc_db_default_instrument}} offers it; else none), \code{NA} (no instrument chosen), or the instrument
#' (id, uid or name). Only for the flag \code{instrument_mismatch} (Q10: choosing an instrument is optional).
#'
#' @return A \code{data.frame}, one row per file in the order of the plan: \code{seq}, \code{file} (path),
#' \code{file_name}, \code{sha256}, \code{size}, \code{format}, \code{sample_name}, \code{sample_id},
#' \code{acquired_raw}, \code{acquired_utc}, \code{sequence_no}, \code{vial}, \code{file_injection_no},
#' \code{instrument_name}, \code{acq_method}, \code{role} (\code{"test"}, \code{"blank"}), \code{state} (\code{"ok"},
#' \code{"error"}: refused, \code{"excluded"}), \code{reason_code}, \code{reason}, \code{pasted} (the pasted serial),
#' \code{serial_candidates} (JSON: every source as resolved), \code{serial}, \code{serial_source} (\code{"pasted"},
#' \code{"sample_id"}, \code{"sample_name"}, \code{"file_name"}, \code{"chosen"}), \code{column_id}, \code{column_uid},
#' \code{registered}, \code{column_status}, \code{product_id}, \code{part_number}, \code{lot_id}, \code{lot_number},
#' \code{len_mm}, \code{id_mm}, \code{dp_um} (the product's column dimensions), \code{prior_analysis_id},
#' \code{prior_verdict}, \code{prior_tests}, \code{duplicate_of} (the analysis that already holds this raw file),
#' \code{bp_typed}, \code{bp_pasted}, \code{bp_hint}, \code{bp} and \code{bp_source} (\code{"typed"},
#' \code{"pasted"}, \code{"file"}), \code{group}, \code{group_n}, \code{injection_no}, \code{blank_seq} (the blank
#' injection used for the S/N of a test row), \code{flags} (a list of flag codes, \code{\link{lcqc_flags}}),
#' \code{acks} (a list: flag -> reason), \code{mark} (\code{"ok"}, \code{"warn"}, \code{"unknown"}: the preview's
#' check mark, warning sign and cross) and \code{blocks_next}. Attribute \code{"batch"}: what the plan was made with.
#'
#' @details
#' \itemize{
#'   \item Order: by injection time when every readable file has one, else by sequence number when every one has it,
#'   else by the natural order of the file names (\code{col2} before \code{col10}). LabSolutions writes no sequence
#'   number into its files.
#'   \item A file whose SHA-256 equals that of an earlier row is refused (\code{state = "error"}, "same file as row
#'   n") and stays in the plan; a file already saved as a valid analysis gets \code{duplicate}; two files with the same
#'   injection time get \code{same_injection}.
#'   \item Serial numbers: the pasted serial, the Sample ID, the Sample Name and the file name are each resolved; when
#'   they agree, the serial is taken from the first of them; when two disagree the row gets \code{serial_conflict} and
#'   needs a serial chosen by hand (\code{\link{lcqc_batch_plan_set}}). A row without a registered serial (or of a
#'   scrapped or void column) gets \code{serial_unknown}. Both block the next step of the wizard (\code{blocks_next}).
#'   \item Rows of one serial form a replicate group (\code{injection_no} in the order of the plan); a group of another
#'   size than the version's replicates gets \code{replicates_n}, a gap in the sequence or injection numbers of a
#'   serial \code{injection_gap}.
#'   \item With a database: \code{serial_other_lot}, \code{status_shipped}, \code{retest} (the column has a deciding
#'   analysis), \code{method_not_linked}, \code{instrument_mismatch}; \code{mixed_acq_method} when the files name more
#'   than one acquisition method.
#'   \item A blank injection (by the pattern) is used for the S/N of the test injections after it (until the next
#'   blank); it is not a test and has no serial.
#' }
#'
#' @seealso \code{\link{lcqc_batch_plan_set}}, \code{\link{lcqc_batch_run}}, \code{\link{lcqc_file_meta}}
#' @export
lcqc_batch_plan <- function(files, serials = NULL, run_values = NULL, db = NULL, lot = NULL, product = NULL,
                            version = NULL, replicates = NULL, blank_pattern = getOption("lcqc.batch_blank_pattern"),
                            instrument = NULL) {
  source_dir <- if (is.character(files) && length(files) == 1L && !is.na(files) && dir.exists(files)) files else NA_character_
  paths <- .lcqc_batch_files(files)
  n <- length(paths)
  pattern <- if (is.null(blank_pattern) || .lcqc_blank(blank_pattern)) .lcqc_batch_blank_default else as.character(blank_pattern)[1]
  if (!is.null(replicates) && (!is.numeric(replicates) || length(replicates) != 1L || is.na(replicates) || replicates < 1)) {
    stop("'replicates' must be NULL or a whole number of at least 1.", call. = FALSE)
  }

  #what each file says about itself (a file that cannot be read, e.g. still held by the acquisition software, is
  #refused; its warnings are not passed on; review of WP3)
  meta <- lapply(paths, function(p) tryCatch(suppressWarnings(lcqc_file_meta(p)), error = function(e) e))
  sha <- vapply(paths, function(p) tryCatch(suppressWarnings(lcqc_sha256(path = p)), error = function(e) NA_character_), "",
                USE.NAMES = FALSE)
  for (i in which(is.na(sha) & !vapply(meta, inherits, logical(1), "error"))) {
    meta[[i]] <- simpleError("the file is open in another program or access is denied")
  }
  #(a text file that holds no table of numbers is no chromatogram, e.g. notes kept in the folder)
  for (i in which(!vapply(meta, inherits, logical(1), "error") & tolower(tools::file_ext(paths)) %in% c("csv", "txt", "tsv"))) {
    if (!.lcqc_batch_looks_like_table(paths[i])) meta[[i]] <- structure(simpleError("it holds no table of numbers"), not_table = TRUE)
  }
  g <- function(k, na) vapply(meta, function(m) if (inherits(m, "error")) na else { v <- m[[k]]; if (is.null(v) || !length(v)) na else v[1] }, na)
  pl <- data.frame(file = paths, file_name = basename(paths), stringsAsFactors = FALSE)
  pl$sha256 <- sha
  pl$size <- as.numeric(file.size(paths))
  pl$format <- g("format", NA_character_)
  pl$sample_name <- g("sample_name", NA_character_)
  pl$sample_id <- g("sample_id", NA_character_)
  pl$acquired_raw <- g("acquired_raw", NA_character_)
  pl$acquired_utc <- g("acquired_utc", NA_character_)
  pl$acquired_tz_known <- vapply(meta, function(m) {
    if (inherits(m, "error") || is.null(m$acquired_tz_known) || !length(m$acquired_tz_known)) NA else as.logical(m$acquired_tz_known[1])
  }, NA)
  pl$sequence_no <- g("sequence_no", NA_integer_)
  pl$vial <- g("vial", NA_character_)
  pl$file_injection_no <- g("injection_no", NA_integer_)
  pl$instrument_name <- g("instrument_name", NA_character_)
  pl$acq_method <- g("acq_method", NA_character_)
  hint <- g("bp_hint", NA_real_)
  hint_unit <- g("bp_hint_unit", NA_character_)
  unreadable <- vapply(meta, inherits, logical(1), "error")

  #order (R2): injection time when every readable file has one and all of them know the time zone alike (a time in
  #UTC and a local time without its zone cannot be compared), else sequence number, else the natural file-name order
  nat <- integer(n)
  nat[.lcqc_natural_order(pl$file_name)] <- seq_len(n)
  ok <- !unreadable
  tz_alike <- length(unique(as.character(pl$acquired_tz_known[ok]))) <= 1L
  order_by <- if (any(ok) && all(!is.na(pl$acquired_utc[ok])) && tz_alike) "acquired" else
    if (any(ok) && all(!is.na(pl$sequence_no[ok]))) "sequence" else "file_name"
  ord <- switch(order_by,
                acquired = order(unreadable, pl$acquired_utc, nat),
                sequence = order(unreadable, pl$sequence_no, nat),
                order(unreadable, nat))
  pl <- pl[ord, , drop = FALSE]
  hint <- hint[ord]
  hint_unit <- hint_unit[ord]
  unreadable <- unreadable[ord]
  meta_err <- meta[ord]
  rownames(pl) <- NULL
  pl$seq <- seq_len(n)
  pl <- pl[, c("seq", setdiff(names(pl), "seq"))]

  #role, refusals (unreadable file, same file as an earlier row)
  nm_txt <- ifelse(is.na(pl$sample_name), "", pl$sample_name)
  is_blank <- stringi::stri_detect_regex(pl$file_name, pattern, case_insensitive = TRUE) |
    stringi::stri_detect_regex(nm_txt, pattern, case_insensitive = TRUE)
  pl$role <- ifelse(is_blank, "blank", "test")
  pl$state <- "ok"
  pl$reason_code <- NA_character_
  pl$reason <- NA_character_
  for (i in which(unreadable)) {
    pl$state[i] <- "error"
    pl$reason_code[i] <- "unreadable"
    pl$reason[i] <- paste("The file cannot be read:", conditionMessage(meta_err[[i]]))
  }
  #(a file without a SHA-256 is refused above; no two of them are the same file)
  first <- match(pl$sha256, pl$sha256, incomparables = NA)
  for (i in which(!is.na(first) & first < seq_len(n) & pl$state != "error")) {
    pl$state[i] <- "error"
    pl$reason_code[i] <- "same_file"
    pl$reason[i] <- sprintf("same file as row %d", first[i])
  }

  #pasted serials: one per test row (refused otherwise)
  test_rows <- .lcqc_batch_test_rows(pl)
  pl$pasted <- NA_character_
  pasted <- .lcqc_batch_lines(serials)
  if (length(pasted)) {
    if (length(pasted) != length(test_rows)) {
      .lcqc_batch_refuse("serial_count", sprintf("The pasted list has %d serial numbers for %d test injections.",
                                                 length(pasted), length(test_rows)),
                         n_pasted = length(pasted), n_test = length(test_rows))
    }
    pl$pasted[test_rows] <- pasted
  }

  #every source of the serial, resolved
  cache <- new.env(parent = emptyenv())
  pl$serial_candidates <- NA_character_
  for (i in test_rows) {
    cand <- lapply(.lcqc_batch_sources, function(s) {
      txt <- switch(s, pasted = pl$pasted[i], sample_id = pl$sample_id[i], sample_name = pl$sample_name[i],
                    file_name = pl$file_name[i])
      .lcqc_batch_find(db, txt, s, cache)$serials
    })
    names(cand) <- .lcqc_batch_sources
    pl$serial_candidates[i] <- .lcqc_batch_cand_json(cand)
  }

  #what the plan is for
  info <- list(lot_id = NA_real_, product_id = NA_real_, version_id = NA_real_, version_uid = NA_character_,
               method_id = NA_real_, replicates = NA_integer_, bp_unit = "bar", instrument_id = NA_real_,
               db_uid = NA_character_)
  if (!is.null(db)) {
    .lcqc_need_db()
    info$db_uid <- .lcqc_txt1(db$uid)
    info <- lcqc_db_read(db, function(con) {
      if (!is.null(lot)) info$lot_id <- .lcqc_ref_id(con, lot, "lot", "lot_id", keycol = "lot_key", entity = "lot")
      if (!is.null(product)) info$product_id <- .lcqc_ref_id(con, product, "product", "product_id", keycol = "part_key", entity = "product")
      if (!is.null(version)) {
        vid <- .lcqc_version_ref(con, version)
        v <- DBI::dbGetQuery(con, "SELECT version_id, uid, method_id, replicates, conditions_json FROM method_version
                                   WHERE version_id = ?", params = list(vid))
        info$version_id <- as.numeric(v$version_id)
        info$version_uid <- v$uid
        info$method_id <- as.numeric(v$method_id)
        info$replicates <- as.integer(v$replicates)
        info$bp_unit <- .lcqc_txt1(.lcqc_method_conditions_read(v$conditions_json)$bp_unit) %|na|% "bar"
      }
      if (is.null(instrument)) {
        d <- .lcqc_default_instrument_con(con)
        if (!is.null(d)) {
          info$instrument_id <- as.numeric(d$instrument_id[1])
          #(offered, not chosen: the save records where it came from)
          info$instrument_auto <- TRUE
        }
      } else if (!(length(instrument) == 1L && is.na(instrument))) {
        info$instrument_id <- .lcqc_ref_id(con, instrument, "instrument", "instrument_id", namecol = "name",
                                           entity = "instrument")
      }
      info
    })
  } else if (!is.null(lot) || !is.null(product) || !is.null(version) || !(is.null(instrument) || (length(instrument) == 1L && is.na(instrument)))) {
    stop("'lot', 'product', 'version' and 'instrument' need the database ('db').", call. = FALSE)
  }
  if (!is.null(replicates)) info$replicates <- as.integer(replicates)
  if (is.null(info$instrument_auto)) info$instrument_auto <- FALSE

  #run values: pasted per row now (by serial once the serials are known), the file's hint in the method's unit
  rv <- .lcqc_batch_run_values_in(run_values, length(test_rows), info$bp_unit)
  pl$bp_typed <- NA_real_
  pl$bp_pasted <- NA_real_
  if (identical(rv$mode, "row")) pl$bp_pasted[test_rows] <- rv$values
  pl$bp_hint <- vapply(seq_len(n), function(i) .lcqc_batch_bp_convert(hint[i], hint_unit[i], info$bp_unit), numeric(1))
  pl$serial <- NA_character_
  pl$serial_source <- NA_character_
  #(a serial chosen by hand, kept while the row is a blank or excluded, for when it is a test again)
  pl$chosen <- NA_character_
  pl$acks <- I(rep(list(list()), n))

  attr(pl, "batch") <- c(info, list(source = source_dir, order_by = order_by, blank_pattern = pattern,
                                    run_values = rv, created_at = lcqc_now_utc(), lcqc_version = .lcqc_version()))
  pl <- .lcqc_batch_derive(pl, db)
  .lcqc_batch_rv_check(pl)
  pl
}

#Whether a text file (csv, txt, tsv) holds a table of numbers: at least three lines with two or more numbers in its
#first 256 kB (zero bytes dropped, so that a UTF-16 export is read too). Only a file that clearly is no chromatogram
#(notes, a list) fails; the reader decides on the others when the batch runs.
.lcqc_batch_looks_like_table <- function(path) {
  b <- tryCatch(suppressWarnings(readBin(path, "raw", n = 262144L)), error = function(e) NULL)
  if (is.null(b)) return(FALSE)
  b <- b[b != as.raw(0)]
  if (!length(b)) return(FALSE)
  txt <- rawToChar(b)
  lines <- strsplit(txt, "\r\n|\n|\r", useBytes = TRUE)[[1]]
  n_num <- vapply(gregexpr("[0-9]+([.,][0-9]+)?", lines, useBytes = TRUE), function(m) sum(m > 0L), integer(1))
  sum(n_num >= 2L) >= 3L
}

#Everything of a plan that follows from its rows and the register (4.1): the serial of each row (unless chosen by
#hand), the column and its product, lot, status and earlier tests, run values, groups, injection numbers, the blank
#used, flags, marks. Called by lcqc_batch_plan() and again by lcqc_batch_plan_set().
.lcqc_batch_derive <- function(pl, db) {
  info <- attr(pl, "batch")
  n <- nrow(pl)
  with_db <- !is.null(db)
  if (!is.na(info$db_uid) && !with_db) stop("This plan was made with a database: give 'db'.", call. = FALSE)
  test <- pl$role == "test" & pl$state == "ok"
  conflict <- logical(n)
  #(a plan of an older version: the serial chosen by hand is in serial_source)
  if (is.null(pl$chosen)) pl$chosen <- ifelse(pl$serial_source %in% "chosen", pl$serial, NA_character_)
  if (is.null(pl$acquired_tz_known)) pl$acquired_tz_known <- NA
  #serials
  for (i in seq_len(n)) {
    if (pl$role[i] != "test" || pl$state[i] == "error") {
      pl$serial[i] <- NA_character_
      pl$serial_source[i] <- NA_character_
      next
    }
    if (!is.na(pl$chosen[i])) {
      pl$serial[i] <- pl$chosen[i]
      pl$serial_source[i] <- "chosen"
      next
    }
    r <- .lcqc_batch_resolve(.lcqc_batch_cand_read(pl$serial_candidates[i]), with_db)
    pl$serial[i] <- r$serial
    pl$serial_source[i] <- r$source
    conflict[i] <- r$conflict
  }
  key <- ifelse(is.na(pl$serial), NA_character_, lcqc_key(pl$serial))

  #the register
  cols <- c("column_id", "column_uid", "registered", "column_status", "product_id", "part_number", "lot_id",
            "lot_number", "len_mm", "id_mm", "dp_um", "prior_analysis_id", "prior_verdict", "prior_tests",
            "duplicate_of", "default_method_id")
  reg <- data.frame(column_id = rep(NA_real_, n), column_uid = NA_character_, registered = if (with_db) FALSE else NA,
                    column_status = NA_character_, product_id = NA_real_, part_number = NA_character_,
                    lot_id = NA_real_, lot_number = NA_character_, len_mm = NA_real_, id_mm = NA_real_, dp_um = NA_real_,
                    prior_analysis_id = NA_real_, prior_verdict = NA_character_, prior_tests = NA_integer_,
                    duplicate_of = NA_real_, default_method_id = NA_real_, stringsAsFactors = FALSE)
  mismatch <- logical(n)
  if (with_db) {
    keys <- unique(key[!is.na(key)])
    shas <- unique(pl$sha256[pl$role == "test" & pl$state != "error"])
    got <- lcqc_db_read(db, function(con) {
      cr <- if (length(keys)) DBI::dbGetQuery(con, paste(
        "SELECT c.column_id, c.uid, c.serial_key, c.status, c.product_id, p.part_number, p.length_mm, p.id_mm,
                p.particle_um, p.default_method_id, c.lot_id, l.lot_number, v.analysis_id AS prior_analysis_id,
                a.verdict AS prior_verdict, v.n_analyses AS prior_tests
           FROM lc_column c JOIN product p ON p.product_id = c.product_id LEFT JOIN lot l ON l.lot_id = c.lot_id
           LEFT JOIN v_column_latest v ON v.column_id = c.column_id LEFT JOIN analysis a ON a.analysis_id = v.analysis_id
          WHERE c.serial_key IN", .lcqc_in(length(keys))), params = as.list(keys)) else NULL
      dup <- .lcqc_raw_matches(con, shas)
      dup_sha <- if (nrow(dup)) DBI::dbGetQuery(con, paste(
        "SELECT r.sha256, MIN(r.analysis_id) AS analysis_id FROM analysis_raw_file r JOIN analysis a ON a.analysis_id = r.analysis_id
          WHERE r.role = 'chromatogram' AND a.invalidated_at IS NULL AND r.sha256 IN", .lcqc_in(length(shas)),
        "GROUP BY r.sha256"), params = as.list(shas)) else NULL
      mm <- vapply(seq_len(n), function(i) {
        pl$role[i] == "test" && pl$state[i] != "error" &&
          .lcqc_instrument_mismatch(con, if (is.na(info$instrument_id)) NULL else info$instrument_id, pl$instrument_name[i])
      }, logical(1))
      #(the lot of the batch and its child lots: a column of a packing lot of it is of this lot, as lcqc_db_batches()
      #counts it)
      tree <- if (!is.na(info$lot_id)) .lcqc_lot_tree(con, info$lot_id) else NULL
      list(cr = cr, dup = dup_sha, mm = mm, tree = tree)
    })
    mismatch <- got$mm
    lot_tree <- as.numeric(got$tree)
    if (!is.null(got$cr) && nrow(got$cr)) {
      cr <- got$cr
      j <- match(key, cr$serial_key)
      hit <- which(!is.na(j))
      reg$column_id[hit] <- as.numeric(cr$column_id[j[hit]])
      reg$column_uid[hit] <- cr$uid[j[hit]]
      reg$registered[hit] <- TRUE
      reg$column_status[hit] <- cr$status[j[hit]]
      reg$product_id[hit] <- as.numeric(cr$product_id[j[hit]])
      reg$part_number[hit] <- cr$part_number[j[hit]]
      reg$lot_id[hit] <- as.numeric(cr$lot_id[j[hit]])
      reg$lot_number[hit] <- cr$lot_number[j[hit]]
      reg$len_mm[hit] <- as.numeric(cr$length_mm[j[hit]])
      reg$id_mm[hit] <- as.numeric(cr$id_mm[j[hit]])
      reg$dp_um[hit] <- as.numeric(cr$particle_um[j[hit]])
      reg$default_method_id[hit] <- as.numeric(cr$default_method_id[j[hit]])
      reg$prior_analysis_id[hit] <- as.numeric(cr$prior_analysis_id[j[hit]])
      reg$prior_verdict[hit] <- cr$prior_verdict[j[hit]]
      reg$prior_tests[hit] <- as.integer(cr$prior_tests[j[hit]])
    }
    if (!is.null(got$dup) && nrow(got$dup)) {
      j <- match(pl$sha256, got$dup$sha256)
      sel <- !is.na(j) & pl$role == "test" & pl$state != "error"
      reg$duplicate_of[sel] <- as.numeric(got$dup$analysis_id[j[sel]])
    }
  }
  for (k in setdiff(cols, "default_method_id")) pl[[k]] <- reg[[k]]

  #run values: typed, else pasted (per row, or by serial), else the file's hint
  pl <- .lcqc_batch_bp_refresh(pl)

  #groups (the rows of one serial, in plan order) and injection numbers
  gk <- ifelse(test, key, NA_character_)
  ug <- unique(gk[!is.na(gk)])
  pl$group <- match(gk, ug)
  pl$group_n <- ifelse(is.na(pl$group), NA_integer_, as.integer(table(factor(pl$group, levels = seq_along(ug)))[pl$group]))
  pl$injection_no <- NA_integer_
  for (gi in seq_along(ug)) {
    m <- which(pl$group %in% gi)
    pl$injection_no[m] <- seq_along(m)
  }
  #the blank of each test row: the last blank before it
  pl$blank_seq <- NA_integer_
  last <- NA_integer_
  for (i in seq_len(n)) {
    if (pl$role[i] == "blank" && pl$state[i] == "ok") last <- pl$seq[i]
    if (test[i]) pl$blank_seq[i] <- last
  }

  #flags (4.1)
  fl <- rep(list(character()), n)
  add <- function(i, f) for (k in i) fl[[k]] <<- c(fl[[k]], f)
  live <- pl$state != "error"
  add(which(test & !is.na(pl$duplicate_of)), "duplicate")
  #(two different files of one injection; a refused copy of a file does not count): the same injection time (times
  #compared only between files that know the time zone alike: a time in UTC and a local time are not the same text),
  #the same name with another extension (an .lcd file and its ASCII export), or the same Sample Name and vial
  #injected within a minute
  tzk <- as.character(pl$acquired_tz_known)
  at <- ifelse(live & !is.na(pl$acquired_utc), paste(tzk, pl$acquired_utc), NA_character_)
  same <- !is.na(at) & at %in% at[duplicated(at) & !is.na(at)]
  bn <- ifelse(live, stringi::stri_trans_tolower(tools::file_path_sans_ext(pl$file_name)), NA_character_)
  ext <- tolower(tools::file_ext(pl$file_name))
  for (b in unique(bn[!is.na(bn) & duplicated(bn)])) {
    m <- which(bn %in% b)
    if (length(unique(ext[m])) > 1L) same[m] <- TRUE
  }
  tnum <- suppressWarnings(as.numeric(as.POSIXct(sub("Z$", "", pl$acquired_utc), format = "%Y-%m-%dT%H:%M:%OS", tz = "UTC")))
  sv <- which(live & !is.na(pl$sample_name) & !is.na(pl$vial) & !is.na(tnum))
  for (a in sv) for (b in sv[sv > a]) {
    if (identical(lcqc_key(pl$sample_name[a]), lcqc_key(pl$sample_name[b])) && identical(pl$vial[a], pl$vial[b]) &&
        identical(tzk[a], tzk[b]) && abs(tnum[a] - tnum[b]) <= 60) same[c(a, b)] <- TRUE
  }
  add(which(same), "same_injection")
  reps <- info$replicates
  for (gi in seq_along(ug)) {
    m <- which(pl$group %in% gi)
    if (!is.na(reps) && length(m) != reps) add(m, "replicates_n")
    gap <- FALSE
    sq <- pl$sequence_no[m]
    if (length(m) && all(!is.na(sq))) {
      missing <- setdiff(seq(min(sq), max(sq)), sq)
      missing <- setdiff(missing, pl$sequence_no[live & !(seq_len(n) %in% m)])
      gap <- length(missing) > 0L
    }
    inj <- pl$file_injection_no[m]
    if (length(m) > 1L && all(!is.na(inj)) && length(setdiff(seq(min(inj), max(inj)), inj))) gap <- TRUE
    if (gap) add(m, "injection_gap")
  }
  for (i in which(test)) {
    if (conflict[i]) {
      add(i, "serial_conflict")
      next
    }
    if (with_db) {
      if (!isTRUE(pl$registered[i]) || pl$column_status[i] %in% c("scrapped", "void")) {
        add(i, "serial_unknown")
        next
      }
      if ((!is.na(info$lot_id) && !(as.numeric(pl$lot_id[i]) %in% c(as.numeric(info$lot_id), lot_tree))) ||
          (!is.na(info$product_id) && !identical(as.numeric(pl$product_id[i]), as.numeric(info$product_id)))) {
        add(i, "serial_other_lot")
      }
      if (pl$column_status[i] %in% c("shipped", "returned")) add(i, "status_shipped")
      if (!is.na(pl$prior_analysis_id[i])) add(i, "retest")
      if (!is.na(info$method_id) && !identical(as.numeric(reg$default_method_id[i]), as.numeric(info$method_id))) {
        add(i, "method_not_linked")
      }
      if (mismatch[i]) add(i, "instrument_mismatch")
    } else if (is.na(pl$serial[i])) {
      add(i, "serial_unknown")
    }
  }
  am <- unique(pl$acq_method[live & !is.na(pl$acq_method)])
  if (length(am) > 1L) add(which(live & !is.na(pl$acq_method)), "mixed_acq_method")
  order_codes <- .lcqc_flag_codes()
  pl$flags <- I(lapply(fl, function(f) { f <- unique(f); f[order(match(f, order_codes))] }))
  pl$mark <- ifelse(!test, NA_character_,
                    ifelse(vapply(pl$flags, function(f) any(f %in% c("serial_unknown", "serial_conflict")), logical(1)), "unknown",
                           ifelse(lengths(pl$flags) > 0L, "warn", "ok")))
  pl$blocks_next <- test & vapply(pl$flags, function(f) any(f %in% c("serial_unknown", "serial_conflict")), logical(1))
  pl
}

#' @title Change a row of a batch plan
#'
#' @description The review actions of a plan row before the run (design/phase3_certificates_spec.md 4.1, 4.3): choose
#' the serial by hand (with a reason), type a run value, exclude a file (with a reason) or take it back, or change the
#' role. The plan is derived again: groups, injection numbers and flags follow.
#'
#' @param plan A plan (\code{\link{lcqc_batch_plan}}).
#' @param seq The row (its \code{seq}).
#' @param serial \code{NULL} (unchanged), a serial number chosen by hand (\code{serial_source = "chosen"}; needs
#' \code{reason}, stored in the row's \code{acks} under the flag it settles: \code{serial_conflict},
#' \code{serial_unknown}, else \code{serial_chosen}), or \code{NA} to resolve the serial from its sources again.
#' @param run_value \code{NULL} (unchanged), the back pressure typed for the row, or \code{NA} to clear it.
#' @param exclude \code{NULL} (unchanged), \code{TRUE} to exclude the file (needs \code{reason}) or \code{FALSE} to take
#' it back.
#' @param role \code{NULL} (unchanged), \code{"test"} or \code{"blank"}.
#' @param reason The reason of a chosen serial or an exclusion.
#' @param db The database the plan was made with (\code{NULL} for a plan made without one).
#'
#' @return The plan, derived again.
#'
#' @seealso \code{\link{lcqc_batch_plan}}
#' @export
lcqc_batch_plan_set <- function(plan, seq, serial = NULL, run_value = NULL, exclude = NULL, role = NULL, reason = NULL,
                                db = NULL) {
  if (!is.data.frame(plan) || is.null(attr(plan, "batch"))) stop("'plan' must be the result of lcqc_batch_plan().", call. = FALSE)
  i <- match(seq, plan$seq)
  if (length(seq) != 1L || is.na(i)) stop("'seq' must be one row of the plan.", call. = FALSE)
  need_reason <- function(what) {
    if (.lcqc_blank(reason)) .lcqc_batch_refuse("reason_needed", paste0("A reason is needed to ", what, "."), what = what)
  }
  if (identical(plan$state[i], "error") && (!is.null(serial) || isTRUE(exclude))) {
    .lcqc_batch_refuse("row_refused", sprintf("Row %d is refused (%s): it cannot be changed.", plan$seq[i], plan$reason[i]))
  }
  if (!is.null(role)) {
    role <- match.arg(role, c("test", "blank"))
    plan$role[i] <- role
    if (role == "test" && is.na(plan$serial_candidates[i])) {
      cand <- lapply(.lcqc_batch_sources, function(s) {
        txt <- switch(s, pasted = plan$pasted[i], sample_id = plan$sample_id[i], sample_name = plan$sample_name[i],
                      file_name = plan$file_name[i])
        .lcqc_batch_find(db, txt, s, new.env(parent = emptyenv()))$serials
      })
      names(cand) <- .lcqc_batch_sources
      plan$serial_candidates[i] <- .lcqc_batch_cand_json(cand)
    }
  }
  if (is.null(plan$chosen)) plan$chosen <- ifelse(plan$serial_source %in% "chosen", plan$serial, NA_character_)
  if (!is.null(serial)) {
    if (length(serial) == 1L && is.na(serial)) {
      if (identical(plan$serial_source[i], "chosen")) plan$serial_source[i] <- NA_character_
      plan$chosen[i] <- NA_character_
      #(the acknowledgements a chosen serial gave settle nothing any more)
      ak <- plan$acks[[i]]
      plan$acks[[i]] <- ak[setdiff(names(ak), c("serial_conflict", "serial_unknown", "serial_chosen"))]
    } else {
      s <- .lcqc_clean_text(serial)
      if (is.na(s)) stop("'serial' must be a serial number, or NA.", call. = FALSE)
      need_reason("choose a serial number by hand")
      had <- intersect(plan$flags[[i]], c("serial_conflict", "serial_unknown"))
      ak <- plan$acks[[i]]
      for (f in if (length(had)) had else "serial_chosen") ak[[f]] <- as.character(reason)[1]
      plan$acks[[i]] <- ak
      plan$serial[i] <- s
      plan$serial_source[i] <- "chosen"
      plan$chosen[i] <- s
    }
  }
  if (!is.null(run_value)) {
    v <- if (is.numeric(run_value)) as.numeric(run_value) else {
      r <- .lcqc_batch_value(run_value, attr(plan, "batch")$bp_unit %||% "bar")
      if (r$ok) r$value else -1
    }
    if (length(v) != 1L || (!is.na(run_value) && is.na(v))) stop("'run_value' must be one number, or NA.", call. = FALSE)
    if (!is.na(v) && v <= 0) {
      .lcqc_batch_refuse("run_value_number", paste0("Not a back pressure in row ", plan$seq[i], ": ", run_value),
                         line = plan$seq[i], text = as.character(run_value))
    }
    plan$bp_typed[i] <- v
  }
  if (!is.null(exclude)) {
    if (isTRUE(exclude)) {
      need_reason("exclude a file")
      plan$state[i] <- "excluded"
      plan$reason_code[i] <- "excluded"
      plan$reason[i] <- as.character(reason)[1]
    } else if (identical(plan$state[i], "excluded")) {
      plan$state[i] <- "ok"
      plan$reason_code[i] <- NA_character_
      plan$reason[i] <- NA_character_
    }
  }
  .lcqc_batch_derive(plan, db)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Running a batch (4.2)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#JSON written to a temporary file in the same folder and renamed over the target (a reader polling the file never
#sees half of it; a rename blocked by a reader is retried). serialize = TRUE: jsonlite::serializeJSON (exact R
#objects).
.lcqc_batch_write_json <- function(x, path, serialize = FALSE) {
  txt <- if (serialize) jsonlite::serializeJSON(x, digits = NA) else
    jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", na = "null", digits = NA, dataframe = "rows", pretty = TRUE)
  tmp <- tempfile(pattern = paste0(".", basename(path), "_"), tmpdir = dirname(path))
  con <- file(tmp, open = "wb")
  writeBin(charToRaw(enc2utf8(as.character(txt))), con)
  close(con)
  for (k in 1:20) {
    if (isTRUE(suppressWarnings(file.rename(tmp, path)))) return(invisible(path))
    Sys.sleep(0.05)
  }
  ok <- file.copy(tmp, path, overwrite = TRUE)
  unlink(tmp)
  if (!ok) stop("The file could not be written: ", path, call. = FALSE)
  invisible(path)
}
.lcqc_batch_read_json <- function(path, serialize = FALSE) {
  if (!file.exists(path)) return(NULL)
  txt <- paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  if (serialize) jsonlite::unserializeJSON(txt) else jsonlite::fromJSON(txt, simplifyVector = FALSE)
}

#The method of a batch as lcqc_process() takes it, and its key (what a resumed run must share with the first)
.lcqc_batch_method <- function(method) {
  if (!is.list(method)) stop("'method' must be lcqc_db_method_definition() of the version run, or a list with its settings.", call. = FALSE)
  settings <- method$settings %||% list()
  if (!is.list(settings)) stop("'method$settings' must be a list of LCQC settings.", call. = FALSE)
  m <- .lcqc_run_method(method)
  rep <- if (is.data.frame(method$version) && nrow(method$version)) method$version$replicate_stat[1] else method$replicate_stat
  # (hashed as the JSON of method.json, not as R's serialize(): the method lcqc_batch_load() reads back from the
  # folder must give the same key, and the JSON round trip changes attribute order and string encodings)
  parts <- list(m$version_uid, lcqc_settings_hash(settings), m$peaks, m$specs, m$cert, m$conditions, m$steps)
  key <- .lcqc_sha256_raw(charToRaw(enc2utf8(as.character(jsonlite::serializeJSON(parts, digits = NA)))))
  list(settings = settings, run_method = m, key = key, replicate_stat = .lcqc_txt1(rep) %|na|% "mean")
}

#What decides whether a done item can be kept when a batch is run again: the raw file, the column, the run value,
#the blank, the serial and its place in its group
.lcqc_batch_item_key <- function(pl, i) {
  b <- pl$blank_seq[i]
  .lcqc_sha256_raw(serialize(list(pl$sha256[i], pl$len_mm[i], pl$id_mm[i], pl$dp_um[i], pl$bp[i],
                                  if (is.na(b)) NA_character_ else pl$sha256[match(b, pl$seq)], pl$serial[i],
                                  pl$column_uid[i], pl$group[i], pl$injection_no[i]),
                             connection = NULL, xdr = TRUE, version = 3))
}

#Strip an identification or specification result to its data (no attributes but names, row names and class)
.lcqc_batch_plain <- function(x) {
  if (is.data.frame(x)) attributes(x) <- attributes(x)[c("names", "row.names", "class")]
  x
}

#What a batch keeps of a run in memory (4.2, review of WP2: no step outputs, chromatogram, plots or raw bytes): the
#summary (with its down-sampled trace), the identification, the specification results and the flags.
.lcqc_batch_lean <- function(run, seq, analysis_uid, lcqc_file) {
  list(seq = seq, analysis_uid = analysis_uid, lcqc_file = lcqc_file,
       file = run$file[c("name", "sha256", "md5", "size")], metadata = run$metadata, summary = run$summary,
       ident = .lcqc_batch_plain(run$ident), unassigned = run$unassigned, spec = .lcqc_batch_plain(run$spec),
       auto_verdict = run$auto_verdict, flags = unique(run$flags), results_digest = run$results_digest,
       settings_sha256 = run$settings_sha256, match_sha256 = run$match_sha256, log = run$log, column = run$column,
       conditions = run$conditions,
       blank = if (is.list(run$blank)) run$blank[c("name", "sha256")] else NULL, steps = run$steps,
       seconds = run$seconds, started_at = run$started_at, lcqc_version = run$lcqc_version)
}

#The same from the item's analysis file (a resumed or loaded batch): nothing is processed again; the summary is read
#from the bundle and the specifications are evaluated again on it (as lcqc_process() did)
.lcqc_batch_lean_file <- function(path, seq, analysis_uid, meth) {
  a <- lcqc_analysis_file_read(path)
  ct <- a$content
  b <- ct$results_bundle
  summary <- lcqc_analysis_summary(b, list(lcqc_version = a$header$lcqc_version, r_version = a$header$r_version,
                                           format_version = 2L))
  m <- meth$run_method
  spec <- NULL
  verdict <- NA_character_
  if (!is.null(m$specs)) {
    ident <- if (is.data.frame(b$ident)) b$ident else data.frame(peak_id = integer(), peak_no = integer(), flag = character())
    rv <- list(bp_unit = m$conditions$bp_unit %||% "bar")
    bp <- .lcqc_num1(ct$per_run$run_values$bp)
    if (!is.na(bp)) rv$bp <- bp
    spec <- .lcqc_batch_plain(lcqc_spec_eval(summary, ident, m$specs, run_values = rv))
    verdict <- lcqc_spec_verdict(spec, m$specs)
  }
  raw <- ct$raw_files[[1]]
  blank <- Filter(function(f) identical(f$role, "blank"), ct$raw_files)
  log <- ct$run_log
  list(seq = seq, analysis_uid = analysis_uid, lcqc_file = basename(path),
       file = list(name = raw$name, sha256 = .lcqc_sha256_raw(raw$bytes), md5 = raw$md5, size = length(raw$bytes)),
       metadata = NULL, summary = summary, ident = .lcqc_batch_plain(b$ident), unassigned = b$unassigned, spec = spec,
       auto_verdict = verdict, flags = unique(as.character(unlist(b$run$flags))), results_digest = .lcqc_txt1(ct$results_digest),
       settings_sha256 = lcqc_settings_hash(ct$settings), match_sha256 = NA_character_, log = log,
       column = ct$per_run$column, conditions = ct$per_run$conditions,
       blank = if (length(blank)) list(name = blank[[1]]$name, sha256 = .lcqc_sha256_raw(blank[[1]]$bytes)) else NULL,
       steps = c("read", "baseline", "smooth", ct$steps), seconds = NA_real_, started_at = NA_character_,
       lcqc_version = .lcqc_txt1(a$header$lcqc_version))
}

#Whether a process is running (the lock of a working folder)
.lcqc_pid_alive <- function(pid) {
  pid <- suppressWarnings(as.integer(pid))
  if (length(pid) != 1L || is.na(pid)) return(FALSE)
  if (pid == Sys.getpid()) return(FALSE)
  if (!requireNamespace("ps", quietly = TRUE)) return(FALSE)
  isTRUE(tryCatch(pid %in% ps::ps_pids(), error = function(e) FALSE))
}

#The item rows of state.json (one per plan row)
.lcqc_batch_state_items <- function(pl, items) {
  lapply(seq_len(nrow(pl)), function(i) {
    it <- items[[as.character(pl$seq[i])]] %||% list()
    list(seq = pl$seq[i], file_name = pl$file_name[i], role = pl$role[i], serial = .lcqc_txt1(pl$serial[i]),
         state = it$state %||% "pending", key = it$key, analysis_uid = it$analysis_uid, lcqc_file = it$lcqc_file,
         auto_verdict = it$auto_verdict, flags = I(as.character(unlist(it$flags))), reason = it$reason,
         seconds = it$seconds)
  })
}

#' @title Run a batch
#'
#' @description Processes every test injection of a batch plan with the headless engine
#' (\code{\link{lcqc_process}}) and keeps each as an analysis file of format 2 in the batch's working folder, then
#' computes the replicate statistics and group evaluations (design/phase3_certificates_spec.md 4.2). The run can be
#' stopped between items (a \code{STOP} file in the working folder) and continued later: items already done are kept.
#'
#' @param plan The plan (\code{\link{lcqc_batch_plan}}): its test rows that are not refused or excluded are run.
#' @param method The method version run: \code{\link{lcqc_db_method_definition}()} (or a \code{list} with
#' \code{settings} and, as \code{\link{lcqc_process}} takes them, \code{peaks}, \code{specs}, \code{cert},
#' \code{conditions}, \code{steps}, \code{version_uid}; \code{replicate_stat}). Column dimensions come from each
#' serial's product (the plan), the flow from the version's conditions, the back pressure from the plan.
#' @param workdir The working folder of the batch (created when missing; by default the app uses
#' \code{<data folder>/batches/<batch uid>}).
#' @param run_values \code{NULL}, or run values that replace the plan's pasted ones, in the forms
#' \code{\link{lcqc_batch_plan}} takes.
#' @param progress \code{NULL}, or a function called before each test injection with \code{(done, total, seq,
#' file_name)}.
#'
#' @return An object of class \code{lcqc_batch} (a \code{list}): \code{uid} (the batch uid, made when it first ran),
#' \code{workdir}, \code{status} (\code{"done"} or \code{"stopped"}), \code{plan}, \code{method} (as given),
#' \code{items} (a \code{data.frame}, one row per file: \code{seq}, \code{file_name}, \code{role}, \code{state}
#' (\code{"done"}, \code{"error"}, \code{"excluded"}, \code{"blank"}, \code{"pending"}), \code{reason},
#' \code{serial}, \code{column_id}, \code{group}, \code{injection_no}, \code{analysis_uid} (made when the item ran),
#' \code{lcqc_file}, \code{raw_sha256}, \code{auto_verdict}, \code{results_digest}, \code{seconds} and \code{flags}:
#' the plan's and the run's), \code{runs} (per done item, by \code{seq}: the summary, identification, specification
#' results and flags; no step outputs or plots), \code{groups} (per replicate group: \code{\link{lcqc_replicate_eval}}
#' of its done members, statistics, automatic verdict, flags), \code{started_at}, \code{finished_at},
#' \code{seconds}.
#'
#' @details The working folder holds \code{plan.json}, \code{method.json}, \code{state.json} (per item: its state,
#' flags and verdict; the progress the app polls), \code{summary.json} and one \code{<seq>.lcqc} per test injection,
#' written as soon as it is done. Every JSON file is written to a temporary file and renamed. A file \code{STOP} in
#' the folder stops the run cleanly before the next item (status \code{"stopped"}); a \code{STOP} file older than the
#' last stop is removed when the batch is run again. A run again on the same folder keeps every item done before
#' whose file, column, run value, blank, serial and group are unchanged, and processes the others; a run with another
#' method version or settings is refused (class \code{lcqc_batch_resume}, code \code{"other_method"}), as is a run
#' while another process runs the folder (\code{"running"}; a lock left by a crash is recognised by its process and
#' start time, or broken with \code{\link{lcqc_batch_unlock}}), a working folder that holds anything but the files of
#' a batch, e.g. the folder of the raw files (\code{"workdir_foreign"}: the save removes the working folder's files),
#' and, once a save of the batch has started, a plan whose files, rows, roles or serials differ from the one saved
#' (\code{"save_started"}).
#'
#' An item whose processing stops (reading, baseline, smoothing, detection or integration failed, or the engine
#' refused the call) is \code{"error"} with the message; it is not saved.
#'
#' @seealso \code{\link{lcqc_batch_plan}}, \code{\link{lcqc_batch_load}}, \code{\link{lcqc_batch_summary}},
#' \code{\link{lcqc_job_start}}
#' @export
lcqc_batch_run <- function(plan, method, workdir, run_values = NULL, progress = NULL) {
  t0 <- proc.time()[["elapsed"]]
  if (!is.data.frame(plan) || is.null(attr(plan, "batch"))) stop("'plan' must be the result of lcqc_batch_plan().", call. = FALSE)
  if (!is.character(workdir) || length(workdir) != 1L || is.na(workdir)) stop("'workdir' must be a folder.", call. = FALSE)
  meth <- .lcqc_batch_method(method)
  if (!is.null(run_values)) {
    info <- attr(plan, "batch")
    info$run_values <- .lcqc_batch_run_values_in(run_values, length(.lcqc_batch_test_rows(plan)), info$bp_unit %||% "bar")
    if (identical(info$run_values$mode, "row")) {
      plan$bp_pasted <- NA_real_
      plan$bp_pasted[.lcqc_batch_test_rows(plan)] <- info$run_values$values
    }
    attr(plan, "batch") <- info
    plan <- .lcqc_batch_bp_refresh(plan)
    .lcqc_batch_rv_check(plan)
  }
  dir.create(workdir, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(workdir)) stop("The working folder could not be created: ", workdir, call. = FALSE)
  #(the working folder holds the batch's files only: the save removes them, never the raw files or anything else)
  wd_norm <- normalizePath(workdir, winslash = "/", mustWork = TRUE)
  src <- unique(normalizePath(dirname(plan$file), winslash = "/", mustWork = FALSE))
  foreign <- .lcqc_batch_foreign(workdir)
  if (length(foreign) || tolower(wd_norm) %in% tolower(src)) {
    .lcqc_batch_resume_refuse("workdir_foreign", paste0("The working folder must be empty or hold one batch only; it holds ",
                                                       if (length(foreign)) paste(utils::head(foreign, 5), collapse = ", ") else "the files of the batch",
                                                       ". Choose an empty folder."),
                              workdir = workdir, files = foreign)
  }
  #(one process per working folder)
  lock <- .lcqc_batch_path(workdir, "lock")
  if (file.exists(lock)) {
    lk <- .lcqc_lock_read(lock)
    if (.lcqc_lock_alive(lk$pid, lk$pid_created, lk$host)) {
      .lcqc_batch_resume_refuse("running", "This batch is being processed by another job.", pid = lk$pid, host = lk$host)
    }
  }
  me <- .lcqc_lock_me()
  writeLines(c(as.character(me$pid), format(me$pid_created, digits = 15), me$host), lock)
  on.exit(unlink(lock), add = TRUE)

  state <- .lcqc_batch_read_json(.lcqc_batch_path(workdir, "state"))
  if (!is.null(state) && !identical(state$method_key, meth$key)) {
    .lcqc_batch_resume_refuse("other_method", "The working folder holds a batch run with another method version or settings.")
  }
  #(once a save has started, the rows of the batch are fixed: a file added, removed or moved to another row, or a
  #row given another serial or role, would no longer match what is saved; review of WP3)
  if (file.exists(.lcqc_batch_path(workdir, "save"))) {
    old <- tryCatch(.lcqc_batch_read_json(.lcqc_batch_path(workdir, "plan"), serialize = TRUE), error = function(e) NULL)
    rk <- function(p) if (is.null(p)) NULL else paste(p$seq, p$sha256, p$role, p$state, p$serial, sep = "\r")
    if (!identical(rk(old), rk(plan))) {
      .lcqc_batch_resume_refuse("save_started", "The save of this batch has started: its files and rows cannot change. Finish or abandon the save, then plan a new batch.")
    }
  }
  #(a STOP file that made the last run stop, or that came after the last item of a run that ended, is done with; one
  #written since then is honoured)
  stop_file <- .lcqc_batch_path(workdir, "stop")
  if (file.exists(stop_file)) {
    mt <- as.numeric(file.mtime(stop_file))
    done_at <- if (identical(state$status, "stopped")) state$stopped_at else if (identical(state$status, "done")) state$finished_ts else NULL
    if (is.numeric(done_at) && mt <= done_at + 0.001) unlink(stop_file)
  }
  uid <- .lcqc_txt1(state$uid) %|na|% .lcqc_txt1(attr(plan, "batch")$uid) %|na|% .lcqc_uid()
  info <- attr(plan, "batch")
  info$uid <- uid
  attr(plan, "batch") <- info
  started <- .lcqc_txt1(state$started_at) %|na|% lcqc_now_utc()
  .lcqc_batch_write_json(plan, .lcqc_batch_path(workdir, "plan"), serialize = TRUE)
  .lcqc_batch_write_json(method, .lcqc_batch_path(workdir, "method"), serialize = TRUE)

  prev <- list()
  for (it in state$items %||% list()) prev[[as.character(it$seq)]] <- it
  items <- list()
  for (i in seq_len(nrow(plan))) {
    s <- as.character(plan$seq[i])
    items[[s]] <- if (plan$state[i] == "error") list(state = "error", reason = plan$reason[i]) else
      if (plan$state[i] == "excluded") list(state = "excluded", reason = plan$reason[i]) else
        if (plan$role[i] == "blank") list(state = "blank") else list(state = "pending")
  }
  write_state <- function(status, current = NULL, extra = list()) {
    st <- c(list(format = "lcqc-batch-state", version = 1L, uid = uid, status = status, method_key = meth$key,
                 version_uid = .lcqc_txt1(meth$run_method$version_uid), started_at = started, updated_at = lcqc_now_utc(),
                 pid = me$pid, pid_created = me$pid_created, host = me$host, n_total = length(todo),
                 n_done = sum(vapply(items, function(x) identical(x$state, "done"), logical(1))),
                 n_error = sum(vapply(items[as.character(plan$seq[todo])], function(x) identical(x$state, "error"), logical(1))),
                 current = current, items = .lcqc_batch_state_items(plan, items)), extra)
    .lcqc_batch_write_json(st, .lcqc_batch_path(workdir, "state"))
  }
  todo <- which(plan$role == "test" & plan$state == "ok")
  runs <- list()
  write_state("running")
  stopped <- FALSE
  done_n <- 0L
  for (i in todo) {
    s <- as.character(plan$seq[i])
    key <- .lcqc_batch_item_key(plan, i)
    p <- prev[[s]]
    lcqc_name <- paste0(plan$seq[i], ".lcqc")
    lcqc_path <- file.path(workdir, lcqc_name)
    if (!is.null(p) && identical(p$key, key) && identical(p$state, "done") && file.exists(lcqc_path)) {
      lean <- tryCatch(.lcqc_batch_lean_file(lcqc_path, plan$seq[i], p$analysis_uid, meth), error = function(e) NULL)
      if (!is.null(lean)) {
        runs[[s]] <- lean
        items[[s]] <- list(state = "done", key = key, analysis_uid = p$analysis_uid, lcqc_file = lcqc_name,
                           auto_verdict = lean$auto_verdict, flags = lean$flags, seconds = p$seconds)
        done_n <- done_n + 1L
        next
      }
    }
    #(an item that failed is processed again: the cause may have been passing, e.g. a file share not answering)
    #(stopped: the items still to process stay pending; the items done before are kept above)
    if (stopped || file.exists(stop_file)) {
      stopped <- TRUE
      next
    }
    if (is.function(progress)) progress(done_n, length(todo), plan$seq[i], plan$file_name[i])
    if (file.exists(stop_file)) {
      stopped <- TRUE
      next
    }
    write_state("running", current = plan$seq[i])
    b <- plan$blank_seq[i]
    blank <- if (is.na(b)) NULL else plan$file[match(b, plan$seq)]
    column <- Filter(function(v) !is.na(v), list(len_mm = plan$len_mm[i], id_mm = plan$id_mm[i], dp_um = plan$dp_um[i]))
    cond <- if (is.na(plan$bp[i])) list() else list(bp = plan$bp[i])
    run <- tryCatch(lcqc_process(plan$file[i], meth$settings, method = meth$run_method, column = column,
                                 conditions = cond, blank = blank),
                    error = function(e) e)
    if (inherits(run, "error") || is.null(run$bundle)) {
      msg <- if (inherits(run, "error")) conditionMessage(run) else {
        nt <- run$log$notes[grepl("^error: |\nerror: ", run$log$notes)]
        if (length(nt)) sub("^.*error: ", "", nt[length(nt)]) else "processing stopped"
      }
      items[[s]] <- list(state = "error", key = key, reason = msg,
                         flags = if (inherits(run, "error")) character() else unique(run$flags),
                         seconds = if (inherits(run, "error")) NA_real_ else run$seconds)
    } else {
      auid <- .lcqc_uid()
      reg <- Filter(Negate(is.null), list(db_uid = .lcqc_txt1(info$db_uid) %|na|% NULL, analysis_uid = auid,
                                          serial = .lcqc_txt1(plan$serial[i]) %|na|% NULL,
                                          part_number = .lcqc_txt1(plan$part_number[i]) %|na|% NULL,
                                          lot_number = .lcqc_txt1(plan$lot_number[i]) %|na|% NULL,
                                          method_version_uid = .lcqc_txt1(meth$run_method$version_uid) %|na|% NULL))
      tmp <- tempfile(pattern = paste0(".", lcqc_name, "_"), tmpdir = workdir)
      lcqc_run_write(run, tmp, registry = reg,
                     batch = list(uid = uid, seq = plan$seq[i], group = plan$group[i], injection_no = plan$injection_no[i],
                                  analysis_uid = auid))
      unlink(lcqc_path)
      if (!file.rename(tmp, lcqc_path)) {
        file.copy(tmp, lcqc_path, overwrite = TRUE)
        unlink(tmp)
      }
      runs[[s]] <- .lcqc_batch_lean(run, plan$seq[i], auid, lcqc_name)
      items[[s]] <- list(state = "done", key = key, analysis_uid = auid, lcqc_file = lcqc_name,
                         auto_verdict = run$auto_verdict, flags = unique(run$flags), seconds = run$seconds)
    }
    rm(run)
    done_n <- done_n + 1L
    write_state("running")
  }
  batch <- .lcqc_batch_assemble(uid, workdir, plan, method, meth, items, runs, if (stopped) "stopped" else "done",
                                started, proc.time()[["elapsed"]] - t0)
  .lcqc_batch_write_json(.lcqc_batch_summary_json(batch), .lcqc_batch_path(workdir, "summary"))
  write_state(batch$status, extra = if (stopped) list(stopped_at = as.numeric(Sys.time())) else
    list(finished_at = lcqc_now_utc(), finished_ts = as.numeric(Sys.time())))
  batch
}

#' @title Break the lock of a batch's working folder
#'
#' @description A batch being run holds a lock in its working folder (the file \code{RUNNING}: the process, its start
#' time and the computer). After a crash or a power cut the lock is left behind; it is recognised as stale when its
#' process is gone or is another program that got the same process id. A lock written on another computer (a working
#' folder on a shared drive) cannot be checked from this one: this function breaks it once it is known that nothing
#' runs the batch any more.
#'
#' @param workdir The working folder of the batch.
#'
#' @return \code{TRUE} (invisibly) when a lock was removed, \code{FALSE} when there was none.
#'
#' @details A lock held by a live process of this computer is not broken (class \code{lcqc_batch_resume}, code
#' \code{"running"}): stop that job first (\code{\link{lcqc_job_cancel}}). A batch whose state was \code{"running"}
#' becomes \code{"interrupted"}; run it again with \code{\link{lcqc_batch_run}} to continue.
#'
#' @seealso \code{\link{lcqc_batch_run}}, \code{\link{lcqc_batch_load}}
#' @export
lcqc_batch_unlock <- function(workdir) {
  lock <- .lcqc_batch_path(workdir, "lock")
  sp <- .lcqc_batch_path(workdir, "state")
  state <- tryCatch(.lcqc_batch_read_json(sp), error = function(e) NULL)
  if (!file.exists(lock) && !identical(state$status, "running")) return(invisible(FALSE))
  lk <- if (file.exists(lock)) .lcqc_lock_read(lock) else list(pid = state$pid, pid_created = state$pid_created, host = state$host)
  here <- is.na(.lcqc_txt1(lk$host)) || identical(toupper(.lcqc_txt1(lk$host)), .lcqc_host())
  if (here && .lcqc_lock_alive(lk$pid, lk$pid_created, NA)) {
    .lcqc_batch_resume_refuse("running", "This batch is being processed by another job.", pid = lk$pid)
  }
  unlink(lock)
  if (identical(state$status, "running")) {
    state$status <- "interrupted"
    state$updated_at <- lcqc_now_utc()
    .lcqc_batch_write_json(state, sp)
  }
  invisible(TRUE)
}

#The run values of a plan again after its pasted values changed (no database needed)
.lcqc_batch_bp_refresh <- function(pl) {
  info <- attr(pl, "batch")
  rv <- info$run_values
  test <- pl$role == "test" & pl$state == "ok"
  if (identical(rv$mode, "serial") && is.data.frame(rv$values)) {
    key <- ifelse(is.na(pl$serial), NA_character_, lcqc_key(pl$serial))
    j <- match(key, rv$values$key)
    pl$bp_pasted <- ifelse(test & !is.na(j), rv$values$value[j], NA_real_)
  } else if (!identical(rv$mode, "row")) {
    pl$bp_pasted <- NA_real_
  }
  pl$bp <- NA_real_
  pl$bp_source <- NA_character_
  for (i in which(test)) {
    if (!is.na(pl$bp_typed[i])) { pl$bp[i] <- pl$bp_typed[i]; pl$bp_source[i] <- "typed" }
    else if (!is.na(pl$bp_pasted[i])) { pl$bp[i] <- pl$bp_pasted[i]; pl$bp_source[i] <- "pasted" }
    else if (!is.na(pl$bp_hint[i])) { pl$bp[i] <- pl$bp_hint[i]; pl$bp_source[i] <- "file" }
  }
  pl
}

#The replicate groups of a batch: for each serial with two or more test injections, the statistics and the group
#evaluation of its done members (lcqc_replicate_eval(), stat = the version's replicate_stat)
.lcqc_batch_groups <- function(plan, items, runs, meth) {
  out <- list()
  m <- meth$run_method
  for (g in sort(unique(stats::na.omit(plan$group)))) {
    rows <- which(plan$group %in% g)
    if (length(rows) < 2L) next
    seqs <- plan$seq[rows]
    done <- seqs[vapply(as.character(seqs), function(s) identical(items[[s]]$state, "done"), logical(1))]
    lean <- runs[as.character(done)]
    flags <- unique(c(unlist(plan$flags[rows]), unlist(lapply(as.character(seqs), function(s) items[[s]]$flags))))
    grp <- list(group = g, serial = plan$serial[rows[1]], column_id = plan$column_id[rows[1]], seqs = seqs,
                analysis_uids = vapply(lean, function(x) x$analysis_uid, ""), n = length(rows), n_done = length(done),
                stats = NULL, spec = NULL, auto_verdict = NA_character_, flags = character())
    if (length(done) < length(rows)) flags <- c(flags, "replicates_n")
    ge <- .lcqc_batch_group_eval(lean, meth)
    grp[c("stats", "spec", "auto_verdict")] <- ge[c("stats", "spec", "auto_verdict")]
    flags <- c(flags, ge$flags)
    codes <- .lcqc_flag_codes()
    flags <- unique(flags)
    grp$flags <- flags[order(match(sub(":.*$", "", flags), codes))]
    out[[as.character(g)]] <- grp
  }
  out
}

#The statistics and group evaluation of the kept runs of a replicate group (two or more; else nothing):
#list(stats, spec, auto_verdict, flags). Also the save's, for a group that lost a member excluded in the review.
.lcqc_batch_group_eval <- function(lean, meth) {
  out <- list(stats = NULL, spec = NULL, auto_verdict = NA_character_, flags = character())
  m <- meth$run_method
  if (length(lean) < 2L || is.null(m$peaks)) return(out)
  idents <- lapply(lean, function(x) x$ident)
  summaries <- lapply(lean, function(x) x$summary)
  if (!all(vapply(idents, is.data.frame, logical(1)))) return(out)
  if (!is.null(m$specs)) {
    rv <- lapply(seq_along(lean), function(k) {
      r <- list(bp_unit = m$conditions$bp_unit %||% "bar")
      bp <- .lcqc_num1(lean[[k]]$conditions$bp)
      if (!is.na(bp)) r$bp <- bp
      r
    })
    ev <- lcqc_replicate_eval(summaries, idents, m$specs, stat = meth$replicate_stat, run_values = rv)
    out$stats <- attr(ev, "stats")
    out$spec <- .lcqc_batch_plain(ev)
    out$auto_verdict <- lcqc_spec_verdict(ev, m$specs)
    out$flags <- as.character(attr(ev, "flags"))
  } else {
    out$stats <- lcqc_replicate_stats(summaries, idents)
  }
  out
}

#The batch object from the plan, the item states and the kept runs
.lcqc_batch_assemble <- function(uid, workdir, plan, method, meth, items, runs, status, started, seconds) {
  n <- nrow(plan)
  it <- function(i, k, na) { v <- items[[as.character(plan$seq[i])]][[k]]; if (is.null(v) || !length(v)) na else v }
  codes <- .lcqc_flag_codes()
  fl <- lapply(seq_len(n), function(i) {
    f <- unique(c(plan$flags[[i]], as.character(unlist(items[[as.character(plan$seq[i])]]$flags))))
    f[order(match(sub(":.*$", "", f), codes))]
  })
  df <- data.frame(seq = plan$seq, file_name = plan$file_name, role = plan$role,
                   state = vapply(seq_len(n), it, "", k = "state", na = "pending"),
                   reason = vapply(seq_len(n), function(i) .lcqc_txt1(it(i, "reason", NA_character_)), ""),
                   serial = plan$serial, column_id = plan$column_id, group = plan$group, injection_no = plan$injection_no,
                   analysis_uid = vapply(seq_len(n), function(i) .lcqc_txt1(it(i, "analysis_uid", NA_character_)), ""),
                   lcqc_file = vapply(seq_len(n), function(i) .lcqc_txt1(it(i, "lcqc_file", NA_character_)), ""),
                   raw_sha256 = plan$sha256,
                   auto_verdict = vapply(seq_len(n), function(i) .lcqc_txt1(it(i, "auto_verdict", NA_character_)), ""),
                   results_digest = vapply(seq_len(n), function(i) {
                     r <- runs[[as.character(plan$seq[i])]]
                     if (is.null(r)) NA_character_ else .lcqc_txt1(r$results_digest)
                   }, ""),
                   seconds = vapply(seq_len(n), function(i) .lcqc_num1(it(i, "seconds", NA_real_)), 0),
                   stringsAsFactors = FALSE)
  df$flags <- I(fl)
  out <- list(uid = uid, workdir = normalizePath(workdir, winslash = "/", mustWork = FALSE), status = status,
              plan = plan, method = method, items = df, runs = runs,
              groups = .lcqc_batch_groups(plan, items, runs, meth), started_at = started, finished_at = lcqc_now_utc(),
              seconds = seconds, lcqc_version = .lcqc_version())
  class(out) <- "lcqc_batch"
  out
}

#The review data of a batch as summary.json holds it (and the archive keeps it, kind 'batch'): the items, the
#specification results per item and per group, the groups' statistics
.lcqc_batch_summary_json <- function(batch) {
  it <- batch$items
  items <- lapply(seq_len(nrow(it)), function(i) {
    r <- batch$runs[[as.character(it$seq[i])]]
    list(seq = it$seq[i], file_name = it$file_name[i], role = it$role[i], state = it$state[i], reason = it$reason[i],
         serial = it$serial[i], group = it$group[i], injection_no = it$injection_no[i], analysis_uid = it$analysis_uid[i],
         raw_sha256 = it$raw_sha256[i], auto_verdict = it$auto_verdict[i], results_digest = it$results_digest[i],
         flags = I(as.character(it$flags[[i]])),
         spec = if (!is.null(r$spec)) r$spec[, c("spec_id", "value", "value_printed", "pass", "problem")] else NULL)
  })
  groups <- lapply(batch$groups, function(g) {
    list(group = g$group, serial = g$serial, seqs = I(g$seqs), n = g$n, n_done = g$n_done,
         analysis_uids = I(unname(g$analysis_uids)), auto_verdict = g$auto_verdict, flags = I(g$flags),
         spec = if (!is.null(g$spec)) g$spec[, c("spec_id", "value", "value_printed", "pass", "problem")] else NULL,
         stats = g$stats)
  })
  list(format = "lcqc-batch-summary", version = 1L, uid = batch$uid, status = batch$status,
       version_uid = .lcqc_txt1(.lcqc_run_method(batch$method)$version_uid), started_at = batch$started_at,
       finished_at = batch$finished_at, lcqc_version = batch$lcqc_version, items = items, groups = unname(groups))
}

#' @title Load a batch from its working folder
#'
#' @description Reads a batch that was run (or stopped, or interrupted) from its working folder, without processing
#' anything: to review it, to continue it with \code{\link{lcqc_batch_run}}, or to save it.
#'
#' @param workdir The working folder of the batch.
#'
#' @return An \code{lcqc_batch} as \code{\link{lcqc_batch_run}} returns it; \code{status} is the one of
#' \code{state.json}: \code{"done"}, \code{"stopped"}, \code{"running"} (another process is running it) or
#' \code{"interrupted"} (the process running it ended without finishing, e.g. the app was closed).
#'
#' @details Each done item is read from its analysis file (the summary from its results bundle, the specifications
#' evaluated on it again); an item whose file is missing or unreadable is \code{"pending"} again. A folder without a
#' batch is refused (class \code{lcqc_batch_resume}, code \code{"no_batch"}).
#'
#' @seealso \code{\link{lcqc_batch_run}}, \code{\link{lcqc_batch_summary}}
#' @export
lcqc_batch_load <- function(workdir) {
  t0 <- proc.time()[["elapsed"]]
  plan <- tryCatch(.lcqc_batch_read_json(.lcqc_batch_path(workdir, "plan"), serialize = TRUE), error = function(e) NULL)
  method <- tryCatch(.lcqc_batch_read_json(.lcqc_batch_path(workdir, "method"), serialize = TRUE), error = function(e) NULL)
  state <- tryCatch(.lcqc_batch_read_json(.lcqc_batch_path(workdir, "state")), error = function(e) NULL)
  if (is.null(plan) || is.null(method) || is.null(state)) {
    .lcqc_batch_resume_refuse("no_batch", "The folder holds no batch.", workdir = workdir)
  }
  meth <- .lcqc_batch_method(method)
  items <- list()
  runs <- list()
  for (x in state$items) {
    s <- as.character(x$seq)
    it <- list(state = x$state, key = x$key, analysis_uid = x$analysis_uid, lcqc_file = x$lcqc_file,
               auto_verdict = x$auto_verdict, flags = as.character(unlist(x$flags)), reason = x$reason, seconds = x$seconds)
    if (identical(x$state, "done")) {
      p <- file.path(workdir, x$lcqc_file %||% paste0(s, ".lcqc"))
      lean <- if (file.exists(p)) tryCatch(.lcqc_batch_lean_file(p, x$seq, x$analysis_uid, meth), error = function(e) NULL)
      if (is.null(lean)) {
        it <- list(state = "pending")
      } else {
        lean$seconds <- .lcqc_num1(x$seconds)
        runs[[s]] <- lean
      }
    }
    items[[s]] <- it
  }
  status <- state$status %||% "interrupted"
  if (identical(status, "running") && !.lcqc_lock_alive(state$pid, state$pid_created, state$host)) status <- "interrupted"
  out <- .lcqc_batch_assemble(.lcqc_txt1(state$uid), workdir, plan, method, meth, items, runs, status,
                              .lcqc_txt1(state$started_at), proc.time()[["elapsed"]] - t0)
  out$finished_at <- .lcqc_txt1(state$finished_at %||% state$updated_at)
  out
}

#' @export
#' @noRd
print.lcqc_batch <- function(x, ...) {
  it <- x$items
  cat("<lcqc_batch> ", x$uid, " (", x$status, "): ", sum(it$role == "test"), " test files, ",
      sum(it$state == "done"), " done, ", sum(it$state == "error"), " errors, ", length(x$groups), " replicate groups\n",
      sep = "")
  v <- table(it$auto_verdict[it$state == "done"])
  if (length(v)) cat("  verdicts: ", paste(names(v), v, sep = " ", collapse = ", "), "\n", sep = "")
  invisible(x)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Review (4.3)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#' @title Review table of a batch
#'
#' @description One row per column tested in a batch (a replicate group or a single injection): serial, product, lot,
#' injections, earlier tests and their result, each release specification as its value and pass or fail (the mean of
#' a group, with the %RSD specifications), the automatic verdict and the flags (design/phase3_certificates_spec.md
#' 4.3).
#'
#' @param batch An \code{lcqc_batch} (\code{\link{lcqc_batch_run}}, \code{\link{lcqc_batch_load}}).
#' @param lang The language of the column headings: \code{"en"}, \code{"ru"} or \code{"tr"}.
#'
#' @return A \code{data.frame}: \code{serial}, \code{column_id}, \code{part_number}, \code{lot_number},
#' \code{group} (\code{NA} for a single injection), \code{rows} (the batch rows, e.g. \code{"3, 4, 5"}),
#' \code{injections}, \code{prior_tests} (valid tests of the column before this batch), \code{prior_verdict} (the
#' verdict of its deciding analysis), then per release specification \code{spec_<spec_id>} (the value as printed)
#' and \code{spec_<spec_id>_pass} (\code{"pass"}, \code{"fail"} or \code{NA}: not evaluated), then
#' \code{auto_verdict} (\code{NA} for an item that failed), \code{state} (\code{"done"}, \code{"partial"}: a group
#' with members not done, \code{"error"}, \code{"pending"}), \code{flags} (codes joined by \code{"; "}) and
#' \code{blocking} (a blocking flag is raised: a certificate needs its acknowledgement). Attribute \code{labels}: the
#' heading of each column in \code{lang} (a specification: its metric, peaks and limit, e.g. "N (USP) naphthalene
#' \eqn{\ge} 12 000").
#'
#' @seealso \code{\link{lcqc_batch_run}}, \code{\link{lcqc_flags}}, \code{\link{lcqc_labels}}
#' @export
lcqc_batch_summary <- function(batch, lang = "en") {
  if (!inherits(batch, "lcqc_batch")) stop("'batch' must be the result of lcqc_batch_run() or lcqc_batch_load().", call. = FALSE)
  lab <- lcqc_labels(lang, c("batch_summary", "metric"))
  pl <- batch$plan
  it <- batch$items
  m <- .lcqc_run_method(batch$method)
  specs <- m$specs
  rel <- if (is.null(specs)) specs else specs[is.na(specs$severity) | specs$severity == "release", , drop = FALSE]
  fl <- lcqc_flags()
  blocking_codes <- fl$flag[fl$blocking]
  #(test injections that were run or are to be run: not excluded, not refused by the plan)
  rows <- which(it$role == "test" & it$state != "excluded" & pl$state[match(it$seq, pl$seq)] != "error")
  #one entry per column: a group, or a single row
  units <- list()
  seen_groups <- integer()
  for (i in rows) {
    g <- it$group[i]
    grp <- if (!is.na(g)) batch$groups[[as.character(g)]] else NULL
    if (!is.null(grp)) {
      if (g %in% seen_groups) next
      seen_groups <- c(seen_groups, g)
      members <- which(it$group %in% g)
      units[[length(units) + 1L]] <- list(rows = members, grp = grp)
    } else {
      units[[length(units) + 1L]] <- list(rows = i, grp = NULL)
    }
  }
  n <- length(units)
  out <- data.frame(serial = character(n), column_id = numeric(n), part_number = character(n), lot_number = character(n),
                    group = integer(n), rows = character(n), injections = integer(n), prior_tests = integer(n),
                    prior_verdict = character(n), stringsAsFactors = FALSE)
  spec_cols <- if (!is.null(rel) && nrow(rel)) paste0("spec_", rel$spec_id) else character()
  for (k in spec_cols) {
    out[[k]] <- rep(NA_character_, n)
    out[[paste0(k, "_pass")]] <- rep(NA_character_, n)
  }
  out$auto_verdict <- NA_character_
  out$state <- NA_character_
  out$flags <- NA_character_
  out$blocking <- FALSE
  pass_code <- function(p) ifelse(is.na(p), NA_character_, ifelse(p == 1L, "pass", "fail"))
  for (u in seq_len(n)) {
    r <- units[[u]]$rows
    i <- r[1]
    j <- match(it$seq[i], pl$seq)
    out$serial[u] <- pl$serial[j]
    out$column_id[u] <- pl$column_id[j]
    out$part_number[u] <- pl$part_number[j]
    out$lot_number[u] <- pl$lot_number[j]
    out$group[u] <- if (is.null(units[[u]]$grp)) NA_integer_ else as.integer(it$group[i])
    out$rows[u] <- paste(it$seq[r], collapse = ", ")
    out$injections[u] <- length(r)
    out$prior_tests[u] <- pl$prior_tests[j]
    out$prior_verdict[u] <- pl$prior_verdict[j]
    grp <- units[[u]]$grp
    f <- unique(unlist(lapply(r, function(k) as.character(it$flags[[k]]))))
    if (!is.null(grp)) f <- unique(c(f, grp$flags))
    st <- it$state[r]
    out$state[u] <- if (all(st == "done")) "done" else if (length(r) > 1L && any(st == "done")) "partial" else
      if (any(st == "error")) "error" else "pending"
    res <- if (!is.null(grp)) grp$spec else if (it$state[i] == "done") batch$runs[[as.character(it$seq[i])]]$spec else NULL
    out$auto_verdict[u] <- if (!is.null(grp)) grp$auto_verdict else if (it$state[i] == "done") it$auto_verdict[i] else NA_character_
    if (is.data.frame(res) && length(spec_cols)) {
      for (k in seq_len(nrow(rel))) {
        h <- match(rel$spec_id[k], res$spec_id)
        if (is.na(h)) next
        out[[spec_cols[k]]][u] <- res$value_printed[h]
        out[[paste0(spec_cols[k], "_pass")]][u] <- pass_code(res$pass[h])
      }
    }
    codes <- .lcqc_flag_codes()
    f <- f[order(match(sub(":.*$", "", f), codes))]
    out$flags[u] <- if (length(f)) paste(f, collapse = "; ") else NA_character_
    out$blocking[u] <- any(sub(":.*$", "", f) %in% blocking_codes)
  }
  #headings
  bl <- lab$batch_summary
  heads <- c(serial = bl[["serial"]], column_id = "column_id", part_number = bl[["part_number"]],
             lot_number = bl[["lot_number"]], group = bl[["group"]], rows = bl[["rows"]], injections = bl[["injections"]],
             prior_tests = bl[["prior_tests"]], prior_verdict = bl[["prior_verdict"]])
  if (length(spec_cols)) {
    pk <- m$peaks
    pname <- function(id) {
      if (is.na(id)) return(NA_character_)
      if (!is.null(pk)) pk$name[match(id, pk$peak_id)] else NA_character_
    }
    for (k in seq_len(nrow(rel))) {
      s <- rel[k, , drop = FALSE]
      ml <- lab$metric[s$metric]
      if (is.na(ml)) ml <- s$metric
      peaks <- c(pname(s$peak_id), if ("peak2_id" %in% names(s)) pname(s$peak2_id))
      peaks <- peaks[!is.na(peaks)]
      lim <- lcqc_spec_format(s, lang = lang)
      h <- paste(c(ml, if (length(peaks)) paste(peaks, collapse = "/"), if (!is.na(lim)) lim), collapse = " ")
      heads[[spec_cols[k]]] <- h
      heads[[paste0(spec_cols[k], "_pass")]] <- paste0(h, ": ", bl[["result"]])
    }
  }
  heads <- c(heads, auto_verdict = bl[["auto_verdict"]], state = bl[["state"]], flags = bl[["flags"]],
             blocking = bl[["blocking"]])
  attr(out, "labels") <- heads[names(out)]
  out
}
