#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#BATCHES IN THE DATABASE (design/phase3_certificates_spec.md 4.4, 4.5, 7.1; WP3): a batch run by R/batch.R is saved
#column by column. Archive copies are made outside the transactions; each column (a replicate group or a single
#injection) is one short write transaction with its analyses (the internals of lcqc_db_record()), its replicate group
#and the group's evaluation, its batch items and events; a final step writes the items that were not saved (excluded,
#refused, failed, blank), the counts, the archived summary and the batch report, and marks the batch saved. A save
#stopped between two columns (a STOP file, a crash, a killed worker) is resumed by saving the same batch again: the
#columns already written are found by their batch items and skipped, so nothing is written twice. Then the queries
#(lcqc_db_batches(), lcqc_db_batch()) and abandoning a batch left in 'saving'.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#The number shown for a batch: B-000012.
.lcqc_b_number <- function(id) ifelse(is.na(id), NA_character_, sprintf("B-%06d", as.integer(id)))

#A batch given by id, uid or its number "B-000012" (inside a transaction).
.lcqc_batch_ref <- function(con, x) {
  if (is.character(x) && length(x) == 1L && grepl("^B-[0-9]+$", trimws(x))) x <- as.numeric(sub("^B-", "", trimws(x)))
  .lcqc_ref_id(con, x, "batch_run", "batch_id", entity = "batch")
}

#Refuse a batch save (class lcqc_batch_save, with $code; the words of the codes are lcqc_labels(lang, "batch_save"))
.lcqc_batch_save_refuse <- function(code, message, ...) .lcqc_abort("lcqc_batch_save", message, code = code, ...)

#The rows of a plan a per-row input names. by = "seq": a row number; "serial": a serial number (every row of that
#serial); "auto" (the names of acks and retest_reasons): a number (not text) is a row, a text is a serial number when a
#row has that serial, else a row number when it is all digits (serial numbers made of digits are common: a serial
#always wins over a row number; review of WP3). list(rows, by = "seq" | "serial").
.lcqc_batch_rows_of <- function(pl, key, by = c("auto", "seq", "serial")) {
  by <- match.arg(by)
  if (by == "auto" && is.numeric(key)) by <- "seq"
  seq_rows <- function(k) which(pl$seq == suppressWarnings(as.numeric(k)))
  if (by == "seq") return(list(rows = seq_rows(key), by = "seq"))
  k <- lcqc_key(trimws(as.character(key)[1]))
  ser <- which(!is.na(pl$serial) & lcqc_key(ifelse(is.na(pl$serial), "", pl$serial)) == k)
  if (by == "serial" || length(ser)) return(list(rows = ser, by = "serial"))
  if (grepl("^[0-9]+$", trimws(as.character(key)[1]))) return(list(rows = seq_rows(key), by = "seq"))
  list(rows = integer(), by = "serial")
}

#A per-row input (acks, retest reasons) as a list by row index of the plan: names are serials or seqs
#(.lcqc_batch_rows_of(), "auto"); a value given for a serial applies to each of its rows, one given for a row wins. An
#unnamed single value applies to every row.
.lcqc_batch_by_row <- function(x, pl, what) {
  out <- vector("list", nrow(pl))
  if (is.null(x) || !length(x)) return(out)
  x <- as.list(x)
  nm <- names(x)
  if (is.null(nm)) {
    if (length(x) == 1L) return(rep(list(x[[1]]), nrow(pl)))
    stop("'", what, "' must be named by row (seq) or serial number.", call. = FALSE)
  }
  hit <- lapply(nm, function(k) .lcqc_batch_rows_of(pl, k))
  is_seq <- vapply(hit, function(h) identical(h$by, "seq"), logical(1))
  for (k in c(which(!is_seq), which(is_seq))) {
    rows <- hit[[k]]$rows
    if (!length(rows)) {
      .lcqc_batch_save_refuse("decision_row", paste0("'", what, "' names no row of the batch: ", nm[k], "."), key = nm[k])
    }
    for (r in rows) out[[r]] <- if (is.list(out[[r]]) && is.list(x[[k]])) utils::modifyList(out[[r]], x[[k]]) else x[[k]]
  }
  out
}

#The review decisions (4.3, 4.4): a list of decisions (each a list with 'seq' or 'serial' and one of verdict = "fail"
#(an override, reason), exclude = TRUE (reason), specs = a one-off specification set (reason)), or a data.frame
#(seq or serial, verdict, exclude, reason). Returns list(exclude = list by row (reason), verdict = list by row,
#specs = list by row, reason = list by row (of the verdict or the specs)).
.lcqc_batch_decisions_in <- function(decisions, pl) {
  n <- nrow(pl)
  out <- list(exclude = vector("list", n), verdict = vector("list", n), specs = vector("list", n),
              verdict_reason = vector("list", n), spec_reason = vector("list", n))
  if (is.null(decisions) || !length(decisions)) return(out)
  if (is.data.frame(decisions)) {
    decisions <- lapply(seq_len(nrow(decisions)), function(i) {
      d <- as.list(decisions[i, , drop = FALSE])
      d[!vapply(d, function(v) length(v) == 1L && is.na(v), logical(1))]
    })
  }
  if (!is.list(decisions)) stop("'decisions' must be a list of decisions or a data.frame.", call. = FALSE)
  if (!is.null(decisions$seq) || !is.null(decisions$serial)) decisions <- list(decisions)
  for (d in decisions) {
    key <- d$seq %||% d$serial
    if (is.null(key) || length(key) != 1L) stop("Each decision names one 'seq' or 'serial'.", call. = FALSE)
    #('seq' is a row, 'serial' a serial number, even one made of digits)
    rows <- .lcqc_batch_rows_of(pl, key, if (!is.null(d$seq)) "seq" else "serial")$rows
    if (!length(rows)) .lcqc_batch_save_refuse("decision_row", paste0("The decision names no row of the batch: ", key, "."), key = key)
    rsn <- .lcqc_db_reason(d$reason)
    if (isTRUE(d$exclude)) for (r in rows) out$exclude[[r]] <- rsn %||% NA_character_
    if (!is.null(d$verdict) && !is.na(d$verdict)) {
      for (r in rows) { out$verdict[[r]] <- as.character(d$verdict); out$verdict_reason[[r]] <- rsn %||% NA_character_ }
    }
    if (!is.null(d$specs)) {
      if (identical(d$spec_save, "version")) {
        .lcqc_batch_save_refuse("spec_version", "A batch keeps a specification changed in the review as a one-off specification; save a new method version from the method editor or the column card.")
      }
      for (r in rows) { out$specs[[r]] <- d$specs; out$spec_reason[[r]] <- rsn %||% NA_character_ }
    }
  }
  out
}

#The first non-empty of the vial / injection / sequence positions of a plan row, as text
.lcqc_batch_position <- function(pl, i) {
  for (k in c("sequence_no", "file_injection_no", "vial")) {
    v <- pl[[k]][i]
    if (!is.null(v) && !is.na(v) && nzchar(as.character(v))) return(as.character(v))
  }
  NA_character_
}

#A JSON object of acknowledgements (flag -> reason), NA when none
.lcqc_batch_acks_json <- function(acks) if (length(acks)) .lcqc_canonical_json(acks) else NA_character_

#The flags of a row as the save records them: the plan's and the run's (lcqc_batch_run()), instrument_mismatch for
#the instrument actually chosen, duplicate dropped for a row processed by hand (that analysis is the row's own).
.lcqc_batch_row_flags <- function(flags, mismatch, hand) {
  f <- setdiff(as.character(unlist(flags)), "instrument_mismatch")
  if (isTRUE(mismatch)) f <- c(f, "instrument_mismatch")
  if (!is.na(hand)) f <- setdiff(f, "duplicate")
  codes <- .lcqc_flag_codes()
  f <- unique(f)
  f[order(match(sub(":.*$", "", f), codes))]
}

#Write save progress into the working folder (save.json, write-then-rename, as state.json; the app's badge)
.lcqc_batch_save_state <- function(workdir, x) {
  if (is.null(workdir) || is.na(workdir) || !dir.exists(workdir)) return(invisible(NULL))
  tryCatch(.lcqc_batch_write_json(c(list(format = "lcqc-batch-save", version = 1L, updated_at = lcqc_now_utc(),
                                         pid = Sys.getpid()), x), file.path(workdir, "save.json")),
           error = function(e) NULL)
  invisible(NULL)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#The checks before anything is written
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#The analysis that processed a batch row by hand (4.3, F26), or NA: the row's raw file (sha) saved as a valid analysis
#of its column (col) after the batch started, outside any batch, and not used as such by another batch than bid_now
#(-1 when the batch is not in the database yet; review of WP3: two batches could claim it).
.lcqc_batch_hand_con <- function(con, sha, col, started_at, bid_now) {
  if (is.na(.lcqc_txt1(sha)) || is.na(.lcqc_num1(col))) return(NA_real_)
  h <- DBI::dbGetQuery(con, "SELECT a.analysis_id FROM analysis_raw_file r JOIN analysis a ON a.analysis_id = r.analysis_id
                              WHERE r.sha256 = ? AND r.role = 'chromatogram' AND a.invalidated_at IS NULL
                                AND a.column_id = ? AND a.batch_id IS NULL AND a.created_at >= ?
                                AND NOT EXISTS (SELECT 1 FROM batch_item bi WHERE bi.analysis_id = a.analysis_id
                                                   AND bi.batch_id <> ?)
                              ORDER BY a.analysis_id DESC LIMIT 1",
                       params = list(.lcqc_txt1(sha), .lcqc_num1(col), .lcqc_txt1(started_at) %|na|% "", as.numeric(bid_now)))
  if (nrow(h)) as.numeric(h$analysis_id[1]) else NA_real_
}

#Everything the save needs from the database, read in one read transaction, and every problem that would refuse a
#column (collected, so that the review shows them all at once). Returns list(version, batch_run (or NULL), written
#(seqs already saved), instrument_id, test_mix_id, units (per column: rows, hand analyses, prior analysis, retest
#reason, flags), problems).
.lcqc_batch_save_check <- function(db, batch, pl, it, units, dec, acks_row, rr_row, instrument, test_mix, reasons) {
  codes <- lcqc_db_codes()
  lcqc_db_read(db, function(con) {
    probs <- list()
    prob <- function(code, message, seq = NA_integer_, serial = NA_character_) {
      probs[[length(probs) + 1L]] <<- data.frame(seq = as.integer(seq), serial = as.character(serial), code = code,
                                                 message = message, stringsAsFactors = FALSE)
    }
    #the method version run (a draft run, "Try on files", is never saved)
    m <- .lcqc_run_method(batch$method)
    v <- if (is.na(m$version_uid)) data.frame() else
      DBI::dbGetQuery(con, "SELECT v.version_id, v.uid, v.status, v.settings_sha256, v.version_no, m.name AS method_name
                              FROM method_version v JOIN test_method m ON m.method_id = v.method_id WHERE v.uid = ?",
                      params = list(m$version_uid))
    if (!nrow(v)) {
      .lcqc_batch_save_refuse("no_version", "The batch was not run with a method version of this database.")
    }
    if (identical(v$status, "draft")) {
      .lcqc_batch_save_refuse("version_draft", "The method version is a draft: a trial run is not saved.",
                              version_id = v$version_id)
    }
    br <- DBI::dbGetQuery(con, "SELECT * FROM batch_run WHERE uid = ?", params = list(batch$uid))
    written <- integer()
    stored <- NULL
    if (nrow(br)) {
      if (br$status == "saved") {
        .lcqc_batch_save_refuse("already_saved", paste0("The batch is already saved as ", .lcqc_b_number(br$batch_id), "."),
                                batch_id = br$batch_id, number = .lcqc_b_number(br$batch_id))
      }
      if (br$status == "abandoned") {
        .lcqc_batch_save_refuse("abandoned", paste0("The batch ", .lcqc_b_number(br$batch_id), " was abandoned."),
                                batch_id = br$batch_id, number = .lcqc_b_number(br$batch_id))
      }
      stored <- DBI::dbGetQuery(con, "SELECT bi.seq, bi.raw_sha256, bi.state, bi.acks, bi.analysis_id, bi.group_id,
                                             a.verdict AS a_verdict, g.verdict AS g_verdict, ea.spec_json AS a_spec,
                                             eg.spec_json AS g_spec
                                        FROM batch_item bi LEFT JOIN analysis a ON a.analysis_id = bi.analysis_id
                                        LEFT JOIN replicate_group g ON g.group_id = bi.group_id
                                        LEFT JOIN evaluation ea ON ea.eval_id = a.eval_id
                                        LEFT JOIN evaluation eg ON eg.eval_id = g.eval_id
                                       WHERE bi.batch_id = ?", params = list(br$batch_id))
      written <- as.integer(stored$seq)
    } else {
      br <- NULL
    }
    #a save resumed: the rows written by the earlier save must be the same files (matched by row and raw SHA-256), and
    #the review's decisions and acknowledgements cannot change for them any more (review of WP3: they were dropped
    #without notice)
    if (!is.null(stored) && nrow(stored)) {
      for (k in seq_len(nrow(stored))) {
        i <- match(stored$seq[k], pl$seq)
        if (is.na(i) || !identical(.lcqc_txt1(pl$sha256[i]), .lcqc_txt1(stored$raw_sha256[k]))) {
          prob("plan_changed", paste0("Row ", stored$seq[k], " was saved by the earlier save with another file: the plan of the batch changed after its save started."),
               stored$seq[k])
          next
        }
        if (stored$state[k] != "saved") next
        s1 <- pl$serial[i]
        already <- function(what) {
          prob("already_written", paste0("Row ", pl$seq[i], " is already saved (", .lcqc_a_number(stored$analysis_id[k]), "): ",
                                         what, " cannot change now; change it on the saved analysis."), pl$seq[i], s1)
        }
        if (!is.null(dec$exclude[[i]])) already("its exclusion")
        vd <- dec$verdict[[i]]
        if (!is.null(vd)) {
          sv <- if (!is.na(stored$group_id[k])) stored$g_verdict[k] else stored$a_verdict[k]
          if (!.lcqc_same(vd, sv)) already("its verdict")
        }
        if (!is.null(dec$specs[[i]])) {
          sj <- if (!is.na(stored$group_id[k])) stored$g_spec[k] else stored$a_spec[k]
          if (is.na(sj)) already("its specification")
        }
        ak <- tryCatch(.lcqc_acks_in(acks_row[[i]]), error = function(e) list())
        if (length(ak)) {
          old <- .lcqc_json_read(stored$acks[k], simplify = FALSE) %||% list()
          new <- names(ak)[vapply(names(ak), function(f) !identical(.lcqc_txt1(old[[f]]), .lcqc_txt1(ak[[f]])), logical(1))]
          if (length(new)) already(paste0("the acknowledgement of ", paste(new, collapse = ", ")))
        }
      }
    }
    #instrument (NULL: the one the plan was made with; NA: none) and test mix
    info <- attr(pl, "batch")
    ins <- if (is.null(instrument)) .lcqc_num1(info$instrument_id) else
      if (length(instrument) == 1L && is.na(instrument)) NA_real_ else
        .lcqc_ref_id(con, instrument, "instrument", "instrument_id", namecol = "name", entity = "instrument")
    tm <- .lcqc_ref_id(con, test_mix, "test_mix", "test_mix_id", entity = "test mix")
    if (!is.na(tm)) {
      exp <- DBI::dbGetQuery(con, "SELECT expires_on FROM test_mix WHERE test_mix_id = ?", params = list(tm))$expires_on
      if (!is.na(exp) && exp < format(Sys.Date(), "%Y-%m-%d") && .lcqc_blank(reasons$test_mix_expired)) {
        prob("test_mix_expired", paste0("The test mix expired on ", exp, ": a reason is needed (reasons$test_mix_expired)."))
      }
    }
    fl <- lcqc_flags()
    #(a version without specifications gives no evaluation: acknowledgements are then kept in the batch items only)
    has_specs <- DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM method_spec WHERE version_id = ?",
                                 params = list(v$version_id))$n > 0
    for (u in seq_along(units)) {
      x <- units[[u]]
      units[[u]]$has_specs <- has_specs
      if (all(pl$seq[x$rows] %in% written)) { units[[u]]$written <- TRUE; next }
      units[[u]]$written <- FALSE
      s1 <- pl$serial[x$rows[1]]
      if (any(pl$seq[x$rows] %in% written)) {
        prob("plan_changed", paste0(s1, ": some of its rows were saved by the earlier save, others not: the plan of the batch changed after its save started."),
             pl$seq[x$rows[1]], s1)
        next
      }
      #(a back pressure is a positive number; a refusal here, not halfway through the save)
      bad_bp <- x$rows[!is.na(pl$bp[x$rows]) & pl$bp[x$rows] <= 0]
      for (i in bad_bp) prob("run_value", paste0("Row ", pl$seq[i], ": '", pl$bp[i], "' is not a back pressure."), pl$seq[i], s1)
      col <- x$column_id
      bad_serial <- is.na(col) || any(vapply(x$rows, function(i) any(c("serial_unknown", "serial_conflict") %in% it$flags[[i]]),
                                             logical(1)))
      if (bad_serial) {
        prob("serial_unknown", paste0("Row ", pl$seq[x$rows[1]], ": the column is not registered or its serial number is not settled."),
             pl$seq[x$rows[1]], s1)
        next
      }
      cs <- .lcqc_column_state(con, col)
      if (identical(cs$status, "shipped")) {
        prob("column_shipped", paste0(cs$serial, " is shipped: record its return before saving a test."), pl$seq[x$rows[1]], cs$serial)
      }
      if (cs$status %in% c("scrapped", "void")) {
        prob("column_closed", paste0(cs$serial, " is ", cs$status, ": no test can be saved for it."), pl$seq[x$rows[1]], cs$serial)
      }
      if ((identical(cs$lot_status, "blocked") || identical(cs$parent_status, "blocked")) && .lcqc_blank(reasons$blocked_lot)) {
        prob("blocked_lot", paste0("The lot of ", cs$serial, " is blocked: a reason is needed (reasons$blocked_lot)."),
             pl$seq[x$rows[1]], cs$serial)
      }
      #rows processed by hand (4.3, F26): the row's raw file saved as a valid analysis of this column after the batch
      #started, outside any batch, and not used as such by another batch (review of WP3: two batches could claim it)
      hand <- rep(NA_real_, length(x$rows))
      dup_row <- logical(length(x$rows))
      bid_now <- if (is.null(br)) -1 else as.numeric(br$batch_id)
      for (k in seq_along(x$rows)) {
        i <- x$rows[k]
        h <- .lcqc_batch_hand_con(con, pl$sha256[i], col, batch$started_at, bid_now)
        if (!is.na(h)) {
          hand[k] <- h
          next
        }
        #(the same chromatogram already saved for this column, e.g. the folder saved by another batch: the row's
        #analysis is flagged duplicate; review of WP3)
        same <- DBI::dbGetQuery(con, "SELECT 1 FROM analysis_raw_file r JOIN analysis a ON a.analysis_id = r.analysis_id
                                       WHERE r.sha256 = ? AND r.role = 'chromatogram' AND a.invalidated_at IS NULL
                                         AND a.column_id = ? LIMIT 1", params = list(pl$sha256[i], col))
        dup_row[k] <- nrow(same) > 0L
        #(the row's analysis file itself saved already, e.g. opened from the working folder and saved for another
        #column: refused here, not halfway through the save)
        path <- if (is.na(it$lcqc_file[i]) || is.null(batch$workdir)) NA_character_ else file.path(batch$workdir, it$lcqc_file[i])
        if (is.na(path) || !file.exists(path)) {
          prob("file_missing", paste0("Row ", pl$seq[i], ": the analysis file is missing from the working folder."), pl$seq[i], s1)
          next
        }
        ex <- DBI::dbGetQuery(con, "SELECT a.analysis_id, c.serial FROM analysis a LEFT JOIN lc_column c ON c.column_id = a.column_id
                                     WHERE a.uid = ? OR (a.file_sha256 = ? AND a.invalidated_at IS NULL) LIMIT 1",
                              params = list(.lcqc_txt1(it$analysis_uid[i]) %|na|% "", lcqc_sha256(path = path)))
        if (nrow(ex)) {
          prob("analysis_exists", paste0("Row ", pl$seq[i], ": its analysis file is already saved as ", .lcqc_a_number(ex$analysis_id),
                                         if (!is.na(ex$serial)) paste0(" (", ex$serial, ")"), "."), pl$seq[i], s1)
        }
      }
      units[[u]]$hand <- hand
      #the same chromatogram saved for another column
      eng <- x$rows[is.na(hand)]
      if (length(eng) && .lcqc_blank(reasons$raw_duplicate)) {
        rm <- .lcqc_raw_matches(con, pl$sha256[eng])
        rm <- rm[!is.na(rm$column_id) & rm$column_id != col, , drop = FALSE]
        if (nrow(rm)) {
          prob("raw_duplicate", paste0(s1, ": the chromatogram is already saved for ", rm$serial[1], " (",
                                       .lcqc_a_number(rm$analysis_id[1]), "): a reason is needed (reasons$raw_duplicate)."),
               pl$seq[x$rows[1]], s1)
        }
      }
      #a column tested before: a retest of its deciding analysis (F6), with a retest reason (R28)
      dec_a <- .lcqc_db_deciding(con, col)$analysis_id
      #(checked again inside the column's write: a test of the column saved meanwhile on another computer)
      units[[u]]$deciding <- .lcqc_num1(dec_a)
      if (!is.na(dec_a) && dec_a %in% hand) {
        pa <- .lcqc_num1(pl$prior_analysis_id[x$rows[1]])
        dec_a <- if (!is.na(pa) && nrow(DBI::dbGetQuery(con, "SELECT 1 FROM analysis WHERE analysis_id = ? AND invalidated_at IS NULL",
                                                         params = list(pa)))) pa else NA_real_
      }
      units[[u]]$prior <- dec_a
      rr <- unique(stats::na.omit(unlist(lapply(rr_row[x$rows], function(r) if (is.null(r)) NA_character_ else as.character(r)[1]))))
      units[[u]]$retest_reason <- NA_character_
      if (!is.na(dec_a) && any(is.na(hand))) {
        if (!length(rr)) {
          prob("retest_reason", paste0(s1, " was tested before (", .lcqc_a_number(dec_a), "): a retest reason is needed (",
                                       paste(codes$retest_reason, collapse = ", "), ")."), pl$seq[x$rows[1]], s1)
        } else if (length(rr) > 1L || !(rr %in% codes$retest_reason)) {
          prob("retest_code", paste0(s1, ": not a retest reason: ", paste(rr, collapse = ", "), "."), pl$seq[x$rows[1]], s1)
        } else {
          units[[u]]$retest_reason <- rr
        }
      }
      #rows processed by hand join a replicate group only when evaluated against the batch's version and not grouped
      if (length(x$rows) > 1L) {
        for (k in which(!is.na(hand))) {
          a <- DBI::dbGetQuery(con, "SELECT a.group_id, e.version_id FROM analysis a LEFT JOIN evaluation e
                                      ON e.eval_id = a.eval_id WHERE a.analysis_id = ?", params = list(hand[k]))
          if (!.lcqc_same(.lcqc_num1(a$version_id), as.numeric(v$version_id))) {
            prob("hand_version", paste0("Row ", pl$seq[x$rows[k]], " was processed by hand (", .lcqc_a_number(hand[k]),
                                        ") against another method version: it cannot join the replicate group."),
                 pl$seq[x$rows[k]], s1)
          } else if (!is.null(.lcqc_valid_group(con, a$group_id))) {
            prob("hand_grouped", paste0("Row ", pl$seq[x$rows[k]], " was processed by hand (", .lcqc_a_number(hand[k]),
                                        ") and is already in a replicate group."), pl$seq[x$rows[k]], s1)
          }
        }
      }
      #instrument_mismatch for the instrument chosen now; the flags each row records
      mm <- vapply(x$rows, function(i) !is.na(ins) && .lcqc_instrument_mismatch(con, ins, pl$instrument_name[i]), logical(1))
      units[[u]]$flags <- lapply(seq_along(x$rows), function(k) {
        f <- .lcqc_batch_row_flags(it$flags[[x$rows[k]]], mm[k], hand[k])
        if (dup_row[k]) f <- .lcqc_batch_row_flags(c(f, "duplicate"), mm[k], NA)
        f
      })
      #where the instrument comes from: chosen for the batch; one offered because it is the only one registered counts
      #only for the rows whose file names it (metadata), the others have none (review of WP3)
      units[[u]]$instrument_source <- vapply(x$rows, function(i) {
        if (is.na(ins)) return(NA_character_)
        if (!(is.null(instrument) && isTRUE(info$instrument_auto))) return("chosen")
        if (.lcqc_blank(pl$instrument_name[i]) || .lcqc_instrument_mismatch(con, ins, pl$instrument_name[i])) return(NA_character_)
        mt <- DBI::dbGetQuery(con, "SELECT match_text FROM instrument WHERE instrument_id = ?", params = list(.lcqc_id(ins)))$match_text
        if (length(mt) && !.lcqc_blank(mt)) "metadata" else NA_character_
      }, character(1))
      #decisions: a verdict set by hand is a rejection with a reason (Q11); a one-off specification needs a reason
      vd <- unique(unlist(dec$verdict[x$rows]))
      if (length(vd) && length(x$rows) == 1L && !is.na(hand[1])) {
        #(a single row processed by hand keeps its own analysis: its verdict is set there; review of WP3: the rejection
        #was dropped without notice)
        prob("decision_row", paste0(s1, ": the row was processed by hand (", .lcqc_a_number(hand[1]), "): set its verdict on ",
                                    "that analysis."), pl$seq[x$rows[1]], s1)
      } else if (length(vd)) {
        if (length(vd) > 1L || !(vd %in% codes$verdict)) {
          prob("decision_row", paste0(s1, ": one verdict per column (pass or fail)."), pl$seq[x$rows[1]], s1)
        } else if (identical(vd, "pass")) {
          auto <- x$auto_verdict
          if (!identical(auto, "pass")) {
            prob("override_pass", paste0(s1, ": a pass cannot be set against the automatic verdict (", auto %|na|% "none",
                                         "): change the specification instead."), pl$seq[x$rows[1]], s1)
          }
        } else if (!length(stats::na.omit(unlist(dec$verdict_reason[x$rows])))) {
          prob("reason_needed", paste0(s1, ": the verdict set by hand needs a reason."), pl$seq[x$rows[1]], s1)
        }
      }
      if (any(!vapply(dec$specs[x$rows], is.null, logical(1)))) {
        if (!length(stats::na.omit(unlist(dec$spec_reason[x$rows])))) {
          prob("reason_needed", paste0(s1, ": the one-off specification needs a reason."), pl$seq[x$rows[1]], s1)
        }
        if (any(!is.na(hand))) {
          prob("decision_row", paste0(s1, ": a row processed by hand keeps its own evaluation; change its specification on ",
                                      "its analysis."), pl$seq[x$rows[1]], s1)
        }
      }
      #acknowledgements: only flags raised on the row (or on its group) with a reason
      gflags <- x$group_flags
      for (k in seq_along(x$rows)) {
        ak <- acks_row[[x$rows[k]]]
        if (!length(ak)) next
        ak <- tryCatch(.lcqc_acks_in(ak), error = function(e) e)
        if (inherits(ak, "error")) {
          prob("reason_needed", paste0("Row ", pl$seq[x$rows[k]], ": ", conditionMessage(ak)), pl$seq[x$rows[k]], s1)
          next
        }
        #(the plan's own acknowledgements, a serial chosen by hand, settle flags the plan no longer raises)
        bad <- setdiff(names(ak), c(units[[u]]$flags[[k]], gflags, names(pl$acks[[x$rows[k]]])))
        if (length(bad)) {
          prob("ack_flag", paste0("Row ", pl$seq[x$rows[k]], ": only raised flags can be acknowledged (not raised: ",
                                  paste(bad, collapse = ", "), ")."), pl$seq[x$rows[k]], s1)
        }
      }
    }
    #excluded rows need a reason
    for (i in which(!vapply(dec$exclude, is.null, logical(1)))) {
      if (is.na(dec$exclude[[i]])) prob("reason_needed", paste0("Row ", pl$seq[i], ": excluding a file needs a reason."), pl$seq[i], pl$serial[i])
      if (!(it$state[i] %in% c("done", "error")) || pl$role[i] != "test" || pl$state[i] != "ok") {
        prob("decision_row", paste0("Row ", pl$seq[i], " cannot be excluded here."), pl$seq[i], pl$serial[i])
      }
    }
    problems <- if (length(probs)) do.call(rbind, probs) else
      data.frame(seq = integer(), serial = character(), code = character(), message = character(), stringsAsFactors = FALSE)
    list(version = v, batch_run = br, written = written, instrument_id = ins, test_mix_id = tm, units = units,
         problems = problems, blocking = fl$flag[fl$blocking])
  })
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Inside the transactions
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#The replicate group of a batch column (inside the column's write, after its analyses, F8): the group row with the
#members' uids in injection order and the batch, its evaluation (cause 'group', from the members' stored results,
#identifications and evaluations as lcqc_db_group_save() makes it), its verdict, the members' group_id and
#injection_no and their mirrored verdict, the record hashes and events. A batch group holds every saved test file of
#its serial (2.4): no completeness rule. ack_user: acknowledgements given in the review for the group's flags.
#verdict / reason: a verdict decision of the review (a rejection). Returns the group id, or NA when the members have
#no evaluations (a version without specifications: no group).
.lcqc_batch_group_con <- function(con, ctx, bid, aids, vid, ack_user = list(), verdict = NULL, reason = NULL) {
  a <- DBI::dbGetQuery(con, paste0("SELECT a.*, e.spec_json FROM analysis a LEFT JOIN evaluation e ON e.eval_id = a.eval_id
                                     WHERE a.analysis_id IN (", .lcqc_id_list(aids), ")"))
  a <- a[match(aids, a$analysis_id), , drop = FALSE]
  if (anyNA(a$eval_id)) return(NA_integer_)
  sjs <- unique(vapply(a$spec_json, .lcqc_chr, character(1), USE.NAMES = FALSE))
  if (length(sjs) != 1L) {
    .lcqc_abort("lcqc_db_rule", "The injections of the column were evaluated against different specifications.",
                code = "group_spec")
  }
  col <- .lcqc_id(a$column_id[1])
  def <- .lcqc_method_def_con(con, vid)
  if (!is.na(sjs)) def$specs <- .lcqc_spec_set_apply(def$specs, sjs)
  ge <- .lcqc_group_eval_con(con, a, def, sjs)
  ev <- ge$ev
  gacks <- ge$acks
  for (f in intersect(names(ack_user), ev$flags)) if (is.null(gacks[[f]])) gacks[[f]] <- ack_user[[f]]
  stats <- ge$stats
  if (is.data.frame(stats)) attr(stats, "values") <- NULL
  stats_json <- if (is.character(stats) && length(stats) == 1L) stats else .lcqc_canonical_json(stats)
  n <- nrow(a)
  auto <- ev$auto_verdict
  gv <- if (auto %in% c("pass", "fail")) auto else NA_character_
  gid <- .lcqc_db_insert(con, "replicate_group", list(
    column_id = col, method_version_id = .lcqc_id(vid), batch_id = .lcqc_id(bid), n = n,
    members = as.character(jsonlite::toJSON(as.character(a$uid))), stats_json = stats_json,
    record_sha256 = strrep("0", 64), created_at = ctx$at, created_by = ctx$login))
  ins <- .lcqc_eval_insert(con, ctx, list(group_id = gid), vid, ev, "group", NULL, acks = gacks)
  DBI::dbExecute(con, "UPDATE replicate_group SET eval_id = ?, auto_verdict = ?, verdict = ?, verdict_source = 'auto',
                       verdict_by = ?, verdict_at = ? WHERE group_id = ?",
                 params = list(ins$eval_id, auto, gv, if (is.na(gv)) NA_character_ else ctx$login,
                               if (is.na(gv)) NA_character_ else ctx$at, gid))
  for (i in seq_len(n)) {
    DBI::dbExecute(con, "UPDATE analysis SET group_id = ?, injection_no = ?, manifest_version = 2, updated_at = ?,
                         updated_by = ?, row_version = row_version + 1 WHERE analysis_id = ?",
                   params = list(gid, i, ctx$at, ctx$login, a$analysis_id[i]))
    rh <- .lcqc_db_record_rehash(con, ctx, a$analysis_id[i])
    .lcqc_db_log(con, ctx, "analysis", a$analysis_id[i], "group", analysis_id = a$analysis_id[i],
                 detail = list(group_id = gid, injection_no = i, batch_id = .lcqc_id(bid), record_sha256 = list(rh$old, rh$new)))
  }
  .lcqc_group_members_verdict(con, ctx, gid, gv, "group", NULL)
  rh <- .lcqc_db_group_rehash(con, ctx, gid)
  .lcqc_db_log(con, ctx, "replicate_group", gid, "group",
               detail = list(column_id = col, method_version_id = .lcqc_id(vid), batch_id = .lcqc_id(bid), n = n,
                             members = as.list(a$uid), eval_id = ins$eval_id, auto_verdict = auto,
                             verdict = if (is.na(gv)) NULL else gv, spec_source = if (is.na(sjs)) "version" else "one_off",
                             flags = as.list(ev$flags), acks = if (length(gacks)) gacks,
                             record_sha256 = list(rh$old, rh$new)))
  if (!is.null(verdict) && !.lcqc_same(verdict, gv)) .lcqc_group_set_verdict_con(con, ctx, gid, verdict, reason)
  .lcqc_db_column_recompute(con, ctx, col, a$analysis_id[n])
  gid
}

#One batch_item row (inside a write)
.lcqc_batch_item_insert <- function(con, bid, pl, i, state, source = NA_character_, analysis_id = NA_real_,
                                    group_id = NA_real_, injection_no = NA_integer_, flags = character(), acks = list(),
                                    reason = NA_character_, column_id = NA_real_) {
  DBI::dbExecute(con, "INSERT INTO batch_item (batch_id, seq, file_name, raw_sha256, sample_name, sample_id, acquired_at,
                       sequence_no, serial_text, serial_source, serial_candidates, column_id, group_id, injection_no, role,
                       state, source, analysis_id, flags, acks, reason)
                       VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
                 params = list(.lcqc_id(bid), as.integer(pl$seq[i]), pl$file_name[i], pl$sha256[i], .lcqc_chr(pl$sample_name[i]),
                               .lcqc_chr(pl$sample_id[i]), .lcqc_chr(pl$acquired_utc[i]), .lcqc_batch_position(pl, i),
                               .lcqc_chr(pl$serial[i]), .lcqc_chr(pl$serial_source[i]), .lcqc_chr(pl$serial_candidates[i]),
                               .lcqc_num1(column_id), .lcqc_num1(group_id), as.integer(injection_no), pl$role[i], state,
                               .lcqc_chr(source), .lcqc_num1(analysis_id),
                               if (length(flags)) .lcqc_json_array(flags) else NA_character_,
                               .lcqc_batch_acks_json(acks), .lcqc_chr(reason)))
  invisible(TRUE)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Save
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#' @title Save a batch to the database
#'
#' @description Saves a batch that was run (\code{\link{lcqc_batch_run}}) to the database, column by column
#' (design/phase3_certificates_spec.md 4.4, 4.5): each column tested (a replicate group or a single injection) is one
#' write transaction with its analyses, the replicate group and its evaluation, and a batch item for every file; then
#' the files that were not saved (excluded, refused, failed, blank), the counts, the archived batch summary and the
#' batch report (\code{\link{lcqc_batch_report}}), and the batch is marked saved. Optionally, certificates are then
#' requested.
#'
#' @param db An open, writable database (\code{\link{lcqc_db_open}}).
#' @param batch The batch (\code{\link{lcqc_batch_run}} or \code{\link{lcqc_batch_load}}), or its working folder. It
#' must be finished (status \code{"done"}), planned with this database and run with an approved (or retired) method
#' version of it.
#' @param instrument \code{NULL} (the instrument the plan was made with, \code{\link{lcqc_batch_plan}}), \code{NA}
#' (none), or the instrument (id, uid or name). Choosing an instrument is optional (Q10); \code{instrument_mismatch}
#' is computed again for it.
#' @param test_mix \code{NULL}, or the test mix (id or uid). An expired one needs \code{reasons$test_mix_expired}.
#' @param analyst The analyst's name (free text), or \code{NULL}.
#' @param decisions The review's decisions: \code{NULL}, a list of decisions, each a list naming a row (\code{seq}) or
#' a column (\code{serial}) and one of \code{verdict = "fail"} (a rejection against the automatic verdict; a pass
#' cannot be set by hand, Q11), \code{exclude = TRUE} (the file is not saved: an excluded batch item), or
#' \code{specs} (a one-off specification for the column, as for \code{\link{lcqc_db_spec_one_off}}: the column's
#' analyses, and its group, are evaluated against it; it stays a one-off specification, marked inside LCQC only), each
#' with its \code{reason} (required); or a \code{data.frame} with columns \code{seq} or \code{serial}, \code{verdict},
#' \code{exclude} and \code{reason}.
#' @param reasons Reasons for warnings that need one, as for \code{\link{lcqc_db_record}}: \code{raw_duplicate},
#' \code{blocked_lot}, \code{test_mix_expired} (for the whole batch).
#' @param acks Acknowledgements of blocking flags made in the review (R3): a list named by serial number or row
#' (\code{seq}), each a list flag -> reason (e.g. \code{list("C18-0001" = list(retest = "column re-equilibrated"))}).
#' A name is a serial number when a row of the batch has that serial (serial numbers made only of digits included),
#' else a row number. They are kept in the batch items and in the evaluations (a version without specifications has
#' none: then in the batch items only); the acknowledgements of the plan (a serial chosen by hand) are kept too.
#' @param retest_reasons For columns tested before: why (a code of \code{lcqc_db_codes()$retest_reason}), named by
#' serial number or row; one unnamed code applies to every column tested before. Required for those columns (R28).
#' @param request \code{TRUE}: after saving, ask for a column certificate for every column whose automatic verdict and
#' verdict are \code{"pass"} and whose blocking flags are all acknowledged (5.5). Certificates are WP4: until
#' \code{lcqc_db_certificate_request()} exists the candidates are listed with \code{problem = "not_available"}.
#' @param langs The languages of the certificates asked for (e.g. \code{"en"}, \code{"en+ru"}); the first one is also
#' the language of the batch report (default English).
#' @param progress \code{NULL}, or a function called after each column with \code{(done, total, serial)}.
#'
#' @return A \code{list}: \code{batch_id}, \code{number} (\code{"B-000012"}), \code{uid}, \code{status}
#' (\code{"saved"}, or \code{"saving"} when a \code{STOP} file stopped it), \code{written} and \code{skipped} (the
#' columns written by this call and those found written by an earlier one), \code{items} (\code{seq}, \code{state},
#' \code{source}, \code{analysis_id}, \code{group_id}), \code{n_columns}, \code{n_pass}, \code{n_fail},
#' \code{n_incomplete}, \code{n_excluded}, \code{document_id} (the batch report) and \code{requests} (with
#' \code{request = TRUE}: \code{serial}, \code{column_id}, \code{eligible}, \code{problem}, \code{request_id},
#' \code{number}).
#'
#' @details \strong{Before anything is written} every column is checked, and the save is refused with all problems at
#' once (class \code{lcqc_batch_save}, code \code{"problems"}, \code{$problems}: \code{seq}, \code{serial},
#' \code{code}, \code{message}; the words of the codes are \code{lcqc_labels(lang, "batch_save")}): a row whose
#' serial is unknown or not settled, a shipped, scrapped or void column, a blocked lot, a test mix expired or a
#' chromatogram saved for another column without a reason, a column tested before without a retest reason, a decision
#' without a reason, a pass set by hand, a verdict for a single row processed by hand (set it on its analysis), an
#' acknowledgement of a flag that was not raised, a back pressure that is not a positive number (\code{"run_value"}),
#' an analysis file missing from the working folder (\code{"file_missing"}) or already saved (\code{"analysis_exists"}),
#' and, when an earlier save of the batch stopped, a row that it saved with another file (\code{"plan_changed"}) or a
#' decision or acknowledgement for a row it saved that differs from the one saved (\code{"already_written"}). A row
#' whose chromatogram is already saved for the same column gets the flag \code{duplicate}. Also refused: a batch not
#' finished (\code{"not_done"}), planned with another database (\code{"other_database"}), not run with a method
#' version of this database (\code{"no_version"}) or with a draft (\code{"version_draft"}), already saved
#' (\code{"already_saved"}) or abandoned (\code{"abandoned"}).
#'
#' \strong{Per column}: the analysis files of the batch are copied into the archive outside the transaction; then one
#' transaction records each injection as \code{\link{lcqc_db_record}} does (with the batch, the analysis uid made
#' when it ran, its injection number, its back pressure, the plan's and the run's flags added to its evaluation, the
#' acknowledgements, and \code{retest_of} = the column's deciding analysis before the batch with its retest reason),
#' then the replicate group (two or more injections: the group, its evaluation, the members' group and mirrored
#' verdict, F8), the batch items and an event \code{batch_save}. A row processed by hand (its raw file saved from the
#' workbench as a valid analysis of the column after the batch started) is not recorded again: that analysis is used
#' for the row (\code{source = "app"}).
#'
#' \strong{Resume}: the batch row is written once (status \code{"saving"}); a save stopped between two columns (a
#' \code{STOP} file written after the save started, an error, a killed process) is continued by calling this function
#' again with the same batch: the columns whose batch items exist are skipped, so nothing is written twice. A column
#' tested meanwhile (another computer saved a test of it after the checks) stops the save before that column is written
#' (code \code{"changed"}); saving again records it as a retest. A batch left in \code{"saving"} can also be abandoned
#' (\code{\link{lcqc_db_batch_abandon}}).
#'
#' \strong{Last}: the excluded, refused and failed files and the blank injections (as excluded items with the reason
#' "blank injection") are written with the counts; the batch summary (\code{summary.json}) is archived (kind
#' \code{"batch"}) and the batch report PDF filed as a document of kind \code{"batch_report"} (its subject the first
#' saved analysis, and the lot or product when the batch has only one; no report when nothing was saved); the batch
#' becomes \code{"saved"}. The files the batch wrote into its working folder are then removed once its analysis files
#' are verified in the archive, and the folder when nothing else is left in it (option
#' \code{lcqc.batch_keep_workdir = TRUE} keeps them); a save of a batch already saved removes them too.
#'
#' @seealso \code{\link{lcqc_batch_run}}, \code{\link{lcqc_db_batch}}, \code{\link{lcqc_db_batches}},
#' \code{\link{lcqc_db_batch_abandon}}, \code{\link{lcqc_job_start}}
#' @export
lcqc_db_batch_save <- function(db, batch, instrument = NULL, test_mix = NULL, analyst = NULL, decisions = NULL,
                               reasons = list(), acks = list(), retest_reasons = list(), request = FALSE, langs = NULL,
                               progress = NULL) {
  .lcqc_need_db()
  .lcqc_check_db(db)
  if (isTRUE(db$readonly)) .lcqc_db_abort_readonly(db)
  t_start <- Sys.time()
  if (is.character(batch) && length(batch) == 1L) batch <- lcqc_batch_load(batch)
  if (!inherits(batch, "lcqc_batch")) stop("'batch' must be the result of lcqc_batch_run() or lcqc_batch_load(), or its folder.", call. = FALSE)
  pl <- batch$plan
  it <- batch$items
  info <- attr(pl, "batch")
  if (!identical(batch$status, "done")) {
    n_left <- sum(it$state == "pending")
    .lcqc_batch_save_refuse("not_done", paste0("The batch is not finished (", batch$status, "): ", n_left,
                                               " files are not processed. Run it to the end first."),
                            status = batch$status, n = n_left)
  }
  if (is.na(.lcqc_txt1(info$db_uid)) || !identical(.lcqc_txt1(info$db_uid), .lcqc_txt1(db$uid))) {
    .lcqc_batch_save_refuse("other_database", "The batch was not planned with this database.")
  }
  reasons <- as.list(reasons %||% list())
  langs <- if (is.null(langs) || !length(langs)) "en" else as.character(langs)
  report_lang <- sub("[+].*$", "", tolower(langs[1]))
  if (!report_lang %in% c("en", "ru", "tr")) report_lang <- "en"
  dec <- .lcqc_batch_decisions_in(decisions, pl)
  acks_row <- .lcqc_batch_by_row(acks, pl, "acks")
  rr_row <- .lcqc_batch_by_row(retest_reasons, pl, "retest_reasons")
  for (i in seq_len(nrow(pl))) {
    #(the plan's acknowledgements: a serial chosen by hand; the review's win)
    pa <- pl$acks[[i]]
    if (length(pa)) acks_row[[i]] <- utils::modifyList(as.list(pa), as.list(acks_row[[i]] %||% list()))
  }

  #the columns to save: the test files run to the end and not excluded, by serial, in injection order
  excluded_now <- !vapply(dec$exclude, is.null, logical(1))
  saved_rows <- which(pl$role == "test" & pl$state == "ok" & it$state == "done" & !excluded_now)
  keys <- ifelse(is.na(pl$serial[saved_rows]), paste0("#", pl$seq[saved_rows]), lcqc_key(ifelse(is.na(pl$serial[saved_rows]), "", pl$serial[saved_rows])))
  meth <- NULL
  units <- lapply(unique(keys), function(k) {
    rows <- saved_rows[keys == k]
    g <- if (!is.na(pl$group[rows[1]])) batch$groups[[as.character(pl$group[rows[1]])]] else NULL
    auto <- if (length(rows) > 1L && !is.null(g)) g$auto_verdict else it$auto_verdict[rows[1]]
    gflags <- if (!is.null(g)) as.character(g$flags) else character()
    #(a group that lost a member excluded in the review: its automatic verdict is the one of the injections saved;
    #review of WP3)
    if (length(rows) > 1L && !is.null(g) && !setequal(pl$seq[rows], g$seqs[as.character(g$seqs) %in% names(batch$runs)])) {
      if (is.null(meth)) meth <<- .lcqc_batch_method(batch$method)
      ge <- .lcqc_batch_group_eval(batch$runs[as.character(pl$seq[rows])], meth)
      auto <- ge$auto_verdict
      gflags <- unique(c(gflags, ge$flags))
    }
    list(rows = rows, column_id = .lcqc_num1(pl$column_id[rows[1]]), serial = pl$serial[rows[1]],
         auto_verdict = .lcqc_txt1(auto), group_flags = gflags)
  })
  chk <- tryCatch(.lcqc_batch_save_check(db, batch, pl, it, units, dec, acks_row, rr_row, instrument, test_mix, reasons),
                  lcqc_batch_save = function(e) {
                    #(saved, but the working folder was left behind, e.g. a crash before it was cleaned: cleaned now)
                    if (identical(e$code, "already_saved")) .lcqc_batch_clean_saved(db, batch, e$batch_id)
                    stop(e)
                  })
  if (nrow(chk$problems)) {
    .lcqc_batch_save_refuse("problems", paste0("The batch cannot be saved: ", paste(chk$problems$message, collapse = " ")),
                            problems = chk$problems)
  }
  units <- chk$units
  v <- chk$version
  vid <- .lcqc_id(v$version_id)
  ins <- chk$instrument_id
  tm <- chk$test_mix_id
  one <- function(x) { x <- unique(stats::na.omit(x)); if (length(x) == 1L) x else NA_real_ }

  #1. the batch row (status 'saving'), unless an earlier save wrote it
  bid <- if (!is.null(chk$batch_run)) .lcqc_id(chk$batch_run$batch_id) else NA_integer_
  if (is.na(bid)) {
    lot_id <- .lcqc_num1(info$lot_id) %|na|% one(pl$lot_id[saved_rows])
    product_id <- .lcqc_num1(info$product_id) %|na|% one(pl$product_id[saved_rows])
    bid <- lcqc_db_write(db, function(con, ctx) {
      if (nrow(DBI::dbGetQuery(con, "SELECT 1 FROM batch_run WHERE uid = ?", params = list(batch$uid)))) {
        return(.lcqc_id(DBI::dbGetQuery(con, "SELECT batch_id FROM batch_run WHERE uid = ?", params = list(batch$uid))$batch_id))
      }
      id <- .lcqc_db_insert(con, "batch_run", list(
        uid = batch$uid, method_version_id = vid, settings_sha256 = v$settings_sha256,
        product_id = .lcqc_num1(product_id), lot_id = .lcqc_num1(lot_id), instrument_id = .lcqc_num1(ins),
        test_mix_id = .lcqc_num1(tm), analyst = .lcqc_chr(.lcqc_clean_text(analyst)),
        source = .lcqc_txt1(info$source) %|na|% "upload", n_files = nrow(pl), n_columns = length(units),
        started_at = .lcqc_txt1(batch$started_at) %|na|% ctx$at, processed_on = .lcqc_chr(ctx$computer),
        lcqc_version = .lcqc_txt1(batch$lcqc_version) %|na|% (ctx$lcqc_version %|na|% "unknown"),
        r_version = R.version.string, status = "saving", created_at = ctx$at, created_by = ctx$login))
      .lcqc_db_log(con, ctx, "batch", id, "create", to_status = "saving",
                   detail = list(uid = batch$uid, method_version_id = vid, n_files = nrow(pl), n_columns = length(units),
                                 started_at = .lcqc_txt1(batch$started_at)))
      id
    })
  }
  number <- .lcqc_b_number(bid)

  #2. each column: archive copies outside the transaction, then one write
  total <- length(units)
  done_n <- sum(vapply(units, function(u) isTRUE(u$written), logical(1)))
  written <- character()
  skipped <- vapply(Filter(function(u) isTRUE(u$written), units), function(u) .lcqc_txt1(u$serial) %|na|% "", "")
  stopped <- FALSE
  stop_file <- if (!is.null(batch$workdir)) .lcqc_batch_path(batch$workdir, "stop") else NA_character_
  .lcqc_batch_save_state(batch$workdir, list(status = "saving", batch_id = bid, n_total = total, n_done = done_n))
  for (u in seq_along(units)) {
    x <- units[[u]]
    if (isTRUE(x$written)) next
    if (!is.na(stop_file) && file.exists(stop_file) && file.mtime(stop_file) >= t_start) {
      stopped <- TRUE
      break
    }
    n <- length(x$rows)
    vd <- unique(unlist(dec$verdict[x$rows]))
    vreason <- unique(stats::na.omit(unlist(dec$verdict_reason[x$rows])))[1]
    sp_k <- which(!vapply(dec$specs[x$rows], is.null, logical(1)))
    sp <- if (length(sp_k)) dec$specs[x$rows][[sp_k[1]]] else NULL
    sp_reason <- if (length(sp_k)) unique(stats::na.omit(unlist(dec$spec_reason[x$rows])))[1] else NULL
    #(each row's acknowledgements; those of its evaluation are the ones that name its flags)
    row_acks <- lapply(seq_len(n), function(k) .lcqc_acks_in(acks_row[[x$rows[k]]]))
    eval_flags <- lapply(x$flags, function(f) f[!grepl("^error:", f) & !(f %in% c("serial_unknown", "serial_conflict"))])
    #(without specifications there is no group evaluation: a verdict of the review goes to each analysis)
    own_verdict <- length(vd) && (n == 1L || !isTRUE(x$has_specs))
    preps <- lapply(seq_len(n), function(k) {
      i <- x$rows[k]
      if (!is.na(x$hand[k])) return(NULL)
      path <- file.path(batch$workdir, it$lcqc_file[i])
      if (is.na(it$lcqc_file[i]) || !file.exists(path)) {
        .lcqc_batch_save_refuse("file_missing", paste0("The analysis file of row ", pl$seq[i], " is missing from the working folder."),
                                seq = pl$seq[i])
      }
      #(an evaluation carries the acknowledgements of its flags; without specifications there is none, and they stay
      #in the batch item)
      ea <- if (isTRUE(x$has_specs)) row_acks[[k]][intersect(names(row_acks[[k]]), eval_flags[[k]])] else list()
      isrc <- x$instrument_source[k]
      .lcqc_record_prep(db, path, column = x$column_id, method_version = vid, instrument = if (is.na(ins)) NULL else ins,
                        instrument_source = if (is.na(ins) || is.na(isrc)) NULL else isrc, test_mix = if (is.na(tm)) NULL else tm,
                        analyst = analyst, verdict = if (own_verdict) vd else NA,
                        retest_of = if (!is.na(x$prior)) x$prior else NULL,
                        retest_reason = if (!is.na(x$prior)) x$retest_reason else NULL,
                        reasons = reasons[intersect(names(reasons), c("raw_duplicate", "blocked_lot", "test_mix_expired"))],
                        uid = it$analysis_uid[i], batch = bid, injection_no = if (n > 1L) k else 1L,
                        run_values = list(bp = pl$bp[i]), acks = if (length(ea)) ea else NULL,
                        verdict_reason = if (own_verdict && !identical(vd, x$auto_verdict)) vreason else NULL,
                        specs = sp, spec_reason = sp_reason, extra_flags = eval_flags[[k]])
    })
    gack <- list()
    for (k in seq_len(n)) for (f in names(row_acks[[k]])) if (is.null(gack[[f]])) gack[[f]] <- row_acks[[k]][[f]]
    res <- lcqc_db_write(db, function(con, ctx) {
      #(another save of the same batch may have written this column meanwhile)
      if (nrow(DBI::dbGetQuery(con, paste0("SELECT 1 FROM batch_item WHERE batch_id = ? AND seq IN (",
                                           .lcqc_id_list(pl$seq[x$rows]), ")"), params = list(bid)))) {
        return(list(skipped = TRUE))
      }
      #(a test of the column saved meanwhile, e.g. on another computer, changes what this one retests: the save stops
      #here and the next save asks for the retest again; review of WP3)
      cur <- .lcqc_num1(.lcqc_db_deciding(con, x$column_id)$analysis_id)
      if (!.lcqc_same(cur, x$deciding)) {
        .lcqc_batch_save_refuse("changed", paste0(.lcqc_txt1(x$serial) %|na|% "", " was tested meanwhile (", .lcqc_a_number(cur),
                                                  "): save the batch again to record it as a retest."),
                                serial = .lcqc_txt1(x$serial), analysis_id = cur)
      }
      aids <- numeric(n)
      for (k in seq_len(n)) {
        aids[k] <- if (!is.na(x$hand[k])) x$hand[k] else as.numeric(preps[[k]](con, ctx)$analysis_id)
      }
      gid <- NA_integer_
      if (n > 1L) {
        gid <- .lcqc_batch_group_con(con, ctx, bid, aids, vid, ack_user = gack,
                                     verdict = if (length(vd)) vd else NULL, reason = vreason)
      }
      for (k in seq_len(n)) {
        #(a single row processed by hand keeps its analysis's own injection number, none)
        .lcqc_batch_item_insert(con, bid, pl, x$rows[k], "saved", source = if (is.na(x$hand[k])) "engine" else "app",
                                analysis_id = aids[k], group_id = gid,
                                injection_no = if (n > 1L) k else if (is.na(x$hand[k])) 1L else NA_integer_,
                                flags = x$flags[[k]], acks = row_acks[[k]], column_id = x$column_id)
      }
      .lcqc_db_log(con, ctx, "batch", bid, "batch_save",
                   detail = list(serial = .lcqc_chr(x$serial), column_id = x$column_id, seqs = as.list(pl$seq[x$rows]),
                                 analyses = as.list(aids), group_id = if (!is.na(gid)) gid,
                                 sources = as.list(ifelse(is.na(x$hand), "engine", "app"))))
      list(skipped = FALSE, analyses = aids, group_id = gid)
    })
    if (isTRUE(res$skipped)) skipped <- c(skipped, .lcqc_txt1(x$serial) %|na|% "") else written <- c(written, .lcqc_txt1(x$serial) %|na|% "")
    done_n <- done_n + 1L
    .lcqc_batch_save_state(batch$workdir, list(status = "saving", batch_id = bid, n_total = total, n_done = done_n,
                                               current = .lcqc_txt1(x$serial)))
    if (is.function(progress)) progress(done_n, total, .lcqc_txt1(x$serial))
  }

  if (stopped) {
    .lcqc_batch_save_state(batch$workdir, list(status = "stopped", batch_id = bid, n_total = total, n_done = done_n))
    return(list(batch_id = bid, number = number, uid = batch$uid, status = "saving", stopped = TRUE,
                written = written, skipped = skipped))
  }

  #3. the files not saved, the counts; the summary and the report; saved
  lcqc_db_write(db, function(con, ctx) {
    have <- as.integer(DBI::dbGetQuery(con, "SELECT seq FROM batch_item WHERE batch_id = ?", params = list(bid))$seq)
    for (i in seq_len(nrow(pl))) {
      if (pl$seq[i] %in% have) next
      f <- .lcqc_batch_row_flags(it$flags[[i]], FALSE, NA)
      ak <- tryCatch(.lcqc_acks_in(acks_row[[i]]), error = function(e) list())
      #(a file refused by the plan, e.g. a copy of a blank, keeps the reason it was refused for; review of WP3)
      if (pl$state[i] == "error") {
        .lcqc_batch_item_insert(con, bid, pl, i, "error", flags = f, acks = ak,
                                reason = .lcqc_txt1(pl$reason[i]) %|na|% "refused", column_id = pl$column_id[i])
      } else if (pl$role[i] == "blank") {
        .lcqc_batch_item_insert(con, bid, pl, i, "excluded", flags = f, reason = "blank injection",
                                column_id = pl$column_id[i])
      } else if (excluded_now[i] || pl$state[i] == "excluded") {
        .lcqc_batch_item_insert(con, bid, pl, i, "excluded", flags = f, acks = ak,
                                reason = if (excluded_now[i]) dec$exclude[[i]] else pl$reason[i], column_id = pl$column_id[i])
      } else if (pl$state[i] == "error" || it$state[i] == "error") {
        .lcqc_batch_item_insert(con, bid, pl, i, "error", flags = f, acks = ak,
                                reason = .lcqc_txt1(if (pl$state[i] == "error") pl$reason[i] else it$reason[i]) %|na|% "processing error",
                                column_id = pl$column_id[i])
      } else {
        stop("Row ", pl$seq[i], " of the batch was neither saved nor excluded.", call. = FALSE)
      }
    }
    cnt <- .lcqc_batch_counts(con, bid)
    DBI::dbExecute(con, "UPDATE batch_run SET n_columns = ?, n_pass = ?, n_fail = ?, n_incomplete = ?, n_excluded = ?,
                         updated_at = ?, updated_by = ?, row_version = row_version + 1 WHERE batch_id = ?",
                   params = list(cnt$n_columns, cnt$n_pass, cnt$n_fail, cnt$n_incomplete, cnt$n_excluded, ctx$at,
                                 ctx$login, bid))
    invisible(TRUE)
  })
  saved <- lcqc_db_batch(db, bid)
  #(the report filed with the batch is the record of the saved batch: it shows the status the last transaction gives
  #it, not 'saving'; review of WP3)
  saved$run$status <- "saved"
  #(archive copies outside the transaction: the summary, and the report when something was saved, F19)
  sj <- tempfile(fileext = ".json")
  on.exit(unlink(sj), add = TRUE)
  if (!is.null(batch$workdir) && file.exists(.lcqc_batch_path(batch$workdir, "summary"))) {
    file.copy(.lcqc_batch_path(batch$workdir, "summary"), sj, overwrite = TRUE)
  } else {
    .lcqc_batch_write_json(.lcqc_batch_summary_json(batch), sj)
  }
  sput <- lcqc_archive_put(db, sj, "batch", original_name = paste0(number, "_summary.json"))
  sput$kind <- "batch"
  dput <- NULL
  if (any(saved$items$state == "saved")) {
    rp <- tempfile(fileext = ".pdf")
    on.exit(unlink(rp), add = TRUE)
    lcqc_batch_report(saved, rp, lang = report_lang)
    dput <- lcqc_archive_put(db, rp, "document", original_name = paste0(number, "_report.pdf"))
    dput$kind <- "document"
  }
  fin <- lcqc_db_write(db, function(con, ctx) {
    b <- DBI::dbGetQuery(con, "SELECT * FROM batch_run WHERE batch_id = ?", params = list(bid))
    if (b$status != "saving") {
      .lcqc_batch_save_refuse(b$status, paste0("The batch ", number, " is ", b$status, "."), number = number)
    }
    .lcqc_archive_row(con, ctx, sput)
    did <- NA_integer_
    if (!is.null(dput)) {
      .lcqc_archive_row(con, ctx, dput)
      first <- saved$items$analysis_id[saved$items$state == "saved"][1]
      did <- .lcqc_db_insert(con, "document", list(
        kind = "batch_report", file_sha256 = dput$sha256, title = paste("Batch report", number),
        analysis_id = .lcqc_num1(first), lot_id = .lcqc_num1(b$lot_id), product_id = .lcqc_num1(b$product_id),
        issued_at = ctx$at, issued_by = ctx$login, lcqc_version = .lcqc_chr(ctx$lcqc_version)))
      .lcqc_db_log(con, ctx, "document", did, "create", analysis_id = .lcqc_num1(first),
                   detail = list(kind = "batch_report", file_sha256 = dput$sha256, batch_id = bid))
    }
    DBI::dbExecute(con, "UPDATE batch_run SET summary_sha256 = ?, report_document_id = ?, status = 'saved', updated_at = ?,
                         updated_by = ?, row_version = row_version + 1 WHERE batch_id = ?",
                   params = list(sput$sha256, .lcqc_num1(did), ctx$at, ctx$login, bid))
    .lcqc_db_log(con, ctx, "batch", bid, "status", from_status = "saving", to_status = "saved",
                 detail = list(n_files = b$n_files, n_columns = b$n_columns, n_pass = b$n_pass, n_fail = b$n_fail,
                               n_incomplete = b$n_incomplete, n_excluded = b$n_excluded, summary_sha256 = sput$sha256,
                               report_document_id = if (!is.na(did)) did))
    list(document_id = did, run = DBI::dbGetQuery(con, "SELECT * FROM batch_run WHERE batch_id = ?", params = list(bid)))
  })
  .lcqc_batch_save_state(batch$workdir, list(status = "saved", batch_id = bid, n_total = total, n_done = done_n))

  #4. certificate requests (5.5, WP4): only a hook here
  req <- if (isTRUE(request)) .lcqc_batch_request(db, saved, chk$blocking, langs) else NULL

  #the working folder, once its analysis files are verified in the archive
  .lcqc_batch_clean_saved(db, batch, bid, saved)
  r <- fin$run
  list(batch_id = bid, number = number, uid = batch$uid, status = "saved", stopped = FALSE, written = written,
       skipped = skipped, items = saved$items[, c("seq", "state", "source", "analysis_id", "group_id")],
       n_columns = r$n_columns, n_pass = r$n_pass, n_fail = r$n_fail, n_incomplete = r$n_incomplete,
       n_excluded = r$n_excluded, document_id = fin$document_id, requests = req)
}

#The counts of a batch from its saved items (inside a transaction): columns (groups and single analyses), their
#verdicts (none: incomplete or undecided) and the test files excluded.
.lcqc_batch_counts <- function(con, bid) {
  s <- DBI::dbGetQuery(con, "SELECT bi.analysis_id, bi.group_id, bi.column_id, a.verdict AS a_verdict, g.verdict AS g_verdict
                               FROM batch_item bi LEFT JOIN analysis a ON a.analysis_id = bi.analysis_id
                               LEFT JOIN replicate_group g ON g.group_id = bi.group_id
                              WHERE bi.batch_id = ? AND bi.state = 'saved'", params = list(bid))
  #(a column is one unit: its group, or its injections when they form none, e.g. a version without specifications)
  unit <- ifelse(!is.na(s$group_id), paste0("g", s$group_id),
                 ifelse(!is.na(s$column_id), paste0("c", s$column_id), paste0("a", s$analysis_id)))
  vd <- ifelse(is.na(s$group_id), s$a_verdict, s$g_verdict)[!duplicated(unit)]
  ex <- DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM batch_item WHERE batch_id = ? AND state = 'excluded' AND role = 'test'",
                        params = list(bid))$n
  list(n_columns = length(vd), n_pass = sum(vd %in% "pass"), n_fail = sum(vd %in% "fail"), n_incomplete = sum(is.na(vd)),
       n_excluded = as.integer(ex))
}

#The working folder of a saved batch: its files removed once the analysis files are verified in the archive (option
#lcqc.batch_keep_workdir = TRUE keeps them), the folder too when nothing else is left in it. Only the files the batch
#wrote are removed (review of WP3: a working folder that was the folder of the raw files lost them). Also run when a
#save is refused as already saved: the folder of a save that crashed before cleaning it is cleaned then.
.lcqc_batch_clean_saved <- function(db, batch, bid, saved = NULL) {
  wd <- batch$workdir
  if (isTRUE(getOption("lcqc.batch_keep_workdir", FALSE)) || is.null(wd) || is.na(wd) || !dir.exists(wd)) return(invisible(FALSE))
  ok <- tryCatch({
    if (is.null(saved)) saved <- lcqc_db_batch(db, bid)
    identical(saved$run$uid, batch$uid) && identical(saved$run$status, "saved") && .lcqc_batch_archived(db, saved)
  }, error = function(e) FALSE)
  if (ok) .lcqc_batch_clean(wd)
  invisible(ok)
}

#The analysis files of a saved batch, each verified in the archive (its copy exists and has its SHA-256)
.lcqc_batch_archived <- function(db, saved) {
  a <- saved$analyses
  a <- a[a$analysis_id %in% saved$items$analysis_id[saved$items$source %in% "engine"], , drop = FALSE]
  if (!nrow(a)) return(TRUE)
  rows <- lcqc_db_read(db, function(con) {
    DBI::dbGetQuery(con, paste0("SELECT sha256, rel_path FROM archive_file WHERE sha256 IN (",
                                paste(rep("?", nrow(a)), collapse = ", "), ")"), params = as.list(a$file_sha256))
  })
  if (nrow(rows) != length(unique(a$file_sha256))) return(FALSE)
  root <- .lcqc_archive_root(db)
  all(vapply(seq_len(nrow(rows)), function(k) {
    p <- file.path(root, rows$rel_path[k])
    file.exists(p) && identical(lcqc_sha256(path = p), rows$sha256[k])
  }, logical(1)))
}

#Certificate requests after a save (4.4 step 4, lcqc_db_certificate_request() of WP4): every column whose
#automatic verdict and verdict are pass and whose blocking flags are all acknowledged is a candidate; the others are
#listed with the reason. A candidate refused by the certificate rules (R/db_cert_payload.R) keeps the rule's code as
#its problem (e.g. no_template). Returns data.frame(serial, column_id, analysis_id, group_id, eligible, problem,
#request_id, number).
.lcqc_batch_request <- function(db, saved, blocking, langs) {
  it <- saved$items[saved$items$state == "saved", , drop = FALSE]
  unit <- ifelse(is.na(it$group_id), paste0("a", it$analysis_id), paste0("g", it$group_id))
  fun <- if (exists("lcqc_db_certificate_request", envir = asNamespace("lcqc"), inherits = FALSE))
    get("lcqc_db_certificate_request", envir = asNamespace("lcqc")) else NULL
  out <- lapply(unique(unit), function(uk) {
    r <- it[unit == uk, , drop = FALSE]
    gid <- .lcqc_num1(r$group_id[1])
    if (!is.na(gid)) {
      g <- saved$groups[saved$groups$group_id == gid, , drop = FALSE]
      auto <- g$auto_verdict
      verdict <- g$verdict
      gflags <- .lcqc_eval_flags_of(g$flags)
      gacks <- names(.lcqc_json_read(g$acks, simplify = FALSE) %||% list())
    } else {
      a <- saved$analyses[saved$analyses$analysis_id == r$analysis_id[1], , drop = FALSE]
      auto <- a$auto_verdict
      verdict <- a$verdict
      #(the flags of its current evaluation: those the evaluation raised itself, e.g. ident_mismatch, too)
      gflags <- .lcqc_eval_flags_of(a$flags)
      gacks <- names(.lcqc_json_read(a$acks, simplify = FALSE) %||% list())
    }
    flags <- unique(c(unlist(lapply(r$flags, .lcqc_eval_flags_of)), gflags))
    acked <- unique(c(unlist(lapply(r$acks, function(x) names(.lcqc_json_read(x, simplify = FALSE) %||% list()))), gacks))
    open <- flags[sub(":.*$", "", flags) %in% blocking & !(flags %in% acked)]
    problem <- if (!identical(auto, "pass") || !identical(verdict, "pass")) "not_passed" else
      if (length(open)) "unacknowledged" else if (is.null(fun)) "not_available" else NA_character_
    rq <- list(request_id = NA_real_, number = NA_character_)
    if (is.na(problem)) {
      ak <- list()
      for (x in r$acks) { y <- .lcqc_json_read(x, simplify = FALSE); if (is.list(y)) ak <- utils::modifyList(ak, y) }
      got <- tryCatch(fun(db, column = r$column_id[1], langs = langs, acks = ak), error = function(e) e)
      if (inherits(got, "error")) problem <- if (!is.null(got$code)) as.character(got$code) else conditionMessage(got) else
        rq <- list(request_id = .lcqc_num1(got$request_id), number = .lcqc_txt1(got$number))
    }
    data.frame(serial = .lcqc_txt1(r$serial[1]), column_id = .lcqc_num1(r$column_id[1]),
               analysis_id = if (is.na(gid)) .lcqc_num1(r$analysis_id[1]) else NA_real_, group_id = gid,
               eligible = !(problem %in% c("not_passed", "unacknowledged")), problem = problem,
               request_id = rq$request_id, number = rq$number, stringsAsFactors = FALSE)
  })
  do.call(rbind, out)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Abandon and the queries
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#' @title Abandon a batch left in saving
#'
#' @description Marks a batch whose save was stopped and will not be resumed as \code{"abandoned"} (with a reason;
#' design/phase3_certificates_spec.md 1.3, 4.4). Batches are never deleted.
#'
#' @param db An open, writable database (\code{\link{lcqc_db_open}}).
#' @param id The batch: id, uid or \code{"B-000012"}.
#' @param reason Why (required, \code{lcqc_db_reason_needed}).
#'
#' @return Invisibly, the batch id.
#'
#' @details Only a batch in \code{"saving"} can be abandoned (\code{lcqc_db_transition}, code \code{"batch_status"}).
#' The columns saved before the save stopped stay saved (they are analyses of their columns, with their batch items);
#' invalidate an analysis with \code{\link{lcqc_db_invalidate}} if it should not count. A batch abandoned cannot be
#' saved again (\code{\link{lcqc_db_batch_save}} refuses it with code \code{"abandoned"}).
#'
#' @seealso \code{\link{lcqc_db_batch_save}}, \code{\link{lcqc_db_batches}}
#' @export
lcqc_db_batch_abandon <- function(db, id, reason) {
  .lcqc_need_db()
  if (missing(reason)) reason <- NULL
  .lcqc_need_reason(reason, "abandon", "Abandoning a batch needs a reason.")
  reason <- .lcqc_clean_text(reason)
  out <- lcqc_db_write(db, function(con, ctx) {
    bid <- .lcqc_batch_ref(con, id)
    b <- DBI::dbGetQuery(con, "SELECT status FROM batch_run WHERE batch_id = ?", params = list(bid))
    if (b$status != "saving") {
      .lcqc_abort("lcqc_db_transition", paste0("Only a batch being saved can be abandoned; ", .lcqc_b_number(bid), " is ",
                                               b$status, "."), code = "batch_status", status = b$status)
    }
    DBI::dbExecute(con, "UPDATE batch_run SET status = 'abandoned', comment = ?, updated_at = ?, updated_by = ?,
                         row_version = row_version + 1 WHERE batch_id = ?", params = list(reason, ctx$at, ctx$login, bid))
    .lcqc_db_log(con, ctx, "batch", bid, "status", from_status = "saving", to_status = "abandoned", reason = reason)
    bid
  }, reason = reason)
  invisible(out)
}

#The columns of a batch listing
.lcqc_batch_select <- "
  SELECT b.batch_id, b.uid, b.status, b.started_at, b.created_at, b.created_by, b.updated_at, b.analyst, b.source,
         b.n_files, b.n_columns, b.n_pass, b.n_fail, b.n_incomplete, b.n_excluded, b.method_version_id,
         v.uid AS version_uid, v.version_no, m.name AS method_name, b.settings_sha256, b.product_id, p.part_number,
         b.lot_id, l.lot_number, b.instrument_id, i.name AS instrument, b.test_mix_id, t.lot_number AS test_mix_lot,
         b.processed_on, b.lcqc_version, b.summary_sha256, b.report_document_id, b.comment, b.row_version
    FROM batch_run b JOIN method_version v ON v.version_id = b.method_version_id
    JOIN test_method m ON m.method_id = v.method_id
    LEFT JOIN product p ON p.product_id = b.product_id LEFT JOIN lot l ON l.lot_id = b.lot_id
    LEFT JOIN instrument i ON i.instrument_id = b.instrument_id LEFT JOIN test_mix t ON t.test_mix_id = b.test_mix_id"

#' @title Batches in the database
#'
#' @description \code{lcqc_db_batches()} lists the saved, saving and abandoned batches (the Batches page);
#' \code{lcqc_db_batch()} returns one batch with everything it recorded (design/phase3_certificates_spec.md 4.5).
#'
#' @param db An open database (\code{\link{lcqc_db_open}}).
#' @param lot A lot (id or lot number): batches for it, or that tested a column of it or of its child lots.
#' @param product A product (id or part number): batches for it, or that tested a column of it.
#' @param from,to A date range of the processing start (\code{Date} or \code{"YYYY-MM-DD"}, local days, both ends
#' included).
#' @param status One or more of \code{"saving"}, \code{"saved"}, \code{"abandoned"}.
#' @param id A batch: id, uid or \code{"B-000012"}.
#'
#' @return \code{lcqc_db_batches()}: a \code{data.frame}, newest first, with \code{number} (\code{"B-000012"}),
#' \code{batch_id}, \code{uid}, \code{status}, \code{started_at}, the method (\code{method_name}, \code{version_no}),
#' product, lot, instrument, test mix lot, \code{analyst}, the counts (\code{n_files}, \code{n_columns}, \code{n_pass},
#' \code{n_fail}, \code{n_incomplete}, \code{n_excluded}), \code{report_document_id}, \code{comment} (the reason of an
#' abandoned batch).
#'
#' \code{lcqc_db_batch()}: a \code{list} of class \code{lcqc_db_batch}: \code{run} (the batch, one row as above),
#' \code{items} (every file: \code{seq}, file name, raw SHA-256, Sample Name and ID, injection time, position,
#' \code{serial_text}, \code{serial_source}, \code{serial_candidates}, column, \code{group_id}, \code{injection_no},
#' \code{role}, \code{state}, \code{source}, \code{analysis_id}, \code{a_number}, \code{flags} and \code{acks} (JSON),
#' \code{reason}), \code{groups} (its replicate groups, with \code{g_number}, the serial, the current evaluation's
#' flags, acknowledgements and specification set), \code{analyses} (the analyses of its items, with \code{a_number},
#' serial, verdicts, \code{spec_source}), \code{spec_results} (the specification rows of the current evaluation of each
#' group and of each analysis not in a group: \code{eval_id}, \code{analysis_id}, \code{group_id}, \code{spec_id},
#' \code{value}, \code{value_printed}, \code{pass}, \code{problem}), \code{specs} (the specifications of the method
#' version, with peak names), \code{requests} (certificate requests whose basis is an analysis or group of the batch)
#' and \code{documents} (the batch report and the documents of its analyses).
#'
#' @seealso \code{\link{lcqc_db_batch_save}}, \code{\link{lcqc_batch_report}}
#' @export
lcqc_db_batches <- function(db, lot = NULL, product = NULL, from = NULL, to = NULL, status = NULL) {
  .lcqc_need_db()
  if (!is.null(status)) status <- match.arg(status, lcqc_db_codes()$batch_status, several.ok = TRUE)
  lcqc_db_read(db, function(con) {
    where <- character()
    params <- list()
    if (!is.null(lot)) {
      tree <- .lcqc_lot_tree(con, .lcqc_ref_id(con, lot, "lot", "lot_id", keycol = "lot_key", entity = "lot"))
      where <- c(where, paste0("(b.lot_id IN (", .lcqc_id_list(tree), ") OR EXISTS (SELECT 1 FROM batch_item bi
                                 JOIN lc_column c ON c.column_id = bi.column_id WHERE bi.batch_id = b.batch_id
                                 AND c.lot_id IN (", .lcqc_id_list(tree), ")))"))
    }
    if (!is.null(product)) {
      pid <- .lcqc_ref_id(con, product, "product", "product_id", keycol = "part_key", entity = "product")
      where <- c(where, "(b.product_id = ? OR EXISTS (SELECT 1 FROM batch_item bi JOIN lc_column c ON c.column_id = bi.column_id
                          WHERE bi.batch_id = b.batch_id AND c.product_id = ?))")
      params <- c(params, list(pid, pid))
    }
    if (!is.null(from)) { where <- c(where, "b.started_at >= ?"); params <- c(params, list(.lcqc_day_utc(from))) }
    if (!is.null(to)) { where <- c(where, "b.started_at < ?"); params <- c(params, list(.lcqc_day_utc(to, end = TRUE))) }
    if (!is.null(status)) {
      where <- c(where, paste0("b.status IN ", .lcqc_in(length(status))))
      params <- c(params, as.list(status))
    }
    sql <- paste(.lcqc_batch_select, if (length(where)) paste("WHERE", paste(where, collapse = " AND ")),
                 "ORDER BY b.started_at DESC, b.batch_id DESC")
    d <- if (length(params)) DBI::dbGetQuery(con, sql, params = params) else DBI::dbGetQuery(con, sql)
    cbind(number = .lcqc_b_number(d$batch_id), d, stringsAsFactors = FALSE)
  })
}

#' @rdname lcqc_db_batches
#' @export
lcqc_db_batch <- function(db, id) {
  .lcqc_need_db()
  out <- lcqc_db_read(db, function(con) {
    bid <- .lcqc_batch_ref(con, id)
    run <- DBI::dbGetQuery(con, paste(.lcqc_batch_select, "WHERE b.batch_id = ?"), params = list(bid))
    run <- cbind(number = .lcqc_b_number(run$batch_id), run, stringsAsFactors = FALSE)
    items <- DBI::dbGetQuery(con, "SELECT bi.*, c.serial, p.part_number, l.lot_number FROM batch_item bi
                                     LEFT JOIN lc_column c ON c.column_id = bi.column_id
                                     LEFT JOIN product p ON p.product_id = c.product_id LEFT JOIN lot l ON l.lot_id = c.lot_id
                                    WHERE bi.batch_id = ? ORDER BY bi.seq", params = list(bid))
    items$a_number <- .lcqc_a_number(items$analysis_id)
    items$g_number <- .lcqc_g_number(items$group_id)
    aids <- unique(stats::na.omit(items$analysis_id))
    analyses <- DBI::dbGetQuery(con, paste0(
      "SELECT a.analysis_id, a.uid, a.file_sha256, a.column_id, c.serial, a.batch_id, a.group_id, a.injection_no,
              a.method_version_id, a.eval_id, a.auto_verdict, a.verdict, a.verdict_source, a.retest_of, a.retest_reason,
              a.reprocess_of, a.saved_at, a.created_at, a.invalidated_at, a.origin,
              CASE WHEN a.eval_id IS NULL THEN NULL WHEN e.spec_json IS NULL THEN 'version' ELSE 'one_off' END AS spec_source,
              e.flags, e.acks
         FROM analysis a LEFT JOIN lc_column c ON c.column_id = a.column_id LEFT JOIN evaluation e ON e.eval_id = a.eval_id
        WHERE a.analysis_id IN (", .lcqc_id_list(aids), ") ORDER BY a.analysis_id"))
    analyses$a_number <- .lcqc_a_number(analyses$analysis_id)
    gids <- unique(stats::na.omit(items$group_id))
    groups <- DBI::dbGetQuery(con, paste0(
      "SELECT g.group_id, g.uid, g.column_id, c.serial, g.method_version_id, g.batch_id, g.n, g.members, g.stats_json,
              g.eval_id, g.auto_verdict, g.verdict, g.verdict_source, g.verdict_reason, g.invalidated_at, g.invalid_reason,
              CASE WHEN e.spec_json IS NULL THEN 'version' ELSE 'one_off' END AS spec_source, e.flags, e.acks
         FROM replicate_group g LEFT JOIN lc_column c ON c.column_id = g.column_id LEFT JOIN evaluation e ON e.eval_id = g.eval_id
        WHERE g.group_id IN (", .lcqc_id_list(gids), ") ORDER BY g.group_id"))
    groups$g_number <- .lcqc_g_number(groups$group_id)
    #the specification rows of each column's current evaluation (the group's, or the single analysis's)
    single <- analyses$eval_id[is.na(analyses$group_id) | !(analyses$group_id %in% gids)]
    sr_a <- DBI::dbGetQuery(con, paste0(
      "SELECT e.eval_id, e.analysis_id, NULL AS group_id, r.spec_id, r.value, r.value_printed, r.limit_lower, r.limit_upper,
              r.pass, r.problem FROM analysis_spec_result r JOIN evaluation e ON e.eval_id = r.eval_id
        WHERE r.eval_id IN (", .lcqc_id_list(single), ") ORDER BY e.eval_id, r.spec_id"))
    sr_g <- DBI::dbGetQuery(con, paste0(
      "SELECT e.eval_id, NULL AS analysis_id, e.group_id, r.spec_id, r.value, r.value_printed, r.limit_lower, r.limit_upper,
              r.pass, r.problem FROM replicate_spec_result r JOIN evaluation e ON e.eval_id = r.eval_id
        WHERE r.eval_id IN (", .lcqc_id_list(groups$eval_id), ") ORDER BY e.eval_id, r.spec_id"))
    spec_results <- rbind(sr_a, sr_g)
    specs <- DBI::dbGetQuery(con, "SELECT s.*, p1.name AS peak_name, p2.name AS peak2_name FROM method_spec s
                                     LEFT JOIN method_peak p1 ON p1.peak_id = s.peak_id
                                     LEFT JOIN method_peak p2 ON p2.peak_id = s.peak2_id
                                    WHERE s.version_id = ? ORDER BY s.seq, s.spec_id", params = list(run$method_version_id))
    uids <- c(analyses$uid, groups$uid)
    cols <- unique(stats::na.omit(items$column_id))
    requests <- if (length(cols) && length(uids)) {
      rq <- DBI::dbGetQuery(con, paste0("SELECT * FROM cert_request WHERE column_id IN (", .lcqc_id_list(cols), ")
                                          ORDER BY request_id"))
      rq[vapply(rq$basis_json, function(b) any(vapply(uids, function(u) grepl(u, b, fixed = TRUE), logical(1))), logical(1)), , drop = FALSE]
    } else DBI::dbGetQuery(con, "SELECT * FROM cert_request WHERE 0")
    documents <- DBI::dbGetQuery(con, paste0("SELECT * FROM document WHERE document_id = ? OR analysis_id IN (",
                                             .lcqc_id_list(aids), ") ORDER BY document_id"),
                                 params = list(.lcqc_num1(run$report_document_id)))
    list(run = run, items = items, groups = groups, analyses = analyses, spec_results = spec_results, specs = specs,
         requests = requests, documents = documents)
  })
  class(out) <- "lcqc_db_batch"
  out
}

#' @export
#' @noRd
print.lcqc_db_batch <- function(x, ...) {
  r <- x$run
  cat("<lcqc_db_batch> ", r$number, " (", r$status, "): ", r$n_files, " files, ", r$n_columns, " columns (", r$n_pass,
      " pass, ", r$n_fail, " fail, ", r$n_incomplete, " undecided), ", r$n_excluded, " excluded\n", sep = "")
  invisible(x)
}

#' @title Batch rows processed by hand
#'
#' @description The rows of a batch whose raw file was processed by hand and saved from the app as an analysis of
#' the row's column (design/phase3_certificates_spec.md 4.3): the save keeps that analysis for the row (batch item
#' \code{source = "app"}) instead of saving the batch's own result. The batch review shows them before saving
#' ("processed by hand: A-...").
#'
#' @param db An open database (\code{\link{lcqc_db_open}}).
#' @param batch A batch (\code{\link{lcqc_batch_run}}, \code{\link{lcqc_batch_load}}) or its working folder.
#'
#' @return A \code{data.frame} with one row per test row processed by hand: \code{seq} (the row), \code{serial},
#' \code{column_id}, \code{analysis_id} and \code{a_number} (the analysis saved by hand). No rows when there are none.
#' A row counts when its raw chromatogram is saved as a valid analysis of the row's column after the batch started
#' (\code{created_at}), outside any batch, and not used as such by another batch: the rule of
#' \code{\link{lcqc_db_batch_save}}.
#'
#' @seealso \code{\link{lcqc_db_batch_save}}
#' @export
lcqc_db_batch_hand_rows <- function(db, batch) {
  .lcqc_need_db()
  .lcqc_check_db(db)
  if (is.character(batch) && length(batch) == 1L) batch <- lcqc_batch_load(batch)
  if (!inherits(batch, "lcqc_batch")) stop("'batch' must be the result of lcqc_batch_run() or lcqc_batch_load(), or its folder.", call. = FALSE)
  pl <- batch$plan
  out <- data.frame(seq = integer(), serial = character(), column_id = numeric(), analysis_id = numeric(),
                    a_number = character(), stringsAsFactors = FALSE)
  rows <- which(pl$role %in% "test")
  if (!length(rows)) return(out)
  lcqc_db_read(db, function(con) {
    br <- DBI::dbGetQuery(con, "SELECT batch_id FROM batch_run WHERE uid = ?", params = list(.lcqc_txt1(batch$uid) %|na|% ""))
    bid_now <- if (nrow(br)) as.numeric(br$batch_id[1]) else -1
    for (i in rows) {
      col <- .lcqc_num1(pl$column_id[i])
      h <- .lcqc_batch_hand_con(con, pl$sha256[i], col, batch$started_at, bid_now)
      if (is.na(h)) next
      out[nrow(out) + 1L, ] <- list(as.integer(pl$seq[i]), .lcqc_txt1(pl$serial[i]), col, h, .lcqc_a_number(h))
    }
    out
  })
}
