#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#DATABASE MAINTENANCE: integrity checks (check framework), snapshots, backups, restore and move of the LCQC database
#(sections 2.3 and 3.5 of design/phase2_database_spec.md).
#
#Check framework. .lcqc_db_checks is a named list: check name -> the check function, or the NAME of a function in the
#lcqc namespace. Names are resolved when lcqc_db_check() runs, so a check function can live in any file (files are
#collated alphabetically: R/db_archive.R is sourced before this one). WP1 provides sqlite, chain, records and
#backups; WP2 provides archive and summaries by defining
#  .lcqc_db_check_archive   <- function(db, scope, progress) ...
#  .lcqc_db_check_summaries <- function(db, scope, progress) ...
#A check whose function does not exist is skipped. Each check function:
#  * gets db (an lcqc_db object), scope ("quick", "full" or "deep") and progress (NULL or function(value, detail),
#    value in 0..1 within this check; call .lcqc_db_progress(progress, value, detail));
#  * does its own reads (lcqc_db_read) and never writes (lcqc_db_check() logs one event for the whole run);
#  * returns .lcqc_db_problems(check, severity, object, detail): a data.frame with the character columns check,
#    severity ('error', 'warning' or 'info'), object (what the problem is about, e.g. 'event 12', 'analysis 7',
#    a file path; NA when general) and detail (English text). Zero rows: no problem.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#Registered checks, run in this order.
.lcqc_db_checks <- list(sqlite = ".lcqc_db_check_sqlite", chain = ".lcqc_db_check_chain",
                        records = ".lcqc_db_check_records", groups = ".lcqc_db_check_groups",
                        certificates = ".lcqc_db_check_certificates", archive = ".lcqc_db_check_archive",
                        summaries = ".lcqc_db_check_summaries", backups = ".lcqc_db_check_backups")

#The problem table of a check (vectorised; zero rows when called without arguments).
.lcqc_db_problems <- function(check = character(), severity = character(), object = character(),
                              detail = character()) {
  n <- max(length(check), length(severity), length(object), length(detail))
  if (n == 0L) {
    return(data.frame(check = character(), severity = character(), object = character(), detail = character(),
                      stringsAsFactors = FALSE))
  }
  rep_n <- function(x) if (!length(x)) rep(NA_character_, n) else rep_len(as.character(x), n)
  data.frame(check = rep_n(check), severity = rep_n(severity), object = rep_n(object), detail = rep_n(detail),
             stringsAsFactors = FALSE)
}

#Report progress (never fails).
.lcqc_db_progress <- function(progress, value, detail = NULL) {
  if (is.function(progress)) try(progress(value, detail), silent = TRUE)
  invisible(NULL)
}

#Resolve the registered check functions: a named list of functions (missing ones dropped).
.lcqc_db_check_funs <- function(checks = .lcqc_db_checks) {
  ns <- asNamespace("lcqc")
  out <- lapply(checks, function(f) {
    if (is.function(f)) f else if (is.character(f) && length(f) == 1L) get0(f, envir = ns, mode = "function") else NULL
  })
  out[!vapply(out, is.null, logical(1))]
}

#' @title Check the integrity of an LCQC database
#'
#' @description Runs the integrity checks of the database and its archive, and records the run in the database's
#' history.
#'
#' @param db An open database (\code{\link{lcqc_db_open}}).
#' @param scope \code{"quick"} (default), \code{"full"} or \code{"deep"} (see \strong{Details}).
#' @param progress \code{NULL}, or a \code{function(value, detail)} called with the fraction done (0 to 1) and a short
#' English description, for example to drive a progress bar.
#'
#' @return A \code{list} with \code{scope}, \code{at} (UTC time), \code{summary} (a \code{data.frame} with one row per
#' check: \code{check}, \code{status} (\code{"ok"}, \code{"problems"} or \code{"failed"}), \code{n_errors},
#' \code{n_warnings}, \code{n_info} and \code{seconds}), \code{problems} (a \code{data.frame} with the columns
#' \code{check}, \code{severity} (\code{"error"}, \code{"warning"} or \code{"info"}), \code{object} and
#' \code{detail}) and \code{logged} (\code{TRUE} when the run was recorded as an event).
#'
#' @details The checks are \code{sqlite} (SQLite's own \code{quick_check}, or \code{integrity_check} from
#' \code{"full"} on; foreign keys; journal mode; schema version), \code{chain} (the hash chain of the history: the last
#' 100 events in a quick check, all of them from \code{"full"} on), \code{records} (from \code{"full"} on: every
#' analysis record hash, the results SHA-256 of every evaluation recomputed from its rows, and the shipping records
#' of every column), \code{groups} (from \code{"full"} on: the record hash of every replicate group and the results
#' SHA-256 of its evaluations), \code{certificates} (LCQC 1.4.0: pending requests older than 30 days as a reminder,
#' every certificate payload against its hash and verification code (the 50 newest in a quick check), reserved
#' numbers neither issued, pending nor lapsed, renditions missing from the archive records, certificates whose basis
#' changed after issue; \code{"deep"}: a sample of renditions drawn again from the stored payload),
#' \code{archive} (archived files: present, unchanged,
#' orphans) and \code{summaries} (\code{"deep"}: the stored results are extracted again from every archived analysis),
#' and \code{backups} (age of the last snapshot, second backup target). A check that cannot run is reported as a
#' problem of that check; the others still run. On a database made by a newer LCQC (schema above this LCQC's) the
#' record hashes are not checked: \code{records} and \code{groups} report the note "made by a newer LCQC: not checked"
#' instead; analyses saved in a later file format are listed in one such note of \code{summaries}, not reported as
#' unreadable.
#'
#' Unless the database is open read-only, the run writes one event (\code{database}/\code{check}) with the counts and
#' the list of problems, and updates \code{last_check}, \code{last_check_scope} and \code{last_check_problems} in the
#' database's \code{meta} table.
#'
#' @seealso \code{\link{lcqc_db_backup}}
#' @export
lcqc_db_check <- function(db, scope = c("quick", "full", "deep"), progress = NULL) {
  .lcqc_need_db()
  .lcqc_check_db(db)
  scope <- match.arg(scope)
  funs <- .lcqc_db_check_funs()
  n <- length(funs)
  summary <- data.frame(check = character(), status = character(), n_errors = integer(), n_warnings = integer(),
                        n_info = integer(), seconds = numeric(), stringsAsFactors = FALSE)
  problems <- .lcqc_db_problems()
  for (i in seq_len(n)) {
    nm <- names(funs)[i]
    .lcqc_db_progress(progress, (i - 1) / n, paste("check:", nm))
    sub <- function(value, detail = NULL) .lcqc_db_progress(progress, (i - 1 + min(max(value, 0), 1)) / n, detail)
    t0 <- Sys.time()
    failed <- FALSE
    p <- tryCatch(funs[[i]](db, scope, sub), error = function(e) {
      failed <<- TRUE
      .lcqc_db_problems(nm, "error", NA, paste("The check could not run:", conditionMessage(e)))
    })
    if (!is.data.frame(p)) p <- .lcqc_db_problems()
    p <- .lcqc_db_problems(if (nrow(p)) ifelse(is.na(p$check), nm, p$check) else character(), p$severity, p$object,
                           p$detail)
    problems <- rbind(problems, p)
    summary[nrow(summary) + 1L, ] <- list(nm, if (failed) "failed" else if (any(p$severity %in% c("error", "warning")))
                                            "problems" else "ok", sum(p$severity == "error"),
                                          sum(p$severity == "warning"), sum(p$severity == "info"),
                                          round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 3))
  }
  .lcqc_db_progress(progress, 1, "done")
  at <- lcqc_now_utc()
  logged <- FALSE
  if (!isTRUE(db$readonly)) {
    logged <- tryCatch({
      n_bad <- sum(problems$severity %in% c("error", "warning"))
      lcqc_db_write(db, function(con, ctx) {
        for (kv in list(c("last_check", ctx$at), c("last_check_scope", scope), c("last_check_problems", n_bad))) {
          .lcqc_db_meta_set(con, kv[1], kv[2])
        }
        .lcqc_db_log(con, ctx, "database", NULL, "check",
                     detail = list(scope = scope, n_errors = sum(problems$severity == "error"),
                                   n_warnings = sum(problems$severity == "warning"),
                                   checks = summary,
                                   problems = utils::head(problems, 500L)))
      })
      TRUE
    }, error = function(e) FALSE)
  }
  list(scope = scope, at = at, summary = summary, problems = problems, logged = logged)
}

#Set one meta value inside a write transaction (insert or replace). NULL / NA deletes the key.
.lcqc_db_meta_set <- function(con, key, value) {
  if (is.null(value) || (length(value) == 1L && is.na(value))) {
    DBI::dbExecute(con, "DELETE FROM meta WHERE key = ?", params = list(key))
  } else {
    DBI::dbExecute(con, "INSERT INTO meta (key, value) VALUES (?, ?) ON CONFLICT(key) DO UPDATE SET value = excluded.value",
                   params = list(key, enc2utf8(as.character(value))))
  }
  invisible(NULL)
}
.lcqc_db_meta_get <- function(con, key) {
  v <- DBI::dbGetQuery(con, "SELECT value FROM meta WHERE key = ?", params = list(key))$value
  if (length(v)) v else NA_character_
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#The checks of WP1
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#sqlite: quick_check (quick) or integrity_check (full, deep); foreign keys; journal mode; application id; schema.
.lcqc_db_check_sqlite <- function(db, scope, progress = NULL) {
  lcqc_db_read(db, function(con) {
    p <- .lcqc_db_problems()
    add <- function(sev, obj, det) p <<- rbind(p, .lcqc_db_problems("sqlite", sev, obj, det))
    res <- DBI::dbGetQuery(con, if (scope == "quick") "PRAGMA quick_check" else "PRAGMA integrity_check")[[1]]
    if (!identical(res, "ok")) for (r in utils::head(res, 100L)) add("error", "database file", r)
    progress(0.6, "foreign keys")
    fk <- DBI::dbGetQuery(con, "PRAGMA foreign_key_check")
    if (nrow(fk)) {
      for (i in seq_len(min(nrow(fk), 100L))) {
        add("error", paste(fk$table[i], fk$rowid[i]), paste0("refers to a missing row of ", fk$parent[i]))
      }
    }
    info <- DBI::dbGetQuery(con, "SELECT (SELECT journal_mode FROM pragma_journal_mode) AS jm,
                                         (SELECT application_id FROM pragma_application_id) AS app,
                                         (SELECT user_version FROM pragma_user_version) AS uv,
                                         (SELECT MAX(version) FROM schema_version) AS sv")
    if (!identical(tolower(info$jm), "delete")) {
      add("warning", "journal_mode", paste0("journal mode is '", info$jm, "', not 'delete' (rollback journal)"))
    }
    if (!isTRUE(info$app == .lcqc_db_application_id)) add("error", "application_id", "not an LCQC database id")
    if (!isTRUE(as.integer(info$uv) == as.integer(info$sv))) {
      add("error", "user_version", paste0("user_version ", info$uv, " differs from the last migration ", info$sv))
    }
    p
  })
}

#chain: the hash chain of the event table (quick: the last 100 events).
.lcqc_db_check_chain <- function(db, scope, progress = NULL) {
  bad <- lcqc_db_read(db, function(con) .lcqc_db_chain_verify(con, last = if (scope == "quick") 100L else NULL))
  if (!nrow(bad)) return(.lcqc_db_problems())
  .lcqc_db_problems("chain", "error", paste("event", bad$event_id), bad$problem)
}

#What the record checks say when the database was made by a newer LCQC (schema above LCQC_DB_SCHEMA): its records may
#carry manifest versions this LCQC does not know, so their hashes are not checked rather than reported as altered
#(Phase 3 WP0, spec 1.6, critique F17).
.lcqc_db_newer_records <- "made by a newer LCQC: not checked"

#The evaluations (Phase 3, schema 2 on) whose stored results_sha256 no longer matches their rows: the SHA-256 is
#recomputed (.lcqc_eval_results_sha256) from the identification rows (analysis_ident, method peaks by uid) and the
#specification rows (analysis_spec_result or replicate_spec_result, specifications by uid) of every evaluation of an
#analysis (kind "analysis") or of a replicate group (kind "group"). The record and group hashes only cover the stored
#results_sha256 text, so a row changed or added outside LCQC is found here only (review of WP1, finding 6). Inside a
#read transaction. Returns the eval_id values that do not match (and those whose stored value is missing).
.lcqc_db_eval_hash_bad <- function(con, kind = c("analysis", "group")) {
  kind <- match.arg(kind)
  key <- if (kind == "group") "group_id" else "analysis_id"
  tab <- if (kind == "group") "replicate_spec_result" else "analysis_spec_result"
  ev <- DBI::dbGetQuery(con, sprintf("SELECT eval_id, results_sha256, spec_json, flag_detail FROM evaluation
                                       WHERE %s IS NOT NULL ORDER BY eval_id", key))
  if (!nrow(ev)) return(numeric())
  id <- if (kind == "group") NULL else
    DBI::dbGetQuery(con, "SELECT i.eval_id, i.peak_id, mp.uid, i.peak_no, i.n_candidates, i.flag
                            FROM analysis_ident i JOIN evaluation e ON e.eval_id = i.eval_id
                            LEFT JOIN method_peak mp ON mp.peak_id = i.peak_id
                           WHERE e.analysis_id IS NOT NULL")
  sp <- DBI::dbGetQuery(con, sprintf("SELECT r.eval_id, r.spec_id, s.uid AS spec_uid, r.value, r.value_printed,
                                             r.limit_lower, r.limit_upper, r.pass, r.problem, r.detail
                                        FROM %s r JOIN evaluation e ON e.eval_id = r.eval_id
                                        LEFT JOIN method_spec s ON s.spec_id = r.spec_id
                                       WHERE e.%s IS NOT NULL", tab, key))
  ids <- if (is.null(id)) list() else split(id, id$eval_id)
  sps <- split(sp, sp$eval_id)
  #a one-off evaluation also hashes the specification set it applied (Q11); an edited analysis its flag detail (PE4)
  h <- vapply(seq_len(nrow(ev)), function(i) {
    e <- as.character(ev$eval_id[i])
    .lcqc_eval_results_sha256(ids[[e]], sps[[e]], ev$spec_json[i], ev$flag_detail[i])
  }, character(1))
  ev$eval_id[is.na(ev$results_sha256) | h != ev$results_sha256]
}

#records (full, deep): every analysis.record_sha256 against its manifest (by the analysis's manifest version);
#shipments against the column mirror. The record hashes are skipped on a database of a newer schema. Per analysis:
#an unknown manifest version is reported for that analysis and the others are still checked; a version-1 record with a
#version-2 field set (which no hash covers, since LCQC moves a record to version 2 when it writes one) is reported as
#changed outside LCQC.
.lcqc_db_check_records <- function(db, scope, progress = NULL) {
  if (scope == "quick") return(.lcqc_db_problems())
  lcqc_db_read(db, function(con) {
    DBI::dbExecute(con, "BEGIN")
    on.exit(try(DBI::dbExecute(con, "COMMIT"), silent = TRUE), add = TRUE)
    p <- .lcqc_db_problems()
    newer <- isTRUE(.lcqc_con_schema(con) > LCQC_DB_SCHEMA)
    rows <- if (newer) data.frame() else .lcqc_manifest_rows(con)
    if (newer) p <- rbind(p, .lcqc_db_problems("records", "info", "record hashes", .lcqc_db_newer_records))
    stored <- DBI::dbGetQuery(con, "SELECT analysis_id, record_sha256 FROM analysis ORDER BY analysis_id")
    if (nrow(rows)) {
      unknown <- rep(NA_character_, nrow(rows))
      json <- vapply(seq_len(nrow(rows)), function(i) {
        tryCatch(.lcqc_manifest_json(rows[i, , drop = FALSE]), lcqc_db_manifest_version = function(e) {
          unknown[i] <<- conditionMessage(e)
          NA_character_
        })
      }, character(1))
      ok <- !is.na(json)
      h <- rep(NA_character_, nrow(rows))
      if (any(ok)) h[ok] <- lcqc_sha256(text = json[ok])
      st <- stored$record_sha256[match(rows$analysis_id, stored$analysis_id)]
      bad <- which(ok & h != st)
      if (length(bad)) {
        p <- rbind(p, .lcqc_db_problems("records", "error", paste("analysis", rows$analysis_id[bad]),
                                        "record_sha256 does not match the record (changed outside LCQC)"))
      }
      if (any(!ok)) {
        p <- rbind(p, .lcqc_db_problems("records", "error", paste("analysis", rows$analysis_id[!ok]),
                                        paste(unknown[!ok], "Its record hash cannot be checked.")))
      }
      v2cols <- intersect(.lcqc_manifest_v2_only, names(rows))
      if (length(v2cols)) {
        v1 <- suppressWarnings(as.integer(rows$manifest_version)) %in% 1L
        set <- Reduce(`|`, lapply(v2cols, function(k) !is.na(rows[[k]])))
        odd <- which(ok & v1 & set)
        if (length(odd)) {
          what <- vapply(odd, function(i) paste(v2cols[!is.na(unlist(rows[i, v2cols]))], collapse = ", "), "")
          p <- rbind(p, .lcqc_db_problems("records", "error", paste("analysis", rows$analysis_id[odd]),
                                          paste0("a version-1 record with version-2 fields set (", what,
                                                 "): changed outside LCQC")))
        }
      }
    }
    #the evaluations of the analyses (schema 2 on): results_sha256 recomputed from their rows
    if (!newer && isTRUE(.lcqc_con_schema(con) >= 2L)) {
      progress(0.5, "evaluations")
      bad_ev <- .lcqc_db_eval_hash_bad(con, "analysis")
      if (length(bad_ev)) {
        p <- rbind(p, .lcqc_db_problems("records", "error", paste("evaluation", bad_ev),
                                        paste("results_sha256 does not match its identification and specification",
                                              "rows (changed outside LCQC)")))
      }
    }
    progress(0.7, "shipments")
    ship <- DBI::dbGetQuery(con, "
      SELECT c.column_id, c.serial, c.status, c.order_ref, c.shipped_on,
             (SELECT COUNT(*) FROM shipment s WHERE s.column_id = c.column_id
                AND s.returned_on IS NULL AND s.undone_at IS NULL) AS n_open,
             (SELECT s.order_ref FROM shipment s WHERE s.column_id = c.column_id
                AND s.returned_on IS NULL AND s.undone_at IS NULL) AS open_ref
        FROM lc_column c
       WHERE c.status = 'shipped' OR c.order_ref IS NOT NULL
          OR EXISTS (SELECT 1 FROM shipment s WHERE s.column_id = c.column_id
                       AND s.returned_on IS NULL AND s.undone_at IS NULL)")
    for (i in seq_len(nrow(ship))) {
      r <- ship[i, ]
      obj <- paste("column", r$serial)
      if (r$status == "shipped" && r$n_open == 0) {
        #legacy imports may be shipped without a known order
        if (!is.na(r$order_ref)) p <- rbind(p, .lcqc_db_problems("records", "warning", obj,
                                                                 "shipped, but no open shipment row"))
      } else if (r$status != "shipped" && r$n_open > 0) {
        p <- rbind(p, .lcqc_db_problems("records", "error", obj, paste0("status ", r$status, " with an open shipment")))
      } else if (r$n_open > 0 && !identical(r$order_ref, r$open_ref)) {
        p <- rbind(p, .lcqc_db_problems("records", "warning", obj, "order reference differs from the open shipment"))
      }
    }
    p
  })
}

#groups (full, deep): every replicate_group.record_sha256 against its manifest (Phase 3, spec 1.5). Nothing to check
#on a schema-1 database; skipped, like the analysis records, on a database of a newer schema.
.lcqc_db_check_groups <- function(db, scope, progress = NULL) {
  if (scope == "quick") return(.lcqc_db_problems())
  lcqc_db_read(db, function(con) {
    sv <- .lcqc_con_schema(con)
    if (isTRUE(sv > LCQC_DB_SCHEMA)) {
      return(.lcqc_db_problems("groups", "info", "record hashes", .lcqc_db_newer_records))
    }
    if (!isTRUE(sv >= 2L)) return(.lcqc_db_problems())
    DBI::dbExecute(con, "BEGIN")
    on.exit(try(DBI::dbExecute(con, "COMMIT"), silent = TRUE), add = TRUE)
    rows <- .lcqc_group_manifest_rows(con)
    if (!nrow(rows)) return(.lcqc_db_problems())
    stored <- DBI::dbGetQuery(con, "SELECT group_id, record_sha256 FROM replicate_group")
    h <- lcqc_sha256(text = vapply(seq_len(nrow(rows)), function(i) .lcqc_group_manifest_json(rows[i, , drop = FALSE]),
                                   character(1)))
    bad <- which(h != stored$record_sha256[match(rows$group_id, stored$group_id)])
    p <- .lcqc_db_problems()
    if (length(bad)) {
      p <- rbind(p, .lcqc_db_problems("groups", "error", paste("replicate group", rows$group_id[bad]),
                                      "record_sha256 does not match the record (changed outside LCQC)"))
    }
    #the evaluations of the groups: results_sha256 recomputed from their specification rows
    bad_ev <- .lcqc_db_eval_hash_bad(con, "group")
    if (length(bad_ev)) {
      p <- rbind(p, .lcqc_db_problems("groups", "error", paste("evaluation", bad_ev),
                                      "results_sha256 does not match its specification rows (changed outside LCQC)"))
    }
    p
  })
}

#backups: age of the last daily snapshot, second backup target (quick and full).
.lcqc_db_check_backups <- function(db, scope, progress = NULL) {
  m <- lcqc_db_read(db, function(con) {
    x <- DBI::dbGetQuery(con, "SELECT key, value FROM meta")
    stats::setNames(as.list(x$value), x$key)
  })
  p <- .lcqc_db_problems()
  last <- suppressWarnings(as.Date(m$last_snapshot %||% NA_character_))
  if (is.na(last)) {
    p <- rbind(p, .lcqc_db_problems("backups", "warning", "snapshot", "no daily snapshot has been made yet"))
  } else if (as.numeric(Sys.Date() - last) > 2) {
    p <- rbind(p, .lcqc_db_problems("backups", "warning", "snapshot",
                                    paste0("the last daily snapshot is from ", format(last))))
  }
  if (!is.na(last)) {
    f <- file.path(db$backups, paste0("lcqc-", format(last), ".sqlite"))
    if (!file.exists(f)) p <- rbind(p, .lcqc_db_problems("backups", "warning", f, "the last snapshot file is missing"))
  }
  lock <- suppressWarnings(as.numeric(m$last_snapshot_lock_ms %||% NA))
  if (!is.na(lock) && lock > 3000) {
    p <- rbind(p, .lcqc_db_problems("backups", "info", "snapshot",
                                    paste0("the snapshot held the database for ", round(lock / 1000, 1), " s; a ",
                                           "scheduled task on the file server is recommended")))
  }
  target <- m$backup_target %||% NA_character_
  if ((is.na(target) || !nzchar(target)) && !identical(m$it_backup, "1")) {
    p <- rbind(p, .lcqc_db_problems("backups", "info", "backup_target",
                                    "no second backup target is set and IT backup is not confirmed"))
  }
  p
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Snapshots (3.5)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#UTC time stamp for file names.
.lcqc_stamp <- function(time = Sys.time()) format(time, "%Y%m%dT%H%M%SZ", tz = "UTC")

#Copy a file to dest through dest.part and an atomic rename; verify the SHA-256 when given. Returns TRUE.
.lcqc_db_put_file <- function(src, dest, sha256 = NULL) {
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  part <- paste0(dest, ".part")
  unlink(part)
  if (!file.copy(src, part, overwrite = TRUE)) stop("Cannot copy ", src, " to ", dirname(dest), call. = FALSE)
  if (!is.null(sha256) && !identical(lcqc_sha256(part), sha256)) {
    unlink(part)
    stop("The copy of ", basename(src), " differs from the original (SHA-256).", call. = FALSE)
  }
  if (file.exists(dest)) unlink(dest)
  if (!file.rename(part, dest)) {
    unlink(part)
    stop("Cannot rename the copy to ", dest, call. = FALSE)
  }
  TRUE
}

#Wait for a quiet moment: change_seq unchanged for quiet_s seconds, polled every poll_s, at most max_wait_s.
#Returns TRUE when quiet, FALSE when the wait ran out. The clock and sleep are mockable (.lcqc_db_time,
#.lcqc_db_sleep).
.lcqc_db_wait_quiet <- function(db, quiet_s, max_wait_s = 900, poll_s = 10) {
  if (!is.numeric(quiet_s) || is.na(quiet_s) || quiet_s <= 0) return(TRUE)
  start <- .lcqc_db_time()
  last <- tryCatch(lcqc_db_change_seq(db), error = function(e) NA)
  quiet_since <- start
  repeat {
    now <- .lcqc_db_time()
    if (as.numeric(difftime(now, quiet_since, units = "secs")) >= quiet_s) return(TRUE)
    if (as.numeric(difftime(now, start, units = "secs")) >= max_wait_s) return(FALSE)
    .lcqc_db_sleep(poll_s)
    s <- tryCatch(lcqc_db_change_seq(db), error = function(e) NA)
    if (!identical(s, last)) {
      last <- s
      quiet_since <- .lcqc_db_time()
    }
  }
}

#A consistent copy of the database file (3.5): wait for a quiet moment, then copy the file while holding a SHARED
#lock (BEGIN + a read: no writer can commit meanwhile), or with sqliteCopyDatabase() above 1 GiB (Windows refuses
#to read the lock bytes at 1 GiB). integrity_check and SHA-256 run on the local copy, without a lock, and the copy
#goes to dest through dest.part and a rename. Returns list(file, sha256, lock_ms, size, change_seq, waited).
.lcqc_db_snapshot <- function(db, dest, quiet_s = getOption("lcqc.db_snapshot_quiet_s", 30), max_wait_s = 900) {
  .lcqc_need_db()
  .lcqc_check_db(db)
  quiet <- .lcqc_db_wait_quiet(db, quiet_s, max_wait_s)
  tmp <- tempfile("lcqcsnap", fileext = ".sqlite")
  on.exit(unlink(c(tmp, paste0(tmp, "-journal"))), add = TRUE)
  big <- isTRUE(file.size(db$path) > 2^30)
  copy <- lcqc_db_read(db, function(con) {
    t0 <- Sys.time()
    DBI::dbExecute(con, "BEGIN")
    seq <- DBI::dbGetQuery(con, "SELECT value FROM meta WHERE key = 'change_seq'")$value
    ok <- if (big) {
      to <- DBI::dbConnect(RSQLite::SQLite(), tmp)
      r <- tryCatch({
        RSQLite::sqliteCopyDatabase(con, to)
        TRUE
      }, error = function(e) e)
      DBI::dbDisconnect(to)
      r
    } else {
      file.copy(db$path, tmp, overwrite = TRUE)
    }
    DBI::dbExecute(con, "COMMIT")
    lock_ms <- round(as.numeric(difftime(Sys.time(), t0, units = "secs")) * 1000)
    if (!isTRUE(ok)) stop("The database file could not be copied", if (inherits(ok, "condition"))
      paste(":", conditionMessage(ok)), ".", call. = FALSE)
    list(lock_ms = lock_ms, change_seq = as.numeric(seq))
  })
  chk <- .lcqc_db_with_con(tmp, rw = FALSE, function(con) DBI::dbGetQuery(con, "PRAGMA integrity_check")[[1]])
  if (!identical(chk, "ok")) {
    .lcqc_abort("lcqc_db_corrupt", paste0("The snapshot fails SQLite's integrity check: ",
                                          paste(utils::head(chk, 3L), collapse = "; ")), path = db$path)
  }
  sha <- lcqc_sha256(tmp)
  .lcqc_db_put_file(tmp, dest, sha)
  list(file = .lcqc_db_norm_path(dest), sha256 = sha, lock_ms = copy$lock_ms, size = file.size(dest),
       change_seq = copy$change_seq, waited = !isTRUE(quiet) || quiet_s > 0)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Backups (3.5)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#Rows of archive_file of a database file (a path; read-only connection).
.lcqc_db_archive_rows <- function(path) {
  .lcqc_db_with_con(path, rw = FALSE, function(con) {
    DBI::dbGetQuery(con, "SELECT sha256, kind, rel_path, size_bytes FROM archive_file ORDER BY rel_path")
  })
}

#Copy archive files (rows of archive_file) from the first source folder that has each of them into dest_root,
#verifying every copy by its SHA-256. Files already in dest_root are kept (archive files never change); with
#verify_existing = TRUE they are hashed and a different one is reported. Returns list(n, copied, bytes, missing,
#mismatch).
.lcqc_db_copy_archive <- function(rows, sources, dest_root, verify_existing = FALSE, progress = NULL) {
  copied <- 0L
  bytes <- 0
  missing <- character()
  mismatch <- character()
  sources <- unique(sources[!is.na(sources) & dir.exists(sources)])
  for (i in seq_len(nrow(rows))) {
    rel <- rows$rel_path[i]
    dest <- file.path(dest_root, rel)
    if (file.exists(dest)) {
      if (verify_existing && !identical(lcqc_sha256(dest), rows$sha256[i])) mismatch <- c(mismatch, rel)
      next
    }
    src <- NA_character_
    for (s in sources) {
      f <- file.path(s, rel)
      if (file.exists(f)) {
        src <- f
        break
      }
    }
    if (is.na(src)) {
      missing <- c(missing, rel)
      next
    }
    ok <- tryCatch(.lcqc_db_put_file(src, dest, rows$sha256[i]), error = function(e) FALSE)
    if (isTRUE(ok)) {
      Sys.chmod(dest, "0444")
      copied <- copied + 1L
      bytes <- bytes + file.size(dest)
    } else {
      mismatch <- c(mismatch, rel)
    }
    if (i %% 50L == 0L) .lcqc_db_progress(progress, i / nrow(rows), "archive")
  }
  list(n = nrow(rows), copied = copied, bytes = bytes, missing = missing, mismatch = mismatch)
}

#Daily snapshot files to delete: keep the newest keep_days files and the first file of each of the last keep_months
#calendar months. Other files in the folder (before-schema-*, external backups) are never touched.
.lcqc_db_backup_prune <- function(dir, today = Sys.Date(), keep_days = getOption("lcqc.db_backup_keep_days", 14L),
                                  keep_months = getOption("lcqc.db_backup_keep_months", 12L), delete = TRUE) {
  f <- list.files(dir, pattern = "^lcqc-[0-9]{4}-[0-9]{2}-[0-9]{2}\\.sqlite$")
  if (!length(f)) return(character())
  d <- as.Date(substr(f, 6L, 15L))
  o <- order(d, decreasing = TRUE)
  f <- f[o]
  d <- d[o]
  keep <- seq_along(f) <= keep_days
  month <- format(d, "%Y-%m")
  first_month <- seq(as.Date(format(today, "%Y-%m-01")), by = "-1 month", length.out = keep_months)
  for (m in format(first_month, "%Y-%m")) {
    k <- which(month == m)
    if (length(k)) keep[k[which.min(d[k])]] <- TRUE
  }
  gone <- f[!keep]
  if (delete && length(gone)) unlink(file.path(dir, gone))
  gone
}

#' @title Back up an LCQC database
#'
#' @description Makes a consistent snapshot of the database file, either into the database's own backup folder or,
#' with \code{target}, onto another disk or server together with a copy of the archive.
#'
#' @param db An open database (\code{\link{lcqc_db_open}}).
#' @param target \code{NULL} (default) for the daily snapshot \code{lcqc-YYYY-MM-DD.sqlite} in the folder
#' \code{lcqc-backups} next to the database (replacing one made earlier on the same day), or a folder on another disk
#' or server (a UNC path such as \code{"\\\\\\\\backup-srv\\\\LCQC"} is preferred).
#' @param archive With a \code{target}: \code{TRUE} (default) to mirror the archive as well.
#'
#' @return Invisibly, a \code{list} with \code{file} (the snapshot), \code{sha256}, \code{lock_ms} (how long the
#' database was held), \code{size}, \code{archive} (with a target: \code{n}, \code{copied}, \code{bytes},
#' \code{missing}, \code{mismatch}), \code{manifest} (with a target: the manifest file) and \code{check} (the quick
#' check run after the backup, see \code{\link{lcqc_db_check}}).
#'
#' @details The snapshot waits for a quiet moment (no change for 30 seconds, option
#' \code{lcqc.db_snapshot_quiet_s}; at most 15 minutes), then copies the database file while holding a shared lock:
#' other computers can read meanwhile, and a computer that saves waits until the copy is done (the time is measured,
#' stored in \code{meta.last_snapshot_lock_ms} and shown on the Settings page). The copy passes SQLite's integrity
#' check before it is kept.
#'
#' With a \code{target}, the snapshot goes to \code{<target>/db/lcqc-<UTC time>.sqlite}, the archive to
#' \code{<target>/archive} (only files not yet there are copied, each verified by its SHA-256; nothing is ever
#' deleted) and a manifest \code{<target>/db/lcqc-<UTC time>.manifest.json} lists the database identity and name,
#' schema, LCQC version, snapshot SHA-256, archive file count and size, the hash of the last event, who, which computer
#' and when. Such a backup can be run by a scheduled task on the file server, e.g.
#' \code{Rscript -e "lcqc::lcqc_db_backup(lcqc::lcqc_db_open('D:/QC/LCQC/lcqc.sqlite'), 'E:/LCQC-backup')"}.
#'
#' Unless the database is read-only, the backup is recorded as an event (\code{database}/\code{backup}) and a quick
#' check follows.
#'
#' @seealso \code{\link{lcqc_db_restore}}, \code{\link{lcqc_db_check}}
#' @export
lcqc_db_backup <- function(db, target = NULL, archive = TRUE) {
  .lcqc_need_db()
  .lcqc_check_db(db)
  external <- !is.null(target) && length(target) == 1L && !is.na(target) && nzchar(target)
  if (external) {
    target <- gsub("\\\\", "/", enc2utf8(target))
    stamp <- .lcqc_stamp()
    dest <- file.path(target, "db", paste0("lcqc-", stamp, ".sqlite"))
  } else {
    dest <- file.path(db$backups, paste0("lcqc-", format(Sys.Date()), ".sqlite"))
  }
  snap <- .lcqc_db_snapshot(db, dest)
  out <- c(snap, list(archive = NULL, manifest = NULL, check = NULL))
  if (external) {
    rows <- .lcqc_db_archive_rows(snap$file)
    if (isTRUE(archive)) out$archive <- .lcqc_db_copy_archive(rows, db$archive, file.path(target, "archive"))
    last <- .lcqc_db_with_con(snap$file, rw = FALSE, function(con) {
      DBI::dbGetQuery(con, "SELECT event_id, hash FROM event ORDER BY event_id DESC LIMIT 1")
    })
    man <- list(db_uid = db$uid, db_name = db$name, schema = db$schema, lcqc_version = .lcqc_version(),
                snapshot = basename(snap$file), snapshot_sha256 = snap$sha256, snapshot_bytes = snap$size,
                change_seq = snap$change_seq, archive_files = nrow(rows), archive_bytes = sum(rows$size_bytes),
                archive_copied = if (is.null(out$archive)) 0L else out$archive$copied,
                archive_missing = if (is.null(out$archive)) list() else as.list(out$archive$missing),
                last_event_id = if (nrow(last)) last$event_id else NA, last_event_hash = if (nrow(last)) last$hash else NA,
                by = db$actor$login, computer = .lcqc_computer(), at = lcqc_now_utc())
    out$manifest <- sub("\\.sqlite$", ".manifest.json", snap$file)
    writeLines(enc2utf8(.lcqc_json(man)), out$manifest, useBytes = TRUE)
  }
  if (!isTRUE(db$readonly)) {
    lcqc_db_write(db, function(con, ctx) {
      if (external) {
        .lcqc_db_meta_set(con, "last_external_backup", ctx$at)
      } else {
        .lcqc_db_meta_set(con, "last_snapshot", format(Sys.Date()))
        .lcqc_db_meta_set(con, "last_snapshot_lock_ms", snap$lock_ms)
      }
      .lcqc_db_log(con, ctx, "database", NULL, "backup",
                   detail = list(kind = if (external) "external" else "snapshot", file = snap$file,
                                 sha256 = snap$sha256, bytes = snap$size, lock_ms = snap$lock_ms,
                                 change_seq = snap$change_seq, target = if (external) target else NULL,
                                 archive_copied = if (is.null(out$archive)) NULL else out$archive$copied,
                                 archive_missing = if (is.null(out$archive)) NULL else length(out$archive$missing)))
    })
    out$check <- tryCatch(lcqc_db_check(db, "quick"), error = function(e) NULL)
  }
  invisible(out)
}

#' @title Daily snapshot of an LCQC database
#'
#' @description Makes today's snapshot into the backup folder unless it exists, removes old snapshots, and runs the
#' external backup when one is due. The app calls it in a background R process on the first writable start of the day.
#'
#' @param db An open database (\code{\link{lcqc_db_open}}).
#'
#' @return Invisibly, a \code{list} with \code{done} (\code{TRUE} when a snapshot was made), \code{file},
#' \code{pruned} (the snapshot files removed), \code{external} (the result of the external backup, or \code{NULL}) and
#' \code{reason} (why nothing was done).
#'
#' @details Kept: the newest 14 daily snapshots and the first snapshot of each of the last 12 months (options
#' \code{lcqc.db_backup_keep_days} and \code{lcqc.db_backup_keep_months}). When \code{meta.backup_target} is set, a
#' backup to it (see \code{\link{lcqc_db_backup}}) runs every \code{meta.backup_every_days} days (default 7).
#'
#' @keywords internal
#' @export
lcqc_db_backup_daily <- function(db) {
  .lcqc_need_db()
  .lcqc_check_db(db)
  out <- list(done = FALSE, file = NA_character_, pruned = character(), external = NULL, reason = NA_character_)
  if (isTRUE(db$readonly)) {
    out$reason <- "readonly"
    return(invisible(out))
  }
  dir.create(db$backups, recursive = TRUE, showWarnings = FALSE)
  f <- file.path(db$backups, paste0("lcqc-", format(Sys.Date()), ".sqlite"))
  if (file.exists(f)) {
    out$reason <- "exists"
  } else {
    b <- lcqc_db_backup(db)
    out$done <- TRUE
    out$file <- b$file
  }
  out$pruned <- .lcqc_db_backup_prune(db$backups)
  m <- lcqc_db_read(db, function(con) {
    x <- DBI::dbGetQuery(con, "SELECT key, value FROM meta WHERE key IN ('backup_target', 'backup_every_days',
                                                                          'last_external_backup')")
    stats::setNames(as.list(x$value), x$key)
  })
  target <- m$backup_target %||% NA_character_
  if (!is.na(target) && nzchar(target)) {
    every <- suppressWarnings(as.numeric(m$backup_every_days %||% 7))
    if (is.na(every)) every <- 7
    last <- suppressWarnings(as.POSIXct(m$last_external_backup %||% NA_character_, format = "%Y-%m-%dT%H:%M:%OS",
                                        tz = "UTC"))
    due <- is.na(last) || as.numeric(difftime(Sys.time(), last, units = "days")) >= every - 0.01
    if (due) out$external <- tryCatch(lcqc_db_backup(db, target), error = function(e) e)
  }
  invisible(out)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Restore and move (3.5)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#Add an entry {"<old file name>": "<new path>"} to MOVED.txt in the old database's folder.
.lcqc_db_write_moved <- function(old_path, new_path) {
  f <- file.path(dirname(old_path), "MOVED.txt")
  x <- if (file.exists(f)) tryCatch(jsonlite::fromJSON(f, simplifyVector = FALSE), error = function(e) list())
       else list()
  if (!is.list(x)) x <- list()
  x[[basename(old_path)]] <- new_path
  writeLines(enc2utf8(as.character(jsonlite::toJSON(x, auto_unbox = TRUE, pretty = TRUE))), f, useBytes = TRUE)
  invisible(f)
}

#Mark an old database as moved (3.5): meta.moved_to and a 'move' event when it can still be written, MOVED.txt
#always, and a rename to <name>.moved-<UTC> when no other computer holds it open. Returns list(meta, marker, renamed).
.lcqc_db_mark_moved <- function(old_path, new_path, actor, reason = "restore", set_meta = TRUE) {
  out <- list(meta = FALSE, marker = NA_character_, renamed = NA_character_)
  if (set_meta) {
    out$meta <- isTRUE(tryCatch({
      old <- suppressWarnings(lcqc_db_open(old_path, actor = actor))
      if (!isTRUE(old$readonly)) {
        lcqc_db_write(old, function(con, ctx) {
          .lcqc_db_meta_set(con, "moved_to", new_path)
          .lcqc_db_log(con, ctx, "database", NULL, "move", reason = reason, detail = list(moved_to = new_path))
        })
        TRUE
      } else FALSE
    }, error = function(e) FALSE))
  }
  out$marker <- .lcqc_db_write_moved(old_path, new_path)
  if (file.exists(old_path) && !file.exists(paste0(old_path, "-journal"))) {
    dest <- paste0(old_path, ".moved-", .lcqc_stamp())
    if (isTRUE(suppressWarnings(file.rename(old_path, dest)))) out$renamed <- dest
  }
  out
}

#Check that a folder for a new database can be used (empty or new, not in a cloud folder, short enough).
.lcqc_db_new_folder <- function(new_dir) {
  if (is.null(new_dir) || length(new_dir) != 1L || is.na(new_dir) || !nzchar(new_dir)) {
    stop("'new_dir' must be the folder for the new database.", call. = FALSE)
  }
  new_dir <- sub("/$", "", gsub("\\\\", "/", enc2utf8(path.expand(new_dir))))
  if (dir.exists(new_dir) && length(list.files(new_dir, all.files = TRUE, no.. = TRUE))) {
    .lcqc_abort("lcqc_db_exists", paste0("The folder ", new_dir, " is not empty. Choose an empty or new folder."),
                path = new_dir)
  }
  if (nchar(new_dir) > 150L) {
    .lcqc_abort("lcqc_db_path_too_long", paste0("The folder path has ", nchar(new_dir), " characters (at most 150)."),
                path = new_dir)
  }
  if (.lcqc_db_is_cloud(file.path(new_dir, "x"))) {
    .lcqc_abort("lcqc_db_cloud_path", paste0(new_dir, " is in a cloud-sync folder, which breaks database locking."),
                path = new_dir)
  }
  dir.create(new_dir, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(new_dir) || !.lcqc_db_dir_writable(new_dir)) {
    .lcqc_abort("lcqc_db_readonly", paste0("The folder ", new_dir, " cannot be created or written."), path = new_dir)
  }
  for (d in c(file.path(new_dir, "lcqc-archive", c("analyses", "traces", "documents", "imports", "tmp")),
              file.path(new_dir, "lcqc-backups"))) {
    dir.create(d, recursive = TRUE, showWarnings = FALSE)
  }
  normalizePath(new_dir, winslash = "/", mustWork = TRUE)
}

#' @title Restore an LCQC database from a snapshot
#'
#' @description Makes a new database file from a snapshot (a daily snapshot, a pre-upgrade snapshot or an external
#' backup) and switches to it. The live file is never overwritten: it is marked as moved, so that every computer is
#' sent to the restored copy.
#'
#' @param db_or_path The database to replace: an \code{lcqc_db} object or the path of its file (which may be damaged
#' or missing).
#' @param snapshot The path of the snapshot file.
#' @param archive \code{"in_place"} (default): the restored file goes into the same folder as
#' \code{lcqc-restored-<UTC time>.sqlite} and uses the existing archive (archived files never change, so nothing is
#' copied). \code{"copy"}: after the loss of the disk, the restored file goes into the empty folder \code{new_dir}, and
#' the archive files it refers to are copied from the backup mirror next to the snapshot (\code{<target>/archive}) or
#' from the old archive.
#' @param new_dir With \code{archive = "copy"}: an empty or new folder.
#' @param force \code{TRUE} to restore a snapshot of a different database (another \code{genesis_uid}) anyway.
#' Default \code{FALSE}: such a snapshot is refused with \code{lcqc_db_different}.
#'
#' @return The restored database (an \code{lcqc_db} object), with the attributes \code{check} (the full check run on
#' it, see \code{\link{lcqc_db_check}}), \code{archive} (with \code{"copy"}: what was copied and what is missing),
#' \code{marked} (how the old database was marked) and \code{genesis_match} (\code{TRUE} when the snapshot is of the
#' same database, \code{NA} when the old database could not be read to compare).
#'
#' @details The snapshot is copied to a local temporary file and must pass SQLite's integrity check. The restored copy
#' gets a new \code{db_uid}, with \code{restored_from_uid}, \code{restored_from_snapshot} and \code{restored_at} in its
#' \code{meta} table; its \code{genesis_uid} is kept, so the hash chain of its history still verifies. The event
#' \code{database}/\code{restore} is written into it before it is placed, so a snapshot with an older schema (for
#' example the \code{before-schema-<n>} snapshot of an upgrade) is restored too; the restored copy then opens read-only
#' until it is upgraded (\code{\link{lcqc_db_upgrade}}). Work saved in the old database after the snapshot was taken
#' is not in the restored copy. A snapshot whose \code{genesis_uid} differs from the old database's (a snapshot of
#' another database) is refused unless \code{force = TRUE}; when the old database cannot be read, the attribute
#' \code{genesis_match} is \code{NA}.
#'
#' The old database is marked three ways, each a fallback for the one before: \code{meta.moved_to} (when it can still
#' be written), \code{MOVED.txt} in its folder (always), and a rename to \code{<name>.moved-<UTC time>} when no other
#' computer has it open. Computers that have it open stop at their next write (\code{lcqc_db_moved}); at their next
#' start they are sent to the restored copy, with a message that it is a restored copy.
#'
#' @seealso \code{\link{lcqc_db_backup}}, \code{\link{lcqc_db_move}}
#' @export
lcqc_db_restore <- function(db_or_path, snapshot, archive = c("in_place", "copy"), new_dir = NULL, force = FALSE) {
  .lcqc_need_db()
  archive <- match.arg(archive)
  if (inherits(db_or_path, "lcqc_db")) {
    old_path <- db_or_path$path
    actor <- db_or_path$actor
  } else {
    old_path <- .lcqc_db_norm_path(db_or_path)
    actor <- lcqc_db_actor()
  }
  if (is.null(snapshot) || !file.exists(snapshot)) stop("The snapshot file does not exist.", call. = FALSE)
  snapshot <- .lcqc_db_norm_path(snapshot)
  tmp <- tempfile("lcqcrestore", fileext = ".sqlite")
  on.exit(unlink(c(tmp, paste0(tmp, "-journal"))), add = TRUE)
  if (!file.copy(snapshot, tmp)) stop("The snapshot could not be copied.", call. = FALSE)
  hdr <- .lcqc_db_header(tmp)
  if (!isTRUE(hdr$sqlite) || !isTRUE(hdr$app_id == .lcqc_db_application_id)) {
    .lcqc_abort("lcqc_db_not_lcqc", paste0(snapshot, " is not a snapshot of an LCQC database."), path = snapshot)
  }
  chk <- tryCatch(.lcqc_db_with_con(tmp, rw = TRUE, function(con) DBI::dbGetQuery(con, "PRAGMA integrity_check")[[1]]),
                  error = function(e) conditionMessage(e))
  if (!identical(chk, "ok")) {
    .lcqc_abort("lcqc_db_corrupt", paste0("The snapshot fails SQLite's integrity check: ",
                                          paste(utils::head(chk, 3L), collapse = "; ")), path = snapshot)
  }
  snap_sha <- lcqc_sha256(snapshot)
  #the snapshot must be of the same database (same genesis_uid) when the old database can still be read
  snap_genesis <- .lcqc_db_with_con(tmp, rw = FALSE, function(con) .lcqc_db_meta_get(con, "genesis_uid"))
  old_genesis <- if (inherits(db_or_path, "lcqc_db") && !is.null(db_or_path$genesis_uid)) {
    db_or_path$genesis_uid
  } else if (file.exists(old_path)) {
    tryCatch(.lcqc_db_with_con(old_path, rw = FALSE, function(con) .lcqc_db_meta_get(con, "genesis_uid")),
             error = function(e) NA_character_)
  } else NA_character_
  old_genesis <- if (length(old_genesis) == 1L) as.character(old_genesis) else NA_character_
  genesis_match <- if (is.na(old_genesis) || !length(snap_genesis) || is.na(snap_genesis)) NA else
    identical(as.character(snap_genesis), old_genesis)
  if (isFALSE(genesis_match) && !isTRUE(force)) {
    .lcqc_abort("lcqc_db_different", paste0(snapshot, " is a snapshot of a different database (its history does not ",
                                            "start where this database's does); nothing was restored."),
                path = old_path, snapshot = snapshot, genesis_uid = snap_genesis, expected_genesis_uid = old_genesis)
  }
  if (archive == "in_place") {
    dir <- dirname(old_path)
    if (!dir.exists(dir)) stop("The folder of the old database does not exist; restore into a new folder.", call. = FALSE)
    new_path <- file.path(dir, paste0("lcqc-restored-", .lcqc_stamp(), ".sqlite"))
  } else {
    new_dir <- .lcqc_db_new_folder(new_dir)
    new_path <- file.path(new_dir, basename(old_path))
  }
  from <- .lcqc_db_with_con(tmp, rw = FALSE, function(con) {
    m <- DBI::dbGetQuery(con, "SELECT key, value FROM meta")
    stats::setNames(as.list(m$value), m$key)
  })
  copied <- NULL
  if (archive == "copy") {
    old_archive <- {
      a <- from$archive_dir %||% "lcqc-archive"
      if (.lcqc_is_abs(a)) a else file.path(dirname(old_path), a)
    }
    rows <- .lcqc_db_archive_rows(tmp)
    copied <- .lcqc_db_copy_archive(rows, c(file.path(dirname(dirname(snapshot)), "archive"), old_archive),
                                    file.path(new_dir, "lcqc-archive"))
  }
  #the new identity, the restore meta and the 'restore' event go into the temporary copy in one transaction, before
  #it is placed: a snapshot with an older schema (which opens read-only until upgraded) is restored the same way
  .lcqc_db_with_con(tmp, rw = TRUE, function(con) {
    uid <- .lcqc_uid(con)
    DBI::dbExecute(con, "BEGIN IMMEDIATE")
    .lcqc_db_meta_set(con, "db_uid", uid)
    .lcqc_db_meta_set(con, "restored_from_uid", from$db_uid)
    .lcqc_db_meta_set(con, "restored_from_snapshot", basename(snapshot))
    .lcqc_db_meta_set(con, "restored_at", lcqc_now_utc())
    .lcqc_db_meta_set(con, "moved_to", NULL)
    if (archive == "copy") {
      .lcqc_db_meta_set(con, "archive_dir", "lcqc-archive")
      .lcqc_db_meta_set(con, "backup_dir", "lcqc-backups")
    }
    ctx <- .lcqc_db_ctx(con, list(uid = uid, actor = actor), reason = NULL)
    .lcqc_db_log(con, ctx, "database", NULL, "restore",
                 detail = list(restored_from_uid = from$db_uid, snapshot = snapshot, snapshot_sha256 = snap_sha,
                               snapshot_change_seq = suppressWarnings(as.numeric(from$change_seq)),
                               old_path = old_path, archive = archive,
                               archive_missing = if (is.null(copied)) NULL else length(copied$missing)))
    DBI::dbExecute(con, "UPDATE meta SET value = CAST(value AS INTEGER) + 1 WHERE key = 'change_seq'")
    DBI::dbExecute(con, "COMMIT")
    DBI::dbGetQuery(con, "PRAGMA journal_mode = DELETE")
    invisible(uid)
  })
  #from here on a failure removes the placed copy, until the old database has been marked
  placed <- FALSE
  marked <- NULL
  on.exit(if (placed && is.null(marked)) unlink(c(new_path, paste0(new_path, "-journal"))), add = TRUE)
  .lcqc_db_put_file(tmp, new_path)
  placed <- TRUE
  new_db <- lcqc_db_open(new_path, actor = actor)
  marked <- .lcqc_db_mark_moved(old_path, new_path, actor, reason = "restore")
  new_db <- lcqc_db_open(new_path, actor = actor)
  attr(new_db, "check") <- tryCatch(lcqc_db_check(new_db, "full"), error = function(e) e)
  attr(new_db, "archive") <- copied
  attr(new_db, "marked") <- marked
  attr(new_db, "genesis_match") <- genesis_match
  new_db
}

#' @title Copy an LCQC database to another folder and use the copy
#'
#' @description Moves a database, for example from Documents to a network share when a second computer starts to use
#' it: the database and its archive are copied into a new folder, the copy is used from then on, and the old database
#' is marked as moved.
#'
#' @param db An open, writable database (\code{\link{lcqc_db_open}}).
#' @param new_dir An empty or new folder (not in a cloud-sync folder, at most 150 characters).
#'
#' @return The database in its new place (an \code{lcqc_db} object), with the attributes \code{archive} (what was
#' copied) and \code{marked} (how the old database was marked).
#'
#' @details A snapshot of the database file and every archived file (each verified by its SHA-256) are copied first.
#' Then, in one write transaction on the old database, any change saved meanwhile is copied too, the copy is put in
#' place and read back, and only then does the old database get \code{meta.moved_to}. Any failure before that leaves
#' the old database writable and unmarked and removes the copy. After it, \code{MOVED.txt} is written next to the old
#' database and the old file is renamed when no other computer has it open. The copy keeps the identity (\code{db_uid}) of the database, so computers that knew it open the new place
#' without a warning; computers with a session open stop at their next write (\code{lcqc_db_moved}). Events
#' \code{database}/\code{move} are written into both files.
#'
#' @seealso \code{\link{lcqc_db_restore}}
#' @export
lcqc_db_move <- function(db, new_dir) {
  .lcqc_need_db()
  .lcqc_check_db(db)
  if (isTRUE(db$readonly)) .lcqc_db_abort_readonly(db)
  new_dir <- .lcqc_db_new_folder(new_dir)
  new_path <- file.path(new_dir, basename(db$path))
  part <- file.path(new_dir, paste0(".lcqc-moving-", Sys.getpid(), ".sqlite"))
  on.exit(unlink(c(part, paste0(part, "-journal"))), add = TRUE)
  snap <- .lcqc_db_snapshot(db, part, quiet_s = 0)
  new_archive <- file.path(new_dir, "lcqc-archive")
  copied <- .lcqc_db_copy_archive(.lcqc_db_archive_rows(part), db$archive, new_archive)
  if (length(copied$missing) || length(copied$mismatch)) {
    unlink(new_archive, recursive = TRUE)
    stop("The archive could not be copied completely (missing: ", length(copied$missing), ", damaged: ",
         length(copied$mismatch), "). Run a full check first.", call. = FALSE)
  }
  #The copy is finished, given its own meta and put in place inside the write transaction on the old database, and
  #only then does the old database get meta.moved_to: any failure rolls the old database back (it stays writable)
  #and removes the new file. Never removed once moved_to is committed.
  committed <- FALSE
  on.exit(if (!committed) unlink(c(new_path, paste0(new_path, "-journal"))), add = TRUE)
  more <- NULL
  lcqc_db_write(db, function(con, ctx) {
    seq <- as.numeric(.lcqc_db_meta_get(con, "change_seq"))
    #a busy commit retries this function: take back the file an earlier attempt put in place
    if (file.exists(new_path) && !file.exists(part)) file.rename(new_path, part)
    if (!isTRUE(seq == snap$change_seq) || !file.exists(part)) {
      #saved meanwhile: copy the file again while this transaction keeps other writers out (nothing written yet),
      #and the archive files added since the first pass
      if (!file.copy(db$path, part, overwrite = TRUE)) stop("The database file could not be copied.", call. = FALSE)
      more <<- .lcqc_db_copy_archive(.lcqc_db_archive_rows(part), db$archive, new_archive)
      if (length(more$missing) || length(more$mismatch)) {
        stop("The archive could not be copied completely (missing: ", length(more$missing), ", damaged: ",
             length(more$mismatch), "). Run a full check first.", call. = FALSE)
      }
    }
    .lcqc_db_with_con(part, rw = TRUE, function(pcon) {
      DBI::dbExecute(pcon, "BEGIN IMMEDIATE")
      .lcqc_db_meta_set(pcon, "archive_dir", "lcqc-archive")
      .lcqc_db_meta_set(pcon, "backup_dir", "lcqc-backups")
      .lcqc_db_meta_set(pcon, "moved_to", NULL)
      .lcqc_db_meta_set(pcon, "change_seq", format(seq + 1, scientific = FALSE))
      DBI::dbExecute(pcon, "COMMIT")
    })
    if (file.exists(new_path)) unlink(new_path)
    if (!file.rename(part, new_path)) stop("The copy could not be renamed to ", new_path, call. = FALSE)
    hdr <- .lcqc_db_header(new_path)
    if (!isTRUE(hdr$sqlite) || !isTRUE(hdr$app_id == .lcqc_db_application_id)) {
      stop("The copy at ", new_path, " cannot be read back.", call. = FALSE)
    }
    .lcqc_db_meta_set(con, "moved_to", new_path)
    .lcqc_db_log(con, ctx, "database", NULL, "move", reason = "move", detail = list(moved_to = new_path))
    seq + 1
  })
  committed <- TRUE
  if (!is.null(more)) {
    copied$copied <- copied$copied + more$copied
    copied$bytes <- copied$bytes + more$bytes
  }
  new_db <- lcqc_db_open(new_path, actor = db$actor)
  lcqc_db_write(new_db, function(con, ctx) {
    .lcqc_db_log(con, ctx, "database", NULL, "move", reason = "move",
                 detail = list(moved_from = db$path, archive_files = copied$n, archive_copied = copied$copied))
  })
  marked <- .lcqc_db_mark_moved(db$path, new_path, db$actor, set_meta = FALSE)
  marked$meta <- TRUE
  new_db <- lcqc_db_open(new_path, actor = db$actor)
  attr(new_db, "archive") <- copied
  attr(new_db, "marked") <- marked
  new_db
}
