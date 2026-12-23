#LCQC database stress test (design/phase2_database_spec.md, sections 3 and 7; protocol: db_network_share.md).
#
#Several R processes write to and read from the same LCQC database through the lcqc functions for a set time, as
#several lab PCs would, only much faster. Afterwards the script checks the database (SQLite integrity check, the full
#LCQC check, the hash chain of the history) and reconciles what every process believes it saved with what is in the
#database. It reports busy retries, failures, write times and the verdict.
#
#Run it with Rscript (not source()), on a TEST database only: it refuses a database not named "LCQC stress test".
#
#  Rscript db_stress.R --db=<path of lcqc.sqlite> [options]
#
#  --db=PATH            the database file. On a network share, prefer the UNC path (\\server\share\...\lcqc.sqlite).
#  --create             create the test database at --db when it does not exist yet (first PC only).
#  --minutes=10         how long the processes write and read.
#  --processes=2        how many writing processes this PC starts (at most 4 recommended per PC).
#  --run=run1           name of the run; every PC of one run must use the same name.
#  --out=DIR            folder for the template, the result files and the report
#                       (default: <database folder>/stress-results/<run>).
#  --snapshot-every=5   process 1 takes a backup snapshot every so many minutes, to measure the lock time under load
#                       (0 = never).
#  --pause-ms=50        pause between two operations of a process (random, 0 to this value).
#  --report-only        no load: only check the database and report on every result file of the run (run it once
#                       after all PCs have finished).
#  --source=DIR         load lcqc from a source folder (pkgload) instead of the installed package (developers).
#
#With the LCQC desktop version (no R installed), run the bundled Rscript, for example:
#  "%LOCALAPPDATA%\Programs\LCQC\R\bin\x64\Rscript.exe"
#    "%LOCALAPPDATA%\Programs\LCQC\R\library\lcqc\validation\db_stress.R" --db=\\srv\QC\LCQC-stress\lcqc.sqlite --create
#
#What each process does, at random, until the time is up: adds columns (own serials, and serials from a pool shared
#by all processes, so that some collide on purpose); records complete analyses (.lcqc files) for its columns with a
#verdict; changes verdicts; ships and returns passed columns; edits the notes of ten columns that all processes edit,
#from a row_version read earlier (so that some edits are refused as changed by another computer); reads lists,
#searches, column cards, analysis lists and the change counter. Refusals that the rules of the database are meant to
#give (duplicate, changed on another computer, not allowed in this status) are counted as "expected", not as failures.
#
#Exit status: 0 when the verdict is PASS or REVIEW, 1 when it is FAIL, 2 on a usage error.

options(warn = 1, lcqc.db_snapshot_quiet_s = 0)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Arguments and loading
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

st_args <- function(args = commandArgs(trailingOnly = TRUE)) {
  o <- list(db = NULL, create = FALSE, minutes = 10, processes = 2L, run = "run1", out = NULL, snapshot_every = 5,
            pause_ms = 50, report_only = FALSE, source = NULL, worker = NULL, coord = NULL)
  for (a in args) {
    if (!grepl("^--", a)) stop("Unknown argument: ", a, call. = FALSE)
    kv <- regmatches(a, regexec("^--([A-Za-z_-]+)(=(.*))?$", a))[[1]]
    if (!length(kv)) stop("Unknown argument: ", a, call. = FALSE)
    key <- gsub("-", "_", kv[2])
    val <- if (nzchar(kv[3])) kv[4] else "TRUE"
    if (!key %in% names(o)) stop("Unknown option: --", kv[2], call. = FALSE)
    o[[key]] <- val
  }
  num <- function(x, what, min = 0) {
    v <- suppressWarnings(as.numeric(x))
    if (length(v) != 1L || is.na(v) || v < min) stop("--", what, " must be a number of at least ", min, call. = FALSE)
    v
  }
  o$create <- isTRUE(as.logical(o$create))
  o$report_only <- isTRUE(as.logical(o$report_only))
  o$minutes <- num(o$minutes, "minutes", 0.1)
  o$processes <- as.integer(num(o$processes, "processes", 1))
  o$snapshot_every <- num(o$snapshot_every, "snapshot-every", 0)
  o$pause_ms <- num(o$pause_ms, "pause-ms", 0)
  if (is.null(o$db) || !nzchar(o$db)) stop("--db=<path of lcqc.sqlite> is required.", call. = FALSE)
  o$db <- gsub("\\\\", "/", o$db)
  if (!grepl("^[A-Za-z0-9_.-]+$", o$run)) {
    stop("--run may only contain letters, digits, '.', '_' and '-'.", call. = FALSE)
  }
  if (is.null(o$out)) o$out <- file.path(dirname(o$db), "stress-results", o$run)
  o$out <- gsub("\\\\", "/", o$out)
  o
}

st_script_path <- function() {
  f <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  if (!length(f)) stop("Run this script with Rscript, not source().", call. = FALSE)
  normalizePath(gsub("~\\+~", " ", f[1]), winslash = "/", mustWork = TRUE)
}

st_load <- function(src) {
  if (!is.null(src)) {
    if (!requireNamespace("pkgload", quietly = TRUE)) stop("--source needs the pkgload package.", call. = FALSE)
    suppressMessages(pkgload::load_all(src, quiet = TRUE, export_all = FALSE, helpers = FALSE))
  } else {
    suppressPackageStartupMessages(library(lcqc))
  }
  for (p in c("DBI", "RSQLite", "jsonlite")) {
    if (!requireNamespace(p, quietly = TRUE)) stop("The package ", p, " is needed.", call. = FALSE)
  }
  if (!exists("lcqc_db_open", mode = "function")) {
    stop("This lcqc (", as.character(utils::packageVersion("lcqc")), ") has no database functions; LCQC 1.3.0 or ",
         "later is needed.", call. = FALSE)
  }
  invisible(asNamespace("lcqc"))
}

st_computer <- function() {
  x <- Sys.getenv("COMPUTERNAME", unset = "")
  if (!nzchar(x)) x <- tryCatch(unname(Sys.info()[["nodename"]]), error = function(e) "PC")
  x <- gsub("[^A-Za-z0-9]", "", toupper(x))
  if (!nzchar(x)) "PC" else substr(x, 1, 15)
}

`%||%` <- function(a, b) if (is.null(a)) b else a
st_now <- function() format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
st_log <- function(...) cat(format(Sys.time(), "%H:%M:%S"), " ", ..., "\n", sep = "")
st_json_write <- function(x, file) {
  tmp <- paste0(file, ".part")
  writeLines(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", na = "null", digits = NA, pretty = TRUE), tmp,
             useBytes = TRUE)
  file.rename(tmp, file)
}
st_json_read <- function(file) jsonlite::read_json(file, simplifyVector = TRUE)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Counting busy retries and commits: a trace on the internal write and error-mapping functions
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.st <- new.env()
.st$tx_attempts <- 0
.st$tx_ok <- 0
.st$tx_busy <- 0
.st$busy_mapped <- 0

st_hook <- function(ns) {
  ok <- TRUE
  if (exists(".lcqc_db_write_once", envir = ns, inherits = FALSE)) {
    suppressMessages(trace(".lcqc_db_write_once", where = ns, print = FALSE, exit = quote({
      .rv <- returnValue(NULL)
      .s <- get(".st", envir = globalenv())
      .s$tx_attempts <- .s$tx_attempts + 1
      if (isTRUE(.rv$ok)) {
        .s$tx_ok <- .s$tx_ok + 1
      } else if (inherits(.rv$error, "lcqc_db_busy")) {
        .s$tx_busy <- .s$tx_busy + 1
      }
    })))
  } else ok <- FALSE
  if (exists(".lcqc_db_map_error", envir = ns, inherits = FALSE)) {
    suppressMessages(trace(".lcqc_db_map_error", where = ns, print = FALSE, exit = quote({
      if (inherits(returnValue(NULL), "lcqc_db_busy")) {
        .s <- get(".st", envir = globalenv())
        .s$busy_mapped <- .s$busy_mapped + 1
      }
    })))
  } else ok <- FALSE
  ok
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#The analysis file template: a real processing result of the bundled example chromatogram
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

st_template <- function(file) {
  if (file.exists(file)) return(invisible(file))
  q <- function(expr) {
    out <- NULL
    invisible(utils::capture.output(out <- suppressWarnings(suppressMessages(expr))))
    out
  }
  chrom <- as.data.frame(lcqc::simlc1)[, 1:2]
  names(chrom) <- c("Time", "Signal")
  det <- q(chrom_detect(chrom, vars = c("Time", "Signal"), plotset = "none"))
  ints <- q(chrom_skim(det, plotset = "none"))
  tpl <- list(chrom = chrom, det = det, ints = ints)
  saveRDS(tpl, paste0(file, ".part"))
  file.rename(paste0(file, ".part"), file)
  invisible(file)
}

#A new .lcqc file with its own random raw chromatogram bytes (so every file and every raw file is unique).
st_lcqc_file <- function(tpl, tag) {
  raw <- as.raw(sample(0:255, 256, replace = TRUE))
  tmp <- tempfile(fileext = ".bin")
  writeBin(raw, tmp)
  md5 <- unname(tools::md5sum(tmp))
  unlink(tmp)
  fname <- paste0(tag, ".csv")
  content <- list(
    settings = list(lcqc_version = as.character(utils::packageVersion("lcqc"))),
    inputs = list(`infile-dataSource` = "CSV File"),
    state = list(infile.files = list(shim = NULL, csv = list(name = fname, type = "text/csv", src = "upload",
                                                             bytes = raw, md5 = md5))),
    sync = list(infile = list(chromatogram = tpl$chrom, completed = TRUE),
                peak_detection = list(completed = TRUE, outputs = tpl$det, excluded_peaks = integer()),
                integration = list(completed = TRUE, outputs = tpl$ints),
                status_bar = list(file_name = fname)),
    main_tab = "perf")
  content$results_bundle <- lcqc_results_bundle_legacy(content)
  header <- list(format = "lcqc-analysis", format_version = 1L,
                 lcqc_version = as.character(utils::packageVersion("lcqc")), r_version = R.version.string,
                 saved_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"), saved_by = "stress test",
                 computer = st_computer(), files = list(list(name = fname, md5 = md5)),
                 steps_done = c("infile", "peak_detection", "integration"))
  f <- tempfile(fileext = ".lcqc")
  lcqc_analysis_file_write(list(header = header, content = content), f)
  f
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Worker: one writing and reading process
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#Conditions the database is meant to raise under concurrent use.
ST_EXPECTED <- c("lcqc_db_duplicate", "lcqc_db_conflict", "lcqc_db_transition", "lcqc_db_reason_needed",
                 "lcqc_db_raw_duplicate", "lcqc_db_not_found")

st_worker <- function(o) {
  ns <- st_load(o$source)
  hooked <- st_hook(ns)
  pc <- st_computer()
  rnd <- paste(sample(c(0:9, LETTERS), 4, TRUE), collapse = "")
  tag <- sprintf("%s-%s-W%s", pc, rnd, o$worker)
  login <- paste0("STRESS\\", tag)
  res_file <- file.path(o$out, sprintf("worker-%s.json", tag))
  ops <- c("add_columns", "add_shared", "record", "verdict", "ship", "return", "edit_shared", "read", "snapshot")
  stats <- lapply(stats::setNames(ops, ops), function(x) list(n = 0, ok = 0, expected = 0, busy = 0, failed = 0,
                                                             ms = numeric()))
  expected_classes <- list()
  failures <- list()
  own <- character()          #own serials
  status <- character()       #known status of own serials (named)
  analyses <- integer()       #own analysis ids
  shared_seen <- character()
  n_cols <- 0
  n_an <- 0
  max_seq <- NA_real_
  went_back <- 0
  snapshots <- list()
  started <- st_now()
  finish <- function(note = NULL) {
    skew <- tryCatch(get(".lcqc_db_clock_skew", envir = ns)(db), error = function(e) NA_real_)
    st_json_write(list(tag = tag, login = login, computer = pc, coord = o$coord, worker = as.integer(o$worker),
                       run = o$run, started = started, ended = st_now(), hooked = hooked,
                       tx_attempts = .st$tx_attempts, tx_ok = .st$tx_ok, tx_busy = .st$tx_busy,
                       busy_mapped = .st$busy_mapped, columns_added = n_cols, analyses_recorded = n_an,
                       max_change_seq = max_seq, went_back = went_back, clock_skew_s = skew,
                       stats = lapply(stats, function(s) {
                         list(n = s$n, ok = s$ok, expected = s$expected, busy = s$busy, failed = s$failed,
                              ms_median = if (length(s$ms)) round(stats::median(s$ms)) else NA,
                              ms_p95 = if (length(s$ms)) round(stats::quantile(s$ms, 0.95, names = FALSE)) else NA,
                              ms_max = if (length(s$ms)) round(max(s$ms)) else NA)
                       }),
                       expected_classes = expected_classes, failures = utils::head(failures, 200),
                       n_failures = length(failures), snapshots = snapshots, note = note), res_file)
  }
  db <- NULL
  open_db <- function() lcqc_db_open(o$db, actor = lcqc_db_actor(login = login, name = "Stress test"))
  db <- tryCatch(open_db(), error = function(e) {
    finish(paste("could not open the database:", conditionMessage(e)))
    quit(save = "no", status = 1)
  })
  tpl <- readRDS(file.path(o$out, "template.rds"))
  writeLines(tag, file.path(o$out, sprintf("ready-%s-%s", o$coord, o$worker)))
  go <- file.path(o$out, paste0("go-", o$coord))
  t0 <- Sys.time()
  while (!file.exists(go) && difftime(Sys.time(), t0, units = "secs") < 300) Sys.sleep(0.1)
  deadline <- Sys.time() + o$minutes * 60
  snapper <- o$snapshot_every > 0 && identical(as.integer(o$worker), 1L)
  next_snap <- if (snapper) Sys.time() + o$snapshot_every * 60 else NULL
  seq_no <- 0L

  #Run one operation: time it and classify the outcome.
  run <- function(op, expr) {
    stats[[op]]$n <<- stats[[op]]$n + 1
    t <- Sys.time()
    r <- tryCatch(list(ok = TRUE, value = force(expr)), error = function(e) list(ok = FALSE, error = e))
    ms <- as.numeric(difftime(Sys.time(), t, units = "secs")) * 1000
    if (r$ok) {
      stats[[op]]$ok <<- stats[[op]]$ok + 1
      stats[[op]]$ms <<- c(stats[[op]]$ms, ms)
      return(r)
    }
    e <- r$error
    cls <- intersect(class(e), ST_EXPECTED)
    if (length(cls)) {
      stats[[op]]$expected <<- stats[[op]]$expected + 1
      k <- paste0(op, ":", cls[1], if (!is.null(e$code)) paste0("/", e$code))
      expected_classes[[k]] <<- (if (is.null(expected_classes[[k]])) 0 else expected_classes[[k]]) + 1
    } else if (inherits(e, "lcqc_db_busy")) {
      stats[[op]]$busy <<- stats[[op]]$busy + 1
      failures[[length(failures) + 1L]] <<- list(at = st_now(), op = op, class = "lcqc_db_busy",
                                                 message = conditionMessage(e))
    } else {
      stats[[op]]$failed <<- stats[[op]]$failed + 1
      failures[[length(failures) + 1L]] <<- list(at = st_now(), op = op, class = class(e)[1],
                                                 message = conditionMessage(e))
      Sys.sleep(1)
      #the database object may be stale (moved, restored, upgraded): open it again
      if (inherits(e, c("lcqc_db_moved", "lcqc_db_different", "lcqc_db_newer", "lcqc_db_unreachable"))) {
        db2 <- tryCatch(open_db(), error = function(e2) NULL)
        if (!is.null(db2)) db <<- db2
      }
    }
    r
  }
  pick <- function(x) if (length(x)) x[sample.int(length(x), 1)] else NA_character_

  while (Sys.time() < deadline) {
    if (!is.null(next_snap) && Sys.time() >= next_snap) {
      r <- run("snapshot", lcqc_db_backup(db))
      if (r$ok) snapshots[[length(snapshots) + 1L]] <- list(at = st_now(), lock_ms = r$value$lock_ms,
                                                            bytes = r$value$size)
      next_snap <- Sys.time() + o$snapshot_every * 60
    }
    u <- stats::runif(1)
    if (u < 0.20) {
      k <- sample.int(10, 1)
      s <- sprintf("ST-%s-%06d", tag, seq_no + seq_len(k))
      seq_no <- seq_no + k
      r <- run("add_columns", lcqc_db_columns_add(db, s, "ST-1", "ST-LOT", station = pc))
      if (r$ok) {
        added <- r$value$serial[r$value$ok]
        own <- c(own, added)
        status[added] <- "packed"
        n_cols <- n_cols + length(added)
      }
    } else if (u < 0.25) {
      s <- sprintf("ST-SHARED-%03d", sample.int(150, 1))
      r <- run("add_shared", lcqc_db_columns_add(db, s, "ST-1", "ST-LOT", station = pc))
      if (r$ok) {
        n_cols <- n_cols + sum(r$value$ok)
        shared_seen <- unique(c(shared_seen, s))
        if (identical(r$value$problem[1], "exists")) {
          #another process (or this one) made it first: the serial key refused the second one, as it should
          stats$add_shared$ok <- stats$add_shared$ok - 1
          stats$add_shared$expected <- stats$add_shared$expected + 1
          k <- "add_shared:exists"
          expected_classes[[k]] <- (if (is.null(expected_classes[[k]])) 0 else expected_classes[[k]]) + 1
        }
      }
    } else if (u < 0.45) {
      s <- pick(own[!status[own] %in% "shipped"])
      if (is.na(s)) next
      f <- st_lcqc_file(tpl, paste0(s, "-", sample.int(1e6, 1)))
      verdict <- sample(c("pass", "pass", "pass", "fail"), 1)
      r <- run("record", lcqc_db_record(db, f, column = s, verdict = verdict, analyst = "stress test"))
      unlink(f)
      if (r$ok) {
        n_an <- n_an + 1
        analyses <- c(analyses, as.integer(r$value$analysis_id))
        if (!is.na(r$value$column_status)) status[s] <- r$value$column_status
      }
    } else if (u < 0.50) {
      a <- if (length(analyses)) analyses[sample.int(length(analyses), 1)] else NA
      if (is.na(a)) next
      r <- run("verdict", lcqc_db_set_verdict(db, a, sample(c("pass", "fail"), 1), reason = "stress test"))
    } else if (u < 0.56) {
      s <- pick(own[status[own] %in% c("passed", "returned")])
      if (is.na(s)) next
      r <- run("ship", lcqc_db_ship(db, s, order_ref = paste0("ORD-", tag, "-", sample.int(1e5, 1)),
                                    reason = "stress test"))
      if (r$ok && isTRUE(r$value$ok[1])) status[s] <- "shipped"
    } else if (u < 0.60) {
      s <- pick(own[status[own] %in% "shipped"])
      if (is.na(s)) next
      r <- run("return", lcqc_db_return(db, s, return_ref = paste0("RMA-", tag), reason = "stress test return"))
      if (r$ok) status[s] <- "returned"
    } else if (u < 0.66) {
      s <- pick(ST_EDIT_SERIALS)
      rv <- tryCatch(lcqc_db_get(db, "column", key = s)$row_version, error = function(e) NA)
      if (length(rv) != 1L || is.na(rv)) next
      Sys.sleep(stats::runif(1, 0, 0.5))   #widen the window between reading and saving, as a form would
      r <- run("edit_shared", lcqc_db_column_save(db, list(notes = paste("edited by", tag, st_now())), id = s,
                                                   row_version = rv))
    } else {
      k <- sample.int(6, 1)
      s <- pick(c(own, shared_seen))
      r <- run("read", switch(k,
        {
          v <- lcqc_db_change_seq(db)
          if (!is.na(max_seq) && v < max_seq) went_back <- went_back + 1
          max_seq <- max(c(max_seq, v), na.rm = TRUE)
          v
        },
        lcqc_db_list(db, "column", filters = list(lot = "ST-LOT"), limit = 500L),
        if (!is.na(s)) lcqc_db_column(db, s),
        if (!is.na(s)) lcqc_db_search(db, s),
        lcqc_db_analyses(db, product = "ST-1"),
        if (!is.na(s)) lcqc_db_analyses(db, serial = s)))
    }
    if (o$pause_ms > 0) Sys.sleep(stats::runif(1, 0, o$pause_ms / 1000))
  }
  finish()
  invisible(TRUE)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Coordinator: set up, start the workers, wait, report
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

ST_DB_NAME <- "LCQC stress test"
ST_EDIT_SERIALS <- sprintf("ST-EDIT-%02d", 1:10)

st_setup <- function(o) {
  if (!file.exists(o$db)) {
    if (!o$create) stop("There is no database at ", o$db, ". Give --create to make a new test database there.",
                        call. = FALSE)
    st_log("Creating the test database ", o$db)
    lcqc_db_create(o$db, db_name = ST_DB_NAME, actor = lcqc_db_actor(login = "STRESS\\setup"))
  }
  db <- lcqc_db_open(o$db, actor = lcqc_db_actor(login = paste0("STRESS\\", st_computer(), "-setup")))
  if (!identical(db$name, ST_DB_NAME)) {
    stop("The database at ", o$db, " is named '", db$name, "', not '", ST_DB_NAME, "'. The stress test only runs on ",
         "a test database it created (--create), never on a database in use.", call. = FALSE)
  }
  if (isTRUE(db$readonly)) stop("The database opened read-only (", db$readonly_reason, ").", call. = FALSE)
  ensure <- function(entity, key, save) {
    found <- tryCatch(nrow(lcqc_db_get(db, entity, key = key)) == 1L, error = function(e) FALSE)
    if (!found) tryCatch(save(), lcqc_db_duplicate = function(e) NULL)
  }
  ensure("product_line", "STRESS", function() lcqc_db_line_save(db, list(name = "STRESS")))
  ensure("product", "ST-1", function() lcqc_db_product_save(db, list(part_number = "ST-1", name = "Stress column",
                                                                      line = "STRESS")))
  ensure("lot", "ST-LOT", function() lcqc_db_lot_save(db, list(lot_number = "ST-LOT", line = "STRESS")))
  #ten columns that every process edits (row_version conflicts between processes and PCs)
  have <- tryCatch(lcqc_db_list(db, "column", filters = list(serial = ST_EDIT_SERIALS))$serial,
                   error = function(e) NULL)
  missing <- setdiff(ST_EDIT_SERIALS, have)
  if (length(missing)) {
    tryCatch(lcqc_db_columns_add(db, missing, "ST-1", "ST-LOT"), lcqc_db_duplicate = function(e) NULL)
  }
  db
}

st_coordinator <- function(o) {
  ns <- st_load(o$source)
  dir.create(o$out, recursive = TRUE, showWarnings = FALSE)
  if (o$report_only) return(st_report(o, ns))
  script <- st_script_path()
  db <- st_setup(o)
  st_template(file.path(o$out, "template.rds"))
  cid <- sprintf("%s-%s", st_computer(), paste(sample(c(0:9, LETTERS), 4, TRUE), collapse = ""))
  rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  st_log("Run '", o$run, "' on ", o$db, ": ", o$processes, " process(es) on this PC (", cid, ") for ", o$minutes,
         " min. Results in ", o$out)
  common <- c(paste0("--db=", o$db), paste0("--run=", o$run), paste0("--out=", o$out), paste0("--coord=", cid),
              paste0("--minutes=", o$minutes), paste0("--snapshot-every=", o$snapshot_every),
              paste0("--pause-ms=", o$pause_ms), if (!is.null(o$source)) paste0("--source=", o$source))
  use_px <- requireNamespace("processx", quietly = TRUE)
  procs <- lapply(seq_len(o$processes), function(k) {
    log <- file.path(o$out, sprintf("worker-%s-%d.log", cid, k))
    a <- c(script, common, paste0("--worker=", k))
    if (use_px) {
      processx::process$new(rscript, a, stdout = log, stderr = "2>&1", cleanup = TRUE)
    } else {
      system2(rscript, shQuote(a), stdout = log, stderr = log, wait = FALSE)
      NULL
    }
  })
  alive <- function() if (use_px) any(vapply(procs, function(p) p$is_alive(), logical(1))) else TRUE
  ready <- file.path(o$out, sprintf("ready-%s-%d", cid, seq_len(o$processes)))
  t0 <- Sys.time()
  while (!all(file.exists(ready)) && alive() && difftime(Sys.time(), t0, units = "secs") < 300) Sys.sleep(0.2)
  if (!all(file.exists(ready))) {
    if (use_px) for (p in procs) if (p$is_alive()) p$kill()
    stop("Not every process started; see the worker-", cid, "-*.log files in ", o$out, call. = FALSE)
  }
  seq0 <- lcqc_db_change_seq(db)
  start <- st_now()
  writeLines(start, file.path(o$out, paste0("go-", cid)))
  st_log("Started (change counter ", seq0, "). Running until about ",
         format(Sys.time() + o$minutes * 60, "%H:%M:%S"), ".")
  limit <- Sys.time() + o$minutes * 60 + 600
  if (use_px) {
    while (alive() && Sys.time() < limit) Sys.sleep(1)
    for (p in procs) if (p$is_alive()) {
      st_log("A process did not stop in time and is stopped now.")
      p$kill()
    }
  } else {
    Sys.sleep(o$minutes * 60 + 5)
    done <- function() length(list.files(o$out, pattern = "^worker-.*\\.json$"))
    while (Sys.time() < limit && done() < o$processes) Sys.sleep(2)
  }
  seq1 <- lcqc_db_change_seq(db)
  unlink(c(ready, file.path(o$out, paste0("go-", cid))))
  st_json_write(list(coord = cid, computer = st_computer(), run = o$run, db = o$db, processes = o$processes,
                     minutes = o$minutes, started = start, ended = st_now(), change_seq_start = seq0,
                     change_seq_end = seq1, lcqc_version = as.character(utils::packageVersion("lcqc")),
                     r_version = R.version.string), file.path(o$out, sprintf("coord-%s.json", cid)))
  st_log("Finished (change counter ", seq1, "). Checking the database...")
  st_report(o, ns, cid)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Report: checks and reconciliation over every result file of the run
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

st_report <- function(o, ns, cid = NULL) {
  lines <- character()
  say <- function(...) {
    l <- paste0(...)
    lines <<- c(lines, l)
    cat(l, "\n", sep = "")
  }
  fail <- character()
  review <- character()
  wf <- list.files(o$out, pattern = "^worker-.*\\.json$", full.names = TRUE)
  cf <- list.files(o$out, pattern = "^coord-.*\\.json$", full.names = TRUE)
  workers <- lapply(wf, st_json_read)
  coords <- lapply(cf, st_json_read)
  #the read-only object writes nothing: the check of one PC does not count as a write in another PC's window
  db <- lcqc_db_open(o$db, readonly = TRUE, actor = lcqc_db_actor(login = "STRESS\\report"))
  say("LCQC database stress test - run '", o$run, "'")
  say("Database: ", o$db, " (", db$name, ", uid ", db$uid, ", schema ", db$schema, ")")
  say("Report made ", st_now(), " on ", st_computer(), " with lcqc ", as.character(utils::packageVersion("lcqc")),
      ", ", R.version.string)
  for (c0 in coords) {
    say("  PC ", c0$computer, " (", c0$coord, "): ", c0$processes, " process(es), ", c0$minutes, " min, ",
        c0$started, " to ", c0$ended, ", change counter ", c0$change_seq_start, " -> ", c0$change_seq_end)
  }
  if (!is.null(cid)) {
    mine <- vapply(workers, function(w) identical(w$coord, cid), logical(1))
    c1 <- coords[[which(vapply(coords, function(c0) identical(c0$coord, cid), logical(1)))[1]]]
    if (sum(mine) < c1$processes) {
      fail <- c(fail, sprintf("%d of %d processes of this PC wrote no result file (crashed or stopped; see the logs)",
                              c1$processes - sum(mine), c1$processes))
    }
  }
  say("")

  #1. SQLite integrity, the full LCQC check, the hash chain
  ic <- tryCatch(lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "PRAGMA integrity_check")[[1]]),
                 error = function(e) paste("failed:", conditionMessage(e)))
  say("SQLite integrity_check: ", paste(utils::head(ic, 5), collapse = "; "))
  if (!identical(ic, "ok")) fail <- c(fail, "SQLite integrity_check is not ok")
  t <- Sys.time()
  ck <- tryCatch(lcqc_db_check(db, "full"), error = function(e) NULL)
  if (is.null(ck)) {
    fail <- c(fail, "lcqc_db_check(full) could not run")
  } else {
    say(sprintf("lcqc_db_check(full) in %.1f s:", as.numeric(difftime(Sys.time(), t, units = "secs"))))
    for (i in seq_len(nrow(ck$summary))) {
      s <- ck$summary[i, ]
      say(sprintf("  %-10s %-9s errors %d, warnings %d", s$check, s$status, s$n_errors, s$n_warnings))
    }
    pr <- ck$problems
    hard <- pr[pr$severity == "error" | (pr$severity == "warning" & pr$check %in% c("sqlite", "chain", "records")), ,
               drop = FALSE]
    #archive warnings (e.g. an orphan file: copied into the archive, then the save was refused or interrupted) are
    #not damage: the check lists them and they can be adopted
    soft <- pr[pr$severity == "warning" & pr$check %in% "archive", , drop = FALSE]
    if (nrow(hard)) fail <- c(fail, sprintf("lcqc_db_check(full) found %d problem(s)", nrow(hard)))
    if (nrow(soft)) review <- c(review, sprintf("lcqc_db_check(full) gave %d archive warning(s)", nrow(soft)))
    both <- rbind(hard, soft)
    for (i in seq_len(min(nrow(both), 20))) say("    ", both$check[i], " ", both$severity[i], ": ", both$object[i],
                                                " ", both$detail[i])
  }
  chain <- get0(".lcqc_db_chain_verify", envir = ns, inherits = FALSE)
  if (is.function(chain)) {
    cv <- tryCatch(lcqc_db_read(db, chain), error = function(e) list(problem = paste("failed:", conditionMessage(e))))
    n_ev <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM event")$n)
    say("Hash chain of the history: ", n_ev, " events, ", if (length(cv$problem)) paste(length(cv$problem),
                                                                                         "problem(s)") else "verified")
    if (length(cv$problem)) {
      fail <- c(fail, "the hash chain does not verify")
      for (p in utils::head(cv$problem, 10)) say("    ", p)
    }
  }
  say("")

  #2. Reconciliation: what each process believes it saved against what is in the database
  if (!length(workers)) {
    say("No result files of processes in ", o$out)
    fail <- c(fail, "no process results")
  } else {
    counts <- lcqc_db_read(db, function(con) {
      list(col = DBI::dbGetQuery(con, "SELECT created_by AS login, COUNT(*) AS n FROM lc_column GROUP BY created_by"),
           an = DBI::dbGetQuery(con, "SELECT created_by AS login, COUNT(*) AS n FROM analysis GROUP BY created_by"),
           seq = DBI::dbGetQuery(con, "SELECT CAST(value AS INTEGER) AS s FROM meta WHERE key = 'change_seq'")$s)
    })
    get_n <- function(d, login) {
      v <- d$n[d$login == login]
      if (length(v)) v else 0
    }
    say("Per process (columns and analyses it saved / found in the database):")
    for (w in workers) {
      dc <- get_n(counts$col, w$login)
      da <- get_n(counts$an, w$login)
      say(sprintf("  %-26s columns %d / %d, analyses %d / %d, commits %s, failures %d, went back %d",
                  w$tag, w$columns_added, dc, w$analyses_recorded, da, w$tx_ok, w$n_failures, w$went_back))
      for (kind in list(list("columns", w$columns_added, dc), list("analyses", w$analyses_recorded, da))) {
        if (kind[[3]] < kind[[2]]) {
          fail <- c(fail, sprintf("%s: %d %s reported saved are missing from the database (lost writes)", w$tag,
                                  kind[[2]] - kind[[3]], kind[[1]]))
        } else if (kind[[3]] > kind[[2]]) {
          msg <- sprintf("%s: %d more %s in the database than reported saved", w$tag, kind[[3]] - kind[[2]], kind[[1]])
          if (w$n_failures > 0) {
            review <- c(review, paste0(msg, " (a write interrupted by an error was committed after all; ",
                                       "check the failures at those times)"))
          } else fail <- c(fail, msg)
        }
      }
      if (w$went_back > 0) fail <- c(fail, sprintf("%s saw the change counter go back %d time(s)", w$tag, w$went_back))
      if (!is.null(w$note)) fail <- c(fail, paste0(w$tag, ": ", w$note))
    }
    #change counter against the commits of every process (complete when every PC of the run has finished and nobody
    #else wrote in the meantime)
    if (length(coords) && all(vapply(workers, function(w) isTRUE(w$hooked), logical(1)))) {
      s0 <- min(vapply(coords, function(c0) as.numeric(c0$change_seq_start), numeric(1)))
      s1 <- max(vapply(coords, function(c0) as.numeric(c0$change_seq_end), numeric(1)))
      commits <- sum(vapply(workers, function(w) as.numeric(w$tx_ok), numeric(1)))
      t_start <- min(vapply(coords, function(c0) c0$started, character(1)))
      t_end <- max(vapply(coords, function(c0) c0$ended, character(1)))
      others <- lcqc_db_read(db, function(con) {
        DBI::dbGetQuery(con, "SELECT DISTINCT by_login FROM event WHERE at >= ? AND at <= ?",
                        params = list(t_start, t_end))$by_login
      })
      others <- setdiff(others, vapply(workers, `[[`, character(1), "login"))
      say(sprintf("Change counter: %s -> %s (+%s); commits reported by the processes: %s", s0, s1, s1 - s0, commits))
      if (length(others)) {
        say("  Not compared: others wrote during the run (", paste(others, collapse = ", "), ").")
      } else if (s1 - s0 != commits) {
        msg <- sprintf("the change counter rose by %s but the processes committed %s transactions", s1 - s0, commits)
        if (sum(vapply(workers, function(w) w$n_failures, numeric(1))) > 0) {
          review <- c(review, msg)
        } else {
          fail <- c(fail, msg)
        }
      }
    }
    say("")

    #3. Totals, busy retries, failures, timings
    tot <- function(f) sum(vapply(workers, f, numeric(1)))
    ops <- names(workers[[1]]$stats)
    say("Operations (all processes):")
    say(sprintf("  %-12s %7s %7s %9s %6s %7s %8s %8s %8s", "operation", "tried", "ok", "expected", "busy", "failed",
                "med ms", "p95 ms", "max ms"))
    for (op in ops) {
      g <- function(k) tot(function(w) as.numeric(w$stats[[op]][[k]]))
      mx <- function(k) {
        v <- suppressWarnings(max(vapply(workers, function(w) as.numeric(w$stats[[op]][[k]] %||% NA), numeric(1)),
                                  na.rm = TRUE))
        if (is.finite(v)) format(v) else "-"
      }
      say(sprintf("  %-12s %7d %7d %9d %6d %7d %8s %8s %8s", op, g("n"), g("ok"), g("expected"), g("busy"), g("failed"),
                  mx("ms_median"), mx("ms_p95"), mx("ms_max")))
    }
    say("  (med and p95: the highest of the processes; expected = refusals the rules are meant to give)")
    ex <- unlist(lapply(workers, function(w) unlist(w$expected_classes)))
    if (length(ex)) {
      ex <- tapply(ex, names(ex), sum)
      say("  Expected refusals: ", paste(sprintf("%s %d", names(ex), ex), collapse = ", "))
    }
    w_busy <- tot(function(w) as.numeric(w$tx_busy))
    busy_all <- tot(function(w) as.numeric(w$busy_mapped))
    busy_fail <- tot(function(w) sum(vapply(w$stats, function(s) as.numeric(s$busy), numeric(1))))
    n_fail <- tot(function(w) sum(vapply(w$stats, function(s) as.numeric(s$failed), numeric(1))))
    tx_all <- tot(function(w) as.numeric(w$tx_attempts))
    say(sprintf(paste0("Write transactions: %d tried, %d committed; busy after the busy timeout: %d write attempt(s) ",
                       "(retried inside lcqc_db_write), %d read attempt(s) (retried inside lcqc_db_read)"),
                tx_all, tot(function(w) as.numeric(w$tx_ok)), w_busy, max(busy_all - w_busy, 0)))
    say(sprintf("Operations that failed: %d busy after all retries, %d other", busy_fail, n_fail))
    snaps <- unlist(lapply(workers, function(w) if (length(w$snapshots)) w$snapshots$lock_ms))
    if (length(snaps)) say(sprintf("Backup snapshots under load: %d, lock time median %s ms, max %s ms", length(snaps),
                                   round(stats::median(snaps)), round(max(snaps))))
    sk <- unlist(lapply(workers, function(w) w$clock_skew_s))
    sk <- sk[!is.na(sk)]
    if (length(sk)) say(sprintf("Clock difference to the file server: up to %s s", round(max(abs(sk)))))
    fl <- do.call(rbind, lapply(workers, function(w) {
      if (!length(w$failures)) return(NULL)
      d <- as.data.frame(w$failures, stringsAsFactors = FALSE)
      d$tag <- w$tag
      d
    }))
    if (!is.null(fl) && nrow(fl)) {
      fl <- fl[order(fl$at), , drop = FALSE]
      say("Failures (first 30, oldest first):")
      for (i in seq_len(min(nrow(fl), 30))) say("  ", fl$at[i], " ", fl$tag[i], " ", fl$op[i], " ", fl$class[i], ": ",
                                                substr(gsub("\\s+", " ", fl$message[i]), 1, 150))
    }
    if (busy_fail > 0) review <- c(review, sprintf("%d operation(s) failed as busy after all retries", busy_fail))
    if (n_fail > 0) review <- c(review, sprintf(paste0("%d operation(s) failed with an error (expected only while ",
                                                       "the network was cut on purpose)"), n_fail))
    if (!all(vapply(workers, function(w) isTRUE(w$hooked), logical(1)))) {
      say("Note: commits and busy retries could not be counted with this lcqc version.")
    }
  }
  say("")
  verdict <- if (length(fail)) "FAIL" else if (length(review)) "REVIEW" else "PASS"
  say("VERDICT: ", verdict)
  for (x in fail) say("  FAIL: ", x)
  for (x in review) say("  REVIEW: ", x)
  rf <- file.path(o$out, sprintf("report-%s-%s.txt", st_computer(), format(Sys.time(), "%Y%m%d-%H%M%S")))
  writeLines(lines, rf, useBytes = TRUE)
  cat("Report written to ", rf, "\n", sep = "")
  invisible(verdict)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Main
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

if (!interactive()) {
  o <- tryCatch(st_args(), error = function(e) {
    cat("Usage error: ", conditionMessage(e), "\nSee the comments at the top of this script.\n", sep = "")
    quit(save = "no", status = 2)
  })
  if (!is.null(o$worker)) {
    st_worker(o)
    quit(save = "no", status = 0)
  }
  verdict <- st_coordinator(o)
  quit(save = "no", status = if (identical(verdict, "FAIL")) 1 else 0)
}
