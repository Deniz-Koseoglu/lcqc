#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#HEADLESS ENGINE: ONE FILE PROCESSED AS THE APP PROCESSES IT (design/phase3_certificates_spec.md 3.2-3.4, WP2 stage C).
#lcqc_process() runs the steps of a method on one chromatogram file without Shiny: each step's call comes from
#lcqc_step_args() (R/engine_args.R), the results are put together into the same results bundle the app saves
#(lcqc_results_bundle_legacy() over the state the app would hold), with the named-peak identification, the
#specification results and the review flags of Phase 3 on top. lcqc_run_write() keeps a run as an analysis file of
#format 2 ("batch-made": the raw file, the settings, the per-run values, the method and the results, no Shiny state);
#lcqc_run_replay() processes such a file again and compares the results. lcqc_file_meta() reads what a chromatogram
#file says about itself (sample, acquisition time, method, vial, pressure) for the batch plan.
#
#Run semantics (inventory design/phase3_engine_inventory.md 15.5): read, baseline and smooth always run (detection
#needs them in the app); an error in read, baseline, smooth, detect or integ stops the run; an error in a later step
#gives the blocking flag error:<step> and the other steps still run, as the app's separate buttons do. A refusal of
#the app (a blank dead time, too few peaks, ...) is no error: the step has no result and a note in the log. Nothing is
#printed: the cat() output of the chrom_* functions is captured, their warnings go to the run log.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#The version of the results bundle the engine writes (the app's own bundle stays version 1)
.lcqc_run_bundle_version <- 2L

#The steps whose error stops a run (the later tabs need their results)
.lcqc_run_fatal_steps <- c("read", "baseline", "smooth", "detect", "integ")

#The name a blank injection given as a data frame has among the raw files of a run (it is no file: its R
#serialization is kept, type "data.frame")
.lcqc_run_blank_df_name <- "blank (data frame)"

#Stop lcqc_process() for an argument it cannot use: class lcqc_process_args (with $arg, the argument's name), so that a
#batch can tell a wrong call from a failed step.
.lcqc_process_arg <- function(arg, message) {
  .lcqc_abort("lcqc_process_args", message, arg = arg)
}

#Calls f() with its cat() output captured and its warnings and messages collected (not shown): list(value, warnings,
#messages). An error is passed on (with the warnings collected so far as its attribute 'warnings').
.lcqc_run_quiet <- function(f) {
  warns <- character(0)
  msgs <- character(0)
  val <- NULL
  res <- tryCatch({
    utils::capture.output(val <- withCallingHandlers(f(),
      warning = function(w) { warns <<- c(warns, conditionMessage(w)); invokeRestart("muffleWarning") },
      message = function(m) { msgs <<- c(msgs, sub("\n$", "", conditionMessage(m))); invokeRestart("muffleMessage") }))
    NULL
  }, error = function(e) e)
  if (inherits(res, "error")) {
    attr(res, "warnings") <- warns
    stop(res)
  }
  list(value = val, warnings = warns, messages = msgs)
}

#Calls f() and puts the caller's random-number state back afterwards. The app deconvolves in a separate R process
#(callr), so its own session's random numbers are untouched; in the engine chrom_icf() runs in this process, and its
#optimisers that draw random numbers (SANN) would advance the caller's stream.
.lcqc_run_keep_seed <- function(f) {
  env <- globalenv()
  had <- exists(".Random.seed", envir = env, inherits = FALSE)
  old <- if (had) get(".Random.seed", envir = env, inherits = FALSE) else NULL
  on.exit({
    if (had) {
      assign(".Random.seed", old, envir = env)
    } else if (exists(".Random.seed", envir = env, inherits = FALSE)) {
      rm(".Random.seed", envir = env)
    }
  }, add = TRUE)
  f()
}

#The steps a run makes, in their fixed order: read, baseline and smooth always (15.5), then the steps asked for
#(a vector or one comma-separated text; unknown names are an error)
.lcqc_run_steps <- function(steps) {
  s <- trimws(unlist(strsplit(as.character(unlist(steps)), ",", fixed = TRUE)))
  s <- s[nzchar(s) & !is.na(s)]
  #(the steps of a method version; "read" is taken too, as it always runs, so that the steps of a run (run$steps) can
  #be passed again)
  bad <- setdiff(s, c("read", .lcqc_method_steps))
  if (length(bad)) {
    .lcqc_process_arg("steps", paste0("Unknown step(s): ", paste(bad, collapse = ", "), ". Steps: ",
                                      paste(.lcqc_method_steps, collapse = ", "), "."))
  }
  .lcqc_engine_steps[.lcqc_engine_steps %in% c("read", "baseline", "smooth", s)]
}

#The method part of a run: list(version_uid, peaks, specs, cert, conditions, steps), from lcqc_db_method_definition()
#(its version row gives the uid) or a list with these names; NULL = settings only.
.lcqc_run_method <- function(method) {
  if (is.null(method)) return(NULL)
  if (!is.list(method)) .lcqc_process_arg("method", "'method' must be NULL or a list (lcqc_db_method_definition() or list(peaks, specs)).")
  df <- function(x) if (is.data.frame(x) && nrow(x)) x else NULL
  uid <- method$version_uid %||% (if (is.data.frame(method$version) && nrow(method$version)) method$version$uid[1]
                                  else if (is.list(method$version)) method$version$uid)
  list(version_uid = if (length(uid)) as.character(uid[1]) else NA_character_,
       peaks = df(method$peaks), specs = df(method$specs),
       cert = if (is.list(method$cert)) method$cert else list(),
       conditions = if (is.list(method$conditions)) method$conditions else list(),
       steps = method$steps)
}

#The column values a run uses (R10), as the tab-8 inputs hold them: ctx$column / ctx$conditions$flow, else the
#settings' number, else the default
.lcqc_run_column_inputs <- function(s, column, conditions, defaults) {
  cv <- function(v, ...) .lcqc_engine_colval(s, v, c("perf", ...), defaults)
  list(`performance-tplate_len` = cv(column$len_mm, "tplate", "len", "value"),
       `performance-tplate_dp` = cv(column$dp_um, "tplate", "dp", "value"),
       `performance-addmets_len` = cv(column$len_mm, "addmets", "len", "value"),
       `performance-addmets_id` = cv(column$id_mm, "addmets", "id", "value"),
       `performance-addmets_dp` = cv(column$dp_um, "addmets", "dp", "value"),
       `performance-addmets_flow` = cv(conditions$flow, "addmets", "flow", "value"))
}

#The metadata tab 1 publishes for a file (sync$infile$metadata; T1:2031-2054), from the reader's metadata
.lcqc_run_infile_md <- function(name, raw_md, csv) {
  if (csv || !is.list(raw_md)) raw_md <- list()
  g <- function(...) {
    for (k in c(...)) {
      v <- raw_md[[k]]
      if (!is.null(v) && length(v) && !is.na(v[1]) && nzchar(trimws(as.character(v[1])))) return(trimws(as.character(v[1])))
    }
    NA_character_
  }
  ext <- tolower(tools::file_ext(name))
  src <- switch(ext, txt = "ascii", lcd = "lcd", gcd = "lcd", qgd = "qgd", cdf = "cdf", csv = "csv", NA_character_)
  app <- g("Application Name")
  if (ext %in% c("lcd", "gcd") && !is.na(app) && grepl("LCsolution", app, ignore.case = TRUE)) src <- "qgd"
  list(file_name = name, sample_name = g("Sample Name"), sample_id = g("Sample ID"), acquired_raw = g("Acquired"),
       acquired_source = src, instrument_name = g("Instrument Name", "System Name", "Instrument"),
       signal_unit = g("Intensity Units", "Detector Unit"))
}

#The analysis content the app would hold after the run (the 'sync' values of the steps, the files kept in the state,
#the inputs the bundle reads), so that the bundle is made by the same function as the app's
#(lcqc_results_bundle_legacy()). 'outputs': the results of the steps (those of the run by default).
.lcqc_run_content <- function(run, outputs = run$outputs) {
  o <- outputs
  csv <- identical(run$format, "csv")
  fe <- list(name = run$file$name, type = "", src = "engine", bytes = run$file$bytes, md5 = run$file$md5)
  state <- list(infile.files = if (csv) list(csv = fe) else list(shim = fe))
  if (is.list(run$blank) && is.raw(run$blank$bytes)) {
    state[["peak_detect.blank"]] <- list(name = run$blank$name, file = list(name = run$blank$name, bytes = run$blank$bytes,
                                                                            md5 = run$blank$md5))
  }
  inputs <- run$inputs
  #(the file is the one in use whatever the method's data source says: the engine picks the reader from the file)
  s <- run$settings_used
  if (is.list(s$dimp)) s$dimp$dataSource <- NULL
  sync <- list(
    infile = list(chromatogram = run$chrom, metadata = .lcqc_run_infile_md(run$file$name, o$read$metadata, csv)),
    baseline = list(corrected_data = o$baseline, completed = !is.null(o$baseline)),
    peak_detection = list(outputs = o$detect, excluded_peaks = integer(0)),
    integration = list(outputs = o$integ),
    deconvolution = list(outputs = o$dconv),
    symmetry = list(outputs = o$psym),
    metrics = list(tplate_outputs = o$tplate, res_outputs = o$res, pv_outputs = o$pv, retf_outputs = o$retf,
                   sepf_outputs = o$sepf, addmets_outputs = o$addmets))
  list(settings = s, inputs = inputs, state = state, sync = sync)
}

#The final peak table of the outputs so far (the bundle's rule: the integration, else the detection)
.lcqc_run_peaks <- function(outputs) {
  b <- lcqc_results_bundle_legacy(list(sync = list(peak_detection = list(outputs = outputs$detect),
                                                   integration = list(outputs = outputs$integ))))
  b$peaks
}

#The identification of the named peaks of a method (NULL without named peaks)
.lcqc_run_ident <- function(outputs, method) {
  if (is.null(method) || is.null(method$peaks)) return(NULL)
  pk <- .lcqc_run_peaks(outputs)
  if (!is.data.frame(pk)) pk <- data.frame(peak_no = integer(), rt = numeric(), area = numeric(), area_pct = numeric())
  lcqc_identify_peaks(pk, method$peaks, unassigned_max_pct = method$cert$unassigned_max_pct %||% 0.5)
}

#' @title Process a chromatogram file without the app
#'
#' @description Runs the processing steps of a method on one chromatogram file, exactly as the LCQC app does when the
#' method is applied and each step's \emph{Apply} or \emph{Calculate} button is pressed in turn: reading the file,
#' baseline correction, smoothing, peak detection, integration, and the steps of the method from deconvolution to the
#' column metrics. With a method version that has named peaks and specifications, the peaks are identified, the
#' specifications evaluated and the review flags raised, as a batch needs them.
#'
#' @param file The path of the chromatogram file (CSV or other delimited text, Shimadzu ASCII export or binary
#' \code{.lcd}/\code{.gcd}/\code{.qgd}, ANDI netCDF).
#' @param settings The method settings: a \code{list} as a method file or a method version's \code{settings_json} holds
#' them, or the path of a method file (JSON). They are upgraded with \code{\link{lcqc_settings_upgrade}} (as a method
#' file) and completed with the defaults, as a fresh app session holds them after loading the file.
#' @param method \code{NULL} (the settings only), or the method version: \code{\link{lcqc_db_method_definition}()}, or
#' a \code{list} with \code{peaks} (named peaks, rows of \code{method_peak}), \code{specs} (specifications, rows of
#' \code{method_spec}), \code{cert} (certificate choices, e.g. \code{unassigned_max_pct}), \code{conditions} (test
#' conditions: \code{mp}, \code{flow}, \code{temp}, \code{inj}, \code{sp}, \code{wl}, \code{bp_unit}, ...),
#' \code{steps} and \code{version_uid}.
#' @param column The column of this run: \code{list(len_mm, id_mm, dp_um)}; a value not given is the settings' (when it
#' is a number) or the default (120 mm, 8 mm, 5 micrometres).
#' @param conditions Run conditions: \code{list(mp, flow, temp, inj, sp, bp)} (as the report's test parameters); they
#' take the place of the method's conditions. \code{flow} (its first number) is also the flow rate of the additional
#' column metrics; \code{bp} is the back pressure that a \code{bp} specification is evaluated with.
#' @param blank \code{NULL}, or a blank injection for the signal-to-noise ratio of the peak detection: the path of a
#' chromatogram file, or a \code{data.frame(Time, Signal)} (kept in the run, and in a file of
#' \code{\link{lcqc_run_write}}, as its R serialization).
#' @param steps The steps to run: \code{NULL} (the method version's steps, or the steps derived from the method: see
#' details), or a character vector (or one comma-separated text) of \code{baseline}, \code{smooth}, \code{detect},
#' \code{integ}, \code{dconv}, \code{psym}, \code{tplate}, \code{res}, \code{pv}, \code{retf}, \code{sepf},
#' \code{addmets}, \code{visc}. Reading, baseline correction and smoothing always run.
#' @param format \code{"auto"} (from the file), or the format the file must have: \code{"csv"},
#' \code{"shimadzu_ascii"}, \code{"shimadzu_bin"} or \code{"andi"} (another format stops the run at \code{read}).
#' @param progress \code{NULL}, or a function called before each step with \code{(step, i, n)}.
#' @param peak_edits \code{NULL} (default), or the manual peak edits of this run: an edit log
#' (\code{\link{lcqc_peak_edits}}), or the \code{peak_edits} of a results bundle (\code{list(log, ...)}). Right after
#' the peak detection the log is applied with \code{\link{lcqc_peak_edit}(match = "exact", on_fail = "error")} and the
#' blank of the run, as tab 4 publishes an edited result; the later steps use the edited peaks. A per-run input: it is
#' not part of the settings or of \code{settings_sha256}. Batches never edit peaks.
#'
#' @return An object of class \code{lcqc_run}, a \code{list}:
#' \describe{
#'   \item{file}{\code{list(name, sha256, md5, size, bytes)} of the chromatogram file.}
#'   \item{metadata}{what the file says about itself (\code{\link{lcqc_file_meta}}).}
#'   \item{chrom}{the chromatogram processed (time and signal first, as the app passes it on).}
#'   \item{outputs}{the results of the steps, by step name: \code{read} (the reader's metadata and the chromatogram and
#'   columns used), \code{baseline} and \code{smooth} (data frames as the app keeps them), and the return values of
#'   \code{chrom_detect}, \code{chrom_skim} (\code{integ}), \code{chrom_icf} (\code{dconv}), \code{chrom_asym}
#'   (\code{psym}), \code{chrom_tplate}, \code{chrom_res}, \code{chrom_pv}, \code{chrom_retf}, \code{chrom_sepf},
#'   \code{chrom_addmets}, \code{chrom_visc}; \code{NULL} for a step that was not run, refused or failed.}
#'   \item{ident, unassigned}{the identification of the named peaks (\code{\link{lcqc_identify_peaks}}) and the
#'   detected peaks no window took; \code{NULL} without named peaks.}
#'   \item{bundle, summary}{the results bundle (version 2, \code{\link{lcqc_run_bundle}}) and
#'   \code{\link{lcqc_analysis_summary}} of it; \code{NULL} when a step that stops the run failed.}
#'   \item{spec, auto_verdict}{\code{\link{lcqc_spec_eval}} of the specifications and \code{\link{lcqc_spec_verdict}};
#'   \code{NULL} and \code{NA} without specifications.}
#'   \item{flags}{the review flags (\code{\link{lcqc_flags}}): those of the identification and evaluation,
#'   \code{target_short} (from the detection before any edit), \code{peak_edit} (with \code{peak_edits}), and
#'   \code{error:<step>} for each step that failed.}
#'   \item{log}{\code{data.frame(step, fun, seconds, notes, warning)}, one row per step run: the function called
#'   (\code{NA} for none), its time, the notes of \code{\link{lcqc_step_args}} (\code{"refused:<step> (...)"}, the dead
#'   time from the void marker, ...) and messages, the warnings (\code{NA} when none); the message of an error is in
#'   \code{notes} as \code{"error: ..."}.}
#'   \item{settings_sha256, match_sha256}{\code{\link{lcqc_settings_hash}} of the settings given, and the hash
#'   \code{\link{lcqc_method_match}} compares (without the peak-number fields and the tab-9 specification texts
#'   \code{rpr$spec_*} when the method has named peaks).}
#'   \item{results_digest}{\code{\link{lcqc_results_digest}} of the summary (\code{NA} without one).}
#'   \item{settings, settings_used}{the settings as given and as processed (upgraded and completed).}
#'   \item{method, column, conditions, blank, steps, format, inputs}{what the run was made with.}
#'   \item{seconds, lcqc_version, r_version, started_at}{the time the run took, the versions and when it started.}
#' }
#'
#' @details Each step's call is the one \code{\link{lcqc_step_args}} builds from the settings, so the results are those
#' of the app in a fresh session in which the method was applied before the file was loaded, with no peaks excluded by
#' hand (the equivalence test of the package compares the two on every reference chromatogram). The steps of a method
#' version without a list of its own are derived from it: baseline, detect, integ, tplate, and every step a
#' specification or a certificate choice needs (\code{retf} when there is a void marker); the same without a method.
#'
#' An error in reading, baseline correction, smoothing, peak detection or integration stops the run: the result has
#' the flag \code{error:<step>}, no bundle and no summary. An error in a later step gives its \code{error:<step>} flag
#' and the other steps still run. A step the app would refuse without an error (no dead time, too few peaks, nothing
#' to deconvolve) has no result and a \code{refused:<step>} note. With named peaks, the dead time of a step in "peak"
#' mode is the void marker's peak, the reference of relative retention the reference peak, and the pairs of Rs, alpha
#' and peak-to-valley ratio include the pairs the specifications name (\code{\link{lcqc_step_args}}).
#'
#' Nothing is printed and no warning is raised: the text output of the \code{chrom_*} functions and of the readers is
#' captured and their warnings are in \code{log$warning}. Plots are made as the app makes them (detection, integration,
#' symmetry). The caller's random-number state is left as it was (deconvolution may draw random numbers).
#'
#' An argument that cannot be used (no such file, settings that are not a list, an unknown step, a wrong blank, a
#' table that is not an edit log) stops with an error of class \code{lcqc_process_args} (field \code{arg}, the
#' argument's name) before anything is run. An edit log whose rows do not all apply to the detection stops the run
#' with the same class (\code{arg = "peak_edits"}); the run log holds one line per applied edit in the notes of
#' \code{detect}.
#'
#' @seealso \code{\link{lcqc_step_args}}, \code{\link{lcqc_run_bundle}}, \code{\link{lcqc_run_write}},
#' \code{\link{lcqc_file_meta}}
#' @export
#'
#' @examples
#' \donttest{
#' f <- system.file("extdata", "exlc1.csv", package = "lcqc")
#' run <- lcqc_process(f, list(), steps = c("detect", "integ", "tplate"))
#' run$summary$peaks
#' run$log[, c("step", "fun", "seconds")]
#' }
lcqc_process <- function(file, settings, method = NULL, column = list(), conditions = list(), blank = NULL, steps = NULL,
                         format = "auto", progress = NULL, peak_edits = NULL) {
  t_start <- proc.time()[["elapsed"]]
  started <- lcqc_now_utc()
  if (!is.character(file) || length(file) != 1 || is.na(file) || !file.exists(file) || dir.exists(file)) {
    .lcqc_process_arg("file", "'file' must be the path of a chromatogram file.")
  }
  if (is.character(settings) && length(settings) == 1 && file.exists(settings)) {
    settings <- jsonlite::read_json(settings)
  }
  if (is.null(settings)) settings <- list()
  if (!is.list(settings)) .lcqc_process_arg("settings", "'settings' must be a list of LCQC settings or the path of a method file.")
  if (is.null(column)) column <- list()
  if (is.null(conditions)) conditions <- list()
  if (!is.list(column)) .lcqc_process_arg("column", "'column' must be a list.")
  if (!is.list(conditions)) .lcqc_process_arg("conditions", "'conditions' must be a list.")
  #manual peak edits (PE4, peak editor spec 6.3): a per-run input, checked before anything is run
  pe_log <- NULL
  if (!is.null(peak_edits)) {
    if (is.list(peak_edits) && !is.data.frame(peak_edits) && is.data.frame(peak_edits$log)) peak_edits <- peak_edits$log
    pe_log <- tryCatch(lcqc_peak_edits(peak_edits), lcqc_peak_edit_error = function(e) {
      .lcqc_process_arg("peak_edits", paste("'peak_edits' is not an edit log:", conditionMessage(e)))
    })
    if (!nrow(pe_log)) pe_log <- NULL
  }
  meth <- .lcqc_run_method(method)
  #(the method's conditions, then the run's own)
  cond <- utils::modifyList(meth$conditions %||% list(), conditions)
  s <- if (isTRUE(attr(settings, "lcqc_upgraded"))) settings else .lcqc_engine_settings(settings)
  defaults <- .lcqc_default_settings()
  if (is.null(steps)) {
    steps <- .lcqc_method_steps_of(if (length(meth$steps)) paste(unlist(meth$steps), collapse = ",") else NULL,
                                   meth$specs, meth$cert, meth$peaks, s)
  }
  run_steps <- .lcqc_run_steps(steps)
  bytes <- readBin(file, "raw", file.size(file))
  blank_entry <- NULL
  blank_msg <- "'blank' must be NULL, the path of a chromatogram file or a data frame."
  if (is.character(blank)) {
    if (length(blank) != 1 || is.na(blank) || !file.exists(blank) || dir.exists(blank)) .lcqc_process_arg("blank", blank_msg)
    bb <- readBin(blank, "raw", file.size(blank))
    blank_entry <- list(name = basename(blank), bytes = bb, md5 = .lcqc_md5_raw(bb), sha256 = .lcqc_sha256_raw(bb),
                        type = "file")
  } else if (is.data.frame(blank)) {
    #(kept as its R serialization, so that a saved run holds the blank it was made with and replays with it)
    bb <- serialize(blank, connection = NULL, xdr = TRUE)
    blank_entry <- list(name = .lcqc_run_blank_df_name, bytes = bb, md5 = .lcqc_md5_raw(bb), sha256 = .lcqc_sha256_raw(bb),
                        type = "data.frame")
  } else if (!is.null(blank)) {
    .lcqc_process_arg("blank", blank_msg)
  }

  run <- list(file = list(name = basename(file), sha256 = .lcqc_sha256_raw(bytes), md5 = .lcqc_md5_raw(bytes),
                          size = length(bytes), bytes = bytes),
              metadata = NULL, chrom = NULL, outputs = list(), ident = NULL, unassigned = NULL, bundle = NULL,
              summary = NULL, spec = NULL, auto_verdict = NA_character_, flags = character(0), log = NULL,
              settings_sha256 = lcqc_settings_hash(settings), match_sha256 = NA_character_, results_digest = NA_character_,
              settings = settings, settings_used = s, method = meth, column = column, conditions = cond,
              blank = blank_entry, steps = run_steps, format = NA_character_, inputs = list(),
              seconds = NA_real_, lcqc_version = as.character(utils::packageVersion("lcqc")), r_version = R.version.string,
              started_at = started)
  class(run) <- "lcqc_run"
  run$match_sha256 <- if (!is.null(meth$peaks)) .lcqc_settings_hash_core(settings) else run$settings_sha256
  run$metadata <- tryCatch(lcqc_file_meta(file), error = function(e) NULL)

  ctx <- list(file = file, name = basename(file), column = column, conditions = cond, specs = meth$specs)
  logs <- list()
  add_log <- function(step, fun, secs, notes, warns) {
    logs[[length(logs) + 1L]] <<- data.frame(step = step, fun = if (is.null(fun)) NA_character_ else fun, seconds = secs,
                                             notes = if (length(notes)) paste(notes, collapse = "\n") else NA_character_,
                                             warning = if (length(warns)) paste(unique(warns), collapse = "\n") else NA_character_,
                                             stringsAsFactors = FALSE)
  }
  call_fun <- function(fun, args) {
    f <- get(fun, envir = asNamespace("lcqc"), mode = "function")
    .lcqc_run_keep_seed(function() .lcqc_run_quiet(function() do.call(f, args)))
  }
  ident_done <- FALSE
  stopped <- FALSE
  pe_fail <- NULL

  for (i in seq_along(run_steps)) {
    step <- run_steps[i]
    if (is.function(progress)) progress(step, i, length(run_steps))
    #(the identification is made from the final peak table, before the first step that uses named peaks)
    if (!ident_done && !step %in% c("read", "baseline", "smooth", "detect", "integ")) {
      run$ident <- .lcqc_run_ident(run$outputs, meth)
      ctx$ident <- run$ident
      ident_done <- TRUE
    }
    t0 <- proc.time()[["elapsed"]]
    fun <- NULL
    notes <- character(0)
    warns <- character(0)
    out <- tryCatch({
      res <- NULL
      if (step == "read") {
        a <- lcqc_step_args(s, "read", ctx)
        fun <- a$fun
        run$format <- a$format
        if (!identical(format, "auto") && !identical(format, a$format)) {
          .lcqc_engine_stop("read", "format", sprintf("the file is of format '%s', not '%s'", a$format, format))
        }
        q <- .lcqc_run_quiet(function() .lcqc_engine_read(a))
        rd <- q$value
        notes <- c(a$notes, q$messages)
        warns <- q$warnings
        run$chrom <- rd$chrom
        ctx$chrom <- rd$chrom
        ctx$read_used <- rd$used
        ctx$read_csv <- identical(a$format, "csv")
        if (!is.null(blank)) ctx$blank <- blank
        res <- list(metadata = if (is.list(rd$raw$metadata)) rd$raw$metadata else NULL, used = rd$used,
                    calls = lapply(rd$calls, function(x) x$fun))
      } else if (step == "baseline") {
        a <- lcqc_step_args(s, "baseline", ctx)
        fun <- a$fun
        notes <- a$notes
        ch <- ctx$chrom
        if (is.null(a$fun)) {
          res <- data.frame(Time = ch[[1]], Original_Signal = ch[[2]], Corrected_Signal = ch[[2]], Baseline = rep(0, nrow(ch)))
        } else {
          q <- call_fun(a$fun, a$args)
          warns <- q$warnings
          notes <- c(notes, q$messages)
          res <- data.frame(Time = ch[[1]], Original_Signal = q$value$Original_Signal, Corrected_Signal = q$value$Corrected_Signal,
                            Baseline = q$value$Baseline)
        }
        ctx$prev$baseline <- res
        ctx$baseline_applied <- list(method = a$applied$method, params = a$applied$params)
      } else if (step == "smooth") {
        a <- lcqc_step_args(s, "smooth", ctx)
        fun <- a$fun
        notes <- a$notes
        cd <- ctx$prev$baseline
        sm <- cd$Corrected_Signal
        if (!is.null(a$fun)) {
          if (!is.null(a$width)) {
            qw <- tryCatch(call_fun(a$width$fun, a$width$args), error = function(e) {
              .lcqc_engine_stop("smooth", "auto_width", paste("the smoothing points and passes could not be estimated:",
                                                              conditionMessage(e)))
            })
            warns <- c(warns, qw$warnings)
            a$args$pts <- as.numeric(qw$value["points"])
            a$args$passes <- as.numeric(qw$value["passes"])
            fun <- paste(a$width$fun, a$fun, sep = "+")
          }
          q <- call_fun(a$fun, a$args)
          warns <- c(warns, q$warnings)
          notes <- c(notes, q$messages)
          sm <- q$value
        }
        res <- data.frame(Time = cd$Time, Original_Signal = cd$Original_Signal, Corrected_Signal = cd$Corrected_Signal,
                          Smoothed_Signal = sm)
        ctx$smoothing_applied <- a$applied
      } else {
        a <- lcqc_step_args(s, step, ctx)
        fun <- a$fun
        notes <- a$notes
        if (!is.null(a$fun)) {
          q <- call_fun(a$fun, a$args)
          warns <- q$warnings
          notes <- c(notes, q$messages)
          res <- q$value
          if (step == "detect") {
            if (!is.list(res) || !is.list(res$results) || is.null(res$results$Peak_Extents)) {
              .lcqc_engine_stop("detect", "result", "peak detection returned no peak table")
            }
            npk <- suppressWarnings(as.numeric(a$args$npeaks))
            #(target_short from the base, before any edit)
            if (identical(.es_chr(s, "pdet", "mode", "selected"), "target") && length(npk) == 1 && is.finite(npk) &&
                NROW(res$results$Peak_Extents) < npk) {
              run$flags <- c(run$flags, "target_short")
            }
            if (!is.null(pe_log)) {
              #the edit log applied to the detection as tab 4 publishes it: every row must apply where it was made
              ed <- tryCatch(.lcqc_run_quiet(function() {
                lcqc_peak_edit(res, pe_log, match = "exact", on_fail = "error", blank = a$args$blank, plot = FALSE)
              }), error = function(e) e)
              if (inherits(ed, "error")) {
                pe_fail <- ed
                stop("the manual peak edits could not be applied: ", conditionMessage(ed), call. = FALSE)
              }
              res <- ed$value
              warns <- c(warns, ed$warnings)
              notes <- c(notes, paste("peak edit:", lcqc_peak_edit_text(res)))
              run$flags <- c(run$flags, "peak_edit")
            }
            ctx$prev$detect <- res
          } else if (step == "integ") {
            ctx$prev$integ <- res
          } else if (step == "dconv") {
            #(as the app's job keeps it: the per-peak model columns dropped, the models of the run recorded)
            if (is.data.frame(res$main_data)) res$main_data <- res$main_data[, !grepl("^peak_", colnames(res$main_data)), drop = FALSE]
            res$icf_method <- a$args$method
          } else if (step == "tplate") {
            pe <- ctx$prev$detect$results$Peak_Extents
            if (identical(a$args$t0_mode, "peak") && !is.null(res$information)) {
              res$information <- sub("retention time of peak [0-9.]+ \\(",
                                     paste0("retention time of peak ", pe$peak[as.integer(a$args$t0)], " ("), res$information)
            }
            if (!is.null(res$results)) rownames(res$results) <- NULL
          }
        }
      }
      res
    }, error = function(e) e)
    secs <- proc.time()[["elapsed"]] - t0
    if (!is.null(pe_fail)) {
      .lcqc_process_arg("peak_edits", paste("The manual peak edits could not be applied to the detection:",
                                            conditionMessage(pe_fail)))
    }
    if (inherits(out, "error")) {
      warns <- c(warns, attr(out, "warnings"))
      add_log(step, fun, secs, c(notes, paste("error:", conditionMessage(out))), warns)
      run$outputs[step] <- list(NULL)
      run$flags <- c(run$flags, paste0("error:", step))
      if (step %in% .lcqc_run_fatal_steps) {
        stopped <- TRUE
        break
      }
      next
    }
    add_log(step, fun, secs, notes, warns)
    run$outputs[step] <- list(out)
  }

  run$log <- if (length(logs)) do.call(rbind, logs) else
    data.frame(step = character(), fun = character(), seconds = numeric(), notes = character(), warning = character())
  #(the column values used, and the run's test conditions as the report's inputs hold them)
  run$inputs <- .lcqc_run_column_inputs(s, column, cond, defaults)
  for (k in intersect(c("mp", "flow", "temp", "inj", "sp", "bp"), names(cond))) {
    v <- as.character(unlist(cond[[k]]))
    if (length(v) && !is.na(v[1])) run$inputs[[paste0("rep-tpars_", k)]] <- v[1]
  }
  if (!stopped) {
    if (!ident_done) {
      run$ident <- .lcqc_run_ident(run$outputs, meth)
      ctx$ident <- run$ident
    }
    run$unassigned <- if (is.data.frame(run$ident)) attr(run$ident, "unassigned") else NULL
    run$bundle <- lcqc_run_bundle(run)
    run$summary <- lcqc_analysis_summary(run$bundle, list(lcqc_version = run$lcqc_version, r_version = run$r_version,
                                                          format_version = 2L))
    run$results_digest <- lcqc_results_digest(run$summary$peaks, run$summary$results)
    id_flags <- if (is.data.frame(run$ident)) attr(run$ident, "flags") else character(0)
    if (!is.null(meth$specs)) {
      ident <- run$ident
      if (!is.data.frame(ident)) ident <- data.frame(peak_id = integer(), peak_no = integer(), flag = character())
      rv <- list(bp_unit = meth$conditions$bp_unit %||% "bar")
      bp <- .lcqc_num1(conditions$bp)
      if (!is.na(bp)) rv$bp <- bp
      run$spec <- lcqc_spec_eval(run$summary, ident, meth$specs, run_values = rv)
      run$auto_verdict <- lcqc_spec_verdict(run$spec, meth$specs)
      id_flags <- attr(run$spec, "flags")
    }
    run$flags <- c(id_flags, run$flags)
    run$bundle$run$flags <- unique(run$flags)
  }
  run$flags <- unique(run$flags)
  run$seconds <- proc.time()[["elapsed"]] - t_start
  run
}

#' @title Results bundle of an engine run
#'
#' @description Builds the results bundle (version 2) of a run of \code{\link{lcqc_process}}: the Phase 2 bundle the
#' app saves (made by the same function, \code{\link{lcqc_results_bundle_legacy}}, from the state the app would hold),
#' with the identification of the named peaks and the run information.
#'
#' @param run An \code{lcqc_run}.
#'
#' @return The bundle of \code{\link{lcqc_results_bundle_legacy}} with \code{bundle_version = 2L} and \code{ident}
#' (the identification, a \code{data.frame}, or \code{NULL}), \code{unassigned} (the detected peaks no window took),
#' \code{conditions$wl} (the detection of the method's conditions, or \code{NA}) and \code{run = list(engine = TRUE,
#' batch_uid, item_seq, flags)} (\code{batch_uid} and \code{item_seq} \code{NA} until \code{\link{lcqc_run_write}} is
#' given a batch). \code{settings} are the settings as given to \code{lcqc_process()}. \code{peaks$peak_name} stays the
#' name the file gives (vendor peak tables), so that \code{\link{lcqc_results_digest}} means what it meant in LCQC
#' 1.3.0; the names of the method are in \code{ident}.
#'
#' @details \code{\link{lcqc_analysis_summary}} reads bundles of versions 1 and 2 alike (the new elements are not
#' part of the summary or of the results digest). The bundle of a run whose reading, baseline, smoothing, detection or
#' integration failed is \code{NULL}.
#'
#' @seealso \code{\link{lcqc_process}}, \code{\link{lcqc_analysis_summary}}
#' @export
lcqc_run_bundle <- function(run) {
  if (!inherits(run, "lcqc_run")) stop("'run' must be the result of lcqc_process().", call. = FALSE)
  if (any(paste0("error:", .lcqc_run_fatal_steps) %in% run$flags) && is.null(run$bundle)) return(NULL)
  if (!is.null(run$bundle)) return(run$bundle)
  b <- lcqc_results_bundle_legacy(.lcqc_run_content(run))
  b$settings <- run$settings
  b$bundle_version <- .lcqc_run_bundle_version
  id <- run$ident
  if (is.data.frame(id)) attributes(id) <- attributes(id)[c("names", "row.names", "class")]
  b["ident"] <- list(id)
  b["unassigned"] <- list(run$unassigned)
  wl <- .lcqc_txt1(run$method$conditions$wl)
  b$conditions$wl <- wl
  b$run <- list(engine = TRUE, batch_uid = NA_character_, item_seq = NA_integer_, flags = unique(run$flags))
  b
}

#' @export
#' @noRd
print.lcqc_run <- function(x, ...) {
  cat("<lcqc_run> ", x$file$name, " (", x$format, "), ", nrow(x$log), " steps in ", format(round(x$seconds, 2)), " s\n", sep = "")
  pk <- x$summary$peaks
  cat("  peaks: ", if (is.data.frame(pk)) nrow(pk) else "none", "; results digest: ", substr(x$results_digest, 1, 12), "\n", sep = "")
  if (!is.na(x$auto_verdict)) cat("  verdict: ", x$auto_verdict, "\n", sep = "")
  if (length(x$flags)) cat("  flags: ", paste(x$flags, collapse = ", "), "\n", sep = "")
  invisible(x)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Analysis files of format 2 (3.4): batch-made, no Shiny state
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#' @title Save an engine run as an analysis file
#'
#' @description Writes a run of \code{\link{lcqc_process}} as a complete analysis (\code{.lcqc} file) of format 2: a
#' batch-made analysis that holds the raw file, the settings, the per-run values, the method and the results, but no
#' state of the app.
#'
#' @param run An \code{lcqc_run} (a run whose reading, baseline, smoothing, detection or integration failed has no
#' results and cannot be saved).
#' @param file The path of the file to write.
#' @param registry \code{NULL}, or what the file says about its column (the Phase 2 \code{header$registry}).
#' @param batch \code{NULL}, or \code{list(uid, seq, group)}: the batch the run belongs to, its item number and its
#' replicate group.
#'
#' @return \code{file}, invisibly.
#'
#' @details The file is written with \code{\link{lcqc_analysis_file_write}}:
#' \preformatted{
#' header  = list(format = "lcqc-analysis", format_version = 2L, lcqc_version, saved_at, saved_by, computer,
#'                r_version, files = <name + md5>, registry, batch = list(uid, seq, group))
#' content = list(kind = "engine", raw_files = list(list(name, bytes, md5, role, type)), settings,
#'                per_run = list(column, conditions, serial, run_values),
#'                method = list(version_uid, peaks, specs, cert, conditions, steps), steps, results_bundle,
#'                run_log, results_digest)
#' }
#' \code{settings} are the settings as given to \code{lcqc_process()} (opening the file upgrades them again, as for
#' the run), \code{steps} the steps run, \code{raw_files} the chromatogram (role \code{"chromatogram"}) and the blank
#' injection (\code{"blank"}; \code{type} \code{"file"}, or \code{"data.frame"} for a blank given as a data frame, whose
#' bytes are its R serialization), so that \code{\link{lcqc_run_replay}} processes the file with the same blank. The
#' app's own analysis files stay format 1. LCQC before 1.4.0 refuses a format-2 file as made by a later version; the
#' app of 1.4.0 does not open one in the workbench yet (it says so).
#'
#' @seealso \code{\link{lcqc_run_replay}}, \code{\link{lcqc_analysis_file_read}}
#' @export
lcqc_run_write <- function(run, file, registry = NULL, batch = NULL) {
  if (!inherits(run, "lcqc_run")) stop("'run' must be the result of lcqc_process().", call. = FALSE)
  bundle <- lcqc_run_bundle(run)
  if (is.null(bundle)) {
    .lcqc_abort("lcqc_run_failed", "The run has no results (a step that stops the run failed): it cannot be saved.",
                flags = run$flags)
  }
  if (is.list(batch)) {
    bundle$run$batch_uid <- .lcqc_txt1(batch$uid)
    bundle$run$item_seq <- suppressWarnings(as.integer(.lcqc_num1(batch$seq)))
  }
  raw <- list(list(name = run$file$name, bytes = run$file$bytes, md5 = run$file$md5, role = "chromatogram", type = "file"))
  if (is.list(run$blank)) {
    raw[[2]] <- list(name = run$blank$name, bytes = run$blank$bytes, md5 = run$blank$md5, role = "blank",
                     type = run$blank$type %||% "file")
  }
  header <- list(format = LCQC_ANALYSIS_FORMAT, format_version = 2L, lcqc_version = run$lcqc_version,
                 saved_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"), saved_by = Sys.info()[["user"]],
                 computer = Sys.info()[["nodename"]], r_version = run$r_version,
                 files = lapply(raw, function(f) list(name = f$name, md5 = f$md5)))
  if (!is.null(registry)) header$registry <- registry
  if (!is.null(batch)) header$batch <- batch
  rv <- list()
  bp <- .lcqc_num1(run$conditions$bp)
  if (!is.na(bp)) rv$bp <- bp
  content <- list(kind = "engine", raw_files = raw, settings = run$settings,
                  per_run = list(column = run$column, conditions = run$conditions,
                                 serial = .lcqc_txt1(if (is.list(registry)) registry$serial else NULL), run_values = rv),
                  method = if (is.null(run$method)) NULL else run$method,
                  steps = setdiff(run$steps, c("read", "baseline", "smooth")),
                  results_bundle = bundle, run_log = run$log, results_digest = run$results_digest)
  lcqc_analysis_file_write(list(header = header, content = content), file)
}

#' @title Process a batch-made analysis again and compare its results
#'
#' @description Opens an analysis file of format 2 (\code{\link{lcqc_run_write}}) the way \emph{Open in workbench}
#' replays it: the raw file is processed again with the saved settings, per-run values and method
#' (\code{\link{lcqc_process}}), and the results digest is compared with the saved one.
#'
#' @param file The path of the \code{.lcqc} file, or what \code{\link{lcqc_analysis_file_read}} returned for it.
#'
#' @return A \code{list}: \code{run} (the new \code{lcqc_run}), \code{saved_digest}, \code{digest}, \code{same}
#' (\code{TRUE} when this LCQC computes the saved results, \code{FALSE} when it computes others: the app's chip then
#' turns amber; the saved results are kept), \code{saved_with} (the LCQC version that saved the file) and
#' \code{header}.
#'
#' @details Opening an analysis is lazy (spec 3.4): reading it (\code{lcqc_analysis_file_read()}) gives the stored
#' results without recomputing anything; this function is the replay. The raw files are written to a temporary folder
#' under their own names, so that the run reads them as it did. Manual peak edits saved in the file's results bundle
#' (\code{bundle$peak_edits}) are applied again (\code{peak_edits} of \code{\link{lcqc_process}}). An app analysis
#' file (format 1) has no engine content
#' and is refused (class \code{lcqc_run_not_engine}).
#'
#' @seealso \code{\link{lcqc_run_write}}, \code{\link{lcqc_process}}
#' @export
lcqc_run_replay <- function(file) {
  a <- if (is.list(file) && is.list(file$content)) file else lcqc_analysis_file_read(file)
  ct <- a$content
  if (!identical(ct$kind, "engine")) {
    .lcqc_abort("lcqc_run_not_engine", "This analysis was not made by the engine (a batch); open it in the app.")
  }
  dir <- tempfile("lcqc_replay_")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  inp <- .lcqc_content_run_inputs(ct, dir)
  run <- lcqc_process(inp$file, inp$settings, method = inp$method, column = inp$column, conditions = inp$conditions,
                      blank = inp$blank, steps = inp$steps, peak_edits = inp$peak_edits)
  list(run = run, saved_digest = .lcqc_txt1(ct$results_digest), digest = run$results_digest,
       same = identical(.lcqc_txt1(ct$results_digest), run$results_digest), saved_with = .lcqc_txt1(a$header$lcqc_version),
       header = a$header)
}

#What lcqc_process() needs to process the content of an analysis file again (PE4; used by lcqc_run_replay() and by
#the automatic verdict of an edited analysis, .lcqc_app_unedited_run()): the raw files are written to 'dir' under
#their own names. An engine file (format 2) gives its raw files, settings, per-run values, method and steps; an app
#file (format 1) gives the chromatogram file in use and the blank of tab 4 kept in its state, its settings, the column
#values of tab 8 and the test conditions of tab 9 (from its results bundle), no method and no steps. peak_edits: the
#log of the file's results bundle (NULL without edits). Returns list(file, settings, method, column, conditions,
#blank, steps, peak_edits); stops with class lcqc_analysis_empty when the content holds no chromatogram file.
.lcqc_content_run_inputs <- function(ct, dir) {
  put <- function(name, bytes, sub = NULL) {
    d <- if (is.null(sub)) dir else file.path(dir, sub)
    if (!dir.exists(d)) dir.create(d, recursive = TRUE)
    p <- file.path(d, basename(name))
    writeBin(bytes, p)
    p
  }
  if (identical(ct$kind, "engine")) {
    main <- NULL
    blank <- NULL
    for (f in ct$raw_files) {
      if (identical(f$role, "chromatogram") && is.null(main)) main <- put(f$name, f$bytes)
      if (identical(f$role, "blank")) {
        #(a blank given as a data frame: its serialization)
        blank <- if (identical(f$type, "data.frame")) unserialize(f$bytes) else put(f$name, f$bytes, "blank")
      }
    }
    if (is.null(main)) .lcqc_abort("lcqc_analysis_empty", "The analysis file holds no chromatogram file.")
    pr <- if (is.list(ct$per_run)) ct$per_run else list()
    pe <- ct$results_bundle$peak_edits
    return(list(file = main, settings = ct$settings, method = ct$method, column = pr$column %||% list(),
                conditions = pr$conditions %||% list(), blank = blank, steps = ct$steps %||% ct$method$steps,
                peak_edits = if (is.list(pe)) pe$log else NULL))
  }
  bundle <- if (is.list(ct$results_bundle)) ct$results_bundle else lcqc_results_bundle_legacy(ct)
  state <- if (is.list(ct$state)) ct$state else list()
  files <- state[["infile.files"]]
  src <- .lcqc_txt1(if (is.list(ct$settings$dimp)) .lcqc_setting_val(ct$settings$dimp$dataSource) else NULL)
  main <- NULL
  if (is.list(files)) {
    keys <- c("shim", "csv")
    if (!is.na(src) && grepl("CSV", src, ignore.case = TRUE)) keys <- c("csv", "shim")
    for (k in keys) {
      e <- files[[k]]
      if (is.list(e) && is.raw(e$bytes)) { main <- put(e$name %||% paste0("chromatogram.", k), e$bytes); break }
    }
  }
  if (is.null(main)) .lcqc_abort("lcqc_analysis_empty", "The analysis file holds no chromatogram file.")
  blank <- NULL
  b <- state[["peak_detect.blank"]]
  if (is.list(b) && is.list(b$file) && is.raw(b$file$bytes)) {
    blank <- put(.lcqc_txt1(b$file$name) %|na|% (.lcqc_txt1(b$name) %|na|% "blank"), b$file$bytes, "blank")
  } else if (is.list(b) && is.character(b$file) && length(b$file) == 1L && file.exists(b$file)) {
    blank <- b$file
  }
  keep <- function(x) { x <- x[!vapply(x, function(v) is.null(v) || !length(v) || all(is.na(v)), logical(1))]; x }
  column <- keep(as.list(bundle$column[intersect(c("len_mm", "id_mm", "dp_um"), names(bundle$column))]))
  conditions <- keep(as.list(bundle$conditions))
  pe <- bundle$peak_edits
  list(file = main, settings = ct$settings %||% list(), method = NULL, column = column, conditions = conditions,
       blank = blank, steps = NULL, peak_edits = if (is.list(pe)) pe$log else NULL)
}

#The run of an analysis file WITHOUT its manual peak edits (PE4, the automatic verdict of peak editor spec 6.1): the
#content's raw chromatogram, settings, blank and per-run values processed by lcqc_process(peak_edits = NULL);
#method: a method definition (lcqc_db_method_definition()) whose steps and named peaks the run uses (NULL: the
#file's own, for an engine file). The engine has no peak exclusions and no hand-picked pairs. Returns the lcqc_run.
.lcqc_unedited_run <- function(ct, method = NULL) {
  dir <- tempfile("lcqc_unedited_")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  inp <- .lcqc_content_run_inputs(ct, dir)
  lcqc_process(inp$file, inp$settings, method = method %||% inp$method, column = inp$column,
               conditions = inp$conditions, blank = inp$blank, steps = if (is.null(method)) inp$steps else NULL,
               peak_edits = NULL)
}

#An app analysis file (format 1) processed again by the engine WITH the edit log of its results bundle (PE4, peak
#editor spec 6.3 and 8: the equivalence of an edited app file): as .lcqc_unedited_run(), with peak_edits = the log.
.lcqc_app_file_process <- function(ct, method = NULL, steps = NULL) {
  dir <- tempfile("lcqc_appfile_")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  inp <- .lcqc_content_run_inputs(ct, dir)
  lcqc_process(inp$file, inp$settings, method = method %||% inp$method, column = inp$column,
               conditions = inp$conditions, blank = inp$blank, steps = steps %||% inp$steps, peak_edits = inp$peak_edits)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#What a chromatogram file says about itself (3.2, 4.1)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#The back pressure a Shimadzu ASCII export holds in a status-trace section whose name says pressure (for example
#"[LC Status Trace(Pump A Pressure)]"): the median of its values times its intensity multiplier, with its unit;
#list(value = NA) when there is none.
.lcqc_ascii_pressure <- function(file) {
  none <- list(value = NA_real_, unit = NA_character_, source = NA_character_)
  x <- tryCatch(suppressWarnings(readLines(file, warn = FALSE, encoding = "UTF-8")), error = function(e) NULL)
  if (!length(x)) return(none)
  x <- sub("\r$", "", x)
  heads <- grep("^\\[", x, useBytes = TRUE)
  hit <- heads[grepl("pressure", x[heads], ignore.case = TRUE, useBytes = TRUE)]
  if (!length(hit)) return(none)
  h <- hit[1]
  nxt <- heads[heads > h]
  body <- x[(h + 1):(if (length(nxt)) nxt[1] - 1 else length(x))]
  kv <- strsplit(body, "\t|,|;")
  key <- vapply(kv, function(p) if (length(p)) trimws(p[1]) else "", character(1))
  val_of <- function(k) { i <- which(tolower(key) == tolower(k))[1]; if (is.na(i) || length(kv[[i]]) < 2) NA_character_ else trimws(kv[[i]][2]) }
  mult <- suppressWarnings(as.numeric(val_of("Intensity Multiplier")))
  if (!is.finite(mult)) mult <- 1
  unit <- val_of("Intensity Units")
  num <- lapply(kv, function(p) suppressWarnings(as.numeric(trimws(p))))
  rows <- vapply(num, function(v) length(v) >= 2 && all(is.finite(v[1:2])), logical(1))
  if (!any(rows)) return(none)
  v <- vapply(num[rows], function(z) z[2], numeric(1)) * mult
  list(value = stats::median(v), unit = if (is.na(unit) || !nzchar(unit)) NA_character_ else unit,
       source = gsub("^\\[|\\]$", "", x[h]))
}

#' @title What a chromatogram file says about itself
#'
#' @description Reads the sample, acquisition and instrument information a chromatogram file holds, for a batch plan:
#' the sample name and ID (where the serial of a column usually is), the acquisition time, the instrument, the
#' acquisition method, the vial and injection numbers and a back-pressure hint.
#'
#' @param file The path of the chromatogram file.
#' @param format \code{"auto"} (from the file, \code{\link{chrom_format}}), or the format: \code{"shimadzu_ascii"},
#' \code{"shimadzu_bin"}, \code{"andi"}, \code{"csv"}.
#'
#' @return A \code{list}: \code{file_name}, \code{format}, \code{sample_name}, \code{sample_id}, \code{acquired_raw}
#' (the acquisition time as the file writes it), \code{acquired_utc} and \code{acquired_tz_known}
#' (\code{\link{lcqc_acquired_utc}}), \code{acquired_source}, \code{instrument_name}, \code{signal_unit},
#' \code{acq_method} (the file name of the acquisition method), \code{acq_method_path} (as the file gives it),
#' \code{sequence_no}, \code{vial}, \code{injection_no}, \code{bp_hint} (a back pressure the file holds),
#' \code{bp_hint_unit} and \code{bp_hint_source}. Anything the file does not hold is \code{NA}.
#'
#' @details The sample, time and instrument fields are those the database stores for an analysis
#' (\code{.lcqc_raw_file_metadata()}, the same reader as the import of older files). By format:
#' \describe{
#'   \item{Shimadzu ASCII export}{\code{Method File} (acquisition method), \code{Vial#}, \code{Injection Count}
#'   (injection number, GC exports); the back pressure when the export has a status-trace section whose name says
#'   pressure (\code{[LC Status Trace(Pump A Pressure)]}): the median of its values, in its unit. LabSolutions writes
#'   no batch line number into the file: \code{sequence_no} is \code{NA}.}
#'   \item{Shimadzu binary (.lcd, .gcd, .qgd)}{\code{Method File} and \code{Vial#} of the file properties; no
#'   pressure (the status traces are not read).}
#'   \item{ANDI netCDF}{\code{detection_method_name} (method), \code{autosampler_position} (vial) and
#'   \code{injection_number} or \code{sequence_number} when the file has them; no pressure.}
#'   \item{CSV}{nothing but the file name.}
#' }
#'
#' @seealso \code{\link{lcqc_process}}
#' @export
#'
#' @examples
#' m <- lcqc_file_meta(system.file("extdata", "exlc_shim1.txt", package = "lcqc"))
#' m[c("sample_name", "acquired_raw", "instrument_name", "acq_method", "vial")]
lcqc_file_meta <- function(file, format = "auto") {
  if (!is.character(file) || length(file) != 1 || !file.exists(file)) stop("'file' must be the path of a chromatogram file.", call. = FALSE)
  fmt <- if (identical(format, "auto")) tryCatch(chrom_format(file), error = function(e) NA_character_) else format
  if (is.na(fmt) || fmt %in% c("delim", "csv")) fmt <- if (is.na(fmt) && !grepl("\\.(csv|txt|tsv)$", file, ignore.case = TRUE)) NA_character_ else "csv"
  out <- list(file_name = basename(file), format = fmt, sample_name = NA_character_, sample_id = NA_character_,
              acquired_raw = NA_character_, acquired_utc = NA_character_, acquired_tz_known = NA,
              acquired_source = NA_character_, instrument_name = NA_character_, signal_unit = NA_character_,
              acq_method = NA_character_, acq_method_path = NA_character_, sequence_no = NA_integer_,
              vial = NA_character_, injection_no = NA_integer_, bp_hint = NA_real_, bp_hint_unit = NA_character_,
              bp_hint_source = NA_character_)
  if (identical(fmt, "csv")) {
    out$acquired_source <- "csv"
    return(out)
  }
  entry <- list(name = basename(file), bytes = readBin(file, "raw", file.size(file)))
  #(a Shimadzu file whose extension does not say its kind: the entry is named by the format)
  ext <- tolower(tools::file_ext(file))
  if (identical(fmt, "shimadzu_ascii") && ext != "txt") entry$name <- paste0(entry$name, ".txt")
  if (identical(fmt, "andi") && ext != "cdf") entry$name <- paste0(entry$name, ".cdf")
  fm <- .lcqc_raw_file_metadata(entry)
  for (k in c("sample_name", "sample_id", "acquired_raw", "acquired_source", "instrument_name", "signal_unit")) out[[k]] <- fm[[k]]
  if (!is.na(out$acquired_raw)) {
    u <- lcqc_acquired_utc(out$acquired_raw, out$acquired_source)
    out$acquired_utc <- u$at
    out$acquired_tz_known <- u$tz_known
  }
  raw <- attr(fm, "raw")
  g <- function(...) {
    for (k in c(...)) { v <- .lcqc_txt1(raw[[k]]); if (!is.na(v)) return(v) }
    NA_character_
  }
  int <- function(v) { v <- suppressWarnings(as.integer(sub("^\\D*(\\d+).*$", "\\1", v))); if (length(v) == 1) v else NA_integer_ }
  if (is.list(raw)) {
    mp <- g("Method File", "Method Name")
    out$acq_method_path <- mp
    out$acq_method <- if (is.na(mp)) NA_character_ else basename(gsub("\\\\", "/", mp))
    out$vial <- g("Vial#")
    if (identical(fmt, "shimadzu_ascii")) out$injection_no <- int(g("Injection Count"))
  }
  if (identical(fmt, "andi")) {
    ga <- tryCatch(.nc_read(file, header_only = TRUE)$gatts, error = function(e) NULL)
    a1 <- function(k) .lcqc_txt1(if (is.list(ga)) ga[[k]] else NULL)
    if (is.na(out$acq_method)) out$acq_method <- out$acq_method_path <- a1("detection_method_name")
    out$vial <- a1("autosampler_position")
    out$injection_no <- int(a1("injection_number"))
    out$sequence_no <- int(a1("sequence_number"))
  }
  if (identical(fmt, "shimadzu_ascii")) {
    p <- .lcqc_ascii_pressure(file)
    out$bp_hint <- p$value
    out$bp_hint_unit <- p$unit
    out$bp_hint_source <- p$source
  }
  out
}
