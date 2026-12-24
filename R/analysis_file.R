#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#COMPLETE ANALYSES (*.lcqc): the file format layer, moved out of the app (inst/shiny-app/utils/session_state.R) so
#that the database functions and scripts can read and write analysis files without Shiny (section 5.1 of
#design/phase2_database_spec.md). The bytes written are the same as before: the app's lcqc_analysis_write() and
#lcqc_analysis_read() now call these functions; the app keeps its own upgrades of old files (plate keys, detection
#mode) on top of lcqc_analysis_file_read().
#
#An analysis file is an R serialization (readRDS) of list(header, payload, md5): 'payload' is the serialized content
#(list(settings, inputs, state, sync, main_tab, and from LCQC 1.3.0 optionally results_bundle)), 'md5' its checksum.
#The header is outside the checksum; fields unknown to a reader (e.g. 'registry') are ignored.
#
#Format 2 (LCQC 1.4.0, design/phase3_certificates_spec.md 3.4) is the batch-made analysis of the headless engine
#(lcqc_run_write(), R/engine.R): its content is list(kind = "engine", raw_files, settings, per_run, method, steps,
#results_bundle, run_log, results_digest), without the app's state. The app keeps writing format 1.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#The format name and the highest format version this LCQC reads (the app writes format 1 with its own constant
#LCQC_ANALYSIS_FORMAT_VERSION <- 1L, session_state.R; the engine writes format 2).
LCQC_ANALYSIS_FORMAT <- "lcqc-analysis"
LCQC_ANALYSIS_FORMAT_VERSION <- 2L

#MD5 of a raw vector (as tools::md5sum gives it for a file holding these bytes).
.lcqc_md5_raw <- function(x) {
  if (getRversion() >= "4.5.0" && "bytes" %in% names(formals(tools::md5sum))) return(unname(tools::md5sum(bytes = x)))
  tmp <- tempfile()
  on.exit(unlink(tmp))
  writeBin(x, tmp)
  unname(tools::md5sum(tmp))
}

#' @title Write a complete LCQC analysis file
#'
#' @description Writes a complete analysis (a \code{.lcqc} file, as saved by the LCQC app with \emph{Save/load}) from
#' a snapshot of the app's state.
#'
#' @param snapshot A \code{list(header, content)}: \code{header} is a \code{list} (format, format version, LCQC and R
#' versions, who saved it and when, the chromatogram files' names and MD5, optionally \code{registry}); \code{content}
#' is a \code{list} with the method settings, the inputs, the state of the steps and their shared results, and from
#' LCQC 1.3.0 optionally \code{results_bundle} (see \code{\link{lcqc_results_bundle_legacy}}).
#' @param file The path of the file to write.
#'
#' @return \code{file}, invisibly.
#'
#' @details The content is serialized (XDR) and its MD5 checksum stored next to it; the whole object
#' \code{list(header, payload, md5)} is written with \code{saveRDS(compress = "xz")}. The same snapshot always gives the
#' same bytes, exactly as the app wrote them before this function moved into the package. The header is not covered by
#' the checksum, so fields can be added to it (e.g. \code{registry} when an analysis is saved to the database) without
#' changing the content; readers ignore header fields they do not know.
#'
#' @seealso \code{\link{lcqc_analysis_file_read}}
#' @export
#'
#' @examples
#' f <- tempfile(fileext = ".lcqc")
#' snap <- list(header = list(format = "lcqc-analysis", format_version = 1L, lcqc_version = "1.3.0"),
#'              content = list(settings = list(), inputs = list(), state = list(), sync = list()))
#' lcqc_analysis_file_write(snap, f)
#' str(lcqc_analysis_file_read(f)$header)
lcqc_analysis_file_write <- function(snapshot, file) {
  payload <- serialize(snapshot$content, connection = NULL, xdr = TRUE)
  obj <- list(header = snapshot$header, payload = payload, md5 = .lcqc_md5_raw(payload))
  saveRDS(obj, file, compress = "xz")
  invisible(file)
}

#' @title Read a complete LCQC analysis file
#'
#' @description Reads a complete analysis (\code{.lcqc} file) and checks it: that it is an LCQC analysis, that its
#' content matches its checksum, and that its format is not newer than this version of LCQC can read.
#'
#' @param file The path of the \code{.lcqc} file.
#'
#' @return A \code{list(header, content)} exactly as saved. No upgrade of older files is applied here (the app renames
#' the plate-number keys of files saved before LCQC 1.2.0 and fills in the detection mode when it opens them).
#' Format 1 (the app's analyses) and format 2 (batch-made analyses of \code{\link{lcqc_run_write}}, whose content is
#' \code{kind = "engine"} without the app's state) are read.
#'
#' @details Errors are classed conditions (all also of class \code{lcqc_error}) with the messages the app shows:
#' \code{lcqc_analysis_not_lcqc} (\emph{"This is not an LCQC analysis file."}), \code{lcqc_analysis_damaged} (the
#' checksum does not match), \code{lcqc_analysis_newer} (saved by a later version of LCQC, in a later format) and
#' \code{lcqc_analysis_empty} (the file holds no analysis).
#'
#' @seealso \code{\link{lcqc_analysis_file_write}}
#' @export
lcqc_analysis_file_read <- function(file) {
  obj <- tryCatch(readRDS(file), error = function(e) NULL)
  if (!is.list(obj) || !identical(obj$header$format, LCQC_ANALYSIS_FORMAT) || !is.raw(obj$payload))
    .lcqc_abort("lcqc_analysis_not_lcqc", "This is not an LCQC analysis file.", path = file)
  if (!identical(.lcqc_md5_raw(obj$payload), obj$md5))
    .lcqc_abort("lcqc_analysis_damaged", "The analysis file is damaged (its checksum does not match).", path = file)
  if (isTRUE(obj$header$format_version > LCQC_ANALYSIS_FORMAT_VERSION))
    .lcqc_abort("lcqc_analysis_newer", "This analysis was saved by a later version of LCQC. Update LCQC to open it.",
                path = file, format_version = obj$header$format_version)
  content <- unserialize(obj$payload)
  #(a batch-made analysis of format 2 holds no state of the app: its content is the engine's, spec 3.4)
  engine <- is.list(content) && identical(content$kind, "engine") && is.list(content$raw_files)
  if (!is.list(content) || (!is.list(content$state) && !engine))
    .lcqc_abort("lcqc_analysis_empty", "The analysis file holds no analysis.", path = file)
  list(header = obj$header, content = content)
}

#Reads only the header of an analysis file (no checksum check): NULL when the file is not an LCQC analysis.
.lcqc_analysis_header <- function(file) {
  obj <- tryCatch(suppressWarnings(readRDS(file)), error = function(e) NULL)
  if (!is.list(obj) || !identical(obj$header$format, LCQC_ANALYSIS_FORMAT)) return(NULL)
  obj$header
}
