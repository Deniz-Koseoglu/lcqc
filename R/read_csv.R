#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#CSV CHROMATOGRAMS AND FILE KIND (design/phase3_certificates_spec.md 3.1, WP2): the reader of the app's "CSV File"
#data source and the chromatogram-mode detection of Shimadzu files, moved from the app (utils/data_loading.R:
#read_data(), csv_table_start(), detect_shimadzu_mode()) so that the headless engine reads a file exactly as the app
#does. The app keeps read_data() as a wrapper that turns the conditions signalled here into its notifications.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#The conditions of lcqc_read_csv(): 'template' (English, with %s for each of 'args') is what the app translates.
#Failure: error of class c("lcqc_read_csv", "lcqc_error"); note: message of class "lcqc_read_csv_note"; warning:
#warning of class "lcqc_read_csv_warning". conditionMessage() is the English text.
.lcqc_csv_cnd <- function(kind, template, args) {
  msg <- do.call(sprintf, c(list(template), args))
  cls <- switch(kind, error = c("lcqc_read_csv", "lcqc_error", "error"), note = c("lcqc_read_csv_note", "message"),
                warning = c("lcqc_read_csv_warning", "warning"))
  structure(class = c(cls, "condition"), list(message = if (kind == "note") paste0(msg, "\n") else msg, call = NULL,
                                               template = template, args = args))
}

#Where the chromatogram table of a delimited text file (lines 'x') starts and ends: the longest block of lines of
#numbers that fit the same number of columns, read with the package's parser (missing-value marks such as 'n.a.',
#columns of text and trailing separators are allowed). The line directly above it is taken as the column names when it
#is not a line of numbers and has as many fields. Returns list(skip = lines before the column-name line, or before the
#data if there is none; data_skip; has_header; nrows = data lines; last = last line of the block; more = whether lines
#of numbers follow the block, e.g. a second table; first_line_numbers = whether the first non-blank line is a line of
#numbers; numbers = whether it is the usual file described below), or NULL when no block of two or more lines is found.
#and 'nb' = the non-blank lines of 'x', when known.
#Parsing every line takes long for a large file, so the usual file, whose lines after the first are all plain numbers
#in the same number of columns, is recognised from these lines with one pattern: they are one block, and only the first
#lines are parsed (the result is the same). (The pattern uses groups that capture nothing: the same matches, found in
#about 60% of the time.) Moved from the app's csv_table_start(), unchanged.
.lcqc_csv_table_start <- function(x, sep, dec, nb = which(grepl("[^ \t\r\n]", x, perl = TRUE))) {
  if (length(nb) < 2) return(NULL)
  if (!identical(sep, dec) && nchar(sep) == 1) {
    k <- length(strsplit(x[nb[length(nb)]], sep, fixed = TRUE)[[1]])
    num <- paste0("[-+]?(?:[0-9]+(?:", if (dec == ",") "," else "\\.", "[0-9]*)?|", if (dec == ",") "," else "\\.",
                  "[0-9]+)(?:[eE][-+]?[0-9]+)?")
    pat <- paste0("^\\s*", num, "(?:\\s*", if (sep == "\t") "\\t" else paste0("\\", sep), "\\s*", num, "){", k - 1, "}\\s*$")
    if (k >= 2 && all(grepl(pat, x[nb[-1]], perl = TRUE))) {
      p <- .delim_parse(x[nb[seq_len(min(length(nb), 1000))]], sep, dec)
      s <- if (p$nf[1] > 0 && .delim_fits(p, k)[1]) 1L else 2L
      if (length(nb) - s + 1L < 2L) return(NULL)  # a single line of numbers is not a table
      has_header <- s > 1 && p$nf[1] == 0 && p$nfld[1] == k
      return(list(skip = if (has_header) nb[1] - 1L else nb[s] - 1L, data_skip = nb[s] - 1L, has_header = has_header,
                  nrows = length(nb) - s + 1, last = nb[length(nb)], more = FALSE, first_line_numbers = p$nf[1] > 0, numbers = TRUE))
    }
  }
  p <- .delim_parse(x[nb], sep, dec)
  run <- .delim_run(p)
  if (!isTRUE(run$len >= 2)) return(NULL)  # a single line of numbers is not a table
  s <- run$start
  e <- s + run$len - 1L
  has_header <- s > 1 && p$nf[s - 1] == 0 && p$nfld[s - 1] == p$nfld[s]
  list(skip = if (has_header) nb[s - 1] - 1L else nb[s] - 1L, data_skip = nb[s] - 1L, has_header = has_header, nrows = run$len,
       last = nb[e], more = e < length(nb) && any(p$nf[(e + 1):length(nb)] > 0), first_line_numbers = p$nf[1] > 0, numbers = FALSE)
}

#' @title Read a chromatogram from a CSV file
#'
#' @description Reads a delimited text file of a chromatogram (time and signal columns, other columns allowed) as the
#' app's \emph{CSV File} data source reads it. Used by the app (Data Import) and by the headless engine.
#'
#' @param file_path Path of the file.
#' @param header \code{TRUE} when the table has a line of column names (Header Row).
#' @param sep Column separator (\code{","}, \code{";"}, \code{"\t"}; the two characters \code{"\\t"} as the app stores
#' the Tab choice are accepted).
#' @param dec Decimal separator (\code{"."} or \code{","}).
#' @param name The file name used in messages (default: the base name of \code{file_path}).
#' @param tr A function that translates the names of the separators given in messages (identity by default; the app
#' passes its translator).
#'
#' @return A \code{data.frame} with at least two numeric columns.
#'
#' @details The text is decoded as the package's readers decode it: a byte-order mark or UTF-16 text is honoured, valid
#' UTF-8 is read as UTF-8, and other (ANSI) text is decoded from a Windows code page (that of this computer, or the
#' Turkish or Cyrillic one when the text looks so). Missing-value marks such as \code{n.a.} are read as missing values.
#' The chromatogram is the largest block of lines of numbers: a file with a few lines (sample name, detector, ...)
#' above the column names, or with more lines of numbers after that block (e.g. a small peak table), is read from that
#' block alone. Files that read from their first line are read exactly as \code{utils::read.csv()} reads them.
#'
#' Conditions (each carries \code{template}, English with \code{\%s}, and \code{args}, so that a caller can translate
#' it): a file that cannot be read as a chromatogram table stops with an error of class \code{lcqc_read_csv} (an
#' instrument file, a file that does not read with these separators, a table without two numeric columns). Notes (class
#' \code{lcqc_read_csv_note}, a message: the text was not UTF-8; the table was read from a block of the file) and
#' warnings (class \code{lcqc_read_csv_warning}: the separators chosen do not seem to fit, although a table was read;
#' Header Row ticked for a file whose first line holds numbers) are signalled as the file is read.
#'
#' @seealso \code{\link{read_chrom}}, \code{\link{lcqc_step_args}}
#' @export
#'
#' @examples
#' f <- system.file("extdata", "exlc1.csv", package = "lcqc")
#' head(lcqc_read_csv(f))
lcqc_read_csv <- function(file_path, header = TRUE, sep = ",", dec = ".", name = basename(file_path), tr = function(x) x) {
  fail <- function(template, ...) stop(.lcqc_csv_cnd("error", template, list(...)))
  note <- function(template, ...) message(.lcqc_csv_cnd("note", template, list(...)))
  warn <- function(template, ...) warning(.lcqc_csv_cnd("warning", template, list(...)))
  #Instrument files picked in the CSV box would load as text: name them
  fmt <- tryCatch(chrom_format(file_path), error = function(e) NA_character_)
  if (isTRUE(fmt %in% c("shimadzu_ascii", "shimadzu_bin", "andi"))) {
    fail("'%s' is an instrument file (a Shimadzu file or export, or an ANDI/AIA file). Choose the 'Instrument File' data source to read it.", name)
  }
  #The Tab choice is stored as the two characters "\t"
  if (identical(sep, "\\t")) sep <- "\t"
  lines <- tryCatch(.read_text_lines(file_path), error = function(e) e)
  if (inherits(lines, "error")) {
    message("CSV file '", name, "': ", conditionMessage(lines))
    fail("'%s' could not be read as a CSV table. Check the Column Separator, Decimal Separator and Header Row settings.", name)
  }
  enc <- attr(lines, "encoding")
  #(named also when the file then cannot be read: text in an unexpected encoding is a common cause)
  if (!identical(enc, "UTF-8")) note("The text of '%s' was read as %s.", name, enc)
  na_marks <- unique(c("NA", setdiff(.delim_na, "")))
  nb <- which(grepl("[^ \t\r\n]", lines, perl = TRUE))  # non-blank lines
  st <- tryCatch(.lcqc_csv_table_start(lines, sep, dec, nb), error = function(e) NULL)
  top <- lines[nb[seq_len(min(length(nb), 1000))]]  # (the lines .delim_guess() looks at)
  #A long file of plain ASCII text (no byte-order mark) is read from the file itself, which is quicker and needs less
  #memory; when all its lines after the first are plain numbers, missing-value marks are looked for only if the first
  #line holds one (the table read is the same)
  plain <- length(lines) > 5000 && identical(enc, "UTF-8") && !any(Encoding(lines) == "UTF-8") &&
    !identical(readBin(file_path, "raw", 3L), as.raw(c(0xEF, 0xBB, 0xBF)))
  if (plain) {
    if (isTRUE(st$numbers) && !any(vapply(na_marks[-1], grepl, logical(1), x = top[1], fixed = TRUE))) na_marks <- "NA"
    rm(lines)
  }
  rd <- function(...) {
    if (plain) utils::read.csv(file_path, sep = sep, dec = dec, na.strings = na_marks, skipNul = TRUE, ...)
    else utils::read.csv(text = lines, sep = sep, dec = dec, na.strings = na_marks, ...)
  }
  is_table <- function(x) is.data.frame(x) && sum(vapply(x, is.numeric, logical(1))) >= 2
  df <- if (plain || length(lines)) tryCatch(rd(header = header), error = function(e) e) else simpleError("the file is empty")
  from_block <- FALSE
  if (!is.null(st) && (!is_table(df) || st$more)) {
    #Lines above the column names, or more lines of numbers below the chromatogram: read the chromatogram block on its own
    use_header <- isTRUE(header) && st$has_header
    skip <- if (use_header) st$skip else st$data_skip
    df2 <- tryCatch(rd(header = use_header, skip = skip, nrows = st$nrows), error = function(e) e)
    if (is_table(df2)) {
      if (st$more) {
        note("'%s': the table was read from lines %s to %s of the file; the lines of numbers after it were skipped.",
             name, skip + 1, st$last)
      } else if (skip > 0) {
        note("'%s': the table was read from line %s of the file; the lines above it were skipped.", name, skip + 1)
      }
      df <- df2
      from_block <- TRUE
    }
  }
  #A Column / Decimal Separator that does not fit the file: another pair of the app's choices reads more lines as
  #numbers. Returns the (translated) names of that pair, or NULL.
  better_seps <- function() {
    g <- tryCatch(.delim_guess(top), error = function(e) NULL)
    if (is.null(g) || !isTRUE(g$len >= 2) || !g$sep %in% c(",", ";", "\t") || (identical(g$sep, sep) && identical(g$dec, dec))) return(NULL)
    u <- tryCatch(.delim_guess(top, sep, dec), error = function(e) NULL)
    if (is.null(u) || !isTRUE(u$len < g$len)) return(NULL)
    lab <- c("," = "Comma", ";" = "Semicolon", "\t" = "Tab", "." = "Full stop")
    c(tr(lab[[g$sep]]), tr(lab[[g$dec]]))
  }
  if (inherits(df, "error") || !is_table(df)) {
    #(the reader's own message, in English, goes to the console only)
    if (inherits(df, "error")) message("CSV file '", name, "': ", conditionMessage(df))
    b <- better_seps()
    if (!is.null(b)) {
      fail("'%s' could not be read with the settings chosen. It seems to use '%s' as the Column Separator and '%s' as the Decimal Separator: choose these and load the file again.",
           name, b[1], b[2])
    }
    if (inherits(df, "error")) {
      fail("'%s' could not be read as a CSV table. Check the Column Separator, Decimal Separator and Header Row settings.", name)
    }
    fail("'%s' does not look like a CSV table with a time column and a signal column (at least two columns of numbers were expected). Check the Column Separator, Decimal Separator and Header Row settings.",
         name)
  }
  #Settings that give a table, but of wrong numbers
  b <- better_seps()
  if (!is.null(b)) {
    warn("'%s' seems to use '%s' as the Column Separator and '%s' as the Decimal Separator, not the ones chosen: the numbers read may be wrong. Check these settings.",
         name, b[1], b[2])
  }
  #Header Row ticked for a file whose first line is already a line of numbers: that line became the column names (and
  #is missing from the data)
  if (isTRUE(header) && !from_block && !is.null(st) && isTRUE(st$first_line_numbers)) {
    warn("The first line of '%s' holds numbers, not column names, so its first data point was taken as the column names. Untick Header Row.", name)
  }
  df
}

#The chromatogram mode of a Shimadzu file ("lc", "gcms", "fid"), or NULL when the file does not say (ANDI files, text
#without a data-file name, unreadable files). Binary files: from the file's own data type; ASCII exports: the
#extension of the data file named in their first 10 lines. (The app's detect_shimadzu_mode(), moved here.)
.lcqc_detect_mode <- function(filepath) {
  fmt <- tryCatch(chrom_format(filepath), error = function(e) NA)
  if (identical(fmt, "shimadzu_bin")) {
    m <- tryCatch(.sz_detect_mode(.cfb_open(filepath)), error = function(e) NA)
    return(if (is.na(m)) NULL else m)
  }
  if (identical(fmt, "andi")) return(NULL)
  #Text is decoded as the readers decode it (UTF-16 'Unicode' exports too)
  lines <- tryCatch(.read_text_lines(filepath, n = 10), error = function(e) {
    warning("Could not read file head:", e$message)
    NULL
  })
  if (is.null(lines)) return(NULL)
  if (any(grepl("\\.lcd", lines, ignore.case = TRUE))) return("lc")
  if (any(grepl("\\.qgd", lines, ignore.case = TRUE))) return("gcms")
  if (any(grepl("\\.gcd", lines, ignore.case = TRUE))) return("fid")
  NULL
}
