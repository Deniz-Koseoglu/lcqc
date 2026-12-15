# utils/data_loading.R


# Reads the file chosen in the "CSV File" data source. Returns NULL (and
# shows a message) when the file cannot be read or is not a table of at
# least two numeric columns (time and signal). 'name' is the file name the
# user chose; tr(text) translates the messages (identity by default;
# tr_sprintf() is defined in lcqc_adapter.R).
# The text is decoded as the package's readers decode it: a byte-order mark
# or UTF-16 ('Unicode') text is honoured, valid UTF-8 is read as UTF-8, and
# other (ANSI) text is decoded from a Windows code page (that of this
# computer, or the Turkish or Cyrillic one when the text looks so);
# the user is told when the text was not UTF-8. Missing-value marks such as
# 'n.a.' are read as missing values.
# The chromatogram is the largest block of lines of numbers (see
# csv_table_start()). A file that does not read as such a table from its
# first line on, because a few lines (sample name, detector, ...) stand
# above the column names, or that holds more lines of numbers after that
# block (e.g. a small peak table below the chromatogram), is read from that
# block alone; the user is told which lines were read. Files that read from
# their first line are read exactly as before. Settings that still give a
# table but of wrong numbers (a Column / Decimal Separator that does not fit
# the file, or Header Row ticked for a file whose first line holds numbers)
# are reported with a warning.
read_data <- function(file_path, header, sep, dec, session, name = basename(file_path), tr = function(x) x) {
  fail <- function(template, ...) {
    show_error(session, tr_sprintf(tr, template, ...))
    NULL
  }
  note <- function(template, ...) {
    tryCatch(showNotification(tr_sprintf(tr, template, ...), type = "message", duration = 8), error = function(e) NULL)
  }
  warn <- function(template, ...) tryCatch(show_warning(session, tr_sprintf(tr, template, ...)), error = function(e) NULL)
  # Instrument files picked in the CSV box would load as text: name them
  fmt <- tryCatch(lcqc::chrom_format(file_path), error = function(e) NA_character_)
  if (isTRUE(fmt %in% c("shimadzu_ascii", "shimadzu_bin", "andi"))) {
    return(fail("'%s' is an instrument file (a Shimadzu file or export, or an ANDI/AIA file). Choose the 'Instrument File' data source to read it.", name))
  }
  # The Tab choice is stored as the two characters "\t"
  if (identical(sep, "\\t")) sep <- "\t"
  lines <- tryCatch(lcqc:::.read_text_lines(file_path), error = function(e) e)
  if (inherits(lines, "error")) {
    message("CSV file '", name, "': ", conditionMessage(lines))
    return(fail("'%s' could not be read as a CSV table. Check the Column Separator, Decimal Separator and Header Row settings.",
                name))
  }
  enc <- attr(lines, "encoding")
  # (named also when the file then cannot be read: text in an unexpected encoding is a common cause)
  if (!identical(enc, "UTF-8")) note("The text of '%s' was read as %s.", name, enc)
  na_marks <- unique(c("NA", setdiff(lcqc:::.delim_na, "")))
  nb <- which(grepl("[^ \t\r\n]", lines, perl = TRUE))  # non-blank lines
  st <- tryCatch(csv_table_start(lines, sep, dec, nb), error = function(e) NULL)
  top <- lines[nb[seq_len(min(length(nb), 1000))]]  # (the lines .delim_guess() looks at)
  # A long file of plain ASCII text (no byte-order mark) is read from the
  # file itself, which is quicker and needs less memory; when all its lines
  # after the first are plain numbers, missing-value marks are looked for
  # only if the first line holds one (the table read is the same)
  plain <- length(lines) > 5000 && identical(enc, "UTF-8") && !any(Encoding(lines) == "UTF-8") &&
    !identical(readBin(file_path, "raw", 3L), as.raw(c(0xEF, 0xBB, 0xBF)))
  if (plain) {
    if (isTRUE(st$numbers) && !any(vapply(na_marks[-1], grepl, logical(1), x = top[1], fixed = TRUE))) na_marks <- "NA"
    rm(lines)
  }
  rd <- function(...) {
    if (plain) read.csv(file_path, sep = sep, dec = dec, na.strings = na_marks, skipNul = TRUE, ...)
    else read.csv(text = lines, sep = sep, dec = dec, na.strings = na_marks, ...)
  }
  is_table <- function(x) is.data.frame(x) && sum(vapply(x, is.numeric, logical(1))) >= 2
  df <- if (plain || length(lines)) tryCatch(rd(header = header), error = function(e) e) else simpleError("the file is empty")
  from_block <- FALSE
  if (!is.null(st) && (!is_table(df) || st$more)) {
    # Lines above the column names, or more lines of numbers below the
    # chromatogram: read the chromatogram block on its own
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
  # A Column / Decimal Separator that does not fit the file: another pair of
  # the app's choices reads more lines as numbers. Returns the translated
  # names of that pair, or NULL.
  better_seps <- function() {
    g <- tryCatch(lcqc:::.delim_guess(top), error = function(e) NULL)
    if (is.null(g) || !isTRUE(g$len >= 2) || !g$sep %in% c(",", ";", "\t") || (identical(g$sep, sep) && identical(g$dec, dec))) return(NULL)
    u <- tryCatch(lcqc:::.delim_guess(top, sep, dec), error = function(e) NULL)
    if (is.null(u) || !isTRUE(u$len < g$len)) return(NULL)
    lab <- c("," = "Comma", ";" = "Semicolon", "\t" = "Tab", "." = "Full stop")
    c(tr(lab[[g$sep]]), tr(lab[[g$dec]]))
  }
  if (inherits(df, "error") || !is_table(df)) {
    # (the reader's own message, in English, goes to the console only)
    if (inherits(df, "error")) message("CSV file '", name, "': ", conditionMessage(df))
    b <- better_seps()
    if (!is.null(b)) {
      return(fail("'%s' could not be read with the settings chosen. It seems to use '%s' as the Column Separator and '%s' as the Decimal Separator: choose these and load the file again.",
                  name, b[1], b[2]))
    }
    if (inherits(df, "error")) {
      return(fail("'%s' could not be read as a CSV table. Check the Column Separator, Decimal Separator and Header Row settings.",
                  name))
    }
    return(fail("'%s' does not look like a CSV table with a time column and a signal column (at least two columns of numbers were expected). Check the Column Separator, Decimal Separator and Header Row settings.",
                name))
  }
  # Settings that give a table, but of wrong numbers
  b <- better_seps()
  if (!is.null(b)) {
    warn("'%s' seems to use '%s' as the Column Separator and '%s' as the Decimal Separator, not the ones chosen: the numbers read may be wrong. Check these settings.",
         name, b[1], b[2])
  }
  # Header Row ticked for a file whose first line is already a line of
  # numbers: that line became the column names (and is missing from the data)
  if (isTRUE(header) && !from_block && !is.null(st) && isTRUE(st$first_line_numbers)) {
    warn("The first line of '%s' holds numbers, not column names, so its first data point was taken as the column names. Untick Header Row.", name)
  }
  df
}

# Where the chromatogram table of a delimited text file (lines 'x') starts
# and ends: the longest block of lines of numbers that fit the same number of
# columns, read with the package's parser (missing-value marks such as
# 'n.a.', columns of text and trailing separators are allowed). The line
# directly above it is taken as the column names when it is not a line of
# numbers and has as many fields. Returns list(skip = lines before the
# column-name line, or before the data if there is none; has_header; nrows =
# data lines; last = last line of the block; more = whether lines of numbers
# follow the block, e.g. a second table; first_line_numbers = whether the
# first non-blank line is a line of numbers; numbers = whether it is the usual
# file described below), or NULL when no block of two or more lines is found. 'nb' = the non-blank lines of 'x', when known.
# Parsing every line takes long for a large file, so the usual file, whose
# lines after the first are all plain numbers in the same number of columns,
# is recognised from these lines with one pattern: they are one block, and
# only the first lines are parsed (the result is the same). (The pattern
# uses groups that capture nothing: the same matches, found in about 60% of
# the time.)
csv_table_start <- function(x, sep, dec, nb = which(grepl("[^ \t\r\n]", x, perl = TRUE))) {
  if (length(nb) < 2) return(NULL)
  if (!identical(sep, dec) && nchar(sep) == 1) {
    k <- length(strsplit(x[nb[length(nb)]], sep, fixed = TRUE)[[1]])
    num <- paste0("[-+]?(?:[0-9]+(?:", if (dec == ",") "," else "\\.", "[0-9]*)?|", if (dec == ",") "," else "\\.",
                  "[0-9]+)(?:[eE][-+]?[0-9]+)?")
    pat <- paste0("^\\s*", num, "(?:\\s*", if (sep == "\t") "\\t" else paste0("\\", sep), "\\s*", num, "){", k - 1, "}\\s*$")
    if (k >= 2 && all(grepl(pat, x[nb[-1]], perl = TRUE))) {
      p <- lcqc:::.delim_parse(x[nb[seq_len(min(length(nb), 1000))]], sep, dec)
      s <- if (p$nf[1] > 0 && lcqc:::.delim_fits(p, k)[1]) 1L else 2L
      if (length(nb) - s + 1L < 2L) return(NULL)  # a single line of numbers is not a table
      has_header <- s > 1 && p$nf[1] == 0 && p$nfld[1] == k
      return(list(skip = if (has_header) nb[1] - 1L else nb[s] - 1L, data_skip = nb[s] - 1L, has_header = has_header,
                  nrows = length(nb) - s + 1, last = nb[length(nb)], more = FALSE, first_line_numbers = p$nf[1] > 0, numbers = TRUE))
    }
  }
  p <- lcqc:::.delim_parse(x[nb], sep, dec)
  run <- lcqc:::.delim_run(p)
  if (!isTRUE(run$len >= 2)) return(NULL)  # a single line of numbers is not a table
  s <- run$start
  e <- s + run$len - 1L
  has_header <- s > 1 && p$nf[s - 1] == 0 && p$nfld[s - 1] == p$nfld[s]
  list(skip = if (has_header) nb[s - 1] - 1L else nb[s] - 1L, data_skip = nb[s] - 1L, has_header = has_header, nrows = run$len,
       last = nb[e], more = e < length(nb) && any(p$nf[(e + 1):length(nb)] > 0), first_line_numbers = p$nf[1] > 0, numbers = FALSE)
}


detect_shimadzu_mode <- function(filepath) {

  # Binary files: read the data type from the file itself
  fmt <- tryCatch(lcqc::chrom_format(filepath), error = function(e) NA)
  if (identical(fmt, "shimadzu_bin")) {
    m <- tryCatch(lcqc:::.sz_detect_mode(lcqc:::.cfb_open(filepath)), error = function(e) NA)
    return(if (is.na(m)) NULL else m)
  }
  if (identical(fmt, "andi")) return(NULL)

  # Text is decoded as the readers decode it (UTF-16 'Unicode' exports too)
  lines <- tryCatch(
    lcqc:::.read_text_lines(filepath, n = 10),
    error = function(e) {
      warning("Could not read file head:", e$message)
      return(NULL)
    }
  )

  if (is.null(lines)) {
    return(NULL)
  }

  # Check for patterns and return the corresponding mode
  if (any(grepl("\\.lcd", lines, ignore.case = TRUE))) {
    return("lc")
  } else if (any(grepl("\\.qgd", lines, ignore.case = TRUE))) {
    return("gcms")
  } else if (any(grepl("\\.gcd", lines, ignore.case = TRUE))){
    return("fid")
  }
  # If no specific pattern is found, return NULL to keep the current selection
  return(NULL)
}
