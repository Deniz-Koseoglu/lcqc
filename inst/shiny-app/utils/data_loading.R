# utils/data_loading.R


# Reads the file chosen in the "CSV File" data source. Returns NULL (and
# shows a message) when the file cannot be read or is not a table of at
# least two numeric columns (time and signal). 'name' is the file name the
# user chose; tr(text) translates the messages (identity by default;
# tr_sprintf() is defined in lcqc_adapter.R).
# A file that does not read as such a table from its first line on, because
# a few lines (sample name, detector, ...) stand above the column names, is
# read from its column names (see csv_table_start()); the user is told from
# which line it was read. Files that read from their first line are read
# exactly as before.
read_data <- function(file_path, header, sep, dec, session, name = basename(file_path), tr = function(x) x) {
  fail <- function(template, ...) {
    show_error(session, tr_sprintf(tr, template, ...))
    NULL
  }
  # Instrument files picked in the CSV box would load as text: name them
  fmt <- tryCatch(lcqc::chrom_format(file_path), error = function(e) NA_character_)
  if (isTRUE(fmt %in% c("shimadzu_ascii", "shimadzu_bin", "andi"))) {
    return(fail("'%s' is an instrument file (a Shimadzu file or export, or an ANDI/AIA file). Choose the 'Instrument File' data source to read it.", name))
  }
  # The Tab choice is stored as the two characters "\t"
  if (identical(sep, "\\t")) sep <- "\t"
  is_table <- function(x) is.data.frame(x) && sum(vapply(x, is.numeric, logical(1))) >= 2
  df <- tryCatch(
    read.csv(file_path, header = header, sep = sep, dec = dec),
    error = function(e) e
  )
  if (!is_table(df)) {
    # Lines above the column names: read the table from its column names
    st <- tryCatch(csv_table_start(file_path, sep, dec), error = function(e) NULL)
    if (!is.null(st) && st$skip > 0) {
      use_header <- isTRUE(header) && st$has_header
      skip <- if (use_header) st$skip else st$skip + st$has_header
      df2 <- tryCatch(
        read.csv(file_path, header = use_header, skip = skip, nrows = st$nrows, sep = sep, dec = dec),
        error = function(e) e
      )
      if (is_table(df2)) {
        tryCatch(showNotification(
          tr_sprintf(tr, "'%s': the table was read from line %s of the file; the lines above it were skipped.", name, skip + 1),
          type = "message", duration = 6), error = function(e) NULL)
        return(df2)
      }
    }
  }
  if (inherits(df, "error")) {
    # (the reader's own message, in English, goes to the console only)
    message("CSV file '", name, "': ", conditionMessage(df))
    return(fail("'%s' could not be read as a CSV table. Check the Column Separator, Decimal Separator and Header Row settings.",
                name))
  }
  if (!is_table(df)) {
    return(fail("'%s' does not look like a CSV table with a time column and a signal column (at least two columns of numbers were expected). Check the Column Separator, Decimal Separator and Header Row settings.",
                name))
  }
  df
}

# Where the table of a delimited text file starts, for files with a few lines
# (sample name, detector, ...) above the column names. The table is the last
# block of consecutive lines that hold at least two fields, all of them
# numbers (with the decimal separator 'dec'), and the same number of fields;
# the line directly above it is taken as the column names when it has that
# number of fields too. Returns list(skip = lines before the column-name
# line, or before the data if there is none; has_header; nrows = data lines),
# or NULL when no such block is found.
csv_table_start <- function(file_path, sep, dec) {
  x <- readLines(file_path, warn = FALSE)
  if (!length(x)) return(NULL)
  f <- strsplit(sub("\r$", "", x), sep, fixed = TRUE)
  nf <- lengths(f)
  # a line of numbers: at least two fields, none of them empty or not a number
  v <- gsub("^\\s*\"?|\"?\\s*$", "", unlist(f, use.names = FALSE))
  if (!identical(dec, ".")) v <- gsub(dec, ".", v, fixed = TRUE)
  bad <- !nzchar(v) | is.na(suppressWarnings(as.numeric(v)))
  num <- nf >= 2 & tabulate(rep.int(seq_along(f), nf)[bad], nbins = length(f)) == 0
  if (!any(num)) return(NULL)
  last <- max(which(num))
  first <- last
  while (first > 1 && num[first - 1] && nf[first - 1] == nf[last]) first <- first - 1
  if (last - first + 1L < 2L) return(NULL)  # a single line of numbers is not a table
  has_header <- first > 1 && !num[first - 1] && nf[first - 1] == nf[last]
  list(skip = first - 1L - has_header, has_header = has_header, nrows = last - first + 1L)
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
