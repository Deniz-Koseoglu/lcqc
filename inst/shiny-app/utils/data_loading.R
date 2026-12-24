# utils/data_loading.R


# Reads the file chosen in the "CSV File" data source. Returns NULL (and
# shows a message) when the file cannot be read or is not a table of at
# least two numeric columns (time and signal). 'name' is the file name the
# user chose; tr(text) translates the messages (identity by default;
# tr_sprintf() is defined in lcqc_adapter.R).
# The reading itself is lcqc::lcqc_read_csv() (the package's reader, which
# the headless engine uses too; see its help for how a file is read). It
# signals its messages as conditions that carry the English template and its
# values; they are shown here, translated, as before: a file that cannot be
# read as an error, the notes (text not UTF-8; the table read from a block of
# the file) as messages, and settings that still give a table but of wrong
# numbers (a Column / Decimal Separator that does not fit the file, or Header
# Row ticked for a file whose first line holds numbers) as warnings. Other
# messages of the reader (its English details) go to the console.
read_data <- function(file_path, header, sep, dec, session, name = basename(file_path), tr = function(x) x) {
  text <- function(cnd) do.call(tr_sprintf, c(list(tr, cnd$template), cnd$args))
  tryCatch(
    withCallingHandlers(
      lcqc::lcqc_read_csv(file_path, header = header, sep = sep, dec = dec, name = name, tr = tr),
      lcqc_read_csv_note = function(m) {
        tryCatch(showNotification(text(m), type = "message", duration = 8), error = function(e) NULL)
        invokeRestart("muffleMessage")
      },
      lcqc_read_csv_warning = function(w) {
        tryCatch(show_warning(session, text(w)), error = function(e) NULL)
        invokeRestart("muffleWarning")
      }),
    lcqc_read_csv = function(e) {
      show_error(session, text(e))
      NULL
    })
}

# Where the chromatogram table of a delimited text file starts and ends
# (lcqc's .lcqc_csv_table_start(), which lcqc_read_csv() uses).
csv_table_start <- function(x, sep, dec, nb = which(grepl("[^ \t\r\n]", x, perl = TRUE))) {
  lcqc:::.lcqc_csv_table_start(x, sep, dec, nb)
}

# The chromatogram mode of a Shimadzu file ("lc", "gcms", "fid"), or NULL
# when the file does not say (keep the current selection): lcqc's
# .lcqc_detect_mode(), which the headless engine uses too.
detect_shimadzu_mode <- function(filepath) {
  lcqc:::.lcqc_detect_mode(filepath)
}
