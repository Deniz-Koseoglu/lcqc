#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Import Data from Shimadzu ASCII (.txt) GC-FID, GC-MS, or HPLC-DAD output
#This function was adapted and expanded from package chromConverter by Ethan Bass
#https://rdrr.io/github/ethanbass/chromConverter/src/R/parsers.R
#https://cran.rstudio.com/web/packages/chromConverter/index.html
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Read Shimadzu LabSolutions GC-FID, GC-MS, and HPLC data from ASCII file
#'
#' @description Reads ASCII files originating from Shimadzu LabSolutions and
#' GCMS Solutions software and extracts the chromatogram, peak table, metadata,
#' and MS similarity search table. Modified and extended from function
#' \code{\link[chromConverter]{read_shimadzu}} from the \pkg{chromConverter} package.
#'
#' @param file The \code{character} file path to a compatible Shimadzu ASCII.
#' @param ptable A \code{logical} specifying whether the peak table is extracted. Defaults to \code{TRUE}.
#' @param simtable A \code{logical} specifying whether the GC-MS similarity table is extracted. Only valid when \code{mode = "gcms"}.
#' Defaults to \code{TRUE}.
#' @param pnames A \code{logical} specifying whether peak names are retrieved (where available). \code{TRUE} by default.
#' @param pcas A \code{logical} specifying whether CAS numbers corresponding to peak names are retrieved.
#' Only valid when \code{mode = "gcms"}. \code{TRUE} by default.
#' @param metadata A \code{logical} specifying whether metadata is retrieved (defaults to \code{TRUE}).
#' @param mode A \code{character} value of the type of chromatogram to be read. One of: \code{"fid"} (GC-FID; default),
#' \code{"gcms"} (GC-MS), or \code{"lc"} (HPLC).
#' @param sep,decsep A single \code{character} indicating the \strong{column} and \strong{decimal} (\code{"decsep"}) separator
#' of input ASCII files. The default value \code{"auto"} attempts to determine this automatically: the decimal separator
#' is a comma when one of the first five data lines of the chromatogram contains one (possible only when columns are not
#' separated by commas), and a point otherwise. \code{"\\t"} or \code{"tab"} stand for a tab. A separator that does not
#' fit the file (e.g. \code{sep = ","} for a tab-separated export, or \code{decsep = ","} for numbers with a decimal
#' point) stops with an error of class \code{lcqc_read_settings} that says which setting to change.
#' @param fix_names A \code{logical} specifying whether column names should be made syntactically correct (\code{TRUE} by default).
#' @param fil_cols A \code{logical} specifying whether to truncate the peak table to only include the most relevant columns
#' (\code{TRUE} by default).
#' @param cols,chromcols Either \code{"default"} of a \code{character} vector of column names to extract from the \strong{peak table}
#' (\code{cols}) or \strong{chromatogram} (\code{chromcols}).
#' @param rm_dups A \code{logical} specifying whether duplicates should be removed from the GC-MS peak table.
#' Only valid when \code{mode = "gcms"}. Defaults to \code{FALSE} by default.
#' @param unify_cols Either \code{NA} (default) or an \strong{ordered} \code{character} vector of \strong{length 8} containing
#' universal column names to assign for all function output and corresponding to the following variables:
#' peak number, retention time, start time, end time, area, height, area/height ratio, and compound name.
#' @param trange Either \code{NA} (default) or a \code{numeric} vector of length \strong{1} or \strong{2} specifying
#' the \strong{lower} and/or \strong{upper} retention time limit(s) used to truncate the chromatogram and peak table
#' (and the peak names). A missing limit (e.g. \code{c(NA, 5)}) leaves that side open.
#' @param ... Further arguments passed to \code{\link{read_shim_bin}} when \code{file} is a Shimadzu binary file
#' (e.g. \code{wavelengths}, \code{bw}, or \code{mz}). For ASCII files these arguments are ignored with a warning;
#' arguments that \code{\link{read_shim_bin}} does not know either (e.g. misspelled names) give an error.
#'
#' @details Native Shimadzu binary files (\code{.lcd}, \code{.gcd}, \code{.qgd}) are recognised automatically and
#' decoded by \code{\link{read_shim_bin}}; \code{mode} is then determined from the file contents. ASCII exports saved as
#' UTF-16 (Unicode) text are converted to UTF-8 before parsing. Exports re-saved by a spreadsheet program, whose lines
#' are padded with column separators, are read with the padding removed. An export that is not valid UTF-8 (one with
#' non-ASCII characters, such as sample, operator or compound names, saved in the ANSI code page of the instrument
#' computer) is decoded from the ANSI code page of this computer, metadata and table text included; on a computer with
#' the Western European, Turkish or Cyrillic code page, text that looks Turkish or Cyrillic is decoded from the Turkish
#' (CP1254) or Cyrillic (CP1251) code page instead. Fields are not
#' taken as quoted unless they start with a quote (so a name such as \verb{6"-malonyl} keeps its quote), and a
#' chromatogram may hold repeated retention times. A metadata value may contain square brackets; only lines that are
#' a section heading as a whole (e.g. \code{[Sample Information]}) are left out. When an LC section header names more
#' than one wavelength (e.g. excitation and emission of a fluorescence detector), the first one names the
#' chromatogram.
#'
#' Peak table columns whose export name ends in \code{\%} (e.g. GC-MS \code{"Area\%"}, LC \code{"Conc. \%"}) are
#' named \code{<name>_Percent} (\code{Area_Percent}, \code{Conc_Percent}); \code{Area_Percent} is calculated from the
#' areas when the export has no such column (an LC \code{"Area Ratio"} column, kept with \code{fil_cols = FALSE}, is
#' \code{AreaRatio}).
#'
#' Each chromatogram section gives exactly the number of data points stated in its \code{"# of Points"} line. An
#' export that was cut short (for example by an interrupted copy), so that it ends in its header sections, inside the
#' heading of a chromatogram or table section, in the header lines of a chromatogram section, or in the middle of a
#' line before its chromatograms, or holds fewer chromatogram data lines or peak table rows than its
#' \code{"# of Points"} or \code{"# of Peaks"} lines state, stops with an error of class \code{lcqc_damaged_file}, as
#' truncated binary files do (see \code{\link{read_shim_bin}}). Some cuts cannot be told apart from a complete export
#' (which may end without a final line break): an export cut at the end of a chromatogram section (inside or just
#' after the last number of its last data line, or in the blank line after it) is read without the chromatograms
#' after the cut, with that number shortened when the cut is inside it; an export cut before its first chromatogram
#' at a line break, or right after the count of an empty section (e.g. \code{"# of IDs"} 0), is read as an export
#' without chromatograms (with the warning \code{"Chromatogram not found!"}).
#' A cut in a section that is not read (e.g. PDA 3D data or MS spectra after the chromatograms) leaves the result
#' unchanged.
#' LabSolutions exports the channels of 2D (UV/Vis) detectors (sections named \code{LC Chromatogram(Detector A-Ch1)}
#' etc.) with a first point at 0 min that repeats the first acquired value. That point is kept, so such a chromatogram has one
#' point more than the same channel read from the binary \code{.lcd} file by \code{\link{read_shim_bin}}; the other
#' points correspond one to one and agree within the rounding of the export (intensities to whole units, times to 5
#' decimals). With \code{trange}, the rows of the truncated chromatograms are numbered from 1, as in the
#' output without \code{trange}.
#'
#' Chromatograms are named by their wavelength (LC), ion (GC-MS: \code{"TIC"} or the m/z value) or
#' \code{"Chromatogram"} (GC-FID). An LC detector channel without a wavelength (e.g. a refractive index detector) is
#' named by its section, e.g. \code{"Detector A-Ch1"}, and its peak table name then has no wavelength.
#' A section that repeats an earlier one exactly (GCMSsolution exports the TIC twice) is
#' left out. When different chromatograms would get the same name (e.g. a 2D detector channel and a PDA channel at the
#' same wavelength, or two GC-FID channels), the section is added in brackets to each of them, e.g.
#' \code{"254 (Detector A-Ch1)"} and \code{"254 (PDA-Ch1)"}. Peak tables without peaks are left out; when no peak
#' table has peaks, \code{ptable}, \code{pnames} and \code{pcas} are \code{"No peak table was found."}.
#'
#' @return A named \code{list} containing various data extracted from the ASCII file. These include \code{metadata},
#' \code{chromatogram} (one or more), \code{ptable} (peak table), \code{simtable} (MS similarity table), \code{pnames}
#' (a \code{character} vector of peak names), and \code{pcas} (a \code{character} vector of corresponding CAS numbers).
#' When \code{mode = "gcms"} and Selected Ion Monitoring (SIM) chromatograms are present, they are all extracted alongside
#' the Total Ion Current (TIC) chromatogram as separate list elements. Similarly, all wavelength-specific LC chromatograms
#' are extracted separately when \code{mode = "lc"}.
#'
#' @references
#' Bass, E. (2022), \emph{chromConverter}, available at: \url{https://cran.r-project.org/package=chromConverter} (accessed 25.04.2024).
#'
#' @export
#'
#' @examples
#' \dontrun{
#' #Get data paths of external Shimadzu ASCII data included with lcqc
#' dtp <- ext_lcqc()
#'
#' #Read FID chromatogram
#' fidc <- read_shim(dtp[grep("exgc_",dtp)[1]], mode = "fid")
#'
#' #Read GCMS chromatogram and peak table
#' msc <- read_shim(dtp[grep("exgcms_",dtp)[1]], mode = "gcms")
#'
#' #Read HPLC chromatogram
#' lcc <- read_shim(dtp[grep("exlc_",dtp)[1]], mode = "lc")
#'}
#'
#' @seealso \code{\link{ext_lcqc}}
#'
#' @importFrom utils read.csv
read_shim <- function(file, ptable = TRUE, simtable = TRUE, pnames = TRUE, pcas = TRUE, metadata = TRUE, mode = "fid", sep = "auto", decsep = "auto", fix_names = TRUE,
                      fil_cols = TRUE, cols = "default", chromcols = "default", rm_dups = FALSE, unify_cols = NA, trange = NA, ...) { #"fid", "gcms", "lc"

  #Check for required packages
  #Perform checks and read data
  peak_names <- peak_cas <- NULL

  #Table text that is not valid UTF-8 (ANSI exports, e.g. MS library compound names with characters such as a
  #typographic apostrophe or a plus-minus sign) is decoded from an ANSI code page (.ansi_guess()): text functions
  #such as nchar() and strsplit() fail on it in a UTF-8 session
  utf8_df <- function(df) {
    if(is.data.frame(df) && isTRUE(l10n_info()[["UTF-8"]])) {
      for(j in which(vapply(df, is.character, logical(1)))) {
        if(!all(validUTF8(df[[j]]))) df[[j]] <- .to_utf8(df[[j]], .ansi_guess(df[[j]]))
      }
    }
    df
  }

  #if(!all(out_format %in% c("wide", "long"))) stop("Argument 'out_format' must be one of: 'wide' or 'long'!")
  if(!file.exists(file)) {
    stop("The specified file path does not exist... Check the 'file' argument!")
  }

  #Native Shimadzu binary files (.lcd, .gcd, .qgd) are decoded directly
  if(.is_cfb(file)) {
    return(read_shim_bin(file, mode = "auto", ptable = ptable, pnames = pnames, metadata = metadata,
                         fix_names = fix_names, unify_cols = unify_cols, trange = trange, ...))
  }
  # '...' is only used for binary files: unknown (e.g. misspelled) arguments are an error, as without '...'
  if(...length()) {
    dn <- names(list(...))
    if(is.null(dn)) dn <- rep("", ...length())
    binf <- setdiff(names(formals(read_shim_bin)), c("file", names(formals(read_shim))))
    hit <- nzchar(dn) & !is.na(pmatch(dn, binf, duplicates.ok = TRUE))
    if(any(!hit)) {
      bad <- ifelse(nzchar(dn[!hit]), dn[!hit], "<unnamed>")
      stop("unused argument(s): ", paste(bad, collapse = ", "), call. = FALSE)
    }
    warning("Argument(s) ", paste(dn, collapse = ", "), " apply only to Shimadzu binary files (.lcd/.gcd/.qgd) ",
            "and were ignored.", call. = FALSE)
  }
  #A truncated or damaged export (e.g. a copy cut short) stops with an error of class 'lcqc_damaged_file', with
  #the same wording as for binary files, so that callers can tell it apart from other errors
  src <- file
  damaged <- function(what) {
    stop(structure(class = c("lcqc_damaged_file", "error", "condition"),
                   list(message = paste0("'", basename(src), "' is truncated or damaged (", what,
                                         "). It may be an incomplete copy: please copy the original file again."),
                        call = NULL)))
  }

  #Exports that the ASCII parser below cannot read as they are get a temporary copy: UTF-16 (Unicode) text and
  #ANSI text (not valid UTF-8, e.g. a Turkish or Cyrillic sample or peak name saved in the code page of the
  #instrument computer: read.csv() stops on such a name in a UTF-8 session) are converted to UTF-8, and the padding
  #of exports re-saved by a spreadsheet program (lines padded with column separators) is removed
  utf16 <- grepl("^UTF-16", .bom_encoding(readBin(file, "raw", n = 4096)))
  x <- if(utf16) .read_text_lines(file) else readLines(file, warn = FALSE)
  ansi <- !utf16 && !all(validUTF8(x))
  if(ansi) x <- .read_text_lines(file)
  padded <- length(x) > 0 && grepl("\\[Header\\](\t+|,+|;+)$", x[1], useBytes = TRUE)
  if(utf16 || ansi || padded) {
    if(padded) x <- sub(paste0(sub("^.*(.)$", "\\1", x[1], useBytes = TRUE), "+$"), "", x, useBytes = TRUE)
    tmp <- tempfile(fileext = ".txt")
    on.exit(unlink(tmp), add = TRUE)
    writeLines(x, tmp, useBytes = TRUE)
    file <- tmp
    x <- readLines(file)
  }

  if(!any(c("gcms", "fid", "lc") %in% mode)) stop("Argument 'mode' must be one of: 'lc', 'fid', or 'gcms'!")
  #Whether the file ends with a line break (a copy cut short ends in the middle of a line)
  fs <- file.size(src)
  con <- file(src, "rb")
  if(fs > 2) seek(con, fs - 2)
  eb <- readBin(con, "raw", n = 2)
  close(con)
  eol <- !length(eb) || any(eb[if(utf16) seq_along(eb) else length(eb)] %in% as.raw(c(10, 13)))
  #An export that ends inside a section heading that may be the heading of a chromatogram or table that is read
  #(e.g. '[PDA Multi' of its next chromatogram) was cut short. A cut inside the heading of a section that is not
  #read (e.g. '[Fraction Collection Report]' after the chromatograms) leaves the data complete.
  ll <- if(length(x)) x[length(x)] else ""
  if(!eol && grepl("^\\[", ll, useBytes = TRUE) && !grepl("[^ -~]", ll, useBytes = TRUE) && !grepl("]", ll, fixed = TRUE)) {
    used <- switch(mode, gcms = c("[MS Chromatogram]", "[MC Peak Table]", "[MS Similarity Search Results for Spectrum Process Table]"),
                   fid = c("[Chromatogram", "[Peak Table"), lc = c("[LC Chromatogram", "[PDA Multi Chromatogram", "[Peak Table"))
    if(any(startsWith(used, ll) | startsWith(ll, used))) damaged("the file ends inside a section heading")
  }
  if(!any(is.na(unify_cols)) & length(unify_cols)!=8) stop("Argument 'unify_cols' must be an ordered character vector of length 8 corresponding to the following columns in the peak table: peak number, retention time, start time, end time, area, height, area/height, and compound name!")
  if(!any(is.na(trange)) & length(trange)>2) stop("The length of retention time range 'trange' must be no more than 2!")

  #Define colnames for the MS Similarity Results (only when mode == "gcms")
  simcols <- c("Spectrum.", "Hit .", "SI", "CAS .", "Name", "Mol.Weight", "Mol.Form", "Retention Index")

  #Define colnames that go into the Peak Table based on 'mode'
  if(any(cols %in% "default")) {
    cols <- if(mode == "gcms") {
      c("Peak.", "Ret.Time", "Proc.From", "Proc.To", "Area", "Height", "A.H", "Name", "Ret..Index", "Area.", "SI", "CAS..")
    } else if(mode == "fid") {
      c("Peak.", "R.Time", "I.Time", "F.Time", "Area", "Height", "A.H", "Name")
    } else if(mode == "lc") c("Peak.", "R.Time", "I.Time", "F.Time", "Area", "Height", "A.H", "Name")
  }

  #Define identifying tags based on 'mode'
  tags <- list(c(gcms = "\\[MC Peak Table]", fid = "\\[Peak Table", lc = "\\[Peak Table"),
               c(gcms = "\\[MS Chromatogram]", fid = "\\[Chromatogram", lc = "\\[LC Chromatogram|\\[PDA Multi Chromatogram"),
               c(gcms = "# of Points", fid = "# of Points", lc = "# of Points"),
               c(gcms = "Ret.Time", fid = "R.Time", lc = "R.Time"),
               c(gcms = "Name", fid = "Name", lc = "Name"),
               c(gcms = "m/z", fid = "", lc = "Wavelength"))

  tags <- sapply(tags, function(x) x[mode])
  names(tags) <- c("ptab","chrom","pts","rt","pname", "channel_id")
  if(mode=="gcms") {
    tags["simtab"] <- "\\[MS Similarity Search Results for Spectrum Process Table]"
    tags["cas"] <- "CAS.."
  }

  #Define chromatogram colnames when set to 'default'
  if(any(chromcols %in% "default")) {
    chromcols <- list(gcms = c("Ret.Time", "Absolute Intensity", "Relative Intensity"),
                      fid = c("R.Time (min)", "Intensity"),
                      lc = c("R.Time (min)", "Intensity"))
    chromcols <- chromcols[[mode]]
  }

  #Retrieve various variables
  #A separator or decimal mark that does not fit the file stops with an error of class 'lcqc_read_settings' that
  #names the setting, instead of a misleading 'damaged file' or parser error further on
  wrong_setting <- function(setting, msg) {
    stop(structure(class = c("lcqc_read_settings", "error", "condition"), list(message = msg, call = NULL, setting = setting)))
  }
  sep_name <- function(s) switch(s, "\t" = "tabs", "," = "commas", ";" = "semicolons", paste0("'", s, "'"))
  if(sep %in% c("\\t", "tab")) sep <- "\t"
  auto_sep <- if(length(x) >= 2) { if(!any(mode %in% "gcms")) substr(x[2], 17, 17) else substr(x[2], 15, 15) } else ""
  if(sep=="auto") {
    sep <- auto_sep
  } else if(auto_sep %in% c("\t", ",", ";") && sep != auto_sep) {
    wrong_setting("sep", paste0("The column separator sep = \"", sep, "\" does not fit '", basename(src), "', whose columns are separated by ",
                                sep_name(auto_sep), ". Use sep = \"auto\"."))
  }
  #Section headings are whole lines in square brackets (a metadata value may contain brackets, e.g. 'Extract [batch 2]')
  headings <- grep("^\\[.*\\][[:space:]]*$", x, useBytes = TRUE)
  #An export that ends within its header sections, before any section with data (e.g. a copy cut short), is damaged
  secs <- trimws(grep("^\\[.*\\][[:space:]]*$", x, value = TRUE, useBytes = TRUE))
  if(length(secs) && secs[length(secs)] %in% c("[Header]", "[File Information]", "[Sample Information]", "[Option Information]",
                                               "[Original Files]", "[File Description]", "[Configuration]")) {
    damaged("the file ends in its header, before the sections with the data")
  }
  peaktab_idx <- grep(tags["ptab"], x, useBytes = TRUE)
  chrom_idx <- grep(tags["chrom"], x, useBytes = TRUE)
  simtab_idx <- grep(tags["simtab"], x, useBytes = TRUE)

  #Vector to store channel names (wavelengths and m/z for LC and GC-MS)
  chanvec <- c()

  #Retrieve chromatogram markers
  if (length(chrom_idx) != 0){

    cat("\nRetrieving chromatogram(s)...")

    #Extract header
    index <- chrom_idx+1
    line <- x[index]
    l <- length(strsplit(x = line, split = sep)[[1]])
    header <- strsplit(x = line, split = sep)
    chromlst <- list()
    seclab <- character(0)

    for(i in seq_along(header)) {
      #(a one-row matrix, so that a section header cut short after its first line is still a matrix)
      curhead <- rbind(curhead = header[[i]])
      curind <- index[[i]]
      headcols <- c()

      while (l > 1) {
        curind <- curind+1
        line <- strsplit(x = x[curind], split = sep)[[1]]
        l <- length(line)
        if(!any(mode %in% "gcms")) {
          #The first data line ends the section header (its first value may have a decimal comma)
          if (l == 1 | suppressWarnings(!is.na(as.numeric(sub(",", ".", line[1], fixed = TRUE))))) {
            headcols <- curhead[nrow(curhead),]
            curhead <- curhead[-nrow(curhead), , drop = FALSE]
            curind <- curind-1
            break
          }
        } else {
          if(l == 3 & line[1]==chromcols[1]) {
            headcols <- line
            break
          }
        }
        curhead <- rbind(curhead, line)
      }
      curhead <- list(curhead, headcols, curind)

      met <- curhead[[1]]
      #A section that holds fewer data lines than its '# of Points' line states (e.g. an export cut short by an
      #interrupted copy) is damaged: lines curhead[[3]] + 1 to curhead[[3]] + pts must all be data lines, and the
      #last of them complete (as many values as the first, ending in a digit) when the file ends there. A section
      #header that runs to the end of the file is damaged as well.
      pts <- if(ncol(met) >= 2) suppressWarnings(as.numeric(met[grep(tags["pts"], met[,1]), 2])) else numeric(0)
      if(length(pts) != 1 || is.na(pts)) {
        #(a header cut short inside a line, e.g. in its 'Interval(msec)' line, ends without a '# of Points' line)
        damaged(if(curhead[[3]] + 1 >= length(x)) paste0("the file ends in the chromatogram section ", x[chrom_idx[i]],
                                                         " before its data points") else
          paste0("the chromatogram section ", x[chrom_idx[i]], " has no valid '# of Points' line"))
      } else if(pts > 0) {
        last <- curhead[[3]] + pts
        nval <- function(s) length(strsplit(s, sep, fixed = TRUE, useBytes = TRUE)[[1]])
        if(last > length(x) || !all(grepl("^[[:space:]]*[-+]?[.,]?[0-9]", x[(curhead[[3]] + 1):last], useBytes = TRUE)) ||
           (last == length(x) && (nval(x[last]) < nval(x[curhead[[3]] + (pts > 1)]) ||
                                  !grepl("[0-9][[:space:]]*$", x[last], useBytes = TRUE)))) {
          damaged(paste0("the chromatogram section ", x[chrom_idx[i]], " has fewer data lines than the ",
                         format(pts, scientific = FALSE), " points stated in its '# of Points' line"))
        }
      }

      #Automatic decimal separator: a comma in the first data lines (only possible when columns are not comma-separated;
      #a spreadsheet re-save writes the first time, 0, without decimals)
      dl <- x[curhead[[3]] + seq_len(min(max(pts, 1), 5))]
      if(decsep=="auto") {
        decsep <- if(sep != "," && any(grepl(",", dl, fixed = TRUE))) "," else "."
      } else if(i == 1 && sep != "," && decsep %in% c(".", ",")) {
        #A decimal mark that the first data lines do not use, while they use the other one
        other <- setdiff(c(".", ","), decsep)
        if(!any(grepl(decsep, dl, fixed = TRUE)) && any(grepl(other, dl, fixed = TRUE))) {
          wrong_setting("decsep", paste0("The decimal separator decsep = \"", decsep, "\" does not fit '", basename(src),
                                         "', whose numbers have a decimal ", if(other == ".") "point" else "comma", ". Use decsep = \"auto\"."))
        }
      }

      if(identical(sep, decsep)) stop("The decimal separator ('decsep') and text delimiter ('sep') must not be equal!")

      if (decsep == ","){
        met[,2] <- gsub(",", ".", met[,2])
      }

      #Retrieve chromatogram: line curhead[[3]] holds the column names, so the '# of Points' data lines follow it
      #directly and are read without a header line (with a header line, the first data point was lost)
      nrows <- as.numeric(met[grep(tags["pts"], met[,1]),2])
      ncols <- 1

      #(the times are not used as row names: two equal retention times are allowed; a section of 0 points gives an
      #empty chromatogram)
      xx <- if(nrows > 0) {
        read.csv(file, skip = curhead[[3]], header = FALSE, sep = sep, colClasses="numeric", nrows = nrows, dec = decsep)
      } else as.data.frame(matrix(numeric(0), 0, if(mode == "gcms") 3 else 2))

      xx <- xx[!is.na(xx[,2]), , drop = FALSE]
      rownames(xx) <- NULL

      #Section label, used below to tell apart different chromatograms of the same name: e.g. "Detector A-Ch1",
      #"PDA-Ch1" or "Ch1" (from the section heading), or the GC-MS event (e.g. "1-1" of m/z "1-1 TIC")
      seclab[i] <- if(mode == "gcms") {
        sub("^(\\d+\\-\\d+) .*$|^.*$", "\\1", met[grep(tags["channel_id"], met[,1]),2][1])
      } else if(grepl("\\(", x[chrom_idx[i]])) {
        paste0(if(grepl("^\\[PDA", x[chrom_idx[i]])) "PDA-", sub("^[^(]*\\(([^)]*)\\).*$", "\\1", x[chrom_idx[i]]))
      } else ""

      #Retrieve extra data from channels (e.g. different Wavelengths from DAD or SIM data from GC-MS)
      if(!any(mode %in% "fid")) {
        #(the first such line when a section header has several, e.g. the excitation and emission wavelengths of a
        #fluorescence detector)
        channel_id <- utils::head(met[grep(tags["channel_id"], met[,1]),2], 1)
        channel_id <- if(mode=="gcms") gsub("^(\\d+\\-\\d+ )", "", channel_id) else if(mode=="lc") round(as.numeric(channel_id), 2)
        #An LC detector channel without a wavelength (e.g. a refractive index detector) is named by its section,
        #e.g. "Detector A-Ch1"; its peak table is then named without a wavelength (NA in 'chanvec')
        nowl <- mode == "lc" && (!length(channel_id) || all(is.na(channel_id)))
        chanvec <- c(chanvec, if(nowl) NA else channel_id)
        if(nowl) channel_id <- if(nzchar(seclab[i])) seclab[i] else gsub("^\\[|\\]$", "", x[chrom_idx[i]])
        colnames(xx) <- if(mode=="lc") c(tags["rt"], paste0(chromcols[2], " (", channel_id, ")")) else if(mode=="gcms") c(tags["rt"], paste0(chromcols[2:3], " (", channel_id, ")"))
      } else {
        channel_id <- "Chromatogram"
        colnames(xx) <- c(tags["rt"], chromcols[2])
      }
      chromlst[[i]] <- xx
      names(chromlst)[i] <- channel_id

      #Truncate chromatogram(s) according to 'trange' (rows are numbered from 1 again, as in the untruncated output)
      #(a missing limit, e.g. trange = c(NA, 5), leaves that side open)
      if(!all(is.na(trange))) {
        tr <- .tr_lim(trange)
        rtv <- chromlst[[i]][,tags["rt"]]
        chromlst[[i]] <- chromlst[[i]][!is.na(rtv) & rtv >= tr[1] & rtv <= tr[2], , drop = FALSE]
        rownames(chromlst[[i]]) <- NULL
      }

      #Make column names syntactically correct
      if(fix_names) colnames(chromlst[[i]]) <- gsub("^_|_$", "", gsub("\\.+", "_", make.names(colnames(chromlst[[i]]))))
    }

    #A repeat that differs from the earlier section only in its last value, at the end of a file that ends without
    #a line break, was cut inside its last number (e.g. the repeated TIC of a GC-MS export)
    k <- length(chromlst)
    if(!eol && k > 1 && pts > 0 && curhead[[3]] + pts == length(x)) {
      n <- nrow(chromlst[[k]])
      for(j in which(names(chromlst)[-k] == names(chromlst)[k])) {
        if(n > 0 && nrow(chromlst[[j]]) == n && !identical(chromlst[[j]], chromlst[[k]]) &&
           identical(chromlst[[j]][-n, , drop = FALSE], chromlst[[k]][-n, , drop = FALSE])) {
          damaged(paste0("the file ends inside the last value of the chromatogram section ", x[chrom_idx[k]]))
        }
      }
    }

    #Chromatograms with the same name: exact repeats (e.g. the TIC that GCMSsolution exports twice) are removed, while
    #different chromatograms (e.g. a detector channel and a PDA channel at the same wavelength) are all kept and
    #named "<name> (<section label>)", e.g. "254 (Detector A-Ch1)" and "254 (PDA-Ch1)"
    nms <- names(chromlst)
    rpt <- vapply(seq_along(chromlst), function(k) {
      any(vapply(which(nms[seq_len(k-1)] == nms[k]), function(j) identical(chromlst[[j]], chromlst[[k]]), logical(1)))
    }, logical(1))
    chromlst <- chromlst[!rpt]
    nms <- nms[!rpt]
    seclab <- seclab[!rpt]
    clash <- nms %in% nms[duplicated(nms)]
    if(any(clash)) {
      lab <- !is.na(seclab) & nzchar(seclab)
      nms[clash & lab] <- paste0(nms[clash & lab], " (", seclab[clash & lab], ")")
      names(chromlst) <- make.unique(nms, sep = " ")
    }

    #Merge chromatograms by retention time
    #my_merge <- function(df1, df2, byval = tags["rt"]) { # Create own merging function
    #  merge(df1, df2, by = byval, all = TRUE)
    #}
    #xx <- Reduce(my_merge, chromlst)

  } else {
    #An export without any chromatogram section (of any mode) that ends in the middle of a line was cut short
    #before its chromatograms (e.g. in the MS similarity table). A complete export that holds only tables (or
    #tables and PDA 3D data) may end without a line break in its last line, e.g. '# of IDs<tab>0', or in a section
    #that follows the chromatograms in an export (PDA 3D data, fraction collection report, MS spectra).
    if(!any(grepl("^\\[(MS Chromatogram|Chromatogram|LC Chromatogram|PDA Multi Chromatogram)", x, useBytes = TRUE))) {
      if(!eol && !(startsWith(ll, "# of ") && endsWith(ll, paste0(sep, "0"))) &&
         !(length(secs) && secs[length(secs)] %in% c("[PDA 3D]", "[Fraction Collection Report]", "[MS Spectrum]"))) {
        damaged("the file ends in the middle of a line, before its chromatograms")
      }
    }
    #A similarity table cut before its column names is a damaged file (checked again where the table is read)
    if(simtable & mode == "gcms" & length(simtab_idx)>0 && length(x) <= simtab_idx[1]+1) {
      damaged(paste0("the file ends in the section ", x[simtab_idx[1]], " before its column names"))
    }
    if (!ptable & !simtable) stop("Chromatogram not found!") else warning("Chromatogram not found!")
    chromlst <- "No chromatogram was found."
  }

  #Extract peak table (optionally)
  if(ptable) {
    if (length(peaktab_idx) != 0) {

      cat("\nRetrieving peak table(s)...")

      pind <- if(mode=="gcms") 2:4 else 1:3

      peak_tab <- lapply(peaktab_idx, function(idx){
        nrows <- as.numeric(strsplit(x = x[idx+1], split = sep)[[1]][2])
        if (!is.na(nrows) && nrows > 0){
          #A peak table that ends before its '# of Peaks' rows (e.g. an export cut short) is damaged
          if(length(x) < idx + pind[1] + 1 + nrows) {
            damaged(paste0("the peak table section ", x[idx], " has fewer rows than the ",
                           format(nrows, scientific = FALSE), " peaks stated in its '# of Peaks' line"))
          }
          time_column <- grep(tags["rt"], strsplit(x = x[[idx+pind[2]]], split = sep)[[1]])
          t1 <- strsplit(x = x[[idx+pind[3]]], split = sep)[[1]][time_column]
          decsep <- if(isTRUE(grepl(".", t1, fixed = TRUE))) "." else if(isTRUE(grepl(",", t1, fixed = TRUE))) "," else
            if(decsep %in% c(".", ",")) decsep else "."

          #Exports do not quote their fields, so a double quote in a peak name (e.g. 6"-malonyl) is part of the name:
          #fields are read as quoted only when one starts with a quote and every line holds an even number of quotes
          tl <- x[idx + pind[2] + 0:nrows]
          nq <- lengths(regmatches(tl, gregexpr("\"", tl, fixed = TRUE)))
          qt <- if(any(startsWith(trimws(unlist(strsplit(tl, sep, fixed = TRUE))), "\"")) && all(nq %% 2 == 0)) "\"" else ""
          pt <- utf8_df(read.csv(file, skip = idx+pind[1], sep = sep, nrows = nrows, dec = decsep, quote = qt))
          #Columns whose export name ends in '%' (e.g. GC-MS "Area%", LC "Conc. %"), named "<name>_Percent" below
          hdr <- strsplit(x[idx + pind[2]], sep, fixed = TRUE)[[1]]
          attr(pt, "pct_cols") <- if(length(hdr) == ncol(pt)) names(pt)[grepl("%[[:space:]]*$", hdr)] else intersect(names(pt), "Area.")
          pt
        } else NA
      })

      #Assign names to the peak table
      if(length(chanvec)>0 & length(chanvec)==length(peak_tab)) {
        names(peak_tab) <- paste0(gsub("\\[|\\]","", x[peaktab_idx]),
                                  ifelse(is.na(chanvec), "", paste0(": ", chanvec, if(mode=="gcms") " m/z" else if(mode=="lc") " nm")))
      } else names(peak_tab) <- gsub("\\[|\\]","", x[peaktab_idx])
      #peak_tab <- peak_tab[[1]]

      #Peak tables without peaks ('# of Peaks' 0, or an empty section) are left out, as in read_shim_bin()
      peak_tab <- peak_tab[vapply(peak_tab, is.data.frame, logical(1))]
      if(!length(peak_tab)) peak_tab <- peak_names <- peak_cas <- "No peak table was found."

      for(i in if(is.list(peak_tab)) seq_along(peak_tab) else integer(0)) {
        curptab <- peak_tab[[i]]
        pct <- attr(curptab, "pct_cols")
        attr(curptab, "pct_cols") <- NULL

        #Flag items in the peak table where Compound Name is not unknown but CAS is not available
        if(mode=="gcms") {
          curptab[,"CAS_Flag"] <- ifelse((curptab[,tags["pname"]]!="Unknown" | nchar(curptab[,tags["pname"]])>0) & curptab[,grep("CAS", colnames(curptab))]=="0-00-0", 1, 0)
        }

        #Optionally filter peak table columns to leave only the relevant ones
        if(fil_cols) {
          cat("\nFiltering peak table columns to leave the most relevant ones...")
          curptab <- curptab[,cols]
        }

        #Change any empty compound names to "Unknown" and/or take care of duplicated compound names/identifications
        if(mode=="gcms") {
          if(rm_dups) {
            cat("\nRemoving duplicate compound names/identifications...")
            dupchk <- (duplicated(curptab[,tags["pname"]]) | duplicated(curptab[,tags["pname"]], fromLast = TRUE))
            empty_length <- length(which(dupchk))
            curptab[dupchk, c(tags["pname"], "SI", "CAS..")] <- list(rep("Unknown", empty_length),
                                                                     rep(0, empty_length),
                                                                     rep("0-00-0", empty_length))
          } #else {
          #dupchk <- nchar(curptab[,tags["pname"]])==0
          #empty_length <- length(which(dupchk))
          #curptab[dupchk, c(tags["pname"],"SI")] <- list(rep("Unknown", empty_length),
          #                                                rep(0, empty_length))
          #}
        }

        #Truncate peak table according to 'trange' (a missing limit leaves that side open)
        if(!all(is.na(trange))) {
          tr <- .tr_lim(trange)
          rtv <- curptab[,tags["rt"]]
          curptab <- curptab[!is.na(rtv) & rtv >= tr[1] & rtv <= tr[2], , drop = FALSE]
        }

        #(Optionally) retrieve peak names and/or CAS numbers (of the peaks within 'trange')
        # Assign to the pre-initialized variables
        peak_names <- if(pnames) curptab[,tags["pname"]] else "Peak names were not retrieved."
        peak_cas <- if(pcas & mode=="gcms") curptab[,tags["cas"]] else "Peak CAS numbers were not retrieved."

        #Adjust column names to be "prettier". Columns whose export name ends in '%' become "<name>_Percent" (e.g.
        #"Area%" -> "Area_Percent", "Conc. %" -> "Conc_Percent"); an LC "Area Ratio" column is not an area percentage
        cn <- colnames(curptab)
        isp <- cn %in% pct
        cn <- gsub(" ", "_", gsub("\\.", "", cn))
        cn[isp] <- paste0(cn[isp], "_Percent")
        colnames(curptab) <- cn

        #Make column names syntactically correct
        if(fix_names) colnames(curptab) <- gsub("^_|_$", "", gsub("\\.+", "_", make.names(colnames(curptab))))

        #Calculate Area_Percentages where none are present
        if(!any(colnames(curptab) %in% "Area_Percent")) {
          cat("\nCalculating peak area percentages of all peaks via standard Area Normalisation...")
          curptab[,"Area_Percent"] <- curptab[,grep("^Area$", colnames(curptab))]/sum(curptab[,grep("^Area$", colnames(curptab))], na.rm = TRUE)*100
        }
        peak_tab[[i]] <- curptab
      }

    } else {
      if(!simtable) stop("Peak table not found!") else warning("Peak table not found!")
      peak_tab <- peak_names <- peak_cas <- "No peak table was found."
    }
  } else peak_tab <- peak_names <- peak_cas <- "The peak table was not retrieved."

  #Retrieve MS similarity search table
  if(simtable & mode == "gcms" & length(simtab_idx)>0) {

    cat("\nRetrieving MS Similary Search Results table...")

    #Retrieve first correct line of MS Similarity table
    simind <- simtab_idx+1
    #A complete export always has the table's column names after its '# of Spectrum' line
    if(length(x) <= simind[1]) damaged(paste0("the file ends in the section ", x[simtab_idx[1]], " before its column names"))
    nrows <- as.numeric(strsplit(x = x[simind], split = sep)[[1]][2])

    #Double check that the heading index+2 is not the chromatogram (an export may have no chromatogram)
    if(any(tags["chrom"] %in% x[simind+2]) | isTRUE(any(simind+2 == chrom_idx[1]))) nrows <- 1

    #(quotes as in the peak tables: a field is quoted only when one starts with a quote and the lines hold an even number)
    nxt_sec <- headings[headings > simind[1]][1]
    tl <- x[(simind[1] + 1):(if(is.na(nxt_sec)) length(x) else nxt_sec - 1)]
    nq <- lengths(regmatches(tl, gregexpr("\"", tl, fixed = TRUE)))
    qt <- if(any(startsWith(trimws(unlist(strsplit(tl, sep, fixed = TRUE))), "\"")) && all(nq %% 2 == 0)) "\"" else ""
    sim_tab <- utf8_df(read.csv(file, skip = simind, sep = sep, dec = if(decsep == "auto") "." else decsep, quote = qt))
    #The sections after the table (read along to the end of the file) are not part of it: in a copy cut short, a
    #partial last line (e.g. "49" of an MS spectrum line) could otherwise pass as a table row
    nxt <- match(TRUE, grepl("^\\[", as.character(sim_tab[[1]]), useBytes = TRUE))
    if(!is.na(nxt)) sim_tab <- sim_tab[seq_len(nxt - 1), , drop = FALSE]

    #Filter out irrelevant columns
    sim_tab <- sim_tab[,1:7]

    #Filter out irrelevant rows
    sim_tab <- sim_tab[sim_tab[,1] %in% 1:nrows,]

    if(nrow(sim_tab) > 0) { #Only carry out the following operations if the Similarity Table is NOT empty!
      #Delete spaces in CAS numbers and Molecular Formulae
      sim_tab[,grep("CAS", colnames(sim_tab))] <- gsub(" ", "", sim_tab[,grep("CAS", colnames(sim_tab))])
      sim_tab[,grep("Mol.Form", colnames(sim_tab))] <- gsub(" ", "", sim_tab[,grep("Mol.Form", colnames(sim_tab))])

      #Delete synonyms to compound names, only leaving the first name variant
      sim_tab[,tags["pname"]] <- sapply(strsplit(sim_tab[,tags["pname"]], " \\$\\$ "), function(x) x[1])

      #If peak table was also retrieved, confirm CAS numbers and SI values while adding Molecular Weight (MolWeight) and Formulae (MolForm)
      if(is.data.frame(peak_tab)) {

        cat("\nConfirming correctness of CAS and other identifiers in the Peak Table...")

        peak_tab[,c("MolWeight", "MolForm")] <- NA

        #Define relevant columns
        colvec <- c("Peak", "SI", "CAS", "Name", "Spectrum", "Weight", "Form")
        sc <- sapply(colvec, function(x) grep(paste0(".*", x, ".*"), colnames(sim_tab)))
        pc <- sapply(colvec, function(x) grep(paste0(".*", x, ".*"), colnames(peak_tab)))
        names(sc) <- names(pc) <- c("pk", "si", "cas", "pname", "spec", "mw", "mf")
        sc <- unlist(sc[lapply(sc,length)>0])
        pc <- unlist(pc[lapply(pc,length)>0])

        #Identify target rows (where non-duplicated compound identifications are present)
        tarows <- which(!(peak_tab[,tags["pname"]] %in% "Unknown" | nchar(peak_tab[,tags["pname"]])==0))

        #Loop through the identified rows
        for(i in tarows) {
          pnum <- peak_tab[i, pc["pk"]] #chromcols[1]
          pnam <- peak_tab[i,pc["pname"]]
          p_si <- peak_tab[i,pc["si"]]
          p_cas <- peak_tab[i,pc["cas"]]
          specs <- sim_tab[sim_tab[,sc["spec"]] %in% pnum,]
          whichit <- which(specs[,sc["pname"]] %in% pnam)[1]
          if(length(whichit)>0) {
            spechit <- specs[whichit,]
            peak_tab[i,pc[c("si","cas","mw","mf")]] <- spechit[,sc[c("si","cas","mw","mf")]]
          }
        }
      }

      #Adjust column names to be "prettier"
      colnames(sim_tab) <- gsub(" ", "_", gsub("\\.", "", colnames(sim_tab)))

      #Make column names syntactically correct
      if(fix_names) colnames(sim_tab) <- gsub("^_|_$", "", gsub("\\.+", "_", make.names(colnames(sim_tab))))
    }
  } else sim_tab <- "MS Similarity Table was not retrieved."

  #Unify common column names (useful when two or more chromatograms from different instruments/software are to be compared later...)
  if(!any(is.na(unify_cols))) {
    cat("\nAssigning universal column names for key variables... see 'unify_cols' argument.")
    if(!is.list(peak_tab) & is.data.frame(peak_tab)) {
      peak_tab <- list(peak_tab)
    }
    if(all(sapply(peak_tab, is.data.frame))) peak_tab <- lapply(peak_tab, function(x) {
      colnames(x)[1:8] <- unify_cols
      return(x)
    })
    if(is.data.frame(chromlst[[1]])) {
      chromnm_bckp <- names(chromlst)
      chromlst <- lapply(seq_along(chromlst), function(x) setNames(chromlst[[x]], replace(colnames(chromlst[[x]]), 1, unify_cols[2])))
      names(chromlst) <- chromnm_bckp
    }
  }

  #Read/extract metadata
  if(metadata){

    cat("\nRetrieving metadata...")

    idx <-  which(x[headings] %in%
                    c("[Header]", "[File Information]", "[Sample Information]",
                      "[Original Files]", "[File Description]", "[Configuration]") #"[Configuration]" optional, not present in GC-MS ASCII
    )
    meta_start <- headings[min(idx)]
    meta_end <- headings[max(idx) + 1]
    meta <- x[(meta_start+1):(meta_end-1)]
    meta <- meta[meta!=""]
    #(section headings only: a value may contain brackets, e.g. 'Extract [batch 2]')
    meta <- meta[!grepl("^\\[.*\\][[:space:]]*$", meta)]
    meta <- stringr::str_split_fixed(meta, pattern = sep, n = 2)
    if (exists("met")){
      meta <- rbind(meta, met)
    }
    rownames(meta) <- meta[, 1]
    meta <- as.list(meta[,2])

  } else meta <- "Metadata was not retrieved."

  return(list(metadata = meta, chromatogram = chromlst, ptable = peak_tab, simtable = sim_tab, pnames = peak_names, pcas = peak_cas))
}
