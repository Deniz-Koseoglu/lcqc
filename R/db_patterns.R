#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#SERIAL AND LOT NUMBER PATTERNS (section 1.4 of design/phase2_database_spec.md): templates or 're:<regex>' per
#product line, checked on entry (full match, case ignored) and used to read serials from text (embedded match
#bounded by non-alphanumeric characters). Pure R: no database needed.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#Template tokens (longest first at each position) and their regular expressions.
.lcqc_pattern_tokens <- c(YYYY = "(19|20)\\d\\d", YY = "\\d\\d", MM = "(0[1-9]|1[0-2])", WW = "(0[1-9]|[1-4]\\d|5[0-3])")

#Escape one literal character for a regular expression.
.lcqc_re_meta <- strsplit("[](){}.^$|*+?\\", "")[[1]]
.lcqc_re_escape <- function(ch) if (ch %in% .lcqc_re_meta) paste0("\\", ch) else ch

#The body (no anchors) of the regular expression of a template.
.lcqc_template_body <- function(tpl) {
  ch <- strsplit(enc2utf8(tpl), "")[[1]]
  out <- character()
  i <- 1L
  n <- length(ch)
  while (i <= n) {
    c1 <- ch[i]
    tok <- NULL
    for (t in names(.lcqc_pattern_tokens)) {
      k <- nchar(t)
      if (i + k - 1L <= n && identical(paste(ch[i:(i + k - 1L)], collapse = ""), t)) {
        tok <- t
        break
      }
    }
    if (!is.null(tok)) {
      out <- c(out, .lcqc_pattern_tokens[[tok]])
      i <- i + nchar(tok)
    } else if (c1 == "#") {
      j <- i
      while (j < n && ch[j + 1L] == "#") j <- j + 1L
      k <- j - i + 1L
      out <- c(out, if (k == 1L) "\\d" else paste0("\\d{", k, "}"))
      i <- j + 1L
    } else if (c1 == "@") {
      out <- c(out, "\\p{L}")
      i <- i + 1L
    } else if (c1 == "?") {
      out <- c(out, "[\\p{L}\\d]")
      i <- i + 1L
    } else if (c1 == "*") {
      out <- c(out, "[A-Za-z0-9_-]+")
      i <- i + 1L
    } else if (c1 == "\\") {
      if (i == n) .lcqc_abort("lcqc_bad_pattern", paste0("The pattern '", tpl, "' ends with a single backslash."),
                              pattern = tpl)
      out <- c(out, .lcqc_re_escape(ch[i + 1L]))
      i <- i + 2L
    } else {
      out <- c(out, .lcqc_re_escape(c1))
      i <- i + 1L
    }
  }
  paste(out, collapse = "")
}

#' @title Regular expression of a serial or lot number pattern
#'
#' @description Converts a serial or lot number pattern of a product line (a template such as
#' \code{"C18-YYYY######"}, or a regular expression written as \code{"re:<regex>"}) into a regular expression.
#'
#' @param pattern A single pattern (\code{character}).
#' @param anchored \code{TRUE} (default) for a full match of the whole text (\code{^...$}), \code{FALSE} to find the
#' pattern inside a longer text, bounded on both sides by a character that is not a letter or digit (or the start or
#' end of the text).
#'
#' @return A \code{character} string: a regular expression (ICU syntax, as used by \pkg{stringi}; for these
#' patterns the same as Perl syntax), to be matched ignoring letter case.
#' \code{NA} or an empty pattern gives \code{NA}.
#'
#' @details Template characters: \code{#} one digit; \code{@} one letter; \code{?} one letter or digit; \code{YYYY} a
#' year (\code{19xx} or \code{20xx}); \code{YY} two digits; \code{MM} a month (01-12); \code{WW} a week (01-53);
#' \code{*} one or more letters, digits, \code{_} or \code{-}; \code{\\x} the character \code{x} itself. Every other
#' character stands for itself (regular-expression characters are escaped). Runs of \code{#} are written as
#' \code{\\d{n}}, so \code{"C18-YYYY######"} becomes \code{^C18-(19|20)\\d\\d\\d{6}$}. Matching ignores letter case.
#'
#' A pattern starting with \code{re:} is used as a regular expression (ICU syntax, which for ordinary patterns is
#' the Perl syntax). A template or regular expression
#' that cannot be used raises a condition of class \code{lcqc_bad_pattern}.
#'
#' @seealso \code{\link{lcqc_pattern_check}}, \code{\link{lcqc_pattern_find}}
#' @export
#'
#' @examples
#' lcqc_pattern_regex("C18-YYYY######")
#' lcqc_pattern_regex("re:^L[0-9]{4}$")
lcqc_pattern_regex <- function(pattern, anchored = TRUE) {
  if (is.null(pattern) || !length(pattern)) return(NA_character_)
  if (length(pattern) != 1L) stop("'pattern' must be a single pattern.", call. = FALSE)
  if (is.na(pattern)) return(NA_character_)
  pattern <- enc2utf8(as.character(pattern))
  ck <- paste0(isTRUE(anchored), "|", pattern)
  hit <- .lcqc_pattern_cache[[ck]]
  if (!is.null(hit)) return(hit)
  if (!nzchar(trimws(pattern))) return(NA_character_)
  if (startsWith(pattern, "re:")) {
    body <- substring(pattern, 4L)
    if (!nzchar(body)) .lcqc_abort("lcqc_bad_pattern", "The regular expression after 're:' is empty.", pattern = pattern)
    body <- sub("^\\^", "", body)
    if (grepl("[^\\\\]\\$$|^\\$$", body)) body <- sub("\\$$", "", body)
    body <- paste0("(?:", body, ")")
  } else {
    body <- .lcqc_template_body(pattern)
  }
  re <- if (anchored) paste0("^", body, "$") else paste0("(?<![\\p{L}\\p{N}])", body, "(?![\\p{L}\\p{N}])")
  ok <- tryCatch({
    stringi::stri_detect_regex("x", re)
    TRUE
  }, error = function(e) e, warning = function(w) w)
  if (!isTRUE(ok)) {
    .lcqc_abort("lcqc_bad_pattern", paste0("The pattern '", pattern, "' is not a valid pattern: ",
                                           conditionMessage(ok)), pattern = pattern)
  }
  .lcqc_pattern_cache[[ck]] <- re
  re
}

#Compiled (checked) patterns of this R session: pattern -> regular expression.
.lcqc_pattern_cache <- new.env(parent = emptyenv())

#' @title Check identifiers against a pattern
#'
#' @description Tells whether serial or lot numbers match the pattern of their product line (full match, letter case
#' ignored).
#'
#' @param x A \code{character} vector of serial or lot numbers.
#' @param pattern A single pattern (template or \code{"re:<regex>"}, see \code{\link{lcqc_pattern_regex}}); \code{NA},
#' \code{NULL} or \code{""} means no pattern.
#'
#' @return A \code{logical} vector as long as \code{x}: \code{TRUE} where the text matches (always \code{TRUE} without
#' a pattern), \code{FALSE} otherwise (also for \code{NA} or empty text).
#'
#' @seealso \code{\link{lcqc_pattern_regex}}
#' @export
#'
#' @examples
#' lcqc_pattern_check(c("C18-2026000123", "C18-26-123"), "C18-YYYY######")
lcqc_pattern_check <- function(x, pattern) {
  x <- as.character(x)
  re <- lcqc_pattern_regex(pattern, anchored = TRUE)
  if (is.na(re)) return(rep(TRUE, length(x)))
  x <- stringi::stri_trim_both(enc2utf8(x))
  out <- !is.na(x) & nzchar(x)
  out[out] <- stringi::stri_detect_regex(x[out], re, case_insensitive = TRUE)
  out
}

#' @title Find serial or lot numbers in a text
#'
#' @description Finds every place in a text (a file name, Sample ID or Sample Name) that matches one of the given
#' patterns, bounded by characters that are not letters or digits.
#'
#' @param text A \code{character} vector of texts.
#' @param patterns The patterns to try: a \code{character} vector (its names, when present, are used as
#' \code{line_id}), or a \code{data.frame} with the columns \code{pattern} and optionally \code{line_id} (for example
#' the active product lines with their \code{serial_pattern}). Missing patterns are skipped.
#'
#' @return A \code{data.frame} with one row per match: \code{text} (the searched text), \code{match} (the text found,
#' as written), \code{pattern} and \code{line_id} (\code{NA} when not known). No match gives zero rows.
#'
#' @seealso \code{\link{lcqc_pattern_regex}}
#' @export
#'
#' @examples
#' lcqc_pattern_find("Run_C18-2026000123_inj2.lcd", c("1" = "C18-YYYY######"))
lcqc_pattern_find <- function(text, patterns) {
  out <- data.frame(text = character(), match = character(), pattern = character(), line_id = numeric(),
                    stringsAsFactors = FALSE)
  if (is.data.frame(patterns)) {
    pat <- as.character(patterns$pattern)
    ids <- if (!is.null(patterns$line_id)) as.numeric(patterns$line_id) else rep(NA_real_, length(pat))
  } else {
    pat <- as.character(patterns)
    ids <- if (!is.null(names(patterns))) suppressWarnings(as.numeric(names(patterns))) else rep(NA_real_, length(pat))
  }
  keep <- !is.na(pat) & nzchar(trimws(pat))
  pat <- pat[keep]
  ids <- ids[keep]
  text <- enc2utf8(as.character(text))
  for (t in text[!is.na(text) & nzchar(text)]) {
    for (k in seq_along(pat)) {
      re <- lcqc_pattern_regex(pat[k], anchored = FALSE)
      m <- stringi::stri_extract_all_regex(t, re, case_insensitive = TRUE, omit_no_match = TRUE)[[1]]
      for (s in unique(m)) out[nrow(out) + 1L, ] <- list(t, s, pat[k], ids[k])
    }
  }
  out
}

#Add 1 to a string of decimal digits (any length), keeping its width unless it overflows ("0099" -> "0100",
#"99" -> "100").
.lcqc_digits_add <- function(d, k) {
  if (k == 0) return(d)
  w <- nchar(d)
  if (w <= 15L && as.numeric(d) + k < 1e15) {
    s <- formatC(as.numeric(d) + k, format = "f", digits = 0, big.mark = "")
    return(if (nchar(s) < w) paste0(strrep("0", w - nchar(s)), s) else s)
  }
  #long digit runs: column arithmetic on the characters
  v <- as.integer(strsplit(d, "")[[1]])
  carry <- k
  for (i in rev(seq_along(v))) {
    s <- v[i] + carry
    v[i] <- s %% 10
    carry <- s %/% 10
    if (carry == 0) break
  }
  paste0(if (carry > 0) as.character(carry) else "", paste(v, collapse = ""))
}

#' @title A range of consecutive serial numbers
#'
#' @description Builds \code{n} consecutive serial numbers from a first one, by counting up its last run of digits.
#'
#' @param first The first serial number (\code{character}), e.g. \code{"C18-2026000123"}.
#' @param n How many serial numbers (a whole number, at least 1).
#'
#' @return A \code{character} vector of \code{n} serial numbers, starting with \code{first}.
#'
#' @details Only the last run of digits counts up; the text before and after it is kept. The run keeps its width
#' (leading zeros), \code{"0099"} is followed by \code{"0100"}, and it only grows when it overflows (\code{"99"} ->
#' \code{"100"}). A serial number without digits raises a condition of class \code{lcqc_bad_serial}.
#'
#' @export
#'
#' @examples
#' lcqc_serial_range("C18-2026000098", 4)
#' lcqc_serial_range("A-0099-X", 2)
lcqc_serial_range <- function(first, n) {
  if (is.null(first) || length(first) != 1L || is.na(first) || !nzchar(trimws(first))) {
    stop("'first' must be one serial number.", call. = FALSE)
  }
  n <- suppressWarnings(as.numeric(n))
  if (length(n) != 1L || is.na(n) || n < 1 || n != round(n)) stop("'n' must be a whole number of at least 1.",
                                                                    call. = FALSE)
  first <- .lcqc_clean_text(first)
  m <- regexpr("[0-9]+(?=[^0-9]*$)", first, perl = TRUE)
  if (m < 0) {
    .lcqc_abort("lcqc_bad_serial", paste0("The serial number '", first, "' has no digits to count up."), serial = first)
  }
  pre <- substr(first, 1L, m - 1L)
  digits <- regmatches(first, m)
  post <- substr(first, m + attr(m, "match.length"), nchar(first))
  vapply(seq_len(n) - 1L, function(k) paste0(pre, .lcqc_digits_add(digits, k), post), character(1))
}
