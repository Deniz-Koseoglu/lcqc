#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#SPECIFICATION TEXT (Phase 3, design/phase3_certificates_spec.md sections 2.3, 5.10, critique F14, F29, R19, R20):
#reading the free-text limits typed in tab 9 ("NLT 12000", "0,80-1,20", "ne menee 12000" in Cyrillic, "en fazla 1,5")
#into specification limits, and writing specification limits as they are shown and printed (">= 12 000" with the sign,
#"0,90-1,30" with an en dash in Russian, "%RSD area <= 0.85"). Nothing parses free text at run time: the method
#editor proposes specification rows from tab 9 with lcqc_spec_parse() and the user confirms them. Non-ASCII characters
#are escaped (\uXXXX) and Russian words transliterated in comments, so that the source stays ASCII.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#The words that open a one-sided limit, as regular expressions on the lower-case text: ge (>=), gt (>), le (<=),
#lt (<). Longer forms come first ("ne bolee" before "bolee", ">=" before ">"). A word must be followed by a space, a
#sign or a digit, so that "min" (a minimum) does not take the start of another word.
.lcqc_spec_ops <- list(
  ge = c(">=", "nlt", "not less than", "at least", "minimum", "min\\.?",
         "\u043d\u0435 \u043c\u0435\u043d\u0435\u0435",            #ne menee
         "\u043d\u0435 \u043c\u0435\u043d\u044c\u0448\u0435",      #ne menshe
         "\u043d\u0435 \u043d\u0438\u0436\u0435",                  #ne nizhe
         "en az", "asgari"),
  le = c("<=", "nmt", "not more than", "at most", "maximum", "max\\.?",
         "\u043d\u0435 \u0431\u043e\u043b\u0435\u0435",            #ne bolee
         "\u043d\u0435 \u0431\u043e\u043b\u044c\u0448\u0435",      #ne bolshe
         "\u043d\u0435 \u0432\u044b\u0448\u0435",                  #ne vyshe
         "en fazla", "en \u00e7ok", "azami"),                      #en cok
  gt = c(">", "more than", "greater than",
         "\u0431\u043e\u043b\u0435\u0435",                         #bolee
         "\u0431\u043e\u043b\u044c\u0448\u0435",                   #bolshe
         "\u0441\u0432\u044b\u0448\u0435"),                        #svyshe
  lt = c("<", "less than",
         "\u043c\u0435\u043d\u0435\u0435",                         #menee
         "\u043c\u0435\u043d\u044c\u0448\u0435")                   #menshe
)

#The English messages of the refusal reasons of lcqc_spec_parse() (the app shows its own text by reason).
.lcqc_spec_parse_msg <- c(
  empty = "The specification is empty.",
  ambiguous_comma = paste0("A comma followed by three digits (as in 1,500) can be a decimal comma (1.5) or a ",
                           "thousands separator (1500): type the number with a decimal point, or without the comma."),
  no_operator = paste0("A single number is not a limit: give a limit such as '>= 12000', 'NMT 1.5' or a range ",
                       "such as '0.8-1.2'."),
  unrecognised = "The specification is not in a form LCQC reads (for example '>= 12000', 'NMT 1.5', '0.8-1.2').",
  reversed = "The lower limit is above the upper limit.",
  decimals = "A limit can have at most 6 decimals."
)

#Refuse a specification text: a condition of class lcqc_spec_parse with $reason and $text.
.lcqc_spec_refuse <- function(reason, text) {
  .lcqc_abort("lcqc_spec_parse", paste0(.lcqc_spec_parse_msg[[reason]], " (", text, ")"), reason = reason,
              text = text)
}

#One number as typed: list(value, decimals), or the refusal reason (a string). Thousands may be grouped with spaces
#or apostrophes ("12 000"), with commas when there is also a decimal point or more than one group ("12,000.5",
#"1,000,000"), or with points when there is also a decimal comma or more than one group ("1.000,5", "1.000.000").
#A single comma is a decimal comma ("1,5", "0,800"), except a comma after 1-3 digits (not 0) followed by exactly three
#digits ("1,500", "12,000"), which is refused as ambiguous (critique R20). A single point is a decimal point.
.lcqc_spec_num <- function(tok) {
  tok <- trimws(tok)
  sgn <- 1
  if (grepl("^[-+]", tok)) {
    if (startsWith(tok, "-")) sgn <- -1
    tok <- trimws(substring(tok, 2))
  }
  int <- NULL
  frac <- ""
  if (grepl("[ ']", tok)) {
    if (!grepl("^[0-9]{1,3}([ '][0-9]{3})+([.,][0-9]+)?$", tok)) return("unrecognised")
    int <- gsub("[ ']", "", sub("[.,][0-9]+$", "", tok))
    if (grepl("[.,]", tok)) frac <- sub("^.*[.,]", "", tok)
  } else if (grepl(",", tok) && grepl("\\.", tok)) {
    if (grepl("^[0-9]{1,3}(,[0-9]{3})+\\.[0-9]+$", tok)) {
      int <- gsub(",", "", sub("\\.[0-9]+$", "", tok))
      frac <- sub("^.*\\.", "", tok)
    } else if (grepl("^[0-9]{1,3}(\\.[0-9]{3})+,[0-9]+$", tok)) {
      int <- gsub("\\.", "", sub(",[0-9]+$", "", tok))
      frac <- sub("^.*,", "", tok)
    } else return("unrecognised")
  } else if (grepl(",", tok)) {
    if (grepl(",.*,", tok)) {
      if (!grepl("^[0-9]{1,3}(,[0-9]{3})+$", tok)) return("unrecognised")
      int <- gsub(",", "", tok)
    } else if (grepl("^[1-9][0-9]{0,2},[0-9]{3}$", tok)) {
      return("ambiguous_comma")
    } else if (grepl("^[0-9]*,[0-9]+$", tok)) {
      int <- sub(",.*$", "", tok)
      frac <- sub("^.*,", "", tok)
    } else return("unrecognised")
  } else if (grepl("\\.", tok)) {
    if (grepl("\\..*\\.", tok)) {
      if (!grepl("^[0-9]{1,3}(\\.[0-9]{3})+$", tok)) return("unrecognised")
      int <- gsub("\\.", "", tok)
    } else if (grepl("^[0-9]*\\.[0-9]+$", tok)) {
      int <- sub("\\..*$", "", tok)
      frac <- sub("^.*\\.", "", tok)
    } else return("unrecognised")
  } else if (grepl("^[0-9]+$", tok)) {
    int <- tok
  } else return("unrecognised")
  if (!nzchar(int)) int <- "0"
  v <- as.numeric(paste0(int, if (nzchar(frac)) paste0(".", frac)))
  list(value = sgn * v, decimals = nchar(frac))
}

#' @title Read a specification limit typed as text
#'
#' @description Reads the limit of a specification from the free text typed in tab 9 (Column Performance) or in a
#' method document: one-sided limits (\code{">10000"}, \code{">= 12 000"} or with the sign \eqn{\ge},
#' \code{"NLT 12000"}, \code{"NMT 1.5"}, \code{"<= 2.0 \%"}, the Russian \emph{ne menee 12000} and \emph{ne bolee
#' 1,5} (in Cyrillic), the Turkish \code{"en az 12000"} and \code{"en fazla 1,5"}) and ranges (\code{"0.8-1.2"},
#' \code{"0,80-1,20"} with a hyphen or an en dash, \code{"1.00 +/- 0.05"}).
#'
#' @param text One string.
#'
#' @return A \code{list}: \code{lower}, \code{upper} (\code{NA} for no limit), \code{lower_incl}, \code{upper_incl} (1:
#' \eqn{\ge}/\eqn{\le}, 0: >/<) and \code{decimals} (the decimals of the limit as typed, the larger of the two for a
#' range: \code{"0.90"} -> 2, \code{"12 000"} -> 0). Attribute \code{unit}: the text after the number (\code{"\%"},
#' \code{"bar"}, \code{"min"}), or \code{NA}.
#'
#' @details Accepted forms (case is ignored, spaces are optional):
#' \itemize{
#'   \item at least: \code{>=}, \eqn{\ge}, \code{=>}, \code{NLT}, \code{not less than}, \code{at least},
#'   \code{min}, \code{minimum}, Russian \emph{ne menee}, \emph{ne menshe}, \emph{ne nizhe}, Turkish \code{en az},
#'   \code{asgari}; more than: \code{>}, \code{more than}, \code{greater than}, Russian \emph{bolee},
#'   \emph{bolshe}, \emph{svyshe};
#'   \item at most: \code{<=}, \eqn{\le}, \code{=<}, \code{NMT}, \code{not more than}, \code{at most},
#'   \code{max}, \code{maximum}, Russian \emph{ne bolee}, \emph{ne bolshe}, \emph{ne vyshe}, Turkish
#'   \code{en fazla}, \emph{en cok} (with c-cedilla), \code{azami}; less than: \code{<}, \code{less than}, Russian
#'   \emph{menee}, \emph{menshe};
#'   \item ranges (both limits inclusive): \code{a-b} (hyphen, en or em dash), \code{a to b}, \code{a...b},
#'   \code{between a and b}, Russian \emph{ot a do b}, Turkish \emph{a ile b arasi(nda)} (dotless i), and
#'   \code{a +/- b} or with the sign \eqn{\pm} (a - b to a + b).
#' }
#' (Russian and Turkish words are written in their own alphabets; they are transliterated here.)
#' Numbers may use a decimal point or a decimal comma, and group thousands with spaces (also no-break and thin
#' spaces) or apostrophes. A comma followed by exactly three digits and nothing else (\code{"1,500"},
#' \code{"12,000"}) is refused as ambiguous: it is 1.5 in Russian and Turkish and 1500 in English. A unit after the
#' number is returned as attribute, not converted.
#'
#' A text that cannot be read is refused with a condition of class \code{lcqc_spec_parse} whose field
#' \code{reason} is \code{"empty"}, \code{"ambiguous_comma"}, \code{"no_operator"} (a bare number: is it a minimum or
#' a maximum?), \code{"unrecognised"}, \code{"reversed"} (lower limit above the upper one) or \code{"decimals"} (more
#' than 6, the most a specification keeps).
#'
#' @seealso \code{\link{lcqc_spec_format}}, \code{\link{lcqc_spec_eval}}
#' @export
#'
#' @examples
#' lcqc_spec_parse("NLT 12 000")
#' lcqc_spec_parse("0,80-1,20")
#' tryCatch(lcqc_spec_parse("1,500"), lcqc_spec_parse = function(e) e$reason)
lcqc_spec_parse <- function(text) {
  if (is.null(text) || length(text) != 1L) stop("'text' must be one string.", call. = FALSE)
  orig <- if (is.na(text)) "" else enc2utf8(as.character(text))
  s <- orig
  #spaces: no-break, figure, thin and narrow no-break spaces and tabs are spaces
  s <- gsub("[\u00a0\u2007\u2009\u202f\t]", " ", s, perl = TRUE)
  s <- tolower(trimws(gsub(" +", " ", s)))
  if (!nzchar(s)) .lcqc_spec_refuse("empty", orig)
  s <- gsub("\u2212", "-", s, fixed = TRUE)                          #minus sign
  s <- gsub("[\u2013\u2014]", "-", s, perl = TRUE)                   #en and em dash
  s <- gsub("[\u2265\u2a7e\u2267]|=>", ">=", s, perl = TRUE)
  s <- gsub("[\u2264\u2a7d\u2266]|=<", "<=", s, perl = TRUE)
  s <- gsub("\u2026", "...", s, fixed = TRUE)
  s <- gsub("+/-", "\u00b1", s, fixed = TRUE)
  #Turkish ranges: "a ile b arasi(nda)"
  s <- trimws(gsub("\\s*aras\u0131(nda)?\\s*$", "", s, perl = TRUE))
  #the unit: the text after the last digit (letters, %, /, degree, micro, squares, points, brackets)
  m <- regmatches(s, regexec("^(.*?[0-9])([^0-9]*)$", s, perl = TRUE))[[1]]
  if (!length(m)) .lcqc_spec_refuse("unrecognised", orig)
  head <- trimws(m[2])
  tail <- trimws(m[3])
  if (nzchar(tail) && !grepl("^[\\p{L}%/\u00b0\u00b5\u00b2\u00b3\u00b7.() ]*$", tail, perl = TRUE)) {
    .lcqc_spec_refuse("unrecognised", orig)
  }
  unit <- trimws(sub("^\\.+", "", tail))
  unit <- if (nzchar(unit)) unit else NA_character_
  num_re <- "[-+]?(?:[0-9][0-9.,' ]*[0-9]|[0-9]|[.,][0-9]+)"
  num <- function(tok) {
    r <- .lcqc_spec_num(tok)
    if (is.character(r)) .lcqc_spec_refuse(r, orig)
    r
  }
  out <- NULL
  #one-sided limits
  for (op in names(.lcqc_spec_ops)) {
    re <- paste0("^(?:", paste(.lcqc_spec_ops[[op]], collapse = "|"), ")\\s*(?=[-+0-9.,])(", num_re, ")$")
    mm <- regmatches(head, regexec(re, head, perl = TRUE))[[1]]
    if (length(mm)) {
      x <- num(mm[2])
      out <- list(lower = NA_real_, upper = NA_real_, lower_incl = 1L, upper_incl = 1L, decimals = x$decimals)
      if (op %in% c("ge", "gt")) out$lower <- x$value else out$upper <- x$value
      if (op == "gt") out$lower_incl <- 0L
      if (op == "lt") out$upper_incl <- 0L
      break
    }
  }
  #ranges
  if (is.null(out)) {
    ot <- "\u043e\u0442"
    do <- "\u0434\u043e"
    forms <- c(paste0("^", ot, "\\s*(", num_re, ")\\s*", do, "\\s*(", num_re, ")$"),
               paste0("^between\\s+(", num_re, ")\\s+and\\s+(", num_re, ")$"),
               paste0("^(", num_re, ")\\s*(?:-|\\.\\.\\.?|\\bto\\b|\\bile\\b|", do, ")\\s*(", num_re, ")$"))
    for (re in forms) {
      mm <- regmatches(head, regexec(re, head, perl = TRUE))[[1]]
      if (length(mm)) {
        a <- num(mm[2])
        b <- num(mm[3])
        out <- list(lower = a$value, upper = b$value, lower_incl = 1L, upper_incl = 1L,
                    decimals = max(a$decimals, b$decimals))
        break
      }
    }
  }
  if (is.null(out)) {
    mm <- regmatches(head, regexec(paste0("^(", num_re, ")\\s*\u00b1\\s*(", num_re, ")$"), head, perl = TRUE))[[1]]
    if (length(mm)) {
      a <- num(mm[2])
      b <- num(mm[3])
      d <- max(a$decimals, b$decimals)
      out <- list(lower = lcqc_round_half_up(a$value - abs(b$value), d), upper = lcqc_round_half_up(a$value + abs(b$value), d),
                  lower_incl = 1L, upper_incl = 1L, decimals = d)
    }
  }
  if (is.null(out)) {
    if (grepl(paste0("^", num_re, "$"), head, perl = TRUE)) {
      r <- .lcqc_spec_num(head)
      .lcqc_spec_refuse(if (is.character(r)) r else "no_operator", orig)
    }
    .lcqc_spec_refuse("unrecognised", orig)
  }
  if (out$decimals > 6L) .lcqc_spec_refuse("decimals", orig)
  if (!is.na(out$lower) && !is.na(out$upper) && out$lower > out$upper) .lcqc_spec_refuse("reversed", orig)
  out$decimals <- as.integer(out$decimals)
  attr(out, "unit") <- unit
  out
}

#A number as printed in a language (spec 5.10, critique F14, R19): rounded half away from zero to 'decimals'
#(lcqc_round_half_up()), a decimal point in English and a decimal comma in Russian and Turkish, the digits of the
#integer part grouped by three with a thin space (U+2009) in all three languages from five digits on ("12 000",
#"1500"), and a minus sign (U+2212). decimals = NA prints the number as it is (up to 15 significant digits).
#The certificate's number format (.cert_number_format() of WP4) is meant to use this.
.lcqc_format_number <- function(x, decimals, lang = "en") {
  x <- as.numeric(x)
  d <- rep_len(suppressWarnings(as.integer(decimals)), length(x))
  p <- ifelse(is.na(d), format(x, digits = 15, scientific = FALSE, trim = TRUE), .lcqc_spec_printed(x, d))
  out <- rep(NA_character_, length(x))
  ok <- !is.na(x) & !is.na(p)
  if (!any(ok)) return(out)
  p <- p[ok]
  neg <- startsWith(p, "-")
  p <- sub("^-", "", p)
  int <- sub("\\..*$", "", p)
  frac <- ifelse(grepl("\\.", p), sub("^[^.]*", "", p), "")
  long <- nchar(int) > 4L
  int[long] <- gsub("(?<=[0-9])(?=(?:[0-9]{3})+$)", "\u2009", int[long], perl = TRUE)
  if (lang %in% c("ru", "tr")) frac <- sub("^\\.", ",", frac)
  out[ok] <- paste0(ifelse(neg, "\u2212", ""), int, frac)
  out
}

#The short names of the replicate quantities after "%RSD" ("%RSD area").
.lcqc_rsd_short <- list(
  en = c(rsd_rt = "tR", rsd_area = "area", rsd_height = "height"),
  ru = c(rsd_rt = "tR", rsd_area = "\u043f\u043b\u043e\u0449\u0430\u0434\u0438",    #ploshchadi
         rsd_height = "\u0432\u044b\u0441\u043e\u0442\u044b"),                      #vysoty
  tr = c(rsd_rt = "tR", rsd_area = "alan", rsd_height = "y\u00fckseklik")           #yukseklik
)

#' @title Write a specification limit as it is shown and printed
#'
#' @description Writes the limits of specifications in the form the method editor, the review and the certificate
#' show: \eqn{\ge} 12 000, 0.90-1.30 (0,90-1,30 in Russian and Turkish; with an en dash), \eqn{\le} 180 bar,
#' \%RSD area \eqn{\le} 0.85.
#'
#' @param spec The specifications: a \code{data.frame} (rows of \code{method_spec}) or a \code{list} for one of them,
#' with \code{lower}, \code{upper}, \code{lower_incl}, \code{upper_incl}, \code{decimals}, and as far as known
#' \code{metric}, \code{scope}, \code{unit}, \code{limit_rule} and \code{rule_b}. For a replicate specification with a
#' rule, the computed limit is taken from \code{limit_upper} (the evaluation's effective limit), else computed for
#' \code{n} injections when \code{n} is given.
#' @param lang \code{"en"} (default), \code{"ru"} or \code{"tr"}; a bilingual code such as \code{"en+ru"} uses its
#' first language (5.10).
#' @param basis \code{TRUE} adds the basis of a computed \%RSD limit: \code{"(Harmonised \%RSDmax, n = 6, B = 2.0)"}
#' (the template's \code{print_rule_basis}, off by default).
#'
#' @return A \code{character} vector, one string per specification (\code{NA} for one without a limit).
#'
#' @details Limits are rounded half away from zero to \code{decimals} (\code{\link{lcqc_round_half_up}}), as the
#' results are compared with them, and written with the number format of the language (a decimal comma in Russian and
#' Turkish, thousands grouped by a thin space from five digits on, a minus sign). A range with both limits inclusive
#' is written with an en dash (0.90-1.30, spaced when a limit is negative), otherwise both limits are written with
#' their signs (> 0.90 and \eqn{\le} 1.30). The unit (the specification's \code{unit}, else the
#' metric's, see \code{\link{lcqc_spec_metrics}}) follows with its label from \code{\link{lcqc_labels}}; a replicate
#' specification starts with \code{"\%RSD"} and the quantity instead. A computed limit whose group size is not known
#' is written \eqn{\le} \%RSDmax (\code{rsdmax}) or as the limit for six injections with \code{"(n = 6)"}
#' (\code{jp_reduced}).
#'
#' @seealso \code{\link{lcqc_spec_parse}}, \code{\link{lcqc_rsd_limit}}, \code{\link{lcqc_labels}}
#' @export
#'
#' @examples
#' lcqc_spec_format(list(lower = 12000, decimals = 0, metric = "N_USP"))
#' lcqc_spec_format(list(lower = 0.9, upper = 1.3, decimals = 2, metric = "Tf"), lang = "ru")
#' lcqc_spec_format(list(metric = "rsd_area", scope = "replicate", limit_rule = "rsdmax", rule_b = 2, decimals = 2,
#'                       n = 6), basis = TRUE)
lcqc_spec_format <- function(spec, lang = "en", basis = FALSE) {
  lang <- sub("[+].*$", "", tolower(as.character(lang)[1]))
  if (is.na(lang) || !lang %in% c("en", "ru", "tr")) stop("'lang' must be \"en\", \"ru\" or \"tr\".", call. = FALSE)
  rows <- if (is.data.frame(spec)) {
    lapply(seq_len(nrow(spec)), function(i) as.list(spec[i, , drop = FALSE]))
  } else if (is.list(spec)) list(spec) else stop("'spec' must be a data.frame or a list.", call. = FALSE)
  metrics <- lcqc_spec_metrics()
  units <- lcqc_labels(lang, "unit")
  rules <- lcqc_labels(lang, "limit_rule")
  and <- c(en = "and", ru = "\u0438", tr = "ve")[[lang]]
  fmt <- function(x, d) .lcqc_format_number(x, d, lang)
  one <- function(s) {
    num <- function(k) .lcqc_num1(s[[k]])
    txt <- function(k) .lcqc_txt1(s[[k]])
    incl <- function(k) {
      v <- s[[k]]
      if (is.null(v) || !length(v) || is.na(v[1])) 1L else .lcqc_bool01(v[1], k)
    }
    metric <- txt("metric")
    scope <- txt("scope")
    if (is.na(scope) && !is.na(metric)) scope <- metrics$scope[match(metric, metrics$metric)]
    rule <- txt("limit_rule")
    if (is.na(rule)) rule <- "fixed"
    d <- num("decimals")
    if (is.na(d) && rule != "fixed") d <- 2
    lo <- num("lower")
    hi <- num("upper")
    lo_incl <- incl("lower_incl")
    hi_incl <- incl("upper_incl")
    n <- num("n")
    b <- num("rule_b")
    note <- NULL
    if (rule != "fixed") {
      l6 <- hi
      lo <- NA_real_
      hi <- num("limit_upper")
      if (is.na(hi) && !is.na(n)) {
        hi <- tryCatch(lcqc_rsd_limit(rule, n, b = b, limit6 = l6)$limit, error = function(e) NA_real_)
      }
      if (basis || is.na(hi)) {
        b_txt <- if (!is.na(b)) paste0("B = ", fmt(b, max(1L, nchar(sub("^[^.]*\\.?", "", format(b, digits = 15))))))
        n_txt <- if (!is.na(n)) paste0("n = ", n)
        if (rule == "rsdmax") {
          note <- paste(c(rules[["rsdmax"]], n_txt, b_txt), collapse = ", ")
        } else {
          note <- paste(c(rules[["jp_reduced"]], n_txt), collapse = ", ")
          if (!is.na(l6) && (is.na(n) || n != 6)) note <- paste0(note, "; n = 6: ", fmt(l6, d))
        }
        if (!basis) note <- NULL
      }
      if (is.na(hi) && rule == "jp_reduced" && !is.na(l6)) {
        hi <- l6
        note <- if (basis) note else "n = 6"
      }
    }
    L <- fmt(lo, d)
    H <- fmt(hi, d)
    core <- if (!is.na(lo) && !is.na(hi)) {
      if (lo_incl == 1L && hi_incl == 1L) {
        paste0(L, if (lo < 0 || hi < 0) " \u2013 " else "\u2013", H)
      } else {
        paste(if (lo_incl == 1L) "\u2265" else ">", L, and, if (hi_incl == 1L) "\u2264" else "<", H)
      }
    } else if (!is.na(lo)) {
      paste(if (lo_incl == 1L) "\u2265" else ">", L)
    } else if (!is.na(hi)) {
      paste(if (hi_incl == 1L) "\u2264" else "<", H)
    } else if (rule == "rsdmax") {
      "\u2264 %RSDmax"
    } else return(NA_character_)
    if (identical(scope, "replicate") || (!is.na(metric) && metric %in% names(.lcqc_rsd_short$en))) {
      q <- .lcqc_rsd_short[[lang]][metric]
      core <- paste0("%RSD ", if (!is.na(q)) paste0(q, " "), core)
    } else {
      u <- txt("unit")
      if (is.na(u) && !is.na(metric)) u <- metrics$unit[match(metric, metrics$metric)]
      if (!is.na(u) && nzchar(u)) core <- paste(core, if (u %in% names(units)) units[[u]] else u)
    }
    if (!is.null(note)) core <- paste0(core, " (", note, ")")
    core
  }
  vapply(rows, one, character(1), USE.NAMES = FALSE)
}
