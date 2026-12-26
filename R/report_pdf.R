#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Pure-R engine of the column performance report (see 'lcqc_render'): the report is drawn with 'grid' on a cairo PDF
#device, so neither Quarto nor LaTeX is needed. A small flow layout stacks blocks (headings, 'label: value' columns,
#plots, tables) on A4 pages, continues long tables on the following pages and draws the header and footer on each page.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Texts of the report in the three languages of the templates (ASCII-only source: non-ASCII letters are escaped).
# 'vv' follows the mobile phase (v/v); 'per_m', 'u_mm', 'u_s' and 'u_bar' are the units of the plates per metre and of
#the column-specific metrics; 'val' and 'lim' head the value and the limit column of a metric in the results table, and
# 'lim_tag' marks the line of the limits under a peak name.
.rpt_labels <- function(lang = "en") {
  L <- list(
    en = c(title1 = "LC Column", title2 = "Performance Report", oper = "Operator:",
           shipped = "This column is shipped in:", docnum = "Document Number:", prod = "Product Information",
           method = "Analytical Method", sn = "Serial Number:", pn = "Part Number:", desc = "Description:",
           bn = "Batch Number:", mp = "Mobile Phase:", bp = "Back Pressure:", flow = "Flow Rate:",
           temp = "Temperature:", inj = "Injection Volume:", detect = "Detection:", instr = "Instrument:",
           tmix = "Test Mix:", obs = "Observed Values", colmets = "Column-Specific Metrics",
           tpa = "Total Peak Analysis (TPA)", page = "Page %d of %d", cont = "continued", peak = "Peak",
           gen = "Generated with LCQC %s", tan = "tangent", vv = "v/v", per_m = "m", u_mm = "mm", u_s = "s", u_bar = "bar",
           val = "Value", lim = "Limit", lim_tag = "limit"),
    ru = c(
           title1 = "\u041f\u0440\u043e\u0442\u043e\u043a\u043e\u043b \u0438\u0441\u043f\u044b\u0442\u0430\u043d\u0438\u044f",       #Protokol ispytaniya
           title2 = "\u0416\u0425-\u043a\u043e\u043b\u043e\u043d\u043a\u0438",
           oper = "\u041e\u043f\u0435\u0440\u0430\u0442\u043e\u0440:",
           shipped = "\u0420\u0430\u0441\u0442\u0432\u043e\u0440\u0438\u0442\u0435\u043b\u044c \u043f\u0440\u0438 \u043f\u043e\u0441\u0442\u0430\u0432\u043a\u0435:",   #Rastvoritel' pri postavke
           docnum = "\u041d\u043e\u043c\u0435\u0440 \u0434\u043e\u043a\u0443\u043c\u0435\u043d\u0442\u0430:",
           prod = "\u0418\u043d\u0444\u043e\u0440\u043c\u0430\u0446\u0438\u044f \u043e \u043f\u0440\u043e\u0434\u0443\u043a\u0442\u0435",
           method = "\u0410\u043d\u0430\u043b\u0438\u0442\u0438\u0447\u0435\u0441\u043a\u0438\u0439 \u043c\u0435\u0442\u043e\u0434",
           sn = "\u0421\u0435\u0440\u0438\u0439\u043d\u044b\u0439 \u043d\u043e\u043c\u0435\u0440:",
           pn = "\u0410\u0440\u0442\u0438\u043a\u0443\u043b:",                                                                  #Artikul
           desc = "\u041e\u043f\u0438\u0441\u0430\u043d\u0438\u0435:",
           bn = "\u041d\u043e\u043c\u0435\u0440 \u043f\u0430\u0440\u0442\u0438\u0438:",
           mp = "\u041f\u043e\u0434\u0432\u0438\u0436\u043d\u0430\u044f \u0444\u0430\u0437\u0430:",
           bp = "\u0414\u0430\u0432\u043b\u0435\u043d\u0438\u0435:",                                                         #Davlenie
           flow = "\u0421\u043a\u043e\u0440\u043e\u0441\u0442\u044c \u043f\u043e\u0442\u043e\u043a\u0430:",
           temp = "\u0422\u0435\u043c\u043f\u0435\u0440\u0430\u0442\u0443\u0440\u0430:",
           inj = "\u041e\u0431\u044a\u0451\u043c \u043f\u0440\u043e\u0431\u044b:",
           detect = "\u0414\u0435\u0442\u0435\u043a\u0442\u0438\u0440\u043e\u0432\u0430\u043d\u0438\u0435:",                #Detektirovanie
           instr = "\u041f\u0440\u0438\u0431\u043e\u0440:",                                                                  #Pribor
           tmix = "\u0422\u0435\u0441\u0442\u043e\u0432\u0430\u044f \u0441\u043c\u0435\u0441\u044c:",
           obs = "\u0420\u0435\u0437\u0443\u043b\u044c\u0442\u0430\u0442\u044b \u0438\u0441\u043f\u044b\u0442\u0430\u043d\u0438\u044f",   #Rezul'taty ispytaniya
           colmets = "\u0425\u0430\u0440\u0430\u043a\u0442\u0435\u0440\u0438\u0441\u0442\u0438\u043a\u0438 \u043a\u043e\u043b\u043e\u043d\u043a\u0438",   #Kharakteristiki kolonki
           tpa = "\u041f\u043e\u043b\u043d\u044b\u0439 \u0430\u043d\u0430\u043b\u0438\u0437 \u043f\u0438\u043a\u043e\u0432 (TPA)",
           page = "\u0421\u0442\u0440\u0430\u043d\u0438\u0446\u0430 %d \u0438\u0437 %d",
           cont = "\u043f\u0440\u043e\u0434\u043e\u043b\u0436\u0435\u043d\u0438\u0435", peak = "\u041f\u0438\u043a",
           gen = "\u0421\u043e\u0437\u0434\u0430\u043d\u043e \u0432 LCQC %s",
           tan = "\u043a\u0430\u0441\u0430\u0442.",
           vv = "\u043e\u0431./\u043e\u0431.", per_m = "\u043c", u_mm = "\u043c\u043c", u_s = "\u0441", u_bar = "\u0431\u0430\u0440",
           val = "\u0420\u0435\u0437\u0443\u043b\u044c\u0442\u0430\u0442",                                                #Rezul'tat
           lim = "\u041d\u043e\u0440\u043c\u0430", lim_tag = "\u043d\u043e\u0440\u043c\u0430"),                        #Norma (the limit of a QC specification)
    tr = c(title1 = "LC Kolonu", title2 = "Performans Raporu", oper = "Operat\u00f6r:",
           shipped = "Bu kolon \u015fu ortamda g\u00f6nderilmektedir:", docnum = "Belge Numaras\u0131:",
           prod = "\u00dcr\u00fcn Bilgileri", method = "Analitik Y\u00f6ntem", sn = "Seri Numaras\u0131:",
           pn = "\u00dcr\u00fcn Kodu:", desc = "A\u00e7\u0131klama:", bn = "Lot Numaras\u0131:",
           mp = "Mobil Faz:", bp = "Bas\u0131n\u00e7:", flow = "Ak\u0131\u015f H\u0131z\u0131:",
           temp = "S\u0131cakl\u0131k:", inj = "Enjeksiyon Hacmi:", detect = "Dedeksiyon:", instr = "Cihaz:",
           tmix = "Test Kar\u0131\u015f\u0131m\u0131:", obs = "G\u00f6zlemlenen De\u011ferler",
           colmets = "Kolon Parametreleri", tpa = "Toplam Pik Analizi (TPA)", page = "Sayfa %d / %d",
           cont = "devam", peak = "Pik", gen = "LCQC %s ile olu\u015fturulmu\u015ftur", tan = "te\u011fet",
           vv = "h/h", per_m = "m", u_mm = "mm", u_s = "s", u_bar = "bar", val = "De\u011fer", lim = "S\u0131n\u0131r",
           lim_tag = "s\u0131n\u0131r"))
  if(!lang %in% names(L)) lang <- "en"
  L[[lang]]
}

#Page geometry in inches (A4 portrait, the margins of the report template). Heights are measured from the page bottom.
.rpt_geom <- function() {
  pw <- 8.27; ph <- 11.69; mx <- 12/25.4
  list(pw = pw, ph = ph, x = mx, w = pw - 2*mx, top = ph - 30/25.4, bot = 30/25.4,
       head_rule = ph - 0.93, foot_rule = 1.09, gap = 0.10)
}

#The most metric columns of the results table (besides the peak column), from the page geometry at the default font
#size of 10 pt: the text width is 7.33 in, and the metric columns share it equally. The widest metric column needs about
#0.81 in (the header 'N (tangent)' in English, 'N/m (USP)' in Russian and Turkish, a bold six-digit value with its
#thousands separator, its limit, e.g. '>= 100,000', in the smaller font, and the cell padding). Seven columns take 5.67 in
#and leave 1.65 in for the peak names ('2: Acetophenone' needs 1.17 in); eight would leave 0.84 in, so that most names
#would wrap. Checked in the tests (test-report.R).
.rpt_max_mets <- 7L

#Text helpers --------------------------------------------------------------------------------------------------
.rpt_gp <- function(size = 10, face = "plain", family = "sans", col = "black") {
  grid::gpar(fontsize = size, fontface = face, fontfamily = family, col = col, lineheight = 1)
}

#Colours of a value outside its specification (dark red, bold) and of the specification limits (a muted blue, apart from
#the black values, the dark red of a failed value and the grey of other secondary text, and readable in print)
.rpt_fail_col <- "#8B0000"
.rpt_lim_col <- "#4A6A8A"
#Font size of the limit printed under a value (and of the 'Value'/'Limit' column labels)
.rpt_sub_size <- function(size) max(6, round(size*0.8*2)/2)

#Width of a label (character or plotmath expression) in inches on the open device
.rpt_tw <- function(lab, gp) {
  if(is.character(lab) && (is.na(lab) || !nzchar(lab))) return(0)
  grid::convertWidth(grid::grobWidth(grid::textGrob(lab, gp = gp)), "in", valueOnly = TRUE)
}

#A text value that was not given (NULL, NA or only spaces)
.rpt_blank <- function(x) is.null(x) || length(x) != 1 || is.na(x) || !nzchar(trimws(as.character(x)))

#Numbers -------------------------------------------------------------------------------------------------------
#Decimal mark and thousands separator of a report language: 1,234.5 (English), 1 234,5 (Russian, with a narrow no-break
#space) and 1.234,5 (Turkish)
.rpt_marks <- function(lang = "en") {
  switch(lang, ru = c(dec = ",", big = "\u202f"), tr = c(dec = ",", big = "."), c(dec = ".", big = ","))
}

#Rounds halves away from zero (2.675 -> 2.68, 1.25 -> 1.3), with a small relative tolerance for halves stored slightly
#below their decimal value; the pharmacopoeial convention for comparing a result with a limit
.rpt_round <- function(x, digits = 0) {
  m <- 10^digits
  sign(x)*floor(abs(x)*m*(1 + 1e-10) + 0.5)/m
}

#Numbers as printed in a report language with 'digits' decimals (one value, or one per number); thousands are grouped
#from four digits on when 'group' is TRUE. NA (or not finite) gives NA.
.rpt_num <- function(x, digits = 0, lang = "en", group = TRUE) {
  mk <- .rpt_marks(lang)
  x <- suppressWarnings(as.numeric(x)); d <- rep_len(as.integer(digits), length(x))
  out <- rep(NA_character_, length(x))
  for(i in which(is.finite(x))) {
    v <- .rpt_round(x[i], d[i]); if(v == 0) v <- 0
    out[i] <- formatC(v, format = "f", digits = d[i], big.mark = if(group) mk[["big"]] else "", decimal.mark = mk[["dec"]])
  }
  out
}

#Reads a number typed in a specification or a concentration, in the number format of the report language 'lang':
# '10000', '10 000' (thousands), '0.8' (decimals), '1.234,5' or '1,234.5' (the mark that comes last is the decimal mark).
#One comma is a decimal comma in Russian and Turkish ('0,950' is 0.95); in English a comma followed by exactly three
#digits is a thousands separator ('10,000'), except after a lone 0 ('0,800' is 0.8). One dot is a decimal point, except
#in Turkish when exactly three digits follow it ('10.000' is 10000, '0.125' is 0.125). With 'int' TRUE (a metric
#printed as a whole number, such as a plate number) one comma or dot followed by exactly three digits is a thousands
#separator in every language ('10.000' or '10,000' plates). Two or more of the same mark are thousands separators.
#Returns list(value =, digits = number of decimals as typed), or NULL when the text is not a number.
.rpt_read_num <- function(tok, lang = "en", int = FALSE) {
  tok <- gsub("[ \u00a0\u2009\u202f]", "", trimws(as.character(tok)))
  if(length(tok) != 1 || is.na(tok) || !grepl("^[0-9][0-9.,]*$", tok) || grepl("[.,]$", tok)) return(NULL)
  ndot <- lengths(regmatches(tok, gregexpr(".", tok, fixed = TRUE))); ncom <- lengths(regmatches(tok, gregexpr(",", tok, fixed = TRUE)))
  thou <- function(t, s) grepl(paste0("^[1-9][0-9]{0,2}(\\", s, "[0-9]{3})+$"), t)
  if(ndot && ncom) {
    #(the mark that comes last is the decimal mark)
    last_dot <- max(gregexpr(".", tok, fixed = TRUE)[[1]]); last_com <- max(gregexpr(",", tok, fixed = TRUE)[[1]])
    dec <- if(last_dot > last_com) "." else ","; big <- if(dec == ".") "," else "."
    int_part <- sub(paste0("\\", dec, ".*$"), "", tok)
    if(!thou(int_part, big) || grepl(dec, sub(paste0("^[^\\", dec, "]*\\", dec), "", tok), fixed = TRUE)) return(NULL)
    tok <- paste0(gsub(big, "", int_part, fixed = TRUE), ".", sub(paste0("^.*\\", dec), "", tok))
  } else if(ncom) {
    if(ncom > 1 || ((lang == "en" || int) && thou(tok, ","))) {
      if(!thou(tok, ",")) return(NULL)
      tok <- gsub(",", "", tok, fixed = TRUE)
    } else tok <- sub(",", ".", tok, fixed = TRUE)
  } else if(ndot) {
    if(ndot > 1 || ((lang == "tr" || int) && thou(tok, "."))) {
      if(!thou(tok, ".")) return(NULL)
      tok <- gsub(".", "", tok, fixed = TRUE)
    }
  }
  v <- suppressWarnings(as.numeric(tok))
  if(is.na(v)) return(NULL)
  list(value = v, digits = if(grepl(".", tok, fixed = TRUE)) nchar(sub("^[^.]*\\.", "", tok)) else 0L)
}

#Reads a specification limit: '>5000', '>= 5000', 'NLT 5000' (and '<', '<=', 'NMT'), or a range '0.8-1.2' (also with an
#en dash or 'to'). Returns list(type = "gt"/"ge"/"lt"/"le"/"range"/"text", lo =, hi =, digits = decimals of the limit as
#typed, text = the limit as printed in 'lang': the sign and a space before the number, a range with an en dash, the
#numbers in the number format of the language). A limit that cannot be read is printed as typed (type "text"). The
#numbers are read in the number format of 'lang', and with 'int' TRUE as those of a whole-number metric (.rpt_read_num).
.rpt_spec <- function(s, lang = "en", int = FALSE) {
  s <- trimws(as.character(s))
  out <- list(type = "text", lo = NA_real_, hi = NA_real_, digits = 0L, text = s)
  if(is.na(s) || !nzchar(s) || s %in% c("-", "\u2013", "\u2014")) return(list(type = "none", lo = NA_real_, hi = NA_real_, digits = 0L, text = ""))
  t <- gsub(">=|=>", "\u2265", gsub("<=|=<", "\u2264", s))
  t <- sub("^(NLT|nlt)\\s*", "\u2265", sub("^(NMT|nmt)\\s*", "\u2264", t))
  num <- "([0-9][0-9 .,\u00a0\u2009\u202f]*)"
  m <- regmatches(t, regexec(paste0("^(\u2265|\u2264|>|<)\\s*", num, "$"), t))[[1]]
  if(length(m) == 3) {
    v <- .rpt_read_num(m[3], lang, int); if(is.null(v)) return(out)
    type <- c("\u2265" = "ge", "\u2264" = "le", ">" = "gt", "<" = "lt")[[m[2]]]
    return(list(type = type, lo = if(type %in% c("ge", "gt")) v$value else NA_real_, hi = if(type %in% c("le", "lt")) v$value else NA_real_,
                digits = v$digits, text = paste0(m[2], " ", .rpt_num(v$value, v$digits, lang))))
  }
  m <- regmatches(t, regexec(paste0("^", num, "\\s*(-|\u2013|\u2014|to|\\.\\.)\\s*", num, "$"), t))[[1]]
  if(length(m) == 4) {
    a <- .rpt_read_num(m[2], lang, int); b <- .rpt_read_num(m[4], lang, int)
    if(is.null(a) || is.null(b) || a$value > b$value) return(out)
    return(list(type = "range", lo = a$value, hi = b$value, digits = max(a$digits, b$digits),
                text = paste0(.rpt_num(a$value, a$digits, lang), "\u2013", .rpt_num(b$value, b$digits, lang))))
  }
  v <- .rpt_read_num(t, lang, int)
  if(!is.null(v)) out$text <- .rpt_num(v$value, v$digits, lang)
  out
}

#The plate number from statistical moments and the plate numbers corrected for the instrument (LCQC 1.5.0), chosen by
#name in lcqc_render()
.rpt_new_plate_mets <- c("MOM", paste0("NC_", c("USP", "TAN", "EP", "AH", "S5", "EMG", "MOM")))

#Metrics of the results table printed as whole numbers (the plate numbers and plates per metre)
.rpt_int_mets <- c("USP", "TAN", "EP", "AH", "S5", "EMG", "NM", .rpt_new_plate_mets)

#Splits the limits typed for one metric 'm' (one text, 'x') into one limit per peak for 'n' peaks, reading the numbers
#in the number format of the report language 'lang' (.rpt_read_num). With semicolons, only they separate the limits.
#Otherwise a comma that is not between two digits separates them ('>5000, >8000', '>5000,>8000'), and a comma between
#digits is part of a number ('>10,000', '<=1,5', '0,8-1,2'), unless the text then gives one limit and splitting also
#at the commas between digits that are not followed by exactly three digits (as before LCQC 1.3.0) gives several limits
#that can all be read and are of one kind (all '>'/'<' limits, all ranges or all numbers: '5000,6000', '2-10,3-12').
#An empty slot is a peak without a limit (',>3000,>5000'); one empty slot at the end is dropped.
#Returns list(limits = n limits, the same one for every peak when only one was given, or NULL when there are none or
#their number is neither 1 nor n; count = the number of limits found).
.rpt_split_spec <- function(x, n, lang = "en", m = "") {
  x <- if(is.null(x) || length(x) != 1 || is.na(x)) "" else as.character(x)
  if(!nzchar(trimws(x))) return(list(limits = NULL, count = 0L))
  int <- m %in% .rpt_int_mets
  slots <- function(pat, fixed = FALSE) {
    v <- trimws(strsplit(x, pat, fixed = fixed, perl = !fixed)[[1]])
    if(length(v) > 1 && !nzchar(v[length(v)])) v <- v[-length(v)]
    v
  }
  kind <- function(p) {
    sp <- .rpt_spec(p, lang, int)
    if(sp$type %in% c("gt", "ge", "lt", "le")) "limit" else if(sp$type == "range") "range" else if(!is.null(.rpt_read_num(p, lang, int))) "number" else NA_character_
  }
  if(grepl(";", x, fixed = TRUE)) {
    v <- slots(";", fixed = TRUE); n_v <- length(v)
  } else {
    a <- slots("(?<![0-9]),|,(?![0-9])")
    b <- slots("(?<![0-9]),|,(?![0-9]{3}(?![0-9]))")
    kb <- vapply(b[nzchar(b)], kind, character(1))
    b_ok <- length(a) == 1 && length(b) > 1 && length(kb) > 0 && !anyNA(kb) && length(unique(kb)) == 1
    v <- if(length(a) == n || !b_ok) a else b; n_v <- length(v)
  }
  if(all(!nzchar(v))) return(list(limits = NULL, count = 0L))
  limits <- if(n_v == n) v else if(n_v == 1) rep(v, n) else NULL
  list(limits = limits, count = n_v)
}

#TRUE when a value is outside its specification (read by .rpt_spec): the value is rounded half away from zero to the
#decimals it is printed with ('digits'), or to those of the limit when it has more (the value is then printed with them),
#and then compared with it: a value is judged as it is printed, so a value printed equal to an inclusive limit passes
#and '1.60' is below '< 2'. NA when there is nothing to compare.
.rpt_spec_fail <- function(x, sp, digits = 0L) {
  if(is.null(sp) || !sp$type %in% c("gt", "ge", "lt", "le", "range") || !is.finite(x)) return(NA)
  v <- .rpt_round(x, max(sp$digits, digits))
  switch(sp$type, gt = !(v > sp$lo), ge = !(v >= sp$lo), lt = !(v < sp$hi), le = !(v <= sp$hi), range = !(v >= sp$lo && v <= sp$hi))
}

#Labels of the tick marks of a plot axis in the number format of a language (all with the same number of decimals)
.rpt_axis_labels <- function(lang) {
  mk <- .rpt_marks(lang)
  function(x) {
    out <- format(x, trim = TRUE, scientific = FALSE, big.mark = mk[["big"]], decimal.mark = mk[["dec"]], justify = "left")
    out[is.na(x)] <- NA
    out
  }
}

#A plot with the numbers of its continuous axes in the number format of a Russian or Turkish report (decimal comma,
#thousands separator); the breaks and other settings of the axes are kept. Other plots are returned unchanged.
.rpt_local_axes <- function(p, lang) {
  if(!lang %in% c("ru", "tr")) return(p)
  f <- .rpt_axis_labels(lang)
  for(ax in c("x", "y")) {
    sc <- tryCatch(p$scales$get_scales(ax), error = function(e) NULL)
    p <- tryCatch({
      if(is.null(sc)) {
        p + if(ax == "x") ggplot2::scale_x_continuous(labels = f) else ggplot2::scale_y_continuous(labels = f)
      } else if(inherits(sc, "ScaleContinuous") && inherits(sc$labels, "waiver")) {
        sc2 <- sc$clone(); sc2$labels <- f
        suppressMessages(p + sc2)
      } else p
    }, error = function(e) p)
  }
  p
}

#Text layout ---------------------------------------------------------------------------------------------------
#Splits a word that is wider than 'width' into pieces that fit, preferably after a hyphen, comma, bracket etc.
.rpt_break_word <- function(word, width, gp) {
  out <- character(); rest <- word
  while(nzchar(rest) && .rpt_tw(rest, gp) > width) {
    ch <- strsplit(rest, "")[[1]]
    cw <- cumsum(vapply(ch, .rpt_tw, numeric(1), gp = gp, USE.NAMES = FALSE))
    n <- max(1, sum(cw <= width))
    if(n >= length(ch)) break
    brk <- which(ch[seq_len(n)] %in% c("-", ",", "/", ")", "]", ";", "_", ".", ":"))
    brk <- brk[brk >= n/3]
    if(length(brk)) n <- max(brk)
    out <- c(out, paste(ch[seq_len(n)], collapse = "")); rest <- paste(ch[-seq_len(n)], collapse = "")
  }
  c(out, rest)
}

#Word wrap of a text to a width in inches; line breaks in the text are kept, and a word that is wider than the
#width on its own (a long chemical name or serial number) is split over lines. Returns the lines
.rpt_wrap <- function(txt, width, gp) {
  txt <- as.character(txt)
  if(length(txt) != 1 || is.na(txt)) txt <- ""
  sp <- .rpt_tw("a a", gp) - .rpt_tw("aa", gp)
  out <- character()
  paras <- strsplit(txt, "\n", fixed = TRUE)[[1]]
  if(!length(paras)) paras <- ""
  for(para in paras) {
    words <- strsplit(para, " +")[[1]]
    words <- words[nzchar(words)]
    if(!length(words)) { out <- c(out, ""); next }
    ww <- vapply(words, .rpt_tw, numeric(1), gp = gp, USE.NAMES = FALSE)
    line <- ""; lw <- 0
    for(k in seq_along(words)) {
      if(ww[k] > width) {
        pcs <- .rpt_break_word(words[k], width, gp)
        if(nzchar(line)) out <- c(out, line)
        out <- c(out, utils::head(pcs, -1)); line <- pcs[length(pcs)]; lw <- .rpt_tw(line, gp)
      } else if(!nzchar(line)) {
        line <- words[k]; lw <- ww[k]
      } else if(lw + sp + ww[k] <= width) {
        line <- paste(line, words[k]); lw <- lw + sp + ww[k]
      } else {
        out <- c(out, line); line <- words[k]; lw <- ww[k]
      }
    }
    out <- c(out, line)
  }
  out
}

#A line of the page header or footer that must stay within 'maxw' inches: drawn at its size when it fits, else in a
#smaller font (down to 'min_size'), else on two lines of that size in the height of one line (the second line ends
#with an ellipsis when even two lines are not enough). 'y' is the baseline of the (lower) line.
.rpt_text_fit <- function(txt, x, y, maxw, just = c("left", "bottom"), size = 10, family = "sans", min_size = 6) {
  if(.rpt_blank(txt)) return(invisible())
  txt <- gsub("[[:space:]]+", " ", trimws(as.character(txt)))
  gp <- .rpt_gp(size, family = family); w <- .rpt_tw(txt, gp)
  if(w <= maxw) return(.rpt_text(txt, x, y, gp, just = just))
  s <- max(min_size, floor(size*maxw/w*2)/2)
  gp <- .rpt_gp(s, family = family)
  while(s > min_size && .rpt_tw(txt, gp) > maxw) { s <- s - 0.5; gp <- .rpt_gp(s, family = family) }
  if(.rpt_tw(txt, gp) <= maxw) return(.rpt_text(txt, x, y, gp, just = just))
  lines <- .rpt_wrap(txt, maxw, gp)
  if(length(lines) > 2) {
    l2 <- paste(lines[-1], collapse = " ")
    while(nchar(l2) > 1 && .rpt_tw(paste0(l2, "\u2026"), gp) > maxw) l2 <- substr(l2, 1, nchar(l2) - 1)
    lines <- c(lines[1], paste0(trimws(l2), "\u2026"))
  }
  for(k in seq_along(lines)) .rpt_text(lines[k], x, y + (length(lines) - k)*s/72*1.05, gp, just = just)
  invisible()
}

#A viewport given in inches (x from the left, 'top' from the page bottom)
.rpt_vp <- function(x, top, w, h) {
  grid::viewport(x = grid::unit(x, "in"), y = grid::unit(top - h, "in"), width = grid::unit(w, "in"),
                 height = grid::unit(h, "in"), just = c("left", "bottom"))
}

.rpt_text <- function(lab, x, y, gp, just = c("left", "bottom")) {
  grid::grid.text(lab, x = grid::unit(x, "in"), y = grid::unit(y, "in"), just = just, gp = gp)
}

.rpt_line <- function(x0, x1, y, lwd = 1, col = "black") {
  grid::grid.lines(x = grid::unit(c(x0, x1), "in"), y = grid::unit(c(y, y), "in"), gp = grid::gpar(lwd = lwd, col = col, lineend = "butt"))
}

#Blocks --------------------------------------------------------------------------------------------------------
#Every block is a list with its height 'h' (inches) and a function draw(x, top, w) that draws it with its top edge at 'top'.

.rpt_spacer <- function(h = 0.1) list(type = "spacer", h = h, draw = function(x, top, w) invisible())

#(first_only: a break only on the first page; on a later page, e.g. one that continues the results, the next block
#follows on the same page)
.rpt_pagebreak <- function(first_only = FALSE) list(type = "pagebreak", h = 0, first_only = first_only, draw = function(x, top, w) invisible())

#Section heading (kept together with the block that follows it)
.rpt_heading <- function(txt, size = 11.5) {
  list(type = "heading", h = size/72*1.7, keep_next = TRUE,
       draw = function(x, top, w) .rpt_text(txt, x, top - size/72*1.25, .rpt_gp(size, "bold")))
}

#A full-width rule
.rpt_rule <- function(lwd = 1.3, h = 0.12) {
  list(type = "rule", h = h, draw = function(x, top, w) .rpt_line(x, x + w, top - h/2, lwd = lwd))
}

#One column of 'label: value' rows under a heading. 'tails' is an optional list (named by row number) of text pieces
#list(c(text, fontface), ...) that follow the value of that row (used for the italic 'v/v').
.rpt_kv_col <- function(heading, labs, vals, w, size = 10, tails = list()) {
  gp <- .rpt_gp(size); lh <- size/72*1.22; rgap <- size/72*0.42
  hh <- 11.5/72*1.7 + 0.16
  labw <- max(vapply(labs, .rpt_tw, numeric(1), gp = gp)) + 0.22
  valw <- max(w - labw, 1)
  rows <- lapply(seq_along(labs), function(i) {
    #(a value that was not given is shown as a dash, without its tail)
    blank <- .rpt_blank(vals[i])
    lines <- if(blank) "\u2013" else .rpt_wrap(vals[i], valw, gp)
    tl <- if(blank) NULL else tails[[as.character(i)]]
    tail_newline <- FALSE
    if(!is.null(tl)) {
      tlw <- sum(vapply(tl, function(p) .rpt_tw(p[1], .rpt_gp(size, p[2])), numeric(1)))
      if(.rpt_tw(lines[length(lines)], gp) + tlw > valw) tail_newline <- TRUE
    }
    list(lines = lines, tail = tl, tail_newline = tail_newline, n = length(lines) + tail_newline)
  })
  h <- hh + sum(vapply(rows, function(r) r$n*lh + rgap, numeric(1)))
  draw <- function(x, top) {
    .rpt_text(heading, x, top - 11.5/72*1.25, .rpt_gp(11.5, "bold"))
    y <- top - hh
    for(i in seq_along(rows)) {
      r <- rows[[i]]
      .rpt_text(labs[i], x, y - lh*0.82, gp)
      for(k in seq_along(r$lines)) .rpt_text(r$lines[k], x + labw, y - lh*(k - 1) - lh*0.82, gp)
      if(!is.null(r$tail)) {
        kx <- if(r$tail_newline) 0 else .rpt_tw(r$lines[length(r$lines)], gp)
        ky <- y - lh*(length(r$lines) - 1 + r$tail_newline) - lh*0.82
        for(p in r$tail) {
          gpp <- .rpt_gp(size, p[2]); .rpt_text(p[1], x + labw + kx, ky, gpp); kx <- kx + .rpt_tw(p[1], gpp)
        }
      }
      y <- y - r$n*lh - rgap
    }
  }
  list(h = h, draw = draw)
}

#Two 'label: value' columns side by side (product information and analytical method)
.rpt_kv_pair <- function(left, right, w) {
  list(type = "kv", h = max(left$h, right$h),
       draw = function(x, top, w) { left$draw(x, top); right$draw(x + w/2, top) })
}

#A paragraph with a bold lead-in label, wrapped to the full width (the test mix of a report with many peaks).
#It is paginated line by line like the rows of a table, so a very long paragraph continues on the next page.
.rpt_paragraph <- function(label, txt, w, size = 10) {
  gp <- .rpt_gp(size); lh <- size/72*1.25
  labw <- .rpt_tw(label, .rpt_gp(size, "bold")) + 0.1
  lines <- .rpt_wrap(txt, w - labw, gp)
  list(type = "table", split = TRUE, n = length(lines), row_h = rep(lh, length(lines)), head_h = 0,
       h = length(lines)*lh + 0.05,
       draw_rows = function(i, j, x, top, w, first = TRUE) {
         if(first) .rpt_text(label, x, top - lh*0.82, .rpt_gp(size, "bold"))
         for(k in i:j) .rpt_text(lines[k], x + labw, top - lh*(k - i) - lh*0.82, gp)
       })
}

#A short note of one or more lines, wrapped to the full width and kept with the block before it (used by the trace
#report of the database, R/db_trace.R, for a section without rows)
.rpt_note <- function(txt, w, size = 9) {
  gp <- .rpt_gp(size); lh <- size/72*1.25
  lines <- unlist(lapply(txt, .rpt_wrap, width = w, gp = gp))
  list(type = "note", h = length(lines)*lh + 0.02, keep_prev = TRUE,
       draw = function(x, top, w) for(k in seq_along(lines)) .rpt_text(lines[k], x, top - lh*(k - 1) - lh*0.82, gp))
}

#Height (inches) that a ggplot grob needs at a given width when its panel has the aspect ratio 'asp'
.rpt_plot_height <- function(g, width, asp) {
  fixed <- function(u) {
    ut <- grid::unitType(u)
    sum(vapply(which(ut != "null"), function(i) grid::convertUnit(u[i], "in", valueOnly = TRUE), numeric(1)))
  }
  pw <- max(width - fixed(g$widths), 0.5)
  fixed(g$heights) + pw*asp
}

#A plot (ggplot object) drawn at the full width; 'asp' is the aspect ratio of its panel. A plot that would be
#taller than a page is drawn narrower (centred) so that it fits.
.rpt_plot <- function(plot, w, asp) {
  g <- ggplot2::ggplotGrob(plot)
  G <- .rpt_geom(); avail <- G$top - G$bot
  pw <- w; h <- .rpt_plot_height(g, pw, asp)
  while(h > avail && pw > 1) { pw <- pw*0.95; h <- .rpt_plot_height(g, pw, asp) }
  list(type = "plot", h = h, draw = function(x, top, w) {
    grid::pushViewport(.rpt_vp(x + (w - pw)/2, top, pw, h)); grid::grid.draw(g); grid::popViewport()
  })
}

#Width (inches) from the left edge of the panel of a plot to the right edge of the plot, when the plot is 'width' wide:
#the room of its title and subtitle
.rpt_title_room <- function(plot, width) {
  g <- ggplot2::ggplotGrob(plot)
  pl <- min(g$layout$l[grepl("^panel", g$layout$name)])
  ut <- grid::unitType(g$widths)
  width - sum(vapply(which(ut != "null" & seq_along(ut) < pl), function(i) grid::convertUnit(g$widths[i], "in", valueOnly = TRUE), numeric(1)))
}

#The title of a plot (e.g. a long peak name) wrapped into lines that fit between the left edge of the panel and the right
#edge of the plot. 'size' is the font size of the plot's subtitle in points (the title is 1.2 times larger). The plot is
#returned unchanged when the title fits.
.rpt_fit_title <- function(plot, width, size = 9) {
  ti <- tryCatch(plot$labels[["title"]], error = function(e) NULL)
  if(!(is.character(ti) && length(ti) == 1 && !is.na(ti))) return(plot)
  avail <- .rpt_title_room(plot, width); gpt <- .rpt_gp(size*1.2)
  if(.rpt_tw(ti, gpt) <= avail) return(plot)
  plot + ggplot2::labs(title = paste(.rpt_wrap(ti, avail, gpt), collapse = "\n"))
}

#The subtitles of the TPA plots ('parts': for each plot, its pieces 'residual sum', 'fronting', 'tailing'), laid out the
#same way in every plot so that the plots of a row stay level: on one line at 'size' points when every subtitle fits
#the room of its plot, else the residual sum on a first line and the rest on a second, at the largest size (down to
# 'min_size') at which every line fits, else one piece per line. Returns the plots with their subtitles.
.rpt_tpa_subtitles <- function(plots, parts, width, size = 9, min_size = 7) {
  if(!length(plots) || length(parts) != length(plots)) return(plots)
  avail <- min(vapply(plots, .rpt_title_room, numeric(1), width = width))
  fits <- function(lines, s) all(vapply(unlist(lines), .rpt_tw, numeric(1), gp = .rpt_gp(s)) <= avail)
  one <- lapply(parts, function(p) paste(p, collapse = "; "))
  two <- lapply(parts, function(p) c(paste0(p[1], ";"), paste(p[-1], collapse = "; ")))
  three <- lapply(parts, function(p) c(paste0(utils::head(p, -1), ";"), p[length(p)]))
  pick <- NULL
  if(fits(one, size)) pick <- list(lines = one, size = size)
  for(s in seq(size, min_size, by = -0.5)) if(is.null(pick) && fits(two, s)) pick <- list(lines = two, size = s)
  for(s in seq(size, min_size, by = -0.5)) if(is.null(pick) && fits(three, s)) pick <- list(lines = three, size = s)
  if(is.null(pick)) pick <- list(lines = lapply(three, function(l) unlist(lapply(l, .rpt_wrap, width = avail, gp = .rpt_gp(min_size)))), size = min_size)
  lapply(seq_along(plots), function(i) {
    plots[[i]] + ggplot2::labs(subtitle = paste(pick$lines[[i]], collapse = "\n")) +
      ggplot2::theme(plot.subtitle = ggplot2::element_text(size = pick$size))
  })
}

#A row of plots side by side (the TPA plots, two per row). 'cont_blocks': blocks drawn first when the row starts a new
#page (the heading marked 'continued' and the legend).
.rpt_plot_row <- function(plots, w, asp, ncol = 2, gap = 0.25, sub_size = 9, cont_blocks = NULL) {
  cw <- (w - gap*(ncol - 1))/ncol
  plots <- lapply(plots, .rpt_fit_title, width = cw, size = sub_size)
  gs <- lapply(plots, ggplot2::ggplotGrob)
  hs <- vapply(gs, .rpt_plot_height, numeric(1), width = cw, asp = asp)
  h <- max(hs)
  list(type = "plotrow", h = h + 0.12, cont_blocks = cont_blocks, draw = function(x, top, w) {
    for(i in seq_along(gs)) {
      grid::pushViewport(.rpt_vp(x + (i - 1)*(cw + gap), top, cw, hs[i])); grid::grid.draw(gs[[i]]); grid::popViewport()
    }
  })
}

#The legend of the TPA plots: line samples with their labels in one centred row (one below the other when the row
#would be wider than the page). It is kept with the block that follows it.
.rpt_legend <- function(labs, cols, ltys = rep("solid", length(labs)), w, size = 10) {
  gp <- .rpt_gp(size); lh <- size/72*1.7
  tws <- vapply(labs, .rpt_tw, numeric(1), gp = gp)
  ew <- 0.4 + 0.12 + tws                       #width of one entry: line sample, gap, label
  horiz <- sum(ew) + 0.4*(length(labs) - 1) <= w
  sample_line <- function(x0, y, i) grid::grid.lines(x = grid::unit(c(x0, x0 + 0.4), "in"), y = grid::unit(c(y, y), "in"),
                                                     gp = grid::gpar(col = cols[i], lwd = 2, lty = ltys[i]))
  list(type = "legend", h = if(horiz) lh + 0.08 else length(labs)*lh + 0.08, keep_next = TRUE,
       draw = function(x, top, w) {
         if(horiz) {
           x0 <- x + (w - (sum(ew) + 0.4*(length(labs) - 1)))/2; y <- top - 0.04 - lh/2
           for(i in seq_along(labs)) {
             sample_line(x0, y, i); .rpt_text(labs[i], x0 + 0.52, y, gp, just = c("left", "centre"))
             x0 <- x0 + ew[i] + 0.4
           }
         } else {
           x0 <- x + (w - max(ew))/2
           for(i in seq_along(labs)) {
             y <- top - 0.04 - lh*(i - 0.5)
             sample_line(x0, y, i); .rpt_text(labs[i], x0 + 0.52, y, gp, just = c("left", "centre"))
           }
         }
       })
}

#A table that can continue on the following pages (its heading and column header are repeated).
#body: character matrix; head: list of column labels (character or plotmath expression, or a list of these for a label
#of several lines); widths: column widths (inches);
#groups: optional list of list(label =, col =) headings drawn above the table at the left edge of column 'col';
#rules: draw the top, header and bottom rules; bold_head: bold column labels; wrap_col: column whose text is wrapped;
#sub: optional character matrix (the dimensions of 'body') of texts printed on a second line of a row in the smaller
#font and the limit colour: the specification limits under their values, and in the wrap column a tag under the name
#(in italics) that marks that line as the limits; in a row with such texts the values are on the line of the last line
#of the name, the texts of 'sub' on the line below it;
#fail: optional logical matrix of values printed in dark red and bold (outside their specification);
#col_col: optional colour of the texts of each column (NA: black), e.g. of a column of limits;
#head2, span: optional second row of column labels (a character vector, one per column, printed in the smaller font in
#the colours 'head2_col'; NA: black): the columns with the same 'span' id share the label 'head' of the first of them,
#printed over them with a short rule under it, e.g. a metric over its 'Value' and 'Limit' columns; a column whose
# 'head2' is "" has its own label, centred over both rows.
.rpt_table <- function(body, head, widths, size = 10, groups = NULL, rules = TRUE, bold_head = FALSE, wrap_col = 1L,
                       cont = NULL, sub = NULL, fail = NULL, col_col = NULL, head2 = NULL, span = NULL, head2_col = NULL) {
  body <- as.matrix(body); storage.mode(body) <- "character"; body[is.na(body)] <- ""
  nr <- nrow(body); nc <- ncol(body)
  sub <- if(is.null(sub)) matrix("", nr, nc) else { s <- as.matrix(sub); storage.mode(s) <- "character"; s[is.na(s)] <- ""; s }
  fail <- if(is.null(fail)) matrix(FALSE, nr, nc) else { f <- as.matrix(fail); f[is.na(f)] <- FALSE; f }
  col_col <- if(is.null(col_col)) rep(NA_character_, nc) else rep_len(as.character(col_col), nc)
  two <- !is.null(head2) && any(nzchar(head2))
  if(two) {
    head2 <- rep_len(as.character(head2), nc); head2[is.na(head2)] <- ""
    span <- if(is.null(span)) seq_len(nc) else rep_len(span, nc)
    head2_col <- if(is.null(head2_col)) rep(NA_character_, nc) else rep_len(as.character(head2_col), nc)
  }
  ss <- .rpt_sub_size(size)
  gp <- .rpt_gp(size); gpf <- .rpt_gp(size, "bold", col = .rpt_fail_col)
  gps <- .rpt_gp(ss, col = .rpt_lim_col); gpt <- .rpt_gp(ss, "italic", col = .rpt_lim_col)
  gpk <- lapply(col_col, function(cc) if(is.na(cc)) gp else .rpt_gp(size, col = cc))
  lh <- size/72*1.15; slh <- ss/72*1.2; padv <- size/72*0.25; padx <- 0.06
  cells <- lapply(seq_len(nr), function(i) {
    ln <- if(is.na(wrap_col)) "" else .rpt_wrap(body[i, wrap_col], widths[wrap_col] - 2*padx, gp)
    has_sub <- any(nzchar(sub[i, ])); nl <- max(1L, length(ln))
    list(lines = ln, sub = has_sub, nl = nl, h = if(has_sub) nl*lh + slh + padv else nl*lh + padv)
  })
  gh <- if(length(groups)) 11.5/72*1.7 + 0.03 else 0
  hlines <- function(h) if(is.list(h)) h else list(h)
  nh <- max(1L, vapply(head, function(h) length(hlines(h)), integer(1)))
  #(the lines of a label on several lines are spaced more widely: a unit with superscripts, e.g. s^-1, needs the room)
  hlh <- if(nh > 1) lh*1.3 else lh
  #(a second row of labels: the first row, a short rule under a shared label, the second row)
  h1 <- nh*hlh; h2 <- if(two) ss/72*1.3 + 0.05 else 0
  hh <- h1 + h2 + padv + 0.03
  row_h <- vapply(cells, function(c) c$h, numeric(1))
  list(type = "table", split = TRUE, n = nr, row_h = row_h, rows_together = TRUE,
       head_h = gh + hh + 0.05, h = gh + hh + 0.05 + sum(row_h) + 0.05,
       #Draws rows i..j with the heading(s) and the column header; returns nothing
       draw_rows = function(i, j, x, top, w, first = TRUE) {
         xs <- x + c(0, cumsum(widths)); tw <- sum(widths)
         y <- top
         if(length(groups)) {
           for(g in groups) {
             lab <- if(!first && !is.null(cont)) paste0(g$label, " (", cont, ")") else g$label
             ggp <- .rpt_gp(11.5, "bold")
             #Kept inside the table width (a heading over the last columns would otherwise run off the page)
             xl <- max(x, min(xs[g$col], x + tw - .rpt_tw(lab, ggp)))
             .rpt_text(lab, xl, y - 11.5/72*1.25, ggp)
           }
           y <- y - gh
         }
         if(rules) .rpt_line(x, x + tw, y - 0.01, lwd = 1.3)
         hgp <- .rpt_gp(size, if(bold_head) "bold" else "plain")
         label <- function(hl, cx, cy) {
           n <- length(hl)
           for(m in seq_len(n)) grid::grid.text(hl[[m]], x = grid::unit(cx, "in"), y = grid::unit(cy + hlh*((n + 1)/2 - m), "in"), gp = hgp)
         }
         if(!two) {
           for(k in seq_along(head)) label(hlines(head[[k]]), (xs[k] + xs[k + 1])/2, y - 0.02 - hh/2)
         } else {
           y1 <- y - 0.02 - padv/2 - h1/2
           for(g in unique(span)) {
             ks <- which(span == g)
             if(!any(nzchar(head2[ks]))) {
               for(k in ks) label(hlines(head[[k]]), (xs[k] + xs[k + 1])/2, y - 0.02 - hh/2)
               next
             }
             xl <- xs[min(ks)]; xr <- xs[max(ks) + 1]
             label(hlines(head[[ks[1]]]), (xl + xr)/2, y1)
             if(rules) .rpt_line(xl + 0.05, xr - 0.05, y1 - h1/2 - 0.02, lwd = 0.5)
             for(k in ks) {
               if(!nzchar(head2[k])) next
               grid::grid.text(head2[k], x = grid::unit((xs[k] + xs[k + 1])/2, "in"), y = grid::unit(y1 - h1/2 - 0.03 - h2/2, "in"),
                               gp = .rpt_gp(ss, col = if(is.na(head2_col[k])) "black" else head2_col[k]))
             }
           }
         }
         y <- y - hh - 0.02
         if(rules) .rpt_line(x, x + tw, y, lwd = 0.7)
         y <- y - 0.03
         for(r in i:j) {
           cl <- cells[[r]]; ch <- cl$h
           #(in a row with limits the values are on the line of the last line of the name, their limits on the line below)
           vy <- if(cl$sub) y - padv/2 - lh*(cl$nl - 0.5) else y - ch/2
           sy <- y - padv/2 - lh*cl$nl - slh*0.5
           for(k in seq_len(nc)) {
             cx <- (xs[k] + xs[k + 1])/2
             if(!is.na(wrap_col) && k == wrap_col) {
               for(m in seq_along(cl$lines)) grid::grid.text(cl$lines[m], x = grid::unit(cx, "in"),
                                                             y = grid::unit(y - padv/2 - lh*(m - 0.5), "in"), gp = gpk[[k]])
               if(nzchar(sub[r, k])) grid::grid.text(sub[r, k], x = grid::unit(cx, "in"), y = grid::unit(sy, "in"), gp = gpt)
               next
             }
             if(nzchar(body[r, k])) {
               grid::grid.text(body[r, k], x = grid::unit(cx, "in"), y = grid::unit(vy, "in"), gp = if(isTRUE(fail[r, k])) gpf else gpk[[k]])
             }
             if(nzchar(sub[r, k])) grid::grid.text(sub[r, k], x = grid::unit(cx, "in"), y = grid::unit(sy, "in"), gp = gps)
           }
           y <- y - ch
         }
         if(rules) .rpt_line(x, x + tw, y - 0.02, lwd = 1.3)
       })
}

#Column widths of a results table (body: character matrix, its first column the peak names; head: column labels; sub:
#optional matrix of the limits printed under the values and of the tag under the names) and the font size at which its
#cells fit: the metric columns share the width equally; the name column gets what its longest name needs (at least one
#share, at most 35 percent of the width and what the metric columns leave; longer names are wrapped). Values are
#measured in bold (a value outside its specification is bold), the limits and the tag in their smaller font. The font shrinks in steps of 0.5 pt from 'fontsize' (down
#to 6.5 pt) until every metric cell fits with at least 'min_name' inches (or what the longest name needs) left for the
#names; 'fits' is FALSE when they do not fit even then.
.rpt_fit_cols <- function(body, head, width, fontsize = 10, sub = NULL, min_name = 1.2) {
  ncols <- ncol(body); size <- fontsize
  repeat {
    gp <- .rpt_gp(size); gpb <- .rpt_gp(size, "bold"); gps <- .rpt_gp(.rpt_sub_size(size))
    need <- vapply(seq_len(ncols), function(k) {
      max(c(vapply(body[, k], .rpt_tw, numeric(1), gp = if(k == 1) gp else gpb),
            if(!is.null(sub)) vapply(sub[, k], .rpt_tw, numeric(1), gp = gps), .rpt_tw(head[[k]], gp)))
    }, numeric(1)) + 0.12
    left <- if(ncols > 1) width - (ncols - 1)*max(need[-1]) else width
    w1 <- max(min(max(need[1], width/ncols), 0.35*width, left), min(0.6, need[1]))
    wk <- (width - w1)/max(ncols - 1, 1)
    fits <- ncols == 1 || (all(need[-1] <= wk + 1e-9) && w1 >= min(need[1], min_name))
    if(fits || size <= 6.5) break
    size <- size - 0.5
  }
  list(size = size, fits = fits, widths = if(ncols == 1) width else c(w1, rep(wk, ncols - 1)))
}

#Column widths of the results table with the limits side by side with the values (body: character matrix, its first
#column the peak names; head, head2, span: the column labels as in .rpt_table; lim_cols: the columns of limits) at the
#font size 'fontsize' (not shrunk): each column gets what its widest text needs (values in bold, the limits in the
#plain font, the second-row labels in the smaller font, else the column label), the columns under one label together at
#least what that label needs, and each metric 'gap' inches more (shared by its columns), so that the cells of a metric do
#not run into those of the next; the name column gets what its longest name needs (at least one share, at most 35
#percent of the width and what the other columns leave), and the width left over is shared equally by the other
#columns. 'fits' is FALSE when the other columns leave less than 'min_name' inches (or what the longest name needs) for
#the names.
.rpt_fit_side <- function(body, head, head2, span, width, fontsize = 10, lim_cols = integer(0), min_name = 1.2, gap = 0.2) {
  nc <- ncol(body)
  gp <- .rpt_gp(fontsize); gpb <- .rpt_gp(fontsize, "bold"); gph <- .rpt_gp(.rpt_sub_size(fontsize))
  hw <- function(h) max(vapply(if(is.list(h)) h else list(h), .rpt_tw, numeric(1), gp = gp))
  need <- vapply(seq_len(nc), function(k) {
    max(c(vapply(body[, k], .rpt_tw, numeric(1), gp = if(k == 1 || k %in% lim_cols) gp else gpb),
          if(nzchar(head2[k])) .rpt_tw(head2[k], gph) else hw(head[[k]])))
  }, numeric(1)) + 0.12
  for(g in unique(span[-1])) {
    ks <- which(span == g)
    if(length(ks) < 2) next
    d <- hw(head[[ks[1]]]) + 0.12 - sum(need[ks])
    if(d > 0) need[ks] <- need[ks] + d/length(ks)
  }
  for(g in unique(span[-1])) { ks <- which(span == g); need[ks] <- need[ks] + gap/length(ks) }
  avail <- width - sum(need[-1])
  fits <- avail >= min(need[1], min_name) - 1e-9
  w1 <- max(min(avail, max(need[1], width/nc), 0.35*width), min(need[1], min_name))
  list(size = fontsize, fits = fits, need = need, widths = c(w1, need[-1] + max(0, width - w1 - sum(need[-1]))/max(nc - 1, 1)))
}

#Page frame ----------------------------------------------------------------------------------------------------
#Reads a logo (.png or .jpg) as a raster; NULL when it cannot be read. A large picture (e.g. a photo) is scaled down
#to at most 'max_px' pixels on its longer side first, so that it does not make the report file very large.
.rpt_logo <- function(path, max_px = 800) {
  if(is.null(path) || is.na(path) || !file.exists(path)) return(NULL)
  tryCatch({
    img <- magick::image_read(path)
    if(length(img) > 1) img <- img[1]
    inf <- magick::image_info(img)
    if(max(inf$width, inf$height) > max_px) img <- magick::image_scale(img, paste0(max_px, "x", max_px, ">"))
    grDevices::as.raster(img)
  }, error = function(e) NULL)
}

#footer_note: NULL or a short text printed on every page below the footer, e.g. the database identity of the analysis
#("A-000124", or "Modified from A-000124 (not saved to the database)")
.rpt_frame <- function(page, total, lab, tpars, logo, footer_note = NULL) {
  G <- .rpt_geom()
  gps <- .rpt_gp(10)
  #Header: title (left), logo (centre), time stamp and operator (right), and a rule. Texts that would run into the
  #logo are drawn smaller or on two lines; the operator is left out when no name was given.
  lw <- 0
  if(!is.null(logo)) {
    ar <- ncol(logo)/nrow(logo)
    lw <- 6/2.54; lhh <- lw/ar
    if(lhh > 0.62) { lhh <- 0.62; lw <- lhh*ar }
    grid::grid.raster(logo, x = grid::unit(G$pw/2, "in"), y = grid::unit(G$ph - 0.52, "in"),
                      width = grid::unit(lw, "in"), height = grid::unit(lhh, "in"), just = "centre")
  }
  hw <- G$w/2 - lw/2 - 0.12
  .rpt_text_fit(lab[["title1"]], G$x, G$ph - 0.57, hw)
  .rpt_text_fit(lab[["title2"]], G$x, G$ph - 0.76, hw)
  .rpt_text_fit(tpars[["tform"]], G$x + G$w, G$ph - 0.57, hw, just = c("right", "bottom"))
  if(!.rpt_blank(tpars[["oper"]])) .rpt_text_fit(paste(lab[["oper"]], tpars[["oper"]]), G$x + G$w, G$ph - 0.76, hw, just = c("right", "bottom"))
  .rpt_line(G$x, G$x + G$w, G$head_rule, lwd = 0.6)
  #Footer: a rule, the shipment phase (left), the document number (right) and the page number (centre, from two pages on);
  #the shipment phase and the document number are left out when they were not given
  .rpt_line(G$x, G$x + G$w, G$foot_rule, lwd = 0.6)
  pg <- if(total > 1) sprintf(lab[["page"]], page, total) else ""
  fw <- (G$w - .rpt_tw(pg, gps))/2 - 0.12
  if(!.rpt_blank(tpars[["sp"]])) {
    .rpt_text_fit(lab[["shipped"]], G$x, G$foot_rule - 0.21, fw)
    .rpt_text_fit(sub("([^.])$", "\\1.", trimws(tpars[["sp"]])), G$x, G$foot_rule - 0.40, fw)
  }
  if(!.rpt_blank(tpars[["dnum"]])) {
    .rpt_text_fit(lab[["docnum"]], G$x + G$w, G$foot_rule - 0.21, fw, just = c("right", "bottom"))
    .rpt_text_fit(tpars[["dnum"]], G$x + G$w, G$foot_rule - 0.40, fw, just = c("right", "bottom"))
  }
  if(total > 1) grid::grid.text(pg, x = grid::unit(G$pw/2, "in"),
                                y = grid::unit(G$foot_rule - 0.40, "in"), just = c("centre", "bottom"), gp = gps)
  #A discreet note of the software (and its version) that made the report, below the footer
  ver <- tryCatch(as.character(utils::packageVersion("lcqc")), error = function(e) "")
  grid::grid.text(trimws(sprintf(lab[["gen"]], ver)), x = grid::unit(G$pw/2, "in"), y = grid::unit(G$foot_rule - 0.66, "in"),
                  just = c("centre", "bottom"), gp = .rpt_gp(7, col = "grey55"))
  if(!.rpt_blank(footer_note)) {
    .rpt_text_fit(as.character(footer_note), G$pw/2, G$foot_rule - 0.84, G$w, just = c("centre", "bottom"), size = 8)
  }
}

#Pagination ----------------------------------------------------------------------------------------------------
#Distributes the blocks over pages. Returns a list of pages; a page is a list of items list(h =, draw = function(x, top, w)).
.rpt_paginate <- function(blocks) {
  G <- .rpt_geom(); avail <- G$top - G$bot
  pages <- list(); cur <- list(); used <- 0
  newpage <- function() { pages[[length(pages) + 1]] <<- cur; cur <<- list(); used <<- 0 }
  add <- function(h, draw) {
    if(used + h > avail + 1e-6 && length(cur) > 0) newpage()
    cur[[length(cur) + 1]] <<- list(h = h, draw = draw); used <<- used + h + G$gap
  }
  start_h <- function(b) if(identical(b$type, "table")) b$head_h + sum(utils::head(b$row_h, 2)) else min(b$h, avail)
  n <- length(blocks)
  #(the height from a block that is kept with the next one to the start of the first block that is not: a heading,
  #the legend after it and the first row of TPA plots go on one page together)
  chain_h <- function(bi) {
    b <- blocks[[bi]]
    if(isTRUE(b$keep_next) && bi < n && !identical(blocks[[bi + 1]]$type, "pagebreak")) min(b$h + G$gap + chain_h(bi + 1), avail) else start_h(b)
  }
  for(bi in seq_len(n)) {
    b <- blocks[[bi]]
    if(identical(b$type, "pagebreak")) { if(length(cur) && !(isTRUE(b$first_only) && length(pages) > 0)) newpage(); next }
    #A heading is not left at the foot of a page without the start of the block(s) that follow it
    if(isTRUE(b$keep_next) && bi < n && length(cur) > 0 && used + chain_h(bi) > avail + 1e-6) newpage()
    if(identical(b$type, "table")) {
      i <- 1; first <- TRUE
      while(i <= b$n) {
        remain <- avail - used - b$head_h - 0.05
        #(at least two rows, or the last one, must fit for the table to go on with the current page)
        if(remain < sum(b$row_h[i:min(i + 1, b$n)]) && length(cur) > 0) { newpage(); remain <- avail - b$head_h - 0.05 }
        cs <- cumsum(b$row_h[i:b$n])
        nfit <- max(1, sum(cs <= remain + 1e-6))
        j <- i + nfit - 1
        #(a table row is not left alone on the next page: when only one would follow, it takes the row before it along)
        if(isTRUE(b$rows_together) && j == b$n - 1 && nfit >= 3) j <- j - 1
        local({
          i0 <- i; j0 <- j; f0 <- first; b0 <- b
          add(b0$head_h + sum(b0$row_h[i0:j0]) + 0.05, function(x, top, w) b0$draw_rows(i0, j0, x, top, w, first = f0))
        })
        i <- j + 1; first <- FALSE
      }
    } else {
      #A block that goes on a new page starts it with its continuation blocks (e.g. a row of TPA plots: the heading
      #marked 'continued' and the legend)
      if(length(b$cont_blocks) && length(cur) > 0 && used + b$h > avail + 1e-6) {
        newpage()
        for(cb in b$cont_blocks) add(cb$h, cb$draw)
      }
      #A note stays with the block before it when both fit on a fresh page
      if(isTRUE(b$keep_prev) && length(cur) >= 2 && used + b$h > avail + 1e-6) {
        last <- cur[[length(cur)]]
        if(last$h + G$gap + b$h <= avail) {
          cur[[length(cur)]] <- NULL; used <- used - last$h - G$gap
          newpage(); add(last$h, last$draw)
        }
      }
      add(b$h, b$draw)
    }
  }
  if(length(cur)) newpage()
  pages
}

#Report --------------------------------------------------------------------------------------------------------
#The column label of a metric of the results table in a report language (lab: .rpt_labels(lang)): the plate numbers
#with their method, the asymmetry metrics with the peak height they are measured at (the percent sign written as in the
#language: 5%, 5 %, %5), the signal-to-noise ratio, plates per metre, relative retention, retention factor and resolution
.rpt_met_head <- function(m, lab, lang = "en") {
  pct <- function(n) switch(lang, tr = paste0("(%", n, ")"), ru = paste0("(", n, "\u00a0%)"), paste0("(", n, "%)"))
  if(m == "TAN") bquote(italic(N)~"("*.(lab[["tan"]])*")")
  else if(m %in% c("USP", "EP", "AH", "S5", "EMG", "MOM")) bquote(italic(N)~"("*.(m)*")")
  else if(m == "NC_TAN") bquote(italic(N)[c]~"("*.(lab[["tan"]])*")")
  else if(startsWith(m, "NC_")) bquote(italic(N)[c]~"("*.(substring(m, 4))*")")
  else if(m == "Tf") bquote(italic(T)[f]~.(pct(5)))
  else if(m == "As") bquote(italic(A)[s]~.(pct(10)))
  else if(m == "SN") "S/N"
  else if(m == "NM") bquote(italic(N)*.(paste0("/", lab[["per_m"]], " (USP)")))
  else if(m == "RRT") "RRT"
  else if(m == "K") quote(italic(k))
  else if(m == "RS") quote(italic(R)[s])
  else bquote(italic(.(m)))
}

#Texts as wide as the widest usual value and limit of a metric 'm' in the report language 'lang' (with the decimals of
#the metric in the report): a plate number of five digits (plates per metre: six), S/N of five digits, a range limit of
#the symmetry factors, k and RRT. The columns of the side-by-side layout are at least as wide as these, so that the
#layout depends on the metrics and their limits, not on the size of the results of one column or lot.
.rpt_side_tmpl <- function(m, lang = "en") {
  n <- function(x, d) .rpt_num(x, d, lang)
  ge <- function(x, d) paste0("\u2265 ", n(x, d)); rg <- function(a, b, d) paste0(n(a, d), "\u2013", n(b, d))
  if(m == "NM") c(n(888888, 0), ge(888888, 0))
  else if(m %in% .rpt_int_mets) c(n(88888, 0), ge(88888, 0))
  else if(m == "SN") c(n(88888.8, 1), ge(8888, 0))
  else if(m %in% c("As", "Tf")) c(n(8.88, 2), rg(0.88, 8.88, 2))
  else if(m == "K") c(n(88.88, 2), rg(8.8, 88.8, 1))
  else if(m == "RRT") c(n(8.888, 3), rg(0.888, 8.888, 3))
  else c(n(88.88, 2), ge(8.88, 2))
}

#The results table, one row per peak (res, nametag: see .rpt_render; lab: .rpt_labels(lang); width: the text width).
#Its layout is chosen from the metrics and their limits and the page geometry:
#- "side": each metric with a limit for at least one peak gets two columns under its label, its values ('Value') and
#  its limits ('Limit', in the limit colour); a metric without limits one. Used when all the columns fit the width at
#  the font size 'fontsize', measured from the texts to be printed and the usual widest texts of each metric
#  (.rpt_side_tmpl), so that the same metrics with limits give the same layout for every column (.rpt_fit_side).
#- "under" (otherwise): one column per metric, each limit under its value in the smaller font and the limit colour, and
#  in the rows with limits a tag under the peak name (lab[["lim_tag"]], e.g. 'limit') on the line of the limits; the
#  font is reduced when the columns do not fit at 'fontsize' (.rpt_fit_cols).
#- "none": no limits; one column per metric.
#A value outside its limit is printed in dark red and bold. Returns the table block (.rpt_table) with 'layout', the font
#size 'size' and the column widths 'widths' added.
.rpt_results_block <- function(res, lab, lang, width, fontsize = 10, nametag = NULL) {
  mets <- names(res$obs); npk <- length(res$names); nm <- length(mets)
  heads <- lapply(mets, .rpt_met_head, lab = lab, lang = lang)
  name_head <- if(is.null(nametag) || nametag %in% c("Peak", "Name")) lab[["peak"]] else nametag
  col <- function(v, fill) if(is.null(v)) rep(fill, npk) else v
  vals <- matrix(unlist(lapply(mets, function(m) as.character(res$obs[[m]]))), nrow = npk)
  lims <- matrix(unlist(lapply(mets, function(m) as.character(col(res$lim[[m]], "")))), nrow = npk); lims[is.na(lims)] <- ""
  fails <- matrix(unlist(lapply(mets, function(m) .rpt_true(col(res$fail[[m]], FALSE)))), nrow = npk)
  has_lim <- colSums(lims != "") > 0
  grp <- list(list(label = lab[["obs"]], col = 1))
  if(any(has_lim)) {
    #(the columns: j for the values of metric j, -j for its limits)
    cs <- unlist(lapply(seq_len(nm), function(j) if(has_lim[j]) c(j, -j) else j))
    body <- cbind(res$names, matrix(unlist(lapply(cs, function(j) if(j > 0) vals[, j] else lims[, -j])), nrow = npk))
    fail <- cbind(FALSE, matrix(unlist(lapply(cs, function(j) if(j > 0) fails[, j] else rep(FALSE, npk))), nrow = npk))
    head <- c(list(name_head), lapply(cs, function(j) heads[[abs(j)]]))
    head2 <- c("", ifelse(cs < 0, lab[["lim"]], ifelse(has_lim[abs(cs)], lab[["val"]], "")))
    span <- c(0L, abs(cs)); lim_cols <- which(c(0, cs) < 0)
    tmpl <- lapply(mets, .rpt_side_tmpl, lang = lang)
    wide <- c("", vapply(cs, function(j) tmpl[[abs(j)]][if(j > 0) 1L else 2L], character(1)))
    f <- .rpt_fit_side(rbind(body, wide), head, head2, span, width, fontsize, lim_cols = lim_cols)
    if(f$fits) {
      b <- .rpt_table(body, head, f$widths, size = fontsize, groups = grp, cont = lab[["cont"]], fail = fail,
                      col_col = ifelse(seq_len(ncol(body)) %in% lim_cols, .rpt_lim_col, NA), head2 = head2, span = span,
                      head2_col = ifelse(seq_len(ncol(body)) %in% lim_cols, .rpt_lim_col, NA))
      b$layout <- "side"; b$size <- fontsize; b$widths <- f$widths
      return(b)
    }
  }
  body <- cbind(res$names, vals); head <- c(list(name_head), heads)
  sub <- cbind(ifelse(rowSums(lims != "") > 0, lab[["lim_tag"]], ""), lims)
  f <- .rpt_fit_cols(body, head, width, fontsize, sub = sub)
  b <- .rpt_table(body, head, f$widths, size = f$size, groups = grp, cont = lab[["cont"]], sub = sub, fail = cbind(FALSE, fails))
  b$layout <- if(any(has_lim)) "under" else "none"; b$size <- f$size; b$widths <- f$widths
  b
}

#Builds and writes the report. All texts arrive ready to print; see lcqc_render() for the meaning of the arguments.
#res: list(names =, obs = named list of character vectors (one per metric, the values as printed), lim = named list of
#character vectors (the limits as printed, "" for none), fail = named list of logical vectors (TRUE: outside the limit))
#ext: NULL or list(labels = column labels, units = list of plotmath units (NULL for none), values = character vector)
#of the column-specific metrics
#tpa: NULL or list(plots = list of ggplot objects, subs = list of the pieces of their subtitles, legend = labels,
#cols = colours, ltys = line types, asp = aspect ratio)
#The metrics of res$obs are named by their keys: the plate numbers ("USP", "TAN", "EP", "AH", "S5", "EMG"), "Tf", "As",
#the signal-to-noise ratio "SN", the plates per metre "NM", the relative retention "RRT", the retention factor "K" and the
#resolution "RS".
.rpt_render <- function(file, lang, tpars, logo, cplot, asprat, res, ext = NULL, tpa = NULL, fontsize = 10,
                        nametag = NULL, tmix = NULL, footer_note = NULL) {
  lab <- .rpt_labels(lang)
  G <- .rpt_geom()
  #The report is drawn into a temporary file and then copied to its folder: the PDF devices cannot write to a path
  #that contains '%' (e.g. a folder 'QC 100% reports'), and no half-written report is left in the folder
  tmp <- tempfile("lcqc_report_", fileext = ".pdf")
  #The cairo device prints all letters and symbols of the three languages; the plain PDF device is the fallback
  n_dev <- length(grDevices::dev.list())
  tryCatch(grDevices::cairo_pdf(filename = tmp, width = G$pw, height = G$ph, onefile = TRUE),
           error = function(e) NULL, warning = function(w) NULL)
  if(length(grDevices::dev.list()) == n_dev) grDevices::pdf(file = tmp, width = G$pw, height = G$ph, onefile = TRUE)
  dev <- grDevices::dev.cur()
  on.exit({
    if(dev %in% grDevices::dev.list()) grDevices::dev.off(dev)
    unlink(tmp)
  }, add = TRUE)
  blocks <- list()
  push <- function(b) blocks[[length(blocks) + 1]] <<- b
  tval <- function(k) vapply(k, function(x) { v <- tpars[[x]]; if(.rpt_blank(v)) "" else as.character(v) }, character(1), USE.NAMES = FALSE)

  #Product information and analytical method. The detection and the instrument are listed only when they were given.
  #The test mix is listed in the method column when it is short, and as a paragraph of its own (wrapped to the page
  #width) when there are many peaks.
  tmix_inline <- !is.null(tmix) && length(tmix) <= 8
  left <- .rpt_kv_col(lab[["prod"]], lab[c("sn", "pn", "desc", "bn")], tval(c("sn", "pn", "desc", "bn")), G$w/2 - 0.2)
  mkeys <- c("mp", "bp", "flow", "temp", "inj", Filter(function(k) !.rpt_blank(tpars[[k]]), c("detect", "instr")))
  mlabs <- lab[mkeys]; mvals <- tval(mkeys)
  if(tmix_inline) { mlabs <- c(mlabs, lab[["tmix"]]); mvals <- c(mvals, paste(tmix, collapse = "\n")) }
  right <- .rpt_kv_col(lab[["method"]], mlabs, mvals, G$w/2,
                       tails = list("1" = list(c(" (", "plain"), c(lab[["vv"]], "italic"), c(")", "plain"))))
  push(.rpt_kv_pair(left, right, G$w))
  if(!is.null(tmix) && !tmix_inline) push(.rpt_paragraph(lab[["tmix"]], paste(tmix, collapse = "; "), G$w))

  #Chromatogram
  push(.rpt_rule())
  push(.rpt_plot(cplot, G$w, asprat))
  push(.rpt_spacer(0.05))

  #Observed values, one row per peak, with their limits side by side with them or under them (.rpt_results_block); a
  #value outside its limit is printed in dark red
  push(.rpt_results_block(res, lab, lang, G$w, fontsize, nametag = nametag))

  #Column-specific metrics
  #(a label that is wider than its column, e.g. in Russian, is wrapped, with its unit on a line of its own)
  if(!is.null(ext) && length(ext$values)) {
    push(.rpt_spacer(0.12))
    push(.rpt_heading(lab[["colmets"]]))
    ne <- length(ext$values); cw <- G$w/ne; egp <- .rpt_gp(fontsize, "bold")
    ext_head <- lapply(seq_len(ne), function(k) {
      lb <- ext$labels[k]; un <- ext$units[[k]]
      one <- if(is.null(un)) bquote(bold(.(lb))) else bquote(bold(.(lb)~.(un)))
      if(.rpt_tw(one, egp) <= cw - 0.06) return(one)
      c(as.list(.rpt_wrap(lb, cw - 0.06, egp)), if(!is.null(un)) list(bquote(bold(.(un)))))
    })
    push(.rpt_table(matrix(unname(ext$values), nrow = 1), ext_head, rep(cw, ne), size = fontsize,
                    rules = FALSE, bold_head = TRUE, wrap_col = NA))
  }

  #Total Peak Analysis: after the first page (on the page that the results continue on, else on a new page) with the
  #legend, then two plots per row; a page that continues the plots starts again with the heading (marked 'continued')
  #and the legend
  if(!is.null(tpa) && length(tpa$plots)) {
    push(.rpt_pagebreak(first_only = TRUE))
    push(.rpt_heading(lab[["tpa"]]))
    gap <- 0.25
    plots <- .rpt_tpa_subtitles(tpa$plots, tpa$subs, (G$w - gap)/2)
    rows <- split(plots, ceiling(seq_along(plots)/2))
    leg <- .rpt_legend(tpa$legend, tpa$cols, tpa$ltys, G$w)
    push(leg)
    cont <- list(.rpt_heading(paste0(lab[["tpa"]], " (", lab[["cont"]], ")")), leg)
    for(r in rows) push(.rpt_plot_row(r, G$w, tpa$asp, gap = gap, cont_blocks = cont))
  }

  pages <- .rpt_paginate(blocks)
  total <- max(1, length(pages))
  for(p in seq_len(total)) {
    if(p > 1) grid::grid.newpage()
    .rpt_frame(p, total, lab, tpars, logo, footer_note = footer_note)
    top <- G$top
    for(it in pages[[p]]) { it$draw(G$x, top, G$w); top <- top - it$h - G$gap }
  }
  grDevices::dev.off(dev)
  if(!isTRUE(file.copy(tmp, file, overwrite = TRUE))) {
    stop("The report could not be saved in the folder '", dirname(file), "'. Choose another folder.", call. = FALSE)
  }
  invisible(file)
}

#TRUE where a value is TRUE (NA counts as FALSE)
.rpt_true <- function(x) !is.na(x) & as.logical(x)
