#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# QR CODE ENCODER (Phase 3 WP4, design/phase3_certificates_spec.md section 5.7, decision Q3): a QR Code Model 2
# encoder after ISO/IEC 18004, in base R with no package dependency, for the lookup URL printed on certificates.
#
# * Modes: numeric, alphanumeric and byte (UTF-8), one segment, the most compact mode that holds the whole text
#   ("auto"). Byte mode adds an ECI designator 26 (UTF-8) when the text has non-ASCII characters (eci = "auto").
# * Error correction levels L, M (default), Q, H; versions 1-40, the smallest that holds the text unless fixed.
# * All eight data masks are tried and the one with the lowest penalty (the four rules N1-N4 of the standard) kept,
#   unless a mask is fixed.
# * .lcqc_qr() returns a logical matrix (TRUE = dark module, row 1 at the top) with the quiet zone included;
#   .lcqc_qr_grob() draws it as one grid path (abutting modules merged, so no hairline gaps between modules in PDF
#   viewers) over a background square.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Tables of the standard
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Error correction codewords per block, by level and version 1-40 (ISO/IEC 18004 Table 9).
.lcqc_qr_ec_per_block <- list(
  L = c(7L, 10L, 15L, 20L, 26L, 18L, 20L, 24L, 30L, 18L, 20L, 24L, 26L, 30L, 22L, 24L, 28L, 30L, 28L, 28L,
        28L, 28L, 30L, 30L, 26L, 28L, 30L, 30L, 30L, 30L, 30L, 30L, 30L, 30L, 30L, 30L, 30L, 30L, 30L, 30L),
  M = c(10L, 16L, 26L, 18L, 24L, 16L, 18L, 22L, 22L, 26L, 30L, 22L, 22L, 24L, 24L, 28L, 28L, 26L, 26L, 26L,
        26L, 28L, 28L, 28L, 28L, 28L, 28L, 28L, 28L, 28L, 28L, 28L, 28L, 28L, 28L, 28L, 28L, 28L, 28L, 28L),
  Q = c(13L, 22L, 18L, 26L, 18L, 24L, 18L, 22L, 20L, 24L, 28L, 26L, 24L, 20L, 30L, 24L, 28L, 28L, 26L, 30L,
        28L, 30L, 30L, 30L, 30L, 28L, 30L, 30L, 30L, 30L, 30L, 30L, 30L, 30L, 30L, 30L, 30L, 30L, 30L, 30L),
  H = c(17L, 28L, 22L, 16L, 22L, 28L, 26L, 26L, 24L, 28L, 24L, 28L, 22L, 24L, 24L, 30L, 28L, 28L, 26L, 28L,
        30L, 24L, 30L, 30L, 30L, 30L, 30L, 30L, 30L, 30L, 30L, 30L, 30L, 30L, 30L, 30L, 30L, 30L, 30L, 30L)
)

# Number of error correction blocks, by level and version 1-40 (ISO/IEC 18004 Table 9).
.lcqc_qr_num_blocks <- list(
  L = c(1L, 1L, 1L, 1L, 1L, 2L, 2L, 2L, 2L, 4L, 4L, 4L, 4L, 4L, 6L, 6L, 6L, 6L, 7L, 8L,
        8L, 9L, 9L, 10L, 12L, 12L, 12L, 13L, 14L, 15L, 16L, 17L, 18L, 19L, 19L, 20L, 21L, 22L, 24L, 25L),
  M = c(1L, 1L, 1L, 2L, 2L, 4L, 4L, 4L, 5L, 5L, 5L, 8L, 9L, 9L, 10L, 10L, 11L, 13L, 14L, 16L,
        17L, 17L, 18L, 20L, 21L, 23L, 25L, 26L, 28L, 29L, 31L, 33L, 35L, 37L, 38L, 40L, 43L, 45L, 47L, 49L),
  Q = c(1L, 1L, 2L, 2L, 4L, 4L, 6L, 6L, 8L, 8L, 8L, 10L, 12L, 16L, 12L, 17L, 16L, 18L, 21L, 20L,
        23L, 23L, 25L, 27L, 29L, 34L, 34L, 35L, 38L, 40L, 43L, 45L, 48L, 51L, 53L, 56L, 59L, 62L, 65L, 68L),
  H = c(1L, 1L, 2L, 4L, 4L, 4L, 5L, 6L, 8L, 8L, 11L, 11L, 16L, 16L, 18L, 16L, 19L, 21L, 25L, 25L,
        25L, 34L, 30L, 32L, 35L, 37L, 40L, 42L, 45L, 48L, 51L, 54L, 57L, 60L, 63L, 66L, 70L, 74L, 77L, 81L)
)

# The two-bit error correction level indicator of the format information.
.lcqc_qr_level_bits <- c(L = 1L, M = 0L, Q = 3L, H = 2L)

# The 45 characters of alphanumeric mode, in the order of their values 0-44.
.lcqc_qr_alnum <- "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ $%*+-./:"

# Mode indicators (4 bits).
.lcqc_qr_mode_bits <- c(numeric = 1L, alphanumeric = 2L, byte = 4L, eci = 7L)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Galois field GF(256) and Reed-Solomon codes
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Powers of alpha = 2 in GF(256) with the primitive polynomial x^8 + x^4 + x^3 + x^2 + 1 (0x11D):
# .lcqc_qr_gf_exp[i] = alpha^(i - 1), i = 1..255; .lcqc_qr_gf_log[v] = log_alpha(v), v = 1..255.
.lcqc_qr_gf_exp <- local({
  e <- integer(255L)
  x <- 1L
  for (i in seq_len(255L)) {
    e[i] <- x
    x <- x * 2L
    if (x > 255L) x <- bitwXor(x, 285L)
  }
  e
})
.lcqc_qr_gf_log <- local({
  l <- integer(255L)
  l[.lcqc_qr_gf_exp] <- 0:254
  l
})

# Product in GF(256), element-wise (recycled).
.lcqc_qr_gf_mul <- function(a, b) {
  n <- max(length(a), length(b))
  a <- rep_len(as.integer(a), n)
  b <- rep_len(as.integer(b), n)
  out <- integer(n)
  nz <- a != 0L & b != 0L
  out[nz] <- .lcqc_qr_gf_exp[(.lcqc_qr_gf_log[a[nz]] + .lcqc_qr_gf_log[b[nz]]) %% 255L + 1L]
  out
}

# Generator polynomial of degree n, prod_{i=0}^{n-1} (x - alpha^i), coefficients from x^n (always 1) down to x^0.
.lcqc_qr_rs_generator <- function(n) {
  g <- 1L
  for (i in seq_len(n)) g <- bitwXor(c(g, 0L), c(0L, .lcqc_qr_gf_mul(g, .lcqc_qr_gf_exp[i])))
  g
}

# The n error correction codewords of one block: the remainder of data(x) * x^n divided by the generator.
.lcqc_qr_rs_ec <- function(data, n, gen = .lcqc_qr_rs_generator(n)) {
  k <- length(data)
  msg <- c(as.integer(data), integer(n))
  for (i in seq_len(k)) {
    coef <- msg[i]
    if (coef != 0L) {
      idx <- i:(i + n)
      msg[idx] <- bitwXor(msg[idx], .lcqc_qr_gf_mul(gen, coef))
    }
  }
  msg[k + seq_len(n)]
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Symbol structure
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Modules of a version left for data and error correction (all modules less the function patterns, the format
# information and, from version 7, the version information).
.lcqc_qr_raw_modules <- function(v) {
  r <- (16L * v + 128L) * v + 64L
  if (v >= 2L) {
    na <- v %/% 7L + 2L
    r <- r - ((25L * na - 10L) * na - 55L)
    if (v >= 7L) r <- r - 36L
  }
  r
}

# The block structure of a version and level: total codewords, error correction codewords per block, and the
# number of data codewords of each block (the shorter blocks first, as the standard orders them).
.lcqc_qr_blocks <- function(v, level) {
  total <- .lcqc_qr_raw_modules(v) %/% 8L
  nb <- .lcqc_qr_num_blocks[[level]][v]
  ec <- .lcqc_qr_ec_per_block[[level]][v]
  n_short <- nb - total %% nb
  short <- total %/% nb - ec
  data_len <- c(rep(short, n_short), rep(short + 1L, nb - n_short))
  list(total = total, ec = ec, n_blocks = nb, data_len = data_len, data = sum(data_len))
}

# Centre coordinates (0-based) of the alignment patterns of a version (ISO/IEC 18004 Annex E).
.lcqc_qr_align_pos <- function(v) {
  if (v == 1L) return(integer(0))
  na <- v %/% 7L + 2L
  step <- ((v * 8L + na * 3L + 5L) %/% (na * 4L - 4L)) * 2L
  c(6L, rev(4L * v + 17L - 7L - step * (0:(na - 2L))))
}

# Bits of the character count indicator.
.lcqc_qr_cc_bits <- function(mode, v) {
  i <- if (v <= 9L) 1L else if (v <= 26L) 2L else 3L
  switch(mode, numeric = c(10L, 12L, 14L)[i], alphanumeric = c(9L, 11L, 13L)[i], byte = c(8L, 16L, 16L)[i])
}

# The 15 bits of the format information (BCH(15,5), masked with 101010000010010).
.lcqc_qr_format_bits <- function(level, mask) {
  data <- bitwOr(bitwShiftL(.lcqc_qr_level_bits[[level]], 3L), as.integer(mask))
  rem <- data
  for (i in seq_len(10L)) rem <- bitwXor(bitwShiftL(rem, 1L), bitwShiftR(rem, 9L) * 0x537L)
  bitwXor(bitwOr(bitwShiftL(data, 10L), rem), 0x5412L)
}

# The 18 bits of the version information (BCH(18,6)), versions 7-40.
.lcqc_qr_version_bits <- function(v) {
  rem <- as.integer(v)
  for (i in seq_len(12L)) rem <- bitwXor(bitwShiftL(rem, 1L), bitwShiftR(rem, 11L) * 0x1F25L)
  bitwOr(bitwShiftL(as.integer(v), 12L), rem)
}

# Matrix positions (1-based row, col) of the format information bits 0-14 (bit 0 the least significant), both
# copies: the first around the top-left finder, the second split between the top-right and bottom-left finders.
.lcqc_qr_format_pos <- function(n) {
  b <- 0:14
  r1 <- c(1:6, 8L, 9L, 9L, rep(9L, 6))
  c1 <- c(rep(9L, 6), 9L, 9L, 8L, 15L - 9:14)
  r2 <- c(rep(9L, 8), n - 14L + 8:14)
  c2 <- c(n - 0:7, rep(9L, 7))
  list(bit = c(b, b), pos = cbind(c(r1, r2), c(c1, c2)))
}

# Bits of an integer, most significant first.
.lcqc_qr_int_bits <- function(value, n) {
  as.integer(bitwAnd(bitwShiftR(as.integer(value), (n - 1L):0L), 1L))
}
.lcqc_qr_ints_bits <- function(values, n) {
  if (!length(values)) return(integer(0))
  as.vector(vapply(as.integer(values), .lcqc_qr_int_bits, integer(n), n = n))
}

# The function patterns of a version: module values (0/1) and which modules are function modules. The format
# information area is reserved (filled later per mask); the version information is drawn.
.lcqc_qr_template <- function(v) {
  n <- 4L * v + 17L
  mod <- matrix(0L, n, n)
  fun <- matrix(FALSE, n, n)
  # Timing patterns (row and column 6, 0-based), dark on even positions.
  tim <- as.integer((0:(n - 1L)) %% 2L == 0L)
  mod[7L, ] <- tim
  mod[, 7L] <- tim
  fun[7L, ] <- TRUE
  fun[, 7L] <- TRUE
  # Finder patterns with their separators (clipped at the symbol edge).
  d <- -4:4
  ring <- outer(d, d, function(a, b) pmax(abs(a), abs(b)))
  fin <- matrix(as.integer(ring != 2L & ring != 4L), 9L)
  for (cc in list(c(3L, 3L), c(n - 4L, 3L), c(3L, n - 4L))) {
    rows <- cc[2] + d + 1L
    cols <- cc[1] + d + 1L
    kr <- rows >= 1L & rows <= n
    kc <- cols >= 1L & cols <= n
    mod[rows[kr], cols[kc]] <- fin[kr, kc]
    fun[rows[kr], cols[kc]] <- TRUE
  }
  # Alignment patterns, except where they would overlap a finder.
  ap <- .lcqc_qr_align_pos(v)
  na <- length(ap)
  if (na) {
    d5 <- -2:2
    ring5 <- outer(d5, d5, function(a, b) pmax(abs(a), abs(b)))
    al <- matrix(as.integer(ring5 != 1L), 5L)
    for (i in seq_len(na)) for (j in seq_len(na)) {
      if ((i == 1L && j == 1L) || (i == 1L && j == na) || (i == na && j == 1L)) next
      rows <- ap[i] + d5 + 1L
      cols <- ap[j] + d5 + 1L
      mod[rows, cols] <- al
      fun[rows, cols] <- TRUE
    }
  }
  # Format information area (reserved) and the dark module.
  fp <- .lcqc_qr_format_pos(n)
  fun[fp$pos] <- TRUE
  mod[n - 7L, 9L] <- 1L
  fun[n - 7L, 9L] <- TRUE
  # Version information (two 6 x 3 blocks).
  if (v >= 7L) {
    vb <- .lcqc_qr_version_bits(v)
    for (i in 0:17) {
      bit <- bitwAnd(bitwShiftR(vb, i), 1L)
      a <- n - 11L + i %% 3L
      b <- i %/% 3L
      mod[b + 1L, a + 1L] <- bit
      mod[a + 1L, b + 1L] <- bit
      fun[b + 1L, a + 1L] <- TRUE
      fun[a + 1L, b + 1L] <- TRUE
    }
  }
  list(mod = mod, fun = fun, n = n)
}

# Matrix positions (1-based) of the data modules in placement order: two-column strips from the right, upwards
# and downwards in turn, skipping the vertical timing column and the function modules.
.lcqc_qr_data_pos <- function(fun) {
  n <- nrow(fun)
  rows <- integer(0)
  cols <- integer(0)
  right <- n - 1L
  while (right >= 1L) {
    if (right == 6L) right <- 5L
    upward <- bitwAnd(right + 1L, 2L) == 0L
    ys <- if (upward) (n - 1L):0L else 0:(n - 1L)
    rows <- c(rows, rep(ys, each = 2L))
    cols <- c(cols, rep(c(right, right - 1L), times = n))
    right <- right - 2L
  }
  pos <- cbind(rows + 1L, cols + 1L)
  pos[!fun[pos], , drop = FALSE]
}

# Data mask k (0-7) as a logical matrix: TRUE where a module is inverted (x = column, y = row, 0-based).
.lcqc_qr_mask <- function(k, n) {
  y <- matrix(0:(n - 1L), n, n)
  x <- t(y)
  switch(k + 1L,
         (x + y) %% 2L == 0L,
         y %% 2L == 0L,
         x %% 3L == 0L,
         (x + y) %% 3L == 0L,
         (x %/% 3L + y %/% 2L) %% 2L == 0L,
         (x * y) %% 2L + (x * y) %% 3L == 0L,
         ((x * y) %% 2L + (x * y) %% 3L) %% 2L == 0L,
         ((x + y) %% 2L + (x * y) %% 3L) %% 2L == 0L)
}

# Penalty score of a symbol (0/1 matrix) by the four rules of the standard: runs of five or more modules of one
# colour (3 + run - 5), 2 x 2 blocks of one colour (3 each), the finder-like pattern 1011101 with four light modules
# on one side (40 each), and the deviation of the dark share from 50 % (10 per 5 % step).
.lcqc_qr_penalty <- function(m) {
  n <- nrow(m)
  runs <- function(v) {
    r <- rle(v)$lengths
    sum(r[r >= 5L] - 2L)
  }
  p <- 0L
  for (i in seq_len(n)) p <- p + runs(m[i, ]) + runs(m[, i])
  a <- m[-n, -n]
  p <- p + 3L * sum(a == m[-1L, -n] & a == m[-n, -1L] & a == m[-1L, -1L])
  pat1 <- c(1L, 0L, 1L, 1L, 1L, 0L, 1L, 0L, 0L, 0L, 0L)
  pat2 <- rev(pat1)
  finder_like <- function(M) {
    L <- ncol(M) - 10L
    h1 <- h2 <- matrix(TRUE, nrow(M), L)
    for (k in seq_len(11L)) {
      s <- M[, k:(k + L - 1L), drop = FALSE]
      h1 <- h1 & s == pat1[k]
      h2 <- h2 & s == pat2[k]
    }
    sum(h1) + sum(h2)
  }
  p <- p + 40L * (finder_like(m) + finder_like(t(m)))
  dark <- sum(m)
  tot <- n * n
  p + 10L * (abs(20L * dark - 10L * tot) %/% tot)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Data encoding
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# A whole number as an integer; NA for anything else (2.7, "2", NA), so that a fraction is refused rather than cut
# down (review 3 of WP4, finding 2).
.lcqc_qr_whole <- function(x) {
  if (!is.numeric(x) || length(x) != 1L || is.na(x) || !is.finite(x) || x != round(x) || abs(x) > 1e6) return(NA_integer_)
  as.integer(x)
}

# The most compact single mode that holds the whole text.
.lcqc_qr_auto_mode <- function(text) {
  if (!nzchar(text)) return("byte")
  if (grepl("^[0-9]+$", text)) return("numeric")
  cp <- utf8ToInt(text)
  if (all(cp %in% utf8ToInt(.lcqc_qr_alnum))) return("alphanumeric")
  "byte"
}

# Segment payload bits (without mode indicator and character count) and the character count.
.lcqc_qr_payload <- function(text, mode) {
  if (mode == "numeric") {
    if (!grepl("^[0-9]*$", text)) .lcqc_abort("lcqc_qr_invalid", "Numeric mode holds the digits 0-9 only.")
    d <- utf8ToInt(text) - 48L
    n <- length(d)
    full <- n %/% 3L
    g <- if (full) colSums(matrix(d[seq_len(3L * full)], 3L) * c(100L, 10L, 1L)) else integer(0)
    bits <- .lcqc_qr_ints_bits(g, 10L)
    rem <- n - 3L * full
    if (rem == 2L) bits <- c(bits, .lcqc_qr_int_bits(10L * d[n - 1L] + d[n], 7L))
    if (rem == 1L) bits <- c(bits, .lcqc_qr_int_bits(d[n], 4L))
    return(list(bits = bits, count = n))
  }
  if (mode == "alphanumeric") {
    v <- match(utf8ToInt(text), utf8ToInt(.lcqc_qr_alnum)) - 1L
    if (anyNA(v)) .lcqc_abort("lcqc_qr_invalid",
                              "Alphanumeric mode holds 0-9, A-Z (upper case), space and $ % * + - . / : only.")
    n <- length(v)
    full <- n %/% 2L
    g <- if (full) colSums(matrix(v[seq_len(2L * full)], 2L) * c(45L, 1L)) else integer(0)
    bits <- .lcqc_qr_ints_bits(g, 11L)
    if (n %% 2L) bits <- c(bits, .lcqc_qr_int_bits(v[n], 6L))
    return(list(bits = bits, count = n))
  }
  bytes <- as.integer(charToRaw(text))
  list(bits = .lcqc_qr_ints_bits(bytes, 8L), count = length(bytes))
}

# The codewords of a text: data codewords (with padding), error correction codewords by block, and the final
# interleaved sequence, with the version, level, mode and ECI used.
.lcqc_qr_codewords <- function(text, level = "M", version = NULL, mode = "auto", eci = "auto") {
  if (!is.character(text) || length(text) != 1L || is.na(text))
    .lcqc_abort("lcqc_qr_invalid", "The QR code text must be one character string.")
  text <- enc2utf8(text)
  if (!validUTF8(text)) .lcqc_abort("lcqc_qr_invalid", "The QR code text is not valid UTF-8.")
  # (an empty text makes a symbol readers refuse; a level is one letter, any case; review 3 of WP4, findings 1 and 3)
  if (!nzchar(text)) .lcqc_abort("lcqc_qr_invalid", "The QR code text is empty.")
  level <- if (is.character(level) && length(level) == 1L && !is.na(level)) toupper(trimws(level)) else NA_character_
  if (!(level %in% c("L", "M", "Q", "H")))
    .lcqc_abort("lcqc_qr_invalid", "The QR code error correction level must be one of L, M, Q and H.")
  mode <- match.arg(mode, c("auto", "numeric", "alphanumeric", "byte"))
  eci <- match.arg(eci, c("auto", "utf8", "none"))
  if (mode == "auto") mode <- .lcqc_qr_auto_mode(text)
  pl <- .lcqc_qr_payload(text, mode)
  use_eci <- mode == "byte" && (eci == "utf8" || (eci == "auto" && any(charToRaw(text) > as.raw(127L))))
  head <- if (use_eci) c(.lcqc_qr_int_bits(.lcqc_qr_mode_bits[["eci"]], 4L), .lcqc_qr_int_bits(26L, 8L)) else integer(0)
  need <- function(v) length(head) + 4L + .lcqc_qr_cc_bits(mode, v) + length(pl$bits)
  fits <- function(v) need(v) <= 8L * .lcqc_qr_blocks(v, level)$data &&
    pl$count < 2^.lcqc_qr_cc_bits(mode, v)
  if (is.null(version)) {
    ok <- which(vapply(1:40, fits, logical(1)))
    if (!length(ok)) .lcqc_abort("lcqc_qr_too_long", paste0(
      "The text is too long for a QR code at error correction level ", level, " (", pl$count,
      if (mode == "byte") " bytes" else " characters", ")."), level = level, count = pl$count)
    v <- ok[1L]
  } else {
    v <- .lcqc_qr_whole(version)
    if (length(v) != 1L || is.na(v) || v < 1L || v > 40L)
      .lcqc_abort("lcqc_qr_invalid", "The QR code version must be a whole number from 1 to 40.")
    if (!fits(v)) .lcqc_abort("lcqc_qr_too_long", paste0("The text does not fit in a version ", v,
                                                          "-", level, " QR code."), level = level, count = pl$count)
  }
  bl <- .lcqc_qr_blocks(v, level)
  cap <- 8L * bl$data
  bits <- c(head, .lcqc_qr_int_bits(.lcqc_qr_mode_bits[[mode]], 4L),
            .lcqc_qr_int_bits(pl$count, .lcqc_qr_cc_bits(mode, v)), pl$bits)
  bits <- c(bits, integer(min(4L, cap - length(bits))))
  bits <- c(bits, integer((8L - length(bits) %% 8L) %% 8L))
  data <- as.integer(colSums(matrix(bits, 8L) * c(128L, 64L, 32L, 16L, 8L, 4L, 2L, 1L)))
  data <- c(data, rep_len(c(236L, 17L), bl$data - length(data)))
  ends <- cumsum(bl$data_len)
  blocks <- lapply(seq_len(bl$n_blocks), function(i) data[(ends[i] - bl$data_len[i] + 1L):ends[i]])
  gen <- .lcqc_qr_rs_generator(bl$ec)
  ecb <- lapply(blocks, .lcqc_qr_rs_ec, n = bl$ec, gen = gen)
  w <- max(bl$data_len)
  dm <- do.call(rbind, lapply(blocks, function(b) c(b, rep(NA_integer_, w - length(b)))))
  di <- as.vector(dm)
  final <- c(di[!is.na(di)], as.vector(do.call(rbind, ecb)))
  list(version = v, level = level, mode = mode, eci = use_eci, count = pl$count, data = data,
       blocks = blocks, ec = ecb, codewords = final)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# The symbol
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Encode a text as a QR code.
#   text     one character string (UTF-8; other encodings are converted).
#   level    error correction level: "M" (default, about 15 % of the codewords restorable), "L", "Q" or "H".
#   version  NULL (the smallest version that holds the text) or 1-40.
#   mode     "auto" (numeric, alphanumeric or byte, the most compact that holds the whole text) or one of these.
#   eci      "auto" (ECI 26 = UTF-8 before byte data with non-ASCII characters), "utf8" (always in byte mode) or
#            "none" (never; most readers then still guess UTF-8).
#   mask     NULL (the mask with the lowest penalty) or 0-7.
#   quiet    width of the light quiet zone in modules (the standard asks for 4).
# Returns a square logical matrix, TRUE = dark, row 1 at the top, quiet zone included, with the attributes
# "version", "level", "mask", "mode" and "eci".
.lcqc_qr <- function(text, level = "M", version = NULL, mode = "auto", eci = "auto", mask = NULL, quiet = 4L) {
  cw <- .lcqc_qr_codewords(text, level = level, version = version, mode = mode, eci = eci)
  tp <- .lcqc_qr_template(cw$version)
  n <- tp$n
  pos <- .lcqc_qr_data_pos(tp$fun)
  bits <- .lcqc_qr_ints_bits(cw$codewords, 8L)
  base <- tp$mod
  base[pos[seq_along(bits), , drop = FALSE]] <- bits
  fp <- .lcqc_qr_format_pos(n)
  build <- function(k) {
    m <- base
    flip <- .lcqc_qr_mask(k, n) & !tp$fun
    m[flip] <- 1L - m[flip]
    fb <- .lcqc_qr_format_bits(cw$level, k)
    m[fp$pos] <- bitwAnd(bitwShiftR(fb, fp$bit), 1L)
    m
  }
  if (is.null(mask)) {
    cand <- lapply(0:7, build)
    pen <- vapply(cand, .lcqc_qr_penalty, numeric(1))
    k <- which.min(pen) - 1L
    m <- cand[[k + 1L]]
  } else {
    k <- .lcqc_qr_whole(mask)
    if (length(k) != 1L || is.na(k) || k < 0L || k > 7L)
      .lcqc_abort("lcqc_qr_invalid", "The QR code mask must be a whole number from 0 to 7.")
    m <- build(k)
  }
  q <- .lcqc_qr_whole(quiet)
  if (length(q) != 1L || is.na(q) || q < 0L) .lcqc_abort("lcqc_qr_invalid", "The quiet zone must be 0 or more modules.")
  out <- matrix(FALSE, n + 2L * q, n + 2L * q)
  out[q + seq_len(n), q + seq_len(n)] <- m == 1L
  structure(out, version = cw$version, level = cw$level, mask = k, mode = cw$mode, eci = cw$eci)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Drawing
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# The dark modules of a matrix as few rectangles: runs along each row, runs of equal extent in consecutive rows
# merged. Returns columns x0, x1 (columns, 0-based edges) and y0, y1 (rows from the top, 0-based edges).
.lcqc_qr_rects <- function(m) {
  n <- nrow(m)
  runs <- lapply(seq_len(n), function(i) {
    r <- rle(m[i, ])
    e <- cumsum(r$lengths)
    s <- e - r$lengths
    k <- r$values
    if (!any(k)) return(NULL)
    cbind(row = i, s = s[k], e = e[k])
  })
  r <- do.call(rbind, runs)
  if (is.null(r)) return(data.frame(x0 = numeric(0), x1 = numeric(0), y0 = numeric(0), y1 = numeric(0)))
  r <- r[order(r[, "s"], r[, "e"], r[, "row"]), , drop = FALSE]
  k <- nrow(r)
  new <- c(TRUE, r[-1L, "s"] != r[-k, "s"] | r[-1L, "e"] != r[-k, "e"] | r[-1L, "row"] != r[-k, "row"] + 1L)
  last <- c(which(new)[-1L] - 1L, k)
  data.frame(x0 = r[new, "s"], x1 = r[new, "e"], y0 = r[new, "row"] - 1L, y1 = r[last, "row"])
}

# A grid grob of a QR matrix (from .lcqc_qr): the dark modules as one path (non-zero winding, so abutting modules
# fill as one area with no anti-aliasing seams) over a background square the size of the whole matrix (quiet zone
# included).
#   m        the logical matrix.
#   x, y     position (units, or numbers taken as npc); just the justification, as in grid::viewport().
#   size     side of the square, quiet zone included (a unit; default the whole square of the viewport).
#   col, bg  colours of the dark modules and of the background (NA: no background, the page shows through).
.lcqc_qr_grob <- function(m, x = 0.5, y = 0.5, size = grid::unit(1, "snpc"), just = "centre",
                          col = "black", bg = "white", name = NULL) {
  if (!is.matrix(m) || !is.logical(m) || nrow(m) != ncol(m) || anyNA(m))
    .lcqc_abort("lcqc_qr_invalid", "A QR code matrix must be a square logical matrix without missing values.")
  if (!grid::is.unit(x)) x <- grid::unit(x, "npc")
  if (!grid::is.unit(y)) y <- grid::unit(y, "npc")
  if (!grid::is.unit(size)) size <- grid::unit(size, "npc")
  n <- nrow(m)
  vp <- grid::viewport(x = x, y = y, width = size, height = size, just = just,
                       xscale = c(0, n), yscale = c(n, 0), name = "lcqc_qr_vp")
  kids <- list()
  if (!is.na(bg)) kids$bg <- grid::rectGrob(gp = grid::gpar(fill = bg, col = NA), name = "bg")
  r <- .lcqc_qr_rects(m)
  if (nrow(r)) {
    kids$modules <- grid::pathGrob(x = as.vector(rbind(r$x0, r$x1, r$x1, r$x0)),
                                   y = as.vector(rbind(r$y0, r$y0, r$y1, r$y1)),
                                   id = rep(seq_len(nrow(r)), each = 4L), rule = "winding",
                                   default.units = "native", gp = grid::gpar(fill = col, col = NA), name = "modules")
  }
  grid::gTree(children = do.call(grid::gList, unname(kids)), vp = vp, name = name, cl = "lcqc_qr")
}
