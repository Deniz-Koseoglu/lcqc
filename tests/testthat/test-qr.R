# R/qr.R: the QR code encoder (Phase 3 WP4, spec section 5.7, Q3). The codewords are checked bit for bit against
# the worked examples of ISO/IEC 18004 (Annex I: "01234567", 1-M) and the "HELLO WORLD" 1-Q example; the tables
# against the standard's capacity, format and version tables typed in here; whole symbols with a reference decoder
# written in this file (GF(256) by shift-and-add, the format and version words from the standard's lists, the
# reading order and data masks after the standard's text, Reed-Solomon checked by syndromes), so that a symbol must
# read back to the same text. No external QR decoder was available on the development PC (none installed).

# ---- reference decoder ---------------------------------------------------------------------------------------

# GF(256) product table by shift-and-add with x^8 + x^4 + x^3 + x^2 + 1 (independent of the encoder's log tables).
qr_ref_mul <- local({
  tab <- matrix(0L, 256L, 256L)
  for (b in 0:255) {
    p <- integer(256L)
    a <- 0:255
    bb <- b
    while (bb > 0L) {
      if (bitwAnd(bb, 1L)) p <- bitwXor(p, a)
      a <- bitwShiftL(a, 1L)
      hi <- a > 255L
      a[hi] <- bitwXor(a[hi], 285L)
      bb <- bitwShiftR(bb, 1L)
    }
    tab[, b + 1L] <- p
  }
  tab
})
qr_ref_gmul <- function(a, b) qr_ref_mul[cbind(a + 1L, b + 1L)]

# TRUE when a block (data then error correction codewords) is a Reed-Solomon codeword: zero syndromes at alpha^0 ..
# alpha^(nec - 1).
qr_ref_rs_ok <- function(cw, nec) {
  x <- 1L
  for (i in seq_len(nec)) {
    s <- 0L
    for (c in cw) s <- bitwXor(qr_ref_gmul(s, x), c)
    if (s != 0L) return(FALSE)
    x <- qr_ref_gmul(x, 2L)
  }
  TRUE
}

# The 32 masked format words, indexed by (level bits << 3 | mask) (ISO/IEC 18004 Table C.1).
qr_ref_format <- c(0x5412, 0x5125, 0x5E7C, 0x5B4B, 0x45F9, 0x40CE, 0x4F97, 0x4AA0,
                   0x77C4, 0x72F3, 0x7DAA, 0x789D, 0x662F, 0x6318, 0x6C41, 0x6976,
                   0x1689, 0x13BE, 0x1CE7, 0x19D0, 0x0762, 0x0255, 0x0D0C, 0x083B,
                   0x355F, 0x3068, 0x3F31, 0x3A06, 0x24B4, 0x2183, 0x2EDA, 0x2BED)
qr_ref_format_level <- c("M", "L", "H", "Q")
# The version information words of versions 7-40 (ISO/IEC 18004 Table D.1).
qr_ref_version <- c(0x07C94, 0x085BC, 0x09A99, 0x0A4D3, 0x0BBF6, 0x0C762, 0x0D847, 0x0E60D, 0x0F928, 0x10B78,
                    0x1145D, 0x12A17, 0x13532, 0x149A6, 0x15683, 0x168C9, 0x177EC, 0x18EC4, 0x191E1, 0x1AFAB,
                    0x1B08E, 0x1CC1A, 0x1D33F, 0x1ED75, 0x1F250, 0x209D5, 0x216F0, 0x228BA, 0x2379F, 0x24B0B,
                    0x2542E, 0x26A64, 0x27541, 0x28C69)

# Decode a QR matrix (TRUE = dark, any quiet zone). Returns the text and what was read, or fails an expectation.
qr_ref_decode <- function(m) {
  rr <- which(rowSums(m) > 0)
  cc <- which(colSums(m) > 0)
  s <- m[min(rr):max(rr), min(cc):max(cc)]
  n <- nrow(s)
  stopifnot(n == ncol(s), (n - 17L) %% 4L == 0L)
  v <- (n - 17L) %/% 4L
  g <- function(x, y) as.integer(s[y + 1L, x + 1L])           # x = column, y = row, 0-based
  add <- function(f, b) bitwOr(bitwShiftL(f, 1L), b)
  f1 <- 0L
  for (x in 0:5) f1 <- add(f1, g(x, 8L))
  f1 <- add(f1, g(7L, 8L)); f1 <- add(f1, g(8L, 8L)); f1 <- add(f1, g(8L, 7L))
  for (y in 5:0) f1 <- add(f1, g(8L, y))
  f2 <- 0L
  for (y in (n - 1L):(n - 7L)) f2 <- add(f2, g(8L, y))
  for (x in (n - 8L):(n - 1L)) f2 <- add(f2, g(x, 8L))
  if (f1 != f2) stop("the two format information copies differ")
  fi <- match(f1, qr_ref_format) - 1L
  if (is.na(fi)) stop("not a valid format information word")
  level <- qr_ref_format_level[bitwShiftR(fi, 3L) + 1L]
  mask <- bitwAnd(fi, 7L)
  if (g(8L, n - 8L) != 1L) stop("no dark module")
  if (v >= 7L) {
    v1 <- 0L
    for (y in 5:0) for (x in (n - 9L):(n - 11L)) v1 <- add(v1, g(x, y))
    v2 <- 0L
    for (x in 5:0) for (y in (n - 9L):(n - 11L)) v2 <- add(v2, g(x, y))
    if (v1 != v2 || v1 != qr_ref_version[v - 6L]) stop("version information does not match the size")
  }
  # Function modules.
  fun <- matrix(FALSE, n, n)
  fun[1:9, 1:9] <- TRUE
  fun[1:9, (n - 7L):n] <- TRUE
  fun[(n - 7L):n, 1:9] <- TRUE
  ap <- lcqc:::.lcqc_qr_align_pos(v)
  for (a in ap) for (b in ap) {
    blk <- cbind(rep(a + (-2:2) + 1L, 5L), rep(b + (-2:2) + 1L, each = 5L))
    if (!any(fun[blk])) fun[blk] <- TRUE                       # not over a finder
  }
  fun[7L, ] <- TRUE
  fun[, 7L] <- TRUE
  if (v >= 7L) {
    fun[1:6, (n - 10L):(n - 8L)] <- TRUE
    fun[(n - 10L):(n - 8L), 1:6] <- TRUE
  }
  # Unmask (i = row, j = column).
  i <- row(s) - 1L
  j <- col(s) - 1L
  inv <- switch(mask + 1L,
                (i + j) %% 2L == 0L, i %% 2L == 0L, j %% 3L == 0L, (i + j) %% 3L == 0L,
                (i %/% 2L + j %/% 3L) %% 2L == 0L, (i * j) %% 2L + (i * j) %% 3L == 0L,
                ((i * j) %% 2L + (i * j) %% 3L) %% 2L == 0L, ((i + j) %% 2L + (i * j) %% 3L) %% 2L == 0L)
  d <- s
  d[inv & !fun] <- !d[inv & !fun]
  # Read the bits: two-column strips from the right, up and down in turn, column 6 skipped.
  bits <- integer(n * n)
  nbits <- 0L
  up <- TRUE
  jj <- n - 1L
  while (jj > 0L) {
    if (jj == 6L) jj <- 5L
    for (k in 0:(n - 1L)) {
      ii <- if (up) n - 1L - k else k
      for (c2 in 0:1) if (!fun[ii + 1L, jj - c2 + 1L]) {
        nbits <- nbits + 1L
        bits[nbits] <- as.integer(d[ii + 1L, jj - c2 + 1L])
      }
    }
    up <- !up
    jj <- jj - 2L
  }
  bits <- bits[seq_len(nbits)]
  bl <- lcqc:::.lcqc_qr_blocks(v, level)
  bits <- bits[seq_len(8L * bl$total)]
  cw <- as.integer(colSums(matrix(bits, 8L) * 2L^(7:0)))
  # De-interleave and check every block.
  nb <- bl$n_blocks
  blocks <- vector("list", nb)
  p <- 0L
  for (k in seq_len(max(bl$data_len))) for (b in seq_len(nb)) if (bl$data_len[b] >= k) {
    p <- p + 1L
    blocks[[b]] <- c(blocks[[b]], cw[p])
  }
  data <- unlist(blocks)
  ecs <- vector("list", nb)
  for (k in seq_len(bl$ec)) for (b in seq_len(nb)) {
    p <- p + 1L
    ecs[[b]] <- c(ecs[[b]], cw[p])
  }
  for (b in seq_len(nb)) if (!qr_ref_rs_ok(c(blocks[[b]], ecs[[b]]), bl$ec)) stop("Reed-Solomon check failed")
  # Parse the segments.
  db <- as.vector(vapply(data, function(x) as.integer(bitwAnd(bitwShiftR(x, 7:0), 1L)), integer(8)))
  pos <- 0L
  rd <- function(k) {
    val <- sum(db[pos + seq_len(k)] * 2^((k - 1L):0))
    pos <<- pos + k
    as.integer(val)
  }
  cls <- if (v <= 9L) 1L else if (v <= 26L) 2L else 3L
  out <- raw(0)
  eci <- NA_integer_
  modes <- character(0)
  an <- strsplit("0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ $%*+-./:", "")[[1]]
  while (length(db) - pos >= 4L) {
    md <- rd(4L)
    if (md == 0L) break
    if (md == 7L) {
      eci <- rd(8L)
      next
    }
    if (md == 1L) {
      modes <- c(modes, "numeric")
      cnt <- rd(c(10L, 12L, 14L)[cls])
      dg <- character(0)
      while (cnt >= 3L) { dg <- c(dg, sprintf("%03d", rd(10L))); cnt <- cnt - 3L }
      if (cnt == 2L) dg <- c(dg, sprintf("%02d", rd(7L)))
      if (cnt == 1L) dg <- c(dg, sprintf("%01d", rd(4L)))
      out <- c(out, charToRaw(paste(dg, collapse = "")))
    } else if (md == 2L) {
      modes <- c(modes, "alphanumeric")
      cnt <- rd(c(9L, 11L, 13L)[cls])
      ch <- character(0)
      while (cnt >= 2L) { x <- rd(11L); ch <- c(ch, an[x %/% 45L + 1L], an[x %% 45L + 1L]); cnt <- cnt - 2L }
      if (cnt == 1L) ch <- c(ch, an[rd(6L) + 1L])
      out <- c(out, charToRaw(paste(ch, collapse = "")))
    } else if (md == 4L) {
      modes <- c(modes, "byte")
      cnt <- rd(c(8L, 16L, 16L)[cls])
      out <- c(out, as.raw(vapply(seq_len(cnt), function(z) rd(8L), integer(1))))
    } else stop("unknown mode ", md)
  }
  # After the terminator: zero bits to the byte boundary, then 236/17 pad codewords.
  rest_start <- (pos + 7L) %/% 8L
  if (rest_start < length(data)) {
    padc <- data[(rest_start + 1L):length(data)]
    if (!identical(padc, rep_len(c(236L, 17L), length(padc)))) stop("bad pad codewords")
  }
  txt <- rawToChar(out)
  Encoding(txt) <- "UTF-8"
  list(text = txt, version = v, level = level, mask = mask, eci = eci, modes = modes, data = data)
}

qr_text <- function(m) qr_ref_decode(m)$text

# ---- tests -----------------------------------------------------------------------------------------------------

test_that("GF(256) and the Reed-Solomon generator agree with the standard", {
  for (a in c(0L, 1L, 2L, 87L, 128L, 255L)) {
    expect_identical(lcqc:::.lcqc_qr_gf_mul(a, 0:255), qr_ref_mul[a + 1L, ])
  }
  # Generator of degree 10 (ISO/IEC 18004 Annex A) as powers of alpha.
  g <- lcqc:::.lcqc_qr_rs_generator(10L)
  expect_identical(lcqc:::.lcqc_qr_gf_log[g], c(0L, 251L, 67L, 46L, 61L, 118L, 70L, 64L, 94L, 32L, 45L))
  for (k in c(7L, 13L, 22L, 30L)) {
    dat <- as.integer((seq_len(40L) * 37L) %% 256L)
    expect_true(qr_ref_rs_ok(c(dat, lcqc:::.lcqc_qr_rs_ec(dat, k)), k))
  }
})

test_that("the ISO/IEC 18004 Annex I example (01234567, 1-M) is encoded bit for bit", {
  cw <- lcqc:::.lcqc_qr_codewords("01234567", "M")
  expect_identical(cw$version, 1L)
  expect_identical(cw$mode, "numeric")
  bits <- function(x) paste(vapply(x, function(z) paste(rev(as.integer(intToBits(z))[1:8]), collapse = ""), ""),
                            collapse = " ")
  expect_identical(bits(cw$data), paste(
    "00010000 00100000 00001100 01010110 01100001 10000000 11101100 00010001",
    "11101100 00010001 11101100 00010001 11101100 00010001 11101100 00010001"))
  expect_identical(bits(cw$ec[[1]]),
                   "10100101 00100100 11010100 11000001 11101101 00110110 11000111 10000111 00101100 01010101")
  expect_identical(cw$codewords, c(cw$data, cw$ec[[1]]))
  m <- lcqc:::.lcqc_qr("01234567")
  expect_identical(dim(m), c(29L, 29L))
  r <- qr_ref_decode(m)
  expect_identical(r$text, "01234567")
  expect_identical(c(r$version, r$level, r$mask, r$modes), c("1", "M", as.character(attr(m, "mask")), "numeric"))
  # Every one of the eight masks gives a readable symbol with its own format word.
  for (k in 0:7) {
    mk <- lcqc:::.lcqc_qr("01234567", mask = k)
    rk <- qr_ref_decode(mk)
    expect_identical(c(rk$text, rk$mask), c("01234567", as.character(k)))
  }
})

test_that("the HELLO WORLD 1-Q example (alphanumeric) gives the published codewords", {
  cw <- lcqc:::.lcqc_qr_codewords("HELLO WORLD", "Q")
  expect_identical(c(cw$version, cw$mode), c("1", "alphanumeric"))
  expect_identical(cw$data, c(32L, 91L, 11L, 120L, 209L, 114L, 220L, 77L, 67L, 64L, 236L, 17L, 236L))
  expect_identical(cw$ec[[1]], c(168L, 72L, 22L, 82L, 217L, 54L, 156L, 0L, 46L, 15L, 180L, 122L, 16L))
  expect_identical(qr_text(lcqc:::.lcqc_qr("HELLO WORLD", level = "Q")), "HELLO WORLD")
})

test_that("the version tables match the standard (codewords, data capacity, alignment, format, version)", {
  total <- c(26, 44, 70, 100, 134, 172, 196, 242, 292, 346, 404, 466, 532, 581, 655, 733, 815, 901, 991, 1085,
             1156, 1258, 1364, 1474, 1588, 1706, 1828, 1921, 2051, 2185, 2323, 2465, 2611, 2761, 2876, 3034, 3196,
             3362, 3532, 3706)
  data <- list(
    L = c(19, 34, 55, 80, 108, 136, 156, 194, 232, 274, 324, 370, 428, 461, 523, 589, 647, 721, 795, 861, 932,
          1006, 1094, 1174, 1276, 1370, 1468, 1531, 1631, 1735, 1843, 1955, 2071, 2191, 2306, 2434, 2566, 2702,
          2812, 2956),
    M = c(16, 28, 44, 64, 86, 108, 124, 154, 182, 216, 254, 290, 334, 365, 415, 453, 507, 563, 627, 669, 714, 782,
          860, 914, 1000, 1062, 1128, 1193, 1267, 1373, 1455, 1541, 1631, 1725, 1812, 1914, 1992, 2102, 2216, 2334),
    Q = c(13, 22, 34, 48, 62, 76, 88, 110, 132, 154, 180, 206, 244, 261, 295, 325, 367, 397, 445, 485, 512, 568,
          614, 664, 718, 754, 808, 871, 911, 985, 1033, 1115, 1171, 1231, 1286, 1354, 1426, 1502, 1582, 1666),
    H = c(9, 16, 26, 36, 46, 60, 66, 86, 100, 122, 140, 158, 180, 197, 223, 253, 283, 313, 341, 385, 406, 442, 464,
          514, 538, 596, 628, 661, 701, 745, 793, 845, 901, 961, 986, 1054, 1096, 1142, 1222, 1276))
  for (lv in names(data)) {
    b <- lapply(1:40, function(v) lcqc:::.lcqc_qr_blocks(v, lv))
    expect_identical(vapply(b, `[[`, integer(1), "total"), as.integer(total), label = paste("total", lv))
    expect_identical(vapply(b, `[[`, integer(1), "data"), as.integer(data[[lv]]), label = paste("data", lv))
    for (x in b) expect_true(max(x$data_len) - min(x$data_len) <= 1L && x$data + x$ec * x$n_blocks == x$total)
  }
  # Two-group example of the standard: 5-Q = 2 blocks of 15 and 2 of 16 data codewords, 18 EC codewords each.
  b5 <- lcqc:::.lcqc_qr_blocks(5L, "Q")
  expect_identical(c(b5$data_len, b5$ec), c(15L, 15L, 16L, 16L, 18L))
  ap <- function(v) lcqc:::.lcqc_qr_align_pos(v)
  expect_identical(ap(1L), integer(0))
  expect_identical(ap(2L), c(6L, 18L))
  expect_identical(ap(7L), c(6L, 22L, 38L))
  expect_identical(ap(14L), c(6L, 26L, 46L, 66L))
  expect_identical(ap(15L), c(6L, 26L, 48L, 70L))
  expect_identical(ap(22L), c(6L, 26L, 50L, 74L, 98L))
  expect_identical(ap(32L), c(6L, 34L, 60L, 86L, 112L, 138L))
  expect_identical(ap(36L), c(6L, 24L, 50L, 76L, 102L, 128L, 154L))
  expect_identical(ap(40L), c(6L, 30L, 58L, 86L, 114L, 142L, 170L))
  fmt <- vapply(0:31, function(i) lcqc:::.lcqc_qr_format_bits(qr_ref_format_level[i %/% 8L + 1L], i %% 8L), 1L)
  expect_identical(fmt, as.integer(qr_ref_format))
  expect_identical(vapply(7:40, lcqc:::.lcqc_qr_version_bits, 1L), as.integer(qr_ref_version))
})

test_that("capacity limits: the largest text fits, one more character moves up a version or is refused", {
  ver <- function(...) attr(lcqc:::.lcqc_qr(...), "version")
  expect_identical(ver(strrep("7", 34)), 1L)
  expect_identical(ver(strrep("7", 35)), 2L)
  expect_identical(ver(strrep("A", 20)), 1L)
  expect_identical(ver(strrep("A", 21)), 2L)
  expect_identical(ver(strrep("a", 14)), 1L)
  expect_identical(ver(strrep("a", 15)), 2L)
  expect_identical(ver(strrep("a", 213)), 10L)                 # spec 5.7: versions 1-10 hold 213 bytes at M
  expect_identical(ver(strrep("a", 214)), 11L)
  big <- list(list(strrep("1", 7089), "L"), list(strrep("Z", 4296), "L"), list(strrep("z", 2953), "L"),
              list(strrep("z", 1273), "H"))
  for (x in big) {
    expect_identical(ver(x[[1]], level = x[[2]]), 40L)
    expect_error(lcqc:::.lcqc_qr(paste0(x[[1]], substr(x[[1]], 1, 1)), level = x[[2]]), class = "lcqc_qr_too_long")
  }
  m <- lcqc:::.lcqc_qr(strrep("z", 2953), level = "L")
  expect_identical(dim(m), c(185L, 185L))
  expect_identical(qr_text(m), strrep("z", 2953))
  expect_error(lcqc:::.lcqc_qr(strrep("a", 30), version = 1L), class = "lcqc_qr_too_long")
})

test_that("a 300-byte lookup URL is encoded at level M and reads back", {
  url <- paste0("https://qc.example.com/coa?pn=PN-0001&sn=", strrep("x", 300 - 41 - 13), "&lot=L2026-01")
  expect_identical(nchar(url, "bytes"), 300L)
  m <- lcqc:::.lcqc_qr(url)
  expect_identical(attr(m, "version"), 13L)
  r <- qr_ref_decode(m)
  expect_identical(r$text, url)
  expect_identical(c(r$level, r$modes), c("M", "byte"))
  expect_true(is.na(r$eci))                                     # ASCII: no ECI
})

test_that("UTF-8 text (Cyrillic, Turkish letters) is byte mode with ECI 26 and reads back", {
  ru <- "\u041a\u043e\u043b\u043e\u043d\u043a\u0430 C18 \u2116 0001, \u043f\u0430\u0440\u0442\u0438\u044f 7"
  tr <- "\u0130stanbul \u015fi\u015fe \u00e7\u0131kt\u0131 \u011f\u00fc\u00f6 \u0130\u0131\u015e\u011e\u00dc\u00d6\u00c7"
  for (s in c(ru, tr)) {
    m <- lcqc:::.lcqc_qr(s)
    expect_true(attr(m, "eci"))
    r <- qr_ref_decode(m)
    expect_identical(r$eci, 26L)
    expect_identical(r$modes, "byte")
    expect_identical(r$text, enc2utf8(s))
    expect_identical(charToRaw(r$text), charToRaw(enc2utf8(s)))
  }
  r <- qr_ref_decode(lcqc:::.lcqc_qr(tr, eci = "none"))
  expect_true(is.na(r$eci))
  expect_identical(r$text, enc2utf8(tr))
  expect_identical(qr_ref_decode(lcqc:::.lcqc_qr("abc", eci = "utf8"))$eci, 26L)
  # A latin1-marked string is converted to UTF-8 first.
  l1 <- iconv("\u00e7\u00f6\u00fc", "UTF-8", "latin1")
  expect_identical(qr_text(lcqc:::.lcqc_qr(l1)), "\u00e7\u00f6\u00fc")
})

test_that("modes, levels and versions all read back; the mask is the one with the lowest penalty", {
  cases <- list(list("3141592653589793238462643383279", "numeric"), list("LCQC-2026 $%*+-./:", "alphanumeric"),
                list("https://www.example.com/coa?pn=C18-250&sn=12345", "byte"))
  for (x in cases) for (lv in c("L", "M", "Q", "H")) {
    m <- lcqc:::.lcqc_qr(x[[1]], level = lv)
    expect_identical(attr(m, "mode"), x[[2]])
    r <- qr_ref_decode(m)
    expect_identical(c(r$text, r$level), c(x[[1]], lv))
  }
  for (v in c(2L, 6L, 7L, 9L, 10L, 26L, 27L, 33L)) {
    m <- lcqc:::.lcqc_qr("C18 0001", version = v, level = "H")
    expect_identical(attr(m, "version"), v)
    expect_identical(dim(m), rep(4L * v + 17L + 8L, 2))
    expect_identical(qr_ref_decode(m)$text, "C18 0001")
  }
  expect_identical(qr_ref_decode(lcqc:::.lcqc_qr("12345", mode = "byte"))$modes, "byte")
  # Lowest penalty wins.
  txt <- "https://www.example.com/coa?sn=0042"
  pen <- vapply(0:7, function(k) {
    mk <- lcqc:::.lcqc_qr(txt, mask = k, quiet = 0L)
    lcqc:::.lcqc_qr_penalty(mk * 1L)
  }, numeric(1))
  expect_identical(attr(lcqc:::.lcqc_qr(txt), "mask"), which.min(pen) - 1L)
})

test_that("function patterns, quiet zone and the known 1-M symbol are where the standard puts them", {
  m <- lcqc:::.lcqc_qr("01234567", quiet = 4L)
  expect_false(any(m[1:4, ]) || any(m[26:29, ]) || any(m[, 1:4]) || any(m[, 26:29]))
  s <- m[5:25, 5:25]
  finder <- matrix(c(rep(TRUE, 7), c(TRUE, rep(FALSE, 5), TRUE), rep(c(TRUE, FALSE, TRUE, TRUE, TRUE, FALSE, TRUE), 3),
                     c(TRUE, rep(FALSE, 5), TRUE), rep(TRUE, 7)), 7, byrow = TRUE)
  expect_identical(s[1:7, 1:7], finder)
  expect_identical(s[1:7, 15:21], finder)
  expect_identical(s[15:21, 1:7], finder)
  expect_false(any(s[8, 1:8]) || any(s[1:8, 8]) || any(s[8, 14:21]) || any(s[14:21, 8]))
  expect_identical(s[7, 9:13], c(TRUE, FALSE, TRUE, FALSE, TRUE))
  expect_identical(s[9:13, 7], c(TRUE, FALSE, TRUE, FALSE, TRUE))
  expect_true(s[14, 9])                                         # the dark module
  # The whole 1-M symbol of "01234567" with mask 2 (a regression reference; it reads back with the decoder above).
  ref <- c("#######..#.##.#######", "#.....#..####.#.....#", "#.###.#.#.....#.###.#", "#.###.#.##....#.###.#",
           "#.###.#.#.###.#.###.#", "#.....#.#...#.#.....#", "#######.#.#.#.#######", "........#..##........",
           "#.#####..#..#.#####..", "...#.#.##.#.#..#.##..", "..#...##.#.#.#..#####", "....#....#.....####..",
           "...######..#.#..#....", "........#.#####..##..", "#######..##.#.##.....", "#.....#.#.#####...#.#",
           "#.###.#.#...#..#.##..", "#.###.#.##..#..#.....", "#.###.#.#.##.#..#.#..", "#.....#........##.##.",
           "#######.####.#..#.#..")
  m2 <- lcqc:::.lcqc_qr("01234567", mask = 2L, quiet = 0L)
  got <- apply(m2, 1, function(r) paste(ifelse(r, "#", "."), collapse = ""))
  expect_identical(got, ref)
  expect_identical(qr_text(m2), "01234567")
})

test_that("version information blocks of version 7 and higher are placed and read", {
  for (v in c(7L, 21L, 40L)) {
    m <- lcqc:::.lcqc_qr("LCQC", version = v, quiet = 0L)
    expect_identical(qr_ref_decode(m)$version, v)
  }
})

test_that("bad input is refused with classed errors", {
  expect_error(lcqc:::.lcqc_qr(NA_character_), class = "lcqc_qr_invalid")
  expect_error(lcqc:::.lcqc_qr(c("a", "b")), class = "lcqc_qr_invalid")
  expect_error(lcqc:::.lcqc_qr(12), class = "lcqc_qr_invalid")
  expect_error(lcqc:::.lcqc_qr("12a", mode = "numeric"), class = "lcqc_qr_invalid")
  expect_error(lcqc:::.lcqc_qr("abc", mode = "alphanumeric"), class = "lcqc_qr_invalid")
  expect_error(lcqc:::.lcqc_qr("abc", version = 41), class = "lcqc_qr_invalid")
  expect_error(lcqc:::.lcqc_qr("abc", mask = 8), class = "lcqc_qr_invalid")
  expect_error(lcqc:::.lcqc_qr("abc", quiet = -1), class = "lcqc_qr_invalid")
  expect_error(lcqc:::.lcqc_qr("abc", level = "X"), class = "lcqc_qr_invalid")
  expect_error(lcqc:::.lcqc_qr_grob(matrix(1, 3, 3)), class = "lcqc_qr_invalid")
  # review 3 of WP4: an empty text (readers refuse the symbol), fractions cut down silently, a level in lower case or
  # several levels with a plain error
  expect_error(lcqc:::.lcqc_qr(""), class = "lcqc_qr_invalid")
  expect_error(lcqc:::.lcqc_qr_codewords(""), class = "lcqc_qr_invalid")
  expect_error(lcqc:::.lcqc_qr("A", version = 2.7), class = "lcqc_qr_invalid")
  expect_error(lcqc:::.lcqc_qr("A", mask = 2.5), class = "lcqc_qr_invalid")
  expect_error(lcqc:::.lcqc_qr("A", quiet = 1.9), class = "lcqc_qr_invalid")
  expect_error(lcqc:::.lcqc_qr("A", version = "2"), class = "lcqc_qr_invalid")
  expect_error(lcqc:::.lcqc_qr("A", level = c("L", "H")), class = "lcqc_qr_invalid")
  expect_error(lcqc:::.lcqc_qr("A", level = NA_character_), class = "lcqc_qr_invalid")
  expect_identical(attr(lcqc:::.lcqc_qr("A", level = "m"), "level"), "M")
  expect_identical(attr(lcqc:::.lcqc_qr("A", level = " h "), "level"), "H")
  expect_identical(attr(lcqc:::.lcqc_qr("A", version = 2, mask = 3, quiet = 2), "version"), 2L)
})

test_that("outside references: whole symbols made by zxing-cpp 2.4.6 and the ABCDE123 1-H codewords", {
  # Whole symbols encoded by the zxing-cpp encoder (review 3 of WP4), with its version, level and mask forced:
  # an alphanumeric 1-L symbol with mask 0 and a byte 2-M symbol with mask 3.
  sym <- function(m) apply(m, 1, function(r) paste(ifelse(r, "#", "."), collapse = ""))
  z1 <- c("#######...#.#.#######", "#.....#.....#.#.....#", "#.###.#.#.#...#.###.#", "#.###.#.....#.#.###.#",
          "#.###.#..#.##.#.###.#", "#.....#..###..#.....#", "#######.#.#.#.#######", "........#.#..........",
          "###.#####.#.###...#..", "#.####...#.#.#....##.", ".##..####.##.#.###.##", "...###.#...####....#.",
          "#..#.##...##.#.##...#", "........####...#.##.#", "#######.#.#.##..##.#.", "#.....#.#####....#.#.",
          "#.###.#.###.#.###....", "#.###.#..###....##.#.", "#.###.#.##.##..##.#.#", "#.....#.##.#.#..#.###",
          "#######.###.####..#.#")
  m1 <- lcqc:::.lcqc_qr("*-/%PUA:SPE*X4NLX", level = "L", version = 1, mask = 0, quiet = 0)
  expect_identical(attr(m1, "mode"), "alphanumeric")
  expect_identical(sym(m1), z1)
  z2 <- c("#######.#.#..#.#..#######", "#.....#.#..###....#.....#", "#.###.#...###...#.#.###.#", "#.###.#.#####.#.#.#.###.#",
          "#.###.#...#...##..#.###.#", "#.....#....#.#..#.#.....#", "#######.#.#.#.#.#.#######", "........####...##........",
          "#.##.###.#.###.#..#..#.##", "#.####.##..#.##.#.##.##..", "##.#..#.#.#..#..##.#.###.", "#.##.#..##..#...#.....###",
          "#.#..#####..#.#.###...##.", "...#....#####.#########.#", ".##..##....#.#..##....#..", "#.#..#.#.#.#..####.##....",
          "..#.#.#.###.#.#######.##.", "........#.#...#.#...##..#", "#######.##...##.#.#.#.#.#", "#.....#.####.##.#...#....",
          "#.###.#..##..##.######...", "#.###.#.##.....##.#.#..##", "#.###.#.#.#...#..##.####.", "#.....#..#.####.......#..",
          "#######.##.#...#.#.#..###")
  m2 <- lcqc:::.lcqc_qr('"?+<o75-G@g#",y~8', level = "M", version = 2, mask = 3, quiet = 0)
  expect_identical(attr(m2, "mode"), "byte")
  expect_identical(sym(m2), z2)
  # "ABCDE123" at 1-H: the 26 codewords of the swetake.com example used in zxing's MatrixUtil test
  cw <- lcqc:::.lcqc_qr_codewords("ABCDE123", "H")
  expect_identical(as.integer(cw$codewords), as.integer(c(32, 65, 205, 69, 41, 220, 46, 128, 236, 42, 159, 74, 221, 244,
                                                          169, 239, 150, 138, 70, 237, 85, 224, 96, 74, 219, 61)))
})

test_that("the grob draws exactly the dark modules as one path, and a rendered PNG reads back", {
  url <- "https://www.example.com/coa?pn=C18-250&sn=000123"
  m <- lcqc:::.lcqc_qr(url)
  r <- lcqc:::.lcqc_qr_rects(m)
  back <- matrix(FALSE, nrow(m), ncol(m))
  cover <- 0
  for (i in seq_len(nrow(r))) {
    back[(r$y0[i] + 1):r$y1[i], (r$x0[i] + 1):r$x1[i]] <- TRUE
    cover <- cover + (r$x1[i] - r$x0[i]) * (r$y1[i] - r$y0[i])
  }
  expect_identical(back, matrix(as.vector(m), nrow(m)))
  expect_identical(as.integer(cover), sum(m))                   # no overlaps
  expect_lt(nrow(r), sum(m) / 2)                                # merged, not one square per module
  gr <- lcqc:::.lcqc_qr_grob(m, size = grid::unit(22, "mm"), name = "qr")
  expect_s3_class(gr, "lcqc_qr")
  expect_identical(names(gr$children), c("bg", "modules"))
  expect_s3_class(gr$children$modules, "pathgrob")
  expect_length(lcqc:::.lcqc_qr_grob(m, bg = NA)$children, 1L)
  pdf_file <- withr::local_tempfile(fileext = ".pdf")
  grDevices::pdf(pdf_file, width = 2, height = 2)
  grid::grid.draw(gr)
  grDevices::dev.off()
  expect_gt(file.size(pdf_file), 0)
  # Raster round trip: 6 pixels a module, module centres sampled.
  skip_if_not_installed("magick")
  png_file <- withr::local_tempfile(fileext = ".png")
  px <- 6L * nrow(m)
  grDevices::png(png_file, width = px, height = px, bg = "white")
  grid::grid.newpage()
  grid::grid.draw(lcqc:::.lcqc_qr_grob(m))
  grDevices::dev.off()
  img <- magick::image_read(png_file)
  a <- as.integer(magick::image_data(img, "gray"))
  expect_identical(dim(a)[1:2], c(px, px))
  ctr <- 6L * seq_len(nrow(m)) - 3L
  seen <- a[ctr, ctr, 1] < 128L
  expect_identical(seen, matrix(as.vector(m), nrow(m)))
  expect_identical(qr_text(seen), url)
})
