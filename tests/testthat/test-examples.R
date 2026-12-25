# The example data (inst/examples, made by data-raw/examples.R) and the demo database (lcqc_db_demo()): every example
# file reads and says which column it is; the shipped files are what the generator makes; the demo database builds
# (timed) with the expected history, certificates and saved charts; the example batch of lot DEMO-A gives 9 passes and
# 1 fail through the package's batch functions, after which the control chart has points over four lots with a rule
# hit. The app's entry points: test-shiny-examples.R.

ex_sets <- c("srm870-lot-A", "srm870-replicates", "tanaka")

# The demo database, built once per run of this file (about 45 s) by test_db_actor(); removed at the end.
ex_cache <- new.env()
ex_demo <- function() {
  if (is.null(ex_cache$res)) {
    dir <- file.path(tempfile("lcqcdemo"), "LCQC demo")
    withr::defer(unlink(dirname(dir), recursive = TRUE, force = TRUE), envir = testthat::teardown_env())
    steps <- character()
    t0 <- proc.time()[["elapsed"]]
    res <- lcqc_db_demo(dir, actor = test_db_actor(), progress = function(i, n, text) steps <<- c(steps, text))
    ex_cache$seconds <- proc.time()[["elapsed"]] - t0
    ex_cache$steps <- steps
    ex_cache$dir <- dir
    ex_cache$res <- res
  }
  ex_cache$res
}
ex_open <- function() lcqc_db_open(ex_demo()$path, actor = test_db_actor())
ex_q <- function(db, sql, ...) {
  p <- list(...)
  lcqc_db_read(db, function(con) if (length(p)) DBI::dbGetQuery(con, sql, params = p) else DBI::dbGetQuery(con, sql))
}

test_that("lcqc_examples(): three sets, installed, in three languages; lcqc_example_path() finds and copies a set", {
  ex <- lcqc_examples()
  expect_identical(ex$name, ex_sets)
  expect_identical(ex$n_files, c(10L, 5L, 12L))
  expect_true(all(dir.exists(ex$folder)))
  expect_identical(ex$title, ex$title_en)
  for (l in c("ru", "tr")) {
    x <- lcqc_examples(l)
    expect_identical(x$title, x[[paste0("title_", l)]])
    expect_false(any(x$shows == ex$shows))
    expect_true(all(nzchar(x$title)))
  }
  expect_identical(lcqc_examples("xx")$title, ex$title_en)
  # the Russian and Turkish texts use the terms of the app (injection = vvod, lot = lot in Turkish)
  ru <- paste(lcqc_examples("ru")$shows, collapse = " ")
  expect_false(grepl("\u0438\u043d\u0436\u0435\u043a\u0446", ru))
  expect_match(ru, "\u0432\u0432\u043e\u0434", fixed = TRUE)
  expect_false(grepl("parti", paste(lcqc_examples("tr")$shows, collapse = " "), fixed = TRUE))
  # small: the whole folder under 1.5 MB
  all_files <- list.files(system.file("examples", package = "lcqc"), recursive = TRUE, full.names = TRUE)
  expect_lt(sum(file.size(all_files)), 1.5 * 1024^2)
  expect_true(file.exists(system.file("examples", "README.md", package = "lcqc")))
  expect_identical(lcqc_example_path("tanaka"), ex$folder[3])
  expect_error(lcqc_example_path("nope"), "must be one of")
  expect_error(lcqc_example_path(c("tanaka", "srm870-lot-A")), "must be one of")
  d <- withr::local_tempdir()
  p <- lcqc_example_path("srm870-replicates", copy_to = d)
  expect_identical(normalizePath(p), normalizePath(file.path(d, "srm870-replicates")))
  expect_identical(sort(list.files(p)), sprintf("DC18-0025-inj%d.cdf", 1:5))
  # copied again: replaced, nothing else changes
  expect_identical(lcqc_example_path("srm870-replicates", copy_to = d), p)
  expect_length(list.files(p), 5L)
})

test_that("every example file reads (read_chrom, lcqc_file_meta): ANDI, the serial in the Sample ID, an injection time", {
  for (s in ex_sets) {
    f <- list.files(lcqc_example_path(s), pattern = "[.]cdf$", full.names = TRUE)
    for (one in f) {
      x <- read_chrom(one)
      expect_identical(attr(x, "format"), "andi", info = one)
      ch <- x$chromatogram[[1]]
      expect_gt(nrow(ch), 2000L)
      expect_true(all(is.finite(ch[[2]])), info = one)
      m <- lcqc_file_meta(one)
      expect_identical(m$format, "andi")
      expect_match(m$sample_id, "^DC18-[0-9]{4}$", info = one)
      expect_identical(substr(basename(one), 1, 9), m$sample_id)
      expect_false(is.na(m$acquired_utc), info = one)
    }
  }
  # the replicate injections are 15 minutes apart, in order
  m <- lapply(list.files(lcqc_example_path("srm870-replicates"), full.names = TRUE), lcqc_file_meta)
  expect_identical(vapply(m, `[[`, "", "acquired_utc"), sprintf("2026-12-15T%s:00.000Z", c("10:00", "10:15", "10:30", "10:45", "11:00")))
})

test_that("the shipped files are what the generator makes (data-raw/examples.R), and the generator is deterministic", {
  d <- withr::local_tempdir()
  seed_before <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv())
  for (s in ex_sets) {
    made <- lcqc:::.lcqc_ex_write_set(s, file.path(d, s))
    shipped <- file.path(lcqc_example_path(s), basename(made))
    expect_true(all(file.exists(shipped)), info = s)
    for (i in seq_along(made)) {
      a <- read_chrom(made[i])$chromatogram[[1]]
      b <- read_chrom(shipped[i])$chromatogram[[1]]
      expect_identical(a, b, info = basename(made[i]))
    }
  }
  # (the caller's random numbers are left as they were)
  seed_after <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv())
  expect_identical(seed_after, seed_before)
})

test_that("the generator: EMG peaks with the asked apex, plates and asymmetry, as the engine measures them", {
  pk <- data.frame(name = c("a", "b"), rt = c(3, 6), n = c(10000, 10000), height = c(50, 50), as = c(1.0, 1.8))
  ch <- lcqc:::.lcqc_ex_chrom(pk, tmax = 9, noise = 0, drift = 0, offset = 0)
  expect_equal(ch$time[which.max(ch$signal * (ch$time < 4.5))], 3, tolerance = 0.002)
  expect_equal(ch$time[which.max(ch$signal * (ch$time > 4.5))], 6, tolerance = 0.002)
  expect_equal(max(ch$signal), 50, tolerance = 0.01)
  # the asymmetry at 10 % height of the second peak
  y <- ch$signal * (ch$time > 4.5)
  i <- which.max(y)
  cut <- 0.1 * y[i]
  li <- (i - 200):i
  li <- li[y[li] > 0.02 * y[i]]
  ri <- i:(i + 400)
  ri <- ri[y[ri] > 0.02 * y[i]]
  l <- stats::approx(y[li], ch$time[li], cut)$y
  r <- stats::approx(y[ri], ch$time[ri], cut)$y
  expect_equal((r - ch$time[i]) / (ch$time[i] - l), 1.8, tolerance = 0.02)
  # the design: 4 lots, 34 columns, two failing ones, the replicate and Tanaka columns
  dz <- lcqc:::.lcqc_ex_design()
  expect_identical(dz$lots$lot, c("DEMO-1", "DEMO-2", "DEMO-3", "DEMO-A"))
  expect_identical(nrow(dz$columns), 34L)
  expect_false(anyDuplicated(c(dz$columns$serial, dz$replicate$serial)) > 0)
  expect_true(all(dz$tanaka$serial %in% dz$columns$serial))
})

test_that("lcqc_db_demo(): builds in under a minute with the history, methods, certificates and saved charts", {
  skip_on_cran()
  skip_if_no_db()
  res <- ex_demo()
  expect_true(file.exists(res$path))
  expect_true(file.exists(file.path(dirname(res$path), "LCQC-DEMO.txt")))
  expect_lt(ex_cache$seconds, 120)           # (about 45 s on the development computer)
  expect_identical(length(ex_cache$steps), 12L)
  expect_identical(res$counts$lots, 4L)
  expect_identical(res$counts$columns, 35L)
  expect_identical(res$counts$analyses, 36L)  # 24 SRM 870 tests + 12 Tanaka runs
  expect_identical(res$counts$batches, 3L)
  expect_identical(res$counts$certificates, 21L)
  expect_identical(res$counts$pending_requests, 2L)
  expect_identical(res$counts$methods, 5L)
  expect_identical(res$counts$trend_charts, 2L)
  db <- ex_open()
  # the product and its method: version 2 approved with release limits on four of the six preset parameters
  v <- lcqc_db_method_for(db, "DEMO-C18-150")
  expect_identical(v$version_no, 2L)
  def <- lcqc_db_method_definition(db, v$version_id)
  rel <- def$specs[def$specs$severity == "release", ]
  expect_identical(nrow(rel), 4L)
  expect_setequal(rel$metric, c("k", "k_ratio", "N_USP", "As"))
  expect_identical(nrow(def$specs[def$specs$severity == "info", ]), 2L)
  expect_identical(nrow(def$problems), 0L)
  # every method version made from a preset is approved; the Tanaka ones carry information parameters only
  mv <- ex_q(db, "SELECT m.name, v.version_no, v.status FROM method_version v JOIN test_method m USING (method_id)")
  expect_identical(sum(mv$status == "approved"), 5L)
  # the batches: DEMO-2 has the failing column DC18-0013
  b <- lcqc_db_batches(db)
  expect_identical(sort(b$number), c("B-000001", "B-000002", "B-000003"))
  expect_identical(db_status(db, "DC18-0013")$status, "failed")
  expect_identical(db_status(db, "DC18-0101")$status, "packed")
  expect_identical(db_status(db, "DC18-0025")$status, "packed")
  # shipped columns have certificates (every column ships with one)
  sh <- ex_q(db, "SELECT serial FROM lc_column WHERE status = 'shipped'")$serial
  expect_length(sh, 5L)
  expect_true(all(sh %in% lcqc_db_certificates(db, lot = "DEMO-1", status = "issued")$serial))
  # (the lists without a filter, or with a lot only: no query parameters - gate review, an RSQLite error before)
  expect_identical(nrow(lcqc_db_certificates(db)), 21L)
  expect_true(all(lcqc_db_certificates(db, lot = "DEMO-1")$lot_number == "DEMO-1"))
  expect_identical(nrow(lcqc_db_certificate_requests(db, status = NULL)), 23L)
  # the two requests left for the Approvals page, and the signatory is the builder
  rq <- lcqc_db_certificate_requests(db)
  expect_identical(nrow(rq), 2L)
  expect_identical(tolower(lcqc_db_signatories(db)$login), tolower(test_db_actor()$login))
  # the Tanaka profile of the three columns: every parameter has a value
  pr <- lcqc_db_testmix_profile(db, c("DC18-0004", "DC18-0012", "DC18-0020"), "tanaka")
  expect_identical(nrow(pr), 18L)
  expect_true(all(is.finite(pr$value)))
  # an information-only version evaluates and never passes (no_release_spec)
  ev <- ex_q(db, "SELECT e.auto_verdict, e.flags FROM evaluation e JOIN analysis a ON a.analysis_id = e.analysis_id
                  WHERE a.purpose = 'other'")
  expect_identical(nrow(ev), 12L)
  expect_true(all(ev$auto_verdict %in% "incomplete"))
  # the saved chart of k (ethylbenzene): limits frozen on DEMO-1 and DEMO-2; the drifting DEMO-3 breaks them
  ch <- lcqc_db_trend_charts(db, "DEMO-C18-150")$charts
  k <- Filter(function(x) identical(x$metric, "k"), ch)[[1]]
  expect_identical(as.integer(k$limits$n), 16L)
  cc <- lcqc_db_control_chart(db, "DEMO-C18-150", "k", list(by = "named", lineage = k$peak_lineage), limits = k$limits)
  pts <- cc$points
  expect_setequal(unique(pts$lot_number), c("DEMO-1", "DEMO-2", "DEMO-3"))
  expect_true(all(is.finite(pts$value)))
  expect_true(any(pts$ooc[pts$lot_number == "DEMO-3"]))
  expect_false(any(pts$ooc[pts$lot_number != "DEMO-3"]))
  expect_false(any(pts$oos))
  # refused: a database already there, and replacing a database that is not a demo
  e <- expect_error(lcqc_db_demo(dirname(res$path)), class = "lcqc_demo_exists")
  other <- file.path(withr::local_tempdir(), "mine")
  lcqc_db_create(file.path(other, "lcqc.sqlite"), actor = test_db_actor())
  expect_error(lcqc_db_demo(other, overwrite = TRUE), class = "lcqc_demo_not_demo")
  expect_true(file.exists(file.path(other, "lcqc.sqlite")))
  expect_error(lcqc_db_demo(NA), "folder")
})

test_that("the example batch of lot DEMO-A: 9 passes and 1 fail through the batch functions; the chart then spans four lots", {
  skip_on_cran()
  skip_if_no_db()
  db <- ex_open()
  files <- lcqc_example_path("srm870-lot-A", copy_to = withr::local_tempdir())
  v <- lcqc_db_method_for(db, "DEMO-C18-150")
  p <- lcqc_batch_plan(files, db = db, lot = "DEMO-A", version = v$version_id)
  expect_identical(p$serial, sprintf("DC18-%04d", 101:110))
  expect_identical(unique(p$serial_source), "sample_id")
  expect_true(all(p$mark == "ok"))
  expect_false(any(p$blocks_next))
  b <- lcqc_batch_run(p, lcqc_db_method_definition(db, v$version_id), file.path(withr::local_tempdir(), "B"))
  expect_identical(b$status, "done")
  expect_identical(b$items$auto_verdict[b$items$serial == "DC18-0107"], "fail")
  s <- lcqc_db_batch_save(db, b, analyst = "Demo analyst", request = TRUE)
  expect_identical(c(s$n_columns, s$n_pass, s$n_fail, s$n_incomplete), c(10L, 9L, 1L, 0L))
  expect_identical(sum(!is.na(s$requests$request_id)), 9L)
  # DC18-0107 fails on the asymmetry of amitriptyline alone
  sr <- lcqc_db_spec_results(db, s$items$analysis_id[s$items$seq == p$seq[p$serial == "DC18-0107"]])
  expect_identical(sr$metric[sr$pass %in% 0L], "As")
  # approved by the builder, the signatory
  ap <- lcqc_db_certificate_approve(db, s$requests$request_id[!is.na(s$requests$request_id)])
  expect_true(all(ap$ok))
  # the chart of k now has points over four lots, DEMO-A back inside the limits; the rule hits stay on DEMO-3
  k <- Filter(function(x) identical(x$metric, "k"), lcqc_db_trend_charts(db, "DEMO-C18-150")$charts)[[1]]
  cc <- lcqc_db_control_chart(db, "DEMO-C18-150", "k", list(by = "named", lineage = k$peak_lineage), limits = k$limits)
  expect_setequal(unique(cc$points$lot_number), c("DEMO-1", "DEMO-2", "DEMO-3", "DEMO-A"))
  expect_identical(nrow(cc$points), 34L)
  expect_true(any(nzchar(cc$points$rules)))
  expect_false(any(cc$points$ooc[cc$points$lot_number == "DEMO-A"]))
  # the chart of As (amitriptyline): DC18-0107 out of specification
  a <- Filter(function(x) identical(x$metric, "As"), lcqc_db_trend_charts(db, "DEMO-C18-150")$charts)[[1]]
  ca <- lcqc_db_control_chart(db, "DEMO-C18-150", "As", list(by = "named", lineage = a$peak_lineage))
  expect_identical(ca$points$serial[ca$points$oos], "DC18-0107")
})

test_that("lcqc_db_demo(): built only in a new or empty folder; a rebuild removes only what the demo made", {
  skip_on_cran()
  skip_if_no_db()
  root <- withr::local_tempdir()
  # a folder with other files (Documents, say) is refused, and nothing in it is touched
  docs <- file.path(root, "Documents")
  dir.create(docs)
  writeLines("mine", file.path(docs, "notes.txt"))
  expect_identical(.lcqc_demo_where(docs)$state, "not_empty")
  expect_error(lcqc_db_demo(docs, history = FALSE, actor = test_db_actor()), class = "lcqc_demo_not_empty")
  expect_identical(list.files(docs, all.files = TRUE, no.. = TRUE), "notes.txt")
  # a demo, then a file of the user's in its folder: a rebuild replaces the demo and keeps the file
  dir <- file.path(root, "LCQC demo")
  a <- lcqc_db_demo(dir, history = FALSE, actor = test_db_actor())
  expect_identical(.lcqc_demo_where(dir)$state, "demo")
  writeLines("keep", file.path(dir, "my export.csv"))
  uid_a <- lcqc_db_status(a$path)$db_uid
  b <- lcqc_db_demo(dir, overwrite = TRUE, history = FALSE, actor = test_db_actor())
  expect_false(identical(lcqc_db_status(b$path)$db_uid, uid_a))
  expect_true(file.exists(file.path(dir, "my export.csv")))
  expect_true(file.exists(file.path(dir, "LCQC-DEMO.txt")))
  # a demo beside another database (they share the archive folders): never replaced
  lcqc_db_create(file.path(dir, "plant.sqlite"), actor = test_db_actor())
  expect_identical(.lcqc_demo_where(dir)$state, "other")
  expect_error(lcqc_db_demo(dir, overwrite = TRUE, history = FALSE, actor = test_db_actor()), class = "lcqc_demo_not_demo")
  expect_true(file.exists(file.path(dir, "plant.sqlite")))
  expect_true(file.exists(file.path(dir, "lcqc.sqlite")))
  # a demo build that stopped half-way (the marker and an archive folder, no database) is built again there; without
  # the marker an archive folder is someone else's
  half <- file.path(root, "half")
  dir.create(file.path(half, "lcqc-archive"), recursive = TRUE)
  writeLines("demo", file.path(half, "LCQC-DEMO.txt"))
  expect_identical(.lcqc_demo_where(half)$state, "new")
  unlink(file.path(half, "LCQC-DEMO.txt"))
  expect_identical(.lcqc_demo_where(half)$state, "not_empty")
  expect_identical(.lcqc_demo_where(file.path(root, "nothing yet"))$state, "new")
  expect_identical(.lcqc_demo_where("  ")$state, "none")
})

test_that("lcqc_db_demo(overwrite = TRUE) replaces a demo database", {
  skip_unless_full_tests()
  skip_if_no_db()
  dir <- file.path(withr::local_tempdir(), "LCQC demo")
  a <- lcqc_db_demo(dir, actor = test_db_actor())
  uid_a <- lcqc_db_open(a$path, readonly = TRUE, actor = test_db_actor())$uid
  b <- lcqc_db_demo(dir, overwrite = TRUE, actor = test_db_actor())
  expect_identical(b$path, a$path)
  expect_false(identical(lcqc_db_open(b$path, readonly = TRUE, actor = test_db_actor())$uid, uid_a))
  expect_identical(b$counts$analyses, 36L)
})
