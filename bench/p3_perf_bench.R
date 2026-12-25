#Performance acceptance of Phase 3 (design/phase3_certificates_spec.md section 9; WP6): developer PC, local disk, one
#worker, no deconvolution. Not part of the package (bench/ is in .Rbuildignore). The package is loaded with
#pkgload::load_all() (its test helpers too: the synthetic test mix of helper-p3.R); the pages come from inst/shiny-app.
#
#  Rscript bench/p3_perf_bench.R <outdir> [steps=process,batch,save,approve,draw,pages] [repeats=3]
#
#Measured, each against its target:
#  process   lcqc_process() median per synthetic test-mix file (10 files)                              < 3 s
#  batch     a 20-file batch from Run to review (lcqc_batch_run() + lcqc_batch_summary(); plan apart)  < 90 s
#  save      the save of those 20 columns (lcqc_db_batch_save())                                       < 30 s
#  approve   20 certificates approved, EN, one rendition each, real drawing (after 20 requests)        < 60 s
#  draw      one certificate drawn (lcqc_db_certificate_render(), a second language of an issued one)  < 2 s
#  pages     the Batches and Approvals pages open (shiny::testServer: the database set in the session,
#            every output of the page rendered) with 500 saved batches and 200 pending requests      < 300 ms
#The database for 'pages': the saved batch of 'batch'/'save' copied with SQL to 500 saved batches (20 items each), and
#200 more columns with a passing test-mix analysis (helper-p3.R rec_testmix(), no engine) and a pending request each.
#Each page is opened 'repeats' times in a new test session; the first open of the process is reported apart (cold).
#Writes <outdir>/perf.csv (step, measure, seconds, target) and <outdir>/perf.txt; the database stays in <outdir>/db.

args <- commandArgs(trailingOnly = TRUE)
if (!length(args)) stop("usage: Rscript bench/p3_perf_bench.R <outdir> [steps=...] [repeats=3]")
outdir <- normalizePath(args[1], winslash = "/", mustWork = FALSE)
opt <- function(name, default) {
  a <- grep(paste0("^", name, "="), args, value = TRUE)
  if (length(a)) sub("^[^=]*=", "", a[1]) else default
}
steps <- strsplit(opt("steps", "process,batch,save,approve,draw,pages"), ",", fixed = TRUE)[[1]]
repeats <- as.integer(opt("repeats", "3"))
dir.create(outdir, recursive = TRUE, showWarnings = FALSE)

script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
pkg <- normalizePath(file.path(dirname(script), ".."), winslash = "/")
suppressPackageStartupMessages(pkgload::load_all(pkg, quiet = TRUE, helpers = TRUE))
ns <- asNamespace("lcqc")
for (f in c("setup-shiny.R")) sys.source(file.path(pkg, "tests", "testthat", f), envir = globalenv())
`%||%` <- function(x, y) if (is.null(x)) y else x

el <- function() proc.time()[["elapsed"]]
res <- data.frame(step = character(), measure = character(), seconds = numeric(), target = numeric(),
                  stringsAsFactors = FALSE)
put <- function(step, measure, seconds, target = NA_real_) {
  res[nrow(res) + 1L, ] <<- list(step, measure, round(seconds, 3), target)
  cat(sprintf("%-8s %-62s %8.3f s%s\n", step, measure, seconds, if (is.na(target)) "" else sprintf("  (target < %g s)", target)))
  utils::write.csv(res, file.path(outdir, "perf.csv"), row.names = FALSE)
}
quiet <- function(expr) suppressWarnings(suppressMessages({ o <- NULL; invisible(utils::capture.output(o <- expr)); o }))

cat(sprintf("LCQC %s | %s | %s | %d logical CPUs\n", utils::packageVersion("lcqc"), R.version.string,
            Sys.info()[["sysname"]], parallel::detectCores()))

#The database: a line, the test-mix method of helper-p3.R with the batch version of test-db-batch.R (N >= 9000, S/N
#filter 10; the actor is its signatory), a product using it, a lot, 220 columns and an approved compact template.
data_dir <- file.path(outdir, "data")
dir.create(data_dir, showWarnings = FALSE)
Sys.setenv(LCQC_DATA_DIR = data_dir)
Sys.unsetenv(c("LCQC_DB_PATH", "LCQC_INSTALL_DIR", "LCQC_DOCUMENTS_B64"))
options(lcqc.db_io_sync = TRUE, lcqc.app_daily_backup = FALSE)
db_path <- file.path(outdir, "db", "lcqc.sqlite")
fresh <- !file.exists(db_path)
db <- if (fresh) {
  quiet(lcqc_db_create(db_path, actor = lcqc_db_actor(login = "BENCH\\qc", name = "Bench QC")))
} else lcqc_db_open(db_path, actor = lcqc_db_actor(login = "BENCH\\qc", name = "Bench QC"))
bt_settings <- function() list(lcqc_version = "1.3.0", pdet = list(rej = list(sn = list(value = 10))))
if (fresh) {
  line <- lcqc_db_line_save(db, list(name = "Bench columns", serial_pattern = "TM-####"))
  fm <- fake_method(db, signatory = db$actor$login)
  product <- lcqc_db_product_save(db, list(part_number = "TM-150", name = "Bench column 150 x 4.6 mm", line = line,
                                           length_mm = 150, id_mm = 4.6, particle_um = 5, default_method = fm$method))
  lot <- lcqc_db_lot_save(db, list(lot_number = "L-TM1", line = line))
  lcqc_db_columns_add(db, sprintf("TM-%04d", 1:220), product = product, lot = lot)
  tp <- lcqc_db_template_save(db, list(name = "Compact column certificate", layout = lcqc_template_layout("compact")))
  lcqc_db_template_status(db, tp$tversion_id, "approved", confirm = "placeholder")
  lcqc_db_cert_settings(db, list(default_template = tp$template_id), reason = "bench")
  v <- lcqc_db_method_version_new(db, fm$method, bt_settings(), change_note = "batch settings", copy_from = fm$version)
  d <- lcqc_db_method_definition(db, v)
  sp <- d$specs[, c("uid", "seq", "metric", "scope", "peak_uid", "peak2_uid", "lower", "upper", "lower_incl",
                    "upper_incl", "decimals", "limit_rule", "rule_b", "severity")]
  names(sp)[names(sp) == "peak_uid"] <- "peak"
  names(sp)[names(sp) == "peak2_uid"] <- "peak2"
  sp$lower[sp$metric == "N_USP"] <- 9000
  lcqc_db_method_definition_save(db, v, specs = sp, cert = list(unassigned_max_pct = 0.5),
                                 row_version = d$version$row_version)
  lcqc_db_method_version_status(db, v, "approved", confirm = TRUE)
  saveRDS(list(version = v), file.path(outdir, "db", "bench.rds"))
}
version <- readRDS(file.path(outdir, "db", "bench.rds"))$version
def <- lcqc_db_method_definition(db, version)
q <- function(sql, ...) {
  p <- list(...)
  lcqc_db_read(db, function(con) if (length(p)) DBI::dbGetQuery(con, sql, params = p) else DBI::dbGetQuery(con, sql))
}

serials <- sprintf("TM-%04d", 1:20)
mix_dir <- file.path(outdir, "mix")
if (!dir.exists(mix_dir)) {
  dir.create(mix_dir)
  for (i in 1:20) fake_testmix(serials[i], shift = i / 2000, file = file.path(mix_dir, sprintf("col%02d.csv", i)))
}

if ("process" %in% steps) {
  f <- file.path(mix_dir, sprintf("col%02d.csv", 1:10))
  quiet(lcqc_process(f[1], def$settings, method = def, conditions = list(bp = 150)))   # (warm-up)
  s <- vapply(f, function(x) { t0 <- el(); quiet(lcqc_process(x, def$settings, method = def, conditions = list(bp = 150))); el() - t0 },
              numeric(1))
  put("process", "lcqc_process() median of 10 synthetic test-mix files", stats::median(s), 3)
  put("process", "lcqc_process() slowest of the 10", max(s))
}

b <- NULL
if (any(c("batch", "save") %in% steps) && !nrow(q("SELECT 1 FROM batch_run"))) {
  wd <- file.path(outdir, "work")
  unlink(wd, recursive = TRUE)
  dir.create(wd)
  t0 <- el()
  p <- quiet(lcqc_batch_plan(mix_dir, serials = serials, run_values = rep(150, 20), db = db, version = version))
  put("batch", "plan of 20 files (before Run)", el() - t0)
  t0 <- el()
  b <- quiet(lcqc_batch_run(p, def, wd))
  sm <- quiet(lcqc_batch_summary(b))
  put("batch", "20-file batch from Run to review (run + review table)", el() - t0, 90)
  put("batch", "lcqc_process() median inside the batch", stats::median(b$items$seconds))
  if (sum(b$items$state == "done") != 20L) stop("the batch did not process every file")
  if ("save" %in% steps) {
    t0 <- el()
    s <- quiet(lcqc_db_batch_save(db, b))
    put("save", "save of 20 columns (lcqc_db_batch_save(), with its report)", el() - t0, 30)
    if (!identical(s$status, "saved")) stop("the batch was not saved")
  }
}

if ("approve" %in% steps && !nrow(q("SELECT 1 FROM certificate"))) {
  t0 <- el()
  rq <- vapply(serials, function(s) {
    r <- tryCatch(lcqc_db_certificate_request(db, s, langs = "en"), error = function(e) e)
    if (inherits(r, "error")) stop("request ", s, ": ", conditionMessage(r))
    as.numeric(r$request_id)
  }, numeric(1))
  put("approve", "20 certificate requests", el() - t0)
  t0 <- el()
  ap <- quiet(lcqc_db_certificate_approve(db, rq))
  put("approve", "20 certificates approved (EN, one rendition each, drawn)", el() - t0, 60)
  if (!all(ap$ok)) stop("approval refused: ", paste(unique(ap$code[!ap$ok]), collapse = ", "))
}

if ("draw" %in% steps) {
  docs <- q("SELECT c.document_id FROM certificate c JOIN document d ON d.document_id = c.document_id
              WHERE d.status = 'issued' AND NOT EXISTS (SELECT 1 FROM certificate_file f WHERE f.document_id = c.document_id
                                                       AND f.lang = 'ru') ORDER BY c.document_id")
  if (nrow(docs) < 2L) stop("no issued certificate left without a Russian rendition")
  pl <- lcqc_db_certificate(db, docs$document_id[1])$payload
  t0 <- el()
  quiet(lcqc_certificate_pdf(pl, file.path(outdir, "draw-en.pdf"), lang = "en"))
  put("draw", "one certificate drawn (lcqc_certificate_pdf(), EN, no trace)", el() - t0, 2)
  t0 <- el()
  quiet(lcqc_db_certificate_render(db, docs$document_id[2], "ru"))
  put("draw", "one rendition drawn and archived (lcqc_db_certificate_render(), RU, with trace)", el() - t0, 2)
}

if ("pages" %in% steps) {
  #500 saved batches: copies of the saved one (status saving -> saved as the save does), 20 items each
  nb <- q("SELECT COUNT(*) AS n FROM batch_run")$n
  if (nb < 500) {
    t0 <- el()
    lcqc_db_write(db, function(con, ctx) {
      b1 <- DBI::dbGetQuery(con, "SELECT * FROM batch_run ORDER BY batch_id LIMIT 1")
      it <- DBI::dbGetQuery(con, "SELECT * FROM batch_item WHERE batch_id = ?", params = list(b1$batch_id))
      t1 <- as.POSIXct("2026-01-05 08:00:00", tz = "UTC")
      for (i in seq_len(500 - nb)) {
        r <- b1
        r$batch_id <- NULL
        r$uid <- paste0(substr(b1$uid, 1, 20), sprintf("%012d", i))
        r$status <- "saving"
        r$started_at <- lcqc_now_utc(t1 + i * 3600 * 12)
        r$report_document_id <- NA_integer_
        DBI::dbAppendTable(con, "batch_run", r)
        id <- DBI::dbGetQuery(con, "SELECT last_insert_rowid() AS id")$id
        x <- it
        x$batch_id <- id
        DBI::dbAppendTable(con, "batch_item", x)
        DBI::dbExecute(con, "UPDATE batch_run SET status = 'saved' WHERE batch_id = ?", params = list(id))
      }
    })
    put("setup", sprintf("%d batches copied with SQL", 500 - nb), el() - t0)
  }
  #200 pending requests: columns TM-0021 to TM-0220 with a passing analysis (no engine) and a request each
  np <- q("SELECT COUNT(*) AS n FROM cert_request WHERE status = 'pending'")$n
  if (np < 200) {
    t0 <- el()
    have <- q("SELECT c.serial FROM cert_request r JOIN lc_column c ON c.column_id = r.column_id")$serial
    for (s in setdiff(sprintf("TM-%04d", 21:220), have)[seq_len(200 - np)]) {
      quiet(rec_testmix(db, s, method_version = version, run_values = list(bp = 150), settings = bt_settings()))
      lcqc_db_certificate_request(db, s, langs = "en")
    }
    put("setup", sprintf("%d columns recorded and requested", 200 - np), el() - t0)
  }
  cat(sprintf("pages: %d batches, %d pending requests\n", q("SELECT COUNT(*) AS n FROM batch_run")$n,
              q("SELECT COUNT(*) AS n FROM cert_request WHERE status = 'pending'")$n))
  suppressPackageStartupMessages({ library(shiny); library(shinyjs); library(shinyalert) })
  e <- db_app_test_env(globalenv())
  #query time alone, for the record (the first call apart: it includes compiling the functions)
  t0 <- el(); lcqc_db_certificate_requests(db, status = "pending")
  put("pages", "lcqc_db_certificate_requests(pending), 200 requests, first call", el() - t0)
  t0 <- el(); for (i in 1:5) lcqc_db_certificate_requests(db, status = "pending")
  put("pages", "lcqc_db_certificate_requests(pending), 200 requests (mean of 5)", (el() - t0) / 5)
  t0 <- el(); for (i in 1:5) lcqc_db_batches(db, status = c("saving", "saved", "abandoned"))
  put("pages", "lcqc_db_batches(), 500 batches (mean of 5)", (el() - t0) / 5)
  #(each output read once; what it gave is reported, so that an output failing quietly is seen; the list outputs must
  #hold every row: the DT data of the 200 requests or 500 batches)
  open_page <- function(server, outs) {
    t <- NA_real_
    got <- character()
    shiny::testServer(server, args = p3_page_args(env = globalenv()), {
      t0 <- el()
      p3_open(e, session, db)
      for (o in outs) {
        v <- tryCatch(output[[o]], error = function(err) err)
        got[o] <<- if (inherits(v, "error")) paste("error:", conditionMessage(v)) else if (is.null(v)) "NULL" else
          sprintf("%d chars", sum(nchar(as.character(unlist(v)))))
      }
      t <<- el() - t0
    })
    structure(t, got = got)
  }
  #the harness alone: the same session and database with a page that has no outputs
  empty <- function(id, ...) shiny::moduleServer(id, function(input, output, session) NULL)
  pages <- list(harness = list(server = empty, outs = character()),
                approvals = list(server = e$db_approvals_server, outs = c("note", "count", "actions", "list")),
                batches = list(server = e$db_batches_server, outs = c("ro_note", "toolbar", "filters", "table", "folders")))
  for (pg in names(pages)) {
    tt <- lapply(seq_len(repeats + 1L), function(k) open_page(pages[[pg]]$server, pages[[pg]]$outs))
    got <- attr(tt[[1]], "got")
    if (length(got)) cat(sprintf("  %s outputs: %s\n", pg, paste(names(got), got, sep = " = ", collapse = "; ")))
    tt <- vapply(tt, as.numeric, numeric(1))
    put("pages", sprintf("%s page open, first in the process (cold)", pg), tt[1])
    put("pages", sprintf("%s page open, median of %d", pg, repeats), stats::median(tt[-1]), if (pg == "harness") NA else 0.3)
  }
}

sink(file.path(outdir, "perf.txt"))
print(res, row.names = FALSE)
sink()
cat("done\n")
