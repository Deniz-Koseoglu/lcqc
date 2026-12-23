#Makes tests/testthat/fixtures/db/db-1.3.0.sqlite: a database written by LCQC 1.3.0 (schema 1), for the migration
#test of Phase 3 (test-db-migration.R: upgraded to schema 2, every record hash must stay valid).
#
#Hand-run, ONCE, with the 1.3.0 package code (not the working tree of a later version), for example from a copy of
#the 1.3.0 sources:
#  git archive f77a376 DESCRIPTION NAMESPACE R data inst/shiny-app/config inst/extdata tests/testthat/helper-db.R |
#    tar -x -C <dir>
#(f77a376: the last commit with the 1.3.0 database code; the shipped fixture was made from it on 2026-12-23)
#  Rscript tests/testthat/fixtures/db/make_db_1.3.0.R <dir> tests/testthat/fixtures/db/db-1.3.0.sqlite
#
#The database holds a registry (2 lines, 3 products, 3 lots, 8 columns, 2 instruments, 2 test mixes, an approved
#method version) and analyses that exercise every field of the version-1 record manifest: a verdict set later, a
#retest, a re-processing, an invalidation, an analysis without a column, a shipped column and a document. Only the
#.sqlite file is kept (the archive is not needed to check record hashes and the event chain).

args <- commandArgs(trailingOnly = TRUE)
pkg <- if (length(args) >= 1L) args[1] else "."
out <- if (length(args) >= 2L) args[2] else file.path("tests", "testthat", "fixtures", "db", "db-1.3.0.sqlite")
suppressMessages(pkgload::load_all(pkg, quiet = TRUE, export_all = TRUE, helpers = FALSE))
stopifnot(identical(as.character(utils::packageVersion("lcqc")), "1.3.0"), identical(LCQC_DB_SCHEMA, 1L))
library(testthat)
sys.source(file.path(pkg, "tests", "testthat", "helper-db.R"), envir = environment())
set.seed(130)

dir <- tempfile("lcqcfixture")
db <- lcqc_db_create(file.path(dir, "LCQC Database", "lcqc.sqlite"), actor = test_db_actor())
ids <- db_registry_fixture(db)
col <- ids$columns
at <- as.POSIXct("2026-12-15 09:00:00", tz = "UTC")

a1 <- db_rec(db, col[["C18-0001"]], method_version = ids$version, instrument = ids$instruments[1],
             test_mix = ids$test_mixes[["ok"]], analyst = "A. Analyst", verdict = "pass", saved_at = at)
a2 <- db_rec(db, col[["C18-0002"]], method_version = ids$version, instrument = ids$instruments[1],
             analyst = "A. Analyst", saved_at = at + 600)
lcqc_db_set_verdict(db, a2$analysis_id, "fail")
a3 <- db_rec(db, col[["C18-0002"]], method_version = ids$version, retest_of = a2$analysis_id, verdict = "pass",
             saved_at = at + 1200)
a4 <- db_rec(db, col[["C18-0003"]], method_version = ids$version, verdict = "fail", saved_at = at + 1800)
a5 <- db_rec(db, col[["C18-0003"]], reprocess_of = a4$analysis_id, verdict = "pass", saved_at = at + 2400)
a6 <- db_rec(db, col[["C18-0004"]], verdict = "pass", saved_at = at + 3000)
lcqc_db_invalidate(db, a6$analysis_id, reason = "wrong mobile phase")
a7 <- db_rec(db, NULL, purpose = "system_check", saved_at = at + 3600)
a8 <- db_rec(db, col[["HIL-0001"]], verdict = "pass", saved_at = at + 4200)
lcqc_db_ship(db, "HIL-0001", order_ref = "SO-1001", shipped_on = as.Date("2026-12-16"))
pdf <- tempfile(fileext = ".pdf")
writeBin(charToRaw("%PDF-1.4 fixture report"), pdf)
lcqc_db_add_document(db, pdf, kind = "test_report", analysis = a1$analysis_id, title = "Test report C18-0001")

chk <- lcqc_db_check(db, "full")
stopifnot(!any(chk$problems$check %in% c("chain", "records") & chk$problems$severity == "error"))
dir.create(dirname(out), recursive = TRUE, showWarnings = FALSE)
stopifnot(file.copy(db$path, out, overwrite = TRUE))
cat("Written:", normalizePath(out), "\n")
