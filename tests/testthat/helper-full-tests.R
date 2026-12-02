#The heavy regression test files (about 4 of the 4.5 minutes of the whole suite) run only when LCQC_FULL_TESTS=true,
#so check() and test() stay quick. Run them all before a commit to master or a release:
#  Sys.setenv(LCQC_FULL_TESTS = "true"); devtools::test()
#Called at the top level of a test file, the skip applies to the whole file.
skip_unless_full_tests <- function() {
  testthat::skip_if_not(identical(tolower(Sys.getenv("LCQC_FULL_TESTS")), "true"),
                        "heavy regression tests: set LCQC_FULL_TESTS=true to run them")
}
