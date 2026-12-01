#Start of every test run: close the headless Chrome processes that an earlier browser test run left behind when its
#R session was killed (only Chrome whose profile lies in the browser tests' own folder and whose starting process no
#longer exists; any other Chrome is left alone). Nothing is looked up unless browser tests were run before.
#End of the test run: close the browser this run started, if any. See helper-browser.R for how to run browser tests.
try(lcqc_browser_sweep(), silent = TRUE)
withr::defer(try(lcqc_browser_stop(), silent = TRUE), teardown_env())
