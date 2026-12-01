#Plots drawn while the tests run go to a null device: no 'Rplots.pdf' is written into the test folder or the
#package folder (under Rscript and R CMD check the default device is a pdf file in the working directory).
grDevices::pdf(NULL)
local({
  dev <- grDevices::dev.cur()
  withr::defer(if (dev %in% grDevices::dev.list()) grDevices::dev.off(dev), teardown_env())
})
