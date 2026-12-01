#Browser support for the end-to-end tests of the app (test-shinytest2-app.R), built so that a test run cannot leave
#headless Chrome processes behind. (Repeated test runs once left about 2,300 of them and used up the PC's memory.)
#
#HOW TO RUN THE BROWSER TESTS
#  They are OFF by default: a plain test run starts no browser and connects to none. To run them:
#      Sys.setenv(LCQC_BROWSER_TESTS = "true")
#      devtools::test(filter = "shinytest2")
#  The tests then start one headless Chrome of their own and close it when the run ends. Google Chrome (or Chromium)
#  and the packages shinytest2, chromote, processx and ps must be installed.
#  Optional: to use a Chrome that is already running with a debugging port (for example one started with
#  start_chrome_for_tests.sh), also set CHROMOTE_CHROME_DEBUG_PORT to its port.
#
#WHAT KEEPS CHROME FROM BEING LEFT BEHIND
#  1. Nothing in the tests touches chromote or shinytest2 before LCQC_BROWSER_TESTS=true has been checked.
#  2. The Chrome of the tests keeps its profile (its 'user data dir') in a folder of its own inside one folder that
#     only these tests use: lcqc_browser_root(), which is '<temporary files>/lcqc-browser-tests' (with
#     LCQC_BROWSER_TESTS_DIR set: the folder 'lcqc-browser-tests' inside the folder named there). Every Chrome
#     process shows its profile folder on its command line, so the processes of the tests can be told apart from any
#     other Chrome on the PC. The name of the profile folder holds the process number and start time of the R session
#     that started the browser. Only folders with the names the tests give ('R<process number>-<start time>-...' and
#     'manual-<port>') count as theirs: anything else in that folder is left alone.
#  3. The tests start Chrome themselves and connect to its debugging port; chromote is not left to start it. (On
#     Windows, Chrome hands over to a second process at once and the first one ends. chromote takes that for a failed
#     start, tries again on other ports, and every try leaves a running Chrome behind: this was the leak.)
#  4. lcqc_browser_stop() closes that Chrome, ends whatever is left of it and removes its folder. It runs when the
#     test run ends (registered in setup-browser.R) and when the R session ends (there it ends the Chrome processes
#     by their profile folder alone, without asking the browser to close first).
#  5. If the R session is killed before it can do that, the next test run cleans up (lcqc_browser_sweep(), called
#     from setup-browser.R at the start of every test run): Chrome processes whose profile lies in the tests' folder
#     and whose R session no longer exists are ended. A Chrome with any other profile is never touched, and
#     neither is one whose R session is still running. (The R session is used, not the parent process of the
#     browser: because of the hand-over described in 3. the browser's parent process is always gone on Windows.)
#  6. The app itself runs from a temporary copy of its folder, so a browser test writes nothing into the package.

lcqc_browser_enabled <- function() tolower(Sys.getenv("LCQC_BROWSER_TESTS", "")) %in% c("true", "1", "yes")

lcqc_browser_off_reason <- function() {
  paste0("Browser tests are off. To run them, set LCQC_BROWSER_TESTS=true before testing, e.g. ",
         "Sys.setenv(LCQC_BROWSER_TESTS = 'true'); devtools::test(filter = 'shinytest2'). ",
         "See tests/testthat/helper-browser.R.")
}

#The one folder that holds the Chrome profiles of the browser tests. It is always a folder named
#'lcqc-browser-tests', also when LCQC_BROWSER_TESTS_DIR names the place for it: the clean-up ends processes and removes
#folders in it, so it must never be a folder that anything else uses.
lcqc_browser_root <- function() {
  base <- sub("[/\\\\]+$", "", Sys.getenv("LCQC_BROWSER_TESTS_DIR", ""))
  if (!nzchar(base)) {
    #the user's own temporary folder, the same in every R session (tempdir() is different in each)
    la <- Sys.getenv("LOCALAPPDATA", "")
    base <- if (.Platform$OS.type == "windows" && nzchar(la)) file.path(la, "Temp") else dirname(tempdir())
  }
  normalizePath(file.path(base, "lcqc-browser-tests"), winslash = "/", mustWork = FALSE)
}

#The debugging port of an already running Chrome that this test run is going to use (0 = none)
lcqc_browser_external_port <- function() {
  if (!lcqc_browser_enabled()) return(0L)
  port <- suppressWarnings(as.integer(Sys.getenv("CHROMOTE_CHROME_DEBUG_PORT", "0")))
  if (is.na(port) || port < 1L) 0L else port
}

#State of the browser of this R session. It is kept in an option, not in a variable of this file, so that it
#survives the re-sourcing of the test helpers by every devtools::test() / load_all() of the session.
lcqc_browser_state <- function() {
  st <- getOption("lcqc.browser_state")
  if (!is.environment(st)) {
    st <- new.env(parent = emptyenv())
    options(lcqc.browser_state = st)
  }
  st
}

#--- Chrome processes and their profile folders ----------------------------------------------------------------

#Folder names as written by R, by a shell script and by Chrome itself, made comparable
lcqc_dir_key <- function(x) {
  x <- gsub("\\", "/", enc2utf8(as.character(x)), fixed = TRUE)
  x <- sub("/+$", "", gsub("^\"|\"$", "", x))
  if (.Platform$OS.type == "windows") tolower(x) else x
}

#TRUE for folders that lie inside 'root' (not 'root' itself, and no folder that merely starts with the same letters)
lcqc_in_root <- function(dir, root) {
  k <- lcqc_dir_key(dir)
  !is.na(k) & startsWith(k, paste0(lcqc_dir_key(root), "/")) & !grepl("/../", paste0(k, "/"), fixed = TRUE)
}

lcqc_is_chrome_name <- function(x) grepl("chrom|headless", x, ignore.case = TRUE)

#Is the R session with this process number and start time (seconds) still running? When that cannot be found out,
#it counts as running, so that its browser is left alone.
lcqc_owner_alive <- function(pid, born) {
  if (!requireNamespace("ps", quietly = TRUE)) return(TRUE)
  tryCatch({
    h <- ps::ps_handle(suppressWarnings(as.integer(pid)))
    ps::ps_is_running(h) && abs(as.numeric(ps::ps_create_time(h)) - born) < 2
  }, no_such_process = function(e) FALSE, error = function(e) TRUE)
}

#Process number and start time (whole seconds) of this R session
lcqc_browser_me <- function() c(Sys.getpid(), floor(as.numeric(ps::ps_create_time(ps::ps_handle()))))

#A new profile folder name for this R session: 'R<process number>-<start time>-<random letters>'
lcqc_browser_new_dir <- function(root) {
  me <- lcqc_browser_me()
  file.path(root, sprintf("R%.0f-%.0f-%s", me[1], me[2], substr(basename(tempfile("")), 1, 8)))
}

#The R session (process number, start time) that has put its name on a profile folder, or NULL. A test run does
#that with a Chrome started by start_chrome_for_tests.sh while it uses it (see lcqc_browser_adopt()).
lcqc_dir_owner <- function(dir) {
  f <- file.path(dir, "lcqc-owner")
  if (!file.exists(f)) return(NULL)
  v <- tryCatch(suppressWarnings(as.numeric(strsplit(readLines(f, n = 1L, warn = FALSE), " ", fixed = TRUE)[[1]])),
                error = function(e) NULL)
  if (length(v) == 2L && !anyNA(v)) v else NULL
}

#Has a profile folder of the tests' folder (given by its name) been left behind? Folders named by
#lcqc_browser_new_dir(): when their R session is gone. 'manual-<port>' (a Chrome started with
#start_chrome_for_tests.sh, which belongs to no R session): unless this test run is going to use that port, or a
#running R session has put its name on the folder ('owner', see lcqc_dir_owner()). Any other name: no. The tests
#never give another name, so such a folder (and a Chrome that runs in it) is not theirs and is left alone.
lcqc_dir_abandoned <- function(name, keep_port = 0L, alive = lcqc_owner_alive, owner = NULL) {
  m <- regmatches(name, regexec("^[Rr]([0-9]+)-([0-9]+)-[0-9A-Za-z]+$", name))[[1]]
  if (length(m) == 3L) return(!isTRUE(alive(as.numeric(m[2]), as.numeric(m[3]))))
  m <- regmatches(name, regexec("^manual-([0-9]+)$", name))[[1]]
  if (length(m) == 2L) {
    if (isTRUE(keep_port > 0) && as.numeric(m[2]) == keep_port) return(FALSE)
    return(is.null(owner) || !isTRUE(alive(owner[1], owner[2])))
  }
  FALSE
}

#The running Chrome processes that were started with a profile folder of their own ('--user-data-dir'): process
#number, parent, start time, profile folder, whether it is the main (browser) process, and its debugging port (NA
#if none). NULL when the 'ps' package is missing (chromote, which the browser tests need, installs it).
lcqc_chrome_table <- function() {
  if (!requireNamespace("ps", quietly = TRUE)) return(NULL)
  rows <- lapply(ps::ps_pids(), function(pid) tryCatch({
    h <- ps::ps_handle(pid)
    if (!lcqc_is_chrome_name(ps::ps_name(h))) return(NULL)
    cmd <- ps::ps_cmdline(h)
    dir <- sub("^--user-data-dir=", "", grep("^--user-data-dir=", cmd, value = TRUE))
    if (length(dir) != 1L) return(NULL)
    port <- suppressWarnings(as.integer(sub("^--remote-debugging-port=", "", grep("^--remote-debugging-port=", cmd, value = TRUE))))
    data.frame(pid = as.integer(pid), ppid = as.integer(ps::ps_ppid(h)), born = as.numeric(ps::ps_create_time(h)),
               dir = dir, browser = !any(grepl("^--type=", cmd)), port = if (length(port) == 1L) port else NA_integer_,
               stringsAsFactors = FALSE)
  }, error = function(e) NULL))
  rows <- rows[!vapply(rows, is.null, logical(1))]
  if (!length(rows)) {
    return(data.frame(pid = integer(0), ppid = integer(0), born = numeric(0), dir = character(0), browser = logical(0),
                      port = integer(0), stringsAsFactors = FALSE))
  }
  do.call(rbind, rows)
}

#The rows of a lcqc_chrome_table() that are left-overs of browser tests: the profile lies in a folder of 'root' that
#has been left behind (see lcqc_dir_abandoned()).
lcqc_chrome_orphans <- function(tab, root, keep_port = 0L, alive = lcqc_owner_alive) {
  if (is.null(tab) || !nrow(tab)) return(tab)
  lost <- lcqc_in_root(tab$dir, root)
  top <- sub("/.*$", "", substring(lcqc_dir_key(tab$dir), nchar(lcqc_dir_key(root)) + 2L))
  for (n in unique(top[lost])) {
    if (!lcqc_dir_abandoned(n, keep_port, alive, lcqc_dir_owner(file.path(root, n)))) lost[top == n] <- FALSE
  }
  tab[lost, , drop = FALSE]
}

#Ends the processes of a lcqc_chrome_table() (browser processes first; their helpers end with them). A process is
#ended only if it is still the same Chrome process as when the table was made. Returns the number ended.
lcqc_chrome_kill <- function(rows) {
  n <- 0L
  if (is.null(rows) || !nrow(rows) || !requireNamespace("ps", quietly = TRUE)) return(n)
  for (i in order(!rows$browser)) {
    done <- tryCatch({
      h <- ps::ps_handle(rows$pid[i])
      same <- abs(as.numeric(ps::ps_create_time(h)) - rows$born[i]) < 0.01 && lcqc_is_chrome_name(ps::ps_name(h))
      if (same) ps::ps_kill(h)
      same
    }, error = function(e) FALSE)
    n <- n + isTRUE(done)
  }
  n
}

#Ends every Chrome process whose profile is one of the folders 'dirs', after giving it up to 'wait' seconds to end
#by itself. Looks again afterwards, because a browser that is being ended may just have started another helper
#process. Returns the number of processes that had to be ended.
lcqc_chrome_end <- function(dirs, wait = 0) {
  keys <- lcqc_dir_key(dirs)
  end <- Sys.time() + wait
  n <- 0L
  for (round in 1:8) {
    repeat {
      tab <- lcqc_chrome_table()
      if (is.null(tab)) return(n)
      tab <- tab[lcqc_dir_key(tab$dir) %in% keys, , drop = FALSE]
      if (!nrow(tab) || Sys.time() >= end) break
      Sys.sleep(0.25)
    }
    if (!nrow(tab)) break
    n <- n + lcqc_chrome_kill(tab)
    Sys.sleep(0.25)
  }
  n
}

#Removes a profile folder (Chrome may hold its files for a moment after it has ended), then the tests' folder itself
#once it is empty
lcqc_browser_rmdir <- function(dir, root = lcqc_browser_root(), wait = 3) {
  if (!lcqc_in_root(dir, root)) return(invisible(FALSE))
  end <- Sys.time() + wait
  repeat {
    unlink(dir, recursive = TRUE, force = TRUE)
    if (dir.exists(dir) && .Platform$OS.type == "windows") {
      #R cannot remove files whose full name is longer than 260 characters; the Windows command can
      full <- normalizePath(dir, winslash = "\\", mustWork = FALSE)
      if (!startsWith(full, "\\\\")) {
        try(suppressWarnings(system2("cmd", c("/c", "rd", "/s", "/q", shQuote(paste0("\\\\?\\", full), type = "cmd")),
                                     stdout = FALSE, stderr = FALSE)), silent = TRUE)
      }
    }
    if (!dir.exists(dir) || Sys.time() > end) break
    Sys.sleep(0.25)
  }
  if (dir.exists(root) && !length(list.files(root, all.files = TRUE, no.. = TRUE))) unlink(root, recursive = TRUE)
  invisible(!dir.exists(dir))
}

#Start of a test run: end what an earlier, killed test run left behind, and remove its profile folders. Costs
#nothing when the tests' folder does not exist, which is the case unless browser tests were run. Returns the number
#of processes ended.
lcqc_browser_sweep <- function(root = lcqc_browser_root(), keep_port = lcqc_browser_external_port(),
                               table = lcqc_chrome_table, kill = lcqc_chrome_kill, alive = lcqc_owner_alive) {
  if (!dir.exists(root)) return(invisible(0L))
  tab <- table()
  if (is.null(tab)) return(invisible(0L))
  lost <- lcqc_chrome_orphans(tab, root, keep_port, alive)
  n <- kill(lost)
  if (n > 0L) {
    #look again (for a moment) at what is still running: a folder that a Chrome still uses is not removed
    end <- Sys.time() + 3
    repeat {
      tab <- table()
      if (is.null(tab) || !any(tab$pid %in% lost$pid) || Sys.time() > end) break
      Sys.sleep(0.25)
    }
  }
  used <- lcqc_dir_key(tab$dir)
  for (d in list.dirs(root, recursive = FALSE, full.names = TRUE)) {
    if (lcqc_dir_key(d) %in% used || !lcqc_dir_abandoned(basename(d), keep_port, alive, lcqc_dir_owner(d))) next
    lcqc_browser_rmdir(d, root)
  }
  if (dir.exists(root) && !length(list.files(root, all.files = TRUE, no.. = TRUE))) unlink(root, recursive = TRUE)
  invisible(n)
}

#--- The browser of this test run ------------------------------------------------------------------------------

#A port on this PC that nothing listens on (chosen without touching R's random number generator, so that the
#tests' random numbers are the same with and without browser tests)
lcqc_browser_free_port <- function() {
  first <- (Sys.getpid() * 31 + floor(as.numeric(Sys.time()) * 1000)) %% 20000
  for (port in 20000L + as.integer((first + (0:19) * 997) %% 20000)) {
    busy <- tryCatch({
      con <- socketConnection("127.0.0.1", port, open = "r+", blocking = TRUE, timeout = 1)
      close(con)
      TRUE
    }, error = function(e) FALSE, warning = function(w) FALSE)
    if (!busy) return(port)
  }
  stop("no free port was found for Chrome's debugging port")
}

#Waits until the Chrome with profile folder 'dir' answers on its debugging port (the answer must come from this
#Chrome: a browser process with this profile folder and this port must be running)
lcqc_browser_wait_port <- function(dir, port, timeout = 30) {
  end <- Sys.time() + timeout
  repeat {
    up <- tryCatch({
      con <- url(sprintf("http://127.0.0.1:%d/json/version", port), "rb")
      close(con)
      TRUE
    }, error = function(e) FALSE, warning = function(w) FALSE)
    if (up) {
      tab <- lcqc_chrome_table()
      ours <- !is.null(tab) && any(tab$browser & lcqc_dir_key(tab$dir) == lcqc_dir_key(dir) & tab$port %in% port)
      if (ours) return(invisible(port))
    }
    if (Sys.time() > end) stop("Chrome did not open its debugging port within ", timeout, " seconds")
    Sys.sleep(0.2)
  }
}

#lcqc_browser_stop() also runs when the R session ends without the end of a test run (registered once per session).
#There it only ends the Chrome processes by their profile folder ('session_end', see lcqc_browser_stop()).
lcqc_browser_session_end <- function(st) try(lcqc_browser_stop(st, session_end = TRUE), silent = TRUE)
lcqc_browser_at_exit <- function(st) {
  if (!isTRUE(st$finalizer)) {
    reg.finalizer(st, lcqc_browser_session_end, onexit = TRUE)
    st$finalizer <- TRUE
  }
  invisible(st)
}

#This test run uses a Chrome that is already running on a debugging port ('chromote': the connection to it). If it
#was started with start_chrome_for_tests.sh (its profile is 'manual-<port>' in the tests' folder), the R session puts
#its name on that folder, so that test runs of other R sessions leave the Chrome alone meanwhile, and
#lcqc_browser_stop() ends it when this run ends. Any other Chrome is only used.
lcqc_browser_adopt <- function(port, chromote = NULL) {
  st <- lcqc_browser_state()
  lcqc_browser_at_exit(st)
  st$chromote <- chromote
  st$external_port <- as.integer(port)
  st$root <- lcqc_browser_root()
  d <- file.path(st$root, paste0("manual-", st$external_port))
  if (dir.exists(d) && requireNamespace("ps", quietly = TRUE)) {
    try(writeLines(sprintf("%.0f %.0f", lcqc_browser_me()[1], lcqc_browser_me()[2]), file.path(d, "lcqc-owner")), silent = TRUE)
  }
  invisible(st)
}

#Starts the headless Chrome of the browser tests (once; later calls return at once) and makes it the browser that
#chromote and shinytest2 use. Returns the state: $ok is TRUE, or FALSE with the reason in $msg. A failed start is
#not repeated in the same R session.
lcqc_browser_start <- function() {
  if (!lcqc_browser_enabled()) return(list(ok = FALSE, msg = lcqc_browser_off_reason()))
  st <- lcqc_browser_state()
  if (identical(st$ok, FALSE)) return(st)
  alive <- !is.null(st$chromote) && isTRUE(tryCatch(st$chromote$is_alive(), error = function(e) FALSE))
  if (isTRUE(st$ok) && alive) {
    chromote::set_default_chromote_object(st$chromote)
    return(st)
  }
  if (isTRUE(st$ok)) lcqc_browser_stop(st, restart = TRUE)  #the browser has ended meanwhile: clean up, start another
  st$starts <- (if (is.null(st$starts)) 0L else st$starts) + 1L
  if (st$starts > 3L) {
    st$ok <- FALSE
    st$msg <- "Chrome ended unexpectedly several times"
    return(st)
  }
  lcqc_browser_at_exit(st)
  if (!is.null(st$chromote)) {
    #(the connection to a Chrome on a debugging port that was used before and has ended)
    try(suppressMessages(st$chromote$close()), silent = TRUE)
    rm("chromote", envir = st)
  }
  msg <- tryCatch({
    for (pk in c("chromote", "processx", "ps")) {
      if (!requireNamespace(pk, quietly = TRUE)) stop("package '", pk, "' is not installed")
    }
    chrome <- chromote::find_chrome()
    if (is.null(chrome) || !nzchar(chrome)) stop("Google Chrome (or Chromium) was not found")
    st$root <- lcqc_browser_root()
    st$dir <- lcqc_browser_new_dir(st$root)
    dir.create(st$dir, recursive = TRUE, showWarnings = FALSE)
    #(a test browser needs no updates of Chrome's own components, no sync and no other background downloads)
    own <- c(paste0("--user-data-dir=", st$dir), "--no-first-run", "--no-default-browser-check",
             "--disable-component-update", "--disable-background-networking", "--disable-sync", "--disable-default-apps")
    #should chromote ever start a Chrome by itself later in this R session, it gets the same profile folder
    st$old_args <- chromote::get_chrome_args()
    chromote::set_chrome_args(c(chromote::default_chrome_args(), own))
    st$port <- lcqc_browser_free_port()
    st$process <- processx::process$new(chrome, c("--headless", paste0("--remote-debugging-port=", st$port),
                                                  paste0("--remote-allow-origins=http://127.0.0.1:", st$port),
                                                  chromote::default_chrome_args(), own), supervise = TRUE)
    lcqc_browser_wait_port(st$dir, st$port)
    st$chromote <- chromote::Chromote$new(browser = chromote::ChromeRemote$new(host = "127.0.0.1", port = st$port))
    chromote::set_default_chromote_object(st$chromote)
    NULL
  }, error = function(e) conditionMessage(e))
  if (is.null(msg)) {
    st$ok <- TRUE
  } else {
    lcqc_browser_stop(st, restart = TRUE)
    st$ok <- FALSE
    st$msg <- msg
  }
  st
}

#The app folder as a temporary copy (made once per test run): the app writes its merged translation file into the
#folder it runs from, which must not be the package's own folder
lcqc_browser_app_copy <- function(app_dir) {
  st <- lcqc_browser_state()
  if (is.null(st$app_copy) || !dir.exists(st$app_copy)) {
    to <- tempfile("lcqc-app-")
    dir.create(to)
    file.copy(app_dir, to, recursive = TRUE)
    st$app_copy <- file.path(to, basename(app_dir))
  }
  st$app_copy
}

#End of the test run (and of the R session): close the browser of the tests, end whatever is left of it, and remove
#its profile folder. A Chrome started with start_chrome_for_tests.sh that the run used is ended as well; any other
#Chrome on a debugging port is left running.
#'session_end' (the R session is ending and no test run closed the browser): the browser is not asked to close and
#nothing of chromote or processx is called. At that moment R may already have closed their objects, and using them
#then makes R crash, which would leave the browser running. The Chrome processes are ended by their profile folder
#alone, which needs none of these objects.
lcqc_browser_stop <- function(st = lcqc_browser_state(), restart = FALSE, session_end = FALSE) {
  #our own Chrome is asked to close; one we did not start is not
  asked <- !session_end && !is.null(st$dir) && !is.null(st$chromote)
  if (!session_end && !is.null(st$chromote)) {
    if (asked) try(st$chromote$Browser$close(wait_ = FALSE), silent = TRUE)
    try(suppressMessages(st$chromote$close()), silent = TRUE)
  }
  root <- if (is.null(st$root)) lcqc_browser_root() else st$root
  dirs <- st$dir
  if (isTRUE(st$external_port > 0)) dirs <- c(dirs, file.path(root, paste0("manual-", st$external_port)))
  if (length(dirs)) {
    lcqc_chrome_end(dirs, wait = if (asked) 3 else 0)
    for (d in dirs) lcqc_browser_rmdir(d, root)
  }
  if (!session_end) {
    if (!is.null(st$process)) try(st$process$kill(), silent = TRUE)
    if (!is.null(st$old_args)) try(chromote::set_chrome_args(st$old_args), silent = TRUE)
  }
  if (!is.null(st$app_copy)) unlink(dirname(st$app_copy), recursive = TRUE, force = TRUE)
  done <- c("chromote", "process", "port", "root", "dir", "old_args", "external_port", "app_copy", if (!restart) "starts")
  rm(list = intersect(done, ls(st)), envir = st)
  if (isTRUE(st$ok)) rm("ok", envir = st)
  invisible(TRUE)
}
