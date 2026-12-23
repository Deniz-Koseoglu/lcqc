# LCQC desktop entry point.
#
# Started (hidden) by LCQC.exe as:  R\bin\x64\Rscript.exe --no-save --no-restore app\launch.R
# with a sanitised environment (see desktop/launcher/LCQC-launcher.cs, SetupEnvironment):
#   LCQC_PORT          port to listen on (127.0.0.1 only)
#   LCQC_TOKEN         random per-launch access key; the launcher opens http://127.0.0.1:<port>/?token=<key>
#   LCQC_UI            how the launcher shows the app: "webview" | "browser" | "smoke" (only logged here)
#   LCQC_DESKTOP=1     marks the desktop build
#   R_LIBS_USER, R_PROFILE_USER, R_ENVIRON_USER  point nowhere -> only the bundled library is used
#   LCQC_DATA_DIR      per-PC data folder of the database (preferences.json, outbox\, cache\), always an ASCII path
#   LCQC_DOCUMENTS_B64 the Documents folder (base64 of UTF-8), default place of "Create in Documents"
#   LCQC_DB_PATH       (only when IT set it) the database to use when the user has chosen none
#   LCQC_INSTALL_DIR   the app folder (site-settings.json there may name the database, for IT)
# The app reads these itself (inst/shiny-app/utils/db_prefs.R); the database's background processes (callr) inherit
# them and this R's library, and end with R (the launcher's job object).
#
# Everything printed here goes to %LOCALAPPDATA%\LCQC\desktop\logs\*.log. Lines the launcher acts on
# (one per line, on stderr): LCQC_READY, "Session opened/closed (<n> open).", "Rejected a session ...",
# LCQC_SESSION_ERROR <message>, LCQC_STOPPING <reason>.
#
# Lifetime: R stops by itself once the last app window has been closed (after a short grace period, so a
# page reload does not kill it), or if no window ever connects, or at once when the launcher calls
# /__lcqc/quit. When the last window's session was closed by an app error, R stays up longer, so the
# user can reload. The launcher then exits too. In window (WebView2) mode the launcher sets
# LCQC_IDLE_GRACE=600: it always stops R through /__lcqc/quit, so the idle stop is only a safety
# net for a launcher that was killed.

local({
  t0 <- Sys.time()
  port <- as.integer(Sys.getenv("LCQC_PORT", "0"))
  if (is.na(port) || port <= 0L) stop("LCQC_PORT is not set; start LCQC through LCQC.exe.")
  # The launcher sends 32 hex characters; insist only on what a cookie and a query string can carry as-is.
  token <- Sys.getenv("LCQC_TOKEN", "")
  if (!grepl("^[0-9A-Za-z]{16,}$", token)) stop("LCQC_TOKEN is not set; start LCQC through LCQC.exe.")
  # Keep the key out of every child process and anything that dumps the environment.
  Sys.unsetenv("LCQC_TOKEN")

  # Only the bundled library (R_HOME/library); never a user's own R library.
  .libPaths(.Library)

  options(
    warn = 1,                                   # warnings straight to the log
    shiny.launch.browser = FALSE,
    # Non-interactive R would write stray plots to Rplots.pdf in the working directory; use a null device.
    device = function(...) grDevices::pdf(file = NULL)
  )

  cat(sprintf("LCQC_UI=%s\n", Sys.getenv("LCQC_UI", "(not set)")))

  grace_s <- as.numeric(Sys.getenv("LCQC_IDLE_GRACE", "20"))        # after the last window closed
  first_s <- as.numeric(Sys.getenv("LCQC_FIRST_CONNECT", "900"))    # no window ever connected
  error_s <- as.numeric(Sys.getenv("LCQC_ERROR_KEEPALIVE", "600"))  # last window closed by an app error

  cat(sprintf("LCQC desktop | R %s | %s | library %s\n", getRversion(), R.home(), .Library))
  cat(sprintf("Database: data folder %s%s\n", Sys.getenv("LCQC_DATA_DIR", "(none: preferences for this session only)"),
              if (nzchar(Sys.getenv("LCQC_DB_PATH"))) paste0(" | LCQC_DB_PATH ", Sys.getenv("LCQC_DB_PATH")) else ""))

  if (!requireNamespace("lcqc", quietly = TRUE)) stop("The lcqc package is missing from the bundle.")
  cat(sprintf("lcqc %s\n", as.character(utils::packageVersion("lcqc"))))
  app_dir <- system.file("shiny-app", package = "lcqc")
  if (!nzchar(app_dir) || !file.exists(file.path(app_dir, "app.R"))) stop("lcqc's shiny-app folder is missing.")

  # Build the app object now: shinyAppDir() sources app.R immediately (attaches the packages, sources the
  # modules), so the first browser request is fast.
  app <- shiny::shinyAppDir(app_dir)
  cat(sprintf("App loaded in %.1f s\n", as.numeric(difftime(Sys.time(), t0, units = "secs"))))

  # ---- count open browser sessions, to stop R when the user closes the app window ----------------
  # Event-driven on purpose: no recurring timer, and a pending stop timer is cancelled as soon as a window
  # (re)connects. (Shiny's service loop treats later::next_op_secs() as milliseconds, so a pending later()
  # op makes it wake every few ms while idle as its deadline approaches.)
  st <- new.env()
  st$n <- 0L; st$gen <- 0L; st$cancel_stop <- NULL; st$stopping <- FALSE
  # Whether the session that closed LAST ended because of an app error: then the user is looking at
  # "Disconnected from the server" and should still be able to reload, so R waits error_s instead of grace_s.
  # Set by every close, not sticky: an error in a window closed earlier must not keep R up for 10 minutes
  # after the user cleanly closes the remaining one.
  st$err_wait <- FALSE

  stop_app <- function(why) {
    if (st$stopping) return(invisible(NULL))
    st$stopping <- TRUE
    message("LCQC_STOPPING ", why)   # stderr = unbuffered; the launcher reads it
    shiny::stopApp(invisible(0))
  }
  disarm_stop <- function() {
    if (is.function(st$cancel_stop)) st$cancel_stop()
    st$cancel_stop <- NULL
  }
  # One-shot stop timer. Same generation when it fires = no window opened or closed in the meantime.
  arm_stop <- function(delay, why) {
    disarm_stop()
    g <- st$gen
    st$cancel_stop <- later::later(function() {
      st$cancel_stop <- NULL
      if (st$n <= 0L && st$gen == g) stop_app(why)
    }, delay)
  }

  # ---- access key ----------------------------------------------------------------------------------
  # Any program or web page on this PC can reach 127.0.0.1:<port>. So the launcher opens /?token=<key>; that
  # is answered with a redirect to / that stores the key in a cookie (and drops it from the address bar and
  # history). The page "/" and every session (WebSocket, checked below) then require that cookie, and the
  # quit endpoint requires the key itself. Static files (www/, shiny's JS/CSS) stay open: they hold no data.
  # Cookies ignore the port, hence one cookie name per port. The key is never logged.
  cookie_name <- sprintf("lcqc_%d", port)
  same_key <- function(x) {
    if (!is.character(x) || length(x) != 1L || is.na(x)) return(FALSE)
    a <- charToRaw(x); b <- charToRaw(token)
    # Every byte is compared (no early exit), so timing does not tell how much of a guess was right.
    length(a) == length(b) && !any(as.logical(xor(a, b)))
  }
  query_key <- function(req) {
    q <- req$QUERY_STRING
    if (is.null(q) || !nzchar(q)) return(NULL)
    tryCatch(shiny::parseQueryString(q)$token, error = function(e) NULL)
  }
  cookie_ok <- function(cookie) {
    if (!is.character(cookie) || length(cookie) != 1L || is.na(cookie) || !nzchar(cookie)) return(FALSE)
    kv <- trimws(strsplit(cookie, ";", fixed = TRUE)[[1]])
    pre <- paste0(cookie_name, "=")
    # A stale cookie from an earlier launch on the same port may be sent alongside the current one.
    any(vapply(substring(kv[startsWith(kv, pre)], nchar(pre) + 1L), same_key, logical(1)))
  }

  no_store <- list(`Cache-Control` = "no-store")
  page_403 <- paste0(
    "<!DOCTYPE html><html><head><meta charset=\"utf-8\"><title>LCQC</title></head>",
    "<body style=\"font-family:'Segoe UI',sans-serif;margin:3em;color:#333\">",
    "<p>This LCQC window can only be opened from the LCQC program on this computer.</p>",
    "</body></html>")

  # shinyAppDir() serves www/ as an httpuv static path with indexhtml = FALSE and fallthrough = TRUE, so
  # "/" and unknown paths always reach this R handler (verified against shiny 1.11.1).
  orig_http <- app$httpHandler
  if (!is.function(orig_http)) stop("Cannot install the access-key check (unexpected shiny app object).")
  app$httpHandler <- function(req) {
    path <- if (is.null(req$PATH_INFO)) "" else req$PATH_INFO
    if (path %in% c("", "/")) {
      if (same_key(query_key(req))) {
        return(shiny::httpResponse(302L, "text/plain; charset=UTF-8", "", headers = c(no_store, list(
          Location = "/",
          `Set-Cookie` = sprintf("%s=%s; Path=/; HttpOnly; SameSite=Strict", cookie_name, token)))))
      }
      if (!cookie_ok(req$HTTP_COOKIE)) {
        message("Rejected a page request without the access key.")
        return(shiny::httpResponse(403L, "text/html; charset=UTF-8", page_403, headers = no_store))
      }
    } else if (identical(path, "/__lcqc/quit")) {
      if (!same_key(query_key(req)))
        return(shiny::httpResponse(403L, "text/plain; charset=UTF-8", "forbidden", headers = no_store))
      # Answer first, stop a moment later: stopApp() closes the server, and a stop on the very next turn of
      # the event loop could cut the connection before httpuv has flushed this 200 to the launcher, which
      # would then report the quit as failed.
      later::later(function() stop_app("Quit requested by LCQC."), 0.25)
      return(shiny::httpResponse(200L, "text/plain; charset=UTF-8", "stopping", headers = no_store))
    }
    orig_http(req)
  }

  # ---- app errors that close a session --------------------------------------------------------------
  # The launcher shows the message and offers a reload. One line (it reads line by line), <= ~300 chars.
  report_error <- function(e) {
    msg <- tryCatch({
      m <- gsub("[[:space:]]+", " ", trimws(conditionMessage(e)))
      if (nchar(m) > 300L) paste0(substr(m, 1L, 297L), "...") else m
    }, error = function(e2) "")
    message("LCQC_SESSION_ERROR ", if (nzchar(msg)) msg else "(no message)")
  }
  # Registered globally (outside any session) so it covers every session. An error in an observer closes
  # the session (shiny marks it "shiny.error.fatal"); errors in outputs are only shown in place and the
  # session stays, so those are not reported. (The callback runs with no reactive domain, so it cannot tell
  # which session failed: the session-level handler in the server wrapper below marks that.)
  shiny::onUnhandledError(function(e) if (inherits(e, "shiny.error.fatal")) report_error(e), session = NULL)

  # Only the app's own window may open a session: a WebSocket to 127.0.0.1 can be opened from ANY web page
  # the user visits, and neither Shiny nor httpuv checks its Origin. (Host check: DNS-rebinding defence.)
  # The access-key cookie on the WebSocket handshake also shuts out other programs on this PC.
  ok_origin <- tolower(sprintf(c("http://127.0.0.1:%d", "http://localhost:%d"), port))
  ok_host <- tolower(sprintf(c("127.0.0.1:%d", "localhost:%d"), port))

  orig_source <- app$serverFuncSource
  # Without this hook every session would be served WITHOUT the origin/access-key check above (and R would
  # never stop by itself), so refuse to start rather than run open to any page or program on this PC.
  if (!is.function(orig_source))
    stop("Cannot install the session access-key check (unexpected shiny app object).")
  app$serverFuncSource <- function(...) {
    srv <- orig_source(...)
    function(input, output, session) {
      rq <- session$request   # the WebSocket handshake request (headers as HTTP_*)
      org <- tolower(if (is.null(rq$HTTP_ORIGIN)) "" else rq$HTTP_ORIGIN)
      hst <- tolower(if (is.null(rq$HTTP_HOST)) "" else rq$HTTP_HOST)
      key_ok <- cookie_ok(rq$HTTP_COOKIE)
      if (!(org %in% ok_origin) || !(hst %in% ok_host) || !key_ok) {
        message(sprintf("Rejected a session from origin '%s' (host '%s')%s.", org, hst,
                        if (key_ok) "" else " without the access key"))   # stderr = unbuffered
        session$close()
        return(invisible(NULL))
      }
      st$n <- st$n + 1L; st$gen <- st$gen + 1L
      disarm_stop()
      # Session-level handlers run before the global one above, so this session is marked before its
      # error is reported and long before onSessionEnded (the close is asynchronous).
      failed <- FALSE
      shiny::onUnhandledError(function(e) if (inherits(e, "shiny.error.fatal")) failed <<- TRUE, session = session)
      session$onSessionEnded(function() {
        st$n <- st$n - 1L; st$gen <- st$gen + 1L
        st$err_wait <- failed
        message(sprintf("Session closed (%d open).", st$n))
        if (st$n <= 0L) {
          if (st$err_wait) {
            message(sprintf("The window was closed by an app error; LCQC stays up %.0f s for a reload.", error_s))
            arm_stop(error_s, "No reload after an app error.")
          } else {
            arm_stop(grace_s, "Last window closed.")
          }
        }
      })
      message(sprintf("Session opened (%d open).", st$n))   # the launcher's --smoke-test watches these lines
      # An error in the server function itself (e.g. a module failing at start-up) closes the session too,
      # but shiny 1.11.1 does not pass it to onUnhandledError: report and mark it the same way. (A
      # calling handler only sees errors that nothing inside the app catches; req() stays silent.)
      withCallingHandlers(
        srv(input = input, output = output, session = session),
        error = function(e) if (!inherits(e, "shiny.silent.error")) { failed <<- TRUE; report_error(e) })
    }
  }

  # later() callbacks only run inside runApp()'s service loop, i.e. once httpuv is listening.
  later::later(function() {
    message(sprintf("LCQC_READY port=%d after %.1f s", port, as.numeric(difftime(Sys.time(), t0, units = "secs"))))
    if (st$gen == 0L) arm_stop(first_s, "No window connected.")
  }, 0)

  shiny::runApp(app, port = port, host = "127.0.0.1", launch.browser = FALSE, quiet = FALSE)
  cat("LCQC stopped.\n")
})
