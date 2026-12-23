# Build the LCQC Windows desktop bundle (no R needed on the user's PC).
#
#   Rscript desktop/build_desktop.R [options]          (run from the package root, on Windows x64)
#
# lcqc itself is always installed into the bundle from a clean `R CMD build` tarball of this source tree
# (it is pure R: nothing to compile, no Rtools needed).
#
# Options
#   --out=DIR             build folder (default: <drive of the package>:\LCQC-desktop-build - kept short)
#   --library=DIR         take every package that is not part of R itself ONLY from DIR - normally the library
#                           a previous release saved with --freeze - so a rebuild bundles exactly the same package
#                           builds. Base packages always come from R home; recommended ones from DIR if there,
#                           else from R home. Refused if DIR's packages were built for another R x.y.
#   --freeze[=DIR]        after a successful build, save the bundled packages (all but base R and lcqc)
#                           plus the package manifest into DIR (default <out>\library-<ver>; must not exist yet)
#   --webview2=VER        WebView2 SDK NuGet version for the app window (default 1.0.4370.26, sha256-pinned);
#                           any other version also needs --webview2-sha256=<sha256 of its .nupkg>
#   --update-url=URL      feed the app checks for a newer version (at most once a day); default: the GitHub
#                           "latest release" API of Deniz-Koseoglu/lcqc; none = no update checks
#   --download-url=URL    page the "new version" notice opens (default: the release page named by the feed)
#   --sign-thumbprint=TP  Authenticode-sign the app with this code-signing certificate (SHA1 thumbprint of a
#                           certificate in CurrentUser\My or LocalMachine\My - USB-token certificates appear there)
#   --sign-cmd="CMD"      or sign with this command (cloud signing services), run once per file; {file} is
#                           replaced by the quoted path of the file to sign (do not add quotes around it)
#   --timestamp-url=URL   RFC 3161 timestamp server for --sign-thumbprint (default http://timestamp.digicert.com;
#                           none = no timestamp, signatures then die with the certificate)
#   --sign-test           accept a certificate this PC does not trust (testing with a self-signed certificate)
#   --iscc=PATH           Inno Setup compiler (ISCC.exe); default: the portable <out>\tools\InnoSetup, then an
#                           installed Inno Setup 6, then 7 (the build stops if none is found - pass
#                           --no-installer to build without one)
#   --no-installer        skip the Inno Setup installer
#   --no-zip              skip the portable .zip
#   --no-test             skip the smoke test + self-test of the staged bundle
#   --sources             also download the source code of everything bundled (R, every R package at the
#                           bundled version, lcqc itself from GitHub) into <out>/sources - host it next to
#                           the installer to meet the GPL/LGPL "corresponding source" duty (~300 MB; needs
#                           internet, and this commit pushed to GitHub - ideally tagged v<ver>)
#
# Result (in --out):
#   stage/LCQC/                    the app folder (LCQC.exe + WebView2 DLLs + R/ + app/)
#   LCQC-<ver>-win64-setup.exe     per-user installer (no admin rights needed)   [needs Inno Setup 6]
#   LCQC-<ver>-win64-portable.zip  unzip anywhere and double-click LCQC.exe
#   LCQC-<ver>-packages.csv        manifest of the bundled R packages (also app\packages.csv), without this PC's
#                                  folders (the full one stays in cache\LCQC-<ver>-packages-full.csv)
#   library-<ver>/                 only with --freeze
#
# Memory: this script is mostly file copying. The two tests each start ONE R session that loads the app
# (~1 GB while it runs); they run one after the other.

# Packages the bundle must have. The app starts without some of them (without DBI or RSQLite the Database tab only
# says "not available"), so a build PC that lacks one would ship a crippled app without any error: the build stops
# instead, when one is not installed and again when one is not in the bundled library (design/phase2_database_spec.md
# section 6). They are bundled even if the code scan below misses them. desktop/app/selftest.R checks the same list
# (keep the two in step).
required_pkgs <- c("shiny", "DT", "plotly", "shinyFiles", "shinyjs", "shinyalert", "htmltools", "jsonlite", "callr",
                   "processx", "later", "DBI", "RSQLite", "readxl", "digest", "stringi")

# Stops with a clear message when one of 'pkgs' is not an installed package in the library folder 'lib' (a folder
# <lib>/<pkg> whose DESCRIPTION names the package and has the "Built" field that installing adds); 'what' names the
# library in the message. Returns 'pkgs' invisibly.
check_required_pkgs <- function(lib, pkgs = required_pkgs, what = lib) {
  installed <- vapply(pkgs, function(p) {
    f <- file.path(lib, p, "DESCRIPTION")
    d <- if (file.exists(f)) tryCatch(read.dcf(f, fields = c("Package", "Built")), error = function(e) NULL)
    !is.null(d) && identical(unname(d[1, "Package"]), p) && !is.na(d[1, "Built"])
  }, logical(1))
  miss <- pkgs[!installed]
  if (length(miss))
    stop(sprintf("Required package%s missing from %s: %s. The app needs %s (see required_pkgs in desktop/build_desktop.R).",
                 if (length(miss) > 1) "s" else "", what, paste(miss, collapse = ", "),
                 if (length(miss) > 1) "them" else "it"), call. = FALSE)
  invisible(pkgs)
}

local({
  if (.Platform$OS.type != "windows" || R.version$arch != "x86_64") stop("Build on 64-bit Windows.")

  # ------------------------------------------------------------------------------------------- options
  args <- commandArgs(trailingOnly = TRUE)
  opt <- function(name, default = NULL) {
    hit <- grep(paste0("^--", name, "(=|$)"), args, value = TRUE)
    if (!length(hit)) return(default)
    v <- sub(paste0("^--", name, "=?"), "", hit[length(hit)])
    if (!nzchar(v)) TRUE else v
  }
  np <- function(p) normalizePath(p, winslash = "\\", mustWork = FALSE)
  shQuote <- function(x) base::shQuote(x, type = "cmd")   # double quotes for cmd/robocopy, whatever the default

  repo <- np(getwd())
  if (!file.exists(file.path(repo, "DESCRIPTION")) || !dir.exists(file.path(repo, "desktop")))
    stop("Run this from the lcqc package root (the folder with DESCRIPTION and desktop/).")
  desc <- read.dcf(file.path(repo, "DESCRIPTION"))
  if (desc[1, "Package"] != "lcqc") stop("DESCRIPTION is not lcqc's.")
  version <- unname(desc[1, "Version"])

  # Short default path on the package's drive: deep R package trees under a long build path can exceed
  # Windows' 260-character limit (R itself then fails to open files during the tests).
  out_dir <- np(opt("out", file.path(substr(repo, 1, 3), "LCQC-desktop-build")))
  do_installer <- is.null(opt("no-installer"))
  do_zip <- is.null(opt("no-zip"))
  do_test <- is.null(opt("no-test"))
  do_sources <- !is.null(opt("sources"))
  if (!grepl("^[0-9A-Za-z.+-]+$", version)) stop("Unexpected Version in DESCRIPTION: ", version)

  # Reproducible package set: --library=DIR (packages from DIR only), --freeze[=DIR] (save this build's).
  lib_dir <- opt("library")
  if (isTRUE(lib_dir)) stop("--library needs a folder: --library=DIR")
  if (!is.null(lib_dir)) {
    lib_dir <- np(lib_dir)
    if (!dir.exists(lib_dir)) stop("--library=", lib_dir, " does not exist")
  }
  freeze_dir <- opt("freeze")
  if (isTRUE(freeze_dir)) freeze_dir <- file.path(out_dir, paste0("library-", version))
  if (!is.null(freeze_dir)) freeze_dir <- np(freeze_dir)

  # WebView2 SDK (the launcher's app window). Pinned by the sha256 of the .nupkg, so neither a tampered
  # download nor a tampered cache can slip into the bundle; another version must come with its own hash.
  wv_pins <- c("1.0.4370.26" = "1c0dacac84b70109b3fd42f90c53a0ba942abc3a87590d7a4e0ccd86e4a06cf4")
  wv_ver <- opt("webview2", "1.0.4370.26")
  if (isTRUE(wv_ver) || !grepl("^[0-9]+(\\.[0-9]+){1,3}(-[0-9A-Za-z.-]+)?$", wv_ver)) stop("--webview2=VERSION, e.g. --webview2=1.0.4370.26")
  wv_sha <- opt("webview2-sha256", if (wv_ver %in% names(wv_pins)) wv_pins[[wv_ver]] else NULL)
  if (is.null(wv_sha) || isTRUE(wv_sha))
    stop("WebView2 SDK ", wv_ver, " is not pinned in this script: also pass --webview2-sha256=<sha256 of ",
         "microsoft.web.webview2.", wv_ver, ".nupkg> (download it from nuget.org and run: certutil -hashfile <file> SHA256).")
  wv_sha <- tolower(wv_sha)
  if (!grepl("^[0-9a-f]{64}$", wv_sha)) stop("--webview2-sha256 must be 64 hex digits")

  # Update check compiled into the launcher (BuildInfo.UpdateUrl / DownloadUrl; "" = off / use the feed's page).
  # Only plain https URLs: they are pasted into C# string literals and must not need escaping.
  gh_repo <- "Deniz-Koseoglu/lcqc"
  url_opt <- function(name, default) {
    u <- opt(name, default)
    if (isTRUE(u) || identical(tolower(u), "none")) return("")
    if (nzchar(u) && !grepl('^https://[^"\\s\\\\\\x00-\\x1f]+$', u, perl = TRUE)) stop("--", name, " must be an https:// URL or none")
    u
  }
  update_url <- url_opt("update-url", sprintf("https://api.github.com/repos/%s/releases/latest", gh_repo))
  download_url <- url_opt("download-url", "")

  # Code signing (desktop/DEVELOPER.md, "Code signing"). Thumbprint mode signs here with signtool.exe (Windows SDK)
  # or PowerShell; command mode runs the user's command (cloud signing services) once per file.
  sign_tp <- opt("sign-thumbprint")
  sign_cmd <- opt("sign-cmd")
  sign_test <- !is.null(opt("sign-test"))
  ts_url <- opt("timestamp-url", "http://timestamp.digicert.com")
  if (isTRUE(ts_url) || identical(tolower(ts_url), "none")) ts_url <- ""
  if (isTRUE(sign_tp) || isTRUE(sign_cmd)) stop("--sign-thumbprint=TP and --sign-cmd=\"...\" need a value")
  if (!is.null(sign_tp) && !is.null(sign_cmd)) stop("Use --sign-thumbprint or --sign-cmd, not both.")
  if (!is.null(sign_tp)) {
    # Thumbprints copied from the certificate dialog carry spaces and often an invisible U+200E mark.
    sign_tp <- toupper(gsub("[^0-9A-Fa-f]", "", sign_tp))
    if (nchar(sign_tp) != 40) stop("--sign-thumbprint must be the certificate's SHA1 thumbprint (40 hex digits)")
  }
  if (!is.null(sign_cmd) && !grepl("{file}", sign_cmd, fixed = TRUE)) stop("--sign-cmd must contain {file} (the file to sign)")
  if (nzchar(ts_url) && !grepl('^https?://[^"\\s\\\\\\x00-\\x1f]+$', ts_url, perl = TRUE)) stop("--timestamp-url must be an http(s) URL or none")
  do_sign <- !is.null(sign_tp) || !is.null(sign_cmd)
  if (sign_test && !do_sign) stop("--sign-test needs --sign-thumbprint or --sign-cmd")

  cache <- file.path(out_dir, "cache")
  stage <- file.path(out_dir, "stage", "LCQC")
  dir.create(cache, recursive = TRUE, showWarnings = FALSE)

  t_start <- Sys.time()
  step <- function(...) cat(sprintf("\n==> [%5.0fs] %s\n", as.numeric(difftime(Sys.time(), t_start, units = "secs")), paste0(...)))
  info <- function(...) cat("    ", ..., "\n", sep = "")

  robocopy <- function(from, to, exclude_dirs = character(), exclude_files = character()) {
    a <- c(shQuote(np(from)), shQuote(np(to)), "/E", "/NFL", "/NDL", "/NJH", "/NJS", "/NP", "/R:1", "/W:1", "/MT:8")
    if (length(exclude_dirs)) a <- c(a, "/XD", shQuote(np(exclude_dirs)))
    if (length(exclude_files)) a <- c(a, "/XF", shQuote(exclude_files))
    rc <- suppressWarnings(system2("robocopy", a, stdout = FALSE, stderr = FALSE))
    if (rc >= 8) stop(sprintf("robocopy failed (%d): %s -> %s", rc, from, to))
    invisible(rc)
  }
  dir_mb <- function(d) sum(file.info(list.files(d, recursive = TRUE, full.names = TRUE, all.files = TRUE))$size, na.rm = TRUE) / 1024^2
  sha256 <- function(f) tolower(gsub("\\s", "", system2("certutil", c("-hashfile", shQuote(f), "SHA256"), stdout = TRUE)[2]))
  r_xy <- paste(R.version$major, sub("\\..*$", "", R.version$minor), sep = ".")   # e.g. "4.5"

  # Read-only git queries. Never waits for credentials (no terminal prompt, Git Credential Manager told not to ask).
  git <- function(...) {
    if (!nzchar(Sys.which("git"))) return(NULL)
    # HOME: R on Windows sets it to Documents, so git would miss the user's ~/.gitconfig (e.g. safe.directory).
    old <- Sys.getenv(c("GIT_TERMINAL_PROMPT", "GCM_INTERACTIVE", "HOME"), unset = NA)
    Sys.setenv(GIT_TERMINAL_PROMPT = "0", GCM_INTERACTIVE = "never")
    if (nzchar(Sys.getenv("USERPROFILE"))) Sys.setenv(HOME = Sys.getenv("USERPROFILE"))
    on.exit(for (k in names(old)) if (is.na(old[[k]])) Sys.unsetenv(k) else do.call(Sys.setenv, as.list(old[k])))
    out <- tryCatch(suppressWarnings(system2("git", c("-C", shQuote(repo), ...), stdout = TRUE, stderr = FALSE, timeout = 60)),
                    error = function(e) structure(character(), status = 1L))
    if (!is.null(attr(out, "status")) && attr(out, "status") != 0) NULL else out
  }

  # Authenticode checks through Windows PowerShell 5.1 (part of every Windows). File lists and results travel
  # through UTF-8 files, so paths with non-ASCII characters survive (the console code page would mangle them).
  ps_exe <- np(file.path(Sys.getenv("WINDIR"), "System32", "WindowsPowerShell", "v1.0", "powershell.exe"))
  ps_file <- function(script, args = character(), ...)
    system2(ps_exe, c("-NoProfile", "-NonInteractive", "-ExecutionPolicy", "Bypass", "-File", shQuote(np(script)), args), ...)
  sigcheck_ps1 <- file.path(cache, "sigcheck.ps1")
  writeLines(r"---(# Generated by desktop/build_desktop.R. Writes the Authenticode status of each file listed (one per
# line, UTF-8) in -ListFile to -OutFile, in the same order: Status<TAB>SignerThumbprint<TAB>SignerSubject.
param([Parameter(Mandatory = $true)][string]$ListFile, [Parameter(Mandatory = $true)][string]$OutFile)
$ErrorActionPreference = 'Stop'
$utf8 = New-Object System.Text.UTF8Encoding $false
$out = New-Object System.Collections.Generic.List[string]
foreach ($f in [System.IO.File]::ReadAllLines($ListFile, $utf8)) {
  try {
    $s = Get-AuthenticodeSignature -LiteralPath $f
    $c = $s.SignerCertificate
    if ($c) { $out.Add(("{0}`t{1}`t{2}" -f $s.Status, $c.Thumbprint, ($c.Subject -replace '[\t\r\n]', ' '))) }
    else { $out.Add(("{0}`t`t" -f $s.Status)) }
  } catch {
    $out.Add(("Error`t`t" + ($_.Exception.Message -replace '[\t\r\n]', ' ')))
  }
}
[System.IO.File]::WriteAllLines($OutFile, $out, $utf8))---", sigcheck_ps1)
  # data.frame(file, status = Valid / NotSigned / HashMismatch / UnknownError / NotTrusted / ..., thumbprint, subject)
  sig_status <- function(files) {
    if (!length(files)) return(data.frame(file = character(), status = character(), thumbprint = character(), subject = character()))
    lst <- file.path(cache, "sigcheck-in.txt"); res <- file.path(cache, "sigcheck-out.txt")
    unlink(res)
    writeLines(enc2utf8(np(files)), lst, useBytes = TRUE)
    rc <- ps_file(sigcheck_ps1, c("-ListFile", shQuote(np(lst)), "-OutFile", shQuote(np(res))))
    r <- if (file.exists(res)) readLines(res, encoding = "UTF-8", warn = FALSE) else character()
    if (rc != 0 || length(r) != length(files)) stop("Checking Authenticode signatures failed (PowerShell exit ", rc, ")")
    p <- strsplit(r, "\t", fixed = TRUE)
    g <- function(i) vapply(p, function(x) if (length(x) >= i) x[i] else "", "")
    data.frame(file = files, status = g(1), thumbprint = toupper(g(2)), subject = g(3), stringsAsFactors = FALSE)
  }

  step("LCQC ", version, " desktop bundle -> ", out_dir)

  # ------------------------------------------------------------------------------------------ prechecks
  # Everything that would make the build fail late is checked before the long copying starts.
  git_sha <- git("rev-parse", "HEAD")
  git_short <- git("rev-parse", "--short", "HEAD")
  git_dirty <- git("status", "--porcelain")
  commit <- if (length(git_short) == 1 && nzchar(git_short)) paste0(git_short, if (length(git_dirty)) "+dirty") else "unknown"
  info("source tree: commit ", commit)
  if (length(git_dirty)) {
    info("WARNING: this build contains UNCOMMITTED changes (", length(git_dirty), " files, e.g. ", trimws(git_dirty[1]), ").")
    info("         No commit reproduces it", if (do_sources) ", and the LCQC source fetched by --sources will not contain them", ".")
    info("         Commit (and tag) before building a release.")
  }

  # --sources publishes LCQC's own source as a GitHub archive: of tag v<ver> if that tag is this very commit,
  # else of the commit itself - which therefore has to be on GitHub already.
  sc_src <- NULL
  if (do_sources) {
    if (is.null(git_sha)) stop("--sources needs git and this folder's git history (to name LCQC's published source).")
    tag <- paste0("v", version)
    rem <- git("ls-remote", "--tags", "origin", paste0("refs/tags/", tag), paste0("refs/tags/", tag, "^{}"))
    if (is.null(rem)) info("could not ask GitHub for tag ", tag, " (offline?)")
    tag_sha <- NULL   # an annotated tag's "^{}" line names the commit; a lightweight tag's only line does
    for (r in strsplit(as.character(rem), "\t", fixed = TRUE)) if (length(r) == 2) {
      tag_sha <- r[1]
      if (endsWith(r[2], "^{}")) break
    }
    if (identical(tag_sha, git_sha)) {
      sc_src <- list(url = sprintf("https://github.com/%s/archive/refs/tags/%s.tar.gz", gh_repo, tag),
                     file = sprintf("lcqc_%s.tar.gz", version), what = paste("tag", tag))
    } else {
      if (!is.null(tag_sha))
        info("WARNING: tag ", tag, " on GitHub is commit ", substr(tag_sha, 1, 7), ", not this build's ", git_short, " - not using it.")
      if (!length(git("branch", "-r", "--contains", "HEAD")))
        stop("--sources: this build's commit ", git_short, " is not on GitHub, so its source cannot be published. ",
             "Commit, tag and push first, e.g.\n",
             "    git commit -am \"LCQC ", version, "\"\n    git tag ", tag, "\n    git push origin HEAD ", tag, "\n",
             "then build again (or build without --sources).")
      sc_src <- list(url = sprintf("https://github.com/%s/archive/%s.tar.gz", gh_repo, git_sha),
                     file = sprintf("lcqc_%s_%s.tar.gz", version, git_short), what = paste("commit", git_short))
    }
    info("--sources: LCQC's source will be GitHub's archive of ", sc_src$what,
         if (length(git_dirty)) " (WITHOUT this build's uncommitted changes)")
  }

  # Inno Setup: the pinned portable copy first (the version LCQC.iss was tested with: 6.7.4), then an
  # installed Inno Setup 6, then Inno Setup 7 as a last resort (untested).
  iscc <- NULL
  if (do_installer) {
    iscc <- opt("iscc")
    if (!is.null(iscc)) {
      if (isTRUE(iscc) || !file.exists(iscc)) stop("--iscc=", iscc, " does not exist")
    } else {
      pf <- c(file.path(Sys.getenv("LOCALAPPDATA"), "Programs"), Sys.getenv("ProgramFiles(x86)"), Sys.getenv("ProgramFiles"))
      cand <- c(file.path(out_dir, "tools", "InnoSetup", "ISCC.exe"),
                file.path(pf, "Inno Setup 6", "ISCC.exe"), file.path(pf, "Inno Setup 7", "ISCC.exe"))
      iscc <- cand[file.exists(cand)][1]
      if (is.na(iscc))
        stop("Inno Setup 6 not found. Install it (free: https://jrsoftware.org/isdl.php, or ",
             "`winget install JRSoftware.InnoSetup`), pass --iscc=PATH\\ISCC.exe, or build with --no-installer.")
    }
    iscc <- np(iscc)
    # ISCC.exe has no version resource: its banner names the major version, whatsnew.htm next to it the full one.
    banner <- tryCatch(suppressWarnings(system2(iscc, "/?", stdout = TRUE, stderr = TRUE)), error = function(e) character())
    is_major <- suppressWarnings(as.integer(sub("^.*Inno Setup ([0-9]+).*$", "\\1", grep("Inno Setup [0-9]+", banner, value = TRUE)[1])))
    wn <- tryCatch(readLines(file.path(dirname(iscc), "whatsnew.htm"), warn = FALSE), error = function(e) character())
    wn <- regmatches(wn, regexpr('class="ver">[0-9][0-9.]*', wn))
    is_ver <- if (length(wn)) sub('^class="ver">', "", wn[1]) else if (!is.na(is_major)) as.character(is_major) else "?"
    info("Inno Setup compiler: ", iscc, " (Inno Setup ", is_ver, ")")
    if (!is.na(is_major) && is_major < 6) stop("Inno Setup ", is_ver, " is too old: LCQC.iss needs Inno Setup 6.")
    if (!is.na(is_major) && is_major >= 7)
      info("WARNING: Inno Setup ", is_ver, " is untested with desktop/installer/LCQC.iss (tested: 6.7.4) - check the installer before publishing it.")
  }

  # --freeze never writes into an existing folder (it could be someone's real R library).
  if (!is.null(freeze_dir) && dir.exists(freeze_dir) && length(list.files(freeze_dir, all.files = TRUE, no.. = TRUE)))
    stop("--freeze: ", freeze_dir, " already exists and is not empty. Remove it or pass --freeze=<another folder>.")

  # Code signing: check the certificate and pick the tool now, not after the build.
  signtool <- NULL; sign_store <- NULL; sign_ps1 <- NULL
  if (!is.null(sign_tp)) {
    ci_ps1 <- file.path(cache, "certinfo.ps1"); ci_out <- file.path(cache, "certinfo-out.txt"); unlink(ci_out)
    writeLines(r"---(# Generated by desktop/build_desktop.R: describes the certificate -Thumbprint in the CurrentUser / LocalMachine
# "My" stores as Store<TAB>HasPrivateKey<TAB>NotAfter<TAB>CodeSigningUsage<TAB>Subject lines (UTF-8) in -OutFile.
param([Parameter(Mandatory = $true)][string]$Thumbprint, [Parameter(Mandatory = $true)][string]$OutFile)
$ErrorActionPreference = 'Stop'
$out = New-Object System.Collections.Generic.List[string]
foreach ($store in 'CurrentUser', 'LocalMachine') {
  foreach ($c in @(Get-ChildItem -Path "Cert:\$store\My" | Where-Object { $_.Thumbprint -eq $Thumbprint })) {
    $eku = @($c.EnhancedKeyUsageList | ForEach-Object { $_.ObjectId })
    $cs = ($eku.Count -eq 0) -or ($eku -contains '1.3.6.1.5.5.7.3.3')
    $out.Add(("{0}`t{1}`t{2}`t{3}`t{4}" -f $store, $c.HasPrivateKey, $c.NotAfter.ToString('yyyy-MM-dd'), $cs, ($c.Subject -replace '[\t\r\n]', ' ')))
  }
}
[System.IO.File]::WriteAllLines($OutFile, $out, (New-Object System.Text.UTF8Encoding $false)))---", ci_ps1)
    rc <- ps_file(ci_ps1, c("-Thumbprint", sign_tp, "-OutFile", shQuote(np(ci_out))))
    ci <- if (rc == 0 && file.exists(ci_out)) strsplit(readLines(ci_out, encoding = "UTF-8", warn = FALSE), "\t", fixed = TRUE) else list()
    ci <- Filter(function(x) length(x) == 5, ci)
    if (!length(ci))
      stop("Code-signing certificate ", sign_tp, " not found in Cert:\\CurrentUser\\My or Cert:\\LocalMachine\\My. ",
           "Plug in the USB token (with its software running), or check the thumbprint: certmgr.msc > Personal > ",
           "Certificates > the certificate > Details > Thumbprint.")
    ci <- ci[[1]]   # CurrentUser first: that is where signtool looks unless told /sm
    if (ci[2] != "True") stop("Certificate ", sign_tp, " (", ci[5], ") has no private key on this PC (token not plugged in?).")
    if (ci[4] != "True") stop("Certificate ", sign_tp, " (", ci[5], ") is not a code-signing certificate.")
    if (as.Date(ci[3]) < Sys.Date()) stop("Certificate ", sign_tp, " (", ci[5], ") expired on ", ci[3], ".")
    sign_store <- ci[1]
    # signtool (Windows SDK, "Signing Tools for Desktop Apps") signs many files per call; without it, PowerShell.
    kits <- file.path(Sys.getenv("ProgramFiles(x86)"), "Windows Kits", "10", "bin")
    kv <- list.files(kits, "^[0-9]+(\\.[0-9]+)+$")
    st <- file.path(kits, kv[order(numeric_version(kv), decreasing = TRUE)], "x64", "signtool.exe")
    st <- c(st[file.exists(st)], Sys.which("signtool")[nzchar(Sys.which("signtool"))])
    if (length(st)) signtool <- np(st[1])
    sign_ps1 <- file.path(cache, "sign.ps1")
    writeLines(r"---(# Generated by desktop/build_desktop.R: Authenticode-signs the files listed (one per line, UTF-8) in -ListFile
# and/or the file -Path with the certificate -Thumbprint from Cert:\CurrentUser\My or Cert:\LocalMachine\My.
# Used when signtool.exe is not installed - by the build, and by Inno Setup for Setup and the uninstaller.
param([Parameter(Mandatory = $true)][string]$Thumbprint, [string]$TimestampUrl = '', [string]$ListFile = '', [string]$Path = '')
$ErrorActionPreference = 'Stop'
$cert = @(Get-ChildItem -Path Cert:\CurrentUser\My, Cert:\LocalMachine\My | Where-Object { $_.Thumbprint -eq $Thumbprint -and $_.HasPrivateKey })
if (-not $cert) { [Console]::Error.WriteLine("Code-signing certificate $Thumbprint (with private key) not found."); exit 2 }
$files = @()
if ($ListFile) { $files += @([System.IO.File]::ReadAllLines($ListFile, (New-Object System.Text.UTF8Encoding $false)) | Where-Object { $_ }) }
if ($Path) { $files += $Path }
$failed = 0
foreach ($f in $files) {
  $a = @{ LiteralPath = $f; Certificate = $cert[0]; HashAlgorithm = 'SHA256' }
  if ($TimestampUrl) { $a['TimestampServer'] = $TimestampUrl }
  try {
    $s = Set-AuthenticodeSignature @a
    if (-not $s.SignerCertificate) { throw $s.StatusMessage }
  } catch {
    [Console]::Error.WriteLine("Signing failed: $f - $($_.Exception.Message)"); $failed++
  }
}
if ($failed) { exit 1 }
exit 0)---", sign_ps1)
    info("signing as ", ci[5], " (", ci[1], "\\My, valid until ", ci[3], ") with ",
         if (is.null(signtool)) "PowerShell Set-AuthenticodeSignature (signtool.exe not found; slower)" else signtool,
         if (nzchar(ts_url)) paste0("; timestamps from ", ts_url) else "; NO timestamp (signatures end with the certificate)")
  } else if (!is.null(sign_cmd)) {
    info("signing with: ", sign_cmd)
  }

  # ------------------------------------------------------------------------------------- WebView2 SDK
  # The launcher shows the app in its own window through the WebView2 control (the Edge engine that is part of
  # Windows). Only the SDK's small glue DLLs are shipped, and they must carry Microsoft's valid signature.
  # Fetched and checked here, before the long part of the build; copied into the app folder further down.
  step("WebView2 SDK ", wv_ver)
  wv_dir <- file.path(cache, "webview2", wv_ver)
  dir.create(wv_dir, recursive = TRUE, showWarnings = FALSE)
  nupkg <- file.path(wv_dir, sprintf("microsoft.web.webview2.%s.nupkg", tolower(wv_ver)))
  if (file.exists(nupkg) && !identical(sha256(nupkg), wv_sha)) {
    info("cached ", basename(nupkg), " does not match the expected sha256 - downloading it again")
    unlink(nupkg)
  }
  if (!file.exists(nupkg)) {
    url <- sprintf("https://api.nuget.org/v3-flatcontainer/microsoft.web.webview2/%s/%s", tolower(wv_ver), basename(nupkg))
    info("downloading ", url)
    ok <- isTRUE(tryCatch(utils::download.file(url, nupkg, mode = "wb", quiet = TRUE) == 0,
                          error = function(e) FALSE, warning = function(w) FALSE))
    if (!ok) { unlink(nupkg); stop("Could not download the WebView2 SDK (offline, and no verified copy in ", wv_dir, "): ", url) }
    if (!identical(sha256(nupkg), wv_sha)) { unlink(nupkg); stop("WebView2 SDK checksum mismatch; deleted the download.") }
  }
  info(basename(nupkg), " (sha256 verified)")
  # Unpacked afresh from the verified package on every build (a few MB), so the unpacked copy cannot drift.
  wv_pkg <- file.path(wv_dir, "pkg")
  unlink(wv_pkg, recursive = TRUE)
  utils::unzip(nupkg, exdir = wv_pkg)
  wv_dlls <- file.path(wv_pkg, c("lib/net462/Microsoft.Web.WebView2.Core.dll", "lib/net462/Microsoft.Web.WebView2.WinForms.dll",
                                 "runtimes/win-x64/native/WebView2Loader.dll"))
  if (!all(file.exists(wv_dlls))) stop("Unexpected WebView2 SDK layout: no ", paste(basename(wv_dlls[!file.exists(wv_dlls)]), collapse = ", "))
  s <- sig_status(wv_dlls)
  bad <- s$status != "Valid" | !startsWith(s$subject, "CN=Microsoft Corporation,")
  if (any(bad)) stop("WebView2 SDK DLLs not validly signed by Microsoft: ",
                     paste(sprintf("%s (%s; %s)", basename(s$file), s$status, s$subject)[bad], collapse = ", "))
  info(paste(basename(wv_dlls), collapse = ", "), ": validly signed by Microsoft Corporation")

  if (dir.exists(stage)) { info("removing previous stage"); unlink(stage, recursive = TRUE, force = TRUE) }
  if (dir.exists(stage)) stop("Could not delete ", stage, " (is the staged app still running?)")
  dir.create(stage, recursive = TRUE)

  # ------------------------------------------------------------------------------- package closure
  step("Resolving the R packages the app needs")
  ip_all <- utils::installed.packages()          # this R's own libraries (.libPaths())
  if (is.null(lib_dir)) {
    ip <- ip_all
  } else {
    # --library: every package that is not part of R itself comes from DIR only, so the bundle gets exactly the
    # builds saved there. Base packages belong to the R build and always come from R home.
    ip_dir <- utils::installed.packages(lib.loc = lib_dir, noCache = TRUE)
    ip_dir <- ip_dir[!ip_dir[, "Priority"] %in% "base", , drop = FALSE]
    if (!nrow(ip_dir)) stop("--library=", lib_dir, " contains no R packages")
    # DIR must have been made for this R x.y: binary packages for another R x.y can fail to load or crash.
    # The manifest saved by --freeze names it (it lists R's own base packages); without one, the newest R any
    # of DIR's packages was built under does. (Single packages built under an OLDER R x.y are normal in a
    # long-lived library - this PC's has dozens - and load fine, so they are not the test.)
    # installed.packages() gives Built as "4.5.1"; DESCRIPTION / the manifest as "R 4.5.1; ...".
    xy <- function(b) sub("^(R )?([0-9]+\\.[0-9]+).*$", "\\2", b)
    mfd <- file.path(lib_dir, "packages.csv")
    mfd <- if (file.exists(mfd)) tryCatch(utils::read.csv(mfd, colClasses = "character"), error = function(e) NULL)
    lib_r <- if (!is.null(mfd) && "base" %in% mfd$Package) xy(mfd$Built[mfd$Package == "base"][1]) else {
      v <- unique(xy(ip_dir[, "Built"]))
      v <- v[grepl("^[0-9]+\\.[0-9]+$", v)]
      if (length(v)) as.character(max(numeric_version(v))) else "?"
    }
    if (!identical(lib_r, r_xy))
      stop(sprintf("--library=%s was made for R %s, but this is R %s. Build with that R version, or without --library.",
                   lib_dir, lib_r, getRversion()))
    # From R home only R's own base + recommended packages (R home's library may hold any number of CRAN
    # packages too); DIR comes first, so its copy of a recommended package wins.
    ip_home <- utils::installed.packages(lib.loc = .Library)
    ip <- rbind(ip_dir, ip_home[ip_home[, "Priority"] %in% c("base", "recommended"), , drop = FALSE])
    info("--library: ", nrow(ip_dir), " packages from ", lib_dir, " (built for R ", r_xy, "); base packages from ", np(.Library))
  }
  ip <- ip[!duplicated(ip[, "Package"]), , drop = FALSE]        # first hit on .libPaths() wins, like library()
  rownames(ip) <- ip[, "Package"]

  # Development-only packages: never ship (several app branches use them only under devtools::load_all).
  dev_only <- c("devtools", "pkgload", "usethis", "roxygen2", "testthat", "shinytest2", "chromote", "rsconnect",
                "remotes", "pak", "covr", "lintr", "styler", "knitr", "rmarkdown", "R.rsp", "kableExtra",
                "pkgbuild", "rcmdcheck", "profvis", "reactlog")

  split_deps <- function(x) {
    x <- x[!is.na(x)]
    if (!length(x)) return(character())
    x <- unlist(strsplit(x, ","))
    x <- trimws(sub("\\(.*\\)", "", x))
    x[nzchar(x) & x != "R"]
  }
  # 1) lcqc's own declared runtime deps. Its Suggests are mostly test/development tools, so they are not taken
  #    wholesale: the ones the app or the package code actually use are found by the scan below.
  roots <- split_deps(desc[1, intersect(c("Depends", "Imports"), colnames(desc))])
  # 2) everything the app / package code calls: library(), require(), requireNamespace(), pkg::fn
  code_files <- c(list.files(file.path(repo, "inst", "shiny-app"), "\\.[Rr]$", recursive = TRUE, full.names = TRUE),
                  list.files(file.path(repo, "R"), "\\.[Rr]$", full.names = TRUE))
  code <- unlist(lapply(code_files, readLines, warn = FALSE, encoding = "UTF-8"))
  code <- code[!grepl("^\\s*#", code)]
  m1 <- regmatches(code, gregexpr("(library|require|requireNamespace)\\(\\s*[\"']?[A-Za-z][A-Za-z0-9.]*", code))
  m1 <- sub(".*\\(\\s*[\"']?", "", unlist(m1))
  m2 <- regmatches(code, gregexpr("\\b[A-Za-z][A-Za-z0-9.]*(?=:::?[A-Za-z._])", code, perl = TRUE))
  roots <- unique(c(roots, m1, unlist(m2)))
  base_pkgs <- rownames(ip)[ip[, "Priority"] %in% "base"]
  rec_pkgs <- rownames(ip)[ip[, "Priority"] %in% "recommended"]
  # Packages only the optional Quarto report engine uses (the app uses the built-in engine, and the Quarto program
  # is not bundled anyway): left out unless another bundled package needs them.
  quarto_only <- c("quarto", "flextable", "knitr", "ggpubr", "glue", "tibble", "fs")
  roots <- unique(c(setdiff(roots, c(dev_only, quarto_only, "lcqc")), required_pkgs))
  not_installed <- setdiff(roots, rownames(ip))
  req_missing <- intersect(required_pkgs, not_installed)
  if (length(req_missing))
    stop("Required package", if (length(req_missing) > 1) "s", " not installed",
         if (!is.null(lib_dir)) paste0(" in --library ", lib_dir), ": ", paste(req_missing, collapse = ", "),
         "\nInstall ", if (length(req_missing) > 1) "them" else "it", " (install.packages(c(",
         paste0("\"", req_missing, "\"", collapse = ", "), ")",
         if (!is.null(lib_dir)) paste0(", lib = \"", gsub("\\", "/", lib_dir, fixed = TRUE), "\""),
         ")) and build again (see required_pkgs at the top of this script).", call. = FALSE)
  # tokens that are not packages (false positives of the pkg:: scan) are expected here; report them anyway
  if (length(not_installed)) info("referenced but not installed (ignored): ", paste(sort(not_installed), collapse = ", "))
  if (!is.null(lib_dir)) {
    # A package the app uses that this R has but DIR lacks would silently drop out of the bundle: refuse instead.
    lost <- intersect(not_installed, ip_all[, "Package"])
    if (length(lost))
      stop("--library: the app uses packages that are installed in this R but missing from ", lib_dir, ": ",
           paste(sort(lost), collapse = ", "), "\nInstall them into that library (install.packages(..., lib = \"",
           gsub("\\", "/", lib_dir, fixed = TRUE), "\")) or build without --library.")
  }
  roots <- intersect(roots, rownames(ip))

  closure <- unique(c(roots, unlist(tools::package_dependencies(roots, db = ip, which = c("Depends", "Imports"), recursive = TRUE))))
  closure <- setdiff(unique(c(closure, base_pkgs, rec_pkgs)), "lcqc")
  leaked_dev <- intersect(closure, dev_only)
  if (length(leaked_dev)) info("NOTE: dev-only packages pulled in as hard dependencies (kept): ", paste(leaked_dev, collapse = ", "))
  missing_deps <- setdiff(closure, rownames(ip))
  if (length(missing_deps)) stop("Missing dependencies, install them first", if (!is.null(lib_dir)) paste0(" (into --library ", lib_dir, ")"),
                                 ": ", paste(missing_deps, collapse = ", "))
  info(length(closure), " packages (+ lcqc); ", length(setdiff(closure, c(base_pkgs, rec_pkgs))), " beyond base/recommended")

  # ------------------------------------------------------------------------------------ base R copy
  step("Copying R ", as.character(getRversion()), " (without its library)")
  rhome <- np(R.home())
  # unins*.exe/.dat: R's own uninstaller and its log (it records the build PC's computer and user name).
  robocopy(rhome, file.path(stage, "R"),
           exclude_dirs = file.path(rhome, c("library", "doc\\manual", "tests")),
           exclude_files = c("Rprofile.site", "Renviron.site", "unins*.exe", "unins*.dat"))
  if (length(list.files(file.path(stage, "R"), "^unins", recursive = TRUE)))
    stop("R's uninstaller files leaked into the stage")
  # Neutral site files: the launcher points R_PROFILE / R_ENVIRON at app\empty anyway.
  dir.create(file.path(stage, "R", "library"), showWarnings = FALSE)

  step("Copying ", length(closure), " packages")
  prune <- c("doc", "html", "tests", "unitTests", "examples")   # vignettes, help html, tests: not needed to run
  for (p in sort(closure)) {
    src <- np(find.package(p, lib.loc = ip[p, "LibPath"]))
    robocopy(src, file.path(stage, "R", "library", p), exclude_dirs = file.path(src, prune))
  }

  # ------------------------------------------------------------------------------------------- lcqc
  # R CMD build makes a clean tarball (honours .Rbuildignore), so nothing from the working folder that is not part
  # of the package (test output, scratch files, Rplots.pdf) reaches the bundle. lcqc is pure R: no compiling.
  lib_stage <- file.path(stage, "R", "library")
  step("Building a clean lcqc tarball and installing it into the bundle")
  rcmd <- file.path(R.home("bin"), "R.exe")
  bdir <- file.path(cache, "lcqc-build"); unlink(bdir, recursive = TRUE); dir.create(bdir)
  owd <- setwd(bdir)
  rc <- tryCatch(system2(rcmd, c("CMD", "build", "--no-build-vignettes", "--no-manual", "--no-resave-data", shQuote(repo))),
                 finally = setwd(owd))
  tgz <- list.files(bdir, "^lcqc_.*\\.tar\\.gz$", full.names = TRUE)
  if (rc != 0 || length(tgz) != 1) stop("R CMD build failed")
  old <- Sys.getenv("R_LIBS", unset = NA)
  Sys.setenv(R_LIBS = lib_stage)
  rc <- tryCatch(system2(rcmd, c("CMD", "INSTALL", "--no-docs", "--no-multiarch", "--no-test-load",
                                 paste0("--library=", shQuote(lib_stage)), shQuote(np(tgz)))),
                 finally = if (is.na(old)) Sys.unsetenv("R_LIBS") else Sys.setenv(R_LIBS = old))
  if (rc != 0) stop("R CMD INSTALL failed")
  check_required_pkgs(lib_stage, what = "the bundled library (stage\\LCQC\\R\\library)")
  info("required packages in the bundle: ", paste(required_pkgs, collapse = ", "))
  # Nothing user-specific ships: saved method files of the developer, stray plots.
  unlink(file.path(lib_stage, "lcqc", "shiny-app", "config", "user_settings"), recursive = TRUE)
  unlink(file.path(lib_stage, "lcqc", "shiny-app", "Rplots.pdf"))

  # ----------------------------------------------------------------------- app files, manifest, notices
  step("App entry point, WebView2 DLLs, package manifest, notices")
  if (!all(file.copy(wv_dlls, stage))) stop("Could not copy the WebView2 DLLs into the stage")
  dir.create(file.path(stage, "app"))
  file.copy(file.path(repo, "desktop", "app", c("launch.R", "selftest.R")), file.path(stage, "app"))
  file.create(file.path(stage, "app", "empty"))

  # Package manifest: exactly which package builds went into this bundle - to see what changed between
  # releases, and to rebuild one (--freeze / --library).
  pkg_manifest <- function(pkgs, lib, libpaths) {
    f <- c("Version", "Built", "Repository", "RemoteType", "RemoteSha")
    m <- t(vapply(pkgs, function(p) {
      d <- utils::packageDescription(p, lib.loc = lib, fields = f, drop = FALSE)
      vapply(f, function(k) if (is.null(d[[k]]) || is.na(d[[k]])) "" else gsub("\\s+", " ", d[[k]]), "")
    }, setNames(character(length(f)), f)))
    data.frame(Package = pkgs, m, LibPath = unname(libpaths), stringsAsFactors = FALSE, row.names = NULL, check.names = FALSE)
  }
  manifest_diff <- function(old, new) {
    for (k in c("Version", "Built", "RemoteSha")) if (is.null(old[[k]])) old[[k]] <- ""
    added <- setdiff(new$Package, old$Package)
    removed <- setdiff(old$Package, new$Package)
    both <- intersect(new$Package, old$Package)
    o <- old[match(both, old$Package), , drop = FALSE]
    n <- new[match(both, new$Package), , drop = FALSE]
    upd <- o$Version != n$Version
    reb <- !upd & (o$Built != n$Built | o$RemoteSha != n$RemoteSha) & both != "lcqc"
    vers <- function(p, d) paste(sprintf("%s %s", p, d$Version[match(p, d$Package)]), collapse = ", ")
    out <- c(if (length(added)) sprintf("added (%d): %s", length(added), vers(added, new)),
             if (length(removed)) sprintf("removed (%d): %s", length(removed), vers(removed, old)),
             if (any(upd)) sprintf("other version (%d): %s", sum(upd), paste(sprintf("%s %s -> %s", both[upd], o$Version[upd], n$Version[upd]), collapse = ", ")),
             if (any(reb)) sprintf("same version, other build (%d): %s", sum(reb), paste(both[reb], collapse = ", ")))
    if (length(out)) out else "none"
  }
  pk <- sort(c(closure, "lcqc"))
  mf_lib <- vapply(pk, function(p) if (p != "lcqc") np(ip[p, "LibPath"]) else "(built from source)", "")
  manifest <- pkg_manifest(pk, lib_stage, mf_lib)
  manifest$RemoteType[manifest$Package == "lcqc"] <- "source"
  manifest$RemoteSha[manifest$Package == "lcqc"] <- commit
  mf_file <- file.path(out_dir, sprintf("LCQC-%s-packages.csv", version))
  mf_prev <- setdiff(list.files(out_dir, "^LCQC-.*-packages\\.csv$", full.names = TRUE), mf_file)
  # The full table, with the library folders of this PC, stays in cache\ (never published; --freeze copies it).
  mf_full <- file.path(cache, sprintf("LCQC-%s-packages-full.csv", version))
  utils::write.csv(manifest, mf_full, row.names = FALSE, fileEncoding = "UTF-8")
  # The published copies (<out>\LCQC-<ver>-packages.csv, a release file, and app\packages.csv) name only the KIND
  # of library each package came from: full paths would publish the build PC's user name and folder layout.
  shipped <- manifest
  shipped$LibPath <- vapply(mf_lib, function(l) {
    if (tolower(l) == tolower(np(.Library))) "R home" else if (!is.null(lib_dir) && tolower(l) == tolower(lib_dir)) "--library"
    else if (startsWith(l, "(")) l else "user/site library"
  }, "", USE.NAMES = FALSE)
  utils::write.csv(shipped, mf_file, row.names = FALSE, fileEncoding = "UTF-8")
  utils::write.csv(shipped, file.path(stage, "app", "packages.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  info(nrow(manifest), " packages listed in ", mf_file, " and app\\packages.csv (with this PC's library paths: ", mf_full, ")")
  if (length(mf_prev)) {
    pf <- mf_prev[which.max(file.info(mf_prev)$mtime)]
    old <- tryCatch(utils::read.csv(pf, colClasses = "character", na.strings = character(), fileEncoding = "UTF-8"),
                    error = function(e) NULL)
    if (is.null(old) || !all(c("Package", "Version") %in% names(old))) info("could not read ", basename(pf)) else {
      info("package changes since ", basename(pf), ":")
      for (l in manifest_diff(old, manifest)) cat(strwrap(l, width = 112, indent = 6, exdent = 10), sep = "\n")
    }
  }

  # Licence / third-party notices
  file.copy(file.path(repo, "LICENSE.md"), file.path(stage, "LICENSE.txt"))
  lic <- vapply(pk, function(p) {
    d <- utils::packageDescription(p, lib.loc = lib_stage)
    sprintf("%-22s %-12s %s", p, d$Version, gsub("\\s+", " ", if (is.null(d$License)) "?" else d$License))
  }, character(1))
  # The WebView2 SDK's BSD-3-Clause licence asks for its text (and notices) to accompany binary copies.
  wv_text <- function(f) {
    x <- readLines(file.path(wv_pkg, f), warn = FALSE, encoding = "UTF-8")
    if (length(x)) x[1] <- sub("^\ufeff", "", x[1])
    x
  }
  writeLines(c(
    "LCQC desktop - third-party software",
    "===================================",
    "",
    "This application bundles unmodified copies of the following free software. Each component is",
    "distributed under its own licence; licence texts are in the folders named below.",
    "",
    sprintf("* R %s - GNU GPL-2 | GPL-3 (R\\COPYING, R\\share\\licenses). Source: https://cran.r-project.org/", getRversion()),
    "* The R packages below (licence as declared by each package; full texts in R\\share\\licenses or the",
    "  package folder R\\library\\<package>). Sources: https://cran.r-project.org/ (CRAN packages),",
    "  https://github.com/Deniz-Koseoglu/lcqc (lcqc).",
    sprintf("* Microsoft Edge WebView2 SDK %s (Microsoft.Web.WebView2.Core.dll, Microsoft.Web.WebView2.WinForms.dll,", wv_ver),
    "  WebView2Loader.dll) - BSD-3-Clause; its LICENSE.txt and NOTICE.txt follow at the end of this file.",
    "  Source: https://www.nuget.org/packages/Microsoft.Web.WebView2",
    "  The Microsoft Edge WebView2 Runtime that draws the app window is part of Windows and is not bundled.",
    "",
    sprintf("%-22s %-12s %s", "Package", "Version", "License"),
    lic,
    "",
    "Corresponding source code for every GPL-licensed component is available on request from the",
    "distributor of this application, and from the public sources listed above.",
    "",
    strrep("-", 100),
    sprintf("Microsoft Edge WebView2 SDK %s - LICENSE.txt", wv_ver),
    "",
    wv_text("LICENSE.txt"),
    "",
    strrep("-", 100),
    sprintf("Microsoft Edge WebView2 SDK %s - NOTICE.txt", wv_ver),
    "",
    wv_text("NOTICE.txt")
  ), file.path(stage, "THIRD-PARTY-NOTICES.txt"), useBytes = TRUE)

  writeLines(c(
    sprintf("LCQC %s for Windows", version),
    sprintf("Version %s, build %s (source commit %s)", version, format(Sys.Date()), commit),
    "",
    "Needs Windows 11, or Windows 10 version 1903 (May 2019 Update) or later (64-bit).",
    "(On older Windows 10 versions LCQC may show or read some characters wrongly, e.g. in file names.)",
    "",
    "Start: double-click LCQC.exe (or the Start-menu / desktop shortcut).",
    "The first start after installation can take a few minutes while Windows scans the new files; later starts are much faster.",
    "The app opens in its own window. Close that window to quit.",
    "(The window uses the Microsoft Edge WebView2 Runtime that is part of Windows; where it is missing,",
    "the app opens in Microsoft Edge or your web browser instead.)",
    "",
    "Nothing else needs to be installed: R is included in this folder.",
    "Reports, exports and saved methods go to the folders you choose; nothing is written into this folder.",
    if (nzchar(update_url)) c(
      "",
      sprintf("Updates: at most once a day LCQC asks %s whether a newer version exists", sub("^https://([^/]+).*$", "\\1", update_url)),
      "(the request carries only the app version). Switch this off in the window menu, or set LCQC_NO_UPDATE_CHECK=1."),
    "",
    "Trouble? Run the Start-menu entry \"LCQC self-test\" (or: LCQC.exe --selftest).",
    "Logs: %LOCALAPPDATA%\\LCQC\\desktop\\logs"
  ), file.path(stage, "README.txt"))

  # Long paths: Windows Explorer / older tools fail above 260 characters. The launcher gets the same number
  # (BuildInfo.LongestRelPath) to check the folder it was installed / unzipped to, and so does the installer
  # (ISCC /DLongestRelPath) to refuse such a folder before installing. LCQC.exe is counted before it is
  # compiled; nothing else is added to the app folder after this point.
  rel <- unique(c(list.files(stage, recursive = TRUE, all.files = TRUE), "LCQC.exe"))
  longest <- max(nchar(rel))
  info(sprintf("longest relative path inside the app folder: %d chars (install root adds ~%d)", longest,
               nchar(np(file.path(Sys.getenv("LOCALAPPDATA"), "Programs", "LCQC"))) + 1))
  if (longest > 170) warning("Some paths are long (", longest, " chars); deep unzip locations may exceed Windows' 260-char limit.")

  # ------------------------------------------------------------------------------------------ launcher
  step("Compiling the launcher (LCQC.exe)")
  csc <- file.path(Sys.getenv("WINDIR"), "Microsoft.NET", "Framework64", "v4.0.30319", "csc.exe")
  if (!file.exists(csc)) stop("C# compiler not found: ", csc)
  lsrc <- file.path(repo, "desktop", "launcher")
  ver4 <- paste(c(strsplit(version, "[.-]")[[1]], "0", "0", "0")[1:4], collapse = ".")
  # Build facts the launcher shows / uses (all values are plain: no C# escaping needed, see the option checks).
  bfile <- file.path(cache, "buildinfo.cs")
  writeLines(c("// Generated by desktop/build_desktop.R for this build - do not edit.",
               "using System.Reflection;",
               sprintf('[assembly: AssemblyVersion("%s")]', ver4),
               sprintf('[assembly: AssemblyFileVersion("%s")]', ver4),
               sprintf('[assembly: AssemblyInformationalVersion("%s")]', version),
               sprintf('[assembly: AssemblyCopyright("%s")]', "MIT licence - see LICENSE.txt"),
               "",
               "namespace LcqcDesktop {",
               "    internal static class BuildInfo {",
               sprintf('        public const string Version = "%s";', version),
               sprintf('        public const string Commit = "%s";', commit),
               sprintf('        public const string UpdateUrl = "%s";', update_url),
               sprintf('        public const string DownloadUrl = "%s";', download_url),
               sprintf('        public const int LongestRelPath = %d;', longest),
               "    }",
               "}"), bfile)
  cs_files <- list.files(lsrc, "\\.cs$", full.names = TRUE)
  # x64, not anycpu: the WebView2Loader.dll shipped next to the exe is the x64 build (and R is x64-only anyway).
  # /codepage:65001: the sources are UTF-8 (Turkish / Russian texts in Strings.cs), whatever the build PC's
  # ANSI code page is.
  rc <- system2(csc, c("/nologo", "/target:winexe", "/platform:x64", "/optimize+", "/codepage:65001",
                       paste0("/win32icon:", shQuote(np(file.path(lsrc, "LCQC.ico")))),
                       paste0("/win32manifest:", shQuote(np(file.path(lsrc, "LCQC.manifest")))),
                       paste0("/out:", shQuote(np(file.path(stage, "LCQC.exe")))),
                       "/r:System.Windows.Forms.dll", "/r:System.Drawing.dll", "/r:System.Management.dll",
                       paste0("/r:", shQuote(np(wv_dlls[1:2]))),
                       shQuote(np(cs_files)), shQuote(np(bfile))))
  if (rc != 0) stop("Compiling the launcher failed")
  info(sprintf("%s + buildinfo.cs: version %s, commit %s, update check %s", paste(basename(cs_files), collapse = ", "),
               version, commit, if (nzchar(update_url)) update_url else "off"))
  info(sprintf("app folder size: %.0f MB (%d files)", dir_mb(stage), length(rel)))

  # ------------------------------------------------------------------------------------- code signing
  # Every .exe/.dll that its publisher has not already validly signed is signed (R's and the packages' DLLs and
  # LCQC.exe; Microsoft's WebView2 DLLs already are, and are left alone), before the tests so
  # that the tests run the signed files. Signing rewrites the files, so the packages' MD5 files no longer match
  # their DLLs - harmless: tools::checkMD5sums() is never run at run time.
  sign_name <- "LCQCSign"   # Inno Setup sign tool name: ISCC /S<name>=<command> /DSignToolName=<name>
  sign_expect <- "<none>"        # signer thumbprint our signatures must carry (set below)
  sig_ok <- function(s) s$status == "Valid" | (sign_test & s$status %in% c("UnknownError", "NotTrusted") & s$thumbprint == sign_expect)
  fill_cmd <- function(template, file) gsub("{file}", file, gsub('"{file}"', file, template, fixed = TRUE), fixed = TRUE)
  sign_files <- function(files) {
    if (!length(files)) return(invisible())
    if (!is.null(sign_cmd)) {
      # cmd /s /c "<command>": runs .cmd/.bat signing tools too, with the command line exactly as written.
      for (f in files) {
        rc <- system2(Sys.getenv("COMSPEC", "cmd.exe"), c("/d", "/s", "/c", paste0('"', fill_cmd(sign_cmd, shQuote(np(f))), '"')))
        if (rc != 0) stop("--sign-cmd failed (exit ", rc, ") for ", f)
      }
    } else if (!is.null(signtool)) {
      a <- c("sign", "/q", "/sha1", sign_tp, if (identical(sign_store, "LocalMachine")) "/sm", "/fd", "sha256",
             if (nzchar(ts_url)) c("/tr", ts_url, "/td", "sha256"))
      q <- shQuote(np(files))
      # Many files per signtool call (far fewer process starts and token PIN prompts); each command line stays
      # under ~30000 characters (Windows' limit is 32767).
      for (b in split(q, cumsum(nchar(q) + 1L) %/% 28000L)) {
        rc <- system2(signtool, c(a, b))
        if (!rc %in% c(0, 2)) {   # 2 = warnings; a timestamp server occasionally refuses a request: retry once
          info("signtool exit ", rc, " - retrying this batch once")
          Sys.sleep(10)
          rc <- system2(signtool, c(a, b))
        }
        if (!rc %in% c(0, 2)) stop("signtool failed (exit ", rc, ")")
      }
    } else {
      lst <- file.path(cache, "sign-files.txt")
      writeLines(enc2utf8(np(files)), lst, useBytes = TRUE)
      rc <- ps_file(sign_ps1, c("-Thumbprint", sign_tp, if (nzchar(ts_url)) c("-TimestampUrl", ts_url), "-ListFile", shQuote(np(lst))))
      if (rc != 0) stop("Signing with PowerShell Set-AuthenticodeSignature failed (exit ", rc, ")")
    }
    invisible()
  }
  if (do_sign) {
    step("Code signing")
    pe <- list.files(stage, "\\.(exe|dll)$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
    s0 <- sig_status(pe)
    todo <- pe[s0$status != "Valid"]
    info(sprintf("%d .exe/.dll files: %d already validly signed by their publishers, %d to sign", length(pe), length(pe) - length(todo), length(todo)))
    sign_files(todo)
    s1 <- sig_status(pe)
    mine <- s1$file %in% todo
    sign_expect <- if (!is.null(sign_tp)) sign_tp else {
      u <- unique(s1$thumbprint[mine & nzchar(s1$thumbprint)])   # --sign-cmd: whatever single certificate it used
      if (length(u) == 1) u else "<none>"
    }
    bad <- !sig_ok(s1) | (mine & s1$thumbprint != sign_expect)
    if (any(bad))
      stop(sprintf("%d files are not signed correctly, e.g.:\n%s", sum(bad),
                   paste(sprintf("    %s: %s %s", sub(stage, "", s1$file[bad], fixed = TRUE), s1$status[bad], s1$subject[bad])[1:min(10, sum(bad))], collapse = "\n")))
    info(sprintf("verified all %d files: %d signed now by %s%s, %d by their publishers", length(pe), sum(mine), s1$subject[mine][1],
                 if (any(s1$status[mine] != "Valid")) " (NOT trusted on this PC - test certificate, --sign-test)" else "", sum(!mine)))
  } else {
    step("Code signing: none - this is an UNSIGNED build")
    info("Windows SmartScreen will warn people who download it (\"Windows protected your PC\" > More info > Run anyway),")
    info("and Windows 11 PCs with Smart App Control switched on will refuse to run it. Fine for testing; to publish,")
    info("sign it with --sign-thumbprint=... or --sign-cmd=... (desktop/DEVELOPER.md, \"Code signing\").")
  }

  # ------------------------------------------------------------------------------------------- tests
  run_exe <- function(...) {
    exe <- np(file.path(stage, "LCQC.exe"))
    # Start-Process -Wait returns the exit code of a GUI-subsystem exe.
    ps <- sprintf("$p = Start-Process -FilePath '%s' -ArgumentList '%s' -Wait -PassThru; exit $p.ExitCode",
                  gsub("'", "''", exe), paste(c(...), collapse = " "))
    system2("powershell", c("-NoProfile", "-ExecutionPolicy", "Bypass", "-Command", shQuote(ps)))
  }
  latest_log <- function(pattern) {
    f <- list.files(file.path(Sys.getenv("LOCALAPPDATA"), "LCQC", "desktop", "logs"), pattern, full.names = TRUE)
    if (length(f)) f[which.max(file.info(f)$mtime)] else NA_character_
  }
  if (do_test) {
    step("Smoke test: a real session in an off-screen WebView2 window (else a headless browser), access key, clean quit")
    rc <- run_exe("--smoke-test", "--timeout=600")
    lf <- latest_log("-smoke\\.log$")
    if (!is.na(lf)) {
      l <- readLines(lf, warn = FALSE)
      cat(paste0("    ", grep("READY|App is up|SMOKE|Session|Rejected|Error", l, value = TRUE)), sep = "\n"); cat("\n")
    }
    if (rc != 0) stop("Smoke test FAILED (exit ", rc, "). Log: ", lf)
    info("smoke test passed")

    step("Self-test (file import, processing, PDF report, every app module, nothing written into the app folder)")
    rc <- run_exe("--selftest", "--quiet", "--timeout=900")
    lf <- latest_log("-selftest\\.log$")
    if (!is.na(lf)) { l <- readLines(lf, warn = FALSE); cat(sub("^.*\\[R\\] ", "    ", grep("\\[(PASS|FAIL|WARN)\\]|warning:", l, value = TRUE)), sep = "\n"); cat("\n") }
    if (rc != 0) stop("Self-test FAILED (exit ", rc, "). Log: ", lf)
    info("self-test passed")
  }

  # ----------------------------------------------------------------------------------------- outputs
  if (do_zip) {
    step("Portable zip")
    zip_out <- file.path(out_dir, sprintf("LCQC-%s-win64-portable.zip", version))
    unlink(zip_out)
    tar <- file.path(Sys.getenv("WINDIR"), "System32", "tar.exe")   # Windows' bsdtar writes .zip with -a
    rc <- system2(tar, c("-a", "-c", "-f", shQuote(np(zip_out)), "-C", shQuote(np(dirname(stage))), "LCQC"))
    if (rc != 0) stop("zip failed")
    info(sprintf("%s (%.0f MB)", zip_out, file.size(zip_out) / 1024^2))
  }

  if (do_installer) {
    step("Installer (Inno Setup)")
    setup <- file.path(out_dir, sprintf("LCQC-%s-win64-setup.exe", version))
    unlink(setup)   # never leave an older build's installer next to this build's zip
    # (ISCC was found and checked in the prechecks.) With signing, Inno Setup signs Setup and its uninstaller
    # itself through the same tool: ISCC /S<name>=<command>, in which $f is the quoted file to sign, $q a quote
    # and $$ a dollar sign.
    iscc_sign <- character()
    if (do_sign) {
      f_mark <- "\001"
      cmd <- if (!is.null(sign_cmd)) {
        paste0(shQuote(Sys.getenv("COMSPEC", "cmd.exe")), ' /d /s /c "', fill_cmd(sign_cmd, f_mark), '"')
      } else if (!is.null(signtool)) {
        paste(c(shQuote(signtool), "sign /q /sha1", sign_tp, if (identical(sign_store, "LocalMachine")) "/sm", "/fd sha256",
                if (nzchar(ts_url)) paste("/tr", ts_url, "/td sha256"), f_mark), collapse = " ")
      } else {
        paste(c(shQuote(ps_exe), "-NoProfile -NonInteractive -ExecutionPolicy Bypass -File", shQuote(np(sign_ps1)),
                "-Thumbprint", sign_tp, if (nzchar(ts_url)) paste("-TimestampUrl", ts_url), "-Path", f_mark), collapse = " ")
      }
      cmd <- gsub(f_mark, "$f", gsub('"', "$q", gsub("$", "$$", cmd, fixed = TRUE), fixed = TRUE), fixed = TRUE)
      iscc_sign <- c(shQuote(paste0("/S", sign_name, "=", cmd)), paste0("/DSignToolName=", sign_name))
    }
    iscc_args <- c("/Q", iscc_sign, paste0("/DAppVersion=", version),
                   paste0("/DLongestRelPath=", longest),
                   paste0("/DStageDir=", shQuote(np(stage))),
                   paste0("/DOutputDir=", shQuote(np(out_dir))),
                   paste0("/DLauncherDir=", shQuote(np(lsrc))),
                   shQuote(np(file.path(repo, "desktop", "installer", "LCQC.iss"))))
    # A virus scanner (Windows Defender) that opens the freshly written setup.exe while ISCC re-opens it to add
    # its resources makes ISCC fail with "Resource update error: EndUpdateResource failed". That is transient,
    # so only that error is retried; a real error in the script fails at once.
    for (attempt in 1:3) {
      iscc_out <- suppressWarnings(system2(iscc, iscc_args, stdout = TRUE, stderr = TRUE))
      rc <- attr(iscc_out, "status"); if (is.null(rc)) rc <- 0L
      if (length(iscc_out)) cat(paste0("    ", iscc_out), sep = "\n")
      if (rc == 0 || attempt == 3 || !any(grepl("EndUpdateResource|Resource update error", iscc_out))) break
      info("A virus scanner was probably reading the new setup file; retrying Inno Setup in 15 s...")
      Sys.sleep(15)
    }
    if (rc != 0) stop("Inno Setup failed")
    if (!file.exists(setup) || file.info(setup)$mtime < t_start) stop("Inno Setup reported success but ", setup, " was not written")
    info(sprintf("%s (%.0f MB)", setup, file.size(setup) / 1024^2))
    if (do_sign) {
      s <- sig_status(setup)
      if (!sig_ok(s) || (sign_expect != "<none>" && s$thumbprint != sign_expect))
        stop("The installer is not signed correctly: ", s$status, " ", s$subject)
      info("installer signature: ", s$status, " (", s$subject, ")")
    }
  }

  # ------------------------------------------------------------------------------------------ --freeze
  if (!is.null(freeze_dir)) {
    step("Saving the bundled packages for rebuilds (--freeze) -> ", freeze_dir)
    fz <- sort(setdiff(closure, base_pkgs))
    dir.create(freeze_dir, recursive = TRUE, showWarnings = FALSE)
    # Copied from the libraries they came from, not from the stage, whose DLLs may have been signed (rewritten).
    for (p in fz) {
      src <- np(find.package(p, lib.loc = ip[p, "LibPath"]))
      robocopy(src, file.path(freeze_dir, p), exclude_dirs = file.path(src, prune))
    }
    check_required_pkgs(freeze_dir, what = paste0("the --freeze library ", freeze_dir))
    file.copy(mf_full, file.path(freeze_dir, "packages.csv"), overwrite = TRUE)
    info(sprintf("%d packages (%.0f MB) + packages.csv. To bundle exactly these again later:", length(fz), dir_mb(freeze_dir)))
    info("    Rscript desktop/build_desktop.R --library=", freeze_dir)
  }

  # ------------------------------------------------------------------------------- corresponding source
  if (do_sources) {
    step("Downloading the source code of the bundled components (--sources)")
    sdir <- file.path(out_dir, "sources"); dir.create(sdir, showWarnings = FALSE)
    old_to <- options(timeout = max(1800, getOption("timeout"))); on.exit(options(old_to), add = TRUE)
    fetch <- function(urls, dest) {
      if (file.exists(dest)) return(TRUE)
      for (u in urls) if (isTRUE(tryCatch(utils::download.file(u, dest, mode = "wb", quiet = TRUE) == 0, error = function(e) FALSE, warning = function(w) FALSE))) return(TRUE)
      unlink(dest); FALSE
    }
    got <- character(); miss <- character()
    rv <- as.character(getRversion())
    rmaj <- strsplit(rv, ".", fixed = TRUE)[[1]][1]
    f <- sprintf("R-%s.tar.gz", rv)
    if (fetch(sprintf("https://cran.r-project.org/src/base/R-%s/%s", rmaj, f), file.path(sdir, f))) got <- c(got, f) else miss <- c(miss, f)
    for (p in setdiff(sort(c(closure, "lcqc")), base_pkgs)) {
      d <- utils::packageDescription(p, lib.loc = lib_stage)
      f <- if (p == "lcqc") sc_src$file else sprintf("%s_%s.tar.gz", p, d$Version)
      urls <- if (p == "lcqc") {
        sc_src$url   # tag v<ver> or the pushed commit (prechecks)
      } else if (!is.null(d$RemoteType) && d$RemoteType == "github") {
        sprintf("https://github.com/%s/%s/archive/%s.tar.gz", d$RemoteUsername, d$RemoteRepo, d$RemoteSha)
      } else c(sprintf("https://cran.r-project.org/src/contrib/%s", f),
               sprintf("https://cran.r-project.org/src/contrib/Archive/%s/%s", p, f))
      if (fetch(urls, file.path(sdir, f))) got <- c(got, f) else miss <- c(miss, f)
    }
    writeLines(c(sprintf("Source code for LCQC desktop %s (%d files).", version, length(got)), "",
                 got, "", if (length(miss)) c("NOT downloaded (obtain manually):", miss)),
               file.path(sdir, "SOURCES.txt"))
    info(sprintf("%d source archives in %s (%.0f MB)%s", length(got), sdir, dir_mb(sdir),
                 if (length(miss)) sprintf("; %d missing - see SOURCES.txt", length(miss)) else ""))
  }

  step("Done: LCQC ", version, " (commit ", commit, ")", if (!do_sign) " - UNSIGNED",
       if (length(git_dirty)) " - WARNING: contains uncommitted changes")
})
