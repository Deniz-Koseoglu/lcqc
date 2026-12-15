# LCQC desktop (Windows): building and releasing

A self-contained Windows build of the LCQC app for people who do not use R. A user downloads one installer,
clicks through it (no admin rights needed; they may choose the folder and the Start menu and desktop
shortcuts), and starts **LCQC** from the Start menu or the desktop. The app opens in its own window. R is
bundled. Nothing else needs to be installed.

The desktop build is modelled on supeRcrit's (`../supeRcrit/desktop`); LCQC needs no Java and no compiler.

```
desktop/
  build_desktop.R            builds everything (run from the package root)
  app/launch.R               R entry point: loads the app, serves it on 127.0.0.1, stops when the window closes
  app/selftest.R             end-to-end check of a bundle (LCQC.exe --selftest)
  launcher/*.cs              LCQC.exe source (compiled with the C# compiler built into Windows), incl.
                             UpdateCheck.cs (update check) and Strings.cs (Turkish / Russian texts)
  launcher/LCQC.ico / .manifest
  installer/LCQC.iss         Inno Setup 6 script (per-user installer; all-users on request)
  sandbox/Test-InSandbox.ps1 install / run / uninstall test in Windows Sandbox
```

`desktop/` is excluded from the R package (`.Rbuildignore`).

## Build a release

Requirements on the build PC:

* Windows x64 and the R version you want to ship, with every app package installed (the build lists
  anything missing). No Rtools: lcqc is pure R.
* Internet access for the first build (WebView2 SDK). Later builds work offline from `<out>\cache`.
* Inno Setup 6 for the installer. The build uses the portable copy in `<out>\tools\InnoSetup\` first (6.7.4,
  the tested version), then an installed Inno Setup 6, then Inno Setup 7 (with an "untested" warning). It
  prints which one it uses.
* For a public release: a code-signing certificate (see [Code signing](#code-signing)).

```r
# from the package root:
Rscript desktop/build_desktop.R
```

The build makes a clean `R CMD build` tarball of the source tree and installs it into the bundle, so only
what the package ships (per `.Rbuildignore`) gets in.

Output goes to `<drive>:\LCQC-desktop-build\` (`--out=` to change it; keep the path short):

| File | What it is |
|---|---|
| `LCQC-<ver>-win64-setup.exe` | the installer to publish |
| `LCQC-<ver>-win64-portable.zip` | no-install version: unzip, double-click `LCQC.exe` |
| `LCQC-<ver>-packages.csv` | manifest of every bundled R package (version, build, source); also in the app as `app\packages.csv`. It names only the kind of library each package came from; the copy with this PC's folders stays in `cache\LCQC-<ver>-packages-full.csv` (not for publishing) |
| `stage\LCQC\` | the unpacked app folder |
| `library-<ver>\` | only with `--freeze`: the bundled packages, for rebuilding this release |
| `sources\` | only with `--sources`: source code of R, every bundled package and lcqc |

Other options (full list at the top of `build_desktop.R`): `--no-installer`, `--no-zip`, `--no-test`,
`--iscc=PATH`, `--webview2=VER` (default 1.0.4370.26, pinned by sha256; another version also needs
`--webview2-sha256=`), `--update-url=URL|none`, `--download-url=URL`, and the signing and reproducibility
options below.

### Which R packages are bundled

lcqc's `Depends` and `Imports`, plus every package the package code (`R/`) and the app (`inst/shiny-app`)
load with `library()`, `require()`, `requireNamespace()` or `pkg::`, and all their hard dependencies.
`Suggests` are not taken wholesale (most are test and development tools); development-only packages
(devtools, testthat, shinytest2, chromote, ...) are never shipped unless something needs them as a hard
dependency, which the build reports.

### What the build checks

* **Before the long part:** Inno Setup, the signing certificate, `--sources` prerequisites, and the
  WebView2 SDK. The SDK `.nupkg` must match its pinned sha256, and its three DLLs must carry a valid
  Microsoft signature.
* **Source state:** the git commit is stamped into `LCQC.exe`, `README.txt` and the package manifest. If
  the working tree has uncommitted changes, the build warns loudly and marks the commit `+dirty`.
* **Package changes:** the new manifest is compared with the newest other `LCQC-*-packages.csv` in `<out>`.
  Added, removed, updated and rebuilt packages are printed.
* **Tests of the staged app**, which run on the signed files when signing is on:
  * `LCQC.exe --smoke-test` starts the app hidden. It then opens a real session in the same kind of window
    users get: a WebView2 app window placed off-screen, never activated and not in the taskbar. Without the
    WebView2 Runtime it uses a headless Edge or Chrome instead, with a throw-away profile that is deleted
    afterwards (its processes are stopped by command line, so none are left behind). The session is kept
    for 60 s through the whole module start-up; a module that errors at start-up closes real sessions, so
    this check fails the build. Then requests without the access key must be refused (HTTP 403), and the
    quit request must stop R cleanly.
  * `LCQC.exe --selftest` runs `app/selftest.R`: the bundled library only, Shimadzu `.lcd`/`.gcd`/`.qgd`
    and ANDI `.cdf` import, the processing pipeline (detection, integration, plates, symmetry,
    resolution), a PDF report with the built-in engine, the app loading and every module initialising in
    a mock session, and that none of this wrote anything into the installed package folder. An error that
    closes the mock session (a module failing at start-up) fails the check, with its message. Warnings that
    only appear in the mock session are reported as `[WARN]`: a mock session lacks the browser's input
    values. If R cannot start at all, the dialog says why (the error or R's exit code and last log lines).

If a test fails, the build stops and prints the log path. Users can run the same self-test from the Start
menu (*LCQC self-test*, created with the Start menu shortcut) or as `LCQC.exe --selftest`, which helps with
support.

### Reproducible rebuilds

* `--freeze` (or `--freeze=DIR`) saves the bundled packages, except base R and lcqc, plus the manifest into
  `<out>\library-<ver>` after a successful build. The folder must not exist yet.
* `--library=DIR` takes every package that is not part of R itself only from `DIR`. Base packages always
  come from R home. Recommended packages come from `DIR` if present, else from R home. The build stops if a
  package is missing from `DIR`, or if `DIR` was built for another R x.y. Use it to rebuild a release, or
  to ship a fix without silently updating every package: `--library=<out>\library-<previous version>`.
* `--sources` downloads lcqc's own source from GitHub. It uses tag `v<ver>` if that tag is the built commit,
  otherwise the commit itself. The commit must therefore be pushed; the build stops early and explains how
  if it is not.

### Release checklist

1. Run the full test suite, including the heavy regression tests that `check()` skips:
   `Sys.setenv(LCQC_FULL_TESTS = "true"); devtools::test()`. Then bump `Version` in DESCRIPTION and commit
   everything (`git status` clean).
2. Tag and push: `git tag v<ver>` then `git push origin master v<ver>`.
3. Build, signed, saving the package set and the sources:
   `Rscript desktop/build_desktop.R --freeze --sources --sign-thumbprint=<thumbprint>`. To keep the previous
   release's packages, add `--library=<out>\library-<previous version>`. Without it, the build ships what
   is installed now. Either way, read the printed package changes.
4. Test in **Windows Sandbox** (Windows 10/11 Pro: *Turn Windows features on or off* → Windows Sandbox, then
   restart). It is a clean, throw-away Windows. From the package root run
   `powershell -ExecutionPolicy Bypass -File desktop\sandbox\Test-InSandbox.ps1`. Unattended, it installs
   the published setup (`-LocalBuild`: the one in the build folder), runs the self-test and smoke test,
   starts the app, screenshots it and closes it, repeats in the app's own window if the sandbox lacked the
   WebView2 Runtime, uninstalls, and smoke-tests the portable zip. Results land in
   `<out>\sandbox-test\run-<time>` (`SUMMARY.txt`, logs, screenshots).
5. Publish a GitHub release `v<ver>` with the setup and the portable zip attached, and offer `sources\` from
   the same place. Do not mark it draft or pre-release. The app's update check reads GitHub's "latest
   release", so publishing it is what tells users about the new version.

Keep the `AppId` in `LCQC.iss` unchanged forever. It is how an update finds the existing installation.

## How it works at run time

1. `LCQC.exe` (single instance) starts `R\bin\x64\Rscript.exe app\launch.R` hidden. The environment is
   sanitised: no user R library or profile is used, and `PATH` contains only the bundle and system32. A
   user's own R installation cannot interfere.
2. **LCQC's own window** opens at once, drawn by the Microsoft Edge WebView2 control, and shows a loading
   page ("Starting LCQC…") until `launch.R` reports `LCQC_READY`. That happens once app.R is sourced and
   httpuv is listening on a random `127.0.0.1` port, so no firewall prompt appears. The window then loads
   the app. Links to other sites open in the default browser. Downloads (method files) ask where to save
   the file, in the usual *Save As* dialog.
3. The WebView2 Runtime is part of Windows 11 and is installed on Windows 10 through Windows Update/Edge.
   Only the small SDK DLLs ship next to `LCQC.exe`. If the runtime is missing or fails, the launcher falls
   back to browser mode: an Edge `--app` window, then Chrome, then the default browser, with a tray icon.
   `--browser` forces this. Only in browser mode does a small "Starting LCQC…" splash window show until
   the app is up.
4. **Access key.** Each start creates a random key. The launcher opens `http://127.0.0.1:<port>/?token=…`,
   and `launch.R` swaps the key for a cookie. Page requests and app sessions without it are refused (HTTP
   403). Web pages in a browser and other Windows users on the same PC therefore cannot open or drive the
   app, even though it listens on a local port. It does not shield the app from programs running as the
   same Windows user: they could read the key from `%LOCALAPPDATA%\LCQC\desktop\port.txt` (and can read the
   user's files anyway).
5. **Quitting.** Closing the window stops R at once, through `/__lcqc/quit`. If the page reports loaded
   data (the app sets `window.lcqcHasData = true` once a chromatogram is loaded), the window first asks
   whether to quit; a page that does not answer within 1.5 s (busy, or an older app) is closed without
   asking. R runs in a Windows job object held by the launcher (`JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE`), so R
   and everything it starts (the tab 6 deconvolution worker) end with `LCQC.exe` however it ends: Task
   Manager, a crash, sign-out. Nothing is left running to lock the program folder. When Windows asks
   whether it may shut down (`WM_QUERYENDSESSION`) LCQC agrees but changes nothing; R is stopped only when
   the session really ends (`WM_ENDSESSION`), so a cancelled shutdown leaves the work as it was (the app
   window, the browser-mode start-up window and the self-test window all handle it this way). In window
   mode R's own idle stop is only a safety net: it fires 10 minutes after the page lost its connection
   (`LCQC_IDLE_GRACE=600`). In browser mode, R stops 20 s after the last tab closes, so a reload does not
   kill it. If the app hits an unexpected error, that session ends, but R stays up for 10 minutes so the
   user can reload. R also stops if no window connects within 15 minutes. Starting LCQC again while it runs
   brings the existing window to the front (or its final error message, if it is showing one).
6. **Keeping the work.** A reload would start a new, empty session. While the page is connected to R, the
   window ignores the reload keys (F5, Ctrl+R, Ctrl+F5, Shift+F5, Ctrl+Shift+R; copy/paste, find, zoom and
   printing still work) and refuses any reload of the app page; it has no *Reload* in its right-click menu.
   Then only the launcher's own *Reload* button (offered after a problem) reloads. A page that has lost its
   session (e.g. its problem dialog was closed with the title-bar X) reloads with the keys again. A page that stops responding
   (usually busy, e.g. drawing a plot of a long GC run) gets a dialog with **Wait** as the default, next to
   Reload / Show log file / Quit; it closes by itself when the page answers again and asks again after
   30 s if not. A page that loses its connection without an app error (Shiny would only grey it) gets the
   Reload / Show log file / Quit dialog after 3 s. New windows of the app itself (middle-click on a tab
   heading, `window.open`) are not opened; links to other sites open in the default browser.
7. **Temporary folder.** R refuses a temporary folder whose path contains a space unless the folder has a
   short (8.3) name without one. On PCs without short names (e.g. a user name with a space) the launcher
   points `TMPDIR` to `%LOCALAPPDATA%\LCQC\desktop\tmp`, or, if that path has a space too, to
   `C:\ProgramData\LCQC\tmp\<user SID>` (created readable by that user only).
8. **Update check.** At most once a day, the launcher asks `api.github.com` whether a newer LCQC release
   exists. The request carries only the app version (in the User-Agent); like any web request it shows
   GitHub the PC's IP address. A newer version shows a notice with a download link. Nothing is downloaded
   or installed automatically. Switch it off in the window menu or with `LCQC_NO_UPDATE_CHECK=1`; builds
   made with `--update-url=none` never check.

Logs: `%LOCALAPPDATA%\LCQC\desktop\logs`. The app writes nothing into its own folder (the self-test checks
this): the merged translation file goes to R's temp folder, and reports, exports and method files go where
the user chooses (the home/Documents folder by default).

For debugging, set `LCQC_DEV=true` before starting the app to switch on Shiny's reactive log (reactlog; it
costs a few MB of memory per analysed file, so it is off in releases).

## Installing

Supported: Windows 10 version 1903 (May 2019 Update) or later and Windows 11, 64-bit. R uses UTF-8 only from
Windows 10 version 1903 on; on older builds (e.g. Windows 10 LTSC 2019, version 1809) it runs in the ANSI
code page, so file names and text outside that code page can come out wrong. The installer warns about this
and lets the user go on (silent installs only log it); the launcher logs the Windows build.

The installer installs per user by default: no admin rights, no UAC prompt.

* **Folder.** A first install asks where to install LCQC; the default is `%LOCALAPPDATA%\Programs\LCQC`.
  *Browse…* adds `\LCQC` to the folder picked, so choosing `D:\Apps` installs into `D:\Apps\LCQC`. The
  installer explains the problem and stays on the page for:
  * a folder that already holds other files. LCQC needs a folder of its own, because the uninstaller
    deletes its `R` and `app` folders wholesale. An empty folder or an existing LCQC folder is fine.
  * a path too long for Windows' 260-character limit. R and its packages cannot open longer paths. The
    folder path may have at most 254 − *L* characters, where *L* is the longest path inside the app folder
    (the build prints it and passes it to the installer and the launcher).
  * per-user installs: a folder the user may not write to, such as Program Files. The message suggests the
    default folder, or asking IT for an all-users install.

  Updates skip this page and install into the existing folder.
* **Shortcuts.** Under *Additional shortcuts*: *Create a Start menu shortcut* (LCQC and *LCQC self-test*)
  and *Create a desktop shortcut*, both ticked by default. An update offers the previous install's choices.
  Unticking one during an update removes the shortcut the earlier install made.
* **Taskbar.** Windows does not let installers pin programs to the taskbar, so the installer's last page
  gives a tip instead: start LCQC, right-click its taskbar button, and choose *Pin to taskbar*.

### IT departments and silent installs

For a machine-wide, unattended install, run it from an administrator prompt. It then installs into
`Program Files\LCQC`, with shortcuts for every user of the PC:

```
LCQC-<ver>-win64-setup.exe /ALLUSERS /VERYSILENT /SUPPRESSMSGBOXES /LOG="C:\Temp\LCQC-setup.log"
```

Inno Setup's usual switches also work. `/DIR="D:\Apps\LCQC"` sets the folder. `/TASKS="startmenuicon"`
selects only the shortcuts listed (`startmenuicon`, `desktopicon`; `/TASKS=""` for none).
`/MERGETASKS="!desktopicon"` keeps the defaults minus one. A silent install checks the folder just like the
folder page. If it refuses the folder, it exits with code 7 and writes the reason to the log.

## Code signing

**What it is.** A digital signature on `LCQC.exe`, its DLLs and the installer. It proves who published them
and that nobody has changed them since. It comes from a *code-signing certificate*: a certificate authority
checks that you or your company really exist, then issues a certificate in that name.

**Why it matters.** Windows treats unsigned downloads as suspicious. SmartScreen shows "Windows protected
your PC", and users must click *More info* → *Run anyway*. On Windows 11 PCs with Smart App Control
switched on, an unsigned app is blocked outright, with no override. Company PCs often block unsigned
software too. A signed app shows your verified name instead of "Unknown publisher".

The same certificate signs supeRcrit and LCQC: see `../supeRcrit/desktop/DEVELOPER.md` ("Code signing") for
what to buy and how to set it up.

**How to build signed.**

* *USB token* (or a cloud service that shows the certificate in Windows): build with
  `--sign-thumbprint=<thumbprint>` (certmgr.msc → Personal → Certificates → the certificate → Details →
  Thumbprint). Signing uses `signtool.exe` from the Windows SDK and falls back to PowerShell without it.
* *Cloud signing tool*: `--sign-cmd="<signing command> {file}"`. The command runs once per file through
  `cmd.exe`, and `{file}` becomes the quoted file path.
* *Timestamp*: signatures are timestamped (`--timestamp-url`, default DigiCert's free server), so they stay
  valid after the certificate expires.

The build signs every `.exe` and `.dll` that its publisher has not already signed (R, the packages' DLLs and
`LCQC.exe`; Microsoft's WebView2 DLLs already are). It signs before the tests and then verifies every file.
Inno Setup signs the setup and the uninstaller with the same tool. Without signing options, the build says
clearly that it is unsigned.

**Trying it without a certificate.** Create a self-signed test certificate in PowerShell:
`New-SelfSignedCertificate -Type CodeSigningCert -Subject "CN=LCQC test" -CertStoreLocation Cert:\CurrentUser\My`.
Build with `--sign-thumbprint=<its thumbprint> --sign-test`. Windows does not trust such a signature, so
never publish that build. Delete the certificate afterwards in `certmgr.msc`.

## Before publishing

* **Licences.** The bundle redistributes R (GPL), the CRAN packages, and the WebView2 SDK DLLs
  (BSD-3-Clause). `THIRD-PARTY-NOTICES.txt` lists all of them and includes the WebView2 licence and
  notices. To meet the "corresponding source" obligation, build with `--sources` and offer the `sources\`
  folder from the same download page.
* **Offline use.** Everything runs offline except the daily update check. The help-page equations (KaTeX)
  are bundled in `inst/shiny-app/www/katex`.
* **Not included.** The optional Quarto report engine (`lcqc_render(engine = "quarto")`) needs the Quarto
  CLI and a LaTeX installation, which are not bundled; the app uses the built-in report engine. There is no
  desktop build for macOS or Linux.
