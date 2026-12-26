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
  sandbox/Test-InSandbox.ps1 install / run / uninstall test in Windows Sandbox (-UserTests: other Windows users)
  sandbox/UserProbe.R        database probe the sandbox test runs as a test user (never shipped)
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
    a mock session, and that none of this wrote anything into the installed package folder. From 1.4.0, five
    more checks run after the PDF report (so the last check covers them too), about 4 s in all:
    *1.4.0 database* creates a database of the current schema (3 from 1.5.0) in a temporary folder with a non-ASCII name
    (`LCQC Database Çıktı`), finds the largest peak of `extdata/simlc1.csv` with `lcqc_process()` and makes an
    approved method version (the app's `default_settings.json`) with that peak named and one fixed release
    specification on its rt (±10 %), a product with that default method, a lot, column `ST-0001`, an approved
    default template, and the actor `SELFTEST\qc` registered as a signatory; *1.4.0 analysis* processes the
    file against the method, writes the `.lcqc` (`lcqc_run_write()`) and records it with `lcqc_db_record()`:
    the evaluation must be an automatic pass; *1.4.0 certificate* requests an English certificate (the
    `unassigned_peak` flag of the file's unnamed peaks acknowledged), approves it with the real PDF drawing,
    and verifies the PDF by the file and by its verification code (both "genuine"); *1.4.0 trends and exports*
    draws a control chart (one point, limits from the method), exports CSV and JSON and writes an ANDI `.cdf`
    that `read_chrom()` reads back; *1.5.0 instrument values and corrected plates* saves an instrument's
    extra-column values, reads them back, calculates MOM, Nc and the gradient peak capacity and draws a report with
    them; *1.4.0 test-mix presets parsed* reads every preset run. The temporary
    folder is deleted afterwards (`[WARN]` if it cannot be). The database checks build on each other: after a
    failure the later ones fail with "needs the check before it". Without a bundle, install the sources into
    a library of their own and name it in `LCQC_SELFTEST_LIB`; from the folder above the sources:
    `R CMD INSTALL --no-docs --no-multiarch --no-byte-compile --library=<lib> lcqc`, then
    `LCQC_SELFTEST_LIB=<lib> Rscript lcqc/desktop/app/selftest.R`. That library goes in front of the R
    installation's libraries and the "Bundled R library only" check prints `[SKIP]`; the variable is ignored
    when `LCQC_DESKTOP=1` (the launcher), so a bundled run is unchanged. An error that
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
   `Sys.setenv(LCQC_FULL_TESTS = "true"); devtools::test()`. When the database code changed, also run levels 1
   and 2 of `inst/validation/db_network_share.md` (the stress script locally, then with two SMB clients) and
   record the results there. For 1.4.0, also fill in the manual checks of
   `inst/validation/manual_checks_1.4.0.md` (paper certificates read by native speakers, a batch on the network
   share with two clients, approval with two Windows logins, an ANDI file in a CDS or LIMS, the browser checks).
   Then add the release to `NEWS.md`, bump `Version` in DESCRIPTION and commit everything (`git status` clean).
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
   `<out>\sandbox-test\run-<time>` (`SUMMARY.txt`, logs, screenshots; `-ResultsDir` to change). Use
   `-BuildDir <out>` for a build folder other than the default. When the launcher, the installer or the
   database code changed, add `-UserTests` (about 40 minutes more; `-SkipStandard` runs only these): inside the
   sandbox it creates local users with non-ASCII names, installs and runs LCQC as each of them, with 8.3 short
   names on and then off (`fsutil 8dot3name set 1`, the "Türker Ayan" case), and checks `LCQC_DATA_DIR` (ASCII; the
   private `%ProgramData%\LCQC\users\<SID>` folder and its permissions), the self-test (with its database
   line and, from 1.4.0, the *1.4.0 database*, *analysis*, *certificate* and *trends* lines passed), "Create in Documents", a
   database reopening after a restart, a non-ASCII `LCQC_DB_PATH`, and that uninstalling keeps the preferences,
   the outbox and the databases.
5. Publish a GitHub release `v<ver>` with the setup and the portable zip attached, and offer `sources\` from
   the same place. Do not mark it draft or pre-release. The app's update check reads GitHub's "latest
   release", so publishing it is what tells users about the new version.

Keep the `AppId` in `LCQC.iss` unchanged forever. It is how an update finds the existing installation.

## What LCQC 1.4.0 adds

LCQC 1.4.0 adds test methods with named peaks and specifications, batches and column certificates
(`design/phase3_certificates_spec.md`), the tab-4 peak editor (`design/peak_editor_spec.md`), and trends, LIMS
exports and standard test mixes (`design/phase6_trending_exports_testmixes_spec.md`). No new R package is needed:
the bundle's package set is unchanged (`pdftools` is used only by the tests and is not bundled).

**Package parts** (`R/`): `engine.R`, `engine_args.R`, `settings_upgrade.R`, `read_csv.R` (processing without the
app: `lcqc_process()`, `lcqc_step_args()`); `method_spec.R`, `spec_format.R`, `replicates.R`, `method_check.R`
(named peaks, specifications, %RSD limits, rounding and the decision rule); `batch.R`, `batch_job.R`,
`batch_report.R`, `db_batch.R` (batches and the background job runner); `db_cert*.R`, `cert_template.R`,
`cert_pdf.R`, `cert_labels.R`, `qr.R` (requests, approval, numbering, templates and the layout engine, the PDF,
verification); `peak_edit.R` (the peak editor); `trend_spc.R`, `trend_plot.R`, `trend_report.R`, `trend_labels.R`
(control charts and capability); `export.R`, `export_labels.R`, `netcdf_write.R` (LIMS exports and the ANDI writer);
`testmix.R`, `testmix_labels.R` (the test-mix presets in `inst/testmixes/`). The placeholder certificate templates
are in `inst/templates/`, the export layout documents in `inst/schemas/`. `labels.R` (`lcqc_labels()`) holds the
code labels in English, Russian and Turkish. App strings are in `inst/shiny-app/www/i18n/zz_p3_*.json`,
`zz_p6_*.json` and `zz_peak_editor.json`; the help pages in `inst/shiny-app/help_mds/`.

**Example data and the demo database** (`R/examples.R`): `lcqc_examples()`, `lcqc_example_path()` and
`lcqc_db_demo()`. The example files are synthetic ANDI files in `inst/examples/` (three sets, about 350 kB:
`srm870-lot-A`, `srm870-replicates`, `tanaka`), made by `data-raw/examples.R` with the internal generator
(`.lcqc_ex_design()`, `.lcqc_ex_chrom()`) that `lcqc_db_demo()` also uses for the history of the demo database, so
the two always belong together; `test-examples.R` checks that the shipped files are what the generator makes. They
are part of the installed package, so the bundle carries them with no change to `build_desktop.R`. In the app:
*Open the demo database...* on the Database tab without a database (built with `db_bg_task()`, about 45 s; folder
*Documents\LCQC demo*, the file `LCQC-DEMO.txt` marks it so that only a demo database is ever replaced; built only in a new or empty
folder, and a rebuild removes only the demo's own files: `.lcqc_demo_where()`), *Use the example files* in the batch
wizard (the set lot-A or replicates, a copy in `<data folder>/examples`), and three ANDI files in tab 1's example
list; strings in `zz_examples.json`, help page `examples_help_*.md`. Tests: `test-examples.R`,
`test-shiny-examples.R`.

**Tests.** The Phase 3 package tests (`test-spec.R`, `test-rsd.R`, `test-ident.R`, `test-engine*.R`,
`test-db-methods.R`, `test-db-eval.R`, `test-db-group.R`, `test-db-batch.R`, `test-db-cert*.R`, `test-cert-pdf.R`,
`test-db-peak-edits.R`, ...), the app tests by screen (`test-shiny-db-*.R`, `test-shiny-p3-*.R`, `test-shiny-run-all.R`,
`test-peak-editor-tab4.R`), the Phase 6 tests (`test-spc.R`, `test-db-trend.R`, `test-export.R`, `test-testmix.R`,
`test-shiny-db-trends.R`, `test-shiny-db-export.R`, `test-shiny-db-testmix.R`, `test-shiny-db-p6-hooks.R`), the
example data (`test-examples.R`, `test-shiny-examples.R`) and
`test-i18n-consistency.R` (machine checks of the Russian and Turkish texts: none empty, placeholders kept, fixed
terms used consistently). The 1.3.0 database fixture `tests/testthat/fixtures/db/db-1.3.0.sqlite` checks the
upgrade.

**Upgrading a shared database.** The first 1.4.0 PC with write access offers *Upgrade the database* (schema 1 to 2,
after a snapshot to `lcqc-backups\before-schema-2-<time>.sqlite`, in one transaction). Afterwards PCs with 1.3.0
open the database read-only, so update every PC that shares it at the same time. LCQC 1.5.0 does the same from
schema 2 to 3 (the instrument's extra-column values only); PCs with 1.4.0 then open it read-only. Ask the users for a backup
(*Back up now*) first. Certificates (PDFs) are stored in `lcqc-archive` like every other document.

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

## Database: notes for IT

From LCQC 1.3.0 the app can keep a database of products, lots, column serial numbers and saved analyses
(the *Database* tab; users' side in [README.md](README.md#database-columns-lots-and-saved-analyses), full
design in `design/phase2_database_spec.md`). It is one SQLite file plus two folders, used directly by every
LCQC on the network. There is no server process and no service to install.

```
<database folder>\
  lcqc.sqlite            the database (rollback journal, never WAL)
  lcqc.sqlite-journal    exists only while a PC is saving, or after a save was interrupted: never delete it
  lcqc-archive\          every saved analysis and document, named by its SHA-256; files are added, never changed
  lcqc-backups\          LCQC's daily snapshots (14 daily + 12 monthly)
  MOVED.txt              only after a move or a restore: points every PC to the new file
```

**How LCQC uses the file.** Each operation opens the file, works and closes it again; nothing is held open
while a user looks at a screen. A save takes the write lock up front (`BEGIN IMMEDIATE`), for typically under
200 ms on a LAN; another PC that wants to save meanwhile waits up to 10 s, retries twice, and then tells the
user that the database is busy (nothing is saved and nothing is lost). Writes use `synchronous = FULL`. Every
write also checks inside its transaction that the file is still the database it opened (not upgraded, moved
or replaced by a restored copy since). Each PC remembers how far the database had got (`change_seq`); if it
ever finds the file older, it warns the user and asks before saving, which catches an old copy put over the
live file, a restored server snapshot and writes lost to broken locking.

### Requirements for a shared folder

The database can be shared by a handful of PCs (up to about five that save regularly) on one office network.

* A Windows file share, or a NAS that speaks SMB 2 or 3. Disable SMB1.
* Samba-based NAS: on the LCQC share set `oplocks = no`, `level2 oplocks = no`, `kernel oplocks = no` and
  `posix locking = yes` (SMB2 leases follow the oplock settings).
* Never NFS, WebDAV, a cloud mount or a cloud-synced folder (OneDrive, Dropbox, Google Drive, iCloud Drive,
  Box), and never replicate the folder with DFS-R or other sync software. Copies made behind SQLite's back
  break its locking and lose or damage data. Not over a VPN or WAN.
* Users connect through the UNC path (`\\server\share\LCQC\lcqc.sqlite`), not a mapped drive letter, so that
  every PC sees the same path.
* Every LCQC user needs **Modify** rights on the database folder and its subfolders: SQLite creates and
  deletes the `-journal` file next to the database on every save, and LCQC adds files to `lcqc-archive` and
  `lcqc-backups`. A user with read rights only gets a read-only database (search, view and reports work).
* Keep the path of the folder under 150 characters (LCQC refuses longer ones when it creates a database).
* Optional hardening: LCQC never changes or deletes a file in `lcqc-archive`, so the Delete permissions may be
  removed there for users.
* If saving becomes slow, exclude `*.sqlite-journal` in the database folder from on-access virus scanning.
* The same LCQC version on every PC. After an upgrade that changes the database layout, older versions can
  only read it.

For more PCs, several sites or a WAN, a server database would be needed; LCQC 1.3.0 does not offer one.

**Checks LCQC makes.** When a database is created or chosen, and once per start, LCQC runs a lock probe on a
scratch file in the folder. It shows that the folder supports byte-range locks and that the journal can be
created. It cannot show that locking works *between* PCs, because Windows may arbitrate two handles of one
PC by itself. When the probe fails, the database opens read-only unless the user ticks *This database is used
from this PC only*. Locking between PCs is what the two-PC test is for: run it on the real share before the
lab relies on it. The protocol, a 30-minute checklist and the stress script are in
[`inst/validation/db_network_share.md`](../inst/validation/db_network_share.md) and `db_stress.R` next to it
(installed with the app as `R\library\lcqc\validation\`).

### Pointing PCs at the database

Each PC uses, in this order:

1. the database the user chose on that PC (*Settings*, *Change...*; *Disconnect* also counts as a choice);
2. the environment variable `LCQC_DB_PATH`;
3. `site-settings.json` in the LCQC program folder;
4. none: the Database tab offers to create or open one.

So IT can give every PC a default without touching users' choices. `LCQC_DB_PATH` holds the path of the
database file, for example set for all users by Group Policy, or per user with
`setx LCQC_DB_PATH "\\srv\QC\LCQC\lcqc.sqlite"`. The launcher passes it on unchanged. `site-settings.json`
goes next to `LCQC.exe` (for an all-users install in `C:\Program Files\LCQC`), UTF-8, with backslashes
doubled as JSON requires:

```json
{"db_path": "\\\\srv\\QC\\LCQC\\lcqc.sqlite"}
```

Updates keep it. Uninstalling leaves it, and with it the program folder; delete both by hand if wanted.

### What each PC keeps

Per user and PC, outside the database: `preferences.json` (which database, its identity and the last change
counter seen, the display name, the chosen instrument and test mix, the column choices of the history
viewer, and from 1.4.0 the defaults of the LIMS export), `outbox\` (analyses that could not be saved while the
database was offline, waiting to be saved), `cache\` (chromatogram traces fetched from the archive) and, from 1.4.0,
`batches\` (the working folders of batches: their files and results until the batch is saved; a batch can only be
resumed on the PC that holds its folder; the folder and the number of batch workers can be changed on the Database
*Settings* page, and should stay on a local disk). The launcher always sets `LCQC_DATA_DIR` to this
folder, as an ASCII path because R mishandles some non-ASCII paths: `%LOCALAPPDATA%\LCQC` when that path is
ASCII, else its 8.3 short form, else `%ProgramData%\LCQC\users\<user SID>`, created readable by that user,
SYSTEM and administrators only (the same rule as the temporary folder above). Any value set by IT is replaced.
Without any usable folder, the preferences last for the session only and there is no outbox. When LCQC runs
from R (`lcqc::run_app()`), `LCQC_DATA_DIR` is used if set, else `<home>\LCQC`.

The launcher also passes the Documents folder as `LCQC_DOCUMENTS_B64` (base64 of its UTF-8 path), so that
*Create in Documents* proposes the right folder for any user name. If Documents is inside a OneDrive folder,
the proposal is `%USERPROFILE%\LCQC Database` instead. Neither variable is meant to be set by IT.

### Backups

* **Daily snapshot** (automatic): the first PC with write access that opens the database on a day copies it
  into `lcqc-backups` in a background process. It waits for a quiet moment (no change for 30 s) and then
  holds a shared lock while it copies the file: other PCs can read, and a PC that saves waits until the copy
  is done. *Settings* shows this **lock time**, and warns above 3 s.
* **Second backup.** The snapshots live on the same disk as the database. Set a *Second backup folder* on
  another disk or server in *Settings* (a snapshot, an incremental copy of the archive and a manifest every
  few days), or tick *IT backs up this folder* if your server backup covers the folder. LCQC reminds the
  users weekly until one is set.
* **Your own file backup** of the folder is a good second layer. Back up the whole folder including
  `lcqc-backups`: a file-level backup can catch `lcqc.sqlite` in the middle of a save, while LCQC's snapshots
  are always consistent. To go back, restore through LCQC, never by putting a file over the live
  `lcqc.sqlite` (that is exactly what the "database is older" warning catches): copy the file from your
  backup into `lcqc-backups` under a new name ending in `.sqlite`, then use *Settings*, *Restore...*. The live
  file is never overwritten; the restored copy becomes a new file that every PC switches to.
* **Scheduled backup on the file server**, recommended when the lock time stays above 3 s or the share is
  slow. On the server the copy is local and fast. The server needs the LCQC desktop version (all-users
  install, see above; nobody has to start the app there) or R with lcqc, at the same version as the PCs.
  Run it under an account with Modify rights on the database folder and write rights on the backup folder.
  Use the server's local path. For example `C:\LCQC-backup\lcqc-backup.cmd`:

  ```bat
  @echo off
  "C:\Program Files\LCQC\R\bin\x64\Rscript.exe" -e "db <- lcqc::lcqc_db_open('D:/QC/LCQC/lcqc.sqlite', actor = lcqc::lcqc_db_actor(name = 'Server backup')); lcqc::lcqc_db_backup(db, 'E:/LCQC-backup')" >> "C:\LCQC-backup\backup.log" 2>&1
  ```

  and, from an administrator prompt, a daily task at 02:30:

  ```
  schtasks /Create /TN "LCQC database backup" /TR "C:\LCQC-backup\lcqc-backup.cmd" /SC DAILY /ST 02:30 /RU "DOMAIN\svc-lcqc" /RP *
  ```

  Each run writes `E:\LCQC-backup\db\lcqc-<UTC time>.sqlite` with a `.manifest.json` (identity, SHA-256,
  last history entry), copies new archive files to `E:\LCQC-backup\archive` (each verified, nothing ever
  deleted), records the backup in the database's history and runs a quick check. A failure ends with a non-zero
  exit code, which Task Scheduler shows as the last result; the log has the reason. Old snapshots in the
  target are not removed: prune them by your own retention rule. Without the second argument the snapshot
  goes into `lcqc-backups` instead (daily file name). After a *Restore* or *Copy and use the copy...*, change
  the path in the task: the old file is then marked as moved and opens read-only.

### Moving the database

To move it to another server or folder, use *Settings*, *Copy and use the copy...* (`lcqc_db_move()`). It
makes a consistent snapshot, copies the archive, switches this PC and marks the old database as moved, so
the other PCs are sent to the new one. If the folder must be copied by hand, first close LCQC on every PC,
then copy the whole folder, including any `lcqc.sqlite-journal` file: without it, a copy taken after a crash
is broken.

### Uninstall

Uninstalling never touches the database: not its folders (`lcqc.sqlite`, `lcqc-archive`, `lcqc-backups`,
wherever they are), not the users' preferences and outbox in `%LOCALAPPDATA%\LCQC` (only its `desktop`
subfolder with the logs is removed, for per-user installs), and not `%ProgramData%\LCQC`. Delete them by
hand if a PC leaves the lab, after checking that its `outbox` is empty.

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
