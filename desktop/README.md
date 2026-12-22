# LCQC for Windows

The full LCQC app as a normal Windows program. It opens in its own window, and you do not need R or
anything else: everything is included.

## Download

Get the latest version from the [releases page](https://github.com/Deniz-Koseoglu/lcqc/releases/latest),
under **Assets**:

| File | Choose it if |
|---|---|
| `LCQC-<version>-win64-setup.exe` | you want to install LCQC (recommended) |
| `LCQC-<version>-win64-portable.zip` | you prefer not to install: unzip it anywhere and double-click `LCQC.exe` |

Ignore everything else in the list, including *Source code (zip)*, *Source code (tar.gz)* and the
`sources` file. Those are for programmers and will not start the app.

**You need:** Windows 11, or Windows 10 version 1903 (May 2019 Update) or later, 64-bit, and about 500 MB of
free disk space. On older Windows 10 versions LCQC may show or read some characters wrongly (for example in
file names, or Russian and Turkish text).

## Install

1. Run the setup file. You do not need administrator rights.
2. Windows may show **"Windows protected your PC"**. Click **More info**, then **Run anyway**.
3. Choose where to install it (the suggested folder is fine) and whether you want Start menu and desktop
   shortcuts.

To keep LCQC on the taskbar: start it, right-click its taskbar button, and choose *Pin to taskbar*.

## Use

* **Start** LCQC from the Start menu or the desktop shortcut. The first start after installing can take
  a few minutes while Windows scans the new files; later starts are much faster.
* **Quit** by closing the window.
* **Reports and exports** are saved to the folder you choose in the app (your Documents folder unless you
  pick another one). Method files (settings only, *.json) and complete analyses (*.lcqc: the chromatogram,
  every setting and all results, opened later exactly as they were left) are saved and opened with the
  *Save/load* button; they ask where to save them, as in any other program.
  Nothing is saved inside the program folder, so updating or uninstalling LCQC does not touch your files.

LCQC works **without internet**. Only the check for new versions needs it.

## Update

When you start LCQC, at most once a day, it checks whether a newer version exists and shows a notice with
a download link if so. Nothing is downloaded or installed on its own. To update, download the new setup
file and run it; it replaces the old version.

To switch the check off, click the LCQC icon at the top-left corner of the window and untick
*Check for updates automatically*.

## Uninstall

Open Windows *Settings → Apps*, find LCQC, and choose *Uninstall*. For the portable version, just delete
the folder.

## If something goes wrong

* **Run the self-test.** It checks every part of the app and reports what passed and what failed. If you
  chose the Start menu shortcut during setup, open the Start menu and pick *LCQC self-test*
  (*LCQC sistem testi* in Turkish, *LCQC — самодиагностика* in Russian).
* **"The LCQC window is not responding."** A large plot (for example of a long GC run) can keep the window
  busy for a while. Click **Wait**: nothing is lost, and the message closes by itself when the window is
  ready again.
* **The app opens in your web browser instead of its own window.** This is normal on some Windows 10 PCs
  that lack a Microsoft component the app window needs. LCQC works the same way, with two differences:
  files you download from the app go to your browser's Downloads folder instead of asking where to save,
  and an LCQC icon next to the clock lets you reopen or quit the app.
* **Reporting a problem.** Open an issue on the [issues page](https://github.com/Deniz-Koseoglu/lcqc/issues)
  and attach the log file. To find it, click the LCQC icon at the top-left corner of the window and choose
  *Show log file*. If the app does not start at all, paste `%LOCALAPPDATA%\LCQC\desktop\logs` into the
  File Explorer address bar and attach the newest file there.

## Mac and Linux

There is no desktop version for Mac or Linux. If you use R, install the package together with the packages
the app needs (`dependencies = TRUE`) and start the app from R:

```r
install.packages("remotes")
remotes::install_github("Deniz-Koseoglu/lcqc", dependencies = TRUE)
lcqc::run_app()
```

---

IT departments (installing for all users of a PC), or building LCQC desktop yourself? See
[DEVELOPER.md](DEVELOPER.md).
