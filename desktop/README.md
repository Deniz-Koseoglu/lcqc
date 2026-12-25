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

**Updating to 1.4.0 with a database.** LCQC 1.4.0 changes the database layout. Back up the database first
(*Settings* on the Database tab, *Back up now*), then choose *Upgrade the database* there. Afterwards, PCs that still
run LCQC 1.3.0 can only look at the database, not save to it, so update every PC that shares it at the same time.

## New in LCQC 1.4.0

* **Test methods and automatic verdicts.** *Database > Products & methods*: a test method version names the peaks of
  your test mix and holds the specifications; saved tests are then judged PASS or FAIL by LCQC.
* **Batches.** *Database > Batches*: test a whole folder of column test files at once, review, and save.
* **Column certificates.** Requested when saving, approved on *Database > Approvals* by a person registered as a
  signatory (*Database > Settings*, Certificates card), and kept in the database; each column's certificates are on
  its column card. After approving, *Download* gives the PDFs in one zip file, named by certificate number (for
  example for your website). The PDFs are also kept in the database's `lcqc-archive` folder. Certificate layouts:
  *Products & methods*, Certificate templates.
* **Peak editor.** *Edit peaks* on the peak detection tab: move peak limits and baselines, merge, delete, split or
  add peaks.
* **Trends.** *Database > Trends*: control charts of a product, column by column and lot by lot.
* **Exports for a LIMS.** *Export for LIMS...* on the Analyses, Batches and Lots pages (CSV, JSON or ANDI .cdf files);
  *Save chromatogram as ANDI (.cdf)* in the report tab.
* **Standard test mixes.** *New method from a test mix...* on *Products & methods* (NIST SRM 870, Engelhardt, Tanaka).
* **Try it with the demo database.** On the Database tab with no database open, *Open the demo database...* builds a
  demo database with synthetic data in its own folder (*Documents\LCQC demo*, about a minute) and opens it: tested
  lots with certificates and control charts, and a new lot to test with the example files (*Use the example files* in
  the batch wizard). Your own database is not touched; its help page walks you through it.

Each page has a help button (?) with the details.

## Database: columns, lots and saved analyses

LCQC can keep records of your products, lots, column serial numbers and saved analyses, so that you can find
every test of a column and trace a lot. All of this is on the **Database** tab. The database is optional:
without one, LCQC works as before.

**Starting.** On the Database tab, choose *Create in Documents* for a new database on this PC, *Open an
existing database* to use one that already exists (for example in a shared network folder), or *Work
without a database*.

**Where it lives.** One folder holds everything (by default `Documents\LCQC Database`):

| In the folder | What it is |
|---|---|
| `lcqc.sqlite` | the database itself |
| `lcqc-archive` | every analysis, certificate and imported file saved to the database, kept unchanged |
| `lcqc-backups` | the automatic daily copies of the database |

Keep the three together and do not rename them. If your Documents folder is synced to OneDrive, LCQC
suggests `C:\Users\<you>\LCQC Database` instead, because cloud-synced folders damage databases. This PC's
own settings (which database it uses, your name, analyses waiting to be saved, batches not saved yet) are kept
apart from the database, in `%LOCALAPPDATA%\LCQC`.

**Sharing it between a few PCs.** A handful of PCs on the office network can use the database at the same
time. No server program is needed, only a shared folder:

1. Ask IT for a folder on a Windows file server or a NAS that every LCQC user may change files in. IT will
   find what they need in [DEVELOPER.md](DEVELOPER.md#database-notes-for-it).
2. On the PC that already has the database, open *Settings* on the Database tab, choose *Copy and use the
   copy...* and then the shared folder. Type the server path (`\\server\share\LCQC`), not a drive letter
   such as `S:`. The database and its archive are copied there; the old one stays where it was, read-only.
3. On every other PC: *Settings*, *Change...*, and pick `lcqc.sqlite` in the shared folder.
4. Use the same version of LCQC on every PC.

Before relying on a shared folder, ask IT to run the 30-minute test with two PCs described in
[db_network_share.md](../inst/validation/db_network_share.md).

When two PCs save at the same moment, one of them waits. If it has to wait too long, LCQC says *The database
is busy*: nothing was saved and nothing you typed is lost, so just try again. If the shared folder cannot be
reached (*Database offline*), *Save to database* offers *Keep it and save later*: the analysis waits on this
PC, and LCQC offers to save it as soon as the database is back.

**Backups.** Every day, the first PC that opens the database copies it into `lcqc-backups` (the copies of the
last 14 days and one per month for a year are kept). These copies sit next to the database, so they are lost
with its disk. On the *Settings* page, therefore, either choose a *Second backup folder* on another disk or
server, or tick *IT backs up this folder* if IT already does. LCQC reminds you every week until one of the
two is set. *Back up now* makes a copy at once.

**Restore.** *Settings*, *Restore...* lists the copies. LCQC never overwrites the database: the copy becomes a
new database file in the same folder, and every PC switches to it by itself. Work saved after the copy was
made is not in it.

**Please do not:**

* put the database folder in OneDrive, Dropbox, Google Drive, iCloud Drive or Box, or in any other folder
  that software keeps in sync. LCQC refuses to create a database there and warns when one is opened there;
* copy, move or replace `lcqc.sqlite` in File Explorer while LCQC is open on any PC: the copy can be broken.
  Use *Back up now* for a copy and *Copy and use the copy...* to move it;
* put an old copy over the database. LCQC notices ("This database is older than what this PC saw") and asks
  before it saves anything; ask whoever looks after the database before you continue;
* delete a file named `lcqc.sqlite-journal` next to the database. It is there while a PC is saving, and after
  a crash it holds what is needed to undo the unfinished save;
* change, delete or rename anything in `lcqc-archive`, or change `lcqc.sqlite` with other programs;
* use a shared database over a VPN, between sites, or from more than about five PCs that save often.

## Uninstall

Open Windows *Settings → Apps*, find LCQC, and choose *Uninstall*. For the portable version, just delete
the folder.
Neither deletes your reports and method files, nor the database, its archive (with the certificates) and backups,
or this PC's database settings and unsaved batches.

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
