### Database: where it lives, sharing, backups and checks

#### Where the database lives
The database is one file, **lcqc.sqlite**, in a folder (by default *Documents\LCQC Database*). Next to it are
**lcqc-archive**, which keeps every saved analysis, certificate and imported file unchanged and named by its
fingerprint (SHA-256), so a swapped or damaged file is detected when it is opened, and **lcqc-backups**, with the
automatic snapshots. Keep the three together. If Documents is synced to OneDrive, the database goes to your user folder
instead: cloud-sync folders (OneDrive, Dropbox, Google Drive, iCloud, Box) break the file locking a database needs, so
LCQC never creates a database there and warns when one is opened there.

**Settings > Change...** opens another database (a file or its folder; on a network share use the server path such as
*\\\\server\\share\\LCQC\\lcqc.sqlite* rather than a mapped drive letter). **Create new database here...** makes a new,
empty one. LCQC never creates a database without asking: when the file is missing, it says so.
**Disconnect** makes LCQC work without a database on this computer; the database itself is not changed.
**Open the demo database...** on the setup card builds a demo database with synthetic data in a folder of its own
(*Documents\LCQC demo*), to try LCQC with the example files; see its help.

#### Sharing between a few computers
Put the database folder on a **Windows file share** (or a NAS speaking SMB 2 or 3) and point each computer at it
(**Copy and use the copy...** moves an existing database there: the database and its archive are copied, every computer
then uses the copy, and the old one is marked as moved and opens read-only). Rules:
* a handful of computers on the office network; not over a VPN or WAN;
* never a cloud-sync folder, NFS or WebDAV, and never replicate the folder with DFS-R or sync software;
* every user needs **Modify** rights on the folder (SQLite writes a journal file next to the database);
* keep the folder path under 150 characters;
* the same LCQC version on every computer;
* for a Samba NAS: on the LCQC share *oplocks = no*, *level2 oplocks = no*, *kernel oplocks = no* and
  *posix locking = yes*; SMB1 disabled.

LCQC never holds the database open: every operation opens it, works for a fraction of a second and closes it. When two
computers save at the same moment, one waits; after 10 seconds and two retries it says *The database is busy*, and
nothing is lost (the dialog keeps your input). Lists refresh every 30 seconds while the Database tab is open.

#### The lock probe (a basic check only)
When a database is opened, LCQC checks on a scratch file that the folder supports file locking. A failure means the
database can be used safely from **one computer only**: it then opens read-only, unless you tick *This database is used
from this PC only*. The probe cannot prove that locking works **between** computers (two connections of one computer
may be arbitrated by Windows itself). That is checked by a test with two computers before going live, and by the
change counter: each computer remembers how far the database had got; if it ever finds the database **older** than
before (an old copy put over it, a server snapshot restored, or a save lost by broken locking), it shows a red warning
and saving needs **Continue anyway**, which is recorded. Ask the administrator before continuing.

#### Problem states
*Offline* (the folder cannot be reached): saving keeps the analysis in the **outbox** of this computer, to be saved when
the database is back (*Save now*). *Read-only*: no write access, made by a newer LCQC, an upgrade is needed, the database
was moved or restored elsewhere, another database is at the same path, or the database went back in time. The reason is
shown on every page; searching, viewing and reports still work.

#### Backups and the lock time
**Daily snapshot**: the first computer that opens the database on a day makes a snapshot into *lcqc-backups* in the
background (14 daily and the first of each of the last 12 months are kept). It waits for a quiet moment and copies the
file while other computers can still read; a computer that saves meanwhile waits. Settings shows how long the database
was held (**lock time**); above 3 seconds it is shown in amber: then ask IT to run the backup as a scheduled task on the
file server, where it is fast:
*Rscript -e "lcqc::lcqc_db_backup(lcqc::lcqc_db_open('D:/QC/LCQC/lcqc.sqlite'))"*.

**Second backup**: the snapshots sit next to the database, so they do not protect against the loss of that disk. Set a
**second backup folder** on another disk or server (with an interval in days), or tick **IT backs up this folder**.
LCQC reminds you every week until one is set. **Back up now** makes a snapshot at once (to the second folder when one
is set, together with a copy of the archive and a manifest). Never copy *lcqc.sqlite* with Explorer while someone may be
saving: the copy can be broken. IT's nightly backup of the folder is a good second layer.

#### Restore
**Restore...** lists the snapshots. The live file is **never overwritten**: the snapshot becomes a new database file.
* *In this folder* (default, after a bad edit or a damaged file): the new file uses the archive in place.
* *Into a new, empty folder* (after the loss of the disk): the archive files are copied from the second backup.

The old database is marked as moved (in the database, with a *MOVED.txt* file, and by renaming it when nobody has it
open): every computer is sent to the restored copy, and a computer that still has the old one open cannot save into it.
Work saved after the snapshot was taken is not in the restored copy. A snapshot of **another** database is refused
unless you confirm *Restore it anyway*.

#### Checks
**Check** runs the integrity checks: *Quick* (SQLite's quick check, the last 100 history entries, the archive files,
the age of the snapshots), *Full* (also SQLite's full integrity check, the whole history chain and the fingerprint of
every analysis record) and *Deep* (also reads every archived analysis again and compares its results with the stored
ones). Each run is recorded with its result. A damaged database is never repaired automatically: restore a snapshot.

#### Upgrades
A new LCQC version may need a newer database layout. The database then opens read-only with **Upgrade the database**:
a snapshot is made first, then the upgrade runs as one step (all or nothing). After it, computers with an older LCQC can
only read the database: update LCQC on every computer.

#### What the history proves, and what it does not
Every change is recorded with who (Windows login and your name), when, on which computer and why, and the history
entries are **chained by fingerprints**: changing or deleting an entry afterwards breaks the chain, and the full check
finds it. Archived files are named by their fingerprint, so a swapped file is found when it is opened. What it does
**not** prove: anyone who can write to the database file can change data with another program without an entry, or
rewrite the whole chain. LCQC does not protect against that (it has no user accounts and no electronic signatures):
keep write access to the folder to the people who need it and keep a second backup.

#### Certificates (LCQC 1.4.0)
The **Certificates** card holds the database-wide certificate settings; each change asks for a reason and is recorded.
* **Number formats** of column and of lot certificates, with the tokens {YYYY} or {YY} (the counter restarts each
  calendar year in the company time zone) and one counter such as {#####}. The card shows the next number the format
  gives; a format that would give a number already used is shown in red. Column and lot certificates need different
  formats. Changing a format renumbers nothing.
* **Company time zone**: the year of a number and the dates printed on certificates are this zone's.
* **Always a second person**: the approver must differ from the requester and from whoever saved the tests (off by
  default: self-approval is allowed and recorded). **Instrument qualification required**: a chosen instrument must be
  qualified on the test date (off by default).
* **Default certificate template**: used when neither the method version nor the product line names one.
* **Signatories**: the Windows logins that may approve certificates, with the name and title printed (per language).
  Adding, editing, retiring or reactivating one needs a reason. The name and title are copied into each certificate at
  approval, so a later change does not change an issued certificate.
* **Certificate numbers**: lapsed numbers with their reasons. A number left reserved without a pending request can be
  lapsed here (with a reason): every number is on a certificate, on a pending request, or lapsed.

#### Batches on this computer
The batch working folder (by default *batches* in the LCQC data folder) and the number of batch workers are kept on
this computer only. A batch keeps its files and results there until it is saved; use a local folder.

#### LIMS export (this computer)
The **LIMS export** card holds this computer's defaults for the *Export for LIMS...* dialog: the format (CSV, JSON or
ANDI chromatograms), the CSV separator and the byte order mark that some spreadsheet programs need. Nothing is exported
automatically: export from the Analyses, Batches or Lots page, or with `lcqc_db_export()` in a script.
