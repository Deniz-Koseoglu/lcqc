# LCQC database on a network share: validation protocol

LCQC version 1.3.0 (development). This document defines how the shared use of an LCQC database (one SQLite file
in a folder on a Windows file share or NAS, used by several PCs at once, with no server) is validated: what is
tested, how, and what counts as a pass. It closes the "network share" part of the test plan of
`design/phase2_database_spec.md` (sections 3 and 7) and its question Q3 (a two-PC test on the lab's real share before
go-live).

**Why a separate protocol.** SQLite keeps a database consistent between processes by file locks. On a local disk the
operating system enforces them, and the package tests prove the behaviour there. On a network share the locks are
enforced by the file server and the SMB client of every PC, and their quality varies (old NAS firmware, SMB1, client
caching, Samba oplocks). No test on one PC can prove that locking works *between* PCs: two handles of one SMB client
may be arbitrated by the client itself. So shared use is validated on two levels: a developer test with two separate
SMB clients on one machine, and a run on two or more real lab PCs against the share that will hold the database.

**Tools.**

* `db_stress.R` (this folder; installed as `<R library>/lcqc/validation/db_stress.R`): several R processes per PC
  write to and read from one database through the lcqc functions for a set time, then the database is checked and
  every process's view is reconciled with the database. Usage is at the top of the script.
* The LCQC desktop version brings its own R: `<LCQC folder>\R\bin\x64\Rscript.exe`, where `<LCQC folder>` is
  `%LOCALAPPDATA%\Programs\LCQC` for a per-user install or `C:\Program Files\LCQC` for an all-users install. No other
  software is needed on the PCs.

## 1. What is tested

| Risk | What would happen | How it is tested | Section |
|---|---|---|---|
| Locks not honoured between PCs | two saves interleave; damaged file or lost rows | concurrent writers on two SMB clients; SQLite integrity check, full LCQC check, reconciliation of every process's commits with the rows found | 3, 4 |
| Write lost by client caching or a broken lock | a save reported as done is missing | per process: columns and analyses it saved vs rows in the database under its login; change counter vs committed transactions | 3 |
| Database "goes back in time" | a PC sees an older state after a newer one | each process checks that the change counter never decreases (`went back`) | 3 |
| Interrupted write (network cut) | half-written transaction | network of one client cut during the run; afterwards integrity, full check and hash chain; the cut side's failures are only connection errors | 4, 5 |
| Lock contention | saves fail as busy | busy retries and busy failures counted per process | 3 |
| Backup under load | other PCs blocked for long | process 1 takes a snapshot every few minutes under load; the lock time is reported | 3 |
| Duplicate serials, edits from two PCs | duplicate rows, silent overwrite | shared serial pool and ten columns edited by every process: refusals as `exists` and `lcqc_db_conflict` | 3 |

Already covered by the package tests on a local disk (every test run; `tests/testthat`): connection rules, busy
handling and retries (`test-db-concurrency.R` (a)), two processes adding columns and analyses with shared serials
((b)), the same archive file put by two processes (`test-db-concurrency-archive.R`), lost updates by `row_version`
((d)), the lock probe ((e)), writes refused after a move or restore by another process ((f)), the problem states
including hot-journal recovery and `went_back` (`test-db-states.R`), snapshots of a large database with a concurrent
writer (`test-db-maint.R`) and the hash chain (`test-db-events.R`). This protocol adds what those tests cannot: real
SMB clients.

## 2. The stress script

```
Rscript db_stress.R --db=<path of lcqc.sqlite> [--create] [--minutes=10] [--processes=2] [--run=run1]
                    [--out=DIR] [--snapshot-every=5] [--pause-ms=50] [--report-only] [--source=DIR]
```

* It works only on a **test database** that it created itself (`--create`, named "LCQC stress test"); it refuses any
  other database. Never point it at the lab's database.
* Each PC starts `--processes` writing processes. Each process, at random until the time is up: adds columns with
  its own serials and serials from a pool shared by all processes (some collide on purpose); records complete
  analyses (`.lcqc` files built from a real processing result of the bundled example chromatogram, each with its own
  raw bytes) with a verdict; changes verdicts with a reason; ships and returns passed columns; edits the notes of ten
  columns that every process edits, from a `row_version` read up to 0.5 s earlier; reads lists, searches, column cards,
  analysis lists and the change counter. Process 1 also takes a backup snapshot every `--snapshot-every` minutes.
* Refusals the database's rules are meant to give under concurrent use (duplicate serial, changed on another
  computer, not allowed in this status) are counted as **expected**. A busy database after all of LCQC's retries
  counts as a **busy failure**; any other error as a **failure**, with its time and message.
* Every PC of one run uses the same `--run` name. Results go to `<database folder>/stress-results/<run>` (or `--out`):
  per process `worker-<PC>-<id>-W<n>.json` and a log, per PC `coord-<PC>-<id>.json` and a report
  `report-<PC>-<time>.txt`.
* When its processes have finished, each PC reports. The report opens the database read-only (it writes nothing,
  so it does not disturb another PC still running) and gives:
  * SQLite `integrity_check`, `lcqc_db_check(db, "full")` (SQLite, the whole hash chain, every record hash, the
    archive files) and the hash chain verified separately, with the number of history events;
  * per process: columns and analyses it saved / found in the database under its login, its commits, failures and
    `went back` count;
  * the change counter against the commits of all processes of the run (compared only when every PC of the run has
    finished and nobody else wrote meanwhile);
  * per operation: tried, ok, expected, busy, failed, and the write times (median, 95th percentile, maximum);
  * busy retries inside LCQC (write and read attempts that hit the busy timeout and were retried), snapshot lock
    times, the clock difference between the PC and the file server, and the first 30 failures with their times;
  * the verdict.
* `--report-only` runs no load: it checks the database and reports over every result file of the run. Run it once on
  one PC after all PCs have finished, for the combined result.

**Verdict.** `FAIL` when the integrity check is not ok, the full check finds an error (or a warning in the SQLite,
chain or records checks), the hash chain does not verify, rows reported saved are missing (lost writes), a process
has more rows than it reported without having had a failure, the change counter disagrees with the commits without
any failure, a process saw the change counter go back, or a process wrote no result. `REVIEW` when the only findings
are failures or busy failures, rows or commits explained by an interrupted write (a save that failed with a
connection error and was committed after all), or archive warnings (for example an orphan archive file left by a
save that was interrupted after its file was copied). `PASS` otherwise. The exit status is 1 for `FAIL`, else 0.

## 3. Level 1: local run (developer, every release)

Two processes on a local folder of the developer's PC, 2 minutes:

```
Rscript inst/validation/db_stress.R --db="<temp folder>/LCQC stress/lcqc.sqlite" --create --minutes=2 --processes=2 --snapshot-every=0.5 --source=.
```

Acceptance: `PASS`; per process the saved and found counts equal; the change counter rises by exactly the commits;
expected refusals of both kinds present (`add_shared:exists`, usually `edit_shared:lcqc_db_conflict`); no busy
failures. This proves the script and the package, not the network.

## 4. Level 2: two SMB clients on one machine (developer, before release)

The host shares a folder over SMB; one set of processes runs on the host, the other inside Windows Sandbox (a second
Windows with its own SMB client). These are two separate SMB clients, so locking between clients is tested.

1. **Share a folder on the host** (administrator PowerShell):
   `New-Item -ItemType Directory C:\lcqcshare; New-SmbShare -Name lcqcshare -Path C:\lcqcshare -FullAccess "$env:COMPUTERNAME\<local user>"`.
   The sandbox connects with this local account and its password. Allow *File and Printer Sharing* on the host's
   firewall for the sandbox's virtual network if needed.
2. **Start Windows Sandbox** with networking on (the default; `desktop/sandbox/Test-InSandbox.ps1` shows how the
   install test configures it). Inside it, unzip the portable LCQC build to `C:\LCQC`, then connect the share:
   `net use \\<host IP>\lcqcshare /user:<host name>\<local user> *`.
3. **Host, first** (through the share, not the local path, so the host's processes also go through SMB):
   `<LCQC folder>\R\bin\x64\Rscript.exe <LCQC folder>\R\library\lcqc\validation\db_stress.R --db=\\<host name>\lcqcshare\LCQC-stress\lcqc.sqlite --create --minutes=15 --run=sbx1`
4. **Sandbox, within a minute:**
   `C:\LCQC\R\bin\x64\Rscript.exe C:\LCQC\R\library\lcqc\validation\db_stress.R --db=\\<host IP>\lcqcshare\LCQC-stress\lcqc.sqlite --minutes=15 --run=sbx1`
5. **Network cut** at about minute 5: in the sandbox (administrator PowerShell)
   `Get-NetAdapter | Disable-NetAdapter -Confirm:$false`, wait 60 s, then `Get-NetAdapter | Enable-NetAdapter`.
   Note the two times.
6. When both have finished, on the host:
   `... db_stress.R --db=\\<host name>\lcqcshare\LCQC-stress\lcqc.sqlite --run=sbx1 --report-only`.

Expected: no damage (integrity, full check and chain ok); `went back` 0 everywhere; failures only between the cut
and about a minute after it: on the sandbox side connection errors (`lcqc_db_unreachable` and the like) or busy
failures, on the host side at most busy failures (a lock the sandbox held when it was cut stays until the server
releases it); counts agree, except possibly one interrupted save of the sandbox. Verdict `PASS`, or `REVIEW` with every item explained by the
cut. Keep the `stress-results\sbx1` folder with the release records.

## 5. Level 3: two or more real lab PCs on the production share (user-run, before go-live)

This is the test the lab runs once before relying on a shared database (question Q3 of the design). It takes about
45 minutes including preparation, of which 30 minutes of running. If it is not run, the release notes state that
shared use was validated on a two-client test setup only.

**Before the run**

- [ ] IT has set up the share as `desktop/DEVELOPER.md` ("Database: notes for IT") describes, on the server or NAS
      that will hold the real database.
- [ ] A **new, empty test folder** on that share, next to where the real database will live, for example
      `\\srv\QC\LCQC-stress`. Never the folder of the real database.
- [ ] Both (or all three) PCs: same LCQC version, on the office network (not VPN or Wi-Fi guest network), the users
      who will run the test have Modify rights on the test folder.
- [ ] The PCs' clocks are synchronised (`w32tm /query /status` shows a time source).
- [ ] Fill in the first part of the record sheet below.

**The run**

1. On **PC 1**, in a Command Prompt:
   ```
   "%LOCALAPPDATA%\Programs\LCQC\R\bin\x64\Rscript.exe" "%LOCALAPPDATA%\Programs\LCQC\R\library\lcqc\validation\db_stress.R" --db=\\srv\QC\LCQC-stress\lcqc.sqlite --create --minutes=30 --processes=2 --run=site1
   ```
   (For an all-users install use `C:\Program Files\LCQC` instead of `%LOCALAPPDATA%\Programs\LCQC`.) Wait until it
   prints `Started`.
2. On **PC 2** (and PC 3), within two minutes, the same command **without** `--create`.
3. **Network cut** at about minute 10, on PC 2 only: unplug its network cable (or switch its network adapter off) for
   about 60 seconds, then reconnect. Write down the times.
4. Optional, on a third PC that is not running the script: start LCQC, *Database* tab, *Settings*, *Change...*,
   choose `\\srv\QC\LCQC-stress\lcqc.sqlite`, and browse the *Columns* page while the test runs: the lists should
   refresh within about 30 seconds and the app should stay responsive. Afterwards switch that PC back to its usual
   database (or *Disconnect*).
5. Wait until every PC prints `VERDICT` (about 30 minutes; the check at the end takes a minute or two).
6. On PC 1, once all PCs have finished:
   ```
   "...\Rscript.exe" "...\db_stress.R" --db=\\srv\QC\LCQC-stress\lcqc.sqlite --run=site1 --report-only
   ```
7. Copy the folder `\\srv\QC\LCQC-stress\stress-results\site1` (all reports, result files and logs) and send it with
   the record sheet to whoever validates LCQC. Then delete `\\srv\QC\LCQC-stress`.

**Acceptance**

* The combined report (step 6) says `VERDICT: PASS`, or `VERDICT: REVIEW` where every REVIEW item is explained by the
  network cut: failures only from the cut until about one minute after reconnecting (connection errors only on
  PC 2; on the other PCs at most busy failures, while a lock PC 2 held when it was cut had not been released yet),
  and at most one more row than PC 2 reported (a save interrupted by the cut that was committed after all).
* `went back` is 0 for every process; integrity check `ok`; full check without errors; hash chain verified.
* Busy failures: none outside the cut. The script writes far more often than a lab does (several saves per second
  per process); if busy failures appear outside the cut, run again with `--pause-ms=500` and report both results.
* Backup snapshot lock times: below 3 s. Above that, set up the scheduled backup on the file server
  (`desktop/DEVELOPER.md`, "Backups").
* Clock difference to the file server: below 2 minutes on every PC.

If the verdict is `FAIL`, do not use this share for the database: send the results folder and the record sheet, and
keep the database on one PC until the cause is found.

**Record sheet**

| Item | Value |
|---|---|
| Date, tester | |
| Share path (UNC) | |
| Server or NAS: make, model, operating system or firmware version | |
| SMB version (`Get-SmbConnection` on a PC: column *Dialect*) | |
| For a Samba NAS: oplocks / level2 oplocks / kernel oplocks / posix locking | |
| Network between PCs and server (wired, speed) | |
| PCs (name, Windows version, LCQC version) | |
| Start and end time of each PC's run | |
| Change counter: start and end (from the reports) | |
| Network cut: PC, start and end time | |
| Combined report: integrity check, full check, hash chain | |
| Per process: columns and analyses saved / found | |
| Busy retries, busy failures, other failures (times) | |
| Write times: median and 95th percentile of `record`, maximum | |
| Snapshot lock times | |
| Clock differences | |
| Verdict and explanation of every REVIEW item | |
| Optional step 4: lists refreshed, app responsive (yes / no) | |

## 6. Results on record

| Level | Date | Setup | Verdict |
|---|---|---|---|
| 1 (local) | | developer PC, 2 processes, 2 min | |
| 2 (two SMB clients) | | host + Windows Sandbox | not yet run |
| 3 (lab share) | | | not yet run |
