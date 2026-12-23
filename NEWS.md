# lcqc 1.3.0

Changes since LCQC 1.1.1. The app and the Windows desktop version change together with the package.

## Results that change

* **Plate numbers follow the current pharmacopoeias.** The harmonized chromatography chapters (USP <621>, official
  since 1 December 2022, Ph. Eur. 2.2.46 and JP 2.00) define the plate number from the peak width at half height,
  N = 5.54 (tR/W0.5)^2. LCQC's **USP** method now means this equation; it is also the default of the app and of the
  report. The tangent-width method that LCQC called "USP" up to version 1.1, N = 16 (tR/Wtan)^2 (the USP before
  2022), is kept as **TAN** ("Tangent Width, USP before 2022" in the app). **EP** gives the same values as USP and is no
  longer part of `method = "all"`. Default plate numbers therefore change: on 141 example peaks by +1 % (median),
  between -6 % and +6 % for most peaks.
* The half-height **resolution** (`chrom_res()`, `"W50_1"`, the harmonized USP/EP/JP resolution) uses the
  pharmacopoeias' coefficient 1.18 instead of 1.176, and the plate numbers inside the `"sepret"` equation use 5.54.
* Method files and complete analyses saved by earlier versions are converted when they are opened: their "USP" plate
  setting becomes TAN and their "EP" setting becomes USP, so they calculate as they did. The results stored in an
  older complete analysis are not restored, because they were calculated with the earlier meanings; run the steps
  again.
* **Peak symmetry is labelled by the height it is measured at**: "Tailing Factor Tf (5%)" (the symmetry factor of
  USP <621> and Ph. Eur. 2.2.46, (a + b)/2a) and "Asymmetry Factor As (10%)" (b/a), in the app and on the report.
  The values do not change.

## New

* **Complete analyses (.lcqc files).** *Save/load* saves the whole analysis (the chromatogram file, every setting
  and all results) and opens it again exactly as it was left, in the app or in a later session.
* **Signal-to-noise ratio from a blank injection.** Peak detection takes an optional blank chromatogram
  (`chrom_detect(blank = )`, the *Blank Injection* field on the peak detection tab). The noise h is then measured on
  the blank as the pharmacopoeias define it, over a window of `sn_win` widths at half height around each peak
  (default 5, *Noise Window* in the app); without a blank LCQC measures it on the chromatogram as before.
* **Target Peaks detection mode.** Instead of tuning the detection filters, ask for a number of peaks: the N largest
  candidates (by area, or by height) with S/N of at least 3 are kept, and the others are merged into their neighbours
  or returned to the baseline, as the Max. Peaks filter of Shimadzu LabSolutions does. When fewer peaks are found,
  detection is repeated once with more permissive settings. In R: `chrom_detect(npeaks = , npeaks_by = ,
  tp_minsn = , tp_escalate = )`; in the app: *Target number of peaks* on the peak detection tab, with a table of the
  candidate peaks.
* **Peak-to-valley ratio** `chrom_pv()`: p/v of pairs of peaks that are not baseline-separated, as the harmonized
  chapters define it, with a *Peak-to-valley ratio (p/v)* section in the column metrics tab.
* **Relative retention.** `chrom_retf(ref = )` adds the relative retention r (adjusted, from the retention factors)
  and the unadjusted relative retention rG to a reference peak, chosen in the column metrics tab.
* **New metrics on the PDF report:** S/N, plates per metre (N/m, from the USP plate number) and the relative
  retention time (RRT). With S/N, a note says how the noise was measured (on the blank injection, or on the sample
  outside the peaks); with RRT, a note names the reference peak.
* A **formula specification** (`inst/validation/formula_specification.md`) defines every system-suitability metric,
  the pharmacopoeia text it implements and the test that checks it (`tests/testthat/test-pharmacopoeia.R`).

## Column, lot and analysis database

LCQC can now keep its own records of products, lots, column serial numbers and saved analyses: from a lot to every
column packed from it, every test of each column and every order it was shipped against, and back from a serial
number to its lot, product, test method version, instrument, test mix and analyst. The database is optional; without
one the app works as before.

* **One file, no server.** The database is one SQLite file (`lcqc.sqlite`, by default in
  `Documents\LCQC Database`) with an archive folder that keeps every saved analysis unchanged, named by its SHA-256
  fingerprint, so that a swapped or damaged file is detected when it is opened. A few PCs can share it from a folder
  on a Windows file share or NAS. Cloud-synced folders (OneDrive, Dropbox, Google Drive, iCloud Drive, Box) are
  refused, because they break file locking. See *Database* in `desktop/README.md` and the notes for IT in
  `desktop/DEVELOPER.md`.
* **The Database tab** (after the report tab), with a search box for serial numbers, lots, order references and part
  numbers (typed or scanned), and these pages:
  * **Columns**: the columns of a lot as coloured tiles by status (packed, in test, passed, failed, shipped,
    returned); *New columns* from a first serial number and a count; *Ship* with an order reference and scanned
    serials, returns and re-shipping; a card per column with its full history; an **Attention** list of shipped
    columns whose release test was later failed or invalidated, closed only with a reason.
  * **Analyses**: the history of saved analyses, filtered by product, lot, serial number, date, result, analyst,
    instrument, test mix or order reference. Open an analysis in the app as it was saved, overlay chromatograms,
    compare results side by side, or follow a result (for example N of one peak) across a lot.
  * **Lots** (one level: the media lot, whose number goes on reports), **Products & methods** (product lines with optional serial and lot number patterns, products, test
    methods with approved versions that *Apply method* loads), **Registers** (instruments and test mixes).
  * **Trace**: forward and backward trace reports for complaints and recalls, as PDF (English, Russian or Turkish)
    or CSV, from a lot, a serial number, an order or return reference, a hardware lot, a packing station, a test-mix
    lot or an instrument.
  * **Settings**: where the database is, creating, opening, sharing (*Copy and use the copy...*), backups, restore,
    integrity checks and upgrades.
* **Import** of product lines, products, lots, columns, instruments and test mixes from CSV or Excel files, with a
  dry run, and of older `.lcqc` files into the analysis history. Serial numbers are unique across the company: the
  import and *New columns* refuse a serial number that another product already has, and name that product.
* **Saving an analysis.** When the file name or Sample ID of a chromatogram contains a registered serial number, LCQC
  links the analysis to that column, shows it in a column chip in the status bar and fills the report fields (part
  number, lot, dimensions). *Save to database* asks for the verdict (pass, fail or decide later) and saves in a few
  clicks; retests and re-processing are recorded as such. When the database cannot be reached, the analysis is
  kept on the PC (outbox) and saved later.
* **Nothing is deleted.** Records are voided, retired, closed or invalidated, and mistakes corrected, always with a
  reason. Every change records who, when, on which PC and why, in a history chained by SHA-256 fingerprints that the
  full integrity check verifies.
* **Backups and checks.** A daily snapshot (14 daily and 12 monthly copies kept), an optional second backup folder
  with a copy of the archive, a weekly reminder until a second backup is set, restore into a new file (the live file
  is never overwritten), and quick, full and deep integrity checks. Shared use is protected by short transactions,
  a lock probe, an identity check in every write and a warning when a database is found older than a PC last saw it.
* **R functions** for scripts and IT tasks: `lcqc_db_create()`, `lcqc_db_open()`, `lcqc_db_status()`, the registry
  (`lcqc_db_line_save()`, `lcqc_db_product_save()`, `lcqc_db_lot_save()`, `lcqc_db_columns_add()`,
  `lcqc_db_ship()`, ...), `lcqc_db_record()` and `lcqc_db_analyses()`, `lcqc_db_trace()` with
  `lcqc_trace_report()`, `lcqc_db_import()`, `lcqc_db_backup()`, `lcqc_db_restore()`, `lcqc_db_move()`,
  `lcqc_db_check()`, and `lcqc_analysis_file_read()` / `lcqc_analysis_file_write()` for `.lcqc` files.
* **Validation of shared use:** `inst/validation/db_network_share.md` (protocol and a 30-minute checklist for two lab
  PCs on the real share) and the stress script `inst/validation/db_stress.R`.
* New suggested packages: DBI, RSQLite, readxl, digest and stringi (all included in the Windows desktop version).
  jsonlite moves from Suggests to Imports.
