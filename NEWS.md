# lcqc (development version)

Work towards LCQC 1.4.0, not released: product test methods with named peaks and specifications, replicate %RSD,
batches and column certificates (`design/phase3_certificates_spec.md`), the peak editor of tab 4
(`design/peak_editor_spec.md`), and trends, LIMS exports and standard test mixes
(`design/phase6_trending_exports_testmixes_spec.md`). LCQC 1.3.0 is built from the tag `v1.3.0-rc2`, not from this version: this version
upgrades a database to schema 2.

## Trends and control charts (Phase 6)

* New page **Database > Trends**. Pick a part number and a result: a result of a named peak of the product's test
  method (for example the retention time of naphthalene, the tailing of toluene, or `k_ratio`, the k of one named peak
  divided by the k of another) or a column result. Each tested column is one point in test order, with its lots as
  bands, the centre line, the control limits and the specification limits. Points that break a run rule (Nelson rules
  1 to 8; rules 1 to 3 are on by default) or the specification are marked. Below the chart: the moving-range chart, a
  table per lot with the spread within and between lots, and the capability (Cp, Cpk with its 95 % range, Pp, Ppk and
  the number of columns out of specification). A chart can also show one point per lot.
* The limits are trial limits from the points shown until you press *Set limits...* (with a reason, from at least 8
  points; points can be left out). Saved charts and fixed limits are kept in the database for everyone and logged in
  the history; *Clear limits...* goes back to trial limits. A read-only database shows trial limits. *Charts from the
  specifications* makes one chart per release specification of the approved method version. A chart exports to CSV,
  and all charts of a product print to one PDF trend report in English, Russian or Turkish.
* Links: *Trends* in the product detail (Products & methods); *In product trend* in the lot header, with the lot
  highlighted; the Analyses page Trend dialog can follow a named peak of the method, offers `k_ratio` and opens the
  result as a control chart; the Lots page Results can show a named peak with one point per column.
* Package: `lcqc_db_trend()` follows a named peak of the method across its versions and can give one point per column
  (`per = "column"`); new `lcqc_spc()`, `lcqc_capability()`, `lcqc_trend_lots()`, `lcqc_db_control_chart()`,
  `lcqc_db_trend_charts()`, `lcqc_control_chart_plot()` and `lcqc_trend_report()`; new specification metric `k_ratio`.

## Exports for a LIMS (Phase 6)

* *Export for LIMS...* on the Analyses page (the selection or every row of the filter), the Lots page (the lot and its
  child lots) and the Batches page (the batch): the results as CSV (one row per value) or JSON (one object per
  analysis), both with a fixed, versioned layout (`lcqc-results` version 1; the layout documents come with the
  package), or the chromatograms as ANDI netCDF (.cdf) files in a zip file. It also works on a read-only database.
  Nothing is exported automatically; a script can call `lcqc_db_export()`.
* Database > Settings: a *LIMS export* card with this computer's default format, separator and byte order mark.
* Tab 9: *Save chromatogram as ANDI (.cdf)* saves the open chromatogram with its final peak table and peak names; no
  database is needed.
* Package: new `lcqc_db_export()`, `lcqc_export_schema()`, `lcqc_write_andi()` and `lcqc_db_export_andi()`.

## Standard test mixes (Phase 6)

* *New method from a test mix...* on the Products & methods page makes a test method from a built-in recipe: NIST
  SRM 870, the Engelhardt test, or one of the four runs of the Tanaka test. The peak names (English, Russian,
  Turkish), the void marker and the conditions are filled in; the peak windows come from the loaded chromatogram when
  you choose so, and the limits are yours. Tanaka and Engelhardt describe a column's surface: their analyses are saved
  with purpose *Other* and never decide a column's release.
* Method editor: *Add parameters as info specs* adds the test-mix parameters (for example Tanaka's hydrophobicity and
  selectivities) as information specifications with the limits you type, so the analyses of the approved version are
  evaluated.
* *Test-mix parameters* on the Analyses page shows the parameters of the selected analyses as a table (with CSV) and,
  for Tanaka, a radar plot of up to 8 columns. The column card shows a *Test-mix profile* with the Tanaka radar.
* Package: new `lcqc_testmix_presets()`, `lcqc_testmix_preset()`, `lcqc_testmix_peaks()`, `lcqc_testmix_lineage()`,
  `lcqc_testmix_params()`, `lcqc_testmix_radar()`, `lcqc_testmix_report()`, `lcqc_db_method_from_testmix()` and
  `lcqc_db_testmix_profile()`.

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
  candidate peaks. A small peak fused to the tail or front of a much larger one is ranked by its area above an
  exponential skim of the larger peak's flank (not next to a solvent front, nor below an own S/N of 6), so a smaller
  isolated impurity does not outrank it: in benchmark runs such a partner (5-40 % of its neighbour's height, Rs
  0.8-1.5) was kept in 79 instead of 71 of 100, with no run made worse.
* **Peak-to-valley ratio** `chrom_pv()`: p/v of pairs of peaks that are not baseline-separated, as the harmonized
  chapters define it, with a *Peak-to-valley ratio (p/v)* section in the column metrics tab.
* **Relative retention.** `chrom_retf(ref = )` adds the relative retention r (adjusted, from the retention factors)
  and the unadjusted relative retention rG to a reference peak, chosen in the column metrics tab.
* **New metrics on the PDF report:** S/N, plates per metre (N/m, from the USP plate number), the relative
  retention time (RRT), the retention factor k and the resolution Rs to the previous peak (the harmonized half-height
  resolution; `lcqc_render(rs = )`).
* A **formula specification** (`inst/validation/formula_specification.md`) defines every system-suitability metric,
  the pharmacopoeia text it implements and the test that checks it (`tests/testthat/test-pharmacopoeia.R`).

## Report

* **One results table**, the specification limits in a muted blue: side by side with the values (a "Value" and a
  "Limit" column under each metric with limits) when all columns fit the page at the report's font size, otherwise each
  limit under its value with a small "limit" tag under the peak name. The fit is judged with room for the usual widest
  results of the metrics ticked, so reports of the same metrics and limits keep one layout from lot to lot. A value
  outside its limit is printed in dark red and bold, judged as printed (rounded to the printed decimals, or the limit's
  when it has more). The separate specification table, the notes under the table and any pass/fail column are gone.
* At most **7 metrics** fit the table at a readable size: the app unticks an eighth with a message; `lcqc_render()`
  stops with an error of class `"lcqc_report_too_many_metrics"`. `mets = "all"` no longer includes EP (same as USP).
  Settings or analysis files that tick more are trimmed to seven with a message naming the unticked metrics.
* Limits are read in the number format of the report language: one comma is a decimal comma in Russian and Turkish
  ("<=1,250" is 1.25), a dot before three digits a thousands separator in Turkish ("10.000"), a comma before three digits
  one in English; for plate numbers "10,000" and "10.000" are ten thousand in every language. Concentrations likewise.
  Limits per peak are separated by semicolons or by commas between limits; "5000,6000" and "2-10,3-12" still give one
  limit per peak, and an empty slot (",>3000,>5000") leaves that peak without a limit. Rs can be ticked only when the
  half-height (USP/EP/JP) resolution was calculated.
* **Numbers in the format of the report language** (1,234.5 / 1 234,5 / 1.234,5) in the table, the limits, the
  column metrics, the plot axes, the TPA subtitles and the method block; limits written alike ("> 3,000", "0.80-1.50").
  Column metrics with 2 decimals (flow resistance as a whole number). Peak labels "1: Uracil".
* Header and footer in Arial like the body; optional **Detection** and **Instrument** lines in the method block; the
  chromatogram's y axis names the detector unit when the file gives it. Russian and Turkish wording revised (the
  Russian title now reads as a column test report; article number, pressure, column characteristics, units in
  Cyrillic; v/v translated; Turkish terms for fronting, tailing and residuals, also in the app's Peak Symmetry tab).
  TPA subtitles stay inside the page with the same layout in every plot, and a page that continues the TPA plots
  repeats the heading and the legend.
* **Peak labels** in every chromatogram (report, peak detection, integration, deconvolution) keep a fixed gap above
  their markers whatever the scale, and labels of close peaks are moved apart (with a thin leader line) instead of
  overlapping or being hidden.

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
