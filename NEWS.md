# lcqc 1.5.2

* **Export for LIMS (CSV and JSON)**: an analysis with plate numbers corrected for the instrument (Nc) or a gradient
  peak capacity now also gives what they were calculated with, among its column values: `ec_vol` and `ec_var` (the
  instrument's extra-column volume in uL and variance in uL2: a batch's instrument values when it used them, else those
  of the analysis' settings) and `tg` (the gradient time in min). This also holds for analyses saved with 1.5.0 and
  1.5.1. The values are read from the analysis' archived file, which is opened only for such analyses. The layout stays
  `lcqc-results` version 1 (no new CSV columns; new metric codes, as the layout allows); `lcqc-results-1.csv.md`, the
  JSON schema and the help page describe them.

# lcqc 1.5.1

Fixes found by driving the app in a browser. No change to the database (schema 3, as 1.5.0).

* **The database in the app when lcqc is installed as an R package** (`remotes::install_github()`, then
  `lcqc::run_app()`) on a PC where pkgload is installed (it comes with devtools): the database always showed as
  *offline*, because the app's background process loaded the installed package as if it were a source folder and
  found no functions in it. The desktop app was not affected (it has no pkgload).
* **An instrument saved with an empty match text** (Registers, *New instrument* or *Edit*, and the CSV import) was
  stored with the match text "NA". Instrument detection compares the match text with the names in a file, so that
  instrument was then detected for every file or instrument name containing "na" (for example *Tanaka* or
  *Analysis*). An empty match text is now stored empty; a stored "NA" is ignored by detection and shown empty on the
  Registers page, so saving the instrument again removes it.
* The Quarto engine of `lcqc_render()` headed the corrected plate numbers with their codes ("N (NC_USP)"); they are
  now headed *N*c (USP), as in the default engine.

# lcqc 1.5.0

Column efficiency beyond the pharmacopoeia plate number: plate numbers corrected for the instrument's own band
broadening, plate numbers from statistical moments and the gradient peak capacity, in tab 8, the tab 9 report, the
database (specifications, trends, exports, certificates) and batches. A database made with 1.4.0 is upgraded to
schema 3 (one additive step: the instrument's extra-column values).

## Upgrading from 1.4.0

* **Make a backup first**, as for every schema upgrade: *Back up now* (Database > Settings), then *Upgrade the
  database*. LCQC also writes its own copy to `lcqc-backups\before-schema-3-<time>.sqlite`. The upgrade only adds four
  optional fields to the instruments; nothing else changes. LCQC 1.4.0 opens an upgraded database read-only.
* Method versions and analyses saved with 1.4.0 keep matching: the new settings count only when they are used.

## Column efficiency

* **Plate numbers corrected for the instrument.** The injector, tubing and detector cell broaden every peak; for
  short, narrow-bore columns with small particles the measured plate number can be 20-50 % below the column's own.
  Tab 8 (Theoretical Plates) takes the instrument's **extra-column volume** (uL) and **extra-column variance** (uL^2)
  and adds the corrected plate numbers **Nc** for every method chosen: the instrument's variance is subtracted from
  each peak's (variances add) and its delay from the retention time. *Measure from this chromatogram* fills both values
  from a run made with a zero-dead-volume union in place of the column. They belong to the instrument: saved with an
  analysis, never stored in a method version and kept when a method is applied. A peak that the instrument makes up
  90 % or more of gets NA. Specifications, trends, exports and certificates can use
  the corrected values (*Plates N, instrument-corrected*).
* **Plate numbers from statistical moments (MOM).** N = M1^2/M2 from the centroid and variance of the peak, with no
  assumption about its shape: a tailing peak gets its true, lower plate number. Chosen by name (not part of *All*,
  and in tab 8 it can be chosen together with *All*); also available for specifications, trends and the certificate's
  plate metric.
* **Gradient peak capacity.** With a *Gradient Time* in tab 8, the peak capacity 1 + tg/w (w the mean 4-sigma width of
  the reported peaks, from their width at half height) is calculated and saved with the analysis (*Peak capacity
  (gradient)*). A blank gradient time (an isocratic test) changes nothing, and method versions saved before keep
  matching.
* Package: `chrom_tplate()` gains `method = "MOM"`, `ec_vol`, `ec_var`, `flow` and `tg`; new
  `lcqc_system_dispersion()`; metric codes `N_MOM`, `Nm_MOM`, `h_MOM`, `Nc_<method>` and `pcap`.

## Report (tab 9)

* Three optional plate numbers can be ticked (off by default): **MOM**, **Nc (USP)** and **Nc (MOM)**, each with its
  specification, filled from an applied method like the others. A ticked one that was not calculated in tab 8 is named
  under the boxes and left out of the report with a message.
* **Add Gradient Peak Capacity** prints the peak capacity, as a whole number, with the column-specific metrics.
* Package: `lcqc_render()` takes the metrics `"MOM"`, `"NC_USP"`, `"NC_TAN"`, `"NC_EP"`, `"NC_AH"`, `"NC_S5"`,
  `"NC_EMG"` and `"NC_MOM"` (chosen by name, not part of `"all"`) and the column metric `"Peak Capacity"` (needs no
  `ext`); both report engines print them.

## Instruments in the database (schema 3)

* An instrument can carry its **extra-column volume and variance**, the flow rate they were measured at and the date
  (Registers, *Edit*). Tab 8 saves measured values to an instrument (**Save to an instrument...**, the instrument of the
  loaded file preselected, the values it replaces shown) and takes them from one (**From an instrument...**). Every
  change is kept in the instrument's history.
* A **batch** run on an instrument with these values uses them for the corrected plate numbers; otherwise the values
  of tab 8.
* Package: `lcqc_db_register_save()` takes `ec_volume_ul`, `ec_variance_ul2`, `ec_flow_ml_min` and `ec_measured_on`
  for instruments; new `lcqc_db_instrument_dispersion()`; `LCQC_DB_SCHEMA` is 3 (migration `0003_instrument_dispersion`,
  additive, `min_reader` 1).

## Help

* Every help page was checked against the app in English, Russian and Turkish (labels, defaults, ranges, formulas and
  the viscosity tables): the new values are described in the Theoretical Plates, Additional Performance Metrics,
  Reporting, Registers and Batch pages, and the word for a batch in the Russian and Turkish Theoretical Plates help now
  matches the app.

# lcqc 1.4.0

The first release since LCQC 1.1.1: it also carries the changes of 1.3.0 (below), which was not released on its own.
New: product test methods with named peaks and specifications, replicate %RSD, batches and column certificates
(`design/phase3_certificates_spec.md`), the peak editor of tab 4 (`design/peak_editor_spec.md`), and trends, LIMS
exports and standard test mixes (`design/phase6_trending_exports_testmixes_spec.md`). A database made with 1.3.0 is
upgraded to schema 2.

## Upgrading from 1.3.0

* **Make a backup first.** LCQC 1.4.0 adds tables to the database (schema 2). A 1.3.0 database opens read-only until
  someone with write access chooses *Upgrade the database* (Database > Settings). Before upgrading, press *Back up now*
  and keep that copy; LCQC also writes its own copy to `lcqc-backups\before-schema-<version>-<time>.sqlite` and then
  upgrades in one step: if anything goes wrong, the database is left as it was.
* **Update every PC together.** After the upgrade, PCs with LCQC 1.3.0 open the database read-only: they can look
  things up but cannot save. A 1.3.0 PC that had the database open during the upgrade is refused at its next save
  ("upgraded by a newer LCQC; nothing was saved"). There is no way back to schema 1 except restoring the backup, which
  loses everything saved after it.
* Analysis files made by a batch (below) are a newer file format that only LCQC 1.4.0 opens.

## Test methods, batches and column certificates (Phase 3)

* **Verdicts become automatic when specifications exist.** A product's test method version now knows the test mix
  by name (which peak is the void marker, which is toluene, naphthalene and so on, each found in a retention-time
  window) and holds the specifications (for example N of naphthalene at least 12 000, tailing factor 0.90-1.30, back
  pressure at most 180 bar, Rs at least 2.0, and %RSD limits for replicate injections). When a test is saved against
  an approved version with specifications, LCQC judges it itself: the Save dialog lists every specification with its
  value and PASS or FAIL, and the verdict is preselected. A result LCQC cannot decide (a missing peak, a missing back
  pressure) is *Incomplete*. Tests saved without specifications work as before.
* **A failed column is released by changing the specification, never by printing a false result.** In the Save
  dialog (or later, on the Analyses page) a limit can be changed for this column only, as a *one-off specification*,
  or saved as a new specification in a new method version. A column released with a one-off specification is marked
  inside LCQC only (1x in the lists and on the column card; nobody is notified), and its certificate prints the limits
  that were actually applied. A verdict set by hand can only turn a pass into a fail.
* **Batches.** *New batch...* on the new Batches page (or *Test columns of this lot...* on a lot) processes a whole
  folder of test files in the background with the approved method version. Each file is matched to its column from
  the Sample ID, the Sample Name, the file name or a pasted list; when these disagree, LCQC stops and asks. Several
  files of one serial count as replicate injections. You review one row per column with every specification and
  every doubtful point flagged, then save all columns in one click, with the certificate requests if you wish. A
  stopped batch resumes where it stopped.
* **Run all steps.** After *Apply method* in the main window, one button runs tabs 2-8 for the loaded file. *Apply
  method* also fills the specification fields of tab 9 from the method version, one limit per reported peak once the
  peaks are identified; with a version that names its peaks these texts do not count when a run is compared with the
  version, so a text changed by hand there (it is kept, and the method chip says so) is no deviation.
* **Certificates need approval by a registered signatory.** A certificate is first *requested* (one column, many
  columns, or a whole batch), then *approved* on the new Approvals page by a person registered as a signatory with
  their Windows login (Database > Settings > Certificates). Only then is the numbered column test certificate (PDF)
  made: company block, column and test conditions, chromatogram, named peak table, specification table with PASS or
  FAIL, overall result, analyst and approver, decision rule, a verification code and a QR code. English, Russian,
  Turkish or two languages side by side; another language can be added later under the same number. A second person
  is not required (self-approval is recorded); *Always a second person* is a setting, off by default.
* **Every column ships with a certificate.** Shipping is refused for a column without an issued certificate, and for
  one whose certificate must be reviewed because something behind it changed (an analysis invalidated, a retest, an
  amended value): the column is then marked "certificate to review", and the certificate is reissued (same number,
  next revision; the old one stays, marked superseded) or voided with a reason. A certificate is never deleted.
* **Certificate numbering.** Column certificates are numbered `CC-2027-00001`, `CC-2027-00002`, ... by default (the
  format can be changed on the Certificates card): the counter restarts each calendar year in the company's time
  zone. A number is reserved when the certificate is requested; a rejected or withdrawn request leaves its number
  *lapsed* with the reason, so every number is on a certificate, on a pending request or lapsed, and the list has no
  unexplained gaps.
* **Templates.** LCQC ships placeholder templates only (placeholder logo, company block, form number and
  statements). Each manufacturer lays out its own in the template editor (blocks added, removed and dragged into order,
  with a live preview), approves it, and can export and import it. Certificates can be exported with file names for a
  website, and *Verify a certificate PDF* (Trace) tells a genuine certificate from a changed or unknown one.
* Also new: replicate groups with %RSD on the Analyses page, *Evaluate against method version...*, flags that must be
  acknowledged before a certificate can be requested, instrument qualification dates, and the column card's
  Certificates section. Lot certificates come with LCQC 1.4.1.
* Package: new `lcqc_process()` (all processing steps of one file without the app), `lcqc_identify_peaks()`,
  `lcqc_spec_parse()`, `lcqc_spec_eval()`, `lcqc_rsd_limit()`, `lcqc_replicate_stats()`, `lcqc_labels()`, the batch
  functions (`lcqc_batch_plan()`, `lcqc_batch_run()`, `lcqc_db_batch_save()`, ...), the certificate functions
  (`lcqc_db_certificate_request()`, `lcqc_db_certificate_approve()`, `lcqc_db_certificate_verify()`, ...) and the
  template functions (`lcqc_template_read()`, `lcqc_db_template_save()`, ...).

## Peak editor (tab 4)

* *Edit peaks* on the peak detection tab opens the chromatogram with its peaks and the baselines as tab 5 will
  integrate them. Drag a peak's start or end, move the drop line between fused peaks, separate or join groups, merge,
  delete, split or add a peak, with undo, redo and reset; *Apply* (with a short reason) passes the edited peaks on to
  tabs 5-9. LCQC refuses an edit that would break the analysis and says why.
* Hand edits are saved in the complete analysis (.lcqc), never in a method file. A saved analysis with edited peaks
  is marked with a pencil and a flag that shows the verdict without the edits; hand edits never appear on the PDF
  report or the certificate.
* Package: new `lcqc_peak_edit()`, `lcqc_peak_edits()`, `lcqc_peak_edit_bounds()`, `lcqc_peak_edit_summary()` and
  related functions.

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
  the history; *Clear limits...* goes back to trial limits. A database opened read-only shows the saved (fixed)
  limits, and trial limits only for a chart without them. *Charts from the specifications* makes one chart per
  specification of the approved method version (information specifications included). A chart exports to CSV, and
  all charts of a product print to one PDF trend report in English, Russian or Turkish.
* **Limits from measured data.** *Propose specification limits...* on a chart of the columns whose result matches a
  specification of the approved method version (for example a test-mix parameter without limits) proposes limits
  from the data: the natural process limits (centre +/- 3 sigma within columns, from at least 8 points, marked
  provisional below 20) or the observed range, rounded to the specification's decimals. Edit them, choose release or
  information and give a reason: *Create draft version* makes a draft of the method with these limits (or writes into
  the open draft), which is approved in Products & methods as usual.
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
  you choose so. Tanaka and Engelhardt describe a column's surface: their analyses are saved with purpose *Other* and
  never decide a column's release.
* **The mix's parameters come with the method** (retention factor, selectivities, plates, asymmetry, resolution), as
  information specifications without limits: the limits of a column test can only be determined experimentally. An
  approved version made this way evaluates every analysis (the values are in Trends, the test-mix profile and the key
  metrics) but gives no automatic verdict (flag *No release specification*): no column passes and no certificate is
  issued until release limits are set, for example with *Propose specification limits...* on the Trends page. In the
  method editor, *Add the preset's parameters* adds back a parameter that was removed; its limits are optional.
  Information specifications may now be saved without limits.
* *Test-mix parameters* on the Analyses page shows the parameters of the selected analyses as a table (with CSV) and,
  for Tanaka, a radar plot of up to 8 columns. The column card shows a *Test-mix profile* with the Tanaka radar.
* Package: new `lcqc_testmix_presets()`, `lcqc_testmix_preset()`, `lcqc_testmix_peaks()`, `lcqc_testmix_lineage()`,
  `lcqc_testmix_params()`, `lcqc_testmix_radar()`, `lcqc_testmix_report()`, `lcqc_db_method_from_testmix()`,
  `lcqc_testmix_specs()`, `lcqc_db_testmix_profile()`, `lcqc_spc_propose_limits()` and
  `lcqc_db_method_spec_limits()`.

## Example data and the demo database

* **Try LCQC without touching your data.** *Open the demo database...* on the Database tab (when no database is open)
  builds a demo database in a folder of its own (*Documents\LCQC demo* unless you choose another new or empty folder;
  about a minute) and opens it: product DEMO-C18-150 with its NIST SRM 870 release method (version 2 with limits set
  as if from measured data) and the four Tanaka methods, a certificate template with you as signatory, three lots tested from July to
  November 2026 with certificates (two still waiting on the Approvals page), a lot that drifts on the saved control
  chart, Tanaka profiles of three columns, and a new lot DEMO-A of 10 columns waiting to be tested. Everything is
  synthetic. Its help page walks through testing the new lot, approving certificates, trends, exports and test-mix
  profiles. *Build again* replaces only the demo's own files; a folder holding anything else is never used.
* **Example files.** Synthetic ANDI (.cdf) chromatograms that belong to the demo database: SRM 870 on the 10 columns
  of lot DEMO-A (one of them fails on the tailing of amitriptyline), 5 replicate injections of one column, and the four
  Tanaka runs of 3 columns. *Use the example files* in the first step of the batch wizard takes the DEMO-A files or
  the replicate injections (a replicate group of lot DEMO-3); tab 1's *Load Example Data* offers SRM 870 and Tanaka
  files too.
* Russian: the paging buttons *Previous* and *Last* of the tables had each other's names; fixed. *Back* and *Next* of
  the guided tours and of the batch wizard now read as a step back and forward (Russian and Turkish), not as pages.
* Batch wizard: a lot or product chosen in the first step was looked up by its number instead of its id, so the plan
  was refused ("not found"); fixed.
* Package: new `lcqc_examples()`, `lcqc_example_path()` and `lcqc_db_demo()`; the files are in `inst/examples`, made
  by `data-raw/examples.R`.

# lcqc 1.3.0

Not released on its own; these changes ship in LCQC 1.4.0. Changes since LCQC 1.1.1. The app and the Windows
desktop version change together with the package.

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
