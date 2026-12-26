### Export for LIMS

**Export for LIMS...** writes the results of saved analyses in a fixed layout that a LIMS (laboratory information management system) or a spreadsheet can import. You find the button on the **Analyses** page, in the detail of a batch on the **Batches** page and in the header of a lot on the **Lots** page. Exporting only reads the database, so it also works when the database is open read-only.

#### Which analyses

* **The selected analyses**: the rows you selected in the table, exactly as listed (also invalidated rows, when the table shows them).
* **Every analysis of the current filter**: every row the table shows with its filters.
* **Every analysis of this batch** or **of this lot** (with its child lots). Here **Only analyses that count** (on by default) leaves out invalidated analyses, analyses replaced by a re-processing and analyses that were repeated by a retest.

#### Formats

* **CSV (one row per value)**: one row for each peak value, pair value, column value and specification result, with fixed columns (analysis number, serial number, part number, lot, method version, batch, replicate group, times, verdict, peak name, metric, value, unit, limits, pass). UTF-8, comma, `.` as the decimal point. For a spreadsheet program you can choose the semicolon or the tab as the separator and add a byte order mark (BOM).
* **JSON (one object per analysis)**: the same values, one object per analysis with its column, method, peaks, results, specification results, files and certificate.
* **ANDI chromatograms (.cdf files in a zip file)**: one ANDI netCDF file (ASTM E1947) per analysis with the chromatogram and LCQC's final peak table, named by the method's named peaks. *As acquired* writes the channel the analysis used, before baseline correction; *Processed* writes the baseline-corrected (and smoothed) signal. An analysis whose file cannot be read is listed and the others are written.

Analyses with plate numbers corrected for the instrument (Nc) or a gradient peak capacity also give, among their column values, what these were calculated with: `ec_vol` and `ec_var`, the instrument's **Extra-Column Volume (µL)** and **Extra-Column Variance (µL²)** (a batch's instrument values when it used them), and `tg`, the **Gradient Time (min)**. The flow rate is the column value `flow`.

The CSV and JSON layouts carry a version number (`lcqc-results`, version 1). New columns are only ever added at the end, so an import set up once keeps working. The layouts are described in the files `lcqc-results-1.schema.json` and `lcqc-results-1.csv.md` that come with LCQC (in R: `lcqc_export_schema()`).

#### Defaults and scripts

**Database > Settings > LIMS export** sets the default format, separator and byte order mark of this computer.

LCQC never exports by itself. To deliver results to a LIMS on a schedule, run `lcqc_db_export()` (and `lcqc_db_export_andi()` for chromatograms) in an R script, for example from the Windows Task Scheduler.

#### One chromatogram from the Reporting tab

On the **Reporting** tab, **Save chromatogram as ANDI (.cdf)** saves the chromatogram that is open now (as read, before baseline correction) with its final peak table, the sample name and ID, the operator, the injection time, the detector and the method. No database is needed.
