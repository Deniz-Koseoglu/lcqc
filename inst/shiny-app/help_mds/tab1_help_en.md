### File Data Import

This module facilitates the import of chromatography data files into LCQC. The initial **Data Source** drop-down list is
used to select between two import modes (**CSV File** is selected at startup):


**CSV File**
: A simple chromatogram text file containing two mandatory columns, including **retention time** and **signal**.

**Instrument File**
: A data file produced by the chromatograph software. Supported types are:

* **Shimadzu binary data files**: **.lcd** (HPLC, LabSolutions or LCsolution), **.gcd** (GC, LabSolutions), and **.qgd**
  (GC-MS, GCMSsolution). These are the original data files saved by the instrument; no export step is needed. The
  chromatogram type is detected automatically.
* **Shimadzu ASCII exports** (**.txt**) from LabSolutions or GCMSsolution.
* **ANDI/AIA files** (**.cdf**): a vendor-neutral format that most chromatography software (e.g. Waters Empower, Agilent
  OpenLab/ChemStation, Thermo Chromeleon) can export. Use this route for instruments from other manufacturers. Both
  chromatography (ANDI) and GC-MS (ANDI-MS) exports are read; from ANDI-MS files the Total Ion Current (TIC) is
  imported, and extracted-ion chromatograms can be requested as for .qgd files. Only the classic netCDF format used for
  ANDI exports is supported, not netCDF-4/HDF5.

Files of up to 1 GB can be uploaded. A file whose data are truncated or damaged (for example an interrupted copy) is
not loaded; a message says so, and the original file should be copied again. This includes a Shimadzu data file (.lcd,
.gcd, .qgd) that is empty or overwritten with zeros, or whose data are damaged inside (for example a PDA spectrum or a
GC data point that cannot be read, or data that end before the end of the run): such a file is never loaded shorter or
with gaps. Only a damaged channel of a 2D detector (UV-Vis, ...) in an .lcd file is handled differently: it is skipped,
or only its readable start is used, and a notice says so. A Shimadzu ASCII export (.txt) that was
cut short is refused in this way when it ends in the information sections at its top, in the middle of a line before
its chromatograms, inside the heading or the header lines of a chromatogram, or among the data points of a chromatogram
before its last number. An export that ends at the end of a line inside or between its tables, before its first
chromatogram, is either refused in the same way or reported as containing no chromatogram, like an export that holds
only tables. Some cuts cannot be told apart from a complete export and give no message at all. An export cut off
exactly at the end of one of its chromatograms (inside or right after its last number, or in the empty line after it)
is loaded without the chromatograms after the cut (wavelengths, channels or ions), and that last number may be
shortened. A cut in the parts that follow the chromatograms and are not read (PDA 3D data, mass spectra) changes
nothing. If a wavelength, channel or ion is missing, copy the original file again. Any other file chosen as
**Instrument File** (for example a plain text table) is not loaded either, and the message lists the supported file
types.

**Load Example Data:** next to the **Data Source** list, a second list offers example files shipped with LCQC
(simulated and real HPLC chromatograms as CSV files, or Shimadzu ASCII exports of GC-FID, GC-MS and HPLC runs for
**Instrument File**). Pick one and click **Load**: the data source is switched to match and the example is read like an
uploaded file (the status bar marks it as an example). Uploading a file afterwards replaces it. The
**Instrument File** list also has ANDI files (.cdf) of the SRM 870 and Tanaka test mixes: the example files of the
demo database (Database tab, *Open the demo database...*).
<br/><br/>
#### CSV File import

Once a .CSV file is selected using the **Browse** button, the time and signal columns may be selected using their
respective drop-down lists. For a newly loaded file, the first column whose name looks like a time (e.g. Time, R_Time,
Retention or RT) is chosen as time, or else the first column; the first other column of numbers whose name looks like a
signal (e.g. Signal, Intensity, Absorbance or mAU) is chosen as signal, or else the first other column of numbers whose
values change. Your choice is kept while the same file is read again (e.g. after changing a separator) or chosen
again. A column of text (e.g. sample names) cannot be the time or the signal: a message asks you to choose another one.

**Time unit:** LCQC works with retention times in **minutes** (the dead time, linear velocity and the other column
metrics assume minutes). The **Time Unit** list under the time column tells LCQC whether the times in the file are in
**Minutes** (default) or **Seconds**; times in seconds are divided by 60 when the file is read, so the chromatogram,
the RT cutoffs and all later tabs are in minutes. When the name of the time column of a newly loaded file gives its
unit (e.g. `Time (s)`, `RT_sec` or `Time [min]`), the Time Unit is set to it and a message says so. When the name
gives no unit, Seconds set this way for an earlier file goes back to Minutes; Seconds that you chose yourself is kept,
and a warning, shown until you close it, reminds you. A message also appears when times read as minutes go past 200, which usually means they are
in seconds. The same is done when you choose another time column of the same file; a Time Unit that you set yourself for
the file is then kept, and a warning says so when the column name gives the other unit. Always check the Time Unit when
the column name does not show it.

The lower and upper **Retention Time (RT)** cutoffs (in minutes) may also be specified. Finally, the **Advanced** tab
includes the **Column Separator** (Comma, Semicolon or Tab; default Comma), the **Decimal Separator** (Full stop or
Comma; default Full stop) and the **Header Row** option (on by default). The file may be ANSI text (in a Windows code
page: Western European, Turkish or Cyrillic text is recognised, other text is read in the code page of this computer),
UTF-8 or UTF-16 ("Unicode") text; when it is not UTF-8, a message names the encoding used (if letters of column names
look wrong, the file was saved on a computer with another language setting).
Marks of missing values such as `NA`, `n.a.` or `-` are read as missing values. The chromatogram is the largest block of
lines of numbers in the file: a file with a few lines (sample name, detector, ...) above its column names is read from
the line with the column names on, and a file with more lines of numbers after the chromatogram (e.g. a small peak
table) is read without them; a message says which lines were read. If the file cannot be read as a table with at least
two columns of numbers, a message names the settings to check, or the separators the file seems to use. If the
separators chosen do not fit the file but still give a table (of wrong numbers), or **Header Row** is on for a file
whose first line holds numbers, a warning says so. An instrument file (a Shimadzu file or export, or an ANDI/AIA file)
chosen here is not read; the message asks you to choose the **Instrument File** data source instead.
<br/><br/>
#### Instrument File import

This importer reads data files from [LabSolutions](https://www.shimadzu.com/an/products/software-informatics/labsolutions-series/index.html),
LCsolution and GCMSsolution software by Shimadzu Corporation (binary or ASCII), as well as ANDI/AIA (.cdf) exports from any
vendor. All options from the **CSV File** importer remain, including the **Time Column** and **Intensity Column**
selectors, **Retention Time** cutoff limits, as well as **decimal and column separators** (ASCII files only; both are
set to **Auto-detect** by default).

* For **HPLC files with photodiode-array (PDA) data**, chromatograms are extracted from the 3D data for the PDA
  channels LabSolutions lists for the run (Ch1, Ch2, ... as in its ASCII export and reports, in that order), together
  with a **Max Plot** (the highest absorbance at each time point). Two channels at the same wavelength are told apart
  by their channel number, e.g. `250 (PDA-Ch1)` and `250 (PDA-Ch2)`. As in LabSolutions, the 3D data are zeroed
  against the first spectrum, and each chromatogram is the mean absorbance over its wavelength ± the bandwidth (for
  example, 254 nm with a 4 nm bandwidth is the mean over 250-258 nm), calculated as LabSolutions does for the PDA method
  saved with the data: the mean of the interpolated spectrum for current methods (LC-2050/2060 and SPD-M40 data), and
  the plain mean of the diodes in the band for older LabSolutions methods (e.g. SPD-M10Avp, SPD-M30A data). Other
  wavelengths can be requested in the **Advanced** tab. PDA intensities are in µAU. A listed channel without a
  wavelength (0 nm) is skipped with a notice. If no channel has a wavelength, or the file has no wavelength (channel)
  table, a 254 nm chromatogram is extracted and a notice is shown. From older LCsolution .lcd files, only the PDA data
  and the sample information are read (no peak tables); for these files a chromatogram is extracted at every wavelength
  set up in the file (a channel without a wavelength is skipped without a notice), together with the Max Plot.
  LCsolution .lcd files store no PDA method, so the interpolated mean is used for them, whatever the detector (this has
  not been checked against LCsolution).
* For **other HPLC detectors** (UV-Vis, refractive index, ...) and **GC detectors** (FID, ...), intensities are in the
  detector's base unit (µV, or nRIU for refractive-index detectors), as in LabSolutions peak tables and ASCII exports.
  The unit is listed as **Intensity Units** in the metadata.
* For **GC-MS files** (.qgd, and ANDI-MS .cdf exports), the Total Ion Current (TIC) is read; extracted-ion
  chromatograms can be requested in the **Advanced** tab. For .qgd files, as in GCMSsolution, the detector base level is
  subtracted, so the TIC matches the one shown and exported by GCMSsolution (exactly in most files; in some files small
  differences remain, of up to about 1.3% of the baseline level); values slightly below zero can occur and are kept. An
  ion that does not occur in the file gives a notice and an all-zero chromatogram.
* Peak tables integrated in LabSolutions are read from .lcd and .gcd files. HPLC peak tables are named after their
  detector channel, e.g. *Peak Table(Detector A Channel 1)* or *Peak Table(PDA-Ch1): 254 nm*, and GC peak tables after
  the channel of their data, e.g. *Peak Table(Ch1)*. Peak tables that contain no peaks are left out. Peak **names** are
  not stored in the binary peak table. Tables that LabSolutions integrated on a derivative chromatogram (i-PDeA) or on
  a spectrally processed chromatogram (i-DReC, i-PDeA II) are labelled accordingly (e.g. *..., 1st derivative x2*,
  *... (i-PDeA II deconvolution)* or *... (processed: i-DReC/i-PDeA II)*), and a notice explains that the extracted
  chromatograms are plain absorbance, so the heights and areas in these tables may not match them. GC-MS peak tables
  and library search results are only available from ASCII (.txt) exports.
* From **Shimadzu ASCII exports**, every data point of each chromatogram is read, starting at the first time point of
  the export. In LabSolutions exports of a 2D detector channel (e.g. UV-Vis), the first point (at 0 min) repeats the
  first recorded value, so such a chromatogram has one point more than the same channel read from the binary file.
* When retention-time limits cut the chromatogram, the **Area_Percent** column of the peak table is recalculated over
  the peaks that are kept.
* **Metadata** (sample and file information): for Shimadzu files they follow the fields of the vendor's ASCII export.
  For Shimadzu binary files, dates and times are shown with the UTC offset used, e.g. `03.02.2001 04:05:06 (UTC+01:00)`;
  ASCII exports show them as written in the export, and ANDI/AIA files as stored in the file (e.g.
  `20010203040506+0100`). For binary and ANDI/AIA files, **Data File Name** is the name of the uploaded file.

**Retention time limits.** When a file is loaded, empty **RT Lower** / **RT Upper** boxes are filled with its full time
range. An empty box means no limit on that side. Limits that you type (or load from saved settings) stay in force for
the next files you load, and a notice is shown when they cut a file; clear them to see the whole chromatogram. If no
data point lies between the two limits (for example when the lower limit is above the upper one, or both are outside
the file's time range), a notice says so, and the later tabs stay locked until you change or clear the limits. When a
file cannot be loaded, the limits that were filled in automatically are cleared.

**A new chromatogram starts a new analysis.** Loading another file, or changing the data source, the chromatogram, the
RT limits or the time and signal columns, clears the results of all later steps (from baseline correction to the
performance metrics), because they belong to the previous chromatogram; the settings of the steps are kept. Tabs 3-9
are locked again until the steps are run for the new chromatogram: **Calculate Baseline** (or **Skip**) in tab 2,
**Apply Smoothing** (or **Skip**) in tab 3, **Apply Peak Detection** in tab 4, and then the steps that the later tabs
need. Column-specific metrics and the viscosity calculated in tab 8 do not depend on the chromatogram and are kept.

The options are arranged in two tabs:

#### Basic tab
1. **Chromatogram Mode:** Selection of chromatograph type from which data originated (GC-FID, GC-MS, or HPLC). It is
set automatically for Shimadzu files; for ANDI/AIA files, choose it yourself.
2. **Choose Chromatogram:** Selects the chromatogram to display and process (e.g. a detector channel, a PDA wavelength,
the Max Plot, the TIC or an extracted ion). A newly loaded file opens on its first chromatogram; your choice is kept
while the same file is read again (e.g. after changing the RT limits, the wavelengths or the read options).
3. **Choose Peak Table:** Allows the user to select which peak table to display (among those detected). The peak table
follows the chromatogram: a newly loaded file, or another chromatogram chosen in **Choose Chromatogram**, opens on that
chromatogram's peak table, and the peaks of the chosen table are marked on the plot. A chromatogram without a peak
table of its own (the Max Plot, a wavelength that you typed, an m/z trace of a GC-MS file, or a channel whose table was
not exported) opens on **No peak table** and shows no peak markers; pick a table in the list to show its peaks.
**No peak table** can also be picked for any other chromatogram, to switch its markers off. What you pick yourself for
a chromatogram (a table or **No peak table**) is kept for it while the same file is in use. If **Extract Peak Table**
is off, or the file has no peak table, the list says so.

#### Advanced tab: Separators
The **Column Separator** (Auto-detect, Comma, Semicolon or Tab) and **Decimal Separator** (Auto-detect, Full stop or
Comma) of Shimadzu ASCII exports. **Auto-detect** (the default) works for the standard export layouts; pick a specific
separator only to override it. A separator that does not fit the export gives a message naming the setting to change.
They are not used for binary and ANDI/AIA files.

#### Advanced tab: Additional Options
4. **Show Peak Markers and Names** (on by default): Shows or hides the markers and names of the peaks of the chosen peak
table on the chromatogram plot.
5. **Extract Similarity Table (GC-MS only):** Choose whether to retrieve the table containing **similarity scores** for
MS-detected peaks (Shimadzu ASCII exports only).
6. **Extract Peak Table**: Choose whether to retrieve the qualitative peak table.
7. **Retrieve Peak Names**: Should peak names be extracted separately?
8. **Retrieve CAS Numbers (GC-MS only)**: Should CAS numbers be retrieved separately (Shimadzu ASCII exports only)?
9. **Retrieve Metadata**: Should analysis metadata be retrieved?
10. **Fix Column Names**: Should column names be made syntactically correct?
11. **Filter Columns**: Removes all but the most relevant columns from the **peak table** (Shimadzu ASCII exports only).

All of these options are on by default.

#### Advanced tab: Binary File Options
12. **PDA Wavelengths (nm)**: Comma-separated wavelengths (e.g. `254, 280`; `254 nm, 280 nm` is also accepted) at which
chromatograms are extracted from Shimadzu PDA data, as the mean absorbance over ±4 nm (a 4 nm bandwidth in LabSolutions
terms). Leave empty to use the channels LabSolutions lists for the run (for older LCsolution files: every wavelength
set up in the file), with the bandwidths set there. A wavelength
outside the recorded range is skipped with a notice. A **Max Plot** is always added.
13. **GC-MS Ions (m/z)**: Comma-separated m/z values (e.g. `93, 136`) for which extracted-ion chromatograms (the sum of
the ions within ±0.5 m/z of each value) are built from Shimadzu GC-MS (.qgd) data and ANDI-MS (.cdf) files, in addition
to the TIC. Leave empty to read the TIC only.

Entries in these two fields that are not numbers (e.g. `250-260`) are ignored, with a notice. The wavelengths apply
only to .lcd files with PDA data, and the m/z values only to .qgd and ANDI-MS files; for other files (including ASCII
exports) they are not used, and a notice says so. A change is applied when you press Enter or click outside the field.

#### Output tabs
For a CSV file, the main panel shows the **Chromatogram** plot. For an instrument file, it also has the tabs
**Chromatogram Data** (the data points of the chosen chromatogram), **Peak Table**, **Similarity Table**, **Peak Names**
and **Metadata**; the last four are disabled while the matching **Extract** / **Retrieve** option is off. The
chromatogram data, peak table and metadata can be copied or saved as CSV, Excel or PDF with the buttons above them.
