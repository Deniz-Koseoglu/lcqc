### Reporting

This module is used to export concise .PDF performance reports for HPLC columns to serve as a **quality assurance report**. With a database, the numbered column certificate is a separate document (see *Preview certificate* below).
The report is drawn directly by LCQC's built-in PDF engine, so no other software (such as Quarto or LaTeX) is needed. It is written
in the language currently selected in the app and saved as **LC_Col_Report_&lt;date and time&gt;.pdf**.
The provided options are mostly self-explanatory and are listed below.

#### Report Options
This module allows the user to select which peak data to include in the report, with options to assign names and concentrations.

**Chart Selection**
: Select the source of the chromatogram to display in the report. When **Peak Integration** or **Peak Deconvolution** is selected,
data is taken from modules **5. Integration** or **6. Deconvolution**, respectively (**Peak Deconvolution** is offered once the
deconvolution has been run).

**Enter Peak Indices**
: Shows the **indices** of the peaks to be included in the report. The peaks are chosen in the interactive peak selector
pop-up window under **Visual Select**; the box itself cannot be typed into. Peaks excluded with Manual Peak Filtering are left out.

**Enter Peak Names**
: Facilitates entry of peak names (**optional**), separated by **semicolons** (;), in the order of the selected peaks. Commas may be used instead when no name contains a comma (a name such as *1,2-Dichlorobenzene* needs semicolons). Also available in **Visual Select**, which rewrites the names and concentrations for the peaks chosen there.
If their number differs from the number of selected peaks, the names are ignored (with a warning) and the peaks are labelled "Peak 1", "Peak 2" etc.
A peak whose name is left empty (e.g. *Uracil;;Anisole*) is labelled "Peak" and its number.

**Enter Peak Concentrations**
: Facilitates entry of comma-separated peak concentrations (**optional**), in the order of the selected peaks. Also available in
**Visual Select**. If their number differs from the number of selected peaks, they are ignored (with a warning). A peak whose
concentration is left empty (e.g. *250,,500*) is listed in the test mix without a concentration.

**Concentration units**
: Used to specify a text string to use as the concentration unit (e.g. **ppm**).
<br></br>
#### Theoretical Plates
The user may select which theoretical plate metrics to include in the report in this section, and enter a **Specification** for each
(e.g. **>5000**; the field is enabled when the metric is ticked): one value for all peaks, or one value per selected peak separated
by semicolons, or by commas between limits (e.g. **>5000, >8000**; an empty slot, as in **, >5000, >8000**, leaves that peak without
a limit). A comma between digits belongs to the number, read in the number format of the language of the app: in English
**>10,000** is ten thousand and **0,8-1,2** has decimal commas; in Russian and Turkish one comma is always a decimal comma
(**<=1,250** is 1.25), and in Turkish a dot followed by three digits is a thousands separator (**>10.000**). For the plate
numbers and plates per metre (whole numbers) **>10,000** and **>10.000** are ten thousand in every language. Limits per peak
without signs, such as **5000,6000** or **2-10,3-12**, are still read as one limit per peak. With decimal commas and one limit per
peak, the safest separator is a semicolon (**<=1,5; <=1,8**).
Metrics from 5 different methods are available:
**USP** (the half-height plate number of the harmonized USP/EP/JP), **Tangent** (the tangent-width plate number of the USP before 2022),
**Area-Height (AH)**, **5-Sigma (S5)**, and/or **Exponentially-Modified Gaussian (EMG)**.
Only **USP** is ticked by default: one plate number is usually enough for a column report. All five are calculated by default in
module **8. Performance Metrics**, from which the data are taken, so another one can be added here without going back to that module.
Three more plate numbers can be ticked (off by default): **MOM**, the plate number from statistical moments, which makes no assumption about the peak shape, and **Nc (USP)** and **Nc (MOM)**, the USP and moment plate numbers corrected for the instrument's own band broadening (the plate number of the column alone). They are calculated in module **8. Performance Metrics** only when asked for there: MOM with the method **Statistical Moments (MOM)**, Nc with the instrument's **Extra-Column Variance** and the flow rate. A ticked one that was not calculated is named under the boxes, and the report is made without it, with a message. Their specifications are filled from an applied method like the others.
At most **7 metrics** (of all sections together) can be ticked: that is as many columns as the results table of the report holds
at a readable size next to the peak names. The count is shown above the metrics; a box ticked beyond seven is unticked again with
a message. The report shows the observed values and their specification in one table, the limits in a muted blue: when all columns
fit the page at the report font size, each metric with limits has a **Value** and a **Limit** column; otherwise each limit is printed
under its value in a smaller font, marked *limit* under the peak name. The fit is judged with room for the usual widest results
of the ticked metrics, so reports with the same metrics and specifications keep one layout from lot to lot. A value outside its specification is printed in **dark red** (bold). The
value is judged as it is printed: it is rounded to the decimals it is printed with (or to those of its limit when the limit
has more, and then printed with them) before it is compared with the limit (e.g. 1.204, printed 1.20, meets **<=1.20**, and 1.60
is below **<2**). Limits are written with a space after their sign (**> 5,000**, **<= 1.20**; **>=** and **<=** are printed as the
signs), ranges with a dash (**0.80-1.50**). The report has no pass/fail column, overall verdict or notes under the table. A ticked
metric without results for the selected peaks is left out; if none of the ticked metrics has results, a message says so and no
report is made.
<br></br>
#### Asymmetry Metrics
Similarly to the previous section, asymmetry metrics to be included are chosen here, together with their specifications
(e.g. **0.8-1.8**): the **Asymmetry Factor As (10%)**, $b/a$ at 10% of peak height, often quoted on column test certificates,
and/or the **Symmetry (Tailing) Factor Tf (5%)** of USP <621> and Ph. Eur. 2.2.46, $(a+b)/2a$ at 5% of peak height (default
pharmacopoeia limits 0.8-1.8). **Include TPA Plots** adds the
**Total Peak Analysis (TPA)** plots of the selected peaks after the results, two per row, on as many pages as they need. If no TPA plots
are available for the selected peaks (TPA has not been run in module **7. Peak Symmetry**, or the peaks could not be modelled),
a warning is shown and the report is made without them. Data are taken from module **7. Peak Symmetry**.
The report grows with the number of peaks: the results table continues on the following pages with its header repeated, and a long
test mix is printed as wrapped text.
<br></br>
#### Other Metrics
Five more per-peak metrics can be added to the results table, each with its own **Specification**:

- **S/N**: the signal-to-noise ratio of USP <621> and Ph. Eur. 2.2.46, $S/N = 2H/h$, with $H$ the peak height and $h$ the
  peak-to-peak noise, as shown in the peak table of module **4. Peak Detection**. When a **Blank Injection** was given there, $h$ is
  measured on the blank over the noise window (5 × $W_{0.5h}$ by default), as the pharmacopoeias define it; otherwise it is measured
  on the sample, outside the peaks.
- **N/m**: plates per metre, $N/L = 1000/HETP$ ($L$ in mm), from the **USP** (half-height) plate number and the **Column Length** of
  the Theoretical Plates in module **8. Performance Metrics**. Without them, N/m is left out of the report.
- **RRT**: the unadjusted relative retention of USP <621> and Ph. Eur. 2.2.46, $r_G = t_{Ri}/t_{Rst}$, the retention time of each
  peak divided by that of the reference peak. Choose the **Reference Peak (Relative Retention)** in module **8. Performance Metrics**
  (Retention Factor) and click **Calculate** there; the reference peak has an RRT of 1.000. Without a reference
  peak, a message says so and the report is made without the RRT.
- **k**: the retention factor, $k = (t_R - t_0)/t_0$, from the retention factors calculated in module **8. Performance Metrics**
  (Retention Factor), with the dead time $t_0$ set there.
- **Rs**: the resolution to the previous peak, the harmonized half-height resolution of USP <621>, Ph. Eur. 2.2.46 and JP,
  $R_s = 1.18 (t_{R2} - t_{R1})/(W_{0.5h,1} + W_{0.5h,2})$, from the Resolution calculated in module **8. Performance Metrics** for
  the pair of the peak and the nearest earlier peak. The first peak (and a peak without such a pair) shows a dash.
<br></br>
#### Column-Specific Metrics
The checkbox allows optional inclusion of column-specific additional metrics from module **8. Performance Metrics**. It is available
once any of them has been calculated there; the metrics that were calculated are included: linear velocity (mm/s), packing porosity
and permeability with 2 decimals, flow resistance as a whole number. **Add Gradient Peak Capacity** adds the gradient peak capacity
(a whole number) to the same block; it is calculated in module **8. Performance Metrics** (Theoretical Plates) when a **Gradient Time**
is entered there. Without it, a note under the box says so and the report is made without it.
<br></br>
#### Report Content
This section allows the user to select static information to display in the report, such as the column serial number, mobile phase,
document number, name of the quality control operator etc. The boxes start empty; the grey example text in them is not printed.
A box left empty is shown as a dash in the report, and an empty operator, shipment phase or document number is left out of the page
header and footer. **Detection** (e.g. *UV 254 nm*) and **Instrument** are optional: they are listed in the method block only when
filled in. Long texts are wrapped, or printed smaller in the header and footer. Numbers are printed in the format of the report
language (1,234.5 in English, 1 234,5 in Russian, 1.234,5 in Turkish): the results, the limits, the column-specific metrics, the
axes of the plots and the TPA subtitles; a decimal point typed in the flow rate, temperature, back pressure, injection volume or
the concentrations is printed as a decimal comma in Russian and Turkish. The y axis of the chromatogram names the detector unit
(e.g. *Signal (mAU)*) when the chromatogram file gives it.
<br></br>
#### Output Settings
**Chromatogram Aspect Ratio** (height/width, 0.1-1, default 0.4) and **TPA Plot Aspect Ratio** (default 0.55; shown when
**Include TPA Plots** is ticked) set the shape of the plots, and **Report Font Size** (8-36 pt, default 10) the size of the body text.
A custom company logo (in **.PNG** or **.JPG** format) may be uploaded to be displayed in the document header. If no logo is uploaded,
the LCQC logo is shown. A large picture (e.g. a photo) is scaled down so that the report file stays small; a logo file that cannot be
read is left out, with a warning. The footer shows the shipment phase and the document number; reports with more than one page are numbered
**Page n of N**, and a small note "Generated with LCQC &lt;version&gt;" at the bottom of each page names the LCQC version that made the report.
<br></br>
#### Report Generation
The **Export Directory** defaults to your home folder (on Windows, *Documents*). Another folder can be chosen with **Browse** or
pasted into the field, and **Reset** returns to the home folder. A folder that does not exist yet is created; it must be writable.
A folder typed without a drive letter (e.g. *My reports*) is placed in the home folder, never in the program folder; the field then
shows its full path, and the message after the report is made shows where the file was saved.
Finally, click **Generate Report**.
<br></br>
#### Save chromatogram as ANDI (.cdf)
Once a chromatogram is loaded, **Save chromatogram as ANDI (.cdf)** saves it as read (before baseline correction) with
the final peak table and the peak names, as an ANDI netCDF file (ASTM E1947) that other chromatography programs and
LIMS read. No database is needed. For many saved analyses at once, use *Export for LIMS...* on the Database pages.
<br></br>

#### With a database: method specifications and Preview certificate
When the column of the chromatogram is linked to the database and its product's method version has named peaks, **Apply**
on the column chip loads the method and arms its peak table: after each integration the peaks are identified by their
retention-time windows, and the report's **Enter Peak Indices**, **Enter Peak Names** and **Enter Peak Concentrations**
are filled with the named peaks found (a field you changed yourself is kept, and the chip says so). The specifications of
the method are written into the specification fields of the ticked metrics, one limit per reported peak after each
integration (- for a peak without one), and listed above the metrics as
**Specification texts filled from method ...**; a text you change yourself is kept, and the chip says so. These texts do
not count when LCQC checks that the settings match the method. A method version without named peaks only lists them
(**Specifications from method ...**). **Preview certificate** (below **Generate Report**, shown when the method has specifications and a
certificate template) draws the certificate this analysis would get once saved: watermarked, not numbered, and nothing is
saved. The PDF report itself is unchanged: it never shows manual peak edits or certificate marks.
