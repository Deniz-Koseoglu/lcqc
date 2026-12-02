### Reporting

This module is used to export concise .PDF performance reports for HPLC columns to serve as a **quality assurance certificate**.
The provided options are mostly self-explanatory and are listed below.

#### Report Options
This module allows the user to select which peak data to include in the report, with options to assign names and concentrations.

**Chart Selection**
: Select the source of the chromatogram to display in the report. When **Peak Integration** or **Peak Deconvolution** is selected,
data is taken from modules **5. Integration** or **6. Deconvolution**, respectively.

**Enter Peak Indices**
: Shows the **indices** of the peaks to be included in the report. The peaks are chosen in the interactive peak selector
pop-up window under **Visual Select**; the box itself cannot be typed into.

**Enter Peak Names**
: Facilitates entry of peak names (**optional**). Also available in **Visual Select**.

**Enter Peak Concentrations**
: Facilitates entry of peak concentrations (**optional**). Also available in **Visual Select**.

**Concentration units**
: Used to specify a text string to use as the concentration unit (e.g. **ppm**).
<br></br>
#### Theoretical Plates
The user may select which theoretical plate metrics to include in the report in this section. Currently, metrics from 4 different methods
may be included. These are: **European Pharmacopoeia (EP)**, **Area-Height (AH)**, **5-Sigma (S5)**, and/or **Exponentially-Modified Gaussian (EMG)**.
Data are taken from module **8. Performance Metrics**.
<br></br>
#### Asymmetry Metrics
Similarly to the previous section, asymmetry metrics to be included are chosen here, such as the **Asymmetry Factor (As)**,
**USP Tailing Factor (Tf)**, and/or **Total Peak Analysis (TPA)** plots (if available). The TPA plots of all
selected peaks are added after the results, two per row, on as many pages as they need. Data are taken from module **7. Peak Symmetry**.
The report grows with the number of peaks: the results table continues on the following pages with its header repeated, and a long
test mix is printed as wrapped text.
<br></br>
#### Column-Specific Metrics
The checkbox allows optional inclusion of column-specific additional metrics from module **8. Performance Metrics** (if available).
<br></br>
#### Report Content
This section allows the user to select static information to display in the report, such as the column serial number, mobile phase,
document number, name of the quality control operator etc. Example placeholders are provided.
<br></br>
#### Output Settings
In this section, a custom company logo (in **.PNG** or **.JPG** format) may be uploaded to be displayed in the document header. If no logo is uploaded, the LCQC logo is shown. A small note at the bottom of each page names the LCQC version that generated the report.
The aspect ratio of the chromatogram may also be chosen here. Finally, the report may be exported after selecting an **existing**
output directory.
