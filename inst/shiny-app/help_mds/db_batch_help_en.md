### Batches

A batch tests many columns at once: LCQC processes every chromatogram file of a folder with the approved method version of the product, then you review the results and save them, with certificate requests if you wish. The work runs in the background, so you can go on using LCQC meanwhile.

#### The Batches page

* **New batch...** opens the wizard. *Test columns of this lot...* on a lot page opens it for that lot.
* The list shows the saved batches (number B-..., date, lot, product, method version, files, pass / fail / incomplete / excluded, status). Filter by lot, product, status and dates. Click a row for its detail: every file with its serial number, role, state, analysis (A-...) and replicate group (G-...), the flags with their acknowledgements, the certificate requests, and the **Batch report** (PDF).
* **Unsaved batches on this computer** are working folders that were run but not saved (closed, stopped, or the computer was switched off). *Open* shows them in the wizard, *Resume save* continues a save that stopped, *Unlock* removes a lock left after a crash or by another computer, *Discard* deletes the folder.
* A batch left in *Saving* (the save stopped between two columns) has **Resume save** (on the computer with its working folder) and **Abandon...** (a reason is needed; the columns saved before stay saved).
* Searching for a batch number (for example `B-000012` or `b12`) opens that batch here.
* **Export for LIMS...** in a batch's detail writes the batch's analyses as CSV, JSON or ANDI chromatograms (.cdf files in a zip file); the dialog has its own help.

#### The wizard

1. **Files**: the folder with the chromatogram files (type the path or use *Browse...*), or upload them. The method version is preselected from the lot's or product's default method; only approved versions can be saved. *Use the example files* takes the chosen example set of the demo database: the SRM 870 runs of lot DEMO-A, or five injections of one column of lot DEMO-3 (a replicate group); see the help of the demo database on the Database tab.
2. **Serials and roles**: each file with its Sample ID, Sample Name, the pasted serial and the serial number found, side by side. ✓ the column is registered, ⚠ a flag needs a look, ✗ the serial is unknown or two sources disagree. Select a row and use *Set serial...* (with a reason), *Register...* (adds the column to the register), *Exclude...* (with a reason), *Include again*, *Test / blank* or *Run value...*. *Paste serials...* takes one serial per line in the order of the test injections; a list of another length is refused. *Next* stays blocked while a row is marked ✗.
3. **Run settings**: the instrument (optional; preselected from the files), the test mix (remembered on this computer), the analyst and the back pressures (one per test injection, or serial and value per line). The time estimate is shown. *Run* starts the processing. When the chosen instrument has an extra-column variance in the database (LCQC 1.5.0, Registers), the runs use its extra-column values for the plate numbers corrected for the instrument (Nc); otherwise those of tab 8 (Theoretical Plates), if any.
4. **Progress**: the files fill in as they are done. You can close the dialog: the badge in the status bar shows the progress and opens it again. *Stop* stops after the current file; *Resume* continues where it stopped (files already done are not processed again).
5. **Review**: one row per column (replicate injections of one serial form one group, judged on their mean and %RSD) with each specification, the automatic verdict, the flags and a small trace. Select a row to *Open* it, *Open in workbench* (to process it by hand), *Exclude...* injections, *Acknowledge...* its blocking flags (a reason per flag), *Override verdict...* (set it to fail, with a reason), give the *Retest reason...* of a column tested before, or change its *Run value...* (that file is processed again). A row whose file was opened in the workbench and saved from there shows *Processed by hand: A-...*: the save uses that analysis for the row. *Batch report* gives the PDF marked "not saved".

Then **Save**, or **Save and request certificates** in the chosen languages. A certificate request is made for every column that passed and whose blocking flags are acknowledged; the others are listed with the reason. Nothing is issued here: the approver approves the requests on the Approvals page. If the save is refused, the rows to correct are listed; correct them and save again.

**Try on files** (from the method editor) runs the same wizard with a draft method version in a temporary folder and never saves anything.
