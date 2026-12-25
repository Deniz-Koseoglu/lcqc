### Analyses and trace reports

#### Finding analyses
**Filters**
: Free text (serial number, lot, order reference, part number, sample name or ID), product, lot (with its child
lots), a date range on the date the analysis was saved or injected (the last 30 days by default), verdict, analyst,
instrument, test mix and method version. **Current analyses only** hides analyses that no longer count
(re-processed, invalidated, retested over); untick it to see them greyed with the reason. **Not linked only** lists
analyses saved or imported without a column.

**Key metrics and peak selectors**
: Up to four result columns, each a metric of one peak. Because peak numbers shift when one run has an extra peak,
the peak is found in every analysis by a **peak selector**: a retention time (**tR**) or a relative retention to the
largest peak (**RRT**) with a tolerance (3 % by default), a peak name or number, or the smallest / largest value over
the peaks with a retention factor k ≥ 1 (so the void marker does not decide). A window that matches no peak or two
peaks leaves the cell empty and flagged, never filled from the wrong peak. The default is N (USP) min, Tf max and
Rs (USP) min. Clicking a peak in an overlay uses its retention time for the first key metric. The choice is kept on
this computer.

#### Open
**Open** (one analysis) asks first, and says whether the analysis open now is saved to the database. The archived
file is copied to this computer and checked against its fingerprint (a changed or damaged file is refused), then
opened exactly as it was saved. The column the database names is linked, and the filters of this page come back
after the page reloads.

**Modified from A-...**
: An analysis opened from the database stays editable. As soon as a setting or a result differs from the stored
analysis, the chip turns amber (**Modified from A-000124 (not saved)**) and the PDF report of tab 9 says so in its
footer. Saving it again creates a new analysis, linked as a re-processing of the one it was opened from.

#### Overlay, Compare, Trend
**Overlay** (2 to 50 analyses)
: Their chromatograms on one plot, from small trace files kept on this computer. Normalise to max = 1 or to the
height of a peak, stack them with an offset, add the product's reference analysis (dashed), or read the full
resolution from the archive.

**Compare**
: The key metrics side by side (rows: metric and peak selector; columns: analyses), exportable as CSV.

**Trend**
: One metric and peak selector over the selection, the lot or the product, against the date saved, the injection date
or the serial number. Points are coloured by verdict; analyses with no single peak in the window are hollow. The
mean and ± 3 SD lines and the statistics (n, mean, SD, RSD, min, max) are shown; CSV export.

With an LCQC 1.4.0 database the peak can also be a **Named peak of the method** (the same named peak through all
versions of the method), and **k_ratio** (the k of one named peak divided by the k of another, under *Pair of peaks*)
can be chosen. **Open as control chart** opens the result on the Database > Trends page: one point per column, control
limits and capability (see the help of that page).

#### Changes (each with a reason, recorded)
**Set verdict**, **Invalidate** (the analysis stays visible but no longer counts; cannot be undone), **Link to column**
(or remove the link), **Correct relation** (retest or re-processing of another analysis) and **Set as product
reference**. When the change can remove the passing test of a shipped column, the dialog warns and the column goes on
the **Attention** list. **Download .lcqc** gives the archived file with the database's current link in its header.
When the analysis is the basis of an issued certificate, the dialog names the certificate: after the change it must be
reviewed (reissued or voided). **Set verdict** on a member of a replicate group sets the verdict of the whole group.

#### Evaluations, replicate groups and certificates (LCQC 1.4.0 database)
**Marks in the table**
: The icon after the verdict says where it comes from (automatic, set by hand, overridden, from the replicate group);
click it for the current specification results, the flags with their details and acknowledgements, and every
evaluation of the analysis. After the A-number: ✎ peaks edited by hand, 1× a one-off specification, the replicate
group (G-…) and the batch (B-…). **One-off specification only** lists the tests evaluated against a one-off
specification.

**Replicate statistics** (analyses of one column)
: Per named peak n, mean, SD and %RSD of retention time, area and height, and the replicate specifications of the
method version with their results. Every other current analysis of that column and version must join the group or be
invalidated with a reason in the same step; **Save as replicate group** refuses the group until each one is decided.
A reason is needed when a member's verdict changes. Then **Request certificate** with the group as its basis.
**Invalidate group** (reason) gives the members back their own verdicts.

**Evaluate against method version...**
: Evaluates the stored results against an approved version (an analysis saved without one, or a newer version).
Earlier evaluations stay; a reason is needed when the analysis has a verdict.

**Amend run value** and **Resolve identification**
: A back pressure given late, or the detected peak chosen for a method peak that was ambiguous; each needs a reason and
writes a new evaluation. Members of a valid replicate group are refused: invalidate the group first.

**Acknowledge flags**
: A reason for each blocking flag of the current evaluation (for a group member, the group's evaluation). The reason
of a manual peak edit is offered as the default text.

**Change specification…**
: Changes limits or leaves specifications out for this test only (a one-off specification); **Check again** shows the
automatic verdict first. A new specification for every test is made in the method editor.

**Request certificate** and **Open in workbench**
: Request certificate opens the request dialog for the analysis's column. An analysis made by a batch opens on the
stored-results page (no confirmation needed); **Open in workbench** processes its file again in tabs 1-9.

#### Export for LIMS and test-mix parameters (LCQC 1.4.0)
**Export for LIMS...**
: Writes the selected analyses, or every analysis of the current filter, as CSV, as JSON or as ANDI chromatograms
(.cdf files in a zip file) for a LIMS or another chromatography program. It also works on a read-only database.
Nothing is exported automatically. The dialog has its own help.

**Test-mix parameters**
: For analyses of a method made from a standard test mix (NIST SRM 870, Engelhardt, Tanaka): their parameters as a
table (with CSV) and, for Tanaka, a radar plot of up to 8 columns.

#### Trace
Type or scan a lot, serial number, order or return reference, hardware lot, test-mix lot, certificate number,
verification code or batch number, or choose an instrument or packing station with dates. A certificate number or
verification code traces the certificate's column; a batch number traces the batch's lot.
**Verify a certificate PDF** checks a certificate a customer sent against the database. A **forward trace** (from a lot, hardware lot, test-mix lot, instrument or packing
station) lists every column it touched, each with every shipment, then the analyses, documents and the **recall
list**: every order any of these columns was ever shipped against, and the columns needing **attention**. A
**backward trace** (from a serial, or an order or return reference) goes from the column to its product, lot,
analyses, documents, shipments and full history. With an LCQC 1.4.0 database both also list the batches, the
certificates (superseded and void ones struck through), the certificate requests and every evaluation with its cause.
Export it as CSV (opens in Excel) or PDF (in the app's language), and file the PDF in the database.

#### Analyses saved before the database
**Import older analyses...** reads .lcqc files saved with Save/load (or a folder of them), shows what each one is
(saved at and by, LCQC version, the serial found, new or already in the database, damaged, newer format, outdated
results) and imports them unchanged into the archive. Unknown serials are imported without a column. Imported
analyses never change the status of a column already tested in LCQC.
