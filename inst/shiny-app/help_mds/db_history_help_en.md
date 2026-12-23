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

#### Changes (each with a reason, recorded)
**Set verdict**, **Invalidate** (the analysis stays visible but no longer counts; cannot be undone), **Link to column**
(or remove the link), **Correct relation** (retest or re-processing of another analysis) and **Set as product
reference**. When the change can remove the passing test of a shipped column, the dialog warns and the column goes on
the **Attention** list. **Download .lcqc** gives the archived file with the database's current link in its header.

#### Trace
Type or scan a lot, serial number, order or return reference, hardware lot or test-mix lot, or choose an instrument
or packing station with dates. A **forward trace** (from a lot, hardware lot, test-mix lot, instrument or packing
station) lists every column it touched, each with every shipment, then the analyses, documents and the **recall
list**: every order any of these columns was ever shipped against, and the columns needing **attention**. A
**backward trace** (from a serial, or an order or return reference) goes from the column to its product, lot,
analyses, documents, shipments and full history. Export it as CSV (opens in Excel) or PDF (in the app's language),
and file the PDF in the database.

#### Analyses saved before the database
**Import older analyses...** reads .lcqc files saved with Save/load (or a folder of them), shows what each one is
(saved at and by, LCQC version, the serial found, new or already in the database, damaged, newer format, outdated
results) and imports them unchanged into the archive. Unknown serials are imported without a column. Imported
analyses never change the status of a column already tested in LCQC.
