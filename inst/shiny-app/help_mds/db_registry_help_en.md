### Database: products, lots, columns and shipping

The **Database** tab keeps LCQC's own records: product lines, products (SKUs), lots, column serial numbers, test methods,
instruments, test mixes, shipments and saved analyses. Nothing is ever deleted: records are retired, lots closed,
columns scrapped or voided, shipments undone. Every change keeps who made it, when, on which computer and why.

The **search box** at the top finds a serial number, lot number, order reference, return (RMA) reference, part number,
hardware lot, test-mix lot, certificate number, verification code, batch number (*B-000012*) or replicate group
number (*G-000034*). Press **Enter** (a barcode scanner does this for you); one hit opens its page, several are
listed to choose from. Letter case, dashes and spaces are ignored (*c18-0001* finds *C18-0001*).

#### Product lines and number patterns
A **product line** (for example *C18 classic*) can carry a **serial pattern** and a **lot pattern**. Patterns are
checked whenever a number is typed, scanned or imported, and they let LCQC find serial numbers in chromatogram file
names.

**Pattern characters**
: **#** a digit; **@** a letter; **?** a letter or digit; **YYYY** a year; **YY** two digits; **MM** a month (01-12);
**WW** a week (01-53); **\*** any run of letters, digits, - or _; **\x** the character x itself. Anything else stands
for itself, and letter case is ignored. Example: *C18-YYYY######* matches *C18-2026000123*.
Instead of a template you can write **re:** followed by a regular expression.

**When a number does not match**
: *Warn and ask to confirm* (default): the number is stored after a confirmation and marked as an exception (filter
*Serials not matching their pattern*). *Refuse it*: the number cannot be stored. Changing a pattern never changes the
numbers already stored. Type a number in **Type a number to test** to try a pattern before saving it.

#### Products and test methods
A **product** has its part number, name, line, stationary phase and dimensions (length, i.d., particle and pore size),
which LCQC fills into the report when a column of that product is linked to an analysis. Its detail lists **every lot
used for it** with the column counts. Editing a product that already has columns needs a reason.

A **test method** has **versions**. *New version from current settings* stores the settings LCQC uses now (as
Save/load saves a method file) together with the test conditions of tab 9 (mobile phase, flow rate, temperature,
injection volume, shipment phase) and a change note. Serial, part and batch numbers, description, operator, document
number, back pressure and the column dimensions are never stored in a method version, so they cannot travel to another
column's report. A version is a **draft** until it is **approved**; approving a version retires the approved one before
it, and an approved version cannot be changed. *Load into the app* applies a version's settings and test conditions.
Set the product's **default test method** so that LCQC offers its approved version for every column of that product.

#### Lots
**New lot**: the lot number (checked against the lot pattern of its line), material, date made, supplier and supplier
lot. A lot is the media lot (the bulk packing material): its number goes on reports and
certificates. The kind (*media lot* or *packing lot*, a packing batch) and the parent lot are shown only when the
database already holds two-level lots (packing lots or lots with a parent lot), for example from an import. **Attach CoA** archives the certificate file with the lot. A lot is *open*, *blocked* or *closed*: new columns
from a blocked lot need a reason and cannot be shipped; a closed lot takes no new columns until it is reopened.

The lot page shows its columns as tiles and its **Results**: the current test of every column with key metrics (choose
the metric and the peak: lowest or highest value over the peaks with k at least 1, so the void marker never decides, a
retention time window of plus or minus 3 %, or a peak number), the statistics (n, mean, SD, RSD %, min, max), a trend
with the mean and plus or minus 3 SD lines, and a CSV file. **Forward trace** lists everything made from the lot.
**Test columns of this lot...** starts a batch for the lot's columns: choose the folder of their files, check the
serial list, run, review, then save and request the certificates.

#### Columns
**New columns**: choose the product and the lot (type a new lot number to create it), the date, packing station,
hardware lot and who packed them, then either **First serial + count** (LCQC suggests the next free serial of the line;
the last run of digits counts up and keeps its width) or a **list** pasted or scanned one per line. Each serial is
checked before anything is written: ✓ new, ⚠ does not match the pattern, ✗ exists already (the product that has the
number is shown); serial numbers are unique across the company.

Choose **one lot** to see its columns as **tiles** coloured by status: packed (grey), in test (blue), passed (green),
failed (red), shipped (purple), returned (orange). ↻ marks a retest, ⚠ an open attention. The **table** view shows
any filter (product, lot, status, attention, dates, station, hardware lot, order reference, pattern mismatch).

A column's status follows its analyses automatically (passed, failed, in test). Manual changes (*Change status*) are
limited to what the database allows and most need a reason: *scrapped*, or *void* for a mistyped serial with no
analyses. **Repack** puts a failed or returned column back to *packed*; it keeps its serial and its history.

The **column card** (click a tile, a table row or a search hit) shows the column, its shipments, analyses (open,
download or invalidate one), documents and the full timeline. *Test this column* links the next chromatogram file you
load to this column. ✎ marks an analysis whose peaks were edited by hand; **1× One-off spec** marks a column whose
deciding test was judged against a one-off specification (inside LCQC only; its certificate prints those limits).

#### Trends, exports and test mixes (LCQC 1.4.0)
* **Trends** in a product's detail opens the product's control charts on the Database > Trends page; **In product
  trend** in a lot's header opens them with this lot highlighted.
* **Export for LIMS...** in a lot's header writes the analyses of the lot and its child lots as CSV, JSON or ANDI
  chromatograms (also on a read-only database).
* **New method from a test mix...** (Products & methods, test methods) makes a test method from a built-in standard
  test mix (NIST SRM 870, Engelhardt, Tanaka) and opens its draft in the method editor.
* The column card shows a **Test-mix profile** when the column has analyses of a standard test mix, with the Tanaka
  radar plot.

Each of these has its own help.

#### Certificates
Every column ships with a certificate. **Test a batch...** tests many columns from a folder of files; **Request
certificates...** requests one for each listed column that passed and has none (each column is checked; the refused
ones say why). The chips **Passed, no certificate**, **Pending approval** and **Certificate to review** list those
columns (for example a lot, then *Passed, no certificate*, then *Request certificates...*); **One-off spec** lists the
columns tested against a one-off specification. On the tiles, ✓ marks an issued certificate, ⧗ one waiting for
approval and ! one to review.

The card's **Certificates** section lists every certificate of the column with its number, revision, status,
renditions (one download link per language), issue date, signatory and verification code. For an issued certificate:
**Add language** (another rendition with the same number and verification code), **Reissue** (same number, next
revision; the old one is superseded when the new one is approved) and **Void** (the certificate must not exist).
Superseded and void certificates are struck through. A red banner means the certificate no longer matches the record
(an analysis behind it changed): reissue or void it. Pending requests are listed with **Withdraw**; **Request
certificate** appears when every rule allows it. Searching a certificate number or a verification code opens the
column's card with that certificate marked.

#### Shipping and returns
**Ship**: enter the order (or delivery) reference, then scan the serial numbers one by one or add all passed columns
of a lot. Each line says ✓ or why it cannot ship (not passed, lot blocked, already shipped, attention open, not
found, no issued certificate, certificate to review, no certificate template). Shipping a column that was returned
before needs a reason. Columns that could not ship stay listed. There is no way to ship a column without an issued
certificate that still matches its record.

**Return** (from the card, or the Return button and a scan): date, RMA or complaint reference and the reason. The
shipment keeps the return. **Undo shipping** (a shipment made by mistake) needs a reason; the shipment stays in the
history, struck through. Every shipment of a column is kept, so a recall finds every order a column ever went to.

#### Attention
When the passing test of a **shipped or returned** column is later failed, invalidated, re-linked or replaced, the column
gets an **Attention** mark. The **Attention** button lists these columns. Inform the customer as your procedure says,
then open the card and **Resolve** the attention with a reason (what was done).

#### Instrument qualification
An instrument can carry its qualification: **Qualified until** (a date in the past is marked *expired*) and the
**Qualification reference** (for example the OQ/PQ report number). Both are optional; they are checked only when
*Settings > Certificates* requires a qualified instrument.

#### Instrument band broadening (LCQC 1.5.0)
An instrument can also carry its own band broadening, measured with a zero-dead-volume union in place of the column:
the **Extra-Column Volume (µL)**, the **Extra-Column Variance (µL²)**, the flow rate it was measured at and the date
(Registers, *Edit*; or **Save to an instrument...** in tab 8, Theoretical Plates, right after measuring it). A batch run
on the instrument uses these values for the plate numbers corrected for the instrument (Nc); tab 8 takes them with
**From an instrument...**. All four are optional, and every change is kept in the instrument's history. A database
made by LCQC 1.4.0 gets these fields when it is upgraded.

#### Import from CSV or Excel
**Import...** reads product lines, products, lots, columns, instruments or test mixes from a .csv, .txt, .xlsx or .xls
file. The first row holds the column names; English, Russian and Turkish names are matched automatically (*Serial*,
*S/N*, *Серийный номер*, *Seri No*...), and every match can be changed. Commas or semicolons, decimal commas and UTF-8
or Windows text are recognised; dates can be YYYY-MM-DD, dd.mm.yyyy, dd/mm/yyyy or Excel dates. *Download the template*
gives the expected headers.
**Check the rows** shows every row as new, to fill, skipped or an error, with the reason, before anything is written.
**Import** writes the valid rows; the source file is archived with the database, and the rows not imported can be
downloaded with their reasons. Old columns can be imported with their status (passed, failed, shipped with the order
reference, scrapped) and without a lot.

#### Read-only
When the database is read-only (no write access, made by a newer LCQC, needs an upgrade, moved, another database at the
path, or older than this computer saw before) the edit buttons are greyed out and the reason is shown above the page.
Searching, viewing and reports still work.
