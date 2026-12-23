### Linking an analysis to a column and saving it to the database

With a database set up, every analysis can be linked to a **column** of the database and saved with it. The analysis
file is kept unchanged in the database archive; its results, its verdict and its relation to earlier tests of the
column are recorded, and the status of the column follows.

#### The link belongs to one chromatogram file
**Finding the column**
: When a chromatogram file is loaded, LCQC looks for a registered serial number in its **Sample ID**, its **Sample
Name** and its **file name**, in this order: the whole text or a part of it (split at `_`, spaces, dots and dashes),
a serial found by the serial pattern of a product line, or the longest registered serial contained in the text.
The column chip in the status bar shows the column found, for example *C18-2026000123 · 50015-150 · lot L2612 ·
Column passed (2)*. Click it to open the column card; **×** removes the link.

**A new file resets the link**
: Each new file starts without a link, then the column is detected for that file. So column B's file is never saved
under column A's serial. **Test this column** on a column card links exactly the next file you load to that column,
whatever its name.

**Nothing found**
: The chip reads *No column*: type or scan the serial into it and press Enter. Pressing **Enter in the Column Serial
Number field of tab 9** links in the same way. A serial that matches a product line's pattern but is not registered
is offered as **Register ...**; when several columns match, the chip asks you to choose.

**Fields filled by the link**
: The link writes what the registry knows: serial number, part number, description (product name and dimensions) and
batch (lot) number of tab 9, the operator (your display name, only when the field is empty), and the column length,
inner diameter and particle size of tab 8. These fields are tracked: when the next file is linked to another column,
a field still holding what the link wrote is replaced by the new column's value (or cleared when nothing is linked).
A field you typed into is kept, and a notice lists it: **Report fields kept from the previous file** with **Clear
them**, **Keep** and, when the registry has other values, **Use registry values**.

#### Apply method
When the column's product has an approved test method and the current settings differ from it, the chip offers
**Method: ... Apply**. Apply loads the method's settings and test conditions (mobile phase, flow, temperature,
injection volume, shipment phase), never the per-run fields (serial, part and batch numbers, description, operator,
document number, back pressure, column dimensions). After any method is loaded, also one loaded by hand through
Save/load, the linked column's values are written again.

#### Saving
**Save to database** (header, next to Save/load) opens the dialog: column, relation, method match, instrument,
test mix, analyst, the key results with the specification texts of tab 9, verdict (**PASS**, **FAIL** or **Decide
later**), the PDF report made in tab 9 as an attachment, purpose and comment. Warnings are shown before you click
**Save**; those that need a reason show a reason box.

**Instrument**
: Preselected from the instrument name in the file (or its file name) when an instrument's *match text* finds it
(**Instrument from the file**). Otherwise this computer's last instrument is preselected and marked
**Instrument not confirmed**.

**The report's serial**
: If the serial number in tab 9 differs from the column the analysis is saved for, the dialog says so and needs a
click: **Use ... in the report** or **Keep the report as it is**.

**Verdict**
: The verdict is yours; the dialog shows the results next to the specification texts of tab 9. A later change of a
verdict needs a reason and is recorded.

#### Retest or re-processing
**Re-processing**
: The same injection (the same raw chromatogram file) processed again, for example with another integration. It is
preselected when the column already has an analysis of that injection, and when you save again an analysis opened
from the database or saved earlier in this session. The re-processing replaces the analysis it repeats; the earlier
one stays visible.

**Retest**
: A new injection on a column that already has analyses. The deciding analysis is preselected; untick it if the run
is not a retest. A retest decides the column's status over the test it repeats.

#### When the database cannot be reached: the outbox
If the database folder is offline, busy, moved or does not answer in time while the file is copied, the analysis is
kept on this computer (**Keep it and save later**): the analysis file and the dialog's values go to the outbox in
the LCQC data folder, with the database they are meant for. When the database is back, the Database tab says how
many analyses wait; **Save now** opens each one in the same dialog, prefilled, so new warnings are handled as for a
live save. An analysis kept for another database is refused. Without an LCQC data folder there is no outbox: the
dialog offers to download the analysis file instead.
