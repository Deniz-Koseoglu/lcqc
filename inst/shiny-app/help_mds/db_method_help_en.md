### Method versions: peaks and specifications

A **test method version** holds everything a column test needs: the processing settings (tabs 1-8), the test
conditions, the **named peaks** of the test mix, the **specifications** that decide pass or fail, and the
**certificate choices**. Choose a version in *Database > Products & methods > Test methods*: its definition is shown
below the version details. A draft can be edited; an approved or retired version is shown read-only (make a new
version to change it).

#### Making a method from the workbench
1. Process one good test chromatogram in tabs 1-8 and type the peak names in tab 9.
2. *New version from current settings*. The named peaks, specifications and certificate choices of the newest earlier
   version are copied, with the same peak lineage, so lot statistics follow a peak across versions.
3. **Peaks** > *Take peaks from the loaded chromatogram*.
4. **Specifications** > *Take specs from tab 9*, then fill or remove the rows added for the missing types.
5. **Certificate**: the choices below. *Save the definition*.
6. *Try on files...* runs the saved draft on any files without saving anything.
7. *Approve*.

For a standard test mix (NIST SRM 870, Engelhardt, Tanaka), **New method from a test mix...** on the Products & methods
page makes the draft with the named peaks and conditions filled in; it opens here. The parameters of the mix (for
example Tanaka's hydrophobicity and selectivities) come with it as information specifications without limits, so that
the analyses of the approved version are evaluated (values stored and trended, never a pass). **Add the preset's
parameters** (Specifications) adds back any that were removed (limits optional). Set limits later from measured data
(Database > Trends, *Propose specification limits...*). See the help of the test-mix dialog.

#### Peaks
One row per named peak: number, names (EN, RU, TR), **role** (void marker, reference peak or analyte), how it is
**identified** (retention time window, or relative retention window to an **anchor peak**, which must be identified by
retention time), the **target** and the window **from**-**to**, what happens with **several candidates** in the window,
whether it is **required** and whether it is printed **on certificate**, and the concentration.

*Take peaks from the loaded chromatogram* uses the peaks and names of tab 9: window tR +/- 3 %, several candidates
flagged (none chosen), and the first peak with k < 0.3 as the void marker. A peak already in the table with the same
name keeps its lineage. The plot shows the windows as shaded bands; detected peaks that no window takes (unassigned
peaks) are red.

#### Specifications
One row per specification: the **metric** (grouped by peak, peak pair, column and replicate injections), the peak
and, for pairs, the second peak, the **limits** as you would write them (*>= 12000*, *NLT 12 000*, *0.90-1.30*,
*< 2*, *<= 180 bar*; a decimal comma is accepted), the **decimals** printed and compared (empty: those of the limits),
the **rule** (fixed limit, harmonised %RSDmax with its **B**, or the JP limit for fewer injections), labels, unit,
**Use** (release: decides the verdict; information only) and whether it is printed on the certificate.

*Take specs from tab 9* reads the specification texts of tab 9 per peak (the void marker is left out; Rs is between a
peak and the one before it) and adds rows for the types not there yet: k, Rs, alpha, peak-to-valley, number of peaks,
retention time window and back pressure, with empty limits. Fill them or remove them with the cross.

Below the table, every row shows its **value on the loaded chromatogram** and its result. %RSD rows show the limit
at n = 3 / 4 / 5 / 6 injections. %RSDmax is meant for the system suitability of an assay; for a column test mix B is
the laboratory's choice, and a computed limit always uses 2 decimals.

#### Certificate
Asymmetry (tailing factor at 5 % height or asymmetry factor b/a at 10 % height), plates (method; per column, per metre
or both), resolution method, the certificate template (empty: the default template), the expected injections and the
value printed for several injections (mean or every injection), the **detection** (required for approval), the test
mix, the pressure unit and whether the system pressure is subtracted, the unassigned peak threshold (default 0.5 % of
the area) and the reference analysis (needed for the retention time deviation from a reference).

*Preview certificate* draws the watermarked preview: of the loaded analysis for its linked column under the saved
definition, or a sample certificate when no column is linked. It is never numbered.

#### Checks while you edit
Every change is checked at once. Problems are listed in three groups and the cells are marked:
- **To correct before saving**: a missing or repeated name, an invalid window, a second void marker, an anchor that is
  not another peak, a limit that cannot be read, a peak a specification names that is not in the table.
- **To correct before approval**: the detection is empty, replicate specifications need more expected injections, a
  reference analysis is missing.
- **Approval asks for a confirmation**: overlapping windows of required peaks, a peak with release specifications that
  is picked automatically (largest or nearest), %RSD on height with a pharmacopoeial rule.

*Save the definition* writes the three sections together. When another computer changed the version meanwhile, the
save is refused: *Undo changes* shows the current values. *Approve* asks you to confirm each point of the third group;
the confirmations are recorded with the approval.
