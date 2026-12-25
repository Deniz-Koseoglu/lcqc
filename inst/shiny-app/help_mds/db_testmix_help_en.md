### Standard test mixes

LCQC knows three standard test mixes for column testing: **NIST SRM 870** (column performance test mixture, a
release test), the **Engelhardt test** and the **Tanaka test** (four runs). The last two characterise a stationary
phase; they are not release tests. LCQC computes retention factors, selectivities, plate numbers and asymmetry from
them. It does not quantify anything.

#### New method from a test mix
*Database > Products & methods > Test methods > New method from a test mix...*

1. Load and process one good run of the mix in tabs 1-8 (optional, but it sets the peak windows).
2. Choose the test mix and the run. The Tanaka test has four runs, each with its own mobile phase: make one method
   per run.
3. Leave the name empty to use the name of the test mix, or type your own.
4. Optionally register the bottle of the mix (lot number, expiry date).
5. *Make the method*. LCQC makes the method and a **draft** version with the current settings, the test conditions of
   the mix, its certificate choices, the named peaks (names in English, Russian and Turkish, the void marker) and the
   parameters of the mix as information specifications without limits.

With a loaded run, the void marker is the first peak with k < 0.3 and the other solutes are the largest peaks after
it, in their expected order; each window is tR +/- 3 %. Without a run, or when a solute has no peak, the named peaks
open in the method editor without windows: set them and *Save the definition*.

Always check the windows before you approve. On some columns peaks change places (amitriptyline and quinizarin in
SRM 870). In Tanaka runs 3 and 4 benzylamine elutes near the void: make sure the void marker and benzylamine have the
right peaks.

Some conditions could not be checked against the original papers (for example the Tanaka temperature and buffer
salts, the Engelhardt solvent ratio). The dialog lists them: confirm them with your own procedure.

#### Specifications: the parameters of the mix
A method made from a test mix gets the parameters of the mix (for example k of pentylbenzene, alpha CH2, alpha T/O, N,
As) as **information specifications without limits**: the limits of a test mix can only be determined experimentally,
on your own columns. Once the version is approved, every analysis saved with it is evaluated: its values are stored
and appear in Trends, the column card's profile and key metrics, but without a release limit the test gets no
automatic verdict (flag *No release specification*), so no column passes and no certificate is issued from it.

To set limits from measured data: Database > Trends, a chart of the parameter, *Propose specification limits...*
(natural process limits or the observed range). It makes a draft version with the limits, which you approve in
Products & methods. In the method editor, *Specifications > Add the preset's parameters* adds back any parameter that
was removed; a limit typed there is optional.

The selectivities are ratios of retention factors (metric *k ratio*): the version computes retention factors with the
void marker as dead time.

#### Saving a run
A run made with a method from a characterisation mix (Tanaka, Engelhardt) is saved with purpose **Other** (the Save
dialog preselects it), so it never decides whether a column is released.

#### Test-mix parameters (Analyses)
Select analyses and press *Test-mix parameters*: a table with one row per parameter and one column per analysis.
For the Tanaka test a radar plot overlays the columns (up to 8); the analyses of one column are averaged. Each axis
runs from 0 to 1.1 times the largest value shown. *Export CSV* saves the table.

Messages in the table: *Run not measured* (no analysis of that run), *Peaks not identified* (the analysis has no
named peaks of the mix), *Named peak not found* (the peak was not in its window), *No value computed* (the step did
not give a value).

#### Column card
The card of a column shows a **Test-mix profile** section when the column has analyses of a test mix: per run the
newest current analysis (the mean of its replicate group), with the Tanaka radar.
