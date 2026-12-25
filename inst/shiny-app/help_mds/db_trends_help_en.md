### Trends

The Trends page shows control charts of a product: how one result (for example the plate number of naphthalene, the tailing factor of a base, or a selectivity k_ratio) moves from column to column and from lot to lot. It tells you whether the process is stable (control limits, run rules) and whether it meets the specification comfortably (capability).

#### Charts

* Choose the **Product**. Its saved charts are listed on the left; a chart marked *not saved* exists only on this computer until you save it.
* **Add chart**: choose the metric (grouped as peak, pair of peaks and column metrics) and the peak. Peaks are the named peaks of the product's test method and are followed across its versions, so a new method version does not break the chart. A pair metric takes a second peak; for k_ratio it is the numerator, k(second peak) / k(peak).
* **Charts from the specifications**: one chart for each specification of the product's approved method version (information specifications included).
* Other ways in: **Trends** on a product (Products & methods), **In product trend** on a lot (the lot is highlighted in yellow), and **Open as control chart** in the Trend dialog of the Analyses page.

#### Reading a chart

* **One point per column**: the deciding test of each column; a replicate group counts as one point, its mean. **One point per lot**: the lot means, as a chart of their own.
* **Order**: by test date or by serial number. **From / To** limit the dates; **Include failed columns** keeps or leaves out columns that failed their test.
* The **I chart** shows the points with the centre line (CL), the control limits (UCL, LCL) at 3 sigma, light zone lines at 1 and 2 sigma and the specification limits (LSL, USL). Lots are shaded bands; a purple dotted line marks a change of method version. Hover over a point for the serial number, lot, analysis (A-...), replicate group (G-...), value and rules.
* Colours: orange = out of control (a run rule fired), red = out of specification. These are different questions: a point can be in specification and still signal a change in the process. A hollow point has a note (for example the peak was not found); a diamond is left out of the baseline.
* The **MR chart** shows the moving range between neighbouring points and its upper limit.
* **Run rules** (Nelson numbering): 1 one point beyond 3 sigma, 2 nine points on one side, 3 six points rising or falling; 4 to 8 can be switched on. The list of **Run rule signals** opens the analysis (or the lot) when you click a row.
* Control limits need at least 8 baseline points and are **provisional** (dashed) below 20.

#### Limits

* Until limits are set, the chart uses **trial limits** from its first 25 points.
* **Set limits...** fixes the limits from the baseline points shown. You can leave points out of the baseline (for example a column with a known fault); give the reason. Later points are then judged against these fixed limits. If a baseline analysis is later invalidated, the limits stay as set and a note says the baseline has changed: set the limits again if needed.
* **Clear limits...** returns to trial limits. **Save chart...** saves the chart's settings; **Remove chart...** removes a saved chart. Each change needs a reason and is recorded in the database's history.
* **Propose specification limits...** (on a chart of the columns whose metric and peaks match a specification of the product's approved method version, for example a test-mix parameter without limits) proposes limits from the data: the natural process limits (centre ± 3 sigma within; at least 8 points, provisional below 20) or the observed range, rounded to the specification's decimals. Edit them, choose release or information and give a reason: *Create draft version* makes a draft of the method with these limits (*Write into draft vN* when the method has a draft already); approve it in Products & methods. Natural process limits describe the process, not the use of the column: check them before you use them for release.
* On a database opened read-only the charts show their saved (fixed) limits, trial limits only for a chart without them; nothing can be saved.

#### Capability and lots

* **Capability** against the specification limits: Cp and Cpk (from the within sigma), Pp and Ppk (from the overall SD), the 95 % interval of Cpk, the columns observed out of specification and the expected rate under a normal model. It is not shown below 10 points and is uncertain below 25; a Shapiro-Wilk p below 0.05 warns that the data are not normal and Cpk may mislead.
* The **lot table** gives n, mean, SD, %RSD, min, max and failed columns per lot, with the SD within lots and between lots.

#### Export

**Export CSV** saves the points of the chart with the limits. **PDF report** writes every chart of the list (plot, limits, capability, lot table and signals) in the language of the app.
