### Peak Detection

This is by far the most complex module within LCQC and is used to automatically detect, filter, and classify
chromatographic peaks using 1-dimensional data (only retention time and signal). Peak apices, inflection points,
upslope points, as well as start and end points are determined using a combination of custom and industry-standard
algorithms. Each new peak detection clears the results of the later tabs (integration, deconvolution, peak symmetry
and the peak-based performance metrics), which then have to be calculated again; column-specific metrics and the
viscosity are kept. Peaks are detected with the baseline correction and smoothing applied in tabs 2 and 3. On long
chromatograms (e.g. a GC run of more than 100,000 data points) peak detection can take a minute or more.

The **Basic** tab includes the following options:
<br></br>

#### Target Number of Peaks (automatic mode)
**Detection Mode** selects how the peaks are found. **Manual settings** (the default) uses the amplitude threshold,
the derivative methods and the peak filters described below. **Target number of peaks** is an automatic mode for
chromatograms whose number of peaks is known, such as a column test mixture: enter that number (**Target Number of
Peaks**, 1-20) and LCQC keeps the largest peaks. In this mode the amplitude threshold, peak bunching, the derivative
methods, the four peak rejection filters and their logic (**Basic** tab) and the sensitivity and z-score parameters
(**Advanced** tab) are hidden and not used; their values are kept for the Manual mode. The S/N noise window, the blank
injection, FastChrom, the boundary verification, ApexTrack and zero-crossing parameters (**Advanced** tab) and
**Manual Peak Filtering** work in both modes.

How the peaks are chosen:

- Peaks are detected with the default settings and without peak filters. Each candidate peak is then measured above
  the straight line between its own start and end: its **area** (the default of **Rank Peaks By**) or its **height**
  above that line. Ranking by area, as most chromatography data systems do, keeps late, broad or tailing peaks and
  gives narrow spikes and the solvent front a low rank; ranking by height can drop a late, broad peak. The line under
  a fused peak runs up to its valley and would cut off much of the area of fused peaks of similar size (e.g. a critical
  pair), so a fused peak next to one of similar height (within a factor of 2) with a clear valley between them is
  measured, when that gives more, above the straight line under these peaks together, divided at the valleys between
  them. A small fused peak on the tail or front of a peak more than twice its height is measured, when that gives
  more, above an exponential skim of that peak's flank (as an exponential skim in Empower or LabSolutions would
  integrate it), because the line under it starts high on that flank; this is not done next to a solvent front or for
  a peak whose S/N ratio above its own line is below 6.
- Candidates whose height above that line gives an S/N ratio below 3 (the detection limit; when the noise cannot be
  estimated, a height below 1 % of that of the tallest candidate), and candidates of fewer than 5 data points, are not
  ranked. This limit is the **detection floor**. If no candidate reaches it, the largest candidates are kept
  regardless, and the **Information** tab says so.
- The largest candidates, up to the target number, are kept. Of two equal candidates the earlier one is kept, and, as
  long as the detection does not have to be repeated (see below), the peaks kept for a smaller target are always among
  those kept for a larger one.
- **Count every compound** that should be reported, including the void (dead-time) marker such as uracil.

What happens to the other peaks: a removed shoulder, fused or round peak that lies on a kept neighbouring peak and is
smaller than it is **merged** into that peak, whose start or end then extends over it (as Empower combines peaks).
Other removed peaks, e.g. small baseline-resolved impurities or the system peak, are **returned to the baseline**. A
removed peak that cannot be merged (e.g. one taller or wider than its kept neighbour) splits its group there, so the
kept peak is measured from the valley; the **Information** tab lists such peaks. The heights, areas and S/N ratios of
the peak table are then measured from the baseline of each peak's group, as in the Manual mode, so their order can
differ a little from the ranking.

If fewer candidates than the target reach the detection floor, detection is repeated once with higher sensitivity:
with peak bunching switched off and more sensitive derivative and amplitude settings (first-derivative sensitivity
halved, second-derivative and amplitude-limit sensitivities doubled, within 1-10). The repeated run is used if it finds
more candidates above the detection floor, otherwise the first run; if the target is still not reached, all its
candidates are kept, with a warning. A detection with a target can therefore take about twice as long. The repeated
run can find other candidates, so a larger target can then also change which peaks are kept, not only add peaks.

The **Information** tab names the kept peaks with their retention times, and a table lists all candidate peaks with
their ranking values, rank and status (kept, merged, returned to the baseline, not ranked and why). Warnings are given
when:

- fewer peaks than the target were found;
- the smallest kept peak and the largest removed candidate are of similar size (a near tie): check the result;
- the candidates fall clearly into a different number of large peaks than the target (a natural break), or all
  candidates are of similar size, with no clear drop between them: check the target;
- ranking by the other measure (height instead of area, or area instead of height) would keep other peaks;
- a kept peak touches the edge of the time range, or has a dip below the baseline next to it, as a solvent front or
  system peak has.

Notes:

- The area of a **front shoulder** above its own start-end line is somewhat too large when its start lies high on the
  flank of its parent peak (part of the parent's flank lies above that line); a tail beyond the inflection point adds
  almost nothing.
- A shoulder that lies wholly below the straight line between its own start and end (e.g. on the tail of a large
  peak) has no area of its own, so it is not ranked and is usually merged into its neighbour. If such a shoulder must
  be reported, use the Manual mode.
- A compound that is split into two fused peaks takes two places: raise the target by one, or use the Manual mode.
- Start the retention-time range (tab 1) after the injection disturbance and the solvent front, so that they cannot be
  counted.
- On a strongly drifting baseline without baseline correction, a broad hump can get a large area: apply a baseline
  correction (tab 2) or rank by height.
- Switch back to **Manual settings** when the number of peaks is not known, when peaks of very different sizes must
  all be found, or when the warnings above persist.

#### Amplitude Threshold Method
Selection of **one or multiple** methods to use for estimation of the **amplitude threshold**, 
below which peak detection is not carried out (default: **Z-scores**). When several methods are selected, the
**mean** of their amplitude limits is used. Available methods are:

**Z-Scores**
: Calculates global mean values of both the moving average and the moving standard deviation of the signal 
and uses a sensitivity parameter (**Amplitude Limit Sensitivity**, see **Advanced options**) to calculate the amplitude limit:

$$ AmpLim = \overline{MX} + (1/sens)\times\overline{SD} $$

**Simple Quantiles**
: Amplitude limit is simply determined as the quantile of the signal at the probability percentage given in
**Amplitude Fraction** (**0.001 to 50**%).

**Relative Differences**
: first calculates the quantile range of input data, derives the maximum difference between successive quantiles, 
locates the earliest (lowest) quantile where a percentage (**Amplitude Fraction**, **0.001 to 50**%) of this difference
is exceeded, and uses this quantile as the amplitude limit.

The **Amplitude Fraction** (default **5**%) is used by both **Simple Quantiles** and **Relative Differences**.
Without a baseline correction, the selected method(s) also give a second limit above the local baseline (a running median
over about three peak widths): a peak apex is accepted when it exceeds either limit, so that small peaks on the low part of
a falling (e.g. gradient) baseline are not lost. The amplitude limit drawn in the plots is the first one.
Alternatively, **Use Manual Amplitude Threshold** replaces the methods above with a fixed amplitude threshold
(**Manual Amplitude Threshold**, between 0 and the maximum signal of the chromatogram). At least one method must be
selected, or the manual threshold used and filled in; otherwise **Apply Peak Detection** stays disabled.
<br></br>

#### Detect and Mitigate Peak Bunching
Detects and removes bunched peak apices using a custom algorithm (enabled by default): when several candidate apices
(second-derivative minima) lie closer together than a minimum distance (the larger of 10 data points and a quarter of the estimated peak span, about 2.4 standard deviations of a typical peak, when the smoothing is estimated automatically), only the tallest of them is
kept. Candidates that each have their own signal maximum, with a real valley between them, are kept as separate peaks.
<br></br>

#### Derivative-based peak detection method
Method to use for calculation of inferior (low) and superior (high) first/second derivative thresholds to use 
for peak detection (default: **Noise core estimator**). The thresholds are estimated from the derivative **noise**, i.e.
the derivative values outside the peak regions found by the z-score algorithm. Available methods are:

**Noise core estimator**
: lcqc's own noise-core estimate. (Waters' ApexTrack does not use it: there, the detection threshold is the peak-to-peak noise
of peak-free parts of the baseline, converted to a curvature; Waters Corporation, 2017.) The first-derivative thresholds lie
on either side of the mean $\overline{X}$ of the noise (the slope of a drifting baseline), at a distance set by its standard deviation $SD$:

$$ T=\overline{X}\pm sens1\times SD/sens2 $$

The second derivative of a baseline, also of a drifting one, is centred on zero, so its thresholds always enclose the same
band about zero as well (otherwise, when few baseline points are left and the 'noise' is mostly the curvature of peak flanks,
the lower threshold came close to zero and noise wiggles were detected as peaks):

$$ T_I=\min(\overline{X},0)-sens1\times SD/sens2,\quad T_S=\max(\overline{X},0)+sens1\times SD/sens2 $$

When this lower threshold would reject the tallest apex of the data (short, crowded traces whose "noise" is all peak-flank
curvature), it is raised to just above the curvature of that apex, but not above the threshold centred on the mean.

After a baseline correction with **Remove Negatives**, exact zeros are left out of the noise (the parts clipped to zero are not noise).

**Vaz *et al.* ([2016](https://doi.org/10.5935/0103-5053.20160076)) method**
: Differences between the global median of derivative signal $M_D$ and the derivative signal are calculated and a new
median $M_{new}$ calculated from their absolute values. Finally, the inferior and superior thresholds $T$ are calculated as follows:

$$T=M_D\pm sens1\times M_{new}/sens2$$

Here, $sens1$ is an empirical factor with which the threshold range widens/increases.
Conversely, $sens2$ is inversely related to the threshold range.

**Z-score based**: A slight variation reliant solely on a median: $M_{abs}$ is the median of the absolute differences
between each derivative value and the mean of its two neighbouring values:

$$T=M_{abs}\pm sens1\times M_{abs}/sens2$$
<br></br>
#### Outlier Detection method

This dropdown list contains various methods for removing outliers from the derivative noise before the thresholds
are calculated (default: **Interquartile range**). Zero values are left out when the limits below are calculated. The options are:

**No filtering**
: All noise values are kept.

**All methods**
: The three criteria below are applied together; a value is removed only if **all three** mark it as an outlier.

**Interquartile Range**
: All values outside of $Q_1-1.5\times IQR$ and $Q_3+1.5\times IQR$ are removed (where $Q_1$, 
$Q_3$, and $IQR$ are the first quartile, third quartile, and inter-quartile range, respectively).

**Quantile-based**
: All values outside of the 2.5% and 97.5% quantiles are removed.

**Standard deviation-based**
: All values outside $\overline{X}\pm 2.24\times SD$ are removed (where $\overline{X}$ and 
$SD$ are the mean and standard deviation of the derivatives, respectively).
<br></br>
#### Not Supported
Negative peaks (dips below the baseline) are not detected, and neither are crossover (X) boundaries, where the signal
of a peak crosses the baseline into a negative peak: LCQC finds only peaks that rise above the baseline. Timed
integration events, manually added or edited peaks and skims limited to a time window are not available either.
<br></br>
#### Peak Rejection Filters
Four different filters are available for filtering out peaks after initial detection based on the **signal/noise (S/N) ratio**,
peak **height**, inflection point **width**, and peak **area**. All four filters are applied once the peak boundaries
and peak types are known. They form two groups, each with its own logic list: **Height/S-N Logic** combines the height and
S/N filters, and **Width/Area Logic** combines the width and area filters (**OR** logic is used by default: a peak is
rejected by a group if any filter of the group rejects it; with **AND**, only if both do). A peak rejected by either group
is removed. A filter whose box is left empty (or set to 0) is not applied (*Not filtered*); **Reset Filters** empties all four boxes and sets both logic lists back to **OR**.
Any value of 0 or more can be entered. The grey range next to each box is only a guide: it shows the range of that
quantity among the peaks of the last detection run without filters with the same other settings (if there is none, among
the peaks shown), so that a useful limit is easy to pick.

- **Signal/Noise**: S/N = 2H/h, as in the European Pharmacopoeia and the USP. H is the peak height (see **Minimum
  Height**) and h the peak-to-peak noise of the signal outside the peaks, measured on the signal before baseline
  correction and smoothing. Every part of the signal outside the peaks (of at least 10 points) is taken around a straight
  line through it (so that a drift does not count as noise), in pieces no longer than 5 times the typical peak width at
  half height; the pieces are joined and cut into stretches of that length (shorter if no part without peaks is that
  long), so that the short parts between the peaks of a crowded chromatogram count too, and h is the median range of the
  signal over these stretches (taken once more without one typical width at half height next to each peak, where its tail still runs; the smaller value is kept). A signal recorded in steps coarser than its noise is flat over most stretches: h is then
  one recording step, the smallest noise such a signal can show. The **Information** tab gives h, the stretch length and
  the number of stretches, and warns when h rests on only one or two stretches. The **S/N** column of the peak table
  shows the same value.
  **Noise Window (× W½)** sets the stretch length in peak widths at half height (5 by default: USP <621> and Ph. Eur. 2.2.46
  ask for at least 5). With a **Blank Injection** (a chromatogram of a blank, recorded like the sample), h is measured as the
  pharmacopoeias define it: for each peak, the peak-to-peak range of the blank over the noise window centred where the peak
  elutes (its width at half height is taken as 1.18 times its inflection point width). The blank uses the channel with the
  sample's name (else the sample's time and intensity columns, else its first chromatogram); a peak whose window the blank does
  not cover gets no S/N ratio. The blank is kept in a saved analysis; apply peak detection again after loading or removing it.
- **Minimum Height**: the height of the peak apex above the baseline, in the units of the chromatogram (the **Peak
  height** column of the peak table), measured on the signal after baseline correction but before smoothing (smoothing
  lowers the tops of narrow peaks). For every peak type, the baseline is that of the peak's group (cluster) of fused
  peaks, as in Empower and the pharmacopoeias: the straight line from the start to the end of the group, drawn under the
  signal (where the signal dips below that line, e.g. on a drifting signal without baseline correction, the baseline
  runs through those lowest points instead). A baseline-resolved peak is a group of its own. The height of a fused,
  shoulder or round peak therefore reaches down to the baseline under its group, not to the valley next to it. As the
  height is not measured from zero signal, a signal offset (e.g. a peak sitting on a plateau, as in a Max Plot, or a
  chromatogram without baseline correction) does not inflate the height or the S/N ratio.
- **Peak Width**: the distance between the inflection points on the two sides of a peak, in data points.
- **Peak Area**: the area of the peak between its two inflection points only (not the whole peak: for a Gaussian peak
  about two thirds of its area), above the group baseline, in signal units times the time unit of the file (e.g. mAU x
  min) (the **Area of peak top** column of the peak table).

A **dash** (-) in the **Peak height**, **Signal-to-Noise Ratio** or **Area of peak top** column means that the value
could not be measured: it is not above the baseline it is measured from (e.g. the top of a shoulder lies on the lowest
points of its group, or the inflection points lie far out on a drifting signal). Such a value is a measurement
artefact, not a property of the peak, so the filter for it never removes the peak; the **Information** tab says how many
peaks this concerns. A baseline-resolved or fused peak candidate whose top does not rise above the straight line between
its own start and end is no real peak (a bump without a dent between it and its neighbour - a candidate without a top of its own that shows such a dent is listed as a shoulder, S, instead -, noise on the flank of a peak, or a
sag on a drifting signal): also when no filter is set, it is always merged into the neighbouring peak it shares a boundary with (so that no part of the signal is lost), or else removed, and the **Information** tab says how many.
Peaks whose top lies below zero signal and whose height is not above the noise h (S/N not above 2) are removed too (the **Information** tab lists them; a real peak is kept whatever the signal level): if the baseline lies below
zero, apply a baseline correction. A dash in the **Signal-to-Noise Ratio** column alone (with a height shown) means that
the noise of the chromatogram could not be estimated (no part of the signal outside the peaks is at least 10 points long,
or the signal there has no noise at all); the **Signal/Noise** filter is then not applied, and the **Information** tab
says so.

The filters use the heights, S/N ratios and areas measured before the final clean-up of peak detection. The values in the
peak table are measured again once the peak boundaries are final: a kept peak may take over the boundary of a removed
neighbour, and a peak group becomes narrower when a peak at its edge is removed (by a filter, or by the clean-up that
drops peaks whose start or end could not be found, so also when no filter is set). A value in the table can then differ
from the one the filter used. A shoulder or round peak only has the part of the signal between its inflection points that
rises above its group baseline, so its area is often small next to the areas of baseline-resolved peaks: when you set a
**Peak Area** filter, check that it keeps the shoulders you need.

When a **Peak Width** or **Peak Area** filter is set, a peak whose two inflection points could not both be found (a
dash in the **Inflection width** column too) counts as failing that filter, except a round peak: round peaks mostly have
no inflection points, so their width and area cannot be measured, and these filters never remove them (the
**Information** tab says how many). When the filters remove a shoulder or fused peak, the kept peak that shared a boundary
with it takes over the outer boundary of the removed peak (if that boundary lies lower on the signal), so that the kept peak
does not start or end on its own flank. This is done only when the removed peak is **minor**: its top is lower than that
of the kept peak, it is not wider than the kept peak, and it was rejected by the filters themselves (not merely because
an inflection point is missing).
<br></br>
#### Data checks
Data points with a missing (or infinite) time or signal value are removed before peak detection; the **Information**
tab says how many. The retention times must increase from one data point to the next. Small peaks (S/N not above 2) whose top lies below zero
signal are not kept: if the baseline of a chromatogram lies below zero (as in some GC-FID exports), apply a baseline
correction in tab **2. Baseline Correction** before peak detection. When peak detection cannot be carried out, a
message explains why and what to change.
<br></br>
#### Advanced options
The **Advanced** tab contains various parameters for fine-tuning of peak detection.

**Sensitivity Parameters**
: These parameters control the sensitivity of peak detection based on derivatives and the signal (amplitude limit).
The **1st Deriv. Sens.** and **2nd Deriv. Sens.** values (range 1–10, defaults **2** and **1**) are equivalent to $sens1$
and $sens2$ in the equations above and apply to the thresholds of **both** the first and the second derivative: a larger
$sens1$ widens the noise band (fewer, stronger peaks are detected), a larger $sens2$ narrows it (more peaks are detected).
**Amplitude Limit Sensitivity (Z-score)** (range 1–10, default **3**) is the $sens$ used with the **Z-Scores** amplitude
threshold: larger values lower the amplitude limit.

**Z-score Parameters**
: Various parameters that control the detection of peak regions using z-scores (shown when **Z-scores** is selected).
The **Moving Average/SD Lag (% of data points)** parameter (range 0.1–20, default **1**) is the number of observations
to base the moving average and standard deviation on, given as a percentage of the number of data points in the
chromatogram (1% of 6000 points = 60 points). The **Threshold** parameter (range 1–6, default **3**) is the z-score
(factor to multiply the moving standard deviation by) at which the algorithm signals the presence of positive or
negative peaks. The app tests lag and threshold values from 80% to 120% of the values entered and keeps the combination
that best separates the peaks from the noise. Finally, the **Sensitivity to average and SD** parameter (default **0**)
is a factor between **0 and 1** denoting the relative influence/weight that new data points have on the calculation of
the moving average and moving standard deviation (0 keeps the peaks out of the baseline estimate). The z-score peak regions are also used to separate the peaks from the noise when the
derivative thresholds are estimated.

**FastChrom Baseline Correction**
: A toggle (disabled by default) that enables or disables additional baseline correction of baseline-resolved peaks
using the FastChrom algorithm developed by Johnsen *et al.* ([2013](https://doi.org/10.1039/c3an36276k)). The straight
baseline between the start and end of each baseline-resolved peak (or group of fused peaks) is forced through the points
of the signal that lie below it, and the peak (group) then starts and ends where its signal rises above that baseline:
where the signal dips below the straight baseline, the outer boundaries move inwards (never outwards, and never past
the peak apex). The **critical width** is the minimum number of consecutive points where the signal lies below the
baseline that makes the baseline be fitted again. By default it is **determined automatically** as the narrowest
inflection-point width of the detected peaks (as Johnsen *et al.* suggest, about the width of the narrowest peak), so
that single noisy points do not trigger a correction. Untick **Determine critical width automatically** to enter the
**FastChrom critical width** manually (0 switches the correction off). Keep the automatic value unless you have a reason to change it: a small manual value (such as 5, fewer points than lie between the inflection points of the peaks) lets the baseline follow the dips of the noise between peaks, which raises the areas of small peaks.

**Boundary Verification Parameters**
: Specify the number of points to survey on either side to confirm (or reject) detected signal and derivative 
extremes (i.e. maxima and minima; range 1–20, default **3** each).

**ApexTrack Baseline Expansion Parameters**
: Here, the user can specify the **liftoff** and **touchdown** parameters of the ApexTrack algorithm as developed
and described by the Waters Corporation ([2007](https://www.waters.com/content/dam/waters/en/library/white-papers/2007/720000494en.pdf)).
Starting at the inflection points, the baseline of a peak is expanded outwards until the slope at the expanding boundary
differs from the baseline slope by less than **Liftoff** (left side) or **Touchdown** (right side) percent of the
difference between the inflection-point slope and the initial baseline slope (range 0–50%, defaults **0**% and **0.1**%).
Larger values stop the expansion earlier (narrower peaks); at 0% the end of a tailing peak can lie far out in its tail.
The values apply to every peak. The slope difference is the only stop criterion, so the boundary search itself does not
depend on a steady drift of the signal (the automatic smoothing can still change with it). The thresholds are never lower
than the noise level of the slope (its median absolute deviation over the chromatogram), except that for a small peak they are at most 1% of its own slope difference at the inflection point, so that it keeps its tail: at 0% the expansion ends where the slope difference
merges with the baseline noise. On a curved baseline that was not corrected (e.g. a broad hump), the boundaries can still lie
further out than on a flat one; use a baseline correction there. Where the baselines of neighbouring peaks found in this way overlap, the peaks are fused: their common
baseline runs from the start of the first to the end of the last peak and is expanded further with the Liftoff of the first and
the Touchdown of the last peak (percentages of their own inflection-point slope differences), and the valley drop line between
two fused peaks is placed at the lowest point of the signal above that common baseline.

**Zero Crossing Parameters**
: Specify the number of points to survey on either side to confirm (or reject) detected zero crossings 
(downcrosses and upcrosses) for signal and derivatives (range 1–20, default **2** each).

#### Peak Classification
All detected peaks listed in the **Peak Table** are classified into **one of four** categories:

1. **B**: Baseline-resolved peaks. The signal returns to the baseline on **both** sides of the peak.
2. **F**: Fused peaks. Peaks with their own signal maximum that share a boundary (e.g. a valley) with a neighbouring peak.
3. **S**: Shoulder peaks. Peaks without their own signal maximum, found as a shoulder on the flank of a larger peak.
4. **R**: Round peaks. Occur when peaks of nearly equal height fuse at very low (but not zero) resolution.

A boundary shared by two neighbouring peaks is never a baseline (**B**) boundary, as the signal does not return to the
baseline there: peaks with such a boundary are fused (**F**), or keep their **S** or **R** type. When the signal between
two neighbouring peaks does come back to the baseline (to within 5% of the lower of the two peaks, within 3 noise
standard deviations, or within a peak-to-peak noise *h* estimated as for the S/N ratio), both are baseline-resolved, whatever
the shape of the derivatives there: the first one ends where its signal comes back to the baseline and the next one starts
where the signal leaves it again (never inside their inflection points), so that a stretch of baseline between them
belongs to neither peak.

A shoulder (or round) peak is only split off its neighbour when the signal between the two shows a real dent: it must
sink below the straight line between them by at least 1% of the height of their peak group. Smaller wiggles, e.g. on the
front of a large, fronting (overloaded) GC peak, are not reported as shoulders.

Every peak found gets a type. A first or last peak that lies outside all peak boundaries (e.g. one cut off by the start or
end of the data) starts or ends where the signal before or after it stops falling (or at the first or last data point, where the signal rises towards it). A peak whose start or
end still cannot be found is removed; a notice and the **Information**
tab say how many, at which retention times.

#### Manual Peak Filtering
After peak detection, the **Manual Peak Filtering** button opens the list of detected peaks, in which peaks can be
excluded from the later steps or included again. Excluded peaks are shown in gray on the chromatogram, and at least one
peak must remain. When the set of excluded peaks changes, the results of the later tabs (integration, deconvolution,
peak symmetry and the peak-based performance metrics) are cleared, because they were calculated for other peaks, and
the peak lists of tabs 7 and 8 are filled again with the peaks that are left. Tabs 6-8 stay locked until the
integration is applied again in tab **5. Integration**; column-specific metrics and the viscosity are kept. Manual Peak Filtering also works on top of the
**Target number of peaks** mode, e.g. to leave out a kept solvent front or system peak.

#### Editing peaks by hand (Edit peaks…)
In the rare cases where the automatic detection is not right, **Edit peaks…** (beside **Manual Peak Filtering**) opens
the peak editor on the detected peaks. In it you can:

- drag the start or end of a peak group, or the drop line between two fused peaks, sideways (the baseline ends follow
  the trace; with **Snap drop lines to the valley**, a drop line goes to the lowest point nearby);
- **Delete** a peak (its range becomes baseline; for a peak fused with its neighbours you choose: merge it into the
  taller neighbour, leave its range as baseline, or keep the integration and only leave the peak out of the results);
- **Merge** a peak with its left or right neighbour (the taller top survives), give two fused peaks **separate
  baselines** (valley to valley), or **join** two groups under one baseline;
- **Split** a peak by placing a drop line inside it, and **Add a peak** by clicking near its top or by drawing its
  baseline.

A split or added peak must rise clearly above the noise (S/N of at least 3, and a height of at least three times the
noise measured at the scale of the peak) and have a peak shape of its own; the markers of a new peak are computed by the
detection's own code. The table beside the plot shows the areas with the integration settings of tab **5. Integration**.
Undo (Ctrl+Z), Redo (Ctrl+Y) and the return to the automatic detection step back and forth; nothing changes until
**Apply**. When a database is connected, a reason for the edits is required.

After Apply, the edited peaks are used by every later tab: the results of tabs 5-8 are cleared as after a new detection,
and the excluded peaks and the peak numbers of tabs 8 and 9 follow their peaks (a peak that is gone is taken out of the
fields, with a notice). Edited peaks are marked inside LCQC only: the badge **Peaks edited by hand: N**, the **Edited**
column of the peak table, "4*" on the chromatogram of this tab, the lines of the **Information** tab and a section
**MANUAL PEAK EDITS** in the export. The PDF report (tab 9) and a certificate show the values of the analysis as
recorded, without any mark. The edits are saved in the analysis file together with the unedited detection result.
Detecting the peaks again when there are edits asks first: **Detect and review the edits** applies them to the new peaks
where they still fit and opens the editor (nothing counts until Apply); **Detect and discard the edits** drops them. A
new baseline correction (tab 2) or smoothing (tab 3) keeps the edits for the next detection; another chromatogram (tab 1)
discards them.

After **Apply** in the editor, integration and the later steps are cleared; the notice offers **Recompute integration
and the later steps now**, which runs them again from tab 5. **Run all steps** (status bar) runs the steps of tabs 2-8
again in order; when there are edits, its confirmation asks **keep** (default: the edits are applied again to the new
peaks; when one of them no longer fits exactly, the run stops after this tab and the editor opens for review) or
**discard**.

Deleting or merging the narrowest peak can change the automatic critical width of the integration, and so the baselines
of other groups. **Exclude** (Manual Peak Filtering) keeps the integration and only leaves a peak out of the results;
**Delete** removes the peak itself.

---

#### References

Johnsen, L.G., Skov, T., Houlberg, U., Bro, R. (2013). 'An automated method for baseline correction, peak finding and peak grouping in chromatographic data', *Analyst* **138** (12), pp. 3502-3511. DOI: <https://doi.org/10.1039/C3AN36276K>.

Vaz, F.A.S., Neves, L.N.O., Marques, R., Sato, R.T., Oliveira, M.A.L. (2016). 'Chromophoreasy, an Excel-Based Program for Detection and Integration of Peaks from Chromatographic and Electromigration Techniques', *Journal of the Brazilian Chemical Society* **27** (10), pp. 1899-1911. DOI: <https://doi.org/10.5935/0103-5053.20160076>.

Waters Corporation (2007). *ApexTrack Integration: Theory and Application*, white paper 720000494EN. Available at: <https://www.waters.com/content/dam/waters/en/library/white-papers/2007/720000494en.pdf>.

Waters Corporation (2017). *Empower Software Data Acquisition and Processing Theory Guide*, document 715005481 (Rev. A). Available at: <https://support.waters.com/KB_Inf/Empower_Breeze/WKB57375_Empower_3_-_How_to_acquire_and_process_data>.
