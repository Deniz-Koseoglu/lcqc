### Peak Detection

This is by far the most complex module within LCQC and is used to automatically detect, filter, and classify
chromatographic peaks using 1-dimensional data (only retention time and signal). Peak apices, inflection points,
upslope points, as well as start and end points are determined using a combination of custom and industry-standard
algorithms. Each new peak detection clears the results of the later tabs (integration, deconvolution, peak symmetry
and the peak-based performance metrics), which then have to be calculated again; column-specific metrics and the
viscosity are kept.

The **Basic** tab includes the following options:
<br></br>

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
Alternatively, **Use Manual Amplitude Threshold** replaces the methods above with a fixed amplitude threshold
(**Manual Amplitude Threshold**, between 0 and the maximum signal of the chromatogram).
<br></br>

#### Detect and Mitigate Peak Bunching
Detects and removes bunched peak apices using a custom algorithm (enabled by default): when several candidate apices
(second-derivative minima) lie closer together than a minimum distance (a quarter of the estimated peak width, but at
least 10 data points), only one of them is kept – the one with a matching signal maximum or, failing that, the middle one.
<br></br>

#### Derivative-based peak detection method
Method to use for calculation of inferior (low) and superior (high) first/second derivative thresholds to use 
for peak detection (default: **Noise core estimator**). The thresholds are estimated from the derivative **noise**, i.e.
the derivative values outside the peak regions found by the z-score algorithm. Available methods are:

**Noise core estimator**
: follows the widely-practised noise-core approach (e.g. Waters Corporation, [2017](https://www.waters.com/content/dam/waters/en/library/white-papers/2007/720000494en.pdf)). 
The noise core is determined as the standard deviation $SD$ distance from the mean $\overline{X}$ of derivatives:

$$ T=\overline{X}\pm sens1\times SD/sens2 $$

Many industry-standard approaches recommend a value of 4 for $sens1$ (with $sens2 = 1$), stating that $\pm 4SD$ best defines chromatographic noise.

**Vaz *et al.* ([2016](https://doi.org/10.5935/0103-5053.20160076)) method**
: Differences between the global median of derivative signal $M_D$ and the derivative signal are calculated and a new
median $M_{new}$ calculated from these results. Finally, the inferior and superior thresholds $T$ are calculated as follows:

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
#### Peak Rejection Filters
Four different filters are available for filtering out peaks after initial detection based on the **signal/noise (S/N) ratio**,
peak **height**, inflection point **width**, and peak **area**. All four filters are applied once the peak boundaries
and peak types are known. They form two groups, each with its own logic list: **Height/S-N Logic** combines the height and
S/N filters, and **Width/Area Logic** combines the width and area filters (**OR** logic is used by default: a peak is
rejected by a group if any filter of the group rejects it; with **AND**, only if both do). A peak rejected by either group
is removed. A filter whose box is left empty (or set to 0) is not applied (*Not filtered*); **Reset Filters** empties all four boxes and sets both logic lists back to **OR**.

- **Signal/Noise**: the peak height (see **Minimum Height**) divided by the noise, estimated as the mean difference
  between neighbouring local maxima and minima of the signal outside the peaks. The **S/N** column of the peak table
  shows the same value.
- **Minimum Height**: the height of the peak apex above the peak's own baseline (the straight line between the start
  and end of the peak), in the units of the chromatogram. As the height is not measured from zero signal, a signal
  offset (e.g. a peak sitting on a plateau, as in a Max Plot, or a chromatogram without baseline correction) does not
  inflate the height or the S/N ratio.
- **Peak Width**: the distance between the inflection points on the two sides of a peak, in data points.
- **Peak Area**: the area of the peak between its two inflection points.

When a **Peak Width** or **Peak Area** filter is set, a peak whose two inflection points could not both be found counts as
failing that filter. When the filters remove a shoulder or fused peak, the kept peak that shared a boundary
with it takes over the outer boundary of the removed peak (if that boundary lies lower on the signal), so that the kept peak
does not start or end on its own flank. This is done only when the removed peak is **minor**: its top is lower than that
of the kept peak, it is not wider than the kept peak, and it was rejected by the filters themselves (not merely because
an inflection point is missing).
<br></br>
#### Data checks
Data points with a missing (or infinite) time or signal value are removed before peak detection; the **Information**
tab says how many. The retention times must increase from one data point to the next. Peaks whose top lies below zero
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
**FastChrom critical width** manually (0 switches the correction off).

**Boundary Verification Parameters**
: Specify the number of points to survey on either side to confirm (or reject) detected signal and derivative 
extremes (i.e. maxima and minima; range 1–20, default **3** each).

**ApexTrack Baseline Expansion Parameters**
: Here, the user can specify the **liftoff** and **touchdown** parameters of the ApexTrack algorithm as developed
and described by the Waters Corporation ([2017](https://www.waters.com/content/dam/waters/en/library/white-papers/2007/720000494en.pdf)).
Starting at the inflection points, the baseline of a peak is expanded outwards until the slope at the expanding boundary
differs from the baseline slope by less than **Liftoff** (left side) or **Touchdown** (right side) percent of the
difference between the inflection-point slope and the initial baseline slope (range 0–50%, defaults **0**% and **0.1**%).
Larger values stop the expansion earlier (narrower peaks).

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
baseline there: peaks with such a boundary are fused (**F**), or keep their **S** or **R** type.

#### Manual Peak Filtering
After peak detection, the **Manual Peak Filtering** button opens the list of detected peaks, in which peaks can be
excluded from the later steps or included again. Excluded peaks are shown in gray on the chromatogram, and at least one
peak must remain. When the set of excluded peaks changes, the results of the later tabs (integration, deconvolution,
peak symmetry and the peak-based performance metrics) are cleared, because they were calculated for other peaks, and
the peak lists of tabs 7 and 8 are filled again with the peaks that are left. Tabs 6-8 stay locked until the
integration is applied again in tab **5. Integration**; column-specific metrics and the viscosity are kept.

---

#### References

Johnsen, L.G., Skov, T., Houlberg, U., Bro, R. (2013). 'An automated method for baseline correction, peak finding and peak grouping in chromatographic data', *Analyst* **138** (12), pp. 3502-3511. DOI: <https://doi.org/10.1039/C3AN36276K>.

Vaz, F.A.S., Neves, L.N.O., Marques, R., Sato, R.T., Oliveira, M.A.L. (2016). 'Chromophoreasy, an Excel-Based Program for Detection and Integration of Peaks from Chromatographic and Electromigration Techniques', *Journal of the Brazilian Chemical Society* **27** (10), pp. 1899-1911. DOI: <https://doi.org/10.5935/0103-5053.20160076>.

Waters Corporation (2017). *Empower Software Data Acquisition and Processing Theory Guide*, document 715005481 (Rev. A). Available at: <https://support.waters.com/KB_Inf/Empower_Breeze/WKB57375_Empower_3_-_How_to_acquire_and_process_data>.
