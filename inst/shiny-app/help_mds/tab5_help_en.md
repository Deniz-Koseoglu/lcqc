### Integration

This module is designed to calculate baselines for individual peaks and integrate their areas using the trapezoidal rule.
The workflow assesses peaks based on their resolution. First, baselines for fully-resolved peaks are calculated via the 
FastChrom algorithm (see Johnsen *et al.*, [2013](https://doi.org/10.1039/c3an36276k)). Common baselines for groups of 
unresolved peaks are also derived in the same manner.

**Determine critical width automatically** (enabled by default)
: The FastChrom algorithm uses a critical width: the minimum number of consecutive points where the signal lies below
the baseline that makes the baseline be fitted again (larger values give a less strict baseline correction). When the
checkbox is ticked, the smallest inflection-point width (in data points) of the detected peaks is used; otherwise the
**Critical Width** is entered manually (whole number from 1 to one fifth of the number of data points; default **5**). Keep the automatic value unless you have a reason to change it: a small manual value (such as 5, fewer points than lie between the inflection points of the peaks) lets the baseline follow the dips of the noise between peaks, which raises the areas of small peaks.

The **Basic** tab presents several methods for integration (**Integration Method**, default **Perpendicular Drop**), 
which are named in the Empower theory guide of Waters Corporation ([2017](https://support.waters.com/KB_Inf/Empower_Breeze/WKB57375_Empower_3_-_How_to_acquire_and_process_data));
the guide gives no skim criteria or construction details. The **Skim Ratio** follows Agilent Technologies (2016) and the
**Dyson Criterion** follows Dyson (1998).
Boundaries between each pair of unresolved peaks may be separated by a simple **Perpendicular Drop** baseline. 
Perpendicular Drop tends to increasingly distort peak areas with decreasing resolution. 
Alternatively, peaks boundaries are tested for suitability for one of three "skimmed" baseline approaches:
**Tangent Skim**, **Exponential Skim**, or **Gaussian Skim**. This is done by assessing a series of conditions:

1. Is the peak boundary classified as either fused or a shoulder?
2. Is at least one peak within the assessed pair a fused (or baseline-resolved) peak, i.e. not both shoulder or round peaks?

If either of these initial conditions are false, **no skim is attempted**. Otherwise, additional conditions are evaluated:

3. Is the earlier-occurring peak the parent peak or a child peak (decided based on the height of peak maxima; the
taller peak is the parent)? This determines whether to apply a **front** or a **tail** skim.

4. Is the apex of the child peak lower than the closest (along the x-axis) inflection point of the parent peak? 
If this condition is false, **Exponential or Gaussian** skimming are not attempted.

5. Is the *Skim-Valley ratio* (**child peak height over that of the inter-peak boundary/valley**) lower than the
**Skim Ratio** (Advanced tab, 0.001–50, default **10**)?

6. Is the height ratio of the parent peak to the child peak higher than the **Dyson Criterion** (Advanced tab,
0.001–100, default **10**)? As Dyson defines it, both heights are measured from the baseline. For a shoulder, whose apex
lies on the flank of the parent, this height includes the flank, so the ratio is low and shoulders are rarely skimmed. The ratio must exceed the
criterion: a child exactly one tenth as high as its parent is not skimmed at the default of 10.
If either of the conditions 5 and 6 is false, **skimming is not carried out**. An empty **Skim Ratio** or **Dyson
Criterion** box skips that test; the information below the plot then says so.

7. Is the outer boundary of the child peak higher than (or at the same height as) the inter-peak boundary, or a round
boundary? If true, tangent skimming is not possible.

A front skim is also not carried out on a peak whose other boundary is already a tail skim (both skims would take the
same child signal). Each pair of neighbouring peaks is judged on its own: with several riders on one parent, the second
rider is compared with the first rider (its neighbour), not with the parent.
These conditions also determine the identity of the parent and child peak as well as the appropriate skim type 
(front or tail) for each peak pair. Thus, if a boundary is determined to be suitable based on the above conditions, 
construction and optimization of a skimmed baseline of the selected type is attempted. Wherever a skim is not possible,
a Perpendicular Drop is used instead.

For front tangent skim off the parent peak, straight lines are drawn from the inter-peak boundary to each point 
between the beginning and the maximum of the child peak (which occurs earlier in this case). For a tail tangent skim, 
lines are instead drawn between the inter-peak boundary and each point between the maximum and end of the child peak 
(which is now the later-occurring peak). Lines that lie above the signal by more than **2%** of the child peak maximum
at any point are discarded. Among the rest, the line whose end-point (the tangent point) is closest to the outer boundary
of the child peak is selected; beyond the tangent point the skim follows the signal. The line is used if **<40%** of its
values between the inter-peak boundary and the tangent point are within **1%** of the corresponding chromatographic
signal value.
A tangent line lies above the falling flank of a symmetric (Gaussian) parent, so a child peak there loses area;
tangent and exponential skims suit child peaks on the tail of a tailing parent.

For **Exponential Skim**, the following equation is used to build an exponential curve extending from the inflection point 
of the parent peak closest to the inter-peak boundary towards either the start (for front skim) or end (for tail skim) 
of the child peak.

$$ H_{ex} = H_0\times e^{B\times(t_R-t_0)} $$

Where $H_{ex}$ is the exponential curve value, $H_0$ is the height (signal) at the inter-peak boundary (e.g. valley),
$B$ is the exponential growth/decay constant (positive or zero for **front** skim, negative or zero for **tail** skim),
and $t_R$ along with $t_0$ are retention times at $H_{ex}$ and the inter-peak boundary, respectively. The signal is
already corrected for the group baseline, so the curve needs no baseline slope or offset terms (and does not tilt with
detector drift). $B$ is fitted for the minimum sum of absolute differences between the curve and original
chromatographic signal **in the parent peak region** (spanning from the closest inflection point to the inter-peak
boundary): a range of values is searched and the best one is refined, so that the result depends only on this
difference and changes little with small changes of the data. If the lowest point of the curve from the inter-peak
boundary to the outer boundary of the child peak differs from zero by **1%** of the parent peak maximum or more, a
Perpendicular Drop is used instead; otherwise the curve (with negative values set to zero and values above the signal
set to the signal) is used as the skimmed baseline.

For **Gaussian Skim**, the following form of the Gaussian curve is used to construct a model of the parent peak.

$$ H_{gs} = H_p\times e^{-\left(\frac{t_R-t_0}{2\sigma}\right)^2} $$

Where $H_{gs}$ is the Gaussian curve value, $H_p$ is the parent peak maximum signal, $t_0$ is the corresponding retention
time, $t_R$ is the retention time at $H_{gs}$, and $\sigma$ is a width parameter equal to the standard deviation of the
Gaussian divided by $\sqrt{2}$ (its starting value comes from the distance between the parent peak apex and its
inflection point on the side of the child peak). $H_p$, $t_0$ and $\sigma$ are optimized (with the L-BFGS-B,
Nelder-Mead and CG algorithms; the best result is kept) until the sum of absolute differences between the resulting
curve and the parent peak is minimized. Only the part of the parent that the child does not reach is used: from the
parent apex towards the child up to the first point where an estimate of the child (a Gaussian with its height and
half-width) exceeds **1%** of the signal, and at least up to the parent's inflection point on the side of the child, so
that the rising edge of the child does not make the model too wide. The final curve is then constructed using
optimized parameters between the **parent** peak apex and the outer boundary of the **child** peak. 
The model is then checked for two conditions:

1. Is the lowest point of the Gaussian curve higher than **1%** of the parent peak maximum?
2. Are any points of the curve in the **child** peak region above the original signal (i.e. does the curve cross the chromatogram)?

If either of the above is true, the Gaussian curve is rejected, no further skim is attempted, and a Perpendicular Dropline 
is instead constructed. Otherwise, the Gaussian curve is truncated on the **parent** peak side where it rises above the
original chromatogram (at the parent inflection point at the latest), so that the skimmed baseline stays below the signal.
Because the Gaussian model is symmetric, it lies under the slowly falling side of a strongly tailing (or, for a front skim,
fronting) parent peak, so a child peak on that side receives too much area; the **Exponential Skim** is usually more
accurate there. To limit this, on the slow side of an asymmetric parent (whose half height lies more than 1.1 times as
far from the apex on the side of the child as on the other side), the model is fitted to the whole region from the
parent apex to the inter-peak boundary instead.

If no acceptable skim can be fitted for a pair of peaks (the tangent line, exponential or Gaussian curve fails the
checks above, or the fit stops with an error), a Perpendicular Drop is used for that pair, and the information below the
plot lists the pair by the retention times of its two apices.

Once all the baselines are constructed, the **Trapezoidal Rule** is used to integrate all peaks and calculate their 
peak areas ($PA$).

$$ PA = \sum{(x_{i+1}-x_i)\times(y_{i+1}+y_i)/2} $$

The areas of the peaks of a group always add up to the area between the signal and the group baseline, so a small peak
whose signal lies partly below the baseline (noise) can get a slightly negative area with Perpendicular Drop.

The **Results Table** classifies the integration type for each peak as **B** (baseline-resolved peak),
**PD** (Perpendicular Drop), **TS** (Tangent Skim), **ES** (Exponential Skim), or **GS** (Gaussian Skim). The type
follows from both boundaries of the peak: the skim type if either boundary is a skim (for the parent and the child
peak), otherwise **PD** if either boundary is a drop line.
The boundary integration types are **B** (baseline), **PD**, or a skim type made of the method letter
(**T**, **E** or **G**) followed by **F** (front skim) or **T** (tail skim), e.g. **ET** for an exponential tail skim.
These are LCQC's own codes: **TT** is a tangent tail skim, not the "tangent-to-tangent" peak label of Empower.
The **Peak Height** is measured above the group baseline: for a peak that is not skimmed, it is the **Peak height** of tab **4. Peak Detection**; for a skimmed child peak, its height and accurate apex
retention time are measured above its skim (like its area), and tab **8. Performance Metrics** uses them for the
Area-Height plate number. Only the points between the inflection points of the child are searched; if the highest of them lies at an
inflection point (the signal minus the skim still rises there, e.g. towards the valley of a shoulder), the apex retention
time is kept and the height is taken at it. The highest point is found by climbing from the child's apex; one that lies more than a quarter of the
inflection-point width away from it, or higher than the child's height above the group baseline, lies on the parent peak and is not used (the
height is then taken at the apex). The apex markers in the plot show the apex above the group baseline.

LCQC applies one integration method to every pair of peaks. Timed integration events (e.g. a skim only within a time
window), manually added or edited peaks, and negative peaks are not supported.

Peaks excluded with **Manual Peak Filtering** in tab **4. Peak Detection** are left out of the results. All peaks are
integrated together, so the other peaks keep the boundaries and baselines found with all peaks (excluding a neighbour in
a group of unresolved peaks does not change their areas); the excluded peaks are then removed from the table and the
plot. When the excluded peaks change, the integration results are cleared and the integration has to be applied again.

---

#### References

Agilent Technologies (2016). *Agilent OpenLAB CDS Data Analysis Reference Guide*, document M8410-90031. Available at: <https://www.agilent.com/cs/library/usermanuals/public/DataAnalysisReferenceGuide.pdf>.

Dyson, N. (1998). *Chromatographic Integration Methods*, The Royal Society of Chemistry (RSC Chromatography Monographs series), Herefordshire, United Kingdom.

Johnsen, L.G., Skov, T., Houlberg, U., Bro, R. (2013). 'An automated method for baseline correction, peak finding and peak grouping in chromatographic data', *Analyst* **138** (12), pp. 3502-3511. DOI: <https://doi.org/10.1039/C3AN36276K>.

Waters Corporation (2017). *Empower Software Data Acquisition and Processing Theory Guide*, document 715005481 (Rev. A). Available at: <https://support.waters.com/KB_Inf/Empower_Breeze/WKB57375_Empower_3_-_How_to_acquire_and_process_data>.
