### Theoretical Plates

This module calculates the theoretical plate number $N$, **Height Equivalent to a Theoretical Plate ($HETP$)**,
reduced plate height $h$, and separation impedance $E$ using various methods such as the **half-height width** of the harmonized
**USP/EP/JP** (**USP**), the **tangent width** of the USP before 2022 (**TAN**), **5-sigma** (**S5**), Area-Height (**AH**),
**Exponentially-Modified Gaussian** (**EMG**) and **statistical moments** (**MOM**), with an optional correction for the instrument
and the gradient peak capacity (see below).

The number of theoretical plates $N$ is a widely-used column performance index where a higher number of theoretical plates
represents better column efficiency. Several methods of calculation are implemented in LCQC.

The **USP** method is the plate number of the harmonized chromatography chapters of the United States, European and Japanese
Pharmacopoeias (USP <621>, Ph. Eur. 2.2.46 and JP 2.00, official since December 2022). It uses the peak width at half height
($W_{50}$) and the retention time $t_R$, with the coefficient **5.54** as the pharmacopoeias give it (the exact Gaussian value is
$8\ln 2 = 5.545$). It is the same as the European Pharmacopoeia (EP) plate number, and the "USP plate count" of current
chromatography data systems.

$$ N_{USP} = 5.54(t_R/W_{50})^2 $$

The **Tangent (TAN)** method is the plate number of the USP **before 2022** (the "USP plate count" of older chromatography data
systems, and the **USP** method of LCQC up to version 1.1). It uses the **tangent width** $W_{tan}$: tangents are
drawn through the two **inflection points** of the peak (the steepest points of its rising and falling sides), and $W_{tan}$
is the distance between the points where they meet the peak's baseline (the straight start-end line of a baseline-resolved
peak, or the common baseline of a group of fused peaks).

$$ N_{TAN} = 16(t_R/W_{tan})^2 $$

A peak without an inflection point on one side (for example a shoulder riding on the flank of a larger peak), or whose
tangents do not meet the baseline, has no tangent width: its $N_{TAN}$ is left empty (NA), and the information below the
results names the peak and the reason.

The **Full Width (FW)** method uses the same equation with the peak width $W_b$ at **13.4% peak height**, where a perfect
Gaussian peak is exactly as wide as its tangent width ($4\sigma$). **This holds only for Gaussian peaks**: a tailing peak is
wider at 13.4% height than its tangent width, so $N_{FW}$ is lower than the tangent value (for an exponentially-modified Gaussian
peak by about 10% when its exponential time constant equals its standard deviation, and by about 27% when it is twice as
large). To compare with the tangent plate count of older chromatography software, use **TAN**.

$$ N_{FW} = 16(t_R/W_b)^2 $$

The **5-sigma (S5)** method utilises the fact that a perfectly Gaussian peak is exactly 5-sigma (i.e. 5 standard deviations)
wide at a **4.4% height** (Bidlingmeyer & Warren Jr., [1984](https://www.doi.org/10.1021/ac00278a002); 
Villalon, [2023](https://doi.org/10.1021/acs.jchemed.2c00588)) and uses the 5-sigma measure to determine width.
This helps cope with tailing often encountered in chromatography, which distorts the peak from its Gaussian shape.

$$ N_{5\sigma} = 25(t_R/W_{5\sigma})^2 $$


An alternative equation uses the theoretical Gaussian inflection point width at ca. **60.7%** peak height.

$$ N_{inf} = 4(t_R/w_{60.7})^2 $$

True to its name, the **Area-Height (AH)** method utilizes peak area $A$ and height $H$ to calculate $N$.

$$ N_{AH} = 2\pi(t_RH/A)^2 $$

All of the above methods are based on a true Gaussian peak shape, which is almost never encountered in practical chromatography.
Tailing and (less prevalent) fronting phenomena distort the peak shape and cause errors in calculation. A simple equation that
results in "approximately accurate" (Meyer, [2010](https://www.doi.org/10.1002/0470032677))
values of $N$ and based on the Exponentially-Modified Gaussian (EMG) model
was proposed by Foley & Dorsey ([1983](https://www.doi.org/10.1021/ac00255a033)).
The equation uses the peak width ($W_{10}$) and half-widths at 10% height
($b$ and $a$ for trailing and leading width, respectively). The number of theoretical plates obtained via this equation
is usually lower than that from other methods.

$$ N_{EMG} = (41.7(t_R/W_{10})^2)/(b/a + 1.25) $$

Also calculated is the plate height, also known as **Height Equivalent to a Theoretical Plate (HETP)**: the distance in mm (or µm)
over which chromatographic equilibrium is achieved. This is simply related to $N$ and column length $L$ by:

$$ HETP = L/N $$

From HETP, the reduced plate height $h$ may also be calculated provided the average particle size of the stationary phase
$d_p$ (in µm) is known; $h$ is a dimensionless parameter and may be used to compare columns of different length
and particle size more easily. Values of $h$ should be in range of **2 to 5 (lower is better)**. For example, at a value
of 3, complete chromatographic equilibrium is obtained over 3 layers of stationary phase (Meyer, [2010](https://www.doi.org/10.1002/0470032677)).

$$ h = HETP/d_p $$

Finally, Separation Impedance $E$ is a measure of column "quality" (efficiency) that incorporates back pressure ($\Delta p$),
number of theoretical plates, dynamic viscosity of the mobile phase ($\eta$, in mPas), and breakthrough time.
$E$ is dimensionless and **lower values are better**: very well-packed columns reach about **2000**, while values far
above **10000** indicate a poor column (Meyer, [2010](https://www.doi.org/10.1002/0470032677)).
In LCQC, $E$ may either be calculated separately for each individual value of $N$ (much like $HETP$ and $h$)
when **Impedance Calculation Method** includes the option **Individual**. In this case, the following equation is used:

$$ E = (\Delta p t_0)/(N^2\eta) $$

Additionally, a universal equation independent of $N$ may be used when the method is set to **Universal** (default).

$$ E = (10^8/5.54^2)\times(\Delta p t_0/\eta)\times(W_{50}/t_R)^4 $$

The dead time $t_0$ (set in this tab as a peak or in minutes, greater than zero; by default the first peak) must come
before every peak that is used. If a peak elutes earlier, a message says so: choose an earlier dead time, or exclude the earlier peaks
with **Manual Peak Filtering** in tab **4. Peak Detection**. When the dead time is set as a peak, the label next to the
box shows the dead time that the calculation uses, to 3 decimals: the time of the top of that peak as it is fitted
between the data points, which can differ slightly from the retention time in the peak table. The **AH** method uses
the peak areas from tab **5. Integration**, which must belong to the same peaks: when the peaks excluded with Manual
Peak Filtering change, the integration and the results of this tab are cleared, and the integration has to be applied
again; plate numbers calculated with **AH** are also cleared when the integration is applied again (e.g. with another
method). Excluded peaks are left out of the results; the plate numbers of the other peaks are calculated with the
boundaries and baselines found with all peaks, so excluding a neighbour does not change them. A peak whose area is zero or missing gets no **AH** value. More generally, a plate number that would be zero or
infinite (a degenerate peak, e.g. with zero height or width) is reported as **NA**, as are the $HETP$, $h$ and $E$ values derived from it.

#### Statistical moments (MOM)

The **Statistical Moments (MOM)** method makes no assumption about the peak shape. It uses the centroid $M_1$ (the first
moment) and the variance $M_2$ (the second central moment) of the baseline-corrected peak between its start and end
(for fused peaks, between its drop lines):

$$ N_{MOM} = M_1^2/M_2 $$

A tailing peak therefore gets its true, lower plate number, where the half-height methods overestimate it. Moments are
sensitive to noise and to where a peak is cut off: use them on well-resolved peaks with a good signal-to-noise ratio.
MOM is chosen by name; it is not part of **All**, and can be chosen together with it.

#### Correction for the instrument's band broadening (Nc)

The injector, the tubing and the detector cell broaden every peak. For short, narrow-bore columns packed with small
particles, whose peaks are only a few µL wide, the measured plate number can be 20-50% below the column's own. Variances
add, so the column's own plate number is found by subtracting the instrument's variance $\sigma^2_{ec}$ from each peak's
variance, and the instrument's delay $t_{ec} = V_{ec}/F$ from its retention time ($F$ is the flow rate):

$$ N_c = (t_R - t_{ec})^2/(t_R^2/N - \sigma^2_{ec}) $$

The corrected plate numbers are added as **Nc** for every method chosen (exact for MOM, an approximation for the
width-based methods). When the instrument makes up 90% or more of a peak's variance, the peak gets **NA**: the
difference is then mostly noise.

To measure the instrument, replace the column with a zero-dead-volume union and inject a small unretained probe
(e.g. uracil) at the flow rate, injection volume and detector settings of the column test. Load that run, detect its
peak, enter its flow rate under **Additional Performance Metrics**, then click **Measure from this chromatogram**: the
**Extra-Column Volume (µL)** and **Extra-Column Variance (µL²)** are filled from the moments of the peak. Measure again
after changing the tubing, the detector cell or the flow rate.

The two values belong to the instrument, not to the method: they are saved with an analysis, but never stored in a
method version, and applying a method keeps the values of this PC. A batch uses the values the database holds for
the batch's instrument, else those in this tab. With a specification on a corrected plate number (e.g. *Plates N,
instrument-corrected (USP)*), the certificate shows the corrected value.

With a database, the values can be kept per instrument: **Save to an instrument...** saves the two values of this tab,
with the flow rate and the date of the measurement, to an instrument of the database (the instrument of the loaded file
is preselected, and the values it replaces are shown), and **From an instrument...** fills them from those saved for an
instrument. The **Registers** page of the database shows and edits them too, and the instrument's history keeps every
change. The variance is kept in volume units (µL²), so it also holds at other flow rates.

#### Peak capacity (gradient tests)

For a gradient test, enter the **Gradient Time (min)**. The peak capacity, the number of peaks that fit into the
gradient side by side at unit resolution, is then calculated from the mean $4\sigma$ width $\bar{w}$ of the reported
peaks ($4\sigma = 1.699\,W_{50}$, from the width at half height):

$$ n_c = 1 + t_g/\bar{w} $$

It is shown in the summary information and saved with the analysis as *Peak capacity (gradient)*, so a specification,
a trend or a certificate can use it. Leave the field blank for an isocratic test.

---

#### References

Bidlingmeyer, B.A., Warren, F.V.Jr. (1984). 'Column Efficiency Measurement', *Analytical Chemistry* **56** (14), pp. 1583A-1596A. DOI: <https://doi.org/10.1021/ac00278a002>.

Foley, J.P., Dorsey, J.G. (1983). 'Equations for calculation of chromatographic figures of merit for ideal and skewed peaks', *Analytical Chemistry* **55** (4), pp. 730-737. DOI: <https://doi.org/10.1021/ac00255a033>.

Gritti, F., Guiochon, G. (2011). 'Accurate measurements of peak variances: importance of this accuracy in the determination of the true corrected plate heights of chromatographic columns', *Journal of Chromatography A* **1218**, pp. 4452-4461.

Meyer, V.R. (2010). *Practical High-Performance Liquid Chromatography*, 5th Edition, John Wiley & Sons. DOI: <https://doi.org/10.1002/0470032677>.

Neue, U.D. (2005). 'Theory of peak capacity in gradient elution', *Journal of Chromatography A* **1079**, pp. 153-161. DOI: <https://doi.org/10.1016/j.chroma.2005.03.008>.

Villalon, G.C. (2023). 'Characterization of Chromatographic Peaks with Excel', *Journal of Chemical Education* **100**, pp. 928-932. DOI: <https://doi.org/10.1021/acs.jchemed.2c00588>.

