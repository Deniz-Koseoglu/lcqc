### Smoothing

This module is designed for signal as well as first and second derivative smoothing after baseline correction 
is carried out (if at all). The **Basic** tab includes two drop-down lists:

* **Signal Smoothing Method**: **None** (no smoothing), **Rectangular**, **Triangular** (the default), or one of the two
  Savitzky-Golay filters (**Quadratic** or **Quartic**). It is applied to the baseline-corrected signal from tab 2.
* **Derivative Smoothing Method**: **None**, **Rectangular** or **Triangular** (the default). It is used for the first
  and second derivatives of the signal, which peak detection (tab 4) and the automatic estimation of smoothing points
  and passes rely on. Savitzky-Golay filters are not available for derivatives.

Peak detection (tab 4) uses exactly these choices: with **None** for the signal, peaks are detected on the unsmoothed
signal, while the derivatives are still smoothed with the derivative method chosen here.

True to its name, **Rectangular** smoothing is a simple *rectangular boxcar* algorithm, which replaces 
each point with the mean of several neighboring points. For example, for a 3-point smooth:

$$S_j=\frac{Y_{j-1}+Y_j+Y_{j+1}}{3}$$

**Triangular** smoothing implements a more complex weighted algorithm. For example, a 5-point smooth becomes:

$$S_j=\frac{Y_{j-2}+2Y_{j-1}+3Y_j+2Y_{j+1}+Y_{j+2}}{9}$$

With these two methods, a few points at each end of the chromatogram (half the window width per pass) are left without
a smoothed value.

Finally, the Savitzky-Golay (Savitzky & Golay, [1964](https://doi.org/10.1021/ac60214a047)) smoothing methods, 
also known as digital smoothing polynomial filters, fit a **quadratic** or **quartic** polynomial by least squares to
each window of points, which amounts to a weighted moving average. For the same number of points, the quartic filter
preserves the height and width of narrow peaks better, but removes less noise.

Click **Apply Smoothing** (or **Skip** when the signal method is **None**) to run the step; the button is available in
both tabs. The plot then shows the **Original Signal**, the **Corrected Signal** (after baseline correction) and the
**Smoothed Signal**, and the **Peak Detection** tab (tab 4) is unlocked. Peak detection uses the smoothing settings
applied with this button (a setting changed afterwards takes effect only once smoothing is applied again). Applying
different smoothing clears the results of peak detection and the later tabs, which then have to be run again.
<br></br>
### Advanced options

The **Advanced** tab shows the current signal and derivative smoothing methods. By default, the number of smoothing
points and passes is determined automatically (**Automatically Estimate Smoothing Points and Passes**), using an
iterative algorithm developed for LCQC that is based on the average peak width; a best-guess number of points and
passes must be provided to begin optimization (**Starting Points for Auto-Smoothing**, default 7, and **Starting Passes
for Auto-Smoothing**, default 1). If no clear, well-shaped peak is found for this estimate, nothing is smoothed and a
message asks you to switch the automatic estimation off and enter the points and passes yourself. Only clear peaks are used for this estimate (maxima that rise well above the noise), not the noise wiggles
themselves, so wide peaks get a correspondingly wider smoothing window. The widths are also checked at a twice wider trial smoothing: when they still grow strongly (more than 2.5 times, allowing for the broadening by the smoothing itself), they were set by noise wiggles on the tops of wide or densely sampled peaks, and the wider smoothing is used.

When automatic estimation is switched off, the number of smoothing **Points** (the window width) and **Passes** (how
many times the filter is applied) are set directly (defaults 3 and 3). The window must be an odd number of at least 3
points (an even number is increased by one) and may not exceed half the number of data points of the chromatogram;
from 1 to 10 passes are allowed. A value outside its range is marked and **Apply Smoothing** stays disabled until it
is corrected.

---

#### References

Savitzky, A., Golay, M.J.E. (1964). 'Smoothing and Differentiation of Data by Simplified Least Squares Procedures', *Analytical Chemistry* **36** (8), pp. 1627-1639. DOI: <https://doi.org/10.1021/ac60214a047>.
