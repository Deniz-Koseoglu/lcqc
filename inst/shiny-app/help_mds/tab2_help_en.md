### Baseline Correction

This module carries out baseline correction on the imported chromatogram using various algorithms. The **Basics** tab
houses the **Baseline Correction Method** drop-down list for selecting between various correction methods:

**Iterative Asymmetric Least Squares (ALS)**
: Iterative convergence based on weighted Eilers (i.e. Whittaker-Henderson) smoothing with a finite difference
penalty of order 2 (Eilers, [2003](https://doi.org/10.1021/ac034173t)). At each iteration, points above the current
baseline receive the weight **p** and points below it the weight 1 − **p**, so that a small **p** keeps the baseline
under the peaks. For detailed explanation and examples see, for example, Peng *et al.*
([2010](https://www.doi.org/10.1016/j.aca.2010.08.033)).

**Chang's Method**
: A robust algorithm for signal-dense chromatograms and spectra developed by Chang *et al.* ([2007](https://doi.org/10.1016/j.jmr.2007.05.008)).
The signal is high-pass filtered and divided into segments; the noise level is estimated from the segments with the
lowest standard deviation, points exceeding twice this level (and a window around them) are treated as signal, and the
baseline is interpolated through the remaining points.

**Iterative Smoothing Splines with Root Error Adjustment (ISREA)**
: Uses smoothing splines to estimate the baseline (Xu *et al.*, [2021](https://www.doi.org/10.1177/0003702820955245)).

**Modified Polynomial Fit (ModPolyFit)**
: Iterative baseline correction algorithm based on automated polynomial fitting developed by 
Lieber & Mahadevan-Jansen ([2003](https://www.doi.org/10.1366/000370203322554518)).

Baseline correction can also be skipped entirely by selecting **None** (the default).

Click **Calculate Baseline** (or **Skip** when **None** is selected) to run the step; the button is available in both
tabs. The plot then shows the **Original Signal**, the **Baseline** and the **Corrected Signal** (original minus
baseline), and the **Smoothing** tab (tab 3) is unlocked. Change the settings and click the button again to recalculate.
Peak detection (tab 4) uses the baseline correction calculated here, with the settings it was calculated with (including
**Remove Negatives**); a setting changed afterwards takes effect only once the baseline is calculated again. Calculating
a different baseline clears the results of smoothing, peak detection and the later tabs, which then have to be run again.
<br></br>
#### Advanced options

The **Advanced** tab shows the **Current Method:** and changes contextually based on the selected correction method,
with various method-specific options (default values in brackets):

1. **ALS** options include the smoothing strength (**Lambda**, 6), entered as an exponent: the second derivative
penalty used is 10<sup>Lambda</sup>, so higher values give a stiffer, smoother baseline (range 0-12). Further options are the
weight of positive residuals (**p**, 0.001; range 0.001-0.999; LCQC does not detect negative peaks, see the Peak Detection help), the error
tolerance required to reach convergence (**Precision**, 1e-8; range 1e-12 to 1), and the maximum number of iterations
(**Max Iterations**, 50; range 1-10000).

2. **Chang's Method** options include the position of the baseline relative to the noise component (**Threshold**, 0.5;
range 0-1: 0.5 places the baseline in the middle of the noise, lower values move it down and higher values up, by up to
twice the noise standard deviation), the high-pass filter parameter (**Alpha**, 0.95; range 0-1), the fraction of
low-intensity segments of the filtered signal that are assumed to be baseline (**Baseline Fraction**, 0.2; range
0.01-1), the number of segments to divide the filtered signal into (**Segments**, 100), the signal window size in
points (**Signal Window**, 10; an odd value is raised to the next even number), and the method used for baseline
fitting (**Fit Method**: **Linear** interpolation, the default, or the much slower **Cubic** smoothing spline).
**Segments** may range from 2, and **Signal Window** from 1, up to one tenth of the number of data points of the
chromatogram.

3. **ISREA** options include the convergence criterion (**Eta**, 10; range **0.1** to **10**; lower values need more
iterations) and the maximum number of iterations (**Max Iterations**, 100; range 1-10000).

4. **ModPolyFit** options include the degree of polynomial fit (**Degree**, 4; range 1-12), the precision required for
convergence (**Precision**, 0.001; range 1e-8 to 1), and the maximum number of iterations (**Max Iterations**, 100;
range 1-10000).

All methods also include the option to remove negative values from the corrected signal (**Remove Negatives**, on by
default): wherever the calculated baseline lies above the original signal, it is lowered to the signal, so that the
baseline never exceeds the original signal and the corrected signal is never negative.

Each value is checked as you type: a value outside its range, or an empty box, is marked and **Calculate Baseline**
stays disabled until it is corrected.

---

#### References

Chang, D., Banack, C.D., Shah, S.L. (2007). 'Robust baseline correction algorithm for signal dense NMR spectra', *Journal of Magnetic Resonance* **187**, pp. 288-292. DOI: <https://doi.org/10.1016/j.jmr.2007.05.008>.

Eilers, P.H.C. (2003). 'A perfect smoother', *Analytical Chemistry* **75**, pp. 3631-3636. DOI: <https://doi.org/10.1021/ac034173t>.

Lieber, C.A., Mahadevan-Jansen, A. (2003). 'Automated Method for Subtraction of Fluorescence from Biological Raman Spectra', *Applied Spectroscopy* **57** (11), pp. 1363-1367. DOI: <https://doi.org/10.1366/000370203322554518>.

Peng, J., Peng, S., Jiang, A., Wei, J., Li, C., Tan, J. (2010). 'Asymmetric Least Squares for Multiple Spectra Baseline Correction', *Analytica Chimica Acta* **683** (1), pp. 63-68. DOI: <https://doi.org/10.1016/j.aca.2010.08.033>.

Xu, Y., Du, P., Senger, R., Robertson, J., Pirkle, J.L. (2021). 'ISREA: An Efficient Peak-Preserving Baseline Correction Algorithm for Raman Spectra', *Applied Spectroscopy* **75** (1), pp. 34-45. DOI: <https://doi.org/10.1177/0003702820955245>.
