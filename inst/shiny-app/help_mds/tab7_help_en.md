### Peak Symmetry

Calculates common asymmetry metrics for chromatographic data including the United States Pharmacopoeia (USP)/European
Pharmacopoeia (EP) **Tailing Factor** ($T_f$), and the **Asymmetry Factor** ($A_s$). Additionally, the 
**Total Peak Analysis (TPA)** workflow proposed by Wahab *et al.* ([2017](https://doi.org/10.1016/j.chroma.2017.06.031)) 
is also implemented for **baseline-resolved** peaks.

The **Basic** tab presents the user with a choice of **Modelling Method** (one or more of the methods below, or
**All Available**), including:

**Asymmetry Factor $A_s$ (10%)**
: Calculated as the ratio between peak half-widths at 10% peak height on the **trailing** ($B_{10}$) and **leading** 
($A_{10}$) edges of the peak. Thus, values **greater than 1** indicate tailing, values less than one indicate fronting,
and a value of exactly 1 is characteristic of a perfectly symmetrical peak.

$$ A_s = B_{10}/A_{10} $$

**Symmetry (Tailing) Factor $T_f$ (5%)**: the symmetry factor of USP <621> and Ph. Eur. 2.2.46 (which call it $A_S$)
: Another common metric which uses half-widths at **5% peak height** (i.e. the peak width at 5% height, $W_{0.05} = A_5+B_5$,
divided by twice the leading half-width).

$$ T_f = \frac{(A_5+B_5)}{2A_5} $$

For a degenerate peak (e.g. one whose apex lies at its start or end, so that a half-width is zero or cannot be measured),
$A_s$ and $T_f$ are reported as **NA** instead of an infinite value.

**Total Peak Analysis (TPA)**
: Irrespective of whether $T_f$ or $A_s$ is used, acceptance criteria outlined in various pharmacopoeias list a range of **0.8-1.8**
as acceptable. In practice, values of **0.9-1.2** are routinely achieved and desirable for typical test analytes.
Both $T_f$ and $A_s$ provide information only about the **relative** amount of tailing or fronting, but fail to accommodate cases
where both are present. For example, a widened peak with both tailing and fronting (a so-called *Eiffel Tower* effect) may have $T_f$
and $A_s$ values close to 1 despite being heavily distorted from a Gaussian profile. In order to provide separate measures of the absolute
and relative contributions of tailing and fronting to the total peak shape, as well as to effectively visualize the results, this module
also implements the **Total Peak Analysis (TPA)** workflow developed by Wahab *et al.* ([2017](https://doi.org/10.1016/j.chroma.2017.06.031)) 
as a simple visual and quantitative assessment tool. First, the Gaussian standard deviation $\sigma$ is estimated from a peak (with a maximum signal **normalized to unity**) using
the peak width $W_H$ at a fraction $H$ of the peak height (LCQC uses $H = 0.85$, i.e. 85% of the peak height):

$$ \sigma = W_H/(2\sqrt{2\ln(1/H)}) $$

The estimation of $\sigma$ takes advantage of the fact that the tops of chromatographic peaks (after **80-85%** peak height) usually follow a
Gaussian distribution closely even for heavily-distorted peaks. Thus, a Gaussian model is constructed using the estimated $\sigma$,
a peak maximum equal to 1, and the actual peak retention time. A constrained optimizer (see **Optimization Method**) then refines $\sigma$
so that the top of the Gaussian model is either equal to or enclosed by the actual chromatographic peak. If no data point
lies between 80% and 90% of the peak height (peaks with very few data points), there is nothing to refine $\sigma$ with; $\sigma$ is then
calculated in the same way from the peak width at 60% of the peak height, which few data points measure more accurately. Finally, absolute and relative (%) residuals are
calculated separately for the leading and trailing edges of the peak, providing separate quantitative measures of the degree of peak fronting
and tailing. TPA is offered **only for baseline-resolved peaks**; other selected peaks receive $A_s$/$T_f$ values only. A peak that
cannot be modelled (no measurable width at 85% or at 60% of its height) is skipped, and a notice lists the skipped peaks. Each peak is also assessed for
its suitability for TPA based on residual sums to the left and right of the peak apex. The Gaussian model is supposed to be completely enclosed
by the original chromatographic peak, but this is seldom the case, resulting in negative residuals where the model lies above the peak.
A peak is considered to be unsuitable for TPA (✖ in the results table) if, on either side of the apex, **>50%** of the residuals are negative,
their sum is negative, **and** the model lies above the peak by more than **8%** of the model's own area on that side. The 8% tolerance keeps
rounding errors and baseline noise from making well-shaped peaks unsuitable: for a peak that matches the model, the residuals are tiny and
about half of them are negative by chance. With it, Gaussian peaks and peaks with mild tailing or fronting ($A_s$ of about 0.67-1.5) are suitable.
Peaks that are clearly steeper than the model on one side (stronger tailing or fronting; both sides are treated alike), flat-topped peaks
and peaks with two maxima of similar height are unsuitable. A model that misses the apex can make a peak unsuitable too: noise on the peak top
shifts the apex the model is centred on, so peaks near the limit ($A_s$ of about 1.3-1.5, or about 0.67-0.77)
can come out unsuitable even at ordinary noise levels (S/N of several hundred, as for a QC standard), and so can noisier peaks and peaks
with very few data points across them.
Co-eluting shoulders (up to about 20% of the peak height) usually leave the model inside the peak and do not make it unsuitable;
they show up in the fronting and tailing residuals instead. The **Modelled Peaks Plot** output tab (shown only when TPA is selected) displays the TPA plot of each modelled peak.
<br></br>
#### Other basic options 
**Optimization Method**
: Specifies the method to use for iterative optimization of the Gaussian model. Only relevant to **Total Peak Analysis (TPA)**. Available
methods include **Non-Linear Programming** (default; keeps the model inside the peak) and **Quasi-Newton (L-BFGS-B)** (without that constraint).

**Peaks**
: Lists the indices of the peaks to be processed (read-only). After each new peak detection, and whenever the peaks excluded with
Manual Peak Filtering in tab 4 change, the list is filled with the baseline-resolved peaks that are not excluded, and
the earlier results of this tab are cleared. The peaks can be changed with **Visual Select** (interactive peak selection);
**Include all resolved peaks** restores the list of all baseline-resolved peaks that are not excluded.
<br></br>
#### Advanced options
Additional options are available in the **Advanced** tab.

**Determine critical width automatically**
: A checkbox (on by default) specifying whether the critical width parameter used for the FastChrom baseline under the peaks
should be estimated automatically (from the narrowest distance between the inflection points of a detected peak), or specified
manually as a number of data points (**Critical Width**, from 1 to one fifth of the number of chromatogram points). Keep the automatic value unless you have a reason to change it: a small manual value (such as 5, fewer points than lie between the inflection points of the peaks) lets the baseline follow the dips of the noise between peaks.

**Show widths**
: The algorithm calculates widths and half-widths at specific points along the peak. This switch (off by default) toggles their inclusion
in the **Results Table**.

---

#### References

Wahab, M.F., Patel, D.C., Armstrong, D.W. (2017). 'Total Peak Shape Analysis: Detection and Quantitation of Concurrent Fronting, Tailing, and Their Effect on Asymmetry Measurements', *Journal of Chromatography A* **1509**, pp. 163-170. DOI: <https://doi.org/10.1016/j.chroma.2017.06.031>.
