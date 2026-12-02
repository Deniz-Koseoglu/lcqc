### Peak Symmetry

Calculates common asymmetry metrics for chromatographic data including the United States Pharmacopoeia (USP)/European
Pharmacopoeia (EP) **Tailing Factor** ($T_f$), and the **Asymmetry Factor** ($A_s$). Additionally, the 
**Total Peak Analysis (TPA)** workflow proposed by Wahab *et al.* ([2017](https://doi.org/10.1016/j.chroma.2017.06.031)) 
is also implemented for **baseline-resolved** peaks.

The **Basic** tab presents the user with a choice of **Modelling Method** (one or more of the methods below, or
**All Available**), including:

**Asymmetry Factor $A_s$**
: Calculated as the ratio between peak half-widths at 10% peak height on the **trailing** ($B_{10}$) and **leading** 
($A_{10}$) edges of the peak. Thus, values **greater than 1** indicate tailing, values less than one indicate fronting,
and a value of exactly 1 is characteristic of a perfectly symmetrical peak.

$$ A_s = B_{10}/A_{10} $$

**USP Tailing Factor $T_f$**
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
so that the top of the Gaussian model is either equal to or enclosed by the actual chromatographic peak. Finally, absolute and relative (%) residuals are
calculated separately for the leading and trailing edges of the peak, providing separate quantitative measures of the degree of peak fronting
and tailing. TPA is offered **only for baseline-resolved peaks**; other selected peaks receive $A_s$/$T_f$ values only. A peak that
cannot be modelled (no measurable width at 85% or at 60% of its height) is skipped, and a notice lists the skipped peaks. Each peak is also assessed for
its suitability for TPA based on residual sums to the left and right of the peak apex. The Gaussian model is supposed to be completely enclosed
by the original chromatographic peak, but this is seldom the case, resulting in negative residuals where the model is outside the retention time
boundaries of the peak. If **>50%** of residuals are found to be negative on either side of the peak, it is considered to be unsuitable
for TPA. The **Modelled Peaks Plot** output tab (shown only when TPA is selected) displays the TPA plot of each modelled peak.
<br></br>
#### Other basic options 
**Optimization Method**
: Specifies the method to use for iterative optimization of the Gaussian model. Only relevant to **Total Peak Analysis (TPA)**. Available
methods include **Non-Linear Programming** (default) and **Nelder-Mead**.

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
manually as a number of data points (**Critical Width**, from 1 to one fifth of the number of chromatogram points).

**Show widths**
: The algorithm calculates widths and half-widths at specific points along the peak. This switch (off by default) toggles their inclusion
in the **Results Table**.

---

#### References

Wahab, M.F., Patel, D.C., Armstrong, D.W. (2017). 'Total Peak Shape Analysis: Detection and Quantitation of Concurrent Fronting, Tailing, and Their Effect on Asymmetry Measurements', *Journal of Chromatography A* **1509**, pp. 163-170. DOI: <https://doi.org/10.1016/j.chroma.2017.06.031>.
