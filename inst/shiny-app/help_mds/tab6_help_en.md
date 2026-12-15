### Deconvolution

This module implements **Iterative Curve Fitting (ICF)** for modeling of chromatographic peaks. ICF fits several Gaussian 
and modified Gaussian models to either a single or a group of chromatographic peaks and minimizes the error of the
resulting model (see below) through iterative optimization. Thus, a model that resembles 
actual chromatographic signal as closely as possible within the constraints of the chosen model is obtained. ICF is 
especially useful as a peak deconvolution method for moderately or even completely fused peaks.

The options included are described below.
<br></br>
#### Deconvolution Method
The workflow currently implements **4 popular ICF models** and offers active selection of the most appropriate model 
for each examined peak or a group of up to **5 fused peaks**. One or more models can be selected; **All Available**
(the default) fits all four models. Groups of more than 5 peaks are not modelled: their peaks are integrated as they are
(model type *none*), and a message lists these peaks. The available models are described below.

**Simple Gaussian**
: The simplest model based on the following equation (Nikitas *et al.*, [2001](https://doi.org/10.1016/S0021-9673(01)00524-6)):

$$ H_{GS} = H_m\times e^{-((t_R-t_m)/2\sigma)^2} $$ 

Where $H_m$ and $t_m$ are the signal and retention time at peak maximum, respectively, $t_R$ is the current retention time,
and $\sigma$ is the width parameter of the curve, whose starting value is half of the peak width at inflection points
(in this form of the equation, the standard deviation of the curve is $\sqrt{2}\sigma$).
The Gaussian model thus has only 3 parameters that require optimization and is therefore computationally cheap, 
but **cannot accommodate fronting or tailing** phenomena often observed in chromatographic data.

**Exponentially Modified Gaussian (EMG)**
: The EMG model (e.g. Li, [1995](https://www.doi.org/10.1093/chromsci/33.10.568); 
Nikitas *et al.*, [2001](https://doi.org/10.1016/S0021-9673(01)00524-6); 
Caballero *et al.*, [2002](https://doi.org/10.1016/S0021-9673(02)00194-2); 
Kalambet *et al.*, [2011](https://doi.org/10.1002/cem.1343)) is the convolution of a Gaussian with an exponential decay
function and is by far the most popular approach to modeling chromatographic peaks with tailing and fronting.
The standard EMG is used:

$$ H_{EMG} = \frac{A}{\tau}\times e^{0.5\times(\sigma/\tau)^2 - (t_R-t_0)/\tau}\times\Phi\left(\frac{t_R-t_0}{\sigma} - \frac{\sigma}{\tau}\right) $$

Where $\Phi$ is the cumulative standard normal distribution function. It is sometimes also written as (Li, [1997](https://www.doi.org/10.1021/ac970481d)):

$$ H_{EMG} = \frac{A}{2\tau}\times e^{\sigma^2/(2\tau^2) + (t_0-t_R)/\tau}\times\left(1+erf\left(\frac{t_R-t_0}{\sqrt{2}\sigma} - \frac{\sigma}{\sqrt{2}\tau}\right)\right) $$ 

Where new parameters $A$ and $\tau$ are, respectively, the peak area and the exponential time constant, and $t_0$ and
$\sigma$ are the centre and standard deviation of the Gaussian component. $\tau$ is positive for tailing peaks; a
negative $\tau$ gives the mirrored curve of a **fronting** peak. The fit starts from $\tau = \sigma$. The EMG model takes
longer than GS or EGH to compute.

**Exponential-Gaussian Hybrid**
: The EGH model (Lan & Jorgenson, [2001](https://doi.org/10.1016/S0021-9673(01)00594-5); 
Li, [2002](https://doi.org/10.1016/S0021-9673(02)00090-0)) is a simplified empirical equation that also accommodates 
fronting and tailing peaks by including a truncated exponential component into the equation:

$$ H_{egh} = H_m\times e^{-(t_{R2}-t_0)^2/(2\sigma^2 + \tau\times(t_{R2}-t_0))} $$

Where $t_{R2}$ are those retention times where $(2\sigma^2 + \tau\times(t_R-t_0)) > 0$ (elsewhere the curve is zero).
EGH **converges significantly faster** than EMG, but somewhat lacks flexibility for modeling fronting peaks.

**Empirically Transformed Gaussian**
: Finally, the ETG model (Li, [1995](https://www.doi.org/10.1093/chromsci/33.10.568), 
[1997](https://www.doi.org/10.1021/ac970481d), [2002](https://doi.org/10.1016/S0021-9673(02)00090-0)) is unique in 
incorporating 6 parameters describing the **leading** ($k_l$, $\lambda_l$, and $\alpha$) and **trailing** ($k_r$, 
$\lambda_r$, and $\beta$) peak edges, respectively. Including the peak height $H_m$, a total of 7 parameters are 
optimized. Additionally, the function requires estimates of the left and right inflection point times ($t_l$ and
$t_r$) for each peak, which remain constant and are not optimized:

$$ H_{etg} = (2H_me^{0.5})/((1 + \lambda_l e^{k_l(t_l - t)})^\alpha + (1 + \lambda_r e^{k_r(t - t_r)})^\beta - 1) $$

The ETG model offers a unique advantage of loose coupling between the descriptions of leading and trailing peak edges, which
are only related by one peak amplitude parameter (derived from peak height). Additionally, despite the iterative optimization
of **7 parameters**, the fitting procedure converges rapidly (is **not** computationally expensive).

The modelled curve of a peak is never negative for any model, so the fitted peak areas cannot be negative.
All of the above functions are submitted for iterative optimization via a penalty function that measures the
difference between the signal and the model:

$$ E = \frac{1}{n}\sum{|y_i - \hat{y}_i|} $$

Where $y_i$, $\hat{y}_i$, and $n$ are the original signal, modeled curve, and sample size (number of points in the 
original data), respectively (i.e. the mean absolute error; it is reported as **RMSE (Error)** in the results table).
This error metric is used to evaluate model performance and **select the best-suited model** among GS, EMG, EGH, and
ETG: for each peak group, the model and optimizer with the lowest error are kept. The peak areas are then obtained by
integrating the modelled curves of the peaks with the trapezoidal rule.

A fit is only kept when it is plausible: the maximum of every peak's modelled curve must lie within that peak (its start
to end, plus about half its width at the inflection points on either side), and every curve must have at least 10% of
the peak's perpendicular drop area. A fit in which one peak's curve takes over its neighbour or keeps only a small part of its peak is
rejected even when its error is the lowest; the best of the remaining fits is used. When no fit of any model is
plausible, the peaks of that group are integrated by **perpendicular drop** instead (model type *none*), and a
notification and a line in the summary information name them.

#### Other basic options

**Determine critical width automatically**
: The workflow uses the FastChrom algorithm (Johnsen *et al.*, [2013](https://doi.org/10.1039/c3an36276k)) to build baselines for each peak. The algorithm
utilizes a critical width parameter, which results in less strict baseline correction rules as it is increased. When the
checkbox is ticked (default), the smallest inflection-point width (in data points) of the detected peaks is used;
otherwise the **Critical Width** is set manually (whole number from 1 to one fifth of the number of data points; default **5**). Keep the automatic value unless you have a reason to change it: a small manual value (such as 5, fewer points than lie between the inflection points of the peaks) lets the baseline follow the dips of the noise between peaks, which raises the areas of small peaks.

**Model baseline-resolved peaks**
: By default, baseline-resolved peaks are not modelled since this is not necessary for integrating their peak area
accurately. However, they may be modelled by activating this checkbox. When it is off and all remaining peaks are
baseline-resolved, **Apply Deconvolution** is disabled.

**Peaks to deconvolve**
: The peaks whose groups are deconvolved. The box is filled with every peak that can be deconvolved: the fused peaks of
groups of 2–5 peaks, and also the baseline-resolved peaks when **Model baseline-resolved peaks** is ticked (never the
peaks excluded with **Manual Peak Filtering**). **Visual Select** opens the same peak picker as in **7. Peak Symmetry**,
with the group of each peak; peaks that cannot be deconvolved are greyed out. **Include all peaks** fills the box again.
Fused peaks are fitted together, so choosing one peak of a group models the whole group; groups without a chosen peak
are integrated as they are (model type **NONE**) and the summary names them. Choosing fewer peaks is the simplest way to
make a long deconvolution faster.
<br></br>
#### Advanced options
The **Advanced** tab presents additional options:

**Optimization Method**
: The algorithm(s) used to reach convergence during iterative fitting. Options include **Nelder-Mead**,
**Broyden-Fletcher-Goldfarb-Shanno (BFGS)** and its box-constrained variant (**L-BFGS-B**), as well as **Simulated Annealing**.
All algorithms are used by default, with the best-performing one chosen for each peak group based on the error above.
Parameter bounds for the box-constrained variant are applied with the **EMG** model only (peak area between 0 and 1.5
times the area of the group, centre within $\pm 5\sigma$ of the apex, $\sigma$ between 1/20 and 10 times its estimate,
$\tau$ between $-10\sigma$ and $10\sigma$); with the other models it runs without bounds.

**EMG representation**
: Selects the form of the EMG equation, where **EMG1** is the default and **EMG2** is the form written by
Li ([1997](https://www.doi.org/10.1021/ac970481d)). See EMG equations above for more details.
The two forms are mathematically identical, so both options give the same curve.

#### Running the deconvolution
**Apply Deconvolution** runs the fitting in a separate background R process, so the app stays responsive. Each chosen
peak group is fitted once per model and optimization method: with the defaults (all four models and all four
optimization methods) that is 16 fits per group, and one fit of a wide group of 4–5 fused peaks can take several
seconds. Below the button, the **Estimated time** gives the number of fits and roughly how long they will take on this
computer (measured on the bundled examples and scaled by a short speed test the first time the app needs the estimate).
When the estimate is over 2 minutes, **Apply Deconvolution** first offers to **Change settings** (fewer peaks with
**Visual Select**, or fewer models or optimization methods) or to **Run anyway**. While it runs, a dialog shows the
progress (**Model fit k of N**) and the time left, and a **Cancel** button stops the deconvolution.

If the fit of a peak group fails, a message says so (with the peaks of that group, where they are known) and suggests
what to try: other models or optimization methods, or a critical width set manually.

Peaks excluded with **Manual Peak Filtering** in tab **4. Peak Detection** are left out of the results. A group with
other peaks is still modelled with all its peaks, so the other peaks keep the models found with all peaks (excluding a
neighbour in a group of unresolved peaks does not change their areas); the excluded peaks are then removed from the table
and from the plot of the individual models. A group whose peaks are all excluded is not modelled. When the excluded peaks change, the deconvolution results are cleared, and the integration has to be
applied again before a new deconvolution.

---

#### References

Caballero, R.D., García-Álvarez-Coque, M.C., Baeza-Baeza, J.J. (2002). 'Parabolic-Lorentzian modified Gaussian model for describing and deconvolving chromatographic peaks', *Journal of Chromatography A* **954** (1), pp. 59-76. DOI: <https://doi.org/10.1016/S0021-9673(02)00194-2>.

Johnsen, L.G., Skov, T., Houlberg, U., Bro, R. (2013). 'An automated method for baseline correction, peak finding and peak grouping in chromatographic data', *Analyst* **138** (12), pp. 3502-3511. DOI: <https://doi.org/10.1039/C3AN36276K>.

Kalambet, Y., Kozmin, Y., Mikhailova, K., Nagaev, I., Tikhonov, P. (2011). 'Reconstruction of Chromatographic Peaks using the Exponentially Modified Gaussian Function', *Journal of Chemometrics* **25** (7), pp. 352-356. DOI: <https://doi.org/10.1002/cem.1343>.

Lan, K., Jorgenson, J.W. (2001). 'A Hybrid of Exponential and Gaussian Functions as a Simple Model of Asymmetric Chromatographic Peaks', *Journal of Chromatography A* **915** (1), pp. 1-13. DOI: <https://doi.org/10.1016/S0021-9673(01)00594-5>.

Li, J. (1995). 'A Simplified Exponentially Modified Gaussian Function for Modeling Chromatographic Peaks', *Journal of Chromatographic Science* **33**, pp. 568-572. DOI: <https://doi.org/10.1093/chromsci/33.10.568>.

Li, J. (1997). 'Development and Evaluation of Flexible Empirical Peak Functions for Processing Chromatographic Peaks', *Analytical Chemistry* **69**, pp. 4452-4462. DOI: <https://doi.org/10.1021/ac970481d>.

Li, J. (2002). 'Comparison of the Capability of Peak Functions in Describing Real Chromatographic Peaks', *Journal of Chromatography A* **952** (1), pp. 63-70. DOI: <https://doi.org/10.1016/S0021-9673(02)00090-0>.

Nikitas, P., Pappa-Louisi, A., Papageorgiou, A. (2001). 'On the Equations Describing Chromatographic Peaks and the Problem of the Deconvolution of Overlapped Peaks', *Journal of Chromatography A* **912** (1), pp. 13-29. DOI: <https://doi.org/10.1016/S0021-9673(01)00524-6>.
