### Resolution

This module calculates chromatographic resolution using the full width, width at 50% (the harmonized USP/EP/JP method), tangent width (USP before 2022), and separation factor methods.
For a detailed review, see Meyer ([2010](https://www.doi.org/10.1002/0470032677)).

Chromatographic resolution $R$ may be calculated between two neighbouring peaks using various approaches which incorporate, in one
form or another, information about both peak apices and widths. Only the peak apices are separated at $R = 1$, while near-complete
resolution of similarly-sized peaks is achieved at $R >= 1.5$. For pairs of an earlier-eluting peak (**Peaks 1**) and a **later-eluting** peak
(**Peaks 2**), the simpler and more widespread calculation methods involve the use of retention times $t_{R1}$ and $t_{R2}$, 
and corresponding peak widths at either the base ($W_1$ and $W_2$) or 50% peak height ($W_{0.5h1}$ and $W_{0.5h2}$). 
Three different equations commonly utilized with these parameters are presented below. The first of these uses the full peak width at 
the base and is therefore the most conservative measure that is relatively more affected by non-Gaussian peak shapes, often resulting 
in lower values than those obtained by other methods.

$$ R = (t_{R2}-t_{R1})/(0.5\times(W_1+W_2)) $$

$$ R = 1.18\times[(t_{R2}-t_{R1})/(W_{0.5h1}+W_{0.5h2})] $$

$$ R = (t_{R2}-t_{R1})/[1.7\times 0.5\times(W_{0.5h1}+W_{0.5h2})] $$

The second of these, **Half-Height Width, USP/EP/JP**, is the resolution of the harmonized chromatography chapters of the United
States, European and Japanese Pharmacopoeias (USP <621>, Ph. Eur. 2.2.46, JP 2.00, official since December 2022), with the
coefficient **1.18** as the pharmacopoeias give it (the exact Gaussian value is $\sqrt{2\ln 2} = 1.177$).

The **Tangent Width, USP before 2022** method (the "USP resolution" of older chromatography data systems) uses the
**tangent widths** $W_{tan}$ of the two peaks instead of their widths at the base: the distance between the
points where the tangents through the inflection points of a peak meet its baseline (see **Theoretical Plates**, method
**TAN**). A pair with a peak that has no tangent width gets no value (NA).

$$ R = 2(t_{R2}-t_{R1})/(W_{tan1}+W_{tan2}) $$

**For isocratic separations**, where the number of theoretical plates between adjacent peaks should largely be the same, the value
of $R$ may also be related to peak retention factors ($k_1$ and $k_2$), separation factor $\alpha$, and average number of
theoretical plates $\overline{N}$ by the following equation (sometimes referred to as the **Fundamental Resolution Equation**):

$$ R = (\sqrt{\overline{N}}/4)\times[(\alpha-1)/\alpha]\times[k_2/(1+k_2)] $$

In this equation (method **Fundamental Resolution Equation**), $\overline{N}$ is the mean of the plate numbers of the
**two peaks of each pair** (USP/EP/JP method, $N = 5.54\,(t_R/W_{0.5h})^2$; Meyer, 2010). When the plate
number of one of the two peaks is unavailable, that of the other peak is used.

The retention factors need the dead time $t_0$ (greater than zero). At least two peaks are needed after the dead-time peak,
or, if the dead time is entered in minutes, two peaks that elute after it; pairs with a peak at or before the dead time are
left out. A message says so when there are fewer. Next to the dead-time peak, a label shows the dead time that is used, to 3 decimals (the time of the top of that
peak as it is fitted between the data points).

---

#### References

Meyer, V.R. (2010). *Practical High-Performance Liquid Chromatography*, 5th Edition, John Wiley & Sons. DOI: <https://doi.org/10.1002/0470032677>.

