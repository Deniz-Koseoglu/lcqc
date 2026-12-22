### Peak-to-Valley Ratio

When two peaks are not separated down to the baseline (for example an impurity on the flank of the main peak), the
harmonized chromatography chapters of the United States, European and Japanese Pharmacopoeias (USP <621>, Ph. Eur. 2.2.46,
JP 2.00) use the **peak-to-valley ratio** $p/v$ instead of the resolution:

$$ p/v = H_p/H_v $$

$H_p$ is the height of the **minor** (smaller) peak of the pair above the extrapolated baseline, and $H_v$ the height above the
same baseline of the lowest point of the curve between the minor and the major peak. A higher ratio means a deeper valley and a
better separation; a ratio close to 1 means there is hardly a valley (a shoulder).

Choose the pairs of peaks as for **Resolution**: **Peaks 1** and **Peaks 2** hold one pair per position, filled with
**Visual Select** or **Auto-generate pairs** (pairs of neighbouring peaks). No dead time is needed.

The heights are measured as for the other performance metrics: on the baseline-corrected signal, above the straight baseline that
Peak Detection draws under the peaks' group. A pair of peaks in different groups, or a pair whose valley reaches the baseline, is
baseline-resolved: it gets $H_v = 0$ and no ratio (NA), and the summary lists it. Use the resolution for such pairs.
Peak Detection also starts a new group at the valley between two close peaks once they are about baseline-separated
(resolution about 1.5), even if that valley is still a little above the baseline. The baselines of the two groups then meet at
the valley, so such a pair also counts as baseline-separated and gets no ratio; the summary lists these pairs separately.

The results table gives, for each pair, the two peaks, the minor peak, their retention times, $H_p$, $H_v$ and $p/v$. The
buttons above the table copy or export it (Copy, CSV and Excel take the full values).
