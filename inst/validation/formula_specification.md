# LCQC formula specification: system-suitability metrics

LCQC version 1.3.0. This document defines every system-suitability metric LCQC reports, the pharmacopoeia text it
implements, where it is computed, and the test that verifies it. The harmonized chromatography chapters make the user
responsible for checking that software calculations are equivalent to the pharmacopoeia; this document and the tests it
names are that evidence.

**References.** Harmonized chapter of the Pharmacopoeial Discussion Group: USP <621> Chromatography (official
1 December 2022), Ph. Eur. 2.2.46 Chromatographic separation techniques (Ph. Eur. 11.0, 1 January 2023; S/N revision in
Supplement 11.3, 1 January 2024), JP 2.00. Coefficients are used as the pharmacopoeias print them (5.54, 1.18), not the
exact Gaussian values (5.545, 1.177).

**Verification.** `tests/testthat/test-pharmacopoeia.R` checks each metric on synthetic peaks whose answer is known
analytically (Gaussian peaks) or measured directly on the noise-free model curve (an exponentially-modified Gaussian
peak). It runs with every test of the package.

## Common definitions

| Symbol | Meaning in LCQC |
| --- | --- |
| tR | Retention time of the peak apex, refined between data points (`rt_max` of `dtprep()`; `rt_finmax` of the peak table). |
| tM, t0 | Dead time: the apex time of a chosen peak (an unretained marker such as uracil) or a time entered in minutes. |
| H | Peak height above the baseline of the peak's group (the peak's own start–end line for a baseline-resolved peak). |
| wh, W50 | Peak width at half height, measured on the peak above its baseline, interpolated between data points. |
| w0.05, d | Width at 5 % of peak height, and the distance from the leading edge to the perpendicular from the apex at that height (half-width A at 5 %). |
| a, b | Leading and trailing half-widths at 10 % of peak height. |

## 1. Plate number N

| | |
| --- | --- |
| Definition | N = 5.54 (tR / wh)² |
| Source | USP <621>, Ph. Eur. 2.2.46, JP 2.00 (harmonized) |
| LCQC | `chrom_tplate(method = "USP")`, column `N_USP`; `"EP"` gives the same values (`N_EP`). App: Performance Metrics, *Half-Height Width, USP/EP/JP (USP)*; report metric *USP*. |
| Not the same as | `method = "TAN"` (`N_TAN`): 16 (tR / Wtan)², the tangent-width plate number of the USP before 2022, kept for comparison with older data systems. Up to LCQC 1.1 this was called `"USP"`; method files of those versions are loaded with it renamed. |
| Related | Plate height H = L / N (`HETP_USP`, L in mm); reduced plate height h = H / dp (`h_USP`). |
| Plates per metre | N/m = N / L = 1000 / HETP (L in mm), from the USP half-height plate number: `1000 / HETP_USP` of `chrom_tplate(method = "USP", len = L)`. Report metric `"NM"` of `lcqc_render()`, column *N/m (USP)*; without a column length it is left empty, with a note under the table. |
| Test | *Plate number: USP/EP/JP = 5.54 (tR/wh)^2 …* (tolerance 0.2 %); *Plates per metre: N/m = N/L = 1000/HETP …* |

## 2. Resolution Rs

| | |
| --- | --- |
| Definition | Rs = 1.18 (tR2 − tR1) / (wh1 + wh2) |
| Source | USP <621>, Ph. Eur. 2.2.46, JP 2.00 (harmonized) |
| LCQC | `chrom_res(method = "W50_1")`, column `res_W50_1`. App: *Half-Height Width, USP/EP/JP*. |
| Not the same as | `"Wtan"`: 2 (tR2 − tR1) / (Wtan1 + Wtan2), the USP resolution before 2022. |
| Test | *Resolution: USP/EP/JP = 1.18 …* (tolerance 0.2 %) |

## 3. Retention factor k and separation factor α

| | |
| --- | --- |
| Definition | k = (tR − tM) / tM;  α = k2 / k1 (adjacent peaks, α > 1) |
| Source | USP <621>, Ph. Eur. 2.2.46, JP 2.00 |
| LCQC | `chrom_retf()` (k), `chrom_sepf()` (α, column `sep_factor`). Peaks eluting at or before tM are left out. |
| Test | *Retention factor k = (tR - tM)/tM …* |

## 4. Symmetry factor (tailing factor) at 5 %

| | |
| --- | --- |
| Definition | As (Ph. Eur.) = T (USP) = w0.05 / (2d) = (A5 + B5) / (2 A5) |
| Source | USP <621>, Ph. Eur. 2.2.46 (symmetry factor); default acceptance 0.8–1.8 unless a monograph states otherwise |
| LCQC | `chrom_asym(method = "Tf")`, column `Tf`. App and report label: *Tf (5%)*. |
| Note | The pharmacopoeias write this factor as A_S. LCQC keeps the name `Tf` for it, because `As` in LCQC is the 10 % asymmetry below. |
| Test | *Symmetry factor at 5% …* (Gaussian: 1 within 0.5 %; EMG peak: within 1 % of the curve's own value) |

## 5. Asymmetry factor at 10 %

| | |
| --- | --- |
| Definition | As = b / a at 10 % of peak height |
| Source | Not a pharmacopoeia metric; the asymmetry quoted on many column test certificates |
| LCQC | `chrom_asym(method = "As")`, column `As`. App and report label: *As (10%)*. |
| Test | as section 4 |

## 6. Signal-to-noise ratio

| | |
| --- | --- |
| Definition | S/N = 2H / h. H is the peak height above its baseline. h is the range (maximum − minimum) of the background noise of a **blank injection** over a window of at least 5 wh, centred where the peak elutes. |
| Source | USP <621> (5 wh since its 2023 revision), Ph. Eur. 2.2.46 (5 wh since Supplement 11.3, 1 January 2024) |
| LCQC with a blank | `chrom_detect(blank = <data.frame>, sn_win = 5)`, column `sn_ratio` of the peak table. h is computed per peak over `sn_win` × wh, with wh estimated as 1.18 × the inflection-point width (exact for a Gaussian peak). A peak whose window the blank does not cover gets `NA`. App: Peak Detection, *Blank Injection* and *Noise Window (× W½)*. |
| LCQC without a blank | h is the median peak-to-peak range of the sample's own signal outside the peaks, around a straight line, over stretches of `sn_win` × the typical wh. This is not the pharmacopoeia definition (which requires a blank); the information text says which was used. |
| Test | *Signal-to-noise: S/N = 2H/h …* and the blank test of `test-chrom_detect.R` |
| Report | Metric `"SN"` of `lcqc_render(det = <chrom_detect output>)`, column *S/N*. A note under the results table says how h was measured: *S/N = 2H/h; h measured on the blank injection over 5 × W½*, or *… on the sample, outside the peaks (no blank injection)*. |

## 7. Peak-to-valley ratio p/v

| | |
| --- | --- |
| Definition | p/v = Hp / Hv. Hp is the height of the minor peak above the extrapolated baseline; Hv the height above the same baseline of the lowest point of the curve separating the minor and the major peak. Used when the two peaks are not baseline-separated. |
| Source | USP <621>, Ph. Eur. 2.2.46, JP 2.00 (harmonized) |
| LCQC | `chrom_pv()`, columns `Hp`, `Hv`, `pv` (and `minor`, the index of the smaller peak). Both heights are taken on the baseline-corrected signal of `dtprep()` above the straight common baseline of the peaks' group (the extrapolated baseline under the pair), as for the other metrics: Hp is the refined apex height of the minor peak, Hv the lowest point of the signal between the two apices (never above Hp: a shoulder without a valley gives p/v = 1). |
| Not applicable | A pair whose valley reaches the baseline (peaks in different groups, or Hv ≤ 0) is baseline-resolved: Hv = 0 and p/v is `NA`; the information text names these pairs. A minor peak without height (Hp ≤ 0) also gives p/v `NA`, with its own sentence in the information text. |
| Touching groups | `chrom_detect()` also starts a new group at the valley between two close peaks once they are about baseline-separated (Rs about 1.5), even when that valley is still a little above the baseline (a few % of the minor peak). The two group baselines meet at the valley, so LCQC follows them and treats the pair as baseline-separated (p/v `NA`); the information text lists these pairs in a separate sentence. Against a straight line under both groups, such a pair would have p/v of about 25 or more. |
| Note | Hv is the lowest data point of the unsmoothed signal: on a noisy chromatogram it includes the noise, so p/v is then slightly higher than on a smooth curve. |
| Test | *Peak-to-valley ratio: p/v = Hp/Hv …* (two overlapping Gaussian peaks; Hp and Hv measured on the noise-free model curve, tolerance 0.5 %); touching groups: *chrom_pv() lists a pair in touching groups …* in `test-chrom_pv.R` |

## 8. Relative retention r and rG

| | |
| --- | --- |
| Definition | r = (tRi − tM) / (tRst − tM) = ki / kst (adjusted); rG = tRi / tRst (unadjusted). tRst is the retention time of the reference (standard) peak. |
| Source | USP <621>, Ph. Eur. 2.2.46, JP 2.00 (harmonized). Many monographs call rG the relative retention time (RRT). |
| LCQC | `chrom_retf(ref = <peak index>)`, columns `r` and `rG` (1 for the reference peak itself), list elements `ref` and `ref_rt`. The reference must be a detected peak eluting after tM. Report metric `"RRT"` of `lcqc_render(rrt = <chrom_retf output>)` is rG, with a note naming the reference peak. |
| Test | *Relative retention: r = (tRi - tM)/(tRst - tM) = k_i/k_st …* |

## 9. System repeatability: %RSD of replicate injections

| | |
| --- | --- |
| Definition | %RSD = 100 s / ȳ with s = √(Σ(yi − ȳ)² / (n − 1)), over the n injections of one column under one method version; yi is the retention time, peak area or peak height of one named peak. |
| Source | USP <621>, Ph. Eur. 2.2.46, JP 2.00 (harmonized), *System repeatability*: "expressed as an estimated percentage relative standard deviation (%RSD) of a consecutive series of measurements for not fewer than 3 injections or applications of a reference solution". |
| LCQC | `lcqc_replicate_stats()`: per named peak (matched by `lineage_uid`, so peak numbers that move with an impurity do not matter) and quantity `rt`, `area`, `height`: n, mean, SD (n − 1), %RSD, min, max; stored as `replicate_group.stats_json`. `lcqc_replicate_eval()` evaluates the replicate specifications (`rsd_rt`, `rsd_area`, `rsd_height`) on these %RSD values, and the other specifications on the mean of the injections (`replicate_stat = 'mean'`) or on every injection (`'each'`, the worst value shown). A group of LCQC has n ≥ 2; a fixed in-house limit applies from n = 2, the pharmacopoeial rules (sections 10 and 11) from n = 3. |
| Comparison | The %RSD is rounded half away from zero to the specification's decimals (2 for the rules) and compared with the limit (≤ unless the limit is exclusive), as in section 12. |
| Test | `test-rsd.R`: *lcqc_replicate_stats against hand-computed values, by lineage even when peak numbers move* (98, 100, 102 → mean 100, SD 2, %RSD 2); *group evaluation: replicate specs with fixed, rsdmax and JP limits*; *mean vs each …*; *group evaluation: missing, optional and ambiguous peaks …* |

## 10. Maximum permitted %RSD (%RSDmax)

| | |
| --- | --- |
| Definition | %RSDmax = K B √n / t90%,n−1, with K = 0.349 (= 0.6/√2 × t90%,5/√6, where 0.6/√2 is the required %RSD on 6 injections for B = 1.0), B = upper limit given in the definition of the individual monograph − 100 (%), n = number of replicate injections of the reference solution (3 ≤ n ≤ 6), t90%,n−1 = Student's t at the 90 % probability level (double sided) with n − 1 degrees of freedom. |
| Source | Harmonized chromatography chapter, section *System suitability*, *System repeatability – assay of an active substance or an excipient*: USP <621> Chromatography (harmonized text official 1 December 2022), Ph. Eur. 2.2.46 (Ph. Eur. 11.0), JP 2.00 Chromatography, Table 2.00-1 *Maximum permitted relative standard deviation (assay)*. Checked (WP1, 2026-12) against the English JP 2.00 text published by the PMDA ("This test is harmonized with …", file 005-2109eng). It applies to an assay where the target value is 100 % for a pure substance and the monograph gives no repeatability requirement; it does not apply to related substances. |
| LCQC | `lcqc_rsd_limit("rsdmax", n, b = B)`: K = 0.349 as printed (not 0.34902), t = `stats::qt(0.95, n − 1)`, the limit rounded half away from zero to 2 decimals. Specification rows with `limit_rule = 'rsdmax'` and `rule_b = B`, allowed only on `rsd_area` (and `rsd_height` with the "quantified by height" confirmation) with 2 decimals. The detail of the result keeps n, B, t (3 decimals) and K. |
| Outside 3 ≤ n ≤ 6 | n < 3: no limit, problem `rsd_n`. n > 6 (not covered by the pharmacopoeia): the limit for n = 6 is applied, which is the strictest of the table, with the note "n > 6: limit for n = 6" (an LCQC choice, spec 2.4). |
| Note | %RSDmax is meant for the system suitability of an assay (the peak response of the reference solution). A column test mix has no monograph content limit, so B is the laboratory's choice, and the method editor says so. |
| Test | `test-rsd.R`: *%RSDmax reproduces the harmonised table (B 2.0/2.5/3.0 x n 3-6) exactly* (every value identical after rounding; also K = 0.349 from its definition); *%RSDmax: n < 3 gives rsd_n, n > 6 the n = 6 limit with a note*. |

The table as LCQC computes it (identical to Table 2.00-1):

| B (%) | n = 3 | n = 4 | n = 5 | n = 6 |
| --- | --- | --- | --- | --- |
| 2.0 | 0.41 | 0.59 | 0.73 | 0.85 |
| 2.5 | 0.52 | 0.74 | 0.92 | 1.06 |
| 3.0 | 0.62 | 0.89 | 1.10 | 1.27 |

## 11. JP limit for fewer than six injections

| | |
| --- | --- |
| Definition | limit(n) = limit(6) × f(n) for 3 ≤ n ≤ 5, with f(n) = √(χ²0.05,n−1 / (n − 1)) / √(χ²0.05,5 / 5), where χ²0.05,df is the lower 5 % point of the χ² distribution (`stats::qchisq(0.05, df)`): the probability that an inadequate system passes stays at 5 %, as at n = 6. |
| Source | JP 2.01 Liquid Chromatography, *System suitability*: "In principle, total number of replicate injections should be 6", and the number may be decreased "by adopting new allowable limit of System repeatability which can guarantee a level of System repeatability equivalent to that at 6 replicate injections". The table is in the JP General Information G1 *System Suitability* <G1-2-181>, 2.1.2 *Method for decreasing the number of replicate injections without losing the quality of system repeatability testing* (table *Allowable limits to be attained in the test at 3 – 5 replicate injections (n = 3 – 5) to keep the quality of test equivalent to that of test at n = 6*). |
| Check (WP1) | The design asked whether the table is still in the JP after the JP adopted the harmonized chromatography text. It is: the revision of G1 *System Suitability* made together with the harmonized JP 2.00 (English text published by the PMDA, file 001-2111eng, 2021) refers to Chromatography <2.00> or Liquid Chromatography <2.01> and keeps section 2.1.2 with the table. `jp_reduced` is therefore kept. (A JP edition later than that revision was not checked; check it when it is published.) |
| LCQC | `lcqc_rsd_limit("jp_reduced", n, limit6 = L)`: f(n) rounded half away from zero to 4 decimals (0.8807, 0.7155, 0.4732), the limit to 2 decimals. n = 6: L; n > 6: L with the note "n > 6: limit for n = 6"; n < 3: `rsd_n`. Specification rows with `limit_rule = 'jp_reduced'` and `upper` = the limit for n = 6, only on `rsd_area`/`rsd_height`, 2 decimals. |
| Rounding of f | The JP tabulates L × f(n) with f rounded to 4 decimals: with the exact factor, 10 % at n = 4 is 7.1549…, which rounds to 7.15, while the JP prints 7.16 (10 × 0.7155 = 7.155). LCQC rounds f to 4 decimals as well, so that every value of the JP table is reproduced; the difference is at most 0.00005 × L. |
| Test | `test-rsd.R`: *jp_reduced reproduces the JP table (1-10 % at n = 6 -> n = 5/4/3) exactly* (all 18 values; also that the exact factor would give 7.15). |

The table as LCQC computes it (identical to the JP table):

| Limit at n = 6 | n = 5 | n = 4 | n = 3 |
| --- | --- | --- | --- |
| 1 % | 0.88 | 0.72 | 0.47 |
| 2 % | 1.76 | 1.43 | 0.95 |
| 3 % | 2.64 | 2.15 | 1.42 |
| 4 % | 3.52 | 2.86 | 1.89 |
| 5 % | 4.40 | 3.58 | 2.37 |
| 10 % | 8.81 | 7.16 | 4.73 |

## 12. Specification limits: rounding and comparison

| | |
| --- | --- |
| Rule | A result is rounded to the number of decimals of its limit, halves away from zero, and the rounded value is compared with the limit (no guard band). |
| Source | USP General Notices 7.20 *Rounding Rules* (round to the decimals of the limit expression, then compare); the same convention is used by Ph. Eur. and JP. |
| LCQC | `lcqc_round_half_up(x, digits)`: with y = \|x\| · 10^d, sign(x) · ⌊y + τ + 0.5⌋ / 10^d, τ = max(min(10⁻¹⁰ · y, 10⁻⁹ · 10^d), 64 ε · y) (ε the machine epsilon). The tolerance (10⁻¹⁰ relative, at most 10⁻⁹ absolute in x, at least 64 units in the last place) makes a half stored slightly below its decimal value round up (2.675 → 2.68, 1.2499999999 → 1.3) while a value genuinely below the half stays below (12000.49999 → 12000, 10000000.4995 → 10000000; a purely relative 10⁻¹⁰ would round the latter up). `lcqc_spec_eval()` and `lcqc_replicate_eval()` store the unrounded value and the printed one (`value_printed`, a decimal point) and compare the printed one: ≥/> with `lower`, ≤/< with `upper`. `lcqc_spec_format()` prints limits rounded the same way, with the number format of the language (decimal comma in Russian and Turkish, thin-space thousands from five digits on). |
| Test | `test-spec.R`: *lcqc_round_half_up rounds halves away from zero, robust to binary representation*; *inclusive and exclusive bounds are compared on the printed value*; *lcqc_spec_format writes limits per language …* |

## Open items

- USP <621> number of injections: the hint "five replicate injections when the RSD requirement is 2.0 % or less, six above" (design 2.4) is USP national text, not part of the harmonized text above. It could not be checked against the official USP–NF text in WP1 (subscription; USP's own PDF of the harmonized chapter could not be retrieved). A 2024 instrument-vendor application note still quotes it as a <621> requirement, which suggests that the national text kept it, but this is not the official text. Until someone with USP–NF access confirms the wording, LCQC does not show the hint (design 2.4: "confirms the wording against the current USP edition or drops the hint").
