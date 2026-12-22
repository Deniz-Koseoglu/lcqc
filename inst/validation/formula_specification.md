# LCQC formula specification: system-suitability metrics

LCQC version 1.2.0. This document defines every system-suitability metric LCQC reports, the pharmacopoeia text it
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
| Related | Plate height H = L / N (`HETP_USP`, L in mm); reduced plate height h = H / dp (`h_USP`); plates per metre = 1000 / HETP. |
| Test | *Plate number: USP/EP/JP = 5.54 (tR/wh)^2 …* (tolerance 0.2 %) |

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

## Not yet implemented (Phase 1 open items)

- Peak-to-valley ratio p/v = Hp / Hv.
- System repeatability (%RSD of replicate injections, with %RSDmax = 0.349 B √n / t90%,n−1): needs replicate processing (Phase 3 of the production plan).
- Relative retention r = (tRi − tM) / (tRst − tM) and the unadjusted rG = tRi / tRst.
