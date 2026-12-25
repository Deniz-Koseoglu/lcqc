# LCQC specification: trends and control charts, exports for a LIMS, standard test mixes

LCQC version 1.4.0 (development). This document states the formulas LCQC uses for control charts and capability, the
layout of its result exports and of its ANDI chromatogram files, and the standard test mixes it ships, with their
sources, what is confirmed and what is not, and the tests that verify each point. The design is
`design/phase6_trending_exports_testmixes_spec.md`, sections 2-4.

LCQC is for column quality control only. It computes system-suitability and column metrics; it does not quantify.

## 1. Control charts

**Data.** One point per tested column, in test order (the injection time, else the time saved): the value of the
column's deciding test (for a replicate group, the group mean), failed columns included unless the chart leaves them
out. A result of a named peak is followed through every version of the product's test method by the peak's lineage, so
a new method version does not break a chart. `k_ratio` is the k of one named peak divided by the k of another
(directed: numerator first). A lot chart has one point per lot: the mean of its columns.

**Individuals and moving-range chart** (Shewhart I-MR; ISO 7870-2:2023; D.C. Montgomery, *Introduction to Statistical
Quality Control*). Values x_1 ... x_n in test order; baseline B = the first min(25, n) points shown (trial limits), or
the points frozen by *Set limits*; points can be left out of B with a reason.

* MR_i = |x_i - x_(i-1)| for i >= 2, both points in B; MR-bar = mean of these.
* Centre line x-bar = mean of the values in B; sigma_within = MR-bar / d2, d2 = 1.128.
* UCL, LCL = x-bar +/- 3 sigma_within; zone lines at +/- 1 and +/- 2 sigma_within.
* MR chart: UCL = D4 * MR-bar, D4 = 3.267; LCL = 0.
* Limits are shown only from 8 baseline points; they are marked **provisional** (dashed) below 20.
* With sigma_within = 0 no run rule is checked (note "no variation").

**Run rules** (L.S. Nelson, *J. Qual. Technol.* 16 (1984) 237-239; Western Electric, *Statistical Quality Control
Handbook*, 1956), numbered as Nelson. A point is marked with each rule it completes (the last point of the run); ties
(equal neighbours) break a rising or falling run.

| # | Rule | Default |
|---|------|---------|
| 1 | one point beyond 3 sigma | on |
| 2 | 9 points in a row on one side of the centre line | on |
| 3 | 6 points in a row steadily rising or falling | on |
| 4 | 14 points in a row alternating up and down | off |
| 5 | 2 of 3 points beyond 2 sigma on the same side (the point marked is itself beyond 2 sigma) | off |
| 6 | 4 of 5 points beyond 1 sigma on the same side (the point marked is itself beyond 1 sigma) | off |
| 7 | 15 points in a row within 1 sigma | off |
| 8 | 8 points in a row beyond 1 sigma, either side | off |

Out-of-control points (run rules) and out-of-specification points are marked separately: a value is out of
specification when, rounded half up to the specification's decimals (`lcqc_round_half_up()`), it lies outside the
limits, exactly as `lcqc_spec_eval()` decides a verdict.

**Saved charts and frozen limits.** Kept in the database meta table (key `trend:<product uid>`, JSON version 1) with the
centre, sigma, MR-bar, the number of baseline points, the baseline analyses, the points left out with their reasons, who
set them, when and why; every change is one `database` event in the history. Frozen limits stay as set; when an
analysis of the baseline is later invalidated or replaced, the chart says "baseline changed since the limits were set".
Limits cannot be frozen from fewer than 8 points. A read-only database shows trial limits.

## 2. Capability

ISO 22514-2. The specification limits are those of the release specification of the product's approved method version
with the same metric and named peak(s), unless a chart gives its own (for example internal limits). Specifications
whose limit rule is not `fixed` give no capability.

* Cp = (USL - LSL) / (6 sigma_within); Cpk = min(USL - x-bar, x-bar - LSL) / (3 sigma_within). With one limit only,
  Cpk is that side and Cp is not given.
* Pp, Ppk: the same with the overall sample standard deviation s.
* 95 % interval of Cpk (A.F. Bissell, *Appl. Statist.* 39 (1990) 331-340): Cpk +/- 1.96 sqrt(1/(9n) + Cpk^2/(2(n - 1))).
* Observed out of specification: count and percentage (values rounded as above); expected ppm under a normal model
  with x-bar and s.
* Shapiro-Wilk p (`stats::shapiro.test`, 3 to 5000 values); p < 0.05 adds "not normal: Cpk may mislead".
* Not shown below n = 10; marked "few points" below n = 25. A lot chart computes capability on the column values.

## 3. Lot table and variance components

Per lot j: n_j, mean m_j, standard deviation s_j, %RSD_j = 100 s_j / |m_j| (n_j >= 2), minimum, maximum, failed
columns, first and last test. Variance components by one-way random-effects analysis of variance over g lots and N
columns (unbalanced lots allowed):

* s_within^2 = MS_within (pooled within-lot mean square);
* n0 = (N - sum(n_j^2) / N) / (g - 1);
* s_between^2 = max(0, (MS_between - MS_within) / n0); s_total^2 = s_within^2 + s_between^2.

The lot means are charted as an I-MR chart (one point per lot; D.J. Wheeler's choice when the variation between lots is
part of the process: an X-bar chart with the within-lot sigma would flag nearly every lot).

## 4. Results export for a LIMS (`lcqc-results`, version 1)

`lcqc_db_export()` and *Export for LIMS...* write the chosen analyses (current analyses only by default) as JSON or
CSV from one internal object, so both carry the same values.

* **JSON**: UTF-8, numbers with 15 significant digits, `null` for missing values, times in ISO 8601 (UTC with `Z`
  when the zone is known; `injected_tz_known` says whether the raw file gave one). Top level: `schema`
  (`"lcqc-results"`), `schema_version` (1), `exported_at`, `exported_by`, `lcqc_version`, `database_uid`, `units`,
  `analyses[]` (identity, column, method version, batch, replicate group, verdict and its source, flags, conditions,
  peaks with their named peak and results, pairs, column results, specifications as applied with value, printed value,
  pass and problem, files with SHA-256, certificate).
* **CSV**: long layout, one row per value (RFC 4180); UTF-8 without byte order mark, comma, decimal point, CRLF;
  empty = missing; options: separator `;` or tab, byte order mark. 31 fixed columns in a fixed order, from
  `schema_version, analysis_uid, a_number, serial, ...` to `... spec_lower, spec_upper, pass, problem, severity`.
* The layouts are documented in the package: `inst/schemas/lcqc-results-1.schema.json` (JSON Schema 2020-12) and
  `inst/schemas/lcqc-results-1.csv.md` (columns, types, units).
* Specification rows give the limits actually compared (computed limits, a one-off specification applied).
  Specification results of a replicate group are not exported (its members carry the group verdict). A 1.3.0 database
  exports without evaluations, batches, groups, specifications or certificates.

**Versioning rule.** Adding optional JSON fields, new metric codes or new CSV columns **at the end** keeps version 1.
Removing or renaming a field or column, or changing its meaning, makes version 2; version 1 then stays available for
one more minor release. Snapshot tests freeze both layouts, so any change is seen.

## 5. ANDI chromatogram files (ASTM E1947, netCDF)

`lcqc_write_andi()`, `lcqc_db_export_andi()` and *Save chromatogram as ANDI (.cdf)* write a netCDF classic file
(CDF-1; pure R, no new dependency) with category 1 (the chromatogram) and, when there are peaks, category 2 (the peak
table).

* Global attributes: `dataset_completeness` (`C1` or `C1+C2`), `aia_template_revision` ("1.0"), `netcdf_revision`
  ("2.3"), `languages` ("English only"), `dataset_origin` ("LCQC <version>"), `dataset_date_time_stamp`,
  `injection_date_time_stamp` (`YYYYMMDDHHMMSS+ZZZZ`), `experiment_title`, `operator_name`,
  `separation_experiment_type` ("liquid chromatography"), `company_method_name`, `sample_name`, `sample_id`,
  `sample_type`, `detector_name`, `detector_unit`, `retention_unit` ("Seconds"), `source_file_reference`.
* Variables: `ordinate_values` (float, attribute `uniform_sampling_flag`), `actual_sampling_interval`,
  `actual_delay_time`, `actual_run_time_length` (s), `detector_minimum_value`, `detector_maximum_value`;
  `raw_data_retention` only when sampling is not uniform (a time more than 5 % of a step off the even grid).
  Peak table: `peak_retention_time`, `peak_start_time`, `peak_end_time` (s), `peak_height`, `peak_area`,
  `peak_area_percent`, `peak_name` (at most 31 bytes, cut on a UTF-8 character boundary; the named peak of the
  method, else the vendor's name). Missing values are the netCDF float fill value.
* Signal: by default the raw signal of the channel the analysis used (before baseline correction and smoothing);
  optionally LCQC's processed signal.

**Confirmed** against the open-source chromConverter ANDI writer and LCQC's own reader `read_andi()`: the attribute and
variable names above except those listed next; the files read back through `read_andi()` (time, signal at float
precision, peaks, names, attributes) and, when installed, through `ncdf4`.
**Not confirmed** (the E1947 text was not available): `peak_area_percent`, the `_32_byte_string` dimension,
`operator_name`, `separation_experiment_type`, `company_method_name`, `source_file_reference`, `dataset_origin`, and the
mandatory set of attributes of categories 1 and 2. Before release, one exported file is imported into a user's CDS or
LIMS (`manual_checks_1.4.0.md`).

## 6. Standard test mixes

Presets are data files in `inst/testmixes/` (format version 1), each with its reference, sources, conditions, solutes
(names in English, Russian and Turkish, CAS number, role, expected order), parameters and a `confirm` list of open
literature items. Each solute has a **deterministic lineage**: the first 32 hexadecimal digits of the SHA-256 of
`lcqc-testmix/<preset>/<run>/<solute key>` (`lcqc_testmix_lineage()`), so every method made from a preset carries the
same lineage for that solute and run. A method from a preset is a draft with the preset's named peaks and conditions;
no specifications are shipped (limits are the manufacturer's). Each parameter is a `k_ratio`, a k, N, N/m, As or Rs of
named peaks, evaluated as an information specification (`lcqc_testmix_params()`).

| Preset | Kind | Source | Parameters | Status |
|---|---|---|---|---|
| NIST SRM 870, column performance test mixture | release test | NIST Certificate of Analysis, SRM 870 (L.C. Sander, B.A. Benner Jr.; issued 3 February 2026) | k(ethylbenzene); alpha = k(ethylbenzene)/k(toluene); N and N/m of ethylbenzene; As of amitriptyline and of quinizarin | Confirmed against the certificate: solutes and CAS numbers, methanol/20 mmol/L potassium phosphate pH 7.0 80:20 (v/v), 1 mL/min, 23 degC, 1-2 uL, order uracil, toluene, ethylbenzene, then quinizarin and amitriptyline in either order. The certificate prescribes no wavelength: the preset uses UV 254 nm. LCQC uses none of the certificate's concentrations. |
| Engelhardt test | characterisation | H. Engelhardt, M. Jungheim, *Chromatographia* 29 (1990) 59-68 | k(ethylbenzene); k(ethylbenzene)/k(toluene); k(aniline)/k(phenol); As of aniline and N,N-dimethylaniline; Rs between the toluidines | From the abstract and vendor notes: methanol/water 55:45, 1 mL/min, UV 254 nm; aniline before phenol with As < 1.3 on a good phase. **Confirm**: 55:45 w/w or v/v; 40 degC (some vendor notes: ambient); o-, m-, p-toluidine or ethylanilines, and the elution order. |
| Tanaka test (four runs) | characterisation | K. Kimata et al., *J. Chromatogr. Sci.* 27 (1989) 721-728; M.R. Euerby, P. Petersson, *J. Chromatogr. A* 994 (2003) 13-36 | run 1: k(pentylbenzene), alpha_CH2 = k_PB/k_BB, alpha_T/O = k(triphenylene)/k(o-terphenyl); run 2: alpha_C/P = k(caffeine)/k(phenol); runs 3 and 4: alpha_B/P = k(benzylamine)/k(phenol) at pH 7.6 and 2.7 | From vendor application pages and the Petersson-Euerby robustness study: probe pairs, methanol 80 % and 30 %, phosphate pH 7.6 and 2.7, 1 mL/min, UV 254 nm. **Confirm**: 40 degC (a vendor application uses 30 degC); the buffers of runs 3 and 4 (20 mmol/L K2HPO4/KH2PO4 pH 7.6; KH2PO4/H3PO4 pH 2.7); o-terphenyl relative to pentylbenzene in run 1. |

Characterisation runs (Tanaka, Engelhardt) are saved with purpose *Other* and never decide a column's release. The
Tanaka **profile** of a column takes, per run, its newest current analysis whose identification holds that run's
lineages (a replicate group gives its mean); the **radar plot** has six axes (k_PB, alpha_CH2, alpha_T/O, alpha_C/P,
alpha_B/P 7.6, alpha_B/P 2.7), each scaled from 0 to 1.1 times the largest value plotted unless fixed ranges are given,
with up to 8 columns.

Open decision (user): analyses of a test-mix method with named peaks but no specifications are not evaluated when they
are saved, so the named-peak trends show "no evaluation" for them; *Add parameters as info specs* makes the approved
version evaluate them (the profile and *Test-mix parameters* identify them on the fly).

## 7. Verification by tests

| What | Test |
| --- | --- |
| I-MR limits against a hand-computed example; each Nelson rule with a hitting and a non-hitting sequence; thresholds 8 / 10 / 20 / 25; NA and constant data | `tests/testthat/test-spc.R` |
| Cp, Cpk, Pp, Ppk one- and two-sided; the Bissell interval; variance components on unbalanced lots | `test-spc.R` |
| Named-peak trends across two method versions of one lineage; the deciding analysis per column, retests, invalidated analyses, group means, lot levels; saved charts and frozen limits with their event; read-only refusal | `test-db-trend.R` |
| CSV and JSON snapshots on a fixture database (column order, missing values, Russian and Turkish text, UTC times); JSON against the shipped schema's required keys; ANDI round trip through `read_andi()`, the CDF-1 signature, `ncdf4` when installed | `test-export.R` |
| Every preset parses, has names in three languages and the golden lineages; `k_ratio` direction and problems; method from a preset; parameters of SRM 870 and Engelhardt; the Tanaka profile with a missing run; radar scaling | `test-testmix.R` |
| App: Trends page, charts, limits, report; LIMS dialog and Settings card; test-mix dialogs, column-card profile, Analyses parameters; the hooks on the Analyses, Lots and Products pages | `test-shiny-db-trends.R`, `test-shiny-db-export.R`, `test-shiny-db-testmix.R`, `test-shiny-db-p6-hooks.R` |
| Labels of control charts and test mixes in English, Russian and Turkish; fixed terms (control chart, capability, test mix, named peak) | `test-i18n-consistency.R`, `test-shiny-p3-i18n.R` |
| Desktop bundle: a control chart, CSV and JSON export, an ANDI file written and read back, the presets parsed | `desktop/app/selftest.R` (`LCQC.exe --selftest`) |

Not covered by automated tests (`manual_checks_1.4.0.md`): an exported ANDI file imported into a CDS or LIMS; the
Trends plots with their hover texts, the LIMS dialog's downloads and *New method from a test mix...* opening the new
draft, checked once in a browser; the Russian and Turkish texts read by a native speaker.
