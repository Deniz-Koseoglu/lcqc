# LCQC Phase 6 (parts 1-3): lot trending, LIMS exports, standard test mixes — specification

Scope (the user, 2026-12-25): "From Phase 6, implement parts 1, 2, and 3. Scrap the rest for now." Parts 4 (HSM)
and 5 (method-adjustment checker) and Phases 4 and 5 are out. Built **after Phase 3 WP5** (the app), on its pages.
LCQC stays a general system for any column manufacturer (placeholders, no branding) and for column QC only (no
sorbent data). Literature values below marked **(confirm)** are from memory and are checked against the primary
source in WP-D before any preset ships.

## For you: what Phase 6 gives you (one page)

* **Trends (control charts) per product.** A new **Database > Trends** page. Pick a part number, then a result of a
  named peak (for example *As of toluene*, *N/m of ethylbenzene*, *k of naphthalene*, *alpha naphthalene/toluene*).
  You see one point per tested column in test order, coloured by lot, with the centre line and control limits (mean
  ± 3 sigma), the specification limits, and points that break a run rule (one point outside the limits, 9 in a row
  on one side, 6 rising or falling) marked. Below it: a moving-range chart, a table per lot (n, mean, SD, %RSD,
  min, max), a lot chart (one point per lot), and the capability of the process (Cp, Cpk with its 95 % range, Pp,
  Ppk, how many columns were out of specification). Limits are first "trial limits" from the points shown; when you
  are happy you press *Set limits* (with a reason) and they stay fixed for everyone on the database until you
  change them. Every chart prints to a PDF trend report in English, Russian or Turkish and exports to CSV.
* **Exports for a LIMS.** *Export for LIMS…* on the Analyses, Lots and Batches pages writes the results of the chosen
  tests as **CSV** (one row per value, columns that never change order) or **JSON** (one object per test), both with
  a published, versioned layout (`schema_version = 1`) so your IT can map it once. Chromatograms export as
  **ANDI netCDF (.cdf)** files (ASTM E1947), the vendor-neutral format every CDS reads, with LCQC's peak table and
  peak names inside. Tab 9 gets a button to save the open chromatogram as .cdf too. Allotrope (ASM) is not built
  now (licence and size, see Part 2.5).
* **Standard test mixes.** *New method from a test mix…* on the Products & methods page creates a test method from
  a built-in recipe: **NIST SRM 870** (uracil, toluene, ethylbenzene, quinizarin, amitriptyline), the
  **Engelhardt** test and the **Tanaka** test (4 runs with 4 mobile phases). The peak names (EN/RU/TR), void marker,
  conditions and the parameters are filled in; you set the retention windows from one good run (as today) and add
  your own limits. Each column then shows its test-mix parameters, and for Tanaka the six-axis **radar plot**,
  alone or overlaid with other columns or the product's reference.
* **No database change.** No new tables and no change to migration 0002. Saved charts and frozen limits live in the
  database's settings (the `meta` table, like the certificate settings). Size: about **7 sessions**.

## 1. Facts checked in the repository (working tree of 2026-12-25)

* `lcqc_db_trend(db, metric, peak, lot, product, ids, include_invalid)` (R/db_analysis.R:1693): one metric over the
  current column-test analyses of a lot or product, **one point per analysis** ordered by `saved_at`, with n, mean,
  SD, %RSD, min, max. The app draws it with mean ± 3 SD (server_modules/db_analyses_server.R:176 `db_trend_figure`,
  Trend dialog :603-662, CSV :660) and on the Lots page (db_lots_server.R:220). Phase 2 spec 1624: "Control charts:
  Phase 6." No control limits, run rules, capability, per-column or per-lot view exist.
* Peak selectors (`.lcqc_peak_select_con`, R/db_analysis.R:1441): `rt`, `rrt`, `name` (vendor peak name), `no`,
  `min`, `max`. There is **no named-peak (method peak / `lineage_uid`) selector**, although the Phase 3 spec says
  lineage "matches peaks for lot statistics and trends" (method_peak DDL). Named peaks of the current evaluation:
  view `v_analysis_peak_named`; `lcqc_db_spec_results()` returns `peak_lineage` (R/db_eval.R:1100).
* The deciding analysis of a column: view `v_column_latest` (R/db_schema.R:397; only `purpose = 'column_test'`,
  retests resolved), helper `.lcqc_db_deciding()` (R/db_registry.R:869). Purposes are R-validated codes
  `column_test | reference | system_check | other` (R/db_codes.R:46, no CHECK).
* `lcqc_db_lot_stats()` (lot certificate, Phase 3 5.2, 1.4.1) is specified but **not written** (grep).
* Pair specifications read a stored pair result (`result_value()`, R/method_spec.R:714-724, 776-784), so `alpha`
  exists only for the pairs `chrom_sepf()` computed; a directed ratio of two named peaks that are not neighbours
  (Tanaka) has no metric today. `method_spec` refuses a `fixed` spec without a limit (DDL CHECK), so presets
  cannot ship limitless specs.
* `lcqc_db_method_definition_save()` takes a `lineage_uid` for a new peak and makes one only when none is given
  (R/db_methods.R:893); `method_peak` has `UNIQUE (version_id, lineage_uid)` only, so a lineage may recur across
  methods.
* Database-wide settings: `meta` key/value, written with `.lcqc_db_meta_set()` and logged as a `database` event
  (`lcqc_db_cert_settings()`, R/db_cert.R:132-166).
* ANDI: pure-R reader `read_andi()` (R/read_chrom.R:434: `ordinate_values`, `raw_data_retention`,
  `actual_sampling_interval`, `actual_delay_time`, `actual_run_time_length`, `retention_unit`, `detector_name`,
  `peak_retention_time|start_time|end_time|area|height|name`, 12 global attributes). A pure-R netCDF classic writer
  exists only as a **test helper** (`write_nc_classic()`, tests/testthat/helper-netcdf.R:9, fixed-size variables).
  `ncdf4` is in Suggests. `.lcqc` files keep the raw chromatogram bytes; `.lcqc_content_run_inputs()`
  (R/engine.R:709) and `.lcqc_engine_read()` (R/engine_args.R:225) recover the channel an analysis used.
* JSON: `jsonlite` in Imports; convention `toJSON(auto_unbox, null = "null", na = "null", digits = NA)`
  (R/batch.R:888). Zip: `.lcqc_zip_store()` (R/zip.R:62). App CSV: UTF-8 BOM + CRLF (`db_write_csv`,
  db_analyses_server.R:875).
* App pages: `LCQC_DB_PAGES` (ui_modules/db_ui.R:15): columns, batches, analyses, approvals, lots, products,
  registers, trace, settings; a page is `db_<page>_ui/server` found by name; new i18n files `zz_*.json` are merged
  automatically; help through `db_help_icon()` + helpfiles.json (WP5 plan, section 0).
* Test mixes: register `test_mix` (name, lot, expiry, composition; R/db_schema.R:230); method conditions keys
  include `mix` and `wl` (R/db_methods.R:10).

## 2. Part 1 — lot trending and control charts

### 2.1 Data: one point per column

`lcqc_db_trend()` gains two things (backwards compatible; defaults keep today's behaviour):

* **Named-peak selector** `peak = list(by = "named", lineage = "<uid>", lineage2 = NULL)`: the detected peak the
  analysis' **current evaluation** gave to that method peak (`analysis_ident` via `v_analysis_peak_named`); for a
  pair metric `lineage2` is the second peak. Not identified, or no evaluation -> no value, `flagged` with the reason
  ("no evaluation", "peak not found"). Old analyses join after *Evaluate against method version…* (Phase 3).
* `per = c("analysis", "column")`. `"column"`: the column's deciding analysis (`v_column_latest`); when it belongs
  to a valid replicate group, the **group mean** of the members' values (as the lot certificate, Phase 3 5.2).
  Points gain `column_id`, `serial`, `lot_id`, `lot_number`, `version_label`, `version_uid`, `g_number`, `n_inj`,
  `verdict`. `lot_level = c("own", "top")` groups by the column's lot or its top parent lot.
* Order of points: `injected_at` (UTC) when known, else `saved_at`; `x = "serial"` orders by serial number.
* This per-column core (`.lcqc_trend_column_values(con, ...)`) is what `lcqc_db_lot_stats()` of the 1.4.1 lot
  certificate reuses; it is not written twice.

New derived metric **`k_ratio`** (pair scope): `k(peak2) / k(peak)`, directed (peak2 is the numerator), from the
stored `k` of the two named peaks, whatever lies between them. Added to `lcqc_spec_metrics()` (source `derived`),
`lcqc_spec_eval()` (pair branch: `result_value("k", b) / result_value("k", a)`; missing peak -> the usual
problems), `lcqc_labels(lang, "metric")` and the trend. Usable in specifications and certificates (e.g. the
Tanaka and SRM 870 selectivities). No schema change (`method_spec.metric` is text).

### 2.2 Statistics (`lcqc_spc()`, pure, no database)

Individuals and moving-range chart (Shewhart; ISO 7870-2:2023; Montgomery, *Introduction to Statistical Quality
Control*), values x_1..x_n in test order, baseline B (default: the first min(25, n) points shown; a frozen set
after *Set limits*; points can be excluded from B with a reason):

* MR_i = |x_i − x_{i−1}| (i ≥ 2, both points in B for the baseline); MR̄ = mean of those.
* Centre x̄ = mean(x_B); sigma_w = MR̄ / d2, d2 = 1.128.
* UCL/LCL = x̄ ± 3 sigma_w; zone lines at ±1 and ±2 sigma_w. MR chart: UCL = D4·MR̄, D4 = 3.267; LCL = 0.
* Limits shown only with |B| ≥ 8; **provisional** (dashed, labelled) while |B| < 20.
* Lot chart: lot means m_j as an I-MR chart (one point per lot; Wheeler's choice when between-lot variation is
  part of the process; an X̄ chart with within-lot sigma would flag nearly every lot). Lot table: n_j, mean, s_j,
  %RSD_j = 100·s_j/|m_j| (n_j ≥ 2), min, max, failed columns. Variance components (one-way random effects):
  s_within² = pooled MS_within; s_between² = max(0, (MS_between − MS_within)/n0), n0 = (N − Σn_j²/N)/(g − 1).

Run rules (Nelson 1984, *J. Qual. Technol.* 16:237-239; Western Electric 1956), numbered as Nelson:

| # | rule | default |
|---|------|---------|
| 1 | one point beyond 3 sigma | on |
| 2 | 9 points in a row on one side of the centre | on |
| 3 | 6 points in a row steadily rising or falling | on |
| 4 | 14 points alternating up and down | off |
| 5 | 2 of 3 points beyond 2 sigma, same side | off |
| 6 | 4 of 5 points beyond 1 sigma, same side | off |
| 7 | 15 points in a row within 1 sigma | off |
| 8 | 8 points in a row beyond 1 sigma, either side | off |

A point is marked with the rules it completes (the last point of the run). Out-of-specification points are marked
separately (red) from out-of-control points (orange): they are different questions.

Capability (`lcqc_capability()`; ISO 22514-2; spec limits from the product's current approved method version:
the release spec with the same metric and lineage(s); a chart may override them, e.g. internal limits):

* Cp = (USL − LSL) / (6 sigma_w); Cpk = min(USL − x̄, x̄ − LSL) / (3 sigma_w); one limit only -> that side, Cp NA.
* Pp, Ppk: the same with the overall sample SD s.
* 95 % interval of Cpk (Bissell 1990, *Appl. Stat.* 39:331-340): Cpk ± 1.96·sqrt(1/(9n) + Cpk²/(2(n − 1))).
* Observed out of specification: count and % (values rounded to the spec's decimals with
  `lcqc_round_half_up()`, as verdicts are); expected ppm under a normal model from x̄ and s.
* Shapiro-Wilk p (`stats::shapiro.test`, 3 ≤ n ≤ 5000) shown; p < 0.05 adds "not normal: Cpk may mislead".
  Capability is not shown below n = 10 and is marked "few points" below n = 25. Specs with `limit_rule` other than
  `fixed` give no capability.

### 2.3 Saved charts and frozen limits (no schema change)

Meta key `trend:<product uid>` holds JSON `{"version": 1, "charts": [...]}`; each chart: `uid`, `metric`,
`peak_lineage`, `peak2_lineage`, `chart` (`columns` | `lots`), `x`, `rules`, `include_failed`, `spec_override`
(lower/upper or null), and `limits` (null = trial limits, or `{center, sigma, mr_bar, n, baseline_uids,
excluded: [{uid, reason}], set_by, set_at, reason}`). Numbers are kept as frozen (they stay what was set even if a
baseline analysis is later invalidated; then a note "baseline changed since the limits were set" and
*Recalculate*). Written in one write transaction (read-modify-write), logged as a `database` event with the reason;
read-only databases show charts with trial limits only.

### 2.4 Package API (R/trend_spc.R, R/db_trend.R)

```
lcqc_db_trend(db, metric, peak, lot = NULL, product = NULL, ids = NULL, include_invalid = FALSE,
              per = c("analysis", "column"), lot_level = c("own", "top"), x = c("date", "serial"))
lcqc_spc(x, baseline = NULL, limits = NULL, rules = c(1, 2, 3), lower = NA, upper = NA, decimals = NA,
         min_points = 8L, provisional_below = 20L)        # class "lcqc_spc": points, limits, capability
lcqc_capability(x, lower = NA, upper = NA, sigma_within = NULL, decimals = NA, conf = 0.95)
lcqc_trend_lots(points)                                    # per-lot table + attr "variance"
lcqc_db_control_chart(db, product, metric, peak, chart = c("columns", "lots"), from = NULL, to = NULL,
                      include_failed = TRUE, x = c("date", "serial"), rules = NULL, limits = NULL)
lcqc_db_trend_charts(db, product, charts = NULL, reason = NULL)   # get, or set saved charts / frozen limits
lcqc_control_chart_plot(cc, lang = "en")                   # ggplot: I chart over MR chart
lcqc_trend_report(charts, file, lang = c("en", "ru", "tr"))   # PDF: plots, lot table, capability, rule hits
```

### 2.5 App: Database > Trends (new page `trends`, after Lots, icon `chart-area`)

Left: product picker (part number, name), the product's saved charts, *Add chart* (metric picker grouped by scope
from `lcqc_spec_metrics()`; peak and second peak from the named peaks of the product's method versions, by
lineage; preset: one chart per release spec of the current version). Right: plotly I chart (lots as alternating
bands, version changes as vertical lines, points hollow when flagged, hover = serial, lot, A-/G-number, value,
rules), MR chart, lot chart and lot table, capability box, rule-hit list (click opens the analysis), date range,
include failed, rules, *Set limits…* / *Clear limits…* (reason; `db_write_button`), CSV, *PDF report*. Links: Products
page product detail *Trends*; Lots page lot header *In product trend* (the lot highlighted); the Analyses page Trend
dialog gains the named-peak selector and *Open as control chart*. The quick trend's mean ± 3 SD stays as it is.

## 3. Part 2 — exports for a LIMS

### 3.1 Results: one internal export object, two writers

`lcqc_db_export()` builds one object for the chosen analyses (ids, or product / lot / batch / serial / dates;
current only by default) and writes it as CSV or JSON. `schema = "lcqc-results"`, `schema_version = 1`.

**JSON** (UTF-8, numbers as JSON numbers with 15 significant digits, `null` for missing, times ISO 8601 UTC `Z`):

```
{ "schema": "lcqc-results", "schema_version": 1, "exported_at", "exported_by", "lcqc_version", "database_uid",
  "units": {"<metric>": "<unit>", ...},
  "analyses": [ { "analysis_uid", "a_number", "purpose", "current", "saved_at", "injected_at", "sample_name",
      "sample_id", "analyst", "instrument", "test_mix": {"name", "lot_number"},
      "column": {"column_uid", "serial", "part_number", "product_name", "lot_number", "lot_uid"},
      "method": {"name", "version_no", "version_uid", "settings_sha256"} | null,
      "batch": {"b_number", "batch_uid"} | null, "group": {"g_number", "group_uid", "injection_no"} | null,
      "verdict", "verdict_source", "auto_verdict", "spec_source", "flags": [],
      "conditions": {...}, "column_dimensions": {"len_mm", "id_mm", "dp_um"},
      "peaks": [ {"peak_no", "vendor_name", "named_peak": {"seq", "name", "lineage_uid", "role"} | null,
                  "rt", "rt_start", "rt_end", "height", "area", "area_pct", "results": {"<metric>": value}} ],
      "pairs": [ {"peak_no", "peak2_no", "results": {...}} ], "column_results": {...},
      "specs": [ {"seq", "metric", "scope", "peak_lineage", "peak2_lineage", "lower", "upper", "lower_incl",
                  "upper_incl", "unit", "decimals", "value", "value_printed", "pass", "problem", "severity"} ],
      "files": [ {"name", "sha256", "role"} ],
      "certificate": {"number", "revision", "status", "verification_code"} | null } ] }
```

**CSV** (long: one row per value; RFC 4180; UTF-8 **without BOM**, comma, `.` decimal, CRLF; empty = missing;
options `sep`, `bom`). Fixed columns, in this order: `schema_version, analysis_uid, a_number, serial, part_number,
lot_number, method_name, method_version, batch_number, group_number, injection_no, injected_at, saved_at, verdict,
verdict_source, row_type (peak|pair|column|spec), peak_no, peak2_no, peak_name, peak_lineage_uid, peak2_name,
peak2_lineage_uid, metric, value, unit, value_printed, spec_lower, spec_upper, pass, problem, severity`.

Versioning: adding optional JSON fields, new metric codes or new CSV columns **at the end** keeps version 1;
removing, renaming or changing a meaning makes version 2, and `schema_version = 1` stays writable for one minor
release. Shipped documentation: `inst/schemas/lcqc-results-1.schema.json` (JSON Schema 2020-12) and
`inst/schemas/lcqc-results-1.csv.md` (columns, types, units). Snapshot tests freeze both layouts.

### 3.2 Chromatograms: ANDI netCDF writer (ASTM E1947)

`R/netcdf_write.R`: the test helper's writer moved into the package as `.nc_write_classic()` (CDF-1, fixed-size
variables; pure R, no dependency). `lcqc_write_andi()` writes:

* Global attributes: `dataset_completeness` (`C1` or `C1+C2` with a peak table), `aia_template_revision`,
  `netcdf_revision`, `languages`, `dataset_origin` ("LCQC <version>"), `dataset_date_time_stamp` (export time),
  `injection_date_time_stamp` (acquired; `YYYYMMDDHHMMSS±ZZZZ`, as `read_andi()` parses), `experiment_title`,
  `operator_name`, `separation_experiment_type` ("liquid chromatography"), `company_method_name` (method name and
  version), `sample_name`, `sample_id`, `sample_type`, `detector_name`, `detector_unit`, `retention_unit`
  ("Seconds"), `source_file_reference` (original file name). Exact attribute names and the required set are
  checked against E1947 in WP-C **(confirm)**.
* Variables: `ordinate_values` (float, `point_number`; attribute `uniform_sampling_flag`), `actual_sampling_interval`,
  `actual_delay_time`, `actual_run_time_length` (s), `detector_minimum_value`, `detector_maximum_value`;
  `raw_data_retention` (s) only when sampling is not uniform. Peak table (category 2): `peak_retention_time`,
  `peak_start_time`, `peak_end_time` (s), `peak_height`, `peak_area`, `peak_area_percent`, `peak_name`
  (`peak_number` × `_32_byte_string`, UTF-8 cut on a character boundary): LCQC's final peaks, named by the current
  evaluation's method peaks, else the vendor's name.
* Signal: **raw** (the channel the analysis used, before baseline correction and smoothing; via
  `.lcqc_content_run_inputs()` + `.lcqc_engine_read()`); `signal = "processed"` writes LCQC's corrected signal.

### 3.3 Package API (R/export.R, R/netcdf_write.R)

```
lcqc_db_export(db, file, format = c("csv", "json"), ids = NULL, product = NULL, lot = NULL, batch = NULL,
               serial = NULL, from = NULL, to = NULL, current_only = TRUE, sep = ",", bom = FALSE,
               schema_version = 1L)
lcqc_export_schema(format = c("json", "csv"), version = 1L)        # path of the shipped schema document
lcqc_write_andi(chrom, file, peaks = NULL, meta = list(), precision = c("float", "double"))
lcqc_db_export_andi(db, ids, dir = NULL, zip = NULL, signal = c("raw", "processed"),
                    name = "{a_number}_{serial}.cdf")              # returns an index data.frame
```

### 3.4 App

*Export for LIMS…* (dialog: CSV / JSON / ANDI .cdf (zip); the selection or every row of the current filter) on the
Analyses page toolbar, the Batches page detail and the Lots page lot header. Settings page card *LIMS export*
(default format, separator, BOM; per-PC preferences). Tab 9: *Save chromatogram as ANDI (.cdf)* for the open
analysis (`lcqc_write_andi()` on the loaded chromatogram and peak table). No automatic drop folder (D6).

### 3.5 Allotrope ASM (deferred)

Not built. Without reading the current terms (not done here) the licence cannot be confirmed: to my knowledge the
Allotrope Foundation has published the ASM JSON schemas for wider use and an open-source converter exists
(Benchling's `allotropy`), but whether non-members may implement and ship an ASM writer freely, and which
liquid-chromatography schema release to target, must be read from the Foundation's licence first. ASM is also
large and still versioned frequently, and no LCQC user has asked for it; CSV/JSON plus ANDI covers LIMS import.
Recommendation: **defer**; the export object of 3.1 is the single source, so an ASM writer is a later add-on.

## 4. Part 3 — standard test mixes

### 4.1 Presets (data files, no schema change)

`inst/testmixes/<preset>.json`: `preset`, `title` (en/ru/tr), `reference` (citation), `kind` (`release` |
`characterisation`), `runs[]`: `run`, `title`, `conditions` (mp, temp, flow, wl, inj; method condition keys),
`solutes[]` (`key`, `name` en/ru/tr, `cas`, `role` void|analyte, `order` expected elution order), `params[]`
(`key`, labels, `metric`, `peak`, `peak2`, meaning). **Deterministic lineages**: each solute's `lineage_uid` =
first 32 hex of SHA-256 of `lcqc-testmix/<preset>/<run>/<solute key>` (`lcqc_testmix_lineage()`), so every
method made from a preset, in any product, carries the same lineage for that solute and run, and parameters and
profiles are found by lineage without a new column.

**NIST SRM 870** (column performance test mixture; Sander and Wise, NIST). Solutes: uracil (void), toluene,
ethylbenzene, quinizarin, amitriptyline (usual order; amitriptyline moves on active phases, so windows come from
the lab's own run). Conditions as printed on the certificate (about 80:20 methanol/aqueous phosphate buffer
pH 7, 1 mL/min, 254 nm; **confirm**). The certificate's own values are concentrations of the mixture; LCQC uses
none of them (it does not quantify). Parameters: k(ethylbenzene); alpha = k(ethylbenzene)/k(toluene) (methylene
selectivity); N and N/m of ethylbenzene (efficiency); Tf/As of amitriptyline (silanol activity, basic solute) and
of quinizarin (metal activity, chelating solute). Kind: `release` (it can be the product's QC test).

**Engelhardt test** (Engelhardt and Jungheim, *Chromatographia* 29 (1990) 59-68). One run, methanol/water 55:45
(w/w), 40 °C **(confirm)**; solutes thiourea (void), aniline, phenol, o-, m-, p-toluidine, N,N-dimethylaniline,
ethyl benzoate, toluene, ethylbenzene **(confirm the list)**. Parameters: k(ethylbenzene) (hydrophobicity);
k(ethylbenzene)/k(toluene) (hydrophobic selectivity); k(aniline)/k(phenol) (silanol activity: aniline after phenol
and tailing indicate silanol interaction); As of aniline and N,N-dimethylaniline; Rs between the toluidines
(informative). Kind: `characterisation`.

**Tanaka test** (Kimata et al., *J. Chromatogr. Sci.* 27 (1989) 721-728; as extended by Euerby and Petersson,
*J. Chromatogr. A* 994 (2003) 13-36). 40 °C, 1 mL/min (4.6 mm), UV 254 nm; void marker uracil by default (D9).
Four runs, so **four methods** (each its own mobile phase and named peaks):

| run | mobile phase | solutes | parameters |
|-----|--------------|---------|------------|
| 1 | methanol/water 80:20 | butylbenzene (BB), pentylbenzene (PB), o-terphenyl (O), triphenylene (T) | k_PB (hydrophobicity, surface coverage); alpha_CH2 = k_PB/k_BB (hydrophobic selectivity); alpha_T/O = k_T/k_O (shape selectivity) |
| 2 | methanol/water 30:70 | caffeine (C), phenol (P) | alpha_C/P = k_C/k_P (hydrogen-bonding capacity) |
| 3 | methanol/20 mM phosphate pH 7.6, 30:70 | benzylamine (B), phenol (P) | alpha_B/P pH 7.6 (total ion-exchange capacity) |
| 4 | methanol/20 mM phosphate pH 2.7, 30:70 | benzylamine (B), phenol (P) | alpha_B/P pH 2.7 (acidic ion-exchange capacity) |

(The user's note "alpha_C/P at pH 2.7 and 7.6" is read as: alpha_C/P is measured once, unbuffered; alpha_B/P is the
one measured at pH 7.6 and 2.7.) Each alpha is `k_ratio` (2.1), directed as in the table. The **profile** of a
column takes, per run, its newest current analysis whose identification holds that run's lineages; duplicate
injections (replicate group) give means. The **radar plot** has the six axes k_PB, alpha_CH2, alpha_T/O,
alpha_C/P, alpha_B/P 7.6, alpha_B/P 2.7; scaling `auto` (each axis 0 to 1.1 × the largest value plotted) or
`fixed` ranges given by the user; up to 8 columns overlaid, the product's reference column dashed. Kind:
`characterisation`.

Characterisation runs are recorded with purpose `other` (the Save dialog preselects it when the linked method
came from a characterisation preset), so they never become a column's deciding release test.

### 4.2 Making a method from a preset

`lcqc_db_method_from_testmix()` creates the test method (name from the preset, editable) and a **draft** version
with the current workbench settings (as *New version from current settings*), the preset conditions, and the named
peaks with their lineages. When a chromatogram is loaded, the preset solutes are matched to detected peaks in
expected order (void = first peak with k < 0.3, then the largest peaks in retention order) and windows are set to
tR ± 3 % (Phase 3 2.5); the user confirms in the method editor. Specifications: none are shipped (a `fixed` spec
needs a limit, and limits are the manufacturer's); the editor's *Add parameters as info specs* adds the preset's
parameters with limits the user types. Optionally registers the test mix (`test_mix`: name, lot, expiry).

### 4.3 Package API (R/testmix.R)

```
lcqc_testmix_presets()                               # data.frame(preset, run, title, kind, n_solutes, reference)
lcqc_testmix_preset(preset, run = NULL)              # the parsed preset
lcqc_testmix_lineage(preset, run, solute)
lcqc_testmix_peaks(preset, run, summary = NULL)      # method_peak rows for lcqc_db_method_definition_save()
lcqc_db_method_from_testmix(db, preset, run, name = NULL, settings, summary = NULL, conditions = NULL)
lcqc_testmix_params(summary, ident, preset = NULL)   # data.frame(preset, run, param, value, peaks, problem)
lcqc_db_testmix_profile(db, columns, preset)         # one row per column x parameter, with the analyses used
lcqc_testmix_radar(profile, scale = c("auto", "fixed"), ranges = NULL, lang = "en")   # ggplot
lcqc_testmix_report(profile, file, lang = c("en", "ru", "tr"))                         # PDF, radar + table
```

### 4.4 App

Products & methods: *New method from a test mix…* (preset and run picker; then the method editor of WP5).
Column card: *Test-mix profile* section, shown only when the column has such analyses (parameter table; Tanaka
radar, plotly `scatterpolar`). Analyses page: *Test-mix parameters* on a selection (table; radar overlay for
Tanaka). Trends page: any test-mix parameter is a chart (`k_ratio` or `k` of named peaks).

## 5. Data model

None in the schema; migration 0002 untouched. Additions are codes and data only: metric code `k_ratio`
(`lcqc_spec_metrics()`, labels), meta keys `trend:<product uid>`, preset files with deterministic lineages,
label groups. Phase 6 ships in 1.4.0 together with Phase 3 (decided 2026-12-25), so no released LCQC ever meets
`k_ratio` unknown.

## 6. i18n, help, tests

* Labels (`lcqc_labels()`, EN/RU/TR): `metric` gains `k_ratio`; new groups `spc_rule` (8 rules), `spc_stat`
  (centre, UCL, LCL, sigma within, Cp, Cpk, Pp, Ppk, provisional, few points, not normal), `testmix` (preset and
  run titles, solute names, parameter labels). RU: "контрольная карта", "индекс воспроизводимости Cpk"; TR: "kontrol
  kartı", "süreç yeterlilik indeksi (Cpk)"; reviewed by a QC-literate native speaker with Phase 3's Q9. PDFs use
  the decimal comma on RU/TR, as certificates.
* App: `www/i18n/zz_p6_trends.json`, `zz_p6_export.json`, `zz_p6_testmix.json` (no key repeated across files);
  help `db_trends_help`, `db_export_help`, `db_testmix_help` in `help_mds/*_{en,ru,tr}.md`, registered in
  helpfiles.json.
* Tests (no browser tests; package tests on fixtures from helper-db.R / helper-p3.R):
  * `test-spc.R`: I-MR limits against a hand-computed example; each Nelson rule with a hitting and a non-hitting
    sequence; Cp/Cpk/Pp/Ppk one- and two-sided; Bissell interval; thresholds 8/10/20/25; NA and constant data;
    variance components on unbalanced lots.
  * `test-db-trend.R` (extended): named selector across two method versions (same lineage), per-column deciding
    analysis, retest, invalidated, group mean, lot levels, frozen limits round trip with the `database` event,
    read-only refusal.
  * `test-export.R`: CSV and JSON snapshots on a fixture database (order of columns, NA, RU/TR text, UTC times);
    JSON structure checked against the shipped schema's required keys; ANDI round trip through `read_andi()`
    (time, signal at float precision, peaks, names, attributes), CDF-1 signature, `ncdf4` read when installed.
  * `test-testmix.R`: every preset parses, has EN/RU/TR names and golden lineages; `k_ratio` direction and
    problems; method from preset on a synthetic run; parameters for SRM 870 / Engelhardt; Tanaka profile from four
    analyses incl. a missing run; radar data scaling.
  * App: `test-shiny-db-trends.R`, `test-shiny-db-export.R`, `test-shiny-db-testmix.R` (testServer).

## 7. Work packages (order: A, then B/C/D in parallel, then E1/E2/E3 in parallel, then F)

| WP | content | size (sessions) |
|----|---------|-----------------|
| A | Shared core: named selector, `per = "column"` core, `k_ratio` (spec metric, evaluation, labels), tests | 0.5 |
| B | Trending package: `lcqc_spc()`, `lcqc_capability()`, lot table, `lcqc_db_control_chart()`, meta charts, plot, PDF report | 1.25 |
| C | Exports package: export object, CSV/JSON v1, schema documents, snapshots; netCDF writer, `lcqc_write_andi()`, `lcqc_db_export_andi()`; E1947 attribute check | 1.25 |
| D | Test mixes package: literature check of the three presets (confirm items), preset files, lineages, method from preset, parameters, Tanaka profile, radar, report | 1.25 |
| E1 | App Trends page and links (Products, Lots, Analyses trend dialog) | 0.75 |
| E2 | App exports: dialog on three pages, Settings card, tab-9 ANDI button | 0.5 |
| E3 | App test mixes: new method from preset, column-card profile, Analyses action, purpose preselection | 0.75 |
| F | Help pages EN/RU/TR, i18n review, NEWS (in 1.4.0), full test run | 0.5 |

Total about **6.75 sessions**. Released in **1.4.0** together with Phase 3 (decided 2026-12-25; no migration of its
own; `min_reader_schema` unchanged). Phase 3's WP6 (release integration) follows Phase 6.

## 8. Decisions (recommended defaults; none blocks a work package)

* **D1 Point per column**: the deciding test (group mean for groups), failed columns included; option: every test.
* **D2 Lot grouping**: the column's own lot; option: top parent lot.
* **D3 Run rules**: Nelson 1, 2, 3 on; others selectable per chart.
* **D4 Limits**: trial limits from the first 25 points until *Set limits*; frozen limits are shared on the database
  (meta), with reason and event.
* **D5 `k_ratio`**: added, in 1.4.0 (Q1 decided).
* **D6 LIMS delivery**: manual export and scripted `lcqc_db_export()` (Rscript, task scheduler); no automatic drop
  folder now.
* **D7 CSV dialect**: UTF-8 without BOM, comma, CRLF, long layout; options for BOM and `;`.
* **D8 ANDI signal**: raw signal of the channel used, LCQC's peak table and names; float values.
* **D9 Tanaka void marker**: uracil (editable per method, thiourea possible).
* **D10 Engelhardt**: the 1990 original (no later variant) once the confirm items are checked.
* **D11 Allotrope ASM**: deferred (3.5).
* **D12 Characterisation runs**: purpose `other`, never deciding; SRM 870 may be either.

## 9. Questions for the user — DECIDED 2026-12-25

The user: "1) Yes. 2) No. 3) Sure. 4) One combined 1.4.0 release". So: Q1 `k_ratio` in 1.4.0; Q2 no automatic
export folder; Q3 SRM 870, Tanaka and Engelhardt; Q4 Phase 6 is released in 1.4.0 together with Phase 3 (one
release, one desktop build). The questions as asked:

* **Q1** Put `k_ratio` (directed ratio of two named peaks' k) into 1.4.0 while WP5 is still open, so no 1.4.x PC
  ever meets it unknown? Default: yes if 1.4.0 is unreleased at WP-A, as a code-only change after WP5's last wave
  (it must not collide with WP5 agents editing R/method_spec.R).
* **Q2** Do you want an automatic export folder for your LIMS (every saved test written as JSON)? Default: no.
* **Q3** Are SRM 870 / Tanaka / Engelhardt the right three, or does a customer use another standard mix (e.g. a
  pharmacopoeial system-suitability mix) that should be a preset too? Default: these three; adding one later is a
  data file.

## 10. Risks

* **Literature values transcribed wrongly** (conditions, solute lists): WP-D starts with a check against the NIST
  certificate, Kimata 1989, Euerby 2003 and Engelhardt 1990; presets cite their source; methods stay editable.
* **Cpk misread**: non-normal data (plate counts are skewed) and small n; normality note, n thresholds, interval
  shown, Ppk beside Cpk.
* **Limits from too few columns**: provisional marking below 20 baseline points, none below 8.
* **ANDI files another CDS refuses**: round trip with `read_andi()` and `ncdf4`; ask a user to import one file into
  their CDS/LIMS before release.
* **Export layout drift**: snapshot tests fail on any change; the versioning rule of 3.1.
* **1.4.x PCs and `k_ratio`**: incomplete, never pass (5); Q1 removes the gap.
* **Large products** (thousands of columns): one query per chart on indexed columns; plot capped at 5,000 points
  with a note.
* Phase 3 section 11 hooks are being removed; nothing here uses them.
