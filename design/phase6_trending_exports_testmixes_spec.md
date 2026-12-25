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

*Implementation note (Phase 6 wave 1, 2026-12-25), WP-A.* `lcqc_db_trend()` moved to R/db_trend.R (same export and
defaults). `per = "analysis"` points gain `flag` (last column; the reason text). `per = "column"` points: `column_id,
serial, lot_id, lot_number, product_id, part_number, analysis_id, a_number, g_number, n_inj, version_label ("<method>
v<no>": the group's version, else the evaluation's, else the analysis'), version_uid, saved_at, injected_at, tested_at
(injected_at, else saved_at), verdict, value, peak_no, peak2_no, n_match, flagged, flag`; untested columns are left out.
Named selector `list(by = "named", lineage, lineage2 = NULL, label = NULL)` (label for display) also works in
`lcqc_db_peak_select()` and `lcqc_db_analyses(key_metrics =)`; flags "no evaluation", "peak not found", "no value",
"needs two named peaks" (k_ratio without lineage2 or with another selector). A pair metric without lineage2 takes the
pair ending at the named peak. `.lcqc_trend_column_values(con, columns, metric, peak)` returns every given column
(untested: flag "no test", n_inj 0) with `top_lot_id/number, group_id, version_id`; a valid group gives the mean of its
current members, none if one has none. k_ratio: `lcqc_spec_metrics()` row (pair, unit "", source "derived"),
`lcqc_spec_eval()` k(peak2)/k(peak) (non-finite, e.g. k(peak) = 0, -> no value), `.lcqc_metric_step("k_ratio")` =
"retf" (R/db_methods.R), `.lcqc_metric_scope()` also reads `lcqc_spec_metrics()`. Label hook: `.lcqc_label_table()`
binds the rows of R/trend_labels.R, R/export_labels.R (empty) and R/testmix_labels.R. Deviations: with
`per = "analysis"`, `x = "date"` still orders by saved_at (1.3 behaviour, app CSV unchanged); `lot_level` acts only with
`per = "column"`, `include_invalid` only with `per = "analysis"`; with `per = "column"`, `ids` selects the columns of
those analyses and each point is the column's deciding analysis.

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

*Implementation note (Phase 6 wave 1, 2026-12-25), WP-B.* Built as above with extra arguments `lcqc_spc(exclude,
lower_incl, upper_incl)`, `lcqc_capability(lower_incl, upper_incl)`, `lcqc_db_control_chart(spec = list(lower, upper,
decimals), lot_level)`, `lcqc_control_chart_plot(max_points = 5000L)`. `lcqc_spc()` returns `points(i, value, baseline,
excluded, mr, mr_out, rules, ooc, oos)`, `limits(center, sigma, mr_bar, ucl, lcl, z1_*, z2_*, mr_ucl, mr_lcl, n, n_mr,
shown, provisional, frozen, d2, D4)`, `capability`, `notes`. Below 8 baseline points the limits are NA (centre and
sigma kept); sigma 0 checks no rule (note `no_variation`); rules 5/6 mark a point only when it is itself beyond the
zone; ties break runs. Out of specification: the value rounded half up to the decimals against the limits as they are
(gate fix: as `lcqc_spec_eval()` gives verdicts; the limits were rounded too). `lcqc_capability()`: indices NA below
n = 10, "few_points" below 25, Shapiro-Wilk 3..5000. `lcqc_trend_lots()`: `lot_id, lot_number, n_columns, n, mean, sd,
rsd, min, max, n_failed, first, last` + attr `variance` (g, N, n0, df/ms between/within, sd_within, sd_between,
sd_total). `lcqc_db_control_chart()` (class `lcqc_control_chart`): point uids are the deciding analyses' uids (columns)
or lot uids (lots); spec = the release spec of the default method's approved version with the same metric and
lineage(s) (k_ratio directed; a pair without lineage2: the spec whose peak2 is the named peak); a limit rule other than
`fixed` -> no limits, note `spec_rule`; `chart = "lots"` computes capability on the column values and marks no OOS;
`baseline_changed` when a baseline uid is no longer among the product's points with a value (lots: presence only);
`cc$freeze` is ready to save. `lcqc_db_trend_charts()`: merge by uid in one write transaction, `delete = TRUE`
removes, set_by/set_at/reason filled when limits change (kept when the same limits are saved again), one
`database`/`update` event with `{key, charts: [{uid, action, metric, limits set|cleared, center, sigma, mr_bar, n}]}`,
nothing written when nothing changed, frozen limits from < 8 points refused, read-only refused. Plot: one ggplot, I and
MR as `facet_grid` rows (no patchwork in Imports), lots as bands, version changes as lines, OOC orange, OOS red,
provisional dashed. Report: A4 cairo_pdf, family "sans", refuses without cairo (`render_failed`), decimal comma and
DD.MM.YYYY in RU/TR. Labels: `spc_rule` "1".."8" (Nelson), `spc_stat` 75 codes. Sources: d2 = 1.128, D4 = 3.267
(Montgomery App. VI; ISO 7870-2:2023 Table 2); Nelson 1984; Bissell 1990; variance components checked against
`anova(lm())`.

### 2.5 App: Database > Trends (new page `trends`, after Lots, icon `chart-area`)

Left: product picker (part number, name), the product's saved charts, *Add chart* (metric picker grouped by scope
from `lcqc_spec_metrics()`; peak and second peak from the named peaks of the product's method versions, by
lineage; preset: one chart per release spec of the current version). Right: plotly I chart (lots as alternating
bands, version changes as vertical lines, points hollow when flagged, hover = serial, lot, A-/G-number, value,
rules), MR chart, lot chart and lot table, capability box, rule-hit list (click opens the analysis), date range,
include failed, rules, *Set limits…* / *Clear limits…* (reason; `db_write_button`), CSV, *PDF report*. Links: Products
page product detail *Trends*; Lots page lot header *In product trend* (the lot highlighted); the Analyses page Trend
dialog gains the named-peak selector and *Open as control chart*. The quick trend's mean ± 3 SD stays as it is.

*Implementation note (Phase 6 wave 2, 2026-12-25), E1.* `ui_modules/db_trends_ui.R`, `server_modules/db_trends_server.R`
(page after Lots in `LCQC_DB_PAGES`). Chart list = saved charts (`lcqc_db_trend_charts()`) plus charts made in the
session, marked "not saved" (lock icon when limits are fixed). *Add chart*: metrics from `lcqc_spec_metrics()` grouped
peak / pair / column (no replicate scope); peaks = named peaks of all versions of the product's default method by
lineage (newest name, RU/TR names when given); `k_ratio` refuses without a second peak. Controls: per column / per lot,
order date / serial, From / To, include failed, rules 1-8. Plotly I chart (`db_trend_cc_figure()`: lots as bands, the
highlighted lot yellow, version changes purple dotted, limits dashed while provisional, OOS red, OOC orange, flagged
hollow, excluded diamond), MR chart, capability table, rule-hit list (a row opens the analysis, or the lot on a lot
chart; a click on a plot point does nothing), lot table with SD within / between. Writes through `db_write_button`
and `db_call(lcqc_db_trend_charts, ..., reason, write = TRUE)`: *Save chart...*, *Set limits...* (refused below 8
baseline points; the points left out of the baseline share the one change reason), *Clear limits...*, *Remove
chart...* (`delete = TRUE`; an unsaved chart is just dropped). Fixed limits apply only to the chart kind they were set
on. Read-only database: trial limits only (as 2.3; superseded below), write buttons off. *Export CSV* (`db_trend_csv()`), *PDF report*
(every listed chart). Links arrive as `session$userData$lcqc_db_trend_open` + `db_navigate("trends", kind = "product")`:
Products (*Trends* in the product detail header), Lots (*In product trend* per product of the lot; Results gain *Named
peak of the method* with `per = "column"`, and `k_ratio`), Analyses (Trend dialog: named peak, `k_ratio`, *Open as
control chart*; the Key metrics dialog has no `k_ratio`, as it has no named-peak selector).

*Implementation note (user decisions of 2026-12-25, unit U-TESTMIX).* **Read-only database (answer 6, "switch"):** the
page shows a chart's saved (frozen) limits on a read-only database too (`make_cc()` no longer drops them), trial limits
only when none are saved; this supersedes the read-only sentences of 2.3 and of the note above. The write buttons stay
off and refuse. **Limits from measured data (answer 5):** `lcqc_db_control_chart()` gains `spec_target`: the
specification of the product's current approved version with the chart's metric and lineage(s), of any severity (a
release one first; `.lcqc_cc_spec_row(any = TRUE)`), with `spec_uid, seq, severity, metric, scope, lower, upper,
lower_incl, upper_incl, decimals, limit_rule, unit, on_certificate, version_id, version_uid, version_label`; `cc$spec`
(the chart's LSL/USL) stays the release one only. *Charts from the specifications* now takes information
specifications too (the test-mix parameters are what is charted to set limits). A chart of the columns with a
`spec_target` shows *Propose specification limits...* (`db_write_button`; refused on a read-only database). The dialog
proposes `lcqc_spc_propose_limits(cc, type, sides)`: `"natural"` (default) = centre ± 3 sigma within of the chart's
limits (trial from the baseline, or the frozen ones), refused below 8 points (condition `lcqc_spc_propose`, reason
`too_few`; lot charts: reason `lots`), `provisional` below 20; `"range"` = smallest / largest value of the points not
excluded; `sides` both / lower / upper; rounded half up to the specification's decimals (else 2 significant digits of
sigma). The user edits the lower / upper boxes, chooses Release or Information and On certificate, gives a reason;
*Create draft version* calls `lcqc_db_method_spec_limits(db, spec_uid, lower, upper, decimals, severity,
on_certificate, reason, basis, into_draft)`: one write transaction, a new draft copied from the approved version
(`.lcqc_method_version_new_con(copy_from)`) with that specification's limits changed, change note "Specification limits
from measured data (<metric peaks>; <basis>): <reason>", an `update` event with `spec_limits` and the basis. When the
method already has a draft the dialog says so and writes into it (*Write into draft vN*, `into_draft = TRUE`: the
specification with the same metric and lineages; without it `draft_exists` is refused, as approving either draft
would drop the other's change). Refusals: `version_not_current`, `spec_rule` (not `fixed`), `definition` (the
editor's rules, e.g. a release spec without a limit), `spec_unchanged`, `spec_not_in_draft`. Approval stays in
Products & methods. New keys in `www/i18n/zz_p6_limits.json`.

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

*Implementation note (Phase 6 wave 1, 2026-12-25), WP-C.* `lcqc_db_export()` returns `invisible(file)` with attr
`n_analyses`. Internal for E2: `.lcqc_db_export_object()` (the one object), `.lcqc_export_csv()` /
`.lcqc_export_json()` (raw bytes), `.lcqc_csv_bytes(d, sep, bom)` (RFC 4180, CRLF, quoting only where needed),
`.lcqc_export_csv_cols` (the 31 v1 columns). Selection: all given conditions together; `current_only` (as
`lcqc_db_analyses()`) applies to `ids` too; order `saved_at, analysis_id`; dates on saved_at days. Times are written as
stored: `injected_at` carries `Z` only when the raw file gave a zone (JSON adds `injected_tz_known`). Spec rows give the
limits actually compared (computed limits, one-off sets applied). Extra optional JSON fields: per spec `peak_name`,
`peak2_name`, `peak_no`, `peak2_no`, `limit_rule`; per analysis `injected_tz_known`. Replicate-group spec results are not
exported (members carry the group verdict). JSON pretty-printed, LF, `digits = I(15)`. Schema-1 (1.3.0) databases export
without evaluation, batch, group, spec or certificate parts (`batch =` selects nothing). `.nc_write_classic()` moved to
R/netcdf_write.R (CDF-1/CDF-2; size-0 dimension = UNLIMITED), with `.nc_utf8_cut()` and `.nc_andi_stamp()`;
tests/testthat/helper-netcdf.R calls it. ANDI: `netcdf_revision` "2.3", `languages` "English only",
`aia_template_revision` "1.0"; uniform sampling when every time is within 5 % of a step of the even grid (else
`raw_data_retention`, flag N); peak table only with >= 1 peak (`C1+C2`); `peak_name` cut to <= 31 bytes on a UTF-8
boundary; missing -> NC_FILL_FLOAT; `peak_area_percent` from areas when absent. `lcqc_db_export_andi()` index:
`analysis_id, a_number, serial, sample_name, file, path, n_points, n_peaks, problem`, attr `zip`; unreadable files get
`problem`. E1947 check: attribute and variable names confirmed against the open-source chromConverter ANDI writer
(`R/write_chroms.R`) and LCQC's `read_andi()`; NOT confirmed (E1947 text not reachable): `peak_area_percent`, the
`_32_byte_string` dimension, `operator_name`, `separation_experiment_type`, `company_method_name`,
`source_file_reference`, `dataset_origin`, and the mandatory set of C1/C2 (see 11).

### 3.4 App

*Export for LIMS…* (dialog: CSV / JSON / ANDI .cdf (zip); the selection or every row of the current filter) on the
Analyses page toolbar, the Batches page detail and the Lots page lot header. Settings page card *LIMS export*
(default format, separator, BOM; per-PC preferences). Tab 9: *Save chromatogram as ANDI (.cdf)* for the open
analysis (`lcqc_write_andi()` on the loaded chromatogram and peak table). No automatic drop folder (D6).

*Implementation note (Phase 6 wave 2, 2026-12-25), E2 and gate.* `utils/db_lims_export.R`. `db_lims_button()` is a plain
button: export is a read and works on a read-only database. Dialog: CSV / JSON / ANDI zip, scope, "Only analyses that
count" (lot and batch scopes, default on), separator and BOM (CSV), raw or processed signal (ANDI). The selection and
"every row of the current filter" (the rows the Analyses table query returned, at most 5000) are exported as listed
(`current_only = FALSE`). CSV / JSON bytes from `.lcqc_db_export_object()` + `.lcqc_export_csv()` / `.lcqc_export_json()`;
ANDI by `lcqc_db_export_andi(zip =)` inside the download (no background job); unreadable analyses are listed in a
warning. Per-PC preferences `lcqc_prefs_lims()` (`lims_format`, `lims_sep`, `lims_bom`; utils/db_prefs.R) and the
Settings card. Tab 9 (shown once a chromatogram is loaded): the chromatogram as read, peaks of `db_arm_live()`
(integration else detection, excluded peaks out) named by the armed identification, metadata of the file and tab 9;
`sample_type` is not set (no purpose before saving). Buttons: Batches detail (E2), Analyses toolbar after *Export
results (CSV)* and the Lots lot header after *History* (placed at the gate). Gate fix: "No chromatogram could be
written." is translated.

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

*Implementation note (user decision of 2026-12-25, answer 5; unit U-TESTMIX).* "Test mix methods should have universal
specification parameters; limits such as plate count can only be determined experimentally." So the preset's
parameters **are shipped as specifications, without limits**: `lcqc_testmix_specs(preset, run)` (exported) gives one
row per `params[]` entry (k, `k_ratio` selectivities, N, N/m, As, Rs ...) with `severity = "info"`, `lower = upper =
NA`, the preset's decimals, EN/RU/TR labels and `on_certificate = 0` (a value without a limit is not printed until it
gets one); `lcqc_db_method_from_testmix()` saves them with the named peaks (returns `specs`, `specs_saved`; when the
peaks are not saved, both go to the editor, which seeds the specifications with the peaks). **DDL (migration 0002
amended in place; 1.4.0 is not released):** `method_spec` `CHECK (lower IS NOT NULL OR upper IS NOT NULL OR limit_rule
<> 'fixed' OR severity = 'info')`; `.lcqc_def_specs_in()` (editor and `lcqc_db_method_definition_save()`) asks a limit of
release specifications only. **Evaluation:** `lcqc_spec_eval()` stores the value and `value_printed` of a fixed
specification without limits with `pass = NA` and no problem (neither pass nor fail); when none of the specifications
is a release one it raises the information flag `no_release_spec` (stage evaluation, not blocking; recomputed on
re-evaluation). **Verdict rule:** `lcqc_spec_verdict()` already gave `"incomplete"` when no release specification
decides; an approved preset version therefore evaluates its tests (identification, values: trends, profiles, Test-mix
parameters) with auto verdict `"incomplete"` + `no_release_spec`, never a pass, and the certificate request refuses
(`cert_rule` `incomplete`). The Products page's Approve dialog says so for a version with information specifications
only. Option (a) of 11 is not needed: the approved version is evaluated. The method editor's button is now *Add the
preset's parameters*: it adds the parameters that are not specifications yet, limits optional (empty: no limit, not on
the certificate). Limits are then set from measured data on the Trends page (2.5 note, `lcqc_spc_propose_limits()`,
`lcqc_db_method_spec_limits()`).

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

*Implementation note (Phase 6 wave 1, 2026-12-25), WP-D.* Preset files `format_version 1` with `sources`, `notes`,
`confirm[] {item, check}` (open literature items) and `cert {asym_metric, plate_metric, plates_per, res_metric}` (the
certificate choices the method gets, so psym/tplate/res run); runs are "1".."4"; Tanaka params carry `radar` (axis 1-6)
and `short` labels; checked on load. `lcqc_testmix_presets(lang)` -> `preset, run, title, preset_title, kind,
n_solutes, n_params, reference, confirm`; `lcqc_testmix_preset(preset, run)` with run: solutes carry `lineage_uid`;
`lcqc_testmix_lineage()` vectorised over solutes (golden values in the test computed outside R). `lcqc_testmix_peaks()`
adds `solute, cas, peak_no` and attr `unmatched`. `lcqc_db_method_from_testmix()` has extra `test_mix` (registers the
mix: composition = the run's solutes; sets condition `mix`) and `change_note`; default name made unique " (2)";
named peaks are saved only when every solute has a window, else returned for the editor (keep `lineage_uid`); three
write transactions (method, draft version, definition), peaks checked before the first. `lcqc_testmix_params()`
evaluates each parameter as a limitless info spec through `lcqc_spec_eval()` (problem `not_in_method` when the method
lacks the peak). `lcqc_db_testmix_profile()`: any purpose; newest by injected_at else saved_at; valid group -> mean;
"no analysis" for a missing run; analyses **without an evaluation** whose version holds the run's lineages are
identified here (`.lcqc_testmix_unevaluated()`, stored peak table + the version's named peaks), because
`lcqc_db_record()` evaluates only non-draft versions with specifications (see 11). Radar: extra `reference` (dashed);
an axis missing from fixed `ranges` falls back to auto; Cartesian polygons; data in `attr(, "lcqc_radar")`. Report:
cairo_pdf A4 "sans", decimal comma and DD.MM.YYYY in RU/TR, extra `reference, scale, ranges`. Labels group `testmix`:
`preset:`, `run:`, `solute:`, `param:`, `axis:` (from the JSON files) and `term:` (report words). Literature check:
SRM 870 confirmed against the NIST certificate (issued 3 Feb 2026): solutes and CAS, methanol / 20 mmol/L potassium
phosphate pH 7.0 80:20 (v/v), 1 mL/min, **23 °C**, 1-2 µL, order uracil, toluene, ethylbenzene, then quinizarin /
amitriptyline either way, alpha = k(EB)/k(T), As of quinizarin and amitriptyline; no wavelength prescribed (preset
254 nm). Engelhardt: aniline before phenol with As < 1.3 on a good phase, methanol/water 55:45, 1 mL/min, 254 nm
(abstract, vendor notes). Tanaka: probe pairs, mobile phases, 1 mL/min, 254 nm (Merck application page; Petersson /
Euerby robustness study). Open items in each preset's `confirm` list and in 11.

### 4.4 App

Products & methods: *New method from a test mix…* (preset and run picker; then the method editor of WP5).
Column card: *Test-mix profile* section, shown only when the column has such analyses (parameter table; Tanaka
radar, plotly `scatterpolar`). Analyses page: *Test-mix parameters* on a selection (table; radar overlay for
Tanaka). Trends page: any test-mix parameter is a chart (`k_ratio` or `k` of named peaks).

*Implementation note (Phase 6 wave 2, 2026-12-25), E3 and gate.* `utils/db_testmix.R`. *New method from a test mix...*
(methods toolbar, `db_write_button`, schema 2 only; placed at the gate): preset / run picker showing kind, solutes,
conditions, the preset's open `confirm` items and, for Tanaka run 4, the benzylamine-near-void warning; name (empty =
preset title), "Set the peak windows from the loaded chromatogram", optional test-mix lot / expiry ->
`lcqc_db_method_from_testmix()`. When `peaks_saved` is FALSE the method editor gets the peaks with their lineages as
unsaved edits (`editor$seed()`); the new method and version rows are then selected through DT proxies
(`db_testmix_select_new()`, not testable without a browser; otherwise the user clicks the row). Method editor,
Specifications: *Add parameters as info specs* (only when the named peaks hold preset lineages; one limit box per
parameter, empty boxes skipped, severity info, decimals and EN/RU/TR labels of the preset) = option (b) of 11; option
(a) not built. Analyses: *Test-mix parameters* (placed at the gate; wide table, CSV, Tanaka radar of <= 8 columns, the
analyses of one column averaged; uses the package internals `.lcqc_named_values`, `.lcqc_testmix_unevaluated`,
`.lcqc_testmix_param_rows`, `.lcqc_testmix_all`, `.lcqc_testmix_solutes`). Column card (schema 2): *Test-mix profile*
when a preset profile has `n_inj > 0`, plotly `scatterpolar`. Save dialog: purpose preselected `other` when the armed
version came from a characterisation preset (`db_testmix_purpose()`). `k_ratio` arming needed no change (`retf` step,
the void marker sets the dead-time fields, every kept peak gets k; `DB_ARM_PAIR_METRICS` unchanged; tested). The
table's flag texts have their own keys ("Run not measured", "Peaks not identified", "Named peak not found", "No value
computed").

## 5. Data model

One schema change (2026-12-25, answer 5): migration 0002 amended in place (1.4.0 is not released), `method_spec`
CHECK `lower IS NOT NULL OR upper IS NOT NULL OR limit_rule <> 'fixed' OR severity = 'info'`, so that an information
specification may have no limit; development databases made before must be recreated. Otherwise codes and data only: metric code `k_ratio`
(`lcqc_spec_metrics()`, labels), meta keys `trend:<product uid>`, preset files with deterministic lineages,
label groups. Phase 6 ships in 1.4.0 together with Phase 3 (decided 2026-12-25), so no released LCQC ever meets
`k_ratio` unknown.

## 6. i18n, help, tests

* Labels (`lcqc_labels()`, EN/RU/TR): `metric` gains `k_ratio`; new groups `spc_rule` (8 rules), `spc_stat`
  (centre, UCL, LCL, sigma within, Cp, Cpk, Pp, Ppk, provisional, few points, not normal), `testmix` (preset and
  run titles, solute names, parameter labels). RU: "контрольная карта", "индекс воспроизводимости Cpk"; TR: "kontrol
  kartı", "süreç yeterlilik indeksi (Cpk)"; reviewed by a QC-literate native speaker with Phase 3's Q9. PDFs use
  the decimal comma on RU/TR, as certificates. The user's term decisions of 2026-12-25 (Phase 3 spec section 8, table)
  hold here too: replicate group "группа повторных вводов" / "tekrar enjeksiyon grubu" (RU injection is "ввод", never
  "инжекция"); lot "партия" / "lot" (never "parti"); release "выпуск" / "serbest bırakma" ("Release test" =
  "Выпускное испытание" / "Serbest bırakma testi"); LCQC's certificate "паспорт" / "sertifika".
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

*Implementation note (Phase 6 wave 2, 2026-12-25), gate.* `zz_p6_trends.json` (45 keys), `zz_p6_export.json` (28),
`zz_p6_testmix.json` (38): every key in EN/RU/TR and in no other file; the three help pages are registered in
helpfiles.json. `test-shiny-p3-i18n.R` now also checks the `zz_p6_*` files, that every i18n file parses and is not
empty, and the three help keys; the shipped `translation.json` was regenerated with `merge_translation_jsons()` (3 726
keys, 114 new, none lost). `test-shiny-p3-foundation.R` expects ten Database pages. `test-shiny-db-p6-hooks.R` covers
the hooks placed at the gate (Analyses and Lots export, the Lots export on a read-only database, Test-mix parameters,
New method from a test mix on the Products & methods page).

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

## 11. What is left (after wave 2, 2026-12-25)

Parts 1-3 are built: the package in wave 1, the app, help pages, i18n and NEWS in wave 2 (implementation notes in 2.5,
3.4, 4.4 and 6). Wave 2 gate: hooks of E2 / E3 placed on the Analyses, Lots and Products pages; `devtools::document()`
(NAMESPACE and man unchanged); full suite (`test_local`, LCQC_FULL_TESTS) 115 files, 1336 tests, 33445
passed, 0 failed, 0 errors, 15 skipped (as in wave 1); the new and changed app test files also pass under
`test_file()` (p6-hooks 20, p3-i18n 122, p3-foundation 151, db-trends 162, db-export 58). Wave 1 gate: `devtools::document()` added
22 exports (NAMESPACE otherwise unchanged); full suite (`test_local`, LCQC_FULL_TESTS) 111 files, 1320 tests, 33024
passed, 0 failed, 0 errors, 15 skipped (browser, vendor data, Python: as before); the four new files also pass under
`test_file()` (spc 157, db-trend 158, testmix 375, export 6529). Left:

* **Decision for the user: test-mix analyses without specifications are not evaluated.** `lcqc_db_record()` evaluates
  only non-draft versions with specifications (R/db_analysis.R, the `nrow(def$specs) && status != "draft"` test), so a
  test-mix method used without specs stores no identification: the named selector (Trends, key metrics) gives "no
  evaluation" for its analyses; `lcqc_db_testmix_profile()` and *Test-mix parameters* work round it. Built: option (b),
  *Add parameters as info specs* (the version is evaluated once approved; an info spec needs a limit, DDL). Not built:
  option (a), storing the identification of a version with named peaks and no specs with the verdict left unset; it
  changes what recording stores and the verdict rules. **DECIDED 2026-12-25 (answer 5), built:** a method from a preset
  carries the preset's parameters as information specifications without limits (DDL amended: an info spec may have
  none); an approved preset version evaluates its analyses (values stored; auto verdict `incomplete` with the flag
  `no_release_spec`, never a pass, no certificate); limits come later from measured data (Trends, *Propose
  specification limits...* -> a draft version). Option (a) is not needed. See the notes in 4.2 and 2.5.
* **Decision for the user: saved limits on a read-only database.** Built as 2.3 (trial limits only); showing the saved
  limits is one `if` in `make_cc()` (server_modules/db_trends_server.R). **DECIDED 2026-12-25 (answer 6, "switch"),
  built:** a read-only database shows the saved (frozen) limits; trial limits only when none are saved.
* ~~Left from the 2026-12-25 decisions (U-TESTMIX)~~ **done at the gate (2026-12-25):** the labels of the flag
  `no_release_spec` (R/labels.R, `flag` and `flag_help`); the help pages `db_trends_help` (charts from every
  specification, *Propose specification limits...*, read-only shows the saved limits), `db_testmix_help` and
  `db_method_help` (the preset's parameters as information specifications without limits, *Add the preset's
  parameters*); `lcqc_replicate_eval()` gives a limitless specification `pass = NA` under mean and each (each gave
  0, mean 1), as `lcqc_spec_eval()`; `lcqc_db_method_spec_limits(into_draft = TRUE)` takes the draft's own row as
  the base (its decimals, severity, on_certificate stay unless given; the change list and `spec_unchanged` compare
  with the draft), and the Trends dialog no longer passes the approved version's decimals into a draft; the
  unused keys of `zz_p6_testmix.json` (5) and `zz_p6_trends.json` (1) removed; the CHECK text of the Phase 3 spec
  and section 5 here updated; `R/method_check.R` roxygen. Gate of the 2026-12-25 decisions: `devtools::document()`
  added 6 exports (`lcqc_testmix_specs`, `lcqc_spc_propose_limits`, `lcqc_db_method_spec_limits`, `lcqc_examples`,
  `lcqc_example_path`, `lcqc_db_demo`); translation.json rebuilt; full suite (`test_local`, LCQC_FULL_TESTS) 119
  files, 1365 tests, 34351 passed, 0 failed, 0 errors, 15 skipped (as before: browser, vendor data, Python); the
  changed files also pass under `test_file()` (shiny-db-arm 211, examples 325 + 1 skip without LCQC_FULL_TESTS,
  shiny-examples 77, rsd 98, spec 704, testmix 435).
* *Implementation note (user request of 2026-12-25, unit U-EXAMPLES and gate): example data and a demo database.*
  `R/examples.R`: a seeded generator of EMG chromatograms (`.lcqc_ex_*`), three ANDI example sets in
  `inst/examples` (srm870-lot-A: 10 columns of lot DEMO-A, DC18-0107 fails on As; srm870-replicates: 5 injections
  of DC18-0025; tanaka: 4 runs x 3 columns; about 350 kB, made by `data-raw/examples.R`, checked against the
  generator by `test-examples.R`), `lcqc_examples()`, `lcqc_example_path()` and `lcqc_db_demo()` (public functions
  only: SRM 870 method from the preset, version 2 with four release limits set by `lcqc_db_method_spec_limits()`,
  four Tanaka methods, template and signatory, lots DEMO-1..3 tested as batches with 21 certificates and 2 pending
  requests, 5 shipped, Tanaka runs, two saved charts, lot DEMO-A untested; about 45 s). App: *Open the demo
  database...* (Database tab without a database; background build, opened and remembered), *Use the example files*
  in the batch wizard with the set chosen (lot-A or replicates, which picks lot DEMO-A or DEMO-3), three ANDI files in
  tab 1's example list; help page `examples_help`. Gate review fixes: the demo is built only in a new or empty folder
  (`.lcqc_demo_where()`, state `not_empty`, class `lcqc_demo_not_empty`) and a rebuild removes only what a demo
  made (database file and journals, `lcqc-archive`, `lcqc-backups`), never another file of the folder, nor a demo
  beside another database (they share the archive folders); the replicate set is reachable from the wizard;
  `lcqc_db_certificates()` / `lcqc_db_certificate_requests()` without a filter no longer pass an empty parameter
  list to RSQLite. Pre-existing fix found by the unit: the wizard passed the lot/product id as text to
  `lcqc_batch_plan()` ("not found").
* **Check once in the app** (no browser tests here): *New method from a test mix...* opens the new draft in the method
  editor (DT row selection); the Trends plotly charts and hover; the LIMS dialog's downloads.
* **Q9 native review** of the RU/TR texts: the `zz_p6_*` keys, the help pages `db_trends_help`, `db_export_help`,
  `db_testmix_help`, and the labels of `k_ratio`, `spc_rule`, `spc_stat` and `testmix`.
* **Later, if asked**: `k_ratio` in the Analyses Key metrics dialog (needs a named-peak selector there); one reason per
  point left out of a baseline; a click on a Trends plot point opening the analysis; the ANDI zip as a background job
  for large selections; one wording for the trend and test-mix flag texts.
* (done in wave 2: the E1 Trends page and links, the k_ratio arming check, the E2 exports, the E3 test mixes, NEWS and
  help pages; see the notes in 2.5, 3.4, 4.4, 6.)
* **Confirm before release (user / literature)**: ANDI: import one exported .cdf into a user's CDS or LIMS (names not
  confirmed are listed in the 3.3 note). Engelhardt: 55:45 w/w or v/v; 40 °C (some vendor notes: ambient); toluidines
  or ethylanilines (Agilent lists o-, m-, p-toluidine, a Merck page ethylanilines); the expected elution order.
  Tanaka: 40 °C (Merck's application uses 30 °C); buffer salts of runs 3/4 (20 mM K2HPO4/KH2PO4 pH 7.6; KH2PO4/H3PO4
  pH 2.7); o-terphenyl relative to pentylbenzene in run 1 (Kimata 1989 and Euerby 2003 full texts were not reached).
* **Deferred**: `lcqc_db_lot_stats()` (1.4.1) reuses `.lcqc_trend_column_values()`; replicate-group spec results in
  the export (optional field later); Allotrope ASM (3.5). Phase 3's WP6 (release integration) follows Phase 6.
