# LCQC results export, CSV layout, schema version 1

Written by `lcqc_db_export(format = "csv")`. The JSON layout of the same export is `lcqc-results-1.schema.json`.

## File

* RFC 4180. UTF-8 **without** byte order mark (option `bom = TRUE` adds one). Line ends CRLF, also after the last row.
* Field separator `,` (option `sep`, e.g. `;`). Decimal point always `.`. A field is quoted (`"..."`, inner quotes
  doubled) when it holds the separator, a quote or a line end.
* The first row holds the column names below. **Long layout: one row per value.**
* An empty field is a missing value.
* Numbers: up to 15 significant digits (`%.15g`; very large or small numbers in exponent form, e.g. `1e-08`).
* Times: ISO 8601. `saved_at` in UTC (`...Z`); `injected_at` in UTC (`...Z`) when the raw file gave its time zone,
  else the instrument computer's clock time without a zone.
* Booleans (`pass`): `true` / `false`, empty when not evaluated.

## Columns (fixed order)

| # | column | type | meaning |
|---|--------|------|---------|
| 1 | schema_version | integer | `1` |
| 2 | analysis_uid | text | unique id of the analysis |
| 3 | a_number | text | analysis number shown by LCQC, e.g. `A-000124` |
| 4 | serial | text | column serial number (empty: not linked to a column) |
| 5 | part_number | text | product part number |
| 6 | lot_number | text | lot number of the column |
| 7 | method_name | text | test method of the current evaluation (else the one recorded) |
| 8 | method_version | integer | its version number |
| 9 | batch_number | text | batch, e.g. `B-000012` |
| 10 | group_number | text | replicate group, e.g. `G-000034` |
| 11 | injection_no | integer | injection number in the replicate group |
| 12 | injected_at | text | injection time (see Times) |
| 13 | saved_at | text | time the analysis was saved (UTC) |
| 14 | verdict | text | `pass`, `fail`, empty = not decided |
| 15 | verdict_source | text | `auto`, `manual`, `override`, `group` |
| 16 | row_type | text | `peak`, `pair`, `column` or `spec` |
| 17 | peak_no | integer | peak number (peak, pair; spec: the peak identified for the named peak) |
| 18 | peak2_no | integer | second peak of a pair |
| 19 | peak_name | text | name of the named peak of the current evaluation, else the vendor's peak name (spec rows: the method peak) |
| 20 | peak_lineage_uid | text | lineage of the named peak (the same across method versions) |
| 21 | peak2_name | text | as `peak_name`, second peak |
| 22 | peak2_lineage_uid | text | as `peak_lineage_uid`, second peak |
| 23 | metric | text | metric code (see below) |
| 24 | value | number | the value (spec rows: unrounded value compared) |
| 25 | unit | text | unit of `value` (empty: dimensionless or signal units) |
| 26 | value_printed | text | spec rows: value rounded to the specification's decimals, as compared |
| 27 | spec_lower | number | spec rows: lower limit compared |
| 28 | spec_upper | number | spec rows: upper limit compared |
| 29 | pass | boolean | spec rows: `true`/`false`; empty = not evaluated (see `problem`) |
| 30 | problem | text | spec rows: `missing_peak`, `optional_absent`, `ambiguous`, `no_value`, `rsd_n`, `no_reference` |
| 31 | severity | text | spec rows: `release` (decides the verdict) or `info` |

## Rows

* `peak`: for every peak of LCQC's final peak table, the peak-table values `rt`, `rt_start`, `rt_end` (min),
  `height`, `area`, `area_pct` (%), then each result of the peak (e.g. `k`, `N_USP`, `Tf`, `As`, `W50`, `SN`).
* `pair`: results of a pair of peaks (`Rs_USP`, `Rs_TAN`, `alpha`, `pv`, ...).
* `column`: results of the whole run (`t0`, `bp`, `linvel`, `porosity`, `permeability`, `n_peaks`, the column
  dimensions `len_mm`, `id_mm`, `dp_um`, `flow`, `temp`, `inj`, ...). From LCQC 1.5.2, an analysis with corrected
  plate numbers (`Nc_<method>`) or a gradient peak capacity (`pcap`) also gives the values they were calculated with:
  `ec_vol` (uL) and `ec_var` (uL2), the instrument's extra-column volume and variance, and `tg` (min), the gradient
  time.
* `spec`: one row per specification result of the current evaluation (also `k_ratio` and other derived metrics).

Metric codes are those of `lcqc_metric_map()` and `lcqc_spec_metrics()`; any other numeric result is stored as
`<element>.<column>`. New metric codes may appear within version 1.

## Versioning

New columns are only ever added **at the end**, and new metric codes may appear; both keep version 1. Removing,
renaming or changing the meaning of a column makes version 2; version 1 then stays writable for one minor release.
