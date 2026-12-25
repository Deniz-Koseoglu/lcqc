# LCQC Phase 3 — engine inventory (WP2 stage A)

Deliverable of spec 3.1 (`design/phase3_certificates_spec.md`, F3 of the critique). It lists, for every processing step
the app runs, what the headless `lcqc_process()` / `lcqc_step_args()` must reproduce: every input the step reads (id,
method-file key, default, transformation, NA handling, branches), the exact `chrom_*` call, what later steps consume,
and the state that lives only in Shiny. It is reviewed **before** any builder is written. Read against commit
`f77a376` (working tree: the three Target Peaks benchmark files are not part of this inventory and were not read for
it). No code was run.

**Reviewed** against `9365608` plus the uncommitted Target Peaks skim change of `R/peakfind*.R` / `R/chrom_detect.R`
(section 15 has the decisions and the list of corrections). Since `f77a376` only `settings_server.R` (+6 lines from
SS:441, +9 from SS:728; every SS reference below is updated), `default_settings.json` (report keys `metric_K/RS`,
`spec_K/RS`, `tpars_detect/instr`, all already in 1.3.0-rc1) and `tab9_report_server.R` (moved throughout, see section
9) changed among the files cited; T1-T8 and the utils are unchanged, and their references were spot-checked.

**File abbreviations** (paths under `inst/shiny-app/` unless they start with `R/`):

| Abbr. | File |
|---|---|
| T1 … T9 | `server_modules/tab1_infile_read_server.R` … `tab9_report_server.R` |
| SS | `server_modules/settings_server.R` |
| APP | `app.R` |
| AD | `utils/lcqc_adapter.R` |
| DL | `utils/data_loading.R` |
| DM | `utils/db_method.R` |
| DTm | `utils/decon_time.R` |
| HP | `utils/helper.R` |
| ST | `utils/session_state.R` |
| LK | `utils/db_link.R` |
| DS | `config/default_settings.json` (the app's defaults; read once at start, APP:147-162) |
| AS | `R/analysis_summary.R` |

"Key" is the path in the method settings as `get_current_settings()` writes it (SS:161-453); `.value` / `.selected`
are the leaf names it uses. "Default" is the value a new session starts with: every step input is rendered by the
server with `isolate(input$x)` if it exists, else from `config` (= DS), so DS is the startup default unless a row says
otherwise (exceptions are marked **bug** or **hard-coded**).

---

## 0. Cross-cutting facts

### 0.1 Where state lives

`sync` (APP:613-650) is one `reactiveValues` of `reactiveValues`: `infile`, `baseline`, `smoothing`,
`peak_detection`, `integration`, `deconvolution`, `symmetry`, `metrics`, `reporting`, `status_bar`, `settings`.
Every write to it:

| Field | Written at | Meaning |
|---|---|---|
| `infile$chromatogram` | T1:2001-2008 | data frame passed on (time, signal first; all other columns kept) |
| `infile$completed` | T1:2007 | `!is.null(chromatogram)` |
| `infile$rt_user`, `infile$csv_rt_user` | T1:1524-1527 | the user-set RT windows (NA = side not set); read by the settings export (SS:1131, LK:430) |
| `infile$metadata`, `infile$file_id` | T1:2031-2055 | sample name/id, acquired, instrument, signal unit; name+MD5 |
| `baseline$corrected_data`, `baseline$applied`, `baseline$completed` | T2:515-524 | data frame Time/Original/Corrected/Baseline; `list(method, params)` **as applied**; flag |
| `smoothing$smoothed_data`, `smoothing$params`, `smoothing$completed` | T3:404-413 | display data; `list(signal_method, deriv_method, is_auto, ma_pts, ma_passes)` **as applied**; flag |
| `peak_detection$outputs`, `$completed` | T4:1285, T4:1320-1324 | `chrom_detect()` result; flag |
| `peak_detection$filtered_peaks`, `$excluded_peaks` | T4:1999-2002 | Manual Peak Filtering (Shiny-only) |
| `integration$outputs`, `$completed` | T5:272-301 | `chrom_skim()` result (excluded peaks removed); flag = result has `$plot` |
| `deconvolution$outputs`, `$completed` | T6:561-582, T6:604-624, T6:656-664 | `chrom_icf()` result from a callr job |
| `symmetry$outputs`, `$completed`, `$is_As/Tf/tpa/all` | T7:369-374, T7:412-543 | `chrom_asym()` result; report flags |
| `metrics$tplate_outputs/res_outputs/pv_outputs/retf_outputs/sepf_outputs/addmets_outputs` | T8:1714, 1840, 1961, 2077, 2205, 2438, 2633 (and the clears) | results of each Calculate |
| `metrics$completed` | T8:3219-3225 | **= plates calculated only** (`rv$tplate_calculated`) |
| `metrics$is_<plate method>`, `metrics$is_<addmet>` | T8:3231-3243 | report flags |
| `settings$name`, `status_bar$file_name` | DM:63, SS:1103, T1:2012-2016 | display |

Module-local state that the engine must know about (not in `sync`): T1 `rt_user`/`rt_pushed`/`csv_rt_user`/
`csv_rt_pushed` (T1:1007-1011, 1474-1478), `shim_chrom_sel` (T1:1563), `shim_read_mode`/`mode_set_for`
(T1:1216-1223), `pda_wl`/`ms_mz_v` (T1:1398-1401), `bin_cache` (T1:1387), `csv_unit_auto/hand/col` (T1:749-752),
`last_*_col` (T1:1072-1081, 1689-1698); T4 `blank_state` (T4:416), `excluded_peaks` (T4:1331), `unfiltered_ranges`,
`last_detect_key` (T4:1017-1018), `peak_detect_trigger` (T4:1115); T6 `decon_job`, `decon_progress` (T6:473-474);
T7 `symmetry_results`, `symmetry_used` (T7:365, T7:530); T8 `rv` (T8:1665-1677: per-metric `*_calculated`),
`retf_ref_wanted` (T8:924-927), `tplate_shown` (T8:2451), `addmets_used` (T8:3236), `visc_frac_validity`
(T8:2731-2732).

### 0.2 Two settings paths in and one out

* **Out** (method file, analysis file, method version): `get_current_settings(main_input, i18n, rt_user)`
  (SS:161-453). The RT limits are written from `sync$infile$rt_user` (a box the app auto-filled is saved as `""`,
  SS:166-170); `perf$retf$ref$selected` is overwritten by `retf_ref_wanted()` (SS:1134-1135, LK:430-433) because the
  select can show "none" while a wanted peak is not offered yet.
* **In**: `lcqc_apply_method()` (DM:37-93) → `legacy_method_fix()` (SS:59-76; only when `legacy = TRUE`: method
  files and database versions, **not** the settings of an analysis, SS:1062) → `plate_keys_fix()` (SS:98-122) →
  drop `LCQC_METHOD_PER_RUN_FIELDS` when `skip_per_run` (AS:51-56; the Save/load dialog passes `FALSE`, SS:1062) →
  `update_selected_inputs()` → `update_<module>_inputs()` (SS:456-748). Then `db_apply_conditions()` (DM:105-121)
  for a database version: tab-9 `tpars_mp/flow/temp/inj/sp` and **tab-8 `addmets_flow` from the first number of
  `conditions$flow`**.
* `update*Input(value = NULL)` leaves an input unchanged. So a key the file does not hold keeps **whatever the input
  had before** (startup default, or an earlier method), except where `setting_or_default()` (SS:142-147) fills the
  DS default: `pdet$sn_win`, `pdet$mode`, `pdet$target_n`, `pdet$target_by` (SS:565-576), `perf$pv$*` and
  `perf$retf$ref` (SS:639-655), `perf$tplate$method` (SS:665), `rpr$metric_*`/`spec_*` (SS:709-715). A headless
  engine has no "before": it must fill missing keys from DS (the result equals the app's only from a fresh session).
* `coerce_num()` (SS:25-31) turns non-numbers (legacy `"auto"`) into NA for: `pdet$fast_chrom_critical_width`,
  `pdet$sn_win`, `pdet$target_n`, `integ$crit_w`, `dconv$crit_w_d`, `psym$crit_w_s`, `perf$res$ks_manual`,
  `perf$res$crit_w_res`, `perf$pv$crit_w_pv`, `perf$retf$t0_manual`, `perf$retf$crit_w_retf`, `perf$sepf$ks_manual`,
  `perf$sepf$crit_w_sepf`, `perf$tplate$crit_w_tplate`, `perf$tplate$t0_manual`. `rej_box_value()` (SS:42-48) for
  `pdet$rej$*` (null/"NA"/{} → NA; bare number accepted; a missing entry → unchanged).
* **Naming trap**: `integ$manual_crit`, `dconv$manual_crit_d`, `psym$manual_crit_s`, `perf$*$manual_crit_*` hold the
  **"Determine critical width automatically"** checkbox (TRUE = `crit_w = "auto"`), SS:298-299, 305, 317, 333, 339,
  347, 358, 365.

### 0.3 Order, invalidation and completion flags

* Tab gating: `lcqc_tab_needs` (HP:353-354): bline←infile, smooth←baseline, pdet←smoothing, integ←peak_detection,
  dconv/psym/perf←integration, rpr←metrics; `lcqc_open_tabs()` (HP:360-363), applied at APP:669-686. **Smoothing must
  be applied (or Skipped) before detection can run, also when the method is "None".**
* A new chromatogram clears every later step (T1:1973-1990, called from T1:2001-2008, only when the data frame is not
  `identical()` to the one passed before). A new baseline / smoothing that differs (result or `applied`/`params`)
  clears the later steps (T2:14-38 `lcqc_clear_later_steps()`, T2:508-514, T3:397-403). *Review:* both clear lists
  (T1:1973-1981 and T2:14-21) hold `tplate/res/retf/sepf_outputs` but **not** `pv_outputs` (nor addmets): a stale p/v
  result survives a new file, baseline or smoothing until the next detection result clears it (T8:1717-1726). A new
  file also keeps `sync$baseline$applied` and `sync$smoothing$params` (only the flags and data are reset), so tab 4
  is gated by the flags, not by these values.
* New detection outputs clear integration (T5:272-276), deconvolution (T6:607-611), symmetry (T7:380-385), the
  plate/Rs/pv/k/α results (T8:1717-1726) — **not** addmets and visc. A change of the excluded peaks clears the same
  (T5:281-289, T6:615-624, T7:331-341, T8:1461-1480). A new integration clears plates only when they hold `N_AH`
  (T8:2286-2289). All these guards return early while `lcqc_restoring()` (ST:103) is TRUE.
* Completion signals (for *Run all steps*, spec 3.3): `sync$baseline$completed`, `sync$smoothing$completed`,
  `sync$peak_detection$completed`, `sync$integration$completed`, `sync$deconvolution$completed`,
  `sync$symmetry$completed`, `sync$metrics$completed` (plates only). **Rs, p/v, k, α and addmets have no flag in
  `sync`** (only module-local `rv$*_calculated`, T8:1665-1677); completion = their `sync$metrics$*_outputs` turning
  non-NULL. **Viscosity writes nothing to `sync`.** *Review:* "turning non-NULL" is not enough for p/v (a stale
  result can already be there, above): *Run all steps* must wait for a **new** value (another object than before the
  click), and for a refusal it sees no change at all, so it also needs a timeout or a "refused" signal. The tab-7 and
  tab-8 peak boxes are refilled by `updateTextInput()` after a detection (T7:380-385, T8:1717-1726): the new lists
  reach `input$…` only after a browser round trip, so the chain must not press Calculate before they arrived.
* *Amended (PE4, 2026-12-25):* tab 4 publishes the **edited** result: after Apply in the peak editor,
  `sync$peak_detection$outputs` holds `lcqc_peak_edit(base, log)` (the unedited base stays in the module), and tabs 5-8
  clear as after a detection; the tab-8 peak fields are remapped through `lcqc_peak_renumber()` (lists the app filled
  itself are filled again from the edited peaks). Run all steps replays a kept log after its detection (peak editor
  spec 5.5-5.7). Engine and app agree on an edited file (`test-engine-equivalence.R`, case "edited").
* Buttons are disabled while a range check fails (`register_range_check()`, `utils/range_badges.R`, blank = invalid
  unless `allow_na = TRUE`), and each Apply re-checks and refuses (T2:471-475, T3:354-360, T4:2010-2022,
  T5:308-314, T6:671-677, T7:426-432, T8 per-metric `*_inputs_valid`, T8:413-458). Ranges with **dynamic** bounds
  (data dependent): `chang_segments`, `chang_sig_window` ≤ floor(N/10) (T2:314-350); `smoothing_pts`,
  `start_smooth_pts` ≤ floor(N/2) of the corrected data (T3:141-166); `manual_amp_thres` ≤ max signal (T4:766-853);
  `fast_chrom_critical_width` ≤ floor(N/5) (T4:780-865); integration/deconvolution/symmetry critical widths ≤
  floor(nrow(detection Chromatogram)/5) (T5:233-245, T6:57-69, T7:64-76); tab-8 critical widths ≤ max `inf_wd`,
  dead times ≤ rt of the penultimate peak, dead-time peak ≤ n−1 (T8:182-260); `visc_temp` within the solvents' table
  range (T8:362-406).

---

## 1. Step `read` (tab 1)

### 1.1 Inputs

| Input id (`infile-`) | Key | Default | Rule / transformation | Where |
|---|---|---|---|---|
| `dataSource` | `dimp$dataSource$selected` | `"CSV File"` | `"Shimadzu TXT"` = every instrument file; else CSV | T1:199-270, T1:1936 |
| `file1` / `csvFile` / example | — (not in settings) | none | `current_shim_file()` / `current_csv_file()`: the upload or the example, whichever came last (`shim_src`, `csv_src`; `"restored"` for an opened analysis) | T1:1234-1259, T1:1263-1275, T1:1282-1339 |
| `mode` | `dimp$mode$selected` | `"lc"` | **auto**: a new file is read with `detect_shimadzu_mode()` (DL:172-205: binary → `.sz_detect_mode`; ANDI → NULL; ASCII → `.lcd`/`.qgd`/`.gcd` in the first 10 lines) unless the user changed the mode for this file (`mode_set_for`); NULL detection → the input | T1:1189-1223 |
| `sep` | `dimp$sep$selected` | `"auto"` | `"\\t"` is the two characters (T1:336-357) | T1:341-357 |
| `decsep` | `dimp$decsep$selected` | `"auto"` | | T1:359-375 |
| `ptable` | `dimp$ptable$value` | TRUE | reader option; part of the binary cache key | T1:565-575, T1:1424 |
| `simtable` | `dimp$simtable$value` | TRUE | ASCII only (binary: NULL) | T1:553-563, T1:1408 |
| `pnames` | `dimp$pnames$value` | TRUE | reader option; cache key | T1:577-587 |
| `pcas` | `dimp$pcas$value` | TRUE | ASCII only | T1:589-599 |
| `metadata` | `dimp$metadata$value` | TRUE | reader option; feeds `sync$infile$metadata` | T1:601-611 |
| `fix_names` | `dimp$fix_names$value` | TRUE | reader option; column names | T1:613-623 |
| `fil_cols` | `dimp$fil_cols$value` | TRUE | ASCII only | T1:625-635 |
| `pda_wavelengths` | `dimp$pda_wavelengths$value` | `""` | `parse_num_list()` (AD:10-24: strips "nm"/"m/z", splits on `,; space`, drops non-numbers, `unique`), NULL = method channels (`"method"`); sent on blur; only for `.lcd` with PDA | T1:642-656, T1:1398-1401, AD:77 |
| `ms_mz` | `dimp$ms_mz$value` | `""` | same parser; NULL = TIC only; `.qgd` and ANDI-MS | T1:658-672, T1:1374 |
| `shim_trange_lower/upper` | `dimp$shim_trange_lower/upper$value` | `""` | `user_rt_window()` (T1:951-960): NA/blank → side not set; a value equal (1e-6) to the auto-filled one → not set; one-sided windows allowed (`-Inf`/`Inf`, T1:1537-1541) | T1:474-514, T1:1474-1478 |
| `csv_trange_lower/upper` | `dimp$csv_trange_lower/upper$value` | `""` | same rule | T1:115-160, T1:1007-1011 |
| `csvSep` | `dimp$csvSep$selected` | `","` | `"\\t"` → tab (DL:38) | T1:377-393 |
| `csvDecsep` | `dimp$csvDecsep$selected` | `"."` | | T1:395-411 |
| `csvHeader` | `dimp$csvHeader$value` | TRUE | | T1:875-885 |
| `csvTimeUnit` | `dimp$csvTimeUnit$selected` | `"min"` | `"s"` → time column / 60 (`csv_in_minutes()`, T1:1018-1024) before the RT window; **auto** from the time column's name for a new file (below) | T1:858-873 |
| `chromatogramChoice` | **not in settings** (`shim_chrom_sel()`) | first chromatogram of the file | kept while the same file stays loaded and still has it, else `names(chromatogram)[1]` | T1:1563-1593, T1:1773-1777 |
| `shimTimeColumn`, `shimIntensityColumn` | **not in settings** | time: current if a column of this chromatogram, else last good, else first name matching `time` (ignore case), else first column; intensity: last good if available, else first other name matching `intensity`, else first other column | | T1:1700-1752 |
| `timeColumn`, `intensityColumn` (CSV) | **not in settings** | `csv_default_cols()` (T1:701-717): time = first name matching `time|retention|^rt$` else first; signal = among numeric others: first matching `signal|intens|absorb|abund|response|mau|\bmv\b|\buv\b|counts`, else first that varies, else first numeric | kept for the same file (name + MD5, T1:1086-1091), new file → defaults | T1:1092-1141 |
| `peakTableChoice` | not in settings | table of the chromatogram (`shim_ptable_for()`, T1:1620-1668) | **display only** (markers on the tab-1 plot) | T1:1596-1604, T1:2136-2146 |
| `showAnnotations` | not in settings | TRUE | display only | T1:541-551 |

**CSV time-unit auto rule** (`csv_unit_new_file()`, T1:762-807, called for a new file at T1:1124-1129 and for
another time column at T1:810-816): `hint <- csv_time_unit_hint(time column name)` (T1:723-735: words `s, sec, secs,
second(s), sn, saniye, с, сек, секунд(ы/а)` → `"s"`; `min, mins, minute(s), dk, dakika, мин, минут(ы/а)` → `"min"`).
For a **new file**: a hint different from the current unit **replaces it** (also a unit loaded from a method); no
hint and current `"s"` that the app set (`csv_unit_auto`) → back to `"min"`; no hint and a user/method `"s"` → kept
(warning). Times > 200 with `"min"` and no hint → message only.

### 1.2 Calls

* CSV: `read_data(file, header = input$csvHeader, sep = input$csvSep, dec = input$csvDecsep, session, name, tr)`
  (T1:995-1003; DL:25-128, with `csv_table_start()` DL:145-170: block detection, encoding, NA marks, refuses
  instrument files and tables with < 2 numeric columns). Then `csv_in_minutes()` (T1:1018-1024), then the RT cut
  `df[df[[time_col]] >= lo & df[[time_col]] <= hi, ]` only when a window is set and a time column is chosen
  (T1:1026-1062; **NA times give NA rows**, base-R subsetting).
* Instrument, text/ANDI: `ad_read_shim(file, ptable, simtable, pnames, pcas, metadata, mode = shim_read_mode(), sep,
  decsep, fix_names, fil_cols, trange, session, mz = ms_mz_v(), name, notify_warnings, tr, seen)` (T1:1357-1378) →
  `chrom_format()`; `read_andi(file, ptable, metadata, fix_names, trange, mz)` (AD:73-74) or `read_shim(file, ptable,
  simtable, pnames, pcas, metadata, mode, sep, decsep, fix_names, fil_cols, trange)` (AD:102-115). Read first with
  `trange = NA` (`shim_raw()`, T1:1436-1440), then again with `c(lo, hi)` only when the window cuts the file
  (`shim_data()`, T1:1531-1555; nothing is cut when `lo <= full[1] && hi >= full[2]`, full range floored/ceiled to 3
  decimals, T1:1458-1469).
* Instrument, Shimadzu binary: decoded once per (file, `ptable`, `pnames`, `metadata`, `fix_names`) with
  `read_shim_bin(file, ptable, pnames, metadata, wavelengths = wl or "method", mz, fix_names, trange = NA, pda = TRUE)`
  (`bin_decode()` T1:1405-1413, AD:76-78, cache T1:1418-1434); other wavelengths come from
  `extract_pda_chroms(pda, wavelengths, bw = 4, maxplot = TRUE, fix_names)` (AD:249-258) via `bin_pda_view()`
  (AD:355-404), m/z via `bin_gcms_view()` (AD:452-479); the RT window via `bin_apply_trange()` (AD:486-506,
  "identical to `read_shim_bin(trange = )`"). A file named `.lcd/.gcd/.qgd` that is not a Shimadzu file → damaged
  error; other non-Shimadzu text → unsupported error (AD:86-100).
* Passing on: `all_chromatogram_data()` (T1:1935-1965): the chosen chromatogram (`selected_chromatogram_data()`,
  T1:1810-1820) or the CSV data; refuses a non-numeric time/signal column (CSV, T1:1948-1955); requires `nrow > 0`
  and `ncol >= 2`; reorders the columns so the chosen time and intensity columns come **first** (all other columns are
  kept, T1:1960-1963). The observer at T1:2001-2008 writes `sync$infile$chromatogram`.

### 1.3 Outputs consumed later

`sync$infile$chromatogram` (columns 1-2 = time, signal; the rest kept) → tab 2 (`data[[1]]`, `data[[2]]`, T2:416-423),
tab 4 (`chrom = source_data`, `vars = names(source_data)[1:2]`, `trange = range(source_data[, 1])`, T4:1200-1213),
the bundle (`chromatogram$time/signal`, AS:247-257). `sync$infile$metadata` → bundle `metadata` and `signal_unit`
(AS:343-372), not the digest. `sync$infile$file_id` → database link only.

### 1.4 Shiny-only state the engine must reproduce

`shim_read_mode` (mode auto-detection), the CSV time-unit hint, the default chromatogram and columns, the user-vs-pushed
RT rule (`user_rt_window()` only matters for the *saved* settings; the engine reads the saved values), the
binary-cache equivalence (claimed identical, AD:272-273: the engine should read directly with `read_shim_bin(trange = )`
and the equivalence test will tell).

---

## 2. Step `baseline` (tab 2)

### 2.1 Inputs (`baseline-`)

| Input | Key | Default | Range (blocks Apply) | Where |
|---|---|---|---|---|
| `baseline_method` | `bline$method$selected` | `"None"` | `None, als, chang, isrea, poly` | T2:63-73 |
| `als_lambda` | `bline$als$lambda` | 6 | 0-12 | T2:92-100, T2:321 |
| `als_p` | `bline$als$p` | 0.001 | 0.001-0.999 | T2:102-110, T2:324 |
| `als_prec` | `bline$als$prec` | 1e-8 | 1e-12-1 | T2:112-120, T2:327 |
| `als_maxit` | `bline$als$maxit` | 50 | 1-10000 | T2:122-130, T2:330 |
| `als_rm_neg` | `bline$als$rm_neg` | TRUE | | T2:132-138 |
| `chang_threshold` | `bline$chang$threshold` | 0.5 | 0-1 | T2:141-149, T2:335 |
| `chang_alpha` | `bline$chang$alpha` | 0.95 | 0-1 | T2:151-159, T2:338 |
| `chang_bfrac` | `bline$chang$bfrac` | 0.2 | 0.01-1 | T2:161-169, T2:341 |
| `chang_segments` | `bline$chang$segments` | 100 | 2-floor(N/10) | T2:171-179, T2:345 |
| `chang_sig_window` | `bline$chang$sig_window` | 10 | 1-floor(N/10) | T2:181-189, T2:348 |
| `chang_fit` | `bline$chang$fit` | `"linear"` | `linear, cubic` | T2:79-89 |
| `chang_rm_neg` | `bline$chang$rm_neg` | TRUE | | T2:191-197 |
| `isrea_eta` | `bline$isrea$eta` | 10 | 0.1-10 | T2:200-208, T2:353 |
| `isrea_maxit` | `bline$isrea$maxit` | 100 | 1-10000 | T2:210-218, T2:356 |
| `isrea_rm_neg` | `bline$isrea$rm_neg` | TRUE | | T2:220-226 |
| `poly_deg` | `bline$poly$deg` | 4 | 1-12 | T2:229-237, T2:361 |
| `poly_prec` | `bline$poly$prec` | 0.001 | 1e-8-1 | T2:239-247, T2:364 |
| `poly_maxit` | `bline$poly$maxit` | 100 | 1-10000 | T2:249-257, T2:367 |
| `poly_rm_neg` | `bline$poly$rm_neg` | TRUE | | T2:259-265 |

Only the active method's parameters are checked (T2:375-395).

### 2.2 Calls (T2:462-527, `process_baseline_correction()` T2:411-454)

`intensity <- sync$infile$chromatogram[[2]]`. `"None"` → data frame `Time = data[[1]], Original_Signal = Corrected_Signal
= intensity, Baseline = 0` (no call). Otherwise (T2:431-437):
`bline_als(input = intensity, lambda, p, prec, maxit, rm_neg)`;
`lcqc::bline_chang(input = intensity, threshold, alpha, bfrac, segments, sig_window, fit, rm_neg)`;
`bline_isrea(input = intensity, eta, maxit, rm_neg)`; `bline_poly(input = intensity, deg, prec, maxit, rm_neg)`.
An error → notification, NULL, step not done. `applied <- list(method = method, params = params)` (T2:478-491, 504);
`Sys.sleep(1)` (T2:517).

### 2.3 Outputs consumed later

* `sync$baseline$applied` → **tab 4** (the detection re-does the baseline itself, T4:1172-1181, 1234-1238) and the
  tab-4 filter-guide key (T4:1020). `sync$baseline$corrected_data` → tab 3 (input data, and `max_smooth_pts`,
  T3:141-144, 362) and the bundle trace (`chromatogram$corrected`, AS:252-255, not in the digest).
* **The corrected signal is not used by detection or any later calculation.**

---

## 3. Step `smooth` (tab 3)

### 3.1 Inputs (`smoothing-`)

| Input | Key | Default | Range | Where |
|---|---|---|---|---|
| `signal_smoothing_method` | `smooth$signal_method` (bare value, no `.selected`) | `"tri"` | `None, rect, tri, sg_quad, sg_quart` | T3:29-39 |
| `deriv_smoothing_method` | `smooth$deriv_method` | `"tri"` | `None, rect, tri` (SG refused, T3:232-235) | T3:45-55 |
| `basic_auto_smoothing` | `smooth$autosmooth` | TRUE | | T3:58-66 |
| `smoothing_pts` | `smooth$smoothing_pts$value` | 3 | 3-floor(N/2) (manual mode only) | T3:68-77, T3:146 |
| `smoothing_passes` | `smooth$smoothing_passes$value` | 3 | 1-10 | T3:79-88, T3:153 |
| `start_smooth_pts` | `smooth$start_smooth$pts` | 7 | 3-floor(N/2) (auto mode only) | T3:90-99, T3:160 |
| `start_smooth_passes` | `smooth$start_smooth$passes` | 1 | 1-10 | T3:101-110, T3:167 |

Legacy: a file without `lcqc_version` and without `pdet$fast_chrom_auto` whose signal method is `"None"` is loaded
as `tri`/`tri`, auto, start 7/1 (SS:59-76).

### 3.2 Calls (T3:348-416, `process_smoothing()` T3:201-339)

* `"None"` signal → no call; data frame with `Smoothed_Signal = Corrected_Signal`; **step done** (Skip).
* Auto: `chrom_width(rtime = Time, sig = Corrected_Signal, start_smooth = c(start_pts %||% 7, start_passes %||% 1),
  bcorr = bcorr_method, bpars = bpars, ampfrac = 0.05, smooth_method = c(signal, deriv))` (T3:287-295). **`bcorr` is
  always `"none"` and `bpars` `"default"`**: `baseline_params <- sync$config$bline` (T3:363) and `sync` has no
  `config` (APP:613-650), so the branch at T3:244-285 never sees a method. A failure → error notification, **no
  result, step not done** (T3:301-307). *Review:* the signal is tab 2's `Corrected_Signal`, i.e. already
  baseline-corrected: the estimate is "without a second correction", not "without baseline"; `rm_neg` is not passed
  (chrom_width's default).
* `chrom_smooth(x = Corrected_Signal, method = signal, pts, passes)` (T3:316-321). *Review:* an error here (e.g. too
  few points for the smoothing) also leaves the step not done (T3:330-337), so it is part of the gate too. A
  derivative method `sg_quad`/`sg_quart` is refused before the estimate (T3:232-235) but only when the signal method
  is not `"None"` (the None branch returns first, T3:207-215).
* `params <- list(signal_method, deriv_method, is_auto, ma_pts = if (is_auto) start_smooth_pts %||% 7 else
  smoothing_pts, ma_passes = if (is_auto) start_smooth_passes %||% 1 else smoothing_passes)` (T3:367-374), stored
  only when the result is not NULL (T3:405). `Sys.sleep(1)` (T3:406).

### 3.3 Outputs consumed later

* `sync$smoothing$params` → **tab 4** (T4:1184-1197, 1230-1232). `sync$smoothing$smoothed_data` is **display only**
  (the line that would use it is commented out, T4:1147); not in the bundle.
* So the `smooth` step's role in the engine is (a) the argument set for `chrom_detect()` and (b) the **gate**: in the
  app an auto-estimate that fails in `chrom_width()` stops the chain before detection (chrom_detect's own internal
  estimate, R/chrom_detect.R:493 at HEAD, :498 with the uncommitted Target Peaks skim change, uses the detection's baseline and could succeed or differ).

---

## 4. Step `detect` (tab 4, including Target Peaks and the blank)

### 4.1 Inputs (`peak_detect-`)

| Input | Key | Default | Use | Where |
|---|---|---|---|---|
| `pdet_mode` | `pdet$mode$selected` | `"manual"` (`setting_or_default`; invalid → manual) | `"target"` switches to `detect_mode_params()` Target branch | T4:293-306, SS:568-570 |
| `target_npeaks` | `pdet$target_n$value` | 5 | `npeaks = as.integer()`; whole number 1-20 or Apply refuses (Target only) | T4:308-317, T4:916-935 |
| `target_by` | `pdet$target_by$selected` | `"area"` | `npeaks_by` = `"height"` if height else `"area"` | T4:319-332 |
| `use_manual_amp_thres` | `pdet$amp_thres_manual$value` | FALSE | Manual: `amp_thres = as.numeric(manual_amp_thres)` | T4:335-341, T4:78-80 |
| `manual_amp_thres` | `pdet$amp_manual$value` | 5 | range 0-max signal | T4:343-354, T4:847 |
| `amp_thres_method` | `pdet$amp_thres_method$selected` | `"zscore"` | multiple of `quant, diff, zscore`; empty → Apply refused (Manual) | T4:202-213, T4:995-1003 |
| `ampfrac_advanced` | `pdet$ampfrac$value` | 5 | `ampfrac` (in %) when `quant` or `diff` selected, else **0.05** | T4:356-365, T4:83-92 |
| `amp_thres_pars_quant`, `amp_thres_pars_diff` | `pdet$amp_thres_pars$quant/diff$value` | 10 / 5 in DS | **no such input exists**: the branches T4:87-91 are reached only when `ampfrac_advanced` is NULL (never after render). Saved as null | T4:87-91 |
| `amp_thres_pars_zscore_lag/thres/sens` | `pdet$amp_thres_pars$zscore$lag/thres/sens$value` | 1 / 3 / 0 | `detect_zscore_pars(lag, thres, sens)` (T4:42-47: lag/100 × (0.8, 1, 1.2), thres × (0.8, 1, 1.2), `c(0.02, 0.005)`, sens; blank → 1/3/0) when `zscore` selected and no manual threshold, **else from DS** (`config$pdet`) | T4:546-578, T4:99-103 |
| `sens_fd`, `sens_sd` | `pdet$sens_fd/sens_sd$value` | 2 / 1 | `sens[1:2]` | T4:513-534 |
| `sens_amp` | `pdet$sens_amp$value` | 3 | `sens[3]` when `zscore` and not manual threshold, else **3** | T4:535-545, T4:113 |
| `det_bunch` | `pdet$det_bunch$value` | TRUE | | T4:367-374 |
| `der_thres_method1/2` | `pdet$der_thres_method1/2$selected` | `"ncore"` / `"iqr"` | `der_thres` | T4:215-254 |
| `rej_sn/ht/wd/pa` | `pdet$rej$sn/ht/wd/pa$value` | null (blank) | `detect_rej_param()` (AD:512-518): blank, non-number or ≤ 0 → NA | T4:376-387, 477-512, T4:109 |
| `rej_logic_pre/post` | `pdet$rej_logic$pre/post$selected` | `"OR"` | `rej_logic` | T4:256-289 |
| `enable_fast_chrom` | `pdet$enable_fast_chrom$value` | FALSE | `fchrom` (below) | T4:582-589 |
| `auto_crit_width_fastchrom` | `pdet$fast_chrom_auto$value` | TRUE (`!isFALSE`) | | T4:591-599 |
| `fast_chrom_critical_width` | `pdet$fast_chrom_critical_width$value` | 1 | range 0-floor(N/5), blank allowed | T4:602-612 |
| `mpts_signal/deriv` | `pdet$mpts$signal/deriv$value` | 3 / 3 | 1-20 | T4:614-634 |
| `crosspts_signal/deriv` | `pdet$crosspts$signal/deriv$value` | 2 / 2 | 1-20 | T4:658-678 |
| `apex_pars_liftoff/touchdown` | `pdet$apex_pars$liftoff/touchdown$value` | 0 / 0.1 | 0-50, in % | T4:636-656 |
| `sn_win` | `pdet$sn_win$value` | 5 (`setting_or_default`) | not finite or ≤ 0 → 5 | T4:389-399, T4:1220 |
| `blank_file` | **not in settings** (`blank_state()`) | none | `read_chrom(file)` (package reader, warnings and messages suppressed), `blank_pick()`: channel = `prefer` or **`main_input[["infile-chromatogramChoice"]]`** if present, else first; columns = **`infile-timeColumn`/`infile-intensityColumn` (the CSV selects)** if both present, else columns 1:2; non-finite rows dropped; < 10 points → error. *Review:* picked **once, at upload** (a later change of the sample's chromatogram does not re-pick it; a saved analysis re-reads it with its stored `channel`, T4:469-475); read with `read_chrom()` defaults: **no RT window, no CSV time unit (a CSV blank in seconds stays in seconds), none of the sample's reader options** | T4:400-475 |

Reads from other steps: `sync$infile$chromatogram` (T4:1126, 1145), `sync$baseline$applied` (T4:1175),
`sync$smoothing$params` (T4:1184), `config$pdet` (= DS, for Target mode and the z-score fallback, T4:57-76, 102).

**Target mode** (`detect_mode_params()` T4:60-76): `amp_thres`, `ampfrac`, `sens`, `det_bunch`, `der_thres`,
`zscore_pars`, `rej_logic` all come from **`config$pdet` (the installed DS)**, not from the user's settings; `rej`
all NA; `npeaks`, `npeaks_by`, `tp_escalate = TRUE`; `pnms = NULL` (T4:1224-1228). `apex_pars`, `mpts`, `crosspts`,
`fchrom`, `sn_win`, `blank`, the baseline and smoothing still come from the inputs/`sync`. The Manual-mode inputs are
not range-checked in Target mode (T4:965).

### 4.2 Argument building and call (T4:1119-1315)

```
fchrom  <- NA; if enable_fast_chrom: if !isFALSE(auto_crit_width_fastchrom) "auto"
           else if !is.na(fast_chrom_critical_width) && != 0: as.numeric(...)          # T4:1163-1170
bline_method <- sync$baseline$applied$method %||% "None"                                # T4:1175-1176
bline_pars   <- if method in als/chang/isrea/poly: unlist(params without rm_neg)       # T4:1178-1180
                else "default"          # (chang: unlist() makes the whole vector character, incl. fit)
rm_neg       <- if is.null(params$rm_neg) TRUE else isTRUE(params$rm_neg)              # T4:1181 (None -> TRUE)
smooth       <- c(to_method(signal_method), to_method(deriv_method))  # "None"/NULL -> "none"  T4:1189-1190
ma_pts       <- if is_auto c("auto", ma_pts) else rep(ma_pts, 2)                        # T4:1191-1197
ma_passes    <- if is_auto c("auto", ma_passes) else rep(ma_passes, 3)
params <- list(chrom = source_data, vars = names(source_data)[1:2], sens, amp_thres, ampfrac, det_bunch, der_thres,
               apex_pars = c(liftoff, touchdown), rej, mpts = c(signal, deriv), crosspts = c(signal, deriv),
               fchrom, trange = range(source_data[, 1]), pnms = NA, asprat = 0.71, rej_logic, zscore_pars,
               plot_corr = TRUE, plotset = "make", sn_win, blank = blank_state()$data or NULL, npeaks)  # T4:1200-1223
target: params$npeaks_by, params$tp_escalate, params$pnms <- NULL                      # T4:1224-1228
params$smooth, params$ma_pts, params$ma_passes                                          # T4:1230-1232
if bline_method != "None": params$bline_method, params$bline_pars                       # T4:1234-1237
params$rm_neg                                                                           # T4:1238
chrom_detect_call(params)  ==  do.call(chrom_detect, params)                            # T4:1255, AD:520-524
```

`chrom_detect()` itself (R/chrom_detect.R:307-313 at HEAD; every line +5 with the uncommitted skim change) makes even manual points odd (:407) and uses `ma_passes[3]` for the
second derivative (:580). Result accepted only when it has `results` and `plots` lists (T4:1261-1266); an error →
notification, `cat()` of details and `traceback()` to the console, NULL (T4:1300-1312).

### 4.3 Outputs consumed later

`sync$peak_detection$outputs` (whole `chrom_detect()` list) → integration (`input`), deconvolution (`input`),
symmetry, every tab-8 metric except addmets/visc (`input`), report (`det` for S/N, peak counts), bundle (`detect` =
`results$Peak_Extents` minus excluded, AS:260-267). `sync$peak_detection$excluded_peaks` → tabs 5-9 and the bundle.

### 4.4 Shiny-only state

`blank_state()` (file kept as bytes in a saved analysis, ST key `peak_detect.blank`, T4:469-475); `excluded_peaks`
(Manual Peak Filtering modal T4:1371-1982, reset on every run T4:1337-1339 and when outputs go NULL T4:1341-1343);
`unfiltered_ranges`/`last_detect_key` (filter guide ranges only, T4:1017-1032, 1289-1292: no effect on results);
`peak_detect_trigger` counter (T4:1115, 2023). Notifications parsed from `results$information` (T4:1269-1284).

---

## 5. Step `integ` (tab 5)

| Input (`integration-`) | Key | Default | Use | Where |
|---|---|---|---|---|
| `integration_method` | `integ$method$selected` | `"pdrop"` | `pdrop, tskim, exskim, gskim` | T5:59-69 |
| `auto_crit_width_int` | `integ$manual_crit$value` (**= auto**) | TRUE | `crit_w = "auto"` | T5:72-78 |
| `manual_width_int` | `integ$crit_w$value` | 5 | `as.numeric()` when not auto; 1-floor(N/5) | T5:80-89, T5:233-245 |
| `integration_skim` | `integ$skim$value` | 10 | 0.001-50, **blank allowed** (passed as NA) | T5:91-100, T5:211-218 |
| `integration_dyson` | `integ$dyson$value` | 10 | 0.001-100, blank allowed | T5:102-111, T5:219-226 |

Call (T5:303-350, T5:147-173): `chrom_skim(input = sync$peak_detection$outputs, method, skim, dyson, crit_w, asprat =
0.75, plotset = "make")` (T5:155-163). The excluded peaks are integrated and then removed by `hide_excluded_peaks()`
(T5:181-197: rows of `integ_res`/`max_marks` dropped, `grp_bln`/`indiv_bln` pruned, plot redrawn with
`lcqc:::integ_plot(result, plot_max = TRUE, txt_max = TRUE, asprat = 0.75)`, `excluded_info_line()` appended to
`information`). `Sys.sleep(1)` (T5:339). Done = result has `$plot` (T5:300).

Consumed by: tplate (`pa`, `ph`, `prt` from `integ_res$pa`, `$pk_ht`, `$acc_apex_rt` when AH or all; **tplate refuses
to run without integration even when AH is not selected**, T8:2296-2299), report (`which_pks` from
`integ_res$peak`, chart = `integration$outputs$plot`, T9:853-927, T9:1078), bundle (**the final peak table**:
`peak`, `acc_apex_rt`/`apex_rt`, `start_rt`, `end_rt`, `pk_ht`, `pa`, AS:271-306). Shiny-only: none beyond the
excluded peaks.

---

## 6. Step `dconv` (tab 6)

| Input (`deconvolution-`) | Key | Default | Use | Where |
|---|---|---|---|---|
| `deconvolution_method` | `dconv$method$selected` | `["all"]` | multiple of `all, gs, emg, egh, etg` | T6:288-298 |
| `deconvolution_optmet` | `dconv$optmet$selected` | `"all"` | multiple (selectize) of `all, Nelder-Mead, BFGS, L-BFGS-B, SANN`; loaded with `updateCheckboxInput` (SS:602) | T6:310-323 |
| `auto_crit_width_decon` | `dconv$manual_crit_d$value` (**= auto**) | TRUE | | T6:327-336 |
| `manual_width_decon` | `dconv$crit_w_d$value` | **blank at startup** (bug: rendered from `config$dconv$crit_w`, which does not exist, T6:340; a loaded method sets it, SS:599) | 1-floor(N/5) when not auto | T6:338-351, T6:57-69 |
| `deconvolution_modres` | `dconv$modres$value` | FALSE | | T6:353-362 |
| `deconvolution_reprs_emg` | `dconv$reprs_emg$value` | `"emg1"` | `exact`→`emg1`, `approx`→`emg2`, other/NULL → `emg1` (T6:699-702, SS:603-604) | T6:366-379 |
| `deconvolution_peaks` | **not in settings** | all eligible peaks | `decon_eligible_peaks(pe, modres, excl)` (DTm:32-37): peaks of groups of 2-5 peaks, plus single peaks when `modres`, minus excluded; refilled on every new detection, on `modres` change, on exclusion change (T6:140-203); empty box = all eligible (T6:172-180) | T6:144-250 |

Call (T6:667-721 → `start_icf_job()` T6:439-461, a `callr::r_bg` process): `args <- list(input =
sync$peak_detection$outputs, method, crit_w, optmet, reprs = c(emg = reprs_emg), modres, plotset = "make", peaks =
decon_selected_peaks())` (T6:706-707); in the job `args$plotset <- "none"`, `do.call(lcqc::chrom_icf, args)` with
**all warnings muffled** (T6:450), then `icf_plot(main_data without peak_<excluded> columns, plotind = TRUE, asprat =
0.71)` (T6:452-456) and the `peak_*` columns of `main_data` dropped (T6:457). After the job: `hide_excluded_models()`
(T6:519-529), `res$icf_method <- method` (T6:545). Apply is disabled when nothing can be deconvolved
(`has_peaks_to_deconvolve()`, T6:79-100) and asks first when the estimate exceeds `DECON_LONG_SEC = 120` s
(DTm:27, T6:631-654: a modal with *Run anyway*).

Consumed by: report only (chart `modplot$Modeled_Peaks` when *Peak Deconvolution* is chosen, T9:1078). **Not in the
results bundle and not in the digest** (AS:374-390 has no dconv element). Shiny-only: the job, its progress, cancel.

---

## 7. Step `psym` (tab 7)

| Input (`symmetry-`) | Key | Default | Use | Where |
|---|---|---|---|---|
| `symmetry_method` | `psym$method$selected` | `["As","Tf"]` | multiple of `all, Tf, As, tpa`; `"all"` with others → `"all"` (observer T7:395-406, and T7:445-447) | T7:169-179 |
| `symmetry_optmet` | `psym$optmet$selected` | `"nlp"` | `nlp, optim` | T7:187-198 |
| `auto_crit_width_symm` | `psym$manual_crit_s$value` (**= auto**) | TRUE | | T7:214-223 |
| `symmetry_crit_w` | `psym$crit_w_s$value` | **blank at startup** (bug: rendered from `config$psym$crit_w`, T7:227) | 1-floor(N/5) | T7:225-238, T7:64-76 |
| `show_widths` | `psym$show_widths$value` | FALSE | **adds width columns to the results, which enter the digest** (`asym.<column>`) | T7:240-249 |
| `symmetry_peaks_manual` | **not in settings** | **baseline-resolved peaks only** (`ptype == "B"`, or all when no `ptype`), minus excluded (T7:295-311); refilled on every new detection and exclusion change (T7:313-341, 380-385) | `parse_peak_indices(text, nrow(Peak_Extents))` sorted unique (HP:106-147); `"all"` → 1:n; empty → refused ("No baseline-resolved peaks available"), step not done | T7:202-212, T7:452-469 |

Call (T7:422-524): `chrom_asym(input = sync$peak_detection$outputs, method, which_peaks, crit_w, show_widths, optmet,
plotset = "make")` (T7:489-497) inside `withCallingHandlers` that muffles only warnings starting with *"Total Peak
Analysis was not possible for peak "* (T7:498-504); `print(selected_peaks)` to the console (T7:486); `Sys.sleep(1)`.
`tpa_thres` (0.85) and `asprat` (0.71) are the function defaults.

Consumed by: report (`sym`, T9:1070, 1152), bundle `asym` (AS:380). Shiny-only: `symmetry_results`,
`symmetry_used` (T7:365, 530-538), the plotly list.

---

## 8. Step metrics (tab 8)

All metric calls except addmets and visc take `input = sync$peak_detection$outputs` (the full detection, excluded
peaks included). Peak lists are **not** taken from the method file in practice: every new detection result (and every
exclusion change) **overwrites** them with all available peak IDs / adjacent pairs (T8:1717-1726, T8:1461-1480), and
the fill-if-empty observer does the same (T8:1426-1454). Available IDs = `Peak_Extents$peak` minus excluded
(`.all_peak_ids()`, T8:1406-1417). A method loaded **after** detection does set them (SS:629-663); the normal order
(method, file, detect) does not.

### 8.1 `tplate`

| Input (`performance-`) | Key | Default | Use | Where |
|---|---|---|---|---|
| `tplate_method` | `perf$tplate$method$selected` | `["USP","TAN","S5","AH","EMG"]` (`setting_or_default`; pre-1.2.0 USP→TAN, EP→USP) | multiple of `all, USP, TAN, FW, S5, inf, AH, EMG`; "all" exclusivity observers T8:1560-1575, 3212-3217 | T8:485-495 |
| `tplate_imped_met` | `perf$tplate$imped_met$selected` | `["univ"]` | `all, indiv, univ` (T8:1577-1593) | T8:505-515 |
| `tplate_len` | `perf$tplate$len$value` (per-run) | 120 | `NA` when blank; 5-300 | T8:667-678 |
| `tplate_dp` | `perf$tplate$dp$value` (per-run) | 5 | `NA` when blank; 1-10; **len and dp both required if either is given** (T8:2385-2395) | T8:680-691 |
| `tplate_show_widths` | `perf$tplate$show_widths$value` | FALSE | **adds columns that enter the digest** | T8:693-702 |
| `auto_crit_width_tplate` | `perf$tplate$manual_crit_tplate$value` (**= auto**) | TRUE | | T8:704-713 |
| `tplate_crit_w` | `perf$tplate$crit_w_tplate$value` | 5 | 1-max(inf_wd) | T8:715-727 |
| `tplate_deltap` | `perf$tplate$deltap$value` (not per-run) | 10 | `NA` when blank; required when impedance is asked (T8:2365-2369) | T8:729-740 |
| `tplate_visc` | `perf$tplate$visc$value` | 3 | `NA` when blank; required for impedance | T8:742-753 |
| `tplate_t0_mode` | `perf$tplate$t0_mode$selected` | `"peak"` | `manual, peak` | T8:620-630 |
| `tplate_t0_manual` | `perf$tplate$t0_manual$value` | null | manual mode: `t0 = value` | T8:755-767 |
| `tplate_t0_peak_index` | `perf$tplate$t0_peak_index$value` | 1 | peak mode: `t0 = index` (position in the **full** peak table), 1..n−1 | T8:769-781 |

Call (T8:2291-2446): `which_peaks = positions of non-excluded peaks, or "all" when none excluded` (T8:2308-2315);
`pa/ph/prt` = NA unless `AH` or `all` in method, then vectors over all peaks with the integration's `pa`, `pk_ht`,
`acc_apex_rt` at the kept positions (refused when the integration's peak IDs differ, T8:2317-2336);
`chrom_tplate(input, method, pa, ph, prt, len, dp, show_widths, crit_w, which_peaks, deltap, visc, t0, t0_mode,
imped_met)` (T8:2398-2413). The error *"At least one of the peaks elutes before t0!"* is re-raised as an
`lcqc_detect_error` with a plain message (T8:2414-2421); in peak mode the information's dead-time peak number is
rewritten to its ID (T8:2425-2428); `rownames(results) <- NULL` (T8:2429). Refusals (return NULL, results cleared):
no detection, no integration, invalid peak index, impedance without deltap/visc/t0, len xor dp (T8:2292-2395).

### 8.2 `res`

| Input | Key | Default | Use | Where |
|---|---|---|---|---|
| `res_peaks1_manual`, `res_peaks2_manual` | `perf$res$peaks1/2_manual$value` | adjacent pairs of available IDs (method value overwritten, above) | `parse_peak_indices(..., keep_order = TRUE)`; unequal lengths → refused | T8:785-809, T8:1782-1803 |
| `res_method` | `perf$res$method$selected` | `["all"]` | `all, W0, Wtan, W50_1, W50_2, sepret` (T8:1595-1611) | T8:528-538 |
| `res_t0_mode` | `perf$res$t0_mode$selected` | `"peak"` | | T8:631-641 |
| `res_ks_manual` | `perf$res$ks_manual$value` | null | `ks = c(value, "manual")` (**a character vector**) | T8:811-823, T8:1806-1808 |
| `res_ks_peak_index` | `perf$res$ks_peak_index$value` | 1 | `ks = c(index, "peak")` | T8:825-837, T8:1809-1812 |
| `auto_crit_width_res` | `perf$res$manual_crit_res$value` (**= auto**) | TRUE | | T8:839-848 |
| `res_crit_w` | `perf$res$crit_w_res$value` | 5 | | T8:850-862 |

Call (T8:1773-1851): pre-check `.too_few_peaks("res", …)` (T8:86-109: may return a message and **no result, no
error**); `chrom_res(input, peaks1, peaks2, method, ks, crit_w, verbose_res = FALSE)` (T8:1830-1838) wrapped in
`.plain_peak_count_error()` (T8:113-123) and `.with_t0_filter_notice()` (T8:1489-1521: `capture.output` of the
function's `cat()`, messages muffled).

### 8.3 `pv`

| Input | Key | Default | Use | Where |
|---|---|---|---|---|
| `pv_peaks1_manual`, `pv_peaks2_manual` | `perf$pv$peaks1/2_manual$value` | adjacent pairs (overwritten) | as res | T8:866-890, T8:1929-1946 |
| `auto_crit_width_pv` | `perf$pv$manual_crit_pv$value` (**= auto**) | TRUE (`!isFALSE`) | | T8:892-901 |
| `pv_crit_w` | `perf$pv$crit_w_pv$value` | 5 | | T8:903-915 |

Call (T8:1922-1968): `utils::capture.output(result <- chrom_pv(input, peaks1, peaks2, crit_w))` (T8:1954-1959). No
dead time.

### 8.4 `retf`

| Input | Key | Default | Use | Where |
|---|---|---|---|---|
| `retf_t0_mode` | `perf$retf$t0_mode$selected` | `"peak"` | passed as `t0_mode` | T8:642-652 |
| `retf_t0_manual` | `perf$retf$t0_manual$value` | null | manual: `t0 = value` (`req()`: blank stops silently) | T8:968-980, T8:2032-2038 |
| `retf_t0_peak_index` | `perf$retf$t0_peak_index$value` | 1 | peak: `t0 = index` | T8:982-994 |
| `retf_peaks_manual` | `perf$retf$peaks_manual$value` | all available IDs (overwritten) | `parse_peak_indices()` sorted unique | T8:996-1007, T8:2042-2048 |
| `auto_crit_width_retf` | `perf$retf$manual_crit_retf$value` (**= auto**) | TRUE | | T8:1009-1018 |
| `retf_crit_w` | `perf$retf$crit_w_retf$value` | 5 | | T8:1020-1032 |
| `retf_ref` | `perf$retf$ref$selected` | `"none"` | `retf_ref_wanted()` (T8:924-950) is the wanted peak; the select offers `none` + available IDs and selects the wanted one only when offered (T8:951-965); `ref = as.integer(input$retf_ref)`, NA → NULL (T8:2054-2055) | T8:924-965 |

Call (T8:2023-2084): `.too_few_peaks("retf", …)`; `chrom_retf(input, t0_mode, t0, peaks, crit_w, ref)`
(T8:2068-2075) with the same two wrappers as res.

### 8.5 `sepf`

Inputs `sepf_peaks1/2_manual` (`perf$sepf$peaks1/2_manual$value`, adjacent pairs, overwritten, T8:1036-1060),
`sepf_t0_mode` (`perf$sepf$t0_mode$selected`, `"peak"`, T8:653-663), `sepf_ks_manual` (`perf$sepf$ks_manual$value`,
null, T8:1062-1074), `sepf_ks_peak_index` (`perf$sepf$ks_peak_index$value`, 1, T8:1076-1088),
`auto_crit_width_sepf` (`perf$sepf$manual_crit_sepf$value`, TRUE, T8:1090-1099), `sepf_crit_w`
(`perf$sepf$crit_w_sepf$value`, 5, T8:1101-1113). Call (T8:2142-2212): `ks = c(value, "manual"|"peak")`;
`.too_few_peaks("sepf", …)`; `chrom_sepf(input, peaks1, peaks2, ks, crit_w)` (T8:2197-2203) with both wrappers.

### 8.6 `addmets`

| Input | Key | Default | Where |
|---|---|---|---|
| `addmets_which_mets` | `perf$addmets$which_mets$selected` | `["all"]` (exclusivity T8:1613-1629) | T8:551-561 |
| `addmets_t0` | `perf$addmets$t0$value` | 2 (**a number of its own: not the retf t0, not a peak**) | T8:1117-1129 |
| `addmets_len` | `perf$addmets$len$value` (per-run) | 120 | T8:1131-1142 |
| `addmets_flow` | `perf$addmets$flow$value` | 10 (a database version sets it from `conditions$flow`, DM:118-119) | T8:1144-1155 |
| `addmets_id` | `perf$addmets$id$value` (per-run) | 8 | T8:1157-1168 |
| `addmets_deltap` | `perf$addmets$deltap$value` | 10 | T8:1170-1181 |
| `addmets_visc` | `perf$addmets$visc$value` | 3 | T8:1183-1194 |
| `addmets_dp` | `perf$addmets$dp$value` (per-run) | 5 | T8:1196-1207 |

Call (T8:2584-2640): needs a detection (`req`) but does not use it; t0 and len required; flow/id/deltap/visc/dp
required for any metric but linvel; `chrom_addmets(which_mets, t0, len, flow, id, deltap, visc, dp)` (T8:2620-2629).
Not cleared by a new detection.

### 8.7 `visc`

| Input | Key | Default | Where |
|---|---|---|---|
| `visc_which_solv` | `perf$visc$which_solv$selected` | `["meoh"]`; water only with exactly one of MeOH/MeCN, else reset to `h2o` (T8:1631-1662) | T8:581-591 |
| `visc_fractype` | `perf$visc$fractype$selected` | `["vol"]` | T8:601-611 |
| `visc_temp` | `perf$visc$temp$value` | **25 hard-coded** (T8:1213), range from the solvent tables (T8:362-406) | T8:1211-1223 |
| `frac_1` … `frac_n` | **not in settings** (commented out, SS:387-391) | `round(1/n, 5)` each | T8:2700-2723 |

Call (T8:2846-2889): fractions summing to 1 within 1e-6 (n ≤ 2) or 0.01 (n ≥ 3), else refused; scaled to sum 1;
`chrom_visc(ids, fracs, frac_type, temp)` (T8:2881-2886). **The result is only displayed**: it is not written to `sync`,
not fed into `tplate_visc`/`addmets_visc` (the calculator buttons only switch panels, T8:3249-3254), not in the
report, not in the bundle.

### 8.8 Outputs consumed later

`metrics$tplate_outputs` → report (`tpl`, required), bundle `tplate`; `res/pv/retf/sepf/addmets_outputs` → bundle;
`retf_outputs` → report RRT (`rrt_ref()` needs `ref` and an `rG` column, T9:630-633, 1193); `addmets_outputs` →
report `ext` when `add_addmets` (T9:1153-1157). Column inputs feed the bundle **whether or not tab 8 ran** (§10).

---

## 9. What tab 9 (report) reads

*Review:* the T9 line numbers in this section are those of `f77a376`; tab 9 has moved since (at `9365608`: chart T9:1126, plates T9:1147, available peaks T9:901, render arguments T9:1203-1287, `rrt_ref()` T9:683, spec stash T9:365-390). Tab 9 is outside `lcqc_process()`, so they were not remapped one by one. The report now also has `metric_K/RS`, `spec_K/RS` (hashed) and `tpars_detect/instr` (not hashed: `tpars_*`); all are in 1.3.0-rc1.

* From `sync`: `integration$outputs$plot` or `deconvolution$outputs$modplot$Modeled_Peaks` (chart, T9:1078);
  `metrics$tplate_outputs` (required, T9:1099-1104); `symmetry$outputs` (T9:1070); `metrics$addmets_outputs`
  (T9:1153-1157); `metrics$retf_outputs` (RRT, T9:630-633, 1193); `peak_detection$outputs` (S/N `det`, the S/N note
  read from `information`, T9:646-654, 1189-1192; peak counts T9:94-98); `peak_detection$excluded_peaks`
  (T9:119-122, 893); `integration$outputs$integ_res$peak` (available peaks, T9:857).
* Inputs (`rep-`, all in `rpr`): `which_chart`, `peak_indices` (→ `which_pks`, T9:853-927), `pnms` (semicolon
  rule, `split_peak_names`), `pconcs`, `add_tpa`, `add_addmets`, `metric_USP/TAN/AH/S5/EMG/As/Tf/SN/NM/RRT`
  (T9:958-967), `spec_*` (T9:970-1022), `tpars_*` (T9:1026-1051), `asprat`, `asprat_tpa`, `fontsize`, `expath`.
  Not in settings: `clogo` (logo upload, T9:48-52, 1151), `add_pnums` (**no such input exists**: always NULL,
  T9:1228). Spec stash: `spec_stash` (T9:356-376, ST key `report.spec_stash`), refilled by
  `ud$rpr_set_spec_stash` on method load (SS:716-719).
* Call: `lcqc::lcqc_render(...)` (T9:1316). The report produces no data the engine needs; tab 9 is out of scope for
  `lcqc_process()` except that its `tpars_*` fields enter the bundle (§10).

---

## 10. The results bundle and the digest (what equivalence compares)

`lcqc_results_bundle()` (LK:425-427) = `lcqc_results_bundle_legacy(snapshot$content)` (AS:237-391); digest = 
`lcqc_results_digest(summary$peaks, summary$results)` (AS:916-940) over `lcqc_analysis_summary()` (AS:751-895).

| Bundle element | Source in the app | In the digest |
|---|---|---|
| `peaks` | integration `integ_res` (else detection `Peak_Extents`) minus excluded; `rt = acc_apex_rt` (else `apex_rt`); `peak_name` from a `Compound/compound/Name/peak_name` column if any (AS:271-306) | yes (all columns) |
| `detect` | `Peak_Extents` minus excluded | yes, every numeric column except `ind_*` as `detect.<col>` (AS:784-786) |
| `tplate`, `asym`, `res`, `sepf`, `pv`, `retf`, `addmets` | `sync$metrics$*_outputs$results`, `sync$symmetry$outputs$results` | yes (mapped codes + `element.<col>`) |
| `column` = `len_mm, id_mm, dp_um, flow` | **inputs** `performance-tplate_len`/`addmets_len`, `addmets_id`, `tplate_dp`/`addmets_dp`, `addmets_flow`, falling back to settings (AS:357-367) | yes (`len_mm`, …, and `Nm_<method>` = N / (len/1000), AS:787-798) |
| `conditions` = `mp, flow, temp, inj, sp, bp` | inputs `rep-tpars_*`, falling back to `rpr$tpars_*` (AS:368-369) | yes (`flow` only when `column$flow` is NA; `temp`, `bp`, `inj` as numbers or text, AS:817-829) |
| `chromatogram` (+ `corrected`) | `sync$infile$chromatogram`, `sync$baseline$corrected_data` | no (trace only) |
| `metadata`, `signal_unit`, `raw_files`, `settings` | `sync$infile$metadata`, files kept in the state | no |
| deconvolution, smoothing, viscosity | — | **not in the bundle** |

---

## 11. Method-file keys that no step reads

| Key | Why |
|---|---|
| `pdet$amp_thres_pars$quant$value`, `pdet$amp_thres_pars$diff$value` | no input exists; saved as null; DS values (10, 5) never reach a call (§4.1) |
| `pdet$ma$pts_first`, `pts_second`, `passes_first`, `passes_second` | no input exists (SS:268-273, SS:550-553); smoothing points come from tab 3 |
| `psym$start_peak`, `psym$end_peak`, `psym$reprs` | no input exists (SS:315-321, SS:614-620) |
| `psym$peaks_psym` | only in DS; never written (SS:313-322) nor read |
| `rpr$which_pks` | written from `rep-peak_indices` (SS:400), never loaded (SS:698) |
| `perf$res|pv|sepf$peaks1_manual/peaks2_manual`, `perf$retf$peaks_manual` | loaded, but overwritten by every new detection (§8); effective only when the method is loaded after detection |
| `perf$visc$which_solv/fractype/temp` | read by the viscosity step, whose result reaches nothing (§8.7) |
| `dconv$*` | read by deconvolution, whose result reaches only the report chart (not the bundle) |
| `dimp$simtable`, `dimp$pcas`, `dimp$ptable`, `dimp$pnames`, `dimp$metadata` | reader options for tables, names and metadata; no effect on the chromatogram passed on (metadata reaches bundle `metadata`, not the digest) |
| `rpr$*` other than `tpars_mp/flow/temp/inj/sp/bp` | report only (the six `tpars` enter the bundle `conditions`) |
| `lcqc_version` | only `legacy_method_fix()`/`plate_keys_fix()` |

---

## 12. Inputs and state not in the method file that change results

| What | Effect | Where |
|---|---|---|
| Chromatogram choice (`infile-chromatogramChoice`, `shim_chrom_sel`) | which channel/wavelength is processed (default: the first) | T1:1563-1593, 1773-1777 |
| Time / intensity columns (`shimTimeColumn`, `shimIntensityColumn`, `timeColumn`, `intensityColumn`) | which data are processed | T1:701-717, 1092-1141, 1700-1752 |
| Mode auto-detection | overrides `dimp$mode` for a new ASCII file | T1:1189-1223, DL:172-205 |
| CSV time-unit hint | overrides `dimp$csvTimeUnit` for a new file (×1/60) | T1:723-807 |
| Blank injection (`peak_detect-blank_file`) | S/N of every peak | T4:400-475, T4:1221 |
| Manual Peak Filtering (`excluded_peaks`) | removes peaks from every result; changes `which_peaks` of plates | T4:1331-2002 |
| Peaks to deconvolve (`deconvolution-deconvolution_peaks`) | which groups are modelled (report chart only) | T6:140-250 |
| Symmetry peaks (`symmetry-symmetry_peaks_manual`) | which peaks get Tf/As/TPA (default: resolved peaks only) | T7:295-385 |
| Tab-8 peak lists (as auto-filled) | which pairs get Rs/α/p-v and which peaks get k | T8:1426-1480, 1717-1726 |
| Viscosity fractions `frac_i` | viscosity result (no downstream effect) | T8:2700-2723 |
| `config$pdet` (the installed DS) | **all Target-mode detection settings**; the z-score grid when z-scores are not chosen | T4:57-76, 102 |
| Earlier input values | a key missing from a loaded file keeps the previous value (§0.2) | SS:456-748 |
| Order of loading | peak lists of a method loaded after detection are used, before detection are overwritten | T8:1717-1726 |
| `sync$config` (absent) | tab-3 auto-estimate never corrects the baseline again; it runs on the tab-2 **corrected** signal, so the dead branch would only have corrected twice (display and gate only) | T3:363, T3:287-295 |

---

## 13. Hard spots for a headless engine, with the proposed decision (superseded by section 15)

Each "not in settings" entry gets a decision (spec 3.1). **D** = derive in the engine as the app does; **S** = add a
setting whose default reproduces today (settings upgrade in `lcqc_settings_upgrade()`); **C** = take from `ctx`.

1. **Chromatogram choice** — S: `dimp$chromatogram` (default `""` = first chromatogram, as today); a method made from
   a session saves the chosen name. Without it a PDA method cannot say which wavelength it certifies (spec 2.1
   `conditions$wl` is text only).
2. **Time / intensity columns** — D with the app's rules (T1:701-717 CSV, T1:1717-1741 instrument); optional S
   (`dimp$time_col`, `dimp$signal_col`, default `""` = the rule) if a review wants them pinned.
3. **Mode detection, CSV time-unit hint** — D (`detect_shimadzu_mode()` must move to the package with `read_data()`,
   it lives in DL:172-205; the hint function T1:723-735 too).
4. **RT window** — D from the saved values (`""`/null = open side; one-sided allowed); text/ANDI re-read with
   `trange`, binary `read_shim_bin(trange = )` directly (the cache is the app's optimisation).
5. **Baseline and smoothing are argument providers, not data providers** for detection: the engine must build
   `bline_method`/`bline_pars` (with the `unlist()` coercion and `rm_neg = TRUE` for None) and `smooth`/`ma_pts`/
   `ma_passes` (with `rep(, 2)` / `rep(, 3)`) from the settings exactly as T4:1172-1238. The baseline call is still
   needed for the bundle trace and the failure gate; the tab-3 `chrom_width()` call (with `bcorr = "none"`) is needed
   only as the gate (an auto estimate that fails stops the app) — D, and record it as `error:smooth`.
6. **Target mode reads the installed DS**, not the method — D (read `app_default_settings()$pdet` like the app) and
   flag in the review: a later LCQC that changes DS changes Target results without a settings change. Alternative S:
   freeze those values into the version at creation.
7. **Blank** — C (`ctx$blank` / `lcqc_process(blank = )`), picked with `blank_pick()` semantics; note the app picks
   the blank's columns from the **CSV** column selects even for instrument samples (T4:424).
8. **Excluded peaks** — none in the engine (a hand-filtered analysis is an app row, spec 4.3). *Amended (PE4,
   2026-12-25):* hand peak edits are in the engine: `lcqc_process(peak_edits =)` replays the edit log on the detection
   result (`lcqc_peak_edit()`), as tab 4 does on Apply. Excluded peaks and hand-picked tab-8 pairs still are not: an
   analysis that has them is an app row, and its evaluation's flag detail says so (`with_exclusions`).
9. **Deconvolution peaks** — D (`decon_eligible_peaks()`, DTm:32-37, must move to the package); run `chrom_icf()`
   in-process with warnings to the log; the app's callr job and the 120 s confirmation are app-only.
10. **Symmetry peaks** — D: baseline-resolved (`ptype == "B"`) peaks, not "all" (see §14.3).
11. **Tab-8 peak lists** — D: all IDs for k, adjacent pairs for Rs/α/p-v (the method's values are ignored, as the app
    ignores them in the normal order); named-role overrides per spec 3.1 replace these.
12. **Reference peak** — from `perf$retf$ref`, used only when it is one of the available IDs, else NULL (T8:951-965).
13. **Dead-time peaks** — `perf$tplate$t0_peak_index`, `perf$retf$t0_peak_index`, **and `perf$res$ks_peak_index`,
    `perf$sepf$ks_peak_index`** are peak numbers (§14.2). `ks` must be built as `c(value, mode)` (character).
14. **Column dimensions and conditions** — C: `ctx$column$len_mm` → `perf$tplate$len` and `perf$addmets$len`;
    `dp_um` → both `dp`; `id_mm` → `perf$addmets$id`; `ctx$conditions$flow` → `perf$addmets$flow` (as
    `db_apply_conditions()` does) and the bundle. **Open for review**: back pressure (`tpars_bp` is per-run, but
    `perf$tplate$deltap`/`perf$addmets$deltap` are method values and not linked), the viscosity
    (`perf$*$visc` is a method value; the viscosity step never feeds it) and `perf$addmets$t0` (a fixed number, not
    the void marker). The bundle's `column` must be the values used, and for equivalence the harness must give
    `ctx$column` the values the app inputs held (the app has values even when tab 8 never ran: defaults 120/8/5/10).
15. **Missing keys** — the app keeps earlier input values; the engine fills from DS (`lcqc_settings_upgrade()`).
    Equivalence holds only for a fresh app session; the harness must start fresh for each reference file.
16. **Legacy paths** — `legacy_method_fix()` applies to method files and database versions but not to analysis
    settings (SS:1051-1062, DM default `legacy = TRUE`); `lcqc_settings_upgrade()` needs that flag (or the caller
    knows the origin).
17. **Silent refusals** — `req()` stops (blank t0 in manual mode, unequal pair lengths) and the pre-checks
    (`.too_few_peaks`, tplate's impedance/len/dp checks, addmets' required values, visc fractions) give **no result
    and no error** in the app. The engine must give the same "no result" (with a log note), not an error, for the
    digest to match.
18. **Range checks** — the app refuses to run a step with an out-of-range or blank value (§0.3, with data-dependent
    bounds). The engine must apply the same checks (spec 2.1 approval checks only cover some) or the batch computes
    results the app would refuse.
19. **Console output** — `print(selected_peaks)` (T7:486), `cat()` in `chrom_smooth()`/`chrom_res()`/…, and
    `traceback()` on detection errors (T4:1306-1309): `lcqc_process()` must capture all (spec 3.2 already says so).
20. **Two bugs that change startup defaults**: `manual_width_decon` (T6:340) and `symmetry_crit_w` (T7:227) start
    blank instead of 5 because the renderers read `crit_w` instead of `crit_w_d`/`crit_w_s`. No effect while the auto
    box is ticked (default); an engine that takes DS's 5 differs only for a session that unticks auto without typing.
    Fix in the app (one word each) rather than reproduce.

---

## 14. Discrepancies with spec section 3 (and 2.1)

1. **`smooth` is not optional** (spec 2.1 "steps … + `smooth` when smoothing is not none"). In the app tab 4 cannot
   run before tab 3 was applied or skipped, and detection always takes `sync$smoothing$params` (signal `"None"` still
   gives `smooth = c("none", <deriv>)` and the derivative smoothing parameters). Likewise `baseline` always runs
   (None included: it sets `applied`). The `steps` list should treat `baseline` and `smooth` as always present, or
   the detect builder must derive their arguments whether or not they are listed.
2. **`LCQC_PEAK_NUMBER_FIELDS` misses two fields** (spec 2.1): `perf$res$ks_peak_index` and
   `perf$sepf$ks_peak_index` are the dead-time peak numbers of Rs and α in "peak" mode (T8:1809-1812, 2178-2181). *Review:*
   done in WP1 (`R/method_spec.R:31-41` lists both, and `perf$retf$peaks_manual`).
   Spec 3.1 "t0 = the void marker's peak number when the t0 mode is peak" must apply to all four t0 fields
   (`tplate`, `retf`, `res`, `sepf`). Conversely `perf$res|pv|sepf$peaks*_manual` and `perf$retf$peaks_manual` are
   listed but have no effect today (§8, §11).
3. **`which_peaks` "all" is not what the app does for symmetry**: tab 7 models only baseline-resolved peaks by
   default (T7:295-311). With `which_peaks = "all"` the engine would add Tf/As of fused peaks and the digest would
   differ. Plates use all non-excluded peaks (= "all" in a batch), so the spec holds for `tplate` only.
4. **ctx$column / ctx$conditions are under-specified** (spec 3.1): the app has four column values (`tplate` len/dp,
   `addmets` len/id/dp), flow in `addmets`, back pressure in two places of tab 8 plus `tpars_bp`, viscosity in two
   places, and a separate `addmets$t0` (§13.14). The mapping needs a decision before the builders.
5. **Completion flags for *Run all steps*** (spec 3.3 "waits for each step's completion flag in `sync`"): only plates
   set `sync$metrics$completed`; Rs, p/v, k, α and addmets have no `sync` flag (use their `*_outputs`), viscosity has
   nothing in `sync`; deconvolution completes asynchronously and may stop at the *Long deconvolution* dialog; a
   metric refused by a pre-check leaves its output NULL without an error (so "done" and "refused" look alike).
6. **What moves into the package** (spec 3.1 list) should also include `detect_shimadzu_mode()` (DL:172-205),
   `csv_default_cols()`/`csv_time_unit_hint()` (T1:701-735), `parse_num_list()` (AD:10-24), `detect_rej_param()`
   (AD:512-518), `detect_zscore_pars()`/`detect_mode_params()` logic (T4:42-120), `decon_eligible_peaks()`
   (DTm:32-37) and `parse_peak_indices()` (HP:106-147), or the builders re-implement them (the equivalence test
   catches drift either way).
7. **Deconvolution does not reach the digest** (bundle has no dconv element): `dconv` in `steps` costs minutes in a
   batch and changes nothing the database stores; the equivalence test cannot check it. Viscosity likewise.
8. **Target mode depends on the installed defaults**, not on the method settings (§13.6): a method's
   `settings_sha256` does not cover what Target mode used.
9. Spec 3.1 says `read_data()` moves "without the `session` argument"; it also calls `showNotification()` /
   `show_error()` / `show_warning()` for every message (DL:26-33), which the package version must turn into
   conditions or log notes.

---

## 15. Decisions (review)

Review of this inventory against the code (`9365608` and the uncommitted Target Peaks skim change), before any
builder. These decisions replace the proposals of section 13 and answer section 14; where they change the spec the
item says so (WP2 carries the spec changes into `design/phase3_certificates_spec.md` with its first builder commit).

### 15.1 Corrections made to this inventory

1. Line references of `settings_server.R` moved by the report keys added after `f77a376` (+6 lines from SS:441, +9
   from SS:728): all 36 SS references are updated (e.g. `update_<module>_inputs()` SS:456-745, Target keys
   SS:565-576, the Save/load import SS:1051-1062, `perf_get_retf_ref()` SS:1135). SS:1052 (`skip_per_run`) was one
   line off already at `f77a376`.
2. `detect_shimadzu_mode()` is DL:172-205 (not 162-205); `csv_table_start()` is DL:145-170 (not 145-180).
3. `chrom_detect()`'s internal width estimate is R/chrom_detect.R:493 at HEAD (not 494); every chrom_detect.R line
   cited moves by +5 with the uncommitted skim change (roxygen only: no argument, no default changed).
4. Tab 9 references are those of `f77a376` (tab 9 moved throughout); main anchors at `9365608` are given in section 9.
5. Tab 3 (3.2, 12): the auto estimate runs on tab 2's **corrected** signal (so "without baseline" was wrong: it is
   without a second correction); an error of `chrom_smooth()` gates detection too; the SG check of the derivative
   method is skipped for signal `"None"`.
6. Order (0.3): the clear lists of tabs 1 and 2 do not hold `pv_outputs` (stale p/v survives a new file, baseline or
   smoothing until the next detection); `baseline$applied` and `smoothing$params` survive a new file; *Run all
   steps* must wait for a new value, not a non-NULL one, and for the browser round trip of the refilled peak boxes.
7. Blank (4.1): picked once, at upload, from the channel selected then; read with `read_chrom()` defaults (no RT
   window, no CSV time unit, no reader options).
8. 14.2 is resolved (WP1 added both `ks_peak_index` fields to `LCQC_PEAK_NUMBER_FIELDS`).
9. Added (not in the inventory before): **every step's inputs are saved as the tab shows them, while detection uses
   tabs 2 and 3 as they were applied** (`sync$baseline$applied`, `sync$smoothing$params`), and every tab's results
   are those of its last Apply. A session whose inputs were edited after Apply saves settings that do not produce its
   results (15.5).
10. Added: the Target Peaks skim change (`.tp_skim_area()`, `.tp_dip()`) adds no argument, key or input; it changes
    which candidates Target mode keeps, and adds a "ride on the tail or front" line to `information`. The engine does
    not parse `information` for flags (15.4, `target_short`).

Checked and found right (spot checks at the cited lines): the tab-4 argument building (T4:1157-1238, incl. the
`unlist()` of `bline_pars`, `rm_neg`, `to_method()`, `rep(, 2)`/`rep(, 3)`, the Target branch T4:57-76 and the
z-score fallback T4:99-103), `config` = the installed DS read once (APP:147-162, never changed in a session except
`rpr$expath`), the chromatogram/column rules (T1:1563-1593, 1700-1777, 1935-1965), mode detection and the CSV
time-unit hint (T1:745-816, 1185-1223), the tab-7 resolved-peak rule (T7:294-322, 380-385), the tab-8 overwrite of
the peak lists (T8:1406-1480, 1717-1726), the plate call (T8:2291-2432), the refusals (T8:86-123, 1773-1830), the
product dimensions of a column link (LK:166-178) and `db_apply_conditions()` (DM:105-121).

### 15.2 What `lcqc_step_args()` reproduces exactly

The contract: for a **fresh app session** in which the method was applied **before** the file was loaded, with no
peak exclusions, no hand-edited peak box, the Apply of each tab pressed once in order, and the blank given as
`ctx$blank` (or none), `lcqc_step_args(settings, step, ctx)$args` equals the argument list the tab passes to its
`chrom_*` call (sections 1-8), compared with `expect_equal()` after normalising integer/double storage of numeric
leaves (Shiny and `jsonlite::read_json()` disagree on whole numbers; the values are the same). In particular:

* **read**: the reader and its options as 1.2 (CSV: `lcqc_read_csv()` with `csvSep/csvDecsep/csvHeader`, then the
  time unit, then the RT cut by base-R subsetting; instrument: `read_andi()`/`read_shim()`/`read_shim_bin()` with the
  saved options, read once with `trange = NA` and again with `c(lo, hi)` **only when the window cuts the file**
  (full range floored/ceiled to 3 decimals, one-sided windows as `-Inf`/`Inf`); binary files are read directly with
  `read_shim_bin(trange = )`, the app's cache being an optimisation the equivalence test covers). The mode is the
  detected one when `detect_shimadzu_mode()` recognises the file, else `dimp$mode`; the CSV time unit is the column
  name's hint when there is one, else `dimp$csvTimeUnit` (the new-file rule with a method-set unit, T1:762-807); the
  reader is chosen from the file (`format = "auto"`), not from `dimp$dataSource`, which in the app only decides which
  upload box is used (a mismatch there gives no result, not other results). The chromatogram and columns follow
  15.4 (new keys; `""` = the app's rules). The data frame passed on has the time and signal columns first and every
  other column kept, as T1:1960-1963.
* **baseline**: `bline_als/chang/isrea/poly(input = signal, …)` with the saved parameters, `None` without a call
  (the bundle trace `corrected`, and the gate: an error stops the run as `error:baseline`).
* **smooth**: the gate only: with signal method ≠ `None` and auto, `chrom_width(rtime, Corrected_Signal,
  start_smooth = c(pts %||% 7, passes %||% 1), bcorr = "none", bpars = "default", ampfrac = 0.05, smooth_method)`;
  then `chrom_smooth(Corrected_Signal, signal, pts, passes)`; the SG derivative refusal. Any failure →
  `error:smooth`. Its output is not used later.
* **detect**: exactly T4:1157-1238: `bline_method`/`bline_pars` with `unlist()` of the parameters without `rm_neg`
  (all character for `chang`), `rm_neg = TRUE` for `None`, `bline_*` omitted for `None`; `smooth =
  c(to_method(signal), to_method(deriv))`; `ma_pts = c("auto", start_pts)` / `rep(pts, 2)`, `ma_passes = c("auto",
  start_passes)` / `rep(passes, 3)`; `trange = range(time)`, `pnms = NA` (NULL in Target mode), `asprat = 0.71`,
  `plot_corr = TRUE`, `plotset = "make"`; `sn_win` not finite or ≤ 0 → 5; `npeaks = NA` in Manual mode; the
  Manual/Target parameter sets of `detect_mode_params()` (15.3 R2). The tab-2/3 arguments are built from the
  **settings** (what the app saves), which equal `applied`/`params` under the contract.
* **integ, dconv, psym, tplate, res, pv, retf, sepf, addmets, visc**: the calls of sections 5-8 with their argument
  transformations (`crit_w = "auto"` when the misnamed `manual_crit*` box is TRUE, `ks = c(value, mode)` as
  character, `reprs = c(emg = "emg1"|"emg2")`, `"all"` alone when listed with others, NA for blank numbers, the peak
  sets of 15.3). For `dconv` the arguments are those of the job (`plotset = "none"`, T6:450) and the run is
  in-process with warnings to the log.

Not reproduced (no effect on results): notifications, progress, `Sys.sleep()`, console output (captured, spec 3.2),
the plots redrawn for excluded peaks, the callr job, the 120 s confirmation, the filter-guide ranges.

### 15.3 App quirks: reproduced, or fixed in both places

**Reproduced** (the engine does what the app does; no app change):

* R1 The tab-2/3 argument rules of 15.2 (`unlist()` coercion, `rm_neg = TRUE` for None, `rep(, 2)`/`rep(, 3)`,
  `"auto"` vectors), and `chrom_detect()` making even manual points odd.
* R2 **Target mode takes its detection settings from the installed `default_settings.json`** (`pdet`:
  `amp_thres_method`, `ampfrac`, `sens_*`, `det_bunch`, `der_thres_method*`, `amp_thres_pars$zscore`, `rej_logic`;
  `rej` all NA; `tp_escalate = TRUE`), and Manual mode takes the z-score grid from it when z-scores are not chosen.
  The engine reads the same file (one internal package reader of `default_settings.json`, which the app's
  `app_default_settings()` may call; no behaviour change). These values are constants of an LCQC version like its
  algorithms (the skim change shows Target results change between versions anyway), and every record keeps its
  `lcqc_version`. Guard: `test-engine.R` pins the DS `pdet` values Target mode uses, so a change to them fails a test
  and must be listed in NEWS as a results change. No new keys (15.4).
* R3 `ampfrac` is 0.05 unless `quant`/`diff` is chosen; `pdet$amp_thres_pars$quant/diff` are never read.
* R4 Symmetry models the **baseline-resolved peaks only** (`ptype == "B"`, all when there is no `ptype`). With
  named peaks (spec 3.1) a fused named peak gets no Tf/As (`no_value`, log note "not baseline-resolved"), as in the
  app; `which_peaks = "all"` holds for plates only (spec 3.1 to be corrected).
* R5 The tab-8 peak lists are derived (all available IDs for k; adjacent pairs for Rs, α, p/v); the method's
  `peaks*_manual` values are ignored, as every new detection overwrites them in the app. Named-peak overrides (spec
  3.1) replace these; the app's arming (WP5) must re-apply them **after** the overwrite observer of T8:1717-1726
  (priority below −1), or the next detection wipes them.
* R6 The reference peak is `perf$retf$ref` only when it is an available peak ID, else none.
* R7 The four dead-time peak fields are positions in the full peak table (= IDs without exclusions); `ks` is
  `c(value, mode)` (character).
* R8 Silent refusals (`req()` stops, `.too_few_peaks()`, the plate, addmets and viscosity pre-checks): no result,
  no error, a log note (`refused:<step>` in `log$notes`); nothing enters the bundle, as in the app.
* R9 Back pressure, viscosity and the addmets dead time are method values: `perf$tplate$deltap/visc`,
  `perf$addmets$deltap/visc/t0` come from the settings, never from `ctx$conditions$bp` or the viscosity step
  (whose result reaches nothing). `ctx$conditions$flow` (first number, as `db_first_number()`) replaces
  `perf$addmets$flow` when given, as `db_apply_conditions()` does for an armed version.
* R10 Column dimensions: `ctx$column` (`len_mm` → `perf$tplate$len` and `perf$addmets$len`, `dp_um` → both `dp`,
  `id_mm` → `perf$addmets$id`, as `db_link_registry_values()` maps a product); a missing value takes the DS default
  (120 mm, 8 mm, 5 µm), as the app's untouched inputs do (per-run fields are never loaded from a method). The bundle
  `column` holds the values used. (A plates-per-metre spec on a column without a product length is a WP3 plan
  check, not an engine default.)
* R11 Blank: read with `read_chrom()` defaults (no RT window, no time unit, no reader options), warnings and
  messages to the log; channel = the sample's chromatogram name when the blank has it, else its first; columns =
  the sample's CSV time and signal columns when the sample is a CSV and the blank has both, else columns 1:2;
  non-finite rows dropped. A blank that cannot be read or has < 10 points → `error:detect` (the app refuses such an
  upload and keeps no blank, so it never reaches detection; a batch that was given a blank must not silently measure
  the noise on the sample instead). (The app uses the CSV selects even for instrument samples; in a fresh session
  they are empty there, so 1:2 is the app's result.)
* R12 CSV RT window by base-R subsetting (rows with NA time become NA rows, as T1:1026-1062).
* R13 Viscosity fractions `round(1/n, 5)` each, then scaled to sum 1; deconvolution peaks =
  `decon_eligible_peaks(pe, modres)`.

**Fixed in both places** (the engine has the fixed behaviour; the app change is part of WP2 stage B and listed):

* F1 `manual_width_decon` and `symmetry_crit_w` start blank instead of 5: tab 6 renders from `config$dconv$crit_w`
  (T6:340) and tab 7 from `config$psym$crit_w` (T7:227). App change: read `crit_w_d` / `crit_w_s`
  (`tab6_deconvolution_server.R`, `tab7_peak_symmetry_server.R`, one word each). The engine fills both from DS (5).
  Effect only for a session that unticks the auto box without typing a width (today refused as blank).

**App-only fixes needed by *Run all steps*** (no engine counterpart; WP2 stage C / WP5):

* A1 Add `pv_outputs` to the clear lists of tab 1 (T1:1973-1981) and tab 2 (`lcqc_later_steps`, T2:14-21), so that
  every step's output is NULL until it is recomputed for the current chromatogram.

**Not fixed in 1.4.0** (tab 4 is closed to WP2; to be fixed later in the app and the engine together, never in one
only): the blank ignores the sample's RT window and CSV time unit (a CSV blank in seconds gives misplaced noise
windows), and is picked from the CSV column selects. Described for the tab-4 owner; the engine reproduces it (R11).

### 15.4 New method-file keys

A method version must determine which data are processed. Three keys are added (settings upgrade in
`lcqc_settings_upgrade()`; default `""` = today's rule, so every existing file keeps its behaviour):

| Key | Meaning | Saved by the app as |
|---|---|---|
| `dimp$chromatogram$selected` | name of the chromatogram (channel, wavelength, TIC/EIC) | `""` when it is the file's first chromatogram (or the file has one), else its name |
| `dimp$time_col$selected` | time column of that chromatogram / CSV | `""` when it is the column the rule picks for this file (T1:701-717 CSV, T1:1700-1752 instrument, with no "last good" carried from another file), else its name |
| `dimp$signal_col$selected` | signal column | same |

* Engine: `""` → the rule; a name → that chromatogram/column; a name the file does not hold → `error:read` with the
  name in the message (a certificate is never made from another channel silently). The run log and the bundle
  `metadata` record the chromatogram and columns used.
* App: `get_current_settings()` writes them as above (tab 1 exposes the rule's choice for the comparison, as it
  does for the RT window); `update_dimp_inputs()` keeps them as *wanted* values (like `retf_ref_wanted()`) and
  applies them when a file holding them is (or gets) loaded; a wanted name the file lacks → the rule and a warning
  notification (interactive).
* **Hash-neutral**: `lcqc_settings_hash()` drops these three paths when the value is `""` or absent (an internal
  list next to `LCQC_SETTINGS_HASH_EXCLUDE`). No stored hash contains them, so every stored `settings_sha256` stays
  valid and a 1.3.0 version still matches analyses made on the default channel and columns; a version or analysis
  that names a non-default channel differs, as it should. Saving `""` for the default (instead of always the name)
  is what keeps that true; the price is that a method whose channel is the first one follows each file's first
  channel, as 1.3.0 did (the condition `wl` names the wavelength on the certificate).
* Not added: Target-mode settings (R2), the blank (`ctx`, per run), peak lists, symmetry/deconvolution peaks and
  viscosity fractions (derived, R4, R5, R13), `dataSource` (derived from the file).

### 15.5 Run semantics and order (changes to spec 2.1, 3.2-3.4)

* **`baseline` and `smooth` always run** (they gate detection and provide its arguments); `steps` lists the steps
  from `detect` on. A stored list that names or omits them means the same. Spec 2.1 "+ `smooth` when smoothing is
  not none" is dropped.
* **Errors**: an error in `read`, `baseline`, `smooth`, `detect` or `integ` stops the run (`error:<step>`). An error
  in `dconv`, `psym`, `tplate`, `res`, `pv`, `retf`, `sepf`, `addmets` or `visc` gives `error:<step>` (blocking) and
  the remaining steps still run, as the app's separate buttons do, so a partial result has the app's digest. Spec 3.2
  "a step that errors stops the run" is narrowed to the first five.
* **Range checks**: the engine applies the static ranges of the app's range badges to the inputs a step uses, and
  the data-dependent bounds of 0.3; out of range → `error:<step>` naming the setting (the app refuses the button).
  The table is internal and checked against the badges' registrations by the app harness.
* **Missing keys** are filled from DS (a fresh session). The equivalence harness starts a fresh session per
  reference file and applies the method **before** loading the file.
* **Order**: a method applied after a file overrides the detected mode and the CSV time-unit hint (the method's
  values win). Spec 3.4 replay is therefore changed to: settings and per-run values first, then the raw file, then
  the method peaks and *Run all steps*.
* **Saved inputs vs applied results**: the engine processes the saved settings; a session edited after Apply
  replays to other results (amber chip, spec 3.4), which is correct. Optional WP5 help: the Save dialog warns when
  tab 2/3 inputs differ from `applied`/`params`.
* **Plots**: the engine passes `plotset` as the app does in 1.4.0 (correctness first); a faster `plotset = "none"`
  may be used for a step only after the equivalence test shows the same digest with it.
* **Deconvolution and viscosity** are run when listed but cannot be checked by the digest (not in the bundle): their
  `lcqc_step_args()` fixtures are the check.
* **Flags from structure, not text**: `target_short` = rows of `Peak_Extents` < `npeaks` in Target mode; the engine
  never parses `information`.
* **Settings upgrade**: `lcqc_settings_upgrade(settings, legacy = TRUE)` applies `legacy_method_fix()` only for
  method files and database versions (`legacy = FALSE` for an analysis's settings), then `plate_keys_fix()`, then
  the DS fill, `coerce_num()` of the fields of 0.2 and the `rej_box_value()` rule.
