# U-ARM notes (wave 2): arming after Apply, method chip, tab 9 preview, deconvolution signal

Spec refs: phase3 6.2 (main window chip, tab 9), 6.5 (Apply bullets), 7.2 (db_method.R, db_link.R, tab9); peak editor
5.6 (chip "Edited by hand"), 5.10 (method windows seam). Built 2026-12-25.

## Files

* Changed: `inst/shiny-app/utils/db_method.R` (arming, tab-9 helpers), `inst/shiny-app/utils/db_link.R` (C6 fields, chip,
  method match, arm_version action), `inst/shiny-app/server_modules/tab9_report_server.R` (specification note, Preview
  certificate), `inst/shiny-app/ui_modules/tab9_report_ui.R` (two `uiOutput`s), `inst/shiny-app/help_mds/tab9_help_{en,ru,tr}.md`
  (one section), `inst/shiny-app/server_modules/tab6_deconvolution_server.R` (job state), `inst/shiny-app/utils/db_engine_run.R`
  (stops on a failed deconvolution job).
* New: `inst/shiny-app/www/i18n/zz_p3_arm.json` (17 keys), `tests/testthat/test-shiny-db-arm.R`, this file.
* Not changed: `test-report.R`, `test-peak-editor-displays.R` (green as they are; the report is unchanged).

## Contracts as built

* **C6** (`session$userData$lcqc_db_link`, initialised in `db_link_init()`):
  * `armed` = NULL or `list(version_id, uid, version_no, method_name, label, peaks, specs, cert, steps, unassigned_max_pct,
    named, n_named, settings, conditions, db_uid)` (`peaks`/`specs`/`cert`/`steps` as `lcqc_db_method_definition()`).
    Set by Apply (`db_apply_method_version()` -> `db_arm_version(force = TRUE)`) and by the action
    `lcqc_db_actions$arm_version(version_id, fill = TRUE)` (arms without loading settings: for Open in workbench).
    Stays armed across new files (the settings stay loaded); cleared when another database opens (`db_uid`) or by
    `db_arm_clear(session)`. Schema 1 / no database: not armed (returns FALSE).
  * `ident` = NULL or `list(ident, n_named, n_total, missing, ambiguous, n_unassigned)`; reset by a new file.
  * `fill_pending` TRUE from a fill until every written value came back as an input, or after
    `getOption("lcqc.arm_fill_timeout", 5)` seconds (an input not drawn yet never answers). `db_run_fill_pending()` of
    U-RUN reads it. Also `arm_pending = list(values, at)`.
  * `arm_filled` (input id -> list(value)), `arm_notice` = NULL or `list(kept = ids, values = the method's values)`.
  * `replay` = NULL or `list(a_number, same, saved_with)`: rendered on the chip (blue "Opened from the database: A-..."
    when `same` is not FALSE; amber "This LCQC computes different results from the saved ones (saved with LCQC x)").
    `db_link_new_file()` clears it for a file that is not an Open (no `origin_pending`); U-F2 sets it after the Open.
  * `method` gains `named`, `n_named`, `settings` (read with the definition in `db_link_set()`).
* **Fill** (`db_arm_fill(session, force = FALSE)`, observer `db_arm_server()` on `sync$integration$completed`, priority 50 so
  that it runs before Run all steps checks the finished step). Fields: `DB_ARM_FIELDS` (input id -> settings path of
  `LCQC_PEAK_NUMBER_FIELDS`, label, section): the four dead-time peak fields = the void marker's position, `retf_ref` =
  the reference peak ("none" when it was not found; through `ud$perf_set_retf_ref`), `retf_peaks_manual` = every kept peak,
  the Rs/p-v/alpha pairs = consecutive kept peaks plus every pair a specification names (`lcqc:::.lcqc_engine_pairs`,
  the engine's own function), tab 9 `peak_indices`/`pnms`/`pconcs` = the named peaks found in peak order, names in the
  session language (`name_ru`/`name_tr` when set), concentrations = first number of `conc_text` (written only when one
  exists). Identification on the bundle's peak table (`lcqc_results_bundle_legacy`, excluded peaks left out). A missing
  void marker leaves the dead-time fields alone (the engine refuses the step). Mode fields are never written.
* **Tracking**: a field is written when blank, unchanged since the arming wrote it, or holding a value the app writes by
  itself (`db_arm_auto`: fresh-session default, tab 8's refill after a detection, "all", the armed version's own
  setting). Otherwise it is kept and listed on the chip ("Peak fields changed by hand were kept ...", buttons
  "Use method values" (`db_chip_act` action `arm_use`) and "Keep" (`arm_keep`)). Apply (force) writes every field (Apply
  loads the version's settings over them anyway).
* **Renumber wins**: when `ud$lcqc_pe_renumber` is set (the detection came from an editor Apply), a fill writes nothing and
  tracks the fields' current values as its own.
* **Peak editor**: `ud$lcqc_pe_method_windows(det)` = `data.frame(name, lo, hi, peak)` of the armed peaks on `det` (rrt
  windows multiplied by the anchor's rt on that result).
* **Chip**: `Method: <label> · <k> named peaks [Apply]` while the method match is FALSE or a version with named peaks is
  not armed yet; when armed, a green `Method: <label> · <k> named peaks` (class `lcqc-db-chip-armed`); identification line
  (class `lcqc-db-chip-ident`, `data-state` ok/flag) `4/4 peaks named` or `3/4 · naphthalene missing · 1 unassigned peak`
  (also "X ambiguous"); `Edited by hand (N)` (N = `lcqc_peak_edit_summary(sync$peak_detection$outputs)$n_peaks`); replay.
  Without `armed` and without named peaks the chip is as in WP4.
* **Method match**: `db_link_method_match(live, mv)` = `lcqc_method_match(live settings, version settings, named = TRUE)`
  for a version with named peaks, else the settings hashes as before. `db_link_live()` also returns `settings`.
* **Tab 9**: `output$arm_spec_note` lists the armed version's specification texts (`db_arm_spec_texts()`, metrics with a
  report column: N_USP/TAN/AH/S5/EMG, As, Tf, SN, Nm_USP, r, k, Rs_USP) as "Specifications from method <label>:";
  `output$arm_preview_ui` shows **Preview certificate** when `db_arm_preview_ok()` (linked column, version = armed else
  the product's, with peaks, specs and a template via `.lcqc_cert_template_for_con`). The click runs
  `db_arm_cert_preview()` (snapshot -> temp .lcqc -> `lcqc_cert_payload_file(run_values = list(bp = tab 9 back pressure),
  method_version =)` -> `lcqc_db_certificate_preview(payload =, as = "pdf")`), then a modal with **Download**
  (`output$arm_cert_preview_dl`). Test hook: `ud$lcqc_arm_preview_file`. The PDF report is unchanged.
* **Tab 6 / Run all steps** (extra scope): `ud$lcqc_decon_state` reactiveVal `list(state = idle/running/done/failed/cancelled,
  seq)`; `run_deconvolution()` sets running, or failed when no job started and no result (refused inputs, no data, error);
  the job's end sets done/failed; Cancel sets cancelled. `db_engine_run.R`: `db_run_decon_state(session)`,
  `db_run_decon_failed(ds, seq0)`; the chain notes the counter before pressing the deconvolution and stops ("did not
  complete") on a failure at once (in `check()`) or later (the async observer). Cancel was already handled.

## Deviations from the plan

* **Tab 9 specification fields are not written** (6.5 "spec text fields filled from the armed version show from method
  v<n>"): `rpr$spec_*` are part of the settings hash (`LCQC_SETTINGS_HASH_EXCLUDE` does not list them and
  `.lcqc_settings_hash_core()` drops only `LCQC_PEAK_NUMBER_FIELDS`), so writing them would turn the method match to 0
  (F1: "method_match stays 1") and the record step would record a deviation. The texts are listed beside the fields
  instead. The write path exists and switches itself on (`db_arm_spec_fill_safe()`) once the package leaves `rpr$spec_*`
  out of the named-version comparison (see "needed elsewhere").
* Preview certificate is a button plus a modal with Download (no inline PDF viewer: the app has none).
* `retf_peaks_manual` is filled too (every kept peak; it is in `LCQC_PEAK_NUMBER_FIELDS`).
* No harness end-to-end test (Apply then Run all steps = buttons): the harness has no database; left to U-SCEN.
* Critique 25 schema-1 smoke test: in test-shiny-db-arm.R (1.3.0 fixture: no named peaks, no arming, no preview).

## Tests

* `tests/testthat/test-shiny-db-arm.R`: 7 tests, 141 expectations, 0 failed, 0 errors, 0 skipped (values = engine's pairs,
  RU names, missing void marker, auto values; Apply arms and fills after integration, fill_pending until the inputs come
  back, chip lines, method match 1 with the filled fields and 0 with a mode field, a changed field kept with a notice and
  Use method values, a tab-8 refilled field filled again, missing peak line, renumber wins, editor windows, new file;
  arm_version without settings, fill timeout, Edited by hand, replay states, other database clears; schema 1; tab 9 note and
  Preview certificate PDF (preview flag, no number, no verification code); Run all steps waits for fill_pending and stops on
  a failed / refused deconvolution job; tab 6 state; i18n literals and help).
* Run read-only (NOT_CRAN=true): test-shiny-run-all.R 154 passed / 0 / 0 / 1 skipped (LCQC_FULL_TESTS);
  test-shiny-db-shell.R 219 / 0 / 0 / 0; test-report.R 593 / 0 / 0 / 2; test-peak-editor-displays.R 1023 / 0 / 0 / 0;
  test-shiny-db-record.R 511 passed, 1 failed (not U-ARM's: "The column was not registered:" is repeated in U-BATCH's new
  zz_p3_batch.json; the record test forbids zz_db_record keys in other files).

## Needed elsewhere

* **Package (gate / A1, R/method_spec.R)**: leave `c("rpr", "spec_<metric>")` (USP, TAN, AH, S5, EMG, As, Tf, SN, NM, RRT,
  K, RS) out of `.lcqc_settings_hash_core()` (named-version comparison only; stored hashes unaffected); the tab-9 fill then
  works with no app change.
* **U-F2**: after Open in workbench set `link$replay` (after the file's `sync$infile$file_id` is published, or set
  `origin_pending` first so the new file keeps it) and call `ud$lcqc_db_actions$arm_version(version_id)` for the
  analysis's method version.
* **U-SAVE**: the armed version is `link$armed$version_id` (pass it as the method version of the record check / preview).
* **U-SCEN**: i18n "Preview certificate" may also be added by U-CERT / U-METHOD in this wave (dedupe); an end-to-end test
  with the harness (Apply -> Run all steps = buttons, fill_pending honoured).
* **U-DOCS**: spec 6.5 / 6.2 text per the deviations above; U-RUN.md's "no way to see a failed deconvolution job" is
  resolved.
