# WP5 wave 2, unit U-METHOD: method editor and Products page (notes as built)

## Files

New: `inst/shiny-app/server_modules/db_method_editor_server.R`, `inst/shiny-app/ui_modules/db_method_editor_ui.R`,
`inst/shiny-app/www/i18n/zz_p3_method.json`, `tests/testthat/test-shiny-db-method.R`, this file.
Modified: `inst/shiny-app/server_modules/db_products_server.R`, `inst/shiny-app/ui_modules/db_products_ui.R`,
`inst/shiny-app/help_mds/db_method_help_{en,ru,tr}.md` (real text replaces B1's stubs),
`tests/testthat/test-shiny-db-registry.R` (new test of the Phase 3 product fields; the i18n literal scan also reads
`db_method_editor_server.R`).

## Contracts as built

* **Module.** `db_method_editor_ui(id, i18n)` / `db_method_editor_server(id, i18n, version = reactive(<version id or
  NULL>), active, main_input, main_session, sync, current_fun = NULL)`; not a page (not in `LCQC_DB_PAGES`). The
  products page hosts it as `ns("meth")` below the version detail (inputs `db-products-meth-*`). Returns
  `list(dirty = reactive())`; `session$userData$lcqc_meth` = list of reactives `peaks`, `specs`, `cert`, `problems`,
  `live`, `dirty`, `current` (tests read them).
* **Loaded analysis** (`current_fun`, default `db_meth_current(root, main_input)`): `list(snapshot, bundle, summary,
  tab9, column_id[, file])` from `ud$lcqc_db_snapshot_fun()`, `lcqc_results_bundle()`, `lcqc_analysis_summary()`, tab
  9's inputs (`rep-peak_indices`, `rep-pnms`, `rep-pconcs`, `rep-metric_*`, `rep-spec_*`) and `link$column_id`.
  `db_products_server(..., current_fun = NULL)` passes it through (tests).
* **Model.** Peaks: key, uid, lineage_uid, seq, name, name_ru, name_tr, role, id_by, target, lo, hi, anchor (a peak
  name), pick, required, on_certificate, conc_text. Specifications: key, uid, seq, metric, peak, peak2 (names), limits
  (text), decimals, limit_rule, rule_b, label, label_ru, label_tr, unit, severity, on_certificate. Certificate list:
  asym_metric, plate_metric, plates_per, res_metric, cert_template (template id), replicates, replicate_stat, wl, mix,
  bp_unit, bp_corrected, unassigned_max_pct, reference_analysis (analysis id). Cell inputs `pk_<field>_<key>` /
  `sp_<field>_<key>` (keys never reused), remove buttons send `pk_del` / `sp_del` = key; certificate inputs `cf_*`
  (`DB_METH_CERT_INPUTS`).
* **Checks.** `lcqc_method_check()` (A2) on every edit, plus `limit_text` rows for limits `lcqc_spec_parse()` refuses
  (label: the condition's `reason`). Listed in three groups: before saving (errors that are not approval codes),
  before approval (`DB_METH_APPROVAL_CODES` errors: wl_missing, replicates, reference_missing, steps, anchor_not_rt),
  confirmation (warnings). Cells are marked by a `<style>` output (`marks`) with the input ids. Save refuses only the
  first group (the package refuses the same).
* **Save** = `lcqc_db_method_definition_save(db, vid, peaks, specs, cert, row_version)` with the row_version the editor
  was loaded from; a conflict shows the standard conflict alert; *Undo changes* reloads. A reload from the database
  (rev bump) replaces the model only when there are no unsaved edits (else a note "changed on another computer").
* **Approve** (products page): unsaved editor changes block it; `lcqc_db_method_version_status(..., confirm =)`; a
  refusal whose problems are all confirmable (or `draft_older`) opens dialog `version_confirm` (checkbox group
  `v_confirm`, button `v_confirm_ok`); the codes confirmed so far are kept in `ud$lcqc_db_meth_confirmed`.
* **New version** keeps the package's `copy_from = NULL` (newest earlier version); the dialog says which version is
  copied.
* **Try on files...** = `ud$lcqc_db_actions$batch_wizard(version = <vid>, dry_run = TRUE)` (refused while unsaved).
* **Preview certificate**: with a loaded analysis and a linked column, `lcqc_cert_payload_file(db, file, column,
  method_version = <vid>)` (the saved definition; the column's template) then `lcqc_db_certificate_preview(db,
  payload =)`; otherwise `lcqc_cert_sample_payload()` drawn with the version's chosen template (approved version of
  it) or the default. The PDF path is `ud$lcqc_meth_preview`, offered by `downloadHandler` `preview_pdf` in dialog
  `method_preview`.
* **Products page**: line form `ln_template` (approved column templates, "" = default) saved with
  `lcqc_db_template_assign(db, line, template, kind = "column")` after the line save; line table column "Certificate
  template"; product form `pf_usp`, `pf_solvent` (`usp_class`, `storage_solvent`), shown in the product detail; sub-tab
  "Certificate templates" (`value = "templates"`) hosts `db_templates_ui(ns("templates"), i18n)` /
  `db_templates_server("templates", i18n, sync, config, main_input, main_session, active)` when U-TPL's functions
  exist (guarded). All Phase 3 fields only on schema 2.

## Decisions and deviations

* Limits are one text cell read by `lcqc_spec_parse()` (">= 12000", "0.90-1.30", "< 2", "<= 180 bar") instead of
  separate lower/upper and >=/> columns of 6.3; a unit typed after the number fills an empty unit. Existing limits are
  shown with `lcqc_spec_format()` in the session language.
* Take peaks (2.5 step 3, critique 18): tab 9's selection (empty or "all": every peak), names (missing: "Peak <n>"),
  concentrations; window target +/- 3 % (`signif(, 6)`), pick flag, required, on certificate; the void marker is the
  first peak with k < 0.3 (results `k`, else from `t0`); a row whose name matches an existing peak keeps its uid and
  lineage. The rows replace the peak table.
* Take specs (2.5 step 4, critique 18): tab 9's metrics that are ticked and have a text, split per peak with
  `.rpt_split_spec()` (as tab 9 reads them); USP/TAN/AH/S5/EMG -> N_*, NM -> Nm_USP, RRT -> r, K -> k, As, Tf, SN; RS
  -> the version's resolution metric (default Rs_USP) between a peak and the one before it (as tab 9 computes it).
  The void marker gets no peak specification from tab 9. Missing types are added with empty limits (k on the first
  analyte; Rs, alpha, pv on the first two analytes; n_peaks; rt on the first peak; bp) and must be filled or removed
  before saving. Rows already in the table (same metric and peaks) are not added again.
* The live column uses the analysis loaded in the workbench whether or not the version is armed (6.3 says "loaded,
  armed"): the editor identifies its own unsaved table on it.
* The reference analysis picker lists the 300 newest current analyses (plus the stored one).
* Steps (`method_version.steps`) are not editable here (not in the 6.3 list); the package derives them.
* The Products-page additions stayed in this unit (the critique proposed moving them to U-PAGESA in wave 3).
* Pass/fail words come from `lcqc_labels(lang, "verdict")`; problem labels from `method_check` and `spec_problem`.
* Cell edits: a run of the cell observers caused by a new drawing of a grid only notes the inputs' values
  ("rebind"); later runs take every input whose value changed. Otherwise inputs of rows drawn before (or a value the
  browser has not redrawn yet) would overwrite the model after Take peaks, Undo or a reload.
* `test-shiny-db-method.R` builds its app environment with `meth_env()`: `db_app_test_env()` that skips an app file
  that does not parse (another unit's work in progress during the parallel wave) but stops on this unit's files. The
  gate may switch it back to `db_app_test_env()`.

## i18n

`zz_p3_method.json` (72 keys, EN/RU/TR, none found in another file when written). Reused from other wave-2 files:
"Preview certificate" (zz_p3_arm.json), "Limits" (zz_p3_cert.json), "Role" (zz_p3_batch.json), "Decimals", "Use"
(zz_p3_save.json): if those units drop them, they must move to zz_p3_method.json (U-SCEN/U-I18N).

## Tests

* `test-shiny-db-method.R`: 5 tests, 121 expectations, all pass (6.1 row "Set up a product's test method": take
  peaks, edits and live checks, take specs, live values, rsd limits and note, certificate choices, save, conflict,
  undo, Try on files, preview; preview of a linked column's loaded file; approve with confirmations, approved
  read-only, new version copies; schema-1 smoke test on fixtures/db/db-1.3.0.sqlite; i18n and help).
* `test-shiny-db-registry.R`: 24 tests, 281 passed, 1 failed, 1 skipped. The failure is the i18n literal scan: 50
  texts of U-TPL's Settings card (db_settings_server.R: certificate settings, signatories, number list, batch
  preferences) are not yet keys of any JSON file; none is from this unit.
* Run read-only: `test-shiny-db-shell.R` (18 tests, all pass, 2 skipped), `test-shiny-p3-foundation.R` (9 tests, 1
  failure: B1's check that Batches/Approvals show the placeholder, obsolete now that U-BATCH/U-CERT built those pages).

## Changes needed in files this unit does not own

* U-TPL / gate: add the 50 Settings-card texts to a JSON file (test-shiny-db-registry.R i18n scan).
* B1's `test-shiny-p3-foundation.R:20`: the placeholder check of Batches/Approvals must go (pages exist now).
* U-DOCS: spec 6.3 "≥/>, ≤/<" columns -> one limits text (above); 2.5 step 4 void marker rule; 6.3 live column
  without arming.
