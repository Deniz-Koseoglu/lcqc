# U-PAGESB (WP5 wave 3): Analyses and Trace additions (notes as built)

Spec refs: phase3 2.3, 2.4, 5.6, 5.9, 6.1 (rows "5 replicate injections" Analyses path, "Back pressure forgotten /
ambiguous peak", trace part of "A customer sends a certificate"), 6.2 Analyses / Trace, 6.9, 6.10; plan section 4
U-PAGESB; critiques 11 (ack default text), 12 (Change specification), 13 (group verdict / Invalidate group), 14
(certificate-basis warning), 15 and 2.8 (search kind "group"), G15 (trace search kinds), 25 (schema-1 smoke test).
Built 2026-12-25.

## Files

* Changed: `inst/shiny-app/server_modules/db_analyses_server.R`, `inst/shiny-app/ui_modules/db_analyses_ui.R`,
  `inst/shiny-app/server_modules/db_trace_server.R`, `inst/shiny-app/ui_modules/db_trace_ui.R`,
  `inst/shiny-app/help_mds/db_history_help_{en,ru,tr}.md`.
* New: `inst/shiny-app/www/i18n/zz_p3_pages_analyses.json`, `tests/testthat/test-shiny-db-pages-analyses.R`, this file.
* `tests/testthat/test-shiny-db-record.R` (owned) needed no change: green as it is.

## Contracts as built

* **Analyses page** (all Phase 3 code in `db_analyses_p3()` at the end of db_analyses_server.R, called from the page
  server; helpers listed in the comment block above it):
  * Toolbar `output$p3_buttons` (second row): Replicate statistics (`p3_stats`), Evaluate against method version...
    (`p3_evaluate`), Amend run value (`p3_amend`), Resolve identification (`p3_resolve`), Acknowledge flags (`p3_ack`),
    Change specification... (`p3_spec`), Invalidate group (`p3_group_inv`), Request certificate (`p3_request`), Open in
    workbench (`p3_workbench`). Write buttons through `db_write_button()` (greyed with the reason when read-only). On a
    schema-1 database the row shows `db_p3_upgrade_note()` instead, and the actions alert the upgrade text.
  * Filter `db-analyses-one_off` ("One-off specification only") -> `lcqc_db_analyses(spec_source = "one_off")` (schema
    2 only); carried through Open's history filters (`one_off`).
  * Table: the A-number cell carries `data-mark` spans (`edited` when `n_peaks_edited` or `n_peaks_excluded` > 0,
    `one_off`, `group` = G-number, `batch` = B-number); the verdict cell the verdict-source icon
    (`db_verdict_source_icon()`) wrapped in `a.lcqc-db-ev-link` that sets `db-analyses-ev_info` = analysis_id.
  * Evaluation popover (input `ev_info`): a modal (`ud$lcqc_db_modal` = "db_eval_info"; data in
    `ud$lcqc_db_eval_info` = `db_eval_info(db, id)`: `lcqc_db_evaluations()` + `lcqc_db_spec_results()`): automatic
    verdict, verdict and its source, method version, One-off mark; specification results of the current evaluation
    (metric label, peak, limits, value, conforms); flags with acknowledgement and `db_flag_detail_text()` lines; every
    evaluation (no., cause label, version, automatic verdict, when, by, reason).
  * Replicate statistics (modal "db_group"; state `ud$lcqc_db_group_state` with `ids`, `pv`, `saved`):
    `lcqc_db_group_preview()` -> problems (texts of `DB_GROUP_PROBLEMS`, by code), stats table (peak, quantity, n,
    mean, SD, %RSD), specs with the automatic verdict, flags, and the missing analyses each with a radio
    `grp_m_<analysis_id>` (add / invalidate; none preselected) and a reason `grp_r_<analysis_id>`. Check again re-runs
    the preview with the added ones. Save as replicate group -> `lcqc_db_group_save(analyses = selection + added,
    invalidate = list(A-number = reason), reason = grp_reason)`; an undecided missing analysis is left to the
    package's `group_incomplete` refusal (alerted); an invalidation without reason is asked for by the app. After the
    save: the G-number and Request certificate -> `cert_request(column_id, basis = "G-...")`.
  * Evaluate (modal "db_evaluate"): approved and retired versions (`lcqc_db_evaluate(id, version, reason)`); reason
    marked required when the analysis has a verdict. Amend (modal "db_amend"): back pressure prefilled from the
    current evaluation's run values (`lcqc_db_amend_run_values(id, list(bp = v), reason)`). Resolve (modal
    "db_resolve"): `db_ident_choices(db, id)` reads `analysis_ident` / `method_peak` / `analysis_peak` of the current
    evaluation (flags ambiguous, contested; candidates = detected peaks inside the window, rrt windows on the anchor's
    rt; all peaks when none) -> `lcqc_db_resolve_ident(id, list(<method peak uid> = peak_no), reason)`. Acknowledge
    (modal "db_acknowledge"): the current evaluation of the row's valid group, else the analysis; blocking flags not
    acknowledged yet; `db_acks_ui(id = "ak", default = list(peak_edit = flag_detail$peak_edit$reasons))` (critique
    11); `lcqc_db_acknowledge(eval_id, flags, reasons)`. State for tests: `ud$lcqc_db_p3_state` (row, target, ident,
    ack, spec, spec_pv).
  * Change specification... (modal "db_spec"; critique 12): the target is the row's valid group (G-number) else the
    analysis; rows of `lcqc_db_spec_set()` with Use (`sp_use_<i>`), lower (`sp_lo_<i>`), upper (`sp_hi_<i>`); Check
    again -> `lcqc_db_spec_preview()` (automatic verdict shown, `data-auto`); "Use for this column only" ->
    `lcqc_db_spec_one_off(target, specs, reason)`. Not built: "Save as new specification" (the method editor's job;
    `lcqc_db_spec_save_version()` stays without an Analyses-page button).
  * Invalidate group (modal "db_group_invalidate") -> `lcqc_db_group_invalidate(G, reason)`. Set verdict on a member of a
    valid group -> `lcqc_db_group_set_verdict(G, verdict, reason)` with a note in the dialog (critique 13).
  * Certificate-basis warning (5.9, critique 14): `db_basis_certs()` reads `lcqc_db_column(db, column_id)$analyses$
    cert_numbers` (A2, G14) for the analysis; `db_basis_warning()` (red, `data-basis`) in Set verdict, Invalidate,
    Link, Correct relation, Evaluate, Amend, Resolve, Change specification and Invalidate group.
  * Request certificate (toolbar): `cert_request(column_id, basis = G-number of a valid group, else A-number)`.
  * Format 2 (`format_version == 2`): Open -> `open_stored(analysis_id = id)` without the replace confirmation; Open
    in workbench -> `open_in_workbench(analysis_id = id)`; on a format-1 row it alerts that it replays batch analyses.
  * Search hit kind `group` / `group_number` (`db_navigate("analyses", kind = "group", id = group_id)`): the members
    (`analysis.group_id`, by injection order) are selected; current-only is unticked and the dates widened as for kind
    analysis.
* **Trace page**:
  * Button `db-trace-verify` ("Verify a certificate PDF") -> `ud$lcqc_db_actions$cert_verify_file()` (U-CERT).
  * Search kinds (G15): `DB_TRACE_KINDS` += certificate, certificate_number, verify_code (-> `db_trace_root_p3()`:
    the document's column, backward; a lot certificate's lot, forward) and batch, batch_number (the batch's lot,
    forward; without a lot: its columns, one -> backward, several -> the candidate list). `lcqc_db_trace()` has no
    batch root, so a batch without a lot is traced column by column.
  * Header: second line "%d batches, %d certificates, %d certificate requests, %d evaluations." on schema 2.
  * Sections: Batches (number, status, start, lot, counts, not saved), Certificates (`db_trace_cert_rows()`: number +
    revision struck through (`<s class="lcqc-db-cert-gone">`) when superseded or void, status label, serial,
    languages, issued, requested by, approved by/at, verification code, supersedes, void reason), Certificate requests
    (status labelled), Evaluations (`db_trace_eval_rows()`: test, serial, no., cause label + "(current)", method vN +
    One-off spec, automatic verdict, flag labels, when, by, reason). Codes labelled through `db_lbl()` in the app's
    language.
* **i18n**: `www/i18n/zz_p3_pages_analyses.json` (49 keys, EN/RU/TR, none repeated in another file; reused "Request
  certificate", "Change specification...", "Open in workbench", "Check again", "Use for this column only", "Use",
  "Lower limit", "Upper limit", "Specifications", "Specification results", "Automatic verdict", "Flags", "Limits",
  "Conforms", "Acknowledged:", "Batches", "Certificates", "Certificate requests", "Verify a certificate PDF" from the
  other zz_p3 files). The trace input label is a new key (the old one stays in zz_db*.json, now unused by this page).
* **Help**: db_history_help_{en,ru,tr}.md: a section "Evaluations, replicate groups and certificates (LCQC 1.4.0
  database)", the basis warning and group verdict in Changes, and the Trace additions.

## Tests

`tests/testthat/test-shiny-db-pages-analyses.R` (6 tests, 141 expectations: replicate statistics with specs,
completeness refusal, invalidate with reason, group saved, request with the group basis, table icons/marks, group
verdict, invalidate group, search kind group; evaluate; amend back pressure incomplete -> pass; popover; acknowledge;
resolve the split naphthalene; one-off specification and the filter; format-2 Open -> open_stored without
confirmation and Open in workbench; schema-1 smoke test; Trace verify button, certificate number and verification
code searches, struck-through void certificate, requests, evaluations; i18n keys). Results: 141 passed, 0 failed,
0 errored, 0 skipped. `test-shiny-db-record.R`: 512 passed, 0 failed, 0 errored, 0 skipped (with NOT_CRAN=true;
without it 496 passed and 2 skipped "On CRAN"). `test-shiny-syntax.R`: 99 passed.

## Deviations

* The verdict-source "popover" is a modal opened by a click on the icon (the icon's title gives the source on hover):
  DT cells re-render, and a modal carries the tables and the flag detail more readably than a Bootstrap popover.
* The group refusal codes of `lcqc_db_group_preview()$problems` are worded in the app (`DB_GROUP_PROBLEMS`, keys in
  zz_p3_pages_analyses.json): no `lcqc_labels()` group has them.
* Resolve identification reads the identification of the current evaluation with SQL in the app (`db_ident_choices()`,
  read-only through `lcqc_db_read()`): no exported function returns `analysis_ident` with the windows.
* Schema-1 smoke test uses an open database object marked `schema = 1` (as U-CERT did), not the 1.3.0 fixture file.
* A batch hit without a lot (or of several lots) is traced column by column (candidate list), not as one trace.

## Changes needed in files U-PAGESB does not own

1. Optional (A2/A1, package): an exported `lcqc_db_ident(db, id)` (identification of the current evaluation with the
   windows and candidates) would replace the app SQL of `db_ident_choices()`; a `lcqc_labels()` group for the group
   refusal codes (group_n, invalidated, not_current, same_injection, group_column, not_evaluated, group_version,
   grouped, group_spec, group_incomplete) would replace `DB_GROUP_PROBLEMS`; a `batch =` root of `lcqc_db_trace()`
   would make a batch one trace.
2. U-F2 (wave 3, same wave): the Analyses page calls `open_stored(analysis_id = <id>)` and
   `open_in_workbench(analysis_id = <id>)` (no `file`, no `batch`); keep those argument names.
3. U-SCEN: the old trace label key "Lot, serial, order or return reference, hardware lot or test-mix lot" is no longer
   used by any screen (remove it when the JSON files are reconciled, if nothing else uses it).
