# U-SAVE - Save dialog with specifications (6.5) and the PE4 line (WP5 wave 2): notes as built

Files changed: inst/shiny-app/server_modules/db_save_server.R, inst/shiny-app/ui_modules/db_save_modal_ui.R,
inst/shiny-app/help_mds/db_record_help_{en,ru,tr}.md, tests/testthat/test-shiny-db-record.R (retest scenario sets its
reason). New: inst/shiny-app/utils/db_flag_detail.R, inst/shiny-app/www/i18n/zz_p3_save.json,
tests/testthat/test-shiny-db-save-p3.R, this file.

## Contracts as built

* **`db_flag_detail_text(flag, detail, lang = "en")`** (utils/db_flag_detail.R; for U-CERT, U-BATCH, U-PAGESB).
  `flag`: `peak_edit`, `peaks_excluded` or `peaks_excluded_unclaimed` (`"<flag>:<suffix>"` accepted); any other flag
  gives `character(0)`. `detail`: the evaluation's whole `flag_detail` as JSON text (`lcqc_db_evaluations()`,
  `lcqc_db_record()`, `lcqc_db_certificate_requests()`) or parsed list (`lcqc_db_record_check()`), or the flag's own
  detail; NULL / NA / "" give `character(0)`. Returns plain-text lines in `lang`:
  * peak_edit: "Peaks edited by hand: N (limits moved a, merged b, deleted c, joined, separated, split, added)" (only
    non-zero counts); "Verdict without the manual edits: <auto_verdict label>" and "Not met without the edits:
    <metric> <value> (<limits>)[: <problem>]", or "... not available (<reason>)" for `automatic_reason`
    deconvolution / processing / other_version / not_recorded / other; "Verdict with the manual edits: ..."; the
    fail-to-pass line ("The manual edits [or the excluded peaks] turned a fail into a pass."); one line per changed
    peak ("Peak 11: merged into peak 10 (9.6 % of the peak area, height ratio 0.34, valley ratio 0.51, possible
    split peak)"; S/N of added peaks); the edit-log lines as recorded (English, `lcqc_peak_edit_text()`, prefixed
    with a bullet); "Edited by: ..."; "Reason: ...".
  * peaks_excluded: "Peaks excluded by hand: N", "Limit for unassigned peaks: x %" (when set), one line per peak
    (tR, share, in a method window / in no method window, above the limit). peaks_excluded_unclaimed: only the
    blocking peaks, headed by "Excluded peaks in no method window above the limit for unassigned peaks (x %): n".
  Codes through `db_lbl()` (auto_verdict, metric, spec_problem); words through **`db_save_tr(lang)`**, a server-side
  translator of the English keys of www/i18n/*.json (first file in alphabetical order wins, as the merge; found in
  `./www/i18n`, else `system.file("shiny-app/www/i18n", package = "lcqc")`, or option `lcqc.i18n_dir`), so the lines
  are in the language even outside the browser's translation; numbers by `db_fmt_num()` (decimal comma in RU/TR).
  Helper `.db_fd_counts_text(n, counts, tr)` builds the first line (the Save dialog uses it for its edited-peaks line).
* **Save dialog outputs** (module `db_save`): `results` (the 1.3.0 results without an evaluation, else
  `db_save_spec_ui()`: rows `tr[data-uid][data-pass]`, `.lcqc-db-save-auto[data-verdict]`, flags `li[data-flag]` with
  the detail), `spec_edit`, `bp`, `acks`, `verdict_note`, `retest`, `edits` (`[data-edited][data-excluded]`, every save,
  also without specifications and in outbox-only mode: from the record check, else from the summary), `request`
  (`.lcqc-db-save-request[data-ok]`, greyed with an `<ul>` of reasons). UI helpers `db_save_results_ui(tr, x)`,
  `db_save_spec_ui(ns, tr, ev, lang, edit_button)`, `db_save_spec_edit_ui(ns, tr, base, vals, lang, error, gen)`.
* **Inputs** (all `db_save-...`): `verdict`, `verdict_reason`, `retest_reason`, `bp`, `request`, `cert_langs`,
  `spec_change` / `spec_cancel` (buttons), `spec_save` (one_off / version), `spec_reason`; the specification table
  `spec_<lo|hi|dec|use>_<gen>_<row>` and the acknowledgement boxes `ack<gen>_<i>` (`gen` = the dialog's number,
  `data-gen` on the table): inputs of an earlier dialog keep their last value on the server, so the Phase 3 inputs
  count only once changed in this dialog (`in3()`/`inp3()`, touched observers) and the dynamic ones get new ids.
* **`session$userData$lcqc_db_last_saved`** now also carries `result` (the `lcqc_db_record()` list) and `request`
  (`lcqc_db_certificate_request()`'s list, or `list(refused = text)`, or NULL).
* Record call: `run_values` (`list(bp =)` typed, method unit), `acks`, `verdict_reason` (FAIL against PASS),
  `retest_reason` (no default "other" any more), `specs` (uid, lower, upper, decimals, severity; rows switched off
  left out), `spec_reason`, `spec_save`. After the record: `lcqc_db_certificate_request(db, column =, langs =)`
  (acks are not repeated: they are stored with the evaluation).

## Behaviour and decisions

* Verdict preselected from `auto_verdict` (pass / fail; incomplete -> "Decide later" with the note "Incomplete: the
  verdict stays undecided ..."), and follows the automatic verdict when it changes until the user picks another one.
  "Decide later" with a pass/fail evaluation sends NA, which the record step turns into the automatic verdict.
  PASS against an automatic fail or incomplete is refused in the dialog (the record step would refuse
  `override_pass`); FAIL against PASS needs the reason.
* Back pressure: the input is shown when the applied set has a `bp` specification; it is required when the
  evaluation's bp result is `no_value` (the file has no tab-9 value usable in the method's unit) and nothing is typed
  (the evaluation itself is the test of "tab 9 has no value", so a psi method with a bar value in tab 9 also asks).
* Change specification: the editable table is the version's own set; every change re-runs `lcqc_db_record_check(specs
  =)` (the A1 cache makes the automatic-verdict run once per file and version); a set the rules refuse keeps the
  previous table with the reason (`spec_err`) and blocks Save; the database's `spec_unchanged` refusal is shown in
  the status line. No separate spec-table module (critique 9 not built by B1): U-METHOD has its own editable table.
* Acknowledgements: `db_acks_ui()` for the blocking flags; peak_edit pre-filled with the Apply reasons (critique 11);
  an untouched pre-filled box counts as given. Four-eyes (`lcqc_db_cert_settings()$four_eyes` and `fail_to_pass`
  and this login among `by`, `lcqc:::.lcqc_login_same`): the box is disabled, the `db_rule` label `four_eyes_edit`
  shown, and peak_edit is not sent.
* Request a certificate after saving (5.5 approximated before the analysis exists): automatic pass; no FAIL chosen;
  purpose column test; a column; no column problems; lot not blocked; every blocking flag acknowledged;
  `method_match` not FALSE and the test mix not expired (both would need a deviation reference, which only the
  column card's request dialog takes: the reason says so); `lcqc_db_template_for(column, version)` resolves.
  Languages: the template layout's `languages$allowed`, default `languages$default`. The request itself is checked
  again by the package; a refusal after saving is a warning alert ("The analysis is saved, but the certificate was
  not requested: ...").
* 5.9 warning (critique 14): when the retested or re-processed analysis is the basis of an issued certificate
  (`lcqc_db_column()$analyses$cert_numbers`, A2's G14), an amber warning before saving. No reason is asked:
  `lcqc_db_record()` has no field for it (the package side would need one).
* Retest reason: select of `lcqc_labels(lang, "retest_reason")` shown for a `retest:` relation; required.
* Schema 1 (critique 25): a 1.3.0 database in the upgrade state shows the 1.3.0 dialog (outbox only) with the
  edited-peaks line and nothing of Phase 3 (tested).

## Tests

tests/testthat/test-shiny-db-save-p3.R: 7 tests, 128 expectations (flag detail EN/RU/TR, one column one file with
request and number, incomplete + required bp + override reason, change specification refused / one-off / no change /
new version + PASS-against-FAIL refusal, edited peaks line + automatic verdict + Apply reason ack + four-eyes greyed,
retest reason + 5.9 basis warning, no specifications + schema 1). test-shiny-db-record.R: 499 expectations green,
2 skipped on CRAN (the callr tests: the hanging archive copy and the whole app in a child process; not run here to keep
to the R-process limit; the gate runs them).

## Not done / for other owners

* Outbox: an entry's form keeps the new fields (acks, specs, retest reason...), but reopening it does not restore
  the "Change specification" table (the user does it again); the verdict and retest reason are restored.
* The gate (U-SCEN): if a wave-2 unit adds one of the English keys of zz_p3_save.json ("Analyte", "Lower limit",
  "Upper limit", "Decimals", "Use", ...) to its own file, keep one (several units' tests require their keys to be in
  no other file). No overlap at the time of writing.
* Package (no owner in this wave): a `reason` for saving a retest / re-processing of a certificate basis (5.9 "needs a
  reason") would need an argument of `lcqc_db_record()`.
* The dialog's `tr()` texts built with `sprintf()` follow the existing convention of the save module; the flag-detail
  lines and the edited-peaks line are translated on the server by `db_save_tr()` from the session's language.
