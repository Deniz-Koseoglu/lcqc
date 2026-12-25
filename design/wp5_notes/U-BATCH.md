# U-BATCH notes (WP5 wave 2): Batches page, batch wizard, review, save

Spec refs: phase3 4.1-4.5, 6.2 Batches, 6.6, 6.1 rows "Test the 20 columns of lot L and request certificates" and
"5 replicate injections" (batch path). Built 2026-12-25.

## Files

* New: `inst/shiny-app/utils/db_batch_wizard.R` (the wizard, module `db_batw_server`), `inst/shiny-app/ui_modules/db_batches_ui.R`,
  `inst/shiny-app/server_modules/db_batches_server.R`, `inst/shiny-app/www/i18n/zz_p3_batch.json`,
  `tests/testthat/test-shiny-db-batch.R`, this file.
* Changed: `inst/shiny-app/help_mds/db_batch_help_{en,ru,tr}.md` (the B1 stubs replaced by the help text).

## Contracts as built

* **C1 actions** registered in `session$userData$lcqc_db_actions`:
  * `batch_wizard(lot = NULL, product = NULL, version = NULL, dry_run = FALSE, files = NULL, workdir = NULL)`:
    opens the wizard (`ud$lcqc_db_modal == "batch_wizard"`). `version` NULL = the approved version of the default
    method of `product`, or of the product of the lot's first column (`lcqc_db_method_for()`). `files` = paths
    (skips the folder choice), `workdir` = open an existing working folder (review / resume). `dry_run = TRUE`: the
    version list offers drafts, the folder is under `tempdir()/lcqc-try`, the Save buttons are not shown and
    `do_save` refuses; a read-only database is allowed for a dry run. A database not upgraded (schema 1), no database
    or (not dry) read-only: an alert with the reason, no dialog.
  * `job_show(kind)`: kinds `batch_run`, `batch_save` show the wizard again; **any other kind goes to the
    `job_show` that was registered before** (the B1 stub, or U-CERT's if it registered first). **U-CERT must chain
    the same way** (keep the previous `job_show` and call it for kinds other than `cert_approve`), since page servers
    run in the order of `LCQC_DB_PAGES` (batches before approvals) and shared modules after them.
  * `batch_show(id)`: `db_navigate("batches", kind = "batch", id = id)`; the page shows that batch's detail.
* **Search routing** (B1): nav `kind` `batch` / `batch_number` with `id = batch_id` selects the batch on the page.
* **Jobs (C3)**: `db_bg_job("batch_run", workdir, "lcqc_batch_run", list(plan, method, workdir[, run_values]))`
  label "Try on files" / "Batch (not saved yet)"; `db_bg_job("batch_save", workdir, "lcqc_db_batch_save",
  list(db, batch = workdir, instrument, test_mix, analyst, decisions, reasons, acks, retest_reasons, request, langs))`
  label "Saving the batch". Both use package function names only (worker rules). `db_rev_bump()` after a save.
* **Working folders**: `<batch_workdir>/<YYYYmmdd-HHMMSS>-<pid>-<n>`; `batch_workdir` = per-PC preference (C9, edited
  by U-TPL/U-SETC) else `<lcqc_data_dir()>/batches` (else `tempdir()/lcqc-batches`). `db_batw_root()`,
  `db_batw_folders(root)` (workdir, name, uid, status, n_done, n_total, saving, updated; folders with state.json or
  plan.json). The review (decisions, acks, retest reasons, batch reasons, run settings, request, languages) is kept in
  `<parent>/.<folder>.review.rds` (`db_batw_review_path()`): the package refuses foreign files inside the folder
  (`workdir_foreign`), and a resumed save needs the same decisions (`already_written`). Removed once saved.
* **Preference** `batch_test_mix` (C9): the test mix last used in a batch run on this PC.
* **Review decisions** sent to `lcqc_db_batch_save()`: Exclude -> `list(seq, exclude = TRUE, reason)` per chosen row;
  Override verdict -> `list(serial, verdict = "fail", reason)` (only for a pass or incomplete column); acks named by
  serial (`flag -> reason`, `db_acks_ui()`/`db_acks_value()` with id `e_ack`); retest reasons named by serial (a
  `retest_reason` code). Batch-wide reasons `raw_duplicate`, `blocked_lot`, `test_mix_expired` are asked only after a
  `problems` refusal names them (inputs `rs_<code>`). A `problems` refusal is listed per row (labels `batch_save`).
* **Test hooks**: `ud$lcqc_batw = list(w, plan_df(lang), review_df(lang))` (the wizard's reactiveValues and the two
  tables as data frames: DT sends rows to the browser separately, so testServer cannot see them in the output).
* Wizard input ids (all under the page namespace `db-batches-wiz-`): `folder`, `browse`, `upload`, `lot`, `product`,
  `version`, `next1`, `next2`, `back`, `close`, `paste_serials`, `paste_go`, `plan_table_rows_selected`, `p_serial`,
  `p_register`, `p_exclude`, `p_include`, `p_role`, `p_bp`, `e_*` / `edit_ok` / `edit_cancel` (inline edit panel),
  `instrument`, `test_mix`, `analyst`, `run_values`, `run`, `stop`, `resume`, `review_table_rows_selected`, `r_open`,
  `r_workbench`, `r_exclude`, `r_ack`, `r_override`, `r_retest`, `r_bp`, `r_clear`, `langs`, `save`, `save_req`,
  `show_batch`, output `report_dl`. All start with `db-`, so none is saved with an analysis.

## Deviations from the plan / spec

* **Row edits are an inline panel** under the table (not a second modal: a second `showModal` would replace the
  wizard).
* **Run values** typed in step 3 are given to `lcqc_batch_run(run_values =)` (checked first with
  `lcqc:::.lcqc_batch_run_values_in()`), not re-planned, so the hand edits of step 2 are kept. A run value changed in
  the review (`r_bp`) goes through `lcqc_batch_plan_set(run_value =)` and runs the batch again on the same folder
  (only that item is processed again).
* **Instrument** preselected by `lcqc_db_find_instrument()` on the files' instrument names (one hit), else
  `lcqc_db_default_instrument()`; passed to the save (`NA` when none chosen). The plan itself is made with the
  default (`instrument = NULL`).
* **Thumbnails** are inline SVG of the down-sampled traces of the run (members of a group overlaid); not drawn over
  the product reference (no reference trace without a saved reference analysis; deferred).
* **Not built** (need another owner or deferred):
  * "processed by hand: A-..." before saving (critique 19): needs a package query of the rows' raw SHA-256 against
    analyses saved after the batch started (the logic is inside `.lcqc_batch_save_check()`, R/db_batch.R). Suggested:
    an exported `lcqc_db_batch_hand_rows(db, batch)` -> data.frame(seq, analysis_id, a_number). The save already uses
    such rows (`source = "app"`).
  * One-off specification per column in the review (decisions `specs =`): needs the spec-table editor (U-SAVE /
    U-METHOD build theirs; no shared module, critique 9). Not offered; the column card / Analyses page change it after
    saving.
  * Test mix expired "only as a deviation": the save's `test_mix_expired` reason is asked after the refusal; no
    deviation reference is asked here (the certificate request asks it, 5.5 rule 4).
* **Badge during a save** shows the run's `state.json` counts (done = total): `lcqc_job_status()` reads only
  state.json, and `lcqc_db_batch_save()` writes its progress to save.json. Suggested package change (R/batch_job.R):
  read `save.json` (`n_done`/`n_total`) for kind `batch_save`.
* **Flag details**: batch rows carry flag codes only (no `flag_detail`), so `db_flag_detail_text()` is not needed;
  flags are shown with `db_flag_text()` (blocking in bold, acknowledged with a check mark).

## Changes needed in files U-BATCH does not own

1. `tests/testthat/test-shiny-p3-foundation.R` (B1's): the first test expects the placeholder text "This page is not
   available in this version yet." in `db_ui()`; with Batches (and U-CERT's Approvals) built, no page shows it any
   more. Drop that expectation (or test the placeholder with a page name that has no module).
2. U-CERT (`db_cert_server.R`): chains `job_show` already (checked); keep it so.
3. U-PAGESA (Lots, wave 3): header "Test columns of this lot..." -> `ud$lcqc_db_actions$batch_wizard(lot = <lot_id>)`;
   Columns toolbar "Test a batch..." -> `batch_wizard()`. U-METHOD: Try on files -> `batch_wizard(version = <draft
   version_id>, dry_run = TRUE)`.
4. U-F2 (wave 3): `open_stored(file = <workdir>/<seq>.lcqc)` and `open_in_workbench(file = ..., batch = list(workdir,
   seq, uid))` are called from the review (the batch's working folder still exists then).
5. Package (gate): the two suggestions above (`lcqc_db_batch_hand_rows()`, save progress in `lcqc_job_status()`).
6. Package bug (R/batch.R): `lcqc_batch_run(b$plan, b$method, workdir)` with `b <- lcqc_batch_load(workdir)` is refused
   as `other_method`: the method read back from method.json (serializeJSON round trip) does not give the same
   `.lcqc_batch_method()$key` (a hash of `serialize()` of R objects). So a batch cannot be resumed from its folder
   alone (no database). The app works around it by reading the version's definition from the database by its uid
   (`open_folder()`). Fix: compute the key from canonical JSON, or keep the key of method.json in state.json and trust
   it on load.
7. i18n: "Automatic verdict", "Flags", "Not passed", "Retest reason", "The column was not registered:" were also added
   by other wave-2 units (zz_p3_cert.json / zz_p3_save.json): removed from zz_p3_batch.json; the gate keeps one.

## Tests

`tests/testthat/test-shiny-db-batch.R` (testServer, `lcqc.bg_sync`): the 6.1 lot scenario with 20 columns (wizard
from `batch_wizard(lot =)`, version preselected, plan side by side, wrong paste refused, run, review, acknowledge,
Save and request certificates: requests with CC- numbers, languages en,ru); plan edits (conflict chosen with and
without a reason, unknown serial registered inline, exclude/include, role, Next blocked); 5 replicate injections
(one group, override with/without reason, clear, exclude an injection, report before and after saving, detail via
navigation); stop and resume (a stopped run opened from the unsaved list and resumed with done items kept; a save
stopped after its first column and resumed from the detail with nothing written twice; abandon with and without a
reason; unlock; discard); Try on files (draft, temporary folder, never saved; job_show for our kinds and others; a
run value list of the wrong length refused); a 1.3.0-schema database (upgrade note, wizard refused); i18n and help.
