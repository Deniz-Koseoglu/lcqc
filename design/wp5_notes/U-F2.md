# U-F2 notes (WP5 wave 3): format-2 stored results and Open in workbench

Spec refs: phase3 3.4, 4.3 (Open / Open in workbench per review row), 6.2 Analyses, 7.2 session_state.R. Built
2026-12-25.

## Files

* New: `inst/shiny-app/utils/db_replay.R` (helpers `db_f2_*`), `inst/shiny-app/server_modules/db_stored_server.R`
  (`db_stored_server`, C5 shared module; actions `open_stored`, `open_in_workbench`), `inst/shiny-app/ui_modules/db_stored_ui.R`
  (styles only), `inst/shiny-app/www/i18n/zz_p3_stored.json` (17 keys), `tests/testthat/test-shiny-db-stored.R`, this file.
* Changed: `inst/shiny-app/utils/session_state.R` (format-2 routing, the workbench replay), `inst/shiny-app/server_modules/settings_server.R`
  (Load only its settings of a format-2 file), `tests/testthat/helper-app-harness.R` (`workbench =`), `tests/testthat/test-session-state.R`
  (one test).

## Contracts as built

* **C1 `open_stored(analysis_id = NULL, file = NULL, name = NULL, origin = NULL)`**: the stored-results page, a large
  dialog (`ud$lcqc_db_modal == "stored"`, critique: C5 has no page area, and the page must open from anywhere): banner
  "Made by a batch ... nothing is computed again", header (serial, chromatogram file, blank, saved at/by/computer, LCQC
  version, batch uid · #seq · group, method version uid, steps, automatic verdict), the chromatogram of the bundle's
  trace (plotly, named peaks marked), flags (blocking in bold, `db_flag_text`), named peaks (bundle `ident`), specification
  results and the run log. Everything is read from the file; the specification results are `lcqc_spec_eval()` of the
  stored summary with the file's method and per-run back pressure (the engine's own rule), so the verdict shown equals the
  run's `auto_verdict` (tested). With `analysis_id` the archived file is fetched first (as Open does) and the title is the
  A-number. A format-1 file given to it goes to the usual Open. Opened while the batch wizard is open
  (`ud$lcqc_db_modal == "batch_wizard"`): **Back to the batch** (`job_show("batch_run")`) and the batch row
  `list(workdir = dirname(file), seq, uid)` from the file header is passed to Open in workbench. Buttons: Open in workbench,
  Close. Test hook `ud$lcqc_f2_stored = list(file, name, analysis_id, origin, batch, data)`; `db_f2_tables(data)` gives the
  three tables as data frames.
* **C1 `open_in_workbench(analysis_id = NULL, file = NULL, batch = NULL, origin = NULL)`**: closes the stored dialog;
  with data loaded asks "Opening this analysis replaces the analysis open now." (`ud$lcqc_db_confirm_hook` in tests);
  with `analysis_id` fetches the archived file and builds the Phase 2 origin (a_number, sha256, settings hash, digest,
  serial); then `ud$lcqc_open_workbench(path, name, origin, batch)`.
* **`ud$lcqc_open_workbench(path, name, origin = NULL, batch = NULL)`** (session_state.R, set by `lcqc_analysis_server`;
  app.R unchanged). A format-1 file is opened as usual. Data loaded: the same clean-session reload as Open (pending
  token with `mode = "workbench"` and the batch row). Then stages answered by the page's `lcqc_restore_pong`:
  1. `lcqc_apply_method(db_f2_settings(a), skip_per_run = FALSE, legacy = TRUE, notify = FALSE, origin = "file")`
     (every module; the data source set from the raw file's format: Shimadzu ASCII/binary/ANDI -> "Shimadzu TXT", else
     "CSV File"; settings as given are upgraded as a method file, as the engine does);
  2. the raw file to tab 1 (`infile.files` state, `csv` or `shim` by that data source) and the blank to tab 4
     (`peak_detect.blank`; a blank given to the batch as a data frame cannot go there: said in the final alert);
  3. per-run values written to the inputs (`db_f2_per_run_inputs`: tab 8 `tplate_len/dp`, `addmets_len/id/dp/flow`
     from `per_run$column`/`conditions$flow`; tab 9 `rep-tpars_mp/flow/temp/inj/sp/bp/sn`), not tracked as link fields
     (as the Phase 2 restore restores inputs); the method armed: `ud$lcqc_db_actions$arm_version(version_id)` when the
     open database has the file's `method$version_uid` (`db_f2_version_id`), else `link$armed <- db_f2_armed(a, "method of
     the analysis file")` (C6 shape plus `from_file = TRUE`, `version_id` NA) and the peak editor's method windows;
  4. `ud$lcqc_run_all_steps(steps = c("baseline", "smooth", content$steps), confirm = "dconv" %in% steps, on_done)`:
     the confirmation (the time estimate) only for a deconvolution; nothing of a fresh session can be lost.
  On done: the live digest (`ud$lcqc_db_snapshot_fun()` -> `db_f2_live()`, the app's own bundle/summary/digest) compared
  with `content$results_digest`. `link$replay = list(a_number, same, saved_with)` (C6) when the results differ or the
  analysis came from the database; for a file from outside the database with the same results it stays NULL (the chip
  would say "Opened from the database: -"). `link$batch_row = batch` (NULL when not from a batch review). The origin's
  `settings_sha256` becomes the replayed analysis's (the app's settings hash never equals the engine's), so the modified
  detection starts from the replay. Alerts: success "The analysis was processed again in the workbench: this LCQC
  computes the saved results.", warning with U-ARM's "This LCQC computes different results ..." + "The saved results are
  kept.", or "Run all steps did not complete: the results were not compared with the saved ones." (failed / stopped /
  stopped for the editor's review). Test hooks: `ud$lcqc_restore_job` (stage, mode), `ud$lcqc_f2_replay =
  list(same, digest, saved_digest, steps)`.
* **`lcqc_analysis_read(file, engine = FALSE)`**: unchanged refusal by default (test-analysis-file.R keeps its message);
  `engine = TRUE` returns a format-2 file as read. Open (Save/load and the database's Open) routes format 2 to
  `open_stored`; the reload uses `engine = TRUE` only for a workbench token.
* **Load only its settings** of a format-2 file: its settings, upgraded as a method file (`legacy = TRUE`).
* Harness: `app_harness_run(workbench = <format-2 path>, workbench_batch = NULL)` opens the file with the real
  `lcqc_open_workbench` (stages answered, Run all steps through the buttons); result adds `f2_replay` and `alerts`.

## Deviations

* The stored-results page is a dialog, not a page area (works from Save/load and the batch review, which have no
  Database tab context); `db_stored_ui()` only brings styles.
* `link$batch_row` is set, but nothing reads it yet: the package already finds a hand-processed row by the raw file's
  SHA-256 (`lcqc_db_batch_hand_rows()`, `source = "app"`), so the save needs nothing from the session.
* No help file: the plan gives U-F2 none (the Analyses help belongs to U-PAGESB, the batch help to U-BATCH).

## Tests

Run with NOT_CRAN=true: test-shiny-db-stored.R 133 passed / 0 failed / 0 errors / 0 skipped; test-session-state.R
67 / 0 / 0 / 0; also run unchanged: test-analysis-file.R 62 / 0 / 0 / 0, test-shiny-syntax.R 99 / 0 / 0 / 0,
test-shiny-db-shell.R 219 / 0 / 0 / 0, test-shiny-p3-foundation.R 150 / 0 / 0 / 0. Contents: `test-shiny-db-stored.R` (stored page from Save/load and the batch review with
Back; format-1 fallback; workbench stages with stand-in tabs: files, armed from the file, steps, same digest -> no chip
for a file and the batch row kept, forced difference -> amber replay, stopped run; reload token; from the database:
A-number page, origin pending, arm_version with the version found by uid, blue replay, confirmation; the real tabs
through the harness: same digest as `lcqc_run_write()`; i18n), `test-session-state.R` (format-2 read, settings-only).

## Needed elsewhere

* U-ARM / gate (`utils/db_link.R`, chip): with `link$replay$a_number` NULL the blue chip text would read
  "Opened from the database: -"; U-F2 avoids it by leaving `replay` NULL, but a chip text for a replayed file
  ("Processed again in the workbench: same results") would be clearer.
* U-SCEN: end to end from the Analyses page (U-PAGESB calls `open_stored(analysis_id)` / `open_in_workbench(analysis_id)`)
  and from the batch review with the real wizard; `test-analysis-file.R`'s refusal message stays valid for the plain read.
* U-DOCS: spec 3.4 / 6.2 implementation note from the contracts above (dialog, stages, chip rule, origin baseline).
