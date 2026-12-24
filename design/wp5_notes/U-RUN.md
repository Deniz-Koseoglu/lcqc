# U-RUN notes (wave 1): Run all steps, keep/discard edits, Recompute now

Spec refs: phase3 3.3, 6.2, 9; peak editor 5.5 "After Apply", 5.7, 6.5. Built 2026-12-24.

## Files

* New: `inst/shiny-app/utils/db_engine_run.R`, `inst/shiny-app/www/i18n/zz_p3_run.json`,
  `tests/testthat/test-shiny-run-all.R`, this file.
* Changed: `ui_modules/status_bar_ui.R` (root `uiOutput("lcqc_run_all")`, `uiOutput("db_job_badge")`),
  `server_modules/status_bar_server.R` (new trailing argument `click = NULL`; guarded calls of
  `run_all_steps_server()` and `db_job_badge_server()` with the root objects), `server_modules/tab4_peak_detect_server.R`,
  `help_mds/tab4_help_{en,ru,tr}.md` (one paragraph), `tests/testthat/helper-app-harness.R`,
  `tests/testthat/test-peak-editor-tab4.R` (two tests added).
* Not changed (nothing needed): `ui_modules/tab4_peak_detect_ui.R` (the Recompute button lives in the notice after Apply),
  `utils/peak_editor.R` (the login is passed by tab 4; `.pe_server(login =)` already existed), `test-shiny-modules.R`
  (green as is).

## Contracts as built

* **C2** `session$userData$lcqc_run_all_steps(from = NULL, keep_edits = NULL, confirm = TRUE, on_done = NULL,
  steps = NULL)`. Returns TRUE (started or confirmation shown) / FALSE (no chromatogram, or already running).
  `steps` (added, trailing): an explicit step list instead of the plan (baseline and smooth are always added; `from`
  still filters). `on_done(res)` gets the final state.
* `session$userData$lcqc_run_all_state` reactiveVal `list(running, step, failed_step, done_steps, review, stopped)`
  (`review` TRUE: stopped after tab 4 for the editor's review, `step = "detect"`; `stopped` TRUE: the user pressed Stop).
* Root input ids: `lcqc_run_all_btn`, `lcqc_run_all_go` (confirmation), `lcqc_run_all_edits` (radio keep/discard),
  `lcqc_run_all_stop`; output `lcqc_run_all`. All `lcqc_*`, so never saved with an analysis.
  `session$userData$lcqc_run_all_modal` = "confirm" while the confirmation is open (test hook).
* `run_all_steps_server(input, output, session, sync, i18n, click = NULL, timeout = 30)`; `click(id)` presses a button by
  its full id (default `shinyjs::click(id, asis = TRUE)` in the session's domain). Helpers: `db_run_step_table`,
  `db_run_order`, `db_run_done(sync, step)`, `db_run_clear(sync, step)`, `db_run_plan(armed, seen, from)`,
  `db_run_hand_pairs(input, sync)`, `db_run_decon_sec(input, sync)`, `db_run_fill_pending(session)`.
* **Tab 4 seams** (added to `session$userData$lcqc_pe`): `run_start()` (returns the held log - applied, else pending - and
  sets the chain flag: no re-detection dialog, the clear of the result keeps nothing), `replay(log)` (exact
  `lcqc_peak_edit(base, log)`, the same call as Apply, published as the new detection without a peak-number map, TRUE;
  else `pe_review()` opens the editor on the extent-matched log, FALSE), `run_end(log = NULL)` (clears the flag; a log
  the chain did not use is put back as pending with the usual notice), `review_open()`.
* **U-ARM (C6)**: the chain reads `session$userData$lcqc_db_link$armed$steps` (NULL fallback) and waits while
  `lcqc_db_link$fill_pending` is TRUE before pressing a step (critique A3). U-ARM sets/clears `fill_pending`.
* **Four-eyes (critique C2.3)**: tab 4 passes `login = function() lcqc::lcqc_db_actor()$login` to `.pe_server()`, so
  edit rows carry `DOMAIN\user` (also without a database).

## How it works (deviations from the plan text)

* **Presses** are sent in `session$onFlushed()` after the flush that finished the previous step, so the update*Input
  messages of that flush (tab 8's refilled peak lists, an armed method's fields) reach the browser before the click
  (addresses critique A3 for refills; `fill_pending` for U-ARM's own fills).
* **Completion**: an observer on each step's button input at priority -100 (after the tab's own observers in the same
  flush) checks the step's result: `sync$baseline/smoothing/integration/symmetry$completed`, detection completed with
  outputs, `sync$metrics$<m>_outputs` for tplate/res/pv/retf/sepf/addmets. Before each press the step's own result is
  cleared (`db_run_clear`), so a press that leaves no result (error, refused inputs) fails the step (critique C9). The
  viscosity writes nothing to `sync`: it counts as done once pressed. The deconvolution waits for
  `sync$deconvolution$completed` (job); Cancel in tab 6 fails it; when tab 6's own "Long deconvolution" question opens
  (estimate > DECON_LONG_SEC) the chain answers "Run anyway" once (the confirmation already said it takes minutes, with
  the estimate when there are peaks). A press with no answer within 30 s (locked/disabled button) fails with "did not
  start". There is no way to see a failed deconvolution job from outside tab 6: the chain then waits with Stop shown.
* **Steps** (critiques C8, C21): armed version's steps, else `.lcqc_method_steps_of(NULL)` (baseline, smooth, detect,
  integ, tplate), in both cases with every step done on this chromatogram (remembered even after a later change cleared
  it; reset by a new chromatogram), baseline and smooth always. `from = "integ"` keeps steps from integ on.
* **Confirmation** only when something is lost (exclusions, hand-picked pairs = tab 8 lists/pairs that differ from what
  a new detection fills in, manual edits held) or deconvolution is a step; `from = "integ"` loses nothing (no detection).
  The edits radio defaults to keep.
* **Recompute now**: notice after every successful editor Apply (only when `lcqc_run_all_steps` exists), button
  `peak_detect-lcqc_pe-recompute` (matches the unsaved pattern `(^|-)lcqc_pe-`) -> `lcqc_run_all_steps(from = "integ")`.
* **Harness**: `app_harness_files` gains `utils/db_engine_run.R` and `server_modules/status_bar_server.R` (status bar
  started with `click = e$harness_click`); `app_harness_env(app_dir, extra_files = character())`; showModal/removeModal
  recorded in `e$modals`; echo loop plays queued clicks one at a time after the update queue (the retention reference and
  viscosity fractions are set just before their clicks, as the button path does); `press` now increments the button
  value. `app_harness_run(..., run_all = FALSE, run_all_from = NULL, keep_edits = NULL, peak_edits = NULL,
  before_run_all = NULL, extra_files = character(), extra_server = NULL)`; the result adds `run_all`, `run_all_done`,
  `review_open`, `pending`, `log`, `db`. `peak_edits` is applied through tab 4's Apply seam (`lcqc_pe$apply`), not
  `lcqc_peak_edit()` directly.

## Tests

* `test-shiny-run-all.R`: part 1 stand-in tabs (order, failing step named, locked button timeout, plan with done/armed
  steps and from = "integ", confirmation text, keep/discard/review/early stop with the tab-4 seams, deconvolution wait and
  Stop, disabled button without a file, no database, i18n); part 2 harness on `fake_testmix()`: Run all = buttons digest,
  keep (exact replay) = Apply + buttons, discard = unedited, Recompute from integ = Apply + buttons, non-replayable log
  stops after tab 4 with the editor open; every reference chromatogram under `LCQC_FULL_TESTS=true`.
* `test-peak-editor-tab4.R`: the seams and the login/Recompute wiring.

## Needed elsewhere / open

* Tab 6 (no owner in wave 1): expose a "job running / job failed" reactive (e.g. `session$userData$lcqc_decon_busy`) so
  the chain can stop on a failed deconvolution job instead of waiting for Stop.
* U-SCEN/U-DOCS: spec 3.3 text should name the confirmation conditions and the keep/discard/review behaviour above.
* The chain's "after Apply method" case is covered by the harness (method applied before the file); armed steps are
  covered with a stand-in `link$armed` until U-ARM builds C6.
