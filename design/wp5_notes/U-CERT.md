# U-CERT (WP5 wave 2): certificate dialogs, Approvals page, trace gap G13 (notes as built)

Spec refs: phase3 5.5, 5.6, 5.7, 5.9, 6.1, 6.2 (Approvals), 6.7, 6.10; plan section 4 U-CERT, critiques 5 (G13), 11,
16, 25. Built 2026-12-25.

## Files

* New: `inst/shiny-app/server_modules/db_cert_server.R`, `inst/shiny-app/ui_modules/db_cert_ui.R`,
  `inst/shiny-app/server_modules/db_approvals_server.R`, `inst/shiny-app/ui_modules/db_approvals_ui.R`,
  `inst/shiny-app/www/i18n/zz_p3_cert.json`, `tests/testthat/test-shiny-db-cert.R`, `tests/testthat/test-db-trace-p3.R`,
  this file.
* Changed: `R/db_trace.R` (G13), `inst/shiny-app/help_mds/db_cert_help_{en,ru,tr}.md` (the stubs replaced).

## Contracts as built

* **C5 shared module** `db_cert_dialogs_server(id, i18n, sync, config, main_input, main_session)` and
  `db_cert_dialogs_ui(id, i18n)` (a hidden download link, `outputOptions(suspendWhenHidden = FALSE)`).
* **C1 actions** registered in `session$userData$lcqc_db_actions`:
  * `cert_request(column_id, basis = NULL, acks = list(), langs = NULL, reason = NULL, on_done = NULL)` - Request
    dialog (dry run per rule with `db_rule_rows_ui`, template and version, languages allowed by the template with its
    default preselected, reason boxes for flags not acknowledged yet - sticky once shown, pre-filled with the Apply
    reasons of `flag_detail$peak_edit$reasons` -, the automatic-verdict line of hand edits, deviation reference and
    reason when a code of `DB_CERT_DEV_CODES` appears or something was typed, a reason when `shipped_reason` /
    `lot_blocked` appears; Check again, Preview, "Send the request"). A refusal (`lcqc_cert_rules`) replaces the shown
    rules, no alert. `on_done(result)` after a request (added trailing argument, for the Save dialog / batch review).
    Returns TRUE when the dialog opened.
  * `cert_bulk_request(column_ids)` - one check per column, "Request {n} certificates", results per row (number or the
    refusal text); the button is disabled after use.
  * `cert_reissue(document_id)`, `cert_void(document_id)`, `cert_add_language(document_id)` - the 5.5 guide line at
    the top; only for issued certificates. Reissue: reason, languages (default the certificate's), rules plus acks /
    deviation fields after a refusal. Void: shipments (not undone) listed and "Customer notified (date and how)"
    (`customer_notified` of the event). Add language: the template's allowed languages minus the renditions.
  * `cert_download(document_id, lang = NULL)` - `lcqc_db_certificate_file()` offered as `<number>_r<rev>_<lang>.pdf`.
  * `cert_preview(request = NULL, column = NULL, basis = NULL, lang = NULL)` - `lcqc_db_certificate_preview(as = "pdf")`
    offered as `preview_<...>.pdf`.
  * `cert_approve(request_ids)` - active signatories only; one card per request (`db_cert_request_card()`: automatic
    verdict, basis, batch, requester, deviation, reason, blocking flags with their acknowledgement and flag-detail
    lines, self-approval or the four-eyes block, the specification results of `lcqc_db_spec_results()` in a
    `<details>`); "Approve (n)" runs `lcqc_db_certificate_approve()` in `db_bg_job(kind = "cert_approve")` (worker
    `.db_cert_approve_job`, progress `db_job_progress(workdir)`); the end shows the results (number, serial, issued /
    not issued with the rule label, verification code) and `downloadButton("dl_zip")` = `db_cert_zip()` =
    `lcqc_db_certificate_export(zip =)`. Four-eyes-blocked requests are sent too: the package refuses them (code
    `four_eyes`) and they stay pending.
  * `cert_reject(request_id)`, `cert_withdraw(request_id, column_id = NULL, again = FALSE)` - reason required; with
    `again` (and a column) a checkbox "Request again after withdrawing" opens the Request dialog afterwards (critique 16:
    `basis_changed` / `template_changed`).
  * `cert_verify_file()` - file and/or number or code; results with `lcqc_labels(lang, "cert_verify")` (genuine with
    the rendition, found, not_issued_copy, superseded, void, unknown, altered_record).
  * `job_show(kind)` - handles `cert_approve` (running: progress; finished: the results again) and **chains** to the
    `job_show` registered before for other kinds (U-BATCH does the same; shared modules run after the pages).
* **Test hooks**: `ud$lcqc_db_modal` names (`cert_request`, `cert_bulk_request`, `cert_reissue`, `cert_void`,
  `cert_add_language`, `cert_approve`, `cert_approve_running`, `cert_approve_result`, `cert_reject`, `cert_withdraw`,
  `cert_verify`), `ud$lcqc_cert_download` (list(path, name)), `ud$lcqc_cert_approve_result`, `ud$lcqc_cert_state`.
* **Flag detail text**: `db_cert_flag_lines(flag, flag_detail, lang, tr)` calls U-SAVE's
  `db_flag_detail_text(flag, detail = flag_detail[[<flag code>]], lang)` when it exists (it does now), else
  `db_flag_text()` plus a local automatic-verdict line.
* **Approvals page** `db_approvals_server()` returns `list(badge = reactive(n pending or NULL))` (NULL for
  non-signatories and for databases without the 1.4.0 upgrade). The list is `lcqc_db_certificate_requests(status =
  "pending")` once per `lcqc_db_rev` change (so the 30 s poll refreshes it and the badge), filtered in memory by
  `db_approvals_rows(rq, batch, lot, product)`: batch as "B-000012", "b12" or "12" against `batch_numbers`, lot by
  lot number, product by part number (choices = what the pending requests have). Buttons: Preview, Approve and Reject
  (signatories), Withdraw and "Withdraw and request again" (own requests, or any for a signatory). Opening it for a
  batch: `db_navigate("approvals", kind = "batch", label = "B-000012")` fills the batch filter.
* **G13, R/db_trace.R**: `lcqc_db_trace()$evaluations` (every evaluation of the traced analyses and of their groups:
  eval_id, uid, test (A-/G-number), analysis_id, group_id, column_id, serial, eval_no, cause, reason, version_id,
  method_name, version_no, auto_verdict, flags, acks, flag_detail (JSON texts), spec_json, run_values, results_sha256,
  evaluated_at, evaluated_by, current (logical), spec_source "version"/"one_off"); NULL on schema 1.
  `certificates` adds lot_id, requested_by, approved_by, approved_at, self_approved (logical), deviation_ref,
  supersedes_number/revision and includes lot certificates of traced lots; `requests` adds kind, lot_id, langs,
  supersedes_id, document_id. `lcqc_trace_report()`: CSV sections `evaluations` (and `requests`, already there); PDF
  sections "Evaluations" (test, serial, no., cause label + "(current)", method vN + "one-off specification",
  automatic verdict, flag labels, when, who, reason) and "Certificate requests" (status label, requested, by,
  decided, by, reason), certificates with "Requested by" and "Approved at" and superseded/void shown as `[void]`.
  Codes labelled in the report's language (`.lcqc_trace_labels()` now carries `.lang`; new words EN/RU/TR there).

## Measurements (critique / extra scope 2)

* `lcqc_db_certificate_requests(status = "pending")` with 200 pending requests (200 recorded passes, one request each):
  0.23-0.31 s (5 runs: 0.27, 0.31, 0.23, 0.23, 0.25); with `lot =` 0.22-0.25 s. At the 300 ms target; nothing changed.
  The per-row `same()` (tolower/trimws via regex) in `.lcqc_cert_requests_basis()` is the largest share; computing
  the login once would save some (A2's file, optional).
* Approvals page, 200 pending (testServer, list + table + DT + badge): first render 0.36 s; after a database change
  0.19-0.6 s; table building 2 ms; a filter change 55 ms.

## Deviations

* Filters of the Approvals page work in memory on one pending list (one query per database change for list and
  badge); the lot filter matches the lot number only (no child lots, unlike `lcqc_db_certificate_requests(lot =)`).
* The Request button reads "Send the request" (the English key "Request" exists in zz_p3_batch.json as a noun).
* Schema-1 smoke test (critique 25) uses an open database object marked `schema = 1` (state "upgrade") instead of
  `fixtures/db/db-1.3.0.sqlite`: the page shows the upgrade note, no list, no badge; the dialogs refuse with the
  upgrade text.
* The batch filter is tested with a data frame (`db_approvals_rows()`), not with a saved batch (no batch save in this
  unit's tests; U-SCEN covers "Approve them" end to end from a batch).

## Changes needed in files U-CERT does not own

1. `tests/testthat/test-shiny-p3-foundation.R` (B1 / gate): test "nine pages; Batches and Approvals show
   placeholders ..." expects "This page is not available in this version yet." in `db_ui()`; with Approvals (and
   Batches) built no page shows it: drop that expectation (it now fails; also reported by U-BATCH).
2. U-PAGESA (Columns, wave 3): card buttons -> `cert_download(document_id, lang)`, `cert_add_language`, `cert_reissue`,
   `cert_void`, `cert_request(column_id)`; toolbar "Request certificates..." -> `cert_bulk_request(column_ids)`.
3. U-PAGESB (Trace, wave 3): a "Verify a certificate PDF" button -> `ud$lcqc_db_actions$cert_verify_file()`; show the
   new `evaluations` and `requests` sections of `lcqc_db_trace()`.
4. U-SCEN: English keys "Automatic verdict" and "Flags" are in zz_p3_batch.json and zz_p3_cert.json with identical
   RU/TR texts (same wave); keep one.
5. Optional (A2, R/db_cert_issue.R): speed of `.lcqc_cert_requests_basis()` as above.
