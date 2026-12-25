# U-PAGESA (WP5 wave 3): Columns, Lots, Registers additions (notes as built)

Spec refs: phase3 5.9, 6.1 (rows "Ship passed columns", "Find columns that passed but have no certificate", card parts
of "Reissue", "Add a Russian copy", "Void", "A customer sends a certificate"), 6.2 Columns/Lots, Q10, Q11; plan
section 4 U-PAGESA plus the wave-2 gate's extra scope; critiques 8 (search kinds), 11 (edited count), 25 (schema-1
smoke test). Built 2026-12-25.

## Files

* Changed: `inst/shiny-app/server_modules/db_columns_server.R`, `inst/shiny-app/ui_modules/db_columns_ui.R`,
  `inst/shiny-app/server_modules/db_lots_server.R`, `inst/shiny-app/ui_modules/db_lots_ui.R` (comment only),
  `inst/shiny-app/server_modules/db_registers_server.R`, `tests/testthat/test-shiny-db-registry.R` (one line, below),
  `inst/shiny-app/help_mds/db_registry_help_{en,ru,tr}.md`.
* New: `inst/shiny-app/www/i18n/zz_p3_pages_cols.json`, `tests/testthat/test-shiny-db-pages-cols.R`, this file.
* `ui_modules/db_registers_ui.R`: not changed (the new fields are in the server-built instrument dialog).

## Contracts as built

* **Schema gate.** `db_cols_schema2(session)` (db_columns_server.R; reactive read of the open database): TRUE when
  `db$schema >= 2`. Every Phase 3 element below is shown only then (also used by db_lots_server.R and
  db_registers_server.R; app files are sourced into one environment). Read-only databases still show them; write
  buttons are disabled by `db_write_button()` as usual.
* **Columns toolbar.** `batch` "Test a batch..." -> `ud$lcqc_db_actions$batch_wizard()`; `cert_bulk` "Request
  certificates..." -> `cert_bulk_request(column_ids)` with the **listed** columns (filters, chips and a navigation
  restriction) that are `cert_state = "passed_none"` (a second `lcqc_db_list()` with the same filters plus that state,
  intersected with the list, in the list's order). None: a warning alert "None of the listed columns passed without a
  certificate." and no call. Selected rows are not used: a table row click opens the card (Phase 2 behaviour).
* **Chips** (`output$cert_chips`, server-built in the filter row): `f_cert` (checkbox group passed_none / pending /
  review, labels `lcqc_labels(lang, "cert_state")`) -> filter `cert_state`; `f_oneoff` -> filter
  `spec_source = "one_off"`. Both belong to `filter_inputs()`, so a change ends a navigation restriction.
* **Table view**: a "Certificate" column (`cert_state` label + `cert_number`) when the list has `cert_state`.
* **Card** (`db_columns_card_outputs(..., cert_hit)`):
  * Red banner per issued certificate with `needs_review` (`.db_rule_text("certificate_review", list(number))`, the
    package's wording), with Reissue and Void links; class `lcqc-db-cert-review-banner`.
  * Section `lcqc-db-card-certs`: "Request certificate" (`card_cert_request`, only when `lcqc_db_certificate_check()`
    is ok and the database is writable) -> `cert_request(column_id, on_done = <reopen the card>)`;
    `db_cols_cert_table()` (number, revision, status `lcqc_labels("document_status")` + "(Certificate to review)",
    one download link per rendition language, issued, by = approved_name else issued_by, verification code; rows
    `data-document`, `data-status`; superseded/void rows `lcqc-db-struck` with the void reason as title; Add language,
    Reissue, Void only for issued and writable); `db_cols_request_table()` (pending requests: number, revision,
    languages, requested, by, Withdraw).
  * Link inputs (events): `cert_dl` = "<document_id>|<lang>" -> `cert_download(document_id, lang =)`;
    `cert_addlang`, `cert_reissue`, `cert_void` = document_id -> `cert_add_language()`, `cert_reissue()`,
    `cert_void()`; `cert_withdraw` = request_id -> `cert_withdraw(request_id, column_id = <card column>)`.
  * One-off spec badge in the header when the deciding analysis has `spec_source == "one_off"`; each analysis row
    shows "✎ Edited (n)" for `n_peaks_edited > 0` and "1× One-off spec" (both from `lcqc_db_column()$analyses`, A2's
    G14 columns).
* **Ship dialog**: rows that pass the Phase 2 checks are checked against the ship gate before shipping
  (`db_cols_ship_gate(db, ids)` = `lcqc:::.lcqc_ship_gate()` per column in one read; the binding
  `local_ship_gate_off()` mocks applies), so the list names no_certificate / certificate_review / no_template with
  B1's `ship_problem` labels and "Ship n columns" counts only shippable ones. Schema 1: no gate check.
* **Search hits** (`nav$kind` certificate / certificate_number / verify_code; `id` = document_id, else the label as
  typed: number or verification code): `lcqc_db_certificate()` -> the column's card with that row marked
  (`lcqc-db-cert-hit`); a lot certificate navigates to the lot (`db_navigate("lots", kind = "lot")`).
* **Lots**: lot header `test_lot` "Test columns of this lot..." -> `batch_wizard(lot = <lot_id>)` (schema 2 only).
* **Registers**: instrument dialog `if_qual_until` (date) and `if_qual_ref` (text) saved as `qualified_until` /
  `qualification_ref` through `lcqc_db_register_save()` (schema 2 only); the instrument list shows "Qualified until"
  (marked "expired" when past) and "Qualification reference" when the list has the columns.

## Tests

`tests/testthat/test-shiny-db-pages-cols.R` (testServer, fake renderer, no browser): 9 tests, 106 expectations, all
passed: chips and toolbar actions; card sections and C1 calls with the right ids; edited mark and One-off badge;
ship refused without certificate / to review / no template; search by number, verification code and the hit row;
lot button; instrument qualification; schema-1 smoke test (a database object marked `schema = 1`, state upgrade: no
buttons, chips, card section or lot button); i18n of zz_p3_pages_cols.json. `test-shiny-db-registry.R` green after
adding `local_ship_gate_off()` to "a busy database gives the translated message..." (the dialog now checks the
certificate before the mocked busy ship).

## Not done / deviations

* Critique 12 ("Change specification..." on the card): not built here (not in this unit's list; U-PAGESB's Analyses
  page is the place named first).
* The edited mark and the One-off badge are tested with `lcqc_db_column()` returning those values (mocked), not with a
  real PE4-edited or one-off analysis.
* "Request certificates..." works on the listed columns only (no multi-select in the Columns table).

## Changes needed in files U-PAGESA does not own

* None required. Optional (U-SCEN/B1): a shared CSS class for the red certificate banner in `db_pages_css()`; the
  banner uses an inline style now.
