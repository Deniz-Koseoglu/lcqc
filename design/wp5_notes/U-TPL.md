# WP5 wave 2, unit U-TPL: certificate templates, Certificates settings card, batch preferences (notes as built)

Spec: design/phase3_certificates_spec.md 5.3, 5.4, 6.4 (templates), 6.11. Plan: plan5 section 4, U-TPL (not split into
U-TPL/U-SETC: the Settings card is built here too), critique 17 (block settings), 25 (schema-1 smoke), helper prefixes
`db_tpl_` / `db_setc_`.

## Files

New: `inst/shiny-app/server_modules/db_templates_server.R`, `inst/shiny-app/ui_modules/db_templates_ui.R`,
`inst/shiny-app/www/js/lcqc-sortable.js`, `inst/shiny-app/www/i18n/zz_p3_template.json`,
`tests/testthat/test-shiny-db-template.R`, `tests/testthat/test-shiny-db-settings-cert.R`, this file.
Modified: `inst/shiny-app/server_modules/db_settings_server.R` (call + `db_setc_card()` appended),
`inst/shiny-app/ui_modules/db_settings_ui.R` (two cards), `inst/shiny-app/help_mds/db_template_help_{en,ru,tr}.md`
(full text, replaces B1's stubs), `inst/shiny-app/help_mds/db_admin_help_{en,ru,tr}.md` (sections "Certificates" and
"Batches on this computer" appended, CRLF kept).

## Contracts as built (for U-METHOD, U-BATCH, U-SCEN, U-DOCS)

* **Embedding (U-METHOD, Products sub-tab "Certificate templates").** `db_templates_ui(id, i18n)` and
  `db_templates_server(id, i18n, sync = NULL, config = NULL, main_input = NULL, main_session = NULL,
  active = reactive(TRUE), ...)`. Pass `active` = the sub-tab is shown (the list is read and "LCQC default" is created
  only while active). The server returns `list(open = function(tversion_id), editor = <reactiveValues>)`, so the
  Products page can open a template version (e.g. from a line's template link). The UI carries its own CSS
  (`db_tpl_css()`) and the script as an htmlDependency (`db_tpl_dep()`, version = file mtime).
* **Test hooks.** `session$userData$lcqc_tpl` = `list(ed, pv)`: `ed` (reactiveValues: vid, tid, name, kind,
  version_no, status, rv, layout, base, logo_sha, logo_new, logo_remove, name_new, note, sel, undo, redo, ui_rev,
  sample), `pv` (last = list(file, pages, page, boxes, page_mm, lang, w, h), msg). Modal names: `tpl_new`,
  `tpl_import`, `tpl_unsaved`, `tpl_approve`, `tpl_approve_blocked`, `tpl_retire`.
* **Inputs.** List: `new` -> `nt_name`, `nt_start` (blank / compact / detailed / bilingual), `nt_ok`; `import` ->
  `imp_file`, `imp_name`, `imp_reason`, `imp_ok`; `open` (tversion_id). Editor: `back`, `save`, `undo`, `redo`,
  `approve` -> `ap_placeholder`, `ap_reason`, `approve_ok`; `retire` -> `rt_reason`, `retire_ok`; `new_version`;
  downloads `export`, `pv_pdf`. Blocks: `add_block` = list(type, at) (at NULL: after the selected block), `order`
  (block ids, from the drag), `move` = list(id, dir up/down), `width` (id), `remove` (id), `sel` (id),
  `preview_click` (image click). Block settings `bs__<block id>__<key>` (keys from `db_tpl_block_specs(type)`),
  template settings `ts_<key>` (`db_tpl_ts_specs()`), plus `ts_name`, `ts_change_note`, `ts_copy_en`, `ts_logo`,
  `ts_logo_remove`, `ts_test_serial`, `ts_terms_lang`, `ts_term_<lang>_<cert_term code>`. Preview: `pv_lang`, `pv_page`,
  `pv_sample` ("" = synthetic, else a column id). All ids live in the db namespace (saved-state rule `^db[-_]`).
* **Binding.** Every settings input is bound once, when first shown, to its path in the layout (one observer per
  input id); the settings panels re-render only on selection, undo/redo, add/remove and load (`ed$ui_rev`), so typing
  is not interrupted. A value equal to the layout's makes no edit.
* **Preview.** Debounced 0.5 s on (layout, language, page, sample, logo). Synthetic sample =
  `lcqc_cert_sample_payload(layout)`; a column sample = `lcqc_db_certificate_payload(db, column = )` (computed once per
  sample, chromatogram read once and given as `attr(, "chrom")`). Drawn by `lcqc_db_certificate_preview(db, payload =,
  template = list(layout, logo = list(path), images = list(list(path, sha256))), as = "png", dpi = 96)`; the draft's
  logo comes from the archive (cached) or the new upload; image blocks with a new file get their SHA-256 for the
  preview only. A layout with errors is not drawn (message instead). Default sample: the newest passing column (of the
  30 newest passing ones, first 10 checked) whose `lcqc_db_template_for()` resolves to this template, else synthetic.
  Click: image pixels -> mm through `page_mm`, the last box containing the point wins.
* **Undo/redo:** 50 layout states; logo, name and change note are not part of the stack (they are pending fields
  cleared by Save).
* **First use.** On a writable schema-2 database with no column template: "LCQC default" (compact layout, draft) is
  created and, when no default template is set, made the default (`lcqc_db_cert_settings(default_template =, reason =
  "LCQC default template created on first use")`). Once per database uid per session.
* **C9 preferences.** `lcqc_prefs_set("batch_workdir", <dir>)` (NULL when it equals the default
  `<lcqc_data_dir()>/batches`; forward slashes) and `lcqc_prefs_set("batch_workers", <1..16>)`. U-BATCH reads
  `lcqc_prefs_get("batch_workdir")` (NULL = default) and `lcqc_prefs_get("batch_workers", 1L)`.
* **Settings card** (`db_setc_card(input, output, session, i18n, active)` in db_settings_server.R, outputs `cert`,
  `cs_next_column`, `cs_next_lot`, `sg_list`, `ln_list`, `batch_prefs`). Inputs `cs_format_column`, `cs_format_lot`,
  `cs_tz`, `cs_four_eyes`, `cs_require_qualification`, `cs_default_template` (template_id, "" = none), `cs_save` ->
  `cs_reason`, `cs_save_ok` (only changed values are sent); signatories `sg_add` / `sg_edit` (login) -> `sg_login`,
  `sg_name`, `sg_title_en/ru/tr`, `sg_reason`, `sg_save`; `sg_retire` / `sg_reactivate` (login) -> `sg_status_reason`,
  `sg_status_ok`; numbers `ln_lapse` = list(kind, number) -> `ln_reason`, `ln_lapse_ok`; `bp_workdir`, `bp_workers`,
  `bp_save`. Modal names `cert_settings`, `signatory`, `signatory_status`, `lapse_number`. Only four_eyes and
  require_qualification are shown (no forbid-deviation switch: removed in d78544c).

## Deviations and decisions

* **Evaluation printing** (6.4 "deviation and evaluation printing"): not offered. `lcqc_template_validate()` accepts
  `evaluation_print` and drops it (Q4: a one-off specification stays a mark inside LCQC), so a switch would do
  nothing. Deviation printing (`ref` / `none`) and the retest-after-return note are offered.
* **Lapse** also lists numbers *reserved without a pending request* (the only ones `lcqc_db_cert_lapse()` accepts);
  lapsed numbers are listed with reason and time.
* **New template** offers column templates only (lot templates are 1.4.1, Q6); imported lot templates are listed and
  edited like column ones (the palette follows the template's kind).
* **Blank** start = the required blocks only (header, specs, result, release), because `lcqc_template_validate()` turns
  an empty block list into the compact layout.
* **Approve** needs a saved draft (unsaved changes: "Save the draft first"); errors open a dialog listing them; the
  placeholder confirmation is a checkbox shown only when the layout still has the placeholder company data.
* **Field block source**: entity select + attribute (selectize with the columns of the entity's table, free text
  allowed, e.g. lot property names); the package validates the attribute name.
* **Export** writes the stored version (not unsaved edits).
* Leaving with unsaved changes: Back / Open / New / Import ask first; the browser asks before the page is closed or
  reloaded (`lcqc-tpl-dirty` message). Switching database pages keeps the editor state (module stays alive).
* Read-only database: list and editor viewable, edits refused with a notification. Schema 1: upgrade note only
  (templates page and Certificates card); the batch preferences card stays.

## Not done / for other owners

* `tests/testthat/test-shiny-db-registry.R` (U-METHOD) needs no change: its i18n literal scan of db_settings_* passes
  (all new literals are keys of zz_p3_template.json) and its Settings tests pass with the new cards.
* U-SCEN: 6.1 row "Reissue after a template correction" — the template part (New version, correct, approve; the old
  version retires) is tested in test-shiny-db-template.R; the reissue itself is U-CERT's.
* No browser check of HTML5 drag and drop / Alt+arrow keys / Ctrl+Z (spec 9: no browser tests); testServer covers the
  input protocol (`order`, `add_block` with `at`, the ordered checkbox value). A guarded manual check belongs to WP6.
