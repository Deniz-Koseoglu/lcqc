# Critique of `phase3_certificates_spec.md` (Phase 3 certificates), 2026-12-23, with dispositions

Two reviews were made of the first draft of the Phase 3 specification: one for **feasibility** (a senior engineer
reading the spec against the code; items F1-F30) and one from a **QC lab / regulatory** point of view (ISO/IEC
17025, ISO 9001, USP/Ph. Eur., data-integrity guidance; items R1-R28). Each item below gives the finding in short,
then the disposition: **accepted** (and how the spec now does it), **partly accepted**, or **rejected** (and why).
The revised specification is `design/phase3_certificates_spec.md`; section numbers below refer to the revised text.

Severity, as in the Phase 2 critique: **blocker** means a wrong certificate or a false release record in normal
use. **Major** means a real design gap, a contradiction an implementer would build on, or an estimate that is
wrong. **Minor** means polish, an edge case or a missing test.

**Code claims were checked** in the repository at b53d250 (plus the uncommitted working tree, which does not touch
the files concerned) before acting on them. All file and line references in F1-F30 and R15 were confirmed, with
three corrections, listed at the end. The revised DDL (spec 1.2) was run on SQLite 3.50.4 (the version in RSQLite
2.4.3) on top of the 103 statements of `0001_init` extracted from `R/db_schema.R`, with 35 refusal checks and the
basis view checked on a small fixture. R was not run.

---

## Feasibility review (F1-F30)

### F1. (blocker) Arming a method changes the settings hash, so armed analyses lose their method match — **accepted**
`get_current_settings()` writes the peak-number fields (`perf$res|pv|sepf$peaks1_manual/peaks2_manual`,
`perf$retf$t0_peak_index`, `perf$retf$ref`, `perf$tplate$t0_peak_index`, `rpr$peak_indices`, `which_pks`, `pnms`,
`pcons`; `settings_server.R:327-426`, plus `db_link.R:435` for the RRT reference), and `LCQC_SETTINGS_HASH_EXCLUDE`
(`analysis_summary.R:41-47`) excludes none of them. Confirmed.
**Disposition.** New exported `LCQC_PEAK_NUMBER_FIELDS` (spec 2.1). When the linked version has a peak table,
`method_match` compares `.lcqc_settings_hash_core()` (the settings hash with these fields also removed) on both
sides; `lcqc_settings_hash()` itself is unchanged, so every Phase 2 hash stays valid. Arming fills only these
fields; mode fields come from the version. The batch and the app now get the same `method_match` for the same file.
Test added (`test-db-methods.R`: arm, save, `method_match = 1`; change a mode field, `0`).

### F2. (major) Writing identified names into `analysis_peak.peak_name` breaks the "modified" detection — **accepted**
Confirmed: `lcqc_results_digest()` hashes `peak_name` (`analysis_summary.R:928`), the database digest reads
`analysis_peak.peak_name` (`db_analysis.R:1266`), the live digest takes names only from vendor Compound columns
(`analysis_summary.R:290-301`), and `analysis_peak` is append-only (`db_schema.R:432-435`).
**Disposition.** `analysis_peak.peak_name` stays the vendor name; the results bundle keeps `peaks$peak_name` as it is
and carries the identification as a separate `ident` element outside the digest (3.2). New view
`v_analysis_peak_named` (current evaluation's identification joined to `method_peak`) is what lot statistics,
certificates, trends and `rt_dev_ref` read. Old analyses get names through a later evaluation, which writes new
`analysis_ident` rows (F20/R8), so nothing pre-1.4.0 is silently dropped.

### F3. (major) The list of logic to move out of the tabs is incomplete and the size underestimated — **accepted**
Confirmed: `detect_mode_params(input, config)` (tab 4:57) reads inputs, not settings; `user_rt_window` is a closure
inside the tab-1 server (tab 1:951); CSV files are read by the app's `read_data()` (`utils/data_loading.R:25`) and
`csv_table_start()` (:145); tabs 1-8 total 11,791 lines, not about 6,000.
**Disposition.** WP2 now starts with an **engine inventory** (`design/phase3_engine_inventory.md`, spec 3.1): per
step, every `input$` id read, its settings path, the reactive state it comes from, its default and the observer
that fills it (including the smoothing auto-estimate and the RT auto-fill). `read_data()` and `csv_table_start()`
move to the package (`R/read_csv.R`). Re-estimated: WP2 3-4 sessions without the tab refactor (F4); the phase
13-15 sessions (spec 10), with a recommended split (Q6).

### F4. (major, simpler) The tab refactor does not have to block batch processing — **accepted**
**Disposition.** `lcqc_step_args()` and `lcqc_process()` are built on the settings JSON; tabs 1-8 are **not**
refactored in 1.4.0. `test-engine-equivalence.R` (app path vs engine on every reference chromatogram) keeps the two
from drifting. *Run all steps* triggers the existing apply observers in order and waits for each step's completion
flag (spec 3.3), so no `sync_set_*()` setters are needed. The refactor is listed for a later release (12, "later").
Risk 1 of the draft leaves the critical path.

### F5. (major, simpler) Format 2 and the replay stage could be avoided — **partly accepted**
The first option (the engine writes format 1 with an app-shaped `sync`/`state`) is **rejected**: reading that layout
(`lcqc_results_bundle_legacy()`) is not the same as producing a state the Phase 0 restore can redraw tabs from; the
engine would have to know every reactive the tabs keep, which is the coupling Phase 2 removed.
The second option is **accepted**: format 2 stays, and opening is **lazy**. *Open* shows the stored results
read-only on the analysis page (peaks, named peaks, specs, chromatogram from the bundle); only *Open in workbench*
replays (load raw file, apply settings, arm, *Run all steps*, compare digests). With F4, the replay uses the
observer chain and does not need a refactor. Also accepted: `lcqc_analysis_file_read()` accepts content without
`$state` when `content$kind == "engine"` (`analysis_file.R:88` today refuses it), and the proposed
`LCQC_ANALYSIS_FORMAT_APP` is dropped: the app keeps writing its own `LCQC_ANALYSIS_FORMAT_VERSION <- 1L`
(`session_state.R:38`), while the package constant (highest version read) becomes 2 (spec 3.4).

### F6. (major) A retest is detected only through `retest_of` — **accepted**
Confirmed: Phase 2 only suggests the retest relation (`db_analysis.R:240-246`); `v_column_latest` decides by
`saved_at` (`db_schema.R:396-410`).
**Disposition.** `v_certificate_basis` now has `n_deciders_moved`: for a column certificate, the deciding analysis of
`v_column_latest` is not among the certificate's subject/replicate links (spec 1.2, checked on the fixture: a later
test saved without a relation gives 1). The batch save sets `retest_of` to the prior deciding analysis, with a
retest reason code (R28). Both cases are in `test-db-cert.R`.

### F7. (major) A new lot status `released` breaks existing filters and pickers — **accepted**
Confirmed: registration picks only open lots (`db_columns_server.R:794`), the Lots filter defaults to open/blocked
(`db_lots_server.R:88`), lot import accepts open/closed (`db_import.R:577`).
**Disposition.** No new lot status. "Certified" is a derived badge (an issued `lot_certificate` exists). The five
transition seed rows and the automatic reopen are removed.

### F8. (major) Replicate-group verdicts contradict per-analysis results and Phase 2 verdict rules — **accepted, adapted**
**Disposition** (spec 2.4, 1.3): `analysis.auto_verdict` is the analysis's **own** evaluation. The group holds its
own `auto_verdict`, `verdict` and `verdict_source`. Members' `analysis.verdict` mirrors the group's verdict with
`verdict_source = 'group'`, so Phase 2's column status (from the deciding analysis's `verdict`) works unchanged
while each member still shows its own result. `lcqc_db_set_verdict()` on a grouped analysis is refused (code
`grouped`); `lcqc_db_group_set_verdict(db, group, verdict, reason)` changes the group and all members in one
transaction. `lcqc_db_group_save()` needs a reason when any member's existing verdict changes. The group row is
inserted before members are linked (trigger `analysis_group_move` also stops a member leaving a valid group).

### F9. (major) Optional peaks make the verdict `incomplete` — **accepted**
Specs on an optional, absent peak get `problem = 'optional_absent'` and do not take part in the release verdict
(spec 2.3); tested in `test-spec.R`.

### F10. (major) The issue order contradicts the payload — **accepted**
New order (spec 5.5): reserve the number (at request); at approval build the payload with `issued_at` and
`approved_at` fixed; hash it; check the verify code against the database (read; a clash uses 12 digits); draw
every rendition; archive; one issue transaction that writes `document.issued_at` from the payload. A clash found
only in the transaction (race) lapses nothing: the transaction is retried once with the longer code.

### F11. (major) `db_bg_task` cannot carry a running batch — **accepted**
Confirmed (`db_pages.R:316-366`: one result at the end; its `progress` argument only hides the modal).
**Disposition.** New `db_bg_job()` (spec 4.2): callr worker, progress by polling `state.json` in the working
folder, no modal, a status-bar badge, cancel through a `STOP` file checked between items, resume by starting a job
on the same folder, synchronous in test mode. Costed in WP3.

### F12. (major) The equivalence test needs a harness that does not exist — **accepted**
**Disposition.** `helper-app-harness.R` (spec 9): one testServer over a wrapper server that calls the tab 1-8 module
servers with a shared `sync`, an echo loop that applies `update*Input` messages back to the inputs (a generalised
`fn_echo`), and a direct `lcqc_apply_method` path. About 0.5 session, in WP2. No shinytest2.

### F13. (major) `pdftools` in `R/` would enter the desktop bundle — **accepted**
Confirmed: `build_desktop.R:466-476` adds every `pkg::` and `requireNamespace()` found in `R/` to the bundle roots.
**Disposition.** The deep check compares re-drawn certificates by payload hash plus a text dump emitted by LCQC's
own drawing code (`.cert_draw(..., dump = TRUE)`). `pdftools` is used in tests only. The "no new dependencies"
claim now holds.

### F14. (major, i18n) PDF labels in the package do not cover the vocabulary or number formats — **accepted, number rule changed**
**Disposition.** One package table `lcqc_labels(lang)` (metrics, units, roles, problems, flags, rule codes, verdict
words, section titles) used by the PDF and by the app for these codes (spec 8). Rule results carry codes and
parameters, not English sentences. Number format: **not** one convention for all languages (R19 shows RU/TR
documents need a decimal comma). `.cert_number_format(lang)`: decimal point in EN, decimal comma in RU and TR, a
thin space as thousands separator in all three ("12 000"); a bilingual rendition uses the first language's rule.

### F15. (major) Saving peaks and specs separately fails with foreign keys on — **accepted**
Confirmed (`PRAGMA foreign_keys = ON`, `db_connect.R:290`). **Disposition.** One
`lcqc_db_method_definition_save(db, version_id, peaks, specs, cert, row_version)`: peaks updated in place by `uid`,
new ones inserted (anchors first), specs remapped by peak uid, removed rows deleted after their specs, in one
transaction that bumps `method_version.row_version`. `copy_from` remaps anchors and spec peaks the same way.

### F16. (major) The hash Phase 4 will sign misses what decides the verdict — **accepted**
**Disposition.** Each `evaluation` row carries `results_sha256` (identification + spec rows, canonical). Manifest
v2 includes the current evaluation's uid and `results_sha256`. `replicate_group.record_sha256` covers members,
stats, the current group evaluation and the verdict (spec 1.5).

### F17. (major) `min_reader = 1` makes a 1.3.0 full check report version-2 records as altered — **accepted**
Confirmed: the only verifier is `db_maint.R:195` over `.lcqc_manifest_rows()`.
**Disposition.** 1.3.0 is not released yet, so **WP0** (before 1.3.0 ships): the record check skips record hashes
when the database schema is newer than the app's, reporting "made by a newer LCQC: not checked". Then
`min_reader` stays 1. If 1.3.0 ships without WP0, migration 0002 sets `min_reader = 2` instead (Q7). Test added.

### F18. (minor) `utils/engine_sync.R` would not be loaded — **accepted**
Only `db_*.R` utils are sourced automatically (`app.R:110-116`). The file is now `utils/db_engine_run.R` (and with
F4 it holds only `run_all_steps()` and the replay helpers). `utils/db_method.R` (Apply, arming) is in the 7.2 table.

### F19. (minor) Code that must change alongside the migration — **accepted**
Spec 1.4 and 7.1 now list: archive kinds `asset` and `batch` (`.lcqc_archive_dirs`, `.lcqc_archive_ext`,
`lcqc_archive_put()`, the archive check); `.lcqc_db_status_entity()` gains `document`, `batch`, `cert_request`,
`template_version`, `lot_spec_version`; the code lists `asym_metric`, `plate_metric`, `res_metric`;
`product.storage_solvent` and `usp_class` in the product form, the product import mapping and i18n. A batch report
document uses the first saved analysis as its subject (plus the lot or product when the batch has only one); with
no saved analysis, the summary is archived without a document.

### F20. (minor) An `incomplete` verdict cannot be resolved after saving — **accepted** (merged with R8)
The Save dialog requires back pressure when a `bp` spec exists. Evaluations are numbered (`evaluation.eval_no`),
so a re-evaluation is a new row, not an update; the contradictory sentence is gone (spec 2.3).

### F21. (minor) Identification rules leave cases undefined — **accepted**
When two windows claim one peak, the nearer target keeps it, and the other method peak falls back to its next
candidate under its own `pick` rule, flagged `contested`; with none left it is missing. `pick = nearest` with
several candidates is flagged `ambiguous`. Both cases are in `test-ident.R` (spec 2.2).

### F22. (minor, domain) Resolution "to the previous named peak" can hide an impurity — **accepted**
The peak table's Rs column is to the adjacent **detected** peak, marked when that peak is unnamed. Pair specs still
use the named pair they state. `plates_per` gains `both` (N and N/m); an α column is available (spec 5.1).
Unassigned peaks are also flagged (R16).

### F23. (minor) Lot template example and peak matching do not fit the schema — **accepted**
The example uses canonical keys (`psd_span`, plus the derived `psd_d90_d10` computed like `psd_span`).
`method_peak.lineage_uid` is copied by `copy_from` and matches peaks across versions. Property changes after issue
count as a basis change through `lot_property_history` (R12).

### F24. (minor, simpler) `cert_counter` is redundant — **accepted**
`cert_number(kind, period, seq)` with `MAX(seq) + 1` under `BEGIN IMMEDIATE`; one table and two triggers fewer.

### F25. (minor) The default template is found by name — **accepted**
`meta.default_cert_template_uid`.

### F26. (minor, simpler) Reuse metadata reading; do not create `batch_run` from the Save dialog — **accepted**
`lcqc_file_meta()` wraps `.lcqc_raw_file_metadata()` (it takes an archive entry, so the wrapper builds one from the
file). A hand-processed row is linked by the batch save through the raw SHA-256 (`analysis_raw_file`), not by
`lcqc_db_record(batch = )`.

### F27. (minor) The QR encoder is default-off and its demand unknown — **accepted**
Deferred to 1.4.1; the lookup URL is still printed as text. No schema change.

### F28. (minor) The page geometry is fixed — **partly accepted**
`.rpt_geom()` is fixed A4 (`report_pdf.R:68`). Rather than thread a geometry argument through the `.rpt_*` flow in
1.4.0, certificates are A4 only; `layout.page` is kept in the template schema for 1.4.1.

### F29. (minor) RU/TR specification forms are not parsed — **accepted**
"не менее", "не более", "en az", "en fazla" join the parsed forms and the
30 test strings.

### F30. (minor) Test gaps — **accepted**
Concurrent requests for one column (one gets the unique-index refusal; its reservation rolls back with it, so no
number is consumed); the CSV fixture reader runs without Shiny. The released-lot picker test is moot (F7).

---

## QC lab / regulatory review (R1-R28)

### R1. (blocker) The approver can be anyone's name, and "Save and issue" approves in the same click — **accepted**
**Disposition** (spec 5.5, 6.7, 6.11):
* A database register `signatory(login, display_name, title)` binds Windows logins to printed names. The approver is
  always the signed-in login; the printed name comes from the register and cannot be typed. "Approver name on this
  PC" is removed from Settings.
* Certificates are first **requested** (`cert_request`, status `pending`, number reserved), then **approved** by a
  separate action (an approval queue). Only approval creates the document and the PDF; pending certificates can be
  previewed (watermarked) but not downloaded or exported. "Save and issue" becomes "Save and request certificates".
* The approval prints the approver and the approval time. Self-approval (approver = requester or analyst login) is
  allowed by default and recorded; `meta.cert_four_eyes = 1` forbids it, and it is always forbidden when the
  request carries a deviation (R10).
* The weakness that remains before Phase 4 (anyone can edit the signatory register, with a logged reason; Windows
  login is the only authentication) is stated in the help and in `inst/validation/certificates.md`.
Using a `pending_approval` document status was considered and not used: `document.issued_at` is NOT NULL and a
document is immutable once written, so the pending stage lives in its own table.

### R2. (blocker) Serials can be assigned to the wrong files silently — **accepted**
Files are ordered by injection time, else by a natural sort of the name; every source (pasted, Sample ID, Sample
Name, file name) is resolved and shown side by side; two non-empty disagreeing sources give the blocking flag
`serial_conflict`, which blocks *Next* until the row is chosen by hand with a reason; a pasted list whose length
differs from the number of test files is refused; all candidates are stored (`batch_item.serial_candidates`).
Pasted back pressure follows the same rule (keyed by serial, or exactly one value per test row).

### R3. (blocker) Review flags do not stop automatic issue — **accepted**
Flags are split into **blocking** and **informational** (spec 4.3 has the table). Every blocking flag needs a
per-row acknowledgement with a reason (`batch_item.acks`, `evaluation.acks` or `cert_request.acks`) before a
certificate can be requested; bulk requests skip unacknowledged rows and list them. `pick` defaults to `flag` in
the schema, and the approval check warns for any peak named by a release spec whose `pick` is not `flag`.

### R4. (blocker) Replicates can be "tested into compliance" — **accepted**
(a) A manual group must include every current analysis of that column under that version that is not in a valid
group, or the ones left out are invalidated with a reason in the same transaction. (b) `lcqc_file_meta()` reads
sequence/vial/injection numbers where the format has them, and gaps give the blocking flag `injection_gap`; a group
size different from `replicates` is blocking (`replicates_n`). (c) Identical raw SHA-256 values inside one batch are
refused; identical injection times give the blocking flag `same_injection`.

### R5. (major) `rsdmax` is applied where the pharmacopoeia does not apply it — **accepted**
The formula was confirmed by the reviewer (0.41 … 1.27; JP 0.88/0.72/0.47). The DDL now allows `rsdmax` and
`jp_reduced` only on `rsd_area` and `rsd_height` with `decimals = 2` (CHECK); `rsd_height` needs a recorded
"quantified by height" confirmation. The method editor states that the rule is meant for assay system suitability;
the certificate prints "harmonised %RSDmax, B = x" only when the template enables it, else "%RSD area ≤ 0.85".
n > 6 is no longer a dead end: the limit for n = 6 is applied (conservative) with a note. WP1 must cite clause and
edition in `formula_specification.md`, check that the JP reduced-n table is still in the current JP (drop
`jp_reduced` if not), and cite the edition for the "five injections up to 2.0 %, six above" hint (USP <621>, System
suitability) or drop it.

### R6. (major) Asymmetry labels clash with Ph. Eur. — **accepted**
Certificates and the method editor print "Symmetry factor, 5 % height (USP T, Ph. Eur. As)" and "Asymmetry factor
b/a, 10 % height", never a bare "As" or "Tf", with a footnote giving the formulas. The 2026-12-22 decision (both
metrics, each labelled by height, one per method) is kept. The app's existing tab-7 labels are not changed in 1.4.0.

### R7. (major) ISO/IEC 17025 7.8 content is missing — **accepted**
Every page's footer carries number, revision and "page x of y"; a default, editable statement block gives the
decision rule ("results rounded to the digits of the limit and compared directly; simple acceptance, no guard
band") and "the results relate only to the column identified" (spec 5.1).

### R8. (major) An `incomplete` evaluation cannot be completed — **accepted** (with F20)
New `evaluation` table: every evaluation of an analysis or group is numbered and kept; identification and spec rows
hang off it; the latest is current (trigger `analysis_eval_forward`). Two recorded corrections re-evaluate without
counting as a processing deviation, each with a reason and an event: *Amend run value* (back pressure and other
per-run values) and *Resolve identification* (choose a candidate peak, flag `resolved`). The payload lists the
evaluation's cause and reason; they are never treated as `method_match = 0`.

### R9. (major) A failed column can ship after a click-through — **accepted**
An override from fail to pass needs a **concession** (`concession` table: reference, reason, approved by a
signatory login other than the one who overrode) before the column can ship, whatever the line policy (spec 5.9).
Certificates still need an automatic pass. `cert_policy` NULL now means `require` for a line with a column template
and `none` otherwise (Q4).

### R10. (major) Processing deviations are signed off by the analyst alone — **accepted**
`method_match = 0` needs a deviation reference and reason in the request, and the approval must come from a
different signatory login. The template chooses whether "Deviation ref. DV-xxx" is printed or nothing; "Processed
with adjusted settings" is gone. Phase 4's "forbid" switch stays.

### R11. (major) Templates and lot release limits are uncontrolled — **accepted**
Templates are versioned (`cert_template` + `cert_template_version`, draft/approved/retired, approved frozen by
trigger, only approved versions issue). Lot items moved to `lot_spec_version` per product line, also versioned and
frozen. The footer prints the template version next to the form number.

### R12. (major) Lot certificates never notice when their basis changes — **accepted**
Lot certificates link every basis column (`subject`) and its deciding analysis (new link role `basis`); the payload
freezes the property values with `source_ref` and `tested_on` (new `lot_property` columns, printed);
`lot_property_history` (filled by trigger) makes any later change count in `v_certificate_basis`.

### R13. (major) Lot statistics are biased and can mix methods — **accepted**
Default basis: all tested columns; the certificate always prints n tested / passed / failed. Statistics are per
method version; mixing versions is refused unless the lot specification lists them as equivalent; peaks match by
`lineage_uid`. `lot_spec_version.min_columns` (default 3, Q8). New columns after issue give an informational notice
only.

### R14. (major) A second language counts as a reissue — **accepted**
The payload is language-neutral (it holds the template's text and the labels for every language); each language is a
**rendition** (`certificate_file(document_id, lang, sha256)`) of the same number and revision. A rendition can be
added later without a reissue (event `render`); verification accepts any rendition.

### R15. (major) Instrument qualification is neither checked nor printed — **accepted**
Confirmed: `instrument` has no qualification fields (`db_schema.R:217-228`). New `qualified_until` and
`qualification_ref`. Rules: instrument qualified on the injection date, test mix not expired on the injection
date; each is a refusal unless handled as a deviation (R10). An instrument with no `qualified_until` gives a warning
by default (`meta.require_qualification = 1` makes it a refusal). The instrument and its qualification reference
are printed.

### R16. (major) Extra and split peaks pass unnoticed — **accepted, partly**
Target Peaks mode is no longer suggested; approving a version with release specs in Target mode needs a recorded
confirmation. New blocking flag `unassigned_peak` (a detected peak above `unassigned_max_pct`, default 0.5 % of total
area, that no window claimed). `n_peaks` and `pv` specs are offered in the method template. A "no shoulder" spec is
**not** added: LCQC has no validated shoulder detector, and p/v plus `n_peaks` and `unassigned_peak` cover the
cases named.

### R17. (major) `rt_dev_ref` depends on a setting outside the approved method — **accepted**
`method_version.reference_analysis_id` is frozen with the version and is the basis of `rt_dev_ref`; approval
requires it when such a spec exists. The product's reference is still used for the (non-judged) overlay figure.

### R18. (major) One test method per certificate — **partly accepted**
The schema reserves `certificate_test(document_id, seq, method_version_id, analysis_id | group_id, eval_id)` and the
payload has `tests: [...]`; 1.4.0 writes one test. A product-line "test plan" with several methods is deferred to
1.4.x/Phase 6 without a migration.

### R19. (major) The Russian wording is wrong for the market — **accepted**
Default RU terms: "Паспорт хроматографической колонки" (column), "Паспорт качества партии сорбента" (lot),
"Соответствует / Не соответствует". The native-speaker QC review (WP6) confirms them; they are template-editable.
Number formats per language (F14).

### R20. (minor) Rounding and parsing are inconsistent — **accepted**
The peak table uses the spec's decimals wherever a spec exists for that metric and peak. `lcqc_spec_parse()` refuses
a comma followed by exactly three digits ("1,500") with reason `ambiguous_comma`; the editor asks.

### R21. (minor) The year counter uses UTC — **accepted**
`meta.company_tz` (set by the migration's R step to the PC's `Sys.timezone()`, editable) decides the counter period
and the printed dates.

### R22. (minor) "(instrument PC time)" on a customer document — **accepted**
Date only; the time-zone detail stays in the record.

### R23. (minor) Shipped and returned columns — **accepted**
Re-certifying a shipped or returned column needs a reason; the template can print "Re-test after return". The Void
dialog for a shipped column lists its shipment and order reference and records "customer notified (date, how)".

### R24. (minor) Three words for one state — **accepted**
One term: "Incomplete" / "Не завершено" / "Eksik", everywhere. The certificate dialogs get a one-line guide:
Reissue (typo, template), Void (wrong column, wrong data), Retest (new injection); a language is a rendition.

### R25. (minor) Content customers ask for — **accepted**
`product.usp_class`; an optional lot block (%C, surface area, endcapping text from the product phase); pressure
unit (bar/psi/MPa) and "system pressure subtracted" in the conditions; N per column and per metre together
(`plates_per = 'both'`); the t0 marker named in the k header; an optional order-reference token printed only when
known at issue (shipping never triggers a reissue).

### R26. (minor) Batch consistency checks — **accepted**
Flags `instrument_mismatch` (blocking), `method_not_linked` (blocking: the version is not the product's method),
`mixed_acq_method` (informational, when the format gives the acquisition method); pasted back pressure aligned as
in R2.

### R27. (minor) The PDF itself is unsigned — **accepted**
Footer: "Electronically generated; verify with code XXXX-XXXX-XX". The help and `certificates.md` say that
*Verify a certificate PDF* reports "not the issued copy" for any re-saved or stamped file and that the code is the
main check.

### R28. (minor) Retests are not reviewed — **accepted**
New `analysis.retest_reason` (codes: `instrument_fault`, `equilibration`, `injection_error`, `oos_investigation`,
`other`), required with `retest_of` from 1.4.0. The batch review and the request dialog show the retest count and
the original result. Retest rates per lot are available to Phase 6.

---

## Corrections to the reviews

* F5: the first option ("engine writes the `sync`/`state` shape") is not cheap; see the disposition.
* F11: `db_bg_task(progress = FALSE)` exists, but only suppresses the modal; the finding stands.
* F26: `.lcqc_raw_file_metadata()` takes an archive entry, not a file path; a small wrapper is needed.
* F14 vs R19: the reviews disagree on number formats; the spec follows R19 (per language), with one rule for
  bilingual renditions.

## What changed most (summary)

1. **Two-step release with bound identities** (R1, R9, R10): requests and approvals, a signatory register, four-eyes
   for deviations and concessions.
2. **Blocking flags and acknowledgements** (R2, R3, R4, R16, R26): a certificate cannot be requested over an
   unexplained ambiguity, serial conflict, injection gap or unassigned peak.
3. **Numbered evaluations** (R8, F20, F16): corrections re-evaluate on the record, hashed for Phase 4.
4. **Engine without the tab refactor; lazy opening of batch files** (F3, F4, F5, F11, F12): the riskiest work leaves
   the critical path; the size estimate is honest (13-15 sessions) with a recommended split.
5. **Controlled templates and lot specifications, renditions, basis checks** (R11-R14, F6, F7, F23): versions frozen
   on approval, languages without reissue, every basis change detected.

**Totals:** feasibility 30 (blocker 1, major 16, minor 13): 26 accepted, 3 partly accepted, 1 accepted in merged
form; regulatory 28 (blocker 4, major 15, minor 9): 26 accepted, 2 partly accepted. No finding was rejected
outright; three sub-proposals were (F5 option 1, R16 "no shoulder" spec, F28 Letter geometry in 1.4.0).
