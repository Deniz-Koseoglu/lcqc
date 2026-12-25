# LCQC certificate specification: column test certificates

LCQC version 1.4.0 (development). This document states what a column test certificate is in LCQC, how it is requested,
approved, numbered, issued, corrected and verified, its limits (no electronic signatures), and the tests that verify
each point. The design is `design/phase3_certificates_spec.md`, sections 1.2-1.5 and 5.

LCQC is for column quality control only, for any column manufacturer. It ships placeholder templates only: no company
name, logo, address or branding of anyone. Each manufacturer completes its own template and approves it.

## 1. What a certificate is

A certificate is a document of kind `column_certificate` with:

* a **number** (for example `CC-2027-00012`) and a **revision** (0, then 1, 2, ... for reissues);
* a **payload**: the canonical JSON (keys sorted, all digits) of everything any rendition prints, stored in
  `certificate.payload_json`, frozen by database triggers, with its SHA-256 (`payload_sha256`);
* a **verification code**: the first 10 hexadecimal digits of `payload_sha256`, printed as `XXXX-XXXX-XX` (12 digits,
  `XXXX-XXXX-XXXX`, when 10 would clash with another certificate);
* one or more **renditions** (`certificate_file`): a PDF per language (`en`, `ru`, `tr`, or a pair such as `en+ru`),
  each drawn from the same payload and archived by its SHA-256. Another language later is a further rendition of the
  same certificate, not a reissue.

The payload is language-neutral: names, labels and statements are stored for every language, numbers as values with
their printed form (decimal point; the decimal comma of Russian and Turkish is applied only when drawing). It holds the
column and its product and lot, the test conditions, the method version, the basis analyses (uids, record hashes, file
hashes), the evaluation (uid, number, results hash), the named peaks with their values, the specifications **as
applied** with their results, the verdict, the release (analyst, requester, approver's login, registered name and title,
approval time), a deviation reference when there is one, the lookup URL template and its values, the template version
with its layout, and the labels used.

The payload never holds:

* the hand edits of peaks (the peak editor's edit log lives in the analysis file; the payload is built from database
  rows only);
* the cause or the reason of the evaluation: a test evaluated against a one-off specification is marked inside LCQC
  only (badge, filter, history), nobody is notified, and the certificate prints the limits actually applied;
* a pass word beside a value outside its printed limit (section 4).

## 2. Request and approval

A certificate is **requested** (`lcqc_db_certificate_request()`) and then **approved**
(`lcqc_db_certificate_approve()`) by a registered signatory. The same rules (`.lcqc_cert_rules()`) run for the dry run,
at request and again at approval:

| Rule | Refusal codes |
| --- | --- |
| basis | the basis is the column's deciding test (or a given analysis or replicate group of it), current: `basis_missing`, `basis_other_column`, `basis_invalidated`, `basis_reprocessed`, `group_invalid`; at approval also `basis_changed` (the evaluation or analyses differ from those of the request) |
| verdict | an automatic pass against the specification actually applied: `no_evaluation`, `verdict_source` (a verdict set by hand or overridden), `not_passed`, `incomplete`, `verdict_not_pass`, `newer_test` |
| flags | every blocking review flag acknowledged with a reason (at save, in a batch review, or in the request): `unacknowledged`; with `cert_four_eyes` on, hand peak edits that turned an automatic fail into a pass must be acknowledged by a login other than the one that made them (`four_eyes_edit`) |
| column | not scrapped or void (`column_status`); a blocked lot and a shipped or returned column need a reason (`lot_blocked`, `shipped_reason`) |
| method | the settings of the method version the evaluation names (a test recorded with another version, or saved by LCQC 1.3.0 without one, matches when its settings are that version's), or a deviation with a reference and a reason: `no_method_version`, `method_mismatch`, `deviation_incomplete` |
| materials | the test mix in date on the test date (`test_mix_expired`, unless a deviation); instrument qualification only when `require_qualification` is on (decision Q10: off by default) |
| template | an approved template version resolves (method version's, else the product line's, else the default) and allows the languages: `no_template`, `template_invalid`, `lang_unknown`, `lang_not_allowed`, `no_langs`; at approval, the template version of the request is still the one that resolves (`template_changed`); the lookup URL with its values fits the QR code, at most 213 bytes (`lookup_too_long`) |
| unique | no other issued certificate and no other pending request for the column: `already_issued`, `already_requested`; a reissue needs the certificate it supersedes issued: `not_issued` |
| specs | the firm rule of section 4: `conform_mismatch` |

**Approval rules.** The approving login (the Windows login of the database actor) must be an active signatory
(`not_signatory`). When `cert_four_eyes` is on, it must differ from the requester and from the logins that saved the
basis analyses (`four_eyes`). It is **off by default** (decision Q2: "A second person is not required"): the requester
may approve, also with a deviation, and the certificate records it (`certificate.self_approved = 1`: the approver
requested the certificate or saved a test it rests on; printed nowhere). The approval rules are checked again inside
the transaction that issues the certificate: a signatory retired, four eyes switched on, or the signatory's printed
name or title changed while the renditions were drawn refuses the approval (`not_signatory`, `four_eyes`,
`approval_changed`), and the request stays pending.

**Issue.** Approval builds the payload (issue time = approval time), hashes it, draws every requested language,
archives the PDFs, and writes in one transaction the document, the certificate, its test, its renditions, the links to
the basis analyses, the use of the number, the request's approval and the events `approve` and `issue`. A failure while
drawing, archiving or writing leaves the request pending with its number; nothing is written, and the approval can be
repeated.

**Reject, withdraw.** A pending request is rejected (by a signatory: `not_signatory` otherwise) or withdrawn (by the
requester or a signatory: `not_own_request` otherwise) with a reason; its number
lapses in the same transaction (a reissue's number stays used by the earlier revision).

**Reissue, void.** A reissue (`lcqc_db_certificate_reissue()`) is a request for the same number with revision + 1, built
from the current basis and template, approved like any request; its approval marks the earlier revision `superseded`.
A void (`lcqc_db_certificate_void()`) marks a certificate that must not exist; the number stays used. A shipped
column's shipments and the customer notification are recorded in the void event.

## 3. Numbering

* Formats are database-wide (`cert_format_column`, default `CC-{YYYY}-{#####}`; `cert_format_lot`, default
  `LC-{YYYY}-{####}`; decision Q1), with `{YYYY}`, `{YY}` and one counter `{#...}`. A format with a year restarts each
  calendar year **in the company time zone** (`company_tz`).
* A number is reserved inside the request's write transaction (`BEGIN IMMEDIATE`, `MAX(seq) + 1` per kind and
  period), used at approval, or lapsed with a reason when the request is rejected or withdrawn (or by
  `lcqc_db_cert_lapse()` for a number left without a request).
* Column and lot certificates use different formats (`number_formats_same`), and a number of either kind is never
  reserved again (`number_used`).
* Every number is on a certificate, on a pending request, or lapsed with a reason; numbers are never reused; changing a
  format renumbers nothing. The database check reports any other state as an error.

## 4. The decision rule and the firm rule

Results are rounded half up to the number of digits of the limit and compared directly with it (simple acceptance, no
guard band, ISO/IEC 17025 7.8.6); the certificate states this rule. Before a certificate is requested and again before
it is issued, every specification row that would print a pass word is checked **as printed**: its printed value must lie
inside the printed limits (inclusive or exclusive as specified). A row that does not is refused (`conform_mismatch`); a
certificate never prints "Conforms" beside a value outside its printed limit. One function judges this for the
request, the approval and the drawing alike (the value and the limits rounded half up to the printed decimals), and an
exclusive limit with more decimals than are printed cannot be saved (it would print as another limit). Operators may change a specification on
the fly (a one-off specification or a new method version); there are no concessions.

## 5. Shipping

A column ships only with an issued certificate whose basis still matches the record (decision Q4): `lcqc_db_ship()`
refuses `no_certificate`, `certificate_review` (an analysis behind the certificate was invalidated, re-processed or
given another verdict, its evaluation was replaced after issue (run values amended, a one-off specification, a
re-evaluation), or a later test decides the column: `v_certificate_basis`) and `no_template` (no approved
certificate template at all). There is no per-line policy and no way to ship anyway.

## 6. Verification

* By number or code: `lcqc_db_certificate_verify(db, text = )` finds the certificate and re-hashes its stored payload
  (`altered_record` when it no longer matches). A certificate that is no longer valid is reported as `superseded` or
  `void`, never as `genuine`; so is a file that is a rendition of one.
* By file: `lcqc_db_certificate_verify(db, file = )` hashes a PDF and compares it with every rendition: `genuine`
  (with the language), `not_issued_copy` (the file names a certificate of this database but is not an issued copy:
  re-saved, stamped or altered; check it by the code) or `unknown`.
* The verification code is the main check: it identifies what was certified whatever the file.
* The lookup URL of the template (tokens `{serial}`, `{part_number}`, `{lot}`, `{number}`, `{revision}`, `{verify}`,
  `{uid}`, URL-encoded) is printed as text and as a QR code (pure-R encoder, `R/qr.R`); LCQC hosts nothing.
  `lcqc_db_certificate_export()` copies the renditions and an `index.csv` for upload to the manufacturer's site.

## 7. Templates

A template has versions: draft (editable, each edit logged with the old and new layout) -> approved (frozen by trigger;
approving retires the previous approved version) -> retired. The layout is a flow of full- and half-width blocks
(`lcqc_template_validate()`); A4 only in 1.4.0. A layout with errors cannot be approved; placeholder company data must
be replaced or explicitly confirmed. Logos and images are PNG or JPEG (SVG and PDF refused), scaled to at most 800 px
and archived by SHA-256. Templates move between databases as `.lcqctemplate` files (JSON with images embedded and its
SHA-256; a changed file is refused).

LCQC ships three starting layouts as files in `inst/templates/` (`lcqc-compact`, `lcqc-detailed`, `lcqc-bilingual`
`.lcqctemplate`), also given by `lcqc_template_layout()`. They hold placeholders only: "Company name", "Street and
number", "Postcode, City, Country", `www.example.com`, `qc@example.com`, a telephone number of zeros and a dashed logo
box; no form number and no lookup URL.

## 7a. Drawing

* **One drawing code.** `R/cert_pdf.R` lays out the template's blocks top to bottom (full width, or two consecutive
  half-width blocks side by side) and draws them with grid. The same functions draw the PDF of a certificate
  (`lcqc_certificate_pdf()`, cairo PDF with embedded Arial), the template editor's preview image (`lcqc_cert_preview()`,
  a PNG of one page with the position of every block) and the text dump of the deep database check
  (`.cert_draw(dump = TRUE)`: every string placed, page by page and block by block). What the preview shows is what
  prints.
* **Pages.** A4 only in 1.4.0 (Letter is refused until 1.4.1). A block that does not fit moves to the next page; the
  peak, specification and text tables split between rows with their heading ("(continued)") and column header repeated
  and never leave a single last row alone; `keep_with_next` keeps a block with the start of the next one; a
  `page_break` block starts a new page; the header block is repeated on every page when `page.header_repeat` is on.
  The footer of every page carries the number and revision, "page x of y", the form number and template version, the
  verification line, a deviation reference when the template prints it, the lookup URL and the software, analysis
  and record line. A preview carries "PREVIEW - NOT A CERTIFICATE" across every page and no number, approver or code.
* **Languages.** English, Russian, Turkish, or a pair (`en+ru`, `en+tr`, `ru+en`, `tr+en`): the labels of a pair are
  printed "Serial number / ..." on one line, or a line per language when that does not fit; numbers follow the first
  language (decimal point in English, decimal comma in Russian and Turkish, thousands grouped by a thin space); dates are
  ISO in English and DD.MM.YYYY in Russian and Turkish; the approval time is in the company time zone with its offset.
  The certificate is a "pasport" in every Russian text (column: "Pasport khromatograficheskoy kolonki"; lot: "Pasport
  partii kolonok"; the preview mark and the lot report say "not a pasport") and a "sertifika" in Turkish ("Kolon Test
  Sertifikasi", "Kolon Lotu Sertifikasi"); an injection is "vvod" in Russian, a lot is "lot" in Turkish and the
  Release section is "Serbest birakma" (the user's term decisions of 2026-12-25, design/phase3_certificates_spec.md
  section 8; the native read is check 1 of manual_checks_1.4.0.md).
  Long words are wrapped over lines, never cut; tables shrink their font in 0.5 pt steps down to 6.5 pt before wrapping.
* **The firm rule.** A specification row is printed "Conforms" only when its printed result lies inside its printed
  limits (both rounded half up to the row's decimals, inclusive or exclusive as specified) and the printed result is the
  value so rounded. Otherwise drawing is refused (class `lcqc_cert_render`, code `conform_mismatch`) and the approval
  leaves the request pending; a preview shows such a row as "Does not conform".
* **Never printed.** Hand edits of peaks (the payload holds no edit log, and the chromatogram is drawn from the signal
  and the named peaks' retention times alone), the evaluation's cause and reason (a one-off specification is marked
  inside LCQC only), and whether the approver approved their own request.
* **QR code.** The lookup URL, filled in and URL-encoded, is drawn as a QR code (byte mode, level M; `R/qr.R`) with the
  URL and the verification code as text beside it, and printed in the footer. Without a URL template there is no QR
  code.

## 7b. In the app

The app shows the package's rules and results; it decides nothing itself. Every write goes through the functions of
section 2, which check again, so a dialog that is out of date cannot issue anything the rules refuse.

* **Request** (column card, Analyses page, Save dialog, batch review): a dry run (`lcqc_db_certificate_check()`) shows
  every rule as ok, warning or refused with its reason; blocking flags not acknowledged yet get a reason box (for hand
  peak edits pre-filled with the reason given at Apply, and with the verdict the test would have without the edits);
  a deviation reference and reason when a deviation rule appears; a reason for a shipped or returned column or a
  blocked lot; *Preview* (un-numbered, watermarked); *Send the request*. A refusal shows the refusing rules and writes
  nothing. **Bulk request** (Columns page) checks each listed column that passed without a certificate and requests the
  ones that pass, listing the others with their reasons. The Save dialog offers *Request a certificate after saving*
  only when the rules would pass, else greyed with the reasons; a refusal after saving is reported and nothing is
  requested.
* **Approvals page and Approve**: the pending requests, filtered by batch, lot and product; the tab's count is shown to
  active signatories only. *Approve* is offered to active signatories only and shows per request the automatic
  verdict, the flags with their acknowledgements and detail, any deviation, the specification results and whether
  the approval would be a self-approval (or is blocked by `cert_four_eyes`). The approval runs as a background job
  through `lcqc_db_certificate_approve()`; the result lists each request as issued (number, verification code) or
  refused with its rule (the request stays pending). *Download* writes the issued renditions with `index.csv` into a
  zip. *Reject* and *Withdraw* need a reason; *Withdraw and request again* is offered for a request whose basis or
  template changed.
* **Reissue, Void, Add language** (column card, issued certificates only): the guide line of section 2 on top; a
  reason; for a void of a shipped column its shipments and "customer notified (date and how)"; Add language offers
  the template's allowed languages not yet drawn and needs no approval.
* **Template editor** (Products > Certificate templates): edits a draft only; the preview is drawn by the same code as
  the certificate (marked as a preview, never numbered); a layout with errors cannot be approved, and a layout that
  still holds the placeholder company data needs an explicit confirmation; approved versions are read-only
  (*New version*); import and export of `.lcqctemplate` files. **Certificates card** (Settings): number formats with
  the next number, time zone, `cert_four_eyes` and `require_qualification` (both off by default), the default template,
  the signatory register and lapsing a reserved number, each change with a reason.
* **Verification**: the search box finds a certificate by number or verification code and opens the column's card
  with it marked; *Verify a certificate PDF* (Trace page) checks a file and/or a number or code with
  `lcqc_db_certificate_verify()` and shows genuine, found, not the issued copy, superseded, void, unknown or altered
  record. The trace of a column or lot lists its certificates (superseded and void struck through), requests and
  evaluations.
* A database not upgraded to the 1.4.0 schema shows an upgrade note instead of these screens, and the dialogs refuse.

## 8. Limits

* Identity is the Windows login only; there is no re-authentication at approval.
* The signatory register is editable by anyone with database write access; every change is logged with the login and a
  required reason and appears in the history.
* The approval is not an electronic signature in the sense of 21 CFR Part 11 / EU GMP Annex 11: LCQC has no personal
  accounts and no re-authentication. The optional switches `cert_four_eyes` (always a second person) and
  `require_qualification` (instrument qualification) are off by default.

## 9. Verification by tests

| What | Test |
| --- | --- |
| Number formats, yearly restart in the company time zone across New Year (UTC+3), settings | `tests/testthat/test-db-cert.R` |
| Every refusal code of the rules and approval rules; self-approval and four eyes | `test-db-cert.R` |
| Approval writes; a failed draw leaves the request pending with its number; reject and withdraw lapse | `test-db-cert.R` |
| Reissue, void, further renditions, verification (genuine, not the issued copy, unknown, altered record), export | `test-db-cert.R` |
| Ship gate; basis changed after invalidation, re-processing and retest; one-off specification; replicate groups | `test-db-cert.R` |
| The firm rule (as printed, inclusive and exclusive limits) | `test-db-cert.R` |
| Two processes requesting at once: one request per column, consecutive numbers, no gap | `test-db-cert.R` |
| Templates: validation codes, versions, freeze, logos and images, `.lcqctemplate` files | `test-db-cert.R` |
| The QR encoder against ISO/IEC 18004 | `tests/testthat/test-qr.R` |
| Drawing: every block type, half-width rows, page breaks, tables split with repeated headings, keep_with_next, header on every page | `tests/testthat/test-cert-pdf.R` |
| Drawing: the compact layout on one page in EN, RU and TR; labels and number formats in EN, RU, TR and pairs; long words wrapped, never cut | `test-cert-pdf.R` |
| Drawing: fonts embedded, RU/TR text extracted from the PDF, number on every page, decimal comma | `test-cert-pdf.R` |
| Drawing: never "Conforms" beside a value outside its printed limit; nothing of the peak editor; no self-approval, cause or reason | `test-cert-pdf.R` |
| Drawing: no company names in the shipped layouts; the QR code's modules in the PDF are those of the lookup URL | `test-cert-pdf.R` |
| Drawing: preview image and block positions; text dump reproducible from the stored payload; an issued certificate redrawn by the deep check | `test-cert-pdf.R` |
| Reviews of WP4: the method version the certificate names; the template version of the request; one judge of the firm rule and exclusive limits off the printed decimals refused; the approval rules again in the write; review after an evaluation is replaced; superseded and void in verification; distinct number formats; the lookup URL's length; the deep check against the archived renditions | `test-db-cert.R` |
| Reviews of WP4: peak labels never overlap and stay in the frame; QR modules at least 0.33 mm, version 10 at most; footer verification line at 7 pt; empty peak-table columns left out; a note takes its table's last rows along; cairo required | `test-cert-pdf.R` |
| Reviews of WP4: the encoder refuses an empty text, fractions and bad levels; whole symbols identical to zxing-cpp's; ABCDE123 1-H codewords | `test-qr.R` |
| Hand peak edits: flags and their detail, the automatic verdict without the edits, four eyes for an edit that turned a fail into a pass (also on a replicate group), acknowledgements of edit flags left out of the payload | `test-db-peak-edits.R` |
| Preview of a request, a column, an unsaved analysis and a draft template: never numbered, no verification code; the unsaved payload equals the saved one | `test-db-cert-preview.R` |
| Request list for the approver (verdicts, flags, acknowledgements, self-approval, four-eyes block), certificate state of columns, next number and lapsed numbers, zip export | `test-db-p3-app-queries.R` |
| Trace: evaluations, requests and certificates in the result, the PDF and the CSV | `test-db-trace-p3.R` |
| App: Request dialog (rules, acknowledgements with the Apply reason, deviation, reason, preview, refusal), bulk request, Approve with background job and zip, self-approval and four-eyes block shown, Reject, Withdraw and request again, Reissue, Void with shipments, Add language, Verify a certificate PDF, Approvals page filters and badge, read-only for non-signatories | `test-shiny-db-cert.R` |
| App: template editor (new, blocks, reorder, undo/redo, preview, save conflict, invalid layout blocks approval, placeholder confirmation, new version, import/export, "LCQC default"); Certificates card (formats, time zone, switches, default template, signatories, lapse) | `test-shiny-db-template.R`, `test-shiny-db-settings-cert.R` |
| App: Save dialog (specification table, preselected verdict, required back pressure, acknowledgements, four eyes greyed, request after saving, applied method version, outbox) | `test-shiny-db-save-p3.R` |
| App: column card certificates and requests, chips and bulk request, ship refused without a certificate or with one to review, search by number and verification code; Trace verify button and certificate sections | `test-shiny-db-pages-cols.R`, `test-shiny-db-pages-analyses.R` |
| App: tab 9 Preview certificate of an unsaved analysis (watermarked, no number, no verification code) | `test-shiny-db-arm.R` |
| App end to end: the lab's day (a lot's batch with a row processed by hand, Approvals by batch and zip; one file from Apply to ship; replicates, a forgotten back pressure and the bulk request; reissue, Russian copy, void, search and Verify); no database; a 1.3.0 database (upgrade prompt, Phase 3 actions refused, Verify hidden) | `test-shiny-p3-scenarios.R` |
| Schema 2: the certificate tables, their triggers (frozen payload, one pending request and one issued certificate per column), partial unique indexes and `v_certificate_basis` | `test-db-schema.R` |
| Upgrade of a 1.3.0 database (`fixtures/db/db-1.3.0.sqlite`): data, record hashes and event chain kept, `company_tz` set; LCQC 1.3.0 then opens it read-only and does not check its records | `test-db-migration.R` |
| A one-off specification: the limits applied are those printed; a pass by hand against the evaluation refused | `test-db-oneoff.R` |
| Certificate words: every code of `lcqc_labels()` (`cert_term`, `cert_section`, `cert_field`, `cert_rule`, ...) in EN, RU and TR, placeholders kept, the fixed terms (certificate, approve, request, rendition, Incomplete, verdict) used the same way in the labels and the app texts | `test-i18n-consistency.R`, `test-shiny-p3-i18n.R` |
| Performance: the Batches and Approvals pages with 500 saved batches and 200 pending requests (heavy, `LCQC_FULL_TESTS`); the other timings of the design's section 9 (processing, batch, save, approval of 20 certificates, one drawing) are measured by `bench/p3_perf_bench.R` (not a test; run by hand) | `test-perf-pages.R` |
| Desktop: the self-test of a bundle (`desktop/app/selftest.R`) builds a schema-2 database in a folder with a non-ASCII name, records an analysis processed by `lcqc_process()`, requests and approves a certificate, draws its PDF and finds it again by its verification code | `LCQC.exe --selftest` (Windows Sandbox: `desktop/sandbox/Test-InSandbox.ps1`) |

What the tests cannot check is listed with its steps in `manual_checks_1.4.0.md` and recorded there before release: the
certificates on paper in Russian and Turkish read by a native speaker who knows column QC, a 20-column batch on the
network share with two clients (one approving while the other saves), the approval with two Windows logins, and the
self-test in Windows Sandbox for an ASCII and a non-ASCII user name.
