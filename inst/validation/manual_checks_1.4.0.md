# LCQC 1.4.0: record of the manual checks before release

The automated tests cannot check what is below: paper, a network share with two PCs, two Windows logins, a clean
Windows, another maker's chromatography software, and the app in a real window. Each check has its steps, the expected
result and blanks to fill in. Record every check before the release is tagged (`desktop/DEVELOPER.md`, release
checklist). Where a check fails, write what was seen and the follow-up (issue or commit) in *Notes*.

Background: `design/phase3_certificates_spec.md` sections 5.10, 9 and 10 (WP6); `design/peak_editor_spec.md` 5.13 (PE5);
`design/phase6_trending_exports_testmixes_spec.md` section 11; `inst/validation/certificates.md`;
`inst/validation/trends_exports_testmixes.md`; `inst/validation/db_network_share.md`.

Use a test database (Database tab, *Create in Documents* on a test PC, or a copy), never the production database.

---

## 1. Russian and Turkish certificates on paper, read by a native speaker who knows column QC

Two readers: one for Russian, one for Turkish. Each reads the printed certificate and the app's texts for their
language and marks every term that a QC person in their country would say differently.

**Steps**
1. Make an approved test method with 4 named peaks and at least 8 specifications (including a %RSD specification),
   an approved template (one of the shipped layouts) and yourself as signatory.
2. Save a test of one column with a pass and request a certificate in Russian, in Turkish, and in English + Russian.
   Approve them on the Approvals page and print the PDFs on paper (A4, 100 %).
3. Make a second column fail one specification, release it with a one-off specification (Save dialog), request and
   approve its certificate in Russian and Turkish and print them.
4. The reader checks on paper: the title, every section heading and field name, the peak and specification tables,
   the decision rule and statement texts, the verdict words, the decimal comma, dates (DD.MM.YYYY), units, the
   verification line and the QR caption.
5. The reader goes through the app in their language: Save dialog, Batches wizard, Approvals page, column card
   (certificates), Trends page, *Export for LIMS...*, *New method from a test mix...*, and the help pages
   `db_cert`, `db_batch`, `db_method`, `db_template`, `db_trends`, `db_export`, `db_testmix`.
6. The reader confirms the terms below (decided by the user on 2026-12-25, applied in the labels, the app texts and
   the help, and enforced by `tests/testthat/test-i18n-consistency.R`) or marks the ones a QC person in their country
   would say differently (write it in *Result*).

**Terms (decided 2026-12-25; the native read stays this manual check)**

| # | Term (EN) | RU (applied) | TR (applied) | Was |
|---|---|---|---|---|
| 1 | Acknowledge / Approve | Подтвердить / Утвердить | Kabul et / Onayla (Kabul et..., İşaretleri kabul et, kabul edildi, kabul edilmedi; "teyit" stays for the method-approval confirmations) | TR used "Onayla" for both |
| 2 | Lot certificate (title) | Паспорт партии колонок (certificate and app) | Kolon Lotu Sertifikası | RU "Сертификат партии колонок" on the certificate; TR "Kolon Partisi Sertifikası" |
| 3 | Certificate section "Release" | Выпуск | Serbest bırakma | TR "Onay" |
| 4 | Lot (certificate words, template editor, Database pages, tab 9 report field) | партия | lot (lot numarası, lotun, lota, lottan) everywhere | TR used "parti" and "lot" |
| 5 | Injection | ввод everywhere (ввод пробы, холостой ввод, повторные вводы, число вводов; injection volume "объём пробы") | enjeksiyon | RU used "инжекция" in the batch wizard and tab 4 |
| 6 | Release test | Выпускное испытание | Serbest bırakma testi | (kept) |
| 7 | Request certificates (several) | Запросить паспорта | Sertifikaları talep et (also *Kaydet ve sertifikaları talep et*) | TR "Sertifika talep et (toplu)" |
| 8 | Not a certificate (watermark, lot report) | Не является паспортом | Sertifika değildir | RU "Не является сертификатом" |
| 9 | Theoretical plates | теоретические тарелки | teorik tabaka | open for the reader: TR "tabaka" (used everywhere) vs "tabak" |
| 10 | Capability, control chart | воспроизводимость процесса, контрольная карта | süreç yeterliliği, kontrol kartı | as Phase 6 spec 6 |

LCQC's own certificate is "паспорт" in every Russian text (certificate, buttons, dialogs, search, verification, help,
refusal texts). "Сертификат" is left only for a supplier's certificate (CoA) of a lot or of the media (*Attach CoA*,
document kinds *Lot certificate (CoA)* and *Media certificate (CoA)*).

**Expected result**: no term marked wrong on the printed certificates; the readers' confirmation of 1-10 written down.

| Language | Date | Reader (name, role) | Result (pass / changes listed) | Notes |
|---|---|---|---|---|
| Russian | | | | |
| Turkish | | | | |

---

## 2. A 20-column batch on the network share with two clients, one approving while the other saves

Uses the network-share test setup of Phase 2 (`db_network_share.md`, level 2: a database on an SMB share, two
Windows PCs A and B with LCQC 1.4.0).

**Steps**
1. On PC A, register a lot with 20 columns and an approved test method; copy 20 test files (one per serial; the
   synthetic files of the test helper or real ones) to a local folder of PC A. Register the logins of A and B as
   signatories.
2. On PC B, have at least 5 certificate requests pending (save and request 5 columns first).
3. On PC A: *Test columns of this lot...*, run the batch, review, then *Save and request certificates*.
4. While PC A is saving, on PC B: Approvals page, select the 5 pending requests and *Approve*.
5. When both finish: on both PCs, check the Batches page (batch saved, 20 columns), the Approvals page (20 new
   requests), the column cards of 3 columns, and run *Settings > Check* (full).
6. Optional: pull the network cable of PC B for 10 s during step 4 and plug it in again.

**Expected result**: both operations finish, or the one that waited says *The database is busy* and succeeds when
repeated; no column saved twice; certificate numbers consecutive with no gap (lapsed numbers listed with reasons
only where a request was rejected or withdrawn); the database check reports no error; the 20-file batch ran in under
90 s from *Run* to review, and the save of 20 columns took under 30 s (write down the times).

| Date | Person | Share (server, path) | Run to review (s) | Save of 20 (s) | Result | Notes |
|---|---|---|---|---|---|---|
| | | | | | | |

---

## 3. Approval with two Windows logins

**Steps**
1. On a PC with two Windows accounts, U1 and U2 (or two PCs), with LCQC 1.4.0 and the same test database.
2. As U1: Database > Settings > Certificates: register U1 as signatory (with a reason); do not register U2.
3. As U2: save a passing test and request its certificate. Then open the Approvals page: the request is listed but
   *Approve* is not offered (U2 is not a signatory).
4. As U1: approve it. Check the certificate: analyst and requester U2, approver U1 with the registered name and title.
5. As U1: save a passing test, request and approve it yourself: allowed and recorded as self-approval (history).
6. Switch on *Always a second person* (reason). As U1: request and try to approve your own request: refused. As U2:
   register U2 as signatory, approve U1's request: allowed. Switch the setting off again.
7. Open the history (Trace) of both certificates: the logins and computer names are those of the real sessions.

**Expected result**: as described in each step; nobody can approve without being a registered signatory; the
printed approver is the registered name of the approving login.

| Date | Person | PC / Windows accounts | Result | Notes |
|---|---|---|---|---|
| | | | | |

---

## 4. Self-test in Windows Sandbox for an ASCII and a non-ASCII user name

Needs the built 1.4.0 desktop bundle (`desktop/DEVELOPER.md`, release checklist steps 3-4) and Windows Sandbox.

**Steps**
1. From the package root: `powershell -ExecutionPolicy Bypass -File desktop\sandbox\Test-InSandbox.ps1 -LocalBuild
   -UserTests`.
2. Open `<out>\sandbox-test\run-<time>\SUMMARY.txt`.
3. Check for the standard (ASCII) user and for every non-ASCII test user (8.3 names on and off): the self-test passed,
   including the 1.4.0 checks (schema-2 database, `lcqc_process()` with the method, certificate request, approval
   and verification, trends and exports, test-mix presets); the smoke test passed; the app window screenshot shows the
   app; uninstall kept the preferences, the outbox and the databases.

**Expected result**: every line of `SUMMARY.txt` passed for both kinds of user name; no `[FAIL]` in the self-test
logs (a `[WARN]` about the mock session is allowed).

| User | Date | Person | Build (version, commit) | Result | Notes |
|---|---|---|---|---|---|
| ASCII (sandbox default) | | | | | |
| Non-ASCII (e.g. Türker Ayan) | | | | | |

---

## 5. One ANDI file imported into a CDS or a LIMS

The ANDI attribute names listed as not confirmed in `trends_exports_testmixes.md` section 5 are checked this way.

**Steps**
1. In tab 9, open a test chromatogram with peak names and *Save chromatogram as ANDI (.cdf)*. From the Analyses page,
   *Export for LIMS...*, ANDI, for two saved analyses (zip).
2. Import one `.cdf` file into the chromatography data system or LIMS a user works with (for example OpenLab,
   Chromeleon, Empower, LabSolutions, or the LIMS's ANDI import).
3. Compare with LCQC: the trace (shape, time axis in minutes, signal range), the peak table (retention times, areas,
   heights), the peak names, the sample name and ID, the injection date and time.
4. Write down any warning the importing program shows and any field it leaves empty.

**Expected result**: the file opens without errors; the trace and the peak table match LCQC's (times within one
sampling interval, areas and heights to float precision); the names and the sample fields are shown.

| Date | Person | Program and version | File | Result | Warnings / empty fields | Notes |
|---|---|---|---|---|---|---|
| | | | | | | |

---

## 6. Checks in the app window (no automated browser tests)

Run the desktop app (or `lcqc::run_app()`) and do each item once, in English and once more in Russian or Turkish.

**Peak editor (PE5)**
1. Load `exlc1.csv` (example data, manual detection), tab 4, *Edit peaks*. Drag a group end; delete a fused peak
   (*Leave as baseline*); merge two peaks (split-peak warning); split the merged peak at its old drop line; add a peak
   by a click and by drawing a baseline; try to add on noise (refused, with S/N); Ctrl+Z and Ctrl+Y; *Apply* with a
   reason.
2. Check: the badge and *Edited* columns, tab 5 on the edited peaks, the tab 9 PDF report without any edit mark; save
   as `.lcqc`, reopen: the edits are restored and shown.
3. Load `exlc3.csv` (Target Peaks): the editor works on the target result and the Target notice is shown.

**Phase 6**
4. Products & methods: *New method from a test mix...* (Tanaka run 1, windows from the loaded chromatogram): the new
   draft opens in the method editor with its named peaks selected.
5. Database > Trends: add a chart of a named peak and one of `k_ratio`; hover over points (serial, lot, analysis,
   value, rules); zoom; *Set limits...*; the PDF trend report.
6. *Export for LIMS...* on the Analyses, Lots and Batches pages: the CSV, JSON and ANDI zip downloads are saved where
   chosen (in a browser: in its Downloads folder) and open (CSV in a spreadsheet program, JSON in a text editor).

**Expected result**: every step works as described, with no error message, in both languages.

| Item | Date | Person | Language(s) | Result | Notes |
|---|---|---|---|---|---|
| Peak editor (1-3) | | | | | |
| New method from a test mix (4) | | | | | |
| Trends hover and limits (5) | | | | | |
| LIMS downloads (6) | | | | | |

---

## Sign-off

| Release | All checks passed (yes / no, with exceptions) | Date | Name |
|---|---|---|---|
| 1.4.0 | | | |
