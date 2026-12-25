# LCQC 1.4.0: performance acceptance

LCQC version 1.4.0 (development, measured 2026-12-25). The targets are those of `design/phase3_certificates_spec.md`
section 9 ("Performance acceptance": developer PC, local disk, one worker, no deconvolution). Every item meets its
target. One cause of slowness was found and fixed (the Approvals page's request list, see "Fix" below).

## PC and method

* **PC**: Intel Core i7-12700K (12 cores, 20 logical processors), 32 GB RAM, Windows 10 Pro 22H2 (10.0.19045), R 4.5.1
  (ucrt). The database and the working folders were on a local NVMe SSD (Samsung SSD 980), the package sources on a
  local hard disk. Other programs were running (the PC is shared): the numbers are typical, not best case.
* **Script**: `bench/p3_perf_bench.R` (not part of the package), run as
  `Rscript bench/p3_perf_bench.R <outdir> repeats=5`. It loads the package with `pkgload::load_all()` (functions not
  byte-compiled ahead; R's JIT compiles them on use, as the first-call numbers show) and its test helpers, one R
  process, no deconvolution. It writes `perf.csv` and `perf.txt` into `<outdir>`, and keeps the database there.
* **Data**: the synthetic test mix of `tests/testthat/helper-p3.R` (`fake_testmix()`: uracil, toluene, naphthalene,
  biphenyl as EMG peaks on a 0-12 min axis, 1201 points, noise sd 0.2; each file shifted by 0.05 % more than the one
  before so that no two files are the same), the test-mix method of `fake_method()` with the batch version of
  `test-db-batch.R` (8 specifications, N >= 9000, S/N filter 10, the actor as signatory), an approved compact column
  template (`lcqc_template_layout("compact")`), a schema-2 database created for the run.
* **What each item times** (wall clock, `proc.time()`):
  * *lcqc_process()*: 10 files processed one after the other against the method definition (after one warm-up file);
    the median.
  * *20-file batch from Run to review*: `lcqc_batch_run()` of a 20-file plan made against the database and the method
    version, plus `lcqc_batch_summary()` (the review table). The plan (before *Run*) is timed apart.
  * *Save of 20 columns*: `lcqc_db_batch_save()` of that batch (records, evaluations, batch items, the batch report).
  * *20 certificates approved*: one `lcqc_db_certificate_approve()` call for the 20 pending requests (EN, one rendition
    each, drawn for real with the chromatogram trace, archived and issued). The 20 requests are timed apart.
  * *One certificate drawn*: `lcqc_certificate_pdf()` of an issued certificate's payload (EN, no trace); and, as the
    app does when a language is added, `lcqc_db_certificate_render()` (RU, with the trace, archived and recorded).
  * *Pages*: the database then gets 499 copies of the saved batch made with SQL (500 saved batches of 20 items each)
    and 200 more columns, each with a passing test-mix analysis (`rec_testmix()`, no engine) and a pending request.
    Each page module runs in a new `shiny::testServer()` session: the time from setting the open database in the
    session (`p3_open()`, as the app does after connecting) until every output of the page has been read once
    (Approvals: `note`, `count`, `actions`, `list`; Batches: `ro_note`, `toolbar`, `filters`, `table`, `folders`).
    The first open in the R process is reported apart (cold); the target is checked on the median of the next 5. A
    page without outputs in the same harness takes 0.000 s, so the times are the pages' own. The tables are DT
    tables with server-side processing: the data frame of all rows is built inside the measured time, while the
    JSON of the first 50 rows goes to the browser on its own request afterwards (not in the number).

## Results

| Item (spec 9) | Target | Measured before the fix | Measured after the fix |
|---|---|---|---|
| `lcqc_process()` median per synthetic test-mix file | < 3 s | 0.34 s (slowest of 10: 2.29 s) | 0.34 s (slowest of 10: 2.25 s) |
| 20-file batch from *Run* to review | < 90 s | 7.9 s (plan 0.45 s before it) | 7.9 s (plan 0.42 s) |
| Save of 20 columns | < 30 s | 2.6 s | 2.5 s |
| 20 certificates approved (EN, one rendition each) | < 60 s | 11.8 s (20 requests: 1.2 s) | 11.7 s (20 requests: 1.2 s) |
| One certificate drawn | < 2 s | 0.34 s (`lcqc_db_certificate_render()`, RU with trace: 0.41 s) | 0.36 s (0.43 s) |
| Approvals page opens, 200 pending requests | < 300 ms | 0.19 s median, 0.40 s first open | 0.13 s median, 0.18 s first open |
| Batches page opens, 500 saved batches | < 300 ms | 0.17 s median, 0.22 s first open | 0.21 s median, 0.22 s first open |
| (`lcqc_db_certificate_requests()`, 200 pending) | - | 0.15-0.18 s | 0.07-0.09 s |
| (`lcqc_db_batches()`, 500 batches) | - | 0.007 s | 0.010 s |

The fix touched only the request list; the other differences between the two columns are run-to-run variation (the
Batches page measured 0.16-0.22 s median over four runs). In WP5 the Approvals page had measured 0.36 s (above the
target); its first open in a session is the case a user meets, and that is now 0.18-0.27 s over three runs.

The slowest of the ten `lcqc_process()` timings is about 2.2 s in every run (which file it is was not examined),
still below the per-file target; the median is what spec 9 sets, and the 20-file batch shows the total.

## Fix

`lcqc_db_certificate_requests()` (the Approvals page's list, `R/db_cert_issue.R`, `.lcqc_cert_requests_basis()`)
compared the current login with each request's requester and with the logins that saved its tests by calling
`tolower(trimws())` on both sides for every row: two regular-expression substitutions per call, about 1600 for 200
requests, two thirds of the query's time (R profiler). The logins are now normalised once for all rows (the
requesters, and the savers of the basis analyses) and compared as before: ignoring letter case and surrounding spaces,
`NA` never equal. The result is unchanged; the query went from 0.15 s to 0.07 s for 200 requests. Tests:
`test-db-p3-app-queries.R` (self-approval through a login written with other letter case and spaces, through the
requester and through the saver of the test, and not for a third login) and `test-shiny-db-cert.R` (the Approvals
page) pass; `test-perf-pages.R` (with `LCQC_FULL_TESTS=true`) builds 500 saved batches and 200 pending requests and
checks that both pages open within 1 s (it allows a slower PC than the target's), printing the times with
`LCQC_BATCH_TIMING=true` (this PC: Approvals 0.17 s median, Batches 0.22 s median).

No other item missed its target, so nothing else was changed.
