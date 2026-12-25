#The Save to database dialog of Phase 3 (WP5 unit U-SAVE; design/phase3_certificates_spec.md 6.5, peak editor spec 6.2
#and 6.4): the specification table, the verdict preselected from the automatic verdict, Incomplete, the override
#reason, back pressure required, acknowledgements (four-eyes), "Change specification..." (one-off and new version),
#the retest reason, "Request a certificate after saving", the edited-peaks line and the flag detail
#(utils/db_flag_detail.R). shiny::testServer only (no browser): the save server runs at the root of a test app whose
#analysis is a real engine file of the synthetic test mix in the app's layout (format 1).

# ---- harness ---------------------------------------------------------------------------------------------------------

#The app's database code with the fields of tabs 8/9 kept in e$fields.
sv_env <- function(env = parent.frame()) {
  e <- db_app_test_env(env)
  e$fields <- new.env()
  e$db_link_get <- function(session, id) e$fields[[id]]
  e$db_link_update <- function(session, id, value) {
    e$fields[[id]] <- value
    invisible(NULL)
  }
  e
}

sv_app <- function(e, cur) {
  function(input, output, session) {
    e$db_app_init(session, i18n = db_test_tr, sync = create_mock_sync())
    e$db_save_server("db_save", create_mock_sync(), list(), input, session, i18n = db_test_tr,
                     snapshot_fun = function() cur$snap)
  }
}

#The test-mix product of p3_app_fixture() whose default method's approved version is pe_version() (rt, k, Rs, bp,
#area %, number of peaks <= 16; the split test mix fails unedited and passes merged).
sv_fixture <- function(env = parent.frame()) {
  db <- local_test_db(env = env)
  x <- p3_app_fixture(db, n = 6)
  x$v <- pe_version(db, x$fm)
  x$def <- lcqc_db_method_definition(db, x$v)
  x$db <- db
  x
}

#An analysis of the synthetic test mix as the app saves it (format 1): processed by the engine against def with the
#edit log 'log' and the peaks 'excluded' (tab 4); bp: the back pressure of tab 9 (NULL: none). '...' to fake_testmix().
#Returns the snapshot list(header, content) the dialog saves.
sv_snap <- function(def, serial, log = NULL, excluded = integer(), bp = 150, ...) {
  f <- fake_testmix(serial, ...)
  run <- lcqc_process(f, fake_settings(), method = def, conditions = if (!is.null(bp)) list(bp = bp) else list(),
                      peak_edits = log)
  content <- lcqc:::.lcqc_run_content(run)
  content$sync$peak_detection$excluded_peaks <- as.integer(excluded)
  #(the app saves the settings it processed with: the method's, so that the method matches)
  content$settings <- fake_settings()
  if (is.null(bp)) content$settings$rpr$tpars_bp <- ""
  content$results_bundle <- lcqc_results_bundle_legacy(content)
  header <- list(format = "lcqc-analysis", format_version = 1L, lcqc_version = "1.4.0", r_version = R.version.string,
                 saved_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"), saved_by = "tester", computer = "TESTPC",
                 files = list(list(name = run$file$name, md5 = run$file$md5)),
                 steps_done = c("infile", "baseline", "peak_detection", "integration", "symmetry", "metrics"))
  structure(list(header = header, content = content), run = run)
}

#Opens the dialog for the column 'serial' (the link's column) with the header button.
sv_open <- function(session, serial) {
  ud <- session$userData
  #(a new chromatogram file: nothing saved or opened from the database yet in this link, as after tab 1 reads a file)
  ud$lcqc_db_link$saved <- NULL
  ud$lcqc_db_link$origin <- NULL
  ud$lcqc_db_link$serial <- serial
  n <- (ud$sv_clicks %||% 0L) + 1L
  ud$sv_clicks <- n
  session$setInputs(db_save_button = n)
  invisible(n)
}
sv_click <- function(session, id) {
  n <- (session$userData$sv_btn[[id]] %||% 0L) + 1L
  session$userData$sv_btn[[id]] <- n
  do.call(session$setInputs, stats::setNames(list(n), paste0("db_save-", id)))
}
sv_html <- function(output, id) paste(as.character(output[[paste0("db_save-", id)]]$html), collapse = "")
#Sets inputs of the "Change specification" table (ids spec_<kind>_<gen>_<row>, gen from the table shown).
sv_spec <- function(session, output, kind, row, values) {
  gen <- sub('.*data-gen="([0-9]+)".*', "\\1", sv_html(output, "spec_edit"))
  do.call(session$setInputs, stats::setNames(values, paste0("db_save-spec_", kind, "_", gen, "_", row)))
}
sv_eval <- function(db, analysis_id) {
  lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT * FROM evaluation WHERE analysis_id = ? ORDER BY eval_id DESC",
                                                 params = list(as.numeric(analysis_id))))
}
sv_row <- function(db, analysis_id) lcqc_db_get(db, "analysis", id = analysis_id)

# ---- the flag detail (utils/db_flag_detail.R) ----------------------------------------------------------------------------

sv_detail_json <- paste0(
  '{"peak_edit":{"automatic":{"failing":[{"limit_lower":{},"limit_upper":16,"metric":"n_peaks","problem":{},',
  '"spec_uid":"u8","value_printed":"17"}],"verdict":"fail"},"by":["TESTDOM\\\\ana"],"counts":{"added":0,"deleted":0,',
  '"joined":0,"merged":1,"moved":0,"separated":0,"split":0},"edited_verdict":"pass","fail_to_pass":true,',
  '"lines":["Peak at 6.12 min merged into the peak at 5.99 min."],"n":2,"peaks":[{"area_share":0.0955,"fate":"merged",',
  '"ht_ratio":0.3352,"into":10,"new":{},"old":11,"possible_split":true,"sn_own":{},"valley_ratio":0.508}],',
  '"reasons":["naphthalene split by the detection"],"with_exclusions":true},',
  '"peaks_excluded":{"n":2,"peaks":[{"area_pct":{},"blocking":false,"claimed":false,"peak_no":3,"rt":1.97},',
  '{"area_pct":0.8,"blocking":true,"claimed":false,"peak_no":7,"rt":7.25}],"unassigned_max_pct":0.5}}')

test_that("db_flag_detail_text(): the lines of peak_edit, peaks_excluded and peaks_excluded_unclaimed in EN and RU", {
  e <- db_app_test_env()
  txt <- e$db_flag_detail_text("peak_edit", sv_detail_json, "en")
  expect_identical(txt[1], "Peaks edited by hand: 2 (merged 1)")
  expect_true("Verdict without the manual edits: Fail" %in% txt)
  expect_true("Not met without the edits: Number of peaks 17 (\u2264 16)" %in% txt)
  expect_true("Verdict with the manual edits: Pass" %in% txt)
  expect_true("The manual edits or the excluded peaks turned a fail into a pass." %in% txt)
  expect_true(any(grepl("^Peak 11: merged into peak 10 \\(9[.][56] % of the peak area, height ratio 0[.]34, valley ratio 0[.]51, possible split peak\\)$", txt)))
  expect_true("\u2022 Peak at 6.12 min merged into the peak at 5.99 min." %in% txt)
  expect_true("Edited by: TESTDOM\\ana" %in% txt)
  expect_true("Reason: naphthalene split by the detection" %in% txt)
  #the parsed list (lcqc_db_record_check()) and the flag's own detail give the same lines
  parsed <- jsonlite::fromJSON(sv_detail_json, simplifyVector = FALSE)
  expect_identical(e$db_flag_detail_text("peak_edit", parsed, "en"), txt)
  expect_identical(e$db_flag_detail_text("peak_edit", parsed$peak_edit, "en"), txt)
  #exclusions: every excluded peak; the blocking flag only the peaks it is about
  x <- e$db_flag_detail_text("peaks_excluded", sv_detail_json, "en")
  expect_identical(x, c("Peaks excluded by hand: 2", "Limit for unassigned peaks: 0.5 %",
                        "Peak 3 (tR 1.97 min): in no method window",
                        "Peak 7 (tR 7.25 min, 0.80 % of the peak area): in no method window, above the limit for unassigned peaks"))
  u <- e$db_flag_detail_text("peaks_excluded_unclaimed", sv_detail_json, "en")
  expect_identical(u[1], "Excluded peaks in no method window above the limit for unassigned peaks (0.5 %): 1")
  expect_length(u, 2L)
  expect_match(u[2], "^Peak 7 ")
  #Russian: words from zz_p3_save.json, labels from lcqc_labels(), decimal comma
  ru <- e$db_flag_detail_text("peak_edit", sv_detail_json, "ru")
  expect_match(ru[1], "^\u0418\u0437\u043c\u0435\u043d\u0435\u043d\u043e \u0432\u0440\u0443\u0447\u043d\u0443\u044e \u043f\u0438\u043a\u043e\u0432: 2 \\(")
  expect_true(any(grepl(paste0("^\u0417\u0430\u043a\u043b\u044e\u0447\u0435\u043d\u0438\u0435 \u0431\u0435\u0437 ",
                               "\u0440\u0443\u0447\u043d\u044b\u0445 \u043f\u0440\u0430\u0432\u043e\u043a: "), ru)))
  expect_true(any(grepl("^\u041f\u0438\u043a 11: .*9,[56] %", ru)))
  expect_false(any(grepl("Verdict|merged into", ru[!startsWith(ru, intToUtf8(0x2022))])))
  expect_identical(e$db_save_tr("tr")("Peak %s"), "Pik %s")
  #not available, other flags, nothing
  na <- list(peak_edit = list(n = 1L, counts = list(moved = 1L), automatic = "not_available", automatic_reason = "deconvolution"))
  expect_identical(e$db_flag_detail_text("peak_edit", na, "en"),
                   c("Peaks edited by hand: 1 (limits moved 1)",
                     "Verdict without the manual edits: not available (the method uses deconvolution)"))
  expect_identical(e$db_flag_detail_text("ambiguous:naphthalene", sv_detail_json, "en"), character(0))
  expect_identical(e$db_flag_detail_text("peak_edit", NA_character_, "en"), character(0))
  expect_identical(e$db_flag_detail_text("peak_edit", NULL, "en"), character(0))
})

# ---- 6.1 "One column, one file" (Save part) and the dialog paths of 6.5 ---------------------------------------------------

test_that("one column, one file: the specification table, the verdict preselected, Save and Request certificate (number shown)", {
  skip_if_no_db()
  e <- sv_env()
  db_test_local()
  x <- sv_fixture()
  cur <- new.env()
  cur$snap <- sv_snap(x$def, "TM-0001")
  shiny::testServer(sv_app(e, cur), {
    alerts <- db_test_alerts(session)
    p3_open(e, session, x$db)
    sv_open(session, "TM-0001")
    res <- sv_html(output, "results")
    #one row per specification applied, with its specification text and the result
    expect_match(res, "Automatic verdict:", fixed = TRUE)
    expect_match(res, "data-verdict=\"pass\"", fixed = TRUE)
    expect_identical(lengths(regmatches(res, gregexpr("<tr data-uid=", res, fixed = TRUE))), nrow(x$def$specs))
    expect_match(res, "naphthalene", fixed = TRUE)
    expect_match(res, lcqc_spec_format(x$def$specs[x$def$specs$metric == "k", ], "en"), fixed = TRUE)
    expect_match(res, "Change specification\u2026", fixed = TRUE)
    expect_false(grepl("Rs (USP)</th>", res, fixed = TRUE))
    #no manual edits: no edited-peaks line; nothing to acknowledge; the request is offered
    expect_identical(sv_html(output, "edits"), "")
    expect_identical(sv_html(output, "acks"), "")
    req <- sv_html(output, "request")
    expect_match(req, "data-ok=\"true\"", fixed = TRUE)
    expect_match(req, "Request a certificate after saving", fixed = TRUE)
    expect_match(req, "Compact column certificate v1", fixed = TRUE)
    #Save (the verdict as preselected): auto pass, and the certificate requested with its number
    sv_click(session, "save")
    last <- session$userData$lcqc_db_last_saved
    expect_false(is.null(last), info = paste(vapply(alerts(), `[[`, "", "text"), collapse = "; "))
    a <- sv_row(x$db, last$analysis_id)
    expect_identical(a$verdict, "pass")
    expect_identical(last$result$verdict_source, "auto")
    expect_identical(last$result$auto_verdict, "pass")
    expect_match(last$request$number, "^CC-")
    expect_match(last$message, paste0("Certificate ", last$request$number, " requested"), fixed = TRUE)
    rq <- lcqc_db_certificate_requests(x$db, status = "pending")
    expect_identical(rq$number, last$request$number)
    expect_length(alerts(), 0L)
  })
})

test_that("Incomplete without back pressure: bp required, verdict undecided, request greyed; bp typed -> pass; FAIL against PASS needs a reason", {
  skip_if_no_db()
  e <- sv_env()
  db_test_local()
  x <- sv_fixture()
  cur <- new.env()
  cur$snap <- sv_snap(x$def, "TM-0002", bp = NULL)
  shiny::testServer(sv_app(e, cur), {
    alerts <- db_test_alerts(session)
    p3_open(e, session, x$db)
    sv_open(session, "TM-0002")
    expect_match(sv_html(output, "results"), "data-verdict=\"incomplete\"", fixed = TRUE)
    expect_match(sv_html(output, "bp"), "Back pressure is required", fixed = TRUE)
    expect_match(sv_html(output, "verdict_note"), "Incomplete: the verdict stays undecided", fixed = TRUE)
    req <- sv_html(output, "request")
    expect_match(req, "data-ok=\"false\"", fixed = TRUE)
    expect_match(req, "The automatic verdict is not a pass.", fixed = TRUE)
    expect_match(req, "disabled", fixed = TRUE)
    sv_click(session, "save")
    expect_null(session$userData$lcqc_db_last_saved)
    expect_match(sv_html(output, "status"), "Back pressure is required", fixed = TRUE)
    #the back pressure typed: evaluated again at once -> pass, preselected
    session$setInputs(`db_save-bp` = 150)
    expect_match(sv_html(output, "results"), "data-verdict=\"pass\"", fixed = TRUE)
    expect_false(grepl("Back pressure is required", sv_html(output, "bp"), fixed = TRUE))
    #FAIL against the automatic PASS: a reason box, and Save refused without the reason
    session$setInputs(`db_save-verdict` = "fail")
    expect_match(sv_html(output, "verdict_note"), "Reason for the FAIL against the automatic PASS", fixed = TRUE)
    expect_match(sv_html(output, "request"), "A FAIL was chosen.", fixed = TRUE)
    sv_click(session, "save")
    expect_match(sv_html(output, "status"), "Give the reason for the FAIL against the automatic PASS.", fixed = TRUE)
    session$setInputs(`db_save-verdict_reason` = "Peak shape poor on inspection")
    sv_click(session, "save")
    last <- session$userData$lcqc_db_last_saved
    expect_false(is.null(last), info = paste(vapply(alerts(), `[[`, "", "text"), collapse = "; "))
    expect_identical(last$result$verdict_source, "override")
    expect_identical(sv_row(x$db, last$analysis_id)$verdict, "fail")
    ev <- sv_eval(x$db, last$analysis_id)
    expect_identical(jsonlite::fromJSON(ev$run_values[1])$bp, 150L)
    expect_null(last$request)
  })
})

test_that("Change specification: re-evaluated at once; PASS against FAIL refused; one-off with a reason; new version", {
  skip_if_no_db()
  e <- sv_env()
  db_test_local()
  x <- sv_fixture()
  cur <- new.env()
  cur$snap <- sv_snap(x$def, "TM-0003")
  np <- which(x$def$specs$metric == "n_peaks")
  rt <- which(x$def$specs$metric == "rt")
  shiny::testServer(sv_app(e, cur), {
    alerts <- db_test_alerts(session)
    p3_open(e, session, x$db)
    sv_open(session, "TM-0003")
    expect_match(sv_html(output, "results"), "data-verdict=\"pass\"", fixed = TRUE)
    sv_click(session, "spec_change")
    ed <- sv_html(output, "spec_edit")
    expect_match(ed, "Use for this column only", fixed = TRUE)
    expect_match(ed, "Save as new specification", fixed = TRUE)
    expect_identical(lengths(regmatches(ed, gregexpr("<tr data-uid=", ed, fixed = TRUE))), nrow(x$def$specs))
    #a limit the rules refuse (lower above upper): the reason, the table as before
    sv_spec(session, output, c("lo", "hi"), rt, list(2, 1))
    expect_match(sv_html(output, "spec_edit"), "lcqc-db-warn-red", fixed = TRUE)
    sv_click(session, "save")
    expect_match(sv_html(output, "status"), "The changed specification is not valid", fixed = TRUE)
    sv_spec(session, output, c("lo", "hi"), rt, list(0.95, 1.05))
    expect_false(grepl("lcqc-db-warn-red", sv_html(output, "spec_edit"), fixed = TRUE))
    #number of peaks <= 3: the test fails at once, the verdict follows
    sv_spec(session, output, "hi", np, list(3))
    res <- sv_html(output, "results")
    expect_match(res, "data-verdict=\"fail\"", fixed = TRUE)
    expect_match(res, "changed specification", fixed = TRUE)
    #a PASS against the automatic FAIL is refused
    session$setInputs(`db_save-verdict` = "pass")
    expect_match(sv_html(output, "verdict_note"), "A PASS against the automatic verdict is not possible", fixed = TRUE)
    sv_click(session, "save")
    expect_match(sv_html(output, "status"), "A PASS against the automatic verdict is not possible", fixed = TRUE)
    #one-off: a reason is needed
    session$setInputs(`db_save-verdict` = "fail")
    sv_click(session, "save")
    expect_match(sv_html(output, "status"), "Give the reason (or the change note)", fixed = TRUE)
    session$setInputs(`db_save-spec_reason` = "customer accepts 3 peaks", `db_save-spec_save` = "one_off")
    sv_click(session, "save")
    last <- session$userData$lcqc_db_last_saved
    expect_false(is.null(last), info = paste(vapply(alerts(), `[[`, "", "text"), collapse = "; "))
    expect_identical(last$result$spec_source, "one_off")
    expect_identical(last$result$auto_verdict, "fail")
    expect_identical(last$result$verdict_source, "auto")
    expect_false(is.na(sv_eval(x$db, last$analysis_id)$spec_json[1]))
    #the next column: the changed set saved as a new method version (later tests use it)
    cur$snap <- sv_snap(x$def, "TM-0004", shift = 0.002)
    sv_open(session, "TM-0004")
    expect_match(sv_html(output, "results"), "data-verdict=\"pass\"", fixed = TRUE)
    sv_click(session, "spec_change")
    #(the rt of uracil is information only already: nothing changed, refused with the database's reason)
    sv_spec(session, output, "use", rt, list("info"))
    session$setInputs(`db_save-spec_save` = "version", `db_save-spec_reason` = "k of naphthalene from 3.5")
    sv_click(session, "save")
    expect_match(sv_html(output, "status"), "nothing to change", fixed = TRUE)
    expect_identical(session$userData$lcqc_db_last_saved$analysis_id, last$analysis_id)
    kk <- which(x$def$specs$metric == "k")
    sv_spec(session, output, "lo", kk, list(3.5))
    sv_click(session, "save")
    last <- session$userData$lcqc_db_last_saved
    expect_false(is.na(last$result$version_no), info = sv_html(output, "status"))
    expect_true(last$result$version_no > as.integer(x$def$version$version_no))
    expect_identical(last$result$spec_source, "version")
  })
})

test_that("edited peaks: the line next to the method, the automatic verdict in the flag detail, peak_edit acknowledged (Apply reason); four-eyes greys it", {
  skip_if_no_db()
  e <- sv_env()
  db_test_local()
  x <- sv_fixture()
  login <- x$db$actor$login
  base <- attr(sv_snap(x$def, "TM-0005", split = TRUE), "run")
  log <- pe_merge_log(base$outputs$detect, by = login, reason = "naphthalene split by the detection")
  cur <- new.env()
  cur$snap <- sv_snap(x$def, "TM-0005", log = log, excluded = 3L, split = TRUE)
  lcqc_db_cert_settings(x$db, list(four_eyes = TRUE), reason = "QA rule")
  shiny::testServer(sv_app(e, cur), {
    alerts <- db_test_alerts(session)
    p3_open(e, session, x$db)
    sv_open(session, "TM-0005")
    ed <- sv_html(output, "edits")
    expect_match(ed, "Peaks edited by hand: 2 (merged 1)", fixed = TRUE)
    expect_match(ed, "Peaks excluded by hand: 1", fixed = TRUE)
    res <- sv_html(output, "results")
    expect_match(res, "data-verdict=\"pass\"", fixed = TRUE)
    expect_match(res, "data-flag=\"peak_edit\"", fixed = TRUE)
    expect_match(res, "Verdict without the manual edits: Fail", fixed = TRUE)
    expect_match(res, "The manual edits or the excluded peaks turned a fail into a pass.", fixed = TRUE)
    #four-eyes on: the editor may not acknowledge peak_edit -> greyed, and no request
    ak <- sv_html(output, "acks")
    expect_match(ak, "disabled", fixed = TRUE)
    expect_match(ak, "lcqc-db-save-four-eyes", fixed = TRUE)
    expect_false(grepl("naphthalene split by the detection</textarea>", ak, fixed = TRUE))
    expect_match(sv_html(output, "request"), "Every blocking flag needs an acknowledgement", fixed = TRUE)
    #four-eyes off: the box holds the Apply reason, which counts as the acknowledgement
    lcqc_db_cert_settings(x$db, list(four_eyes = FALSE), reason = "QA rule off")
    sv_open(session, "TM-0005")
    ak <- sv_html(output, "acks")
    expect_false(grepl("disabled", ak, fixed = TRUE))
    expect_match(ak, "naphthalene split by the detection", fixed = TRUE)
    expect_match(sv_html(output, "request"), "data-ok=\"true\"", fixed = TRUE)
    session$setInputs(`db_save-request` = FALSE)
    sv_click(session, "save")
    last <- session$userData$lcqc_db_last_saved
    expect_false(is.null(last), info = paste(vapply(alerts(), `[[`, "", "text"), collapse = "; "))
    expect_true("peak_edit" %in% unlist(last$result$flags))
    ev <- sv_eval(x$db, last$analysis_id)
    expect_identical(jsonlite::fromJSON(ev$acks[1])$peak_edit, "naphthalene split by the detection")
    expect_identical(as.integer(sv_row(x$db, last$analysis_id)$n_peaks_edited), 2L)
    expect_null(last$request)
  })
})

test_that("retest: its reason code is required; the basis of an issued certificate is warned about first", {
  skip_if_no_db()
  e <- sv_env()
  db_test_local()
  x <- sv_fixture()
  p3_fake_renderer()
  cur <- new.env()
  cur$snap <- sv_snap(x$def, "TM-0006")
  shiny::testServer(sv_app(e, cur), {
    alerts <- db_test_alerts(session)
    p3_open(e, session, x$db)
    sv_open(session, "TM-0006")
    expect_identical(sv_html(output, "retest"), "")
    sv_click(session, "save")
    first <- session$userData$lcqc_db_last_saved
    expect_match(first$request$number, "^CC-")
    lcqc_db_certificate_approve(x$db, first$request$request_id)
    #a new injection of the same column: a retest of the deciding analysis, preselected
    cur$snap <- sv_snap(x$def, "TM-0006", shift = 0.004)
    sv_open(session, "TM-0006")
    rt <- sv_html(output, "retest")
    expect_match(rt, "Retest reason", fixed = TRUE)
    expect_match(rt, lcqc_labels("en", "retest_reason")[["equilibration"]], fixed = TRUE)
    expect_match(sv_html(output, "warnings"), sprintf("A-%06d is the basis of certificate %s", as.integer(first$analysis_id),
                                                      first$request$number), fixed = TRUE)
    session$setInputs(`db_save-request` = FALSE)
    sv_click(session, "save")
    expect_match(sv_html(output, "status"), "Choose why the column was tested again", fixed = TRUE)
    session$setInputs(`db_save-retest_reason` = "equilibration")
    sv_click(session, "save")
    last <- session$userData$lcqc_db_last_saved
    expect_false(identical(last$analysis_id, first$analysis_id), info = paste(vapply(alerts(), `[[`, "", "text"), collapse = "; "))
    a <- sv_row(x$db, last$analysis_id)
    expect_identical(as.numeric(a$retest_of), as.numeric(first$analysis_id))
    expect_identical(a$retest_reason, "equilibration")
  })
})

test_that("without specifications the dialog is that of 1.3.0 plus the edited-peaks line; a 1.3.0 database shows the 1.3.0 dialog", {
  skip_if_no_db()
  e <- sv_env()
  db_test_local()
  x <- sv_fixture()
  base <- attr(sv_snap(x$def, "C18-0001", split = TRUE), "run")
  cur <- new.env()
  cur$snap <- sv_snap(x$def, "C18-0001", log = pe_merge_log(base$outputs$detect), split = TRUE)
  #a registry whose product P-150 has a default method without specifications
  db2 <- local_test_db()
  ids <- db_registry_fixture(db2)
  shiny::testServer(sv_app(e, cur), {
    alerts <- db_test_alerts(session)
    p3_open(e, session, db2)
    sv_open(session, "C18-0001")
    res <- sv_html(output, "results")
    expect_match(res, "Rs (USP)</th>", fixed = TRUE)
    expect_false(grepl("Automatic verdict", res, fixed = TRUE))
    expect_match(sv_html(output, "edits"), "Peaks edited by hand: 2 (merged 1)", fixed = TRUE)
    expect_identical(sv_html(output, "request"), "")
    expect_identical(sv_html(output, "bp"), "")
    expect_identical(sv_html(output, "acks"), "")
    session$setInputs(`db_save-verdict` = "pass")
    sv_click(session, "save")
    last <- session$userData$lcqc_db_last_saved
    expect_false(is.null(last), info = paste(vapply(alerts(), `[[`, "", "text"), collapse = "; "))
    expect_identical(sv_row(db2, last$analysis_id)$verdict, "pass")
    expect_identical(last$result$verdict_source, "manual")
  })
  #a database of LCQC 1.3.0 (schema 1, waiting for its upgrade): the dialog of 1.3.0, nothing of Phase 3
  src <- db_fixture("db-1.3.0.sqlite")
  skip_if_not(file.exists(src), "fixtures/db/db-1.3.0.sqlite not made")
  dir <- file.path(withr::local_tempdir(pattern = "lcqc130"), "LCQC Database")
  dir.create(file.path(dir, "lcqc-archive"), recursive = TRUE)
  dir.create(file.path(dir, "lcqc-backups"))
  stopifnot(file.copy(src, file.path(dir, "lcqc.sqlite")))
  old <- lcqc_db_open(file.path(dir, "lcqc.sqlite"), actor = test_db_actor())
  shiny::testServer(sv_app(e, cur), {
    alerts <- db_test_alerts(session)
    p3_open(e, session, old, state = "upgrade")
    sv_open(session, "C18-0001")
    expect_identical(session$userData$lcqc_db_modal %||% "db_save", "db_save")
    res <- sv_html(output, "results")
    expect_match(res, "Rs (USP)</th>", fixed = TRUE)
    expect_false(grepl("Automatic verdict", res, fixed = TRUE))
    expect_identical(sv_html(output, "request"), "")
    expect_match(sv_html(output, "edits"), "Peaks edited by hand: 2", fixed = TRUE)
    expect_false(any(vapply(alerts(), function(a) identical(a$type, "error"), logical(1))))
  })
})

# ---- A3 (WP5 wave 3): the armed method version; an outbox entry keeps its version and its one-off specification -------

#A newer approved version of the test-mix method that the test mix fails (at most 3 peaks): the product's default.
sv_fail_version <- function(x) {
  fake_version_from(x$db, x$fm, drop = c("N_USP", "Tf", "n_peaks"),
                    specs = data.frame(metric = "n_peaks", scope = "column", peak = NA, peak2 = NA, lower = NA,
                                       upper = 3, lower_incl = 1L, upper_incl = 1L, decimals = 0L, severity = "release"))
}
sv_method_attr <- function(output, what) sub(paste0('.*data-', what, '="([^"]*)".*'), "\\1", sv_html(output, "method"))

test_that("armed method version: the dialog checks and records against it, else against the product's approved version; an outbox entry keeps it", {
  skip_if_no_db()
  e <- sv_env()
  db_test_local()
  x <- sv_fixture()
  vf <- sv_fail_version(x)
  cur <- new.env()
  cur$snap <- sv_snap(x$def, "TM-0005")
  shiny::testServer(sv_app(e, cur), {
    alerts <- db_test_alerts(session)
    ud <- session$userData
    p3_open(e, session, x$db)
    #nothing armed: the approved version of the product's default method
    sv_open(session, "TM-0005")
    expect_match(sv_html(output, "results"), "data-verdict=\"fail\"", fixed = TRUE)
    expect_identical(sv_method_attr(output, "version"), as.character(vf))
    expect_identical(sv_method_attr(output, "armed"), "false")
    expect_match(sv_html(output, "method"), "(approved version)", fixed = TRUE)
    #armed (Apply method, U-ARM's link$armed): that version
    ud$lcqc_db_link$armed <- list(version_id = x$v, label = "pe", db_uid = x$db$uid)
    sv_open(session, "TM-0005")
    expect_match(sv_html(output, "results"), "data-verdict=\"pass\"", fixed = TRUE)
    expect_identical(sv_method_attr(output, "version"), as.character(x$v))
    expect_identical(sv_method_attr(output, "armed"), "true")
    expect_match(sv_html(output, "method"), "(applied version)", fixed = TRUE)
    #armed in another database: not used
    ud$lcqc_db_link$armed <- list(version_id = x$v, db_uid = "0123456789abcdef0123456789abcdef")
    sv_open(session, "TM-0005")
    expect_identical(sv_method_attr(output, "version"), as.character(vf))
    #armed from an analysis file's own method (Open in workbench, U-F2: a version not in this database): not used
    ud$lcqc_db_link$armed <- list(version_id = NA_real_, uid = NA_character_, label = "method of the analysis file",
                                  db_uid = NULL, from_file = TRUE)
    sv_open(session, "TM-0005")
    expect_identical(sv_method_attr(output, "version"), as.character(vf))
    expect_identical(sv_method_attr(output, "armed"), "false")
    #armed again, kept in the outbox; reopened with nothing armed: the entry's version
    ud$lcqc_db_link$armed <- list(version_id = x$v, db_uid = x$db$uid)
    sv_open(session, "TM-0005")
    session$setInputs(`db_save-request` = FALSE)
    sv_click(session, "to_outbox")
    ob <- e$db_outbox_list()
    expect_identical(nrow(ob), 1L)
    g <- e$db_outbox_get(ob$id)
    expect_identical(as.numeric(g$form$method_version_id), as.numeric(x$v))
    expect_true(isTRUE(g$form$method_armed))
    ud$lcqc_db_link$armed <- NULL
    ud$lcqc_db_actions$save_outbox(ob$id)
    session$flushReact()
    expect_identical(sv_method_attr(output, "version"), as.character(x$v))
    expect_match(sv_html(output, "results"), "data-verdict=\"pass\"", fixed = TRUE)
    session$setInputs(`db_save-request` = FALSE)
    sv_click(session, "save")
    last <- ud$lcqc_db_last_saved
    expect_false(is.null(last), info = paste(vapply(alerts(), `[[`, "", "text"), collapse = "; "))
    a <- sv_row(x$db, last$analysis_id)
    expect_identical(as.numeric(a$method_version_id), as.numeric(x$v))
    expect_identical(a$verdict, "pass")
    expect_identical(last$result$auto_verdict, "pass")
    expect_identical(as.numeric(sv_eval(x$db, last$analysis_id)$version_id[1]), as.numeric(x$v))
    expect_identical(nrow(e$db_outbox_list()), 0L)
    #a new file with the version armed: recorded against it directly
    cur$snap <- sv_snap(x$def, "TM-0006", shift = 0.002)
    ud$lcqc_db_link$armed <- list(version_id = x$v, db_uid = x$db$uid)
    sv_open(session, "TM-0006")
    session$setInputs(`db_save-request` = FALSE)
    sv_click(session, "save")
    last <- ud$lcqc_db_last_saved
    expect_identical(as.numeric(sv_row(x$db, last$analysis_id)$method_version_id), as.numeric(x$v))
    expect_identical(last$result$auto_verdict, "pass")
  })
})

test_that("outbox: a one-off specification entered in the Save dialog survives reopening the entry and is saved", {
  skip_if_no_db()
  e <- sv_env()
  db_test_local()
  x <- sv_fixture()
  cur <- new.env()
  cur$snap <- sv_snap(x$def, "TM-0002")
  np <- which(x$def$specs$metric == "n_peaks")
  #the stored form's rows (form.json) become the table's values
  rows <- e$db_save_spec_rows(list(list(uid = "a", upper = 3, decimals = 0L, severity = "release"), list(uid = "b")))
  expect_identical(rows$uid, c("a", "b"))
  expect_identical(rows$upper, c(3, NA))
  expect_true(is.na(rows$lower[1]))
  expect_null(e$db_save_spec_rows(NULL))
  expect_null(e$db_save_spec_rows(list()))
  shiny::testServer(sv_app(e, cur), {
    alerts <- db_test_alerts(session)
    ud <- session$userData
    p3_open(e, session, x$db)
    sv_open(session, "TM-0002")
    sv_click(session, "spec_change")
    sv_spec(session, output, "hi", np, list(3))
    expect_match(sv_html(output, "results"), "data-verdict=\"fail\"", fixed = TRUE)
    session$setInputs(`db_save-spec_reason` = "customer accepts 3 peaks", `db_save-spec_save` = "one_off",
                      `db_save-request` = FALSE)
    sv_click(session, "to_outbox")
    ob <- e$db_outbox_list()
    expect_identical(nrow(ob), 1L)
    g <- e$db_outbox_get(ob$id)
    expect_identical(length(g$form$specs), nrow(x$def$specs))
    expect_identical(g$form$spec_reason, "customer accepts 3 peaks")
    #reopened: "Change specification" open with the entry's values, evaluated against them at once
    ud$lcqc_db_actions$save_outbox(ob$id)
    session$flushReact()
    ed <- sv_html(output, "spec_edit")
    expect_match(ed, "data-gen=", fixed = TRUE)
    expect_identical(lengths(regmatches(ed, gregexpr("<tr data-uid=", ed, fixed = TRUE))), nrow(x$def$specs))
    expect_match(ed, "customer accepts 3 peaks", fixed = TRUE)
    gen <- sub('.*data-gen="([0-9]+)".*', "\\1", ed)
    hi_id <- paste0("db_save-spec_hi_", gen, "_", np)
    expect_match(ed, paste0('id="', hi_id, '"[^>]*value="3"'))
    res <- sv_html(output, "results")
    expect_match(res, "data-verdict=\"fail\"", fixed = TRUE)
    expect_match(res, "changed specification", fixed = TRUE)
    sv_click(session, "save")
    last <- ud$lcqc_db_last_saved
    expect_false(is.null(last), info = paste(vapply(alerts(), `[[`, "", "text"), collapse = "; "))
    expect_identical(last$result$spec_source, "one_off")
    expect_identical(last$result$auto_verdict, "fail")
    ev <- sv_eval(x$db, last$analysis_id)
    expect_false(is.na(ev$spec_json[1]))
    expect_identical(ev$reason[1], "customer accepts 3 peaks")
    expect_identical(sv_row(x$db, last$analysis_id)$origin, "outbox")
    #Cancel drops the entry's specification: the version's own again
    cur$snap <- sv_snap(x$def, "TM-0003", shift = 0.002)
    sv_open(session, "TM-0003")
    sv_click(session, "spec_change")
    sv_spec(session, output, "hi", np, list(3))
    session$setInputs(`db_save-spec_reason` = "customer accepts 3 peaks", `db_save-request` = FALSE)
    sv_click(session, "to_outbox")
    ob <- e$db_outbox_list()
    ud$lcqc_db_actions$save_outbox(ob$id)
    session$flushReact()
    expect_match(sv_html(output, "results"), "data-verdict=\"fail\"", fixed = TRUE)
    sv_click(session, "spec_cancel")
    expect_identical(sv_html(output, "spec_edit"), "")
    expect_match(sv_html(output, "results"), "data-verdict=\"pass\"", fixed = TRUE)
    session$setInputs(`db_save-verdict` = "pass", `db_save-request` = FALSE)
    sv_click(session, "save")
    expect_identical(ud$lcqc_db_last_saved$result$spec_source, "version",
                     info = paste(sv_html(output, "status"), paste(vapply(alerts(), `[[`, "", "text"), collapse = "; ")))
  })
})
