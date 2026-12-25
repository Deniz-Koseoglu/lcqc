#Arming a method version after Apply, the method chip and tab 9's specifications and certificate preview (Phase 3 WP5:
#design/phase3_certificates_spec.md 6.2, 6.5; design/peak_editor_spec.md 5.6, 5.10): inst/shiny-app/utils/db_method.R
#(db_arm_*), utils/db_link.R (chip, method match), server_modules/tab9_report_server.R, and the deconvolution signal of
#tab 6 that Run all steps (utils/db_engine_run.R) stops on. shiny::testServer only (no browser). The fields of tabs 8 and
#9 are a plain store (e$fields) as in test-shiny-db-record.R.

# ---- helpers ------------------------------------------------------------------------------------------------------------

arm_q <- function(x) suppressWarnings(suppressMessages({ o <- NULL; invisible(utils::capture.output(o <- x)); o }))

#The app's database code with the fields of tabs 8/9 in e$fields (what the link and the arming read and write)
arm_env <- function(env = parent.frame()) {
  e <- db_app_test_env(env)
  e$fields <- new.env()
  e$writes <- list()
  e$db_link_get <- function(session, id) e$fields[[id]]
  e$db_link_update <- function(session, id, value) {
    e$fields[[id]] <- value
    e$writes[[length(e$writes) + 1L]] <- list(id = id, value = value)
    invisible(NULL)
  }
  e
}

#Detection and integration results (the columns the results bundle reads) of the synthetic test mix
arm_outputs <- function(...) {
  pk <- fake_testmix_peaks(...)
  pk$peak_no <- seq_len(nrow(pk))
  pe <- data.frame(peak = pk$peak_no, rt_finmax = pk$rt, rt_starts = pk$rt - 0.1, rt_ends = pk$rt + 0.15,
                   pk_ht = pk$height, top_pa = pk$area)
  ir <- data.frame(peak = pk$peak_no, acc_apex_rt = pk$rt, start_rt = pk$rt - 0.1, end_rt = pk$rt + 0.15,
                   pk_ht = pk$height, pa = pk$area)
  list(det = list(results = list(Peak_Extents = pe)), integ = list(integ_res = ir), peaks = pk)
}

arm_sync <- function() {
  rv <- shiny::reactiveValues
  rv(infile = rv(file_id = NULL, metadata = NULL, chromatogram = NULL),
     peak_detection = rv(outputs = NULL, completed = FALSE, excluded_peaks = integer(0)),
     integration = rv(outputs = NULL, completed = FALSE), deconvolution = rv(completed = FALSE),
     symmetry = rv(completed = FALSE), metrics = rv(completed = FALSE), baseline = rv(completed = FALSE),
     smoothing = rv(completed = FALSE), settings = rv(name = "-"), status_bar = rv(file_name = "-"))
}

#Publishes a detection + integration (as tabs 4 and 5 do), then flushes
arm_integrate <- function(session, sync, out) {
  sync$integration$completed <- FALSE
  session$flushReact()
  sync$peak_detection$outputs <- out$det
  sync$peak_detection$completed <- TRUE
  sync$integration$outputs <- out$integ
  sync$integration$completed <- TRUE
  session$flushReact()
}

arm_app <- function(e, sync, cur) {
  function(input, output, session) {
    e$db_app_init(session, i18n = db_test_tr, sync = sync)
    e$db_link_server(input, output, session, sync, db_test_tr, snapshot_fun = function() cur$snap)
  }
}

arm_html <- function(x) paste(as.character(x), collapse = " ")

#The settings 's' with the values 'vals' (input id -> value) at their DB_ARM_FIELDS / DB_ARM_SPEC_FIELDS paths
arm_set_fields <- function(e, s, vals) {
  for (id in names(vals)) {
    p <- e$db_arm_field(id)$path
    leaf <- if (identical(p[length(p)], "ref")) "selected" else "value"
    if (p[1] == "rpr") s[[p]] <- vals[[id]] else s[[c(p, leaf)]] <- vals[[id]]
  }
  s
}

# ---- pure parts ---------------------------------------------------------------------------------------------------------

test_that("the arming fills only peak-number fields, with the engine's values for an identification", {
  skip_if_no_db()
  e <- arm_env()
  #every field is one of lcqc::LCQC_PEAK_NUMBER_FIELDS (no mode field)
  pnf <- vapply(LCQC_PEAK_NUMBER_FIELDS, paste, "", collapse = "/")
  for (id in names(e$DB_ARM_FIELDS)) expect_true(paste(e$DB_ARM_FIELDS[[id]]$path, collapse = "/") %in% pnf, info = id)
  expect_false(any(grepl("mode|method", names(e$DB_ARM_FIELDS))))
  #an impurity between toluene and naphthalene: the Rs pair of the specification (toluene/naphthalene = 2/4) is added
  out <- arm_outputs(impurity = TRUE)
  armed <- list(peaks = fake_method_peaks(), specs = fake_method_specs(), named = TRUE, unassigned_max_pct = NA)
  armed$peaks$conc_text <- c("0.05 mg/mL", NA, "0,5", NA)
  armed$peaks$name_ru <- c("\u0443\u0440\u0430\u0446\u0438\u043b", "", NA, "\u0431\u0438\u0444\u0435\u043d\u0438\u043b")
  live <- e$db_arm_live(NULL, det = out$det, integ = out$integ)
  idn <- e$db_arm_ident(armed, live$peaks)
  expect_identical(c(idn$n_named, idn$n_total, idn$n_unassigned), c(4L, 4L, 1L))
  expect_identical(e$db_arm_ident_text(idn), "4/4 peaks named \u00b7 1 unassigned peak")
  v <- e$db_arm_values(armed, idn$ident, live$pe)
  for (id in e$DB_ARM_T0_FIELDS) expect_identical(v[[id]], 1L, info = id)
  expect_identical(v[["performance-retf_ref"]], "2")
  expect_identical(v[["performance-retf_peaks_manual"]], "1,2,3,4,5")
  expect_identical(v[["performance-res_peaks1_manual"]], "1,2,3,4,2")
  expect_identical(v[["performance-res_peaks2_manual"]], "2,3,4,5,4")
  expect_identical(v[["performance-pv_peaks1_manual"]], "1,2,3,4")
  expect_identical(v[["performance-sepf_peaks2_manual"]], "2,3,4,5")
  expect_identical(v[["rep-peak_indices"]], "1,2,4,5")
  expect_identical(v[["rep-pnms"]], "uracil; toluene; naphthalene; biphenyl")
  expect_identical(v[["rep-pconcs"]], "0.05,,0.5,")
  #the report's names in Russian where the method has them
  expect_identical(e$db_arm_values(armed, idn$ident, live$pe, lang = "ru")[["rep-pnms"]],
                   "\u0443\u0440\u0430\u0446\u0438\u043b; toluene; naphthalene; \u0431\u0438\u0444\u0435\u043d\u0438\u043b")
  #the same values lcqc_step_args() uses: the pairs of the engine
  pr <- lcqc:::.lcqc_engine_pairs(1:5, list(ident = idn$ident, specs = armed$specs), c("Rs_USP", "Rs_TAN", "Rs_W50_2", "Rs_W0"))
  expect_identical(v[["performance-res_peaks1_manual"]], paste(pr$p1, collapse = ","))
  #an excluded peak is left out; a missing void marker leaves the dead-time fields alone
  v2 <- e$db_arm_values(armed, idn$ident, live$pe, excluded = 3L)
  expect_identical(v2[["performance-retf_peaks_manual"]], "1,2,4,5")
  out2 <- arm_outputs()
  out2$det$results$Peak_Extents <- out2$det$results$Peak_Extents[-1, ]
  out2$integ$integ_res <- out2$integ$integ_res[-1, ]
  live2 <- e$db_arm_live(NULL, det = out2$det, integ = out2$integ)
  idn2 <- e$db_arm_ident(armed, live2$peaks)
  expect_identical(idn2$missing, "uracil")
  expect_identical(e$db_arm_ident_text(idn2), "3/4 \u00b7 uracil missing")
  expect_null(e$db_arm_values(armed, idn2$ident, live2$pe)[["performance-tplate_t0_peak_index"]])
  #what the app writes by itself is not a change by hand
  expect_true(e$db_arm_auto("performance-res_peaks1_manual", "1,2,3,4", armed, 1:5))
  expect_true(e$db_arm_auto("performance-res_peaks1_manual", "all", armed, 1:5))
  expect_false(e$db_arm_auto("performance-res_peaks1_manual", "1,3", armed, 1:5))
  expect_true(e$db_arm_auto("performance-tplate_t0_peak_index", 1, armed, 1:5))
  expect_false(e$db_arm_auto("performance-tplate_t0_peak_index", 3, armed, 1:5))
  expect_true(e$db_arm_auto("performance-retf_ref", "none", armed, 1:5))
  #the specification texts of tab 9 (only per-peak metrics with a report column)
  tx <- e$db_arm_spec_texts(list(specs = transform(fake_method_specs(),
                                                   peak_name = c("naphthalene", "naphthalene", "naphthalene", "toluene", NA, "uracil", "biphenyl", NA))))
  expect_setequal(names(tx), c("USP", "Tf", "K", "RS"))
  expect_match(tx$USP, "000 (naphthalene)", fixed = TRUE)
  #(the named method match leaves the specification texts out, decided 2026-12-25: the arming writes them)
  expect_true(e$db_arm_spec_fill_safe())
  for (id in names(e$DB_ARM_SPEC_FIELDS)) {
    expect_identical(e$DB_ARM_SPEC_FIELDS[[id]]$path, c("rpr", sub("^rep-", "", id)), info = id)
  }
  expect_true(all(sub("^rep-spec_", "", names(e$DB_ARM_SPEC_FIELDS)) %in% e$DB_ARM_REPORT_METRICS))
  #written only for a version with named peaks, after an identification (ticked metrics; an unticked one goes to tab
  #9's stash): one limit per tab-9 peak (the named peaks found: uracil, toluene, naphthalene, biphenyl), "-" for none
  sp <- transform(fake_method_specs(), peak_name = c("naphthalene", "naphthalene", "naphthalene", "toluene", NA, "uracil", "biphenyl", NA))
  expect_length(e$db_arm_spec_values(NULL, list(named = TRUE, specs = sp))$write, 0L)
  w <- e$db_arm_spec_values(NULL, list(named = TRUE, specs = sp), ident = idn$ident, pe = live$pe)
  expect_setequal(names(w$write), c("rep-spec_USP", "rep-spec_Tf", "rep-spec_K", "rep-spec_RS"))
  sl <- e$db_arm_spec_slots(list(specs = sp), idn$ident, live$pe)
  expect_identical(w$write[["rep-spec_USP"]], sl$USP)
  expect_length(w$stash, 0L)
  #(tab 9 reads them as one limit per selected peak: the limit on naphthalene, the third; Rs on its second peak)
  type_of <- function(x, m) vapply(x, function(s) lcqc:::.rpt_spec(s, "en", m %in% lcqc:::.rpt_int_mets)$type, "")
  want <- list(USP = "ge", Tf = "range", K = "ge", RS = "ge")
  for (m in names(want)) {
    r <- lcqc:::.rpt_split_spec(sl[[m]], 4L, lang = "en", m = m)
    expect_length(r$limits, 4L)
    expect_identical(unname(type_of(r$limits, m)), c("none", "none", want[[m]], "none"), info = m)
  }
  expect_equal(lcqc:::.rpt_spec(lcqc:::.rpt_split_spec(sl$USP, 4L, m = "USP")$limits[3], "en", TRUE)$lo, 12000)
  expect_equal(lcqc:::.rpt_spec(lcqc:::.rpt_split_spec(sl$Tf, 4L, m = "Tf")$limits[3], "en")$hi, 1.30)
  #(Russian numbers are read back in Russian; the same limit on every peak is one text; an information
  #specification without limits gives no text)
  sl_ru <- e$db_arm_spec_slots(list(specs = sp), idn$ident, live$pe, lang = "ru")
  expect_equal(lcqc:::.rpt_spec(lcqc:::.rpt_split_spec(sl_ru$USP, 4L, lang = "ru", m = "USP")$limits[3], "ru", TRUE)$lo, 12000)
  all4 <- data.frame(spec_id = 1:4, seq = 1:4, metric = "Tf", scope = "peak", peak_id = 1:4, peak2_id = NA_integer_,
                     lower = 0.9, upper = 1.3, lower_incl = 1L, upper_incl = 1L, decimals = 2L, severity = "release",
                     stringsAsFactors = FALSE)
  one <- e$db_arm_spec_slots(list(specs = all4), idn$ident, live$pe)$Tf
  expect_false(grepl(";", one, fixed = TRUE))
  expect_length(lcqc:::.rpt_split_spec(one, 4L, m = "Tf")$limits, 4L)
  nolim <- transform(all4, lower = NA_real_, upper = NA_real_, severity = "info")
  expect_length(e$db_arm_spec_slots(list(specs = nolim), idn$ident, live$pe), 0L)
  e$fields[["rep-metric_Tf"]] <- FALSE
  w <- e$db_arm_spec_values(NULL, list(named = TRUE, specs = sp), ident = idn$ident, pe = live$pe)
  expect_false("rep-spec_Tf" %in% names(w$write))
  expect_identical(names(w$stash), "Tf")
  nw <- e$db_arm_spec_values(NULL, list(named = FALSE, specs = sp), ident = idn$ident, pe = live$pe)
  expect_length(nw$write, 0L)
  expect_length(nw$stash, 0L)
  #the notice's names of the fields
  expect_identical(e$db_arm_field_label("rep-spec_SN"), "Specification S/N (Reporting)")
  expect_identical(e$db_arm_field_label("performance-res_peaks1_manual"), "Peaks 1 (Resolution)")
  #a version with named peaks: the filled settings still match it; a version without: the texts count (1.3.0)
  v <- fake_settings()
  a <- v
  a$rpr$spec_USP <- tx$USP
  expect_identical(lcqc_method_match(a, v, named = TRUE), 1L)
  expect_identical(lcqc_method_match(a, v), 0L)
})

# ---- the app: Apply arms, fills after integration, keeps a changed field -----------------------------------------------

test_that("Apply arms the version: fields filled after integration, a changed field kept with a notice, the chip lines", {
  skip_if_no_db()
  e <- arm_env()
  db_test_local()
  db <- local_test_db()
  fx <- p3_app_fixture(db, n = 2)
  sync <- arm_sync()
  cur <- new.env()
  out <- arm_outputs(impurity = TRUE)
  arm_q(shiny::testServer(arm_app(e, sync, cur), {
    p3_open(e, session, db)
    link <- session$userData$lcqc_db_link
    e$db_link_set(session, fx$columns[["TM-0001"]], how = "card")
    session$flushReact()
    mv <- isolate(link$method)
    expect_true(mv$named)
    expect_identical(mv$n_named, 4L)
    #before Apply: Method ... 4 named peaks [Apply] (Apply arms the version)
    h <- arm_html(output$db_chip$html)
    expect_match(h, "4 named peaks", fixed = TRUE)
    expect_match(h, "apply_method", fixed = TRUE)
    #the analysis is integrated, then Apply: the settings, the conditions and the arming; every field filled now
    arm_integrate(session, sync, out)
    expect_null(isolate(link$armed))
    e$writes <- list()
    expect_true(session$userData$lcqc_db_actions$apply_method(fx$version, notify = FALSE))
    a <- isolate(link$armed)
    expect_identical(a$version_id, as.numeric(fx$version))
    expect_identical(a$steps, lcqc_db_method_definition(db, fx$version)$steps)
    expect_true(is.function(session$userData$lcqc_pe_method_windows))
    filled <- isolate(link$arm_pending)$values
    expect_true(all(names(filled) %in% c(names(e$DB_ARM_FIELDS), names(e$DB_ARM_SPEC_FIELDS))))
    #tab 9's specification texts from the version's specifications (decided 2026-12-25), one limit per tab-9 peak
    tx <- e$db_arm_spec_slots(a, isolate(link$ident)$ident, out$det$results$Peak_Extents)
    expect_true(length(tx) > 0L)
    for (m in names(tx)) expect_identical(e$fields[[paste0("rep-spec_", m)]], tx[[m]], info = m)
    expect_true(all(paste0("rep-spec_", names(tx)) %in% names(filled)))
    expect_identical(e$fields[["performance-res_peaks1_manual"]], "1,2,3,4,2")
    expect_identical(e$fields[["rep-peak_indices"]], "1,2,4,5")
    expect_identical(e$fields[["performance-retf_ref"]], "2")
    #no mode field is written by the arming or the link
    expect_false(any(grepl("t0_mode|_method$|which_mets", vapply(e$writes, `[[`, "", "id"))))
    #fill_pending until the written values came back as inputs (Run all steps waits meanwhile)
    expect_true(isolate(link$fill_pending))
    do.call(session$setInputs, filled)
    expect_false(isolate(link$fill_pending))
    #the chip: armed method and the identification line
    session$flushReact()
    h <- arm_html(output$db_chip$html)
    expect_match(h, "lcqc-db-chip-armed", fixed = TRUE)
    expect_match(h, "4/4 peaks named \u00b7 1 unassigned peak", fixed = TRUE)
    #the method match leaves the peak-number fields out: the filled analysis matches the version (1); a mode field not
    s_live <- arm_set_fields(e, mv$settings, filled)
    expect_identical(s_live$rpr[[paste0("spec_", names(tx)[1])]], tx[[1]])
    expect_identical(lcqc_method_match(s_live, mv$settings, named = TRUE), 1L)
    expect_true(e$db_link_method_match(list(settings = s_live), mv))
    #...and the Save dialog's check / the record step: the filled analysis is recorded without a deviation
    f_live <- fake_lcqc_settings(s_live)
    chk <- lcqc_db_record_check(db, f_live, method_version = fx$version)
    expect_true(isTRUE(chk$method_match))
    #a specification text changed by hand afterwards: still the method
    s_hand <- s_live
    s_hand$rpr[[paste0("spec_", names(tx)[1])]] <- "typed by hand"
    expect_true(e$db_link_method_match(list(settings = s_hand), mv))
    s_mode <- s_live
    s_mode$perf$tplate$t0_mode$selected <- "manual"
    expect_false(e$db_link_method_match(list(settings = s_mode), mv))
    expect_false(e$db_link_method_match(list(settings = s_live, settings_sha256 = "x"), modifyList(mv, list(named = FALSE))))
    #a field changed by hand is kept on the next integration, with a notice; a field tab 8 refilled is filled again
    e$fields[["performance-res_peaks1_manual"]] <- "1,2"
    e$fields[["performance-res_peaks2_manual"]] <- "2,3,4,5"          #(what tab 8 refills after a detection: consecutive)
    out_b <- arm_outputs(impurity = TRUE, split = FALSE)
    e$writes <- list()
    arm_integrate(session, sync, out_b)
    ids <- vapply(e$writes, `[[`, "", "id")
    expect_false("performance-res_peaks1_manual" %in% ids)
    expect_identical(e$fields[["performance-res_peaks1_manual"]], "1,2")
    expect_true("performance-res_peaks2_manual" %in% ids)
    expect_identical(e$fields[["performance-res_peaks2_manual"]], "2,3,4,5,4")
    expect_identical(isolate(link$arm_notice)$kept, "performance-res_peaks1_manual")
    h <- arm_html(output$db_chip$html)
    expect_match(h, "Peak fields changed by hand were kept (not filled from the method):", fixed = TRUE)
    expect_match(h, "Peaks 1 (Resolution)", fixed = TRUE)
    #'Use method values' writes the kept field
    session$setInputs(db_chip_act = list(action = "arm_use", n = 1))
    expect_identical(e$fields[["performance-res_peaks1_manual"]], "1,2,3,4,2")
    expect_null(isolate(link$arm_notice))
    #a specification text changed by hand is kept on the next integration and listed (Use method values / Keep)
    sid <- paste0("rep-spec_", names(tx)[1])
    e$fields[[sid]] <- "typed by hand"
    e$writes <- list()
    arm_integrate(session, sync, out_b)
    expect_false(sid %in% vapply(e$writes, `[[`, "", "id"))
    expect_identical(isolate(link$arm_notice)$kept, sid)
    h <- arm_html(output$db_chip$html)
    expect_match(h, "Fields changed by hand were kept (not filled from the method):", fixed = TRUE)
    expect_match(h, paste0("Specification ", e$DB_ARM_SPEC_LABELS[[names(tx)[1]]], " (Reporting)"), fixed = TRUE)
    expect_match(h, "arm_use", fixed = TRUE)
    session$setInputs(db_chip_act = list(action = "arm_keep", n = 2))
    expect_null(isolate(link$arm_notice))
    expect_identical(e$fields[[sid]], "typed by hand")
    session$setInputs(db_chip_act = list(action = "arm_use", n = 3))   #(nothing kept any more: nothing written)
    expect_identical(e$fields[[sid]], "typed by hand")
    e$fields[[sid]] <- tx[[1]]
    #a missing peak: the chip line names it
    out_c <- arm_outputs(impurity = TRUE)
    keep <- out_c$peaks$name != "naphthalene"
    out_c$det$results$Peak_Extents <- out_c$det$results$Peak_Extents[keep, ]
    out_c$integ$integ_res <- out_c$integ$integ_res[keep, ]
    arm_integrate(session, sync, out_c)
    expect_match(arm_html(output$db_chip$html), "3/4 \u00b7 naphthalene missing \u00b7 1 unassigned peak", fixed = TRUE)
    #after Apply in the peak editor the renumbered fields win: nothing is written, the new values are tracked
    session$userData$lcqc_pe_renumber <- list(seq = 1, map = 1:5)
    e$fields[["rep-peak_indices"]] <- "1,2,4"
    e$writes <- list()
    arm_integrate(session, sync, out)
    expect_length(e$writes, 0L)
    expect_identical(isolate(link$arm_filled)[["rep-peak_indices"]]$value, "1,2,4")
    session$userData$lcqc_pe_renumber <- NULL
    #the editor's method windows on a detection: each named peak's window and the peak it claims
    w <- session$userData$lcqc_pe_method_windows(out$det)
    expect_identical(w$name, c("uracil", "toluene", "naphthalene", "biphenyl"))
    expect_identical(w$peak, c(1L, 2L, 4L, 5L))
    expect_equal(w$lo, c(0.97, 3.88, 5.82, 8.73))
    #a new file: the identification and the notice go, the version stays armed
    sync$infile$file_id <- "next"
    session$flushReact()
    expect_null(isolate(link$ident))
    expect_false(is.null(isolate(link$armed)))
  }))
})

test_that("arm_version arms without loading settings; the fill times out; edited and replay chips", {
  skip_if_no_db()
  e <- arm_env()
  db_test_local()
  db <- local_test_db()
  fx <- p3_app_fixture(db, n = 1)
  sync <- arm_sync()
  cur <- new.env()
  withr::local_options(lcqc.arm_fill_timeout = 0)
  testthat::local_mocked_bindings(lcqc_peak_edit_summary = function(det) list(n_peaks = if (isTRUE(det$edited)) 2L else 0L),
                                  .package = "lcqc")
  arm_q(shiny::testServer(arm_app(e, sync, cur), {
    p3_open(e, session, db)
    link <- session$userData$lcqc_db_link
    e$db_link_set(session, fx$columns[["TM-0001"]], how = "card")
    #before any integration nothing is filled: the specification texts too wait for the identification (one limit per
    #tab-9 peak)
    expect_true(session$userData$lcqc_db_actions$arm_version(fx$version))
    listed <- e$db_arm_spec_texts(isolate(link$armed))
    expect_true(length(listed) > 0L)
    for (m in names(listed)) expect_null(e$fields[[paste0("rep-spec_", m)]], info = m)
    expect_null(e$fields[["rep-pnms"]])
    session$flushReact()
    arm_integrate(session, sync, arm_outputs())
    e$lcqc_apply_method <- function(...) stop("arm_version must not load settings")
    expect_true(session$userData$lcqc_db_actions$arm_version(fx$version))
    expect_identical(isolate(link$armed)$version_id, as.numeric(fx$version))
    expect_identical(e$fields[["rep-pnms"]], "uracil; toluene; naphthalene; biphenyl")
    tx <- e$db_arm_spec_slots(isolate(link$armed), isolate(link$ident)$ident, arm_outputs()$det$results$Peak_Extents)
    expect_identical(sort(names(tx)), sort(names(listed)))
    for (m in names(tx)) expect_identical(e$fields[[paste0("rep-spec_", m)]], tx[[m]], info = m)
    #(the browser never answers: fill_pending ends after lcqc.arm_fill_timeout seconds)
    session$flushReact()
    expect_false(isolate(link$fill_pending))
    #edited by hand (peak editor) beside the method
    out <- arm_outputs()
    out$det$edited <- TRUE
    sync$peak_detection$outputs <- out$det
    session$flushReact()
    expect_match(arm_html(output$db_chip$html), "Edited by hand (2)", fixed = TRUE)
    #an analysis opened in the workbench (link$replay, set by Open in workbench)
    link$replay <- list(a_number = "A-000012", same = TRUE, saved_with = "1.4.0")
    session$flushReact()
    expect_match(arm_html(output$db_chip$html), "Opened from the database: A-000012", fixed = TRUE)
    link$replay <- list(a_number = "A-000012", same = FALSE, saved_with = "1.3.0")
    session$flushReact()
    expect_match(arm_html(output$db_chip$html), "This LCQC computes different results from the saved ones (saved with LCQC 1.3.0)", fixed = TRUE)
    #(a new file that is not an Open clears it)
    sync$infile$file_id <- "other"
    session$flushReact()
    expect_null(isolate(link$replay))
    #another database: the armed version is not its own
    db2 <- local_test_db(name = "other.sqlite")
    session$userData$lcqc_db(db2)
    session$flushReact()
    expect_null(isolate(link$armed))
  }))
})

test_that("a 1.3.0 database (schema 1, upgrade): no named peaks, no arming, no certificate preview", {
  skip_if_no_db()
  src <- db_fixture("db-1.3.0.sqlite")
  skip_if_not(file.exists(src), "fixtures/db/db-1.3.0.sqlite not made yet")
  e <- arm_env()
  db_test_local()
  dir <- file.path(withr::local_tempdir(pattern = "lcqc130"), "LCQC Database")
  dir.create(file.path(dir, "lcqc-archive"), recursive = TRUE)
  stopifnot(file.copy(src, file.path(dir, "lcqc.sqlite")))
  old <- lcqc_db_open(file.path(dir, "lcqc.sqlite"), actor = test_db_actor())
  expect_identical(old$readonly_reason, "upgrade")
  cid <- lcqc_db_read(old, function(con) DBI::dbGetQuery(con, "SELECT column_id FROM lc_column LIMIT 1")$column_id)
  sync <- arm_sync()
  cur <- new.env()
  arm_q(shiny::testServer(arm_app(e, sync, cur), {
    p3_open(e, session, old, state = "upgrade")
    link <- session$userData$lcqc_db_link
    e$db_link_set(session, cid, how = "card")
    mv <- isolate(link$method)
    if (!is.null(mv)) expect_false(isTRUE(mv$named))
    expect_false(isTRUE(session$userData$lcqc_db_actions$arm_version(1)))
    expect_null(isolate(link$armed))
    expect_false(isolate(e$db_arm_preview_ok(session)))
    expect_false(grepl("named peaks", arm_html(output$db_chip$html), fixed = TRUE))
  }))
})

# ---- tab 9: specifications of the armed version and Preview certificate ----------------------------------------------------

test_that("tab 9: the armed version's specifications are listed; Preview certificate writes a watermarked, un-numbered PDF", {
  skip_if_no_db()
  for (p in c("shinyhelper", "plotly", "DT", "shinyFiles")) skip_if_not_installed(p)
  e <- arm_env()
  dir <- system.file("shiny-app", package = "lcqc")
  suppressWarnings(suppressPackageStartupMessages({ library(shinyhelper); library(plotly); library(DT); library(shinyFiles) }))
  for (f in c("utils/messages.R", "utils/range_badges.R", "utils/help_buttons.R", "utils/empty_state.R", "utils/info_translator.R",
              "utils/peak_indices_badge.R", "utils/peak_picker_modal.R", "server_modules/tab9_report_server.R")) {
    code <- readLines(file.path(dir, f), warn = FALSE, encoding = "UTF-8")
    suppressPackageStartupMessages(eval(parse(text = code[!grepl("^\\s*source\\(", code)], encoding = "UTF-8"), envir = e))
  }
  e$modals <- list()
  e$showModal <- function(ui, ...) { e$modals <- c(e$modals, list(ui)); invisible() }
  db_test_local()
  db <- local_test_db()
  fx <- p3_app_fixture(db, n = 1)
  p3_fake_renderer()
  cfg <- jsonlite::read_json(file.path(dir, "config", "default_settings.json"))
  snap <- lcqc_analysis_file_read(fake_lcqc_settings(fake_settings()))
  arm_q(shiny::testServer(e$report_server, args = list(sync = arm_sync(), config = cfg, i18n = db_test_tr), {
    root <- session$rootScope()
    p3_open(e, root, db)
    root$userData$lcqc_db_snapshot_fun <- function() snap
    link <- e$db_link_init(root)
    session$flushReact()
    expect_null(output$arm_preview_ui)
    expect_null(output$arm_spec_note)
    #a linked column whose version has named peaks, specifications and a template: the button
    link$column_id <- as.numeric(fx$columns[["TM-0001"]])
    link$method <- list(version_id = as.numeric(fx$version), label = "Test mix method v1")
    session$flushReact()
    expect_match(arm_html(output$arm_preview_ui$html), "Preview certificate", fixed = TRUE)
    #armed with named peaks: its specifications are listed and filled into the fields (by the arming, db_arm_fill)
    link$armed <- e$db_arm_definition(fx$version, root)
    session$flushReact()
    h <- arm_html(output$arm_spec_note$html)
    expect_match(h, "Specification texts filled from method Test mix method v1:", fixed = TRUE)
    expect_match(h, "data-filled=\"1\"", fixed = TRUE)
    expect_match(h, "(naphthalene)", fixed = TRUE)
    #a version without named peaks: listed only (its texts count for the method match, as in LCQC 1.3.0)
    link$armed <- modifyList(isolate(link$armed), list(named = FALSE))
    session$flushReact()
    h <- arm_html(output$arm_spec_note$html)
    expect_match(h, "Specifications from method Test mix method v1:", fixed = TRUE)
    expect_match(h, "data-filled=\"0\"", fixed = TRUE)
    link$armed <- e$db_arm_definition(fx$version, root)
    session$flushReact()
    #Preview certificate: the payload of the unsaved analysis, drawn as a preview (watermark), never numbered
    session$setInputs(arm_cert_preview = 1)
    f <- root$userData$lcqc_arm_preview_file
    expect_true(!is.null(f) && file.exists(f))
    expect_identical(readBin(f, "raw", 4), charToRaw("%PDF"))
    expect_true(p3_render_calls$last$preview)
    p <- p3_render_calls$last$payload
    expect_null(p$number)
    expect_true(is.na(p$verify_code))
    expect_true(isTRUE(p$preview_unsaved))
    expect_identical(p$column$serial, "TM-0001")
    expect_length(e$modals, 1L)
    #no column: no button
    link$column_id <- NULL
    session$flushReact()
    expect_null(output$arm_preview_ui)
  }))
})

# ---- Run all steps: the armed fill and the deconvolution job ---------------------------------------------------------------

#The Run all steps module against stand-in tabs (as test-shiny-run-all.R part 1): a press sets the step's result; the
#deconvolution only starts a job whose state the test sets (session$userData$lcqc_decon_state, as tab 6 publishes it)
arm_run <- function(expr_fun, decon = "start") {
  suppressPackageStartupMessages({ library(shiny); library(shinyjs) })
  e <- new.env(parent = globalenv())
  code <- readLines(file.path(shiny_app_dir, "utils", "db_engine_run.R"), warn = FALSE, encoding = "UTF-8")
  eval(parse(text = code, encoding = "UTF-8"), envir = e)
  e$notes <- character(0); e$clicks <- list(); e$pressed <- character(0)
  e$showNotification <- function(ui, ..., type = "default") {
    e$notes <- c(e$notes, sprintf("[%s] %s", type, paste(as.character(ui), collapse = " "))); invisible("id")
  }
  e$showModal <- function(ui, ...) invisible()
  e$removeModal <- function(...) invisible()
  rv <- shiny::reactiveValues
  server <- function(input, output, session) {
    sync <- rv(infile = rv(chromatogram = data.frame(Time = 1:3, Signal = 1:3)), baseline = rv(completed = FALSE),
               smoothing = rv(completed = FALSE), peak_detection = rv(completed = FALSE, outputs = NULL, excluded_peaks = integer(0)),
               integration = rv(completed = FALSE, outputs = NULL), deconvolution = rv(completed = FALSE, outputs = NULL),
               symmetry = rv(completed = FALSE, outputs = NULL), metrics = rv(completed = FALSE))
    session$userData$arm_sync <- sync
    session$userData$lcqc_db_link <- rv(armed = NULL, fill_pending = FALSE)
    ds <- shiny::reactiveVal(list(state = "idle", seq = 0L))
    session$userData$lcqc_decon_state <- ds
    set_ds <- function(s) ds(list(state = s, seq = isolate(ds())$seq + 1L))
    session$userData$arm_set_ds <- set_ds
    for (s0 in names(e$db_run_step_table)) local({
      s <- s0
      observeEvent(input[[e$db_run_step_table[[s]]$button]], {
        e$pressed <- c(e$pressed, s)
        if (s == "baseline") sync$baseline$completed <- TRUE
        else if (s == "smooth") sync$smoothing$completed <- TRUE
        else if (s == "detect") {
          sync$peak_detection$outputs <- list(results = list(Peak_Extents = data.frame(peak = 1:4)))
          sync$peak_detection$completed <- TRUE
        } else if (s == "integ") {
          sync$integration$completed <- TRUE
          #(an armed version fills its fields after the integration: Run all steps must wait for them)
          session$userData$lcqc_db_link$fill_pending <- TRUE
        } else if (s == "dconv") set_ds(if (decon == "refuse") "failed" else "running")
        else if (s == "psym") sync$symmetry$completed <- TRUE
        else if (s != "visc") sync$metrics[[paste0(s, "_outputs")]] <- list(x = 1)
      }, ignoreInit = TRUE)
    })
    e$run_all_steps_server(input, output, session, sync, list(t = function(x) x),
                           click = function(id) e$clicks[[length(e$clicks) + 1]] <- id)
  }
  arm_q(shiny::testServer(server, {
    pump <- function() {
      for (k in 1:200) {
        session$flushReact()
        if (!length(e$clicks)) break
        id <- e$clicks[[1]]; e$clicks <- e$clicks[-1]
        v <- input[[id]]
        do.call(session$setInputs, stats::setNames(list(if (is.null(v)) 1 else v + 1), id))
      }
    }
    expr_fun(session, e, pump, session$userData$arm_sync)
  }))
  e
}

test_that("Run all steps waits while an armed version fills its fields, and stops when the deconvolution job fails", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  skip_if_not_installed("shinyjs")
  #the fill: the next step is pressed only after fill_pending is cleared
  arm_run(function(session, e, pump, sync) {
    session$userData$lcqc_run_all_steps(steps = c("detect", "integ", "tplate"), confirm = FALSE)
    pump()
    st <- isolate(session$userData$lcqc_run_all_state())
    expect_true(st$running)
    expect_identical(st$done_steps, c("baseline", "smooth", "detect", "integ"))
    expect_false("tplate" %in% e$pressed)
    session$userData$lcqc_db_link$fill_pending <- FALSE
    session$elapse(1100)
    pump()
    st <- isolate(session$userData$lcqc_run_all_state())
    expect_false(st$running)
    expect_identical(st$done_steps, c("baseline", "smooth", "detect", "integ", "tplate"))
  })
  #a job that fails after it started: the chain stops at the deconvolution, named
  arm_run(function(session, e, pump, sync) {
    session$userData$lcqc_db_link$fill_pending <- FALSE
    session$userData$lcqc_run_all_steps(steps = c("dconv", "psym"), confirm = FALSE)
    pump()
    st <- isolate(session$userData$lcqc_run_all_state())
    expect_true(st$running); expect_identical(st$step, "dconv")
    session$userData$arm_set_ds("failed")
    session$flushReact()
    st <- isolate(session$userData$lcqc_run_all_state())
    expect_false(st$running)
    expect_identical(st$failed_step, "dconv")
    expect_false("psym" %in% e$pressed)
    expect_true(any(grepl("Run all steps stopped at Deconvolution", e$notes, fixed = TRUE)))
  })
  #a job refused at once (no job started): stops without waiting
  arm_run(function(session, e, pump, sync) {
    session$userData$lcqc_run_all_steps(steps = c("dconv", "psym"), confirm = FALSE)
    pump()
    st <- isolate(session$userData$lcqc_run_all_state())
    expect_false(st$running)
    expect_identical(st$failed_step, "dconv")
  }, decon = "refuse")
})

test_that("tab 6 publishes the state of its deconvolution job (running, done, failed, cancelled)", {
  src <- paste(readLines(file.path(shiny_app_dir, "server_modules", "tab6_deconvolution_server.R"), warn = FALSE, encoding = "UTF-8"),
               collapse = "\n")
  expect_match(src, "session$userData$lcqc_decon_state <- decon_state", fixed = TRUE)
  for (s in c("running", "failed", "cancelled")) expect_match(src, sprintf("set_decon_state(\"%s\")", s), fixed = TRUE)
  expect_match(src, "set_decon_state(if (is.null(result)) \"failed\" else \"done\")", fixed = TRUE)
})

# ---- i18n and help ---------------------------------------------------------------------------------------------------------

test_that("the arming's words are translated (zz_p3_arm.json) and the tab 9 help names Preview certificate", {
  dir <- system.file("shiny-app", package = "lcqc")
  f <- file.path(dir, "www", "i18n", "zz_p3_arm.json")
  tr <- jsonlite::fromJSON(f)$translation
  expect_true(all(nzchar(tr$en) & nzchar(tr$ru) & nzchar(tr$tr)))
  others <- setdiff(list.files(file.path(dir, "www", "i18n"), pattern = "[.]json$", full.names = TRUE), c(f, file.path(dir, "www", "i18n", "translation.json")))
  other_en <- unlist(lapply(others, function(x) tryCatch(jsonlite::fromJSON(x)$translation$en, error = function(e) NULL)))
  expect_length(intersect(tr$en, other_en), 0L)
  #every literal the new code translates is a key somewhere
  keys <- unique(c(tr$en, other_en))
  for (p in c("utils/db_link.R", "utils/db_method.R", "server_modules/tab9_report_server.R")) {
    code <- paste(readLines(file.path(dir, p), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    lit <- regmatches(code, gregexpr("(arm_tr|tr)\\(\"[^\"]+\"\\)", code))[[1]]
    lit <- unique(sub("^(arm_tr|tr)\\(\"(.*)\"\\)$", "\\2", lit))
    expect_length(setdiff(lit, keys), 0L)
  }
  for (l in c("en", "ru", "tr")) {
    h <- paste(readLines(file.path(dir, "help_mds", paste0("tab9_help_", l, ".md")), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    expect_match(h, c(en = "Preview certificate", ru = "\u041f\u0440\u0435\u0434\u0432\u0430\u0440\u0438\u0442\u0435\u043b\u044c\u043d\u044b\u0439 \u043f\u0440\u043e\u0441\u043c\u043e\u0442\u0440 \u043f\u0430\u0441\u043f\u043e\u0440\u0442\u0430",
                         tr = "Sertifika \u00f6nizlemesi")[[l]], fixed = TRUE, info = l)
  }
})
