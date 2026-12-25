#Standard test mixes in the app (Phase 6 wave 2, unit E3; design/phase6_trending_exports_testmixes_spec.md 4.4, 11):
#New method from a test mix (method and draft version with the preset lineages; the method editor gets the peaks when
#they are not saved), the preset's parameters as information specifications without limits (LCQC 1.4.0) and Add the
#preset's parameters (limits optional; the approved version evaluates its analyses),
#k_ratio arming, the column card's Test-mix profile with the Tanaka radar, the Analyses action's table, and the Save
#dialog's purpose preselection. shiny::testServer only (no browser). Synthetic runs: rt = 1 + k (t0 = 1 min).

tmx_t0 <- as.POSIXct("2026-12-20 08:00:00", tz = "UTC")
tmx_inj <- function(k) format(tmx_t0 + k * 600, "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC")
tmx_k <- list("1" = c(0, 2.0, 2.4, 3.0, 4.8), "2" = c(0, 0.8, 1.6), "3" = c(0, 0.6, 1.5), "4" = c(0, 0.35, 1.5))

#A summary with one peak per k (rt = 1 + k), with k and t0 results.
tmx_summary <- function(k, area = c(5, rep(40, length(k) - 1L))) {
  n <- length(k)
  rt <- 1 + k
  list(peaks = data.frame(peak_no = seq_len(n), peak_name = NA_character_, rt = rt, rt_start = rt - 0.05,
                          rt_end = rt + 0.08, height = area * 10, area = area, area_pct = 100 * area / sum(area)),
       results = data.frame(metric = c(rep("k", n), "t0"), peak_no = c(seq_len(n), 0L), peak2_no = 0L,
                            value = c(k, 1), value_text = NA_character_))
}

#Records a run of a Tanaka (or other) method version for a column (purpose other), injected at tmx_inj(at).
tmx_record <- function(db, serial, version, k, at) {
  sm <- tmx_summary(k)
  file <- fake_lcqc(saved_at = tmx_t0 + at * 600)
  s0 <- lcqc:::.lcqc_read_for_record(file)$summary
  s0$peaks <- sm$peaks
  s0$results <- sm$results
  s0$meta$injected_at <- tmx_inj(at)
  lcqc_db_record(db, file, column = serial, purpose = "other", method_version = version, summary = s0)
}

tmx_html <- function(x) paste(as.character(x$html %||% x), collapse = " ")

test_that("New method from a test mix: preset and run picker, method and draft version with the preset lineages; editor path", {
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  st <- new.env()
  st$cur <- list(summary = tmx_summary(tmx_k[["1"]]))
  app <- function(input, output, session) {
    sel <- shiny::reactiveVal(NULL)
    meth <- e$db_method_editor_server("meth", db_test_tr, version = shiny::reactive(sel()), active = shiny::reactive(TRUE),
                                      main_input = shiny::reactiveValues(), current_fun = function() st$cur)
    session$userData$tmx_last <- e$db_testmix_method_server(input, output, session, db_test_tr,
                                                            settings_fun = function() fake_settings(), editor = meth,
                                                            current_fun = function() st$cur,
                                                            on_created = function(res) sel(res$version_id))
  }
  shiny::testServer(app, {
    alerts <- db_test_alerts(session)
    p3_open(e, session, db)
    ud <- session$userData
    expect_match(tmx_html(e$db_testmix_method_button(session$ns, session, function(x) x)), "New method from a test mix...",
                 fixed = TRUE)
    #the picker: every preset run; Tanaka run 1 is a characterisation run with its conditions and open items
    ch <- e$.db_tm_run_choices("en")
    expect_true(all(c("srm870|1", "engelhardt|1", paste0("tanaka|", 1:4)) %in% ch))
    session$setInputs(tm_new = 1)
    expect_identical(ud$lcqc_db_modal, "testmix_new")
    session$setInputs(tm_run = "tanaka|1", tm_windows = TRUE, tm_name = "", tm_lot = "TK-001", tm_expires = "2030-01-31")
    info <- tmx_html(output$tm_info)
    expect_match(info, "Characterisation: saved with purpose Other", fixed = TRUE)
    expect_match(info, "butylbenzene", fixed = TRUE)
    expect_match(info, "could not be checked against the original paper", fixed = TRUE)
    session$setInputs(tm_ok = 1)
    res <- shiny::isolate(ud$tmx_last())
    expect_true(res$peaks_saved)
    expect_identical(res$name, "Tanaka test, run 1")
    d <- lcqc_db_method_definition(db, res$version_id)
    expect_identical(d$version$status, "draft")
    expect_identical(d$peaks$lineage_uid, lcqc_testmix_lineage("tanaka", "1", c("uracil", "butylbenzene", "o_terphenyl",
                                                                                 "pentylbenzene", "triphenylene")))
    expect_identical(d$peaks$role[1], "void")
    expect_equal(d$peaks$target, 1 + tmx_k[["1"]])
    #the parameters as information specifications without limits (LCQC 1.4.0)
    expect_identical(d$specs$metric, c("k", "k_ratio", "k_ratio"))
    expect_true(all(d$specs$severity == "info") && all(is.na(d$specs$lower)) && all(is.na(d$specs$upper)))
    expect_false(is.na(res$test_mix_id))
    expect_match(ud$lcqc_db_last_note, "Method Tanaka test, run 1 made with a draft version and the parameters", fixed = TRUE)
    #the editor shows the saved peaks (nothing to save)
    expect_identical(nrow(shiny::isolate(ud$lcqc_meth$peaks())), 5L)
    expect_false(shiny::isolate(ud$lcqc_meth$dirty()))

    #run 4 without a loaded run: the peaks are not saved, the editor gets them with their lineages as unsaved edits
    st$cur <- NULL
    session$setInputs(tm_new = 2)
    session$setInputs(tm_run = "tanaka|4", tm_windows = FALSE, tm_name = "Tanaka 4 (lab)", tm_lot = "")
    expect_match(tmx_html(output$tm_info), "Benzylamine elutes near the void", fixed = TRUE)
    session$setInputs(tm_ok = 2)
    r4 <- shiny::isolate(ud$tmx_last())
    expect_false(r4$peaks_saved)
    expect_identical(r4$name, "Tanaka 4 (lab)")
    expect_identical(nrow(lcqc_db_method_definition(db, r4$version_id)$peaks), 0L)
    pk <- shiny::isolate(ud$lcqc_meth$peaks())
    expect_identical(pk$name, c("uracil", "benzylamine", "phenol"))
    expect_identical(pk$role, c("void", "analyte", "analyte"))
    expect_identical(pk$lineage_uid, lcqc_testmix_lineage("tanaka", "4", c("uracil", "benzylamine", "phenol")))
    expect_true(all(is.na(pk$target)))
    expect_true(nzchar(pk$name_ru[2]))
    expect_true(shiny::isolate(ud$lcqc_meth$dirty()))
    expect_identical(e$db_meth_pk_table(pk)$lineage_uid, pk$lineage_uid)
    #... with the preset's parameter as an information specification without a limit
    sp4 <- shiny::isolate(ud$lcqc_meth$specs())
    expect_identical(c(sp4$metric, sp4$peak, sp4$peak2, sp4$severity, sp4$limits), c("k_ratio", "phenol", "benzylamine", "info", ""))
    expect_false(sp4$on_certificate)
    expect_match(ud$lcqc_db_last_note, "Set the windows in the method editor", fixed = TRUE)
    #the windows typed in the editor and saved: the lineages are kept
    for (i in seq_len(nrow(pk))) {
      args <- list(c(1, 1.35, 2.5)[i])
      names(args) <- paste0("meth-pk_target_", pk$key[i])
      do.call(session$setInputs, args)
      args <- list(c(0.95, 1.3, 2.4)[i]); names(args) <- paste0("meth-pk_lo_", pk$key[i]); do.call(session$setInputs, args)
      args <- list(c(1.05, 1.4, 2.6)[i]); names(args) <- paste0("meth-pk_hi_", pk$key[i]); do.call(session$setInputs, args)
    }
    session$setInputs(`meth-save` = 1)
    d4 <- lcqc_db_method_definition(db, r4$version_id)
    expect_identical(d4$peaks$lineage_uid, pk$lineage_uid)
    expect_equal(d4$peaks$target, c(1, 1.35, 2.5))
    expect_identical(c(d4$specs$metric, d4$specs$severity), c("k_ratio", "info"))
    expect_true(is.na(d4$specs$lower) && is.na(d4$specs$upper))
    expect_length(alerts(), 0L)
  })
})

test_that("Add the preset's parameters: the missing ones, limits optional, info rows with labels; the approved version evaluates; k_ratio arming", {
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  db_registry_fixture(db)
  m <- lcqc_db_method_from_testmix(db, "tanaka", "1", settings = fake_settings(), summary = tmx_summary(tmx_k[["1"]]))
  cur <- list(summary = tmx_summary(tmx_k[["1"]]))
  args <- list(i18n = db_test_tr, version = shiny::reactive(m$version_id), active = shiny::reactive(TRUE),
               main_input = shiny::reactiveValues(), current_fun = function() cur)
  shiny::testServer(e$db_method_editor_server, args = args, {
    alerts <- db_test_alerts(session)
    p3_open(e, session, db)
    ud <- session$userData
    mt <- ud$lcqc_meth
    expect_match(tmx_html(output$sp_tm_btn), "Add the preset's parameters", fixed = TRUE)
    #the version made from the preset has every parameter already
    expect_identical(shiny::isolate(mt$specs())$metric, c("k", "k_ratio", "k_ratio"))
    session$setInputs(sp_tm = 1)
    expect_null(ud$lcqc_db_modal)
    expect_match(alerts()[[1]]$text, "is a specification already", fixed = TRUE)
    #two removed in the editor: offered again, limits optional
    k0 <- shiny::isolate(mt$specs())$key
    session$setInputs(sp_del = k0[1])
    session$setInputs(sp_del = k0[2])
    rows <- e$db_testmix_info_rows(shiny::isolate(mt$peaks()), shiny::isolate(mt$specs()))
    expect_identical(rows$param, c("k_PB", "alpha_CH2", "alpha_TO"))
    expect_identical(rows$metric, c("k", "k_ratio", "k_ratio"))
    expect_identical(rows$peak2, c("", "pentylbenzene", "triphenylene"))
    expect_identical(rows$exists, c(FALSE, FALSE, TRUE))
    session$setInputs(sp_tm = 2)
    expect_identical(ud$lcqc_db_modal, "method_testmix_specs")
    session$setInputs(tm_lim_1_1 = ">= 2", tm_lim_1_2 = "")
    session$setInputs(sp_tm_ok = 1)
    sp <- shiny::isolate(mt$specs())
    expect_identical(sp$metric, c("k_ratio", "k", "k_ratio"))
    expect_identical(sp$peak, c("o-terphenyl", "pentylbenzene", "butylbenzene"))
    expect_identical(sp$peak2, c("triphenylene", "", "pentylbenzene"))
    expect_identical(sp$severity, rep("info", 3))
    expect_identical(sp$limits, c("", ">= 2", ""))
    expect_identical(sp$on_certificate, c(FALSE, TRUE, FALSE))
    expect_true(all(nzchar(sp$label_ru)) && all(nzchar(sp$label_tr)))
    expect_match(sp$label[3], "CH2", fixed = TRUE)
    #no problem for the rows without limits; the live values on the loaded run: alpha_TO = 4.8 / 2.4, k(PB) = 3,
    #alpha_CH2 = 3 / 2
    expect_false("limits" %in% shiny::isolate(mt$problems())$code)
    lv <- shiny::isolate(mt$live())
    expect_equal(lv$eval$value, c(2, 3, 1.5))
    expect_identical(lv$eval$pass, c(NA, 1L, NA))
    session$setInputs(save = 1)
    expect_false(shiny::isolate(mt$dirty()))
  })
  d <- lcqc_db_method_definition(db, m$version_id)
  expect_identical(d$specs$metric, c("k_ratio", "k", "k_ratio"))
  expect_identical(d$specs$severity, rep("info", 3))
  expect_equal(d$specs$lower, c(NA, 2, NA))
  #option (b): once approved, an analysis of the version is evaluated, so the named selector finds its values
  lcqc_db_method_version_status(db, m$version_id, "approved", confirm = TRUE)
  a <- tmx_record(db, "C18-0001", m$version_id, tmx_k[["1"]], 1)
  ev <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT eval_id FROM analysis WHERE analysis_id = ?",
                                                       params = list(a$analysis_id))$eval_id)
  expect_false(is.na(ev))
  expect_identical(lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT auto_verdict FROM analysis WHERE analysis_id = ?",
                                                                  params = list(a$analysis_id))$auto_verdict), "incomplete")
  #k_ratio arming: the version's steps hold the retention factors; the void marker is the dead time of every step and
  #every kept peak gets its k (k_ratio needs no peak pairs)
  d <- lcqc_db_method_definition(db, m$version_id)
  expect_true("retf" %in% d$steps)
  armed <- list(peaks = d$peaks, specs = d$specs, named = TRUE, unassigned_max_pct = NA)
  sm <- tmx_summary(tmx_k[["1"]])
  idn <- e$db_arm_ident(armed, sm$peaks)
  v <- e$db_arm_values(armed, idn$ident, data.frame(peak = 1:5))
  for (id in e$DB_ARM_T0_FIELDS) expect_identical(v[[id]], 1L, info = id)
  expect_identical(v[["performance-retf_peaks_manual"]], "1,2,3,4,5")
})

test_that("column card Test-mix profile with the Tanaka radar; the Analyses action's table and radar overlay", {
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  db_registry_fixture(db)
  v <- list()
  for (run in c("1", "2", "3")) {
    v[[run]] <- lcqc_db_method_from_testmix(db, "tanaka", run, settings = fake_settings(),
                                            summary = tmx_summary(tmx_k[[run]]))$version_id
  }
  a1 <- tmx_record(db, "C18-0001", v[["1"]], tmx_k[["1"]], 1)
  a2 <- tmx_record(db, "C18-0001", v[["2"]], tmx_k[["2"]], 2)
  a3 <- tmx_record(db, "C18-0001", v[["3"]], tmx_k[["3"]], 3)
  b1 <- tmx_record(db, "C18-0002", v[["1"]], tmx_k[["1"]] * 1.02, 4)
  cid <- lcqc_db_column(db, "C18-0001")$column$column_id
  cid3 <- lcqc_db_column(db, "C18-0003")$column$column_id
  #the card (db_columns_card_outputs(), as the Columns page wires it): the section, only with test-mix analyses
  app <- function(input, output, session) {
    card_id <- shiny::reactiveVal(cid)
    card <- shiny::reactive(lcqc_db_column(db, card_id()))
    session$userData$tmx_card_id <- card_id
    e$db_columns_card_outputs(input, output, session, card, card_id, function(...) NULL, db_test_tr,
                              shiny::reactive(NULL), shiny::reactive(NULL), function(...) NULL)
  }
  shiny::testServer(app, {
    p3_open(e, session, db)
    expect_match(tmx_html(output$card), "card_testmix", fixed = TRUE)
    html <- tmx_html(output$card_testmix)
    expect_match(html, "Test-mix profile", fixed = TRUE)
    expect_match(html, "Tanaka", fixed = TRUE)
    expect_match(html, "Run not measured", fixed = TRUE)                 #run 4 (alpha B/P pH 2.7)
    expect_match(html, sprintf("A-%06d", as.integer(a1$analysis_id)), fixed = TRUE)
    expect_match(html, "card_tm_radar", fixed = TRUE)
    rj <- output$card_tm_radar
    expect_match(paste(rj, collapse = ""), "scatterpolar", fixed = TRUE)
    session$userData$tmx_card_id(cid3)
    session$flushReact()
    expect_identical(tmx_html(output$card_testmix), "")
  })
  #the profile values behind the card
  pr <- e$db_testmix_card_profiles(db, cid)
  expect_identical(names(pr), "tanaka")
  expect_equal(pr$tanaka$value, c(3, 1.5, 2, 0.5, 0.4, NA))
  #the Analyses action: a row per parameter, a column per analysis; the Tanaka radar overlays the two columns
  ids <- c(a1$analysis_id, a2$analysis_id, b1$analysis_id)
  long <- e$db_testmix_analysis_params(db, ids)
  expect_setequal(unique(long$analysis_id), ids)
  expect_equal(long$value[long$analysis_id == a1$analysis_id & long$param == "alpha_CH2"], 1.5)
  expect_equal(long$value[long$analysis_id == b1$analysis_id & long$param == "k_PB"], 3.06)
  w <- e$db_testmix_params_wide(long, "en")
  expect_identical(names(w)[1:2], c("Test mix", "Parameter"))
  expect_true(sprintf("A-%06d C18-0002", as.integer(b1$analysis_id)) %in% names(w))
  expect_identical(nrow(w), 4L)                                          #run 1 (3) and run 2 (1) parameters
  expect_identical(e$db_testmix_params_wide(long, "ru")[[3]][1], "3,00")
  app2 <- function(input, output, session) {
    e$db_testmix_analyses_server(input, output, session, session, db_test_tr, function() ids)
  }
  shiny::testServer(app2, {
    p3_open(e, session, db)
    session$setInputs(tm_params = 1)
    tab <- output$tm_table
    expect_match(tab, "Hydrophobic selectivity", ignore.case = TRUE)
    expect_match(tmx_html(output$tm_radar_box), "Tanaka radar", fixed = TRUE)
    expect_match(paste(output$tm_radar, collapse = ""), "scatterpolar", fixed = TRUE)
  })
  #the radar: one closed outline per column, the reference dashed, values in the hover text
  p <- e$db_testmix_radar_plotly(pr$tanaka, "en", reference = "C18-0001")
  b <- plotly::plotly_build(p)$x$data
  expect_length(b, 1L)
  expect_identical(b[[1]]$type, "scatterpolar")
  expect_identical(b[[1]]$line$dash, "dash")
  expect_length(b[[1]]$r, 7L)
})

test_that("the Save dialog preselects purpose Other for a characterisation preset, not for SRM 870 or a plain method", {
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  ids <- db_registry_fixture(db)
  withr::local_envvar(LCQC_DB_PATH = db$path)
  tk <- lcqc_db_method_from_testmix(db, "tanaka", "2", settings = fake_settings(), summary = tmx_summary(tmx_k[["2"]]))
  srm <- lcqc_db_method_from_testmix(db, "srm870", "1", settings = fake_settings())
  plain <- lcqc_db_method_definition(db, ids$version)
  expect_identical(e$db_testmix_kind(lcqc_testmix_lineage("engelhardt", "1", "aniline")), "characterisation")
  expect_identical(e$db_testmix_kind(lcqc_testmix_lineage("srm870", "1", "toluene")), "release")
  expect_true(is.na(e$db_testmix_kind(c("x", NA))))
  cur <- new.env()
  raw <- as.raw(sample(0:255, 64, replace = TRUE))
  cur$snap <- list(header = list(format = "lcqc-analysis", format_version = 1L, lcqc_version = "1.3.0",
                                 r_version = R.version.string, saved_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
                                 saved_by = "tester", computer = "TESTPC",
                                 files = list(list(name = "run.csv", md5 = .lcqc_md5_raw(raw))),
                                 steps_done = c("infile", "baseline", "peak_detection", "integration")),
                   content = fake_content(raw = raw, file_name = "run.csv"))
  modals <- list()
  e$showModal <- function(ui, ...) { modals[[length(modals) + 1L]] <<- ui; invisible() }
  sync <- create_mock_sync()
  app <- function(input, output, session) {
    e$db_app_init(session, i18n = db_test_tr, sync = sync)
    e$db_link_server(input, output, session, sync, db_test_tr, snapshot_fun = function() cur$snap)
    e$db_save_server("db_save", sync, list(), input, session, i18n = db_test_tr, snapshot_fun = function() cur$snap)
  }
  shiny::testServer(app, {
    ud <- session$userData
    alerts <- db_test_alerts(session)
    e$db_app_start(session)
    expect_identical(ud$lcqc_db_state()$state, "ok")
    uid <- ud$lcqc_db()$uid
    session$flushReact()                     #(the button's first click must not be the observer's first run)
    purpose_of <- function(n, version) {
      ud$lcqc_db_link$armed <- if (!is.null(version)) list(version_id = version, db_uid = uid)
      ud$lcqc_db_link$serial <- "C18-0001"
      session$setInputs(db_save_button = n)
      h <- as.character(modals[[length(modals)]])
      regmatches(h, regexpr("<option value=\"[a-z_]+\" selected>", h))
    }
    expect_identical(purpose_of(1, tk$version_id), "<option value=\"other\" selected>")
    expect_identical(purpose_of(2, srm$version_id), "<option value=\"column_test\" selected>")
    expect_identical(purpose_of(3, plain$version$version_id), "<option value=\"column_test\" selected>")
    expect_identical(purpose_of(4, NULL), "<option value=\"column_test\" selected>")
    expect_identical(e$db_testmix_purpose(session, tk$version_id), "other")
    expect_null(e$db_testmix_purpose(session, srm$version_id))
  })
})
