#The method editor of Phase 3 (design/phase3_certificates_spec.md 2.5, 6.1 row "Set up a product's test method", 6.3;
#WP5 unit U-METHOD): Database > Products & methods > Test methods > version detail with its Peaks, Specifications and
#Certificate sections, Approve with confirmations, New version copying the definition, the schema-1 database.
#shiny::testServer only (no browser).

meth_html <- function(x) as.character(x$html %||% x)

#The app's database files (every one of them must parse).
meth_env <- function(env = parent.frame()) db_app_test_env(env)

#The analysis "loaded in the workbench" the editor reads: the synthetic test mix (its peak table and results, a
#chromatogram) and tab 9's peak names and specification texts.
meth_current <- function(shift = 0, column_id = NULL, file = NULL) {
  f <- fake_testmix("TM-0001", shift = shift)
  ch <- utils::read.csv(f)
  mets <- c("USP", "TAN", "AH", "S5", "EMG", "As", "Tf", "SN", "NM", "RRT", "K", "RS")
  on <- stats::setNames(mets %in% c("USP", "Tf", "RS"), mets)
  sp <- stats::setNames(rep("", length(mets)), mets)
  sp[c("USP", "Tf", "RS")] <- c(">= 12000", "0.90-1.30", ">= 2.0")
  list(summary = fake_testmix_summary(shift = shift),
       bundle = list(chromatogram = data.frame(time = ch$Time, signal = ch$Signal, corrected = NA_real_)),
       tab9 = list(indices = "", names = "uracil; toluene; naphthalene; biphenyl", concs = "", metrics = on, specs = sp),
       column_id = column_id, file = file)
}

#Set the input of one cell of a grid: prefix "pk_" or "sp_", the field and the row key.
meth_set <- function(session, prefix, field, key, value) {
  a <- list(value)
  names(a) <- paste0(prefix, field, "_", key)
  do.call(session$setInputs, a)
}

meth_args <- function(vid, current = meth_current()) {
  list(i18n = db_test_tr, version = shiny::reactive(vid), active = shiny::reactive(TRUE),
       main_input = shiny::reactiveValues(), current_fun = function() current)
}

test_that("6.1 set up a product's test method: take peaks, edit, live checks, take specs, live values, save, conflict", {
  skip_if_no_db()
  e <- meth_env()
  db_test_local()
  db <- local_test_db()
  m <- lcqc_db_method_save(db, "RP test mix")
  vid <- lcqc_db_method_version_new(db, m, fake_settings(), conditions = list(mp = "ACN/water 60:40"),
                                    change_note = "first version")
  p3_fake_renderer()
  t <- lcqc_db_template_save(db, list(name = "Compact", layout = lcqc_template_layout("compact")))
  lcqc_db_template_status(db, t$tversion_id, "approved", confirm = "placeholder")
  shiny::testServer(e$db_method_editor_server, args = meth_args(vid), {
    alerts <- db_test_alerts(session)
    p3_open(e, session, db)
    ud <- session$userData
    mt <- ud$lcqc_meth
    body <- meth_html(output$body)
    for (x in c("Peaks", "Specifications", "Certificate", "Take peaks from the loaded chromatogram",
                "Take specs from tab 9", "Save the definition", "Preview certificate", "Try on files...")) {
      expect_match(body, x, fixed = TRUE)
    }
    expect_match(meth_html(output$pk_grid), "No named peaks yet.", fixed = TRUE)

    #Take peaks: tab 9's names, window tR +/- 3 %, pick flag, uracil (k < 0.3) the void marker
    session$setInputs(pk_take = 1)
    pk <- shiny::isolate(mt$peaks())
    expect_identical(pk$name, c("uracil", "toluene", "naphthalene", "biphenyl"))
    expect_identical(pk$role, c("void", "analyte", "analyte", "analyte"))
    expect_equal(pk$target, c(1, 4, 6, 9))
    expect_equal(pk$lo, c(0.97, 3.88, 5.82, 8.73))
    expect_equal(pk$hi, c(1.03, 4.12, 6.18, 9.27))
    expect_true(all(pk$pick == "flag"))
    expect_true(shiny::isolate(mt$dirty()))
    expect_match(meth_html(output$pk_grid), "pk_name_", fixed = TRUE)
    expect_match(meth_html(output$pk_ident), "Named peaks found: 4 of 4. Unassigned peaks: 0.", fixed = TRUE)
    expect_match(output$pk_plot$src %||% "", "^data:image/png", perl = TRUE)   #(windows as bands, unassigned in red)

    #edits are checked at once: a second void marker, a name used twice, an rrt peak without anchor
    k <- pk$key
    meth_set(session, "pk_", "role", k[2], "void")
    pr <- shiny::isolate(mt$problems())
    expect_true("void_count" %in% pr$code)
    expect_match(meth_html(output$problems), "More than one void marker", fixed = TRUE)
    expect_match(meth_html(output$marks), paste0("pk_role_", k[2]), fixed = TRUE)
    meth_set(session, "pk_", "role", k[2], "reference")
    meth_set(session, "pk_", "name", k[4], "Toluene")
    expect_true("name_duplicate" %in% shiny::isolate(mt$problems())$code)
    meth_set(session, "pk_", "name", k[4], "biphenyl")
    meth_set(session, "pk_", "id_by", k[4], "rrt")
    expect_true("anchor_missing" %in% shiny::isolate(mt$problems())$code)
    meth_set(session, "pk_", "id_by", k[4], "rt")
    expect_false(any(c("void_count", "name_duplicate", "anchor_missing") %in% shiny::isolate(mt$problems())$code))
    expect_identical(shiny::isolate(mt$peaks())$role[2], "reference")
    #Add peak, then remove it
    session$setInputs(pk_add = 1)
    expect_identical(nrow(shiny::isolate(mt$peaks())), 5L)
    expect_true("name_missing" %in% shiny::isolate(mt$problems())$code)
    session$setInputs(pk_del = shiny::isolate(mt$peaks())$key[5])
    expect_identical(nrow(shiny::isolate(mt$peaks())), 4L)

    #Take specs from tab 9: N (USP), Tf and Rs per peak (the void marker left out), plus the missing types
    session$setInputs(sp_take = 1)
    sp <- shiny::isolate(mt$specs())
    expect_identical(sum(sp$metric == "N_USP"), 3L)
    expect_identical(sum(sp$metric == "Tf"), 3L)
    expect_identical(sp$limits[sp$metric == "Tf"][1], "0.90-1.30")
    rs <- sp[sp$metric == "Rs_USP", , drop = FALSE]
    expect_identical(paste(rs$peak, rs$peak2), c("uracil toluene", "toluene naphthalene", "naphthalene biphenyl"))
    expect_true(all(c("k", "alpha", "pv", "n_peaks", "rt", "bp") %in% sp$metric))
    expect_false(any(sp$peak == "uracil" & sp$metric %in% c("N_USP", "Tf")))
    #the added types have no limits yet: refused before saving, with the problems listed
    expect_true("limits" %in% shiny::isolate(mt$problems())$code)
    session$setInputs(save = 1)
    expect_match(alerts()[[length(alerts())]]$text, "Correct the marked problems first:", fixed = TRUE)
    key_of <- function(metric) { s <- shiny::isolate(mt$specs()); s$key[s$metric == metric][1] }
    meth_set(session, "sp_", "limits", key_of("k"), ">= 4.0")
    meth_set(session, "sp_", "limits", key_of("bp"), "<= 180 bar")
    meth_set(session, "sp_", "limits", key_of("n_peaks"), "<= 6")
    for (mm in c("alpha", "pv", "rt")) session$setInputs(sp_del = key_of(mm))
    #a limit that cannot be read is marked
    meth_set(session, "sp_", "limits", key_of("Tf"), "1,500")
    expect_true("limit_text" %in% shiny::isolate(mt$problems())$code)
    meth_set(session, "sp_", "limits", key_of("Tf"), "0.90-1.30")
    sp <- shiny::isolate(mt$specs())
    expect_identical(sp$unit[sp$metric == "bp"], "")
    pr <- shiny::isolate(mt$problems())
    expect_false(any(pr$severity == "error" & !pr$code %in% e$DB_METH_APPROVAL_CODES), info = paste(pr$message, collapse = "; "))

    #live values on the loaded chromatogram: N 15000 passes >= 12000, Tf 1.05 passes, k of toluene (3) fails >= 4.0
    lv <- shiny::isolate(mt$live())
    sp <- shiny::isolate(mt$specs())
    ev <- lv$eval
    expect_equal(ev$pass[sp$metric == "N_USP"], c(1L, 1L, 1L))
    expect_identical(ev$pass[sp$metric == "k"], 0L)
    expect_identical(ev$value_printed[sp$metric == "Tf"][1], "1.05")
    live_html <- meth_html(output$sp_live)
    expect_match(live_html, "Pass", fixed = TRUE)
    expect_match(live_html, "Fail", fixed = TRUE)

    #a %RSD row: the limits at n = 3..6 and the rsdmax note; the rule forces 2 decimals
    session$setInputs(sp_add = 1)
    kr <- tail(shiny::isolate(mt$specs())$key, 1)
    meth_set(session, "sp_", "metric", kr, "rsd_area")
    meth_set(session, "sp_", "peak", kr, "naphthalene")
    meth_set(session, "sp_", "limit_rule", kr, "rsdmax")
    meth_set(session, "sp_", "rule_b", kr, 2)
    sp <- shiny::isolate(mt$specs())
    expect_equal(sp$decimals[sp$key == kr], 2)
    live_html <- meth_html(output$sp_live)
    expect_match(live_html, "0.41 / 0.59 / 0.73 / 0.85", fixed = TRUE)
    expect_match(live_html, "%RSDmax (harmonised pharmacopoeias) is meant", fixed = TRUE)
    expect_true("replicates" %in% shiny::isolate(mt$problems())$code)   #(approval needs >= 3 injections)

    #certificate choices
    expect_match(meth_html(output$cert_form), "Compact", fixed = TRUE)
    session$setInputs(cf_wl = "UV 254 nm", cf_mix = "Uracil, toluene, naphthalene, biphenyl", cf_replicates = 3,
                      cf_asym = "Tf", cf_plate = "N_USP", cf_res = "Rs_USP", cf_template = as.character(t$template_id),
                      cf_bp_unit = "bar", cf_bp_corr = TRUE, cf_unassigned = 0.3)
    expect_false(any(c("replicates", "wl_missing") %in% shiny::isolate(mt$problems())$code))

    #Save: one write with the row_version the editor was filled from
    session$setInputs(save = 2)
    expect_false(shiny::isolate(mt$dirty()))
    d <- lcqc_db_method_definition(db, vid)
    expect_identical(d$peaks$name, c("uracil", "toluene", "naphthalene", "biphenyl"))
    expect_identical(d$peaks$role, c("void", "reference", "analyte", "analyte"))
    expect_identical(nrow(d$specs), nrow(shiny::isolate(mt$specs())))
    expect_equal(d$specs$upper[d$specs$metric == "bp"], 180)
    expect_identical(d$specs$unit[d$specs$metric == "bp"], "bar")
    expect_identical(d$specs$limit_rule[d$specs$metric == "rsd_area"], "rsdmax")
    expect_identical(d$conditions$wl, "UV 254 nm")
    expect_true(isTRUE(d$conditions$bp_corrected))
    expect_identical(d$cert$replicates, 3L)
    expect_identical(as.numeric(d$cert$cert_template_id), as.numeric(t$template_id))
    expect_equal(d$cert$unassigned_max_pct, 0.3)
    expect_identical(d$version$status, "draft")
    #the editor was reloaded from the database: the same rows
    expect_identical(shiny::isolate(mt$peaks())$uid, d$peaks$uid)

    #a conflict: another computer saved meanwhile
    lcqc_db_method_definition_save(db, vid, cert = list(mix = "changed elsewhere"), row_version = NULL)
    session$setInputs(cf_mix = "mine")
    session$setInputs(save = 3)
    expect_match(alerts()[[length(alerts())]]$text, "changed on another computer", fixed = TRUE)
    expect_identical(lcqc_db_method_definition(db, vid)$conditions$mix, "changed elsewhere")
    session$setInputs(revert = 1)
    expect_identical(shiny::isolate(mt$cert())$mix, "changed elsewhere")
    expect_false(shiny::isolate(mt$dirty()))

    #Try on files...: the batch wizard in dry-run mode with this version
    called <- NULL
    ud$lcqc_db_actions$batch_wizard <- function(...) called <<- list(...)
    session$setInputs(try_files = 1)
    expect_identical(called$version, vid)
    expect_true(isTRUE(called$dry_run))

    #Preview certificate: a PDF (watermarked, not numbered); without a linked column the sample certificate
    session$setInputs(preview = 1)
    expect_identical(ud$lcqc_db_modal, "method_preview")
    expect_true(file.exists(ud$lcqc_meth_preview))
    expect_gte(p3_render_calls$n, 1L)
    expect_true(isTRUE(p3_render_calls$last$preview))
    expect_null(p3_render_calls$last$payload$number)
  })
})

test_that("Preview certificate of the loaded analysis for its linked column under the saved definition", {
  skip_if_no_db()
  e <- meth_env()
  db_test_local()
  db <- local_test_db()
  fx <- p3_app_fixture(db, n = 1)
  p3_fake_renderer()
  #a draft of the fixture's method (copied definition) and the loaded file of column TM-0001
  v2 <- lcqc_db_method_version_new(db, fx$method, fake_settings(), change_note = "draft")
  f <- fake_lcqc()
  sm <- .lcqc_read_for_record(f)$summary
  tm <- fake_testmix_summary()
  sm$peaks <- tm$peaks
  sm$results <- tm$results
  cur <- meth_current(column_id = fx$columns[["TM-0001"]], file = f)
  cur$summary <- sm
  shiny::testServer(e$db_method_editor_server, args = meth_args(v2, cur), {
    p3_open(e, session, db)
    ud <- session$userData
    expect_identical(nrow(shiny::isolate(ud$lcqc_meth$peaks())), 4L)   #(copied from the approved version)
    session$setInputs(preview = 1)
    expect_identical(ud$lcqc_db_modal, "method_preview")
    expect_true(file.exists(ud$lcqc_meth_preview))
    p <- p3_render_calls$last$payload
    expect_true(isTRUE(p3_render_calls$last$preview))
    expect_null(p$number)
    expect_identical(p$column$serial %||% p$column_serial %||% NA_character_, "TM-0001")
  })
})

test_that("Approve with confirmations; approved read-only; New version from current settings copies the definition", {
  skip_if_no_db()
  e <- meth_env()
  db_test_local()
  db <- local_test_db()
  m <- lcqc_db_method_save(db, "RP test mix")
  vid <- lcqc_db_method_version_new(db, m, fake_settings(), conditions = list(wl = "UV 254 nm"), change_note = "v1")
  pk <- fake_method_peaks()
  pk$pick[3] <- "largest"   #(naphthalene carries release specifications: approval asks for a confirmation)
  sp <- fake_method_specs()
  sp$peak <- pk$name[sp$peak_id]
  sp$peak2 <- pk$name[sp$peak2_id]
  lcqc_db_method_definition_save(db, vid, peaks = pk[, c("seq", "name", "role", "id_by", "target", "lo", "hi", "pick")],
                                 specs = sp[, c("seq", "metric", "peak", "peak2", "lower", "upper", "decimals", "severity")],
                                 row_version = NULL)
  args <- p3_page_args()
  args$settings_fun <- function() fake_settings()
  args$current_fun <- function() meth_current()
  shiny::testServer(e$db_products_server, args = args, {
    alerts <- db_test_alerts(session)
    p3_open(e, session, db)
    ud <- session$userData
    session$setInputs(tab = "methods", m_table_rows_selected = 1)
    session$setInputs(v_table_rows_selected = 1)
    mt <- ud$lcqc_meth
    expect_identical(nrow(shiny::isolate(mt$peaks())), 4L)
    pr <- shiny::isolate(mt$problems())
    expect_identical(pr$severity[pr$code == "pick_not_flag"], "warning")
    expect_match(meth_html(output$`meth-problems`), "Approval asks for a confirmation:", fixed = TRUE)
    #unsaved edits block Approve
    session$setInputs(`meth-cf_mix` = "test mix B")
    session$setInputs(v_approve = 1)
    expect_match(alerts()[[length(alerts())]]$text, "Save or undo the changes", fixed = TRUE)
    session$setInputs(`meth-revert` = 1)
    #Approve -> the confirmation dialog lists the point; confirmed -> approved, the confirmation in the event
    session$setInputs(v_approve = 2)
    expect_identical(ud$lcqc_db_modal, "version_approve")
    session$setInputs(v_approve_ok = 1)
    expect_identical(ud$lcqc_db_modal, "version_confirm")
    expect_identical(lcqc_db_list(db, "method_version")$status, "draft")
    session$setInputs(v_confirm_ok = 1)
    expect_match(alerts()[[length(alerts())]]$text, "Tick each point", fixed = TRUE)
    session$setInputs(v_confirm = "pick_not_flag", v_confirm_ok = 2)
    expect_identical(lcqc_db_list(db, "method_version")$status, "approved")
    ev <- lcqc_db_history(db, "method_version", vid)
    st <- ev[ev$action == "status", , drop = FALSE]
    expect_match(st$detail[nrow(st)], "pick_not_flag", fixed = TRUE)
    #approved: read-only, no Save, no Take, no Try on files
    session$flushReact()
    body <- meth_html(output$`meth-body`)
    expect_false(grepl("Save the definition", body, fixed = TRUE))
    expect_false(grepl("Take peaks", body, fixed = TRUE))
    expect_match(meth_html(output$`meth-state_note`), "An approved version cannot be changed", fixed = TRUE)
    expect_false(grepl("<input", meth_html(output$`meth-pk_grid`), fixed = TRUE))
    expect_match(meth_html(output$`meth-pk_grid`), "naphthalene", fixed = TRUE)
    expect_match(meth_html(output$`meth-cert_form`), "UV 254 nm", fixed = TRUE)
    #an edit sent anyway changes nothing
    session$setInputs(`meth-save` = 1)
    expect_identical(lcqc_db_method_definition(db, vid)$version$row_version,
                     lcqc_db_get(db, "method_version", vid)$row_version)
    #New version from current settings copies peaks (same lineage), specifications and certificate choices
    session$setInputs(v_new = 1)
    session$setInputs(vf_mp = "", vf_flow = "", vf_temp = "", vf_inj = "", vf_sp = "", vf_note = "v2", vf_save = 1)
    vs <- lcqc_db_list(db, "method_version", include_inactive = TRUE)
    v2 <- vs$version_id[vs$version_no == 2]
    d1 <- lcqc_db_method_definition(db, vid)
    d2 <- lcqc_db_method_definition(db, v2)
    expect_identical(d2$version$status, "draft")
    expect_identical(d2$peaks$lineage_uid, d1$peaks$lineage_uid)
    expect_identical(nrow(d2$specs), nrow(d1$specs))
    expect_identical(d2$conditions$wl, "UV 254 nm")
    #the new draft opens editable
    session$setInputs(v_table_rows_selected = 1)   #(newest first)
    expect_match(meth_html(output$`meth-body`), "Save the definition", fixed = TRUE)
  })
})

test_that("a 1.3.0 database (schema 1): the version detail shows the upgrade note and no Phase 3 fields", {
  skip_if_no_db()
  e <- meth_env()
  db_test_local()
  src <- db_fixture("db-1.3.0.sqlite")
  skip_if_not(file.exists(src), "fixtures/db/db-1.3.0.sqlite not made yet")
  dir <- file.path(withr::local_tempdir(pattern = "lcqc130"), "LCQC Database")
  dir.create(file.path(dir, "lcqc-archive"), recursive = TRUE)
  dir.create(file.path(dir, "lcqc-backups"))
  stopifnot(file.copy(src, file.path(dir, "lcqc.sqlite")))
  old <- lcqc_db_open(file.path(dir, "lcqc.sqlite"), actor = test_db_actor())
  expect_identical(old$readonly_reason, "upgrade")
  args <- p3_page_args()
  args$current_fun <- function() meth_current()
  shiny::testServer(e$db_products_server, args = args, {
    alerts <- db_test_alerts(session)
    p3_open(e, session, old, state = "upgrade")
    session$setInputs(tab = "methods", m_table_rows_selected = 1)
    session$setInputs(v_table_rows_selected = 1)
    expect_match(meth_html(output$v_detail), "v1", fixed = TRUE)
    expect_match(meth_html(output$`meth-body`), "LCQC 1.4.0", fixed = TRUE)
    expect_false(grepl("Take peaks", meth_html(output$`meth-body`), fixed = TRUE))
    expect_length(alerts(), 0)
  })
})

test_that("i18n: the method editor's texts have EN/RU/TR, no English key repeated in another file; help in three languages", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  i18n_dir <- file.path(shiny_app_dir, "www", "i18n")
  files <- setdiff(list.files(i18n_dir, "[.]json$"), "translation.json")
  one <- function(x) if (is.null(x) || !length(x)) NA_character_ else as.character(x)[1]
  read <- function(f) {
    tr <- jsonlite::read_json(file.path(i18n_dir, f), simplifyVector = FALSE)$translation
    data.frame(file = rep(f, length(tr)), en = vapply(tr, function(x) one(x$en), ""), ru = vapply(tr, function(x) one(x$ru), ""),
               tr = vapply(tr, function(x) one(x$tr), ""), stringsAsFactors = FALSE)
  }
  entries <- do.call(rbind, lapply(files, read))
  mine <- entries[entries$file == "zz_p3_method.json", , drop = FALSE]
  expect_gt(nrow(mine), 20)
  expect_false(any(is.na(mine$ru) | !nzchar(mine$ru) | is.na(mine$tr) | !nzchar(mine$tr)))
  expect_false(anyDuplicated(mine$en) > 0)
  others <- entries[entries$file != "zz_p3_method.json", , drop = FALSE]
  expect_length(intersect(mine$en, others$en), 0)
  #every literal text of the editor and of the products page is a key somewhere
  src <- file.path(shiny_app_dir, c("server_modules/db_method_editor_server.R", "ui_modules/db_method_editor_ui.R",
                                    "server_modules/db_products_server.R", "ui_modules/db_products_ui.R"))
  txt <- unlist(lapply(src, function(f) {
    code <- paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n")
    m <- regmatches(code, gregexpr('\\b(trp?|i18n\\$t)\\(\\s*"((?:[^"\\\\]|\\\\.)*)"', code, perl = TRUE))[[1]]
    sub('"$', "", sub('^[^"]*"', "", m))
  }))
  txt <- unique(vapply(txt, function(s) eval(parse(text = paste0('"', s, '"'))), ""))
  e <- meth_env()
  heads <- unique(c(e$DB_METH_PK_HEAD, e$DB_METH_SP_HEAD, e$DB_METH_RSDMAX_NOTE))
  missing <- setdiff(c(txt, heads), entries$en)
  expect_length(missing, 0)
  if (length(missing)) message("Missing translations: ", paste(missing, collapse = " | "))
  #help: three files with a real text, keys in helpfiles.json
  for (l in c("en", "ru", "tr")) {
    f <- file.path(shiny_app_dir, "help_mds", paste0("db_method_help_", l, ".md"))
    expect_true(file.exists(f))
    expect_gt(length(readLines(f, encoding = "UTF-8", warn = FALSE)), 20)
  }
  hf <- jsonlite::read_json(file.path(i18n_dir, "helpfiles.json"))$translation
  expect_length(Filter(function(x) identical(x$en, "db_method_help_en"), hf), 1)
})

test_that("Approve of a version with information specifications only says that its tests never pass (LCQC 1.4.0)", {
  skip_if_no_db()
  e <- meth_env()
  db_test_local()
  db <- local_test_db()
  s <- list(peaks = data.frame(peak_no = 1:5, rt = c(1, 3, 4.1, 6.2, 7.5), area = c(5, 40, 35, 20, 30)),
            results = data.frame(metric = "k", peak_no = 1:5, peak2_no = 0L, value = c(0, 2, 3.1, 5.2, 6.5)))
  m <- lcqc_db_method_from_testmix(db, "srm870", "1", settings = fake_settings(), summary = s)
  shown <- new.env()
  shown$ui <- list()
  e$showModal <- function(ui, ...) { shown$ui[[length(shown$ui) + 1L]] <- ui; invisible() }
  args <- p3_page_args()
  args$settings_fun <- function() fake_settings()
  args$current_fun <- function() meth_current()
  shiny::testServer(e$db_products_server, args = args, {
    alerts <- db_test_alerts(session)
    p3_open(e, session, db)
    ud <- session$userData
    session$setInputs(tab = "methods", m_table_rows_selected = 1)
    session$setInputs(v_table_rows_selected = 1)
    session$setInputs(v_approve = 1)
    expect_identical(ud$lcqc_db_modal, "version_approve")
    expect_match(meth_html(shown$ui[[length(shown$ui)]]), "information specifications only", fixed = TRUE)
    session$setInputs(v_approve_ok = 1)
    expect_identical(lcqc_db_get(db, "method_version", m$version_id)$status, "approved")
  })
})
