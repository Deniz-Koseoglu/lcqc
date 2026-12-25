#The foundation of the Phase 3 screens (WP5 unit B1; design/phase3_certificates_spec.md 4.2, 6.2, 6.10, 7.2, 8): the
#Batches and Approvals pages, page badges, shared modules, search routing of the new kinds, the condition texts of the
#Phase 3 classes, tile marks, the action stubs, the background jobs (utils/db_jobs.R) and the shared helpers of
#utils/db_p3.R. testServer and plain calls only (no browser).

html_of <- function(x) as.character(x$html %||% x)

# ---- pages, badges, shared modules, search routing -----------------------------------------------------------------

test_that("ten pages; a page's badge and a shared module are used when defined", {
  e <- db_app_test_env()
  db_test_local()
  html <- as.character(e$db_ui("db", db_test_tr))
  pages <- vapply(e$LCQC_DB_PAGES, `[[`, "", "value")
  expect_identical(pages, c("columns", "batches", "analyses", "approvals", "lots", "trends", "products", "registers",
                            "trace", "settings"))
  for (p in pages) expect_match(html, sprintf('data-value="%s"', p), fixed = TRUE)
  expect_match(html, 'id="db-approvals_badge"', fixed = TRUE)
  expect_false(grepl('id="db-batches_badge"', html, fixed = TRUE))
  #(wave 2 built every page: no placeholder is left)
  expect_false(grepl("This page is not available in this version yet.", html, fixed = TRUE))
  #a badge page and a shared module, added by their functions
  n <- shiny::reactiveVal(3L)
  seen <- new.env()
  e$db_approvals_ui <- function(id, i18n) div(id = NS(id)("list"))
  e$db_approvals_server <- function(id, i18n, sync, config, main_input, main_session, active, ...) {
    moduleServer(id, function(input, output, session) list(badge = reactive(n())))
  }
  e$db_cert_dialogs_ui <- function(id, i18n) div(id = NS(id)("dialogs"))
  e$db_cert_dialogs_server <- function(id, i18n, sync, config, main_input, main_session) {
    moduleServer(id, function(input, output, session) seen$ns <- session$ns("x"))
  }
  html <- as.character(e$db_ui("db", db_test_tr))
  expect_match(html, 'id="db-approvals-list"', fixed = TRUE)
  expect_match(html, 'id="db-cert_dialogs-dialogs"', fixed = TRUE)
  shiny::testServer(e$db_server, args = db_server_args(main_tabs = "db"), {
    expect_match(seen$ns, "cert_dialogs-x$")
    expect_match(html_of(output$approvals_badge), 'data-count="3"', fixed = TRUE)
    n(0L)
    session$flushReact()
    expect_false(any(grepl("data-count", html_of(output$approvals_badge), fixed = TRUE)))
  })
})

test_that("search hits of the Phase 3 kinds go to their pages, with labels", {
  e <- db_app_test_env()
  expect_identical(vapply(c("certificate", "verify_code", "certificate_number", "batch", "batch_number", "group",
                            "group_number", "serial"), e$db_search_page, ""),
                   c(certificate = "columns", verify_code = "columns", certificate_number = "columns",
                     batch = "batches", batch_number = "batches", group = "analyses", group_number = "analyses",
                     serial = "columns"))
  expect_identical(e$db_kind_label("verify_code"), "Verification code")
  expect_identical(e$db_kind_label("batch"), "Batch number")
  expect_identical(e$db_kind_label("group"), "Replicate group")
  expect_identical(e$db_kind_label("certificate"), "Certificate number")
})

# ---- condition texts ----------------------------------------------------------------------------------------------

test_that("Phase 3 condition classes: translated by class, their codes, rules and problems in the language", {
  e <- db_app_test_env()
  tr <- function(x) paste0("<", x, ">")
  cnd <- function(cls, ...) structure(class = c(cls, "error", "condition"), list(message = "m", call = NULL, ...))
  #a refusal of the certificate rules as the package raises it
  r <- tryCatch(lcqc:::.lcqc_cert_refuse(lcqc:::.lcqc_cert_rule_rows(c("template", "basis"), c("no_template", "basis"),
                                                                      c("refuse", "ok"))), error = identity)
  expect_s3_class(r, "lcqc_cert_rules")
  for (lang in c("en", "ru")) {
    m <- e$db_condition_text(r, tr, lang = lang)
    expect_match(m$text, "<The certificate rules do not allow this.>", fixed = TRUE)
    expect_match(m$text, lcqc_labels(lang, "cert_rule")[["no_template"]], fixed = TRUE)
    expect_identical(m$type, "warning")
    expect_identical(m$class, "lcqc_cert_rules")
  }
  expect_false(grepl(lcqc_labels("en", "cert_rule")[["basis"]] %||% "@@", e$db_condition_text(r, tr)$text, fixed = TRUE))
  #a batch plan refusal as the package raises it: its code's label
  b <- tryCatch(lcqc_batch_plan(withr::local_tempdir()), error = identity)
  expect_s3_class(b, "lcqc_batch_plan")
  m <- e$db_condition_text(b, tr, lang = "tr")
  expect_match(m$text, "<The batch plan cannot be used.>", fixed = TRUE)
  expect_match(m$text, sub("[{].*$", "", lcqc_labels("tr", "batch_refusal")[[b$code]]), fixed = TRUE)
  #the code of a batch save; braces filled from the condition's fields
  lab <- lcqc_labels("en", "batch_save")[["already_saved"]]
  m <- e$db_condition_text(cnd("lcqc_batch_save", code = "already_saved"), tr)
  expect_match(m$text, "<The batch cannot be saved.>", fixed = TRUE)
  expect_match(m$text, sub("[{].*$", "", lab), fixed = TRUE)
  expect_match(e$db_cnd_detail(list(code = "x", n = 3L), "lcqc_batch_plan", "en"), "<Rule:> x|Rule: x")
  #template problems: the label of each code, else its message; warnings left out
  p <- data.frame(code = c("page_size", "zz_new", "url_long"), severity = c("error", "error", "warning"),
                  message = c("Page size A5 is not allowed.", "Something new.", "long"), stringsAsFactors = FALSE)
  m <- e$db_condition_text(cnd(c("lcqc_template_invalid", "lcqc_db_rule"), code = "template_invalid", problems = p), tr)
  expect_match(m$text, "<The certificate template is not valid.>", fixed = TRUE)
  expect_match(m$text, "Something new.", fixed = TRUE)
  expect_false(grepl("long", m$text, fixed = TRUE))
  #method problems: their (English) detail when db_rule has no label for the code
  m <- e$db_condition_text(cnd(c("lcqc_method_incomplete", "lcqc_db_rule"), code = "method_incomplete",
                               problems = data.frame(code = "zz_window", detail = "Peak 2 has no window.", confirm = FALSE)), tr)
  expect_match(m$text, "<The method version is not complete yet.>", fixed = TRUE)
  expect_match(m$text, "Peak 2 has no window.", fixed = TRUE)
  #the argument of a processing refusal; a run without results; an unknown cert code shown raw
  expect_match(e$db_condition_text(cnd("lcqc_process_args", arg = "peak_edits"), tr)$text, "<Setting:> peak_edits", fixed = TRUE)
  expect_identical(e$db_condition_text(cnd("lcqc_run_failed"), tr)$text, "<The run has no results: it cannot be saved.>")
  m <- e$db_condition_text(cnd(c("lcqc_cert_render", "lcqc_cert_error"), code = "zz_unknown"), tr)
  expect_match(m$text, "<Rule:> zz_unknown", fixed = TRUE)
  #db_handle_condition() shows the alert in the session's language
  s <- shiny::MockShinySession$new()
  e$db_app_init(s, i18n = db_test_tr)
  alerts <- db_test_alerts(s)
  s$setInputs(selected_language = "ru")
  shiny::isolate(e$db_handle_condition(r, s, state_change = FALSE))
  expect_match(alerts()[[1]]$text, lcqc_labels("ru", "cert_rule")[["no_template"]], fixed = TRUE)
  #every new class has its English text in a zz_p3 file
  keys <- unlist(lapply(list.files(file.path(shiny_app_dir, "www", "i18n"), "^zz_p3_common[.]json$", full.names = TRUE),
                        function(f) vapply(jsonlite::read_json(f)$translation, function(x) x$en, "")))
  p3 <- e$.db_cnd_texts[grepl("^lcqc_(cert|template|batch|process|method_incomplete|spec_parse|run_failed)", names(e$.db_cnd_texts))]
  expect_length(p3, 14)
  expect_true(all(p3 %in% keys))
})

# ---- tile marks, code labels ----------------------------------------------------------------------------------------

test_that("tiles carry the certificate marks and the One-off spec mark; Phase 3 codes have labels", {
  e <- db_app_test_env()
  cols <- data.frame(column_id = 1:5, serial = sprintf("TM-%04d", 1:5), status = "passed",
                     cert_state = c("issued", "pending", "review", "none", NA),
                     spec_source = c(NA, "one_off", NA, "version", NA), stringsAsFactors = FALSE)
  html <- as.character(e$db_tile_board(cols, "db-columns-tile", function(x) x))
  for (s in c("issued", "pending", "review")) expect_match(html, sprintf('data-cert="%s"', s), fixed = TRUE)
  expect_identical(lengths(regmatches(html, gregexpr("lcqc-db-cert-mark", html, fixed = TRUE))), 3L)
  expect_identical(lengths(regmatches(html, gregexpr("lcqc-db-oneoff-mark", html, fixed = TRUE))), 1L)
  expect_match(html, "TM-0001 \u00b7 Column passed \u00b7 Certificate issued", fixed = TRUE)
  expect_match(html, "Certificate waiting for approval \u00b7 One-off spec", fixed = TRUE)
  #a list without the Phase 3 columns: no marks (1.3.0 database)
  html <- as.character(e$db_tile_board(cols[, 1:3], "x", function(x) x))
  expect_false(grepl("lcqc-db-cert-mark|lcqc-db-oneoff-mark", html))
  #ship problems and document kinds of Phase 3; event actions from the package's labels
  expect_identical(e$db_code_text("ship_problem", "no_certificate"), "No issued certificate")
  expect_identical(e$db_code_text("ship_problem", "certificate_review"), "Certificate to review")
  expect_identical(e$db_code_text("ship_problem", "no_template"), "No certificate template")
  expect_identical(e$db_code_text("document_kind", "column_certificate"), "Column test certificate")
  expect_identical(e$db_code_text("action", "approve", lang = "en"), lcqc_labels("en", "event_action")[["approve"]])
  expect_identical(e$db_code_text("action", "void", lang = "ru"), lcqc_labels("ru", "event_action")[["void"]])
  expect_identical(e$db_code_text("action", "zz_future"), "zz_future")
  expect_identical(e$db_code_text("column", "recalled"), "recalled")
})

# ---- action stubs --------------------------------------------------------------------------------------------------

test_that("the Phase 3 actions exist as stubs that say 'not available yet'", {
  e <- db_app_test_env()
  s <- shiny::MockShinySession$new()
  e$db_app_init(s, i18n = db_test_tr)
  alerts <- db_test_alerts(s)
  acts <- s$userData$lcqc_db_actions
  new <- c("batch_wizard", "batch_show", "job_show", "cert_request", "cert_bulk_request", "cert_reissue", "cert_void",
           "cert_add_language", "cert_download", "cert_preview", "cert_approve", "cert_reject", "cert_withdraw",
           "cert_verify_file", "open_stored", "open_in_workbench", "arm_version")
  expect_true(all(c("open", "overlay", "apply_method", "link", "save_outbox", new) %in% names(acts)))
  expect_true(all(c("lot", "product", "version", "dry_run", "files", "workdir") %in% names(formals(acts$batch_wizard))))
  expect_true(all(c("column_id", "basis", "acks", "langs") %in% names(formals(acts$cert_request))))
  expect_true(all(c("analysis_id", "file", "batch") %in% names(formals(acts$open_in_workbench))))
  acts$batch_wizard()
  acts$cert_request(1)
  acts$arm_version(2)
  expect_length(alerts(), 3)
  expect_identical(unique(vapply(alerts(), `[[`, "", "text")), "This action is not available yet.")
})

# ---- background jobs -----------------------------------------------------------------------------------------------

test_that("db_bg_job (synchronous): runs lcqc_batch_run on 2 files, reports done/total, delivers the value; one job per kind", {
  e <- db_app_test_env()
  db_test_local()
  withr::local_options(lcqc.bg_sync = TRUE)
  d <- p3_testmix_folder(c("TM-0001", "TM-0002"))
  wd <- file.path(withr::local_tempdir(), "batches", "B1")
  p <- lcqc_batch_plan(d, serials = c("TM-0001", "TM-0002"), run_values = c(150, 150))
  s <- shiny::MockShinySession$new()
  e$db_app_init(s, i18n = db_test_tr)
  alerts <- db_test_alerts(s)
  got <- NULL
  job <- e$db_bg_job("batch_run", wd, "lcqc_batch_run", list(plan = p, method = p3_batch_method(), workdir = wd),
                     session = s, on_done = function(v) got <<- v, label = "Batch test")
  expect_s3_class(job, "lcqc_job")
  expect_s3_class(got, "lcqc_batch")
  expect_identical(got$status, "done")
  j <- shiny::isolate(e$db_bg_jobs(s))$batch_run
  expect_false(j$running)
  expect_identical(c(j$done, j$total), c(2, 2))
  expect_true(j$ok)
  expect_identical(j$label, "Batch test")
  expect_length(alerts(), 0)
  #cancel writes STOP into the job's folder (by kind)
  expect_true(e$db_bg_job_cancel("batch_run", s))
  expect_true(file.exists(file.path(wd, "STOP")))
  #a job of a kind still running is refused with an alert
  jobs <- s$userData$lcqc_jobs
  x <- jobs$batch_run
  x$running <- TRUE
  jobs$batch_run <- x
  expect_null(e$db_bg_job("batch_run", wd, "lcqc_batch_run", list(), session = s))
  expect_match(alerts()[[1]]$text, "This task is still running.", fixed = TRUE)
  #a failing job: on_error gets the condition with its class; without on_error the translated alert
  wd2 <- file.path(withr::local_tempdir(), "job2")
  err <- NULL
  fail <- function() lcqc:::.lcqc_abort("lcqc_batch_plan", "No chromatogram files were found.", code = "no_files")
  e$db_bg_job("batch_plan", wd2, fail, session = s, on_error = function(c) err <<- c)
  expect_s3_class(err, "lcqc_batch_plan")
  expect_false(shiny::isolate(e$db_bg_jobs(s))$batch_plan$ok)
  e$db_bg_job("batch_plan", wd2, fail, session = s)
  expect_match(alerts()[[2]]$text, "The batch plan cannot be used.", fixed = TRUE)
})

test_that("db_job_progress writes the state lcqc_job_status reads; the badge shows running jobs and opens job_show", {
  e <- db_app_test_env()
  wd <- withr::local_tempdir()
  f <- e$db_job_progress(wd)
  expect_identical(environment(f), globalenv())
  f(3, 10, "Approving")
  st <- lcqc_job_status(structure(list(kind = "cert_approve", workdir = wd, process = NULL), class = "lcqc_job"))
  expect_identical(c(st$done, st$total), c(3, 10))
  expect_identical(e$db_job_badge_text(list(label = "Batch B-000012", done = 7, total = 20)), "Batch B-000012: 7/20")
  expect_identical(e$db_job_badge_text(list(label = NULL, done = NA, total = NA)), "Background task")
  shown <- NULL
  shiny::testServer(function(input, output, session) {
    e$db_app_init(session, i18n = db_test_tr)
    session$userData$lcqc_db_actions$job_show <- function(kind, ...) shown <<- kind
    e$db_job_badge_server(input, output, session, db_test_tr)
  }, {
    expect_null(output$db_job_badge$html %||% NULL)
    jobs <- session$userData$lcqc_jobs
    jobs$batch_run <- list(running = TRUE, done = 7, total = 20, label = "Batch B-000012", workdir = wd)
    jobs$cert_approve <- list(running = FALSE, done = 3, total = 3, label = "Approving", workdir = wd)
    session$userData$lcqc_jobs_rev(1L)
    session$flushReact()
    h <- html_of(output$db_job_badge)
    expect_match(h, "Batch B-000012: 7/20", fixed = TRUE)
    expect_false(grepl("Approving", h, fixed = TRUE))
    session$setInputs(db_job_badge_click = "batch_run")
    expect_identical(shown, "batch_run")
  })
})

# ---- shared helpers (utils/db_p3.R) ---------------------------------------------------------------------------------

test_that("db_p3 helpers: language, labels, flags, acknowledgements, rule rows, verdict source, numbers, readiness", {
  e <- db_app_test_env()
  s <- shiny::MockShinySession$new()
  e$db_app_init(s, i18n = db_test_tr)
  expect_identical(shiny::isolate(e$db_lang(s)), "en")
  s$setInputs(selected_language = "tr")
  expect_identical(shiny::isolate(e$db_lang(s)), "tr")
  expect_identical(e$db_lang("RU"), "ru")
  expect_identical(e$db_lang("de"), "en")
  expect_identical(e$db_lang(NULL), "en")
  #labels: cached, raw code when unknown, unknown group tolerated
  expect_identical(e$db_lbl("ru", "verdict_source", c("auto", "zz")), c(lcqc_labels("ru", "verdict_source")[["auto"]], "zz"))
  expect_identical(e$db_lbl("en", "zz_no_such_group", "abc"), "abc")
  expect_identical(e$db_flag_text(c("missing:toluene", "unassigned_peak"), "en"),
                   c(paste0(lcqc_labels("en", "flag")[["missing"]], " (toluene)"), lcqc_labels("en", "flag")[["unassigned_peak"]]))
  expect_identical(e$db_flag_blocking(c("missing:toluene", "ambiguous:biphenyl", "zz_new")), c(FALSE, TRUE, TRUE))
  #acknowledgements: one box per blocking flag, defaults filled in, values by flag
  flags <- c("missing:toluene", "ambiguous:biphenyl", "unassigned_peak")
  h <- as.character(e$db_acks_ui(NS("dlg"), flags, "en", default = list(unassigned_peak = "solvent front"), tr = function(x) x))
  expect_identical(lengths(regmatches(h, gregexpr("<textarea", h, fixed = TRUE))), 2L)
  expect_match(h, 'id="dlg-ack_1"', fixed = TRUE)
  expect_match(h, "solvent front", fixed = TRUE)
  expect_null(e$db_acks_ui(NS("dlg"), "missing:toluene", "en"))
  expect_identical(e$db_acks_value(list(ack_1 = " checked by hand ", ack_2 = ""), flags),
                   list(`ambiguous:biphenyl` = "checked by hand"))
  #rule rows of lcqc_db_certificate_check(): icons by state, texts in the language
  ck <- lcqc:::.lcqc_cert_rule_rows(c("basis", "template", "verdict"), c("basis", "no_template", "verdict"),
                                    c("ok", "refuse", "warn"))
  h <- as.character(e$db_rule_rows_ui(ck, function(x) x, "ru"))
  for (st in c("ok", "refuse", "warn")) expect_match(h, sprintf('data-state="%s"', st), fixed = TRUE)
  expect_match(h, lcqc_labels("ru", "cert_rule")[["no_template"]], fixed = TRUE)
  h <- as.character(e$db_rule_rows_ui(ck, function(x) x, "en", only_problems = TRUE))
  expect_false(grepl('data-state="ok"', h, fixed = TRUE))
  expect_null(e$db_rule_rows_ui(ck[0, ], function(x) x))
  #verdict source icon, certificate mark, numbers
  expect_match(as.character(e$db_verdict_source_icon("group", "ru")), lcqc_labels("ru", "verdict_source")[["group"]], fixed = TRUE)
  expect_null(e$db_verdict_source_icon(NA))
  expect_null(e$db_cert_mark("none"))
  expect_match(as.character(e$db_cert_mark("review", function(x) x)), "Certificate to review", fixed = TRUE)
  expect_identical(e$db_fmt_num(c(0.85, NA), "ru", 2), c("0,85", ""))
  expect_identical(e$db_fmt_num(0.85, "en", 2), "0.85")
  #readiness: no database, a 1.3.0 database, read-only, writable
  r <- shiny::isolate(e$db_p3_ready(s))
  expect_identical(attr(r, "why"), "none")
  s$userData$lcqc_db(list(schema = 1L, readonly = TRUE, readonly_reason = "upgrade"))
  expect_identical(attr(shiny::isolate(e$db_p3_ready(s)), "why"), "upgrade")
  s$userData$lcqc_db(list(schema = 2L, readonly = TRUE, readonly_reason = "requested"))
  expect_identical(attr(shiny::isolate(e$db_p3_ready(s)), "why"), "readonly")
  s$userData$lcqc_db(list(schema = 2L, readonly = FALSE))
  expect_true(shiny::isolate(e$db_p3_ready(s)))
  expect_match(as.character(e$db_p3_upgrade_note(function(x) x)), "LCQC 1.4.0", fixed = TRUE)
})

# ---- i18n and help ------------------------------------------------------------------------------------------------

test_that("i18n: the texts of the B1 files are keys with EN/RU/TR; help keys and their 12 files exist", {
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  e <- db_app_test_env()
  i18n_dir <- file.path(shiny_app_dir, "www", "i18n")
  mine <- jsonlite::read_json(file.path(i18n_dir, "zz_p3_common.json"))$translation
  en <- vapply(mine, function(x) x$en, "")
  expect_false(anyDuplicated(en) > 0)
  expect_true(all(vapply(mine, function(x) nzchar(x$ru %||% "") && nzchar(x$tr %||% ""), TRUE)))
  others <- setdiff(list.files(i18n_dir, "[.]json$"), c("translation.json", "zz_p3_common.json"))
  other_en <- unlist(lapply(others, function(f) vapply(jsonlite::read_json(file.path(i18n_dir, f))$translation,
                                                       function(x) as.character(x$en %||% ""), "")))
  expect_length(intersect(en, other_en), 0)
  keys <- c(en, other_en)
  src <- file.path(shiny_app_dir, c("utils/db_p3.R", "utils/db_jobs.R"))
  txt <- unlist(lapply(src, function(f) {
    code <- paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n")
    m <- regmatches(code, gregexpr('\\btr\\(\\s*"((?:[^"\\\\]|\\\\.)*)"', code, perl = TRUE))[[1]]
    sub('"$', "", sub('^[^"]*"', "", m))
  }))
  labels <- c(txt, unname(e$.db_cnd_texts), vapply(e$DB_CERT_MARKS, `[[`, "", "label"), "One-off spec",
              vapply(c("certificate", "verify_code", "batch", "group"), e$db_kind_label, ""),
              vapply(e$LCQC_DB_PAGES, `[[`, "", "label"))
  expect_length(setdiff(labels, keys), 0)
  hf <- jsonlite::read_json(file.path(i18n_dir, "helpfiles.json"))$translation
  for (k in c("db_method_help", "db_batch_help", "db_cert_help", "db_template_help")) {
    h <- Filter(function(x) identical(x$en, paste0(k, "_en")), hf)
    expect_length(h, 1)
    expect_identical(c(h[[1]]$ru, h[[1]]$tr), paste0(k, c("_ru", "_tr")))
    for (l in c("en", "ru", "tr")) {
      expect_true(file.exists(file.path(shiny_app_dir, "help_mds", paste0(k, "_", l, ".md"))), info = paste(k, l))
    }
  }
})
