#Helpers for the app tests of Phase 3 (WP5; shiny::testServer, no browser). They build on helper-db.R, helper-p3.R and
#helper-shiny-db.R. Later units put further helpers in their own test files.
#
#  p3_app_fixture(db, n = 20)      a product line, a product with the test-mix method as its default method, a lot, n
#                                  columns (TM-0001 ...), the approved method version of fake_method() (4 peaks,
#                                  8 specs) with the test actor as signatory, and an approved column template made from
#                                  lcqc_template_layout("compact") (approved with confirm = "placeholder") set as the
#                                  default template. Returns list(line, product, lot, columns (ids named by serial),
#                                  method, version, fm (fake_method()'s list), template, tversion, signatory).
#  p3_testmix_folder(serials, ..., shift)   a temporary folder with one synthetic test-mix file per serial, <serial>.csv
#                                  (shift: one per file, default 0.001, 0.002, ...; '...' to fake_testmix(): impurity, split,
#                                  noise). Returns the folder.
#  p3_saved_pass(db, serial, version)   records a passing test-mix analysis of the column against the version (back
#                                  pressure 150 bar); returns lcqc_db_record()'s result.
#  p3_fake_renderer(env)           mocks the certificate drawing (.lcqc_cert_render) with a one-page PDF for speed; the
#                                  calls are counted in p3_render_calls$n (last call in $last).
#  p3_page_args(active, lang, main_tabs)   the arguments of a page server db_<page>_server() for testServer.
#  p3_open(e, session, db, state)  makes 'db' the session's open database (as the app does after connecting).
#  p3_batch_method()               a method definition for lcqc_batch_run() on the synthetic files (S/N filter 10).

p3_app_fixture <- function(db, n = 20) {
  line <- lcqc_db_line_save(db, list(name = "Test columns", serial_pattern = "TM-####"))
  login <- db$actor$login
  fm <- fake_method(db, signatory = login)
  product <- lcqc_db_product_save(db, list(part_number = "TM-150", name = "Test column 150 x 4.6 mm", line = line,
                                           length_mm = 150, id_mm = 4.6, particle_um = 5, default_method = fm$method))
  lot <- lcqc_db_lot_save(db, list(lot_number = "L-TM1", line = line))
  cols <- lcqc_db_columns_add(db, sprintf("TM-%04d", seq_len(n)), product = product, lot = lot)
  t <- lcqc_db_template_save(db, list(name = "Compact column certificate", layout = lcqc_template_layout("compact")))
  lcqc_db_template_status(db, t$tversion_id, "approved", confirm = "placeholder")
  lcqc_db_cert_settings(db, list(default_template = t$template_id), reason = "set up")
  list(line = line, product = product, lot = lot, columns = stats::setNames(cols$column_id, cols$serial),
       method = fm$method, version = fm$version, fm = fm, template = t$template_id, tversion = t$tversion_id,
       signatory = login)
}

p3_testmix_folder <- function(serials, ..., shift = NULL, dir = NULL, env = parent.frame()) {
  if (is.null(dir)) dir <- withr::local_tempdir(pattern = "p3mix", .local_envir = env)
  #(each file its own small shift, so that no two files are the same: a batch plan refuses a file given twice)
  shift <- if (is.null(shift)) 0.001 * seq_along(serials) else rep_len(shift, length(serials))
  for (i in seq_along(serials)) fake_testmix(serials[i], shift = shift[i], file = file.path(dir, paste0(serials[i], ".csv")), ...)
  dir
}

p3_saved_pass <- function(db, serial, version) {
  rec_testmix(db, serial, method_version = version, run_values = list(bp = 150))
}

p3_render_calls <- new.env()
p3_fake_renderer <- function(env = parent.frame()) {
  p3_render_calls$n <- 0L
  fake <- function(payload, file, lang, chrom = NULL, logo = NULL, images = NULL, preview = FALSE) {
    p3_render_calls$n <- p3_render_calls$n + 1L
    p3_render_calls$last <- list(payload = payload, lang = lang, preview = preview)
    grDevices::pdf(file, width = 8.27, height = 11.69)
    grid::grid.newpage()
    grid::grid.text(paste(payload$number, "rev", payload$revision, lang, payload$verify_code))
    grDevices::dev.off()
    invisible(file)
  }
  testthat::local_mocked_bindings(.lcqc_cert_render = fake, .package = "lcqc", .env = env)
}

p3_page_args <- function(active = TRUE, lang = "en", main_tabs = "db", env = parent.frame()) {
  #(create_mock_sync() is in setup-shiny.R: testthat::test_local() sources the helpers into the package namespace and
  #the setup files into the test environment, so it is found from the caller, as db_server_args() does)
  list(i18n = db_test_tr, sync = get("create_mock_sync", envir = env)(), config = list(),
       main_input = shiny::reactiveValues(main_tabs = main_tabs, selected_language = lang), main_session = NULL,
       active = shiny::reactive(active))
}

p3_open <- function(e, session, db, state = "ok") {
  e$db_app_init(session, i18n = db_test_tr)
  session$userData$lcqc_db(db)
  e$db_state_set(session, state, path = db$path, source = "user", reason = db$readonly_reason, db_uid = db$uid)
  session$flushReact()
  invisible(session)
}

p3_batch_method <- function() {
  list(version_uid = "MV-P3", settings = list(lcqc_version = "1.3.0", pdet = list(rej = list(sn = list(value = 10)))),
       peaks = fake_method_peaks(), specs = fake_method_specs(), cert = list(unassigned_max_pct = 0.5),
       conditions = list(bp_unit = "bar", wl = "UV 254 nm"), replicate_stat = "mean")
}
