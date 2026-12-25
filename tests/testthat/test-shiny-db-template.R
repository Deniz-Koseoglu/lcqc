#Certificate templates in the app (WP5 unit U-TPL; design/phase3_certificates_spec.md 5.3, 6.4): the layout helpers,
#the list (first use, New, Import), the layout editor (add / remove / reorder by the order input and by Move up / Move
#down, width, field order, every block type's settings, undo / redo, template settings, the debounced live preview and a
#click on it, Save draft with row_version and the conflict message, Approve blocked by problems, Approve with the
#placeholder confirmation, New version, Export / Import round trip, logo and image uploads) and a 1.3.0 database.
#shiny::testServer only (no browser).

html_of <- function(x) as.character(x$html %||% x)
tpl_ed <- function(session) session$userData$lcqc_tpl$ed
tpl_types <- function(lay) vapply(lay$blocks, `[[`, "", "type")
tpl_set <- function(session, id, value) do.call(session$setInputs, stats::setNames(list(value), id))
tpl_file_input <- function(path, name = basename(path)) {
  data.frame(name = name, size = file.size(path), type = "", datapath = path, stringsAsFactors = FALSE)
}
tpl_png <- function() {
  f <- tempfile(fileext = ".png")
  grDevices::png(f, width = 40, height = 20)
  graphics::par(mar = c(0, 0, 0, 0))
  graphics::plot.new()
  graphics::rect(0, 0, 1, 1, col = "steelblue")
  grDevices::dev.off()
  f
}
tpl_svg <- function() {
  f <- tempfile(fileext = ".png")
  writeLines("<svg xmlns='http://www.w3.org/2000/svg'></svg>", f)
  f
}

# ---- the layout helpers -------------------------------------------------------------------------------------------------

test_that("layout helpers: blank and starting layouts, add / remove / reorder / move / width, paths, URL tokens", {
  e <- db_app_test_env()
  blank <- e$db_tpl_start_layout("blank")
  expect_identical(tpl_types(blank), c("header", "specs", "result", "release"))
  expect_true(lcqc::lcqc_template_validate(blank)$ok)
  for (s in c("compact", "detailed", "bilingual")) expect_true(lcqc::lcqc_template_validate(e$db_tpl_start_layout(s))$ok)
  r <- e$db_tpl_add(blank, "chromatogram", after = "b1")
  expect_identical(r$id, "b5")
  expect_identical(tpl_types(r$layout)[2], "chromatogram")
  r2 <- e$db_tpl_add(r$layout, "text", at = 1)
  expect_identical(tpl_types(r2$layout)[1], "text")
  l <- e$db_tpl_reorder(r2$layout, c("b1", "b6"))
  expect_identical(e$db_tpl_ids(l)[1:2], c("b1", "b6"))
  l <- e$db_tpl_move(l, "b6", "down")
  expect_identical(e$db_tpl_ids(l)[3], "b6")
  l <- e$db_tpl_move(l, e$db_tpl_ids(l)[1], "up")
  expect_identical(e$db_tpl_ids(l)[1], "b1")
  l <- e$db_tpl_toggle_width(l, "b5")
  expect_identical(l$blocks[[e$db_tpl_pos(l, "b5")]]$width, "half")
  l <- e$db_tpl_remove(l, "b5")
  expect_true(is.na(e$db_tpl_pos(l, "b5")))
  #paths: set, read, remove a language
  l <- e$db_tpl_set(l, list("blocks", 1L, "heading", "ru"), "\u0428\u0430\u043f\u043a\u0430")
  expect_identical(e$db_tpl_get(l, list("blocks", 1L, "heading", "ru")), "\u0428\u0430\u043f\u043a\u0430")
  l <- e$db_tpl_set(l, list("page", "margins_mm", 2L), 20)
  expect_equal(l$page$margins_mm[2], 20)
  l <- e$db_tpl_set(l, list("blocks", 1L, "heading", "ru"), NULL)
  expect_null(e$db_tpl_get(l, list("blocks", 1L, "heading", "ru")))
  expect_true(e$db_tpl_same(c("a", "b"), list("a", "b")))
  expect_true(e$db_tpl_same(9L, 9))
  expect_false(e$db_tpl_same(c("a", "b"), c("b", "a")))
  expect_identical(e$db_tpl_url_expand("https://x.example/c?sn={serial}&pn={part_number}&n={number}", list(serial = "TM 1", part_number = "P/1")),
                   "https://x.example/c?sn=TM%201&pn=P%2F1&n={number}")
  #a sortable checklist: the checked boxes first, in the order given
  h <- as.character(e$db_tpl_items_input("x", "Fields", c("a", "b", "c"), selected = c("c", "a")))
  expect_lt(regexpr('data-id="c"', h), regexpr('data-id="a"', h))
  expect_lt(regexpr('data-id="a"', h), regexpr('data-id="b"', h))
  expect_match(h, "lcqc-sortable", fixed = TRUE)
})

test_that("every block type of a column certificate can be added, every setting written and the layout validated", {
  e <- db_app_test_env()
  lay <- e$db_tpl_start_layout("blank")
  for (t in setdiff(e$db_tpl_types("column"), c("header", "specs", "result", "release"))) {
    lay <- e$db_tpl_add(lay, t)$layout
  }
  png <- tpl_png()
  sample_value <- function(s) {
    switch(s$type, text = "x", text_lang = paste0("T-", s$lang), lines_lang = c("one", "two"), num = s$min + 1,
           int = 1L, lgl = TRUE, chr = names(s$choices)[length(s$choices)], items = rev(s$choices)[1:2], NULL)
  }
  for (i in seq_along(lay$blocks)) {
    b <- lay$blocks[[i]]
    for (s in e$db_tpl_block_specs(b$type)) {
      if (s$type %in% c("source_entity", "source_attr")) next
      if (identical(s$type, "file")) {
        lay$blocks[[i]]$file <- png
        next
      }
      v <- sample_value(s)
      if (is.null(v)) next
      lay <- e$db_tpl_set(lay, c(list("blocks", i), s$path), v)
    }
  }
  fi <- which(tpl_types(lay) == "field")
  lay$blocks[[fi]]$source <- "lot_property.coating"
  v <- lcqc::lcqc_template_validate(lay)
  bad <- v$problems[v$problems$severity == "error", , drop = FALSE]
  expect_identical(nrow(bad), 0L, info = paste(bad$code, bad$message, collapse = "; "))
  expect_false(any(v$problems$code == "unknown_key"))
  #the settings landed where the drawing code reads them
  ch <- v$layout$blocks[[which(tpl_types(v$layout) == "chromatogram")]]
  expect_identical(ch$label_peaks, "none")
  expect_identical(ch$x_range, "method")
  pk <- v$layout$blocks[[which(tpl_types(v$layout) == "peaks")]]
  expect_identical(pk$labels$rt$tr, "T-tr")
  expect_identical(v$layout$blocks[[1]]$heading$ru, "T-ru")
  #template settings likewise
  lay2 <- e$db_tpl_start_layout("compact")
  for (s in e$db_tpl_ts_specs()) {
    v2 <- switch(s$key, lang_default = "en", lang_allowed = c("en", "ru"), accent = "#112233", fail_col = "#AA0000",
                 limit_col = "#0000AA", lookup_url = "https://www.example.com/c?sn={serial}",
                 deviation_print = "none", sample_value(s))
    if (is.null(v2)) next
    lay2 <- e$db_tpl_set(lay2, s$path, v2)
  }
  v2 <- lcqc::lcqc_template_validate(lay2)
  expect_identical(sum(v2$problems$severity == "error"), 0L, info = paste(v2$problems$message, collapse = "; "))
  expect_false(any(v2$problems$code == "unknown_key"))
})

# ---- the module -----------------------------------------------------------------------------------------------------------

test_that("first use: 'LCQC default' (draft) is created and made the default template; the banner asks to approve one", {
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  shiny::testServer(e$db_templates_server, args = p3_page_args(), {
    p3_open(e, session, db)
    tl <- lcqc_db_templates(db)
    expect_identical(tl$name, "LCQC default")
    expect_identical(tl$status, "draft")
    expect_identical(lcqc_db_cert_settings(db)$default_template, "LCQC default")
    h <- html_of(output$list_view)
    expect_match(h, "No certificate template is approved yet.", fixed = TRUE)
    expect_match(h, "LCQC default", fixed = TRUE)
    expect_match(h, "(default)", fixed = TRUE)
    #not created twice
    session$flushReact()
    expect_identical(nrow(lcqc_db_templates(db)), 1L)
  })
})

test_that("editor: new from a layout; add, remove, reorder, move, width, field order; undo / redo; settings; preview; save", {
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  lcqc_db_template_save(db, list(name = "Existing", layout = lcqc_template_layout("compact")))
  shiny::testServer(e$db_templates_server, args = p3_page_args(), {
    alerts <- db_test_alerts(session)
    p3_open(e, session, db)
    ed <- tpl_ed(session)
    #New: name required, then created from the compact layout and opened
    session$setInputs(new = 1)
    expect_identical(session$userData$lcqc_db_modal, "tpl_new")
    session$setInputs(nt_name = "", nt_start = "compact", nt_ok = 1)
    expect_match(alerts()[[length(alerts())]]$text, "Give the template a name.", fixed = TRUE)
    session$setInputs(nt_name = "Our column certificate", nt_ok = 2)
    expect_null(session$userData$lcqc_db_modal)
    expect_identical(ed$name, "Our column certificate")
    expect_identical(ed$status, "draft")
    n0 <- length(ed$layout$blocks)
    ids0 <- e$db_tpl_ids(ed$layout)
    expect_match(html_of(output$cards), sprintf('data-input="%s"', session$ns("order")), fixed = TRUE)
    #add a text block after the selected (first) block
    session$setInputs(sel = ids0[1])
    session$setInputs(add_block = list(type = "text", at = NULL))
    expect_length(ed$layout$blocks, n0 + 1L)
    expect_identical(ed$layout$blocks[[2]]$type, "text")
    new_id <- ed$layout$blocks[[2]]$id
    expect_identical(ed$sel, new_id)
    #a block allowed once is refused
    session$setInputs(add_block = list(type = "result", at = 3))
    expect_length(ed$layout$blocks, n0 + 1L)
    #dropped from the palette at a position
    session$setInputs(add_block = list(type = "spacer", at = 1))
    expect_identical(ed$layout$blocks[[1]]$type, "spacer")
    sp <- ed$layout$blocks[[1]]$id
    #remove
    session$setInputs(remove = sp)
    expect_true(is.na(e$db_tpl_pos(ed$layout, sp)))
    #reorder by the order input (drag and drop) and by Move up / Move down (the keyboard way)
    ids <- e$db_tpl_ids(ed$layout)
    session$setInputs(order = c(ids[3], ids[1], ids[2], ids[-(1:3)]))
    expect_identical(e$db_tpl_ids(ed$layout)[1:3], ids[c(3, 1, 2)])
    session$setInputs(move = list(id = ids[3], dir = "down"))
    expect_identical(e$db_tpl_ids(ed$layout)[1:2], ids[c(1, 3)])
    session$setInputs(move = list(id = ids[3], dir = "up"))
    expect_identical(e$db_tpl_ids(ed$layout)[1], ids[3])
    #width toggle
    col_id <- ed$layout$blocks[[which(tpl_types(ed$layout) == "column")]]$id
    session$setInputs(width = col_id)
    expect_identical(ed$layout$blocks[[e$db_tpl_pos(ed$layout, col_id)]]$width, "full")
    session$setInputs(width = col_id)
    expect_identical(ed$layout$blocks[[e$db_tpl_pos(ed$layout, col_id)]]$width, "half")
    #the column block's fields: chosen and ordered by the sortable checklist
    session$setInputs(sel = col_id)
    expect_match(html_of(output$block_settings), session$ns(paste0("bs__", col_id, "__fields")), fixed = TRUE)
    tpl_set(session, paste0("bs__", col_id, "__fields"), c("serial", "product", "lot"))
    expect_identical(unlist(ed$layout$blocks[[e$db_tpl_pos(ed$layout, col_id)]]$fields), c("serial", "product", "lot"))
    #a heading (English first: it is every language's fallback) in Russian, and the chromatogram height
    tpl_set(session, paste0("bs__", col_id, "__heading_en"), "Column")
    tpl_set(session, paste0("bs__", col_id, "__heading_ru"),"\u041a\u043e\u043b\u043e\u043d\u043a\u0430")
    expect_identical(ed$layout$blocks[[e$db_tpl_pos(ed$layout, col_id)]]$heading$ru, "\u041a\u043e\u043b\u043e\u043d\u043a\u0430")
    ch_id <- ed$layout$blocks[[which(tpl_types(ed$layout) == "chromatogram")]]$id
    session$setInputs(sel = ch_id)
    tpl_set(session, paste0("bs__", ch_id, "__height_mm"), 55)
    expect_equal(ed$layout$blocks[[e$db_tpl_pos(ed$layout, ch_id)]]$height_mm, 55)
    #undo / redo
    session$setInputs(undo = 1)
    expect_equal(ed$layout$blocks[[e$db_tpl_pos(ed$layout, ch_id)]]$height_mm, 40)
    session$setInputs(undo = 2)
    expect_null(ed$layout$blocks[[e$db_tpl_pos(ed$layout, col_id)]]$heading$ru)
    session$setInputs(redo = 1)
    expect_identical(ed$layout$blocks[[e$db_tpl_pos(ed$layout, col_id)]]$heading$ru, "\u041a\u043e\u043b\u043e\u043d\u043a\u0430")
    session$setInputs(redo = 2)
    expect_equal(ed$layout$blocks[[e$db_tpl_pos(ed$layout, ch_id)]]$height_mm, 55)
    #the stack keeps the last 50 edits
    for (h in 31:90) tpl_set(session, paste0("bs__", ch_id, "__height_mm"), h)
    expect_length(ed$undo, 50L)
    #template settings: company name, copy EN to RU and TR, form number, lookup URL test box
    session$setInputs(ts_company_name_en = "Example Columns Ltd")
    session$setInputs(ts_copy_en = 1)
    expect_identical(unlist(ed$layout$company$name$ru), "Example Columns Ltd")
    session$setInputs(ts_form_number = "QA-F-012", ts_lookup_url = "https://www.example.com/coa?sn={serial}&pn={part_number}")
    expect_identical(ed$layout$page$footer$form_number, "QA-F-012")
    session$setInputs(ts_test_serial = "SN 42")
    expect_match(html_of(output$ts_url_test), "https://www.example.com/coa?sn=SN%2042&amp;pn=PN-0001", fixed = TRUE)
    #the screens render: the editor frame, the palette, the template settings, the preview controls
    expect_match(html_of(output$editor), "lcqc-tpl-editor", fixed = TRUE)
    expect_match(html_of(output$palette), "lcqc-tpl-palette-item", fixed = TRUE)
    expect_match(html_of(output$tpl_settings), session$ns("ts_company_name_ru"), fixed = TRUE)
    expect_match(html_of(output$pv_controls), session$ns("pv_sample"), fixed = TRUE)
    #a fixed word overridden for this template, in Turkish
    session$setInputs(ts_terms_lang = "tr")
    expect_match(html_of(output$ts_terms), session$ns("ts_term_tr_conforms"), fixed = TRUE)
    session$setInputs(ts_term_tr_conforms = "UYGUN")
    expect_identical(unlist(ed$layout$terms$tr$conforms), "UYGUN")
    #a field block reading a stored attribute
    session$setInputs(add_block = list(type = "field", at = NULL))
    fid <- ed$sel
    expect_match(html_of(output$block_settings), session$ns(paste0("bs__", fid, "__source_attr")), fixed = TRUE)
    tpl_set(session, paste0("bs__", fid, "__source_entity"), "column")
    tpl_set(session, paste0("bs__", fid, "__source_attr"), "serial")
    expect_identical(ed$layout$blocks[[e$db_tpl_pos(ed$layout, fid)]]$source, "column.serial")
    tpl_set(session, paste0("bs__", fid, "__label_en"), "Column serial")
    session$setInputs(remove = fid)
    #the debounced live preview: a page image with its page count and the block boxes
    expect_true(dirty())
    session$elapse(600)
    expect_false(is.null(pv$last), info = paste(pv$msg, paste(val()$problems$message, collapse = "; ")))
    expect_true(file.exists(pv$last$file %||% ""), info = paste(pv$msg, paste(val()$problems$message, collapse = "; ")))
    expect_gte(pv$last$pages, 1L)
    expect_true(ch_id %in% pv$last$boxes$id)
    expect_match(html_of(output$preview_msg), "Page 1 of", fixed = TRUE)
    f1 <- pv$last$file
    tpl_set(session, paste0("bs__", ch_id, "__height_mm"), 60)
    session$elapse(600)
    expect_false(identical(pv$last$file, f1))
    #a click on the page selects the block under it
    bx <- pv$last$boxes[pv$last$boxes$id == col_id, ][1, ]
    session$setInputs(sel = ch_id)
    session$setInputs(preview_click = list(x = (bx$x_mm + bx$w_mm / 2) / 210 * pv$last$w,
                                           y = (bx$y_mm + bx$h_mm / 2) / 297 * pv$last$h))
    expect_identical(ed$sel, col_id)
    #Open PDF
    pdf <- output$pv_pdf
    expect_true(file.exists(pdf))
    expect_identical(readBin(pdf, "raw", 4L), charToRaw("%PDF"))
    #Save draft with row_version
    rv0 <- ed$rv
    session$setInputs(ts_change_note = "first layout")
    session$setInputs(save = 1)
    expect_gt(ed$rv, rv0)
    expect_false(dirty())
    v <- lcqc_db_templates(db)
    v <- v[v$tversion_id == ed$vid, ]
    stored <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT layout_json, change_note FROM cert_template_version WHERE tversion_id = ?",
                                                             params = list(ed$vid)))
    expect_match(stored$layout_json, "QA-F-012", fixed = TRUE)
    expect_identical(stored$change_note, "first layout")
    ev <- lcqc_db_read(db, function(con) DBI::dbGetQuery(con, "SELECT action FROM event WHERE entity = 'cert_template' AND entity_id = ?",
                                                         params = list(ed$tid)))
    expect_true(any(ev$action == "update"))
    #a change made on another computer meanwhile: the conflict message
    lcqc_db_template_save(db, list(change_note = "changed elsewhere"), id = ed$vid)
    session$setInputs(ts_form_number = "QA-F-013")
    session$setInputs(save = 2)
    expect_match(alerts()[[length(alerts())]]$text, "changed on another computer", fixed = TRUE)
    #leaving with unsaved changes asks first
    session$setInputs(back = 1)
    expect_identical(session$userData$lcqc_db_modal, "tpl_unsaved")
    session$setInputs(unsaved_discard = 1)
    expect_null(ed$vid)
  })
})

test_that("approve: problems block it, placeholder data needs the confirmation; new version; reissue after a correction", {
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  t <- lcqc_db_template_save(db, list(name = "Line template", layout = lcqc_template_layout("compact")))
  shiny::testServer(e$db_templates_server, args = p3_page_args(), {
    alerts <- db_test_alerts(session)
    p3_open(e, session, db)
    ed <- tpl_ed(session)
    session$setInputs(open = t$tversion_id)
    expect_identical(ed$vid, as.integer(t$tversion_id))
    #remove the result block: Approve is blocked with the reasons
    res_id <- ed$layout$blocks[[which(tpl_types(ed$layout) == "result")]]$id
    session$setInputs(remove = res_id)
    session$setInputs(approve = 1)
    expect_match(alerts()[[length(alerts())]]$text, "Save the draft first", fixed = TRUE)
    session$setInputs(save = 1)
    session$setInputs(approve = 2)
    expect_identical(session$userData$lcqc_db_modal, "tpl_approve_blocked")
    expect_match(html_of(output$problems), 'data-code="missing_block"', fixed = TRUE)
    session$setInputs(undo = 1)
    session$setInputs(save = 2)
    #placeholder company data: refused without the confirmation, approved with it
    session$setInputs(approve = 3)
    expect_identical(session$userData$lcqc_db_modal, "tpl_approve")
    session$setInputs(ap_placeholder = FALSE, ap_reason = "", approve_ok = 1)
    expect_match(alerts()[[length(alerts())]]$text, "placeholder", fixed = TRUE)
    expect_identical(ed$status, "draft")
    session$setInputs(ap_placeholder = TRUE, approve_ok = 2)
    expect_identical(ed$status, "approved")
    #an approved version is frozen
    n <- length(ed$layout$blocks)
    session$setInputs(add_block = list(type = "spacer", at = 1))
    expect_length(ed$layout$blocks, n)
    expect_match(html_of(output$toolbar), "New version", fixed = TRUE)
    #the template part of 'reissue after a template correction': New version, correct, approve; the old one retires
    session$setInputs(new_version = 1)
    expect_identical(ed$status, "draft")
    expect_identical(ed$version_no, 2L)
    session$setInputs(ts_company_name_en = "Example Columns Ltd", ts_company_address_en = "1 Example Road\nExample City")
    session$setInputs(ts_copy_en = 1)
    session$setInputs(save = 3)
    session$setInputs(approve = 4)
    expect_identical(session$userData$lcqc_db_modal, "tpl_approve")
    session$setInputs(ap_placeholder = FALSE, ap_reason = "company data corrected", approve_ok = 3)
    expect_identical(ed$status, "approved")
    tl <- lcqc_db_templates(db)
    expect_identical(tl$status[order(tl$version_no)], c("retired", "approved"))
    #New version again while a draft exists opens the draft
    session$setInputs(new_version = 2)
    vid3 <- ed$vid
    session$setInputs(open = tl$tversion_id[tl$version_no == 2])
    session$setInputs(new_version = 3)
    expect_identical(ed$vid, vid3)
    #retire needs a reason
    session$setInputs(open = tl$tversion_id[tl$version_no == 2])
    session$setInputs(retire = 1)
    session$setInputs(rt_reason = "", retire_ok = 1)
    expect_identical(ed$status, "approved")
    session$setInputs(rt_reason = "line discontinued", retire_ok = 2)
    expect_identical(ed$status, "retired")
  })
})

test_that("export and import round trip; logo and image uploads (SVG refused with the reason)", {
  skip_if_no_db()
  skip_if_not_installed("magick")
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  t <- lcqc_db_template_save(db, list(name = "Exported", layout = lcqc_template_layout("detailed")))
  shiny::testServer(e$db_templates_server, args = p3_page_args(), {
    alerts <- db_test_alerts(session)
    p3_open(e, session, db)
    ed <- tpl_ed(session)
    session$setInputs(open = t$tversion_id)
    #logo: SVG refused, PNG kept until saved
    session$setInputs(ts_logo = tpl_file_input(tpl_svg(), "logo.svg"))
    expect_match(alerts()[[length(alerts())]]$text, "SVG", fixed = TRUE)
    expect_null(ed$logo_new)
    session$setInputs(ts_logo = tpl_file_input(tpl_png(), "logo.png"))
    expect_false(is.null(ed$logo_new))
    #an image block with a PNG
    session$setInputs(add_block = list(type = "image", at = 2))
    img <- ed$sel
    tpl_set(session, paste0("bs__", img, "__file"), tpl_file_input(tpl_svg(), "mark.svg"))
    expect_null(ed$layout$blocks[[2]]$file)
    tpl_set(session, paste0("bs__", img, "__file"), tpl_file_input(tpl_png(), "mark.png"))
    expect_false(is.null(ed$layout$blocks[[2]]$file))
    session$elapse(600)
    expect_true(file.exists(pv$last$file %||% ""), info = paste(pv$msg, paste(val()$problems$message, collapse = "; ")))
    session$setInputs(save = 1)
    expect_false(is.null(ed$logo_sha))
    expect_match(ed$layout$blocks[[2]]$sha256, "^[0-9a-f]{64}$")
    #export, then import as a new draft
    f <- output$export
    expect_true(file.exists(f))
    session$setInputs(import = 1)
    expect_identical(session$userData$lcqc_db_modal, "tpl_import")
    session$setInputs(imp_file = tpl_file_input(f, "Exported v1.lcqctemplate"), imp_name = "Imported copy", imp_reason = "", imp_ok = 1)
    expect_identical(ed$name, "Imported copy")
    expect_identical(ed$status, "draft")
    expect_identical(tpl_types(ed$layout), tpl_types(lcqc_template_validate(lcqc_template_layout("detailed"))$layout) |>
                       append("image", after = 1))
    expect_false(is.null(ed$logo_sha))
    expect_identical(nrow(lcqc_db_templates(db)), 2L)
  })
})

test_that("the preview's sample: the newest passing column using the template; read-only and 1.3.0 databases", {
  skip_if_no_db()
  e <- db_app_test_env()
  db_test_local()
  db <- local_test_db()
  fx <- p3_app_fixture(db, n = 2)
  p3_saved_pass(db, "TM-0001", fx$version)
  shiny::testServer(e$db_templates_server, args = p3_page_args(), {
    p3_open(e, session, db)
    ed <- tpl_ed(session)
    expect_false(grepl("No certificate template is approved yet.", html_of(output$list_view), fixed = TRUE))
    session$setInputs(open = fx$tversion)
    expect_identical(ed$sample, as.character(fx$columns[["TM-0001"]]))
    session$elapse(600)
    expect_true(file.exists(pv$last$file %||% ""), info = paste(pv$msg, paste(val()$problems$message, collapse = "; ")))
    expect_null(pv$msg)
    #the synthetic sample instead
    session$setInputs(pv_sample = "")
    session$elapse(600)
    expect_true(file.exists(pv$last$file %||% ""), info = paste(pv$msg, paste(val()$problems$message, collapse = "; ")))
  })
  #read-only: the list and the editor, no edits
  ro <- lcqc_db_open(db$path, readonly = TRUE, actor = test_db_actor())
  shiny::testServer(e$db_templates_server, args = p3_page_args(), {
    p3_open(e, session, ro, state = "readonly")
    ed <- tpl_ed(session)
    expect_match(html_of(output$list_view), "Compact column certificate", fixed = TRUE)
    session$setInputs(open = fx$tversion)
    n <- length(ed$layout$blocks)
    session$setInputs(add_block = list(type = "spacer", at = 1))
    expect_length(ed$layout$blocks, n)
  })
})

test_that("a 1.3.0 database (schema 1, upgrade): the templates page shows the upgrade note only", {
  skip_if_no_db()
  src <- db_fixture("db-1.3.0.sqlite")
  skip_if_not(file.exists(src), "fixtures/db/db-1.3.0.sqlite not made yet")
  e <- db_app_test_env()
  db_test_local()
  dir <- file.path(withr::local_tempdir(pattern = "lcqc130"), "LCQC Database")
  dir.create(file.path(dir, "lcqc-archive"), recursive = TRUE)
  stopifnot(file.copy(src, file.path(dir, "lcqc.sqlite")))
  old <- lcqc_db_open(file.path(dir, "lcqc.sqlite"), actor = test_db_actor())
  expect_identical(old$readonly_reason, "upgrade")
  shiny::testServer(e$db_templates_server, args = p3_page_args(), {
    p3_open(e, session, old, state = "upgrade")
    expect_match(html_of(output$note), "need the database upgrade", fixed = TRUE)
    expect_error(output$list_view)
  })
})
