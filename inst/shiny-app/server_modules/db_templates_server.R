# server_modules/db_templates_server.R
#
# Certificate templates (design/phase3_certificates_spec.md 5.3, 6.4; WP5 unit U-TPL), embedded by the Products page
# as its sub-tab "Certificate templates" (db_templates_ui() / db_templates_server()).
#   List:     the templates with their versions and statuses (lcqc_db_templates()); New (blank or a starting layout of
#             lcqc_template_layout()), Import (.lcqctemplate, lcqc_db_template_import()); "LCQC default" (draft) is
#             created on first use and made the default template, with a banner until a template is approved.
#   Editor:   a version. Layout tab: block palette (drag in or Add), the blocks as cards (drag to reorder, Move up /
#             Move down, full / half width, Remove; a click selects), the selected block's settings, and the live
#             preview (lcqc_db_certificate_preview(as = "png") of the synthetic sample or of a column's current basis,
#             redrawn 0.5 s after each change; language, page and sample; Open PDF; a click on the page selects the
#             block). Template settings tab: company block per language (copy EN to RU/TR), logo, colours, font size,
#             margins, footer, languages, lookup URL with a "test with serial" box, decimals, printing, fixed words.
#             Problems tab: lcqc_template_validate(). Undo / redo of the last 50 edits; Save draft (row_version);
#             Approve (problems block it; placeholder company data needs a confirmation); Retire; New version; Export.
#             Leaving the editor with unsaved changes asks first. Approved and retired versions are shown read-only.
# Inputs of block settings are named bs__<block id>__<key> (db_tpl_block_specs()), template settings ts_<key>
# (db_tpl_ts_specs()); each is bound once, when first shown, to its place in the layout.

DB_TPL_UNDO_MAX <- 50L
DB_TPL_DPI <- 96
DB_TPL_DOT <- intToUtf8(183L)

# The names of the block types (translated with tr()).
DB_TPL_BLOCK_NAMES <- c(header = "Header", column = "Column", conditions = "Test conditions", lot = "Lot",
                        chromatogram = "Chromatogram", peaks = "Peak table", specs = "Specification table",
                        lot_stats = "Column test statistics", lot_columns = "Columns of the lot", result = "Result",
                        text = "Text", field = "Field", image = "Image", release = "Release", qr = "QR code",
                        spacer = "Spacer", page_break = "Page break")
DB_TPL_STATUS <- c(draft = "Draft", approved = "Approved", retired = "Retired")
DB_TPL_STARTS <- c(blank = "Blank (the required blocks only)", compact = "Compact (one page)",
                   detailed = "Detailed (with a page of statements)", bilingual = "Two languages side by side")
DB_TPL_ENTITIES <- c(product = "Product", line = "Product line", column = "Column", lot = "Lot",
                     lot_property = "Lot property", method = "Method", instrument = "Instrument", test_mix = "Test mixture")
DB_TPL_ENTITY_TABLES <- c(product = "product", line = "product_line", column = "lc_column", lot = "lot",
                          method = "method", instrument = "instrument", test_mix = "test_mix")
DB_TPL_LANG_NAMES <- c(en = "English", ru = "Russian", tr = "Turkish")

# ---- layout helpers (plain functions; tested directly) ---------------------------------------------------------------

db_tpl_blocks_def <- function() lcqc:::.lcqc_cert_blocks()

# The block types of a template kind, in palette order.
db_tpl_types <- function(kind = "column") {
  d <- db_tpl_blocks_def()
  names(d)[vapply(d, function(t) kind %in% t$kinds, TRUE)]
}

db_tpl_ids <- function(layout) vapply(layout$blocks, function(b) as.character(b$id %||% NA_character_), "")
db_tpl_pos <- function(layout, id) if (is.null(id)) NA_integer_ else match(as.character(id)[1], db_tpl_ids(layout))

db_tpl_next_id <- function(layout) {
  ids <- db_tpl_ids(layout)
  k <- 0L
  repeat {
    k <- k + 1L
    id <- paste0("b", k)
    if (!id %in% ids) return(id)
  }
}

# A new block of a type with its defaults (a text block starts with a line of text, a field block with a label and the
# product name; an image block needs an image before it can be drawn).
db_tpl_new_block <- function(layout, type) {
  d <- db_tpl_blocks_def()[[type]]
  if (is.null(d)) stop("Unknown block type: ", type, call. = FALSE)
  b <- list(id = db_tpl_next_id(layout), type = type, width = "full", keep_with_next = FALSE)
  for (k in names(d$opts)) if (!is.null(d$opts[[k]])) b[[k]] <- d$opts[[k]]
  if (type == "text") b$text <- list(en = "Text")
  if (type == "field") {
    b$label <- list(en = "Label")
    b$source <- "product.name"
  }
  b
}

# A layout with the required blocks only ("blank").
db_tpl_blank_layout <- function(kind = "column") {
  l <- lcqc:::.lcqc_cert_layout_defaults(kind)
  types <- if (kind == "lot") c("header", "lot_stats", "result", "release") else c("header", "specs", "result", "release")
  for (t in types) l$blocks[[length(l$blocks) + 1L]] <- db_tpl_new_block(l, t)
  lcqc::lcqc_template_validate(l, kind = kind)$layout
}

db_tpl_start_layout <- function(start = "compact", kind = "column") {
  if (identical(start, "blank")) db_tpl_blank_layout(kind) else lcqc::lcqc_template_layout(start, kind)
}

# Add a block: at position 'at' (1 = first), else after the block 'after', else at the end. list(layout, id).
db_tpl_add <- function(layout, type, at = NULL, after = NULL) {
  b <- db_tpl_new_block(layout, type)
  n <- length(layout$blocks)
  at <- suppressWarnings(as.integer(unlist(at))[1])
  p <- db_tpl_pos(layout, after)
  pos <- if (length(at) && !is.na(at)) min(max(1L, at), n + 1L) else if (!is.na(p)) p + 1L else n + 1L
  layout$blocks <- append(layout$blocks, list(b), after = pos - 1L)
  list(layout = layout, id = b$id)
}

db_tpl_remove <- function(layout, id) {
  p <- db_tpl_pos(layout, id)
  if (!is.na(p)) layout$blocks <- layout$blocks[-p]
  layout
}

# The blocks in the order of 'ids' (unknown ids ignored; blocks not named keep their order at the end).
db_tpl_reorder <- function(layout, ids) {
  cur <- db_tpl_ids(layout)
  m <- match(as.character(unlist(ids)), cur)
  m <- unique(m[!is.na(m)])
  layout$blocks <- layout$blocks[c(m, setdiff(seq_along(cur), m))]
  layout
}

db_tpl_move <- function(layout, id, dir = c("up", "down")) {
  dir <- match.arg(dir)
  p <- db_tpl_pos(layout, id)
  n <- length(layout$blocks)
  if (is.na(p)) return(layout)
  q <- if (dir == "up") p - 1L else p + 1L
  if (q < 1L || q > n) return(layout)
  o <- seq_len(n)
  o[c(p, q)] <- o[c(q, p)]
  layout$blocks <- layout$blocks[o]
  layout
}

db_tpl_toggle_width <- function(layout, id) {
  p <- db_tpl_pos(layout, id)
  if (is.na(p) || identical(layout$blocks[[p]]$type, "page_break")) return(layout)
  layout$blocks[[p]]$width <- if (identical(layout$blocks[[p]]$width, "half")) "full" else "half"
  layout
}

# A value of the layout at a path (a list of names and positions); NULL when absent.
db_tpl_get <- function(x, path) {
  for (p in path) {
    if (is.null(x)) return(NULL)
    if (is.numeric(p)) {
      x <- if (length(x) >= p) x[[p]] else NULL
    } else {
      x <- if (is.list(x)) x[[p]] else NULL
    }
  }
  x
}

# The layout with a value set at a path (NULL removes a named element).
db_tpl_set <- function(x, path, value) {
  p <- path[[1]]
  if (is.null(x)) x <- list()
  if (length(path) == 1L) {
    if (is.null(value)) {
      if (is.numeric(p)) x[[p]] <- NA else if (is.list(x)) x[p] <- NULL
    } else {
      x[[p]] <- value
    }
    return(x)
  }
  sub <- if (is.numeric(p)) {
    if (length(x) >= p) x[[p]] else NULL
  } else if (is.list(x)) x[[p]] else NULL
  x[[p]] <- db_tpl_set(sub, path[-1], value)
  x
}

# An input value in the form the layout keeps it. NA for a number means "not a number" (no change).
db_tpl_norm <- function(type, v) {
  switch(type,
         text = { x <- if (is.null(v) || !length(v)) "" else trimws(as.character(v)[1]); if (is.na(x)) "" else x },
         text_lang = { x <- db_val(v); if (is.na(x)) NULL else x },
         lines_lang = { l <- db_lines(v); if (length(l)) l else NULL },
         num = suppressWarnings(as.numeric(unlist(v))[1]) %||% NA_real_,
         int = suppressWarnings(as.integer(round(as.numeric(unlist(v))[1]))) %||% NA_integer_,
         lgl = isTRUE(as.logical(unlist(v))[1]),
         chr = { x <- as.character(unlist(v))[1]; if (length(x) && !is.na(x)) x else NULL },
         items = if (is.null(v)) character(0) else as.character(unlist(v)),
         v)
}

db_tpl_same <- function(a, b) {
  ua <- unlist(a)
  ub <- unlist(b)
  if (!length(ua) && !length(ub)) return(TRUE)
  if (is.numeric(ua) && is.numeric(ub)) return(length(ua) == length(ub) && isTRUE(all.equal(as.numeric(ua), as.numeric(ub))))
  identical(as.character(ua), as.character(ub))
}

# The settings of a block type as input specifications: key (the input is bs__<block id>__<key>), path (inside the
# block), type (db_tpl_norm()), widget, label (English, translated by the UI) and the widget's options.
db_tpl_block_specs <- function(type) {
  L <- c("en", "ru", "tr")
  s <- function(key, path, type, widget, label, ...) list(key = key, path = path, type = type, widget = widget, label = label, ...)
  lang3 <- function(key, label, widget = "text") {
    lapply(L, function(l) s(paste0(key, "_", l), list(key, l), if (widget == "textarea") "lines_lang" else "text_lang",
                           widget, label, lang = l, group = key))
  }
  chk <- function(key, label) s(key, list(key), "lgl", "check", label)
  sel <- function(key, label, choices) s(key, list(key), "chr", "select", label, choices = choices)
  num <- function(key, label, min, max, step = 1) s(key, list(key), "num", "num", label, min = min, max = max, step = step)
  items <- function(key, label, choices, group) s(key, list(key), "items", "items", label, choices = choices, lgroup = group)
  labs <- function(cols) {
    unlist(lapply(cols, function(cl) lapply(L, function(l) s(paste0("lab_", cl, "_", l), list("labels", cl, l), "text_lang",
                                                             "label", cl, lang = l, col = cl))), recursive = FALSE)
  }
  own <- switch(type,
    header = c(list(sel("logo", "Logo", c(left = "Left", right = "Right", none = "None"))), lang3("title", "Title"),
               list(chk("show_company", "Company name and address"))),
    column = list(items("fields", "Fields (drag to order)", lcqc:::.lcqc_cert_column_fields, "cert_field")),
    conditions = list(items("fields", "Fields (drag to order)", lcqc:::.lcqc_cert_conditions_fields, "cert_field")),
    lot = list(items("fields", "Fields (drag to order)", lcqc:::.lcqc_cert_lot_fields, "cert_field")),
    chromatogram = list(num("height_mm", "Height (mm)", 30, 150, 5),
                        sel("label_peaks", "Peak labels", c(name = "Name", number = "Number", none = "None")),
                        sel("x_range", "Time axis", c(auto = "Automatic", method = "From the method")),
                        chk("caption", "Caption")),
    peaks = c(list(items("columns", "Columns (drag to order)", lcqc:::.lcqc_cert_peak_cols, "cert_col"),
                   chk("rsd_block", "%RSD of replicate injections")), labs(lcqc:::.lcqc_cert_peak_cols)),
    specs = c(list(items("columns", "Columns (drag to order)", lcqc:::.lcqc_cert_spec_cols, "cert_col"),
                   chk("print_rule_basis", "Print the basis of each rule")), labs(lcqc:::.lcqc_cert_spec_cols)),
    lot_stats = c(list(items("columns", "Columns (drag to order)", lcqc:::.lcqc_cert_lot_stat_cols, "cert_col")),
                  labs(lcqc:::.lcqc_cert_lot_stat_cols)),
    lot_columns = c(list(items("columns", "Columns (drag to order)", lcqc:::.lcqc_cert_lot_column_cols, "cert_col")),
                    labs(lcqc:::.lcqc_cert_lot_column_cols)),
    text = c(lang3("text", "Text (one paragraph per line)", "textarea"),
             list(items("terms", "Standard statements", lcqc:::.lcqc_cert_statement_terms, "cert_term"))),
    field = c(lang3("label", "Label"),
              list(s("source_entity", list("source"), "source_entity", "select", "Read from", choices = DB_TPL_ENTITIES),
                   s("source_attr", list("source"), "source_attr", "attr", "Attribute"))),
    image = list(s("file", list("file"), "file", "file", "Image (PNG or JPEG)"), num("width_mm", "Width (mm)", 5, 180),
                 num("height_mm", "Height (mm)", 5, 120),
                 sel("align", "Alignment", c(left = "Left", center = "Centre", right = "Right"))),
    release = list(chk("signature_lines", "Signature lines"), chk("show_analyst", "Analyst")),
    qr = list(num("size_mm", "Size (mm)", 15, 40), chk("with_url", "URL under the code")),
    spacer = list(num("height_mm", "Height (mm)", 1, 100)),
    list())
  c(own, lang3("heading", "Heading"), list(chk("keep_with_next", "Keep with the next block")))
}

# The template settings as input specifications (input ts_<key>; path from the layout's top).
db_tpl_ts_specs <- function() {
  L <- c("en", "ru", "tr")
  s <- function(key, path, type, widget, label, ...) list(key = key, path = path, type = type, widget = widget, label = label, ...)
  lang3 <- function(key, path, label, widget = "text") {
    lapply(L, function(l) s(paste0(key, "_", l), c(path, list(l)), if (widget == "textarea") "lines_lang" else "text_lang",
                           widget, label, lang = l, group = key))
  }
  chk <- function(key, path, label) s(key, path, "lgl", "check", label)
  num <- function(key, path, label, min, max, step = 1, type = "num") s(key, path, type, "num", label, min = min, max = max, step = step)
  txt <- function(key, path, label) s(key, path, "text", "text", label)
  foot <- c(number_rev_page = "Number, revision and page", template_version = "Template version",
            verify_line = "Verification line", url = "Lookup URL", software = "Software")
  dec <- c(rt = "rt", k = "k", N = "N", asym = "asym", Rs = "Rs", alpha = "alpha")
  c(lang3("company_name", list("company", "name"), "Company name"),
    lang3("company_address", list("company", "address"), "Address (one line each)", "textarea"),
    list(txt("phone", list("company", "phone"), "Phone"), txt("web", list("company", "web"), "Web site"),
         txt("email", list("company", "email"), "E-mail"),
         txt("accent", list("page", "accent"), "Accent colour (#RRGGBB)"),
         txt("fail_col", list("page", "fail_col"), "Colour of a failed result"),
         txt("limit_col", list("page", "limit_col"), "Colour of the limits"),
         num("font_size", list("page", "font_size"), "Font size (pt)", 7, 12, 0.5)),
    lapply(1:4, function(i) num(paste0("margin_", i), list("page", "margins_mm", i),
                                c("Top margin (mm)", "Right margin (mm)", "Bottom margin (mm)", "Left margin (mm)")[i], 5, 40)),
    list(chk("header_repeat", list("page", "header_repeat"), "Repeat the header on every page"),
         txt("form_number", list("page", "footer", "form_number"), "Form number")),
    lapply(names(foot), function(k) chk(paste0("footer_", k), list("page", "footer", k), foot[[k]])),
    list(s("lang_default", list("languages", "default"), "chr", "select", "Default language"),
         s("lang_allowed", list("languages", "allowed"), "items", "items", "Allowed languages"),
         txt("lookup_url", list("lookup", "url"), "Lookup URL"),
         chk("lookup_qr", list("lookup", "qr"), "QR code of the URL"),
         chk("lookup_print_url", list("lookup", "print_url"), "Print the URL in the footer")),
    lapply(names(dec), function(k) c(num(paste0("dec_", k), list("decimals", k), k, 0, 6, 1, "int"), list(col_label = dec[[k]]))),
    list(s("deviation_print", list("deviation_print"), "chr", "select", "Deviation",
           choices = c(ref = "Print the reference", none = "Do not print")),
         chk("retest_print", list("retest_after_return_print"), "Print the note on a retest after return")))
}

# The lookup URL with its tokens filled in (values: a named list; tokens without a value stay).
db_tpl_url_expand <- function(url, values) {
  out <- url
  for (k in names(values)) {
    v <- values[[k]]
    if (is.null(v) || !length(v) || is.na(v[1])) next
    out <- gsub(paste0("{", k, "}"), utils::URLencode(as.character(v[1]), reserved = TRUE), out, fixed = TRUE)
  }
  out
}

# A checkbox group whose boxes can be dragged into order (www/js/lcqc-sortable.js): its value is the checked boxes in
# the order shown, as a Shiny checkbox group gives it.
db_tpl_items_input <- function(inputId, label, choices, selected = character(), labels = choices) {
  choices <- as.character(choices)
  selected <- intersect(as.character(unlist(selected)), choices)
  labels <- stats::setNames(as.character(labels), choices)
  ord <- c(selected, setdiff(choices, selected))
  div(id = inputId, class = "form-group shiny-input-checkboxgroup shiny-input-container",
      tags$label(class = "control-label", id = paste0(inputId, "-label"), `for` = inputId, label),
      div(class = "shiny-options-group lcqc-sortable", `data-change` = "1",
          lapply(ord, function(v) div(class = "checkbox lcqc-sort-item", `data-id` = v, draggable = "true", tabindex = "0",
                                      tags$label(tags$input(type = "checkbox", name = inputId, value = v,
                                                            checked = if (v %in% selected) "checked"),
                                                 tags$span(labels[[v]]))))))
}

# ---- the module ------------------------------------------------------------------------------------------------------

db_templates_server <- function(id, i18n, sync = NULL, config = NULL, main_input = NULL, main_session = NULL,
                                active = reactive(TRUE), ...) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    ud <- session$userData
    db_app_init(session)
    tr <- function(x) i18n$t(x)
    trp <- db_tr(session)
    lang <- reactive(db_lang(session))
    rev <- reactive(ud$lcqc_db_rev())
    db_now <- function() isolate(ud$lcqc_db())
    notify <- function(text) {
      tryCatch(showNotification(text, duration = 6, session = session), error = function(e) NULL)
      ud$lcqc_db_last_note <- text
    }
    wb <- function(id, label, icon_name, cls = "btn-default btn-sm", ...) {
      db_write_button(ns(id), label, icon_name, session, tr, class = cls, ...)
    }
    act <- function(input_id, value, label) {
      tags$a(href = "#", onclick = sprintf("Shiny.setInputValue('%s', %s, {priority: 'event'}); return false;", ns(input_id),
                                           jsonlite::toJSON(value, auto_unbox = TRUE)), label)
    }
    ready <- reactive({
      ud$lcqc_db_state()
      db_p3_ready(session, tr)
    })
    usable <- reactive({
      r <- ready()
      isTRUE(r) || identical(attr(r, "why"), "readonly")
    })

    ed <- reactiveValues(vid = NULL, tid = NULL, name = NULL, kind = "column", version_no = NULL, status = NULL, rv = NULL,
                         layout = NULL, base = NULL, logo_sha = NULL, logo_new = NULL, logo_remove = FALSE,
                         name_new = NULL, note = NULL, sel = NULL, undo = list(), redo = list(), ui_rev = 0L,
                         sample = "")
    pending <- new.env()
    bound <- new.env()
    cache <- new.env()
    pv <- reactiveValues(last = NULL, msg = NULL)
    session$userData$lcqc_tpl <- list(ed = ed, pv = pv)

    editable <- reactive(identical(ed$status, "draft") && db_writable(session))
    dirty <- reactive({
      !is.null(ed$vid) && (!identical(ed$layout, ed$base) || !is.null(ed$logo_new) || isTRUE(ed$logo_remove) ||
                             (!is.null(ed$name_new) && !identical(ed$name_new, ed$name)) || !is.null(ed$note))
    })
    observe({
      d <- isTRUE(dirty())
      tryCatch(session$sendCustomMessage("lcqc-tpl-dirty", list(dirty = d)), error = function(e) NULL)
    })
    val <- reactive({
      req(ed$layout)
      lcqc::lcqc_template_validate(ed$layout, kind = ed$kind)
    })

    # ---- the list ----
    tlist <- reactive({
      req(active(), usable())
      rev()
      db_call(lcqc::lcqc_db_templates, session = session, alert = FALSE)
    })

    # "LCQC default" on first use (a writable database without any column template), made the default template.
    observe({
      req(active())
      d <- ud$lcqc_db()
      req(!is.null(d), isTRUE(ready()))
      if (isTRUE(bound[[paste0("first_", d$uid)]])) return()
      assign(paste0("first_", d$uid), TRUE, envir = bound)
      isolate({
        tl <- db_call(lcqc::lcqc_db_templates, kind = "column", session = session, alert = FALSE)
        if (is.null(tl) || nrow(tl)) return()
        res <- db_call(lcqc::lcqc_db_template_save, list(name = "LCQC default", kind = "column",
                                                         layout = lcqc::lcqc_template_layout("compact"),
                                                         change_note = "created by LCQC on first use"),
                       write = TRUE, session = session)
        if (is.null(res)) return()
        cs <- db_call(lcqc::lcqc_db_cert_settings, session = session, alert = FALSE)
        if (!is.null(cs) && is.na(cs$default_template_uid)) {
          db_call(lcqc::lcqc_db_cert_settings, list(default_template = res$template_id),
                  reason = "LCQC default template created on first use", write = TRUE, session = session)
        }
      })
    })

    output$note <- renderUI({
      r <- ready()
      if (isTRUE(r)) return(NULL)
      if (identical(attr(r, "why"), "upgrade")) return(db_p3_upgrade_note(tr))
      div(class = "lcqc-db-readonly-note", icon("lock"), " ", r)
    })

    output$list_view <- renderUI({
      req(is.null(ed$vid), usable())
      tl <- tlist()
      req(!is.null(tl))
      cs <- db_call(lcqc::lcqc_db_cert_settings, session = session, alert = FALSE)
      def_uid <- if (!is.null(cs)) cs$default_template_uid else NA_character_
      col <- tl[tl$kind == "column", , drop = FALSE]
      no_approved <- nrow(col) && !any(col$status == "approved")
      st_txt <- function(s) tr(DB_TPL_STATUS[[s]] %||% s)
      tl <- tl[order(tolower(tl$name), -tl$version_no), , drop = FALSE]
      tagList(
        div(class = "lcqc-db-toolbar",
            wb("new", tr("New template..."), "plus", "btn-primary btn-sm"),
            wb("import", tr("Import..."), "file-import"),
            db_help_icon("db_template_help", i18n)),
        if (no_approved) div(class = "lcqc-db-att-banner", icon("triangle-exclamation"), " ",
                             tr("No certificate template is approved yet. Complete a template (company data, logo, blocks) and approve it: certificates are issued only from an approved template.")),
        if (!nrow(tl)) tags$p(class = "lcqc-db-muted", tr("No certificate templates yet.")) else
          tags$table(class = "table table-condensed lcqc-db-table",
                     tags$thead(tags$tr(tags$th(tr("Template")), tags$th(tr("Kind")), tags$th(tr("Version")), tags$th(tr("Status")),
                                        tags$th(tr("Approved")), tags$th(tr("Changed")), tags$th(""))),
                     tags$tbody(lapply(seq_len(nrow(tl)), function(i) tags$tr(
                       tags$td(db_txt(tl$name[i]), if (identical(tl$template_uid[i], def_uid)) tags$span(class = "lcqc-db-muted", paste0(" (", tr("default"), ")"))),
                       tags$td(tr(if (identical(tl$kind[i], "lot")) "Lot certificate" else "Column certificate")),
                       tags$td(tl$version_no[i]),
                       tags$td(st_txt(tl$status[i])),
                       tags$td(db_fmt_time(tl$approved_at[i])),
                       tags$td(db_fmt_time(tl$updated_at[i] %|na|% tl$created_at[i])),
                       tags$td(act("open", tl$tversion_id[i], if (identical(tl$status[i], "draft")) tr("Edit") else tr("Open")))))))
      )
    })

    # ---- opening a version, leaving the editor ----
    guard <- function(fn) {
      if (!isTRUE(isolate(dirty()))) return(fn())
      pending$fn <- fn
      db_modal(session, modalDialog(
        title = trp("Unsaved changes"), easyClose = FALSE,
        tags$p(trp("The template has changes that are not saved. Discard them?")),
        footer = tagList(modalButton(trp("Cancel")),
                         actionButton(ns("unsaved_discard"), trp("Discard the changes"), class = "btn-danger"))), "tpl_unsaved")
    }
    observeEvent(input$unsaved_discard, {
      db_modal_close(session)
      fn <- pending$fn
      pending$fn <- NULL
      if (is.function(fn)) fn()
    })

    read_version <- function(vid) {
      d <- db_now()
      tryCatch(lcqc::lcqc_db_read(d, function(con) DBI::dbGetQuery(con,
        "SELECT v.tversion_id, v.template_id, v.version_no, v.status, v.layout_json, v.logo_sha256, v.row_version, t.name, t.kind
           FROM cert_template_version v JOIN cert_template t ON t.template_id = v.template_id WHERE v.tversion_id = ?",
        params = list(as.integer(vid)))), error = function(e) {
          db_handle_condition(e, session, state_change = FALSE)
          NULL
        })
    }
    load_version <- function(vid, keep_undo = FALSE) {
      row <- read_version(vid)
      if (is.null(row) || !nrow(row)) return(invisible(FALSE))
      lay <- lcqc::lcqc_template_validate(row$layout_json, kind = row$kind)$layout
      ed$vid <- as.integer(row$tversion_id)
      ed$tid <- as.integer(row$template_id)
      ed$name <- row$name
      ed$kind <- row$kind
      ed$version_no <- as.integer(row$version_no)
      ed$status <- row$status
      ed$rv <- as.integer(row$row_version)
      ed$logo_sha <- if (is.na(row$logo_sha256)) NULL else row$logo_sha256
      ed$logo_new <- NULL
      ed$logo_remove <- FALSE
      ed$name_new <- NULL
      ed$note <- NULL
      ed$layout <- lay
      ed$base <- lay
      if (!keep_undo) {
        ed$undo <- list()
        ed$redo <- list()
        ed$sel <- if (length(lay$blocks)) lay$blocks[[1]]$id else NULL
        ed$sample <- default_sample(as.integer(row$template_id))
      } else if (is.na(db_tpl_pos(lay, isolate(ed$sel)))) {
        ed$sel <- NULL
      }
      ed$ui_rev <- isolate(ed$ui_rev) + 1L
      invisible(TRUE)
    }
    close_editor <- function() {
      ed$vid <- NULL
      ed$status <- NULL
      ed$layout <- NULL
      ed$base <- NULL
      ed$undo <- list()
      ed$redo <- list()
      ed$logo_new <- NULL
      ed$logo_remove <- FALSE
      ed$name_new <- NULL
      ed$note <- NULL
      pv$last <- NULL
    }
    observeEvent(input$open, {
      vid <- input$open
      guard(function() load_version(vid))
    })
    observeEvent(input$back, guard(close_editor))

    # ---- new, import, new version ----
    observeEvent(input$new, {
      guard(function() db_modal(session, modalDialog(
        title = trp("New certificate template"), easyClose = TRUE,
        textInput(ns("nt_name"), paste0(trp("Name"), " *"), width = "100%"),
        radioButtons(ns("nt_start"), trp("Start from"), choiceNames = unname(vapply(DB_TPL_STARTS, trp, "")),
                     choiceValues = names(DB_TPL_STARTS), selected = "compact"),
        tags$p(class = "lcqc-db-muted", trp("The starting layouts hold placeholders only: replace the company data and add your logo before approving.")),
        footer = tagList(modalButton(trp("Cancel")), actionButton(ns("nt_ok"), trp("Create"), class = "btn-primary"))), "tpl_new"))
    })
    observeEvent(input$nt_ok, {
      nm <- db_val(input$nt_name)
      if (is.na(nm)) return(db_alert(session, trp("Template"), trp("Give the template a name."), "warning"))
      start <- input$nt_start %||% "compact"
      res <- db_call(lcqc::lcqc_db_template_save, list(name = nm, kind = "column", layout = db_tpl_start_layout(start, "column")),
                     write = TRUE, session = session)
      if (is.null(res)) return()
      db_modal_close(session)
      load_version(res$tversion_id)
    })
    observeEvent(input$import, {
      guard(function() db_modal(session, modalDialog(
        title = trp("Import a certificate template"), easyClose = TRUE,
        fileInput(ns("imp_file"), trp("Template file (.lcqctemplate)"), accept = ".lcqctemplate", width = "100%"),
        textInput(ns("imp_name"), trp("Name (empty: the name in the file)"), width = "100%"),
        db_reason_ui(ns, "imp_reason", "Reason", tr = trp, required = FALSE),
        footer = tagList(modalButton(trp("Cancel")), actionButton(ns("imp_ok"), trp("Import"), class = "btn-primary"))), "tpl_import"))
    })
    observeEvent(input$imp_ok, {
      f <- input$imp_file
      if (is.null(f) || !nrow(f)) return(db_alert(session, trp("Template"), trp("Choose a template file."), "warning"))
      nm <- db_val(input$imp_name)
      res <- db_call(lcqc::lcqc_db_template_import, f$datapath[1], name = if (is.na(nm)) NULL else nm,
                     reason = db_val(input$imp_reason) %|na|% NULL, write = TRUE, session = session)
      if (is.null(res)) return()
      db_modal_close(session)
      notify(trp("The template was imported as a new draft."))
      load_version(res$tversion_id)
    })
    observeEvent(input$new_version, {
      tl <- isolate(tlist()) %||% db_call(lcqc::lcqc_db_templates, session = session, alert = FALSE)
      dr <- tl[tl$template_id == ed$tid & tl$status == "draft", , drop = FALSE]
      if (nrow(dr)) {
        notify(trp("The template has a draft already: it is opened."))
        return(load_version(dr$tversion_id[1]))
      }
      res <- db_call(lcqc::lcqc_db_template_save, list(change_note = paste0("new version of version ", ed$version_no)),
                     id = ed$vid, write = TRUE, session = session)
      if (!is.null(res)) load_version(res$tversion_id)
    })

    # ---- editing: one change at a time, undo and redo ----
    edit <- function(new, ui = FALSE) {
      if (!isTRUE(isolate(editable()))) {
        notify(trp("This version cannot be changed: approved and retired versions are frozen. New version makes an editable copy."))
        ed$ui_rev <- isolate(ed$ui_rev) + 1L
        return(invisible(FALSE))
      }
      old <- isolate(ed$layout)
      if (identical(old, new)) return(invisible(FALSE))
      u <- c(isolate(ed$undo), list(old))
      if (length(u) > DB_TPL_UNDO_MAX) u <- u[(length(u) - DB_TPL_UNDO_MAX + 1L):length(u)]
      ed$undo <- u
      ed$redo <- list()
      ed$layout <- new
      if (ui) ed$ui_rev <- isolate(ed$ui_rev) + 1L
      invisible(TRUE)
    }
    keep_sel <- function() {
      if (is.na(db_tpl_pos(isolate(ed$layout), isolate(ed$sel)))) ed$sel <- NULL
    }
    observeEvent(input$undo, {
      u <- ed$undo
      if (!length(u) || !isTRUE(editable())) return()
      ed$redo <- c(ed$redo, list(ed$layout))
      ed$layout <- u[[length(u)]]
      ed$undo <- u[-length(u)]
      keep_sel()
      ed$ui_rev <- ed$ui_rev + 1L
    })
    observeEvent(input$redo, {
      r <- ed$redo
      if (!length(r) || !isTRUE(editable())) return()
      ed$undo <- c(ed$undo, list(ed$layout))
      ed$layout <- r[[length(r)]]
      ed$redo <- r[-length(r)]
      keep_sel()
      ed$ui_rev <- ed$ui_rev + 1L
    })

    # ---- blocks: add, reorder, move, width, remove, select ----
    observeEvent(input$add_block, {
      x <- input$add_block
      type <- as.character(if (is.list(x)) x$type else x)[1]
      if (is.na(type) || !type %in% db_tpl_types(ed$kind)) return()
      d <- db_tpl_blocks_def()[[type]]
      if (isTRUE(d$once) && type %in% vapply(ed$layout$blocks, `[[`, "", "type")) {
        return(notify(trp("This block can appear only once.")))
      }
      r <- db_tpl_add(ed$layout, type, at = if (is.list(x)) x$at, after = ed$sel)
      if (isTRUE(edit(r$layout, ui = TRUE))) ed$sel <- r$id
    })
    observeEvent(input$order, edit(db_tpl_reorder(ed$layout, input$order)))
    observeEvent(input$move, {
      x <- input$move
      edit(db_tpl_move(ed$layout, x$id, if (identical(x$dir, "down")) "down" else "up"))
    })
    observeEvent(input$width, edit(db_tpl_toggle_width(ed$layout, input$width)))
    observeEvent(input$remove, {
      id <- as.character(input$remove)[1]
      if (isTRUE(edit(db_tpl_remove(ed$layout, id), ui = TRUE)) && identical(ed$sel, id)) ed$sel <- NULL
    })
    observeEvent(input$sel, {
      id <- as.character(input$sel)[1]
      if (!is.na(db_tpl_pos(ed$layout, id))) ed$sel <- id
    })

    # ---- settings inputs: bound once to their place in the layout ----
    apply_value <- function(path, type, value, block = NULL) {
      lay <- isolate(ed$layout)
      if (is.null(lay)) return(invisible(FALSE))
      full <- path
      if (!is.null(block)) {
        p <- db_tpl_pos(lay, block)
        if (is.na(p)) return(invisible(FALSE))
        full <- c(list("blocks", p), path)
      }
      if (type %in% c("source_entity", "source_attr")) {
        cur <- as.character(db_tpl_get(lay, full) %||% "")[1]
        parts <- strsplit(cur, ".", fixed = TRUE)[[1]]
        ent <- if (length(parts) >= 1) parts[1] else "product"
        att <- if (length(parts) >= 2) paste(parts[-1], collapse = ".") else ""
        v <- db_val(value) %|na|% ""
        if (type == "source_entity") ent <- v else att <- v
        new_v <- paste0(ent, ".", att)
        if (identical(new_v, cur)) return(invisible(FALSE))
        return(edit(db_tpl_set(lay, full, new_v)))
      }
      v <- db_tpl_norm(type, value)
      if (type %in% c("num", "int") && (is.null(v) || is.na(v))) return(invisible(FALSE))
      if (db_tpl_same(db_tpl_get(lay, full), v)) return(invisible(FALSE))
      new <- db_tpl_set(lay, full, v)
      if (type %in% c("text_lang", "lines_lang")) {
        parent <- full[-length(full)]
        pv_ <- db_tpl_get(new, parent)
        if (is.list(pv_) && !length(pv_)) new <- db_tpl_set(new, parent, NULL)
      }
      edit(new)
    }
    bind_input <- function(input_id, path, type, block = NULL) {
      force(path)
      force(type)
      force(block)
      if (exists(input_id, envir = bound, inherits = FALSE)) return(invisible(NULL))
      assign(input_id, TRUE, envir = bound)
      observeEvent(input[[input_id]], {
        if (identical(type, "file")) return(take_image(block, input[[input_id]]))
        apply_value(path, type, input[[input_id]], block)
        if (identical(type, "source_entity")) {
          updateSelectizeInput(session, bs_id(block, "source_attr"), choices = field_columns(input[[input_id]]),
                               selected = "", options = list(create = TRUE))
        }
      }, ignoreInit = TRUE, ignoreNULL = !identical(type, "items"))
      invisible(NULL)
    }
    bs_id <- function(block, key) paste0("bs__", block, "__", key)
    take_image <- function(block, f) {
      if (is.null(f) || !nrow(f)) return(invisible(FALSE))
      ty <- lcqc:::.lcqc_cert_image_type(f$datapath[1])
      if (is.na(ty)) {
        why <- switch(attr(ty, "found") %||% "other",
                      svg = trp("SVG drawings cannot be used: give a PNG or JPEG image."),
                      pdf = trp("PDF files cannot be used: give a PNG or JPEG image."),
                      trp("The file is not a PNG or JPEG image."))
        db_alert(session, trp("Image"), why, "warning")
        return(invisible(FALSE))
      }
      dest <- file.path(tempdir(), paste0("lcqc_tpl_img_", as.integer(Sys.time()), "_", sample.int(1e6, 1), ".", ty))
      file.copy(f$datapath[1], dest, overwrite = TRUE)
      lay <- isolate(ed$layout)
      p <- db_tpl_pos(lay, block)
      if (is.na(p)) return(invisible(FALSE))
      lay$blocks[[p]]$file <- dest
      lay$blocks[[p]]$sha256 <- NULL
      edit(lay)
    }
    observe({
      ed$ui_rev
      sel <- ed$sel
      lay <- isolate(ed$layout)
      p <- db_tpl_pos(lay, sel)
      if (is.na(p)) return()
      b <- lay$blocks[[p]]
      for (s in db_tpl_block_specs(b$type)) bind_input(bs_id(b$id, s$key), s$path, s$type, block = b$id)
    })
    for (s in db_tpl_ts_specs()) local({
      s <- s
      bind_input(paste0("ts_", s$key), s$path, s$type)
    })
    observeEvent(input$ts_name, {
      nm <- db_val(input$ts_name)
      if (is.na(nm) || is.null(ed$vid)) return()
      if (!isTRUE(editable())) return()
      ed$name_new <- if (identical(nm, ed$name)) NULL else nm
    }, ignoreInit = TRUE)
    observeEvent(input$ts_change_note, {
      n <- db_val(input$ts_change_note)
      ed$note <- if (is.na(n)) NULL else n
    }, ignoreInit = TRUE)
    observeEvent(input$ts_copy_en, {
      lay <- ed$layout
      co <- lay$company
      for (l in c("ru", "tr")) {
        if (!is.null(co$name$en)) lay$company$name[[l]] <- co$name$en
        if (!is.null(co$address$en)) lay$company$address[[l]] <- co$address$en
      }
      edit(lay, ui = TRUE)
    })
    observeEvent(input$ts_logo, {
      f <- input$ts_logo
      if (is.null(f) || !nrow(f) || !isTRUE(editable())) return()
      ty <- lcqc:::.lcqc_cert_image_type(f$datapath[1])
      if (is.na(ty)) {
        why <- switch(attr(ty, "found") %||% "other",
                      svg = trp("SVG drawings cannot be used: give a PNG or JPEG image."),
                      pdf = trp("PDF files cannot be used: give a PNG or JPEG image."),
                      trp("The file is not a PNG or JPEG image."))
        return(db_alert(session, trp("Logo"), why, "warning"))
      }
      dest <- file.path(tempdir(), paste0("lcqc_tpl_logo_", sample.int(1e6, 1), ".", ty))
      file.copy(f$datapath[1], dest, overwrite = TRUE)
      ed$logo_new <- dest
      ed$logo_remove <- FALSE
    })
    observeEvent(input$ts_logo_remove, {
      if (!isTRUE(editable())) return()
      ed$logo_new <- NULL
      ed$logo_remove <- !is.null(ed$logo_sha)
    })
    observeEvent(input$ts_terms_lang, {
      l <- input$ts_terms_lang
      if (!l %in% c("en", "ru", "tr")) return()
      for (code in names(lcqc::lcqc_labels("en", "cert_term"))) {
        bind_input(paste0("ts_term_", l, "_", code), list("terms", l, code), "text_lang")
      }
    })

    # ---- save, approve, retire ----
    observeEvent(input$save, {
      if (!isTRUE(editable())) return()
      vals <- list(layout = ed$layout)
      if (!is.null(ed$name_new)) vals$name <- ed$name_new
      if (!is.null(ed$note)) vals$change_note <- ed$note
      logo <- if (!is.null(ed$logo_new)) ed$logo_new else if (isTRUE(ed$logo_remove)) FALSE else NULL
      res <- db_call(lcqc::lcqc_db_template_save, vals, id = ed$vid, row_version = ed$rv, logo = logo, write = TRUE,
                     session = session)
      if (is.null(res)) return()
      load_version(res$tversion_id, keep_undo = TRUE)
      notify(trp("The draft was saved."))
    })
    observeEvent(input$approve, {
      if (!isTRUE(editable())) return()
      if (isTRUE(dirty())) {
        return(db_alert(session, trp("Template"), trp("Save the draft first: only the saved draft can be approved."), "warning"))
      }
      v <- val()
      pr <- v$problems
      lg <- lang()
      if (!isTRUE(v$ok)) {
        er <- pr[pr$severity == "error", , drop = FALSE]
        return(db_modal(session, modalDialog(
          title = trp("The template cannot be approved"), easyClose = TRUE,
          tags$p(trp("Correct these problems first:")),
          tags$ul(class = "lcqc-tpl-problems", lapply(seq_len(nrow(er)), function(i) {
            tags$li(`data-severity` = "error", `data-code` = er$code[i], problem_text(er[i, ], lg))
          })),
          footer = modalButton(trp("Close"))), "tpl_approve_blocked"))
      }
      ph <- any(pr$code == "placeholder")
      db_reason_modal(session, ns, "tpl_approve", trp("Approve this template version?"),
                      trp("Only approved versions are used for certificates. The version approved before is retired."),
                      "approve_ok", trp("Approve"), tr = trp, reason = FALSE,
                      extra = tagList(
                        if (ph) div(class = "lcqc-db-att-banner",
                                    tags$p(trp("The company name or address is still the placeholder LCQC ships.")),
                                    checkboxInput(ns("ap_placeholder"), trp("Approve with the placeholder company data anyway"), FALSE)),
                        db_reason_ui(ns, "ap_reason", "Reason", tr = trp, required = FALSE)))
    })
    observeEvent(input$approve_ok, {
      res <- db_call(lcqc::lcqc_db_template_status, ed$vid, "approved", reason = db_val(input$ap_reason) %|na|% NULL,
                     confirm = if (isTRUE(input$ap_placeholder)) "placeholder", write = TRUE, session = session)
      if (is.null(res)) return()
      db_modal_close(session)
      notify(trp("The template version was approved."))
      load_version(ed$vid)
    })
    observeEvent(input$retire, {
      db_reason_modal(session, ns, "tpl_retire", trp("Retire this template version?"),
                      trp("A retired version is no longer used for new certificates. Certificates already issued keep their layout."),
                      "retire_ok", trp("Retire"), tr = trp, reason_id = "rt_reason", ok_class = "btn-danger")
    })
    observeEvent(input$retire_ok, {
      rs <- db_val(input$rt_reason)
      if (is.na(rs)) return(db_alert(session, trp("Template"), trp("Give a reason."), "warning"))
      res <- db_call(lcqc::lcqc_db_template_status, ed$vid, "retired", reason = rs, write = TRUE, session = session)
      if (is.null(res)) return()
      db_modal_close(session)
      load_version(ed$vid)
    })
    output$export <- downloadHandler(
      filename = function() paste0(gsub("[^A-Za-z0-9 ._-]+", "_", ed$name %||% "template"), " v", ed$version_no, ".lcqctemplate"),
      content = function(file) {
        lcqc::lcqc_db_template_export(db_now(), ed$vid, file)
      })

    # ---- problems ----
    problem_text <- function(row, lg) {
      lab <- db_lbl(lg, "template_problem", row$code)
      fld <- if (!is.na(row$field)) paste0(" (", row$field, ")") else ""
      if (identical(lg, "en")) paste0(lab, fld, ": ", row$message) else paste0(lab, fld)
    }
    block_problems <- function(id) {
      pr <- val()$problems
      lay <- ed$layout
      ids <- db_tpl_ids(lay)
      pr[!is.na(pr$block) & pr$block <= length(ids) & ids[pmax(1L, pr$block)] %in% id, , drop = FALSE]
    }
    output$problems <- renderUI({
      req(ed$layout)
      pr <- val()$problems
      lg <- lang()
      ids <- db_tpl_ids(ed$layout)
      types <- vapply(ed$layout$blocks, `[[`, "", "type")
      if (!nrow(pr)) return(tags$p(class = "lcqc-db-ok", icon("check"), " ", tr("No problems: the template can be approved.")))
      tags$ul(class = "lcqc-tpl-problems", lapply(seq_len(nrow(pr)), function(i) {
        b <- pr$block[i]
        where <- if (!is.na(b) && b <= length(ids)) paste0(tr(DB_TPL_BLOCK_NAMES[[types[b]]] %||% types[b]), " ", b, ": ") else ""
        tags$li(`data-severity` = pr$severity[i], `data-code` = pr$code[i],
                if (!is.na(b) && b <= length(ids)) act("sel", ids[b], where) else NULL, problem_text(pr[i, ], lg))
      }))
    })

    # ---- the editor's screens ----
    output$editor <- renderUI({
      req(!is.null(ed$vid))
      ed$status
      div(class = "lcqc-tpl-editor",
          uiOutput(ns("toolbar")),
          tabsetPanel(id = ns("ed_tab"), type = "pills",
                      tabPanel(tr("Layout"), value = "layout",
                               fluidRow(
                                 column(2, div(class = "lcqc-tpl-pane", tags$h5(tr("Blocks")), uiOutput(ns("palette")))),
                                 column(4, div(class = "lcqc-tpl-pane", tags$h5(tr("Layout")),
                                               tags$p(class = "lcqc-db-muted", style = "font-size: 11.5px;",
                                                      tr("Drag a block to move it, or use Alt+Up / Alt+Down on the selected block.")),
                                               uiOutput(ns("cards")), uiOutput(ns("block_settings")))),
                                 column(6, uiOutput(ns("pv_controls")), uiOutput(ns("preview_msg")),
                                        div(class = "lcqc-tpl-preview",
                                            imageOutput(ns("preview"), width = "auto", height = "auto", click = ns("preview_click")))))),
                      tabPanel(tr("Template settings"), value = "settings", uiOutput(ns("tpl_settings"))),
                      tabPanel(tr("Problems"), value = "problems", uiOutput(ns("problems")))))
    })
    output$toolbar <- renderUI({
      req(!is.null(ed$vid))
      st <- ed$status
      can <- editable()
      pr <- val()$problems
      n_err <- sum(pr$severity == "error")
      tagList(
        div(class = "lcqc-db-toolbar",
            actionButton(ns("back"), tr("Templates"), icon = icon("arrow-left"), class = "btn-default btn-sm"),
            tags$strong(paste0(ed$name_new %||% ed$name, paste0(" ", DB_TPL_DOT, " "), tr("Version"), " ", ed$version_no)),
            tags$span(class = "lcqc-db-badge", style = paste0("background:", switch(st, draft = "#757575", approved = "#2e7d32", "#999"), ";"),
                      tr(DB_TPL_STATUS[[st]] %||% st)),
            if (isTRUE(dirty())) tags$span(class = "lcqc-tpl-dirty", tr("Unsaved changes")),
            if (n_err) act("ed_tab_problems", 1, tags$span(class = "lcqc-db-err", sprintf(tr("%s problems"), n_err))),
            if (identical(st, "draft")) tagList(
              wb("save", tr("Save draft"), "floppy-disk", "btn-primary btn-sm"),
              actionButton(ns("undo"), NULL, icon = icon("rotate-left"), class = "btn-default btn-sm", title = tr("Undo (Ctrl+Z)"),
                           `data-key` = "undo", disabled = if (!length(ed$undo) || !can) "disabled"),
              actionButton(ns("redo"), NULL, icon = icon("rotate-right"), class = "btn-default btn-sm", title = tr("Redo (Ctrl+Y)"),
                           `data-key` = "redo", disabled = if (!length(ed$redo) || !can) "disabled"),
              wb("approve", tr("Approve..."), "check")),
            if (identical(st, "approved")) wb("retire", tr("Retire..."), "box-archive"),
            if (!identical(st, "draft")) wb("new_version", tr("New version"), "code-branch"),
            downloadButton(ns("export"), tr("Export"), class = "btn-default btn-sm"),
            db_help_icon("db_template_help", i18n)),
        if (!identical(st, "draft")) div(class = "lcqc-db-readonly-note", icon("lock"), " ",
                                         tr("Approved and retired versions are frozen. New version makes an editable copy.")),
        if (identical(st, "draft") && !db_writable(session)) db_readonly_note(session, tr)
      )
    })
    observeEvent(input$ed_tab_problems, updateTabsetPanel(session, "ed_tab", selected = "problems"))

    output$palette <- renderUI({
      req(ed$layout)
      can <- editable()
      types <- db_tpl_types(ed$kind)
      have <- vapply(ed$layout$blocks, `[[`, "", "type")
      d <- db_tpl_blocks_def()
      tagList(lapply(types, function(t) {
        off <- isTRUE(d[[t]]$once) && t %in% have
        div(class = paste("lcqc-tpl-palette-item", if (off || !can) "lcqc-tpl-off"), `data-type` = t,
            draggable = if (!off && can) "true" else "false",
            title = if (off) tr("This block can appear only once.") else NULL,
            tags$span(tr(DB_TPL_BLOCK_NAMES[[t]])),
            if (!off && can) tags$button(type = "button", class = "btn btn-default btn-xs", `aria-label` = paste(tr("Add"), tr(DB_TPL_BLOCK_NAMES[[t]])),
                                         onclick = sprintf("Shiny.setInputValue('%s', {type: '%s', at: null}, {priority: 'event'});", ns("add_block"), t),
                                         tr("Add")))
      }))
    })

    output$cards <- renderUI({
      req(ed$layout)
      lay <- ed$layout
      can <- editable()
      sel <- ed$sel
      pr <- val()$problems
      ids <- db_tpl_ids(lay)
      ev <- function(input_id, value) {
        sprintf("event.stopPropagation(); Shiny.setInputValue('%s', %s, {priority: 'event'});", ns(input_id),
                jsonlite::toJSON(value, auto_unbox = TRUE))
      }
      btn <- function(label, onclick, title, icon_name) {
        tags$button(type = "button", class = "btn btn-default btn-xs", title = title, `aria-label` = title, onclick = onclick,
                    icon(icon_name), label)
      }
      div(class = "lcqc-sortable lcqc-tpl-cards", `data-input` = if (can) ns("order"), `data-add-input` = if (can) ns("add_block"),
          lapply(seq_along(lay$blocks), function(i) {
            b <- lay$blocks[[i]]
            bad <- any(!is.na(pr$block) & pr$block == i & pr$severity == "error")
            half <- identical(b$width, "half")
            div(class = paste("lcqc-tpl-card", if (half) "lcqc-tpl-half", if (identical(b$id, sel)) "lcqc-tpl-sel", if (bad) "lcqc-tpl-bad"),
                `data-id` = b$id, tabindex = "0", draggable = if (can) "true" else "false",
                onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'});", ns("sel"), b$id),
                tags$span(class = "lcqc-tpl-name", tr(DB_TPL_BLOCK_NAMES[[b$type]] %||% b$type),
                          if (half) tags$span(class = "lcqc-db-muted", paste0(paste0(" ", DB_TPL_DOT, " "), tr("half width")))),
                if (bad) tags$span(class = "lcqc-db-err", icon("triangle-exclamation")),
                if (can) tagList(
                  btn(NULL, ev("move", list(id = b$id, dir = "up")), tr("Move up"), "arrow-up"),
                  btn(NULL, ev("move", list(id = b$id, dir = "down")), tr("Move down"), "arrow-down"),
                  if (!identical(b$type, "page_break")) btn(NULL, ev("width", b$id), if (half) tr("Full width") else tr("Half width"),
                                                            if (half) "left-right" else "table-columns"),
                  btn(NULL, ev("remove", b$id), tr("Remove"), "trash")))
          }))
    })

    widget <- function(id, s, value, lg) {
      lab <- if (!is.null(s$col_label)) db_lbl(lg, "cert_col", s$col_label) else tr(s$label)
      switch(s$widget,
             text = textInput(id, lab, value = db_txt(paste(unlist(value), collapse = " ")), width = "100%"),
             textarea = textAreaInput(id, lab, value = paste(unlist(value), collapse = "\n"), rows = 3, width = "100%", resize = "vertical"),
             check = checkboxInput(id, lab, value = isTRUE(as.logical(unlist(value))[1])),
             select = selectInput(id, lab, choices = stats::setNames(names(s$choices), vapply(unname(s$choices), tr, "")),
                                  selected = as.character(unlist(value))[1], width = "100%"),
             num = numericInput(id, lab, value = suppressWarnings(as.numeric(unlist(value))[1]), min = s$min, max = s$max,
                                step = s$step, width = "100%"),
             items = db_tpl_items_input(id, lab, s$choices, selected = unlist(value),
                                        labels = db_lbl(lg, s$lgroup, s$choices)),
             NULL)
    }
    # Groups of three language inputs as one row (EN, RU, TR).
    lang_row <- function(ids, specs, values, label, textarea = FALSE) {
      div(class = "form-group",
          tags$label(class = "control-label", tr(label)),
          div(class = "lcqc-tpl-langs", lapply(seq_along(ids), function(i) {
            l <- toupper(specs[[i]]$lang)
            if (textarea) textAreaInput(ids[i], l, value = paste(unlist(values[[i]]), collapse = "\n"), rows = 3, resize = "vertical")
            else textInput(ids[i], l, value = db_txt(paste(unlist(values[[i]]), collapse = " ")))
          })))
    }
    render_specs <- function(specs, id_of, value_of, lg, attr_ui = NULL) {
      out <- list()
      labs <- list()
      i <- 1L
      while (i <= length(specs)) {
        s <- specs[[i]]
        if (!is.null(s$col)) {
          labs[[length(labs) + 1L]] <- s
          i <- i + 1L
          next
        }
        if (!is.null(s$group)) {
          g <- specs[vapply(specs, function(z) identical(z$group, s$group), TRUE)]
          out[[length(out) + 1L]] <- lang_row(vapply(g, id_of, ""), g, lapply(g, value_of), s$label, textarea = identical(s$widget, "textarea"))
          i <- i + length(g)
          next
        }
        if (identical(s$widget, "file")) {
          out[[length(out) + 1L]] <- fileInput(id_of(s), tr(s$label), accept = c(".png", ".jpg", ".jpeg"), width = "100%")
        } else if (identical(s$widget, "attr")) {
          if (is.function(attr_ui)) out[[length(out) + 1L]] <- attr_ui(s)
        } else {
          out[[length(out) + 1L]] <- widget(id_of(s), s, value_of(s), lg)
        }
        i <- i + 1L
      }
      if (length(labs)) {
        cols <- unique(vapply(labs, `[[`, "", "col"))
        out[[length(out) + 1L]] <- tags$details(
          tags$summary(tr("Column headings (empty: the standard heading)")),
          tags$table(class = "table table-condensed lcqc-db-table",
                     tags$thead(tags$tr(tags$th(""), tags$th("EN"), tags$th("RU"), tags$th("TR"))),
                     tags$tbody(lapply(cols, function(cl) {
                       g <- labs[vapply(labs, function(z) identical(z$col, cl), TRUE)]
                       tags$tr(tags$td(db_lbl(lg, "cert_col", cl)),
                               lapply(g, function(z) tags$td(textInput(id_of(z), NULL, value = db_txt(paste(unlist(value_of(z)), collapse = " ")), width = "100%"))))
                     }))))
      }
      out
    }
    output$block_settings <- renderUI({
      ed$ui_rev
      sel <- ed$sel
      lay <- isolate(ed$layout)
      req(lay)
      p <- db_tpl_pos(lay, sel)
      if (is.na(p)) return(div(class = "lcqc-tpl-settings lcqc-db-muted", tr("Select a block to change its settings.")))
      b <- lay$blocks[[p]]
      lg <- isolate(lang())
      specs <- db_tpl_block_specs(b$type)
      id_of <- function(s) ns(bs_id(b$id, s$key))
      value_of <- function(s) {
        if (identical(s$type, "source_entity")) return(strsplit(as.character(b$source %||% ""), ".", fixed = TRUE)[[1]][1])
        if (identical(s$type, "source_attr")) {
          parts <- strsplit(as.character(b$source %||% ""), ".", fixed = TRUE)[[1]]
          return(if (length(parts) >= 2) paste(parts[-1], collapse = ".") else "")
        }
        db_tpl_get(b, s$path)
      }
      pr <- isolate(block_problems(b$id))
      extra <- NULL
      attr_ui <- function(s_attr) {
        ent <- value_of(Filter(function(z) identical(z$key, "source_entity"), specs)[[1]])
        selectizeInput(id_of(s_attr), tr("Attribute"), choices = unique(c(value_of(s_attr), field_columns(ent))),
                       selected = value_of(s_attr), options = list(create = TRUE), width = "100%")
      }
      if (identical(b$type, "text")) {
        extra <- tags$p(class = "lcqc-db-muted", style = "font-size: 11.5px;",
                        tr("Tokens filled in on the certificate:"), " ", tags$code("{serial} {part_number} {lot} {product} {test_date} {number} {revision} {verify}"))
      }
      if (identical(b$type, "image")) {
        f <- as.character(unlist(b$file))[1]
        extra <- tags$p(class = "lcqc-db-muted", style = "font-size: 11.5px;",
                        if (!is.null(b$file)) paste0(tr("New image, archived when the draft is saved:"), " ", basename(f))
                        else if (!is.null(b$sha256)) paste0(tr("Archived image"), " ", substr(b$sha256, 1, 12))
                        else tr("No image yet."))
      }
      div(class = "lcqc-tpl-settings",
          tags$h5(icon("sliders"), " ", tr(DB_TPL_BLOCK_NAMES[[b$type]] %||% b$type)),
          if (nrow(pr)) tags$ul(class = "lcqc-tpl-problems", lapply(seq_len(nrow(pr)), function(i) {
            tags$li(`data-severity` = pr$severity[i], `data-code` = pr$code[i], problem_text(pr[i, ], lg))
          })),
          render_specs(specs, id_of, value_of, lg, attr_ui),
          extra)
    })
    # The attributes a field block can read from an entity (the columns of its table; lot properties are free names).
    field_columns <- function(ent) {
      tb <- DB_TPL_ENTITY_TABLES[ent]
      if (is.na(tb)) return(character())
      if (!is.null(cache[[paste0("cols_", tb)]])) return(cache[[paste0("cols_", tb)]])
      cols <- tryCatch(lcqc::lcqc_db_read(db_now(), function(con) DBI::dbListFields(con, tb)), error = function(e) character())
      cols <- setdiff(cols, c("row_version", "created_by", "updated_by", "uid"))
      assign(paste0("cols_", tb), cols, envir = cache)
      cols
    }

    output$tpl_settings <- renderUI({
      ed$ui_rev
      ed$logo_new
      ed$logo_remove
      lay <- isolate(ed$layout)
      req(lay)
      lg <- isolate(lang())
      specs <- db_tpl_ts_specs()
      byk <- stats::setNames(specs, vapply(specs, `[[`, "", "key"))
      id_of <- function(s) ns(paste0("ts_", s$key))
      value_of <- function(s) db_tpl_get(lay, s$path)
      one <- function(k) widget(id_of(byk[[k]]), byk[[k]], value_of(byk[[k]]), lg)
      grp <- function(key) {
        g <- specs[vapply(specs, function(z) identical(z$group, key), TRUE)]
        lang_row(vapply(g, id_of, ""), g, lapply(g, value_of), g[[1]]$label, textarea = identical(g[[1]]$widget, "textarea"))
      }
      codes <- lcqc::lcqc_db_codes()$cert_lang
      allowed <- as.character(unlist(lay$languages$allowed))
      lang_lab <- function(cd) paste(vapply(strsplit(cd, "+", fixed = TRUE)[[1]], function(l) tr(DB_TPL_LANG_NAMES[[l]] %||% l), ""),
                                     collapse = " + ")
      logo_state <- if (!is.null(ed$logo_new)) tr("New logo, archived when the draft is saved.")
                    else if (isTRUE(ed$logo_remove)) tr("The logo is removed when the draft is saved.")
                    else if (!is.null(ed$logo_sha)) tr("Logo archived.") else tr("No logo: the certificate shows an empty logo box.")
      sec <- function(title, ...) div(class = "lcqc-db-section", tags$h5(tr(title)), ...)
      fluidRow(
        column(6,
               sec("Template",
                   textInput(ns("ts_name"), tr("Template name"), value = ed$name_new %||% ed$name, width = "100%"),
                   textInput(ns("ts_change_note"), tr("What changed (saved with the version)"), value = ed$note %||% "", width = "100%")),
               sec("Company",
                   grp("company_name"), grp("company_address"),
                   actionButton(ns("ts_copy_en"), tr("Copy EN to RU and TR"), icon = icon("copy"), class = "btn-default btn-xs"),
                   div(class = "lcqc-db-filters", one("phone"), one("web"), one("email"))),
               sec("Logo",
                   tags$p(class = "lcqc-db-muted", logo_state),
                   fileInput(ns("ts_logo"), tr("Logo (PNG or JPEG; SVG and PDF cannot be used)"), accept = c(".png", ".jpg", ".jpeg"), width = "100%"),
                   if (!is.null(ed$logo_sha) || !is.null(ed$logo_new)) actionButton(ns("ts_logo_remove"), tr("Remove the logo"), icon = icon("trash"), class = "btn-default btn-xs")),
               sec("Page",
                   div(class = "lcqc-db-filters", one("accent"), one("fail_col"), one("limit_col"), one("font_size")),
                   div(class = "lcqc-db-filters", one("margin_1"), one("margin_2"), one("margin_3"), one("margin_4")),
                   one("header_repeat"), one("form_number"),
                   tags$label(class = "control-label", tr("Footer")),
                   one("footer_number_rev_page"), one("footer_template_version"), one("footer_verify_line"), one("footer_url"),
                   one("footer_software"))),
        column(6,
               sec("Languages",
                   db_tpl_items_input(ns("ts_lang_allowed"), tr("Allowed languages"), codes, selected = allowed,
                                      labels = vapply(codes, lang_lab, "")),
                   selectInput(ns("ts_lang_default"), tr("Default language"), choices = stats::setNames(allowed, vapply(allowed, lang_lab, "")),
                               selected = as.character(unlist(lay$languages$default))[1])),
               sec("Lookup URL and QR code",
                   one("lookup_url"),
                   tags$p(class = "lcqc-db-muted", style = "font-size: 11.5px;", tr("Tokens:"), " ",
                          tags$code("{serial} {part_number} {lot} {number} {revision} {verify} {uid}")),
                   one("lookup_qr"), one("lookup_print_url"),
                   div(class = "lcqc-db-filters", textInput(ns("ts_test_serial"), tr("Test with serial number"), width = "220px")),
                   uiOutput(ns("ts_url_test"))),
               sec("Decimals of the peak table (where no specification gives them)",
                   div(class = "lcqc-db-filters", one("dec_rt"), one("dec_k"), one("dec_N"), one("dec_asym"), one("dec_Rs"), one("dec_alpha"))),
               sec("Printing",
                   one("deviation_print"), one("retest_print")),
               sec("Fixed words",
                   tags$p(class = "lcqc-db-muted", style = "font-size: 11.5px;", tr("Replace the standard words of the certificate for this template (empty: the standard word).")),
                   selectInput(ns("ts_terms_lang"), tr("Language"), choices = stats::setNames(c("", "en", "ru", "tr"),
                                                                                         c(tr("Choose..."), vapply(c("en", "ru", "tr"), function(l) tr(DB_TPL_LANG_NAMES[[l]]), ""))),
                               selected = ""),
                   uiOutput(ns("ts_terms")))))
    })
    output$ts_terms <- renderUI({
      l <- input$ts_terms_lang
      req(l %in% c("en", "ru", "tr"))
      ed$ui_rev
      lay <- isolate(ed$layout)
      std <- lcqc::lcqc_labels(l, "cert_term")
      tags$table(class = "table table-condensed lcqc-db-table",
                 tags$tbody(lapply(names(std), function(code) tags$tr(
                   tags$td(style = "max-width: 260px; font-size: 11.5px;", std[[code]]),
                   tags$td(textInput(ns(paste0("ts_term_", l, "_", code)), NULL, value = db_txt(paste(unlist(db_tpl_get(lay, list("terms", l, code))), collapse = " ")),
                                     width = "100%"))))))
    })
    output$ts_url_test <- renderUI({
      req(ed$layout)
      url <- as.character(unlist(ed$layout$lookup$url))[1] %||% ""
      if (is.na(url) || !nzchar(url)) return(tags$p(class = "lcqc-db-muted", tr("No lookup URL: the certificate has no QR code and no URL.")))
      sn <- db_val(input$ts_test_serial)
      vals <- list(serial = if (is.na(sn)) "SN-0001" else sn, part_number = "PN-0001", lot = "LOT-0001", revision = "0",
                   verify = "ABCD-EFGH-JKLM", uid = "00000000-0000-0000-0000-000000000000")
      if (!is.na(sn)) {
        cl <- tryCatch(lcqc::lcqc_db_column(db_now(), sn), error = function(e) NULL)
        if (!is.null(cl$column)) {
          vals$part_number <- cl$column$part_number %||% vals$part_number
          vals$lot <- cl$column$lot_number %||% vals$lot
        }
      }
      nx <- tryCatch(lcqc::lcqc_db_cert_next_number(db_now()), error = function(e) NULL)
      vals$number <- if (!is.null(nx)) nx$number else "CC-0000-00001"
      ex <- db_tpl_url_expand(url, vals)
      long <- nchar(ex, "bytes") > 213L || any(val()$problems$code == "url_long")
      tagList(tags$p(tr("Expanded URL:"), " ", tags$code(ex), paste0(" (", nchar(ex, "bytes"), " ", tr("bytes"), ")")),
              if (long) tags$p(class = "lcqc-db-warn", icon("triangle-exclamation"), " ",
                               tr("The URL is long: a QR code holds at most 213 bytes, and a request whose URL is longer is refused.")))
    })

    # ---- the live preview ----
    samples <- reactive({
      req(!is.null(ed$vid))
      rev()
      cols <- tryCatch(lcqc::lcqc_db_list(db_now(), "column"), error = function(e) NULL)
      if (is.null(cols) || !nrow(cols) || is.null(cols$latest_verdict)) return(character())
      cols <- cols[!is.na(cols$latest_verdict) & cols$latest_verdict == "pass", , drop = FALSE]
      if (!nrow(cols)) return(character())
      cols <- cols[order(as.character(cols$tested_at), decreasing = TRUE), , drop = FALSE]
      cols <- utils::head(cols, 30)
      stats::setNames(as.character(cols$column_id), paste0(cols$serial, " (", db_txt(cols$part_number), ", ", db_fmt_date(cols$tested_at), ")"))
    })
    # The default sample: the newest passing column whose certificate would use this template (else the synthetic one).
    default_sample <- function(tid) {
      s <- tryCatch(isolate(samples()), error = function(e) character())
      for (cid in utils::head(unname(s), 10)) {
        t <- tryCatch(lcqc::lcqc_db_template_for(db_now(), column = as.integer(cid)), error = function(e) NULL)
        if (!is.null(t) && identical(as.integer(t$template_id), as.integer(tid))) return(cid)
      }
      ""
    }
    pv_langs <- reactiveVal(NULL)
    pv_pages <- reactiveVal(1L)
    observe({
      req(ed$layout)
      pv_langs(list(allowed = as.character(unlist(ed$layout$languages$allowed)),
                    default = as.character(unlist(ed$layout$languages$default))[1]))
    })
    observe({
      a <- pv_langs()
      req(a)
      updateSelectInput(session, "ts_lang_default", choices = a$allowed, selected = a$default)
    })
    output$pv_controls <- renderUI({
      lg <- pv_langs()
      req(lg)
      allowed <- lg$allowed
      cur <- isolate(input$pv_lang)
      if (is.null(cur) || !cur %in% allowed) cur <- lg$default
      n <- pv_pages()
      pg <- isolate(input$pv_page) %||% "1"
      s <- samples()
      div(class = "lcqc-db-filters",
          selectInput(ns("pv_lang"), tr("Language"), choices = allowed, selected = cur, width = "110px"),
          selectInput(ns("pv_page"), tr("Page"), choices = as.character(seq_len(max(1L, n))),
                      selected = if (as.integer(pg) <= n) pg else "1", width = "80px"),
          selectInput(ns("pv_sample"), tr("Sample"), choices = c(stats::setNames("", tr("Synthetic sample")), s),
                      selected = isolate(ed$sample), width = "260px"),
          downloadButton(ns("pv_pdf"), tr("Open PDF"), class = "btn-default btn-sm"))
    })
    observeEvent(input$pv_sample, ed$sample <- input$pv_sample, ignoreInit = TRUE)
    sample_payload <- reactive({
      s <- ed$sample
      if (is.null(s) || !nzchar(s)) return(NULL)
      pl <- tryCatch(lcqc::lcqc_db_certificate_payload(db_now(), column = as.integer(s)), error = function(e) e)
      if (inherits(pl, "error")) {
        attr(pl, "why") <- db_condition_text(pl, tr, isolate(lang()))
        return(pl)
      }
      attr(pl, "chrom") <- tryCatch(lcqc:::.lcqc_cert_chrom(db_now(), pl$figure$analysis_file_sha256), error = function(e) NULL)
      pl
    })
    logo_path <- function() {
      if (!is.null(ed$logo_new)) return(ed$logo_new)
      if (isTRUE(ed$logo_remove) || is.null(ed$logo_sha)) return(NULL)
      k <- paste0("logo_", ed$logo_sha)
      if (is.null(cache[[k]]) || !file.exists(cache[[k]])) {
        assign(k, tryCatch(lcqc::lcqc_archive_get(db_now(), ed$logo_sha), error = function(e) NULL), envir = cache)
      }
      cache[[k]]
    }
    # What a preview draws: the payload, and the template (the layout with new images given their SHA-256, the logo).
    pv_build <- function(lay) {
      imgs <- list()
      for (i in seq_along(lay$blocks)) {
        b <- lay$blocks[[i]]
        if (identical(b$type, "image") && !is.null(b$file)) {
          f <- as.character(unlist(b$file))[1]
          if (file.exists(f)) {
            sha <- lcqc:::lcqc_sha256(f)
            lay$blocks[[i]]$sha256 <- sha
            imgs[[length(imgs) + 1L]] <- list(path = f, sha256 = sha)
          }
          lay$blocks[[i]]$file <- NULL
        }
      }
      pl <- sample_payload()
      note <- NULL
      if (inherits(pl, "error")) {
        note <- attr(pl, "why")
        pl <- NULL
      }
      p <- if (is.null(pl)) lcqc::lcqc_cert_sample_payload(lay) else pl
      p$template$logo_sha256 <- NULL
      lp <- logo_path()
      list(payload = p, note = note,
           template = list(layout = lay, logo = if (!is.null(lp)) list(path = lp), images = imgs))
    }
    pv_in <- reactive({
      req(ed$layout, !is.null(ed$vid))
      list(layout = ed$layout, lang = input$pv_lang, page = input$pv_page, sample = ed$sample, logo = c(ed$logo_new, ed$logo_sha, ed$logo_remove))
    })
    pv_in_d <- debounce(pv_in, 500)
    observe({
      x <- pv_in_d()
      isolate({
        v <- lcqc::lcqc_template_validate(x$layout, kind = ed$kind)
        if (!isTRUE(v$ok)) {
          pv$msg <- tr("The layout cannot be drawn until its problems are corrected (see Problems).")
          return()
        }
        allowed <- as.character(unlist(x$layout$languages$allowed))
        lg <- if (!is.null(x$lang) && x$lang %in% allowed) x$lang else as.character(unlist(x$layout$languages$default))[1]
        page <- suppressWarnings(as.integer(x$page %||% 1L))
        if (is.na(page)) page <- 1L
        b <- tryCatch(pv_build(x$layout), error = function(e) e)
        r <- if (inherits(b, "error")) b else tryCatch(
          lcqc::lcqc_db_certificate_preview(db_now(), payload = b$payload, template = b$template, lang = lg, as = "png",
                                            page = page, dpi = DB_TPL_DPI),
          error = function(e) e)
        if (inherits(r, "error")) {
          pv$msg <- paste0(tr("The preview could not be drawn:"), " ", db_condition_text(r, tr, lang()))
          return()
        }
        old <- pv$last$file
        pm <- attr(r, "page_mm")
        pv_pages(as.integer(attr(r, "pages")))
        pv$last <- list(file = as.character(r), pages = attr(r, "pages"), page = attr(r, "page"), boxes = attr(r, "boxes"),
                        page_mm = pm, lang = lg, w = round(pm[["w"]] / 25.4 * DB_TPL_DPI),
                        h = round(pm[["h"]] / 25.4 * DB_TPL_DPI), at = Sys.time())
        pv$msg <- b$note
        if (!is.null(old) && !identical(old, as.character(r))) unlink(old)
      })
    })
    output$preview_msg <- renderUI({
      m <- pv$msg
      n <- pv$last$pages
      tagList(if (!is.null(n)) tags$p(class = "lcqc-db-muted", style = "font-size: 11.5px; margin: 0;",
                                      sprintf(tr("Page %s of %s"), pv$last$page, n), paste0(" ", DB_TPL_DOT, " "),
                                      tr("PREVIEW - NOT A CERTIFICATE. Click a block to select it.")),
              if (!is.null(m)) div(class = "lcqc-db-readonly-note", m))
    })
    output$preview <- renderImage({
      x <- pv$last
      req(!is.null(x), file.exists(x$file))
      list(src = x$file, width = x$w, height = x$h, alt = tr("Preview"), contentType = "image/png")
    }, deleteFile = FALSE)
    observeEvent(input$preview_click, {
      x <- pv$last
      cl <- input$preview_click
      if (is.null(x) || is.null(cl$x) || !nrow(x$boxes)) return()
      mx <- as.numeric(cl$x) / x$w * x$page_mm[["w"]]
      my <- as.numeric(cl$y) / x$h * x$page_mm[["h"]]
      bx <- x$boxes
      hit <- which(mx >= bx$x_mm & mx <= bx$x_mm + bx$w_mm & my >= bx$y_mm & my <= bx$y_mm + bx$h_mm)
      if (!length(hit)) return()
      id <- bx$id[hit[length(hit)]]
      if (!is.na(db_tpl_pos(ed$layout, id))) {
        ed$sel <- id
        updateTabsetPanel(session, "ed_tab", selected = "layout")
      }
    })
    output$pv_pdf <- downloadHandler(
      filename = function() paste0("preview ", gsub("[^A-Za-z0-9 ._-]+", "_", ed$name %||% "template"), ".pdf"),
      content = function(file) {
        b <- pv_build(ed$layout)
        lg <- pv$last$lang %||% as.character(unlist(ed$layout$languages$default))[1]
        lcqc::lcqc_db_certificate_preview(db_now(), payload = b$payload, template = b$template, lang = lg, as = "pdf", file = file)
      })

    invisible(list(open = function(vid) load_version(vid), editor = ed))
  })
}
