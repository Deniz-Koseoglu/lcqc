# ui_modules/db_templates_ui.R
#
# Certificate templates (design/phase3_certificates_spec.md 5.3, 6.4; WP5 unit U-TPL): the list of templates with
# their versions, and the layout editor (blocks, layout, live preview; template settings). Embedded by the Products
# page as its sub-tab "Certificate templates"; the server is db_templates_server() (server_modules/db_templates_server.R).
# Drag to reorder: www/js/lcqc-sortable.js (db_tpl_dep()).

# The script of the editor (drag to reorder, keyboard moves, undo keys, "leave with unsaved changes?"); the version
# carries the file's modification time so that a browser never keeps an old copy.
db_tpl_dep <- function() {
  www <- system.file("shiny-app", "www", package = "lcqc")
  if (!nzchar(www)) www <- normalizePath("www", mustWork = FALSE)
  mt <- suppressWarnings(as.integer(file.mtime(file.path(www, "js", "lcqc-sortable.js"))))
  if (!length(mt) || is.na(mt)) mt <- 0L
  htmltools::htmlDependency("lcqc-sortable", paste0("1.0.", mt), src = c(file = www), script = "js/lcqc-sortable.js",
                            all_files = FALSE)
}

db_tpl_css <- function() {
  tags$style(HTML(paste0(
    ".lcqc-tpl-palette-item { display: flex; justify-content: space-between; align-items: center; border: 1px dashed #b8c4d0;",
    " border-radius: 5px; padding: 3px 6px; margin-bottom: 4px; background: #f8fafc; cursor: grab; font-size: 12.5px; }",
    ".lcqc-tpl-palette-item.lcqc-tpl-off { opacity: 0.45; cursor: default; }",
    ".lcqc-tpl-cards { min-height: 60px; border-radius: 6px; padding: 2px; }",
    ".lcqc-tpl-cards.lcqc-drop-here { outline: 2px dashed #4A6A8A; }",
    ".lcqc-tpl-card { border: 1px solid #d5dbe1; border-left: 4px solid #4A6A8A; border-radius: 5px; padding: 4px 6px;",
    " margin-bottom: 4px; background: #fff; cursor: grab; display: flex; flex-wrap: wrap; align-items: center; gap: 4px; }",
    ".lcqc-tpl-card.lcqc-tpl-half { margin-left: 18px; border-left-color: #8aa4bf; }",
    ".lcqc-tpl-card.lcqc-tpl-sel { background: #eef4fb; border-color: #4A6A8A; }",
    ".lcqc-tpl-card.lcqc-tpl-bad { border-left-color: #c62828; }",
    ".lcqc-tpl-card .lcqc-tpl-name { flex: 1 1 auto; font-weight: 600; font-size: 12.5px; }",
    ".lcqc-tpl-card .btn { padding: 0 5px; font-size: 11.5px; }",
    ".lcqc-tpl-card:focus, .lcqc-sort-item:focus { outline: 2px solid #f0a500; }",
    ".lcqc-dragging { opacity: 0.4; }",
    ".lcqc-sort-item { cursor: grab; margin: 1px 0 !important; padding: 1px 4px; border-radius: 3px; }",
    ".lcqc-sort-item:hover { background: #f2f5f8; }",
    ".lcqc-tpl-pane { max-height: 78vh; overflow: auto; }",
    ".lcqc-tpl-preview { overflow: auto; max-height: 78vh; border: 1px solid #ddd; background: #888; padding: 6px; }",
    ".lcqc-tpl-preview img { box-shadow: 0 1px 6px rgba(0,0,0,0.4); cursor: crosshair; }",
    ".lcqc-tpl-settings { border-top: 1px solid #eee; margin-top: 8px; padding-top: 6px; }",
    ".lcqc-tpl-settings .form-group { margin-bottom: 6px; }",
    ".lcqc-tpl-langs { display: grid; grid-template-columns: repeat(3, 1fr); gap: 4px; }",
    ".lcqc-tpl-problems li[data-severity='error'] { color: #c62828; } .lcqc-tpl-problems li[data-severity='warning'] { color: #b26a00; }",
    ".lcqc-tpl-dirty { color: #b26a00; font-weight: 600; }"
  )))
}

db_templates_ui <- function(id, i18n) {
  ns <- NS(id)
  tagList(
    db_pages_css(),
    db_tpl_css(),
    db_tpl_dep(),
    uiOutput(ns("note")),
    uiOutput(ns("list_view")),
    uiOutput(ns("editor"))
  )
}
