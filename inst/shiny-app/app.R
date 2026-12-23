# Sys.setlocale("LC_ALL","English")
# inst/shiny-app/app.R
library(lcqc)
library(shiny)
library(shiny.i18n)
library(shinyjs)
library(shinyalert)
library(shinyWidgets)
library(rintrojs)
library(V8)
library(ggplot2)
library(shinythemes)
library(plotly)
library(jsonlite)
library(shinyFiles)
library(fs)
library(shinyhelper)
library(waiter)

# The app's R files are saved in UTF-8 (labels with degree and micro signs, Russian and Turkish words). Where R does
# not run in UTF-8 (Windows 10 before version 1903), source() reads them in the Windows code page: these labels come
# out garbled, so their translations are no longer found, and a character the code page lacks stops the app. They
# are therefore read as UTF-8, as Shiny reads app.R itself. (source(encoding = "UTF-8") is not enough: it converts
# the text to the code page.) A helper file that a module file sources itself is read the same way, but only when
# that source() call stands on its own at the top level of the module file (test-shiny-syntax.R checks this).
# Line numbers are kept for debugging when R keeps them (option keep.source, as in an interactive session).
source_utf8 <- function(file) {
  lines <- readLines(file, encoding = "UTF-8", warn = FALSE)
  keep <- isTRUE(getOption("keep.source"))
  exprs <- parse(text = lines, srcfile = if (keep) srcfilecopy(file, lines) else file, keep.source = keep, encoding = "UTF-8")
  for (e in exprs) {
    if (is.call(e) && (identical(e[[1]], as.name("source")) || identical(e[[1]], quote(base::source)))) {
      source_utf8(eval(match.call(base::source, e)$file, globalenv()))
    } else {
      eval(e, globalenv())
    }
  }
  invisible(NULL)
}

# Source server and UI module files
source_utf8(system.file("shiny-app", "server_modules", "tab1_infile_read_server.R", package = "lcqc"))
source_utf8(system.file("shiny-app", "server_modules", "tab2_baseline_correction_server.R", package = "lcqc"))
source_utf8(system.file("shiny-app", "server_modules", "tab3_smoothing_server.R", package = "lcqc"))
source_utf8(system.file("shiny-app", "server_modules", "tab4_peak_detect_server.R", package = "lcqc"))
source_utf8(system.file("shiny-app", "server_modules", "tab5_integration_server.R", package = "lcqc"))
source_utf8(system.file("shiny-app", "server_modules", "tab6_deconvolution_server.R", package = "lcqc"))
source_utf8(system.file("shiny-app", "server_modules", "tab7_peak_symmetry_server.R", package = "lcqc"))
source_utf8(system.file("shiny-app", "server_modules", "tab8_performance_metrics_server.R", package = "lcqc"))
source_utf8(system.file("shiny-app", "server_modules", "tab9_report_server.R", package = "lcqc"))
source_utf8(system.file("shiny-app", "server_modules", "export_server.R", package = "lcqc"))
source_utf8(system.file("shiny-app", "ui_modules", "status_bar_ui.R", package = "lcqc"))
source_utf8(system.file("shiny-app", "ui_modules", "settings_modal_ui.R", package = "lcqc"))


source_utf8(system.file("shiny-app", "ui_modules", "tab1_infile_read_ui.R", package = "lcqc"))
source_utf8(system.file("shiny-app", "ui_modules", "tab2_baseline_correction_ui.R", package = "lcqc"))
source_utf8(system.file("shiny-app", "ui_modules", "tab3_smoothing_ui.R", package = "lcqc"))
source_utf8(system.file("shiny-app", "ui_modules", "tab4_peak_detect_ui.R", package = "lcqc"))
source_utf8(system.file("shiny-app", "ui_modules", "tab5_integration_ui.R", package = "lcqc"))
source_utf8(system.file("shiny-app", "ui_modules", "tab6_deconvolution_ui.R", package = "lcqc"))
source_utf8(system.file("shiny-app", "ui_modules", "tab7_peak_symmetry_ui.R", package = "lcqc"))
source_utf8(system.file("shiny-app", "ui_modules", "tab8_performance_metrics_ui.R", package = "lcqc"))
source_utf8(system.file("shiny-app", "ui_modules", "tab9_report_ui.R", package = "lcqc"))
source_utf8(system.file("shiny-app", "ui_modules", "export_modal_ui.R", package = "lcqc"))
source_utf8(system.file("shiny-app", "server_modules", "status_bar_server.R", package = "lcqc"))
source_utf8(system.file("shiny-app", "server_modules", "settings_server.R", package = "lcqc"))


source_utf8(system.file("shiny-app", "utils", "data_loading.R", package = "lcqc"))
source_utf8(system.file("shiny-app", "utils", "helper.R", package = "lcqc"))
source_utf8(system.file("shiny-app", "utils", "session_state.R", package = "lcqc"))
source_utf8(system.file("shiny-app", "utils", "info_translator.R", package = "lcqc"))
# Shared tag utilities (flatten_tag_text, safe_tag_text, %||%). Used by
# input_help.R, range_badges.R, peak_indices_badge.R, and other utilities
# that need to convert i18n-wrapped tags to plain text.
source_utf8(system.file("shiny-app", "utils", "tag_utils.R", package = "lcqc"))
# Shared live range-check helper (task 7 onward — used by smoothing tab,
# peak detection tab, integration tab, performance metrics tab, reporting
# tab). Provides range_badge_input() and register_range_check().
source_utf8(system.file("shiny-app", "utils", "range_badges.R", package = "lcqc"))
# Shared peak-picker modal helper. Used by Peak Symmetry (tab 7),
# Performance Metrics (tab 8), and Reporting (tab 9). Consolidates 5
# near-identical modal implementations into one parameterized function.
source_utf8(system.file("shiny-app", "utils", "peak_picker_modal.R", package = "lcqc"))
# Shared peak-indices badge helper. Provides peak_indices_input() and
# register_peak_indices_badge() — wraps the "1–N (X left)" countdown
# badge first developed for the Reporting tab and now reused across
# Peak Symmetry (tab 7) and Performance Metrics (tab 8) for any
# comma-separated peak-index textInput.
source_utf8(system.file("shiny-app", "utils", "peak_indices_badge.R", package = "lcqc"))
# Run-time estimate of a deconvolution (tab 6).
source_utf8(system.file("shiny-app", "utils", "decon_time.R", package = "lcqc"))

# Shared empty-state placeholder for output panels (the "Output data
# will appear here" component shown before any data has been
# generated for that tab). Pattern adapted from supeRcrit.
source_utf8(system.file("shiny-app", "utils", "empty_state.R", package = "lcqc"))

# Per-field blue help icons (task 3): a tiny SVG `?` circle that, on
# click, opens a Bootstrap modal whose body is read live from the
# icon's hidden i18n payload spans. The modal trigger handler is
# defined in app.R's tags$head JS block ("lcqc-input-help-handler").
source_utf8(system.file("shiny-app", "utils", "input_help.R", package = "lcqc"))
# Consolidated helper for registering help button outputs across server modules.
source_utf8(system.file("shiny-app", "utils", "help_buttons.R", package = "lcqc"))

# Database (Phase 2): every utils/db_*.R, ui_modules/db_*_ui.R and server_modules/db_*_server.R, so that a page of
# the Database tab is added by adding its files (see ui_modules/db_ui.R). Nothing here loads DBI/RSQLite: with no
# database configured they are never loaded.
for (db_dir in c("utils", "ui_modules", "server_modules")) {
  for (db_file in sort(list.files(system.file("shiny-app", db_dir, package = "lcqc"), pattern = "^db_.*\\.R$", full.names = TRUE))) {
    source_utf8(db_file)
  }
}

source_utf8(system.file("shiny-app", "intro", "general_intro.R", package = "lcqc"))
sapply(paste0("tab", 1:9, "_intro.R"), function(file) {
  source_utf8(system.file("shiny-app", "intro", file, package = "lcqc"))
})



version <- as.character(packageVersion("lcqc"))
# Title displayed in the app header is just the bare package name now.
# The version number lives inside the About modal (opened by clicking
# the title) — see server-side observeEvent(input$show_about, ...).
lib_name <- "LCQC"
html_title <- lib_name  # kept for any legacy references
# The merged file goes to this R session's temp folder: the app folder may be read-only (desktop install)
i18n_dir <- file.path(tempdir(), "lcqc-i18n")
merge_translation_jsons(dir_path = "./www/i18n/", output_filename = "translation.json", output_dir = i18n_dir)

i18n <- Translator$new(translation_json_path = file.path(i18n_dir, "translation.json"))
i18n$use_js() #This needs to be called in order for live translation to work in the dashboard header (or anywhere else)

# i18n <- Translator$new(translation_json_path = system.file("shiny-app", "www","i18n","translation.json", package = "lcqc"))
i18n$set_translation_language("en")

# Append a version query (the file's mtime) to a www asset URL so the browser refetches it whenever the
# file changes — otherwise an updated logo keeps showing the stale, same-named cached image.
.asset_v <- function(f) paste0(f, "?v=", tryCatch(as.integer(file.mtime(file.path("www", f))), error = function(e) "1"))

jsext <- distabs()

# Read the configuration file
app_config_path <- system.file("shiny-app", "config", "default_settings.json", package = "lcqc")

config <- tryCatch(
  {
    jsonlite::read_json(app_config_path)
  },
  error = function(e) {
    message("An error occurred reading config: ", e$message)
    NULL
  }
)

# Set default export path to user's home directory for cross-platform compatibility
if (!is.null(config)) {
  config$rpr$expath <- as.vector(lcqc_home())
}

# Shiny's reactive log (reactlog) records every reactive event of a session in memory: a few MB more for each
# analysed file, never freed. It is only for developing the app, so it is on only when the environment variable
# LCQC_DEV is set to true.
if (tolower(Sys.getenv("LCQC_DEV")) %in% c("true", "1", "yes")) options(shiny.reactlog = TRUE)
# Shiny rejects uploads larger than 5 MB by default, which blocks nearly every
# GC-MS .qgd and long PDA .lcd file (tens to hundreds of MB). Allow up to 1 GB,
# unless the user or a launcher has already chosen a limit.
if (is.null(getOption("shiny.maxRequestSize"))) options(shiny.maxRequestSize = 1024 * 1024^2)
ui <- fluidPage(
  title = "LCQC", # browser tab / window title
  class = "lcqc-app-container", # Add a class for styling
  usei18n(i18n),
  # shiny.i18n's language input passes the jQuery 'change' event to Shiny as
  # the update priority, which Shiny rejects with a console error
  # ('Error in inputBinding.receiveMessage()') at start and at every language
  # switch. Report the change as an ordinary (immediate) update instead.
  # Runs before Shiny binds its inputs (shiny.i18n's script is in the head).
  tags$script(HTML("if (window.shinyi18n) { shinyi18n.subscribe = function(el, callback) { $(el).on('change.shinyi18n', function() { callback(false); }); }; }")),
  useShinyjs(),

  use_waiter(),
  waiter_show_on_load(
    html = tagList(
      div(style="text-align:center;color:white",
          tags$h2(i18n$t("LCQC is loading...")),
          waiter::spin_ellipsis()
      )
    ),
    color = "darkgrey"
  ),

  extendShinyjs(text = jsext$jscode, functions = c("disableTab", "enableTab")),
  inlineCSS(jsext$css),
  introjsUI(),
  # ============================================================
  # Manually inject the shinyhelper client-side dependency.
  #
  # Normally shinyhelper::helper() handles this for us — calling
  # helper() registers `shinyhelper` as a resource path and injects
  # shinyhelper.js/css into <head>. Since lcqc's per-field help
  # icons are built by utils/input_help.R (which emits raw spans
  # with shinyhelper data-modal-* attributes rather than wrapping
  # an existing tag with helper()), helper() is never called and
  # the dependency is never injected. The shinyhelper-icon clicks
  # then have no handler and silently fall through to the parent
  # <label>, which focuses the form field instead of opening the
  # modal.
  #
  # This block does manually exactly what helper() does once:
  # registers the resource path and adds the <head> assets. The
  # singleton() guard means re-running app.R doesn't duplicate
  # the tags.
  # ============================================================
  {
    shiny::addResourcePath(
      prefix = "shinyhelper",
      directoryPath = system.file("assets", package = "shinyhelper")
    )
    shiny::singleton(shiny::tags$head(
      shiny::tags$link(rel = "stylesheet", href = "shinyhelper/shinyhelper.css"),
      shiny::tags$script(src = "shinyhelper/shinyhelper.js")
    ))
  },
  tags$head(
    # (Shiny serves the www folder at the root of the page: no "www/" in these addresses)
    tags$link(rel = "stylesheet", type = "text/css", href = .asset_v("style.css")),
    # Universal question-mark cursor on any element with a non-empty
    # title attribute (range badges, help icons, anything else with a
    # tooltip). Interactive controls keep their pointer cursor.
    #
    # Inlined via tags$style() rather than an external <link> because:
    #   (a) it eliminates any path-resolution / caching issue between
    #       the app's working dir and Shiny's www/ static handler, and
    #   (b) it loads atomically with the HTML document so no
    #       fetch-failure can silently swallow the rule.
    # !important defends against same-specificity overrides shipped by
    # Bootstrap / bslib / shinydashboard themes.
    tags$style(HTML("
      [title]:not([title='']) { cursor: help !important; }
      a[title]:not([title='']),
      button[title]:not([title='']),
      input[title]:not([title='']),
      select[title]:not([title='']),
      textarea[title]:not([title='']),
      .btn[title]:not([title='']),
      .action-button[title]:not([title='']),
      .shiny-bound-input[title]:not([title='']),
      .selectize-input[title]:not([title='']),
      .selectize-control[title]:not([title='']) { cursor: pointer !important; }
      .disabled[title]:not([title='']),
      [disabled][title]:not([title='']),
      .shinyjs-disabled[title]:not([title='']) { cursor: help !important; }

      /* ============================================================
         Output-tabset disabled state. Applied via shinyjs::addCssClass
         on the tabsetPanel's id-bearing element when the gating
         sync$<module>$completed flag is FALSE. Greys out the tab
         links AND blocks clicks via pointer-events, but keeps them
         visible so the user still sees the tab structure of the
         output area.

         Kept here (in app.R's tags$style) with the other app styles;
         www/style.css only holds the reveal-on-load rules. (Its old
         <link href='www/style.css'> pointed to a wrong address, so for
         a long time nothing in that file reached the page.)

         The CSS class can land on either the <div class='tabbable'>
         wrapper or directly on the <ul class='nav nav-tabs'>,
         depending on which element Shiny attaches the tabsetPanel id
         to (varies by Shiny version). Selectors below cover BOTH
         placements: descendant (.X .Y) AND same-element (.X.Y).

         !important defends against same-specificity overrides shipped
         by Bootstrap / bslib / shinydashboard themes.
         ============================================================ */
      .lcqc-output-disabled .nav-tabs > li > a,
      .lcqc-output-disabled.nav-tabs > li > a,
      .lcqc-output-disabled .nav > li > a,
      .lcqc-output-disabled.nav > li > a {
        color: #aaa !important;
        cursor: not-allowed !important;
        pointer-events: none !important;
        background-color: transparent !important;
      }
      .lcqc-output-disabled .nav-tabs > li.active > a,
      .lcqc-output-disabled.nav-tabs > li.active > a,
      .lcqc-output-disabled .nav > li.active > a,
      .lcqc-output-disabled.nav > li.active > a {
        color: #888 !important;
        background-color: #f8f9fa !important;
        border-color: #dee2e6 #dee2e6 #f8f9fa !important;
      }

      /* ============================================================
         Per-field help icon. EXACT match to supeRcrit's
         .input-help-icon CSS rule — same display:inline-flex, same
         vertical centring, same hover behaviour. Lives here inline
         with the other app styles.
         ============================================================ */
      .input-help-icon {
        cursor: pointer;
        display: inline-flex;
        align-items: center;
        margin-left: 4px;
        vertical-align: middle;
        flex-shrink: 0;
      }
      .input-help-icon:hover svg circle {
        fill: #2c6d9c;
      }

      /* ============================================================
         Bootstrap 4/5 style badge classes for Bootstrap 3 compatibility.
         Shiny uses Bootstrap 3 which doesn't have badge-danger, etc.
         These provide colored badge variants for status indicators.
         ============================================================ */
      .badge {
        display: inline-block;
        padding: 0.35em 0.65em;
        font-size: 0.85em;
        font-weight: 600;
        line-height: 1;
        text-align: center;
        white-space: nowrap;
        vertical-align: baseline;
        border-radius: 0.375rem;
      }
      .badge-secondary {
        background-color: #6c757d !important;
        color: #fff !important;
      }
      .badge-success {
        background-color: #28a745 !important;
        color: #fff !important;
      }
      .badge-danger {
        background-color: #dc3545 !important;
        color: #fff !important;
      }
      .badge-warning {
        background-color: #ffc107 !important;
        color: #212529 !important;
      }
      .badge-info {
        background-color: #17a2b8 !important;
        color: #fff !important;
      }
      .badge-primary {
        background-color: #007bff !important;
        color: #fff !important;
      }
    ")),
    # LCQC Core JavaScript - externalized for maintainability
    # Handles: tooltip sync, placeholder sync, Shiny message handlers, input help sync,
    # reveal-on-load, and the question before a reload or close discards loaded data
    tags$script(src = .asset_v("js/lcqc-core.js")),
    # Replaces shinyhelper's stacking per-icon click rebinding (observe_helpers re-binds on
    # every render, with no .off(), across every tab module) with one delegated handler so
    # help "?" icons open instantly instead of degrading as handlers pile up.
    tags$script(src = .asset_v("js/help_perf.js")),
    # --- KaTeX math rendering for help modals (ported from supeRcrit) -----------------------
    # The help .md files contain LaTeX (e.g. $$ ... $$). shinyhelper's observe_helpers(withMathJax
    # = TRUE) rendered this by injecting shiny::withMathJax(), whose MathJax.Hub.Queue typeset walks
    # the ENTIRE dashboard DOM on every open — ~2s per help modal on this all-tabs-in-DOM app. We
    # switch observe_helpers to withMathJax = FALSE (see server) and instead typeset with KaTeX,
    # scoped to the modal element only (near-instant). KaTeX is loaded app-wide and cached.
    # Served from the app's own www/katex (KaTeX 0.16.9, MIT, same files as supeRcrit's) so equations
    # also render offline and behind proxies (desktop build).
    tags$link(rel = "stylesheet", href = "katex/katex.min.css"),
    tags$script(src = "katex/katex.min.js"),
    tags$script(src = "katex/contrib/auto-render.min.js"),
    # Typeset math ONLY inside a modal as it opens, scoped to e.target (the .modal element), so it is
    # near-instant instead of MathJax walking the whole dashboard. Delimiters mirror MathJax's defaults
    # ($$ / \[ display, \( inline). Single '$' is intentionally omitted — it was never enabled under the
    # old MathJax config either, and enabling it would mis-parse literal '$' in non-help modals as math.
    tags$script(HTML("
      $(document).on('shown.bs.modal', function(e){
        if (typeof renderMathInElement === 'function') {
          try {
            renderMathInElement(e.target, {
              delimiters: [
                {left: '$$', right: '$$', display: true},
                {left: '\\\\[', right: '\\\\]', display: true},
                {left: '\\\\(', right: '\\\\)', display: false}
              ],
              throwOnError: false
            });
          } catch(err) { console.log('KaTeX modal render error:', err); }
        }
      });
    ")),
  ),
  fluidRow(
    id = "navbuts",
    style = "margin: 0; display: flex; align-items: center; padding: 4px 0 0 0;",
    # LCQC title — clickable, opens the About modal. The custom logo
    # (lcqc_logo.png in www/) is a stylized hexagon-framed
    # chromatogram peak + LCQC wordmark. Wrapping it in tags$a with
    # the Shiny.setInputValue trick keeps the About modal click
    # behaviour identical to the prior text-only / inline-SVG
    # versions.
    div(
      style = "padding: 0; margin: 0;",
      tags$a(
        href = "#",
        onclick = "Shiny.setInputValue('show_about', Math.random())",
        style = "color: inherit; text-decoration: none; cursor: pointer; display: inline-block;",
        title = i18n$t("About LCQC"),
        tags$img(
          src = .asset_v("lcqc_logo.png"),
          alt = "LCQC",
          style = "height: 64px; display: block;"
        )
      )
    ),
    # Status bar (Current File / Loaded Settings) — moved INTO the
    # header row, immediately to the right of the LCQC logo,
    # separated by a thin vertical divider. The .status-bar CSS in
    # style.css gives it a grey background, a bottom border, padding
    # and margin-bottom — all of which look out of place when the
    # status bar is embedded inline in the header. We override them
    # inline so it blends with the header.
    div(
      style = paste0(
        "margin-left: 12px; padding-left: 12px; ",
        "border-left: 1px solid #dee2e6; ",
        "align-self: stretch; display: flex; flex-direction: column; ",
        "justify-content: center;"
      ),
      tags$style(htmltools::HTML(
        paste0(
          "#navbuts .status-bar { background-color: transparent !important; ",
          "border-bottom: none !important; padding: 0 !important; ",
          "margin-bottom: 0 !important; font-size: 1.05em !important; }",
          "#navbuts .status-bar .row { margin: 0 !important; }",
          "#navbuts .status-bar [class*='col-'] { padding: 0 !important; }",
          "#navbuts .status-item { padding: 1px 0 !important; }"
        )
      )),
      status_bar_ui("status_bar", i18n = i18n)
    ),
    # margin-left: auto on the right-side block pushes it to the
    # far right of the flex container, replacing the old
    # `float: right` mechanism (which doesn't play well with flex).
    div(
      style = "margin-left: auto; display: flex; gap: 10px; align-items: center; padding-right: 10px;",
        # ALTRAFLORA logo — sits to the LEFT of the Intro button.
        # Wrapped in a pill-shaped (oval-outlined) container so the
        # brand stands out subtly without dominating the header.
        # Hyperlinks to www.altraflora.com (opens in a new tab).
        # NB: must come BEFORE the dropdownButton below so the flex
        # layout puts it on the left side of Intro.
        tags$a(
          href = "https://www.altraflora.com",
          target = "_blank",
          style = paste0(
            "display: inline-flex; align-items: center; ",
            "padding: 4px 12px; border: 1.5px solid #2c8a4a; ",
            "border-radius: 9999px; background-color: rgba(255,255,255,0.85); ",
            "text-decoration: none; margin: 0;"
          ),
          tags$img(
            src = .asset_v("altraflora-15-min.png"),
            style = "max-height: 38px; max-width: 160px; display: block;",
            alt = "AltraFlora"
          )
        ),
        dropdownButton(
          label=i18n$t("Intro"),
          actionButton("intro_general",
                       i18n$t("General Tour"),
                       icon = icon("play-circle"),
                       class = "btn-block"
          ),
          actionButton("intro_current_tab",
                       i18n$t("Current Tab"),
                       icon = icon("info-circle"),
                       class = "btn-block"
          ),
          circle = FALSE,
          status = "primary",
          icon = icon("circle-info")
          #tooltip = tooltipOptions(title = i18n$t("Yardım"))
        ),
        actionButton(
          inputId = "export_button",
          label = i18n$t("Export"),
          icon = icon("download"),
          style = "margin: 0;"
        ),
        actionButton(
          inputId = "settings_button",
          label = i18n$t("Save/load"),
          icon = icon("cog"),
          style = "margin: 0;"
        ),
        # Save to database (Phase 2): hidden until a database (or its outbox) is available, enabled once peaks are
        # detected (db_save_button_server() in server_modules/db_server.R); the click opens the Save dialog (WP4).
        shinyjs::hidden(actionButton(
          inputId = "db_save_button",
          label = i18n$t("Save to database"),
          icon = icon("database"),
          style = "margin: 0;"
        )),
        # Language picker. pickerInput wraps its widget in a Bootstrap
        # form-group with a default `margin-bottom: 15px`, which makes
        # the picker visually sit lower than the buttons even with
        # flex align-items: center on the parent. We kill that bottom
        # margin (and any form-group margin) via inline overrides on
        # this wrapper so the picker and the buttons share the same
        # vertical centre line.
        div(id = "lang_select",
          style = "display: flex; align-items: center; margin: 0;",
          tags$style(htmltools::HTML(
            "#lang_select .form-group { margin-bottom: 0 !important; margin-top: 0 !important; }"
          )),
          pickerInput(
            inputId = "selected_language",
            label = NULL,
            choices = setNames(i18n$get_languages(), c("English", "Русский", "Türkçe")),
            selected = i18n$get_key_translation(),
            width = "100%",
            options = list(
              style = "btn-default",
              size = 5
            )
          )
        )
    )
  ),
  tags$br(),
  tabsetPanel(
    id = "main_tabs",
    tabPanel(i18n$t("1. File Data Import"), infile_read_ui("infile", config, i18n = i18n), value = "dimp", id = "dimp"),
    tabPanel(i18n$t("2. Baseline Correction"), baseline_correction_ui("baseline", config, i18n = i18n), value = "bline", id = "bline"),
    tabPanel(i18n$t("3. Smoothing"), smoothing_ui("smoothing", config, i18n = i18n), value = "smooth", id = "smooth"),
    tabPanel(i18n$t("4. Peak Detection"), peak_detect_ui("peak_detect", config, i18n = i18n), value = "pdet", id = "pdet"),
    tabPanel(i18n$t("5. Integration"), integration_ui("integration", config, i18n = i18n), value = "integ", id = "integ"),
    tabPanel(i18n$t("6. Deconvolution"), deconvolution_ui("deconvolution", config, i18n = i18n), value = "dconv", id = "dconv"),
    tabPanel(i18n$t("7. Peak Symmetry"), peak_symmetry_ui("symmetry", config, i18n = i18n), value = "psym", id = "psym"),
    tabPanel(i18n$t("8. Performance Metrics"), performance_metrics_ui("performance", config, i18n = i18n), value = "perf", id = "perf"),
    tabPanel(i18n$t("9. Reporting"), report_ui("rep", config, i18n = i18n), value = "rpr", id = "rpr"),
    # Database (Phase 2): never disabled (not in distab_vec, not in lcqc_tab_needs)
    tabPanel(i18n$t("Database"), db_ui("db", i18n = i18n), value = "db", id = "db", icon = icon("database"))
  )
)


server <- function(input, output, session) {

  observeEvent(input$selected_language, {
    shiny.i18n::update_lang(input$selected_language)
    # Belt-and-braces: tell the client to resync tooltip title= attrs
    # immediately after the language change. The MutationObserver in
    # app.R should catch the i18n span updates on its own, but if it
    # misses any (e.g. shiny.i18n updated multiple spans in a single
    # frame in a way that didn't fire the expected mutations), this
    # handler ensures the titles are correct anyway.
    session$sendCustomMessage("lcqc_resync_tooltips", list())
  })

  # About dialog — triggered by clicking the LCQC title in the header.
  # Modal pattern cloned from supeRcrit. The version number lives here
  # (in the title) rather than next to the LCQC logo. All visible
  # strings flow through i18n$t() so the modal is fully translated.
  observeEvent(input$show_about, {
    pkg_version <- tryCatch(
      as.character(utils::packageVersion("lcqc")),
      error = function(e) "1.1.1"
    )
    showModal(modalDialog(
      title = tags$div(
        style = "display: flex; align-items: center; gap: 10px;",
        tags$strong("LCQC"),
        tags$span(paste0("v", pkg_version),
                  style = "font-size: 13px; color: #888; font-weight: normal;")
      ),
      tags$div(
        style = "text-align: center; padding: 10px 0;",
        tags$p(style = "font-size: 14px; margin-bottom: 15px;",
          i18n$t("Liquid-chromatography quality-control software for analytical-method development and report generation.")),
        tags$hr(),
        tags$p(style = "margin-bottom: 5px;",
          tags$strong(i18n$t("Developer:")), " Deniz Can K\u00f6seo\u011flu"),
        tags$p(style = "margin-bottom: 5px;",
          tags$strong(i18n$t("Company:")), " AltraFlora Natural Extracts Inc."),
        tags$p(style = "margin-bottom: 5px; font-size: 12px; color: #888;",
          "AltraFlora Do\u011fal Bitki \u00dcr\u00fcnleri San. ve Tic. A.\u015e."),
        tags$p(style = "margin-bottom: 5px;",
          tags$strong(i18n$t("Website:")), " ",
          tags$a(href = "https://www.altraflora.com", target = "_blank", "www.altraflora.com")),
        tags$p(style = "margin-bottom: 5px;",
          tags$strong(i18n$t("Contact:")), " ",
          tags$a(href = "mailto:denizcan@altraflora.com", "denizcan@altraflora.com")),
        tags$hr(),
        # (the copyright notice of the LICENSE file: LCQC is MIT-licensed)
        tags$p(style = "font-size: 12px; color: #888; margin-top: 10px;",
          "\u00a9 2024 Deniz Can K\u00f6seo\u011flu. ", i18n$t("Open-source software, released under the MIT License."))
      ),
      footer = modalButton(i18n$t("Close")),
      easyClose = TRUE,
      size = "s"
    ))
  })

  # withMathJax = FALSE: math in help modals is typeset by KaTeX (scoped to the modal, see the
  # shown.bs.modal handler in the head), NOT by shinyhelper's MathJax full-document re-typeset,
  # which made every help modal take ~2s on this all-tabs-in-DOM dashboard.
  observe_helpers(help_dir = "help_mds", withMathJax = FALSE)
  sync <- reactiveValues(
    infile = reactiveValues(
      chromatogram = NULL,
      metadata = NULL,
      peak_table = NULL,
      completed = FALSE
    ),
    baseline = reactiveValues(
      chromatogram = NULL,
      method = NULL,
      settings = list(),
      completed = FALSE
    ),
    smoothing = reactiveValues(
      smoothing_data = NULL,
      completed = FALSE
    ),
    peak_detection = reactiveValues(
      peak_data = NULL,
      completed = FALSE
    ),
    integration = reactiveValues(
      completed = FALSE
    ),
    deconvolution = reactiveValues(
      completed = FALSE
    ),
    symmetry = reactiveValues(
      completed = FALSE
    ),
    metrics = reactiveValues(
      completed = FALSE
    ),
    reporting = reactiveValues(
      completed = FALSE
    ),
    status_bar = reactiveValues(
      file_name = i18n$t("-")
    ),
    settings = reactiveValues(
      name = i18n$t("-")
    )
  )

  output$status_bar <- renderUI({
    status_bar_ui
  })

  # Disable tabs on page load
  distab_vec <- c("bline", "smooth", "pdet", "integ", "dconv", "psym", "perf", "rpr")
  for(i in distab_vec) js$disableTab(i)

  # Disable export button initially
  shinyjs::disable("export_button")

  # Tell the page whether a chromatogram is loaded (window.lcqcHasData). A web browser then asks before a reload
  # or closing the tab discards it with all results; the desktop window reads the same flag and asks before it
  # closes. (www/js/lcqc-core.js)
  observe({
    session$sendCustomMessage("lcqc_has_data", list(has = isTRUE(sync$infile$completed)))
  })

  # A tab is enabled while the step it needs is done for the chromatogram
  # tab 1 passes on now. Tab 1 marks the later steps as not done (and clears
  # their results) whenever that chromatogram changes, so a new file, data
  # source, chromatogram, RT window or column choice locks the later tabs
  # again until their steps are run on it. With no input chromatogram (no
  # file, or a file that could not be read) all later tabs are locked.
  # (lcqc_open_tabs() and lcqc_tab_needs: utils/helper.R)
  observe({
    req(input$main_tabs)
    steps <- unique(c("infile", lcqc_tab_needs))
    open <- lcqc_open_tabs(setNames(lapply(steps, function(s) sync[[s]]$completed), steps))
    for (tab in names(open)) {
      if (isTRUE(open[[tab]])) js$enableTab(tab) else js$disableTab(tab)
    }

    # Enable export button if peak detection is completed (Tab 4)
    if (isTRUE(sync$peak_detection$completed)) {
      shinyjs::enable("export_button")
    } else {
      shinyjs::disable("export_button")
    }
  })

  # Call module server functions
  infile_read_server("infile", sync, config, i18n = i18n)
  baseline_correction_server("baseline", sync, config, i18n = i18n)
  smoothing_server("smoothing", sync, config, i18n = i18n)
  peak_detect_server("peak_detect", sync, input, config, i18n = i18n)
  integration_server("integration", sync, config, i18n = i18n)
  deconvolution_server("deconvolution", sync, config, i18n = i18n)
  peak_symmetry_server("symmetry", sync, config, i18n = i18n)
  performance_metrics_server("performance", sync, config, i18n = i18n)
  report_server("rep", sync, config, i18n = i18n)
  export_server("export", sync, export_button_input = reactive(input$export_button),i18n = i18n) # Pass reactive input
  status_bar_server("status_bar", input, output, session, sync, i18n = i18n)

  # Complete analyses (*.lcqc): opened by the settings dialog, or on a page
  # reloaded to open one (utils/session_state.R)
  session$userData$lcqc_open_analysis <- lcqc_analysis_server(input, session, sync, i18n)

  # Call settings_server if it's intended to be active
  settings_server("settings", sync, config, input, session, i18n = i18n) # Pass the main input and session objects

  # ---- Database (Phase 2; design/phase2_database_spec.md) -------------------------------------------------------
  # Session state (session$userData$lcqc_db, lcqc_db_state, lcqc_db_rev, lcqc_db_nav, lcqc_db_actions:
  # utils/db_app.R), the Database tab with its pages (server_modules/db_server.R), the status-bar dot, the
  # visibility of the Save to database button, then the connection to the configured database (none: nothing is
  # loaded and the app is as without a database).
  db_app_init(session, i18n = i18n, sync = sync)
  db_server("db", sync, config, input, session, i18n = i18n)
  db_status_dot_server(input, output, session, i18n)
  db_save_button_server(input, session, sync)
  # ---- WP4 (link, column chip, Save dialog, Open/overlay actions): module calls go in this block only ----
  # The link of the analysis to a column and the column chip (utils/db_link.R), the Save to database dialog
  # (server_modules/db_save_server.R) and the import of older analyses (server_modules/db_legacy_import_server.R).
  # The Analyses and Trace pages are pages of the Database tab (found by db_server()).
  db_link_server(input, output, session, sync, i18n)
  db_save_server("db_save", sync, config, input, session, i18n = i18n)
  db_legacy_import_server(input, output, session, i18n)

  # ---- end of the WP4 block ----
  db_app_start(session)

  # Hide waiter
  waiter_hide()

  observeEvent(input$settings_button, {
    showModal(settings_modal_ui("settings", i18n = i18n))
  })

  # General Introduction
  observeEvent(input$intro_general, {
    introjs(session, options = intro_steps_general(i18n))
  })

  # Current tab specific intro
  observeEvent(input$intro_current_tab, {
    current_tab <- input$main_tabs


    if (current_tab == "dimp") {
      introjs(session, options = intro_steps_current_tab1(i18n))
    } else if (current_tab == "bline") {
      introjs(session, options = intro_steps_current_tab2(i18n))
    } else if (current_tab == "smooth") {
      introjs(session, options = intro_steps_current_tab3(i18n))
    } else if (current_tab == "pdet") {
      introjs(session, options = intro_steps_current_tab4(i18n))
    } else if (current_tab == "integ") {
      introjs(session, options = intro_steps_current_tab5(i18n))
    } else if (current_tab == "dconv") {
      introjs(session, options = intro_steps_current_tab6(i18n))
    } else if (current_tab == "psym") {
      introjs(session, options = intro_steps_current_tab7(i18n))
    } else if (current_tab == "perf") {
      introjs(session, options = intro_steps_current_tab8(i18n))
    } else if (current_tab == "rpr") {
      introjs(session, options = intro_steps_current_tab9(i18n))
    }
  })
}

shinyApp(ui = ui, server = server)
