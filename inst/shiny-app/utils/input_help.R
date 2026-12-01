# utils/input_help.R
# ===========================================================================
# Per-field help-icon helper. Renders a small blue `?` circle (SVG, crisp at
# any zoom) next to a form-control label. Clicking it opens a Bootstrap modal
# whose body is populated, at click time, from the icon's hidden i18n
# payload spans. shiny.i18n's JS keeps the payload text live-translated;
# the click handler reads the *current* text and pops the modal.
#
# DOM shape emitted by input_help(i18n, "Help content text", "Help title"):
#
#   <span class="lcqc-input-help" title="" role="button" tabindex="0"
#         style="cursor: help; margin-left: 4px;">
#     <svg ...>?</svg>
#     <span class="lcqc-input-help-payload" style="display:none;">
#       <span class="lcqc-input-help-title">
#         <span class="i18n" data-i18n="Help title">Help title</span>
#       </span>
#       <span class="lcqc-input-help-content">
#         <span class="i18n" data-i18n="...">...</span>
#       </span>
#     </span>
#   </span>
#
# The hidden <span class="i18n"> markup is what i18n$t() emits when
# shiny.i18n is used with use_js() — see range_badges.R for the same
# pattern.
#
# The wrapper's title="" attribute is intentionally empty: it suppresses
# the universal [title] tooltip rule in app.R so we don't get a native
# browser tooltip on top of the modal trigger.
#
# The matching click handler is registered in app.R's JS block —
# it intercepts clicks on `.lcqc-input-help`, reads the (translated)
# text from the payload spans, and shows a Bootstrap modal.
# ===========================================================================

# utils/input_help.R
# ===========================================================================
# Per-field help-icon helper. Renders a 16x16 SVG `?` circle — visually
# IDENTICAL to supeRcrit's input_help icon (same SVG, same CSS class, same
# hover behaviour).
#
# In supeRcrit, live translation happens because the entire input_help call
# site lives inside a server-side renderUI that re-fires on i18n_r()
# changes — each re-fire rebuilds the icon span with the freshly
# translated text baked into the `data-modal-content` attribute.
#
# In lcqc we keep that supeRcrit path for the common case (server-side
# renderUI), AND add a hidden-payload fallback for UI-side calls (where
# the function is invoked once at app build time and never re-runs).
# When a `shiny.tag` from `i18n$t()` is passed, we ALSO embed the tag
# as a hidden payload span; a small JS observer (in app.R) copies the
# live-translated text from the payload back into the `data-modal-*`
# attributes on every shiny.i18n mutation. So the icon works correctly
# regardless of whether the caller is in a renderUI or not.
# ===========================================================================

#' Inline help icon (filled blue circle with white ?).
#'
#' Visually identical to supeRcrit's icon. Two modes:
#'
#' 1. Default ("inline"): pass `content` (a string or i18n tag). The
#'    text is shown in a Bootstrap modal on click. Live-translated by
#'    shiny.i18n in two ways: (a) when called inside a renderUI, the
#'    enclosing UI re-fires and the icon is rebuilt; (b) when called
#'    UI-side, hidden payload spans keep the content in sync via a
#'    small JS observer.
#'
#' 2. Markdown-file mode: pass `markdown_file = "key"` to delegate
#'    rendering to shinyhelper's observe_helpers(). Used for the big
#'    per-tab help icons that load .md files.
#'
#' @param content     Inline mode help text. Character or i18n tag.
#'                    Ignored in markdown_file mode.
#' @param title       Modal title. Character or i18n tag.
#' @param type        "inline" (default) or "markdown". Auto-set to
#'                    "markdown" when `markdown_file` is supplied.
#' @param size        Modal size, one of "s", "m", "l". Default "s".
#' @param buttonLabel "OK" button text. Default "OK" (string or i18n tag).
#' @param markdown_file
#'                    If non-NULL, switches to markdown-file mode.
#'                    Pass the basename of a file in your help_mds/
#'                    directory (with or without ".md" suffix).
#' @param i18n        Optional. The Translator object. Only needed if
#'                    you pass a bare character string as content and
#'                    want it wrapped in i18n$t() for translation
#'                    extraction. If you pass an i18n$t() tag directly,
#'                    this argument is unused.
#'
#' @return A shiny tag (inline `<span>` wrapping an SVG).
input_help <- function(content = NULL, title = "", type = "inline",
                       size = "s", buttonLabel = "OK",
                       markdown_file = NULL, i18n = NULL,
                       width = 16) {
  # Use shared flatten_tag_text from tag_utils.R
  to_text <- flatten_tag_text

  # Auto-detect markdown mode
  if (!is.null(markdown_file)) type <- "markdown"

  # Resolve title + buttonLabel to plain strings for data-modal-*
  title_str  <- to_text(title)
  button_str <- to_text(buttonLabel)

  if (type == "markdown") {
    # Markdown mode: data-modal-content is a filename.
    md_str <- to_text(markdown_file)
    md_str <- sub("\\.md$", "", md_str)
    content_str <- paste0(md_str, ".md")
    payload_tag <- NULL   # markdown filenames are language-resolved
                          # at server side via i18n_r()$t() in the
                          # caller; no JS observer needed.
  } else {
    # Inline mode: data-modal-content is the help text itself.
    content_str <- to_text(content)
    content_str <- paste(content_str, collapse = "<br>")
    # Hidden payload span carrying the LIVE i18n tag — only attached
    # when `content` was passed as a shiny.tag (i.e. the result of
    # i18n$t() / i18n_r()$t()). For bare strings nothing to keep
    # in sync, so we skip the payload.
    payload_tag <- if (inherits(content, "shiny.tag")) {
      tags$span(
        class = "lcqc-input-help-payload",
        style = "display:none;",
        tags$span(class = "lcqc-input-help-content-i18n", content),
        if (inherits(title, "shiny.tag"))
          tags$span(class = "lcqc-input-help-title-i18n", title)
        else NULL,
        if (inherits(buttonLabel, "shiny.tag"))
          tags$span(class = "lcqc-input-help-button-i18n", buttonLabel)
        else NULL
      )
    } else NULL
  }

  # SVG modelled on supeRcrit's, but with optional resizing for the
  # big per-tab help icons. The 16x16 viewBox is kept (so the circle
  # geometry and font sizing scale uniformly via the width/height
  # attributes); the ? glyph stays crisp because it's vector. Default
  # width=16 produces exactly supeRcrit's icon; width=24-28 gives a
  # larger version suitable for h3-level titles.
  svg_html <- HTML(sprintf(
    '<svg width="%d" height="%d" viewBox="0 0 16 16" style="vertical-align: middle;"><circle cx="8" cy="8" r="8" fill="#3c8dbc"/><text x="8" y="12" text-anchor="middle" fill="white" font-size="11" font-weight="700" font-family="Georgia, serif">?</text></svg>',
    width, width
  ))

  tags$span(
    class = "shinyhelper-icon input-help-icon",
    `data-modal-size` = size,
    `data-modal-type` = type,
    `data-modal-title` = title_str,
    `data-modal-content` = content_str,
    `data-modal-label` = button_str,
    `data-modal-easyclose` = "TRUE",
    `data-modal-fade` = "FALSE",
    svg_html,
    payload_tag
  )
}

#' Wrap a label in a tooltip span — alternative to input_help() for
#' fields where the icon is problematic.
#'
#' Used for checkboxes and file inputs: the help icon, if rendered
#' inside the form control's <label>, accidentally toggles the
#' checkbox or opens the file browser dialog when clicked. The
#' click bubbles to the parent label which is the click target for
#' the associated form control.
#'
#' For those fields we show the help text as a native browser
#' tooltip on hover. This helper builds the right markup: a span
#' carrying `data-has-tooltip="true"` plus a hidden child
#' `<span class="lcqc-tooltip-source">` that holds the live i18n
#' tag. The global JS observer in app.R (the existing tooltip-sync
#' machinery used by range_badge_input) copies the hidden span's
#' textContent into the parent's `title=` attribute and keeps it
#' updated on every language switch.
#'
#' @param label_tag  The label content — typically a shiny.tag
#'                   from i18n$t("...") or i18n_r()$t("...").
#' @param tip_tag    The tooltip content — typically a shiny.tag
#'                   from i18n$t("...") or i18n_r()$t("...").
#'
#' @return A shiny.tag (`<span>`) ready to be passed as `label =`
#'         to a checkboxInput, fileInput, or similar.
label_with_tooltip <- function(label_tag, tip_tag) {
  # Try to seed an initial `title=` so a fast hover before the JS
  # observer mounts still produces a tooltip. Use shared safe_tag_text
  # from tag_utils.R.
  initial_text <- safe_tag_text(tip_tag)

  span_attrs <- list(
    `data-has-tooltip` = "true",
    style = "display: inline-block; cursor: help;"
  )
  if (nzchar(initial_text)) span_attrs$title <- initial_text

  do.call(tags$span, c(span_attrs, list(
    label_tag,
    tags$span(
      class = "lcqc-tooltip-source",
      style = "display: none;",
      tip_tag
    )
  )))
}

#' Label with tooltip AND help icon for selectInput, textInput, sliderInput etc.
#'
#' Creates a label that has:
#' 1. A native browser tooltip on the label text (hover)
#' 2. A help icon that opens a modal (click)
#'
#' Use this for selectInput, textInput, sliderInput and similar inputs
#' where you want both hover tooltip and clickable help.
#'
#' @param label_tag   The label text — typically i18n$t("Label").
#' @param tip_tag     The tooltip text — typically i18n$t("Short description").
#' @param help_content The help modal content — typically i18n$t("Detailed help").
#' @param help_title  The help modal title — typically same as label_tag.
#'
#' @return A tagList suitable for label = ... in selectInput etc.
label_tooltip_help <- function(label_tag, tip_tag, help_content, help_title = label_tag) {
  initial_text <- safe_tag_text(tip_tag)

  span_attrs <- list(
    `data-has-tooltip` = "true",
    style = "display: inline-block; cursor: help;"
  )
  if (nzchar(initial_text)) span_attrs$title <- initial_text

  label_span <- do.call(tags$span, c(span_attrs, list(
    label_tag,
    tags$span(
      class = "lcqc-tooltip-source",
      style = "display: none;",
      tip_tag
    )
  )))

  tagList(label_span, input_help(help_content, title = help_title))
}
