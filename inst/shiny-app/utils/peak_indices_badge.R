# utils/peak_indices_badge.R
#
# Shared helpers for comma-separated peak-index textInputs across the
# package (Reporting tab uses an in-module variant; Peak Symmetry tab
# and Performance Metrics tab use these helpers).
#
# The pattern: a textInput accepting a comma-separated list of peak
# indices, possibly with ranges (e.g. "1,3,5:7") or the special token
# "all". Next to the label there is a small coloured badge that shows
# the valid range and a live countdown:
#
#   "1–N (X left)"
#
# where N = total detected peaks and X = peaks the user has not yet
# claimed in the field. Badge color:
#   - Grey  : peak detection hasn't run yet, or the field is empty
#             and there's nothing to validate
#   - Green : parse succeeds, value is within bounds
#   - Red   : parse fails OR a referenced index is out of [1, N]
#
# Tooltips on the field's label explain syntax ("1:3 or comma-
# separated"), and tooltips on the badge itself (browser-native
# title= attribute) explain what the count means.
#
# Live translation: tooltip strings on the label use the same
# data-has-tooltip + hidden lcqc-tooltip-source pattern as
# range_badge_input, so the global JS observer in app.R updates the
# title attribute on every language switch. The badge's tooltip is
# rebuilt by the server-side renderer every time it fires, picking up
# the current language via i18n_r()$t() automatically.


# -------------------------------------------------------------------
# UI: peak_indices_input()
#
# Render a textInput for a comma-separated peak-indices list, with:
#   - a uiOutput badge slot in the label (server fills it),
#   - an optional tooltip on the label,
#   - the usual textInput value/placeholder controls.
#
# The matching server-side call is register_peak_indices_badge().
# The two MUST use the same input_id so the badge output is wired
# correctly: output[[paste0(input_id, "_badge")]] is what's rendered.
#
# @param ns          The module's namespace function.
# @param input_id    Input ID (without namespacing; we apply ns()).
# @param label_text  Label text. May be a plain string OR a
#                    shiny.tag from i18n$t() for live translation.
# @param value       Initial value (default empty string).
# @param placeholder Placeholder text for the input (typically the
#                    syntax example, e.g. "1:3 or comma-separated").
# @param tooltip     Optional tooltip content shown on label hover.
#                    May be a plain string or a shiny.tag from
#                    i18n$t() for live translation.
#
# @return A tagList containing the label (with badge slot + tooltip)
#         and the textInput.
peak_indices_input <- function(ns, input_id, label_text, value = "",
                               placeholder = NULL, tooltip = NULL,
                               help = NULL) {
  # Resolve a lazy tooltip first (parity with range_badge_input).
  if (is.function(tooltip)) tooltip <- tooltip()

  has_tooltip <- !is.null(tooltip)

  # When a tooltip is supplied, wrap label_text in its own span that
  # carries the tooltip attributes. This ensures the tooltip hover area
  # matches only the visible text, not the entire flex container.
  text_node <- if (has_tooltip) {
    tooltip_source <- tags$span(
      class = "lcqc-tooltip-source",
      style = "display: none;",
      tooltip
    )
    initial_text <- safe_tag_text(tooltip)
    text_attrs <- list(
      `data-has-tooltip` = "true",
      style = "display: inline-block; cursor: help;"
    )
    if (nzchar(initial_text)) text_attrs$title <- initial_text
    do.call(tags$span, c(text_attrs, list(label_text, tooltip_source)))
  } else {
    label_text
  }

  # Label children: text on the left, optional blue help icon next to
  # it, badge slot pushed to the right via margin-left:auto inside a
  # flex container.
  label_children <- list(text_node)
  if (!is.null(help)) label_children <- c(label_children, list(help))
  label_children <- c(label_children, list(
    tags$span(
      uiOutput(ns(paste0(input_id, "_badge")), inline = TRUE),
      style = "margin-left: auto;"
    )
  ))

  label_attrs <- list(
    class = "control-label",
    style = "display: flex; align-items: center; justify-content: space-between; width: 100%;"
  )

  label_tag <- do.call(tags$label, c(label_attrs, label_children))

  ti_args <- list(inputId = ns(input_id), label = NULL, value = value)
  if (!is.null(placeholder)) ti_args$placeholder <- placeholder

  tagList(label_tag, do.call(textInput, ti_args))
}


# -------------------------------------------------------------------
# Server: register_peak_indices_badge()
#
# Wires the badge output for a peak-indices textInput that was
# rendered by peak_indices_input(). Returns a list of two reactives:
#
#   $is_valid  : TRUE when the current value parses successfully and
#                all referenced indices are in [1, n_peaks]; FALSE when
#                parsing fails or any index is out of range; NA when
#                peak detection hasn't run yet or the field is empty.
#   $used_count: Integer count of peaks claimed by the parsed value
#                ("all" -> n_peaks; empty -> 0; invalid -> NA_integer_).
#
# The caller can wire $is_valid into Apply-button logic if validation
# should block a downstream action. If the field is purely informative
# (e.g. cosmetic peak-selection that always proceeds), the returns can
# be ignored.
#
# @param input,output,session  Module-local reactive objects.
# @param input_id              Input ID (without namespacing).
# @param n_peaks               Zero-arg reactive function returning the
#                              total number of detected peaks (or
#                              NA_real_ before peak detection has run).
# @param i18n_r                Module-local i18n_r reactive.
# @param tooltip_text          Optional function() returning a string
#                              shown as the browser-native tooltip on
#                              the BADGE itself (separate from the
#                              label tooltip). Used for the
#                              "X peaks still available" hint.
# @param n_available           Optional zero-arg reactive returning the
#                              count of non-excluded peaks. When provided
#                              and differs from n_peaks (i.e., some peaks
#                              are excluded), the badge shows "X peaks left"
#                              instead of the "1-N (X left)" range format.
#
# @return list(is_valid = reactive, used_count = reactive)
register_peak_indices_badge <- function(input, output, session,
                                        input_id, n_peaks, i18n_r,
                                        tooltip_text = NULL,
                                        n_available = NULL) {
  # Use %||% from tag_utils.R (already sourced in app.R)

  # Reactive: parsed result (or NULL on parse failure).
  parsed <- reactive({
    txt <- input[[input_id]]
    if (is.null(txt) || !nzchar(trimws(txt %||% ""))) return(integer(0))
    np <- n_peaks()
    if (is.na(np) || np < 1) return(integer(0))
    tryCatch(parse_peak_indices(txt, np), error = function(e) NULL)
  })

  # Reactive: did parsing succeed?
  is_valid <- reactive({
    txt <- input[[input_id]]
    if (is.null(txt) || !nzchar(trimws(txt %||% ""))) return(NA)
    np <- n_peaks()
    if (is.na(np) || np < 1) return(NA)
    out <- parsed()
    if (is.null(out)) return(FALSE)
    TRUE
  })

  # Reactive: count of peaks claimed.
  used_count <- reactive({
    out <- parsed()
    if (is.null(out)) return(NA_integer_)
    np <- n_peaks()
    if (identical(out, "all")) {
      if (is.na(np)) return(NA_integer_)
      return(as.integer(np))
    }
    length(out)
  })

  # Badge renderer.
  output[[paste0(input_id, "_badge")]] <- renderUI({
    np <- n_peaks()
    # Get available peaks count (non-excluded)
    navail <- if (!is.null(n_available)) n_available() else np
    has_excluded <- !is.null(n_available) && !is.na(navail) && !is.na(np) && navail < np

    v  <- is_valid()
    left <- NA_integer_  # Initialize for color logic
    if (is.na(np) || np < 1) {
      label <- "\u2014"
    } else {
      used <- used_count()
      if (is.na(used)) used <- 0L
      # When peaks are excluded, count from available peaks, not total
      base_count <- if (has_excluded) as.integer(navail) else as.integer(np)
      left <- max(0L, base_count - as.integer(used))

      if (has_excluded) {
        # Simplified format when peaks are excluded: "X peaks left"
        label <- sprintf("%d %s", left, i18n_r()$t("peaks left"))
      } else {
        # Original format when no exclusions: "1-N (X left)"
        label <- sprintf("1\u2013%d (%d %s)", as.integer(np), left,
                         i18n_r()$t("left"))
      }
    }
    # Color: green when valid and peaks left, red when invalid or 0 peaks left, grey when not ready
    bg <- if (is.na(v) || is.na(left)) {
      "#999"  # Grey - not ready
    } else if (isFALSE(v) || left == 0L) {
      "#d9534f"  # Red - invalid or no peaks left
    } else {
      "#5cb85c"  # Green - valid with peaks left
    }
    # Browser-native tooltip on the badge. Defaults to a generic
    # explanation; caller can supply a custom one via tooltip_text.
    tooltip_str <- tryCatch({
      if (!is.null(tooltip_text)) {
        if (is.function(tooltip_text)) tooltip_text() else as.character(tooltip_text)
      } else if (is.na(np) || np < 1) {
        i18n_r()$t("Detect peaks first to enable peak selection.")
      } else if (has_excluded) {
        sprintf("%s %d %s",
                i18n_r()$t("Some peaks are excluded."),
                as.integer(navail),
                i18n_r()$t("peaks available for selection."))
      } else {
        paste0(
          sprintf("%s 1\u2013%d. ", i18n_r()$t("Valid range:"), as.integer(np)),
          i18n_r()$t("Number in parentheses shows how many peaks are still available.")
        )
      }
    }, error = function(e) "")
    tags$span(
      label,
      title = tooltip_str,
      style = paste0(
        "display: inline-block; padding: 2px 8px; border-radius: 10px; ",
        "background: ", bg, "; color: white; font-weight: bold; ",
        "font-size: 11px; font-family: monospace; cursor: help;"
      )
    )
  })

  list(is_valid = is_valid, used_count = used_count)
}
