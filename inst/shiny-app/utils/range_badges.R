# utils/range_badges.R
#
# Live range-check helper for numericInputs.
#
# Two-part design:
#
#   1) range_badge_input(): UI-side tag builder. Renders a label with an
#      inline badge slot (an empty uiOutput placeholder) followed by a
#      STABLE numericInput. The numericInput is NOT inside a renderUI —
#      it must remain mounted so that the user does not lose focus / cursor
#      position / IME state on every keystroke. Only the badge slot
#      re-renders.
#
#   2) register_range_check(): server-side registrar. Hooks two effects:
#        a) A renderUI for the badge slot that re-renders on every change
#           of the input, showing green when in range and red when out.
#        b) A debounced observer (~500 ms) that fires a single
#           showNotification when the user crosses the boundary, with
#           per-input dedup so identical messages don't queue up.
#      Returns a reactive `is_valid()` that calling modules can use to
#      gate the Apply button:
#          eventReactive(input$apply, {
#            req(is_pts_valid(), is_passes_valid())   # silently abort
#            ...do calculation...
#          })
#
# COLOURS — matched to lcqc's existing Bootstrap palette in style.css:
#   in-range badge:  Bootstrap success green  (#28a745)
#   out-of-range:    Bootstrap danger red     (#dc3545)
#
# Bounds may be passed as numeric scalars OR as zero-argument reactive
# expressions (e.g. for "max = N/2" where N depends on loaded data).
# Reactives are unwrapped inside the renderUI / observer so they invalidate
# correctly when their dependencies change.

#' Build a labelled numericInput with an inline range-badge slot.
#'
#' @param ns Namespace function from moduleServer (session$ns).
#' @param input_id Input ID (NOT yet namespaced — this function applies ns()).
#' @param label_text Label string (already translated by caller).
#' @param value Initial numeric value.
#' @param min_val,max_val Static bounds for the numericInput's min/max
#'   attributes (these set the HTML constraint but the live validation is
#'   server-side). Pass NA if either bound is dynamic — the numericInput
#'   will be unconstrained client-side and the badge/observer will enforce
#'   the real range.
#' @param step Step value for the numericInput, or NA.
#' @param tooltip Optional tooltip text rendered as a `title=` attribute
#'   on the label element. Hovering the label text will show the native
#'   browser tooltip. Useful for disambiguating shortened labels (e.g.
#'   "1st Deriv. Sens." -> full description on hover). Pass NULL for
#'   no tooltip (default). The universal CSS rule in app.R turns the
#'   cursor into a question-mark over any element with a title.
#'
#'   IMPORTANT: if you pass the result of `i18n$t("...")` here, that
#'   value is a `shiny.tag` carrying a `<span class="i18n">` for
#'   live-language switching. The browser would render the literal
#'   HTML markup in `title=`, which looks awful. To avoid that we do
#'   NOT put the tag in title= directly. Instead we embed the tag as
#'   a hidden child of the label and a global JS observer
#'   (initialised in app.R) copies its current textContent into the
#'   label's title attribute on every render and on every language
#'   switch. The result is a clean translated tooltip that
#'   participates in live language switching.
#'
#' @param show_badge When TRUE (default), the helper includes a badge
#'   slot to the right of the label, populated by the server-side
#'   register_range_check(). Pass FALSE to omit the badge entirely
#'   (used for inputs like RT Lower/Upper where the tooltip is wanted
#'   but no range validation is set up). When FALSE the label
#'   collapses to its text width so the title hover area matches the
#'   visible text instead of spanning the full column.
#' @param disabled When TRUE, the numericInput is rendered in a
#'   shinyjs::disabled() wrapper so it cannot be edited until the
#'   condition that disabled it is resolved. Pass a reactive condition
#'   here for renderUI-built inputs where the disabled state needs to
#'   be baked into the render rather than set by a separate
#'   shinyjs::disable() call (because shinyjs::disable() targeting an
#'   input that doesn't yet exist in the DOM has no effect).
#'
#' @param help Optional. Either:
#'   - a shiny.tag from `input_help(i18n, "<help text>", ...)`. Renders
#'     as a small blue `?` icon between the label text and (if present)
#'     the badge slot. On click, opens a Bootstrap modal with the help
#'     content.
#'   - NULL (default): no help icon.
#'
#' @return A tags$div containing label + badge slot + numericInput.
range_badge_input <- function(ns, input_id, label_text, value,
                              min_val = NA, max_val = NA, step = NA,
                              tooltip = NULL, show_badge = TRUE,
                              disabled = FALSE, placeholder = NULL,
                              help = NULL) {
  num_args <- list(inputId = ns(input_id), label = NULL, value = value)
  if (!is.na(min_val)) num_args$min <- min_val
  if (!is.na(max_val)) num_args$max <- max_val
  if (!is.na(step))    num_args$step <- step

  # Resolve a lazy tooltip first (parity with label_text). If it's a
  # bare string, leave it alone. If it's a shiny.tag (the result of
  # i18n$t()), it will be embedded as a hidden child of the label and
  # the global JS observer will copy its textContent to title= later.
  if (is.function(tooltip)) tooltip <- tooltip()

  # Same lazy-resolution for the placeholder.
  if (is.function(placeholder)) placeholder <- placeholder()

  # show_badge defaults to TRUE: a badge slot is rendered next to the
  # label, ready for the server-side register_range_check() call to
  # populate. Pass show_badge = FALSE explicitly when you want the
  # tooltip-only path (no range validation, no badge slot, label
  # collapses to text width).
  has_range <- isTRUE(show_badge)

  # Build the label children. Note `label_text` itself may be a
  # shiny.tag from i18n$t() — that's fine, it renders as visible label
  # content the same way it always has.

  # When a tooltip is supplied, wrap `label_text` in its own span that

  # carries the tooltip attributes. This ensures the tooltip hover area
  # matches only the visible text, not the entire flex container (which
  # would otherwise extend full-width when a badge is present).
  text_node <- if (!is.null(tooltip)) {
    tooltip_source <- tags$span(
      class = "lcqc-tooltip-source",
      style = "display: none;",
      tooltip
    )
    initial_text <- flatten_tag_text(tooltip)
    text_attrs <- list(
      `data-has-tooltip` = "true",
      style = "display: inline-block; cursor: help;"
    )
    if (nzchar(initial_text)) text_attrs$title <- initial_text
    do.call(tags$span, c(text_attrs, list(label_text, tooltip_source)))
  } else {
    label_text
  }

  # The optional `help` argument is a tags$span built by input_help();
  # if supplied it's slotted immediately after the label text (and
  # before the badge slot when one is present).
  label_children <- if (has_range) {
    out <- list(text_node)
    if (!is.null(help)) out <- c(out, list(help))
    out <- c(out, list(
      tags$span(
        uiOutput(ns(paste0(input_id, "_badge")), inline = TRUE),
        style = "margin-left: auto;"
      )
    ))
    out
  } else {
    out <- list(text_node)
    if (!is.null(help)) out <- c(out, list(help))
    out
  }

  # When we DO have a badge slot, the label is laid out as a flex row
  # so the badge can be pushed to the right with justify-content. Width
  # 100% is needed for the space-between to do anything useful.
  #
  # When we DON'T have a badge slot, force the label to collapse to its
  # content width so the tooltip hover region matches the visible text.
  # Without this fix, the label kept width:100% via the previous default
  # and the tooltip fired anywhere across the column-width rather than
  # only on the label text. Use display:inline-block so the label still
  # sits naturally on its own line above the input.
  label_attrs <- if (has_range) {
    list(
      class = "control-label",
      style = "display: flex; align-items: center; justify-content: space-between; width: 100%;"
    )
  } else {
    list(
      class = "control-label",
      style = "display: inline-block;"
    )
  }

  num_input <- do.call(numericInput, num_args)
  if (isTRUE(disabled)) {
    num_input <- shinyjs::disabled(num_input)
  }

  # If a placeholder was supplied, stamp it onto the <input> element.
  # The placeholder may be either:
  #   - a bare string: set the placeholder attribute directly. No
  #     live-translation needed.
  #   - a shiny.tag (typical: i18n$t("...")): we set an initial
  #     plain-text version of the placeholder for first paint, AND
  #     stash the shiny.tag inside a hidden <span class="lcqc-
  #     placeholder-source"> sibling. The global JS observer in
  #     app.R (see lcqc-placeholder-source handling) then copies the
  #     span's textContent into the <input>'s placeholder= attribute
  #     on every shiny.i18n mutation — keeping it live-translated.
  placeholder_source <- NULL
  if (!is.null(placeholder)) {
    # Flatten a possible shiny.tag for the initial paint string.
    # Use shared safe_tag_text from tag_utils.R.
    initial_ph <- safe_tag_text(placeholder)

    # Stamp the placeholder + marker class onto the <input> child.
    num_input$children <- lapply(num_input$children, function(node) {
      if (inherits(node, "shiny.tag") && identical(node$name, "input")) {
        node <- htmltools::tagAppendAttributes(
          node,
          placeholder = initial_ph,
          `data-has-placeholder-i18n` = if (inherits(placeholder, "shiny.tag")) "true" else "false"
        )
      }
      node
    })

    # For shiny.tag placeholders, prepare a hidden source span we'll
    # add as a sibling to the <input> (inside the form-group div) so
    # the JS observer can find it via the input's
    # data-has-placeholder-i18n="true" attribute.
    if (inherits(placeholder, "shiny.tag")) {
      placeholder_source <- tags$span(
        class = "lcqc-placeholder-source",
        style = "display: none;",
        placeholder
      )
    }
  }

  # Append the placeholder source span (if any) to the form-group
  # so the JS observer can locate it via the sibling <input>.
  if (!is.null(placeholder_source)) {
    num_input$children <- c(num_input$children, list(placeholder_source))
  }

  tags$div(
    do.call(tags$label, c(label_children, label_attrs)),
    num_input
  )
}

#' Register live range-checking on a numericInput.
#'
#' Wires up the badge renderUI and a debounced notification observer.
#' Returns a reactive that is TRUE when the current input value is valid
#' (within [min_val, max_val] and not NA), FALSE otherwise.
#'
#' @param input,output,session Module's reactive objects.
#' @param input_id Input ID (NOT namespaced).
#' @param min_val,max_val Either a single numeric value OR a zero-arg
#'   function/reactive that returns the bound (used when the bound depends
#'   on other reactive state, e.g. chromatogram length).
#' @param i18n_r Reactive i18n accessor (so notifications track language).
#' @param label_text Pre-translated label used in the notification message.
#'   Can be a plain string OR a zero-arg function/reactive — passing a
#'   reactive (e.g. `function() i18n_r()$t("Points")`) is preferred
#'   because the label text is then resolved lazily inside the reactive
#'   context of the notification observer, and language switches will
#'   propagate. NOTE: do NOT pass `i18n_r()$t(...)` directly as an
#'   argument here — that would evaluate at module-setup time (no
#'   reactive context) and crash.
#' @param allow_na When TRUE, a NA value in the input is considered
#'   valid (semantically "this filter is inactive"). Default FALSE: a
#'   NA value is invalid like any out-of-range value. Used by rejection
#'   filter inputs where users selectively enable filters by entering
#'   a value (NA = the filter is off).
#' @param notification_debounce_ms Milliseconds to wait after the last
#'   keystroke before firing a notification. Default 500.
#' @param badge_format Format for the badge text. Options:
#'   - "range" (default): shows "lo–hi" format
#'   - "upper_only": shows "<hi unit" format (used for RT Upper bounds)
#' @param badge_unit Optional unit string to append to the badge (e.g., "min").
#'   Only used when badge_format = "upper_only".
#' @param hint_range Optional zero-arg function returning c(lo, hi): a range
#'   shown in the badge as a guide only (grey), e.g. the range of the
#'   detected peaks for the peak filters. With a hint the value is checked
#'   only against the bounds that are given (an NA bound means no limit on
#'   that side), so the hint itself never blocks.
#'
#' A required box (allow_na = FALSE) left blank is invalid; once the user
#' stops typing, a notification says that a value is needed (not for a box
#' that is not shown, e.g. one hidden behind an 'automatic' tick).
#'
#' @return A reactive expression returning TRUE if value is valid, else
#'   FALSE. Use as: `req(is_valid())` or `if (!is_valid()) return()`.
register_range_check <- function(input, output, session,
                                 input_id, min_val, max_val,
                                 i18n_r, label_text,
                                 allow_na = FALSE,
                                 notification_debounce_ms = 500,
                                 badge_format = "range",
                                 badge_unit = NULL,
                                 hint_range = NULL) {
  ns <- session$ns

  # Helper: coerce a bound to a numeric, supporting scalar OR reactive.
  # When the absolute value of the bound is >= 1 we apply directional
  # rounding (floor min, ceil max) for clean integer badges. When the
  # bound is sub-integer (e.g. 0.001 for Skim/Dyson, or 0.1 for liftoff
  # step inputs) we KEEP the precision — rounding 0.001 down to 0
  # would silently widen the valid range to include 0, mismatching the
  # underlying function's actual requirement that the value be > 0.
  resolve_bound <- function(b, kind = c("floor", "ceil")) {
    kind <- match.arg(kind)
    val <- if (is.function(b)) b() else b
    if (is.null(val) || any(is.na(val))) return(val)
    if (!is.numeric(val)) return(val)
    # Sub-integer bounds: leave precision intact.
    if (abs(val) < 1) return(val)
    if (kind == "floor") floor(val) else ceiling(val)
  }

  # Helper: resolve label_text lazily (function/reactive OR plain string).
  resolve_label <- function() {
    if (is.function(label_text)) label_text() else label_text
  }

  # Reactive: is the current input value valid?
  is_valid <- reactive({
    v <- input[[input_id]]
    # When allow_na = TRUE, a NA input is treated as "filter inactive"
    # which is a valid state. Used by rejection-filter inputs.
    if (is.null(v) || is.na(v)) return(isTRUE(allow_na))
    lo <- resolve_bound(min_val, "floor")
    hi <- resolve_bound(max_val, "ceil")
    # With a hint, each given bound is a hard limit on its own
    if (!is.null(hint_range)) {
      return((is.null(lo) || is.na(lo) || v >= lo) && (is.null(hi) || is.na(hi) || v <= hi))
    }
    if (is.null(lo) || is.na(lo) || is.null(hi) || is.na(hi)) return(TRUE)
    v >= lo && v <= hi
  })

  # Badge renderUI — depends on input value and (possibly reactive) bounds.
  output[[paste0(input_id, "_badge")]] <- renderUI({
    lo <- resolve_bound(min_val, "floor")
    hi <- resolve_bound(max_val, "ceil")
    hint <- !is.null(hint_range)
    if (hint) {
      # the badge shows the guide range, not the limits
      hr <- hint_range()
      lo <- resolve_bound(if (length(hr) == 2) hr[1] else NA_real_, "floor")
      hi <- resolve_bound(if (length(hr) == 2) hr[2] else NA_real_, "ceil")
    }
    valid <- is_valid()

    # Helper: smart formatting for badge values.
    # Values < 1: show 3 decimal places; values >= 1: round to integer.
    format_badge_value <- function(v) {
      if (is.null(v) || is.na(v)) return("?")
      if (abs(v) < 1) {
        # Round to 3 d.p. but drop trailing zeroes (and a now-dangling
        # decimal point) so e.g. 0.000 -> "0", 0.100 -> "0.1",
        # 0.010 -> "0.01" while 0.001 stays "0.001".
        out <- formatC(round(v, 3), format = "f", digits = 3)
        out <- sub("0+$", "", out)   # strip trailing zeroes
        out <- sub("\\.$", "", out)  # strip a dangling decimal point
        out
      } else {
        format(round(v), trim = TRUE)
      }
    }

    # Badge label format depends on badge_format parameter
    lo_lab <- format_badge_value(lo)
    hi_lab <- format_badge_value(hi)

    if (badge_format == "upper_only") {
      # Format: "<hi unit" (e.g., "<36 min")
      unit_str <- if (!is.null(badge_unit)) paste0(" ", badge_unit) else ""
      badge_text <- paste0("<", hi_lab, unit_str)
      tooltip <- paste0(i18n_r()$t("Maximum:"), " ", hi_lab, unit_str)
    } else if (hint) {
      badge_text <- paste0(lo_lab, "\u2013", hi_lab)
      tooltip <- paste0(i18n_r()$t("Range of the detected peaks (a guide only):"), " ", lo_lab, "\u2013", hi_lab)
    } else {
      # Default "range" format: "lo–hi" using an en-dash
      badge_text <- paste0(lo_lab, "\u2013", hi_lab)
      tooltip <- paste0(i18n_r()$t("Valid range:"), " ", lo_lab, "\u2013", hi_lab)
    }

    # (a guide range is grey: it is not a limit)
    badge_color <- if (!isTRUE(valid)) "#dc3545" else if (hint) "#6c757d" else "#28a745"

    tags$span(
      badge_text,
      style = paste0(
        "font-size: 10px; padding: 1px 6px; border-radius: 3px; ",
        "background-color: ", badge_color, "; color: white; ",
        "font-weight: normal; white-space: nowrap;"
      ),
      title = tooltip
    )
  })

  # Debounced out-of-range notification.
  # Strategy: use debounce() on a reactive derived from the input, so we
  # only fire ONCE after the user stops typing for ~500ms. Per-input dedup
  # is achieved via the .lastMsg session-userData entry — we suppress a
  # duplicate identical message that immediately follows the previous one.
  raw_value <- reactive(input[[input_id]])
  debounced_value <- debounce(raw_value, notification_debounce_ms)

  observeEvent(debounced_value(), ignoreInit = TRUE, ignoreNULL = FALSE, {
    v <- debounced_value()
    lo <- resolve_bound(min_val, "floor")
    hi <- resolve_bound(max_val, "ceil")
    known <- function(b) !is.null(b) && !is.na(b)
    range_txt <- if (known(lo) && known(hi)) paste0(format(lo, trim = TRUE), "\u2013", format(hi, trim = TRUE))
                 else if (known(lo)) paste0("\u2265 ", format(lo, trim = TRUE))
                 else if (known(hi)) paste0("\u2264 ", format(hi, trim = TRUE)) else NULL
    if (is.null(v)) return()
    if (is.na(v)) {
      # A required box left blank: say that a value is needed, but only
      # when the box is shown (not e.g. hidden behind an 'automatic' tick)
      if (isTRUE(allow_na)) return()
      if (isTRUE(isolate(session$clientData[[paste0("output_", ns(input_id), "_badge_hidden")]]))) return()
      msg <- paste0(resolve_label(), ": ", i18n_r()$t("Enter a value."),
                    if (!is.null(range_txt)) paste0(" ", i18n_r()$t("Valid range:"), " ", range_txt, "."))
    } else {
      if (isTRUE(isolate(is_valid())) || is.null(range_txt)) return()
      msg <- NULL
    }

    # Build the notification message. Keep it concise — just the field
    # name and the valid range.
    if (is.null(msg)) msg <- paste0(
      resolve_label(), ": ",
      i18n_r()$t("Value out of range."), " ",
      i18n_r()$t("Valid range:"), " ", range_txt, "."
    )

    # Per-input dedup: don't fire if the previous notification message
    # for this input was the same. Stored in session$userData with a
    # per-input key.
    key <- paste0("range_check_last_msg_", input_id)
    last <- session$userData[[key]]
    if (is.null(last) || !identical(last, msg)) {
      showNotification(msg, type = "warning", duration = 4)
      session$userData[[key]] <- msg
    }
  })

  # Clear the dedup memo whenever the value becomes valid again, so a
  # subsequent out-of-range entry still surfaces a notification.
  observeEvent(is_valid(), {
    if (isTRUE(is_valid())) {
      key <- paste0("range_check_last_msg_", input_id)
      session$userData[[key]] <- NULL
    }
  })

  is_valid
}
