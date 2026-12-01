# utils/empty_state.R
# ============================================================================
# Reusable empty-state placeholder for output areas before any data has been
# generated. Pattern adapted from supeRcrit's com_analysis_ui.R: a centered
# div with a large faded icon, an h4 title ("Output data will appear here"),
# and a one-line p() instruction telling the user what to do next.
#
# All three text slots are passed through i18n_r()$t() / i18n$t() by the
# caller; this helper just lays them out.
#
# Usage:
#
#   conditionalPanel(
#     condition = "!output.foo_ready",
#     ns = ns,
#     empty_state_div(
#       icon_name   = "chart-area",
#       title       = i18n$t("Output data will appear here"),
#       instruction = i18n$t("Apply baseline correction to see the corrected
#                             chromatogram here.")
#     )
#   )
#
#   conditionalPanel(
#     condition = "output.foo_ready",
#     ns = ns,
#     plotlyOutput(ns("foo_plot"))
#   )
#
# The companion server side just sets an output flag:
#
#   output$foo_ready <- reactive({
#     isTRUE(sync$some_module$completed)
#   })
#   outputOptions(output, "foo_ready", suspendWhenHidden = FALSE)
# ============================================================================

#' Centered empty-state placeholder div for output panels.
#'
#' @param icon_name   Font Awesome icon name (e.g. "chart-area", "table").
#' @param title       The h4 title text. Pass an i18n shiny.tag.
#' @param instruction The p() instruction text. Pass an i18n shiny.tag.
#'
#' @return A shiny tag (div).
empty_state_div <- function(icon_name, title, instruction) {
  div(
    style = "text-align: center; padding: 50px; color: #888;",
    icon(icon_name, style = "font-size: 48px; margin-bottom: 15px;"),
    h4(title),
    p(instruction)
  )
}
