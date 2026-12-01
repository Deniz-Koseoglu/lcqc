# utils/help_buttons.R
#
# Consolidated helper for registering help button outputs.
# Reduces repetitive renderUI({ input_help(...) }) calls across server modules.

#' Register Help Button Outputs
#'
#' Creates renderUI outputs for help buttons based on a configuration list.
#' All help buttons use the same size ("l") and width (28) by default.
#'
#' @param output Shiny output object
#' @param i18n_r Reactive i18n translator function
#' @param help_configs Named list where names are output IDs and values are
#'   i18n keys for the markdown files (e.g., "tab8_help_tplate_en")
#' @param size Modal size (default "l")
#' @param width Modal width (default 28)
#'
#' @examples
#' register_help_buttons(output, i18n_r, list(
#'   tab8_tplate_HELP = "tab8_help_tplate_en",
#'   tab8_res_HELP = "tab8_help_res_en"
#' ))
register_help_buttons <- function(output, i18n_r, help_configs, size = "l", width = 28) {
  lapply(names(help_configs), function(output_id) {
    i18n_key <- help_configs[[output_id]]
    output[[output_id]] <- renderUI({
      input_help(
        title = i18n_r()$t("Help"),
        markdown_file = i18n_r()$t(i18n_key),
        size = size,
        width = width
      )
    })
  })
  invisible(NULL)
}
