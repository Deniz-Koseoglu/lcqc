# utils/tag_utils.R
#
# Shared utility functions for working with shiny.tag objects.
# Used by input_help.R, peak_indices_badge.R, range_badges.R, and
# other utilities that need to convert i18n-wrapped tags to plain text.

#' Flatten a shiny.tag to plain text
#'
#' Recursively extracts text content from shiny.tag objects, including
#' nested tags (such as those created by shiny.i18n's i18n$t() function).
#' Useful for getting the visible text content of an i18n tag to use as
#' an initial value for title= attributes or placeholders before the
#' JS observer takes over live translation.
#'
#' @param node A shiny.tag, list, or character vector.
#' @return A single character string with all text content concatenated.
#'
#' @examples
#' \dontrun{
#' # With a plain string
#' flatten_tag_text("Hello")
#' # => "Hello"
#'
#' # With an i18n tag
#' flatten_tag_text(i18n$t("Hello World"))
#' # => "Hello World"
#'
#' # With nested tags
#' flatten_tag_text(tags$span(tags$b("Bold"), " text"))
#' # => "Bold text"
#' }
flatten_tag_text <- function(node) {
  if (inherits(node, "shiny.tag")) {
    paste(unlist(lapply(node$children, flatten_tag_text)), collapse = "")
  } else if (is.list(node)) {
    paste(unlist(lapply(node, flatten_tag_text)), collapse = "")
  } else {
    as.character(node)
  }
}

#' Safely extract text from a tag with error handling
#'
#' Wrapper around flatten_tag_text that includes error handling and
#' trimming. Returns an empty string on error.
#'
#' @param tag A shiny.tag, list, or character vector.
#' @param collapse Separator to use when collapsing multiple strings.
#' @return A single trimmed character string, or "" on error.
safe_tag_text <- function(tag, collapse = " ") {
  tryCatch({
    txt <- if (inherits(tag, "shiny.tag")) {
      flatten_tag_text(tag)
    } else {
      as.character(tag)
    }
    txt <- trimws(paste(txt, collapse = collapse))
    if (length(txt) != 1 || !nzchar(txt)) "" else txt
  }, error = function(e) "")
}

#' Null coalescing operator
#'
#' Returns the first argument if it is not NULL, otherwise returns the
#' second argument. Equivalent to the `%||%` operator in rlang.
#'
#' @param a First value to check.
#' @param b Value to return if `a` is NULL.
#' @return `a` if not NULL, otherwise `b`.
`%||%` <- function(a, b) if (is.null(a)) b else a

#' Second copy of an action button
#'
#' A plain button shown in a second place (e.g. the Advanced tab of a
#' sidebar) that clicks the real action button 'target_id' (its full,
#' namespaced id). Only one element then carries the input's id: two
#' buttons with one id are invalid HTML, and a click on the second one
#' could be lost. A click does nothing while the real button is disabled.
#'
#' @param target_id Full id of the real action button.
#' @param label,icon,class As for actionButton().
#' @return A button tag.
lcqc_click_copy <- function(target_id, label, icon = NULL, class = NULL) {
  shiny::tags$button(
    type = "button",
    class = paste(c("btn btn-default", class), collapse = " "),
    onclick = sprintf("var b = document.getElementById('%s'); if (b && !b.disabled) b.click();", target_id),
    icon, label)
}
