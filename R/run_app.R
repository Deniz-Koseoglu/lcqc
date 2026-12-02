#' Launch the LCQC Shiny Application
#'
#' This function launches the LCQC Shiny application packaged within the 'lcqc' package.
#' The app covers the whole workflow (data import, peak detection, integration, curve fitting,
#' column performance metrics, exports and PDF reports). It needs the suggested packages listed in the
#' DESCRIPTION file (e.g. \pkg{shiny}, \pkg{shiny.i18n}, \pkg{shinyjs}, \pkg{shinyWidgets}, \pkg{plotly});
#' install \pkg{lcqc} with \code{dependencies = TRUE} to get them. A Windows desktop version that needs no
#' R installation is available from \url{https://github.com/Deniz-Koseoglu/lcqc/releases}.
#'
#' @return Called for its side effect: the app runs (and blocks the R session) until it is closed;
#'   the value passed to \code{\link[shiny]{stopApp}}, if any, is then returned invisibly.
#' @export
#'
#' @examples
#' \dontrun{
#' # To run the application after installing the package:
#' lcqc::run_app()
#' }
run_app <- function() {
  # ... diğer kurulmuş ayarlarınız ...

  shiny::runApp(
    # Uygulama dosyanızın yolu
    app_dir <- system.file("shiny-app", package = "lcqc"),

  )
}
