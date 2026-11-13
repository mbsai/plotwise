#' Launch Plotwise
#' @param port,launch.browser passed to shiny::runApp
run_app <- function(port = getOption("shiny.port"), launch.browser = interactive()) {
  shiny::runApp(shiny::shinyApp(app_ui(), app_server), port = port, launch.browser = launch.browser)
}
