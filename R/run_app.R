# The page is the same for every visitor, so render its HTML once and serve the cached copy.
# Rendering the full page takes about 2 s; without the cache every request to "/" (a reload,
# a second window, or a launcher checking that the server is up) blocks the R process for that
# long. Falls back to Shiny's normal rendering if its internal renderer is not available.
cached_page_ui <- function(ui) {
  render <- tryCatch(utils::getFromNamespace("renderPage", "shiny"), error = function(e) NULL)
  if (is.null(render)) return(ui)
  html <- NULL
  function(req) {
    if (is.null(html)) html <<- render(ui, 0, FALSE)
    shiny::httpResponse(200, content_type = "text/html; charset=UTF-8", content = html)
  }
}

#' Start the Plotwise application
#'
#' Opens Plotwise, the guided statistics and graphing application, in the web browser. The
#' application runs locally on this computer (`127.0.0.1`); no data leave the computer.
#'
#' @param port The TCP port the application listens on; by default a free port chosen by Shiny.
#' @param launch.browser Open the application in the web browser (`TRUE` in interactive
#'   sessions).
#' @return Called for its side effect of running the Shiny application; returns when the
#'   application stops.
#' @examples
#' if (interactive()) {
#'   run_app()
#' }
#' @export
run_app <- function(port = getOption("shiny.port"), launch.browser = interactive()) {
  shiny::runApp(shiny::shinyApp(cached_page_ui(app_ui()), app_server), port = port, launch.browser = launch.browser)
}
