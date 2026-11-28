# Plotwise launcher -------------------------------------------------------------------
# Run by the desktop shell:
#   Rscript launch.R --app=<folder containing app.R, R/, inst/> --lib=<private library dir>
# Starts the Shiny app on a free local port (127.0.0.1 only, never exposed to the
# network) and prints one line the shell waits for:
#   PLOTWISE_READY http://127.0.0.1:<port>
# The shell then opens that address in its window and stops this process on exit.

args <- commandArgs(trailingOnly = TRUE)
arg <- function(name, default = NULL) {
  hit <- grep(paste0("^--", name, "="), args, value = TRUE)
  if (length(hit)) sub(paste0("^--", name, "="), "", hit[1]) else default
}
app_dir <- normalizePath(arg("app", "."), mustWork = TRUE)
lib <- arg("lib")
if (!is.null(lib) && dir.exists(lib)) .libPaths(c(lib, .libPaths()))

suppressPackageStartupMessages(library(shiny))
port <- as.integer(arg("port", httpuv::randomPort(min = 20000, max = 40000)))

options(plotwise.root = app_dir, shiny.port = port, shiny.host = "127.0.0.1",
        shiny.launch.browser = FALSE, plotwise.desktop = TRUE)
for (f in list.files(file.path(app_dir, "R"), pattern = "\\.R$", full.names = TRUE)) source(f, local = FALSE)

app <- shinyApp(cached_page_ui(app_ui()), app_server,
                onStart = function() { cat(sprintf("PLOTWISE_READY http://127.0.0.1:%d\n", port)); flush.console() })
runApp(app, port = port, host = "127.0.0.1", launch.browser = FALSE, quiet = TRUE)
