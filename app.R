# Development launcher: Rscript app.R   (or open in RStudio and click "Run App")
options(plotwise.root = normalizePath("."))
for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f, local = FALSE)
shiny::shinyApp(app_ui(), app_server)
