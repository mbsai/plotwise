for (f in list.files(file.path("..", "..", "R"), full.names = TRUE)) source(f)
options(plotwise.root = normalizePath(file.path("..", "..")))

test_that("the app server starts (every server function and module exists)", {
  expect_no_error(suppressWarnings(shiny::testServer(app_server, { session$flushReact() })))
})
