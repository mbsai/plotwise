for (f in list.files(file.path("..", "..", "R"), full.names = TRUE)) source(f)
options(plotwise.root = normalizePath(file.path("..", "..")))
# Learn: graphs explained (R/learn_graphs.R)

test_that("every graph in the plot gallery has a concept card with real references", {
  keys <- unlist(lapply(plot_gallery_start_meta(), function(g) vapply(g, `[[`, "", "key")))
  expect_setequal(names(GRAPH_CONCEPTS), keys)
  for (k in names(GRAPH_CONCEPTS)) {
    cc <- GRAPH_CONCEPTS[[k]]
    for (f in c("shows", "read", "use", "watch")) expect_true(nzchar(cc[[f]]), info = paste(k, f))
    expect_true(all(cc$idea %in% names(GRAPH_IDEAS)), info = k)
  }
  expect_true(all(graph_concept_refs() %in% names(REFS)), info = paste(setdiff(graph_concept_refs(), names(REFS)), collapse = ", "))
  for (i in GRAPH_IDEAS) expect_true(all(i$graphs %in% keys))
})

test_that("graph_concept finds a card by graph id and table type", {
  expect_equal(graph_concept("grouped_bar", "contingency")$key, "contingency:grouped_bar")
  expect_equal(graph_concept("grouped_bar", "grouped")$key, "grouped:grouped_bar")
  expect_equal(graph_concept("km", "survival")$key, "survival:km")
  expect_equal(graph_concept("volcano")$key, "multivariable:volcano")
  expect_null(graph_concept("no_such_graph"))
})

test_that("every graph idea demo draws for every control value", {
  for (id in names(GRAPH_IDEAS)) for (c in GRAPH_IDEAS[[id]]$controls) {
    vals <- if (c$kind == "select") unname(c$choices) else c(c$min, c$value, c$max)
    for (v in vals) { p <- list(); p[[c$id]] <- v
      r <- graph_idea_demo(id, p)
      expect_true(inherits(r$plot, "ggplot") || inherits(r$plot, "patchwork"), info = paste(id, c$id, v))
      expect_true(length(r$text) >= 1, info = id)
      f <- tempfile(fileext = ".png"); ggplot2::ggsave(f, r$plot, width = 6, height = 3.5, dpi = 50); expect_true(file.exists(f)) }
  }
})

test_that("demos keep the user's random-number state", {
  set.seed(42); a <- runif(1); set.seed(42); graph_idea_demo("bins"); b <- runif(1)
  expect_equal(a, b)
})

test_that("Learn page has the graphs tab and the Graph page has 'About this graph'", {
  h <- as.character(app_ui())
  expect_match(h, "Graphs explained", fixed = TRUE)
  expect_match(h, "lg_card", fixed = TRUE)
  expect_match(h, "g_about", fixed = TRUE)
  for (id in names(GRAPH_IDEAS)) expect_match(h, sprintf("gi_plot_%s", id), fixed = TRUE)
  card <- as.character(graph_concept_card("survival:km"))
  expect_match(card, "How to read it", fixed = TRUE); expect_match(card, "Kaplan", fixed = TRUE)
})
