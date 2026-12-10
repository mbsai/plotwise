for (f in list.files(file.path("..", "..", "R"), full.names = TRUE)) source(f)

# Modules and Learn audit (10 Dec 2026): restyling of module graphs, legend default, Learn examples.

test_that("restyle_plot applies the panel's titles, colours, limits and theme", {
  d <- data.frame(x = rep(1:5, 2), y = c(1:5, 3:7), g = rep(c("A", "B"), each = 5))
  p <- ggplot2::ggplot(d, ggplot2::aes(x, y, colour = g)) + ggplot2::geom_point() + ggplot2::geom_line() +
    ggplot2::labs(title = "Original", x = "x", y = "y")
  expect_equal(plot_discrete_levels(p), c("A", "B"))

  q <- restyle_plot(p, list(title = "New title", x_title = "Day", y_title = "Weight (g)", palette = "Classic",
                            colors = c("#112233", "#445566"), y_min = 0, y_max = 20, legend_pos = "bottom"))
  b <- ggplot2::ggplot_build(q)
  expect_equal(q$labels$title, "New title")
  expect_equal(q$labels$x, "Day"); expect_equal(q$labels$y, "Weight (g)")
  expect_setequal(unique(b$data[[1]]$colour), c("#112233", "#445566"))
  expect_equal(b$layout$panel_params[[1]]$y.range, c(0, 20))
  expect_equal(q$theme$legend.position, "bottom")
  expect_equal(nrow(b$data[[1]]), 10L)                      # zooming keeps every observation

  # empty titles keep the graph's own; sizes change only when the control was moved
  r <- restyle_plot(p, list(title = "", point_size = 2.5, line_width = 0.7))
  expect_equal(r$labels$title, "Original")
  expect_null(r$layers[[1]]$aes_params$size)
  r2 <- restyle_plot(p, list(point_size = 5, line_width = 1.5, point_shape = 17L))
  expect_equal(r2$layers[[1]]$aes_params$size, 5)
  expect_equal(r2$layers[[1]]$aes_params$shape, 17)
  expect_equal(r2$layers[[2]]$aes_params$linewidth, 1.5)

  # anything that is not a ggplot, or no settings, passes through
  expect_identical(restyle_plot(NULL, list(title = "x")), NULL)
  expect_identical(restyle_plot(p, list()), p)
})

test_that("module graphs start with the legend shown (the first choice used to hide it)", {
  html <- paste(as.character(module_style_ui("drl_")), collapse = "")
  sel <- regmatches(html, regexpr('<select[^>]*id="drl_legend_pos".*?</select>', html))
  expect_match(sel, '<option value="right" selected>', fixed = TRUE)
  html_g <- paste(as.character(htmltools::tagList(style_panels("g_"))), collapse = "")
  expect_false(grepl('id="g_legend_pos"[^>]*>\\s*<option value="right" selected', html_g))   # the Graph page sets it from the table type
})

test_that("Drosophila text uses the app's p-value format", {
  r <- run_droso_lifespan(drosophila_example("lifespan"))
  expect_false(grepl("[0-9]e-[0-9]|chi\\^2|p = <", r$methods))
  p <- plot_droso_lifespan(r, spec = list())
  expect_false(grepl("[0-9]e-[0-9]|chi\\^2|p = <", p$labels$subtitle %||% ""))
})

test_that("the Learn graph guide can draw each card's example", {
  for (k in c("column:dot", "survival:km", "xy:scatter", "contingency:mosaic", "multivariable:heatmap")) {
    if (!k %in% names(GRAPH_CONCEPTS)) next
    p <- learn_graph_example(k)
    expect_true(inherits(p, "ggplot"), info = k)
  }
  expect_null(learn_graph_example("no-such-graph"))
})

test_that("every Advanced and Model organisms example graph can be restyled", {
  spec <- list(title = "T", palette = "Classic", legend_pos = "right", point_size = 4, line_width = 1.4)
  for (m in c("lmm_time", "competing_risks", "an_bodyweight", "an_rotarod", "zf_fet")) {
    if (!m %in% names(ADV_METHODS) || is.null(ADV_METHODS[[m]]$example)) next
    x <- ADV_METHODS[[m]]$example()
    r <- suppressWarnings(run_adv(m, x$data, x$roles, x$opts %||% list()))
    for (pl in r$plots) {
      q <- restyle_plot(pl, spec)
      expect_true(inherits(q, "ggplot"), info = m)
      expect_silent(suppressWarnings(ggplot2::ggplot_build(q)))
    }
  }
})
