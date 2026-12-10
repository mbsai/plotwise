for (f in list.files(file.path("..", "..", "R"), full.names = TRUE)) source(f)
options(plotwise.root = normalizePath(file.path("..", "..")))

test_that("Graph settings rail matches the accordion sections and Essentials ids exist", {
  html <- as.character(graph_controls())
  titles <- unique(regmatches(html, gregexpr('data-value="[^"]+"', html))[[1]])
  titles <- gsub("&amp;", "&", gsub('^data-value="|"$', "", titles), fixed = FALSE)
  for (s in setdiff(unname(GRAPH_SECTIONS), "")) expect_true(s %in% titles, info = s)
  js <- paste(readLines(file.path(app_www(), "app.js")), collapse = "\n")   # installed package or source tree
  ess <- regmatches(js, regexpr("PW_ESSENTIALS = \\[[^]]+\\]", js))
  ids <- gsub('"', "", regmatches(ess, gregexpr('"[a-z_]+"', ess))[[1]])
  page <- as.character(ui_graph())
  for (i in ids) expect_true(grepl(sprintf('id="%s"', i), page, fixed = TRUE), info = i)
  expect_match(page, 'id="pw-gs-q"', fixed = TRUE)
  expect_match(page, 'id="pw-type-drawer"', fixed = TRUE)
  expect_match(page, 'id="g_view_mode"', fixed = TRUE)                              # hidden; Export switches it
  expect_match(as.character(graph_controls()), 'id="dl_plot"', fixed = TRUE)        # export is a settings section
  expect_false(grepl('pw-gallery', as.character(graph_controls()), fixed = TRUE))   # the gallery lives above the graph
})

test_that("Modules menu lists every module page and Analyze has a pinned Run bar", {
  ui <- as.character(app_ui())
  for (v in c("power", "psm", "qpcr", "batch", "biochem", "drosophila", "advanced")) expect_match(ui, sprintf('data-value="%s"', v), fixed = TRUE)
  expect_match(ui, "dropdown-toggle[^>]*>\\s*(<i[^>]*>\\s*</i>)?\\s*Modules")
  an <- as.character(ui_analyze())
  expect_match(an, "pw-run-bar", fixed = TRUE); expect_match(an, 'id="run"', fixed = TRUE)
  dr <- as.character(ui_drosophila())
  for (v in DROSO_TABS) expect_match(dr, sprintf('class="pw-mod-nav-item[^"]*" data-value="%s"', v))
})

test_that("callouts survive the spec merge and are drawn (build_plot, R script, project load)", {
  t <- sample_table("column"); s <- default_spec("column")
  s$annotations <- list(list(id = "a1", text = "p = 0.012", x = 2.4, y = 120, colour = "#0F172A", bold = TRUE, arrow = TRUE, xto = 3, yto = 105, linetype = "dashed"))
  p <- build_plot(t, s)
  geoms <- vapply(p$layers, function(l) class(l$geom)[1], "")
  expect_true("GeomText" %in% geoms); expect_true("GeomSegment" %in% geoms)
  expect_length(merge_spec(default_spec("column"), s)$annotations, 1)
  scr <- plot_script(t, s)
  expect_match(paste(scr, collapse = "\n"), "p = 0.012", fixed = TRUE)
})
