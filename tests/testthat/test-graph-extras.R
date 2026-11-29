for (f in list.files(file.path("..", "..", "R"), full.names = TRUE)) source(f)

test_that("palette_colors tolerates a missing colour scheme (input not ready)", {
  expect_length(palette_colors(NULL, 3), 3)
  expect_length(palette_colors(character(), 2), 2)
  expect_identical(palette_colors(NULL, 3), palette_colors(names(PALETTES)[1], 3))
})

test_that("alluvial layout conserves counts and keeps one colour per path", {
  d <- data.frame(a = factor(c("x", "x", "y", "y", "y")), b = factor(c("p", "q", "p", "p", "q")), c = factor(c("u", "u", "u", "v", "v")))
  lay <- alluvial_layout(d, rep(1, 5), key = d$a)
  expect_equal(sum(lay$bars$n[lay$bars$stage == 1]), 5); expect_equal(sum(lay$bars$n[lay$bars$stage == 3]), 5)
  fl <- lay$flows
  for (s in 1:2) expect_equal(sum(fl$n[fl$stage == s]), 5)
  # outflows of each category add up to its bar
  for (cat in c("p", "q")) expect_equal(sum(fl$n[fl$stage == 2 & fl$from == cat]), lay$bars$n[lay$bars$stage == 2 & lay$bars$cat == cat])
  expect_true(all(fl$key %in% c("x", "y")))
})

test_that("Sankey and alluvial graphs build from contingency and dataset tables", {
  t <- example_table("birthwt"); s <- default_spec("contingency"); s$graph_type <- "sankey"
  expect_s3_class(build_plot(t, s), "ggplot")
  ds <- example_table("birthwt_reg"); s2 <- default_spec("dataset"); s2$graph_type <- "alluvial"; s2$alluvial_cols <- c("Race", "Smoker", "Low birth weight")
  p <- build_plot(ds, s2); expect_s3_class(p, "ggplot")
  expect_true("GeomPolygon" %in% vapply(p$layers, function(l) class(l$geom)[1], ""))
  expect_true("sankey" %in% GRAPH_TYPES$contingency); expect_true("alluvial" %in% GRAPH_TYPES$dataset)
})

test_that("stratify_values splits by median, quantiles, cut-offs and fold change", {
  x <- c(1:10, NA)
  m <- stratify_values(x, "median"); expect_equal(as.integer(table(m$groups)), c(5L, 5L)); expect_true(any(grepl("Royston", m$notes)))
  q <- stratify_values(x, "tertiles"); expect_equal(nlevels(q$groups), 3)
  cc <- stratify_values(x, "cutoffs", cut = c("3", "7")); expect_equal(as.integer(table(cc$groups)), c(2L, 4L, 4L))
  fcv <- c(0.2, 0.5, 0.9, 1, 1.1, 1.9, 2, 4)
  f <- stratify_values(fcv, "fold", fc = 2, scale = "ratio")
  expect_equal(as.character(f$groups), c("Down", "Down", "No change", "No change", "No change", "No change", "Up", "Up"))
  fl <- stratify_values(log2(fcv), "fold", fc = 2, scale = "log2"); expect_identical(as.character(fl$groups), as.character(f$groups))
  expect_error(stratify_values(c(-1, 2, 3, 4, 5), "fold", scale = "ratio"), "positive")
  expect_error(stratify_values(1:10, "cutoffs", cut = ""), "cut-off")
  tb <- list(type = "multivariable", data = data.frame(Tumour = rep(c("A", "B"), 5), G1 = 1:10, G2 = 10:1))
  out <- stratify_table(tb, "G1", m <- stratify_values(tb$data$G1, "median"), "G1 level", as_grouping = TRUE)
  expect_identical(names(out$data)[1], "G1 level"); expect_true("Tumour" %in% names(out$data))
  expect_identical(as.character(multivariable_split(out)$group), as.character(m$groups))
  expect_true(all(c("royston2006", "altman1994") %in% names(REFS)))
})

test_that("heatmap samples can be grouped by the grouping column", {
  set.seed(4); M <- matrix(rnorm(60), 6, 10); g <- rep(c("B", "A"), each = 5)
  o <- heatmap_col_order(M, g, "group_cluster")
  expect_setequal(o$order[1:5], which(g == "A")); expect_setequal(o$order[6:10], which(g == "B"))
  expect_equal(o$breaks, 5.5); expect_null(o$hc)
  expect_identical(heatmap_col_order(M, g, "group")$order, c(which(g == "A"), which(g == "B")))
  expect_false(is.null(heatmap_col_order(M, g, "cluster")$hc))
  expect_identical(heatmap_col_mode(list(hm_cols_cluster = FALSE)), "none")
  expect_identical(heatmap_col_mode(list(hm_col_order = "group"), has_group = FALSE), "none")
  t <- example_table("metabolites"); s <- default_spec("multivariable"); s$graph_type <- "heatmap"; s$hm_col_order <- "group_cluster"
  expect_s3_class(build_plot(t, s), "patchwork")
  expect_match(paste(plot_script(t, s), collapse = "\n"), "ggplot", fixed = TRUE)
})

test_that("the exported R script for a Bland-Altman graph runs and matches the analysis", {
  tb <- example_table("plantgrowth"); tb$data <- tb$data[, 1:2]; tb$paired <- TRUE
  sp <- default_spec("column"); sp$graph_type <- "bland_altman"
  td <- tempfile("pw_ba_"); dir.create(td); old <- setwd(td); on.exit({ setwd(old); unlink(td, recursive = TRUE) }, add = TRUE)
  writeLines(plot_script(tb, sp), "script.R")
  e <- new.env(); sys.source("script.R", e)                       # the script saves its graph here (temporary folder)
  expect_s3_class(e$p, "ggplot")
  bc <- ba_compute(tb$data[[1]], tb$data[[2]], 0.05)
  expect_equal(e$bias, bc$bias); expect_equal(e$loa_hi, bc$loa_hi)
})

test_that("cleaning helpers match what janitor and tidyr would do", {
  d <- data.frame(a = c(1, NA, NA), b = c(NA, NA, NA), c = c("x", "x", NA), e = c(" A  b ", "c", NA), stringsAsFactors = FALSE)
  expect_equal(names(pw_remove_empty(d)), c("a", "c", "e")); expect_equal(nrow(pw_remove_empty(d)), 2)
  expect_equal(pw_constant_cols(d), c("a", "b", "c"))
  expect_equal(pw_squish(d$e), c("A b", "c", NA))
  expect_equal(pw_fill_down(c("g1", NA, NA, "g2", NA)), c("g1", "g1", "g1", "g2", "g2"))
  expect_equal(pw_excel_date(44927), as.Date("2023-01-01"))
  vc <- pw_value_counts(c("a", "b", "a", NA)); expect_equal(vc$n[vc$Value %in% "a"], 2); expect_equal(sum(vc$percent), 1)
  dp <- pw_dupes(data.frame(k = c(1, 1, 2), v = c("x", "y", "z")), "k"); expect_equal(nrow(dp), 2); expect_equal(dp$dupe_count, c(2L, 2L))
  if (requireNamespace("janitor", quietly = TRUE)) {
    expect_equal(pw_constant_cols(d), setdiff(names(d), names(janitor::remove_constant(d, na.rm = TRUE, quiet = TRUE))))
    expect_equal(pw_excel_date(c(1, 60, 61, 45000)), suppressWarnings(janitor::excel_numeric_to_date(c(1, 60, 61, 45000))))   # janitor warns that 29 Feb 1900 does not exist
  }
  if (requireNamespace("stringr", quietly = TRUE)) expect_equal(pw_squish(c("  x \t y\n", "z")), stringr::str_squish(c("  x \t y\n", "z")))
})
