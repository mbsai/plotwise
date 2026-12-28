for (f in list.files(file.path("..", "..", "R"), full.names = TRUE)) source(f)

mt <- example_table("metabolites")

test_that("volcano analysis equals per-variable Welch t tests with Benjamini-Hochberg adjustment", {
  r <- run_analysis(mt, "volcano", list(alpha = 0.05))
  d <- mt$data; X <- as.matrix(d[-1]); g <- d$Group
  L <- log2(X); fc <- colMeans(L[g == "Treated", ]) - colMeans(L[g == "Control", ])
  p <- apply(L, 2, function(v) t.test(v[g == "Treated"], v[g == "Control"])$p.value)
  padj <- p.adjust(p, "BH")
  m <- r$main[match(colnames(X), r$main$Variable), ]
  expect_equal(m$`log2 fold change`, unname(fc)); expect_equal(m$`p value`, unname(p)); expect_equal(m$`Adjusted p`, unname(padj))
  expect_equal(m$Result == "Up", unname(padj <= 0.05 & fc >= 1)); expect_equal(m$Result == "Down", unname(padj <= 0.05 & fc <= -1))
  expect_equal(r$p, min(padj)); expect_equal(r$extra$groups, c("Control", "Treated"))
  expect_true(all(c("Lactate", "Glutamine", "Taurine") %in% m$Variable[m$Result != "Not significant"]))
  expect_equal(r$main$Variable[1], names(which.min(p)))
  # options: Mann-Whitney, Holm, other thresholds, no transform
  r2 <- run_analysis(mt, "volcano", list(vol_method = "mann_whitney", vol_adjust = "holm", vol_fc = 0.5, vol_q = 0.1))
  p2 <- apply(L, 2, function(v) suppressWarnings(wilcox.test(v[g == "Treated"], v[g == "Control"])$p.value))
  expect_equal(r2$main$`p value`[match(colnames(X), r2$main$Variable)], unname(p2))
  expect_equal(r2$main$`Adjusted p`[match(colnames(X), r2$main$Variable)], unname(p.adjust(p2, "holm")))
  r3 <- run_analysis(mt, "volcano", list(vol_transform = "none"))
  expect_equal(r3$extra$fc_name, "Difference")
  expect_equal(r3$main$Difference[match("Lactate", r3$main$Variable)], mean(X[g == "Treated", "Lactate"]) - mean(X[g == "Control", "Lactate"]))
})

test_that("volcano: choosing two of several groups, and clear errors", {
  cr <- example_table("crabs")
  r <- run_analysis(cr, "volcano", list(vol_groups = c("Blue female", "Orange female")))
  expect_equal(r$extra$groups, c("Blue female", "Orange female"))
  expect_match(r$summary[1], "Orange female \\(n = 50\\) and Blue female \\(n = 50\\)")
  nog <- list(type = "multivariable", paired = FALSE, data = data.frame(A = rnorm(6), B = rnorm(6)))
  expect_error(run_analysis(nog, "volcano"), "group")
  neg <- mt; neg$data$Lactate[1] <- -1
  expect_error(run_analysis(neg, "volcano", list(vol_transform = "log2")), "above zero")
  expect_equal(run_analysis(neg, "volcano")$extra$transform, "none")
  a <- advise(mt, "volcano")
  expect_equal(a$test, "volcano"); expect_true("Multiple testing" %in% a$checks$check)
  expect_equal(a$checks$check[1], "Independence (experimental unit)")
})

test_that("heatmap: z-scores per variable, clustering order and dendrograms", {
  sp <- utils::modifyList(default_spec("multivariable"), list(graph_type = "heatmap"))
  p <- build_plot(mt, sp)
  expect_s3_class(p, "patchwork")
  X <- as.matrix(mt$data[-1]); Z <- t(scale(X))
  hr <- heatmap_cluster(Z, "rows"); hc <- heatmap_cluster(Z, "cols")
  expect_equal(hr$order, stats::hclust(stats::dist(Z), "average")$order)
  expect_equal(hc$order, stats::hclust(stats::dist(t(Z)), "average")$order)
  seg <- dendro_segments(hr)
  expect_equal(nrow(seg), 3 * (nrow(Z) - 1)); expect_equal(max(seg$y), max(hr$height))
  main <- p[[length(p)]]
  b <- ggplot2::ggplot_build(main)$data[[1]]
  expect_equal(nrow(b), length(Z))
  cd <- heatmap_cluster(Z, "rows", distance = "correlation", linkage = "complete")
  expect_equal(cd$order, stats::hclust(stats::as.dist(1 - stats::cor(t(Z))), "complete")$order)
  f <- tempfile(fileext = ".png"); save_plot(p, f, "png", 7, 7, 150); expect_gt(file.size(f), 5000)
  expect_s3_class(build_plot(mt, utils::modifyList(sp, list(hm_scale = "none", hm_cluster = FALSE))), "patchwork")
})

test_that("correlation heatmap and volcano plot draw the right numbers", {
  ir <- example_table("iris")
  p <- build_plot(ir, list(graph_type = "corr_heatmap", hm_cluster = FALSE))
  b <- ggplot2::ggplot_build(p)$data[[1]]
  C <- cor(as.matrix(ir$data[-1]))
  expect_equal(nrow(b), 4 * 5 / 2)
  pd <- p$data; expect_equal(pd$r[pd$A == "Petal length" & pd$B == "Sepal length"], C["Sepal length", "Petal length"])
  r <- run_analysis(mt, "volcano")
  v <- build_plot(mt, list(graph_type = "volcano"), r)
  vb <- ggplot2::ggplot_build(v)
  pts <- vb$data[[which(vapply(v$layers, function(L) inherits(L$geom, "GeomPoint"), TRUE))]]
  expect_equal(nrow(pts), 40)
  expect_equal(sort(pts$y), sort(-log10(r$main$`p value`)))
})

test_that("the volcano analysis record reproduces exactly", {
  r <- run_analysis(mt, "volcano", list(alpha = 0.05))
  rec <- analysis_record(mt, "volcano", list(alpha = 0.05), r, advise(mt, "volcano"))
  dir <- tempfile("pwvol"); dir.create(dir); f <- file.path(dir, "s.R"); writeLines(rec$script, f)
  old <- Sys.getenv("R_LIBS"); Sys.setenv(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)); on.exit(Sys.setenv(R_LIBS = old))
  out <- system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", shQuote(f)), stdout = TRUE, stderr = TRUE, env = pw_rscript_env())
  num <- function(k) as.numeric(sub(".*=", "", grep(paste0("^", k, "="), out, value = TRUE)))
  expect_identical(num("PLOTWISE_P"), r$p)
  expect_equal(num("PLOTWISE_EFFECT"), record_effect(r), tolerance = 1e-12)
  expect_match(rec$methods, "two-sided")
})

test_that("gene lists: flip, groups from names, missing genes left out, large tables stay fast and readable", {
  set.seed(2); G <- 3000
  X <- matrix(round(2^stats::rnorm(G * 6, 6, 1.5), 2), G, 6, dimnames = list(sprintf("G%04d", 1:G), c("Ctrl_1", "Ctrl_2", "Ctrl_3", "Trt rep1", "Trt rep2", "Trt rep3")))
  genes <- data.frame(Gene = rownames(X), X, check.names = FALSE); genes[10, "Ctrl_2"] <- NA
  expect_equal(features_in_rows(genes), "Gene"); expect_null(features_in_rows(sample_table("multivariable")$data))
  expect_equal(guess_sample_groups(colnames(X)), rep(c("Ctrl", "Trt"), each = 3)); expect_null(guess_sample_groups(c("A", "B", "C")))
  s <- transpose_features(genes, "Gene", guess_sample_groups(colnames(X)))
  expect_equal(dim(s), c(6, G + 2)); expect_equal(names(s)[1:2], c("Group", "Sample")); expect_equal(s[["G0001"]], unname(X["G0001", ]))
  tb <- list(type = "multivariable", paired = FALSE, data = s)
  sp <- multivariable_split(tb); expect_equal(nrow(sp$numeric), 6); expect_equal(sp$dropped_vars, "G0010")
  r <- run_volcano(tb, list()); expect_equal(nrow(r$main), G - 1); expect_true(any(grepl("missing values was left out", r$summary)))
  expect_true(any(grepl("left out", run_pca(tb, list())$summary)))
  hm <- build_plot(tb, list(graph_type = "heatmap", hm_top = 100)); expect_s3_class(hm, "patchwork")
  expect_equal(length(top_variable(as.matrix(sp$numeric), 100)), 100)
  expect_equal(nlevels(build_plot(tb, list(graph_type = "corr_heatmap", hm_top = 30))$data$A), 30)
  expect_equal(nrow(build_plot(tb, list(graph_type = "pca_loadings"))$data), 30)
  expect_true(is_large_table(s)); expect_false(is_large_table(sample_table("column")$data))
  t0 <- Sys.time(); invisible(exact_csv(s)); expect_lt(as.numeric(difftime(Sys.time(), t0, units = "secs")), 5)
  s2 <- transpose_features(genes, "Gene"); expect_false("Sample" %in% names(s2)); expect_null(multivariable_split(list(type = "multivariable", data = s2))$group)
})
