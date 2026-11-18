for (f in list.files(file.path("..", "..", "R"), full.names = TRUE)) source(f)
study_example <- function() { d <- batch_example(); d <- d[d$Group != "Pooled QC", ]; rownames(d) <- NULL; d }

test_that("ComBat matches sva::ComBat", {
  skip_if_not_installed("sva")
  d <- study_example(); X <- t(log2(as.matrix(d[4:15]))); mod <- stats::model.matrix(~Group, d)
  ref <- suppressMessages(sva::ComBat(X, d$Day, mod))
  expect_equal(unname(combat_core(X, d$Day, mod[, -1, drop = FALSE])), unname(ref), tolerance = 1e-8)
  ref0 <- suppressMessages(sva::ComBat(X, d$Day, NULL))
  expect_equal(unname(combat_core(X, d$Day, NULL)), unname(ref0), tolerance = 1e-8)
  refm <- suppressMessages(sva::ComBat(X, d$Day, mod, mean.only = TRUE))
  expect_equal(unname(combat_core(X, d$Day, mod[, -1, drop = FALSE], mean_only = TRUE)), unname(refm), tolerance = 1e-8)
})

test_that("linear-model correction matches limma::removeBatchEffect", {
  skip_if_not_installed("limma")
  d <- study_example(); X <- t(log2(as.matrix(d[4:15]))); mod <- stats::model.matrix(~Group, d)
  expect_equal(unname(lm_batch_core(X, d$Day, mod)), unname(limma::removeBatchEffect(X, batch = d$Day, design = mod)), tolerance = 1e-10)
  expect_equal(unname(lm_batch_core(X, d$Day)), unname(suppressMessages(limma::removeBatchEffect(X, batch = d$Day))), tolerance = 1e-10)
})

test_that("linear-model correction removes batch means exactly in a balanced design", {
  b <- rep(c("a", "b"), each = 6); g <- rep(rep(c("x", "y"), each = 3), 2)
  X <- cbind(v1 = 10 + 2 * (g == "y") + 5 * (b == "b"), v2 = 3 - 1 * (g == "y") - 2 * (b == "b"))
  out <- t(lm_batch_core(t(X), b, stats::model.matrix(~g)))
  expect_equal(tapply(out[, 1], b, mean)[["a"]], tapply(out[, 1], b, mean)[["b"]])
  expect_equal(diff(tapply(out[, 1], g, mean))[[1]], 2)     # group effect kept
})

test_that("run_batch: removes the batch effect and keeps the group effect", {
  d <- study_example()
  r <- run_batch(d, list(batch = "Day", group = "Group", transform = "log2", method = "combat"))
  expect_lt(stats::median(r$share$After), 0.05)
  expect_gt(stats::median(r$share$Before), 0.5)
  lac <- log2(r$corrected$Lactate)
  diff_after <- mean(lac[d$Group == "Treated"]) - mean(lac[d$Group == "Control"])
  expect_equal(diff_after, 1.2, tolerance = 0.3)            # simulated treatment effect (log2)
  expect_equal(r$corrected$Sample, d$Sample); expect_equal(r$corrected$Day, d$Day)
  expect_true(all(r$corrected$Lactate > 0))                 # back-transformed to concentrations
  rl <- run_batch(d, list(batch = "Day", group = "Group", transform = "log2", method = "lm"))
  expect_equal(rl$method, "lm")
  expect_match(batch_sentence(r), "ComBat")
})

test_that("design problems are detected", {
  d <- study_example()
  conf <- d; conf$Group <- ifelse(conf$Day == "Day 1", "Control", "Treated"); conf$Day[conf$Day == "Day 3"] <- "Day 2"
  r <- run_batch(conf, list(batch = "Day", group = "Group"))
  expect_equal(r$confounding$level, "complete")
  expect_equal(r$after, r$before)                            # nothing corrected
  expect_true(any(r$notes$level == "danger"))
  unb <- d; unb$Group <- c(rep("Control", 7), "Treated", rep("Control", 2), rep("Treated", 6), "Control", rep("Treated", 7))
  expect_equal(batch_confounding(unb$Day, unb$Group)$level, "partial")
  expect_error(run_batch(transform(d, Alanine = -Alanine), list(batch = "Day", group = "Group", transform = "log2")), "positive")
  expect_error(run_batch(d, list(batch = "Nope")), "batch")
  one <- d[c(1:16, 17), ]                                    # Day 3 has one sample
  r1 <- run_batch(one, list(batch = "Day", group = "Group", transform = "log2"))
  expect_true(any(grepl("only one sample", r1$notes$text)))
  na <- d; na$Citrate[3] <- NA
  rn <- run_batch(na, list(batch = "Day", group = "Group", transform = "log2"))
  expect_true(any(grepl("Citrate", rn$notes$text)))
  expect_equal(rn$corrected$Citrate, na$Citrate)
})

test_that("batch graphs build", {
  r <- run_batch(study_example(), list(batch = "Day", group = "Group", transform = "log2"))
  expect_s3_class(ggplot2::ggplot_build(batch_plot_pca(r)), "ggplot_built")
  expect_s3_class(ggplot2::ggplot_build(batch_plot_variable(r, "Glucose")), "ggplot_built")
  r0 <- run_batch(study_example(), list(batch = "Day", transform = "log2"))
  expect_s3_class(ggplot2::ggplot_build(batch_plot_pca(r0)), "ggplot_built")
})

test_that("reference-sample (bridging) correction aligns every batch to the reference", {
  d <- batch_example()
  r <- run_batch(d, list(batch = "Day", group = "Group", transform = "log2", method = "reference", ref_col = "Group", ref_value = "Pooled QC"))
  expect_equal(r$method, "reference")
  expect_false(any(r$corrected$Group == "Pooled QC"))                  # reference rows not returned by default
  expect_equal(nrow(r$corrected), 24)
  # after correction the reference has the same mean in every batch (log scale)
  rk <- run_batch(d, list(batch = "Day", group = "Group", transform = "log2", method = "reference", ref_col = "Group", ref_value = "Pooled QC", keep_ref = TRUE))
  q <- rk$corrected[rk$corrected$Group == "Pooled QC", ]
  m <- tapply(log2(q$Lactate), q$Day, mean)
  expect_lt(diff(range(m)), 1e-8)
  expect_lt(stats::median(r$share$After), stats::median(r$share$Before) / 4)
  expect_true(all(c("Reference: CV between batches before (%)", "Largest batch shift (fold)") %in% names(r$reference)))
  expect_match(batch_sentence(r), "reference sample")
  # exact arithmetic: x - (ref mean in batch) + (average of ref means)
  t1 <- data.frame(B = c("a", "a", "b", "b"), Type = c("ref", "s", "ref", "s"), v = c(10, 15, 14, 20))
  e <- run_batch(t1, list(batch = "B", vars = "v", method = "reference", ref_col = "Type", ref_value = "ref"))
  expect_equal(e$corrected$v, c(15 - 10 + 12, 20 - 14 + 12))
  # works when groups and batches are confounded; reports missing references
  conf <- d; conf$Group[conf$Group != "Pooled QC"] <- ifelse(conf$Day[conf$Group != "Pooled QC"] == "Day 1", "Control", "Treated")
  rc <- run_batch(conf, list(batch = "Day", group = "Group", transform = "log2", method = "reference", ref_col = "Group", ref_value = "Pooled QC"))
  expect_equal(rc$confounding$level, "complete"); expect_false(identical(rc$after, rc$before))
  miss <- d[!(d$Group == "Pooled QC" & d$Day == "Day 3"), ]
  expect_error(run_batch(miss, list(batch = "Day", method = "reference", ref_col = "Group", ref_value = "Pooled QC")), "missing from Day 3")
  expect_s3_class(ggplot2::ggplot_build(batch_plot_pca(r)), "ggplot_built")
})

test_that("batch graphs follow the Graph-page settings", {
  r <- run_batch(batch_example(), list(batch = "Day", group = "Group", transform = "log2", method = "lm"))
  sp <- list(colors = c("#111111", "#222222", "#333333"), point_shape = 17, x_title = "Component 1", y_title = "Component 2", base_size = 10)
  p <- batch_plot_pca(r, sp)
  expect_equal(unname(p$scales$get_scales("colour")$palette(3)), c("#111111", "#222222", "#333333")); expect_equal(p$labels$x, "Component 1")
  v <- batch_plot_variable(r, r$vars[1], list(colors = c("#AA0000", "#0000AA"), outline_mode = "black", y_min = 0, y_max = 20, y_title = "Level"))
  box <- Filter(function(l) inherits(l$geom, "GeomBoxplot"), v$layers)[[1]]; expect_equal(box$aes_params$colour, "black")
  expect_equal(v$coordinates$limits$y, c(0, 20)); expect_equal(v$labels$y, "Level")
  expect_true(all(c("#AA0000", "#0000AA") %in% v$scales$get_scales("colour")$palette(2)))
})

test_that("run files are combined: MetaboAnalyst layout, name matching, repeated samples, batch names", {
  dir <- tempfile(); dir.create(dir)
  mk <- function(f, samples, cls, vals, feats = c("Leucine__", "Valine__", "Proline__"), batch_row = NULL) {
    rows <- list(c("Samples", samples), c("Class", cls)); if (!is.null(batch_row)) rows <- c(rows, list(c("Batch", batch_row)))
    rows <- c(rows, lapply(seq_along(feats), function(i) c(feats[i], vals[i, ])))
    writeLines(vapply(rows, paste, "", collapse = ","), file.path(dir, f))
  }
  v1 <- matrix(c(10, 20, 30, 11, 21, 31, 12, 22, 32), 3); v2 <- v1 * 2
  mk("batch_1.csv", c("a@V1", "b@V1", "QC@1"), c("S", "C", "QC"), v1)
  mk("batch_2.csv", c("c@V1", "d@V1", "QC@2"), c("S", "C", "QC"), v2, feats = c("leucine", "Valine__", "Proline__"))
  mk("all.csv", c("a@V1", "b@V1", "QC@1", "e@V1"), c("S", "C", "QC", "S"), cbind(v1, c(5, 6, 7)), batch_row = c("B1", "B1", "B1", "B3"))
  r <- read_runs(file.path(dir, c("batch_1.csv", "batch_2.csv", "all.csv")), c("batch_1.csv", "batch_2.csv", "all.csv"))
  d <- r$data
  expect_equal(nrow(d), 7); expect_equal(names(d)[1:3], c("Sample", "Batch", "Class"))
  expect_setequal(unique(d$Batch), c("B1", "batch_2", "B3")); expect_equal(sum(d$Sample == "a@V1"), 1)
  expect_equal(r$files$`Repeated samples dropped`, c(0L, 0L, 3L))
  expect_true(any(grepl("'leucine' = 'Leucine__'", r$notes))); expect_equal(d$Leucine__[d$Sample == "c@V1"], 20)
  expect_true(all(is.numeric(d$Valine__)))
  # signal outliers and duplicate variables
  X <- data.frame(a = c(100, 110, 5, 105), b = c(200, 210, 9, 190), c = c(50, 52, 2, 49))
  so <- sample_signal_outliers(X, rep("B", 4), c("s1", "s2", "s3", "s4")); expect_equal(so$Sample, "s3")
  dv <- duplicate_variables(data.frame(x = c(1, 2, 3, 4), y = c(1, 2, 3, 4.01), z = c(9, 1, 5, 2))); expect_equal(nrow(dv), 1)
  # normalisation
  Y <- rbind(c(10, 20, 30), c(20, 40, 60), c(10, 20, 30)); nz <- batch_normalise(Y, "pqn"); expect_equal(nz$factor, c(1, 2, 1)); expect_equal(nz$X[2, ], c(10, 20, 30))
  expect_equal(batch_normalise(Y, "median")$X[2, ], batch_normalise(Y, "median")$X[1, ])
  # qPCR runs
  q1 <- data.frame(Well = "A1", Run = "1", Sample = "s", Group = "g", Gene = "x", Type = "Unknown", Cq = 20, Quantity = NA)
  qq <- combine_qpcr_runs(list(q1, q1), c("plate1", "plate2")); expect_equal(qq$Run, c("plate1", "plate2"))
})

test_that("batch correction warns about failed injections, and PQN removes dilution", {
  d <- batch_example(); v <- setdiff(names(d)[vapply(d, is.numeric, TRUE)], c("Day", "Group"))
  d[3, v] <- d[3, v] / 20                                                   # one diluted sample
  r <- run_batch(d, list(batch = "Day", group = "Group", transform = "log2", method = "lm"))
  expect_true(any(grepl("overall signal very different", r$notes$text)))
  rn <- run_batch(d, list(batch = "Day", group = "Group", transform = "log2", method = "lm", normalise = "pqn"))
  expect_true(any(grepl("normalised first", rn$notes$text))); expect_gt(max(rn$norm_factor) / min(rn$norm_factor), 10)
  expect_match(batch_sentence(rn), "^Samples were first normalised")
})

test_that("removed batches are reported in the methods sentence", {
  r <- run_batch(batch_example(), list(batch = "Day", group = "Group", transform = "log2", method = "lm")); r$removed <- "Day 4"
  expect_match(batch_sentence(r), "^Batch Day 4 was removed before correction")
})

test_that("batch graphs follow the batch order", {
  r <- run_batch(batch_example(), list(batch = "Day", group = "Group", transform = "log2", method = "lm"))
  ord <- rev(levels(r$batch))
  v <- batch_plot_variable(r, r$vars[1], list(group_order = ord)); expect_equal(levels(v$data$Batch), ord)
  p <- batch_plot_pca(r, list(group_order = ord)); expect_equal(levels(p$data$Batch), ord)
})
