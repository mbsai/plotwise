# Public R interface (R/api.R): classes, methods, and agreement with the engine and base R.

pg_data <- function() {
  d <- datasets::PlantGrowth
  data.frame(Control = d$weight[d$group == "ctrl"], `Treatment 1` = d$weight[d$group == "trt1"],
             `Treatment 2` = d$weight[d$group == "trt2"], check.names = FALSE)
}

test_that("pw_table builds classed tables for every layout", {
  tb <- pw_table(pg_data(), "column", unit = "plant")
  expect_s3_class(tb, "pw_table")
  expect_true(is.list(tb))
  expect_identical(tb$design$unit_name, "plant")
  expect_false(tb$design$value == "subsample")
  expect_length(validate_table(tb), 0)
  expect_error(pw_table(pg_data(), "nonsense"))
  expect_error(pw_table(MASS::birthwt, "dataset"), "roles")
  expect_error(pw_table(MASS::birthwt, "dataset", roles = list(outcome = "bwt", predictors = "nope")), "nope")
  ds <- pw_table(MASS::birthwt, "dataset", roles = list(outcome = "bwt", predictors = c("age", "smoke")))
  expect_identical(ds$types$smoke, "binary")
  nt <- pw_table(data.frame(G = rep(c("A", "B"), each = 6), U = rep(1:6, each = 2), V = 1:12), "nested",
                 unit = "mouse", subsample = "cell")
  expect_identical(nt$design$value, "subsample")
  expect_identical(nrow(aggregate_to_units(nt)), 6L)
  expect_equal(aggregate_to_units(nt)$value, tapply(1:12, rep(1:6, each = 2), mean), ignore_attr = TRUE)
  expect_true(length(validate_table(pw_table(data.frame(A = c(1, NA), B = c(2, 3)), "column"))) > 0)
})

test_that("list helpers describe the registries", {
  ex <- list_examples()
  expect_s3_class(ex, "data.frame")
  expect_setequal(ex$id, names(EXAMPLES))
  expect_true(all(list_examples("survival")$type == "survival"))
  expect_s3_class(example_table("plantgrowth"), "pw_table")
  expect_error(example_table("nope"), "list_examples")
  expect_identical(list_goals("column")$goal, unname(GOALS$column))
  expect_identical(nrow(list_analyses()), length(TESTS))
  expect_true("mixed_model" %in% list_analyses("nested")$test)
  expect_identical(list_graphs("xy")$graph_type, unname(GRAPH_TYPES$xy))
  expect_error(list_goals("nope"), "Unknown table type")
})

test_that("advise() and run_analysis() wrap the engine without changing results", {
  tb <- example_table("plantgrowth")
  a <- advise(tb, "compare")
  expect_s3_class(a, "pw_advice")
  expect_identical(a$test, advise_impl(tb, "compare")$test)
  expect_identical(advise(tb)$goal, "compare")
  expect_error(advise(tb, "nope"), "list_goals")
  res <- run_analysis(tb, a)
  expect_s3_class(res, "pw_result")
  expect_identical(res$test, a$test)
  expect_equal(res$p, run_analysis_impl(tb, a$test)$p)
  expect_identical(attr(res, "table"), tb)
  expect_error(run_analysis(tb, "nope"), "list_analyses")
  # against base R
  long <- stack(pg_data())
  expect_equal(run_analysis(tb, "welch_anova")$p, oneway.test(values ~ ind, long)$p.value, tolerance = 1e-10)
  expect_equal(run_analysis(tb, "anova")$p, oneway.test(values ~ ind, long, var.equal = TRUE)$p.value, tolerance = 1e-10)
  expect_equal(run_analysis(tb, "kruskal")$p, kruskal.test(values ~ ind, long)$p.value, tolerance = 1e-10)
})

test_that("print, summary and plot methods work", {
  tb <- example_table("plantgrowth")
  a <- advise(tb, "compare"); res <- run_analysis(tb, "anova")
  expect_output(print(tb), "Column table")
  expect_output(print(summary(tb)), "Goals for advise")
  expect_output(print(a), "Recommended:")
  expect_output(print(a), "[ok]", fixed = TRUE)
  expect_output(print(summary(a)), "Recommended:")
  expect_output(print(res), "p = ")
  expect_output(print(summary(res)), "Post-hoc comparisons")
  expect_s3_class(plot(res), "ggplot")
  expect_s3_class(plot(res, graph_type = "box", title = "x"), "ggplot")
  expect_s3_class(plot(tb), "ggplot")
  expect_s3_class(build_plot(tb, list()), "ggplot")
  s <- run_analysis(example_table("lung"), "km_logrank")
  expect_s3_class(plot(s), "ggplot")
  f <- save_plot(plot(res), file.path(tempdir(), "api_test.png"), width = 3, height = 2, dpi = 72)
  expect_true(file.exists(f)); unlink(f)
})

test_that("p values below the display limit read 'p < 0.0001' in checks", {
  cr <- check_row("x", "p = <0.0001", "ok", "")
  expect_identical(cr$result, "p < 0.0001")
})

test_that("analysis_record() accepts a result, and its script reproduces the p value", {
  tb <- example_table("plantgrowth")
  res <- run_analysis(tb, "anova")
  rec <- analysis_record(res)
  expect_s3_class(rec, "pw_record")
  old <- analysis_record_impl(tb, "anova", list(), run_analysis_impl(tb, "anova"))
  expect_identical(rec$methods, old$methods)
  expect_identical(analysis_record(tb, "anova", list(), res)$methods, rec$methods)   # application's form
  expect_output(print(rec), "Methods:")
  dir <- file.path(tempdir(), "api_record")
  files <- write_record(rec, dir)
  expect_true(all(file.exists(files)))
  out <- system2(file.path(R.home("bin"), "Rscript"), shQuote(files[1]), stdout = TRUE, stderr = TRUE, env = pw_rscript_env())
  hex <- sub("^PLOTWISE_P=", "", grep("^PLOTWISE_P=", out, value = TRUE))
  expect_equal(as.numeric(hex), res$p, tolerance = 1e-12)
  unlink(dir, recursive = TRUE)
  expect_error(write_record(list()), "analysis_record")
})

test_that("classed objects still serialise for .plotwise projects", {
  tb <- example_table("plantgrowth")
  expect_type(as.character(jsonlite::toJSON(serialize_table_meta(tb), auto_unbox = TRUE, null = "null")), "character")
  expect_type(as.character(jsonlite::toJSON(unclass(advise(tb, "compare")$checks))), "character")
})

test_that("sample_size() matches power.t.test and the calculator", {
  s <- sample_size("two_means", sd = 10, diff = 5, dropout = 0)
  expect_s3_class(s, "pw_sample_size")
  expect_identical(s$groups[[1]], ceiling(power.t.test(delta = 5, sd = 10, power = 0.8)$n))
  expect_identical(s$total, s$groups[[1]] * 2)
  expect_identical(sample_size("two_means", sd = 10, diff = 5, dropout = 10)$groups_drop[[1]], ceiling(64 / 0.9))
  pw <- sample_size("two_means", sd = 10, diff = 5, n = 64, solve = "power")$power
  expect_equal(pw, 0.8, tolerance = 0.01)
  expect_output(print(s), "Compare 2 independent means")
  expect_error(sample_size("two_means", sdd = 3), "Unknown input")
  expect_error(sample_size("nope"), "list_sample_size_designs")
  expect_error(sample_size("one_mean", n = 20, solve = "power"), "cannot be solved")
  d <- list_sample_size_designs()
  expect_setequal(d$design, names(SS_DESIGNS))
})

test_that("reshape_to_long() and reshape_to_wide() are inverses", {
  w <- data.frame(Mouse = c("M1", "M2"), `Day 0` = c(20.1, 21.3), `Day 7` = c(22.0, 23.1), check.names = FALSE)
  l <- reshape_to_long(w, "Mouse", c("Day 0", "Day 7"), "Day", "Weight")
  expect_identical(nrow(l), 4L)
  back <- reshape_to_wide(l, "Mouse", "Day", "Weight")
  expect_equal(back, w, ignore_attr = TRUE)
})

test_that("every export has a help page with examples", {
  ns <- file.path(test_path("..", ".."), "NAMESPACE")
  man <- file.path(test_path("..", ".."), "man")
  skip_if_not(file.exists(ns) && dir.exists(man), "package sources not available")
  ex <- sub("^export\\((.*)\\)$", "\\1", grep("^export\\(", readLines(ns), value = TRUE))
  rd <- unlist(lapply(list.files(man, "\\.Rd$", full.names = TRUE), function(f) {
    txt <- readLines(f, warn = FALSE)
    if (!any(grepl("^\\\\examples\\{", txt))) return(character())
    sub("^\\\\alias\\{(.*)\\}$", "\\1", grep("^\\\\alias\\{", txt, value = TRUE))
  }))
  expect_length(setdiff(ex, rd), 0)
})
