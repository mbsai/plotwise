for (f in list.files(file.path("..", "..", "R"), full.names = TRUE)) source(f)

bw <- example_table("birthwt_reg")
bl <- bw; bl$roles$outcome <- "Low birth weight"
ref_data <- function() { b <- MASS::birthwt; b$race <- factor(c("White", "Black", "Other")[b$race], levels = c("White", "Black", "Other"))
  b$smoke <- factor(ifelse(b$smoke == 1, "Yes", "No"), levels = c("No", "Yes")); b$ht <- factor(ifelse(b$ht == 1, "Yes", "No"), levels = c("No", "Yes")); b }

test_that("multiple linear regression equals lm()", {
  r <- run_analysis(bw, "multi_linreg")
  b <- ref_data(); fit <- lm(bwt ~ age + lwt + race + smoke + ht, data = b)
  expect_equal(unname(r$main$Estimate), unname(coef(fit)[-1]))
  expect_equal(unname(r$main$`CI lower`), unname(confint(fit)[-1, 1]))
  expect_equal(unname(r$main$`p value`), unname(summary(fit)$coefficients[-1, 4]))
  fs <- summary(fit)$fstatistic; expect_equal(r$p, unname(pf(fs[1], fs[2], fs[3], lower.tail = FALSE)))
  expect_equal(r$effect$value, summary(fit)$r.squared)
  expect_equal(r$main$Term[3:5], c("Race: Black vs White", "Race: Other vs White", "Smoker: Yes vs No"))
  expect_true(all(c("Independence (experimental unit)", "Observations per parameter", "Collinearity (VIF)", "Influential points (Cook's distance)",
                    "Normality of residuals", "Constant spread") %in% r$checks$check))
  expect_match(r$report, "explained 18% of the variance")
})

test_that("logistic regression equals glm(binomial) with profile-likelihood CIs", {
  r <- run_analysis(bl, "logistic")
  b <- ref_data(); fit <- glm(low ~ age + lwt + race + smoke + ht, data = b, family = binomial())
  expect_equal(unname(r$main$`Odds ratio`), unname(exp(coef(fit)[-1])))
  ci <- suppressMessages(confint(fit))
  expect_equal(unname(r$main$`CI lower`), unname(exp(ci[-1, 1]))); expect_equal(unname(r$main$`CI upper`), unname(exp(ci[-1, 2])))
  expect_equal(r$p, pchisq(fit$null.deviance - fit$deviance, 6, lower.tail = FALSE))
  expect_equal(r$effect$value, as.numeric(pROC::auc(pROC::roc(fit$y, fitted(fit), quiet = TRUE, direction = "<"))))
  expect_equal(r$extra$event, "Yes")
  expect_equal(r$checks$status[r$checks$check == "Events per parameter"], "warn")     # 59 events / 6 = 9.8
  expect_equal(advise(bl, "regression_multi")$test, "logistic"); expect_equal(advise(bw, "regression_multi")$test, "multi_linreg")
})

test_that("missing values, reference levels, separation and repeated IDs", {
  m <- bw; m$data$`Weight (lb)`[1:5] <- NA
  r <- run_analysis(m, "multi_linreg")
  expect_equal(r$extra$frame$n_used, 184); expect_match(paste(r$summary, collapse = " "), "5 left out")
  rr <- bw; rr$reference$Race <- "Black"
  expect_setequal(grep("^Race", run_analysis(rr, "multi_linreg")$main$Term, value = TRUE), c("Race: White vs Black", "Race: Other vs Black"))
  sep <- list(type = "dataset", paired = FALSE, data = data.frame(y = rep(c("A", "B"), each = 10), x = c(1:10, 11:20), z = rnorm(20)),
              roles = list(outcome = "y", predictors = c("x", "z")), types = list(y = "binary", x = "number", z = "number"))
  rs <- suppressWarnings(run_analysis(sep, "logistic"))
  expect_equal(rs$checks$status[rs$checks$check == "Separation"], "bad")
  rep_id <- bw; rep_id$data$Mother <- rep(1:63, each = 3)[1:189]; rep_id$roles$id <- "Mother"
  expect_equal(advise(rep_id, "regression_multi")$checks$status[1], "bad")
  # >10% missing triggers warn on Missing values and logistic summary notes apparent AUC
  m15 <- bw; m15$data$`Weight (lb)`[1:25] <- NA
  r15 <- run_analysis(m15, "multi_linreg")
  expect_equal(r15$checks$status[r15$checks$check == "Missing values"], "warn")
  rl <- run_analysis(bl, "logistic")
  expect_match(paste(rl$summary, collapse = " "), "apparent")
})

test_that("graphs build", {
  r <- run_analysis(bw, "multi_linreg"); rl <- run_analysis(bl, "logistic")
  for (p in list(build_plot(bw, list(graph_type = "forest"), r), build_plot(bl, list(graph_type = "forest"), rl),
                 build_plot(bl, list(graph_type = "pred_prob"), rl)))
    expect_s3_class(ggplot2::ggplot_build(p), "ggplot_built")
  expect_s3_class(build_plot(bw, list(graph_type = "reg_diag"), r), "patchwork")
  expect_error(build_plot(bl, list(graph_type = "reg_diag"), rl), "linear regression")
})

test_that("the data assistant builds regression tables that run", {
  d <- bw$data; p <- profile_dataset(d)
  roles <- list(outcome = "Low birth weight", predictors = c("Age (years)", "Smoker", "Race"))
  rec <- recommend_dataset(d, p, roles)
  expect_equal(rec$key, "logistic_regression"); expect_true(rec$ready)
  tb <- build_from_dataset(d, p, roles, rec)
  expect_equal(tb$type, "dataset"); expect_equal(tb$reference$Smoker, "No")
  r <- run_analysis(tb, rec$test); expect_equal(r$test, "logistic"); expect_equal(r$extra$event, "Yes")
  rec2 <- recommend_dataset(d, p, list(outcome = "Birth weight (g)", predictors = c("Age (years)", "Smoker")))
  expect_equal(rec2$key, "linear_regression"); expect_equal(run_analysis(build_from_dataset(d, p, list(outcome = "Birth weight (g)", predictors = c("Age (years)", "Smoker")), rec2), rec2$test)$test, "multi_linreg")
})

test_that("regression analysis records reproduce exactly", {
  old <- Sys.getenv("R_LIBS"); Sys.setenv(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)); on.exit(Sys.setenv(R_LIBS = old))
  for (x in list(list(bw, "multi_linreg"), list(bl, "logistic"))) {
    r <- run_analysis(x[[1]], x[[2]], list(alpha = 0.05))
    rec <- analysis_record(x[[1]], x[[2]], list(alpha = 0.05), r, advise(x[[1]], "regression_multi"))
    dir <- tempfile("pwreg"); dir.create(dir); f <- file.path(dir, "s.R"); writeLines(rec$script, f)
    out <- system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", shQuote(f)), stdout = TRUE, stderr = TRUE, env = pw_rscript_env())
    num <- function(k) as.numeric(sub(".*=", "", grep(paste0("^", k, "="), out, value = TRUE)))
    expect_identical(num("PLOTWISE_P"), r$p, label = x[[2]])
    expect_equal(num("PLOTWISE_EFFECT"), record_effect(r), tolerance = 1e-12, label = x[[2]])
  }
})
