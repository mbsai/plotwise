for (f in list.files(file.path("..", "..", "R"), full.names = TRUE)) source(f)

# The fresh R process must see the same package libraries as this one (CI uses a private library)
old_libs <- Sys.getenv("R_LIBS"); Sys.setenv(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
withr_restore <- function() Sys.setenv(R_LIBS = old_libs)

# Run an exported script in a fresh R process and read back the numbers it prints
run_script <- function(rec) {
  dir <- tempfile("pwrec"); dir.create(dir)
  f <- file.path(dir, "plotwise_analysis.R"); writeLines(rec$script, f)
  out <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", shQuote(f)), stdout = TRUE, stderr = TRUE, env = pw_rscript_env()))
  st <- attr(out, "status")
  if (!is.null(st) && st != 0) stop(paste(c("Script failed:", utils::tail(out, 15)), collapse = "\n"))
  num <- function(key) { l <- grep(paste0("^", key, "="), out, value = TRUE); v <- sub(".*=", "", l); if (v %in% c("NA", "nan", "-nan")) NA_real_ else as.numeric(v) }
  list(p = num("PLOTWISE_P"), effect = num("PLOTWISE_EFFECT"), out = out)
}

check_reproduces <- function(tbl, test, opts = list(), label = test) {
  opts <- utils::modifyList(list(alpha = 0.05), opts)
  res <- run_analysis(tbl, test, opts)
  rec <- analysis_record(tbl, test, opts, res, advice = tryCatch(advise(tbl, goal_for_test(test)), error = function(e) NULL))
  got <- run_script(rec)
  if (is.na(res$p)) expect_true(is.na(got$p), label = paste(label, "p is NA"))
  else expect_identical(got$p, res$p, label = paste(label, "p value"))
  eff <- record_effect(res)
  if (!is.na(eff)) expect_equal(got$effect, eff, tolerance = 1e-12, label = paste(label, "effect size"))
  invisible(list(res = res, rec = rec, got = got))
}

pg <- example_table("plantgrowth"); pg2 <- pg; pg2$data <- pg2$data[1:2]
sl <- example_table("sleep")

test_that("column tests: the exported script reproduces p and effect size exactly", {
  for (t in c("welch_t", "student_t", "mann_whitney")) check_reproduces(pg2, t)
  for (t in c("paired_t", "wilcoxon_paired")) check_reproduces(sl, t)
  for (t in c("anova", "welch_anova", "kruskal", "describe")) check_reproduces(pg, t)
  check_reproduces(pg, "one_sample_t", list(mu = 5)); check_reproduces(pg, "one_sample_wilcox", list(mu = 5))
  cg <- example_table("chick_growth"); for (t in c("rm_anova", "friedman")) check_reproduces(cg, t)
  check_reproduces(example_table("pima"), "roc")
  check_reproduces(pg2, "boot_diff", list(boot_R = 300, seed = 11, boot_stat = "mean"))
})

test_that("nested data: unit means, paired routing, mixed model and override reproduce exactly", {
  ox <- example_table("oxide")
  check_reproduces(ox, "welch_t"); check_reproduces(ox, "mann_whitney")
  r <- check_reproduces(ox, "mixed_model")
  expect_match(r$rec$script, "nlme::lme"); expect_match(r$rec$methods, "random intercept per lot")
  check_reproduces(sample_table("nested"), "anova"); check_reproduces(sample_table("nested"), "mixed_model")
  set.seed(5)
  cr <- list(type = "nested", paired = FALSE, design = list(value = "subsample", unit_name = "donor", sub_name = "well", declared = TRUE),
             data = data.frame(Group = rep(c("Before", "After"), each = 24), Unit = rep(rep(sprintf("D%d", 1:6), each = 4), 2),
                               Value = round(rnorm(48, rep(c(10, 11.5), each = 24) + rep(rnorm(6), each = 4), 0.8), 2)))
  rp <- check_reproduces(cr, "welch_t")
  expect_equal(rp$res$test, "paired_t"); expect_match(rp$rec$script, "pair by unit")
  ov <- check_reproduces(ox, "welch_t", list(level = "subsample", override_reason = "Reproducing a published analysis"))
  expect_match(ov$rec$script, "OVERRIDE recorded by the user")
  expect_true(any(ov$rec$trail$Step == "OVERRIDE"))
})

test_that("XY, contingency, two-way, survival, PCA, bootstrap and dose-response reproduce", {
  tr <- example_table("trees")
  for (t in c("pearson", "spearman", "linreg")) check_reproduces(tr, t)
  check_reproduces(tr, "boot_cor", list(boot_R = 300, seed = 3))
  bw <- example_table("birthwt"); for (t in c("chisq", "fisher")) check_reproduces(bw, t)
  tg <- example_table("toothgrowth"); for (t in c("twoway_anova", "twoway_log")) check_reproduces(tg, t)
  am <- example_table("aml"); for (t in c("km_logrank", "km_gehan", "reverse_km")) check_reproduces(am, t)
  check_reproduces(example_table("iris"), "pca")
  pu <- example_table("puromycin")
  check_reproduces(pu, "dose_response", list(x_scale = "conc", fix_bottom = 0, fix_top = NA))
})

test_that("rule trail, versions and the SAMPL methods paragraph", {
  res <- run_analysis(pg2, "welch_t"); adv <- advise(pg2, "compare")
  rec <- analysis_record(pg2, "welch_t", list(alpha = 0.05), res, adv)
  expect_true(all(c("Table type", "Experimental design", "Recommended by the advisor", "Advisor rule", "Test run", "Significance level") %in% rec$trail$Step))
  expect_true(any(grepl("^Check: Independence", rec$trail$Step)))
  expect_equal(rec$versions$Software[1:2], c("Plotwise", "R"))
  m <- rec$methods
  for (item in c("two-sided", "significance level of 0.05", "experimental unit was the plant", "Cohen's d", "95% CI", "Plotwise", "R ")) expect_match(m, item, fixed = TRUE)
  other <- analysis_record(pg2, "mann_whitney", list(), run_analysis(pg2, "mann_whitney"), adv)
  expect_true(any(other$trail$Step == "Test chosen by the user"))
  txt <- record_text(rec); expect_match(txt, "RULE TRAIL"); expect_match(txt, "METHODS")
  nr <- analysis_record(example_table("oxide"), "welch_t", list(), run_analysis(example_table("oxide"), "welch_t"), advise(example_table("oxide"), "compare"))
  expect_match(nr$methods, "n refers to lots", fixed = TRUE)
  expect_match(nr$results, "Source 1: n = 4 lots, 36 readings", fixed = TRUE)
  expect_false(grepl("p = 0|95% CI -", nr$methods))   # observed numbers stay out of Methods
  expect_true(any(nr$trail$Step == "Analysis level"))
  # exact CSV round trip, including values that need 17 digits
  d <- data.frame(x = c(0.1, 1/3, 2), g = c("a", "b", "c"))
  back <- utils::read.csv(text = exact_csv(d))
  expect_identical(back$x, d$x)
})

test_that("extended general analyses reproduce p and effect size in standalone R scripts", {
  check_reproduces(pg, "anova_dunnett", list(control_group = "Control"))
  check_reproduces(pg, "anova_dunnett", list(control_group = "Treatment 1"), label = "dunnett custom ctrl")
  check_reproduces(sample_table("nested"), "anova_dunnett", label = "nested dunnett")
  check_reproduces(sl, "bland_altman")
  check_reproduces(sl, "icc", list(icc_model = "twoway_agree", icc_unit = "single"), label = "icc agree single")
  check_reproduces(sl, "icc", list(icc_model = "twoway_cons", icc_unit = "average"), label = "icc cons avg")
  check_reproduces(example_table("trees"), "kendall")

  cm <- example_table("chick_mixed")
  check_reproduces(cm, "twoway_rm", label = "twoway_rm complete GG")
  cm_inc <- cm; cm_inc$data <- cm_inc$data[-c(2, 11), , drop = FALSE]
  check_reproduces(cm_inc, "twoway_rm", label = "twoway_rm incomplete REML")

  bw <- example_table("birthwt")
  check_reproduces(bw, "mcnemar")
  check_reproduces(bw, "goodness_of_fit", list(gof_expected = "1, 3"), label = "gof binom")
  gof3 <- list(type = "contingency", data = data.frame(Row = "Observed", A = 45, B = 30, C = 25))
  check_reproduces(gof3, "goodness_of_fit", list(gof_expected = "2, 1, 1"), label = "gof chisq 3")
  gof_mc <- list(type = "contingency", data = data.frame(Row = "Observed", A = 6, B = 2, C = 1))
  check_reproduces(gof_mc, "goodness_of_fit", label = "gof monte carlo")
  check_reproduces(example_table("esoph_trend"), "cochran_armitage")
  check_reproduces(bw, "diag_2x2")
  check_reproduces(bw, "cohens_kappa", label = "kappa 2x2")
  k3 <- list(type = "contingency", data = data.frame(R1 = c("Low", "Med", "High"), Low = c(18, 3, 1), Med = c(2, 14, 4), High = c(0, 3, 15)))
  check_reproduces(k3, "cohens_kappa", list(kappa_weights = "quadratic"), label = "kappa quadratic")

  am <- example_table("aml")
  check_reproduces(am, "rmst", label = "rmst 2 group")
  am1 <- am; am1$data <- am1$data[, 1:2]
  check_reproduces(am1, "rmst", label = "rmst 1 group")
  rm3 <- list(type = "survival", data = data.frame(Time = c(2, 5, 7, 10, 12, 3, 6, 9, 14, 15, 8, 11, 16, 18, 20),
                                                   Event = c(1, 1, 0, 1, 1, 1, 0, 1, 1, 0, 0, 1, 1, 0, 1),
                                                   Group = rep(c("A", "B", "C"), each = 5)))
  check_reproduces(rm3, "rmst", label = "rmst 3 group")

  check_reproduces(example_table("iris"), "cronbach_alpha")
  check_reproduces(example_table("lung_cox"), "multi_cox")
  check_reproduces(example_table("quine_count"), "poisson_reg")
  check_reproduces(example_table("quine_count"), "negbin_reg")
  check_reproduces(example_table("housing_ord"), "ordinal_reg")
  br <- example_table("birthwt_reg"); br$roles$outcome <- "Low birth weight"
  check_reproduces(br, "roc_compare")
})

withr_restore()
