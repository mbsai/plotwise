for (f in list.files(file.path("..", "..", "R"), full.names = TRUE)) source(f)

test_that("anova_dunnett matches emmeans trt.vs.ctrl and advisor compare_control goal", {
  pg <- example_table("plantgrowth")
  expect_equal(advise(pg, "compare_control")$test, "anova_dunnett")
  r <- run_analysis(pg, "anova_dunnett", list(control_group = "Control"))
  l <- column_long(pg); l$group <- stats::relevel(l$group, ref = "Control")
  fit <- stats::aov(value ~ group, data = l)
  ref_ct <- summary(emmeans::contrast(emmeans::emmeans(fit, "group"), method = "trt.vs.ctrl", ref = 1), adjust = "mvt", infer = c(TRUE, TRUE))
  expect_equal(r$p, summary(fit)[[1]]$`Pr(>F)`[1])
  expect_equal(nrow(r$posthoc), 2L)
  expect_true(all(r$posthoc$group1 == "Control"))
  expect_equal(r$posthoc$`Mean diff`, ref_ct$estimate)
  expect_equal(r$posthoc$p_adj, ref_ct$p.value, tolerance = 1e-4)
  # exact Dunnett: multcomp::glht(mcp(group = "Dunnett")) gives 0.3226957 and 0.1534859, lower CL -1.0215476
  expect_equal(r$posthoc$p_adj, c(0.3226957, 0.1534859), tolerance = 1e-5)
  expect_equal(r$posthoc$`CI lower`[1], -1.0215476, tolerance = 1e-5)
  set.seed(3); u <- runif(1); set.seed(3); invisible(run_analysis(pg, "anova_dunnett", list(control_group = "Control")))
  expect_identical(runif(1), u)   # the user's random-number stream is left untouched
  # custom control group switches reference cleanly
  r_t1 <- run_analysis(pg, "anova_dunnett", list(control_group = "Treatment 1"))
  expect_true(all(r_t1$posthoc$group1 == "Treatment 1"))
  expect_setequal(r_t1$posthoc$group2, c("Control", "Treatment 2"))
})

test_that("bland_altman matches bias, 1.96 SD limits, Bland-Altman 1999 SE, and plots", {
  sl <- example_table("sleep")
  expect_equal(advise(sl, "agreement")$test, "bland_altman")
  expect_error(advise(example_table("plantgrowth"), "agreement"), "exactly two columns")
  r <- run_analysis(sl, "bland_altman")
  d <- sl$data[[2]] - sl$data[[1]]; m <- (sl$data[[1]] + sl$data[[2]]) / 2; n <- length(d)
  z <- stats::qnorm(0.975); tq <- stats::qt(0.975, n - 1); sdd <- stats::sd(d)
  expect_equal(r$main$Estimate[1], mean(d))
  expect_equal(r$main$Estimate[2], mean(d) - z * sdd)
  expect_equal(r$main$Estimate[3], mean(d) + z * sdd)
  expect_equal(r$main$Estimate[5], unname(stats::coef(stats::lm(d ~ m))[2]))
  se_loa <- sdd * sqrt(1 / n + z^2 / (2 * (n - 1)))
  expect_equal(c(r$main$`CI lower`[2], r$main$`CI upper`[2]), mean(d) - z * sdd + c(-1, 1) * tq * se_loa)
  expect_equal(r$p, stats::t.test(d, mu = 0)$p.value)
  p <- build_plot(sl, list(graph_type = "bland_altman"), r)
  expect_s3_class(p, "ggplot")
})

test_that("icc matches independent two-way and one-way aov() MS formulas across all 6 forms", {
  mat <- matrix(c(
    9, 2, 5, 8,
    6, 1, 3, 2,
    8, 4, 6, 8,
    7, 1, 2, 6,
    10, 5, 6, 9,
    6, 2, 4, 7
  ), ncol = 4, byrow = TRUE)
  n <- nrow(mat); k <- ncol(mat)
  df_long <- data.frame(subj = factor(rep(seq_len(n), times = k)), rater = factor(rep(seq_len(k), each = n)), y = as.vector(mat))
  sm2 <- summary(stats::aov(y ~ subj + rater, data = df_long))[[1]]
  sm1 <- summary(stats::aov(y ~ subj, data = df_long))[[1]]
  bms <- sm2["subj", "Mean Sq"]; jms <- sm2["rater", "Mean Sq"]; ems <- sm2["Residuals", "Mean Sq"]
  wms <- sm1["Residuals", "Mean Sq"]

  tb <- list(type = "column", paired = TRUE, data = as.data.frame(mat))
  names(tb$data) <- paste0("R", seq_len(k))
  expect_equal(advise(tb, "icc")$test, "icc")

  expect_equal(run_analysis(tb, "icc", list(icc_model = "oneway", icc_unit = "single"))$main$ICC, (bms - wms) / (bms + (k - 1) * wms))
  expect_equal(run_analysis(tb, "icc", list(icc_model = "oneway", icc_unit = "average"))$main$ICC, (bms - wms) / bms)
  expect_equal(run_analysis(tb, "icc", list(icc_model = "twoway_cons", icc_unit = "single"))$main$ICC, (bms - ems) / (bms + (k - 1) * ems))
  expect_equal(run_analysis(tb, "icc", list(icc_model = "twoway_cons", icc_unit = "average"))$main$ICC, (bms - ems) / bms)
  r_a1 <- run_analysis(tb, "icc", list(icc_model = "twoway_agree", icc_unit = "single"))
  expect_equal(r_a1$main$ICC, (bms - ems) / (bms + (k - 1) * ems + (k / n) * (jms - ems)))
  r_ak <- run_analysis(tb, "icc", list(icc_model = "twoway_agree", icc_unit = "average"))
  expect_equal(r_ak$main$ICC, (bms - ems) / (bms + (jms - ems) / n))
  expect_equal(nrow(r_a1$extra$tables$`All ICC forms`), 6L)
})

test_that("kendall tau_b matches cor.test and triggers on small/tied non-normal XY data", {
  tr <- example_table("trees")
  r <- run_analysis(tr, "kendall")
  ref <- suppressWarnings(stats::cor.test(tr$data[[1]], tr$data[[2]], method = "kendall", exact = FALSE))
  expect_equal(r$main$tau[1], unname(ref$estimate))
  expect_equal(r$p, ref$p.value)
  small_tied <- list(type = "xy", paired = FALSE, data = data.frame(
    Score = c(1, 1, 1, 2, 2, 3, 3, 4, 4, 10),
    Biomarker = c(2, 2, 2, 3, 5, 4, 6, 8, 9, 45)
  ))
  expect_equal(advise(small_tied, "correlation")$test, "kendall")
})

test_that("twoway_rm handles complete GG and incomplete REML and builds rm_spaghetti", {
  cm <- example_table("chick_mixed")
  expect_equal(advise(cm, "twoway")$test, "twoway_rm")
  r <- run_analysis(cm, "twoway_rm")
  expect_equal(r$extra$engine, "gg_anova")
  l <- grouped_long(cm)
  dat <- data.frame(subject = factor(l$subject), A = factor(l$A), B = factor(l$B), value = l$value)
  ref_at <- rstatix::get_anova_table(rstatix::anova_test(dat, dv = value, wid = subject, between = A, within = B), correction = "GG")
  expect_equal(r$main$F, ref_at$F)
  expect_equal(r$main$`p value`, ref_at$p)

  p <- expect_no_warning(build_plot(cm, list(graph_type = "rm_spaghetti"), r))
  expect_s3_class(p, "ggplot")
  # mixed design (A = between, B = within): B on X axis, A mapped to colour
  expect_equal(p$labels$x, "Age")
  expect_equal(p$labels$colour, "Diet")

  # Incomplete subject (drop rows -> REML mixed model via nlme::lme)
  cm_inc <- cm; cm_inc$data <- cm_inc$data[-c(2, 11), , drop = FALSE]
  r_inc <- run_analysis(cm_inc, "twoway_rm")
  expect_equal(r_inc$extra$engine, "lme_rm")
  l_inc <- grouped_long(cm_inc)
  ref_lme <- nlme::lme(value ~ A * B, random = ~ 1 | subject, data = l_inc, method = "REML", contrasts = list(A = "contr.sum", B = "contr.sum"))
  ref_av <- nlme::anova.lme(ref_lme, type = "marginal")
  expect_equal(r_inc$main$F, ref_av[c("A", "B", "A:B"), "F-value"])
  expect_equal(r_inc$main$`p value`, ref_av[c("A", "B", "A:B"), "p-value"])
})

test_that("mcnemar, goodness_of_fit, cochran_armitage, diag_2x2 and cohens_kappa match formulas", {
  # McNemar
  mc_tb <- list(type = "contingency", data = data.frame(Before = c("Pos", "Neg"), `After Pos` = c(25, 4), `After Neg` = c(18, 53), check.names = FALSE))
  expect_equal(advise(mc_tb, "paired_cat")$test, "mcnemar")
  rmc <- run_analysis(mc_tb, "mcnemar")
  ref_mc <- stats::mcnemar.test(contingency_matrix(mc_tb), correct = FALSE)
  expect_equal(rmc$main$`Asymptotic χ²`, unname(ref_mc$statistic))
  expect_equal(rmc$main$`Asymptotic p`, ref_mc$p.value)
  expect_equal(rmc$main$`Matched odds ratio`, 18 / 4)
  expect_equal(rmc$p, 2 * stats::pbinom(4, 22, 0.5) - stats::dbinom(4, 22, 0.5))

  # Goodness of fit: 1x2 exact binomial + 1x3 custom ratios + validation allows 1 row
  gof2 <- list(type = "contingency", data = data.frame(Group = "F2", Dominant = 78, Recessive = 22))
  expect_length(validate_table(gof2), 0)
  expect_equal(advise(gof2, "association")$test, "goodness_of_fit")
  rg2 <- run_analysis(gof2, "goodness_of_fit", list(gof_expected = "3, 1"))
  expect_equal(rg2$p, stats::binom.test(78, 100, p = 0.75)$p.value)

  gof3 <- list(type = "contingency", data = data.frame(Group = "Pheno", A = 45, B = 30, C = 25))
  rg3 <- run_analysis(gof3, "goodness_of_fit", list(gof_expected = "2, 1, 1"))
  ref_g3 <- suppressWarnings(stats::chisq.test(c(45, 30, 25), p = c(0.5, 0.25, 0.25)))
  expect_equal(rg3$main$`Chi-square`, unname(ref_g3$statistic))
  expect_equal(rg3$p, ref_g3$p.value)

  # Cochran-Armitage trend
  et <- example_table("esoph_trend")
  expect_equal(advise(et, "trend")$test, "cochran_armitage")
  ret <- run_analysis(et, "cochran_armitage")
  m_et <- contingency_matrix(et)
  ref_pt <- stats::prop.trend.test(m_et[, 1], rowSums(m_et), score = seq_len(nrow(m_et)))
  expect_equal(ret$main$`Trend χ²`, unname(ref_pt$statistic))
  expect_equal(ret$p, ref_pt$p.value)
  expect_s3_class(build_plot(et, list(graph_type = "prop_ci"), ret), "ggplot")

  # 2x2 diagnostic accuracy
  dg <- list(type = "contingency", data = data.frame(Test = c("Test+", "Test-"), `Ref+` = c(45, 5), `Ref-` = c(10, 90), check.names = FALSE))
  expect_equal(advise(dg, "diagnostic_2x2")$test, "diag_2x2")
  rdg <- run_analysis(dg, "diag_2x2")
  expect_equal(rdg$main$Estimate[1], 100 * 45 / 50)
  expect_equal(rdg$main$Estimate[2], 100 * 90 / 100)
  expect_equal(rdg$main$Estimate[3], 100 * 45 / 55)
  expect_equal(rdg$main$Estimate[4], 100 * 90 / 95)
  expect_equal(rdg$main$Estimate[9], 45 / 50 + 90 / 100 - 1)

  # Cohen's kappa + explicit scalar verification of Fleiss-Cohen-Everitt (1969) (1-pe)^4 denominator
  m3 <- matrix(c(18, 3, 1, 2, 14, 4, 0, 3, 15), nrow = 3, byrow = TRUE,
               dimnames = list(c("Low", "Med", "High"), c("Low", "Med", "High")))
  ktb <- list(type = "contingency", data = cbind(Rater1 = rownames(m3), as.data.frame(m3)))
  expect_equal(advise(ktb, "agreement_cat")$test, "cohens_kappa")
  rkp <- run_analysis(ktb, "cohens_kappa", list(kappa_weights = "quadratic"))
  N <- sum(m3); P <- m3 / N; r <- rowSums(P); cs <- colSums(P)
  W <- matrix(0, 3, 3)
  for (i in 1:3) for (j in 1:3) W[i, j] <- 1 - ((i - j)^2) / 4
  po <- sum(W * P); pe <- sum(W * outer(r, cs))
  wb_r <- as.numeric(W %*% cs); wb_c <- as.numeric(t(W) %*% r)
  s1 <- 0
  for (i in 1:3) for (j in 1:3) s1 <- s1 + P[i, j] * (W[i, j] * (1 - pe) - (wb_r[i] + wb_c[j]) * (1 - po))^2
  ref_se <- sqrt((s1 - (po * pe - 2 * pe + po)^2) / (N * (1 - pe)^4))
  expect_equal(rkp$main$`Cohen's κ`, (po - pe) / (1 - pe))
  expect_equal(rkp$main$`SE (for CI)`, ref_se)
})

test_that("rmst and cronbach_alpha match survival::survfit rmean and Feldt CI", {
  am <- example_table("aml"); l <- survival_long(am)
  expect_equal(advise(am, "rmst")$test, "rmst")
  rr <- run_analysis(am, "rmst", list(rmst_tau = 40))
  tab <- summary(survival::survfit(survival::Surv(time, event) ~ group, data = l), rmean = 40)$table
  rm <- unname(tab[, "rmean"]); se <- unname(tab[, "se(rmean)"])
  expect_equal(rr$descriptives$RMST, rm)
  expect_equal(rr$main$`RMST difference`, rm[2] - rm[1])
  expect_equal(rr$p, 2 * stats::pnorm(-abs((rm[2] - rm[1]) / sqrt(sum(se^2)))))
  expect_s3_class(build_plot(am, list(graph_type = "rmst"), rr), "ggplot")

  ir <- example_table("iris")
  expect_equal(advise(ir, "cronbach_alpha")$test, "cronbach_alpha")
  ra <- run_analysis(ir, "cronbach_alpha")
  X <- as.matrix(datasets::iris[, 1:4]); S <- stats::cov(X); k <- 4; n <- nrow(X)
  a_raw <- (k / (k - 1)) * (1 - sum(diag(S)) / sum(S))
  expect_equal(ra$main$`Cronbach's α`, a_raw)
  expect_equal(ra$main$`CI lower`, 1 - (1 - a_raw) * stats::qf(0.975, n - 1, (n - 1) * (k - 1)))
})

test_that("multi_cox, poisson_reg, negbin_reg, ordinal_reg and roc_compare match CRAN references", {
  lg <- example_table("lung_cox")
  expect_equal(advise(lg, "regression_multi")$test, "multi_cox")
  rcox <- run_analysis(lg, "multi_cox")
  cf <- cox_frame(lg); ref_c <- survival::coxph(cf$formula, data = cf$data)
  expect_equal(rcox$main$`Hazard ratio`, unname(summary(ref_c)$conf.int[, 1]))
  expect_equal(rcox$p, unname(summary(ref_c)$logtest["pvalue"]))
  expect_s3_class(build_plot(lg, list(graph_type = "forest"), rcox), "ggplot")

  qc <- example_table("quine_count")
  expect_equal(advise(qc, "regression_multi")$test, "negbin_reg")
  rp <- run_analysis(qc, "poisson_reg")
  expect_true(rp$extra$overdisp$overdispersed)
  expect_equal(rp$checks$status[rp$checks$check == "Overdispersion"], "bad")
  rf <- regression_frame(qc, "linear")
  f0_p <- stats::glm(stats::reformulate("1", response = sprintf("`%s`", rf$y)), data = rf$data, family = stats::poisson())
  f1_p <- stats::glm(rf$formula, data = rf$data, family = stats::poisson())
  expect_equal(rp$effect$value, 1 - as.numeric(stats::logLik(f1_p)) / as.numeric(stats::logLik(f0_p)))
  rnb <- run_analysis(qc, "negbin_reg")
  ref_nb <- MASS::glm.nb(rf$formula, data = rf$data)
  expect_equal(rnb$main$`Incidence rate ratio`, unname(exp(stats::coef(ref_nb)[-1])))

  ho <- example_table("housing_ord")
  expect_equal(advise(ho, "regression_multi")$test, "ordinal_reg")
  rord <- run_analysis(ho, "ordinal_reg")
  orf <- ordinal_frame(ho); ref_polr <- MASS::polr(orf$formula, data = orf$data, Hess = TRUE, method = "logistic")
  expect_equal(rord$main$`Odds ratio`, unname(exp(stats::coef(ref_polr))))
  expect_s3_class(build_plot(ho, list(graph_type = "forest"), rord), "ggplot")

  br <- example_table("birthwt_reg"); br$roles$outcome <- "Low birth weight"
  expect_equal(advise(br, "roc_compare")$test, "roc_compare")
  rrc <- run_analysis(br, "roc_compare", list(roc_vars = c("Age (years)", "Weight (lb)")))
  yb <- as.integer(br$data$`Low birth weight` == "Yes")
  r1 <- pROC::roc(yb, br$data$`Age (years)`, direction = "auto", quiet = TRUE)
  r2 <- pROC::roc(yb, br$data$`Weight (lb)`, direction = "auto", quiet = TRUE)
  dt <- pROC::roc.test(r2, r1, method = "delong", paired = TRUE)
  expect_equal(rrc$p, dt$p.value)
  expect_equal(rrc$main$`AUC difference (2 − 1)`, as.numeric(pROC::auc(r2)) - as.numeric(pROC::auc(r1)))
  expect_s3_class(build_plot(br, list(graph_type = "roc_compare"), rrc), "ggplot")
})

test_that("Part 2: combo_parts and combo_why_ui explain combinations visibly and adapt to data", {
  singles <- c("describe", "one_sample_t", "one_sample_wilcox", "welch_t", "student_t",
               "mann_whitney", "paired_t", "wilcoxon_paired", "pearson", "spearman",
               "kendall", "linreg", "reverse_km", "pca")
  for (s in singles) expect_null(combo_parts(s))

  # Conditional cases adapt cleanly
  am1 <- example_table("aml"); am1$data <- am1$data[, 1:2]
  expect_null(combo_parts("km_logrank", am1))
  expect_null(combo_parts("rmst", am1))
  expect_equal(length(combo_parts("rmst", example_table("aml"))$parts), 2L)
  expect_equal(length(combo_parts("km_logrank", example_table("aml"))$parts), 3L)

  c3 <- list(type = "contingency", data = data.frame(G = c("A", "B", "C"), X1 = c(10, 20, 30), X2 = c(20, 10, 15)))
  expect_null(combo_parts("chisq", c3))
  expect_equal(length(combo_parts("chisq", example_table("birthwt"))$parts), 2L)

  expect_equal(length(combo_parts("goodness_of_fit", example_table("birthwt"))$parts), 2L)
  expect_equal(length(combo_parts("cohens_kappa", example_table("birthwt"))$parts), 2L)
  k3 <- list(type = "contingency", data = data.frame(R1 = c("Low", "Med", "High"), Low = c(5, 1, 0), Med = c(1, 5, 1), High = c(0, 1, 5)))
  expect_equal(length(combo_parts("cohens_kappa", k3)$parts), 3L)

  expect_equal(length(combo_parts("mixed_model", example_table("oxide"))$parts), 2L)
  expect_equal(length(combo_parts("mixed_model", sample_table("nested"))$parts), 3L)

  cm <- example_table("chick_mixed"); cm_inc <- cm; cm_inc$data <- cm_inc$data[-2, , drop = FALSE]
  expect_match(combo_parts("twoway_rm", cm)$title, "GG")
  expect_match(combo_parts("twoway_rm", cm_inc)$title, "REML")

  dr_one <- list(type = "xy", replicates = TRUE, data = data.frame(X = c(1, 2, 4, 8, 16, 32), Y1 = 1:6, Y2 = 2:7))
  expect_equal(length(combo_parts("dose_response", dr_one)$parts), 2L)
  expect_equal(length(combo_parts("dose_response", example_table("puromycin"))$parts), 3L)

  # Every bundled test renders valid HTML with pw-combo-why class
  for (t in names(TESTS)) {
    cp <- combo_parts(t)
    ui <- combo_why_ui(t)
    if (is.null(cp)) {
      expect_null(ui)
    } else {
      expect_true(length(cp$parts) >= 2 && nzchar(cp$why_together), label = t)
      expect_match(as.character(ui), "pw-combo-why", fixed = TRUE, label = t)
    }
  }
})

test_that("kappa shows both SEs; volcano shows geometric means that match the fold change", {
  r <- run_analysis(example_table("birthwt"), "cohens_kappa")
  expect_true(all(c("SE (for CI)", "SE under H0 (for z)") %in% names(r$main)))
  expect_equal(r$main$z, r$main$`Cohen's κ` / r$main$`SE under H0 (for z)`)
  expect_equal(r$main$`CI upper` - r$main$`Cohen's κ`, qnorm(0.975) * r$main$`SE (for CI)`)
  v <- run_analysis(example_table("metabolites"), "volcano", list(alpha = 0.05))$main
  gm <- grep("^Geometric mean", names(v), value = TRUE)
  expect_length(gm, 2)
  expect_equal(v$`Fold change`, v[[gm[2]]] / v[[gm[1]]])
})
