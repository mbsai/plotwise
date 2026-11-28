for (f in list.files(file.path("..", "..", "R"), full.names = TRUE)) source(f)
ex <- function(m) ADV_METHODS[[m]]$example()
# Each advanced analysis is checked against an established R implementation. Reference packages
# that Plotwise does not need at run time are skipped when not installed (see tools/audit/README.md).

test_that("every advanced method runs on its example and returns the standard result", {
  slow <- c("joint_model")
  fast <- list(pred_model = list(B = 10), auc_t = list(B = 10), plsda = list(nperm = 5, reps = 2), oplsda = list(nperm = 5), mediation = list(B = 100))
  for (m in setdiff(names(ADV_METHODS), c(slow, names(Filter(function(x) !is.null(x$workspace), ADV_METHODS))))) {
    if (length(adv_missing_pkgs(m)) && m %in% c("gee", "limma_de", "rnaseq_de", "random_forest", "mi_regression")) next
    e <- ADV_METHODS[[m]]$example
    r <- if (is.null(e)) run_adv(m, NULL) else { x <- e(); suppressWarnings(run_adv(m, x$data, x$roles, utils::modifyList(x$opts %||% list(), fast[[m]] %||% list()))) }
    expect_true(is.character(r$summary) && length(r$summary) >= 1, info = m)
    expect_true(length(r$tables) >= 1, info = m)
    expect_true(nzchar(r$methods), info = m)
    expect_true(all(r$refs %in% names(REFS)), info = paste(m, paste(setdiff(r$refs, names(REFS)), collapse = ",")))
    allowed <- c(ADV_REFS_ALL, ANIMAL_REFS_ALL)
    expect_true(all(r$refs %in% allowed), info = paste(m, "not in ADV_REFS_ALL / ANIMAL_REFS_ALL:", paste(setdiff(r$refs, allowed), collapse = ",")))
    for (p in r$plots) expect_s3_class(p, "ggplot")
  }
  expect_error(run_adv("td_cox", td_example(), list(id = "id")), "Choose the column")
})

test_that("prediction model: apparent and optimism-corrected performance agree with rms", {
  skip_if_not_installed("rms")
  d <- MASS::birthwt; preds <- c("age", "lwt", "smoke", "ht", "ui")
  r <- run_adv("pred_model", d, list(outcome = "low", predictors = preds), list(B = 300, seed = 1))
  pf <- r$tables$Performance
  lrm <- rms::lrm(low ~ age + lwt + smoke + ht + ui, data = d, x = TRUE, y = TRUE)
  expect_equal(pf$Apparent[pf$Measure == "C"], unname(lrm$stats["C"]), tolerance = 1e-6)
  expect_equal(pf$Apparent[pf$Measure == "Brier"], unname(lrm$stats["Brier"]), tolerance = 1e-6)
  expect_equal(pf$Apparent[pf$Measure == "Calibration slope"], 1, tolerance = 1e-8)
  v <- withr_seed <- NULL; set.seed(1); v <- rms::validate(lrm, B = 300)
  expect_equal(pf$`Optimism-corrected`[pf$Measure == "C"], 0.5 + v["Dxy", "index.corrected"] / 2, tolerance = 0.02)
  expect_equal(pf$`Optimism-corrected`[pf$Measure == "Calibration slope"], v["Slope", "index.corrected"], tolerance = 0.06)
  expect_equal(pf$`Optimism-corrected`[pf$Measure == "Brier"], v["B", "index.corrected"], tolerance = 0.02)
  # Cox: apparent C equals survival::concordance; corrected close to rms
  l <- pred_example(); rc <- run_adv("pred_model", l, list(time = "time", event = "status", predictors = c("age", "sex", "ph.ecog")), list(B = 200, seed = 2))
  cph <- rms::cph(survival::Surv(time, status) ~ age + sex + ph.ecog, data = l, x = TRUE, y = TRUE, surv = TRUE)
  set.seed(2); vc <- rms::validate(cph, B = 200)
  pc <- rc$tables$Performance
  expect_equal(pc$Apparent[pc$Measure == "C"], 0.5 + vc["Dxy", "index.orig"] / 2, tolerance = 1e-6)
  expect_equal(pc$`Optimism-corrected`[pc$Measure == "C"], 0.5 + vc["Dxy", "index.corrected"] / 2, tolerance = 0.015)
})

test_that("stepwise and lasso selection reproduce MASS::stepAIC and glmnet", {
  d <- MASS::birthwt; d$race <- factor(d$race); preds <- c("age", "lwt", "race", "smoke", "ptl", "ht", "ui", "ftv")
  r <- run_adv("pred_model", d, list(outcome = "low", predictors = preds), list(B = 0, selection = "backward_aic"))
  ref <- MASS::stepAIC(glm(low ~ age + lwt + race + smoke + ptl + ht + ui + ftv, binomial, d), trace = 0)
  expect_setequal(gsub("`", "", r$fit$terms), attr(terms(ref), "term.labels"))
  expect_equal(unname(r$tables$`Model coefficients`$Estimate), unname(coef(ref)), tolerance = 1e-8)
  expect_true("p (ignores selection)" %in% names(r$tables$`Model coefficients`))
  rl <- run_adv("pred_model", d, list(outcome = "low", predictors = preds), list(B = 0, selection = "lasso", lambda = "min", seed = 5))
  X <- model.matrix(~ age + lwt + race + smoke + ptl + ht + ui + ftv, d)[, -1]
  set.seed(5); cv <- glmnet::cv.glmnet(X, d$low, family = "binomial", alpha = 1, nfolds = 10)
  b <- as.matrix(coef(cv, s = "lambda.min")); b <- b[b[, 1] != 0, 1]
  tab <- rl$tables$`Model coefficients`
  expect_equal(unname(tab$Coefficient), unname(b), tolerance = 1e-8)
})

test_that("IPCW Brier score and Breslow risk agree with riskRegression", {
  skip_if_not_installed("riskRegression"); suppressPackageStartupMessages(library(survival))
  l <- na.omit(pred_example()[c("time", "status", "age", "ph.ecog")])
  fit <- survival::coxph(survival::Surv(time, status) ~ age + ph.ecog, data = l, x = TRUE)
  lp <- predict(fit, type = "lp", reference = "zero"); b <- breslow_H0(l$time, l$status, lp)
  risk <- 1 - exp(-H0_at(b, 365) * exp(lp))
  rr <- riskRegression::predictRisk(fit, newdata = l, times = 365)
  expect_equal(unname(risk), unname(rr[, 1]), tolerance = 1e-8)
  suppressPackageStartupMessages(library(prodlim)); sc <- riskRegression::Score(list(cox = fit), formula = Hist(time, status) ~ 1, data = l, times = 365, metrics = "brier", null.model = FALSE, cens.model = "km")
  expect_equal(brier_ipcw(l$time, l$status, risk, 365), sc$Brier$score$Brier[1], tolerance = 2e-3)   # reverse-KM tie rule differs slightly (prodlim)
})

test_that("Firth logistic regression matches logistf (estimates, profile CIs, p values)", {
  skip_if_not_installed("callr"); if (!callr::r(function() requireNamespace("logistf", quietly = TRUE), libpath = .libPaths())) skip("logistf not installed")
  x <- ex("firth")
  r <- run_adv("firth", x$data, x$roles)
  # logistf loads formula.tools, which changes how formulas behave for the rest of the session,
  # so the reference fit runs in a separate R process
  lf <- callr::r(function(d) { f <- logistf::logistf(response ~ dose + marker, data = d); list(coefficients = coef(f), ci.lower = f$ci.lower, ci.upper = f$ci.upper, prob = f$prob) },
                 args = list(d = x$data), libpath = .libPaths())
  t <- r$tables$`Odds ratios`
  expect_equal(unname(t$Estimate), unname(lf$coefficients), tolerance = 1e-6)
  expect_equal(unname(log(t$`CI lower`)), unname(lf$ci.lower), tolerance = 1e-4)
  expect_equal(unname(log(t$`CI upper`)), unname(lf$ci.upper), tolerance = 1e-4)
  expect_equal(unname(t$`p (penalised LR)`), unname(lf$prob), tolerance = 1e-5)
  # with complete separation, the estimate is finite
  sep <- data.frame(y = c(0, 0, 0, 0, 1, 1, 1, 1), x = 1:8)
  rs <- run_adv("firth", sep, list(outcome = "y", predictors = "x"))
  expect_true(all(is.finite(rs$tables[[1]]$Estimate)))
  expect_match(paste(rs$summary, collapse = " "), "separation")
})

test_that("decision curve net benefit matches dcurves", {
  skip_if_not_installed("dcurves")
  x <- ex("dca")
  r <- run_adv("dca", x$data, x$roles, list(thr_from = 0.05, thr_to = 0.5, thr_by = 0.05))
  ref <- dcurves::dca(cancer ~ risk_model + marker_risk, data = x$data, thresholds = seq(0.05, 0.5, 0.05))$dca
  for (m in c("risk_model", "marker_risk")) {
    a <- r$tables$`Net benefit`[[m]]; b <- ref$net_benefit[ref$variable == m]
    expect_equal(a, b, tolerance = 1e-8, info = m)
  }
  expect_equal(r$tables$`Net benefit`$`Treat all`, ref$net_benefit[ref$variable == "all"], tolerance = 1e-8)
})

test_that("NRI matches nricens; IDI and DeLong are reported", {
  skip_if_not_installed("nricens")
  x <- ex("nri_idi")
  r <- run_adv("nri_idi", x$data, x$roles)
  t <- r$tables$`Added value`
  f0 <- glm(cancer ~ age + famhistory, binomial, x$data); f1 <- glm(cancer ~ age + famhistory + marker, binomial, x$data)
  ref <- nricens::nribin(event = x$data$cancer, p.std = fitted(f0), p.new = fitted(f1), cut = c(0.1, 0.2), niter = 0, updown = "category", msg = FALSE)
  expect_equal(t$Estimate[t$Measure == "Categorical NRI (total)"], unname(ref$nri["NRI", "Estimate"]), tolerance = 1e-8)
  refc <- nricens::nribin(event = x$data$cancer, p.std = fitted(f0), p.new = fitted(f1), cut = 0, niter = 0, updown = "diff", msg = FALSE)
  expect_equal(t$Estimate[t$Measure == "Continuous NRI (total)"], unname(refc$nri["NRI", "Estimate"]), tolerance = 1e-8)
  ev <- x$data$cancer == 1
  expect_equal(t$Estimate[t$Measure == "IDI"], (mean(fitted(f1)[ev]) - mean(fitted(f0)[ev])) - (mean(fitted(f1)[!ev]) - mean(fitted(f0)[!ev])), tolerance = 1e-10)
})

test_that("Riley sample size matches pmsampsize", {
  skip_if_not_installed("pmsampsize")
  r <- run_adv("pred_samplesize", NULL, list(), list(outcome_type = "binary", parameters = 24, prevalence = 0.174, r2 = 0.288))
  ref <- pmsampsize::pmsampsize(type = "b", csrsquared = 0.288, parameters = 24, prevalence = 0.174)
  expect_equal(max(r$tables[[1]]$`Minimum n`), ref$sample_size)
  rs <- run_adv("pred_samplesize", NULL, list(), list(outcome_type = "survival", parameters = 25, rate = 0.065, mean_fu = 2.07, r2 = 0.051))
  refs <- pmsampsize::pmsampsize(type = "s", csrsquared = 0.051, parameters = 25, rate = 0.065, timepoint = 2, meanfup = 2.07)
  expect_equal(max(rs$tables[[1]]$`Minimum n`), refs$sample_size)
})

test_that("time-dependent Cox equals a direct tmerge + coxph analysis", {
  x <- ex("td_cox")
  r <- run_adv("td_cox", x$data, x$roles)
  p <- survival::pbcseq; base <- p[!duplicated(p$id), ]
  td <- survival::tmerge(base[c("id", "futime", "age", "trt")], base[c("id", "futime", "status")], id = id, death = event(futime, as.integer(status == 2)))
  td <- survival::tmerge(td, p, id = id, lb = tdc(day, log(bili)), alb = tdc(day, albumin))
  fit <- survival::coxph(survival::Surv(tstart, tstop, death) ~ lb + alb + age + factor(trt), data = td)
  expect_equal(unname(r$tables$`Hazard ratios`$Coefficient), unname(coef(fit)), tolerance = 1e-6)
  expect_equal(nrow(r$td_data), nrow(td))
})

test_that("landmark analysis excludes early events and resets the clock", {
  d <- data.frame(time = c(10, 50, 100, 150, 200, 300, 400, 120), status = c(1, 1, 1, 0, 1, 1, 0, 1), resp = c(NA, 20, 30, NA, 95, 60, NA, 200))
  r <- run_adv("landmark", d, list(time = "time", event = "status", exposure_time = "resp"), list(landmark = 90))
  g <- r$tables$`Groups at the landmark`
  expect_equal(sum(g$n), 6)                                    # two subjects with time < 90 excluded
  expect_equal(g$n[g$Group == "Exposed by landmark"], 2)      # resp 30 and 60 (95 and 200 are after the landmark)
  expect_match(r$summary[1], "2 subjects \\(2 events\\) before the landmark")
})

test_that("competing risks: CIF and Gray's test match cmprsk; Fine-Gray matches crr", {
  skip_if_not_installed("cmprsk")
  x <- ex("competing")
  r <- run_adv("competing", x$data, x$roles, list(times = "60, 120, 240"))
  ci <- cmprsk::cuminc(x$data$time, x$data$status, x$data$sex, cencode = 0)
  tp <- cmprsk::timepoints(ci, c(60, 120, 240))$est
  t <- r$tables$`Cumulative incidence`
  expect_equal(t$`Cumulative incidence`[t$Group == "Female"], unname(tp["Female 1", ]), tolerance = 1e-8)
  expect_equal(r$tables$`Gray's test`$p[1], unname(ci$Tests["1", "pv"]), tolerance = 1e-8)
  crr <- cmprsk::crr(x$data$time, x$data$status, cbind(male = as.integer(x$data$sex == "Male"), age = x$data$age), failcode = 1, cencode = 0)
  expect_equal(unname(r$tables$`Fine-Gray model`$Coefficient), unname(crr$coef), tolerance = 5e-3)   # finegray and crr weight ties slightly differently
})

test_that("time-dependent AUC matches timeROC (cumulative/dynamic, marginal KM weights)", {
  skip_if_not_installed("timeROC"); suppressPackageStartupMessages(library(survival))
  l <- na.omit(pred_example()[c("time", "status", "ph.karno")])
  # times chosen between observed times: timeROC counts cases as T < t (we follow Heagerty 2000: T <= t)
  r <- run_adv("auc_t", l, list(time = "time", event = "status", markers = "ph.karno"), list(times = "180.5, 365.5", direction = "lower", B = 0))
  ref <- timeROC::timeROC(l$time, l$status, -l$ph.karno, cause = 1, weighting = "marginal", times = c(180.5, 365.5), iid = FALSE)
  # small differences remain from the tie rule of the reverse Kaplan-Meier (prodlim vs survival)
  expect_equal(r$tables$`AUC(t)`$`AUC(t)`, unname(ref$AUC), tolerance = 2e-3)
})

test_that("longitudinal models agree with lme4, emmeans and geepack fits", {
  x <- ex("lmm_time")
  r <- run_adv("lmm_time", x$data, x$roles)
  ref <- lme4::lmer(Score ~ Treatment * factor(Visit, levels = sprintf("Week %d", c(0, 4, 8, 12))) + (1 | Subject), data = x$data, REML = TRUE)
  expect_equal(unname(r$tables$`Fixed effects`$Estimate), unname(lme4::fixef(ref)), tolerance = 1e-4)
  a <- ancova_example(); ra <- run_adv("ancova", a, list(outcome = "SBP_week12", baseline = "SBP_baseline", group = "Treatment"))
  fa <- lm(SBP_week12 ~ SBP_baseline + Treatment, a)
  expect_equal(abs(ra$tables$`Adjusted differences`$Difference), abs(unname(coef(fa)[3])), tolerance = 1e-8)
  skip_if_not_installed("geepack")
  g <- gee_example(); rg <- run_adv("gee", g, list(id = "id", outcome = "wheeze", predictors = c("age", "smoke")), list(family = "binomial", corstr = "exchangeable"))
  fg <- geepack::geeglm(wheeze ~ age + smoke, id = id, data = g[order(g$id), ], family = binomial, corstr = "exchangeable")
  expect_equal(unname(rg$tables[[1]]$Estimate), unname(coef(fg)), tolerance = 1e-6)
})

test_that("multiple imputation pools as mice does", {
  skip_if_not_installed("mice")
  x <- mi_example()
  r <- run_adv("mi_regression", x, list(outcome = "chl", predictors = c("age", "bmi", "hyp")), list(m = 5, seed = 123))
  dd <- x; dd$.y <- dd$chl; dd$chl <- NULL; dd <- dd[c(".y", "age", "bmi", "hyp")]; dd$age <- factor(dd$age); dd$hyp <- factor(dd$hyp)
  set.seed(123); imp <- mice::mice(dd, m = 5, maxit = 10, printFlag = FALSE)
  ref <- summary(mice::pool(with(imp, lm(.y ~ age + bmi + hyp))))
  expect_equal(unname(r$tables[[1]]$Estimate), unname(ref$estimate), tolerance = 1e-8)
})

test_that("IPTW: robust SE equals sandwich HC0; SMD formula", {
  skip_if_not_installed("sandwich")
  x <- iptw_example()
  r <- run_adv("iptw", x, list(treatment = "treat", confounders = c("age", "educ", "race", "married", "re74"), outcome = "re78"), list(stabilised = FALSE))
  ps <- fitted(glm(treat ~ age + educ + race + married + re74, binomial, x)); w <- ifelse(x$treat == 1, 1 / ps, 1 / (1 - ps))
  f <- glm(re78 ~ treat, data = transform(x, w = w), weights = w)
  se <- sqrt(sandwich::vcovHC(f, type = "HC0")["treat", "treat"])
  te <- r$tables$`Treatment effect`
  expect_equal(te$Estimate, unname(coef(f)["treat"]), tolerance = 1e-8)
  expect_equal((te$`CI upper` - te$Estimate) / qnorm(0.975), se, tolerance = 1e-8)
})

test_that("TOST matches TOSTER", {
  skip_if_not_installed("TOSTER")
  x <- tost_example()
  r <- run_adv("tost", x, list(value = "Value", group = "Method"), list(lower = -3, upper = 3, welch = TRUE))
  ref <- TOSTER::t_TOST(x = x$Value[x$Method == "Reference"], y = x$Value[x$Method == "New"], eqb = c(-3, 3), alpha = 0.05, var.equal = FALSE)
  expect_equal(sort(r$tables$`One-sided tests`$p), sort(ref$TOST$p.value[2:3]), tolerance = 1e-8)
})

test_that("meta-analysis matches metafor (REML, DL, FE; OR, SMD)", {
  skip_if_not_installed("metafor")
  x <- meta_example()
  for (meth in c("REML", "DL", "FE")) {
    r <- run_adv("meta_analysis", x, list(study = "Study", e1 = "tpos", n1 = "n_treated", e2 = "cpos", n2 = "n_control"), list(input = "or", method = meth))
    es <- metafor::escalc("OR", ai = tpos, n1i = n_treated, ci = cpos, n2i = n_control, data = x)
    ref <- metafor::rma(yi, vi, data = es, method = meth)
    expect_lt(abs(log(r$tables$Pooled$Estimate) - as.numeric(ref$b)), 1e-5)
    expect_lt(abs(r$tables$Heterogeneity[["tau\u00B2"]] - ref$tau2), 1e-5)   # near-zero tau2: metafor stops at a tiny positive value
    expect_lt(abs(r$tables$Heterogeneity[["I\u00B2 (%)"]] - ref$I2), 0.01)
    expect_equal(r$tables$Heterogeneity$Q, ref$QE, tolerance = 1e-8, info = meth)
  }
  skip_if_not_installed("metadat")
  b <- metadat::dat.bcg; b$n1 <- b$tpos + b$tneg; b$n2 <- b$cpos + b$cneg
  r <- run_adv("meta_analysis", b, list(study = "author", e1 = "tpos", n1 = "n1", e2 = "cpos", n2 = "n2"), list(input = "rr", method = "REML"))
  es <- metafor::escalc("RR", ai = tpos, bi = tneg, ci = cpos, di = cneg, data = b); ref <- metafor::rma(yi, vi, data = es)
  expect_equal(log(r$tables$Pooled$Estimate), as.numeric(ref$b), tolerance = 1e-6)
  expect_equal(r$tables$Heterogeneity[["tau\u00B2"]], ref$tau2, tolerance = 1e-5)
  expect_equal(r$tables$Heterogeneity[["I\u00B2 (%)"]], ref$I2, tolerance = 1e-5)
  d <- metadat::dat.normand1999
  r <- run_adv("meta_analysis", d, list(study = "source", m1 = "m1i", sd1 = "sd1i", n1 = "n1i", m2 = "m2i", sd2 = "sd2i", n2 = "n2i"), list(input = "smd", method = "REML"))
  es <- metafor::escalc("SMD", m1i = m1i, sd1i = sd1i, n1i = n1i, m2i = m2i, sd2i = sd2i, n2i = n2i, data = d)
  ref <- metafor::rma(yi, vi, data = es)
  expect_equal(r$tables$Pooled$Estimate, as.numeric(ref$b), tolerance = 1e-6)
  expect_equal(r$tables$Studies$Estimate, as.numeric(es$yi), tolerance = 1e-8)
})

test_that("mediation (linear) matches the mediation package point estimates", {
  skip_if_not_installed("mediation")
  x <- mediation_example()
  r <- run_adv("mediation", x, list(exposure = "treat", mediator = "job_seek", outcome = "depress2", covariates = c("econ_hard", "age")), list(B = 200))
  fm <- lm(job_seek ~ treat + econ_hard + age, x); fy <- lm(depress2 ~ treat + job_seek + econ_hard + age, x)
  set.seed(1); ref <- mediation::mediate(fm, fy, treat = "treat", mediator = "job_seek", sims = 200, boot = TRUE)
  t <- r$tables$`Mediation effects`
  expect_equal(t$Estimate[1], ref$d0, tolerance = 1e-8)
  expect_equal(t$Estimate[2], ref$z0, tolerance = 1e-8)
  expect_equal(t$Estimate[3], ref$tau.coef, tolerance = 1e-8)
})

test_that("PLS-DA NIPALS matches pls::plsr; OPLS-DA matches ropls", {
  skip_if_not_installed("pls")
  x <- omics_class_example(3); om <- omics_matrix(x, list(group = "Group", features = character()))
  Xs <- omics_scale(om$X, "uv"); Y <- scale(model.matrix(~ om$g - 1), scale = FALSE)
  fit <- pls_nipals(Xs, Y, 2)
  ref <- pls::plsr(Y ~ Xs, ncomp = 2, method = "oscorespls", center = FALSE, scale = FALSE)
  expect_equal(unname(fit$B), unname(coef(ref, ncomp = 2)[, , 1]), tolerance = 1e-5)
  skip_if_not_installed("ropls")
  x2 <- omics_class_example(2); om2 <- omics_matrix(x2, list(group = "Group", features = character()))
  r <- run_adv("oplsda", x2, list(group = "Group"), list(nperm = 0))
  op <- suppressMessages(ropls::opls(om2$X, om2$g, predI = 1, orthoI = 1, permI = 0, fig.pdfC = "none", info.txtC = "none"))
  ms <- r$tables$`Model summary`
  expect_equal(ms$Value[ms$Measure == "R2Y"], unname(ropls::getSummaryDF(op)$`R2Y(cum)`), tolerance = 1e-3)
  expect_equal(ms$Value[ms$Measure == "R2X (predictive)"] + ms$Value[ms$Measure == "R2X (orthogonal)"], unname(ropls::getSummaryDF(op)$`R2X(cum)`), tolerance = 1e-3)
  expect_equal(abs(cor(drop(opls_fit(omics_scale(om2$X, "uv"), as.numeric(om2$g == levels(om2$g)[2]) - mean(om2$g == levels(om2$g)[2]), 1)$t), ropls::getScoreMN(op)[, 1])), 1, tolerance = 1e-6)
})

test_that("PLS-DA flags no separation in random data; Cox extensions run", {
  set.seed(3); d <- data.frame(Group = rep(c("A", "B"), each = 15), matrix(rnorm(30 * 40), 30))
  r <- run_adv("plsda", d, list(group = "Group"), list(nperm = 30, reps = 3, seed = 3))
  expect_gt(r$tables$Performance$Value[3], 0.05)        # permutation p not significant
  l <- pred_example()
  rf <- run_adv("cox_extended", transform(l, centre = rep(1:10, length.out = nrow(l))), list(time = "time", event = "status", predictors = c("age", "ph.ecog"), cluster = "centre"), list(cluster_method = "frailty"))
  expect_true(all(c("age", "ph.ecog") %in% rf$tables$`Hazard ratios`$Term))
  rt <- run_adv("cox_extended", l, list(time = "time", event = "status", predictors = c("age", "ph.karno")), list(tt_var = "ph.karno"))
  expect_true(any(grepl("^tt\\(", rt$tables$`Hazard ratios`$Term)))
})

test_that("every reference the advanced analyses cite exists and is listed for the docs", {
  expect_true(all(ADV_REFS_ALL %in% names(REFS)), info = paste(setdiff(ADV_REFS_ALL, names(REFS)), collapse = ", "))
  expect_true(all(ANIMAL_REFS_ALL %in% names(REFS)), info = paste(setdiff(ANIMAL_REFS_ALL, names(REFS)), collapse = ", "))
  static <- unique(unlist(lapply(ADV_METHODS, `[[`, "refs")))
  expect_true(all(static %in% c(ADV_REFS_ALL, ANIMAL_REFS_ALL)), info = paste(setdiff(static, c(ADV_REFS_ALL, ANIMAL_REFS_ALL)), collapse = ", "))
})
