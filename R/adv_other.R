# Repeated measures, missing data and other designs (Shiny-free).
#   lmm_time     linear mixed model for follow-up data: group x time, random intercept (and slope)
#   ancova       follow-up adjusted for baseline (ANCOVA) instead of change scores
#   gee          generalised estimating equations (geepack; Liang & Zeger 1986)
#   glmm         generalised linear mixed model for binary / count outcomes (lme4::glmer)
#   mi_regression multiple imputation by chained equations + Rubin's rules (mice)
#   iptw         inverse probability of treatment weighting with balance diagnostics
#   tost         equivalence test (two one-sided tests)
#   meta_analysis fixed- and random-effects meta-analysis (inverse variance; DL / REML)
#   mediation    mediation analysis for continuous mediator and outcome (product of coefficients, bootstrap)

# ---- linear mixed model over time -----------------------------------------------------------
run_lmm_time <- function(d, roles, o) {
  dat <- data.frame(.id = as.character(d[[roles$id]]), .y = adv_num(d[[roles$outcome]]))
  tnum <- adv_num(d[[roles$time]]); time_cat <- identical(o$time_as, "categorical") || all(is.na(tnum))
  dat$.time <- if (time_cat) { lv <- unique(as.character(stats::na.omit(d[[roles$time]])))
    num <- suppressWarnings(as.numeric(gsub("^[^0-9.-]*(-?[0-9.]+).*$", "\\1", lv)))     # "Week 4" -> 4, "Day 10" -> 10
    if (all(!is.na(num))) lv <- lv[order(num)]
    factor(as.character(d[[roles$time]]), levels = lv) } else tnum
  grp <- roles$group; has_g <- !is.null(grp) && nzchar(grp)
  if (has_g) dat$.group <- adv_fac(d[[grp]])
  covs <- roles$covariates %||% character(); if (length(covs)) dat <- cbind(dat, adv_predictors(d, covs))
  cc <- adv_complete(dat, "measurements"); dat <- cc$data
  fixed <- paste(".y ~", if (has_g) ".group * .time" else ".time", if (length(covs)) paste("+", adv_rhs(covs)) else "")
  slope <- identical(o$random, "slope") && !time_cat
  rnd <- if (slope) ~ .time | .id else ~ 1 | .id
  fit <- nlme::lme(stats::as.formula(fixed), random = rnd, data = dat, method = "REML", control = nlme::lmeControl(opt = "optim"), na.action = stats::na.omit)
  tt <- summary(fit)$tTable
  coef_tab <- data.frame(Term = rownames(tt), Estimate = tt[, "Value"], SE = tt[, "Std.Error"], df = tt[, "DF"], t = tt[, "t-value"], p = tt[, "p-value"], check.names = FALSE, row.names = NULL)
  coef_tab$Term <- gsub("\\.group|\\.time", "", coef_tab$Term); coef_tab$Term <- gsub("^:", "", coef_tab$Term)
  av <- stats::anova(fit, type = "marginal"); av_tab <- data.frame(Effect = gsub("\\.group", "Group", gsub("\\.time", "Time", rownames(av))), `num df` = av$numDF, `den df` = av$denDF, F = av$`F-value`, p = av$`p-value`, check.names = FALSE, row.names = NULL)
  emm_tab <- NULL; plot_df <- NULL
  if (time_cat) {
    em <- if (has_g) emmeans::emmeans(fit, ~ .group | .time, mode = "containment") else emmeans::emmeans(fit, ~ .time, mode = "containment")
    s <- as.data.frame(summary(em)); plot_df <- data.frame(time = s$.time, group = if (has_g) s$.group else "All", emmean = s$emmean, lo = s$lower.CL, hi = s$upper.CL)
    if (has_g) { pr <- as.data.frame(summary(graphics::pairs(em, reverse = TRUE), infer = TRUE, adjust = "holm"))
      emm_tab <- data.frame(Time = pr$.time, Contrast = pr$contrast, Difference = pr$estimate, SE = pr$SE, df = pr$df, `CI lower` = pr$lower.CL, `CI upper` = pr$upper.CL, p = pr$p.value, check.names = FALSE) }
  } else {
    grid <- seq(min(dat$.time), max(dat$.time), length.out = 25)
    nd <- expand.grid(.time = grid, .group = if (has_g) levels(dat$.group) else NA); if (!has_g) nd$.group <- NULL
    for (c in covs) nd[[c]] <- if (is.numeric(dat[[c]])) mean(dat[[c]]) else levels(dat[[c]])[1]
    X <- stats::model.matrix(stats::delete.response(stats::terms(stats::as.formula(fixed))), nd)
    pr <- drop(X %*% nlme::fixef(fit)); se <- sqrt(rowSums((X %*% stats::vcov(fit)) * X))
    plot_df <- data.frame(time = nd$.time, group = if (has_g) nd$.group else "All", emmean = pr, lo = pr - 1.96 * se, hi = pr + 1.96 * se)
  }
  raw <- data.frame(time = dat$.time, y = dat$.y, id = dat$.id, group = if (has_g) dat$.group else "All")
  g <- ggplot2::ggplot() + ggplot2::geom_line(data = raw, ggplot2::aes(time, y, group = id, colour = group), alpha = 0.15) +
    (if (time_cat) list(ggplot2::geom_pointrange(data = plot_df, ggplot2::aes(time, emmean, ymin = lo, ymax = hi, colour = group), position = ggplot2::position_dodge(0.3)),
                        ggplot2::geom_line(data = plot_df, ggplot2::aes(time, emmean, colour = group, group = group), position = ggplot2::position_dodge(0.3)))
     else list(ggplot2::geom_ribbon(data = plot_df, ggplot2::aes(time, ymin = lo, ymax = hi, fill = group), alpha = 0.2), ggplot2::geom_line(data = plot_df, ggplot2::aes(time, emmean, colour = group), linewidth = 1))) +
    ggplot2::labs(x = roles$time, y = roles$outcome, colour = NULL, fill = NULL, title = "Model-based means (95% CI) and individual trajectories") + adv_theme()
  vc <- nlme::VarCorr(fit)
  ni <- length(unique(dat$.id))
  adv_result("Linear mixed model over time",
             c(sprintf("%d measurements from %d subjects (%.1f per subject on average).", nrow(dat), ni, nrow(dat) / ni),
               if (has_g) { k <- grep("Group:Time|Time:Group", av_tab$Effect); sprintf("Group \u00d7 time interaction: F = %.2f, p = %s (does the change over time differ between groups?).", av_tab$F[k], adv_p(av_tab$p[k])) }),
             list(`Tests of fixed effects (Type III)` = av_tab, `Fixed effects` = coef_tab, `Group differences at each time (Holm)` = emm_tab,
                  `Variance components` = data.frame(Component = rownames(vc), Variance = suppressWarnings(as.numeric(vc[, "Variance"])), SD = suppressWarnings(as.numeric(vc[, "StdDev"])), row.names = NULL)),
             list(Trajectories = g),
             paste(sprintf("Repeated measurements of %s were analysed with a linear mixed model (REML; nlme) with %s, %s%s and a random %s per subject.", roles$outcome,
                           if (has_g) sprintf("%s, time and their interaction as fixed effects", grp) else "time as a fixed effect",
                           if (time_cat) "time treated as categorical" else "time treated as continuous (linear)",
                           if (length(covs)) sprintf(", adjusted for %s", paste(covs, collapse = ", ")) else "", if (slope) "intercept and slope" else "intercept"),
                   if (has_g && time_cat) "Group differences at each time were estimated with emmeans (Holm-adjusted)." else "",
                   "Subjects with missing visits contribute all their available measurements (valid if data are missing at random).", adv_software(c("nlme", "emmeans"))),
             refs = c("pinheiro_bates"), notes = cc$note)
}

# ---- ANCOVA ---------------------------------------------------------------------------------
run_ancova <- function(d, roles, o) {
  dat <- data.frame(.y = adv_num(d[[roles$outcome]]), .base = adv_num(d[[roles$baseline]]), .group = adv_fac(d[[roles$group]]))
  covs <- roles$covariates %||% character(); if (length(covs)) dat <- cbind(dat, adv_predictors(d, covs))
  cc <- adv_complete(dat); dat <- cc$data
  f <- stats::as.formula(paste(".y ~ .base + .group", if (length(covs)) paste("+", adv_rhs(covs)) else ""))
  fit <- stats::lm(f, data = dat)
  em <- emmeans::emmeans(fit, ~ .group)
  adj <- as.data.frame(summary(em)); adj_tab <- data.frame(Group = adj$.group, `Adjusted mean` = adj$emmean, SE = adj$SE, `CI lower` = adj$lower.CL, `CI upper` = adj$upper.CL, check.names = FALSE)
  pr <- as.data.frame(summary(graphics::pairs(em, reverse = TRUE), infer = TRUE, adjust = if (nlevels(dat$.group) > 2) "tukey" else "none"))
  diff_tab <- data.frame(Contrast = pr$contrast, Difference = pr$estimate, SE = pr$SE, df = pr$df, `CI lower` = pr$lower.CL, `CI upper` = pr$upper.CL, p = pr$p.value, check.names = FALSE)
  inter <- stats::anova(fit, stats::update(fit, . ~ . + .base:.group))[2, "Pr(>F)"]
  change <- stats::lm(I(.y - .base) ~ .group, data = dat); cs <- summary(change)$coefficients
  cmp <- data.frame(Analysis = c("ANCOVA (adjusted for baseline)", "Change score (follow-up \u2212 baseline)", "Follow-up only (unadjusted)"),
                    Difference = c(pr$estimate[1], cs[2, 1], summary(stats::lm(.y ~ .group, dat))$coefficients[2, 1]),
                    SE = c(pr$SE[1], cs[2, 2], summary(stats::lm(.y ~ .group, dat))$coefficients[2, 2]))
  g <- ggplot2::ggplot(dat, ggplot2::aes(.base, .y, colour = .group)) + ggplot2::geom_point(alpha = 0.6) + ggplot2::geom_smooth(method = "lm", formula = y ~ x, se = FALSE) +
    ggplot2::labs(x = roles$baseline, y = roles$outcome, colour = NULL, title = "Follow-up against baseline by group") + adv_theme()
  adv_result("ANCOVA (baseline-adjusted comparison)",
             c(sprintf("Adjusted difference (%s): %.3g (95%% CI %.3g to %.3g), p = %s.", pr$contrast[1], pr$estimate[1], pr$lower.CL[1], pr$upper.CL[1], adv_p(pr$p.value[1])),
               sprintf("Baseline \u00d7 group interaction p = %s%s.", adv_p(inter), if (inter < 0.05) ": the baseline slope differs between groups, so a single adjusted difference may not describe the effect well" else " (slopes are similar)")),
             list(`Adjusted means` = adj_tab, `Adjusted differences` = diff_tab, `Comparison with other analyses` = if (nlevels(dat$.group) == 2) cmp, Coefficients = pred_coef_table(fit, "linear")),
             list(`Baseline vs follow-up` = g),
             paste(sprintf("%s was compared between groups with analysis of covariance adjusting for the baseline value%s; adjusted means and differences were estimated with emmeans.", roles$outcome,
                           if (length(covs)) sprintf(" and %s", paste(covs, collapse = ", ")) else ""),
                   "ANCOVA is preferred to analysing change scores because it is more efficient and accounts for regression to the mean (Vickers & Altman 2001).", adv_software("emmeans")),
             refs = c("vickers_altman2001"), notes = cc$note)
}

# ---- GEE ------------------------------------------------------------------------------------
run_gee <- function(d, roles, o) {
  adv_need("geepack")
  fam <- o$family
  y <- if (fam == "binomial") adv_binary(d[[roles$outcome]], o$event_value) else adv_num(d[[roles$outcome]])
  dat <- data.frame(.id = as.character(d[[roles$id]]), .y = y)
  if (!is.null(roles$time) && nzchar(roles$time)) dat$.ord <- adv_num(d[[roles$time]])
  dat <- cbind(dat, adv_predictors(d, roles$predictors))
  cc <- adv_complete(dat); dat <- cc$data
  dat <- dat[order(dat$.id, if (".ord" %in% names(dat)) dat$.ord else seq_len(nrow(dat))), , drop = FALSE]
  dat$.idn <- as.integer(factor(dat$.id, levels = unique(dat$.id)))
  f <- stats::as.formula(paste(".y ~", adv_rhs(roles$predictors)))
  fit <- geepack::geeglm(f, id = .idn, data = dat, family = switch(fam, gaussian = stats::gaussian, binomial = stats::binomial, poisson = stats::poisson), corstr = o$corstr)
  s <- summary(fit)$coefficients; z <- stats::qnorm(0.975)
  tab <- data.frame(Term = rownames(s), Estimate = s$Estimate, `Robust SE` = s$Std.err, Wald = s$Wald, p = s$`Pr(>|W|)`, check.names = FALSE, row.names = NULL)
  if (fam != "gaussian") { lab <- if (fam == "binomial") "OR" else "Rate ratio"; tab[[lab]] <- exp(tab$Estimate); tab$`CI lower` <- exp(tab$Estimate - z * tab$`Robust SE`); tab$`CI upper` <- exp(tab$Estimate + z * tab$`Robust SE`) }
  else { tab$`CI lower` <- tab$Estimate - z * tab$`Robust SE`; tab$`CI upper` <- tab$Estimate + z * tab$`Robust SE` }
  qic <- tryCatch(geepack::QIC(fit), error = function(e) NULL)
  adv_result("Generalised estimating equations",
             sprintf("%d observations from %d subjects; %s family, %s working correlation; robust (sandwich) standard errors.", nrow(dat), max(dat$.idn), fam, o$corstr),
             list(`Population-averaged effects` = tab, `Model fit` = if (!is.null(qic)) data.frame(Measure = names(qic), Value = unname(qic))),
             list(Effects = if (fam != "gaussian") pred_forest(data.frame(Term = tab$Term, OR = tab[[if (fam == "binomial") "OR" else "Rate ratio"]], `CI lower` = tab$`CI lower`, `CI upper` = tab$`CI upper`, check.names = FALSE), "logistic")),
             paste(sprintf("Correlated observations within subjects were analysed with generalised estimating equations (geepack; Liang & Zeger 1986) with a %s family, %s working correlation and robust standard errors; estimates are population-averaged.", fam, o$corstr), adv_software("geepack")),
             refs = c("liang_zeger1986", "halekoh2006"), notes = c(cc$note, "GEE estimates are valid if data are missing completely at random; with fewer than about 40 subjects the robust standard errors can be too small."))
}

# ---- GLMM ----------------------------------------------------------------------------------
run_glmm <- function(d, roles, o) {
  adv_need("lme4")
  fam <- o$family
  y <- if (fam == "binomial") adv_binary(d[[roles$outcome]], o$event_value) else adv_num(d[[roles$outcome]])
  dat <- data.frame(.id = factor(as.character(d[[roles$id]])), .y = y); dat <- cbind(dat, adv_predictors(d, roles$predictors))
  cc <- adv_complete(dat); dat <- cc$data
  f <- stats::as.formula(paste(".y ~", adv_rhs(roles$predictors), "+ (1 | .id)"))
  fit <- lme4::glmer(f, data = dat, family = switch(fam, binomial = stats::binomial, poisson = stats::poisson), control = lme4::glmerControl(optimizer = "bobyqa"), nAGQ = if (identical(o$nagq, "agq")) 10L else 1L)
  s <- summary(fit)$coefficients; z <- stats::qnorm(0.975); lab <- if (fam == "binomial") "OR" else "Rate ratio"
  tab <- data.frame(Term = rownames(s), Estimate = s[, 1], SE = s[, 2], z = s[, 3], p = s[, 4], check.names = FALSE, row.names = NULL)
  tab[[lab]] <- exp(tab$Estimate); tab$`CI lower` <- exp(tab$Estimate - z * tab$SE); tab$`CI upper` <- exp(tab$Estimate + z * tab$SE)
  v <- as.numeric(lme4::VarCorr(fit)$.id[1])
  icc <- if (fam == "binomial") v / (v + pi^2 / 3) else NA
  adv_result("Generalised linear mixed model",
             c(sprintf("%d observations in %d clusters; random intercept variance %.3f%s.", nrow(dat), nlevels(dat$.id), v, if (!is.na(icc)) sprintf(" (ICC on the latent scale %.2f)", icc) else ""),
               if (lme4::isSingular(fit)) "The random-effect variance is estimated at (or near) zero: the clustering adds little; results are close to an ordinary model." else NULL),
             list(`Subject-specific effects` = tab), list(Effects = pred_forest(data.frame(Term = tab$Term, OR = tab[[lab]], `CI lower` = tab$`CI lower`, `CI upper` = tab$`CI upper`, check.names = FALSE), "logistic")),
             paste(sprintf("A generalised linear mixed model (%s family, random intercept per %s; lme4::glmer, %s) was fitted; effects are conditional on the cluster (subject-specific).", fam, roles$id,
                           if (identical(o$nagq, "agq")) "adaptive Gauss-Hermite quadrature with 10 points" else "Laplace approximation"), adv_software("lme4")),
             refs = c("bates2015"), notes = cc$note)
}

# ---- multiple imputation -------------------------------------------------------------------
run_mi_regression <- function(d, roles, o) {
  adv_need("mice")
  type <- o$model
  preds <- roles$predictors; aux <- setdiff(roles$auxiliary %||% character(), preds)
  X <- adv_predictors(d, unique(c(preds, aux)))
  dat <- if (type == "cox") cbind(data.frame(.time = adv_num(d[[roles$time]]), .event = adv_event(d[[roles$event]])), X)
         else cbind(data.frame(.y = if (type == "logistic") adv_binary(d[[roles$outcome]], o$event_value) else adv_num(d[[roles$outcome]])), X)
  if (type == "logistic") dat$.y <- factor(dat$.y)
  miss <- data.frame(Variable = names(dat), Missing = colSums(is.na(dat)), `% missing` = round(100 * colMeans(is.na(dat)), 1), check.names = FALSE, row.names = NULL)
  pct_inc <- 100 * mean(!stats::complete.cases(dat))
  if (pct_inc == 0) stop("There are no missing values in these variables: multiple imputation is not needed.", call. = FALSE)
  m <- if (o$m > 0) as.integer(o$m) else max(5L, as.integer(ceiling(pct_inc)))
  imp_dat <- dat; names(imp_dat) <- make.names(names(imp_dat), unique = TRUE); nm_map <- stats::setNames(names(dat), names(imp_dat))
  if (type == "cox") imp_dat$.H <- mice::nelsonaalen(imp_dat, .time, .event)
  pm <- mice::make.predictorMatrix(imp_dat)
  if (type == "cox") { pm[, ".time"] <- 0; pm[".H", ] <- 0 }
  imp <- adv_with_seed(o$seed, mice::mice(imp_dat, m = m, maxit = as.integer(o$maxit), predictorMatrix = pm, printFlag = FALSE))
  rhs <- paste(make.names(preds), collapse = " + ")
  fits <- switch(type, linear = with(imp, stats::lm(stats::as.formula(paste(".y ~", rhs)))),
                 logistic = with(imp, stats::glm(stats::as.formula(paste(".y ~", rhs)), family = stats::binomial)),
                 poisson = with(imp, stats::glm(stats::as.formula(paste(".y ~", rhs)), family = stats::poisson)),
                 cox = with(imp, survival::coxph(stats::as.formula(paste("survival::Surv(.time, .event) ~", rhs)))))
  pl <- mice::pool(fits); s <- summary(pl, conf.int = TRUE)
  ex <- type %in% c("logistic", "cox", "poisson"); lab <- switch(type, logistic = "OR", cox = "HR", poisson = "Rate ratio", "Estimate")
  tab <- data.frame(Term = as.character(s$term), Estimate = s$estimate, SE = s$std.error, df = s$df, p = s$p.value, check.names = FALSE)
  if (ex) { tab[[lab]] <- exp(s$estimate); tab$`CI lower` <- exp(s$`2.5 %`); tab$`CI upper` <- exp(s$`97.5 %`) } else { tab$`CI lower` <- s$`2.5 %`; tab$`CI upper` <- s$`97.5 %` }
  tab$FMI <- pl$pooled$fmi[match(tab$Term, as.character(pl$pooled$term))]
  ccd <- imp_dat[stats::complete.cases(imp_dat[setdiff(names(imp_dat), ".H")]), , drop = FALSE]
  ccfit <- switch(type, linear = stats::lm(stats::as.formula(paste(".y ~", rhs)), ccd), logistic = stats::glm(stats::as.formula(paste(".y ~", rhs)), stats::binomial, ccd),
                  poisson = stats::glm(stats::as.formula(paste(".y ~", rhs)), stats::poisson, ccd), cox = survival::coxph(stats::as.formula(paste("survival::Surv(.time, .event) ~", rhs)), ccd))
  cce <- stats::coef(ccfit); cmp <- data.frame(Term = names(cce), `Complete case` = if (ex) exp(cce) else cce, `Multiple imputation` = tab[[if (ex) lab else "Estimate"]][match(names(cce), tab$Term)], check.names = FALSE, row.names = NULL)
  tab$Term <- vapply(tab$Term, function(t) { for (k in names(nm_map)) t <- sub(k, nm_map[[k]], t, fixed = TRUE); t }, "")
  cmp$Term <- tab$Term[match(names(cce), as.character(s$term))]
  g <- ggplot2::ggplot(subset(rbind(data.frame(Term = cmp$Term, Est = cmp$`Complete case`, Analysis = sprintf("Complete case (n = %d)", nrow(ccd))),
                                   data.frame(Term = cmp$Term, Est = cmp$`Multiple imputation`, Analysis = sprintf("Multiple imputation (n = %d, m = %d)", nrow(dat), m))), Term != "(Intercept)"),
                      ggplot2::aes(Est, Term, colour = Analysis)) + ggplot2::geom_point(size = 2.5, position = ggplot2::position_dodge(0.4)) +
    (if (ex) ggplot2::geom_vline(xintercept = 1, linetype = 2) else ggplot2::geom_vline(xintercept = 0, linetype = 2)) + (if (ex) ggplot2::scale_x_log10() else NULL) +
    ggplot2::labs(x = lab, y = NULL, colour = NULL, title = "Complete-case vs multiple-imputation estimates") + adv_theme()
  meths <- imp$method[imp$method != ""]
  adv_result("Regression with multiple imputation",
             c(sprintf("%.1f%% of rows had at least one missing value; %d imputed datasets (%d iterations each); complete-case n = %d of %d.", pct_inc, m, as.integer(o$maxit), nrow(ccd), nrow(dat))),
             list(`Pooled estimates (Rubin's rules)` = tab, `Complete case vs imputed` = cmp, `Missing values` = miss,
                  `Imputation methods` = data.frame(Variable = nm_map[names(meths)], Method = unname(meths), row.names = NULL)),
             list(Comparison = g),
             paste(sprintf("Missing values were handled by multiple imputation by chained equations (mice; van Buuren & Groothuis-Oudshoorn 2011) with %d imputed datasets and %d iterations, using %s.", m, as.integer(o$maxit),
                           paste(unique(sprintf("%s for %s variables", unname(meths), ifelse(unname(meths) %in% c("pmm"), "continuous", "categorical"))), collapse = " and ")),
                   sprintf("The imputation model included the outcome%s%s.", if (type == "cox") " (event indicator and Nelson-Aalen cumulative hazard)" else "", if (length(aux)) sprintf(" and auxiliary variables (%s)", paste(aux, collapse = ", ")) else ""),
                   "Estimates were combined with Rubin's rules; complete-case results are reported as a sensitivity analysis.", adv_software("mice")),
             refs = c("vanbuuren2011", "sterne2009", if (type == "cox") "white_royston2009"),
             notes = c("Multiple imputation assumes data are missing at random given the variables in the imputation model. Include the outcome and variables that predict missingness.",
                       sprintf("Number of imputations: %d. %s", m, if (o$m > 0) "" else "Chosen as the percentage of incomplete rows (at least 5), a common rule of thumb.")))
}

# ---- IPTW ----------------------------------------------------------------------------------
# Robust (HC0 sandwich) covariance for a (weighted) glm
glm_sandwich <- function(fit) {
  X <- stats::model.matrix(fit); w <- stats::weights(fit, "working"); r <- stats::residuals(fit, "working")
  psi <- X * (w * r); B <- solve(crossprod(X, X * w)); B %*% crossprod(psi) %*% B
}
smd <- function(x, t, w = NULL) { if (is.null(w)) w <- rep(1, length(x))
  m1 <- stats::weighted.mean(x[t == 1], w[t == 1]); m0 <- stats::weighted.mean(x[t == 0], w[t == 0])
  s <- sqrt((stats::var(x[t == 1]) + stats::var(x[t == 0])) / 2); if (s == 0) 0 else (m1 - m0) / s }

run_iptw <- function(d, roles, o) {
  tr <- adv_binary(d[[roles$treatment]], o$treated_value)
  X <- adv_predictors(d, roles$confounders); dat <- cbind(data.frame(.t = tr), X)
  has_y <- !is.null(roles$outcome) && nzchar(roles$outcome); has_s <- !is.null(roles$time) && nzchar(roles$time) && !is.null(roles$event) && nzchar(roles$event)
  if (has_y) dat$.y <- if (identical(o$outcome_type, "binary")) adv_binary(d[[roles$outcome]]) else adv_num(d[[roles$outcome]])
  if (has_s) { dat$.time <- adv_num(d[[roles$time]]); dat$.event <- adv_event(d[[roles$event]]) }
  cc <- adv_complete(dat); dat <- cc$data
  psf <- stats::glm(stats::as.formula(paste(".t ~", adv_rhs(roles$confounders))), stats::binomial, dat); ps <- stats::fitted(psf)
  w <- if (o$estimand == "ATT") ifelse(dat$.t == 1, 1, ps / (1 - ps)) else ifelse(dat$.t == 1, 1 / ps, 1 / (1 - ps))
  if (isTRUE(o$stabilised) && o$estimand == "ATE") w <- w * ifelse(dat$.t == 1, mean(dat$.t), 1 - mean(dat$.t))
  if (o$trim > 0) { q <- stats::quantile(w, c(o$trim / 100, 1 - o$trim / 100)); w <- pmin(pmax(w, q[1]), q[2]) }
  mm <- stats::model.matrix(stats::as.formula(paste("~", adv_rhs(roles$confounders))), dat)[, -1, drop = FALSE]
  bal <- data.frame(Covariate = colnames(mm), `SMD before` = apply(mm, 2, smd, t = dat$.t), `SMD after weighting` = apply(mm, 2, smd, t = dat$.t, w = w), check.names = FALSE, row.names = NULL)
  ess <- function(v) sum(v)^2 / sum(v^2)
  wsum <- data.frame(Group = c("Treated", "Control"), n = c(sum(dat$.t == 1), sum(dat$.t == 0)), `Effective sample size` = c(ess(w[dat$.t == 1]), ess(w[dat$.t == 0])),
                     `Max weight` = c(max(w[dat$.t == 1]), max(w[dat$.t == 0])), check.names = FALSE)
  out_tab <- NULL; summ_out <- NULL
  if (has_y) {
    fam <- if (identical(o$outcome_type, "binary")) stats::quasibinomial() else stats::gaussian()
    fit <- suppressWarnings(stats::glm(.y ~ .t, family = fam, data = dat, weights = w)); V <- glm_sandwich(fit); b <- stats::coef(fit)[[".t"]]; se <- sqrt(V[".t", ".t"])
    ex <- identical(o$outcome_type, "binary"); z <- stats::qnorm(0.975)
    out_tab <- data.frame(Effect = if (ex) "Odds ratio (treated vs control)" else "Mean difference (treated \u2212 control)", Estimate = if (ex) exp(b) else b,
                          `CI lower` = if (ex) exp(b - z * se) else b - z * se, `CI upper` = if (ex) exp(b + z * se) else b + z * se, p = 2 * stats::pnorm(-abs(b / se)), check.names = FALSE)
    summ_out <- sprintf("%s: %.3g (95%% CI %.3g to %.3g), p = %s (robust SE).", out_tab$Effect, out_tab$Estimate, out_tab$`CI lower`, out_tab$`CI upper`, adv_p(out_tab$p))
  }
  if (has_s) {
    cf <- survival::coxph(survival::Surv(.time, .event) ~ .t, data = dat, weights = w, robust = TRUE); s <- summary(cf)
    srow <- data.frame(Effect = "Hazard ratio (treated vs control)", Estimate = s$conf.int[1, 1], `CI lower` = s$conf.int[1, 3], `CI upper` = s$conf.int[1, 4], p = s$coefficients[1, "Pr(>|z|)"], check.names = FALSE)
    out_tab <- rbind(out_tab, srow); summ_out <- c(summ_out, sprintf("Hazard ratio: %.2f (95%% CI %.2f to %.2f), p = %s (robust SE).", srow$Estimate, srow$`CI lower`, srow$`CI upper`, adv_p(srow$p)))
  }
  love <- ggplot2::ggplot(rbind(data.frame(Covariate = bal$Covariate, SMD = bal$`SMD before`, Stage = "Before"), data.frame(Covariate = bal$Covariate, SMD = bal$`SMD after weighting`, Stage = "After weighting")),
                          ggplot2::aes(abs(SMD), Covariate, colour = Stage)) + ggplot2::geom_vline(xintercept = 0.1, linetype = 2, colour = "grey50") + ggplot2::geom_point(size = 2.5) +
    ggplot2::labs(x = "Absolute standardised mean difference", y = NULL, colour = NULL, title = "Covariate balance (dashed: 0.1)") + adv_theme()
  psd <- ggplot2::ggplot(data.frame(ps = ps, Group = ifelse(dat$.t == 1, "Treated", "Control")), ggplot2::aes(ps, fill = Group)) + ggplot2::geom_density(alpha = 0.4) +
    ggplot2::labs(x = "Propensity score", y = "Density", fill = NULL, title = "Overlap of propensity scores") + adv_theme()
  imb <- sum(abs(bal$`SMD after weighting`) > 0.1)
  adv_result("Inverse probability of treatment weighting",
             c(sprintf("%s weights%s from a logistic propensity model on %d confounders; %d covariate term(s) still have |SMD| > 0.1 after weighting.", o$estimand, if (isTRUE(o$stabilised) && o$estimand == "ATE") " (stabilised)" else "", length(roles$confounders), imb), summ_out),
             list(`Treatment effect` = out_tab, Balance = bal, Weights = wsum), list(`Balance (Love plot)` = love, Overlap = psd),
             paste(sprintf("The propensity score was estimated with logistic regression on %s. Inverse probability of treatment weights for the %s%s%s were used.", paste(roles$confounders, collapse = ", "),
                           if (o$estimand == "ATT") "average treatment effect in the treated" else "average treatment effect", if (isTRUE(o$stabilised) && o$estimand == "ATE") " (stabilised)" else "",
                           if (o$trim > 0) sprintf(", truncated at the %s and %s percentiles", o$trim, 100 - o$trim) else ""),
                   "Balance was assessed with standardised mean differences (threshold 0.1). Treatment effects were estimated with weighted outcome models and robust (sandwich) standard errors (Austin & Stuart 2015).", adv_software("survival")),
             refs = c("austin2011", "austin_stuart2015"), notes = c(cc$note, "Weighting removes only measured confounding. Check overlap: very large weights mean some patients have almost no comparable counterpart."))
}

# ---- TOST equivalence ------------------------------------------------------------------------
run_tost <- function(d, roles, o) {
  lo <- o$lower; hi <- o$upper; a <- o$alpha
  if (!(lo < hi)) stop("The lower equivalence bound must be below the upper bound.", call. = FALSE)
  if (identical(o$design, "paired")) {
    x <- adv_num(d[[roles$value]]); y <- adv_num(d[[roles$value2]]); k <- !is.na(x) & !is.na(y); dif <- x[k] - y[k]
    n <- length(dif); est <- mean(dif); se <- stats::sd(dif) / sqrt(n); df <- n - 1; lab <- sprintf("Mean difference (%s \u2212 %s)", roles$value, roles$value2)
  } else {
    g <- adv_fac(d[[roles$group]]); v <- adv_num(d[[roles$value]]); k <- !is.na(g) & !is.na(v); g <- droplevels(g[k]); v <- v[k]
    if (nlevels(g) != 2) stop("The group column must have exactly two groups.", call. = FALSE)
    x <- v[g == levels(g)[2]]; y <- v[g == levels(g)[1]]; est <- mean(x) - mean(y); lab <- sprintf("Mean difference (%s \u2212 %s)", levels(g)[2], levels(g)[1])
    if (isTRUE(o$welch)) { vx <- stats::var(x) / length(x); vy <- stats::var(y) / length(y); se <- sqrt(vx + vy); df <- (vx + vy)^2 / (vx^2 / (length(x) - 1) + vy^2 / (length(y) - 1)) }
    else { sp <- sqrt(((length(x) - 1) * stats::var(x) + (length(y) - 1) * stats::var(y)) / (length(x) + length(y) - 2)); se <- sp * sqrt(1 / length(x) + 1 / length(y)); df <- length(x) + length(y) - 2 }
  }
  t1 <- (est - lo) / se; t2 <- (est - hi) / se
  p1 <- stats::pt(t1, df, lower.tail = FALSE); p2 <- stats::pt(t2, df)
  ci <- est + c(-1, 1) * stats::qt(1 - a, df) * se
  eq <- max(p1, p2) < a
  tab <- data.frame(Test = c(sprintf("Difference > %s (lower bound)", lo), sprintf("Difference < %s (upper bound)", hi)), t = c(t1, t2), df = df, p = c(p1, p2), check.names = FALSE)
  est_tab <- data.frame(Quantity = lab, Estimate = est, SE = se, `CI lower` = ci[1], `CI upper` = ci[2], `CI level` = sprintf("%d%%", round(100 * (1 - 2 * a))), check.names = FALSE)
  g <- ggplot2::ggplot(est_tab, ggplot2::aes(Estimate, 1)) + ggplot2::annotate("rect", xmin = lo, xmax = hi, ymin = 0.5, ymax = 1.5, alpha = 0.15, fill = "#1b7837") +
    ggplot2::geom_vline(xintercept = 0, linetype = 2, colour = "grey50") + ggplot2::geom_errorbar(ggplot2::aes(xmin = `CI lower`, xmax = `CI upper`), width = 0.2, orientation = "y") + ggplot2::geom_point(size = 3) +
    ggplot2::labs(x = lab, y = NULL, title = sprintf("%d%% CI against the equivalence region (green)", round(100 * (1 - 2 * a)))) + adv_theme() + ggplot2::theme(axis.text.y = ggplot2::element_blank(), axis.ticks.y = ggplot2::element_blank())
  adv_result("Equivalence test (TOST)",
             sprintf("%s = %.3g, %d%% CI %.3g to %.3g; equivalence bounds %s to %s: %s (larger one-sided p = %s).", lab, est, round(100 * (1 - 2 * a)), ci[1], ci[2], lo, hi,
                     if (eq) "equivalent within the bounds" else "equivalence not shown", adv_p(max(p1, p2))),
             list(Estimate = est_tab, `One-sided tests` = tab), list(Equivalence = g),
             paste(sprintf("Equivalence was tested with two one-sided %s t tests (TOST; Schuirmann 1987; Lakens 2017) against bounds of %s and %s, chosen before the analysis; equivalence is concluded when both one-sided p values are below %s, i.e. the %d%% CI lies within the bounds.",
                           if (identical(o$design, "paired")) "paired" else if (isTRUE(o$welch)) "Welch" else "Student", lo, hi, a, round(100 * (1 - 2 * a))), adv_software()),
             refs = c("schuirmann1987", "lakens2017"), notes = "The equivalence bounds must be justified (smallest effect of interest) and set before seeing the data. A non-significant ordinary t test does not show equivalence.")
}

# ---- meta-analysis -------------------------------------------------------------------------
meta_pool <- function(y, v, method = c("REML", "DL", "FE")) {
  method <- match.arg(method); w <- 1 / v; k <- length(y)
  mu_fe <- sum(w * y) / sum(w); Q <- sum(w * (y - mu_fe)^2)
  tau2 <- 0
  if (method == "DL") tau2 <- max(0, (Q - (k - 1)) / (sum(w) - sum(w^2) / sum(w)))
  if (method == "REML") {     # fixed-point iteration for the REML estimate (Viechtbauer 2005)
    tau2 <- max(0, (Q - (k - 1)) / (sum(w) - sum(w^2) / sum(w)))
    for (it in 1:1000) { wi <- 1 / (v + tau2); mu <- sum(wi * y) / sum(wi)
      new <- max(0, sum(wi^2 * ((y - mu)^2 - v)) / sum(wi^2) + 1 / sum(wi))
      if (abs(new - tau2) < 1e-12) { tau2 <- new; break }; tau2 <- new }
  }
  wr <- 1 / (v + tau2); mu <- sum(wr * y) / sum(wr); se <- sqrt(1 / sum(wr))
  s2 <- (k - 1) * sum(w) / (sum(w)^2 - sum(w^2)); I2 <- if (method == "FE") max(0, 100 * (Q - (k - 1)) / Q) else 100 * tau2 / (tau2 + s2)
  list(mu = mu, se = se, tau2 = tau2, Q = Q, df = k - 1, pQ = stats::pchisq(Q, k - 1, lower.tail = FALSE), I2 = I2, w = wr / sum(wr), k = k)
}

run_meta <- function(d, roles, o) {
  st <- as.character(d[[roles$study]]); ty <- o$input
  need <- switch(ty, generic = c("yi", "sei"), md = , smd = c("m1", "sd1", "n1", "m2", "sd2", "n2"), c("e1", "n1", "e2", "n2"))
  miss <- need[vapply(need, function(r) is.null(roles[[r]]) || !nzchar(roles[[r]]), TRUE)]
  if (length(miss)) stop(sprintf("For this input type choose the columns: %s.", paste(vapply(ADV_METHODS$meta_analysis$roles[match(miss, vapply(ADV_METHODS$meta_analysis$roles, `[[`, "", "id"))], `[[`, "", "label"), collapse = ", ")), call. = FALSE)
  if (ty == "generic") { y <- adv_num(d[[roles$yi]]); se <- adv_num(d[[roles$sei]]); v <- se^2; meas <- o$generic_label }
  else if (ty %in% c("md", "smd")) {
    m1 <- adv_num(d[[roles$m1]]); s1 <- adv_num(d[[roles$sd1]]); n1 <- adv_num(d[[roles$n1]]); m2 <- adv_num(d[[roles$m2]]); s2 <- adv_num(d[[roles$sd2]]); n2 <- adv_num(d[[roles$n2]])
    if (ty == "md") { y <- m1 - m2; v <- s1^2 / n1 + s2^2 / n2; meas <- "Mean difference" }
    else { sp <- sqrt(((n1 - 1) * s1^2 + (n2 - 1) * s2^2) / (n1 + n2 - 2)); mm <- n1 + n2 - 2; J <- exp(lgamma(mm / 2) - 0.5 * log(mm / 2) - lgamma((mm - 1) / 2)); y <- J * (m1 - m2) / sp   # exact small-sample correction (Hedges 1981)
      v <- 1 / n1 + 1 / n2 + y^2 / (2 * (n1 + n2)); meas <- "Standardised mean difference (Hedges' g)" }
  } else {
    a <- adv_num(d[[roles$e1]]); n1 <- adv_num(d[[roles$n1]]); c <- adv_num(d[[roles$e2]]); n2 <- adv_num(d[[roles$n2]]); b <- n1 - a; dd <- n2 - c
    zero <- a == 0 | b == 0 | c == 0 | dd == 0; a[zero] <- a[zero] + 0.5; b[zero] <- b[zero] + 0.5; c[zero] <- c[zero] + 0.5; dd[zero] <- dd[zero] + 0.5
    if (ty == "or") { y <- log(a * dd / (b * c)); v <- 1 / a + 1 / b + 1 / c + 1 / dd; meas <- "Odds ratio" }
    else { y <- log((a / (a + b)) / (c / (c + dd))); v <- 1 / a - 1 / (a + b) + 1 / c - 1 / (c + dd); meas <- "Risk ratio" }
  }
  k <- !is.na(y) & !is.na(v) & v > 0; st <- make.unique(st[k], sep = " "); y <- y[k]; v <- v[k]
  if (length(y) < 2) stop("At least two studies with complete data are needed.", call. = FALSE)
  pf <- meta_pool(y, v, o$method); z <- stats::qnorm(0.975)
  ex <- ty %in% c("or", "rr") || isTRUE(o$generic_log)
  tr <- if (ex) exp else identity
  pi_lo <- pf$mu - z * sqrt(pf$tau2 + pf$se^2); pi_hi <- pf$mu + z * sqrt(pf$tau2 + pf$se^2)
  study_tab <- data.frame(Study = st, Estimate = tr(y), `CI lower` = tr(y - z * sqrt(v)), `CI upper` = tr(y + z * sqrt(v)), `Weight %` = 100 * pf$w, check.names = FALSE)
  pooled <- data.frame(Model = if (o$method == "FE") "Fixed effect (inverse variance)" else sprintf("Random effects (%s)", o$method), Estimate = tr(pf$mu), `CI lower` = tr(pf$mu - z * pf$se), `CI upper` = tr(pf$mu + z * pf$se),
                       p = 2 * stats::pnorm(-abs(pf$mu / pf$se)), `Prediction interval` = if (o$method != "FE") sprintf("%.3g to %.3g", tr(pi_lo), tr(pi_hi)) else NA, check.names = FALSE)
  het <- data.frame(Q = pf$Q, df = pf$df, `p (heterogeneity)` = pf$pQ, "I\u00b2 (%)" = pf$I2, "tau\u00b2" = pf$tau2, check.names = FALSE)
  fp <- rbind(data.frame(lab = st, est = study_tab$Estimate, lo = study_tab$`CI lower`, hi = study_tab$`CI upper`, w = pf$w, type = "study"),
              data.frame(lab = "Pooled", est = pooled$Estimate, lo = pooled$`CI lower`, hi = pooled$`CI upper`, w = NA, type = "pooled"))
  fp$lab <- factor(fp$lab, levels = rev(c(st, "Pooled")))
  g <- ggplot2::ggplot(fp, ggplot2::aes(est, lab)) + ggplot2::geom_vline(xintercept = if (ex) 1 else 0, linetype = 2, colour = "grey50") +
    ggplot2::geom_errorbar(ggplot2::aes(xmin = lo, xmax = hi), width = 0.2, orientation = "y") +
    ggplot2::geom_point(data = fp[fp$type == "study", ], ggplot2::aes(size = w), shape = 15, colour = "#2166ac", show.legend = FALSE) +
    ggplot2::geom_point(data = fp[fp$type == "pooled", ], shape = 18, size = 6, colour = "#b2182b") + (if (ex) ggplot2::scale_x_log10() else NULL) +
    ggplot2::labs(x = meas, y = NULL, title = sprintf("Forest plot (I\u00b2 = %.0f%%)", pf$I2)) + adv_theme()
  adv_result("Meta-analysis",
             sprintf("%d studies; pooled %s %.3g (95%% CI %.3g to %.3g), p = %s; I\u00b2 = %.0f%%, tau\u00b2 = %.3g.", pf$k, tolower(meas), tr(pf$mu), tr(pf$mu - z * pf$se), tr(pf$mu + z * pf$se), adv_p(pooled$p), pf$I2, pf$tau2),
             list(Pooled = pooled, Heterogeneity = het, Studies = study_tab), list(`Forest plot` = g),
             paste(sprintf("%s estimates were pooled with %s inverse-variance meta-analysis%s. Heterogeneity was quantified with Cochran's Q, I\u00b2 and tau\u00b2 (Higgins & Thompson 2002)%s.", meas,
                           if (o$method == "FE") "fixed-effect" else "random-effects", if (o$method != "FE") sprintf(" (tau\u00b2 estimated by %s)", if (o$method == "DL") "the DerSimonian-Laird method" else "restricted maximum likelihood") else "",
                           if (o$method != "FE") "; a 95% prediction interval is reported" else ""),
                   if (ty %in% c("or", "rr")) "A continuity correction of 0.5 was added to all cells of studies with a zero cell." else "", adv_software()),
             refs = c("dersimonian_laird1986", "higgins_thompson2002", "viechtbauer2010"),
             notes = c(if (pf$k < 5 && o$method != "FE") "With fewer than 5 studies, tau\u00b2 and the random-effects CI are imprecise.", if (any(!k)) sprintf("%d row(s) with missing data were skipped.", sum(!k))))
}

# ---- mediation (linear) ----------------------------------------------------------------------
run_mediation <- function(d, roles, o) {
  dat <- data.frame(.x = adv_num(d[[roles$exposure]]), .m = adv_num(d[[roles$mediator]]), .y = adv_num(d[[roles$outcome]]))
  if (all(is.na(dat$.x))) dat$.x <- adv_binary(d[[roles$exposure]])
  covs <- roles$covariates %||% character(); if (length(covs)) dat <- cbind(dat, adv_predictors(d, covs))
  cc <- adv_complete(dat); dat <- cc$data
  cv <- if (length(covs)) paste("+", adv_rhs(covs)) else ""
  fm <- stats::as.formula(paste(".m ~ .x", cv)); fy <- stats::as.formula(paste(".y ~ .x + .m", cv)); ft <- stats::as.formula(paste(".y ~ .x", cv))
  est <- function(dd) { a <- stats::coef(stats::lm(fm, dd))[[".x"]]; cy <- stats::coef(stats::lm(fy, dd)); b <- cy[[".m"]]; cp <- cy[[".x"]]
    c(ACME = a * b, ADE = cp, Total = a * b + cp, `Proportion mediated` = a * b / (a * b + cp), a = a, b = b) }
  e0 <- est(dat); B <- as.integer(o$B)
  bs <- adv_with_seed(o$seed, t(replicate(B, est(dat[sample.int(nrow(dat), replace = TRUE), , drop = FALSE]))))
  ci <- apply(bs, 2, stats::quantile, c(0.025, 0.975), na.rm = TRUE)
  pboot <- function(j) { x <- bs[, j]; min(1, 2 * min(mean(x <= 0), mean(x >= 0))) }
  tab <- data.frame(Effect = c("Indirect effect (ACME, a \u00d7 b)", "Direct effect (ADE)", "Total effect", "Proportion mediated", "Path a (exposure \u2192 mediator)", "Path b (mediator \u2192 outcome)"),
                    Estimate = unname(e0), `CI lower` = ci[1, ], `CI upper` = ci[2, ], `p (bootstrap)` = c(vapply(1:3, pboot, 0), NA, vapply(5:6, pboot, 0)), check.names = FALSE, row.names = NULL)
  g <- ggplot2::ggplot(tab[1:3, ], ggplot2::aes(Estimate, factor(Effect, levels = rev(Effect)))) + ggplot2::geom_vline(xintercept = 0, linetype = 2, colour = "grey50") +
    ggplot2::geom_errorbar(ggplot2::aes(xmin = `CI lower`, xmax = `CI upper`), width = 0.2, orientation = "y") + ggplot2::geom_point(size = 3, colour = "#2166ac") +
    ggplot2::labs(x = sprintf("Effect on %s per unit of %s", roles$outcome, roles$exposure), y = NULL, title = "Mediation effects (95% bootstrap CI)") + adv_theme()
  adv_result("Mediation analysis",
             sprintf("Indirect effect through %s: %.3g (95%% CI %.3g to %.3g); direct effect %.3g (%.3g to %.3g); proportion mediated %.2f.", roles$mediator, e0[["ACME"]], ci[1, 1], ci[2, 1], e0[["ADE"]], ci[1, 2], ci[2, 2], e0[["Proportion mediated"]]),
             list(`Mediation effects` = tab), list(Effects = g),
             paste(sprintf("Mediation of the effect of %s on %s through %s was analysed with linear models for the mediator and the outcome%s; the indirect effect is the product of coefficients, equal to the average causal mediation effect under linearity and no exposure-mediator interaction (Imai et al. 2010). 95%% CIs are percentile intervals from %d bootstrap samples.",
                           roles$exposure, roles$outcome, roles$mediator, if (length(covs)) sprintf(" adjusted for %s", paste(covs, collapse = ", ")) else "", B), adv_software()),
             refs = c("imai2010"), notes = c(cc$note, "A causal interpretation needs no unmeasured confounding of exposure-outcome, mediator-outcome and exposure-mediator relations, and no mediator-outcome confounder affected by the exposure. Only continuous mediators and outcomes with linear models are supported here."))
}

# ---- registration ----------------------------------------------------------------------------
# Propensity score matching keeps its own step-by-step workspace (R/psm.R, ui_psm()): overlap,
# balance, effect, report, undo and hand-over of the matched data to the Data page.
adv_register("psm", "Propensity score matching (matching workspace)", "causal", workspace = "psm", needs_data = FALSE,
  run = function(d, roles, o) stop("Propensity score matching opens in its own workspace.", call. = FALSE),
  refs = c("rosenbaum1983", "austin2011"),
  help = "Matches each treated subject to similar untreated subjects on the propensity score, checks balance and estimates the effect in the treated. It opens in its own step-by-step workspace.")
adv_register("lmm_time", "Linear mixed model over time (follow-up visits)", "long",
  roles = list(role("id", "Subject ID", "any"), role("time", "Time / visit", "any"), role("outcome", "Outcome (continuous)", "num"),
               role("group", "Group (optional)", "cat", required = FALSE), role("covariates", "Covariates (optional)", "multi", required = FALSE)),
  options = list(opt_select("time_as", "Treat time as", c("Categorical (visits)" = "categorical", "Continuous (linear trend)" = "continuous")),
                 opt_select("random", "Random effects", c("Intercept per subject" = "intercept", "Intercept and slope (continuous time)" = "slope"))),
  run = run_lmm_time, example = function() list(data = lmm_example(), roles = list(id = "Subject", time = "Visit", outcome = "Score", group = "Treatment")))
adv_register("ancova", "ANCOVA: follow-up adjusted for baseline", "long",
  roles = list(role("outcome", "Follow-up value", "num"), role("baseline", "Baseline value", "num"), role("group", "Group", "cat"), role("covariates", "Other covariates (optional)", "multi", required = FALSE)),
  run = run_ancova, example = function() list(data = ancova_example(), roles = list(outcome = "SBP_week12", baseline = "SBP_baseline", group = "Treatment")))
adv_register("gee", "GEE (population-averaged, correlated data)", "long",
  roles = list(role("id", "Cluster / subject ID", "any"), role("outcome", "Outcome", "any"), role("predictors", "Predictors", "multi"), role("time", "Order within subject (optional)", "num", required = FALSE)),
  options = list(opt_select("family", "Outcome type", c("Continuous (gaussian)" = "gaussian", "Binary (logit)" = "binomial", "Count (log)" = "poisson")),
                 opt_select("corstr", "Working correlation", c("Exchangeable" = "exchangeable", "AR(1)" = "ar1", "Independence" = "independence", "Unstructured" = "unstructured")),
                 opt_text("event_value", "Value that counts as the event (binary; blank = automatic)", "")),
  run = run_gee, pkgs = "geepack", example = function() list(data = gee_example(), roles = list(id = "id", outcome = "wheeze", predictors = c("age", "smoke"), time = "age"), opts = list(family = "binomial")))
adv_register("glmm", "Mixed model for binary or count outcomes (GLMM)", "long",
  roles = list(role("id", "Cluster / subject ID", "any"), role("outcome", "Outcome (binary or count)", "any"), role("predictors", "Predictors", "multi")),
  options = list(opt_select("family", "Outcome type", c("Binary (logit)" = "binomial", "Count (log)" = "poisson")), opt_select("nagq", "Estimation", c("Laplace" = "laplace", "Adaptive quadrature (10 points)" = "agq")),
                 opt_text("event_value", "Value that counts as the event (binary; blank = automatic)", "")),
  run = run_glmm, pkgs = "lme4", example = function() list(data = gee_example(), roles = list(id = "id", outcome = "wheeze", predictors = c("age", "smoke"))))
adv_register("mi_regression", "Regression with multiple imputation (mice)", "miss",
  roles = list(role("outcome", "Outcome (not for Cox)", "any", required = FALSE), role("time", "Time (Cox)", "num", required = FALSE), role("event", "Event (Cox)", "any", required = FALSE),
               role("predictors", "Predictors", "multi"), role("auxiliary", "Auxiliary variables for imputation only (optional)", "multi", required = FALSE)),
  options = list(opt_select("model", "Model", c("Linear" = "linear", "Logistic" = "logistic", "Poisson" = "poisson", "Cox" = "cox")),
                 opt_num("m", "Imputed datasets (0 = % of incomplete rows, at least 5)", 0, 0, 200, 1), opt_num("maxit", "Iterations", 10, 5, 50, 1),
                 opt_text("event_value", "Value that counts as the event (logistic; blank = automatic)", ""), opt_num("seed", "Random seed", 2026, 1, NA, 1)),
  run = run_mi_regression, pkgs = "mice", example = function() list(data = mi_example(), roles = list(outcome = "chl", predictors = c("age", "bmi", "hyp"))))
adv_register("iptw", "Inverse probability weighting (IPTW)", "causal",
  roles = list(role("treatment", "Treatment / exposure (yes/no)", "any"), role("confounders", "Confounders", "multi"), role("outcome", "Outcome (optional)", "any", required = FALSE),
               role("time", "Time (survival outcome; optional)", "num", required = FALSE), role("event", "Event (survival outcome; optional)", "any", required = FALSE)),
  options = list(opt_select("estimand", "Estimand", c("ATE (whole population)" = "ATE", "ATT (the treated)" = "ATT")), opt_check("stabilised", "Stabilised weights (ATE)", TRUE),
                 opt_num("trim", "Truncate weights at percentile (0 = no)", 0, 0, 10, 0.5), opt_select("outcome_type", "Outcome type", c("Continuous" = "continuous", "Binary" = "binary")),
                 opt_text("treated_value", "Value that means treated (blank = automatic)", "")),
  run = run_iptw, example = function() list(data = iptw_example(), roles = list(treatment = "treat", confounders = c("age", "educ", "race", "married", "re74"), outcome = "re78")))
adv_register("tost", "Equivalence test (TOST)", "other",
  roles = list(role("value", "Values (or first measurement if paired)", "num"), role("group", "Group (two groups; unpaired)", "cat", required = FALSE), role("value2", "Second measurement (paired)", "num", required = FALSE)),
  options = list(opt_select("design", "Design", c("Two independent groups" = "unpaired", "Paired" = "paired")), opt_num("lower", "Lower equivalence bound", -1, NA, NA, NA),
                 opt_num("upper", "Upper equivalence bound", 1, NA, NA, NA), opt_num("alpha", "Alpha (each one-sided test)", 0.05, 0.001, 0.25, 0.005), opt_check("welch", "Welch (unequal SDs)", TRUE)),
  run = run_tost, example = function() list(data = tost_example(), roles = list(value = "Value", group = "Method"), opts = list(lower = -3, upper = 3)))
adv_register("meta_analysis", "Meta-analysis (fixed / random effects, forest plot)", "other",
  roles = list(role("study", "Study label", "any"), role("yi", "Effect (generic input)", "num", required = FALSE), role("sei", "Standard error (generic)", "num", required = FALSE),
               role("m1", "Mean, group 1", "num", required = FALSE), role("sd1", "SD, group 1", "num", required = FALSE), role("n1", "n, group 1", "num", required = FALSE),
               role("m2", "Mean, group 2", "num", required = FALSE), role("sd2", "SD, group 2", "num", required = FALSE), role("n2", "n, group 2", "num", required = FALSE),
               role("e1", "Events, group 1", "num", required = FALSE), role("e2", "Events, group 2", "num", required = FALSE)),
  options = list(opt_select("input", "Data per study", c("Means, SDs, n \u2192 standardised mean difference" = "smd", "Means, SDs, n \u2192 mean difference" = "md",
                                                          "Events and n \u2192 odds ratio" = "or", "Events and n \u2192 risk ratio" = "rr", "Effect and SE (generic)" = "generic")),
                 opt_select("method", "Model", c("Random effects (REML)" = "REML", "Random effects (DerSimonian-Laird)" = "DL", "Fixed effect" = "FE")),
                 opt_text("generic_label", "Name of the effect (generic)", "Effect"), opt_check("generic_log", "Generic effects are logs (show exponentiated)", FALSE)),
  run = run_meta, example = function() list(data = meta_example(), roles = list(study = "Study", e1 = "tpos", n1 = "n_treated", e2 = "cpos", n2 = "n_control"), opts = list(input = "or")))
adv_register("mediation", "Mediation analysis (indirect effect)", "causal",
  roles = list(role("exposure", "Exposure / treatment", "any"), role("mediator", "Mediator (continuous)", "num"), role("outcome", "Outcome (continuous)", "num"),
               role("covariates", "Covariates (optional)", "multi", required = FALSE)),
  options = list(opt_num("B", "Bootstrap samples", 1000, 200, 10000, 100), opt_num("seed", "Random seed", 2026, 1, NA, 1)),
  run = run_mediation, example = function() list(data = mediation_example(), roles = list(exposure = "treat", mediator = "job_seek", outcome = "depress2", covariates = c("econ_hard", "age"))))

# ---- examples ----------------------------------------------------------------------------------
# Simulated: two-arm trial with four visits
lmm_example <- function() adv_with_seed(3, { n <- 40; tr <- rep(c("Placebo", "Drug"), each = n / 2); b0 <- stats::rnorm(n, 50, 8)
  do.call(rbind, lapply(0:3, function(v) data.frame(Subject = sprintf("S%02d", seq_len(n)), Treatment = tr, Visit = sprintf("Week %d", 4 * v),
    Score = round(b0 - v * ifelse(tr == "Drug", 3, 1) + stats::rnorm(n, 0, 3), 1))))[sample(160, 152), ] })
# Simulated: blood pressure trial, baseline and week 12
ancova_example <- function() adv_with_seed(4, { n <- 60; Treatment <- rep(c("Placebo", "Drug"), each = 30); base <- round(stats::rnorm(n, 150, 12))
  data.frame(Treatment, SBP_baseline = base, SBP_week12 = round(40 + 0.75 * base - ifelse(Treatment == "Drug", 8, 0) + stats::rnorm(n, 0, 8))) })
# geepack::ohio-like simulated wheeze data (children followed from age 7 to 10)
gee_example <- function() adv_with_seed(8, { n <- 150; smoke <- stats::rbinom(n, 1, 0.35); u <- stats::rnorm(n, 0, 1.2)
  do.call(rbind, lapply(7:10, function(a) data.frame(id = seq_len(n), age = a, smoke = smoke, wheeze = stats::rbinom(n, 1, stats::plogis(-1.6 - 0.12 * (a - 8.5) + 0.3 * smoke + u))))) })
# mice::nhanes2 (van Buuren; 25 people, age group, BMI, hypertension, cholesterol, with missing values)
mi_example <- function() { if (requireNamespace("mice", quietly = TRUE)) { x <- mice::nhanes2; data.frame(age = as.character(x$age), bmi = x$bmi, hyp = as.character(x$hyp), chl = x$chl) }
  else data.frame(age = c("20-39", "40-59", "60-99"), bmi = c(22, NA, 27), hyp = c("no", "yes", NA), chl = c(187, NA, 238)) }
# MatchIt-style simulated job-training data (structure as Lalonde; values simulated)
iptw_example <- function() adv_with_seed(9, { n <- 500; age <- round(stats::rnorm(n, 30, 9)); educ <- round(stats::rnorm(n, 11, 2)); race <- sample(c("black", "hispan", "white"), n, TRUE, c(0.4, 0.15, 0.45))
  married <- stats::rbinom(n, 1, 0.35); re74 <- round(pmax(0, stats::rnorm(n, 4000, 5000)))
  treat <- stats::rbinom(n, 1, stats::plogis(-1 - 0.03 * (age - 30) + 1.2 * (race == "black") - 0.5 * married - 0.0001 * re74))
  re78 <- round(pmax(0, 3000 + 1500 * treat + 0.5 * re74 + 150 * (educ - 11) + stats::rnorm(n, 0, 4000)))
  data.frame(treat, age, educ, race, married, re74, re78) })
# Simulated: two measurement methods expected to agree
tost_example <- function() adv_with_seed(12, data.frame(Method = rep(c("Reference", "New"), each = 25), Value = round(c(stats::rnorm(25, 100, 5), stats::rnorm(25, 100.4, 5)), 1)))
# Simulated: 10 small randomised experiments reporting events per arm
meta_example <- function() adv_with_seed(31, { k <- 10; n1 <- sample(40:200, k); n2 <- sample(40:200, k); p2 <- stats::runif(k, 0.15, 0.35)
  lor <- stats::rnorm(k, -0.4, 0.25); p1 <- stats::plogis(stats::qlogis(p2) + lor)
  data.frame(Study = sprintf("Study %d", seq_len(k)), tpos = stats::rbinom(k, n1, p1), n_treated = n1, cpos = stats::rbinom(k, n2, p2), n_control = n2) })
# Simulated: job-loss intervention (structure as the JOBS II study; values simulated)
mediation_example <- function() adv_with_seed(21, { n <- 400; treat <- stats::rbinom(n, 1, 0.5); econ_hard <- round(stats::runif(n, 1, 5), 1); age <- round(stats::rnorm(n, 37, 10))
  job_seek <- round(3.7 + 0.2 * treat - 0.05 * econ_hard + stats::rnorm(n, 0, 0.8), 2); depress2 <- round(2.2 - 0.25 * job_seek - 0.04 * treat + 0.06 * econ_hard + stats::rnorm(n, 0, 0.6), 2)
  data.frame(treat, econ_hard, age, job_seek, depress2) })
