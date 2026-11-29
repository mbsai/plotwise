# Analyses -----------------------------------------------------------------------
# run_analysis() returns a uniform result list that the UI, plots and guidance use:
#   test, label, summary (plain-language sentences), report (how to write it up),
#   main (data.frame), posthoc (data.frame: group1, group2, ..., p_adj) or NULL,
#   descriptives, p, significant, effect, extra, power_hint

describe_groups <- function(long) {
  do.call(rbind, lapply(split(long$value, long$group), function(x) {
    n <- length(x); m <- mean(x); s <- if (n > 1) stats::sd(x) else NA
    se <- s / sqrt(n); tq <- if (n > 1) stats::qt(0.975, n - 1) else NA
    q <- stats::quantile(x, c(0.25, 0.75), names = FALSE)
    data.frame(n = n, Mean = m, SD = s, SEM = se, `CI lower` = m - tq * se,
               `CI upper` = m + tq * se, Median = stats::median(x), Q1 = q[1], Q3 = q[2],
               Min = min(x), Max = max(x), check.names = FALSE)
  })) |> (\(d) cbind(Group = levels(long$group), d, row.names = NULL))()
}

effect_label <- function(value, type) {
  a <- abs(value)
  cuts <- switch(type, d = c(0.2, 0.5, 0.8), r = c(0.1, 0.3, 0.5), eta = c(0.01, 0.06, 0.14),
                 w = c(0.1, 0.3, 0.5))
  if (is.na(a)) return("")
  if (a < cuts[1]) "negligible" else if (a < cuts[2]) "small" else if (a < cuts[3]) "medium" else "large"
}

sig_sentence <- function(p, alpha = 0.05) {
  if (is.na(p)) return("")
  if (p < alpha) sprintf("This is statistically significant (%s < %s).", p_phrase(p), alpha)
  else sprintf("This is not statistically significant (%s).", p_phrase(p))
}

ns_caution <- "A non-significant result does not prove the groups are the same: the study may be too small to detect a real difference. A power analysis shows how many subjects you would need."
sig_caution <- "Statistically significant does not automatically mean clinically or biologically important. Look at the size of the difference and its 95% confidence interval."

new_result <- function(test, ...) {
  r <- list(test = test, label = TESTS[[test]]$label, summary = character(), report = "",
            main = NULL, posthoc = NULL, descriptives = NULL, p = NA_real_,
            significant = NA, effect = NULL, extra = list(), power_hint = NULL)
  utils::modifyList(r, list(...))
}

# Run the selected analysis on a table.
# @param opts list: alpha, mu (one-sample hypothetical value), scale (PCA)
run_analysis_impl <- function(tbl, test, opts = list()) {
  alpha <- opts$alpha %||% 0.05
  if (identical(tbl$type, "nested")) {
    options(plotwise.data_dec = data_decimals(list(data = tbl$data[3])))
    res <- run_nested(tbl, test, opts)
    res$alpha <- alpha
    if (!is.na(res$p)) res$significant <- res$p < alpha
    res$checks <- tryCatch(advise(tbl, goal_for_test(test))$checks, error = function(e) NULL)
    return(res)
  }
  dz <- table_design(tbl)
  if (isTRUE(dz$declared) && identical(dz$value, "subsample") && !identical(test, "describe")) {
    reason <- trimws(opts$override_reason %||% "")
    if (!nzchar(reason)) stop(sprintf("You said several values come from the same %s. Convert this table to a Nested table (Group, Unit, Value) so each %s counts once, or give a reason to analyse the values as if they were independent.",
                                       dz$unit_name, dz$unit_name), call. = FALSE)
  }
  options(plotwise.data_dec = data_decimals(tbl))
  res <- switch(test,
    boot_diff = run_boot(tbl, opts, alpha),
    boot_cor = run_boot_cor(tbl, opts, alpha),
    roc = run_roc(tbl, alpha, opts),
    roc_compare = run_roc_compare(tbl, opts, alpha),
    bland_altman = run_bland_altman(tbl, alpha),
    icc = run_icc(tbl, opts, alpha),
    cohens_kappa = run_cohens_kappa(tbl, opts, alpha),
    cronbach_alpha = run_cronbach_alpha(tbl, alpha),
    mcnemar = run_mcnemar(tbl, alpha),
    goodness_of_fit = run_goodness_of_fit(tbl, opts, alpha),
    cochran_armitage = run_cochran_armitage(tbl, alpha),
    diag_2x2 = run_diag_2x2(tbl, alpha),
    twoway_rm = run_twoway_rm(tbl, alpha, opts),
    rmst = run_rmst(tbl, opts, alpha),
    volcano = run_volcano(tbl, opts, alpha),
    dose_response = run_dose(tbl, opts, alpha),
    multi_cox = run_multi_cox(tbl, alpha),
    poisson_reg = run_poisson(tbl, alpha),
    negbin_reg = run_negbin(tbl, alpha),
    ordinal_reg = run_ordinal(tbl, alpha),
    switch(TESTS[[test]]$family,
      column = run_column(tbl, test, opts, alpha),
      xy = run_xy(tbl, test, alpha),
      grouped = run_twoway(tbl, test, alpha, opts),
      survival = run_survival(tbl, test, alpha, opts),
      contingency = run_contingency(tbl, test, alpha, opts),
      multivariable = run_pca(tbl, opts),
      dataset = if (test == "logistic") run_logistic(tbl, alpha, opts) else run_multi_linreg(tbl, alpha)
    )
  )
  res$alpha <- alpha
  if (!is.na(res$p)) res$significant <- res$p < alpha
  adv_checks <- tryCatch(advise(tbl, goal_for_test(test))$checks, error = function(e) NULL)
  res$checks <- if (tbl$type == "dataset" && !is.null(res$checks))      # the model's own checks, after the independence check
    rbind(adv_checks[grepl("^Independence", adv_checks$check), , drop = FALSE], res$checks) else adv_checks
  if (isTRUE(dz$declared) && identical(dz$value, "subsample") && test != "describe") {
    n <- nrow(column_long(tbl))
    res$override <- list(reason = trimws(opts$override_reason), level = "subsample", n_values = n, n_units = NA_integer_)
    res$summary <- c(sprintf("Warning: these %d %s are analysed as independent although you said several come from the same %s (pseudoreplication). Reason given: \"%s\".",
                             n, plural_word(n, dz$sub_name), dz$unit_name, trimws(opts$override_reason)), res$summary)
    res$report <- paste(sprintf("[Caution: this analysis treats %d %s as independent observations although several come from the same %s (pseudoreplication; reason given: \"%s\").]",
                                n, plural_word(n, dz$sub_name), dz$unit_name, trimws(opts$override_reason)), res$report)
  }
  if (test == "boot_cor") {
    l <- xy_long(tbl)
    res$checks <- rbind(res$checks, boot_conditions(split(l$y, l$series), unit = "series (XY pairs)", include_indep = FALSE))
  }
  res
}

goal_for_test <- function(test) {
  switch(test, describe = "describe", one_sample_t = , one_sample_wilcox = "one_sample",
         anova_dunnett = "compare_control", bland_altman = "agreement", icc = "icc", cronbach_alpha = "cronbach_alpha",
         pearson = , spearman = , kendall = , boot_cor = "correlation", linreg = "regression",
         dose_response = "dose_response",
         chisq = , fisher = "association", mcnemar = "paired_cat", goodness_of_fit = "goodness_of_fit",
         cochran_armitage = "trend", diag_2x2 = "diagnostic_2x2", cohens_kappa = "agreement_cat",
         pca = "pca", volcano = "volcano",
         multi_linreg = , logistic = , multi_cox = , poisson_reg = , negbin_reg = , ordinal_reg = "regression_multi",
         roc = "roc", roc_compare = "roc_compare", boot_diff = "estimate",
         twoway_anova = , twoway_log = , twoway_rm = "twoway",
         km_logrank = , km_gehan = "km", reverse_km = "followup", rmst = "rmst", "compare")
}

`%||%` <- function(a, b) if (is.null(a)) b else a

# Column tests ---------------------------------------------------------------------

run_column <- function(tbl, test, opts, alpha) {
  if (test %in% c("paired_t", "wilcoxon_paired", "rm_anova", "friedman")) tbl$paired <- TRUE
  long <- column_long(tbl)
  desc <- describe_groups(long)
  g <- split(long$value, long$group)
  nm <- names(g)

  if (test == "describe") {
    norm <- vapply(g, safe_shapiro, numeric(1))
    desc$`Normality p (Shapiro-Wilk)` <- norm
    s <- sprintf("%s: mean %s (SD %s), median %s, n = %d.", desc$Group, fmt_num(desc$Mean),
                 fmt_num(desc$SD), fmt_num(desc$Median), desc$n)
    return(new_result(test, descriptives = desc, main = NULL, summary = s,
                      report = paste(sprintf("%s: %s \u00b1 %s (mean \u00b1 SD, n = %d)", desc$Group,
                                             fmt_num(desc$Mean), fmt_num(desc$SD), desc$n), collapse = "; ")))
  }

  if (test %in% c("one_sample_t", "one_sample_wilcox")) {
    mu <- opts$mu %||% 0
    x <- g[[1]]
    if (test == "one_sample_t") {
      tt <- stats::t.test(x, mu = mu)
      d <- (mean(x) - mu) / stats::sd(x)
      main <- data.frame(Group = nm[1], `Hypothetical value` = mu, Mean = mean(x),
                         `Difference` = mean(x) - mu, `CI lower` = tt$conf.int[1] - mu,
                         `CI upper` = tt$conf.int[2] - mu, t = unname(tt$statistic),
                         df = unname(tt$parameter), `p value` = tt$p.value,
                         `Cohen's d` = d, check.names = FALSE)
      s <- c(sprintf("The mean of %s (%s) differs from %s by %s (95%% CI %s to %s).", nm[1],
                     fmt_num(mean(x)), fmt_num(mu), fmt_num(mean(x) - mu),
                     fmt_num(tt$conf.int[1] - mu), fmt_num(tt$conf.int[2] - mu)),
             sig_sentence(tt$p.value, alpha))
      rep <- sprintf("A one-sample t test showed that %s (M = %s, SD = %s) %s from %s, t(%d) = %.2f, %s, d = %.2f.",
                     nm[1], fmt_num(mean(x)), fmt_num(stats::sd(x)),
                     if (tt$p.value < alpha) "differed significantly" else "did not differ significantly",
                     fmt_num(mu), as.integer(tt$parameter), tt$statistic, p_phrase(tt$p.value), d)
      return(new_result(test, main = main, descriptives = desc, p = tt$p.value, summary = s, report = rep,
                        effect = list(name = "Cohen's d", value = d, size = effect_label(d, "d"))))
    }
    wt <- suppressWarnings(stats::wilcox.test(x, mu = mu))
    main <- data.frame(Group = nm[1], `Hypothetical value` = mu, Median = stats::median(x),
                       V = unname(wt$statistic), `p value` = wt$p.value, check.names = FALSE)
    s <- c(sprintf("The median of %s (%s) compared with %s.", nm[1], fmt_num(stats::median(x)), fmt_num(mu)),
           sig_sentence(wt$p.value, alpha))
    rep <- sprintf("A Wilcoxon signed-rank test showed that the median of %s (%s) %s from %s, V = %s, %s.",
                   nm[1], fmt_num(stats::median(x)),
                   if (wt$p.value < alpha) "differed significantly" else "did not differ significantly",
                   fmt_num(mu), fmt_num(wt$statistic), p_phrase(wt$p.value))
    return(new_result(test, main = main, descriptives = desc, p = wt$p.value, summary = s, report = rep))
  }

  if (length(g) < 2) stop("This test needs at least two groups with data.")

  if (test %in% c("welch_t", "student_t", "mann_whitney", "paired_t", "wilcoxon_paired")) {
    if (length(g) > 2) stop("This test compares exactly two groups. You have ", length(g),
                            ". Use ANOVA / Kruskal-Wallis, or delete extra columns.")
    a <- g[[1]]; b <- g[[2]]
    if (test %in% c("welch_t", "student_t")) {
      tt <- stats::t.test(b, a, var.equal = test == "student_t")
      sp <- sqrt(((length(a) - 1) * stats::var(a) + (length(b) - 1) * stats::var(b)) / (length(a) + length(b) - 2))
      d <- (mean(b) - mean(a)) / sp
      diff <- mean(b) - mean(a)
      main <- data.frame(Comparison = sprintf("%s vs %s", nm[2], nm[1]),
                         "Difference (B \u2212 A)" = diff, `CI lower` = tt$conf.int[1], `CI upper` = tt$conf.int[2],
                         t = unname(tt$statistic), df = unname(tt$parameter), `p value` = tt$p.value,
                         `Cohen's d` = d, check.names = FALSE)
      dir <- if (diff > 0) "higher" else "lower"
      s <- c(sprintf("The mean of %s (%s) was %s %s than %s (%s).", nm[2], fmt_num(mean(b)),
                     fmt_num(abs(diff)), dir, nm[1], fmt_num(mean(a))),
             sprintf("95%% confidence interval of the difference: %s to %s.", fmt_num(tt$conf.int[1]), fmt_num(tt$conf.int[2])),
             sig_sentence(tt$p.value, alpha),
             sprintf("Effect size: Cohen's d = %.2f (%s).", d, effect_label(d, "d")),
             if (tt$p.value < alpha) sig_caution else ns_caution)
      rep <- sprintf("An unpaired t test%s showed that %s (M = %s, SD = %s) was %s %s than %s (M = %s, SD = %s); difference = %s, 95%% CI [%s, %s], t(%s) = %.2f, %s, d = %.2f.",
                     if (test == "welch_t") " with Welch's correction" else "",
                     nm[2], fmt_num(mean(b)), fmt_num(stats::sd(b)),
                     if (tt$p.value < alpha) "significantly" else "not significantly", dir,
                     nm[1], fmt_num(mean(a)), fmt_num(stats::sd(a)), fmt_num(diff),
                     fmt_num(tt$conf.int[1]), fmt_num(tt$conf.int[2]), fmt_num(tt$parameter, 3),
                     tt$statistic, p_phrase(tt$p.value), d)
      post <- data.frame(group1 = nm[1], group2 = nm[2], p_adj = tt$p.value)
      return(new_result(test, main = main, descriptives = desc, p = tt$p.value, summary = s,
                        report = rep, posthoc = post,
                        effect = list(name = "Cohen's d", value = d, size = effect_label(d, "d")),
                        power_hint = list(design = "two_means", mean1 = mean(a), mean2 = mean(b), sd = sp)))
    }
    if (test == "mann_whitney") {
      wt <- suppressWarnings(stats::wilcox.test(b, a, conf.int = TRUE, exact = NULL))
      z <- stats::qnorm(wt$p.value / 2)
      r <- abs(z) / sqrt(length(a) + length(b))
      main <- data.frame(Comparison = sprintf("%s vs %s", nm[2], nm[1]),
                         `Median A` = stats::median(a), `Median B` = stats::median(b),
                         `Hodges-Lehmann difference` = unname(wt$estimate),
                         `CI lower` = wt$conf.int[1], `CI upper` = wt$conf.int[2],
                         U = unname(wt$statistic), `p value` = wt$p.value, `Effect size r` = r,
                         check.names = FALSE)
      s <- c(sprintf("Median of %s = %s; median of %s = %s.", nm[1], fmt_num(stats::median(a)),
                     nm[2], fmt_num(stats::median(b))),
             sig_sentence(wt$p.value, alpha),
             sprintf("Effect size r = %.2f (%s).", r, effect_label(r, "r")),
             "The Mann-Whitney test compares the ranks of values. It does not assume a normal distribution.",
             if (wt$p.value < alpha) sig_caution else ns_caution)
      rep <- sprintf("A Mann-Whitney test indicated that values in %s (Mdn = %s) were %s different from %s (Mdn = %s), U = %s, %s, r = %.2f.",
                     nm[2], fmt_num(stats::median(b)), if (wt$p.value < alpha) "significantly" else "not significantly",
                     nm[1], fmt_num(stats::median(a)), fmt_num(wt$statistic), p_phrase(wt$p.value), r)
      return(new_result(test, main = main, descriptives = desc, p = wt$p.value, summary = s, report = rep,
                        posthoc = data.frame(group1 = nm[1], group2 = nm[2], p_adj = wt$p.value),
                        effect = list(name = "r", value = r, size = effect_label(r, "r"))))
    }
    # paired
    dif <- b - a
    if (test == "paired_t") {
      tt <- stats::t.test(b, a, paired = TRUE)
      dz <- mean(dif) / stats::sd(dif)
      main <- data.frame(Comparison = sprintf("%s vs %s", nm[2], nm[1]), Pairs = length(dif),
                         `Mean of differences` = mean(dif), `CI lower` = tt$conf.int[1], `CI upper` = tt$conf.int[2],
                         t = unname(tt$statistic), df = unname(tt$parameter), `p value` = tt$p.value,
                         `Cohen's dz` = dz, check.names = FALSE)
      s <- c(sprintf("On average, values changed by %s from %s to %s (95%% CI %s to %s), across %d pairs.",
                     fmt_num(mean(dif)), nm[1], nm[2], fmt_num(tt$conf.int[1]), fmt_num(tt$conf.int[2]), length(dif)),
             sig_sentence(tt$p.value, alpha),
             sprintf("Effect size: dz = %.2f (%s).", dz, effect_label(dz, "d")),
             if (tt$p.value < alpha) sig_caution else ns_caution)
      rep <- sprintf("A paired t test showed a %s change from %s to %s, mean difference = %s, 95%% CI [%s, %s], t(%d) = %.2f, %s, dz = %.2f.",
                     if (tt$p.value < alpha) "significant" else "non-significant", nm[1], nm[2], fmt_num(mean(dif)),
                     fmt_num(tt$conf.int[1]), fmt_num(tt$conf.int[2]), as.integer(tt$parameter),
                     tt$statistic, p_phrase(tt$p.value), dz)
      return(new_result(test, main = main, descriptives = desc, p = tt$p.value, summary = s, report = rep,
                        posthoc = data.frame(group1 = nm[1], group2 = nm[2], p_adj = tt$p.value),
                        effect = list(name = "dz", value = dz, size = effect_label(dz, "d")),
                        power_hint = list(design = "paired", diff = mean(dif), sd = stats::sd(dif))))
    }
    wt <- suppressWarnings(stats::wilcox.test(b, a, paired = TRUE))
    z <- stats::qnorm(wt$p.value / 2); r <- abs(z) / sqrt(length(dif))
    main <- data.frame(Comparison = sprintf("%s vs %s", nm[2], nm[1]), Pairs = length(dif),
                       `Median of differences` = stats::median(dif), V = unname(wt$statistic),
                       `p value` = wt$p.value, `Effect size r` = r, check.names = FALSE)
    s <- c(sprintf("Median change from %s to %s: %s (%d pairs).", nm[1], nm[2], fmt_num(stats::median(dif)), length(dif)),
           sig_sentence(wt$p.value, alpha),
           if (wt$p.value < alpha) sig_caution else ns_caution)
    rep <- sprintf("A Wilcoxon matched-pairs signed-rank test showed a %s change from %s to %s (median difference = %s), V = %s, %s, r = %.2f.",
                   if (wt$p.value < alpha) "significant" else "non-significant", nm[1], nm[2],
                   fmt_num(stats::median(dif)), fmt_num(wt$statistic), p_phrase(wt$p.value), r)
    return(new_result(test, main = main, descriptives = desc, p = wt$p.value, summary = s, report = rep,
                      posthoc = data.frame(group1 = nm[1], group2 = nm[2], p_adj = wt$p.value),
                      effect = list(name = "r", value = r, size = effect_label(r, "r"))))
  }

  # 3+ groups ------------------------------------------------------------------
  k <- length(g); N <- nrow(long)
  ph <- opts$posthoc
  if (test == "anova") {
    ph_mode <- if (identical(ph, "dunnett")) "dunnett" else if (identical(ph, "none")) "none" else "tukey"
    if (ph_mode == "dunnett") {
      lv <- levels(long$group)
      ref_lvl <- opts$control_group %||% lv[1]
      if (!ref_lvl %in% lv) ref_lvl <- lv[1]
      long$group <- stats::relevel(long$group, ref = ref_lvl)
    }
    fit <- stats::aov(value ~ group, data = long)
    tab <- summary(fit)[[1]]
    Fv <- tab$`F value`[1]; p <- tab$`Pr(>F)`[1]
    eta <- tab$`Sum Sq`[1] / sum(tab$`Sum Sq`)
    main <- data.frame(Source = c("Between groups", "Within groups (residual)"),
                       SS = tab$`Sum Sq`, df = tab$Df, MS = tab$`Mean Sq`,
                       F = c(Fv, NA), `p value` = c(p, NA), check.names = FALSE)
    post <- NULL; post_name <- NULL; ctrl_used <- NULL
    if (ph_mode == "tukey") {
      tk <- stats::TukeyHSD(fit)$group
      pr <- tukey_pairs(rownames(tk), levels(long$group))
      post <- data.frame(group1 = pr[, 2], group2 = pr[, 1], `Mean diff` = tk[, "diff"],
                         `CI lower` = tk[, "lwr"], `CI upper` = tk[, "upr"], p_adj = tk[, "p adj"],
                         check.names = FALSE, row.names = NULL)
      post_name <- "Tukey's multiple comparisons"
    } else if (ph_mode == "dunnett") {
      post <- dunnett_posthoc(fit, long, ref_lvl, alpha)
      post_name <- sprintf("Dunnett's comparisons vs '%s'", ref_lvl)
      ctrl_used <- ref_lvl
    }
    resid_p <- safe_shapiro(stats::residuals(fit))
    res <- anova_like_result(test, main, post, desc, p, alpha,
                             sprintf("One-way ANOVA: F(%d, %d) = %.2f, %s, \u03b7\u00b2 = %.2f.",
                                     tab$Df[1], tab$Df[2], Fv, p_phrase(p), eta),
                             list(name = "\u03b7\u00b2 (eta squared)", value = eta, size = effect_label(eta, "eta")),
                             post_name)
    res$extra$residual_normality_p <- resid_p
    res$extra$posthoc_mode <- ph_mode
    if (!is.null(ctrl_used)) res$extra$control <- ctrl_used
    res$power_hint <- list(design = "anova", k = k, means = vapply(g, mean, numeric(1)),
                           sd = sqrt(tab$`Mean Sq`[2]))
    return(res)
  }
  if (test == "anova_dunnett") {
    lv <- levels(long$group)
    ref_lvl <- opts$control_group %||% lv[1]
    if (!ref_lvl %in% lv) ref_lvl <- lv[1]
    long$group <- stats::relevel(long$group, ref = ref_lvl)
    fit <- stats::aov(value ~ group, data = long)
    tab <- summary(fit)[[1]]
    Fv <- tab$`F value`[1]; p <- tab$`Pr(>F)`[1]
    eta <- tab$`Sum Sq`[1] / sum(tab$`Sum Sq`)
    main <- data.frame(Source = c("Between groups", "Within groups (residual)"),
                       SS = tab$`Sum Sq`, df = tab$Df, MS = tab$`Mean Sq`,
                       F = c(Fv, NA), `p value` = c(p, NA), check.names = FALSE)
    do_ph <- !identical(ph, "none")
    post <- if (do_ph) dunnett_posthoc(fit, long, ref_lvl, alpha) else NULL
    post_name <- if (do_ph) sprintf("Dunnett's comparisons vs '%s'", ref_lvl) else NULL
    res <- anova_like_result(test, main, post, desc, p, alpha,
                             sprintf("One-way ANOVA: F(%d, %d) = %.2f, %s, \u03b7\u00b2 = %.2f.",
                                     tab$Df[1], tab$Df[2], Fv, p_phrase(p), eta),
                             list(name = "\u03b7\u00b2 (eta squared)", value = eta, size = effect_label(eta, "eta")),
                             post_name)
    res$extra$control <- ref_lvl
    res$power_hint <- list(design = "anova", k = k, means = vapply(g, mean, numeric(1)),
                           sd = sqrt(tab$`Mean Sq`[2]))
    return(res)
  }
  if (test == "welch_anova") {
    ow <- stats::oneway.test(value ~ group, data = long, var.equal = FALSE)
    main <- data.frame(Test = "Welch's ANOVA", F = unname(ow$statistic), `df num` = unname(ow$parameter[1]),
                       `df den` = unname(ow$parameter[2]), `p value` = ow$p.value, check.names = FALSE)
    do_ph <- !identical(ph, "none")
    post <- if (do_ph) {
      gh <- rstatix::games_howell_test(long, value ~ group)
      data.frame(group1 = gh$group1, group2 = gh$group2, `Mean diff` = gh$estimate,
                 `CI lower` = gh$conf.low, `CI upper` = gh$conf.high, p_adj = gh$p.adj,
                 check.names = FALSE)
    } else NULL
    return(anova_like_result(test, main, post, desc, ow$p.value, alpha,
                             sprintf("Welch's ANOVA: F(%d, %.1f) = %.2f, %s.", as.integer(ow$parameter[1]),
                                     ow$parameter[2], ow$statistic, p_phrase(ow$p.value)),
                             NULL, if (do_ph) "Games-Howell comparisons" else NULL))
  }
  if (test == "kruskal") {
    kt <- stats::kruskal.test(value ~ group, data = long)
    H <- unname(kt$statistic)
    eps <- max(0, (H - k + 1) / (N - k))
    main <- data.frame(Test = "Kruskal-Wallis", H = H, df = unname(kt$parameter), `p value` = kt$p.value,
                       "\u03b7\u00b2[H]" = eps, check.names = FALSE)
    do_ph <- !identical(ph, "none")
    post <- if (do_ph) {
      dt <- rstatix::dunn_test(long, value ~ group, p.adjust.method = "holm")
      data.frame(group1 = dt$group1, group2 = dt$group2, z = dt$statistic,
                 `p (unadjusted)` = dt$p, p_adj = dt$p.adj, check.names = FALSE)
    } else NULL
    return(anova_like_result(test, main, post, desc, kt$p.value, alpha,
                             sprintf("Kruskal-Wallis test: H(%d) = %.2f, %s.", as.integer(kt$parameter), H, p_phrase(kt$p.value)),
                             list(name = "\u03b7\u00b2[H]", value = eps, size = effect_label(eps, "eta")),
                             if (do_ph) "Dunn's comparisons (Holm-adjusted)" else NULL))
  }
  if (test == "rm_anova") {
    long$subject <- factor(long$subject)
    at <- rstatix::anova_test(long, dv = value, wid = subject, within = group)
    tab <- rstatix::get_anova_table(at, correction = "GG")
    p <- tab$p[1]
    main <- data.frame(Effect = "Treatment (within subjects)", DFn = tab$DFn[1], DFd = tab$DFd[1],
                       F = tab$F[1], `p value` = p, "Generalised \u03b7\u00b2" = tab$ges[1], check.names = FALSE)
    do_ph <- !identical(ph, "none")
    post <- if (do_ph) {
      pw <- rstatix::pairwise_t_test(long, value ~ group, paired = TRUE, p.adjust.method = "holm")
      data.frame(group1 = pw$group1, group2 = pw$group2, t = pw$statistic,
                 `p (unadjusted)` = pw$p, p_adj = pw$p.adj, check.names = FALSE)
    } else NULL
    return(anova_like_result(test, main, post, desc, p, alpha,
                             sprintf("Repeated-measures ANOVA (Greenhouse-Geisser corrected): F(%s, %s) = %.2f, %s.",
                                     fmt_num(tab$DFn[1]), fmt_num(tab$DFd[1]), tab$F[1], p_phrase(p)),
                             list(name = "Generalised \u03b7\u00b2", value = tab$ges[1], size = effect_label(tab$ges[1], "eta")),
                             if (do_ph) "Paired t tests (Holm-adjusted)" else NULL))
  }
  if (test == "friedman") {
    long$subject <- factor(long$subject)
    ft <- stats::friedman.test(value ~ group | subject, data = long)
    nsub <- nlevels(long$subject)
    W <- unname(ft$statistic) / (nsub * (k - 1))
    main <- data.frame(Test = "Friedman", `Chi-square` = unname(ft$statistic), df = unname(ft$parameter),
                       `p value` = ft$p.value, `Kendall's W` = W, check.names = FALSE)
    do_ph <- !identical(ph, "none")
    post <- if (do_ph) {
      pw <- suppressWarnings(rstatix::pairwise_wilcox_test(long, value ~ group, paired = TRUE, p.adjust.method = "holm"))
      data.frame(group1 = pw$group1, group2 = pw$group2, V = pw$statistic, p_adj = pw$p.adj,
                 check.names = FALSE)
    } else NULL
    return(anova_like_result(test, main, post, desc, ft$p.value, alpha,
                             sprintf("Friedman test: \u03c7\u00b2(%d) = %.2f, %s, Kendall's W = %.2f.",
                                     as.integer(ft$parameter), ft$statistic, p_phrase(ft$p.value), W),
                             list(name = "Kendall's W", value = W, size = effect_label(W, "w")),
                             if (do_ph) "Wilcoxon signed-rank comparisons (Holm-adjusted)" else NULL))
  }
  stop("Unknown test: ", test)
}

# Dunnett many-to-one contrasts against a reference control level (shared by anova & anova_dunnett)
# Exact Dunnett many-to-one comparisons (multivariate t; Dunnett 1955) for an emmeans grid whose
# first level is the control. emmeans' default "dunnettx" is an approximation; "mvt" is exact up to
# numerical integration, which uses random draws, so a fixed seed keeps results reproducible
# (the user's own random-number state is restored afterwards).
pw_dunnett <- function(em, level = 0.95) {
  had <- exists(".Random.seed", envir = globalenv())
  old <- if (had) get(".Random.seed", envir = globalenv()) else NULL
  on.exit(if (had) assign(".Random.seed", old, envir = globalenv()) else if (exists(".Random.seed", envir = globalenv())) rm(".Random.seed", envir = globalenv()))
  set.seed(1)
  summary(emmeans::contrast(em, method = "trt.vs.ctrl", ref = 1), adjust = "mvt", infer = c(TRUE, TRUE), level = level)
}

dunnett_posthoc <- function(fit, long, ref_lvl, alpha) {
  em <- emmeans::emmeans(fit, "group")
  ct <- pw_dunnett(em, level = 1 - alpha)
  trts <- vapply(strsplit(as.character(ct$contrast), " - ", fixed = TRUE), function(p2) {
    x <- p2[1]
    if (!x %in% levels(long$group) && sub("^\\((.*)\\)$", "\\1", x) %in% levels(long$group)) sub("^\\((.*)\\)$", "\\1", x) else x
  }, "")
  data.frame(group1 = ref_lvl, group2 = trts, `Mean diff` = ct$estimate,
             `CI lower` = ct$lower.CL, `CI upper` = ct$upper.CL, t = ct$t.ratio,
             p_adj = ct$p.value, check.names = FALSE, row.names = NULL)
}

# Map TukeyHSD row names ("B-A") back to group levels, robust to '-' in names.
tukey_pairs <- function(rn, lv) {
  t(vapply(rn, function(r) {
    for (a in lv) for (b in lv) if (a != b && r == paste0(a, "-", b)) return(c(a, b))
    c(NA_character_, NA_character_)
  }, character(2)))
}

anova_like_result <- function(test, main, post, desc, p, alpha, stat_line, effect, post_name) {
  if (is.null(post) || !nrow(post)) {
    s <- c(stat_line,
           if (p < alpha) "Overall, at least one group differs from the others."
           else "Overall, there is no evidence that the groups differ.",
           "Omnibus test only (pairwise post-hoc comparisons were turned off).",
           if (!is.null(effect)) sprintf("Effect size: %s = %.2f (%s).", effect$name, effect$value, effect$size),
           if (p < alpha) sig_caution else ns_caution)
    rep <- paste0(sub("\\.$", "", stat_line), ".")
    return(new_result(test, main = main, posthoc = NULL, descriptives = desc, p = p, summary = s, report = rep,
                      effect = effect, extra = list(posthoc_name = NULL)))
  }
  post$Significant <- ifelse(post$p_adj < alpha, "Yes", "No")
  post$Summary <- p_stars(post$p_adj)
  sig_pairs <- post[post$p_adj < alpha, , drop = FALSE]
  s <- c(stat_line,
         if (p < alpha) "Overall, at least one group differs from the others."
         else "Overall, there is no evidence that the groups differ.",
         if (p < alpha && nrow(sig_pairs) > 0)
           sprintf("%s found differences between: %s.", post_name,
                   paste(sprintf("%s vs %s (%s)", sig_pairs$group1, sig_pairs$group2, p_stars(sig_pairs$p_adj)), collapse = "; "))
         else if (p < alpha) sprintf("However, %s found no individual pair that differs after adjusting for multiple comparisons.", post_name)
         else NULL,
         if (!is.null(effect)) sprintf("Effect size: %s = %.2f (%s).", effect$name, effect$value, effect$size),
         if (p < alpha) sig_caution else ns_caution)
  rep <- paste0(sub("\\.$", "", stat_line), ". ",
                if (nrow(sig_pairs)) sprintf("Post hoc %s showed significant differences between %s.", post_name,
                                             paste(sprintf("%s and %s (%s)", sig_pairs$group1, sig_pairs$group2,
                                                           p_phrase(sig_pairs$p_adj)), collapse = ", ")) else "")
  names(post)[names(post) == "p_adj"] <- "p_adj"
  new_result(test, main = main, posthoc = post, descriptives = desc, p = p, summary = s, report = rep,
             effect = effect, extra = list(posthoc_name = post_name))
}

# XY ---------------------------------------------------------------------------

run_xy <- function(tbl, test, alpha) {
  l <- xy_long(tbl)
  rows <- list(); s <- character(); reps <- character(); fits <- list(); p1 <- NA
  for (sr in levels(l$series)) {
    d <- l[l$series == sr, ]
    if (nrow(d) < 3) next
    if (test %in% c("pearson", "spearman", "kendall")) {
      ct <- suppressWarnings(stats::cor.test(d$x, d$y, method = test, exact = FALSE))
      r <- unname(ct$estimate)
      rows[[sr]] <- data.frame(`Y series` = sr, n = nrow(d),
                               `r` = if (test == "pearson") r else NA,
                               `rho` = if (test == "spearman") r else NA,
                               `tau` = if (test == "kendall") r else NA,
                               `CI lower` = if (!is.null(ct$conf.int)) ct$conf.int[1] else NA,
                               `CI upper` = if (!is.null(ct$conf.int)) ct$conf.int[2] else NA,
                               `R squared` = if (test == "pearson") r^2 else NA,
                               `z` = if (test == "kendall") unname(ct$statistic) else NA,
                               `p value` = ct$p.value, check.names = FALSE)
      dirw <- if (r > 0) "positive (as X increases, Y tends to increase)" else "negative (as X increases, Y tends to decrease)"
      sym <- switch(test, pearson = "r", spearman = "\u03c1", kendall = "\u03c4")
      s <- c(s, sprintf("%s: %s correlation, %s = %.2f%s, %s %s",
                        sr, dirw, sym, r, if (test == "kendall") "" else sprintf(" (%s)", effect_label(r, "r")),
                        p_phrase(ct$p.value), if (ct$p.value < alpha) "(significant)." else "(not significant)."))
      if (test == "kendall") s <- c(s, "Kendall's \u03c4_b measures the excess of concordant over discordant pairs (adjusted for ties); it is typically smaller in magnitude than Spearman \u03c1 or Pearson r for the same relationship.")
      reps <- c(reps, if (test == "kendall")
        sprintf("Kendall's rank correlation showed a %s association between %s and %s, \u03c4_b = %.2f, z = %.2f, %s.",
                if (r > 0) "positive" else "negative", names(tbl$data)[1], sr, r, unname(ct$statistic), p_phrase(ct$p.value))
        else sprintf("There was a %s %s correlation between %s and %s, %s(%d) = %.2f, %s.",
                     effect_label(r, "r"), if (r > 0) "positive" else "negative", names(tbl$data)[1], sr,
                     if (test == "pearson") "r" else "r\u209b", nrow(d) - 2, r, p_phrase(ct$p.value)))
      if (is.na(p1)) p1 <- ct$p.value
    } else {
      fit <- stats::lm(y ~ x, data = d)
      sm <- summary(fit); ci <- stats::confint(fit)
      p <- sm$coefficients[2, 4]
      rows[[sr]] <- data.frame(`Y series` = sr, n = nrow(d), Slope = stats::coef(fit)[2],
                               `Slope CI lower` = ci[2, 1], `Slope CI upper` = ci[2, 2],
                               Intercept = stats::coef(fit)[1], `R squared` = sm$r.squared,
                               "p value (slope \u2260 0)" = p, check.names = FALSE, row.names = NULL)
      s <- c(s, sprintf("%s: Y = %s \u00d7 X %s %s. Each 1-unit increase in X changes Y by %s (95%% CI %s to %s). R\u00b2 = %.2f, so X explains %.0f%% of the variation in Y. Slope %s %s",
                        sr, fmt_num(stats::coef(fit)[2]), if (stats::coef(fit)[1] < 0) "\u2212" else "+",
                        fmt_num(abs(stats::coef(fit)[1])), fmt_num(stats::coef(fit)[2]), fmt_num(ci[2, 1]),
                        fmt_num(ci[2, 2]), sm$r.squared, 100 * sm$r.squared, p_phrase(p),
                        if (p < alpha) "(significantly different from zero)." else "(not significantly different from zero)."))
      reps <- c(reps, sprintf("Simple linear regression showed that %s %s predicted %s, b = %s, 95%% CI [%s, %s], R\u00b2 = %.2f, F(1, %d) = %.2f, %s.",
                              names(tbl$data)[1], if (p < alpha) "significantly" else "did not significantly", sr,
                              fmt_num(stats::coef(fit)[2]), fmt_num(ci[2, 1]), fmt_num(ci[2, 2]), sm$r.squared,
                              as.integer(sm$fstatistic[3]), sm$fstatistic[1], p_phrase(p)))
      fits[[sr]] <- fit
      if (is.na(p1)) p1 <- p
    }
  }
  main <- do.call(rbind, rows)
  main <- main[, colSums(!is.na(main)) > 0, drop = FALSE]
  rownames(main) <- NULL
  hint <- NULL
  if (test == "pearson" && nrow(main)) hint <- list(design = "correlation", r = main$r[1])
  new_result(test, main = main, p = p1, summary = c(s, "Correlation shows association, not causation."),
             report = paste(reps, collapse = " "), extra = list(fits = fits), power_hint = hint)
}

# Contingency ------------------------------------------------------------------

run_contingency <- function(tbl, test, alpha, opts = list()) {
  m <- contingency_matrix(tbl)
  is2 <- all(dim(m) == 2)
  inc_rat <- isTRUE(opts$include_ratios %||% TRUE)
  if (test == "chisq") {
    ct <- suppressWarnings(stats::chisq.test(m, correct = FALSE))
    p <- ct$p.value
    V <- sqrt(unname(ct$statistic) / (sum(m) * (min(dim(m)) - 1)))
    main <- data.frame(Test = "Chi-square (no continuity correction)", `Chi-square` = unname(ct$statistic),
                       df = unname(ct$parameter), `p value` = p, "Cram\u00e9r's V" = V, check.names = FALSE)
    stat <- sprintf("\u03c7\u00b2(%d, N = %d) = %.2f, %s, Cram\u00e9r's V = %.2f", as.integer(ct$parameter),
                    as.integer(sum(m)), ct$statistic, p_phrase(p), V)
  } else {
    ft <- tryCatch(stats::fisher.test(m), error = function(e) stats::fisher.test(m, simulate.p.value = TRUE, B = 1e5))
    p <- ft$p.value
    main <- data.frame(Test = "Fisher's exact test", `p value` = p, check.names = FALSE)
    stat <- sprintf("Fisher's exact test, %s", p_phrase(p))
    V <- NA
  }
  pct <- sweep(m, 1, rowSums(m), "/") * 100
  rows_txt <- paste(sprintf("%s: %.1f%% %s", rownames(m), pct[, 1], colnames(m)[1]), collapse = "; ")
  s <- c(sprintf("Percentage with '%s' in each row \u2014 %s.", colnames(m)[1], rows_txt),
         sig_sentence(p, alpha),
         if (p < alpha) "The outcome is associated with the group (the proportions differ)."
         else "There is no evidence that the outcome differs between groups.")
  extra <- list(percent = cbind(Group = rownames(m), as.data.frame(round(pct, 1), check.names = FALSE)),
                include_ratios = inc_rat)
  hint <- NULL
  if (is2 && inc_rat) {
    a <- m[1, 1]; b <- m[1, 2]; c <- m[2, 1]; d <- m[2, 2]
    mm <- if (any(m == 0)) m + 0.5 else m   # Haldane correction for zero cells
    or <- (mm[1, 1] * mm[2, 2]) / (mm[1, 2] * mm[2, 1])
    se_or <- sqrt(sum(1 / mm))
    r1 <- mm[1, 1] / sum(mm[1, ]); r2 <- mm[2, 1] / sum(mm[2, ])
    rr <- r1 / r2
    se_rr <- sqrt(1 / mm[1, 1] - 1 / sum(mm[1, ]) + 1 / mm[2, 1] - 1 / sum(mm[2, ]))
    z <- stats::qnorm(0.975)
    extra$ratios <- data.frame(Measure = c("Odds ratio", "Relative risk", "Risk difference (%)"),
                               Value = c(or, rr, 100 * (r1 - r2)),
                               `CI lower` = c(exp(log(or) - z * se_or), exp(log(rr) - z * se_rr),
                                              100 * ((r1 - r2) - z * sqrt(r1 * (1 - r1) / sum(m[1, ]) + r2 * (1 - r2) / sum(m[2, ])))),
                               `CI upper` = c(exp(log(or) + z * se_or), exp(log(rr) + z * se_rr),
                                              100 * ((r1 - r2) + z * sqrt(r1 * (1 - r1) / sum(m[1, ]) + r2 * (1 - r2) / sum(m[2, ])))),
                               check.names = FALSE)
    s <- c(s, sprintf("Relative risk = %.2f (95%% CI %.2f to %.2f): '%s' was %.2f times as likely in %s as in %s.",
                      rr, extra$ratios$`CI lower`[2], extra$ratios$`CI upper`[2], colnames(m)[1], rr, rownames(m)[1], rownames(m)[2]),
           sprintf("Odds ratio = %.2f (95%% CI %.2f to %.2f). A CI that includes 1 means no clear difference.",
                   or, extra$ratios$`CI lower`[1], extra$ratios$`CI upper`[1]))
    stat <- paste0(stat, sprintf("; OR = %.2f, 95%% CI [%.2f, %.2f]", or, extra$ratios$`CI lower`[1], extra$ratios$`CI upper`[1]))
    hint <- list(design = "two_props", p1 = r1, p2 = r2)
  } else if (is2 && !inc_rat) {
    s <- c(s, "Effect-size table (odds ratio, relative risk & risk difference) was turned off.")
  }
  rep <- sprintf("The association between group and outcome was %s, %s.",
                 if (p < alpha) "statistically significant" else "not statistically significant", stat)
  new_result(test, main = main, p = p, summary = s, report = rep, extra = extra, power_hint = hint,
             effect = if (!is.na(V)) list(name = "Cram\u00e9r's V", value = V, size = effect_label(V, "w")))
}

# PCA ------------------------------------------------------------------------

run_pca <- function(tbl, opts) {
  s <- multivariable_split(tbl)
  X <- s$numeric
  keep <- vapply(X, function(v) stats::sd(v) > 0, logical(1))
  X <- X[keep]
  pc <- stats::prcomp(X, center = TRUE, scale. = opts$scale %||% TRUE)
  ve <- pc$sdev^2 / sum(pc$sdev^2)
  var_tab <- data.frame(Component = paste0("PC", seq_along(ve)), Eigenvalue = pc$sdev^2,
                        `% variance` = 100 * ve, `Cumulative %` = 100 * cumsum(ve), check.names = FALSE)
  load <- cbind(Variable = rownames(pc$rotation), as.data.frame(pc$rotation[, seq_len(min(4, ncol(pc$rotation))), drop = FALSE]))
  rownames(load) <- NULL
  kaiser <- sum(pc$sdev^2 > 1)
  top1 <- load$Variable[order(-abs(load$PC1))][1:min(3, nrow(load))]
  top2 <- if ("PC2" %in% names(load)) load$Variable[order(-abs(load$PC2))][1:min(3, nrow(load))] else character()
  summ <- c(sprintf("PC1 explains %.1f%% and PC2 explains %.1f%% of the total variation (together %.1f%%).",
                    100 * ve[1], 100 * (ve[2] %||% 0), 100 * sum(ve[1:min(2, length(ve))])),
            sprintf("%d component(s) have an eigenvalue > 1 (Kaiser rule, a rough benchmark that often over-retains components when there are many variables; inspect the scree plot and cumulative variance, or use parallel analysis \u2014 Horn 1965; Peres-Neto et al. 2005).", kaiser),
            sprintf("PC1 is driven mostly by: %s.", paste(top1, collapse = ", ")),
            if (length(top2)) sprintf("PC2 is driven mostly by: %s.", paste(top2, collapse = ", ")),
            if (!is.null(s$group)) "Look at the scores plot: if groups form separate clouds, they differ in their overall profile." else NULL)
  if (length(s$dropped_vars)) summ <- c(summ, sprintf("%d variable%s with missing values %s left out.", length(s$dropped_vars), if (length(s$dropped_vars) == 1) "" else "s", if (length(s$dropped_vars) == 1) "was" else "were"))
  new_result("pca", main = var_tab, summary = summ,
             report = sprintf("Principal component analysis of %d standardised variables (n = %d) showed that the first two components explained %.1f%% of the variance.",
                              ncol(X), nrow(X), 100 * sum(ve[1:min(2, length(ve))])),
             extra = list(pca = pc, loadings = load, group = s$group, group_name = s$group_name))
}
