# Extended categorical & diagnostic 2x2 analyses ------------------------------------------
# Pure-R implementations:
#   * McNemar's test (mid-p primary, asymptotic chi-square, exact binomial; McNemar 1947; Fagerland et al. 2013)
#   * Goodness-of-fit chi-square & exact binomial one-proportion test (Cochran 1954; Clopper & Pearson 1934; Wilson 1927)
#   * Cochran-Armitage test for trend across ordered groups (Armitage 1955; Cochran 1954)
#   * 2x2 diagnostic accuracy metrics (sensitivity, specificity, PPV, NPV, LR+/LR-, Youden J; Altman 1991; Simel et al. 1991)

# McNemar's test (Contingency 2x2 table of paired responses) --------------------------------

run_mcnemar <- function(tbl, alpha = 0.05) {
  m <- contingency_matrix(tbl)
  if (!all(dim(m) == 2)) stop(sprintf("McNemar's test needs a 2\u00D72 table (before \u00D7 after, or method A \u00D7 method B); yours has %d rows and %d columns.", nrow(m), ncol(m)), call. = FALSE)
  N <- sum(m)
  if (N <= 0) stop("Enter positive counts for McNemar's test.", call. = FALSE)
  a <- m[1, 1]; b <- m[1, 2]; c <- m[2, 1]; d <- m[2, 2]
  nd <- b + c
  p_exact <- if (nd == 0) 1 else stats::binom.test(min(b, c), nd, p = 0.5)$p.value
  p_mid <- if (nd == 0 || b == c) 1 else max(0, min(1, 2 * stats::pbinom(min(b, c), nd, 0.5) - stats::dbinom(min(b, c), nd, 0.5)))
  mc <- if (nd > 0) suppressWarnings(stats::mcnemar.test(m, correct = FALSE)) else list(statistic = 0, p.value = 1)
  chi2 <- unname(mc$statistic); p_asymp <- mc$p.value
  or <- if (nd == 0) 1 else if (b == 0 || c == 0) (b + 0.5) / (c + 0.5) else b / c
  or_ci <- if (nd > 0) {
    bp <- stats::binom.test(b, nd, conf.level = 1 - alpha)$conf.int
    c(if (bp[1] <= 0) 0 else bp[1] / (1 - bp[1]), if (bp[2] >= 1) Inf else bp[2] / (1 - bp[2]))
  } else c(NA_real_, NA_real_)
  p1 <- (a + b) / N; p2 <- (a + c) / N
  diff_pct <- 100 * (p1 - p2)
  # Wald interval for paired difference in proportions (Altman 1991)
  se_diff <- sqrt((b + c) / N^2 - (b - c)^2 / N^3)
  qz <- stats::qnorm(1 - alpha / 2)
  diff_ci <- diff_pct + c(-1, 1) * qz * 100 * se_diff
  main <- data.frame(
    `Discordant pairs (b + c)` = sprintf("%d + %d = %d", b, c, nd),
    `McNemar mid-p` = p_mid,
    "Asymptotic \u03c7\u00b2" = chi2, `Asymptotic p` = p_asymp,
    `Exact binomial p` = p_exact,
    `Matched odds ratio` = or, `CI lower` = or_ci[1], `CI upper` = or_ci[2],
    `Diff in positive %` = diff_pct, check.names = FALSE
  )
  marg <- data.frame(
    Measure = c(sprintf("Row 1 (%s)", rownames(m)[1]), sprintf("Column 1 (%s)", colnames(m)[1]), "Paired difference (Row 1 \u2212 Col 1)"),
    `Percentage %` = c(100 * p1, 100 * p2, diff_pct),
    `CI lower %` = c(100 * wilson_ci(a + b, N, alpha)[1], 100 * wilson_ci(a + c, N, alpha)[1], diff_ci[1]),
    `CI upper %` = c(100 * wilson_ci(a + b, N, alpha)[2], 100 * wilson_ci(a + c, N, alpha)[2], diff_ci[2]),
    check.names = FALSE
  )
  s <- c(
    sprintf("Paired comparison across N = %d matched pairs (%d concordant: %d both first, %d both second; %d discordant: %d vs %d).",
            N, a + d, a, d, nd, b, c),
    sprintf("McNemar mid-p = %s (asymptotic \u03c7\u00b2(1) = %.2f, %s; exact conditional %s).",
            fmt_p(p_mid), chi2, p_phrase(p_asymp), p_phrase(p_exact)),
    sprintf("The mid-p test is used as primary because it keeps false positives controlled without the loss of power of the exact conditional test (Fagerland et al. 2013)."),
    sprintf("Matched odds ratio (b / c) = %.2f (95%% CI %.2f to %.2f); difference in marginal percentages = %.1f%% (95%% CI %.1f%% to %.1f%%).",
            or, or_ci[1], or_ci[2], diff_pct, diff_ci[1], diff_ci[2]),
    if (p_mid >= alpha) ns_caution else NULL
  )
  rep <- sprintf("A paired McNemar analysis (N = %d pairs; %d discordant pairs: %d vs %d) showed a %s shift in marginal proportions (%.1f%% vs %.1f%%, difference = %.1f%%; McNemar mid-p %s, asymptotic \u03c7\u00b2(1) = %.2f, %s; matched OR = %.2f, 95%% CI [%.2f, %.2f]).",
                 N, nd, b, c, if (p_mid < alpha) "statistically significant" else "non-significant",
                 100 * p1, 100 * p2, diff_pct, p_eq(p_mid), chi2, p_phrase(p_asymp), or, or_ci[1], or_ci[2])
  new_result("mcnemar", main = main, p = p_mid, summary = s, report = rep,
             effect = list(name = "Matched OR", value = or, size = ""),
             extra = list(tables = list(`Marginal proportions` = marg), nd = nd),
             power_hint = list(design = "mcnemar", p0 = p1, p1 = p2))
}

# Goodness-of-fit / Exact binomial (Contingency 1 x k table) ---------------------------

# Parse expected proportions or ratios (e.g. "3, 1", "0.5 0.5", "1:2:1") into normalised probabilities.
parse_expected_probs <- function(spec_str, k) {
  if (is.null(spec_str) || !nzchar(trimws(spec_str))) return(rep(1 / k, k))
  toks <- strsplit(trimws(spec_str), "[,;:\\s]+")[[1]]
  toks <- toks[nzchar(toks)]
  vals <- suppressWarnings(as.numeric(toks))
  if (length(vals) != k || any(!is.finite(vals)) || any(vals <= 0))
    stop(sprintf("Expected proportions must contain %d positive numbers (e.g. '%s'), or leave blank for equal proportions.",
                 k, paste(rep("1", k), collapse = ", ")), call. = FALSE)
  vals / sum(vals)
}

run_goodness_of_fit <- function(tbl, opts = list(), alpha = 0.05) {
  m <- contingency_matrix(tbl)
  if (ncol(m) < 2) stop("Goodness-of-fit needs at least 2 outcome columns.", call. = FALSE)
  obs <- as.numeric(m[1, ]); cats <- colnames(m); N <- sum(obs); k <- length(obs)
  if (N <= 0) stop("Enter positive counts in row 1.", call. = FALSE)
  probs <- parse_expected_probs(opts$gof_expected %||% "", k)
  exp_cnt <- N * probs
  w_cis <- t(vapply(obs, function(x) wilson_ci(x, N, alpha), numeric(2)))
  comp <- data.frame(
    Category = cats, Observed = obs, Expected = exp_cnt,
    `Observed %` = 100 * obs / N, `Expected %` = 100 * probs,
    `Wilson CI lower %` = 100 * w_cis[, 1], `Wilson CI upper %` = 100 * w_cis[, 2],
    `Standardised residual` = (obs - exp_cnt) / sqrt(exp_cnt * (1 - probs)),
    check.names = FALSE
  )
  row_note <- if (nrow(m) > 1) sprintf("Note: your table has %d rows; goodness-of-fit tested row 1 ('%s') only.", nrow(m), rownames(m)[1]) else NULL
  if (k == 2) {
    bt <- stats::binom.test(obs[1], N, p = probs[1], conf.level = 1 - alpha)
    p <- bt$p.value; prop <- obs[1] / N; wci <- w_cis[1, ]
    main <- data.frame(
      Category = cats[1], Observed = obs[1], Total = N,
      `Observed proportion` = prop, `Null proportion` = probs[1],
      `Exact CI lower` = bt$conf.int[1], `Exact CI upper` = bt$conf.int[2],
      `Wilson CI lower` = wci[1], `Wilson CI upper` = wci[2],
      `p value` = p, check.names = FALSE
    )
    s <- c(row_note,
           sprintf("Exact binomial test for '%s': %d of %d (%.1f%%; Wilson 95%% CI %.1f%% to %.1f%%; Clopper-Pearson exact 95%% CI %.1f%% to %.1f%%) versus expected %.1f%%.",
                   cats[1], obs[1], N, 100 * prop, 100 * wci[1], 100 * wci[2],
                   100 * bt$conf.int[1], 100 * bt$conf.int[2], 100 * probs[1]),
           sig_sentence(p, alpha),
           if (p >= alpha) ns_caution else NULL)
    rep <- sprintf("An exact binomial test showed that the proportion of '%s' (%.1f%%, %d/%d; Wilson 95%% CI [%.1f%%, %.1f%%]) %s significantly from the expected %.1f%% (%s).",
                   cats[1], 100 * prop, obs[1], N, 100 * wci[1], 100 * wci[2],
                   if (p < alpha) "differed" else "did not differ", 100 * probs[1], p_phrase(p))
    return(new_result("goodness_of_fit", main = main, p = p, summary = s, report = rep,
                      effect = list(name = "Observed proportion", value = prop, size = ""),
                      extra = list(tables = list(`Observed vs expected` = comp), kind = "binom", probs = probs),
                      power_hint = list(design = "one_prop", p = max(0.01, min(0.99, prop)))))
  }
  small_exp <- min(exp_cnt) < 1 || mean(exp_cnt < 5) > 0.20
  ct_asymp <- suppressWarnings(stats::chisq.test(obs, p = probs))
  chi2 <- unname(ct_asymp$statistic); df <- unname(ct_asymp$parameter)
  if (small_exp) {
    set.seed(2024L)
    ct <- suppressWarnings(stats::chisq.test(obs, p = probs, simulate.p.value = TRUE, B = 20000L))
    p <- ct$p.value
    test_nm <- "Chi-square goodness-of-fit (Monte Carlo, B = 20,000)"
  } else {
    p <- ct_asymp$p.value
    test_nm <- "Chi-square goodness-of-fit"
  }
  w <- sqrt(chi2 / N)
  main <- data.frame(Test = test_nm, `Chi-square` = chi2, df = df, `p value` = p, `Cohen's w` = w, check.names = FALSE)
  s <- c(row_note,
         sprintf("Observed distribution (%s) compared with expected proportions (%s) across N = %d.",
                 paste(sprintf("%s: %d", cats, obs), collapse = ", "),
                 paste(sprintf("%.1f%%", 100 * probs), collapse = ", "), N),
         if (small_exp) "Expected counts fall below Cochran's rule (< 1 or > 20% < 5), so a deterministic Monte Carlo p value (B = 20,000) is used." else NULL,
         sprintf("\u03c7\u00b2(%d, N = %d) = %.2f, %s, Cohen's w = %.2f (%s effect).", df, N, chi2, p_phrase(p), w, effect_label(w, "w")),
         if (p >= alpha) ns_caution else NULL)
  rep <- sprintf("A chi-square goodness-of-fit test indicated that the observed counts (%s) %s from the expected distribution (%s), \u03c7\u00b2(%d, N = %d) = %.2f, %s, w = %.2f.",
                 paste(sprintf("%s = %d", cats, obs), collapse = ", "),
                 if (p < alpha) "deviated significantly" else "did not deviate significantly",
                 paste(sprintf("%.1f%%", 100 * probs), collapse = ", "), df, N, chi2, p_phrase(p), w)
  new_result("goodness_of_fit", main = main, p = p, summary = s, report = rep,
             effect = list(name = "Cohen's w", value = w, size = effect_label(w, "w")),
             extra = list(tables = list(`Observed vs expected` = comp), kind = "chisq_gof", probs = probs, simulated = small_exp))
}

# Cochran-Armitage trend test (Contingency R x 2 ordered rows) ---------------------------

run_cochran_armitage <- function(tbl, alpha = 0.05) {
  m <- contingency_matrix(tbl)
  if (ncol(m) != 2 || nrow(m) < 2)
    stop(sprintf("Cochran-Armitage trend test needs at least 2 ordered rows and exactly 2 outcome columns; yours is %d\u00D7%d.", nrow(m), ncol(m)), call. = FALSE)
  x <- m[, 1]; n <- rowSums(m); sc <- seq_len(nrow(m))
  if (any(n <= 0)) stop("Every row must have a non-zero total.", call. = FALSE)
  pt <- suppressWarnings(stats::prop.trend.test(x, n, score = sc))
  chi_trend <- unname(pt$statistic); p <- unname(pt$p.value)
  props <- x / n
  dir <- sign(stats::cor(sc, props)); if (is.na(dir) || dir == 0) dir <- 1
  Z <- dir * sqrt(chi_trend)
  ct <- suppressWarnings(stats::chisq.test(m, correct = FALSE))
  chi_dev <- max(0, unname(ct$statistic) - chi_trend); df_dev <- nrow(m) - 2L
  p_dev <- if (df_dev >= 1) stats::pchisq(chi_dev, df_dev, lower.tail = FALSE) else NA_real_
  wci <- t(mapply(function(xi, ni) wilson_ci(xi, ni, alpha), x, n))
  grp_tab <- data.frame(
    Group = rownames(m), Score = sc, Events = x, Total = n,
    `Proportion %` = 100 * props, `Wilson CI lower %` = 100 * wci[, 1], `Wilson CI upper %` = 100 * wci[, 2],
    check.names = FALSE
  )
  main <- data.frame(
    Outcome = colnames(m)[1], Groups = nrow(m), N = sum(n),
    "Trend \u03c7\u00b2" = chi_trend, df = 1L, `Trend Z` = Z, `p value` = p,
    `Departure from linearity p` = p_dev, check.names = FALSE
  )
  s <- c(
    sprintf("Ordered trend across %d groups (%s) for '%s': %s.",
            nrow(m), paste(rownames(m), collapse = " \u2192 "), colnames(m)[1],
            paste(sprintf("%.1f%%", 100 * props), collapse = " \u2192 ")),
    sprintf("Cochran-Armitage test: \u03c7\u00b2(1) = %.2f (Z = %.2f), %s (%s trend).",
            chi_trend, Z, p_phrase(p), if (Z >= 0) "increasing" else "decreasing"),
    if (is.finite(p_dev)) sprintf("Departure from a straight-line trend: \u03c7\u00b2(%d) = %.2f, %s%s", df_dev, chi_dev, p_phrase(p_dev),
                                  if (p_dev < alpha) " (trend may not be purely linear; inspect the proportion plot)." else " (consistent with a linear trend).") else NULL,
    "Note: row order is used as equally spaced scores (1, 2, 3, ...). Reorder rows on the Data page if needed."
  )
  rep <- sprintf("A Cochran-Armitage trend test across %d ordered groups (%s; N = %d) showed %s linear trend in the proportion of '%s' (%s), \u03c7\u00b2(1) = %.2f, Z = %.2f, %s.",
                 nrow(m), paste(rownames(m), collapse = ", "), sum(n),
                 if (p < alpha) "a significant" else "no significant", colnames(m)[1],
                 paste(sprintf("%.1f%%", 100 * props), collapse = " to "), chi_trend, Z, p_phrase(p))
  new_result("cochran_armitage", main = main, p = p, summary = s, report = rep,
             effect = list(name = "Trend Z", value = Z, size = ""),
             extra = list(tables = list(`Group proportions (Wilson 95% CI)` = grp_tab)))
}

# 2x2 Diagnostic Accuracy (Sensitivity, Specificity, PPV, NPV, LR+, LR-) ---------------

run_diag_2x2 <- function(tbl, alpha = 0.05) {
  m <- contingency_matrix(tbl)
  if (!all(dim(m) == 2)) stop(sprintf("2\u00D72 diagnostic accuracy needs a 2\u00D72 table (Test +/- rows \u00D7 Reference +/- columns); yours is %d\u00D7%d.", nrow(m), ncol(m)), call. = FALSE)
  tp <- m[1, 1]; fp <- m[1, 2]; fn <- m[2, 1]; tn <- m[2, 2]
  N <- tp + fp + fn + tn
  if (tp + fn == 0 || fp + tn == 0) stop("Both condition-positive (col 1) and condition-negative (col 2) totals must be positive.", call. = FALSE)
  sens <- tp / (tp + fn); spec <- tn / (fp + tn)
  ppv <- if (tp + fp > 0) tp / (tp + fp) else NA_real_
  npv <- if (fn + tn > 0) tn / (fn + tn) else NA_real_
  acc <- (tp + tn) / N; prev <- (tp + fn) / N
  w_sens <- wilson_ci(tp, tp + fn, alpha)
  w_spec <- wilson_ci(tn, fp + tn, alpha)
  w_ppv <- wilson_ci(tp, tp + fp, alpha)
  w_npv <- wilson_ci(tn, fn + tn, alpha)
  w_acc <- wilson_ci(tp + tn, N, alpha)
  w_prev <- wilson_ci(tp + fn, N, alpha)
  qz <- stats::qnorm(1 - alpha / 2)
  # Simel et al. (1991) log-scale CIs for LR+ and LR- (continuity 0.5 only when a cell is 0)
  mm <- if (any(m == 0)) m + 0.5 else m
  s1 <- mm[1, 1] / (mm[1, 1] + mm[2, 1]); sp1 <- mm[2, 2] / (mm[1, 2] + mm[2, 2])
  lrp <- if (1 - spec > 0) sens / (1 - spec) else NA_real_
  lrn <- if (spec > 0) (1 - sens) / spec else NA_real_
  se_lrp <- sqrt((1 - s1) / mm[1, 1] + sp1 / mm[1, 2])
  se_lrn <- sqrt(s1 / mm[2, 1] + (1 - sp1) / mm[2, 2])
  lrp_ci <- exp(log(s1 / (1 - sp1)) + c(-1, 1) * qz * se_lrp)
  lrn_ci <- exp(log((1 - s1) / sp1) + c(-1, 1) * qz * se_lrn)
  youden <- sens + spec - 1
  ft <- stats::fisher.test(m); p <- ft$p.value
  dor <- (mm[1, 1] * mm[2, 2]) / (mm[1, 2] * mm[2, 1])
  main <- data.frame(
    Metric = c("Sensitivity (%)", "Specificity (%)", "Positive predictive value (%)", "Negative predictive value (%)",
               "Overall accuracy (%)", "Sample prevalence (%)", "Likelihood ratio (+)", "Likelihood ratio (\u2212)",
               "Youden's J", "Diagnostic odds ratio"),
    Estimate = c(100 * sens, 100 * spec, 100 * ppv, 100 * npv, 100 * acc, 100 * prev, lrp, lrn, youden, dor),
    `CI lower` = c(100 * w_sens[1], 100 * w_spec[1], 100 * w_ppv[1], 100 * w_npv[1], 100 * w_acc[1], 100 * w_prev[1],
                   lrp_ci[1], lrn_ci[1], NA_real_, exp(log(dor) - qz * sqrt(sum(1 / mm)))),
    `CI upper` = c(100 * w_sens[2], 100 * w_spec[2], 100 * w_ppv[2], 100 * w_npv[2], 100 * w_acc[2], 100 * w_prev[2],
                   lrp_ci[2], lrn_ci[2], NA_real_, exp(log(dor) + qz * sqrt(sum(1 / mm)))),
    check.names = FALSE
  )
  counts_tab <- data.frame(
    Cell = c("True positive (row 1, col 1)", "False positive (row 1, col 2)", "False negative (row 2, col 1)", "True negative (row 2, col 2)"),
    Count = c(tp, fp, fn, tn), `% of total` = 100 * c(tp, fp, fn, tn) / N, check.names = FALSE
  )
  s <- c(
    sprintf("Convention: row 1 ('%s') = test positive; column 1 ('%s') = condition positive (N = %d).", rownames(m)[1], colnames(m)[1], N),
    sprintf("Sensitivity = %.1f%% (95%% CI %.1f%% to %.1f%%); Specificity = %.1f%% (95%% CI %.1f%% to %.1f%%); Youden's J = %.2f.",
            100 * sens, 100 * w_sens[1], 100 * w_sens[2], 100 * spec, 100 * w_spec[1], 100 * w_spec[2], youden),
    sprintf("PPV = %.1f%%, NPV = %.1f%% at the observed sample prevalence of %.1f%%. Caution: PPV and NPV change if population prevalence differs (Altman 1991).",
            100 * ppv, 100 * npv, 100 * prev),
    sprintf("Likelihood ratios: LR+ = %.2f (95%% CI %.2f to %.2f), LR\u2212 = %.2f (95%% CI %.2f to %.2f); Fisher's exact %s against chance.",
            lrp, lrp_ci[1], lrp_ci[2], lrn, lrn_ci[1], lrn_ci[2], p_phrase(p))
  )
  rep <- sprintf("Against '%s' (n = %d, prevalence %.1f%%), '%s' showed sensitivity of %.1f%% (Wilson 95%% CI [%.1f%%, %.1f%%]), specificity of %.1f%% (95%% CI [%.1f%%, %.1f%%]), PPV of %.1f%%, NPV of %.1f%%, LR+ = %.2f (95%% CI [%.2f, %.2f]), and LR\u2212 = %.2f (95%% CI [%.2f, %.2f]; Fisher %s).",
                 colnames(m)[1], N, 100 * prev, rownames(m)[1],
                 100 * sens, 100 * w_sens[1], 100 * w_sens[2], 100 * spec, 100 * w_spec[1], 100 * w_spec[2],
                 100 * ppv, 100 * npv, lrp, lrp_ci[1], lrp_ci[2], lrn, lrn_ci[1], lrn_ci[2], p_phrase(p))
  new_result("diag_2x2", main = main, p = p, summary = s, report = rep,
             effect = list(name = "Youden's J", value = youden, size = ""),
             extra = list(tables = list(`2x2 cell counts` = counts_tab)),
             power_hint = list(design = "snsp", sn = max(0.01, min(0.999, sens)), sp = max(0.01, min(0.999, spec)),
                               prev = max(0.001, min(0.999, prev))))
}

# Proportion with Wilson 95% CI across contingency rows (for trend / group comparisons).
plot_prop_ci <- function(tbl, spec) {
  m <- contingency_matrix(tbl)
  x <- m[, 1]; n <- rowSums(m); p_hat <- x / n
  ci <- t(mapply(function(xi, ni) wilson_ci(xi, ni, 0.05), x, n))
  df <- data.frame(
    Group = factor(rownames(m), levels = rownames(m)),
    Pct = 100 * p_hat, Lo = 100 * ci[, 1], Hi = 100 * ci[, 2]
  )
  col_main <- palette_colors(spec$palette, 1, spec$colors)
  p <- ggplot2::ggplot(df, ggplot2::aes(Group, Pct, group = 1)) +
    ggplot2::geom_line(colour = col_main, linewidth = spec$line_width * 1.1) +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = Lo, ymax = Hi), width = spec$err_width, linewidth = spec$line_width, colour = col_main) +
    ggplot2::geom_point(size = spec$point_size * 1.3, shape = spec$point_shape, colour = col_main, fill = col_main) +
    ggplot2::labs(x = spec$x_title %||% "", y = spec$y_title %||% sprintf("%s (%%)", colnames(m)[1]),
                  caption = "Points show % in column 1 with Wilson 95% confidence intervals.")
  y_scale(p, spec, from_zero = TRUE)
}
