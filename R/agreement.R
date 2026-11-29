# Agreement & reliability analyses -------------------------------------------------------
# Pure-R implementations (no extra CRAN dependencies):
#   * Bland-Altman limits of agreement (Bland & Altman 1986, 1999)
#   * Intraclass correlation coefficient (Shrout & Fleiss 1979; McGraw & Wong 1996; Koo & Li 2016)
#   * Cohen's kappa and weighted kappa (Cohen 1960, 1968; Fleiss et al. 1969; Landis & Koch 1977)
#   * Cronbach's alpha with Feldt exact CI & item-drop diagnostics (Cronbach 1951; Feldt 1965)
#   * Wilson score proportion interval helper (Wilson 1927; Newcombe 1998)

# Wilson (1927) score confidence interval for a binomial proportion x / n.
wilson_ci <- function(x, n, alpha = 0.05) {
  if (!is.finite(n) || n <= 0) return(c(NA_real_, NA_real_))
  p <- x / n
  z <- stats::qnorm(1 - alpha / 2)
  denom <- 1 + z^2 / n
  ctr <- (p + z^2 / (2 * n)) / denom
  half <- (z / denom) * sqrt(p * (1 - p) / n + z^2 / (4 * n^2))
  c(max(0, ctr - half), min(1, ctr + half))
}

# Bland-Altman ---------------------------------------------------------------------------

# Core Bland-Altman computation on two paired numeric vectors a (method 1) and b (method 2).
# Differences are d = b - a plotted against means m = (a + b) / 2.
ba_compute <- function(a, b, alpha = 0.05) {
  ok <- is.finite(a) & is.finite(b)
  a <- a[ok]; b <- b[ok]
  n <- length(a)
  if (n < 3) stop("Bland-Altman analysis needs at least 3 paired measurements.", call. = FALSE)
  d <- b - a; m <- (a + b) / 2
  bias <- mean(d); sdd <- stats::sd(d)
  z <- stats::qnorm(1 - alpha / 2)
  tq <- stats::qt(1 - alpha / 2, n - 1)
  loa_lo <- bias - z * sdd; loa_hi <- bias + z * sdd
  se_bias <- sdd / sqrt(n)
  bias_ci <- bias + c(-1, 1) * tq * se_bias
  # Approximate variance of 95% limits of agreement (Bland & Altman 1999 section 3.2)
  se_loa <- sdd * sqrt(1 / n + z^2 / (2 * (n - 1)))
  lo_ci <- loa_lo + c(-1, 1) * tq * se_loa
  hi_ci <- loa_hi + c(-1, 1) * tq * se_loa
  tt <- if (sdd > 0) stats::t.test(d, mu = 0, conf.level = 1 - alpha) else NULL
  p_bias <- if (is.null(tt)) NA_real_ else tt$p.value
  t_bias <- if (is.null(tt)) NA_real_ else unname(tt$statistic)
  prop_slope <- NA_real_; prop_p <- NA_real_
  if (stats::sd(m) > 0 && sdd > 0) {
    sm <- summary(stats::lm(d ~ m))$coefficients
    if (nrow(sm) >= 2) { prop_slope <- unname(sm[2, 1]); prop_p <- unname(sm[2, 4]) }
  }
  list(n = n, m = m, d = d, bias = bias, sd = sdd, z = z,
       bias_ci = bias_ci, loa_lo = loa_lo, loa_hi = loa_hi, lo_ci = lo_ci, hi_ci = hi_ci,
       t_bias = t_bias, p_bias = p_bias, prop_slope = prop_slope, prop_p = prop_p)
}

run_bland_altman <- function(tbl, alpha = 0.05) {
  tbl$paired <- TRUE
  long <- column_long(tbl)
  g <- split(long$value, long$group)
  if (length(g) != 2) stop("Bland-Altman analysis compares exactly two columns (two methods measured on the same samples).", call. = FALSE)
  nm <- names(g)
  ba <- ba_compute(g[[1]], g[[2]], alpha)
  main <- data.frame(
    Quantity = c(sprintf("Mean bias (%s \u2212 %s)", nm[2], nm[1]),
                 "Lower limit of agreement (\u22121.96 SD)",
                 "Upper limit of agreement (+1.96 SD)",
                 "SD of differences",
                 "Proportional bias slope (diff vs mean)"),
    Estimate = c(ba$bias, ba$loa_lo, ba$loa_hi, ba$sd, ba$prop_slope),
    `CI lower` = c(ba$bias_ci[1], ba$lo_ci[1], ba$hi_ci[1], NA_real_, NA_real_),
    `CI upper` = c(ba$bias_ci[2], ba$lo_ci[2], ba$hi_ci[2], NA_real_, NA_real_),
    `p value` = c(ba$p_bias, NA_real_, NA_real_, NA_real_, ba$prop_p),
    check.names = FALSE
  )
  prop_warn <- is.finite(ba$prop_p) && ba$prop_p <= alpha
  s <- c(
    sprintf("Mean bias (%s \u2212 %s) = %s (95%% CI %s to %s) across %d pairs (%s against zero bias).",
            nm[2], nm[1], fmt_num(ba$bias), fmt_num(ba$bias_ci[1]), fmt_num(ba$bias_ci[2]), ba$n, p_phrase(ba$p_bias)),
    sprintf("95%% limits of agreement: %s to %s (lower CI %s to %s; upper CI %s to %s).",
            fmt_num(ba$loa_lo), fmt_num(ba$loa_hi),
            fmt_num(ba$lo_ci[1]), fmt_num(ba$lo_ci[2]), fmt_num(ba$hi_ci[1]), fmt_num(ba$hi_ci[2])),
    "Judge clinical or scientific acceptability by whether this agreement interval is narrow enough for practical use, not by correlation alone (Bland & Altman 1986).",
    if (prop_warn) sprintf("Proportional bias detected (slope = %s, %s): the difference between methods changes with magnitude; consider log-transforming both methods.",
                           fmt_num(ba$prop_slope), p_phrase(ba$prop_p))
    else if (is.finite(ba$prop_p)) sprintf("No evidence of proportional bias (difference vs mean slope = %s, %s).", fmt_num(ba$prop_slope), p_phrase(ba$prop_p))
  )
  rep <- sprintf("Bland-Altman agreement analysis of %s versus %s (n = %d pairs) showed a mean bias of %s (95%% CI [%s, %s]; %s), with 95%% limits of agreement from %s (95%% CI [%s, %s]) to %s (95%% CI [%s, %s]).",
                 nm[2], nm[1], ba$n, fmt_num(ba$bias), fmt_num(ba$bias_ci[1]), fmt_num(ba$bias_ci[2]), p_phrase(ba$p_bias),
                 fmt_num(ba$loa_lo), fmt_num(ba$lo_ci[1]), fmt_num(ba$lo_ci[2]),
                 fmt_num(ba$loa_hi), fmt_num(ba$hi_ci[1]), fmt_num(ba$hi_ci[2]))
  new_result("bland_altman", main = main, p = ba$p_bias, descriptives = describe_groups(long),
             summary = s, report = rep,
             effect = list(name = "Mean bias", value = ba$bias, size = ""),
             extra = list(ba = ba, names = nm))
}

# Bland-Altman scatter plot of differences vs averages, with bias and 95% LoA bands.
plot_bland_altman <- function(tbl, spec, result = NULL) {
  ba <- if (!is.null(result) && identical(result$test, "bland_altman") && !is.null(result$extra$ba)) result$extra$ba else NULL
  nm <- if (!is.null(result) && !is.null(result$extra$names)) result$extra$names else NULL
  if (is.null(ba)) {
    tb <- tbl; tb$paired <- TRUE
    long <- column_long(tb); g <- split(long$value, long$group)
    if (length(g) < 2) stop("Bland-Altman plot needs at least two columns.", call. = FALSE)
    nm <- names(g)[1:2]
    ba <- ba_compute(g[[1]], g[[2]], 0.05)
  }
  df <- data.frame(Mean = ba$m, Difference = ba$d)
  col_main <- palette_colors(spec$palette, 1, spec$colors)
  col_loa <- "#D55E00"
  xr <- range(df$Mean); span <- diff(xr); if (!is.finite(span) || span == 0) span <- 1
  x_lab <- xr[2] + 0.02 * span
  p <- ggplot2::ggplot(df, ggplot2::aes(Mean, Difference)) +
    ggplot2::geom_hline(yintercept = 0, colour = "grey75", linetype = "dotted", linewidth = spec$line_width * 0.7) +
    ggplot2::annotate("rect", xmin = -Inf, xmax = Inf, ymin = ba$bias_ci[1], ymax = ba$bias_ci[2], fill = col_main, alpha = 0.12) +
    ggplot2::annotate("rect", xmin = -Inf, xmax = Inf, ymin = ba$lo_ci[1], ymax = ba$lo_ci[2], fill = col_loa, alpha = 0.10) +
    ggplot2::annotate("rect", xmin = -Inf, xmax = Inf, ymin = ba$hi_ci[1], ymax = ba$hi_ci[2], fill = col_loa, alpha = 0.10) +
    ggplot2::geom_hline(yintercept = ba$bias, colour = col_main, linewidth = spec$line_width * 1.1) +
    ggplot2::geom_hline(yintercept = c(ba$loa_lo, ba$loa_hi), colour = col_loa, linetype = "dashed", linewidth = spec$line_width) +
    ggplot2::geom_point(size = spec$point_size, alpha = spec$point_alpha, shape = spec$point_shape, colour = "black") +
    ggplot2::annotate("text", x = xr[2], y = ba$bias, label = sprintf("Bias: %s", fmt_num(ba$bias)),
                      hjust = 1, vjust = -0.5, size = (spec$base_size %||% 14) * 0.25, colour = col_main, family = spec$font_family) +
    ggplot2::annotate("text", x = xr[2], y = ba$loa_hi, label = sprintf("+1.96 SD: %s", fmt_num(ba$loa_hi)),
                      hjust = 1, vjust = -0.5, size = (spec$base_size %||% 14) * 0.25, colour = col_loa, family = spec$font_family) +
    ggplot2::annotate("text", x = xr[2], y = ba$loa_lo, label = sprintf("\u22121.96 SD: %s", fmt_num(ba$loa_lo)),
                      hjust = 1, vjust = 1.4, size = (spec$base_size %||% 14) * 0.25, colour = col_loa, family = spec$font_family) +
    ggplot2::labs(x = spec$x_title %||% sprintf("Mean of %s and %s", nm[1], nm[2]),
                  y = spec$y_title %||% sprintf("Difference (%s \u2212 %s)", nm[2], nm[1]),
                  caption = "Solid line = mean bias; dashed lines = 95% limits of agreement; shaded bands = 95% CIs.")
  x_scale(y_scale(p, spec), spec)
}

# Intraclass Correlation Coefficient (ICC) -----------------------------------------------

# Shrout & Fleiss (1979) / McGraw & Wong (1996) ICC point estimate, F-test (H0: ICC = 0), and CI.
icc_compute <- function(mat, model = c("twoway_agree", "twoway_cons", "oneway"),
                        unit = c("single", "average"), alpha = 0.05) {
  model <- match.arg(model); unit <- match.arg(unit)
  mat <- as.matrix(mat)
  n <- nrow(mat); k <- ncol(mat)
  if (n < 3 || k < 2) stop("ICC needs at least 3 subjects/samples (rows) and 2 raters or repeat measurements (columns).", call. = FALSE)
  gm <- mean(mat); rm <- rowMeans(mat); cm <- colMeans(mat)
  ssb <- k * sum((rm - gm)^2)
  ssw <- sum(sweep(mat, 1, rm, "-")^2)
  ssj <- n * sum((cm - gm)^2)
  sse <- max(0, ssw - ssj)
  bms <- ssb / (n - 1)
  wms <- ssw / (n * (k - 1))
  jms <- ssj / (k - 1)
  ems <- sse / ((n - 1) * (k - 1))

  if (model == "oneway") {
    if (wms == 0 && bms == 0) stop("All values are identical; ICC cannot be estimated.", call. = FALSE)
    est <- if (unit == "single") (bms - wms) / (bms + (k - 1) * wms) else (bms - wms) / bms
    df1 <- n - 1; df2 <- n * (k - 1)
    Fval <- if (wms > 0) bms / wms else Inf
    p <- if (is.finite(Fval)) stats::pf(Fval, df1, df2, lower.tail = FALSE) else 0
    FL <- if (is.finite(Fval)) Fval / stats::qf(1 - alpha / 2, df1, df2) else Inf
    FU <- if (is.finite(Fval)) Fval * stats::qf(1 - alpha / 2, df2, df1) else Inf
    lo <- if (unit == "single") (FL - 1) / (FL + k - 1) else 1 - 1 / FL
    hi <- if (unit == "single") (FU - 1) / (FU + k - 1) else 1 - 1 / FU
  } else if (model == "twoway_cons") {
    if (ems == 0 && bms == 0) stop("All values are identical; ICC cannot be estimated.", call. = FALSE)
    est <- if (unit == "single") (bms - ems) / (bms + (k - 1) * ems) else (bms - ems) / bms
    df1 <- n - 1; df2 <- (n - 1) * (k - 1)
    Fval <- if (ems > 0) bms / ems else Inf
    p <- if (is.finite(Fval)) stats::pf(Fval, df1, df2, lower.tail = FALSE) else 0
    FL <- if (is.finite(Fval)) Fval / stats::qf(1 - alpha / 2, df1, df2) else Inf
    FU <- if (is.finite(Fval)) Fval * stats::qf(1 - alpha / 2, df2, df1) else Inf
    lo <- if (unit == "single") (FL - 1) / (FL + k - 1) else 1 - 1 / FL
    hi <- if (unit == "single") (FU - 1) / (FU + k - 1) else 1 - 1 / FU
  } else {
    denom <- if (unit == "single") bms + (k - 1) * ems + (k / n) * (jms - ems) else bms + (jms - ems) / n
    if (denom <= 0) stop("Residual variance is zero; ICC cannot be estimated.", call. = FALSE)
    est <- (bms - ems) / denom
    df1 <- n - 1; df2 <- (n - 1) * (k - 1)
    Fval <- if (ems > 0) bms / ems else Inf
    p <- if (is.finite(Fval)) stats::pf(Fval, df1, df2, lower.tail = FALSE) else 0
    if (ems == 0 || est >= 1 - 1e-12 || est <= 0) {
      lo <- est; hi <- est
    } else {
      # Satterthwaite df for two-way random/mixed absolute agreement (McGraw & Wong 1996 Table 7)
      c1 <- if (unit == "single") (k * est) / (n * (1 - est)) else est / (n * (1 - est))
      c2 <- if (unit == "single") 1 + (k * est * (n - 1)) / (n * (1 - est)) else 1 + (est * (n - 1)) / (n * (1 - est))
      v_den <- ((c1 * jms)^2 / (k - 1)) + ((c2 * ems)^2 / ((n - 1) * (k - 1)))
      v <- if (v_den > 0) ((c1 * jms + c2 * ems)^2) / v_den else df2
      FL_star <- stats::qf(1 - alpha / 2, n - 1, v)
      FU_star <- stats::qf(1 - alpha / 2, v, n - 1)
      if (unit == "single") {
        lo <- (n * (bms - FL_star * ems)) / (FL_star * (k * jms + (k * n - k - n) * ems) + n * bms)
        hi <- (n * (FU_star * bms - ems)) / (k * jms + (k * n - k - n) * ems + n * FU_star * bms)
      } else {
        lo <- (n * (bms - FL_star * ems)) / (FL_star * (jms - ems) + n * bms)
        hi <- (n * (FU_star * bms - ems)) / (jms - ems + n * FU_star * bms)
      }
    }
  }
  code <- switch(paste(model, unit, sep = ":"),
    "oneway:single" = "ICC(1,1)", "oneway:average" = "ICC(1,k)",
    "twoway_cons:single" = "ICC(C,1)", "twoway_cons:average" = "ICC(C,k)",
    "twoway_agree:single" = "ICC(A,1)", "twoway_agree:average" = "ICC(A,k)")
  name <- switch(paste(model, unit, sep = ":"),
    "oneway:single" = "One-way random, single measure",
    "oneway:average" = "One-way random, average measures",
    "twoway_cons:single" = "Two-way, consistency, single measure",
    "twoway_cons:average" = "Two-way, consistency, average measures",
    "twoway_agree:single" = "Two-way, absolute agreement, single measure",
    "twoway_agree:average" = "Two-way, absolute agreement, average measures")
  list(code = code, name = name, icc = est, ci_lo = lo, ci_hi = min(1, hi),
       F = Fval, df1 = df1, df2 = df2, p = p, n = n, k = k)
}

icc_grade <- function(x) {
  if (!is.finite(x)) return("unclassified")
  if (x < 0.5) "poor" else if (x < 0.75) "moderate" else if (x < 0.9) "good" else "excellent"
}

run_icc <- function(tbl, opts = list(), alpha = 0.05) {
  tbl$paired <- TRUE
  long <- column_long(tbl)
  g <- split(long$value, long$group)
  if (length(g) < 2) stop("ICC needs at least 2 columns (raters or repeat measurements).", call. = FALSE)
  mat <- do.call(cbind, g)
  model <- opts$icc_model %||% "twoway_agree"
  unit <- opts$icc_unit %||% "single"
  if (!model %in% c("twoway_agree", "twoway_cons", "oneway")) model <- "twoway_agree"
  if (!unit %in% c("single", "average")) unit <- "single"
  res <- icc_compute(mat, model, unit, alpha)
  main <- data.frame(Model = paste0(res$code, " \u2014 ", res$name), Subjects = res$n, Raters = res$k,
                     ICC = res$icc, `CI lower` = res$ci_lo, `CI upper` = res$ci_hi,
                     `F` = res$F, DFn = res$df1, DFd = res$df2, `p value` = res$p, check.names = FALSE)
  all_tab <- do.call(rbind, lapply(c("oneway", "twoway_cons", "twoway_agree"), function(m) {
    do.call(rbind, lapply(c("single", "average"), function(u) {
      x <- icc_compute(mat, m, u, alpha)
      data.frame(Form = x$code, Description = x$name, ICC = x$icc, `CI lower` = x$ci_lo, `CI upper` = x$ci_hi,
                 `F` = x$F, `p value` = x$p, check.names = FALSE)
    }))
  }))
  g_lo <- icc_grade(res$ci_lo); g_hi <- icc_grade(res$ci_hi)
  ci_grade <- if (g_lo == g_hi) g_hi else sprintf("%s to %s", g_lo, g_hi)
  s <- c(
    sprintf("%s (%s) across %d subjects and %d raters/measurements: ICC = %.2f (95%% CI %.2f to %.2f; F(%d, %g) = %.2f, %s).",
            res$code, tolower(res$name), res$n, res$k, res$icc, res$ci_lo, res$ci_hi, res$df1, res$df2, res$F, p_phrase(res$p)),
    sprintf("Using the 95%% confidence interval as recommended by Koo & Li (2016), reliability is %s (<0.50 poor, 0.50\u20130.75 moderate, 0.75\u20130.90 good, >0.90 excellent).", ci_grade),
    if (res$k == 2 && model == "twoway_agree") "Note: ICC detects both correlation and systematic offset between raters; inspect a Bland-Altman plot if you want the bias and limits of agreement in the original units." else NULL
  )
  rep <- sprintf("Intraclass correlation (%s; %s) across n = %d subjects and %d measurements was ICC = %.2f (95%% CI [%.2f, %.2f], F(%d, %g) = %.2f, %s), indicating %s reliability.",
                 res$code, tolower(res$name), res$n, res$k, res$icc, res$ci_lo, res$ci_hi, res$df1, res$df2, res$F, p_phrase(res$p), ci_grade)
  new_result("icc", main = main, p = res$p, descriptives = describe_groups(long), summary = s, report = rep,
             effect = list(name = "ICC", value = res$icc, size = icc_grade(res$icc)),
             extra = list(tables = list(`All ICC forms` = all_tab), icc = res),
             power_hint = list(design = "icc_est", icc = max(0.01, min(0.98, res$icc)), raters = res$k))
}

# Cohen's kappa (Contingency table: square k x k matrix) ---------------------------------

# Unweighted, linearly weighted, or quadratically weighted Cohen's kappa with Fleiss-Cohen-Everitt (1969) SEs.
kappa_compute <- function(m, weights = c("unweighted", "linear", "quadratic"), alpha = 0.05) {
  weights <- match.arg(weights)
  k <- nrow(m)
  if (k != ncol(m) || k < 2) stop("Cohen's kappa needs a square matrix of counts (the same categories for Rater 1 in rows and Rater 2 in columns).", call. = FALSE)
  N <- sum(m)
  if (N <= 0) stop("Enter positive counts to compute Cohen's kappa.", call. = FALSE)
  W <- if (weights == "unweighted") diag(k)
       else if (weights == "linear") outer(seq_len(k), seq_len(k), function(i, j) 1 - abs(i - j) / (k - 1))
       else outer(seq_len(k), seq_len(k), function(i, j) 1 - ((i - j)^2) / ((k - 1)^2))
  P <- m / N; r <- rowSums(P); csum <- colSums(P)
  po <- sum(W * P); pe <- sum(W * outer(r, csum))
  if (abs(1 - pe) < 1e-12) return(list(kappa = NA_real_, se = NA_real_, ci_lo = NA_real_, ci_hi = NA_real_, z = NA_real_, p = NA_real_, po = po, pe = pe, N = N, weights = weights))
  kap <- (po - pe) / (1 - pe)
  wb_row <- as.vector(W %*% csum)
  wb_col <- as.vector(t(W) %*% r)
  sum_w <- outer(wb_row, wb_col, "+")
  # Fleiss, Cohen & Everitt (1969) large-sample variance (null and unrestricted)
  var0 <- (sum(outer(r, csum) * (W - sum_w)^2) - pe^2) / (N * (1 - pe)^2)
  se0 <- sqrt(max(0, var0))
  var1 <- (sum(P * (W * (1 - pe) - sum_w * (1 - po))^2) - (po * pe - 2 * pe + po)^2) / (N * (1 - pe)^4)
  se <- sqrt(max(0, var1))
  qz <- stats::qnorm(1 - alpha / 2)
  z <- if (se0 > 0) kap / se0 else NA_real_
  p <- if (is.finite(z)) 2 * stats::pnorm(-abs(z)) else NA_real_
  list(kappa = kap, se = se, se0 = se0, ci_lo = kap - qz * se, ci_hi = min(1, kap + qz * se),
       z = z, p = p, po = po, pe = pe, N = N, weights = weights)
}

kappa_label <- function(k) {
  if (!is.finite(k)) return("")
  if (k < 0) "poor" else if (k <= 0.20) "slight" else if (k <= 0.40) "fair"
  else if (k <= 0.60) "moderate" else if (k <= 0.80) "substantial" else "almost perfect"
}

run_cohens_kappa <- function(tbl, opts = list(), alpha = 0.05) {
  m <- contingency_matrix(tbl)
  if (nrow(m) != ncol(m)) stop(sprintf("Cohen's kappa requires a square table (same categories in rows and columns), but yours has %d rows and %d columns.", nrow(m), ncol(m)), call. = FALSE)
  w_type <- if (nrow(m) == 2) "unweighted" else (opts$kappa_weights %||% "unweighted")
  if (!w_type %in% c("unweighted", "linear", "quadratic")) w_type <- "unweighted"
  res <- kappa_compute(m, w_type, alpha)
  lbl <- kappa_label(res$kappa)
  main <- data.frame(
    Weights = switch(w_type, unweighted = "Unweighted", linear = "Linear (ordinal)", quadratic = "Quadratic (ordinal)"),
    `Pairs (N)` = res$N, `Observed agreement %` = 100 * res$po, `Chance agreement %` = 100 * res$pe,
    "Cohen's \u03ba" = res$kappa, `SE (for CI)` = res$se, `CI lower` = res$ci_lo, `CI upper` = res$ci_hi,
    `SE under H0 (for z)` = res$se0, z = res$z, `p value` = res$p, check.names = FALSE
  )
  extra_tabs <- list()
  if (nrow(m) >= 3) {
    extra_tabs[["All weighting schemes"]] <- do.call(rbind, lapply(c("unweighted", "linear", "quadratic"), function(wt) {
      x <- kappa_compute(m, wt, alpha)
      data.frame(Scheme = switch(wt, unweighted = "Unweighted (nominal)", linear = "Linear weights (ordinal)", quadratic = "Quadratic weights (ordinal)"),
                 "Cohen's \u03ba" = x$kappa, SE = x$se, `CI lower` = x$ci_lo, `CI upper` = x$ci_hi, `p value` = x$p, check.names = FALSE)
    }))
  }
  s <- c(
    sprintf("Observed agreement = %.1f%% (expected by chance = %.1f%%) across %d classified items.", 100 * res$po, 100 * res$pe, res$N),
    sprintf("Cohen's \u03ba = %.2f (95%% CI %.2f to %.2f, %s): %s agreement beyond chance (Landis & Koch 1977).",
            res$kappa, res$ci_lo, res$ci_hi, p_phrase(res$p), lbl),
    if (nrow(m) >= 3 && w_type == "unweighted") "For ordered categories (e.g. mild / moderate / severe), weighted kappa gives partial credit to near-agreements (see options or 'All weighting schemes')." else NULL,
    "Note: kappa depends on category prevalence; very skewed margins can give low kappa despite high raw agreement."
  )
  rep <- sprintf("%s Cohen's \u03ba was %.2f (95%% CI [%.2f, %.2f], %s; observed agreement %.1f%% across N = %d), indicating %s agreement.",
                 switch(w_type, unweighted = "Unweighted", linear = "Linearly weighted", quadratic = "Quadratically weighted"),
                 res$kappa, res$ci_lo, res$ci_hi, p_phrase(res$p), 100 * res$po, res$N, lbl)
  new_result("cohens_kappa", main = main, p = res$p, summary = s, report = rep,
             effect = list(name = "Cohen's \u03ba", value = res$kappa, size = lbl),
             extra = list(tables = extra_tabs, kappa = res),
             power_hint = if (nrow(m) == 2 && is.finite(res$kappa))
               list(design = "kappa_est", k = max(0.05, min(0.95, res$kappa)), p = mean(c(sum(m[1, ]), sum(m[, 1])) / res$N)) else NULL)
}

# Cronbach's alpha (Multivariable table: rows = respondents, cols = items) ----------------

# Raw and standardised Cronbach's alpha with exact Feldt (1965) F-distribution CI & item diagnostics.
cronbach_compute <- function(X, alpha = 0.05) {
  X <- as.data.frame(X)
  n <- nrow(X); k <- ncol(X)
  if (k < 2) stop("Cronbach's alpha needs at least 2 scale items (numeric columns) with non-zero variation.", call. = FALSE)
  if (n < 3) stop("Cronbach's alpha needs at least 3 complete rows.", call. = FALSE)
  S <- stats::cov(X)
  v_sum <- sum(diag(S))
  v_tot <- sum(S)
  a_raw <- if (v_tot > 0) (k / (k - 1)) * (1 - v_sum / v_tot) else NA_real_
  R <- stats::cor(X)
  r_bar <- mean(R[upper.tri(R)])
  denom_std <- 1 + (k - 1) * r_bar
  a_std <- if (abs(denom_std) > 1e-12) (k * r_bar) / denom_std else NA_real_
  # Feldt (1965) exact sampling confidence interval
  df1 <- n - 1; df2 <- (n - 1) * (k - 1)
  ci_lo <- if (is.finite(a_raw)) 1 - (1 - a_raw) * stats::qf(1 - alpha / 2, df1, df2) else NA_real_
  ci_hi <- if (is.finite(a_raw)) min(1, 1 - (1 - a_raw) * stats::qf(alpha / 2, df1, df2)) else NA_real_
  tot <- rowSums(X)
  items <- do.call(rbind, lapply(seq_len(k), function(j) {
    rest <- tot - X[[j]]
    r_it <- if (stats::sd(X[[j]]) > 0 && stats::sd(rest) > 0) stats::cor(X[[j]], rest) else NA_real_
    a_drop <- if (k >= 3) {
      Sj <- S[-j, -j, drop = FALSE]
      vtj <- sum(Sj)
      if (vtj > 0) ((k - 1) / (k - 2)) * (1 - sum(diag(Sj)) / vtj) else NA_real_
    } else NA_real_
    data.frame(Item = colnames(X)[j], Mean = mean(X[[j]]), SD = stats::sd(X[[j]]),
               `Corrected item-total r` = r_it, `Alpha if dropped` = a_drop, check.names = FALSE)
  }))
  list(n = n, k = k, alpha = a_raw, alpha_std = a_std, r_bar = r_bar, ci_lo = ci_lo, ci_hi = ci_hi, items = items)
}

alpha_label <- function(a) {
  if (!is.finite(a)) return("")
  if (a < 0.5) "unacceptable" else if (a < 0.6) "poor" else if (a < 0.7) "questionable"
  else if (a < 0.8) "acceptable" else if (a < 0.9) "good" else "excellent"
}

run_cronbach_alpha <- function(tbl, alpha = 0.05) {
  s <- multivariable_split(tbl)
  X <- s$numeric
  keep <- vapply(X, function(v) stats::sd(v) > 0, logical(1))
  dropped_const <- colnames(X)[!keep]
  X <- X[keep]
  ca <- cronbach_compute(X, alpha)
  main <- data.frame(Items = ca$k, Respondents = ca$n, "Cronbach's \u03b1" = ca$alpha,
                     `CI lower` = ca$ci_lo, `CI upper` = ca$ci_hi,
                     "Standardised \u03b1" = ca$alpha_std, `Mean inter-item r` = ca$r_bar, check.names = FALSE)
  neg <- ca$items$Item[!is.na(ca$items$`Corrected item-total r`) & ca$items$`Corrected item-total r` < 0]
  lbl <- alpha_label(ca$alpha)
  sum_lines <- c(
    sprintf("Cronbach's \u03b1 = %.2f (95%% CI %.2f to %.2f; Feldt 1965) across %d items and %d complete respondents (%s internal consistency).",
            ca$alpha, ca$ci_lo, ca$ci_hi, ca$k, ca$n, lbl),
    sprintf("Mean inter-item correlation r = %.2f (standardised \u03b1 = %.2f).", ca$r_bar, ca$alpha_std),
    if (length(neg)) sprintf("Warning: %s had negative item-total correlation(s). Check whether these items need reverse scoring.", paste(neg, collapse = ", ")) else NULL,
    if (length(dropped_const)) sprintf("Left out zero-variance column(s): %s.", paste(dropped_const, collapse = ", ")) else NULL,
    "Note: alpha increases automatically with more items and does not prove that all items measure a single dimension."
  )
  rep <- sprintf("Internal consistency of the %d-item scale (n = %d) was %s, with Cronbach's \u03b1 = %.2f (95%% CI [%.2f, %.2f]).",
                 ca$k, ca$n, lbl, ca$alpha, ca$ci_lo, ca$ci_hi)
  new_result("cronbach_alpha", main = main, p = NA_real_, summary = sum_lines, report = rep,
             effect = list(name = "Cronbach's \u03b1", value = ca$alpha, size = lbl),
             extra = list(tables = list(`Item diagnostics` = ca$items), ca = ca),
             power_hint = if (is.finite(ca$alpha) && ca$alpha > 0 && ca$alpha < 0.99)
               list(design = "alpha_est", a = ca$alpha, items = ca$k) else NULL)
}
