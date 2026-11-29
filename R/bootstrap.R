# Bootstrap & permutation ----------------------------------------------------------
# Confidence intervals by resampling the data (BCa intervals, Efron 1987) and
# permutation-test p values (Phipson & Smyth 2010). No normality assumption.

BOOT_PERMS <- 9999

boot_stat_fun <- function(stat) if (stat == "median") stats::median else mean

# CI summary for one bootstrap statistic: BCa when it can be computed, else percentile.
boot_summary <- function(bt, index = 1, conf = 0.95) {
  tt <- bt$t[, index]
  perc <- stats::quantile(tt, c((1 - conf) / 2, 1 - (1 - conf) / 2), na.rm = TRUE, names = FALSE)
  bca <- if (stats::sd(tt, na.rm = TRUE) > 0)
    tryCatch(suppressWarnings(boot::boot.ci(bt, conf = conf, type = "bca", index = index)$bca[4:5]),
             error = function(e) c(NA_real_, NA_real_)) else c(NA_real_, NA_real_)
  use_bca <- all(is.finite(bca))
  list(est = unname(bt$t0[index]), se = stats::sd(tt, na.rm = TRUE), perc = perc, bca = bca,
       lo = if (use_bca) bca[1] else perc[1], hi = if (use_bca) bca[2] else perc[2],
       method = if (use_bca) "BCa" else "percentile", draws = tt)
}

# Bootstrap the difference b - a (unpaired: resample within each group; paired: resample pairs)
boot_pair <- function(a, b, paired, stat, R, seed, conf) {
  sf <- boot_stat_fun(stat)
  set.seed(seed)
  if (paired) {
    d <- b - a
    bt <- boot::boot(d, function(x, i) sf(x[i]), R = R)
  } else {
    v <- c(a, b); g <- rep(1:2, c(length(a), length(b)))
    bt <- boot::boot(v, function(x, i) { xi <- x[i]; gi <- g[i]; sf(xi[gi == 2]) - sf(xi[gi == 1]) },
                     R = R, strata = g)
  }
  out <- boot_summary(bt, conf = conf)
  out$p <- perm_p(a, b, paired, sf, seed + 1)
  out
}

# Two-sided permutation p value: shuffle group labels (unpaired) or flip signs of
# the differences (paired). p = (b + 1) / (m + 1).
perm_p <- function(a, b, paired, sf, seed, m = BOOT_PERMS) {
  set.seed(seed)
  if (paired) {
    d <- b - a; obs <- sf(d)
    perms <- vapply(seq_len(m), function(j) sf(d * sample(c(-1, 1), length(d), replace = TRUE)), 0)
  } else {
    v <- c(a, b); na <- length(a); obs <- sf(b) - sf(a)
    perms <- vapply(seq_len(m), function(j) { s <- sample(v); sf(s[-seq_len(na)]) - sf(s[seq_len(na)]) }, 0)
  }
  (sum(abs(perms) >= abs(obs) - 1e-12) + 1) / (m + 1)
}

# When can the bootstrap be used? -------------------------------------------------
BOOT_MIN_N <- 5     # below this Plotwise refuses to bootstrap
BOOT_TIERS <- data.frame(
  n = c("< 5", "5\u20139", "10\u201334", "\u2265 35"),
  verdict = c("Not available", "Rough only", "Usable", "Reliable"),
  status = c("bad", "bad", "warn", "ok"),
  detail = c("Too few values: resampling can only reshuffle a handful of numbers, so the interval is meaningless. Use a t test (normal data) or Mann-Whitney / Wilcoxon instead.",
             "The bootstrap runs, but its intervals are clearly too narrow (too optimistic). Prefer a t-based CI; treat bootstrap results as a rough check.",
             "BCa intervals are reasonable, but may still be somewhat too narrow, especially for skewed data or medians.",
             "Bootstrap intervals are generally accurate; in skewed data they beat t-based intervals from about n = 35 (Hesterberg 2015)."),
  stringsAsFactors = FALSE)

boot_tier <- function(n) if (n < 5) 1L else if (n < 10) 2L else if (n < 35) 3L else 4L

small_n_note <- function(ns) {
  t <- boot_tier(min(ns))
  if (t == 2) sprintf("Caution: the smallest group has only %d values. Bootstrap intervals are clearly too narrow at this size; treat them as a rough check and prefer a t-based CI.", min(ns))
  else if (t == 3) sprintf("Note: with %d values in the smallest group, bootstrap intervals are usable but may be slightly too narrow; 35 or more per group is better.", min(ns))
}

# Conditions for a valid bootstrap, as check rows for the Analyze page
boot_conditions <- function(groups, paired = FALSE, stat = "mean", unit = "group", include_indep = TRUE) {
  ns <- lengths(groups); nmin <- min(ns); t <- boot_tier(nmin)
  sk <- vapply(groups, function(x) if (length(x) > 2 && stats::sd(x) > 0) mean((x - mean(x))^3) / stats::sd(x)^3 else 0, 0)
  nd <- vapply(groups, function(x) length(unique(x)), 0)
  rows <- rbind(
    if (isTRUE(include_indep)) check_row("Independent observations", if (paired) "pairs are resampled" else "each value = one subject",
              "ok", if (paired) "Each pair must come from a different subject, and pairs must not influence each other."
                    else "Each value must come from a different, independent subject. Several values from the same animal, patient or culture (clustered data) or measurements over time violate this; average them per subject first."),
    check_row("Sample size for the bootstrap", sprintf("smallest %s n = %d \u2192 %s", unit, nmin, BOOT_TIERS$verdict[t]),
              BOOT_TIERS$status[t], BOOT_TIERS$detail[t]),
    check_row("Representative sample", "assumed", "ok",
              "The bootstrap treats your sample as a miniature version of the population, so it must be a random or representative sample. It cannot fix a biased sample."))
  if (any(abs(sk) > 1))
    rows <- rbind(rows, check_row("Skewness / outliers", sprintf("max |skewness| = %.1f", max(abs(sk))), if (nmin >= 35) "ok" else "warn",
                                  "Strongly skewed data or outliers: the bootstrap shows the skew honestly, but needs larger samples to be accurate. Consider the median or a log scale."))
  if (!paired && length(groups) >= 2) {
    sds <- vapply(groups, stats::sd, 0)
    if (all(is.finite(sds)) && min(sds) > 0 && (max(sds) / min(sds) > 2) && (min(ns) != max(ns)))
      rows <- rbind(rows, check_row("Unequal spreads and sizes",
                                    sprintf("SD ratio = %.2f; n = %s", max(sds) / min(sds), paste(ns, collapse = "/")), "warn",
                                    "The unstudentized permutation test assumes equal distributions under the null; with unequal spreads and unequal group sizes, rely on the bootstrap CI rather than the permutation p value alone (Chung & Romano 2013)."))
  }
  if (stat == "median" && (any(nd < 10) || nmin < 15))
    rows <- rbind(rows, check_row("Median with few distinct values", sprintf("fewest distinct values in a group: %d", min(nd)), "warn",
                                  "The bootstrap distribution of a median is lumpy when samples are small or values are tied, so its interval is less reliable than for the mean."))
  rows
}

run_boot <- function(tbl, opts, alpha) {
  R <- as.integer(opts$boot_R %||% 2000); seed <- as.integer(opts$seed %||% 2024)
  conf <- 1 - alpha
  long <- column_long(tbl)
  g <- split(long$value, long$group); lv <- names(g); k <- length(g)
  if (min(lengths(g)) < BOOT_MIN_N)
    stop(sprintf("The bootstrap needs at least %d values per group (ideally 35 or more); the smallest group here has %d. With so few values use a t test (normal data) or a Mann-Whitney / Wilcoxon test instead.",
                 BOOT_MIN_N, min(lengths(g))))
  paired <- isTRUE(tbl$paired)
  stat <- opts$boot_stat %||% "auto"
  if (stat == "auto") stat <- if (column_checks(tbl)$normal) "mean" else "median"
  sf <- boot_stat_fun(stat)
  sname <- if (stat == "median") "median" else "mean"

  # each group's own estimate + CI
  grp <- do.call(rbind, lapply(seq_len(k), function(j) {
    set.seed(seed + 10 * j)
    x <- g[[j]]
    s <- if (length(x) >= 3) boot_summary(boot::boot(x, function(v, i) sf(v[i]), R = R), conf = conf) else
      list(est = sf(x), se = NA, lo = NA, hi = NA, method = "n/a")
    data.frame(Group = lv[j], n = length(x), Estimate = s$est, `Bootstrap SE` = s$se,
               `CI lower` = s$lo, `CI upper` = s$hi, `CI method` = s$method, check.names = FALSE)
  }))
  names(grp)[3] <- paste0(tools::toTitleCase(sname))
  how <- sprintf("%d bootstrap resamples, seed %d%s", R, seed, if (paired) ", resampling whole pairs" else ", resampling within each group")

  if (k == 1) {
    s <- c(sprintf("%s of %s = %s (95%% bootstrap CI %s to %s), from %s.", tools::toTitleCase(sname), lv[1],
                   fmt_num(grp[1, 3]), fmt_num(grp$`CI lower`), fmt_num(grp$`CI upper`), how),
           "The bootstrap resamples your own data thousands of times to see how much the estimate varies. It does not assume a normal distribution.",
           small_n_note(length(g[[1]])))
    return(new_result("boot_diff", main = grp, summary = s,
                      report = sprintf("The %s of %s was %s (95%% CI %s\u2013%s; bootstrap, %s).", sname, lv[1], fmt_num(grp[1, 3]),
                                       fmt_num(grp$`CI lower`), fmt_num(grp$`CI upper`), how)))
  }

  pairs <- if (k == 2) matrix(lv, nrow = 2) else utils::combn(lv, 2)
  res <- lapply(seq_len(ncol(pairs)), function(j) boot_pair(g[[pairs[1, j]]], g[[pairs[2, j]]], paired, stat, R, seed + 100 * j, conf))
  pv <- vapply(res, `[[`, 0, "p")
  padj <- if (k > 2) stats::p.adjust(pv, "holm") else pv
  dlab <- if (paired) paste(sname, "of differences") else paste("difference in", paste0(sname, "s"))
  main <- data.frame(Comparison = sprintf("%s \u2212 %s", pairs[2, ], pairs[1, ]),
                     Estimate = vapply(res, `[[`, 0, "est"), `Bootstrap SE` = vapply(res, `[[`, 0, "se"),
                     `CI lower` = vapply(res, `[[`, 0, "lo"), `CI upper` = vapply(res, `[[`, 0, "hi"),
                     `CI method` = vapply(res, `[[`, "", "method"),
                     `Percentile CI lower` = vapply(res, function(r) r$perc[1], 0),
                     `Percentile CI upper` = vapply(res, function(r) r$perc[2], 0),
                     `Permutation p` = pv, check.names = FALSE)
  names(main)[2] <- tools::toTitleCase(dlab)
  if (k > 2) main$`p (Holm-adjusted)` <- padj
  post <- data.frame(group1 = pairs[1, ], group2 = pairs[2, ], Difference = main[[2]],
                     `CI lower` = main$`CI lower`, `CI upper` = main$`CI upper`, p_adj = padj, check.names = FALSE)
  post$Significant <- ifelse(post$p_adj < alpha, "Yes", "No"); post$Summary <- p_stars(post$p_adj)
  draws <- do.call(rbind, lapply(seq_along(res), function(j) data.frame(comparison = main$Comparison[j], group1 = pairs[1, j],
                                                                        group2 = pairs[2, j], value = res[[j]]$draws)))
  cis <- data.frame(comparison = main$Comparison, group1 = pairs[1, ], group2 = pairs[2, ], est = main[[2]],
                    lo = main$`CI lower`, hi = main$`CI upper`)
  line <- function(j) sprintf("%s: %s = %s (%.0f%% %s bootstrap CI %s to %s); permutation test p %s%s.",
                              main$Comparison[j], dlab, fmt_num(main[[2]][j]), 100 * conf, main$`CI method`[j],
                              fmt_num(main$`CI lower`[j]), fmt_num(main$`CI upper`[j]),
                              p_eq(padj[j]), if (k > 2) " (Holm-adjusted)" else "")
  excl <- (main$`CI lower` > 0 | main$`CI upper` < 0)
  s <- c(vapply(seq_len(nrow(main)), line, ""),
         if (any(excl)) sprintf("Confidence intervals that exclude 0 (%s) indicate a real difference.", paste(main$Comparison[excl], collapse = ", "))
         else "All confidence intervals include 0, so the data are compatible with no difference.",
         sprintf("Method: %s. The bootstrap resamples your data to see how much the %s varies, without assuming a normal distribution; the permutation test shuffles group labels %d times to get the p value.",
                 how, dlab, BOOT_PERMS),
         if (stat == "median" && identical(opts$boot_stat %||% "auto", "auto")) "Medians were used because the data did not look normally distributed." else NULL,
         small_n_note(lengths(g)))
  p_main <- if (k == 2) pv[1] else min(padj)
  rep <- paste0(paste(sprintf("%s %s (%s) was %s, 95%% CI [%s, %s]%s", c("The", rep("the", nrow(main) - 1)), dlab, main$Comparison, fmt_num(main[[2]]),
                              fmt_num(main$`CI lower`), fmt_num(main$`CI upper`),
                              sprintf(", permutation p %s", p_eq(padj))), collapse = "; "),
                sprintf(" (bias-corrected and accelerated bootstrap, %s; permutation test with %d permutations%s).",
                        how, BOOT_PERMS, if (k > 2) ", Holm-adjusted" else ""))
  new_result("boot_diff", main = main, posthoc = post, descriptives = grp, p = p_main, summary = s, report = rep,
             extra = list(draws = draws, cis = cis, stat = stat, dlab = dlab, posthoc_name = "Bootstrap differences (permutation p, Holm-adjusted)",
                          tables = list(`Each group` = grp)))
}

run_boot_cor <- function(tbl, opts, alpha) {
  R <- as.integer(opts$boot_R %||% 2000); seed <- as.integer(opts$seed %||% 2024)
  method <- opts$cor_method %||% "pearson"; conf <- 1 - alpha
  l <- xy_long(tbl)
  rows <- list(); draws <- list(); cis <- list(); s <- character(); p1 <- NA
  for (sr in levels(l$series)) {
    d <- l[l$series == sr, c("x", "y")]
    if (nrow(d) < BOOT_MIN_N) next
    set.seed(seed)
    bt <- boot::boot(d, function(x, i) { xi <- x[i, ]; c(stats::cor(xi$x, xi$y, method = method), stats::coef(stats::lm(y ~ x, data = xi))[2]) }, R = R)
    rs <- boot_summary(bt, 1, conf); sl <- boot_summary(bt, 2, conf)
    set.seed(seed + 1)
    obs <- rs$est
    perms <- vapply(seq_len(BOOT_PERMS), function(j) stats::cor(d$x, sample(d$y), method = method), 0)
    p <- (sum(abs(perms) >= abs(obs) - 1e-12) + 1) / (BOOT_PERMS + 1)
    if (is.na(p1)) p1 <- p
    rows[[sr]] <- data.frame(`Y series` = sr, n = nrow(d), r = rs$est, `r CI lower` = rs$lo, `r CI upper` = rs$hi,
                             Slope = sl$est, `Slope CI lower` = sl$lo, `Slope CI upper` = sl$hi, `CI method` = rs$method,
                             `Permutation p` = p, check.names = FALSE)
    draws[[sr]] <- data.frame(comparison = paste0(sr, ": ", if (method == "pearson") "r" else "\u03c1"), value = rs$draws)
    cis[[sr]] <- data.frame(comparison = draws[[sr]]$comparison[1], est = rs$est, lo = rs$lo, hi = rs$hi)
    s <- c(s, sprintf("%s: %s = %.2f (95%% %s bootstrap CI %.2f to %.2f); slope = %s (95%% CI %s to %s); permutation p %s.",
                      sr, if (method == "pearson") "Pearson r" else "Spearman \u03c1", rs$est, rs$method, rs$lo, rs$hi,
                      fmt_num(sl$est), fmt_num(sl$lo), fmt_num(sl$hi), p_eq(p)),
           small_n_note(nrow(d)))
  }
  if (!length(rows)) stop(sprintf("The bootstrap needs at least %d XY pairs (ideally 35 or more).", BOOT_MIN_N))
  main <- do.call(rbind, rows); rownames(main) <- NULL
  s <- c(s, sprintf("Method: %d bootstrap resamples of whole (X, Y) pairs (seed %d). This gives a CI for the correlation and slope without assuming normality or constant spread.", R, seed))
  new_result("boot_cor", main = main, p = p1, summary = c(s, "Correlation shows association, not causation."),
             report = paste(sprintf("%s: %s = %.2f, 95%% CI [%.2f, %.2f] (BCa bootstrap, %d resamples); permutation p %s.",
                                    main$`Y series`, if (method == "pearson") "r" else "r\u209b", main$r, main$`r CI lower`, main$`r CI upper`, R,
                                    p_eq(main$`Permutation p`)), collapse = " "),
             extra = list(draws = do.call(rbind, draws), cis = do.call(rbind, cis), dlab = "correlation"))
}

# Plots ------------------------------------------------------------------------------

# Histogram of bootstrap estimates (teaching view)
plot_boot_dist <- function(spec, result) {
  if (is.null(result$extra$draws))
    return(ggplot2::ggplot() + ggplot2::annotate("text", 0, 0, size = 5,
             label = "Run a bootstrap analysis on the Analyze page\nto see its bootstrap distribution.") + ggplot2::theme_void())
  d <- result$extra$draws; ci <- result$extra$cis
  col <- palette_colors(spec$palette, 2, spec$colors)
  ggplot2::ggplot(d, ggplot2::aes(value)) +
    ggplot2::geom_histogram(bins = 40, fill = col[1], alpha = 0.55, colour = "white", linewidth = 0.2) +
    ggplot2::geom_vline(data = ci, ggplot2::aes(xintercept = est), linewidth = spec$line_width * 1.4) +
    ggplot2::geom_vline(data = ci, ggplot2::aes(xintercept = lo), linetype = 2, linewidth = spec$line_width, colour = col[2]) +
    ggplot2::geom_vline(data = ci, ggplot2::aes(xintercept = hi), linetype = 2, linewidth = spec$line_width, colour = col[2]) +
    (if (any(ci$lo < 0 & ci$hi > 0) || result$test == "boot_diff") ggplot2::geom_vline(xintercept = 0, colour = "grey60") else NULL) +
    ggplot2::facet_wrap(~comparison, scales = "free") +
    ggplot2::labs(x = spec$x_title %||% paste("Bootstrap estimate of the", result$extra$dlab), y = spec$y_title %||% "Number of resamples",
                  caption = "Solid line = estimate from your data; dashed lines = 95% confidence interval")
}

# Cumming estimation plot: raw data on top, differences vs the first group with
# their bootstrap distributions and 95% CIs below (Ho et al. 2019).
plot_estimation <- function(tbl, spec, result) {
  long <- column_long(tbl); lv <- levels(long$group)
  if (length(lv) < 2) stop("An estimation plot needs at least two groups.")
  res <- if (!is.null(result) && identical(result$test, "boot_diff") && !is.null(result$extra$draws)) result
         else run_boot(tbl, list(boot_R = 1000), 0.05)
  ci <- res$extra$cis[res$extra$cis$group1 == lv[1], ]
  dr <- res$extra$draws[res$extra$draws$group1 == lv[1], ]
  cols <- group_cols(spec, lv)
  top_spec <- spec; top_spec$graph_type <- if (isTRUE(tbl$paired)) "before_after" else "dot"; top_spec$sig_show <- FALSE
  top <- apply_theme(plot_column(tbl, top_spec, NULL) + ggplot2::labs(x = NULL, caption = NULL), top_spec) +
    ggplot2::scale_x_discrete(drop = FALSE)
  dr$group2 <- factor(dr$group2, levels = lv); ci$group2 <- factor(ci$group2, levels = lv)
  bottom <- ggplot2::ggplot(dr, ggplot2::aes(group2, value)) +
    ggplot2::geom_hline(yintercept = 0, linetype = 2, colour = "grey50", linewidth = spec$line_width * 0.8) +
    ggplot2::geom_violin(ggplot2::aes(fill = group2), colour = NA, alpha = 0.35, width = 0.6, scale = "width") +
    ggplot2::geom_errorbar(data = ci, inherit.aes = FALSE, ggplot2::aes(x = group2, ymin = lo, ymax = hi),
                           width = 0, linewidth = spec$line_width * 1.6) +
    ggplot2::geom_point(data = ci, inherit.aes = FALSE, ggplot2::aes(x = group2, y = est), size = spec$point_size * 1.4) +
    ggplot2::scale_fill_manual(values = cols, guide = "none") +
    ggplot2::scale_x_discrete(drop = FALSE, labels = function(l) ifelse(l == lv[1], "", paste0(l, "\n\u2212 ", lv[1]))) +
    ggplot2::labs(x = NULL, y = sprintf("%s%s\nvs %s", toupper(substr(res$extra$dlab, 1, 1)), substring(res$extra$dlab, 2), lv[1]),
                  caption = "Dot = estimate; bar = 95% bootstrap CI; shape = bootstrap distribution")
  bottom <- apply_theme(bottom, utils::modifyList(spec, list(title = "")))
  patchwork::wrap_plots(top, bottom, ncol = 1, heights = c(3, 2))
}
