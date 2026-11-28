# Distribution check ---------------------------------------------------------------------------
# What do the values in each group look like? Normal, skewed (and log-normal), counts,
# proportions, heavy-tailed or flat; with Shapiro-Wilk p (Shapiro & Wilk 1965), skewness,
# excess kurtosis and outliers (1.5 x IQR rule), and what the shape means for the analysis.
# The advisor uses the same Shapiro-Wilk test (safe_shapiro) to choose between t tests /
# ANOVA and rank tests. Thresholds for skewness and kurtosis are Plotwise conventions
# (rules of thumb), not formal tests.

DIST_SKEW <- 0.5       # |skewness| above this = skewed
DIST_KURT <- 1         # excess kurtosis above this = heavy tails; below -1 = flat

#' Sample skewness (g1) and excess kurtosis (g2)
moments_shape <- function(x) {
  m <- mean(x); d <- x - m; m2 <- mean(d^2)
  if (m2 == 0) return(c(skew = 0, kurt = 0))
  c(skew = mean(d^3) / m2^1.5, kurt = mean(d^4) / m2^2 - 3)
}

#' Shape of one set of values. Returns a one-row data.frame.
distribution_check <- function(x) {
  x <- x[is.finite(x)]; n <- length(x)
  row <- function(shape, means, ...) data.frame(n = n, Skewness = NA_real_, `Excess kurtosis` = NA_real_, `Shapiro-Wilk p` = NA_real_,
                                                Outliers = NA_integer_, Shape = shape, `What it means` = means, check.names = FALSE, ...)
  if (n < 3) return(row("Too few values", "At least 3 values are needed to look at the shape."))
  sh <- moments_shape(x); p <- safe_shapiro(x)
  q <- stats::quantile(x, c(0.25, 0.75), names = FALSE); iqr <- q[2] - q[1]
  out <- sum(x < q[1] - 1.5 * iqr | x > q[2] + 1.5 * iqr)
  normal <- !is.na(p) && p > 0.05
  ints <- all(abs(x - round(x)) < 1e-9) && all(x >= 0)
  small <- if (n < 8) " With fewer than 8 values the normality test has little power: also look at the plot." else ""
  pos <- all(x > 0)
  plog <- if (pos && length(unique(x)) > 2) safe_shapiro(log(x)) else NA_real_
  vm <- if (mean(x) > 0) stats::var(x) / mean(x) else NA_real_
  shape <- NULL; means <- NULL
  if (ints && length(unique(x)) < 0.8 * n && stats::median(x) <= 20) {      # small whole numbers with ties: probably counts
    shape <- if (!is.na(vm) && vm > 2) "Whole numbers, probably counts; more spread than a Poisson count (overdispersed)" else "Whole numbers, probably counts"
    means <- if (normal && mean(x) >= 10) "Counts with a large mean can look roughly normal, so t tests / ANOVA are usually acceptable."
             else "Counts are often skewed with many low values: rank-based tests (Mann-Whitney, Kruskal-Wallis) are safer. A Poisson or negative-binomial regression fits counts directly (Data assistant, with a count outcome)."
  } else if (all(x >= 0 & x <= 1) && !ints) {
    shape <- "Proportions (between 0 and 1)"
    means <- if (normal) "Proportions away from 0 and 1 often look normal; t tests / ANOVA are acceptable." else "Proportions near 0 or 1 are squeezed and skewed: rank-based tests are safer. If each proportion is x out of n, analyse the counts (Contingency table) instead."
  } else if (normal && abs(sh[["skew"]]) <= 1) {
    shape <- "Consistent with a normal distribution"
    means <- "Tests that assume normality (t test, ANOVA) are suitable."
  } else if (sh[["skew"]] > DIST_SKEW) {
    if (!is.na(plog) && plog > 0.05) {
      shape <- "Right-skewed; log values look normal (log-normal)"
      means <- "Common for concentrations, expression levels and titres. Analysing log values (geometric means, fold changes) suits these data; otherwise use rank-based tests."
    } else {
      shape <- "Right-skewed (long tail of high values)"
      means <- if (pos) "Rank-based tests are safer; a log transformation may also help." else "Rank-based tests are safer than t tests / ANOVA."
    }
  } else if (sh[["skew"]] < -DIST_SKEW) {
    shape <- "Left-skewed (long tail of low values)"
    means <- "Often seen near an upper limit (e.g. % viability close to 100). Rank-based tests are safer than t tests / ANOVA."
  } else if (sh[["kurt"]] > DIST_KURT || out > 0) {
    shape <- if (out > 0) "Roughly symmetric, with outliers" else "Heavy tails (more extreme values than normal)"
    means <- "Check the outliers for errors. If they are real, rank-based tests are less affected by them."
  } else if (sh[["kurt"]] < -DIST_KURT) {
    shape <- "Flat (spread evenly) or possibly two peaks"
    means <- "Look at the histogram: two peaks can mean two kinds of samples mixed in one group."
  } else {
    shape <- if (normal) "Consistent with a normal distribution" else "Not normal (shape unclear)"
    means <- if (normal) "Tests that assume normality (t test, ANOVA) are suitable." else "Rank-based tests are safer than t tests / ANOVA."
  }
  if (out > 0 && !grepl("outlier", shape)) means <- paste(means, sprintf("%d possible outlier%s: check %s for errors.", out, if (out == 1) "" else "s", if (out == 1) "it" else "them"))
  data.frame(n = n, Skewness = round(sh[["skew"]], 2), `Excess kurtosis` = round(sh[["kurt"]], 2), `Shapiro-Wilk p` = p,
             Outliers = out, Shape = shape, `What it means` = paste0(means, small), check.names = FALSE)
}

#' The sets of values to check for a table: each group (Column), unit means per group
#' (Nested), each cell (Grouped), each column (XY), numeric columns (Dataset).
dist_groups <- function(tbl) {
  switch(tbl$type,
    column = { l <- column_long(tbl); split(l$value, l$group) },
    nested = { a <- aggregate_to_units(nested_long(tbl)); stats::setNames(split(a$value, a$group), paste(levels(factor(a$group)), "(unit means)")) },
    grouped = { l <- grouped_long(tbl); g <- interaction(l$A, l$B, sep = " / ", lex.order = TRUE, drop = TRUE); split(l$value, g) },
    xy = { d <- tbl$data; Filter(function(v) sum(is.finite(v)) >= 1, lapply(d, function(v) suppressWarnings(as.numeric(v)))) },
    dataset = { d <- tbl$data; ty <- tbl$types %||% list()
      num <- names(d)[vapply(names(d), function(c) (ty[[c]] %||% (if (is.numeric(d[[c]])) "number" else "")) %in% c("number", "count"), TRUE)]
      lapply(stats::setNames(num, num), function(c) suppressWarnings(as.numeric(d[[c]]))) },
    NULL)
}

#' Distribution check for every set of values in a table
distribution_table <- function(tbl) {
  g <- dist_groups(tbl); if (!length(g)) return(NULL)
  out <- do.call(rbind, lapply(names(g), function(nm) cbind(Group = nm, distribution_check(g[[nm]]))))
  rownames(out) <- NULL; out
}

#' Histogram (with a matching normal curve) and normal Q-Q plot for each set of values
plot_distribution <- function(tbl, base_size = 12) {
  g <- dist_groups(tbl); g <- g[vapply(g, function(v) sum(is.finite(v)) >= 3, TRUE)]
  if (!length(g)) return(NULL)
  d <- do.call(rbind, lapply(names(g), function(nm) { v <- g[[nm]][is.finite(g[[nm]])]; data.frame(group = nm, value = v) }))
  d$group <- factor(d$group, levels = names(g))
  bins <- function(v) max(5, min(30, ceiling(log2(length(v)) + 1)))                         # Sturges
  nc <- min(4, length(g))
  curve <- do.call(rbind, lapply(names(g), function(nm) { v <- d$value[d$group == nm]; r <- range(v); xs <- seq(r[1], r[2], length.out = 80)
    bw <- diff(r) / bins(v); data.frame(group = nm, x = xs, y = stats::dnorm(xs, mean(v), stats::sd(v)) * length(v) * max(bw, 1e-9)) }))
  curve$group <- factor(curve$group, levels = names(g))
  th <- ggplot2::theme_classic(base_size = base_size) + ggplot2::theme(strip.background = ggplot2::element_blank(), strip.text = ggplot2::element_text(face = "bold"))
  h <- ggplot2::ggplot(d, ggplot2::aes(value)) +
    lapply(names(g), function(nm) ggplot2::geom_histogram(data = d[d$group == nm, ], bins = bins(g[[nm]]), fill = "#C9D8F5", colour = "#2457C5", linewidth = 0.3)) +
    ggplot2::geom_line(data = curve, ggplot2::aes(x, y), colour = "#D55E00", linewidth = 0.7) +
    ggplot2::facet_wrap(~group, scales = "free", ncol = nc) + ggplot2::labs(x = NULL, y = "Count", title = "Histogram (orange: normal curve with the same mean and SD)") + th +
    ggplot2::theme(plot.title = ggplot2::element_text(size = base_size * 0.85, face = "plain"))
  q <- ggplot2::ggplot(d, ggplot2::aes(sample = value)) + ggplot2::stat_qq(size = 1.4, colour = "#2457C5") + ggplot2::stat_qq_line(colour = "#D55E00", linewidth = 0.6) +
    ggplot2::facet_wrap(~group, scales = "free", ncol = nc) + ggplot2::labs(x = "Expected if normal", y = "Observed",
                                                                            title = "Normal Q-Q plot (points close to the line = close to normal)") + th +
    ggplot2::theme(plot.title = ggplot2::element_text(size = base_size * 0.85, face = "plain"))
  patchwork::wrap_plots(h, q, ncol = 1)
}
