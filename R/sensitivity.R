# Sensitivity checks & exploratory multiplicity tracking -------------------------------
# Pure-R robustness checks running natural comparators alongside any primary result,
# plus session-level run tracking so exploratory p-hacking is transparent in exports.

#' Flag and drop within-group Tukey outliers (1.5 x IQR) for column / paired / linear tables
remove_tukey_outliers_tbl <- function(tbl, test) {
  if (is.null(tbl) || is.null(tbl$data)) return(list(tbl = tbl, n_removed = 0L))
  if (identical(tbl$type, "column") && test %in% c("paired_t", "wilcoxon_paired")) {
    d <- tbl$data
    if (ncol(d) < 2) return(list(tbl = tbl, n_removed = 0L))
    x <- suppressWarnings(as.numeric(d[[1]]))
    y <- suppressWarnings(as.numeric(d[[2]]))
    ok <- is.finite(x) & is.finite(y)
    if (sum(ok) < 5L) return(list(tbl = tbl, n_removed = 0L))
    diff_v <- y[ok] - x[ok]
    qs <- stats::quantile(diff_v, c(0.25, 0.75), names = FALSE)
    iqr <- qs[2] - qs[1]
    if (!is.finite(iqr) || iqr <= 0) return(list(tbl = tbl, n_removed = 0L))
    bad_ok <- diff_v < (qs[1] - 1.5 * iqr) | diff_v > (qs[2] + 1.5 * iqr)
    if (!any(bad_ok) || sum(!bad_ok) < 3L) return(list(tbl = tbl, n_removed = 0L))
    idx_bad <- which(ok)[bad_ok]
    tbl$data <- d[-idx_bad, , drop = FALSE]
    return(list(tbl = tbl, n_removed = length(idx_bad)))
  }
  if (identical(tbl$type, "column")) {
    d <- tbl$data
    rem <- 0L
    for (j in seq_len(ncol(d))) {
      v <- suppressWarnings(as.numeric(d[[j]]))
      fin <- is.finite(v)
      if (sum(fin) < 4L) next
      qs <- stats::quantile(v[fin], c(0.25, 0.75), names = FALSE)
      iqr <- qs[2] - qs[1]
      if (!is.finite(iqr) || iqr <= 0) next
      out <- fin & (v < (qs[1] - 1.5 * iqr) | v > (qs[2] + 1.5 * iqr))
      if (any(out) && sum(fin & !out) >= 2L) {
        v[out] <- NA_real_
        d[[j]] <- v
        rem <- rem + sum(out)
      }
    }
    tbl$data <- d
    return(list(tbl = tbl, n_removed = rem))
  }
  if (identical(tbl$type, "xy") && identical(test, "linreg")) {
    d <- tbl$data
    if (ncol(d) != 2L) return(list(tbl = tbl, n_removed = 0L))
    x <- suppressWarnings(as.numeric(d[[1]]))
    y <- suppressWarnings(as.numeric(d[[2]]))
    ok <- is.finite(x) & is.finite(y)
    if (sum(ok) < 6L) return(list(tbl = tbl, n_removed = 0L))
    fit <- stats::lm(y[ok] ~ x[ok])
    cd <- suppressWarnings(stats::cooks.distance(fit))
    bad_ok <- is.finite(cd) & cd > (4 / sum(ok))
    if (!any(bad_ok) || sum(!bad_ok) < 4L) return(list(tbl = tbl, n_removed = 0L))
    idx_bad <- which(ok)[bad_ok]
    tbl$data <- d[-idx_bad, , drop = FALSE]
    return(list(tbl = tbl, n_removed = length(idx_bad)))
  }
  list(tbl = tbl, n_removed = 0L)
}

#' One-click sensitivity comparison for the current result
sensitivity_check <- function(tbl, res, opts = list()) {
  if (is.null(tbl) || is.null(res) || is.null(res$test) || is.na(res$p %||% NA_real_)) {
    return(list(available = FALSE, reason = "Run a hypothesis test with a numeric p value first."))
  }
  test <- res$test
  alpha <- res$alpha %||% as.numeric(opts$alpha %||% 0.05)
  prim_sig <- isTRUE(res$p < alpha)
  rows <- list()

  add_cmp <- function(kind, cmp_test, cmp_tbl = tbl, note = "", cmp_opts = opts) {
    alt <- tryCatch(suppressWarnings(run_analysis(cmp_tbl, cmp_test, cmp_opts)), error = function(e) NULL)
    if (is.null(alt) || is.na(alt$p %||% NA_real_)) return(invisible())
    alt_sig <- isTRUE(alt$p < alpha)
    rows[[length(rows) + 1L]] <<- data.frame(
      Check = kind,
      Method = alt$label,
      `p value` = alt$p,
      Conclusion = if (alt_sig) sprintf("Significant (p < %s)", alpha) else sprintf("Not significant (p >= %s)", alpha),
      Agreement = if (identical(alt_sig, prim_sig)) "Agrees" else "Differs",
      Note = note,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  }

  # Parametric <-> non-parametric / variance-robust / alternative comparators
  if (identical(tbl$type, "nested")) {
    ct <- units_to_column(tbl)
    k_grp <- ncol(ct$data)
    if (identical(test, "mixed_model")) {
      if (k_grp == 2L) add_cmp("Unit-means comparator", "welch_t", tbl, "Averages sub-samples per unit first.")
      else {
        add_cmp("Unit-means (Welch)", "welch_anova", tbl, "Averages sub-samples per unit first (unequal variance).")
        add_cmp("Unit-means (rank)", "kruskal", tbl, "Non-parametric Kruskal-Wallis on unit means.")
      }
    } else if (test %in% c("welch_t", "student_t", "mann_whitney", "anova", "anova_dunnett", "welch_anova", "kruskal")) {
      add_cmp("Mixed-effects comparator", "mixed_model", tbl, "REML mixed model using all sub-samples with unit random intercept.")
      if (test %in% c("welch_t", "student_t")) add_cmp("Rank-based", "mann_whitney", tbl)
      if (identical(test, "mann_whitney")) add_cmp("Parametric (Welch)", "welch_t", tbl)
      if (test %in% c("anova", "anova_dunnett")) {
        add_cmp("Variance-robust", "welch_anova", tbl)
        add_cmp("Rank-based", "kruskal", tbl)
      } else if (identical(test, "welch_anova")) {
        add_cmp("Equal-variance", "anova", tbl)
        add_cmp("Rank-based", "kruskal", tbl)
      } else if (identical(test, "kruskal")) {
        add_cmp("Variance-robust", "welch_anova", tbl)
      }
    }
  } else {
    switch(test,
      welch_t = add_cmp("Non-parametric", "mann_whitney", tbl, "Compares distributions/ranks without normality."),
      student_t = {
        add_cmp("Variance-robust", "welch_t", tbl, "Does not assume equal group variances.")
        add_cmp("Non-parametric", "mann_whitney", tbl, "Compares distributions/ranks without normality.")
      },
      mann_whitney = add_cmp("Parametric (Welch)", "welch_t", tbl, "Mean-based comparison with unequal variances."),
      paired_t = add_cmp("Non-parametric", "wilcoxon_paired", tbl, "Signed-rank test on paired differences."),
      wilcoxon_paired = add_cmp("Parametric", "paired_t", tbl, "Mean paired difference assuming roughly symmetric differences."),
      one_sample_t = add_cmp("Non-parametric", "one_sample_wilcox", tbl, "Tests median against the reference value."),
      one_sample_wilcox = add_cmp("Parametric", "one_sample_t", tbl, "Tests mean against the reference value."),
      anova = , anova_dunnett = {
        add_cmp("Variance-robust", "welch_anova", tbl, "Relaxes equal-variance assumption across groups.")
        add_cmp("Non-parametric", "kruskal", tbl, "Rank-based omnibus test.")
      },
      welch_anova = {
        add_cmp("Equal-variance ANOVA", "anova", tbl, "Classic ANOVA assuming equal group variances.")
        add_cmp("Non-parametric", "kruskal", tbl, "Rank-based omnibus test.")
      },
      kruskal = {
        add_cmp("Variance-robust ANOVA", "welch_anova", tbl, "Mean-based ANOVA allowing unequal variances.")
        add_cmp("Classic ANOVA", "anova", tbl, "Mean-based ANOVA assuming equal variances and normality.")
      },
      rm_anova = add_cmp("Non-parametric", "friedman", tbl, "Rank-based repeated-measures test."),
      friedman = add_cmp("Parametric", "rm_anova", tbl, "Greenhouse-Geisser repeated-measures ANOVA."),
      twoway_anova = {
        l <- tryCatch(grouped_long(tbl), error = function(e) NULL)
        if (!is.null(l) && all(l$value > 0)) add_cmp("Log-transformed scale", "twoway_log", tbl, "Checks robustness against positive skew/multiplicative effects.")
      },
      twoway_log = add_cmp("Original linear scale", "twoway_anova", tbl, "Checks whether conclusion depends on log10 transformation."),
      pearson = {
        add_cmp("Rank (Spearman)", "spearman", tbl, "Monotonic correlation robust to outliers and non-linearity.")
        add_cmp("Rank (Kendall)", "kendall", tbl, "Concordance correlation robust to ties and small samples.")
      },
      spearman = {
        add_cmp("Linear (Pearson)", "pearson", tbl, "Linear correlation on raw values.")
        add_cmp("Rank (Kendall)", "kendall", tbl, "Concordance correlation.")
      },
      kendall = {
        add_cmp("Rank (Spearman)", "spearman", tbl, "Monotonic rank correlation.")
        add_cmp("Linear (Pearson)", "pearson", tbl, "Linear correlation.")
      },
      linreg = add_cmp("Rank correlation", "spearman", tbl, "Non-parametric monotonic trend check."),
      chisq = add_cmp("Exact test", "fisher", tbl, "Valid even when expected cell counts are small."),
      fisher = add_cmp("Asymptotic test", "chisq", tbl, "Pearson chi-square comparison."),
      km_logrank = {
        add_cmp("Early-weighted (Peto-Peto)", "km_gehan", tbl, "Weights early events more heavily.")
        add_cmp("Non-PH (RMST)", "rmst", tbl, "Difference in restricted mean survival time (does not assume proportional hazards).")
      },
      km_gehan = {
        add_cmp("Equal-weight (log-rank)", "km_logrank", tbl, "Standard log-rank test across all follow-up.")
        add_cmp("Non-PH (RMST)", "rmst", tbl, "Restricted mean survival time comparison.")
      },
      rmst = {
        add_cmp("Log-rank", "km_logrank", tbl, "Hazard-based comparison across follow-up.")
        add_cmp("Early-weighted (Peto-Peto)", "km_gehan", tbl, "Early-difference weighted comparison.")
      },
      poisson_reg = add_cmp("Overdispersion-robust (NB)", "negbin_reg", tbl, "Allows extra-Poisson count variance (negative binomial)."),
      negbin_reg = add_cmp("Standard Poisson", "poisson_reg", tbl, "Equidispersion Poisson baseline for comparison."),
      NULL
    )
  }

  # Outlier sensitivity pass when applicable
  n_out <- 0L
  if (!identical(tbl$type, "nested") && test %in% c("welch_t", "student_t", "mann_whitney", "paired_t", "wilcoxon_paired",
                                                     "one_sample_t", "one_sample_wilcox", "anova", "anova_dunnett",
                                                     "welch_anova", "kruskal", "linreg")) {
    clean_res <- remove_tukey_outliers_tbl(tbl, test)
    n_out <- clean_res$n_removed
    if (n_out > 0L) {
      out_lbl <- if (identical(test, "linreg")) "Without high-Cook's-D points" else "Without Tukey outliers (1.5\u00D7IQR)"
      add_cmp(out_lbl, test, clean_res$tbl,
              sprintf("Same %s test after excluding %d extreme point(s).", TESTS[[test]]$label, n_out))
    }
  }

  if (!length(rows)) {
    return(list(available = FALSE, reason = sprintf("No automatic sensitivity comparator is defined for %s.", res$label)))
  }

  tab <- do.call(rbind, rows)
  rownames(tab) <- NULL
  differs <- tab$Agreement == "Differs"
  agree <- !any(differs)
  n_cmp <- nrow(tab)
  headline <- if (agree) {
    sprintf("Conclusions agree across %d sensitivity check%s", n_cmp, if (n_cmp > 1L) "s" else "")
  } else {
    sprintf("Sensitive: %d of %d check%s reached a different significance conclusion", sum(differs), n_cmp, if (n_cmp > 1L) "s" else "")
  }
  detail <- if (agree) {
    sprintf("Your primary %s decision (%s at \u03B1 = %s) holds across alternative specifications%s.",
            res$label, if (prim_sig) "significant" else "not significant", alpha,
            if (n_out > 0L) sprintf(", including excluding %d extreme point(s)", n_out) else "")
  } else {
    sprintf("The decision changes under: %s. Inspect distributions, variance assumptions or outliers before concluding.",
            paste(tab$Method[differs], collapse = "; "))
  }

  list(
    available = TRUE,
    status = if (agree) "agree" else "sensitive",
    headline = headline,
    detail = detail,
    n_outliers = n_out,
    table = tab
  )
}

#' Summarise exploratory multiplicity across repeated runs on the active table
multiplicity_summary <- function(run_history) {
  if (is.null(run_history) || !length(run_history)) {
    return(list(n_runs = 0L, n_distinct = 0L, tests = character(), warn = FALSE, label = ""))
  }
  tests <- vapply(run_history, function(x) as.character(x$test %||% ""), character(1))
  tests <- tests[nzchar(tests)]
  n_runs <- length(tests)
  uniq <- unique(tests)
  n_distinct <- length(uniq)
  warn <- n_distinct >= 3L || n_runs >= 4L
  lbl <- if (n_distinct == 0L) "" else if (warn) {
    sprintf("%d tests run on this table (%d runs) \u2014 treat unadjusted exploratory checks cautiously", n_distinct, n_runs)
  } else {
    sprintf("%d test run%s on this table", n_runs, if (n_runs > 1L) "s" else "")
  }
  list(n_runs = n_runs, n_distinct = n_distinct, tests = uniq, warn = warn, label = lbl)
}
