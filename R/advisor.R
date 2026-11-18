# Rule-based test advisor ---------------------------------------------------------
# No AI: every recommendation comes from the explicit rules below and gives its reasons.

TESTS <- list(
  describe        = list(label = "Descriptive statistics", family = "column", kind = "describe"),
  one_sample_t    = list(label = "One-sample t test", family = "column", kind = "parametric"),
  one_sample_wilcox = list(label = "Wilcoxon signed-rank test (one sample)", family = "column", kind = "nonparametric"),
  welch_t         = list(label = "Unpaired t test with Welch's correction", family = "column", kind = "parametric"),
  student_t       = list(label = "Unpaired t test (Student, equal variances)", family = "column", kind = "parametric"),
  mann_whitney    = list(label = "Mann-Whitney test", family = "column", kind = "nonparametric"),
  paired_t        = list(label = "Paired t test", family = "column", kind = "parametric"),
  wilcoxon_paired = list(label = "Wilcoxon matched-pairs signed-rank test", family = "column", kind = "nonparametric"),
  anova           = list(label = "One-way ANOVA + Tukey's multiple comparisons", family = "column", kind = "parametric"),
  welch_anova     = list(label = "Welch's ANOVA + Games-Howell comparisons", family = "column", kind = "parametric"),
  kruskal         = list(label = "Kruskal-Wallis test + Dunn's comparisons", family = "column", kind = "nonparametric"),
  rm_anova        = list(label = "Repeated-measures one-way ANOVA", family = "column", kind = "parametric"),
  friedman        = list(label = "Friedman test", family = "column", kind = "nonparametric"),
  pearson         = list(label = "Pearson correlation", family = "xy", kind = "parametric"),
  spearman        = list(label = "Spearman correlation", family = "xy", kind = "nonparametric"),
  linreg          = list(label = "Simple linear regression", family = "xy", kind = "parametric"),
  chisq           = list(label = "Chi-square test", family = "contingency", kind = "test"),
  fisher          = list(label = "Fisher's exact test", family = "contingency", kind = "test"),
  roc             = list(label = "ROC curve & area under the curve (AUC)", family = "column", kind = "diagnostic"),
  boot_diff       = list(label = "Bootstrap confidence intervals for the difference + permutation test", family = "column", kind = "resampling"),
  boot_cor        = list(label = "Bootstrap confidence interval for the correlation and slope", family = "xy", kind = "resampling"),
  dose_response   = list(label = "Dose-response curve (4-parameter logistic, EC50/IC50)", family = "xy", kind = "curve"),
  twoway_anova    = list(label = "Two-way ANOVA + Sidak comparisons", family = "grouped", kind = "parametric"),
  twoway_log      = list(label = "Two-way ANOVA on log-transformed values", family = "grouped", kind = "parametric"),
  km_logrank      = list(label = "Kaplan-Meier + log-rank (Mantel-Cox) test", family = "survival", kind = "survival"),
  km_gehan        = list(label = "Kaplan-Meier + Gehan-Breslow-Wilcoxon test", family = "survival", kind = "survival"),
  reverse_km      = list(label = "Median follow-up (reverse Kaplan-Meier)", family = "survival", kind = "survival"),
  pca             = list(label = "Principal component analysis (PCA)", family = "multivariable", kind = "multivariate"),
  mixed_model     = list(label = "Linear mixed model (random intercept per unit)", family = "nested", kind = "parametric"),
  volcano         = list(label = "Volcano analysis: every variable compared between two groups, with false discovery rate", family = "multivariable", kind = "multiple"),
  multi_linreg    = list(label = "Multiple linear regression", family = "dataset", kind = "parametric"),
  logistic        = list(label = "Logistic regression (odds ratios)", family = "dataset", kind = "parametric")
)

#' Why some tests are reported as a pair ("X + Y"): what each part does. Shown as a "?" next
#' to the test name. Plain-language summaries of the standard rationale in the textbooks cited
#' on the Learn page (Motulsky; Altman; Kirkwood & Sterne; Collett).
TEST_COMBO_WHY <- list(
  anova = "One-way ANOVA answers one question: does any group mean differ from the others? It does not say which. Tukey's test then compares every pair of groups while keeping the overall chance of a false positive at 5%; running separate t tests for each pair would not.",
  welch_anova = "Welch's ANOVA tests whether any group means differ without assuming equal SDs. Games-Howell then compares every pair of groups, also without assuming equal SDs, and keeps the overall chance of a false positive at 5%.",
  kruskal = "Kruskal-Wallis is the rank-based test of whether any group differs; it does not say which. Dunn's test then compares pairs of groups on the same ranks, with p values adjusted for the number of comparisons.",
  twoway_anova = "Two-way ANOVA tests the effect of each factor and their interaction (whether the effect of one depends on the other). Sidak's comparisons then compare the levels of one factor within each level of the other, with p values adjusted for the number of comparisons.",
  twoway_log = "Analysing log values turns fold (multiplicative) effects into additive ones and evens out the spread when SDs grow with the mean; the two-way ANOVA is then run on the log values.",
  km_logrank = "Kaplan-Meier estimates each group's survival curve, correctly using subjects whose event was not seen (censored). It describes the curves but does not test them. The log-rank (Mantel-Cox) test then compares the whole curves, weighting every event time equally; it is most powerful when the hazards are proportional (curves do not cross).",
  km_gehan = "Kaplan-Meier estimates each group's survival curve, correctly using censored subjects, but does not test them. The Gehan-Breslow-Wilcoxon test compares the curves giving more weight to early events, when more subjects are at risk; it suits curves that cross or hazards that are not proportional.",
  roc = "The ROC curve plots sensitivity against 1 − specificity at every possible cut-off. The area under it (AUC) sums this up in one number: the probability that a randomly chosen positive scores higher than a randomly chosen negative (0.5 = no better than chance, 1 = perfect).",
  boot_diff = "The bootstrap resamples your data to give a confidence interval for the size of the difference (how big). The permutation test shuffles the group labels to give a p value (how surprising, if there were no difference). Neither assumes a normal distribution.",
  boot_cor = "Resampling the pairs gives confidence intervals for the correlation and the slope without assuming that the data are normally distributed.",
  dose_response = "The 4-parameter logistic curve fits the bottom, the top, the steepness (Hill slope) and the EC50/IC50: the concentration giving a response halfway between bottom and top.",
  volcano = "With many variables, some reach p < 0.05 by chance alone. Adjusting the p values for the false discovery rate (Benjamini-Hochberg) controls the expected share of false findings among the variables called significant."
)

#' Goals offered for each table type, in plain words.
GOALS <- list(
  column = c("Compare groups" = "compare",
             "Compare one group to a known/hypothetical value" = "one_sample",
             "Just describe my data (mean, SD, normality)" = "describe",
             "Estimate how big the difference is, with a bootstrap confidence interval (no normality assumption)" = "estimate",
             "Diagnostic accuracy: how well does a measurement separate positives from negatives? (ROC curve)" = "roc"),
  xy = c("Is there a relationship between X and Y? (correlation)" = "correlation",
         "Predict Y from X / fit a line (regression)" = "regression",
         "Fit a dose-response curve (EC50 / IC50)" = "dose_response"),
  grouped = c("Compare groups defined by two factors (two-way ANOVA)" = "twoway"),
  survival = c("Compare survival between groups (Kaplan-Meier)" = "km",
               "How long were subjects or samples followed? (reverse Kaplan-Meier)" = "followup"),
  contingency = c("Is the outcome associated with the group?" = "association"),
  dataset = c("How do several predictors relate to the outcome? (regression)" = "regression_multi"),
  nested = c("Compare groups (one value per experimental unit)" = "compare",
             "Just describe my data" = "describe"),
  multivariable = c("Find patterns / reduce many variables (PCA)" = "pca",
                    "Which variables differ between two groups? (volcano plot)" = "volcano")
)

tests_for_type <- function(type) {
  if (type == "nested") {   # unit-level versions of the group comparisons, plus the mixed model
    ids <- c("describe", "welch_t", "student_t", "mann_whitney", "paired_t", "wilcoxon_paired", "anova", "welch_anova", "kruskal",
             "rm_anova", "friedman", "mixed_model")
    return(stats::setNames(ids, vapply(TESTS[ids], `[[`, "", "label")))
  }
  ids <- names(TESTS)[vapply(TESTS, function(t) t$family == type, logical(1))]
  stats::setNames(ids, vapply(TESTS[ids], `[[`, "", "label"))
}

# Assumption checks ----------------------------------------------------------------

safe_shapiro <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) < 3 || length(x) > 5000 || stats::sd(x) == 0) return(NA_real_)
  stats::shapiro.test(x)$p.value
}

check_row <- function(check, result, status, detail) {
  data.frame(check = check, result = result, status = status, detail = detail,
             stringsAsFactors = FALSE)
}

#' Assumption checks for a column table. Returns list(normal, equal_var, checks df).
column_checks <- function(tbl) {
  long <- column_long(tbl)
  groups <- split(long$value, long$group)
  ns <- vapply(groups, length, integer(1))
  checks <- check_row("Sample size", paste(sprintf("%s: n=%d", names(ns), ns), collapse = ", "),
                      if (min(ns) >= 5) "ok" else "warn",
                      if (min(ns) >= 5) "Enough values to check assumptions."
                      else "Small groups: assumption checks have little power, so interpret them with caution.")

  if (isTRUE(tbl$paired) && length(groups) >= 2) {
    # normality of the differences / within-subject residuals
    wide <- do.call(cbind, groups)
    resid <- if (ncol(wide) == 2) wide[, 2] - wide[, 1] else as.vector(wide - rowMeans(wide))
    p <- safe_shapiro(resid)
    normal <- is.na(p) || p > 0.05
    checks <- rbind(checks, check_row(
      if (ncol(wide) == 2) "Normality of the differences" else "Normality of residuals",
      if (is.na(p)) "could not test" else sprintf("Shapiro-Wilk p = %s", fmt_p(p)),
      if (is.na(p)) "warn" else if (normal) "ok" else "bad",
      if (is.na(p)) "Too few pairs to test normality."
      else if (normal) "Consistent with a normal distribution."
      else "Differences do not look normally distributed, so a nonparametric test is safer."))
    return(list(normal = normal, equal_var = TRUE, checks = checks, n = ns))
  }

  ps <- vapply(groups, safe_shapiro, numeric(1))
  normal <- all(is.na(ps) | ps > 0.05)
  checks <- rbind(checks, check_row(
    "Normality (each group)",
    paste(sprintf("%s: %s", names(ps), ifelse(is.na(ps), "n/a", paste0("p=", fmt_p(ps)))), collapse = "; "),
    if (all(is.na(ps))) "warn" else if (normal) "ok" else "bad",
    if (all(is.na(ps))) "Too few values to test normality."
    else if (normal) "No group departs significantly from a normal (bell-shaped) distribution."
    else sprintf("Not normally distributed: %s. A nonparametric (rank-based) test is safer.",
                 paste(names(ps)[!is.na(ps) & ps <= 0.05], collapse = ", "))))

  equal_var <- TRUE
  if (length(groups) >= 2 && min(ns) >= 2) {
    lev <- tryCatch(car::leveneTest(value ~ group, data = long, center = stats::median),
                    error = function(e) NULL)
    if (!is.null(lev)) {
      p <- lev[["Pr(>F)"]][1]
      equal_var <- p > 0.05
      sds <- vapply(groups, stats::sd, numeric(1))
      checks <- rbind(checks, check_row(
        "Equal variances (Brown-Forsythe)",
        sprintf("p = %s; SD ratio = %.2f", fmt_p(p), max(sds) / min(sds)),
        if (equal_var) "ok" else "warn",
        if (equal_var) "Spread is similar across groups."
        else "Groups have different spreads, so a test that does not assume equal SDs (Welch) is used."))
    }
  }
  list(normal = normal, equal_var = equal_var, checks = checks, n = ns)
}

# Main entry point -------------------------------------------------------------------

#' @return list(test, reasons, checks, alternatives)
#' Recommend a test. Every recommendation for data with a grouping or pairing structure starts
#' with the independence check (what one value is), then the type-specific checks.
advise <- function(tbl, goal) {
  if (tbl$type == "nested") return(advise_nested(tbl, goal))
  a <- advise_core(tbl, goal)
  if (tbl$type %in% INDEPENDENCE_TYPES) a$checks <- rbind(independence_check(tbl), a$checks)
  a
}

INDEPENDENCE_TYPES <- c("column", "grouped", "xy", "multivariable", "dataset")
INDEPENDENCE_LARGE_N <- 20L   # Plotwise convention: many values per group hint at sub-samples

#' Traffic light: are the values independent experimental units? (Lazic et al. 2018)
independence_check <- function(tbl) {
  d <- table_design(tbl)
  lab <- "Independence (experimental unit)"
  if (tbl$type == "nested") {
    counts <- nested_counts(tbl)
    ok <- min(counts$Units) >= NESTED_MIN_UNITS
    return(check_row(lab, sprintf("%s: %s", paste(counts$Group, collapse = " / "),
                       paste(mapply(function(u, s) n_units_phrase(u, s, d), counts$Units, counts$`Sub-samples`), collapse = " / ")),
                     if (ok) "ok" else "bad",
                     if (ok) sprintf("Tests use one value per %s, so n is the number of %s, not of %s.", d$unit_name, plural_word(2, d$unit_name), plural_word(2, d$sub_name))
                     else sprintf("Fewer than %d %s in a group: results are descriptive only.", NESTED_MIN_UNITS, plural_word(NESTED_MIN_UNITS, d$unit_name))))
  }
  if (tbl$type == "dataset" && !is.null(tbl$roles$id) && nzchar(tbl$roles$id) && tbl$roles$id %in% names(tbl$data)) {
    idv <- trimws(as.character(tbl$data[[tbl$roles$id]]))
    if (any(duplicated(idv[idv != ""]))) return(check_row(lab, sprintf("'%s' repeats", tbl$roles$id), "bad",
      sprintf("Several rows share the same '%s'. Regression assumes each row is independent; average the rows of each %s first, or analyse them as nested data.", tbl$roles$id, tbl$roles$id)))
    return(check_row(lab, sprintf("one row per '%s'", tbl$roles$id), "ok", sprintf("Each row is a different '%s'.", tbl$roles$id)))
  }
  if (isTRUE(d$from_nested))
    return(check_row(lab, sprintf("one value per %s", d$unit_name), "ok",
                     sprintf("Each value is the mean of one %s's %s.", d$unit_name, plural_word(2, d$sub_name))))
  if (isTRUE(d$declared) && d$value == "unit")
    return(check_row(lab, sprintf("each value = one %s", d$unit_name), "ok",
                     sprintf("You said each value comes from a different, independently treated %s.", d$unit_name)))
  if (isTRUE(d$declared) && d$value == "subsample")
    return(check_row(lab, "sub-samples declared", "bad",
                     "Several values come from the same unit. Use a Nested table (Group, Unit, Value) so Plotwise can analyse one value per unit."))
  n <- tryCatch(switch(tbl$type, column = max(table(column_long(tbl)$group)), grouped = max(table(interaction(grouped_long(tbl)$A, grouped_long(tbl)$B))),
                       xy = nrow(xy_long(tbl)), dataset = nrow(tbl$data), multivariable = { s <- multivariable_split(tbl); if (is.null(s$group)) nrow(s$numeric) else max(table(s$group)) }),
                error = function(e) NA)
  big <- is.finite(n) && n >= INDEPENDENCE_LARGE_N && tbl$type %in% c("column", "grouped")
  check_row(lab, "not stated", "warn",
            paste(if (big) sprintf("Up to %d values per group. If these are cells, wells, fields of view or repeated readings from a few animals or cultures, they are not independent and n is overstated (pseudoreplication). ", n)
                  else "",
                  "Tests assume each value comes from a different, independently treated unit (animal, culture, patient, batch). If several values come from the same unit, use a Nested table."))
}

advise_core <- function(tbl, goal) {
  reasons <- character()
  checks <- NULL
  alt <- character()

  if (tbl$type == "column" && goal == "estimate") {
    chk <- column_checks(tbl)
    nmin <- min(chk$n)
    long <- column_long(tbl)
    checks <- rbind(chk$checks[-1, , drop = FALSE],
                    boot_conditions(split(long$value, long$group), isTRUE(tbl$paired), if (chk$normal) "mean" else "median"))
    if (nmin < BOOT_MIN_N) {
      alt <- advise(tbl, "compare")
      return(list(test = alt$test, checks = checks, alternatives = character(),
                  reasons = c(sprintf("The bootstrap needs at least %d values per group (ideally 35 or more); your smallest group has %d.", BOOT_MIN_N, nmin),
                              sprintf("Instead, %s gives a confidence interval or test that works with small samples.", TESTS[[alt$test]]$label),
                              "See 'When can I use the bootstrap?' on the Learn page.")))
    }
    return(list(test = "boot_diff", checks = checks, alternatives = character(),
                reasons = c("The bootstrap resamples your own data thousands of times to estimate how uncertain the difference is. It gives a 95% confidence interval without assuming a normal distribution.",
                            "This puts the focus on how big the effect is (estimation), not just whether p < 0.05.",
                            if (chk$normal) "Your data look normal, so the difference in means is bootstrapped (choose 'Median' below if you prefer)."
                            else "Your data don't look normal, so the difference in medians is bootstrapped (choose 'Mean' below if you prefer).",
                            "A permutation test (shuffling the group labels) gives the matching p value.",
                            if (isTRUE(tbl$paired)) "Rows are paired, so whole pairs are resampled." else NULL)))
  }
  if (tbl$type == "column" && goal == "roc") {
    long <- column_long(tbl); ns <- table(long$group)
    if (length(ns) != 2) stop("A ROC curve needs exactly two columns: first the negatives / controls (without the condition), then the positives / cases (with it). Delete or move the other columns.")
    checks <- check_row("Group sizes", sprintf("%s: n=%d; %s: n=%d", names(ns)[1], ns[1], names(ns)[2], ns[2]),
                        if (min(ns) >= 20) "ok" else "warn",
                        if (min(ns) >= 20) "Reasonable numbers for estimating sensitivity and specificity."
                        else "Small groups: the AUC and the best cut-off will be imprecise (wide confidence intervals).")
    return(list(test = "roc", checks = checks, alternatives = character(),
                reasons = c(sprintf("Column 1 ('%s') is treated as the negatives / controls and column 2 ('%s') as the positives / cases. Swap the columns if this is the wrong way round.", names(ns)[1], names(ns)[2]),
                            "A ROC curve shows sensitivity and specificity at every possible cut-off of your measurement.",
                            "The area under the curve (AUC) summarises how well the measurement separates the two groups.")))
  }
  if (tbl$type == "grouped") {
    chk <- twoway_checks(tbl)
    log_ok <- !chk$normal && chk$positive && chk$skew > 0.5
    return(list(test = if (log_ok) "twoway_log" else "twoway_anova", checks = chk$checks,
                alternatives = if (log_ok) "twoway_anova" else "twoway_log",
                reasons = c("You have two factors (e.g. genotype and treatment). Two-way ANOVA tests each factor and whether they interact.",
                            "An interaction means the effect of one factor depends on the other (e.g. the drug works in wild-type but not knockout).",
                            if (log_ok) "Residuals are not normal and the values are positive and right-skewed, so analysing log-transformed values is recommended."
                            else if (!chk$normal) "Residuals are not normal. There is no simple nonparametric two-way ANOVA; with similar group sizes ANOVA is fairly robust, but interpret borderline p values carefully."
                            else "Residuals look normal, so ordinary two-way ANOVA is appropriate.",
                            "Groups of the second factor are then compared within each level of the first factor (Sidak-adjusted).")))
  }
  if (tbl$type == "survival") {
    chk <- survival_checks(tbl)
    if (goal == "followup")
      return(list(test = "reverse_km", checks = chk$checks, alternatives = character(),
                  reasons = c("Reverse Kaplan-Meier estimates median follow-up by treating censoring as the 'event'.",
                              "It is the standard way to report follow-up in clinical studies (the simple median of times underestimates it).")))
    if (chk$groups < 2)
      return(list(test = "km_logrank", checks = chk$checks, alternatives = character(),
                  reasons = c("You have one group: the Kaplan-Meier method estimates the survival curve and median survival.",
                              "Add a Group column to compare groups.")))
    t <- if (chk$ph_ok) "km_logrank" else "km_gehan"
    return(list(test = t, checks = chk$checks, alternatives = setdiff(c("km_logrank", "km_gehan"), t),
                reasons = c(sprintf("You are comparing time-to-event between %d groups, with some subjects censored.", chk$groups),
                            "Kaplan-Meier curves correctly use the information from censored subjects.",
                            if (chk$ph_ok) "The hazards look proportional, so the log-rank test (the standard choice) is used, with a Cox hazard ratio."
                            else "The hazards don't look proportional (curves may cross), so the Gehan-Breslow-Wilcoxon test, which weights early differences more, is suggested.")))
  }

  if (tbl$type == "column") {
    k <- nlevels(column_long(tbl)$group)
    if (goal == "describe") {
      chk <- column_checks(tbl)
      return(list(test = "describe", checks = chk$checks, alternatives = character(),
                  reasons = "You asked to describe your data: mean, SD, SEM, 95% CI, median and a normality check for each group."))
    }
    if (goal == "one_sample") {
      tb1 <- tbl; tb1$paired <- FALSE
      chk <- column_checks(tb1)
      t <- if (chk$normal) "one_sample_t" else "one_sample_wilcox"
      reasons <- c("You are comparing a group's values to a single known number (e.g. a reference value).",
                   if (chk$normal) "The data look normally distributed, so the t test is appropriate."
                   else "The data don't look normally distributed, so the rank-based Wilcoxon test is used.")
      return(list(test = t, reasons = reasons, checks = chk$checks,
                  alternatives = setdiff(c("one_sample_t", "one_sample_wilcox"), t)))
    }
    chk <- column_checks(tbl)
    checks <- chk$checks
    paired <- isTRUE(tbl$paired)
    reasons <- c(reasons, sprintf("You have %d groups.", k),
                 if (paired) "Values in the same row come from the same subject (paired / repeated measures)."
                 else "The groups are independent (different subjects in each column).")
    if (k < 2) {
      return(list(test = "describe", reasons = "Only one group has data. Add a second group to compare, or choose 'compare to a hypothetical value'.",
                  checks = checks, alternatives = character()))
    }
    if (k == 2 && !paired) {
      if (chk$normal) {
        t <- "welch_t"; alt <- c("student_t", "mann_whitney", "boot_diff")
        reasons <- c(reasons, "Both groups look normally distributed, so a t test is appropriate.",
                     "Welch's version is recommended: it stays accurate whether or not the two groups have the same SD.")
      } else {
        t <- "mann_whitney"; alt <- c("welch_t", "boot_diff")
        reasons <- c(reasons, "At least one group is not normally distributed, so the Mann-Whitney test (compares ranks) is safer.")
      }
    } else if (k == 2 && paired) {
      if (chk$normal) { t <- "paired_t"; alt <- "wilcoxon_paired"
        reasons <- c(reasons, "The before/after differences look normal, so the paired t test is appropriate.")
      } else { t <- "wilcoxon_paired"; alt <- "paired_t"
        reasons <- c(reasons, "The differences are not normally distributed, so the Wilcoxon matched-pairs test is safer.")
      }
    } else if (!paired) {
      if (!chk$normal) { t <- "kruskal"; alt <- c("anova", "welch_anova")
        reasons <- c(reasons, "Not all groups look normally distributed, so the Kruskal-Wallis test (rank-based ANOVA) is safer.",
                     "Dunn's test then tells you which pairs of groups differ.")
      } else if (!chk$equal_var) { t <- "welch_anova"; alt <- c("anova", "kruskal")
        reasons <- c(reasons, "Data look normal but groups have different spreads, so Welch's ANOVA is used.",
                     "Games-Howell comparisons then tell you which pairs differ.")
      } else { t <- "anova"; alt <- c("welch_anova", "kruskal")
        reasons <- c(reasons, "Data look normal with similar spreads, so ordinary one-way ANOVA is appropriate.",
                     "Tukey's test then compares every pair of groups while controlling false positives.")
      }
    } else {
      if (chk$normal) { t <- "rm_anova"; alt <- "friedman"
        reasons <- c(reasons, "Residuals look normal, so repeated-measures ANOVA is appropriate.")
      } else { t <- "friedman"; alt <- "rm_anova"
        reasons <- c(reasons, "Residuals are not normal, so the Friedman test (rank-based) is safer.")
      }
    }
    if (any(chk$n < 3)) reasons <- c(reasons, "Caution: some groups have fewer than 3 values. Results will be very uncertain.")
    return(list(test = t, reasons = reasons, checks = checks, alternatives = alt))
  }

  if (tbl$type == "xy") {
    l <- xy_long(tbl)
    s1 <- l[l$series == levels(l$series)[1], ]
    px <- safe_shapiro(s1$x); py <- safe_shapiro(s1$y)
    normal <- (is.na(px) || px > 0.05) && (is.na(py) || py > 0.05)
    checks <- rbind(
      check_row("Number of XY pairs", as.character(nrow(s1)), if (nrow(s1) >= 8) "ok" else "warn",
                if (nrow(s1) >= 8) "Reasonable number of points." else "Few points: estimates will be imprecise."),
      check_row("Normality of X and Y", sprintf("X p=%s, Y p=%s", fmt_p(px), fmt_p(py)),
                if (normal) "ok" else "warn",
                if (normal) "Both look roughly normal." else "At least one variable is skewed or has outliers."))
    if (goal == "dose_response") {
      pr <- dose_prep(tbl)
      nx <- length(unique(pr$data$lx))
      checks <- rbind(
        check_row("Number of doses", sprintf("%d different X values", nx), if (nx >= 6) "ok" else if (nx >= 4) "warn" else "bad",
                  if (nx >= 6) "Enough doses to define both plateaus and the slope."
                  else "Fitting 4 parameters needs several doses; aim for 6–12 spread across the whole response range."),
        check_row("X axis", if (pr$scale == "conc") "concentrations → log10" else "already log values", "ok",
                  if (pr$scale == "conc") "X spans a wide range, so it is treated as concentration and log-transformed (you can change this below)."
                  else "X looks like log values already (you can change this below)."),
        check_row("Replicates", if (isTRUE(tbl$replicates)) "Y columns = replicates" else "Y columns = separate curves", "ok",
                  if (isTRUE(tbl$replicates)) "All Y columns are fitted together as one curve."
                  else "Each Y column gets its own curve, and EC50s are compared. Tick 'Y columns are replicates' on the Data page if they are repeats."))
      return(list(test = "dose_response", checks = checks, alternatives = character(),
                  reasons = c("A sigmoidal (S-shaped) dose-response curve is fitted: bottom plateau, top plateau, Hill slope and EC50.",
                              "EC50 (or IC50 for inhibition) is the concentration giving a response halfway between bottom and top.",
                              "If your data are normalised to 0–100%, consider fixing Bottom = 0 and Top = 100.")))
    }
    if (goal == "regression") {
      return(list(test = "linreg", checks = checks, alternatives = c("pearson", "spearman"),
                  reasons = c("You want to describe how Y changes as X changes and predict Y from X.",
                              "Linear regression fits the best straight line and gives the slope (change in Y per unit X) and R².",
                              "After fitting, check the residual plot: points should scatter randomly around zero.")))
    }
    t <- if (normal) "pearson" else "spearman"
    return(list(test = t, checks = checks, alternatives = setdiff(c("pearson", "spearman", "linreg", "boot_cor"), t),
                reasons = c("You want to know whether X and Y go up or down together.",
                            if (normal) "Both variables look normally distributed, so Pearson's r is appropriate."
                            else "At least one variable is not normal, so Spearman's rank correlation is safer and resistant to outliers.")))
  }

  if (tbl$type == "contingency") {
    m <- contingency_matrix(tbl)
    exp <- suppressWarnings(stats::chisq.test(m, correct = FALSE)$expected)
    small <- sum(exp < 5) / length(exp)
    checks <- check_row("Expected counts", sprintf("smallest = %.1f; %.0f%% of cells < 5", min(exp), 100 * small),
                        if (min(exp) >= 5) "ok" else "warn",
                        if (min(exp) >= 5) "All expected counts are at least 5, so the chi-square approximation is fine."
                        else "Some expected counts are below 5, so the chi-square approximation may be inaccurate.")
    is2x2 <- all(dim(m) == 2)
    t <- if (is2x2 || min(exp) < 5) "fisher" else "chisq"
    reasons <- c(sprintf("Your table has %d rows × %d columns of counts.", nrow(m), ncol(m)),
                 if (is2x2) "For a 2×2 table Fisher's exact test is recommended: it computes the exact p value."
                 else if (t == "fisher") "Some expected counts are small, so Fisher's exact test is safer than chi-square."
                 else "Expected counts are large enough, so the chi-square test is appropriate.",
                 if (is2x2) "The odds ratio and relative risk (with 95% CIs) will also be reported." else NULL)
    return(list(test = t, reasons = reasons, checks = checks, alternatives = setdiff(c("chisq", "fisher"), t)))
  }

  if (tbl$type == "dataset") {
    ty <- tbl$types[[tbl$roles$outcome]] %||% (if (is.numeric(tbl$data[[tbl$roles$outcome]])) "number" else "category")
    yv <- trimws(as.character(tbl$data[[tbl$roles$outcome]])); nlev <- length(unique(yv[!is.na(yv) & yv != ""]))
    logit <- ty == "binary" || (ty != "number" && ty != "count" && nlev == 2)
    t <- if (logit) "logistic" else "multi_linreg"
    rf <- tryCatch(regression_frame(tbl, if (logit) "logistic" else "linear"), error = function(e) NULL)
    k <- if (is.null(rf)) NA else ncol(stats::model.matrix(rf$formula, rf$data)) - 1
    per <- if (is.null(rf)) NA else if (logit) min(sum(rf$data[[rf$y]] == 1), sum(rf$data[[rf$y]] == 0)) / k else rf$n_used / k
    checks <- if (!is.null(rf)) rbind(
      check_row("Rows used", sprintf("%d of %d (complete cases)", rf$n_used, rf$n_total), if (rf$n_dropped / rf$n_total > 0.2) "warn" else "ok",
                if (rf$n_dropped) "Rows with a missing value in the outcome or a predictor are left out." else "No missing values in the columns used."),
      check_row(if (logit) "Events per parameter" else "Observations per parameter", sprintf("%.1f", per), if (per >= REG_MIN_PER_PARAM) "ok" else if (per >= 5) "warn" else "bad",
                if (per >= REG_MIN_PER_PARAM) "Enough data for the number of predictors." else "Few observations per coefficient: use fewer predictors or more data."))
    return(list(test = t, checks = checks, alternatives = character(),
                reasons = c(sprintf("The outcome '%s' is %s and there are %d predictors (%s).", tbl$roles$outcome, if (logit) "a yes/no variable" else "a number",
                                    length(tbl$roles$predictors), paste(tbl$roles$predictors, collapse = ", ")),
                            if (logit) "Logistic regression gives an odds ratio for each predictor, adjusted for the others."
                            else "Multiple linear regression gives the change in the outcome for each predictor, adjusted for the others.",
                            if (!is.null(rf) && length(rf$cats)) sprintf("Categories are compared with a reference level: %s.", paste(sprintf("%s = %s", rf$cats, vapply(rf$cats, function(c) levels(rf$data[[c]])[1], "")), collapse = "; ")) else NULL,
                            "Each row must be an independent observation (one animal, patient, sample).")))
  }
  if (tbl$type == "multivariable" && goal == "volcano") {
    s <- multivariable_split(tbl)
    if (is.null(s$group)) stop("A volcano plot compares two groups: add a text column with the group of each sample (e.g. Control / Treated).")
    ng <- table(s$group); pos <- all(as.matrix(s$numeric) > 0)
    checks <- rbind(
      check_row("Groups", paste(sprintf("%s: n=%d", names(ng), ng), collapse = ", "),
                if (length(ng) == 2 && min(ng) >= 3) "ok" else if (length(ng) > 2) "warn" else "bad",
                if (length(ng) > 2) "More than two groups: choose the two to compare below (the first is the reference)."
                else if (min(ng) < 3) "Fewer than 3 samples in a group: per-variable tests are unreliable." else "Two groups to compare."),
      check_row("Multiple testing", sprintf("%d variables", ncol(s$numeric)), "ok",
                "Testing many variables produces false positives by chance; p values are adjusted (Benjamini-Hochberg false discovery rate)."),
      check_row("Scale", if (pos) "all values positive" else "zero or negative values", "ok",
                if (pos) "Fold changes are computed on log2 values (ratios), which suits concentrations, intensities and expression."
                else "Differences are used instead of fold changes."))
    return(list(test = "volcano", checks = checks, alternatives = character(),
                reasons = c("Each variable is compared between the two groups (Welch's t test on log2 values by default).",
                            "Because many variables are tested, p values are adjusted to control the false discovery rate (Benjamini & Hochberg 1995).",
                            "The volcano plot shows the size of each change (fold change) against its evidence (\u2212log10 p).",
                            "Each row must be an independent sample: technical repeats of one sample should be averaged first.")))
  }
  if (tbl$type == "multivariable") {
    s <- multivariable_split(tbl)
    p <- ncol(s$numeric); n <- nrow(s$numeric)
    checks <- rbind(
      check_row("Variables / rows", sprintf("%d numeric variables, %d complete rows", p, n),
                if (n >= 5 * p) "ok" else "warn",
                if (n >= 5 * p) "Enough rows relative to variables."
                else "Rule of thumb: at least 5 rows per variable gives stable PCA results."),
      check_row("Scaling", "variables standardised", "ok",
                "Each variable is scaled to SD = 1 so variables measured in large units don't dominate."))
    return(list(test = "pca", checks = checks, alternatives = character(),
                reasons = c("PCA summarises many correlated variables into a few 'principal components'.",
                            "The scores plot shows whether samples (and groups) cluster; the loadings show which variables drive each component.")))
  }
  stop("Unknown table type")
}

#' Nested (sub-sampled) data: advise on the unit means, and say so.
advise_nested <- function(tbl, goal) {
  design <- table_design(tbl)
  ct <- units_to_column(tbl)
  unit_row <- independence_check(tbl)
  if (goal == "describe") return(list(test = "describe", checks = unit_row, alternatives = character(),
    reasons = sprintf("Each group is summarised by the means of its %s.", plural_word(2, design$unit_name))))
  a <- suppressWarnings(advise_core(ct, "compare"))     # tiny groups make the variance check warn; the unit row covers that
  a$checks <- rbind(unit_row, a$checks)
  a$alternatives <- unique(c(setdiff(a$alternatives, "boot_diff"), "mixed_model"))
  a$reasons <- c(sprintf("Several %s were measured in each %s. They are not independent, so Plotwise first averages them: one value per %s (Lazic 2010).",
                         plural_word(2, design$sub_name), design$unit_name, design$unit_name),
                 if (ct$structure != "independent") sprintf("The same %s appear in more than one group, so the comparison is paired / repeated measures by %s.", plural_word(2, design$unit_name), design$unit_name),
                 a$reasons,
                 sprintf("Alternative: a linear mixed model uses every %s with a random intercept per %s; it gives similar answers and copes better with very unequal numbers of %s per %s.",
                         design$sub_name, design$unit_name, plural_word(2, design$sub_name), design$unit_name))
  if (a$test == "boot_diff") a$test <- "welch_t"
  a
}
