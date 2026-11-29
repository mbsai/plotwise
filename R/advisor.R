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
  anova_dunnett   = list(label = "One-way ANOVA + Dunnett's comparisons vs control", family = "column", kind = "parametric"),
  welch_anova     = list(label = "Welch's ANOVA + Games-Howell comparisons", family = "column", kind = "parametric"),
  kruskal         = list(label = "Kruskal-Wallis test + Dunn's comparisons", family = "column", kind = "nonparametric"),
  rm_anova        = list(label = "Repeated-measures one-way ANOVA + Holm paired comparisons", family = "column", kind = "parametric"),
  friedman        = list(label = "Friedman test + Holm Wilcoxon comparisons", family = "column", kind = "nonparametric"),
  bland_altman    = list(label = "Bland-Altman method comparison (bias + limits of agreement)", family = "column", kind = "agreement"),
  icc             = list(label = "Intraclass correlation coefficient (ICC)", family = "column", kind = "reliability"),
  pearson         = list(label = "Pearson correlation", family = "xy", kind = "parametric"),
  spearman        = list(label = "Spearman correlation", family = "xy", kind = "nonparametric"),
  kendall         = list(label = "Kendall's tau-b rank correlation", family = "xy", kind = "nonparametric"),
  linreg          = list(label = "Simple linear regression", family = "xy", kind = "parametric"),
  chisq           = list(label = "Chi-square test", family = "contingency", kind = "test"),
  fisher          = list(label = "Fisher's exact test", family = "contingency", kind = "test"),
  mcnemar         = list(label = "McNemar's test (paired 2\u00D72 counts)", family = "contingency", kind = "test"),
  goodness_of_fit = list(label = "Goodness-of-fit test (exact binomial / chi-square)", family = "contingency", kind = "test"),
  cochran_armitage = list(label = "Cochran-Armitage test for trend (ordered proportions)", family = "contingency", kind = "test"),
  diag_2x2        = list(label = "2\u00D72 diagnostic accuracy (sensitivity, specificity, PPV, NPV, LR)", family = "contingency", kind = "diagnostic"),
  cohens_kappa    = list(label = "Cohen's kappa (categorical agreement)", family = "contingency", kind = "agreement"),
  roc             = list(label = "ROC curve & area under the curve (AUC)", family = "column", kind = "diagnostic"),
  boot_diff       = list(label = "Bootstrap confidence intervals for the difference + permutation test", family = "column", kind = "resampling"),
  boot_cor        = list(label = "Bootstrap confidence interval for the correlation and slope", family = "xy", kind = "resampling"),
  dose_response   = list(label = "Dose-response curve (4-parameter logistic, EC50/IC50)", family = "xy", kind = "curve"),
  twoway_anova    = list(label = "Two-way ANOVA + Sidak comparisons", family = "grouped", kind = "parametric"),
  twoway_log      = list(label = "Two-way ANOVA on log-transformed values + Sidak comparisons", family = "grouped", kind = "parametric"),
  twoway_rm       = list(label = "Two-way repeated-measures / mixed ANOVA + simple-effects comparisons", family = "grouped", kind = "parametric"),
  km_logrank      = list(label = "Kaplan-Meier + log-rank (Mantel-Cox) test", family = "survival", kind = "survival"),
  km_gehan        = list(label = "Kaplan-Meier + Peto-Peto weighted log-rank test", family = "survival", kind = "survival"),
  reverse_km      = list(label = "Median follow-up (reverse Kaplan-Meier)", family = "survival", kind = "survival"),
  rmst            = list(label = "Restricted mean survival time (RMST)", family = "survival", kind = "survival"),
  pca             = list(label = "Principal component analysis (PCA)", family = "multivariable", kind = "multivariate"),
  mixed_model     = list(label = "Linear mixed model (random intercept per unit)", family = "nested", kind = "parametric"),
  volcano         = list(label = "Volcano analysis: every variable compared between two groups, with false discovery rate", family = "multivariable", kind = "multiple"),
  cronbach_alpha  = list(label = "Cronbach's alpha (internal consistency)", family = "multivariable", kind = "reliability"),
  multi_linreg    = list(label = "Multiple linear regression", family = "dataset", kind = "parametric"),
  logistic        = list(label = "Logistic regression (odds ratios)", family = "dataset", kind = "parametric"),
  multi_cox       = list(label = "Multivariable Cox proportional hazards regression", family = "dataset", kind = "survival"),
  poisson_reg     = list(label = "Poisson regression (count outcomes, incidence rate ratios)", family = "dataset", kind = "parametric"),
  negbin_reg      = list(label = "Negative-binomial regression (overdispersed counts, IRRs)", family = "dataset", kind = "parametric"),
  ordinal_reg     = list(label = "Ordinal logistic regression (proportional odds ratios)", family = "dataset", kind = "parametric"),
  roc_compare     = list(label = "Paired ROC curve comparison (DeLong's test)", family = "dataset", kind = "diagnostic")
)

# Why some tests combine methods ("X + Y" or omnibus + follow-up / diagnostics): plain-language
# summaries used by tooltips and visible breakdown cards across Steps 2–3, Results, and Learn.
TEST_COMBO_WHY <- list(
  anova = "One-way ANOVA answers one question: does any group mean differ from the others? It does not say which. Tukey's test then compares every pair of groups while keeping the overall chance of a false positive at 5%; running separate t tests for each pair would not.",
  anova_dunnett = "One-way ANOVA tests whether any treatment differs overall; Dunnett's test then compares each treatment solely against the designated control while controlling the family-wise error rate, giving greater power than comparing all pairs with Tukey.",
  welch_anova = "Welch's ANOVA tests whether any group means differ without assuming equal SDs. Games-Howell then compares every pair of groups, also without assuming equal SDs, and keeps the overall chance of a false positive at 5%.",
  kruskal = "Kruskal-Wallis is the rank-based test of whether any group differs; it does not say which. Dunn's test then compares pairs of groups on the same ranks, with Holm-adjusted p values.",
  rm_anova = "Repeated-measures ANOVA (with Greenhouse-Geisser correction for sphericity) tests whether the condition means differ overall within the same subjects; Holm-adjusted paired t tests then identify which specific condition pairs differ.",
  friedman = "Friedman's test gives an overall rank-based test across repeated measurements on the same subjects; Holm-adjusted Wilcoxon signed-rank tests then pinpoint which pairs of conditions differ.",
  bland_altman = "Correlation only measures linear association, not agreement. Bland-Altman combines the mean difference (systematic bias CI), 95% limits of agreement (individual disagreement range with CIs), and a regression check for magnitude-dependent proportional bias.",
  icc = "Intraclass correlation decomposes subject and rater variance into one reliability coefficient with an exact/Satterthwaite 95% CI and F test against zero, and reports all six Shrout-Fleiss / McGraw-Wong formulations alongside the selected model.",
  twoway_anova = "Two-way Type III ANOVA tests each main factor and whether they interact. Sidak-adjusted simple-effects comparisons then compare levels of the second factor within each level of the first without inflating false positives.",
  twoway_log = "Log10 transformation turns fold (multiplicative) effects into additive ones and stabilises spread when SDs grow with the mean; Type III ANOVA tests factors and interaction on the log scale, followed by Sidak-adjusted comparisons within each level.",
  twoway_rm = "The two-way repeated-measures ANOVA (Greenhouse-Geisser corrected when complete) or REML linear mixed model (when subjects have missing time points) tests main effects and interaction, while adjusted simple-effects comparisons compare conditions within each group.",
  mixed_model = "A REML linear mixed model with a random intercept per experimental unit models all sub-samples without pseudoreplication, tests the overall group effect, and uses Tukey-adjusted estimated marginal means to identify which groups differ.",
  chisq = "Pearson's chi-square test gives the global p value for association across counts; for 2\u00D72 tables it is paired with the odds ratio, relative risk and risk difference (with 95% CIs) so you can see both significance and effect size.",
  fisher = "Fisher's exact test gives an exact global p value when expected counts are too small for chi-square; for 2\u00D72 tables it is paired with the odds ratio, relative risk and risk difference (with 95% CIs) to show effect size and direction.",
  mcnemar = "For paired 2\u00D72 responses on the same subjects, McNemar's mid-p test evaluates marginal shift using only the discordant pairs (paired with asymptotic and exact p values), while the matched odds ratio and Wald/Wilson CIs quantify how large the shift is.",
  goodness_of_fit = "Global binomial or chi-square goodness-of-fit tests whether the whole category distribution departs from expected proportions; standardised cell residuals and Wilson 95% CIs then pinpoint which categories drive the deviation.",
  cochran_armitage = "Unlike an unordered chi-square test, Cochran-Armitage concentrates power on a monotonic linear trend across ordered rows, while a departure-from-linearity check and per-group Wilson 95% CIs verify whether the trend is truly steady.",
  diag_2x2 = "A single test is insufficient for diagnostic evaluation: 2\u00D72 tables combine prevalence-independent sensitivity, specificity, likelihood ratios (Simel 95% CIs) and Youden's J with sample-prevalence predictive values (PPV, NPV) and Fisher's exact test.",
  cohens_kappa = "Raw percent agreement ignores agreement expected by chance alone. Cohen's kappa combines observed/chance agreement with chance-corrected \u03BA (Fleiss-Cohen-Everitt 95% CI) and, for 3+ categories, compares unweighted, linear and quadratic weights.",
  km_logrank = "Kaplan-Meier estimates survival curves using censored subjects; the log-rank test compares whole curves equally across follow-up time; and Cox regression adds the hazard ratio CI plus Schoenfeld proportional-hazards check.",
  km_gehan = "Kaplan-Meier estimates survival curves using censored subjects; the Peto-Peto weighted log-rank test gives greater weight to early differences; and Cox regression adds the hazard ratio CI plus Schoenfeld proportional-hazards check.",
  rmst = "When hazard ratios change over time or curves cross, RMST estimates the mean event-free time up to horizon \u03C4 (area under the Kaplan-Meier curve) per group, tests the overall difference, and adjusts pairwise RMST differences with Holm's method.",
  roc = "The ROC curve plots sensitivity against 1 \u2212 specificity across all thresholds; DeLong's 95% CI and Mann-Whitney U quantify discrimination (AUC), while Youden's index identifies a balanced candidate cut-off.",
  roc_compare = "Comparing two ROC curves on the same subjects induces positive correlation between AUCs; paired DeLong's test accounts for that covariance alongside individual biomarker AUCs, CIs and Youden cut-offs.",
  boot_diff = "The bootstrap resamples your data to give a bias-corrected (BCa) 95% CI for the size of the difference, while a permutation test shuffles group labels to give an exact-form p value (Holm-adjusted across 3+ groups).",
  boot_cor = "Resampling whole (X, Y) pairs gives BCa confidence intervals for both correlation and regression slope alongside a permutation p value, without assuming normality.",
  dose_response = "Each series fits a 4-parameter logistic curve (bottom, top, Hill slope, EC50/IC50) with CIs; when comparing 2+ curves, an extra sum-of-squares F test evaluates whether their logEC50 values differ.",
  volcano = "Each variable is tested individually and summarised by log2 fold change, then Benjamini-Hochberg FDR adjustment controls the expected proportion of false discoveries across all variables tested together.",
  cronbach_alpha = "Overall raw and standardised alpha measure scale internal consistency with Feldt's exact F-distribution CI, while corrected item-total correlations and alpha-if-dropped identify weak or reverse-scored items.",
  multi_linreg = "Multiple linear regression pairs adjusted partial slopes and an overall F test with collinearity (VIF), Cook's distance influence, residual normality and heteroscedasticity checks to verify model validity.",
  logistic = "Logistic regression pairs adjusted odds ratios (profile-likelihood 95% CIs) and a likelihood-ratio test with collinearity (VIF), influential-point, separation checks and in-sample ROC AUC.",
  multi_cox = "Multivariable Cox regression pairs adjusted hazard ratios and a likelihood-ratio test with collinearity (VIF) and the Grambsch-Therneau Schoenfeld test of the proportional-hazards assumption.",
  poisson_reg = "Poisson regression pairs adjusted incidence rate ratios and a likelihood-ratio test with collinearity (VIF) and a Cameron-Trivedi test for overdispersion to verify the Poisson mean-variance assumption.",
  negbin_reg = "Negative-binomial regression estimates an extra dispersion parameter \u03B8 alongside adjusted incidence rate ratios, likelihood-ratio test, collinearity (VIF) and Pearson dispersion checks.",
  ordinal_reg = "Proportional-odds ordinal regression pairs common adjusted odds ratios and category threshold parameters with collinearity (VIF) and an empirical binary-cut check of the parallel-slopes assumption."
)

# Data-aware step-by-step breakdown of why methods are combined in a given analysis.
# Returns NULL for genuinely single-method analyses (including 1-group KM or >2x2 chisq/fisher,
# or when the user toggles off optional follow-ups via `opts`).
combo_parts <- function(test, tbl = NULL, opts = list()) {
  if (is.null(test) || !test %in% names(TESTS)) return(NULL)
  is_tbl <- !is.null(tbl) && is.list(tbl) && !is.null(tbl$data)

  if (test %in% c("describe", "one_sample_t", "one_sample_wilcox", "welch_t", "student_t",
                  "mann_whitney", "paired_t", "wilcoxon_paired", "pearson", "spearman",
                  "kendall", "linreg", "reverse_km", "pca")) {
    return(NULL)
  }

  out <- function(title, parts, why) list(title = title, parts = parts, why_together = why)
  part <- function(step, detail) list(step = step, detail = detail)

  if (test == "anova") {
    ph <- opts$posthoc %||% "tukey"
    if (identical(ph, "none")) return(NULL)
    if (identical(ph, "dunnett")) {
      return(out("Why omnibus ANOVA + Dunnett comparisons vs control work together",
        list(part("1. One-way ANOVA F test", "Checks overall variation across control and all treatment groups using the shared residual variance."),
             part("2. Dunnett's many-to-one contrasts", "Compares each treatment exclusively against the designated control while controlling the family-wise Type I error rate.")),
        "Testing only treatment-vs-control pairs avoids wasting power on treatment-vs-treatment comparisons you did not ask about."))
    }
  }
  if (test %in% c("anova_dunnett", "welch_anova", "kruskal", "rm_anova", "friedman", "twoway_anova", "twoway_rm") &&
      identical(opts$posthoc, "none")) {
    return(NULL)
  }

  switch(test,
    anova = out("Why omnibus ANOVA + Tukey pairwise comparisons work together",
      list(part("1. One-way ANOVA F test", "Tests the global null hypothesis that all group means are equal without telling you which pairs differ."),
           part("2. Tukey HSD multiple comparisons", "Compares every pair of groups using the pooled error variance while keeping the overall false-positive rate at \u03B1.")),
      "Running separate t tests per pair would inflate false positives and miss the pooled variance estimate."),
    anova_dunnett = out("Why omnibus ANOVA + Dunnett comparisons vs control work together",
      list(part("1. One-way ANOVA F test", "Checks overall variation across control and all treatment groups using the shared residual variance."),
           part("2. Dunnett's many-to-one contrasts", "Compares each treatment exclusively against the designated control while controlling the family-wise Type I error rate.")),
      "Testing only treatment-vs-control pairs avoids wasting power on treatment-vs-treatment comparisons you did not ask about."),
    welch_anova = out("Why Welch's ANOVA + Games-Howell work together",
      list(part("1. Welch's F test", "Tests whether any group mean differs without assuming equal group SDs."),
           part("2. Games-Howell pairwise comparisons", "Compares every pair using separate group variances and Welch-Satterthwaite degrees of freedom, controlling family-wise error.")),
      "Paired together, neither the overall test nor the pairwise follow-ups rely on an equal-variance pre-test."),
    kruskal = out("Why Kruskal-Wallis + Dunn (Holm) work together",
      list(part("1. Kruskal-Wallis H test", "Tests globally whether any group tends to have larger values on pooled ranks."),
           part("2. Dunn's test with Holm adjustment", "Follows up with pairwise comparisons on the same rank sums and adjusts p values sequentially so family-wise error stays controlled.")),
      "Using consistent ranks across both steps avoids running unadjusted Mann-Whitney tests on pairs."),
    rm_anova = out("Why RM-ANOVA (Greenhouse-Geisser) + Holm paired t tests work together",
      list(part("1. Within-subject F test (GG-corrected)", "Tests overall condition differences within subjects while correcting degrees of freedom unconditionally for possible sphericity violations."),
           part("2. Holm-adjusted paired t tests", "Identifies which pairs of time points or conditions differ within the same subjects while controlling Type I error.")),
      "GG correction removes reliance on low-power Mauchly pre-tests, while Holm pairwise t tests handle unequal variance across differences better than a pooled error term."),
    friedman = out("Why Friedman test + Holm Wilcoxon comparisons work together",
      list(part("1. Friedman \u03C7\u00B2 test", "Tests globally across within-subject ranks whether all conditions have the same distribution."),
           part("2. Holm-adjusted Wilcoxon signed-rank comparisons", "Follows up on every pair of conditions within subjects with sequentially adjusted p values.")),
      "Together they provide distribution-free omnibus and pairwise inference for repeated measurements."),
    bland_altman = out("Why bias, limits of agreement, and proportional-bias checks are combined",
      list(part("1. Mean bias + one-sample t test & CI", "Measures systematic offset between the two methods."),
           part("2. 95% limits of agreement (\u00B11.96 SD) with CIs", "Shows the interval expected to contain 95% of individual method differences."),
           part("3. Regression of difference on average", "Checks whether disagreement widens or drifts with measurement magnitude (proportional bias).")),
      "Pearson correlation or ICC alone cannot separate systematic bias from random disagreement across the measurement range."),
    icc = out("Why one selected ICC + an all-forms reference table are combined",
      list(part("1. Specified Shrout-Fleiss / McGraw-Wong ICC", "Estimates reliability for your exact design (single vs average measures, agreement vs consistency) with its 95% CI and F test."),
           part("2. Complete 6-form comparison table", "Displays one-way and two-way ICC variants side by side so model sensitivity is immediately transparent.")),
      "Evaluating both the point estimate and 95% CI under the exact experimental model prevents misinterpreting relative consistency as absolute agreement."),
    twoway_anova = out("Why Type III two-way ANOVA + Sidak simple effects work together",
      list(part("1. Type III sums-of-squares ANOVA", "Tests main effects and their interaction simultaneously while adjusting correctly for unequal cell counts."),
           part("2. Sidak simple-effects comparisons", "Compares levels of Factor 2 within each level of Factor 1 using estimated marginal means and multiplicity adjustment.")),
      "When an interaction is present, main effects mislead; simple effects within each level reveal how one factor modifies the other."),
    twoway_log = if (identical(opts$posthoc, "none")) {
      out("Why log10 transform + Type III two-way ANOVA work together",
        list(part("1. Log10 transformation", "Stabilises cell variances and converts multiplicative fold changes into additive differences."),
             part("2. Type III sums-of-squares ANOVA", "Tests main effects and their interaction simultaneously on the log scale.")),
        "When SD grows proportionally with the mean, log transformation satisfies ANOVA assumptions cleanly.")
    } else {
      out("Why log10 transform + Type III two-way ANOVA + Sidak work together",
        list(part("1. Log10 transformation", "Stabilises cell variances and converts multiplicative fold changes into additive differences."),
             part("2. Type III ANOVA + Sidak simple effects", "Tests factors and interaction on the log scale and reports adjusted within-level comparisons.")),
        "When SD grows proportionally with the mean, log transformation satisfies ANOVA assumptions cleanly without discarding factorial structure.")
    },
    twoway_rm = {
      inc <- is_tbl && identical(tbl$type, "grouped") &&
        tryCatch(!grouped_rm_structure(grouped_long(tbl))$complete, error = function(e) FALSE)
      if (inc) out("Why REML mixed model + Sidak EMM comparisons work together",
        list(part("1. REML linear mixed model (random subject intercept)", "Retains subjects with missing time points or extra readings while testing both factors and their interaction."),
             part("2. Sidak-adjusted simple-effects EMMs", "Compares conditions within each level using estimated marginal means from the mixed model.")),
        "Ordinary RM-ANOVA drops any incomplete subject; combining REML with EMM contrasts preserves statistical power and handles unbalanced repeat counts.")
      else out("Why RM/mixed ANOVA (GG) + Holm simple effects work together",
        list(part("1. Greenhouse-Geisser RM/mixed ANOVA", "Tests within-subject, between-subject, and interaction F statistics while correcting within-subject df for non-sphericity."),
             part("2. Holm simple-effects comparisons", "Uses paired t tests for within-subject contrasts and Welch t tests for between-subject contrasts within each level.")),
        "Separating between- and within-subject error terms avoids pseudoreplication while giving properly adjusted cell comparisons.")
    },
    mixed_model = {
      k_grp <- if (is_tbl && identical(tbl$type, "nested")) tryCatch(nlevels(nested_long(tbl)$group), error = function(e) 3L) else 3L
      if (k_grp == 2L) out("Why REML linear mixed model + fixed-effect CI work together",
        list(part("1. REML mixed model (random intercept per unit)", "Uses every sub-sample while accounting for within-unit correlation so effective n reflects true units."),
             part("2. Fixed-effect difference, 95% CI & F test", "Estimates the magnitude and uncertainty of the group difference without pseudoreplication.")),
        "Averaging throws away sub-sample precision information when replicate counts vary; the mixed model weights units properly.")
      else if (identical(opts$posthoc, "none")) NULL
      else out("Why REML mixed model + marginal F test + Tukey EMMs work together",
        list(part("1. REML linear mixed model (random intercept per unit)", "Accounts for correlation among sub-samples from the same unit."),
             part("2. Marginal ANOVA F test", "Tests the overall group effect across 3+ groups."),
             part("3. Tukey-adjusted pairwise EMM comparisons", "Identifies which pairs of groups differ while respecting the unit-level random effect.")),
        "All three pieces share the same unit-level covariance structure so pairwise comparisons never treat sub-samples as independent.")
    },
    chisq = {
      is2 <- if (is_tbl && identical(tbl$type, "contingency")) tryCatch(all(dim(contingency_matrix(tbl)) == 2), error = function(e) TRUE) else TRUE
      if (!is2 || isFALSE(opts$include_ratios)) return(NULL)
      out("Why chi-square + odds ratio / relative risk / risk difference work together",
        list(part("1. Pearson chi-square test", "Tests the overall hypothesis that row and column proportions are independent."),
             part("2. OR, RR & risk difference (95% CIs)", "Quantifies both relative and absolute effect sizes in clinically interpretable units.")),
        "A p value alone cannot show whether an association is tiny or large; pairing both shows statistical evidence and practical magnitude.")
    },
    fisher = {
      is2 <- if (is_tbl && identical(tbl$type, "contingency")) tryCatch(all(dim(contingency_matrix(tbl)) == 2), error = function(e) TRUE) else TRUE
      if (!is2 || isFALSE(opts$include_ratios)) return(NULL)
      out("Why Fisher's exact test + odds ratio / relative risk / risk difference work together",
        list(part("1. Fisher's exact test", "Calculates an exact p value valid even with very small expected cell counts."),
             part("2. OR, RR & risk difference (95% CIs)", "Quantifies the direction and magnitude of association with 95% intervals.")),
        "Exact p values stay valid in small tables while OR/RR/RD translate the counts into clear effect sizes.")
    },
    mcnemar = out("Why McNemar mid-p + matched odds ratio & marginal CIs work together",
      list(part("1. McNemar mid-p test (+ exact & asymptotic p)", "Tests whether paired discordant counts (changed yes \u2192 no vs no \u2192 yes) are balanced."),
           part("2. Matched OR + paired difference CIs", "Estimates the ratio of discordant changes and the net shift in marginal percentages.")),
      "McNemar mid-p keeps Type I error controlled without over-conservatism, while the matched OR expresses the strength of the paired shift."),
    goodness_of_fit = {
      k_cat <- if (is_tbl && identical(tbl$type, "contingency")) tryCatch(ncol(contingency_matrix(tbl)), error = function(e) 3L) else 3L
      if (k_cat == 2L) out("Why exact binomial test + Wilson & Clopper-Pearson CIs work together",
        list(part("1. Exact binomial test", "Compares your observed proportion against the exact null proportion without normal approximations."),
             part("2. Wilson score & Clopper-Pearson 95% CIs", "Reports both the well-behaved Wilson interval and the exact conservative interval.")),
        "Exact p values remain valid at extreme proportions or small N, while Wilson intervals give accurate interval coverage.")
      else out("Why goodness-of-fit chi-square + cell residuals work together",
        list(part("1. Chi-square (or Monte Carlo) GOF test", "Tests globally whether observed category counts match expected proportions."),
             part("2. Standardised residuals + Wilson 95% CIs", "Highlights which individual categories deviate above or below expectation.")),
        "The omnibus \u03C7\u00B2 says distribution differs overall; cell residuals tell you which categories are responsible.")
    },
    cochran_armitage = out("Why Cochran-Armitage trend test + linearity check + Wilson CIs work together",
      list(part("1. Trend \u03C7\u00B2(1) / Z test", "Focuses all power on a monotonic increasing or decreasing trend across ordered groups."),
           part("2. Departure-from-linearity \u03C7\u00B2 check", "Checks whether non-linear jumps beyond a straight trend remain."),
           part("3. Per-group Wilson 95% CIs", "Shows the proportion precision at every ordered level.")),
      "Together they verify both whether a dose/stage gradient exists and whether a simple monotonic trend summarises the data well."),
    diag_2x2 = out("Why multiple 2\u00D72 diagnostic metrics are reported together",
      list(part("1. Sensitivity, specificity & likelihood ratios (Wilson/Simel CIs)", "Intrinsic accuracy measures that do not depend on sample disease prevalence."),
           part("2. PPV, NPV & prevalence + Youden's J", "Predictive probabilities conditioned on your observed sample prevalence."),
           part("3. Fisher's exact test & diagnostic odds ratio", "Tests whether classification performs significantly better than chance.")),
      "Diagnostic performance cannot be judged by accuracy % alone: sensitivity vs specificity and intrinsic vs prevalence-dependent metrics serve different clinical questions."),
    cohens_kappa = {
      k_cat <- if (is_tbl && identical(tbl$type, "contingency")) tryCatch(nrow(contingency_matrix(tbl)), error = function(e) 3L) else 3L
      pts <- list(
        part("1. Observed vs chance agreement (%)", "Shows raw agreement alongside what two raters would match purely by chance given their marginals."),
        part("2. Cohen's \u03BA + Fleiss-Cohen-Everitt CI & z test", "Quantifies chance-corrected agreement and its sampling uncertainty.")
      )
      if (k_cat >= 3L) pts[[3]] <- part("3. Unweighted, linear & quadratic schemes", "Shows sensitivity to near-misses when categories have a natural severity order.")
      out("Why observed agreement, chance-corrected \u03BA, and weighting schemes work together", pts,
          "Reporting raw % agreement without chance correction overstates rater reliability when one category dominates.")
    },
    km_logrank = {
      ng <- if (is_tbl && identical(tbl$type, "survival")) tryCatch(nlevels(survival_long(tbl)$group), error = function(e) 2L) else 2L
      if (ng < 2L) return(NULL)
      pts <- list(part("1. Kaplan-Meier survival curves", "Estimates survival probability over time while properly handling censored subjects."),
                  part("2. Log-rank (Mantel-Cox) test", "Tests overall curve separation across follow-up weighting every event time equally."))
      if (!isFALSE(opts$include_cox)) pts[[3]] <- part("3. Cox hazard ratio & Schoenfeld PH check", "Estimates relative event rate (HR with 95% CI) and verifies whether hazards stay proportional.")
      out(if (isFALSE(opts$include_cox)) "Why Kaplan-Meier + log-rank work together" else "Why Kaplan-Meier + log-rank + Cox HR + Schoenfeld check work together",
          pts, if (isFALSE(opts$include_cox)) "Kaplan-Meier draws the survival curves while log-rank tests whether they differ overall."
               else "KM draws curves but gives no p value; log-rank gives a p value but no effect size; Cox adds the HR and tests proportionality.")
    },
    km_gehan = {
      ng <- if (is_tbl && identical(tbl$type, "survival")) tryCatch(nlevels(survival_long(tbl)$group), error = function(e) 2L) else 2L
      if (ng < 2L) return(NULL)
      pts <- list(part("1. Kaplan-Meier survival curves", "Estimates survival over time with right censoring."),
                  part("2. Peto-Peto weighted log-rank test", "Upweights earlier time points when early separation is expected."))
      if (!isFALSE(opts$include_cox)) pts[[3]] <- part("3. Cox hazard ratio & Schoenfeld PH check", "Provides average HR with 95% CI and checks non-proportionality.")
      out(if (isFALSE(opts$include_cox)) "Why Kaplan-Meier + Peto-Peto weighted log-rank work together" else "Why Kaplan-Meier + Peto-Peto weighted log-rank + Cox HR work together",
          pts, if (isFALSE(opts$include_cox)) "Combines non-parametric survival curves with an early-difference weighted test."
               else "Combines survival estimation, pre-specified early-effect testing, and hazard-ratio reporting in one coherent summary.")
    },
    rmst = {
      ng <- if (is_tbl && identical(tbl$type, "survival")) tryCatch(nlevels(survival_long(tbl)$group), error = function(e) 2L) else 3L
      if (ng < 2L) return(NULL)
      pts <- list(part("1. Group RMST up to horizon \u03C4", "Integrates area under each Kaplan-Meier curve from 0 to \u03C4 in interpretable time units."))
      if (ng == 2L) {
        pts[[2]] <- part("2. RMST difference & ratio (95% CIs, z test)", "Compares average event-free survival time directly without assuming proportional hazards.")
      } else {
        pts[[2]] <- part("2. Global \u03C7\u00B2 test across groups", "Tests overall difference across all groups up to \u03C4.")
        pts[[3]] <- part("3. Holm-adjusted pairwise RMST differences", "Pinpoints which group pairs differ in event-free survival time.")
      }
      out("Why RMST group estimates and comparisons work together", pts,
          "When survival curves cross or hazards are non-proportional, a single hazard ratio misleads; RMST stays exact and clinically meaningful.")
    },
    roc = {
      pts <- list(part("1. ROC curve & AUC (DeLong 95% CI)", "Evaluates sensitivity vs 1 \u2212 specificity across every possible cut-off with an analytical CI."),
                  part("2. Mann-Whitney U test (AUC = 0.5)", "Provides the exact non-parametric test of whether discrimination exceeds chance."))
      if (!isFALSE(opts$include_cutoff)) pts[[3]] <- part("3. Youden's J optimal cut-off", "Identifies a threshold maximising sensitivity + specificity \u2212 1.")
      out(if (isFALSE(opts$include_cutoff)) "Why ROC curve, DeLong CI & Mann-Whitney test work together" else "Why ROC curve, DeLong CI, Mann-Whitney test, and Youden cut-off work together",
          pts, if (isFALSE(opts$include_cutoff)) "Evaluates overall threshold-free discrimination and tests whether AUC exceeds chance."
               else "Together they show overall threshold-free discrimination plus a concrete operating cut-off.")
    },
    roc_compare = out("Why paired DeLong test + individual AUCs & Youden cut-offs work together",
      list(part("1. Paired DeLong variance-covariance test", "Accounts for positive correlation when both biomarkers are measured on the same patients."),
           part("2. Individual DeLong CIs & Youden cut-offs", "Displays each biomarker's standalone AUC, CI, and optimal sensitivity/specificity side by side.")),
      "Testing two CIs for overlap ignores pairing and loses power; paired DeLong's test gives the valid p value and \u0394AUC CI."),
    boot_diff = out("Why BCa bootstrap CIs + permutation test work together",
      list(part("1. BCa bootstrap 95% confidence intervals", "Estimates uncertainty around the mean or median difference without normal-distribution assumptions."),
           part("2. Two-sided permutation test", "Shuffles labels to compute a non-parametric p value (Holm-adjusted for 3+ groups).")),
      "Bootstrap CIs focus on effect magnitude and precision, while permutation tests evaluate the exact sharp null hypothesis."),
    boot_cor = out("Why paired bootstrap CIs + permutation test work together",
      list(part("1. Paired BCa bootstrap CIs", "Resamples (X, Y) rows together to yield 95% CIs for correlation and regression slope."),
           part("2. Permutation p value", "Breaks the X-Y pairing to compute a distribution-free test of independence.")),
      "Gives reliable interval estimation and hypothesis testing even under skewness or non-normality."),
    dose_response = {
      multi_c <- if (is_tbl && identical(tbl$type, "xy")) !(isTRUE(tbl$replicates) || ncol(tbl$data) <= 2) else TRUE
      pts <- list(
        part("1. 4-parameter logistic nonlinear regression", "Fits bottom, top, Hill slope, and log10(EC50/IC50) for each curve."),
        part("2. Parameter CIs (EC50/IC50 & slope)", "Quantifies uncertainty on both the potency and steepness scales.")
      )
      if (multi_c) pts[[3]] <- part("3. Extra sum-of-squares F test", "Tests whether two or more series share a common logEC50 or differ significantly.")
      out("Why 4PL curve fitting and EC50 comparison work together", pts,
          if (multi_c) "Curve parameters describe potency individually while the F test formally compares potencies between conditions."
          else "Fits the biologically interpretable potency (EC50/IC50) together with its uncertainty.")
    },
    volcano = out("Why per-variable tests + log2 fold change + Benjamini-Hochberg FDR work together",
      list(part("1. Per-variable effect size (log2 FC) & test", "Measures both magnitude of change and variable-level evidence."),
           part("2. Benjamini-Hochberg FDR adjustment", "Controls the expected share of false discoveries when testing dozens or thousands of variables simultaneously.")),
      "Filtering on unadjusted p < 0.05 produces many false hits, while filtering on fold change alone misses precision."),
    cronbach_alpha = out("Why global alpha + Feldt CI + item diagnostics work together",
      list(part("1. Raw & standardised alpha with Feldt 95% CI", "Summarises overall internal consistency and sampling uncertainty."),
           part("2. Corrected item-total r & alpha-if-dropped", "Flags weak or negatively correlated (reverse-scored) items pulling consistency down.")),
      "A single alpha value hides problem items and artificially rises with scale length; item diagnostics expose how each question behaves."),
    multi_linreg = out("Why OLS estimates + overall F + regression diagnostics work together",
      list(part("1. Partial coefficients, 95% CIs & overall F", "Estimates each predictor's adjusted effect while testing overall model fit."),
           part("2. VIF, Cook's D, Shapiro-Wilk & heteroscedasticity checks", "Verifies that collinearity, outliers, skewed residuals, or non-constant spread do not distort p values.")),
      "OLS inference relies on residual and collinearity assumptions that cannot be checked from p values alone."),
    logistic = out(if (isFALSE(opts$include_roc)) "Why logistic ORs + profile-likelihood CIs + diagnostics work together"
                   else "Why logistic ORs + profile-likelihood CIs + diagnostics & AUC work together",
      list(part("1. Adjusted odds ratios + LR \u03C7\u00B2 + profile CIs", "Estimates predictor effects on a binary outcome with accurate small-sample likelihood CIs."),
           part(if (isFALSE(opts$include_roc)) "2. VIF, EPV & separation checks" else "2. VIF, EPV, separation checks & model AUC",
                if (isFALSE(opts$include_roc)) "Detects quasi-separation, overfitting, and collinearity before trusting p values."
                else "Detects quasi-separation, overfitting, collinearity, and summarises overall discrimination.")),
      "Wald intervals and standard p values fail quietly under sparse events or separation; combining diagnostics catches those failures immediately."),
    multi_cox = out("Why Cox hazard ratios + Schoenfeld PH test + VIF + C-index work together",
      list(part("1. Partial likelihood Cox model & LR test", "Estimates adjusted hazard ratios over follow-up time accounting for censoring."),
           part("2. Schoenfeld proportional-hazards check, VIF & concordance", "Verifies the proportional-hazards assumption predictor by predictor and reports discrimination (C-index).")),
      "Hazard ratios assume constant relative hazards over time; embedding PH testing catches time-varying effects alongside the estimates."),
    poisson_reg = out("Why Poisson IRRs + Cameron-Trivedi overdispersion check work together",
      list(part("1. Log-linear Poisson model (IRRs & LR test)", "Models non-negative count outcomes as multiplicative incidence rate ratios."),
           part("2. Cameron-Trivedi overdispersion test", "Checks whether count variance exceeds the mean; if so, standard Poisson SEs are falsely narrow.")),
      "Checking overdispersion alongside every Poisson model prevents reporting artificially small p values on overdispersed counts."),
    negbin_reg = out("Why negative-binomial IRRs + \u03B8 dispersion parameter work together",
      list(part("1. Negative-binomial GLM (\u03B8 dispersion + IRRs)", "Absorbs extra-Poisson count variance via \u03B8 so CIs and p values stay calibrated."),
           part("2. Pearson dispersion, VIF & likelihood-ratio diagnostics", "Verifies that overdispersion has been adequately accommodated without severe collinearity.")),
      "Pairs the extra variance parameter \u03B8 directly with adjusted rate ratios for reliable inference on clumped counts."),
    ordinal_reg = out("Why proportional-odds ORs + thresholds + parallel-slopes check work together",
      list(part("1. Cumulative ordinal logistic model (ORs + thresholds)", "Models ordered categories using their true ranking without assuming equal numerical spacing."),
           part("2. Empirical threshold-slope check + VIF", "Verifies whether odds ratios are roughly consistent across each cumulative cut-point.")),
      "Reports common proportional-odds effects while checking the core assumption that slopes do not flip across category boundaries.")
  )
}

# Optional follow-up / add-on modules offered per test so users can opt out of bundled extras
test_addons <- function(test, tbl = NULL) {
  if (is.null(test) || !test %in% names(TESTS)) return(list())
  is_tbl <- !is.null(tbl) && is.list(tbl) && !is.null(tbl$data)
  switch(test,
    anova = list(list(
      id = "posthoc", type = "radio", label = "Pairwise follow-up comparisons",
      choices = c("All pairs \u2014 Tukey HSD (default)" = "tukey",
                  "Each vs control \u2014 Dunnett" = "dunnett",
                  "None \u2014 omnibus ANOVA F test only" = "none"),
      default = "tukey",
      why = "Choose 'None' when you only need the global F test or when omnibus p > \u03B1.")),
    anova_dunnett = list(list(
      id = "posthoc", type = "radio", label = "Follow-up comparisons",
      choices = c("Each vs control \u2014 Dunnett (default)" = "dunnett",
                  "None \u2014 omnibus ANOVA F test only" = "none"),
      default = "dunnett",
      why = "Leave Dunnett on to compare every treatment against control, or pick 'None' for omnibus F only.")),
    welch_anova = list(list(
      id = "posthoc", type = "radio", label = "Pairwise follow-up comparisons",
      choices = c("All pairs \u2014 Games-Howell (default)" = "games_howell",
                  "None \u2014 omnibus Welch F test only" = "none"),
      default = "games_howell",
      why = "Games-Howell handles unequal variances; pick 'None' for global F test only.")),
    kruskal = list(list(
      id = "posthoc", type = "radio", label = "Pairwise follow-up comparisons",
      choices = c("All pairs \u2014 Dunn's test, Holm-adjusted (default)" = "dunn",
                  "None \u2014 omnibus Kruskal-Wallis H test only" = "none"),
      default = "dunn",
      why = "Dunn's test pinpoints which groups differ; pick 'None' for the global H test only.")),
    rm_anova = list(list(
      id = "posthoc", type = "radio", label = "Pairwise follow-up comparisons",
      choices = c("All pairs \u2014 Holm paired t tests (default)" = "holm",
                  "None \u2014 omnibus RM-ANOVA F test only" = "none"),
      default = "holm",
      why = "Holm paired t tests compare conditions within subjects; choose 'None' for global F only.")),
    friedman = list(list(
      id = "posthoc", type = "radio", label = "Pairwise follow-up comparisons",
      choices = c("All pairs \u2014 Holm Wilcoxon tests (default)" = "holm",
                  "None \u2014 omnibus Friedman test only" = "none"),
      default = "holm",
      why = "Choose 'None' for the global Friedman test only.")),
    twoway_anova = , twoway_log = , twoway_rm = list(list(
      id = "posthoc", type = "radio", label = "Simple-effects comparisons",
      choices = c("Simple effects within each level (default)" = "simple",
                  "None \u2014 main effects & interaction only" = "none"),
      default = "simple",
      why = "Turn off when you only want main-effect and interaction F tests (e.g. non-significant interaction).")),
    mixed_model = {
      k <- if (is_tbl && identical(tbl$type, "nested")) tryCatch(nlevels(nested_long(tbl)$group), error = function(e) 3L) else 3L
      if (k >= 3L) list(list(
        id = "posthoc", type = "radio", label = "Pairwise follow-up comparisons",
        choices = c("All pairs \u2014 Tukey EMMs (default)" = "tukey",
                    "None \u2014 global F test only" = "none"),
        default = "tukey",
        why = "Turn off if you only need the overall fixed-effect test.")) else list()
    },
    km_logrank = , km_gehan = {
      ng <- if (is_tbl && identical(tbl$type, "survival")) tryCatch(nlevels(survival_long(tbl)$group), error = function(e) 2L) else 2L
      if (ng >= 2L) list(list(
        id = "include_cox", type = "checkbox",
        label = "Also estimate Cox hazard ratio (+ proportional-hazards check)",
        default = TRUE,
        why = "Uncheck if you only want Kaplan-Meier curves and the log-rank p value.")) else list()
    },
    chisq = , fisher = {
      is2 <- if (!is_tbl) TRUE else if (identical(tbl$type, "contingency")) tryCatch(all(dim(contingency_matrix(tbl)) == 2), error = function(e) FALSE) else FALSE
      if (is2) list(list(
        id = "include_ratios", type = "checkbox",
        label = "Also compute odds ratio, relative risk & risk difference",
        default = TRUE,
        why = "Uncheck if you only want the global association test and Cram\u00E9r's V.")) else list()
    },
    roc = list(list(
      id = "include_cutoff", type = "checkbox",
      label = "Also find optimal cut-off (Youden's J) & cut-off table",
      default = TRUE,
      why = "Uncheck if you only need overall discrimination (ROC curve + DeLong AUC & CI).")),
    logistic = list(list(
      id = "include_roc", type = "checkbox",
      label = "Also compute model discrimination AUC (ROC)",
      default = TRUE,
      why = "Uncheck if you only need adjusted odds ratios and the likelihood-ratio test.")),
    list())
}

# Goals offered for each table type, in plain words.
GOALS <- list(
  column = c("Compare groups" = "compare",
             "Compare every treatment against one control (Dunnett)" = "compare_control",
             "Compare one group to a known/hypothetical value" = "one_sample",
             "Just describe my data (mean, SD, normality)" = "describe",
             "Estimate how big the difference is, with a bootstrap confidence interval (no normality assumption)" = "estimate",
             "Diagnostic accuracy: how well does a measurement separate positives from negatives? (ROC curve)" = "roc",
             "Do two measurement methods agree? (Bland-Altman)" = "agreement",
             "How consistent / repeatable are raters or repeated measurements? (ICC)" = "icc"),
  xy = c("Is there a relationship between X and Y? (correlation)" = "correlation",
         "Predict Y from X / fit a line (regression)" = "regression",
         "Fit a dose-response curve (EC50 / IC50)" = "dose_response"),
  grouped = c("Compare groups defined by two factors (two-way / mixed ANOVA)" = "twoway"),
  survival = c("Compare survival between groups (Kaplan-Meier)" = "km",
               "Compare restricted mean survival time (RMST \u2014 no proportional hazards assumed)" = "rmst",
               "How long were subjects or samples followed? (reverse Kaplan-Meier)" = "followup"),
  contingency = c("Is the outcome associated with the group?" = "association",
                  "Are paired before/after yes-no outcomes different? (McNemar)" = "paired_cat",
                  "Do observed counts match expected proportions? (goodness-of-fit / binomial)" = "goodness_of_fit",
                  "Is there a trend across ordered groups? (Cochran-Armitage)" = "trend",
                  "2\u00D72 diagnostic test accuracy (sensitivity, specificity, PPV, NPV, LR)" = "diagnostic_2x2",
                  "Do two raters agree on categories? (Cohen's kappa)" = "agreement_cat"),
  dataset = c("How do several predictors relate to the outcome? (regression)" = "regression_multi",
              "Compare two biomarkers' ROC curves on the same subjects (DeLong's test)" = "roc_compare"),
  nested = c("Compare groups (one value per experimental unit)" = "compare",
             "Just describe my data" = "describe"),
  multivariable = c("Find patterns / reduce many variables (PCA)" = "pca",
                    "Which variables differ between two groups? (volcano plot)" = "volcano",
                    "Internal consistency of a multi-item scale (Cronbach's alpha)" = "cronbach_alpha")
)

tests_for_type <- function(type) {
  if (type == "nested") {   # unit-level versions of the group comparisons, plus the mixed model
    ids <- c("describe", "welch_t", "student_t", "mann_whitney", "paired_t", "wilcoxon_paired",
             "anova", "anova_dunnett", "welch_anova", "kruskal", "rm_anova", "friedman", "mixed_model")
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
  result <- gsub("= <(?=[0-9.])", "< ", result, perl = TRUE)   # "p = <0.0001" -> "p < 0.0001"
  data.frame(check = check, result = result, status = status, detail = detail,
             stringsAsFactors = FALSE)
}

LARGE_N_CLT <- 50L   # per group: Central Limit Theorem makes mean-based tests robust unless skew is extreme

# Assumption checks for a column table. Returns list(normal, equal_var, checks df).
column_checks <- function(tbl) {
  long <- column_long(tbl)
  groups <- split(long$value, long$group)
  ns <- vapply(groups, length, integer(1))
  checks <- check_row("Sample size", paste(sprintf("%s: n=%d", names(ns), ns), collapse = ", "),
                      if (min(ns) >= 5) "ok" else "warn",
                      if (min(ns) >= 5) "Enough values to check assumptions."
                      else "Small groups: assumption checks have little power, so interpret them with caution.")

  clt_msg <- "Shapiro-Wilk p <= 0.05, but with n >= 50 per group and no extreme skew, mean-based tests remain reliable by the Central Limit Theorem (Lumley et al. 2002; Fagerland 2012). Choose a rank-based test if you want to compare ranks/distributions rather than means."

  if (isTRUE(tbl$paired) && length(groups) >= 2) {
    # normality of the differences / within-subject additive residuals (y_ij - y_i. - y_.j + y_..)
    wide <- do.call(cbind, groups)
    resid <- if (ncol(wide) == 2) wide[, 2] - wide[, 1]
             else as.vector(sweep(wide - rowMeans(wide), 2, colMeans(wide), "-") + mean(wide))
    p <- safe_shapiro(resid)
    sw_normal <- is.na(p) || p > 0.05
    skew_max <- if (length(resid) > 2 && stats::sd(resid) > 0) abs(moments_shape(resid)[["skew"]]) else 0
    clt_ok <- !sw_normal && min(ns) >= LARGE_N_CLT && skew_max <= 2
    normal <- sw_normal || clt_ok
    checks <- rbind(checks, check_row(
      if (ncol(wide) == 2) "Normality of the differences" else "Normality of residuals",
      if (is.na(p)) "could not test" else sprintf("Shapiro-Wilk p = %s", fmt_p(p)),
      if (is.na(p) || clt_ok) "warn" else if (sw_normal) "ok" else "bad",
      if (is.na(p)) "Too few pairs to test normality."
      else if (sw_normal) "Consistent with a normal distribution."
      else if (clt_ok) clt_msg
      else "Differences/residuals do not look normally distributed, so a nonparametric test is safer."))
    if (ncol(wide) >= 3) {
      d_rm <- data.frame(subject = factor(long$subject), group = long$group, value = long$value)
      at <- suppressWarnings(tryCatch(rstatix::anova_test(d_rm, dv = value, wid = subject, within = group), error = function(e) NULL))
      gge <- if (!is.null(at) && !is.null(at[["Sphericity Corrections"]])) at[["Sphericity Corrections"]]$GGe[1] else NA_real_
      checks <- rbind(checks, check_row(
        "Sphericity",
        if (is.finite(gge)) sprintf("Greenhouse-Geisser \u03b5 = %.2f (applied automatically)", gge)
        else "Greenhouse-Geisser correction applied automatically",
        if (is.na(gge) || gge >= 0.75) "ok" else "warn",
        "Greenhouse-Geisser degrees-of-freedom correction is applied unconditionally rather than relying on Mauchly's pre-test (Greenhouse & Geisser 1959; Keselman et al. 1980; Maxwell et al. 2018)."))
    }
    return(list(normal = normal, equal_var = TRUE, checks = checks, n = ns))
  }

  if (length(groups) >= 3) {
    resid <- stats::residuals(stats::aov(value ~ group, data = long))
    rp <- safe_shapiro(resid)
    sw_normal <- is.na(rp) || rp > 0.05
    # Pooled residuals from groups with different spreads form a mixture with heavy tails, so they
    # can fail Shapiro-Wilk although every group is normal. If the spreads differ and each group on
    # its own is consistent with normality (Holm-adjusted), the failure reflects unequal variances,
    # which Welch's ANOVA handles, not non-normality (a rank test would not fix it).
    hetero_only <- FALSE
    if (!sw_normal) {
      bf_p <- tryCatch(car::leveneTest(value ~ group, data = long, center = stats::median)[1, "Pr(>F)"], error = function(e) NA_real_)
      pg_p <- stats::p.adjust(vapply(groups, safe_shapiro, numeric(1)), "holm")
      hetero_only <- is.finite(bf_p) && bf_p <= 0.05 && all(is.na(pg_p) | pg_p > 0.05)
      if (hetero_only) sw_normal <- TRUE
    }
    skew_max <- if (length(resid) > 2 && stats::sd(resid) > 0) abs(moments_shape(resid)[["skew"]]) else 0
    clt_ok <- !sw_normal && min(ns) >= LARGE_N_CLT && skew_max <= 2
    normal <- sw_normal || clt_ok
    checks <- rbind(checks, check_row(
      "Normality of residuals",
      if (is.na(rp)) "could not test" else sprintf("Shapiro-Wilk p = %s (pooled across %d groups)%s", fmt_p(rp), length(groups), if (hetero_only) "; each group normal on its own" else ""),
      if (is.na(rp) || clt_ok || hetero_only) "warn" else if (sw_normal) "ok" else "bad",
      if (is.na(rp)) "Too few values to test normality."
      else if (hetero_only) "Pooled residuals fail only because the groups have different spreads; each group on its own is consistent with a normal distribution (Holm-adjusted Shapiro-Wilk), so Welch's ANOVA is appropriate."
      else if (sw_normal) "Pooled residuals are consistent with a normal distribution."
      else if (clt_ok) clt_msg
      else "Pooled residuals are not normally distributed, so a nonparametric (rank-based) test is safer."))
  } else {
    ps <- vapply(groups, safe_shapiro, numeric(1))
    sw_normal <- all(is.na(ps) | ps > 0.05)
    skew_max <- max(abs(vapply(groups, function(x) if (length(x) > 2) moments_shape(x)[["skew"]] else 0, 0)))
    clt_ok <- !sw_normal && min(ns) >= LARGE_N_CLT && skew_max <= 2
    normal <- sw_normal || clt_ok
    checks <- rbind(checks, check_row(
      "Normality (each group)",
      paste(sprintf("%s: %s", names(ps), ifelse(is.na(ps), "n/a", paste0("p=", fmt_p(ps)))), collapse = "; "),
      if (all(is.na(ps)) || clt_ok) "warn" else if (sw_normal) "ok" else "bad",
      if (all(is.na(ps))) "Too few values to test normality."
      else if (sw_normal) "No group departs significantly from a normal (bell-shaped) distribution."
      else if (clt_ok) clt_msg
      else sprintf("Not normally distributed: %s. A nonparametric (rank-based) test is safer.",
                   paste(names(ps)[!is.na(ps) & ps <= 0.05], collapse = ", "))))
  }

  equal_var <- TRUE
  if (length(groups) >= 2 && min(ns) >= 2) {
    lev <- tryCatch(car::leveneTest(value ~ group, data = long, center = stats::median),
                    error = function(e) NULL)
    if (!is.null(lev)) {
      p <- lev[["Pr(>F)"]][1]
      equal_var <- p > 0.05
      sds <- vapply(groups, stats::sd, numeric(1))
      ratio_txt <- if (min(sds) > 0) sprintf("; SD ratio = %.2f", max(sds) / min(sds)) else "; one group has SD = 0"
      checks <- rbind(checks, check_row(
        "Equal variances (Brown-Forsythe)",
        paste0("p = ", fmt_p(p), ratio_txt),
        if (equal_var) "ok" else "warn",
        if (equal_var) "Spread is similar across groups (Welch's test stays valid whether or not SDs match)."
        else "Groups have different spreads; Welch's test does not assume equal SDs."))
    }
  }
  list(normal = normal, equal_var = equal_var, checks = checks, n = ns)
}

# Main entry point -------------------------------------------------------------------

# @return list(test, reasons, checks, alternatives)
# Recommend a test. Every recommendation for data with a grouping or pairing structure starts
# with the independence check (what one value is), then the type-specific checks.
advise_impl <- function(tbl, goal) {
  if (tbl$type == "nested") return(advise_nested(tbl, goal))
  a <- advise_core(tbl, goal)
  if (tbl$type %in% INDEPENDENCE_TYPES) a$checks <- rbind(independence_check(tbl), a$checks)
  a
}

INDEPENDENCE_TYPES <- c("column", "grouped", "xy", "multivariable", "dataset")
INDEPENDENCE_LARGE_N <- 20L   # Plotwise convention: many values per group hint at sub-samples

# Traffic light: are the values independent experimental units? (Lazic et al. 2018)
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
                    boot_conditions(split(long$value, long$group), isTRUE(tbl$paired), if (chk$normal) "mean" else "median", include_indep = FALSE))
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
  if (tbl$type == "column" && goal == "agreement") {
    tb_p <- tbl; tb_p$paired <- TRUE
    long <- column_long(tb_p); g <- split(long$value, long$group)
    if (length(g) != 2) stop("Bland-Altman analysis compares exactly two columns (two methods measured on the same samples).", call. = FALSE)
    ba <- ba_compute(g[[1]], g[[2]])
    dp <- safe_shapiro(ba$d)
    d_norm <- is.na(dp) || dp > 0.05
    prop_ok <- is.na(ba$prop_p) || ba$prop_p > 0.05
    checks <- rbind(
      check_row("Number of pairs", sprintf("%d pairs", ba$n),
                if (ba$n >= 30) "ok" else if (ba$n >= 10) "warn" else "bad",
                if (ba$n >= 30) "Enough pairs for reasonably stable 95% limits of agreement (Bland & Altman 1986, 1999)."
                else "Fewer than 30 pairs gives wide confidence intervals around the 95% limits of agreement."),
      check_row("Normality of differences", if (is.na(dp)) "could not test" else sprintf("Shapiro-Wilk p = %s", fmt_p(dp)),
                if (is.na(dp) || !d_norm) "warn" else "ok",
                if (d_norm) "Differences are consistent with a normal distribution, supporting \u00B11.96 SD limits."
                else "Differences depart from normality or show outliers; inspect the Bland-Altman plot carefully."),
      check_row("Proportional bias", if (is.na(ba$prop_p)) "could not test" else sprintf("slope = %s, p = %s", fmt_num(ba$prop_slope), fmt_p(ba$prop_p)),
                if (prop_ok) "ok" else "warn",
                if (prop_ok) "Spread and bias look stable across the measurement range."
                else "Differences change systematically with magnitude (proportional bias); consider log-transforming both methods (Bland & Altman 1999)."))
    return(list(test = "bland_altman", checks = checks, alternatives = "icc",
                reasons = c(sprintf("Both methods ('%s' and '%s') are paired across %d samples.", names(g)[1], names(g)[2], ba$n),
                            "Bland-Altman quantifies systematic bias and the 95% limits of agreement in your measurement units (Bland & Altman 1986).",
                            "Correlation alone cannot detect systematic offset between methods.")))
  }
  if (tbl$type == "column" && goal == "icc") {
    tb_p <- tbl; tb_p$paired <- TRUE
    long <- column_long(tb_p); g <- split(long$value, long$group)
    if (length(g) < 2) stop("ICC needs at least 2 columns (raters or repeat measurements).", call. = FALSE)
    mat <- do.call(cbind, g)
    if (nrow(mat) < 3) stop("ICC needs at least 3 complete subjects/samples (rows).", call. = FALSE)
    checks <- rbind(
      check_row("Subjects \u00D7 raters", sprintf("%d subjects \u00D7 %d raters/measurements", nrow(mat), ncol(mat)),
                if (nrow(mat) >= 30) "ok" else "warn",
                if (nrow(mat) >= 30) "Good sample size for narrow ICC confidence intervals (Koo & Li 2016)."
                else "With fewer than 30 subjects, inspect the width of the 95% CI carefully when grading reliability (Koo & Li 2016)."),
      check_row("Default ICC formulation", "ICC(A,1): two-way random, absolute agreement, single measure", "ok",
                "Includes both systematic rater bias and random error; switch model or unit in Step 1 if measuring fixed raters or consistency only (Shrout & Fleiss 1979; McGraw & Wong 1996)."))
    return(list(test = "icc", checks = checks, alternatives = if (ncol(mat) == 2) "bland_altman" else character(),
                reasons = c(sprintf("%d subjects measured across %d raters or repeated conditions.", nrow(mat), ncol(mat)),
                            "Intraclass correlation evaluates reliability using variance decomposition and grades the 95% CI bounds (Koo & Li 2016).",
                            if (ncol(mat) == 2) "Use Bland-Altman as an alternative to see agreement limits in original units." else NULL)))
  }
  if (tbl$type == "column" && goal == "compare_control") {
    chk <- column_checks(tbl); k <- length(chk$n)
    if (k < 2) stop("Comparing treatments to a control needs at least two columns.", call. = FALSE)
    checks <- chk$checks
    if (k < 3) checks <- rbind(checks, check_row("Groups", "only 2 groups", "warn", "With only 2 groups, Dunnett's test reduces to a two-group comparison; Welch's t test is safer unless equal variances hold."))
    if (isTRUE(tbl$paired)) checks <- rbind(checks, check_row("Pairing", "table marked paired", "warn", "Standard Dunnett's test assumes independent groups; for repeated measures, consider repeated-measures ANOVA instead."))
    return(list(test = "anova_dunnett", checks = checks, alternatives = c("welch_anova", "anova", "kruskal"),
                reasons = c(sprintf("Comparing %d treatment groups against a single designated control.", k - 1L),
                            "One-way ANOVA + Dunnett's test focuses all multiple-comparison power on treatment-vs-control pairs (Dunnett 1955).",
                            if (!chk$normal) "Caution: residuals depart from normality; consider Kruskal-Wallis if outliers/skew are strong." else NULL,
                            if (!chk$equal_var) "Caution: group SDs differ; Dunnett assumes equal variance across groups (Games-Howell in Welch's ANOVA does not)." else NULL)))
  }
  if (tbl$type == "grouped") {
    l <- grouped_long(tbl)
    st <- grouped_rm_structure(l)
    if (st$kind != "independent") {
      chk <- twoway_rm_checks(tbl)
      nm <- twoway_names(l)
      return(list(test = "twoway_rm", checks = chk$checks, alternatives = character(),
                  reasons = c(sprintf("Repeated measurements identified via '%s' (%d subjects).", nm$subj, st$n_subjects),
                              if (st$kind == "within_both") sprintf("Both %s and %s vary within the same subjects.", nm$a, nm$b)
                              else sprintf("Mixed factorial design: %s is between subjects and %s is measured repeatedly within subjects.",
                                           nm[[tolower(st$between)]], nm[[tolower(st$within)]]),
                              if (st$complete) "All cells are complete: using two-way repeated-measures/mixed ANOVA with unconditional Greenhouse-Geisser correction."
                              else "Data have missing time points or extra replicate readings: using a REML linear mixed model with a random subject intercept (nlme) so no subject is discarded.",
                              "Adjusted simple-effects comparisons test conditions within each level.")))
    }
    chk <- twoway_checks(tbl)
    log_ok <- isTRUE(chk$log_helps)
    return(list(test = if (log_ok) "twoway_log" else "twoway_anova", checks = chk$checks,
                alternatives = if (log_ok) "twoway_anova" else "twoway_log",
                reasons = c("You have two factors (e.g. genotype and treatment). Two-way ANOVA tests each factor and whether they interact.",
                            "An interaction means the effect of one factor depends on the other (e.g. the drug works in wild-type but not knockout).",
                            if (log_ok) "Values are positive and log10 transformation improves residual normality or stabilises spread across cells (Bland & Altman 1996), so analysing log-transformed values is recommended."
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
    if (goal == "rmst") {
      l <- survival_long(tbl); max_by <- tapply(l$time, l$group, max); auto_tau <- min(max_by)
      checks <- rbind(chk$checks, check_row("RMST truncation horizon (\u03C4)", sprintf("default \u03C4 = %s (min max follow-up)", fmt_num(auto_tau)), "ok",
                                            "Integrating up to the shortest group maximum guarantees every group has observed risk set data across [0, \u03C4] (Royston & Parmar 2013; Uno et al. 2014)."))
      return(list(test = "rmst", checks = checks, alternatives = if (chk$groups >= 2) c("km_logrank", "km_gehan") else character(),
                  reasons = c("Restricted mean survival time (RMST) equals the average event-free survival time up to horizon \u03C4 (area under the Kaplan-Meier curve).",
                              "Unlike the hazard ratio and log-rank test, RMST stays valid and easy to interpret even when survival curves cross or hazards change over time (Uno et al. 2014).")))
    }
    if (chk$groups < 2)
      return(list(test = "km_logrank", checks = chk$checks, alternatives = character(),
                  reasons = c("You have one group: the Kaplan-Meier method estimates the survival curve and median survival.",
                              "Add a Group column to compare groups.")))
    return(list(test = "km_logrank", checks = chk$checks, alternatives = c("km_gehan", "rmst"),
                reasons = c(sprintf("You are comparing time-to-event between %d groups, with some subjects censored.", chk$groups),
                            "Kaplan-Meier curves correctly use the information from censored subjects.",
                            if (chk$ph_ok) "The hazards look proportional, so the log-rank test (the standard choice) is used, with a Cox hazard ratio."
                            else "Hazards may not be proportional (curves may separate early, show delayed separation, or cross). The standard log-rank test is still recommended by default rather than switching after checking the data; consider Peto-Peto weighted log-rank if early differences are expected, or Restricted Mean Survival Time (RMST; available in Step 1) when hazards are non-proportional (Royston & Parmar 2013; Uno et al. 2014).")))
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
                   if (chk$normal) "A one-sample t test is appropriate."
                   else c("The data don't look normally distributed, so the rank-based Wilcoxon test is used.",
                          "The Wilcoxon signed-rank test assumes values are roughly symmetric around the centre."))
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
        reasons <- c(reasons, "Data are suitable for comparing group means with a t test.",
                     "Welch's version is recommended: it stays accurate whether or not the two groups have the same SD (Delacre et al. 2017; Zimmerman 2004).")
      } else {
        t <- "mann_whitney"; alt <- c("welch_t", "boot_diff")
        reasons <- c(reasons, "At least one group is not normally distributed, so the Mann-Whitney test is safer.",
                     "Mann-Whitney compares ranks (whether values in one group tend to exceed the other); it tests medians only when both groups have a similar shape (Fay & Proschan 2010).")
      }
    } else if (k == 2 && paired) {
      if (chk$normal) { t <- "paired_t"; alt <- "wilcoxon_paired"
        reasons <- c(reasons, "The before/after differences are suitable for the paired t test.")
      } else { t <- "wilcoxon_paired"; alt <- "paired_t"
        reasons <- c(reasons, "The differences are not normally distributed, so the Wilcoxon matched-pairs test is safer.",
                     "The Wilcoxon signed-rank test assumes differences are roughly symmetric around the centre.")
      }
    } else if (!paired) {
      if (!chk$normal) { t <- "kruskal"; alt <- c("welch_anova", "anova")
        reasons <- c(reasons, "Pooled residuals do not look normally distributed, so the Kruskal-Wallis test (rank-based ANOVA) is safer.",
                     "Dunn's test then tells you which pairs of groups differ.")
      } else { t <- "welch_anova"; alt <- c("anova", "kruskal")
        reasons <- c(reasons,
                     if (!chk$equal_var) "Data are suitable for a mean comparison, and groups have different spreads, so Welch's ANOVA is recommended."
                     else "Welch's ANOVA is recommended by default for independent groups: it stays accurate whether or not groups have equal SDs, avoiding unreliable variance pre-tests (Delacre et al. 2019; Zimmerman 2004). Classical one-way ANOVA + Tukey is available as an alternative.",
                     "Games-Howell comparisons then tell you which pairs of groups differ.")
      }
    } else {
      if (chk$normal) { t <- "rm_anova"; alt <- "friedman"
        reasons <- c(reasons, "Within-subject residuals are suitable for repeated-measures ANOVA (with Greenhouse-Geisser sphericity correction applied automatically).")
      } else { t <- "friedman"; alt <- "rm_anova"
        reasons <- c(reasons, "Within-subject residuals are not normal, so the Friedman test (rank-based) is safer.")
      }
    }
    if (any(chk$n < 3)) reasons <- c(reasons, "Caution: some groups have fewer than 3 values. Results will be very uncertain.")
    return(list(test = t, reasons = reasons, checks = checks, alternatives = alt))
  }

  if (tbl$type == "xy") {
    l <- xy_long(tbl)
    if (goal == "dose_response") {
      pr <- dose_prep(tbl)
      nx <- length(unique(pr$data$lx))
      checks <- rbind(
        check_row("Number of doses", sprintf("%d different X values", nx), if (nx >= 6) "ok" else if (nx >= 4) "warn" else "bad",
                  if (nx >= 6) "Enough doses to define both plateaus and the slope (Sebaugh 2011 recommends covering both plateaus and the transition)."
                  else "Fitting 4 parameters needs several doses; aim for 6\u201312 spread across the whole response range."),
        check_row("X axis", if (pr$scale == "conc") "concentrations \u2192 log10" else "already log values", "ok",
                  if (pr$scale == "conc") "X spans a wide range, so it is treated as concentration and log-transformed (you can change this below)."
                  else "X looks like log values already (you can change this below)."),
        check_row("Replicates", if (isTRUE(tbl$replicates)) "Y columns = replicates" else "Y columns = separate curves", "ok",
                  if (isTRUE(tbl$replicates)) "All Y columns are fitted together as one curve."
                  else "Each Y column gets its own curve, and EC50s are compared. Tick 'Y columns are replicates' on the Data page if they are repeats."))
      return(list(test = "dose_response", checks = checks, alternatives = character(),
                  reasons = c("A sigmoidal (S-shaped) dose-response curve is fitted: bottom plateau, top plateau, Hill slope and EC50.",
                              "EC50 (or IC50 for inhibition) is the concentration giving a response halfway between bottom and top.",
                              "If your data are normalised to 0\u2013100%, consider fixing Bottom = 0 and Top = 100.")))
    }
    series_list <- Filter(function(d) nrow(d) >= 3, split(l, l$series))
    min_n <- if (length(series_list)) min(vapply(series_list, nrow, integer(1))) else nrow(l)
    n_txt <- if (length(series_list) > 1) paste(sprintf("%s: %d", names(series_list), vapply(series_list, nrow, integer(1))), collapse = "; ")
             else as.character(min_n)
    if (goal == "regression") {
      fits <- lapply(series_list, function(d) stats::lm(y ~ x, data = d))
      rp <- vapply(fits, function(f) safe_shapiro(stats::residuals(f)), numeric(1))
      ncvp <- vapply(fits, function(f) tryCatch(car::ncvTest(f)$p, error = function(e) NA_real_), numeric(1))
      res_sw_ok <- length(rp) == 0 || all(is.na(rp) | rp > 0.05)
      res_skew <- if (length(fits)) max(vapply(fits, function(f) { r <- stats::residuals(f); if (length(r) > 2 && stats::sd(r) > 0) abs(moments_shape(r)[["skew"]]) else 0 }, 0)) else 0
      res_clt <- !res_sw_ok && min_n >= LARGE_N_CLT && res_skew <= 2
      spread_ok <- length(ncvp) == 0 || all(is.na(ncvp) | ncvp > 0.05)
      checks <- rbind(
        check_row("Number of XY pairs", n_txt, if (min_n >= 8) "ok" else "warn",
                  if (min_n >= 8) "Reasonable number of points." else "Few points: slope and CI estimates will be imprecise."),
        check_row("Normality of residuals",
                  if (!length(rp) || all(is.na(rp))) "could not test" else paste(sprintf("%s: p=%s", names(rp), fmt_p(rp)), collapse = "; "),
                  if (!length(rp) || all(is.na(rp))) "warn" else if (res_sw_ok) "ok" else "warn",
                  if (res_sw_ok) "Residuals are consistent with a normal distribution (X itself does not need to be normal)."
                  else if (res_clt) "Residual Shapiro-Wilk p <= 0.05, but with n >= 50 and no extreme skew, regression estimates remain reliable (Lumley et al. 2002)."
                  else "Residuals depart from normality; inspect the Q-Q plot (X does not need to be normal, only the residuals)."),
        check_row("Constant spread",
                  if (!length(ncvp) || all(is.na(ncvp))) "could not test" else paste(sprintf("%s: score test p=%s", names(ncvp), fmt_p(ncvp)), collapse = "; "),
                  if (spread_ok) "ok" else "warn",
                  if (spread_ok) "Residual spread is similar across fitted values (Cook & Weisberg 1983)."
                  else "Residual spread changes across fitted values (heteroscedasticity); check the residual plot or consider transforming Y."))
      return(list(test = "linreg", checks = checks, alternatives = c("pearson", "spearman"),
                  reasons = c("You want to describe how Y changes as X changes and predict Y from X.",
                              "Linear regression fits the best straight line and gives the slope (change in Y per unit X) and R\u00b2.",
                              "Regression assumes a linear trend with roughly normal, constant-spread residuals (X itself does not need to be normal). Check the residual plot.")))
    }
    px <- vapply(series_list, function(d) safe_shapiro(d$x), numeric(1))
    py <- vapply(series_list, function(d) safe_shapiro(d$y), numeric(1))
    sw_normal <- all(is.na(px) | px > 0.05) && all(is.na(py) | py > 0.05)
    skew_max <- if (length(series_list)) max(vapply(series_list, function(d) max(abs(moments_shape(d$x)[["skew"]]), abs(moments_shape(d$y)[["skew"]])), 0)) else 0
    clt_ok <- !sw_normal && min_n >= LARGE_N_CLT && skew_max <= 2
    normal <- sw_normal || clt_ok
    tie_frac <- if (length(series_list)) {
      max(vapply(series_list, function(d) max(1 - length(unique(d$x)) / nrow(d), 1 - length(unique(d$y)) / nrow(d)), 0))
    } else 0
    pmin_or_na <- function(v) if (any(is.finite(v))) min(v, na.rm = TRUE) else NA_real_
    checks <- rbind(
      check_row("Number of XY pairs", n_txt, if (min_n >= 8) "ok" else "warn",
                if (min_n >= 8) "Reasonable number of points." else "Few points: estimates will be imprecise."),
      check_row("Distribution of X and Y",
                if (!length(px) || (all(is.na(px)) && all(is.na(py)))) "could not test" else sprintf("Shapiro-Wilk min p: X=%s, Y=%s", fmt_p(pmin_or_na(px)), fmt_p(pmin_or_na(py))),
                if (sw_normal) "ok" else "warn",
                if (sw_normal) "Both variables look roughly normal."
                else if (clt_ok) "Shapiro-Wilk p <= 0.05, but with n >= 50 and no extreme skew, Pearson correlation remains usable if the trend is straight and without outliers; use Spearman or Kendall if the relationship is curved or has outliers (Schober et al. 2018)."
                else "At least one variable is skewed or has outliers; a rank correlation (Spearman or Kendall) is safer unless X is a fixed design grid with a clear straight-line trend."),
      if (!normal && (min_n < 15 || tie_frac >= 0.20))
        check_row("Small sample / ties (Kendall's \u03C4_b)",
                  sprintf("min n = %d; max tie fraction = %.0f%%", min_n, 100 * tie_frac), "warn",
                  "With n < 15 or >= 20% tied values on non-normal data, Kendall's \u03C4_b handles ties cleanly and avoids overstating agreement (Kendall 1938; Schober et al. 2018).") else NULL)
    t <- if (normal) "pearson" else if (min_n < 15 || tie_frac >= 0.20) "kendall" else "spearman"
    return(list(test = t, checks = checks, alternatives = setdiff(c("pearson", "spearman", "kendall", "linreg", "boot_cor"), t),
                reasons = c("You want to know whether X and Y go up or down together.",
                            if (t == "pearson") "Pearson's r measures the strength of a straight-line (linear) relationship (Schober et al. 2018)."
                            else if (t == "kendall") "Kendall's \u03C4_b measures rank concordance (adjusted for ties) and is preferred over Spearman on small samples or heavily tied ranks (Kendall 1938)."
                            else "Spearman's rank correlation measures any steadily increasing or decreasing (monotonic) relationship and resists outliers and skew (Schober et al. 2018).")))
  }

  if (tbl$type == "contingency") {
    m <- contingency_matrix(tbl)
    if (nrow(m) == 1 || goal == "goodness_of_fit") {
      obs <- as.numeric(m[1, ]); k <- length(obs); N <- sum(obs)
      probs <- rep(1 / k, k); exp_g <- N * probs
      is_binom <- k == 2
      small_exp <- !is_binom && (min(exp_g) < 1 || mean(exp_g < 5) > 0.20)
      checks <- rbind(
        check_row("Independent counts", "assumed", "ok", "Each observation must contribute exactly one count to row 1."),
        check_row("Expected counts (equal baseline)",
                  if (N > 0) sprintf("smallest expected = %.1f (across %d categories)", min(exp_g), k) else "no counts",
                  if (is_binom || !small_exp) "ok" else "warn",
                  if (is_binom) "With 2 outcome categories, Plotwise runs an exact binomial test alongside Wilson and Clopper-Pearson 95% CIs (exact at any N)."
                  else if (!small_exp) "All expected counts meet Cochran's (1954) rule, so Pearson chi-square goodness-of-fit is valid."
                  else "Expected counts fall below Cochran's rule; Plotwise uses a deterministic Monte Carlo p value (B = 20,000)."))
      return(list(test = "goodness_of_fit", checks = checks, alternatives = character(),
                  reasons = c(sprintf("Comparing %d observed category counts in row 1 ('%s') against expected proportions.", k, rownames(m)[1]),
                              if (is_binom) "Using the exact binomial test with Wilson and Clopper-Pearson intervals (enter custom expected ratios in Step 1 if not 50:50)."
                              else "Using chi-square goodness-of-fit with standardised cell residuals (enter custom expected ratios in Step 1 if not uniform).")))
    }
    if (goal == "paired_cat") {
      if (!all(dim(m) == 2)) stop(sprintf("McNemar's test needs a 2\u00D72 table (before \u00D7 after, or method A \u00D7 method B); yours has %d rows and %d columns.", nrow(m), ncol(m)), call. = FALSE)
      nd <- m[1, 2] + m[2, 1]
      checks <- rbind(
        check_row("Paired 2\u00D72 layout", sprintf("N = %d pairs (%d discordant: %d + %d)", sum(m), nd, m[1, 2], m[2, 1]),
                  if (nd >= 10) "ok" else "warn",
                  if (nd >= 10) "Enough discordant pairs for good power." else "Few discordant pairs: McNemar's mid-p test remains well calibrated without the power loss of exact conditional testing (Fagerland et al. 2013)."))
      return(list(test = "mcnemar", checks = checks, alternatives = "cohens_kappa",
                  reasons = c("Cells represent paired binary classifications on the same subjects/samples (e.g. before vs after).",
                              "McNemar's mid-p test evaluates shift across the discordant cells with a matched odds ratio and paired difference CI (McNemar 1947; Fagerland et al. 2013).")))
    }
    if (goal == "trend") {
      if (ncol(m) != 2 || nrow(m) < 2)
        stop(sprintf("Cochran-Armitage trend test needs at least 2 ordered rows and exactly 2 outcome columns; yours is %d\u00D7%d.", nrow(m), ncol(m)), call. = FALSE)
      checks <- rbind(
        check_row("Independent ordered groups", sprintf("%d ordered rows \u00D7 2 outcomes (N = %d)", nrow(m), sum(m)),
                  if (sum(m) >= 30) "ok" else "warn",
                  "Assumes rows follow their meaningful scientific order (score = 1, 2, 3, ...). Reorder rows on the Data page if needed (Armitage 1955)."))
      return(list(test = "cochran_armitage", checks = checks, alternatives = c("chisq", "fisher"),
                  reasons = c(sprintf("Testing for a monotonic linear trend in '%s' proportion across %d ordered rows.", colnames(m)[1], nrow(m)),
                              "Cochran-Armitage has much higher power than unordered chi-square when rows have a natural order (dose, age band, disease stage).")))
    }
    if (goal == "diagnostic_2x2") {
      if (!all(dim(m) == 2)) stop(sprintf("2\u00D72 diagnostic accuracy needs a 2\u00D72 table (Test +/- rows \u00D7 Reference +/- columns); yours is %d\u00D7%d.", nrow(m), ncol(m)), call. = FALSE)
      n_pos <- m[1, 1] + m[2, 1]; n_neg <- m[1, 2] + m[2, 2]
      checks <- rbind(
        check_row("Reference sample sizes", sprintf("Condition+ = %d; Condition\u2212 = %d", n_pos, n_neg),
                  if (min(n_pos, n_neg) >= 20) "ok" else "warn",
                  if (min(n_pos, n_neg) >= 20) "Adequate totals for stable Wilson 95% CIs on sensitivity and specificity."
                  else "Small reference group totals widen confidence intervals on sensitivity or specificity (Altman 1991)."))
      return(list(test = "diag_2x2", checks = checks, alternatives = c("chisq", "fisher"),
                  reasons = c(sprintf("Row 1 ('%s') = test positive; column 1 ('%s') = reference condition positive.", rownames(m)[1], colnames(m)[1]),
                              "Reports sensitivity, specificity, PPV, NPV (with Wilson 95% CIs), likelihood ratios (Simel 95% CIs), Youden's J and Fisher's exact test.")))
    }
    if (goal == "agreement_cat") {
      if (nrow(m) != ncol(m)) stop(sprintf("Cohen's kappa needs a square table (same categories in rows and columns); yours has %d rows and %d columns.", nrow(m), ncol(m)), call. = FALSE)
      checks <- rbind(
        check_row("Square rater agreement matrix", sprintf("%d \u00D7 %d categories (N = %d items)", nrow(m), ncol(m), sum(m)),
                  if (sum(m) >= 30) "ok" else "warn",
                  if (sum(m) >= 30) "Enough double-scored items for a reasonably narrow Fleiss-Cohen-Everitt 95% CI."
                  else "Fewer than 30 items widens the confidence interval for Cohen's kappa (Fleiss et al. 1969)."))
      return(list(test = "cohens_kappa", checks = checks, alternatives = if (all(dim(m) == 2)) "mcnemar" else character(),
                  reasons = c(sprintf("Rows and columns classify the same %d items across %d categories.", sum(m), nrow(m)),
                              "Cohen's kappa quantifies agreement beyond chance alone; linear or quadratic weights can be chosen in Step 1 for ordered categories (Cohen 1960, 1968).")))
    }
    exp <- suppressWarnings(stats::chisq.test(m, correct = FALSE)$expected)
    small <- sum(exp < 5) / length(exp)
    is2x2 <- all(dim(m) == 2)
    chisq_ok <- if (is2x2) min(exp) >= 5 else (min(exp) >= 1 && small <= 0.20)
    checks <- rbind(
      check_row("Independent counts", "assumed", "ok",
                "Each count must represent one independent experimental unit (not multiple cells or wells from the same animal). Paired before/after categories on the same subjects require McNemar's test (choose the paired goal in Step 1)."),
      check_row("Expected counts", sprintf("smallest = %.1f; %.0f%% of cells < 5", min(exp), 100 * small),
                if (chisq_ok) "ok" else "warn",
                if (is2x2 && chisq_ok) "All expected counts are at least 5, so Pearson's chi-square test is accurate and avoids Fisher's conservatism (Lydersen et al. 2009; Campbell 2007)."
                else if (!is2x2 && chisq_ok) "All expected counts are >= 1 and at most 20% of cells are below 5, satisfying Cochran's (1954) rule for the chi-square test."
                else if (is2x2) "An expected count is below 5, so Fisher's exact test is safer for this 2\u00d72 table."
                else "Expected counts fall below Cochran's (1954) rule (smallest < 1 or > 20% of cells < 5), so Fisher's exact test is safer."))
    t <- if (chisq_ok) "chisq" else "fisher"
    reasons <- c(sprintf("Your table has %d rows \u00d7 %d columns of counts.", nrow(m), ncol(m)),
                 if (is2x2 && t == "chisq") "All expected counts are at least 5, so Pearson's chi-square test (without continuity correction) is recommended over Fisher's exact test, which is overly conservative when margins are not fixed (Lydersen et al. 2009; Campbell 2007)."
                 else if (t == "fisher") "Expected counts are too small for the chi-square approximation, so Fisher's exact test is recommended."
                 else "Expected counts satisfy Cochran's (1954) rule (smallest >= 1 and <= 20% of cells < 5), so the chi-square test is appropriate.",
                 if (is2x2) "The odds ratio, relative risk and risk difference (with 95% CIs) will also be reported." else NULL)
    return(list(test = t, reasons = reasons, checks = checks, alternatives = setdiff(c("chisq", "fisher"), t)))
  }

  if (tbl$type == "dataset") {
    if (goal == "roc_compare") {
      rc <- roc_compare_prep(tbl)
      nc <- table(rc$r1$response)
      checks <- rbind(
        check_row("Complete pairs", sprintf("%d complete observations (%d dropped)", rc$n_used, rc$n_dropped),
                  if (rc$n_dropped / (rc$n_used + rc$n_dropped) > 0.1) "warn" else "ok",
                  "Rows with missing outcome or either biomarker are dropped so both ROC curves share identical subjects."),
        check_row("Outcome classes", paste(sprintf("%s: n=%d", c("Controls", "Cases"), as.integer(nc)), collapse = ", "),
                  if (min(nc) >= 20) "ok" else "warn",
                  if (min(nc) >= 20) "Adequate class sizes for paired DeLong AUC comparison." else "Small outcome classes give wide AUC difference CIs."))
      return(list(test = "roc_compare", checks = checks, alternatives = character(),
                  reasons = c(sprintf("Comparing two continuous biomarkers (%s vs %s) on the same %d subjects for predicting '%s' = '%s'.",
                                      rc$vars[1], rc$vars[2], rc$n_used, rc$y, rc$event),
                              "Paired DeLong's test accounts for correlation between the two ROC curves measured on identical subjects (DeLong et al. 1988).")))
    }
    if (!is.null(tbl$roles$time) && nzchar(tbl$roles$time) && !is.null(tbl$roles$event) && nzchar(tbl$roles$event)) {
      cf <- tryCatch(cox_frame(tbl), error = function(e) NULL)
      k <- if (is.null(cf)) NA else ncol(stats::model.matrix(cf$formula, cf$data)) - 1
      per <- if (is.null(cf) || !is.finite(k) || k <= 0) NA else sum(cf$data[[cf$event]]) / k
      checks <- if (!is.null(cf)) rbind(
        check_row("Rows & events used", sprintf("%d events across %d complete rows (%d left out)", sum(cf$data[[cf$event]]), cf$n_used, cf$n_dropped),
                  if (cf$n_dropped / cf$n_total > 0.1) "warn" else "ok",
                  if (cf$n_dropped) "Rows with missing time, event or predictor values are dropped (Sterne et al. 2009)." else "No missing values in the columns used."),
        check_row("Events per parameter", if (is.na(per)) "n/a" else sprintf("%.1f", per),
                  if (is.na(per) || per >= REG_MIN_PER_PARAM) "ok" else if (per >= 5) "warn" else "bad",
                  if (is.na(per) || per >= REG_MIN_PER_PARAM) "Enough events relative to predictor coefficients (Concato et al. 1995; Vittinghoff & McCulloch 2007)."
                  else "Fewer than 10 events per parameter: consider fewer predictors."))
      return(list(test = "multi_cox", checks = checks, alternatives = character(),
                  reasons = c(sprintf("Time-to-event '%s' (status '%s') with %d predictor(s): %s.",
                                      tbl$roles$time, tbl$roles$event, length(tbl$roles$predictors), paste(tbl$roles$predictors, collapse = ", ")),
                              "Multivariable Cox regression estimates adjusted hazard ratios (95% CIs) and tests proportional hazards via Schoenfeld residuals.")))
    }
    if (is.null(tbl$roles$outcome) || !nzchar(tbl$roles$outcome)) stop("Choose an outcome (or time + event columns) for regression.", call. = FALSE)
    ty <- tbl$types[[tbl$roles$outcome]] %||% (if (is.numeric(tbl$data[[tbl$roles$outcome]])) "number" else "category")
    yv <- trimws(as.character(tbl$data[[tbl$roles$outcome]])); nlev <- length(unique(yv[!is.na(yv) & yv != ""]))
    if (ty == "ordinal" && nlev >= 3) {
      rf <- tryCatch(ordinal_frame(tbl), error = function(e) NULL)
      k <- if (is.null(rf)) NA else ncol(stats::model.matrix(rf$formula, rf$data)) - 1
      ev_min <- if (is.null(rf)) NA else rf$n_used - max(as.numeric(table(rf$data[[rf$y]])))
      per <- if (is.null(rf) || !is.finite(k) || k <= 0) NA else ev_min / k
      checks <- if (!is.null(rf)) rbind(
        check_row("Rows used", sprintf("%d of %d (complete cases)", rf$n_used, rf$n_total),
                  if (rf$n_dropped / rf$n_total > 0.1) "warn" else "ok",
                  if (rf$n_dropped) "Rows with missing outcome or predictors are left out (Sterne et al. 2009)." else "No missing values."),
        check_row("Effective events per parameter", if (is.na(per)) "n/a" else sprintf("%.1f", per),
                  if (is.na(per) || per >= REG_MIN_PER_PARAM) "ok" else if (per >= 5) "warn" else "bad",
                  "Ordered models depend on category counts outside the largest level (Harrell 2015)."))
      return(list(test = "ordinal_reg", checks = checks, alternatives = character(),
                  reasons = c(sprintf("The outcome '%s' has %d ordered categories (%s) with %d predictor(s).",
                                      tbl$roles$outcome, nlev, if (!is.null(rf)) paste(rf$order, collapse = " < ") else "", length(tbl$roles$predictors)),
                              "Ordinal logistic regression (proportional odds; McCullagh 1980) models true category ordering without assuming equal numeric spacing (Liddell & Kruschke 2018).")))
    }
    if (ty == "count") {
      rf <- tryCatch(regression_frame(tbl, "linear"), error = function(e) NULL)
      od <- NULL; t_cnt <- "poisson_reg"; k <- NA; per <- NA
      if (!is.null(rf)) {
        yv_num <- rf$data[[rf$y]]
        k <- ncol(stats::model.matrix(rf$formula, rf$data)) - 1
        per <- rf$n_used / max(1, k)
        if (all(yv_num >= 0 & yv_num == round(yv_num))) {
          fit_p <- tryCatch(stats::glm(rf$formula, data = rf$data, family = stats::poisson()), error = function(e) NULL)
          if (!is.null(fit_p)) {
            od <- poisson_overdisp_test(fit_p)
            if (isTRUE(od$overdispersed)) t_cnt <- "negbin_reg"
          }
        }
      }
      checks <- if (!is.null(rf)) rbind(
        check_row("Rows used", sprintf("%d of %d (complete cases)", rf$n_used, rf$n_total),
                  if (rf$n_dropped / rf$n_total > 0.1) "warn" else "ok",
                  if (rf$n_dropped) "Rows with missing values are left out (Sterne et al. 2009)." else "No missing values."),
        check_row("Observations per parameter", sprintf("%.1f", per),
                  if (per >= REG_MIN_PER_PARAM) "ok" else if (per >= 5) "warn" else "bad",
                  if (per >= REG_MIN_PER_PARAM) "Enough rows for the number of predictors." else "Few rows per coefficient: use fewer predictors or more data."),
        if (!is.null(od)) check_row("Overdispersion (Cameron-Trivedi)",
                                    sprintf("dispersion \u03C6 = %.2f, p = %s", od$phi, fmt_p(od$p)),
                                    if (od$overdispersed) "warn" else "ok",
                                    if (od$overdispersed) "Counts have extra variation beyond Poisson (variance > mean), so negative-binomial regression is recommended (Cameron & Trivedi 1990; Venables & Ripley 2002)."
                                    else "Count variance matches the Poisson mean-variance relationship."))
      return(list(test = t_cnt, checks = checks, alternatives = setdiff(c("poisson_reg", "negbin_reg"), t_cnt),
                  reasons = c(sprintf("The outcome '%s' is a whole-number count with %d predictor(s) (%s).",
                                      tbl$roles$outcome, length(tbl$roles$predictors), paste(tbl$roles$predictors, collapse = ", ")),
                              if (t_cnt == "negbin_reg") "Counts show extra-Poisson variation (overdispersion), so negative-binomial regression is recommended for calibrated incidence rate ratios and CIs."
                              else "Poisson regression estimates adjusted incidence rate ratios (IRRs) on non-negative counts.")))
    }
    logit <- ty == "binary" || (ty != "number" && ty != "count" && nlev == 2)
    t <- if (logit) "logistic" else "multi_linreg"
    rf <- tryCatch(regression_frame(tbl, if (logit) "logistic" else "linear"), error = function(e) NULL)
    k <- if (is.null(rf)) NA else ncol(stats::model.matrix(rf$formula, rf$data)) - 1
    per <- if (is.null(rf)) NA else if (logit) min(sum(rf$data[[rf$y]] == 1), sum(rf$data[[rf$y]] == 0)) / k else rf$n_used / k
    checks <- if (!is.null(rf)) rbind(
      check_row("Rows used", sprintf("%d of %d (complete cases)", rf$n_used, rf$n_total), if (rf$n_dropped / rf$n_total > 0.1) "warn" else "ok",
                if (rf$n_dropped) "Rows with a missing value in the outcome or a predictor are left out. Even > 10% missingness can bias results if data are not missing completely at random (Sterne et al. 2009)."
                else "No missing values in the columns used."),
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
  if (tbl$type == "multivariable" && goal == "cronbach_alpha") {
    s <- multivariable_split(tbl)
    X <- s$numeric
    keep <- vapply(X, function(v) stats::sd(v) > 0, logical(1))
    k_items <- sum(keep); n_resp <- nrow(X)
    if (k_items < 2) stop("Cronbach's alpha needs at least 2 scale items (numeric columns) with non-zero variation.", call. = FALSE)
    if (n_resp < 3) stop("Cronbach's alpha needs at least 3 complete rows.", call. = FALSE)
    checks <- rbind(
      check_row("Scale items & respondents", sprintf("%d varying items, %d complete rows", k_items, n_resp),
                if (n_resp >= 30) "ok" else "warn",
                if (n_resp >= 30) "Adequate sample size for Cronbach's alpha confidence interval precision (Bonett 2002)."
                else "Fewer than 30 respondents widens Feldt's exact confidence interval for Cronbach's alpha."),
      if (any(!keep)) check_row("Zero-variance columns", paste(colnames(X)[!keep], collapse = ", "), "warn",
                                "Constant columns are left out because they contribute no covariance.") else NULL)
    return(list(test = "cronbach_alpha", checks = checks, alternatives = "pca",
                reasons = c(sprintf("Evaluating internal consistency across %d numeric scale items (%d respondents).", k_items, n_resp),
                            "Reports raw & standardised Cronbach's alpha with Feldt's exact 95% CI plus per-item drop diagnostics (Cronbach 1951; Feldt 1965).")))
  }
  if (tbl$type == "multivariable" && goal == "volcano") {
    s <- multivariable_split(tbl)
    if (is.null(s$group)) stop("A volcano plot compares two groups: add a text column with the group of each sample (e.g. Control / Treated).")
    ng <- table(s$group); mat <- as.matrix(s$numeric); pos <- all(mat > 0)
    rng <- suppressWarnings(range(mat, na.rm = TRUE))
    looks_logged <- pos && is.finite(rng[1]) && is.finite(rng[2]) && rng[2] <= 30 && (rng[2] / rng[1]) < 10
    checks <- rbind(
      check_row("Groups", paste(sprintf("%s: n=%d", names(ng), ng), collapse = ", "),
                if (length(ng) == 2 && min(ng) >= 3) "ok" else if (length(ng) > 2) "warn" else "bad",
                if (length(ng) > 2) "More than two groups: choose the two to compare below (the first is the reference)."
                else if (min(ng) < 3) "Fewer than 3 samples in a group: per-variable tests are unreliable." else "Two groups to compare."),
      check_row("Multiple testing", sprintf("%d variables", ncol(s$numeric)), "ok",
                "Testing many variables produces false positives by chance; p values are adjusted (Benjamini-Hochberg false discovery rate)."),
      check_row("Scale",
                if (looks_logged) sprintf("all positive, narrow range (%.1f\u2013%.1f)", rng[1], rng[2])
                else if (pos) "all values positive" else "zero or negative values",
                if (looks_logged) "warn" else "ok",
                if (looks_logged) "Values are all positive in a narrow range. If they are already log2-transformed, choose 'No transform' below so Plotwise does not take log2 twice."
                else if (pos) "Fold changes are computed on log2 values (ratios), which suits concentrations, intensities and expression."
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
                else "Fewer than 5 rows per variable: loadings are less stable, though PCA remains useful for exploratory visualisation of high-dimensional data (Jolliffe & Cadima 2016)."),
      check_row("Scaling", "variables standardised", "ok",
                "Each variable is scaled to SD = 1 so variables measured in large units don't dominate."))
    return(list(test = "pca", checks = checks, alternatives = character(),
                reasons = c("PCA summarises many correlated variables into a few 'principal components'.",
                            "The scores plot shows whether samples (and groups) cluster; the loadings show which variables drive each component.")))
  }
  stop("Unknown table type")
}

# Nested (sub-sampled) data: advise on the unit means, and say so.
advise_nested <- function(tbl, goal) {
  design <- table_design(tbl)
  ct <- units_to_column(tbl)
  unit_row <- independence_check(tbl)
  if (goal == "describe") return(list(test = "describe", checks = unit_row, alternatives = character(),
    reasons = sprintf("Each group is summarised by the means of its %s.", plural_word(2, design$unit_name))))
  a <- suppressWarnings(advise_core(ct, "compare"))     # tiny groups make the variance check warn; the unit row covers that
  a$checks <- rbind(unit_row, a$checks)
  if (a$test == "boot_diff") a$test <- "welch_t"
  counts <- nested_counts(tbl)
  if (ct$structure == "partial" && min(counts$Units) >= NESTED_MIN_UNITS) {
    unit_test <- a$test
    a$test <- "mixed_model"
    a$alternatives <- unique(c(unit_test, setdiff(a$alternatives, c("boot_diff", "mixed_model"))))
    a$reasons <- c(sprintf("%d %s were not measured in every group and would be left out by a paired unit-mean test (%s).",
                           length(ct$dropped_units), plural_word(length(ct$dropped_units), design$unit_name), TESTS[[unit_test]]$label),
                   sprintf("A linear mixed model uses every %s with a random intercept per %s (nlme; Pinheiro & Bates 2000; Luke 2017) so no %s is dropped.",
                           design$sub_name, design$unit_name, design$unit_name),
                   a$reasons)
    return(a)
  }
  a$alternatives <- unique(c(setdiff(a$alternatives, "boot_diff"), "mixed_model"))
  a$reasons <- c(sprintf("Several %s were measured in each %s. They are not independent, so Plotwise first averages them: one value per %s (Lazic 2010; Murtaugh 2007).",
                         plural_word(2, design$sub_name), design$unit_name, design$unit_name),
                 if (ct$structure != "independent") sprintf("The same %s appear in more than one group, so the comparison is paired / repeated measures by %s.", plural_word(2, design$unit_name), design$unit_name),
                 a$reasons,
                 sprintf("Alternative: a linear mixed model uses every %s with a random intercept per %s; it gives similar answers and copes better with very unequal numbers of %s per %s.",
                         design$sub_name, design$unit_name, plural_word(2, design$sub_name), design$unit_name))
  a
}
