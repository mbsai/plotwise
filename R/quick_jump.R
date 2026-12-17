# Direct quick-jump catalogue and test-specific starter templates -----------------------
# Shiny-free helpers letting users jump straight to any statistical test or module
# without translating their question into a data-table abstraction first.

QUICK_JUMP_GROUPS <- list(
  "Compare groups (continuous)" = c(
    "welch_t", "student_t", "mann_whitney", "paired_t", "wilcoxon_paired",
    "one_sample_t", "one_sample_wilcox",
    "anova", "anova_dunnett", "welch_anova", "kruskal", "rm_anova", "friedman",
    "twoway_anova", "twoway_log", "twoway_rm", "mixed_model", "boot_diff", "describe"
  ),
  "Agreement, reliability & diagnostics" = c(
    "bland_altman", "icc", "cohens_kappa", "cronbach_alpha", "roc", "roc_compare", "diag_2x2"
  ),
  "Correlation, regression & curves" = c(
    "pearson", "spearman", "kendall", "linreg", "boot_cor", "dose_response",
    "multi_linreg", "logistic", "ordinal_reg", "poisson_reg", "negbin_reg", "multi_cox"
  ),
  "Counts & categories" = c(
    "chisq", "fisher", "mcnemar", "goodness_of_fit", "cochran_armitage"
  ),
  "Survival (time to event)" = c(
    "km_logrank", "km_gehan", "rmst", "reverse_km"
  ),
  "High-dimensional / omics" = c(
    "pca", "volcano"
  ),
  "Specialised tools & planning" = c(
    "mod:power", "mod:qpcr", "mod:batch", "mod:psm", "mod:biochem", "mod:animal", "mod:drosophila", "mod:advanced"
  )
)

QUICK_JUMP_MODULES <- c(
  "mod:power"      = "Sample size & power: guided planner (biological vs technical replicates, justification) and calculator",
  "mod:qpcr"       = "qPCR gene expression (MIQE 2.0)",
  "mod:batch"      = "Batch correction (ComBat / linear model / bridging)",
  "mod:psm"        = "Propensity score matching (in Advanced analyses)",
  "mod:biochem"    = "Enzyme kinetics & protein assays",
  "mod:animal"     = "Model organisms: mouse, zebrafish & Drosophila (body weight, tumour growth, GTT/ITT, rotarod, water maze, EPM, LC50, larval locomotion, fly assays, ARRIVE)",
  "mod:drosophila" = "Drosophila assays (in Model organisms)",
  "mod:advanced"   = "Advanced analyses (prediction models, time-dependent Cox, competing risks, GEE, imputation, PLS-DA, meta-analysis...)"
)

# All direct-jump test IDs (excludes mod:* module shortcuts)
quick_jump_catalog <- function() {
  ids <- unlist(QUICK_JUMP_GROUPS, use.names = FALSE)
  ids[!startsWith(ids, "mod:")]
}

# Grouped named vector choices ready for Shiny selectizeInput
quick_jump_choices <- function() {
  lapply(QUICK_JUMP_GROUPS, function(ids) {
    labs <- vapply(ids, function(id) {
      if (startsWith(id, "mod:")) unname(QUICK_JUMP_MODULES[[id]])
      else TESTS[[id]]$label %||% id
    }, character(1))
    stats::setNames(ids, labs)
  })
}

# Best initial graph type for a given test ID
default_graph_for_test <- function(test) {
  if (is.null(test) || !test %in% names(TESTS)) return("dot")
  switch(test,
    paired_t = , wilcoxon_paired = "before_after",
    bland_altman = "bland_altman",
    roc = "roc",
    boot_diff = "estimation",
    boot_cor = "boot_dist",
    dose_response = "dose_curve",
    pearson = , spearman = , kendall = , linreg = "scatter",
    twoway_anova = , twoway_log = "grouped_dot",
    twoway_rm = "rm_spaghetti",
    mixed_model = "superplot",
    km_logrank = , km_gehan = "km",
    reverse_km = "reverse_km",
    rmst = "rmst",
    cochran_armitage = "prop_ci",
    chisq = , fisher = , mcnemar = , goodness_of_fit = , diag_2x2 = , cohens_kappa = "grouped_bar",
    pca = "pca_scores",
    volcano = "volcano",
    cronbach_alpha = "corr_heatmap",
    roc_compare = "roc_compare",
    multi_linreg = , logistic = , multi_cox = , poisson_reg = , negbin_reg = , ordinal_reg = "forest",
    "dot")
}

# Best example ID from EXAMPLES for demonstrating a specific test
quick_jump_example <- function(test) {
  switch(test,
    welch_t = , student_t = , mann_whitney = , roc = "pima",
    paired_t = , wilcoxon_paired = , bland_altman = , icc = "sleep",
    rm_anova = , friedman = "chick_growth",
    anova = , anova_dunnett = , welch_anova = , kruskal = ,
    boot_diff = , describe = , one_sample_t = , one_sample_wilcox = "plantgrowth",
    pearson = , spearman = , kendall = , linreg = , boot_cor = "trees",
    dose_response = "puromycin",
    twoway_anova = , twoway_log = "toothgrowth",
    twoway_rm = "chick_mixed",
    mixed_model = "oxide",
    chisq = , fisher = , mcnemar = , goodness_of_fit = , diag_2x2 = , cohens_kappa = "birthwt",
    cochran_armitage = "esoph_trend",
    km_logrank = , km_gehan = , reverse_km = "lung",
    rmst = "aml",
    pca = , cronbach_alpha = "iris",
    volcano = "metabolites",
    multi_linreg = , logistic = , roc_compare = "birthwt_reg",
    multi_cox = "lung_cox",
    poisson_reg = , negbin_reg = "quine_count",
    ordinal_reg = "housing_ord",
    "plantgrowth")
}

# Pre-labelled starter table tailored to a specific test
template_for_test <- function(test) {
  n10 <- rep(NA_real_, 10)
  n12 <- rep(NA_real_, 12)
  switch(test,
    one_sample_t = , one_sample_wilcox =
      list(type = "column", paired = FALSE, data = data.frame(Sample = n10, check.names = FALSE)),
    welch_t = , student_t = , mann_whitney = , boot_diff =
      list(type = "column", paired = FALSE, data = data.frame(Control = n10, Treated = n10, check.names = FALSE)),
    paired_t = , wilcoxon_paired =
      list(type = "column", paired = TRUE, data = data.frame(Before = n10, After = n10, check.names = FALSE)),
    bland_altman =
      list(type = "column", paired = TRUE, data = data.frame(`Method A` = n10, `Method B` = n10, check.names = FALSE)),
    roc =
      list(type = "column", paired = FALSE, data = data.frame(`Control (negative)` = n10, `Case (positive)` = n10, check.names = FALSE)),
    anova_dunnett =
      list(type = "column", paired = FALSE, data = data.frame(Control = n10, `Dose 1` = n10, `Dose 2` = n10, check.names = FALSE)),
    rm_anova = , friedman =
      list(type = "column", paired = TRUE, data = data.frame(Baseline = n10, `Time 2` = n10, `Time 3` = n10, check.names = FALSE)),
    icc =
      list(type = "column", paired = TRUE, data = data.frame(`Rater 1` = n10, `Rater 2` = n10, `Rater 3` = n10, check.names = FALSE)),
    anova = , welch_anova = , kruskal = , describe =
      list(type = "column", paired = FALSE, data = data.frame(Control = n10, `Group 2` = n10, `Group 3` = n10, check.names = FALSE)),
    dose_response =
      list(type = "xy", paired = FALSE, replicates = TRUE,
           data = data.frame(Concentration = n10, `Rep 1` = n10, `Rep 2` = n10, `Rep 3` = n10, check.names = FALSE)),
    pearson = , spearman = , kendall = , linreg = , boot_cor =
      list(type = "xy", paired = FALSE, data = data.frame(X = n10, Y = n10, check.names = FALSE)),
    twoway_rm =
      list(type = "grouped", paired = FALSE,
           data = data.frame(Group = rep("", 12), Time = rep("", 12), Value = n12, Subject = rep("", 12), check.names = FALSE)),
    twoway_anova = , twoway_log =
      list(type = "grouped", paired = FALSE,
           data = data.frame(`Factor 1` = rep("", 12), `Factor 2` = rep("", 12), Value = n12, check.names = FALSE)),
    mixed_model =
      list(type = "nested", paired = FALSE,
           design = list(value = "subsample", unit_name = "unit", sub_name = "measurement", declared = TRUE),
           data = data.frame(Group = rep("", 12), Unit = rep("", 12), Value = n12, check.names = FALSE)),
    mcnemar =
      list(type = "contingency", paired = FALSE,
           data = stats::setNames(data.frame(c("Before +", "Before \u2212"), c(NA_real_, NA_real_), c(NA_real_, NA_real_), check.names = FALSE),
                                  c("Group", "After +", "After \u2212"))),
    diag_2x2 =
      list(type = "contingency", paired = FALSE,
           data = data.frame(Result = c("Test positive", "Test negative"),
                             `Condition positive` = c(NA_real_, NA_real_), `Condition negative` = c(NA_real_, NA_real_), check.names = FALSE)),
    cohens_kappa =
      list(type = "contingency", paired = FALSE,
           data = data.frame(`Rater 1` = c("Low", "Moderate", "High"),
                             Low = rep(NA_real_, 3), Moderate = rep(NA_real_, 3), High = rep(NA_real_, 3), check.names = FALSE)),
    cochran_armitage =
      list(type = "contingency", paired = FALSE,
           data = data.frame(Group = c("Low", "Medium", "High"),
                             Event = rep(NA_real_, 3), `No event` = rep(NA_real_, 3), check.names = FALSE)),
    goodness_of_fit =
      list(type = "contingency", paired = FALSE,
           data = data.frame(Group = "Observed", `Category A` = NA_real_, `Category B` = NA_real_, `Category C` = NA_real_, check.names = FALSE)),
    chisq = , fisher =
      list(type = "contingency", paired = FALSE,
           data = data.frame(Group = c("Control", "Treated"), Event = c(NA_real_, NA_real_), `No event` = c(NA_real_, NA_real_), check.names = FALSE)),
    km_logrank = , km_gehan = , rmst = , reverse_km =
      list(type = "survival", paired = FALSE, data = data.frame(Time = n12, Event = n12, Group = rep("", 12), check.names = FALSE)),
    volcano =
      list(type = "multivariable", paired = FALSE,
           data = data.frame(Group = rep("", 10), `Feature 1` = n10, `Feature 2` = n10, `Feature 3` = n10, `Feature 4` = n10, check.names = FALSE)),
    cronbach_alpha =
      list(type = "multivariable", paired = FALSE,
           data = data.frame(`Item 1` = n10, `Item 2` = n10, `Item 3` = n10, `Item 4` = n10, check.names = FALSE)),
    pca =
      list(type = "multivariable", paired = FALSE,
           data = data.frame(Group = rep("", 10), `Var 1` = n10, `Var 2` = n10, `Var 3` = n10, `Var 4` = n10, check.names = FALSE)),
    multi_cox =
      list(type = "dataset", paired = FALSE,
           data = data.frame(Time = n12, Event = n12, `Predictor 1` = n12, `Predictor 2` = rep("", 12), check.names = FALSE),
           roles = list(outcome = NULL, time = "Time", event = "Event", predictors = c("Predictor 1", "Predictor 2")),
           types = list(Time = "number", Event = "binary", `Predictor 1` = "number", `Predictor 2` = "category")),
    roc_compare =
      list(type = "dataset", paired = FALSE,
           data = data.frame(Outcome = rep("", 12), `Marker 1` = n12, `Marker 2` = n12, check.names = FALSE),
           roles = list(outcome = "Outcome", predictors = c("Marker 1", "Marker 2")),
           types = list(Outcome = "binary", `Marker 1` = "number", `Marker 2` = "number")),
    logistic =
      list(type = "dataset", paired = FALSE,
           data = data.frame(Outcome = rep("", 12), `Predictor 1` = n12, `Predictor 2` = rep("", 12), check.names = FALSE),
           roles = list(outcome = "Outcome", predictors = c("Predictor 1", "Predictor 2")),
           types = list(Outcome = "binary", `Predictor 1` = "number", `Predictor 2` = "category")),
    ordinal_reg =
      list(type = "dataset", paired = FALSE,
           data = data.frame(Rating = rep("", 12), `Predictor 1` = n12, `Predictor 2` = rep("", 12), check.names = FALSE),
           roles = list(outcome = "Rating", predictors = c("Predictor 1", "Predictor 2")),
           types = list(Rating = "ordinal", `Predictor 1` = "number", `Predictor 2` = "category")),
    poisson_reg = , negbin_reg =
      list(type = "dataset", paired = FALSE,
           data = data.frame(Count = n12, `Predictor 1` = n12, `Predictor 2` = rep("", 12), check.names = FALSE),
           roles = list(outcome = "Count", predictors = c("Predictor 1", "Predictor 2")),
           types = list(Count = "count", `Predictor 1` = "number", `Predictor 2` = "category")),
    multi_linreg =
      list(type = "dataset", paired = FALSE,
           data = data.frame(Outcome = n12, `Predictor 1` = n12, `Predictor 2` = rep("", 12), check.names = FALSE),
           roles = list(outcome = "Outcome", predictors = c("Predictor 1", "Predictor 2")),
           types = list(Outcome = "number", `Predictor 1` = "number", `Predictor 2` = "category")),
    empty_table(TESTS[[test]]$family %||% "column"))
}

# Plain-language data entry hint shown after a direct jump
quick_jump_hint <- function(test) {
  if (is.null(test) || !test %in% names(TESTS)) return("Enter or paste your data, then open Analyze.")
  switch(test,
    bland_altman = "Paste Method A in column 1 and Method B in column 2 (one paired subject/sample per row).",
    paired_t = , wilcoxon_paired = "Paste Before and After values on the same row for each paired subject.",
    rm_anova = , friedman = , icc = "Paste one subject/sample per row across repeated columns or raters.",
    roc = "Put negatives/controls in column 1 and positives/cases in column 2, then go to Analyze.",
    anova_dunnett = "Put your Control reference group in column 1 and each treatment dose in the remaining columns.",
    one_sample_t = , one_sample_wilcox = "Paste your measurements in column 1 and set the reference value in Analyze.",
    dose_response = "Put concentrations in column 1 and replicate responses side by side, or import your curve table.",
    twoway_rm = "Enter Factor 1, Factor 2, Value, and a 4th Subject/ID column repeating across time or conditions.",
    mixed_model = "Enter Group, Unit ID (animal, patient, lot) and Value for each sub-sample reading.",
    mcnemar = "Enter paired counts (e.g. Before + / After +) in the 2\u00D72 table.",
    diag_2x2 = "Rows = test positive / negative; columns = condition positive / negative.",
    cohens_kappa = "Enter agreement counts in the square rater matrix (rows = Rater 1, columns = Rater 2).",
    cochran_armitage = "Rows should follow the natural ordered levels (e.g. Low \u2192 Medium \u2192 High).",
    goodness_of_fit = "Enter observed category counts in row 1; set expected ratios on the Analyze page.",
    km_logrank = , km_gehan = , rmst = , reverse_km = "Enter Time, Event (1 = happened, 0 = censored) and optional Group.",
    volcano = "Each row is a sample with a Group label and feature measurements (or use 'Flip rows \u2194 columns').",
    cronbach_alpha = "Put each questionnaire item in its own numeric column (one row per respondent).",
    multi_cox = "Enter survival Time, Event (1/0) and baseline predictors (or import via Data assistant).",
    roc_compare = "Enter the binary Outcome column and two numeric biomarker columns on the same subjects.",
    sprintf("Ready for %s. Paste or type your data, or import CSV/Excel, then click 'Next: analyze'.", TESTS[[test]]$label))
}

# Start-page visual test gallery (49 tests as crisp icons + short descriptions) ---------

TEST_SHORT_DESC <- c(
  welch_t           = "2 independent groups (unequal variances)",
  student_t         = "2 independent groups (equal variances)",
  mann_whitney      = "2 independent groups (ranks / skewed)",
  paired_t          = "Same subjects measured twice",
  wilcoxon_paired   = "Paired differences (non-parametric)",
  one_sample_t      = "1 group vs reference target value",
  one_sample_wilcox = "1 group median vs target value",
  anova             = "3+ independent groups + Tukey pairs",
  anova_dunnett     = "3+ treatments vs one control group",
  welch_anova       = "3+ groups + Games-Howell (unequal SD)",
  kruskal           = "3+ groups by ranks + Dunn post-hoc",
  rm_anova          = "3+ repeated times on same subjects",
  friedman          = "3+ repeated measures (non-parametric)",
  twoway_anova      = "Two factors + interaction + Sidak",
  twoway_log        = "Two-way ANOVA on log10 fold scale",
  twoway_rm         = "Two factors with repeated subjects",
  mixed_model       = "Nested units & sub-samples (REML)",
  boot_diff         = "Bootstrap CI for group differences",
  describe          = "Means, SDs, medians, IQRs & checks",
  bland_altman      = "Method bias & 95% limits of agreement",
  icc               = "Intraclass correlation repeatability",
  cohens_kappa      = "Rater agreement beyond chance (kappa)",
  cronbach_alpha    = "Scale / questionnaire internal reliability",
  roc               = "Single marker AUC & Youden cut-off",
  roc_compare       = "Paired DeLong comparison of 2 AUCs",
  diag_2x2          = "Sensitivity, specificity, PPV, NPV & LRs",
  pearson           = "Linear correlation coefficient (r)",
  spearman          = "Monotonic rank correlation (rho)",
  kendall           = "Concordance rank correlation (tau-b)",
  linreg            = "Simple linear regression slope & R\u00B2",
  boot_cor          = "Bootstrap CI for correlation & slope",
  dose_response     = "4-parameter logistic curve & EC50/IC50",
  multi_linreg      = "Continuous outcome, multiple predictors",
  logistic          = "Binary outcome (adjusted odds ratios)",
  ordinal_reg       = "Ordered categories (proportional odds)",
  poisson_reg       = "Count outcome (incidence rate ratios)",
  negbin_reg        = "Overdispersed counts (NB rate ratios)",
  multi_cox         = "Survival outcome (Cox hazard ratios)",
  chisq             = "Counts across categories (Pearson \u03C7\u00B2)",
  fisher            = "Exact test for small count tables",
  mcnemar           = "Paired 2x2 categorical change",
  goodness_of_fit   = "Observed vs expected category counts",
  cochran_armitage  = "Ordered trend across proportions",
  km_logrank        = "Survival curves & log-rank test",
  km_gehan          = "Early-weighted Peto-Peto survival test",
  rmst              = "Restricted mean survival time up to tau",
  reverse_km        = "Median follow-up time (reverse KM)",
  pca               = "Principal components & sample clustering",
  volcano           = "Many features between 2 groups + FDR"
)

# Crisp 48x30 inline SVG icon tailored to each of the 49 statistical tests
test_svg_icon <- function(id) {
  axes <- '<line x1="5" y1="3" x2="5" y2="25" stroke="#64748B" stroke-width="1.2"/><line x1="5" y1="25" x2="43" y2="25" stroke="#64748B" stroke-width="1.2"/>'
  body <- switch(id,
    welch_t = , student_t =
      '<circle cx="15" cy="18" r="1.4" fill="#2457C5"/><circle cx="17" cy="15" r="1.4" fill="#2457C5"/><line x1="12" y1="16.5" x2="20" y2="16.5" stroke="#0F172A" stroke-width="1.4"/><line x1="16" y1="13" x2="16" y2="20" stroke="#0F172A" stroke-width="1.1"/><circle cx="32" cy="9" r="1.4" fill="#D55E00"/><circle cx="34" cy="12" r="1.4" fill="#D55E00"/><line x1="29" y1="10.5" x2="37" y2="10.5" stroke="#0F172A" stroke-width="1.4"/><line x1="33" y1="7" x2="33" y2="14" stroke="#0F172A" stroke-width="1.1"/>',
    mann_whitney =
      '<rect x="11" y="13" width="9" height="7" fill="#2457C5" fill-opacity="0.28" stroke="#2457C5" stroke-width="1.1"/><line x1="11" y1="16.5" x2="20" y2="16.5" stroke="#0F172A" stroke-width="1.4"/><rect x="28" y="7" width="9" height="8" fill="#D55E00" fill-opacity="0.28" stroke="#D55E00" stroke-width="1.1"/><line x1="28" y1="11" x2="37" y2="11" stroke="#0F172A" stroke-width="1.4"/>',
    paired_t = , wilcoxon_paired =
      '<line x1="15" y1="19" x2="33" y2="11" stroke="#94A3B8" stroke-width="1.1"/><line x1="15" y1="14" x2="33" y2="7" stroke="#94A3B8" stroke-width="1.1"/><circle cx="15" cy="19" r="1.7" fill="#2457C5"/><circle cx="15" cy="14" r="1.7" fill="#2457C5"/><circle cx="33" cy="11" r="1.7" fill="#D55E00"/><circle cx="33" cy="7" r="1.7" fill="#D55E00"/>',
    one_sample_t = , one_sample_wilcox =
      '<line x1="6" y1="14" x2="42" y2="14" stroke="#D55E00" stroke-width="1.2" stroke-dasharray="3 2"/><circle cx="22" cy="10" r="1.5" fill="#2457C5"/><circle cx="26" cy="8" r="1.5" fill="#2457C5"/><circle cx="24" cy="12" r="1.5" fill="#2457C5"/><line x1="19" y1="10" x2="29" y2="10" stroke="#0F172A" stroke-width="1.4"/>',
    anova = , welch_anova = , kruskal =
      '<path d="M13,8 L13,6 L35,6 L35,8" fill="none" stroke="#0F172A" stroke-width="1"/><rect x="10" y="15" width="7" height="10" fill="#2457C5" fill-opacity="0.65"/><rect x="21" y="10" width="7" height="15" fill="#D55E00" fill-opacity="0.65"/><rect x="32" y="13" width="7" height="12" fill="#009E73" fill-opacity="0.65"/>',
    anova_dunnett =
      '<rect x="9" y="17" width="7" height="8" fill="#64748B" fill-opacity="0.5"/><rect x="21" y="10" width="7" height="15" fill="#2457C5" fill-opacity="0.7"/><rect x="33" y="8" width="7" height="17" fill="#2457C5" fill-opacity="0.7"/><path d="M12,13 C17,6 24,6 24,8" fill="none" stroke="#D55E00" stroke-width="1.1"/><path d="M12,13 C20,4 36,4 36,6" fill="none" stroke="#D55E00" stroke-width="1.1"/>',
    rm_anova = , friedman =
      '<polyline points="12,18 24,13 36,8" fill="none" stroke="#2457C5" stroke-width="1.4"/><polyline points="12,21 24,16 36,12" fill="none" stroke="#94A3B8" stroke-width="1.1"/><circle cx="12" cy="18" r="1.6" fill="#2457C5"/><circle cx="24" cy="13" r="1.6" fill="#2457C5"/><circle cx="36" cy="8" r="1.6" fill="#2457C5"/>',
    twoway_anova = , twoway_log =
      '<rect x="9" y="14" width="6" height="11" fill="#2457C5" fill-opacity="0.75"/><rect x="16" y="9" width="6" height="16" fill="#D55E00" fill-opacity="0.75"/><rect x="27" y="16" width="6" height="9" fill="#2457C5" fill-opacity="0.75"/><rect x="34" y="6" width="6" height="19" fill="#D55E00" fill-opacity="0.75"/>',
    twoway_rm =
      '<polyline points="11,19 24,16 37,15" fill="none" stroke="#2457C5" stroke-width="1.6"/><polyline points="11,17 24,11 37,6" fill="none" stroke="#D55E00" stroke-width="1.6"/><circle cx="11" cy="17" r="1.5" fill="#D55E00"/><circle cx="37" cy="6" r="1.5" fill="#D55E00"/>',
    mixed_model =
      '<circle cx="13" cy="18" r="1" fill="#2457C5" fill-opacity="0.5"/><circle cx="17" cy="16" r="1" fill="#D55E00" fill-opacity="0.5"/><circle cx="15" cy="15" r="2.2" fill="#2457C5" stroke="#0F172A" stroke-width="0.9"/><circle cx="31" cy="9" r="1" fill="#2457C5" fill-opacity="0.5"/><circle cx="34" cy="11" r="1" fill="#D55E00" fill-opacity="0.5"/><circle cx="32" cy="10" r="2.2" fill="#D55E00" stroke="#0F172A" stroke-width="0.9"/>',
    boot_diff = , boot_cor =
      '<path d="M9,24 C15,24 19,6 24,6 C29,6 33,24 39,24 Z" fill="#2457C5" fill-opacity="0.28" stroke="#2457C5" stroke-width="1.2"/><line x1="15" y1="22" x2="33" y2="22" stroke="#0F172A" stroke-width="1.5"/><circle cx="24" cy="22" r="2" fill="#D55E00"/>',
    describe =
      '<rect x="9" y="18" width="5" height="7" fill="#2457C5" fill-opacity="0.6"/><rect x="15" y="11" width="5" height="14" fill="#2457C5" fill-opacity="0.75"/><rect x="21" y="7" width="5" height="18" fill="#2457C5" fill-opacity="0.85"/><rect x="27" y="12" width="5" height="13" fill="#2457C5" fill-opacity="0.7"/><rect x="33" y="19" width="5" height="6" fill="#2457C5" fill-opacity="0.55"/>',
    bland_altman =
      '<line x1="7" y1="14" x2="41" y2="14" stroke="#2457C5" stroke-width="1.3"/><line x1="7" y1="7" x2="41" y2="7" stroke="#D55E00" stroke-width="1" stroke-dasharray="2.5 2"/><line x1="7" y1="21" x2="41" y2="21" stroke="#D55E00" stroke-width="1" stroke-dasharray="2.5 2"/><circle cx="14" cy="12" r="1.4" fill="#0F172A"/><circle cx="24" cy="16" r="1.4" fill="#0F172A"/><circle cx="34" cy="11" r="1.4" fill="#0F172A"/>',
    icc =
      '<line x1="8" y1="23" x2="40" y2="5" stroke="#94A3B8" stroke-width="1" stroke-dasharray="2.5 2"/><circle cx="13" cy="20" r="1.5" fill="#2457C5"/><circle cx="21" cy="15" r="1.5" fill="#2457C5"/><circle cx="29" cy="11" r="1.5" fill="#2457C5"/><circle cx="36" cy="7" r="1.5" fill="#2457C5"/>',
    cohens_kappa = , diag_2x2 =
      '<rect x="13" y="6" width="10" height="8" fill="#2457C5" fill-opacity="0.75" stroke="#fff"/><rect x="23" y="6" width="10" height="8" fill="#E2E8F0" stroke="#fff"/><rect x="13" y="14" width="10" height="8" fill="#E2E8F0" stroke="#fff"/><rect x="23" y="14" width="10" height="8" fill="#2457C5" fill-opacity="0.75" stroke="#fff"/>',
    cronbach_alpha =
      '<rect x="11" y="6" width="6" height="6" fill="#2457C5"/><rect x="11" y="12" width="6" height="6" fill="#93C5FD"/><rect x="17" y="12" width="6" height="6" fill="#2457C5"/><rect x="11" y="18" width="6" height="6" fill="#93C5FD"/><rect x="17" y="18" width="6" height="6" fill="#93C5FD"/><rect x="23" y="18" width="6" height="6" fill="#2457C5"/>',
    roc =
      '<line x1="7" y1="23" x2="40" y2="5" stroke="#94A3B8" stroke-width="1" stroke-dasharray="2.5 2"/><polyline points="7,23 7,12 14,7 26,5.5 40,5" fill="none" stroke="#2457C5" stroke-width="1.7"/><circle cx="14" cy="7" r="2" fill="#fff" stroke="#D55E00" stroke-width="1.3"/>',
    roc_compare =
      '<line x1="7" y1="23" x2="40" y2="5" stroke="#94A3B8" stroke-width="1" stroke-dasharray="2.5 2"/><polyline points="7,23 8,10 19,6 40,5" fill="none" stroke="#2457C5" stroke-width="1.6"/><polyline points="7,23 13,14 25,9 40,5" fill="none" stroke="#D55E00" stroke-width="1.6"/>',
    pearson = , spearman = , kendall = , linreg =
      '<line x1="9" y1="22" x2="39" y2="6" stroke="#2457C5" stroke-width="1.6"/><circle cx="12" cy="20" r="1.4" fill="#2457C5"/><circle cx="20" cy="17" r="1.4" fill="#2457C5"/><circle cx="28" cy="11" r="1.4" fill="#2457C5"/><circle cx="36" cy="8" r="1.4" fill="#2457C5"/>',
    dose_response =
      '<path d="M8,22 C17,22 20,15 24,11 C28,7 31,6 40,6" fill="none" stroke="#2457C5" stroke-width="1.7"/><line x1="22" y1="13" x2="22" y2="25" stroke="#D55E00" stroke-width="1.1" stroke-dasharray="2 2"/><circle cx="22" cy="13" r="1.6" fill="#D55E00"/>',
    multi_linreg = , logistic = , ordinal_reg = , poisson_reg = , negbin_reg = , multi_cox =
      '<line x1="23" y1="4" x2="23" y2="24" stroke="#94A3B8" stroke-width="1" stroke-dasharray="2 2"/><line x1="12" y1="9" x2="24" y2="9" stroke="#0F172A" stroke-width="1.2"/><circle cx="18" cy="9" r="1.9" fill="#2457C5"/><line x1="25" y1="15" x2="38" y2="15" stroke="#0F172A" stroke-width="1.2"/><circle cx="31" cy="15" r="1.9" fill="#2457C5"/><line x1="17" y1="21" x2="28" y2="21" stroke="#0F172A" stroke-width="1.2"/><circle cx="22" cy="21" r="1.9" fill="#fff" stroke="#0F172A" stroke-width="1.1"/>',
    chisq = , fisher =
      '<rect x="12" y="15" width="9" height="10" fill="#2457C5" fill-opacity="0.8"/><rect x="12" y="8" width="9" height="7" fill="#D55E00" fill-opacity="0.8"/><rect x="28" y="12" width="9" height="13" fill="#2457C5" fill-opacity="0.8"/><rect x="28" y="5" width="9" height="7" fill="#D55E00" fill-opacity="0.8"/>',
    mcnemar =
      '<rect x="13" y="6" width="10" height="8" fill="#E2E8F0" stroke="#fff"/><rect x="24" y="6" width="10" height="8" fill="#D55E00" fill-opacity="0.75" stroke="#fff"/><rect x="13" y="15" width="10" height="8" fill="#2457C5" fill-opacity="0.75" stroke="#fff"/><rect x="24" y="15" width="10" height="8" fill="#E2E8F0" stroke="#fff"/>',
    goodness_of_fit =
      '<rect x="10" y="11" width="7" height="14" fill="#2457C5" fill-opacity="0.75"/><rect x="20" y="14" width="7" height="11" fill="#2457C5" fill-opacity="0.75"/><rect x="30" y="17" width="7" height="8" fill="#2457C5" fill-opacity="0.75"/><line x1="8" y1="13" x2="40" y2="13" stroke="#D55E00" stroke-width="1.2" stroke-dasharray="3 2"/>',
    cochran_armitage =
      '<line x1="13" y1="19" x2="24" y2="14" stroke="#2457C5" stroke-width="1.3"/><line x1="24" y1="14" x2="35" y2="8" stroke="#2457C5" stroke-width="1.3"/><circle cx="13" cy="19" r="2" fill="#2457C5"/><circle cx="24" cy="14" r="2" fill="#2457C5"/><circle cx="35" cy="8" r="2" fill="#2457C5"/>',
    km_logrank = , km_gehan =
      '<polyline points="7,6 16,6 16,11 26,11 26,16 40,16" fill="none" stroke="#2457C5" stroke-width="1.6"/><polyline points="7,6 13,6 13,13 22,13 22,20 40,20" fill="none" stroke="#D55E00" stroke-width="1.6"/>',
    rmst =
      '<polygon points="7,6 18,6 18,12 29,12 29,25 7,25" fill="#2457C5" fill-opacity="0.22"/><polyline points="7,6 18,6 18,12 29,12" fill="none" stroke="#2457C5" stroke-width="1.6"/><line x1="29" y1="4" x2="29" y2="25" stroke="#0F172A" stroke-width="1.1" stroke-dasharray="2 2"/>',
    reverse_km =
      '<polyline points="7,6 18,6 18,10 30,10 30,15 40,15" fill="none" stroke="#2457C5" stroke-width="1.6"/><line x1="24" y1="4" x2="24" y2="25" stroke="#94A3B8" stroke-width="1" stroke-dasharray="2 2"/>',
    pca =
      '<ellipse cx="17" cy="17" rx="7" ry="4.5" fill="#2457C5" fill-opacity="0.16" stroke="#2457C5" stroke-width="1"/><ellipse cx="31" cy="10" rx="7" ry="4.5" fill="#D55E00" fill-opacity="0.16" stroke="#D55E00" stroke-width="1"/><circle cx="17" cy="17" r="1.3" fill="#2457C5"/><circle cx="31" cy="10" r="1.3" fill="#D55E00"/>',
    volcano =
      '<line x1="6" y1="13" x2="41" y2="13" stroke="#94A3B8" stroke-width="1" stroke-dasharray="2 2"/><circle cx="12" cy="8" r="1.6" fill="#0072B2"/><circle cx="36" cy="7" r="1.6" fill="#D55E00"/><circle cx="22" cy="19" r="1.3" fill="#94A3B8"/><circle cx="25" cy="17" r="1.3" fill="#94A3B8"/>',
    '<rect x="11" y="13" width="6" height="12" fill="#2457C5" fill-opacity="0.7"/><rect x="21" y="8" width="6" height="17" fill="#D55E00" fill-opacity="0.7"/><rect x="31" y="15" width="6" height="10" fill="#009E73" fill-opacity="0.7"/>'
  )
  paste0('<svg viewBox="0 0 48 30" width="48" height="30" aria-hidden="true">', axes, body, '</svg>')
}

# Categorised 49-test visual icon gallery metadata for the Start Tests sub-menu
test_icon_gallery_meta <- function() {
  cats <- names(QUICK_JUMP_GROUPS)
  cats <- cats[vapply(cats, function(nm) any(!startsWith(QUICK_JUMP_GROUPS[[nm]], "mod:")), logical(1))]
  out <- lapply(cats, function(cat) {
    ids <- QUICK_JUMP_GROUPS[[cat]]
    ids <- ids[!startsWith(ids, "mod:")]
    lapply(ids, function(id) {
      t <- TESTS[[id]]
      sd <- TEST_SHORT_DESC[[id]] %||% t$label
      list(
        id = id,
        label = t$label %||% id,
        short_desc = sd,
        family = t$family,
        kind = t$kind,
        svg = test_svg_icon(id),
        keywords = tolower(paste(id, t$label, sd, t$family, t$kind, cat))
      )
    })
  })
  names(out) <- cats
  out
}

# Crisp 36x28 inline SVG icons for the 8 Plotwise table layouts (Shiny-free)
layout_svg_icon <- function(type) {
  body <- switch(type,
    column = paste0(
      '<rect x="5" y="6" width="6" height="17" rx="1.5" fill="#254EDB" fill-opacity="0.82"/>',
      '<rect x="15" y="4" width="6" height="19" rx="1.5" fill="#0D7A72" fill-opacity="0.82"/>',
      '<rect x="25" y="9" width="6" height="14" rx="1.5" fill="#5B46C6" fill-opacity="0.78"/>',
      '<line x1="6" y1="10" x2="10" y2="10" stroke="#fff" stroke-width="1"/>',
      '<line x1="16" y1="9" x2="20" y2="9" stroke="#fff" stroke-width="1"/>',
      '<line x1="26" y1="13" x2="30" y2="13" stroke="#fff" stroke-width="1"/>'
    ),
    xy = paste0(
      '<line x1="5" y1="23" x2="31" y2="23" stroke="#94A3B8" stroke-width="1.2"/>',
      '<line x1="5" y1="5" x2="5" y2="23" stroke="#94A3B8" stroke-width="1.2"/>',
      '<line x1="7" y1="20" x2="29" y2="7" stroke="#254EDB" stroke-width="1.6" stroke-linecap="round"/>',
      '<circle cx="10" cy="18" r="2" fill="#0D7A72"/>',
      '<circle cx="17" cy="14" r="2" fill="#0D7A72"/>',
      '<circle cx="24" cy="11" r="2" fill="#0D7A72"/>',
      '<circle cx="28" cy="7" r="2" fill="#0D7A72"/>'
    ),
    grouped = paste0(
      '<rect x="5" y="10" width="5" height="13" rx="1" fill="#254EDB" fill-opacity="0.85"/>',
      '<rect x="11" y="6" width="5" height="17" rx="1" fill="#0D7A72" fill-opacity="0.85"/>',
      '<rect x="20" y="13" width="5" height="10" rx="1" fill="#254EDB" fill-opacity="0.52"/>',
      '<rect x="26" y="7" width="5" height="16" rx="1" fill="#0D7A72" fill-opacity="0.52"/>',
      '<line x1="4" y1="23" x2="32" y2="23" stroke="#94A3B8" stroke-width="1.1"/>'
    ),
    contingency = paste0(
      '<rect x="6" y="5" width="11" height="8" rx="1.5" fill="#254EDB" fill-opacity="0.85"/>',
      '<rect x="19" y="5" width="11" height="8" rx="1.5" fill="#CBD5E1"/>',
      '<rect x="6" y="15" width="11" height="8" rx="1.5" fill="#E2E8F0"/>',
      '<rect x="19" y="15" width="11" height="8" rx="1.5" fill="#0D7A72" fill-opacity="0.85"/>'
    ),
    survival = paste0(
      '<line x1="5" y1="23" x2="31" y2="23" stroke="#94A3B8" stroke-width="1.2"/>',
      '<line x1="5" y1="5" x2="5" y2="23" stroke="#94A3B8" stroke-width="1.2"/>',
      '<polyline points="6,7 14,7 14,12 23,12 23,16 30,16" fill="none" stroke="#254EDB" stroke-width="1.7" stroke-linejoin="round"/>',
      '<polyline points="6,7 11,7 11,15 19,15 19,20 30,20" fill="none" stroke="#0D7A72" stroke-width="1.7" stroke-linejoin="round"/>'
    ),
    nested = paste0(
      '<line x1="11" y1="8" x2="11" y2="22" stroke="#94A3B8" stroke-width="1.2"/>',
      '<line x1="25" y1="6" x2="25" y2="20" stroke="#94A3B8" stroke-width="1.2"/>',
      '<circle cx="11" cy="8" r="2.1" fill="#254EDB"/><circle cx="8" cy="14" r="1.8" fill="#64748B"/><circle cx="14" cy="15" r="1.8" fill="#64748B"/><circle cx="11" cy="20" r="1.8" fill="#64748B"/>',
      '<circle cx="25" cy="7" r="2.1" fill="#0D7A72"/><circle cx="22" cy="12" r="1.8" fill="#64748B"/><circle cx="28" cy="13" r="1.8" fill="#64748B"/><circle cx="25" cy="18" r="1.8" fill="#64748B"/>'
    ),
    dataset = paste0(
      '<rect x="5" y="5" width="26" height="4.5" rx="1" fill="#254EDB" fill-opacity="0.82"/>',
      '<rect x="5" y="11" width="7.5" height="3.5" rx="0.8" fill="#CBD5E1"/>',
      '<rect x="14" y="11" width="7.5" height="3.5" rx="0.8" fill="#0D7A72" fill-opacity="0.65"/>',
      '<rect x="23" y="11" width="8" height="3.5" rx="0.8" fill="#CBD5E1"/>',
      '<rect x="5" y="16" width="7.5" height="3.5" rx="0.8" fill="#E2E8F0"/>',
      '<rect x="14" y="16" width="7.5" height="3.5" rx="0.8" fill="#0D7A72" fill-opacity="0.45"/>',
      '<rect x="23" y="16" width="8" height="3.5" rx="0.8" fill="#CBD5E1"/>',
      '<rect x="5" y="21" width="7.5" height="3.5" rx="0.8" fill="#CBD5E1"/>',
      '<rect x="14" y="21" width="7.5" height="3.5" rx="0.8" fill="#E2E8F0"/>',
      '<rect x="23" y="21" width="8" height="3.5" rx="0.8" fill="#5B46C6" fill-opacity="0.55"/>'
    ),
    multivariable = paste0(
      '<rect x="6" y="6" width="5.5" height="5.5" rx="1" fill="#254EDB" fill-opacity="0.88"/>',
      '<rect x="12.5" y="6" width="5.5" height="5.5" rx="1" fill="#254EDB" fill-opacity="0.40"/>',
      '<rect x="19" y="6" width="5.5" height="5.5" rx="1" fill="#E2E8F0"/>',
      '<rect x="25.5" y="6" width="5.5" height="5.5" rx="1" fill="#0D7A72" fill-opacity="0.35"/>',
      '<rect x="6" y="12.5" width="5.5" height="5.5" rx="1" fill="#254EDB" fill-opacity="0.52"/>',
      '<rect x="12.5" y="12.5" width="5.5" height="5.5" rx="1" fill="#0D7A72" fill-opacity="0.82"/>',
      '<rect x="19" y="12.5" width="5.5" height="5.5" rx="1" fill="#0D7A72" fill-opacity="0.42"/>',
      '<rect x="25.5" y="12.5" width="5.5" height="5.5" rx="1" fill="#CBD5E1"/>',
      '<rect x="6" y="19" width="5.5" height="5.5" rx="1" fill="#E2E8F0"/>',
      '<rect x="12.5" y="19" width="5.5" height="5.5" rx="1" fill="#CBD5E1"/>',
      '<rect x="19" y="19" width="5.5" height="5.5" rx="1" fill="#5B46C6" fill-opacity="0.65"/>',
      '<rect x="25.5" y="19" width="5.5" height="5.5" rx="1" fill="#0D7A72" fill-opacity="0.85"/>'
    ),
    '<rect x="6" y="6" width="24" height="16" rx="2" fill="#EEF2FF" stroke="#254EDB" stroke-width="1.3"/>'
  )
  paste0('<svg viewBox="0 0 36 28" width="36" height="28" aria-hidden="true">', body, '</svg>')
}

# ---- Start page search -------------------------------------------------------------------------
# Everything a user can open, as one list for the Start page search box (filtered in the browser):
# tests, graphs, modules, each module analysis or assay, Learn lessons and graph guides, data
# decisions and the example datasets. `a` is the value sent to input$pw_search_pick, handled by
# open_search_item() in app_server.R. Built once with the page.
start_search_catalogue <- function() {
  it <- function(kind, label, desc, keywords, action) list(k = kind, l = label, d = desc %||% "", w = keywords %||% "", a = action)
  one <- function(x) if (length(x)) paste(x, collapse = " ") else ""
  out <- list()
  goal_lab <- unlist(unname(lapply(GOALS, function(g) stats::setNames(names(g), g))))  # goal id -> its question
  for (id in quick_jump_catalog()) { gl <- goal_lab[goal_for_test(id)]
    out[[length(out) + 1]] <- it("Test", TESTS[[id]]$label %||% id, if (length(gl) && !is.na(gl[1])) unname(gl[1]) else "",
                                 one(unique(c(id, TESTS[[id]]$family, TESTS[[id]]$kind))), paste0("test:", id)) }
  for (g in plot_gallery_start_lookup()) out[[length(out) + 1]] <- it("Graph", g$label, g$desc, one(c(g$keywords, g$type_label)), paste0("plot:", g$key))
  for (m in names(QUICK_JUMP_MODULES)) out[[length(out) + 1]] <- it("Module", sub(" \\(.*$|:.*$", "", QUICK_JUMP_MODULES[[m]]), QUICK_JUMP_MODULES[[m]], sub("^mod:", "", m), m)
  for (id in names(ADV_METHODS)) { m <- ADV_METHODS[[id]]
    where <- switch(m$family, mouse = "Mouse & rat", zebrafish = "Zebrafish", arrive = "Model organisms", "Advanced analyses")
    out[[length(out) + 1]] <- it(if (m$family %in% ANIMAL_FAMILIES) "Assay" else "Analysis", m$label, paste0(where, ". ", m$help %||% ""), one(c(id, m$family)), paste0("adv:", id)) }
  for (k in names(DROSO_TABS)) out[[length(out) + 1]] <- it("Assay", k, "Drosophila assays", "fly drosophila", paste0("dr:", DROSO_TABS[[k]]))
  out[[length(out) + 1]] <- it("Assay", "Locomotor activity from DAM monitor files", "Drosophila: daily activity and activity profiles (ShinyR-DAM)", "fly drosophila dam monitor locomotor activity profile shinyr", "dr:behavior:dam_activity")
  for (k in names(BC_ITEMS)) out[[length(out) + 1]] <- it("Analysis", BC_ITEMS[[k]]$label, "Enzyme kinetics & protein assays", "enzyme protein biochemistry", paste0("bc:", k))
  for (k in names(LESSONS)) out[[length(out) + 1]] <- it("Lesson", LESSONS[[k]]$title, LESSONS[[k]]$idea, "learn lesson", paste0("lesson:", k))
  for (k in names(GRAPH_CONCEPTS)) { g <- plot_gallery_start_lookup()[[k]]
    out[[length(out) + 1]] <- it("Graph guide", sprintf("About: %s", g$label %||% k), GRAPH_CONCEPTS[[k]]$shows, "learn explain read", paste0("guide:", k)) }
  for (k in names(DECISION_TOPICS)) out[[length(out) + 1]] <- it("Decision", DECISION_TOPICS[[k]]$title, DECISION_TOPICS[[k]]$why, one(DECISION_TOPICS[[k]]$keywords), paste0("dec:", k))
  for (k in names(EXAMPLES)) out[[length(out) + 1]] <- it("Example data", EXAMPLES[[k]]$label, EXAMPLES[[k]]$what, one(c(EXAMPLES[[k]]$field, TABLE_TYPES[[EXAMPLES[[k]]$type]]$label)), paste0("ex:", k))
  out
}

# The search box (UI): the catalogue travels with the page as JSON; app.js filters it while typing
start_search_ui <- function() {
  shiny::div(class = "pw-search", role = "search",
    shiny::div(class = "pw-search-box",
      shiny::icon("magnifying-glass"),
      shiny::tags$input(id = "pw-search-q", type = "search", class = "form-control", autocomplete = "off", spellcheck = "false",
                        placeholder = "Search tests, graphs, assays, lessons and example data",
                        `aria-label` = "Search everything in Plotwise", `aria-controls` = "pw-search-results", `aria-expanded` = "false"),
      shiny::tags$kbd(class = "pw-search-key", "/")),
    shiny::div(id = "pw-search-results", class = "pw-search-results", role = "listbox", hidden = NA),
    shiny::tags$script(id = "pw-search-data", type = "application/json",
                       shiny::HTML(gsub("</", "<\\/", jsonlite::toJSON(start_search_catalogue(), auto_unbox = TRUE), fixed = TRUE))))
}
