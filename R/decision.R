# Decision map: which analysis for which question and data -----------------------------
# One tree drives both the step-by-step guide and the full map on the Learn page.
# Question nodes: list(q, help, opts = list(opt(label, to, hint)))
# Leaf nodes:     list(leaf = TRUE, test, type, goal, why, assumptions, example, alt)
# The rules match the advisor (R/advisor.R) and the "Which test?" table.

opt <- function(label, to, hint = NULL) list(label = label, to = to, hint = hint)
leaf <- function(test, type, goal, why, assumptions, example, alt = NULL, sample = NULL)
  list(leaf = TRUE, test = test, type = type, goal = goal, why = why, assumptions = assumptions,
       example = example, alt = alt, sample = sample)

DTREE <- list(
  start = list(q = "What is your main question?", opts = list(
    opt("Do groups differ?", "cmp_what", "e.g. control vs treated, three fertilisers, wild-type vs mutant"),
    opt("Are two measurements related, or does one change with another?", "rel", "e.g. activity vs temperature, absorbance vs concentration"),
    opt("Do two methods, raters or scale items agree / stay reliable?", "agree_what", "Bland-Altman, ICC, Cohen's kappa, Cronbach's alpha"),
    opt("How well does a measurement or 2\u00D72 test identify a condition?", "roc_what", "ROC curve / AUC, paired ROC comparison, sensitivity & specificity"),
    opt("How big is a difference or correlation, with a bootstrap CI?", "boot_what", "estimation with the bootstrap (no normality assumption)"),
    opt("How do several predictors together relate to one outcome?", "multi", "numeric, yes/no, ordered, count, or survival outcomes"),
    opt("What patterns or differences are there among many variables?", "many_vars", "e.g. 10\u201340 metabolites in control vs treated samples"),
    opt("Just describe my data", "L_describe", "mean, SD, median, normality"),
    opt("How many samples do I need?", "L_ss", "plan before you start"))),

  cmp_what = list(q = "What did you measure in each sample?", opts = list(
    opt("A number", "units", "e.g. concentration, mass, yield, expression level"),
    opt("A category or yes/no result (counts)", "cat_what", "independence, paired McNemar, ordered trend, goodness-of-fit"),
    opt("The time until something happens", "surv_goal", "e.g. days until death, hours until failure"))),

  cat_what = list(q = "What kind of count comparison do you have?", opts = list(
    opt("Compare proportions across 2+ independent groups", "counts_small", "Pearson chi-square or Fisher's exact test"),
    opt("Paired before/after categories on the same subjects (2\u00D72)", "L_mcnemar", "McNemar's test on matched pairs"),
    opt("Test a trend across 3+ ordered groups (e.g. doses or stages)", "L_trend", "Cochran-Armitage test for trend"),
    opt("Compare observed counts in 1 sample to expected proportions", "L_gof", "exact binomial (2 categories) or chi-square goodness-of-fit"))),

  counts_small = list(q = "Are the expected counts large enough for a chi-square test?",
    help = "Cochran's rule: for 2\u00D72 tables, all expected counts \u2265 5; for larger tables, all expected counts \u2265 1 and at most 20% below 5. Plotwise checks this automatically.",
    opts = list(
      opt("Yes (adequate expected counts)", "L_chisq", "most tables with moderate or large sample sizes"),
      opt("No (small expected counts)", "L_counts", "small sample sizes or rare outcomes"))),

  agree_what = list(q = "What kind of agreement or reliability are you assessing?", opts = list(
    opt("Two numerical methods on the same samples (limits of agreement)", "L_ba", "Bland-Altman bias and \u00B11.96 SD limits of agreement"),
    opt("Repeatability / consistency of 2+ numerical raters or repeats", "L_icc", "Intraclass correlation coefficient (ICC)"),
    opt("Agreement between two raters assigning categories", "L_kappa", "Cohen's kappa (unweighted, linear, or quadratic weights)"),
    opt("Internal consistency across items of a multi-item scale", "L_alpha", "Cronbach's alpha with Feldt CI & item-drop diagnostics"))),

  roc_what = list(q = "What kind of diagnostic accuracy evaluation is this?", opts = list(
    opt("One continuous marker vs reference diagnosis", "L_roc", "ROC curve, DeLong AUC, Youden cut-off"),
    opt("Compare two markers' ROC curves measured on the same subjects", "L_roc_cmp", "paired DeLong test comparing correlated AUCs"),
    opt("A pre-classified 2\u00D72 table (positive/negative vs disease)", "L_diag2x2", "sensitivity, specificity, PPV, NPV, likelihood ratios"))),

  surv_goal = list(q = "What do you want to find out about the time-to-event data?", opts = list(
    opt("Compare survival between groups", "L_km", "standard Kaplan-Meier curves + log-rank test + Cox hazard ratio"),
    opt("Compare survival expecting early differences", "L_km_peto", "Peto-Peto weighted log-rank (chosen before testing when curves separate early)"),
    opt("Compare survival when hazards are non-proportional (restricted mean)", "L_rmst", "restricted mean survival time (RMST) up to horizon \u03C4"),
    opt("Estimate median follow-up time", "L_rev_km", "reverse Kaplan-Meier follow-up duration"))),

  boot_what = list(q = "What do you want to estimate with the bootstrap?", opts = list(
    opt("Difference between groups", "L_boot", "bootstrap CI for difference in means or medians + permutation p"),
    opt("Correlation or slope (X and Y)", "L_boot_cor", "bootstrap CI for Pearson/Spearman correlation and regression slope"))),

  many_vars = list(q = "What do you want to find out across the variables?", opts = list(
    opt("Find overall patterns or clusters (PCA)", "L_pca", "reduce many correlated variables into principal components"),
    opt("Find which variables differ between two groups", "L_volcano", "per-variable tests with Benjamini-Hochberg false discovery rate"))),

  units = list(q = "How many values did you record from each independent unit?",
    help = "The unit is what was independently assigned to a group: an animal, a culture dish, a patient, a production batch. Cells, wells, fields of view and repeated readings of the same unit are sub-samples, not extra units.",
    opts = list(
      opt("One value per unit", "num_factors", "e.g. one body weight per mouse, one yield per plot"),
      opt("Several values per unit", "L_nested", "e.g. 30 cells per mouse, 3 wells per culture, 9 readings per batch"),
      opt("Several values per unit (very unequal counts or incomplete units)", "L_mixed", "linear mixed model using every sub-sample with a random intercept per unit"))),

  num_factors = list(q = "How are your groups defined?", opts = list(
    opt("By one factor", "num_k", "e.g. treatment: control / drug A / drug B"),
    opt("By two factors at once", "twoway_rm_q", "e.g. strain \u00D7 temperature, diet \u00D7 age"))),

  twoway_rm_q = list(q = "Were subjects measured repeatedly across either factor?", opts = list(
    opt("No, different independent subjects in every cell", "L_twoway", "ordinary two-way ANOVA (Type III SS + Sidak comparisons)"),
    opt("Yes, the same subject/ID appears across multiple time points or conditions", "L_twoway_rm", "two-way repeated-measures / mixed ANOVA (GG or REML mixed model)"))),

  num_k = list(q = "How many groups are you comparing?", opts = list(
    opt("One group against a known or target value", "one_norm", "e.g. is the mean purity different from 99%?"),
    opt("Two groups", "two_paired"),
    opt("Three or more groups", "many_paired"))),

  one_norm = list(q = "Do the values look roughly normal (bell-shaped, no big outliers)?",
    help = "Not sure? Choose 'Let Plotwise check': it tests normality (and allows mean-based tests at n \u2265 50 unless severely skewed).", opts = list(
    opt("Yes", "L_one_t"), opt("No (skewed or outliers)", "L_one_w"), opt("Let Plotwise check", "L_one_t"))),

  two_paired = list(q = "Were the same samples measured in both groups?",
    help = "Paired = each value in one group has a partner in the other (same subject before/after, same specimen by two methods).", opts = list(
    opt("No, different samples (independent)", "two_ind_norm"),
    opt("Yes, the same samples (paired)", "two_pair_norm"))),

  two_ind_norm = list(q = "Do the values in each group look roughly normal?",
    help = "Not sure? Choose 'Let Plotwise check'. Welch's t test stays valid even if group SDs differ, and at n \u2265 50 without extreme skew.", opts = list(
    opt("Yes", "L_welch"), opt("No (skewed or outliers)", "L_mw"), opt("Let Plotwise check", "L_welch"))),

  two_pair_norm = list(q = "Do the differences (after \u2212 before) look roughly normal?", opts = list(
    opt("Yes", "L_paired_t"), opt("No (skewed or outliers)", "L_wilcox_p"), opt("Let Plotwise check", "L_paired_t"))),

  many_paired = list(q = "Were the same samples measured in every group?", opts = list(
    opt("No, different samples in each group", "many_ind_norm"),
    opt("Yes, repeated measures on the same samples", "many_rm_norm"))),

  many_ind_norm = list(q = "Do the pooled residuals look roughly normal?",
    help = "Welch's ANOVA + Games-Howell is recommended by default for normal data (or n \u2265 50 without extreme skew) because it avoids unreliable variance pre-tests. If the pooled residuals fail only because the groups have different spreads (each group looks normal on its own), the data count as normal: unequal spreads call for Welch's ANOVA, not a rank test.", opts = list(
    opt("Normal (or large sample)", "L_welch_anova"),
    opt("Normal, equal spreads (classical ANOVA, all pairs)", "L_anova"),
    opt("Normal, equal spreads, compare treatments only vs one control", "L_dunnett"),
    opt("Not normal (skewed or outliers)", "L_kruskal"),
    opt("Let Plotwise check", "L_welch_anova"))),

  many_rm_norm = list(q = "Do the within-subject residuals look roughly normal?", opts = list(
    opt("Yes", "L_rm"), opt("No (skewed or outliers)", "L_friedman"), opt("Let Plotwise check", "L_rm"))),

  rel = list(q = "What do you want to know about the two measurements?", opts = list(
    opt("How strongly they go up or down together (correlation)", "rel_norm"),
    opt("Predict one from the other with a straight line (regression, calibration)", "L_linreg"),
    opt("An S-shaped dose-response curve (EC50 / IC50)", "L_dose"))),

  rel_norm = list(q = "Is the relationship roughly straight-line with normal distributions and no big outliers?",
    help = "Not sure? Choose 'Let Plotwise check'.", opts = list(
    opt("Yes", "L_pearson"),
    opt("No, nonlinear (monotonic) or outliers", "L_spearman"),
    opt("No, and small sample (n < 15) or many tied ranks", "L_kendall"),
    opt("Let Plotwise check", "L_pearson"))),

  # ---- leaves ------------------------------------------------------------------------
  multi = list(q = "What kind of outcome?", help = "Use one row per patient, animal or sample, with one column per variable. Predictors can be numbers or categories. The data assistant checks the columns for you.",
    opts = list(opt("A measurement (a number)", "L_multireg", "e.g. birth weight, yield, blood pressure"),
                opt("Yes / no (two outcomes)", "L_logistic", "e.g. low birth weight or not, infected or not"),
                opt("Ordered categories (3+ levels)", "L_ordinal", "e.g. mild < moderate < severe, low < medium < high"),
                opt("Non-negative counts", "count_disp", "e.g. days absent, colonies, hospital visits"),
                opt("Time to an event (with censoring)", "L_cox", "e.g. days to death or progression with multiple predictors"))),

  count_disp = list(q = "Do the counts show extra variation (variance > mean / overdispersion)?",
    help = "Plotwise tests overdispersion automatically (Cameron & Trivedi 1990) when you select a count outcome.", opts = list(
      opt("Yes, overdispersed (most biological / social counts)", "L_negbin", "negative-binomial regression estimates IRRs without narrowing CIs"),
      opt("No, variance \u2248 mean (equidispersed counts)", "L_poisson", "Poisson log-linear regression estimates IRRs"))),
  L_one_t = leaf("one_sample_t", "column", "one_sample", "Compares the mean of one group with a fixed value.",
                 "Values roughly normal (or n \u2265 50 without extreme skew); independent samples.", "Is the mean pH of a buffer batch different from 7.4?", "one_sample_wilcox"),
  L_one_w = leaf("one_sample_wilcox", "column", "one_sample", "Compares the median/centre of one group with a fixed value, using signed ranks.",
                 "Independent samples; values roughly symmetric around the centre.", "Is the median germination time different from 5 days?", "one_sample_t"),
  L_welch = leaf("welch_t", "column", "compare", "Compares the means of two independent groups. Welch's version stays accurate whether or not the SDs match.",
                 "Values roughly normal in each group (or n \u2265 50 without extreme skew); independent samples.", "Root length of wild-type vs mutant seedlings.", "mann_whitney"),
  L_mw = leaf("mann_whitney", "column", "compare", "Compares two independent groups using ranks (tests stochastic superiority, and medians when shapes match).",
              "Independent samples; similar shape if interpreting as medians.", "Bacterial counts (very skewed) with two disinfectants.", "welch_t"),
  L_paired_t = leaf("paired_t", "column", "compare", "Compares two measurements made on the same samples, using the mean of the differences.",
                    "Differences roughly normal (or n \u2265 50 without extreme skew); pairs independent of each other.", "Enzyme activity in the same cell lines before and after heat shock.", "wilcoxon_paired"),
  L_wilcox_p = leaf("wilcoxon_paired", "column", "compare", "Paired comparison using the signed ranks of the differences.",
                    "Pairs independent; differences roughly symmetric around the centre.", "Pain score of the same volunteers before and after treatment.", "paired_t"),
  L_welch_anova = leaf("welch_anova", "column", "compare", "Compares 3+ independent group means without assuming equal SDs; Games-Howell compares the pairs.",
                       "Pooled residuals roughly normal (or n \u2265 50 without extreme skew); independent samples.", "Purity with three purification methods that differ in variability.", "anova"),
  L_anova = leaf("anova", "column", "compare", "Classical one-way ANOVA assuming equal SDs; Tukey's test then compares every pair.",
                 "Pooled residuals roughly normal; similar SDs; independent samples.", "Yield with four fertilisers.", "welch_anova"),
  L_dunnett = leaf("anova_dunnett", "column", "compare_control", "Tests overall difference across groups then compares every treatment solely against the designated control (Dunnett's test).",
                   "Pooled residuals roughly normal; similar SDs; independent samples; designated control group.", "Three candidate drugs compared only against vehicle control.", "welch_anova"),
  L_kruskal = leaf("kruskal", "column", "compare", "Rank-based version of one-way ANOVA; Dunn's test compares the pairs.",
                   "Independent samples; no normality needed.", "Colony counts (skewed) on three media.", "welch_anova"),
  L_rm = leaf("rm_anova", "column", "compare", "Compares 3+ measurements made on the same samples (e.g. over time), with Greenhouse-Geisser sphericity correction applied unconditionally.",
              "Within-subject residuals roughly normal (or n \u2265 50 without extreme skew); Greenhouse-Geisser correction applied automatically.", "Body weight of the same mice at days 0, 10 and 21.", "friedman"),
  L_friedman = leaf("friedman", "column", "compare", "Rank-based version of repeated-measures ANOVA.",
                    "Repeated measures on the same samples; no normality needed.", "Taste scores of three formulations by the same panel.", "rm_anova"),
  L_ba = leaf("bland_altman", "column", "agreement", "Quantifies systematic bias and 95% limits of agreement (\u00B11.96 SD) between two methods measured on the same samples.",
              "Exact two columns of paired measurements; differences roughly normal; no strong proportional bias.", "Blood glucose measured by point-of-care meter vs lab analyser.", "icc"),
  L_icc = leaf("icc", "column", "icc", "Measures repeatability or inter-rater reliability across 2+ numerical columns using variance decomposition and 95% CIs (Koo & Li 2016).",
               "2+ numerical measurements/raters per subject; at least 3 subjects.", "Three technicians measuring lesion diameter on the same 30 scans.", "bland_altman"),
  L_twoway = leaf("twoway_anova", "grouped", "twoway", "Tests the effect of each factor and whether they interact (Type III sums of squares; Sidak comparisons within each level).",
                  "Residuals roughly normal (or log10 transform when it improves normality/variance stability); independent samples.", "Enzyme activity of two strains at three temperatures.", "twoway_log"),
  L_twoway_rm = leaf("twoway_rm", "grouped", "twoway", "Two-way repeated-measures or mixed ANOVA (with Greenhouse-Geisser correction when complete, or REML mixed model when incomplete).",
                     "Grouped table with a 4th Subject/ID column repeated across at least one factor.", "Chick growth on two diets measured repeatedly at days 0, 10 and 21.", "twoway_anova"),
  L_nested = c(leaf("welch_t", "nested", "compare",
                    "Averages the sub-samples of each unit, then compares the unit means with the usual test (t test, ANOVA, or their paired versions when the same units are in every group). n is the number of units. A linear mixed model is used as an alternative or when units are incomplete across groups.",
                    "At least 3 units per group for a test; the Unit column says which unit each value came from.", "Neurite length of 30 cells from each of 4 mice per genotype.", "mixed_model"),
                 list(label = "Compare unit means (n = number of units)")),
  L_mixed = leaf("mixed_model", "nested", "compare", "Fits a linear mixed model using every sub-sample with a random intercept per experimental unit (REML; nlme), handling unequal sub-samples and incomplete crossed units.",
                 "At least 3 units per group; Unit column identifies experimental units.", "Oxide thickness across readings within production lots.", "welch_t"),
  L_chisq = leaf("chisq", "contingency", "association", "Pearson chi-square test of association between categories (with odds ratio, relative risk and risk difference for 2\u00d72 tables).",
                 "Independent units (each sample counted once); expected counts satisfy Cochran's rule (all \u2265 5 for 2\u00d72, or all \u2265 1 and \u2264 20% < 5 for larger tables).", "Low birth weight by maternal smoking.", "fisher"),
  L_counts = leaf("fisher", "contingency", "association", "Fisher's exact test for small expected counts (with odds ratio, relative risk and risk difference for 2\u00d72 tables).",
                  "Independent units (each sample counted once); enter counts, not percentages.", "Seeds that germinated / did not, treated vs untreated.", "chisq"),
  L_mcnemar = leaf("mcnemar", "contingency", "paired_cat", "Tests whether paired binary responses change from before to after (or between two methods) using McNemar's mid-p test and matched odds ratio.",
                   "Paired 2\u00D72 contingency counts on matched subjects or samples.", "Symptom presence before vs after therapy in the same patients.", "cohens_kappa"),
  L_trend = leaf("cochran_armitage", "contingency", "trend", "Tests for a monotonic linear trend in proportion across 3+ ordered groups, with departure-from-linearity check and Wilson CIs.",
                 "Independent ordered rows \u00D7 2 outcome columns.", "Cancer rate across six ordered age bands or dose levels.", "chisq"),
  L_gof = leaf("goodness_of_fit", "contingency", "goodness_of_fit", "Tests whether observed counts in one row match specified or equal expected proportions (exact binomial for 2 categories; chi-square/Monte Carlo for 3+).",
               "Independent counts in row 1; positive counts.", "Mendelian 3:1 phenotype ratio in F2 offspring.", "chisq"),
  L_diag2x2 = leaf("diag_2x2", "contingency", "diagnostic_2x2", "Computes sensitivity, specificity, PPV, NPV (Wilson 95% CIs), likelihood ratios (Simel 95% CIs), Youden's J and diagnostic odds ratio.",
                   "2\u00D72 table with Test +/- as rows and Reference +/- as columns.", "Rapid antigen test vs PCR gold standard.", "roc"),
  L_kappa = leaf("cohens_kappa", "contingency", "agreement_cat", "Measures chance-corrected categorical agreement (unweighted, linear or quadratic weights) with Fleiss-Cohen-Everitt 95% CIs.",
                 "Square k\u00D7k matrix with identical category labels in rows and columns.", "Two radiologists scoring scans as Mild, Moderate, or Severe.", "mcnemar"),
  L_km = leaf("km_logrank", "survival", "km", "Kaplan-Meier curves show survival over time, correctly using censored subjects; the log-rank test compares groups and Cox regression estimates the hazard ratio.",
              "Independent subjects; censoring unrelated to outcome; proportional hazards checked (Schoenfeld test).", "Days until death of patients by sex.", "km_gehan"),
  L_km_peto = leaf("km_gehan", "survival", "km", "Kaplan-Meier curves with the Peto-Peto weighted log-rank test (Harrington-Fleming rho = 1), giving greater weight to early events.",
                   "Independent subjects; choose before testing when early curve separation is expected.", "Early separation between survival curves.", "km_logrank"),
  L_rmst = leaf("rmst", "survival", "rmst", "Compares average event-free survival time up to horizon \u03C4 (area under the Kaplan-Meier curve) without assuming proportional hazards.",
                "Independent subjects; curves do not require proportional hazards.", "Comparing immunotherapy vs chemotherapy when survival curves separate late or cross.", "km_logrank"),
  L_rev_km = leaf("reverse_km", "survival", "followup", "Estimates median follow-up duration by reversing event and censoring indicators in Kaplan-Meier.",
                  "Independent subjects; standard time and event (0/1) columns.", "Median follow-up time in a clinical survival study.", "km_logrank"),
  L_pearson = leaf("pearson", "xy", "correlation", "Measures how strongly two measurements change together in a straight line (r).",
                   "Linear relationship; both roughly normal (or n \u2265 50 without extreme skew); no big outliers.", "Leaf area vs yield across plants.", "spearman"),
  L_spearman = leaf("spearman", "xy", "correlation", "Rank correlation: any steadily increasing or decreasing (monotonic) relationship, resistant to outliers.",
                    "Independent pairs; monotonic relationship.", "Pollution index vs species richness across sites.", "pearson"),
  L_kendall = leaf("kendall", "xy", "correlation", "Kendall's rank concordance (\u03C4_b) adjusted for ties; safer than Spearman on small samples (n < 15) or many tied values.",
                   "Independent pairs; ordinal or monotonic numeric measurements.", "Pathology severity score (ties) vs biomarker concentration.", "spearman"),
  L_linreg = leaf("linreg", "xy", "regression", "Fits the best straight line, giving the slope and R\u00b2; also used for calibration curves.",
                  "Straight-line trend; residuals roughly normal with constant spread (X does not need to be normal).", "Absorbance vs concentration (calibration).", "pearson"),
  L_dose = leaf("dose_response", "xy", "dose_response", "Fits a 4-parameter S-shaped curve and estimates the EC50 or IC50.",
                "At least 6 concentrations covering both plateaus and the transition; X as concentration or log concentration.", "Cell viability vs inhibitor concentration.", NULL, sample = "dose"),
  L_roc = leaf("roc", "column", "roc", "The ROC curve and its area (AUC) show how well a measurement separates positives from negatives, and suggest a Youden cut-off.",
               "Column 1 = negatives, column 2 = positives; a reference ('true') classification is known.", "A biomarker in healthy vs diseased animals.", NULL, sample = "roc"),
  L_roc_cmp = leaf("roc_compare", "dataset", "roc_compare", "Compares the AUCs of two correlated ROC curves measured on the same subjects using paired DeLong's test.",
                   "Dataset with a binary outcome and at least two continuous biomarker/score columns.", "Comparing fasting glucose vs BMI to predict low birth weight.", "roc"),
  L_boot = leaf("boot_diff", "column", "estimate", "Resamples your data to give a BCa confidence interval for the difference in means or medians, plus a permutation p value.",
                "Independent samples; at least 5 values per group (ideally 35+).", "Difference in median growth between two strains.", "welch_t"),
  L_boot_cor = leaf("boot_cor", "xy", "correlation", "Resamples whole (X, Y) pairs to give BCa confidence intervals for the correlation and slope, plus a permutation p value.",
                    "Independent (X, Y) pairs; at least 5 pairs (ideally 35+).", "Trunk girth vs timber volume with bootstrap CI for slope.", "pearson"),
  L_multireg = leaf("multi_linreg", "dataset", "regression_multi", "Estimates the effect of each predictor on a numeric outcome while holding the others constant, with 95% CIs (forest plot).",
                     "Independent rows; linear effects; normal constant-spread residuals; 10+ rows per coefficient; complete cases (warn if > 10% missing).",
                     "Birth weight vs mother's age, weight, smoking and hypertension."),
  L_logistic = leaf("logistic", "dataset", "regression_multi", "Estimates how each predictor changes the odds of a yes/no outcome (odds ratios with profile-likelihood 95% CIs), holding the others constant.",
                    "Independent rows; 10+ events per coefficient; linear log-odds for numeric predictors; no separation.",
                    "Low birth weight (yes/no) vs smoking, hypertension and previous premature labours."),
  L_ordinal = leaf("ordinal_reg", "dataset", "regression_multi", "Fits a proportional-odds ordinal logistic model giving common odds ratios across ordered outcome categories.",
                   "Ordered outcome with 3+ levels; independent rows; proportional odds checked across cut-points.", "Housing satisfaction (Low < Medium < High) vs influence and type.", "multi_linreg"),
  L_poisson = leaf("poisson_reg", "dataset", "regression_multi", "Log-linear Poisson regression for equidispersed non-negative counts, reporting adjusted incidence rate ratios (IRRs).",
                   "Non-negative whole-number counts; variance approximately equals mean (overdispersion checked automatically).", "Defect or colony counts without overdispersion.", "negbin_reg"),
  L_negbin = leaf("negbin_reg", "dataset", "regression_multi", "Negative-binomial regression for overdispersed count outcomes, estimating dispersion \u03B8 alongside adjusted IRRs.",
                  "Non-negative whole-number counts with variance > mean (overdispersion).", "School absences per child across age, sex and background.", "poisson_reg"),
  L_cox = leaf("multi_cox", "dataset", "regression_multi", "Multivariable Cox proportional hazards regression estimating adjusted hazard ratios and checking Schoenfeld proportional hazards.",
               "Time-to-event and 0/1 status columns; independent subjects; 10+ events per predictor coefficient.", "Lung cancer survival time vs age, sex, ECOG score and weight loss.", "km_logrank"),
  L_pca = leaf("pca", "multivariable", "pca", "Summarises many correlated variables into a few uncorrelated components, showing sample clusters and variable loadings.",
               "Independent samples; several numeric variables per sample (standardised to SD = 1).", "Four measurements across three iris species.", "volcano"),
  L_volcano = leaf("volcano", "multivariable", "volcano", "Compares every variable between two groups (Welch's t test or Mann-Whitney, log2 fold change) with Benjamini-Hochberg FDR adjustment.",
                   "Independent samples; two groups (n \u2265 3 each); positive values for log2 fold change.", "40 metabolites in control vs treated samples.", "pca"),
  L_alpha = leaf("cronbach_alpha", "multivariable", "cronbach_alpha", "Computes raw & standardised Cronbach's alpha with Feldt's exact 95% CI and per-item diagnostics (corrected item-total correlation & alpha if dropped).",
                 "2+ varying numeric scale items across 3+ complete respondents.", "Evaluating internal consistency of a 4-item questionnaire or morphometric set.", "pca"),
  L_describe = leaf("describe", "column", "describe", "Mean, SD, SEM, 95% CI, median and a normality check for each group.",
                    "None.", "Summarising replicate measurements before choosing a test."),
  L_ss = list(leaf = TRUE, power = TRUE, why = "Plan how many samples, replicates or animals you need before collecting data.",
              assumptions = "An expected effect size and SD from a pilot study or the literature.", example = "How many plants per fertiliser group to detect a 10% difference in yield?")
)

dt_label <- function(id) {
  n <- DTREE[[id]]
  if (isTRUE(n$power)) return("Sample size calculator")
  if (isTRUE(n$leaf)) n$label %||% TESTS[[n$test]]$label else n$q
}

# Full map as nested lists (each question with its answers and where they lead)
dt_outline <- function(id = "start", depth = 0) {
  n <- DTREE[[id]]
  if (isTRUE(n$leaf)) {
    return(shiny::span(class = "pw-dt-leaf", shiny::icon("flask"), " ", dt_label(id),
                       if (!isTRUE(n$power)) shiny::span(class = "pw-dt-type", TABLE_TYPES[[n$type]]$label, " table")))
  }
  shiny::tags$ul(class = if (depth == 0) "pw-dt-tree" else NULL,
    lapply(n$opts, function(o) shiny::tags$li(
      shiny::span(class = "pw-dt-answer", o$label),
      if (isTRUE(DTREE[[o$to]]$leaf)) shiny::span(" \u2192 ", dt_outline(o$to, depth + 1))
      else shiny::tagList(shiny::div(class = "pw-dt-q", DTREE[[o$to]]$q), dt_outline(o$to, depth + 1)))))
}

# Flowchart (Learn page) ------------------------------------------------------------------------
# Expand the decision map into a drawable tree: options leading to the same node are merged into
# one branch ("Yes / Let Plotwise check"); a node reached from two places is drawn twice.
dt_flow_tree <- function(id = "start", answer = NULL, path = character(), depth = 0) {
  n <- DTREE[[id]]; path <- c(path, id)
  node <- list(id = id, answer = answer, depth = depth, path = path, leaf = isTRUE(n$leaf), children = list())
  if (!node$leaf) {
    tos <- unique(vapply(n$opts, `[[`, "", "to"))
    node$children <- lapply(tos, function(to) {
      labs <- vapply(Filter(function(o) o$to == to, n$opts), `[[`, "", "label")
      dt_flow_tree(to, paste(labs, collapse = " / "), path, depth + 1)
    })
  }
  node
}

# Layout (left to right): leaves stacked in rows, each question centred beside its branches,
# one column per level of the tree. `row` is the vertical position, `depth` the horizontal one.
dt_flow_layout <- function(tree) {
  nxt <- 0
  walk <- function(nd) {
    if (!length(nd$children)) { nd$row <- nxt; nxt <<- nxt + 1 }
    else { nd$children <- lapply(nd$children, walk); cc <- vapply(nd$children, `[[`, 0, "row"); nd$row <- (min(cc) + max(cc)) / 2 }
    nd
  }
  walk(tree)
}

# Branches the flowchart can be narrowed to: the answers to the first question.
dt_flow_branches <- function() {
  o <- DTREE$start$opts
  stats::setNames(c("start", vapply(o, `[[`, "", "to")), c("All questions", vapply(o, `[[`, "", "label")))
}

svg_esc <- function(x) { x <- gsub("&", "&amp;", x, fixed = TRUE); x <- gsub("<", "&lt;", x, fixed = TRUE); gsub(">", "&gt;", x, fixed = TRUE) }

# Inline SVG flowchart of the decision map, drawn left to right: the first question on the left,
# each answer branching to the right, analyses at the right-hand ends. `root` narrows the chart
# to one answer of the first question. Analyses (leaves) are clickable when clickable = TRUE:
# they open the step-by-step guide at that analysis.
dt_flow_svg <- function(clickable = TRUE, scale = 1, root = "start") {
  if (!root %in% names(DTREE)) root <- "start"
  ans <- if (root == "start") NULL else vapply(Filter(function(o) o$to == root, DTREE$start$opts), `[[`, "", "label")[1]
  tree <- dt_flow_layout(dt_flow_tree(root, ans, if (root == "start") character() else "start"))
  bw <- 210; bh <- 66; colp <- 250; rowp <- 76; pad <- 12
  d0 <- tree$depth
  nodes <- list(); edges <- list()
  collect <- function(nd, parent = NULL) {
    x <- pad + (nd$depth - d0) * colp; y <- pad + nd$row * rowp
    nodes[[length(nodes) + 1]] <<- list(nd = nd, x = x, y = y)
    if (!is.null(parent)) edges[[length(edges) + 1]] <<- c(parent$x + bw, parent$y + bh / 2, x, y + bh / 2)
    for (ch in nd$children) collect(ch, list(x = x, y = y))
  }
  collect(tree)
  nrow <- max(vapply(nodes, function(n) n$nd$row, 0)) + 1; ndep <- max(vapply(nodes, function(n) n$nd$depth, 0)) - d0 + 1
  W <- pad * 2 + (ndep - 1) * colp + bw; H <- pad * 2 + (nrow - 1) * rowp + bh
  box <- function(n) {
    nd <- n$nd; x <- n$x; y <- n$y
    leafinfo <- if (nd$leaf) DTREE[[nd$id]] else NULL
    kind <- if (!nd$leaf) "q" else if (isTRUE(leafinfo$power)) "power" else "leaf"
    fill <- c(q = "#EEF3FC", leaf = "#E6F4EA", power = "#FEF3E0")[[kind]]; stroke <- c(q = "#9DB4E3", leaf = "#7CC08E", power = "#E8B66A")[[kind]]
    main <- if (kind == "q") DTREE[[nd$id]]$q else dt_label(nd$id)
    an <- if (is.null(nd$answer)) character() else strwrap(nd$answer, 36)
    if (length(an) > 1) an <- paste0(substr(an[1], 1, 33), "\u2026")
    ml <- strwrap(main, if (kind == "q") 36 else 30); room <- 4 - length(an) - (kind == "leaf")   # bold titles are wider
    if (length(ml) > room) ml <- c(ml[seq_len(room - 1)], paste0(substr(ml[room], 1, 28), "\u2026"))
    cls <- c(rep("a", length(an)), rep(if (kind == "q") "q" else "t", length(ml)), if (kind == "leaf") "s")
    txt <- c(an, ml, if (kind == "leaf") sprintf("%s table", TABLE_TYPES[[leafinfo$type]]$label))
    spans <- sprintf('<tspan x="%g" dy="%s" class="%s">%s</tspan>', x + 8, c("0", rep("13.5", length(txt) - 1)), cls, svg_esc(txt))
    click <- if (clickable && nd$leaf) sprintf(' onclick="Shiny.setInputValue(\'dt_jump\', \'%s\', {priority: \'event\'})" style="cursor:pointer"', paste(nd$path, collapse = "|")) else ""
    tip <- if (clickable && nd$leaf) sprintf("<title>%s</title>", if (kind == "power") "Open the sample size calculator" else "Show this analysis in the step-by-step guide") else ""
    ty <- y + bh / 2 - (length(txt) - 1) * 13.5 / 2 + 4
    sprintf('<g class="n %s"%s>%s<rect x="%g" y="%g" width="%g" height="%g" rx="7" fill="%s" stroke="%s"/><text x="%g" y="%g">%s</text></g>',
            kind, click, tip, x, y, bw, bh, fill, stroke, x + 8, ty, paste(spans, collapse = ""))
  }
  path <- vapply(edges, function(e) { mx <- e[1] + (e[3] - e[1]) / 2
    sprintf('<path d="M%g %g H%g V%g H%g" fill="none" stroke="#9AA8BC" stroke-width="1.3"/>', e[1], e[2], mx, e[4], e[3]) }, "")
  css <- '<style>text{font-family:-apple-system,"Segoe UI",Roboto,Arial,sans-serif;font-size:11px;fill:#1F2A3D}.a{font-weight:700;fill:#2457C5;font-size:10.5px}.q{fill:#33415C}.t{font-weight:700;fill:#1E6B34}.n.power .t{fill:#8A5A00}.s{fill:#5B6B82;font-size:10px}.n:hover rect{stroke-width:2.2}</style>'
  sprintf('<svg xmlns="http://www.w3.org/2000/svg" width="%g" height="%g" viewBox="0 0 %g %g">%s<rect width="100%%" height="100%%" fill="white"/>%s%s</svg>',
          W * scale, H * scale, W, H, css, paste(path, collapse = ""), paste(vapply(nodes, box, ""), collapse = ""))
}
