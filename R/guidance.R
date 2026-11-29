# Guidance: next-step suggestions and a plain-language glossary -----------------------
# Each step is list(id, label, why). The UI turns `id` into an action:
#   go_data, go_analyze, go_graph, go_power, run:<test_id>, graph:<graph_type>, export

next_steps_after_data <- function(tbl) {
  if (tbl$type == "nested") return(list(
    list(id = "go_analyze", label = "Analyze one value per unit", why = sprintf("Plotwise averages the %s of each %s, so n is the number of %s.",
         plural_word(2, table_design(tbl)$sub_name), table_design(tbl)$unit_name, plural_word(2, table_design(tbl)$unit_name))),
    list(id = "go_graph", label = "Make a graph first", why = "See every unit and its sub-samples before testing.")))
  steps <- list(list(id = "go_analyze", label = "Analyze my data",
                     why = "Get a recommended test, chosen by checking your data's assumptions."),
                list(id = "go_graph", label = "Make a graph first",
                     why = "Looking at your data before testing helps you spot outliers and typing errors."))
  if (tbl$type == "column" && ncol(tbl$data) == 2 && !isTRUE(tbl$paired))
    steps <- c(steps, list(list(id = "toggle_paired", label = "My data are paired (same subjects)",
                                why = "Tick this if each row is the same subject or sample (animal, plant, culture, specimen) measured twice, e.g. before & after.")))
  steps
}

next_steps_after_analysis <- function(res) {
  s <- list(list(id = "go_graph", label = "Graph these results",
                 why = if (!is.null(res$posthoc)) "Significance brackets from this analysis are added automatically."
                       else "Show your data visually; you can fine-tune every detail."))
  sig <- isTRUE(res$significant)
  kind <- TESTS[[res$test]]$kind
  if (!is.null(res$checks) && any(res$checks$status == "bad") && kind == "parametric") {
    alt <- switch(res$test, welch_t = , student_t = "mann_whitney", paired_t = "wilcoxon_paired",
                  anova = , welch_anova = "kruskal", rm_anova = "friedman", one_sample_t = "one_sample_wilcox",
                  pearson = "spearman", NULL)
    if (!is.null(alt)) s <- c(list(list(id = paste0("run:", alt), label = paste("Switch to", TESTS[[alt]]$label),
                                         why = "An assumption check failed (red). This test doesn't need that assumption.")), s)
  }
  if (!sig && !is.null(res$power_hint))
    s <- c(s, list(list(id = "go_power", label = "How many subjects would I need?",
                        why = "Not significant may just mean too few subjects. Plan sample size using the effect you observed.")))
  if (sig && !is.null(res$power_hint))
    s <- c(s, list(list(id = "go_power", label = "Plan a follow-up study",
                        why = "Use the observed effect to calculate sample size for a confirmatory study.")))
  if (!is.null(res$unit_info))
    s[[1]] <- list(id = "graph:superplot", label = "Show a SuperPlot",
                   why = "Every sub-sample and every unit mean, with the summary and brackets from the unit means.")
  if (!is.null(res$unit_info) && res$test != "mixed_model" && !isTRUE(res$unit_info$descriptive_only))
    s <- c(s, list(list(id = "run:mixed_model", label = "Check with a mixed model",
                        why = "Uses every sub-sample with a random effect per unit. It should agree with the unit-mean analysis; if not, units may have very different numbers of sub-samples.")))
  if (!is.null(res$override))
    s <- c(list(list(id = "run:mixed_model", label = "Use a mixed model instead",
                     why = "Accounts for sub-samples coming from the same unit, so the p value is not inflated.")), s)
  if (res$test == "linreg")
    s <- c(s, list(list(id = "go_graph", label = "Check the fit on the graph", why = "The scatter plot shows the fitted line with its 95% confidence band.")))
  if (res$test == "pca")
    s <- c(s, list(list(id = "graph:pca_biplot", label = "See which variables drive the groups",
                        why = "The biplot overlays variable arrows on the scores plot."),
                   list(id = "graph:pca_scree", label = "How many components matter?",
                        why = "The scree plot shows the variance explained by each component.")))
  if (res$test %in% c("twoway_anova", "twoway_log") && isTRUE(res$extra$p_interaction < (res$alpha %||% 0.05)))
    s <- c(s, list(list(id = "graph:interaction", label = "Show the interaction",
                        why = "An interaction plot (non-parallel lines) shows how the effect of one factor depends on the other.")))
  if (res$test == "twoway_rm")
    s <- c(s, list(list(id = "graph:rm_spaghetti", label = "Show subject trajectories",
                        why = "Shows individual subjects alongside the group means across time or conditions.")))
  if (res$test %in% c("km_logrank", "km_gehan"))
    s <- c(s, list(list(id = "goal:followup", label = "Report median follow-up",
                        why = "Journals expect median follow-up, estimated with the reverse Kaplan-Meier method.")))
  if (res$test == "km_logrank" && !is.null(res$checks) && any(res$checks$check == "Proportional hazards" & res$checks$status != "ok"))
    s <- c(list(list(id = "run:rmst", label = "Switch to Restricted Mean Survival Time (RMST)",
                     why = "Hazards may not be proportional (curves may cross or diverge late); RMST compares average survival up to \u03c4 without assuming proportional hazards."),
                list(id = "run:km_gehan", label = "Try Peto-Peto weighted log-rank (if curves separate early)",
                     why = "Weights early differences more (only suitable when early separation is expected, not delayed separation or crossing curves).")), s)
  if (res$test == "rmst")
    s <- c(s, list(list(id = "graph:rmst", label = "Plot the RMST curves",
                        why = "Shows the Kaplan-Meier curves with the shaded area up to \u03c4.")))
  if (res$test == "reverse_km")
    s <- c(s, list(list(id = "graph:reverse_km", label = "Plot the follow-up curve", why = "Shows the reverse Kaplan-Meier curve with its median.")))
  if (res$test == "boot_diff")
    s <- c(s, list(list(id = "graph:estimation", label = "Show the estimation plot",
                        why = "Raw data on top; each difference with its bootstrap distribution and 95% CI below."),
                   list(id = "graph:boot_dist", label = "See the bootstrap distribution",
                        why = "A histogram of the thousands of resampled estimates, with the 95% CI marked.")))
  if (res$test %in% c("mann_whitney", "kruskal", "welch_t", "anova", "welch_anova") && is.null(res$unit_info))
    s <- c(s, list(list(id = "run:boot_diff", label = "Estimate the difference with a bootstrap CI",
                        why = "Adds a confidence interval for the size of each difference, without assuming normality.")))
  if (res$test == "bland_altman")
    s <- c(s, list(list(id = "graph:bland_altman", label = "Draw the Bland-Altman plot",
                        why = "Difference vs average of the two methods, with bias and 95% limits of agreement marked.")))
  if (res$test == "cochran_armitage")
    s <- c(s, list(list(id = "graph:prop_ci", label = "Plot group proportions with 95% CI",
                        why = "Visualises the trend across ordered groups with Wilson 95% confidence intervals.")))
  if (res$test == "roc")
    s <- c(s, list(list(id = "graph:roc", label = "Draw the ROC curve", why = "Sensitivity vs 1 \u2212 specificity, with the AUC and best cut-off marked.")))
  if (res$test == "roc_compare")
    s <- c(s, list(list(id = "graph:roc_compare", label = "Overlay both ROC curves", why = "Compares both biomarkers on the same axes with AUCs and DeLong's p value.")))
  if (res$test == "poisson_reg" && isTRUE(res$extra$overdisp$overdispersed))
    s <- c(list(list(id = "run:negbin_reg", label = "Switch to Negative-binomial regression",
                     why = "Counts are overdispersed (variance > mean); negative-binomial regression avoids falsely narrow CIs.")), s)
  if (res$test == "cronbach_alpha")
    s <- c(s, list(list(id = "graph:corr_heatmap", label = "Inspect inter-item correlations",
                        why = "Shows how strongly each item correlates with every other item (spot negative or weak items).")))
  if (res$test == "dose_response")
    s <- c(s, list(list(id = "graph:dose_curve", label = "Plot the fitted curve", why = "Data with the fitted sigmoidal curve on a log X axis, with the EC50 marked.")))
  s <- c(s, list(list(id = "copy_report", label = "Copy the write-up sentence",
                      why = "A ready-to-edit sentence for your methods/results section.")))
  s
}

next_steps_after_graph <- function() {
  list(list(id = "export", label = "Export for publication",
            why = "Save as TIFF/PNG at 300-600 dpi, or PDF/SVG (vector) for journals and posters."),
       list(id = "tune_colors", label = "Use colour-blind safe colours",
            why = "About 1 in 12 men has a colour-vision deficiency. The Okabe-Ito palette works for everyone."))
}

GLOSSARY <- list(
  "p value" = "If there were truly no difference, the p value is the chance of seeing a difference at least this large just by random sampling. Small p (< 0.05) means the result is unlikely to be chance alone. It is NOT the probability that your hypothesis is true.",
  "95% CI" = "A range of plausible values for the true effect. If it excludes zero (or 1 for ratios), the result is significant at 0.05. Narrow CIs mean precise estimates.",
  "SD vs SEM" = "SD describes how spread out individual values are. SEM describes how precisely you know the mean (SD/\u221an). Use SD to show variability, SEM or 95% CI to show precision of the mean.",
  "Normal distribution" = "A symmetric bell-shaped distribution. Parametric tests (t test, ANOVA) assume it. With skewed data or outliers, use nonparametric (rank-based) tests.",
  "Paired data" = "The same subject measured more than once (before/after, left/right, matched pairs). Paired tests are more powerful because they remove between-subject variation.",
  "Effect size" = "How big the difference or relationship is, independent of sample size. Cohen's d: 0.2 small, 0.5 medium, 0.8 large.",
  "Multiple comparisons" = "Testing many pairs raises the chance of a false positive. Post-hoc tests (Tukey, Dunn, Holm) adjust p values to keep the overall error rate at 5%.",
  "Power" = "The chance your study detects a real effect of a given size. 80% is the usual minimum. Low power means real effects are easily missed.",
  "Nonparametric test" = "Tests that use ranks instead of raw values (Mann-Whitney, Wilcoxon, Kruskal-Wallis). They don't assume normality and resist outliers, but are slightly less powerful with normal data.",
  "Interaction" = "In a two-way ANOVA, an interaction means the effect of one factor depends on the level of the other (e.g. a drug lowers weight in wild-type but not knockout mice). On a graph, the lines are not parallel.",
  "Censoring" = "A subject is censored when you stop observing them before the event happens (still alive at study end, withdrew, lost to follow-up). Kaplan-Meier uses the time they were followed without assuming they had the event. Enter Event = 0 for censored, 1 for the event.",
  "Hazard ratio" = "The ratio of the event rates in two groups at any moment. HR = 0.5 means half the risk at any time; HR = 2 means double. A CI that includes 1 means no clear difference.",
  "EC50 / IC50" = "The concentration that gives a response halfway between the bottom and top plateaus. EC50 for stimulation, IC50 for inhibition. Lower EC50 = more potent.",
  "AUC (ROC)" = "Area under the ROC curve: the chance that a randomly chosen positive sample (e.g. diseased, contaminated) has a more extreme value than a randomly chosen negative (control). 0.5 = useless, 0.7\u20130.8 acceptable, 0.8\u20130.9 excellent, > 0.9 outstanding.",
  "Bootstrap" = "Resampling your own data with replacement thousands of times and recalculating the result each time. The spread of those results gives a confidence interval without assuming a normal distribution. It is unreliable with very small samples (fewer than about 10 per group).",
  "Permutation test" = "Shuffles the group labels thousands of times to see how often a difference as big as yours appears by chance alone. The p value needs no normality assumption.",
  "Estimation plot" = "A graph showing the raw data and, below it, the size of each difference with its confidence interval. It focuses attention on how big an effect is, not just whether p < 0.05.",
  "Experimental unit" = "The smallest thing that was independently assigned to a group: an animal, a culture dish, a patient, a production lot. n is the number of experimental units, not the number of cells, wells or readings taken from them.",
  "SuperPlot" = "A graph for nested data: every sub-sample (e.g. cell) is a small point coloured by its unit (e.g. animal), each unit's mean is a large point, and the summary and error bar are calculated from the unit means. It shows both the spread within units and the true n.",
  "False discovery rate" = "When many variables are tested, some will look significant by chance. The false discovery rate (FDR) is the expected share of 'significant' results that are false. Benjamini-Hochberg adjusted p values keep it at the chosen level (e.g. 5%).",
  "Heatmap" = "A grid of colours, one row per variable and one column per sample. Values are usually standardised per variable (z-scores) and rows and columns reordered by clustering, so similar samples and variables sit together.",
  "Axis break" = "A gap in the Y axis that lets a few very large values share a graph with small ones. It makes bar lengths misleading, so use it sparingly, mark it clearly, and consider a logarithmic axis instead.",
  "Pseudoreplication" = "Counting several measurements from the same experimental unit (cells from one animal, wells from one culture) as if they were independent. It makes n look larger than it is and p values too small. Fix it by analysing one value per unit (the unit mean) or with a mixed model.",
  "PCA" = "Principal Component Analysis turns many correlated variables into a few uncorrelated 'components' that capture most of the variation, so you can see patterns in a 2-D plot.",
  "Limits of agreement" = "In a Bland-Altman method comparison, the interval (bias \u00B1 1.96 SD of the paired differences) expected to contain 95% of the differences between two measurement methods on the same sample.",
  "ICC" = "Intraclass Correlation Coefficient: measures repeatability or agreement across multiple measurements or raters on the same subjects (0 = none, 1 = perfect), incorporating both correlation and systematic offset when absolute agreement is chosen.",
  "Cohen's kappa" = "Chance-corrected agreement between two raters or methods classifying the same subjects into categories (\u03BA = 0 is chance agreement, \u03BA = 1 is complete agreement).",
  "Cronbach's alpha" = "Internal consistency of a multi-item questionnaire or test score (\u03B1 = 0 to 1), showing how closely the items correlate as a group.",
  "RMST" = "Restricted Mean Survival Time: the average event-free survival time up to a chosen time horizon \u03C4 (equal to the area under the Kaplan-Meier curve from 0 to \u03C4). Valid even when survival curves cross and proportional hazards fails.",
  "Incidence rate ratio" = "In Poisson and negative-binomial count regression, the factor by which expected counts multiply for a 1-unit increase in a predictor (or relative to the reference category)."
)
