# Guidance: next-step suggestions and a plain-language glossary -----------------------
# Each step is list(id, label, why). The UI turns `id` into an action:
#   go_data, go_analyze, go_graph, go_power, run:<test_id>, graph:<graph_type>, export

next_steps_after_data <- function(tbl) {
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
  if (res$test %in% c("km_logrank", "km_gehan"))
    s <- c(s, list(list(id = "goal:followup", label = "Report median follow-up",
                        why = "Journals expect median follow-up, estimated with the reverse Kaplan-Meier method.")))
  if (res$test == "km_logrank" && !is.null(res$checks) && any(res$checks$check == "Proportional hazards" & res$checks$status != "ok"))
    s <- c(list(list(id = "run:km_gehan", label = "Switch to Gehan-Breslow-Wilcoxon",
                     why = "Hazards are not proportional; this test weights early differences more.")), s)
  if (res$test == "reverse_km")
    s <- c(s, list(list(id = "graph:reverse_km", label = "Plot the follow-up curve", why = "Shows the reverse Kaplan-Meier curve with its median.")))
  if (res$test == "boot_diff")
    s <- c(s, list(list(id = "graph:estimation", label = "Show the estimation plot",
                        why = "Raw data on top; each difference with its bootstrap distribution and 95% CI below."),
                   list(id = "graph:boot_dist", label = "See the bootstrap distribution",
                        why = "A histogram of the thousands of resampled estimates, with the 95% CI marked.")))
  if (res$test %in% c("mann_whitney", "kruskal", "welch_t", "anova", "welch_anova"))
    s <- c(s, list(list(id = "run:boot_diff", label = "Estimate the difference with a bootstrap CI",
                        why = "Adds a confidence interval for the size of each difference, without assuming normality.")))
  if (res$test == "roc")
    s <- c(s, list(list(id = "graph:roc", label = "Draw the ROC curve", why = "Sensitivity vs 1 − specificity, with the AUC and best cut-off marked.")))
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
  "SD vs SEM" = "SD describes how spread out individual values are. SEM describes how precisely you know the mean (SD/√n). Use SD to show variability, SEM or 95% CI to show precision of the mean.",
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
  "PCA" = "Principal Component Analysis turns many correlated variables into a few uncorrelated 'components' that capture most of the variation, so you can see patterns in a 2-D plot."
)
