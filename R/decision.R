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
    opt("How well does a measurement identify a condition?", "L_roc", "e.g. a biomarker or rapid test vs a reference method"),
    opt("How big is a difference, with a confidence interval, without assuming normality?", "L_boot", "estimation with the bootstrap"),
    opt("How do several predictors together relate to one outcome?", "multi", "e.g. birth weight vs age, smoking and hypertension in one table"),
    opt("What patterns are there among many variables?", "L_pca", "e.g. 10 metabolites in 30 samples"),
    opt("Just describe my data", "L_describe", "mean, SD, median, normality"),
    opt("How many samples do I need?", "L_ss", "plan before you start"))),

  cmp_what = list(q = "What did you measure in each sample?", opts = list(
    opt("A number", "units", "e.g. concentration, mass, yield, expression level"),
    opt("A category or yes/no result (counts)", "L_counts", "e.g. germinated or not, contaminated or clean"),
    opt("The time until something happens", "L_km", "e.g. days until death, hours until failure"))),

  units = list(q = "How many values did you record from each independent unit?",
    help = "The unit is what was independently assigned to a group: an animal, a culture dish, a patient, a production batch. Cells, wells, fields of view and repeated readings of the same unit are sub-samples, not extra units.",
    opts = list(
      opt("One value per unit", "num_factors", "e.g. one body weight per mouse, one yield per plot"),
      opt("Several values per unit", "L_nested", "e.g. 30 cells per mouse, 3 wells per culture, 9 readings per batch"))),

  num_factors = list(q = "How are your groups defined?", opts = list(
    opt("By one factor", "num_k", "e.g. treatment: control / drug A / drug B"),
    opt("By two factors at once", "L_twoway", "e.g. strain × temperature, catalyst × solvent"))),

  num_k = list(q = "How many groups are you comparing?", opts = list(
    opt("One group against a known or target value", "one_norm", "e.g. is the mean purity different from 99%?"),
    opt("Two groups", "two_paired"),
    opt("Three or more groups", "many_paired"))),

  one_norm = list(q = "Do the values look roughly normal (bell-shaped, no big outliers)?",
    help = "Not sure? Choose 'Let Plotwise check': it tests normality for you.", opts = list(
    opt("Yes", "L_one_t"), opt("No (skewed or outliers)", "L_one_w"), opt("Let Plotwise check", "L_one_t"))),

  two_paired = list(q = "Were the same samples measured in both groups?",
    help = "Paired = each value in one group has a partner in the other (same subject before/after, same specimen by two methods).", opts = list(
    opt("No, different samples (independent)", "two_ind_norm"),
    opt("Yes, the same samples (paired)", "two_pair_norm"))),

  two_ind_norm = list(q = "Do the values in each group look roughly normal?",
    help = "Not sure? Choose 'Let Plotwise check'.", opts = list(
    opt("Yes", "L_welch"), opt("No (skewed or outliers)", "L_mw"), opt("Let Plotwise check", "L_welch"))),

  two_pair_norm = list(q = "Do the differences (after − before) look roughly normal?", opts = list(
    opt("Yes", "L_paired_t"), opt("No (skewed or outliers)", "L_wilcox_p"), opt("Let Plotwise check", "L_paired_t"))),

  many_paired = list(q = "Were the same samples measured in every group?", opts = list(
    opt("No, different samples in each group", "many_ind_norm"),
    opt("Yes, repeated measures on the same samples", "many_rm_norm"))),

  many_ind_norm = list(q = "Do the values look roughly normal, and are the spreads (SDs) similar?", opts = list(
    opt("Normal, similar spreads", "L_anova"), opt("Normal, but spreads differ", "L_welch_anova"),
    opt("Not normal (skewed or outliers)", "L_kruskal"), opt("Let Plotwise check", "L_anova"))),

  many_rm_norm = list(q = "Do the values look roughly normal?", opts = list(
    opt("Yes", "L_rm"), opt("No (skewed or outliers)", "L_friedman"), opt("Let Plotwise check", "L_rm"))),

  rel = list(q = "What do you want to know about the two measurements?", opts = list(
    opt("How strongly they go up or down together (correlation)", "rel_norm"),
    opt("Predict one from the other with a straight line (regression, calibration)", "L_linreg"),
    opt("An S-shaped dose-response curve (EC50 / IC50)", "L_dose"))),

  rel_norm = list(q = "Do both measurements look roughly normal, without big outliers?", opts = list(
    opt("Yes", "L_pearson"), opt("No, or there are outliers", "L_spearman"), opt("Let Plotwise check", "L_pearson"))),

  # ---- leaves ------------------------------------------------------------------------
  multi = list(q = "What kind of outcome?", help = "Use one row per patient, animal or sample, with one column per variable. Predictors can be numbers or categories. The data assistant checks the columns for you.",
    opts = list(opt("A measurement (a number)", "L_multireg", "e.g. birth weight, yield, blood pressure"),
                opt("Yes / no (two outcomes)", "L_logistic", "e.g. low birth weight or not, infected or not"))),
  L_one_t = leaf("one_sample_t", "column", "one_sample", "Compares the mean of one group with a fixed value.",
                 "Values roughly normal; independent samples.", "Is the mean pH of a buffer batch different from 7.4?", "one_sample_wilcox"),
  L_one_w = leaf("one_sample_wilcox", "column", "one_sample", "Compares the median of one group with a fixed value, using ranks.",
                 "Independent samples; no normality needed.", "Is the median germination time different from 5 days?", "one_sample_t"),
  L_welch = leaf("welch_t", "column", "compare", "Compares the means of two independent groups. Welch's version stays accurate when the SDs differ.",
                 "Values roughly normal in each group; independent samples.", "Root length of wild-type vs mutant seedlings.", "mann_whitney"),
  L_mw = leaf("mann_whitney", "column", "compare", "Compares two independent groups using ranks, so skew and outliers matter less.",
              "Independent samples; similar shape of distributions.", "Bacterial counts (very skewed) with two disinfectants.", "welch_t"),
  L_paired_t = leaf("paired_t", "column", "compare", "Compares two measurements made on the same samples, using the mean of the differences.",
                    "Differences roughly normal; pairs independent of each other.", "Enzyme activity in the same cell lines before and after heat shock.", "wilcoxon_paired"),
  L_wilcox_p = leaf("wilcoxon_paired", "column", "compare", "Paired comparison using the ranks of the differences.",
                    "Pairs independent; differences roughly symmetric.", "Pain score of the same volunteers before and after treatment.", "paired_t"),
  L_anova = leaf("anova", "column", "compare", "Tests whether 3+ independent group means differ; Tukey's test then compares every pair.",
                 "Values roughly normal; similar SDs; independent samples.", "Yield with four fertilisers.", "kruskal"),
  L_welch_anova = leaf("welch_anova", "column", "compare", "Like one-way ANOVA but does not assume equal SDs; Games-Howell compares the pairs.",
                       "Values roughly normal; independent samples.", "Purity with three purification methods that differ in variability.", "anova"),
  L_kruskal = leaf("kruskal", "column", "compare", "Rank-based version of one-way ANOVA; Dunn's test compares the pairs.",
                   "Independent samples; no normality needed.", "Colony counts (skewed) on three media.", "anova"),
  L_rm = leaf("rm_anova", "column", "compare", "Compares 3+ measurements made on the same samples (e.g. over time).",
              "Values roughly normal; sphericity is checked and corrected automatically.", "Body weight of the same mice at weeks 0, 2 and 4.", "friedman"),
  L_friedman = leaf("friedman", "column", "compare", "Rank-based version of repeated-measures ANOVA.",
                    "Repeated measures on the same samples; no normality needed.", "Taste scores of three formulations by the same panel.", "rm_anova"),
  L_twoway = leaf("twoway_anova", "grouped", "twoway", "Tests the effect of each factor and whether they interact (the effect of one depends on the other).",
                  "Residuals roughly normal (or use log values); independent samples.", "Enzyme activity of two strains at three temperatures.", "twoway_log"),
  L_nested = c(leaf("welch_t", "nested", "compare",
                    "Averages the sub-samples of each unit, then compares the unit means with the usual test (t test, ANOVA, or their paired versions when the same units are in every group). n is the number of units. A linear mixed model, which uses every sub-sample with a random effect per unit, is the alternative.",
                    "At least 3 units per group for a test; the Unit column says which unit each value came from.", "Neurite length of 30 cells from each of 4 mice per genotype.", "mixed_model"),
                 list(label = "Compare unit means (n = number of units)")),
  L_counts = leaf("fisher", "contingency", "association", "Tests whether the proportions differ between groups. Fisher's exact test for 2×2 tables or small counts, chi-square otherwise.",
                  "Each sample counted once; enter counts, not percentages.", "Seeds that germinated / did not, treated vs untreated.", "chisq"),
  L_km = leaf("km_logrank", "survival", "km", "Kaplan-Meier curves show survival over time, correctly using samples whose event was not seen (censored); the log-rank test compares the groups.",
              "Censoring unrelated to the outcome; hazards roughly proportional (checked for you).", "Days until death of insects on two diets.", "km_gehan"),
  L_pearson = leaf("pearson", "xy", "correlation", "Measures how strongly two measurements change together in a straight line (r).",
                   "Both roughly normal; straight-line relationship; no big outliers.", "Leaf area vs yield across plants.", "spearman"),
  L_spearman = leaf("spearman", "xy", "correlation", "Rank correlation: any steadily increasing or decreasing relationship, resistant to outliers.",
                    "Independent pairs; monotonic relationship.", "Pollution index vs species richness across sites.", "pearson"),
  L_linreg = leaf("linreg", "xy", "regression", "Fits the best straight line, giving the slope and R²; also used for calibration curves.",
                  "Straight-line trend; residuals roughly normal with similar spread.", "Absorbance vs concentration (calibration).", "pearson"),
  L_dose = leaf("dose_response", "xy", "dose_response", "Fits a 4-parameter S-shaped curve and estimates the EC50 or IC50.",
                "Several concentrations covering both plateaus; X as concentration or log concentration.", "Cell viability vs inhibitor concentration.", NULL, sample = "dose"),
  L_roc = leaf("roc", "column", "roc", "The ROC curve and its area (AUC) show how well a measurement separates positives from negatives, and suggest a cut-off.",
               "Column 1 = negatives, column 2 = positives; a reference ('true') classification is known.", "A biomarker in healthy vs diseased animals.", NULL, sample = "roc"),
  L_boot = leaf("boot_diff", "column", "estimate", "Resamples your data to give a confidence interval for the difference in means or medians, plus a permutation p value.",
                "Independent samples; ideally 10+ values per group (35+ is reliable).", "Difference in median growth between two strains.", "welch_t"),
  L_multireg = leaf("multi_linreg", "dataset", "regression_multi", "Estimates the effect of each predictor on the outcome while holding the others constant, with 95% CIs (a forest plot).",
                     "Independent rows; a roughly straight-line effect of each number predictor; residuals roughly normal with similar spread; about 10+ rows per estimated coefficient.",
                     "Birth weight vs mother's age, weight, smoking and hypertension."),
  L_logistic = leaf("logistic", "dataset", "regression_multi", "Estimates how each predictor changes the odds of a yes/no outcome (odds ratios with 95% CIs), holding the others constant.",
                    "Independent rows; about 10+ events per estimated coefficient; no predictor that separates the outcome perfectly.",
                    "Low birth weight (yes/no) vs smoking, hypertension and previous premature labours."),
  L_pca = leaf("pca", "multivariable", "pca", "Summarises many correlated variables into a few components, showing which samples cluster and which variables drive them.",
               "Several numeric variables per sample; ideally 5+ samples per variable.", "Ten metabolites measured in 30 samples from three groups."),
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

#' Full map as nested lists (each question with its answers and where they lead)
dt_outline <- function(id = "start", depth = 0) {
  n <- DTREE[[id]]
  if (isTRUE(n$leaf)) {
    return(shiny::span(class = "pw-dt-leaf", shiny::icon("flask"), " ", dt_label(id),
                       if (!isTRUE(n$power)) shiny::span(class = "pw-dt-type", TABLE_TYPES[[n$type]]$label, " table")))
  }
  shiny::tags$ul(class = if (depth == 0) "pw-dt-tree" else NULL,
    lapply(n$opts, function(o) shiny::tags$li(
      shiny::span(class = "pw-dt-answer", o$label),
      if (isTRUE(DTREE[[o$to]]$leaf)) shiny::span(" → ", dt_outline(o$to, depth + 1))
      else shiny::tagList(shiny::div(class = "pw-dt-q", DTREE[[o$to]]$q), dt_outline(o$to, depth + 1)))))
}

# Flowchart (Learn page) ------------------------------------------------------------------------
#' Expand the decision map into a drawable tree: options leading to the same node are merged into
#' one branch ("Yes / Let Plotwise check"); a node reached from two places is drawn twice.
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

#' Layout (top to bottom): leaves side by side in columns, each question centred above its
#' branches, one row per level of the tree.
dt_flow_layout <- function(tree) {
  nxt <- 0
  walk <- function(nd) {
    if (!length(nd$children)) { nd$col <- nxt; nxt <<- nxt + 1 }
    else { nd$children <- lapply(nd$children, walk); cc <- vapply(nd$children, `[[`, 0, "col"); nd$col <- (min(cc) + max(cc)) / 2 }
    nd
  }
  walk(tree)
}

svg_esc <- function(x) { x <- gsub("&", "&amp;", x, fixed = TRUE); x <- gsub("<", "&lt;", x, fixed = TRUE); gsub(">", "&gt;", x, fixed = TRUE) }

#' Inline SVG flowchart of the decision map, drawn top to bottom. Analyses (leaves) are clickable
#' when clickable = TRUE: they open the step-by-step guide at that analysis.
dt_flow_svg <- function(clickable = TRUE, scale = 1) {
  tree <- dt_flow_layout(dt_flow_tree())
  bw <- 156; colp <- 166; bh <- 92; levp <- 134; pad <- 12
  nodes <- list(); edges <- list()
  collect <- function(nd, parent = NULL) {
    x <- pad + nd$col * colp; y <- pad + nd$depth * levp
    nodes[[length(nodes) + 1]] <<- list(nd = nd, x = x, y = y)
    if (!is.null(parent)) edges[[length(edges) + 1]] <<- c(parent$x + bw / 2, parent$y + bh, x + bw / 2, y)
    for (ch in nd$children) collect(ch, list(x = x, y = y))
  }
  collect(tree)
  ncol <- max(vapply(nodes, function(n) n$nd$col, 0)) + 1; nlev <- max(vapply(nodes, function(n) n$nd$depth, 0)) + 1
  W <- pad * 2 + (ncol - 1) * colp + bw; H <- pad * 2 + (nlev - 1) * levp + bh
  box <- function(n) {
    nd <- n$nd; x <- n$x; y <- n$y
    leafinfo <- if (nd$leaf) DTREE[[nd$id]] else NULL
    kind <- if (!nd$leaf) "q" else if (isTRUE(leafinfo$power)) "power" else "leaf"
    fill <- c(q = "#EEF3FC", leaf = "#E6F4EA", power = "#FEF3E0")[[kind]]; stroke <- c(q = "#9DB4E3", leaf = "#7CC08E", power = "#E8B66A")[[kind]]
    main <- if (kind == "q") DTREE[[nd$id]]$q else dt_label(nd$id)
    ans <- if (is.null(nd$answer)) character() else strwrap(nd$answer, 26)
    if (length(ans) > 2) ans <- c(ans[1], paste0(substr(ans[2], 1, 23), "…"))
    ml <- strwrap(main, 25); room <- 5 - length(ans) - (kind == "leaf")
    if (length(ml) > room) ml <- c(ml[seq_len(room - 1)], paste0(substr(ml[room], 1, 22), "…"))
    cls <- c(rep("a", length(ans)), rep(if (kind == "q") "q" else "t", length(ml)), if (kind == "leaf") "s")
    txt <- c(ans, ml, if (kind == "leaf") sprintf("%s table", TABLE_TYPES[[leafinfo$type]]$label))
    spans <- sprintf('<tspan x="%g" dy="%s" class="%s">%s</tspan>', x + 7, c("0", rep("13", length(txt) - 1)), cls, svg_esc(txt))
    click <- if (clickable && nd$leaf) sprintf(' onclick="Shiny.setInputValue(\'dt_jump\', \'%s\', {priority: \'event\'})" style="cursor:pointer"', paste(nd$path, collapse = "|")) else ""
    tip <- if (clickable && nd$leaf) sprintf("<title>%s</title>", if (kind == "power") "Open the sample size calculator" else "Show this analysis in the step-by-step guide") else ""
    sprintf('<g class="n %s"%s>%s<rect x="%g" y="%g" width="%g" height="%g" rx="7" fill="%s" stroke="%s"/><text x="%g" y="%g">%s</text></g>',
            kind, click, tip, x, y, bw, bh, fill, stroke, x + 7, y + 16, paste(spans, collapse = ""))
  }
  path <- vapply(edges, function(e) { my <- e[2] + (e[4] - e[2]) / 2
    sprintf('<path d="M%g %g V%g H%g V%g" fill="none" stroke="#9AA8BC" stroke-width="1.3"/>', e[1], e[2], my, e[3], e[4]) }, "")
  css <- '<style>text{font-family:-apple-system,"Segoe UI",Roboto,Arial,sans-serif;font-size:11px;fill:#1F2A3D}.a{font-weight:700;fill:#2457C5;font-size:10.5px}.q{fill:#33415C}.t{font-weight:700;fill:#1E6B34}.n.power .t{fill:#8A5A00}.s{fill:#5B6B82;font-size:10px}.n:hover rect{stroke-width:2.2}</style>'
  sprintf('<svg xmlns="http://www.w3.org/2000/svg" width="%g" height="%g" viewBox="0 0 %g %g">%s<rect width="100%%" height="100%%" fill="white"/>%s%s</svg>',
          W * scale, H * scale, W, H, css, paste(path, collapse = ""), paste(vapply(nodes, box, ""), collapse = ""))
}
