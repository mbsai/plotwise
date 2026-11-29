# Learn: short interactive statistics lessons ---------------------------------------------
# Each lesson explains one idea in plain language, lets the reader play with a small simulation,
# names the common mistake, says how Plotwise handles it, asks one check-yourself question and
# links to a real example. Pure R (no Shiny): the app builds the page from LESSONS and calls
# learn_demo(id, params, seed) for the plot and numbers. Sources are keys in REFS.

ctl_slider <- function(id, label, min, max, value, step = 1) list(kind = "slider", id = id, label = label, min = min, max = max, value = value, step = step)
ctl_select <- function(id, label, choices, selected = choices[[1]]) list(kind = "select", id = id, label = label, choices = choices, selected = selected)

LESSONS <- list(
  units = list(
    title = "Count the right n: the experimental unit", icon = "cubes",
    idea = "n is the number of independently treated units (animals, cultures, patients), not the number of measurements.",
    body = c("If you measure 30 cells in each of 3 mice per group, the treatment was given to mice, so each group has n = 3, not n = 90. Cells from the same mouse resemble each other more than cells from different mice.",
             "Treating them as independent makes n look far larger than it is. The standard error shrinks, the p value shrinks, and 'significant' results appear when there is no real effect. This is called pseudoreplication.",
             "The simple fix is to average the measurements within each unit and compare the unit means. A mixed model, which keeps every measurement but knows which unit it came from, is the other correct option."),
    demo_note = "There is no real difference between the groups here. Watch how often each approach still says p < 0.05 (it should be 5%).",
    controls = list(ctl_slider("units", "Units per group (e.g. mice)", 3, 10, 4),
                    ctl_slider("subs", "Measurements per unit (e.g. cells)", 2, 50, 20),
                    ctl_slider("icc", "How alike measurements from one unit are (ICC)", 0, 0.8, 0.3, 0.05)),
    mistake = "Reporting 'n = 90 cells' and running a t test on all cells.",
    plotwise = "Plotwise asks what one value is before any test. Nested data are analysed one value per unit by default, with an optional mixed model, and n is reported as units with measurements (e.g. 'n = 4 lots, 36 readings').",
    quiz = list(q = "You measured 30 cells from each of 3 mice per group. What is n per group for the t test?",
                options = c("90", "30", "3"), correct = "3",
                explain = "The treatment was applied to mice, so the mouse is the experimental unit: n = 3 per group. Use the mean of each mouse's cells, or a mixed model."),
    refs = c("hurlbert1984", "lazic2010", "lazic2018", "lord2020"),
    try = list(label = "Open a nested example (oxide thickness: readings within lots)", example = "oxide")),

  spread = list(
    title = "SD, SEM or 95% CI: which error bar?", icon = "arrows-up-down",
    idea = "SD describes how variable the measurements are; SEM and the 95% CI describe how precisely you know the mean.",
    body = c("The standard deviation (SD) tells you how spread out the individual values are. It does not get smaller when you collect more data; it settles at the true variability.",
             "The standard error of the mean (SEM = SD / \u221an) tells you how precisely the mean is estimated. It shrinks as n grows, so it always looks smaller than the SD.",
             "The 95% confidence interval (roughly mean \u00b1 2 SEM for moderate n, wider for small n) is the most useful way to show precision. Always say in the legend which one you plotted."),
    demo_note = "The same data with three different error bars. Increase n: the SD stays about the same, the SEM and CI shrink.",
    controls = list(ctl_slider("n", "Sample size n", 3, 100, 8)),
    mistake = "Plotting SEM because it looks tidier, without saying so, so that readers think the data vary less than they do.",
    plotwise = "Plotwise shows SD by default with every data point visible, offers SEM and 95% CI, and writes which one is shown in the figure footnote.",
    quiz = list(q = "Which error bar describes how variable the individual measurements are?",
                options = c("SD", "SEM", "95% confidence interval"), correct = "SD",
                explain = "The SD describes the spread of individual values. SEM and the CI describe uncertainty about the mean and shrink as n grows."),
    refs = c("altman_bland_sd", "motulsky_ib"),
    try = list(label = "Open an example and try the error-bar options on the Graph page", example = "plantgrowth")),

  pvalue = list(
    title = "What a p value tells you (and what it doesn't)", icon = "percent",
    idea = "p is the probability of data at least this extreme if there were truly no effect. It is not the probability that the effect is real.",
    body = c("A p value answers: 'If there were no real difference, how surprising would my result be?' A small p means the data would be unusual if there were no effect.",
             "It does not tell you how big or important the effect is, and it is not the chance that your hypothesis is true. p = 0.04 and p = 0.06 are almost the same evidence.",
             "p values also vary a lot from one repeat of the same experiment to the next, especially with small samples. That is why the size of the effect and its confidence interval matter more."),
    demo_note = "1,000 simulated experiments. With no true effect, p values are spread evenly and about 5% fall below 0.05. With a real effect, how often p < 0.05 is the power.",
    controls = list(ctl_slider("d", "True effect size (Cohen's d)", 0, 1.5, 0, 0.1),
                    ctl_slider("n", "n per group", 3, 50, 10)),
    mistake = "Saying 'p = 0.03, so there is a 97% chance the treatment works', or treating p = 0.051 as 'no effect'.",
    plotwise = "Plotwise reports exact p values together with the effect size and its 95% CI, and its result sentences describe the size of the effect, not just 'significant'.",
    quiz = list(q = "A t test gives p = 0.03. Which statement is correct?",
                options = c("There is a 3% chance the null hypothesis is true",
                            "If there were no real difference, a difference at least this large would occur in about 3% of experiments",
                            "There is a 97% chance the treatment has an effect"),
                correct = "If there were no real difference, a difference at least this large would occur in about 3% of experiments",
                explain = "A p value is calculated assuming no effect. It is not the probability of any hypothesis being true."),
    refs = c("wasserstein2016", "halsey2015", "motulsky_ib"),
    try = list(label = "Open an example and run an analysis", example = "plantgrowth")),

  ci = list(
    title = "Effect sizes and confidence intervals", icon = "ruler-horizontal",
    idea = "Report how big the effect is and how precisely you know it: the estimate with its 95% confidence interval.",
    body = c("An effect size is the size of the difference or relationship, in the original units (e.g. 4.2 g heavier) or standardised (e.g. Cohen's d).",
             "A 95% confidence interval gives the range of effect sizes compatible with your data. If you repeated the experiment many times, about 95% of such intervals would contain the true value.",
             "A narrow interval means a precise estimate; a wide one means you need more data. An interval that includes zero means the data are also compatible with no effect."),
    demo_note = "25 repeats of the same experiment (true difference = 5). Intervals that miss the true value are red. Larger n gives narrower intervals; about 1 in 20 still misses.",
    controls = list(ctl_slider("n", "n per group", 3, 60, 10)),
    mistake = "Reporting only 'p < 0.05' with no estimate of how large the effect is.",
    plotwise = "Every Plotwise result includes an effect size with its 95% CI, and the estimation plot shows the difference with its bootstrap distribution.",
    quiz = list(q = "Which report tells the reader more?",
                options = c("The treatment had a significant effect (p < 0.05)",
                            "Treated plants were 4.2 g heavier (95% CI 1.1 to 7.3 g; p = 0.009)"),
                correct = "Treated plants were 4.2 g heavier (95% CI 1.1 to 7.3 g; p = 0.009)",
                explain = "The second gives the size of the effect, its precision and the evidence, so readers can judge whether it matters."),
    refs = c("cumming2014", "ho2019"),
    try = list(label = "Open an example and look at the effect size and CI", example = "plantgrowth")),

  paired = list(
    title = "Paired or unpaired?", icon = "link",
    idea = "If the same subjects are measured twice (before/after, left/right), analyse the differences within each subject.",
    body = c("Paired data come in matched sets: the same patient before and after treatment, two eyes of one person, littermates split between treatments.",
             "Much of the variation is between subjects. A paired test removes it by looking at each subject's own change, so it is usually far more sensitive.",
             "Using an unpaired test on paired data throws that information away; using a paired test on unrelated groups is simply wrong."),
    demo_note = "The same data analysed both ways. The more alike each subject's two values are (higher correlation), the bigger the advantage of the paired test.",
    controls = list(ctl_slider("r", "How alike each subject's two values are (correlation)", 0, 0.95, 0.7, 0.05)),
    mistake = "Analysing before/after measurements on the same animals with an unpaired t test.",
    plotwise = "Mark a Column table as paired and Plotwise offers the paired t test or Wilcoxon matched-pairs test and draws before-after lines; nested data with the same units in every group are routed to paired tests automatically.",
    quiz = list(q = "12 patients have their blood pressure measured before and after a drug. Which test fits?",
                options = c("Unpaired (Welch) t test", "Paired t test (or Wilcoxon matched-pairs)", "Chi-square test"),
                correct = "Paired t test (or Wilcoxon matched-pairs)",
                explain = "Each patient provides two measurements, so analyse each patient's change."),
    refs = c("motulsky_ib", "altman_psmr"),
    try = list(label = "Open a paired example (two sleep drugs in the same patients)", example = "sleep")),

  normality = list(
    title = "Normal data, skew, outliers and rank tests", icon = "chart-area",
    idea = "t tests and ANOVA assume roughly normal data within groups; strongly skewed data or outliers call for a transformation or a rank-based test.",
    body = c("Many lab measurements are roughly bell-shaped. Others are skewed (a long tail to the right, common for concentrations and times) or contain outliers.",
             "A Q-Q plot shows this best: if the points follow the line, the data are close to normal. Formal tests such as Shapiro-Wilk have little power with small samples and flag trivial departures with large ones, so look at the plot too.",
             "With skewed positive data, analysing log values often helps. Rank-based tests (Mann-Whitney, Kruskal-Wallis) do not assume normality but compare whole distributions rather than means. With large samples (about 50 or more per group) t tests remain reliable unless the skew is extreme."),
    demo_note = "Two groups with the same true shift. Compare the Q-Q plot and how the t test and the rank test behave as the data become skewed or gain an outlier.",
    controls = list(ctl_select("dist", "Shape of the data", c("Normal" = "normal", "Skewed (log-normal)" = "skewed", "Normal with one outlier" = "outlier")),
                    ctl_slider("n", "n per group", 5, 80, 12)),
    mistake = "Running a normality test on each group of n = 4 and trusting 'p > 0.05' as proof of normality.",
    plotwise = "Plotwise checks normality, shows the result as a traffic light, uses rank-based tests when the data are clearly not normal (or log values when that helps), and lets you override with a reason.",
    quiz = list(q = "You have 80 values per group with moderate skew. Is a t test still reasonable?",
                options = c("Yes: with large samples the t test is robust unless the skew is extreme",
                            "No: any departure from normality rules out a t test"),
                correct = "Yes: with large samples the t test is robust unless the skew is extreme",
                explain = "By the central limit theorem, means of large samples are close to normal even when the data are not."),
    refs = c("rochon", "lumley2002", "fay_proschan2010"),
    try = list(label = "Open an example with skewed data (glucose in the Pima study)", example = "pima")),

  multiple = list(
    title = "Many comparisons, more false positives", icon = "layer-group",
    idea = "Each test at p < 0.05 has a 5% false-positive risk; run many and some will be 'significant' by chance alone.",
    body = c("If you compare 20 things that truly do not differ, you expect about one p < 0.05 just by chance. The chance of at least one false positive grows quickly with the number of tests.",
             "Corrections such as Holm or Bonferroni keep the overall false-positive risk at 5% across a family of comparisons. Post-hoc tests after ANOVA (Tukey, Dunnett, Dunn) do this for comparisons between groups.",
             "With many variables (e.g. metabolites or genes), the false discovery rate (Benjamini-Hochberg) controls the expected share of false findings among those you call significant."),
    demo_note = "Probability of at least one false positive when every comparison truly has no effect.",
    controls = list(ctl_slider("k", "Number of independent comparisons", 1, 50, 10)),
    mistake = "Running separate t tests between every pair of groups and reporting the ones with p < 0.05.",
    plotwise = "Plotwise recommends an overall test followed by adjusted pairwise comparisons, and uses the false discovery rate for volcano analyses. The '?' next to each bundle explains why the two parts go together.",
    quiz = list(q = "You run 20 independent tests where nothing truly differs. About how many will have p < 0.05?",
                options = c("None", "About 1", "About 5"), correct = "About 1",
                explain = "20 \u00d7 0.05 = 1. The chance that at least one is 'significant' is about 64%."),
    refs = c("benjamini1995", "holm", "motulsky_ib"),
    try = list(label = "Open a three-group example (ANOVA + Tukey)", example = "plantgrowth")),

  power = list(
    title = "Power and sample size", icon = "bolt",
    idea = "Power is the chance your experiment detects an effect of a given size; plan n before you start.",
    body = c("Power depends on the size of the effect, the variability, the sample size and the significance level. Small studies have low power: they often miss real effects.",
             "Small studies that do find p < 0.05 tend to overestimate the effect, because only the lucky, exaggerated results cross the threshold. This contributes to findings that fail to replicate.",
             "Decide the smallest effect that would matter, estimate the variability from pilot data or the literature, and calculate n for about 80% power before collecting data."),
    demo_note = "Power of a two-sided t test (\u03b1 = 0.05) as n per group increases, for the chosen effect size.",
    controls = list(ctl_slider("d", "Effect size you want to detect (Cohen's d)", 0.2, 2, 0.8, 0.1),
                    ctl_slider("n", "n per group", 2, 100, 10)),
    mistake = "Choosing n = 3 per group because that is what the lab always does, then concluding 'no effect' from p > 0.05.",
    plotwise = "The Sample size module covers common designs (means, proportions, correlation, survival, ANOVA and more) and can be pre-filled from an effect you have observed.",
    quiz = list(q = "A small, underpowered study reports p < 0.05. What is likely true of its effect estimate?",
                options = c("It is probably accurate", "It probably overestimates the true effect", "It probably underestimates the true effect"),
                correct = "It probably overestimates the true effect",
                explain = "With low power, only unusually large estimates reach significance, so published effects from small studies tend to be inflated."),
    refs = c("button2013", "cohen1988"),
    try = list(label = "Open the Sample size calculator", action = "power")),

  graphs = list(
    title = "Show the data, not just bars", icon = "chart-column",
    idea = "Bar graphs of means hide the distribution and the sample size; show every point.",
    body = c("Very different data sets can have the same mean and SD. A bar with an error bar hides whether the data are symmetric, have two subgroups, or are driven by one outlier.",
             "Dot plots (with mean or median), box plots and violin plots show the distribution. With small samples, show every point.",
             "When there are several measurements per unit, a SuperPlot shows each measurement coloured by its unit and the unit means used for the statistics."),
    demo_note = "Four data sets with exactly the same mean and SD (n = 12 each). The bar graph cannot tell them apart; the dot plot can.",
    controls = list(ctl_select("view", "Graph", c("Bar \u00b1 SD" = "bar", "Every point" = "dots"))),
    mistake = "Showing a bar \u00b1 SEM for n = 4 per group.",
    plotwise = "Plotwise's default graphs show every data point, offer box, violin and SuperPlots, and add significance brackets from the analysis you ran.",
    quiz = list(q = "Why can a bar graph of means mislead?",
                options = c("It hides how the individual values are distributed", "Bars are hard to colour", "Means cannot be shown as bars"),
                correct = "It hides how the individual values are distributed",
                explain = "Data with outliers, subgroups or skew can give the same bar; showing the points reveals them."),
    refs = c("weissgerber2015", "lord2020"),
    try = list(label = "Open an example and choose a graph type", example = "plantgrowth"))
)

# Run an expression with a fixed seed and restore the user's random-number state afterwards
learn_with_seed <- function(seed, expr) {
  had <- exists(".Random.seed", envir = globalenv())
  old <- if (had) get(".Random.seed", envir = globalenv()) else NULL
  on.exit(if (had) assign(".Random.seed", old, envir = globalenv()) else if (exists(".Random.seed", envir = globalenv())) rm(".Random.seed", envir = globalenv()))
  set.seed(seed)
  force(expr)
}

learn_theme <- function() ggplot2::theme_classic(base_size = 13) +
  ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 13), legend.position = "bottom")

# Default parameter values for a lesson's demo
learn_defaults <- function(id) {
  ctl <- LESSONS[[id]]$controls
  stats::setNames(lapply(ctl, function(c) if (c$kind == "slider") c$value else unname(c$selected)), vapply(ctl, `[[`, "", "id"))
}

# Run a lesson's demo. Returns list(plot = ggplot, text = character()).
learn_demo <- function(id, p = list(), seed = 1) {
  p <- utils::modifyList(learn_defaults(id), p)
  learn_with_seed(seed, switch(id,
    units = demo_units(p), spread = demo_spread(p), pvalue = demo_pvalue(p), ci = demo_ci(p),
    paired = demo_paired(p), normality = demo_normality(p), multiple = demo_multiple(p),
    power = demo_power(p), graphs = demo_graphs(p), stop("Unknown lesson: ", id)))
}

pct <- function(x) sprintf("%.0f%%", 100 * x)

demo_units <- function(p, nsim = 400) {
  k <- p$units; m <- p$subs; icc <- p$icc
  sim <- vapply(seq_len(nsim), function(i) {
    u <- stats::rnorm(2 * k, 0, sqrt(icc)); y <- rep(u, each = m) + stats::rnorm(2 * k * m, 0, sqrt(1 - icc))
    g <- rep(1:2, each = k * m); um <- tapply(y, rep(seq_len(2 * k), each = m), mean)
    c(naive = stats::t.test(y[g == 1], y[g == 2])$p.value < 0.05,
      unit = stats::t.test(um[1:k], um[k + 1:k])$p.value < 0.05)
  }, logical(2))
  fp <- rowMeans(sim)
  d <- data.frame(Approach = factor(c(sprintf("All %d measurements\nas if independent", 2 * k * m), sprintf("One mean per unit\n(n = %d per group)", k)),
                                    levels = c(sprintf("All %d measurements\nas if independent", 2 * k * m), sprintf("One mean per unit\n(n = %d per group)", k))),
                  FP = unname(fp))
  pl <- ggplot2::ggplot(d, ggplot2::aes(Approach, FP, fill = Approach)) + ggplot2::geom_col(width = 0.55, show.legend = FALSE) +
    ggplot2::geom_hline(yintercept = 0.05, linetype = "dashed") +
    ggplot2::annotate("text", x = 0.45, y = 0.05, label = "5% (correct)", vjust = -0.5, hjust = 0, size = 3.6) +
    ggplot2::geom_text(ggplot2::aes(label = pct(FP)), vjust = -0.4, size = 4.5) +
    ggplot2::scale_fill_manual(values = c("#D55E00", "#0072B2")) +
    ggplot2::scale_y_continuous(labels = function(x) paste0(100 * x, "%"), limits = c(0, max(0.12, max(fp) * 1.15)), expand = c(0, 0)) +
    ggplot2::labs(x = NULL, y = "False-positive rate", title = sprintf("No true effect: %d simulated experiments", nsim)) + learn_theme()
  list(plot = pl, text = c(sprintf("Counting all measurements as independent gave p < 0.05 in %s of experiments; one value per unit gave %s.", pct(fp[1]), pct(fp[2])),
                           if (fp[1] > 0.1) "The more alike measurements within a unit are, and the more you take per unit, the worse pseudoreplication gets." else "With little similarity within units the problem is small, but you rarely know that in advance."))
}

demo_spread <- function(p) {
  n <- p$n; x <- stats::rnorm(n, 50, 10); m <- mean(x); s <- stats::sd(x); se <- s / sqrt(n); h <- stats::qt(0.975, n - 1) * se
  bars <- data.frame(Type = factor(c("SD", "SEM", "95% CI"), levels = c("SD", "SEM", "95% CI")), lo = m - c(s, se, h), hi = m + c(s, se, h))
  pts <- data.frame(Type = factor(rep(c("SD", "SEM", "95% CI"), each = n), levels = levels(bars$Type)), y = rep(x, 3))
  pl <- ggplot2::ggplot() + ggplot2::geom_jitter(data = pts, ggplot2::aes(Type, y), width = 0.12, height = 0, colour = "grey55", size = 2) +
    ggplot2::geom_errorbar(data = bars, ggplot2::aes(Type, ymin = lo, ymax = hi, colour = Type), width = 0.3, linewidth = 1.1, show.legend = FALSE) +
    ggplot2::geom_point(data = bars, ggplot2::aes(Type, (lo + hi) / 2), size = 3.5) +
    ggplot2::scale_colour_manual(values = c("#0072B2", "#D55E00", "#009E73")) +
    ggplot2::labs(x = NULL, y = "Measurement", title = sprintf("The same %d values, three error bars", n)) + learn_theme()
  list(plot = pl, text = sprintf("SD = %.1f (true value 10)  \u2022  SEM = %.1f  \u2022  95%% CI = %.1f to %.1f  (mean %.1f)", s, se, m - h, m + h, m))
}

# fast two-sample Welch p values for many simulated experiments (rows = experiments)
welch_p_matrix <- function(a, b) {
  na <- ncol(a); nb <- ncol(b); va <- apply(a, 1, stats::var); vb <- apply(b, 1, stats::var)
  se2 <- va / na + vb / nb; t <- (rowMeans(b) - rowMeans(a)) / sqrt(se2)
  df <- se2^2 / ((va / na)^2 / (na - 1) + (vb / nb)^2 / (nb - 1))
  2 * stats::pt(-abs(t), df)
}

demo_pvalue <- function(p, nsim = 1000) {
  n <- p$n; d <- p$d
  a <- matrix(stats::rnorm(nsim * n), nsim); b <- matrix(stats::rnorm(nsim * n, d), nsim)
  pv <- welch_p_matrix(a, b); sig <- mean(pv < 0.05)
  pl <- ggplot2::ggplot(data.frame(p = pv), ggplot2::aes(p, fill = p < 0.05)) +
    ggplot2::geom_histogram(breaks = seq(0, 1, 0.05), colour = "white", show.legend = FALSE) +
    ggplot2::scale_fill_manual(values = c(`TRUE` = "#D55E00", `FALSE` = "#9AA8BC")) +
    ggplot2::labs(x = "p value", y = "Number of experiments", title = sprintf("p values from %d experiments (d = %.1f, n = %d per group)", nsim, d, n)) + learn_theme()
  list(plot = pl, text = c(sprintf("%s of experiments gave p < 0.05.", pct(sig)),
                           if (d == 0) "There is no true effect, so these are all false positives: close to 5%, as designed." else sprintf("There is a real effect, so this is the power. The other %s of experiments missed it.", pct(1 - sig)),
                           sprintf("Middle 80%% of p values: %.3f to %.3f; the same experiment can give very different p values.", stats::quantile(pv, 0.1), stats::quantile(pv, 0.9))))
}

demo_ci <- function(p, reps = 25, true_diff = 5) {
  n <- p$n
  ci <- t(vapply(seq_len(reps), function(i) { a <- stats::rnorm(n, 50, 10); b <- stats::rnorm(n, 50 + true_diff, 10); tt <- stats::t.test(b, a); c(mean(b) - mean(a), tt$conf.int) }, numeric(3)))
  d <- data.frame(Rep = seq_len(reps), est = ci[, 1], lo = ci[, 2], hi = ci[, 3]); d$miss <- d$lo > true_diff | d$hi < true_diff
  pl <- ggplot2::ggplot(d, ggplot2::aes(y = Rep, x = est, colour = miss)) +
    ggplot2::geom_vline(xintercept = true_diff, linetype = "dashed") + ggplot2::geom_vline(xintercept = 0, colour = "grey70") +
    ggplot2::geom_errorbar(ggplot2::aes(xmin = lo, xmax = hi), width = 0.4, orientation = "y") + ggplot2::geom_point(size = 2) +
    ggplot2::scale_colour_manual(values = c(`FALSE` = "#0072B2", `TRUE` = "#D55E00"), guide = "none") +
    ggplot2::labs(x = "Difference between groups (true value = 5)", y = "Repeat of the experiment", title = sprintf("95%% CIs from %d repeats (n = %d per group)", reps, n)) + learn_theme()
  list(plot = pl, text = c(sprintf("%d of %d intervals contain the true difference; %d include zero.", sum(!d$miss), reps, sum(d$lo <= 0 & d$hi >= 0)),
                           sprintf("Typical interval width: %.1f units.", stats::median(d$hi - d$lo))))
}

demo_paired <- function(p, n = 10, effect = 5) {
  r <- p$r; before <- stats::rnorm(n, 50, 10); after <- 50 + effect + r * (before - 50) + sqrt(1 - r^2) * stats::rnorm(n, 0, 10)
  pu <- stats::t.test(after, before)$p.value; pp <- stats::t.test(after, before, paired = TRUE)$p.value
  d <- data.frame(id = factor(rep(seq_len(n), 2)), time = factor(rep(c("Before", "After"), each = n), levels = c("Before", "After")), y = c(before, after))
  pl <- ggplot2::ggplot(d, ggplot2::aes(time, y, group = id)) + ggplot2::geom_line(colour = "grey60") + ggplot2::geom_point(size = 2.5, colour = "#0072B2") +
    ggplot2::labs(x = NULL, y = "Measurement", title = sprintf("%d subjects measured twice (true change = +%d)", n, effect)) + learn_theme()
  list(plot = pl, text = c(sprintf("Unpaired (Welch) t test: p = %s  \u2022  Paired t test: p = %s", format.pval(pu, digits = 2, eps = 1e-4), format.pval(pp, digits = 2, eps = 1e-4)),
                           sprintf("Correlation in this sample: %.2f (small samples vary around the slider value). The paired test uses each subject as their own control.", stats::cor(before, after))))
}

demo_normality <- function(p, shift = 0.6) {
  n <- p$n
  gen <- function(mu) switch(p$dist, normal = stats::rnorm(n, mu), skewed = exp(stats::rnorm(n, mu * 0.8)), outlier = c(stats::rnorm(n - 1, mu), mu + 6))
  a <- gen(0); b <- gen(shift)
  res <- c(a - mean(a), b - mean(b)); sw <- if (length(res) >= 3 && length(res) <= 5000) stats::shapiro.test(res)$p.value else NA
  pt <- stats::t.test(b, a)$p.value; pm <- suppressWarnings(stats::wilcox.test(b, a)$p.value)
  plog <- if (all(c(a, b) > 0)) stats::t.test(log(b), log(a))$p.value else NA
  qq <- data.frame(res = sort(res), theo = stats::qnorm(stats::ppoints(length(res))))
  pl <- ggplot2::ggplot(qq, ggplot2::aes(theo, res)) + ggplot2::geom_abline(slope = stats::sd(res), intercept = 0, colour = "grey50", linetype = "dashed") +
    ggplot2::geom_point(colour = "#0072B2", size = 2) +
    ggplot2::labs(x = "Expected if normal", y = "Observed residuals", title = "Q-Q plot: points on the line = normal") + learn_theme()
  list(plot = pl, text = c(sprintf("Shapiro-Wilk p = %s (small p = evidence against normality)", format.pval(sw, digits = 2, eps = 1e-4)),
                           sprintf("Welch t test p = %s  \u2022  Mann-Whitney p = %s%s", format.pval(pt, digits = 2, eps = 1e-4), format.pval(pm, digits = 2, eps = 1e-4),
                                   if (p$dist == "skewed" && is.finite(plog)) sprintf("  \u2022  t test on log values p = %s", format.pval(plog, digits = 2, eps = 1e-4)) else "")))
}

demo_multiple <- function(p, alpha = 0.05) {
  k <- p$k; ks <- 1:50
  d <- rbind(data.frame(k = ks, prob = 1 - (1 - alpha)^ks, Approach = "No correction"),
             data.frame(k = ks, prob = 1 - (1 - alpha / ks)^ks, Approach = "Bonferroni / Holm"))
  pl <- ggplot2::ggplot(d, ggplot2::aes(k, prob, colour = Approach)) + ggplot2::geom_line(linewidth = 1.1) +
    ggplot2::geom_vline(xintercept = k, linetype = "dotted") + ggplot2::geom_hline(yintercept = alpha, linetype = "dashed", colour = "grey50") +
    ggplot2::scale_colour_manual(values = c("No correction" = "#D55E00", "Bonferroni / Holm" = "#0072B2")) +
    ggplot2::scale_y_continuous(labels = function(x) paste0(100 * x, "%"), limits = c(0, 1)) +
    ggplot2::labs(x = "Number of comparisons", y = "Chance of \u2265 1 false positive", colour = NULL, title = "When nothing truly differs") + learn_theme()
  list(plot = pl, text = c(sprintf("With %d comparisons and no correction: %s chance of at least one false positive; about %.1f expected.", k, pct(1 - (1 - alpha)^k), k * alpha),
                           sprintf("With Bonferroni/Holm: at most %s.", pct(1 - (1 - alpha / k)^k))))
}

demo_power <- function(p) {
  d <- p$d; n <- p$n; ns <- 2:100
  pw <- vapply(ns, function(m) stats::power.t.test(n = m, delta = d, sd = 1)$power, 0)
  now <- stats::power.t.test(n = n, delta = d, sd = 1)$power
  need <- ceiling(stats::power.t.test(power = 0.8, delta = d, sd = 1)$n)
  pl <- ggplot2::ggplot(data.frame(n = ns, power = pw), ggplot2::aes(n, power)) + ggplot2::geom_line(linewidth = 1.1, colour = "#0072B2") +
    ggplot2::geom_hline(yintercept = 0.8, linetype = "dashed", colour = "grey50") + ggplot2::geom_point(data = data.frame(n = n, power = now), size = 4, colour = "#D55E00") +
    ggplot2::scale_y_continuous(labels = function(x) paste0(100 * x, "%"), limits = c(0, 1)) +
    ggplot2::labs(x = "n per group", y = "Power", title = sprintf("Two-group t test, effect size d = %.1f", d)) + learn_theme()
  list(plot = pl, text = c(sprintf("With n = %d per group the power is %s: the study would miss a real effect of this size %s of the time.", n, pct(now), pct(1 - now)),
                           sprintf("About %d per group gives 80%% power for d = %.1f.", need, d)))
}

demo_graphs <- function(p, n = 12) {
  std <- function(x) 50 + 10 * (x - mean(x)) / stats::sd(x)
  sets <- list(`Symmetric` = stats::rnorm(n), `Two subgroups` = c(stats::rnorm(n / 2, -1, 0.2), stats::rnorm(n / 2, 1, 0.2)),
               `One outlier` = c(stats::rnorm(n - 1, 0, 0.4), 4), `Skewed` = exp(stats::rnorm(n, 0, 0.9)))
  d <- do.call(rbind, lapply(names(sets), function(k) data.frame(Set = k, y = std(sets[[k]]))))
  d$Set <- factor(d$Set, levels = names(sets))
  base <- ggplot2::ggplot(d, ggplot2::aes(Set, y)) + ggplot2::labs(x = NULL, y = "Measurement") + learn_theme()
  pl <- if (p$view == "bar") base + ggplot2::stat_summary(fun = mean, geom = "col", fill = "#9DB4E3", width = 0.6) +
      ggplot2::stat_summary(fun.data = function(y) data.frame(y = mean(y), ymin = mean(y) - stats::sd(y), ymax = mean(y) + stats::sd(y)), geom = "errorbar", width = 0.25) +
      ggplot2::labs(title = "Bar \u00b1 SD: all four look identical")
    else base + ggplot2::geom_jitter(width = 0.12, height = 0, size = 2.4, colour = "#0072B2") +
      ggplot2::stat_summary(fun = mean, geom = "crossbar", width = 0.45, linewidth = 0.4) + ggplot2::labs(title = "Every point: four different stories")
  list(plot = pl, text = "Each data set has mean 50 and SD 10 exactly.")
}
