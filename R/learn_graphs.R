# Learn: graphs explained ------------------------------------------------------------------
# Two parts, both pure R (no Shiny):
#  1. GRAPH_IDEAS: ten ideas that sit behind many graphs (show the data, bins and smoothing,
#     log axes, where an axis starts, heatmap scaling, two y-axes, colour, overplotting,
#     correlation vs agreement, PCA scaling). Each has a small simulation (graph_idea_demo()).
#  2. GRAPH_CONCEPTS: one card for every graph in the plot gallery (plot_gallery_start_meta()),
#     keyed like the gallery ("table type:graph id"): what it shows, how to read it, when to use
#     it, what to watch out for and the analysis that goes with it.
# Sources are keys in REFS. Advice without a single authoritative source is labelled as a
# Plotwise convention in the text.

# 1. Graph ideas ------------------------------------------------------------------------------

# Control constructors (same shape as ctl_slider / ctl_select in R/learn.R; defined here because files may be sourced in any order)
gi_slider <- function(id, label, min, max, value, step = 1) list(kind = "slider", id = id, label = label, min = min, max = max, value = value, step = step)
gi_select <- function(id, label, choices, selected = choices[[1]]) list(kind = "select", id = id, label = label, choices = choices, selected = selected)

GRAPH_IDEAS <- list(
  show_data = list(
    title = "Show the data, not just a summary", icon = "braille",
    idea = "Very different data sets can give the same bar. Showing every value (or its distribution) lets readers judge the result themselves.",
    body = c("A bar shows one number per group, usually the mean. It hides how many values there are, whether they are skewed, whether there are outliers and whether the groups contain subgroups.",
             "With small samples (fewer than about 15 values per group) show every point, with the mean or median and an error bar on top. With larger samples a box plot, violin or raincloud shows the shape without drawing thousands of points."),
    controls = list(gi_select("shape", "How the values are spread", c("Symmetric" = "normal", "Skewed" = "skew", "Two subgroups" = "bimodal", "One outlier" = "outlier"))),
    dos = c("Show individual values for small n.", "Say in the legend what the centre line and the error bar are.", "For data with a unit hierarchy (cells within animals), use a SuperPlot."),
    donts = c("Do not use a bar of means \u00b1 SEM as the only display for n < 15.", "Do not hide the sample size."),
    refs = c("weissgerber2015", "streit2014", "lord2020"),
    graphs = c("column:dot", "column:beeswarm", "column:box", "column:raincloud", "nested:superplot")),

  bins = list(
    title = "Bin width and smoothing change the shape", icon = "chart-area",
    idea = "Histograms, density curves, violins and ridgelines all depend on a smoothing choice. Too little smoothing shows noise; too much hides real features.",
    body = c("A histogram groups values into bins. Wide bins can merge two peaks into one; narrow bins make random noise look like structure.",
             "Density curves, violins and ridgelines use a kernel 'bandwidth' instead of bins. The same trade-off applies. With fewer than about 20 values per group, the shape is mostly guesswork: show the points instead."),
    controls = list(gi_slider("bw", "Smoothing (bandwidth multiplier)", 0.2, 3, 1, 0.1), gi_slider("n", "Values per group", 10, 300, 60, 10)),
    dos = c("Try a few bin widths or bandwidths before deciding what the shape is.", "Show the raw points with small samples."),
    donts = c("Do not read 'two peaks' from a violin of 10 values.", "Do not smooth across a natural boundary (for example below zero for concentrations) without saying so."),
    refs = c("hintze1998", "allen2021", "cleveland1985"),
    graphs = c("column:violin", "column:raincloud", "column:ridgeline", "column:ecdf", "xy:density_2d")),

  log_axis = list(
    title = "Linear or logarithmic axis?", icon = "arrow-up-right-dots",
    idea = "When values span several orders of magnitude, or effects are multiplicative (fold changes, concentrations, counts that grow), a log axis shows them fairly.",
    body = c("On a linear axis, a doubling from 1 to 2 looks tiny next to a doubling from 100 to 200, although both are the same relative change. On a log axis equal ratios take equal space.",
             "Fold changes are best shown on a log2 scale: a two-fold rise (+1) and a two-fold fall (-1) are then the same distance from 'no change' (0). On a linear scale a halving (0.5) looks much smaller than a doubling (2)."),
    controls = list(gi_select("scale", "Y axis", c("Linear" = "linear", "Log10" = "log"))),
    dos = c("Use a log axis for concentrations, titres, gene expression and fold changes.", "Label ticks with the original values (1, 10, 100), not their logs, unless the axis title says 'log2'."),
    donts = c("Do not draw bars on a log axis: a bar's length has no meaning there.", "Do not put zeros on a log axis; say how they were handled."),
    refs = c("cleveland1985", "cleveland1984"),
    graphs = c("xy:dose_curve", "multivariable:volcano", "column:dot")),

  baseline = list(
    title = "Where should the axis start?", icon = "ruler-vertical",
    idea = "Bars and areas encode a value by their length, so they must start at zero. Points and lines encode position, so their axis can start where the data are.",
    body = c("Readers compare bar lengths. If the axis starts at 90, a bar of 95 looks five times longer than a bar of 91, although the difference is about 4%.",
             "Dot plots, box plots and line graphs are read by position, so a zoomed axis is fine as long as it is clearly labelled. A broken axis is a last resort and must be marked."),
    controls = list(gi_select("start", "Y axis starts at", c("Zero" = "zero", "Just below the data" = "data"))),
    dos = c("Start bar and area charts at zero.", "Use a dot or box plot when the interesting range is far from zero."),
    donts = c("Do not truncate a bar chart's axis to make a difference look larger.", "Do not use a broken axis without a visible break mark."),
    refs = c("cleveland1984", "cleveland1985"),
    graphs = c("column:bar", "grouped:grouped_bar", "column:lollipop", "xy:area")),

  heat_scale = list(
    title = "Heatmaps: what does the colour mean?", icon = "table-cells",
    idea = "A heatmap colour can show the raw value or a value scaled within each row. The two answer different questions.",
    body = c("With raw values, the most abundant variables dominate and the others look flat. Scaling each row to a z score (mean 0, SD 1) shows which samples are high or low for every variable, but hides how abundant each variable is.",
             "Clustering reorders rows and columns so that similar ones sit together. The tree depends on the distance and linkage chosen and on the scaling. Clustering is a description, not a test: it will find clusters even in random data."),
    controls = list(gi_select("scale", "Colour shows", c("Raw values" = "raw", "Row z scores" = "z"))),
    dos = c("Say in the legend whether rows were scaled and how samples were ordered.", "Use a diverging palette (blue-white-red) for z scores and a sequential one for raw values."),
    donts = c("Do not read significance into a cluster without a test.", "Do not use a rainbow palette."),
    refs = c("eisen1998", "wong_colour"),
    graphs = c("multivariable:heatmap", "multivariable:corr_heatmap", "grouped:grouped_heatmap")),

  dual_axis = list(
    title = "Two y-axes can tell any story", icon = "arrows-left-right",
    idea = "With two y-axes, the author chooses both ranges, so the lines can be made to cross, overlap or diverge at will.",
    body = c("A second y-axis puts two variables with different units on one graph. Because each axis can be stretched independently, the apparent relationship between the lines is set by the axis limits, not by the data.",
             "Two panels stacked with a shared x axis, or both variables converted to a common scale (percent of baseline, z scores), are usually clearer. If you do use two axes, colour each axis like its line. (Plotwise convention, following Cleveland's advice on graphical perception.)"),
    controls = list(gi_slider("stretch", "Right axis range (multiplier)", 0.3, 3, 1, 0.1)),
    dos = c("Prefer two aligned panels.", "Colour each axis like its line and label both units."),
    donts = c("Do not read a correlation from where two lines cross on a dual-axis graph."),
    refs = c("cleveland1984", "cleveland1985"),
    graphs = c("xy:dual_y", "xy:line")),

  colour = list(
    title = "Colour that everyone can read", icon = "palette",
    idea = "About 1 in 12 men and 1 in 200 women have a colour vision deficiency, most often red-green. Choose palettes that stay distinct for them and in greyscale.",
    body = c("Red and green, the most common pair in biology figures, look alike to many readers. Rainbow palettes also have uneven brightness, so some steps look like sharp boundaries and others vanish.",
             "Use a colour-blind-safe palette (Okabe-Ito for groups, viridis for continuous values), add a second cue such as shape or pattern, and check how the figure looks in greyscale, which is how many printouts are read."),
    controls = list(gi_select("pal", "Palette", c("Okabe-Ito (colour-blind safe)" = "oi", "Red / green / rainbow" = "rg")), gi_select("grey", "Show as", c("Colour" = "colour", "Greyscale" = "grey"))),
    dos = c("Use Okabe-Ito or viridis.", "Add shapes, line types or patterns as a second cue."),
    donts = c("Do not rely on red versus green alone.", "Do not use a rainbow scale for continuous values."),
    refs = c("wong_colour"),
    graphs = c("grouped:grouped_dot", "multivariable:heatmap", "contingency:stacked_bar")),

  overplot = list(
    title = "Too many points on top of each other", icon = "circle-nodes",
    idea = "When many values are the same or close, points hide each other and the plot shows fewer data than it contains.",
    body = c("In a dot plot, tied values sit on top of each other. In a scatter plot of thousands of points the middle becomes a solid blob, and the densest region looks no denser than the edges.",
             "Spread the points (jitter or a beeswarm), make them partly transparent, or switch to a summary of the distribution (box, violin, 2D density contours)."),
    controls = list(gi_select("fix", "Display", c("Plain points" = "plain", "Jitter + transparency" = "jitter", "Beeswarm" = "swarm"))),
    dos = c("Use a beeswarm for up to a few hundred points per group.", "Use transparency or 2D density for thousands of points."),
    donts = c("Do not jitter along the measured axis: only spread sideways."),
    refs = c("cleveland1985", "weissgerber2015"),
    graphs = c("column:beeswarm", "column:dot", "xy:density_2d", "xy:scatter")),

  agreement = list(
    title = "Correlation is not agreement", icon = "equals",
    idea = "Two methods can be almost perfectly correlated and still disagree badly. Agreement needs a Bland-Altman plot, not a correlation.",
    body = c("A correlation measures whether two measurements rise together, not whether they give the same value. A new method that always reads 20% high has r close to 1.",
             "The Bland-Altman plot shows the difference between the methods against their mean. The average difference is the bias, and the 95% limits of agreement show how far apart the two methods will usually be for one sample."),
    controls = list(gi_slider("bias", "Proportional bias of method B (%)", 0, 40, 20, 5)),
    dos = c("Report the bias and the 95% limits of agreement.", "Decide in advance how large a difference would matter."),
    donts = c("Do not use r or a paired t test alone to show that two methods agree."),
    refs = c("bland_altman1986", "bland_altman1999"),
    graphs = c("column:bland_altman", "xy:scatter")),

  pca_scale = list(
    title = "PCA: scale the variables first", icon = "compass",
    idea = "PCA finds the directions with the most variance. Without scaling, a variable measured in large units dominates simply because its numbers are bigger.",
    body = c("If one variable is in micrograms (values in thousands) and another in grams (values below 1), unscaled PCA will make the first component almost equal to the large-unit variable.",
             "Standardising each variable (mean 0, SD 1) gives them equal weight. Report the percentage of variance each component explains; two components that explain 30% leave most of the variation unseen. PCA is unsupervised: separation of groups on a scores plot is a description, not a test."),
    controls = list(gi_select("scale", "Variables", c("Standardised" = "scaled", "Raw units" = "raw"))),
    dos = c("Standardise variables with different units.", "Show the variance explained on each axis."),
    donts = c("Do not claim that groups 'differ' from a PCA plot alone."),
    refs = c("jolliffe", "gabriel1971", "cattell1966"),
    graphs = c("multivariable:pca_scores", "multivariable:pca_biplot", "multivariable:pca_scree", "multivariable:pca_loadings"))
)

graph_idea_defaults <- function(id) {
  ctl <- GRAPH_IDEAS[[id]]$controls
  stats::setNames(lapply(ctl, function(c) if (c$kind == "slider") c$value else unname(c$selected[[1]] %||% c$choices[[1]])), vapply(ctl, `[[`, "", "id"))
}

# Run a graph idea's demo. Returns list(plot = ggplot, text = character()).
graph_idea_demo <- function(id, p = list(), seed = 1) {
  p <- utils::modifyList(graph_idea_defaults(id), p)
  learn_with_seed(seed, switch(id,
    show_data = gdemo_show_data(p), bins = gdemo_bins(p), log_axis = gdemo_log(p), baseline = gdemo_baseline(p),
    heat_scale = gdemo_heat(p), dual_axis = gdemo_dual(p), colour = gdemo_colour(p), overplot = gdemo_overplot(p),
    agreement = gdemo_agreement(p), pca_scale = gdemo_pca(p), stop("Unknown graph idea: ", id)))
}

OKABE_ITO <- c("#E69F00", "#56B4E9", "#009E73", "#F0E442", "#0072B2", "#D55E00", "#CC79A7", "#000000")

gdemo_values <- function(shape, n = 12, mean = 10) {
  x <- switch(shape,
    normal = stats::rnorm(n, mean, 2),
    skew = mean - 3 + stats::rexp(n, 1 / 3),
    bimodal = c(stats::rnorm(ceiling(n / 2), mean - 3.2, 0.7), stats::rnorm(floor(n / 2), mean + 3.2, 0.7)),
    outlier = c(stats::rnorm(n - 1, mean - 1, 0.9), mean + 10))
  mean + (x - mean(x))   # identical mean in every case
}

gdemo_show_data <- function(p) {
  a <- gdemo_values("normal"); b <- gdemo_values(p$shape)
  d <- data.frame(Group = rep(c("Control", "Treated"), each = 12), Value = c(a, b))
  sm <- stats::aggregate(Value ~ Group, d, function(v) c(m = mean(v), s = stats::sd(v) / sqrt(length(v))))
  sm <- data.frame(Group = sm$Group, m = sm$Value[, "m"], s = sm$Value[, "s"])
  bar <- ggplot2::ggplot(sm, ggplot2::aes(Group, m)) + ggplot2::geom_col(fill = "grey70", width = 0.6) +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = m - s, ymax = m + s), width = 0.2) + ggplot2::labs(title = "Bar \u00b1 SEM", x = NULL, y = "Value") + learn_theme()
  dots <- ggplot2::ggplot(d, ggplot2::aes(Group, Value)) + ggplot2::geom_jitter(width = 0.12, height = 0, size = 2.4, colour = OKABE_ITO[5], alpha = 0.8) +
    ggplot2::stat_summary(fun = mean, geom = "crossbar", width = 0.4, linewidth = 0.4) + ggplot2::labs(title = "Every value + mean", x = NULL, y = "Value") + learn_theme()
  list(plot = patchwork::wrap_plots(bar, dots, nrow = 1),
       text = c("Both groups have exactly the same mean in every setting, so the bars never change.",
                switch(p$shape, normal = "Here the treated values are spread like the control values.",
                       skew = "The treated values are skewed: most are below the mean and a few are far above it. The bar hides this.",
                       bimodal = "The treated group is really two subgroups and almost no value is near the mean. The bar suggests a typical value that does not exist.",
                       outlier = "One extreme value pulls the treated mean up. Without the points you cannot see that one value drives the result.")))
}

gdemo_bins <- function(p) {
  n <- round(p$n); x <- c(stats::rnorm(ceiling(n * 0.6), 10, 1.2), stats::rnorm(floor(n * 0.4), 15, 1.2))
  d <- data.frame(x = x); bw <- stats::bw.nrd0(x) * p$bw
  binw <- 1.5 * p$bw
  h <- ggplot2::ggplot(d, ggplot2::aes(x)) + ggplot2::geom_histogram(binwidth = binw, fill = OKABE_ITO[2], colour = "white", boundary = 0) +
    ggplot2::labs(title = sprintf("Histogram (bin width %.1f)", binw), x = "Value", y = "Count") + learn_theme()
  k <- ggplot2::ggplot(d, ggplot2::aes(x)) + ggplot2::geom_density(bw = bw, fill = OKABE_ITO[1], alpha = 0.5) + ggplot2::geom_rug(alpha = 0.4) +
    ggplot2::labs(title = sprintf("Density (bandwidth %.2f)", bw), x = "Value", y = "Density") + learn_theme()
  list(plot = patchwork::wrap_plots(h, k, nrow = 1),
       text = c("The data come from two groups, centred at 10 and 15.",
                if (p$bw >= 2) "With this much smoothing the two peaks merge into one broad hump."
                else if (p$bw <= 0.4) "With this little smoothing, random gaps look like extra peaks."
                else "At this setting both peaks are visible.",
                if (n < 30) sprintf("With only %d values, the shape changes a lot between random samples: press 'New random sample'.", n) else NULL))
}

gdemo_log <- function(p) {
  d <- data.frame(Group = rep(c("A", "B", "C"), each = 8), Value = c(stats::rlnorm(8, log(3), 0.5), stats::rlnorm(8, log(30), 0.5), stats::rlnorm(8, log(300), 0.5)))
  g <- ggplot2::ggplot(d, ggplot2::aes(Group, Value)) + ggplot2::geom_jitter(width = 0.1, height = 0, size = 2.4, colour = OKABE_ITO[5]) +
    ggplot2::stat_summary(fun = function(v) exp(mean(log(v))), geom = "crossbar", width = 0.4, linewidth = 0.4) + ggplot2::labs(x = NULL, y = "Concentration") + learn_theme()
  if (p$scale == "log") g <- g + ggplot2::scale_y_log10() + ggplot2::labs(title = "Log10 axis: each group's spread is visible")
  else g <- g + ggplot2::labs(title = "Linear axis: A and B are squashed at the bottom")
  list(plot = g, text = c("Each group is ten times higher than the previous one, and within each group the values vary by the same relative amount.",
                          if (p$scale == "log") "On the log axis the three groups look alike in spread, which is true in relative terms. The centre line is the geometric mean."
                          else "On the linear axis group C's spread dominates, and A looks like a flat line, although its relative variation is just as large."))
}

gdemo_baseline <- function(p) {
  d <- data.frame(Group = c("Control", "Drug"), Value = c(91, 95))
  g <- ggplot2::ggplot(d, ggplot2::aes(Group, Value)) + ggplot2::geom_col(fill = c("grey60", OKABE_ITO[6]), width = 0.55) + ggplot2::labs(x = NULL, y = "Viability (%)") + learn_theme()
  g <- if (p$start == "zero") g + ggplot2::coord_cartesian(ylim = c(0, 100)) + ggplot2::labs(title = "Axis from zero")
       else g + ggplot2::coord_cartesian(ylim = c(90, 96)) + ggplot2::labs(title = "Axis from 90")
  list(plot = g, text = c("The values are 91% and 95%: a difference of 4 percentage points.",
                          if (p$start == "zero") "From zero, the bar lengths are in the true ratio (95/91 \u2248 1.04)."
                          else "From 90, the drug bar is five times longer than the control bar, which exaggerates the difference. Use a dot plot if you want to zoom in."))
}

gdemo_heat <- function(p) {
  genes <- c("Abundant gene", "Medium gene", "Rare gene 1", "Rare gene 2")
  base <- c(5000, 400, 12, 6); eff <- c(1.1, 1.6, 3, 0.4)
  smp <- paste0(rep(c("Ctl", "Trt"), each = 4), 1:4)
  M <- t(vapply(seq_along(genes), function(i) base[i] * c(rep(1, 4), rep(eff[i], 4)) * exp(stats::rnorm(8, 0, 0.12)), numeric(8)))
  dimnames(M) <- list(genes, smp)
  V <- if (p$scale == "z") t(scale(t(M))) else M
  d <- data.frame(Gene = factor(rep(genes, 8), levels = rev(genes)), Sample = factor(rep(smp, each = 4), levels = smp), v = as.vector(V))
  g <- ggplot2::ggplot(d, ggplot2::aes(Sample, Gene, fill = v)) + ggplot2::geom_tile(colour = "white") + ggplot2::labs(x = NULL, y = NULL) + learn_theme() +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1), legend.position = "right")
  g <- if (p$scale == "z") g + ggplot2::scale_fill_gradient2(low = "#2166AC", mid = "white", high = "#B2182B", name = "z score") + ggplot2::labs(title = "Row z scores")
       else g + ggplot2::scale_fill_viridis_c(name = "Value") + ggplot2::labs(title = "Raw values")
  list(plot = g, text = c("The rare genes change three-fold (up) and 2.5-fold (down) with treatment; the abundant gene barely changes.",
                          if (p$scale == "z") "With row z scores, every gene's change between control and treated is visible, but you can no longer tell which gene is abundant."
                          else "With raw values only the abundant gene has any colour, so the large changes in the rare genes are invisible."))
}

gdemo_dual <- function(p) {
  t <- 1:12; a <- 20 + 0.8 * t + stats::rnorm(12, 0, 0.6); b <- 200 + 3 * t + stats::rnorm(12, 0, 3)
  rng_a <- range(a); rng_b <- c(200, 200 + 50 * p$stretch)
  sc <- function(v) rng_a[1] + (v - rng_b[1]) / diff(rng_b) * diff(rng_a)
  inv <- function(v) rng_b[1] + (v - rng_a[1]) / diff(rng_a) * diff(rng_b)
  d <- data.frame(t = rep(t, 2), v = c(a, sc(b)), s = rep(c("Weight (g, left)", "Food intake (mg, right)"), each = 12))
  g <- ggplot2::ggplot(d, ggplot2::aes(t, v, colour = s)) + ggplot2::geom_line(linewidth = 1) + ggplot2::geom_point() +
    ggplot2::scale_y_continuous("Weight (g)", sec.axis = ggplot2::sec_axis(~ inv(.), name = "Food intake (mg)")) +
    ggplot2::scale_colour_manual(values = c(OKABE_ITO[6], OKABE_ITO[5]), name = NULL) + ggplot2::labs(x = "Week", title = "Same data, right axis rescaled") + learn_theme()
  list(plot = g, text = c("The data never change; only the range of the right-hand axis does.",
                          if (p$stretch < 0.8) "With a narrow right axis, food intake seems to rise much faster than weight."
                          else if (p$stretch > 1.6) "With a wide right axis, food intake looks almost flat compared with weight."
                          else "At this range the two lines look like they rise together."))
}

gdemo_colour <- function(p) {
  cols <- if (p$pal == "oi") OKABE_ITO[c(1, 2, 3, 6)] else c("#FF0000", "#00C000", "#FFA500", "#8BC34A")
  if (p$grey == "grey") { m <- grDevices::col2rgb(cols); l <- round(0.299 * m[1, ] + 0.587 * m[2, ] + 0.114 * m[3, ]); cols <- grDevices::rgb(l, l, l, maxColorValue = 255) }
  d <- data.frame(Group = factor(rep(c("WT", "KO", "KO + drug", "WT + drug"), each = 10), levels = c("WT", "KO", "KO + drug", "WT + drug")),
                  x = rep(1:10, 4), y = c(cumsum(stats::rnorm(10, 1, 0.5)), cumsum(stats::rnorm(10, 0.4, 0.5)), cumsum(stats::rnorm(10, 0.8, 0.5)), cumsum(stats::rnorm(10, 1.1, 0.5))))
  g <- ggplot2::ggplot(d, ggplot2::aes(x, y, colour = Group)) + ggplot2::geom_line(linewidth = 1.1) + ggplot2::geom_point(size = 2) +
    ggplot2::scale_colour_manual(values = cols, name = NULL) + ggplot2::labs(x = "Day", y = "Score", title = if (p$grey == "grey") "Printed in greyscale" else "In colour") + learn_theme()
  list(plot = g, text = if (p$pal == "oi") "The Okabe-Ito colours differ in brightness as well as hue, so they stay distinct for most colour vision deficiencies and largely in greyscale."
                        else "Red and green have almost the same brightness: in greyscale (and for red-green colour-blind readers) WT and KO become hard to tell apart.")
}

gdemo_overplot <- function(p) {
  d <- data.frame(Group = rep(c("Control", "Treated"), each = 80), Score = c(round(stats::rnorm(80, 5, 1.3)), round(stats::rnorm(80, 6, 1.3))))
  g <- ggplot2::ggplot(d, ggplot2::aes(Group, Score)) + ggplot2::labs(x = NULL, y = "Score (whole numbers)") + learn_theme()
  g <- switch(p$fix,
    plain = g + ggplot2::geom_point(colour = OKABE_ITO[5], size = 2.4) + ggplot2::labs(title = "160 points, about 20 visible"),
    jitter = g + ggplot2::geom_jitter(width = 0.25, height = 0, colour = OKABE_ITO[5], size = 2, alpha = 0.45) + ggplot2::labs(title = "Jitter sideways + transparency"),
    swarm = g + ggplot2::geom_point(data = beeswarm_positions(d), ggplot2::aes(x = xs, y = Score), colour = OKABE_ITO[5], size = 1.8) +
      ggplot2::scale_x_continuous(breaks = 1:2, labels = c("Control", "Treated")) + ggplot2::labs(title = "Beeswarm: every point visible"))
  list(plot = g, text = c(sprintf("Each group has 80 values, but scores are whole numbers, so only %d distinct positions exist.", length(unique(paste(d$Group, d$Score)))),
                          if (p$fix == "plain") "Plain points stack on top of each other: the plot looks like it has a handful of values." else "Spreading the points sideways shows how many values share each score."))
}

# Simple beeswarm x positions for the demo (points with the same value spread symmetrically)
beeswarm_positions <- function(d, width = 0.012) {
  d$xs <- as.numeric(factor(d$Group))
  for (g in unique(d$Group)) for (v in unique(d$Score[d$Group == g])) {
    i <- which(d$Group == g & d$Score == v); k <- length(i)
    off <- (seq_len(k) - (k + 1) / 2) * width * 3
    d$xs[i] <- d$xs[i] + off
  }
  d
}

gdemo_agreement <- function(p) {
  a <- stats::runif(40, 20, 100); b <- a * (1 + p$bias / 100) + stats::rnorm(40, 0, 2.5)
  r <- stats::cor(a, b); dif <- b - a; m <- (a + b) / 2; bias <- mean(dif); loa <- bias + c(-1, 1) * 1.96 * stats::sd(dif)
  s1 <- ggplot2::ggplot(data.frame(a, b), ggplot2::aes(a, b)) + ggplot2::geom_abline(linetype = 2, colour = "grey50") + ggplot2::geom_point(colour = OKABE_ITO[5]) +
    ggplot2::labs(title = sprintf("Correlation r = %.3f", r), x = "Method A", y = "Method B") + learn_theme()
  s2 <- ggplot2::ggplot(data.frame(m, dif), ggplot2::aes(m, dif)) + ggplot2::geom_hline(yintercept = 0, colour = "grey60") +
    ggplot2::geom_hline(yintercept = bias, colour = OKABE_ITO[6]) + ggplot2::geom_hline(yintercept = loa, linetype = 2, colour = OKABE_ITO[6]) +
    ggplot2::geom_point(colour = OKABE_ITO[5]) + ggplot2::labs(title = "Bland-Altman", x = "Mean of A and B", y = "B \u2212 A") + learn_theme()
  list(plot = patchwork::wrap_plots(s1, s2, nrow = 1),
       text = c(sprintf("Correlation r = %.3f, but on average method B reads %.1f units higher, and for one sample the two methods will usually differ by %.1f to %.1f units (95%% limits of agreement).", r, bias, loa[1], loa[2]),
                if (p$bias > 0) "The difference grows with the size of the measurement (a funnel in the Bland-Altman plot): this proportional bias is invisible in the correlation." else "Without bias, the differences scatter evenly around zero."))
}

gdemo_pca <- function(p) {
  n <- 30; grp <- rep(c("Control", "Treated"), each = n / 2)
  big <- stats::rnorm(n, 5000, 600)                                  # large units, no group effect
  s1 <- stats::rnorm(n, ifelse(grp == "Treated", 1.2, 0), 0.5); s2 <- stats::rnorm(n, ifelse(grp == "Treated", 0.9, 0), 0.5); s3 <- stats::rnorm(n, 0, 0.5)
  X <- cbind("Protein (\u00b5g)" = big, `Marker 1` = s1, `Marker 2` = s2, `Marker 3` = s3)
  pc <- stats::prcomp(X, scale. = p$scale == "scaled"); ve <- 100 * pc$sdev^2 / sum(pc$sdev^2)
  d <- data.frame(PC1 = pc$x[, 1], PC2 = pc$x[, 2], Group = grp)
  g <- ggplot2::ggplot(d, ggplot2::aes(PC1, PC2, colour = Group)) + ggplot2::geom_point(size = 2.6) + ggplot2::scale_colour_manual(values = OKABE_ITO[c(5, 6)], name = NULL) +
    ggplot2::labs(x = sprintf("PC1 (%.0f%%)", ve[1]), y = sprintf("PC2 (%.0f%%)", ve[2]), title = if (p$scale == "scaled") "Standardised variables" else "Raw units") + learn_theme()
  top <- names(which.max(abs(pc$rotation[, 1])))
  list(plot = g, text = c(sprintf("PC1 is driven mostly by '%s'.", top),
                          if (p$scale == "scaled") "After standardising, the two markers that differ between groups drive PC1, and the groups separate."
                          else "Unscaled, PC1 is just the protein amount (the variable with the biggest numbers), which does not differ between groups, so the groups overlap."))
}

# 2. One card for every graph in the gallery -------------------------------------------------
# c(shows, read, use, watch, analysis, refs...) per gallery key; gcard() builds the list.

gcard <- function(shows, read, use, watch, analysis = "", refs = character(), idea = character())
  list(shows = shows, read = read, use = use, watch = watch, analysis = analysis, refs = refs, idea = idea)

GRAPH_CONCEPTS <- list(
  "column:dot" = gcard("Every value in each group as a point, with a line for the mean (or median) and an error bar.",
    "Look at the spread and overlap of the points first, then the centre line. Check the legend for what the error bar is (SD, SEM or 95% CI).",
    "Small to moderate samples (up to about 30 per group). The default for comparing groups.",
    "Tied values overlap; use the beeswarm or jitter option. Say what the error bar shows.",
    "t test, ANOVA, Mann-Whitney or Kruskal-Wallis.", c("weissgerber2015", "krzywinski2013err"), c("show_data", "overplot")),
  "column:beeswarm" = gcard("Every value, packed side by side so that no point hides another.",
    "The width of the swarm at each height shows how many values lie there, like a histogram turned sideways.",
    "When values are tied or close together, up to a few hundred per group.",
    "With thousands of points the swarm becomes too wide; use a violin or box plot.",
    "Same as a dot plot.", c("weissgerber2015"), "overplot"),
  "column:bar" = gcard("A bar for the mean of each group, with the individual values on top.",
    "Compare bar heights for the means; the points show how variable the data are behind each bar.",
    "When readers expect bars, or for counts and totals. Always keep the points for small samples.",
    "Bars must start at zero. A bar of means without points hides the distribution.",
    "t test or ANOVA.", c("weissgerber2015", "streit2014"), c("show_data", "baseline")),
  "column:box" = gcard("The median (line), the middle 50% of values (box, from the 25th to the 75th percentile) and whiskers to the most extreme values within 1.5 \u00d7 the box height.",
    "Compare medians and box heights. Points beyond the whiskers are flagged as possible outliers, not errors.",
    "Moderate to large samples, skewed data, or when the median is the summary.",
    "With fewer than about 5-10 values per group a box is misleading: show the points. Say how the whiskers are defined.",
    "Mann-Whitney or Kruskal-Wallis (medians), or t test / ANOVA.", c("krzywinski2014box", "streit2014")),
  "column:violin" = gcard("A smoothed outline of how the values are distributed in each group, mirrored on both sides, with the median.",
    "Wide parts are where many values lie. Two bulges suggest two subgroups.",
    "Larger samples (about 30 or more per group), to show the shape of the distribution.",
    "The shape depends on the smoothing bandwidth and is unreliable for small samples. The outline can extend beyond the real data range.",
    "Same as a box plot.", c("hintze1998"), "bins"),
  "column:raincloud" = gcard("Three views at once: a half violin (shape), a box plot (median and quartiles) and the raw points (rain).",
    "Read the cloud for shape, the box for summary and the rain for individual values and outliers.",
    "When you want both the distribution and every value, for moderate to large samples.",
    "Takes more space; the density part has the same small-sample caveat as a violin.",
    "t test, ANOVA or their rank-based versions.", c("allen2021"), "bins"),
  "column:ridgeline" = gcard("One density curve per group, stacked vertically and slightly overlapping.",
    "Compare where each curve peaks and how wide it is; overlap shows how similar groups are.",
    "Many groups (5 or more), or distributions that shift over time or dose.",
    "Overlap can hide the tail of one curve behind another. Same bandwidth caveat as violins.",
    "Kruskal-Wallis or ANOVA.", c("hintze1998"), "bins"),
  "column:ecdf" = gcard("For each value on the x axis, the proportion of observations at or below it (empirical cumulative distribution).",
    "A curve further to the right means larger values. The horizontal gap between curves at 0.5 is the difference in medians.",
    "Comparing whole distributions without choosing bins; good for skewed data and many observations.",
    "Less familiar to many readers; label the y axis 'Cumulative proportion'.",
    "Mann-Whitney or Kolmogorov-Smirnov style comparisons.", c("cleveland1985")),
  "column:lollipop" = gcard("A line from zero to a dot for each group's summary value.",
    "Read the dot's position; the stick only helps the eye.",
    "Many categories with one value each (ranked results), where bars would be heavy.",
    "Like a bar, the stick implies a zero baseline. It shows no variability unless you add error bars.",
    "Descriptive.", c("cleveland1984"), "baseline"),
  "column:mean_err" = gcard("The mean of each group with an error bar, without the individual points.",
    "Compare the means; the error bars show either variability (SD) or precision (SEM, CI).",
    "Large samples where individual points would add clutter, or line graphs over time.",
    "Hides the data. Overlapping SEM bars do not mean 'no difference', and non-overlapping SD bars do not mean 'significant'.",
    "t test or ANOVA.", c("krzywinski2013err", "altman_bland_sd"), "show_data"),
  "column:estimation" = gcard("The data of two groups on the left, and on the right the difference between their means with its 95% confidence interval (from bootstrap resampling).",
    "Focus on the size of the difference and how wide its interval is; an interval that excludes zero corresponds to p < 0.05.",
    "When you want to report how large an effect is, not just whether p is below 0.05.",
    "The interval is approximate for very small samples.",
    "Difference in means with bootstrap CI.", c("ho2019", "cumming2014")),
  "column:boot_dist" = gcard("The histogram of an estimate (for example a difference in means) recomputed in thousands of bootstrap resamples.",
    "The spread of the histogram shows how uncertain the estimate is; the middle 95% gives the percentile confidence interval.",
    "When the usual formula assumptions are doubtful, or for statistics without a simple formula (medians, ratios).",
    "A bootstrap cannot fix a sample that is too small or not representative.",
    "Bootstrap confidence interval.", c("efron_tib")),
  "column:anova_diag" = gcard("Checks of the model behind a t test or ANOVA: residuals against fitted values and a normal Q-Q plot of the residuals.",
    "Points along the Q-Q line mean the residuals are roughly normal. A funnel in the residual plot means the spread differs between groups.",
    "Before trusting a t test or ANOVA, especially with small samples.",
    "Small samples always look a little irregular; look for clear patterns, not perfection.",
    "Assumption checks for t tests and ANOVA.", c("motulsky_ib")),
  "column:before_after" = gcard("Each subject's two measurements joined by a line (paired data).",
    "Most lines going up means most subjects increased. Crossing lines show subjects who responded differently.",
    "Paired designs: the same animal, patient or culture measured twice.",
    "Do not show paired data as two independent groups: that hides the pairing that the test uses.",
    "Paired t test or Wilcoxon matched-pairs.", c("weissgerber2015")),
  "column:dumbbell" = gcard("Two dots per subject or item (before and after, or two conditions) joined by a bar.",
    "The length and direction of each bar is the change for that item.",
    "Paired values for a moderate number of named items, sorted by change.",
    "Sorting by the change makes patterns clear; unsorted dumbbells are hard to read.",
    "Paired t test or Wilcoxon matched-pairs.", c("cleveland1985")),
  "column:waterfall" = gcard("One bar per subject showing its change (for example % change in tumour size), sorted from largest increase to largest decrease.",
    "Bars below zero improved; the share of bars beyond a threshold line (for example \u221230%) is the response rate.",
    "Showing individual responses in a single-arm or two-arm study.",
    "It shows each subject once, so it does not show variability over time. Thresholds should be pre-specified.",
    "Descriptive; response proportions with a confidence interval.", c("weissgerber2015")),
  "column:bland_altman" = gcard("For two methods measuring the same samples: the difference between them against their mean, with the mean difference (bias) and the 95% limits of agreement.",
    "Bias far from zero means one method reads higher. Wide limits mean the methods often disagree for a single sample. A slope or funnel means the disagreement depends on the size of the value.",
    "Method comparison and agreement studies.",
    "Decide beforehand how large a difference is acceptable. A correlation is not a measure of agreement.",
    "Bland-Altman bias and limits of agreement.", c("bland_altman1986", "bland_altman1999"), "agreement"),
  "column:roc" = gcard("Sensitivity against 1 \u2212 specificity for every possible cut-off of a continuous marker.",
    "A curve near the top-left corner means good discrimination. The diagonal is chance. The area under the curve (AUC) is the probability that a random case scores higher than a random control.",
    "Evaluating a biomarker or score that separates two groups.",
    "AUC measures discrimination, not calibration or clinical usefulness. An 'optimal' cut-off chosen on the same data is optimistic.",
    "ROC analysis with DeLong confidence interval.", c("hanley", "delong")),
  "grouped:actogram" = gcard("Activity through the 24 hours as a row for each day, stacked from the first day to the last, with one column for each group.",
    "Read along a row for the pattern within a day and down the rows for how it shifts from day to day. A drift to the right or left means the rhythm is shorter or longer than 24 hours.",
    "Circadian and sleep recordings: activity monitors, wheel running, feeding or any measure repeated through the day for several days.",
    "The scale is shared by all panels, so cap it to keep low activity visible, and say whether the double plot is on (each row then shows two days).",
    "Chi-square or Lomb-Scargle periodogram for the period.", c("sokolove1978"), "show_data"),
  "grouped:grouped_dot" = gcard("Points for each combination of two factors (for example genotype \u00d7 treatment), grouped along the x axis.",
    "Compare within each cluster for one factor and across clusters for the other.",
    "Two-factor experiments with small samples.",
    "Use distinct colours and shapes for the second factor; too many groups become unreadable.",
    "Two-way ANOVA.", c("weissgerber2015"), "colour"),
  "grouped:grouped_bar" = gcard("Bars of the mean for each combination of two factors, with the individual values.",
    "Compare bar heights within and between clusters.",
    "Two-factor designs when readers expect bars.",
    "Bars start at zero and hide the distribution: keep the points.",
    "Two-way ANOVA.", c("weissgerber2015", "streit2014"), "baseline"),
  "grouped:grouped_box" = gcard("Box plots for each combination of two factors.",
    "Compare medians and spreads within and between clusters.",
    "Two-factor designs with larger samples or skewed data.",
    "With few values per box, show points instead.",
    "Two-way ANOVA (on logs if skewed).", c("krzywinski2014box")),
  "grouped:grouped_violin" = gcard("Violins for each combination of two factors.",
    "Compare shapes and medians within and between clusters.",
    "Two-factor designs with large samples.",
    "Needs many values per group; the bandwidth affects the shape.",
    "Two-way ANOVA.", c("hintze1998"), "bins"),
  "grouped:grouped_heatmap" = gcard("A grid with one factor on each axis and the colour showing the mean of each cell.",
    "Look for rows or columns that are uniformly high or low (main effects) and cells that break the pattern (interaction).",
    "Many levels of two factors (for example dose \u00d7 time), where bars would be crowded.",
    "Colour is read less precisely than position; give the values or a clear colour key.",
    "Two-way ANOVA.", c("cleveland1984"), "heat_scale"),
  "grouped:interaction" = gcard("The mean of each group of one factor plotted across the levels of the other, joined by lines.",
    "Parallel lines mean no interaction: the effect of one factor is the same at every level of the other. Lines that diverge or cross mean an interaction.",
    "Interpreting a two-way ANOVA, especially its interaction term.",
    "The lines join group means, not a time course, unless the x factor is really ordered.",
    "Two-way ANOVA interaction term.", c("maxwell")),
  "grouped:rm_spaghetti" = gcard("One line per subject over repeated measurements, with the group mean on top.",
    "The thin lines show how individuals change; the thick line shows the average trend. Lines that fan out show subjects responding differently.",
    "Repeated measures over time or condition.",
    "With many subjects the lines become a tangle; reduce transparency or facet by group.",
    "Repeated-measures ANOVA or a mixed model.", c("weissgerber2015", "pinheiro_bates")),
  "nested:superplot" = gcard("All sub-measurements (for example cells) as small points, coloured by their experimental unit (for example the replicate experiment), with one large point for each unit's mean.",
    "The large points are the real n. The small points show the variability within each unit.",
    "Any data with measurements nested within units: cells within animals, wells within plates, fields within cultures.",
    "The statistics must use the unit means (large points), not the individual cells.",
    "t test or ANOVA on unit means, or a mixed model.", c("lord2020", "lazic2018")),
  "xy:scatter" = gcard("One point per observation for two numeric variables, with a fitted straight line and its confidence band.",
    "The direction and tightness of the cloud show the strength of the relationship; the band shows how precisely the line is known.",
    "Relationships between two numeric variables.",
    "A line suggests a cause; correlation alone does not show one. Check for curvature and outliers.",
    "Pearson or Spearman correlation, linear regression.", c("cleveland1985"), c("agreement", "overplot")),
  "xy:loess" = gcard("A smooth curve following the local average of y along x (LOESS), without assuming a straight line.",
    "Bends in the curve suggest a non-linear relationship. The smoothness depends on the span.",
    "Exploring the shape of a relationship before fitting a model.",
    "The curve can wiggle at the edges where data are sparse. It is descriptive, not a test.",
    "Descriptive; regression with splines for a test.", c("cleveland1979"), "bins"),
  "xy:density_2d" = gcard("Contour lines of where points are most concentrated in two dimensions.",
    "Closed contours are dense areas; several peaks suggest clusters.",
    "Large data sets where a scatter plot is a solid blob.",
    "Smoothing can invent structure in small samples.",
    "Descriptive.", c("cleveland1985"), "overplot"),
  "xy:area" = gcard("A line with the area below it shaded down to the baseline.",
    "The filled area emphasises totals or accumulated amounts over x.",
    "Cumulative quantities or a single series where the amount matters.",
    "The area implies a zero baseline; stacked areas are hard to compare.",
    "Descriptive; area under the curve.", c("cleveland1984"), "baseline"),
  "xy:line" = gcard("Points joined in order of x, for one or several series.",
    "Follow each line for the trend; gaps between lines are differences between series.",
    "Ordered x values such as time, dose or position.",
    "Joining points implies that values in between are meaningful; do not join unrelated categories.",
    "Regression or repeated-measures models.", c("cleveland1985")),
  "xy:spectrum" = gcard("A continuous signal (spectrum, chromatogram, trace) with detected peaks marked.",
    "Peak positions identify components; peak heights or areas quantify them.",
    "Spectroscopy, chromatography and other signals over a continuous axis.",
    "Peak detection depends on the noise threshold and smoothing; report them.",
    "Peak area or height quantification.", c("cleveland1985")),
  "xy:dual_y" = gcard("Two series with different units sharing an x axis, one on the left and one on the right y axis.",
    "Read each line against its own axis (coloured like the line).",
    "Rarely: when two variables must be seen on the same time line and separate panels are not possible.",
    "The author sets both axis ranges, so the apparent relationship between the lines is arbitrary. Prefer two aligned panels.",
    "Descriptive.", c("cleveland1984"), "dual_axis"),
  "xy:threshold_line" = gcard("A line coloured by whether each value is above or below chosen thresholds (for example confidence bands in a structure prediction).",
    "Colour shows at a glance which stretches pass a cut-off.",
    "Signals along a sequence or time where thresholds have a defined meaning.",
    "Thresholds should come from the method's documentation, not be tuned to the data.",
    "Descriptive.", c("cleveland1985")),
  "xy:curve_fit" = gcard("Data points with a fitted non-linear model curve (for example exponential, Michaelis-Menten or logistic).",
    "The curve's parameters (rate, maximum, half-saturation) summarise the data; residuals show how well it fits.",
    "Data that follow a known mechanistic model.",
    "Choose the model on scientific grounds before fitting. Do not extrapolate beyond the data.",
    "Non-linear regression.", c("motulsky_fit")),
  "xy:dose_curve" = gcard("Response against dose or concentration (log scale) with a fitted 4-parameter logistic curve and the EC50 or IC50.",
    "The EC50 is the dose giving a response halfway between the bottom and top plateaus; the Hill slope shows how steep the curve is.",
    "Concentration-response experiments.",
    "The EC50 is unreliable if the curve does not reach both plateaus within the doses tested.",
    "4-parameter logistic fit.", c("sebaugh2011", "motulsky_fit"), "log_axis"),
  "survival:km" = gcard("The estimated proportion still event-free over time for each group (Kaplan-Meier curves), with tick marks for censored subjects.",
    "A drop is an event; a tick is a subject who left the study without the event. The median survival is where a curve crosses 0.5. Curves that cross violate the proportional-hazards assumption.",
    "Time-to-event data with censoring.",
    "The right end of the curve rests on few subjects: show the number at risk. Do not compare curves by eye at one arbitrary time.",
    "Log-rank test, Cox regression.", c("kaplan_meier", "collett")),
  "survival:cum_incidence" = gcard("The cumulative proportion who have had the event over time (1 \u2212 Kaplan-Meier).",
    "Rising curves; the higher curve has more events.",
    "When the event is the focus (infection, relapse) rather than survival.",
    "With competing events (for example death before relapse), 1 \u2212 KM overestimates; use a competing-risks estimate.",
    "Log-rank test; competing-risks analysis.", c("kaplan_meier", "putter2007")),
  "survival:rmst" = gcard("Kaplan-Meier curves with the area under each curve up to a chosen time shaded: the restricted mean survival time (RMST).",
    "The shaded area is the average event-free time up to that horizon; the difference between areas is the gain in event-free time.",
    "When hazards are not proportional, or to report effects in time units.",
    "The time horizon must be chosen in advance and be within the follow-up of both groups.",
    "RMST difference.", c("uno2014", "royston_parmar2013")),
  "survival:reverse_km" = gcard("The distribution of follow-up time, estimated by reversing the roles of events and censoring.",
    "The median of this curve is the median potential follow-up.",
    "Describing how long subjects were followed in a survival study.",
    "It describes follow-up, not survival.",
    "Reverse Kaplan-Meier.", c("schemper")),
  "contingency:grouped_bar" = gcard("Bars of counts for each category, grouped side by side by a second factor.",
    "Compare bar heights within each group and across groups.",
    "Contingency tables with few categories.",
    "Counts depend on group size; show percentages when groups differ in size.",
    "Chi-square or Fisher's exact test.", c("cleveland1984")),
  "contingency:stacked_bar" = gcard("One bar per group, divided into segments for each category.",
    "Total bar height is the group total; segment heights are category counts.",
    "Showing totals and their composition.",
    "Only the bottom segment shares a baseline, so middle segments are hard to compare.",
    "Chi-square or Fisher's exact test.", c("cleveland1984"), "colour"),
  "contingency:percent_bar" = gcard("Stacked bars scaled to 100%, showing the share of each category within each group.",
    "Compare segment sizes across groups to see how the composition differs.",
    "Groups of different sizes, when proportions matter more than counts.",
    "Hides the group sizes: add n above each bar.",
    "Chi-square or Fisher's exact test; trend test for ordered groups.", c("cleveland1984")),
  "contingency:balloon" = gcard("A grid of circles whose area is proportional to each cell's count.",
    "Large circles are common combinations; look for rows or columns with unusual patterns.",
    "Larger contingency tables (many rows and columns).",
    "Areas are judged less accurately than lengths; print the counts too.",
    "Chi-square test.", c("cleveland1984")),
  "contingency:mosaic" = gcard("Rectangles whose widths are the group sizes and whose heights are the category proportions, so each area is a cell count.",
    "Unequal heights across columns show association; equal heights mean independence.",
    "Seeing association in a contingency table while keeping group sizes visible.",
    "Hard to read with many categories.",
    "Chi-square test.", c("friendly1994")),
  "contingency:sankey" = gcard("Flows between the categories of two variables (rows to columns), with ribbon width proportional to the count.",
    "Thick ribbons are common combinations; how each row splits into columns shows association.",
    "Showing how one classification maps onto another (for example diagnosis before and after).",
    "Crossing ribbons become cluttered with many categories; ribbon colour should follow one variable consistently.",
    "Chi-square test; McNemar for paired before/after categories.", c("cleveland1985")),
  "contingency:prop_ci" = gcard("The proportion with the outcome in each group, with a Wilson 95% confidence interval.",
    "Compare the proportions and how wide their intervals are.",
    "Binary outcomes (yes/no) in several groups.",
    "Small groups give wide intervals; report n with each proportion.",
    "Chi-square, Fisher or trend test.", c("wilson1927", "newcombe1998")),
  "dataset:alluvial" = gcard("Flows of subjects through several categorical variables or stages, with band width proportional to the number of subjects.",
    "Follow a band from left to right to see a path; how bands split and merge shows how categories relate across stages.",
    "Tracking categories over time (for example disease stage at several visits) or across several classifications.",
    "With many categories or stages it becomes cluttered; it is descriptive and shows no uncertainty.",
    "Descriptive; chi-square or McNemar tests between two stages.", c("cleveland1985")),
  "dataset:roc_compare" = gcard("Two ROC curves from markers measured on the same subjects.",
    "The curve closer to the top-left discriminates better; the paired test compares their AUCs.",
    "Comparing two biomarkers or scores on the same patients.",
    "Use the paired (DeLong) comparison when both markers come from the same subjects.",
    "Paired DeLong test.", c("delong", "hanley")),
  "dataset:forest" = gcard("Effect estimates (odds ratios, hazard ratios or coefficients) with 95% confidence intervals, one row per predictor or study.",
    "The vertical line is no effect (1 for ratios, 0 for differences). Intervals crossing it are compatible with no effect. Ratios are drawn on a log scale.",
    "Regression results and meta-analyses.",
    "Each estimate is adjusted for the others in the model; say which. Do not compare predictors measured in different units.",
    "Logistic, Cox or linear regression; meta-analysis.", c("lewis_clarke2001"), "log_axis"),
  "dataset:pred_prob" = gcard("The predicted probability of the outcome from a logistic model across the range of one predictor, with its confidence band.",
    "Read how the risk changes along the predictor while the other predictors are held fixed.",
    "Explaining a logistic regression result in absolute risk terms.",
    "Predictions far from the bulk of the data are uncertain.",
    "Logistic regression.", c("hosmer")),
  "dataset:reg_diag" = gcard("Residuals against fitted values and a normal Q-Q plot for a regression model.",
    "No pattern in the residual plot and points along the Q-Q line support the model assumptions.",
    "Checking any linear model before trusting its p values and intervals.",
    "Look for clear curves or funnels, not perfection.",
    "Model checks for linear regression.", c("fox_weisberg2019")),
  "multivariable:pca_scores" = gcard("Each sample's position on the first two principal components, which are the combinations of variables that explain the most variation.",
    "Samples close together have similar profiles. The axis titles give the percentage of variance explained.",
    "Exploring many variables per sample (omics, panels of markers).",
    "Unsupervised and descriptive: separation is not a test. Standardise variables with different units.",
    "PCA; then group tests on each variable or a supervised method.", c("jolliffe"), "pca_scale"),
  "multivariable:pca_biplot" = gcard("PCA scores (samples) and loadings (variables as arrows) in one plot.",
    "Arrows pointing the same way are correlated variables; samples lie towards the arrows of the variables they are high in.",
    "Seeing which variables drive the separation of samples.",
    "Cluttered with many variables; arrow lengths depend on the scaling chosen.",
    "PCA.", c("gabriel1971", "jolliffe"), "pca_scale"),
  "multivariable:pca_scree" = gcard("The variance explained by each principal component, in order.",
    "Components before the 'elbow' carry most of the structure; the rest are mostly noise.",
    "Deciding how many components to look at.",
    "The elbow is a judgement; parallel analysis gives a more objective cut-off.",
    "PCA.", c("cattell1966", "horn1965")),
  "multivariable:pca_loadings" = gcard("How much each variable contributes to the first principal component.",
    "Long bars (positive or negative) are the variables that define PC1; the sign shows the direction.",
    "Naming what a component represents.",
    "Loadings depend on scaling and are unstable with few samples.",
    "PCA.", c("jolliffe")),
  "multivariable:volcano" = gcard("For every variable (gene, metabolite): the size of the change (log2 fold change, x) against the strength of evidence (\u2212log10 p, y).",
    "Points far left or right changed a lot; points high up have small p values. The top corners are both large and well supported.",
    "Screening many variables between two groups.",
    "Use FDR-adjusted thresholds. A large fold change with few samples can be noise.",
    "Welch or Mann-Whitney per variable with Benjamini-Hochberg FDR.", c("cui2003", "benjamini1995"), "log_axis"),
  "multivariable:heatmap" = gcard("A grid of colours, one row per variable and one column per sample (or the reverse), usually with rows and columns reordered by clustering.",
    "Blocks of similar colour are groups of variables and samples that behave alike. The dendrogram shows how the clustering joined them.",
    "Showing patterns across many variables and samples at once.",
    "Say whether rows were scaled and how samples were ordered. Clustering finds groups even in random data.",
    "Descriptive; per-variable tests for significance.", c("eisen1998"), "heat_scale"),
  "multivariable:corr_heatmap" = gcard("The correlation between every pair of variables, as colours in a square matrix.",
    "Dark red / blue cells are strong positive / negative correlations; the diagonal is always 1.",
    "Seeing which variables move together.",
    "Many correlations will look strong by chance with few samples; correlation is not causation.",
    "Pearson or Spearman correlation.", c("friendly2002"), "heat_scale"),
  "multivariable:parallel" = gcard("Each sample as a line crossing parallel vertical axes, one per variable.",
    "Lines that run together are similar samples; crossing patterns between two axes show negative relationships.",
    "Comparing profiles across several variables for a modest number of samples.",
    "The order and scaling of the axes change the picture; becomes cluttered with many samples.",
    "Descriptive.", c("inselberg1985")),
  "multivariable:radar" = gcard("A profile of several variables drawn around a circle, one spoke per variable.",
    "Compare the shapes of the polygons between groups.",
    "A few groups compared on a handful of variables with the same scale.",
    "The area depends on the order of the spokes, and angles are hard to read; a dot plot or parallel coordinates is often clearer.",
    "Descriptive.", c("cleveland1984"))
)

# Concept card for a graph: by gallery key ("type:graph"), or by graph id + table type
graph_concept <- function(graph, type = NULL) {
  if (!is.null(type)) { k <- paste0(type, ":", graph); if (!is.null(GRAPH_CONCEPTS[[k]])) return(c(list(key = k), GRAPH_CONCEPTS[[k]])) }
  if (!is.null(GRAPH_CONCEPTS[[graph]])) return(c(list(key = graph), GRAPH_CONCEPTS[[graph]]))
  hit <- names(GRAPH_CONCEPTS)[sub("^[^:]*:", "", names(GRAPH_CONCEPTS)) == graph]
  if (length(hit)) c(list(key = hit[1]), GRAPH_CONCEPTS[[hit[1]]]) else NULL
}

# Gallery groups with the concept cards attached (for the Learn page list)
graph_concept_index <- function() {
  meta <- plot_gallery_start_meta()
  lapply(meta, function(items) Filter(Negate(is.null), lapply(items, function(it) {
    cc <- GRAPH_CONCEPTS[[it$key]]; if (is.null(cc)) return(NULL)
    list(key = it$key, label = it$label, desc = it$desc, svg = it$svg, type_label = it$type_label, keywords = it$keywords)
  })))
}

# Every reference key the graph guide uses (for docs/REFERENCES.md)
graph_concept_refs <- function() unique(c(unlist(lapply(GRAPH_IDEAS, `[[`, "refs")), unlist(lapply(GRAPH_CONCEPTS, `[[`, "refs"))))

# The worked example behind a graph card, drawn with default settings (Learn -> Graphs explained).
# Uses the same example table, graph type and analysis as "Edit this graph" on the card, so the
# picture matches what opens on the Graph page. Returns a ggplot, or NULL if it cannot be drawn.
learn_graph_example <- function(key) {
  it <- plot_gallery_start_lookup()[[key]]
  if (is.null(it) || is.null(it$example) || !it$example %in% names(EXAMPLES)) return(NULL)
  tryCatch({
    e <- EXAMPLES[[it$example]]
    tbl <- example_table(it$example)
    if (identical(it$graph, "roc") && !is.null(tbl$data) && ncol(tbl$data) > 2L) {
      tbl$data <- tbl$data[, 1:2, drop = FALSE]
    } else if (isTRUE(it$paired)) {
      tbl$paired <- TRUE
    } else if (identical(it$type, "dataset") && it$graph %in% c("pred_prob", "roc_compare") && "Low birth weight" %in% names(tbl$data)) {
      tbl$roles$outcome <- "Low birth weight"
    }
    res <- NULL
    if (!is.null(it$test) && it$test %in% names(TESTS)) {
      opts <- list(alpha = 0.05, mu = 0, x_scale = e$preset$dr_scale %||% "auto",
                   fix_bottom = e$preset$dr_fix_bottom %||% NA_real_, fix_top = NA_real_,
                   posthoc = "tukey", vol_groups = c("Control", "Treated"),
                   roc_vars = if (identical(it$test, "roc_compare")) c("Age (years)", "Weight (lb)") else NULL)
      res <- tryCatch(suppressWarnings(run_analysis_impl(tbl, it$test, opts)), error = function(err) NULL)
    }
    spec <- default_spec(tbl$type); spec$graph_type <- it$graph
    suppressWarnings(build_plot(tbl, spec, res))
  }, error = function(err) NULL)
}
