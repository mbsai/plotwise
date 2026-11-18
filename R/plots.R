# Graphs -------------------------------------------------------------------------
# A graph is described by a "spec": a plain list the UI edits. build_plot() turns
# (table, spec, analysis result) into a ggplot. Specs are easy to save as JSON.

PALETTES <- list(
  "Classic"                  = c("#1F1F1F", "#D62728", "#1F77B4", "#2CA02C", "#9467BD", "#FF7F0E", "#8C564B", "#E377C2"),
  "Colour-blind safe (Okabe-Ito)" = c("#0072B2", "#D55E00", "#009E73", "#CC79A7", "#E69F00", "#56B4E9", "#F0E442", "#000000"),
  "Grayscale"                = c("#000000", "#7F7F7F", "#BFBFBF", "#404040", "#A6A6A6", "#D9D9D9", "#262626", "#595959"),
  "Pastel"                   = c("#8DA0CB", "#FC8D62", "#66C2A5", "#E78AC3", "#A6D854", "#FFD92F", "#E5C494", "#B3B3B3"),
  "Bold"                     = c("#E41A1C", "#377EB8", "#4DAF4A", "#984EA3", "#FF7F00", "#A65628", "#F781BF", "#999999"),
  "Viridis"                  = NULL
)

palette_colors <- function(name, n, custom = NULL) {
  base <- if (name == "Viridis") grDevices::hcl.colors(max(n, 2), "viridis")[seq_len(n)]
          else rep_len(PALETTES[[name]] %||% PALETTES[[1]], n)
  if (length(custom)) {
    custom <- custom[!is.na(custom) & nzchar(custom)]
    idx <- seq_len(min(n, length(custom)))
    base[idx] <- custom[idx]
  }
  base
}

GRAPH_TYPES <- list(
  column = c("Scatter dot plot (every point + mean & error bar)" = "dot",
             "Bar graph with points" = "bar",
             "Box & whiskers" = "box",
             "Violin plot" = "violin",
             "Mean & error bar only" = "mean_err",
             "Before-after (paired lines)" = "before_after",
             "ROC curve (column 1 = controls, column 2 = patients)" = "roc",
             "Estimation plot (differences with bootstrap 95% CIs)" = "estimation",
             "Bootstrap distribution (after a bootstrap analysis)" = "boot_dist"),
  xy = c("Scatter plot (+ fitted line)" = "scatter", "Points connected by lines" = "line",
         "Dose-response curve (log X axis)" = "dose_curve",
         "Bootstrap distribution (after a bootstrap analysis)" = "boot_dist"),
  grouped = c("Grouped scatter dot plot" = "grouped_dot", "Grouped bar graph" = "grouped_bar",
              "Grouped box & whiskers" = "grouped_box", "Interaction plot (means joined by lines)" = "interaction"),
  survival = c("Kaplan-Meier survival curve" = "km", "Cumulative incidence (1 \u2212 survival)" = "cum_incidence",
               "Follow-up curve (reverse Kaplan-Meier)" = "reverse_km"),
  contingency = c("Grouped bars (counts)" = "grouped_bar", "Stacked bars (counts)" = "stacked_bar",
                  "Stacked bars (percent)" = "percent_bar"),
  dataset = c("Forest plot of coefficients / odds ratios" = "forest", "Residual diagnostics (linear regression)" = "reg_diag",
              "Predicted probability (logistic regression)" = "pred_prob"),
  nested = c("SuperPlot (every sub-sample + unit means)" = "superplot", "Scatter dot plot of unit means" = "dot",
             "Bar graph of unit means with points" = "bar", "Box & whiskers of unit means" = "box"),
  multivariable = c("PCA scores plot" = "pca_scores", "PCA biplot (scores + loadings)" = "pca_biplot",
                    "Scree plot (variance explained)" = "pca_scree", "PC1 loadings" = "pca_loadings",
                    "Volcano plot (two groups, every variable)" = "volcano", "Heatmap with clustering" = "heatmap",
                    "Correlation heatmap (variables)" = "corr_heatmap")
)

default_spec <- function(type) {
  list(
    graph_type = unname(GRAPH_TYPES[[type]][1]),
    center = "mean", error = "sd",
    show_points = TRUE, point_size = 2.5, point_alpha = 0.85, point_shape = 16, jitter = 0.12,
    bar_width = 0.6, bar_alpha = 0.35, fill_style = "filled", line_width = 0.7, err_width = 0.25,
    palette = "Classic", colors = character(),
    theme = "classic", base_size = 14, font_family = "sans", bold_titles = TRUE,
    title = "", x_title = NULL, y_title = NULL,
    y_min = NA_real_, y_max = NA_real_, y_log = FALSE, y_from_zero = TRUE, x_angle = 0,
    legend_pos = if (type == "column") "none" else "right",
    gap_title_x = 6, gap_title_y = 6, gap_ticks = 3, gap_legend = 11,   # spacing in points
    sig_show = TRUE, sig_style = "stars", sig_hide_ns = TRUE, sig_size = 5,
    fit_line = TRUE, fit_ci = TRUE,
    ellipses = TRUE, point_labels = FALSE,
    km_ci = FALSE, km_censor = TRUE, km_risk = TRUE, km_median = FALSE, km_percent = TRUE,
    dose_ec50 = TRUE,
    volcano_labels = 10, hm_scale = "row", hm_dist = "euclidean", hm_link = "average", hm_cluster = TRUE, hm_cor = "pearson", hm_palette = "diverging",
    y_break = FALSE, y_break_from = NA_real_, y_break_to = NA_real_, y_break_upper = 0.35,
    width = 5, height = 4, dpi = 300
  )
}

err_bounds <- function(x, center, error) {
  n <- length(x); m <- if (center == "median") stats::median(x) else mean(x)
  s <- if (n > 1) stats::sd(x) else 0
  half <- switch(error, sd = s, sem = s / sqrt(n), ci95 = if (n > 1) stats::qt(0.975, n - 1) * s / sqrt(n) else 0, none = 0)
  if (center == "median" && error != "none") {
    q <- stats::quantile(x, c(0.25, 0.75), names = FALSE)
    return(c(center = m, lo = q[1], hi = q[2]))   # median with interquartile range
  }
  c(center = m, lo = m - half, hi = m + half)
}

ERROR_LABELS <- c(sd = "Mean ± SD", sem = "Mean ± SEM", ci95 = "Mean with 95% CI", none = "Mean")

# Group order and colours ---------------------------------------------------------
#' Groups that get a colour (legend items), in data order
colour_groups <- function(tbl) {
  switch(tbl$type,
    column = levels(column_long(tbl)$group),
    xy = levels(xy_long(tbl)$series),
    contingency = colnames(contingency_matrix(tbl)),
    grouped = levels(grouped_long(tbl)$B),
    survival = levels(survival_long(tbl)$group),
    nested = levels(nested_long(tbl)$group),
    dataset = character(),
    multivariable = { g <- multivariable_split(tbl)$group; if (is.null(g)) "Points" else levels(g) })
}

#' Categories the user can reorder: the X-axis categories, or the legend items when the
#' X axis is numeric. Returns list(items, label).
order_groups <- function(tbl) {
  switch(tbl$type,
    column = list(items = levels(column_long(tbl)$group), label = "Order of groups on the X axis"),
    grouped = { l <- grouped_long(tbl); list(items = levels(l$A), label = sprintf("Order of %s on the X axis", attr(l, "names_ab")[1])) },
    contingency = list(items = rownames(contingency_matrix(tbl)), label = "Order of bars (rows)"),
    xy = list(items = levels(xy_long(tbl)$series), label = "Order of data sets (legend)"),
    survival = list(items = levels(survival_long(tbl)$group), label = "Order of groups (legend)"),
    nested = list(items = levels(nested_long(tbl)$group), label = "Order of groups on the X axis"),
    dataset = list(items = character(), label = ""),
    multivariable = { g <- multivariable_split(tbl)$group; list(items = if (is.null(g)) character() else levels(g), label = "Order of groups (legend)") })
}

ord_levels <- function(present, ord) if (length(ord)) c(intersect(ord, present), setdiff(present, ord)) else present

#' Apply a user-chosen order to a table (for plotting only)
apply_order <- function(tbl, ord) {
  if (!length(ord)) return(tbl)
  if (tbl$type == "column") tbl$data <- tbl$data[ord_levels(names(tbl$data), ord)]
  else if (tbl$type == "xy" && !isTRUE(tbl$replicates)) tbl$data <- tbl$data[c(names(tbl$data)[1], ord_levels(names(tbl$data)[-1], ord))]
  else tbl$level_order <- ord
  tbl
}

#' Colours for the levels being drawn, looked up by group name so that a group keeps its
#' colour when the order changes
group_cols <- function(spec, lv) {
  cm <- spec$color_map
  if (!is.null(cm) && all(lv %in% names(cm))) cm[lv] else stats::setNames(palette_colors(spec$palette, length(lv), spec$colors), lv)
}

#' Main builder
build_plot <- function(tbl, spec, result = NULL) {
  spec <- utils::modifyList(default_spec(tbl$type), spec)
  cg <- tryCatch(colour_groups(tbl), error = function(e) NULL)
  if (length(cg)) spec$color_map <- stats::setNames(palette_colors(spec$palette, length(cg), spec$colors), cg)
  tbl <- apply_order(tbl, spec$group_order)
  if (identical(spec$graph_type, "estimation")) return(plot_estimation(tbl, spec, result))   # themes its own panels
  if (identical(spec$graph_type, "heatmap")) return(plot_heatmap(tbl, spec))                  # themes its own panels
  if (tbl$type == "dataset") {
    if (is.null(result) || !result$test %in% c("multi_linreg", "logistic")) result <- run_analysis(tbl, advise(tbl, "regression_multi")$test)
    if (identical(spec$graph_type, "reg_diag")) {
      if (!identical(result$test, "multi_linreg")) stop("Residual diagnostics are for linear regression; for logistic regression use the forest plot or predicted probability.", call. = FALSE)
      return(plot_reg_diagnostics(result, spec))
    }
    if (identical(spec$graph_type, "pred_prob") && !identical(result$test, "logistic")) stop("Predicted probability is for logistic regression.", call. = FALSE)
    return(apply_theme(if (identical(spec$graph_type, "pred_prob")) plot_predicted_prob(result, spec) else plot_forest(result, spec), utils::modifyList(spec, list(legend_pos = "bottom"))))
  }
  if (identical(spec$graph_type, "corr_heatmap")) return(plot_corr_heatmap(tbl, spec))
  p <- if (identical(spec$graph_type, "boot_dist")) plot_boot_dist(spec, result) else switch(tbl$type,
    column = plot_column(tbl, spec, result),
    nested = if (spec$graph_type == "superplot") plot_superplot(tbl, spec, result) else {
               ct <- units_to_column(tbl); ct$data <- ct$data[ord_levels(names(ct$data), spec$group_order)]
               plot_column(ct, spec, result) },
    xy = if (spec$graph_type == "dose_curve") plot_dose(tbl, spec, result) else plot_xy(tbl, spec),
    grouped = plot_grouped(tbl, spec, result),
    contingency = plot_contingency(tbl, spec),
    survival = return(plot_survival(tbl, spec, result)),   # themes its own panels
    multivariable = if (identical(spec$graph_type, "volcano")) plot_volcano(tbl, spec, result) else plot_pca(tbl, spec, result))
  p <- apply_theme(p, spec)
  if (isTRUE(spec$y_break) && axis_break_ok(tbl, spec)) p <- axis_break(p, spec$y_break_from, spec$y_break_to, spec$y_break_upper %||% 0.35)
  p
}

plot_column <- function(tbl, spec, result) {
  if (spec$graph_type == "roc") return(plot_roc(tbl, spec, result))
  if (spec$graph_type == "before_after") tbl$paired <- TRUE
  long <- column_long(tbl)
  lv <- levels(long$group)
  cols <- group_cols(spec, lv)
  sm <- do.call(rbind, lapply(lv, function(g) {
    b <- err_bounds(long$value[long$group == g], spec$center, spec$error)
    data.frame(group = g, center = b[["center"]], lo = b[["lo"]], hi = b[["hi"]])
  }))
  sm$group <- factor(sm$group, levels = lv)
  gt <- spec$graph_type
  p <- ggplot2::ggplot(long, ggplot2::aes(x = group, y = value))
  pts <- function() ggplot2::geom_point(ggplot2::aes(colour = group),
                                        position = ggplot2::position_jitter(width = spec$jitter, height = 0, seed = 1),
                                        size = spec$point_size, alpha = spec$point_alpha, shape = spec$point_shape)
  errbar <- function(w = spec$err_width) ggplot2::geom_errorbar(
    data = sm, inherit.aes = FALSE, ggplot2::aes(x = group, ymin = lo, ymax = hi),
    width = w, linewidth = spec$line_width)
  show_err <- spec$error != "none"

  if (gt == "bar") {
    p <- p + ggplot2::geom_col(data = sm, ggplot2::aes(x = group, y = center, fill = group, colour = group),
                               inherit.aes = FALSE, width = spec$bar_width, linewidth = spec$line_width,
                               alpha = if (spec$fill_style == "outline") 0 else spec$bar_alpha)
    if (show_err) p <- p + errbar()
    if (spec$show_points) p <- p + pts()
  } else if (gt == "box") {
    p <- p + ggplot2::geom_boxplot(ggplot2::aes(colour = group, fill = group), width = spec$bar_width,
                                   alpha = if (spec$fill_style == "outline") 0 else spec$bar_alpha,
                                   linewidth = spec$line_width, outlier.shape = if (spec$show_points) NA else 19)
    if (spec$show_points) p <- p + pts()
  } else if (gt == "violin") {
    p <- p + ggplot2::geom_violin(ggplot2::aes(colour = group, fill = group), trim = FALSE,
                                  alpha = if (spec$fill_style == "outline") 0 else spec$bar_alpha,
                                  linewidth = spec$line_width, width = spec$bar_width * 1.4) +
      ggplot2::stat_summary(fun = stats::median, geom = "crossbar", width = spec$bar_width * 0.5,
                            linewidth = spec$line_width * 0.8, colour = "black")
    if (spec$show_points) p <- p + pts()
  } else if (gt == "before_after") {
    p <- p + ggplot2::geom_line(ggplot2::aes(group = subject), colour = "grey55", linewidth = spec$line_width * 0.8) +
      ggplot2::geom_point(ggplot2::aes(colour = group), size = spec$point_size, alpha = spec$point_alpha,
                          shape = spec$point_shape)
  } else {
    if (spec$show_points && gt == "dot") p <- p + pts()
    if (show_err) p <- p + errbar()
    if (gt == "mean_err") {
      p <- p + ggplot2::geom_point(data = sm, ggplot2::aes(x = group, y = center, colour = group),
                                   inherit.aes = FALSE, size = spec$point_size * 1.6, shape = spec$point_shape)
    } else {
      p <- p + ggplot2::geom_errorbar(data = sm, inherit.aes = FALSE,
                                      ggplot2::aes(x = group, ymin = center, ymax = center),
                                      width = spec$err_width * 2, linewidth = spec$line_width * 1.4)
    }
  }
  p <- p + ggplot2::scale_colour_manual(values = cols, aesthetics = c("colour", "fill"))

  ytop <- max(c(long$value, sm$hi), na.rm = TRUE)
  ybot <- min(c(long$value, sm$lo, if (gt == "bar") 0), na.rm = TRUE)
  if (isTRUE(spec$sig_show) && !is.null(result) && !is.null(result$posthoc)) {
    p <- add_brackets(p, result$posthoc, lv, ytop, ybot, spec)
  }
  ylab <- spec$y_title %||% "Value"
  xlab <- spec$x_title %||% ""
  p <- p + ggplot2::labs(x = xlab, y = ylab, colour = NULL, fill = NULL,
                         caption = if (gt %in% c("dot", "bar", "mean_err") && show_err)
                           (if (spec$center == "median") "Median with interquartile range" else ERROR_LABELS[[spec$error]]) else NULL)
  y_scale(p, spec, from_zero = gt == "bar" && isTRUE(spec$y_from_zero))
}

add_brackets <- function(p, post, lv, ytop, ybot, spec) {
  post <- post[post$group1 %in% lv & post$group2 %in% lv, , drop = FALSE]
  draw_brackets(p, match(post$group1, lv), match(post$group2, lv), post$p_adj, ytop, ybot, spec)
}

#' Draw significance brackets between x positions x1 and x2 (stacked so they don't overlap)
draw_brackets <- function(p, x1, x2, pv, ytop, ybot, spec, inset = 0.05) {
  keep <- !is.na(x1) & !is.na(x2) & !is.na(pv)
  if (isTRUE(spec$sig_hide_ns)) keep <- keep & pv < 0.05
  x1 <- x1[keep]; x2 <- x2[keep]; post <- data.frame(p_adj = pv[keep])
  if (!nrow(post)) return(p)
  lo <- pmin(x1, x2) + inset; hi <- pmax(x1, x2) - inset
  ord <- order(hi - lo, lo)
  rng <- max(ytop - ybot, abs(ytop) * 0.1, 1e-9)
  step <- rng * 0.09
  # greedy stacking: each bracket goes on the lowest level whose span it doesn't overlap
  levels_used <- list()
  for (i in ord) {
    lvl <- 1
    while (any(vapply(levels_used[[as.character(lvl)]] %||% list(), function(s) !(hi[i] < s[1] || lo[i] > s[2]), logical(1)))) lvl <- lvl + 1
    levels_used[[as.character(lvl)]] <- c(levels_used[[as.character(lvl)]] %||% list(), list(c(lo[i], hi[i])))
    y <- ytop + step * (lvl - 0.3)
    lab <- if (spec$sig_style == "stars") p_stars(post$p_adj[i]) else paste0("p = ", fmt_p(post$p_adj[i]))
    tick <- step * 0.25
    p <- p +
      ggplot2::annotate("segment", x = lo[i], xend = hi[i], y = y, yend = y, linewidth = spec$line_width * 0.8) +
      ggplot2::annotate("segment", x = lo[i], xend = lo[i], y = y - tick, yend = y, linewidth = spec$line_width * 0.8) +
      ggplot2::annotate("segment", x = hi[i], xend = hi[i], y = y - tick, yend = y, linewidth = spec$line_width * 0.8) +
      ggplot2::annotate("text", x = (lo[i] + hi[i]) / 2, y = y + step * (if (spec$sig_style == "stars") 0.12 else 0.35),
                        label = lab, size = if (spec$sig_style == "stars") spec$sig_size else spec$sig_size * 0.7,
                        family = spec$font_family, vjust = 0.3)
  }
  p
}

y_scale <- function(p, spec, from_zero = FALSE) {
  lims <- c(spec$y_min, spec$y_max)
  if (all(is.na(lims))) lims <- NULL
  expand <- if (from_zero && is.na(spec$y_min)) ggplot2::expansion(mult = c(0, 0.05)) else ggplot2::expansion(mult = 0.05)
  if (isTRUE(spec$y_log)) {
    p + ggplot2::scale_y_log10(limits = lims, oob = scales::oob_keep)
  } else {
    p + ggplot2::scale_y_continuous(limits = lims, oob = scales::oob_keep, expand = expand)
  }
}

plot_xy <- function(tbl, spec) {
  l <- xy_long(tbl)
  cols <- group_cols(spec, levels(l$series))
  p <- ggplot2::ggplot(l, ggplot2::aes(x = x, y = y, colour = series, fill = series))
  if (spec$graph_type == "line") {
    p <- p + ggplot2::stat_summary(fun = mean, geom = "line", linewidth = spec$line_width) +
      ggplot2::stat_summary(fun = mean, geom = "point", size = spec$point_size, shape = spec$point_shape)
  } else {
    p <- p + ggplot2::geom_point(size = spec$point_size, alpha = spec$point_alpha, shape = spec$point_shape)
    if (isTRUE(spec$fit_line)) p <- p + ggplot2::geom_smooth(method = "lm", formula = y ~ x, se = isTRUE(spec$fit_ci),
                                                             linewidth = spec$line_width, alpha = 0.15)
  }
  p <- p + ggplot2::scale_colour_manual(values = cols, aesthetics = c("colour", "fill")) +
    ggplot2::labs(x = spec$x_title %||% names(tbl$data)[1],
                  y = spec$y_title %||% if (nlevels(l$series) == 1) levels(l$series) else "Y",
                  colour = NULL, fill = NULL)
  if (nlevels(l$series) == 1 && spec$legend_pos != "none") p <- p + ggplot2::guides(colour = "none", fill = "none")
  y_scale(p, spec)
}

plot_contingency <- function(tbl, spec) {
  m <- contingency_matrix(tbl)
  d <- data.frame(Group = factor(rep(rownames(m), ncol(m)), levels = rownames(m)),
                  Outcome = factor(rep(colnames(m), each = nrow(m)), levels = colnames(m)),
                  Count = as.vector(m))
  cols <- palette_colors(spec$palette, ncol(m), spec$colors)
  pos <- switch(spec$graph_type, grouped_bar = ggplot2::position_dodge(width = spec$bar_width + 0.1),
                stacked_bar = "stack", percent_bar = "fill")
  p <- ggplot2::ggplot(d, ggplot2::aes(x = Group, y = Count, fill = Outcome)) +
    ggplot2::geom_col(position = pos, width = spec$bar_width, colour = "black", linewidth = spec$line_width * 0.6,
                      alpha = if (spec$fill_style == "outline") 0.15 else 1) +
    ggplot2::scale_fill_manual(values = cols) +
    ggplot2::labs(x = spec$x_title %||% "", y = spec$y_title %||% if (spec$graph_type == "percent_bar") "Percent" else "Count",
                  fill = NULL)
  if (spec$graph_type == "percent_bar") {
    p + ggplot2::scale_y_continuous(labels = scales::percent, expand = ggplot2::expansion(mult = c(0, 0.02)))
  } else y_scale(p, spec, from_zero = TRUE)
}

plot_pca <- function(tbl, spec, result) {
  if (is.null(result) || is.null(result$extra$pca)) result <- run_pca(tbl, list())
  pc <- result$extra$pca
  ve <- 100 * pc$sdev^2 / sum(pc$sdev^2)
  grp <- result$extra$group
  ax <- function(i) sprintf("PC%d (%.1f%%)", i, ve[i])
  gt <- spec$graph_type
  if (gt == "pca_scree") {
    d <- data.frame(PC = factor(paste0("PC", seq_along(ve)), levels = paste0("PC", seq_along(ve))), v = ve, cum = cumsum(ve))
    return(ggplot2::ggplot(d, ggplot2::aes(PC, v)) +
      ggplot2::geom_col(fill = palette_colors(spec$palette, 1, spec$colors), width = spec$bar_width, alpha = 0.8) +
      ggplot2::geom_line(ggplot2::aes(y = cum, group = 1), linewidth = spec$line_width) +
      ggplot2::geom_point(ggplot2::aes(y = cum), size = spec$point_size) +
      ggplot2::labs(x = spec$x_title %||% "", y = spec$y_title %||% "% variance (bars) / cumulative % (line)") +
      ggplot2::scale_y_continuous(limits = c(0, 100), oob = scales::oob_keep, expand = ggplot2::expansion(mult = c(0, 0.02))))
  }
  if (gt == "pca_loadings") {
    d <- data.frame(var = rownames(pc$rotation), l = pc$rotation[, 1])
    d$var <- factor(d$var, levels = d$var[order(d$l)])
    return(ggplot2::ggplot(d, ggplot2::aes(l, var, fill = l > 0)) +
      ggplot2::geom_col(width = spec$bar_width) + ggplot2::geom_vline(xintercept = 0) +
      ggplot2::scale_fill_manual(values = palette_colors(spec$palette, 2, spec$colors), guide = "none") +
      ggplot2::labs(x = spec$x_title %||% "Loading on PC1", y = spec$y_title %||% ""))
  }
  sc <- as.data.frame(pc$x[, 1:2, drop = FALSE])
  sc$Group <- if (is.null(grp)) factor("All") else grp
  sc$label <- seq_len(nrow(sc))
  ng <- nlevels(sc$Group)
  cols <- group_cols(spec, levels(sc$Group))
  p <- ggplot2::ggplot(sc, ggplot2::aes(PC1, PC2, colour = Group, fill = Group)) +
    ggplot2::geom_hline(yintercept = 0, colour = "grey80") + ggplot2::geom_vline(xintercept = 0, colour = "grey80")
  if (isTRUE(spec$ellipses) && !is.null(grp) && all(table(sc$Group) >= 4))
    p <- p + ggplot2::stat_ellipse(geom = "polygon", alpha = 0.12, level = 0.95, linewidth = spec$line_width * 0.6)
  p <- p + ggplot2::geom_point(size = spec$point_size, alpha = spec$point_alpha, shape = spec$point_shape)
  if (isTRUE(spec$point_labels)) p <- p + ggplot2::geom_text(ggplot2::aes(label = label), vjust = -0.8, size = 3, show.legend = FALSE)
  if (gt == "pca_biplot") {
    L <- as.data.frame(pc$rotation[, 1:2, drop = FALSE]); L$var <- rownames(L)
    k <- 0.8 * max(abs(sc$PC1), abs(sc$PC2)) / max(abs(as.matrix(L[, 1:2])))
    p <- p + ggplot2::annotate("segment", x = 0, y = 0, xend = L$PC1 * k, yend = L$PC2 * k,
                               arrow = grid::arrow(length = grid::unit(0.18, "cm")), colour = "grey25") +
      ggplot2::annotate("text", x = L$PC1 * k * 1.12, y = L$PC2 * k * 1.12, label = L$var, size = 3.5,
                        colour = "grey15", family = spec$font_family)
  }
  p + ggplot2::scale_colour_manual(values = cols, aesthetics = c("colour", "fill")) +
    ggplot2::labs(x = spec$x_title %||% ax(1), y = spec$y_title %||% ax(2), colour = result$extra$group_name, fill = result$extra$group_name) +
    (if (is.null(grp)) ggplot2::guides(colour = "none", fill = "none") else NULL)
}

apply_theme <- function(p, spec) {
  base <- switch(spec$theme,
    classic = ggplot2::theme_classic(base_size = spec$base_size, base_family = spec$font_family),
    bw = ggplot2::theme_bw(base_size = spec$base_size, base_family = spec$font_family),
    minimal = ggplot2::theme_minimal(base_size = spec$base_size, base_family = spec$font_family),
    journal = ggplot2::theme_classic(base_size = spec$base_size * 0.85, base_family = spec$font_family))
  lw <- spec$line_width
  p + base + ggplot2::theme(
    axis.text = ggplot2::element_text(colour = "black"),
    axis.line = if (spec$theme %in% c("classic", "journal")) ggplot2::element_line(linewidth = lw) else NULL,
    axis.ticks = ggplot2::element_line(linewidth = lw, colour = "black"),
    axis.ticks.length = grid::unit(0.18, "cm"),
    axis.title = ggplot2::element_text(face = if (isTRUE(spec$bold_titles)) "bold" else "plain"),
    # spacing: axis numbers -> axis titles, axis line -> numbers, plot -> legend (all in points)
    axis.title.x = ggplot2::element_text(margin = ggplot2::margin(t = spec$gap_title_x %||% 6)),
    axis.title.y = ggplot2::element_text(margin = ggplot2::margin(r = spec$gap_title_y %||% 6)),
    axis.text.x = ggplot2::element_text(angle = spec$x_angle, hjust = if (spec$x_angle > 0) 1 else 0.5,
                                        vjust = if (spec$x_angle > 0) 1 else 0.5,
                                        margin = ggplot2::margin(t = spec$gap_ticks %||% 3)),
    axis.text.y = ggplot2::element_text(margin = ggplot2::margin(r = spec$gap_ticks %||% 3)),
    legend.box.spacing = grid::unit(spec$gap_legend %||% 11, "pt"),
    plot.title = ggplot2::element_text(hjust = 0.5, face = "bold"),
    plot.caption = ggplot2::element_text(size = spec$base_size * 0.65, colour = "grey40"),
    legend.position = spec$legend_pos
  ) + ggplot2::labs(title = if (nzchar(spec$title %||% "")) spec$title else NULL)
}

#' Export a ggplot at publication quality.
save_plot <- function(p, file, format = c("png", "tiff", "pdf", "svg"), width = 5, height = 4, dpi = 300) {
  format <- match.arg(format)
  switch(format,
    png = ggplot2::ggsave(file, p, width = width, height = height, dpi = dpi, device = "png", bg = "white"),
    tiff = ggplot2::ggsave(file, p, width = width, height = height, dpi = dpi, device = "tiff",
                           compression = "lzw", bg = "white"),
    pdf = ggplot2::ggsave(file, p, width = width, height = height,
                          device = if (capabilities("cairo")) grDevices::cairo_pdf else "pdf"),
    svg = ggplot2::ggsave(file, p, width = width, height = height, device = svglite::svglite))
  invisible(file)
}

# Point picking (interactive view) ------------------------------------------------------
#' Where each raw data point was drawn (after jitter/dodge), with the table cell it came
#' from. Returns data.frame(.row, .col, x, y) or NULL when the graph has no raw points
#' (e.g. mean & error only, survival curves, PCA, dose-response means).
point_map <- function(tbl, spec, p) {
  spec <- utils::modifyList(default_spec(tbl$type), spec)
  gt <- spec$graph_type
  tb <- apply_order(tbl, spec$group_order)
  long <- switch(tbl$type,
    column = if (gt %in% c("dot", "bar", "box", "violin", "before_after")) {
      if (gt == "before_after") tb$paired <- TRUE
      column_long(tb) },
    grouped = if (gt != "interaction") grouped_long(tb),
    xy = if (gt == "scatter") xy_long(tb),
    nested = if (gt == "superplot") nested_long(tb),
    NULL)
  if (is.null(long) || !nrow(long) || !inherits(p, "ggplot") || inherits(p, "patchwork")) return(NULL)
  b <- ggplot2::ggplot_build(p)
  for (i in seq_along(p$layers)) {
    if (!inherits(p$layers[[i]]$geom, "GeomPoint")) next
    d <- b$data[[i]]
    if (nrow(d) == nrow(long)) {
      if (isTRUE(spec$y_log)) d$y <- 10^d$y
      return(data.frame(.row = long$.row, .col = long$.col, x = d$x, y = d$y, check.names = FALSE))
    }
  }
  NULL
}

#' Nearest drawn point to a click, if it is close enough (distance as a fraction of the
#' plotting area). Returns the matching row of point_map() or NULL.
nearest_point <- function(pm, x, y, xrange, yrange, tol = 0.03) {
  if (is.null(pm) || !nrow(pm) || is.null(x) || is.null(y)) return(NULL)
  d <- sqrt(((pm$x - x) / diff(xrange))^2 + ((pm$y - y) / diff(yrange))^2)
  k <- which.min(d)
  if (length(k) && is.finite(d[k]) && d[k] <= tol) pm[k, ] else NULL
}

#' Ring drawn around the selected point in the interactive view (not in exports)
highlight_point <- function(p, pm, sel, spec) {
  if (is.null(sel) || is.null(pm) || inherits(p, "patchwork")) return(p)
  hit <- pm[pm$.row == sel$row & pm$.col == sel$col, , drop = FALSE]
  if (!nrow(hit)) return(p)
  p + ggplot2::annotate("point", x = hit$x[1], y = hit$y[1], shape = 21, colour = "#E8590C", fill = NA,
                        size = max(4, (spec$point_size %||% 2.5) * 2.6), stroke = 1.8)
}

# SuperPlot (nested data) -------------------------------------------------------------------------
#' SuperPlot (Lord et al. 2020): every sub-sample as a small point coloured by its unit, each
#' unit's mean as a large point in the same colour, and the summary (mean or median with the
#' chosen error bar) computed from the unit means, so the error bar and brackets reflect n =
#' units. When the same units are in every group, their means are joined by lines.
plot_superplot <- function(tbl, spec, result) {
  design <- table_design(tbl)
  l <- nested_long(tbl); a <- aggregate_to_units(l); st <- nested_structure(l)
  lv <- levels(l$group)
  if (st == "independent") {      # colour = position of the unit within its group (no pairing implied, no legend)
    a$key <- factor(stats::ave(seq_len(nrow(a)), a$group, FUN = seq_along))
  } else a$key <- factor(a$unit, levels = levels(l$unit))
  l$key <- a$key[match(paste(l$group, l$unit, sep = "\r"), paste(a$group, a$unit, sep = "\r"))]
  keys <- levels(a$key)
  base <- if (spec$palette == "Viridis" || length(keys) > 8) grDevices::hcl.colors(length(keys), "Dark 3") else palette_colors(spec$palette, length(keys))
  ucol <- stats::setNames(base, keys)
  sm <- do.call(rbind, lapply(lv, function(g) { b <- err_bounds(a$value[a$group == g], spec$center, spec$error)
    data.frame(group = g, center = b[["center"]], lo = b[["lo"]], hi = b[["hi"]]) }))
  sm$group <- factor(sm$group, levels = lv); a$group <- factor(a$group, levels = lv)
  p <- ggplot2::ggplot(l, ggplot2::aes(x = group, y = value)) +
    ggplot2::geom_point(ggplot2::aes(colour = key), position = ggplot2::position_jitter(width = max(spec$jitter, 0.05) * 1.6, height = 0, seed = 1),
                        size = spec$point_size * 0.55, alpha = min(1, spec$point_alpha * 0.6), shape = 16)
  if (st != "independent")
    p <- p + ggplot2::geom_line(data = a, ggplot2::aes(x = group, y = value, group = unit, colour = key), linewidth = spec$line_width * 0.8, alpha = 0.7)
  if (spec$error != "none")
    p <- p + ggplot2::geom_errorbar(data = sm, inherit.aes = FALSE, ggplot2::aes(x = group, ymin = lo, ymax = hi), width = spec$err_width, linewidth = spec$line_width)
  p <- p + ggplot2::geom_errorbar(data = sm, inherit.aes = FALSE, ggplot2::aes(x = group, ymin = center, ymax = center),
                                  width = spec$err_width * 2.2, linewidth = spec$line_width * 1.4) +
    ggplot2::geom_point(data = a, ggplot2::aes(x = group, y = value, fill = key), shape = 21, colour = "black",
                        size = spec$point_size * 1.7, stroke = spec$line_width * 0.9,
                        position = ggplot2::position_jitter(width = if (st == "independent") max(spec$jitter, 0.05) * 0.6 else 0, height = 0, seed = 2)) +
    ggplot2::scale_colour_manual(values = ucol, aesthetics = c("colour", "fill"),
                                 guide = if (st == "independent") "none" else ggplot2::guide_legend(title = tools::toTitleCase(design$unit_name)))
  ytop <- max(c(l$value, sm$hi), na.rm = TRUE); ybot <- min(c(l$value, sm$lo), na.rm = TRUE)
  if (isTRUE(spec$sig_show) && !is.null(result) && !is.null(result$posthoc) && !is.null(result$unit_info))
    p <- add_brackets(p, result$posthoc, lv, ytop, ybot, spec)
  err_txt <- if (spec$error == "none") "" else sprintf("; line and error bar: %s of the %s means",
    if (spec$center == "median") "median with interquartile range" else tolower(ERROR_LABELS[[spec$error]]), design$unit_name)
  p <- p + ggplot2::labs(x = spec$x_title %||% "", y = spec$y_title %||% attr(l, "names_guv")[3] %||% "Value",
                         caption = paste(strwrap(sprintf("Small points: %s; large points: %s means%s (n = %s).", plural_word(2, design$sub_name), design$unit_name, err_txt,
                                                         plural_word(2, design$unit_name)), width = max(40, round(spec$width * 13))), collapse = "\n"))
  y_scale(p, spec)
}

# Axis break --------------------------------------------------------------------------------
#' Can this graph take a y-axis break? (linear y axis, one panel, categories or numbers on x)
axis_break_ok <- function(tbl, spec) {
  tbl$type %in% c("column", "nested", "grouped", "xy") && !isTRUE(spec$y_log) &&
    !spec$graph_type %in% c("roc", "estimation", "boot_dist", "pca_scores", "pca_biplot", "pca_scree", "pca_loadings", "volcano", "heatmap", "corr_heatmap")
}

#' Suggest where to break: the largest gap between consecutive sorted values (if it covers at
#' least 30% of the range), as c(from, to) with a little margin on each side.
suggest_axis_break <- function(tbl) {
  v <- switch(tbl$type, column = column_long(tbl)$value, nested = nested_long(tbl)$value, grouped = grouped_long(tbl)$value, xy = xy_long(tbl)$y, NULL)
  v <- sort(unique(v[is.finite(v)])); if (length(v) < 3) return(NULL)
  g <- diff(v); k <- which.max(g)
  if (g[k] < 0.3 * diff(range(c(0, v)))) return(NULL)
  pad <- 0.1 * g[k]
  signif(c(v[k] + pad, v[k + 1] - pad), 2)
}

#' Break the y axis between `from` and `to`: the plot is drawn twice, the lower part up to
#' `from` and the upper part from `to`, stacked with patchwork and marked with diagonal ticks.
#' Bars in the lower part stop at the break, so their length no longer matches the value:
#' Cleveland (1985) advises a clear, full break and a log scale where possible.
axis_break <- function(p, from, to, upper = 0.35) {
  b <- ggplot2::ggplot_build(p)
  yr <- b$layout$panel_params[[1]]$y.range %||% b$layout$panel_params[[1]]$y$continuous_range
  if (is.null(yr) || !is.finite(from) || !is.finite(to) || from >= to || from <= yr[1] || to >= yr[2])
    stop(sprintf("The break must lie inside the y axis (%s to %s), with 'from' below 'to'.", format(signif(yr[1], 4)), format(signif(yr[2], 4))), call. = FALSE)
  # two short diagonal strokes at the axis line, on the panel side (panels stay clipped so bars stop at the break)
  mark <- function(y, top) ggplot2::annotation_custom(grid::segmentsGrob(x0 = grid::unit(c(0, 0), "pt"), x1 = grid::unit(c(9, 9), "pt"),
                                                                         y0 = grid::unit(if (top) c(-9, -5) else c(1, 5), "pt"),
                                                                         y1 = grid::unit(if (top) c(-5, -1) else c(5, 9), "pt"),
                                                                         gp = grid::gpar(lwd = 1.6)),
                                                      xmin = -Inf, xmax = -Inf, ymin = y, ymax = y)
  lo <- p + ggplot2::coord_cartesian(ylim = c(yr[1], from), expand = FALSE) + mark(from, TRUE) +
    ggplot2::labs(title = NULL) + ggplot2::theme(plot.margin = ggplot2::margin(4, 5.5, 5.5, 5.5))
  hi <- p + ggplot2::coord_cartesian(ylim = c(to, yr[2] + 0.03 * diff(yr)), expand = FALSE) + mark(to, FALSE) +
    ggplot2::labs(caption = NULL, x = NULL) +
    ggplot2::theme(axis.line.x = ggplot2::element_blank(), axis.text.x = ggplot2::element_blank(),
                   axis.ticks.x = ggplot2::element_blank(), axis.title.x = ggplot2::element_blank(),
                   plot.margin = ggplot2::margin(5.5, 5.5, 4, 5.5))
  patchwork::wrap_plots(hi, lo, ncol = 1, heights = c(upper, 1 - upper), guides = "collect") +
    patchwork::plot_layout(axis_titles = "collect")
}
