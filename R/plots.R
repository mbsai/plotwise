# Graphs -------------------------------------------------------------------------
# A graph is described by a "spec": a plain list the UI edits. build_plot() turns
# (table, spec, analysis result) into a ggplot. Specs are easy to save as JSON.

PALETTES <- list(
  "Classic"                  = c("#1F1F1F", "#D62728", "#1F77B4", "#2CA02C", "#9467BD", "#FF7F0E", "#8C564B", "#E377C2"),
  "Colour-blind safe (Okabe-Ito)" = c("#0072B2", "#D55E00", "#009E73", "#CC79A7", "#E69F00", "#56B4E9", "#F0E442", "#000000"),
  "Nature (NPG)"             = c("#E64B35", "#4DBBD5", "#00A087", "#3C5488", "#F39B7F", "#8491B4", "#91D1C2", "#DC0000"),
  "NEJM"                     = c("#BC3C29", "#0072B5", "#E18727", "#20854E", "#7876B1", "#6F99AD", "#FFDC91", "#EE4C97"),
  "Lancet"                   = c("#00468B", "#ED0000", "#42B540", "#0099B4", "#925E9F", "#FDAF91", "#AD002A", "#ADB6B6"),
  "JAMA"                     = c("#374E55", "#DF8F44", "#00A1D5", "#B24745", "#79AF97", "#6A6599", "#80796B", "#1F1F1F"),
  "Science (AAAS)"           = c("#3B4992", "#EE0000", "#008B45", "#631879", "#008280", "#BB0021", "#5F559B", "#A20056"),
  "Grayscale"                = c("#000000", "#7F7F7F", "#BFBFBF", "#404040", "#A6A6A6", "#D9D9D9", "#262626", "#595959"),
  "Pastel"                   = c("#8DA0CB", "#FC8D62", "#66C2A5", "#E78AC3", "#A6D854", "#FFD92F", "#E5C494", "#B3B3B3"),
  "Bold"                     = c("#E41A1C", "#377EB8", "#4DAF4A", "#984EA3", "#FF7F00", "#A65628", "#F781BF", "#999999"),
  "Viridis"                  = NULL
)

# Fill patterns (for black-and-white printing) ------------------------------------------------
# Drawn with R's own tiling patterns (grid::pattern, R >= 4.2), which ggplot2 accepts as fill
# values and which the PNG, TIFF, PDF and SVG devices all support.
PATTERNS <- c("Solid colour" = "solid", "Empty (white)" = "empty", "Diagonal lines (/)" = "diagonal",
              "Diagonal lines (\\)" = "back_diagonal", "Cross-hatch" = "crosshatch", "Horizontal lines" = "horizontal",
              "Vertical lines" = "vertical", "Grid" = "grid", "Dots" = "dots")
PATTERN_CYCLE <- c("empty", "diagonal", "crosshatch", "dots", "back_diagonal", "horizontal", "grid", "vertical", "solid")

LINE_TYPES <- c(
  "Solid"     = "solid",
  "Dashed"    = "dashed",
  "Dotted"    = "dotted",
  "Dot-dash"  = "dotdash",
  "Long-dash" = "longdash"
)
LINETYPE_CYCLE <- c("solid", "dashed", "dotted", "dotdash", "longdash")
BW_SHAPES <- c(15L, 16L, 17L, 18L, 1L, 0L, 2L, 6L, 5L, 8L, 11L, 3L, 4L, 10L, 7L)

# One fill: a colour (solid), white (empty), or a repeating pattern drawn in `col` on white.
# spacing = tile size in mm; lwd = line width of the pattern.
fill_pattern <- function(type, col, spacing = 2.2, lwd = 0.8) {
  if (type == "solid") return(col)
  if (type == "empty") return("#FFFFFF")
  # the tile is spacing x spacing mm with its lower-left corner at (0, 0); everything is drawn in mm
  u <- function(v) grid::unit(v * spacing, "mm")
  gp <- grid::gpar(col = col, lwd = lwd, lineend = "square")
  seg <- function(x0, y0, x1, y1) grid::segmentsGrob(u(x0), u(y0), u(x1), u(y1), gp = gp)
  diag <- seg(c(-0.5, 0, 0.5), c(0.5, 0, -0.5), c(0.5, 1, 1.5), c(1.5, 1, 0.5))          # pieces over the corners make the tiles join
  back <- seg(c(-0.5, 0, 0.5), c(0.5, 1, 1.5), c(0.5, 1, 1.5), c(-0.5, 0, 0.5))
  g <- switch(type,
    diagonal = diag, back_diagonal = back, crosshatch = grid::gList(diag, back),
    horizontal = seg(0, 0.5, 1, 0.5), vertical = seg(0.5, 0, 0.5, 1), grid = grid::gList(seg(0, 0.5, 1, 0.5), seg(0.5, 0, 0.5, 1)),
    dots = grid::circleGrob(u(0.5), u(0.5), r = u(0.18), gp = grid::gpar(fill = col, col = NA)),
    stop("Unknown pattern: ", type))
  bg <- grid::rectGrob(u(0), u(0), u(1), u(1), just = c("left", "bottom"), gp = grid::gpar(fill = "white", col = NA))
  grid::pattern(grid::grobTree(bg, g), x = u(0), y = u(0), width = u(1), height = u(1), just = c("left", "bottom"), extend = "repeat")
}

# Fill values for the levels lv: the colours, or (fill_style = "pattern") one pattern per
# level, looked up by name in spec$pattern_map so a group keeps its pattern when reordered.
fill_values <- function(spec, lv, cols) {
  if (!identical(spec$fill_style, "pattern")) return(cols)
  cols <- ink_colours(cols); pm <- spec$pattern_map
  ty <- if (!is.null(pm) && all(lv %in% names(pm))) unname(pm[lv]) else rep_len(PATTERN_CYCLE, length(lv))
  stats::setNames(lapply(seq_along(lv), function(i) fill_pattern(ty[i], unname(cols[[i]]), spec$pattern_spacing %||% 2.2, spec$pattern_lwd %||% 0.8)), lv)
}

# Light colours darkened (relative luminance at most 0.4) so pattern lines and outlines stay
# visible on white and in black-and-white print; names are kept.
ink_colours <- function(cols) {
  out <- vapply(cols, function(c) { m <- grDevices::col2rgb(c)[, 1] / 255
    lum <- sum(c(0.2126, 0.7152, 0.0722) * ifelse(m <= 0.03928, m / 12.92, ((m + 0.055) / 1.055)^2.4))
    if (lum <= 0.4) return(c)
    f <- 1; for (k in 1:30) { f <- f * 0.9; mm <- m * f
      if (sum(c(0.2126, 0.7152, 0.0722) * ifelse(mm <= 0.03928, mm / 12.92, ((mm + 0.055) / 1.055)^2.4)) <= 0.4) break }
    grDevices::rgb(mm[1], mm[2], mm[3]) }, "")
  stats::setNames(out, names(cols))
}

# Text labels inside the plot. With spec$label_repel (default), labels are moved apart so they
# do not overlap, with a thin leader line back to their point (ggrepel; fixed seed, so the
# layout is the same on every redraw; no label is dropped). Otherwise plain text above the point.
# `size` is in ggplot2 text units and is scaled by spec$label_scale.
# Repelled text labels when ggrepel is installed (it is optional); plain labels above the points otherwise
pw_text_repel <- function(...) {
  if (requireNamespace("ggrepel", quietly = TRUE)) return(ggrepel::geom_text_repel(...))
  a <- list(...); a <- a[setdiff(names(a), c("seed", "max.overlaps", "box.padding", "point.padding", "min.segment.length", "segment.colour", "segment.size", "bg.colour", "bg.r", "force"))]
  do.call(ggplot2::geom_text, c(a, list(vjust = -0.8)))
}

text_labels <- function(data, mapping, spec, size = 3.5, colour = "grey15", box = FALSE, vjust = -0.8) {
  size <- size * (spec$label_scale %||% 1)
  if (isTRUE(spec$label_repel %||% TRUE) && requireNamespace("ggrepel", quietly = TRUE)) {
    args <- list(data = data, mapping = mapping, size = size, colour = colour, family = spec$font_family, inherit.aes = FALSE, show.legend = FALSE,
                 seed = 1, max.overlaps = Inf, box.padding = 0.35, point.padding = 0.15, min.segment.length = 0.2,
                 segment.colour = "grey55", segment.size = 0.3)
    if (!box) args <- c(args, list(bg.colour = "white", bg.r = 0.12))                     # thin white halo: readable over points
    if (box) do.call(ggrepel::geom_label_repel, c(args, list(fill = "white", label.size = 0.15, label.padding = grid::unit(0.12, "lines"))))
    else do.call(ggrepel::geom_text_repel, args)
  } else if (box) ggplot2::geom_label(data = data, mapping = mapping, size = size, colour = colour, family = spec$font_family, inherit.aes = FALSE,
                                      show.legend = FALSE, vjust = vjust / 2, linewidth = 0.15, fill = "white", label.padding = grid::unit(0.12, "lines"))
  else ggplot2::geom_text(data = data, mapping = mapping, size = size, colour = colour, family = spec$font_family, inherit.aes = FALSE,
                          show.legend = FALSE, vjust = vjust)
}

# Outline (stroke) of bars, boxes and violins: the group colour (default), black, or one
# chosen colour. Returned as extra geom arguments; points and error bars are not affected.
outline_arg <- function(spec) {
  switch(spec$outline_mode %||% "group", black = list(colour = "black"),
         custom = list(colour = spec$outline_col %||% "#000000"), list())
}
outlined <- function(geom, spec, ...) do.call(geom, c(list(...), outline_arg(spec)))

# Fill opacity of bars / boxes / violins: patterns are drawn opaque
fill_alpha <- function(spec, outline = 0) {
  if (identical(spec$fill_style, "pattern")) 1 else if (identical(spec$fill_style, "outline")) outline else spec$bar_alpha
}

# Colour scale for outlines and points, plus a fill scale (colours or patterns)
colour_fill_scales <- function(spec, lv, cols, fill = TRUE) {
  if (fill && identical(spec$fill_style, "pattern")) cols <- ink_colours(cols)
  c(list(ggplot2::scale_colour_manual(values = cols)), if (fill) list(ggplot2::scale_fill_manual(values = fill_values(spec, lv, cols))))
}

# Swatches offered under each colour picker: the scheme's colours plus lighter tints of them
# (for fills), or for Grayscale a ramp from black to white.
scheme_swatches <- function(name) {
  if (identical(name, "Grayscale")) return(grDevices::grey(seq(0, 1, length.out = 12)))
  base <- if (identical(name, "Viridis")) grDevices::hcl.colors(8, "viridis") else PALETTES[[name]] %||% PALETTES[[1]]
  tint <- grDevices::rgb(t(grDevices::col2rgb(base) / 255 * 0.45 + 0.55))
  unique(toupper(c(base, tint)))
}

palette_colors <- function(name, n, custom = NULL) {
  if (is.null(name) || !length(name) || is.na(name[1]) || !nzchar(name[1])) name <- names(PALETTES)[1]   # input not ready yet
  name <- name[1]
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
             "Beeswarm plot (packed points + summary)" = "beeswarm",
             "Bar graph with points" = "bar",
             "Lollipop plot" = "lollipop",
             "Box & whiskers" = "box",
             "Violin plot" = "violin",
             "Raincloud plot (half-violin + box + points)" = "raincloud",
             "Ridgeline plot (stacked density)" = "ridgeline",
             "Cumulative distribution (ECDF)" = "ecdf",
             "Mean & error bar only" = "mean_err",
             "Before-after (paired lines)" = "before_after",
             "Paired dumbbell (col 1 \u2192 col 2)" = "dumbbell",
             "Waterfall change plot" = "waterfall",
             "Bland-Altman plot (difference vs mean)" = "bland_altman",
             "ROC curve (column 1 = controls, column 2 = patients)" = "roc",
             "Estimation plot (differences with bootstrap 95% CIs)" = "estimation",
             "Bootstrap distribution (after a bootstrap analysis)" = "boot_dist",
             "Residual diagnostics (residuals vs fitted & Q-Q)" = "anova_diag"),
  xy = c("Scatter plot (+ fitted line)" = "scatter",
         "Smooth trend (LOESS + CI)" = "loess",
         "2D density contours + points" = "density_2d",
         "Shaded area curve" = "area",
         "Points connected by lines" = "line",
         "Spectrum / trace with peak callouts" = "spectrum",
         "Dual Y-axis overlay (left & right Y)" = "dual_y",
         "Threshold-coloured line (pLDDT style)" = "threshold_line",
         "Nonlinear curve fit (Boltzmann / MM / Hill)" = "curve_fit",
         "Dose-response curve (log X axis)" = "dose_curve",
         "Bootstrap distribution (after a bootstrap analysis)" = "boot_dist"),
  grouped = c("Grouped scatter dot plot" = "grouped_dot",
              "Grouped bar graph" = "grouped_bar",
              "Grouped box & whiskers" = "grouped_box",
              "Grouped violin plot" = "grouped_violin",
              "Factor \u00D7 factor summary heatmap" = "grouped_heatmap",
              "Interaction plot (means joined by lines)" = "interaction",
              "Repeated-measures trajectories (spaghetti + means)" = "rm_spaghetti",
              "Actogram (one row per day, one column per group)" = "actogram",
              "Residual diagnostics (residuals vs fitted & Q-Q)" = "anova_diag"),
  survival = c("Kaplan-Meier survival curve" = "km", "Cumulative incidence (1 \u2212 survival)" = "cum_incidence",
               "Restricted mean survival time (shaded area up to \u03C4)" = "rmst",
               "Follow-up curve (reverse Kaplan-Meier)" = "reverse_km"),
  contingency = c("Grouped bars (counts)" = "grouped_bar", "Stacked bars (counts)" = "stacked_bar",
                  "Stacked bars (percent)" = "percent_bar",
                  "Balloon / dot matrix" = "balloon",
                  "Mosaic / Marimekko plot" = "mosaic",
                  "Sankey flow (rows \u2192 columns)" = "sankey",
                  "Proportions with 95% CI (trend / groups)" = "prop_ci"),
  dataset = c("Forest plot of coefficients / odds / hazard / rate ratios" = "forest", "Residual diagnostics (linear regression)" = "reg_diag",
              "Predicted probability (logistic regression)" = "pred_prob", "ROC comparison (two biomarkers)" = "roc_compare",
              "Alluvial / Sankey (categorical columns as stages)" = "alluvial"),
  nested = c("SuperPlot (every sub-sample + unit means)" = "superplot",
             "Scatter dot plot of unit means" = "dot",
             "Beeswarm plot of unit means" = "beeswarm",
             "Bar graph of unit means with points" = "bar",
             "Lollipop plot of unit means" = "lollipop",
             "Box & whiskers of unit means" = "box",
             "Raincloud plot of unit means" = "raincloud",
             "Ridgeline plot of unit means" = "ridgeline",
             "Cumulative distribution (ECDF) of unit means" = "ecdf"),
  multivariable = c("PCA scores plot" = "pca_scores", "PCA biplot (scores + loadings)" = "pca_biplot",
                    "Scree plot (variance explained)" = "pca_scree", "PC1 loadings" = "pca_loadings",
                    "Parallel coordinates profile" = "parallel",
                    "Radar / spider profile" = "radar",
                    "Volcano plot (two groups, every variable)" = "volcano", "Heatmap with clustering" = "heatmap",
                    "Correlation heatmap (variables)" = "corr_heatmap")
)

NO_FLIP_GRAPHS <- c(
  "ridgeline", "dumbbell", "heatmap", "corr_heatmap", "grouped_heatmap",
  "radar", "anova_diag", "reg_diag", "estimation", "mosaic", "sankey", "alluvial", "actogram",
  "roc", "roc_compare", "km", "cum_incidence", "rmst", "reverse_km", "dual_y"
)

flip_ok <- function(spec) {
  isTRUE(spec$flip) && !isTRUE(spec$y_break) && !(spec$graph_type %in% NO_FLIP_GRAPHS)
}

Y_NUM_FMTS <- c(
  "Automatic" = "auto",
  "Commas (1,000)" = "comma",
  "Percent (0.5 \u2192 50%)" = "percent_prop",
  "Percent suffix (50 \u2192 50%)" = "percent_raw",
  "Scientific (1e+03)" = "scientific",
  "Scientific (a \u00D7 10\u207F)" = "sci_math",
  "Log10 powers (10\u00B3)" = "log10",
  "Fold change (values are log2: 1, 2, 4 \u2026)" = "fold_log2"
)

#' Graph settings
#'
#' A graph is described by a list of settings (a "spec"). `default_spec()` returns every setting
#' with its default for a table type; [build_plot()] fills in any setting you leave out, so a spec
#' only needs the settings you change. Commonly changed settings: `graph_type` (see
#' [list_graphs()]), `center` (`"mean"`, `"median"`), `error` (`"sd"`, `"sem"`, `"ci95"`,
#' `"none"`), `show_points`, `palette` (for example `"Colour-blind safe (Okabe-Ito)"`,
#' `"Grayscale"`), `title`, `x_title`, `y_title`, `y_min`, `y_max`, `y_log`, `base_size`,
#' `font_family`, `legend_pos` and `sig_show` (significance brackets from the analysis).
#'
#' @param type A table type (see [pw_table()]).
#' @return A named list of settings.
#' @examples
#' s <- default_spec("column")
#' s$graph_type
#' length(s)
#' @export
default_spec <- function(type) {
  list(
    graph_type = unname(GRAPH_TYPES[[type]][1]),
    flip = FALSE, panels = FALSE,
    center = "mean", error = "sd",
    show_points = TRUE, show_values = FALSE, point_size = 2.5, point_alpha = 0.85, point_shape = 16, point_stroke = 0.6, jitter = 0.12,
    bar_width = 0.6, bar_alpha = 0.35, fill_style = "filled", outline_mode = "group", outline_col = "#000000", patterns = character(), pattern_spacing = 2.2, pattern_lwd = 0.8, line_width = 0.7, err_width = 0.25,
    palette = "Classic", colors = character(),
    theme = "classic", base_size = 14, font_family = "sans", bold_titles = TRUE,
    axis_title_scale = 1, axis_text_scale = 1, bold_axis_text = FALSE,
    grid = "auto", panel_border = "auto", frame_lwd = NA_real_, minor_ticks = FALSE, panel_bg = "white", aspect = "auto",
    title = "", subtitle = "", title_align = "center", caption_custom = "", x_title = NULL, y_title = NULL,
    y_min = NA_real_, y_max = NA_real_, y_log = FALSE, y_reverse = FALSE, y_from_zero = TRUE, y_num_fmt = "auto", x_angle = 0,
    x_min = NA_real_, x_max = NA_real_, x_log = FALSE, x_reverse = FALSE, x_num_fmt = "auto",
    hline_y = NA_real_, hline_label = "", vline_x = NA_real_, vline_label = "", ref_linetype = "dashed",
    yband_min = NA_real_, yband_max = NA_real_,
    ridge_overlap = 1.4, ridge_median = TRUE, ridge_overlay = FALSE, waterfall_mode = "pct", dumbbell_sort = "delta", loess_span = 0.75, parallel_scale = "zscore",
    legend_pos = if (type == "column") "none" else if (type == "dataset") "bottom" else "right",
    legend_x = 0.96, legend_y = 0.96, legend_frame = FALSE,
    gap_title_x = 6, gap_title_y = 6, gap_ticks = 3, gap_legend = 11,   # spacing in points
    legend_layout = "auto", legend_box = "auto", legend_align = "center", legend_text_scale = 1, legend_title = TRUE,
    vary_shapes = FALSE, custom_linetypes = FALSE, linetypes = character(),
    bar_connect = FALSE, bar_connect_col = "#DC2626", err_upper = FALSE, bar_sig_shade = FALSE,
    ba_mean = FALSE, rm_numeric_x = FALSE, rm_band = FALSE, actogram_double = TRUE, actogram_ymax = NA_real_, actogram_one_colour = FALSE,
    peak_auto = TRUE, peak_n = 5, peak_prom = 0.05, peak_arrow = TRUE,
    y2_title = "", y2_min = NA_real_, y2_max = NA_real_, y2_linetype = "dotted",
    top_x_label = "", top_x_scale = 1, top_x_offset = 0,
    thresh_preset = "plddt", thresh_breaks = "50, 70, 90", thresh_cols = "#FF7D45, #FFDB13, #65CBF3, #0053D6",
    curve_model = "boltzmann", curve_drop_mid = TRUE, curve_eq_box = TRUE,
    annotations = list(), inset_img = NULL,
    sig_show = TRUE, sig_style = "stars", sig_hide_ns = TRUE, sig_custom = FALSE, sig_pairs = NULL,
    sig_size = 5, sig_offset = 0, sig_spacing = 1,
    fit_line = TRUE, fit_ci = TRUE,
    ellipses = TRUE, point_labels = FALSE, label_repel = TRUE, label_scale = 1, show_caption = TRUE, caption_align = "left",
    km_ci = FALSE, km_censor = TRUE, km_risk = TRUE, km_median = FALSE, km_percent = TRUE,
    dose_ec50 = TRUE,
    sp_colour = "unit", sp_show_subs = TRUE, sp_sub_size = 1.4, sp_sub_alpha = 0.5, sp_sub_spread = 0.19, sp_unit_size = 4.25, sp_unit_shape = 21,
    sp_lines = TRUE, sp_legend = TRUE, sp_caption = TRUE,
    vol_label_size = 1, vol_label_vars = "", vol_lines = TRUE, vol_label_box = FALSE,
    hm_rows_cluster = TRUE, hm_cols_cluster = TRUE, hm_col_order = "cluster", hm_zlim = 0, hm_low = "#2166AC", hm_mid = "#FFFFFF", hm_high = "#B2182B",
    hm_row_size = 1, hm_col_size = 1, hm_row_labels = TRUE, hm_col_labels = TRUE, hm_borders = FALSE, hm_label_align = "left", hm_top = 50, hm_values = TRUE, hm_value_size = 1, hm_triangle = "lower",
    fo_sort = "model", fo_values = FALSE, fo_ref_line = TRUE,
    volcano_labels = 10, hm_scale = "row", hm_dist = "euclidean", hm_link = "average", hm_cluster = TRUE, hm_cor = "pearson", hm_palette = "diverging",
    y_break = FALSE, y_break_from = NA_real_, y_break_to = NA_real_, y_break_upper = 0.35,
    width = 5, height = 4, dpi = 300
  )
}

GRAPH_PRESETS <- list(
  default = list(label = "Standard (5 \u00D7 4 in, 300 dpi)",
                 width = 5, height = 4, dpi = 300, base_size = 14, theme = "classic", font_family = "sans",
                 line_width = 0.7, point_size = 2.5),
  nature_single = list(label = "Nature / Cell \u2014 1 column (89 mm)",
                       width = 3.5, height = 2.8, dpi = 600, base_size = 9, theme = "journal", font_family = "sans",
                       line_width = 0.5, point_size = 1.75),
  nature_double = list(label = "Nature / Cell \u2014 2 columns (183 mm)",
                       width = 7.2, height = 4.5, dpi = 600, base_size = 10, theme = "journal", font_family = "sans",
                       line_width = 0.6, point_size = 2.0),
  nejm_lancet = list(label = "NEJM / Lancet \u2014 1 column (85 mm)",
                     width = 3.35, height = 2.8, dpi = 600, base_size = 9, theme = "classic", font_family = "sans",
                     line_width = 0.5, point_size = 1.75, palette = "Colour-blind safe (Okabe-Ito)"),
  slide = list(label = "Presentation slide (16:9)",
               width = 8, height = 4.5, dpi = 300, base_size = 18, theme = "classic", font_family = "sans",
               line_width = 1.0, point_size = 3.25, palette = "Colour-blind safe (Okabe-Ito)"),
  bw_print = list(label = "Black & white print (hatching)",
                  width = 5, height = 4, dpi = 600, base_size = 12, theme = "classic", font_family = "sans",
                  line_width = 0.7, point_size = 2.25, palette = "Grayscale", fill_style = "pattern", outline_mode = "black")
)

# Apply a publication or output preset to a graph spec list
apply_graph_preset <- function(spec, preset_id) {
  if (is.null(preset_id) || !nzchar(preset_id) || !preset_id %in% names(GRAPH_PRESETS)) return(spec)
  p <- GRAPH_PRESETS[[preset_id]]
  for (nm in setdiff(names(p), "label")) {
    if (!is.null(p[[nm]])) spec[[nm]] <- p[[nm]]
  }
  spec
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

ERROR_LABELS <- c(sd = "Mean \u00b1 SD", sem = "Mean \u00b1 SEM", ci95 = "Mean with 95% CI", none = "Mean")

# Group order and colours ---------------------------------------------------------
# Groups that get a colour (legend items), in data order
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

# What the colour pickers on the Graph page stand for, for this graph: list(names, defaults);
# defaults NULL = the chosen colour scheme. A SuperPlot coloured by unit gets one picker per
# unit; a volcano plot one per result class; a forest plot significant / not significant.
graph_colour_items <- function(tbl, graph_type, sp_colour = "unit") {
  if (identical(graph_type, "superplot") && identical(sp_colour, "unit")) { k <- superplot_keys(tbl); return(list(names = k$labels, defaults = NULL)) }
  if (identical(graph_type, "superplot") && identical(sp_colour, "single")) return(list(names = "All points", defaults = NULL))
  if (identical(graph_type, "volcano")) return(list(names = c("Higher", "Lower", "Not significant"), defaults = unname(VOLCANO_COLS)))
  if (identical(graph_type, "forest")) return(list(names = c("Significant (p < \u03b1)", "Not significant"), defaults = unname(FOREST_COLS)))
  if (identical(graph_type, "waterfall")) return(list(names = c("Increase (\u2265 0)", "Decrease (< 0)"), defaults = NULL))
  if (identical(graph_type, "rm_spaghetti") && identical(tbl$type, "grouped")) {
    l <- grouped_long(tbl); st <- grouped_rm_structure(l)
    if (st$kind == "mixed" && identical(st$within, "B")) return(list(names = levels(l$A), defaults = NULL))
  }
  if (graph_type %in% c("corr_heatmap", "grouped_heatmap", "reg_diag", "anova_diag", "pred_prob", "bland_altman", "prop_ci", "roc_compare", "threshold_line")) return(list(names = character(), defaults = NULL))
  list(names = colour_groups(tbl), defaults = NULL)
}

# Which option panels of the Graph page apply to a graph (the others are hidden)
graph_panels <- function(type, graph_type) {
  brackets <- type %in% c("column", "nested", "grouped") &&
    graph_type %in% c("dot", "beeswarm", "bar", "lollipop", "box", "violin", "raincloud", "mean_err", "superplot", "grouped_dot", "grouped_bar", "grouped_box", "grouped_violin")
  no_order <- c("heatmap", "corr_heatmap", "forest", "reg_diag", "anova_diag", "pred_prob", "volcano", "pca_scree", "pca_loadings", "boot_dist", "roc", "dose_curve", "bland_altman", "roc_compare", "waterfall", "threshold_line")
  no_points <- c("heatmap", "corr_heatmap", "grouped_heatmap", "anova_diag", "km", "cum_incidence", "reverse_km", "rmst", "roc_compare")
  c(`Group order` = !graph_type %in% no_order && type != "dataset",
    Colours = !graph_type %in% c("corr_heatmap", "grouped_heatmap", "reg_diag", "anova_diag", "threshold_line"),
    `Points & lines` = !graph_type %in% no_points,
    Significance = brackets,
    Legend = !graph_type %in% c("reg_diag", "anova_diag", "pca_scree", "pca_loadings", "boot_dist", "estimation", "bland_altman", "prop_ci", "lollipop"))
}

# Categories the user can reorder: the X-axis categories, or the legend items when the
# X axis is numeric. Returns list(items, label).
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

# Apply a user-chosen order to a table (for plotting only)
apply_order <- function(tbl, ord) {
  if (!length(ord)) return(tbl)
  if (tbl$type == "column") tbl$data <- tbl$data[ord_levels(names(tbl$data), ord)]
  else if (tbl$type == "xy" && !isTRUE(tbl$replicates)) tbl$data <- tbl$data[c(names(tbl$data)[1], ord_levels(names(tbl$data)[-1], ord))]
  else tbl$level_order <- ord
  tbl
}

# Colours for the levels being drawn, looked up by group name so that a group keeps its
# colour when the order changes
group_cols <- function(spec, lv) {
  cm <- spec$color_map
  if (!is.null(cm) && all(lv %in% names(cm))) cm[lv] else stats::setNames(palette_colors(spec$palette, length(lv), spec$colors), lv)
}

# Main builder
# Fill a graph spec with defaults. utils::modifyList() silently drops unnamed list elements, so
# list-of-lists settings (the callouts in `annotations`) are carried over as given.
merge_spec <- function(defaults, spec) {
  out <- utils::modifyList(defaults, spec)
  if (!is.null(spec$annotations)) out$annotations <- spec$annotations
  out
}

#' Draw a graph
#'
#' Builds a publication-quality `ggplot2` graph of a table. Settings not given in `spec` take
#' their defaults ([default_spec()]). When `result` is given, the graph shows the analysis'
#' significance brackets, fitted curves or estimates where the graph type supports them.
#'
#' @param tbl A `pw_table`.
#' @param spec A list of graph settings (see [default_spec()]); `list()` for the defaults.
#' @param result Optional `pw_result` from [run_analysis()] on the same table.
#' @return A `ggplot` object.
#' @seealso [plot.pw_result()], [save_plot()].
#' @examples
#' tb <- example_table("plantgrowth")
#' p <- build_plot(tb, list(graph_type = "box", palette = "Colour-blind safe (Okabe-Ito)"))
#' p <- build_plot(tb, list(graph_type = "bar", error = "sem"), run_analysis(tb, "anova"))
#' @export
build_plot <- function(tbl, spec, result = NULL) {
  spec <- merge_spec(default_spec(tbl$type), spec)
  cg <- tryCatch(colour_groups(tbl), error = function(e) NULL)
  if (length(cg)) spec$color_map <- stats::setNames(palette_colors(spec$palette, length(cg), spec$colors), cg)
  if (length(cg)) { pt <- spec$patterns %||% character(); pt <- ifelse(seq_along(cg) <= length(pt) & !is.na(pt[seq_along(cg)]) & nzchar(pt[seq_along(cg)]) & pt[seq_along(cg)] %in% PATTERNS, pt[seq_along(cg)], rep_len(PATTERN_CYCLE, length(cg)))
                    spec$pattern_map <- stats::setNames(pt, cg) }
  tbl <- apply_order(tbl, spec$group_order)
  if (identical(spec$graph_type, "estimation")) return(plot_estimation(tbl, spec, result))   # themes its own panels
  if (identical(spec$graph_type, "heatmap")) return(plot_heatmap(tbl, spec))                  # themes its own panels
  if (identical(spec$graph_type, "anova_diag") && tbl$type %in% c("column", "grouped")) return(plot_anova_diagnostics(tbl, spec, result))
  if (tbl$type == "dataset") {
    if (identical(spec$graph_type, "alluvial"))
      return(apply_theme(plot_alluvial_dataset(tbl, spec), spec) + ggplot2::theme(axis.line.y = ggplot2::element_blank(), axis.ticks = ggplot2::element_blank()))
    if (identical(spec$graph_type, "roc_compare")) {
      if (!identical(result$test, "roc_compare")) result <- tryCatch(run_analysis(tbl, "roc_compare"), error = function(e) NULL)
      return(apply_theme(add_ref_lines(plot_roc_compare(tbl, spec, result), spec), spec))
    }
    reg_tests <- c("multi_linreg", "logistic", "multi_cox", "poisson_reg", "negbin_reg", "ordinal_reg")
    if (is.null(result) || !result$test %in% reg_tests) result <- run_analysis(tbl, advise(tbl, "regression_multi")$test)
    if (identical(spec$graph_type, "reg_diag")) {
      if (!identical(result$test, "multi_linreg")) stop("Residual diagnostics are for linear regression; for other regression models use the forest plot instead.", call. = FALSE)
      return(plot_reg_diagnostics(result, spec))
    }
    if (identical(spec$graph_type, "pred_prob") && !identical(result$test, "logistic")) stop("Predicted probability is for logistic regression.", call. = FALSE)
    dp <- apply_theme(add_ref_lines(if (identical(spec$graph_type, "pred_prob")) plot_predicted_prob(result, spec) else plot_forest(result, spec), spec), spec)
    if (flip_ok(spec)) dp <- dp + ggplot2::coord_flip()
    return(dp)
  }
  if (identical(spec$graph_type, "corr_heatmap")) return(plot_corr_heatmap(tbl, spec))
  p <- if (identical(spec$graph_type, "boot_dist")) plot_boot_dist(spec, result) else switch(tbl$type,
    column = plot_column(tbl, spec, result),
    nested = if (spec$graph_type == "superplot") plot_superplot(tbl, spec, result) else {
               ct <- units_to_column(tbl); ct$data <- ct$data[ord_levels(names(ct$data), spec$group_order)]
               plot_column(ct, spec, result) },
    xy = if (spec$graph_type == "dose_curve") plot_dose(tbl, spec, result) else plot_xy(tbl, spec),
    grouped = panel_split(plot_grouped(tbl, spec, result), tbl, spec),
    contingency = plot_contingency(tbl, spec),
    survival = return(plot_survival(tbl, spec, result)),   # themes its own panels
    multivariable = if (identical(spec$graph_type, "volcano")) plot_volcano(tbl, spec, result)
                    else if (identical(spec$graph_type, "parallel")) plot_parallel(tbl, spec)
                    else if (identical(spec$graph_type, "radar")) plot_radar(tbl, spec)
                    else plot_pca(tbl, spec, result))
  p <- apply_theme(add_annotations(add_ref_lines(p, spec), spec), spec)
  if (flip_ok(spec) && inherits(p, "ggplot") && !inherits(p, "patchwork")) p <- p + ggplot2::coord_flip()
  p <- panel_split_theme(p, tbl, spec)
  if (identical(spec$graph_type, "actogram") && inherits(p, "ggplot")) p <- actogram_theme(p)
  p <- apply_inset(p, spec)
  p <- fit_legend_row(p, spec)
  if (isTRUE(spec$y_break) && axis_break_ok(tbl, spec)) p <- axis_break(p, spec$y_break_from, spec$y_break_to, spec$y_break_upper %||% 0.35)
  p
}

# "Legend items in one row" above or below the plot: if the row is wider than the graph,
# shrink the legend text just enough to fit (down to 55% of the chosen size).
fit_legend_row <- function(p, spec) {
  if (!identical(spec$legend_layout, "row") || !(spec$legend_pos %||% "") %in% c("top", "bottom") || !inherits(p, "ggplot")) return(p)
  avail <- (spec$width %||% 5) * 0.96
  w <- function(q) { g <- tryCatch(ggplot2::ggplotGrob(q), error = function(e) NULL); if (is.null(g)) return(0)
    i <- grep("^guide-box", g$layout$name); if (!length(i)) return(0)
    max(vapply(g$grobs[i], function(x) if (inherits(x, "zeroGrob")) 0 else grid::convertWidth(grid::grobWidth(x), "in", valueOnly = TRUE), 0)) }
  sc <- spec$legend_text_scale %||% 1
  for (k in 1:3) {
    cur <- w(p); if (cur <= avail || sc <= 0.55) break
    sc <- max(0.55, sc * (avail / cur) * 0.97)
    p <- p + legend_theme(utils::modifyList(spec, list(legend_text_scale = sc)))
  }
  p
}

bar_sig_status <- function(long, lv, result = NULL) {
  alpha <- if (!is.null(result$alpha)) result$alpha else 0.05
  ref <- lv[1]
  sig_map <- stats::setNames(rep("Not significant", length(lv)), lv)
  if (length(lv) < 2L) return(sig_map)

  if (!is.null(result) && !is.null(result$posthoc) && nrow(result$posthoc) > 0) {
    ph <- result$posthoc
    sub_ref <- ph[ph$group1 == ref | ph$group2 == ref, , drop = FALSE]
    if (nrow(sub_ref) > 0) {
      for (g in setdiff(lv, ref)) {
        hits <- sub_ref$p_adj[(sub_ref$group1 == g & sub_ref$group2 == ref) | (sub_ref$group2 == g & sub_ref$group1 == ref)]
        if (length(hits) && any(is.finite(hits) & hits < alpha)) sig_map[g] <- "Significant"
      }
      return(sig_map)
    }
    for (g in lv) {
      hits <- ph$p_adj[ph$group1 == g | ph$group2 == g]
      if (length(hits) && any(is.finite(hits) & hits < alpha)) sig_map[g] <- "Significant"
    }
    return(sig_map)
  }

  if (!is.null(result) && length(lv) == 2L && !is.null(result$p) && is.finite(result$p)) {
    if (result$p < alpha) sig_map[lv[2]] <- "Significant"
    return(sig_map)
  }

  # Lightweight fallback pairwise check against reference group lv[1]
  pt <- tryCatch(suppressWarnings(stats::pairwise.t.test(long$value, long$group, p.adjust.method = "holm", pool.sd = TRUE)), error = function(e) NULL)
  if (!is.null(pt) && !is.null(pt$p.value)) {
    pm <- pt$p.value
    for (g in setdiff(lv, ref)) {
      pv <- NA_real_
      if (g %in% rownames(pm) && ref %in% colnames(pm)) pv <- pm[g, ref]
      else if (ref %in% rownames(pm) && g %in% colnames(pm)) pv <- pm[ref, g]
      if (is.finite(pv) && pv < alpha) sig_map[g] <- "Significant"
    }
  }
  sig_map
}

plot_column <- function(tbl, spec, result) {
  if (spec$graph_type == "roc") return(plot_roc(tbl, spec, result))
  if (spec$graph_type == "bland_altman") return(plot_bland_altman(tbl, spec, result))
  if (spec$graph_type == "ridgeline") return(plot_ridgeline(tbl, spec, result))
  if (spec$graph_type == "beeswarm") return(plot_beeswarm(tbl, spec, result))
  if (spec$graph_type == "lollipop") return(plot_lollipop(tbl, spec, result))
  if (spec$graph_type == "ecdf") return(plot_ecdf(tbl, spec, result))
  if (spec$graph_type == "dumbbell") return(plot_dumbbell(tbl, spec, result))
  if (spec$graph_type == "waterfall") return(plot_waterfall(tbl, spec, result))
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
  pts <- function() ggplot2::geom_point(ggplot2::aes(colour = group), fill = NA,
                                        position = ggplot2::position_jitter(width = spec$jitter, height = 0, seed = 1),
                                        size = spec$point_size, alpha = spec$point_alpha, shape = spec$point_shape,
                                        stroke = spec$point_stroke %||% 0.6)
  errbar <- function(w = spec$err_width, upper_only = FALSE) {
    if (isTRUE(upper_only)) {
      sm_u <- transform(sm,
                        u_lo = ifelse(center >= 0, center, lo),
                        u_hi = ifelse(center >= 0, hi, center),
                        cap  = ifelse(center >= 0, hi, lo))
      list(
        ggplot2::geom_linerange(data = sm_u, inherit.aes = FALSE,
                                ggplot2::aes(x = group, ymin = u_lo, ymax = u_hi),
                                linewidth = spec$line_width),
        ggplot2::geom_errorbar(data = sm_u, inherit.aes = FALSE,
                               ggplot2::aes(x = group, ymin = cap, ymax = cap),
                               width = w, linewidth = spec$line_width)
      )
    } else {
      ggplot2::geom_errorbar(data = sm, inherit.aes = FALSE, ggplot2::aes(x = group, ymin = lo, ymax = hi),
                             width = w, linewidth = spec$line_width)
    }
  }
  show_err <- spec$error != "none"
  sig_shade <- gt == "bar" && isTRUE(spec$bar_sig_shade) && !identical(spec$fill_style, "pattern")

  if (gt == "bar") {
    if (sig_shade) {
      sm$sig_grp <- factor(unname(bar_sig_status(long, lv, result)[as.character(sm$group)]),
                           levels = c("Significant", "Not significant"))
      p <- p + ggplot2::geom_col(data = sm, ggplot2::aes(x = group, y = center, fill = sig_grp),
                                 colour = outline_arg(spec)$colour %||% "#0F172A",
                                 inherit.aes = FALSE, width = spec$bar_width, linewidth = spec$line_width)
    } else {
      p <- p + outlined(ggplot2::geom_col, spec, data = sm, ggplot2::aes(x = group, y = center, fill = group, colour = group),
                        inherit.aes = FALSE, width = spec$bar_width, linewidth = spec$line_width,
                        alpha = fill_alpha(spec))
    }
    if (show_err) p <- p + errbar(upper_only = isTRUE(spec$err_upper))
    if (spec$show_points) p <- p + pts()
    if (isTRUE(spec$bar_connect) && nrow(sm) >= 2L) {
      p <- p + ggplot2::geom_line(data = sm, ggplot2::aes(x = as.numeric(group), y = center, group = 1),
                                  inherit.aes = FALSE, colour = spec$bar_connect_col %||% "#DC2626",
                                  linewidth = (spec$line_width %||% 0.7) * 1.15)
    }
    if (isTRUE(spec$show_values)) {
      sm$lbl <- vapply(sm$center, fmt_num, "", mode = "auto")
      sm$y_lbl <- if (show_err) sm$hi else sm$center
      rng_v <- diff(range(c(0, long$value, sm$y_lbl), na.rm = TRUE))
      if (!is.finite(rng_v) || rng_v <= 0) rng_v <- abs(sm$center[1]) %||% 1
      sm$y_lbl <- sm$y_lbl + rng_v * 0.035
      flipped <- flip_ok(spec)
      p <- p + ggplot2::geom_text(data = sm, ggplot2::aes(x = group, y = y_lbl, label = lbl),
                                  inherit.aes = FALSE,
                                  hjust = if (flipped) 0 else 0.5, vjust = if (flipped) 0.5 else 0,
                                  size = (spec$base_size %||% 14) * 0.24, family = spec$font_family %||% "sans", colour = "#0F172A")
    }
  } else if (gt == "box") {
    p <- p + outlined(ggplot2::geom_boxplot, spec, ggplot2::aes(colour = group, fill = group), width = spec$bar_width,
                                   alpha = fill_alpha(spec),
                                   linewidth = spec$line_width, outlier.shape = if (spec$show_points) NA else 19, outlier.fill = NA)
    if (spec$show_points) p <- p + pts()
  } else if (gt == "violin") {
    p <- p + outlined(ggplot2::geom_violin, spec, ggplot2::aes(colour = group, fill = group), trim = FALSE,
                                  alpha = fill_alpha(spec),
                                  linewidth = spec$line_width, width = spec$bar_width * 1.4) +
      ggplot2::stat_summary(fun = stats::median, geom = "crossbar", width = spec$bar_width * 0.5,
                            linewidth = spec$line_width * 0.8, colour = "black")
    if (spec$show_points) p <- p + pts()
  } else if (gt == "raincloud") {
    p <- ggplot2::ggplot(long, ggplot2::aes(x = as.numeric(group), y = value))
    sc_w <- 0.36 * (spec$bar_width / 0.6)
    half_dfs <- lapply(seq_along(lv), function(i) {
      vals <- long$value[long$group == lv[i]]; vals <- vals[is.finite(vals)]
      if (isTRUE(spec$y_log)) vals <- vals[vals > 0]
      if (length(vals) < 2 || stats::sd(vals) == 0) return(NULL)
      dens <- if (isTRUE(spec$y_log)) { d0 <- stats::density(log10(vals)); list(x = 10^d0$x, y = d0$y) }
              else stats::density(vals)
      wmax <- max(dens$y, na.rm = TRUE)
      if (!is.finite(wmax) || wmax <= 0) return(NULL)
      xx <- i + 0.08 + (dens$y / wmax) * sc_w
      yy <- dens$x
      data.frame(x = c(i + 0.08, xx, i + 0.08), y = c(yy[1], yy, yy[length(yy)]),
                 group = factor(lv[i], levels = lv))
    })
    half_df <- do.call(rbind, Filter(Negate(is.null), half_dfs))
    if (!is.null(half_df) && nrow(half_df)) {
      p <- p + outlined(ggplot2::geom_polygon, spec, data = half_df,
                        ggplot2::aes(x = x, y = y, fill = group, colour = group), inherit.aes = FALSE,
                        alpha = fill_alpha(spec), linewidth = spec$line_width)
    }
    p <- p + outlined(ggplot2::geom_boxplot, spec, ggplot2::aes(group = group, colour = group, fill = group),
                      width = min(0.18, spec$bar_width * 0.25), alpha = fill_alpha(spec),
                      linewidth = spec$line_width, outlier.shape = if (spec$show_points) NA else 19, outlier.fill = NA)
    if (spec$show_points) {
      p <- p + ggplot2::geom_point(ggplot2::aes(x = as.numeric(group) - 0.18, colour = group), fill = NA,
                                   position = ggplot2::position_jitter(width = min(0.08, spec$jitter), height = 0, seed = 1),
                                   size = spec$point_size, alpha = spec$point_alpha, shape = spec$point_shape)
    }
    p <- p + ggplot2::scale_x_continuous(breaks = seq_along(lv), labels = lv, expand = ggplot2::expansion(add = c(0.55, 0.55)))
  } else if (gt == "before_after") {
    p <- p + ggplot2::geom_line(ggplot2::aes(group = subject), colour = "grey55", linewidth = spec$line_width * 0.8) +
      ggplot2::geom_point(ggplot2::aes(colour = group), size = spec$point_size, alpha = spec$point_alpha,
                          shape = spec$point_shape, stroke = spec$point_stroke %||% 0.6)
    if (isTRUE(spec$ba_mean)) {
      if (show_err) {
        p <- p + ggplot2::geom_errorbar(data = sm, inherit.aes = FALSE,
                                        ggplot2::aes(x = group, ymin = lo, ymax = hi),
                                        width = spec$err_width * 0.7, linewidth = spec$line_width * 1.15,
                                        colour = "#0F172A")
      }
      p <- p + ggplot2::geom_line(data = sm, inherit.aes = FALSE,
                                  ggplot2::aes(x = as.numeric(group), y = center, group = 1),
                                  linewidth = spec$line_width * 1.6, colour = "#0F172A") +
        ggplot2::geom_point(data = sm, inherit.aes = FALSE,
                            ggplot2::aes(x = group, y = center, fill = group),
                            size = spec$point_size * 1.55, shape = 21, colour = "#0F172A", stroke = 0.9)
    }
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
  if (sig_shade) {
    p <- p +
      ggplot2::scale_colour_manual(values = cols, guide = "none") +
      ggplot2::scale_fill_manual(values = c("Significant" = "#595959", "Not significant" = "#D1D5DB"), name = NULL)
  } else {
    p <- p + colour_fill_scales(spec, lv, cols, fill = gt %in% c("bar", "box", "violin", "raincloud") || (gt == "before_after" && isTRUE(spec$ba_mean)))
  }

  ytop <- max(c(long$value, sm$hi), na.rm = TRUE)
  ybot <- min(c(long$value, sm$lo, if (gt == "bar") 0), na.rm = TRUE)
  if (gt == "violin") {     # untrimmed violins reach beyond the data (ggplot: 3 bandwidths), so brackets start above them
    ext <- unlist(lapply(lv, function(g) { x <- long$value[long$group == g]; x <- x[is.finite(x)]
      if (length(x) >= 2 && stats::sd(x) > 0) range(x) + c(-3, 3) * stats::bw.nrd0(x) else range(x) }))
    ytop <- max(ytop, ext, na.rm = TRUE); ybot <- min(ybot, ext, na.rm = TRUE)
  } else if (gt == "raincloud" && exists("half_df") && !is.null(half_df) && nrow(half_df)) {
    ytop <- max(ytop, half_df$y, na.rm = TRUE); ybot <- min(ybot, half_df$y, na.rm = TRUE)
  }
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

# Keys & display labels for selectable pairwise significance brackets
sig_pair_keys <- function(post) {
  if (is.null(post) || !nrow(post)) return(list(keys = character(), labels = character()))
  if ("Within" %in% names(post)) {
    keys <- paste0(post$Within, "||", post$group1, "||", post$group2)
    labs <- sprintf("%s: %s vs %s (%s)", post$Within, post$group1, post$group2, p_stars(post$p_adj))
  } else {
    keys <- paste0(post$group1, "||", post$group2)
    labs <- sprintf("%s vs %s (%s)", post$group1, post$group2, p_stars(post$p_adj))
  }
  list(keys = keys, labels = labs)
}

add_brackets <- function(p, post, lv, ytop, ybot, spec) {
  if (isTRUE(spec$sig_custom)) {
    keys <- sig_pair_keys(post)$keys
    sel <- spec$sig_pairs %||% character()
    post <- post[keys %in% sel, , drop = FALSE]
  }
  post <- post[post$group1 %in% lv & post$group2 %in% lv, , drop = FALSE]
  draw_brackets(p, match(post$group1, lv), match(post$group2, lv), post$p_adj, ytop, ybot, spec,
                hide_ns = if (isTRUE(spec$sig_custom)) FALSE else isTRUE(spec$sig_hide_ns))
}

# Draw significance brackets between x positions x1 and x2 (stacked so they don't overlap)
draw_brackets <- function(p, x1, x2, pv, ytop, ybot, spec, inset = 0.05, hide_ns = isTRUE(spec$sig_hide_ns)) {
  keep <- !is.na(x1) & !is.na(x2) & !is.na(pv)
  if (isTRUE(hide_ns)) keep <- keep & pv < 0.05
  x1 <- x1[keep]; x2 <- x2[keep]; post <- data.frame(p_adj = pv[keep])
  if (!nrow(post)) return(p)
  lo <- pmin(x1, x2) + inset; hi <- pmax(x1, x2) - inset
  ord <- order(hi - lo, lo)
  rng <- max(ytop - ybot, abs(ytop) * 0.1, 1e-9)
  unit <- rng * 0.09                                   # tick and label offsets
  step <- unit * (spec$sig_spacing %||% 1)             # gap between stacked brackets
  ytop <- ytop + rng * (spec$sig_offset %||% 0)        # user shift up / down (fraction of the data range)
  # greedy stacking: each bracket goes on the lowest level whose span it doesn't overlap
  levels_used <- list()
  max_br_y <- ytop
  for (i in ord) {
    lvl <- 1
    while (any(vapply(levels_used[[as.character(lvl)]] %||% list(), function(s) !(hi[i] < s[1] || lo[i] > s[2]), logical(1)))) lvl <- lvl + 1
    levels_used[[as.character(lvl)]] <- c(levels_used[[as.character(lvl)]] %||% list(), list(c(lo[i], hi[i])))
    y <- ytop + unit * 0.7 + step * (lvl - 1)
    max_br_y <- max(max_br_y, y)
    lab <- if (spec$sig_style == "stars") p_stars(post$p_adj[i]) else paste0("p = ", fmt_p(post$p_adj[i]))
    tick <- unit * 0.25
    flipped <- flip_ok(spec)
    p <- p +
      ggplot2::annotate("segment", x = lo[i], xend = hi[i], y = y, yend = y, linewidth = spec$line_width * 0.8) +
      ggplot2::annotate("segment", x = lo[i], xend = lo[i], y = y - tick, yend = y, linewidth = spec$line_width * 0.8) +
      ggplot2::annotate("segment", x = hi[i], xend = hi[i], y = y - tick, yend = y, linewidth = spec$line_width * 0.8) +
      ggplot2::annotate("text", x = (lo[i] + hi[i]) / 2,
                        y = y + unit * (if (flipped) 0.2 else if (spec$sig_style == "stars") 0.12 else 0.35),
                        label = lab, size = if (spec$sig_style == "stars") spec$sig_size else spec$sig_size * 0.7,
                        family = spec$font_family,
                        hjust = if (flipped) 0 else 0.5,
                        vjust = if (flipped) 0.5 else 0.3)
  }
  if (is.na(spec$y_max %||% NA_real_) && !isTRUE(spec$y_log) && !isTRUE(spec$y_reverse) && is.finite(max_br_y)) {
    p <- p + ggplot2::expand_limits(y = max_br_y + unit * (if (flip_ok(spec)) 1.35 else 0.6))
  }
  p
}

sci_math_labels <- function(x) {
  out <- vector("expression", length(x))
  for (i in seq_along(x)) {
    v <- x[i]
    if (!is.finite(v)) {
      out[i] <- ""
    } else if (v == 0) {
      out[i] <- expression(0)
    } else {
      ex <- floor(log10(abs(v)))
      mn <- signif(v / 10^ex, 3)
      if (abs(mn) >= 10) { mn <- mn / 10; ex <- ex + 1 }
      out[[i]] <- bquote(.(mn) %*% 10^.(ex))
    }
  }
  out
}

y_label_fun <- function(fmt) {
  switch(fmt %||% "auto",
    comma = scales::label_comma(),
    percent_prop = scales::label_percent(),
    percent_raw = function(x) ifelse(is.na(x), NA_character_, paste0(format(x, trim = TRUE, scientific = FALSE), "%")),
    scientific = scales::label_scientific(),
    sci_math = sci_math_labels,
    log10 = scales::label_log(base = 10),
    fold_log2 = fold_log2_labels,
    ggplot2::waiver())
}
# log2 values shown as fold change: ticks at whole log2 steps (0.5, 1, 2, 4 ...), e.g. qPCR log2 NRQ
fold_log2_labels <- function(x) ifelse(is.finite(x), format(2^x, trim = TRUE, drop0trailing = TRUE, digits = 3), NA_character_)
fold_log2_breaks <- function(lim) { lo <- floor(lim[1]); hi <- ceiling(lim[2]); seq(lo, hi, by = max(1, ceiling((hi - lo) / 7))) }
y_breaks_fun <- function(fmt) if (identical(fmt, "fold_log2")) fold_log2_breaks else ggplot2::waiver()

y_scale <- function(p, spec, from_zero = FALSE) {
  lims <- c(spec$y_min, spec$y_max)
  if (all(is.na(lims))) lims <- NULL
  hi_mult <- if (isTRUE(spec$show_values)) 0.14 else 0.05
  expand <- if (from_zero && is.na(spec$y_min)) {
    if (isTRUE(spec$y_reverse) && !isTRUE(spec$y_log)) ggplot2::expansion(mult = c(hi_mult, 0))
    else ggplot2::expansion(mult = c(0, hi_mult))
  } else {
    ggplot2::expansion(mult = c(0.05, hi_mult))
  }
  labs_fun <- y_label_fun(spec$y_num_fmt)
  if (isTRUE(spec$y_log)) {
    p + ggplot2::scale_y_log10(limits = lims, oob = scales::oob_keep, labels = labs_fun)
  } else if (isTRUE(spec$y_reverse)) {
    rev_lims <- if (is.null(lims)) NULL else rev(lims)
    p + ggplot2::scale_y_continuous(limits = rev_lims, oob = scales::oob_keep, expand = expand, labels = labs_fun, breaks = y_breaks_fun(spec$y_num_fmt), transform = "reverse")
  } else {
    p + ggplot2::scale_y_continuous(limits = lims, oob = scales::oob_keep, expand = expand, labels = labs_fun, breaks = y_breaks_fun(spec$y_num_fmt))
  }
}

x_scale <- function(p, spec) {
  xlim <- c(spec$x_min %||% NA_real_, spec$x_max %||% NA_real_)
  if (all(is.na(xlim))) xlim <- NULL
  xlabs <- y_label_fun(spec$x_num_fmt)
  if (isTRUE(spec$x_log)) {
    return(p + ggplot2::scale_x_log10(limits = xlim, oob = scales::oob_keep, labels = xlabs))
  }
  if (isTRUE(spec$x_reverse)) {
    rev_xlim <- if (is.null(xlim)) NULL else rev(xlim)
    return(p + ggplot2::scale_x_continuous(limits = rev_xlim, oob = scales::oob_keep, labels = xlabs, transform = "reverse"))
  }
  if (!is.null(xlim) || !identical(spec$x_num_fmt %||% "auto", "auto")) {
    return(p + ggplot2::scale_x_continuous(limits = xlim, oob = scales::oob_keep, labels = xlabs))
  }
  p
}

# Optional shaded reference band and dashed/dotted/solid horizontal & vertical reference lines
add_ref_lines <- function(p, spec) {
  if (!inherits(p, "ggplot") || inherits(p, "patchwork")) return(p)
  lt <- spec$ref_linetype %||% "dashed"
  if (!lt %in% c("dashed", "dotted", "solid")) lt <- "dashed"
  flipped <- flip_ok(spec)
  bmin <- suppressWarnings(as.numeric(spec$yband_min %||% NA_real_))
  bmax <- suppressWarnings(as.numeric(spec$yband_max %||% NA_real_))
  if (length(bmin) == 1L && length(bmax) == 1L && is.finite(bmin) && is.finite(bmax) &&
      bmin != bmax && (!isTRUE(spec$y_log) || (bmin > 0 && bmax > 0))) {
    band <- ggplot2::annotate("rect", xmin = -Inf, xmax = Inf, ymin = min(bmin, bmax), ymax = max(bmin, bmax),
                              fill = "#64748B", alpha = 0.14)
    p <- p + band
    # Put shaded reference band behind data geoms
    if (length(p$layers) > 1L) p$layers <- c(p$layers[length(p$layers)], p$layers[-length(p$layers)])
  }
  hy <- suppressWarnings(as.numeric(spec$hline_y %||% NA_real_))
  if (length(hy) == 1 && is.finite(hy) && (!isTRUE(spec$y_log) || hy > 0)) {
    p <- p + ggplot2::geom_hline(yintercept = hy, linetype = lt, colour = "grey35",
                                 linewidth = (spec$line_width %||% 0.7) * 0.85)
    hlab <- trimws(spec$hline_label %||% "")
    if (nzchar(hlab)) {
      p <- p + ggplot2::annotate("text", x = Inf, y = hy,
                                 label = if (flipped) paste0(" ", hlab) else paste0(hlab, " "),
                                 hjust = if (flipped) 0 else 1, vjust = if (flipped) 1.35 else -0.45,
                                 size = (spec$base_size %||% 14) * 0.24,
                                 family = spec$font_family %||% "sans", colour = "grey25")
    }
  }
  vx <- suppressWarnings(as.numeric(spec$vline_x %||% NA_real_))
  if (length(vx) == 1 && is.finite(vx) && (!isTRUE(spec$x_log) || vx > 0)) {
    p <- p + ggplot2::geom_vline(xintercept = vx, linetype = lt, colour = "grey35",
                                 linewidth = (spec$line_width %||% 0.7) * 0.85)
    vlab <- trimws(spec$vline_label %||% "")
    if (nzchar(vlab)) {
      p <- p + ggplot2::annotate("text", x = vx, y = Inf, label = paste0(" ", vlab),
                                 hjust = 0, vjust = 1.4, size = (spec$base_size %||% 14) * 0.24,
                                 family = spec$font_family %||% "sans", colour = "grey25")
    }
  }
  p
}

read_plot_raster <- function(path) {
  if (is.null(path) || !is.character(path) || !nzchar(path) || !file.exists(path)) return(NULL)
  ext <- tolower(tools::file_ext(path))
  if (ext == "png" && requireNamespace("png", quietly = TRUE)) return(png::readPNG(path))
  if (ext %in% c("jpg", "jpeg") && requireNamespace("jpeg", quietly = TRUE)) return(jpeg::readJPEG(path))
  if (ext %in% c("tif", "tiff") && requireNamespace("tiff", quietly = TRUE)) return(tiff::readTIFF(path))
  if (requireNamespace("magick", quietly = TRUE)) return(grDevices::as.raster(magick::image_read(path)))
  stop("Install the 'png', 'jpeg', 'tiff', or 'magick' package to read image files.", call. = FALSE)
}

add_annotations <- function(p, spec) {
  anns <- spec$annotations
  if (!inherits(p, "ggplot") || inherits(p, "patchwork") || is.null(anns) || !length(anns)) return(p)
  ff <- spec$font_family %||% "sans"
  bs <- spec$base_size %||% 14
  for (a in anns) {
    if (!is.list(a)) next
    txt <- as.character(a$text %||% "")
    ax <- suppressWarnings(as.numeric(a$x %||% NA_real_))
    ay <- suppressWarnings(as.numeric(a$y %||% NA_real_))
    if (!nzchar(trimws(txt)) || !is.finite(ax) || !is.finite(ay)) next
    col <- if (!is.null(a$colour) && nzchar(a$colour)) a$colour else "#0F172A"
    sz_mul <- suppressWarnings(as.numeric(a$size %||% 1))
    if (!is.finite(sz_mul) || sz_mul <= 0) sz_mul <- 1
    face <- if (isTRUE(a$bold)) "bold" else "plain"
    has_arrow <- isTRUE(a$arrow) && is.finite(suppressWarnings(as.numeric(a$xto %||% NA))) && is.finite(suppressWarnings(as.numeric(a$yto %||% NA)))
    p <- p + ggplot2::annotate("text", x = ax, y = ay, label = txt, colour = col, vjust = if (has_arrow) -0.5 else 0.5,   # sit above the arrow's start
                               size = bs * 0.27 * sz_mul, fontface = face, family = ff)
    xto <- suppressWarnings(as.numeric(a$xto %||% NA_real_))
    yto <- suppressWarnings(as.numeric(a$yto %||% NA_real_))
    if (isTRUE(a$arrow) && is.finite(xto) && is.finite(yto)) {
      lt <- if (!is.null(a$linetype) && a$linetype %in% c("solid", "dashed", "dotted")) a$linetype else "dashed"
      p <- p + ggplot2::annotate("segment", x = ax, y = ay, xend = xto, yend = yto,
                                 colour = col, linetype = lt, linewidth = (spec$line_width %||% 0.7) * 0.95,
                                 arrow = grid::arrow(length = grid::unit(0.18, "cm"), type = "closed"))
    }
  }
  p
}

apply_inset <- function(p, spec) {
  ins <- spec$inset_img
  if (!inherits(p, "ggplot") || inherits(p, "patchwork") || is.null(ins) || !is.list(ins)) return(p)
  img <- tryCatch(read_plot_raster(ins$path), error = function(e) NULL)
  if (is.null(img)) return(p)
  pos <- ins$pos %||% "tl"
  sz <- suppressWarnings(as.numeric(ins$size %||% 0.36))
  if (!is.finite(sz) || sz <= 0.05 || sz > 0.85) sz <- 0.36
  coords <- switch(pos,
    tl = list(x = 0.04, y = 0.96, just = c("left", "top")),
    tr = list(x = 0.96, y = 0.96, just = c("right", "top")),
    bl = list(x = 0.04, y = 0.04, just = c("left", "bottom")),
    br = list(x = 0.96, y = 0.04, just = c("right", "bottom")),
    list(x = 0.04, y = 0.96, just = c("left", "top"))
  )
  rg <- grid::rasterGrob(
    img,
    x = grid::unit(coords$x, "npc"),
    y = grid::unit(coords$y, "npc"),
    just = coords$just,
    width = grid::unit(sz, "npc"),
    interpolate = TRUE
  )
  p + ggplot2::annotation_custom(rg, xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf)
}

# Residual diagnostics (residuals vs fitted & Q-Q) for one-way and two-way group models
plot_anova_diagnostics <- function(tbl, spec, result = NULL) {
  if (tbl$type == "column") {
    l <- column_long(tbl)
    fit <- stats::lm(value ~ group, data = l)
    sub_txt <- "One-way group model"
  } else {
    l <- grouped_long(tbl)
    if (identical(result$test, "twoway_log") && all(l$value > 0)) {
      l$value <- log10(l$value)
      sub_txt <- "Two-way model (log10 scale)"
    } else {
      sub_txt <- "Two-way factorial model"
    }
    fit <- twoway_fit(l)
  }
  d <- data.frame(fitted = stats::fitted(fit), resid = stats::residuals(fit), std = stats::rstandard(fit))
  d$q <- stats::qqnorm(d$std, plot.it = FALSE)$x
  swp <- safe_shapiro(d$resid)
  cap <- if (!is.na(swp)) sprintf("%s \u2022 Residual Shapiro-Wilk %s", sub_txt, p_phrase(swp)) else sub_txt
  w <- diff(range(d$fitted))
  jw <- if (is.finite(w) && w > 0) w * 0.015 else 0
  bs <- spec$base_size %||% 14
  base <- ggplot2::theme_classic(base_size = bs, base_family = spec$font_family %||% "sans") + axis_text_theme(spec)
  a <- ggplot2::ggplot(d, ggplot2::aes(fitted, resid)) +
    ggplot2::geom_hline(yintercept = 0, linetype = "dashed", colour = "grey50") +
    ggplot2::geom_jitter(width = jw, height = 0, size = (spec$point_size %||% 2.5) * 0.8, alpha = 0.75) +
    ggplot2::labs(x = "Group fitted mean", y = "Residual", title = "Residuals vs fitted") + base
  b <- ggplot2::ggplot(d, ggplot2::aes(q, std)) +
    ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey50") +
    ggplot2::geom_point(size = (spec$point_size %||% 2.5) * 0.8, alpha = 0.75) +
    ggplot2::labs(x = "Theoretical quantile", y = "Standardised residual", title = "Normal Q-Q") + base
  patchwork::wrap_plots(a, b, nrow = 1) +
    patchwork::plot_annotation(caption = cap) &
    ggplot2::theme(plot.title = ggplot2::element_text(size = bs, face = "bold", hjust = 0.5))
}

xy_series_linetypes <- function(spec, lv) {
  n <- length(lv)
  lt_raw <- as.character(spec$linetypes %||% character())
  lt_raw <- lt_raw[!is.na(lt_raw) & nzchar(lt_raw)]
  valid <- unname(LINE_TYPES)
  if (!length(lt_raw)) {
    return(stats::setNames(rep_len(LINETYPE_CYCLE, n), lv))
  }
  out <- vapply(seq_len(n), function(i) {
    v <- if (i <= length(lt_raw)) lt_raw[i] else "solid"
    if (v %in% valid) v else "solid"
  }, character(1))
  stats::setNames(out, lv)
}

plot_xy <- function(tbl, spec) {
  if (identical(spec$graph_type, "density_2d")) return(plot_density_2d(tbl, spec))
  if (identical(spec$graph_type, "loess")) return(plot_loess(tbl, spec))
  if (identical(spec$graph_type, "area")) return(plot_area(tbl, spec))
  if (identical(spec$graph_type, "spectrum")) return(plot_spectrum(tbl, spec))
  if (identical(spec$graph_type, "dual_y")) return(plot_dual_y(tbl, spec))
  if (identical(spec$graph_type, "threshold_line")) return(plot_threshold_line(tbl, spec))
  if (identical(spec$graph_type, "curve_fit")) return(plot_curve_fit(tbl, spec))
  l <- xy_long(tbl)
  lv <- levels(l$series)
  cols <- group_cols(spec, lv)
  use_shapes <- isTRUE(spec$vary_shapes)
  use_lt <- isTRUE(spec$custom_linetypes) && identical(spec$graph_type, "line")

  p <- ggplot2::ggplot(l, ggplot2::aes(x = x, y = y, colour = series, fill = series))
  if (spec$graph_type == "line") {
    p <- p + if (use_lt) {
      ggplot2::stat_summary(fun = mean, geom = "line", ggplot2::aes(linetype = series), linewidth = spec$line_width)
    } else {
      ggplot2::stat_summary(fun = mean, geom = "line", linewidth = spec$line_width)
    }
    p <- p + if (use_shapes) {
      ggplot2::stat_summary(fun = mean, geom = "point", ggplot2::aes(shape = series), size = spec$point_size)
    } else {
      ggplot2::stat_summary(fun = mean, geom = "point", size = spec$point_size, shape = spec$point_shape)
    }
  } else {
    p <- p + if (use_shapes) {
      ggplot2::geom_point(ggplot2::aes(shape = series), size = spec$point_size, alpha = spec$point_alpha,
                          stroke = spec$point_stroke %||% 0.6)
    } else {
      ggplot2::geom_point(size = spec$point_size, alpha = spec$point_alpha, shape = spec$point_shape,
                          stroke = spec$point_stroke %||% 0.6)
    }
    if (isTRUE(spec$fit_line)) p <- p + ggplot2::geom_smooth(method = "lm", formula = y ~ x, se = isTRUE(spec$fit_ci),
                                                             linewidth = spec$line_width, alpha = 0.15)
  }
  p <- p + ggplot2::scale_colour_manual(values = cols, aesthetics = c("colour", "fill"), name = NULL)
  if (use_shapes) {
    sh_map <- stats::setNames(rep_len(BW_SHAPES, length(lv)), lv)
    p <- p + ggplot2::scale_shape_manual(values = sh_map, name = NULL)
  }
  if (use_lt) {
    p <- p + ggplot2::scale_linetype_manual(values = xy_series_linetypes(spec, lv), name = NULL)
  }
  p <- p + ggplot2::labs(x = spec$x_title %||% names(tbl$data)[1],
                         y = spec$y_title %||% if (length(lv) == 1) lv else "Y",
                         colour = NULL, fill = NULL)
  if (length(lv) == 1 && !identical(spec$legend_pos, "none")) {
    p <- p + ggplot2::guides(colour = "none", fill = "none", shape = "none", linetype = "none")
  }
  x_scale(y_scale(p, spec), spec)
}

plot_contingency <- function(tbl, spec) {
  if (identical(spec$graph_type, "prop_ci")) return(plot_prop_ci(tbl, spec))
  if (identical(spec$graph_type, "balloon")) return(plot_balloon(tbl, spec))
  if (identical(spec$graph_type, "mosaic")) return(plot_mosaic(tbl, spec))
  if (identical(spec$graph_type, "sankey")) return(plot_sankey_contingency(tbl, spec))
  m <- contingency_matrix(tbl)
  d <- data.frame(Group = factor(rep(rownames(m), ncol(m)), levels = rownames(m)),
                  Outcome = factor(rep(colnames(m), each = nrow(m)), levels = colnames(m)),
                  Count = as.vector(m))
  cols <- palette_colors(spec$palette, ncol(m), spec$colors)
  pos <- switch(spec$graph_type, grouped_bar = ggplot2::position_dodge(width = spec$bar_width + 0.1),
                stacked_bar = "stack", percent_bar = "fill")
  p <- ggplot2::ggplot(d, ggplot2::aes(x = Group, y = Count, fill = Outcome)) +
    ggplot2::geom_col(position = pos, width = spec$bar_width, colour = outline_arg(spec)$colour %||% "black", linewidth = spec$line_width * 0.6,
                      alpha = if (identical(spec$fill_style, "outline")) 0.15 else 1) +
    ggplot2::scale_fill_manual(values = fill_values(spec, colnames(m), stats::setNames(cols, colnames(m)))) +
    ggplot2::labs(x = spec$x_title %||% "", y = spec$y_title %||% if (spec$graph_type == "percent_bar") "Percent" else "Count",
                  fill = NULL)
  if (isTRUE(spec$show_values)) {
    flipped <- flip_ok(spec)
    if (identical(spec$graph_type, "grouped_bar")) {
      p <- p + ggplot2::geom_text(
        ggplot2::aes(label = Count), position = pos,
        hjust = if (flipped) -0.2 else 0.5, vjust = if (flipped) 0.5 else -0.35,
        size = (spec$base_size %||% 14) * 0.23, family = spec$font_family %||% "sans", colour = "#0F172A"
      )
    } else if (identical(spec$graph_type, "stacked_bar")) {
      p <- p + ggplot2::geom_text(
        ggplot2::aes(label = ifelse(Count > 0, Count, "")),
        position = ggplot2::position_stack(vjust = 0.5),
        size = (spec$base_size %||% 14) * 0.22, family = spec$font_family %||% "sans", colour = "#0F172A"
      )
    } else if (identical(spec$graph_type, "percent_bar")) {
      rs <- stats::ave(d$Count, d$Group, FUN = sum)
      d$pct_lbl <- ifelse(rs > 0 & d$Count / rs >= 0.06, sprintf("%.0f%%", 100 * d$Count / rs), "")
      p <- p + ggplot2::geom_text(
        data = d, ggplot2::aes(label = pct_lbl),
        position = ggplot2::position_fill(vjust = 0.5),
        size = (spec$base_size %||% 14) * 0.22, family = spec$font_family %||% "sans", colour = "#0F172A"
      )
    }
  }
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
    n_all <- nrow(d); if (n_all > 30) d <- d[utils::head(order(-abs(d$l)), 30), ]            # the 30 strongest of many variables
    d$var <- factor(d$var, levels = d$var[order(d$l)])
    return(ggplot2::ggplot(d, ggplot2::aes(l, var, fill = l > 0)) +
      ggplot2::geom_col(width = spec$bar_width) + ggplot2::geom_vline(xintercept = 0) +
      ggplot2::scale_fill_manual(values = palette_colors(spec$palette, 2, spec$colors), guide = "none") +
      ggplot2::labs(x = spec$x_title %||% "Loading on PC1", y = spec$y_title %||% "",
                    caption = if (n_all > 30) sprintf("The 30 largest of %d loadings.", n_all)))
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
  if (isTRUE(spec$point_labels)) p <- p + text_labels(sc, ggplot2::aes(PC1, PC2, label = label), spec, size = 3, colour = "grey25")
  if (gt == "pca_biplot") {
    L <- as.data.frame(pc$rotation[, 1:2, drop = FALSE]); L$var <- rownames(L)
    n_all <- nrow(L); if (n_all > 15) L <- L[utils::head(order(-(L$PC1^2 + L$PC2^2)), 10), ]   # arrows for the 10 strongest variables
    k <- 0.8 * max(abs(sc$PC1), abs(sc$PC2)) / max(abs(as.matrix(L[, 1:2])))
    p <- p + ggplot2::annotate("segment", x = 0, y = 0, xend = L$PC1 * k, yend = L$PC2 * k,
                               arrow = grid::arrow(length = grid::unit(0.18, "cm")), colour = "grey25") +
      text_labels(transform(L, lx = PC1 * k * 1.08, ly = PC2 * k * 1.08), ggplot2::aes(lx, ly, label = var), spec, size = 3.5, vjust = 0.5)
  }
  p <- p + ggplot2::scale_colour_manual(values = cols, aesthetics = c("colour", "fill")) +
    ggplot2::labs(x = spec$x_title %||% ax(1), y = spec$y_title %||% ax(2), colour = result$extra$group_name, fill = result$extra$group_name,
                  caption = if (gt == "pca_biplot" && nrow(pc$rotation) > 15) sprintf("Arrows: the 10 variables with the largest loadings (of %d).", nrow(pc$rotation))) +
    (if (is.null(grp)) ggplot2::guides(colour = "none", fill = "none") else NULL)
  x_scale(y_scale(p, spec), spec)
}

apply_theme <- function(p, spec) {
  th <- spec$theme %||% "classic"
  bs <- spec$base_size %||% 14
  ff <- spec$font_family %||% "sans"
  base <- switch(th,
    classic = ggplot2::theme_classic(base_size = bs, base_family = ff),
    prism = ggplot2::theme_classic(base_size = bs, base_family = ff),
    light = ggplot2::theme_minimal(base_size = bs, base_family = ff),
    bw = ggplot2::theme_bw(base_size = bs, base_family = ff),
    minimal = ggplot2::theme_minimal(base_size = bs, base_family = ff),
    journal = ggplot2::theme_classic(base_size = bs * 0.85, base_family = ff))
  lw <- if (identical(th, "prism")) max(0.9, (spec$line_width %||% 0.7) * 1.35) else (spec$line_width %||% 0.7)
  flw <- suppressWarnings(as.numeric(spec$frame_lwd %||% NA_real_))
  ax_lw <- if (length(flw) == 1L && is.finite(flw) && flw > 0) flw else lw

  grid_mode <- spec$grid %||% "auto"
  grid_args <- switch(grid_mode,
    none = list(panel.grid = ggplot2::element_blank()),
    y_major = list(panel.grid.major.y = ggplot2::element_line(colour = "#E2E8F0", linewidth = 0.45),
                   panel.grid.major.x = ggplot2::element_blank(), panel.grid.minor = ggplot2::element_blank()),
    x_major = list(panel.grid.major.x = ggplot2::element_line(colour = "#E2E8F0", linewidth = 0.45),
                   panel.grid.major.y = ggplot2::element_blank(), panel.grid.minor = ggplot2::element_blank()),
    xy_major = list(panel.grid.major = ggplot2::element_line(colour = "#E2E8F0", linewidth = 0.45),
                    panel.grid.minor = ggplot2::element_blank()),
    xy_both = list(panel.grid.major = ggplot2::element_line(colour = "#E2E8F0", linewidth = 0.45),
                   panel.grid.minor = ggplot2::element_line(colour = "#F1F5F9", linewidth = 0.3)),
    if (identical(th, "light")) {
      list(panel.grid.major.y = ggplot2::element_line(colour = "#E2E8F0", linewidth = 0.45),
           panel.grid.major.x = ggplot2::element_blank(), panel.grid.minor = ggplot2::element_blank())
    } else NULL
  )

  brd_mode <- spec$panel_border %||% "auto"
  brd_args <- switch(brd_mode,
    box = list(panel.border = ggplot2::element_rect(fill = NA, colour = "#0F172A", linewidth = ax_lw)),
    axes = list(panel.border = ggplot2::element_blank(),
                axis.line = ggplot2::element_line(linewidth = ax_lw, colour = "black")),
    if (th %in% c("classic", "journal", "prism")) list(axis.line = ggplot2::element_line(linewidth = ax_lw, colour = "black"))
    else if (identical(th, "light")) list(axis.line.x = ggplot2::element_line(linewidth = ax_lw * 0.85, colour = "#334155"),
                                          axis.line.y = ggplot2::element_blank())
    else NULL
  )

  bg_col <- switch(spec$panel_bg %||% "white",
    subtle = "#F8FAFC",
    warm = "#FAF8F5",
    transparent = NA_character_,
    "white"
  )
  asp_val <- suppressWarnings(as.numeric(spec$aspect %||% NA))
  asp <- if (length(asp_val) == 1L && is.finite(asp_val) && asp_val > 0 && !identical(spec$graph_type, "radar")) asp_val else NULL

  tal <- c(left = 0, center = 0.5, right = 1)[[spec$title_align %||% "center"]] %||% 0.5
  ang <- spec$x_angle %||% 0
  radar_guard <- if (identical(spec$graph_type, "radar")) {
    ggplot2::theme(
      axis.line = ggplot2::element_blank(), axis.line.x = ggplot2::element_blank(), axis.line.y = ggplot2::element_blank(),
      axis.text = ggplot2::element_blank(), axis.text.x = ggplot2::element_blank(), axis.text.y = ggplot2::element_blank(),
      axis.ticks = ggplot2::element_blank(), axis.ticks.x = ggplot2::element_blank(), axis.ticks.y = ggplot2::element_blank(),
      axis.title = ggplot2::element_blank(), axis.title.x = ggplot2::element_blank(), axis.title.y = ggplot2::element_blank(),
      panel.grid = ggplot2::element_blank(), panel.grid.major = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank(), panel.grid.major.y = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(), panel.border = ggplot2::element_blank()
    )
  } else NULL

  cap_val <- trimws(spec$caption_custom %||% "")
  lab_args <- list(
    title = if (nzchar(spec$title %||% "")) spec$title else NULL,
    subtitle = if (nzchar(trimws(spec$subtitle %||% ""))) spec$subtitle else NULL
  )
  if (nzchar(cap_val)) lab_args$caption <- cap_val

  extra_thm <- c(
    list(
      axis.ticks = if (identical(spec$graph_type, "radar")) ggplot2::element_blank() else ggplot2::element_line(linewidth = ax_lw, colour = "black"),
      axis.ticks.length = grid::unit(if (identical(th, "prism")) 0.22 else 0.18, "cm"),
      axis.title.x = ggplot2::element_text(margin = ggplot2::margin(t = spec$gap_title_x %||% 6)),
      axis.title.y = ggplot2::element_text(margin = ggplot2::margin(r = spec$gap_title_y %||% 6)),
      axis.text.x = ggplot2::element_text(angle = ang, hjust = if (ang > 0) 1 else 0.5,
                                          vjust = if (ang > 0) 1 else 0.5,
                                          margin = ggplot2::margin(t = spec$gap_ticks %||% 3)),
      axis.text.y = ggplot2::element_text(margin = ggplot2::margin(r = spec$gap_ticks %||% 3)),
      legend.box.spacing = grid::unit(spec$gap_legend %||% 11, "pt"),
      plot.title = ggplot2::element_text(hjust = tal, face = "bold"),
      plot.subtitle = ggplot2::element_text(hjust = tal, colour = "#475569", size = bs * 0.85),
      plot.title.position = if (tal == 0) "plot" else "panel",
      panel.background = ggplot2::element_rect(fill = bg_col, colour = NA),
      aspect.ratio = asp
    ),
    grid_args,
    brd_args
  )
  out <- p + base + do.call(ggplot2::theme, Filter(Negate(is.null), extra_thm)) +
    caption_theme(spec) + axis_text_theme(spec) + legend_theme(spec) +
    do.call(ggplot2::labs, lab_args)
  if (!is.null(radar_guard)) out <- out + radar_guard
  if (isTRUE(spec$minor_ticks) && !identical(spec$graph_type, "radar") && inherits(out, "ggplot") && !inherits(out, "patchwork")) {
    out <- out + ggplot2::guides(x = ggplot2::guide_axis(minor.ticks = TRUE), y = ggplot2::guide_axis(minor.ticks = TRUE)) +
      ggplot2::theme(axis.minor.ticks.length = ggplot2::rel(0.5))
  }
  dc <- attr(p, "pw_dual_cols")
  if (!is.null(dc) && is.list(dc)) {
    dthm <- list(
      axis.title.y.left  = ggplot2::element_text(colour = dc$c1, margin = ggplot2::margin(r = spec$gap_title_y %||% 6)),
      axis.text.y.left   = ggplot2::element_text(colour = dc$c1, margin = ggplot2::margin(r = spec$gap_ticks %||% 3)),
      axis.ticks.y.left  = ggplot2::element_line(colour = dc$c1, linewidth = ax_lw),
      axis.title.y.right = ggplot2::element_text(colour = dc$c2, margin = ggplot2::margin(l = spec$gap_title_y %||% 6)),
      axis.text.y.right  = ggplot2::element_text(colour = dc$c2, margin = ggplot2::margin(l = spec$gap_ticks %||% 3)),
      axis.ticks.y.right = ggplot2::element_line(colour = dc$c2, linewidth = ax_lw)
    )
    if (!is.null(dc$top_col) && nzchar(dc$top_col)) {
      dthm$axis.title.x.top <- ggplot2::element_text(colour = dc$top_col, margin = ggplot2::margin(b = 4))
      dthm$axis.text.x.top  <- ggplot2::element_text(colour = dc$top_col)
      dthm$axis.ticks.x.top <- ggplot2::element_line(colour = dc$top_col, linewidth = ax_lw)
    }
    out <- out + do.call(ggplot2::theme, dthm)
  }
  out
}

LEGEND_INSIDE <- list(inside_tr = c(1, 1), inside_tl = c(0, 1), inside_br = c(1, 0), inside_bl = c(0, 0))

# Legend placement and layout. legend_pos: none/right/left/top/bottom, inside_tr/tl/br/bl,
# or inside_custom (using legend_x and legend_y in 0..1); legend_layout: auto, "row" (items
# side by side) or "column" (stacked); legend_box: how several legends are arranged;
# legend_align: start/center/end; legend_text_scale; legend_title; legend_frame.
legend_theme <- function(spec) {
  pos <- spec$legend_pos %||% "right"; base <- spec$base_size %||% 14
  inside <- if (identical(pos, "inside_custom")) {
    lx <- suppressWarnings(as.numeric(spec$legend_x %||% 0.96)); if (!is.finite(lx)) lx <- 0.96
    ly <- suppressWarnings(as.numeric(spec$legend_y %||% 0.96)); if (!is.finite(ly)) ly <- 0.96
    c(max(0, min(1, lx)), max(0, min(1, ly)))
  } else LEGEND_INSIDE[[pos]]
  side <- if (!is.null(inside)) "inside" else pos
  lay <- spec$legend_layout %||% "auto"
  dir <- if (lay == "row") "horizontal" else if (lay == "column") "vertical" else if (side %in% c("top", "bottom")) "horizontal" else NULL
  al <- spec$legend_align %||% "center"
  just <- if (side %in% c("top", "bottom")) c(left = 0, start = 0, center = 0.5, end = 1)[[al]] else if (side %in% c("left", "right")) c(start = 1, center = 0.5, end = 0)[[al]] else NULL
  args <- list(legend.position = side, legend.direction = dir,
               legend.box = if ((spec$legend_box %||% "auto") == "auto") NULL else spec$legend_box,
               legend.box.just = if (identical(spec$legend_box, "horizontal") || (side %in% c("top", "bottom") && (spec$legend_box %||% "auto") == "auto")) "center" else NULL,
               legend.text = ggplot2::element_text(size = base * 0.8 * (spec$legend_text_scale %||% 1)),
               legend.title = if (isFALSE(spec$legend_title)) ggplot2::element_blank() else ggplot2::element_text(size = base * 0.85 * (spec$legend_text_scale %||% 1)))
  if (!is.null(inside)) {
    args$legend.position.inside <- inside; args$legend.justification.inside <- inside
    args$legend.background <- ggplot2::element_rect(fill = grDevices::adjustcolor("white", 0.86), colour = NA)
  }
  if (isTRUE(spec$legend_frame)) {
    args$legend.background <- ggplot2::element_rect(fill = grDevices::adjustcolor("white", 0.92), colour = "#0F172A", linewidth = 0.55)
    args$legend.margin <- ggplot2::margin(4, 6, 4, 6)
  }
  if (!is.null(just)) { if (side %in% c("top", "bottom")) args$legend.justification <- c(just, 0.5) else args$legend.justification <- c(0.5, just) }
  if (side %in% c("top", "bottom")) args$legend.location <- "plot"                         # centred on the whole figure, not just the panel
  do.call(ggplot2::theme, Filter(Negate(is.null), args))
}

# The grey footnote under a graph: aligned to the whole figure (not the panel, so it never
# runs off the edge when there is a legend), left / centre / right, or hidden.
caption_theme <- function(spec) {
  if (isFALSE(spec$show_caption)) return(ggplot2::theme(plot.caption = ggplot2::element_blank()))
  ggplot2::theme(plot.caption = ggplot2::element_text(size = (spec$base_size %||% 14) * 0.65, colour = "grey40",
                                                      hjust = c(left = 0, center = 0.5, right = 1)[[spec$caption_align %||% "left"]]),
                 plot.caption.position = "plot")
}

# Size and weight of the axis titles and the axis labels (numbers and group names).
# axis_title_scale / axis_text_scale are relative to the font size (1 = default);
# bold_titles / bold_axis_text make them bold. Used by every graph, including the
# ones that build their own panels (heatmaps, survival, diagnostics).
axis_text_theme <- function(spec) {
  base <- spec$base_size %||% 14
  ggplot2::theme(
    axis.title = ggplot2::element_text(size = base * (spec$axis_title_scale %||% 1), face = if (isTRUE(spec$bold_titles %||% TRUE)) "bold" else "plain"),
    axis.text = ggplot2::element_text(colour = "black", size = base * 0.8 * (spec$axis_text_scale %||% 1),
                                      face = if (isTRUE(spec$bold_axis_text)) "bold" else "plain"))
}

#' Save a graph for publication
#'
#' Exports a graph at the given size and resolution. PNG and TIFF (LZW-compressed) are raster
#' formats for journals that ask for a resolution; PDF and SVG are vector formats.
#'
#' @param p A `ggplot` object (for example from [build_plot()]).
#' @param file The file to write.
#' @param format `"png"`, `"tiff"`, `"pdf"` or `"svg"`.
#' @param width,height Size in inches.
#' @param dpi Resolution for PNG and TIFF.
#' @return `file`, invisibly.
#' @examples
#' p <- plot(run_analysis(example_table("plantgrowth"), "anova"))
#' f <- save_plot(p, file.path(tempdir(), "growth.png"), width = 4, height = 3, dpi = 150)
#' file.exists(f)
#' @export
save_plot <- function(p, file, format = c("png", "tiff", "pdf", "svg"), width = 5, height = 4, dpi = 300) {
  format <- match.arg(format)
  switch(format,
    png = ggplot2::ggsave(file, p, width = width, height = height, dpi = dpi, device = "png", bg = "white"),
    tiff = ggplot2::ggsave(file, p, width = width, height = height, dpi = dpi, device = "tiff",
                           compression = "lzw", bg = "white"),
    pdf = ggplot2::ggsave(file, p, width = width, height = height,
                          device = if (capabilities("cairo")) grDevices::cairo_pdf else "pdf"),
    svg = ggplot2::ggsave(file, p, width = width, height = height,   # svglite is optional; R's own SVG device otherwise
                          device = if (requireNamespace("svglite", quietly = TRUE)) svglite::svglite else grDevices::svg))
  invisible(file)
}

# Point picking (interactive view) ------------------------------------------------------
# Where each raw data point was drawn (after jitter/dodge), with the table cell it came
# from. Returns data.frame(.row, .col, x, y) or NULL when the graph has no raw points
# (e.g. mean & error only, survival curves, PCA, dose-response means).
point_map <- function(tbl, spec, p) {
  spec <- merge_spec(default_spec(tbl$type), spec)
  gt <- spec$graph_type
  tb <- apply_order(tbl, spec$group_order)
  long <- switch(tbl$type,
    column = if (gt %in% c("dot", "beeswarm", "bar", "box", "violin", "raincloud", "before_after")) {
      if (gt == "before_after") tb$paired <- TRUE
      column_long(tb) },
    grouped = if (!gt %in% c("interaction", "grouped_heatmap")) grouped_long(tb),
    xy = if (gt %in% c("scatter", "loess", "density_2d")) xy_long(tb),
    nested = if (gt == "superplot") nested_long(tb),
    NULL)
  if (is.null(long) || !nrow(long) || !inherits(p, "ggplot") || inherits(p, "patchwork")) return(NULL)
  b <- ggplot2::ggplot_build(p)
  for (i in seq_along(p$layers)) {
    if (!inherits(p$layers[[i]]$geom, "GeomPoint")) next
    d <- b$data[[i]]
    if (nrow(d) == nrow(long)) {
      px <- d$x; py <- d$y
      if (isTRUE(spec$y_log)) { if (flip_ok(spec)) px <- 10^px else py <- 10^py }
      if (isTRUE(spec$x_log)) { if (flip_ok(spec)) py <- 10^py else px <- 10^px }
      return(data.frame(.row = long$.row, .col = long$.col, x = px, y = py, check.names = FALSE))
    }
  }
  NULL
}

# Nearest drawn point to a click, if it is close enough (distance as a fraction of the
# plotting area). Returns the matching row of point_map() or NULL.
nearest_point <- function(pm, x, y, xrange, yrange, tol = 0.03) {
  if (is.null(pm) || !nrow(pm) || is.null(x) || is.null(y)) return(NULL)
  d <- sqrt(((pm$x - x) / diff(xrange))^2 + ((pm$y - y) / diff(yrange))^2)
  k <- which.min(d)
  if (length(k) && is.finite(d[k]) && d[k] <= tol) pm[k, ] else NULL
}

# Ring drawn around the selected point in the interactive view (not in exports)
highlight_point <- function(p, pm, sel, spec) {
  if (is.null(sel) || is.null(pm) || inherits(p, "patchwork")) return(p)
  hit <- pm[pm$.row == sel$row & pm$.col == sel$col, , drop = FALSE]
  if (!nrow(hit)) return(p)
  p + ggplot2::annotate("point", x = hit$x[1], y = hit$y[1], shape = 21, colour = "#E8590C", fill = NA,
                        size = max(4, (spec$point_size %||% 2.5) * 2.6), stroke = 1.8)
}

# SuperPlot (nested data) -------------------------------------------------------------------------
# SuperPlot (Lord et al. 2020): every sub-sample as a small point coloured by its unit, each
# unit's mean as a large point in the same colour, and the summary (mean or median with the
# chosen error bar) computed from the unit means, so the error bar and brackets reflect n =
# units. When the same units are in every group, their means are joined by lines.
# Colour keys of a SuperPlot: each unit when the same units are in every group, otherwise
# the unit's position within its group (units in different groups are different animals,
# so no colour implies a pairing). Returns list(keys, labels, crossed).
superplot_keys <- function(tbl) {
  l <- nested_long(tbl); a <- aggregate_to_units(l); st <- nested_structure(l); d <- table_design(tbl)
  if (st == "independent") { k <- as.character(seq_len(max(table(a$group))))
    list(keys = k, labels = sprintf("%s %s of each group", tools::toTitleCase(d$unit_name), k), crossed = FALSE) }
  else { k <- levels(l$unit); list(keys = k, labels = k, crossed = TRUE) }
}

plot_superplot <- function(tbl, spec, result) {
  design <- table_design(tbl)
  l <- nested_long(tbl); a <- aggregate_to_units(l); st <- nested_structure(l)
  lv <- levels(l$group)
  if (st == "independent") {      # colour = position of the unit within its group (no pairing implied, no legend)
    a$key <- factor(stats::ave(seq_len(nrow(a)), a$group, FUN = seq_along))
  } else a$key <- factor(a$unit, levels = levels(l$unit))
  l$key <- a$key[match(paste(l$group, l$unit, sep = "\r"), paste(a$group, a$unit, sep = "\r"))]
  keys <- levels(a$key)
  mode <- spec$sp_colour %||% "unit"
  if (mode == "group") { l$col <- factor(l$group, levels = lv); a$col <- factor(a$group, levels = lv); ucol <- group_cols(spec, lv) }
  else if (mode == "single") { l$col <- factor("all"); a$col <- factor("all"); ucol <- c(all = palette_colors(spec$palette, 1, spec$colors)) }
  else {
    base <- if (spec$palette == "Viridis" || length(keys) > 8) grDevices::hcl.colors(length(keys), "Dark 3") else palette_colors(spec$palette, length(keys))
    cu <- spec$colors[!is.na(spec$colors) & nzchar(spec$colors)]
    if (length(cu)) base[seq_len(min(length(keys), length(cu)))] <- cu[seq_len(min(length(keys), length(cu)))]
    ucol <- stats::setNames(base, keys); l$col <- l$key; a$col <- a$key
  }
  sm <- do.call(rbind, lapply(lv, function(g) { b <- err_bounds(a$value[a$group == g], spec$center, spec$error)
    data.frame(group = g, center = b[["center"]], lo = b[["lo"]], hi = b[["hi"]]) }))
  sm$group <- factor(sm$group, levels = lv); a$group <- factor(a$group, levels = lv)
  sub_size <- spec$sp_sub_size %||% (spec$point_size * 0.55); sub_alpha <- spec$sp_sub_alpha %||% min(1, spec$point_alpha * 0.6)
  spread <- spec$sp_sub_spread %||% (max(spec$jitter, 0.05) * 1.6)
  unit_size <- spec$sp_unit_size %||% (spec$point_size * 1.7); unit_shape <- as.integer(spec$sp_unit_shape %||% 21)
  p <- ggplot2::ggplot(l, ggplot2::aes(x = group, y = value))
  if (isTRUE(spec$sp_show_subs %||% TRUE))
    p <- p + ggplot2::geom_point(ggplot2::aes(colour = col), position = ggplot2::position_jitter(width = spread, height = 0, seed = 1),
                                 size = sub_size, alpha = sub_alpha, shape = 16)
  if (st != "independent" && isTRUE(spec$sp_lines %||% TRUE))
    p <- p + ggplot2::geom_line(data = a, ggplot2::aes(x = group, y = value, group = unit, colour = col), linewidth = spec$line_width * 0.8, alpha = 0.7)
  if (spec$error != "none")
    p <- p + ggplot2::geom_errorbar(data = sm, inherit.aes = FALSE, ggplot2::aes(x = group, ymin = lo, ymax = hi), width = spec$err_width, linewidth = spec$line_width)
  show_legend <- mode == "unit" && st != "independent" && isTRUE(spec$sp_legend %||% TRUE)
  p <- p + ggplot2::geom_errorbar(data = sm, inherit.aes = FALSE, ggplot2::aes(x = group, ymin = center, ymax = center),
                                  width = spec$err_width * 2.2, linewidth = spec$line_width * 1.4) +
    ggplot2::geom_point(data = a, ggplot2::aes(x = group, y = value, fill = col), shape = unit_shape, colour = "black",
                        size = unit_size, stroke = spec$line_width * 0.9,
                        position = ggplot2::position_jitter(width = if (st == "independent") spread * 0.4 else 0, height = 0, seed = 2)) +
    ggplot2::scale_colour_manual(values = ucol, aesthetics = c("colour", "fill"),
                                 guide = if (show_legend) ggplot2::guide_legend(title = tools::toTitleCase(design$unit_name)) else "none")
  ytop <- max(c(l$value, sm$hi), na.rm = TRUE); ybot <- min(c(l$value, sm$lo), na.rm = TRUE)
  if (isTRUE(spec$sig_show) && !is.null(result) && !is.null(result$posthoc) && !is.null(result$unit_info))
    p <- add_brackets(p, result$posthoc, lv, ytop, ybot, spec)
  err_txt <- if (spec$error == "none") "" else sprintf("; line and error bar: %s of the %s means",
    if (spec$center == "median") "median with interquartile range" else tolower(ERROR_LABELS[[spec$error]]), design$unit_name)
  cap <- if (isTRUE(spec$sp_caption %||% TRUE)) paste(strwrap(sprintf("%s%s means%s (n = %s).",
           if (isTRUE(spec$sp_show_subs %||% TRUE)) sprintf("Small points: %s; large points: ", plural_word(2, design$sub_name)) else "Points: ",
           design$unit_name, err_txt, plural_word(2, design$unit_name)), width = max(40, round(spec$width * 13))), collapse = "\n")
  p <- p + ggplot2::labs(x = spec$x_title %||% "", y = spec$y_title %||% attr(l, "names_guv")[3] %||% "Value", caption = cap)
  y_scale(p, spec)
}

# Axis break --------------------------------------------------------------------------------
# Can this graph take a y-axis break? (linear y axis, one panel, categories or numbers on x)
axis_break_ok <- function(tbl, spec) {
  tbl$type %in% c("column", "nested", "grouped", "xy") && !isTRUE(spec$y_log) && !isTRUE(spec$y_reverse) && !isTRUE(spec$flip) &&
    !spec$graph_type %in% c("roc", "roc_compare", "bland_altman", "anova_diag", "prop_ci", "estimation", "boot_dist",
                            "ridgeline", "ecdf", "dumbbell", "grouped_heatmap",
                            "pca_scores", "pca_biplot", "pca_scree", "pca_loadings", "volcano", "heatmap", "corr_heatmap", "parallel", "radar")
}

# Suggest where to break: the largest gap between consecutive sorted values (if it covers at
# least 30% of the range), as c(from, to) with a little margin on each side.
suggest_axis_break <- function(tbl) {
  v <- switch(tbl$type, column = column_long(tbl)$value, nested = nested_long(tbl)$value, grouped = grouped_long(tbl)$value, xy = xy_long(tbl)$y, NULL)
  v <- sort(unique(v[is.finite(v)])); if (length(v) < 3) return(NULL)
  g <- diff(v); k <- which.max(g)
  if (g[k] < 0.3 * diff(range(c(0, v)))) return(NULL)
  pad <- 0.1 * g[k]
  signif(c(v[k] + pad, v[k + 1] - pad), 2)
}

# Break the y axis between `from` and `to`: the plot is drawn twice, the lower part up to
# `from` and the upper part from `to`, stacked with patchwork and marked with diagonal ticks.
# Bars in the lower part stop at the break, so their length no longer matches the value:
# Cleveland (1985) advises a clear, full break and a log scale where possible.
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

# Visual graph gallery metadata & inline SVG thumbnails -------------------------------------
GRAPH_GALLERY_LABELS <- c(
  dot = "Scatter dot", beeswarm = "Beeswarm", bar = "Bar + points", lollipop = "Lollipop",
  box = "Box plot", violin = "Violin plot", raincloud = "Raincloud",
  ridgeline = "Ridgeline", ecdf = "ECDF", mean_err = "Mean & error",
  before_after = "Before\u2013after", dumbbell = "Dumbbell", waterfall = "Waterfall",
  bland_altman = "Bland\u2013Altman", roc = "ROC curve", estimation = "Estimation plot",
  boot_dist = "Bootstrap dist.", anova_diag = "Residuals & Q-Q",
  scatter = "Scatter + fit", loess = "Smooth LOESS", density_2d = "2D density", area = "Shaded area",
  line = "Connected line", spectrum = "Spectrum + peaks", dual_y = "Dual Y-axis",
  threshold_line = "Threshold line", curve_fit = "Nonlinear curve fit", dose_curve = "Dose\u2013response",
  grouped_dot = "Grouped dots", grouped_bar = "Grouped bars", grouped_box = "Grouped boxes",
  grouped_violin = "Grouped violins", grouped_heatmap = "Summary tiles",
  interaction = "Interaction", rm_spaghetti = "Trajectories", actogram = "Actogram",
  km = "Kaplan\u2013Meier", cum_incidence = "Cum. incidence", rmst = "RMST area", reverse_km = "Follow-up (rev. KM)",
  stacked_bar = "Stacked counts", percent_bar = "Stacked %", balloon = "Balloon matrix", mosaic = "Mosaic plot", sankey = "Sankey flow", alluvial = "Alluvial flow", prop_ci = "Proportions + CI",
  forest = "Forest plot", reg_diag = "Residuals & Q-Q", pred_prob = "Predicted prob.", roc_compare = "Compare ROCs",
  superplot = "SuperPlot",
  pca_scores = "PCA scores", pca_biplot = "PCA biplot", pca_scree = "Scree plot",
  pca_loadings = "PC1 loadings", parallel = "Parallel coords", radar = "Radar profile",
  volcano = "Volcano plot", heatmap = "Clustered heatmap", corr_heatmap = "Correlation matrix"
)

# Crisp minimal 44x28 SVG preview for each graph type
graph_svg_icon <- function(gt) {
  axes <- '<line x1="5" y1="3" x2="5" y2="24" stroke="#64748B" stroke-width="1.2"/><line x1="5" y1="24" x2="41" y2="24" stroke="#64748B" stroke-width="1.2"/>'
  body <- switch(gt,
    dot = '<circle cx="13" cy="17" r="1.4" fill="#2457C5"/><circle cx="15" cy="13" r="1.4" fill="#2457C5"/><circle cx="12" cy="15" r="1.4" fill="#2457C5"/><line x1="10" y1="15" x2="18" y2="15" stroke="#0F172A" stroke-width="1.4"/><line x1="14" y1="11" x2="14" y2="19" stroke="#0F172A" stroke-width="1.1"/><circle cx="30" cy="8" r="1.4" fill="#D55E00"/><circle cx="28" cy="11" r="1.4" fill="#D55E00"/><circle cx="32" cy="10" r="1.4" fill="#D55E00"/><line x1="26" y1="10" x2="34" y2="10" stroke="#0F172A" stroke-width="1.4"/><line x1="30" y1="6" x2="30" y2="14" stroke="#0F172A" stroke-width="1.1"/>',
    beeswarm = '<circle cx="14" cy="18" r="1.3" fill="#2457C5"/><circle cx="11.5" cy="15" r="1.3" fill="#2457C5"/><circle cx="16.5" cy="15" r="1.3" fill="#2457C5"/><circle cx="14" cy="12" r="1.3" fill="#2457C5"/><line x1="10" y1="15" x2="18" y2="15" stroke="#0F172A" stroke-width="1.3"/><circle cx="30" cy="14" r="1.3" fill="#D55E00"/><circle cx="27.5" cy="10.5" r="1.3" fill="#D55E00"/><circle cx="32.5" cy="10.5" r="1.3" fill="#D55E00"/><circle cx="30" cy="7" r="1.3" fill="#D55E00"/><line x1="26" y1="10.5" x2="34" y2="10.5" stroke="#0F172A" stroke-width="1.3"/>',
    bar = '<rect x="10" y="13" width="9" height="11" fill="#2457C5" fill-opacity="0.35" stroke="#2457C5" stroke-width="1.2"/><line x1="14.5" y1="10" x2="14.5" y2="16" stroke="#0F172A" stroke-width="1.1"/><circle cx="13" cy="14" r="1.2" fill="#2457C5"/><circle cx="16" cy="12" r="1.2" fill="#2457C5"/><rect x="26" y="7" width="9" height="17" fill="#D55E00" fill-opacity="0.35" stroke="#D55E00" stroke-width="1.2"/><line x1="30.5" y1="4" x2="30.5" y2="10" stroke="#0F172A" stroke-width="1.1"/><circle cx="29" cy="8" r="1.2" fill="#D55E00"/><circle cx="32" cy="6" r="1.2" fill="#D55E00"/>',
    lollipop = '<line x1="12" y1="24" x2="12" y2="14" stroke="#2457C5" stroke-width="1.6"/><circle cx="12" cy="14" r="2.4" fill="#2457C5" stroke="#0F172A" stroke-width="0.8"/><line x1="22" y1="24" x2="22" y2="7" stroke="#D55E00" stroke-width="1.6"/><circle cx="22" cy="7" r="2.4" fill="#D55E00" stroke="#0F172A" stroke-width="0.8"/><line x1="32" y1="24" x2="32" y2="11" stroke="#009E73" stroke-width="1.6"/><circle cx="32" cy="11" r="2.4" fill="#009E73" stroke="#0F172A" stroke-width="0.8"/>',
    box = '<line x1="14" y1="7" x2="14" y2="21" stroke="#2457C5" stroke-width="1.1"/><rect x="10" y="10" width="8" height="8" fill="#2457C5" fill-opacity="0.3" stroke="#2457C5" stroke-width="1.2"/><line x1="10" y1="14" x2="18" y2="14" stroke="#0F172A" stroke-width="1.3"/><line x1="30" y1="5" x2="30" y2="18" stroke="#D55E00" stroke-width="1.1"/><rect x="26" y="8" width="8" height="7" fill="#D55E00" fill-opacity="0.3" stroke="#D55E00" stroke-width="1.2"/><line x1="26" y1="11.5" x2="34" y2="11.5" stroke="#0F172A" stroke-width="1.3"/>',
    violin = '<path d="M14,5 C17,9 18,12 18,14 C18,16 17,19 14,22 C11,19 10,16 10,14 C10,12 11,9 14,5 Z" fill="#2457C5" fill-opacity="0.3" stroke="#2457C5" stroke-width="1.1"/><line x1="11" y1="14" x2="17" y2="14" stroke="#0F172A" stroke-width="1.3"/><path d="M30,4 C33,7 34,10 34,12 C34,14 33,17 30,20 C27,17 26,14 26,12 C26,10 27,7 30,4 Z" fill="#D55E00" fill-opacity="0.3" stroke="#D55E00" stroke-width="1.1"/><line x1="27" y1="12" x2="33" y2="12" stroke="#0F172A" stroke-width="1.3"/>',
    raincloud = '<path d="M14,7 C18,10 19,15 14,20 Z" fill="#2457C5" fill-opacity="0.35" stroke="#2457C5" stroke-width="1"/><rect x="11" y="11" width="2.5" height="6" fill="#2457C5" fill-opacity="0.5"/><circle cx="9" cy="13" r="1" fill="#2457C5"/><circle cx="9.5" cy="16" r="1" fill="#2457C5"/><path d="M31,5 C35,8 36,13 31,18 Z" fill="#D55E00" fill-opacity="0.35" stroke="#D55E00" stroke-width="1"/><rect x="28" y="9" width="2.5" height="6" fill="#D55E00" fill-opacity="0.5"/><circle cx="26" cy="10" r="1" fill="#D55E00"/><circle cx="26.5" cy="14" r="1" fill="#D55E00"/>',
    ridgeline = '<path d="M8,10 C13,10 15,4 19,4 C23,4 25,10 32,10 Z" fill="#2457C5" fill-opacity="0.45" stroke="#2457C5" stroke-width="1"/><path d="M11,16 C16,16 19,10 24,10 C29,10 31,16 38,16 Z" fill="#D55E00" fill-opacity="0.45" stroke="#D55E00" stroke-width="1"/><path d="M9,22 C14,22 18,16 22,16 C26,16 29,22 36,22 Z" fill="#009E73" fill-opacity="0.45" stroke="#009E73" stroke-width="1"/>',
    ecdf = '<polyline points="7,23 12,23 12,18 18,18 18,12 25,12 25,6 39,6" fill="none" stroke="#2457C5" stroke-width="1.5"/><polyline points="7,23 16,23 16,20 23,20 23,14 31,14 31,7 39,7" fill="none" stroke="#D55E00" stroke-width="1.5"/>',
    mean_err = '<line x1="14" y1="10" x2="14" y2="20" stroke="#0F172A" stroke-width="1.2"/><circle cx="14" cy="15" r="2.5" fill="#2457C5"/><line x1="30" y1="6" x2="30" y2="15" stroke="#0F172A" stroke-width="1.2"/><circle cx="30" cy="10.5" r="2.5" fill="#D55E00"/>',
    before_after = '<line x1="14" y1="18" x2="30" y2="11" stroke="#94A3B8" stroke-width="1.1"/><line x1="14" y1="14" x2="30" y2="8" stroke="#94A3B8" stroke-width="1.1"/><line x1="14" y1="11" x2="30" y2="6" stroke="#94A3B8" stroke-width="1.1"/><circle cx="14" cy="18" r="1.6" fill="#2457C5"/><circle cx="14" cy="14" r="1.6" fill="#2457C5"/><circle cx="14" cy="11" r="1.6" fill="#2457C5"/><circle cx="30" cy="11" r="1.6" fill="#D55E00"/><circle cx="30" cy="8" r="1.6" fill="#D55E00"/><circle cx="30" cy="6" r="1.6" fill="#D55E00"/>',
    dumbbell = '<line x1="11" y1="8" x2="33" y2="8" stroke="#94A3B8" stroke-width="1.3"/><circle cx="11" cy="8" r="1.9" fill="#2457C5"/><circle cx="33" cy="8" r="1.9" fill="#D55E00"/><line x1="14" y1="14" x2="29" y2="14" stroke="#94A3B8" stroke-width="1.3"/><circle cx="14" cy="14" r="1.9" fill="#2457C5"/><circle cx="29" cy="14" r="1.9" fill="#D55E00"/><line x1="17" y1="20" x2="25" y2="20" stroke="#94A3B8" stroke-width="1.3"/><circle cx="17" cy="20" r="1.9" fill="#2457C5"/><circle cx="25" cy="20" r="1.9" fill="#D55E00"/>',
    waterfall = '<line x1="6" y1="14" x2="40" y2="14" stroke="#0F172A" stroke-width="1"/><rect x="8" y="6" width="5" height="8" fill="#2457C5"/><rect x="14" y="9" width="5" height="5" fill="#2457C5"/><rect x="20" y="12" width="5" height="2" fill="#2457C5"/><rect x="26" y="14" width="5" height="4" fill="#D55E00"/><rect x="32" y="14" width="5" height="8" fill="#D55E00"/>',
    bland_altman = '<line x1="6" y1="14" x2="40" y2="14" stroke="#2457C5" stroke-width="1.3"/><line x1="6" y1="7" x2="40" y2="7" stroke="#D55E00" stroke-width="1" stroke-dasharray="2.5 2"/><line x1="6" y1="20" x2="40" y2="20" stroke="#D55E00" stroke-width="1" stroke-dasharray="2.5 2"/><circle cx="13" cy="12" r="1.3" fill="#0F172A"/><circle cx="21" cy="16" r="1.3" fill="#0F172A"/><circle cx="29" cy="11" r="1.3" fill="#0F172A"/><circle cx="35" cy="15" r="1.3" fill="#0F172A"/>',
    roc = '<line x1="6" y1="23" x2="39" y2="4" stroke="#94A3B8" stroke-width="1" stroke-dasharray="2.5 2"/><polyline points="6,23 6,12 13,7 25,4.5 39,4" fill="none" stroke="#2457C5" stroke-width="1.7"/><circle cx="13" cy="7" r="2" fill="#FFFFFF" stroke="#2457C5" stroke-width="1.2"/>',
    roc_compare = '<line x1="6" y1="23" x2="39" y2="4" stroke="#94A3B8" stroke-width="1" stroke-dasharray="2.5 2"/><polyline points="6,23 7,10 17,6 39,4" fill="none" stroke="#2457C5" stroke-width="1.6"/><polyline points="6,23 11,14 23,9 39,4" fill="none" stroke="#D55E00" stroke-width="1.6"/>',
    estimation = '<circle cx="12" cy="16" r="1.3" fill="#2457C5"/><circle cx="15" cy="14" r="1.3" fill="#2457C5"/><circle cx="24" cy="9" r="1.3" fill="#D55E00"/><circle cx="27" cy="11" r="1.3" fill="#D55E00"/><path d="M35,16 C39,14 39,10 35,8 Z" fill="#0F172A" fill-opacity="0.25"/><circle cx="35" cy="12" r="1.7" fill="#0F172A"/><line x1="35" y1="7" x2="35" y2="17" stroke="#0F172A" stroke-width="1.2"/>',
    boot_dist = '<rect x="8" y="19" width="4" height="5" fill="#2457C5" fill-opacity="0.5"/><rect x="13" y="14" width="4" height="10" fill="#2457C5" fill-opacity="0.65"/><rect x="18" y="7" width="4" height="17" fill="#2457C5" fill-opacity="0.8"/><rect x="23" y="9" width="4" height="15" fill="#2457C5" fill-opacity="0.7"/><rect x="28" y="16" width="4" height="8" fill="#2457C5" fill-opacity="0.55"/><rect x="33" y="20" width="4" height="4" fill="#2457C5" fill-opacity="0.45"/>',
    anova_diag = , reg_diag = '<line x1="7" y1="14" x2="21" y2="14" stroke="#94A3B8" stroke-width="1" stroke-dasharray="2 1.5"/><circle cx="10" cy="11" r="1.1" fill="#0F172A"/><circle cx="14" cy="17" r="1.1" fill="#0F172A"/><circle cx="18" cy="12" r="1.1" fill="#0F172A"/><line x1="25" y1="21" x2="39" y2="6" stroke="#94A3B8" stroke-width="1" stroke-dasharray="2 1.5"/><circle cx="27" cy="19" r="1.1" fill="#2457C5"/><circle cx="32" cy="13.5" r="1.1" fill="#2457C5"/><circle cx="37" cy="8" r="1.1" fill="#2457C5"/>',
    scatter = '<line x1="8" y1="21" x2="38" y2="6" stroke="#2457C5" stroke-width="1.5"/><circle cx="11" cy="19" r="1.4" fill="#2457C5"/><circle cx="18" cy="16" r="1.4" fill="#2457C5"/><circle cx="25" cy="11" r="1.4" fill="#2457C5"/><circle cx="34" cy="8" r="1.4" fill="#2457C5"/>',
    loess = '<path d="M8,21 C15,12 22,19 29,11 C33,7 36,7 39,8 L39,5 C35,5 32,5 28,9 C21,16 15,9 8,19 Z" fill="#2457C5" fill-opacity="0.18"/><path d="M8,20 C15,10.5 22,17.5 29,10 C33,6 36,6 39,6.5" fill="none" stroke="#2457C5" stroke-width="1.6"/><circle cx="12" cy="15" r="1.2" fill="#2457C5"/><circle cx="23" cy="15" r="1.2" fill="#2457C5"/><circle cx="34" cy="7" r="1.2" fill="#2457C5"/>',
    density_2d = '<ellipse cx="24" cy="14" rx="12" ry="7.5" fill="#2457C5" fill-opacity="0.14" stroke="#2457C5" stroke-width="0.9"/><ellipse cx="24" cy="14" rx="8" ry="4.8" fill="#2457C5" fill-opacity="0.22" stroke="#2457C5" stroke-width="0.9"/><ellipse cx="24" cy="14" rx="4" ry="2.4" fill="#2457C5" fill-opacity="0.35"/><circle cx="22" cy="14" r="1.1" fill="#0F172A"/><circle cx="27" cy="13" r="1.1" fill="#0F172A"/><circle cx="16" cy="18" r="1.1" fill="#0F172A"/>',
    area = '<polygon points="8,24 8,18 16,13 26,15 37,7 37,24" fill="#2457C5" fill-opacity="0.25"/><polyline points="8,18 16,13 26,15 37,7" fill="none" stroke="#2457C5" stroke-width="1.6"/>',
    line = '<polyline points="9,19 17,13 26,15 36,7" fill="none" stroke="#2457C5" stroke-width="1.5"/><circle cx="9" cy="19" r="1.5" fill="#2457C5"/><circle cx="17" cy="13" r="1.5" fill="#2457C5"/><circle cx="26" cy="15" r="1.5" fill="#2457C5"/><circle cx="36" cy="7" r="1.5" fill="#2457C5"/>',
    spectrum = '<polyline points="7,22 12,21 16,8 20,20 26,14 31,21 39,22" fill="none" stroke="#2457C5" stroke-width="1.5"/><line x1="16" y1="3" x2="16" y2="7" stroke="#0F172A" stroke-width="1.1" stroke-dasharray="1.5 1"/><line x1="26" y1="9" x2="26" y2="13" stroke="#0F172A" stroke-width="1.1" stroke-dasharray="1.5 1"/>',
    dual_y = '<line x1="39" y1="3" x2="39" y2="24" stroke="#009E73" stroke-width="1.2"/><polyline points="7,22 14,22 19,7 24,18 30,21 37,22" fill="none" stroke="#2457C5" stroke-width="1.5"/><polyline points="7,22 14,22 37,8" fill="none" stroke="#009E73" stroke-width="1.4" stroke-dasharray="2.5 1.5"/>',
    threshold_line = '<polyline points="7,7 17,7 22,7" fill="none" stroke="#0053D6" stroke-width="1.7"/><polyline points="22,7 24,13 28,13" fill="none" stroke="#65CBF3" stroke-width="1.7"/><polyline points="24,13 26,19 28,13" fill="none" stroke="#FFDB13" stroke-width="1.7"/><polyline points="28,13 31,7 39,7" fill="none" stroke="#0053D6" stroke-width="1.7"/>',
    curve_fit = '<path d="M8,7 C17,7 21,8 24,14 C27,20 31,21 38,21" fill="none" stroke="#D55E00" stroke-width="1.6"/><line x1="6" y1="14" x2="24" y2="14" stroke="#0F172A" stroke-width="1" stroke-dasharray="2 1.5"/><line x1="24" y1="14" x2="24" y2="24" stroke="#0F172A" stroke-width="1" stroke-dasharray="2 1.5"/><circle cx="11" cy="7.5" r="1.2" fill="#64748B"/><circle cx="24" cy="14" r="1.3" fill="#D55E00"/><circle cx="35" cy="20.5" r="1.2" fill="#64748B"/>',
    dose_curve = '<path d="M8,21 C16,21 19,14 23,11 C27,8 30,6 38,6" fill="none" stroke="#2457C5" stroke-width="1.6"/><line x1="21" y1="13" x2="21" y2="24" stroke="#D55E00" stroke-width="1" stroke-dasharray="2 2"/><circle cx="10" cy="21" r="1.3" fill="#2457C5"/><circle cx="21" cy="13" r="1.3" fill="#2457C5"/><circle cx="35" cy="6" r="1.3" fill="#2457C5"/>',
    grouped_dot = '<circle cx="12" cy="16" r="1.3" fill="#2457C5"/><circle cx="18" cy="11" r="1.3" fill="#D55E00"/><circle cx="28" cy="14" r="1.3" fill="#2457C5"/><circle cx="34" cy="7" r="1.3" fill="#D55E00"/><line x1="10" y1="16" x2="14" y2="16" stroke="#0F172A" stroke-width="1.2"/><line x1="16" y1="11" x2="20" y2="11" stroke="#0F172A" stroke-width="1.2"/><line x1="26" y1="14" x2="30" y2="14" stroke="#0F172A" stroke-width="1.2"/><line x1="32" y1="7" x2="36" y2="7" stroke="#0F172A" stroke-width="1.2"/>',
    grouped_bar = '<rect x="9" y="13" width="6" height="11" fill="#2457C5" fill-opacity="0.75"/><rect x="16" y="9" width="6" height="15" fill="#D55E00" fill-opacity="0.75"/><rect x="26" y="15" width="6" height="9" fill="#2457C5" fill-opacity="0.75"/><rect x="33" y="6" width="6" height="18" fill="#D55E00" fill-opacity="0.75"/>',
    grouped_box = '<rect x="9" y="12" width="6" height="7" fill="#2457C5" fill-opacity="0.35" stroke="#2457C5"/><rect x="16" y="8" width="6" height="8" fill="#D55E00" fill-opacity="0.35" stroke="#D55E00"/><rect x="26" y="13" width="6" height="7" fill="#2457C5" fill-opacity="0.35" stroke="#2457C5"/><rect x="33" y="6" width="6" height="8" fill="#D55E00" fill-opacity="0.35" stroke="#D55E00"/>',
    grouped_violin = '<path d="M11,9 C13,12 13,17 11,20 C9,17 9,12 11,9 Z" fill="#2457C5" fill-opacity="0.35" stroke="#2457C5" stroke-width="1"/><path d="M18,7 C20,10 20,15 18,18 C16,15 16,10 18,7 Z" fill="#D55E00" fill-opacity="0.35" stroke="#D55E00" stroke-width="1"/><path d="M29,10 C31,13 31,18 29,21 C27,18 27,13 29,10 Z" fill="#2457C5" fill-opacity="0.35" stroke="#2457C5" stroke-width="1"/><path d="M36,5 C38,8 38,14 36,17 C34,14 34,8 36,5 Z" fill="#D55E00" fill-opacity="0.35" stroke="#D55E00" stroke-width="1"/>',
    grouped_heatmap = '<rect x="10" y="6" width="9" height="8" fill="#BFDBFE" stroke="#fff"/><rect x="19" y="6" width="9" height="8" fill="#3B82F6" stroke="#fff"/><rect x="28" y="6" width="9" height="8" fill="#1E40AF" stroke="#fff"/><rect x="10" y="14" width="9" height="8" fill="#3B82F6" stroke="#fff"/><rect x="19" y="14" width="9" height="8" fill="#93C5FD" stroke="#fff"/><rect x="28" y="14" width="9" height="8" fill="#2563EB" stroke="#fff"/>',
    interaction = '<line x1="12" y1="17" x2="34" y2="13" stroke="#2457C5" stroke-width="1.5"/><line x1="12" y1="15" x2="34" y2="6" stroke="#D55E00" stroke-width="1.5"/><circle cx="12" cy="17" r="1.7" fill="#2457C5"/><circle cx="34" cy="13" r="1.7" fill="#2457C5"/><circle cx="12" cy="15" r="1.7" fill="#D55E00"/><circle cx="34" cy="6" r="1.7" fill="#D55E00"/>',
    actogram = '<rect x="6" y="5" width="16" height="4" fill="#94A3B8"/><rect x="6" y="5" width="3" height="4" fill="#2457C5"/><rect x="12" y="5" width="5" height="4" fill="#2457C5"/><rect x="6" y="11" width="16" height="4" fill="#94A3B8"/><rect x="9" y="11" width="4" height="4" fill="#2457C5"/><rect x="15" y="11" width="4" height="4" fill="#2457C5"/><rect x="6" y="17" width="16" height="4" fill="#94A3B8"/><rect x="7" y="17" width="5" height="4" fill="#2457C5"/><rect x="26" y="5" width="16" height="4" fill="#94A3B8"/><rect x="29" y="5" width="6" height="4" fill="#D55E00"/><rect x="26" y="11" width="16" height="4" fill="#94A3B8"/><rect x="33" y="11" width="6" height="4" fill="#D55E00"/><rect x="26" y="17" width="16" height="4" fill="#94A3B8"/><rect x="30" y="17" width="5" height="4" fill="#D55E00"/>',
    rm_spaghetti = '<polyline points="10,18 22,15 35,14" fill="none" stroke="#2457C5" stroke-opacity="0.35" stroke-width="1"/><polyline points="10,15 22,12 35,11" fill="none" stroke="#2457C5" stroke-width="1.7"/><polyline points="10,17 22,10 35,6" fill="none" stroke="#D55E00" stroke-width="1.7"/>',
    km = '<polyline points="7,6 15,6 15,11 25,11 25,16 38,16" fill="none" stroke="#2457C5" stroke-width="1.5"/><polyline points="7,6 12,6 12,13 20,13 20,20 38,20" fill="none" stroke="#D55E00" stroke-width="1.5"/>',
    cum_incidence = '<polyline points="7,22 14,22 14,17 24,17 24,11 38,11" fill="none" stroke="#2457C5" stroke-width="1.5"/><polyline points="7,22 12,22 12,14 21,14 21,7 38,7" fill="none" stroke="#D55E00" stroke-width="1.5"/>',
    rmst = '<polygon points="7,6 18,6 18,12 28,12 28,24 7,24" fill="#2457C5" fill-opacity="0.2"/><polyline points="7,6 18,6 18,12 28,12" fill="none" stroke="#2457C5" stroke-width="1.6"/><line x1="28" y1="4" x2="28" y2="24" stroke="#0F172A" stroke-width="1.1" stroke-dasharray="2 2"/>',
    reverse_km = '<polyline points="7,6 18,6 18,9 29,9 29,14 38,14" fill="none" stroke="#2457C5" stroke-width="1.6"/><line x1="23" y1="4" x2="23" y2="24" stroke="#94A3B8" stroke-width="1" stroke-dasharray="2 2"/>',
    stacked_bar = '<rect x="11" y="15" width="9" height="9" fill="#2457C5" fill-opacity="0.8"/><rect x="11" y="8" width="9" height="7" fill="#D55E00" fill-opacity="0.8"/><rect x="27" y="13" width="9" height="11" fill="#2457C5" fill-opacity="0.8"/><rect x="27" y="5" width="9" height="8" fill="#D55E00" fill-opacity="0.8"/>',
    percent_bar = '<rect x="11" y="12" width="9" height="12" fill="#2457C5" fill-opacity="0.8"/><rect x="11" y="5" width="9" height="7" fill="#D55E00" fill-opacity="0.8"/><rect x="27" y="16" width="9" height="8" fill="#2457C5" fill-opacity="0.8"/><rect x="27" y="5" width="9" height="11" fill="#D55E00" fill-opacity="0.8"/>',
    balloon = '<circle cx="15" cy="9" r="3.6" fill="#2457C5" fill-opacity="0.75"/><circle cx="31" cy="9" r="1.9" fill="#D55E00" fill-opacity="0.75"/><circle cx="15" cy="18" r="2.1" fill="#2457C5" fill-opacity="0.75"/><circle cx="31" cy="18" r="4.1" fill="#D55E00" fill-opacity="0.75"/>',
    sankey = '<rect x="7" y="5" width="4" height="10" fill="#64748B"/><rect x="7" y="17" width="4" height="7" fill="#64748B"/><rect x="35" y="5" width="4" height="6" fill="#64748B"/><rect x="35" y="13" width="4" height="11" fill="#64748B"/><path d="M11,5 C23,5 23,5 35,5 L35,11 C23,11 23,15 11,15 Z" fill="#2457C5" fill-opacity="0.6"/><path d="M11,17 C23,17 23,13 35,13 L35,24 C23,24 23,24 11,24 Z" fill="#D55E00" fill-opacity="0.6"/>',
    alluvial = '<rect x="5" y="5" width="3.5" height="10" fill="#64748B"/><rect x="5" y="17" width="3.5" height="7" fill="#64748B"/><rect x="21" y="5" width="3.5" height="12" fill="#64748B"/><rect x="21" y="19" width="3.5" height="5" fill="#64748B"/><rect x="37" y="5" width="3.5" height="8" fill="#64748B"/><rect x="37" y="15" width="3.5" height="9" fill="#64748B"/><path d="M8.5,5 C15,5 15,5 21,5 L21,14 C15,14 15,15 8.5,15 Z" fill="#2457C5" fill-opacity="0.6"/><path d="M8.5,17 C15,17 15,14 21,14 L21,17 C15,17 15,24 8.5,24 Z" fill="#D55E00" fill-opacity="0.6"/><path d="M24.5,5 C31,5 31,5 37,5 L37,13 C31,13 31,17 24.5,17 Z" fill="#2457C5" fill-opacity="0.6"/><path d="M24.5,19 C31,19 31,15 37,15 L37,24 C31,24 31,24 24.5,24 Z" fill="#D55E00" fill-opacity="0.6"/>',
    mosaic = '<rect x="8" y="6" width="12" height="11" fill="#2457C5" fill-opacity="0.75" stroke="#fff"/><rect x="8" y="17" width="12" height="6" fill="#D55E00" fill-opacity="0.75" stroke="#fff"/><rect x="21" y="6" width="17" height="6" fill="#2457C5" fill-opacity="0.75" stroke="#fff"/><rect x="21" y="12" width="17" height="11" fill="#D55E00" fill-opacity="0.75" stroke="#fff"/>',
    prop_ci = '<line x1="12" y1="15" x2="12" y2="22" stroke="#0F172A" stroke-width="1.1"/><circle cx="12" cy="18.5" r="1.8" fill="#2457C5"/><line x1="23" y1="10" x2="23" y2="17" stroke="#0F172A" stroke-width="1.1"/><circle cx="23" cy="13.5" r="1.8" fill="#2457C5"/><line x1="34" y1="5" x2="34" y2="12" stroke="#0F172A" stroke-width="1.1"/><circle cx="34" cy="8.5" r="1.8" fill="#2457C5"/>',
    forest = '<line x1="22" y1="4" x2="22" y2="24" stroke="#94A3B8" stroke-width="1" stroke-dasharray="2 2"/><line x1="12" y1="9" x2="24" y2="9" stroke="#0F172A" stroke-width="1.2"/><circle cx="18" cy="9" r="1.8" fill="#2457C5"/><line x1="24" y1="15" x2="36" y2="15" stroke="#0F172A" stroke-width="1.2"/><circle cx="30" cy="15" r="1.8" fill="#2457C5"/><line x1="17" y1="21" x2="27" y2="21" stroke="#0F172A" stroke-width="1.2"/><circle cx="22" cy="21" r="1.8" fill="#FFFFFF" stroke="#0F172A" stroke-width="1.1"/>',
    pred_prob = '<path d="M8,21 C18,21 24,7 38,6" fill="none" stroke="#2457C5" stroke-width="1.6"/><path d="M8,22 C18,22 24,9 38,8 L38,5 C24,5 18,19 8,20 Z" fill="#2457C5" fill-opacity="0.18"/>',
    superplot = '<circle cx="12" cy="17" r="1" fill="#2457C5" fill-opacity="0.5"/><circle cx="16" cy="15" r="1" fill="#D55E00" fill-opacity="0.5"/><circle cx="13" cy="14" r="2.2" fill="#2457C5" stroke="#0F172A" stroke-width="0.9"/><circle cx="30" cy="9" r="1" fill="#2457C5" fill-opacity="0.5"/><circle cx="33" cy="11" r="1" fill="#D55E00" fill-opacity="0.5"/><circle cx="31" cy="10" r="2.2" fill="#D55E00" stroke="#0F172A" stroke-width="0.9"/>',
    pca_scores = '<ellipse cx="16" cy="16" rx="7" ry="4.5" fill="#2457C5" fill-opacity="0.15" stroke="#2457C5" stroke-width="1"/><ellipse cx="30" cy="10" rx="7" ry="4.5" fill="#D55E00" fill-opacity="0.15" stroke="#D55E00" stroke-width="1"/><circle cx="15" cy="16" r="1.2" fill="#2457C5"/><circle cx="18" cy="15" r="1.2" fill="#2457C5"/><circle cx="29" cy="10" r="1.2" fill="#D55E00"/><circle cx="32" cy="9" r="1.2" fill="#D55E00"/>',
    pca_biplot = '<line x1="23" y1="14" x2="34" y2="8" stroke="#475569" stroke-width="1.2"/><line x1="23" y1="14" x2="13" y2="9" stroke="#475569" stroke-width="1.2"/><circle cx="15" cy="16" r="1.3" fill="#2457C5"/><circle cx="32" cy="10" r="1.3" fill="#D55E00"/>',
    pca_scree = '<rect x="9" y="6" width="5" height="18" fill="#2457C5" fill-opacity="0.75"/><rect x="17" y="13" width="5" height="11" fill="#2457C5" fill-opacity="0.75"/><rect x="25" y="18" width="5" height="6" fill="#2457C5" fill-opacity="0.75"/><polyline points="11.5,14 19.5,9 27.5,6" fill="none" stroke="#0F172A" stroke-width="1.2"/>',
    pca_loadings = '<line x1="23" y1="4" x2="23" y2="23" stroke="#0F172A" stroke-width="1"/><rect x="23" y="6" width="12" height="3.5" fill="#2457C5"/><rect x="23" y="11.5" width="8" height="3.5" fill="#2457C5"/><rect x="13" y="17" width="10" height="3.5" fill="#D55E00"/>',
    parallel = '<polyline points="9,19 19,12 29,15 39,7" fill="none" stroke="#2457C5" stroke-width="1.4"/><polyline points="9,10 19,18 29,9 39,17" fill="none" stroke="#D55E00" stroke-width="1.4"/><line x1="19" y1="5" x2="19" y2="23" stroke="#CBD5E1" stroke-width="0.9"/><line x1="29" y1="5" x2="29" y2="23" stroke="#CBD5E1" stroke-width="0.9"/>',
    radar = '<polygon points="23,4 33,10 30,21 16,21 13,10" fill="none" stroke="#CBD5E1" stroke-width="0.9"/><polygon points="23,7 31,12 27,20 19,18 16,11" fill="#2457C5" fill-opacity="0.28" stroke="#2457C5" stroke-width="1.2"/><polygon points="23,9 29,14 25,18 17,20 18,12" fill="#D55E00" fill-opacity="0.24" stroke="#D55E00" stroke-width="1.2"/>',
    volcano = '<line x1="6" y1="13" x2="40" y2="13" stroke="#94A3B8" stroke-width="0.9" stroke-dasharray="2 2"/><circle cx="12" cy="8" r="1.5" fill="#0072B2"/><circle cx="34" cy="7" r="1.5" fill="#D55E00"/><circle cx="22" cy="18" r="1.2" fill="#94A3B8"/><circle cx="25" cy="20" r="1.2" fill="#94A3B8"/><circle cx="20" cy="16" r="1.2" fill="#94A3B8"/>',
    heatmap = '<rect x="10" y="5" width="7" height="6" fill="#2166AC"/><rect x="17" y="5" width="7" height="6" fill="#D1E5F0"/><rect x="24" y="5" width="7" height="6" fill="#B2182B"/><rect x="10" y="11" width="7" height="6" fill="#F4A582"/><rect x="17" y="11" width="7" height="6" fill="#B2182B"/><rect x="24" y="11" width="7" height="6" fill="#2166AC"/><rect x="10" y="17" width="7" height="6" fill="#B2182B"/><rect x="17" y="17" width="7" height="6" fill="#92C5DE"/><rect x="24" y="17" width="7" height="6" fill="#2166AC"/>',
    corr_heatmap = '<rect x="10" y="5" width="6" height="6" fill="#2166AC"/><rect x="10" y="11" width="6" height="6" fill="#92C5DE"/><rect x="16" y="11" width="6" height="6" fill="#2166AC"/><rect x="10" y="17" width="6" height="6" fill="#F4A582"/><rect x="16" y="17" width="6" height="6" fill="#B2182B"/><rect x="22" y="17" width="6" height="6" fill="#2166AC"/>',
    '<rect x="10" y="12" width="6" height="12" fill="#2457C5" fill-opacity="0.7"/><rect x="19" y="7" width="6" height="17" fill="#D55E00" fill-opacity="0.7"/><rect x="28" y="15" width="6" height="9" fill="#009E73" fill-opacity="0.7"/>')
  paste0('<svg viewBox="0 0 44 28" width="44" height="28" aria-hidden="true">', axes, body, '</svg>')
}

# Gallery items (id, label, icon SVG) for a given table type
graph_gallery_meta <- function(type) {
  ch <- GRAPH_TYPES[[type]] %||% GRAPH_TYPES$column
  lapply(seq_along(ch), function(i) {
    id <- unname(ch[i])
    lbl <- GRAPH_GALLERY_LABELS[[id]] %||% names(ch)[i]
    list(id = id, label = lbl, full_label = names(ch)[i], svg = graph_svg_icon(id))
  })
}

# Grouped tables: one panel per level of the first factor, each with its own Y scale (e.g. one panel
# per sex, or per metabolite measured in different units). The panel title replaces the X tick label.
panel_split_ok <- function(tbl, spec) identical(tbl$type, "grouped") && isTRUE(spec$panels) &&
  spec$graph_type %in% c("grouped_dot", "grouped_bar", "grouped_box", "grouped_violin", "interaction")
panel_split <- function(p, tbl, spec) {
  if (!panel_split_ok(tbl, spec) || !inherits(p, "ggplot") || !"A" %in% names(p$data)) return(p)
  p + ggplot2::facet_wrap(ggplot2::vars(.data$A), scales = "free") + ggplot2::labs(x = NULL)
}
# applied after apply_theme(): the panel title replaces the X tick label (the axis is flipped with coord_flip)
panel_split_theme <- function(p, tbl, spec) {
  if (!panel_split_ok(tbl, spec) || !inherits(p, "ggplot")) return(p)
  fl <- flip_ok(spec)
  p + ggplot2::theme(strip.background = ggplot2::element_blank(), strip.text = ggplot2::element_text(face = "bold", size = ggplot2::rel(1)),
                     axis.text.x = if (fl) NULL else ggplot2::element_blank(), axis.ticks.x = if (fl) NULL else ggplot2::element_blank(),
                     axis.text.y = if (fl) ggplot2::element_blank() else NULL, axis.ticks.y = if (fl) ggplot2::element_blank() else NULL)
}

