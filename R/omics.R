# Many variables at once: volcano plot and heatmaps (Multivariable tables) -------------------
# Volcano analysis: every variable is compared between two groups (Welch's t test, or the
# Mann-Whitney test), the p values are adjusted for testing many variables at once
# (Benjamini & Hochberg 1995 false discovery rate by default), and each variable is plotted
# as fold change (log2) against -log10(p) (Cui & Churchill 2003). Each row of the table must be
# one independent experimental unit (sample, animal, patient).
#
# Heatmap: values standardised per variable (z-scores), rows and columns ordered by
# hierarchical clustering with dendrograms (Eisen et al. 1998), and a bar showing each
# sample's group. Correlation heatmap: Pearson or Spearman correlations between variables.

VOLCANO_DEFAULTS <- list(groups = NULL, transform = "auto", method = "welch", adjust = "BH", fc = 1, q = 0.05)

# The two groups of a Multivariable table to compare (control first)
volcano_groups <- function(tbl, groups = NULL) {
  s <- multivariable_split(tbl)
  if (is.null(s$group)) stop("A volcano plot compares two groups: add a text column with the group of each sample.", call. = FALSE)
  lv <- levels(s$group)
  g <- if (length(groups) == 2 && all(groups %in% lv)) groups else lv[1:2]
  if (length(lv) < 2 || anyNA(g)) stop("A volcano plot needs two groups.", call. = FALSE)
  g
}

run_volcano <- function(tbl, opts = list(), alpha = 0.05) {
  o <- VOLCANO_DEFAULTS                       # options arrive as vol_groups, vol_transform, vol_method, vol_adjust, vol_fc, vol_q
  for (nm in names(o)) { v <- opts[[paste0("vol_", nm)]]; if (!is.null(v) && !(length(v) == 1 && is.na(v))) o[[nm]] <- v }
  s <- multivariable_split(tbl); X <- as.matrix(s$numeric)
  g2 <- volcano_groups(tbl, o$groups)
  keep <- as.character(s$group) %in% g2
  X <- X[keep, , drop = FALSE]; grp <- factor(as.character(s$group)[keep], levels = g2)
  n <- table(grp)
  if (min(n) < 2) stop("Each group needs at least 2 samples.", call. = FALSE)
  pos <- all(X > 0)
  tr <- if (o$transform == "auto") (if (pos) "log2" else "none") else o$transform
  if (tr == "log2" && !pos) stop("log2 fold changes need all values above zero. Choose 'No transform' (differences instead of fold changes).", call. = FALSE)
  Y <- if (tr == "log2") log2(X) else X
  a <- Y[grp == g2[1], , drop = FALSE]; b <- Y[grp == g2[2], , drop = FALSE]
  fc <- colMeans(b) - colMeans(a)
  p <- vapply(seq_len(ncol(Y)), function(j) {
    if (stats::sd(Y[, j]) == 0) return(NA_real_)
    if (o$method == "mann_whitney") suppressWarnings(stats::wilcox.test(b[, j], a[, j])$p.value)
    else tryCatch(stats::t.test(b[, j], a[, j])$p.value, error = function(e) NA_real_) }, 0)
  padj <- stats::p.adjust(p, o$adjust)
  status <- ifelse(is.finite(padj) & padj <= o$q & abs(fc) >= o$fc, ifelse(fc > 0, "Up", "Down"), "Not significant")
  # With log2 values the fold change is a ratio of geometric means, so show geometric means; then
  # Fold change = geometric mean 2 / geometric mean 1 can be checked by hand.
  main <- data.frame(Variable = colnames(Y), `Mean (first group)` = if (tr == "log2") 2^colMeans(a) else colMeans(a),
                     `Mean (second group)` = if (tr == "log2") 2^colMeans(b) else colMeans(b),
                     check.names = FALSE, row.names = NULL)
  names(main)[2:3] <- sprintf(if (tr == "log2") "Geometric mean %s" else "Mean %s", g2)
  fcname <- if (tr == "log2") "log2 fold change" else "Difference"
  main[[fcname]] <- unname(fc)
  if (tr == "log2") main$`Fold change` <- 2^unname(fc)
  main$`p value` <- p; main$`Adjusted p` <- padj; main$Result <- status
  main <- main[order(main$`p value`), , drop = FALSE]; rownames(main) <- NULL
  up <- sum(status == "Up"); down <- sum(status == "Down")
  mname <- if (o$method == "mann_whitney") "Mann-Whitney test" else "Welch's t test"
  aname <- c(BH = "Benjamini-Hochberg false discovery rate", holm = "Holm", bonferroni = "Bonferroni", none = "no adjustment")[[o$adjust]]
  thr <- sprintf("%s \u2264 %s and |%s| \u2265 %s", if (o$adjust == "none") "p" else "adjusted p", o$q, fcname, o$fc)
  smry <- c(sprintf("%d variables were compared between %s (n = %d) and %s (n = %d) with %s on %s values; p values were adjusted with %s.",
                    ncol(Y), g2[2], n[[2]], g2[1], n[[1]], mname, if (tr == "log2") "log2" else "the original", aname),
            sprintf("%d variable(s) were higher and %d lower in %s (%s).", up, down, g2[2], thr),
            if (up + down) sprintf("Top: %s.", paste(utils::head(main$Variable[main$Result != "Not significant"], 5), collapse = ", ")) else "No variable passed both thresholds.",
            if (min(n) < 4) "With fewer than 4 samples per group, per-variable tests have little power and the variance of each variable is poorly estimated."
            else if (min(n) <= 5 && ncol(Y) >= 20) "With small groups (n \u2264 5) and many variables, per-variable t tests have low power compared with empirical Bayes moderated t tests (limma; Smyth 2004)."
            else NULL,
            "Each row must be an independent sample; repeated measurements of the same sample would inflate n.")
  if (length(s$dropped_vars)) smry <- c(smry, sprintf("%d variable%s with missing values %s left out.", length(s$dropped_vars), if (length(s$dropped_vars) == 1) "" else "s", if (length(s$dropped_vars) == 1) "was" else "were"))
  rep <- sprintf("Each of %d variables was compared between %s (n = %d) and %s (n = %d) using %s on %s data, with p values adjusted by %s. %d variables were higher and %d lower in %s (%s).",
                 ncol(Y), g2[2], n[[2]], g2[1], n[[1]], mname, if (tr == "log2") "log2-transformed" else "untransformed", aname, up, down, g2[2], thr)
  new_result("volcano", main = main, p = suppressWarnings(min(padj, na.rm = TRUE)), summary = smry, report = rep,
             extra = list(groups = g2, transform = tr, fc_name = fcname, method = o$method, adjust = o$adjust, fc = o$fc, q = o$q,
                          n_up = up, n_down = down, posthoc_name = NULL))
}

# Feature tables (genes, proteins, metabolites in rows) --------------------------------------------
# Does this look like a feature table: one text ID column with unique values, many more rows
# than numeric (sample) columns? Returns the ID column name or NULL.
features_in_rows <- function(d) {
  d <- as.data.frame(d, check.names = FALSE)
  num <- vapply(d, function(v) { v <- v[!is.na(v) & v != ""]; length(v) > 0 && all(!is.na(suppressWarnings(as.numeric(v)))) }, TRUE)
  ids <- names(d)[!num & vapply(d, function(v) !anyDuplicated(v[!is.na(v)]) && sum(!is.na(v)) >= 0.9 * length(v), TRUE)]
  if (!length(ids) || sum(num) < 2 || nrow(d) < max(30, 3 * sum(num))) return(NULL)
  ids[1]
}

# Sample groups guessed from sample names: a trailing replicate number is removed
# ("Ctrl_1", "Ctrl-2", "Treated rep3" -> "Ctrl", "Ctrl", "Treated"). NULL if nothing is shared.
guess_sample_groups <- function(x) {
  g <- trimws(sub("[ _.-]*(rep(licate)?|r)?[ _.-]*[0-9]+$", "", x, ignore.case = TRUE))
  g[g == ""] <- x[g == ""]
  if (length(unique(g)) == length(x) || length(unique(g)) < 2) NULL else g
}

# Flip a feature table: numeric columns (samples) become rows, the ID column gives the
# variable names. Optional groups label the samples (first column, as Multivariable tables
# expect), with the sample names in a second text column.
transpose_features <- function(d, id_col, groups = NULL) {
  d <- as.data.frame(d, check.names = FALSE)
  num <- setdiff(names(d)[vapply(d, function(v) { v <- v[!is.na(v) & v != ""]; length(v) > 0 && all(!is.na(suppressWarnings(as.numeric(v)))) }, TRUE)], id_col)
  keep <- !is.na(d[[id_col]]) & trimws(as.character(d[[id_col]])) != ""
  M <- t(vapply(num, function(c) suppressWarnings(as.numeric(d[[c]][keep])), numeric(sum(keep))))
  if (sum(keep) == 1) M <- matrix(M, ncol = 1)
  colnames(M) <- make.unique(trimws(as.character(d[[id_col]][keep])), sep = "_")
  out <- as.data.frame(M, check.names = FALSE); rownames(out) <- NULL
  # with groups: Group first (Multivariable tables take the first text column as the groups), sample
  # names second; without groups the sample names are left out, or each sample would be its own group
  if (!is.null(groups) && any(nzchar(groups))) out <- cbind(data.frame(Group = groups, Sample = num, check.names = FALSE), out)
  out
}

# Rows (variables) shown in a heatmap: all if few, otherwise the `top` most variable (SD on
# the log2 scale when every value is positive, as for expression data).
top_variable <- function(X, top) {
  if (is.null(top) || !is.finite(top) || ncol(X) <= top) return(seq_len(ncol(X)))
  sc <- if (all(X > 0, na.rm = TRUE)) log2(X) else X
  utils::head(order(-apply(sc, 2, stats::sd, na.rm = TRUE)), top)
}
HEATMAP_MAX <- 2000                                                    # never more rows than this in a heatmap

# Plots --------------------------------------------------------------------------------------
VOLCANO_COLS <- c(Up = "#D55E00", Down = "#0072B2", `Not significant` = "#A6A6A6")

plot_volcano <- function(tbl, spec, result) {
  if (is.null(result) || !identical(result$test, "volcano")) result <- run_volcano(tbl, list())
  e <- result$extra; d <- result$main
  d$x <- d[[e$fc_name]]; d$y <- -log10(d$`p value`)
  d <- d[is.finite(d$x) & is.finite(d$y), ]
  cols <- VOLCANO_COLS; cu <- spec$colors %||% character()               # colour pickers: Higher / Lower / Not significant
  for (i in seq_along(cols)) if (length(cu) >= i && !is.na(cu[i]) && nzchar(cu[i])) cols[i] <- cu[i]
  sig <- d$Result != "Not significant"
  pcut <- if (any(sig)) max(d$`p value`[sig]) else NA
  nlab <- spec$volcano_labels %||% 10
  named <- trimws(strsplit(spec$vol_label_vars %||% "", "[,;\n]")[[1]]); named <- named[nzchar(named)]
  lab <- rbind(utils::head(d[sig, ], nlab), d[tolower(d$Variable) %in% tolower(named), ])
  lab <- lab[!duplicated(lab$Variable), , drop = FALSE]
  lines <- isTRUE(spec$vol_lines %||% TRUE)
  p <- ggplot2::ggplot(d, ggplot2::aes(x = x, y = y, colour = Result)) +
    (if (lines) ggplot2::geom_vline(xintercept = c(-1, 1) * e$fc, linetype = "dashed", colour = "grey55", linewidth = spec$line_width * 0.6)) +
    (if (lines && is.finite(pcut)) ggplot2::geom_hline(yintercept = -log10(pcut), linetype = "dashed", colour = "grey55", linewidth = spec$line_width * 0.6)) +
    ggplot2::geom_point(size = spec$point_size, alpha = spec$point_alpha, shape = spec$point_shape %||% 16) +
    ggplot2::scale_colour_manual(values = cols, breaks = c("Up", "Down", "Not significant"),
                                 labels = c(sprintf("Higher in %s (%d)", e$groups[2], e$n_up), sprintf("Lower in %s (%d)", e$groups[2], e$n_down), "Not significant")) +
    ggplot2::labs(x = spec$x_title %||% if (e$fc_name == "Difference") sprintf("Difference (%s \u2212 %s)", e$groups[2], e$groups[1]) else sprintf("log2 fold change (%s / %s)", e$groups[2], e$groups[1]),
                  y = spec$y_title %||% "\u2212log10(p)", colour = NULL,
                  caption = if (lines) paste(strwrap(sprintf("Dashed lines: %s = \u00b1%s%s.", e$fc_name, e$fc,
                                    if (is.finite(pcut)) sprintf("; p matching %s \u2264 %s", if (e$adjust == "none") "p" else "adjusted p", e$q) else ""),
                                    width = max(40, round((spec$width %||% 5) * 13))), collapse = "\n"))
  if (nrow(lab)) {
    tsize <- spec$base_size * 0.22 * (spec$vol_label_size %||% 1)
    lab$lc <- ifelse(lab$Result == "Not significant", "#404040", cols[as.character(lab$Result)])     # named non-significant labels stay readable
    p <- p + text_labels(lab, ggplot2::aes(x, y, label = Variable), spec, size = tsize,
                         colour = lab$lc, box = isTRUE(spec$vol_label_box))
  }
  ylim <- c(spec$y_min %||% NA, spec$y_max %||% NA)
  xlim <- c(spec$x_min %||% NA_real_, spec$x_max %||% NA_real_)
  if (all(is.na(xlim))) xlim <- NULL
  p + ggplot2::scale_x_continuous(limits = xlim, oob = scales::oob_keep, expand = ggplot2::expansion(mult = 0.15)) +
    ggplot2::scale_y_continuous(limits = if (all(is.na(ylim))) NULL else ylim, oob = scales::oob_keep,
                                labels = y_label_fun(spec$y_num_fmt), expand = ggplot2::expansion(mult = c(0.03, 0.1))) +
    ggplot2::guides(colour = ggplot2::guide_legend(override.aes = list(size = 3, alpha = 1)))
}

# Segment coordinates of an hclust dendrogram (leaves at 1..n in hc$order)
dendro_segments <- function(hc) {
  n <- length(hc$order); pos <- numeric(n); pos[hc$order] <- seq_len(n)
  nx <- numeric(n - 1); segs <- vector("list", n - 1)
  for (i in seq_len(n - 1)) {
    ch <- hc$merge[i, ]
    xy <- vapply(ch, function(j) if (j < 0) c(pos[-j], 0) else c(nx[j], hc$height[j]), numeric(2))
    h <- hc$height[i]; nx[i] <- mean(xy[1, ])
    segs[[i]] <- data.frame(x = c(xy[1, 1], xy[1, 2], xy[1, 1]), xend = c(xy[1, 1], xy[1, 2], xy[1, 2]),
                            y = c(xy[2, 1], xy[2, 2], h), yend = c(h, h, h))
  }
  do.call(rbind, segs)
}

# Order of the samples (columns) of a heatmap. mode: "cluster" (all samples together), "group_cluster"
# (samples grouped by their group, clustered within each group), "group" (grouped, table order
# within each group) or "none" (table order). Returns list(order, hc = dendrogram for "cluster",
# breaks = positions between groups for separator lines).
# Sample-order mode from the spec (hm_col_order), falling back to the older hm_cols_cluster switch
heatmap_col_mode <- function(spec, has_group = TRUE) {
  m <- spec$hm_col_order %||% if (isTRUE(spec$hm_cols_cluster %||% TRUE)) "cluster" else "none"
  if (!has_group && m %in% c("group", "group_cluster")) m <- if (m == "group_cluster") "cluster" else "none"
  m
}
heatmap_col_order <- function(M, group = NULL, mode = "cluster", distance = "euclidean", linkage = "average") {
  n <- ncol(M)
  if (mode %in% c("group_cluster", "group") && !is.null(group)) {
    g <- factor(group); ord <- integer()
    for (lv in levels(g)) { idx <- which(g == lv)
      if (mode == "group_cluster" && length(idx) > 2) idx <- idx[heatmap_cluster(M[, idx, drop = FALSE], "cols", distance, linkage)$order]
      ord <- c(ord, idx) }
    sizes <- as.integer(table(g)); br <- cumsum(sizes)[-length(sizes)] + 0.5
    return(list(order = ord, hc = NULL, breaks = br[sizes[-length(sizes)] > 0]))
  }
  if (mode %in% c("cluster", "group_cluster") && n > 2) { hc <- heatmap_cluster(M, "cols", distance, linkage); return(list(order = hc$order, hc = hc, breaks = numeric())) }
  list(order = seq_len(n), hc = NULL, breaks = numeric())
}

heatmap_cluster <- function(M, by, distance = "euclidean", linkage = "average") {
  Z <- if (by == "rows") M else t(M)
  dd <- if (distance == "correlation") stats::as.dist(1 - stats::cor(t(Z))) else stats::dist(Z)
  stats::hclust(dd, method = linkage)
}

# Colour scale shared by both heatmaps: blue-white-red (user colours) or viridis; limits
# symmetric around 0 for z-scores and correlations, optionally capped at +/- zlim
heatmap_fill <- function(spec, name, lim, diverging = TRUE) {
  if (identical(spec$hm_palette, "viridis")) return(ggplot2::scale_fill_viridis_c(name = name, limits = lim, oob = scales::squish))
  if (!diverging) return(ggplot2::scale_fill_gradient(low = spec$hm_mid %||% "#FFFFFF", high = spec$hm_high %||% "#B2182B", name = name))
  ggplot2::scale_fill_gradient2(low = spec$hm_low %||% "#2166AC", mid = spec$hm_mid %||% "#FFFFFF", high = spec$hm_high %||% "#B2182B",
                                midpoint = 0, limits = lim, oob = scales::squish, name = name)
}

# Rows needed for a legend above or below a figure: the items' estimated width (text at the
# legend size, about 0.55 em per character, plus key and gaps) against the figure width.
legend_rows <- function(labels, spec, reserve = 0) {
  if (!(spec$legend_pos %||% "") %in% c("top", "bottom")) return(NULL)
  pt <- (spec$base_size %||% 14) * 0.8 * (spec$legend_text_scale %||% 1)
  w <- (nchar(labels) * 0.55 * pt + 2.2 * pt) / 72                                      # inches per item
  avail <- max(1, (spec$width %||% 5) * 0.9 - reserve); rows <- 1
  while (rows < length(labels) && max(tapply(w, ceiling(seq_along(w) / ceiling(length(w) / rows)), sum)) > avail) rows <- rows + 1
  rows
}

# Clustered heatmap: variables as rows, samples as columns, z-scores per variable
plot_heatmap <- function(tbl, spec) {
  s <- multivariable_split(tbl); X <- as.matrix(s$numeric)
  X <- X[, apply(X, 2, stats::sd) > 0, drop = FALSE]
  n_all <- ncol(X); top <- min(spec$hm_top %||% 50, HEATMAP_MAX); X <- X[, top_variable(X, top), drop = FALSE]
  if (ncol(X) > 100 && is.null(spec$hm_row_labels_set)) spec$hm_row_labels <- FALSE        # too many names to read
  rownames(X) <- if (!is.null(s$group)) paste(as.character(s$group), stats::ave(seq_len(nrow(X)), s$group, FUN = seq_along)) else sprintf("Sample %d", seq_len(nrow(X)))
  M <- t(X)                                                           # variables x samples
  z <- !identical(spec$hm_scale, "none")
  if (z) M <- t(scale(t(M)))                                          # z-score per variable
  dist <- spec$hm_dist %||% "euclidean"; link <- spec$hm_link %||% "average"
  cr <- isTRUE(spec$hm_rows_cluster %||% TRUE)
  col_mode <- heatmap_col_mode(spec, has_group = !is.null(s$group)); cc <- col_mode %in% c("cluster", "group_cluster")
  hr <- if (cr && nrow(M) > 2) heatmap_cluster(M, "rows", dist, link) else NULL
  cord <- heatmap_col_order(M, s$group, col_mode, dist, link)
  hc <- cord$hc
  ro <- if (is.null(hr)) rev(seq_len(nrow(M))) else hr$order
  co <- cord$order
  df <- data.frame(var = factor(rep(rownames(M), ncol(M)), levels = rownames(M)[ro]), sample = rep(seq_len(ncol(M)), each = nrow(M)),
                   z = as.vector(M))
  df$x <- match(df$sample, co)
  zl <- spec$hm_zlim %||% 0
  lim <- if (!z) NULL else if (zl > 0) c(-zl, zl) else c(-1, 1) * max(abs(df$z), na.rm = TRUE)
  base <- spec$base_size
  bold <- if (isTRUE(spec$bold_axis_text)) "bold" else "plain"
  lw <- spec$line_width %||% 0.7
  main <- ggplot2::ggplot(df, ggplot2::aes(x = x, y = var, fill = z)) +
    (if (isTRUE(spec$hm_borders)) ggplot2::geom_tile(colour = "white", linewidth = 0.3) else ggplot2::geom_tile()) +
    (if (length(cord$breaks)) ggplot2::geom_vline(xintercept = cord$breaks, colour = "white", linewidth = 1.6) else NULL) +
    heatmap_fill(spec, if (z) "z-score" else "Value", lim, diverging = z) +
    ggplot2::scale_x_continuous(expand = c(0, 0), breaks = if (isTRUE(spec$hm_col_labels %||% TRUE) && ncol(M) <= 60) seq_along(co) else NULL,
                                labels = if (isTRUE(spec$hm_col_labels %||% TRUE) && ncol(M) <= 60) colnames(M)[co] else NULL) +
    ggplot2::scale_y_discrete(expand = c(0, 0), position = "right", labels = if (isTRUE(spec$hm_row_labels %||% TRUE)) ggplot2::waiver() else NULL) +
    ggplot2::labs(x = spec$x_title, y = spec$y_title) +
    ggplot2::theme_minimal(base_size = base, base_family = spec$font_family) +
    ggplot2::theme(panel.grid = ggplot2::element_blank(),
                   axis.text.x = ggplot2::element_text(angle = 90, hjust = 1, vjust = 0.5, size = base * 0.6 * (spec$hm_col_size %||% 1), colour = "black", face = bold),
                   axis.text.y = ggplot2::element_text(size = base * 0.75 * (spec$hm_row_size %||% 1), colour = "black", face = bold),
                   axis.text.y.right = ggplot2::element_text(hjust = c(left = 0, center = 0.5, right = 1)[[spec$hm_label_align %||% "left"]],
                                                             margin = ggplot2::margin(l = 4)),
                   axis.title = ggplot2::element_text(size = base * (spec$axis_title_scale %||% 1), face = if (isTRUE(spec$bold_titles %||% TRUE)) "bold" else "plain"),
                   legend.position = if (identical(spec$legend_pos, "none")) "none" else "right")
  blank <- ggplot2::theme_void(base_size = base, base_family = spec$font_family)
  side_by_side <- identical(spec$legend_box, "horizontal")
  g_rows <- if (!is.null(s$group)) legend_rows(levels(s$group), spec, reserve = if (side_by_side) 2.2 else 0)
  ann <- if (!is.null(s$group)) {
    gd <- data.frame(x = seq_along(co), g = factor(as.character(s$group)[co], levels = levels(s$group)))
    ggplot2::ggplot(gd, ggplot2::aes(x = x, y = 1, fill = g)) + ggplot2::geom_tile() +
      ggplot2::scale_fill_manual(values = group_cols(spec, levels(s$group)), name = s$group_name,
                                 guide = ggplot2::guide_legend(nrow = g_rows, byrow = TRUE)) +
      ggplot2::scale_x_continuous(expand = c(0, 0)) + blank + ggplot2::theme(legend.position = if (identical(spec$legend_pos, "none")) "none" else "right")
  }
  top <- if (!is.null(hc)) ggplot2::ggplot(dendro_segments(hc)) + ggplot2::geom_segment(ggplot2::aes(x = x, xend = xend, y = y, yend = yend), linewidth = lw * 0.45) +
    ggplot2::scale_x_continuous(expand = c(0, 0), limits = c(0.5, ncol(M) + 0.5)) + blank
  left <- if (!is.null(hr)) ggplot2::ggplot(dendro_segments(hr)) + ggplot2::geom_segment(ggplot2::aes(x = y, xend = yend, y = x, yend = xend), linewidth = lw * 0.45) +
    ggplot2::scale_x_reverse(expand = c(0, 0)) + ggplot2::scale_y_continuous(expand = c(0, 0), limits = c(0.5, nrow(M) + 0.5)) + blank
  ttl <- if (nzchar(spec$title %||% "")) spec$title else NULL
  design <- c(if (!is.null(top)) "#A", if (!is.null(ann)) "#B", "CD")
  plots <- list(A = top, B = ann, C = left %||% patchwork::plot_spacer(), D = main)
  plots <- plots[c(if (!is.null(top)) "A", if (!is.null(ann)) "B", "C", "D")]
  heights <- c(if (!is.null(top)) 0.18, if (!is.null(ann)) 0.04, 1)
  # legends above / below: their own row across the full width (centred on the figure, not the heatmap)
  if ((spec$legend_pos %||% "") %in% c("top", "bottom")) {
    lh <- (spec$base_size %||% 14) * 0.8 * (spec$legend_text_scale %||% 1) * 1.8 / 72          # one legend line, inches
    h_grp <- if (is.null(s$group)) 0 else (1 + g_rows) * lh; h_bar <- 2 * lh + 0.3
    gh <- if (side_by_side) max(h_grp, h_bar) + 0.1 else h_grp + h_bar + 0.15
    heights <- grid::unit(heights, "null")
    if (spec$legend_pos == "bottom") { design <- c(design, "GG"); heights <- grid::unit.c(heights, grid::unit(gh, "in")) }
    else { design <- c("GG", design); heights <- grid::unit.c(grid::unit(gh, "in"), heights) }
    plots$G <- patchwork::guide_area()
  }
  # collected legends: outside the heatmap only (inside positions would cover cells)
  lt <- legend_theme(utils::modifyList(spec, list(legend_pos = if (identical(spec$legend_pos, "none")) "none" else if (spec$legend_pos %in% c("left", "top", "bottom")) spec$legend_pos else "right",
                                                  legend_box = if ((spec$legend_box %||% "auto") == "auto" && spec$legend_pos %in% c("top", "bottom")) "vertical" else spec$legend_box %||% "auto"))) +
    (if ((spec$legend_pos %||% "") %in% c("top", "bottom")) ggplot2::theme(legend.title.position = "top") else NULL)
  sel_txt <- if (ncol(X) < n_all) sprintf("The %d most variable of %d variables%s. ", ncol(X), n_all, if (all(as.matrix(s$numeric) > 0)) " (SD of log2 values)" else "") else ""
  cl_txt <- paste(if (col_mode %in% c("group", "group_cluster")) sprintf("Samples grouped by %s%s. ", s$group_name %||% "group", if (col_mode == "group_cluster") ", clustered within each group" else "") else "",
                  if (cr || cc) sprintf("Clustering (%s): %s distance, %s linkage.", paste(c(if (cr) "variables", if (cc) (if (col_mode == "group_cluster") "samples within groups" else "samples")), collapse = " and "), dist, link) else "Not clustered.")
  patchwork::wrap_plots(plots, design = paste(design, collapse = "\n"), widths = c(if (is.null(left)) 0.01 else 0.15, 1), heights = heights, guides = "collect") +
    patchwork::plot_annotation(title = ttl, caption = paste(strwrap(sprintf("Rows: variables; columns: samples. %s%s%s%s", sel_txt,
      if (z) "Colours: z-scores per variable (mean 0, SD 1). " else "Original values. ",
      if (z && zl > 0) sprintf("Colour scale capped at \u00b1%s. ", zl) else "", cl_txt), width = max(40, round((spec$width %||% 5) * 15))), collapse = "\n"),
      theme = ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", hjust = 0.5, family = spec$font_family)) + caption_theme(spec) + lt) & lt
}

# Correlation heatmap between variables (lower triangle or full matrix, optional values)
plot_corr_heatmap <- function(tbl, spec) {
  X <- as.matrix(multivariable_split(tbl)$numeric); X <- X[, apply(X, 2, stats::sd) > 0, drop = FALSE]
  n_all <- ncol(X); X <- X[, top_variable(X, min(spec$hm_top %||% 50, 200)), drop = FALSE]
  method <- spec$hm_cor %||% "pearson"
  C <- stats::cor(X, method = method)
  ord <- if (isTRUE(spec$hm_cluster %||% TRUE) && ncol(C) > 2) stats::hclust(stats::as.dist(1 - C), method = spec$hm_link %||% "average")$order else seq_len(ncol(C))
  C <- C[ord, ord]
  df <- expand.grid(a = seq_len(ncol(C)), b = seq_len(ncol(C)))
  df$r <- C[cbind(df$a, df$b)]
  if (!identical(spec$hm_triangle, "full")) df <- df[df$a >= df$b, ]
  df$A <- factor(colnames(C)[df$a], levels = colnames(C)); df$B <- factor(colnames(C)[df$b], levels = rev(colnames(C)))
  bold <- if (isTRUE(spec$bold_axis_text)) "bold" else "plain"
  p <- ggplot2::ggplot(df, ggplot2::aes(A, B, fill = r)) +
    (if (isTRUE(spec$hm_borders %||% TRUE)) ggplot2::geom_tile(colour = "white") else ggplot2::geom_tile()) +
    heatmap_fill(spec, if (method == "pearson") "Pearson r" else "Spearman \u03c1", c(-1, 1)) +
    ggplot2::labs(x = spec$x_title, y = spec$y_title, title = if (nzchar(spec$title %||% "")) spec$title else NULL,
                  caption = if (ncol(X) < n_all) sprintf("The %d most variable of %d variables.", ncol(X), n_all))
  if (isTRUE(spec$hm_values %||% TRUE) && ncol(C) <= 25)
    p <- p + ggplot2::geom_text(ggplot2::aes(label = sprintf("%.2f", r), colour = abs(r) > 0.6), size = spec$base_size * 0.2 * (spec$hm_value_size %||% 1),
                                family = spec$font_family, show.legend = FALSE) +
      ggplot2::scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = "black"), guide = "none")
  p + ggplot2::theme_minimal(base_size = spec$base_size, base_family = spec$font_family) +
    ggplot2::theme(panel.grid = ggplot2::element_blank(),
                   axis.text.x = ggplot2::element_text(angle = 45, hjust = 1, colour = "black", face = bold, size = spec$base_size * 0.8 * (spec$hm_col_size %||% 1)),
                   axis.text.y = ggplot2::element_text(colour = "black", face = bold, size = spec$base_size * 0.8 * (spec$hm_row_size %||% 1)),
                   plot.title = ggplot2::element_text(face = "bold", hjust = 0.5)) +
    legend_theme(spec) + caption_theme(spec) + ggplot2::coord_fixed()
}

# Example ------------------------------------------------------------------------------------
# Simulated teaching data: 40 metabolites in 8 control and 8 treated samples; 8 truly change.
omics_example <- function() {
  old <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()) else NULL
  on.exit(if (!is.null(old)) assign(".Random.seed", old, envir = globalenv()))
  set.seed(40)
  k <- 40; n <- 8
  nm <- c("Alanine", "Arginine", "Asparagine", "Aspartate", "Betaine", "Carnitine", "Choline", "Citrate", "Creatine", "Creatinine",
          "Cystine", "Fumarate", "Glucose", "Glutamate", "Glutamine", "Glycerol", "Glycine", "Histidine", "Hypoxanthine", "Inosine",
          "Isoleucine", "Lactate", "Leucine", "Lysine", "Malate", "Methionine", "Myo-inositol", "Ornithine", "Phenylalanine", "Proline",
          "Pyruvate", "Serine", "Succinate", "Taurine", "Threonine", "Tryptophan", "Tyrosine", "Uracil", "Urate", "Valine")
  base <- stats::runif(k, 3, 9); eff <- numeric(k)
  eff[match(c("Lactate", "Succinate", "Pyruvate", "Hypoxanthine"), nm)] <- c(1.6, 1.3, 1.1, 1.9)
  eff[match(c("Glutamine", "Citrate", "Carnitine", "Taurine"), nm)] <- c(-1.4, -1.2, -1.0, -1.5)
  grp <- rep(c("Control", "Treated"), each = n)
  X <- sapply(seq_len(k), function(j) round(2^(base[j] + eff[j] * (grp == "Treated") + stats::rnorm(2 * n, 0, 0.45)), 2))
  stats::setNames(data.frame(grp, X, check.names = FALSE), c("Group", nm))
}
