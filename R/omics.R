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

#' The two groups of a Multivariable table to compare (control first)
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
  main <- data.frame(Variable = colnames(Y), `Mean (first group)` = colMeans(X[grp == g2[1], , drop = FALSE]),
                     `Mean (second group)` = colMeans(X[grp == g2[2], , drop = FALSE]),
                     check.names = FALSE, row.names = NULL)
  names(main)[2:3] <- sprintf("Mean %s", g2)
  fcname <- if (tr == "log2") "log2 fold change" else "Difference"
  main[[fcname]] <- unname(fc)
  if (tr == "log2") main$`Fold change` <- 2^unname(fc)
  main$`p value` <- p; main$`Adjusted p` <- padj; main$Result <- status
  main <- main[order(main$`p value`), , drop = FALSE]; rownames(main) <- NULL
  up <- sum(status == "Up"); down <- sum(status == "Down")
  mname <- if (o$method == "mann_whitney") "Mann-Whitney test" else "Welch's t test"
  aname <- c(BH = "Benjamini-Hochberg false discovery rate", holm = "Holm", bonferroni = "Bonferroni", none = "no adjustment")[[o$adjust]]
  thr <- sprintf("%s ≤ %s and |%s| ≥ %s", if (o$adjust == "none") "p" else "adjusted p", o$q, fcname, o$fc)
  smry <- c(sprintf("%d variables were compared between %s (n = %d) and %s (n = %d) with %s on %s values; p values were adjusted with %s.",
                    ncol(Y), g2[2], n[[2]], g2[1], n[[1]], mname, if (tr == "log2") "log2" else "the original", aname),
            sprintf("%d variable(s) were higher and %d lower in %s (%s).", up, down, g2[2], thr),
            if (up + down) sprintf("Top: %s.", paste(utils::head(main$Variable[main$Result != "Not significant"], 5), collapse = ", ")) else "No variable passed both thresholds.",
            if (min(n) < 4) "With fewer than 4 samples per group, per-variable tests have little power and the variance of each variable is poorly estimated." else NULL,
            "Each row must be an independent sample; repeated measurements of the same sample would inflate n.")
  rep <- sprintf("Each of %d variables was compared between %s (n = %d) and %s (n = %d) using %s on %s data, with p values adjusted by %s. %d variables were higher and %d lower in %s (%s).",
                 ncol(Y), g2[2], n[[2]], g2[1], n[[1]], mname, if (tr == "log2") "log2-transformed" else "untransformed", aname, up, down, g2[2], thr)
  new_result("volcano", main = main, p = suppressWarnings(min(padj, na.rm = TRUE)), summary = smry, report = rep,
             extra = list(groups = g2, transform = tr, fc_name = fcname, method = o$method, adjust = o$adjust, fc = o$fc, q = o$q,
                          n_up = up, n_down = down, posthoc_name = NULL))
}

# Plots --------------------------------------------------------------------------------------
plot_volcano <- function(tbl, spec, result) {
  if (is.null(result) || !identical(result$test, "volcano")) result <- run_volcano(tbl, list())
  e <- result$extra; d <- result$main
  d$x <- d[[e$fc_name]]; d$y <- -log10(d$`p value`)
  d <- d[is.finite(d$x) & is.finite(d$y), ]
  cols <- c(Up = "#D55E00", Down = "#0072B2", `Not significant` = "grey65")
  sig <- d$Result != "Not significant"
  pcut <- if (any(sig)) max(d$`p value`[sig]) else NA
  nlab <- spec$volcano_labels %||% 10
  lab <- utils::head(d[sig, ], nlab)
  p <- ggplot2::ggplot(d, ggplot2::aes(x = x, y = y, colour = Result)) +
    ggplot2::geom_vline(xintercept = c(-1, 1) * e$fc, linetype = "dashed", colour = "grey55", linewidth = 0.4) +
    (if (is.finite(pcut)) ggplot2::geom_hline(yintercept = -log10(pcut), linetype = "dashed", colour = "grey55", linewidth = 0.4)) +
    ggplot2::geom_point(size = spec$point_size, alpha = spec$point_alpha) +
    ggplot2::scale_colour_manual(values = cols, breaks = c("Up", "Down", "Not significant"),
                                 labels = c(sprintf("Higher in %s (%d)", e$groups[2], e$n_up), sprintf("Lower in %s (%d)", e$groups[2], e$n_down), "Not significant")) +
    ggplot2::labs(x = spec$x_title %||% if (e$fc_name == "Difference") sprintf("Difference (%s − %s)", e$groups[2], e$groups[1]) else sprintf("log2 fold change (%s / %s)", e$groups[2], e$groups[1]),
                  y = spec$y_title %||% "−log10(p)", colour = NULL,
                  caption = paste(strwrap(sprintf("Dashed lines: %s = \u00B1%s%s.", e$fc_name, e$fc,
                                    if (is.finite(pcut)) sprintf("; p matching %s \u2264 %s", if (e$adjust == "none") "p" else "adjusted p", e$q) else ""),
                                    width = max(40, round((spec$width %||% 5) * 13))), collapse = "\n"))
  if (nrow(lab)) p <- p + ggplot2::geom_text(data = lab, ggplot2::aes(label = Variable), size = spec$base_size * 0.22, vjust = -0.8,
                                             show.legend = FALSE, check_overlap = TRUE, family = spec$font_family)
  p + ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = 0.15)) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0.03, 0.1))) +
    ggplot2::theme(legend.position = if (spec$legend_pos == "none") "none" else spec$legend_pos)
}

#' Segment coordinates of an hclust dendrogram (leaves at 1..n in hc$order)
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

heatmap_cluster <- function(M, by, distance = "euclidean", linkage = "average") {
  Z <- if (by == "rows") M else t(M)
  dd <- if (distance == "correlation") stats::as.dist(1 - stats::cor(t(Z))) else stats::dist(Z)
  stats::hclust(dd, method = linkage)
}

#' Clustered heatmap: variables as rows, samples as columns, z-scores per variable
plot_heatmap <- function(tbl, spec) {
  s <- multivariable_split(tbl); X <- as.matrix(s$numeric)
  X <- X[, apply(X, 2, stats::sd) > 0, drop = FALSE]
  rownames(X) <- if (!is.null(s$group)) paste(as.character(s$group), stats::ave(seq_len(nrow(X)), s$group, FUN = seq_along)) else sprintf("Sample %d", seq_len(nrow(X)))
  M <- t(X)                                                           # variables x samples
  if (!identical(spec$hm_scale, "none")) M <- t(scale(t(M)))          # z-score per variable
  dist <- spec$hm_dist %||% "euclidean"; link <- spec$hm_link %||% "average"
  cl <- isTRUE(spec$hm_cluster %||% TRUE)
  hr <- if (cl && nrow(M) > 2) heatmap_cluster(M, "rows", dist, link) else NULL
  hc <- if (cl && ncol(M) > 2) heatmap_cluster(M, "cols", dist, link) else NULL
  ro <- if (is.null(hr)) seq_len(nrow(M)) else hr$order
  co <- if (is.null(hc)) seq_len(ncol(M)) else hc$order
  df <- data.frame(var = factor(rep(rownames(M), ncol(M)), levels = rownames(M)[ro]), sample = rep(seq_len(ncol(M)), each = nrow(M)),
                   z = as.vector(M))
  df$x <- match(df$sample, co)
  lim <- max(abs(df$z), na.rm = TRUE)
  pal <- if (identical(spec$hm_palette, "viridis")) ggplot2::scale_fill_viridis_c(name = if (identical(spec$hm_scale, "none")) "Value" else "z-score")
         else ggplot2::scale_fill_gradient2(low = "#2166AC", mid = "white", high = "#B2182B", midpoint = 0, limits = if (identical(spec$hm_scale, "none")) NULL else c(-lim, lim),
                                            name = if (identical(spec$hm_scale, "none")) "Value" else "z-score")
  base <- spec$base_size
  main <- ggplot2::ggplot(df, ggplot2::aes(x = x, y = var, fill = z)) + ggplot2::geom_tile() + pal +
    ggplot2::scale_x_continuous(expand = c(0, 0), breaks = if (ncol(M) <= 40) seq_along(co) else NULL, labels = if (ncol(M) <= 40) colnames(M)[co] else NULL) +
    ggplot2::scale_y_discrete(expand = c(0, 0), position = "right") +
    ggplot2::labs(x = NULL, y = NULL) +
    ggplot2::theme_minimal(base_size = base, base_family = spec$font_family) +
    ggplot2::theme(panel.grid = ggplot2::element_blank(), axis.text.x = ggplot2::element_text(angle = 90, hjust = 1, vjust = 0.5, size = base * 0.6),
                   axis.text.y = ggplot2::element_text(size = base * 0.75), legend.position = "right")
  blank <- ggplot2::theme_void(base_size = base)
  ann <- if (!is.null(s$group)) {
    gd <- data.frame(x = seq_along(co), g = factor(as.character(s$group)[co], levels = levels(s$group)))
    cols <- palette_colors(spec$palette, nlevels(s$group))
    ggplot2::ggplot(gd, ggplot2::aes(x = x, y = 1, fill = g)) + ggplot2::geom_tile() +
      ggplot2::scale_fill_manual(values = stats::setNames(cols, levels(s$group)), name = s$group_name) +
      ggplot2::scale_x_continuous(expand = c(0, 0)) + blank + ggplot2::theme(legend.position = "right")
  }
  top <- if (!is.null(hc)) ggplot2::ggplot(dendro_segments(hc)) + ggplot2::geom_segment(ggplot2::aes(x = x, xend = xend, y = y, yend = yend), linewidth = 0.3) +
    ggplot2::scale_x_continuous(expand = c(0, 0), limits = c(0.5, ncol(M) + 0.5)) + blank
  left <- if (!is.null(hr)) ggplot2::ggplot(dendro_segments(hr)) + ggplot2::geom_segment(ggplot2::aes(x = y, xend = yend, y = x, yend = xend), linewidth = 0.3) +
    ggplot2::scale_x_reverse(expand = c(0, 0)) + ggplot2::scale_y_continuous(expand = c(0, 0), limits = c(0.5, nrow(M) + 0.5)) + blank
  ttl <- if (nzchar(spec$title %||% "")) spec$title else NULL
  design <- c(if (!is.null(top)) "#A", if (!is.null(ann)) "#B", "CD")
  plots <- list(A = top, B = ann, C = left %||% patchwork::plot_spacer(), D = main)
  plots <- plots[c(if (!is.null(top)) "A", if (!is.null(ann)) "B", "C", "D")]
  heights <- c(if (!is.null(top)) 0.18, if (!is.null(ann)) 0.04, 1)
  patchwork::wrap_plots(plots, design = paste(design, collapse = "\n"), widths = c(if (is.null(left)) 0.01 else 0.15, 1), heights = heights, guides = "collect") +
    patchwork::plot_annotation(title = ttl, caption = sprintf("Rows: variables; columns: samples. %s%s",
      if (identical(spec$hm_scale, "none")) "Original values. " else "Colours: z-scores per variable (mean 0, SD 1). ",
      if (cl) sprintf("Clustering: %s distance, %s linkage.", dist, link) else "Not clustered."),
      theme = ggplot2::theme(plot.caption = ggplot2::element_text(size = base * 0.65, colour = "grey40"),
                             plot.title = ggplot2::element_text(face = "bold", hjust = 0.5)))
}

#' Correlation heatmap between variables (lower triangle with values)
plot_corr_heatmap <- function(tbl, spec) {
  X <- as.matrix(multivariable_split(tbl)$numeric); X <- X[, apply(X, 2, stats::sd) > 0, drop = FALSE]
  method <- spec$hm_cor %||% "pearson"
  C <- stats::cor(X, method = method)
  ord <- if (isTRUE(spec$hm_cluster %||% TRUE) && ncol(C) > 2) stats::hclust(stats::as.dist(1 - C), method = spec$hm_link %||% "average")$order else seq_len(ncol(C))
  C <- C[ord, ord]
  df <- expand.grid(a = seq_len(ncol(C)), b = seq_len(ncol(C)))
  df$r <- C[cbind(df$a, df$b)]; df <- df[df$a >= df$b, ]
  df$A <- factor(colnames(C)[df$a], levels = colnames(C)); df$B <- factor(colnames(C)[df$b], levels = rev(colnames(C)))
  p <- ggplot2::ggplot(df, ggplot2::aes(A, B, fill = r)) + ggplot2::geom_tile(colour = "white") +
    ggplot2::scale_fill_gradient2(low = "#2166AC", mid = "white", high = "#B2182B", midpoint = 0, limits = c(-1, 1),
                                  name = if (method == "pearson") "Pearson r" else "Spearman ρ") +
    ggplot2::labs(x = NULL, y = NULL)
  if (ncol(C) <= 15) p <- p + ggplot2::geom_text(ggplot2::aes(label = sprintf("%.2f", r)), size = spec$base_size * 0.2)
  p + ggplot2::theme_minimal(base_size = spec$base_size, base_family = spec$font_family) +
    ggplot2::theme(panel.grid = ggplot2::element_blank(), axis.text.x = ggplot2::element_text(angle = 45, hjust = 1)) +
    ggplot2::coord_fixed()
}

# Example ------------------------------------------------------------------------------------
#' Simulated teaching data: 40 metabolites in 8 control and 8 treated samples; 8 truly change.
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
