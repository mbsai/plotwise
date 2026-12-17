# Additional publication plots & Start-page Visual Plot Gallery ------------------------
# Implemented exclusively with base R + ggplot2 (>= 3.5) + existing Plotwise imports.
# Zero additional CRAN packages required.

# Deterministic horizontal beeswarm packing offsets within each group
pw_beeswarm_offsets <- function(y, width = 0.28, nbins = 28L, log_y = FALSE) {
  n <- length(y)
  if (n <= 1L) return(numeric(n))
  val <- as.numeric(y)
  if (isTRUE(log_y)) val <- ifelse(is.finite(val) & val > 0, log10(val), NA_real_)
  fin <- which(is.finite(val))
  if (length(fin) <= 1L) return(numeric(n))
  rng <- range(val[fin])
  sp <- diff(rng)
  if (!is.finite(sp) || sp <= 0) {
    rk <- seq_along(fin) - 1L
    alt <- ifelse(rk == 0L, 0, ifelse(rk %% 2L == 1L, (rk + 1L) / 2L, -rk / 2L))
    step <- width / max(1, max(abs(alt)))
    out <- numeric(n); out[fin] <- alt * step
    return(out)
  }
  nb <- max(6L, min(as.integer(nbins), max(8L, round(sqrt(length(fin)) * 4))))
  brks <- seq(rng[1] - sp * 1e-6, rng[2] + sp * 1e-6, length.out = nb + 1L)
  bins <- findInterval(val[fin], brks, rightmost.closed = TRUE)
  pos <- numeric(length(fin))
  max_half <- 0
  for (b in unique(bins)) {
    idx <- which(bins == b)
    m <- length(idx)
    if (m > 1L) {
      rk <- seq_len(m) - 1L
      alt <- ifelse(rk == 0L, 0, ifelse(rk %% 2L == 1L, (rk + 1L) / 2L, -rk / 2L))
      max_half <- max(max_half, max(abs(alt)))
      pos[idx] <- alt
    }
  }
  step <- if (max_half > 0) min(width / max_half, width * 0.28) else 0
  out <- numeric(n)
  out[fin] <- pos * step
  out
}

# Ridgeline (joy) stacked kernel density plot across groups
plot_ridgeline <- function(tbl, spec, result = NULL) {
  long <- column_long(tbl)
  lv <- levels(long$group)
  cols <- group_cols(spec, lv)
  ng <- length(lv)
  overlap <- spec$ridge_overlap %||% 1.4
  if (!is.finite(overlap) || overlap <= 0) overlap <- 1.4
  xlog <- isTRUE(spec$x_log)
  overlay <- isTRUE(spec$ridge_overlay)

  dens_list <- lapply(seq_along(lv), function(i) {
    vals <- long$value[long$group == lv[i]]
    vals <- vals[is.finite(vals)]
    if (xlog) vals <- vals[vals > 0]
    if (!length(vals)) return(NULL)
    if (length(vals) < 2L || stats::sd(vals) == 0) {
      w <- max(abs(vals[1]) * 0.05, 0.25)
      xs <- seq(vals[1] - w, vals[1] + w, length.out = 40L)
      ys <- stats::dnorm(xs, mean = vals[1], sd = w / 3)
      return(list(x = xs, y = ys, med = vals[1]))
    }
    if (xlog) {
      d0 <- stats::density(log10(vals))
      list(x = 10^d0$x, y = d0$y, med = stats::median(vals))
    } else {
      d0 <- stats::density(vals)
      list(x = d0$x, y = d0$y, med = stats::median(vals))
    }
  })

  max_d <- max(unlist(lapply(dens_list, function(d) if (is.null(d)) 0 else max(d$y, na.rm = TRUE))), na.rm = TRUE)
  if (!is.finite(max_d) || max_d <= 0) max_d <- 1

  poly_dfs <- vector("list", ng)
  med_dfs <- vector("list", ng)
  pts_dfs <- vector("list", ng)

  for (i in seq_len(ng)) {
    y0 <- if (overlay) 0 else ng - i + 1             # overlay: every curve stands on the same baseline, in density units
    d <- dens_list[[i]]
    if (is.null(d)) next
    h_scaled <- if (overlay) d$y else (d$y / max_d) * (0.68 * overlap)
    xx <- c(d$x[1], d$x, d$x[length(d$x)])
    yy <- c(y0, y0 + h_scaled, y0)
    poly_dfs[[i]] <- data.frame(
      x = xx, y = yy,
      group = factor(lv[i], levels = lv),
      draw_grp = factor(sprintf("%03d_%s", i, lv[i])),
      stringsAsFactors = FALSE
    )
    h_med <- stats::approx(d$x, h_scaled, xout = d$med, rule = 2)$y
    med_dfs[[i]] <- data.frame(
      x = d$med, y = y0, yend = y0 + h_med,
      group = factor(lv[i], levels = lv),
      stringsAsFactors = FALSE
    )
    if (isTRUE(spec$show_points)) {
      vals <- long$value[long$group == lv[i]]; vals <- vals[is.finite(vals)]
      if (xlog) vals <- vals[vals > 0]
      if (length(vals)) {
        jit <- if (length(vals) > 1L) seq(-0.04, 0.04, length.out = length(vals)) else 0
        pts_dfs[[i]] <- data.frame(
          x = vals, y = if (overlay) -0.03 * max_d + jit * max_d else y0 - 0.08 + jit,
          group = factor(lv[i], levels = lv),
          stringsAsFactors = FALSE
        )
      }
    }
  }

  poly_df <- do.call(rbind, Filter(Negate(is.null), poly_dfs))
  med_df <- do.call(rbind, Filter(Negate(is.null), med_dfs))
  pts_df <- do.call(rbind, Filter(Negate(is.null), pts_dfs))
  if (is.null(poly_df) || !nrow(poly_df)) stop("Need finite values to draw a ridgeline plot.", call. = FALSE)
  poly_df$draw_grp <- factor(poly_df$draw_grp, levels = unique(poly_df$draw_grp))

  p <- ggplot2::ggplot(poly_df, ggplot2::aes(x = x, y = y, group = draw_grp, fill = group, colour = group)) +
    outlined(ggplot2::geom_polygon, spec, alpha = max(0.25, fill_alpha(spec, outline = 0)), linewidth = spec$line_width)
  if (isTRUE(spec$ridge_median %||% TRUE) && !is.null(med_df) && nrow(med_df)) {
    p <- p + ggplot2::geom_segment(
      data = med_df,
      ggplot2::aes(x = x, xend = x, y = y, yend = yend),
      inherit.aes = FALSE, colour = "#0F172A", linewidth = (spec$line_width %||% 0.7) * 1.15
    )
  }
  if (isTRUE(spec$show_points) && !is.null(pts_df) && nrow(pts_df)) {
    p <- p + ggplot2::geom_point(
      data = pts_df,
      ggplot2::aes(x = x, y = y, colour = group),
      inherit.aes = FALSE, size = max(0.8, (spec$point_size %||% 2.5) * 0.7),
      alpha = spec$point_alpha, shape = spec$point_shape
    )
  }

  y_top <- ng + max(0.75, 0.72 * overlap)
  y_scale <- if (overlay) ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.05)))
             else ggplot2::scale_y_continuous(breaks = seq_len(ng), labels = rev(lv), limits = c(0.65, y_top),
                                              expand = ggplot2::expansion(mult = c(0, 0.02)))
  p <- p + colour_fill_scales(spec, lv, cols, fill = TRUE) + y_scale +
    ggplot2::labs(
      x = spec$x_title %||% "Value",
      y = spec$y_title %||% if (overlay) "Density" else "",
      colour = NULL, fill = NULL,
      caption = if (isTRUE(spec$ridge_median %||% TRUE)) "Kernel density estimates with group medians." else "Kernel density estimates per group."
    )
  x_scale(p, spec)
}

# Beeswarm plot (non-overlapping packed points + centre and error bar)
plot_beeswarm <- function(tbl, spec, result = NULL) {
  long <- column_long(tbl)
  lv <- levels(long$group)
  cols <- group_cols(spec, lv)
  sm <- do.call(rbind, lapply(lv, function(g) {
    b <- err_bounds(long$value[long$group == g], spec$center, spec$error)
    data.frame(group = g, center = b[["center"]], lo = b[["lo"]], hi = b[["hi"]], stringsAsFactors = FALSE)
  }))
  sm$group <- factor(sm$group, levels = lv)
  sm$gx <- as.numeric(sm$group)

  sw_width <- max(0.16, min(0.40, (spec$jitter %||% 0.12) * 2.4))
  long$x_pos <- as.numeric(long$group)
  for (g in lv) {
    idx <- which(long$group == g)
    long$x_pos[idx] <- match(g, lv) + pw_beeswarm_offsets(long$value[idx], width = sw_width, log_y = isTRUE(spec$y_log))
  }

  p <- ggplot2::ggplot(long, ggplot2::aes(x = x_pos, y = value))
  if (isTRUE(spec$show_points %||% TRUE)) {
    p <- p + ggplot2::geom_point(
      ggplot2::aes(colour = group), fill = NA,
      size = spec$point_size, alpha = spec$point_alpha,
      shape = spec$point_shape, stroke = spec$point_stroke %||% 0.6
    )
  }
  show_err <- !identical(spec$error, "none")
  if (show_err) {
    p <- p + ggplot2::geom_errorbar(
      data = sm, inherit.aes = FALSE,
      ggplot2::aes(x = gx, ymin = lo, ymax = hi),
      width = spec$err_width, linewidth = spec$line_width, colour = "#0F172A"
    )
  }
  p <- p + ggplot2::geom_errorbar(
    data = sm, inherit.aes = FALSE,
    ggplot2::aes(x = gx, ymin = center, ymax = center),
    width = spec$err_width * 2, linewidth = spec$line_width * 1.45, colour = "#0F172A"
  ) +
    colour_fill_scales(spec, lv, cols, fill = FALSE) +
    ggplot2::scale_x_continuous(breaks = seq_along(lv), labels = lv, expand = ggplot2::expansion(add = c(0.55, 0.55)))

  ytop <- max(c(long$value, sm$hi), na.rm = TRUE)
  ybot <- min(c(long$value, sm$lo), na.rm = TRUE)
  if (isTRUE(spec$sig_show) && !is.null(result) && !is.null(result$posthoc)) {
    p <- add_brackets(p, result$posthoc, lv, ytop, ybot, spec)
  }
  p <- p + ggplot2::labs(
    x = spec$x_title %||% "",
    y = spec$y_title %||% "Value",
    colour = NULL, fill = NULL,
    caption = if (show_err) (if (spec$center == "median") "Median with interquartile range" else ERROR_LABELS[[spec$error]]) else NULL
  )
  y_scale(p, spec)
}

# Lollipop plot (baseline stem + prominent endpoint + optional error bar / value labels)
plot_lollipop <- function(tbl, spec, result = NULL) {
  long <- column_long(tbl)
  lv <- levels(long$group)
  cols <- group_cols(spec, lv)
  sm <- do.call(rbind, lapply(lv, function(g) {
    b <- err_bounds(long$value[long$group == g], spec$center, spec$error)
    data.frame(group = g, center = b[["center"]], lo = b[["lo"]], hi = b[["hi"]], stringsAsFactors = FALSE)
  }))
  sm$group <- factor(sm$group, levels = lv)
  show_err <- !identical(spec$error, "none")

  base_y <- if (isTRUE(spec$y_log)) {
    min(c(long$value[long$value > 0], sm$lo[sm$lo > 0], sm$center[sm$center > 0]), na.rm = TRUE) * 0.9
  } else if (isTRUE(spec$y_from_zero)) {
    0
  } else {
    min(c(sm$lo, sm$center), na.rm = TRUE)
  }
  if (!is.finite(base_y)) base_y <- 0
  sm$base_y <- base_y

  p <- ggplot2::ggplot(sm, ggplot2::aes(x = group, y = center))
  if (isTRUE(spec$show_points)) {
    p <- p + ggplot2::geom_point(
      data = long, ggplot2::aes(x = group, y = value, colour = group),
      position = ggplot2::position_jitter(width = spec$jitter, height = 0, seed = 1),
      size = max(1, spec$point_size * 0.72), alpha = min(0.45, spec$point_alpha * 0.6),
      shape = spec$point_shape, inherit.aes = FALSE
    )
  }
  p <- p + ggplot2::geom_segment(
    ggplot2::aes(x = group, xend = group, y = base_y, yend = center, colour = group),
    linewidth = (spec$line_width %||% 0.7) * 1.6, show.legend = FALSE
  )
  if (show_err) {
    p <- p + ggplot2::geom_errorbar(
      ggplot2::aes(ymin = lo, ymax = hi),
      width = spec$err_width * 0.85, linewidth = spec$line_width, colour = "#0F172A"
    )
  }
  out_col <- outline_arg(spec)$colour %||% "#0F172A"
  p <- p + ggplot2::geom_point(
    ggplot2::aes(fill = group, colour = group),
    shape = 21, size = max(3.2, (spec$point_size %||% 2.5) * 1.85),
    stroke = max(0.8, spec$line_width), colour = out_col
  )
  if (isTRUE(spec$show_values)) {
    sm$lbl <- vapply(sm$center, fmt_num, "", mode = "auto")
    sm$y_lbl <- if (show_err) sm$hi else sm$center
    rng_y <- diff(range(c(sm$base_y, sm$y_lbl), na.rm = TRUE))
    if (!is.finite(rng_y) || rng_y <= 0) rng_y <- abs(sm$center[1]) %||% 1
    sm$y_lbl <- sm$y_lbl + rng_y * 0.045
    flipped <- flip_ok(spec)
    p <- p + ggplot2::geom_text(
      data = sm, ggplot2::aes(x = group, y = y_lbl, label = lbl),
      inherit.aes = FALSE,
      hjust = if (flipped) 0 else 0.5, vjust = if (flipped) 0.5 else 0,
      size = (spec$base_size %||% 14) * 0.25, family = spec$font_family %||% "sans", colour = "#0F172A"
    )
  }

  p <- p + colour_fill_scales(utils::modifyList(spec, list(fill_style = "filled")), lv, cols, fill = TRUE)
  ytop <- max(c(if (isTRUE(spec$show_points)) long$value, sm$hi, sm$center), na.rm = TRUE)
  ybot <- min(c(if (isTRUE(spec$show_points)) long$value, sm$lo, sm$base_y), na.rm = TRUE)
  if (isTRUE(spec$sig_show) && !is.null(result) && !is.null(result$posthoc)) {
    p <- add_brackets(p, result$posthoc, lv, ytop, ybot, spec)
  }
  p <- p + ggplot2::labs(
    x = spec$x_title %||% "", y = spec$y_title %||% "Value", colour = NULL, fill = NULL,
    caption = if (show_err) (if (spec$center == "median") "Median with interquartile range" else ERROR_LABELS[[spec$error]]) else NULL
  )
  y_scale(p, spec, from_zero = isTRUE(spec$y_from_zero))
}

# Empirical Cumulative Distribution Function (ECDF) plot
plot_ecdf <- function(tbl, spec, result = NULL) {
  long <- column_long(tbl)
  lv <- levels(long$group)
  cols <- group_cols(spec, lv)
  p <- ggplot2::ggplot(long, ggplot2::aes(x = value, colour = group)) +
    ggplot2::geom_hline(yintercept = 0.5, linetype = "dotted", colour = "grey65", linewidth = (spec$line_width %||% 0.7) * 0.8) +
    ggplot2::stat_ecdf(geom = "step", pad = FALSE, linewidth = (spec$line_width %||% 0.7) * 1.45)
  if (isTRUE(spec$show_points)) {
    p <- p + ggplot2::geom_rug(sides = "b", alpha = min(0.7, spec$point_alpha %||% 0.85), linewidth = 0.45)
  }
  p <- p + ggplot2::scale_colour_manual(values = cols) +
    ggplot2::scale_y_continuous(labels = scales::percent, limits = c(0, 1), expand = ggplot2::expansion(mult = c(0.02, 0.04))) +
    ggplot2::labs(
      x = spec$x_title %||% "Value",
      y = spec$y_title %||% "Cumulative proportion",
      colour = NULL,
      caption = "Step curves show empirical cumulative distributions; dotted line marks 50th percentile."
    )
  x_scale(p, spec)
}

# Horizontal paired dumbbell plot comparing first two columns per subject/row
plot_dumbbell <- function(tbl, spec, result = NULL) {
  d <- tbl$data
  if (ncol(d) < 2L) stop("Dumbbell plots compare two paired columns (put Baseline in column 1 and Follow-up in column 2).", call. = FALSE)
  c1 <- names(d)[1]; c2 <- names(d)[2]
  v1 <- suppressWarnings(as.numeric(d[[1]]))
  v2 <- suppressWarnings(as.numeric(d[[2]]))
  keep <- which(is.finite(v1) & is.finite(v2))
  if (length(keep) < 2L) stop("Need at least 2 complete pairs in the first two columns.", call. = FALSE)

  rn <- rownames(d)
  subj <- if (!is.null(rn) && !identical(rn, as.character(seq_len(nrow(d))))) rn[keep] else sprintf("Subject %d", seq_along(keep))
  df_seg <- data.frame(
    subj = subj, v1 = v1[keep], v2 = v2[keep], delta = v2[keep] - v1[keep],
    stringsAsFactors = FALSE
  )
  sort_mode <- spec$dumbbell_sort %||% "delta"
  ord <- switch(sort_mode,
    start = order(df_seg$v1),
    data = rev(seq_len(nrow(df_seg))),
    order(df_seg$delta)
  )
  df_seg <- df_seg[ord, , drop = FALSE]
  df_seg$subj <- factor(df_seg$subj, levels = df_seg$subj)

  pts <- rbind(
    data.frame(subj = df_seg$subj, val = df_seg$v1, grp = c1, stringsAsFactors = FALSE),
    data.frame(subj = df_seg$subj, val = df_seg$v2, grp = c2, stringsAsFactors = FALSE)
  )
  pts$grp <- factor(pts$grp, levels = c(c1, c2))
  cols <- group_cols(spec, c(c1, c2))

  p <- ggplot2::ggplot() +
    ggplot2::geom_segment(
      data = df_seg,
      ggplot2::aes(x = v1, xend = v2, y = subj, yend = subj),
      colour = "grey60", linewidth = (spec$line_width %||% 0.7) * 1.35
    ) +
    ggplot2::geom_point(
      data = pts,
      ggplot2::aes(x = val, y = subj, colour = grp),
      size = max(2.6, (spec$point_size %||% 2.5) * 1.25),
      alpha = spec$point_alpha, shape = spec$point_shape
    ) +
    ggplot2::scale_colour_manual(values = cols)
  if (isTRUE(spec$show_values)) {
    df_seg$mid <- (df_seg$v1 + df_seg$v2) / 2
    df_seg$lbl <- sprintf("%+s", vapply(df_seg$delta, fmt_num, "", mode = "auto"))
    p <- p + ggplot2::geom_text(
      data = df_seg, ggplot2::aes(x = mid, y = subj, label = lbl),
      vjust = -0.6, size = (spec$base_size %||% 14) * 0.22,
      family = spec$font_family %||% "sans", colour = "grey25"
    )
  }
  if (nrow(df_seg) > 30L) {
    p <- p + ggplot2::scale_y_discrete(breaks = NULL)
  }
  mean_d <- mean(df_seg$delta)
  p <- p + ggplot2::labs(
    x = spec$x_title %||% "Value",
    y = spec$y_title %||% "",
    colour = NULL,
    caption = sprintf("%d pairs (%s \u2192 %s); mean paired change = %+s.",
                      nrow(df_seg), c1, c2, fmt_num(mean_d, mode = "auto"))
  )
  x_scale(p, spec)
}

# Ordered waterfall plot (individual subject change or % change from baseline)
plot_waterfall <- function(tbl, spec, result = NULL) {
  d <- tbl$data
  mode <- spec$waterfall_mode %||% "pct"
  if (ncol(d) >= 2L && !identical(mode, "raw")) {
    v1 <- suppressWarnings(as.numeric(d[[1]]))
    v2 <- suppressWarnings(as.numeric(d[[2]]))
    keep <- which(is.finite(v1) & is.finite(v2))
    if (!length(keep)) stop("Need paired finite values in the first two columns for a waterfall change plot.", call. = FALSE)
    if (identical(mode, "pct") && all(v1[keep] != 0)) {
      vals <- 100 * (v2[keep] - v1[keep]) / abs(v1[keep])
      ylab_def <- sprintf("%% change (%s \u2192 %s)", names(d)[1], names(d)[2])
    } else {
      vals <- v2[keep] - v1[keep]
      ylab_def <- sprintf("Change (%s \u2212 %s)", names(d)[2], names(d)[1])
    }
    ids <- sprintf("ID %d", seq_along(vals))
  } else {
    v1 <- suppressWarnings(as.numeric(d[[1]]))
    keep <- which(is.finite(v1))
    if (!length(keep)) stop("Need finite numbers in the first column.", call. = FALSE)
    vals <- v1[keep]
    ids <- sprintf("ID %d", seq_along(vals))
    ylab_def <- names(d)[1]
  }
  ord <- order(-vals)
  df <- data.frame(
    id = factor(ids[ord], levels = ids[ord]),
    val = vals[ord],
    dir = factor(ifelse(vals[ord] >= 0, "Increase (\u2265 0)", "Decrease (< 0)"),
                 levels = c("Increase (\u2265 0)", "Decrease (< 0)")),
    stringsAsFactors = FALSE
  )
  cols <- stats::setNames(palette_colors(spec$palette, 2, spec$colors), levels(df$dir))

  p <- ggplot2::ggplot(df, ggplot2::aes(x = id, y = val, fill = dir, colour = dir)) +
    ggplot2::geom_hline(yintercept = 0, colour = "#0F172A", linewidth = (spec$line_width %||% 0.7) * 0.9) +
    outlined(ggplot2::geom_col, spec, width = min(0.9, (spec$bar_width %||% 0.6) * 1.25),
             linewidth = (spec$line_width %||% 0.7) * 0.6, alpha = max(0.55, fill_alpha(spec))) +
    colour_fill_scales(spec, levels(df$dir), cols, fill = TRUE)

  if (isTRUE(spec$show_values) && nrow(df) <= 30L) {
    df$lbl <- vapply(df$val, fmt_num, "", mode = "auto")
    rng_v <- diff(range(c(0, df$val), na.rm = TRUE))
    if (!is.finite(rng_v) || rng_v <= 0) rng_v <- 1
    df$y_lbl <- df$val + ifelse(df$val >= 0, 1, -1) * rng_v * 0.035
    flipped <- flip_ok(spec)
    p <- p + ggplot2::geom_text(
      data = df, ggplot2::aes(x = id, y = y_lbl, label = lbl),
      inherit.aes = FALSE,
      hjust = if (flipped) ifelse(df$val >= 0, 0, 1) else 0.5,
      vjust = if (flipped) 0.5 else ifelse(df$val >= 0, 0, 1),
      size = (spec$base_size %||% 14) * 0.22, family = spec$font_family %||% "sans", colour = "#0F172A"
    )
  }
  if (nrow(df) > 25L) {
    p <- p + ggplot2::scale_x_discrete(breaks = NULL)
  }
  p <- p + ggplot2::labs(
    x = spec$x_title %||% "Individual observations (ranked)",
    y = spec$y_title %||% ylab_def,
    colour = NULL, fill = NULL,
    caption = sprintf("n = %d ordered responses (%d increase, %d decrease).", nrow(df), sum(df$val >= 0), sum(df$val < 0))
  )
  y_scale(p, spec, from_zero = FALSE)
}

# 2D kernel density contours + scatter overlay for XY data
plot_density_2d <- function(tbl, spec) {
  l <- xy_long(tbl)
  lv <- levels(l$series)
  cols <- group_cols(spec, lv)
  p <- ggplot2::ggplot(l, ggplot2::aes(x = x, y = y))
  has_dens <- nrow(l) >= 5L && stats::sd(l$x) > 0 && stats::sd(l$y) > 0
  if (has_dens) {
    if (length(lv) == 1L && !identical(spec$fill_style, "outline")) {
      p <- p + ggplot2::geom_density_2d_filled(alpha = max(0.35, min(0.95, 1 - (spec$bar_alpha %||% 0.35) * 0.2)),
                                               contour_var = "ndensity") +
        ggplot2::scale_fill_viridis_d(option = "mako", direction = -1, guide = "none")
    } else {
      p <- p + ggplot2::geom_density_2d(ggplot2::aes(colour = series), linewidth = (spec$line_width %||% 0.7) * 0.9)
    }
  }
  if (isTRUE(spec$show_points %||% TRUE)) {
    p <- p + ggplot2::geom_point(
      ggplot2::aes(colour = series),
      size = spec$point_size, alpha = spec$point_alpha, shape = spec$point_shape
    )
  }
  if (isTRUE(spec$fit_line)) {
    p <- p + ggplot2::geom_smooth(
      ggplot2::aes(colour = series, fill = series),
      method = "lm", formula = y ~ x, se = isTRUE(spec$fit_ci),
      linewidth = spec$line_width, alpha = 0.14
    )
  }
  p <- p + ggplot2::scale_colour_manual(values = cols) +
    ggplot2::labs(
      x = spec$x_title %||% names(tbl$data)[1],
      y = spec$y_title %||% if (length(lv) == 1L) lv[1] else "Y",
      colour = NULL, fill = NULL,
      caption = if (has_dens) "2D kernel density contours overlaid with observations." else NULL
    )
  if (length(lv) == 1L && !identical(spec$legend_pos, "none")) p <- p + ggplot2::guides(colour = "none")
  x_scale(y_scale(p, spec), spec)
}

# Smooth LOESS curve + confidence band for XY data
plot_loess <- function(tbl, spec) {
  l <- xy_long(tbl)
  lv <- levels(l$series)
  cols <- group_cols(spec, lv)
  counts <- table(l$series)
  use_loess <- length(counts) > 0L && min(counts) >= 5L
  span <- spec$loess_span %||% 0.75
  p <- ggplot2::ggplot(l, ggplot2::aes(x = x, y = y, colour = series, fill = series))
  if (isTRUE(spec$show_points %||% TRUE)) {
    p <- p + ggplot2::geom_point(size = spec$point_size, alpha = spec$point_alpha, shape = spec$point_shape)
  }
  p <- p + ggplot2::geom_smooth(
    method = if (use_loess) "loess" else "lm",
    formula = y ~ x,
    span = if (use_loess) span else NULL,
    se = isTRUE(spec$fit_ci),
    linewidth = (spec$line_width %||% 0.7) * 1.25, alpha = 0.18
  ) +
    ggplot2::scale_colour_manual(values = cols, aesthetics = c("colour", "fill")) +
    ggplot2::labs(
      x = spec$x_title %||% names(tbl$data)[1],
      y = spec$y_title %||% if (length(lv) == 1L) lv[1] else "Y",
      colour = NULL, fill = NULL,
      caption = if (use_loess) sprintf("LOESS smooth (span = %.2f)%s.", span, if (isTRUE(spec$fit_ci)) " with 95% CI" else "") else NULL
    )
  if (length(lv) == 1L && !identical(spec$legend_pos, "none")) p <- p + ggplot2::guides(colour = "none", fill = "none")
  x_scale(y_scale(p, spec), spec)
}

# Shaded area curve for XY series
plot_area <- function(tbl, spec) {
  l <- xy_long(tbl)
  lv <- levels(l$series)
  cols <- group_cols(spec, lv)
  agg <- stats::aggregate(y ~ series + x, data = l, FUN = mean)
  agg <- agg[order(agg$series, agg$x), , drop = FALSE]
  agg$series <- factor(agg$series, levels = lv)
  base_y <- if (isTRUE(spec$y_log)) {
    min(agg$y[agg$y > 0], na.rm = TRUE) * 0.9
  } else if (isTRUE(spec$y_from_zero) && min(agg$y, na.rm = TRUE) >= 0) {
    0
  } else {
    min(agg$y, na.rm = TRUE)
  }
  if (!is.finite(base_y)) base_y <- 0
  agg$ymin <- base_y

  p <- ggplot2::ggplot(agg, ggplot2::aes(x = x, y = y, colour = series, fill = series)) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = ymin, ymax = y), alpha = fill_alpha(spec), colour = NA) +
    ggplot2::geom_line(linewidth = (spec$line_width %||% 0.7) * 1.25)
  if (isTRUE(spec$show_points)) {
    p <- p + ggplot2::geom_point(size = spec$point_size, alpha = spec$point_alpha, shape = spec$point_shape)
  }
  p <- p + ggplot2::scale_colour_manual(values = cols, aesthetics = c("colour", "fill")) +
    ggplot2::labs(
      x = spec$x_title %||% names(tbl$data)[1],
      y = spec$y_title %||% if (length(lv) == 1L) lv[1] else "Y",
      colour = NULL, fill = NULL
    )
  if (length(lv) == 1L && !identical(spec$legend_pos, "none")) p <- p + ggplot2::guides(colour = "none", fill = "none")
  x_scale(y_scale(p, spec, from_zero = base_y == 0), spec)
}

# Prominent local maxima finder for spectra / chromatograms
detect_spectrum_peaks <- function(x, y, max_peaks = 5L, min_prom = 0.05) {
  ok <- is.finite(x) & is.finite(y)
  x <- x[ok]; y <- y[ok]
  if (length(x) < 3L) return(data.frame(x = numeric(), y = numeric(), prominence = numeric(), stringsAsFactors = FALSE))
  agg <- stats::aggregate(y ~ x, data = data.frame(x = x, y = y), FUN = mean)
  agg <- agg[order(agg$x), , drop = FALSE]
  xv <- agg$x; yv <- agg$y; n <- length(xv)
  if (n < 3L) return(data.frame(x = numeric(), y = numeric(), prominence = numeric(), stringsAsFactors = FALSE))

  span <- diff(range(yv))
  if (!is.finite(span) || span <= 0) return(data.frame(x = numeric(), y = numeric(), prominence = numeric(), stringsAsFactors = FALSE))

  idx <- integer(0)
  for (i in 2:(n - 1L)) {
    if (yv[i] > yv[i - 1L] && yv[i] >= yv[i + 1L]) idx <- c(idx, i)
  }
  if (!length(idx)) return(data.frame(x = numeric(), y = numeric(), prominence = numeric(), stringsAsFactors = FALSE))

  prom <- vapply(idx, function(i) {
    left_min  <- min(yv[seq_len(i)])
    right_min <- min(yv[seq(i, n)])
    (yv[i] - max(left_min, right_min)) / span
  }, numeric(1))

  keep <- prom >= (min_prom %||% 0.05)
  if (!any(keep)) return(data.frame(x = numeric(), y = numeric(), prominence = numeric(), stringsAsFactors = FALSE))
  out <- data.frame(x = xv[idx[keep]], y = yv[idx[keep]], prominence = prom[keep], stringsAsFactors = FALSE)
  out <- out[order(-out$y), , drop = FALSE]
  utils::head(out, max(1L, as.integer(max_peaks %||% 5L)))
}

# Spectral / chromatogram continuous trace with automatic peak detection and callouts
plot_spectrum <- function(tbl, spec) {
  l <- xy_long(tbl)
  lv <- levels(l$series)
  cols <- group_cols(spec, lv)
  agg <- stats::aggregate(y ~ series + x, data = l, FUN = mean)
  agg <- agg[order(agg$series, agg$x), , drop = FALSE]
  agg$series <- factor(agg$series, levels = lv)
  use_lt <- isTRUE(spec$custom_linetypes)
  use_sh <- isTRUE(spec$vary_shapes)

  p <- ggplot2::ggplot(agg, ggplot2::aes(x = x, y = y, colour = series))
  p <- p + if (use_lt) {
    ggplot2::geom_line(ggplot2::aes(linetype = series), linewidth = (spec$line_width %||% 0.7) * 1.1)
  } else {
    ggplot2::geom_line(linewidth = (spec$line_width %||% 0.7) * 1.1)
  }
  if (isTRUE(spec$show_points)) {
    p <- p + if (use_sh) {
      ggplot2::geom_point(ggplot2::aes(shape = series), size = (spec$point_size %||% 2.5) * 0.75, alpha = spec$point_alpha)
    } else {
      ggplot2::geom_point(size = (spec$point_size %||% 2.5) * 0.75, alpha = spec$point_alpha, shape = spec$point_shape)
    }
  }
  if (isTRUE(spec$peak_auto %||% TRUE)) {
    # Annotate top peaks from primary series (or first 3 series to prevent clutter on 15-trace sweeps)
    sr_pk <- if (length(lv) <= 3L) lv else lv[1]
    pk_list <- lapply(sr_pk, function(sr) {
      sub <- agg[agg$series == sr, , drop = FALSE]
      pk <- detect_spectrum_peaks(sub$x, sub$y, max_peaks = spec$peak_n %||% 5L, min_prom = spec$peak_prom %||% 0.05)
      if (!nrow(pk)) return(NULL)
      pk$series <- factor(sr, levels = lv)
      pk
    })
    pks <- do.call(rbind, Filter(Negate(is.null), pk_list))
    if (!is.null(pks) && nrow(pks) > 0) {
      yspan <- diff(range(agg$y, na.rm = TRUE))
      if (!is.finite(yspan) || yspan <= 0) yspan <- abs(max(agg$y, na.rm = TRUE)) %||% 1
      pks$lbl <- sprintf("%s, %s",
                         vapply(pks$x, fmt_num, "", mode = "auto"),
                         vapply(pks$y, fmt_num, "", mode = "auto"))
      if (isTRUE(spec$peak_arrow %||% TRUE)) {
        pks$y_end <- pks$y + yspan * 0.03
        pks$y_top <- pks$y + yspan * 0.14
        p <- p +
          ggplot2::geom_segment(
            data = pks, ggplot2::aes(x = x, xend = x, y = y_top, yend = y_end),
            inherit.aes = FALSE, colour = "#0F172A", linetype = "dashed",
            linewidth = (spec$line_width %||% 0.7) * 0.85,
            arrow = grid::arrow(length = grid::unit(0.15, "cm"), type = "closed")
          ) +
          ggplot2::geom_text(
            data = pks, ggplot2::aes(x = x, y = y_top + yspan * 0.03, label = lbl),
            inherit.aes = FALSE, colour = "#0F172A",
            size = (spec$base_size %||% 14) * 0.24 * (spec$label_scale %||% 1),
            family = spec$font_family %||% "sans", vjust = 0
          )
        if (is.na(spec$y_max %||% NA_real_) && !isTRUE(spec$y_log) && !isTRUE(spec$y_reverse)) {
          p <- p + ggplot2::expand_limits(y = max(pks$y_top) + yspan * 0.10)
        }
      } else {
        p <- p + text_labels(pks, ggplot2::aes(x, y, label = lbl), spec, size = 3.2, vjust = -0.8)
        if (is.na(spec$y_max %||% NA_real_) && !isTRUE(spec$y_log) && !isTRUE(spec$y_reverse)) {
          p <- p + ggplot2::expand_limits(y = max(pks$y) + yspan * 0.12)
        }
      }
    }
  }
  p <- p + ggplot2::scale_colour_manual(values = cols, name = NULL)
  if (use_lt) p <- p + ggplot2::scale_linetype_manual(values = xy_series_linetypes(spec, lv), name = NULL)
  if (use_sh && isTRUE(spec$show_points)) p <- p + ggplot2::scale_shape_manual(values = stats::setNames(rep_len(BW_SHAPES, length(lv)), lv), name = NULL)
  p <- p + ggplot2::labs(
    x = spec$x_title %||% names(tbl$data)[1],
    y = spec$y_title %||% if (length(lv) == 1L) lv[1] else "Signal",
    colour = NULL, linetype = NULL, shape = NULL
  )
  if (length(lv) == 1L && !identical(spec$legend_pos, "none")) {
    p <- p + ggplot2::guides(colour = "none", linetype = "none", shape = "none")
  }
  x_scale(y_scale(p, spec), spec)
}

# Dual Y-axis overlay (e.g., FPLC chromatogram: UV absorbance left + Buffer-B gradient right)
plot_dual_y <- function(tbl, spec) {
  d <- tbl$data
  x <- suppressWarnings(as.numeric(d[[1]]))
  y_idx <- which(vapply(d[-1], function(col) sum(is.finite(suppressWarnings(as.numeric(col)))) > 0, logical(1))) + 1L
  if (!length(y_idx)) stop("Dual Y-axis plot needs at least one numeric Y column.", call. = FALSE)

  nm1 <- names(d)[y_idx[1]]
  y1  <- suppressWarnings(as.numeric(d[[y_idx[1]]]))
  has_y2 <- length(y_idx) >= 2L
  if (has_y2) {
    nm2 <- names(d)[y_idx[2]]
    y2  <- suppressWarnings(as.numeric(d[[y_idx[2]]]))
  } else {
    # Clean fallback when table only has 1 Y column (e.g., % of maximum on right axis)
    m1 <- max(abs(y1[is.finite(y1)]), na.rm = TRUE)
    if (!is.finite(m1) || m1 <= 0) m1 <- 1
    nm2 <- "% of maximum"
    y2  <- 100 * y1 / m1
  }

  r1 <- range(y1[is.finite(y1)], na.rm = TRUE)
  if (diff(r1) <= 0) r1 <- r1 + c(-0.5, 0.5)
  l1 <- if (is.finite(spec$y_min %||% NA_real_)) spec$y_min else r1[1]
  u1 <- if (is.finite(spec$y_max %||% NA_real_)) spec$y_max else r1[2]
  if (u1 <= l1) { l1 <- r1[1]; u1 <- r1[2] }

  r2 <- range(y2[is.finite(y2)], na.rm = TRUE)
  if (diff(r2) <= 0) r2 <- r2 + c(-0.5, 0.5)
  l2 <- if (is.finite(spec$y2_min %||% NA_real_)) spec$y2_min else r2[1]
  u2 <- if (is.finite(spec$y2_max %||% NA_real_)) spec$y2_max else r2[2]
  if (u2 <= l2) { l2 <- r2[1]; u2 <- r2[2] }

  y2_scaled <- l1 + (y2 - l2) * (u1 - l1) / (u2 - l2)
  cols <- group_cols(spec, c(nm1, nm2))
  c1 <- unname(cols[[1]])
  c2 <- if (length(cols) >= 2L) unname(cols[[2]]) else "#059669"
  lt2 <- if ((spec$y2_linetype %||% "dotted") %in% unname(LINE_TYPES)) spec$y2_linetype else "dotted"

  ok1 <- is.finite(x) & is.finite(y1)
  df1 <- data.frame(x = x[ok1], y = y1[ok1], series = factor(nm1, levels = if (has_y2) c(nm1, nm2) else nm1))
  df1 <- df1[order(df1$x), , drop = FALSE]

  p <- ggplot2::ggplot(df1, ggplot2::aes(x = x, y = y, colour = series, linetype = series)) +
    ggplot2::geom_line(linewidth = (spec$line_width %||% 0.7) * 1.15)
  if (isTRUE(spec$show_points)) {
    p <- p + ggplot2::geom_point(size = (spec$point_size %||% 2.5) * 0.75, alpha = spec$point_alpha)
  }

  if (has_y2) {
    ok2 <- is.finite(x) & is.finite(y2_scaled)
    df2 <- data.frame(x = x[ok2], y = y2_scaled[ok2], series = factor(nm2, levels = c(nm1, nm2)))
    df2 <- df2[order(df2$x), , drop = FALSE]
    p <- p + ggplot2::geom_line(data = df2, linewidth = (spec$line_width %||% 0.7) * 1.15)
    col_vals <- stats::setNames(c(c1, c2), c(nm1, nm2))
    lt_vals  <- stats::setNames(c("solid", lt2), c(nm1, nm2))
    p <- p +
      ggplot2::scale_colour_manual(values = col_vals, name = NULL) +
      ggplot2::scale_linetype_manual(values = lt_vals, name = NULL)
  } else {
    p <- p +
      ggplot2::scale_colour_manual(values = stats::setNames(c1, nm1), name = NULL, guide = "none") +
      ggplot2::scale_linetype_manual(values = stats::setNames("solid", nm1), name = NULL, guide = "none")
  }

  y2_title <- if (nzchar(trimws(spec$y2_title %||% ""))) spec$y2_title else nm2
  inv_fun <- local({
    L1 <- l1; U1 <- u1; L2 <- l2; U2 <- u2
    function(v) L2 + (v - L1) * (U2 - L2) / (U1 - L1)
  })
  p <- p + ggplot2::scale_y_continuous(
    limits = c(l1, u1),
    oob = scales::oob_keep,
    labels = y_label_fun(spec$y_num_fmt),
    sec.axis = ggplot2::sec_axis(transform = inv_fun, name = y2_title)
  )

  xlim <- c(spec$x_min %||% NA_real_, spec$x_max %||% NA_real_)
  if (all(is.na(xlim))) xlim <- NULL
  tx_lbl <- trimws(spec$top_x_label %||% "")
  if (nzchar(tx_lbl) && !isTRUE(spec$x_log)) {
    tx_sc <- suppressWarnings(as.numeric(spec$top_x_scale %||% 1)); if (!is.finite(tx_sc) || tx_sc == 0) tx_sc <- 1
    tx_off <- suppressWarnings(as.numeric(spec$top_x_offset %||% 0)); if (!is.finite(tx_off)) tx_off <- 0
    sec_x_fun <- local({ S <- tx_sc; O <- tx_off; function(v) v * S + O })
    p <- p + ggplot2::scale_x_continuous(
      limits = xlim, oob = scales::oob_keep, labels = y_label_fun(spec$x_num_fmt),
      sec.axis = ggplot2::sec_axis(transform = sec_x_fun, name = tx_lbl)
    )
  } else {
    p <- x_scale(p, spec)
  }

  p <- p + ggplot2::labs(
    x = spec$x_title %||% names(d)[1],
    y = spec$y_title %||% nm1,
    colour = NULL, linetype = NULL
  )
  attr(p, "pw_dual_cols") <- list(c1 = c1, c2 = c2, top_col = if (nzchar(tx_lbl)) "#B91C1C" else NULL)
  p
}

# Split polyline at exact Y threshold crossings so each segment carries one colour band
split_threshold_segments <- function(x, y, breaks) {
  ok <- is.finite(x) & is.finite(y)
  x <- x[ok]; y <- y[ok]
  if (length(x) < 2L) return(data.frame(x0 = numeric(), y0 = numeric(), x1 = numeric(), y1 = numeric(), band_idx = integer()))
  breaks <- sort(unique(breaks[is.finite(breaks)]))

  segs <- vector("list", length(x) - 1L)
  for (i in seq_len(length(x) - 1L)) {
    x0 <- x[i]; x1 <- x[i + 1L]; y0 <- y[i]; y1 <- y[i + 1L]
    dy <- y1 - y0
    ts <- c(0, 1)
    if (abs(dy) > 1e-12 && length(breaks)) {
      ymin <- min(y0, y1); ymax <- max(y0, y1)
      hit <- breaks[breaks > ymin & breaks < ymax]
      if (length(hit)) ts <- sort(unique(c(0, (hit - y0) / dy, 1)))
    }
    m <- length(ts) - 1L
    xs <- x0 + ts * (x1 - x0)
    ys <- y0 + ts * dy
    ym <- 0.5 * (ys[seq_len(m)] + ys[seq_len(m) + 1L])
    segs[[i]] <- data.frame(
      x0 = xs[seq_len(m)],
      y0 = ys[seq_len(m)],
      x1 = xs[seq_len(m) + 1L],
      y1 = ys[seq_len(m) + 1L],
      band_idx = if (length(breaks)) findInterval(ym, breaks, left.open = TRUE) + 1L else rep(1L, m)
    )
  }
  do.call(rbind, segs)
}

# Threshold-coloured continuous curve (AlphaFold pLDDT style or custom Y-value bands)
plot_threshold_line <- function(tbl, spec) {
  l <- xy_long(tbl)
  lv <- levels(l$series)
  sub <- l[l$series == lv[1], , drop = FALSE]
  agg <- stats::aggregate(y ~ x, data = sub, FUN = mean)
  agg <- agg[order(agg$x), , drop = FALSE]

  if (identical(spec$thresh_preset %||% "plddt", "plddt")) {
    brks <- c(50, 70, 90)
    cols <- c("#FF7D45", "#FFDB13", "#65CBF3", "#0053D6")
  } else {
    brks <- sort(unique(stats::na.omit(suppressWarnings(as.numeric(strsplit(spec$thresh_breaks %||% "50, 70, 90", ",")[[1]])))))
    cols_raw <- trimws(strsplit(spec$thresh_cols %||% "#FF7D45, #FFDB13, #65CBF3, #0053D6", ",")[[1]])
    cols_raw <- cols_raw[nzchar(cols_raw)]
    if (!length(cols_raw)) cols_raw <- PALETTES$Classic
    cols <- rep_len(cols_raw, length(brks) + 1L)
  }

  band_names <- if (!length(brks)) {
    "All values"
  } else {
    c(
      paste0("< ", brks[1]),
      if (length(brks) > 1L) vapply(seq_len(length(brks) - 1L), function(k) paste0(brks[k], "\u2013", brks[k + 1L]), character(1)),
      paste0("> ", brks[length(brks)])
    )
  }

  segs <- split_threshold_segments(agg$x, agg$y, brks)
  segs$band <- factor(band_names[segs$band_idx], levels = rev(band_names))
  col_map <- stats::setNames(cols[seq_along(band_names)], band_names)

  p <- ggplot2::ggplot(segs, ggplot2::aes(x = x0, y = y0, xend = x1, yend = y1, colour = band)) +
    ggplot2::geom_segment(linewidth = (spec$line_width %||% 0.7) * 1.35, lineend = "round")
  if (isTRUE(spec$show_points)) {
    agg$band <- factor(band_names[if (length(brks)) findInterval(agg$y, brks, left.open = TRUE) + 1L else rep(1L, nrow(agg))],
                       levels = rev(band_names))
    p <- p + ggplot2::geom_point(data = agg, ggplot2::aes(x = x, y = y, colour = band),
                                 inherit.aes = FALSE, size = (spec$point_size %||% 2.5) * 0.7, alpha = spec$point_alpha)
  }
  p <- p +
    ggplot2::scale_colour_manual(values = col_map, drop = FALSE, name = NULL) +
    ggplot2::labs(
      x = spec$x_title %||% names(tbl$data)[1],
      y = spec$y_title %||% lv[1],
      colour = NULL
    )
  x_scale(y_scale(p, spec), spec)
}

# Nonlinear / sigmoidal XY curve fitting (Boltzmann Tm, MM, Hill, exponential, quadratic, 4PL)
plot_curve_fit <- function(tbl, spec) {
  l <- xy_long(tbl)
  lv <- levels(l$series)
  cols <- group_cols(spec, lv)
  mod <- spec$curve_model %||% "boltzmann"
  use_sh <- isTRUE(spec$vary_shapes)

  p <- ggplot2::ggplot(l, ggplot2::aes(x = x, y = y, colour = series))
  p <- p + if (use_sh) {
    ggplot2::geom_point(ggplot2::aes(shape = series), size = spec$point_size %||% 2.5, alpha = spec$point_alpha %||% 0.9)
  } else {
    ggplot2::geom_point(size = spec$point_size %||% 2.5, alpha = spec$point_alpha %||% 0.9, shape = spec$point_shape %||% 16)
  }

  fit_notes <- character(0)
  for (i in seq_along(lv)) {
    sr <- lv[i]
    d <- l[l$series == sr, , drop = FALSE]
    d <- d[is.finite(d$x) & is.finite(d$y), , drop = FALSE]
    if (length(unique(d$x)) < 4L) next
    xr <- range(d$x)
    xg <- seq(xr[1], xr[2], length.out = 200L)
    ord <- order(d$x); xs <- d$x[ord]; ys <- d$y[ord]

    yg <- NULL; mid_x <- NA_real_; mid_y <- NA_real_; note_sr <- NULL
    if (mod == "quad") {
      f <- tryCatch(stats::lm(y ~ stats::poly(x, 2, raw = TRUE), data = d), error = function(e) NULL)
      if (!is.null(f)) {
        yg <- stats::predict(f, newdata = data.frame(x = xg))
        r2 <- summary(f)$r.squared
        note_sr <- sprintf("%s: Quad R\u00B2=%.3f", sr, r2)
      }
    } else if (mod == "boltzmann") {
      n <- length(xs)
      a1 <- mean(ys[seq_len(max(2L, floor(n * 0.2)))]); a2 <- mean(ys[seq(max(1L, n - floor(n * 0.2) + 1L), n)])
      tm0 <- xs[which.min(abs(ys - 0.5 * (a1 + a2)))]
      f <- biochem_fit_nls(y ~ A2 + (A1 - A2) / (1 + exp((x - x0) / dx)),
                           data = d, start = list(A1 = a1, A2 = a2, x0 = tm0, dx = max(diff(xr) / 20, 0.5)),
                           lower = c(A1 = -Inf, A2 = -Inf, x0 = xr[1], dx = 1e-4),
                           upper = c(A1 = Inf, A2 = Inf, x0 = xr[2], dx = diff(xr)))
      if (!is.null(f)) {
        co <- stats::coef(f); yg <- stats::predict(f, newdata = data.frame(x = xg))
        mid_x <- co[["x0"]]; mid_y <- 0.5 * (co[["A1"]] + co[["A2"]])
        r2 <- 1 - sum(stats::resid(f)^2) / max(1e-12, sum((d$y - mean(d$y))^2))
        note_sr <- sprintf("Tm = %.2f | R\u00B2 = %.4f", mid_x, r2)
      }
    } else if (mod == "mm") {
      pos <- d[d$x >= 0, , drop = FALSE]
      vmax0 <- max(pos$y) * 1.15; km0 <- stats::median(pos$x[pos$x > 0])
      if (is.finite(vmax0) && vmax0 > 0 && is.finite(km0) && km0 > 0) {
        f <- biochem_fit_nls(y ~ (Vmax * x) / (Km + x), data = pos,
                             start = list(Vmax = vmax0, Km = km0), lower = c(Vmax = 1e-9, Km = 1e-9), upper = c(Vmax = Inf, Km = Inf))
        if (!is.null(f)) {
          co <- stats::coef(f); yg <- stats::predict(f, newdata = data.frame(x = xg))
          mid_x <- co[["Km"]]; mid_y <- 0.5 * co[["Vmax"]]
          note_sr <- sprintf("Vmax=%.3g, Km=%.3g", co[["Vmax"]], co[["Km"]])
        }
      }
    } else if (mod == "hill") {
      pos <- d[d$x >= 0, , drop = FALSE]
      vmax0 <- max(pos$y) * 1.15; km0 <- stats::median(pos$x[pos$x > 0])
      if (is.finite(vmax0) && vmax0 > 0 && is.finite(km0) && km0 > 0) {
        f <- biochem_fit_nls(y ~ (Vmax * x^h) / (K05^h + x^h), data = pos,
                             start = list(Vmax = vmax0, K05 = km0, h = 1.5), lower = c(Vmax = 1e-9, K05 = 1e-9, h = 0.1), upper = c(Vmax = Inf, K05 = Inf, h = 10))
        if (!is.null(f)) {
          co <- stats::coef(f); yg <- stats::predict(f, newdata = data.frame(x = xg))
          mid_x <- co[["K05"]]; mid_y <- 0.5 * co[["Vmax"]]
          note_sr <- sprintf("K0.5=%.3g, h=%.2f", co[["K05"]], co[["h"]])
        }
      }
    } else if (mod %in% c("exp_assoc", "exp_decay")) {
      y0 <- ys[1]; y1 <- ys[length(ys)]
      k0 <- max(1e-4, 2 / max(1e-6, diff(xr)))
      form <- if (mod == "exp_assoc") y ~ ybase + amp * (1 - exp(-k * (x - xmin))) else y ~ ybase + amp * exp(-k * (x - xmin))
      d_sh <- transform(d, xmin = xr[1])
      f <- biochem_fit_nls(form, data = d_sh,
                           start = list(ybase = if (mod == "exp_assoc") y0 else y1, amp = if (mod == "exp_assoc") (y1 - y0) else (y0 - y1), k = k0),
                           lower = c(ybase = -Inf, amp = -Inf, k = 1e-6), upper = c(ybase = Inf, amp = Inf, k = Inf))
      if (!is.null(f)) {
        co <- stats::coef(f); yg <- stats::predict(f, newdata = data.frame(x = xg, xmin = xr[1]))
        note_sr <- sprintf("k=%.3g", co[["k"]])
      }
    } else if (mod == "4pl") {
      f <- tryCatch(fit_assay_4pl(d$x[d$x >= 0], d$y[d$x >= 0]), error = function(e) NULL)
      if (!is.null(f)) {
        co <- if (is.list(f) && identical(f$class_fallback, "optim_4pl")) f$pars else stats::coef(f)
        yg <- eval_4pl_linear_conc(xg, co[["bottom"]], co[["top"]], co[["ec50"]], co[["hill"]])
        mid_x <- co[["ec50"]]; mid_y <- 0.5 * (co[["bottom"]] + co[["top"]])
        note_sr <- sprintf("EC50=%.3g, Hill=%.2f", co[["ec50"]], co[["hill"]])
      }
    }

    if (!is.null(yg) && all(is.finite(yg))) {
      cdf <- data.frame(x = xg, y = yg, series = factor(sr, levels = lv))
      p <- p + ggplot2::geom_line(data = cdf, ggplot2::aes(x, y, colour = series), inherit.aes = FALSE,
                                  linewidth = (spec$line_width %||% 0.7) * 1.25)
      if (isTRUE(spec$curve_drop_mid %||% TRUE) && is.finite(mid_x) && is.finite(mid_y)) {
        p <- p +
          ggplot2::annotate("segment", x = xr[1], xend = mid_x, y = mid_y, yend = mid_y,
                            linetype = "dashed", colour = cols[[sr]], linewidth = 0.6) +
          ggplot2::annotate("segment", x = mid_x, xend = mid_x, y = mid_y, yend = -Inf,
                            linetype = "dashed", colour = cols[[sr]], linewidth = 0.6,
                            arrow = grid::arrow(length = grid::unit(0.16, "cm"), type = "closed"))
      }
      if (!is.null(note_sr)) fit_notes <- c(fit_notes, note_sr)
    }
  }

  if (isTRUE(spec$curve_eq_box %||% TRUE) && length(fit_notes) > 0) {
    xr_all <- range(l$x, na.rm = TRUE); yr_all <- range(l$y, na.rm = TRUE)
    p <- p + ggplot2::annotate("label",
                               x = xr_all[1] + 0.04 * diff(xr_all),
                               y = yr_all[1] + 0.12 * diff(yr_all),
                               label = paste(fit_notes, collapse = "\n"),
                               hjust = 0, vjust = 0, fill = grDevices::adjustcolor("white", 0.9),
                               size = (spec$base_size %||% 14) * 0.24, family = spec$font_family %||% "sans")
  }

  p <- p + ggplot2::scale_colour_manual(values = cols, name = NULL)
  if (use_sh) p <- p + ggplot2::scale_shape_manual(values = stats::setNames(rep_len(BW_SHAPES, length(lv)), lv), name = NULL)
  p <- p + ggplot2::labs(
    x = spec$x_title %||% names(tbl$data)[1],
    y = spec$y_title %||% if (length(lv) == 1L) lv[1] else "Response",
    colour = NULL, shape = NULL
  )
  if (length(lv) == 1L && !identical(spec$legend_pos, "none")) p <- p + ggplot2::guides(colour = "none", shape = "none")
  x_scale(y_scale(p, spec), spec)
}

# Cell summary heatmap for two-factor grouped data
plot_grouped_heatmap <- function(tbl, spec) {
  l <- grouped_long(tbl)
  nm <- attr(l, "names_ab")
  la <- levels(l$A); lb <- levels(l$B)
  cells <- do.call(rbind, lapply(split(l, list(l$A, l$B), drop = TRUE), function(d) {
    v <- d$value
    b <- err_bounds(v, spec$center, if (identical(spec$error, "none")) "sd" else spec$error)
    sp_val <- if (identical(spec$center, "median")) stats::IQR(v, na.rm = TRUE) else stats::sd(v, na.rm = TRUE)
    data.frame(
      A = as.character(d$A[1]), B = as.character(d$B[1]),
      center = b[["center"]], spread = sp_val, n = length(v),
      stringsAsFactors = FALSE
    )
  }))
  cells$A <- factor(cells$A, levels = rev(la))
  cells$B <- factor(cells$B, levels = lb)
  cells$lbl <- vapply(seq_len(nrow(cells)), function(i) {
    sprintf("%s\n(n=%d)", fmt_num(cells$center[i], mode = "auto"), cells$n[i])
  }, "")
  rng <- range(cells$center, na.rm = TRUE)
  mid <- mean(rng)
  cells$dark <- cells$center > mid

  p <- ggplot2::ggplot(cells, ggplot2::aes(x = B, y = A, fill = center)) +
    ggplot2::geom_tile(colour = "white", linewidth = 0.9)
  if (identical(spec$hm_palette, "viridis")) {
    p <- p + ggplot2::scale_fill_viridis_c(name = spec$y_title %||% nm[3])
    txt_col <- ifelse(cells$center < (rng[1] + 0.55 * diff(rng)), "white", "#0F172A")
  } else {
    p <- p + ggplot2::scale_fill_gradient(low = "#EFF6FF", high = "#1D4ED8", name = spec$y_title %||% nm[3])
    txt_col <- ifelse(cells$dark, "white", "#0F172A")
  }
  if (!isFALSE(spec$show_values %||% TRUE)) {
    p <- p + ggplot2::geom_text(
      ggplot2::aes(label = lbl), colour = txt_col,
      size = (spec$base_size %||% 14) * 0.24 * (spec$label_scale %||% 1),
      family = spec$font_family %||% "sans"
    )
  }
  p + ggplot2::labs(
    x = spec$x_title %||% nm[2],
    y = spec$y_title %||% nm[1],
    caption = sprintf("Cells show %s of %s.", if (identical(spec$center, "median")) "median" else "mean", nm[3])
  )
}

# Balloon / bubble matrix plot for R x C contingency counts
plot_balloon <- function(tbl, spec) {
  m <- contingency_matrix(tbl)
  d <- data.frame(
    Row = factor(rep(rownames(m), ncol(m)), levels = rev(rownames(m))),
    Outcome = factor(rep(colnames(m), each = nrow(m)), levels = colnames(m)),
    Count = as.vector(m)
  )
  cols <- stats::setNames(palette_colors(spec$palette, ncol(m), spec$colors), colnames(m))
  out_col <- outline_arg(spec)$colour %||% "#0F172A"
  p <- ggplot2::ggplot(d, ggplot2::aes(x = Outcome, y = Row, size = Count, fill = Outcome)) +
    ggplot2::geom_point(shape = 21, colour = out_col, stroke = (spec$line_width %||% 0.7) * 0.9,
                        alpha = max(0.55, fill_alpha(spec, outline = 0.25))) +
    ggplot2::scale_size_area(max_size = max(10, (spec$point_size %||% 2.5) * 5.2), name = "Count") +
    ggplot2::scale_fill_manual(values = cols, guide = "none")
  if (isTRUE(spec$show_values) || length(m) <= 30L) {
    p <- p + ggplot2::geom_text(
      ggplot2::aes(label = Count), colour = "#0F172A",
      size = (spec$base_size %||% 14) * 0.24 * (spec$label_scale %||% 1),
      family = spec$font_family %||% "sans", show.legend = FALSE
    )
  }
  p + ggplot2::labs(
    x = spec$x_title %||% "",
    y = spec$y_title %||% "",
    caption = "Circle area is proportional to cell count."
  )
}

# Proportional Mosaic / Marimekko plot for R x C contingency tables
plot_mosaic <- function(tbl, spec) {
  m <- contingency_matrix(tbl)
  tot <- sum(m)
  if (!is.finite(tot) || tot <= 0) stop("Need positive counts for a mosaic plot.", call. = FALSE)
  nr <- nrow(m); nc <- ncol(m)
  rsums <- rowSums(m)
  keep <- rsums > 0
  if (!any(keep)) stop("Need positive row counts for a mosaic plot.", call. = FALSE)
  m <- m[keep, , drop = FALSE]; rsums <- rsums[keep]; nr <- nrow(m)

  gap <- if (nr > 1L) 0.015 else 0
  avail_w <- 1 - gap * (nr - 1L)
  rw <- (rsums / sum(rsums)) * avail_w
  xmin_v <- numeric(nr); xmax_v <- numeric(nr)
  cur <- 0
  for (i in seq_len(nr)) {
    xmin_v[i] <- cur
    xmax_v[i] <- cur + rw[i]
    cur <- xmax_v[i] + gap
  }
  xmid <- (xmin_v + xmax_v) / 2

  rects <- vector("list", nr * nc)
  k <- 1L
  for (i in seq_len(nr)) {
    props <- m[i, ] / rsums[i]
    ycur <- 0
    for (j in seq_len(nc)) {
      yhi <- ycur + props[j]
      rects[[k]] <- data.frame(
        xmin = xmin_v[i], xmax = xmax_v[i],
        ymin = ycur, ymax = yhi,
        xmid = xmid[i], ymid = (ycur + yhi) / 2,
        w = rw[i], h = props[j],
        Row = rownames(m)[i], Outcome = colnames(m)[j],
        Count = m[i, j], Pct = 100 * props[j],
        stringsAsFactors = FALSE
      )
      ycur <- yhi; k <- k + 1L
    }
  }
  df <- do.call(rbind, rects)
  df$Outcome <- factor(df$Outcome, levels = colnames(m))
  cols <- stats::setNames(palette_colors(spec$palette, nc, spec$colors), colnames(m))
  out_col <- outline_arg(spec)$colour %||% "#FFFFFF"

  p <- ggplot2::ggplot(df, ggplot2::aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = Outcome)) +
    ggplot2::geom_rect(colour = out_col, linewidth = (spec$line_width %||% 0.7) * 0.9,
                       alpha = if (identical(spec$fill_style, "outline")) 0.25 else max(0.75, 1 - (spec$bar_alpha %||% 0.35) * 0.25)) +
    ggplot2::scale_fill_manual(values = fill_values(spec, colnames(m), cols)) +
    ggplot2::scale_x_continuous(breaks = xmid, labels = rownames(m), expand = ggplot2::expansion(mult = c(0.02, 0.02))) +
    ggplot2::scale_y_continuous(labels = scales::percent, expand = ggplot2::expansion(mult = c(0, 0.02)))
  vis <- df[df$w >= 0.08 & df$h >= 0.09, , drop = FALSE]
  if (nrow(vis)) {
    vis$lbl <- sprintf("%.0f%%\n(%d)", vis$Pct, vis$Count)
    p <- p + ggplot2::geom_text(
      data = vis, ggplot2::aes(x = xmid, y = ymid, label = lbl),
      inherit.aes = FALSE, colour = "#0F172A",
      size = (spec$base_size %||% 14) * 0.21 * (spec$label_scale %||% 1),
      family = spec$font_family %||% "sans"
    )
  }
  p + ggplot2::labs(
    x = spec$x_title %||% "", y = spec$y_title %||% "Conditional proportion",
    fill = NULL, caption = "Column width is proportional to group size; height shows outcome split."
  )
}

# Parallel coordinates profile plot for multivariable numeric panels
plot_parallel <- function(tbl, spec) {
  s <- multivariable_split(tbl)
  X <- s$numeric
  if (ncol(X) < 2L) stop("Need at least 2 numeric variables for a parallel coordinates plot.", call. = FALSE)
  n_all <- ncol(X)
  sds <- apply(X, 2, stats::sd, na.rm = TRUE)
  X <- X[, sds > 0, drop = FALSE]
  if (!ncol(X)) stop("Need variables with non-zero variation.", call. = FALSE)
  if (ncol(X) > 12L) X <- X[, top_variable(X, 12L), drop = FALSE]

  scale_mode <- spec$parallel_scale %||% "zscore"
  Xs <- switch(scale_mode,
    minmax = as.data.frame(lapply(X, function(v) (v - min(v, na.rm = TRUE)) / max(diff(range(v, na.rm = TRUE)), 1e-12)), check.names = FALSE),
    raw = X,
    as.data.frame(lapply(X, function(v) as.numeric(scale(v))), check.names = FALSE)
  )
  vars <- names(Xs)
  grp <- s$group %||% factor(rep("All", nrow(Xs)))
  lv <- levels(grp)
  cols <- group_cols(spec, lv)

  df_long <- data.frame(
    sample = rep(seq_len(nrow(Xs)), times = length(vars)),
    group = factor(rep(as.character(grp), times = length(vars)), levels = lv),
    variable = factor(rep(vars, each = nrow(Xs)), levels = vars),
    value = unlist(Xs, use.names = FALSE),
    stringsAsFactors = FALSE
  )
  means <- stats::aggregate(value ~ group + variable, data = df_long, FUN = mean)
  means$group <- factor(means$group, levels = lv)
  means$variable <- factor(means$variable, levels = vars)

  p <- ggplot2::ggplot(df_long, ggplot2::aes(x = variable, y = value, group = sample, colour = group)) +
    ggplot2::geom_line(alpha = min(0.28, (spec$point_alpha %||% 0.85) * 0.35), linewidth = (spec$line_width %||% 0.7) * 0.7) +
    ggplot2::geom_line(
      data = means, ggplot2::aes(x = variable, y = value, group = group, colour = group),
      inherit.aes = FALSE, linewidth = (spec$line_width %||% 0.7) * 2.1
    ) +
    ggplot2::geom_point(
      data = means, ggplot2::aes(x = variable, y = value, colour = group),
      inherit.aes = FALSE, size = max(2, (spec$point_size %||% 2.5) * 1.15), shape = spec$point_shape
    ) +
    ggplot2::scale_colour_manual(values = cols)

  ylab_def <- switch(scale_mode, minmax = "Normalised value (0\u20131)", raw = "Value", "Standardised z-score")
  cap <- paste0(
    "Thin lines: individual samples; bold lines: group means.",
    if (ncol(X) < n_all) sprintf(" Showing the %d most variable of %d features.", ncol(X), n_all) else ""
  )
  p <- p + ggplot2::labs(x = spec$x_title %||% "", y = spec$y_title %||% ylab_def, colour = s$group_name, caption = cap)
  if (is.null(s$group) && !identical(spec$legend_pos, "none")) p <- p + ggplot2::guides(colour = "none")
  y_scale(p, spec)
}

# Radar / spider multi-axis profile plot (pure ggplot2 Cartesian polygons)
plot_radar <- function(tbl, spec) {
  s <- multivariable_split(tbl)
  X <- s$numeric
  if (ncol(X) < 3L) stop("Radar plots need at least 3 numeric variables.", call. = FALSE)
  sds <- apply(X, 2, stats::sd, na.rm = TRUE)
  X <- X[, sds > 0, drop = FALSE]
  if (ncol(X) < 3L) stop("Radar plots need at least 3 variables with non-zero variation.", call. = FALSE)
  n_all <- ncol(X)
  if (ncol(X) > 10L) X <- X[, top_variable(X, 10L), drop = FALSE]

  vars <- names(X)
  p_k <- length(vars)
  grp <- s$group %||% factor(rep("Mean", nrow(X)))
  lv <- levels(grp)
  cols <- group_cols(spec, lv)

  grp_means <- stats::aggregate(X, by = list(group = grp), FUN = mean, na.rm = TRUE)
  mat <- as.matrix(grp_means[, -1, drop = FALSE])
  # Normalise against full raw range [min, max] per variable so spokes lie cleanly in [0, 1]
  cmin <- vapply(X, min, numeric(1), na.rm = TRUE)
  cmax <- vapply(X, max, numeric(1), na.rm = TRUE)
  span <- pmax(cmax - cmin, 1e-12)
  mat_norm <- sweep(sweep(mat, 2, cmin, "-"), 2, span, "/")

  angles <- pi / 2 - seq(0, 2 * pi, length.out = p_k + 1L)[seq_len(p_k)]
  ring_vals <- c(0.25, 0.50, 0.75, 1.00)
  ring_ang <- seq(0, 2 * pi, length.out = 120L)
  rings_df <- do.call(rbind, lapply(ring_vals, function(r) {
    data.frame(r = factor(r), x = r * cos(ring_ang), y = r * sin(ring_ang))
  }))
  spokes_df <- data.frame(x = 0, y = 0, xend = cos(angles), yend = sin(angles))
  lab_df <- data.frame(
    x = 1.18 * cos(angles), y = 1.18 * sin(angles),
    label = vars,
    hjust = ifelse(abs(cos(angles)) < 0.15, 0.5, ifelse(cos(angles) > 0, 0, 1)),
    vjust = ifelse(abs(sin(angles)) < 0.15, 0.5, ifelse(sin(angles) > 0, 0, 1)),
    stringsAsFactors = FALSE
  )
  ring_lbls <- data.frame(x = 0.04, y = ring_vals, label = paste0(round(ring_vals * 100), "%"), stringsAsFactors = FALSE)

  poly_df <- do.call(rbind, lapply(seq_len(nrow(mat_norm)), function(i) {
    rr <- as.numeric(mat_norm[i, ])
    data.frame(
      group = factor(as.character(grp_means$group[i]), levels = lv),
      x = rr * cos(angles), y = rr * sin(angles),
      stringsAsFactors = FALSE
    )
  }))

  p <- ggplot2::ggplot() +
    ggplot2::geom_path(data = rings_df, ggplot2::aes(x = x, y = y, group = r), colour = "grey82", linewidth = 0.45) +
    ggplot2::geom_segment(data = spokes_df, ggplot2::aes(x = x, y = y, xend = xend, yend = yend), colour = "grey80", linewidth = 0.45) +
    ggplot2::geom_text(data = ring_lbls, ggplot2::aes(x = x, y = y, label = label),
                       hjust = 0, vjust = -0.3, size = (spec$base_size %||% 14) * 0.19, colour = "grey45",
                       family = spec$font_family %||% "sans") +
    outlined(ggplot2::geom_polygon, spec, data = poly_df,
             ggplot2::aes(x = x, y = y, group = group, fill = group, colour = group),
             alpha = max(0.12, min(0.55, fill_alpha(spec, outline = 0))), linewidth = (spec$line_width %||% 0.7) * 1.35) +
    ggplot2::geom_point(data = poly_df, ggplot2::aes(x = x, y = y, colour = group),
                        size = (spec$point_size %||% 2.5) * 0.95, shape = spec$point_shape) +
    ggplot2::geom_text(data = lab_df, ggplot2::aes(x = x, y = y, label = label, hjust = hjust, vjust = vjust),
                       size = (spec$base_size %||% 14) * 0.25, fontface = "bold",
                       colour = "#0F172A", family = spec$font_family %||% "sans") +
    colour_fill_scales(spec, lv, cols, fill = TRUE) +
    ggplot2::coord_equal(xlim = c(-1.48, 1.48), ylim = c(-1.35, 1.35), clip = "off") +
    ggplot2::labs(
      x = NULL, y = NULL, colour = s$group_name, fill = s$group_name,
      caption = sprintf("Group means normalised per variable (0%% = min, 100%% = max).%s",
                        if (ncol(X) < n_all) sprintf(" Showing top %d of %d variables.", ncol(X), n_all) else "")
    )
  if (is.null(s$group) && !identical(spec$legend_pos, "none")) p <- p + ggplot2::guides(colour = "none", fill = "none")
  p
}

# Start-page Visual Plot Gallery catalogue & templates ----------------------------------

# Categorised catalogue of all publication plots for the Start-page Plot Gallery
plot_gallery_start_meta <- function() {
  entry <- function(graph, type, label, desc, keywords = "", example = NULL,
                    test = NULL, goal = NULL, paired = FALSE, is_new = FALSE) {
    type_lbl <- TABLE_TYPES[[type]]$label %||% type
    list(
      key = paste0(type, ":", graph),
      graph = graph,
      type = type,
      type_label = type_lbl,
      label = label,
      desc = desc,
      svg = graph_svg_icon(graph),
      keywords = tolower(paste(label, desc, type_lbl, graph, keywords)),
      example = example %||% examples_for_type(type)[1],
      test = test,
      goal = goal,
      paired = isTRUE(paired),
      is_new = isTRUE(is_new)
    )
  }

  list(
    "Distributions & group comparisons" = list(
      entry("dot", "column", "Scatter dot + error", "Every replicate with mean/median & SD/SEM/CI", "scatter dot column points", "plantgrowth", "anova", "compare"),
      entry("beeswarm", "column", "Beeswarm plot", "Non-overlapping packed points + summary bar", "beeswarm swarm points distribution", "plantgrowth", "anova", "compare", is_new = TRUE),
      entry("bar", "column", "Bar + individual points", "Summary bars overlaid with raw values", "bar column mean error points", "plantgrowth", "anova", "compare"),
      entry("box", "column", "Box & whiskers", "Median, IQR box, whiskers and points", "boxplot quartiles median outlier", "insectsprays", "kruskal", "compare"),
      entry("violin", "column", "Violin plot", "Mirrored density shape with median line", "violin kernel density shape", "chickwts", "anova", "compare"),
      entry("raincloud", "column", "Raincloud plot", "Half-violin density + box + raw points", "raincloud half violin jitter", "plantgrowth", "anova", "compare"),
      entry("ridgeline", "column", "Ridgeline plot", "Stacked horizontal density curves per group", "ridgeline joy horizontal density", "chickwts", "anova", "compare", is_new = TRUE),
      entry("ecdf", "column", "Cumulative (ECDF)", "Bin-free cumulative distribution step curves", "ecdf cumulative quantile step", "chickwts", NULL, "compare", is_new = TRUE),
      entry("lollipop", "column", "Lollipop plot", "Clean stems from baseline to group averages", "lollipop stem dot ranked horizontal", "plantgrowth", "anova", "compare", is_new = TRUE),
      entry("mean_err", "column", "Mean & error bar", "Clean summary symbols without raw points", "mean error ci sem sd", "plantgrowth", "anova", "compare"),
      entry("estimation", "column", "Estimation plot (Gardner-Altman)", "Raw values plus bootstrap 95% CI differences", "estimation bootstrap dabest effect size", "plantgrowth", "boot_diff", "estimate"),
      entry("boot_dist", "column", "Bootstrap histogram", "Resampled null/difference distribution", "bootstrap resample histogram", "plantgrowth", "boot_diff", "estimate"),
      entry("anova_diag", "column", "Residual diagnostics", "Residuals vs fitted & normal Q-Q panel", "residuals qq diagnostics assumptions", "plantgrowth", "anova", "compare")
    ),
    "Paired, repeated & change plots" = list(
      entry("before_after", "column", "Before-after lines", "Paired trajectories linking each subject", "before after paired slopegraph", "sleep", "paired_t", "compare", paired = TRUE),
      entry("dumbbell", "column", "Paired dumbbell", "Horizontal two-point change per subject", "dumbbell barbell horizontal paired baseline followup", "sleep", "paired_t", "compare", paired = TRUE, is_new = TRUE),
      entry("waterfall", "column", "Waterfall change plot", "Ordered individual % or absolute change bars", "waterfall oncology response delta increase decrease", "sleep", "paired_t", "compare", paired = TRUE, is_new = TRUE),
      entry("bland_altman", "column", "Bland-Altman agreement", "Method difference vs average with 95% LoA", "bland altman agreement method comparison bias", "sleep", "bland_altman", "agreement", paired = TRUE)
    ),
    "Two-factor & nested (SuperPlots)" = list(
      entry("grouped_dot", "grouped", "Grouped dots", "Two factors side by side with error bars", "grouped two factor dodged dot", "toothgrowth", "twoway_anova", "twoway"),
      entry("grouped_bar", "grouped", "Grouped bars", "Dodged summary bars across two factors", "grouped two factor bar chart", "toothgrowth", "twoway_anova", "twoway"),
      entry("grouped_box", "grouped", "Grouped boxes", "Two-factor boxplots side by side", "grouped two factor boxplot", "toothgrowth", "twoway_anova", "twoway"),
      entry("grouped_violin", "grouped", "Grouped violins", "Dodged density violins across two factors", "grouped two factor violin distribution", "toothgrowth", "twoway_anova", "twoway", is_new = TRUE),
      entry("actogram", "grouped", "Actogram (days stacked)", "Counts through the day, one row per day and one column per group", "actogram circadian activity sleep day panels dam ribbon", "daily_activity", NULL, NULL, is_new = TRUE),
      entry("grouped_heatmap", "grouped", "Factor \u00d7 factor tile heatmap", "Cell means and sample sizes as shaded tiles", "grouped heatmap matrix table summary", "toothgrowth", "twoway_anova", "twoway", is_new = TRUE),
      entry("interaction", "grouped", "Interaction profile", "Cell means joined to reveal factor interplay", "interaction profile two way", "toothgrowth", "twoway_anova", "twoway"),
      entry("rm_spaghetti", "grouped", "Trajectories (spaghetti)", "Individual repeated profiles + group mean", "spaghetti repeated longitudinal mixed", "chick_mixed", "twoway_rm", "twoway"),
      entry("superplot", "nested", "SuperPlot (sub-samples + units)", "Small technical replicates + bold unit means", "superplot nested biological replicates animal cell", "oxide", "mixed_model", "compare")
    ),
    "Relationships, curves & 2D density" = list(
      entry("scatter", "xy", "Scatter + linear fit", "Continuous X vs Y with regression line & CI", "scatter xy correlation linear regression", "trees", "linreg", "regression"),
      entry("loess", "xy", "Smooth LOESS trend", "Flexible local regression curve + 95% band", "loess smooth curve nonlinear spline", "trees", NULL, "regression", is_new = TRUE),
      entry("density_2d", "xy", "2D density contours", "Kernel contour bands + points for dense XY data", "density 2d contour kde flow", "trees", NULL, "regression", is_new = TRUE),
      entry("area", "xy", "Shaded area curve", "Line trajectory filled down to zero/baseline", "area ribbon curve auc time series", "trees", NULL, "regression", is_new = TRUE),
      entry("line", "xy", "Connected XY line", "Mean XY points joined in sequence", "connected line xy series time", "trees", NULL, "regression"),
      entry("spectrum", "xy", "Spectrum / chromatogram + peaks", "Continuous XY trace with automatic peak detection & callouts", "spectrum uv vis ms hplc chromatogram peak callout", "uvvis_spectrum", NULL, "regression", is_new = TRUE),
      entry("dual_y", "xy", "Dual Y-axis overlay", "Left & right independent-scale Y-axes + optional top X-axis", "dual y axis secondary axis fplc chromatography gradient", "fplc_dual_y", NULL, "regression", is_new = TRUE),
      entry("threshold_line", "xy", "Threshold-coloured line", "Line dynamically coloured by Y-value cut-off bands (pLDDT)", "threshold line plddt alphafold cutoff colour band", "alphafold_plddt", NULL, "regression", is_new = TRUE),
      entry("curve_fit", "xy", "Nonlinear curve fit", "Boltzmann Tm, Michaelis-Menten, Hill, exponential & 4PL fits", "nonlinear curve fit boltzmann tm mm hill exponential", "boltzmann_melt", NULL, "regression", is_new = TRUE),
      entry("dose_curve", "xy", "Dose-response curve (EC50)", "Log-X 4PL sigmoidal fit with EC50/IC50 mark", "dose response ic50 ec50 hill 4pl pharmacology", "puromycin", "dose_response", "dose_response")
    ),
    "Survival & time-to-event" = list(
      entry("km", "survival", "Kaplan-Meier survival", "Step curves + number-at-risk table & censoring", "kaplan meier survival logrank censor at risk", "lung", "km_logrank", "km"),
      entry("cum_incidence", "survival", "Cumulative incidence", "1 \u2212 survival event curve over follow-up", "cumulative incidence cif event risk", "lung", "km_logrank", "km"),
      entry("rmst", "survival", "RMST shaded curve", "Restricted mean survival area up to tau", "rmst restricted mean survival tau", "aml", "rmst", "rmst"),
      entry("reverse_km", "survival", "Follow-up (reverse KM)", "Median observation / censoring follow-up curve", "reverse km follow up median censoring", "lung", "reverse_km", "km")
    ),
    "Counts, contingency & proportions" = list(
      entry("grouped_bar", "contingency", "Grouped counts", "Dodged bars comparing category frequencies", "contingency grouped counts bar", "birthwt", "chisq", "association"),
      entry("stacked_bar", "contingency", "Stacked counts", "Total counts split by outcome category", "stacked bar counts contingency", "birthwt", "chisq", "association"),
      entry("percent_bar", "contingency", "100% stacked percent", "Relative outcome proportions summing to 100%", "percent bar proportion 100 stacked", "birthwt", "chisq", "association"),
      entry("balloon", "contingency", "Balloon / dot matrix", "Area-scaled bubbles encoding table counts", "balloon bubble dot matrix contingency", "birthwt", "chisq", "association", is_new = TRUE),
      entry("mosaic", "contingency", "Mosaic / Marimekko", "Joint widths and heights proportional to table", "mosaic marimekko contingency two way proportion", "birthwt", "chisq", "association", is_new = TRUE),
      entry("sankey", "contingency", "Sankey flow", "Flows from row categories to column categories, sized by counts", "sankey flow river contingency transition", "birthwt", "chisq", "association", is_new = TRUE),
      entry("prop_ci", "contingency", "Proportions + Wilson CI", "Outcome percentage trend with 95% intervals", "proportion wilson trend ci", "esoph_trend", "cochran_armitage", "trend")
    ),
    "Diagnostic tests, models & multivariable" = list(
      entry("roc", "column", "ROC curve (biomarker)", "Sensitivity vs 1\u2212specificity + Youden cut-off", "roc auc diagnostic biomarker cutoff", "pima", "roc", "roc"),
      entry("alluvial", "dataset", "Alluvial / Sankey (stages)", "Subjects flowing through 2+ categorical stages (e.g. stage at baseline \u2192 follow-up \u2192 outcome)", "alluvial sankey river flow stages transition categorical", "birthwt_reg", NULL, NULL, is_new = TRUE),
      entry("roc_compare", "dataset", "Compare two ROCs", "Overlay paired ROC curves with DeLong test", "roc compare delong two markers", "birthwt_reg", "roc_compare", "roc_compare"),
      entry("forest", "dataset", "Forest plot (OR / HR / beta)", "Adjusted regression effects with 95% CI", "forest plot regression odds hazard linear ratio", "birthwt_reg", "multi_linreg", "regression_multi"),
      entry("pred_prob", "dataset", "Predicted probability", "Logistic curve with 95% confidence ribbon", "predicted probability logistic curve", "birthwt_reg", "logistic", "regression_multi"),
      entry("reg_diag", "dataset", "Regression residuals & Q-Q", "Fitted residuals & normality diagnostic panels", "regression diagnostics residuals qq", "birthwt_reg", "multi_linreg", "regression_multi"),
      entry("pca_scores", "multivariable", "PCA scores (2D)", "Sample projection on PC1 vs PC2 + 95% ellipses", "pca scores clustering ellipse dimension", "iris", "pca", "pca"),
      entry("pca_biplot", "multivariable", "PCA biplot", "Sample scores overlaid with variable vectors", "pca biplot loadings arrows vectors", "iris", "pca", "pca"),
      entry("pca_scree", "multivariable", "Scree plot", "Variance & cumulative variance across PCs", "scree variance explained eigenvalues", "iris", "pca", "pca"),
      entry("pca_loadings", "multivariable", "PC1 variable loadings", "Diverging bars of top feature contributions", "pca loadings contributions top variables", "iris", "pca", "pca"),
      entry("volcano", "multivariable", "Volcano plot (omics)", "Log2 fold change vs \u2212log10(p) with repelled labels", "volcano omics differential fdr fold change", "metabolites", "volcano", "volcano"),
      entry("heatmap", "multivariable", "Clustered heatmap", "Dendrogram-clustered rows/columns with group bar", "heatmap cluster dendrogram z-score gene", "metabolites", NULL, "pca"),
      entry("corr_heatmap", "multivariable", "Correlation matrix heatmap", "Triangular or full Pearson/Spearman r grid", "correlation matrix heatmap pearson spearman", "iris", "cronbach_alpha", "pca"),
      entry("parallel", "multivariable", "Parallel coordinates", "Multi-variable sample profiles + group means", "parallel coordinates profile multivariable zscore", "iris", NULL, "pca", is_new = TRUE),
      entry("radar", "multivariable", "Radar / spider profile", "Multi-axis polar polygon comparing group profiles", "radar spider web polygon multivariable profile", "iris", NULL, "pca", is_new = TRUE)
    )
  )
}

# Flat lookup table keyed by "<type>:<graph>" for Start-page plot picking
plot_gallery_start_lookup <- function() {
  groups <- plot_gallery_start_meta()
  flat <- unlist(groups, recursive = FALSE, use.names = FALSE)
  stats::setNames(flat, vapply(flat, `[[`, "", "key"))
}

# Tailored pre-labelled blank starter table for any plot gallery item
template_for_plot <- function(graph, type = "column") {
  n10 <- rep(NA_real_, 10)
  n12 <- rep(NA_real_, 12)
  if (identical(type, "column")) {
    if (graph %in% c("before_after", "dumbbell", "waterfall")) {
      return(list(type = "column", paired = TRUE,
                  data = data.frame(Baseline = n10, `Follow-up` = n10, check.names = FALSE)))
    }
    if (identical(graph, "bland_altman")) return(template_for_test("bland_altman"))
    if (identical(graph, "roc")) return(template_for_test("roc"))
    return(list(type = "column", paired = FALSE,
                data = data.frame(Control = n10, `Group 2` = n10, `Group 3` = n10, check.names = FALSE)))
  }
  if (identical(type, "xy")) {
    if (identical(graph, "dose_curve")) return(template_for_test("dose_response"))
    if (identical(graph, "dual_y")) {
      return(list(type = "xy", paired = FALSE,
                  data = data.frame(Volume_mL = n10, `Absorbance (mAu)` = n10, `Buffer B (%)` = n10, check.names = FALSE)))
    }
    if (identical(graph, "spectrum")) {
      return(list(type = "xy", paired = FALSE,
                  data = data.frame(`Wavelength (nm)` = n10, Absorbance = n10, check.names = FALSE)))
    }
    if (identical(graph, "threshold_line")) {
      return(list(type = "xy", paired = FALSE,
                  data = data.frame(`Residue position` = n10, `Predicted LDDT (%)` = n10, check.names = FALSE)))
    }
    if (identical(graph, "curve_fit")) {
      return(list(type = "xy", paired = FALSE,
                  data = data.frame(`Temperature (C)` = n10, Signal = n10, check.names = FALSE)))
    }
    return(list(type = "xy", paired = FALSE, data = data.frame(X = n10, Y = n10, check.names = FALSE)))
  }
  if (identical(type, "grouped")) {
    if (identical(graph, "rm_spaghetti")) return(template_for_test("twoway_rm"))
    return(template_for_test("twoway_anova"))
  }
  if (identical(type, "contingency")) {
    if (identical(graph, "prop_ci")) return(template_for_test("cochran_armitage"))
    return(list(type = "contingency", paired = FALSE,
                data = data.frame(Group = c("Group 1", "Group 2", "Group 3"),
                                  `Category A` = rep(NA_real_, 3),
                                  `Category B` = rep(NA_real_, 3),
                                  `Category C` = rep(NA_real_, 3), check.names = FALSE)))
  }
  if (identical(type, "survival")) return(template_for_test("km_logrank"))
  if (identical(type, "nested")) return(template_for_test("mixed_model"))
  if (identical(type, "dataset")) {
    if (identical(graph, "roc_compare")) return(template_for_test("roc_compare"))
    if (identical(graph, "pred_prob")) return(template_for_test("logistic"))
    return(template_for_test("multi_linreg"))
  }
  if (identical(type, "multivariable")) {
    if (identical(graph, "volcano")) return(template_for_test("volcano"))
    return(list(type = "multivariable", paired = FALSE,
                data = data.frame(Group = rep("", 10), `Var 1` = n10, `Var 2` = n10,
                                  `Var 3` = n10, `Var 4` = n10, `Var 5` = n10, check.names = FALSE)))
  }
  empty_table(type)
}

# ---- Sankey / alluvial flows --------------------------------------------------------------------
# Alluvial (Sankey-style) plot of 2+ categorical stages. `d` holds one factor per stage (in
# order) and `w` the weight of each row (1 per subject, or a count). Each stage is a stacked bar of
# its categories; ribbons between neighbouring stages are sized by the number moving from one
# category to the next. Ribbons are coloured by the category on the first stage (colour_by =
# "first"), the last stage ("last") or the stage they leave ("source").
alluvial_layout <- function(d, w, key = NULL, gap = 0.03, bar_w = 0.18) {
  # key: colour of each row (e.g. its first-stage category); flows are split by key so every
  # ribbon keeps one colour along the whole path
  k <- ncol(d); tot <- sum(w); g <- gap * tot
  if (is.null(key)) key <- factor(rep("all", nrow(d)))
  bars <- list(); flows <- list(); base <- vector("list", k)
  for (s in seq_len(k)) {
    lv <- levels(d[[s]]); cnt <- vapply(lv, function(l) sum(w[d[[s]] == l]), 0)
    y0 <- numeric(length(lv)); cur <- 0
    for (i in seq_along(lv)) { y0[i] <- cur; cur <- cur + cnt[i] + if (cnt[i] > 0) g else 0 }
    base[[s]] <- stats::setNames(y0, lv)
    bars[[s]] <- data.frame(stage = s, cat = lv, ymin = y0, ymax = y0 + cnt, n = cnt, stringsAsFactors = FALSE)
  }
  for (s in seq_len(k - 1)) {
    tab <- stats::aggregate(w, list(from = d[[s]], to = d[[s + 1]], key = key), sum); tab <- tab[tab$x > 0, , drop = FALSE]
    out_ord <- order(as.integer(tab$from), as.integer(tab$to), as.integer(tab$key))
    in_ord <- order(as.integer(tab$to), as.integer(tab$from), as.integer(tab$key))
    out_pos <- base[[s]]; in_pos <- base[[s + 1]]; ya <- yb <- numeric(nrow(tab))
    for (i in out_ord) { f <- as.character(tab$from[i]); ya[i] <- out_pos[[f]]; out_pos[[f]] <- out_pos[[f]] + tab$x[i] }
    for (i in in_ord) { t <- as.character(tab$to[i]); yb[i] <- in_pos[[t]]; in_pos[[t]] <- in_pos[[t]] + tab$x[i] }
    flows[[s]] <- data.frame(stage = s, from = as.character(tab$from), to = as.character(tab$to), key = as.character(tab$key), n = tab$x,
                             y0a = ya, y1a = ya + tab$x, y0b = yb, y1b = yb + tab$x, stringsAsFactors = FALSE)
  }
  list(bars = do.call(rbind, bars), flows = do.call(rbind, flows), bar_w = bar_w, total = tot)
}

# Ribbon polygons (sigmoid edges) for alluvial flows
alluvial_ribbons <- function(fl, bar_w, n = 30) {
  if (is.null(fl) || !nrow(fl)) return(NULL)
  t <- seq(0, 1, length.out = n); sm <- t * t * (3 - 2 * t)
  do.call(rbind, lapply(seq_len(nrow(fl)), function(i) { r <- fl[i, ]
    xa <- r$stage + bar_w / 2; xb <- r$stage + 1 - bar_w / 2; x <- xa + (xb - xa) * t
    top <- r$y1a + (r$y1b - r$y1a) * sm; bot <- r$y0a + (r$y0b - r$y0a) * sm
    data.frame(id = i, x = c(x, rev(x)), y = c(top, rev(bot)), from = r$from, to = r$to, key = r$key, stage = r$stage, n = r$n) }))
}

plot_alluvial_df <- function(d, w, spec, stage_names = names(d), colour_by = "first") {
  d <- as.data.frame(lapply(d, function(v) { v <- as.character(v); v[is.na(v) | !nzchar(trimws(v))] <- "(missing)"; factor(v, levels = unique(c(sort(setdiff(unique(v), "(missing)")), if ("(missing)" %in% v) "(missing)"))) }),
                     check.names = FALSE, stringsAsFactors = FALSE)
  keep <- !is.na(w) & w > 0; d <- d[keep, , drop = FALSE]; w <- w[keep]
  if (ncol(d) < 2) stop("A Sankey / alluvial plot needs at least two categorical stages.", call. = FALSE)
  if (!length(w)) stop("No counts to draw.", call. = FALSE)
  col_stage <- if (identical(colour_by, "last")) ncol(d) else 1L
  key <- if (identical(colour_by, "source")) NULL else d[[col_stage]]
  lay <- alluvial_layout(d, w, key = key); rb <- alluvial_ribbons(lay$flows, lay$bar_w)
  if (identical(colour_by, "source")) { rb$colour <- rb$from; allv <- unique(unlist(lapply(d[-ncol(d)], levels)))
    cols <- stats::setNames(palette_colors(spec$palette, length(allv), spec$colors), allv); legend_name <- "Leaving" }
  else { rb$colour <- rb$key; lv <- levels(d[[col_stage]]); cols <- stats::setNames(palette_colors(spec$palette, length(lv), spec$colors), lv); legend_name <- stage_names[col_stage] }
  bars <- lay$bars; bars <- bars[bars$n > 0, , drop = FALSE]
  bars$xmin <- bars$stage - lay$bar_w / 2; bars$xmax <- bars$stage + lay$bar_w / 2
  bars$label <- sprintf("%s\n%s", bars$cat, format(round(bars$n), big.mark = ","))
  alpha <- max(0.25, min(0.85, 1 - (spec$bar_alpha %||% 0.35)))
  p <- ggplot2::ggplot()
  if (!is.null(rb)) p <- p + ggplot2::geom_polygon(data = rb, ggplot2::aes(x, y, group = id, fill = colour), alpha = alpha, colour = NA)
  p <- p + ggplot2::geom_rect(data = bars, ggplot2::aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax), fill = "#E9ECF2", colour = "#4B5563",
                              linewidth = (spec$line_width %||% 0.7) * 0.6) +
    ggplot2::geom_text(data = bars[bars$n >= 0.035 * lay$total, , drop = FALSE], ggplot2::aes(x = stage, y = (ymin + ymax) / 2, label = label),
                       size = (spec$base_size %||% 14) * 0.22, lineheight = 0.9, family = spec$font_family %||% "sans") +
    ggplot2::scale_fill_manual(values = cols, name = legend_name) +
    ggplot2::scale_x_continuous(breaks = seq_len(ncol(d)), labels = stage_names, expand = ggplot2::expansion(add = 0.3)) +
    ggplot2::scale_y_continuous(labels = NULL, breaks = NULL, expand = ggplot2::expansion(mult = c(0.01, 0.01))) +
    ggplot2::labs(x = spec$x_title %||% NULL, y = spec$y_title %||% NULL,
                  caption = sprintf("Bar heights and ribbon widths are proportional to the number of %s (total %s).", spec$alluvial_unit %||% "observations", format(round(lay$total), big.mark = ",")))
  p
}

# Sankey of a contingency table: rows -> columns, flows sized by the counts
plot_sankey_contingency <- function(tbl, spec) {
  m <- contingency_matrix(tbl)
  df <- expand.grid(Row = rownames(m), Column = colnames(m), stringsAsFactors = FALSE); df$n <- as.vector(m)
  d <- data.frame(a = factor(df$Row, levels = rownames(m)), b = factor(df$Column, levels = colnames(m)))
  nm <- names(tbl$data); stage <- c(if (length(nm)) nm[1] else "Rows", "Outcome")
  if (!is.null(tbl$col_title) && nzchar(tbl$col_title)) stage[2] <- tbl$col_title
  plot_alluvial_df(d, df$n, utils::modifyList(spec, list(alluvial_unit = "counts")), stage_names = stage, colour_by = spec$alluvial_colour %||% "first")
}

# Alluvial of a dataset table: one row per subject, chosen categorical columns as stages
alluvial_candidate_cols <- function(d) names(d)[vapply(d, function(v) { u <- length(unique(stats::na.omit(v))); u >= 2 && u <= 12 && (!is.numeric(v) || u <= 6) }, TRUE)]
plot_alluvial_dataset <- function(tbl, spec) {
  d <- tbl$data; cols <- intersect(spec$alluvial_cols %||% character(), names(d))
  if (length(cols) < 2) cols <- utils::head(alluvial_candidate_cols(d), 4)
  if (length(cols) < 2) stop("Choose at least two categorical columns (stages) for the alluvial plot.", call. = FALSE)
  plot_alluvial_df(d[cols], rep(1, nrow(d)), utils::modifyList(spec, list(alluvial_unit = "subjects")), stage_names = cols, colour_by = spec$alluvial_colour %||% "first")
}

# Actogram: counts through the day, one row per day and one column per group (ribbons), from a grouped table
# Time of day (h) | Group | Counts | Day (day, or date, in column 4). "Double" shows day d and d + 1 side by side (48 h).
plot_actogram <- function(tbl, spec) {
  l <- grouped_long(tbl)
  if (is.null(l$subject)) stop("An actogram needs a table with Time of day (h), Group, Counts and Day, with the day in column 4.", call. = FALSE)
  l$x <- suppressWarnings(as.numeric(as.character(l$A)))
  if (anyNA(l$x)) stop("The first column of an actogram table must hold the time of day as numbers (hours).", call. = FALSE)
  days <- levels(l$subject); lv <- levels(l$B); cols <- group_cols(spec, lv)
  if (isTRUE(spec$actogram_one_colour)) cols[] <- cols[[1L]]
  l$day <- as.integer(l$subject); nd <- length(days); double <- isTRUE(spec$actogram_double)
  if (double && nd > 1L) { second <- l[l$day > 1L, , drop = FALSE]; second$day <- second$day - 1L; second$x <- second$x + 24; l <- rbind(l, second); l <- l[l$day <= nd, , drop = FALSE] }
  l$day_lab <- factor(days[l$day], levels = days)
  cap <- suppressWarnings(as.numeric(spec$actogram_ymax)); if (!is.finite(cap) || cap <= 0) cap <- max(l$value, na.rm = TRUE)
  nm <- attr(l, "names_ab")
  p <- ggplot2::ggplot(l, ggplot2::aes(x = x, ymin = 0, ymax = pmin(value, cap), fill = B)) + ggplot2::geom_ribbon() +
    ggplot2::facet_grid(rows = ggplot2::vars(day_lab), cols = ggplot2::vars(B)) +
    ggplot2::scale_fill_manual(values = cols, guide = "none") + ggplot2::coord_cartesian(ylim = c(0, cap)) +
    ggplot2::scale_x_continuous(breaks = if (double) seq(0, 48, by = 12) else seq(0, 24, by = 6)) +
    ggplot2::labs(x = spec$x_title %||% "Time of day (h)", y = spec$y_title %||% nm[3])
  p
}
# applied after the theme (a complete theme would reset it): tight panels and readable day labels
actogram_theme <- function(p) p + ggplot2::theme(panel.spacing = ggplot2::unit(0.1, "lines"), strip.text.y = ggplot2::element_text(angle = 0))
