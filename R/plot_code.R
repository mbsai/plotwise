# Standalone reproducible ggplot2 script exporter ---------------------------------------
# Emits a self-contained .R script that reproduces the user's current Plotwise graph
# using standard CRAN packages (ggplot2, scales, survival, patchwork, ggrepel) and
# exact embedded data via exact_csv() / raw_string(), with zero dependency on Plotwise code.

pc_q <- function(x) paste(deparse(x, width.cutoff = 500L), collapse = "")

pc_embed_df <- function(name, df) {
  cls <- vapply(df, function(v) {
    if (is.integer(v)) "integer"
    else if (is.numeric(v)) "numeric"
    else if (is.logical(v)) "logical"
    else "character"
  }, character(1))
  sprintf("%s <- read.csv(text = %s, check.names = FALSE, stringsAsFactors = FALSE,\n                 colClasses = %s)",
          name, raw_string(exact_csv(df)), pc_q(unname(cls)))
}

pc_y_labels_expr <- function(fmt) {
  switch(fmt %||% "auto",
    comma = "scales::label_comma()",
    percent_prop = "scales::label_percent()",
    percent_raw = "function(x) ifelse(is.na(x), NA_character_, paste0(format(x, trim = TRUE, scientific = FALSE), '%'))",
    scientific = "scales::label_scientific()",
    sci_math = "function(x) { out <- vector('expression', length(x)); for (i in seq_along(x)) { v <- x[i]; if (!is.finite(v)) out[i] <- '' else if (v == 0) out[i] <- expression(0) else { ex <- floor(log10(abs(v))); mn <- signif(v / 10^ex, 3); if (abs(mn) >= 10) { mn <- mn / 10; ex <- ex + 1 }; out[[i]] <- bquote(.(mn) %*% 10^.(ex)) } }; out }",
    log10 = "scales::label_log(base = 10)",
    fold_log2 = "function(x) ifelse(is.finite(x), format(2^x, trim = TRUE, drop0trailing = TRUE, digits = 3), NA_character_)",
    "ggplot2::waiver()"
  )
}

pc_theme_expr <- function(spec, hide_legend = FALSE) {
  th <- spec$theme %||% "classic"
  bs <- spec$base_size %||% 14
  ff <- spec$font_family %||% "sans"
  thm <- switch(th,
    classic = sprintf("theme_classic(base_size = %s, base_family = %s)", pc_q(bs), pc_q(ff)),
    prism   = sprintf("theme_classic(base_size = %s, base_family = %s)", pc_q(bs), pc_q(ff)),
    light   = sprintf("theme_minimal(base_size = %s, base_family = %s)", pc_q(bs), pc_q(ff)),
    bw      = sprintf("theme_bw(base_size = %s, base_family = %s)", pc_q(bs), pc_q(ff)),
    minimal = sprintf("theme_minimal(base_size = %s, base_family = %s)", pc_q(bs), pc_q(ff)),
    journal = sprintf("theme_classic(base_size = %s, base_family = %s)", pc_q(bs * 0.85), pc_q(ff)),
    sprintf("theme_classic(base_size = %s, base_family = %s)", pc_q(bs), pc_q(ff)))
  ang <- spec$x_angle %||% 0
  lw <- if (identical(th, "prism")) max(0.9, (spec$line_width %||% 0.7) * 1.35) else (spec$line_width %||% 0.7)
  flw <- suppressWarnings(as.numeric(spec$frame_lwd %||% NA_real_))
  ax_lw <- if (length(flw) == 1L && is.finite(flw) && flw > 0) flw else lw
  lpos <- if (hide_legend) "none" else spec$legend_pos %||% "right"
  in_map <- list(inside_tr = c(1, 1), inside_tl = c(0, 1), inside_br = c(1, 0), inside_bl = c(0, 0))
  in_coord <- if (identical(lpos, "inside_custom")) {
    lx <- suppressWarnings(as.numeric(spec$legend_x %||% 0.96)); if (!is.finite(lx)) lx <- 0.96
    ly <- suppressWarnings(as.numeric(spec$legend_y %||% 0.96)); if (!is.finite(ly)) ly <- 0.96
    c(max(0, min(1, lx)), max(0, min(1, ly)))
  } else in_map[[lpos]]
  leg_bg <- if (isTRUE(spec$legend_frame)) {
    ", legend.background = element_rect(fill = grDevices::adjustcolor('white', 0.92), colour = '#0F172A', linewidth = 0.55)"
  } else if (!is.null(in_coord)) {
    ", legend.background = element_rect(fill = grDevices::adjustcolor('white', 0.86), colour = NA)"
  } else ""
  leg_lines <- if (!is.null(in_coord)) {
    sprintf("legend.position = 'inside', legend.position.inside = %s, legend.justification.inside = %s%s",
            pc_q(in_coord), pc_q(in_coord), leg_bg)
  } else {
    sprintf("legend.position = %s%s", pc_q(lpos), leg_bg)
  }
  tal <- c(left = 0, center = 0.5, right = 1)[[spec$title_align %||% "center"]] %||% 0.5
  grid_line <- switch(spec$grid %||% "auto",
    none = "    panel.grid = element_blank(),\n",
    y_major = "    panel.grid.major.y = element_line(colour = '#E2E8F0', linewidth = 0.45),\n    panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),\n",
    x_major = "    panel.grid.major.x = element_line(colour = '#E2E8F0', linewidth = 0.45),\n    panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),\n",
    xy_major = "    panel.grid.major = element_line(colour = '#E2E8F0', linewidth = 0.45),\n    panel.grid.minor = element_blank(),\n",
    xy_both = "    panel.grid.major = element_line(colour = '#E2E8F0', linewidth = 0.45),\n    panel.grid.minor = element_line(colour = '#F1F5F9', linewidth = 0.3),\n",
    if (identical(th, "light")) "    panel.grid.major.y = element_line(colour = '#E2E8F0', linewidth = 0.45),\n    panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),\n" else ""
  )
  brd_line <- switch(spec$panel_border %||% "auto",
    box = sprintf("    panel.border = element_rect(fill = NA, colour = '#0F172A', linewidth = %s),\n", pc_q(ax_lw)),
    axes = sprintf("    panel.border = element_blank(),\n    axis.line = element_line(linewidth = %s, colour = 'black'),\n", pc_q(ax_lw)),
    if (th %in% c("classic", "journal", "prism")) sprintf("    axis.line = element_line(linewidth = %s, colour = 'black'),\n", pc_q(ax_lw))
    else if (identical(th, "light")) sprintf("    axis.line.x = element_line(linewidth = %s, colour = '#334155'),\n    axis.line.y = element_blank(),\n", pc_q(ax_lw * 0.85))
    else ""
  )
  bg_col <- switch(spec$panel_bg %||% "white", subtle = "#F8FAFC", warm = "#FAF8F5", transparent = NA_character_, "white")
  bg_line <- if (!identical(spec$panel_bg %||% "white", "white")) sprintf("    panel.background = element_rect(fill = %s, colour = NA),\n", pc_q(bg_col)) else ""
  asp_val <- suppressWarnings(as.numeric(spec$aspect %||% NA))
  asp_line <- if (length(asp_val) == 1L && is.finite(asp_val) && asp_val > 0 && !identical(spec$graph_type, "radar")) sprintf("    aspect.ratio = %s,\n", pc_q(asp_val)) else ""
  radar_suffix <- if (identical(spec$graph_type, "radar")) {
    " +\n  theme(axis.line = element_blank(), axis.line.x = element_blank(), axis.line.y = element_blank(), axis.text = element_blank(), axis.text.x = element_blank(), axis.text.y = element_blank(), axis.ticks = element_blank(), axis.ticks.x = element_blank(), axis.ticks.y = element_blank(), axis.title = element_blank(), axis.title.x = element_blank(), axis.title.y = element_blank(), panel.grid = element_blank(), panel.grid.major = element_blank(), panel.grid.major.x = element_blank(), panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(), panel.border = element_blank())"
  } else ""
  minor_suffix <- if (isTRUE(spec$minor_ticks) && !identical(spec$graph_type, "radar")) {
    " +\n  guides(x = guide_axis(minor.ticks = TRUE), y = guide_axis(minor.ticks = TRUE)) +\n  theme(axis.minor.ticks.length = rel(0.5))"
  } else ""
  paste0(
    thm, " +\n  theme(\n",
    brd_line,
    grid_line,
    bg_line,
    asp_line,
    if (!identical(spec$graph_type, "radar")) sprintf("    axis.ticks = element_line(linewidth = %s, colour = 'black'),\n", pc_q(ax_lw)) else "",
    sprintf("    axis.title = element_text(size = %s, face = %s),\n",
            pc_q(bs * (spec$axis_title_scale %||% 1)), pc_q(if (isTRUE(spec$bold_titles %||% TRUE)) "bold" else "plain")),
    sprintf("    axis.text = element_text(colour = 'black', size = %s, face = %s),\n",
            pc_q(bs * 0.8 * (spec$axis_text_scale %||% 1)), pc_q(if (isTRUE(spec$bold_axis_text)) "bold" else "plain")),
    sprintf("    axis.text.x = element_text(angle = %s, hjust = %s, vjust = %s, margin = margin(t = %s)),\n",
            pc_q(ang), pc_q(if (ang > 0) 1 else 0.5), pc_q(if (ang > 0) 1 else 0.5), pc_q(spec$gap_ticks %||% 3)),
    sprintf("    axis.text.y = element_text(margin = margin(r = %s)),\n", pc_q(spec$gap_ticks %||% 3)),
    sprintf("    axis.title.x = element_text(margin = margin(t = %s)),\n", pc_q(spec$gap_title_x %||% 6)),
    sprintf("    axis.title.y = element_text(margin = margin(r = %s)),\n", pc_q(spec$gap_title_y %||% 6)),
    sprintf("    plot.title = element_text(hjust = %s, face = 'bold'),\n", pc_q(tal)),
    if (nzchar(trimws(spec$subtitle %||% ""))) sprintf("    plot.subtitle = element_text(hjust = %s, colour = '#475569'),\n", pc_q(tal)) else "",
    if (isFALSE(spec$show_caption)) "    plot.caption = element_blank(),\n"
    else sprintf("    plot.caption = element_text(size = %s, colour = 'grey40', hjust = %s),\n    plot.caption.position = 'plot',\n",
                 pc_q(bs * 0.65), pc_q(c(left = 0, center = 0.5, right = 1)[[spec$caption_align %||% "left"]])),
    sprintf("    %s\n  )", leg_lines),
    radar_suffix,
    minor_suffix
  )
}

pc_yscale_line <- function(spec, from_zero = FALSE) {
  lims <- c(spec$y_min %||% NA_real_, spec$y_max %||% NA_real_)
  lim_str <- if (all(is.na(lims))) "NULL" else pc_q(lims)
  labs_str <- pc_y_labels_expr(spec$y_num_fmt)
  hi_mult <- if (isTRUE(spec$show_values)) 0.14 else 0.05
  if (isTRUE(spec$y_log)) {
    sprintf("scale_y_log10(limits = %s, oob = scales::oob_keep, labels = %s)", lim_str, labs_str)
  } else if (isTRUE(spec$y_reverse)) {
    rlim_str <- if (all(is.na(lims))) "NULL" else pc_q(rev(lims))
    lo_exp <- if (from_zero && is.na(spec$y_min %||% NA_real_)) 0 else 0.05
    sprintf("scale_y_continuous(limits = %s, oob = scales::oob_keep, expand = expansion(mult = c(%s, %s)), labels = %s, transform = 'reverse')",
            rlim_str, hi_mult, lo_exp, labs_str)
  } else {
    lo_exp <- if (from_zero && is.na(spec$y_min %||% NA_real_)) 0 else 0.05
    brk <- if (identical(spec$y_num_fmt, "fold_log2")) ", breaks = function(l) seq(floor(l[1]), ceiling(l[2]), by = max(1, ceiling((ceiling(l[2]) - floor(l[1])) / 7)))" else ""
    sprintf("scale_y_continuous(limits = %s, oob = scales::oob_keep, expand = expansion(mult = c(%s, %s)), labels = %s%s)",
            lim_str, lo_exp, hi_mult, labs_str, brk)
  }
}

pc_xscale_line <- function(spec) {
  lims <- c(spec$x_min %||% NA_real_, spec$x_max %||% NA_real_)
  lim_str <- if (all(is.na(lims))) "NULL" else pc_q(lims)
  xlabs <- pc_y_labels_expr(spec$x_num_fmt)
  if (isTRUE(spec$x_log)) {
    sprintf("scale_x_log10(limits = %s, oob = scales::oob_keep, labels = %s)", lim_str, xlabs)
  } else if (isTRUE(spec$x_reverse)) {
    rlim_str <- if (all(is.na(lims))) "NULL" else pc_q(rev(lims))
    sprintf("scale_x_continuous(limits = %s, oob = scales::oob_keep, labels = %s, transform = 'reverse')", rlim_str, xlabs)
  } else if (!all(is.na(lims)) || !identical(spec$x_num_fmt %||% "auto", "auto")) {
    sprintf("scale_x_continuous(limits = %s, oob = scales::oob_keep, labels = %s)", lim_str, xlabs)
  } else NULL
}

pc_ref_lines <- function(spec) {
  out <- character()
  lt <- spec$ref_linetype %||% "dashed"
  if (!lt %in% c("dashed", "dotted", "solid")) lt <- "dashed"
  lw <- (spec$line_width %||% 0.7) * 0.85
  sz <- (spec$base_size %||% 14) * 0.24
  ff <- spec$font_family %||% "sans"
  bmin <- suppressWarnings(as.numeric(spec$yband_min %||% NA_real_))
  bmax <- suppressWarnings(as.numeric(spec$yband_max %||% NA_real_))
  if (length(bmin) == 1L && length(bmax) == 1L && is.finite(bmin) && is.finite(bmax) &&
      bmin != bmax && (!isTRUE(spec$y_log) || (bmin > 0 && bmax > 0))) {
    out <- c(out, sprintf("annotate('rect', xmin = -Inf, xmax = Inf, ymin = %s, ymax = %s, fill = '#64748B', alpha = 0.14)",
                          pc_q(min(bmin, bmax)), pc_q(max(bmin, bmax))))
  }
  hy <- suppressWarnings(as.numeric(spec$hline_y %||% NA_real_))
  if (length(hy) == 1L && is.finite(hy) && (!isTRUE(spec$y_log) || hy > 0)) {
    out <- c(out, sprintf("geom_hline(yintercept = %s, linetype = %s, colour = 'grey35', linewidth = %s)", pc_q(hy), pc_q(lt), pc_q(lw)))
    hlab <- trimws(spec$hline_label %||% "")
    if (nzchar(hlab)) {
      out <- c(out, sprintf("annotate('text', x = Inf, y = %s, label = %s, hjust = 1, vjust = -0.45, size = %s, family = %s, colour = 'grey25')",
                            pc_q(hy), pc_q(paste0(hlab, " ")), pc_q(sz), pc_q(ff)))
    }
  }
  vx <- suppressWarnings(as.numeric(spec$vline_x %||% NA_real_))
  if (length(vx) == 1L && is.finite(vx) && (!isTRUE(spec$x_log) || vx > 0)) {
    out <- c(out, sprintf("geom_vline(xintercept = %s, linetype = %s, colour = 'grey35', linewidth = %s)", pc_q(vx), pc_q(lt), pc_q(lw)))
    vlab <- trimws(spec$vline_label %||% "")
    if (nzchar(vlab)) {
      out <- c(out, sprintf("annotate('text', x = %s, y = Inf, label = %s, hjust = 0, vjust = 1.4, size = %s, family = %s, colour = 'grey25')",
                            pc_q(vx), pc_q(paste0(" ", vlab)), pc_q(sz), pc_q(ff)))
    }
  }
  anns <- spec$annotations
  if (length(anns)) {
    bs_a <- spec$base_size %||% 14
    for (a in anns) {
      if (!is.list(a)) next
      txt <- as.character(a$text %||% "")
      ax <- suppressWarnings(as.numeric(a$x %||% NA_real_))
      ay <- suppressWarnings(as.numeric(a$y %||% NA_real_))
      if (!nzchar(trimws(txt)) || !is.finite(ax) || !is.finite(ay)) next
      col <- if (!is.null(a$colour) && nzchar(a$colour)) a$colour else "#0F172A"
      sz_mul <- suppressWarnings(as.numeric(a$size %||% 1)); if (!is.finite(sz_mul) || sz_mul <= 0) sz_mul <- 1
      face <- if (isTRUE(a$bold)) "bold" else "plain"
      xto <- suppressWarnings(as.numeric(a$xto %||% NA_real_))
      yto <- suppressWarnings(as.numeric(a$yto %||% NA_real_))
      vj <- if (isTRUE(a$arrow) && is.finite(xto) && is.finite(yto)) -0.5 else 0.5     # same placement as build_plot()
      out <- c(out, sprintf("annotate('text', x = %s, y = %s, label = %s, colour = %s, vjust = %s, size = %s, fontface = %s, family = %s)",
                            pc_q(ax), pc_q(ay), pc_q(txt), pc_q(col), pc_q(vj), pc_q(bs_a * 0.27 * sz_mul), pc_q(face), pc_q(ff)))
      if (isTRUE(a$arrow) && is.finite(xto) && is.finite(yto)) {
        alt <- if (!is.null(a$linetype) && a$linetype %in% c("solid", "dashed", "dotted")) a$linetype else "dashed"
        out <- c(out, sprintf("annotate('segment', x = %s, y = %s, xend = %s, yend = %s, colour = %s, linetype = %s, linewidth = %s, arrow = grid::arrow(length = grid::unit(0.18, 'cm'), type = 'closed'))",
                              pc_q(ax), pc_q(ay), pc_q(xto), pc_q(yto), pc_q(col), pc_q(alt), pc_q((spec$line_width %||% 0.7) * 0.95)))
      }
    }
  }
  if (isTRUE(spec$panels) && identical(spec$.tbl_type, "grouped"))
    out <- c(out, "facet_wrap(vars(A), scales = 'free')", "labs(x = NULL)",
             "theme(axis.text.x = element_blank(), axis.ticks.x = element_blank(), strip.background = element_blank(), strip.text = element_text(face = 'bold', size = rel(1)))")
  if (flip_ok(spec)) out <- c(out, "coord_flip()")
  out
}

pc_bracket_df <- function(post, lv, ytop, ybot, spec, inset = 0.05) {
  if (!isTRUE(spec$sig_show) || is.null(post) || !nrow(post)) return(NULL)
  if (isTRUE(spec$sig_custom)) {
    keys <- sig_pair_keys(post)$keys
    sel <- spec$sig_pairs %||% character()
    post <- post[keys %in% sel, , drop = FALSE]
  }
  post <- post[post$group1 %in% lv & post$group2 %in% lv, , drop = FALSE]
  if (!nrow(post)) return(NULL)
  x1 <- match(post$group1, lv); x2 <- match(post$group2, lv); pv <- post$p_adj
  hide_ns <- if (isTRUE(spec$sig_custom)) FALSE else isTRUE(spec$sig_hide_ns)
  keep <- !is.na(x1) & !is.na(x2) & !is.na(pv)
  if (hide_ns) keep <- keep & pv < 0.05
  x1 <- x1[keep]; x2 <- x2[keep]; pv <- pv[keep]
  if (!length(pv)) return(NULL)
  lo <- pmin(x1, x2) + inset; hi <- pmax(x1, x2) - inset
  ord <- order(hi - lo, lo)
  rng <- max(ytop - ybot, abs(ytop) * 0.1, 1e-9)
  unit <- rng * 0.09
  step <- unit * (spec$sig_spacing %||% 1)
  ytop <- ytop + rng * (spec$sig_offset %||% 0)
  levels_used <- list()
  out <- vector("list", length(ord))
  for (idx in seq_along(ord)) {
    i <- ord[idx]; lvl <- 1L
    while (any(vapply(levels_used[[as.character(lvl)]] %||% list(), function(s) !(hi[i] < s[1] || lo[i] > s[2]), logical(1)))) lvl <- lvl + 1L
    levels_used[[as.character(lvl)]] <- c(levels_used[[as.character(lvl)]] %||% list(), list(c(lo[i], hi[i])))
    y <- ytop + unit * 0.7 + step * (lvl - 1L)
    lab <- if (identical(spec$sig_style, "stars")) p_stars(pv[i]) else paste0("p = ", fmt_p(pv[i]))
    out[[idx]] <- data.frame(
      x1 = lo[i], x2 = hi[i], y = y, y_bot = y - unit * 0.25,
      ymid = (lo[i] + hi[i]) / 2,
      y_txt = y + unit * (if (identical(spec$sig_style, "stars")) 0.12 else 0.35),
      label = lab, stringsAsFactors = FALSE
    )
  }
  do.call(rbind, out)
}

pc_bracket_lines <- function(br_df, spec) {
  if (is.null(br_df) || !nrow(br_df)) return(NULL)
  lw <- (spec$line_width %||% 0.7) * 0.8
  sz <- if (identical(spec$sig_style, "stars")) (spec$sig_size %||% 5) else (spec$sig_size %||% 5) * 0.7
  list(
    data_code = pc_embed_df("brackets", br_df),
    layers = c(
      sprintf("geom_segment(data = brackets, aes(x = x1, xend = x2, y = y, yend = y), inherit.aes = FALSE, linewidth = %s)", pc_q(lw)),
      sprintf("geom_segment(data = brackets, aes(x = x1, xend = x1, y = y_bot, yend = y), inherit.aes = FALSE, linewidth = %s)", pc_q(lw)),
      sprintf("geom_segment(data = brackets, aes(x = x2, xend = x2, y = y_bot, yend = y), inherit.aes = FALSE, linewidth = %s)", pc_q(lw)),
      sprintf("geom_text(data = brackets, aes(x = ymid, y = y_txt, label = label), inherit.aes = FALSE, size = %s, family = %s, vjust = 0.3)",
              pc_q(sz), pc_q(spec$font_family %||% "sans"))
    )
  )
}

# Generate a standalone ggplot2 R script reproducing the active graph
plot_script <- function(tbl, spec, result = NULL, opts = list(), format = "png") {
  spec <- merge_spec(default_spec(tbl$type), spec)
  spec$.tbl_type <- tbl$type   # pc_ref_lines() adds the panel split only for grouped tables
  if (!panel_split_ok(tbl, spec)) spec$panels <- FALSE
  cg <- tryCatch(colour_groups(tbl), error = function(e) NULL)
  if (length(cg)) spec$color_map <- stats::setNames(palette_colors(spec$palette, length(cg), spec$colors), cg)
  tbl <- apply_order(tbl, spec$group_order)
  gt <- spec$graph_type
  if (!gt %in% GRAPH_TYPES[[tbl$type]]) gt <- unname(GRAPH_TYPES[[tbl$type]][1])
  format <- match.arg(format, c("png", "tiff", "pdf", "svg"))

  ttl_expr <- paste0(
    sprintf("title = %s", pc_q(if (nzchar(spec$title %||% "")) spec$title else NULL)),
    if (nzchar(trimws(spec$subtitle %||% ""))) sprintf(", subtitle = %s", pc_q(spec$subtitle)) else "",
    if (nzchar(trimws(spec$caption_custom %||% ""))) sprintf(", caption = %s", pc_q(spec$caption_custom)) else ""
  )
  out_file <- paste0("plotwise_graph.", format)
  w <- max(1, spec$width %||% 5); h <- max(1, spec$height %||% 4); dpi <- min(1200, max(150, spec$dpi %||% 300))

  save_line <- switch(format,
    png  = sprintf("ggsave(%s, p, width = %s, height = %s, dpi = %s, device = 'png', bg = 'white')", pc_q(out_file), pc_q(w), pc_q(h), pc_q(dpi)),
    tiff = sprintf("ggsave(%s, p, width = %s, height = %s, dpi = %s, device = 'tiff', compression = 'lzw', bg = 'white')", pc_q(out_file), pc_q(w), pc_q(h), pc_q(dpi)),
    pdf  = sprintf("ggsave(%s, p, width = %s, height = %s, device = if (capabilities('cairo')) grDevices::cairo_pdf else 'pdf')", pc_q(out_file), pc_q(w), pc_q(h)),
    svg  = sprintf("ggsave(%s, p, width = %s, height = %s, device = svglite::svglite)", pc_q(out_file), pc_q(w), pc_q(h))
  )

  # Build body chunks per graph type
  libs <- c("library(ggplot2)", "library(scales)")
  setup <- character()
  plot_lines <- character()
  add_extra <- function(layers) if (length(layers)) paste0(" +\n  ", paste(layers, collapse = " +\n  ")) else ""

  # Case A: ANOVA / linear residual diagnostics (patchwork)
  if (gt %in% c("anova_diag", "reg_diag")) {
    libs <- c(libs, "library(patchwork)")
    if (gt == "anova_diag") {
      if (tbl$type == "column") {
        l <- column_long(tbl); fit <- stats::lm(value ~ group, data = l); sub_txt <- "One-way group model"
      } else {
        l <- grouped_long(tbl)
        if (identical(result$test, "twoway_log") && all(l$value > 0)) { l$value <- log10(l$value); sub_txt <- "Two-way model (log10 scale)" }
        else sub_txt <- "Two-way factorial model"
        fit <- twoway_fit(l)
      }
      d <- data.frame(fitted = stats::fitted(fit), resid = stats::residuals(fit), std = stats::rstandard(fit))
      d$q <- stats::qqnorm(d$std, plot.it = FALSE)$x
      cap <- sub_txt
    } else {
      reg_tests <- c("multi_linreg", "logistic", "multi_cox", "poisson_reg", "negbin_reg", "ordinal_reg")
      if (is.null(result) || !result$test %in% reg_tests) result <- run_analysis(tbl, "multi_linreg")
      fit <- result$extra$fit
      d <- data.frame(fitted = stats::fitted(fit), resid = stats::residuals(fit), std = stats::rstandard(fit))
      d$q <- stats::qqnorm(d$std, plot.it = FALSE)$x
      cap <- NULL
    }
    setup <- c(pc_embed_df("diag_df", d))
    bs <- spec$base_size %||% 14; ff <- spec$font_family %||% "sans"; ps <- (spec$point_size %||% 2.5) * 0.8
    plot_lines <- c(
      sprintf("base_thm <- theme_classic(base_size = %s, base_family = %s) + theme(plot.title = element_text(size = %s, face = 'bold', hjust = 0.5))",
              pc_q(bs), pc_q(ff), pc_q(bs)),
      sprintf("p1 <- ggplot(diag_df, aes(fitted, resid)) + geom_hline(yintercept = 0, linetype = 'dashed', colour = 'grey50') + geom_point(size = %s, alpha = 0.8) + labs(x = 'Fitted value', y = 'Residual', title = 'Residuals vs fitted') + base_thm", pc_q(ps)),
      sprintf("p2 <- ggplot(diag_df, aes(q, std)) + geom_abline(slope = 1, intercept = 0, linetype = 'dashed', colour = 'grey50') + geom_point(size = %s, alpha = 0.8) + labs(x = 'Theoretical quantile', y = 'Standardised residual', title = 'Normal Q-Q') + base_thm", pc_q(ps)),
      sprintf("p <- patchwork::wrap_plots(p1, p2, nrow = 1) + patchwork::plot_annotation(caption = %s, title = %s)",
              pc_q(cap), pc_q(if (nzchar(spec$title %||% "")) spec$title else NULL))
    )
  } else if (gt %in% c("dot", "beeswarm", "bar", "lollipop", "box", "violin", "raincloud", "ridgeline", "ecdf", "dumbbell", "waterfall", "mean_err", "before_after") &&
             tbl$type %in% c("column", "nested")) {
    ct <- if (tbl$type == "nested") { t2 <- units_to_column(tbl); t2$data <- t2$data[ord_levels(names(t2$data), spec$group_order)]; t2 } else tbl
    if (gt %in% c("before_after", "dumbbell")) ct$paired <- TRUE
    out_col <- switch(spec$outline_mode %||% "group", black = "black", custom = spec$outline_col %||% "#000000", NULL)
    col_arg <- if (!is.null(out_col)) sprintf(", colour = %s", pc_q(out_col)) else ""
    fa <- if (identical(spec$fill_style, "outline")) 0 else spec$bar_alpha %||% 0.35

    if (gt == "ridgeline") {
      long <- column_long(ct); lv <- levels(long$group); cols <- unname(group_cols(spec, lv)); ng <- length(lv)
      overlap <- spec$ridge_overlap %||% 1.4; xlog <- isTRUE(spec$x_log); overlay <- isTRUE(spec$ridge_overlay)
      dlist <- lapply(seq_along(lv), function(i) {
        vals <- long$value[long$group == lv[i]]; vals <- vals[is.finite(vals)]; if (xlog) vals <- vals[vals > 0]
        if (length(vals) < 2L || stats::sd(vals) == 0) { w <- max(abs(vals[1]) * 0.05, 0.25); xs <- seq(vals[1] - w, vals[1] + w, length.out = 40L); return(list(x = xs, y = stats::dnorm(xs, vals[1], w / 3), med = vals[1])) }
        if (xlog) { d0 <- stats::density(log10(vals)); list(x = 10^d0$x, y = d0$y, med = stats::median(vals)) } else { d0 <- stats::density(vals); list(x = d0$x, y = d0$y, med = stats::median(vals)) }
      })
      max_d <- max(unlist(lapply(dlist, function(d) max(d$y, na.rm = TRUE))), 1, na.rm = TRUE)
      polys <- do.call(rbind, lapply(seq_len(ng), function(i) { y0 <- if (overlay) 0 else ng - i + 1; d <- dlist[[i]]; hs <- if (overlay) d$y else (d$y / max_d) * (0.68 * overlap)
        data.frame(x = c(d$x[1], d$x, d$x[length(d$x)]), y = c(y0, y0 + hs, y0), group = lv[i], draw_grp = sprintf("%03d_%s", i, lv[i]), stringsAsFactors = FALSE) }))
      setup <- c(pc_embed_df("poly_df", polys), sprintf("poly_df$group <- factor(poly_df$group, levels = %s); poly_df$draw_grp <- factor(poly_df$draw_grp, levels = unique(poly_df$draw_grp))", pc_q(lv)), sprintf("cols <- %s", pc_q(cols)))
      layers <- c(sprintf("geom_polygon(alpha = %s, linewidth = %s%s)", pc_q(max(0.25, fa)), pc_q(spec$line_width), col_arg),
                  "scale_colour_manual(values = cols)", "scale_fill_manual(values = cols)",
                  if (overlay) "scale_y_continuous(expand = expansion(mult = c(0, 0.05)))" else sprintf("scale_y_continuous(breaks = seq_len(%d), labels = %s, expand = expansion(mult = c(0, 0.02)))", ng, pc_q(rev(lv))),
                  pc_ref_lines(spec), pc_xscale_line(spec),
                  sprintf("labs(x = %s, y = %s, colour = NULL, fill = NULL, %s)", pc_q(spec$x_title %||% "Value"), pc_q(spec$y_title %||% if (overlay) "Density" else ""), ttl_expr),
                  pc_theme_expr(spec))
      plot_lines <- paste0("p <- ggplot(poly_df, aes(x = x, y = y, group = draw_grp, fill = group, colour = group))", add_extra(layers))
    } else if (gt == "ecdf") {
      long <- column_long(ct); lv <- levels(long$group); cols <- unname(group_cols(spec, lv))
      setup <- c(pc_embed_df("df", long[, c("group", "value"), drop = FALSE]), sprintf("df$group <- factor(df$group, levels = %s)", pc_q(lv)), sprintf("cols <- %s", pc_q(cols)))
      layers <- c("geom_hline(yintercept = 0.5, linetype = 'dotted', colour = 'grey65')",
                  sprintf("stat_ecdf(geom = 'step', pad = FALSE, linewidth = %s)", pc_q(spec$line_width * 1.45)),
                  if (isTRUE(spec$show_points)) "geom_rug(sides = 'b', alpha = 0.5)",
                  "scale_colour_manual(values = cols)",
                  "scale_y_continuous(labels = scales::percent, limits = c(0, 1))",
                  pc_ref_lines(spec), pc_xscale_line(spec),
                  sprintf("labs(x = %s, y = %s, colour = NULL, %s)", pc_q(spec$x_title %||% "Value"), pc_q(spec$y_title %||% "Cumulative proportion"), ttl_expr),
                  pc_theme_expr(spec))
      plot_lines <- paste0("p <- ggplot(df, aes(x = value, colour = group))", add_extra(layers))
    } else if (gt == "dumbbell") {
      d <- ct$data; c1 <- names(d)[1]; c2 <- names(d)[2]; v1 <- suppressWarnings(as.numeric(d[[1]])); v2 <- suppressWarnings(as.numeric(d[[2]])); keep <- which(is.finite(v1) & is.finite(v2))
      df_seg <- data.frame(subj = sprintf("Subject %d", seq_along(keep)), v1 = v1[keep], v2 = v2[keep], delta = v2[keep] - v1[keep], stringsAsFactors = FALSE)
      ord <- switch(spec$dumbbell_sort %||% "delta", start = order(df_seg$v1), data = rev(seq_len(nrow(df_seg))), order(df_seg$delta))
      df_seg <- df_seg[ord, , drop = FALSE]; df_seg$subj <- factor(df_seg$subj, levels = df_seg$subj)
      pts <- rbind(data.frame(subj = as.character(df_seg$subj), val = df_seg$v1, grp = c1), data.frame(subj = as.character(df_seg$subj), val = df_seg$v2, grp = c2))
      cols <- unname(group_cols(spec, c(c1, c2)))
      setup <- c(pc_embed_df("df_seg", df_seg), pc_embed_df("pts", pts), sprintf("df_seg$subj <- factor(df_seg$subj, levels = %s); pts$subj <- factor(pts$subj, levels = %s); pts$grp <- factor(pts$grp, levels = %s); cols <- %s",
                 pc_q(levels(df_seg$subj)), pc_q(levels(df_seg$subj)), pc_q(c(c1, c2)), pc_q(cols)))
      layers <- c(sprintf("geom_segment(data = df_seg, aes(x = v1, xend = v2, y = subj, yend = subj), colour = 'grey60', linewidth = %s)", pc_q(spec$line_width * 1.35)),
                  sprintf("geom_point(data = pts, aes(x = val, y = subj, colour = grp), size = %s, alpha = %s, shape = %s)", pc_q(max(2.6, spec$point_size * 1.25)), pc_q(spec$point_alpha), pc_q(as.integer(spec$point_shape))),
                  "scale_colour_manual(values = cols)", pc_ref_lines(spec), pc_xscale_line(spec),
                  sprintf("labs(x = %s, y = %s, colour = NULL, %s)", pc_q(spec$x_title %||% "Value"), pc_q(spec$y_title %||% ""), ttl_expr),
                  pc_theme_expr(spec))
      plot_lines <- paste0("p <- ggplot()", add_extra(layers))
    } else if (gt == "waterfall") {
      d <- ct$data; mode <- spec$waterfall_mode %||% "pct"
      if (ncol(d) >= 2L && !identical(mode, "raw")) {
        v1 <- suppressWarnings(as.numeric(d[[1]])); v2 <- suppressWarnings(as.numeric(d[[2]])); keep <- which(is.finite(v1) & is.finite(v2))
        vals <- if (identical(mode, "pct") && all(v1[keep] != 0)) 100 * (v2[keep] - v1[keep]) / abs(v1[keep]) else v2[keep] - v1[keep]
      } else { v1 <- suppressWarnings(as.numeric(d[[1]])); keep <- which(is.finite(v1)); vals <- v1[keep] }
      ids <- sprintf("ID %d", seq_along(vals)); ord <- order(-vals)
      df_w <- data.frame(id = ids[ord], val = vals[ord], dir = ifelse(vals[ord] >= 0, "Increase", "Decrease"), stringsAsFactors = FALSE)
      cols <- unname(palette_colors(spec$palette, 2, spec$colors))
      setup <- c(pc_embed_df("df", df_w), sprintf("df$id <- factor(df$id, levels = %s); df$dir <- factor(df$dir, levels = c('Increase', 'Decrease')); cols <- %s", pc_q(df_w$id), pc_q(cols)))
      layers <- c(sprintf("geom_hline(yintercept = 0, colour = '#0F172A', linewidth = %s)", pc_q(spec$line_width * 0.9)),
                  sprintf("geom_col(width = %s, alpha = %s%s)", pc_q(min(0.9, spec$bar_width * 1.25)), pc_q(max(0.55, fa)), col_arg),
                  "scale_colour_manual(values = cols)", "scale_fill_manual(values = cols)",
                  pc_ref_lines(spec), pc_yscale_line(spec, from_zero = FALSE),
                  sprintf("labs(x = %s, y = %s, colour = NULL, fill = NULL, %s)", pc_q(spec$x_title %||% "Individual observations (ranked)"), pc_q(spec$y_title %||% "Change"), ttl_expr),
                  pc_theme_expr(spec))
      plot_lines <- paste0("p <- ggplot(df, aes(x = id, y = val, fill = dir, colour = dir))", add_extra(layers))
    } else {
    long <- column_long(ct); lv <- levels(long$group); cols <- unname(group_cols(spec, lv))
    sm <- do.call(rbind, lapply(lv, function(g) { b <- err_bounds(long$value[long$group == g], spec$center, spec$error)
      data.frame(group = g, center = b[["center"]], lo = b[["lo"]], hi = b[["hi"]], stringsAsFactors = FALSE) }))
    sig_shade <- gt == "bar" && isTRUE(spec$bar_sig_shade) && !identical(spec$fill_style, "pattern")
    if (sig_shade) sm$sig_grp <- unname(bar_sig_status(long, lv, result)[as.character(sm$group)])
    if (gt == "beeswarm") {
      sw_w <- max(0.16, min(0.40, (spec$jitter %||% 0.12) * 2.4))
      long$x_pos <- as.numeric(long$group)
      for (g in lv) { idx <- which(long$group == g); long$x_pos[idx] <- match(g, lv) + pw_beeswarm_offsets(long$value[idx], width = sw_w, log_y = isTRUE(spec$y_log)) }
      sm$gx <- seq_along(lv)
    }
    setup <- c(
      pc_embed_df("df", long[, intersect(c("group", "value", "subject", if (gt == "beeswarm") "x_pos"), names(long)), drop = FALSE]),
      sprintf("df$group <- factor(df$group, levels = %s)", pc_q(lv)),
      pc_embed_df("sm", sm),
      sprintf("sm$group <- factor(sm$group, levels = %s)", pc_q(lv)),
      if (sig_shade) "sm$sig_grp <- factor(sm$sig_grp, levels = c('Significant', 'Not significant'))",
      sprintf("cols <- %s", pc_q(cols))
    )

    ytop <- max(c(long$value, sm$hi), na.rm = TRUE); ybot <- min(c(long$value, sm$lo, if (gt %in% c("bar", "lollipop")) 0), na.rm = TRUE)
    layers <- character()
    if (gt == "bar") {
      if (sig_shade) {
        layers <- c(layers, sprintf("geom_col(data = sm, aes(x = group, y = center, fill = sig_grp), colour = '#0F172A', inherit.aes = FALSE, width = %s, linewidth = %s)",
                                    pc_q(spec$bar_width), pc_q(spec$line_width)))
      } else {
        layers <- c(layers, sprintf("geom_col(data = sm, aes(x = group, y = center, fill = group, colour = group), inherit.aes = FALSE, width = %s, linewidth = %s, alpha = %s%s)",
                                    pc_q(spec$bar_width), pc_q(spec$line_width), pc_q(fa), col_arg))
      }
    } else if (gt == "beeswarm") {
      if (isTRUE(spec$show_points %||% TRUE)) {
        layers <- c(layers, sprintf("geom_point(aes(x = x_pos, y = value, colour = group), size = %s, alpha = %s, shape = %s)",
                                    pc_q(spec$point_size), pc_q(spec$point_alpha), pc_q(as.integer(spec$point_shape))))
      }
      if (!identical(spec$error, "none")) layers <- c(layers, sprintf("geom_errorbar(data = sm, aes(x = gx, ymin = lo, ymax = hi), inherit.aes = FALSE, width = %s, linewidth = %s)", pc_q(spec$err_width), pc_q(spec$line_width)))
      layers <- c(layers, sprintf("geom_errorbar(data = sm, aes(x = gx, ymin = center, ymax = center), inherit.aes = FALSE, width = %s, linewidth = %s)", pc_q(spec$err_width * 2), pc_q(spec$line_width * 1.45)),
                  sprintf("scale_x_continuous(breaks = seq_along(%s), labels = %s, expand = expansion(add = c(0.55, 0.55)))", pc_q(lv), pc_q(lv)))
    } else if (gt == "lollipop") {
      sm$base_y <- if (isTRUE(spec$y_from_zero) && !isTRUE(spec$y_log)) 0 else min(c(sm$lo, sm$center), na.rm = TRUE)
      setup <- c(setup, sprintf("sm$base_y <- %s", pc_q(sm$base_y)))
      layers <- c(layers, sprintf("geom_segment(data = sm, aes(x = group, xend = group, y = base_y, yend = center, colour = group), inherit.aes = FALSE, linewidth = %s)", pc_q(spec$line_width * 1.6)))
      if (!identical(spec$error, "none")) layers <- c(layers, sprintf("geom_errorbar(data = sm, aes(x = group, ymin = lo, ymax = hi), inherit.aes = FALSE, width = %s, linewidth = %s)", pc_q(spec$err_width * 0.85), pc_q(spec$line_width)))
      layers <- c(layers, sprintf("geom_point(data = sm, aes(x = group, y = center, fill = group), inherit.aes = FALSE, shape = 21, size = %s, colour = '#0F172A')", pc_q(max(3.2, spec$point_size * 1.85))))
    } else if (gt == "box") {
      layers <- c(layers, sprintf("geom_boxplot(aes(colour = group, fill = group), width = %s, alpha = %s, linewidth = %s, outlier.shape = %s%s)",
                                  pc_q(spec$bar_width), pc_q(fa), pc_q(spec$line_width), if (isTRUE(spec$show_points)) "NA" else "19", col_arg))
    } else if (gt == "violin") {
      layers <- c(layers, sprintf("geom_violin(aes(colour = group, fill = group), trim = FALSE, alpha = %s, linewidth = %s, width = %s%s)",
                                  pc_q(fa), pc_q(spec$line_width), pc_q(spec$bar_width * 1.4), col_arg))
      layers <- c(layers, sprintf("stat_summary(fun = median, geom = 'crossbar', width = %s, linewidth = %s, colour = 'black')",
                                  pc_q(spec$bar_width * 0.5), pc_q(spec$line_width * 0.8)))
    } else if (gt == "raincloud") {
      sc_w <- 0.36 * ((spec$bar_width %||% 0.6) / 0.6)
      half_dfs <- lapply(seq_along(lv), function(i) {
        vals <- long$value[long$group == lv[i]]; vals <- vals[is.finite(vals)]
        if (isTRUE(spec$y_log)) vals <- vals[vals > 0]
        if (length(vals) < 2 || stats::sd(vals) == 0) return(NULL)
        dens <- if (isTRUE(spec$y_log)) { d0 <- stats::density(log10(vals)); list(x = 10^d0$x, y = d0$y) } else stats::density(vals)
        wmax <- max(dens$y, na.rm = TRUE); if (!is.finite(wmax) || wmax <= 0) return(NULL)
        xx <- i + 0.08 + (dens$y / wmax) * sc_w; yy <- dens$x
        data.frame(x = c(i + 0.08, xx, i + 0.08), y = c(yy[1], yy, yy[length(yy)]), group = lv[i], stringsAsFactors = FALSE)
      })
      half_df <- do.call(rbind, Filter(Negate(is.null), half_dfs))
      if (!is.null(half_df) && nrow(half_df)) {
        setup <- c(setup, pc_embed_df("half_df", half_df), sprintf("half_df$group <- factor(half_df$group, levels = %s)", pc_q(lv)))
        layers <- c(layers, sprintf("geom_polygon(data = half_df, aes(x = x, y = y, fill = group, colour = group), inherit.aes = FALSE, alpha = %s, linewidth = %s%s)",
                                    pc_q(fa), pc_q(spec$line_width), col_arg))
        ytop <- max(ytop, half_df$y, na.rm = TRUE); ybot <- min(ybot, half_df$y, na.rm = TRUE)
      }
      layers <- c(layers, sprintf("geom_boxplot(aes(x = as.numeric(group), y = value, group = group, colour = group, fill = group), width = %s, alpha = %s, linewidth = %s, outlier.shape = %s%s)",
                                  pc_q(min(0.18, spec$bar_width * 0.25)), pc_q(fa), pc_q(spec$line_width), if (isTRUE(spec$show_points)) "NA" else "19", col_arg))
      if (isTRUE(spec$show_points)) {
        layers <- c(layers, sprintf("geom_point(aes(x = as.numeric(group) - 0.18, y = value, colour = group), position = position_jitter(width = %s, height = 0, seed = 1), size = %s, alpha = %s, shape = %s)",
                                    pc_q(min(0.08, spec$jitter)), pc_q(spec$point_size), pc_q(spec$point_alpha), pc_q(as.integer(spec$point_shape))))
      }
      layers <- c(layers, sprintf("scale_x_continuous(breaks = seq_along(%s), labels = %s, expand = expansion(add = c(0.55, 0.55)))", pc_q(lv), pc_q(lv)))
    } else if (gt == "before_after") {
      layers <- c(layers,
        sprintf("geom_line(aes(group = subject), colour = 'grey55', linewidth = %s)", pc_q(spec$line_width * 0.8)),
        sprintf("geom_point(aes(colour = group), size = %s, alpha = %s, shape = %s)", pc_q(spec$point_size), pc_q(spec$point_alpha), pc_q(as.integer(spec$point_shape))),
        if (isTRUE(spec$ba_mean) && !identical(spec$error, "none"))
          sprintf("geom_errorbar(data = sm, aes(x = group, ymin = lo, ymax = hi), inherit.aes = FALSE, width = %s, linewidth = %s, colour = '#0F172A')", pc_q(spec$err_width * 0.7), pc_q(spec$line_width * 1.15)),
        if (isTRUE(spec$ba_mean)) c(
          sprintf("geom_line(data = sm, aes(x = as.numeric(group), y = center, group = 1), inherit.aes = FALSE, linewidth = %s, colour = '#0F172A')", pc_q(spec$line_width * 1.6)),
          sprintf("geom_point(data = sm, aes(x = group, y = center, fill = group), inherit.aes = FALSE, size = %s, shape = 21, colour = '#0F172A', stroke = 0.9)", pc_q(spec$point_size * 1.55))
        )
      )
    }

    if (gt %in% c("dot", "bar", "box", "violin") && isTRUE(spec$show_points)) {
      layers <- c(layers, sprintf("geom_point(aes(colour = group), position = position_jitter(width = %s, height = 0, seed = 1), size = %s, alpha = %s, shape = %s)",
                                  pc_q(spec$jitter), pc_q(spec$point_size), pc_q(spec$point_alpha), pc_q(as.integer(spec$point_shape))))
    }
    if (gt %in% c("bar", "dot", "mean_err") && !identical(spec$error, "none")) {
      if (gt == "bar" && isTRUE(spec$err_upper)) {
        setup <- c(setup, "sm$u_lo <- ifelse(sm$center >= 0, sm$center, sm$lo); sm$u_hi <- ifelse(sm$center >= 0, sm$hi, sm$center); sm$cap <- ifelse(sm$center >= 0, sm$hi, sm$lo)")
        layers <- c(layers,
          sprintf("geom_linerange(data = sm, aes(x = group, ymin = u_lo, ymax = u_hi), inherit.aes = FALSE, linewidth = %s)", pc_q(spec$line_width)),
          sprintf("geom_errorbar(data = sm, aes(x = group, ymin = cap, ymax = cap), inherit.aes = FALSE, width = %s, linewidth = %s)", pc_q(spec$err_width), pc_q(spec$line_width)))
      } else {
        layers <- c(layers, sprintf("geom_errorbar(data = sm, aes(x = group, ymin = lo, ymax = hi), inherit.aes = FALSE, width = %s, linewidth = %s)",
                                    pc_q(spec$err_width), pc_q(spec$line_width)))
      }
    }
    if (gt == "bar" && isTRUE(spec$bar_connect) && nrow(sm) >= 2L) {
      layers <- c(layers, sprintf("geom_line(data = sm, aes(x = as.numeric(group), y = center, group = 1), inherit.aes = FALSE, colour = %s, linewidth = %s)",
                                  pc_q(spec$bar_connect_col %||% "#DC2626"), pc_q((spec$line_width %||% 0.7) * 1.15)))
    }
    if (gt == "mean_err") {
      layers <- c(layers, sprintf("geom_point(data = sm, aes(x = group, y = center, colour = group), inherit.aes = FALSE, size = %s, shape = %s)",
                                  pc_q(spec$point_size * 1.6), pc_q(as.integer(spec$point_shape))))
    } else if (gt == "dot") {
      layers <- c(layers, sprintf("geom_errorbar(data = sm, aes(x = group, ymin = center, ymax = center), inherit.aes = FALSE, width = %s, linewidth = %s)",
                                  pc_q(spec$err_width * 2), pc_q(spec$line_width * 1.4)))
    }

    if (sig_shade) {
      layers <- c(layers, "scale_colour_manual(values = cols, guide = 'none')", "scale_fill_manual(values = c('Significant' = '#595959', 'Not significant' = '#D1D5DB'), name = NULL)")
    } else {
      layers <- c(layers, "scale_colour_manual(values = cols)")
      if (gt %in% c("bar", "lollipop", "box", "violin", "raincloud") || (gt == "before_after" && isTRUE(spec$ba_mean))) layers <- c(layers, "scale_fill_manual(values = cols)")
    }

    br <- pc_bracket_lines(pc_bracket_df(result$posthoc, lv, ytop, ybot, spec), spec)
    if (!is.null(br)) { setup <- c(setup, br$data_code); layers <- c(layers, br$layers) }

    layers <- c(layers, pc_ref_lines(spec),
      sprintf("labs(x = %s, y = %s, colour = NULL, fill = NULL, %s)", pc_q(spec$x_title %||% ""), pc_q(spec$y_title %||% "Value"), ttl_expr),
      pc_yscale_line(spec, from_zero = gt %in% c("bar", "lollipop") && isTRUE(spec$y_from_zero)),
      pc_theme_expr(spec))

    base_aes <- if (gt == "raincloud") "ggplot(df, aes(x = as.numeric(group), y = value))" else if (gt == "beeswarm") "ggplot(df, aes(x = x_pos, y = value))" else "ggplot(df, aes(x = group, y = value))"
    plot_lines <- paste0("p <- ", base_aes, add_extra(layers))
    }
  } else if (tbl$type == "xy" && gt %in% c("scatter", "loess", "density_2d", "area", "line", "spectrum", "dual_y", "threshold_line", "curve_fit")) {
    l <- xy_long(tbl); lv <- levels(l$series); cols <- unname(group_cols(spec, lv))
    use_shapes <- isTRUE(spec$vary_shapes)
    use_lt <- isTRUE(spec$custom_linetypes)
    sh_map <- unname(rep_len(BW_SHAPES, length(lv)))
    lt_map <- unname(xy_series_linetypes(spec, lv))
    if (gt == "spectrum") {
      agg <- stats::aggregate(y ~ series + x, data = l, FUN = mean); agg <- agg[order(agg$series, agg$x), , drop = FALSE]
      setup <- c(pc_embed_df("df", agg), sprintf("df$series <- factor(df$series, levels = %s)", pc_q(lv)), sprintf("cols <- %s", pc_q(cols)),
                 if (use_lt) sprintf("lts <- %s", pc_q(lt_map)), if (use_shapes) sprintf("shs <- %s", pc_q(sh_map)))
      layers <- c(
        if (use_lt) sprintf("geom_line(aes(linetype = series), linewidth = %s)", pc_q((spec$line_width %||% 0.7) * 1.1)) else sprintf("geom_line(linewidth = %s)", pc_q((spec$line_width %||% 0.7) * 1.1)),
        if (isTRUE(spec$show_points)) { if (use_shapes) sprintf("geom_point(aes(shape = series), size = %s, alpha = %s)", pc_q((spec$point_size %||% 2.5) * 0.75), pc_q(spec$point_alpha)) else sprintf("geom_point(size = %s, alpha = %s, shape = %s)", pc_q((spec$point_size %||% 2.5) * 0.75), pc_q(spec$point_alpha), pc_q(as.integer(spec$point_shape))) }
      )
      if (isTRUE(spec$peak_auto %||% TRUE)) {
        sr_pk <- if (length(lv) <= 3L) lv else lv[1]
        pks <- do.call(rbind, Filter(Negate(is.null), lapply(sr_pk, function(sr) {
          sub <- agg[agg$series == sr, , drop = FALSE]
          pk <- detect_spectrum_peaks(sub$x, sub$y, max_peaks = spec$peak_n %||% 5L, min_prom = spec$peak_prom %||% 0.05)
          if (!nrow(pk)) return(NULL)
          pk$lbl <- sprintf("%s, %s", vapply(pk$x, fmt_num, "", mode = "auto"), vapply(pk$y, fmt_num, "", mode = "auto"))
          pk
        })))
        if (!is.null(pks) && nrow(pks)) {
          ysp <- diff(range(agg$y, na.rm = TRUE)); if (!is.finite(ysp) || ysp <= 0) ysp <- 1
          pks$y_end <- pks$y + ysp * 0.03; pks$y_top <- pks$y + ysp * 0.14
          setup <- c(setup, pc_embed_df("peaks_df", pks))
          if (isTRUE(spec$peak_arrow %||% TRUE)) {
            layers <- c(layers,
              sprintf("geom_segment(data = peaks_df, aes(x = x, xend = x, y = y_top, yend = y_end), inherit.aes = FALSE, linetype = 'dashed', colour = '#0F172A', arrow = grid::arrow(length = grid::unit(0.15, 'cm'), type = 'closed'))"),
              sprintf("geom_text(data = peaks_df, aes(x = x, y = y_top + %s, label = lbl), inherit.aes = FALSE, vjust = 0, size = %s)", pc_q(ysp * 0.03), pc_q((spec$base_size %||% 14) * 0.24)))
          } else {
            layers <- c(layers, sprintf("geom_text(data = peaks_df, aes(x = x, y = y, label = lbl), inherit.aes = FALSE, vjust = -0.7, size = %s)", pc_q((spec$base_size %||% 14) * 0.24)))
          }
        }
      }
      layers <- c(layers, "scale_colour_manual(values = cols, name = NULL)",
                  if (use_lt) "scale_linetype_manual(values = lts, name = NULL)",
                  if (use_shapes && isTRUE(spec$show_points)) "scale_shape_manual(values = shs, name = NULL)",
                  pc_ref_lines(spec), sprintf("labs(x = %s, y = %s, colour = NULL, linetype = NULL, shape = NULL, %s)", pc_q(spec$x_title %||% names(tbl$data)[1]), pc_q(spec$y_title %||% if (length(lv) == 1L) lv[1] else "Signal"), ttl_expr),
                  pc_yscale_line(spec), pc_xscale_line(spec), pc_theme_expr(spec, hide_legend = length(lv) == 1L))
      plot_lines <- paste0("p <- ggplot(df, aes(x = x, y = y, colour = series))", add_extra(layers))
    } else if (gt == "dual_y") {
      d <- tbl$data; x <- suppressWarnings(as.numeric(d[[1]]))
      y_idx <- which(vapply(d[-1], function(col) sum(is.finite(suppressWarnings(as.numeric(col)))) > 0, logical(1))) + 1L
      nm1 <- names(d)[y_idx[1]]; y1 <- suppressWarnings(as.numeric(d[[y_idx[1]]]))
      has_y2 <- length(y_idx) >= 2L
      if (has_y2) { nm2 <- names(d)[y_idx[2]]; y2 <- suppressWarnings(as.numeric(d[[y_idx[2]]])) }
      else { m1 <- max(abs(y1[is.finite(y1)]), na.rm = TRUE); if (!is.finite(m1) || m1 <= 0) m1 <- 1; nm2 <- "% of maximum"; y2 <- 100 * y1 / m1 }
      r1 <- range(y1[is.finite(y1)]); if (diff(r1) <= 0) r1 <- r1 + c(-0.5, 0.5)
      l1 <- if (is.finite(spec$y_min %||% NA_real_)) spec$y_min else r1[1]; u1 <- if (is.finite(spec$y_max %||% NA_real_)) spec$y_max else r1[2]
      r2 <- range(y2[is.finite(y2)]); if (diff(r2) <= 0) r2 <- r2 + c(-0.5, 0.5)
      l2 <- if (is.finite(spec$y2_min %||% NA_real_)) spec$y2_min else r2[1]; u2 <- if (is.finite(spec$y2_max %||% NA_real_)) spec$y2_max else r2[2]
      y2_sc <- l1 + (y2 - l2) * (u1 - l1) / (u2 - l2)
      dcols <- unname(group_cols(spec, c(nm1, nm2))); c1 <- dcols[1]; c2 <- if (length(dcols) >= 2L) dcols[2] else "#059669"
      ok1 <- is.finite(x) & is.finite(y1); ok2 <- is.finite(x) & is.finite(y2_sc)
      df1 <- data.frame(x = x[ok1], y = y1[ok1], series = nm1, stringsAsFactors = FALSE)
      df2 <- if (has_y2) data.frame(x = x[ok2], y = y2_sc[ok2], series = nm2, stringsAsFactors = FALSE) else NULL
      lt2 <- if ((spec$y2_linetype %||% "dotted") %in% unname(LINE_TYPES)) spec$y2_linetype else "dotted"
      y2t <- if (nzchar(trimws(spec$y2_title %||% ""))) spec$y2_title else nm2
      setup <- c(pc_embed_df("df1", df1), if (has_y2) pc_embed_df("df2", df2),
                 sprintf("c1 <- %s; c2 <- %s", pc_q(c1), pc_q(c2)))
      layers <- c(
        sprintf("geom_line(linewidth = %s)", pc_q((spec$line_width %||% 0.7) * 1.15)),
        if (has_y2) sprintf("geom_line(data = df2, linewidth = %s)", pc_q((spec$line_width %||% 0.7) * 1.15)),
        if (has_y2) sprintf("scale_colour_manual(values = %s, name = NULL)", pc_q(stats::setNames(c(c1, c2), c(nm1, nm2)))) else sprintf("scale_colour_manual(values = %s, guide = 'none')", pc_q(stats::setNames(c1, nm1))),
        if (has_y2) sprintf("scale_linetype_manual(values = %s, name = NULL)", pc_q(stats::setNames(c("solid", lt2), c(nm1, nm2)))) else sprintf("scale_linetype_manual(values = %s, guide = 'none')", pc_q(stats::setNames("solid", nm1))),
        sprintf("scale_y_continuous(limits = %s, oob = scales::oob_keep, labels = %s, sec.axis = sec_axis(~ %s + (. - %s) * (%s - %s) / (%s - %s), name = %s))",
                pc_q(c(l1, u1)), pc_y_labels_expr(spec$y_num_fmt), pc_q(l2), pc_q(l1), pc_q(u2), pc_q(l2), pc_q(u1), pc_q(l1), pc_q(y2t)),
        pc_ref_lines(spec), pc_xscale_line(spec),
        sprintf("labs(x = %s, y = %s, colour = NULL, linetype = NULL, %s)", pc_q(spec$x_title %||% names(d)[1]), pc_q(spec$y_title %||% nm1), ttl_expr),
        pc_theme_expr(spec, hide_legend = !has_y2),
        "theme(axis.title.y.left = element_text(colour = c1), axis.text.y.left = element_text(colour = c1), axis.title.y.right = element_text(colour = c2), axis.text.y.right = element_text(colour = c2))"
      )
      plot_lines <- paste0("p <- ggplot(df1, aes(x = x, y = y, colour = series, linetype = series))", add_extra(layers))
    } else if (gt == "threshold_line") {
      sub <- l[l$series == lv[1], , drop = FALSE]; agg <- stats::aggregate(y ~ x, data = sub, FUN = mean); agg <- agg[order(agg$x), , drop = FALSE]
      if (identical(spec$thresh_preset %||% "plddt", "plddt")) { brks <- c(50, 70, 90); tcols <- c("#FF7D45", "#FFDB13", "#65CBF3", "#0053D6") }
      else {
        brks <- sort(unique(stats::na.omit(suppressWarnings(as.numeric(strsplit(spec$thresh_breaks %||% "50, 70, 90", ",")[[1]])))))
        tc_raw <- trimws(strsplit(spec$thresh_cols %||% "#FF7D45, #FFDB13, #65CBF3, #0053D6", ",")[[1]]); tc_raw <- tc_raw[nzchar(tc_raw)]
        tcols <- rep_len(if (length(tc_raw)) tc_raw else PALETTES$Classic, length(brks) + 1L)
      }
      bnames <- if (!length(brks)) "All values" else c(paste0("< ", brks[1]), if (length(brks) > 1L) vapply(seq_len(length(brks) - 1L), function(k) paste0(brks[k], "\u2013", brks[k + 1L]), ""), paste0("> ", brks[length(brks)]))
      segs <- split_threshold_segments(agg$x, agg$y, brks); segs$band <- bnames[segs$band_idx]
      setup <- c(pc_embed_df("segs", segs), sprintf("segs$band <- factor(segs$band, levels = %s)", pc_q(rev(bnames))),
                 sprintf("bcols <- %s", pc_q(stats::setNames(tcols[seq_along(bnames)], bnames))))
      layers <- c(sprintf("geom_segment(aes(x = x0, y = y0, xend = x1, yend = y1, colour = band), linewidth = %s, lineend = 'round')", pc_q((spec$line_width %||% 0.7) * 1.35)),
                  "scale_colour_manual(values = bcols, drop = FALSE, name = NULL)", pc_ref_lines(spec),
                  sprintf("labs(x = %s, y = %s, colour = NULL, %s)", pc_q(spec$x_title %||% names(tbl$data)[1]), pc_q(spec$y_title %||% lv[1]), ttl_expr),
                  pc_yscale_line(spec), pc_xscale_line(spec), pc_theme_expr(spec))
      plot_lines <- paste0("p <- ggplot(segs)", add_extra(layers))
    } else if (gt == "curve_fit") {
      p_cf <- plot_curve_fit(tbl, spec)
      # Embed pre-fitted smooth curves extracted cleanly from plot_curve_fit layers
      cdfs <- Filter(function(df) is.data.frame(df) && all(c("x", "y", "series") %in% names(df)) && nrow(df) == 200L, lapply(p_cf$layers, `[[`, "data"))
      cdf <- if (length(cdfs)) do.call(rbind, cdfs) else NULL
      setup <- c(pc_embed_df("df", l), sprintf("df$series <- factor(df$series, levels = %s)", pc_q(lv)),
                 if (!is.null(cdf)) c(pc_embed_df("curve_df", cdf), sprintf("curve_df$series <- factor(curve_df$series, levels = %s)", pc_q(lv))),
                 sprintf("cols <- %s", pc_q(cols)))
      layers <- c(sprintf("geom_point(size = %s, alpha = %s, shape = %s)", pc_q(spec$point_size), pc_q(spec$point_alpha), pc_q(as.integer(spec$point_shape))),
                  if (!is.null(cdf)) sprintf("geom_line(data = curve_df, aes(x, y, colour = series), inherit.aes = FALSE, linewidth = %s)", pc_q((spec$line_width %||% 0.7) * 1.25)),
                  "scale_colour_manual(values = cols, name = NULL)", pc_ref_lines(spec),
                  sprintf("labs(x = %s, y = %s, colour = NULL, %s)", pc_q(spec$x_title %||% names(tbl$data)[1]), pc_q(spec$y_title %||% if (length(lv) == 1L) lv[1] else "Response"), ttl_expr),
                  pc_yscale_line(spec), pc_xscale_line(spec), pc_theme_expr(spec, hide_legend = length(lv) == 1L))
      plot_lines <- paste0("p <- ggplot(df, aes(x = x, y = y, colour = series))", add_extra(layers))
    } else {
      if (gt == "area") {
        agg <- stats::aggregate(y ~ series + x, data = l, FUN = mean); agg <- agg[order(agg$series, agg$x), , drop = FALSE]
        agg$ymin <- if (isTRUE(spec$y_from_zero) && min(agg$y, na.rm = TRUE) >= 0) 0 else min(agg$y, na.rm = TRUE)
        setup <- c(pc_embed_df("df", agg), sprintf("df$series <- factor(df$series, levels = %s)", pc_q(lv)), sprintf("cols <- %s", pc_q(cols)))
        layers <- c(sprintf("geom_ribbon(aes(ymin = ymin, ymax = y), alpha = %s, colour = NA)", pc_q(spec$bar_alpha %||% 0.35)),
                    sprintf("geom_line(linewidth = %s)", pc_q(spec$line_width * 1.25)),
                    if (isTRUE(spec$show_points)) sprintf("geom_point(size = %s, alpha = %s, shape = %s)", pc_q(spec$point_size), pc_q(spec$point_alpha), pc_q(as.integer(spec$point_shape))))
      } else if (gt == "density_2d") {
        setup <- c(pc_embed_df("df", l), sprintf("df$series <- factor(df$series, levels = %s)", pc_q(lv)), sprintf("cols <- %s", pc_q(cols)))
        layers <- c(if (length(lv) == 1L && !identical(spec$fill_style, "outline")) "geom_density_2d_filled(alpha = 0.75, contour_var = 'ndensity')" else "geom_density_2d()",
                    if (isTRUE(spec$show_points %||% TRUE)) sprintf("geom_point(size = %s, alpha = %s, shape = %s)", pc_q(spec$point_size), pc_q(spec$point_alpha), pc_q(as.integer(spec$point_shape))),
                    if (isTRUE(spec$fit_line)) sprintf("geom_smooth(method = 'lm', formula = y ~ x, se = %s, linewidth = %s, alpha = 0.14)", pc_q(isTRUE(spec$fit_ci)), pc_q(spec$line_width)))
      } else if (gt == "loess") {
        setup <- c(pc_embed_df("df", l), sprintf("df$series <- factor(df$series, levels = %s)", pc_q(lv)), sprintf("cols <- %s", pc_q(cols)))
        use_lo <- length(table(l$series)) > 0L && min(table(l$series)) >= 5L
        layers <- c(if (isTRUE(spec$show_points %||% TRUE)) sprintf("geom_point(size = %s, alpha = %s, shape = %s)", pc_q(spec$point_size), pc_q(spec$point_alpha), pc_q(as.integer(spec$point_shape))),
                    if (use_lo) sprintf("geom_smooth(method = 'loess', formula = y ~ x, span = %s, se = %s, linewidth = %s, alpha = 0.18)", pc_q(spec$loess_span %||% 0.75), pc_q(isTRUE(spec$fit_ci)), pc_q(spec$line_width * 1.25))
                    else sprintf("geom_smooth(method = 'lm', formula = y ~ x, se = %s, linewidth = %s, alpha = 0.18)", pc_q(isTRUE(spec$fit_ci)), pc_q(spec$line_width * 1.25)))
      } else if (gt == "line") {
        setup <- c(pc_embed_df("df", l), sprintf("df$series <- factor(df$series, levels = %s)", pc_q(lv)), sprintf("cols <- %s", pc_q(cols)),
                   if (use_shapes) sprintf("shs <- %s", pc_q(sh_map)), if (use_lt) sprintf("lts <- %s", pc_q(lt_map)))
        layers <- c(
          if (use_lt) sprintf("stat_summary(aes(linetype = series), fun = mean, geom = 'line', linewidth = %s)", pc_q(spec$line_width)) else sprintf("stat_summary(fun = mean, geom = 'line', linewidth = %s)", pc_q(spec$line_width)),
          if (use_shapes) sprintf("stat_summary(aes(shape = series), fun = mean, geom = 'point', size = %s)", pc_q(spec$point_size)) else sprintf("stat_summary(fun = mean, geom = 'point', size = %s, shape = %s)", pc_q(spec$point_size), pc_q(as.integer(spec$point_shape)))
        )
      } else {
        setup <- c(pc_embed_df("df", l), sprintf("df$series <- factor(df$series, levels = %s)", pc_q(lv)), sprintf("cols <- %s", pc_q(cols)),
                   if (use_shapes) sprintf("shs <- %s", pc_q(sh_map)))
        layers <- c(
          if (use_shapes) sprintf("geom_point(aes(shape = series), size = %s, alpha = %s)", pc_q(spec$point_size), pc_q(spec$point_alpha)) else sprintf("geom_point(size = %s, alpha = %s, shape = %s)", pc_q(spec$point_size), pc_q(spec$point_alpha), pc_q(as.integer(spec$point_shape))),
          if (isTRUE(spec$fit_line)) sprintf("geom_smooth(method = 'lm', formula = y ~ x, se = %s, linewidth = %s, alpha = 0.15)",
                                             pc_q(isTRUE(spec$fit_ci)), pc_q(spec$line_width))
        )
      }
      layers <- c(layers,
                  if (gt == "density_2d" && length(lv) == 1L && !identical(spec$fill_style, "outline")) c("scale_colour_manual(values = cols)", "scale_fill_viridis_d(option = 'mako', direction = -1, guide = 'none')") else "scale_colour_manual(values = cols, aesthetics = c('colour', 'fill'), name = NULL)",
                  if (use_shapes && gt %in% c("line", "scatter")) "scale_shape_manual(values = shs, name = NULL)",
                  if (use_lt && gt == "line") "scale_linetype_manual(values = lts, name = NULL)",
                  pc_ref_lines(spec),
                  sprintf("labs(x = %s, y = %s, colour = NULL, fill = NULL, %s)",
                          pc_q(spec$x_title %||% names(tbl$data)[1]),
                          pc_q(spec$y_title %||% if (length(lv) == 1L) lv[1] else "Y"), ttl_expr),
                  pc_yscale_line(spec, from_zero = gt == "area" && isTRUE(spec$y_from_zero)), pc_xscale_line(spec), pc_theme_expr(spec, hide_legend = length(lv) == 1L))
      plot_lines <- paste0("p <- ggplot(df, aes(x = x, y = y, colour = series", if (gt == "density_2d" && length(lv) == 1L) "))" else ", fill = series))", add_extra(layers))
    }
  } else if (tbl$type == "xy" && gt == "dose_curve") {
    res <- if (!is.null(result) && identical(result$test, "dose_response")) result else tryCatch(run_dose(tbl, list(), 0.05), error = function(e) NULL)
    pr <- dose_prep(tbl, res$extra$scale %||% "auto"); l <- pr$data; conc <- pr$scale == "conc"; lv <- levels(l$series)
    tx <- function(v) if (conc) 10^v else v
    sm <- do.call(rbind, lapply(split(l, list(l$series, l$lx), drop = TRUE), function(d) {
      b <- err_bounds(d$y, spec$center, spec$error)
      data.frame(series = as.character(d$series[1]), xval = tx(d$lx[1]), center = b[["center"]], lo = b[["lo"]], hi = b[["hi"]], n = nrow(d), stringsAsFactors = FALSE)
    }))
    raw_df <- data.frame(series = as.character(l$series), xval = tx(l$lx), y = l$y, stringsAsFactors = FALSE)
    cd <- if (!is.null(res) && length(res$extra$fits)) do.call(rbind, lapply(names(res$extra$fits), function(sr) {
      f <- res$extra$fits[[sr]]; xr <- range(l$lx[l$series == sr]); gx <- seq(xr[1] - 0.2, xr[2] + 0.2, length.out = 200)
      data.frame(xval = tx(gx), y = stats::predict(f, newdata = data.frame(x = gx, lx = gx)), series = sr, stringsAsFactors = FALSE)
    })) else NULL
    setup <- c(pc_embed_df("raw_df", raw_df), pc_embed_df("sm", sm), sprintf("cols <- %s", pc_q(unname(group_cols(spec, lv)))))
    layers <- c(
      if (isTRUE(spec$show_points) && any(sm$n > 1)) sprintf("geom_point(data = raw_df, aes(xval, y, colour = series), alpha = 0.35, size = %s, shape = 16)", pc_q(spec$point_size * 0.7)),
      if (!identical(spec$error, "none") && any(sm$n > 1)) sprintf("geom_errorbar(aes(ymin = lo, ymax = hi), width = %s, linewidth = %s)", pc_q(if (conc) 0.06 else 0.06 * diff(range(l$lx))), pc_q(spec$line_width)),
      sprintf("geom_point(size = %s, shape = %s)", pc_q(spec$point_size * 1.2), pc_q(as.integer(spec$point_shape)))
    )
    if (!is.null(cd)) {
      setup <- c(setup, pc_embed_df("curve_df", cd))
      layers <- c(layers, sprintf("geom_line(data = curve_df, aes(xval, y, colour = series), linewidth = %s)", pc_q(spec$line_width * 1.3)))
    }
    xlim <- c(spec$x_min %||% NA_real_, spec$x_max %||% NA_real_)
    layers <- c(layers, "scale_colour_manual(values = cols)", pc_ref_lines(spec),
      if (conc) sprintf("scale_x_log10(limits = %s, oob = scales::oob_keep)", if (all(is.na(xlim))) "NULL" else pc_q(xlim)) else pc_xscale_line(spec),
      pc_yscale_line(spec),
      sprintf("labs(x = %s, y = %s, colour = NULL, %s)", pc_q(spec$x_title %||% names(tbl$data)[1]), pc_q(spec$y_title %||% "Response"), ttl_expr),
      pc_theme_expr(spec, hide_legend = length(lv) == 1L))
    plot_lines <- paste0("p <- ggplot(sm, aes(xval, center, colour = series))", add_extra(layers))
  } else if (tbl$type == "grouped") {
    l <- grouped_long(tbl); la <- levels(l$A); lb <- levels(l$B); nm <- attr(l, "names_ab"); cols <- unname(group_cols(spec, lb))
    if (identical(gt, "grouped_heatmap")) {
      cells <- do.call(rbind, lapply(split(l, list(l$A, l$B), drop = TRUE), function(d) {
        b <- err_bounds(d$value, spec$center, "sd")
        data.frame(A = as.character(d$A[1]), B = as.character(d$B[1]), center = b[["center"]], n = nrow(d), stringsAsFactors = FALSE)
      }))
      cells$lbl <- vapply(seq_len(nrow(cells)), function(i) sprintf("%s\n(n=%d)", fmt_num(cells$center[i], mode = "auto"), cells$n[i]), "")
      setup <- c(pc_embed_df("cells", cells), sprintf("cells$A <- factor(cells$A, levels = %s); cells$B <- factor(cells$B, levels = %s)", pc_q(rev(la)), pc_q(lb)))
      layers <- c("geom_tile(colour = 'white', linewidth = 0.9)",
                  if (identical(spec$hm_palette, "viridis")) "scale_fill_viridis_c(name = 'Mean')" else "scale_fill_gradient(low = '#EFF6FF', high = '#1D4ED8', name = 'Mean')",
                  if (!isFALSE(spec$show_values %||% TRUE)) sprintf("geom_text(aes(label = lbl), size = %s, colour = '#0F172A')", pc_q((spec$base_size %||% 14) * 0.24)),
                  sprintf("labs(x = %s, y = %s, %s)", pc_q(spec$x_title %||% nm[2]), pc_q(spec$y_title %||% nm[1]), ttl_expr),
                  pc_theme_expr(spec))
      plot_lines <- paste0("p <- ggplot(cells, aes(B, A, fill = center))", add_extra(layers))
    } else if (identical(gt, "actogram")) {
      if (is.null(l$subject)) stop("An actogram needs a table with Time of day (h), Group, Counts and Day, with the day in column 4.", call. = FALSE)
      xh <- suppressWarnings(as.numeric(as.character(l$A))); days <- levels(l$subject); lvb <- levels(l$B); cols_use <- unname(group_cols(spec, lvb))
      if (isTRUE(spec$actogram_one_colour)) cols_use[] <- cols_use[[1L]]
      dd <- data.frame(x = xh, day = as.integer(l$subject), B = as.character(l$B), value = l$value, stringsAsFactors = FALSE); nd <- length(days); double <- isTRUE(spec$actogram_double)
      if (double && nd > 1L) { sec <- dd[dd$day > 1L, , drop = FALSE]; sec$day <- sec$day - 1L; sec$x <- sec$x + 24; dd <- rbind(dd, sec); dd <- dd[dd$day <= nd, , drop = FALSE] }
      cap <- suppressWarnings(as.numeric(spec$actogram_ymax)); if (!is.finite(cap) || cap <= 0) cap <- max(dd$value, na.rm = TRUE)
      setup <- c(pc_embed_df("df", dd), sprintf("df$B <- factor(df$B, levels = %s)", pc_q(lvb)), sprintf("df$day <- factor(%s[df$day], levels = %s)", pc_q(days), pc_q(days)), sprintf("cols <- %s", pc_q(cols_use)))
      layers <- c(sprintf("geom_ribbon(aes(ymin = 0, ymax = pmin(value, %s)))", pc_q(cap)), "facet_grid(rows = vars(day), cols = vars(B))",
                  "scale_fill_manual(values = cols, guide = 'none')", sprintf("coord_cartesian(ylim = c(0, %s))", pc_q(cap)),
                  sprintf("scale_x_continuous(breaks = %s)", if (double) "seq(0, 48, by = 12)" else "seq(0, 24, by = 6)"),
                  sprintf("labs(x = %s, y = %s, %s)", pc_q(spec$x_title %||% "Time of day (h)"), pc_q(spec$y_title %||% nm[3]), ttl_expr),
                  pc_theme_expr(spec), "theme(panel.spacing = unit(0.1, 'lines'), strip.text.y = element_text(angle = 0))")
      plot_lines <- paste0("p <- ggplot(df, aes(x = x, fill = B))", add_extra(layers))
    } else if (identical(gt, "rm_spaghetti")) {
      st <- grouped_rm_structure(l)
      swap_ab <- st$kind == "mixed" && identical(st$within, "B")
      sm <- do.call(rbind, lapply(split(l, list(l$A, l$B), drop = TRUE), function(d) {
        b <- err_bounds(d$value, spec$center, spec$error)
        data.frame(A = as.character(d$A[1]), B = as.character(d$B[1]), center = b[["center"]], lo = b[["lo"]], hi = b[["hi"]], stringsAsFactors = FALSE)
      }))
      if (swap_ab) {
        lv_col <- la; cols_use <- unname(group_cols(spec, lv_col)); x_lab <- nm[2]; col_lab <- nm[1]
        x_lv <- lb; sm$x_val <- sm$B; l$x_val <- as.character(l$B); sm$col_grp <- sm$A; l$col_grp <- as.character(l$A)
        l$traj_id <- if (!is.null(l$subject)) as.character(l$subject) else NULL
      } else {
        lv_col <- lb; cols_use <- unname(group_cols(spec, lv_col)); x_lab <- nm[1]; col_lab <- nm[2]
        x_lv <- la; sm$x_val <- sm$A; l$x_val <- as.character(l$A); sm$col_grp <- sm$B; l$col_grp <- as.character(l$B)
        l$traj_id <- if (!is.null(l$subject)) as.character(interaction(l$subject, l$B)) else NULL
      }
      num_x <- if (isTRUE(spec$rm_numeric_x)) parse_numeric_levels(x_lv) else NULL
      if (!is.null(num_x)) {
        sm$x_val <- num_x[match(as.character(sm$x_val), x_lv)]
        l$x_val  <- num_x[match(as.character(l$x_val), x_lv)]
        x_span <- max(1e-6, diff(range(num_x)))
        pd_code <- sprintf("position_dodge(width = %s)", pc_q(x_span * 0.015))
        err_w <- x_span * 0.025
      } else {
        pd_code <- "position_dodge(width = 0.12)"
        err_w <- 0.08
      }
      df_out <- l[, intersect(c("x_val", "col_grp", "value", "traj_id"), names(l)), drop = FALSE]
      sm_out <- sm[, c("x_val", "col_grp", "center", "lo", "hi"), drop = FALSE]
      setup <- c(
        pc_embed_df("df", df_out),
        if (is.null(num_x)) sprintf("df$x_val <- factor(df$x_val, levels = %s)", pc_q(x_lv)),
        sprintf("df$col_grp <- factor(df$col_grp, levels = %s)", pc_q(lv_col)),
        pc_embed_df("sm", sm_out),
        if (is.null(num_x)) sprintf("sm$x_val <- factor(sm$x_val, levels = %s)", pc_q(x_lv)),
        sprintf("sm$col_grp <- factor(sm$col_grp, levels = %s)", pc_q(lv_col)),
        sprintf("cols <- %s", pc_q(cols_use))
      )
      band <- isTRUE(spec$rm_band)
      layers <- c(
        if (band && !identical(spec$error, "none")) "geom_ribbon(aes(ymin = lo, ymax = hi, fill = col_grp, group = col_grp), alpha = 0.18, colour = NA, show.legend = FALSE)",
        if (band) "scale_fill_manual(values = cols)",
        if (band) NULL else if (!is.null(l$subject)) sprintf("geom_line(data = df, aes(x = x_val, y = value, colour = col_grp, group = traj_id), linewidth = %s, alpha = 0.28, inherit.aes = FALSE)", pc_q(spec$line_width * 0.6))
        else if (isTRUE(spec$show_points)) sprintf("geom_point(data = df, aes(x = x_val, y = value, colour = col_grp), size = %s, alpha = 0.35, inherit.aes = FALSE)", pc_q(spec$point_size * 0.75)),
        sprintf("geom_line(linewidth = %s, position = %s)", pc_q(spec$line_width * 1.5), if (band) "\"identity\"" else pd_code),
        if (!band) sprintf("geom_point(size = %s, shape = %s, position = %s)", pc_q(spec$point_size * 1.6), pc_q(as.integer(spec$point_shape)), pd_code),
        if (!identical(spec$error, "none") && !band) sprintf("geom_errorbar(aes(ymin = lo, ymax = hi), width = %s, linewidth = %s, position = %s)", pc_q(err_w), pc_q(spec$line_width), pd_code),
        if (!is.null(num_x) && !(band && length(num_x) > 12L)) sprintf("scale_x_continuous(breaks = %s, labels = %s)", pc_q(num_x), pc_q(x_lv)),
        "scale_colour_manual(values = cols)",
        pc_ref_lines(spec),
        sprintf("labs(x = %s, y = %s, colour = %s, %s)", pc_q(spec$x_title %||% x_lab), pc_q(spec$y_title %||% nm[3]), pc_q(col_lab), ttl_expr),
        pc_yscale_line(spec, from_zero = FALSE),
        pc_theme_expr(spec)
      )
      plot_lines <- paste0("p <- ggplot(sm, aes(x = x_val, y = center, colour = col_grp, group = col_grp))", add_extra(layers))
    } else {
    sm <- do.call(rbind, lapply(split(l, list(l$A, l$B), drop = TRUE), function(d) {
      b <- err_bounds(d$value, spec$center, spec$error)
      data.frame(A = as.character(d$A[1]), B = as.character(d$B[1]), center = b[["center"]], lo = b[["lo"]], hi = b[["hi"]], stringsAsFactors = FALSE)
    }))
    setup <- c(
      pc_embed_df("df", l[, intersect(c("A", "B", "value", "subject"), names(l)), drop = FALSE]),
      sprintf("df$A <- factor(df$A, levels = %s); df$B <- factor(df$B, levels = %s)", pc_q(la), pc_q(lb)),
      pc_embed_df("sm", sm),
      sprintf("sm$A <- factor(sm$A, levels = %s); sm$B <- factor(sm$B, levels = %s)", pc_q(la), pc_q(lb)),
      sprintf("cols <- %s", pc_q(cols))
    )
    layers <- switch(gt,
      interaction = c(
        sprintf("geom_line(data = sm, aes(A, center, group = B, colour = B), inherit.aes = FALSE, linewidth = %s)", pc_q(spec$line_width * 1.3)),
        sprintf("geom_errorbar(data = sm, aes(A, ymin = lo, ymax = hi, colour = B), inherit.aes = FALSE, width = %s, linewidth = %s)", pc_q(spec$err_width * 0.7), pc_q(spec$line_width)),
        sprintf("geom_point(data = sm, aes(A, center, colour = B), inherit.aes = FALSE, size = %s)", pc_q(spec$point_size * 1.3))
      ),
      grouped_bar = c(
        sprintf("geom_col(data = sm, aes(A, center, fill = B, colour = B), inherit.aes = FALSE, position = position_dodge(0.8), width = %s, alpha = %s)", pc_q(spec$bar_width), pc_q(spec$bar_alpha)),
        sprintf("geom_errorbar(data = sm, aes(A, ymin = lo, ymax = hi, group = B), inherit.aes = FALSE, position = position_dodge(0.8), width = %s, linewidth = %s)", pc_q(spec$err_width), pc_q(spec$line_width))
      ),
      grouped_box = sprintf("geom_boxplot(aes(fill = B, colour = B), position = position_dodge(0.8), width = %s, alpha = %s)", pc_q(spec$bar_width), pc_q(spec$bar_alpha)),
      grouped_violin = c(
        sprintf("geom_violin(aes(fill = B, colour = B), position = position_dodge(0.8), width = 0.74, trim = FALSE, alpha = %s)", pc_q(spec$bar_alpha)),
        "stat_summary(aes(group = B), fun = median, geom = 'point', shape = 95, size = 5, colour = 'black', position = position_dodge(0.8), show.legend = FALSE)"
      ),
      c(
        sprintf("geom_point(aes(colour = B), position = position_dodge(0.8), size = %s, alpha = %s)", pc_q(spec$point_size), pc_q(spec$point_alpha)),
        sprintf("geom_errorbar(data = sm, aes(A, ymin = lo, ymax = hi, group = B), inherit.aes = FALSE, position = position_dodge(0.8), width = %s, linewidth = %s)", pc_q(spec$err_width), pc_q(spec$line_width))
      )
    )
    layers <- c(layers, "scale_colour_manual(values = cols)", "scale_fill_manual(values = cols)", pc_ref_lines(spec),
      sprintf("labs(x = %s, y = %s, colour = %s, fill = %s, %s)", pc_q(spec$x_title %||% nm[1]), pc_q(spec$y_title %||% nm[3]), pc_q(nm[2]), pc_q(nm[2]), ttl_expr),
      pc_yscale_line(spec, from_zero = gt == "grouped_bar" && isTRUE(spec$y_from_zero)), pc_theme_expr(spec))
    plot_lines <- paste0("p <- ggplot(df, aes(A, value))", add_extra(layers))
    }
  } else if (tbl$type == "survival") {
    libs <- c(libs, "library(survival)")
    l <- survival_long(tbl); lv <- levels(l$group); cols <- unname(group_cols(spec, lv))
    km_y <- if (isTRUE(spec$km_percent %||% TRUE)) 100 else 1
    setup <- c(
      pc_embed_df("df", data.frame(time = l$time, event = l$event, group = as.character(l$group), stringsAsFactors = FALSE)),
      sprintf("df$group <- factor(df$group, levels = %s)", pc_q(lv)),
      if (gt == "reverse_km") "df$ev_use <- 1L - df$event" else "df$ev_use <- df$event",
      "fit <- survival::survfit(survival::Surv(time, ev_use) ~ group, data = df)",
      sprintf("grp_n <- if (is.null(fit$strata)) length(fit$time) else fit$strata\ngrp_lbls <- if (is.null(names(fit$strata))) %s else gsub('^group=', '', names(fit$strata))", pc_q(lv[1])),
      sprintf("curve_df <- data.frame(time = fit$time, surv = %s * %s, lo = %s * %s, hi = %s * %s, group = rep(grp_lbls, grp_n), stringsAsFactors = FALSE)",
              if (gt == "cum_incidence") "(1 - fit$surv)" else "fit$surv", pc_q(km_y),
              if (gt == "cum_incidence") "(1 - fit$upper)" else "fit$lower", pc_q(km_y),
              if (gt == "cum_incidence") "(1 - fit$lower)" else "fit$upper", pc_q(km_y)),
      sprintf("zrows <- lapply(unique(curve_df$group), function(g) data.frame(time = 0, surv = %s, lo = %s, hi = %s, group = g, stringsAsFactors = FALSE))",
              pc_q(if (gt == "cum_incidence") 0 else km_y), pc_q(if (gt == "cum_incidence") 0 else km_y), pc_q(if (gt == "cum_incidence") 0 else km_y)),
      "curve_df <- rbind(do.call(rbind, zrows), curve_df)",
      sprintf("curve_df$group <- factor(curve_df$group, levels = %s)", pc_q(lv)),
      sprintf("cols <- %s", pc_q(cols))
    )
    layers <- c(
      if (isTRUE(spec$km_ci)) "geom_ribbon(aes(ymin = lo, ymax = hi, fill = group), alpha = 0.15, colour = NA, stat = 'identity')",
      sprintf("geom_step(linewidth = %s)", pc_q(spec$line_width * 1.4)),
      "scale_colour_manual(values = cols, aesthetics = c('colour', 'fill'))",
      pc_ref_lines(spec),
      pc_xscale_line(spec),
      sprintf("scale_y_continuous(limits = c(0, %s), expand = expansion(mult = c(0, 0.03)))", pc_q(km_y * 1.02)),
      sprintf("labs(x = %s, y = %s, colour = NULL, fill = NULL, %s)",
              pc_q(spec$x_title %||% names(tbl$data)[1]),
              pc_q(spec$y_title %||% if (gt == "cum_incidence") "Cumulative incidence" else if (km_y == 100) "Survival (%)" else "Survival probability"), ttl_expr),
      pc_theme_expr(spec, hide_legend = length(lv) == 1L)
    )
    plot_lines <- paste0("p <- ggplot(curve_df, aes(time, surv, colour = group))", add_extra(layers))
  } else if (tbl$type == "contingency") {
    m <- contingency_matrix(tbl)
    cols <- unname(palette_colors(spec$palette, ncol(m), spec$colors))
    if (gt == "balloon") {
      df <- data.frame(Row = rep(rownames(m), ncol(m)), Outcome = rep(colnames(m), each = nrow(m)), Count = as.vector(m), stringsAsFactors = FALSE)
      setup <- c(pc_embed_df("df", df), sprintf("df$Row <- factor(df$Row, levels = %s); df$Outcome <- factor(df$Outcome, levels = %s); cols <- %s", pc_q(rev(rownames(m))), pc_q(colnames(m)), pc_q(cols)))
      layers <- c("geom_point(shape = 21, colour = '#0F172A', alpha = 0.8)",
                  sprintf("scale_size_area(max_size = %s, name = 'Count')", pc_q(max(10, (spec$point_size %||% 2.5) * 5.2))),
                  "scale_fill_manual(values = cols, guide = 'none')",
                  if (isTRUE(spec$show_values) || length(m) <= 30L) sprintf("geom_text(aes(label = Count), colour = '#0F172A', size = %s, show.legend = FALSE)", pc_q((spec$base_size %||% 14) * 0.24)),
                  pc_ref_lines(spec),
                  sprintf("labs(x = %s, y = %s, %s)", pc_q(spec$x_title %||% ""), pc_q(spec$y_title %||% ""), ttl_expr),
                  pc_theme_expr(spec))
      plot_lines <- paste0("p <- ggplot(df, aes(Outcome, Row, size = Count, fill = Outcome))", add_extra(layers))
    } else if (gt == "mosaic") {
      rsums <- rowSums(m); keep <- rsums > 0; m <- m[keep, , drop = FALSE]; rsums <- rsums[keep]; nr <- nrow(m)
      gap <- if (nr > 1L) 0.015 else 0; rw <- (rsums / sum(rsums)) * (1 - gap * (nr - 1L))
      xmin_v <- numeric(nr); xmax_v <- numeric(nr); cur <- 0
      for (i in seq_len(nr)) { xmin_v[i] <- cur; xmax_v[i] <- cur + rw[i]; cur <- xmax_v[i] + gap }
      xmid <- (xmin_v + xmax_v) / 2
      df <- do.call(rbind, lapply(seq_len(nr), function(i) {
        props <- m[i, ] / rsums[i]; yc <- c(0, cumsum(props))
        data.frame(xmin = xmin_v[i], xmax = xmax_v[i], ymin = yc[-length(yc)], ymax = yc[-1],
                   Outcome = colnames(m), Count = m[i, ], stringsAsFactors = FALSE)
      }))
      setup <- c(pc_embed_df("df", df), sprintf("df$Outcome <- factor(df$Outcome, levels = %s); cols <- %s", pc_q(colnames(m)), pc_q(cols)))
      layers <- c("geom_rect(colour = 'white', linewidth = 0.6)", "scale_fill_manual(values = cols)",
                  sprintf("scale_x_continuous(breaks = %s, labels = %s, expand = expansion(mult = c(0.02, 0.02)))", pc_q(xmid), pc_q(rownames(m))),
                  "scale_y_continuous(labels = scales::percent, expand = expansion(mult = c(0, 0.02)))",
                  sprintf("labs(x = %s, y = %s, fill = NULL, %s)", pc_q(spec$x_title %||% ""), pc_q(spec$y_title %||% "Conditional proportion"), ttl_expr),
                  pc_theme_expr(spec))
      plot_lines <- paste0("p <- ggplot(df, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = Outcome))", add_extra(layers))
    } else if (gt == "prop_ci") {
      tot <- rowSums(m); p1 <- m[, 1] / tot
      ci <- do.call(rbind, lapply(seq_along(p1), function(i) { w <- wilson_ci(m[i, 1], tot[i]); data.frame(lo = w[1], hi = w[2]) }))
      df <- data.frame(Group = rownames(m), Prop = 100 * p1, LO = 100 * ci$lo, HI = 100 * ci$hi, stringsAsFactors = FALSE)
      setup <- c(pc_embed_df("df", df), sprintf("df$Group <- factor(df$Group, levels = %s)", pc_q(rownames(m))))
      layers <- c(sprintf("geom_errorbar(aes(ymin = LO, ymax = HI), width = %s, linewidth = %s)", pc_q(spec$err_width), pc_q(spec$line_width)),
                  sprintf("geom_point(size = %s, colour = %s)", pc_q(spec$point_size * 1.3), pc_q(cols[1])),
                  pc_ref_lines(spec),
                  sprintf("labs(x = %s, y = %s, %s)", pc_q(spec$x_title %||% ""), pc_q(spec$y_title %||% sprintf("%% %s", colnames(m)[1])), ttl_expr),
                  pc_yscale_line(spec), pc_theme_expr(spec, hide_legend = TRUE))
      plot_lines <- paste0("p <- ggplot(df, aes(Group, Prop))", add_extra(layers))
    } else {
      df <- data.frame(Group = rep(rownames(m), ncol(m)), Outcome = rep(colnames(m), each = nrow(m)), Count = as.vector(m), stringsAsFactors = FALSE)
      setup <- c(pc_embed_df("df", df),
                 sprintf("df$Group <- factor(df$Group, levels = %s); df$Outcome <- factor(df$Outcome, levels = %s)", pc_q(rownames(m)), pc_q(colnames(m))),
                 sprintf("cols <- %s", pc_q(cols)))
      pos <- switch(gt, grouped_bar = sprintf("position_dodge(width = %s)", pc_q(spec$bar_width + 0.1)), stacked_bar = "'stack'", percent_bar = "'fill'")
      layers <- c(sprintf("geom_col(position = %s, width = %s, colour = 'black', linewidth = %s)", pos, pc_q(spec$bar_width), pc_q(spec$line_width * 0.6)),
                  "scale_fill_manual(values = cols)",
                  if (gt == "percent_bar") "scale_y_continuous(labels = scales::percent, expand = expansion(mult = c(0, 0.02)))" else pc_yscale_line(spec, from_zero = TRUE),
                  pc_ref_lines(spec),
                  sprintf("labs(x = %s, y = %s, fill = NULL, %s)", pc_q(spec$x_title %||% ""), pc_q(spec$y_title %||% if (gt == "percent_bar") "Percent" else "Count"), ttl_expr),
                  pc_theme_expr(spec))
      plot_lines <- paste0("p <- ggplot(df, aes(Group, Count, fill = Outcome))", add_extra(layers))
    }
  } else if (gt == "superplot") {
    l <- nested_long(tbl); a <- aggregate_to_units(l); lv <- levels(l$group)
    sm <- do.call(rbind, lapply(lv, function(g) { b <- err_bounds(a$value[a$group == g], spec$center, spec$error)
      data.frame(group = g, center = b[["center"]], lo = b[["lo"]], hi = b[["hi"]], stringsAsFactors = FALSE) }))
    cols <- unname(group_cols(spec, lv))
    setup <- c(
      pc_embed_df("sub_df", l[, c("group", "unit", "value"), drop = FALSE]),
      pc_embed_df("unit_df", a[, c("group", "unit", "value"), drop = FALSE]),
      pc_embed_df("sm", sm),
      sprintf("sub_df$group <- factor(sub_df$group, levels = %s); unit_df$group <- factor(unit_df$group, levels = %s); sm$group <- factor(sm$group, levels = %s)",
              pc_q(lv), pc_q(lv), pc_q(lv)),
      sprintf("cols <- %s", pc_q(cols))
    )
    layers <- c(
      if (isTRUE(spec$sp_show_subs %||% TRUE)) sprintf("geom_point(aes(colour = group), position = position_jitter(width = %s, height = 0, seed = 1), size = %s, alpha = %s)",
                                                        pc_q(spec$sp_sub_spread %||% 0.19), pc_q(spec$sp_sub_size %||% 1.4), pc_q(spec$sp_sub_alpha %||% 0.5)),
      if (!identical(spec$error, "none")) sprintf("geom_errorbar(data = sm, aes(group, ymin = lo, ymax = hi), inherit.aes = FALSE, width = %s, linewidth = %s)", pc_q(spec$err_width), pc_q(spec$line_width)),
      sprintf("geom_errorbar(data = sm, aes(group, ymin = center, ymax = center), inherit.aes = FALSE, width = %s, linewidth = %s)", pc_q(spec$err_width * 2.2), pc_q(spec$line_width * 1.4)),
      sprintf("geom_point(data = unit_df, aes(group, value, fill = group), shape = %s, colour = 'black', size = %s)", pc_q(as.integer(spec$sp_unit_shape %||% 21)), pc_q(spec$sp_unit_size %||% 4.25)),
      "scale_colour_manual(values = cols, aesthetics = c('colour', 'fill'))",
      pc_ref_lines(spec),
      sprintf("labs(x = %s, y = %s, colour = NULL, fill = NULL, %s)", pc_q(spec$x_title %||% ""), pc_q(spec$y_title %||% "Value"), ttl_expr),
      pc_yscale_line(spec), pc_theme_expr(spec)
    )
    plot_lines <- paste0("p <- ggplot(sub_df, aes(group, value))", add_extra(layers))
  } else if (gt == "bland_altman") {
    tb <- tbl; tb$paired <- TRUE                                   # same pairs as plot_bland_altman()
    long <- column_long(tb); g <- split(long$value, long$group)
    if (length(g) < 2) stop("Bland-Altman plot needs at least two columns.", call. = FALSE)
    bc <- ba_compute(g[[1]], g[[2]], 0.05)
    ba <- list(df = data.frame(mean = bc$m, diff = bc$d), bias = bc$bias, loa_lo = bc$loa_lo, loa_hi = bc$loa_hi, nm = names(g)[1:2])
    setup <- c(pc_embed_df("df", ba$df),
               sprintf("bias <- %s; loa_lo <- %s; loa_hi <- %s", pc_q(ba$bias), pc_q(ba$loa_lo), pc_q(ba$loa_hi)))
    layers <- c(
      "geom_hline(yintercept = 0, colour = 'grey80', linewidth = 0.5)",
      sprintf("geom_hline(yintercept = bias, colour = '#2457C5', linewidth = %s)", pc_q(spec$line_width * 1.1)),
      sprintf("geom_hline(yintercept = c(loa_lo, loa_hi), linetype = 'dashed', colour = '#D55E00', linewidth = %s)", pc_q(spec$line_width * 0.9)),
      sprintf("geom_point(size = %s, alpha = %s, shape = %s)", pc_q(spec$point_size), pc_q(spec$point_alpha), pc_q(as.integer(spec$point_shape))),
      pc_ref_lines(spec),
      sprintf("labs(x = %s, y = %s, %s)", pc_q(spec$x_title %||% sprintf("Mean of %s and %s", ba$nm[1], ba$nm[2])),
              pc_q(spec$y_title %||% sprintf("Difference (%s - %s)", ba$nm[2], ba$nm[1])), ttl_expr),
      pc_yscale_line(spec), pc_xscale_line(spec), pc_theme_expr(spec, hide_legend = TRUE)
    )
    plot_lines <- paste0("p <- ggplot(df, aes(mean, diff))", add_extra(layers))
  } else if (gt %in% c("roc", "roc_compare")) {
    if (gt == "roc") {
      rr <- if (!is.null(result) && identical(result$test, "roc")) result else run_roc(tbl, 0.05, opts)
      rc <- rr$extra$roc; pt <- rr$extra$cutoff
      df <- data.frame(fpr = 100 * (1 - rc$specificities), tpr = 100 * rc$sensitivities)
      df <- df[order(df$fpr, df$tpr), ]
      setup <- c(pc_embed_df("df", df))
      layers <- c(
        "geom_abline(slope = 1, intercept = 0, linetype = 2, colour = 'grey60')",
        sprintf("geom_path(linewidth = %s, colour = '#2457C5')", pc_q(spec$line_width * 1.5)),
        if (!is.null(pt)) sprintf("geom_point(data = data.frame(fpr = %s, tpr = %s), shape = 21, fill = 'white', colour = '#2457C5', size = 3.2, stroke = 1.2)",
                                  pc_q(100 * (1 - pt$specificity)), pc_q(100 * pt$sensitivity)),
        "scale_x_continuous(limits = c(0, 100))", "scale_y_continuous(limits = c(0, 100))", "coord_equal()",
        sprintf("labs(x = %s, y = %s, %s)", pc_q(spec$x_title %||% "100% - Specificity%"), pc_q(spec$y_title %||% "Sensitivity%"), ttl_expr),
        pc_theme_expr(spec, hide_legend = TRUE)
      )
      plot_lines <- paste0("p <- ggplot(df, aes(fpr, tpr))", add_extra(layers))
    } else {
      rc <- if (!is.null(result) && identical(result$test, "roc_compare")) result$extra$rc else roc_compare_prep(tbl)
      mk <- function(r, nm) { d <- data.frame(fpr = 100 * (1 - r$specificities), tpr = 100 * r$sensitivities, Marker = nm); d[order(d$fpr, d$tpr), ] }
      df <- rbind(mk(rc$r1, rc$vars[1]), mk(rc$r2, rc$vars[2]))
      setup <- c(pc_embed_df("df", df), sprintf("cols <- %s", pc_q(unname(palette_colors(spec$palette, 2, spec$colors)))))
      layers <- c("geom_abline(slope = 1, intercept = 0, linetype = 2, colour = 'grey60')",
                  sprintf("geom_path(linewidth = %s)", pc_q(spec$line_width * 1.4)),
                  "scale_colour_manual(values = cols, name = NULL)", "scale_x_continuous(limits = c(0, 100))",
                  "scale_y_continuous(limits = c(0, 100))", "coord_equal()",
                  sprintf("labs(x = %s, y = %s, %s)", pc_q(spec$x_title %||% "100% - Specificity%"), pc_q(spec$y_title %||% "Sensitivity%"), ttl_expr),
                  pc_theme_expr(spec))
      plot_lines <- paste0("p <- ggplot(df, aes(fpr, tpr, colour = Marker))", add_extra(layers))
    }
  } else if (gt %in% c("forest", "pred_prob")) {
    reg_tests <- c("multi_linreg", "logistic", "multi_cox", "poisson_reg", "negbin_reg", "ordinal_reg")
    if (is.null(result) || !result$test %in% reg_tests) result <- run_analysis(tbl, advise(tbl, "regression_multi")$test)
    if (gt == "forest") {
      m <- result$main; kind <- result$extra$kind %||% "linear"; lin <- identical(kind, "linear")
      m$est <- switch(kind, linear = m$Estimate, cox = m$`Hazard ratio`, poisson = , negbin = m$`Incidence rate ratio`, m$`Odds ratio`)
      ord <- if (identical(spec$fo_sort, "estimate")) order(m$est) else rev(seq_len(nrow(m)))
      m$lab <- factor(m$Term, levels = m$Term[ord])
      m$sig <- ifelse(m$`p value` < (result$alpha %||% 0.05), "significant", "not significant")
      df <- data.frame(Term = as.character(m$lab), est = m$est, lo = m$`CI lower`, hi = m$`CI upper`, sig = m$sig, stringsAsFactors = FALSE)
      setup <- c(pc_embed_df("df", df), sprintf("df$Term <- factor(df$Term, levels = %s)", pc_q(levels(m$lab))))
      layers <- c(
        if (isTRUE(spec$fo_ref_line %||% TRUE)) sprintf("geom_vline(xintercept = %s, linetype = 'dashed', colour = 'grey50')", if (lin) 0 else 1),
        sprintf("geom_errorbar(aes(xmin = lo, xmax = hi), width = %s, linewidth = %s, orientation = 'y')", pc_q(spec$err_width %||% 0.2), pc_q(spec$line_width)),
        sprintf("geom_point(aes(fill = sig), shape = 21, size = %s, colour = 'black')", pc_q(spec$point_size * 1.3)),
        "scale_fill_manual(values = c(significant = '#2457C5', `not significant` = '#FFFFFF'), name = NULL)",
        if (!lin) "scale_x_log10()" else NULL,
        if (flip_ok(spec)) "coord_flip()" else NULL,
        sprintf("labs(x = %s, y = %s, %s)", pc_q(spec$x_title %||% if (lin) "Estimate (95% CI)" else "Ratio (95% CI, log scale)"), pc_q(spec$y_title), ttl_expr),
        pc_theme_expr(spec)
      )
      plot_lines <- paste0("p <- ggplot(df, aes(x = est, y = Term))", add_extra(layers))
    } else {
      fit <- result$extra$fit; rf <- result$extra$frame; num <- setdiff(rf$xs, rf$cats); x <- num[1]; xr <- range(rf$data[[x]])
      nd <- data.frame(seq(xr[1], xr[2], length.out = 100)); names(nd) <- x
      for (o in setdiff(rf$xs, x)) nd[[o]] <- if (o %in% rf$cats) factor(levels(rf$data[[o]])[1], levels = levels(rf$data[[o]])) else mean(rf$data[[o]])
      pr <- stats::predict(fit, nd, type = "link", se.fit = TRUE)
      df <- data.frame(x = nd[[x]], p = stats::plogis(pr$fit), lo = stats::plogis(pr$fit - 1.96 * pr$se.fit), hi = stats::plogis(pr$fit + 1.96 * pr$se.fit))
      setup <- c(pc_embed_df("df", df))
      layers <- c("geom_ribbon(aes(ymin = lo, ymax = hi), fill = '#2457C5', alpha = 0.18)",
                  sprintf("geom_line(colour = '#2457C5', linewidth = %s)", pc_q(spec$line_width * 1.5)),
                  "scale_y_continuous(labels = scales::percent, limits = c(-0.03, 1.03))",
                  if (flip_ok(spec)) "coord_flip()" else NULL,
                  sprintf("labs(x = %s, y = %s, %s)", pc_q(spec$x_title %||% x), pc_q(spec$y_title %||% "Predicted probability"), ttl_expr),
                  pc_theme_expr(spec, hide_legend = TRUE))
      plot_lines <- paste0("p <- ggplot(df, aes(x, p))", add_extra(layers))
    }
  } else if (tbl$type == "multivariable") {
    if (identical(gt, "volcano")) {
      if (is.null(result) || !identical(result$test, "volcano")) result <- run_volcano(tbl, opts, 0.05)
      e <- result$extra; d <- result$main
      df <- data.frame(Variable = d$Variable, x = d[[e$fc_name]], y = -log10(pmax(d$`p value`, 1e-300)),
                       Class = as.character(d$Result), stringsAsFactors = FALSE)
      df <- df[is.finite(df$x) & is.finite(df$y), ]
      setup <- c(pc_embed_df("df", df))
      layers <- c(sprintf("geom_point(size = %s, alpha = 0.8)", pc_q(spec$point_size)),
                  "scale_colour_manual(values = c(Up = '#D55E00', Down = '#0072B2', `Not significant` = '#A6A6A6'), name = NULL)",
                  pc_ref_lines(spec), pc_xscale_line(spec), pc_yscale_line(spec),
                  sprintf("labs(x = %s, y = %s, %s)", pc_q(spec$x_title %||% e$fc_name), pc_q(spec$y_title %||% "-log10(p)"), ttl_expr),
                  pc_theme_expr(spec))
      plot_lines <- paste0("p <- ggplot(df, aes(x, y, colour = Class))", add_extra(layers))
    } else if (identical(gt, "corr_heatmap")) {
      X <- as.matrix(multivariable_split(tbl)$numeric); X <- X[, apply(X, 2, stats::sd) > 0, drop = FALSE]
      C <- stats::cor(X, method = spec$hm_cor %||% "pearson")
      df <- expand.grid(a = seq_len(ncol(C)), b = seq_len(ncol(C))); df$r <- C[cbind(df$a, df$b)]
      if (!identical(spec$hm_triangle, "full")) df <- df[df$a >= df$b, ]
      df$A <- colnames(C)[df$a]; df$B <- colnames(C)[df$b]
      setup <- c(pc_embed_df("df", df), sprintf("df$A <- factor(df$A, levels = %s); df$B <- factor(df$B, levels = %s)", pc_q(colnames(C)), pc_q(rev(colnames(C)))))
      plot_lines <- paste0("p <- ggplot(df, aes(A, B, fill = r)) + geom_tile(colour = 'white') + scale_fill_gradient2(low = '#2166AC', mid = 'white', high = '#B2182B', limits = c(-1, 1)) + coord_fixed() + ",
                           sprintf("labs(x = %s, y = %s, %s) + ", pc_q(spec$x_title %||% ""), pc_q(spec$y_title %||% ""), ttl_expr),
                           pc_theme_expr(utils::modifyList(spec, list(theme = "minimal", x_angle = 45))))
    } else if (identical(gt, "pca_scree")) {
      if (is.null(result) || is.null(result$extra$pca)) result <- run_pca(tbl, list())
      pc <- result$extra$pca; ve <- 100 * pc$sdev^2 / sum(pc$sdev^2)
      df <- data.frame(PC = paste0("PC", seq_along(ve)), v = ve, cum = cumsum(ve), stringsAsFactors = FALSE)
      setup <- c(pc_embed_df("df", df), sprintf("df$PC <- factor(df$PC, levels = %s)", pc_q(df$PC)))
      plot_lines <- paste0("p <- ggplot(df, aes(PC, v)) + ",
                           sprintf("geom_col(fill = %s, width = %s, alpha = 0.8) + ", pc_q(palette_colors(spec$palette, 1, spec$colors)), pc_q(spec$bar_width)),
                           sprintf("geom_line(aes(y = cum, group = 1), linewidth = %s) + geom_point(aes(y = cum), size = %s) + ", pc_q(spec$line_width), pc_q(spec$point_size)),
                           "scale_y_continuous(limits = c(0, 100), oob = scales::oob_keep) + ",
                           sprintf("labs(x = %s, y = %s, %s) + ", pc_q(spec$x_title %||% ""), pc_q(spec$y_title %||% "% variance (bars) / cumulative % (line)"), ttl_expr),
                           pc_theme_expr(spec, hide_legend = TRUE))
    } else if (identical(gt, "pca_loadings")) {
      if (is.null(result) || is.null(result$extra$pca)) result <- run_pca(tbl, list())
      pc <- result$extra$pca
      df <- data.frame(var = rownames(pc$rotation), l = pc$rotation[, 1], stringsAsFactors = FALSE)
      if (nrow(df) > 30L) df <- df[utils::head(order(-abs(df$l)), 30L), ]
      ord_v <- df$var[order(df$l)]
      df$pos <- ifelse(df$l > 0, "Positive", "Negative")
      setup <- c(pc_embed_df("df", df), sprintf("df$var <- factor(df$var, levels = %s)", pc_q(ord_v)))
      plot_lines <- paste0("p <- ggplot(df, aes(l, var, fill = pos)) + geom_col() + geom_vline(xintercept = 0) + ",
                           sprintf("scale_fill_manual(values = %s, guide = 'none') + ", pc_q(stats::setNames(palette_colors(spec$palette, 2, spec$colors), c("Negative", "Positive")))),
                           sprintf("labs(x = %s, y = %s, %s) + ", pc_q(spec$x_title %||% "Loading on PC1"), pc_q(spec$y_title %||% ""), ttl_expr),
                           pc_theme_expr(spec, hide_legend = TRUE))
    } else if (identical(gt, "heatmap")) {
      s <- multivariable_split(tbl); X <- as.matrix(s$numeric); X <- X[, apply(X, 2, stats::sd) > 0, drop = FALSE]
      X <- X[, top_variable(X, min(spec$hm_top %||% 50, HEATMAP_MAX)), drop = FALSE]
      M <- t(X); if (!identical(spec$hm_scale, "none")) M <- t(scale(t(M)))
      ro <- if (isTRUE(spec$hm_rows_cluster %||% TRUE) && nrow(M) > 2L) heatmap_cluster(M, "rows", spec$hm_dist %||% "euclidean", spec$hm_link %||% "average")$order else rev(seq_len(nrow(M)))
      co <- heatmap_col_order(M, s$group, heatmap_col_mode(spec, !is.null(s$group)), spec$hm_dist %||% "euclidean", spec$hm_link %||% "average")$order
      df <- data.frame(var = rep(rownames(M), ncol(M)), sample = match(rep(seq_len(ncol(M)), each = nrow(M)), co), z = as.vector(M), stringsAsFactors = FALSE)
      setup <- c(pc_embed_df("df", df), sprintf("df$var <- factor(df$var, levels = %s)", pc_q(rownames(M)[ro])))
      plot_lines <- paste0("p <- ggplot(df, aes(sample, var, fill = z)) + geom_tile() + ",
                           "scale_fill_gradient2(low = '#2166AC', mid = 'white', high = '#B2182B', name = 'z-score') + ",
                           sprintf("labs(x = %s, y = %s, %s) + ", pc_q(spec$x_title %||% "Samples"), pc_q(spec$y_title %||% "Variables"), ttl_expr),
                           pc_theme_expr(utils::modifyList(spec, list(theme = "minimal"))))
    } else if (identical(gt, "parallel")) {
      s <- multivariable_split(tbl); X <- s$numeric; X <- X[, apply(X, 2, stats::sd) > 0, drop = FALSE]
      if (ncol(X) > 12L) X <- X[, top_variable(X, 12L), drop = FALSE]
      Xs <- switch(spec$parallel_scale %||% "zscore",
        minmax = as.data.frame(lapply(X, function(v) (v - min(v, na.rm = TRUE)) / max(diff(range(v, na.rm = TRUE)), 1e-12)), check.names = FALSE),
        raw = X,
        as.data.frame(lapply(X, function(v) as.numeric(scale(v))), check.names = FALSE))
      vars <- names(Xs); grp <- s$group %||% factor(rep("All", nrow(Xs))); lv <- levels(grp); cols <- unname(group_cols(spec, lv))
      df_l <- data.frame(sample = rep(seq_len(nrow(Xs)), times = length(vars)), group = rep(as.character(grp), times = length(vars)),
                         variable = rep(vars, each = nrow(Xs)), value = unlist(Xs, use.names = FALSE), stringsAsFactors = FALSE)
      means <- stats::aggregate(value ~ group + variable, data = df_l, FUN = mean)
      setup <- c(pc_embed_df("df", df_l), pc_embed_df("means", means),
                 sprintf("df$group <- factor(df$group, levels = %s); df$variable <- factor(df$variable, levels = %s); means$group <- factor(means$group, levels = %s); means$variable <- factor(means$variable, levels = %s); cols <- %s",
                         pc_q(lv), pc_q(vars), pc_q(lv), pc_q(vars), pc_q(cols)))
      layers <- c("geom_line(alpha = 0.25, linewidth = 0.5)",
                  sprintf("geom_line(data = means, aes(variable, value, group = group, colour = group), inherit.aes = FALSE, linewidth = %s)", pc_q((spec$line_width %||% 0.7) * 2.1)),
                  sprintf("geom_point(data = means, aes(variable, value, colour = group), inherit.aes = FALSE, size = %s)", pc_q(max(2, spec$point_size * 1.15))),
                  "scale_colour_manual(values = cols)", pc_ref_lines(spec), pc_yscale_line(spec),
                  sprintf("labs(x = %s, y = %s, colour = %s, %s)", pc_q(spec$x_title %||% ""), pc_q(spec$y_title %||% "Standardised z-score"), pc_q(s$group_name), ttl_expr),
                  pc_theme_expr(spec, hide_legend = is.null(s$group)))
      plot_lines <- paste0("p <- ggplot(df, aes(variable, value, group = sample, colour = group))", add_extra(layers))
    } else if (identical(gt, "radar")) {
      s <- multivariable_split(tbl); X <- s$numeric; X <- X[, apply(X, 2, stats::sd) > 0, drop = FALSE]
      if (ncol(X) > 10L) X <- X[, top_variable(X, 10L), drop = FALSE]
      vars <- names(X); k <- length(vars); grp <- s$group %||% factor(rep("Mean", nrow(X))); lv <- levels(grp); cols <- unname(group_cols(spec, lv))
      gm <- stats::aggregate(X, by = list(group = grp), FUN = mean, na.rm = TRUE)
      mn <- vapply(X, min, numeric(1), na.rm = TRUE); mx <- vapply(X, max, numeric(1), na.rm = TRUE)
      norm_m <- sweep(sweep(as.matrix(gm[, -1, drop = FALSE]), 2, mn, "-"), 2, pmax(mx - mn, 1e-12), "/")
      ang <- pi / 2 - seq(0, 2 * pi, length.out = k + 1L)[seq_len(k)]
      rang <- seq(0, 2 * pi, length.out = 120L)
      rings <- do.call(rbind, lapply(c(0.25, 0.5, 0.75, 1), function(r) data.frame(r = as.character(r), x = r * cos(rang), y = r * sin(rang), stringsAsFactors = FALSE)))
      spokes <- data.frame(x = 0, y = 0, xend = cos(ang), yend = sin(ang))
      labs_df <- data.frame(x = 1.18 * cos(ang), y = 1.18 * sin(ang), label = vars, hjust = ifelse(abs(cos(ang)) < 0.15, 0.5, ifelse(cos(ang) > 0, 0, 1)), vjust = ifelse(abs(sin(ang)) < 0.15, 0.5, ifelse(sin(ang) > 0, 0, 1)), stringsAsFactors = FALSE)
      polys <- do.call(rbind, lapply(seq_len(nrow(norm_m)), function(i) data.frame(group = as.character(gm$group[i]), x = as.numeric(norm_m[i, ]) * cos(ang), y = as.numeric(norm_m[i, ]) * sin(ang), stringsAsFactors = FALSE)))
      setup <- c(pc_embed_df("rings", rings), pc_embed_df("spokes", spokes), pc_embed_df("vlabels", labs_df), pc_embed_df("polys", polys),
                 sprintf("polys$group <- factor(polys$group, levels = %s); cols <- %s", pc_q(lv), pc_q(cols)))
      layers <- c("geom_path(data = rings, aes(x, y, group = r), colour = 'grey82', linewidth = 0.45)",
                  "geom_segment(data = spokes, aes(x, y, xend = xend, yend = yend), colour = 'grey80', linewidth = 0.45)",
                  "geom_polygon(data = polys, aes(x, y, group = group, fill = group, colour = group), alpha = 0.25, linewidth = 1)",
                  "geom_point(data = polys, aes(x, y, colour = group), size = 2.2)",
                  "geom_text(data = vlabels, aes(x, y, label = label, hjust = hjust, vjust = vjust), fontface = 'bold', size = 3.5)",
                  "scale_colour_manual(values = cols, aesthetics = c('colour', 'fill'))",
                  "coord_equal(xlim = c(-1.48, 1.48), ylim = c(-1.35, 1.35), clip = 'off')",
                  sprintf("labs(x = NULL, y = NULL, colour = %s, fill = %s, %s)", pc_q(s$group_name), pc_q(s$group_name), ttl_expr),
                  pc_theme_expr(spec, hide_legend = is.null(s$group)))
      plot_lines <- paste0("p <- ggplot()", add_extra(layers))
    } else {
      if (is.null(result) || is.null(result$extra$pca)) result <- run_pca(tbl, list())
      pc <- result$extra$pca; ve <- 100 * pc$sdev^2 / sum(pc$sdev^2)
      sc <- as.data.frame(pc$x[, 1:2, drop = FALSE]); grp <- result$extra$group
      sc$Group <- if (is.null(grp)) "All" else as.character(grp)
      lv <- levels(factor(sc$Group)); cols <- unname(group_cols(spec, lv))
      setup <- c(pc_embed_df("sc", sc), sprintf("sc$Group <- factor(sc$Group, levels = %s)", pc_q(lv)), sprintf("cols <- %s", pc_q(cols)))
      layers <- c("geom_hline(yintercept = 0, colour = 'grey80')", "geom_vline(xintercept = 0, colour = 'grey80')",
                  sprintf("geom_point(size = %s, alpha = %s, shape = %s)", pc_q(spec$point_size), pc_q(spec$point_alpha), pc_q(as.integer(spec$point_shape))),
                  "scale_colour_manual(values = cols)", pc_ref_lines(spec),
                  sprintf("labs(x = %s, y = %s, %s)", pc_q(sprintf("PC1 (%.1f%%)", ve[1])), pc_q(sprintf("PC2 (%.1f%%)", ve[2])), ttl_expr),
                  pc_xscale_line(spec), pc_yscale_line(spec), pc_theme_expr(spec, hide_legend = is.null(grp)))
      plot_lines <- paste0("p <- ggplot(sc, aes(PC1, PC2, colour = Group))", add_extra(layers))
    }
  } else {
    # Fallback data summary for remaining auxiliary views (boot_dist, estimation)
    if (!is.null(result) && !is.null(result$extra$boots)) {
      b <- result$extra$boots[[1]]
      df <- data.frame(val = b$t, stringsAsFactors = FALSE)
      setup <- c(pc_embed_df("df", df), sprintf("obs <- %s", pc_q(as.numeric(b$t0))))
      layers <- c("geom_histogram(bins = 35, fill = '#2457C5', alpha = 0.75, colour = 'white')",
                  "geom_vline(xintercept = obs, linewidth = 1, colour = '#D55E00')",
                  sprintf("labs(x = 'Bootstrap statistic', y = 'Count', %s)", ttl_expr),
                  pc_theme_expr(spec, hide_legend = TRUE))
      plot_lines <- paste0("p <- ggplot(df, aes(val))", add_extra(layers))
    } else {
      stop("Standalone script export is not supported for this graph view.", call. = FALSE)
    }
  }

  hdr <- c(
    "# Plotwise graph script: standalone reproducible ggplot2 figure",
    sprintf("# Created %s with Plotwise %s, %s", format(Sys.time(), "%Y-%m-%d %H:%M"),
            tryCatch(pw_version(), error = function(e) "dev"), R.version.string),
    sprintf("# Graph type: %s", gt),
    "# Run with: Rscript this_file.R",
    "",
    unique(libs),
    ""
  )
  paste(c(hdr, setup, "", plot_lines, "", save_line), collapse = "\n")
}
