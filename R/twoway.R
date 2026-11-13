# Two-way ANOVA (Grouped table) ------------------------------------------------------

twoway_names <- function(l) {
  nm <- attr(l, "names_ab") %||% c("Factor 1", "Factor 2", "Value")
  list(a = nm[1], b = nm[2], y = nm[3])
}

twoway_fit <- function(l) {
  stats::lm(value ~ A * B, data = l, contrasts = list(A = "contr.sum", B = "contr.sum"))
}

twoway_checks <- function(tbl) {
  l <- grouped_long(tbl)
  fit <- twoway_fit(l)
  cells <- table(l$A, l$B)
  rp <- safe_shapiro(stats::residuals(fit))
  normal <- is.na(rp) || rp > 0.05
  l$cell <- interaction(l$A, l$B)
  lev <- tryCatch(car::leveneTest(value ~ cell, data = l, center = stats::median),
                  error = function(e) NULL)
  lp <- if (is.null(lev)) NA else lev[["Pr(>F)"]][1]
  skew <- {r <- l$value; mean((r - mean(r))^3) / stats::sd(r)^3}
  checks <- rbind(
    check_row("Design", sprintf("%d × %d groups; n per group %d–%d", nlevels(l$A), nlevels(l$B), min(cells), max(cells)),
              if (min(cells) == max(cells)) "ok" else "warn",
              if (min(cells) == max(cells)) "Balanced design (same n in every group): ANOVA is robust."
              else "Unbalanced design: Type III sums of squares are used, which handle unequal group sizes."),
    check_row("Normality of residuals", if (is.na(rp)) "could not test" else sprintf("Shapiro-Wilk p = %s", fmt_p(rp)),
              if (is.na(rp)) "warn" else if (normal) "ok" else "bad",
              if (normal) "Residuals are consistent with a normal distribution."
              else "Residuals are not normal. If values are skewed and all positive, analysing log-transformed values usually fixes this."),
    check_row("Equal variances (Brown-Forsythe)", if (is.na(lp)) "could not test" else sprintf("p = %s", fmt_p(lp)),
              if (is.na(lp) || lp > 0.05) "ok" else "warn",
              if (is.na(lp) || lp > 0.05) "Spread is similar across groups." else "Spread differs between groups; interpret p values with some caution."))
  list(checks = checks, normal = normal, positive = all(l$value > 0), skew = skew)
}

run_twoway <- function(tbl, test, alpha) {
  l <- grouped_long(tbl)
  nm <- twoway_names(l)
  if (test == "twoway_log") {
    if (any(l$value <= 0)) stop("A log transform needs every value to be greater than zero.")
    l$value <- log10(l$value)
  }
  fit <- twoway_fit(l)
  av <- car::Anova(fit, type = 3)
  ss_res <- av["Residuals", "Sum Sq"]; df_res <- av["Residuals", "Df"]
  rows <- c("A", "B", "A:B")
  src <- c(nm$a, nm$b, paste(nm$a, "×", nm$b, "(interaction)"))
  main <- data.frame(Source = c(src, "Residual"), SS = av[c(rows, "Residuals"), "Sum Sq"],
                     df = av[c(rows, "Residuals"), "Df"],
                     MS = av[c(rows, "Residuals"), "Sum Sq"] / av[c(rows, "Residuals"), "Df"],
                     F = c(av[rows, "F value"], NA), `p value` = c(av[rows, "Pr(>F)"], NA),
                     `Partial η²` = c(av[rows, "Sum Sq"] / (av[rows, "Sum Sq"] + ss_res), NA),
                     check.names = FALSE, row.names = NULL)
  p_int <- main$`p value`[3]

  # simple effects: compare levels of B within each level of A (Sidak-adjusted across all)
  emm <- emmeans::emmeans(fit, ~ B | A)
  pr <- summary(emmeans::contrast(emm, "pairwise"), by = NULL, adjust = "sidak", infer = TRUE)
  pairs_b <- utils::combn(levels(l$B), 2)
  idx <- rep(seq_len(ncol(pairs_b)), times = nlevels(l$A))
  post <- data.frame(Within = as.character(pr$A), group1 = pairs_b[1, idx], group2 = pairs_b[2, idx],
                     `Mean diff` = -pr$estimate, `CI lower` = -pr$upper.CL, `CI upper` = -pr$lower.CL,
                     p_adj = pr$p.value, check.names = FALSE)
  post$Significant <- ifelse(post$p_adj < alpha, "Yes", "No")
  post$Summary <- p_stars(post$p_adj)

  cells <- do.call(rbind, lapply(split(l, list(l$A, l$B), drop = TRUE), function(d) {
    x <- if (test == "twoway_log") 10^d$value else d$value
    data.frame(a = d$A[1], b = d$B[1], n = nrow(d), Mean = mean(x), SD = stats::sd(x), SEM = stats::sd(x) / sqrt(nrow(d)))
  }))
  names(cells)[1:2] <- c(nm$a, nm$b); rownames(cells) <- NULL

  eff_line <- function(i, what) sprintf("%s: F(%d, %d) = %.2f, %s, partial η² = %.2f (%s).",
                                        what, as.integer(main$df[i]), as.integer(df_res), main$F[i],
                                        p_phrase(main$`p value`[i]), main$`Partial η²`[i],
                                        if (main$`p value`[i] < alpha) "significant" else "not significant")
  sig_pairs <- post[post$p_adj < alpha, ]
  s <- c(eff_line(3, sprintf("Interaction (%s × %s)", nm$a, nm$b)),
         if (p_int < alpha) sprintf("The interaction is significant: the effect of %s depends on %s. Focus on the comparisons within each %s rather than on the main effects.", nm$b, nm$a, nm$a)
         else sprintf("No significant interaction: the effect of %s is similar at every level of %s, so each main effect can be read on its own.", nm$b, nm$a),
         eff_line(1, sprintf("Main effect of %s", nm$a)),
         eff_line(2, sprintf("Main effect of %s", nm$b)),
         if (nrow(sig_pairs)) sprintf("Comparisons of %s within each %s (Sidak-adjusted) found differences in: %s.", nm$b, nm$a,
                                      paste(sprintf("%s: %s vs %s (%s)", sig_pairs$Within, sig_pairs$group1, sig_pairs$group2,
                                                    sig_pairs$Summary), collapse = "; "))
         else sprintf("Comparisons of %s within each %s found no significant differences.", nm$b, nm$a),
         if (test == "twoway_log") "Analysis used log10-transformed values, so differences correspond to ratios (fold changes) on the original scale." else NULL)
  rep <- sprintf("A two-way ANOVA%s with %s and %s as factors showed %s interaction, F(%d, %d) = %.2f, %s, partial η² = %.2f; main effect of %s: F(%d, %d) = %.2f, %s; main effect of %s: F(%d, %d) = %.2f, %s.",
                 if (test == "twoway_log") " on log-transformed data" else "", nm$a, nm$b,
                 if (p_int < alpha) "a significant" else "no significant",
                 as.integer(main$df[3]), as.integer(df_res), main$F[3], p_phrase(p_int), main$`Partial η²`[3],
                 nm$a, as.integer(main$df[1]), as.integer(df_res), main$F[1], p_phrase(main$`p value`[1]),
                 nm$b, as.integer(main$df[2]), as.integer(df_res), main$F[2], p_phrase(main$`p value`[2]))
  new_result(test, main = main, posthoc = post, descriptives = cells, p = min(main$`p value`, na.rm = TRUE),
             summary = s, report = rep,
             extra = list(posthoc_name = sprintf("%s compared within each %s (Sidak)", nm$b, nm$a), p_interaction = p_int))
}

# Plot -----------------------------------------------------------------------------

plot_grouped <- function(tbl, spec, result) {
  l <- grouped_long(tbl); nm <- twoway_names(l)
  lvB <- levels(l$B); nB <- length(lvB)
  cols <- stats::setNames(palette_colors(spec$palette, nB, spec$colors), lvB)
  sm <- do.call(rbind, lapply(split(l, list(l$A, l$B), drop = TRUE), function(d) {
    b <- err_bounds(d$value, spec$center, spec$error)
    data.frame(A = d$A[1], B = d$B[1], center = b[["center"]], lo = b[["lo"]], hi = b[["hi"]])
  }))
  dw <- 0.8
  pd <- ggplot2::position_dodge(width = dw)
  gt <- spec$graph_type
  pts <- ggplot2::geom_point(ggplot2::aes(colour = B), size = spec$point_size, alpha = spec$point_alpha, shape = spec$point_shape,
                             position = ggplot2::position_jitterdodge(jitter.width = spec$jitter, dodge.width = dw, seed = 1))
  err <- ggplot2::geom_errorbar(data = sm, inherit.aes = FALSE, ggplot2::aes(x = A, ymin = lo, ymax = hi, group = B),
                                position = pd, width = spec$err_width * dw, linewidth = spec$line_width)
  p <- ggplot2::ggplot(l, ggplot2::aes(x = A, y = value, colour = B, fill = B))
  if (gt == "interaction") {
    pd2 <- ggplot2::position_dodge(width = 0.12)
    p <- ggplot2::ggplot(sm, ggplot2::aes(x = A, y = center, colour = B, group = B)) +
      ggplot2::geom_line(linewidth = spec$line_width * 1.3, position = pd2) +
      ggplot2::geom_point(size = spec$point_size * 1.5, shape = spec$point_shape, position = pd2)
    if (spec$error != "none") p <- p + ggplot2::geom_errorbar(ggplot2::aes(ymin = lo, ymax = hi), width = 0.08,
                                                               linewidth = spec$line_width, position = pd2)
  } else if (gt == "grouped_bar") {
    p <- p + ggplot2::geom_col(data = sm, ggplot2::aes(x = A, y = center, fill = B, colour = B), inherit.aes = FALSE,
                               position = pd, width = dw * spec$bar_width / 0.6 * 0.9, linewidth = spec$line_width,
                               alpha = if (spec$fill_style == "outline") 0 else spec$bar_alpha)
    if (spec$error != "none") p <- p + err
    if (spec$show_points) p <- p + pts
  } else if (gt == "grouped_box") {
    p <- p + ggplot2::geom_boxplot(position = pd, width = dw * 0.9, linewidth = spec$line_width,
                                   alpha = if (spec$fill_style == "outline") 0 else spec$bar_alpha,
                                   outlier.shape = if (spec$show_points) NA else 19)
    if (spec$show_points) p <- p + pts
  } else {
    if (spec$show_points) p <- p + pts
    if (spec$error != "none") p <- p + err
    p <- p + ggplot2::geom_errorbar(data = sm, inherit.aes = FALSE, ggplot2::aes(x = A, ymin = center, ymax = center, group = B),
                                    position = pd, width = spec$err_width * dw * 2, linewidth = spec$line_width * 1.4, colour = "black")
  }
  p <- p + ggplot2::scale_colour_manual(values = cols, aesthetics = c("colour", "fill"))
  if (gt != "interaction" && isTRUE(spec$sig_show) && !is.null(result$posthoc$Within)) {
    post <- result$posthoc
    off <- function(b) (match(b, lvB) - (nB + 1) / 2) * dw / nB
    ai <- match(post$Within, levels(l$A))
    ok <- !is.na(ai)
    p <- draw_brackets(p, ai[ok] + off(post$group1[ok]), ai[ok] + off(post$group2[ok]), post$p_adj[ok],
                       max(c(l$value, sm$hi)), min(c(l$value, sm$lo, if (gt == "grouped_bar") 0)), spec, inset = 0.02)
  }
  p <- p + ggplot2::labs(x = spec$x_title %||% nm$a, y = spec$y_title %||% nm$y, colour = nm$b,
                         fill = if (gt == "interaction") NULL else nm$b,
                         caption = if (gt != "grouped_box" && spec$error != "none")
                           (if (spec$center == "median") "Median with interquartile range" else ERROR_LABELS[[spec$error]]))
  y_scale(p, spec, from_zero = gt == "grouped_bar" && isTRUE(spec$y_from_zero))
}
