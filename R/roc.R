# ROC curve / AUC (Column table: column 1 = negatives/controls, column 2 = positives/cases) ---------------

roc_obj <- function(tbl) {
  long <- column_long(tbl)
  g <- split(long$value, long$group)
  if (length(g) != 2) stop("A ROC curve needs exactly two columns: first the negatives / controls (without the condition), then the positives / cases (with it).")
  list(roc = pROC::roc(controls = g[[1]], cases = g[[2]], direction = "auto", quiet = TRUE),
       names = names(g), g = g)
}

auc_words <- function(a) {
  if (a >= 0.9) "outstanding" else if (a >= 0.8) "excellent" else if (a >= 0.7) "acceptable" else if (a > 0.6) "poor" else "little better than chance"
}

run_roc <- function(tbl, alpha) {
  o <- roc_obj(tbl); r <- o$roc
  auc <- as.numeric(pROC::auc(r))
  ci <- as.numeric(pROC::ci.auc(r, method = "delong"))
  se <- sqrt(pROC::var(r, method = "delong"))
  p <- suppressWarnings(stats::wilcox.test(o$g[[2]], o$g[[1]])$p.value)  # tests AUC = 0.5
  higher <- r$direction == "<"
  best <- pROC::coords(r, "best", best.method = "youden", ret = c("threshold", "sensitivity", "specificity"), transpose = FALSE)[1, ]
  allc <- pROC::coords(r, "all", ret = c("threshold", "sensitivity", "specificity"), transpose = FALSE)
  allc <- allc[is.finite(allc$threshold), ]
  thr <- data.frame(Cutoff = paste(if (higher) "≥" else "≤", fmt_num(allc$threshold)),
                    `Sensitivity %` = 100 * allc$sensitivity, `Specificity %` = 100 * allc$specificity,
                    `Likelihood ratio (+)` = ifelse(allc$specificity < 1, allc$sensitivity / (1 - allc$specificity), NA),
                    check.names = FALSE)
  main <- data.frame(`Controls (n)` = length(o$g[[1]]), `Cases (n)` = length(o$g[[2]]), AUC = auc, SE = se,
                     `CI lower` = ci[1], `CI upper` = min(1, ci[3]), `p value (AUC = 0.5)` = p,
                     `Best cutoff (Youden)` = best$threshold, `Sensitivity %` = 100 * best$sensitivity,
                     `Specificity %` = 100 * best$specificity, check.names = FALSE)
  s <- c(sprintf("Area under the ROC curve (AUC) = %.3f (95%% CI %.3f to %.3f): %s discrimination between %s and %s.",
                 auc, ci[1], min(1, ci[3]), auc_words(auc), o$names[1], o$names[2]),
         "AUC is the chance that a randomly chosen patient has a more abnormal value than a randomly chosen control: 0.5 = coin toss, 1.0 = perfect separation.",
         sprintf("%s values indicate %s.", if (higher) "Higher" else "Lower", o$names[2]),
         sprintf("Best cut-off (Youden index): %s %s gives sensitivity %.0f%% and specificity %.0f%%.",
                 if (higher) "≥" else "≤", fmt_num(best$threshold), 100 * best$sensitivity, 100 * best$specificity),
         sig_sentence(p, alpha),
         "Choose the cut-off by clinical purpose: high sensitivity to rule a disease out (screening), high specificity to rule it in (confirmation). See the cut-off table.")
  rep <- sprintf("The ROC analysis showed an AUC of %.2f (95%% CI %.2f–%.2f, %s) for discriminating %s from %s. At the optimal cut-off of %s %s (Youden index), sensitivity was %.0f%% and specificity %.0f%%.",
                 auc, ci[1], min(1, ci[3]), p_phrase(p), o$names[2], o$names[1], if (higher) "≥" else "≤",
                 fmt_num(best$threshold), 100 * best$sensitivity, 100 * best$specificity)
  new_result("roc", main = main, p = p, summary = s, report = rep,
             effect = list(name = "AUC", value = auc, size = auc_words(auc)),
             extra = list(tables = list(`Cut-off table` = thr), best = best))
}

plot_roc <- function(tbl, spec, result) {
  o <- roc_obj(tbl); r <- o$roc
  d <- data.frame(fpr = 100 * (1 - r$specificities), tpr = 100 * r$sensitivities)
  d <- d[order(d$fpr, d$tpr), ]
  col <- palette_colors(spec$palette, 1, spec$colors)
  best <- pROC::coords(r, "best", best.method = "youden", ret = c("sensitivity", "specificity"), transpose = FALSE)[1, ]
  auc <- as.numeric(pROC::auc(r)); ci <- as.numeric(pROC::ci.auc(r))
  ggplot2::ggplot(d, ggplot2::aes(fpr, tpr)) +
    ggplot2::geom_abline(slope = 1, intercept = 0, linetype = 2, colour = "grey60", linewidth = spec$line_width * 0.8) +
    ggplot2::geom_path(colour = col, linewidth = spec$line_width * 1.5) +
    ggplot2::annotate("point", x = 100 * (1 - best$specificity), y = 100 * best$sensitivity, size = spec$point_size * 1.5,
                      colour = col, shape = 21, fill = "white", stroke = 1.2) +
    ggplot2::annotate("text", x = 98, y = 6, hjust = 1, size = spec$base_size / 3.4, family = spec$font_family,
                      label = sprintf("AUC = %.3f (95%% CI %.3f–%.3f)", auc, ci[1], min(1, ci[3]))) +
    ggplot2::scale_x_continuous(limits = c(0, 100), expand = ggplot2::expansion(mult = 0.01)) +
    ggplot2::scale_y_continuous(limits = c(0, 100), expand = ggplot2::expansion(mult = 0.01)) +
    ggplot2::coord_equal() +
    ggplot2::labs(x = spec$x_title %||% "100% − Specificity%", y = spec$y_title %||% "Sensitivity%",
                  caption = "Open circle = best cut-off (Youden)")
}
