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

run_roc <- function(tbl, alpha, opts = list()) {
  o <- roc_obj(tbl); r <- o$roc
  auc <- as.numeric(pROC::auc(r))
  ci <- as.numeric(pROC::ci.auc(r, method = "delong"))
  se <- sqrt(pROC::var(r, method = "delong"))
  p <- suppressWarnings(stats::wilcox.test(o$g[[2]], o$g[[1]])$p.value)  # tests AUC = 0.5
  higher <- r$direction == "<"
  inc_cut <- isTRUE(opts$include_cutoff %||% TRUE)
  main <- data.frame(`Controls (n)` = length(o$g[[1]]), `Cases (n)` = length(o$g[[2]]), AUC = auc, SE = se,
                     `CI lower` = ci[1], `CI upper` = min(1, ci[3]), `p value (AUC = 0.5)` = p, check.names = FALSE)
  s <- c(sprintf("Area under the ROC curve (AUC) = %.3f (95%% CI %.3f to %.3f): %s discrimination between %s and %s.",
                 auc, ci[1], min(1, ci[3]), auc_words(auc), o$names[1], o$names[2]),
         "AUC is the chance that a randomly chosen patient has a more abnormal value than a randomly chosen control: 0.5 = coin toss, 1.0 = perfect separation.",
         sprintf("%s values indicate %s.", if (higher) "Higher" else "Lower", o$names[2]))
  rep <- sprintf("The ROC analysis showed an AUC of %.2f (95%% CI %.2f\u2013%.2f, %s) for discriminating %s from %s.",
                 auc, ci[1], min(1, ci[3]), p_phrase(p), o$names[2], o$names[1])
  extra <- list(tables = list(), best = NULL, include_cutoff = inc_cut)
  if (inc_cut) {
    best <- pROC::coords(r, "best", best.method = "youden", ret = c("threshold", "sensitivity", "specificity"), transpose = FALSE)[1, ]
    allc <- pROC::coords(r, "all", ret = c("threshold", "sensitivity", "specificity"), transpose = FALSE)
    allc <- allc[is.finite(allc$threshold), ]
    thr <- data.frame(Cutoff = paste(if (higher) "\u2265" else "\u2264", fmt_num(allc$threshold)),
                      `Sensitivity %` = 100 * allc$sensitivity, `Specificity %` = 100 * allc$specificity,
                      `Likelihood ratio (+)` = ifelse(allc$specificity < 1, allc$sensitivity / (1 - allc$specificity), NA),
                      check.names = FALSE)
    main$`Best cutoff (Youden)` <- best$threshold
    main$`Sensitivity %` <- 100 * best$sensitivity
    main$`Specificity %` <- 100 * best$specificity
    s <- c(s,
           sprintf("Best cut-off (Youden index): %s %s gives sensitivity %.0f%% and specificity %.0f%%.",
                   if (higher) "\u2265" else "\u2264", fmt_num(best$threshold), 100 * best$sensitivity, 100 * best$specificity),
           sig_sentence(p, alpha),
           "Choose the cut-off by clinical purpose: high sensitivity to rule a disease out (screening), high specificity to rule it in (confirmation). See the cut-off table.")
    rep <- paste(rep, sprintf("At the optimal cut-off of %s %s (Youden index), sensitivity was %.0f%% and specificity %.0f%%.",
                              if (higher) "\u2265" else "\u2264", fmt_num(best$threshold), 100 * best$sensitivity, 100 * best$specificity))
    extra$tables <- list(`Cut-off table` = thr)
    extra$best <- best
  } else {
    s <- c(s, sig_sentence(p, alpha), "Optimal cut-off calculation (Youden's J) was turned off.")
  }
  new_result("roc", main = main, p = p, summary = s, report = rep,
             effect = list(name = "AUC", value = auc, size = auc_words(auc)),
             extra = extra)
}

plot_roc <- function(tbl, spec, result) {
  o <- roc_obj(tbl); r <- o$roc
  d <- data.frame(fpr = 100 * (1 - r$specificities), tpr = 100 * r$sensitivities)
  d <- d[order(d$fpr, d$tpr), ]
  col <- palette_colors(spec$palette, 1, spec$colors)
  show_cut <- is.null(result) || !isFALSE(result$extra$include_cutoff)
  best <- if (show_cut) pROC::coords(r, "best", best.method = "youden", ret = c("sensitivity", "specificity"), transpose = FALSE)[1, ] else NULL
  auc <- as.numeric(pROC::auc(r)); ci <- as.numeric(pROC::ci.auc(r))
  p <- ggplot2::ggplot(d, ggplot2::aes(fpr, tpr)) +
    ggplot2::geom_abline(slope = 1, intercept = 0, linetype = 2, colour = "grey60", linewidth = spec$line_width * 0.8) +
    ggplot2::geom_path(colour = col, linewidth = spec$line_width * 1.5)
  if (!is.null(best)) {
    p <- p + ggplot2::annotate("point", x = 100 * (1 - best$specificity), y = 100 * best$sensitivity, size = spec$point_size * 1.5,
                               colour = col, shape = 21, fill = "white", stroke = 1.2)
  }
  p <- p + ggplot2::annotate("text", x = 98, y = 6, hjust = 1, size = spec$base_size / 3.4, family = spec$font_family,
                             label = sprintf("AUC = %.3f (95%% CI %.3f\u2013%.3f)", auc, ci[1], min(1, ci[3]))) +
    ggplot2::scale_x_continuous(limits = c(0, 100), expand = ggplot2::expansion(mult = 0.01)) +
    ggplot2::scale_y_continuous(limits = c(0, 100), expand = ggplot2::expansion(mult = 0.01)) +
    ggplot2::coord_equal() +
    ggplot2::labs(x = spec$x_title %||% "100% \u2212 Specificity%", y = spec$y_title %||% "Sensitivity%",
                  caption = if (show_cut) "Open circle = best cut-off (Youden)" else NULL)
  p
}

# Compare two ROC curves on the same subjects (Dataset table; DeLong 1988) ---------------

roc_compare_prep <- function(tbl, opts = list()) {
  if (!identical(tbl$type, "dataset"))
    stop("Comparing two ROC curves needs a Dataset table with one yes/no outcome and at least two numeric biomarker columns.", call. = FALSE)
  r <- tbl$roles; d <- tbl$data; y <- r$outcome
  if (is.null(y) || !nzchar(y)) stop("Choose a binary (yes/no) outcome column in the Data assistant.", call. = FALSE)
  ty <- tbl$types %||% list()
  is_num <- function(c) (ty[[c]] %||% (if (is.numeric(d[[c]])) "number" else "category")) %in% c("number", "count")
  nums <- Filter(is_num, r$predictors %||% character())
  if (length(nums) < 2) stop("Need at least two numeric biomarker/predictor columns to compare two ROC curves.", call. = FALSE)
  vars <- opts$roc_vars
  if (is.null(vars) || length(vars) != 2 || !all(vars %in% nums)) vars <- nums[1:2]
  cols <- c(y, vars)
  ok <- Reduce(`&`, lapply(cols, function(c) {
    v <- d[[c]]; !is.na(v) & trimws(as.character(v)) != "" & (if (c == y) TRUE else !is.na(suppressWarnings(as.numeric(v))))
  }), TRUE)
  s <- trimws(as.character(d[[y]][ok])); lv <- unique(s)
  if (length(lv) != 2) stop(sprintf("ROC comparison needs a binary outcome; '%s' has %d levels.", y, length(lv)), call. = FALSE)
  event <- tbl$reference[[y]] %||% { nonref <- setdiff(lv, guess_reference(lv)); if (all(lv %in% c("0", "1"))) "1" else nonref[1] }
  y_bin <- as.integer(s == event)
  x1 <- suppressWarnings(as.numeric(d[[vars[1]]][ok]))
  x2 <- suppressWarnings(as.numeric(d[[vars[2]]][ok]))
  if (length(y_bin) < 6 || length(unique(y_bin)) < 2) stop("Not enough complete cases in both outcome classes to compare ROC curves.", call. = FALSE)
  r1 <- pROC::roc(response = y_bin, predictor = x1, direction = "auto", quiet = TRUE)
  r2 <- pROC::roc(response = y_bin, predictor = x2, direction = "auto", quiet = TRUE)
  list(y = y, event = event, vars = vars, n_used = sum(ok), n_dropped = sum(!ok), r1 = r1, r2 = r2)
}

run_roc_compare <- function(tbl, opts = list(), alpha = 0.05) {
  rc <- roc_compare_prep(tbl, opts)
  r1 <- rc$r1; r2 <- rc$r2; v1 <- rc$vars[1]; v2 <- rc$vars[2]
  dt <- pROC::roc.test(r2, r1, method = "delong", paired = TRUE, conf.level = 1 - alpha)
  a1 <- as.numeric(pROC::auc(r1)); ci1 <- as.numeric(pROC::ci.auc(r1, method = "delong", conf.level = 1 - alpha))
  a2 <- as.numeric(pROC::auc(r2)); ci2 <- as.numeric(pROC::ci.auc(r2, method = "delong", conf.level = 1 - alpha))
  diff_auc <- a2 - a1
  dci <- as.numeric(dt$conf.int); z <- unname(dt$statistic); p <- dt$p.value
  best1 <- pROC::coords(r1, "best", best.method = "youden", ret = c("threshold", "sensitivity", "specificity"), transpose = FALSE)[1, ]
  best2 <- pROC::coords(r2, "best", best.method = "youden", ret = c("threshold", "sensitivity", "specificity"), transpose = FALSE)[1, ]
  main <- data.frame(
    Comparison = sprintf("%s \u2212 %s", v2, v1),
    `n (complete)` = rc$n_used,
    `AUC 1` = a1, `AUC 2` = a2,
    "AUC difference (2 \u2212 1)" = diff_auc, `CI lower` = dci[1], `CI upper` = dci[2],
    `z (DeLong)` = z, `p value` = p, check.names = FALSE
  )
  indiv <- data.frame(
    Biomarker = c(v1, v2), AUC = c(a1, a2), `CI lower` = c(ci1[1], ci2[1]), `CI upper` = c(min(1, ci1[3]), min(1, ci2[3])),
    `Best cutoff (Youden)` = c(best1$threshold, best2$threshold),
    `Sensitivity %` = 100 * c(best1$sensitivity, best2$sensitivity),
    `Specificity %` = 100 * c(best1$specificity, best2$specificity),
    check.names = FALSE
  )
  s <- c(
    sprintf("Paired comparison for predicting %s = '%s' (n = %d complete observations%s):",
            rc$y, rc$event, rc$n_used, if (rc$n_dropped) sprintf(", %d dropped for missing values", rc$n_dropped) else ""),
    sprintf("%s: AUC = %.3f (95%% CI %.3f to %.3f); %s: AUC = %.3f (95%% CI %.3f to %.3f).",
            v1, a1, ci1[1], min(1, ci1[3]), v2, a2, ci2[1], min(1, ci2[3])),
    sprintf("Difference in AUC (%s \u2212 %s) = %.3f (95%% CI %.3f to %.3f), DeLong z = %.2f, %s.",
            v2, v1, diff_auc, dci[1], dci[2], z, p_phrase(p)),
    "Paired DeLong's test accounts for both markers being measured on the same subjects (correlated ROC curves; DeLong et al. 1988)."
  )
  rep <- sprintf("Paired ROC comparison for %s = '%s' (n = %d) showed AUC = %.3f (95%% CI [%.3f, %.3f]) for %s and %.3f (95%% CI [%.3f, %.3f]) for %s; \u0394AUC = %.3f (95%% CI [%.3f, %.3f], DeLong z = %.2f, %s).",
                 rc$y, rc$event, rc$n_used, a1, ci1[1], min(1, ci1[3]), v1, a2, ci2[1], min(1, ci2[3]), v2,
                 diff_auc, dci[1], dci[2], z, p_phrase(p))
  new_result("roc_compare", main = main, p = p, summary = s, report = rep,
             effect = list(name = "\u0394AUC", value = diff_auc, size = ""),
             extra = list(tables = list(`Individual ROC curves` = indiv), rc = rc, dt = dt))
}

plot_roc_compare <- function(tbl, spec, result = NULL) {
  rc <- if (!is.null(result) && identical(result$test, "roc_compare") && !is.null(result$extra$rc)) result$extra$rc else roc_compare_prep(tbl)
  dt <- if (!is.null(result) && !is.null(result$extra$dt)) result$extra$dt else pROC::roc.test(rc$r2, rc$r1, method = "delong", paired = TRUE)
  mk_df <- function(r, nm) {
    a <- as.numeric(pROC::auc(r)); ci <- as.numeric(pROC::ci.auc(r, method = "delong"))
    d <- data.frame(fpr = 100 * (1 - r$specificities), tpr = 100 * r$sensitivities,
                    Marker = sprintf("%s (AUC = %.3f, 95%% CI %.3f\u2013%.3f)", nm, a, ci[1], min(1, ci[3])))
    d[order(d$fpr, d$tpr), ]
  }
  df1 <- mk_df(rc$r1, rc$vars[1]); df2 <- mk_df(rc$r2, rc$vars[2])
  df <- rbind(df1, df2)
  lv <- c(unique(df1$Marker), unique(df2$Marker))
  df$Marker <- factor(df$Marker, levels = lv)
  cols <- stats::setNames(palette_colors(spec$palette, 2, spec$colors), lv)
  ggplot2::ggplot(df, ggplot2::aes(fpr, tpr, colour = Marker)) +
    ggplot2::geom_abline(slope = 1, intercept = 0, linetype = 2, colour = "grey60", linewidth = spec$line_width * 0.8) +
    ggplot2::geom_path(linewidth = spec$line_width * 1.4) +
    ggplot2::scale_colour_manual(values = cols, name = NULL) +
    ggplot2::annotate("text", x = 98, y = 6, hjust = 1, size = spec$base_size / 3.4, family = spec$font_family,
                      label = sprintf("DeLong paired test p %s", p_eq(dt$p.value))) +
    ggplot2::scale_x_continuous(limits = c(0, 100), expand = ggplot2::expansion(mult = 0.01)) +
    ggplot2::scale_y_continuous(limits = c(0, 100), expand = ggplot2::expansion(mult = 0.01)) +
    ggplot2::coord_equal() +
    ggplot2::labs(x = spec$x_title %||% "100% \u2212 Specificity%", y = spec$y_title %||% "Sensitivity%",
                  caption = sprintf("Outcome: %s = '%s' (n = %d).", rc$y, rc$event, rc$n_used))
}
