# Regression with several predictors (Dataset tables) ------------------------------------------
# A Dataset table keeps every column with a role: tbl$roles = list(outcome, predictors, id),
# tbl$types (column types from the data assistant) and tbl$reference (reference level of each
# categorical predictor; "event" level for a yes/no outcome).
#   * Multiple linear regression (number outcome): lm(), coefficients with 95% CIs, R^2.
#   * Logistic regression (yes/no outcome): glm(binomial), odds ratios with profile-likelihood
#     95% CIs, likelihood-ratio test, AUC.
# Checks: observations (or events) per parameter (Peduzzi et al. 1996; Austin & Steyerberg 2015),
# collinearity (generalised VIF; Fox & Monette 1992), residual normality and constant spread
# (linear), influential points (Cook's distance), separation (logistic). Complete cases only;
# the number of rows left out is reported.

REG_MIN_PER_PARAM <- 10      # rule of thumb: 10 observations (linear) / events (logistic) per parameter
REG_VIF_HIGH <- 5            # GVIF^(1/(2 Df)) above sqrt(5) ~ VIF 5: strong collinearity (Plotwise convention)

#' Model frame for a Dataset table: complete cases, categories as factors with the reference
#' level first, outcome as numeric (linear) or 0/1 (logistic).
regression_frame <- function(tbl, kind = c("linear", "logistic")) {
  kind <- match.arg(kind)
  r <- tbl$roles; d <- tbl$data; y <- r$outcome; xs <- r$predictors
  if (is.null(y) || !length(xs)) stop("Choose an outcome and at least one predictor.", call. = FALSE)
  ty <- tbl$types %||% list()
  is_cat <- function(c) (ty[[c]] %||% (if (is.numeric(d[[c]])) "number" else "category")) %in% c("category", "binary", "ordinal")
  cols <- c(y, xs)
  ok <- Reduce(`&`, lapply(cols, function(c) { v <- d[[c]]; !is.na(v) & trimws(as.character(v)) != "" &
                                                (is_cat(c) | !is.na(suppressWarnings(as.numeric(v)))) }), TRUE)
  m <- data.frame(row.names = seq_len(sum(ok)))
  for (c in xs) {
    v <- d[[c]][ok]
    if (is_cat(c)) { s <- trimws(as.character(v)); lv <- unique(s); ref <- tbl$reference[[c]] %||% guess_reference(lv)
      m[[c]] <- factor(s, levels = c(ref, setdiff(lv, ref)))
      if (nlevels(m[[c]]) < 2) stop(sprintf("Predictor '%s' has only one category among the complete rows.", c), call. = FALSE) }
    else m[[c]] <- suppressWarnings(as.numeric(v))
  }
  yv <- d[[y]][ok]
  if (kind == "linear") { m[[y]] <- suppressWarnings(as.numeric(yv)); event <- NULL }
  else {
    s <- trimws(as.character(yv)); lv <- unique(s)
    if (length(lv) != 2) stop(sprintf("Logistic regression needs an outcome with exactly two values; '%s' has %d.", y, length(lv)), call. = FALSE)
    event <- tbl$reference[[y]] %||% { nonref <- setdiff(lv, guess_reference(lv)); if (all(lv %in% c("0", "1"))) "1" else nonref[1] }
    m[[y]] <- as.integer(s == event)
  }
  fml <- stats::reformulate(sprintf("`%s`", xs), response = sprintf("`%s`", y))
  list(data = m, formula = fml, y = y, xs = xs, cats = xs[vapply(xs, is_cat, TRUE)], event = event,
       n_used = sum(ok), n_dropped = sum(!ok), n_total = nrow(d))
}

#' Readable coefficient names: "Treatment: Drug vs Control", "Weight (g) (per 1 unit)"
coef_labels <- function(fit, rf) {
  nm <- names(stats::coef(fit))[-1]
  vapply(nm, function(n) {
    n0 <- gsub("`", "", n)
    for (c in rf$cats) if (startsWith(n0, c) && nchar(n0) > nchar(c)) return(sprintf("%s: %s vs %s", c, substring(n0, nchar(c) + 1), levels(rf$data[[c]])[1]))
    sprintf("%s (per 1 unit)", n0)
  }, "", USE.NAMES = FALSE)
}

#' Shared checks: sample size per parameter, collinearity, influential rows, rows left out
regression_checks <- function(fit, rf, kind) {
  k <- length(stats::coef(fit)) - 1
  per <- if (kind == "linear") rf$n_used / k else min(sum(rf$data[[rf$y]] == 1), sum(rf$data[[rf$y]] == 0)) / k
  what <- if (kind == "linear") "observations" else "events (smaller outcome group)"
  rows <- list(check_row(sprintf("%s per parameter", tools::toTitleCase(sub(" \\(.*", "", what))), sprintf("%.1f (%d parameters)", per, k),
    if (per >= REG_MIN_PER_PARAM) "ok" else if (per >= 5) "warn" else "bad",
    if (per >= REG_MIN_PER_PARAM) sprintf("At least %d %s per estimated coefficient.", REG_MIN_PER_PARAM, what)
    else sprintf("Fewer than %d %s per coefficient: estimates can be unstable and over-optimistic. Use fewer predictors or more data.", REG_MIN_PER_PARAM, what)))
  if (rf$n_dropped > 0) rows <- c(rows, list(check_row("Missing values", sprintf("%d of %d rows left out", rf$n_dropped, rf$n_total), if (rf$n_dropped / rf$n_total > 0.2) "warn" else "ok",
    "Rows with a missing value in the outcome or a predictor are left out (complete cases). If many are missing, results may be biased.")))
  if (k >= 2) {
    v <- tryCatch(car::vif(fit), error = function(e) NULL)
    if (!is.null(v)) {
      g <- if (is.matrix(v)) v[, "GVIF^(1/(2*Df))"]^2 else v
      worst <- max(g)
      rows <- c(rows, list(check_row("Collinearity (VIF)", sprintf("largest %.1f (%s)", worst, gsub("`", "", names(g)[which.max(g)])),
        if (worst < REG_VIF_HIGH) "ok" else "warn",
        if (worst < REG_VIF_HIGH) "Predictors are not strongly related to each other." else "Some predictors are strongly related: their separate effects are hard to tell apart (wide CIs).")))
    }
  }
  cd <- stats::cooks.distance(fit); big <- sum(cd > 4 / rf$n_used, na.rm = TRUE)
  rows <- c(rows, list(check_row("Influential points (Cook's distance)", sprintf("%d row(s) above 4/n", big), if (big <= max(1, 0.05 * rf$n_used)) "ok" else "warn",
    if (big == 0) "No single row has a large influence on the fit." else "A few rows pull the fit noticeably; check them for errors (see the diagnostics graph).")))
  do.call(rbind, rows)
}

run_multi_linreg <- function(tbl, alpha = 0.05) {
  rf <- regression_frame(tbl, "linear")
  fit <- stats::lm(rf$formula, data = rf$data)
  sm <- summary(fit); ci <- stats::confint(fit, level = 1 - alpha)
  co <- sm$coefficients
  lab <- coef_labels(fit, rf)
  main <- data.frame(Term = lab, Estimate = co[-1, 1], `CI lower` = ci[-1, 1], `CI upper` = ci[-1, 2], SE = co[-1, 2],
                     t = co[-1, 3], `p value` = co[-1, 4], check.names = FALSE, row.names = NULL)
  fs <- sm$fstatistic; p <- stats::pf(fs[1], fs[2], fs[3], lower.tail = FALSE)
  rp <- safe_shapiro(stats::residuals(fit))
  ncv <- tryCatch(car::ncvTest(fit)$p, error = function(e) NA_real_)
  checks <- rbind(regression_checks(fit, rf, "linear"),
    check_row("Normality of residuals", if (is.na(rp)) "could not test" else sprintf("Shapiro-Wilk p = %s", fmt_p(rp)), if (is.na(rp) || rp > 0.05) "ok" else "warn",
              if (is.na(rp) || rp > 0.05) "Residuals are consistent with a normal distribution." else "Residuals are not normal; with a large sample this matters little, but check the Q-Q plot and consider transforming the outcome."),
    check_row("Constant spread", if (is.na(ncv)) "could not test" else sprintf("score test p = %s", fmt_p(ncv)), if (is.na(ncv) || ncv > 0.05) "ok" else "warn",
              if (is.na(ncv) || ncv > 0.05) "The spread of the residuals is similar across fitted values." else "The spread of the residuals changes with the fitted values; consider a log transform of the outcome."))
  y <- rf$y
  sig <- main[main$`p value` < alpha, ]
  s <- c(sprintf("The model explains %.0f%% of the variation in %s (R² = %.2f, adjusted R² = %.2f; F(%d, %d) = %.2f, %s), using %d rows%s.",
                 100 * sm$r.squared, y, sm$r.squared, sm$adj.r.squared, as.integer(fs[2]), as.integer(fs[3]), fs[1], p_phrase(p), rf$n_used,
                 if (rf$n_dropped) sprintf(" (%d left out for missing values)", rf$n_dropped) else ""),
         sprintf("%s: %s changes by %s (95%% CI %s to %s), %s, holding the other predictors constant.", main$Term,
                 y, fmt_num(main$Estimate), fmt_num(main$`CI lower`), fmt_num(main$`CI upper`), vapply(main$`p value`, p_phrase, "")),
         "Coefficients are associations adjusted for the other predictors in the model, not proof of cause and effect.")
  rep <- sprintf("A multiple linear regression of %s on %s (n = %d) explained %.0f%% of the variance, F(%d, %d) = %.2f, %s, adjusted R² = %.2f. %s",
                 y, paste(rf$xs, collapse = ", "), rf$n_used, 100 * sm$r.squared, as.integer(fs[2]), as.integer(fs[3]), fs[1], p_phrase(p), sm$adj.r.squared,
                 paste(sprintf("%s: b = %s, 95%% CI [%s, %s], %s.", main$Term, fmt_num(main$Estimate), fmt_num(main$`CI lower`), fmt_num(main$`CI upper`),
                               vapply(main$`p value`, p_phrase, "")), collapse = " "))
  new_result("multi_linreg", main = main, p = unname(p), summary = s, report = rep, checks = checks,
             effect = list(name = "R²", value = sm$r.squared, size = ""),
             extra = list(fit = fit, frame = rf, r2 = sm$r.squared, adj_r2 = sm$adj.r.squared, n_sig = nrow(sig), kind = "linear",
                          tables = list(`Model fit` = data.frame(n = rf$n_used, `Rows left out` = rf$n_dropped, R2 = sm$r.squared, `Adjusted R2` = sm$adj.r.squared,
                                                                 F = unname(fs[1]), DFn = unname(fs[2]), DFd = unname(fs[3]), `p value` = unname(p), check.names = FALSE))))
}

run_logistic <- function(tbl, alpha = 0.05) {
  rf <- regression_frame(tbl, "logistic")
  sep <- FALSE
  fit <- withCallingHandlers(stats::glm(rf$formula, data = rf$data, family = stats::binomial()),
    warning = function(w) { if (grepl("fitted probabilities|converge", conditionMessage(w))) { sep <<- TRUE; invokeRestart("muffleWarning") } })
  co <- summary(fit)$coefficients
  ci <- suppressMessages(tryCatch(stats::confint(fit, level = 1 - alpha), error = function(e) stats::confint.default(fit, level = 1 - alpha)))
  ci <- matrix(ci, ncol = 2, dimnames = list(names(stats::coef(fit)), NULL))
  lab <- coef_labels(fit, rf)
  main <- data.frame(Term = lab, `Odds ratio` = exp(co[-1, 1]), `CI lower` = exp(ci[-1, 1]), `CI upper` = exp(ci[-1, 2]),
                     `log OR` = co[-1, 1], SE = co[-1, 2], z = co[-1, 3], `p value` = co[-1, 4], check.names = FALSE, row.names = NULL)
  lr <- fit$null.deviance - fit$deviance; df <- fit$df.null - fit$df.residual
  p <- stats::pchisq(lr, df, lower.tail = FALSE)
  auc <- tryCatch(as.numeric(pROC::auc(pROC::roc(rf$data[[rf$y]], stats::fitted(fit), quiet = TRUE, direction = "<"))), error = function(e) NA_real_)
  big_se <- any(co[-1, 2] > 10)
  checks <- rbind(regression_checks(fit, rf, "logistic"),
    check_row("Separation", if (sep || big_se) "detected" else "none", if (sep || big_se) "bad" else "ok",
              if (sep || big_se) "A predictor (or combination) predicts the outcome almost perfectly, so some odds ratios are infinite or meaningless. Remove or merge categories, or collect more data."
              else "No predictor separates the outcomes perfectly."))
  y <- rf$y; nev <- sum(rf$data[[y]])
  s <- c(sprintf("Outcome: %s = '%s' (%d of %d rows). The predictors together %s the odds (likelihood-ratio χ²(%d) = %.2f, %s). AUC = %.2f.",
                 y, rf$event, nev, rf$n_used, if (p < alpha) "significantly change" else "do not significantly change", df, lr, p_phrase(p), auc),
         sprintf("%s: odds ratio %.2f (95%% CI %.2f to %.2f), %s, adjusted for the other predictors.", main$Term, main$`Odds ratio`, main$`CI lower`,
                 main$`CI upper`, vapply(main$`p value`, p_phrase, "")),
         "An odds ratio above 1 means higher odds of the outcome; below 1, lower odds. Odds ratios are associations, not proof of cause and effect.",
         if (rf$n_dropped) sprintf("%d row(s) with missing values were left out.", rf$n_dropped) else NULL)
  rep <- sprintf("A logistic regression of %s ('%s'; %d events in %d observations) on %s was significant overall (likelihood-ratio χ²(%d) = %.2f, %s; AUC = %.2f). %s",
                 y, rf$event, nev, rf$n_used, paste(rf$xs, collapse = ", "), df, lr, p_phrase(p), auc,
                 paste(sprintf("%s: OR = %.2f, 95%% CI [%.2f, %.2f], %s.", main$Term, main$`Odds ratio`, main$`CI lower`, main$`CI upper`,
                               vapply(main$`p value`, p_phrase, "")), collapse = " "))
  if (p >= alpha) rep <- sub("was significant overall", "was not significant overall", rep, fixed = TRUE)
  new_result("logistic", main = main, p = p, summary = s, report = rep, checks = checks,
             effect = list(name = "AUC", value = auc, size = if (is.finite(auc)) auc_words(auc) else ""),
             extra = list(fit = fit, frame = rf, kind = "logistic", event = rf$event,
                          tables = list(`Model fit` = data.frame(n = rf$n_used, Events = nev, `Rows left out` = rf$n_dropped, `LR chi-square` = lr, df = df,
                                                                 `p value` = p, AUC = auc, check.names = FALSE))))
}

# Plots -------------------------------------------------------------------------------------
FOREST_COLS <- c("p < α" = "#2457C5", "not significant" = "#FFFFFF")

#' Forest plot of coefficients (linear) or odds ratios (logistic) with 95% CIs. Options:
#' fo_sort ("model" order or by "estimate"), fo_values (estimate and CI next to each term),
#' fo_ref_line (line at no effect), colours from the colour pickers (significant, not).
plot_forest <- function(result, spec) {
  m <- result$main; lin <- identical(result$extra$kind, "linear")
  m$est <- if (lin) m$Estimate else m$`Odds ratio`
  ord <- if (identical(spec$fo_sort, "estimate")) order(m$est) else rev(seq_len(nrow(m)))
  f2 <- function(x) formatC(x, digits = 2, format = "f")
  m$lab <- if (isTRUE(spec$fo_values)) sprintf("%s   %s (%s to %s)", m$Term, f2(m$est), f2(m$`CI lower`), f2(m$`CI upper`)) else m$Term
  m$lab <- factor(m$lab, levels = m$lab[ord])
  m$sig <- factor(ifelse(m$`p value` < (result$alpha %||% 0.05), "p < α", "not significant"), levels = names(FOREST_COLS))
  cols <- FOREST_COLS; cu <- spec$colors %||% character()
  for (i in seq_along(cols)) if (length(cu) >= i && !is.na(cu[i]) && nzchar(cu[i])) cols[i] <- cu[i]
  p <- ggplot2::ggplot(m, ggplot2::aes(x = est, y = lab)) +
    (if (isTRUE(spec$fo_ref_line %||% TRUE)) ggplot2::geom_vline(xintercept = if (lin) 0 else 1, linetype = "dashed", colour = "grey50", linewidth = spec$line_width * 0.7)) +
    ggplot2::geom_errorbar(ggplot2::aes(xmin = `CI lower`, xmax = `CI upper`), width = spec$err_width %||% 0.2, linewidth = spec$line_width, orientation = "y") +
    ggplot2::geom_point(ggplot2::aes(fill = sig), shape = if (as.integer(spec$point_shape %||% 16) %in% c(15, 0)) 22 else if (as.integer(spec$point_shape %||% 16) %in% c(17, 2)) 24 else if (as.integer(spec$point_shape %||% 16) == 18) 23 else 21,
                        size = spec$point_size * 1.3, colour = "black", stroke = spec$line_width * 0.8) +
    ggplot2::scale_fill_manual(values = cols, name = NULL, drop = FALSE) +
    ggplot2::labs(x = spec$x_title %||% if (lin) sprintf("Change in %s\n(95%% CI)", result$extra$frame$y) else "Odds ratio\n(95% CI, log scale)",
                  y = spec$y_title, caption = if (lin) "Adjusted for the other predictors in the model." else sprintf("Odds of %s = '%s', adjusted for the other predictors.", result$extra$frame$y, result$extra$event))
  xl <- c(spec$y_min %||% NA, spec$y_max %||% NA); xl <- if (all(is.na(xl))) NULL else xl      # "Y min / max" set the effect axis
  p + if (!lin) ggplot2::scale_x_log10(limits = xl, oob = scales::oob_keep) else ggplot2::scale_x_continuous(limits = xl, oob = scales::oob_keep)
}

#' Linear model diagnostics: residuals vs fitted, and normal Q-Q plot of residuals
plot_reg_diagnostics <- function(result, spec) {
  fit <- result$extra$fit
  d <- data.frame(fitted = stats::fitted(fit), resid = stats::residuals(fit), std = stats::rstandard(fit))
  d$q <- stats::qqnorm(d$std, plot.it = FALSE)$x
  base <- ggplot2::theme_classic(base_size = spec$base_size, base_family = spec$font_family) + axis_text_theme(spec)
  a <- ggplot2::ggplot(d, ggplot2::aes(fitted, resid)) + ggplot2::geom_hline(yintercept = 0, linetype = "dashed", colour = "grey50") +
    ggplot2::geom_point(size = spec$point_size * 0.8, alpha = 0.8) +
    ggplot2::geom_smooth(method = "loess", formula = y ~ x, se = FALSE, colour = "#D55E00", linewidth = 0.7) +
    ggplot2::labs(x = "Fitted value", y = "Residual", title = "Residuals vs fitted") + base
  b <- ggplot2::ggplot(d, ggplot2::aes(q, std)) + ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey50") +
    ggplot2::geom_point(size = spec$point_size * 0.8, alpha = 0.8) +
    ggplot2::labs(x = "Theoretical quantile", y = "Standardised residual", title = "Normal Q-Q") + base
  patchwork::wrap_plots(a, b, nrow = 1) & ggplot2::theme(plot.title = ggplot2::element_text(size = spec$base_size, face = "bold", hjust = 0.5))
}

#' Logistic: predicted probability across the first numeric predictor (others at their mean or
#' reference level), with a 95% CI band
plot_predicted_prob <- function(result, spec) {
  fit <- result$extra$fit; rf <- result$extra$frame
  num <- setdiff(rf$xs, rf$cats)
  if (!length(num)) stop("Predicted probabilities need a numeric predictor; see the forest plot instead.", call. = FALSE)
  x <- num[1]; xr <- range(rf$data[[x]])
  nd <- data.frame(seq(xr[1], xr[2], length.out = 100)); names(nd) <- x
  for (o in setdiff(rf$xs, x)) nd[[o]] <- if (o %in% rf$cats) factor(levels(rf$data[[o]])[1], levels = levels(rf$data[[o]])) else mean(rf$data[[o]])
  pr <- stats::predict(fit, nd, type = "link", se.fit = TRUE)
  nd$p <- stats::plogis(pr$fit); nd$lo <- stats::plogis(pr$fit - 1.96 * pr$se.fit); nd$hi <- stats::plogis(pr$fit + 1.96 * pr$se.fit)
  obs <- data.frame(x = rf$data[[x]], y = rf$data[[rf$y]])
  held <- setdiff(rf$xs, x)
  ggplot2::ggplot(nd, ggplot2::aes(x = .data[[x]], y = p)) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = lo, ymax = hi), fill = "#2457C5", alpha = 0.18) +
    ggplot2::geom_line(colour = "#2457C5", linewidth = spec$line_width * 1.5) +
    ggplot2::geom_jitter(data = obs, ggplot2::aes(x = x, y = y), height = 0.02, width = 0, alpha = 0.4, size = spec$point_size * 0.7, inherit.aes = FALSE) +
    ggplot2::scale_y_continuous(labels = scales::percent, limits = c(-0.03, 1.03)) +
    ggplot2::labs(x = spec$x_title %||% x, y = spec$y_title %||% sprintf("Probability of %s = '%s'", rf$y, rf$event),
                  caption = if (length(held)) sprintf("Other predictors held at %s.", paste(vapply(held, function(o) if (o %in% rf$cats) sprintf("%s = %s", o, levels(rf$data[[o]])[1]) else sprintf("mean %s", o), ""), collapse = ", ")) else NULL)
}
