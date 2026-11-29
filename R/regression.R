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

# Model frame for a Dataset table: complete cases, categories as factors with the reference
# level first, outcome as numeric (linear) or 0/1 (logistic).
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

# Readable coefficient names: "Treatment: Drug vs Control", "Weight (g) (per 1 unit)"
coef_labels <- function(fit, rf, has_intercept = TRUE) {
  nm <- names(stats::coef(fit))
  if (has_intercept) nm <- nm[-1]
  vapply(nm, function(n) {
    n0 <- gsub("`", "", n)
    for (c in rf$cats) if (startsWith(n0, c) && nchar(n0) > nchar(c)) return(sprintf("%s: %s vs %s", c, substring(n0, nchar(c) + 1), levels(rf$data[[c]])[1]))
    sprintf("%s (per 1 unit)", n0)
  }, "", USE.NAMES = FALSE)
}

# Shared checks: sample size per parameter, collinearity, influential rows, rows left out
regression_checks <- function(fit, rf, kind, n_params = length(stats::coef(fit)) - 1, events = NULL) {
  k <- max(1L, as.integer(n_params))
  nev <- events %||% if (kind == "logistic") min(sum(rf$data[[rf$y]] == 1), sum(rf$data[[rf$y]] == 0)) else rf$n_used
  per <- nev / k
  what <- if (kind %in% c("logistic", "cox")) "events (or smaller group)" else "observations"
  rows <- list(check_row(sprintf("%s per parameter", if (kind %in% c("logistic", "cox")) "Events" else "Observations"),
    sprintf("%.1f (%d parameters)", per, k),
    if (per >= REG_MIN_PER_PARAM) "ok" else if (per >= 5) "warn" else "bad",
    if (per >= REG_MIN_PER_PARAM) sprintf("At least %d %s per estimated coefficient.", REG_MIN_PER_PARAM, what)
    else sprintf("Fewer than %d %s per coefficient: estimates can be unstable and over-optimistic. Use fewer predictors or more data.", REG_MIN_PER_PARAM, what)))
  if (rf$n_dropped > 0) rows <- c(rows, list(check_row("Missing values", sprintf("%d of %d rows left out", rf$n_dropped, rf$n_total), if (rf$n_dropped / rf$n_total > 0.1) "warn" else "ok",
    "Rows with a missing value in the outcome or a predictor are left out (complete cases). Even > 10% missingness can bias results if data are not missing completely at random (Sterne et al. 2009).")))
  if (length(rf$xs) >= 2 && k >= 2) {
    v <- suppressWarnings(tryCatch(car::vif(fit), error = function(e) NULL))
    if (!is.null(v)) {
      g <- if (is.matrix(v)) v[, "GVIF^(1/(2*Df))"]^2 else v
      worst <- max(g)
      rows <- c(rows, list(check_row("Collinearity (VIF)", sprintf("largest %.1f (%s)", worst, gsub("`", "", names(g)[which.max(g)])),
        if (worst < REG_VIF_HIGH) "ok" else "warn",
        if (worst < REG_VIF_HIGH) "Predictors are not strongly related to each other." else "Some predictors are strongly related: their separate effects are hard to tell apart (wide CIs).")))
    }
  }
  cd <- tryCatch(stats::cooks.distance(fit), error = function(e) NULL)
  if (!is.null(cd) && length(cd) == rf$n_used) {
    big <- sum(cd > 4 / rf$n_used, na.rm = TRUE)
    rows <- c(rows, list(check_row("Influential points (Cook's distance)", sprintf("%d row(s) above 4/n", big), if (big <= max(1, 0.05 * rf$n_used)) "ok" else "warn",
      if (big == 0) "No single row has a large influence on the fit." else "A few rows pull the fit noticeably; check them for errors (see the diagnostics graph).")))
  }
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
  s <- c(sprintf("The model explains %.0f%% of the variation in %s (R\u00b2 = %.2f, adjusted R\u00b2 = %.2f; F(%d, %d) = %.2f, %s), using %d rows%s.",
                 100 * sm$r.squared, y, sm$r.squared, sm$adj.r.squared, as.integer(fs[2]), as.integer(fs[3]), fs[1], p_phrase(p), rf$n_used,
                 if (rf$n_dropped) sprintf(" (%d left out for missing values)", rf$n_dropped) else ""),
         sprintf("%s: %s changes by %s (95%% CI %s to %s), %s, holding the other predictors constant.", main$Term,
                 y, fmt_num(main$Estimate), fmt_num(main$`CI lower`), fmt_num(main$`CI upper`), vapply(main$`p value`, p_phrase, "")),
         "Coefficients are associations adjusted for the other predictors in the model, not proof of cause and effect.")
  rep <- sprintf("A multiple linear regression of %s on %s (n = %d) explained %.0f%% of the variance, F(%d, %d) = %.2f, %s, adjusted R\u00b2 = %.2f. %s",
                 y, paste(rf$xs, collapse = ", "), rf$n_used, 100 * sm$r.squared, as.integer(fs[2]), as.integer(fs[3]), fs[1], p_phrase(p), sm$adj.r.squared,
                 paste(sprintf("%s: b = %s, 95%% CI [%s, %s], %s.", main$Term, fmt_num(main$Estimate), fmt_num(main$`CI lower`), fmt_num(main$`CI upper`),
                               vapply(main$`p value`, p_phrase, "")), collapse = " "))
  new_result("multi_linreg", main = main, p = unname(p), summary = s, report = rep, checks = checks,
             effect = list(name = "R\u00b2", value = sm$r.squared, size = ""),
             extra = list(fit = fit, frame = rf, r2 = sm$r.squared, adj_r2 = sm$adj.r.squared, n_sig = nrow(sig), kind = "linear",
                          tables = list(`Model fit` = data.frame(n = rf$n_used, `Rows left out` = rf$n_dropped, R2 = sm$r.squared, `Adjusted R2` = sm$adj.r.squared,
                                                                 F = unname(fs[1]), DFn = unname(fs[2]), DFd = unname(fs[3]), `p value` = unname(p), check.names = FALSE))))
}

run_logistic <- function(tbl, alpha = 0.05, opts = list()) {
  rf <- regression_frame(tbl, "logistic")
  inc_roc <- isTRUE(opts$include_roc %||% TRUE)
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
  auc <- if (inc_roc) tryCatch(as.numeric(pROC::auc(pROC::roc(rf$data[[rf$y]], stats::fitted(fit), quiet = TRUE, direction = "<"))), error = function(e) NA_real_) else NA_real_
  big_se <- any(co[-1, 2] > 10)
  checks <- rbind(regression_checks(fit, rf, "logistic"),
    check_row("Separation", if (sep || big_se) "detected" else "none", if (sep || big_se) "bad" else "ok",
              if (sep || big_se) "A predictor (or combination) predicts the outcome almost perfectly, so some odds ratios are infinite or meaningless. Remove or merge categories, or collect more data."
              else "No predictor separates the outcomes perfectly."))
  y <- rf$y; nev <- sum(rf$data[[y]])
  s <- c(sprintf("Outcome: %s = '%s' (%d of %d rows). The predictors together %s the odds (likelihood-ratio \u03c7\u00b2(%d) = %.2f, %s).%s",
                 y, rf$event, nev, rf$n_used, if (p < alpha) "significantly change" else "do not significantly change", df, lr, p_phrase(p),
                 if (inc_roc) sprintf(" In-sample (apparent) AUC = %.2f (may overestimate out-of-sample discrimination when samples are small; Harrell 2015).", auc)
                 else " Model ROC AUC calculation was turned off."),
         sprintf("%s: odds ratio %.2f (95%% CI %.2f to %.2f), %s, adjusted for the other predictors.", main$Term, main$`Odds ratio`, main$`CI lower`,
                 main$`CI upper`, vapply(main$`p value`, p_phrase, "")),
         "An odds ratio above 1 means higher odds of the outcome; below 1, lower odds. Continuous predictors are assumed to have a linear effect on the log-odds scale (Hosmer et al. 2013). Odds ratios are associations, not proof of cause and effect.",
         if (rf$n_dropped) sprintf("%d row(s) with missing values were left out.", rf$n_dropped) else NULL)
  rep <- sprintf("A logistic regression of %s ('%s'; %d events in %d observations) on %s was significant overall (likelihood-ratio \u03c7\u00b2(%d) = %.2f, %s%s). %s",
                 y, rf$event, nev, rf$n_used, paste(rf$xs, collapse = ", "), df, lr, p_phrase(p),
                 if (inc_roc) sprintf("; AUC = %.2f", auc) else "",
                 paste(sprintf("%s: OR = %.2f, 95%% CI [%.2f, %.2f], %s.", main$Term, main$`Odds ratio`, main$`CI lower`, main$`CI upper`,
                               vapply(main$`p value`, p_phrase, "")), collapse = " "))
  if (p >= alpha) rep <- sub("was significant overall", "was not significant overall", rep, fixed = TRUE)
  fit_tab <- data.frame(n = rf$n_used, Events = nev, `Rows left out` = rf$n_dropped, `LR chi-square` = lr, df = df,
                        `p value` = p, check.names = FALSE)
  if (inc_roc) fit_tab$AUC <- auc
  new_result("logistic", main = main, p = p, summary = s, report = rep, checks = checks,
             effect = if (inc_roc) list(name = "AUC", value = auc, size = if (is.finite(auc)) auc_words(auc) else "") else NULL,
             extra = list(fit = fit, frame = rf, kind = "logistic", event = rf$event, include_roc = inc_roc,
                          tables = list(`Model fit` = fit_tab)))
}

# Multivariable Cox proportional hazards regression (Dataset table with Time + Event) ----

cox_frame <- function(tbl) {
  r <- tbl$roles; d <- tbl$data; tc <- r$time; ec <- r$event; xs <- r$predictors
  if (is.null(tc) || !nzchar(tc) || is.null(ec) || !nzchar(ec) || !length(xs))
    stop("Multivariable Cox regression needs Time, Event (1 = happened, 0 = censored) and at least one predictor set in the Data assistant.", call. = FALSE)
  ty <- tbl$types %||% list()
  is_cat <- function(c) (ty[[c]] %||% (if (is.numeric(d[[c]])) "number" else "category")) %in% c("category", "binary", "ordinal")
  cols <- c(tc, ec, xs)
  ok <- Reduce(`&`, lapply(cols, function(c) {
    v <- d[[c]]; !is.na(v) & trimws(as.character(v)) != "" &
      (!c %in% c(tc, xs[!vapply(xs, is_cat, TRUE)]) | !is.na(suppressWarnings(as.numeric(v))))
  }), TRUE)
  m <- data.frame(row.names = seq_len(sum(ok)))
  tm <- suppressWarnings(as.numeric(d[[tc]][ok]))
  if (any(tm < 0)) stop("Survival times must be zero or positive.", call. = FALSE)
  ev_raw <- trimws(as.character(d[[ec]][ok])); lv_e <- unique(ev_raw)
  ev_num <- suppressWarnings(as.numeric(ev_raw))
  if (all(!is.na(ev_num) & ev_num %in% c(0, 1))) {
    ev <- as.integer(ev_num == 1)
  } else if (length(lv_e) == 2) {
    event_lbl <- tbl$reference[[ec]] %||% { nonref <- setdiff(lv_e, guess_reference(lv_e)); nonref[1] }
    ev <- as.integer(ev_raw == event_lbl)
  } else {
    stop(sprintf("Event column '%s' must contain 0/1 or exactly two event states.", ec), call. = FALSE)
  }
  if (sum(ev) < 2) stop("Cox regression needs at least 2 events.", call. = FALSE)
  m[[tc]] <- tm; m[[ec]] <- ev
  for (c in xs) {
    v <- d[[c]][ok]
    if (is_cat(c)) {
      s <- trimws(as.character(v)); lv <- unique(s); ref <- tbl$reference[[c]] %||% guess_reference(lv)
      m[[c]] <- factor(s, levels = c(ref, setdiff(lv, ref)))
      if (nlevels(m[[c]]) < 2) stop(sprintf("Predictor '%s' has only one category among the complete rows.", c), call. = FALSE)
    } else m[[c]] <- suppressWarnings(as.numeric(v))
  }
  fml <- stats::as.formula(sprintf("survival::Surv(`%s`, `%s`) ~ %s", tc, ec, paste(sprintf("`%s`", xs), collapse = " + ")))
  list(data = m, formula = fml, time = tc, event = ec, xs = xs, cats = xs[vapply(xs, is_cat, TRUE)],
       n_used = sum(ok), n_dropped = sum(!ok), n_total = nrow(d), n_events = sum(ev), y = ec)
}

run_multi_cox <- function(tbl, alpha = 0.05) {
  cf <- cox_frame(tbl)
  sep <- FALSE
  fit <- withCallingHandlers(survival::coxph(cf$formula, data = cf$data),
    warning = function(w) { if (grepl("converg|infinite|ran out", conditionMessage(w), ignore.case = TRUE)) { sep <<- TRUE; invokeRestart("muffleWarning") } })
  sm <- summary(fit, conf.int = 1 - alpha)
  co <- sm$coefficients; ci <- sm$conf.int
  lab <- coef_labels(fit, cf, has_intercept = FALSE)
  main <- data.frame(Term = lab, `Hazard ratio` = ci[, 1], `CI lower` = ci[, 3],
                     `CI upper` = ci[, 4], `log HR` = co[, "coef"],
                     SE = co[, "se(coef)"], z = co[, "z"], `p value` = co[, "Pr(>|z|)"],
                     check.names = FALSE, row.names = NULL)
  lr <- unname(sm$logtest["test"]); df <- unname(sm$logtest["df"]); p <- unname(sm$logtest["pvalue"])
  c_idx <- unname(sm$concordance["C"])
  zph <- tryCatch(survival::cox.zph(fit), error = function(e) NULL)
  ph_p <- if (!is.null(zph)) unname(zph$table["GLOBAL", "p"]) else NA_real_
  ph_ok <- is.na(ph_p) || ph_p > 0.05
  big_se <- any(!is.finite(co[, "se(coef)"]) | co[, "se(coef)"] > 10)
  checks <- rbind(
    regression_checks(fit, cf, "cox", n_params = nrow(co), events = cf$n_events),
    check_row("Proportional hazards", if (is.na(ph_p)) "could not test" else sprintf("Schoenfeld global p = %s", fmt_p(ph_p)),
              if (ph_ok) "ok" else "warn",
              if (ph_ok) "Proportional hazards assumption is consistent across predictors (Grambsch & Therneau 1994)."
              else "Schoenfeld residuals suggest non-proportional hazards (p <= 0.05): hazard ratios represent time-averaged effects."),
    if (sep || big_se) check_row("Convergence / monotone likelihood", "detected", "bad",
      "A predictor perfectly separates events, making some hazard ratios unstable or infinite. Simplify categories or collect more events.")
  )
  zph_tab <- if (!is.null(zph)) as.data.frame(cbind(Term = rownames(zph$table), as.data.frame(zph$table)), row.names = NULL) else NULL
  s <- c(
    sprintf("Multivariable Cox model (%d events in %d rows%s): likelihood-ratio \u03c7\u00b2(%d) = %.2f, %s; Harrell's C-index = %.2f.",
            cf$n_events, cf$n_used, if (cf$n_dropped) sprintf(", %d left out for missing values", cf$n_dropped) else "", df, lr, p_phrase(p), c_idx),
    sprintf("%s: hazard ratio %.2f (95%% CI %.2f to %.2f), %s, adjusted for the other predictors.", main$Term, main$`Hazard ratio`, main$`CI lower`,
            main$`CI upper`, vapply(main$`p value`, p_phrase, "")),
    "Hazard ratios above 1 mean higher hazard (earlier event); below 1, lower hazard. Proportional hazards checked via Schoenfeld residuals (Grambsch & Therneau 1994)."
  )
  rep <- sprintf("A multivariable Cox proportional hazards model (%d events in %d observations) on %s was %s overall (likelihood-ratio \u03c7\u00b2(%d) = %.2f, %s; concordance = %.2f). %s",
                 cf$n_events, cf$n_used, paste(cf$xs, collapse = ", "),
                 if (p < alpha) "statistically significant" else "not statistically significant", df, lr, p_phrase(p), c_idx,
                 paste(sprintf("%s: HR = %.2f, 95%% CI [%.2f, %.2f], %s.", main$Term, main$`Hazard ratio`, main$`CI lower`, main$`CI upper`,
                               vapply(main$`p value`, p_phrase, "")), collapse = " "))
  extra_tabs <- Filter(Negate(is.null), list(
    `Model fit` = data.frame(n = cf$n_used, Events = cf$n_events, `Rows left out` = cf$n_dropped, `LR chi-square` = lr, df = df, `p value` = p, Concordance = c_idx, check.names = FALSE),
    `Proportional hazards (Schoenfeld)` = zph_tab
  ))
  new_result("multi_cox", main = main, p = p, summary = s, report = rep, checks = checks,
             effect = list(name = "Concordance (C-index)", value = c_idx, size = ""),
             extra = list(fit = fit, frame = cf, kind = "cox", tables = extra_tabs))
}

# Count regression: Poisson & Negative-binomial (Dataset table with integer count outcome) --

# Cameron & Trivedi (1990) auxiliary overdispersion test + Pearson dispersion ratio.
poisson_overdisp_test <- function(fit) {
  phi <- sum(stats::residuals(fit, type = "pearson")^2) / max(1, fit$df.residual)
  mu <- stats::fitted(fit); y <- fit$y
  z_aux <- ((y - mu)^2 - y) / mu
  ct_p <- tryCatch({
    sm <- summary(stats::lm(z_aux ~ 0 + mu))$coefficients
    stats::pt(sm[1, 3], df = length(y) - 1, lower.tail = FALSE)
  }, error = function(e) NA_real_)
  over <- (is.finite(phi) && phi > 1.5) || (is.finite(ct_p) && ct_p <= 0.05 && phi > 1.2)
  list(phi = phi, p = ct_p, overdispersed = over)
}

run_poisson <- function(tbl, alpha = 0.05) {
  rf <- regression_frame(tbl, "linear")
  yv <- rf$data[[rf$y]]
  if (any(yv < 0 | yv != round(yv))) stop(sprintf("Poisson regression requires non-negative whole-number counts; '%s' has decimals or negatives.", rf$y), call. = FALSE)
  fit <- stats::glm(rf$formula, data = rf$data, family = stats::poisson())
  co <- summary(fit)$coefficients
  ci <- suppressMessages(tryCatch(stats::confint(fit, level = 1 - alpha), error = function(e) stats::confint.default(fit, level = 1 - alpha)))
  if (is.null(dim(ci))) ci <- rbind(ci)
  lab <- coef_labels(fit, rf)
  main <- data.frame(Term = lab, `Incidence rate ratio` = exp(co[-1, 1]), `CI lower` = exp(ci[-1, 1]), `CI upper` = exp(ci[-1, 2]),
                     `log IRR` = co[-1, 1], SE = co[-1, 2], z = co[-1, 3], `p value` = co[-1, 4], check.names = FALSE, row.names = NULL)
  lr <- fit$null.deviance - fit$deviance; df <- fit$df.null - fit$df.residual
  p <- stats::pchisq(lr, df, lower.tail = FALSE)
  fit0 <- stats::glm(stats::reformulate("1", response = sprintf("`%s`", rf$y)), data = rf$data, family = stats::poisson())
  pr2 <- 1 - as.numeric(stats::logLik(fit)) / as.numeric(stats::logLik(fit0))
  od <- poisson_overdisp_test(fit)
  checks <- rbind(
    regression_checks(fit, rf, "linear"),
    check_row("Overdispersion", sprintf("dispersion \u03c6 = %.2f; Cameron-Trivedi p = %s", od$phi, fmt_p(od$p)),
              if (od$overdispersed) "bad" else "ok",
              if (od$overdispersed) "Counts have extra variation beyond Poisson (variance > mean), which narrows Poisson SEs and inflates false positives; switch to negative-binomial regression (Cameron & Trivedi 1990)."
              else "Variance matches the Poisson mean-variance assumption.")
  )
  y <- rf$y
  s <- c(
    sprintf("Poisson regression of count outcome '%s' (n = %d%s): likelihood-ratio \u03c7\u00b2(%d) = %.2f, %s, McFadden pseudo-R\u00b2 = %.2f.",
            y, rf$n_used, if (rf$n_dropped) sprintf(", %d left out for missing values", rf$n_dropped) else "", df, lr, p_phrase(p), pr2),
    sprintf("%s: incidence rate ratio (IRR) = %.2f (95%% CI %.2f to %.2f), %s, adjusted for the other predictors.",
            main$Term, main$`Incidence rate ratio`, main$`CI lower`, main$`CI upper`, vapply(main$`p value`, p_phrase, "")),
    if (od$overdispersed) "Caution: strong overdispersion detected (\u03c6 = " |> paste0(sprintf("%.2f). Use negative-binomial regression for reliable CIs and p values.", od$phi)) else "An IRR > 1 indicates higher expected counts per unit predictor increase."
  )
  rep <- sprintf("A Poisson regression of %s on %s (n = %d) was %s overall (likelihood-ratio \u03c7\u00b2(%d) = %.2f, %s; pseudo-R\u00b2 = %.2f). %s",
                 y, paste(rf$xs, collapse = ", "), rf$n_used,
                 if (p < alpha) "significant" else "not significant", df, lr, p_phrase(p), pr2,
                 paste(sprintf("%s: IRR = %.2f, 95%% CI [%.2f, %.2f], %s.", main$Term, main$`Incidence rate ratio`, main$`CI lower`, main$`CI upper`,
                               vapply(main$`p value`, p_phrase, "")), collapse = " "))
  new_result("poisson_reg", main = main, p = p, summary = s, report = rep, checks = checks,
             effect = list(name = "Pseudo R\u00b2", value = pr2, size = ""),
             extra = list(fit = fit, frame = rf, kind = "poisson", overdisp = od,
                          tables = list(`Model fit` = data.frame(n = rf$n_used, `Rows left out` = rf$n_dropped, `LR chi-square` = lr, df = df, `p value` = p,
                                                                 `Pseudo R squared` = pr2, Dispersion = od$phi, check.names = FALSE))))
}

run_negbin <- function(tbl, alpha = 0.05) {
  rf <- regression_frame(tbl, "linear")
  yv <- rf$data[[rf$y]]
  if (any(yv < 0 | yv != round(yv))) stop(sprintf("Negative-binomial regression requires non-negative whole-number counts; '%s' has decimals or negatives.", rf$y), call. = FALSE)
  fit <- suppressWarnings(MASS::glm.nb(rf$formula, data = rf$data))
  fit0 <- suppressWarnings(MASS::glm.nb(stats::reformulate("1", response = sprintf("`%s`", rf$y)), data = rf$data))
  co <- summary(fit)$coefficients
  ci <- suppressMessages(tryCatch(stats::confint(fit, level = 1 - alpha), error = function(e) stats::confint.default(fit, level = 1 - alpha)))
  if (is.null(dim(ci))) ci <- rbind(ci)
  lab <- coef_labels(fit, rf)
  main <- data.frame(Term = lab, `Incidence rate ratio` = exp(co[-1, 1]), `CI lower` = exp(ci[-1, 1]), `CI upper` = exp(ci[-1, 2]),
                     `log IRR` = co[-1, 1], SE = co[-1, 2], z = co[-1, 3], `p value` = co[-1, 4], check.names = FALSE, row.names = NULL)
  lr <- max(0, 2 * (as.numeric(stats::logLik(fit)) - as.numeric(stats::logLik(fit0))))
  df <- length(stats::coef(fit)) - 1L
  p <- stats::pchisq(lr, df, lower.tail = FALSE)
  pr2 <- 1 - as.numeric(stats::logLik(fit)) / as.numeric(stats::logLik(fit0))
  phi <- sum(stats::residuals(fit, type = "pearson")^2) / max(1, fit$df.residual)
  checks <- rbind(
    regression_checks(fit, rf, "linear"),
    check_row("Negative-binomial dispersion", sprintf("\u03b8 = %.2f; Pearson \u03c6 = %.2f", fit$theta, phi),
              if (phi >= 0.5 && phi <= 2.0) "ok" else "warn",
              "Dispersion parameter \u03b8 accommodates extra count variation beyond Poisson (Venables & Ripley 2002).")
  )
  y <- rf$y
  s <- c(
    sprintf("Negative-binomial regression of count outcome '%s' (n = %d%s): likelihood-ratio \u03c7\u00b2(%d) = %.2f, %s; \u03b8 = %.2f, pseudo-R\u00b2 = %.2f.",
            y, rf$n_used, if (rf$n_dropped) sprintf(", %d left out for missing values", rf$n_dropped) else "", df, lr, p_phrase(p), fit$theta, pr2),
    sprintf("%s: incidence rate ratio (IRR) = %.2f (95%% CI %.2f to %.2f), %s, adjusted for the other predictors.",
            main$Term, main$`Incidence rate ratio`, main$`CI lower`, main$`CI upper`, vapply(main$`p value`, p_phrase, "")),
    "An IRR > 1 indicates higher expected counts per unit predictor increase while accounting for overdispersion."
  )
  rep <- sprintf("A negative-binomial regression of %s on %s (n = %d; \u03b8 = %.2f) was %s overall (likelihood-ratio \u03c7\u00b2(%d) = %.2f, %s; pseudo-R\u00b2 = %.2f). %s",
                 y, paste(rf$xs, collapse = ", "), rf$n_used, fit$theta,
                 if (p < alpha) "significant" else "not significant", df, lr, p_phrase(p), pr2,
                 paste(sprintf("%s: IRR = %.2f, 95%% CI [%.2f, %.2f], %s.", main$Term, main$`Incidence rate ratio`, main$`CI lower`, main$`CI upper`,
                               vapply(main$`p value`, p_phrase, "")), collapse = " "))
  new_result("negbin_reg", main = main, p = p, summary = s, report = rep, checks = checks,
             effect = list(name = "Pseudo R\u00b2", value = pr2, size = ""),
             extra = list(fit = fit, frame = rf, kind = "negbin",
                          tables = list(`Model fit` = data.frame(n = rf$n_used, `Rows left out` = rf$n_dropped, `LR chi-square` = lr, df = df, `p value` = p,
                                                                 `Pseudo R squared` = pr2, Theta = fit$theta, Dispersion = phi, check.names = FALSE))))
}

# Ordinal logistic regression (Proportional odds; McCullagh 1980; MASS::polr) --------------

ordinal_frame <- function(tbl) {
  r <- tbl$roles; d <- tbl$data; y <- r$outcome; xs <- r$predictors
  if (is.null(y) || !length(xs)) stop("Choose an ordered outcome and at least one predictor.", call. = FALSE)
  ty <- tbl$types %||% list()
  is_cat <- function(c) (ty[[c]] %||% (if (is.numeric(d[[c]])) "number" else "category")) %in% c("category", "binary", "ordinal")
  cols <- c(y, xs)
  ok <- Reduce(`&`, lapply(cols, function(c) {
    v <- d[[c]]; !is.na(v) & trimws(as.character(v)) != "" &
      (c == y || is_cat(c) || !is.na(suppressWarnings(as.numeric(v))))
  }), TRUE)
  yv <- trimws(as.character(d[[y]][ok]))
  ord_lv <- tbl$order[[y]]
  if (is.null(ord_lv) || !all(unique(yv) %in% ord_lv)) {
    uv <- unique(yv); key <- norm_txt(uv)
    hit <- Filter(function(s) all(key %in% s), ORDERED_SETS)
    if (length(hit)) ord_lv <- uv[order(match(key, hit[[1]]))]
    else {
      num <- suppressWarnings(as.numeric(uv))
      ord_lv <- if (all(!is.na(num))) uv[order(num)] else sort(uv)
    }
  } else {
    ord_lv <- ord_lv[ord_lv %in% unique(yv)]
  }
  if (length(ord_lv) < 3) stop(sprintf("Ordinal logistic regression needs at least 3 ordered categories in '%s'; use binary logistic regression for 2.", y), call. = FALSE)
  m <- data.frame(row.names = seq_len(sum(ok)))
  m[[y]] <- ordered(yv, levels = ord_lv)
  for (c in xs) {
    v <- d[[c]][ok]
    if (is_cat(c)) {
      s <- trimws(as.character(v)); lv <- unique(s); ref <- tbl$reference[[c]] %||% guess_reference(lv)
      m[[c]] <- factor(s, levels = c(ref, setdiff(lv, ref)))
      if (nlevels(m[[c]]) < 2) stop(sprintf("Predictor '%s' has only one category among the complete rows.", c), call. = FALSE)
    } else m[[c]] <- suppressWarnings(as.numeric(v))
  }
  fml <- stats::reformulate(sprintf("`%s`", xs), response = sprintf("`%s`", y))
  list(data = m, formula = fml, y = y, xs = xs, cats = xs[vapply(xs, is_cat, TRUE)],
       order = ord_lv, n_used = sum(ok), n_dropped = sum(!ok), n_total = nrow(d))
}

run_ordinal <- function(tbl, alpha = 0.05) {
  rf <- ordinal_frame(tbl)
  fit <- MASS::polr(rf$formula, data = rf$data, Hess = TRUE, method = "logistic")
  fit0 <- MASS::polr(stats::reformulate("1", response = sprintf("`%s`", rf$y)), data = rf$data, Hess = TRUE, method = "logistic")
  beta <- stats::coef(fit); k <- length(beta)
  vc <- tryCatch(stats::vcov(fit)[seq_len(k), seq_len(k), drop = FALSE], error = function(e) matrix(NA_real_, k, k))
  se <- sqrt(diag(vc)); z <- beta / se; pv <- 2 * stats::pnorm(-abs(z))
  ci <- suppressMessages(tryCatch(stats::confint(fit, level = 1 - alpha),
                                  error = function(e) cbind(beta - stats::qnorm(1 - alpha / 2) * se, beta + stats::qnorm(1 - alpha / 2) * se)))
  if (is.null(dim(ci))) ci <- rbind(ci)
  lab <- coef_labels(fit, rf, has_intercept = FALSE)
  main <- data.frame(Term = lab, `Odds ratio` = exp(beta), `CI lower` = exp(ci[, 1]), `CI upper` = exp(ci[, 2]),
                     `log OR` = unname(beta), SE = unname(se), z = unname(z), `p value` = unname(pv), check.names = FALSE, row.names = NULL)
  lr <- max(0, 2 * (as.numeric(stats::logLik(fit)) - as.numeric(stats::logLik(fit0))))
  df <- k; p <- stats::pchisq(lr, df, lower.tail = FALSE)
  pr2 <- 1 - as.numeric(stats::logLik(fit)) / as.numeric(stats::logLik(fit0))
  # Check proportional odds across cumulative thresholds
  yv_int <- as.integer(rf$data[[rf$y]]); J <- nlevels(rf$data[[rf$y]])
  cut_coefs <- lapply(seq_len(J - 1), function(j) {
    dm <- rf$data; dm$.bin <- as.integer(yv_int > j)
    f_bin <- stats::update(rf$formula, .bin ~ .)
    suppressWarnings(tryCatch(stats::coef(stats::glm(f_bin, data = dm, family = stats::binomial()))[-1], error = function(e) rep(NA_real_, k)))
  })
  cmat <- if (all(lengths(cut_coefs) == k)) do.call(cbind, cut_coefs) else NULL
  po_drift <- if (is.matrix(cmat) && ncol(cmat) >= 2 && all(is.finite(cmat)) && all(is.finite(se))) {
    max(apply(cmat, 1, function(r) diff(range(r))) / pmax(se, 1e-6)) > 2.5
  } else FALSE
  min_grp <- min(as.numeric(table(rf$data[[rf$y]])))
  checks <- rbind(
    regression_checks(fit, rf, "ordinal", n_params = k, events = rf$n_used - max(as.numeric(table(rf$data[[rf$y]])))),
    check_row("Smallest category count", sprintf("%d in smallest outcome level (%s)", min_grp, paste(rf$order, collapse = " < ")),
              if (min_grp >= 5) "ok" else "warn",
              if (min_grp >= 5) "Enough observations in every ordered level." else "Very few observations in at least one ordered level; thresholds and SEs may be imprecise."),
    check_row("Proportional odds (parallel slopes)", if (po_drift) "slopes vary across cut-points" else "roughly parallel",
              if (po_drift) "warn" else "ok",
              if (po_drift) "Binary cumulative odds ratios shift across thresholds (> 2.5 SE); interpret the common proportional odds ratio as an average effect across levels (McCullagh 1980; Harrell 2015)."
              else "Common-slope proportional odds assumption looks reasonable across thresholds.")
  )
  thresh <- data.frame(Threshold = names(fit$zeta), `log odds` = unname(fit$zeta), SE = summary(fit)$coefficients[(k + 1):nrow(summary(fit)$coefficients), "Std. Error"], check.names = FALSE)
  s <- c(
    sprintf("Ordinal logistic regression (proportional odds) for '%s' (%s; n = %d%s): likelihood-ratio \u03c7\u00b2(%d) = %.2f, %s, pseudo-R\u00b2 = %.2f.",
            rf$y, paste(rf$order, collapse = " < "), rf$n_used, if (rf$n_dropped) sprintf(", %d left out", rf$n_dropped) else "", df, lr, p_phrase(p), pr2),
    sprintf("%s: common odds ratio = %.2f (95%% CI %.2f to %.2f), %s, adjusted for the other predictors.",
            main$Term, main$`Odds ratio`, main$`CI lower`, main$`CI upper`, vapply(main$`p value`, p_phrase, "")),
    "An odds ratio > 1 means higher predictor values shift the outcome toward higher ordered categories, without treating ordinal categories as equally spaced numbers (Liddell & Kruschke 2018)."
  )
  rep <- sprintf("An ordinal logistic regression (proportional odds model; MASS::polr) of %s (%s; n = %d) on %s was %s overall (likelihood-ratio \u03c7\u00b2(%d) = %.2f, %s; McFadden pseudo-R\u00b2 = %.2f). %s",
                 rf$y, paste(rf$order, collapse = " < "), rf$n_used, paste(rf$xs, collapse = ", "),
                 if (p < alpha) "statistically significant" else "not statistically significant", df, lr, p_phrase(p), pr2,
                 paste(sprintf("%s: OR = %.2f, 95%% CI [%.2f, %.2f], %s.", main$Term, main$`Odds ratio`, main$`CI lower`, main$`CI upper`,
                               vapply(main$`p value`, p_phrase, "")), collapse = " "))
  new_result("ordinal_reg", main = main, p = p, summary = s, report = rep, checks = checks,
             effect = list(name = "Pseudo R\u00b2", value = pr2, size = ""),
             extra = list(fit = fit, frame = rf, kind = "ordinal",
                          tables = list(`Model fit` = data.frame(n = rf$n_used, `Rows left out` = rf$n_dropped, `LR chi-square` = lr, df = df, `p value` = p,
                                                                 `Pseudo R squared` = pr2, check.names = FALSE),
                                        `Thresholds (cut-points)` = thresh)))
}

# Plots -------------------------------------------------------------------------------------
FOREST_COLS <- c("p < \u03b1" = "#2457C5", "not significant" = "#FFFFFF")

# Forest plot of coefficients (linear), odds ratios (logistic / ordinal), hazard ratios (Cox),
# or incidence rate ratios (Poisson / negative-binomial) with 95% CIs.
plot_forest <- function(result, spec) {
  m <- result$main; kind <- result$extra$kind %||% "linear"; lin <- identical(kind, "linear")
  m$est <- switch(kind,
                  linear = m$Estimate,
                  cox = m$`Hazard ratio`,
                  poisson = , negbin = m$`Incidence rate ratio`,
                  m$`Odds ratio`)
  ord <- if (identical(spec$fo_sort, "estimate")) order(m$est) else rev(seq_len(nrow(m)))
  f2 <- function(x) formatC(x, digits = 2, format = "f")
  m$lab <- if (isTRUE(spec$fo_values)) sprintf("%s   %s (%s to %s)", m$Term, f2(m$est), f2(m$`CI lower`), f2(m$`CI upper`)) else m$Term
  m$lab <- factor(m$lab, levels = m$lab[ord])
  m$sig <- factor(ifelse(m$`p value` < (result$alpha %||% 0.05), "p < \u03b1", "not significant"), levels = names(FOREST_COLS))
  cols <- FOREST_COLS; cu <- spec$colors %||% character()
  for (i in seq_along(cols)) if (length(cu) >= i && !is.na(cu[i]) && nzchar(cu[i])) cols[i] <- cu[i]
  xlab_def <- switch(kind,
                     linear = sprintf("Change in %s\n(95%% CI)", result$extra$frame$y),
                     cox = "Hazard ratio\n(95% CI, log scale)",
                     poisson = , negbin = "Incidence rate ratio\n(95% CI, log scale)",
                     ordinal = "Proportional odds ratio\n(95% CI, log scale)",
                     "Odds ratio\n(95% CI, log scale)")
  cap_def <- switch(kind,
                    linear = "Adjusted for the other predictors in the model.",
                    cox = "Hazard ratios adjusted for all predictors.",
                    poisson = , negbin = "Incidence rate ratios adjusted for all predictors.",
                    ordinal = sprintf("Proportional odds ratio for higher '%s', adjusted for all predictors.", result$extra$frame$y),
                    sprintf("Odds of %s = '%s', adjusted for the other predictors.", result$extra$frame$y, result$extra$event))
  p <- ggplot2::ggplot(m, ggplot2::aes(x = est, y = lab)) +
    (if (isTRUE(spec$fo_ref_line %||% TRUE)) ggplot2::geom_vline(xintercept = if (lin) 0 else 1, linetype = "dashed", colour = "grey50", linewidth = spec$line_width * 0.7)) +
    ggplot2::geom_errorbar(ggplot2::aes(xmin = `CI lower`, xmax = `CI upper`), width = spec$err_width %||% 0.2, linewidth = spec$line_width, orientation = "y") +
    ggplot2::geom_point(ggplot2::aes(fill = sig), shape = if (as.integer(spec$point_shape %||% 16) %in% c(15, 0)) 22 else if (as.integer(spec$point_shape %||% 16) %in% c(17, 2)) 24 else if (as.integer(spec$point_shape %||% 16) == 18) 23 else 21,
                        size = spec$point_size * 1.3, colour = "black", stroke = spec$line_width * 0.8) +
    ggplot2::scale_fill_manual(values = cols, name = NULL, drop = FALSE) +
    ggplot2::labs(x = spec$x_title %||% xlab_def, y = spec$y_title, caption = cap_def)
  xl <- c(spec$y_min %||% NA, spec$y_max %||% NA); xl <- if (all(is.na(xl))) NULL else xl      # "Y min / max" set the effect axis
  p + if (!lin) ggplot2::scale_x_log10(limits = xl, oob = scales::oob_keep) else ggplot2::scale_x_continuous(limits = xl, oob = scales::oob_keep)
}

# Linear model diagnostics: residuals vs fitted, and normal Q-Q plot of residuals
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

# Logistic: predicted probability across the first numeric predictor (others at their mean or
# reference level), with a 95% CI band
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
