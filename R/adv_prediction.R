# Prediction models and validation (Shiny-free).
#   pred_model       model building (splines, interactions, stepwise AIC/BIC, lasso/ridge/elastic
#                    net) + bootstrap optimism correction of the whole procedure, calibration,
#                    Brier score, nomogram, selection stability (Harrell et al. 1996;
#                    Steyerberg et al. 2001; Heinze et al. 2018)
#   pred_univariable unadjusted associations, one predictor at a time (descriptive only)
#   firth            Firth bias-reduced logistic regression with profile penalised-likelihood CIs
#   dca              decision curve analysis (Vickers & Elkin 2006)
#   nri_idi          added value of new predictors: NRI, IDI, change in AUC (Pencina et al. 2008)
#   pred_samplesize  minimum sample size for developing a prediction model (Riley et al. 2020)

# ---- model fitting for one procedure -------------------------------------------------------

# Build the modelling frame: outcome + predictors, complete cases
pred_frame <- function(d, roles, type, event_value = NULL) {
  preds <- roles$predictors
  X <- adv_predictors(d, preds)
  if (type == "cox") {
    y <- data.frame(.time = adv_num(d[[roles$time]]), .event = adv_event(d[[roles$event]]))
  } else if (type == "logistic") y <- data.frame(.y = adv_binary(d[[roles$outcome]], event_value))
  else y <- data.frame(.y = adv_num(d[[roles$outcome]]))
  cc <- adv_complete(cbind(y, X))
  cc
}

pred_type <- function(d, roles, type) {
  if (type != "auto") return(type)
  if (!is.null(roles$time) && nzchar(roles$time) && !is.null(roles$event) && nzchar(roles$event)) return("cox")
  y <- d[[roles$outcome]]; u <- unique(stats::na.omit(y))
  if (length(u) == 2) "logistic" else "linear"
}

pred_formula <- function(type, rhs) stats::as.formula(paste(if (type == "cox") "survival::Surv(.time, .event)" else ".y", "~", if (nzchar(rhs)) rhs else "1"))

# Fit one model-building procedure on data `dat`. Returns list(fit, kind, lp(newdata), terms_used)
pred_fit <- function(dat, spec) {
  type <- spec$type; .d <- dat; here <- environment()
  f <- pred_formula(type, spec$rhs); environment(f) <- here
  # the data are kept as `.d` in this frame so that stepAIC/update/predict can find them again
  fit_full <- function(form, data = NULL) { environment(form) <- here
    eval(switch(type, linear = bquote(stats::lm(.(form), data = .d)),
                logistic = bquote(suppressWarnings(stats::glm(.(form), family = stats::binomial, data = .d))),
                cox = bquote(survival::coxph(.(form), data = .d, model = TRUE))), here) }
  sel <- spec$selection
  if (sel %in% c("none", "backward_aic", "forward_aic", "both_aic", "backward_bic")) {
    fit <- fit_full(f)
    if (sel != "none") {
      k <- if (sel == "backward_bic") log(if (type == "cox") sum(dat$.event) else nrow(dat)) else 2
      dirn <- switch(sel, forward_aic = "forward", both_aic = "both", "backward")
      if (dirn == "forward") {
        start <- if (type != "cox") fit_full(pred_formula(type, "1"))
        if (type == "cox") {   # coxph cannot fit a null model as a start for stepAIC; use backward from full then add
          fit <- eval(quote(suppressWarnings(MASS::stepAIC(fit, direction = "both", k = k, trace = 0))), here)
        } else fit <- eval(quote(suppressWarnings(MASS::stepAIC(start, scope = list(lower = ~1, upper = f), direction = "forward", k = k, trace = 0))), here)
      } else fit <- eval(quote(suppressWarnings(MASS::stepAIC(fit, direction = dirn, k = k, trace = 0))), here)
    }
    tl <- attr(stats::terms(fit), "term.labels")
    lp <- function(newdata) { p <- if (type == "cox") stats::predict(fit, newdata = newdata, type = "lp", reference = "zero") else if (type == "linear") stats::predict(fit, newdata = newdata) else stats::predict(fit, newdata = newdata, type = "link"); as.numeric(p) }
    if (type == "cox" && !length(tl)) lp <- function(newdata) rep(0, nrow(newdata))
    return(list(fit = fit, lp = lp, terms = tl, kind = "glm"))
  }
  # penalised: lasso (alpha 1), ridge (alpha 0), elastic net (alpha in between)
  adv_need("glmnet")
  mf <- stats::model.frame(f, dat); tt <- stats::terms(mf)
  X <- stats::model.matrix(tt, mf)[, -1, drop = FALSE]
  assign <- attr(stats::model.matrix(tt, mf), "assign")[-1]; tl_all <- attr(tt, "term.labels")
  alpha <- switch(sel, lasso = 1, ridge = 0, elastic_net = spec$alpha %||% 0.5)
  y <- if (type == "cox") survival::Surv(dat$.time, dat$.event) else dat$.y
  fam <- switch(type, linear = "gaussian", logistic = "binomial", cox = "cox")
  cv <- glmnet::cv.glmnet(X, y, family = fam, alpha = alpha, nfolds = min(10, nrow(X)), standardize = TRUE)
  lam <- if (identical(spec$lambda, "min")) cv$lambda.min else cv$lambda.1se
  b <- as.matrix(stats::coef(cv, s = lam))
  nz <- rownames(b)[abs(b[, 1]) > 0 & rownames(b) != "(Intercept)"]
  used <- unique(tl_all[assign[colnames(X) %in% nz]])
  tt2 <- stats::delete.response(tt)
  lp <- function(newdata) {
    mm <- stats::model.matrix(tt2, stats::model.frame(tt2, newdata, xlev = stats::.getXlevels(tt, mf)))[, -1, drop = FALSE]
    as.numeric(stats::predict(cv, newx = mm, s = lam, type = "link"))
  }
  list(fit = cv, lp = lp, terms = used, kind = "glmnet", lambda = lam, coef = b, X = X, alpha = alpha, family = fam, y = y)
}

# ---- performance measures ----------------------------------------------------------------

# Concordance (AUC) for a binary outcome, by ranks
c_binary <- function(y, p) { r <- rank(p); n1 <- sum(y == 1); n0 <- sum(y == 0); (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0) }

# Breslow cumulative baseline hazard from training data and linear predictor
# (Efron correction for tied event times, as survival::survfit.coxph uses with ties = "efron")
breslow_H0 <- function(time, event, lp) {
  et <- sort(unique(time[event == 1])); r <- exp(lp)
  h <- vapply(et, function(s) { dd <- event == 1 & time == s; k <- sum(dd); S <- sum(r[time >= s]); D <- sum(r[dd])
    sum(1 / (S - (seq_len(k) - 1) / k * D)) }, 0)
  list(time = et, H = cumsum(h))
}
H0_at <- function(b, t) { i <- findInterval(t, b$time); ifelse(i == 0, 0, b$H[pmax(i, 1)]) }

# Kaplan-Meier of the censoring distribution, G(t) (for IPCW)
km_censor <- function(time, event) { f <- survival::survfit(survival::Surv(time, 1 - event) ~ 1); function(t, left = FALSE) {
  s <- c(1, f$surv); tt <- c(0, f$time); i <- findInterval(t, tt, left.open = left); s[pmax(i, 1)] } }

# IPCW Brier score at horizon t (Graf et al. 1999) for predicted event risk r_t
brier_ipcw <- function(time, event, risk_t, t) {
  G <- km_censor(time, event)
  w_ev <- ifelse(time <= t & event == 1, 1 / G(time, left = TRUE), 0)
  w_alive <- ifelse(time > t, 1 / G(t), 0)
  mean(w_ev * (1 - risk_t)^2 + w_alive * risk_t^2)
}

# Performance of predictions lp on data dat (type-specific). base: Breslow baseline for Cox risk.
pred_perf <- function(type, dat, lp, horizon = NA, base = NULL) {
  if (type == "logistic") {
    y <- dat$.y; p <- stats::plogis(lp)
    slope <- if (stats::sd(lp) > 0) unname(stats::coef(suppressWarnings(stats::glm(y ~ lp, family = stats::binomial)))[2]) else NA_real_
    citl <- unname(stats::coef(suppressWarnings(stats::glm(y ~ 1, offset = lp, family = stats::binomial)))[1])
    return(c(C = c_binary(y, p), Brier = mean((y - p)^2), `Calibration slope` = slope, `Calibration-in-the-large` = citl))
  }
  if (type == "linear") {
    y <- dat$.y
    slope <- if (stats::sd(lp) > 0) unname(stats::coef(stats::lm(y ~ lp))[2]) else NA_real_
    return(c(R2 = 1 - sum((y - lp)^2) / sum((y - mean(y))^2), RMSE = sqrt(mean((y - lp)^2)), `Calibration slope` = slope))
  }
  s <- survival::Surv(dat$.time, dat$.event)
  C <- if (stats::sd(lp) > 0) survival::concordance(s ~ lp, reverse = TRUE)$concordance else 0.5
  slope <- if (stats::sd(lp) > 0) unname(stats::coef(survival::coxph(s ~ lp))[1]) else NA_real_
  out <- c(C = C, `Calibration slope` = slope)
  if (is.finite(horizon) && !is.null(base)) {
    risk <- 1 - exp(-H0_at(base, horizon) * exp(lp))
    out <- c(out, Brier = brier_ipcw(dat$.time, dat$.event, risk, horizon))
  }
  out
}

# Bootstrap optimism correction of the whole procedure (Harrell et al. 1996; Steyerberg et al. 2001)
pred_validate <- function(dat, spec, B = 200, seed = 2026, horizon = NA) {
  base_fit <- adv_with_seed(seed, pred_fit(dat, spec)); lp0 <- base_fit$lp(dat)   # seeded: lasso CV folds are random
  base0 <- if (spec$type == "cox") breslow_H0(dat$.time, dat$.event, lp0)
  app <- pred_perf(spec$type, dat, lp0, horizon, base0)
  if (!B) return(list(fit = base_fit, apparent = app))
  res <- adv_with_seed(seed + 1L, lapply(seq_len(B), function(b) {
    i <- sample.int(nrow(dat), replace = TRUE); db <- dat[i, , drop = FALSE]
    fb <- tryCatch(pred_fit(db, spec), error = function(e) NULL); if (is.null(fb)) return(NULL)
    lpb <- fb$lp(db); lpo <- fb$lp(dat)
    bb <- if (spec$type == "cox") breslow_H0(db$.time, db$.event, lpb)
    list(opt = pred_perf(spec$type, db, lpb, horizon, bb) - pred_perf(spec$type, dat, lpo, horizon, bb), terms = fb$terms)
  }))
  res <- Filter(Negate(is.null), res)
  opt <- colMeans(do.call(rbind, lapply(res, `[[`, "opt")), na.rm = TRUE)
  freq <- table(unlist(lapply(res, `[[`, "terms")))
  list(fit = base_fit, apparent = app, optimism = opt, corrected = app - opt, B_ok = length(res),
       selection = if (length(freq)) sort(100 * as.numeric(freq) / length(res), decreasing = TRUE) |> stats::setNames(names(sort(freq, decreasing = TRUE))))
}

# Coefficient table for an unpenalised fit
pred_coef_table <- function(fit, type, selected = FALSE) {
  if (inherits(fit, "coxph")) { s <- summary(fit)$coefficients; if (is.null(s) || !nrow(s)) return(NULL)
    ci <- suppressMessages(stats::confint(fit))
    out <- data.frame(Term = rownames(s), Estimate = s[, "coef"], SE = s[, "se(coef)"], `HR` = exp(s[, "coef"]),
                      `CI lower` = exp(ci[, 1]), `CI upper` = exp(ci[, 2]), p = s[, "Pr(>|z|)"], check.names = FALSE)
  } else {
    s <- summary(fit)$coefficients
    ci <- if (type == "logistic") suppressMessages(stats::confint.default(fit)) else stats::confint(fit)
    out <- data.frame(Term = rownames(s), Estimate = s[, 1], SE = s[, 2], check.names = FALSE)
    if (type == "logistic") { out$OR <- exp(s[, 1]); out$`CI lower` <- exp(ci[, 1]); out$`CI upper` <- exp(ci[, 2]) }
    else { out$`CI lower` <- ci[, 1]; out$`CI upper` <- ci[, 2] }
    out$p <- s[, 4]
  }
  rownames(out) <- NULL
  if (selected) names(out)[names(out) == "p"] <- "p (ignores selection)"
  out
}

# ---- pred_model --------------------------------------------------------------------------
run_pred_model <- function(d, roles, o) {
  type <- pred_type(d, roles, o$type)
  if (type == "cox" && (is.null(roles$time) || !nzchar(roles$time) || is.null(roles$event) || !nzchar(roles$event)))
    stop("A Cox model needs a time column and an event column.", call. = FALSE)
  if (type != "cox" && (is.null(roles$outcome) || !nzchar(roles$outcome))) stop("Choose the outcome column.", call. = FALSE)
  cc <- pred_frame(d, roles, type, o$event_value); dat <- cc$data
  preds <- roles$predictors
  sv <- intersect(trimws(strsplit(o$splines %||% "", ",")[[1]]), preds)
  sv <- sv[vapply(sv, function(v) is.numeric(dat[[v]]) && length(unique(dat[[v]])) > o$spline_df + 2, TRUE)]
  inter <- adv_interactions(o$interactions, preds)
  spec <- list(type = type, rhs = adv_rhs(preds, sv, o$spline_df, inter), selection = o$selection, alpha = o$alpha, lambda = o$lambda)
  horizon <- if (type == "cox") (if (is.finite(o$horizon) && o$horizon > 0) o$horizon else stats::median(dat$.time[dat$.event == 1])) else NA
  v <- pred_validate(dat, spec, B = as.integer(o$B), seed = as.integer(o$seed), horizon = horizon)
  fit <- v$fit; notes <- cc$note
  # events per candidate parameter
  full_p <- ncol(stats::model.matrix(pred_formula(type, spec$rhs), dat)) - 1
  ev <- switch(type, cox = sum(dat$.event), logistic = min(sum(dat$.y), sum(1 - dat$.y)), linear = nrow(dat))
  epp <- ev / max(full_p, 1)
  if (type != "linear" && epp < 10) notes <- c(notes, sprintf("Only %.1f %s per candidate parameter (%d parameters, including spline and dummy terms). The model is likely to be overfitted: use penalisation (lasso/ridge), fewer candidates, or check the sample size with 'Sample size for a prediction model'.", epp, if (type == "cox") "events" else "outcomes in the smaller group", full_p))
  if (o$selection %in% c("backward_aic", "forward_aic", "both_aic", "backward_bic"))
    notes <- c(notes, "Stepwise selection: the coefficients, CIs and p values of the selected model do not account for the selection and are too optimistic. Treat the selected set as exploratory; the bootstrap selection frequencies show how stable it is.")
  if (o$selection %in% c("lasso", "elastic_net", "ridge")) notes <- c(notes, "Penalised coefficients are shrunk towards zero on purpose; they have no valid p values or standard CIs. Predictors were standardised internally; coefficients are on the original scale.")
  if (type == "cox" && o$selection == "forward_aic") notes <- c(notes, "Forward selection is not available for Cox models here; stepwise selection in both directions starting from the full model was used.")
  coef_tab <- if (fit$kind == "glm") pred_coef_table(fit$fit, type, selected = o$selection != "none") else {
    b <- fit$coef; keep <- b[, 1] != 0
    data.frame(Term = rownames(b)[keep], Coefficient = b[keep, 1], `exp(coef)` = if (type != "linear") exp(b[keep, 1]) else NA_real_, check.names = FALSE, row.names = NULL)
  }
  perf <- data.frame(Measure = names(v$apparent), Apparent = unname(v$apparent), check.names = FALSE)
  if (!is.null(v$optimism)) { perf$Optimism <- unname(v$optimism[names(v$apparent)]); perf$`Optimism-corrected` <- unname(v$corrected[names(v$apparent)]) }
  if (type == "cox") perf$Measure[perf$Measure == "Brier"] <- sprintf("Brier score at t = %s", format(signif(horizon, 4)))
  sel_tab <- if (!is.null(v$selection) && o$selection != "none") data.frame(Term = names(v$selection), `Selected in % of bootstrap samples` = round(unname(v$selection), 1), check.names = FALSE)
  lp <- fit$lp(dat)
  plots <- list(Calibration = pred_calibration_plot(type, dat, lp, horizon),
                Coefficients = if (fit$kind == "glm" && type != "linear") pred_forest(coef_tab, type) else NULL,
                Nomogram = tryCatch(pred_nomogram(fit, type, dat, horizon), error = function(e) NULL),
                `Lasso path` = if (fit$kind == "glmnet") pred_path_plot(fit) else NULL)
  corr <- if (!is.null(v$corrected)) v$corrected else v$apparent
  cname <- if (type == "linear") "R2" else "C"
  summ <- c(sprintf("%s model on %d %s%s; %s.", switch(type, linear = "Linear", logistic = "Logistic", cox = "Cox"), nrow(dat), if (type == "cox") "subjects" else "observations",
                    if (type != "linear") sprintf(" (%d events)", if (type == "cox") sum(dat$.event) else sum(dat$.y)) else "",
                    switch(o$selection, none = "all candidate predictors kept", backward_aic = "backward selection by AIC", forward_aic = "forward selection by AIC",
                           both_aic = "stepwise selection by AIC", backward_bic = "backward selection by BIC", lasso = "lasso", ridge = "ridge regression", elastic_net = "elastic net")),
            sprintf("Final model uses: %s.", if (length(fit$terms)) paste(fit$terms, collapse = ", ") else "no predictors (intercept only)"),
            if (!is.null(v$optimism)) sprintf("%s: apparent %.3f, optimism-corrected %.3f (%d bootstrap samples). Calibration slope (corrected) %.2f%s.", cname, v$apparent[[cname]], corr[[cname]], v$B_ok,
                                              corr[["Calibration slope"]], if (is.finite(corr[["Calibration slope"]]) && corr[["Calibration slope"]] < 0.9) ": predictions are too extreme for new patients (overfitting); consider shrinkage" else "")
            else sprintf("%s (apparent, not validated): %.3f.", cname, v$apparent[[cname]]))
  methods <- paste(c(
    sprintf("A %s model was developed%s.", switch(type, linear = "linear regression", logistic = "logistic regression", cox = "Cox proportional hazards"),
            if (length(sv)) sprintf("; continuous effects of %s were modelled with natural cubic splines (%d df)", paste(sv, collapse = ", "), as.integer(o$spline_df)) else ""),
    if (length(inter)) sprintf("Interaction terms: %s.", paste(gsub("`", "", inter), collapse = ", ")),
    switch(o$selection, none = "All pre-specified candidate predictors were retained.",
           lasso = , ridge = , elastic_net = sprintf("Coefficients were estimated with %s (alpha = %s) using glmnet, with the penalty chosen by 10-fold cross-validation (%s).", gsub("_", " ", o$selection),
                                                     format(spec$alpha %||% switch(o$selection, lasso = 1, ridge = 0)), if (identical(o$lambda, "min")) "lambda minimising the deviance" else "largest lambda within one standard error of the minimum"),
           sprintf("Predictors were selected by %s.", switch(o$selection, backward_aic = "backward elimination using the AIC", forward_aic = "forward selection using the AIC", both_aic = "bidirectional stepwise selection using the AIC", backward_bic = "backward elimination using the BIC"))),
    if (as.integer(o$B) > 0) sprintf("Internal validation used %d bootstrap samples; the entire model-building procedure%s was repeated in each sample and the optimism in discrimination, calibration slope%s was estimated and subtracted from the apparent performance (Harrell et al. 1996; Steyerberg et al. 2001).",
                                     as.integer(o$B), if (o$selection != "none") ", including variable selection," else "", if (type == "linear") ", R\u00b2 and RMSE" else ", and Brier score"),
    if (type == "cox") sprintf("The Brier score was computed at t = %s with inverse probability of censoring weights.", format(signif(horizon, 4))),
    if (length(cc$note)) "Complete cases were analysed.",
    adv_software(c(if (o$selection %in% c("lasso", "ridge", "elastic_net")) "glmnet", "survival", "MASS"))), collapse = " ")
  adv_result("Prediction model", summ, list(`Model coefficients` = coef_tab, Performance = perf, `Selection stability` = sel_tab), plots, methods,
             refs = c("harrell1996", "steyerberg2001", "vancalster2019", if (o$selection != "none") "heinze2018", if (o$selection %in% c("lasso", "elastic_net", "ridge")) c("tibshirani1996", "friedman2010"), if (length(sv)) "royston2006", "riley2020"),
             notes = notes, fit = fit, data = dat, type = type, horizon = horizon, validation = v)
}

pred_calibration_plot <- function(type, dat, lp, horizon) {
  if (type == "logistic") {
    p <- stats::plogis(lp); y <- dat$.y
    sm <- tryCatch(stats::lowess(p, y, iter = 0), error = function(e) NULL)
    g <- ggplot2::ggplot() + ggplot2::geom_abline(linetype = 2, colour = "grey50") +
      ggplot2::geom_rug(ggplot2::aes(x = p[y == 1]), sides = "t", alpha = 0.3) + ggplot2::geom_rug(ggplot2::aes(x = p[y == 0]), sides = "b", alpha = 0.3)
    if (!is.null(sm)) g <- g + ggplot2::geom_line(ggplot2::aes(sm$x, sm$y), colour = "#2166ac", linewidth = 1)
    return(g + ggplot2::coord_equal(xlim = c(0, 1), ylim = c(0, 1)) + ggplot2::labs(x = "Predicted probability", y = "Observed proportion", title = "Calibration (apparent, smoothed)") + adv_theme())
  }
  if (type == "linear") return(ggplot2::ggplot(data.frame(p = lp, y = dat$.y), ggplot2::aes(p, y)) + ggplot2::geom_point(alpha = 0.5) +
                                 ggplot2::geom_abline(linetype = 2, colour = "grey50") + ggplot2::geom_smooth(method = "loess", formula = y ~ x, se = FALSE, colour = "#2166ac") +
                                 ggplot2::labs(x = "Predicted", y = "Observed", title = "Calibration (apparent)") + adv_theme())
  b <- breslow_H0(dat$.time, dat$.event, lp); risk <- 1 - exp(-H0_at(b, horizon) * exp(lp))
  grp <- cut(rank(risk, ties.method = "first"), breaks = min(10, max(3, floor(sum(dat$.event) / 10))), labels = FALSE)
  obs <- t(vapply(sort(unique(grp)), function(g) { k <- grp == g; f <- survival::survfit(survival::Surv(dat$.time[k], dat$.event[k]) ~ 1)
    s <- summary(f, times = horizon, extend = TRUE); c(mean(risk[k]), 1 - s$surv, 1 - s$upper, 1 - s$lower) }, numeric(4)))
  df <- data.frame(pred = obs[, 1], obs = obs[, 2], lo = obs[, 3], hi = obs[, 4])
  ggplot2::ggplot(df, ggplot2::aes(pred, obs)) + ggplot2::geom_abline(linetype = 2, colour = "grey50") + ggplot2::geom_errorbar(ggplot2::aes(ymin = lo, ymax = hi), width = 0) +
    ggplot2::geom_point(size = 2.5, colour = "#2166ac") + ggplot2::coord_equal(xlim = c(0, max(df$hi, df$pred, na.rm = TRUE)), ylim = c(0, max(df$hi, df$pred, na.rm = TRUE))) +
    ggplot2::labs(x = sprintf("Predicted risk at t = %s", format(signif(horizon, 4))), y = "Observed risk (Kaplan-Meier)", title = "Calibration by risk group (apparent)") + adv_theme()
}

pred_forest <- function(tab, type) {
  if (is.null(tab) || !nrow(tab)) return(NULL)
  est <- if (type == "cox") "HR" else "OR"; tab <- tab[tab$Term != "(Intercept)", , drop = FALSE]
  tab$Term <- factor(tab$Term, levels = rev(tab$Term))
  ggplot2::ggplot(tab, ggplot2::aes(.data[[est]], Term)) + ggplot2::geom_vline(xintercept = 1, linetype = 2, colour = "grey50") +
    ggplot2::geom_errorbar(ggplot2::aes(xmin = `CI lower`, xmax = `CI upper`), width = 0.2, orientation = "y") + ggplot2::geom_point(size = 2.5, colour = "#2166ac") +
    ggplot2::scale_x_log10() + ggplot2::labs(x = sprintf("%s (95%% CI, log scale)", if (type == "cox") "Hazard ratio" else "Odds ratio"), y = NULL) + adv_theme()
}

pred_path_plot <- function(fit) {
  g <- fit$fit$glmnet.fit; b <- as.matrix(g$beta)
  df <- do.call(rbind, lapply(rownames(b), function(r) data.frame(term = r, loglam = log(g$lambda), coef = b[r, ])))
  ggplot2::ggplot(df, ggplot2::aes(loglam, coef, group = term, colour = term)) + ggplot2::geom_line() +
    ggplot2::geom_vline(xintercept = log(fit$lambda), linetype = 2) + ggplot2::labs(x = "log(lambda)", y = "Coefficient", colour = NULL, title = "Coefficient paths (dashed: chosen lambda)") + adv_theme()
}

# Nomogram for an unpenalised model with linear terms only (points scaled 0-100)
pred_nomogram <- function(fit, type, dat, horizon = NA) {
  if (fit$kind != "glm") stop("Nomogram needs an unpenalised model.")
  f <- fit$fit; tl <- attr(stats::terms(f), "term.labels")
  if (!length(tl) || any(grepl("ns\\(|:", tl))) stop("Nomogram is drawn only for models without splines or interactions.")
  b <- stats::coef(f); vars <- gsub("`", "", tl)
  contrib <- lapply(seq_along(vars), function(i) { v <- vars[i]; x <- dat[[v]]
    if (is.numeric(x)) { vals <- if (length(unique(x)) <= 5) sort(unique(x)) else { pv <- pretty(range(x), 5); pv[pv >= min(x) & pv <= max(x)] }; list(var = v, lab = format(vals), pts = b[[tl[i]]] * vals) }
    else { lv <- levels(x); cf <- vapply(lv, function(l) { k <- paste0(tl[i], l); if (k %in% names(b)) b[[k]] else 0 }, 0); list(var = v, lab = lv, pts = cf) } })
  ranges <- vapply(contrib, function(c) diff(range(c$pts)), 0); scale <- 100 / max(ranges)
  rows <- do.call(rbind, lapply(seq_along(contrib), function(i) { c <- contrib[[i]]; p <- (c$pts - min(c$pts)) * scale
    data.frame(row = c$var, x = p, lab = c$lab, y = -i) }))
  tot_max <- sum(ranges * scale); minlp <- sum(vapply(contrib, function(c) min(c$pts), 0)) + (if ("(Intercept)" %in% names(b)) b[["(Intercept)"]] else 0)
  lp_of <- function(tp) minlp + tp / scale
  tp <- pretty(c(0, tot_max), 8)
  prob <- switch(type, logistic = stats::plogis(lp_of(tp)), linear = lp_of(tp),
                 cox = { bb <- breslow_H0(dat$.time, dat$.event, fit$lp(dat)); 1 - exp(-H0_at(bb, horizon) * exp(lp_of(tp))) })
  n <- length(contrib)
  extra <- rbind(data.frame(row = "Total points", x = tp * 100 / tot_max, lab = format(tp), y = -(n + 1)),
                 data.frame(row = switch(type, logistic = "Probability", linear = "Predicted value", cox = sprintf("Risk at t = %s", format(signif(horizon, 3)))),
                            x = tp * 100 / tot_max, lab = format(signif(prob, 2)), y = -(n + 2)))
  pts_row <- data.frame(row = "Points", x = seq(0, 100, 10), lab = format(seq(0, 100, 10)), y = 0)
  all <- rbind(pts_row, rows, extra)
  segs <- stats::aggregate(x ~ row + y, all, range); segs <- data.frame(row = segs$row, y = segs$y, x0 = segs$x[, 1], x1 = segs$x[, 2])
  ggplot2::ggplot(all) + ggplot2::geom_segment(data = segs, ggplot2::aes(x = x0, xend = x1, y = y, yend = y)) +
    ggplot2::geom_point(ggplot2::aes(x, y), shape = 124, size = 3) + ggplot2::geom_text(ggplot2::aes(x, y, label = lab), vjust = -0.8, size = 3) +
    ggplot2::scale_y_continuous(breaks = unique(all$y), labels = unique(all$row[order(-all$y)])[seq_along(unique(all$y))]) +
    ggplot2::labs(x = NULL, y = NULL, title = "Nomogram") + ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(axis.text.x = ggplot2::element_blank(), panel.grid = ggplot2::element_blank())
}

# ---- univariable associations --------------------------------------------------------------
run_pred_univariable <- function(d, roles, o) {
  type <- pred_type(d, roles, o$type)
  rows <- lapply(roles$predictors, function(p) {
    cc <- pred_frame(d, utils::modifyList(roles, list(predictors = p)), type, o$event_value); dat <- cc$data
    fit <- switch(type, linear = stats::lm(pred_formula(type, adv_q(p)), dat), logistic = suppressWarnings(stats::glm(pred_formula(type, adv_q(p)), stats::binomial, dat)),
                  cox = survival::coxph(pred_formula(type, adv_q(p)), dat))
    t <- pred_coef_table(fit, type); t <- t[t$Term != "(Intercept)", , drop = FALSE]
    lrt <- if (type == "cox") summary(fit)$logtest[["pvalue"]] else if (type == "logistic") stats::anova(fit, test = "LRT")[2, "Pr(>Chi)"] else stats::anova(fit)[1, "Pr(>F)"]
    cbind(Predictor = p, n = nrow(dat), t, `Overall p` = c(lrt, rep(NA, nrow(t) - 1)))
  })
  tab <- do.call(rbind, rows); rownames(tab) <- NULL
  adv_result("Unadjusted (univariable) associations",
             sprintf("%d predictors each tested on its own (%s).", length(roles$predictors), switch(type, linear = "linear regression", logistic = "logistic regression", cox = "Cox regression")),
             list(`Unadjusted associations` = tab), list(),
             paste("Unadjusted associations between each candidate predictor and the outcome were estimated with separate", switch(type, linear = "linear regression", logistic = "logistic regression", cox = "Cox proportional hazards"), "models.", adv_software("survival")),
             refs = c("sun1996", "heinze2018"),
             notes = "These are unadjusted associations for description (e.g. a 'Table 2'). Do not use their p values to choose predictors for a multivariable model: that keeps chance findings and misses predictors that matter only after adjustment (Sun et al. 1996; Heinze et al. 2018). Choose predictors in advance or use penalisation.")
}

# ---- Firth logistic regression -------------------------------------------------------------

# Firth penalised log-likelihood and fit (Firth 1993); `fixed` = named values held fixed
firth_fit <- function(X, y, fixed = NULL, maxit = 100, tol = 1e-9) {
  p <- ncol(X); beta <- rep(0, p); names(beta) <- colnames(X)
  free <- if (is.null(fixed)) rep(TRUE, p) else !(colnames(X) %in% names(fixed))
  if (!is.null(fixed)) beta[names(fixed)] <- fixed
  pll <- function(b) { eta <- drop(X %*% b); pi <- stats::plogis(eta); W <- pi * (1 - pi)
    I <- crossprod(X, X * W); ld <- determinant(I, logarithm = TRUE)$modulus
    sum(y * eta - log1p(exp(eta))) + 0.5 * as.numeric(ld) }
  cur <- pll(beta)
  for (it in seq_len(maxit)) {
    eta <- drop(X %*% beta); pi <- stats::plogis(eta); W <- pi * (1 - pi)
    I <- crossprod(X, X * W); Iinv <- solve(I)
    h <- rowSums((X %*% Iinv) * X) * W
    U <- drop(crossprod(X, y - pi + h * (0.5 - pi)))
    step <- rep(0, p); step[free] <- solve(I[free, free, drop = FALSE], U[free])
    if (max(abs(step)) > 5) step <- step * 5 / max(abs(step))
    k <- 0; nb <- beta + step; nv <- pll(nb)
    while (nv < cur - 1e-12 && k < 30) { step <- step / 2; nb <- beta + step; nv <- pll(nb); k <- k + 1 }
    beta <- nb; done <- abs(nv - cur) < tol && max(abs(step)) < 1e-7; cur <- nv
    if (done) break
  }
  eta <- drop(X %*% beta); pi <- stats::plogis(eta); I <- crossprod(X, X * (pi * (1 - pi)))
  list(beta = beta, loglik = cur, vcov = solve(I))
}

run_firth <- function(d, roles, o) {
  y <- adv_binary(d[[roles$outcome]], o$event_value); X <- adv_predictors(d, roles$predictors)
  cc <- adv_complete(cbind(.y = y, X)); dat <- cc$data
  mm <- stats::model.matrix(stats::as.formula(paste("~", adv_rhs(roles$predictors))), dat)
  f <- firth_fit(mm, dat$.y); se <- sqrt(diag(f$vcov)); q <- stats::qchisq(0.95, 1)
  prof <- function(j) {
    nm <- colnames(mm)[j]
    dev <- function(b) 2 * (f$loglik - firth_fit(mm, dat$.y, fixed = stats::setNames(b, nm))$loglik) - q
    bound <- function(sgn) { step <- 2 * se[j] + 0.5; b <- f$beta[j] + sgn * step; k <- 0
      while (dev(b) < 0 && k < 30) { step <- step * 1.6; b <- f$beta[j] + sgn * step; k <- k + 1 }
      if (k >= 30) return(NA_real_)
      tryCatch(stats::uniroot(dev, sort(c(f$beta[j], b)), tol = 1e-9)$root, error = function(e) NA_real_) }
    lo <- bound(-1); hi <- bound(1)
    p <- stats::pchisq(2 * (f$loglik - firth_fit(mm, dat$.y, fixed = stats::setNames(0, nm))$loglik), 1, lower.tail = FALSE)
    c(lo, hi, p) }
  pr <- t(vapply(seq_len(ncol(mm)), prof, numeric(3)))
  tab <- data.frame(Term = colnames(mm), Estimate = f$beta, SE = se, OR = exp(f$beta), `CI lower` = exp(pr[, 1]), `CI upper` = exp(pr[, 2]),
                    `p (penalised LR)` = pr[, 3], check.names = FALSE, row.names = NULL)
  sep <- tryCatch({ g <- suppressWarnings(stats::glm(.y ~ ., stats::binomial, dat)); any(abs(stats::coef(g)) > 10, na.rm = TRUE) || !g$converged }, error = function(e) TRUE)
  adv_result("Firth logistic regression", c(sprintf("Firth bias-reduced logistic regression on %d observations (%d events).", nrow(dat), sum(dat$.y)),
                                            if (sep) "The ordinary logistic model shows signs of separation (very large coefficients or no convergence); Firth's method gives finite estimates." else "No separation detected; Firth estimates are close to ordinary maximum likelihood but less biased in small samples."),
             list(`Odds ratios` = tab), list(Coefficients = pred_forest(tab, "logistic")),
             paste("Odds ratios were estimated with Firth's penalised-likelihood logistic regression (Firth 1993; Heinze & Schemper 2002); confidence intervals and p values are based on the profile penalised likelihood.", adv_software()),
             refs = c("firth1993", "heinze_schemper2002"), notes = cc$note)
}

# ---- decision curve analysis --------------------------------------------------------------
dca_net_benefit <- function(y, p, thr) { n <- length(y)
  vapply(thr, function(t) { tp <- sum(p >= t & y == 1); fp <- sum(p >= t & y == 0); tp / n - fp / n * t / (1 - t) }, 0) }

run_dca <- function(d, roles, o) {
  y <- adv_binary(d[[roles$outcome]], o$event_value)
  thr <- seq(o$thr_from, o$thr_to, by = o$thr_by); thr <- thr[thr > 0 & thr < 1]
  notes <- character(); curves <- list()
  for (m in roles$risks) {
    p <- adv_num(d[[m]]); k <- !is.na(p) & !is.na(y)
    if (any(p[k] < 0 | p[k] > 1)) { g <- stats::glm(y[k] ~ p[k], family = stats::binomial); p[k] <- stats::fitted(g)
      notes <- c(notes, sprintf("'%s' is not a probability (values outside 0-1); it was converted to a risk with a logistic model fitted to these data, which makes its net benefit optimistic.", m)) }
    curves[[m]] <- data.frame(Model = m, Threshold = thr, `Net benefit` = dca_net_benefit(y[k], p[k], thr), check.names = FALSE)
  }
  prev <- mean(y, na.rm = TRUE)
  curves[["Treat all"]] <- data.frame(Model = "Treat all", Threshold = thr, `Net benefit` = prev - (1 - prev) * thr / (1 - thr), check.names = FALSE)
  curves[["Treat none"]] <- data.frame(Model = "Treat none", Threshold = thr, `Net benefit` = 0, check.names = FALSE)
  tab <- do.call(rbind, curves); rownames(tab) <- NULL
  g <- ggplot2::ggplot(tab, ggplot2::aes(Threshold, `Net benefit`, colour = Model, linetype = Model)) + ggplot2::geom_line(linewidth = 0.9) +
    ggplot2::coord_cartesian(ylim = c(min(-0.05, -prev * 0.1), prev * 1.05)) + ggplot2::labs(x = "Threshold probability", y = "Net benefit", colour = NULL, linetype = NULL, title = "Decision curve") + adv_theme()
  wide <- stats::reshape(tab, idvar = "Threshold", timevar = "Model", direction = "wide"); names(wide) <- sub("^Net benefit\\.", "", names(wide))
  adv_result("Decision curve analysis", sprintf("Net benefit across threshold probabilities %s to %s; outcome prevalence %.1f%%.", o$thr_from, o$thr_to, 100 * prev),
             list(`Net benefit` = wide), list(`Decision curve` = g),
             paste("Clinical usefulness was assessed with decision curve analysis (Vickers & Elkin 2006): net benefit = true positives/n \u2212 false positives/n \u00d7 pt/(1 \u2212 pt) across threshold probabilities pt, compared with treating all and treating none.", adv_software()),
             refs = "vickers2006", notes = c(notes, "Net benefit computed on the same data used to build a model is optimistic; use validated or external predictions when possible. Choose the range of thresholds that are clinically sensible before looking at the curve."))
}

# ---- NRI / IDI / change in AUC -------------------------------------------------------------
run_nri_idi <- function(d, roles, o) {
  y0 <- adv_binary(d[[roles$outcome]], o$event_value)
  X <- adv_predictors(d, unique(c(roles$base, roles$added)))
  cc <- adv_complete(cbind(.y = y0, X)); dat <- cc$data; y <- dat$.y
  f0 <- stats::glm(stats::as.formula(paste(".y ~", adv_rhs(roles$base))), stats::binomial, dat)
  f1 <- stats::glm(stats::as.formula(paste(".y ~", adv_rhs(unique(c(roles$base, roles$added))))), stats::binomial, dat)
  p0 <- stats::fitted(f0); p1 <- stats::fitted(f1)
  ev <- y == 1; ne <- y == 0
  up <- p1 > p0; dn <- p1 < p0
  nri_c_e <- mean(up[ev]) - mean(dn[ev]); nri_c_n <- mean(dn[ne]) - mean(up[ne])
  cuts <- suppressWarnings(as.numeric(strsplit(o$cutoffs %||% "", ",")[[1]])); cuts <- sort(cuts[!is.na(cuts) & cuts > 0 & cuts < 1])
  cat_rows <- NULL
  if (length(cuts)) {
    c0 <- cut(p0, c(-Inf, cuts, Inf)); c1 <- cut(p1, c(-Inf, cuts, Inf)); u <- as.integer(c1) > as.integer(c0); dw <- as.integer(c1) < as.integer(c0)
    e <- mean(u[ev]) - mean(dw[ev]); n <- mean(dw[ne]) - mean(u[ne])
    se <- sqrt((mean(u[ev]) + mean(dw[ev])) / sum(ev) + (mean(u[ne]) + mean(dw[ne])) / sum(ne))
    cat_rows <- data.frame(Measure = c("Categorical NRI (events)", "Categorical NRI (non-events)", "Categorical NRI (total)"),
                           Estimate = c(e, n, e + n), `CI lower` = c(NA, NA, e + n - 1.96 * se), `CI upper` = c(NA, NA, e + n + 1.96 * se),
                           p = c(NA, NA, 2 * stats::pnorm(-abs((e + n) / se))), check.names = FALSE)
  }
  se_c <- sqrt((mean(up[ev]) + mean(dn[ev])) / sum(ev) + (mean(up[ne]) + mean(dn[ne])) / sum(ne))
  idi <- (mean(p1[ev]) - mean(p0[ev])) - (mean(p1[ne]) - mean(p0[ne]))
  se_idi <- sqrt(stats::var(p1[ev] - p0[ev]) / sum(ev) + stats::var(p1[ne] - p0[ne]) / sum(ne))
  r0 <- pROC::roc(y, p0, quiet = TRUE, direction = "<"); r1 <- pROC::roc(y, p1, quiet = TRUE, direction = "<")
  dl <- pROC::roc.test(r1, r0, method = "delong", paired = TRUE)
  lrt <- stats::anova(f0, f1, test = "LRT")[2, "Pr(>Chi)"]
  tab <- rbind(data.frame(Measure = c("AUC base model", "AUC extended model", "Change in AUC (DeLong)"),
                          Estimate = c(pROC::auc(r0), pROC::auc(r1), pROC::auc(r1) - pROC::auc(r0)), `CI lower` = NA, `CI upper` = NA, p = c(NA, NA, dl$p.value), check.names = FALSE),
               data.frame(Measure = "Likelihood-ratio test (added predictors)", Estimate = NA, `CI lower` = NA, `CI upper` = NA, p = lrt, check.names = FALSE),
               cat_rows,
               data.frame(Measure = c("Continuous NRI (events)", "Continuous NRI (non-events)", "Continuous NRI (total)", "IDI"),
                          Estimate = c(nri_c_e, nri_c_n, nri_c_e + nri_c_n, idi),
                          `CI lower` = c(NA, NA, nri_c_e + nri_c_n - 1.96 * se_c, idi - 1.96 * se_idi), `CI upper` = c(NA, NA, nri_c_e + nri_c_n + 1.96 * se_c, idi + 1.96 * se_idi),
                          p = c(NA, NA, 2 * stats::pnorm(-abs((nri_c_e + nri_c_n) / se_c)), 2 * stats::pnorm(-abs(idi / se_idi))), check.names = FALSE))
  adv_result("Added value of new predictors", c(sprintf("Base model: %s. Added: %s. n = %d (%d events).", paste(roles$base, collapse = ", "), paste(roles$added, collapse = ", "), nrow(dat), sum(ev)),
                                               sprintf("AUC %.3f \u2192 %.3f (DeLong p = %s); likelihood-ratio p = %s.", pROC::auc(r0), pROC::auc(r1), adv_p(dl$p.value), adv_p(lrt))),
             list(`Added value` = tab), list(`ROC curves` = ggplot2::ggplot(rbind(data.frame(Model = "Base", FPR = 1 - r0$specificities, TPR = r0$sensitivities), data.frame(Model = "Extended", FPR = 1 - r1$specificities, TPR = r1$sensitivities)),
                                                                     ggplot2::aes(FPR, TPR, colour = Model)) + ggplot2::geom_abline(linetype = 2, colour = "grey60") + ggplot2::geom_step(direction = "vh") +
                                                  ggplot2::coord_equal() + ggplot2::labs(x = "1 \u2212 specificity", y = "Sensitivity", colour = NULL) + adv_theme()),
             paste("The added value of", paste(roles$added, collapse = ", "), "was assessed by comparing logistic models with and without them: likelihood-ratio test, change in AUC (paired DeLong test), net reclassification improvement (categorical and continuous) and integrated discrimination improvement with asymptotic standard errors (Pencina et al. 2008).", adv_software("pROC")),
             refs = c("pencina2008", "delong"),
             notes = c(cc$note, "NRI and IDI are computed on the data used to fit both models, so they are optimistic, and the NRI can be positive even for useless predictors. Report them with the likelihood-ratio test, change in AUC and a decision curve; categorical NRI depends on the chosen risk cut-offs, which should be set in advance."))
}

# ---- sample size for a prediction model (Riley et al. 2020) --------------------------------
riley_n <- function(P, R2, S) P / ((S - 1) * log(1 - R2 / S))

run_pred_samplesize <- function(d, roles, o) {
  P <- o$parameters; S <- o$shrinkage; delta <- 0.05
  if (o$outcome_type == "binary") {
    phi <- o$prevalence; lnLnull <- phi * log(phi) + (1 - phi) * log(1 - phi); maxR2 <- 1 - exp(2 * lnLnull)
    R2 <- if (o$r2 > 0) o$r2 else 0.15 * maxR2
    n1 <- ceiling(riley_n(P, R2, S)); Svh <- R2 / (R2 + delta * maxR2); n2 <- ceiling(riley_n(P, R2, Svh)); n3 <- ceiling((1.96 / 0.05)^2 * phi * (1 - phi))
    tab <- data.frame(Criterion = c("1. Expected shrinkage \u2265 S", "2. Small optimism in Nagelkerke R\u00b2 (\u2264 0.05)", "3. Precise overall risk (\u00b1 0.05)"),
                      `Minimum n` = c(n1, n2, n3), check.names = FALSE)
    n <- max(tab$`Minimum n`); ev <- ceiling(n * phi)
    summ <- c(sprintf("At least %d participants (%d events; %.1f events per candidate parameter) for %d candidate parameters, prevalence %.3f and anticipated Cox-Snell R\u00b2 %.3f%s.",
                      n, ev, ev / P, P, phi, R2, if (o$r2 > 0) "" else sprintf(" (15%% of the maximum %.3f, a conservative default)", maxR2)))
  } else if (o$outcome_type == "survival") {
    rate <- o$rate; fu <- o$mean_fu; lnLnull_n <- rate * fu * (log(rate) - 1); maxR2 <- 1 - exp(2 * lnLnull_n)
    R2 <- if (o$r2 > 0) o$r2 else 0.15 * maxR2
    n1 <- ceiling(riley_n(P, R2, S)); Svh <- R2 / (R2 + delta * maxR2); n2 <- ceiling(riley_n(P, R2, Svh))
    tab <- data.frame(Criterion = c("1. Expected shrinkage \u2265 S", "2. Small optimism in Nagelkerke R\u00b2 (\u2264 0.05)"), `Minimum n` = c(n1, n2), check.names = FALSE)
    n <- max(tab$`Minimum n`); ev <- ceiling(n * rate * fu)
    summ <- sprintf("At least %d participants (about %d events over a mean follow-up of %s; %.1f events per candidate parameter) for %d candidate parameters and anticipated Cox-Snell R\u00b2 %.3f.", n, ev, format(fu), ev / P, P, R2)
  } else {
    R2 <- o$r2; if (!(R2 > 0)) stop("For a continuous outcome give the anticipated R\u00b2 (adjusted).", call. = FALSE)
    n1 <- ceiling(1 + P / ((S - 1) * log(1 - R2 / S)) * 0 + riley_n(P, R2 * 0 + (1 - (1 - R2)) , S)) # criterion 1 (same form, R2 = Cox-Snell = R2 for linear models)
    n2 <- ceiling(1 + (P * (1 - R2)) / delta)
    tab <- data.frame(Criterion = c("1. Expected shrinkage \u2265 S", "2. Small optimism in R\u00b2 (\u2264 0.05)"), `Minimum n` = c(n1, n2), check.names = FALSE)
    n <- max(tab$`Minimum n`); summ <- sprintf("At least %d participants for %d candidate parameters and anticipated adjusted R\u00b2 %.3f.", n, P, R2)
  }
  adv_result("Sample size for a prediction model", summ, list(`Sample size criteria` = tab), list(),
             paste("The minimum sample size for model development was calculated with the criteria of Riley et al. (2020): target expected shrinkage", S, "and small optimism in model fit.", adv_software()),
             refs = "riley2020",
             notes = c("Count every regression parameter (each dummy variable, spline term and interaction), not just variables.", "The anticipated R\u00b2 should come from previous models in the same setting; 15% of the maximum is a conservative default suggested when nothing better is known."))
}

# ---- registration --------------------------------------------------------------------------
PRED_TYPES <- c("Automatic (from the outcome)" = "auto", "Linear (continuous outcome)" = "linear", "Logistic (yes/no outcome)" = "logistic", "Cox (time to event)" = "cox")

adv_register("pred_model", "Prediction model: build, select & validate", "pred",
  roles = list(role("outcome", "Outcome (continuous or yes/no)", "any", required = FALSE, help = "Leave empty for a Cox model and use Time + Event"),
               role("time", "Time (Cox models)", "num", required = FALSE), role("event", "Event 1/0 (Cox models)", "any", required = FALSE),
               role("predictors", "Candidate predictors", "multi")),
  options = list(opt_select("type", "Model", PRED_TYPES),
                 opt_select("selection", "Variable selection", c("None: keep all pre-specified predictors" = "none", "Lasso (penalised)" = "lasso", "Elastic net (penalised)" = "elastic_net",
                                                                "Ridge (shrinkage, keeps all)" = "ridge", "Backward, AIC" = "backward_aic", "Forward, AIC" = "forward_aic", "Stepwise both ways, AIC" = "both_aic", "Backward, BIC" = "backward_bic")),
                 opt_select("lambda", "Penalty choice (lasso / elastic net / ridge)", c("1-SE rule (simpler model)" = "1se", "Minimum CV error" = "min")),
                 opt_num("alpha", "Elastic-net mixing (0 = ridge, 1 = lasso)", 0.5, 0, 1, 0.1),
                 opt_text("splines", "Spline terms for (comma-separated numeric predictors)", ""),
                 opt_num("spline_df", "Spline degrees of freedom", 3, 2, 6, 1),
                 opt_text("interactions", "Interactions (e.g. treatment:sex)", ""),
                 opt_num("B", "Bootstrap samples for validation (0 = none)", 200, 0, 2000, 50),
                 opt_num("horizon", "Time point for Cox risk, calibration and Brier (0 = median event time)", 0, 0, NA, NA),
                 opt_text("event_value", "Value that counts as the event (blank = automatic)", ""),
                 opt_num("seed", "Random seed", 2026, 1, NA, 1)),
  run = run_pred_model,
  example = function() list(data = pred_example(), roles = list(outcome = "", time = "time", event = "status", predictors = c("age", "sex", "ph.ecog", "ph.karno", "wt.loss"))),
  refs = character(), pkgs = "glmnet",
  help = "Builds a model from candidate predictors, optionally selects or penalises, then validates the whole procedure with the bootstrap (optimism-corrected C, calibration slope, Brier score).")

adv_register("pred_univariable", "Unadjusted associations (one predictor at a time)", "pred",
  roles = list(role("outcome", "Outcome (continuous or yes/no)", "any", required = FALSE), role("time", "Time (Cox)", "num", required = FALSE),
               role("event", "Event 1/0 (Cox)", "any", required = FALSE), role("predictors", "Predictors", "multi")),
  options = list(opt_select("type", "Model", PRED_TYPES), opt_text("event_value", "Value that counts as the event (blank = automatic)", "")),
  run = run_pred_univariable,
  example = function() list(data = pred_example(), roles = list(outcome = "", time = "time", event = "status", predictors = c("age", "sex", "ph.ecog", "ph.karno", "wt.loss"))),
  help = "A descriptive table of unadjusted effects. Not a way to choose predictors.")

adv_register("firth", "Firth logistic regression (separation, small samples)", "pred",
  roles = list(role("outcome", "Outcome (yes/no)", "any"), role("predictors", "Predictors", "multi")),
  options = list(opt_text("event_value", "Value that counts as the event (blank = automatic)", "")),
  run = run_firth,
  example = function() list(data = firth_example(), roles = list(outcome = "response", predictors = c("dose", "marker"))),
  help = "Gives finite, less biased odds ratios when ordinary logistic regression shows separation or the sample is small.")

adv_register("dca", "Decision curve analysis (net benefit)", "pred",
  roles = list(role("outcome", "Outcome (yes/no)", "any"), role("risks", "Predicted risks (one or more columns, 0-1)", "multi_num")),
  options = list(opt_num("thr_from", "Thresholds from", 0.01, 0.01, 0.98, 0.01), opt_num("thr_to", "to", 0.5, 0.02, 0.99, 0.01), opt_num("thr_by", "step", 0.01, 0.005, 0.1, 0.005),
                 opt_text("event_value", "Value that counts as the event (blank = automatic)", "")),
  run = run_dca, example = function() list(data = dca_example(), roles = list(outcome = "cancer", risks = c("risk_model", "marker_risk"))))

adv_register("nri_idi", "Added value of a new marker (\u0394AUC, NRI, IDI)", "pred",
  roles = list(role("outcome", "Outcome (yes/no)", "any"), role("base", "Base model predictors", "multi"), role("added", "New predictor(s)", "multi")),
  options = list(opt_text("cutoffs", "Risk cut-offs for categorical NRI (e.g. 0.1, 0.2)", "0.1, 0.2"), opt_text("event_value", "Value that counts as the event (blank = automatic)", "")),
  run = run_nri_idi, example = function() list(data = dca_example(), roles = list(outcome = "cancer", base = c("age", "famhistory"), added = "marker")))

adv_register("pred_samplesize", "Sample size for a prediction model (Riley criteria)", "pred",
  options = list(opt_select("outcome_type", "Outcome", c("Binary (yes/no)" = "binary", "Time to event" = "survival", "Continuous" = "continuous")),
                 opt_num("parameters", "Candidate parameters (all dummy, spline and interaction terms)", 10, 1, NA, 1),
                 opt_num("prevalence", "Outcome prevalence (binary)", 0.2, 0.001, 0.999, 0.01),
                 opt_num("rate", "Event rate per person-time (survival)", 0.1, 0.0001, NA, NA),
                 opt_num("mean_fu", "Mean follow-up (survival, same time unit)", 5, 0.01, NA, NA),
                 opt_num("r2", "Anticipated Cox-Snell R\u00b2 (0 = 15% of maximum; continuous: adjusted R\u00b2)", 0, 0, 0.99, 0.01),
                 opt_num("shrinkage", "Target shrinkage S", 0.9, 0.5, 0.99, 0.01)),
  run = run_pred_samplesize, needs_data = FALSE)

# ---- examples (simulated or from R packages; provenance stated) ----------------------------
# survival::lung (NCCTG advanced lung cancer; Loprinzi et al. 1994): status recoded 1/0
pred_example <- function() { l <- survival::lung; data.frame(time = l$time, status = as.integer(l$status == 2), age = l$age, sex = ifelse(l$sex == 1, "Male", "Female"),
  ph.ecog = l$ph.ecog, ph.karno = l$ph.karno, wt.loss = l$wt.loss) }
# Simulated: small study with quasi-separation
firth_example <- function() adv_with_seed(11, { n <- 40; dose <- rep(c(0, 1, 2, 4), each = 10); marker <- round(stats::rnorm(n, 5, 1), 2)
  response <- ifelse(dose == 4, 1L, stats::rbinom(n, 1, stats::plogis(-2 + 0.6 * dose))); data.frame(dose, marker, response) })
# Simulated: biopsy cohort with a model risk and a marker
dca_example <- function() adv_with_seed(7, { n <- 600; age <- round(stats::rnorm(n, 64, 7)); famhistory <- stats::rbinom(n, 1, 0.15); marker <- stats::rnorm(n)
  lp <- -9 + 0.12 * age + 0.8 * famhistory + 0.7 * marker; cancer <- stats::rbinom(n, 1, stats::plogis(lp))
  risk_model <- round(stats::plogis(-9.2 + 0.12 * age + 0.75 * famhistory + 0.65 * marker + stats::rnorm(n, 0, 0.3)), 4)
  marker_risk <- round(stats::plogis(-1.8 + 0.7 * marker), 4)
  data.frame(age, famhistory, marker = round(marker, 3), cancer, risk_model, marker_risk) })
