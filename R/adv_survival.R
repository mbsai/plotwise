# Survival analyses beyond Kaplan-Meier and the standard Cox model (Shiny-free).
#   td_cox       time-dependent covariates in counting-process form (survival::tmerge; Fisher & Lin 1999)
#   landmark     landmark analysis for exposures that start after baseline (Dafni 2011)
#   competing    cumulative incidence (Aalen-Johansen), Gray's test, Fine-Gray and cause-specific Cox
#                (Fine & Gray 1999; Putter et al. 2007; Austin et al. 2016)
#   auc_t        time-dependent ROC, cumulative/dynamic AUC(t) with IPCW (Heagerty et al. 2000; Blanche et al. 2013)
#   cox_extended stratified Cox, cluster-robust SE, shared gamma frailty, time-varying effect
#   joint_model  joint model of a longitudinal marker and survival (JMbayes2, optional)

surv_hr_table <- function(fit) {
  s <- summary(fit)$coefficients; if (is.null(s) || !nrow(s)) return(NULL)
  ci <- summary(fit)$conf.int; s <- s[rownames(s) %in% rownames(ci), , drop = FALSE]; ci <- ci[rownames(s), , drop = FALSE]   # frailty terms have no CI row
  pcol <- grep("^Pr", colnames(s)); secol <- if ("robust se" %in% colnames(s)) "robust se" else if ("se(coef)" %in% colnames(s)) "se(coef)" else 2
  data.frame(Term = rownames(s), Coefficient = s[, "coef"], SE = s[, secol], HR = ci[, "exp(coef)"], `CI lower` = ci[, "lower .95"], `CI upper` = ci[, "upper .95"],
             p = s[, pcol[length(pcol)]], check.names = FALSE, row.names = NULL)
}
surv_ph_table <- function(fit) { z <- tryCatch(survival::cox.zph(fit)$table, error = function(e) NULL); if (is.null(z)) return(NULL)
  data.frame(Term = rownames(z), `Chi-square` = z[, "chisq"], df = z[, "df"], p = z[, "p"], check.names = FALSE, row.names = NULL) }

km_plot_df <- function(fit) {
  s <- summary(fit, censored = TRUE); st <- if (is.null(s$strata)) rep("All", length(s$time)) else sub("^[^=]*=", "", as.character(s$strata))
  start <- data.frame(time = 0, surv = 1, strata = unique(st))
  rbind(start, data.frame(time = s$time, surv = s$surv, strata = st))
}

# ---- time-dependent Cox -------------------------------------------------------------------
run_td_cox <- function(d, roles, o) {
  id <- as.character(d[[roles$id]]); vt <- adv_num(d[[roles$visit_time]]); end <- adv_num(d[[roles$end_time]]); ev <- adv_event(d[[roles$event]])
  tv <- roles$tv_covariates; bc <- roles$baseline %||% character()
  if (any(vapply(split(end, id), function(x) length(unique(stats::na.omit(x))) > 1, TRUE)))
    stop("The follow-up end time must be the same on every row of a subject.", call. = FALSE)
  long <- data.frame(.id = id, .vt = vt, check.names = FALSE); for (v in tv) long[[v]] <- adv_num(d[[v]])
  base <- d[!duplicated(id), , drop = FALSE]
  b <- data.frame(.id = as.character(base[[roles$id]]), .end = adv_num(base[[roles$end_time]]), .ev = adv_event(base[[roles$event]]), check.names = FALSE)
  if (length(bc)) b <- cbind(b, adv_predictors(base, bc))
  b <- b[stats::complete.cases(b[c(".id", ".end", ".ev")]) & b$.end > 0, , drop = FALSE]
  late <- sum(long$.vt > end[match(long$.id, id)], na.rm = TRUE)
  long <- long[long$.id %in% b$.id & !is.na(long$.vt), , drop = FALSE]
  lag <- o$lag %||% 0
  td <- survival::tmerge(b, b, id = .id, .status = event(.end, .ev))
  for (v in tv) { lv <- long[!is.na(long[[v]]), c(".id", ".vt", v)]; lv$.vt <- lv$.vt + lag
    td <- do.call(survival::tmerge, c(list(td, lv, id = quote(.id)), stats::setNames(list(call("tdc", quote(.vt), as.name(v))), v))) }
  n_int <- nrow(td); miss_start <- sum(!stats::complete.cases(td[tv]))
  rhs <- adv_rhs(c(tv, bc))
  fit <- survival::coxph(stats::as.formula(paste("survival::Surv(tstart, tstop, .status) ~", rhs, if (isTRUE(o$robust)) "+ cluster(.id)" else "")), data = td)
  hr <- surv_hr_table(fit)
  notes <- c(if (miss_start) sprintf("%d of %d intervals had no measurement yet for a time-dependent covariate (before the first visit) and were left out. Record a value at time 0 if one exists.", miss_start, n_int),
             if (late) sprintf("%d measurement(s) were taken after the subject's end of follow-up and were ignored (a value measured after the event must never be used).", late),
             "Each value is carried forward until the next measurement. A time-dependent Cox model describes association with the current value; it cannot be used to predict risk from baseline values alone.")
  plot <- pred_forest(transform(hr, check.names = FALSE), "cox")
  adv_result("Time-dependent Cox model",
             c(sprintf("%d subjects, %d events, %d intervals in counting-process form; time-dependent: %s%s.", length(unique(td$.id)), sum(td$.status), n_int, paste(tv, collapse = ", "),
                       if (length(bc)) sprintf("; baseline: %s", paste(bc, collapse = ", ")) else ""),
               if (!is.null(hr)) paste(sprintf("%s: HR %.2f (95%% CI %.2f to %.2f), p = %s", hr$Term, hr$HR, hr$`CI lower`, hr$`CI upper`, adv_p(hr$p)), collapse = "; ")),
             list(`Hazard ratios` = hr, `Proportional hazards check` = surv_ph_table(fit), `Counting-process data (first rows)` = utils::head(td, 20)), list(`Hazard ratios` = plot),
             paste(sprintf("Time-dependent covariates (%s) were analysed with a Cox model in counting-process (start, stop] form built with survival::tmerge; each measurement was carried forward until the next one%s.",
                           paste(tv, collapse = ", "), if (lag > 0) sprintf(" and lagged by %s time units", format(lag)) else ""),
                   if (isTRUE(o$robust)) "Robust (sandwich) standard errors clustered on subject were used." else "",
                   "Proportional hazards were checked with scaled Schoenfeld residuals.", adv_software("survival")),
             refs = c("fisher_lin1999", "grambsch", "survival_pkg"), notes = notes, td_data = td, fit = fit)
}

# ---- landmark analysis --------------------------------------------------------------------
run_landmark <- function(d, roles, o) {
  t <- adv_num(d[[roles$time]]); e <- adv_event(d[[roles$event]]); xt <- adv_num(d[[roles$exposure_time]]); L <- o$landmark
  if (!is.finite(L) || L <= 0) stop("Give the landmark time (> 0).", call. = FALSE)
  keep <- !is.na(t) & !is.na(e) & t >= L
  before <- sum(!is.na(t) & t < L); ev_before <- sum(!is.na(t) & t < L & e == 1)
  dat <- data.frame(time = t[keep] - L, event = e[keep], Exposed = factor(ifelse(!is.na(xt[keep]) & xt[keep] <= L, "Exposed by landmark", "Not exposed by landmark"),
                                                                           levels = c("Not exposed by landmark", "Exposed by landmark")))
  if (is.finite(o$window) && o$window > 0) { over <- dat$time > o$window; dat$event[over] <- 0; dat$time[over] <- o$window }
  covs <- roles$covariates %||% character()
  if (length(covs)) dat <- cbind(dat, adv_predictors(d[keep, , drop = FALSE], covs))
  cc <- adv_complete(dat); dat <- cc$data
  if (length(unique(dat$Exposed)) < 2) stop("After the landmark, everyone is in the same exposure group.", call. = FALSE)
  km <- survival::survfit(survival::Surv(time, event) ~ Exposed, data = dat)
  lr <- survival::survdiff(survival::Surv(time, event) ~ Exposed, data = dat); p_lr <- stats::pchisq(lr$chisq, 1, lower.tail = FALSE)
  fit <- survival::coxph(stats::as.formula(paste("survival::Surv(time, event) ~ Exposed", if (length(covs)) paste("+", adv_rhs(covs)) else "")), data = dat)
  hr <- surv_hr_table(fit)
  counts <- data.frame(Group = levels(dat$Exposed), n = as.integer(table(dat$Exposed)), Events = as.integer(tapply(dat$event, dat$Exposed, sum)))
  g <- ggplot2::ggplot(km_plot_df(km), ggplot2::aes(time, surv, colour = strata)) + ggplot2::geom_step(linewidth = 0.9) +
    ggplot2::labs(x = sprintf("Time since landmark (%s)", format(L)), y = "Survival probability", colour = NULL, title = "Survival from the landmark") + ggplot2::ylim(0, 1) + adv_theme()
  adv_result("Landmark analysis",
             c(sprintf("Landmark at %s: %d subjects still at risk are compared by exposure status at the landmark; %d subjects (%d events) before the landmark were excluded.", format(L), nrow(dat), before, ev_before),
               sprintf("Log-rank p = %s; HR (exposed vs not) %.2f (95%% CI %.2f to %.2f).", adv_p(p_lr), hr$HR[1], hr$`CI lower`[1], hr$`CI upper`[1])),
             list(`Groups at the landmark` = counts, `Hazard ratios` = hr), list(`Survival from landmark` = g),
             paste(sprintf("To avoid immortal-time bias, a landmark analysis was performed (Dafni 2011): subjects alive and under follow-up at %s were classified by exposure status at that time and followed from the landmark%s.",
                           format(L), if (is.finite(o$window) && o$window > 0) sprintf(" for up to %s time units", format(o$window)) else ""),
                   "Groups were compared with the log-rank test and a Cox model.", adv_software("survival")),
             refs = c("dafni2011"), notes = c(cc$note, "Choose the landmark time before looking at the results. Exposure that starts after the landmark is ignored (counted as not exposed)."))
}

# ---- competing risks ----------------------------------------------------------------------
run_competing <- function(d, roles, o) {
  t <- adv_num(d[[roles$time]]); st <- as.character(d[[roles$status]])
  cens <- trimws(o$censor_code); cause <- trimws(o$event_code)
  lv <- sort(unique(stats::na.omit(st)))
  if (!cens %in% lv) stop(sprintf("The censoring code '%s' does not occur in the status column (values: %s).", cens, paste(lv, collapse = ", ")), call. = FALSE)
  if (!cause %in% lv) stop(sprintf("The event code '%s' does not occur in the status column (values: %s).", cause, paste(lv, collapse = ", ")), call. = FALSE)
  others <- setdiff(lv, c(cens, cause)); if (!length(others)) stop("No competing event: the status column has only the event and censoring codes. Use Kaplan-Meier instead.", call. = FALSE)
  fstat <- factor(st, levels = c(cens, cause, others))
  dat <- data.frame(time = t, fstatus = fstat)
  grp <- roles$group; covs <- roles$covariates %||% character()
  if (!is.null(grp) && nzchar(grp)) dat$Group <- adv_fac(d[[grp]])
  covs <- setdiff(covs, grp)
  if (length(covs)) dat <- cbind(dat, adv_predictors(d, covs))
  cc <- adv_complete(dat); dat <- cc$data
  ff <- if ("Group" %in% names(dat)) survival::Surv(time, fstatus) ~ Group else survival::Surv(time, fstatus) ~ 1
  cif <- survival::survfit(ff, data = dat)
  # CIF of the cause of interest at chosen times
  times <- suppressWarnings(as.numeric(strsplit(o$times %||% "", ",")[[1]])); times <- times[is.finite(times)]
  if (!length(times)) times <- signif(stats::quantile(dat$time[dat$fstatus != cens], c(0.25, 0.5, 0.75), names = FALSE), 3)
  sm <- summary(cif, times = times, extend = TRUE); k <- match(cause, sm$states)
  strata <- if (is.null(sm$strata)) rep("All", length(sm$time)) else sub("^[^=]*=", "", as.character(sm$strata))
  ci_tab <- data.frame(Group = strata, Time = sm$time, `Cumulative incidence` = sm$pstate[, k], `CI lower` = sm$lower[, k], `CI upper` = sm$upper[, k], check.names = FALSE)
  gray <- NULL
  if ("Group" %in% names(dat) && adv_has("cmprsk")) {
    ci <- cmprsk::cuminc(dat$time, as.character(dat$fstatus), dat$Group, cencode = cens)
    tt <- ci$Tests; gray <- data.frame(Event = rownames(tt), Statistic = tt[, "stat"], df = tt[, "df"], p = tt[, "pv"], row.names = NULL)
  }
  # Fine-Gray and cause-specific Cox
  rhs <- c(if ("Group" %in% names(dat)) "Group", if (length(covs)) adv_rhs(covs)); rhs <- paste(rhs, collapse = " + ")
  fg_tab <- cs_tab <- NULL
  if (nzchar(rhs)) {
    fg <- survival::finegray(stats::as.formula(paste("survival::Surv(time, fstatus) ~", rhs)), data = dat, etype = cause)
    fgfit <- survival::coxph(stats::as.formula(paste("survival::Surv(fgstart, fgstop, fgstatus) ~", rhs)), weights = fgwt, data = fg)
    fg_tab <- surv_hr_table(fgfit); names(fg_tab)[names(fg_tab) == "HR"] <- "Subdistribution HR"
    if ("Group" %in% names(dat)) fg_tab$Term <- sub("^Group", paste0(grp, ": "), fg_tab$Term)
    dat$.cs <- as.integer(dat$fstatus == cause)
    csfit <- survival::coxph(stats::as.formula(paste("survival::Surv(time, .cs) ~", rhs)), data = dat)
    cs_tab <- surv_hr_table(csfit); names(cs_tab)[names(cs_tab) == "HR"] <- "Cause-specific HR"
    if ("Group" %in% names(dat)) cs_tab$Term <- sub("^Group", paste0(grp, ": "), cs_tab$Term)
  }
  pdf <- do.call(rbind, lapply(seq_along(cif$strata %||% 1), function(i) {
    idx <- if (is.null(cif$strata)) seq_along(cif$time) else { e <- cumsum(cif$strata); s <- c(1, utils::head(e, -1) + 1); s[i]:e[i] }
    data.frame(time = c(0, cif$time[idx]), cif = c(0, cif$pstate[idx, match(cause, cif$states)]),
               Group = if (is.null(cif$strata)) "All" else sub("^[^=]*=", "", names(cif$strata)[i])) }))
  g <- ggplot2::ggplot(pdf, ggplot2::aes(time, cif, colour = Group)) + ggplot2::geom_step(linewidth = 0.9) +
    ggplot2::labs(x = "Time", y = sprintf("Cumulative incidence of '%s'", cause), colour = NULL, title = "Cumulative incidence (competing risks)") + adv_theme()
  ne <- table(dat$fstatus)
  adv_result("Competing risks",
             c(sprintf("%d subjects: %s.", nrow(dat), paste(sprintf("%s = %d", names(ne), as.integer(ne)), collapse = ", ")),
               if (!is.null(gray)) sprintf("Gray's test for '%s' between groups: p = %s.", cause, adv_p(gray$p[gray$Event == cause])),
               if (!is.null(fg_tab)) paste(sprintf("%s: subdistribution HR %.2f (95%% CI %.2f to %.2f)", fg_tab$Term, fg_tab$`Subdistribution HR`, fg_tab$`CI lower`, fg_tab$`CI upper`), collapse = "; ")),
             list(`Cumulative incidence` = ci_tab, `Gray's test` = gray, `Fine-Gray model` = fg_tab, `Cause-specific Cox model` = cs_tab), list(`Cumulative incidence` = g),
             paste(sprintf("Because '%s' prevents the event of interest, cumulative incidence was estimated with the Aalen-Johansen estimator instead of 1 \u2212 Kaplan-Meier%s.", paste(others, collapse = "', '"), if (!is.null(gray)) " and compared between groups with Gray's test" else ""),
                   if (!is.null(fg_tab)) "Covariate effects were estimated with the Fine-Gray subdistribution hazards model (effect on cumulative incidence) and cause-specific Cox models (effect on the event rate) (Fine & Gray 1999; Putter et al. 2007; Austin et al. 2016)." else "",
                   adv_software(c("survival", if (!is.null(gray)) "cmprsk"))),
             refs = c("fine_gray1999", "putter2007", "austin2016"),
             notes = c(cc$note, if ("Group" %in% names(dat) && !adv_has("cmprsk")) "Gray's test needs the R package 'cmprsk' (install.packages(\"cmprsk\")).",
                       "Subdistribution HRs describe effects on the cumulative incidence (risk); cause-specific HRs describe effects on the rate among those still event-free. Report both for aetiological questions."))
}

# ---- time-dependent AUC (cumulative/dynamic, IPCW) ------------------------------------------
auc_cd <- function(time, event, marker, t) {
  G <- km_censor(time, event)
  case <- time <= t & event == 1; ctrl <- time > t
  if (!any(case) || !any(ctrl)) return(NA_real_)
  w <- 1 / G(time[case], left = TRUE); mc <- marker[case]; mk <- marker[ctrl]
  num <- sum(w * vapply(mc, function(m) sum(m > mk) + 0.5 * sum(m == mk), 0))
  num / (sum(w) * length(mk))
}

run_auc_t <- function(d, roles, o) {
  t <- adv_num(d[[roles$time]]); e <- adv_event(d[[roles$event]])
  times <- suppressWarnings(as.numeric(strsplit(o$times %||% "", ",")[[1]])); times <- times[is.finite(times) & times > 0]
  if (!length(times)) times <- signif(stats::quantile(t[e == 1], c(0.25, 0.5, 0.75), na.rm = TRUE, names = FALSE), 3)
  rows <- list(); curves <- list(); B <- as.integer(o$B)
  for (m in roles$markers) {
    x <- adv_num(d[[m]]); if (identical(o$direction, "lower")) x <- -x
    k <- !is.na(t) & !is.na(e) & !is.na(x); tt <- t[k]; ee <- e[k]; xx <- x[k]
    est <- vapply(times, function(s) auc_cd(tt, ee, xx, s), 0)
    ci <- if (B > 0) adv_with_seed(o$seed, { bs <- replicate(B, { i <- sample.int(length(tt), replace = TRUE); vapply(times, function(s) auc_cd(tt[i], ee[i], xx[i], s), 0) })
      bs <- matrix(bs, nrow = length(times)); t(apply(bs, 1, stats::quantile, c(0.025, 0.975), na.rm = TRUE)) }) else matrix(NA, length(times), 2)
    rows[[m]] <- data.frame(Marker = m, Time = times, Cases = vapply(times, function(s) sum(tt <= s & ee == 1), 0L), Controls = vapply(times, function(s) sum(tt > s), 0L),
                            `AUC(t)` = est, `CI lower` = ci[, 1], `CI upper` = ci[, 2], check.names = FALSE)
    grid <- seq(stats::quantile(tt[ee == 1], 0.1), stats::quantile(tt[ee == 1], 0.9), length.out = 25)
    curves[[m]] <- data.frame(Marker = m, Time = grid, AUC = vapply(grid, function(s) auc_cd(tt, ee, xx, s), 0))
  }
  tab <- do.call(rbind, rows); rownames(tab) <- NULL
  g <- ggplot2::ggplot(do.call(rbind, curves), ggplot2::aes(Time, AUC, colour = Marker)) + ggplot2::geom_hline(yintercept = 0.5, linetype = 2, colour = "grey60") + ggplot2::geom_line(linewidth = 0.9) +
    ggplot2::coord_cartesian(ylim = c(0.4, 1)) + ggplot2::labs(y = "AUC(t), cumulative/dynamic", colour = NULL, title = "Time-dependent AUC") + adv_theme()
  adv_result("Time-dependent ROC", paste(sprintf("%s at t = %s: AUC %.3f", tab$Marker, format(tab$Time), tab$`AUC(t)`), collapse = "; "),
             list(`AUC(t)` = tab), list(`AUC over time` = g),
             paste("Discrimination at fixed times was assessed with cumulative/dynamic time-dependent ROC curves (cases: event by t; controls: event-free beyond t), with inverse probability of censoring weights from the Kaplan-Meier estimate of the censoring distribution (Heagerty et al. 2000; Blanche et al. 2013)",
                   if (B > 0) sprintf("; 95%% CIs from %d bootstrap samples (percentile).", B) else ".", adv_software("survival")),
             refs = c("heagerty2000", "blanche2013"), notes = "Choose the time points before looking at the results. A marker measured at baseline is assumed; for a model's risk score computed on the same data the AUC is optimistic (use 'Prediction model' validation).")
}

# ---- extended Cox ------------------------------------------------------------------------
run_cox_extended <- function(d, roles, o) {
  dat <- data.frame(time = adv_num(d[[roles$time]]), event = adv_event(d[[roles$event]]))
  preds <- roles$predictors; dat <- cbind(dat, adv_predictors(d, preds))
  st <- roles$strata; cl <- roles$cluster
  if (!is.null(st) && nzchar(st)) dat$.strata <- adv_fac(d[[st]])
  if (!is.null(cl) && nzchar(cl)) dat$.cluster <- as.character(d[[cl]])
  cc <- adv_complete(dat); dat <- cc$data
  terms <- adv_rhs(preds); notes <- cc$note
  ttv <- o$tt_var
  if (nzchar(ttv %||% "")) { if (!ttv %in% preds || !is.numeric(dat[[ttv]])) stop("The time-varying effect must be one of the numeric predictors.", call. = FALSE)
    terms <- paste(terms, sprintf("+ tt(%s)", adv_q(ttv))) }
  if (".strata" %in% names(dat)) terms <- paste(terms, "+ strata(.strata)")
  if (".cluster" %in% names(dat)) terms <- paste(terms, if (identical(o$cluster_method, "frailty")) "+ frailty(.cluster, distribution = 'gamma')" else "+ cluster(.cluster)")
  f <- stats::as.formula(paste("survival::Surv(time, event) ~", terms))
  fit <- if (nzchar(ttv %||% "")) survival::coxph(f, data = dat, tt = function(x, t, ...) x * log(t)) else survival::coxph(f, data = dat)
  hr <- surv_hr_table(fit); hr <- hr[!grepl("^frailty", hr$Term), , drop = FALSE]
  ph <- if (!nzchar(ttv %||% "") && !identical(o$cluster_method, "frailty")) surv_ph_table(fit)
  if (nzchar(ttv %||% "")) notes <- c(notes, sprintf("The effect of %s changes with time: HR(t) = exp(\u03b21 + \u03b22 \u00d7 log t), where \u03b22 is the 'tt(%s)' row.", ttv, ttv))
  zp <- tryCatch({ z <- survival::cox.zph(fit); v <- 1; df <- data.frame(time = z$x, resid = z$y[, v])
    ggplot2::ggplot(df, ggplot2::aes(time, resid)) + ggplot2::geom_point(alpha = 0.4) + ggplot2::geom_smooth(method = "loess", formula = y ~ x, colour = "#2166ac") +
      ggplot2::labs(x = "Time (transformed)", y = sprintf("Scaled Schoenfeld residual: %s", colnames(z$y)[v]), title = "Proportional hazards check") + adv_theme() }, error = function(e) NULL)
  adv_result("Extended Cox model",
             c(sprintf("%d subjects, %d events%s%s.", nrow(dat), sum(dat$event), if (".strata" %in% names(dat)) sprintf("; stratified by %s", st) else "",
                       if (".cluster" %in% names(dat)) sprintf("; %s for %s (%d clusters)", if (identical(o$cluster_method, "frailty")) "shared gamma frailty" else "robust SE clustered", cl, length(unique(dat$.cluster))) else "")),
             list(`Hazard ratios` = hr, `Proportional hazards check` = ph), list(`Hazard ratios` = pred_forest(hr[!grepl("^tt\\(", hr$Term), , drop = FALSE], "cox"), `PH check` = zp),
             paste("A Cox proportional hazards model was fitted", if (".strata" %in% names(dat)) sprintf("with separate baseline hazards for each level of %s (stratified)", st) else "",
                   if (".cluster" %in% names(dat)) (if (identical(o$cluster_method, "frailty")) sprintf("with a shared gamma frailty for %s", cl) else sprintf("with robust standard errors clustered on %s", cl)) else "",
                   if (nzchar(ttv %||% "")) sprintf("and a time-varying effect of %s (interaction with log time)", ttv) else "", ".", adv_software("survival")) |> gsub(pattern = " +\\.", replacement = "."),
             refs = c("grambsch", "survival_pkg"), notes = notes)
}

# ---- joint model (optional JMbayes2) --------------------------------------------------------
run_joint_model <- function(d, roles, o) {
  adv_need("JMbayes2")
  long <- data.frame(.id = as.character(d[[roles$id]]), .t = adv_num(d[[roles$visit_time]]), .y = adv_num(d[[roles$marker]]))
  base <- d[!duplicated(d[[roles$id]]), , drop = FALSE]
  sdat <- data.frame(.id = as.character(base[[roles$id]]), .T = adv_num(base[[roles$end_time]]), .E = adv_event(base[[roles$event]]))
  bc <- roles$baseline %||% character(); if (length(bc)) sdat <- cbind(sdat, adv_predictors(base, bc))
  sdat <- sdat[stats::complete.cases(sdat), , drop = FALSE]; long <- long[stats::complete.cases(long) & long$.id %in% sdat$.id, , drop = FALSE]
  long <- long[long$.t <= sdat$.T[match(long$.id, sdat$.id)], , drop = FALSE]
  lme_fit <- nlme::lme(.y ~ .t, random = if (identical(o$random, "slope")) ~ .t | .id else ~ 1 | .id, data = long, control = nlme::lmeControl(opt = "optim"))
  cox_fit <- survival::coxph(stats::as.formula(paste("survival::Surv(.T, .E) ~", if (length(bc)) adv_rhs(bc) else "1")), data = sdat, x = TRUE)
  jm <- adv_with_seed(o$seed, JMbayes2::jm(cox_fit, list(lme_fit), time_var = ".t", n_iter = as.integer(o$n_iter), n_burnin = as.integer(o$n_iter) %/% 2, n_chains = 2L, cores = 1L))
  s <- summary(jm)$Survival
  tab <- data.frame(Term = rownames(s), Mean = s$Mean, SD = s$StDev, `CrI lower` = s$`2.5%`, `CrI upper` = s$`97.5%`, `exp(Mean)` = exp(s$Mean), p = s$P, Rhat = s$Rhat, check.names = FALSE, row.names = NULL)
  tab$Term <- sub("value\\(\\.y\\)", sprintf("Current value of %s", roles$marker), tab$Term)
  adv_result("Joint model (longitudinal marker + survival)",
             sprintf("Association between the current value of %s and the hazard: HR per unit %.2f (95%% credible interval %.2f to %.2f).", roles$marker,
                     exp(s$Mean[grepl("value", rownames(s))][1]), exp(s$`2.5%`[grepl("value", rownames(s))][1]), exp(s$`97.5%`[grepl("value", rownames(s))][1])),
             list(`Survival submodel` = tab), list(),
             paste(sprintf("The repeated measurements of %s and the time to event were analysed with a Bayesian joint model (JMbayes2): a linear mixed model with %s for the marker and a proportional hazards model linked through the current marker value; %d iterations per chain, 2 chains.",
                           roles$marker, if (identical(o$random, "slope")) "random intercepts and slopes" else "random intercepts", as.integer(o$n_iter)), adv_software(c("JMbayes2", "nlme", "survival"))),
             refs = c("jmbayes2_pkg"), notes = c("Check convergence: Rhat close to 1 for every parameter. Increase the iterations if not.", "The marker trajectory is assumed linear in time."))
}

# ---- registration --------------------------------------------------------------------------
adv_register("td_cox", "Time-dependent Cox model (repeated measurements)", "surv",
  roles = list(role("id", "Subject ID", "any"), role("visit_time", "Time of each measurement", "num"), role("end_time", "End of follow-up (same on every row of a subject)", "num"),
               role("event", "Event at end of follow-up (1/0)", "any"), role("tv_covariates", "Time-dependent covariates (measured at each visit)", "multi_num"),
               role("baseline", "Baseline covariates (optional)", "multi", required = FALSE)),
  options = list(opt_num("lag", "Lag measurements by (time units; 0 = none)", 0, 0, NA, NA), opt_check("robust", "Robust SE clustered on subject", FALSE)),
  run = run_td_cox, example = function() list(data = td_example(), roles = list(id = "id", visit_time = "day", end_time = "futime", event = "death", tv_covariates = c("log_bili", "albumin"), baseline = c("age", "trt"))),
  help = "One row per visit: subject ID, visit time, the values measured at that visit, and the subject's end of follow-up and event (repeated on every row).")

adv_register("landmark", "Landmark analysis (exposure that starts after baseline)", "surv",
  roles = list(role("time", "Time to event (from baseline)", "num"), role("event", "Event (1/0)", "any"),
               role("exposure_time", "Time exposure started (empty = never)", "num"), role("covariates", "Adjust for (optional)", "multi", required = FALSE)),
  options = list(opt_num("landmark", "Landmark time", 90, 0, NA, NA), opt_num("window", "Follow-up window after the landmark (0 = all)", 0, 0, NA, NA)),
  run = run_landmark, example = function() list(data = landmark_example(), roles = list(time = "time", event = "status", exposure_time = "response_day")))

adv_register("competing", "Competing risks (cumulative incidence, Fine-Gray)", "surv",
  roles = list(role("time", "Time", "num"), role("status", "Status (censored / event / competing event codes)", "any"),
               role("group", "Compare groups (optional)", "cat", required = FALSE), role("covariates", "Covariates for regression (optional)", "multi", required = FALSE)),
  options = list(opt_text("event_code", "Code of the event of interest", "1"), opt_text("censor_code", "Code for censored", "0"), opt_text("times", "Report incidence at times (comma-separated)", "")),
  run = run_competing, example = function() list(data = competing_example(), roles = list(time = "time", status = "status", group = "sex", covariates = "age")),
  pkgs = "cmprsk", help = "Status has three or more codes: censored, the event of interest, and one or more competing events (e.g. death before relapse).")

adv_register("auc_t", "Time-dependent ROC / AUC(t)", "surv",
  roles = list(role("time", "Time", "num"), role("event", "Event (1/0)", "any"), role("markers", "Marker(s) or risk score(s)", "multi_num")),
  options = list(opt_text("times", "Time points (comma-separated)", ""), opt_select("direction", "Higher marker means", c("Higher risk" = "higher", "Lower risk" = "lower")),
                 opt_num("B", "Bootstrap samples for CIs (0 = none)", 200, 0, 2000, 50), opt_num("seed", "Random seed", 2026, 1, NA, 1)),
  run = run_auc_t, example = function() list(data = pred_example(), roles = list(time = "time", event = "status", markers = c("ph.ecog", "wt.loss"))))

adv_register("cox_extended", "Cox model: strata, clusters, frailty, time-varying effect", "surv",
  roles = list(role("time", "Time", "num"), role("event", "Event (1/0)", "any"), role("predictors", "Predictors", "multi"),
               role("strata", "Stratify by (optional)", "cat", required = FALSE), role("cluster", "Cluster (centre, litter, patient; optional)", "any", required = FALSE)),
  options = list(opt_select("cluster_method", "Cluster handling", c("Robust (sandwich) SE" = "robust", "Shared gamma frailty" = "frailty")),
                 opt_text("tt_var", "Time-varying effect for (one numeric predictor; blank = none)", "")),
  run = run_cox_extended, example = function() list(data = pred_example(), roles = list(time = "time", event = "status", predictors = c("age", "ph.ecog"), strata = "sex")))

adv_register("joint_model", "Joint model: longitudinal marker + survival", "surv",
  roles = list(role("id", "Subject ID", "any"), role("visit_time", "Time of each measurement", "num"), role("marker", "Marker (repeated)", "num"),
               role("end_time", "End of follow-up", "num"), role("event", "Event (1/0)", "any"), role("baseline", "Baseline covariates (optional)", "multi", required = FALSE)),
  options = list(opt_select("random", "Random effects", c("Intercept and slope" = "slope", "Intercept only" = "intercept")), opt_num("n_iter", "MCMC iterations per chain", 3500, 1000, 50000, 500),
                 opt_num("seed", "Random seed", 2026, 1, NA, 1)),
  run = run_joint_model, example = function() list(data = td_example(), roles = list(id = "id", visit_time = "day", marker = "log_bili", end_time = "futime", event = "death", baseline = "trt")),
  pkgs = "JMbayes2", help = "Slow (Bayesian MCMC; minutes). Needs the optional package JMbayes2.")

# ---- examples -------------------------------------------------------------------------------
# survival::pbcseq (Mayo Clinic PBC follow-up visits; Therneau & Grambsch 2000): death = status 2
td_example <- function() { p <- survival::pbcseq
  # treatment arm kept as a neutral label: the help page says 1/2 but the data are coded 0/1
  data.frame(id = p$id, day = p$day, futime = p$futime, death = as.integer(p$status == 2), log_bili = log(p$bili), albumin = p$albumin,
             age = p$age, trt = paste("Arm", p$trt)) }
# Simulated: response to treatment occurs during follow-up
landmark_example <- function() adv_with_seed(5, { n <- 300; response_day <- ifelse(stats::runif(n) < 0.5, round(stats::runif(n, 20, 200)), NA)
  base <- stats::rexp(n, 1 / 600); time <- round(pmin(base * ifelse(!is.na(response_day), 1.5, 1), 1500)); status <- as.integer(time < 1500)
  data.frame(id = seq_len(n), time = pmax(time, 1), status, response_day = ifelse(!is.na(response_day) & response_day < time, response_day, NA)) })
# survival::mgus2 (Kyle et al.; progression to plasma cell malignancy vs death): 0 censored, 1 progression, 2 death
competing_example <- function() { m <- survival::mgus2; et <- ifelse(m$pstat == 1, m$ptime, m$futime); st <- ifelse(m$pstat == 1, 1L, 2L * m$death)
  data.frame(time = et, status = st, age = m$age, sex = ifelse(m$sex == "M", "Male", "Female"))[stats::complete.cases(et, st), ] }
