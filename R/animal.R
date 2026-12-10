# Animal models: mouse / rat and zebrafish workflows -----------------------------------------
# Registered in the Advanced analyses registry (R/adv_core.R) under the families "mouse",
# "zebrafish" and "arrive"; shown on their own page (Modules > Animal models) by the generic
# module page in R/app_advanced.R. Shiny-free.
#
# Conventions, as in the rest of Plotwise:
#  - the experimental unit is the animal, or the cage / litter / dish / clutch when the
#    treatment was given to the whole group (optional "unit" role); repeated or technical
#    measurements are averaged within the unit first (Lazic et al. 2018);
#  - group comparisons use Welch tests (Welch ANOVA for 3+ groups) with Holm-adjusted pairwise
#    comparisons; rank-based p values are shown alongside;
#  - repeated measurements over time use a linear mixed model with a random intercept per animal
#    (nlme; Pinheiro & Bates 2000);
#  - example data are simulated teaching data and are labelled as such.

# ---- shared helpers --------------------------------------------------------------------------

an_group <- function(v, control = NULL) { f <- factor(as.character(v)); if (!is.null(control) && nzchar(control %||% "") && control %in% levels(f)) f <- stats::relevel(f, control); f }

# One value per experimental unit. `unit` (optional) is a cage, litter, dish or clutch column; the
# mean of the animals in each unit is used, and every unit must belong to one group.
an_unit_values <- function(value, group, id = NULL, unit = NULL) {
  d <- data.frame(Value = value, Group = as.character(group), ID = if (is.null(id)) seq_along(value) else as.character(id),
                  Unit = if (is.null(unit)) NA_character_ else as.character(unit), stringsAsFactors = FALSE)
  d <- d[is.finite(d$Value) & !is.na(d$Group) & nzchar(d$Group), , drop = FALSE]
  notes <- character()
  if (!is.null(unit)) {
    d <- d[!is.na(d$Unit) & nzchar(d$Unit), , drop = FALSE]
    mixed <- tapply(d$Group, d$Unit, function(g) length(unique(g)) > 1)
    if (any(mixed)) stop(sprintf("Each cage, litter, dish or clutch must belong to one group when it is the unit; these contain several groups: %s. If animals were allocated individually, leave the unit column empty.",
                                 paste(utils::head(names(mixed)[mixed], 5), collapse = ", ")), call. = FALSE)
    a <- stats::aggregate(Value ~ Unit + Group, d, mean); k <- stats::aggregate(Value ~ Unit + Group, d, length)
    a$n_animals <- k$Value; notes <- c(notes, sprintf("The unit column was used: the mean of each of %d units (%d animals) was analysed, so n is the number of units.", nrow(a), nrow(d)))
    return(list(data = data.frame(ID = a$Unit, Group = a$Group, Value = a$Value, n_animals = a$n_animals, stringsAsFactors = FALSE), notes = notes, unit = TRUE))
  }
  list(data = d[, c("ID", "Group", "Value")], notes = notes, unit = FALSE)
}

# Stop when one animal ID appears in more than one group (usually IDs reused across groups)
an_check_ids <- function(id, g) {
  k <- tapply(as.character(g), id, function(v) length(unique(stats::na.omit(v))))
  if (any(k > 1)) stop(sprintf("These IDs appear in more than one group: %s. Each animal needs its own ID (for example add the group to the ID).",
                               paste(utils::head(names(k)[k > 1], 5), collapse = ", ")), call. = FALSE)
  invisible(TRUE)
}

# Summary per group: n, mean, SD, SEM, 95% CI, median
an_summary <- function(v, g) {
  do.call(rbind, lapply(levels(g), function(l) { x <- v[g == l & is.finite(v)]; n <- length(x); s <- if (n > 1) stats::sd(x) else NA
    h <- if (n > 1) stats::qt(0.975, n - 1) * s / sqrt(n) else NA
    data.frame(Group = l, n = n, Mean = mean(x), SD = s, SEM = s / sqrt(n), `95% CI low` = mean(x) - h, `95% CI high` = mean(x) + h, Median = stats::median(x), check.names = FALSE) }))
}

# Welch comparison of groups: 2 groups -> Welch t (difference with 95% CI) + Mann-Whitney;
# 3+ groups -> Welch ANOVA + Kruskal-Wallis, then pairwise Welch t tests (vs control, or all pairs) with Holm.
an_compare <- function(v, g, label = "Value", vs_control = TRUE) {
  ok <- is.finite(v) & !is.na(g); v <- v[ok]; g <- droplevels(g[ok]); lv <- levels(g); k <- length(lv)
  if (k < 2) stop("At least two groups are needed.", call. = FALSE)
  if (any(table(g) < 2)) stop(sprintf("Each group needs at least 2 units; %s has fewer.", paste(names(which(table(g) < 2)), collapse = ", ")), call. = FALSE)
  if (any(tapply(v, g, stats::sd) == 0)) stop(sprintf("'%s' has no spread within at least one group (all values equal), so a Welch test is not possible.", label), call. = FALSE)
  pair <- function(a, b) { x <- v[g == b]; y <- v[g == a]; t <- stats::t.test(x, y)
    data.frame(Comparison = sprintf("%s vs %s", b, a), Difference = mean(x) - mean(y), `95% CI low` = t$conf.int[1], `95% CI high` = t$conf.int[2],
               t = unname(t$statistic), df = unname(t$parameter), p = t$p.value, `p (Mann-Whitney)` = suppressWarnings(stats::wilcox.test(x, y, exact = FALSE)$p.value), check.names = FALSE) }
  if (k == 2) {
    pw <- pair(lv[1], lv[2])
    return(list(overall = data.frame(Outcome = label, Test = "Welch t test", Statistic = pw$t, df = sprintf("%.1f", pw$df), p = pw$p, `p (rank-based)` = pw$`p (Mann-Whitney)`, check.names = FALSE),
                pairwise = pw, p = pw$p))
  }
  oa <- stats::oneway.test(v ~ g, var.equal = FALSE); kw <- stats::kruskal.test(v ~ g)
  prs <- if (vs_control) lapply(lv[-1], function(b) c(lv[1], b)) else utils::combn(lv, 2, simplify = FALSE)
  pw <- do.call(rbind, lapply(prs, function(x) pair(x[1], x[2]))); pw$`p (Holm)` <- stats::p.adjust(pw$p, "holm")
  list(overall = data.frame(Outcome = label, Test = "Welch one-way ANOVA", Statistic = unname(oa$statistic), df = sprintf("%.1f, %.1f", oa$parameter[1], oa$parameter[2]),
                            p = oa$p.value, `p (rank-based)` = kw$p.value, check.names = FALSE), pairwise = pw, p = oa$p.value)
}

# Trapezoid area under a curve (x sorted)
an_auc <- function(x, y) { o <- order(x); x <- x[o]; y <- y[o]; ok <- is.finite(x) & is.finite(y); x <- x[ok]; y <- y[ok]
  if (length(x) < 2) return(NA_real_); sum(diff(x) * (utils::head(y, -1) + utils::tail(y, -1)) / 2) }

an_cols <- function(n) OKABE_ITO[((seq_len(n) - 1) %% length(OKABE_ITO)) + 1]

# Points per unit with mean and 95% CI per group
an_dot_plot <- function(d, ylab, title = NULL, hline = NULL) {
  sm <- an_summary(d$Value, d$Group)
  p <- ggplot2::ggplot(d, ggplot2::aes(Group, Value, colour = Group))
  if (!is.null(hline)) p <- p + ggplot2::geom_hline(yintercept = hline, linetype = 2, colour = "grey50")
  p + ggplot2::geom_jitter(width = 0.12, height = 0, size = 2.4, alpha = 0.8) +
    ggplot2::geom_errorbar(data = sm, ggplot2::aes(x = Group, ymin = `95% CI low`, ymax = `95% CI high`), inherit.aes = FALSE, width = 0.2, linewidth = 0.7) +
    ggplot2::geom_point(data = sm, ggplot2::aes(x = Group, y = Mean), inherit.aes = FALSE, shape = 95, size = 9) +
    ggplot2::scale_colour_manual(values = an_cols(nlevels(d$Group)), guide = "none") + ggplot2::labs(x = NULL, y = ylab, title = title,
      caption = "Points: one per experimental unit; bar: mean with 95% CI") + adv_theme()
}

# Mean ± SEM over time per group, with thin lines per animal
an_time_plot <- function(d, ylab, xlab = "Time", hline = NULL, title = NULL, log_y = FALSE, individual = TRUE) {
  sm <- stats::aggregate(Value ~ Group + Time, d, function(v) c(m = mean(v), se = stats::sd(v) / sqrt(length(v))))
  sm <- data.frame(Group = sm$Group, Time = sm$Time, m = sm$Value[, "m"], se = sm$Value[, "se"])
  cols <- an_cols(nlevels(d$Group))
  p <- ggplot2::ggplot()
  if (!is.null(hline)) p <- p + ggplot2::geom_hline(yintercept = hline, linetype = 2, colour = "grey45")
  if (individual) p <- p + ggplot2::geom_line(data = d, ggplot2::aes(Time, Value, group = ID, colour = Group), alpha = 0.25, linewidth = 0.4)
  p <- p + ggplot2::geom_errorbar(data = sm, ggplot2::aes(Time, ymin = m - se, ymax = m + se, colour = Group), width = 0, linewidth = 0.6) +
    ggplot2::geom_line(data = sm, ggplot2::aes(Time, m, colour = Group), linewidth = 1) + ggplot2::geom_point(data = sm, ggplot2::aes(Time, m, colour = Group), size = 2.2) +
    ggplot2::scale_colour_manual(values = cols, name = NULL) + ggplot2::labs(x = xlab, y = ylab, title = title, caption = "Thick lines: group mean \u00b1 SEM; thin lines: individual animals") + adv_theme()
  if (log_y) p <- p + ggplot2::scale_y_log10()
  p
}

an_methods_compare <- function(k, unit_word = "animal") sprintf(
  "Groups were compared on one value per %s using %s, with rank-based tests (%s) as a sensitivity analysis%s.", unit_word,
  if (k == 2) "Welch's t test" else "Welch's one-way ANOVA", if (k == 2) "Mann-Whitney" else "Kruskal-Wallis",
  if (k > 2) " and pairwise Welch t tests against the control group with Holm's adjustment" else "")

# ---- 1. Body weight over time ---------------------------------------------------------------

run_an_bodyweight <- function(d, roles, o) {
  id <- as.character(d[[roles$id]]); g <- an_group(d[[roles$group]], o$control); t <- adv_num(d[[roles$time]]); w <- adv_num(d[[roles$weight]])
  an_check_ids(id, g)
  x <- data.frame(ID = id, Group = g, Time = t, W = w)[is.finite(t) & is.finite(w) & !is.na(g), ]
  base <- tapply(seq_len(nrow(x)), x$ID, function(i) x$W[i][which.min(x$Time[i])])
  x$Value <- as.numeric(100 * (x$W / base[x$ID] - 1))
  thr <- -abs(o$endpoint %||% 20)
  ep <- do.call(rbind, lapply(split(x, x$ID), function(a) { a <- a[order(a$Time), ]; hit <- which(a$Value <= thr)
    data.frame(Animal = a$ID[1], Group = as.character(a$Group[1]), `Largest loss (%)` = -min(a$Value), `Reached endpoint` = if (length(hit)) "yes" else "no",
               `First time at endpoint` = if (length(hit)) a$Time[hit[1]] else NA, check.names = FALSE) }))
  sm <- stats::aggregate(Value ~ Group + Time, x, function(v) c(n = length(v), Mean = mean(v), SD = stats::sd(v)))
  sm <- data.frame(Group = sm$Group, Time = sm$Time, n = sm$Value[, "n"], `Mean change (%)` = sm$Value[, "Mean"], SD = sm$Value[, "SD"], check.names = FALSE)
  notes <- c("Body weight is expressed as % change from each animal's first (baseline) weight.",
             sprintf("%d of %d animals lost %s%% or more of their baseline weight at some point. Weight loss limits are humane end points set by your animal ethics committee; %s%% is a common limit (Workman et al. 2010), not a rule.",
                     sum(ep$`Reached endpoint` == "yes"), nrow(ep), abs(thr), abs(thr)))
  tests <- NULL; summ <- character()
  if (identical(o$analysis, "auc")) {
    a <- do.call(rbind, lapply(split(x, x$ID), function(z) data.frame(ID = z$ID[1], Group = as.character(z$Group[1]),
          Value = an_auc(z$Time, z$Value) / diff(range(z$Time)))))
    a$Group <- factor(a$Group, levels = levels(g)); cmp <- an_compare(a$Value, a$Group, "Average % weight change (AUC / duration)")
    tests <- list(`Group comparison` = cmp$overall, `Pairwise` = if (nlevels(g) > 2) cmp$pairwise else cmp$pairwise[, setdiff(names(cmp$pairwise), "p (Holm)")])
    summ <- sprintf("Average weight change over the study (area under each animal's curve divided by its duration): %s.", paste(sprintf("%s %.1f%%", levels(g), tapply(a$Value, a$Group, mean)), collapse = "; "))
    summ <- c(summ, sprintf("%s: p = %s.", cmp$overall$Test, adv_p(cmp$p)))
    meth <- "For each animal, the area under the % weight change curve was calculated with the trapezoid rule and divided by the observation time, giving the average % change. "
    meth <- paste0(meth, an_methods_compare(nlevels(g)))
  } else {
    xm <- x[x$Time > min(x$Time), ]; xm$TimeF <- factor(xm$Time)
    fit <- nlme::lme(Value ~ Group * TimeF, random = ~ 1 | ID, data = xm, method = "REML", na.action = stats::na.omit)
    an <- as.data.frame(stats::anova(fit)); an <- cbind(Term = rownames(an), an); rownames(an) <- NULL
    names(an) <- c("Term", "numDF", "denDF", "F", "p"); an <- an[an$Term != "(Intercept)", ]
    an$Term <- c(Group = "Group", TimeF = "Time", `Group:TimeF` = "Group \u00d7 time")[an$Term]
    tests <- list(`Mixed model (F tests)` = an)
    pint <- an$p[an$Term == "Group \u00d7 time"]
    summ <- c(sprintf("Group \u00d7 time interaction (do the groups change differently over time?): F = %.2f, p = %s.", an$F[an$Term == "Group \u00d7 time"], adv_p(pint)),
              sprintf("Mean change at the last time point (%s): %s.", max(x$Time), paste(sprintf("%s %.1f%%", sm$Group[sm$Time == max(sm$Time)], sm$`Mean change (%)`[sm$Time == max(sm$Time)]), collapse = "; ")))
    meth <- "Percentage change from baseline was analysed with a linear mixed model with group, time (as a factor) and their interaction as fixed effects and a random intercept for each animal (REML, nlme). The baseline time point was excluded because it is 0% by definition."
    notes <- c(notes, "The model assumes the same correlation between any two time points of one animal (random intercept). With many time points, consider the 'average change (AUC)' option or a model with an autoregressive correlation.")
  }
  xx <- x; xx$Group <- factor(xx$Group, levels = levels(g))
  adv_result("Body weight over time", handoff = an_handoff_time(x, "Change from baseline weight (%)", "Day"), summary = summ,
    tables = c(list(`Summary by time` = sm), tests, list(`Humane end points` = ep)),
    plots = list(`Weight change` = an_time_plot(xx, "Change from baseline weight (%)", roles$time, hline = thr)),
    methods = paste(meth, adv_software("nlme")), refs = c("workman2010", "pinheiro_bates", "nlme_pkg", "lazic2018", "arrive2020"), notes = notes)
}

# ---- 2. Tumour growth --------------------------------------------------------------------------

run_an_tumour <- function(d, roles, o) {
  id <- as.character(d[[roles$id]]); g <- an_group(d[[roles$group]], o$control); day <- adv_num(d[[roles$day]])
  vol <- if (!is.null(roles$volume) && nzchar(roles$volume)) adv_num(d[[roles$volume]]) else NULL
  if (is.null(vol)) {
    if (is.null(roles$length) || is.null(roles$width) || !nzchar(roles$length %||% "") || !nzchar(roles$width %||% ""))
      stop("Choose a volume column, or the length and width columns (calliper measurements).", call. = FALSE)
    L <- adv_num(d[[roles$length]]); W <- adv_num(d[[roles$width]]); a <- pmax(L, W); b <- pmin(L, W); vol <- a * b^2 / 2
  }
  an_check_ids(id, g)
  x <- data.frame(ID = id, Group = g, Time = day, Value = vol)[is.finite(day) & is.finite(vol) & !is.na(g), ]
  lv <- levels(g); ctrl <- lv[1]; notes <- character()
  if (is.null(roles$volume) || !nzchar(roles$volume %||% "")) notes <- c(notes, "Volume was calculated from calliper length (L, the longer side) and width (W) as L \u00d7 W\u00b2 / 2 (Tomayko & Reynolds 1989).")
  sm <- stats::aggregate(Value ~ Group + Time, x, function(v) c(n = length(v), Mean = mean(v), SD = stats::sd(v)))
  sm <- data.frame(Group = sm$Group, Day = sm$Time, n = sm$Value[, "n"], `Mean volume` = sm$Value[, "Mean"], SD = sm$Value[, "SD"], check.names = FALSE)
  # TGI on a day where every group still has data
  days_all <- Reduce(intersect, lapply(split(x$Time, x$Group), unique)); d0 <- min(x$Time)
  tday <- if (is.finite(o$tgi_day %||% NA) && o$tgi_day %in% days_all) o$tgi_day else max(days_all)
  mv <- function(gr, t) mean(x$Value[x$Group == gr & x$Time == t])
  dC <- mv(ctrl, tday) - mv(ctrl, d0)
  tgi <- data.frame(Group = lv[-1], Day = tday, `Change in volume` = vapply(lv[-1], function(l) mv(l, tday) - mv(l, d0), 0), `Control change` = dC, check.names = FALSE)
  tgi$`TGI (%)` <- 100 * (1 - tgi$`Change in volume` / dC)
  # growth rate: log volume, mixed model with random intercept and slope per tumour
  xl <- x[x$Value > 0, ]; if (nrow(xl) < nrow(x)) notes <- c(notes, sprintf("%d measurements with zero volume were left out of the growth-rate model (log scale).", nrow(x) - nrow(xl)))
  xl$lv <- log(xl$Value)
  fit <- tryCatch(nlme::lme(lv ~ Time * Group, random = ~ Time | ID, data = xl, control = nlme::lmeControl(opt = "optim")),
                  error = function(e) nlme::lme(lv ~ Time * Group, random = ~ 1 | ID, data = xl))
  ct <- summary(fit)$tTable; ci <- tryCatch(nlme::intervals(fit, which = "fixed")$fixed, error = function(e) NULL)
  slope0 <- ct["Time", "Value"]
  gr <- data.frame(Group = lv, `Growth rate (per day, log scale)` = c(slope0, slope0 + ct[paste0("Time:Group", lv[-1]), "Value"]), check.names = FALSE)
  gr$`Doubling time (days)` <- ifelse(gr[[2]] > 0, log(2) / gr[[2]], NA)
  cmp <- data.frame(Comparison = sprintf("%s vs %s", lv[-1], ctrl), `Difference in growth rate` = ct[paste0("Time:Group", lv[-1]), "Value"],
                    `95% CI low` = if (!is.null(ci)) ci[paste0("Time:Group", lv[-1]), "lower"] else NA, `95% CI high` = if (!is.null(ci)) ci[paste0("Time:Group", lv[-1]), "upper"] else NA,
                    p = ct[paste0("Time:Group", lv[-1]), "p-value"], check.names = FALSE)
  if (nrow(cmp) > 1) cmp$`p (Holm)` <- stats::p.adjust(cmp$p, "holm")
  # time to endpoint volume
  thr <- o$endpoint %||% 1500
  tte <- do.call(rbind, lapply(split(x, x$ID), function(a) { a <- a[order(a$Time), ]; h <- which(a$Value >= thr)
    data.frame(ID = a$ID[1], Group = as.character(a$Group[1]), time = if (length(h)) a$Time[h[1]] else max(a$Time), event = as.integer(length(h) > 0)) }))
  tte$Group <- factor(tte$Group, levels = lv)
  km <- survival::survfit(survival::Surv(time, event) ~ Group, data = tte)
  lr <- if (sum(tte$event) > 0) survival::survdiff(survival::Surv(time, event) ~ Group, data = tte) else NULL
  med <- summary(km)$table; med <- data.frame(Group = lv, n = med[, "records"], `Reached endpoint` = med[, "events"], `Median days to endpoint` = med[, "median"], check.names = FALSE)
  plr <- if (!is.null(lr)) stats::pchisq(lr$chisq, length(lr$n) - 1, lower.tail = FALSE) else NA
  kmd <- do.call(rbind, lapply(seq_along(lv), function(i) { s <- km[i]; data.frame(Group = lv[i], time = c(0, s$time), surv = c(1, s$surv)) }))
  kmd$Group <- factor(kmd$Group, levels = lv)
  kmp <- ggplot2::ggplot(kmd, ggplot2::aes(time, surv, colour = Group)) + ggplot2::geom_step(linewidth = 1) + ggplot2::scale_colour_manual(values = an_cols(length(lv)), name = NULL) +
    ggplot2::scale_y_continuous(labels = function(v) paste0(100 * v, "%"), limits = c(0, 1)) + ggplot2::labs(x = "Day", y = sprintf("Tumours below %s", thr), caption = sprintf("Event: first day the volume reached %s; censored at the last measurement", thr)) + adv_theme()
  xx <- x; xx$Group <- factor(xx$Group, levels = lv)
  summ <- c(sprintf("Tumour growth inhibition on day %s (vs %s): %s.", tday, ctrl, paste(sprintf("%s %.0f%%", tgi$Group, tgi$`TGI (%)`), collapse = "; ")),
            sprintf("Growth rate (log scale): %s; %s.", paste(sprintf("%s doubling time %.1f days", gr$Group, gr$`Doubling time (days)`), collapse = ", "),
                    paste(sprintf("%s p = %s", cmp$Comparison, adv_p(cmp$p)), collapse = "; ")),
            if (is.finite(plr)) sprintf("Time to reach %s: log-rank p = %s.", thr, adv_p(plr)))
  notes <- c(notes, "TGI (tumour growth inhibition) = 100 \u00d7 (1 \u2212 change in treated mean volume / change in control mean volume) from the first day. It uses group means, so it has no confidence interval; the growth-rate model gives the test.",
             "Animals removed at a humane end point stop contributing; the growth-rate model uses all measurements up to then, and time-to-end-point treats them as events.")
  adv_result("Tumour growth", handoff = an_handoff_time(x, "Tumour volume", "Day"), summary = summ,
    tables = list(`Volume by day` = sm, `Growth inhibition (TGI)` = tgi, `Growth rate` = gr, `Growth rate vs control` = cmp, `Time to end point` = med),
    plots = list(`Growth curves` = an_time_plot(xx, "Tumour volume", "Day", individual = FALSE), `Individual tumours` = an_time_plot(xx, "Tumour volume (log scale)", "Day", log_y = TRUE),
                 `Time to end point` = kmp),
    methods = paste("Tumour volumes were analysed on the log scale with a linear mixed model with day, group and their interaction as fixed effects and a random intercept and slope for each tumour (nlme); the day \u00d7 group terms compare growth rates (Hather et al. 2014).",
                    sprintf("Tumour growth inhibition was calculated on day %s as 100 \u00d7 (1 \u2212 \u0394T/\u0394C) from group mean volumes.", tday),
                    sprintf("Time for each tumour to reach %s was compared with Kaplan-Meier curves and the log-rank test.", thr), adv_software(c("nlme", "survival"))),
    refs = c("hather2014", "tomayko1989", "workman2010", "pinheiro_bates", "kaplan_meier", "mantel", "survival_pkg"), notes = notes)
}

# ---- 3. Glucose / insulin tolerance test ----------------------------------------------------

run_an_gtt <- function(d, roles, o) {
  id <- as.character(d[[roles$id]]); g <- an_group(d[[roles$group]], o$control); t <- adv_num(d[[roles$time]]); y <- adv_num(d[[roles$glucose]])
  an_check_ids(id, g)
  x <- data.frame(ID = id, Group = g, Time = t, Value = y)[is.finite(t) & is.finite(y) & !is.na(g), ]
  unit_col <- if (!is.null(roles$unit) && nzchar(roles$unit %||% "")) as.character(d[[roles$unit]])[is.finite(t) & is.finite(y) & !is.na(g)] else NULL
  itt <- identical(o$test, "itt")
  raw_base <- tapply(seq_len(nrow(x)), x$ID, function(i) x$Value[i][which.min(x$Time[i])])
  if (itt) { base <- tapply(seq_len(nrow(x)), x$ID, function(i) x$Value[i][which.min(x$Time[i])]); x$Value <- as.numeric(100 * x$Value / base[x$ID]) }
  per <- do.call(rbind, lapply(split(seq_len(nrow(x)), x$ID), function(i) { z <- x[i, ]; z <- z[order(z$Time), ]
    tot <- an_auc(z$Time, z$Value); b <- z$Value[1]
    data.frame(ID = z$ID[1], Group = as.character(z$Group[1]), Unit = if (is.null(unit_col)) NA else unit_col[i][1], Baseline = unname(raw_base[z$ID[1]]),
               Total = tot, Incremental = tot - b * diff(range(z$Time)), Peak = max(z$Value)) }))
  kind <- o$auc %||% "total"; per$Value <- if (kind == "incremental") per$Incremental else per$Total
  uv <- an_unit_values(per$Value, per$Group, per$ID, if (is.null(unit_col)) NULL else per$Unit)
  u <- uv$data; u$Group <- factor(u$Group, levels = levels(g))
  cmp <- an_compare(u$Value, u$Group, if (itt) "AUC of % baseline glucose" else sprintf("%s AUC", tools::toTitleCase(kind)))
  bu <- an_unit_values(per$Baseline, per$Group, per$ID, if (is.null(unit_col)) NULL else per$Unit)$data
  bcmp <- an_compare(bu$Value, factor(bu$Group, levels = levels(g)), "Baseline (fasting) glucose")
  xx <- x; xx$Group <- factor(xx$Group, levels = levels(g))
  lab <- if (itt) "Glucose (% of baseline)" else "Blood glucose"
  summ <- c(sprintf("%s: %s.", cmp$overall$Outcome, paste(sprintf("%s mean %.0f", levels(g), tapply(u$Value, u$Group, mean)), collapse = "; ")),
            sprintf("%s: p = %s.", cmp$overall$Test, adv_p(cmp$p)), sprintf("Baseline glucose: p = %s.", adv_p(bcmp$p)))
  notes <- c(uv$notes,
    if (kind == "incremental") "Incremental AUC is the area above each animal's own baseline (it can be negative). It removes differences in fasting glucose but answers a different question from the total AUC; report which one you used and decide before looking at the data."
    else "Total AUC includes the fasting level, so a group with higher fasting glucose has a larger AUC even if the rise is the same. Check the baseline comparison, or use the incremental AUC.",
    "Fasting length, the glucose dose (per body weight or per lean mass) and the route all change the result; report them (Andrikopoulos et al. 2008).")
  adv_result(if (itt) "Insulin tolerance test" else "Glucose tolerance test", handoff = an_handoff_time(x, "Blood glucose", "Time (min)"), summary = summ,
    tables = list(`Per animal` = per[, c("ID", "Group", "Baseline", "Peak", "Total", "Incremental")], `Summary` = an_summary(u$Value, u$Group),
                  `Group comparison` = rbind(cmp$overall, bcmp$overall), Pairwise = cmp$pairwise),
    plots = list(Curves = an_time_plot(xx, lab, sprintf("%s (min)", roles$time)), AUC = an_dot_plot(u, sprintf("%s AUC", tools::toTitleCase(kind)))),
    methods = paste(sprintf("For each animal the area under the %s curve was calculated with the trapezoid rule (%s AUC%s).", if (itt) "glucose (% of baseline)" else "glucose", kind,
                            if (kind == "incremental") ", the area above the animal's own baseline" else ""), an_methods_compare(nlevels(g), if (uv$unit) "cage or litter" else "animal"), adv_software()),
    refs = c("andrikopoulos2008", "lazic2018", "welch", "holm"), notes = notes)
}

# ---- 4. Rotarod --------------------------------------------------------------------------------

run_an_rotarod <- function(d, roles, o) {
  id <- as.character(d[[roles$id]]); g <- an_group(d[[roles$group]], o$control); y <- adv_num(d[[roles$latency]])
  an_check_ids(id, g); cut <- o$cutoff %||% 300; x <- data.frame(ID = id, Group = g, Value = y)[is.finite(y) & !is.na(g), ]
  if (any(x$Value > cut)) stop(sprintf("Some latencies are above the cut-off of %s s; check the cut-off.", cut), call. = FALSE)
  f <- if (identical(o$summary, "max")) max else mean
  per <- stats::aggregate(Value ~ ID + Group, x, f); trials <- stats::aggregate(Value ~ ID, x, length)
  at_cut <- mean(x$Value >= cut)
  uv <- an_unit_values(per$Value, per$Group, per$ID, if (!is.null(roles$unit) && nzchar(roles$unit %||% "")) as.character(d[[roles$unit]])[match(per$ID, id)] else NULL)
  u <- uv$data; u$Group <- factor(u$Group, levels = levels(g)); cmp <- an_compare(u$Value, u$Group, "Latency to fall (s)")
  notes <- c(uv$notes, sprintf("%.0f%% of trials reached the %s s cut-off. Latencies at the cut-off are censored (the true value is larger), so means are underestimated; if many animals reach it, rely on the rank-based p value.", 100 * at_cut, cut),
             sprintf("Each animal's %s of its %s trials was analysed (one value per animal).", if (identical(o$summary, "max")) "best" else "mean", paste(range(trials$Value), collapse = "-")))
  adv_result("Rotarod", handoff = an_handoff_units(u, "Latency to fall (s)"), summary = c(sprintf("Latency to fall: %s.", paste(sprintf("%s %.0f s", levels(g), tapply(u$Value, u$Group, mean)), collapse = "; ")), sprintf("%s: p = %s.", cmp$overall$Test, adv_p(cmp$p))),
    tables = list(Summary = an_summary(u$Value, u$Group), `Group comparison` = cmp$overall, Pairwise = cmp$pairwise),
    plots = list(`Latency to fall` = an_dot_plot(u, "Latency to fall (s)", hline = cut)),
    methods = paste(sprintf("Latency to fall was summarised per animal as the %s of its trials (cut-off %s s).", if (identical(o$summary, "max")) "longest" else "mean", cut), an_methods_compare(nlevels(g)), adv_software()),
    refs = c("deacon2013", "lazic2018", "welch", "holm"), notes = notes)
}

# ---- 5. Morris water maze --------------------------------------------------------------------

run_an_mwm <- function(d, roles, o) {
  id <- as.character(d[[roles$id]]); g <- an_group(d[[roles$group]], o$control); day <- adv_num(d[[roles$day]]); y <- adv_num(d[[roles$latency]])
  an_check_ids(id, g)
  x <- data.frame(ID = id, Group = g, Time = day, Value = y)[is.finite(day) & is.finite(y) & !is.na(g), ]
  per <- stats::aggregate(Value ~ ID + Group + Time, x, mean)
  per$TimeF <- factor(per$Time)
  fit <- nlme::lme(Value ~ Group * TimeF, random = ~ 1 | ID, data = per)
  an <- as.data.frame(stats::anova(fit)); an <- cbind(Term = c(`(Intercept)` = "(Intercept)", Group = "Group", TimeF = "Day", `Group:TimeF` = "Group \u00d7 day")[rownames(an)], an)
  names(an) <- c("Term", "numDF", "denDF", "F", "p"); an <- an[an$Term != "(Intercept)", ]; rownames(an) <- NULL
  tabs <- list(`Acquisition (mixed model)` = an)
  summ <- c(sprintf("Learning over days (day effect): p = %s; groups differ overall: p = %s; groups learn differently (group \u00d7 day): p = %s.",
                    adv_p(an$p[an$Term == "Day"]), adv_p(an$p[an$Term == "Group"]), adv_p(an$p[an$Term == "Group \u00d7 day"])))
  plots <- list(Acquisition = an_time_plot(transform(per, Group = factor(Group, levels = levels(g))), "Escape latency (s)", "Training day"))
  refs <- c("vorhees2006", "pinheiro_bates", "nlme_pkg", "lazic2018")
  if (!is.null(roles$probe) && nzchar(roles$probe %||% "")) {
    pr <- stats::aggregate(Value ~ ID + Group, data.frame(ID = id, Group = g, Value = adv_num(d[[roles$probe]]))[is.finite(adv_num(d[[roles$probe]])), ], mean)
    pr$Group <- factor(pr$Group, levels = levels(g))
    one <- do.call(rbind, lapply(levels(g), function(l) { v <- pr$Value[pr$Group == l]; t <- stats::t.test(v, mu = 25)
      data.frame(Group = l, n = length(v), `Mean % in target` = mean(v), `95% CI low` = t$conf.int[1], `95% CI high` = t$conf.int[2], `p (vs 25% chance)` = t$p.value, check.names = FALSE) }))
    cmpp <- an_compare(pr$Value, pr$Group, "Probe: % time in target quadrant")
    tabs <- c(tabs, list(`Probe vs chance` = one, `Probe: group comparison` = cmpp$overall))
    summ <- c(summ, sprintf("Probe trial, %% time in the target quadrant: %s; group comparison p = %s.", paste(sprintf("%s %.0f%% (p vs 25%% = %s)", one$Group, one$`Mean % in target`, adv_p(one$`p (vs 25% chance)`)), collapse = "; "), adv_p(cmpp$p)))
    plots$Probe <- an_dot_plot(pr, "% time in target quadrant", hline = 25)
  }
  adv_result("Morris water maze", handoff = an_handoff_time(per, "Escape latency (s)", "Day"), summary = summ, tables = tabs, plots = plots,
    methods = paste("Escape latencies were averaged over the trials of each day for each animal and analysed with a linear mixed model with group, day (factor) and their interaction as fixed effects and a random intercept per animal (nlme).",
                    if (!is.null(roles$probe) && nzchar(roles$probe %||% "")) "In the probe trial, the % time in the target quadrant was compared with chance (25%) by one-sample t tests in each group, and between groups with Welch tests." else "", adv_software("nlme")),
    refs = refs, notes = c("Swim speed differences can change latencies without any change in learning; check path length or swim speed too (Vorhees & Williams 2006).",
                           "Latencies at the trial time limit are censored; if many trials time out, interpret the means with care."))
}

# ---- 6. Elevated plus maze and open field ----------------------------------------------------

run_an_maze <- function(d, roles, o) {
  id <- as.character(d[[roles$id]]); g <- an_group(d[[roles$group]], o$control); assay <- o$assay %||% "epm"
  num <- function(r) if (!is.null(roles[[r]]) && nzchar(roles[[r]] %||% "")) adv_num(d[[roles[[r]]]]) else NULL
  ms <- list()
  if (assay == "epm") {
    ot <- num("open_time"); ct <- num("closed_time"); oe <- num("open_entries"); ce <- num("closed_entries")
    if (is.null(ot) || is.null(ct)) stop("For the elevated plus maze choose the open-arm and closed-arm time columns.", call. = FALSE)
    ms$`% time in open arms` <- 100 * ot / (ot + ct)
    if (!is.null(oe) && !is.null(ce)) { ms$`% entries into open arms` <- 100 * oe / (oe + ce); ms$`Total arm entries` <- oe + ce }
    refs <- c("walf_frye2007"); title <- "Elevated plus maze"
    note <- "Total arm entries reflect general activity: a drug that changes activity can change open-arm measures without changing anxiety (Walf & Frye 2007)."
  } else {
    dist <- num("distance"); cen <- num("centre_time"); dur <- num("duration")
    if (is.null(dist)) stop("For the open field choose the distance column.", call. = FALSE)
    ms$`Distance travelled` <- dist
    if (!is.null(cen) && !is.null(dur)) ms$`% time in centre` <- 100 * cen / dur
    refs <- c("seibenhener2015"); title <- "Open field"
    note <- "Centre time is often read as lower anxiety, but it also depends on overall activity; interpret it together with distance (Seibenhener & Wooten 2015)."
  }
  unit <- if (!is.null(roles$unit) && nzchar(roles$unit %||% "")) as.character(d[[roles$unit]]) else NULL
  res <- lapply(names(ms), function(m) { uv <- an_unit_values(ms[[m]], g, id, unit); u <- uv$data; u$Group <- factor(u$Group, levels = levels(g))
    list(u = u, cmp = an_compare(u$Value, u$Group, m), notes = uv$notes) })
  names(res) <- names(ms)
  ov <- do.call(rbind, lapply(res, function(r) r$cmp$overall))
  sm <- do.call(rbind, lapply(names(res), function(m) cbind(Measure = m, an_summary(res[[m]]$u$Value, res[[m]]$u$Group))))
  pw <- do.call(rbind, lapply(names(res), function(m) cbind(Measure = m, res[[m]]$cmp$pairwise)))
  plots <- stats::setNames(lapply(names(res), function(m) an_dot_plot(res[[m]]$u, m)), names(res))
  adv_result(title, handoff = an_handoff_units(res[[1]]$u, names(res)[1]), summary = sprintf("%s: p = %s.", ov$Outcome, adv_p(ov$p)), tables = list(Summary = sm, `Group comparisons` = ov, Pairwise = pw), plots = plots,
    methods = paste(sprintf("%s measures were calculated per animal (%s).", title, paste(names(ms), collapse = ", ")), an_methods_compare(nlevels(g)),
                    if (length(ms) > 1) "Each measure was tested separately; they are related, so they are not independent pieces of evidence." else "", adv_software()),
    refs = c(refs, "lazic2018", "welch", "holm"), notes = c(unique(unlist(lapply(res, `[[`, "notes"))), note))
}

# ---- 7. Zebrafish embryo toxicity (concentration-response) -------------------------------

run_zf_fet <- function(d, roles, o) {
  conc <- adv_num(d[[roles$conc]]); n <- adv_num(d[[roles$n]]); y <- adv_num(d[[roles$affected]])
  ok <- is.finite(conc) & is.finite(n) & is.finite(y) & n > 0
  x <- data.frame(conc = conc[ok], n = n[ok], y = y[ok])
  if (any(x$y > x$n)) stop("The number affected cannot exceed the number exposed.", call. = FALSE)
  ag <- stats::aggregate(cbind(n, y) ~ conc, x, sum); ag$pct <- 100 * ag$y / ag$n
  wil <- t(mapply(function(k, m) { z <- 1.959964; p <- k / m; den <- 1 + z^2 / m; c((p + z^2 / (2 * m) - z * sqrt(p * (1 - p) / m + z^2 / (4 * m^2))) / den,
                                                                                 (p + z^2 / (2 * m) + z * sqrt(p * (1 - p) / m + z^2 / (4 * m^2))) / den) }, ag$y, ag$n))
  ag$lo <- 100 * wil[, 1]; ag$hi <- 100 * wil[, 2]
  ctrl <- ag[ag$conc == 0, ]; tr <- x[x$conc > 0, ]
  if (length(unique(tr$conc)) < 3) stop("At least three concentrations above zero are needed to fit a concentration-response curve.", call. = FALSE)
  link <- if (identical(o$link, "probit")) "probit" else "logit"
  fit <- stats::glm(cbind(y, n - y) ~ log10(conc), family = stats::binomial(link), data = tr)
  disp <- sum(stats::residuals(fit, "pearson")^2) / fit$df.residual
  notes <- character(); fam <- "binomial"
  if (is.finite(disp) && disp > 1.5 && fit$df.residual > 0) {
    fit <- stats::glm(cbind(y, n - y) ~ log10(conc), family = stats::quasibinomial(link), data = tr); fam <- "quasi-binomial"
    notes <- c(notes, sprintf("Replicates varied more than a binomial model expects (dispersion %.1f), so a quasi-binomial model was used and the confidence intervals were widened. Replicate plates are the units of variation.", disp))
  }
  pct <- o$x %||% 50; dp <- MASS::dose.p(fit, p = pct / 100); lx <- as.numeric(dp); se <- as.numeric(attr(dp, "SE"))
  qz <- if (fam == "binomial") stats::qnorm(0.975) else stats::qt(0.975, fit$df.residual)
  lcx <- data.frame(Estimate = sprintf("%s%s", if (identical(o$endpoint_type, "lethal")) "LC" else "EC", pct), Concentration = 10^lx, `95% CI low` = 10^(lx - qz * se), `95% CI high` = 10^(lx + qz * se),
                    Slope = unname(stats::coef(fit)[2]), Model = sprintf("%s (%s link), log10 concentration", fam, link), check.names = FALSE)
  if (nrow(ctrl)) {
    cs <- 100 - ctrl$pct[1]; thr <- o$control_min %||% 90
    notes <- c(notes, sprintf("Control: %.0f%% of %d embryos unaffected. %s", cs, ctrl$n[1],
                              if (cs < thr) sprintf("This is below the %s%% acceptance limit, so the test is not valid under OECD TG 236 (which requires at least 90%% survival in controls).", thr)
                              else sprintf("This meets the %s%% acceptance limit (OECD TG 236 requires at least 90%% control survival).", thr)))
    if (ctrl$y[1] > 0) notes <- c(notes, "The fitted curve does not subtract the background effect seen in controls (no Abbott correction); with control effects above a few percent, report this.")
  }
  if (lx < log10(min(tr$conc)) || lx > log10(max(tr$conc))) notes <- c(notes, sprintf("The %s%% estimate lies outside the tested range: it is an extrapolation.", pct))
  grid <- data.frame(conc = 10^seq(log10(min(tr$conc)), log10(max(tr$conc)), length.out = 200))
  pr <- stats::predict(fit, grid, type = "link", se.fit = TRUE); inv <- stats::family(fit)$linkinv
  grid$fit <- 100 * inv(pr$fit); grid$lo <- 100 * inv(pr$fit - qz * pr$se.fit); grid$hi <- 100 * inv(pr$fit + qz * pr$se.fit)
  pts <- ag[ag$conc > 0, ]
  p <- ggplot2::ggplot() + ggplot2::geom_ribbon(data = grid, ggplot2::aes(conc, ymin = lo, ymax = hi), fill = OKABE_ITO[2], alpha = 0.25) +
    ggplot2::geom_line(data = grid, ggplot2::aes(conc, fit), colour = OKABE_ITO[5], linewidth = 1) +
    ggplot2::geom_pointrange(data = pts, ggplot2::aes(conc, pct, ymin = lo, ymax = hi), colour = "grey20") +
    ggplot2::geom_hline(yintercept = pct, linetype = 2, colour = "grey50") + ggplot2::geom_vline(xintercept = 10^lx, linetype = 3, colour = OKABE_ITO[6]) +
    ggplot2::scale_x_log10() + ggplot2::labs(x = "Concentration (log scale)", y = sprintf("%% %s", o$endpoint %||% "affected"),
      caption = sprintf("Points: %% affected with Wilson 95%% CI; line: fitted curve with 95%% band; dotted line: %s", lcx$Estimate)) + adv_theme()
  names(ag) <- c("Concentration", "Exposed", "Affected", "% affected", "95% CI low", "95% CI high")
  adv_result("Zebrafish embryo toxicity", handoff = list(tbl = list(type = "xy", paired = FALSE, data = stats::setNames(data.frame(x$conc, 100 * x$y / x$n), c("Concentration", "% affected"))), spec = list(graph_type = "dose_curve", x_title = "Concentration", y_title = "% affected")), summary = sprintf("%s = %s (95%% CI %s to %s).", lcx$Estimate, signif(lcx$Concentration, 3), signif(lcx$`95% CI low`, 3), signif(lcx$`95% CI high`, 3)),
    tables = list(`By concentration` = ag, `Concentration-response` = lcx), plots = list(`Concentration-response` = p),
    methods = paste(sprintf("The proportion of embryos with the end point (%s) was modelled against log10 concentration with a %s generalised linear model (%s link); the %s and its 95%% confidence interval were obtained by the delta method on the log scale (MASS::dose.p).",
                            o$endpoint %||% "affected", fam, link, lcx$Estimate), "Concentration-zero controls were used to check test validity, not in the fit.", adv_software("MASS")),
    refs = c("oecd236", "venables2002", "wilson1927"), notes = notes)
}

# ---- 8. Zebrafish rates per replicate (survival, hatching, malformation) --------------------

run_zf_rates <- function(d, roles, o) {
  g <- an_group(d[[roles$group]], o$control); rep <- as.character(d[[roles$replicate]]); n <- adv_num(d[[roles$n]]); y <- adv_num(d[[roles$events]])
  x <- data.frame(Group = g, Replicate = rep, n = n, y = y)[is.finite(n) & is.finite(y) & n > 0 & !is.na(g), ]
  if (any(x$y > x$n)) stop("The number with the outcome cannot exceed the number in the replicate.", call. = FALSE)
  x$Value <- 100 * x$y / x$n
  cmp <- an_compare(x$Value, x$Group, sprintf("%% %s per replicate", o$endpoint %||% "affected"))
  fit <- stats::glm(cbind(y, n - y) ~ Group, family = stats::quasibinomial(), data = x)
  qb <- stats::anova(fit, test = "F"); pqb <- qb$`Pr(>F)`[2]
  pooled <- stats::aggregate(cbind(n, y) ~ Group, x, sum); pooled$`Pooled %` <- 100 * pooled$y / pooled$n
  sm <- an_summary(x$Value, x$Group); sm$`Pooled %` <- pooled$`Pooled %`[match(sm$Group, pooled$Group)]; sm$Embryos <- pooled$n[match(sm$Group, pooled$Group)]
  u <- data.frame(ID = x$Replicate, Group = x$Group, Value = x$Value)
  adv_result(sprintf("Zebrafish %s rate", o$endpoint %||% "outcome"), handoff = an_handoff_units(u, sprintf("%% %s per replicate", o$endpoint %||% "with the outcome")),
    summary = c(sprintf("%% %s (mean of replicates): %s.", o$endpoint %||% "affected", paste(sprintf("%s %.0f%%", sm$Group, sm$Mean), collapse = "; ")),
                sprintf("Replicate-level %s: p = %s; quasi-binomial model: p = %s.", cmp$overall$Test, adv_p(cmp$p), adv_p(pqb))),
    tables = list(Summary = sm, `Group comparison` = rbind(cmp$overall, data.frame(Outcome = "Counts per replicate", Test = "Quasi-binomial GLM (F test)", Statistic = qb$F[2], df = sprintf("%d, %d", qb$Df[2], qb$`Resid. Df`[2]),
                                                                                    p = pqb, `p (rank-based)` = NA, check.names = FALSE)), Pairwise = cmp$pairwise),
    plots = list(`Per replicate` = an_dot_plot(u, sprintf("%% %s", o$endpoint %||% "affected"), hline = NULL)),
    methods = paste(sprintf("The %% of embryos with the outcome (%s) was calculated for each replicate (dish, plate or clutch), the experimental unit.", o$endpoint %||% "affected"), an_methods_compare(nlevels(g), "replicate"),
                    "Counts were also analysed with a quasi-binomial generalised linear model, which allows replicates to vary more than a binomial model expects.", adv_software()),
    refs = c("oecd236", "lazic2018", "welch", "holm", "venables2002"),
    notes = c("Embryos in one dish or from one clutch are not independent. Pooling all embryos and running a chi-square or Fisher test treats them as independent and gives p values that are too small; the replicate is the unit."))
}

# ---- 9. Zebrafish larval locomotion (light-dark test) ---------------------------------------

run_zf_locomotion <- function(d, roles, o) {
  id <- as.character(d[[roles$id]]); g <- an_group(d[[roles$group]], o$control); t <- adv_num(d[[roles$time]]); y <- adv_num(d[[roles$distance]])
  ph <- tolower(trimws(as.character(d[[roles$phase]]))); an_check_ids(id, g)
  x <- data.frame(ID = id, Group = g, Time = t, Value = y, Phase = ifelse(grepl("^d", ph), "Dark", ifelse(grepl("^l", ph), "Light", NA)))[is.finite(t) & is.finite(y) & !is.na(g), ]
  if (any(is.na(x$Phase))) stop("The phase column must say 'light' or 'dark' for every row.", call. = FALSE)
  per <- do.call(rbind, lapply(split(x, x$ID), function(z) { z <- z[order(z$Time), ]
    sw <- which(z$Phase[-1] == "Dark" & z$Phase[-nrow(z)] == "Light")
    data.frame(ID = z$ID[1], Group = as.character(z$Group[1]), Light = mean(z$Value[z$Phase == "Light"]), Dark = mean(z$Value[z$Phase == "Dark"]),
               "Dark \u2212 light" = mean(z$Value[z$Phase == "Dark"]) - mean(z$Value[z$Phase == "Light"]),
               `Response at light-off` = if (length(sw)) mean(z$Value[sw + 1] - z$Value[sw]) else NA, check.names = FALSE) }))
  unit <- if (!is.null(roles$unit) && nzchar(roles$unit %||% "")) as.character(d[[roles$unit]])[match(per$ID, id)] else NULL
  ms <- c("Light", "Dark", "Dark \u2212 light", "Response at light-off")
  res <- lapply(ms, function(m) { uv <- an_unit_values(per[[m]], per$Group, per$ID, unit); u <- uv$data; u$Group <- factor(u$Group, levels = levels(g))
    if (sum(is.finite(u$Value)) < 4) return(NULL); list(u = u, cmp = an_compare(u$Value, u$Group, m), notes = uv$notes) })
  names(res) <- ms; res <- Filter(Negate(is.null), res)
  ov <- do.call(rbind, lapply(res, function(r) r$cmp$overall))
  sm <- stats::aggregate(Value ~ Group + Time + Phase, x, function(v) c(m = mean(v), se = stats::sd(v) / sqrt(length(v))))
  sm <- data.frame(Group = sm$Group, Time = sm$Time, Phase = sm$Phase, m = sm$Value[, "m"], se = sm$Value[, "se"])
  dk <- unique(x[x$Phase == "Dark", "Time"]); step <- if (length(unique(x$Time)) > 1) min(diff(sort(unique(x$Time)))) else 1
  rect <- data.frame(xmin = dk - step / 2, xmax = dk + step / 2)
  p <- ggplot2::ggplot() + ggplot2::geom_rect(data = rect, ggplot2::aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf), fill = "grey85") +
    ggplot2::geom_ribbon(data = sm, ggplot2::aes(Time, ymin = m - se, ymax = m + se, fill = Group), alpha = 0.25) +
    ggplot2::geom_line(data = sm, ggplot2::aes(Time, m, colour = Group), linewidth = 0.9) +
    ggplot2::scale_colour_manual(values = an_cols(nlevels(g)), name = NULL) + ggplot2::scale_fill_manual(values = an_cols(nlevels(g)), name = NULL) +
    ggplot2::labs(x = roles$time, y = "Distance per time bin", caption = "Grey: dark periods; line and band: group mean \u00b1 SEM") + adv_theme()
  adv_result("Zebrafish larval locomotion (light-dark)", handoff = an_handoff_time(x, "Distance per bin", "Time"), summary = sprintf("%s: p = %s.", ov$Outcome, adv_p(ov$p)),
    tables = list(`Per larva` = per, `Group comparisons` = ov, Pairwise = do.call(rbind, lapply(names(res), function(m) cbind(Measure = m, res[[m]]$cmp$pairwise)))),
    plots = list(`Activity over time` = p, "Dark \u2212 light" = if (!is.null(res$"Dark \u2212 light")) an_dot_plot(res$"Dark \u2212 light"$u, "Dark \u2212 light distance per bin", hline = 0)),
    methods = paste("For each larva, the mean distance per time bin was calculated in light and dark periods, with their difference and the change at each light-to-dark switch.", an_methods_compare(nlevels(g), if (is.null(unit)) "larva" else "plate or clutch"),
                    "The four measures are related and were not adjusted for multiplicity.", adv_software()),
    refs = c("macphail2009", "lazic2018", "welch", "holm"),
    notes = c(unique(unlist(lapply(res, `[[`, "notes"))), "Time of day, acclimation time and light intensity change larval activity (MacPhail et al. 2009): keep them constant and balance groups across plates and positions.",
              if (is.null(unit)) "Each larva was treated as independent. If larvae were treated together in one dish, or come from few clutches, choose a plate or clutch column as the unit."))
}

# ---- 10. Zebrafish morphometrics / heart rate per larva ------------------------------------

run_zf_morph <- function(d, roles, o) {
  g <- an_group(d[[roles$group]], o$control); y <- adv_num(d[[roles$value]])
  unit <- if (!is.null(roles$unit) && nzchar(roles$unit %||% "")) as.character(d[[roles$unit]]) else NULL
  idc <- if (!is.null(roles$id) && nzchar(roles$id %||% "")) as.character(d[[roles$id]]) else NULL
  if (!is.null(idc)) {
    z <- data.frame(ID = idc, Group = as.character(g), Unit = if (is.null(unit)) "" else unit, Value = y, stringsAsFactors = FALSE)
    z <- z[is.finite(z$Value) & !is.na(z$Group), ]
    a <- stats::aggregate(Value ~ ID + Group + Unit, z, mean)
    uv <- an_unit_values(a$Value, a$Group, a$ID, if (is.null(unit)) NULL else a$Unit)
  } else uv <- an_unit_values(y, g, NULL, unit)
  u <- uv$data; u$Group <- factor(u$Group, levels = levels(g)); m <- o$measure %||% "Measurement"
  cmp <- an_compare(u$Value, u$Group, m)
  notes <- c(uv$notes, if (is.null(unit)) "Each larva was treated as independent. Larvae from one clutch share parents and conditions; with a clutch column the clutch means are analysed, which is safer when clutches differ.")
  if (!is.null(idc)) notes <- c(notes, "Repeated readings of the same larva were averaged first.")
  adv_result(sprintf("Zebrafish: %s", m), handoff = an_handoff_units(u, o$measure %||% "Value"), summary = c(sprintf("%s: %s.", m, paste(sprintf("%s %.3g", levels(g), tapply(u$Value, u$Group, mean)), collapse = "; ")), sprintf("%s: p = %s.", cmp$overall$Test, adv_p(cmp$p))),
    tables = list(Summary = an_summary(u$Value, u$Group), `Group comparison` = cmp$overall, Pairwise = cmp$pairwise), plots = list(Values = an_dot_plot(u, m)),
    methods = paste(sprintf("%s was compared between groups.", m), an_methods_compare(nlevels(g), if (uv$unit) "clutch" else "larva"), adv_software()),
    refs = c("lazic2018", "welch", "holm"), notes = notes)
}

# ---- 11. ARRIVE 2.0 Essential 10 ------------------------------------------------------------

ARRIVE_E10 <- list(
  design = list(item = "1. Study design", ask = "Groups compared, including controls, and the experimental unit (animal, cage, litter, clutch)"),
  n = list(item = "2. Sample size", ask = "Number of experimental units per group and in total, and how the sample size was decided"),
  incl = list(item = "3. Inclusion and exclusion criteria", ask = "Criteria set in advance; animals or data excluded, with reasons, and n analysed per group"),
  random = list(item = "4. Randomisation", ask = "Whether and how animals were allocated at random, and how confounders (cage position, order) were minimised"),
  blind = list(item = "5. Blinding", ask = "Who knew the group allocation at each stage (allocation, conduct, outcome assessment, analysis)"),
  outcome = list(item = "6. Outcome measures", ask = "Each outcome measure defined; the primary outcome named for hypothesis-testing studies"),
  stats = list(item = "7. Statistical methods", ask = "Methods and software for each analysis, and how assumptions were checked"),
  animals = list(item = "8. Experimental animals", ask = "Species, strain, sex, age or developmental stage, weight, and source"),
  procedures = list(item = "9. Experimental procedures", ask = "What was done, how, when, where and why, for each group"),
  results = list(item = "10. Results", ask = "For each analysis: summary statistics with a measure of variability, and the effect size with a confidence interval"))

run_an_arrive <- function(d, roles, o) {
  txt <- vapply(names(ARRIVE_E10), function(k) trimws(o[[k]] %||% ""), "")
  tab <- data.frame(Item = vapply(ARRIVE_E10, `[[`, "", "item"), `What to report` = vapply(ARRIVE_E10, `[[`, "", "ask"),
                    Status = ifelse(nzchar(txt), "Given", "Missing"), `Your text` = txt, check.names = FALSE)
  miss <- tab$Item[!nzchar(txt)]
  para <- paste(txt[nzchar(txt)], collapse = " ")
  adv_result("ARRIVE 2.0: the Essential 10", summary = c(sprintf("%d of 10 essential items filled in.", sum(nzchar(txt))), if (length(miss)) sprintf("Still missing: %s.", paste(sub("^[0-9]+\\. ", "", miss), collapse = "; "))),
    tables = list(`Essential 10 checklist` = tab), methods = if (nzchar(para)) para else "Fill in the items on the left; their text is collected here as a draft methods paragraph.",
    refs = c("arrive2020", "festing2002", "lazic2018"),
    notes = c("The ARRIVE Essential 10 are the minimum for a reader to judge the reliability of an animal study; the Recommended Set adds further items (Percie du Sert et al. 2020).",
              "Item 2: the guided planner under Modules > Sample size & power writes a sample size justification you can paste here."))
}

# ---- example data (simulated, for teaching) --------------------------------------------------

an_example <- function(id) learn_with_seed(2026, switch(id,
  bodyweight = { out <- list(); eff <- c(Vehicle = 0.5, `Drug 10 mg/kg` = -0.6, `Drug 30 mg/kg` = -2.2)
    for (gi in names(eff)) for (m in 1:8) { b <- stats::rnorm(1, 24, 1.5); slope <- eff[[gi]] + stats::rnorm(1, 0, 0.5)
      for (dd in seq(0, 14, 2)) out[[length(out) + 1]] <- data.frame(Mouse = sprintf("%s%d", LETTERS[match(gi, names(eff))], m), Group = gi, Day = dd,
        `Weight (g)` = round(b * (1 + (slope * dd / 2 + stats::rnorm(1, 0, 0.8)) / 100), 2), check.names = FALSE) }
    do.call(rbind, out) },
  tumour = { out <- list(); gr <- c(Vehicle = 0.21, `Drug A` = 0.14, `Drug A + B` = 0.08)
    for (gi in names(gr)) for (m in 1:10) { v0 <- stats::rlnorm(1, log(110), 0.2); r <- gr[[gi]] * exp(stats::rnorm(1, 0, 0.15))
      for (dd in seq(0, 21, 3)) { v <- v0 * exp(r * dd) * exp(stats::rnorm(1, 0, 0.08)); if (v > 1800) break
        w <- (2 * v / 1.3)^(1 / 3); out[[length(out) + 1]] <- data.frame(Mouse = sprintf("%s%02d", LETTERS[match(gi, names(gr))], m), Group = gi, Day = dd,
          `Length (mm)` = round(1.3 * w, 1), `Width (mm)` = round(w, 1), check.names = FALSE) } }
    do.call(rbind, out) },
  gtt = { out <- list(); tm <- c(0, 15, 30, 60, 90, 120)
    for (gi in c("Chow", "High-fat diet", "HFD + drug")) for (m in 1:8) { base <- stats::rnorm(1, c(Chow = 7.5, `High-fat diet` = 9, `HFD + drug` = 8.2)[[gi]], 0.7)
      pk <- stats::rnorm(1, c(Chow = 9, `High-fat diet` = 15, `HFD + drug` = 11.5)[[gi]], 1.5); cage <- sprintf("%s-C%d", substr(gi, 1, 3), (m - 1) %/% 4 + 1)
      for (t in tm) out[[length(out) + 1]] <- data.frame(Mouse = sprintf("%s-%d", substr(gi, 1, 3), m), Cage = cage, Group = gi, `Time (min)` = t,
        `Glucose (mmol/L)` = round(base + pk * (t / 20) * exp(1 - t / 20) * (1 + 0.15 * (t / 120)) + stats::rnorm(1, 0, 0.6), 1), check.names = FALSE) }
    do.call(rbind, out) },
  rotarod = { out <- list(); mu <- c(`Wild type` = 190, `Mutant` = 110, `Mutant + treatment` = 150)
    for (gi in names(mu)) for (m in 1:10) { a <- stats::rnorm(1, mu[[gi]], 45); for (tr in 1:3) out[[length(out) + 1]] <- data.frame(Mouse = sprintf("%s%02d", LETTERS[match(gi, names(mu))], m), Group = gi, Trial = tr,
      `Latency (s)` = round(min(300, max(5, a + 15 * (tr - 2) + stats::rnorm(1, 0, 25)))), check.names = FALSE) }
    do.call(rbind, out) },
  mwm = { out <- list()
    for (gi in c("Wild type", "Transgenic")) for (m in 1:10) { k <- if (gi == "Wild type") 0.35 else 0.18; a <- stats::rnorm(1, 0, 0.15)
      pr <- stats::rnorm(1, if (gi == "Wild type") 42 else 29, 8)
      for (dd in 1:5) for (tr in 1:4) out[[length(out) + 1]] <- data.frame(Mouse = sprintf("%s-%02d", substr(gi, 1, 2), m), Group = gi, Day = dd, Trial = tr,
        `Escape latency (s)` = round(min(60, 60 * exp(-(k + a) * (dd - 1)) * exp(stats::rnorm(1, 0, 0.25)) + 4), 1), `Probe % target` = round(pr, 1), check.names = FALSE) }
    do.call(rbind, out) },
  epm = { out <- list(); mu <- c(Vehicle = 0.22, Diazepam = 0.38, `Stress + vehicle` = 0.12)
    for (gi in names(mu)) for (m in 1:10) { po <- min(0.8, max(0.02, stats::rnorm(1, mu[[gi]], 0.07))); tot <- 280; ent <- round(stats::rnorm(1, 20, 4))
      out[[length(out) + 1]] <- data.frame(Mouse = sprintf("%s%02d", LETTERS[match(gi, names(mu))], m), Group = gi, `Open time (s)` = round(tot * po), `Closed time (s)` = round(tot * (1 - po)),
        `Open entries` = round(ent * (po + 0.1)), `Closed entries` = round(ent * (1 - po)), check.names = FALSE) }
    do.call(rbind, out) },
  fet = { conc <- c(0, 0.5, 1, 2, 4, 8, 16); out <- list(); lc <- 3.2
    for (cc in conc) for (r in 1:3) { p <- if (cc == 0) 0.03 else stats::plogis(2.8 * (log10(cc) - log10(lc)) + stats::rnorm(1, 0, 0.25))
      out[[length(out) + 1]] <- data.frame(`Concentration (mg/L)` = cc, Plate = sprintf("P%d", r), Exposed = 20L, Dead = stats::rbinom(1, 20, p), check.names = FALSE) }
    do.call(rbind, out) },
  rates = { out <- list(); pr <- c(Control = 0.05, `Morpholino` = 0.32, `Morpholino + mRNA rescue` = 0.14)
    for (gi in names(pr)) for (cl in 1:5) { n <- sample(25:40, 1); p <- stats::plogis(stats::qlogis(pr[[gi]]) + stats::rnorm(1, 0, 0.35))
      out[[length(out) + 1]] <- data.frame(Group = gi, Clutch = sprintf("Clutch %d", cl), Embryos = n, Malformed = stats::rbinom(1, n, p), check.names = FALSE) }
    do.call(rbind, out) },
  locomotion = { out <- list(); eff <- c(Control = 1, "Drug 1 \u00b5M" = 0.75, "Drug 10 \u00b5M" = 0.45)
    for (gi in names(eff)) for (l in 1:16) { lv <- stats::rlnorm(1, 0, 0.25); plate <- sprintf("Plate %d", (l - 1) %/% 8 + 1)
      for (t in 1:40) { dark <- ((t - 1) %/% 10) %% 2 == 1; first <- dark && ((t - 1) %% 10) == 0
        base <- if (dark) 30 * eff[[gi]] else 10; if (first) base <- base * 1.8
        out[[length(out) + 1]] <- data.frame(Larva = sprintf("%s%02d", LETTERS[match(gi, names(eff))], l), Plate = sprintf("%s-%s", LETTERS[match(gi, names(eff))], plate), Group = gi, `Time (min)` = t, Phase = if (dark) "dark" else "light",
          `Distance (mm)` = round(max(0, base * lv * exp(stats::rnorm(1, 0, 0.3))), 1), check.names = FALSE) } }
    do.call(rbind, out) },
  morph = { out <- list(); mu <- c(Control = 150, "Drug 1 \u00b5M" = 138, "Drug 10 \u00b5M" = 122)
    for (gi in names(mu)) for (cl in 1:4) { ce <- stats::rnorm(1, 0, 6); for (l in 1:6) { lv <- mu[[gi]] + ce + stats::rnorm(1, 0, 9)
      for (r in 1:2) out[[length(out) + 1]] <- data.frame(Larva = sprintf("%s-C%d-%d", LETTERS[match(gi, names(mu))], cl, l), Clutch = sprintf("%s-C%d", LETTERS[match(gi, names(mu))], cl), Group = gi,
        `Heart rate (bpm)` = round(lv + stats::rnorm(1, 0, 3)), check.names = FALSE) } }
    do.call(rbind, out) },
  stop("Unknown animal example: ", id, call. = FALSE)))

# ---- hand-off to the Graph editor ("Edit in Graph editor") ------------------------------------
# The values each analysis actually used, as a Plotwise table: repeated values per animal over time
# as a grouped table (one line per animal + group means), one value per unit as a column table.
an_handoff_time <- function(x, y_label, x_label = "Time") {
  x <- x[is.finite(x$Time) & is.finite(x$Value), , drop = FALSE]
  # the Graph editor's grouped tables need 2+ values in every group x time cell; time points where a
  # group has fewer animals left (e.g. after a tumour end point) are left out of the editor copy only
  tab <- table(x$Time, droplevels(as.factor(x$Group))); keep <- rownames(tab)[apply(tab, 1, min) >= 2]
  x <- x[as.character(x$Time) %in% keep, , drop = FALSE]
  if (!nrow(x)) return(NULL)
  dd <- data.frame(Time = as.character(x$Time), Group = as.character(x$Group), Value = x$Value, Subject = as.character(x$ID), stringsAsFactors = FALSE)
  names(dd)[1] <- x_label
  list(tbl = list(type = "grouped", paired = FALSE, data = dd),
       spec = list(graph_type = "rm_spaghetti", rm_numeric_x = TRUE, x_title = x_label, y_title = y_label))
}
an_handoff_units <- function(u, y_label) {
  u <- u[is.finite(u$Value) & !is.na(u$Group), , drop = FALSE]
  if (!nrow(u)) return(NULL)
  lv <- if (is.factor(u$Group)) levels(droplevels(u$Group)) else unique(as.character(u$Group))
  cols <- lapply(lv, function(l) u$Value[as.character(u$Group) == l]); mx <- max(lengths(cols))
  wide <- as.data.frame(stats::setNames(lapply(cols, function(v) c(v, rep(NA_real_, mx - length(v)))), lv), check.names = FALSE)
  list(tbl = list(type = "column", paired = FALSE, data = wide), spec = list(graph_type = "dot", y_title = y_label))
}

an_ctrl_opt <- function() opt_text("control", "Control group (reference; blank = first group)", "", help = "Other groups are compared with this group.")

# ---- registration -----------------------------------------------------------------------------

adv_register("an_bodyweight", "Body weight over time", "mouse",
  roles = list(role("id", "Animal ID"), role("group", "Group", "cat"), role("time", "Time (day)", "num"), role("weight", "Body weight", "num")),
  options = list(opt_select("analysis", "Analysis", c("Mixed model over time" = "mixed", "Average change per animal (AUC)" = "auc")),
                 opt_num("endpoint", "Weight-loss humane end point (%)", 20, 1, 50, 1), an_ctrl_opt()),
  run = run_an_bodyweight, refs = c("workman2010", "pinheiro_bates"),
  example = function() list(data = an_example("bodyweight"), roles = list(id = "Mouse", group = "Group", time = "Day", weight = "Weight (g)"), opts = list(control = "Vehicle")),
  help = "% change from baseline per animal, a mixed model for group \u00d7 time (or the average change per animal), and a list of animals that reached the weight-loss end point.", icon = "weight-scale")
adv_register("an_tumour", "Tumour growth (xenograft / syngeneic)", "mouse",
  roles = list(role("id", "Animal or tumour ID"), role("group", "Group", "cat"), role("day", "Day", "num"),
               role("volume", "Tumour volume (if already calculated)", "num", required = FALSE),
               role("length", "Length (longer side), if no volume", "num", required = FALSE), role("width", "Width (shorter side), if no volume", "num", required = FALSE)),
  options = list(opt_num("endpoint", "End-point volume", 1500, 1), opt_num("tgi_day", "Day for TGI (blank = last day with all groups)", NA), an_ctrl_opt()),
  run = run_an_tumour, refs = c("hather2014", "tomayko1989", "workman2010"),
  example = function() list(data = an_example("tumour"), roles = list(id = "Mouse", group = "Group", day = "Day", length = "Length (mm)", width = "Width (mm)"), opts = list(control = "Vehicle")),
  help = "Volume from calliper L \u00d7 W\u00b2 / 2, growth curves, tumour growth inhibition (TGI), growth rate and doubling time from a mixed model on log volume, and time to the end-point volume.", icon = "disease")
adv_register("an_gtt", "Glucose / insulin tolerance test (GTT, ITT)", "mouse",
  roles = list(role("id", "Animal ID"), role("group", "Group", "cat"), role("time", "Time (min)", "num"), role("glucose", "Blood glucose", "num"),
               role("unit", "Cage or litter (only if the treatment was given per cage)", "cat", required = FALSE)),
  options = list(opt_select("test", "Test", c("Glucose tolerance (GTT)" = "gtt", "Insulin tolerance (ITT; % of baseline)" = "itt")),
                 opt_select("auc", "Area under the curve", c("Total AUC" = "total", "Incremental AUC (above baseline)" = "incremental")), an_ctrl_opt()),
  run = run_an_gtt, refs = c("andrikopoulos2008"),
  example = function() list(data = an_example("gtt"), roles = list(id = "Mouse", group = "Group", time = "Time (min)", glucose = "Glucose (mmol/L)"), opts = list(control = "Chow")),
  help = "AUC per animal (total or incremental), baseline glucose, curves with mean \u00b1 SEM, and group comparisons with the animal (or cage) as the unit.", icon = "droplet")
adv_register("an_rotarod", "Rotarod (motor coordination)", "mouse",
  roles = list(role("id", "Animal ID"), role("group", "Group", "cat"), role("latency", "Latency to fall (s)", "num"), role("unit", "Cage or litter (only if treated per cage)", "cat", required = FALSE)),
  options = list(opt_num("cutoff", "Trial cut-off (s)", 300, 1), opt_select("summary", "Per animal", c("Mean of trials" = "mean", "Best trial" = "max")), an_ctrl_opt()),
  run = run_an_rotarod, refs = c("deacon2013"),
  example = function() list(data = an_example("rotarod"), roles = list(id = "Mouse", group = "Group", latency = "Latency (s)"), opts = list(control = "Wild type")),
  help = "One value per animal (mean or best of the trials), the share of trials at the cut-off, and group comparisons.", icon = "rotate")
adv_register("an_mwm", "Morris water maze", "mouse",
  roles = list(role("id", "Animal ID"), role("group", "Group", "cat"), role("day", "Training day", "num"), role("latency", "Escape latency (s)", "num"),
               role("probe", "Probe trial: % time in target quadrant (optional)", "num", required = FALSE)),
  options = list(an_ctrl_opt()), run = run_an_mwm, refs = c("vorhees2006"),
  example = function() list(data = an_example("mwm"), roles = list(id = "Mouse", group = "Group", day = "Day", latency = "Escape latency (s)", probe = "Probe % target"), opts = list(control = "Wild type")),
  help = "Acquisition: daily mean latency per animal in a mixed model (group \u00d7 day). Probe: % time in the target quadrant vs chance (25%) and between groups.", icon = "water")
adv_register("an_maze", "Elevated plus maze / open field", "mouse",
  roles = list(role("id", "Animal ID"), role("group", "Group", "cat"),
               role("open_time", "EPM: time in open arms", "num", required = FALSE), role("closed_time", "EPM: time in closed arms", "num", required = FALSE),
               role("open_entries", "EPM: open-arm entries", "num", required = FALSE), role("closed_entries", "EPM: closed-arm entries", "num", required = FALSE),
               role("distance", "Open field: distance", "num", required = FALSE), role("centre_time", "Open field: time in centre", "num", required = FALSE),
               role("duration", "Open field: test duration", "num", required = FALSE), role("unit", "Cage or litter (only if treated per cage)", "cat", required = FALSE)),
  options = list(opt_select("assay", "Assay", c("Elevated plus maze" = "epm", "Open field" = "openfield")), an_ctrl_opt()),
  run = run_an_maze, refs = c("walf_frye2007", "seibenhener2015"),
  example = function() list(data = an_example("epm"), roles = list(id = "Mouse", group = "Group", open_time = "Open time (s)", closed_time = "Closed time (s)", open_entries = "Open entries", closed_entries = "Closed entries"),
                            opts = list(assay = "epm", control = "Vehicle")),
  help = "EPM: % open-arm time and entries, total entries (activity). Open field: distance and % time in the centre. One value per animal.", icon = "arrows-up-down-left-right")
adv_register("zf_fet", "Embryo toxicity: LC50 / EC50 (FET)", "zebrafish",
  roles = list(role("conc", "Concentration", "num"), role("n", "Embryos exposed", "num"), role("affected", "Embryos dead or affected", "num"), role("replicate", "Plate / replicate (optional)", "cat", required = FALSE)),
  options = list(opt_num("x", "Effect level (%)", 50, 1, 99, 1), opt_select("endpoint_type", "End point", c("Lethal (LC)" = "lethal", "Sublethal effect (EC)" = "effect")),
                 opt_text("endpoint", "End point name", "mortality at 96 hpf"), opt_select("link", "Model", c("Logit" = "logit", "Probit" = "probit")),
                 opt_num("control_min", "Minimum control survival for validity (%)", 90, 50, 100, 1)),
  run = run_zf_fet, refs = c("oecd236", "venables2002"),
  example = function() list(data = an_example("fet"), roles = list(conc = "Concentration (mg/L)", n = "Exposed", affected = "Dead", replicate = "Plate"), opts = list(endpoint = "mortality at 96 hpf")),
  help = "Concentration-response curve on log concentration (binomial or quasi-binomial GLM), LCx / ECx with 95% CI, and the control validity check of OECD TG 236.", icon = "skull-crossbones")
adv_register("zf_rates", "Survival, hatching or malformation rate", "zebrafish",
  roles = list(role("group", "Group", "cat"), role("replicate", "Replicate (dish, plate or clutch)", "cat"), role("n", "Embryos in the replicate", "num"), role("events", "Embryos with the outcome", "num")),
  options = list(opt_text("endpoint", "Outcome name", "malformed"), an_ctrl_opt()),
  run = run_zf_rates, refs = c("oecd236", "lazic2018"),
  example = function() list(data = an_example("rates"), roles = list(group = "Group", replicate = "Clutch", n = "Embryos", events = "Malformed"), opts = list(endpoint = "malformed", control = "Control")),
  help = "% with the outcome per replicate (the unit), compared between groups, plus a quasi-binomial model of the counts. Avoids pooling embryos as if independent.", icon = "egg")
adv_register("zf_locomotion", "Larval locomotion (light-dark test)", "zebrafish",
  roles = list(role("id", "Larva ID"), role("group", "Group", "cat"), role("time", "Time bin", "num"), role("phase", "Phase (light / dark)", "cat"), role("distance", "Distance per bin", "num"),
               role("unit", "Plate or clutch (if it is the unit)", "cat", required = FALSE)),
  options = list(an_ctrl_opt()), run = run_zf_locomotion, refs = c("macphail2009"),
  example = function() list(data = an_example("locomotion"), roles = list(id = "Larva", group = "Group", time = "Time (min)", phase = "Phase", distance = "Distance (mm)"), opts = list(control = "Control")),
  help = "Mean activity in light and dark per larva, the dark \u2212 light difference and the response at light-off; activity trace with dark periods shaded.", icon = "circle-half-stroke")
adv_register("zf_morph", "Heart rate, body length or other per-larva measure", "zebrafish",
  roles = list(role("group", "Group", "cat"), role("value", "Measurement", "num"), role("id", "Larva ID (if measured more than once)", "any", required = FALSE),
               role("unit", "Clutch or dish (recommended)", "cat", required = FALSE)),
  options = list(opt_text("measure", "Measurement name", "Heart rate (bpm)"), an_ctrl_opt()), run = run_zf_morph, refs = c("lazic2018"),
  example = function() list(data = an_example("morph"), roles = list(group = "Group", value = "Heart rate (bpm)", id = "Larva", unit = "Clutch"), opts = list(measure = "Heart rate (bpm)", control = "Control")),
  help = "Repeated readings averaged per larva, larvae averaged per clutch (when given), then groups compared.", icon = "heart-pulse")
adv_register("an_arrive", "ARRIVE 2.0 Essential 10 checklist", "arrive",
  options = lapply(names(ARRIVE_E10), function(k) opt_text(k, ARRIVE_E10[[k]]$item, "", help = ARRIVE_E10[[k]]$ask)),
  run = run_an_arrive, refs = c("arrive2020"), needs_data = FALSE,
  help = "Fill in each of the ten essential items; Plotwise shows which are missing and collects the text into a draft methods paragraph.", icon = "clipboard-check")

# Every reference key the animal module can cite (for docs/REFERENCES.md)
ANIMAL_REFS_ALL <- c("arrive2020", "festing2002", "lazic2018", "workman2010", "tomayko1989", "hather2014", "andrikopoulos2008", "deacon2013", "vorhees2006",
                     "walf_frye2007", "seibenhener2015", "oecd236", "macphail2009", "pinheiro_bates", "nlme_pkg", "kaplan_meier", "mantel", "survival_pkg",
                     "venables2002", "wilson1927", "welch", "holm")
