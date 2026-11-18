# Survival analysis (Survival table) -------------------------------------------------

surv_fit <- function(l, reverse = FALSE) {
  ev <- if (reverse) 1 - l$event else l$event
  d <- data.frame(time = l$time, ev = ev, group = l$group)
  if (nlevels(l$group) > 1) survival::survfit(survival::Surv(time, ev) ~ group, data = d)
  else survival::survfit(survival::Surv(time, ev) ~ 1, data = d)
}

#' Median (95% CI) table from a survfit, one row per group
surv_medians <- function(fit, l, label = "Median survival") {
  tab <- summary(fit)$table
  if (is.null(dim(tab))) tab <- t(as.matrix(tab))
  out <- data.frame(Group = levels(l$group), n = tab[, "records"], Events = tab[, "events"],
                    Censored = tab[, "records"] - tab[, "events"], m = tab[, "median"],
                    lo = tab[, "0.95LCL"], hi = tab[, "0.95UCL"], check.names = FALSE, row.names = NULL)
  names(out)[5:7] <- c(label, "CI lower", "CI upper")
  out
}

fmt_median <- function(m, lo, hi, unit) {
  if (is.na(m)) return("not reached (more than half had no event)")
  sprintf("%s %s (95%% CI %s to %s)", fmt_num(m), unit, fmt_num(lo), if (is.na(hi)) "not reached" else fmt_num(hi))
}

survival_checks <- function(tbl) {
  l <- survival_long(tbl)
  ev <- tapply(l$event, l$group, sum)
  cens <- 100 * mean(l$event == 0)
  checks <- check_row("Events per group", paste(sprintf("%s: %d", names(ev), ev), collapse = ", "),
                      if (min(ev) >= 5) "ok" else "warn",
                      if (min(ev) >= 5) "Enough events to estimate the curves."
                      else "Few events: curves and medians will be very uncertain.")
  checks <- rbind(checks, check_row("Censoring", sprintf("%.0f%% of subjects censored", cens),
                                    if (cens < 70) "ok" else "warn",
                                    "Censored = event not seen (still alive, withdrew or lost to follow-up). Kaplan-Meier assumes censoring is unrelated to outcome."))
  ph_ok <- TRUE
  if (nlevels(l$group) > 1 && sum(l$event) >= 6) {
    cx <- tryCatch(survival::coxph(survival::Surv(time, event) ~ group, data = l), error = function(e) NULL)
    zp <- tryCatch(survival::cox.zph(cx)$table["GLOBAL", "p"], error = function(e) NA)
    if (!is.na(zp)) {
      ph_ok <- zp > 0.05
      checks <- rbind(checks, check_row("Proportional hazards", sprintf("Schoenfeld test p = %s", fmt_p(zp)),
                                        if (ph_ok) "ok" else "warn",
                                        if (ph_ok) "The hazard ratio looks constant over time, so the log-rank test and hazard ratio are appropriate."
                                        else "Hazards are not proportional (curves may cross). The log-rank test loses power and the hazard ratio is an average over time."))
    }
  }
  list(checks = checks, ph_ok = ph_ok, groups = nlevels(l$group))
}

run_survival <- function(tbl, test, alpha) {
  l <- survival_long(tbl)
  unit <- tolower(attr(l, "time_name") %||% "time units")
  k <- nlevels(l$group)

  if (test == "reverse_km") {
    fit <- surv_fit(l, reverse = TRUE)
    med <- surv_medians(fit, l, "Median follow-up")
    med$Events <- NULL; med$Censored <- NULL
    med$`Events (in data)` <- as.vector(tapply(l$event, l$group, sum))
    all_fit <- survival::survfit(survival::Surv(time, 1 - event) ~ 1, data = l)
    at <- summary(all_fit)$table
    s <- c(sprintf("Median follow-up (reverse Kaplan-Meier, all subjects): %s.", fmt_median(at["median"], at["0.95LCL"], at["0.95UCL"], unit)),
           if (k > 1) paste(sprintf("%s: %s.", med$Group, mapply(fmt_median, med$`Median follow-up`, med$`CI lower`, med$`CI upper`, unit)), collapse = " "),
           "Reverse Kaplan-Meier swaps events and censoring: it estimates how long subjects or samples would have been followed had nobody had the event. It is the recommended way to report follow-up, because the simple median of observed times is shortened by early events.",
           sprintf("For comparison, the simple median of observed times is %s %s.", fmt_num(stats::median(l$time)), unit))
    rep <- sprintf("Median follow-up, estimated by the reverse Kaplan-Meier method, was %s.",
                   fmt_median(at["median"], at["0.95LCL"], at["0.95UCL"], unit))
    return(new_result(test, main = med, summary = s, report = rep))
  }

  fit <- surv_fit(l)
  med <- surv_medians(fit, l)
  s <- sprintf("%s: median survival %s; %d of %d had the event.", med$Group,
               mapply(fmt_median, med$`Median survival`, med$`CI lower`, med$`CI upper`, unit), med$Events, med$n)
  rep_med <- paste(sprintf("%s %s", med$Group, ifelse(is.na(med$`Median survival`), "not reached",
                                                      sprintf("%s %s (95%% CI %s–%s)", fmt_num(med$`Median survival`), unit,
                                                              fmt_num(med$`CI lower`), ifelse(is.na(med$`CI upper`), "NR", fmt_num(med$`CI upper`))))),
                   collapse = ", ")
  if (k < 2) {
    return(new_result(test, main = med, summary = c(s, "Only one group: the Kaplan-Meier curve describes survival, but there is nothing to compare."),
                      report = sprintf("Median survival was %s.", rep_med), extra = list(fit = fit)))
  }
  rho <- if (test == "km_gehan") 1 else 0
  sd <- survival::survdiff(survival::Surv(time, event) ~ group, data = l, rho = rho)
  df <- k - 1; p <- stats::pchisq(sd$chisq, df, lower.tail = FALSE)
  tname <- if (rho == 1) "Gehan-Breslow-Wilcoxon" else "Log-rank (Mantel-Cox)"
  main <- data.frame(Test = tname, `Chi-square` = sd$chisq, df = df, `p value` = p, check.names = FALSE)

  cx <- survival::coxph(survival::Surv(time, event) ~ group, data = l)
  cs <- summary(cx)
  hr <- data.frame(Comparison = sprintf("%s vs %s", levels(l$group)[-1], levels(l$group)[1]),
                   `Hazard ratio` = cs$conf.int[, "exp(coef)"], `CI lower` = cs$conf.int[, "lower .95"],
                   `CI upper` = cs$conf.int[, "upper .95"], `p value` = cs$coefficients[, "Pr(>|z|)"],
                   check.names = FALSE, row.names = NULL)
  hr_txt <- vapply(seq_len(nrow(hr)), function(i) {
    h <- hr$`Hazard ratio`[i]
    sprintf("Hazard ratio %s = %.2f (95%% CI %.2f to %.2f): at any point in time, the risk of the event was %s.",
            hr$Comparison[i], h, hr$`CI lower`[i], hr$`CI upper`[i],
            if (h < 1) sprintf("%.0f%% lower", 100 * (1 - h)) else sprintf("%.2f times as high", h))
  }, "")

  post <- NULL
  if (k > 2) {
    prs <- utils::combn(levels(l$group), 2)
    pv <- apply(prs, 2, function(g) {
      d <- l[l$group %in% g, ]; d$group <- droplevels(d$group)
      x <- survival::survdiff(survival::Surv(time, event) ~ group, data = d, rho = rho)
      stats::pchisq(x$chisq, 1, lower.tail = FALSE)
    })
    post <- data.frame(group1 = prs[1, ], group2 = prs[2, ], `p (unadjusted)` = pv,
                       p_adj = stats::p.adjust(pv, "holm"), check.names = FALSE)
    post$Significant <- ifelse(post$p_adj < alpha, "Yes", "No"); post$Summary <- p_stars(post$p_adj)
  }
  chk <- survival_checks(tbl)
  s <- c(s, sprintf("%s test: χ²(%d) = %.2f, %s. %s", tname, df, sd$chisq, p_phrase(p),
                    if (p < alpha) "The survival curves differ significantly." else "No significant difference between the survival curves."),
         hr_txt,
         if (rho == 1) "The Gehan-Breslow-Wilcoxon test gives more weight to early events, which suits curves that separate early or cross." else NULL,
         if (!chk$ph_ok) "Caution: hazards were not proportional, so the hazard ratio is an average over time and the curves may cross." else NULL,
         if (p >= alpha) ns_caution else NULL)
  rep <- sprintf("Median survival was %s. Survival differed %s between groups (%s test, χ²(%d) = %.2f, %s)%s.",
                 rep_med, if (p < alpha) "significantly" else "not significantly", if (rho == 1) "Gehan-Breslow-Wilcoxon" else "log-rank", df, sd$chisq,
                 p_phrase(p), if (k == 2) sprintf("; hazard ratio %.2f (95%% CI %.2f–%.2f)", hr$`Hazard ratio`[1], hr$`CI lower`[1], hr$`CI upper`[1]) else "")
  new_result(test, main = main, posthoc = post, descriptives = med, p = p, summary = s, report = rep,
             extra = list(tables = list(`Hazard ratios (Cox)` = hr), posthoc_name = paste("Pairwise", tname, "tests (Holm-adjusted)")),
             power_hint = if (k == 2 && !is.na(med$`Median survival`[1]))
               list(design = "survival", m1 = med$`Median survival`[1], m2 = med$`Median survival`[1] / hr$`Hazard ratio`[1], unit = unit))
}

# Plot -------------------------------------------------------------------------------

km_curves <- function(fit, groups) {
  st <- if (is.null(fit$strata)) stats::setNames(length(fit$time), groups[1]) else fit$strata
  g <- rep(sub("^group=", "", names(st)), st)
  d <- data.frame(group = g, time = fit$time, surv = fit$surv, lower = fit$lower, upper = fit$upper,
                  n.censor = fit$n.censor)
  do.call(rbind, lapply(split(d, factor(d$group, levels = unique(g))), function(x) {
    rbind(data.frame(group = x$group[1], time = 0, surv = 1, lower = 1, upper = 1, n.censor = 0), x)
  }))
}

stepify <- function(d) {  # turn step points into polygon vertices for a stepped CI ribbon
  do.call(rbind, lapply(split(d, d$group), function(x) {
    n <- nrow(x); if (n < 2) return(x)
    i <- rep(seq_len(n), each = 2)[-1]; j <- rep(seq_len(n), each = 2)[-(2 * n)]
    data.frame(group = x$group[1], time = x$time[i], lower = x$lower[j], upper = x$upper[j])
  }))
}

plot_survival <- function(tbl, spec, result) {
  l <- survival_long(tbl)
  gt <- spec$graph_type
  rev <- gt == "reverse_km"
  fit <- surv_fit(l, reverse = rev)
  lv <- levels(l$group)
  cols <- group_cols(spec, lv)
  d <- km_curves(fit, lv)
  d$group <- factor(d$group, levels = lv)
  if (gt == "cum_incidence") { d$surv <- 1 - d$surv; lo <- 1 - d$upper; d$upper <- 1 - d$lower; d$lower <- lo }
  sc <- if (isTRUE(spec$km_percent)) 100 else 1
  p <- ggplot2::ggplot(d, ggplot2::aes(time, surv * sc, colour = group))
  if (isTRUE(spec$km_ci)) {
    rb <- stepify(d[!is.na(d$lower) & !is.na(d$upper), ]); rb$group <- factor(rb$group, levels = lv)
    p <- p + ggplot2::geom_ribbon(data = rb, inherit.aes = FALSE,
                                  ggplot2::aes(x = time, ymin = lower * sc, ymax = upper * sc, fill = group), alpha = 0.15)
  }
  p <- p + ggplot2::geom_step(linewidth = spec$line_width * 1.3)
  if (isTRUE(spec$km_censor) && !rev) {
    cz <- d[d$n.censor > 0, ]
    p <- p + ggplot2::geom_point(data = cz, shape = 3, size = spec$point_size * 1.2, stroke = spec$line_width)
  }
  if (isTRUE(spec$km_median)) {
    tab <- summary(fit)$table; if (is.null(dim(tab))) tab <- t(as.matrix(tab))
    m <- tab[, "median"]
    md <- data.frame(group = factor(lv, levels = lv), m = m)[!is.na(m), ]
    if (nrow(md)) p <- p +
      ggplot2::geom_segment(data = md, inherit.aes = FALSE, ggplot2::aes(x = 0, xend = m, y = 0.5 * sc, yend = 0.5 * sc),
                            linetype = 2, colour = "grey45", linewidth = spec$line_width * 0.7) +
      ggplot2::geom_segment(data = md, inherit.aes = FALSE, ggplot2::aes(x = m, xend = m, y = 0, yend = 0.5 * sc, colour = group),
                            linetype = 2, linewidth = spec$line_width * 0.7)
  }
  if (isTRUE(spec$sig_show) && !is.null(result) && result$test %in% c("km_logrank", "km_gehan") && !is.na(result$p)) {
    lab <- sprintf("%s p %s", if (result$test == "km_gehan") "Gehan-Breslow-Wilcoxon" else "Log-rank",
                   p_eq(result$p))
    p <- p + ggplot2::annotate("text", x = max(pretty(c(0, max(l$time)))), y = if (gt == "cum_incidence") 0.05 * sc else 0.97 * sc, hjust = 1,
                               label = lab, size = spec$base_size / 3.6, family = spec$font_family)
  }
  breaks <- pretty(c(0, max(l$time)))
  ylab <- spec$y_title %||% switch(gt, km = "Survival", cum_incidence = "Cumulative incidence", reverse_km = "Still in follow-up")
  if (isTRUE(spec$km_percent)) ylab <- paste0(ylab, if (is.null(spec$y_title)) " (%)" else "")
  xlab <- spec$x_title %||% attr(l, "time_name")
  p <- p + ggplot2::scale_colour_manual(values = cols, aesthetics = c("colour", "fill")) +
    ggplot2::scale_x_continuous(breaks = breaks, limits = range(breaks), expand = ggplot2::expansion(mult = c(0.04, 0.03))) +
    ggplot2::scale_y_continuous(limits = c(0, sc), expand = ggplot2::expansion(mult = c(0.01, 0.03))) +
    ggplot2::labs(x = xlab, y = ylab, colour = NULL, fill = NULL)
  if (length(lv) == 1) p <- p + ggplot2::guides(colour = "none", fill = "none")
  p <- apply_theme(p, spec)
  if (!isTRUE(spec$km_risk) || rev) return(p)

  # number-at-risk table aligned under the x axis
  rs <- summary(fit, times = breaks, extend = TRUE)
  rg <- if (is.null(rs$strata)) rep(lv[1], length(rs$time)) else sub("^group=", "", as.character(rs$strata))
  rt <- data.frame(time = rs$time, n = rs$n.risk, group = factor(rg, levels = rev(lv)))
  tbl_p <- ggplot2::ggplot(rt, ggplot2::aes(time, group, label = n, colour = group)) +
    ggplot2::geom_text(size = spec$base_size / 3.8, family = spec$font_family, show.legend = FALSE) +
    ggplot2::scale_colour_manual(values = cols) +
    ggplot2::scale_x_continuous(breaks = breaks, limits = range(breaks), expand = ggplot2::expansion(mult = c(0.04, 0.03))) +
    ggplot2::labs(x = NULL, y = NULL, title = "Number at risk") +
    ggplot2::theme_minimal(base_size = spec$base_size * 0.8, base_family = spec$font_family) +
    ggplot2::theme(panel.grid = ggplot2::element_blank(), axis.text.x = ggplot2::element_blank(),
                   axis.text.y = ggplot2::element_text(colour = "black", face = "bold"),
                   plot.title = ggplot2::element_text(size = spec$base_size * 0.75, face = "bold"))
  if (grepl("^inside", spec$legend_pos %||% ""))                          # legend stays inside the survival panel
    return(patchwork::wrap_plots(p, tbl_p, ncol = 1, heights = c(4, 0.35 + 0.3 * length(lv)), guides = "keep"))
  lt <- legend_theme(spec)
  patchwork::wrap_plots(p, tbl_p, ncol = 1, heights = c(4, 0.35 + 0.3 * length(lv)), guides = "collect") +
    patchwork::plot_annotation(theme = lt) & lt
}
