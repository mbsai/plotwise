# Graph chosen from the study description (docs/STUDY_DESIGN_ENGINE.md, phase 4). Shiny-free.
# Rules:
#  * x axis: the repeated variable if there is one, otherwise the main factor;
#  * colour: the main factor when time is on the x axis, otherwise the second factor;
#  * panels: the remaining factor(s);
#  * points are experimental units (sub-samples are averaged per unit; Lord et al. 2020);
#  * repeated measures: a thin line joins each unit over time;
#  * the model's estimated means with 95% confidence intervals are drawn on top;
#  * x out of n and yes / no outcomes are shown as proportions per unit;
#  * time to event: Kaplan-Meier curves for each group.

study_palette <- function(n) rep_len(c("#0072B2", "#D55E00", "#009E73", "#CC79A7", "#E69F00", "#56B4E9", "#F0E442", "#000000"), n)

study_plot <- function(d, r, base_size = 12) {
  sp <- r$spec; m <- sp$data; nmap <- sp$name_map
  lab <- function(k) if (is.null(k) || is.na(k)) NULL else nmap[[k]]
  if (sp$kind == "time_event") return(study_plot_km(sp, base_size))
  y <- if (sp$kind == "x_of_n") m[[sp$y]] / m[[sp$n_col]] else if (sp$kind == "ordinal") as.numeric(m[[sp$y]]) else m[[sp$y]]
  y_lab <- if (sp$kind == "x_of_n") sprintf("%s / %s", sp$outcome, nmap[[sp$n_col]]) else if (sp$kind == "binary") sprintf("%s (proportion)", sp$outcome) else sp$outcome
  facs <- sp$factors; rep_t <- sp$repeated
  x <- if (!is.null(rep_t)) rep_t else facs[1]
  col <- if (!is.null(rep_t)) facs[1] else facs[2]
  pan <- setdiff(facs, c(x, col))
  if (is.null(x) || is.na(x)) { m$.all <- factor("All"); x <- ".all"; nmap[[".all"]] <- "" }
  keys <- unique(c(".unit", x, col[!is.na(col)], pan))
  # one point per unit (and time): sub-samples averaged; proportions pooled within a unit
  g <- interaction(m[keys], drop = TRUE, lex.order = TRUE)
  pts <- m[!duplicated(g), keys, drop = FALSE]
  pts$.y <- if (sp$kind == "x_of_n") as.numeric(tapply(m[[sp$y]], g, sum) / tapply(m[[sp$n_col]], g, sum))[as.integer(g[!duplicated(g)])]
            else as.numeric(tapply(y, g, mean, na.rm = TRUE))[as.integer(g[!duplicated(g)])]
  cl <- if (!is.na(col %||% NA)) col else NULL
  aes_pts <- ggplot2::aes(x = .data[[x]], y = .data[[".y"]], colour = if (!is.null(cl)) .data[[cl]] else NULL, group = .data[[".unit"]])
  dodge <- if (is.null(rep_t) && !is.null(cl)) ggplot2::position_jitterdodge(jitter.width = 0.15, dodge.width = 0.6, seed = 1) else ggplot2::position_jitter(width = if (is.factor(pts[[x]])) 0.12 else 0, height = 0, seed = 1)
  p <- ggplot2::ggplot(pts, aes_pts)
  if (!is.null(rep_t)) p <- p + ggplot2::geom_line(alpha = 0.25, linewidth = 0.4)
  p <- p + ggplot2::geom_point(alpha = 0.55, size = 1.8, position = if (!is.null(rep_t)) "identity" else dodge)
  # model estimates with 95% CI
  mm <- r$contrasts$means
  if (!is.null(mm) && nrow(mm)) {
    est <- intersect(c("emmean", "prob", "response", "rate", "lsmean"), names(mm))[1]
    lo <- intersect(c("lower.CL", "asymp.LCL"), names(mm))[1]; hi <- intersect(c("upper.CL", "asymp.UCL"), names(mm))[1]
    xm <- lab(x); cm <- lab(cl)
    if (!is.na(est) && xm %in% names(mm)) {
      e <- data.frame(.x = mm[[xm]], .y = mm[[est]], .lo = mm[[lo]], .hi = mm[[hi]])
      if (!is.null(cm) && cm %in% names(mm)) e$.c <- mm[[cm]]
      if (is.factor(pts[[x]])) e$.x <- factor(e$.x, levels = levels(pts[[x]])) else e$.x <- as.numeric(as.character(e$.x))
      dd <- if (!is.null(cl) && is.null(rep_t)) ggplot2::position_dodge(width = 0.6) else ggplot2::position_identity()
      ea <- if (!is.null(e$.c)) ggplot2::aes(x = .x, y = .y, colour = .c, group = .c) else ggplot2::aes(x = .x, y = .y, group = 1)
      eb <- if (!is.null(e$.c)) ggplot2::aes(x = .x, ymin = .lo, ymax = .hi, colour = .c, group = .c) else ggplot2::aes(x = .x, ymin = .lo, ymax = .hi, group = 1)
      p <- p + ggplot2::geom_errorbar(data = e, mapping = eb, inherit.aes = FALSE, width = 0.18, linewidth = 0.8, position = dd) +
        ggplot2::geom_point(data = e, mapping = ea, inherit.aes = FALSE, size = 3.2, shape = 18, position = dd)
      if (!is.null(rep_t)) p <- p + ggplot2::geom_line(data = e, mapping = ea, inherit.aes = FALSE, linewidth = 1)
    }
  }
  if (length(pan)) p <- p + ggplot2::facet_wrap(stats::as.formula(paste("~", paste(sprintf("`%s`", pan), collapse = " + "))),
                                                labeller = ggplot2::labeller(.default = ggplot2::label_both))
  ncol <- if (!is.null(cl)) nlevels(factor(pts[[cl]])) else 1
  p + ggplot2::scale_colour_manual(values = study_palette(ncol), name = lab(cl)) +
    ggplot2::labs(x = lab(x), y = y_lab, title = sp$outcome,
                  subtitle = sprintf("Points: one per %s; diamonds and bars: model estimate and 95%% CI", sp$unit_name)) +
    (if (sp$kind %in% c("x_of_n", "binary")) ggplot2::scale_y_continuous(limits = c(0, 1), labels = scales::percent) else NULL) +
    ggplot2::theme_classic(base_size = base_size) + ggplot2::theme(legend.position = if (!is.null(cl)) "right" else "none", plot.subtitle = ggplot2::element_text(size = base_size * 0.75, colour = "grey35"))
}

study_plot_km <- function(sp, base_size = 12) {
  m <- sp$data; facs <- sp$factors
  grp <- if (length(facs)) interaction(m[facs], sep = " / ", drop = TRUE) else factor(rep("All", nrow(m)))
  fit <- muffle_contrasts(survival::survfit(survival::Surv(m[[sp$y]], m[[sp$ev_col]]) ~ grp))
  s <- summary(fit, censored = TRUE)
  nm <- if (is.null(s$strata)) rep("All", length(s$time)) else sub("^grp=", "", as.character(s$strata))
  km <- data.frame(time = c(0, s$time), surv = c(1, s$surv), g = c(nm[1], nm))
  km <- do.call(rbind, lapply(split(data.frame(time = s$time, surv = s$surv, g = nm), nm), function(x) rbind(data.frame(time = 0, surv = 1, g = x$g[1]), x)))
  ggplot2::ggplot(km, ggplot2::aes(time, surv, colour = g)) + ggplot2::geom_step(linewidth = 0.8) +
    ggplot2::scale_colour_manual(values = study_palette(length(unique(km$g))), name = paste(sp$name_map[facs], collapse = " / ")) +
    ggplot2::scale_y_continuous(limits = c(0, 1), labels = scales::percent) +
    ggplot2::labs(x = sp$outcome, y = "Without the event", title = sprintf("Time to event: %s", sp$outcome), subtitle = "Kaplan-Meier curves") +
    ggplot2::theme_classic(base_size = base_size)
}
