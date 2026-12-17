# Plots and Graph-editor hand-offs for the ShinyR-DAM analyses (engine in R/dam_sr.R). The plots follow ShinyR-DAM's
# views and options (conditions on one plot or separate, SEM bars, ZT or clock time, binning, y limits, mean or median
# actogram, double or single) and are drawn the Plotwise way: the "Adjust the graph" settings (colours, fonts, legend,
# titles) apply through droso_finalize_plot(), and every view that has a Graph page equivalent is sent there by
# dam_sr_handoff() so it can be edited with the whole Graph editor.
#
# Views (kind): act_bar_LD act_box_LD act_density_LD (and _DD), act_by_day, act_daynight, act_ratio, act_profile,
# act_profile_days, sleep_profile, sleep_profile_days, sleep_total, sleep_day, sleep_night, bout_len_sleep, bout_num_sleep,
# bout_len_act, bout_num_act, sleep_act_len, sleep_act_ratio, actogram, actogram_alive, actogram_dead, periodogram, periodogram_ind,
# period_peaks, period_strength.

DAM_SR_VIEWS <- list(
  "Daily locomotor activity" = c("Mean daily activity in LD (bars)" = "act_bar_LD", "Daily activity in LD (box plot)" = "act_box_LD", "Daily activity in LD (density)" = "act_density_LD",
                                 "Mean daily activity in DD (bars)" = "act_bar_DD", "Daily activity in DD (box plot)" = "act_box_DD", "Daily activity in DD (density)" = "act_density_DD",
                                 "Activity by day" = "act_by_day", "Daytime vs nighttime activity (LD)" = "act_daynight", "Nighttime / daytime activity ratio" = "act_ratio"),
  "Activity profiles" = c("Average activity profile (LD)" = "act_profile", "Activity profiles of every day" = "act_profile_days"),
  "Sleep" = c("Average sleep profile (LD)" = "sleep_profile", "Sleep profiles of every day" = "sleep_profile_days", "Total sleep (LD)" = "sleep_total", "Daytime sleep (LD)" = "sleep_day",
              "Nighttime sleep (LD)" = "sleep_night", "Sleep bout length (LD)" = "bout_len_sleep", "Sleep bout number (LD)" = "bout_num_sleep",
              "Activity bout length (LD)" = "bout_len_act", "Activity bout number (LD)" = "bout_num_act", "Sleep and activity minutes (LD)" = "sleep_act_len", "Activity to sleep ratio (LD)" = "sleep_act_ratio"),
  "Actograms" = c("Actogram (mean or median)" = "actogram", "Individual actograms of alive flies" = "actogram_alive", "Individual actograms of dead flies" = "actogram_dead"),
  "Circadian period" = c("Mean periodograms (DD)" = "periodogram", "Individual periodograms (DD)" = "periodogram_ind", "Period of every fly (DD)" = "period_peaks", "Strength of every fly's rhythm (DD)" = "period_strength"))
# Drosophila -> Sleep & circadian shows the sleep, actogram and circadian views; Locomotion, feeding & behaviour shows the activity views
DAM_SR_VIEWS_SLEEP <- DAM_SR_VIEWS[c("Sleep", "Actograms", "Circadian period")]
DAM_SR_VIEWS_ACT <- DAM_SR_VIEWS[c("Daily locomotor activity", "Activity profiles")]
DAM_SR_TAB_DEFAULT <- c(daily = "act_bar_LD", profiles = "act_profile", sleep = "sleep_profile", actograms = "actogram", period = "period_peaks")

dam_sr_opts <- function(o = list()) utils::modifyList(list(profile_window = 30, sem = TRUE, dates = FALSE, xscale = "ZT", panels = "one", ymax = NA,
  sleep_window = 30, sleep_ymax = 1.2, stat = "mean", double = TRUE, bin = 5, actogram_ymax = 4, threshold = 1, page = 1), o)

# one row per fly with the value that a per-fly view shows; also the label of the y axis
dam_sr_fly_values <- function(kind, D, S = NULL, P = NULL) {
  lv <- levels(D$flies$Condition)
  tab <- function(df, v, y) list(d = data.frame(Condition = factor(df$Condition, levels = lv), Fly = df$Fly, value = df[[v]], stringsAsFactors = FALSE), y = y)
  switch(kind,
    act_bar_LD = , act_box_LD = , act_density_LD = , act_bar_DD = , act_box_DD = , act_density_DD = {
      s <- dam_sr_summary_by_fly(D); s <- s[s$Light_cycle == sub(".*_", "", kind), ]; tab(s, "mean_value", "Counts per fly per day") },
    act_ratio = tab(dam_sr_night_day_ratio(D)$per_fly, "Night_Day_activity_ratio", "Night / day activity (counts)"),
    sleep_total = { ph <- dam_sr_sleep_phase(D, S)$per_fly; t <- stats::aggregate(value ~ Fly + Condition, ph, mean); tab(t, "value", "Sleep (fraction of the time)") },
    sleep_day = { ph <- dam_sr_sleep_phase(D, S)$per_fly; tab(ph[ph$Light_status == "Day", ], "value", "Daytime sleep (fraction of the time)") },
    sleep_night = { ph <- dam_sr_sleep_phase(D, S)$per_fly; tab(ph[ph$Light_status == "Night", ], "value", "Nighttime sleep (fraction of the time)") },
    bout_len_sleep = , bout_len_act = { b <- dam_sr_bouts(D, S)$per_fly; b <- b[b$Bout_type == if (kind == "bout_len_sleep") "sleep" else "activity", ]; tab(b, "Mean_bout_length", "Mean bout length (min)") },
    bout_num_sleep = , bout_num_act = { b <- dam_sr_bouts(D, S)$per_fly; b <- b[b$Bout_type == if (kind == "bout_num_sleep") "sleep" else "activity", ]; tab(b, "Bout_number", "Bouts per day") },
    period_peaks = tab(P$peaks, "Period", "Period of the highest peak (h)"),
    period_strength = tab(P$peaks, "Act_Sig_ratio", "Qp.act / Qp.sig at the peak"),
    NULL)
}

plot_dam_sr <- function(kind, D, S = NULL, P = NULL, o = list(), spec = NULL) {
  o <- dam_sr_opts(o); sp <- droso_base_spec(spec, box = TRUE); lv <- levels(D$flies$Condition); cols <- group_cols(sp, lv)
  lw <- sp$line_width %||% 0.75; ps <- sp$point_size %||% 2.3; sh <- droso_shape(sp)
  col_scale <- list(ggplot2::scale_colour_manual(values = cols, name = NULL), ggplot2::scale_fill_manual(values = cols, name = NULL))
  fin <- function(p, title, x, y, sub = "", discrete_x = FALSE, ...) suppressMessages(droso_finalize_plot(p, sp, def_title = title, def_sub = sub, def_x = x, def_y = y, discrete_x = discrete_x, ...))
  ylim <- function(p, hi) if (is.finite(as.numeric(hi))) p + ggplot2::coord_cartesian(ylim = c(0, as.numeric(hi))) else p
  facet <- function(p) if (identical(o$panels, "separate")) p + ggplot2::facet_wrap(~Condition, ncol = 1) else p
  ncond <- function(d) paste(sprintf("%s n = %d", lv, as.integer(table(d$Condition)[lv])), collapse = "; ")

  # ---- per-fly views: bars, box plots, density ---------------------------------------------------------------------------
  if (grepl("_DD$", kind) && !any(D$cycle == "DD")) stop("This view needs DD days. Set the LD DD analysis to DD or Both and give the DD date range in the settings.", call. = FALSE)
  if (grepl("_LD$|^sleep_|^bout_|^act_(daynight|ratio)", kind) && !any(D$cycle == "LD")) stop("This view needs LD days. Set the LD DD analysis to LD or Both and give the LD date range in the settings.", call. = FALSE)
  fv <- dam_sr_fly_values(kind, D, S, P)
  if (!is.null(fv)) {
    d <- fv$d[is.finite(fv$d$value), , drop = FALSE]
    shape_kind <- if (grepl("^act_(box)|period_|act_ratio", kind)) "box" else if (grepl("density", kind)) "density" else "bar"
    ttl <- switch(kind, act_bar_LD = "Daily locomotor activity in LD", act_box_LD = "Daily locomotor activity in LD", act_density_LD = "Distribution of daily activity in LD",
      act_bar_DD = "Daily locomotor activity in DD", act_box_DD = "Daily locomotor activity in DD", act_density_DD = "Distribution of daily activity in DD", act_ratio = "Nighttime / daytime activity ratio",
      sleep_total = "Sleep in LD", sleep_day = "Daytime sleep in LD", sleep_night = "Nighttime sleep in LD", bout_len_sleep = "Sleep bout length in LD", bout_num_sleep = "Sleep bout number in LD",
      bout_len_act = "Activity bout length in LD", bout_num_act = "Activity bout number in LD", period_peaks = "Circadian period in DD", period_strength = "Strength of the circadian rhythm in DD", "")
    if (shape_kind == "density") {
      p <- ggplot2::ggplot(d, ggplot2::aes(value, fill = Condition, colour = Condition)) + ggplot2::geom_density(alpha = 0.3, linewidth = lw) + col_scale
      return(fin(p, ttl, fv$y, "Density", ncond(d)))
    }
    sm <- stats::aggregate(value ~ Condition, d, function(v) c(m = mean(v), se = if (length(v) > 1L) dam_sr_sem(v) else 0)); sm <- data.frame(Condition = sm$Condition, m = sm$value[, "m"], se = sm$value[, "se"])
    p <- ggplot2::ggplot(d, ggplot2::aes(Condition, value, colour = Condition, fill = Condition))
    p <- if (shape_kind == "box") p + ggplot2::geom_boxplot(alpha = 0.25, linewidth = lw * 0.7, outlier.shape = NA, show.legend = FALSE) + ggplot2::geom_jitter(width = 0.12, shape = sh, size = ps * 0.8, alpha = sp$point_alpha, show.legend = FALSE)
         else p + ggplot2::geom_col(data = sm, ggplot2::aes(y = m), alpha = 0.35, width = 0.6, colour = "black", linewidth = lw * 0.5, show.legend = FALSE) +
              ggplot2::geom_errorbar(data = sm, ggplot2::aes(y = m, ymin = m - se, ymax = m + se), width = 0.15, colour = "black", linewidth = lw * 0.7) +
              ggplot2::geom_jitter(width = 0.12, shape = sh, size = ps * 0.8, alpha = sp$point_alpha, show.legend = FALSE)
    p <- p + col_scale + ggplot2::scale_x_discrete(limits = lv) + ggplot2::theme(legend.position = "none")
    return(fin(p, ttl, "", fv$y, paste0(ncond(d), if (shape_kind == "bar") "; bars mean \u00b1 SEM, points flies" else "; points flies"), discrete_x = TRUE))
  }

  # ---- activity by day ---------------------------------------------------------------------------------------------------------
  if (kind == "act_by_day") {
    d <- dam_sr_by_date(D); d$Condition <- factor(d$Condition, levels = lv)
    p <- ggplot2::ggplot(d, ggplot2::aes(date, mean, colour = Condition)) + ggplot2::geom_line(linewidth = lw) + ggplot2::geom_point(shape = sh, size = ps) +
      ggplot2::geom_errorbar(ggplot2::aes(ymin = mean - sem, ymax = mean + sem), width = 0.15, linewidth = lw * 0.6) + col_scale[1] + ggplot2::scale_x_date(date_labels = "%d %b")
    return(fin(facet(p), "Locomotor activity by day", "Date", "Counts per fly per day (mean \u00b1 SEM)", discrete_x = TRUE))
  }
  if (kind == "act_daynight") {
    ind <- dam_sr_day_night(D, "activity"); cp <- dam_sr_condition_phase(D, ind); cp$Condition <- factor(cp$Condition, levels = lv)
    p <- ggplot2::ggplot(cp, ggplot2::aes(Condition, Mean, fill = Light_status)) + ggplot2::geom_col(position = ggplot2::position_dodge(0.7), width = 0.6, colour = "black", linewidth = lw * 0.5) +
      ggplot2::geom_errorbar(ggplot2::aes(ymin = Mean - SEM, ymax = Mean + SEM), position = ggplot2::position_dodge(0.7), width = 0.15) +
      ggplot2::scale_fill_manual(values = c(Day = "#F6D55C", Night = "#3E4C7A"), name = NULL) + ggplot2::scale_x_discrete(limits = lv)
    return(fin(p, "Daytime vs nighttime activity in LD", "", "Counts per fly per day (mean \u00b1 SEM)", discrete_x = TRUE))
  }

  # ---- profiles ---------------------------------------------------------------------------------------------------------------
  if (kind %in% c("act_profile", "sleep_profile")) {
    is_sl <- kind == "sleep_profile"
    pr <- if (is_sl) dam_sr_sleep_profile(D, S, o$sleep_window) else dam_sr_activity_profile(D, o$profile_window)
    pr$h <- (if (identical(o$xscale, "ZT")) pr$Dec_ZT_time else pr$Dec_time) / 60
    p <- ggplot2::ggplot(pr, ggplot2::aes(h, binned_mean, colour = Condition, fill = Condition))
    if (identical(o$xscale, "ZT")) p <- p + ggplot2::annotate("rect", xmin = D$light_min / 60, xmax = 24, ymin = -Inf, ymax = Inf, fill = "#0F172A", alpha = 0.08)
    if (isTRUE(o$sem)) p <- p + ggplot2::geom_ribbon(ggplot2::aes(ymin = binned_mean - binned_sem, ymax = binned_mean + binned_sem), alpha = 0.16, colour = NA)
    p <- p + ggplot2::geom_line(linewidth = lw * 1.1) + ggplot2::geom_point(shape = sh, size = ps * 0.6, alpha = sp$point_alpha) + col_scale
    p <- ylim(facet(p), if (is_sl) o$sleep_ymax else o$ymax)
    return(fin(p, if (is_sl) "Average sleep profile in LD" else "Average activity profile in LD", if (identical(o$xscale, "ZT")) "Zeitgeber time (h)" else "Time of day (h)",
               if (is_sl) "Sleep (fraction of the time)" else sprintf("Counts per minute (%g-min bins)", o$profile_window), x_breaks = seq(0, 24, by = 4)))
  }
  if (kind %in% c("act_profile_days", "sleep_profile_days")) {
    is_sl <- kind == "sleep_profile_days"
    pr <- if (is_sl) dam_sr_sleep_profile(D, S, o$sleep_window, by_day = TRUE) else dam_sr_activity_profile(D, o$profile_window, by_day = TRUE)
    d0 <- min(pr$date); pr$h <- as.numeric(pr$date - d0) * 24 + pr$Dec_time / 60
    mid <- sort(unique(pr$date))
    p <- ggplot2::ggplot(pr, ggplot2::aes(h, binned_mean, colour = Condition)) +
      ggplot2::geom_vline(xintercept = as.numeric(mid - d0) * 24, colour = "grey60", linewidth = 0.3)
    if (isTRUE(o$sem)) p <- p + ggplot2::geom_errorbar(ggplot2::aes(ymin = binned_mean - binned_sem, ymax = binned_mean + binned_sem), width = 0.3, linewidth = lw * 0.5)
    p <- p + ggplot2::geom_line(linewidth = lw) + col_scale[1] + ggplot2::scale_x_continuous(breaks = seq(0, max(pr$h) + 1, by = 6), labels = function(x) x %% 24)
    if (isTRUE(o$dates)) p <- p + ggplot2::annotate("text", x = as.numeric(mid - d0) * 24 + 12, y = Inf, vjust = 1.3, label = format(mid, "%d %b"), size = 3)
    p <- ylim(facet(p), if (is_sl) o$sleep_ymax else o$ymax)
    return(fin(p, if (is_sl) "Sleep profiles by day" else "Activity profiles by day", "Time (h)", if (is_sl) "Sleep (fraction of the time)" else sprintf("Counts per minute (%g-min bins)", o$profile_window)))
  }

  # ---- sleep and activity minutes ----------------------------------------------------------------------------------------------
  if (kind %in% c("sleep_act_len", "sleep_act_ratio")) {
    b <- dam_sr_bouts(D, S)$lengths_and_ratio; b$Condition <- factor(b$Condition, levels = lv)
    if (kind == "sleep_act_ratio") {
      p <- ggplot2::ggplot(b, ggplot2::aes(Condition, activity_to_sleep.Mean, fill = Condition)) + ggplot2::geom_col(width = 0.6, colour = "black", linewidth = lw * 0.5, alpha = 0.4, show.legend = FALSE) +
        ggplot2::geom_errorbar(ggplot2::aes(ymin = activity_to_sleep.Mean - activity_to_sleep.SEM, ymax = activity_to_sleep.Mean + activity_to_sleep.SEM), width = 0.15) + col_scale[2] + ggplot2::scale_x_discrete(limits = lv)
      return(fin(p, "Activity to sleep ratio in LD", "", "Minutes awake / minutes asleep (mean \u00b1 SEM)", discrete_x = TRUE))
    }
    long <- rbind(data.frame(Condition = b$Condition, State = "Sleep", m = b$sleep_min.Mean, se = b$sleep_min.SEM), data.frame(Condition = b$Condition, State = "Activity", m = b$activity_min.Mean, se = b$activity_min.SEM))
    p <- ggplot2::ggplot(long, ggplot2::aes(Condition, m, fill = State)) + ggplot2::geom_col(position = ggplot2::position_dodge(0.7), width = 0.6, colour = "black", linewidth = lw * 0.5) +
      ggplot2::geom_errorbar(ggplot2::aes(ymin = m - se, ymax = m + se), position = ggplot2::position_dodge(0.7), width = 0.15) +
      ggplot2::scale_fill_manual(values = c(Sleep = "#3E4C7A", Activity = "#F6D55C"), name = NULL) + ggplot2::scale_x_discrete(limits = lv)
    return(fin(p, "Minutes asleep and awake per day in LD", "", "Minutes per day (mean \u00b1 SEM)", discrete_x = TRUE))
  }

  # ---- actograms ------------------------------------------------------------------------------------------------------------------
  if (kind == "actogram") {
    A <- dam_sr_actogram(D, o$bin); v <- if (identical(o$stat, "median")) "binned_median" else "binned_mean"
    A$h <- A$Dec_time / 60; A$day <- match(A$date, sort(unique(A$date)))
    nd <- max(A$day)
    if (isTRUE(o$double)) {
      second <- A[A$day > 1L, ]; second$day <- second$day - 1L; second$h <- second$h + 24
      A <- rbind(A, second); A <- A[A$day <= nd, ]
    }
    A$val <- A[[v]]; A$date_lab <- factor(format(sort(unique(A$date))[A$day], "%d %b"), levels = format(sort(unique(D$date)), "%d %b"))
    p <- ggplot2::ggplot(A, ggplot2::aes(h, ymin = 0, ymax = pmin(val, as.numeric(o$actogram_ymax)), fill = Condition)) + ggplot2::geom_ribbon() +
      ggplot2::facet_grid(date_lab ~ Condition) + ggplot2::scale_fill_manual(values = cols, guide = "none") + ggplot2::coord_cartesian(ylim = c(0, as.numeric(o$actogram_ymax))) +
      ggplot2::scale_x_continuous(breaks = if (isTRUE(o$double)) seq(0, 48, by = 12) else seq(0, 24, by = 6)) +
      ggplot2::theme(panel.spacing = ggplot2::unit(0.1, "lines"), strip.text.y = ggplot2::element_text(angle = 0))
    return(fin(p, sprintf("%s actogram (%s plotted)", if (identical(o$stat, "median")) "Median" else "Mean", if (isTRUE(o$double)) "double" else "single"), "Time of day (h)", sprintf("Counts per minute (%g-min bins)", o$bin)))
  }

  if (kind %in% c("actogram_alive", "actogram_dead")) {
    A <- dam_sr_actogram_fly(D, o$bin, if (kind == "actogram_alive") "alive" else "dead"); flies <- unique(A$Fly)
    per <- 12L; pages <- ceiling(length(flies) / per); pg <- min(max(1L, as.integer(o$page %||% 1L)), pages); show <- flies[((pg - 1L) * per + 1L):min(pg * per, length(flies))]
    A <- A[A$Fly %in% show, ]; A$Fly <- factor(A$Fly, levels = show); A$h <- A$Dec_time / 60; A$day <- match(A$date, sort(unique(D$date))); nd <- max(A$day)
    if (isTRUE(o$double)) { second <- A[A$day > 1L, ]; second$day <- second$day - 1L; second$h <- second$h + 24; A <- rbind(A, second); A <- A[A$day <= nd, ] }
    A$date_lab <- factor(format(sort(unique(D$date))[A$day], "%d %b"), levels = format(sort(unique(D$date)), "%d %b"))
    p <- ggplot2::ggplot(A, ggplot2::aes(h, ymin = 0, ymax = pmin(val, as.numeric(o$actogram_ymax)), fill = Condition)) + ggplot2::geom_ribbon() +
      ggplot2::facet_grid(date_lab ~ Fly) + ggplot2::scale_fill_manual(values = cols, name = NULL) + ggplot2::coord_cartesian(ylim = c(0, as.numeric(o$actogram_ymax))) +
      ggplot2::scale_x_continuous(breaks = if (isTRUE(o$double)) c(0, 24, 48) else c(0, 12, 24)) +
      ggplot2::theme(panel.spacing = ggplot2::unit(0.1, "lines"), strip.text.y = ggplot2::element_text(angle = 0), strip.text.x = ggplot2::element_text(size = 6))
    return(fin(p, sprintf("Individual actograms of %s flies (%s plotted)", if (kind == "actogram_alive") "alive" else "dead", if (isTRUE(o$double)) "double" else "single"), "Time of day (h)",
               sprintf("Counts per minute (%g-min bins)", o$bin), sprintf("flies %d to %d of %d (page %d of %d)", (pg - 1L) * per + 1L, min(pg * per, length(flies)), length(flies), pg, pages)))
  }

  # ---- individual periodograms --------------------------------------------------------------------------------------------------------
  if (kind == "periodogram_ind") {
    rh <- P$all[P$all$Fly %in% P$peaks$Fly, ]; if (!nrow(rh)) stop("No fly is rhythmic at this threshold: lower the rhythmicity threshold.", call. = FALSE)
    rh$Condition <- factor(rh$Condition, levels = lv)
    p <- ggplot2::ggplot(rh, ggplot2::aes(Period, Act_Sig_ratio, group = Fly, colour = Condition)) + ggplot2::geom_hline(yintercept = P$threshold, linetype = 2, colour = "grey40") +
      ggplot2::geom_line(linewidth = lw * 0.6, alpha = 0.7) + col_scale
    return(fin(facet(p), "Individual chi-square periodograms in DD", "Period (h)", "Qp.act / Qp.sig", sprintf("rhythmic flies only (%d flies)", length(unique(rh$Fly)))))
  }

  # ---- mean periodograms ------------------------------------------------------------------------------------------------------------
  if (kind == "periodogram") {
    rh <- P$all[P$all$Fly %in% P$peaks$Fly, ]
    if (!nrow(rh)) stop("No fly is rhythmic at this threshold: lower the rhythmicity threshold.", call. = FALSE)
    a <- stats::aggregate(Act_Sig_ratio ~ Condition + Period, rh, function(v) c(m = mean(v), se = if (length(v) > 1L) dam_sr_sem(v) else 0)); a <- data.frame(a[, 1:2], m = a$Act_Sig_ratio[, "m"], se = a$Act_Sig_ratio[, "se"])
    a$Condition <- factor(a$Condition, levels = lv)
    p <- ggplot2::ggplot(a, ggplot2::aes(Period, m, colour = Condition, fill = Condition)) + ggplot2::geom_hline(yintercept = P$threshold, linetype = 2, colour = "grey40")
    if (isTRUE(o$sem)) p <- p + ggplot2::geom_ribbon(ggplot2::aes(ymin = m - se, ymax = m + se), alpha = 0.16, colour = NA)
    p <- p + ggplot2::geom_line(linewidth = lw * 1.1) + col_scale
    return(fin(facet(p), "Mean chi-square periodograms in DD", "Period (h)", "Qp.act / Qp.sig", sprintf("rhythmic flies only (Qp.act / Qp.sig above %g)", P$threshold)))
  }
  stop("Unknown view: ", kind, call. = FALSE)
}

# ---- hand-off to the Graph editor -------------------------------------------------------------------------------------------------------
# Tables and Graph page settings that draw the same picture. NULL for views with no Graph page version (actograms).
dam_sr_handoff <- function(kind, D, S = NULL, P = NULL, o = list()) {
  o <- dam_sr_opts(o); lv <- levels(D$flies$Condition)
  col_tbl <- function(d, y, graph) { cols <- split(d$value, d$Condition); mx <- max(lengths(cols)); wide <- as.data.frame(lapply(cols[lv[lv %in% names(cols)]], function(x) c(x, rep(NA_real_, mx - length(x)))), check.names = FALSE)
    list(tbl = list(type = "column", paired = FALSE, data = wide), spec = list(graph_type = graph, y_title = y, error = "sem")) }
  fv <- dam_sr_fly_values(kind, D, S, P)
  if (!is.null(fv)) {
    g <- if (grepl("box|ratio|period_", kind)) "box" else if (grepl("density", kind)) "ridgeline" else "bar"
    h <- col_tbl(fv$d[is.finite(fv$d$value), ], fv$y, g)
    if (g == "ridgeline") h$spec <- list(graph_type = "ridgeline", ridge_overlay = TRUE, ridge_median = FALSE, show_points = FALSE, x_title = fv$y, y_title = "Density")   # overlaid curves, as in the module
    return(h)
  }
  # X = the categories along the axis, g = what is side by side within each (the module's colour/fill); lvx, lvg fix their order
  grp <- function(x, g, v, s, y, xn, panels = FALSE, lvx = NULL, lvg = NULL, subjects = TRUE, gn = "Condition") {
    d <- data.frame(X = as.character(x), Group = as.character(g), Value = v, Subject = s, stringsAsFactors = FALSE); names(d)[1:2] <- c(xn, gn)
    if (!is.null(lvx) || !is.null(lvg)) d <- d[order(match(d[[1L]], lvx %||% unique(d[[1L]])), match(d[[2L]], lvg %||% unique(d[[2L]]))), , drop = FALSE]
    if (!subjects) d$Subject <- NULL
    tab <- table(d[[1L]], d[[2L]]); keep <- rownames(tab)[apply(tab, 1, min) >= 2]; d <- d[d[[1L]] %in% keep, , drop = FALSE]
    list(tbl = list(type = "grouped", paired = FALSE, data = d), spec = list(graph_type = if (panels) "grouped_bar" else "rm_spaghetti", error = "sem", y_title = y, rm_numeric_x = TRUE, x_title = xn)) }
  switch(kind,
    act_by_day = { d <- dam_sr_daily(D); h <- grp(format(d$date), d$Condition, d$value, d$Fly, "Counts per fly per day", "Date", lvx = format(sort(unique(d$date))), lvg = lv, subjects = FALSE)   # a point and error bar per day and condition, as in the module
      h$spec$rm_numeric_x <- FALSE; h$spec$show_points <- FALSE; h },
    act_daynight = { ind <- dam_sr_day_night(D, "activity"); h <- grp(ind$Condition, ind$Light_status, ind$value, ind$Fly, "Counts per fly per day", "Condition", panels = TRUE, lvx = lv, lvg = c("Day", "Night"), gn = "Day or night"); h$spec$graph_type <- "grouped_bar"; h$spec$rm_numeric_x <- NULL; h },
    act_profile = , sleep_profile = {
      X <- if (kind == "sleep_profile") S else D$counts; w <- max(1L, round((if (kind == "sleep_profile") o$sleep_window else o$profile_window) / D$freq))
      rows <- which(D$cycle == "LD"); cols <- dam_sr_alive_idx(D); key <- floor(D$zt[rows] / (w * D$freq))
      out <- do.call(rbind, lapply(cols, function(j) { v <- X[rows, j] / (if (kind == "sleep_profile") 1 else D$freq); a <- tapply(v, key, mean, na.rm = TRUE)
        data.frame(X = as.numeric(names(a)) * w * D$freq / 60, Group = as.character(D$flies$Condition[j]), Value = as.numeric(a), Subject = D$flies$Fly[j], stringsAsFactors = FALSE) }))
      names(out)[1:2] <- c("ZT (h)", "Condition")
      list(tbl = list(type = "grouped", paired = FALSE, data = out[is.finite(out$Value), ]), spec = list(graph_type = "rm_spaghetti", rm_numeric_x = TRUE, rm_band = TRUE, error = "sem", x_title = "Zeitgeber time (h)",
           y_title = if (kind == "sleep_profile") "Sleep (fraction of the time)" else "Counts per minute"))
    },
    # actograms: a row per day and a column per condition (or per fly), as in the module
    actogram = { A <- dam_sr_actogram(D, o$bin); v <- if (identical(o$stat, "median")) "binned_median" else "binned_mean"; days <- format(sort(unique(A$date)), "%d %b")
      d <- data.frame(Time = A$Dec_time / 60, Condition = as.character(A$Condition), Counts = round(A[[v]], 4), Day = format(A$date, "%d %b"), stringsAsFactors = FALSE)
      d <- d[order(match(d$Condition, lv), match(d$Day, days), d$Time), ]; names(d) <- c("Time of day (h)", "Condition", sprintf("Counts per minute (%g-min bins)", o$bin), "Day")
      list(tbl = list(type = "grouped", paired = FALSE, data = d), spec = list(graph_type = "actogram", actogram_double = isTRUE(o$double), actogram_ymax = as.numeric(o$actogram_ymax),
           title = sprintf("%s actogram (%s plotted)", if (identical(o$stat, "median")) "Median" else "Mean", if (isTRUE(o$double)) "double" else "single"))) },
    actogram_alive = , actogram_dead = { A <- dam_sr_actogram_fly(D, o$bin, if (kind == "actogram_alive") "alive" else "dead"); flies <- unique(A$Fly); per <- 12L; pages <- ceiling(length(flies) / per)
      pg <- min(max(1L, as.integer(o$page %||% 1L)), pages); show <- flies[((pg - 1L) * per + 1L):min(pg * per, length(flies))]; A <- A[A$Fly %in% show, ]; days <- format(sort(unique(D$date)), "%d %b")
      d <- data.frame(Time = A$Dec_time / 60, Fly = factor(A$Fly, levels = show), Counts = round(A$val, 4), Day = format(A$date, "%d %b"), stringsAsFactors = FALSE)
      d <- d[order(d$Fly, match(d$Day, days), d$Time), ]; d$Fly <- as.character(d$Fly); names(d) <- c("Time of day (h)", "Fly", sprintf("Counts per minute (%g-min bins)", o$bin), "Day")
      list(tbl = list(type = "grouped", paired = FALSE, data = d), spec = list(graph_type = "actogram", actogram_double = isTRUE(o$double), actogram_ymax = as.numeric(o$actogram_ymax), actogram_one_colour = TRUE,
           title = sprintf("Individual actograms of %s flies (page %d of %d)", if (kind == "actogram_alive") "alive" else "dead", pg, pages))) },
    # profiles of every day: one continuous line per condition across all the days (mean with a shaded band over the flies)
    act_profile_days = , sleep_profile_days = { is_sl <- kind == "sleep_profile_days"; X <- if (is_sl) S else D$counts; wm <- if (is_sl) o$sleep_window else o$profile_window
      w <- max(1L, round(wm / D$freq)); rows <- seq_len(nrow(X)); cols <- dam_sr_alive_idx(D); i0 <- which(D$date == min(D$date))[1L]; tt <- as.numeric(D$date - min(D$date)) * 24 + D$tod / 60
      key <- floor((seq_along(rows) - 1L) / w); first <- !duplicated(key)
      out <- do.call(rbind, lapply(cols, function(j) { v <- X[rows, j] / (if (is_sl) 1 else D$freq); a <- tapply(v, key, mean, na.rm = TRUE)
        data.frame(X = tt[first][match(names(a), as.character(key[first]))], Group = as.character(D$flies$Condition[j]), Value = as.numeric(a), Subject = D$flies$Fly[j], stringsAsFactors = FALSE) }))
      names(out)[1:2] <- c("Time (h)", "Condition"); out <- out[is.finite(out$Value), ]
      list(tbl = list(type = "grouped", paired = FALSE, data = out), spec = list(graph_type = "rm_spaghetti", rm_numeric_x = TRUE, rm_band = TRUE, error = "sem", x_title = "Time since the start of the first day (h)",
           y_title = if (is_sl) "Sleep (fraction of the time)" else sprintf("Counts per minute (%g-min bins)", o$profile_window), title = if (is_sl) "Sleep profiles by day" else "Activity profiles by day")) },
    # individual periodograms: one line per rhythmic fly
    periodogram_ind = { rh <- P$all[P$all$Fly %in% P$peaks$Fly, ]; if (!nrow(rh)) return(NULL)
      w <- stats::reshape(rh[, c("Fly", "Period", "Act_Sig_ratio")], idvar = "Period", timevar = "Fly", direction = "wide"); names(w) <- sub("Act_Sig_ratio\\.", "", names(w)); w <- w[order(w$Period), ]
      list(tbl = list(type = "xy", paired = FALSE, data = w), spec = list(graph_type = "line", x_title = "Period (h)", y_title = "Qp.act / Qp.sig", hline_y = P$threshold, show_points = FALSE, legend_pos = "none",
           title = "Individual chi-square periodograms in DD")) },
    periodogram = { rh <- P$all[P$all$Fly %in% P$peaks$Fly, ]; if (!nrow(rh)) return(NULL)
      a <- stats::aggregate(Act_Sig_ratio ~ Condition + Period, rh, mean); w <- stats::reshape(a, idvar = "Period", timevar = "Condition", direction = "wide"); names(w) <- sub("Act_Sig_ratio\\.", "", names(w))
      list(tbl = list(type = "xy", paired = FALSE, data = w), spec = list(graph_type = "line", error = "sem", x_title = "Period (h)", y_title = "Qp.act / Qp.sig", hline_y = P$threshold, show_points = FALSE)) },
    sleep_act_len = { b <- dam_sr_bouts(D, S)$per_fly; m <- stats::aggregate(Total_min_per_day ~ Fly + Condition + Bout_type, b, sum)
      m$Bout_type <- ifelse(m$Bout_type == "sleep", "Sleep", "Activity"); h <- grp(m$Condition, m$Bout_type, m$Total_min_per_day, m$Fly, "Minutes per day", "Condition", panels = TRUE, lvx = lv, lvg = c("Sleep", "Activity"), gn = "State"); h$spec$graph_type <- "grouped_bar"; h$spec$rm_numeric_x <- NULL; h },
    sleep_act_ratio = { b <- dam_sr_bouts(D, S)$per_fly; w <- stats::reshape(b[, c("Fly", "Condition", "Bout_type", "Total_min_per_day")], idvar = c("Fly", "Condition"), timevar = "Bout_type", direction = "wide")
      w$value <- w$Total_min_per_day.activity / w$Total_min_per_day.sleep; col_tbl(w[is.finite(w$value), ], "Minutes awake / minutes asleep", "bar") },
    NULL)
}
