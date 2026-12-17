# ShinyR-DAM analysis engine for TriKinetics DAM monitor files, ported to Plotwise.
#
# Portions adapted from ShinyR-DAM v3.0, Copyright (C) Karol Cichewicz and Jay Hirsh, University of Virginia,
# released under the GNU General Public License v3 (https://github.com/KarolCichewicz/ShinyR-DAM; Cichewicz K,
# Hirsh J. Commun Biol. 2018;1:25. doi:10.1038/s42003-018-0031-9). Modified for Plotwise, December 2026: the
# calculations are rewritten on matrices without the plyr, data.table, zoo, Kmisc and reshape2 packages, as
# functions that do not depend on Shiny; bouts are counted within each fly; every number is checked against
# ShinyR-DAM's own output in tests/testthat/test-dam-sr.R. Plotwise is also GPL (>= 3).
#
# What the engine does (the same order as ShinyR-DAM's tabs):
#   settings and daily locomotor activity: calendar days, dead flies, summaries, day and night activity
#   activity profiles, sleep (profiles, day/night, bouts), actograms, circadian period (chi-square periodogram)
#
# Conventions kept from ShinyR-DAM: a day is a calendar date (00:00 to 24:00) and only whole days are analysed;
# Zeitgeber time is 0 at the light onset; a fly is dead when it has fewer counts than the limit on any analysed
# day; "day" is the first 12 h after light onset; the sleep window is 5 min (the default sleep definition below).

DAM_SR_SLEEP_DEFS <- c("ShinyR-DAM: a minute is sleep when it starts 5 min without counts" = "window",
                       "Hendricks / Shaw: every minute inside 5 min or more without counts" = "run")

# ---- days, defaults, set-up --------------------------------------------------------------------------------------
# One row per calendar date; Complete when every reading of the day is there in every monitor.
dam_cal_days <- function(raws) {
  expected <- round(1440 / raws[[1L]]$bin_min)
  per <- lapply(raws, function(r) table(as.Date(r$time)))
  dates <- sort(unique(as.Date(unlist(lapply(per, names)))))
  bins <- vapply(as.character(dates), function(d) min(vapply(per, function(t) { v <- t[d]; if (is.na(v)) 0 else as.numeric(v) }, 0)), 0)
  data.frame(Date = dates, Bins = as.integer(bins), Expected = as.integer(expected), Complete = bins >= expected, stringsAsFactors = FALSE)
}

# Defaults read from the files: light onset from the light sensor (full hour; else 06:00, ShinyR-DAM's default),
# every complete day as LD, no DD days, dead-fly limit 50 counts per day (ShinyR-DAM's default).
dam_sr_default_setup <- function(raws) {
  lt <- dam_detect_lights(raws[[1L]]); onset <- if (is.null(lt)) 6 else round(lt$on)
  d <- dam_cal_days(raws); cd <- d$Date[d$Complete]
  list(ldd = "LD", ld = if (length(cd)) range(cd) else range(d$Date), dd = as.Date(c(NA, NA)), onset = onset, onset_detected = !is.null(lt),
       light_hours = 12, dead_threshold = 50)
}

dam_sr_days <- function(setup) {
  seqd <- function(r) if (length(r) == 2L && !anyNA(r)) seq(as.Date(r[1L]), as.Date(r[2L]), by = "day") else as.Date(character())
  ld <- seqd(setup$ld); dd <- seqd(setup$dd)
  list(ld = ld, dd = dd, range = sort(switch(setup$ldd, Both = c(ld, dd), LD = ld, DD = dd, c(ld, dd))))
}

# ---- the data matrix -----------------------------------------------------------------------------------------------
# All channels of all monitors on one time axis, restricted to the chosen days. Missing readings are 0 (and counted
# in the checks), as ShinyR-DAM suggests. ZT is minutes since light onset.
dam_sr_matrix <- function(raws, setup) {
  dd <- dam_sr_days(setup)
  times <- sort(unique(do.call(c, lapply(raws, `[[`, "time"))))
  date <- as.Date(times); keep <- date %in% dd$range; times <- times[keep]; date <- date[keep]
  idx <- lapply(raws, function(r) match(times, r$time))
  counts <- do.call(cbind, Map(function(r, ix) r$counts[ix, , drop = FALSE], raws, idx))
  status <- do.call(cbind, Map(function(r, ix) r$status[ix], raws, idx))
  missing <- sum(is.na(counts)); counts[is.na(counts)] <- 0
  fly <- do.call(rbind, lapply(raws, function(r) data.frame(Monitor = r$name, Channel = seq_len(ncol(r$counts)), stringsAsFactors = FALSE)))
  fly$Fly <- sprintf("%s_ch%d", fly$Monitor, fly$Channel); colnames(counts) <- fly$Fly
  tod <- (as.numeric(times) %% 86400) / 60                                    # minutes since midnight
  list(time = times, date = date, tod = tod, zt = (tod - setup$onset * 60) %% 1440,
       cycle = ifelse(date %in% dd$ld, "LD", "DD"), counts = counts, fly = fly, status = status, missing = missing,
       freq = raws[[1L]]$bin_min, days = dd)
}

# ---- fly table (what the user edits) -----------------------------------------------------------------------------
# Monitor, Channel, Fly, Condition, Use, plus daily counts and a status. Use starts as "not dead"; `cond` keeps the
# Condition and Use already chosen.
dam_sr_flies <- function(raws, setup, cond = NULL) {
  M <- dam_sr_matrix(raws, setup)
  out <- M$fly; out$Condition <- ""; out$Use <- TRUE
  if (nrow(M$counts)) {
    nb <- nrow(M$counts) %/% round(1440 / M$freq)
    abd <- if (nb) dam_sr_block_sums(M$counts, round(1440 / M$freq)) else matrix(NA_real_, 0, ncol(M$counts))
    low <- if (nrow(abd)) apply(abd, 2, min) else rep(NA_real_, ncol(M$counts))
    mn <- if (nrow(abd)) colMeans(abd) else rep(NA_real_, ncol(M$counts))
  } else { low <- mn <- rep(NA_real_, nrow(out)) }
  thr <- setup$dead_threshold %||% 0
  dead <- thr > 0 & (is.na(low) | low < thr)
  out$Use <- !dead
  out$Counts_per_day <- as.integer(round(mn)); out$Lowest_day <- as.integer(low)
  out$Status <- ifelse(dead, ifelse(is.na(low) | low == 0, "no activity", sprintf("dead or inactive: %d counts on its quietest day", as.integer(low))), "ok")
  if (is.data.frame(cond) && all(c("Monitor", "Channel", "Condition") %in% names(cond))) {
    k <- match(paste(out$Monitor, out$Channel), paste(cond$Monitor, cond$Channel)); has <- !is.na(k)
    out$Condition[has] <- as.character(cond$Condition[k[has]])
  }
  out[, c("Monitor", "Channel", "Fly", "Condition", "Use", "Counts_per_day", "Lowest_day", "Status")]
}

# Sums over consecutive blocks of `k` readings (one block = one day)
dam_sr_block_sums <- function(x, k) {
  nb <- nrow(x) %/% k; if (!nb) return(x[0, , drop = FALSE])
  rowsum(x[seq_len(nb * k), , drop = FALSE], rep(seq_len(nb), each = k), reorder = FALSE)
}

# ---- the analysis object ---------------------------------------------------------------------------------------------
# Flies with a Condition are analysed; those with Use = FALSE are "dead" (left out of every summary but counted).
dam_sr_prepare <- function(raws, flies, setup) {
  M <- dam_sr_matrix(raws, setup)
  fl <- flies[nzchar(trimws(flies$Condition)), , drop = FALSE]
  if (!nrow(fl)) stop("No fly has a condition. Name the conditions in the fly table (or use Fill).", call. = FALSE)
  col <- match(fl$Fly, M$fly$Fly); fl <- fl[!is.na(col), , drop = FALSE]; col <- col[!is.na(col)]
  if (!nrow(M$counts)) stop("No readings fall in the chosen days.", call. = FALSE)
  D <- M; D$counts <- M$counts[, col, drop = FALSE]; D$status <- NULL
  fl$Condition <- factor(fl$Condition, levels = unique(fl$Condition)); D$flies <- fl
  D$data_freq <- round(1440 / M$freq); D$ndays <- length(unique(M$date))
  D$abd <- dam_sr_block_sums(D$counts, D$data_freq)                               # days x flies
  D$day_table <- data.frame(date = sort(unique(M$date)))
  D$day_table$cycle <- ifelse(D$day_table$date %in% M$days$ld, "LD", "DD")
  if (nrow(D$abd) != nrow(D$day_table)) D$day_table <- D$day_table[seq_len(nrow(D$abd)), , drop = FALSE]
  D$dead <- fl$Fly[!fl$Use]; D$alive <- fl$Fly[fl$Use]
  D$onset <- setup$onset; D$light_min <- setup$light_hours * 60; D$setup <- setup
  D$checks <- dam_sr_checks(raws, fl, setup, M, D)
  D
}

# ShinyR-DAM's four checks, as messages: data status codes, readings per day, LD/DD overlap, flies vs channels
dam_sr_checks <- function(raws, fl, setup, M, D) {
  bad <- sum(M$status != 1, na.rm = TRUE); dd <- M$days
  per_day <- table(M$date); exp_n <- round(1440 / M$freq)
  incomplete <- names(per_day)[per_day != exp_n]
  list(
    status = if (!bad) "Data correct: every reading has status code 1." else sprintf("%d readings have a status code other than 1 (a gap or fault in the recording). If the errors are few and not tied to missing readings they will not change the analysis much.", bad),
    readings = if (!length(incomplete) && M$missing == 0L) "Every analysed day has all its readings." else sprintf("Incomplete day%s: %s. Only whole 24-h days can be analysed: choose other days, or fill the missing readings with 0 in the monitor file (%d missing counts were set to 0).", if (length(incomplete) > 1L) "s" else "", paste(incomplete, collapse = ", "), M$missing),
    overlap = if (!length(intersect(dd$ld, dd$dd))) "LD and DD days do not overlap." else "LD and DD days overlap: they cannot. Change the day ranges.",
    layout = sprintf("%d flies have a condition (of %d channels in %d monitor%s); %d are dead or inactive and left out.", nrow(fl), nrow(M$fly), length(raws), if (length(raws) > 1L) "s" else "", sum(!fl$Use)))
}

# ---- settings and daily locomotor activity -------------------------------------------------------------------------
dam_sr_alive_idx <- function(D) which(D$flies$Fly %in% D$alive)

# Counts per fly per day (days x flies), long, with Condition and Light_cycle
dam_sr_daily <- function(D, alive = TRUE) {
  cols <- if (alive) dam_sr_alive_idx(D) else seq_len(ncol(D$abd))
  n <- nrow(D$abd)
  data.frame(Condition = rep(D$flies$Condition[cols], each = n), Fly = rep(D$flies$Fly[cols], each = n), Light_cycle = rep(D$day_table$cycle, length(cols)),
             date = rep(D$day_table$date, length(cols)), value = as.vector(D$abd[, cols, drop = FALSE]), stringsAsFactors = FALSE)
}
dam_sr_sem <- function(x) stats::sd(x) / sqrt(length(x))

# Mean daily counts per fly in LD and in DD
dam_sr_summary_by_fly <- function(D) {
  d <- dam_sr_daily(D); if (!nrow(d)) return(d)
  a <- stats::aggregate(value ~ Condition + Fly + Light_cycle, d, mean); names(a)[4L] <- "mean_value"
  a[order(match(a$Condition, levels(D$flies$Condition)), a$Light_cycle, match(a$Fly, D$flies$Fly)), ]
}

# Per condition and light cycle: mean, SD, SEM of the per-fly means, alive and dead flies
dam_sr_general_summary <- function(D) {
  s <- dam_sr_summary_by_fly(D)
  g <- stats::aggregate(mean_value ~ Condition + Light_cycle, s, function(v) c(Mean = mean(v), SD = stats::sd(v), SEM = dam_sr_sem(v), N = length(v)))
  g <- data.frame(g[, 1:2], g$mean_value, row.names = NULL); names(g)[3:6] <- c("Mean", "SD", "SEM", "N_of_alive_flies")
  all_n <- table(D$flies$Condition); g$N_of_all_flies <- as.integer(all_n[as.character(g$Condition)])
  g$N_of_alive_flies <- as.integer(g$N_of_alive_flies); g$N_of_dead_flies <- g$N_of_all_flies - g$N_of_alive_flies
  g <- g[order(match(g$Condition, levels(D$flies$Condition)), g$Light_cycle), ]
  rownames(g) <- NULL; g[, c("Condition", "Light_cycle", "Mean", "SD", "SEM", "N_of_alive_flies", "N_of_dead_flies", "N_of_all_flies")]
}

# Per condition, light cycle and date: mean, sum, SD, SEM over the alive flies
dam_sr_by_date <- function(D) {
  d <- dam_sr_daily(D)
  r <- stats::aggregate(value ~ Condition + Light_cycle + date, d, function(v) c(mean = mean(v), sum = sum(v), sd = stats::sd(v), sem = dam_sr_sem(v)))
  r <- data.frame(r[, 1:3], r$value, row.names = NULL)
  r[order(r$date, match(r$Condition, levels(D$flies$Condition))), ]
}

# Day = first `light_hours` after light onset (ZT 0 to 12 h), Night = the rest. LD days only.
dam_sr_day_night <- function(D, value = c("activity", "sleep"), S = NULL) {
  value <- match.arg(value)
  rows <- which(D$cycle == "LD"); cols <- dam_sr_alive_idx(D)
  if (!length(rows) || !length(cols)) return(NULL)
  phase <- ifelse(D$zt[rows] < D$light_min, "Day", "Night"); nd <- length(unique(D$date[rows]))
  X <- if (value == "activity") D$counts[rows, cols, drop = FALSE] else S[rows, cols, drop = FALSE]
  out <- lapply(c("Day", "Night"), function(ph) {
    sub <- X[phase == ph, , drop = FALSE]
    v <- if (value == "activity") colSums(sub) / nd else colMeans(sub, na.rm = TRUE)
    data.frame(Fly = D$flies$Fly[cols], Condition = D$flies$Condition[cols], Light_status = ph, value = unname(v), stringsAsFactors = FALSE)
  })
  do.call(rbind, out)
}
dam_sr_condition_phase <- function(D, ind) {
  a <- stats::aggregate(value ~ Condition + Light_status, ind, function(v) c(Mean = mean(v), SEM = dam_sr_sem(v)))
  a <- data.frame(a[, 1:2], a$value, row.names = NULL); a[order(match(a$Condition, levels(D$flies$Condition)), a$Light_status), ]
}
dam_sr_night_day_ratio <- function(D) {
  ind <- dam_sr_day_night(D, "activity"); if (is.null(ind)) return(NULL)
  w <- merge(ind[ind$Light_status == "Day", c("Fly", "Condition", "value")], ind[ind$Light_status == "Night", c("Fly", "value")], by = "Fly", suffixes = c("_Day", "_Night"))
  w$Night_Day_activity_ratio <- w$value_Night / w$value_Day
  r <- stats::aggregate(Night_Day_activity_ratio ~ Condition, w, function(v) c(Mean = mean(v), SEM = dam_sr_sem(v)))
  r <- data.frame(Condition = r$Condition, r$Night_Day_activity_ratio); names(r)[2L] <- "Mean_night_day_counts_ratio"
  list(per_fly = w, summary = r[order(match(r$Condition, levels(D$flies$Condition))), ])
}

# ---- activity profiles -------------------------------------------------------------------------------------------------
# Average over the alive flies and the LD days at each time of day, counts per minute; SEM over all fly-days.
# Binned in non-overlapping windows of `window_min`. by_day = TRUE keeps the dates.
dam_sr_profile <- function(D, X, window_min = 30, by_day = FALSE, per_minute = TRUE) {
  rows <- if (by_day) seq_len(nrow(X)) else which(D$cycle == "LD"); cols <- dam_sr_alive_idx(D)
  if (!length(rows) || !length(cols)) return(NULL)
  scale <- if (per_minute) 1 / D$freq else 1
  key <- if (by_day) paste(D$date[rows], D$tod[rows]) else as.character(D$tod[rows])
  w <- max(1L, round(window_min / D$freq))
  out <- lapply(levels(D$flies$Condition), function(cn) {
    cc <- cols[D$flies$Condition[cols] == cn]; if (!length(cc)) return(NULL)
    sub <- X[rows, cc, drop = FALSE] * scale
    ord <- unique(key); g <- match(key, ord)
    n_ok <- rowsum(matrix(as.numeric(!is.na(sub)), nrow(sub)), g, reorder = FALSE); n <- rowSums(n_ok)
    s1 <- rowSums(rowsum(replace(sub, is.na(sub), 0), g, reorder = FALSE)); s2 <- rowSums(rowsum(replace(sub, is.na(sub), 0)^2, g, reorder = FALSE))
    mean <- s1 / n; sd <- sqrt(pmax((s2 - n * mean^2) / (n - 1), 0)); sem <- sd / sqrt(n)
    first <- match(seq_along(ord), g)
    d <- data.frame(Condition = cn, date = if (by_day) D$date[rows][first] else as.Date(NA), Dec_time = D$tod[rows][first], Dec_ZT_time = D$zt[rows][first], mean = mean, sem = sem, n = n, stringsAsFactors = FALSE)
    d <- d[is.finite(d$mean), , drop = FALSE]
    nb <- nrow(d) %/% w
    if (w > 1L && nb) { i <- seq(1L, nb * w, by = w); bm <- vapply(i, function(k) mean(d$mean[k:(k + w - 1L)]), 0); bs <- vapply(i, function(k) mean(d$sem[k:(k + w - 1L)]), 0)
      d <- d[i, , drop = FALSE]; d$binned_mean <- bm; d$binned_sem <- bs } else { d$binned_mean <- d$mean; d$binned_sem <- d$sem }
    d
  })
  r <- do.call(rbind, out); r$Condition <- factor(r$Condition, levels = levels(D$flies$Condition)); rownames(r) <- NULL; r
}
dam_sr_activity_profile <- function(D, window_min = 30, by_day = FALSE) dam_sr_profile(D, D$counts, window_min, by_day, per_minute = TRUE)

# ---- sleep ------------------------------------------------------------------------------------------------------------------
# S: readings x flies, 1 asleep / 0 awake / NA (no 5-min window left at the end of the record)
dam_sr_sleep <- function(D, definition = c("window", "run")) {
  definition <- match.arg(definition); X <- D$counts; n <- nrow(X); w <- max(1L, round(5 / D$freq))
  S <- matrix(NA_real_, n, ncol(X), dimnames = dimnames(X))
  if (definition == "window") {
    if (n >= w) { cs <- rbind(0, apply(X, 2, cumsum)); S[seq_len(n - w + 1L), ] <- (cs[(w + 1L):(n + 1L), , drop = FALSE] - cs[seq_len(n - w + 1L), , drop = FALSE] == 0) * 1 }
  } else {
    for (j in seq_len(ncol(X))) { rl <- rle(X[, j] == 0); e <- cumsum(rl$lengths); b <- c(1L, utils::head(e, -1L) + 1L); s <- numeric(n)
      for (r in which(rl$values & rl$lengths >= w)) s[b[r]:e[r]] <- 1
      S[, j] <- s }
  }
  S
}
dam_sr_sleep_profile <- function(D, S, window_min = 30, by_day = FALSE) dam_sr_profile(D, S, window_min, by_day, per_minute = FALSE)

# Sleep per fly in the day and in the night of the LD days (fraction of readings asleep); per condition
dam_sr_sleep_phase <- function(D, S) {
  ind <- dam_sr_day_night(D, "sleep", S); if (is.null(ind)) return(NULL)
  list(per_fly = ind, by_condition = dam_sr_condition_phase(D, ind),
       total = { t <- stats::aggregate(value ~ Condition, ind, function(v) c(mean_of_sleep_per_condition = mean(v), sem = dam_sr_sem(v)))
                 t <- data.frame(Condition = t$Condition, t$value); t[order(match(t$Condition, levels(D$flies$Condition))), ] })
}

# Bouts in the LD days, per fly: lengths (min) and numbers (per day) of sleep and of activity bouts; then per condition.
# A bout is a run of the same state; bouts are not joined across flies.
dam_sr_bouts <- function(D, S) {
  rows <- which(D$cycle == "LD"); cols <- dam_sr_alive_idx(D); if (!length(rows) || !length(cols)) return(NULL)
  nd <- length(unique(D$date[rows]))
  per_fly <- do.call(rbind, lapply(cols, function(j) {
    s <- S[rows, j]; s <- s[!is.na(s)]; rl <- rle(s)
    data.frame(Fly = D$flies$Fly[j], Condition = D$flies$Condition[j], Bout_type = c("sleep", "activity"),
               Mean_bout_length = vapply(c(1, 0), function(v) { l <- rl$lengths[rl$values == v]; if (length(l)) mean(l) * D$freq else NA_real_ }, 0),
               Bout_number = vapply(c(1, 0), function(v) sum(rl$values == v) / nd, 0),
               Total_min_per_day = vapply(c(1, 0), function(v) sum(s == v) * D$freq / nd, 0), stringsAsFactors = FALSE)
  }))
  sm <- function(col) { a <- stats::aggregate(per_fly[[col]], list(Condition = per_fly$Condition, Bout_type = per_fly$Bout_type), function(v) { v <- v[is.finite(v)]; c(Mean = mean(v), SEM = if (length(v) > 1L) dam_sr_sem(v) else NA_real_) })
    a <- data.frame(a[, 1:2], a$x); a[order(match(a$Condition, levels(D$flies$Condition)), a$Bout_type), ] }
  ratio <- { w <- stats::reshape(per_fly[, c("Fly", "Condition", "Bout_type", "Total_min_per_day")], idvar = c("Fly", "Condition"), timevar = "Bout_type", direction = "wide")
             w$ratio <- w$Total_min_per_day.activity / w$Total_min_per_day.sleep
             a <- stats::aggregate(cbind(sleep = Total_min_per_day.sleep, activity = Total_min_per_day.activity, ratio = ratio) ~ Condition, w, function(v) c(Mean = mean(v[is.finite(v)]), SEM = dam_sr_sem(v[is.finite(v)])))
             a <- data.frame(Condition = a$Condition, sleep_min = a$sleep, activity_min = a$activity, activity_to_sleep = a$ratio); a[order(match(a$Condition, levels(D$flies$Condition))), ] }
  list(per_fly = per_fly, length = sm("Mean_bout_length"), number = sm("Bout_number"), minutes = sm("Total_min_per_day"), lengths_and_ratio = ratio)
}

# ---- circadian period -----------------------------------------------------------------------------------------------------
# Sokolove-Bushell chi-square on the DD days at 1-min resolution; significance as in ShinyR-DAM:
# Qp.sig = qchisq(0.99^(1 / number of periods tested), round(period * 60)); a fly is rhythmic when Qp.act / Qp.sig
# at its highest peak exceeds the threshold.
dam_sr_qp <- function(values, period_h) {
  k <- round(period_h * 60); rows <- floor(length(values) / k)
  if (rows < 2L) return(NA_real_)
  m <- matrix(values[seq_len(k * rows)], ncol = k, byrow = TRUE); avg <- mean(m)
  sum((colMeans(m) - avg)^2) / (sum((values - avg)^2) / (rows * k * rows))
}
dam_sr_periodogram <- function(D, range = c(16, 32), resolution = 0.5, threshold = 1) {
  rows <- which(D$cycle == "DD"); cols <- dam_sr_alive_idx(D)
  if (length(rows) < 2L * 1440 / D$freq) stop("Circadian period needs at least two DD days. Set the DD days in the settings.", call. = FALSE)
  per <- seq(range[1L], range[2L], by = resolution); sig <- stats::qchisq(0.99^(1 / length(per)), round(per * 60))
  all <- do.call(rbind, lapply(cols, function(j) {
    v <- rep(D$counts[rows, j], each = round(D$freq))
    qp <- vapply(per, function(p) dam_sr_qp(v, p), 0)
    data.frame(Condition = D$flies$Condition[j], Fly = D$flies$Fly[j], Period = per, Qp.act = qp, Qp.sig = sig, Act_Sig_ratio = qp / sig, stringsAsFactors = FALSE)
  }))
  peaks <- do.call(rbind, lapply(split(all, all$Fly), function(p) { p <- p[is.finite(p$Act_Sig_ratio) & p$Act_Sig_ratio > threshold, ]; if (nrow(p)) p[which.max(p$Act_Sig_ratio), ] else NULL }))
  if (is.null(peaks)) peaks <- all[0, ]
  peaks <- peaks[order(match(peaks$Condition, levels(D$flies$Condition)), match(peaks$Fly, D$flies$Fly)), ]; rownames(peaks) <- NULL
  summ <- if (nrow(peaks)) { a <- stats::aggregate(cbind(Period, Qp.act, Qp.sig, Act_Sig_ratio) ~ Condition, peaks, function(v) c(mean = mean(v), sem = if (length(v) > 1L) dam_sr_sem(v) else NA_real_, median = stats::median(v)))
    data.frame(Condition = a$Condition, Median_period = a$Period[, "median"], Mean_period = a$Period[, "mean"], SEM_period = a$Period[, "sem"],
               N_of_rhythmic_flies = as.integer(table(peaks$Condition)[as.character(a$Condition)]), Mean_Qp.act = a$Qp.act[, "mean"], SEM_Qp.act = a$Qp.act[, "sem"],
               Mean_Qp.sig = a$Qp.sig[, "mean"], Mean_Qp.act_Qp.sig = a$Act_Sig_ratio[, "mean"], SEM_Qp.act_Qp.sig = a$Act_Sig_ratio[, "sem"]) } else NULL
  rhythmic <- all[all$Fly %in% peaks$Fly, ]
  mean_pg <- if (nrow(rhythmic)) { a <- stats::aggregate(cbind(Qp.act, Qp.sig, Act_Sig_ratio) ~ Condition + Period, rhythmic, mean)
    a[order(match(a$Condition, levels(D$flies$Condition)), a$Period), ] } else NULL
  list(all = all, peaks = peaks, summary = summ, mean_periodogram = mean_pg, range = range, resolution = resolution, threshold = threshold)
}

# ---- actograms -------------------------------------------------------------------------------------------------------------------
# Mean and median counts per minute at each time of each day, per condition, alive flies; binned in `bin_min`
dam_sr_actogram <- function(D, bin_min = 5) {
  cols <- dam_sr_alive_idx(D); w <- max(1L, round(bin_min / D$freq))
  out <- lapply(levels(D$flies$Condition), function(cn) {
    cc <- cols[D$flies$Condition[cols] == cn]; if (!length(cc)) return(NULL)
    X <- D$counts[, cc, drop = FALSE] / D$freq
    d <- data.frame(Condition = cn, date = D$date, Dec_time = D$tod, Dec_ZT_time = D$zt, mean = rowMeans(X), median = apply(X, 1, stats::median), stringsAsFactors = FALSE)
    nb <- nrow(d) %/% w; if (w > 1L && nb) { i <- seq(1L, nb * w, by = w)
      d$binned_mean <- NA_real_; d$binned_median <- NA_real_
      d$binned_mean[i] <- vapply(i, function(k) mean(d$mean[k:(k + w - 1L)]), 0); d$binned_median[i] <- vapply(i, function(k) mean(d$median[k:(k + w - 1L)]), 0)
      d <- d[i, , drop = FALSE] } else { d$binned_mean <- d$mean; d$binned_median <- d$median }
    d })
  r <- do.call(rbind, out); r$Condition <- factor(r$Condition, levels = levels(D$flies$Condition)); rownames(r) <- NULL; r
}

# Individual actograms: one column per fly (alive or dead), counts per minute in `bin_min` bins
dam_sr_actogram_fly <- function(D, bin_min = 5, which = c("alive", "dead")) {
  which <- match.arg(which); alive <- dam_sr_alive_idx(D)
  cols <- if (which == "alive") alive else setdiff(seq_len(nrow(D$flies)), alive)
  if (!length(cols)) stop(sprintf("There are no %s flies.", which), call. = FALSE)
  w <- max(1L, round(bin_min / D$freq)); nb <- nrow(D$counts) %/% w; i <- seq(1L, nb * w, by = w)
  out <- lapply(cols, function(j) { x <- D$counts[, j] / D$freq
    data.frame(Fly = D$flies$Fly[j], Condition = as.character(D$flies$Condition[j]), date = D$date[i], Dec_time = D$tod[i],
               val = if (w > 1L) vapply(i, function(k) mean(x[k:(k + w - 1L)]), 0) else x[i], stringsAsFactors = FALSE) })
  r <- do.call(rbind, out); r$Condition <- factor(r$Condition, levels = levels(D$flies$Condition)); rownames(r) <- NULL; r
}

# The Condition-Monitor layout table ShinyR-DAM shows after "Start Analysis": channels, flies, alive and dead per condition
dam_sr_layout <- function(D) {
  f <- D$flies; alive <- seq_len(nrow(f)) %in% dam_sr_alive_idx(D)
  r <- do.call(rbind, lapply(split(seq_len(nrow(f)), paste(f$Condition, f$Monitor, sep = "\r")), function(ix)
    data.frame(Condition = as.character(f$Condition[ix[1L]]), Monitor = f$Monitor[ix[1L]], Channels = paste(range(as.integer(f$Channel[ix])), collapse = " to "),
               Flies = length(ix), Alive = sum(alive[ix]), Dead = sum(!alive[ix]), stringsAsFactors = FALSE)))
  r <- r[order(match(r$Condition, levels(f$Condition))), , drop = FALSE]; rownames(r) <- NULL; r
}
