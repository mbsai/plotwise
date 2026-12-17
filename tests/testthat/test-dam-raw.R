for (f in list.files(file.path("..", "..", "R"), full.names = TRUE)) source(f)

# Raw TriKinetics DAM monitor files: reading (R/dam_raw.R) and the ShinyR-DAM engine (R/dam_sr.R).
# The fixture is synthetic and mimics the real layout (42 tab-separated columns, no header, CRLF, dates like "4 Dec 26",
# light sensor in column 10, 1-min readings). The engine is checked against plain loops written here, and against
# ShinyR-DAM's own output by tools/audit/shinyr_dam_compare.R (which downloads its public sample file).

# run an exported script in a temporary folder (it saves a picture next to itself)
src_tmp <- function(f) { old <- setwd(tempdir()); on.exit(setwd(old)); source(f, local = new.env()) }

make_dam <- function(start = "2026-12-04 00:00:00", n_days = 6, lights_on = 6, ld_days = 3, scale = c(rep(1, 4), rep(0.6, 4), rep(0, 24)),
                     tau_ld = 24, tau_dd = c(24, 24, 24, 24, 26, 26, 26, 26, rep(24, 24)), seed = 1, crlf = TRUE, trim = c(0, 0)) {
  set.seed(seed); n_bins <- n_days * 1440
  t <- as.POSIXct(start, tz = "UTC") + 60 * (seq_len(n_bins) - 1L)
  hr <- (as.numeric(t) %% 86400) / 3600; zt <- (hr - lights_on) %% 24; day <- (seq_len(n_bins) - 1L) %/% 1440 + 1L
  light <- as.integer(zt < 12 & day <= ld_days)
  cnt <- sapply(seq_along(scale), function(j) {
    if (scale[j] == 0) return(integer(n_bins))
    tau <- ifelse(day <= ld_days, tau_ld, tau_dd[j]); ph <- ifelse(day <= ld_days, zt, as.numeric(difftime(t, t[1], units = "hours")))
    stats::rpois(n_bins, scale[j] * (0.15 + 3 * pmax(0, cos(2 * pi * (ph - 6) / tau))))
  })
  keep <- seq_len(n_bins)[(1 + trim[1]):(n_bins - trim[2])]
  lines <- vapply(keep, function(i) paste(c(6000 + i, sprintf("%d %s %s", as.integer(format(t[i], "%d")), month.abb[as.integer(format(t[i], "%m"))], format(t[i], "%y")),
    format(t[i], "%H:%M:%S"), 1, 0, 1, 0, "Ct", 0, light[i], cnt[i, ]), collapse = "\t"), "")
  f <- tempfile(fileext = ".txt"); writeLines(lines, f, sep = if (crlf) "\r\n" else "\n"); f
}
setup_for <- function(raws, ...) utils::modifyList(list(ldd = "Both", ld = as.Date(c("2026-12-04", "2026-12-06")), dd = as.Date(c("2026-12-07", "2026-12-09")), onset = 6, onset_detected = TRUE,
                                                        light_hours = 12, dead_threshold = 50), list(...))
prep <- function(f = make_dam(), per = 4, ...) { raws <- dam_read_monitors(f, "Mon"); su <- setup_for(raws, ...); fl <- dam_fill_conditions(dam_sr_flies(raws, su), c("A", "B"), per); list(raws = raws, su = su, fl = fl, D = dam_sr_prepare(raws, fl, su)) }

test_that("monitor files are recognised, and other tables are not", {
  expect_true(dam_is_monitor_file(make_dam()))
  csv <- tempfile(fileext = ".csv"); writeLines(c("Group,Value", "A,1", "B,2", "A,3", "B,4", "A,5"), csv); expect_false(dam_is_monitor_file(csv))
  tsv <- tempfile(fileext = ".txt"); writeLines(c("a\tb\tc", "1\t2\t3", "4\t5\t6", "7\t8\t9", "1\t2\t3"), tsv); expect_false(dam_is_monitor_file(tsv))
  expect_false(dam_is_monitor_file(tempfile()))
})

test_that("reading: dates in any locale, CRLF, 1-min readings, 32 channels, status column", {
  raw <- dam_read_monitors(make_dam(), "Mon1")[[1]]
  expect_equal(raw$bin_min, 1); expect_equal(ncol(raw$counts), 32L); expect_equal(nrow(raw$counts), 6 * 1440); expect_true(all(raw$status == 1L))
  expect_equal(format(raw$time[1], "%Y-%m-%d %H:%M"), "2026-12-04 00:00")
  expect_equal(dam_parse_datetime("5 Dec 26", "08:57:00"), as.POSIXct("2026-12-05 08:57:00", tz = "UTC")); expect_true(is.na(dam_parse_datetime("5 Xyz 26", "08:57:00")))
  expect_equal(dam_read_monitors(make_dam(crlf = FALSE), "Mon1")[[1]]$counts, raw$counts)
  f <- tempfile(); writeLines(c("a", "b"), f); expect_error(dam_read_monitors(f), "not a TriKinetics")
})

test_that("the light sensor gives the light onset (full hour)", {
  raws <- dam_read_monitors(make_dam(lights_on = 6)); lt <- dam_detect_lights(raws[[1]]); expect_equal(lt$on, 6); expect_equal(lt$off, 18)
  su <- dam_sr_default_setup(raws); expect_equal(su$onset, 6); expect_true(su$onset_detected); expect_equal(su$ldd, "LD")
  raws[[1]]$light[] <- 0L; expect_null(dam_detect_lights(raws[[1]])); expect_equal(dam_sr_default_setup(raws)$onset, 6)
})

test_that("a day is a calendar date and only whole days are analysed", {
  raws <- dam_read_monitors(make_dam(start = "2026-12-04 17:30:00", n_days = 6, trim = c(0, 0)))      # starts at 17:30 by shifting the clock
  d <- dam_cal_days(raws); expect_equal(d$Bins[2], 1440L); expect_true(d$Complete[2]); expect_false(d$Complete[1]); expect_false(d$Complete[nrow(d)])
  su <- dam_sr_default_setup(raws); expect_equal(su$ld, range(d$Date[d$Complete]))
  # overlapping LD and DD days are reported, not silently analysed
  raws <- dam_read_monitors(make_dam()); su <- setup_for(raws, dd = as.Date(c("2026-12-06", "2026-12-09")))
  D <- dam_sr_prepare(raws, dam_fill_conditions(dam_sr_flies(raws, su), c("A", "B"), 4), su); expect_match(D$checks$overlap, "overlap")
})

test_that("daily counts, dead flies and the per-condition summary equal plain loops", {
  p <- prep(); D <- p$D; raw <- p$raws[[1]]; dates <- sort(unique(as.Date(raw$time)))
  naive <- sapply(1:8, function(j) vapply(dates, function(dt) sum(raw$counts[as.Date(raw$time) == dt, j]), 0))
  expect_equal(unname(D$abd[, 1:8]), unname(naive)); expect_equal(nrow(D$abd), 6L)
  # channels 9 to 32 are empty: dead, and left out because they have no condition
  expect_equal(nrow(D$flies), 8L); expect_equal(sort(D$dead), character())
  fl <- p$fl; expect_equal(sum(fl$Use), 8L); expect_equal(fl$Status[9], "no activity")
  g <- dam_sr_general_summary(D); expect_equal(g$N_of_alive_flies, rep(4L, 4)); expect_equal(g$N_of_dead_flies, rep(0L, 4))
  a <- g[g$Condition == "A" & g$Light_cycle == "LD", ]; perfly <- colMeans(naive[1:3, 1:4])
  expect_equal(a$Mean, mean(perfly)); expect_equal(a$SD, stats::sd(perfly)); expect_equal(a$SEM, stats::sd(perfly) / 2)
  # a fly that stops being active is dead; a condition keeps counting it as a fly
  q <- prep(make_dam(scale = c(1, 1, 1, 0.001, rep(0.6, 4), rep(0, 24)))); expect_equal(q$fl$Use[4], FALSE); expect_equal(dam_sr_general_summary(q$D)$N_of_dead_flies[1], 1L)
  expect_match(q$fl$Status[4], "dead or inactive|no activity")
})

test_that("zeitgeber time is 0 at light onset; day is the first 12 h; day/night and ratio pair each fly's own values", {
  p <- prep(); D <- p$D
  expect_equal(dam_sr_matrix(p$raws, p$su)$zt[which(format(D$time, "%H:%M") == "06:00")[1]], 0); expect_equal(D$zt[which(format(D$time, "%H:%M") == "05:59")[1]], 1439)
  ind <- dam_sr_day_night(D, "activity"); ld <- which(D$cycle == "LD"); ph <- ifelse(D$zt[ld] < 720, "Day", "Night")
  expect_equal(ind$value[ind$Fly == D$flies$Fly[1] & ind$Light_status == "Day"], sum(D$counts[ld, 1][ph == "Day"]) / 3)
  nd <- dam_sr_night_day_ratio(D); f1 <- nd$per_fly[nd$per_fly$Fly == D$flies$Fly[2], ]
  expect_equal(f1$Night_Day_activity_ratio, sum(D$counts[ld, 2][ph == "Night"]) / sum(D$counts[ld, 2][ph == "Day"]))
})

test_that("sleep: ShinyR-DAM's 5-minute window and the Hendricks/Shaw rule differ by 4 minutes per bout", {
  cnt <- c(rep(1, 3), rep(0, 12), 2, 2, rep(0, 6), 1, rep(0, 4), 3)               # runs of 12, 6 and 4 zeros
  D <- list(counts = matrix(cnt, ncol = 1), freq = 1)
  win <- dam_sr_sleep(D, "window"); run <- dam_sr_sleep(D, "run")
  expect_equal(sum(win, na.rm = TRUE), (12 - 4) + (6 - 4)); expect_equal(sum(run, na.rm = TRUE), 12 + 6)
  expect_true(all(is.na(win[(length(cnt) - 3):length(cnt)])))                      # no 5-min window left at the end of the record
  naive <- vapply(1:(length(cnt) - 4), function(i) as.numeric(all(cnt[i:(i + 4)] == 0)), 0); expect_equal(win[seq_along(naive)], naive)
  expect_equal(sum(dam_sr_sleep(list(counts = matrix(c(0, 0, 3, 0), ncol = 1), freq = 5), "run")), 3)   # 5-min readings: each empty reading is 5 min
})

test_that("activity and sleep profiles, bouts and minutes equal plain loops", {
  p <- prep(); D <- p$D; S <- dam_sr_sleep(D, "window"); ld <- which(D$cycle == "LD"); fa <- which(D$flies$Condition == "A")
  pr <- dam_sr_activity_profile(D, 30); a <- pr[pr$Condition == "A", ]; expect_equal(nrow(a), 48L)
  tod <- D$tod[ld]; raw30 <- sapply(sort(unique(tod)), function(t) mean(D$counts[ld[tod == t], fa]))
  expect_equal(a$binned_mean, vapply(seq(1, 1440, by = 30), function(i) mean(raw30[i:(i + 29)]), 0))
  v <- as.vector(D$counts[ld[tod == sort(unique(tod))[1]], fa]); expect_equal(a$mean[1], mean(v)); expect_equal(a$sem[1], stats::sd(v) / sqrt(length(v)))
  sp <- dam_sr_sleep_phase(D, S); j <- 1; s1 <- S[ld, j]; day <- D$zt[ld] < 720
  expect_equal(sp$per_fly$value[sp$per_fly$Fly == D$flies$Fly[j] & sp$per_fly$Light_status == "Day"], mean(s1[day], na.rm = TRUE))
  B <- dam_sr_bouts(D, S); rl <- rle(s1[!is.na(s1)]); bf <- B$per_fly[B$per_fly$Fly == D$flies$Fly[j] & B$per_fly$Bout_type == "sleep", ]
  expect_equal(bf$Mean_bout_length, mean(rl$lengths[rl$values == 1])); expect_equal(bf$Bout_number, sum(rl$values == 1) / 3)
  expect_equal(bf$Total_min_per_day, sum(s1 == 1, na.rm = TRUE) / 3)
  bt <- B$per_fly[B$per_fly$Fly == D$flies$Fly[j], ]; expect_equal(sum(bt$Total_min_per_day), sum(!is.na(s1)) / 3)     # sleep + awake minutes are the whole record
})

test_that("circadian period: ShinyR-DAM's chi-square and its significance rule", {
  p <- prep(make_dam(n_days = 9), dd = as.Date(c("2026-12-07", "2026-12-12"))); D <- p$D; P <- dam_sr_periodogram(D, c(16, 32), 0.5, 1)    # 6 days of DD
  dd <- which(D$cycle == "DD"); x <- D$counts[dd, 1]
  pg <- droso_chisq_periodogram(x, bin_min = 1, p_min = 16, p_max = 32, step_h = 0.5)       # Plotwise's verified Sokolove-Bushell
  # ShinyR-DAM's Qp (from the xsp package) divides by the variance of the whole record, so it equals the classic value
  # only when the record is a whole number of periods (here 18 h and 24 h fit the 144 h of DD exactly)
  f1 <- P$all[P$all$Fly == D$flies$Fly[1], ]; whole <- f1$Period %in% c(18, 24); expect_equal(f1$Qp.act[whole], pg$Power[whole], tolerance = 1e-10)
  expect_equal(f1$Qp.sig, stats::qchisq(0.99^(1 / 33), round(f1$Period * 60)))
  pk <- P$peaks; expect_true(all(pk$Act_Sig_ratio > 1))
  expect_lt(mean(abs(pk$Period[grepl("ch[1-4]$", pk$Fly)] - 24)), 0.6)                     # flies with a 24 h rhythm
  expect_gt(stats::median(pk$Period[grepl("ch[5-8]$", pk$Fly)]), stats::median(pk$Period[grepl("ch[1-4]$", pk$Fly)]) + 1)   # flies with a longer free-running period
  expect_equal(P$summary$N_of_rhythmic_flies, as.integer(table(pk$Condition))); expect_equal(nrow(dam_sr_periodogram(D, c(16, 32), 0.5, 1e6)$peaks), 0L)
  expect_error(dam_sr_periodogram(prep(make_dam(), ldd = "LD")$D, c(16, 32)), "two DD days")
})

test_that("conditions over consecutive channels, several monitors, order, and reading intervals", {
  raws <- dam_read_monitors(c(make_dam(seed = 1), make_dam(seed = 2)), c("M", "M")); expect_equal(vapply(raws, `[[`, "", "name"), c("M", "M_1"))
  su <- setup_for(raws); fl <- dam_sr_flies(raws, su); expect_equal(nrow(fl), 64L)
  f2 <- dam_fill_conditions(fl, c("X", "Y"), 32); expect_equal(unique(f2$Condition[f2$Monitor == "M"]), "X"); expect_equal(unique(f2$Condition[f2$Monitor == "M_1"]), "Y")
  f3 <- dam_fill_conditions(fl, c("X", "", "Y"), c(10, 5, 20)); expect_equal(as.vector(table(f3$Condition)), c(34L, 10L, 20L)); expect_equal(f3$Condition[c(10, 11, 30, 31)], c("X", "Y", "Y", ""))   # uneven groups; a row with a blank name is dropped
  D <- dam_sr_prepare(raws, f2, su); expect_equal(sort(unique(as.character(D$flies$Condition))), c("X", "Y")); expect_equal(anyDuplicated(D$flies$Fly), 0L)
  lines <- readLines(make_dam()); fa <- tempfile(fileext = ".txt"); writeLines(lines[seq(1, length(lines), by = 5)], fa)
  expect_error(dam_read_monitors(c(make_dam(), fa)), "different reading intervals")
})

test_that("every ShinyR-DAM view draws, and its Graph-editor hand-off is a valid table", {
  p <- prep(); D <- p$D; S <- dam_sr_sleep(D, "window"); P <- dam_sr_periodogram(D, c(16, 32), 0.5, 1)
  for (k in setdiff(unlist(DAM_SR_VIEWS), "actogram_dead")) {     # this fixture has no dead flies (tested below)
    g <- plot_dam_sr(k, D, S, P); expect_true(inherits(g, "ggplot"), info = k)
    expect_silent(suppressWarnings(ggplot2::ggplot_build(g)))
    h <- dam_sr_handoff(k, D, S, P)
    expect_false(is.null(h), info = k); expect_length(validate_table(h$tbl), 0)
    expect_true(inherits(suppressWarnings(build_plot(h$tbl, utils::modifyList(default_spec(h$tbl$type), h$spec))), "ggplot"), info = k)
  }
  lay <- dam_sr_layout(D); expect_equal(sum(lay$Flies), nrow(D$flies)); expect_equal(sum(lay$Alive) + sum(lay$Dead), nrow(D$flies))
  expect_error(plot_dam_sr("actogram_dead", D, S, P), "no dead flies")
  Dld <- prep(ldd = "LD")$D; expect_error(plot_dam_sr("act_bar_DD", Dld, S), "needs DD days"); expect_equal(rownames(lay), as.character(seq_len(nrow(lay))))
  # the Graph page draws a profile the way the module does: mean line with a shaded error band, no individual flies
  h <- dam_sr_handoff("sleep_profile", D, S, P); expect_true(h$spec$rm_band); expect_equal(h$spec$error, "sem")
  g <- build_plot(h$tbl, utils::modifyList(default_spec(h$tbl$type), h$spec)); gl <- vapply(g$layers, function(l) class(l$geom)[1], "")
  expect_true("GeomRibbon" %in% gl); expect_false("GeomErrorbar" %in% gl); expect_false("GeomPoint" %in% gl); expect_equal(sum(gl == "GeomLine"), 1L)
  code <- plot_script(h$tbl, utils::modifyList(default_spec(h$tbl$type), h$spec)); expect_true(grepl("geom_ribbon", code)); expect_false(grepl("geom_errorbar", code))
  sc <- tempfile(fileext = ".R"); writeLines(code, sc); expect_silent(suppressWarnings(suppressMessages(src_tmp(sc))))
  # a density view opens as overlaid density curves (not a violin): same baseline, density units, same script
  hd <- dam_sr_handoff("act_density_LD", D, S, P); expect_equal(hd$spec$graph_type, "ridgeline"); expect_true(hd$spec$ridge_overlay)
  gd <- build_plot(hd$tbl, utils::modifyList(default_spec(hd$tbl$type), hd$spec)); pd <- ggplot2::ggplot_build(gd)$data[[1L]]
  expect_equal(min(pd$y), 0); expect_equal(gd$labels$y, "Density")
  ref <- stats::density(hd$tbl$data[[1L]][is.finite(hd$tbl$data[[1L]])]); expect_equal(max(pd$y[pd$group == 1L]), max(ref$y), tolerance = 1e-8)
  cd <- plot_script(hd$tbl, utils::modifyList(default_spec(hd$tbl$type), hd$spec)); sc2 <- tempfile(fileext = ".R"); writeLines(cd, sc2)
  expect_silent(suppressWarnings(suppressMessages(src_tmp(sc2))))
  # options: separate panels, clock time, single actogram, median
  expect_s3_class(plot_dam_sr("act_profile", D, S, P, list(panels = "separate", xscale = "Clock", sem = FALSE)), "ggplot")
  expect_s3_class(plot_dam_sr("actogram", D, S, P, list(double = FALSE, stat = "median", bin = 10)), "ggplot")
  # the long table for Plotwise's own tests runs through run_droso_dam
  r <- run_droso_dam(dam_long(D, S)); expect_equal(sort(r$groups), c("A", "B")); expect_true(grepl("ShinyR-DAM", dam_sr_text(p$raws, D)))
})

test_that("a loaded file starts as one condition with every fly, and the example is only a synthetic file you ask for", {
  fl <- dam_sr_flies(dam_read_monitors(make_dam(), "M"), setup_for(NULL)); f1 <- dam_fill_conditions(fl, "Condition 1", nrow(fl))
  expect_equal(unique(f1$Condition), "Condition 1"); expect_equal(nrow(f1), 32L)
})

test_that("the built-in example is a synthetic monitor that goes through the same engine", {
  raws <- dam_example_raws(); d <- DAM_EXAMPLE_START + 0:7
  su <- list(ldd = "Both", ld = d[c(1, 4)], dd = d[c(5, 8)], onset = 8, onset_detected = TRUE, light_hours = 12, dead_threshold = 50)
  fl <- dam_fill_conditions(dam_sr_flies(raws, su), c("Control", "Short-period", "Long-period"), c(10, 10, 10)); D <- dam_sr_prepare(raws, fl, su)
  expect_equal(nrow(D$flies), 30L); expect_equal(length(D$dead), 2L); expect_equal(dam_example_raws(), raws)            # seeded: the same every time
  expect_equal(format(DAM_EXAMPLE_START), "2025-05-12"); expect_equal(dam_detect_lights(raws[[1]])$on, 8)
  P <- dam_sr_periodogram(D, c(16, 32), 0.5, 1); m <- tapply(P$peaks$Period, P$peaks$Condition, stats::median)
  expect_lt(abs(m[["Control"]] - 24), 1); expect_lt(abs(m[["Short-period"]] - 22), 1.5); expect_lt(abs(m[["Long-period"]] - 26), 1.5)
  expect_gt(max(dam_sr_summary_by_fly(D)$mean_value), 100)
  expect_false(any(c("HSD10", "HSD30") %in% levels(D$flies$Condition)))                                                 # nothing taken from a real experiment
})

test_that("the ridgeline and trajectories graphs are unchanged unless their new options are on", {
  tb <- example_table("plantgrowth"); sp <- default_spec("column")
  g0 <- build_plot(tb, utils::modifyList(sp, list(graph_type = "ridgeline"))); d0 <- ggplot2::ggplot_build(g0)$data[[1L]]
  expect_false(isTRUE(sp$ridge_overlay)); expect_gte(min(d0$y), 1)                                  # stacked: each group on its own baseline
  g1 <- build_plot(tb, utils::modifyList(sp, list(graph_type = "ridgeline", ridge_overlay = TRUE))); expect_equal(min(ggplot2::ggplot_build(g1)$data[[1L]]$y), 0)
  tr <- example_table("chick_mixed"); st <- default_spec(tr$type); expect_false(isTRUE(st$rm_band))
  l0 <- vapply(build_plot(tr, utils::modifyList(st, list(graph_type = "rm_spaghetti")))$layers, function(l) class(l$geom)[1], "")
  expect_true(all(c("GeomLine", "GeomPoint", "GeomErrorbar") %in% l0)); expect_false("GeomRibbon" %in% l0)
})

test_that("grouped hand-offs keep the module's grouping: conditions along the axis, Day/Night or Sleep/Activity side by side", {
  p <- prep(); D <- p$D; S <- dam_sr_sleep(D, "window"); lv <- levels(D$flies$Condition)
  chk <- function(h, x_levels, g_levels) { d <- h$tbl$data; expect_equal(h$tbl$type, "grouped"); expect_equal(names(d)[1], "Condition"); expect_equal(unique(d[[1]]), x_levels); expect_equal(unique(d[[2]]), g_levels) }
  h <- dam_sr_handoff("act_daynight", D, S); chk(h, lv, c("Day", "Night")); expect_equal(h$spec$graph_type, "grouped_bar")
  cp <- dam_sr_condition_phase(D, dam_sr_day_night(D, "activity"))                                         # the numbers the module plot draws
  for (cn in lv) for (ph in c("Day", "Night")) { d <- h$tbl$data; expect_equal(mean(d$Value[d$Condition == cn & d[[2]] == ph]), cp$Mean[cp$Condition == cn & cp$Light_status == ph]) }
  chk(dam_sr_handoff("sleep_act_len", D, S), lv, c("Sleep", "Activity"))
  r <- dam_sr_handoff("sleep_act_ratio", D, S); expect_equal(r$tbl$type, "column"); expect_equal(r$spec$graph_type, "bar")
  b <- dam_sr_bouts(D, S)$lengths_and_ratio; expect_equal(unname(vapply(r$tbl$data, mean, 0, na.rm = TRUE)), b$activity_to_sleep.Mean)
  bd <- dam_sr_handoff("act_by_day", D, S); expect_false("Subject" %in% names(bd$tbl$data)); expect_equal(unique(bd$tbl$data[[2]]), lv); expect_false(bd$spec$show_points)
  dd <- dam_sr_by_date(D); gd <- bd$tbl$data; expect_equal(mean(gd$Value[gd[[2]] == lv[1] & gd$Date == format(sort(unique(D$date))[1])]), dd$mean[dd$Condition == lv[1]][1])
  for (hh in list(h, r, bd)) expect_s3_class(suppressWarnings(build_plot(hh$tbl, utils::modifyList(default_spec(hh$tbl$type), hh$spec))), "ggplot")
})

test_that("swapping the two factors of a grouped table", {
  tb <- example_table("chick_mixed"); expect_equal(tb$type, "grouped")
  sw <- swap_grouped_factors(tb); a <- grouped_long(tb); b <- grouped_long(sw)
  expect_equal(names(sw$data)[1:2], names(tb$data)[2:1]); expect_equal(as.character(b$A), as.character(a$B)); expect_equal(as.character(b$B), as.character(a$A)); expect_equal(b$value, a$value)
  expect_equal(swap_grouped_factors(sw)$data, tb$data)                                          # swapping twice is the identity
  expect_s3_class(build_plot(sw, utils::modifyList(default_spec("grouped"), list(graph_type = "grouped_bar"))), "ggplot")
  expect_error(swap_grouped_factors(example_table("plantgrowth")), "grouped table")
  tb$level_order <- c("x"); expect_null(swap_grouped_factors(tb)$level_order)
})

test_that("every ShinyR-DAM view opens in the Graph editor, with the module's numbers", {
  p <- prep(make_dam(n_days = 9), dd = as.Date(c("2026-12-07", "2026-12-12"))); D <- p$D; S <- dam_sr_sleep(D, "window"); P <- dam_sr_periodogram(D, c(16, 32), 0.5, 1)
  A <- dam_sr_actogram(D, 5); h <- dam_sr_handoff("actogram", D, S, P); d <- h$tbl$data
  expect_equal(h$spec$graph_type, "actogram"); expect_equal(nrow(d), nrow(A)); expect_equal(sum(d[[3]]), round(sum(A$binned_mean), 0), tolerance = 1e-3)      # the same ribbons
  expect_equal(names(d)[c(1, 2, 4)], c("Time of day (h)", "Condition", "Day")); expect_equal(unique(d$Condition), levels(D$flies$Condition))
  g <- build_plot(h$tbl, utils::modifyList(default_spec("grouped"), h$spec)); gb <- ggplot2::ggplot_build(g); expect_equal(length(unique(gb$layout$layout$PANEL)), length(unique(d$Day)) * length(unique(d$Condition)))
  expect_true(all(h$spec$actogram_double, !isTRUE(h$spec$actogram_one_colour)))
  ha <- dam_sr_handoff("actogram_alive", D, S, P); expect_true(ha$spec$actogram_one_colour); expect_lte(length(unique(ha$tbl$data$Fly)), 12L)
  hp <- dam_sr_handoff("act_profile_days", D, S, P); expect_true(hp$spec$rm_band); expect_equal(max(hp$tbl$data[[1]]), (length(unique(D$date)) * 24) - 0.5, tolerance = 0.6)
  hi <- dam_sr_handoff("periodogram_ind", D, S, P); expect_equal(hi$tbl$type, "xy"); expect_equal(ncol(hi$tbl$data) - 1L, length(unique(P$peaks$Fly)))
  sc <- plot_script(h$tbl, utils::modifyList(default_spec("grouped"), h$spec)); f <- tempfile(fileext = ".R"); writeLines(sc, f); expect_silent(suppressWarnings(suppressMessages(src_tmp(f))))   # the exported script draws it
  # actogram options: single plot, one colour, a cap
  g1 <- build_plot(h$tbl, utils::modifyList(default_spec("grouped"), c(h$spec, list(actogram_double = FALSE, actogram_ymax = 2)))); expect_s3_class(g1, "ggplot")
  expect_error(build_plot(example_table("toothgrowth"), list(graph_type = "actogram")), "Day")       # a grouped table without the day column says what is missing
})

test_that("the views are split between the sleep & circadian page and the locomotor activity workflow", {
  a <- unlist(DAM_SR_VIEWS_ACT); sl <- unlist(DAM_SR_VIEWS_SLEEP)
  expect_setequal(unname(c(a, sl)), unname(unlist(DAM_SR_VIEWS))); expect_length(intersect(a, sl), 0L)
  expect_true(all(grepl("^act_", a))); expect_false(any(grepl("^act_", sl)))                         # nothing about plain locomotion on the sleep page
  expect_true(all(DAM_SR_TAB_DEFAULT[c("sleep", "actograms", "period")] %in% sl)); expect_true(all(DAM_SR_TAB_DEFAULT[c("daily", "profiles")] %in% a))
  expect_true(all(DAM_SR_CSV_SLEEP %in% DAM_SR_CSV) && all(DAM_SR_CSV_ACT %in% DAM_SR_CSV))
})

test_that("every CSV download name is a table the Excel export also holds", {
  expect_equal(anyDuplicated(unname(DAM_SR_CSV)), 0L); expect_true(all(c("Fly_Layout", "Alive_flies", "Daily_summary", "Period_peaks") %in% DAM_SR_CSV))
})

test_that("the Data page importer no longer chokes on repeated column names", {
  f <- tempfile(fileext = ".csv"); writeLines(c("Control,Control,Drug", "1,2,3", "4,5,6"), f)
  expect_equal(names(read_import(f, "x.csv", "column")), c("Control", "Control 1", "Drug"))
})
