for (f in list.files(file.path("..", "..", "R"), full.names = TRUE, pattern = "[.]R$")) {
  if (!startsWith(basename(f), "._")) source(f)
}
options(plotwise.root = normalizePath(file.path("..", "..")))

test_that("Lifespan engine: weighted log-rank parity with survival::survdiff, Boschloo Wang-Allison & Gompertz MLE", {
  df_l <- drosophila_example("lifespan")
  prep <- droso_expand_lifespan(df_l)
  expect_true(nrow(prep$indiv) == 225L)

  # Exact parity between droso_weighted_logrank("logrank") and survival::survdiff(rho = 0)
  wl_lr <- droso_weighted_logrank(prep$indiv$time, prep$indiv$event, prep$indiv$group, weight = "logrank")
  sd_ref <- survival::survdiff(survival::Surv(time, event) ~ group, data = prep$indiv, rho = 0)
  expect_equal(wl_lr$chisq, unname(sd_ref$chisq), tolerance = 1e-6)
  expect_equal(wl_lr$df, 2L)
  expect_true(wl_lr$p < 1e-4)

  # Early / intermediate / late weighted log-rank variants
  for (wt in c("gehan", "tarone_ware", "fleming_late")) {
    w_res <- droso_weighted_logrank(prep$indiv$time, prep$indiv$event, prep$indiv$group, weight = wt)
    expect_true(is.finite(w_res$chisq) && w_res$chisq > 0 && is.finite(w_res$p))
  }

  # Boschloo's unconditional exact test: reference values from Exact::exact.test(method = "boschloo")
  # (Exact 3.3; computed 25 Nov 2026). Boschloo's p is never larger than Fisher's and is usually smaller.
  boschloo_ref <- list(c(0, 75, 9, 65, 0.00107842936), c(3, 10, 1, 20, 0.2133147056), c(7, 13, 2, 18, 0.080746945),
                       c(30, 44, 29, 86, 0.03189772624), c(5, 0, 0, 5, 0.001953125))
  for (r in boschloo_ref) {
    pb <- droso_boschloo_2x2(r[1], r[2], r[3], r[4])
    pf <- stats::fisher.test(matrix(r[1:4], 2L, byrow = TRUE))$p.value
    expect_equal(as.numeric(pb), r[5], tolerance = 1e-5)
    expect_lt(as.numeric(pb), pf)
  }
  expect_equal(as.numeric(droso_boschloo_2x2(1, 9, 1, 9)), 1)
  big <- droso_boschloo_2x2(300, 10, 280, 30)   # > 500 flies: Fisher fallback, labelled as such
  expect_identical(attr(big, "method"), "fisher")

  # Full lifespan run + starvation run
  res <- expect_no_warning(run_droso_lifespan(df_l, weight = "tarone_ware", max_pct = 0.90))
  expect_true(res$summary$Median[res$summary$Group == "Dietary_Restriction"] > res$summary$Median[res$summary$Group == "Control"])
  expect_true(res$summary$Median[res$summary$Group == "Stress_Sensitive"] < res$summary$Median[res$summary$Group == "Control"])
  expect_true(all(res$refs %in% names(REFS)))
  expect_true(all(c("wang2004", "boschloo1970", "han2016", "gompertz1825", "pletcher1999", "tarone1977", "linford2013") %in% res$refs))
  expect_true(all(is.finite(res$gompertz$b_Slope) & res$gompertz$b_Slope > 0))
  expect_true(all(is.finite(res$gompertz$MRDT) & res$gompertz$MRDT > 0))
  expect_true(nrow(res$max_lifespan) == 3L && all(is.finite(res$max_lifespan$Boschloo_p)))

  res_st <- expect_no_warning(run_droso_lifespan(drosophila_example("starvation"), weight = "gehan"))
  expect_true("gehan1965" %in% res_st$refs && res_st$omnibus$p_value < 0.01)
})

tempfile_lines <- function(lines) { f <- tempfile(fileext = ".txt"); writeLines(lines, f); f }
test_that("DAM 5-min sleep rule, Sokolove-Bushell chi-square & Lomb-Scargle periodograms work", {
  # Synthetic 42-col TriKinetics monitor lines (1-min bins across 40 minutes: Ch1 active, Ch2 20-min sleep bout)
  base_cols <- function(i, mm, c1, c2) {
    paste(c(i, "01 Jan 26", sprintf("08:%02d:00", mm), 1, rep(0, 6), c1, c2, rep(0, 30)), collapse = "\t")
  }
  lines <- vapply(0:39, function(m) {
    c1 <- if (m %% 2 == 0) 3 else 1
    c2 <- if (m < 10) 4 else if (m < 30) 0 else 2
    base_cols(m + 1, m, c1, c2)
  }, character(1))
  raw <- dam_read_monitors(tempfile_lines(lines), "Mon")
  expect_equal(ncol(raw[[1]]$counts), 32L); expect_equal(raw[[1]]$bin_min, 1)
  # the 5-minute rule on the same fixture: channel 2 is empty for 20 min (minutes 10 to 29), channel 1 never
  S <- dam_sr_sleep(list(counts = raw[[1]]$counts[, 1:2], freq = 1), "run")
  expect_equal(sum(S[, 2], na.rm = TRUE), 20); expect_equal(sum(S[, 1], na.rm = TRUE), 0)
  # Circadian LD+DD binned dataset period recovery: Control ~24.0 h vs Clock_Mutant ~26.5 h
  df_dam <- drosophila_example("dam_ld_dd")
  r_csq <- expect_no_warning(run_droso_dam(df_dam, period_method = "chisq", p_min = 16, p_max = 32))
  tau_c <- r_csq$summary$Tau_h_mean[r_csq$summary$Group == "Control"]
  tau_m <- r_csq$summary$Tau_h_mean[r_csq$summary$Group == "Clock_Mutant"]
  expect_equal(tau_c, 24.0, tolerance = 0.6)
  expect_equal(tau_m, 26.5, tolerance = 0.8)
  expect_true(r_csq$summary$Total_Sleep_mean[r_csq$summary$Group == "Control"] > r_csq$summary$Total_Sleep_mean[r_csq$summary$Group == "Clock_Mutant"])
  expect_true(all(c("shaw2000", "hendricks2000", "harrisingh2007", "sokolove1978", "cichewicz2018", "geissmann2019") %in% r_csq$refs))

  # Sokolove & Bushell (1978): Qp = K N sum (M_h - M)^2 / sum (X_i - M)^2 ~ chi-square(P - 1) under no rhythm
  qp_ref <- function(x, P) { K <- floor(length(x) / P); x <- x[seq_len(K * P)]; M <- mean(x)
    Mh <- colMeans(matrix(x, nrow = K, ncol = P, byrow = TRUE)); K * length(x) * sum((Mh - M)^2) / sum((x - M)^2) }
  set.seed(7); xs <- rpois(480, 20 + 10 * cos(2 * pi * seq(0, by = 0.5, length.out = 480) / 24))
  pg <- droso_chisq_periodogram(xs, bin_min = 30, p_min = 16, p_max = 32, step_h = 0.5)
  for (P in c(20, 24, 31)) expect_equal(pg$Power[pg$Period_h == P], qp_ref(xs, P * 2), tolerance = 1e-10)
  expect_equal(pg$Period_h[which.max(pg$Power)], 24)
  # calibration: arrhythmic noise is called rhythmic about alpha of the time, not always
  set.seed(11)
  fp <- mean(replicate(200, { pn <- droso_chisq_periodogram(rpois(480, 20), bin_min = 30); any(pn$Power > pn$Threshold) }))
  expect_lt(fp, 0.12)
  expect_true(all(r_csq$fly_metrics$Rhythmic))

  r_ls <- expect_no_warning(run_droso_dam(df_dam, period_method = "lomb_scargle", p_min = 16, p_max = 32))
  expect_true(all(r_ls$summary$Pct_Rhythmic == 100))
  expect_equal(r_ls$summary$Tau_h_mean[r_ls$summary$Group == "Control"], 24.0, tolerance = 0.6)
  expect_equal(r_ls$summary$Tau_h_mean[r_ls$summary$Group == "Clock_Mutant"], 26.5, tolerance = 0.8)
  expect_true(all(c("lomb1976", "scargle1982", "ruf1999") %in% r_ls$refs))
  expect_true(all(r_ls$refs %in% names(REFS)))
})

test_that("Locomotion, CAFE, T-maze, Courtship, CCRT, Dev, Fecundity, Smurf & Fly Genetics engines compute accurately", {
  # Climbing / RING
  r_cl <- expect_no_warning(run_droso_climbing(drosophila_example("climbing"), metric = "pct_passed"))
  expect_true(r_cl$a50$A50_Days[r_cl$a50$Group == "Neurodegen_Model"] < r_cl$a50$A50_Days[r_cl$a50$Group == "Control"])
  expect_true("gargano2005" %in% r_cl$refs && all(r_cl$refs %in% names(REFS)))

  # CAFE blank subtraction & preference
  r_cf <- expect_no_warning(run_droso_cafe(drosophila_example("cafe")))
  expect_false("Evap_Blank" %in% levels(r_cf$data$Group))
  expect_true(r_cf$summary$Daily_uL_Fly_Mean[r_cf$summary$Group == "Starved_24h"] >
                r_cf$summary$Daily_uL_Fly_Mean[r_cf$summary$Group == "Control"])
  expect_true(isTRUE(r_cf$has_choice) && all(c("ja2007", "diegelmann2017") %in% r_cf$refs))

  # T-maze reciprocal PI vs 0
  r_tm <- expect_no_warning(run_droso_tmaze(drosophila_example("tmaze")))
  expect_true(r_tm$summary$Mean_PI[r_tm$summary$Group == "Control_WT"] > 0.65)
  expect_true(r_tm$summary$p_adj_Holm[r_tm$summary$Group == "Control_WT"] < 1e-4)
  expect_true("tully1985" %in% r_tm$refs)

  # Courtship CI, LI & Copulation latency
  r_cs <- expect_no_warning(run_droso_courtship(drosophila_example("courtship"), n_boot = 300L))
  expect_true(r_cs$learning$Learning_Index[r_cs$learning$Group == "Control_WT"] >
                r_cs$learning$Learning_Index[r_cs$learning$Group == "Memory_Mutant"])
  expect_true(all(c("siegel1979", "kamyshev1999") %in% r_cs$refs))

  # Chill coma recovery time
  r_cc <- expect_no_warning(run_droso_ccrt(drosophila_example("ccrt")))
  expect_true(r_cc$tests$p_value[1] < 1e-4)
  expect_true(r_cc$summary$Median_Recovery_Min[r_cc$summary$Group == "Cold_Acclimated"] <
                r_cc$summary$Median_Recovery_Min[r_cc$summary$Group == "Tropical_Line"])
  expect_true("david1998" %in% r_cc$refs)

  # Development T50 & sex ratio
  r_dv <- expect_no_warning(run_droso_dev(drosophila_example("development")))
  expect_true(r_dv$summary$T50_Ecl_Mean_h[r_dv$summary$Group == "Developmental_Delay"] >
                r_dv$summary$T50_Ecl_Mean_h[r_dv$summary$Group == "Control"] + 15)
  expect_true(all(r_dv$refs %in% names(REFS)))

  # Fecundity AUC & hatchability
  r_fc <- expect_no_warning(run_droso_fecundity(drosophila_example("fecundity")))
  expect_true(r_fc$summary$Cumulative_AUC_Mean[r_fc$summary$Group == "Control"] >
                r_fc$summary$Cumulative_AUC_Mean[r_fc$summary$Group == "Mutant_Oogenesis"])
  expect_true(r_fc$summary$Hatchability_pct[r_fc$summary$Group == "Control"] > 80)

  # Smurf gut barrier & S50
  r_sm <- expect_no_warning(run_droso_smurf(drosophila_example("smurf")))
  expect_true(r_sm$summary$S50_Days[r_sm$summary$Group == "Barrier_Loss_Model"] <
                r_sm$summary$S50_Days[r_sm$summary$Group == "Gut_Rescue"])
  expect_true(r_sm$tests$p_value[1] < 1e-4 && all(c("rera2012", "martins2018") %in% r_sm$refs))

  # Balancer cross viability
  r_vb <- expect_no_warning(run_droso_viability(drosophila_example("cross_viability")))
  expect_equal(r_vb$summary$Rel_Viability_pct[2], 100 * (118 / 1) / (412 / 2), tolerance = 1e-6)
  expect_true(r_vb$tests$p_value[1] < 1e-4)

  # 3-point recombination: sc ec cv with exact interference I = 1 - CoC > 0
  r_rc <- expect_no_warning(run_droso_recomb(drosophila_example("cross_recomb")))
  expect_equal(r_rc$summary$Middle_Locus, "ec")
  expect_equal(r_rc$summary$Gene_Order, "sc - ec - cv")
  expect_equal(r_rc$summary$Total_N, 1000)
  expect_equal(r_rc$summary$Observed_DCO, 9)
  expect_true(r_rc$intervals$Kosambi_cM[3] > r_rc$intervals$Sturtevant_cM[3])
  expect_true(r_rc$intervals$Haldane_cM[3] > r_rc$intervals$Kosambi_cM[3])
  expect_true(r_rc$summary$Interference > 0.3 && r_rc$summary$Interference < 0.7)
  expect_true(all(c("sturtevant1913", "muller1916", "haldane1919", "kosambi1943") %in% r_rc$refs))
})

test_that("Every Drosophila plot reflects colour, shape, axis limits and titles via ggplot_build() with zero warnings", {
  expect_droso_editable <- function(mk_plot, col_keys, xlim, ylim, check_shape = TRUE, discrete_x = FALSE) {
    cm <- stats::setNames(rep("#7C3AED", length(col_keys)), col_keys)
    sp <- list(
      palette = "Classic", color_map = cm, point_shape = 17L, point_size = 3.0,
      line_width = 1.0, title = "Droso Edited Title", subtitle = "Sub",
      x_title = "Edited X", y_title = "Edited Y",
      x_min = xlim[1], x_max = xlim[2], y_min = ylim[1], y_max = ylim[2]
    )
    p <- expect_no_warning(mk_plot(sp))
    gb <- expect_no_warning(ggplot2::ggplot_build(p))
    expect_equal(p$labels$title, "Droso Edited Title")
    expect_equal(p$labels$x, "Edited X")
    expect_equal(p$labels$y, "Edited Y")
    all_cols <- unlist(lapply(gb$data, function(d) if ("colour" %in% names(d)) as.character(d$colour) else character()))
    expect_true("#7c3aed" %in% tolower(all_cols))
    if (check_shape) {
      all_sh <- unlist(lapply(gb$data, function(d) if ("shape" %in% names(d)) suppressWarnings(as.integer(d$shape)) else integer()))
      expect_true(17L %in% all_sh)
    }
    expect_equal(gb$layout$panel_scales_y[[1]]$limits, ylim)
    if (!discrete_x) expect_equal(gb$layout$panel_scales_x[[1]]$limits, xlim)
  }

  r_l <- run_droso_lifespan(drosophila_example("lifespan"))
  expect_droso_editable(function(sp) plot_droso_lifespan(r_l, view = "km", spec = sp), levels(r_l$indiv$group), c(0, 90), c(0, 105), check_shape = FALSE)
  expect_droso_editable(function(sp) plot_droso_lifespan(r_l, view = "mortality", spec = sp), levels(r_l$indiv$group), c(0, 90), c(-10, 0))
  expect_droso_editable(function(sp) plot_droso_lifespan(r_l, view = "max_lifespan", spec = sp), levels(r_l$indiv$group), c(0, 5), c(0, 90), discrete_x = TRUE)

  r_d <- run_droso_dam(drosophila_example("dam_ld_dd"))
  expect_droso_editable(function(sp) plot_droso_dam(r_d, view = "sleep_profile", spec = sp), r_d$groups, c(0, 24), c(0, 32))
  expect_droso_editable(function(sp) plot_droso_dam(r_d, view = "activity_profile", spec = sp), r_d$groups, c(0, 24), c(0, 40))
  expect_droso_editable(function(sp) plot_droso_dam(r_d, view = "actogram", spec = sp), r_d$groups, c(0, 48), c(-6, 1), check_shape = FALSE)
  expect_droso_editable(function(sp) plot_droso_dam(r_d, view = "periodogram", spec = sp), r_d$groups, c(16, 32), c(0, 4000))

  r_cl <- run_droso_climbing(drosophila_example("climbing"))
  expect_droso_editable(function(sp) plot_droso_climbing(r_cl, spec = sp), levels(r_cl$data$Group), c(0, 55), c(0, 105))

  r_cf <- run_droso_cafe(drosophila_example("cafe"))
  expect_droso_editable(function(sp) plot_droso_cafe(r_cf, view = "daily", spec = sp), levels(r_cf$data$Group), c(0, 4), c(0, 1))
  expect_droso_editable(function(sp) plot_droso_cafe(r_cf, view = "cumulative", spec = sp), levels(r_cf$data$Group), c(0, 4), c(0, 2))
  expect_droso_editable(function(sp) plot_droso_cafe(r_cf, view = "preference", spec = sp), levels(r_cf$data$Group), c(0, 4), c(-1, 1), discrete_x = TRUE)

  r_tm <- run_droso_tmaze(drosophila_example("tmaze"))
  expect_droso_editable(function(sp) plot_droso_tmaze(r_tm, spec = sp), levels(r_tm$data$Group), c(0, 4), c(-0.5, 1.0), discrete_x = TRUE)

  r_cs <- run_droso_courtship(drosophila_example("courtship"))
  expect_droso_editable(function(sp) plot_droso_courtship(r_cs, view = "ci", spec = sp), levels(r_cs$data$Series), c(0, 5), c(0, 1), discrete_x = TRUE)
  expect_droso_editable(function(sp) plot_droso_courtship(r_cs, view = "latency", spec = sp), levels(r_cs$data$Series), c(0, 620), c(0, 105), check_shape = FALSE)

  r_cc <- run_droso_ccrt(drosophila_example("ccrt"))
  expect_droso_editable(function(sp) plot_droso_ccrt(r_cc, spec = sp), levels(r_cc$data$Group), c(0, 65), c(0, 105), check_shape = FALSE)

  r_dv <- run_droso_dev(drosophila_example("development"))
  expect_droso_editable(function(sp) plot_droso_dev(r_dv, view = "timing", spec = sp), levels(r_dv$data$Group), c(90, 270), c(0, 105))
  expect_droso_editable(function(sp) plot_droso_dev(r_dv, view = "viability", spec = sp), levels(r_dv$data$Group), c(0, 4), c(0, 105), discrete_x = TRUE)

  r_fc <- run_droso_fecundity(drosophila_example("fecundity"))
  expect_droso_editable(function(sp) plot_droso_fecundity(r_fc, view = "daily", spec = sp), levels(r_fc$data$Group), c(0, 25), c(0, 45))
  expect_droso_editable(function(sp) plot_droso_fecundity(r_fc, view = "cumulative", spec = sp), levels(r_fc$data$Group), c(0, 25), c(0, 600))

  r_sm <- run_droso_smurf(drosophila_example("smurf"))
  expect_droso_editable(function(sp) plot_droso_smurf(r_sm, spec = sp), levels(r_sm$data$Group), c(5, 60), c(0, 105))

  r_vb <- run_droso_viability(drosophila_example("cross_viability"))
  expect_droso_editable(function(sp) plot_droso_viability(r_vb, spec = sp), c("Observed", "Expected"), c(0, 3), c(0, 500), check_shape = FALSE, discrete_x = TRUE)

  r_rc <- run_droso_recomb(drosophila_example("cross_recomb"))
  expect_droso_editable(function(sp) plot_droso_recomb(r_rc, spec = sp), c("Observed", "Fitted"), c(-5, 35), c(-0.5, 0.9))
})

test_that("Citation catalog covers all Drosophila MODULE_REFS and regenerates docs/REFERENCES.md cleanly", {
  expect_true(all(unlist(MODULE_REFS) %in% names(REFS)))
  md <- file.path("..", "..", "docs", "REFERENCES.md")
  skip_if_not(file.exists(md), "docs/REFERENCES.md is not part of the installed package")
  ref_md <- paste(readLines(md, warn = FALSE), collapse = "\n")
  for (key in c("wang2004", "boschloo1970", "han2016", "gompertz1825", "pletcher1999",
                "shaw2000", "hendricks2000", "sokolove1978", "ruf1999", "gargano2005",
                "ja2007", "tully1985", "siegel1979", "david1998", "rera2012",
                "sturtevant1913", "haldane1919", "kosambi1943")) {
    expect_match(ref_md, sub(".*doi:", "doi:", REFS[[key]]), fixed = TRUE, label = key)
  }
})

test_that("Shiny drosophila_server isolates per-tab styles, renders citations and launches templates cleanly", {
  ctx <- list(
    load_table = function(...) {},
    pin_plot   = function(...) {},
    apply_spec = function(...) {}
  )
  suppressWarnings(shiny::testServer(function(input, output, session) {
    dr <- drosophila_server(input, output, session, ctx)
  }, {
    session$setInputs(
      dr_tabs = "lifespan", dr_life_weight = "logrank", dr_life_view = "km",
      dr_life_pct = 90, dr_life_ci = TRUE, dr_life_censor = TRUE,
      drl_title = "Longevity Custom Title", drl_y_max = 105,
      drd_title = "", drb_title = "", drv_title = "", drc_title = "",
      dr_dam_view = "periodogram", dr_dam_period = "chisq", dr_dam_pmin = 16, dr_dam_pmax = 32,
      dr_beh_mode = "climbing", dr_climb_metric = "pct_passed",
      dr_cafe_view = "daily", dr_cafe_ul_mm = 0.15625, dr_court_view = "ci",
      dr_dev_mode = "smurf", dr_dev_view = "timing", dr_fec_view = "daily",
      dr_cross_mode = "recomb"
    )
    session$flushReact()

    expect_equal(dr$life_plot()$labels$title, "Longevity Custom Title")
    expect_identical(dr$get_drd_spec()$title, "")
    expect_identical(dr$get_drb_spec()$title, "")
    expect_identical(dr$get_drv_spec()$title, "")
    expect_identical(dr$get_drc_spec()$title, "")

    expect_match(output$dr_refs_lifespan$html, "10.1016/j.mad.2004.07.003", fixed = TRUE)
    expect_match(output$dr_refs_dam$html, "10.1126/science.287.5459.1834", fixed = TRUE)
    expect_match(output$dr_refs_behavior$html, "10.1016/j.exger.2005.02.005", fixed = TRUE)
    expect_match(output$dr_refs_dev$html, "10.1073/pnas.1215849110", fixed = TRUE)
    expect_match(output$dr_refs_cross$html, "10.1111/j.1469-1809.1943.tb02321.x", fixed = TRUE)
  }))

  # Integration check inside full app_server (template launch + quick jump)
  suppressWarnings(shiny::testServer(app_server, {
    session$setInputs(guide_on = TRUE, nav = "start", fmt_digits = "data", fmt_p_style = "graphpad", alpha = "0.05")
    session$flushReact()
    expect_no_error({
      session$setInputs(start_drosophila = 1)
      session$flushReact()
    })
    session$setInputs(dr_tpl_nested = 1)
    session$flushReact()
    expect_equal(rv$tbl$type, "nested")
    session$setInputs(dr_tpl_per = 1)
    session$flushReact()
    expect_equal(rv$tbl$type, "xy")
    session$setInputs(dr_tpl_long = 1)
    session$flushReact()
    expect_equal(rv$tbl$type, "grouped")
    session$setInputs(dr_tpl_paired = 1)
    session$flushReact()
    expect_equal(rv$tbl$type, "column")
    expect_true(isTRUE(rv$tbl$paired))
  }))
})

test_that("Drosophila reporting: sleep rule stated, extrapolation flagged, zero spread handled, cross labels", {
  d <- drosophila_example("dam_ld_dd")
  r <- run_droso_dam(d)
  expect_equal(r$sleep_rule, "imported"); expect_null(r$sleep_note)
  expect_match(r$methods_text, "sleep minutes supplied with the data")
  d$Sleep_min <- NULL; d$Sleep <- NULL
  rc <- run_droso_dam(d)
  expect_equal(rc$sleep_rule, "coarse"); expect_match(rc$sleep_note, "approximate")
  expect_match(rc$methods_text, "too coarse for the 5-minute immobility criterion")
  expect_false(grepl("were scored for sleep using the 5-minute", rc$methods_text))

  sm <- run_droso_smurf(drosophila_example("smurf"))$summary
  expect_match(sm$Note[sm$Group == "Gut_Rescue"], "Extrapolated: beyond the oldest age tested \\(55 d\\)")
  expect_equal(sm$Note[sm$Group == "Control"], "Within tested ages")
  expect_true(all(run_droso_climbing(drosophila_example("climbing"))$a50$Note == "Within tested ages"))
  expect_match(droso_age_note(3, c(5, 10, 20)), "before the youngest")

  gc <- droso_group_compare(c(1, 1, 1, 2, 3, 4, 5, 6, 7), rep(c("A", "B", "C"), each = 3), "T50")
  expect_match(gc$omnibus$Test, "no spread within A"); expect_true(is.na(gc$p))
  expect_true(is.finite(gc$omnibus$Nonparam_p))
  dv <- run_droso_dev(drosophila_example("development"))$tests
  expect_true(all(is.finite(dv$p_value)) && all(dv$Test == "Welch one-way ANOVA"))

  rc2 <- run_droso_recomb(drosophila_example("cross_recomb"))$intervals
  expect_match(rc2$Interval[3], "^Sum of intervals")
})
