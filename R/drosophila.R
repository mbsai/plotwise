# Drosophila Experimental Assays & Chronobiology Engine (Pure Shiny-free R) ----

DROSO_EXAMPLES <- c(
  "Lifespan vial tally (Control / DR / Stress)"          = "lifespan",
  "Starvation survival (hourly vial tally)"              = "starvation",
  "Sleep & circadian LD/DD (TriKinetics DAM binned)"     = "dam_ld_dd",
  "Climbing / RING age decline (vial assay)"             = "climbing",
  "CAFE capillary feeding & evaporation blank"           = "cafe",
  "T-maze olfactory / choice Preference Index"           = "tmaze",
  "Courtship conditioning (CI, Latency & Learning)"      = "courtship",
  "Chill coma recovery time (CCRT, censored)"            = "ccrt",
  "Developmental timing (Pupariation & Eclosion)"        = "development",
  "Fecundity & hatchability (Eggs / female / day)"       = "fecundity",
  "Smurf intestinal barrier aging assay (% Smurf)"       = "smurf",
  "Balancer cross viability & Mendelian fit"             = "cross_viability",
  "3-point testcross mapping (Haldane / Kosambi)"        = "cross_recomb",
  "Body weight & water content (tubes of 10 flies)"      = "body_weight",
  "Glucose, trehalose, glycogen & TAG (per protein)"     = "metabolites",
  "Y-maze spontaneous alternation (arm sequences)"       = "ymaze",
  "Open-field locomotion & centre time"                  = "openfield",
  "Bang sensitivity: seizure recovery (censored)"        = "bang",
  "Rough-eye degeneration score (0-4 per fly)"           = "eye_score"
)

# Return a bundled synthetic teaching dataset for a Drosophila workflow
drosophila_example <- function(id = "lifespan") {
  switch(id,
    lifespan = {
      days <- seq(2, 82, by = 2)
      mk_grp <- function(grp, med, slope) {
        out <- list()
        for (v in 1:3) {
          n_fly <- 25L
          set.seed(100L * match(grp, c("Control", "Dietary_Restriction", "Stress_Sensitive")) + v)
          # Gompertz-like event times
          u <- stats::runif(n_fly, 0.01, 0.995)
          t_ev <- med + log(log(1 / (1 - u)) / log(2)) / slope
          t_ev <- pmax(4, pmin(80, t_ev))
          cens_flag <- stats::rbinom(n_fly, 1, 0.04) == 1L
          bin_d <- vapply(t_ev, function(x) days[which.min(abs(days - x))], numeric(1))
          d_cnt <- vapply(days, function(dd) sum(!cens_flag & bin_d == dd), integer(1))
          c_cnt <- vapply(days, function(dd) sum(cens_flag & bin_d == dd), integer(1))
          keep <- (d_cnt + c_cnt) > 0L
          out[[v]] <- data.frame(
            Day = days[keep], Group = grp, Vial = paste0(substr(grp, 1, 3), "_V", v),
            Dead = d_cnt[keep], Censored = c_cnt[keep], stringsAsFactors = FALSE
          )
        }
        do.call(rbind, out)
      }
      rbind(
        mk_grp("Control", 50, 0.095),
        mk_grp("Dietary_Restriction", 64, 0.078),
        mk_grp("Stress_Sensitive", 32, 0.125)
      )
    },
    starvation = {
      hrs <- seq(8, 88, by = 4)
      mk_s <- function(grp, med, sd_h) {
        out <- list()
        for (v in 1:3) {
          set.seed(200L * match(grp, c("Control", "Resilient_Mutant", "Lean_Mutant")) + v)
          t_ev <- pmax(8, pmin(88, stats::rnorm(20L, mean = med, sd = sd_h)))
          bin_h <- vapply(t_ev, function(x) hrs[which.min(abs(hrs - x))], numeric(1))
          d_cnt <- vapply(hrs, function(hh) sum(bin_h == hh), integer(1))
          keep <- d_cnt > 0L
          out[[v]] <- data.frame(
            Hour = hrs[keep], Group = grp, Vial = paste0("St_", v),
            Dead = d_cnt[keep], Censored = 0L, stringsAsFactors = FALSE
          )
        }
        do.call(rbind, out)
      }
      rbind(
        mk_s("Control", 44, 7),
        mk_s("Resilient_Mutant", 62, 8),
        mk_s("Lean_Mutant", 26, 5)
      )
    },
    dam_ld_dd = {
      # 6 days (Days 1-2 LD, Days 3-6 DD) at 30-min resolution across 8 flies
      # Control tau = 24.0 h with morning/evening anticipation; Clock_Mutant tau = 26.5 h, fragmented sleep
      mk_fly <- function(fid, grp, tau, act_amp, sleep_base, seed) {
        set.seed(seed)
        hrs <- seq(0, 143.5, by = 0.5)
        day <- floor(hrs / 24) + 1L
        zt  <- hrs %% 24
        ph  <- ifelse(day <= 2L, "LD", "DD")
        lt  <- ifelse(ph == "LD" & zt < 12, 1L, 0L)
        # Continuous circadian phase across LD -> DD (no phase jump at CT0 on Day 3)
        cph <- ifelse(ph == "LD", zt / 24, ((hrs - 48) %% tau) / tau)
        morn <- exp(-((pmin(abs(cph - 0.0), 1 - abs(cph - 0.0)))^2) / (2 * 0.055^2))
        even <- exp(-((pmin(abs(cph - 0.5), 1 - abs(cph - 0.5)))^2) / (2 * 0.070^2))
        subj_day <- ifelse(cph <= 0.55, 0.45 * sin(pi * cph / 0.55), 0)
        subj_ngt <- ifelse(cph > 0.58 & cph < 0.90, if (grp == "Control") 0.12 else 0.25, 1.0)
        m_wt <- ifelse(ph == "LD", 0.90, 0.45)
        drive <- (0.12 + act_amp * (m_wt * morn + 1.15 * even + subj_day)) * subj_ngt
        if (grp == "Control") {
          # Clear anticipatory ramps in LD (ZT 21-24 and ZT 9-12)
          m_ant <- ifelse(ph == "LD" & zt >= 21, (zt - 21) / 3 * 0.65, 0)
          e_ant <- ifelse(ph == "LD" & zt >= 9 & zt < 12, (zt - 9) / 3 * 0.85, 0)
          drive <- drive + (m_ant + e_ant)
        }
        cnt <- stats::rpois(length(hrs), lambda = pmax(0.2, 22 * drive))
        slp_prob <- pmin(0.97, pmax(0.03, sleep_base - 0.58 * drive + ifelse(ph == "LD" & zt >= 12.5 & zt < 21, 0.42, 0)))
        slp <- pmin(30, pmax(0, round(30 * slp_prob + stats::rnorm(length(hrs), 0, 2.2), 1)))
        data.frame(
          Day = day, ZT_h = zt, Phase = ph, Light = lt,
          Fly_ID = fid, Group = grp, Counts = cnt, Sleep_min = slp,
          stringsAsFactors = FALSE
        )
      }
      do.call(rbind, c(
        lapply(1:4, function(i) mk_fly(paste0("Ctrl_", i), "Control", 24.0, 1.05, 0.62, 300L + i)),
        lapply(1:4, function(i) mk_fly(paste0("Clk_", i), "Clock_Mutant", 26.5, 0.72, 0.36, 400L + i))
      ))
    },
    climbing = data.frame(
      Age_Days = rep(c(5, 10, 20, 30, 40, 50), each = 9),
      Group    = rep(rep(c("Control", "Neurodegen_Model", "Rescued"), each = 3), times = 6),
      Vial     = rep(paste0("V", 1:3), times = 18),
      Passed   = c(
        24,25,23, 21,20,22, 24,23,24,
        24,23,24, 16,17,15, 22,23,21,
        21,22,20, 10,9,11,  19,18,20,
        18,17,19, 5,4,6,    15,16,14,
        13,12,14, 2,1,2,    10,11,10,
        7,8,6,    0,1,0,    5,6,5
      ),
      Total    = rep(25L, 54),
      Mean_Height_cm = round(c(
        7.8,8.1,7.5, 6.7,6.4,6.9, 7.6,7.4,7.7,
        7.5,7.3,7.6, 5.1,5.4,4.9, 7.1,7.3,6.8,
        6.7,6.9,6.5, 3.2,2.9,3.5, 6.1,5.9,6.3,
        5.8,5.5,6.0, 1.8,1.5,2.0, 5.0,5.2,4.7,
        4.3,4.0,4.5, 0.9,0.7,1.0, 3.6,3.8,3.5,
        2.5,2.8,2.3, 0.4,0.6,0.3, 2.2,2.4,2.0
      ), 2),
      stringsAsFactors = FALSE
    ),
    cafe = data.frame(
      Day = rep(1:3, each = 11),
      Group = rep(c("Evap_Blank", "Evap_Blank", rep("Control", 3), rep("Starved_24h", 3), rep("High_Sugar", 3)), times = 3),
      Vial = rep(c("Blank_1", "Blank_2", paste0("Ctrl_V", 1:3), paste0("Stv_V", 1:3), paste0("HS_V", 1:3)), times = 3),
      Flies = rep(c(0L, 0L, rep(10L, 9)), times = 3),
      Displacement_mm = c(
        3.2, 3.4, 22.5, 24.1, 21.8, 36.2, 34.8, 37.5, 16.4, 15.8, 17.1,
        3.1, 3.5, 23.4, 22.9, 24.5, 31.0, 32.4, 30.2, 15.9, 16.5, 15.2,
        3.3, 3.2, 22.8, 23.8, 23.1, 27.6, 28.1, 26.9, 15.1, 16.0, 15.4
      ),
      ChoiceB_mm = c(
        3.1, 3.3, 12.1, 13.0, 11.8, 13.5, 12.8, 14.0, 17.8, 18.2, 17.1,
        3.2, 3.4, 12.6, 12.1, 13.2, 13.1, 13.8, 12.5, 18.0, 18.5, 17.6,
        3.2, 3.1, 12.3, 12.8, 12.4, 12.9, 13.3, 12.6, 17.5, 17.9, 18.1
      ),
      stringsAsFactors = FALSE
    ),
    tmaze = data.frame(
      Replicate = rep(1:6, times = 3),
      Group = rep(c("Control_WT", "rutabaga_Mutant", "dunce_Mutant"), each = 6),
      OdorA_N = c(85, 88, 82, 90, 86, 84, 58, 60, 55, 62, 57, 59, 64, 61, 66, 63, 60, 65),
      OdorB_N = c(15, 12, 18, 10, 14, 16, 42, 40, 45, 38, 43, 41, 36, 39, 34, 37, 40, 35),
      Reciprocal_OdorA_N = c(14, 16, 12, 15, 13, 17, 44, 41, 43, 39, 45, 42, 38, 36, 40, 37, 39, 35),
      Reciprocal_OdorB_N = c(86, 84, 88, 85, 87, 83, 56, 59, 57, 61, 55, 58, 62, 64, 60, 63, 61, 65),
      stringsAsFactors = FALSE
    ),
    courtship = {
      set.seed(505)
      mk_cs <- function(grp, trn, mean_ci, lat_c, rate_c, lat_m, rate_m, n = 14L) {
        ci <- pmin(0.98, pmax(0.02, stats::rnorm(n, mean_ci, 0.09)))
        ct <- round(ci * 600, 1)
        lc <- round(pmin(600, stats::rexp(n, rate_c) + lat_c), 1)
        cr <- as.integer(lc < 600)
        lm <- round(pmin(600, stats::rexp(n, rate_m) + lat_m), 1)
        mt <- as.integer(lm < 600)
        data.frame(
          Fly_ID = paste0(substr(grp, 1, 3), "_", substr(trn, 1, 2), "_", seq_len(n)),
          Group = grp, Training = trn, Obs_Window_s = 600,
          Courtship_Time_s = ct, Courtship_Latency_s = lc, Courted = cr,
          Copulation_Latency_s = lm, Mated = mt, stringsAsFactors = FALSE
        )
      }
      rbind(
        mk_cs("Control_WT", "Naive",   0.72, 25, 1 / 40,  110, 1 / 95),
        mk_cs("Control_WT", "Trained", 0.24, 95, 1 / 190, 290, 1 / 260),
        mk_cs("Memory_Mutant", "Naive",   0.69, 30, 1 / 45,  125, 1 / 110),
        mk_cs("Memory_Mutant", "Trained", 0.61, 45, 1 / 60,  150, 1 / 130)
      )
    },
    ccrt = data.frame(
      Group = rep(c("Temperate_WT", "Cold_Acclimated", "Tropical_Line"), each = 18),
      Vial = rep(rep(paste0("V", 1:3), each = 6), times = 3),
      Recovery_Min = c(
        11,13,14,15,16,12, 14,17,15,13,18,16, 15,19,14,16,20,17,
        6,7,8,7,9,8,       8,9,10,7,11,9,      8,10,9,8,12,10,
        24,28,31,35,60,29, 27,33,38,60,42,30,  26,34,60,39,45,32
      ),
      Recovered = c(
        rep(1L, 18),
        rep(1L, 18),
        1L,1L,1L,1L,0L,1L, 1L,1L,1L,0L,1L,1L, 1L,1L,0L,1L,1L,1L
      ),
      stringsAsFactors = FALSE
    ),
    development = {
      hrs <- seq(96, 264, by = 12)
      mk_dv <- function(grp, tp_mid, te_mid, via) {
        out <- list()
        for (v in 1:3) {
          init <- 50L
          set.seed(600L * match(grp, c("Control", "Developmental_Delay", "Rescue")) + v)
          # vial-to-vial variation, as in real replicate vials
          tp_v <- tp_mid + stats::rnorm(1, 0, 3); te_v <- te_mid + stats::rnorm(1, 0, 4)
          via_v <- min(0.98, max(0.3, via + stats::rnorm(1, 0, 0.04)))
          p_cum <- round(init * via_v * 1.04 * stats::plogis((hrs - tp_v) / 7))
          e_tot <- round(init * via_v * stats::plogis((hrs - te_v) / 8))
          p_new <- pmax(0L, c(p_cum[1], diff(p_cum)))
          e_new <- pmax(0L, c(e_tot[1], diff(e_tot)))
          em <- stats::rbinom(length(hrs), size = e_new, prob = 0.5)
          ef <- e_new - em
          out[[v]] <- data.frame(
            Hours_AEL = hrs, Group = grp, Vial = paste0("V", v),
            Initial_Eggs = init, Pupariated = p_new,
            Eclosed_Male = em, Eclosed_Female = ef, stringsAsFactors = FALSE
          )
        }
        do.call(rbind, out)
      }
      rbind(
        mk_dv("Control", 120, 210, 0.90),
        mk_dv("Developmental_Delay", 148, 240, 0.68),
        mk_dv("Rescue", 126, 216, 0.86)
      )
    },
    fecundity = {
      days <- c(1, 3, 5, 7, 10, 14, 18, 22)
      set.seed(707)
      rows <- list()
      specs <- list(Control = c(34, 0.91), Dietary_Restriction = c(18, 0.87), Mutant_Oogenesis = c(10, 0.55))
      for (grp in names(specs)) {
        base_r <- specs[[grp]][1]; h_p <- specs[[grp]][2]
        for (v in 1:4) {
          fem <- 5L
          rate <- pmax(1, base_r * exp(-0.045 * (days - 3)) + stats::rnorm(length(days), 0, 1.5))
          eggs <- round(rate * fem)
          hatched <- round(eggs * pmin(0.98, pmax(0.1, h_p + stats::rnorm(length(days), 0, 0.03))))
          rows[[length(rows) + 1L]] <- data.frame(
            Day = days, Group = grp, Vial = paste0("V", v),
            Live_Females = fem, Eggs = eggs, Hatched = hatched, stringsAsFactors = FALSE
          )
        }
      }
      do.call(rbind, rows)
    },
    smurf = data.frame(
      Age_Days = rep(c(10, 20, 30, 40, 50, 55), each = 9),
      Group = rep(rep(c("Control", "Barrier_Loss_Model", "Gut_Rescue"), each = 3), times = 6),
      Vial = rep(paste0("V", 1:3), times = 18),
      Total_Alive = rep(25L, 54),
      Smurf_N = c(
        0,0,0,  0,1,0,  0,0,0,
        1,0,1,  3,4,3,  0,1,0,
        2,3,2,  9,8,10, 1,1,2,
        6,7,5,  15,16,14, 3,4,3,
        12,13,11, 21,20,22, 6,7,5,
        16,15,17, 23,24,23, 8,9,8
      ),
      stringsAsFactors = FALSE
    ),
    cross_viability = data.frame(
      Class = c("CyO_Balanced_Control", "Mutant_Homozygote"),
      Observed = c(412L, 118L),
      Expected_Ratio = c(2, 1),
      Role = c("Control", "Test"),
      stringsAsFactors = FALSE
    ),
    cross_recomb = data.frame(
      Phenotype = c(
        "Wild-type (+ + +)", "Triple mutant (sc ec cv)",
        "Single CO I (sc + +)", "Single CO I (+ ec cv)",
        "Single CO II (+ + cv)", "Single CO II (sc ec +)",
        "Double CO (+ ec +)", "Double CO (sc + cv)"
      ),
      Allele_Pattern = c("+ + +", "sc ec cv", "sc + +", "+ ec cv", "+ + cv", "sc ec +", "+ ec +", "sc + cv"),
      Count = c(378L, 366L, 42L, 44L, 79L, 82L, 5L, 4L),
      stringsAsFactors = FALSE
    ),
    droso_extra_example(id)   # metabolism and neurological assays (R/drosophila_extra.R)
  )
}

# Shared Helpers ---------------------------------------------------------------

droso_base_spec <- function(spec = NULL, box = TRUE) {
  base <- list(
    theme = "classic",
    base_size = 13,
    font_family = "sans",
    bold_titles = TRUE,
    bold_axis_text = FALSE,
    axis_title_scale = 1,
    axis_text_scale = 1,
    panel_border = if (isTRUE(box)) "box" else "axes",
    panel_bg = "white",
    grid = "none",
    palette = "Colour-blind safe (Okabe-Ito)",
    colors = character(),
    color_map = NULL,
    line_width = 0.75,
    err_width = 0.25,
    point_size = 2.5,
    point_alpha = 0.88,
    point_shape = 16L,
    point_stroke = 0.6,
    frame_lwd = NA_real_,
    minor_ticks = isTRUE(box),
    x_angle = 0,
    y_min = NA_real_,
    y_max = NA_real_,
    x_min = NA_real_,
    x_max = NA_real_,
    legend_pos = "right",
    legend_x = 0.96,
    legend_y = 0.96,
    legend_frame = FALSE,
    legend_layout = "auto",
    legend_align = "center",
    legend_box = "auto",
    legend_title = FALSE,
    legend_text_scale = 1,
    show_caption = TRUE,
    caption_align = "left",
    title_align = "center",
    title = "",
    subtitle = "",
    caption_custom = ""
  )
  if (is.null(spec) || !length(spec)) return(base)
  utils::modifyList(base, spec)
}

droso_finalize_plot <- function(p, sp, def_title, def_sub = "", def_x = "X", def_y = "Y",
                                discrete_x = FALSE, y_labels = ggplot2::waiver(),
                                x_labels = ggplot2::waiver(), x_breaks = ggplot2::waiver()) {
  ymn <- suppressWarnings(as.numeric(sp$y_min %||% NA_real_))
  ymx <- suppressWarnings(as.numeric(sp$y_max %||% NA_real_))
  ylims <- if (is.finite(ymn) || is.finite(ymx)) c(ymn, ymx) else NULL

  xmn <- suppressWarnings(as.numeric(sp$x_min %||% NA_real_))
  xmx <- suppressWarnings(as.numeric(sp$x_max %||% NA_real_))
  xlims <- if (is.finite(xmn) || is.finite(xmx)) c(xmn, xmx) else NULL

  p <- p + ggplot2::scale_y_continuous(limits = ylims, oob = scales::oob_keep, labels = y_labels)
  if (!isTRUE(discrete_x)) {
    p <- p + ggplot2::scale_x_continuous(limits = xlims, oob = scales::oob_keep,
                                         labels = x_labels, breaks = x_breaks)
  }

  sp$title <- if (nzchar(trimws(sp$title %||% ""))) sp$title else def_title
  sp$subtitle <- if (nzchar(trimws(sp$subtitle %||% ""))) sp$subtitle else (def_sub %||% "")
  p <- p + ggplot2::labs(
    x = sp$x_title %||% def_x,
    y = sp$y_title %||% def_y
  )
  apply_theme(p, sp)
}

droso_shape <- function(sp) {
  sh <- suppressWarnings(as.integer(sp$point_shape %||% 16L))
  if (!is.finite(sh)) 16L else sh
}

droso_wilson <- function(k, n, conf = 0.95) {
  ok <- is.finite(k) & is.finite(n) & n > 0
  p <- ifelse(ok, k / n, NA_real_)
  z <- stats::qnorm(1 - (1 - conf) / 2)
  den <- 1 + z^2 / n
  ctr <- ifelse(ok, (p + z^2 / (2 * n)) / den, NA_real_)
  half <- ifelse(ok, (z / den) * sqrt(pmax(0, p * (1 - p) / n + z^2 / (4 * n^2))), NA_real_)
  data.frame(prop = p, lo = pmax(0, ctr - half), hi = pmin(1, ctr + half))
}

droso_pick_col <- function(df, candidates, default = NULL) {
  lo <- tolower(names(df))
  for (cnd in candidates) {
    idx <- which(lo == tolower(cnd))[1]
    if (!is.na(idx)) return(names(df)[idx])
  }
  default
}

droso_group_compare <- function(val, grp, metric_name = "Value", alpha = 0.05) {
  ok <- is.finite(val) & !is.na(grp)
  val <- val[ok]; grp <- droplevels(factor(grp[ok]))
  k <- nlevels(grp)
  if (k < 2L || length(val) < k + 1L) return(list(omnibus = NULL, pairwise = NULL, p = NA_real_))
  # Welch tests need spread within every group; identical replicate values make them undefined.
  sds <- tapply(val, grp, stats::sd)
  if (any(!is.finite(sds) | sds <= 0)) {
    kw <- tryCatch(suppressWarnings(if (k == 2L) stats::wilcox.test(val ~ grp) else stats::kruskal.test(val ~ grp)), error = function(e) NULL)
    omn <- data.frame(
      Metric = metric_name,
      Test = sprintf("Welch test not possible: no spread within %s", paste(names(sds)[!is.finite(sds) | sds <= 0], collapse = ", ")),
      Statistic = NA_real_, df = if (k == 2L) NA_real_ else "", p_value = NA_real_,
      Nonparam_p = if (!is.null(kw)) kw$p.value else NA_real_, stringsAsFactors = FALSE)
    return(list(omnibus = omn, pairwise = NULL, p = NA_real_))
  }
  if (k == 2L) {
    lv <- levels(grp)
    x1 <- val[grp == lv[1]]; x2 <- val[grp == lv[2]]
    wt <- tryCatch(stats::t.test(x1, x2), error = function(e) NULL)
    p_w <- if (!is.null(wt)) wt$p.value else NA_real_
    mw <- tryCatch(suppressWarnings(stats::wilcox.test(x1, x2)), error = function(e) NULL)
    omn <- data.frame(
      Metric = metric_name, Test = "Welch two-sample t-test",
      Statistic = if (!is.null(wt)) unname(wt$statistic) else NA_real_,
      df = if (!is.null(wt)) unname(wt$parameter) else NA_real_,
      p_value = p_w, Nonparam_p = if (!is.null(mw)) mw$p.value else NA_real_,
      stringsAsFactors = FALSE
    )
    return(list(omnibus = omn, pairwise = NULL, p = p_w))
  }
  oa <- tryCatch(stats::oneway.test(val ~ grp, var.equal = FALSE), error = function(e) NULL)
  kw <- tryCatch(stats::kruskal.test(val ~ grp), error = function(e) NULL)
  p_w <- if (!is.null(oa)) oa$p.value else NA_real_
  omn <- data.frame(
    Metric = metric_name, Test = "Welch one-way ANOVA",
    Statistic = if (!is.null(oa)) unname(oa$statistic) else NA_real_,
    df = if (!is.null(oa)) sprintf("%.1f, %.1f", oa$parameter[1], oa$parameter[2]) else "",
    p_value = p_w, Nonparam_p = if (!is.null(kw)) kw$p.value else NA_real_,
    stringsAsFactors = FALSE
  )
  prs <- utils::combn(levels(grp), 2L)
  p_vec <- apply(prs, 2L, function(g) {
    x1 <- val[grp == g[1]]; x2 <- val[grp == g[2]]
    tryCatch(stats::t.test(x1, x2)$p.value, error = function(e) NA_real_)
  })
  pw <- data.frame(
    Group1 = prs[1L, ], Group2 = prs[2L, ],
    p_raw = p_vec, p_adj = stats::p.adjust(p_vec, method = "holm"),
    Significant = ifelse(stats::p.adjust(p_vec, method = "holm") < alpha, "Yes", "No"),
    stringsAsFactors = FALSE
  )
  list(omnibus = omn, pairwise = pw, p = p_w)
}

# 1. Lifespan, Max Lifespan (Wang-Allison/Boschloo) & Gompertz Mortality -------

droso_expand_lifespan <- function(df) {
  if (!is.data.frame(df) || nrow(df) < 2L) stop("Lifespan table needs at least 2 rows.", call. = FALSE)
  t_col <- droso_pick_col(df, c("Day", "Days", "Hour", "Hours", "Time", "Age", "Age_Days"), names(df)[1])
  g_col <- droso_pick_col(df, c("Group", "Genotype", "Treatment", "Strain"))
  v_col <- droso_pick_col(df, c("Vial", "Replicate", "Cohort"))
  d_col <- droso_pick_col(df, c("Dead", "Deaths", "Died", "N_Dead"))
  c_col <- droso_pick_col(df, c("Censored", "Censor", "Lost"))
  e_col <- droso_pick_col(df, c("Event", "Status", "Dead_Flag"))

  t_raw <- suppressWarnings(as.numeric(df[[t_col]]))
  grp_raw <- if (!is.null(g_col)) as.character(df[[g_col]]) else rep("Cohort", nrow(df))
  vial_raw <- if (!is.null(v_col)) as.character(df[[v_col]]) else rep("All", nrow(df))

  if (!is.null(d_col)) {
    dead <- pmax(0L, as.integer(round(suppressWarnings(as.numeric(df[[d_col]])))))
    dead[is.na(dead)] <- 0L
    cens <- if (!is.null(c_col)) pmax(0L, as.integer(round(suppressWarnings(as.numeric(df[[c_col]]))))) else rep(0L, nrow(df))
    cens[is.na(cens)] <- 0L
    rows <- lapply(seq_len(nrow(df)), function(i) {
      if (!is.finite(t_raw[i]) || t_raw[i] < 0) return(NULL)
      ev_vec <- c(rep(1L, dead[i]), rep(0L, cens[i]))
      if (!length(ev_vec)) return(NULL)
      data.frame(time = rep(t_raw[i], length(ev_vec)), event = ev_vec,
                 group = rep(grp_raw[i], length(ev_vec)), vial = rep(vial_raw[i], length(ev_vec)),
                 stringsAsFactors = FALSE)
    })
    ind <- do.call(rbind, Filter(Negate(is.null), rows))
  } else if (!is.null(e_col)) {
    ev <- suppressWarnings(as.integer(df[[e_col]]))
    ok <- is.finite(t_raw) & t_raw >= 0 & ev %in% c(0L, 1L)
    ind <- data.frame(time = t_raw[ok], event = ev[ok], group = grp_raw[ok], vial = vial_raw[ok],
                      stringsAsFactors = FALSE)
  } else {
    stop("Lifespan table needs either a 'Dead' tally column (with optional 'Censored') or individual 'Event' (0/1) column.", call. = FALSE)
  }

  if (is.null(ind) || nrow(ind) < 5L || sum(ind$event == 1L) < 2L) {
    stop("Lifespan data require at least 5 individuals and 2 death events.", call. = FALSE)
  }
  ind$group <- factor(ind$group, levels = unique(grp_raw[is.finite(t_raw)]))
  ind$vial  <- factor(ind$vial)
  list(indiv = ind, time_col = t_col, format = if (!is.null(d_col)) "tally" else "individual")
}

# K-sample weighted log-rank test (Mantel-Cox, Gehan-Breslow, Tarone-Ware, Harrington-Fleming late)
droso_weighted_logrank <- function(time, event, group,
                                   weight = c("logrank", "gehan", "tarone_ware", "fleming_late")) {
  weight <- match.arg(weight)
  grp <- droplevels(factor(group))
  k <- nlevels(grp)
  if (k < 2L) return(list(chisq = NA_real_, df = 0L, p = NA_real_))
  lv <- levels(grp)

  ev_times <- sort(unique(time[event == 1L]))
  if (!length(ev_times)) return(list(chisq = 0, df = k - 1L, p = 1))

  U <- numeric(k)
  V <- matrix(0, nrow = k, ncol = k)
  s_pool <- 1

  for (tj in ev_times) {
    at_risk <- time >= tj
    n_j <- sum(at_risk)
    if (n_j <= 0L) next
    y_j <- vapply(lv, function(g) sum(at_risk & grp == g), numeric(1))
    died_j <- (time == tj & event == 1L)
    d_j <- sum(died_j)
    d_k <- vapply(lv, function(g) sum(died_j & grp == g), numeric(1))

    w_j <- switch(weight,
      logrank      = 1,
      gehan        = n_j,
      tarone_ware  = sqrt(n_j),
      fleming_late = 1 - s_pool
    )
    # Update left-continuous pooled Kaplan-Meier survival estimate AFTER recording S(tj-)
    if (n_j > 0L) s_pool <- s_pool * (1 - d_j / n_j)

    e_k <- d_j * (y_j / n_j)
    U <- U + w_j * (d_k - e_k)
    if (n_j > 1L) {
      coef_v <- (w_j^2) * d_j * (n_j - d_j) / (n_j^2 * (n_j - 1))
      v_j <- coef_v * (n_j * diag(y_j, nrow = k, ncol = k) - outer(y_j, y_j))
      V <- V + v_j
    }
  }

  idx <- seq_len(k - 1L)
  U1 <- U[idx]
  V1 <- V[idx, idx, drop = FALSE]
  inv_V1 <- tryCatch(solve(V1), error = function(e) MASS::ginv(V1))
  stat <- max(0, as.numeric(crossprod(U1, inv_V1 %*% U1)))
  df <- k - 1L
  list(chisq = stat, df = df, p = stats::pchisq(stat, df = df, lower.tail = FALSE))
}

# Exact unconditional Boschloo (1970) 2x2 test
droso_boschloo_2x2 <- function(a, b, c, d) {
  n1 <- a + b; n2 <- c + d
  if (n1 <= 0L || n2 <= 0L) return(1)
  if ((n1 + n2) > 500L) {
    # Exact enumeration is too slow here; the caller labels the result as Fisher's exact test.
    return(structure(stats::fisher.test(matrix(c(a, b, c, d), 2L))$p.value, method = "fisher"))
  }
  m1 <- a + c
  p_obs <- stats::fisher.test(matrix(c(a, b, c, d), 2L))$p.value

  # Fast exact hypergeometric two-sided Fisher p-value for all (x, y) pairs in O(n1 * n2)
  # P(X=x, Y=y | margin x+y=s) proportional to choose(n1, x) * choose(n2, s - x)
  xs <- 0:n1
  ys <- 0:n2
  grid <- expand.grid(x = xs, y = ys)
  s_all <- grid$x + grid$y
  p_grid <- numeric(nrow(grid))
  lc1 <- lchoose(n1, xs); lc2 <- lchoose(n2, ys); lc_tot <- lchoose(n1 + n2, 0:(n1 + n2))

  for (s in unique(s_all)) {
    x_lo <- max(0L, s - n2); x_hi <- min(n1, s)
    xv <- x_lo:x_hi
    probs <- exp(lc1[xv + 1L] + lc2[s - xv + 1L] - lc_tot[s + 1L])
    idx_s <- which(s_all == s)
    for (ii in idx_s) {
      px <- probs[grid$x[ii] - x_lo + 1L]
      p_grid[ii] <- sum(probs[probs <= px + 1e-12])
    }
  }

  rej <- p_grid <= p_obs + 1e-12
  if (!any(rej)) return(1)
  xr <- grid$x[rej]; yr <- grid$y[rej]
  lcoef <- lc1[xr + 1L] + lc2[yr + 1L]
  k_tot <- xr + yr; n_tot <- n1 + n2

  obj_fn <- function(p) {
    if (p <= 0) return(as.numeric(any(k_tot == 0L)))
    if (p >= 1) return(as.numeric(any(k_tot == n_tot)))
    sum(exp(lcoef + k_tot * log(p) + (n_tot - k_tot) * log1p(-p)))
  }

  # Boschloo (1970): p = sup over the common success probability of P(table in the rejection
  # region), where the region is all tables whose Fisher p is <= the observed one. Grid search
  # then local refinement; the result is never larger than Fisher's p (but can be smaller).
  cand <- seq(0.0005, 0.9995, length.out = 401L)
  vals <- vapply(cand, obj_fn, numeric(1))
  bi <- which.max(vals)
  lo <- if (bi == 1L) 0 else cand[bi - 1L]
  hi <- if (bi == length(cand)) 1 else cand[bi + 1L]
  opt <- stats::optimize(obj_fn, interval = c(lo, hi), maximum = TRUE, tol = 1e-10)
  min(1, max(opt$objective, max(vals)))
}

# Note for an age estimate (A50, S50) that lies outside the ages actually tested
droso_age_note <- function(est, ages) {
  r <- range(ages, na.rm = TRUE)
  if (!is.finite(est)) "Not estimable (no decline/rise across ages)"
  else if (est > r[2]) sprintf("Extrapolated: beyond the oldest age tested (%g d)", r[2])
  else if (est < r[1]) sprintf("Extrapolated: before the youngest age tested (%g d)", r[1])
  else "Within tested ages"
}

# Fit Gompertz mortality model mu(t) = a * exp(b * t) by maximum likelihood
droso_fit_gompertz <- function(time, event) {
  gomp_ll <- function(par) {
    la <- par[1]; b <- par[2]
    a <- exp(la)
    bt <- b * time
    if (any(bt > 35)) return(-1e12)
    H <- ifelse(abs(bt) < 1e-5,
                a * time * (1 + 0.5 * bt + (bt^2) / 6),
                a * expm1(bt) / b)
    sum(event * (la + b * time) - H)
  }

  starts <- list(c(log(1e-4), 0.06), c(log(1e-3), 0.03), c(log(1e-5), 0.11))
  best <- NULL
  for (st in starts) {
    fit <- tryCatch(
      suppressWarnings(stats::optim(st, gomp_ll, method = "L-BFGS-B",
                                    lower = c(-30, -0.35), upper = c(2, 0.50),
                                    control = list(fnscale = -1, maxit = 400),
                                    hessian = TRUE)),
      error = function(e) NULL
    )
    if (!is.null(fit) && is.finite(fit$value) && (is.null(best) || fit$value > best$value)) best <- fit
  }
  if (is.null(best)) return(NULL)
  la <- best$par[1]; b <- best$par[2]; a <- exp(la)
  cov_mat <- tryCatch(solve(-best$hessian), error = function(e) NULL)
  se_la <- if (!is.null(cov_mat) && cov_mat[1, 1] > 0) sqrt(cov_mat[1, 1]) else NA_real_
  se_b  <- if (!is.null(cov_mat) && cov_mat[2, 2] > 0) sqrt(cov_mat[2, 2]) else NA_real_
  mrdt  <- if (b > 1e-5) log(2) / b else NA_real_

  # Empirical binned hazard points (6-8 quantile intervals with events)
  br <- unique(stats::quantile(time[event == 1L], probs = seq(0, 1, length.out = 8L), names = FALSE))
  if (length(br) < 3L) br <- seq(min(time), max(time), length.out = 5L)
  emp <- do.call(rbind, lapply(seq_len(length(br) - 1L), function(i) {
    t0 <- br[i]; t1 <- br[i + 1L]; dt <- t1 - t0
    if (dt <= 0) return(NULL)
    at_start <- sum(time >= t0)
    ev_in <- sum(event == 1L & time >= t0 & (if (i == length(br) - 1L) time <= t1 else time < t1))
    # Person-time exposure inside [t0, t1]
    expo <- sum(pmax(0, pmin(time, t1) - t0))
    if (at_start < 1L || expo <= 0 || ev_in <= 0L) return(NULL)
    mu <- ev_in / expo
    data.frame(Mid_Age = 0.5 * (t0 + t1), Deaths = ev_in, Exposure = expo,
               Rate = mu, ln_mu = log(mu), stringsAsFactors = FALSE)
  }))
  list(a = a, log_a = la, b = b, se_log_a = se_la, se_b = se_b, MRDT = mrdt,
       logLik = best$value, emp = emp)
}

run_droso_lifespan <- function(df, weight = c("logrank", "gehan", "tarone_ware", "fleming_late"),
                               max_pct = 0.90, alpha = 0.05) {
  weight <- match.arg(weight)
  prep <- droso_expand_lifespan(df)
  ind <- prep$indiv
  lv <- levels(ind$group)
  fit <- survival::survfit(survival::Surv(time, event) ~ group, data = ind)
  max_obs <- max(ind$time, na.rm = TRUE)

  # Group summary (quantiles + RMST)
  summ_rows <- lapply(lv, function(g) {
    sub <- ind[ind$group == g, , drop = FALSE]
    f1 <- survival::survfit(survival::Surv(time, event) ~ 1, data = sub)
    qt <- stats::quantile(f1, probs = c(0.10, 0.25, 0.50, 0.75, max_pct))$quantile
    st <- summary(f1, rmean = max_obs)$table
    data.frame(
      Group = g, n = nrow(sub), Deaths = sum(sub$event == 1L), Censored = sum(sub$event == 0L),
      Median = unname(qt[3L]), Q10 = unname(qt[1L]), Q25 = unname(qt[2L]),
      Q75 = unname(qt[4L]), Q_Max = unname(qt[5L]),
      Mean_RMST = unname(st[["rmean"]]), SE_RMST = unname(st[["se(rmean)"]]),
      stringsAsFactors = FALSE
    )
  })
  summary_tbl <- do.call(rbind, summ_rows)

  omni <- NULL; pairwise <- NULL; max_tbl <- NULL; vial_tbl <- NULL
  if (length(lv) >= 2L) {
    wl <- droso_weighted_logrank(ind$time, ind$event, ind$group, weight = weight)
    w_label <- c(
      logrank      = "Log-rank (Mantel-Cox)",
      gehan        = "Gehan-Breslow-Wilcoxon (early weight)",
      tarone_ware  = "Tarone-Ware (intermediate weight)",
      fleming_late = "Harrington-Fleming late-weighted (1 - S)"
    )[[weight]]
    omni <- data.frame(Test = w_label, Chi_sq = wl$chisq, df = wl$df, p_value = wl$p, stringsAsFactors = FALSE)

    prs <- utils::combn(lv, 2L)
    pw_p <- apply(prs, 2L, function(g) {
      d <- ind[ind$group %in% g, , drop = FALSE]; d$group <- droplevels(d$group)
      droso_weighted_logrank(d$time, d$event, d$group, weight = weight)$p
    })
    pairwise <- data.frame(
      Group1 = prs[1L, ], Group2 = prs[2L, ],
      p_raw = pw_p, p_adj_Holm = stats::p.adjust(pw_p, "holm"),
      Significant = ifelse(stats::p.adjust(pw_p, "holm") < alpha, "Yes", "No"),
      stringsAsFactors = FALSE
    )

    # Wang-Allison (2004) / Boschloo (1970) 90th-percentile maximum lifespan test
    max_rows <- lapply(seq_len(ncol(prs)), function(i) {
      g1 <- prs[1L, i]; g2 <- prs[2L, i]
      d <- ind[ind$group %in% c(g1, g2), , drop = FALSE]
      d_ev <- d[d$event == 1L, , drop = FALSE]
      tau_q <- stats::quantile(d_ev$time, probs = max_pct, names = FALSE)
      d1 <- d[d$group == g1, ]; d2 <- d[d$group == g2, ]
      # Exclude individuals censored strictly before tau_q
      e1 <- d1[d1$time > tau_q | d1$event == 1L, ]; e2 <- d2[d2$time > tau_q | d2$event == 1L, ]
      s1_hi <- sum(e1$time > tau_q); s1_lo <- nrow(e1) - s1_hi
      s2_hi <- sum(e2$time > tau_q); s2_lo <- nrow(e2) - s2_hi
      p_b <- droso_boschloo_2x2(s1_hi, s1_lo, s2_hi, s2_lo)
      p_f <- stats::fisher.test(matrix(c(s1_hi, s1_lo, s2_hi, s2_lo), 2L))$p.value
      data.frame(
        Comparison = paste(g1, "vs", g2),
        Cutoff_Time = tau_q,
        Pct_Above_1 = if (nrow(e1) > 0) 100 * s1_hi / nrow(e1) else NA_real_,
        Pct_Above_2 = if (nrow(e2) > 0) 100 * s2_hi / nrow(e2) else NA_real_,
        Boschloo_p = as.numeric(p_b), Fisher_p = p_f,
        Exact_test = if (identical(attr(p_b, "method"), "fisher")) "Fisher (n > 500)" else "Boschloo",
        stringsAsFactors = FALSE
      )
    })
    max_tbl <- do.call(rbind, max_rows)
    max_tbl$p_adj_Holm <- stats::p.adjust(max_tbl$Boschloo_p, "holm")
  }

  # Vial-to-vial heterogeneity check (pseudoreplication audit)
  v_rows <- lapply(lv, function(g) {
    sub <- ind[ind$group == g, , drop = FALSE]; sub$vial <- droplevels(sub$vial)
    if (nlevels(sub$vial) < 2L) return(NULL)
    vt <- droso_weighted_logrank(sub$time, sub$event, sub$vial, weight = "logrank")
    data.frame(Group = g, Vials = nlevels(sub$vial), Vial_Chi_sq = vt$chisq, p_value = vt$p,
               Alert = if (is.finite(vt$p) && vt$p < 0.05) "Vial heterogeneity detected (p < 0.05)" else "Consistent across vials",
               stringsAsFactors = FALSE)
  })
  vial_tbl <- do.call(rbind, Filter(Negate(is.null), v_rows))

  # Gompertz mortality model per group + pooled LRT
  gomp_fits <- stats::setNames(lapply(lv, function(g) {
    sub <- ind[ind$group == g, , drop = FALSE]
    droso_fit_gompertz(sub$time, sub$event)
  }), lv)
  gomp_tbl <- do.call(rbind, lapply(lv, function(g) {
    gf <- gomp_fits[[g]]
    if (is.null(gf)) return(NULL)
    data.frame(Group = g, a_IMR = gf$a, ln_a = gf$log_a, b_Slope = gf$b, SE_b = gf$se_b,
               MRDT = gf$MRDT, logLik = gf$logLik, stringsAsFactors = FALSE)
  }))
  gomp_lrt <- NULL
  if (length(lv) >= 2L && !is.null(gomp_tbl) && nrow(gomp_tbl) == length(lv)) {
    pool_g <- droso_fit_gompertz(ind$time, ind$event)
    if (!is.null(pool_g)) {
      ll_sep <- sum(gomp_tbl$logLik)
      lrt_stat <- max(0, 2 * (ll_sep - pool_g$logLik))
      lrt_df <- 2L * (length(lv) - 1L)
      gomp_lrt <- data.frame(Test = "Gompertz mortality curves differ (LRT)",
                             Chi_sq = lrt_stat, df = lrt_df,
                             p_value = stats::pchisq(lrt_stat, lrt_df, lower.tail = FALSE),
                             stringsAsFactors = FALSE)
    }
  }

  w_ref <- list(logrank = "mantel", gehan = c("gehan1965", "breslow1970"), tarone_ware = "tarone1977", fleming_late = "harrington_fleming1982")[[weight]]
  refs <- unique(c("linford2013", "kaplan_meier", w_ref, "wang2004", "boschloo1970", "han2016",
                   "gompertz1825", "pletcher1999", "royston_parmar2013", "survival_pkg"))
  methods_txt <- sprintf(
    "Survival curves were estimated using the Kaplan-Meier method and compared with the %s test (%s; p = %s). Differences in maximum lifespan (%.0fth percentile) were evaluated using the Wang-Allison quantile threshold with Boschloo's exact unconditional test, and age-specific mortality trajectories were fitted to the Gompertz model mu(t) = a*exp(b*t) by maximum likelihood.",
    if (!is.null(omni)) omni$Test[1] else "Kaplan-Meier",
    if (!is.null(omni)) sprintf("chi^2 = %.2f, df = %d", omni$Chi_sq[1], omni$df[1]) else "single group",
    if (!is.null(omni)) format.pval(omni$p_value[1], digits = 3) else "NA",
    max_pct * 100
  )
  if (!is.null(max_tbl) && any(max_tbl$Exact_test != "Boschloo"))
    methods_txt <- paste(methods_txt, "For comparisons with more than 500 flies, Fisher's exact test was used in place of Boschloo's test (exact enumeration is impractical at that size; Fisher's test is the more conservative of the two).")

  list(
    indiv = ind, time_col = prep$time_col, fit = fit, summary = summary_tbl,
    omnibus = omni, pairwise = pairwise, max_lifespan = max_tbl, max_pct = max_pct,
    vial_check = vial_tbl, gompertz = gomp_tbl, gompertz_fits = gomp_fits, gompertz_lrt = gomp_lrt,
    refs = refs, methods_text = methods_txt
  )
}

plot_droso_lifespan <- function(res, view = c("km", "mortality", "max_lifespan"), spec = NULL,
                                show_ci = TRUE, show_censor = TRUE) {
  view <- match.arg(view)
  sp <- droso_base_spec(spec, box = TRUE)
  lv <- levels(res$indiv$group)
  cols <- group_cols(sp, lv)
  sh <- droso_shape(sp); ps <- sp$point_size %||% 2.5; lw <- sp$line_width %||% 0.75

  if (view == "mortality") {
    emp_df <- do.call(rbind, lapply(lv, function(g) {
      gf <- res$gompertz_fits[[g]]
      if (is.null(gf) || is.null(gf$emp) || !nrow(gf$emp)) return(NULL)
      cbind(Group = factor(g, levels = lv), gf$emp)
    }))
    ln_df <- do.call(rbind, lapply(lv, function(g) {
      gf <- res$gompertz_fits[[g]]; if (is.null(gf)) return(NULL)
      sub_t <- res$indiv$time[res$indiv$group == g]
      tg <- seq(min(sub_t), max(sub_t), length.out = 80L)
      data.frame(Group = factor(g, levels = lv), Age = tg, ln_mu = gf$log_a + gf$b * tg, stringsAsFactors = FALSE)
    }))
    p <- ggplot2::ggplot()
    if (!is.null(ln_df) && nrow(ln_df)) {
      p <- p + ggplot2::geom_line(data = ln_df, ggplot2::aes(Age, ln_mu, colour = Group), linewidth = lw * 1.25)
    }
    if (!is.null(emp_df) && nrow(emp_df)) {
      p <- p + ggplot2::geom_point(data = emp_df, ggplot2::aes(Mid_Age, ln_mu, colour = Group),
                                   shape = sh, size = ps * 1.1, alpha = sp$point_alpha)
    }
    p <- p + ggplot2::scale_colour_manual(values = cols, name = NULL)
    sub_t <- if (!is.null(res$gompertz_lrt)) sprintf("Gompertz LRT: chi^2 = %.2f, p = %s", res$gompertz_lrt$Chi_sq, format.pval(res$gompertz_lrt$p_value, digits = 3)) else "Log mortality rate vs age"
    return(droso_finalize_plot(p, sp, def_title = "Gompertz Age-Specific Mortality Trajectory",
                               def_sub = sub_t, def_x = paste("Age (", res$time_col, ")"),
                               def_y = "ln mortality rate (ln \u03BC)"))
  }

  if (view == "max_lifespan") {
    sm <- res$summary
    sm$Group <- factor(sm$Group, levels = lv)
    p <- ggplot2::ggplot(sm, ggplot2::aes(Group, Q_Max, colour = Group)) +
      ggplot2::geom_segment(ggplot2::aes(x = Group, xend = Group, y = Median, yend = Q_Max),
                            linewidth = lw * 1.2, alpha = 0.65) +
      ggplot2::geom_point(ggplot2::aes(y = Median), shape = 1, size = ps * 1.25, stroke = 0.9) +
      ggplot2::geom_point(ggplot2::aes(y = Q_Max), shape = sh, size = ps * 1.5) +
      ggplot2::scale_colour_manual(values = cols, name = NULL)
    return(droso_finalize_plot(p, sp,
      def_title = sprintf("Median vs Maximum (%.0f%%) Lifespan", res$max_pct * 100),
      def_sub = "Open circle = median lifespan (50%); filled marker = upper-tail lifespan quantile",
      def_x = "Group", def_y = paste("Survival (", res$time_col, ")"), discrete_x = TRUE))
  }

  # Kaplan-Meier curves
  km_df <- km_curves(res$fit, lv)
  km_df$group <- factor(km_df$group, levels = lv)
  p <- ggplot2::ggplot(km_df, ggplot2::aes(time, surv * 100, colour = group, fill = group))
  if (isTRUE(show_ci)) {
    rb <- stepify(km_df[!is.na(km_df$lower) & !is.na(km_df$upper), , drop = FALSE])
    rb$group <- factor(rb$group, levels = lv)
    p <- p + ggplot2::geom_ribbon(data = rb, inherit.aes = FALSE,
                                  ggplot2::aes(x = time, ymin = lower * 100, ymax = upper * 100, fill = group),
                                  alpha = 0.14)
  }
  p <- p + ggplot2::geom_step(linewidth = lw * 1.35)
  if (isTRUE(show_censor) && any(km_df$n.censor > 0)) {
    cd <- km_df[km_df$n.censor > 0, , drop = FALSE]
    p <- p + ggplot2::geom_point(data = cd, ggplot2::aes(time, surv * 100, colour = group),
                                 shape = 3L, size = ps * 1.0, inherit.aes = FALSE)
  }
  p <- p + ggplot2::scale_colour_manual(values = cols, name = NULL) +
    ggplot2::scale_fill_manual(values = cols, guide = "none")
  sub_t <- if (!is.null(res$omnibus)) sprintf("%s: chi^2 = %.2f, p = %s", res$omnibus$Test, res$omnibus$Chi_sq, format.pval(res$omnibus$p_value, digits = 3)) else ""
  droso_finalize_plot(p, sp, def_title = "Drosophila Lifespan Survival Curve",
                      def_sub = sub_t, def_x = res$time_col, def_y = "Survival (%)")
}

# 2. Sleep & Circadian Rhythms (TriKinetics DAM) -------------------------------

# Parse standard 42-column TriKinetics DAM monitor file into binned long table
parse_dam_monitor_file <- function(path_or_lines, ch_map = NULL) {
  lines <- if (length(path_or_lines) == 1L && file.exists(path_or_lines)) readLines(path_or_lines, warn = FALSE) else path_or_lines
  lines <- lines[nzchar(trimws(lines))]
  if (length(lines) < 5L) stop("DAM monitor file must contain at least 5 time bins.", call. = FALSE)
  parts <- strsplit(lines, "\t")
  ok_len <- vapply(parts, length, integer(1)) >= 12L
  parts <- parts[ok_len]
  if (length(parts) < 5L) stop("Could not find TriKinetics tab-delimited monitor columns (minimum 12 columns).", call. = FALSE)

  mat <- do.call(rbind, lapply(parts, function(x) x[seq_len(min(length(x), 42L))]))
  dt_str <- paste(mat[, 2L], mat[, 3L])
  ts <- tryCatch(as.POSIXct(strptime(dt_str, "%d %b %y %H:%M:%S")), error = function(e) rep(NA, nrow(mat)))
  if (all(is.na(ts))) {
    ts <- as.POSIXct(seq_len(nrow(mat)) * 60, origin = "1970-01-01")
  }
  t_h <- as.numeric(difftime(ts, ts[1L], units = "hours"))
  bin_min <- stats::median(diff(t_h) * 60, na.rm = TRUE)
  if (!is.finite(bin_min) || bin_min <= 0) bin_min <- 1

  n_ch <- min(32L, ncol(mat) - 10L)
  ch_cols <- 10L + seq_len(n_ch)
  rows <- lapply(seq_len(n_ch), function(c_i) {
    cnt <- suppressWarnings(as.numeric(mat[, ch_cols[c_i]]))
    if (all(is.na(cnt)) || sum(cnt, na.rm = TRUE) == 0) return(NULL)
    cnt[is.na(cnt)] <- 0
    # 5-min immobility rule (Shaw et al. 2000; Hendricks et al. 2000)
    slp <- rep(0, length(cnt))
    if (bin_min <= 5) {
      rl <- rle(cnt == 0)
      run_ends <- cumsum(rl$lengths)
      run_starts <- c(1L, utils::head(run_ends, -1L) + 1L)
      for (r in which(rl$values & (rl$lengths * bin_min >= 5))) {
        slp[run_starts[r]:run_ends[r]] <- bin_min
      }
    }
    grp <- if (!is.null(ch_map) && paste0("CH", c_i) %in% names(ch_map)) ch_map[[paste0("CH", c_i)]] else "Monitor"
    data.frame(
      Day = floor(t_h / 24) + 1L, ZT_h = t_h %% 24, Phase = "LD", Light = as.integer((t_h %% 24) < 12),
      Fly_ID = sprintf("Ch%02d", c_i), Group = grp, Counts = cnt, Sleep_min = slp,
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, Filter(Negate(is.null), rows))
  if (is.null(out) || !nrow(out)) stop("All monitor channels were empty or inactive.", call. = FALSE)
  out
}

# Sokolove-Bushell (1978) chi-square periodogram
droso_chisq_periodogram <- function(x, bin_min, p_min = 16, p_max = 32, step_h = 0.5, alpha = 0.05) {
  x <- as.numeric(x)
  x <- x[is.finite(x)]
  per_h <- seq(p_min, p_max, by = step_h)
  n <- length(x)
  vx <- stats::var(x)
  if (n < 24L || !is.finite(vx) || vx <= 0) {
    return(data.frame(Period_h = per_h, Power = 0, Threshold = 1, stringsAsFactors = FALSE))
  }
  n_p <- length(per_h)
  q_vec <- numeric(n_p)
  th_vec <- numeric(n_p)
  for (i in seq_along(per_h)) {
    p_bins <- max(4L, as.integer(round(per_h[i] * 60 / bin_min)))
    k_cyc <- floor(n / p_bins)
    if (k_cyc < 2L) {
      q_vec[i] <- 0; th_vec[i] <- stats::qchisq(1 - alpha / n_p, df = max(1L, p_bins - 1L))
      next
    }
    mat <- matrix(x[seq_len(k_cyc * p_bins)], nrow = k_cyc, ncol = p_bins, byrow = TRUE)
    # Sokolove & Bushell (1978): Qp = K N sum_h (M_h - M)^2 / sum_i (X_i - M)^2, with K complete
    # cycles, N = K P points used and M their mean; Qp ~ chi-square(P - 1) when there is no rhythm.
    n_used <- k_cyc * p_bins
    mu_t <- mean(mat)
    col_means <- colMeans(mat)
    ss_tot <- sum((mat - mu_t)^2)
    q_vec[i] <- if (ss_tot > 0) k_cyc * n_used * sum((col_means - mu_t)^2) / ss_tot else 0
    th_vec[i] <- stats::qchisq(1 - alpha / n_p, df = p_bins - 1L)
  }
  data.frame(Period_h = per_h, Power = q_vec, Threshold = th_vec, stringsAsFactors = FALSE)
}

# Lomb (1976) / Scargle (1982) / Ruf (1999) normalized periodogram
droso_lomb_scargle <- function(t_h, x, p_min = 16, p_max = 32, step_h = 0.25, alpha = 0.05) {
  ok <- is.finite(t_h) & is.finite(x)
  t_h <- t_h[ok]; x <- x[ok]
  per_h <- seq(p_min, p_max, by = step_h)
  vx <- stats::var(x)
  if (length(x) < 12L || !is.finite(vx) || vx <= 0) {
    return(data.frame(Period_h = per_h, Power = 0, Threshold = 1, stringsAsFactors = FALSE))
  }
  y <- x - mean(x)
  m_eff <- length(per_h)
  thr <- -log(1 - (1 - alpha)^(1 / m_eff))
  pwr <- vapply(per_h, function(ph) {
    w <- 2 * pi / ph
    tau <- atan2(sum(sin(2 * w * t_h)), sum(cos(2 * w * t_h))) / (2 * w)
    cs <- cos(w * (t_h - tau)); sn <- sin(w * (t_h - tau))
    c_den <- sum(cs^2); s_den <- sum(sn^2)
    term1 <- if (c_den > 0) (sum(y * cs)^2) / c_den else 0
    term2 <- if (s_den > 0) (sum(y * sn)^2) / s_den else 0
    (term1 + term2) / (2 * vx)
  }, numeric(1))
  data.frame(Period_h = per_h, Power = pwr, Threshold = rep(thr, length(per_h)), stringsAsFactors = FALSE)
}

run_droso_dam <- function(df, period_method = c("chisq", "lomb_scargle"),
                          p_min = 16, p_max = 32, alpha = 0.05) {
  period_method <- match.arg(period_method)
  if (!is.data.frame(df) || nrow(df) < 12L) stop("DAM dataset requires at least 12 time bins.", call. = FALSE)

  c_day <- droso_pick_col(df, c("Day", "Days"))
  c_zt  <- droso_pick_col(df, c("ZT_h", "ZT", "Time_h", "Hour"))
  c_ph  <- droso_pick_col(df, c("Phase", "Regime"))
  c_lt  <- droso_pick_col(df, c("Light", "Lights"))
  c_id  <- droso_pick_col(df, c("Fly_ID", "Fly", "Channel", "ID"))
  c_grp <- droso_pick_col(df, c("Group", "Genotype", "Treatment"))
  c_cnt <- droso_pick_col(df, c("Counts", "Activity", "Count"))
  c_slp <- droso_pick_col(df, c("Sleep_min", "Sleep"))
  if (is.null(c_zt) || is.null(c_cnt)) stop("DAM table must contain time ('ZT_h') and activity ('Counts') columns.", call. = FALSE)

  d <- data.frame(
    Day       = if (!is.null(c_day)) as.integer(df[[c_day]]) else 1L,
    ZT_h      = suppressWarnings(as.numeric(df[[c_zt]])),
    Phase     = if (!is.null(c_ph)) as.character(df[[c_ph]]) else "LD",
    Light     = if (!is.null(c_lt)) as.integer(df[[c_lt]]) else as.integer(suppressWarnings(as.numeric(df[[c_zt]])) < 12),
    Fly_ID    = if (!is.null(c_id)) as.character(df[[c_id]]) else "Fly_1",
    Group     = if (!is.null(c_grp)) as.character(df[[c_grp]]) else "Cohort",
    Counts    = pmax(0, suppressWarnings(as.numeric(df[[c_cnt]]))),
    Sleep_raw = if (!is.null(c_slp)) suppressWarnings(as.numeric(df[[c_slp]])) else NA_real_,
    stringsAsFactors = FALSE
  )
  d <- d[is.finite(d$ZT_h) & is.finite(d$Counts), , drop = FALSE]
  lv_grp <- unique(d$Group)
  d$t_h <- (d$Day - min(d$Day)) * 24 + d$ZT_h
  d <- d[order(match(d$Group, lv_grp), d$Fly_ID, d$t_h), , drop = FALSE]

  # Infer bin size in minutes
  dts <- unlist(lapply(split(d$t_h, d$Fly_ID), diff))
  bin_min <- stats::median(dts[dts > 0] * 60, na.rm = TRUE)
  if (!is.finite(bin_min) || bin_min <= 0) bin_min <- 30

  sleep_rule <- if (!is.null(c_slp) && any(is.finite(d$Sleep_raw))) "imported" else if (bin_min <= 5) "5min" else "coarse"
  sleep_note <- if (sleep_rule == "coarse") sprintf(
    "Sleep is approximate: with %g-min bins and no Sleep_min column, only bins with zero beam crossings count as sleep. The standard definition (5 min of continuous immobility) needs 1-min bins or pre-scored sleep, so these totals underestimate sleep and bout counts are not comparable with published values.", bin_min) else NULL
  if (sleep_rule == "imported") {
    d$Sleep_min <- pmax(0, pmin(bin_min, ifelse(is.finite(d$Sleep_raw), d$Sleep_raw, 0)))
  } else if (sleep_rule == "5min") {
    # Score 5-min immobility bouts directly from beam breaks
    d$Sleep_min <- 0
    for (fid in unique(d$Fly_ID)) {
      idx <- which(d$Fly_ID == fid)
      rl <- rle(d$Counts[idx] == 0)
      re <- cumsum(rl$lengths); rs <- c(1L, utils::head(re, -1L) + 1L)
      for (r in which(rl$values & (rl$lengths * bin_min >= 5))) {
        d$Sleep_min[idx[rs[r]:re[r]]] <- bin_min
      }
    }
  } else {
    # Coarse bins without explicit Sleep_min column
    d$Sleep_min <- ifelse(d$Counts == 0, bin_min, 0)
  }
  d$Sleep_raw <- NULL

  d$Group <- factor(d$Group, levels = lv_grp)

  # Per-fly LD metrics + DD circadian periodogram
  fly_rows <- list(); pgram_list <- list()
  for (fid in unique(d$Fly_ID)) {
    sub <- d[d$Fly_ID == fid, , drop = FALSE]
    ld <- sub[sub$Phase == "LD", , drop = FALSE]
    if (!nrow(ld)) ld <- sub
    n_ld_days <- max(1, length(unique(ld$Day)))

    tot_slp <- sum(ld$Sleep_min) / n_ld_days
    day_slp <- sum(ld$Sleep_min[ld$ZT_h < 12]) / n_ld_days
    ngt_slp <- sum(ld$Sleep_min[ld$ZT_h >= 12]) / n_ld_days

    # Sleep bouts & mean duration (consecutive bins where majority of bin is asleep)
    slp_flag <- ld$Sleep_min >= 0.5 * bin_min
    rl <- rle(slp_flag)
    n_bouts <- sum(rl$values) / n_ld_days
    mean_bout <- if (sum(rl$values) > 0) mean(rl$lengths[rl$values] * bin_min) else 0

    # Latency to first sleep episode after ZT12 across LD days
    lats <- vapply(unique(ld$Day), function(dy) {
      nl <- ld[ld$Day == dy & ld$ZT_h >= 12, , drop = FALSE]
      hit <- which(nl$Sleep_min >= 0.5 * bin_min)[1]
      if (is.na(hit)) NA_real_ else (nl$ZT_h[hit] - 12) * 60
    }, numeric(1))
    slp_lat <- if (any(is.finite(lats))) mean(lats, na.rm = TRUE) else NA_real_

    # Waking activity (counts per active non-sleeping minute)
    wake_mins <- sum(pmax(0, bin_min - ld$Sleep_min))
    wake_act <- if (wake_mins > 0) sum(ld$Counts) / wake_mins else NA_real_

    # Harrisingh et al. (2007) Anticipation Index: sum activity in final 3h / total 6h pre-transition
    # Morning anticipation (ZT 21-24 vs 18-24); Evening anticipation (ZT 9-12 vs 6-12)
    m_pre6 <- sum(ld$Counts[ld$ZT_h >= 18 & ld$ZT_h < 24])
    m_pre3 <- sum(ld$Counts[ld$ZT_h >= 21 & ld$ZT_h < 24])
    e_pre6 <- sum(ld$Counts[ld$ZT_h >= 6 & ld$ZT_h < 12])
    e_pre3 <- sum(ld$Counts[ld$ZT_h >= 9 & ld$ZT_h < 12])
    m_ant <- if (m_pre6 > 0) m_pre3 / m_pre6 else NA_real_
    e_ant <- if (e_pre6 > 0) e_pre3 / e_pre6 else NA_real_

    # DD periodogram (or full series if only LD supplied)
    dd <- sub[sub$Phase == "DD", , drop = FALSE]
    if (nrow(dd) < 24L) dd <- sub
    pg <- if (period_method == "chisq") {
      droso_chisq_periodogram(dd$Counts, bin_min = bin_min, p_min = p_min, p_max = p_max, alpha = alpha)
    } else {
      droso_lomb_scargle(dd$t_h, dd$Counts, p_min = p_min, p_max = p_max, alpha = alpha)
    }
    pg$Fly_ID <- fid; pg$Group <- as.character(sub$Group[1])
    pgram_list[[fid]] <- pg
    pk_i <- which.max(pg$Power)
    rhy <- isTRUE(pg$Power[pk_i] > pg$Threshold[pk_i])

    fly_rows[[fid]] <- data.frame(
      Fly_ID = fid, Group = as.character(sub$Group[1]),
      Total_Sleep_min = tot_slp, Day_Sleep_min = day_slp, Night_Sleep_min = ngt_slp,
      Sleep_Bouts = n_bouts, Mean_Bout_min = mean_bout, Sleep_Latency_min = slp_lat,
      Waking_Activity = wake_act, Morning_Anticipation = m_ant, Evening_Anticipation = e_ant,
      Tau_h = if (rhy) pg$Period_h[pk_i] else NA_real_, Power = pg$Power[pk_i],
      Threshold = pg$Threshold[pk_i], Rhythmic = rhy, stringsAsFactors = FALSE
    )
  }

  fly_tbl <- do.call(rbind, fly_rows); rownames(fly_tbl) <- NULL
  pgram_df <- do.call(rbind, pgram_list); rownames(pgram_df) <- NULL

  # Genotype summary table
  grp_summary <- do.call(rbind, lapply(lv_grp, function(g) {
    sub <- fly_tbl[fly_tbl$Group == g, , drop = FALSE]
    data.frame(
      Group = g, N_flies = nrow(sub),
      Total_Sleep_mean = mean(sub$Total_Sleep_min, na.rm = TRUE),
      Total_Sleep_SD   = stats::sd(sub$Total_Sleep_min, na.rm = TRUE),
      Day_Sleep_mean   = mean(sub$Day_Sleep_min, na.rm = TRUE),
      Night_Sleep_mean = mean(sub$Night_Sleep_min, na.rm = TRUE),
      Sleep_Bouts_mean = mean(sub$Sleep_Bouts, na.rm = TRUE),
      Bout_Len_mean    = mean(sub$Mean_Bout_min, na.rm = TRUE),
      Pct_Rhythmic     = 100 * mean(sub$Rhythmic),
      Tau_h_mean       = if (any(is.finite(sub$Tau_h))) mean(sub$Tau_h, na.rm = TRUE) else NA_real_,
      Tau_h_SD         = if (sum(is.finite(sub$Tau_h)) >= 2L) stats::sd(sub$Tau_h, na.rm = TRUE) else NA_real_,
      stringsAsFactors = FALSE
    )
  }))

  # Statistical comparisons across key sleep & circadian endpoints
  cmp_list <- lapply(c("Total_Sleep_min", "Day_Sleep_min", "Night_Sleep_min", "Sleep_Bouts", "Tau_h"), function(m) {
    droso_group_compare(fly_tbl[[m]], fly_tbl$Group, metric_name = m, alpha = alpha)$omnibus
  })
  tests_tbl <- do.call(rbind, Filter(Negate(is.null), cmp_list))

  p_refs <- if (period_method == "chisq") "sokolove1978" else c("lomb1976", "scargle1982", "ruf1999")
  refs <- unique(c("shaw2000", "hendricks2000", "harrisingh2007", p_refs, "cichewicz2018", "geissmann2019", "welch"))
  methods_txt <- sprintf(
    "Locomotor counts (%g-min bins) %s LD sleep architecture and morning/evening anticipation indices (Harrisingh et al. 2007) were compared across groups by Welch tests on fly-level summaries. Free-running circadian periodicity (tau) under DD was quantified using the %s periodogram (%.0f-%.0f h scan).",
    bin_min,
    switch(sleep_rule,
      imported = "were analysed using the sleep minutes supplied with the data (Sleep_min column; sleep conventionally defined as at least 5 minutes of continuous immobility, Shaw et al. 2000; Hendricks et al. 2000).",
      "5min" = "were scored for sleep using the 5-minute continuous immobility criterion (Shaw et al. 2000; Hendricks et al. 2000).",
      coarse = sprintf("were too coarse for the 5-minute immobility criterion (Shaw et al. 2000; Hendricks et al. 2000), so sleep was approximated as %g-min bins without any beam crossing, which underestimates sleep.", bin_min)),
    if (period_method == "chisq") "Sokolove-Bushell chi-square" else "Lomb-Scargle",
    p_min, p_max
  )

  list(
    data = d, bin_min = bin_min, groups = lv_grp, sleep_rule = sleep_rule, sleep_note = sleep_note,
    fly_metrics = fly_tbl, summary = grp_summary, tests = tests_tbl,
    periodogram = pgram_df, period_method = period_method,
    refs = refs, methods_text = methods_txt
  )
}

plot_droso_dam <- function(res, view = c("sleep_profile", "activity_profile", "actogram", "periodogram"), spec = NULL) {
  view <- match.arg(view)
  sp <- droso_base_spec(spec, box = TRUE)
  lv <- res$groups
  cols <- group_cols(sp, lv)
  sh <- droso_shape(sp); ps <- sp$point_size %||% 2.3; lw <- sp$line_width %||% 0.75

  if (view %in% c("sleep_profile", "activity_profile")) {
    d <- res$data
    ld <- d[d$Phase == "LD", , drop = FALSE]; if (!nrow(ld)) ld <- d
    y_col <- if (view == "sleep_profile") "Sleep_min" else "Counts"
    # First average per fly per ZT bin across LD days, then compute group mean +/- SEM across flies
    fly_zt <- stats::aggregate(stats::as.formula(paste(y_col, "~ Group + Fly_ID + ZT_h")), data = ld, FUN = mean)
    sm <- do.call(rbind, lapply(split(fly_zt, list(fly_zt$Group, fly_zt$ZT_h), drop = TRUE), function(sub) {
      v <- sub[[y_col]]
      m <- mean(v); se <- if (length(v) > 1L) stats::sd(v) / sqrt(length(v)) else 0
      data.frame(Group = sub$Group[1], ZT_h = sub$ZT_h[1], Mean = m, Lo = m - se, Hi = m + se, stringsAsFactors = FALSE)
    }))
    sm$Group <- factor(sm$Group, levels = lv)
    sm <- sm[order(sm$Group, sm$ZT_h), , drop = FALSE]

    p <- ggplot2::ggplot(sm, ggplot2::aes(ZT_h, Mean, colour = Group, fill = Group)) +
      ggplot2::annotate("rect", xmin = 12, xmax = 24, ymin = -Inf, ymax = Inf, fill = "#0F172A", alpha = 0.08) +
      ggplot2::geom_ribbon(ggplot2::aes(ymin = Lo, ymax = Hi), alpha = 0.16, colour = NA) +
      ggplot2::geom_line(linewidth = lw * 1.2) +
      ggplot2::geom_point(shape = sh, size = ps * 0.75, alpha = sp$point_alpha) +
      ggplot2::scale_colour_manual(values = cols, name = NULL) +
      ggplot2::scale_fill_manual(values = cols, guide = "none")
    return(droso_finalize_plot(p, sp,
      def_title = if (view == "sleep_profile") "24-Hour LD Sleep Profile" else "24-Hour LD Activity Eduction Profile",
      def_sub = sprintf("White phase ZT 0-12 | Shaded dark phase ZT 12-24 | %g-min bins (mean +/- SEM)", res$bin_min),
      def_x = "Zeitgeber Time (ZT, h)",
      def_y = if (view == "sleep_profile") sprintf("Sleep (min per %g-min bin)", res$bin_min) else sprintf("Counts per %g-min bin", res$bin_min),
      x_breaks = seq(0, 24, by = 4)
    ))
  }

  if (view == "actogram") {
    d <- res$data
    grp_t <- stats::aggregate(Counts ~ Group + Day + ZT_h, data = d, FUN = mean)
    mx <- max(grp_t$Counts, na.rm = TRUE); if (!is.finite(mx) || mx <= 0) mx <- 1
    days <- sort(unique(grp_t$Day))
    # Build standard double-plotted actogram (row dy plots Day dy on 0..24h and Day dy+1 on 24..48h)
    acto <- do.call(rbind, lapply(days, function(dy) {
      d1 <- grp_t[grp_t$Day == dy, , drop = FALSE]
      d2 <- grp_t[grp_t$Day == dy + 1L, , drop = FALSE]
      out1 <- data.frame(Group = d1$Group, Acto_Day = dy, ZT_dbl = d1$ZT_h, Val = pmin(1, d1$Counts / mx) * 0.85, stringsAsFactors = FALSE)
      if (nrow(d2)) {
        out2 <- data.frame(Group = d2$Group, Acto_Day = dy, ZT_dbl = d2$ZT_h + 24, Val = pmin(1, d2$Counts / mx) * 0.85, stringsAsFactors = FALSE)
        rbind(out1, out2)
      } else out1
    }))
    acto$Group <- factor(acto$Group, levels = lv)
    p <- ggplot2::ggplot(acto) +
      ggplot2::annotate("rect", xmin = 12, xmax = 24, ymin = -Inf, ymax = Inf, fill = "#0F172A", alpha = 0.08) +
      ggplot2::annotate("rect", xmin = 36, xmax = 48, ymin = -Inf, ymax = Inf, fill = "#0F172A", alpha = 0.08) +
      ggplot2::geom_segment(ggplot2::aes(x = ZT_dbl, xend = ZT_dbl, y = -Acto_Day, yend = -Acto_Day + Val, colour = Group),
                            linewidth = lw * 1.1) +
      ggplot2::facet_wrap(~Group, ncol = 1L) +
      ggplot2::scale_colour_manual(values = cols, guide = "none")
    return(droso_finalize_plot(p, sp,
      def_title = "Double-Plotted Activity Actogram (48 h)",
      def_sub = "Days stacked top to bottom; grey shading marks ZT 12-24 / ZT 36-48",
      def_x = "Double-plotted Time (h)", def_y = "Experimental Day (-Day)",
      x_breaks = seq(0, 48, by = 12)
    ))
  }

  # Circadian Periodogram view
  pg <- res$periodogram
  sm_pg <- do.call(rbind, lapply(split(pg, list(pg$Group, pg$Period_h), drop = TRUE), function(sub) {
    v <- sub$Power; m <- mean(v); se <- if (length(v) > 1L) stats::sd(v) / sqrt(length(v)) else 0
    data.frame(Group = sub$Group[1], Period_h = sub$Period_h[1], Power = m, Lo = m - se, Hi = m + se,
               Threshold = mean(sub$Threshold), stringsAsFactors = FALSE)
  }))
  sm_pg$Group <- factor(sm_pg$Group, levels = lv)
  p <- ggplot2::ggplot(sm_pg, ggplot2::aes(Period_h, Power, colour = Group, fill = Group)) +
    ggplot2::geom_line(ggplot2::aes(y = Threshold), linetype = "dashed", colour = "grey35", linewidth = lw * 0.9) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = Lo, ymax = Hi), alpha = 0.14, colour = NA) +
    ggplot2::geom_line(linewidth = lw * 1.25) +
    ggplot2::geom_point(shape = sh, size = ps * 0.85, alpha = sp$point_alpha) +
    ggplot2::scale_colour_manual(values = cols, name = NULL) +
    ggplot2::scale_fill_manual(values = cols, guide = "none")
  droso_finalize_plot(p, sp,
    def_title = if (res$period_method == "chisq") "Sokolove-Bushell Chi-Square Periodogram" else "Lomb-Scargle Circadian Periodogram",
    def_sub = "Dashed line = alpha = 0.05 significance threshold; solid curves = group mean +/- SEM",
    def_x = "Period (h)", def_y = "Periodogram Power"
  )
}

# 3. Locomotion (Climbing / RING), CAFE Feeding, T-maze, Courtship, CCRT ------

run_droso_climbing <- function(df, metric = c("pct_passed", "height"), alpha = 0.05) {
  metric <- match.arg(metric)
  if (!is.data.frame(df) || nrow(df) < 3L) stop("Climbing dataset needs at least 3 rows.", call. = FALSE)
  c_age  <- droso_pick_col(df, c("Age_Days", "Age", "Day", "Days"))
  c_grp  <- droso_pick_col(df, c("Group", "Genotype", "Treatment"))
  c_vial <- droso_pick_col(df, c("Vial", "Replicate"))
  c_pass <- droso_pick_col(df, c("Passed", "Climbed"))
  c_tot  <- droso_pick_col(df, c("Total", "N"))
  c_ht   <- droso_pick_col(df, c("Mean_Height_cm", "Height_cm", "Height", "Climbing_Index"))
  if (is.null(c_age) || is.null(c_grp)) stop("Climbing table requires Age_Days and Group columns.", call. = FALSE)

  d <- data.frame(
    Age_Days = suppressWarnings(as.numeric(df[[c_age]])),
    Group    = as.character(df[[c_grp]]),
    Vial     = if (!is.null(c_vial)) as.character(df[[c_vial]]) else paste0("R", seq_len(nrow(df))),
    stringsAsFactors = FALSE
  )
  if (metric == "pct_passed" && !is.null(c_pass) && !is.null(c_tot)) {
    p_n <- pmax(0, suppressWarnings(as.numeric(df[[c_pass]])))
    t_n <- pmax(1, suppressWarnings(as.numeric(df[[c_tot]])))
    d$Value <- pmin(100, 100 * p_n / t_n)
    y_label <- "Climbing pass rate (%)"
  } else if (!is.null(c_ht)) {
    d$Value <- suppressWarnings(as.numeric(df[[c_ht]]))
    y_label <- "Mean climbing height (cm)"
  } else {
    stop("Provide either Passed + Total columns or Mean_Height_cm column.", call. = FALSE)
  }
  d <- d[is.finite(d$Age_Days) & is.finite(d$Value), , drop = FALSE]
  lv <- unique(d$Group); d$Group <- factor(d$Group, levels = lv)

  # Aggregate to vial level first to avoid pseudoreplication
  vial_df <- stats::aggregate(Value ~ Group + Age_Days + Vial, data = d, FUN = mean)
  sm <- do.call(rbind, lapply(split(vial_df, list(vial_df$Group, vial_df$Age_Days), drop = TRUE), function(sub) {
    m <- mean(sub$Value); sd_v <- if (nrow(sub) > 1L) stats::sd(sub$Value) else NA_real_
    se_v <- if (is.finite(sd_v)) sd_v / sqrt(nrow(sub)) else NA_real_
    data.frame(Group = sub$Group[1], Age_Days = sub$Age_Days[1], N_vials = nrow(sub),
               Mean = m, SD = sd_v, SEM = se_v, stringsAsFactors = FALSE)
  }))

  # Fit logistic decline curve per group when >= 3 distinct ages exist -> estimate A50
  a50_rows <- lapply(lv, function(g) {
    sg <- sm[sm$Group == g, , drop = FALSE]
    if (nrow(sg) < 3L) return(NULL)
    top_v <- max(sg$Mean, na.rm = TRUE)
    if (!is.finite(top_v) || top_v <= 0) return(NULL)
    prop_y <- pmin(0.995, pmax(0.005, sg$Mean / max(top_v, if (metric == "pct_passed") 100 else top_v)))
    fit <- tryCatch(
      suppressWarnings(stats::glm(cbind(round(prop_y * 100), round((1 - prop_y) * 100)) ~ Age_Days,
                                  data = sg, family = stats::binomial())),
      error = function(e) NULL
    )
    a50 <- NA_real_
    if (!is.null(fit)) {
      co <- stats::coef(fit)
      if (is.finite(co[1]) && is.finite(co[2]) && abs(co[2]) > 1e-6) a50 <- -co[1] / co[2]
    }
    data.frame(Group = g, Peak_Perf = top_v, A50_Days = a50,
               Decline_Slope = if (!is.null(fit)) unname(stats::coef(fit)[2]) else NA_real_,
               Note = droso_age_note(a50, sg$Age_Days),
               stringsAsFactors = FALSE, row.names = NULL)
  })
  a50_tbl <- do.call(rbind, Filter(Negate(is.null), a50_rows))

  # Two-way / mixed-effects check across vials & ages
  p_int <- NA_real_; tests_tbl <- NULL
  if (length(lv) >= 2L && length(unique(vial_df$Age_Days)) >= 2L) {
    vial_df$AgeF <- factor(vial_df$Age_Days)
    aov_m <- tryCatch(stats::aov(Value ~ Group * AgeF, data = vial_df), error = function(e) NULL)
    if (!is.null(aov_m)) {
      at <- as.data.frame(summary(aov_m)[[1L]])
      tests_tbl <- data.frame(Term = trimws(rownames(at)), df = at$Df, F_val = at$`F value`,
                              p_value = at$`Pr(>F)`, stringsAsFactors = FALSE)
      p_int <- at$`Pr(>F)`[grep("Group:AgeF", rownames(at))[1]]
    }
  } else {
    tests_tbl <- droso_group_compare(vial_df$Value, vial_df$Group, y_label, alpha)$omnibus
  }

  refs <- unique(c("gargano2005", "nichols2012", "lazic2010", "lazic2018", "wilson1927"))
  methods_txt <- sprintf(
    "Negative geotaxis (RING) assays were analysed at the replicate-vial level (n = %d group-age vial means) to avoid within-vial pseudoreplication (Gargano et al. 2005; Lazic 2010). Age-related locomotor decline A50 was estimated by binomial logistic regression across ages%s.",
    nrow(vial_df),
    if (is.finite(p_int)) sprintf(" (Group x Age interaction p = %s)", format.pval(p_int, digits = 3)) else ""
  )
  list(data = d, vial_data = vial_df, summary = sm, a50 = a50_tbl, tests = tests_tbl,
       y_label = y_label, refs = refs, methods_text = methods_txt)
}

plot_droso_climbing <- function(res, spec = NULL) {
  sp <- droso_base_spec(spec, box = TRUE)
  sm <- res$summary; lv <- levels(res$data$Group); cols <- group_cols(sp, lv)
  sm$Group <- factor(sm$Group, levels = lv)
  sh <- droso_shape(sp); ps <- sp$point_size %||% 2.5; lw <- sp$line_width %||% 0.75

  p <- ggplot2::ggplot(sm, ggplot2::aes(Age_Days, Mean, colour = Group)) +
    ggplot2::geom_point(data = res$vial_data, ggplot2::aes(Age_Days, Value, colour = Group),
                        alpha = 0.35, size = ps * 0.75, shape = sh, inherit.aes = FALSE) +
    ggplot2::geom_line(linewidth = lw * 1.3) +
    ggplot2::geom_point(shape = sh, size = ps * 1.25)
  if (any(is.finite(sm$SEM))) {
    se <- sm[is.finite(sm$SEM), , drop = FALSE]
    xr <- max(1, diff(range(sm$Age_Days)))
    p <- p + ggplot2::geom_errorbar(data = se, ggplot2::aes(x = Age_Days, ymin = Mean - SEM, ymax = Mean + SEM, colour = Group),
                                    inherit.aes = FALSE, width = xr * 0.03, linewidth = lw)
  }
  p <- p + ggplot2::scale_colour_manual(values = cols, name = NULL)
  droso_finalize_plot(p, sp, def_title = "Negative Geotaxis / Climbing Decline",
                      def_sub = "Faint markers = vial replicates; solid curves = group mean +/- SEM",
                      def_x = "Age (days)", def_y = res$y_label)
}

run_droso_cafe <- function(df, ul_per_mm = 5 / 32, alpha = 0.05) {
  if (!is.data.frame(df) || nrow(df) < 3L) stop("CAFE table needs at least 3 rows.", call. = FALSE)
  c_day  <- droso_pick_col(df, c("Day", "Days"))
  c_grp  <- droso_pick_col(df, c("Group", "Genotype", "Treatment"))
  c_vial <- droso_pick_col(df, c("Vial", "Replicate"))
  c_fl   <- droso_pick_col(df, c("Flies", "N_Flies", "Live_Flies"))
  c_dmm  <- droso_pick_col(df, c("Displacement_mm", "Drop_mm", "Intake_mm", "Capillary_mm", "Intake_uL"))
  c_chb  <- droso_pick_col(df, c("ChoiceB_mm", "FoodB_mm", "B_mm"))
  if (is.null(c_grp) || is.null(c_fl) || is.null(c_dmm)) {
    stop("CAFE table needs Group, Flies (0 for evaporation blanks), and Displacement_mm columns.", call. = FALSE)
  }
  conv <- if (grepl("_ul$|^ul$", tolower(c_dmm))) 1 else ul_per_mm

  d <- data.frame(
    Day   = if (!is.null(c_day)) suppressWarnings(as.numeric(df[[c_day]])) else 1,
    Group = as.character(df[[c_grp]]),
    Vial  = if (!is.null(c_vial)) as.character(df[[c_vial]]) else paste0("V", seq_len(nrow(df))),
    Flies = suppressWarnings(as.numeric(df[[c_fl]])),
    Raw_uL = suppressWarnings(as.numeric(df[[c_dmm]])) * conv,
    B_uL   = if (!is.null(c_chb)) suppressWarnings(as.numeric(df[[c_chb]])) * conv else NA_real_,
    stringsAsFactors = FALSE
  )
  d <- d[is.finite(d$Raw_uL) & is.finite(d$Flies), , drop = FALSE]

  # Subtract mean evaporation blank per day (or global blank if per-day blank absent)
  is_blank <- d$Flies <= 0 | grepl("evap|blank", tolower(d$Group))
  blanks <- d[is_blank, , drop = FALSE]
  exp_d  <- d[!is_blank & d$Flies > 0, , drop = FALSE]
  if (!nrow(exp_d)) stop("No non-blank experimental vials with Flies > 0 found.", call. = FALSE)

  evap_global_a <- if (nrow(blanks)) mean(blanks$Raw_uL, na.rm = TRUE) else 0
  evap_global_b <- if (nrow(blanks) && any(is.finite(blanks$B_uL))) mean(blanks$B_uL, na.rm = TRUE) else 0

  exp_d$Evap_uL <- vapply(exp_d$Day, function(dy) {
    sub_b <- blanks[blanks$Day == dy, , drop = FALSE]
    if (nrow(sub_b)) mean(sub_b$Raw_uL, na.rm = TRUE) else evap_global_a
  }, numeric(1))
  exp_d$Net_uL <- pmax(0, exp_d$Raw_uL - exp_d$Evap_uL)
  exp_d$uL_per_Fly <- exp_d$Net_uL / exp_d$Flies

  has_choice <- any(is.finite(exp_d$B_uL))
  if (has_choice) {
    evb <- vapply(exp_d$Day, function(dy) {
      sub_b <- blanks[blanks$Day == dy & is.finite(blanks$B_uL), , drop = FALSE]
      if (nrow(sub_b)) mean(sub_b$B_uL, na.rm = TRUE) else evap_global_b
    }, numeric(1))
    exp_d$Net_B_uL <- pmax(0, exp_d$B_uL - evb)
    exp_d$B_per_Fly <- exp_d$Net_B_uL / exp_d$Flies
    denom <- exp_d$uL_per_Fly + exp_d$B_per_Fly
    exp_d$Pref_Index <- ifelse(denom > 0, (exp_d$uL_per_Fly - exp_d$B_per_Fly) / denom, NA_real_)
  }

  lv <- unique(exp_d$Group); exp_d$Group <- factor(exp_d$Group, levels = lv)
  # Vial-level mean daily intake and cumulative intake
  exp_d <- exp_d[order(exp_d$Group, exp_d$Vial, exp_d$Day), , drop = FALSE]
  exp_d$Cum_uL_per_Fly <- stats::ave(exp_d$uL_per_Fly, paste(exp_d$Group, exp_d$Vial), FUN = cumsum)

  vial_sm <- stats::aggregate(uL_per_Fly ~ Group + Vial, data = exp_d, FUN = mean)
  vial_cum <- stats::aggregate(uL_per_Fly ~ Group + Vial, data = exp_d, FUN = sum)
  names(vial_cum)[3L] <- "Total_uL_per_Fly"
  vial_sm <- merge(vial_sm, vial_cum, by = c("Group", "Vial"))
  if (has_choice) {
    v_pi <- stats::aggregate(Pref_Index ~ Group + Vial, data = exp_d, FUN = mean)
    vial_sm <- merge(vial_sm, v_pi, by = c("Group", "Vial"))
  }

  summary_tbl <- do.call(rbind, lapply(lv, function(g) {
    sub <- vial_sm[vial_sm$Group == g, , drop = FALSE]
    data.frame(
      Group = g, N_vials = nrow(sub),
      Evap_Mean_uL = mean(exp_d$Evap_uL[exp_d$Group == g], na.rm = TRUE),
      Daily_uL_Fly_Mean = mean(sub$uL_per_Fly), Daily_SD = stats::sd(sub$uL_per_Fly),
      Cumulative_uL_Fly_Mean = mean(sub$Total_uL_per_Fly),
      Pref_Index_Mean = if (has_choice) mean(sub$Pref_Index, na.rm = TRUE) else NA_real_,
      stringsAsFactors = FALSE
    )
  }))

  cmp_daily <- droso_group_compare(vial_sm$uL_per_Fly, vial_sm$Group, "Daily intake (uL/fly/day)", alpha)
  refs <- unique(c("ja2007", "diegelmann2017", "lazic2010", "welch"))
  methods_txt <- sprintf(
    "Liquid consumption in the CAFE assay (Ja et al. 2007; Diegelmann et al. 2017) was corrected by subtracting daily cell-free evaporation control capillaries (mean %.2f uL/day) and normalised per live fly per vial.",
    evap_global_a
  )
  list(data = exp_d, vial_summary = vial_sm, summary = summary_tbl, tests = cmp_daily$omnibus,
       pairwise = cmp_daily$pairwise, has_choice = has_choice, refs = refs, methods_text = methods_txt)
}

plot_droso_cafe <- function(res, view = c("daily", "cumulative", "preference"), spec = NULL) {
  view <- match.arg(view)
  sp <- droso_base_spec(spec, box = TRUE)
  d <- res$data; lv <- levels(d$Group); cols <- group_cols(sp, lv)
  sh <- droso_shape(sp); ps <- sp$point_size %||% 2.5; lw <- sp$line_width %||% 0.75

  if (view == "preference") {
    if (!isTRUE(res$has_choice)) {
      return(ggplot2::ggplot() + ggplot2::annotate("text", 0, 0, label = "Two-choice Preference Index requires a ChoiceB_mm column.") + ggplot2::theme_void())
    }
    vs <- res$vial_summary; vs$Group <- factor(vs$Group, levels = lv)
    sm <- stats::aggregate(Pref_Index ~ Group, data = vs, FUN = function(x) c(m = mean(x), se = stats::sd(x) / sqrt(length(x))))
    sm_df <- data.frame(Group = factor(sm$Group, levels = lv), m = sm$Pref_Index[, "m"], se = sm$Pref_Index[, "se"])
    p <- ggplot2::ggplot(vs, ggplot2::aes(Group, Pref_Index, colour = Group)) +
      ggplot2::geom_hline(yintercept = 0, linetype = "dashed", colour = "grey40") +
      ggplot2::geom_jitter(width = 0.12, size = ps, shape = sh, alpha = sp$point_alpha) +
      ggplot2::geom_errorbar(data = sm_df, ggplot2::aes(x = Group, ymin = m - se, ymax = m + se, colour = Group),
                             inherit.aes = FALSE, width = 0.18, linewidth = lw * 1.1) +
      ggplot2::scale_colour_manual(values = cols, name = NULL)
    return(droso_finalize_plot(p, sp, def_title = "CAFE Two-Choice Feeding Preference Index",
                               def_sub = "PI = (Capillary A - B) / (A + B); dashed line = 0 (no preference)",
                               def_x = "Group", def_y = "Preference Index", discrete_x = TRUE))
  }

  y_col <- if (view == "cumulative") "Cum_uL_per_Fly" else "uL_per_Fly"
  d$.y <- d[[y_col]]
  sm <- do.call(rbind, lapply(split(d, list(d$Group, d$Day), drop = TRUE), function(sub) {
    v <- sub[[y_col]]
    m <- mean(v); se <- if (length(v) > 1L) stats::sd(v) / sqrt(length(v)) else 0
    data.frame(Group = sub$Group[1], Day = sub$Day[1], Mean = m, Lo = m - se, Hi = m + se, stringsAsFactors = FALSE)
  }))
  sm$Group <- factor(sm$Group, levels = lv)
  p <- ggplot2::ggplot(sm, ggplot2::aes(Day, Mean, colour = Group)) +
    ggplot2::geom_point(data = d, ggplot2::aes(Day, .y, colour = Group),
                        alpha = 0.35, size = ps * 0.75, shape = sh, inherit.aes = FALSE) +
    ggplot2::geom_line(linewidth = lw * 1.25) +
    ggplot2::geom_point(shape = sh, size = ps * 1.25) +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = Lo, ymax = Hi), width = 0.12, linewidth = lw) +
    ggplot2::scale_colour_manual(values = cols, name = NULL)
  droso_finalize_plot(p, sp,
    def_title = if (view == "cumulative") "CAFE Cumulative Food Intake" else "CAFE Daily Food Intake (Evaporation-Corrected)",
    def_sub = "Evaporation-blank subtracted; vial replicates and group mean +/- SEM",
    def_x = "Day", def_y = if (view == "cumulative") "Cumulative intake (uL / fly)" else "Daily intake (uL / fly / day)"
  )
}

run_droso_tmaze <- function(df, alpha = 0.05) {
  if (!is.data.frame(df) || nrow(df) < 2L) stop("T-maze table needs at least 2 rows.", call. = FALSE)
  c_grp <- droso_pick_col(df, c("Group", "Genotype", "Treatment"))
  c_oa  <- droso_pick_col(df, c("OdorA_N", "A_N", "Choice_A", "N_A"))
  c_ob  <- droso_pick_col(df, c("OdorB_N", "B_N", "Choice_B", "N_B"))
  c_ra  <- droso_pick_col(df, c("Reciprocal_OdorA_N", "Recip_A_N", "Recip_A"))
  c_rb  <- droso_pick_col(df, c("Reciprocal_OdorB_N", "Recip_B_N", "Recip_B"))
  c_pi  <- droso_pick_col(df, c("PI", "LI", "Preference_Index", "Learning_Index"))

  grp <- if (!is.null(c_grp)) as.character(df[[c_grp]]) else rep("Group", nrow(df))
  if (!is.null(c_oa) && !is.null(c_ob)) {
    oa <- suppressWarnings(as.numeric(df[[c_oa]])); ob <- suppressWarnings(as.numeric(df[[c_ob]]))
    pi1 <- (oa - ob) / pmax(1, oa + ob)
    if (!is.null(c_ra) && !is.null(c_rb)) {
      ra <- suppressWarnings(as.numeric(df[[c_ra]])); rb <- suppressWarnings(as.numeric(df[[c_rb]]))
      # In reciprocal pairing (CS+ flipped to Odor B), PI2 favours B over A
      pi2 <- (rb - ra) / pmax(1, ra + rb)
      pi_val <- 0.5 * (pi1 + pi2)
    } else {
      pi_val <- pi1
    }
  } else if (!is.null(c_pi)) {
    pi_val <- suppressWarnings(as.numeric(df[[c_pi]]))
  } else {
    stop("T-maze table needs OdorA_N & OdorB_N columns (or a pre-computed PI column).", call. = FALSE)
  }

  ok <- is.finite(pi_val) & !is.na(grp)
  d <- data.frame(Replicate = seq_len(sum(ok)), Group = factor(grp[ok], levels = unique(grp[ok])),
                  PI = pi_val[ok], stringsAsFactors = FALSE)
  lv <- levels(d$Group)

  # One-sample tests vs PI = 0 per group (Holm-adjusted)
  vs0 <- do.call(rbind, lapply(lv, function(g) {
    v <- d$PI[d$Group == g]
    tt <- tryCatch(stats::t.test(v, mu = 0), error = function(e) NULL)
    wt <- tryCatch(suppressWarnings(stats::wilcox.test(v, mu = 0)), error = function(e) NULL)
    data.frame(
      Group = g, n = length(v), Mean_PI = mean(v), SD = stats::sd(v),
      CI_lo = if (!is.null(tt)) tt$conf.int[1] else NA_real_,
      CI_hi = if (!is.null(tt)) tt$conf.int[2] else NA_real_,
      p_vs_0_t = if (!is.null(tt)) tt$p.value else NA_real_,
      p_vs_0_wilcox = if (!is.null(wt)) wt$p.value else NA_real_,
      stringsAsFactors = FALSE
    )
  }))
  vs0$p_adj_Holm <- stats::p.adjust(vs0$p_vs_0_t, "holm")

  cmp <- droso_group_compare(d$PI, d$Group, "Preference / Learning Index", alpha)
  refs <- unique(c("tully1985", "nichols2012", "welch", "wilcoxon", "holm"))
  methods_txt <- "Preference/Learning Index was computed as (N_CS+ - N_CS-) / (N_CS+ + N_CS-), averaging reciprocal odor pairings when supplied (Tully & Quinn 1985). Deviation from chance (PI = 0) was tested via one-sample t-tests with Holm correction and between-group differences via Welch tests."
  list(data = d, summary = vs0, tests = cmp$omnibus, pairwise = cmp$pairwise, refs = refs, methods_text = methods_txt)
}

plot_droso_tmaze <- function(res, spec = NULL) {
  sp <- droso_base_spec(spec, box = TRUE)
  d <- res$data; sm <- res$summary; lv <- levels(d$Group); cols <- group_cols(sp, lv)
  sm$Group <- factor(sm$Group, levels = lv)
  sh <- droso_shape(sp); ps <- sp$point_size %||% 2.5; lw <- sp$line_width %||% 0.75

  p <- ggplot2::ggplot(d, ggplot2::aes(Group, PI, colour = Group)) +
    ggplot2::geom_hline(yintercept = 0, linetype = "dashed", colour = "grey40", linewidth = lw * 0.9) +
    ggplot2::geom_jitter(width = 0.14, size = ps * 1.05, shape = sh, alpha = sp$point_alpha) +
    ggplot2::geom_errorbar(data = sm, ggplot2::aes(x = Group, ymin = CI_lo, ymax = CI_hi, colour = Group),
                           inherit.aes = FALSE, width = 0.22, linewidth = lw * 1.15) +
    ggplot2::geom_point(data = sm, ggplot2::aes(x = Group, y = Mean_PI, colour = Group),
                        inherit.aes = FALSE, shape = 95, size = ps * 3.0) +
    ggplot2::scale_colour_manual(values = cols, name = NULL)
  droso_finalize_plot(p, sp, def_title = "T-Maze Preference / Learning Index",
                      def_sub = "Horizontal bar +/- 95% CI; dashed line = 0 (chance expectation)",
                      def_x = "Group", def_y = "Preference / Learning Index (PI)", discrete_x = TRUE)
}

run_droso_courtship <- function(df, n_boot = 1000L, alpha = 0.05) {
  if (!is.data.frame(df) || nrow(df) < 4L) stop("Courtship dataset requires at least 4 flies.", call. = FALSE)
  c_grp <- droso_pick_col(df, c("Group", "Genotype"))
  c_trn <- droso_pick_col(df, c("Training", "Condition"))
  c_obs <- droso_pick_col(df, c("Obs_Window_s", "Window_s", "Total_s"))
  c_ct  <- droso_pick_col(df, c("Courtship_Time_s", "Courtship_s"))
  c_ci  <- droso_pick_col(df, c("CI", "Courtship_Index"))
  c_lc  <- droso_pick_col(df, c("Courtship_Latency_s", "Latency_Courtship_s"))
  c_cr  <- droso_pick_col(df, c("Courted", "Court_Event"))
  c_lm  <- droso_pick_col(df, c("Copulation_Latency_s", "Latency_Copulation_s", "Mating_Latency_s"))
  c_mt  <- droso_pick_col(df, c("Mated", "Mating_Event"))

  grp <- if (!is.null(c_grp)) as.character(df[[c_grp]]) else rep("Genotype", nrow(df))
  trn <- if (!is.null(c_trn)) as.character(df[[c_trn]]) else rep("Naive", nrow(df))
  ci <- if (!is.null(c_ci)) {
    suppressWarnings(as.numeric(df[[c_ci]]))
  } else if (!is.null(c_ct) && !is.null(c_obs)) {
    suppressWarnings(as.numeric(df[[c_ct]])) / pmax(1, suppressWarnings(as.numeric(df[[c_obs]])))
  } else {
    stop("Provide either CI or Courtship_Time_s + Obs_Window_s columns.", call. = FALSE)
  }

  d <- data.frame(
    Group = grp, Training = trn, Series = paste(grp, trn, sep = " | "), CI = pmin(1, pmax(0, ci)),
    Courtship_Latency = if (!is.null(c_lc)) suppressWarnings(as.numeric(df[[c_lc]])) else NA_real_,
    Courted = if (!is.null(c_cr)) as.integer(df[[c_cr]]) else NA_integer_,
    Copulation_Latency = if (!is.null(c_lm)) suppressWarnings(as.numeric(df[[c_lm]])) else NA_real_,
    Mated = if (!is.null(c_mt)) as.integer(df[[c_mt]]) else NA_integer_,
    stringsAsFactors = FALSE
  )
  d <- d[is.finite(d$CI), , drop = FALSE]
  lv_ser <- unique(d$Series)
  d$Series <- factor(d$Series, levels = lv_ser)

  ci_tbl <- do.call(rbind, lapply(lv_ser, function(sr) {
    sub <- d[d$Series == sr, , drop = FALSE]
    m_ci <- mean(sub$CI); sd_ci <- stats::sd(sub$CI)
    m_pct <- if (any(sub$Mated %in% c(0L, 1L))) 100 * mean(sub$Mated == 1L, na.rm = TRUE) else NA_real_
    data.frame(Series = sr, Group = sub$Group[1], Training = sub$Training[1], n = nrow(sub),
               Mean_CI = m_ci, Median_CI = stats::median(sub$CI), SD_CI = sd_ci,
               Pct_Mated = m_pct, stringsAsFactors = FALSE)
  }))

  # Courtship Suppression / Learning Index per genotype if Naive & Trained both exist
  li_rows <- lapply(unique(d$Group), function(g) {
    sub <- d[d$Group == g, , drop = FALSE]
    nv <- sub$CI[tolower(sub$Training) == "naive"]
    tr <- sub$CI[tolower(sub$Training) == "trained"]
    if (!length(nv) || !length(tr) || mean(nv) <= 0) return(NULL)
    mw <- suppressWarnings(stats::wilcox.test(nv, tr))
    li <- (mean(nv) - mean(tr)) / mean(nv)
    set.seed(11)
    boot_li <- replicate(min(1000L, n_boot), {
      bn <- mean(sample(nv, length(nv), replace = TRUE))
      bt <- mean(sample(tr, length(tr), replace = TRUE))
      if (bn > 0) (bn - bt) / bn else NA_real_
    })
    boot_li <- boot_li[is.finite(boot_li)]
    qs <- if (length(boot_li) >= 20L) stats::quantile(boot_li, c(0.025, 0.975), names = FALSE) else c(NA_real_, NA_real_)
    data.frame(Group = g, Naive_CI = mean(nv), Trained_CI = mean(tr),
               Learning_Index = li, LI_Boot_95lo = qs[1], LI_Boot_95hi = qs[2],
               Mann_Whitney_p = mw$p.value, stringsAsFactors = FALSE)
  })
  li_tbl <- do.call(rbind, Filter(Negate(is.null), li_rows))

  lat_fit <- NULL; lat_p <- NA_real_
  if (sum(is.finite(d$Copulation_Latency) & d$Mated %in% c(0L, 1L)) >= 4L) {
    dl <- d[is.finite(d$Copulation_Latency) & d$Mated %in% c(0L, 1L), , drop = FALSE]
    dl$group <- dl$Series
    lat_fit <- survival::survfit(survival::Surv(Copulation_Latency, Mated) ~ group, data = dl)
    if (nlevels(droplevels(dl$group)) >= 2L) {
      sd_l <- survival::survdiff(survival::Surv(Copulation_Latency, Mated) ~ group, data = dl)
      lat_p <- stats::pchisq(sd_l$chisq, df = nlevels(droplevels(dl$group)) - 1L, lower.tail = FALSE)
    }
  }

  refs <- unique(c("siegel1979", "kamyshev1999", "nichols2012", "mann_whitney", "kaplan_meier", "efron_tib"))
  methods_txt <- "Courtship Index (CI = fraction of observation window spent courting) and Learning Index (LI = [CI_naive - CI_trained] / CI_naive; Kamyshev et al. 1999) were analysed using nonparametric Mann-Whitney U tests with bootstrap 95% CIs (1,000 resamples). Right-censored copulation latency was evaluated by Kaplan-Meier cumulative incidence curves (Siegel & Hall 1979)."
  list(data = d, summary = ci_tbl, learning = li_tbl, lat_fit = lat_fit, lat_p = lat_p,
       refs = refs, methods_text = methods_txt)
}

plot_droso_courtship <- function(res, view = c("ci", "latency"), spec = NULL) {
  view <- match.arg(view)
  sp <- droso_base_spec(spec, box = TRUE)
  lv <- levels(res$data$Series); cols <- group_cols(sp, lv)
  sh <- droso_shape(sp); ps <- sp$point_size %||% 2.5; lw <- sp$line_width %||% 0.75

  if (view == "latency") {
    if (is.null(res$lat_fit)) {
      return(ggplot2::ggplot() + ggplot2::annotate("text", 0, 0, label = "Copulation_Latency_s and Mated (0/1) columns required for latency curves.") + ggplot2::theme_void())
    }
    km <- km_curves(res$lat_fit, lv)
    km$group <- factor(km$group, levels = lv)
    km$cum_mated <- (1 - km$surv) * 100
    p <- ggplot2::ggplot(km, ggplot2::aes(time, cum_mated, colour = group)) +
      ggplot2::geom_step(linewidth = lw * 1.3) +
      ggplot2::scale_colour_manual(values = cols, name = NULL)
    return(droso_finalize_plot(p, sp, def_title = "Cumulative Copulation Latency (Right-Censored)",
                               def_sub = if (is.finite(res$lat_p)) sprintf("Log-rank p = %s", format.pval(res$lat_p, digits = 3)) else "",
                               def_x = "Latency (s)", def_y = "Cumulative flies mated (%)"))
  }

  sm <- res$summary; sm$Series <- factor(sm$Series, levels = lv)
  p <- ggplot2::ggplot(res$data, ggplot2::aes(Series, CI, colour = Series)) +
    ggplot2::geom_jitter(width = 0.14, size = ps, shape = sh, alpha = sp$point_alpha * 0.8) +
    ggplot2::geom_errorbar(data = sm, ggplot2::aes(x = Series, ymin = pmax(0, Mean_CI - SD_CI), ymax = pmin(1, Mean_CI + SD_CI), colour = Series),
                           inherit.aes = FALSE, width = 0.22, linewidth = lw * 1.1) +
    ggplot2::geom_point(data = sm, ggplot2::aes(x = Series, y = Mean_CI, colour = Series),
                        inherit.aes = FALSE, shape = 95, size = ps * 3.0) +
    ggplot2::scale_colour_manual(values = cols, name = NULL) +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 20, hjust = 1))
  droso_finalize_plot(p, sp, def_title = "Drosophila Courtship Index (CI)",
                      def_sub = "Mean +/- SD overlaid on individual male observations",
                      def_x = "Group | Condition", def_y = "Courtship Index (fraction of time)", discrete_x = TRUE)
}

run_droso_ccrt <- function(df, alpha = 0.05) {
  if (!is.data.frame(df) || nrow(df) < 4L) stop("Chill coma recovery dataset requires at least 4 rows.", call. = FALSE)
  c_grp <- droso_pick_col(df, c("Group", "Genotype", "Line"))
  c_t   <- droso_pick_col(df, c("Recovery_Min", "Time_Min", "Recovery_Time", "Time"))
  c_ev  <- droso_pick_col(df, c("Recovered", "Event", "Status"))
  if (is.null(c_grp) || is.null(c_t)) stop("CCRT table requires Group and Recovery_Min columns.", call. = FALSE)

  d <- data.frame(
    Group = as.character(df[[c_grp]]),
    time  = pmax(0, suppressWarnings(as.numeric(df[[c_t]]))),
    event = if (!is.null(c_ev)) as.integer(df[[c_ev]]) else 1L,
    stringsAsFactors = FALSE
  )
  d <- d[is.finite(d$time) & d$event %in% c(0L, 1L), , drop = FALSE]
  lv <- unique(d$Group); d$Group <- factor(d$Group, levels = lv); d$group <- d$Group
  fit <- survival::survfit(survival::Surv(time, event) ~ group, data = d)

  sm <- do.call(rbind, lapply(lv, function(g) {
    sub <- d[d$Group == g, , drop = FALSE]
    f1 <- survival::survfit(survival::Surv(time, event) ~ 1, data = sub)
    qt <- stats::quantile(f1, probs = c(0.25, 0.50, 0.75))$quantile
    data.frame(Group = g, n = nrow(sub), Pct_Recovered = 100 * mean(sub$event == 1L),
               Median_Recovery_Min = unname(qt[2L]), Q25 = unname(qt[1L]), Q75 = unname(qt[3L]),
               stringsAsFactors = FALSE)
  }))

  omni <- NULL; pairwise <- NULL
  if (length(lv) >= 2L) {
    lr <- droso_weighted_logrank(d$time, d$event, d$Group, "logrank")
    gb <- droso_weighted_logrank(d$time, d$event, d$Group, "gehan")
    omni <- data.frame(
      Test = c("Log-rank (Mantel-Cox)", "Gehan-Breslow-Wilcoxon"),
      Chi_sq = c(lr$chisq, gb$chisq), df = c(lr$df, gb$df), p_value = c(lr$p, gb$p),
      stringsAsFactors = FALSE
    )
    if (length(lv) > 2L) {
      prs <- utils::combn(lv, 2L)
      pv <- apply(prs, 2L, function(g) {
        sub <- d[d$Group %in% g, , drop = FALSE]; sub$Group <- droplevels(sub$Group)
        droso_weighted_logrank(sub$time, sub$event, sub$Group, "logrank")$p
      })
      pairwise <- data.frame(Group1 = prs[1L, ], Group2 = prs[2L, ], p_raw = pv,
                             p_adj_Holm = stats::p.adjust(pv, "holm"), stringsAsFactors = FALSE)
    }
  }
  refs <- unique(c("david1998", "kaplan_meier", "mantel", "gehan1965", "survival_pkg"))
  methods_txt <- sprintf(
    "Chill coma recovery times (David et al. 1998) were analysed with right-censoring for non-recovered flies using Kaplan-Meier cumulative recovery curves and compared via log-rank and Gehan-Breslow tests%s.",
    if (!is.null(omni)) sprintf(" (log-rank p = %s)", format.pval(omni$p_value[1], digits = 3)) else ""
  )
  list(data = d, fit = fit, summary = sm, tests = omni, pairwise = pairwise, refs = refs, methods_text = methods_txt)
}

plot_droso_ccrt <- function(res, spec = NULL) {
  sp <- droso_base_spec(spec, box = TRUE)
  lv <- levels(res$data$Group); cols <- group_cols(sp, lv)
  lw <- sp$line_width %||% 0.75
  km <- km_curves(res$fit, lv); km$group <- factor(km$group, levels = lv)
  km$rec_pct <- (1 - km$surv) * 100
  p <- ggplot2::ggplot(km, ggplot2::aes(time, rec_pct, colour = group)) +
    ggplot2::geom_step(linewidth = lw * 1.35) +
    ggplot2::scale_colour_manual(values = cols, name = NULL)
  sub_t <- if (!is.null(res$tests)) sprintf("Log-rank chi^2 = %.2f, p = %s", res$tests$Chi_sq[1], format.pval(res$tests$p_value[1], digits = 3)) else ""
  droso_finalize_plot(p, sp, def_title = "Chill Coma Recovery Time (CCRT)",
                      def_sub = sub_t, def_x = "Recovery time after cold exposure (min)",
                      def_y = "Cumulative flies recovered (%)")
}

# 4. Development Timing, Fecundity & Smurf Gut Barrier ------------------------

run_droso_dev <- function(df, alpha = 0.05) {
  if (!is.data.frame(df) || nrow(df) < 3L) stop("Development table needs at least 3 time-point rows.", call. = FALSE)
  c_hr   <- droso_pick_col(df, c("Hours_AEL", "Hours", "Time_h", "Age_h"))
  c_grp  <- droso_pick_col(df, c("Group", "Genotype", "Treatment"))
  c_vial <- droso_pick_col(df, c("Vial", "Replicate"))
  c_init <- droso_pick_col(df, c("Initial_Eggs", "Eggs", "Total_Eggs", "Larvae"))
  c_pup  <- droso_pick_col(df, c("Pupariated", "Pupae"))
  c_em   <- droso_pick_col(df, c("Eclosed_Male", "Males"))
  c_ef   <- droso_pick_col(df, c("Eclosed_Female", "Females"))
  c_et   <- droso_pick_col(df, c("Eclosed", "Adults"))
  if (is.null(c_hr) || is.null(c_grp) || is.null(c_init)) {
    stop("Development table needs Hours_AEL, Group, and Initial_Eggs columns.", call. = FALSE)
  }

  em <- if (!is.null(c_em)) pmax(0, suppressWarnings(as.numeric(df[[c_em]]))) else rep(0, nrow(df))
  ef <- if (!is.null(c_ef)) pmax(0, suppressWarnings(as.numeric(df[[c_ef]]))) else rep(0, nrow(df))
  et <- if (!is.null(c_et)) pmax(0, suppressWarnings(as.numeric(df[[c_et]]))) else (em + ef)
  pup <- if (!is.null(c_pup)) pmax(0, suppressWarnings(as.numeric(df[[c_pup]]))) else rep(0, nrow(df))

  d <- data.frame(
    Hours_AEL    = suppressWarnings(as.numeric(df[[c_hr]])),
    Group        = as.character(df[[c_grp]]),
    Vial         = if (!is.null(c_vial)) as.character(df[[c_vial]]) else "V1",
    Initial_Eggs = pmax(1, suppressWarnings(as.numeric(df[[c_init]]))),
    Pupariated   = pup, Eclosed_Male = em, Eclosed_Female = ef, Eclosed_Total = et,
    stringsAsFactors = FALSE
  )
  d <- d[is.finite(d$Hours_AEL), , drop = FALSE]
  lv <- unique(d$Group); d$Group <- factor(d$Group, levels = lv)
  d <- d[order(d$Group, d$Vial, d$Hours_AEL), , drop = FALSE]

  key <- paste(d$Group, d$Vial)
  d$Cum_Pup  <- stats::ave(d$Pupariated, key, FUN = cumsum)
  d$Cum_Ecl  <- stats::ave(d$Eclosed_Total, key, FUN = cumsum)
  d$Pct_Pup  <- pmin(100, 100 * d$Cum_Pup / d$Initial_Eggs)
  d$Pct_Ecl  <- pmin(100, 100 * d$Cum_Ecl / d$Initial_Eggs)

  # Per-vial T50 (50% of final pupariated / eclosed in that vial) by linear interpolation
  v_rows <- lapply(split(d, list(d$Group, d$Vial), drop = TRUE), function(sub) {
    sub <- sub[order(sub$Hours_AEL), , drop = FALSE]
    interp_50 <- function(cum_v) {
      mx <- max(cum_v, na.rm = TRUE)
      if (!is.finite(mx) || mx <= 0) return(NA_real_)
      stats::approx(x = cum_v / mx, y = sub$Hours_AEL, xout = 0.5, ties = mean)$y
    }
    tot_eggs <- max(sub$Initial_Eggs, na.rm = TRUE)
    tot_p <- max(sub$Cum_Pup, na.rm = TRUE); tot_e <- max(sub$Cum_Ecl, na.rm = TRUE)
    m_sum <- sum(sub$Eclosed_Male, na.rm = TRUE); f_sum <- sum(sub$Eclosed_Female, na.rm = TRUE)
    data.frame(
      Group = as.character(sub$Group[1]), Vial = sub$Vial[1],
      T50_Pupariation_h = interp_50(sub$Cum_Pup), T50_Eclosion_h = interp_50(sub$Cum_Ecl),
      Egg_to_Pupa_pct = 100 * tot_p / tot_eggs, Egg_to_Adult_pct = 100 * tot_e / tot_eggs,
      Males = m_sum, Females = f_sum,
      stringsAsFactors = FALSE
    )
  })
  vial_tbl <- do.call(rbind, v_rows)
  vial_tbl$Group <- factor(vial_tbl$Group, levels = lv)

  summary_tbl <- do.call(rbind, lapply(lv, function(g) {
    sub <- vial_tbl[vial_tbl$Group == g, , drop = FALSE]
    m_tot <- sum(sub$Males); f_tot <- sum(sub$Females); mf_tot <- m_tot + f_tot
    sex_p <- if (mf_tot > 0L) stats::binom.test(m_tot, mf_tot, p = 0.5)$p.value else NA_real_
    data.frame(
      Group = g, Vials = nrow(sub),
      T50_Pup_Mean_h = mean(sub$T50_Pupariation_h, na.rm = TRUE),
      T50_Ecl_Mean_h = mean(sub$T50_Eclosion_h, na.rm = TRUE),
      T50_Ecl_SD     = stats::sd(sub$T50_Eclosion_h, na.rm = TRUE),
      Egg_Pupa_pct   = mean(sub$Egg_to_Pupa_pct, na.rm = TRUE),
      Egg_Adult_pct  = mean(sub$Egg_to_Adult_pct, na.rm = TRUE),
      Sex_Ratio_PctM = if (mf_tot > 0) 100 * m_tot / mf_tot else NA_real_,
      Sex_Ratio_Binom_p = sex_p,
      stringsAsFactors = FALSE
    )
  }))

  cmp_t50 <- droso_group_compare(vial_tbl$T50_Eclosion_h, vial_tbl$Group, "Eclosion T50 (h AEL)", alpha)
  cmp_via <- droso_group_compare(vial_tbl$Egg_to_Adult_pct, vial_tbl$Group, "Egg-to-adult viability (%)", alpha)
  tests_tbl <- rbind(cmp_t50$omnibus, cmp_via$omnibus)

  refs <- unique(c("lazic2010", "lazic2018", "wilson1927", "clopper1934", "welch"))
  methods_txt <- "Cumulative pupariation and eclosion kinetics were normalised to initial egg counts per replicate vial; T50 (50% transition time after egg laying) and egg-to-adult viability (%) were computed per vial and compared across groups using Welch tests (Lazic 2010). Adult sex-ratio balance was tested against 1:1 with exact binomial tests."
  list(data = d, vial_summary = vial_tbl, summary = summary_tbl, tests = tests_tbl,
       refs = refs, methods_text = methods_txt)
}

plot_droso_dev <- function(res, view = c("timing", "viability"), spec = NULL) {
  view <- match.arg(view)
  sp <- droso_base_spec(spec, box = TRUE)
  lv <- levels(res$data$Group); cols <- group_cols(sp, lv)
  sh <- droso_shape(sp); ps <- sp$point_size %||% 2.3; lw <- sp$line_width %||% 0.75

  if (view == "viability") {
    vs <- res$vial_summary; vs$Group <- factor(vs$Group, levels = lv)
    sm <- stats::aggregate(Egg_to_Adult_pct ~ Group, data = vs, FUN = function(x) c(m = mean(x), sd = stats::sd(x)))
    sm_df <- data.frame(Group = factor(sm$Group, levels = lv), m = sm$Egg_to_Adult_pct[, "m"], sd = sm$Egg_to_Adult_pct[, "sd"])
    p <- ggplot2::ggplot(sm_df, ggplot2::aes(Group, m, fill = Group, colour = Group)) +
      ggplot2::geom_col(alpha = 0.35, width = 0.55, linewidth = lw) +
      ggplot2::geom_errorbar(ggplot2::aes(ymin = pmax(0, m - sd), ymax = pmin(100, m + sd)), width = 0.18, linewidth = lw) +
      ggplot2::geom_jitter(data = vs, ggplot2::aes(Group, Egg_to_Adult_pct, colour = Group),
                           width = 0.10, size = ps, shape = sh, inherit.aes = FALSE) +
      ggplot2::scale_colour_manual(values = cols, name = NULL) +
      ggplot2::scale_fill_manual(values = cols, guide = "none")
    return(droso_finalize_plot(p, sp, def_title = "Egg-to-Adult Developmental Viability",
                               def_sub = "Bars = group mean +/- SD; points = independent vials",
                               def_x = "Group", def_y = "Viability (%)", discrete_x = TRUE))
  }

  # Eclosion & Pupariation cumulative curves
  d <- res$data
  sm <- do.call(rbind, lapply(split(d, list(d$Group, d$Hours_AEL), drop = TRUE), function(sub) {
    data.frame(
      Group = sub$Group[1], Hours_AEL = sub$Hours_AEL[1],
      Pupariation = mean(sub$Pct_Pup), Eclosion = mean(sub$Pct_Ecl), stringsAsFactors = FALSE
    )
  }))
  long_c <- rbind(
    data.frame(Group = sm$Group, Hours_AEL = sm$Hours_AEL, Pct = sm$Pupariation, Stage = "Pupariation", stringsAsFactors = FALSE),
    data.frame(Group = sm$Group, Hours_AEL = sm$Hours_AEL, Pct = sm$Eclosion,    Stage = "Eclosion", stringsAsFactors = FALSE)
  )
  long_c$Group <- factor(long_c$Group, levels = lv)
  long_c$Stage <- factor(long_c$Stage, levels = c("Pupariation", "Eclosion"))
  p <- ggplot2::ggplot(long_c, ggplot2::aes(Hours_AEL, Pct, colour = Group, linetype = Stage)) +
    ggplot2::geom_line(linewidth = lw * 1.25) +
    ggplot2::geom_point(shape = sh, size = ps * 0.9, alpha = sp$point_alpha) +
    ggplot2::scale_linetype_manual(values = c(Pupariation = "dashed", Eclosion = "solid"), name = "Stage") +
    ggplot2::scale_colour_manual(values = cols, name = NULL)
  droso_finalize_plot(p, sp, def_title = "Developmental Timing (Pupariation & Eclosion)",
                      def_sub = "Dashed = cumulative % pupariation; solid = cumulative % adult eclosion",
                      def_x = "Hours after egg laying (h AEL)", def_y = "Cumulative (% of initial eggs)")
}

run_droso_fecundity <- function(df, alpha = 0.05) {
  if (!is.data.frame(df) || nrow(df) < 3L) stop("Fecundity table requires at least 3 rows.", call. = FALSE)
  c_day  <- droso_pick_col(df, c("Day", "Days", "Age_Days"))
  c_grp  <- droso_pick_col(df, c("Group", "Genotype", "Treatment"))
  c_vial <- droso_pick_col(df, c("Vial", "Replicate"))
  c_fem  <- droso_pick_col(df, c("Live_Females", "Females", "N_Females"))
  c_egg  <- droso_pick_col(df, c("Eggs", "Egg_Count"))
  c_hat  <- droso_pick_col(df, c("Hatched", "Larvae_Hatched"))
  if (is.null(c_day) || is.null(c_grp) || is.null(c_egg)) {
    stop("Fecundity table needs Day, Group, and Eggs columns.", call. = FALSE)
  }

  d <- data.frame(
    Day          = suppressWarnings(as.numeric(df[[c_day]])),
    Group        = as.character(df[[c_grp]]),
    Vial         = if (!is.null(c_vial)) as.character(df[[c_vial]]) else paste0("V", seq_len(nrow(df))),
    Live_Females = if (!is.null(c_fem)) pmax(1, suppressWarnings(as.numeric(df[[c_fem]]))) else 1,
    Eggs         = pmax(0, suppressWarnings(as.numeric(df[[c_egg]]))),
    Hatched      = if (!is.null(c_hat)) pmax(0, suppressWarnings(as.numeric(df[[c_hat]]))) else NA_real_,
    stringsAsFactors = FALSE
  )
  d <- d[is.finite(d$Day) & is.finite(d$Eggs), , drop = FALSE]
  d$Eggs_per_Female <- d$Eggs / d$Live_Females
  d$Hatch_pct <- ifelse(d$Eggs > 0 & is.finite(d$Hatched), pmin(100, 100 * d$Hatched / d$Eggs), NA_real_)
  lv <- unique(d$Group); d$Group <- factor(d$Group, levels = lv)
  d <- d[order(d$Group, d$Vial, d$Day), , drop = FALSE]

  # Cumulative AUC per vial using trapezoidal integration + mean daily rate
  v_rows <- lapply(split(d, list(d$Group, d$Vial), drop = TRUE), function(sub) {
    sub <- sub[order(sub$Day), , drop = FALSE]
    auc <- if (nrow(sub) >= 2L) sum(diff(sub$Day) * 0.5 * (sub$Eggs_per_Female[-1L] + sub$Eggs_per_Female[-nrow(sub)])) else sub$Eggs_per_Female[1L]
    data.frame(
      Group = as.character(sub$Group[1]), Vial = sub$Vial[1],
      Cumulative_AUC = auc, Mean_Daily_Eggs = mean(sub$Eggs_per_Female),
      Mean_Hatch_pct = if (any(is.finite(sub$Hatch_pct))) mean(sub$Hatch_pct, na.rm = TRUE) else NA_real_,
      stringsAsFactors = FALSE
    )
  })
  vial_tbl <- do.call(rbind, v_rows)
  vial_tbl$Group <- factor(vial_tbl$Group, levels = lv)

  # Add running cumulative per vial for plotting
  d$Cum_Eggs_per_Female <- stats::ave(seq_len(nrow(d)), paste(d$Group, d$Vial), FUN = function(ii) {
    if (length(ii) < 2L) return(d$Eggs_per_Female[ii])
    dy <- d$Day[ii]; eg <- d$Eggs_per_Female[ii]
    c(eg[1L], eg[1L] + cumsum(diff(dy) * 0.5 * (eg[-1L] + eg[-length(eg)])))
  })

  summary_tbl <- do.call(rbind, lapply(lv, function(g) {
    sub <- vial_tbl[vial_tbl$Group == g, , drop = FALSE]
    data.frame(
      Group = g, Vials = nrow(sub),
      Cumulative_AUC_Mean = mean(sub$Cumulative_AUC), AUC_SD = stats::sd(sub$Cumulative_AUC),
      Daily_Mean = mean(sub$Mean_Daily_Eggs), Hatchability_pct = if (any(is.finite(sub$Mean_Hatch_pct))) mean(sub$Mean_Hatch_pct, na.rm = TRUE) else NA_real_,
      stringsAsFactors = FALSE
    )
  }))

  cmp_auc <- droso_group_compare(vial_tbl$Cumulative_AUC, vial_tbl$Group, "Cumulative fecundity (AUC)", alpha)
  refs <- unique(c("lazic2010", "lazic2018", "welch"))
  methods_txt <- "Daily fecundity (eggs/female/day) was integrated over age by trapezoidal AUC per replicate vial to quantify cumulative reproductive output and compared across groups by Welch tests on vial-level summaries (Lazic 2010)."
  list(data = d, vial_summary = vial_tbl, summary = summary_tbl, tests = cmp_auc$omnibus,
       pairwise = cmp_auc$pairwise, refs = refs, methods_text = methods_txt)
}

plot_droso_fecundity <- function(res, view = c("daily", "cumulative"), spec = NULL) {
  view <- match.arg(view)
  sp <- droso_base_spec(spec, box = TRUE)
  d <- res$data; lv <- levels(d$Group); cols <- group_cols(sp, lv)
  sh <- droso_shape(sp); ps <- sp$point_size %||% 2.4; lw <- sp$line_width %||% 0.75
  y_col <- if (view == "cumulative") "Cum_Eggs_per_Female" else "Eggs_per_Female"
  d$.y <- d[[y_col]]

  sm <- do.call(rbind, lapply(split(d, list(d$Group, d$Day), drop = TRUE), function(sub) {
    v <- sub[[y_col]]
    m <- mean(v); se <- if (length(v) > 1L) stats::sd(v) / sqrt(length(v)) else 0
    data.frame(Group = sub$Group[1], Day = sub$Day[1], Mean = m, Lo = m - se, Hi = m + se, stringsAsFactors = FALSE)
  }))
  sm$Group <- factor(sm$Group, levels = lv)
  ew_d <- max(0.15, diff(range(sm$Day)) * 0.025)
  p <- ggplot2::ggplot(sm, ggplot2::aes(Day, Mean, colour = Group)) +
    ggplot2::geom_point(data = d, ggplot2::aes(Day, .y, colour = Group),
                        alpha = 0.32, size = ps * 0.75, shape = sh, inherit.aes = FALSE) +
    ggplot2::geom_line(linewidth = lw * 1.25) +
    ggplot2::geom_point(shape = sh, size = ps * 1.2) +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = Lo, ymax = Hi), width = ew_d, linewidth = lw) +
    ggplot2::scale_colour_manual(values = cols, name = NULL)
  droso_finalize_plot(p, sp,
    def_title = if (view == "cumulative") "Cumulative Lifetime Fecundity (Eggs/Female)" else "Daily Age-Specific Fecundity",
    def_sub = "Vial replicates overlaid with group mean +/- SEM",
    def_x = "Day", def_y = if (view == "cumulative") "Cumulative eggs / female" else "Eggs / female / day"
  )
}

run_droso_smurf <- function(df, alpha = 0.05) {
  if (!is.data.frame(df) || nrow(df) < 3L) stop("Smurf dataset requires at least 3 rows.", call. = FALSE)
  c_age <- droso_pick_col(df, c("Age_Days", "Age", "Day", "Days"))
  c_grp <- droso_pick_col(df, c("Group", "Genotype", "Treatment"))
  c_smf <- droso_pick_col(df, c("Smurf_N", "Smurfs", "Positive"))
  c_tot <- droso_pick_col(df, c("Total_Alive", "Total", "N"))
  if (is.null(c_age) || is.null(c_grp) || is.null(c_smf) || is.null(c_tot)) {
    stop("Smurf table needs Age_Days, Group, Smurf_N, and Total_Alive columns.", call. = FALSE)
  }

  d <- data.frame(
    Age_Days    = suppressWarnings(as.numeric(df[[c_age]])),
    Group       = as.character(df[[c_grp]]),
    Smurf_N     = pmax(0, suppressWarnings(as.numeric(df[[c_smf]]))),
    Total_Alive = pmax(1, suppressWarnings(as.numeric(df[[c_tot]]))),
    stringsAsFactors = FALSE
  )
  d$Smurf_N <- pmin(d$Smurf_N, d$Total_Alive)
  d <- d[is.finite(d$Age_Days), , drop = FALSE]
  lv <- unique(d$Group); d$Group <- factor(d$Group, levels = lv)

  # Aggregate per (Group, Age_Days) for Wilson CI
  age_sm <- do.call(rbind, lapply(split(d, list(d$Group, d$Age_Days), drop = TRUE), function(sub) {
    ks <- sum(sub$Smurf_N); ns <- sum(sub$Total_Alive)
    w <- droso_wilson(ks, ns)
    data.frame(Group = sub$Group[1], Age_Days = sub$Age_Days[1], Smurfs = ks, Total = ns,
               Pct_Smurf = w$prop * 100, Lo = w$lo * 100, Hi = w$hi * 100, stringsAsFactors = FALSE)
  }))

  # Logistic GLM per group -> S50 (age at 50% Smurf prevalence)
  s50_rows <- lapply(lv, function(g) {
    sg <- d[d$Group == g, , drop = FALSE]
    fit <- tryCatch(
      suppressWarnings(stats::glm(cbind(Smurf_N, Total_Alive - Smurf_N) ~ Age_Days,
                                  data = sg, family = stats::binomial())),
      error = function(e) NULL
    )
    s50 <- NA_real_; slp <- NA_real_
    if (!is.null(fit)) {
      co <- stats::coef(fit)
      if (is.finite(co[1]) && is.finite(co[2]) && abs(co[2]) > 1e-6) {
        s50 <- -co[1] / co[2]; slp <- co[2]
      }
    }
    data.frame(Group = g, S50_Days = s50, Logistic_Slope = unname(slp),
               Max_Pct_Smurf = max(age_sm$Pct_Smurf[age_sm$Group == g], na.rm = TRUE),
               Note = droso_age_note(s50, sg$Age_Days),
               stringsAsFactors = FALSE, row.names = NULL)
  })
  summary_tbl <- do.call(rbind, s50_rows)

  # Joint GLM LRT comparing Group effect controlling for Age_Days
  tests_tbl <- NULL
  if (length(lv) >= 2L) {
    m0 <- tryCatch(suppressWarnings(stats::glm(cbind(Smurf_N, Total_Alive - Smurf_N) ~ Age_Days, data = d, family = stats::binomial())), error = function(e) NULL)
    m1 <- tryCatch(suppressWarnings(stats::glm(cbind(Smurf_N, Total_Alive - Smurf_N) ~ Age_Days + Group, data = d, family = stats::binomial())), error = function(e) NULL)
    if (!is.null(m0) && !is.null(m1)) {
      an <- stats::anova(m0, m1, test = "Chisq")
      tests_tbl <- data.frame(Test = "Binomial GLM Group effect (adjusted for Age)",
                              Deviance = an$Deviance[2L], df = an$Df[2L], p_value = an$`Pr(>Chi)`[2L],
                              stringsAsFactors = FALSE)
    }
  }

  refs <- unique(c("rera2012", "martins2018", "wilson1927"))
  methods_txt <- sprintf(
    "Intestinal barrier dysfunction was scored as the proportion of Smurf-positive flies (FD&C Blue No. 1 dye leakage; Rera et al. 2012; Martins et al. 2018) with Wilson 95%% confidence intervals. Age-dependent barrier loss S50 (50%% Smurf age) and group effects were tested by binomial logistic regression%s.",
    if (!is.null(tests_tbl)) sprintf(" (p = %s)", format.pval(tests_tbl$p_value[1], digits = 3)) else ""
  )
  list(data = d, age_summary = age_sm, summary = summary_tbl, tests = tests_tbl,
       refs = refs, methods_text = methods_txt)
}

plot_droso_smurf <- function(res, spec = NULL) {
  sp <- droso_base_spec(spec, box = TRUE)
  ag <- res$age_summary; lv <- levels(res$data$Group); cols <- group_cols(sp, lv)
  ag$Group <- factor(ag$Group, levels = lv)
  sh <- droso_shape(sp); ps <- sp$point_size %||% 2.5; lw <- sp$line_width %||% 0.75

  p <- ggplot2::ggplot(ag, ggplot2::aes(Age_Days, Pct_Smurf, colour = Group)) +
    ggplot2::geom_hline(yintercept = 50, linetype = "dotted", colour = "grey45") +
    ggplot2::geom_line(linewidth = lw * 1.25) +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = Lo, ymax = Hi), width = 1.2, linewidth = lw) +
    ggplot2::geom_point(shape = sh, size = ps * 1.25) +
    ggplot2::scale_colour_manual(values = cols, name = NULL)
  sub_t <- if (!is.null(res$tests)) sprintf("GLM age-adjusted group effect: deviance = %.2f, p = %s", res$tests$Deviance[1], format.pval(res$tests$p_value[1], digits = 3)) else "Wilson 95% CI"
  droso_finalize_plot(p, sp, def_title = "Smurf Intestinal Barrier Failure Trajectory",
                      def_sub = sub_t, def_x = "Age (days)", def_y = "Smurf-positive flies (%)")
}

# 5. Fly Genetics, Balancer Viability & 3-Point Recombination Mapping ----------

run_droso_viability <- function(df, alpha = 0.05) {
  if (!is.data.frame(df) || nrow(df) < 2L) stop("Cross viability table requires at least 2 progeny classes.", call. = FALSE)
  c_cls <- droso_pick_col(df, c("Class", "Genotype", "Phenotype"), names(df)[1])
  c_obs <- droso_pick_col(df, c("Observed", "Count", "N"))
  c_exp <- droso_pick_col(df, c("Expected_Ratio", "Expected", "Ratio"))
  c_rol <- droso_pick_col(df, c("Role", "Type"))
  if (is.null(c_obs) || is.null(c_exp)) stop("Provide Class, Observed, and Expected_Ratio columns.", call. = FALSE)

  obs <- pmax(0, suppressWarnings(as.numeric(df[[c_obs]])))
  er  <- pmax(0, suppressWarnings(as.numeric(df[[c_exp]])))
  ok  <- is.finite(obs) & is.finite(er) & er > 0
  if (sum(ok) < 2L || sum(obs[ok]) < 1) stop("Need >= 2 classes with positive Expected_Ratio and counts.", call. = FALSE)

  cls <- as.character(df[[c_cls]][ok]); obs <- obs[ok]; er <- er[ok]
  role <- if (!is.null(c_rol)) as.character(df[[c_rol]][ok]) else c("Control", rep("Test", length(obs) - 1L))
  p_exp <- er / sum(er)
  tot_n <- sum(obs)
  exp_n <- tot_n * p_exp

  gof <- if (length(obs) == 2L && tot_n <= 200L) {
    bt <- stats::binom.test(round(obs[2L]), round(tot_n), p = p_exp[2L])
    list(test = "Exact binomial Goodness-of-Fit", stat = NA_real_, df = 1L, p = bt$p.value)
  } else {
    cs <- stats::chisq.test(x = obs, p = p_exp)
    list(test = "Pearson chi-square Goodness-of-Fit", stat = unname(cs$statistic), df = unname(cs$parameter), p = cs$p.value)
  }

  # Relative viability (%) of Test class(es) relative to first Control/Balancer class
  ctrl_i <- which(grepl("ctrl|control|bal", tolower(role)))[1]; if (is.na(ctrl_i)) ctrl_i <- 1L
  o_c <- obs[ctrl_i]; r_c <- er[ctrl_i]
  tbl <- data.frame(
    Class = cls, Role = role, Observed = obs, Expected_Count = exp_n, Expected_Ratio = er,
    Rel_Viability_pct = NA_real_, CI_95_lo = NA_real_, CI_95_hi = NA_real_, stringsAsFactors = FALSE
  )
  for (j in seq_along(obs)) {
    rv <- 100 * (obs[j] / er[j]) / (o_c / r_c)
    if (j == ctrl_i) {
      tbl$Rel_Viability_pct[j] <- 100
    } else if (obs[j] > 0 && o_c > 0) {
      se_l <- sqrt(1 / obs[j] + 1 / o_c)
      tbl$Rel_Viability_pct[j] <- rv
      tbl$CI_95_lo[j] <- rv * exp(-1.96 * se_l)
      tbl$CI_95_hi[j] <- rv * exp(1.96 * se_l)
    } else {
      tbl$Rel_Viability_pct[j] <- rv
    }
  }

  omni <- data.frame(Test = gof$test, Total_Progeny = tot_n, Chi_sq = gof$stat, df = gof$df, p_value = gof$p, stringsAsFactors = FALSE)
  refs <- unique(c("cochran", "clopper1934", "wilson1927"))
  methods_txt <- sprintf(
    "Observed progeny counts (N = %d) were compared against expected Mendelian/balancer ratios using %s (p = %s), and relative viability was computed against the %s reference class.",
    round(tot_n), gof$test, format.pval(gof$p, digits = 3), cls[ctrl_i]
  )
  list(summary = tbl, tests = omni, refs = refs, methods_text = methods_txt)
}

plot_droso_viability <- function(res, spec = NULL) {
  sp <- droso_base_spec(spec, box = TRUE)
  sm <- res$summary
  lv <- c("Observed", "Expected"); cols <- group_cols(sp, lv)
  long <- rbind(
    data.frame(Class = factor(sm$Class, levels = sm$Class), Series = factor("Observed", levels = lv), Count = sm$Observed),
    data.frame(Class = factor(sm$Class, levels = sm$Class), Series = factor("Expected", levels = lv), Count = sm$Expected_Count)
  )
  p <- ggplot2::ggplot(long, ggplot2::aes(Class, Count, fill = Series, colour = Series)) +
    ggplot2::geom_col(position = ggplot2::position_dodge(0.7), width = 0.6, alpha = 0.72, linewidth = sp$line_width) +
    ggplot2::scale_colour_manual(values = cols, name = NULL) +
    ggplot2::scale_fill_manual(values = cols, name = NULL)
  sub_t <- sprintf("%s: p = %s", res$tests$Test[1], format.pval(res$tests$p_value[1], digits = 3))
  droso_finalize_plot(p, sp, def_title = "Fly Cross Segregation & Viability",
                      def_sub = sub_t, def_x = "Progeny Class", def_y = "Fly Count", discrete_x = TRUE)
}

run_droso_recomb <- function(df) {
  if (!is.data.frame(df) || nrow(df) != 8L) stop("3-point testcross table must contain exactly 8 genotype classes.", call. = FALSE)
  c_pat <- droso_pick_col(df, c("Allele_Pattern", "Pattern", "Genotype", "Phenotype"), names(df)[2])
  c_cnt <- droso_pick_col(df, c("Count", "Observed", "N"), names(df)[ncol(df)])
  cnt <- suppressWarnings(as.numeric(df[[c_cnt]]))
  if (any(!is.finite(cnt)) || any(cnt < 0) || sum(cnt) < 10) stop("Provide finite non-negative progeny counts (N >= 10).", call. = FALSE)

  pats <- strsplit(trimws(as.character(df[[c_pat]])), "\\s+")
  if (any(vapply(pats, length, integer(1)) != 3L)) {
    stop("Allele_Pattern must have exactly 3 space-separated locus tokens (e.g. '+ + +', 'sc ec cv').", call. = FALSE)
  }
  pmat <- do.call(rbind, pats)

  # Top count row defines parental phase reference (0); differing allele per locus -> 1
  p1_idx <- which.max(cnt)
  bmat <- matrix(0L, nrow = 8L, ncol = 3L)
  for (j in 1:3) bmat[, j] <- as.integer(pmat[, j] != pmat[p1_idx, j])

  # Find gene names from the non-wildtype tokens across each column
  loci <- vapply(1:3, function(j) {
    u <- unique(pmat[, j])
    alt <- u[!u %in% c("+", "WT", "wt")]
    if (length(alt)) alt[1L] else paste0("L", j)
  }, character(1))

  # Group complementary pairs (code vs 1-code): parental (000/111) + three 1-vs-2 splits
  code <- apply(bmat, 1L, paste0, collapse = "")
  par_rows <- code %in% c("000", "111")
  # Single-flipped allele sums across complementary pairs:
  # Split j isolates locus j as the unique singleton vs the other two
  split_sums <- c(
    sum(cnt[code %in% c("100", "011")]),
    sum(cnt[code %in% c("010", "101")]),
    sum(cnt[code %in% c("001", "110")])
  )
  # The SMALLEST non-parental complementary pair sum corresponds to the DCO pair -> identifies the MIDDLE locus!
  mid_idx <- which.min(split_sums)
  flanks <- setdiff(1:3, mid_idx)
  f1 <- flanks[1L]; f2 <- flanks[2L]

  # Classify every row: DCO = both f1!=mid and mid!=f2? Check direct recombinants between adjacent intervals:
  tot_n <- sum(cnt)
  r1_rows <- bmat[, f1] != bmat[, mid_idx]
  r2_rows <- bmat[, mid_idx] != bmat[, f2]
  dco_rows <- r1_rows & r2_rows
  n_dco <- sum(cnt[dco_rows])
  r1 <- sum(cnt[r1_rows]) / tot_n
  r2 <- sum(cnt[r2_rows]) / tot_n

  haldane <- function(r) if (r >= 0.5) Inf else -50 * log(1 - 2 * r)
  kosambi <- function(r) if (r >= 0.5) Inf else 25 * log((1 + 2 * r) / (1 - 2 * r))

  exp_dco <- r1 * r2 * tot_n
  coc <- if (exp_dco > 0) n_dco / exp_dco else NA_real_
  interf <- if (is.finite(coc)) 1 - coc else NA_real_

  intervals <- data.frame(
    Interval = c(paste(loci[f1], "-", loci[mid_idx]), paste(loci[mid_idx], "-", loci[f2]),
                 paste("Sum of intervals", loci[f1], "-", loci[f2])),
    Recomb_Fraction = c(r1, r2, r1 + r2),
    Sturtevant_cM = c(100 * r1, 100 * r2, 100 * (r1 + r2)),
    Haldane_cM = c(haldane(r1), haldane(r2), haldane(r1) + haldane(r2)),
    Kosambi_cM = c(kosambi(r1), kosambi(r2), kosambi(r1) + kosambi(r2)),
    stringsAsFactors = FALSE
  )
  summary_tbl <- data.frame(
    Gene_Order = paste(loci[c(f1, mid_idx, f2)], collapse = " - "),
    Middle_Locus = loci[mid_idx],
    Total_N = tot_n,
    Parental_N = sum(cnt[par_rows]),
    Observed_DCO = n_dco,
    Expected_DCO = exp_dco,
    CoC = coc,
    Interference = interf,
    stringsAsFactors = FALSE
  )
  refs <- c("sturtevant1913", "muller1916", "haldane1919", "kosambi1943")
  methods_txt <- sprintf(
    "Three-point testcross progeny (N = %d) established gene order %s from double-crossover frequencies (Sturtevant 1913). Map distances were estimated via Sturtevant, Haldane (1919), and Kosambi (1943) mapping functions; crossover interference (I = 1 - CoC; Muller 1916) was %.3f.",
    round(tot_n), summary_tbl$Gene_Order, interf
  )
  list(intervals = intervals, summary = summary_tbl, loci = loci[c(f1, mid_idx, f2)],
       d_cm = intervals$Kosambi_cM[1:2], refs = refs, methods_text = methods_txt)
}

plot_droso_recomb <- function(res, spec = NULL) {
  sp <- droso_base_spec(spec, box = FALSE)
  cols <- group_cols(sp, c("Observed", "Fitted"))
  pos <- c(0, res$d_cm[1L], res$d_cm[1L] + res$d_cm[2L])
  df <- data.frame(Locus = res$loci, Pos = pos, Y = 0, stringsAsFactors = FALSE)
  sh <- droso_shape(sp); ps <- sp$point_size %||% 2.5; lw <- sp$line_width %||% 0.75

  if (!is.finite(suppressWarnings(as.numeric(sp$y_min %||% NA_real_)))) sp$y_min <- -0.45
  if (!is.finite(suppressWarnings(as.numeric(sp$y_max %||% NA_real_)))) sp$y_max <- 0.85
  xpad <- max(2, max(pos) * 0.12)
  if (!is.finite(suppressWarnings(as.numeric(sp$x_min %||% NA_real_)))) sp$x_min <- -xpad
  if (!is.finite(suppressWarnings(as.numeric(sp$x_max %||% NA_real_)))) sp$x_max <- max(pos) + xpad

  p <- ggplot2::ggplot(df, ggplot2::aes(Pos, Y)) +
    ggplot2::geom_segment(x = 0, xend = max(pos), y = 0, yend = 0, colour = cols[["Observed"]], linewidth = lw * 2.2) +
    ggplot2::geom_point(shape = sh, size = ps * 1.8, colour = cols[["Fitted"]]) +
    ggplot2::geom_text(ggplot2::aes(label = sprintf("%s\n(%.1f cM)", Locus, Pos)),
                       vjust = -0.8, fontface = "bold", size = (sp$base_size %||% 13) * 0.28,
                       family = sp$font_family %||% "sans") +
    ggplot2::theme(axis.text.y = ggplot2::element_blank(), axis.ticks.y = ggplot2::element_blank(), axis.line.y = ggplot2::element_blank())
  droso_finalize_plot(p, sp,
    def_title = paste("Genetic Linkage Map:", res$summary$Gene_Order),
    def_sub = sprintf("Kosambi cM | CoC = %.3f | Interference = %.3f", res$summary$CoC, res$summary$Interference),
    def_x = "Map Position (Kosambi cM)", def_y = ""
  )
}
