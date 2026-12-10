# Enzyme kinetics, protein assays & biophysics engine ----------------------
# All functions here are pure R (Shiny-free) and return structured lists plus
# publication-ready ggplot2 figures styled via Plotwise's apply_theme().

# Analyses listed in the module's sidebar: the page (tab) and mode each opens, and its examples
BC_ITEMS <- list(
  assay      = list(label = "Protein assay and A280", icon = "vial", tab = "assay", examples = c("bradford", "bca")),
  progress   = list(label = "Progress curves (v\u2080)", icon = "stopwatch", tab = "kinetics", examples = "progress"),
  kinetics   = list(label = "Enzyme kinetics (Km, Vmax)", icon = "chart-line", tab = "kinetics", examples = c("kinetics_mm", "kinetics_hill", "kinetics_sub_inh")),
  inhibition = list(label = "Inhibition (Ki)", icon = "ban", tab = "kinetics", examples = "kinetics_inh"),
  tm         = list(label = "Thermal melting (Tm)", icon = "temperature-half", tab = "biophys", mode = "tm", examples = "tm_melt"),
  arrhenius  = list(label = "Arrhenius (activation energy)", icon = "fire", tab = "biophys", mode = "arrhenius", examples = "arrhenius"),
  debye      = list(label = "DLS Debye (molecular mass)", icon = "circle-nodes", tab = "biophys", mode = "debye", examples = "debye")
)
bc_examples_for <- function(item) { ids <- BC_ITEMS[[item]]$examples %||% unname(BIOCHEM_EXAMPLES); BIOCHEM_EXAMPLES[match(ids, BIOCHEM_EXAMPLES)] }

BIOCHEM_EXAMPLES <- c(
  "Bradford BSA standard curve + unknowns"           = "bradford",
  "BCA nonlinear assay (4PL standard curve)"         = "bca",
  "Michaelis-Menten kinetics (DOP / TgH replicates)" = "kinetics_mm",
  "Allosteric enzyme kinetics (Hill model)"          = "kinetics_hill",
  "Substrate inhibition kinetics"                    = "kinetics_sub_inh",
  "Competitive enzyme inhibition (multi-[I])"        = "kinetics_inh",
  "Reaction progress curves (DOP 0.03-0.90 mM)"      = "progress",
  "Thermal melting Tm curve (Boltzmann fit)"         = "tm_melt",
  "Arrhenius temperature dependence (Ea)"            = "arrhenius",
  "DLS Debye molecular-mass plot (KC/R)"             = "debye"
)

# Return a bundled biochemistry / protein assay dataset as a plain data.frame
biochem_example <- function(id = "bradford") {
  switch(id,
    bradford = data.frame(
      Role          = c(rep("Standard", 8), rep("Unknown", 4)),
      Name          = c(paste0("BSA_", c(0, 25, 125, 250, 500, 750, 1000, 1500)),
                        "Sample_A_1x", "Sample_A_5x", "Sample_B_2x", "Sample_C_10x"),
      Concentration = c(0, 25, 125, 250, 500, 750, 1000, 1500, rep(NA_real_, 4)),
      Dilution      = c(rep(1, 8), 1, 5, 2, 10),
      Rep1          = c(0.112, 0.148, 0.258, 0.391, 0.652, 0.918, 1.164, 1.662, 0.742, 0.241, 0.518, 0.365),
      Rep2          = c(0.115, 0.153, 0.264, 0.402, 0.668, 0.902, 1.182, 1.648, 0.758, 0.236, 0.506, 0.371),
      Rep3          = c(0.111, 0.150, 0.255, 0.396, 0.659, 0.911, 1.170, 1.655, 0.749, 0.244, 0.512, 0.368),
      stringsAsFactors = FALSE
    ),
    bca = data.frame(
      Role          = c(rep("Standard", 9), rep("Unknown", 3)),
      Name          = c(paste0("BSA_", c(0, 25, 62.5, 125, 250, 500, 1000, 1500, 2000)),
                        "Lysate_1", "Purified_Frac3", "Eluate_Dil4"),
      Concentration = c(0, 25, 62.5, 125, 250, 500, 1000, 1500, 2000, rep(NA_real_, 3)),
      Dilution      = c(rep(1, 9), 2, 1, 4),
      Rep1          = c(0.088, 0.122, 0.175, 0.268, 0.462, 0.818, 1.385, 1.742, 1.945, 0.942, 1.210, 0.615),
      Rep2          = c(0.091, 0.119, 0.181, 0.274, 0.454, 0.831, 1.398, 1.725, 1.958, 0.928, 1.196, 0.624),
      stringsAsFactors = FALSE
    ),
    kinetics_mm = data.frame(
      Substrate = c(0.03, 0.06, 0.09, 0.12, 0.18, 0.24, 0.33, 0.42, 0.60, 0.90),
      Rep1      = c(0.68, 1.25, 1.74, 2.15, 2.86, 3.38, 3.96, 4.38, 4.98, 5.56),
      Rep2      = c(0.72, 1.31, 1.68, 2.22, 2.79, 3.45, 4.02, 4.31, 5.06, 5.49),
      Rep3      = c(0.65, 1.28, 1.71, 2.18, 2.82, 3.40, 3.91, 4.44, 4.92, 5.62),
      stringsAsFactors = FALSE
    ),
    kinetics_hill = data.frame(
      Substrate = c(0.1, 0.25, 0.5, 1.0, 2.0, 3.0, 5.0, 8.0, 12.0, 20.0),
      Rep1      = c(0.04, 0.18, 0.72, 2.35, 5.88, 7.65, 8.95, 9.52, 9.81, 9.94),
      Rep2      = c(0.05, 0.21, 0.68, 2.48, 5.72, 7.82, 8.81, 9.65, 9.74, 9.89),
      stringsAsFactors = FALSE
    ),
    kinetics_sub_inh = data.frame(
      Substrate = c(0.1, 0.25, 0.5, 1.0, 2.5, 5.0, 10.0, 20.0, 35.0, 50.0),
      Rep1      = c(0.84, 1.82, 3.02, 4.45, 5.82, 5.74, 4.68, 3.22, 2.18, 1.62),
      Rep2      = c(0.88, 1.76, 3.10, 4.39, 5.95, 5.65, 4.78, 3.14, 2.25, 1.56),
      stringsAsFactors = FALSE
    ),
    kinetics_inh = {
      S <- c(0.1, 0.2, 0.4, 0.8, 1.6, 3.2, 6.4, 12.8)
      I <- c(0, 1, 3, 10)
      gr <- expand.grid(Substrate = S, Inhibitor = I)
      vmax <- 12; km <- 1.2; ki <- 2.0
      v_true <- (vmax * gr$Substrate) / (km * (1 + gr$Inhibitor / ki) + gr$Substrate)
      set.seed(3)
      data.frame(
        Substrate = gr$Substrate,
        Inhibitor = gr$Inhibitor,
        Rep1 = round(v_true + stats::rnorm(length(v_true), 0, 0.05), 3),
        Rep2 = round(v_true + stats::rnorm(length(v_true), 0, 0.05), 3),
        stringsAsFactors = FALSE
      )
    },
    progress = {
      t_sec <- seq(0, 180, by = 10)
      cols <- list(Time_s = t_sec, Control = rep(0, length(t_sec)), Native_TgH = rep(0.001, length(t_sec)))
      concs <- c(0.03, 0.06, 0.09, 0.15, 0.24, 0.42, 0.60, 0.90)
      for (s in concs) {
        ymax <- 0.62 * s / (0.14 + s)
        k_t <- 0.014 + 0.004 * (s / (0.2 + s))
        cols[[sprintf("DOP_%.2f_mM", s)]] <- round(ymax * (1 - exp(-k_t * t_sec)), 4)
      }
      as.data.frame(cols, stringsAsFactors = FALSE)
    },
    tm_melt = data.frame(
      Temperature = seq(10, 95, by = 5),
      Normalized_Experimental = c(1.00, 1.07, 0.95, 0.97, 0.95, 1.07, 1.00, 0.99,
                                  1.02, 0.95, 1.00, 1.03, 0.95, 0.74, 0.34, 0.04, 0.05, 0.01),
      stringsAsFactors = FALSE
    ),
    arrhenius = {
      tc <- c(20, 25, 30, 35, 40, 45)
      tk <- tc + 273.15
      # Ea = 52 kJ/mol, R = 8.3144626 J/(mol K)
      k_true <- exp(23.5 - 52000 / (8.3144626 * tk))
      set.seed(14)
      data.frame(
        Temp_C = tc,
        kcat_s = round(k_true * exp(stats::rnorm(length(tc), 0, 0.02)), 3),
        stringsAsFactors = FALSE
      )
    },
    debye = data.frame(
      Concentration = c(0.25, 0.50, 1.00, 2.00, 4.00),
      KC_R          = c(6.40e-7, 5.50e-7, 5.10e-7, 4.90e-7, 5.20e-7),
      stringsAsFactors = FALSE
    ),
    stop("Unknown biochemistry example: ", id, call. = FALSE)
  )
}

# Internal helpers -------------------------------------------------------------

biochem_base_spec <- function(spec = NULL, box = TRUE) {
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
    line_width = 0.7,
    err_width = 0.25,
    point_size = 2.5,
    point_alpha = 0.9,
    point_shape = 16,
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

biochem_sci_y_labels <- function(x) {
  out <- vector("expression", length(x))
  for (i in seq_along(x)) {
    v <- x[i]
    if (!is.finite(v)) {
      out[i] <- ""
    } else if (v == 0) {
      out[i] <- expression(0)
    } else {
      ex <- floor(log10(abs(v)))
      mn <- round(v / 10^ex, 2)
      if (abs(mn) >= 10) { mn <- mn / 10; ex <- ex + 1 }
      out[[i]] <- bquote(.(mn) %*% 10^.(ex))
    }
  }
  out
}

biochem_finalize_plot <- function(p, sp, def_title, def_sub = "", def_x = "X", def_y = "Y",
                                  y_labels = ggplot2::waiver(), x_labels = ggplot2::waiver()) {
  ymn <- suppressWarnings(as.numeric(sp$y_min %||% NA_real_))
  ymx <- suppressWarnings(as.numeric(sp$y_max %||% NA_real_))
  ylims <- if (is.finite(ymn) || is.finite(ymx)) c(ymn, ymx) else NULL

  xmn <- suppressWarnings(as.numeric(sp$x_min %||% NA_real_))
  xmx <- suppressWarnings(as.numeric(sp$x_max %||% NA_real_))
  xlims <- if (is.finite(xmn) || is.finite(xmx)) c(xmn, xmx) else NULL

  p <- p +
    ggplot2::scale_y_continuous(limits = ylims, oob = scales::oob_keep, labels = y_labels) +
    ggplot2::scale_x_continuous(limits = xlims, oob = scales::oob_keep, labels = x_labels)

  sp$title <- if (nzchar(trimws(sp$title %||% ""))) sp$title else def_title
  sp$subtitle <- if (nzchar(trimws(sp$subtitle %||% ""))) sp$subtitle else (def_sub %||% "")
  p <- p + ggplot2::labs(
    x = sp$x_title %||% def_x,
    y = sp$y_title %||% def_y
  )
  apply_theme(p, sp)
}

biochem_fit_nls <- function(formula, data, start, lower, upper) {
  ctrl <- stats::nls.control(maxiter = 400, tol = 1e-7, minFactor = 1e-10, warnOnly = TRUE)
  fit <- tryCatch(
    suppressWarnings(stats::nls(formula, data = data, start = start, algorithm = "port",
                                lower = lower, upper = upper, control = ctrl)),
    error = function(e) NULL
  )
  if (!is.null(fit)) {
    conv <- fit$convInfo$isConv %||% TRUE
    if (isTRUE(conv) || all(is.finite(stats::coef(fit)))) return(fit)
  }
  tryCatch(
    suppressWarnings(stats::nls(formula, data = data, start = start, control = ctrl)),
    error = function(e) NULL
  )
}

# 95% confidence interval from an estimate and its standard error with t on the residual df
# (Wald interval, as reported by most kinetics software; profile intervals can be asymmetric).
bc_add_ci <- function(tbl, df_resid) {
  q <- if (is.finite(df_resid) && df_resid > 0) stats::qt(0.975, df_resid) else NA_real_
  tbl$`95% CI low` <- ifelse(is.finite(tbl$SE), tbl$Estimate - q * tbl$SE, NA_real_)
  tbl$`95% CI high` <- ifelse(is.finite(tbl$SE), tbl$Estimate + q * tbl$SE, NA_real_)
  tbl
}

biochem_nls_coef_table <- function(fit, obs, pred) {
  sm <- tryCatch(suppressWarnings(summary(fit))$coefficients, error = function(e) NULL)
  co <- stats::coef(fit)
  rss <- sum((obs - pred)^2)
  tss <- sum((obs - mean(obs))^2)
  r2 <- if (tss > 0) 1 - rss / tss else NA_real_
  rmse <- sqrt(mean((obs - pred)^2))
  aic <- tryCatch(stats::AIC(fit), error = function(e) NA_real_)
  tbl <- data.frame(
    Parameter = names(co),
    Estimate  = unname(co),
    SE        = if (!is.null(sm) && nrow(sm) == length(co)) unname(sm[, "Std. Error"]) else rep(NA_real_, length(co)),
    stringsAsFactors = FALSE
  )
  dfr <- tryCatch(stats::df.residual(fit), error = function(e) NA_real_)
  tbl <- bc_add_ci(tbl, dfr)
  list(table = tbl, coefs = co, r2 = r2, rmse = rmse, aic = aic, rss = rss, df = dfr)
}

# 1. Protein Quantification Assays (Bradford / BCA / Lowry + A280) -------------

eval_4pl_linear_conc <- function(conc, bottom, top, ec50, hill) {
  ifelse(conc <= 0, bottom, bottom + (top - bottom) / (1 + (conc / ec50)^(-hill)))
}

fit_assay_4pl <- function(conc, y) {
  ord <- order(conc)
  c_ord <- conc[ord]; y_ord <- y[ord]
  inc <- y_ord[length(y_ord)] >= y_ord[1]
  b0 <- if (inc) min(y) else max(y)
  t0 <- if (inc) max(y) else min(y)
  pos <- conc[conc > 0]
  ec0 <- if (length(pos)) stats::median(pos) else 1
  if (!is.finite(ec0) || ec0 <= 0) ec0 <- 1

  obj <- function(par) {
    ec <- exp(par[3]); h <- par[4]
    pr <- eval_4pl_linear_conc(conc, par[1], par[2], ec, h)
    sum((y - pr)^2)
  }
  opt <- tryCatch(
    stats::optim(
      par = c(b0, t0, log(ec0), 1),
      fn = obj,
      method = "L-BFGS-B",
      lower = c(-Inf, -Inf, log(max(min(pos) / 100, 1e-9)), 0.15),
      upper = c(Inf, Inf, log(max(pos) * 100), 8.0)
    ),
    error = function(e) NULL
  )
  st <- if (!is.null(opt)) {
    list(bottom = opt$par[1], top = opt$par[2], ec50 = exp(opt$par[3]), hill = opt$par[4])
  } else {
    list(bottom = b0, top = t0, ec50 = ec0, hill = 1)
  }

  fit <- biochem_fit_nls(
    y ~ ifelse(conc <= 0, bottom, bottom + (top - bottom) / (1 + (conc / ec50)^(-hill))),
    data = data.frame(conc = conc, y = y),
    start = st,
    lower = c(bottom = -Inf, top = -Inf, ec50 = 1e-9, hill = 0.1),
    upper = c(bottom = Inf, top = Inf, ec50 = Inf, hill = 12)
  )
  if (!is.null(fit)) return(fit)
  if (is.null(opt)) stop("4PL standard curve failed to converge.", call. = FALSE)
  list(
    pars = c(bottom = st$bottom, top = st$top, ec50 = st$ec50, hill = st$hill),
    class_fallback = "optim_4pl"
  )
}

predict_assay <- function(res_fit, method, new_conc) {
  if (identical(method, "4pl") && is.list(res_fit) && identical(res_fit$class_fallback, "optim_4pl")) {
    p <- res_fit$pars
    return(eval_4pl_linear_conc(new_conc, p[["bottom"]], p[["top"]], p[["ec50"]], p[["hill"]]))
  }
  if (identical(method, "4pl")) {
    co <- stats::coef(res_fit)
    return(eval_4pl_linear_conc(new_conc, co[["bottom"]], co[["top"]], co[["ec50"]], co[["hill"]]))
  }
  stats::predict(res_fit, newdata = data.frame(conc = new_conc))
}

assay_extract_reps <- function(df) {
  nms <- names(df)
  skip <- tolower(nms) %in% c("role", "type", "name", "sample", "id", "concentration", "conc", "std_conc", "dilution", "dil")
  cand <- which(!skip & vapply(df, is.numeric, logical(1)))
  if (!length(cand)) {
    for (j in which(!skip)) {
      v <- suppressWarnings(as.numeric(df[[j]]))
      if (sum(is.finite(v)) > 0) cand <- c(cand, j)
    }
  }
  if (!length(cand)) stop("No numeric signal / replicate columns found in the plate table.", call. = FALSE)
  mat <- vapply(cand, function(j) suppressWarnings(as.numeric(df[[j]])), numeric(nrow(df)))
  if (is.null(dim(mat))) mat <- matrix(mat, ncol = 1)
  colnames(mat) <- nms[cand]
  mat
}

# Calibrate standard curves (linear, quadratic, or 4PL) and interpolate unknown concentrations
run_protein_assay <- function(df, method = c("linear", "quadratic", "4pl"),
                              blank_zero = TRUE, x_unit = "\u00B5g/mL", y_label = "Absorbance") {
  method <- match.arg(method)
  if (!is.data.frame(df) || nrow(df) < 2) stop("Assay table must have at least 2 rows.", call. = FALSE)
  nms_lo <- tolower(names(df))

  idx_of <- function(nm) match(nm %||% NA_character_, names(df))   # pick_col(): shared picker, R/col_match.R
  role_idx <- idx_of(pick_col(df, c("Role", "Type")))
  name_idx <- idx_of(pick_col(df, c("Name", "Sample", "ID")))
  conc_idx <- idx_of(pick_col(df, c("Concentration", "Conc", "Std_Conc")))
  dil_idx  <- idx_of(pick_col(df, c("Dilution", "Dil")))

  if (is.na(conc_idx)) stop("Assay table needs a 'Concentration' column for standards.", call. = FALSE)
  conc_val <- suppressWarnings(as.numeric(df[[conc_idx]]))
  dil_val  <- if (!is.na(dil_idx)) suppressWarnings(as.numeric(df[[dil_idx]])) else rep(1, nrow(df))
  dil_val[!is.finite(dil_val)] <- 1
  if (any(dil_val <= 0)) stop("Dilution factors must be strictly positive.", call. = FALSE)

  nm_vec <- if (!is.na(name_idx)) as.character(df[[name_idx]]) else paste0("Row_", seq_len(nrow(df)))
  role_raw <- if (!is.na(role_idx)) tolower(trimws(as.character(df[[role_idx]]))) else {
    ifelse(grepl("blank", nm_vec, ignore.case = TRUE), "blank",
           ifelse(is.finite(conc_val), "standard", "unknown"))
  }
  role <- ifelse(role_raw %in% c("blank", "blk"), "Blank",
          ifelse(role_raw %in% c("standard", "std", "calibrator", "cal"), "Standard", "Unknown"))

  reps <- assay_extract_reps(df)
  row_mean <- apply(reps, 1, function(r) if (all(is.na(r))) NA_real_ else mean(r, na.rm = TRUE))
  row_sd   <- apply(reps, 1, function(r) if (sum(is.finite(r)) > 1) stats::sd(r, na.rm = TRUE) else NA_real_)
  row_n    <- apply(reps, 1, function(r) sum(is.finite(r)))
  row_cv   <- ifelse(is.finite(row_sd) & abs(row_mean) > 1e-12, 100 * row_sd / abs(row_mean), NA_real_)

  blank_val <- 0
  blank_note <- "Raw signal (no blank subtraction)"
  if (isTRUE(blank_zero)) {
    b_idx <- which(role == "Blank" & is.finite(row_mean))
    if (length(b_idx)) {
      blank_val <- mean(row_mean[b_idx], na.rm = TRUE)
      blank_note <- sprintf("Subtracted mean Blank signal (%.4g)", blank_val)
    } else {
      z_idx <- which(role == "Standard" & is.finite(conc_val) & conc_val == 0 & is.finite(row_mean))
      if (length(z_idx)) {
        blank_val <- mean(row_mean[z_idx], na.rm = TRUE)
        blank_note <- sprintf("Subtracted 0-concentration standard mean (%.4g)", blank_val)
      } else {
        blank_note <- "No Blank or 0-standard row found; raw signal used."
      }
    }
  }
  y_corr <- row_mean - blank_val
  reps_corr <- reps - blank_val

  std_mask <- role == "Standard" & is.finite(conc_val) & is.finite(y_corr)
  if (sum(std_mask) < 2) stop("At least 2 valid Standard rows with finite Concentration and signal are required.", call. = FALSE)
  std_c <- conc_val[std_mask]; std_y <- y_corr[std_mask]
  n_uniq <- length(unique(std_c))

  if (method == "quadratic" && n_uniq < 3) stop("Quadratic calibration requires at least 3 distinct standard concentrations.", call. = FALSE)
  if (method == "4pl" && n_uniq < 4) stop("4PL calibration requires at least 4 distinct standard concentrations.", call. = FALSE)

  s_dat <- data.frame(conc = std_c, y = std_y)
  fit <- switch(method,
    linear    = stats::lm(y ~ conc, data = s_dat),
    quadratic = stats::lm(y ~ conc + I(conc^2), data = s_dat),
    `4pl`     = fit_assay_4pl(std_c, std_y)
  )

  pred_std <- predict_assay(fit, method, std_c)
  rss <- sum((std_y - pred_std)^2)
  tss <- sum((std_y - mean(std_y))^2)
  r2 <- if (tss > 0) 1 - rss / tss else NA_real_
  rmse <- sqrt(mean((std_y - pred_std)^2))

  min_pos <- min(std_c[std_c > 0], na.rm = TRUE)
  if (!is.finite(min_pos)) min_pos <- min(std_c, na.rm = TRUE)
  max_std <- max(std_c, na.rm = TRUE)

  inv_one <- function(yv) {
    if (!is.finite(yv)) return(list(c = NA_real_, note = "Missing signal"))
    if (method == "linear") {
      co <- stats::coef(fit); b0 <- co[[1]]; b1 <- co[[2]]
      if (!is.finite(b1) || abs(b1) < 1e-12) return(list(c = NA_real_, note = "Zero slope"))
      c_hat <- (yv - b0) / b1
    } else if (method == "quadratic") {
      co <- stats::coef(fit); d <- co[[1]]; b <- co[[2]]; a <- co[[3]]
      if (abs(a) < 1e-12) {
        c_hat <- (yv - d) / b
      } else {
        disc <- b^2 - 4 * a * (d - yv)
        if (disc < 0) return(list(c = NA_real_, note = "Outside curve (no real root)"))
        roots <- c((-b + sqrt(disc)) / (2 * a), (-b - sqrt(disc)) / (2 * a))
        mid_slope <- b + 2 * a * stats::median(std_c)
        derivs <- b + 2 * a * roots
        same_dir <- roots[sign(derivs) == sign(mid_slope) & roots >= -0.05 * max_std]
        c_hat <- if (length(same_dir)) same_dir[which.min(abs(same_dir - stats::median(std_c)))]
                 else roots[which.min(abs(roots - stats::median(std_c)))]
      }
    } else {
      co <- if (is.list(fit) && identical(fit$class_fallback, "optim_4pl")) fit$pars else stats::coef(fit)
      B <- co[["bottom"]]; T_top <- co[["top"]]; C <- co[["ec50"]]; H <- co[["hill"]]
      lo_a <- min(B, T_top); hi_a <- max(B, T_top)
      if (yv <= lo_a + 1e-9 || yv >= hi_a - 1e-9) {
        inc_4pl <- T_top >= B
        if ((inc_4pl && yv <= B + 1e-9) || (!inc_4pl && yv >= B - 1e-9)) {
          return(list(c = if (abs(yv - B) < 0.02 * abs(T_top - B)) 0 else NA_real_,
                      note = "At/below 4PL lower asymptote"))
        }
        return(list(c = NA_real_, note = "Above 4PL upper asymptote"))
      }
      ratio <- (yv - B) / (T_top - yv)
      c_hat <- C * (ratio^(1 / H))
    }
    flag <- if (!is.finite(c_hat)) "Unresolved"
            else if (c_hat < 0) "Below zero (negative)"
            else if (c_hat < min_pos) "Below lowest non-zero standard"
            else if (c_hat > max_std) "Above highest standard (extrapolated)"
            else "In range"
    list(c = c_hat, note = flag)
  }

  std_back <- vapply(y_corr[std_mask], function(yv) inv_one(yv)$c, numeric(1))
  std_rec <- ifelse(std_c > 0 & is.finite(std_back), 100 * std_back / std_c, NA_real_)
  std_tbl <- data.frame(
    Name           = nm_vec[std_mask],
    Concentration  = std_c,
    Mean_Signal    = y_corr[std_mask],
    Raw_Mean       = row_mean[std_mask],
    SD             = row_sd[std_mask],
    CV_pct         = row_cv[std_mask],
    N_reps         = row_n[std_mask],
    Fitted_Signal  = pred_std,
    Residual       = y_corr[std_mask] - pred_std,
    Back_Calc_Conc = std_back,
    Recovery_pct   = std_rec,
    stringsAsFactors = FALSE
  )

  unk_mask <- role == "Unknown"
  unk_tbl <- if (any(unk_mask)) {
    ui <- which(unk_mask)
    invs <- lapply(y_corr[ui], inv_one)
    meas <- vapply(invs, `[[`, numeric(1), "c")
    notes <- vapply(invs, `[[`, character(1), "note")
    data.frame(
      Name           = nm_vec[ui],
      Dilution       = dil_val[ui],
      Raw_Mean       = row_mean[ui],
      Corrected_Mean = y_corr[ui],
      SD             = row_sd[ui],
      CV_pct         = row_cv[ui],
      Interpolated_Conc = meas,
      Final_Conc     = meas * dil_val[ui],
      Range_Flag     = notes,
      stringsAsFactors = FALSE
    )
  } else {
    data.frame(Name = character(), Dilution = numeric(), Raw_Mean = numeric(),
               Corrected_Mean = numeric(), SD = numeric(), CV_pct = numeric(),
               Interpolated_Conc = numeric(), Final_Conc = numeric(),
               Range_Flag = character(), stringsAsFactors = FALSE)
  }

  co_vec <- if (identical(method, "4pl") && is.list(fit) && identical(fit$class_fallback, "optim_4pl")) {
    fit$pars
  } else {
    stats::coef(fit)
  }
  param_tbl <- data.frame(Parameter = names(co_vec), Estimate = unname(co_vec), stringsAsFactors = FALSE)

  list(
    method     = method,
    blank_val  = blank_val,
    blank_note = blank_note,
    fit        = fit,
    params     = param_tbl,
    r2         = r2,
    rmse       = rmse,
    standards  = std_tbl,
    unknowns   = unk_tbl,
    std_reps   = reps_corr[std_mask, , drop = FALSE],
    x_unit     = x_unit,
    y_label    = y_label
  )
}

# Beer-Lambert protein quantification at 280 nm (A280)
calc_a280 <- function(abs280, eps, path_len = 1, dilution = 1, mw = NA_real_, mw_unit = c("Da", "kDa")) {
  mw_unit <- match.arg(mw_unit)
  a <- suppressWarnings(as.numeric(abs280))
  e <- suppressWarnings(as.numeric(eps))
  l <- suppressWarnings(as.numeric(path_len))
  d <- suppressWarnings(as.numeric(dilution))
  m <- suppressWarnings(as.numeric(mw))
  if (any(!is.finite(e) | e <= 0)) stop("Molar extinction coefficient (epsilon) must be > 0.", call. = FALSE)
  if (any(!is.finite(l) | l <= 0)) stop("Path length must be > 0 cm.", call. = FALSE)
  if (any(!is.finite(d) | d <= 0)) stop("Dilution factor must be > 0.", call. = FALSE)
  if (any(!is.finite(a))) stop("A280 absorbance must be finite.", call. = FALSE)

  c_M <- (a / (e * l)) * d
  c_uM <- c_M * 1e6
  mw_da <- if (mw_unit == "kDa") m * 1000 else m
  mg_ml <- ifelse(is.finite(mw_da) & mw_da > 0, c_M * mw_da, NA_real_)
  data.frame(
    A280       = a,
    Epsilon    = e,
    Path_cm    = l,
    Dilution   = d,
    Conc_M     = c_M,
    Conc_uM    = c_uM,
    Conc_mg_mL = mg_ml,
    stringsAsFactors = FALSE
  )
}

# Publication plot for protein assay calibration curve or standard back-calculated % recovery
plot_protein_assay <- function(res, spec = NULL, show_unknowns = TRUE, view = c("calibration", "recovery")) {
  view <- match.arg(view)
  sp <- biochem_base_spec(spec, box = TRUE)
  st <- res$standards
  cols <- group_cols(sp, c("Standards", "Unknowns"))
  sh_std <- suppressWarnings(as.integer(sp$point_shape %||% 16L))
  if (!is.finite(sh_std)) sh_std <- 16L
  sh_unk <- if (sh_std == 18L) 17L else 18L

  if (view == "recovery") {
    rec_df <- st[is.finite(st$Recovery_pct) & st$Concentration > 0, , drop = FALSE]
    if (!nrow(rec_df)) {
      return(ggplot2::ggplot() + ggplot2::annotate("text", 0, 0, label = "No positive standards with finite back-calculated recovery.") + ggplot2::theme_void())
    }
    p <- ggplot2::ggplot(rec_df, ggplot2::aes(Concentration, Recovery_pct)) +
      ggplot2::annotate("rect", xmin = -Inf, xmax = Inf, ymin = 85, ymax = 115, fill = cols[["Standards"]], alpha = 0.10) +
      ggplot2::geom_hline(yintercept = 100, linetype = "dashed", colour = "grey45", linewidth = (sp$line_width %||% 0.7) * 0.85) +
      ggplot2::geom_line(colour = cols[["Standards"]], linewidth = sp$line_width, alpha = 0.65) +
      ggplot2::geom_point(colour = cols[["Standards"]], shape = sh_std,
                          size = sp$point_size * 1.15, alpha = sp$point_alpha, stroke = sp$point_stroke %||% 0.6)
    return(biochem_finalize_plot(
      p, sp,
      def_title = "Back-calculated recovery of the standards (QC)",
      def_sub = sprintf("Bioanalytical 85-115%% acceptance band | %s", res$blank_note),
      def_x = sprintf("Nominal concentration (%s)", res$x_unit),
      def_y = "Back-calculated recovery (%)"
    ))
  }

  grid_x <- seq(min(0, min(st$Concentration)), max(st$Concentration) * 1.04, length.out = 200)
  curve_df <- data.frame(conc = grid_x, y = predict_assay(res$fit, res$method, grid_x))

  p <- ggplot2::ggplot(st, ggplot2::aes(Concentration, Mean_Signal))
  if (res$method %in% c("linear", "quadratic")) {
    pr <- tryCatch(stats::predict(res$fit, newdata = data.frame(conc = grid_x), se.fit = TRUE), error = function(e) NULL)
    if (!is.null(pr) && all(is.finite(pr$se.fit))) {
      band <- data.frame(conc = grid_x, lo = pr$fit - 1.96 * pr$se.fit, hi = pr$fit + 1.96 * pr$se.fit)
      p <- p + ggplot2::geom_ribbon(data = band, ggplot2::aes(conc, ymin = lo, ymax = hi),
                                    inherit.aes = FALSE, fill = cols[["Standards"]], alpha = 0.14)
    }
  }
  p <- p + ggplot2::geom_line(data = curve_df, ggplot2::aes(conc, y), colour = cols[["Standards"]], linewidth = sp$line_width * 1.2)
  if (any(is.finite(st$SD))) {
    st_err <- st[is.finite(st$SD), , drop = FALSE]
    xr <- max(1e-9, diff(range(st$Concentration)))
    ew <- max(0.02, sp$err_width %||% 0.25)
    p <- p + ggplot2::geom_errorbar(data = st_err,
                                    ggplot2::aes(x = Concentration, ymin = Mean_Signal - SD, ymax = Mean_Signal + SD),
                                    inherit.aes = FALSE, width = xr * 0.1 * ew, linewidth = sp$line_width * 0.8, colour = cols[["Standards"]])
  }
  p <- p + ggplot2::geom_point(ggplot2::aes(colour = "Standards", shape = "Standards"),
                               size = sp$point_size * 1.15, alpha = sp$point_alpha, stroke = sp$point_stroke %||% 0.6)

  unk <- res$unknowns
  unk <- unk[is.finite(unk$Interpolated_Conc), , drop = FALSE]
  if (isTRUE(show_unknowns) && nrow(unk) > 0) {
    p <- p +
      ggplot2::geom_segment(data = unk,
                            ggplot2::aes(x = Interpolated_Conc, xend = Interpolated_Conc, y = -Inf, yend = Corrected_Mean),
                            inherit.aes = FALSE, linetype = "dashed", colour = cols[["Unknowns"]], linewidth = sp$line_width * 0.65, alpha = 0.7) +
      ggplot2::geom_point(data = unk,
                          ggplot2::aes(x = Interpolated_Conc, y = Corrected_Mean, colour = "Unknowns", shape = "Unknowns"),
                          inherit.aes = FALSE, size = sp$point_size * 1.25, alpha = sp$point_alpha, stroke = sp$point_stroke %||% 0.6) +
      # unknown names pushed apart, above-left of the curve, with a white halo so they stay readable
      pw_text_repel(data = unk, ggplot2::aes(x = Interpolated_Conc, y = Corrected_Mean, label = Name),
                               inherit.aes = FALSE, size = (sp$base_size %||% 13) * 0.25, colour = cols[["Unknowns"]],
                               seed = 1, max.overlaps = Inf, show.legend = FALSE, box.padding = 0.5, point.padding = 0.3,
                               min.segment.length = 0, segment.colour = "grey60", segment.size = 0.3,
                               nudge_x = -0.06 * diff(range(res$standards$Concentration %||% unk$Interpolated_Conc, na.rm = TRUE)),
                               nudge_y = 0.06 * diff(range(unk$Corrected_Mean, res$standards$Mean_Signal %||% numeric(), na.rm = TRUE)),
                               bg.colour = "white", bg.r = 0.12)
  }
  meth <- c(linear = "Linear", "4pl" = "4-parameter logistic", quadratic = "Quadratic")[[res$method]] %||% res$method
  sub_txt <- sprintf("%s fit: R\u00B2 = %.4f, RMSE = %.3g\n%s", meth, res$r2 %||% NA_real_, res$rmse %||% NA_real_, res$blank_note)
  p <- p +
    ggplot2::scale_colour_manual(values = cols, name = NULL) +
    ggplot2::scale_shape_manual(values = c(Standards = sh_std, Unknowns = sh_unk), name = NULL)
  biochem_finalize_plot(
    p, sp,
    def_title = "Protein standard calibration curve",
    def_sub = sub_txt,
    def_x = sprintf("Concentration (%s)", res$x_unit),
    def_y = res$y_label
  )
}

# 2. Enzyme Reaction Progress Curves & Kinetics --------------------------------

parse_substrate_conc <- function(label) {
  m <- regmatches(label, regexec("([0-9]+(?:\\.[0-9]+)?)", label))[[1]]
  if (length(m) >= 2) suppressWarnings(as.numeric(m[2])) else NA_real_
}

# Extract initial linear reaction velocities (v0 = dY/dt) over [t_min, t_max]
extract_initial_velocities <- function(df, t_min = 0, t_max = Inf, time_col = 1,
                                       eps = NA_real_, path_len = 1, unit_scale = 1) {
  if (!is.data.frame(df) || ncol(df) < 2) stop("Progress curve table needs a Time column and at least one trace column.", call. = FALSE)
  if (!is.finite(t_min) || t_min >= t_max) stop("t_min must be strictly smaller than t_max.", call. = FALSE)
  t_vec <- suppressWarnings(as.numeric(df[[time_col]]))
  if (sum(is.finite(t_vec)) < 3) stop("Time column must contain numeric values.", call. = FALSE)

  trace_cols <- setdiff(seq_along(df), time_col)
  use_eps <- is.finite(eps) && eps > 0 && is.finite(path_len) && path_len > 0

  rows <- lapply(trace_cols, function(j) {
    y_vec <- suppressWarnings(as.numeric(df[[j]]))
    ok <- is.finite(t_vec) & is.finite(y_vec) & t_vec >= t_min & t_vec <= t_max
    if (sum(ok) < 2) {
      return(data.frame(Series = names(df)[j], Substrate_Hint = parse_substrate_conc(names(df)[j]),
                        Slope = NA_real_, SE = NA_real_, Intercept = NA_real_, R2 = NA_real_,
                        N_points = sum(ok), Converted_Rate = NA_real_, stringsAsFactors = FALSE))
    }
    fit <- stats::lm(y ~ t, data = data.frame(t = t_vec[ok], y = y_vec[ok]))
    sm <- suppressWarnings(summary(fit))
    co <- stats::coef(fit)
    slope <- unname(co[["t"]])
    se <- if (nrow(sm$coefficients) >= 2) sm$coefficients["t", "Std. Error"] else NA_real_
    rate <- if (use_eps) (slope / (eps * path_len)) * unit_scale else slope
    data.frame(
      Series         = names(df)[j],
      Substrate_Hint = parse_substrate_conc(names(df)[j]),
      Slope          = slope,
      SE             = se,
      Intercept      = unname(co[[1]]),
      R2             = sm$r.squared,
      N_points       = sum(ok),
      Converted_Rate = rate,
      stringsAsFactors = FALSE
    )
  })
  summary_tbl <- do.call(rbind, rows)
  list(
    summary   = summary_tbl,
    time_col  = names(df)[time_col],
    t_window  = c(t_min, if (is.finite(t_max)) t_max else max(t_vec, na.rm = TRUE)),
    use_eps   = use_eps,
    data      = df
  )
}

# Multi-series progress curve plot with optional linear-window tangents & per-series symbols
plot_progress_curves <- function(df, t_min = NULL, t_max = NULL, time_col = 1,
                                 spec = NULL, vary_shapes = FALSE, show_tangents = TRUE, y_label = "Absorbance") {
  sp <- biochem_base_spec(spec, box = TRUE)
  t_vec <- suppressWarnings(as.numeric(df[[time_col]]))
  trace_idx <- setdiff(seq_along(df), time_col)
  long <- do.call(rbind, lapply(trace_idx, function(j) {
    yv <- suppressWarnings(as.numeric(df[[j]]))
    ok <- is.finite(t_vec) & is.finite(yv)
    data.frame(Time = t_vec[ok], Value = yv[ok], Series = names(df)[j], stringsAsFactors = FALSE)
  }))
  long$Series <- factor(long$Series, levels = names(df)[trace_idx])
  lv <- levels(long$Series)
  cols <- group_cols(sp, lv)
  shapes <- rep_len(c(15, 16, 17, 18, 1, 0, 2, 6, 5, 8, 11, 3, 4, 10, 7), length(lv))
  sh_fixed <- suppressWarnings(as.integer(sp$point_shape %||% 16L))
  if (!is.finite(sh_fixed)) sh_fixed <- 16L

  has_win <- !is.null(t_min) && !is.null(t_max) && is.finite(t_min) && is.finite(t_max) && t_min < t_max
  p <- if (isTRUE(vary_shapes)) {
    ggplot2::ggplot(long, ggplot2::aes(Time, Value, colour = Series, shape = Series))
  } else {
    ggplot2::ggplot(long, ggplot2::aes(Time, Value, colour = Series))
  }
  if (has_win) {
    p <- p + ggplot2::annotate("rect", xmin = t_min, xmax = t_max, ymin = -Inf, ymax = Inf,
                               fill = "#0F766E", alpha = 0.08)
  }
  p <- p + ggplot2::geom_line(linewidth = sp$line_width * 0.9)
  if (isTRUE(vary_shapes)) {
    p <- p + ggplot2::geom_point(size = sp$point_size * 0.95, alpha = sp$point_alpha, stroke = sp$point_stroke %||% 0.6) +
      ggplot2::scale_shape_manual(values = stats::setNames(shapes, lv), name = NULL)
  } else {
    p <- p + ggplot2::geom_point(size = sp$point_size * 0.95, shape = sh_fixed, alpha = sp$point_alpha, stroke = sp$point_stroke %||% 0.6)
  }

  if (has_win && isTRUE(show_tangents)) {
    t_seg <- do.call(rbind, lapply(lv, function(sr) {
      d <- long[long$Series == sr & long$Time >= t_min & long$Time <= t_max, , drop = FALSE]
      if (nrow(d) < 2L) return(NULL)
      fit <- stats::lm(Value ~ Time, data = d)
      t0 <- min(d$Time); t1 <- max(d$Time)
      pr <- stats::predict(fit, newdata = data.frame(Time = c(t0, t1)))
      data.frame(Series = factor(sr, levels = lv), x0 = t0, y0 = pr[1], x1 = t1, y1 = pr[2], stringsAsFactors = FALSE)
    }))
    if (!is.null(t_seg) && nrow(t_seg)) {
      p <- p + ggplot2::geom_segment(
        data = t_seg, ggplot2::aes(x = x0, y = y0, xend = x1, yend = y1, colour = Series),
        inherit.aes = FALSE, linetype = "dashed", linewidth = sp$line_width * 1.15, show.legend = FALSE
      )
    }
  }
  p <- p + ggplot2::scale_colour_manual(values = cols, name = NULL)
  biochem_finalize_plot(
    p, sp,
    def_title = "Enzyme reaction progress curves",
    def_sub = if (has_win && isTRUE(show_tangents)) sprintf("Shaded linear initial-velocity window [%.3g, %.3g] with OLS tangents", t_min, t_max) else "",
    def_x = names(df)[time_col],
    def_y = y_label
  )
}

kinetics_long_prep <- function(df, need_inh = FALSE) {
  if (!is.data.frame(df) || ncol(df) < if (need_inh) 3 else 2) {
    stop(if (need_inh) "Inhibition data require Substrate, Inhibitor, and at least one velocity column."
         else "Kinetics data require a Substrate [S] column and at least one velocity column.", call. = FALSE)
  }
  nms_lo <- tolower(names(df))
  s_idx <- match(pick_col(df, c("Substrate", "S", "[S]", "Conc", "Concentration")) %||% NA_character_, names(df))
  if (is.na(s_idx)) s_idx <- 1L
  i_idx <- if (need_inh) {
    idx <- match(pick_col(df, c("Inhibitor", "I", "[I]", "Inh")) %||% NA_character_, names(df))
    if (is.na(idx)) 2L else idx
  } else integer(0)

  v_idx <- setdiff(which(vapply(df, is.numeric, logical(1))), c(s_idx, i_idx))
  if (!length(v_idx)) stop("No numeric velocity columns found.", call. = FALSE)

  s_vec <- suppressWarnings(as.numeric(df[[s_idx]]))
  i_vec <- if (need_inh) suppressWarnings(as.numeric(df[[i_idx]])) else rep(0, nrow(df))

  long <- do.call(rbind, lapply(v_idx, function(j) {
    vv <- suppressWarnings(as.numeric(df[[j]]))
    ok <- is.finite(s_vec) & is.finite(i_vec) & is.finite(vv) & s_vec >= 0 & i_vec >= 0
    data.frame(S = s_vec[ok], I = i_vec[ok], v = vv[ok], Rep = names(df)[j], stringsAsFactors = FALSE)
  }))
  if (nrow(long) < 4) stop("At least 4 valid observations are required to fit kinetics models.", call. = FALSE)
  list(long = long, s_name = names(df)[s_idx], i_name = if (need_inh) names(df)[i_idx] else NULL)
}

fit_kinetics_1series <- function(long, model, e_tot = NA_real_) {
  vmax0 <- max(long$v, na.rm = TRUE) * 1.15
  if (!is.finite(vmax0) || vmax0 <= 0) vmax0 <- 1
  half_v <- 0.5 * vmax0
  ord <- order(long$S)
  km0 <- long$S[ord][which.min(abs(long$v[ord] - half_v))]
  if (!is.finite(km0) || km0 <= 0) km0 <- stats::median(long$S[long$S > 0], na.rm = TRUE)

  mm_fit <- biochem_fit_nls(
    v ~ (Vmax * S) / (Km + S),
    data = long,
    start = list(Vmax = vmax0, Km = km0),
    lower = c(Vmax = 1e-9, Km = 1e-9),
    upper = c(Vmax = Inf, Km = Inf)
  )
  if (is.null(mm_fit)) stop("Michaelis-Menten fit failed to converge.", call. = FALSE)

  fit_sel <- mm_fit
  if (model == "hill") {
    co_mm <- stats::coef(mm_fit)
    hill_fit <- biochem_fit_nls(
      v ~ (Vmax * S^h) / (K_half^h + S^h),
      data = long,
      start = list(Vmax = co_mm[["Vmax"]], K_half = co_mm[["Km"]], h = 1.5),
      lower = c(Vmax = 1e-9, K_half = 1e-9, h = 0.1),
      upper = c(Vmax = Inf, K_half = Inf, h = 10)
    )
    if (is.null(hill_fit)) stop("Hill kinetics fit failed to converge.", call. = FALSE)
    fit_sel <- hill_fit
  } else if (model == "substrate_inh") {
    co_mm <- stats::coef(mm_fit)
    ksi0 <- max(long$S) * 2
    sub_fit <- biochem_fit_nls(
      v ~ (Vmax * S) / (Km + S * (1 + S / Ksi)),
      data = long,
      start = list(Vmax = co_mm[["Vmax"]] * 1.3, Km = co_mm[["Km"]], Ksi = ksi0),
      lower = c(Vmax = 1e-9, Km = 1e-9, Ksi = 1e-6),
      upper = c(Vmax = Inf, Km = Inf, Ksi = Inf)
    )
    if (is.null(sub_fit)) stop("Substrate inhibition fit failed to converge.", call. = FALSE)
    fit_sel <- sub_fit
  }

  pred <- stats::predict(fit_sel)
  res <- biochem_nls_coef_table(fit_sel, long$v, pred)
  mm_aic <- tryCatch(stats::AIC(mm_fit), error = function(e) NA_real_)
  cmp <- data.frame(
    Model = c("Michaelis-Menten", if (model != "mm") switch(model, hill = "Hill (Allosteric)", substrate_inh = "Substrate Inhibition")),
    AIC   = c(mm_aic, if (model != "mm") res$aic),
    Delta_AIC = if (model != "mm") c(mm_aic, res$aic) - min(c(mm_aic, res$aic)) else 0,
    stringsAsFactors = FALSE
  )
  if (is.finite(e_tot) && e_tot > 0) {
    vmax_est <- res$coefs[["Vmax"]]
    km_nm <- if ("Km" %in% names(res$coefs)) "Km" else if ("K_half" %in% names(res$coefs)) "K_half" else NA_character_
    kcat <- vmax_est / e_tot
    se_v <- res$table$SE[res$table$Parameter == "Vmax"]
    extra_rows <- data.frame(Parameter = "kcat (Vmax/[E])", Estimate = kcat, SE = se_v / e_tot, stringsAsFactors = FALSE)
    if (!is.na(km_nm)) {
      extra_rows <- rbind(extra_rows, data.frame(Parameter = paste0("kcat/", km_nm),
                                                 Estimate = kcat / res$coefs[[km_nm]], SE = NA_real_, stringsAsFactors = FALSE))
    }
    res$table <- rbind(res$table, bc_add_ci(extra_rows, res$df))
  }
  list(fit = fit_sel, model = model, mm_fit = mm_fit, stats = res, compare = cmp, fitted = pred)
}

fit_kinetics_inhibition <- function(long, inh_type = "auto") {
  d0 <- long[long$I == min(long$I), , drop = FALSE]
  vmax0 <- max(d0$v, na.rm = TRUE) * 1.15
  km0 <- stats::median(d0$S[d0$S > 0], na.rm = TRUE)
  ki0 <- stats::median(long$I[long$I > 0], na.rm = TRUE)
  if (!is.finite(ki0) || ki0 <= 0) ki0 <- 1

  models <- list(
    competitive = list(
      label = "Competitive",
      form  = v ~ (Vmax * S) / (Km * (1 + I / Ki) + S),
      start = list(Vmax = vmax0, Km = km0, Ki = ki0),
      lower = c(Vmax = 1e-9, Km = 1e-9, Ki = 1e-9),
      upper = c(Vmax = Inf, Km = Inf, Ki = Inf)
    ),
    noncompetitive = list(
      label = "Non-competitive",
      form  = v ~ (Vmax * S) / ((Km + S) * (1 + I / Ki)),
      start = list(Vmax = vmax0, Km = km0, Ki = ki0),
      lower = c(Vmax = 1e-9, Km = 1e-9, Ki = 1e-9),
      upper = c(Vmax = Inf, Km = Inf, Ki = Inf)
    ),
    uncompetitive = list(
      label = "Uncompetitive",
      form  = v ~ (Vmax * S) / (Km + S * (1 + I / Ki)),
      start = list(Vmax = vmax0, Km = km0, Ki = ki0),
      lower = c(Vmax = 1e-9, Km = 1e-9, Ki = 1e-9),
      upper = c(Vmax = Inf, Km = Inf, Ki = Inf)
    ),
    mixed = list(
      label = "Mixed",
      form  = v ~ (Vmax * S) / (Km * (1 + I / Kic) + S * (1 + I / Kiu)),
      start = list(Vmax = vmax0, Km = km0, Kic = ki0, Kiu = ki0 * 2),
      lower = c(Vmax = 1e-9, Km = 1e-9, Kic = 1e-9, Kiu = 1e-9),
      upper = c(Vmax = Inf, Km = Inf, Kic = Inf, Kiu = Inf)
    )
  )

  fits <- lapply(names(models), function(nm) {
    sp <- models[[nm]]
    f <- biochem_fit_nls(sp$form, long, sp$start, sp$lower, sp$upper)
    if (is.null(f)) return(NULL)
    pr <- stats::predict(f)
    st <- biochem_nls_coef_table(f, long$v, pr)
    list(id = nm, label = sp$label, fit = f, stats = st, fitted = pr)
  })
  names(fits) <- names(models)
  fits <- Filter(Negate(is.null), fits)
  if (!length(fits)) stop("All global inhibition models failed to converge.", call. = FALSE)

  aics <- vapply(fits, function(x) x$stats$aic, numeric(1))
  d_aic <- aics - min(aics, na.rm = TRUE)
  w <- exp(-0.5 * d_aic)
  w <- w / sum(w, na.rm = TRUE)
  cmp <- data.frame(
    Mechanism  = vapply(fits, `[[`, character(1), "label"),
    Model_ID   = names(fits),
    AIC        = unname(aics),
    Delta_AIC  = unname(d_aic),
    Weight     = unname(w),
    R2         = vapply(fits, function(x) x$stats$r2, numeric(1)),
    RMSE       = vapply(fits, function(x) x$stats$rmse, numeric(1)),
    stringsAsFactors = FALSE
  )
  cmp <- cmp[order(cmp$AIC), , drop = FALSE]
  rownames(cmp) <- NULL

  chosen_id <- if (inh_type == "auto" || !inh_type %in% names(fits)) cmp$Model_ID[1] else inh_type
  sel <- fits[[chosen_id]]
  list(fit = sel$fit, model = chosen_id, model_label = sel$label,
       stats = sel$stats, compare = cmp, all_fits = fits, fitted = sel$fitted)
}

# Fit enzyme kinetics (Michaelis-Menten, Hill, substrate inhibition, or global inhibition)
run_enzyme_kinetics <- function(df, model = c("mm", "hill", "substrate_inh", "inhibition"),
                                inh_type = c("auto", "competitive", "noncompetitive", "uncompetitive", "mixed"),
                                e_tot = NA_real_, s_unit = "", v_unit = "") {
  model <- match.arg(model)
  inh_type <- match.arg(inh_type)
  need_inh <- (model == "inhibition")
  prep <- kinetics_long_prep(df, need_inh = need_inh)
  long <- prep$long

  res <- if (need_inh) fit_kinetics_inhibition(long, inh_type) else fit_kinetics_1series(long, model, e_tot)
  long$Series <- if (need_inh) factor(paste0("[I] = ", long$I), levels = paste0("[I] = ", sort(unique(long$I))))
                 else factor("Velocity")
  long$Fitted   <- res$fitted
  long$Residual <- long$v - res$fitted
  # units of the constants: K-type constants share the substrate (or inhibitor) unit, Vmax the velocity unit
  s_unit <- trimws(s_unit %||% ""); v_unit <- trimws(v_unit %||% "")
  pt <- res$stats$table
  pt$Unit <- ifelse(grepl("^(Km|K_half|Ksi|Ki|Kic|Kiu)$", pt$Parameter), s_unit,
             ifelse(pt$Parameter == "Vmax", v_unit, ""))
  res$stats$table <- pt[, c("Parameter", "Unit", setdiff(names(pt), c("Parameter", "Unit")))]

  list(
    model      = model,
    sub_model  = res$model,
    model_label = res$model_label %||% switch(model, mm = "Michaelis-Menten", hill = "Hill (Allosteric)", substrate_inh = "Substrate Inhibition"),
    fit        = res$fit,
    params     = res$stats$table,
    coefs      = res$stats$coefs,
    r2         = res$stats$r2,
    rmse       = res$stats$rmse,
    aic        = res$stats$aic,
    compare    = res$compare,
    long       = long,
    s_name     = prep$s_name,
    i_name     = prep$i_name,
    s_unit     = s_unit,
    v_unit     = v_unit,
    need_inh   = need_inh
  )
}

# Axis labels with units: "[S] (mM)"; a column name that already carries a unit is used as it is
bc_s_lab <- function(res) {
  u <- res$s_unit %||% ""
  if (nzchar(u)) sprintf("%s (%s)", sub("\\s*\\(.*\\)\\s*$", "", res$s_name), u)
  else if (grepl("\\(", res$s_name)) res$s_name else paste(res$s_name, "(concentration)")
}
bc_v_lab <- function(res) { u <- res$v_unit %||% ""; if (nzchar(u)) sprintf("Initial velocity, v\u2080 (%s)", u) else "Initial velocity, v\u2080" }

# Convert IC50 to Ki via Cheng-Prusoff equations across inhibition mechanisms
calc_cheng_prusoff <- function(ic50, substrate, km) {
  ic <- suppressWarnings(as.numeric(ic50))
  s  <- suppressWarnings(as.numeric(substrate))
  k  <- suppressWarnings(as.numeric(km))
  if (!is.finite(ic) || ic <= 0) stop("IC50 must be strictly positive.", call. = FALSE)
  if (!is.finite(s) || s < 0) stop("Substrate concentration [S] must be >= 0.", call. = FALSE)
  if (!is.finite(k) || k <= 0) stop("Km must be strictly positive.", call. = FALSE)

  data.frame(
    Mechanism = c("Competitive (IC50 / (1 + [S]/Km))",
                  "Non-competitive (IC50)",
                  "Uncompetitive (IC50 / (1 + Km/[S]))"),
    Ki = c(
      ic / (1 + s / k),
      ic,
      if (s > 0) ic / (1 + k / s) else NA_real_
    ),
    stringsAsFactors = FALSE
  )
}

# Apparent (Vmax_app, Km_app) at inhibitor concentration I for linearisable enzyme models
kinetics_app_params <- function(res, iv = 0) {
  co <- res$coefs
  vm <- co[["Vmax"]] %||% NA_real_
  km <- co[["Km"]] %||% co[["K_half"]] %||% NA_real_
  sm <- res$sub_model %||% res$model
  if (sm == "competitive") {
    km <- km * (1 + iv / co[["Ki"]])
  } else if (sm == "noncompetitive") {
    vm <- vm / (1 + iv / co[["Ki"]])
  } else if (sm == "uncompetitive") {
    den <- 1 + iv / co[["Ki"]]
    vm <- vm / den; km <- km / den
  } else if (sm == "mixed") {
    vm <- vm / (1 + iv / co[["Kiu"]])
    km <- km * (1 + iv / co[["Kic"]]) / (1 + iv / co[["Kiu"]])
  }
  c(Vmax = vm, Km = km)
}

# Comprehensive enzyme kinetics & diagnostic visualization suite
plot_kinetics <- function(res,
                          view = c("saturation", "residuals", "lineweaver_burk", "hanes_woolf",
                                   "eadie_hofstee", "dixon", "cornish_bowden", "hill_plot"),
                          spec = NULL, show_reps = TRUE, show_guides = TRUE,
                          show_eq = TRUE, extend_axes = TRUE) {
  view <- match.arg(view)
  sp <- biochem_base_spec(spec, box = TRUE)
  coef_get <- function(co, nm) if (!is.null(co) && nm %in% names(co)) unname(co[[nm]]) else NULL
  long <- res$long
  sh <- suppressWarnings(as.integer(sp$point_shape %||% 16L))
  if (!is.finite(sh)) sh <- 16L
  ps <- sp$point_size %||% 2.5
  pa <- sp$point_alpha %||% 0.9
  pst <- sp$point_stroke %||% 0.6
  lw <- sp$line_width %||% 0.7
  ew <- max(0.02, sp$err_width %||% 0.25)

  # Summary per (Series, S)
  sm <- do.call(rbind, lapply(split(long, list(long$Series, long$S), drop = TRUE), function(d) {
    data.frame(Series = d$Series[1], S = d$S[1], I = d$I[1],
               mean_v = mean(d$v), sd_v = if (nrow(d) > 1) stats::sd(d$v) else NA_real_,
               mean_res = mean(d$Residual), sd_res = if (nrow(d) > 1) stats::sd(d$Residual) else NA_real_,
               stringsAsFactors = FALSE)
  }))
  lv <- levels(long$Series)
  s_pos <- sort(unique(long$S[long$S > 0]))
  i_vals <- sort(unique(long$I))
  sub_txt <- sprintf("%s | R\u00B2 = %.4f | AIC = %.1f", res$model_label, res$r2 %||% NA_real_, res$aic %||% NA_real_)

  # Dixon / Cornish-Bowden group by substrate concentration across inhibitor [I]
  if (view %in% c("dixon", "cornish_bowden")) {
    if (length(i_vals) < 2L) {
      return(ggplot2::ggplot() +
               ggplot2::annotate("text", 0, 0, label = sprintf("%s plot requires multi-[I] inhibition data\n(switch Kinetic model to Enzyme inhibition).",
                                                               if (view == "dixon") "Dixon" else "Cornish-Bowden")) +
               ggplot2::theme_void())
    }
    lv_s <- paste0("[S] = ", s_pos)
    cols_s <- group_cols(sp, lv_s)
    pt_df <- sm[sm$S > 0 & sm$mean_v > 0, , drop = FALSE]
    pt_df$S_grp <- factor(paste0("[S] = ", pt_df$S), levels = lv_s)
    pt_df$y_val <- if (view == "dixon") 1 / pt_df$mean_v else pt_df$S / pt_df$mean_v

    ki_est <- coef_get(res$coefs, "Ki") %||% coef_get(res$coefs, "Kic") %||% (max(i_vals) * 0.5)
    i_lo <- if (isTRUE(extend_axes)) min(-abs(ki_est) * 1.25, -0.2 * max(i_vals)) else min(i_vals)
    i_grid <- seq(i_lo, max(i_vals) * 1.05, length.out = 120L)

    ln_df <- do.call(rbind, lapply(s_pos, function(sv) {
      co <- res$coefs; sm_id <- res$sub_model
      # Exact analytical straight-line relation vs [I] for 1/v and [S]/v
      y_ln <- vapply(i_grid, function(iv) {
        if (view == "dixon") {
          denom <- co[["Vmax"]] * sv
          if (sm_id == "competitive") (co[["Km"]] * (1 + iv / co[["Ki"]]) + sv) / denom
          else if (sm_id == "noncompetitive") ((co[["Km"]] + sv) * (1 + iv / co[["Ki"]])) / denom
          else if (sm_id == "uncompetitive") (co[["Km"]] + sv * (1 + iv / co[["Ki"]])) / denom
          else (co[["Km"]] * (1 + iv / co[["Kic"]]) + sv * (1 + iv / co[["Kiu"]])) / denom
        } else {
          if (sm_id == "competitive") (co[["Km"]] * (1 + iv / co[["Ki"]]) + sv) / co[["Vmax"]]
          else if (sm_id == "noncompetitive") ((co[["Km"]] + sv) * (1 + iv / co[["Ki"]])) / co[["Vmax"]]
          else if (sm_id == "uncompetitive") (co[["Km"]] + sv * (1 + iv / co[["Ki"]])) / co[["Vmax"]]
          else (co[["Km"]] * (1 + iv / co[["Kic"]]) + sv * (1 + iv / co[["Kiu"]])) / co[["Vmax"]]
        }
      }, numeric(1))
      data.frame(I = i_grid, y_val = y_ln, S_grp = factor(paste0("[S] = ", sv), levels = lv_s), stringsAsFactors = FALSE)
    }))

    p <- ggplot2::ggplot(pt_df, ggplot2::aes(I, y_val, colour = S_grp)) +
      ggplot2::geom_vline(xintercept = 0, linetype = "dotted", colour = "grey55") +
      ggplot2::geom_hline(yintercept = 0, linetype = "dotted", colour = "grey55") +
      ggplot2::geom_line(data = ln_df, ggplot2::aes(I, y_val, colour = S_grp), linewidth = lw * 1.1) +
      ggplot2::geom_point(size = ps * 1.15, shape = sh, alpha = pa, stroke = pst) +
      ggplot2::scale_colour_manual(values = cols_s, name = NULL)
    return(biochem_finalize_plot(
      p, sp,
      def_title = if (view == "dixon") "Dixon Inhibition Diagnostic Plot" else "Cornish-Bowden Inhibition Diagnostic Plot",
      def_sub = paste(sub_txt, "| Solid lines from global nonlinear fit"),
      def_x = res$i_name %||% "Inhibitor concentration [I]",
      def_y = if (view == "dixon") "1 / v\u2080" else paste0("[", res$s_name, "] / v\u2080")
    ))
  }

  cols <- group_cols(sp, lv)

  if (view == "residuals") {
    p <- ggplot2::ggplot(sm, ggplot2::aes(S, mean_res, colour = Series)) +
      ggplot2::geom_hline(yintercept = 0, linetype = "dashed", colour = "grey40", linewidth = lw * 0.9)
    if (isTRUE(show_reps) && nrow(long) > nrow(sm)) {
      p <- p + ggplot2::geom_point(data = long, ggplot2::aes(S, Residual, colour = Series),
                                   size = ps * 0.8, alpha = min(0.55, pa * 0.6), shape = sh)
    }
    if (any(is.finite(sm$sd_res))) {
      rerr <- sm[is.finite(sm$sd_res), , drop = FALSE]
      xr <- max(1e-9, diff(range(sm$S)))
      p <- p + ggplot2::geom_errorbar(data = rerr, ggplot2::aes(x = S, ymin = mean_res - sd_res, ymax = mean_res + sd_res, colour = Series),
                                      inherit.aes = FALSE, width = xr * 0.08 * ew, linewidth = lw * 0.75)
    }
    p <- p + ggplot2::geom_point(size = ps * 1.15, shape = sh, alpha = pa, stroke = pst) +
      ggplot2::scale_colour_manual(values = cols, name = NULL)
    if (!res$need_inh) p <- p + ggplot2::guides(colour = "none")
    return(biochem_finalize_plot(
      p, sp,
      def_title = paste("Residuals:", res$model_label),
      def_sub = sprintf("Observed v\u2080 minus fitted v\u2080 | RMSE = %.4f", res$rmse %||% NA_real_),
      def_x = bc_s_lab(res),
      def_y = "Residual (v\u2080 \u2212 fitted)"
    ))
  }

  if (view == "hill_plot") {
    vmax_ref <- coef_get(res$coefs, "Vmax") %||% (max(long$v, na.rm = TRUE) * 1.05)
    hp <- sm[sm$S > 0 & sm$mean_v > 0 & sm$mean_v < vmax_ref, , drop = FALSE]
    if (nrow(hp) < 2L) {
      return(ggplot2::ggplot() + ggplot2::annotate("text", 0, 0, label = "Insufficient points strictly below Vmax for Hill transformation.") + ggplot2::theme_void())
    }
    hp$logS <- log10(hp$S)
    hp$logitY <- log10(hp$mean_v / (vmax_ref - hp$mean_v))
    lxg <- seq(min(hp$logS) - 0.15, max(hp$logS) + 0.15, length.out = 160L)
    ln_h <- do.call(rbind, lapply(i_vals, function(iv) {
      s_g <- 10^lxg
      vp <- stats::predict(res$fit, newdata = data.frame(S = s_g, I = iv))
      keep <- vp > 0 & vp < vmax_ref
      if (!any(keep)) return(NULL)
      data.frame(Series = factor(if (res$need_inh) paste0("[I] = ", iv) else "Velocity", levels = lv),
                 logS = lxg[keep], logitY = log10(vp[keep] / (vmax_ref - vp[keep])), stringsAsFactors = FALSE)
    }))
    p <- ggplot2::ggplot(hp, ggplot2::aes(logS, logitY, colour = Series)) +
      ggplot2::geom_hline(yintercept = 0, linetype = "dotted", colour = "grey55") +
      ggplot2::geom_line(data = ln_h, linewidth = lw * 1.15) +
      ggplot2::geom_point(size = ps * 1.15, shape = sh, alpha = pa, stroke = pst)
    if (isTRUE(show_guides)) {
      km_pt <- coef_get(res$coefs, "K_half") %||% coef_get(res$coefs, "Km") %||% NA_real_
      if (is.finite(km_pt) && km_pt > 0) {
        p <- p + ggplot2::geom_abline(intercept = -log10(km_pt), slope = 1, linetype = "dashed", colour = "grey50", linewidth = lw * 0.8)
      }
    }
    p <- p + ggplot2::scale_colour_manual(values = cols, name = NULL)
    if (!res$need_inh) p <- p + ggplot2::guides(colour = "none")
    return(biochem_finalize_plot(
      p, sp,
      def_title = "Hill plot (cooperativity)",
      def_sub = paste(sub_txt, if (isTRUE(show_guides)) "| Dashed slope = 1 reference" else ""),
      def_x = paste0("log10 [", res$s_name, "]"),
      def_y = "log10 (v\u2080 / (Vmax \u2212 v\u2080))"
    ))
  }

  # Grid curves for saturation, LB, Hanes-Woolf, Eadie-Hofstee
  s_grid <- seq(min(s_pos) * 0.7, max(long$S) * 1.05, length.out = 220)
  curve_df <- do.call(rbind, lapply(i_vals, function(iv) {
    nd <- data.frame(S = s_grid, I = iv)
    vp <- stats::predict(res$fit, newdata = nd)
    data.frame(Series = factor(if (res$need_inh) paste0("[I] = ", iv) else "Velocity", levels = lv),
               S = s_grid, I = iv, v = vp,
               invS = 1 / s_grid, invV = 1 / vp, s_over_v = s_grid / vp, v_over_S = vp / s_grid,
               stringsAsFactors = FALSE)
  }))

  if (view == "saturation") {
    p <- ggplot2::ggplot(sm, ggplot2::aes(S, mean_v, colour = Series))
    if (isTRUE(show_reps) && nrow(long) > nrow(sm)) {
      p <- p + ggplot2::geom_point(data = long, ggplot2::aes(S, v, colour = Series),
                                   size = ps * 0.8, alpha = min(0.45, pa * 0.55), shape = sh)
    }
    p <- p + ggplot2::geom_line(data = curve_df, ggplot2::aes(S, v, colour = Series), linewidth = lw * 1.2)
    if (any(is.finite(sm$sd_v))) {
      se_df <- sm[is.finite(sm$sd_v), , drop = FALSE]
      xr <- max(1e-9, diff(range(sm$S)))
      p <- p + ggplot2::geom_errorbar(data = se_df, ggplot2::aes(x = S, ymin = mean_v - sd_v, ymax = mean_v + sd_v, colour = Series),
                                      inherit.aes = FALSE, width = xr * 0.08 * ew, linewidth = lw * 0.75)
    }
    p <- p + ggplot2::geom_point(size = ps * 1.15, shape = sh, alpha = pa, stroke = pst)
    if (isTRUE(show_guides) && !res$need_inh && res$model %in% c("mm", "hill") && "Vmax" %in% names(res$coefs)) {
      vm <- coef_get(res$coefs, "Vmax")
      km <- coef_get(res$coefs, "Km") %||% coef_get(res$coefs, "K_half") %||% NA_real_
      if (is.finite(vm)) {
        p <- p + ggplot2::geom_hline(yintercept = vm, linetype = "dashed", colour = "grey45", linewidth = lw * 0.8)
        if (is.finite(km)) {
          p <- p +
            ggplot2::annotate("segment", x = min(sm$S), xend = km, y = 0.5 * vm, yend = 0.5 * vm, linetype = "dotted", colour = "grey45", linewidth = lw * 0.8) +
            ggplot2::annotate("segment", x = km, xend = km, y = 0.5 * vm, yend = -Inf, linetype = "dotted", colour = "grey45", linewidth = lw * 0.8)
        }
      }
    }
    if (isTRUE(show_eq)) {
      p_lines <- vapply(seq_len(min(4L, nrow(res$params))), function(i) {
        sprintf("%s = %.3g", res$params$Parameter[i], res$params$Estimate[i])
      }, character(1))
      p_txt <- paste(c(p_lines, sprintf("R\u00B2 = %.4f", res$r2 %||% NA_real_)), collapse = "\n")
      xr <- range(sm$S); yr <- range(c(sm$mean_v, curve_df$v), na.rm = TRUE)
      p <- p + ggplot2::annotate("label", x = xr[2] - 0.03 * diff(xr), y = yr[1] + 0.06 * diff(yr),
                                 label = p_txt, hjust = 1, vjust = 0,
                                 fill = grDevices::adjustcolor("white", 0.9),
                                 size = (sp$base_size %||% 13) * 0.25, family = sp$font_family %||% "sans")
    }
    p <- p + ggplot2::scale_colour_manual(values = cols, name = NULL)
    if (!res$need_inh) p <- p + ggplot2::guides(colour = "none")
    return(biochem_finalize_plot(
      p, sp,
      def_title = paste("Enzyme kinetics:", res$model_label),
      def_sub = sub_txt,
      def_x = bc_s_lab(res),
      def_y = bc_v_lab(res)
    ))
  }

  if (view == "lineweaver_burk") {
    sm_lb <- sm[sm$S > 0 & sm$mean_v > 0, , drop = FALSE]
    sm_lb$invS <- 1 / sm_lb$S; sm_lb$invV <- 1 / sm_lb$mean_v
    if (isTRUE(extend_axes) && res$model %in% c("mm", "inhibition")) {
      max_is <- max(sm_lb$invS) * 1.06
      min_is <- min(vapply(i_vals, function(iv) -1 / kinetics_app_params(res, iv)[["Km"]], numeric(1))) * 1.05
      is_grid <- seq(min_is, max_is, length.out = 180L)
      lb_df <- do.call(rbind, lapply(i_vals, function(iv) {
        ap <- kinetics_app_params(res, iv)
        data.frame(Series = factor(if (res$need_inh) paste0("[I] = ", iv) else "Velocity", levels = lv),
                   invS = is_grid, invV = (ap[["Km"]] / ap[["Vmax"]]) * is_grid + (1 / ap[["Vmax"]]), stringsAsFactors = FALSE)
      }))
    } else {
      lb_df <- curve_df
    }
    p <- ggplot2::ggplot(sm_lb, ggplot2::aes(invS, invV, colour = Series)) +
      ggplot2::geom_vline(xintercept = 0, linetype = "dotted", colour = "grey55") +
      ggplot2::geom_hline(yintercept = 0, linetype = "dotted", colour = "grey55") +
      ggplot2::geom_line(data = lb_df, ggplot2::aes(invS, invV, colour = Series), linewidth = lw * 1.1) +
      ggplot2::geom_point(size = ps * 1.15, shape = sh, alpha = pa, stroke = pst) +
      ggplot2::scale_colour_manual(values = cols, name = NULL)
    if (!res$need_inh) p <- p + ggplot2::guides(colour = "none")
    return(biochem_finalize_plot(
      p, sp,
      def_title = "Lineweaver-Burk double-reciprocal plot",
      def_sub = paste(sub_txt, "| Lines transformed from nonlinear fit"),
      def_x = paste0("1 / [", res$s_name, "]"),
      def_y = "1 / v\u2080"
    ))
  }

  if (view == "hanes_woolf") {
    sm_hw <- sm[sm$S > 0 & sm$mean_v > 0, , drop = FALSE]
    sm_hw$s_over_v <- sm_hw$S / sm_hw$mean_v
    if (isTRUE(extend_axes) && res$model %in% c("mm", "inhibition")) {
      max_s <- max(sm_hw$S) * 1.06
      min_s <- min(vapply(i_vals, function(iv) -kinetics_app_params(res, iv)[["Km"]], numeric(1))) * 1.05
      sg <- seq(min_s, max_s, length.out = 180L)
      hw_df <- do.call(rbind, lapply(i_vals, function(iv) {
        ap <- kinetics_app_params(res, iv)
        data.frame(Series = factor(if (res$need_inh) paste0("[I] = ", iv) else "Velocity", levels = lv),
                   S = sg, s_over_v = sg / ap[["Vmax"]] + ap[["Km"]] / ap[["Vmax"]], stringsAsFactors = FALSE)
      }))
    } else {
      hw_df <- curve_df
    }
    p <- ggplot2::ggplot(sm_hw, ggplot2::aes(S, s_over_v, colour = Series)) +
      ggplot2::geom_vline(xintercept = 0, linetype = "dotted", colour = "grey55") +
      ggplot2::geom_hline(yintercept = 0, linetype = "dotted", colour = "grey55") +
      ggplot2::geom_line(data = hw_df, ggplot2::aes(S, s_over_v, colour = Series), linewidth = lw * 1.1) +
      ggplot2::geom_point(size = ps * 1.15, shape = sh, alpha = pa, stroke = pst) +
      ggplot2::scale_colour_manual(values = cols, name = NULL)
    if (!res$need_inh) p <- p + ggplot2::guides(colour = "none")
    return(biochem_finalize_plot(
      p, sp,
      def_title = "Hanes-Woolf plot ([S]/v\u2080 vs [S])",
      def_sub = paste(sub_txt, "| Slope = 1/Vmax, X-intercept = \u2212Km"),
      def_x = bc_s_lab(res),
      def_y = paste0("[", res$s_name, "] / v\u2080")
    ))
  }

  # Eadie-Hofstee (default remaining view)
  sm_eh <- sm[sm$S > 0, , drop = FALSE]
  sm_eh$v_over_S <- sm_eh$mean_v / sm_eh$S
  p <- ggplot2::ggplot(sm_eh, ggplot2::aes(v_over_S, mean_v, colour = Series)) +
    ggplot2::geom_line(data = curve_df, ggplot2::aes(v_over_S, v, colour = Series), linewidth = lw * 1.1) +
    ggplot2::geom_point(size = ps * 1.15, shape = sh, alpha = pa, stroke = pst) +
    ggplot2::scale_colour_manual(values = cols, name = NULL)
  if (!res$need_inh) p <- p + ggplot2::guides(colour = "none")
  biochem_finalize_plot(
    p, sp,
    def_title = "Eadie-Hofstee plot",
    def_sub = paste(sub_txt, "| Lines transformed from nonlinear fit"),
    def_x = paste0("v\u2080 / [", res$s_name, "]"),
    def_y = bc_v_lab(res)
  )
}

# 3. Protein Biophysics: Thermal Melting (Tm), Arrhenius Ea & DLS Debye --------

# Fit two-state Boltzmann thermal unfolding curve and extract Tm +/- SE
run_tm_melting <- function(df, temp_col = 1, resp_col = 2, normalise = TRUE) {
  if (!is.data.frame(df) || ncol(df) < 2) stop("Thermal melting table needs Temperature and Signal columns.", call. = FALSE)
  T_vec <- suppressWarnings(as.numeric(df[[temp_col]]))
  y_vec <- suppressWarnings(as.numeric(df[[resp_col]]))
  ok <- is.finite(T_vec) & is.finite(y_vec)
  T_vec <- T_vec[ok]; y_vec <- y_vec[ok]
  if (length(T_vec) < 5) stop("At least 5 valid temperature points are required for Boltzmann fitting.", call. = FALSE)

  ord <- order(T_vec)
  T_vec <- T_vec[ord]; y_vec <- y_vec[ord]
  n <- length(T_vec)
  a1_0 <- mean(y_vec[seq_len(max(2, floor(n * 0.2)))])
  a2_0 <- mean(y_vec[seq(max(1, n - floor(n * 0.2) + 1), n)])
  mid_y <- 0.5 * (a1_0 + a2_0)
  tm_0 <- T_vec[which.min(abs(y_vec - mid_y))]
  dt_0 <- max(diff(range(T_vec)) / 20, 1.5)

  fit <- biochem_fit_nls(
    y ~ A2 + (A1 - A2) / (1 + exp((T - Tm) / dT)),
    data = data.frame(T = T_vec, y = y_vec),
    start = list(A1 = a1_0, A2 = a2_0, Tm = tm_0, dT = dt_0),
    lower = c(A1 = -Inf, A2 = -Inf, Tm = min(T_vec), dT = 0.2),
    upper = c(A1 = Inf, A2 = Inf, Tm = max(T_vec), dT = diff(range(T_vec)))
  )
  if (is.null(fit)) stop("Boltzmann thermal melting fit failed to converge.", call. = FALSE)

  pred_raw <- stats::predict(fit)
  st <- biochem_nls_coef_table(fit, y_vec, pred_raw)
  co <- st$coefs
  span <- co[["A1"]] - co[["A2"]]
  use_norm <- isTRUE(normalise) && abs(span) > 1e-12
  y_obs <- if (use_norm) (y_vec - co[["A2"]]) / span else y_vec
  y_fit <- if (use_norm) (pred_raw - co[["A2"]]) / span else pred_raw

  list(
    fit        = fit,
    params     = st$table,
    Tm         = co[["Tm"]],
    Tm_SE      = st$table$SE[st$table$Parameter == "Tm"],
    dT         = co[["dT"]],
    A1         = co[["A1"]],
    A2         = co[["A2"]],
    r2         = st$r2,
    rmse       = st$rmse,
    normalised = use_norm,
    data       = data.frame(Temperature = T_vec, Observed = y_obs, Fitted = y_fit, Raw = y_vec, stringsAsFactors = FALSE),
    temp_name  = names(df)[temp_col],
    resp_name  = names(df)[resp_col]
  )
}

# Thermal denaturation Tm figure (Sigmoidal unfolding or First-derivative -dY/dT peak)
plot_tm_melting <- function(res, spec = NULL, label = "Protein",
                            view = c("sigmoidal", "derivative"),
                            show_guides = TRUE, show_labels = TRUE) {
  view <- match.arg(view)
  sp <- biochem_base_spec(spec, box = TRUE)
  if (is.null(spec$legend_pos)) sp$legend_pos <- "inside_tr"
  if (is.null(spec$legend_frame)) sp$legend_frame <- TRUE

  d <- res$data
  co <- stats::coef(res$fit)
  span <- co[["A1"]] - co[["A2"]]
  tm <- res$Tm; tm_se <- res$Tm_SE; dt <- co[["dT"]]
  tg <- seq(min(d$Temperature), max(d$Temperature), length.out = 250)

  cols <- group_cols(sp, c("Observed", "Fitted"))
  obs_col <- cols[["Observed"]]
  fit_col <- cols[["Fitted"]]
  sh_obs <- suppressWarnings(as.integer(sp$point_shape %||% 15L))
  if (!is.finite(sh_obs)) sh_obs <- 15L
  sh_fit <- if (sh_obs == 18L) 17L else 18L
  ps <- sp$point_size %||% 2.5
  pa <- sp$point_alpha %||% 0.9
  pst <- sp$point_stroke %||% 0.6
  lw <- sp$line_width %||% 0.7

  if (view == "derivative") {
    # Exact analytical -d(Fraction Native)/dT for sigmoidal unfolding transition
    ex <- exp((tg - tm) / dt)
    deriv_g <- ex / (dt * (1 + ex)^2)
    deriv_curve <- data.frame(Temperature = tg, dY = deriv_g, Series = factor("Fitted", levels = c("Observed", "Fitted")))

    obs_mid <- 0.5 * (d$Temperature[-nrow(d)] + d$Temperature[-1])
    obs_dy  <- -diff(d$Observed) / diff(d$Temperature)
    obs_df  <- data.frame(Temperature = obs_mid, dY = obs_dy, Series = factor("Observed", levels = c("Observed", "Fitted")))

    p <- ggplot2::ggplot(obs_df, ggplot2::aes(Temperature, dY, colour = Series, shape = Series)) +
      ggplot2::geom_line(colour = obs_col, linewidth = lw * 0.65, alpha = 0.65) +
      ggplot2::geom_line(data = deriv_curve, ggplot2::aes(Temperature, dY, colour = Series),
                         inherit.aes = FALSE, colour = fit_col, linewidth = lw * 1.35) +
      ggplot2::geom_point(size = ps * 1.05, alpha = pa, stroke = pst) +
      ggplot2::scale_colour_manual(values = cols, name = NULL) +
      ggplot2::scale_shape_manual(values = c(Observed = sh_obs, Fitted = sh_fit), name = NULL)
    if (isTRUE(show_guides)) {
      p <- p + ggplot2::geom_vline(xintercept = tm, linetype = "dashed", colour = "grey30", linewidth = lw * 0.9)
    }
    if (isTRUE(show_labels)) {
      pk_y <- max(c(deriv_curve$dY, obs_df$dY), na.rm = TRUE)
      p <- p + ggplot2::annotate("text", x = tm, y = pk_y * 0.98,
                                 label = sprintf("Tm = %.2f \u00B0C", tm), hjust = -0.08, vjust = 1,
                                 fontface = "bold", size = (sp$base_size %||% 13) * 0.28, family = sp$font_family)
    }
    return(biochem_finalize_plot(
      p, sp,
      def_title = paste("First-derivative melting peak:", label),
      def_sub = sprintf("\u2212d(fraction native)/dT; peak Tm = %.2f \u00B0C", tm),
      def_x = "Temperature (\u00B0C)",
      def_y = "\u2212d(fraction native) / dT (\u00B0C\u207B\u00B9)"
    ))
  }

  pr_g <- stats::predict(res$fit, newdata = data.frame(T = tg))
  yf_g <- if (isTRUE(res$normalised) && abs(span) > 1e-12) (pr_g - co[["A2"]]) / span else pr_g
  curve_df <- data.frame(Temperature = tg, Fitted = yf_g)

  mid_y <- if (isTRUE(res$normalised)) 0.5 else 0.5 * (co[["A1"]] + co[["A2"]])
  y_bot <- min(c(0, d$Observed, d$Fitted), na.rm = TRUE)

  long_pts <- rbind(
    data.frame(Temperature = d$Temperature, Value = d$Observed, Series = "Observed"),
    data.frame(Temperature = d$Temperature, Value = d$Fitted,   Series = "Fitted")
  )
  long_pts$Series <- factor(long_pts$Series, levels = c("Observed", "Fitted"))

  ann_txt <- if (is.finite(tm_se)) {
    { ci <- res$params[res$params$Parameter == "Tm", c("95% CI low", "95% CI high")]
      sprintf("Tm = %.2f \u00B0C (95%% CI %.2f to %.2f)\nR\u00B2 = %.4f", tm, ci[[1]], ci[[2]], res$r2 %||% NA_real_) }
  } else {
    sprintf("Tm (\u00B0C) = %.2f\nR\u00B2 = %.4f", tm, res$r2 %||% NA_real_)
  }
  xr <- range(d$Temperature)

  p <- ggplot2::ggplot(long_pts, ggplot2::aes(Temperature, Value, colour = Series, shape = Series)) +
    ggplot2::geom_line(data = d, ggplot2::aes(Temperature, Observed), inherit.aes = FALSE,
                       colour = obs_col, linewidth = lw * 0.7) +
    ggplot2::geom_line(data = curve_df, ggplot2::aes(Temperature, Fitted), inherit.aes = FALSE,
                       colour = fit_col, linewidth = lw * 1.35) +
    ggplot2::geom_point(size = ps * 1.1, alpha = pa, stroke = pst) +
    ggplot2::scale_colour_manual(values = cols, name = NULL) +
    ggplot2::scale_shape_manual(values = c(Observed = sh_obs, Fitted = sh_fit), name = NULL)

  if (isTRUE(show_guides)) {
    p <- p +
      ggplot2::annotate("segment", x = xr[1], xend = tm, y = mid_y, yend = mid_y,
                        linetype = "dashed", colour = "black", linewidth = 0.65) +
      ggplot2::annotate("segment", x = tm, xend = tm, y = mid_y, yend = -Inf,
                        linetype = "dashed", colour = "black", linewidth = 0.65,
                        arrow = grid::arrow(length = grid::unit(0.18, "cm"), type = "closed"))
  }
  if (isTRUE(show_labels)) {
    p <- p +
      ggplot2::annotate("text", x = xr[1] + 0.08 * diff(xr), y = mid_y - 0.14 * diff(range(c(d$Observed, d$Fitted))),
                        label = ann_txt, hjust = 0, vjust = 1, fontface = "bold",
                        size = (sp$base_size %||% 13) * 0.28, family = sp$font_family) +
      # state labels sit inside the plot, clear of the plateaus (offsets scale with the data range)
      ggplot2::annotate("text", x = xr[1] + 0.04 * diff(xr), y = max(d$Fitted) - 0.12 * diff(range(c(d$Observed, d$Fitted))),
                        label = "Folded", hjust = 0, vjust = 1, colour = "grey35", size = (sp$base_size %||% 13) * 0.27, family = sp$font_family) +
      ggplot2::annotate("text", x = xr[2] - 0.01 * diff(xr), y = y_bot + 0.24 * diff(range(c(d$Observed, d$Fitted))),
                        label = "Unfolded", hjust = 1, vjust = 0, colour = "grey35", size = (sp$base_size %||% 13) * 0.27, family = sp$font_family)
  }

  biochem_finalize_plot(
    p, sp,
    def_title = paste("Melting temperature (Tm):", label),
    def_sub = "",
    def_x = "Temperature (\u00B0C)",
    def_y = if (isTRUE(res$normalised)) "Fraction native" else res$resp_name
  )
}

# Fit Arrhenius equation ln(k) = ln(A) - (Ea / R) * (1 / T) to extract activation energy Ea
run_arrhenius <- function(df, temp_col = 1, rate_col = 2, temp_unit = c("C", "K")) {
  temp_unit <- match.arg(temp_unit)
  if (!is.data.frame(df) || ncol(df) < 2) stop("Arrhenius table needs Temperature and Rate columns.", call. = FALSE)
  t_raw <- suppressWarnings(as.numeric(df[[temp_col]]))
  k_vec <- suppressWarnings(as.numeric(df[[rate_col]]))
  ok <- is.finite(t_raw) & is.finite(k_vec) & k_vec > 0
  t_raw <- t_raw[ok]; k_vec <- k_vec[ok]
  if (length(t_raw) < 3) stop("At least 3 valid temperature points with positive rate constants are required.", call. = FALSE)

  t_k <- if (temp_unit == "C") t_raw + 273.15 else t_raw
  if (any(t_k <= 0)) stop("Absolute temperatures (K) must be strictly positive.", call. = FALSE)
  inv_t_1000 <- 1000 / t_k
  ln_k <- log(k_vec)

  fit <- stats::lm(ln_k ~ inv_t_1000, data = data.frame(inv_t_1000 = inv_t_1000, ln_k = ln_k))
  sm <- summary(fit)
  co <- stats::coef(fit)
  slope <- unname(co[["inv_t_1000"]])
  intercept <- unname(co[["(Intercept)"]])
  se_slope <- sm$coefficients["inv_t_1000", "Std. Error"]
  se_int <- sm$coefficients["(Intercept)", "Std. Error"]

  R_const <- 8.3144626
  ea_kj <- -slope * R_const
  ea_kj_se <- se_slope * R_const
  ea_kcal <- ea_kj / 4.184

  tbl <- data.frame(
    Metric   = c("Activation energy Ea (kJ/mol)", "Activation energy Ea (kcal/mol)",
                 "Pre-exponential ln(A)", "Arrhenius slope (-Ea / (1000 R))", "R-squared"),
    Estimate = c(ea_kj, ea_kcal, intercept, slope, sm$r.squared),
    SE       = c(ea_kj_se, ea_kj_se / 4.184, se_int, se_slope, NA_real_),
    stringsAsFactors = FALSE
  )
  tbl <- bc_add_ci(tbl, stats::df.residual(fit))

  list(
    fit        = fit,
    summary    = tbl,
    Ea_kJ_mol  = ea_kj,
    Ea_SE_kJ   = ea_kj_se,
    Ea_kcal    = ea_kcal,
    ln_A       = intercept,
    r2         = sm$r.squared,
    data       = data.frame(Temp_Raw = t_raw, Temp_K = t_k, invT_1000 = inv_t_1000, Rate = k_vec, ln_k = ln_k, Fitted = stats::fitted(fit), stringsAsFactors = FALSE)
  )
}

# Publication Arrhenius plot (ln k vs 1000/T)
plot_arrhenius <- function(res, spec = NULL) {
  sp <- biochem_base_spec(spec, box = TRUE)
  d <- res$data
  cols <- group_cols(sp, c("Observed", "Fitted"))
  sh <- suppressWarnings(as.integer(sp$point_shape %||% 16L))
  if (!is.finite(sh)) sh <- 16L

  xg <- seq(min(d$invT_1000) * 0.99, max(d$invT_1000) * 1.01, length.out = 100)
  line_df <- data.frame(invT_1000 = xg, ln_k = stats::predict(res$fit, newdata = data.frame(inv_t_1000 = xg)))
  lbl <- sprintf("Ea = %.2f \u00B1 %.2f kJ/mol\nR\u00B2 = %.4f", res$Ea_kJ_mol, res$Ea_SE_kJ, res$r2 %||% NA_real_)

  p <- ggplot2::ggplot(d, ggplot2::aes(invT_1000, ln_k)) +
    ggplot2::geom_line(data = line_df, ggplot2::aes(invT_1000, ln_k), colour = cols[["Fitted"]], linewidth = (sp$line_width %||% 0.7) * 1.15) +
    ggplot2::geom_point(shape = sh, size = (sp$point_size %||% 2.5) * 1.2, alpha = sp$point_alpha,
                        stroke = sp$point_stroke %||% 0.6, colour = cols[["Observed"]]) +
    ggplot2::annotate("text", x = max(d$invT_1000), y = max(c(d$ln_k, line_df$ln_k)),
                      label = lbl, hjust = 1, vjust = 1, size = (sp$base_size %||% 13) * 0.27,
                      family = sp$font_family)

  biochem_finalize_plot(
    p, sp,
    def_title = "Arrhenius plot (activation energy, Ea)",
    def_sub = sprintf("Ea = %.2f kJ/mol (%.2f kcal/mol) | R\u00B2 = %.4f", res$Ea_kJ_mol, res$Ea_kcal, res$r2),
    def_x = "1000 / T (K\u207B\u00B9)",
    def_y = "ln(k)"
  )
}

# DLS Debye molecular-mass analysis: KC/R = 1/Mw + 2 * A2 * C
run_debye <- function(df, conc_col = 1, kcr_col = 2) {
  if (!is.data.frame(df) || ncol(df) < 2) stop("Debye table needs Concentration and KC/R columns.", call. = FALSE)
  c_vec <- suppressWarnings(as.numeric(df[[conc_col]]))
  y_vec <- suppressWarnings(as.numeric(df[[kcr_col]]))
  ok <- is.finite(c_vec) & is.finite(y_vec)
  c_vec <- c_vec[ok]; y_vec <- y_vec[ok]
  if (length(c_vec) < 3) stop("At least 3 valid concentrations are required for Debye fitting.", call. = FALSE)

  fit <- stats::lm(y ~ c, data = data.frame(c = c_vec, y = y_vec))
  sm <- summary(fit)
  co <- stats::coef(fit)
  b0 <- unname(co[["(Intercept)"]]); b1 <- unname(co[["c"]])
  if (!is.finite(b0) || b0 <= 0) stop("Debye Y-intercept (1/Mw) must be strictly positive.", call. = FALSE)

  se_b0 <- sm$coefficients["(Intercept)", "Std. Error"]
  se_b1 <- sm$coefficients["c", "Std. Error"]
  mw_da <- 1 / b0
  mw_se <- se_b0 / (b0^2)
  a2    <- b1 / 2
  a2_se <- se_b1 / 2

  tbl <- data.frame(
    Metric   = c("Molecular mass Mw (Da)", "Molecular mass Mw (kDa)", "Second virial coefficient A2", "Intercept (1/Mw)", "Slope (2*A2)"),
    Estimate = c(mw_da, mw_da / 1000, a2, b0, b1),
    SE       = c(mw_se, mw_se / 1000, a2_se, se_b0, se_b1),
    stringsAsFactors = FALSE
  )
  tbl <- bc_add_ci(tbl, stats::df.residual(fit))   # Mw: delta-method SE, so its interval is approximate

  list(
    fit     = fit,
    summary = tbl,
    Mw_da   = mw_da,
    Mw_kda  = mw_da / 1000,
    Mw_SE   = mw_se,
    A2      = a2,
    A2_SE   = a2_se,
    r2      = sm$r.squared,
    data    = data.frame(Concentration = c_vec, KC_R = y_vec, Fitted = stats::fitted(fit), stringsAsFactors = FALSE),
    c_name  = names(df)[conc_col],
    y_name  = names(df)[kcr_col]
  )
}

# DLS Debye linear plot with superscript scientific Y-axis ticks and Mw annotation
plot_debye <- function(res, spec = NULL) {
  sp <- biochem_base_spec(spec, box = TRUE)
  d <- res$data
  cols <- group_cols(sp, c("Observed", "Fitted"))
  sh <- suppressWarnings(as.integer(sp$point_shape %||% 18L))
  if (!is.finite(sh)) sh <- 18L

  xg <- seq(0, max(d$Concentration) * 1.08, length.out = 100)
  line_df <- data.frame(Concentration = xg, KC_R = stats::predict(res$fit, newdata = data.frame(c = xg)))
  lbl <- sprintf("Mw = %.1f kDa (\u00B1 %.1f)\nA\u2082 = %.2e mol\u00B7mL/g\u00B2",
                 res$Mw_kda, res$Mw_SE / 1000, res$A2)

  p <- ggplot2::ggplot(d, ggplot2::aes(Concentration, KC_R)) +
    ggplot2::geom_line(data = line_df, ggplot2::aes(Concentration, KC_R), colour = cols[["Fitted"]], linewidth = (sp$line_width %||% 0.7) * 1.1) +
    ggplot2::geom_point(shape = sh, size = (sp$point_size %||% 2.5) * 1.35, alpha = sp$point_alpha,
                        stroke = sp$point_stroke %||% 0.6, colour = cols[["Observed"]]) +
    ggplot2::annotate("text", x = max(d$Concentration) * 0.98, y = max(c(d$KC_R, line_df$KC_R)),
                      label = lbl, hjust = 1, vjust = 1, size = (sp$base_size %||% 13) * 0.27,
                      family = sp$font_family)

  biochem_finalize_plot(
    p, sp,
    def_title = "DLS Debye plot (molecular mass)",
    def_sub = "",
    def_x = "Concentration (mg/mL)",
    def_y = "KC/R (mol/g)",
    y_labels = biochem_sci_y_labels
  )
}
