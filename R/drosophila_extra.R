# Drosophila: metabolism / body weight and neurological assays -------------------------------
# Added 25 Nov 2026 after user feedback (anti-diabetic and neurodegeneration groups).
# Same conventions as R/drosophila.R: one row per replicate (tube, vial or fly), statistics on
# the replicate-level values (the experimental unit), Welch tests with Holm-adjusted pairwise
# comparisons via droso_group_compare(), primary sources in REFS. Example data are simulated
# teaching data and are labelled as such.

DROSO_EXTRA_EXAMPLES <- c(
  "Body weight & water content (tubes of 10 flies; simulated)"   = "body_weight",
  "Glucose, trehalose, glycogen & TAG (per protein; simulated)"   = "metabolites",
  "Y-maze spontaneous alternation (arm sequences; simulated)"     = "ymaze",
  "Open-field locomotion & centre time (video tracking; simulated)" = "openfield",
  "Bang sensitivity: seizure recovery time (censored; simulated)" = "bang",
  "Rough-eye degeneration score (0-4 per fly; simulated)"         = "eye_score"
)

# Bundled simulated datasets for the metabolism and neurological workflows
droso_extra_example <- function(id) {
  learn_with_seed(2026, switch(id,
    body_weight = {
      g <- c(Control = 0, High_Sugar = 0.06, HS_plus_Metformin = 0.025); out <- list()
      for (sx in c("Female", "Male")) for (gi in names(g)) for (t in 1:5) {
        base <- if (sx == "Female") 1.10 else 0.72
        wet <- 10 * (base * (1 + g[[gi]]) + stats::rnorm(1, 0, 0.03))
        dry <- wet * (0.31 + 0.04 * (gi == "High_Sugar") + stats::rnorm(1, 0, 0.008))
        out[[length(out) + 1]] <- data.frame(Group = gi, Sex = sx, Tube = sprintf("%s_%s_T%d", substr(gi, 1, 4), substr(sx, 1, 1), t),
                                             Flies = 10L, Wet_mg = round(wet, 2), Dry_mg = round(dry, 2), stringsAsFactors = FALSE)
      }
      do.call(rbind, out)
    },
    metabolites = {
      eff <- list(Glucose = c(1, 1.9, 1.3), Trehalose = c(1, 1.5, 1.2), Glycogen = c(1, 1.3, 1.1), TAG = c(1, 1.6, 1.25))
      base <- c(Glucose = 0.020, Trehalose = 0.11, Glycogen = 0.09, TAG = 0.65)
      grp <- c("Control", "High_Sugar", "HS_plus_Metformin"); out <- list()
      for (a in names(eff)) for (gi in seq_along(grp)) for (r in 1:5) {
        prot <- round(stats::rnorm(1, 60, 5), 1)
        amt <- prot * base[[a]] * eff[[a]][gi] * exp(stats::rnorm(1, 0, 0.12))
        out[[length(out) + 1]] <- data.frame(Assay = a, Group = grp[gi], Sex = "Female", Sample = sprintf("%s_%d", substr(grp[gi], 1, 4), r),
                                             Amount_ug = round(amt, 3), Protein_ug = prot, Flies = 5L, stringsAsFactors = FALSE)
      }
      do.call(rbind, out)
    },
    ymaze = {
      mk <- function(n, p_alt) { s <- sample(c("A", "B", "C"), 2)
        while (length(s) < n) { prev2 <- s[length(s) - 1]; other <- setdiff(c("A", "B", "C"), s[length(s)])
          nxt <- if (stats::runif(1) < p_alt) setdiff(other, prev2) else prev2; s <- c(s, nxt[1]) }
        paste(s, collapse = "") }
      spec <- list(Control = 0.72, Neurodegeneration = 0.52, Rescue = 0.66); out <- list()
      for (gi in names(spec)) for (f in 1:14) out[[length(out) + 1]] <- data.frame(Fly_ID = sprintf("%s_%02d", substr(gi, 1, 4), f), Group = gi,
        Arm_Sequence = mk(sample(10:24, 1), spec[[gi]]), stringsAsFactors = FALSE)
      do.call(rbind, out)
    },
    openfield = {
      spec <- list(Control = c(950, 0.20), Neurodegeneration = c(610, 0.12), Rescue = c(860, 0.18)); out <- list()
      for (gi in names(spec)) for (f in 1:15) out[[length(out) + 1]] <- data.frame(Fly_ID = sprintf("%s_%02d", substr(gi, 1, 4), f), Group = gi,
        Distance_mm = round(max(50, stats::rnorm(1, spec[[gi]][1], 160))), Duration_s = 300,
        Centre_Time_s = round(300 * min(0.6, max(0.01, stats::rnorm(1, spec[[gi]][2], 0.05))), 1), stringsAsFactors = FALSE)
      do.call(rbind, out)
    },
    bang = {
      spec <- list(Control = c(0.1, 3), bss_Mutant = c(0.95, 45), bss_Rescue = c(0.6, 20)); out <- list()
      for (gi in names(spec)) for (f in 1:20) {
        par <- stats::runif(1) < spec[[gi]][1]
        rec <- if (par) stats::rexp(1, 1 / spec[[gi]][2]) + 2 else 0
        out[[length(out) + 1]] <- data.frame(Fly_ID = sprintf("%s_%02d", substr(gi, 1, 4), f), Group = gi, Paralysed = as.integer(par),
          Recovery_s = round(min(rec, 120), 1), Recovered = as.integer(!par || rec < 120), stringsAsFactors = FALSE)
      }
      do.call(rbind, out)
    },
    eye_score = {
      p <- list(Control = c(.6, .3, .1, 0, 0), Neurodegeneration = c(0, .1, .3, .4, .2), Rescue = c(.2, .4, .3, .1, 0)); out <- list()
      for (gi in names(p)) for (f in 1:20) out[[length(out) + 1]] <- data.frame(Fly_ID = sprintf("%s_%02d", substr(gi, 1, 4), f), Group = gi,
        Eye_Score = sample(0:4, 1, prob = p[[gi]]), stringsAsFactors = FALSE)
      do.call(rbind, out)
    },
    stop("Unknown Drosophila example: ", id, call. = FALSE)))
}

# shared helpers -------------------------------------------------------------------------------
droso_num <- function(df, col) if (is.null(col)) NULL else suppressWarnings(as.numeric(df[[col]]))

# Mean, SD, SEM and t-based 95% CI of replicate values, by group (and an optional facet)
droso_ci_summary <- function(v, grp, facet = NULL) {
  key <- if (is.null(facet)) list(grp) else list(facet, grp)
  sp <- split(v, key, drop = TRUE, sep = "\r")
  do.call(rbind, lapply(names(sp), function(k) {
    x <- sp[[k]][is.finite(sp[[k]])]; n <- length(x); m <- mean(x); s <- if (n > 1) stats::sd(x) else NA_real_
    h <- if (n > 1) stats::qt(0.975, n - 1) * s / sqrt(n) else NA_real_
    parts <- strsplit(k, "\r", fixed = TRUE)[[1]]
    data.frame(Facet = if (is.null(facet)) "" else parts[1], Group = if (is.null(facet)) k else parts[2],
               n = n, Mean = m, SD = s, SEM = s / sqrt(n), CI_lo = m - h, CI_hi = m + h, stringsAsFactors = FALSE)
  }))
}

# Group comparison per facet (sex, assay or metric), with the facet in the first column
droso_compare_by <- function(v, grp, facet, label) {
  fs <- if (is.null(facet)) "" else unique(facet)
  res <- lapply(fs, function(f) { i <- if (is.null(facet)) rep(TRUE, length(v)) else facet == f
    cmp <- droso_group_compare(v[i], grp[i], if (nzchar(f)) paste(label, "-", f) else label)
    list(omnibus = cmp$omnibus, pairwise = if (!is.null(cmp$pairwise)) cbind(Facet = f, cmp$pairwise) else NULL) })
  list(tests = do.call(rbind, lapply(res, `[[`, "omnibus")), pairwise = do.call(rbind, lapply(res, `[[`, "pairwise")))
}

# Replicate points with mean and 95% CI per group, optionally faceted
droso_dot_ci_plot <- function(d, sm, sp, title, sub, ylab, facet = FALSE, hline = NULL) {
  lv <- levels(d$Group); cols <- group_cols(sp, lv); sm$Group <- factor(sm$Group, levels = lv)
  ps <- sp$point_size %||% 2.5; lw <- sp$line_width %||% 0.75
  p <- ggplot2::ggplot(d, ggplot2::aes(Group, Value, colour = Group))
  if (!is.null(hline)) p <- p + ggplot2::geom_hline(yintercept = hline, linetype = "dashed", colour = "grey45", linewidth = lw * 0.9)
  p <- p + ggplot2::geom_jitter(width = 0.14, height = 0, size = ps, shape = droso_shape(sp), alpha = sp$point_alpha %||% 0.8) +
    ggplot2::geom_errorbar(data = sm, ggplot2::aes(x = Group, ymin = CI_lo, ymax = CI_hi, colour = Group), inherit.aes = FALSE, width = 0.22, linewidth = lw * 1.15) +
    ggplot2::geom_point(data = sm, ggplot2::aes(x = Group, y = Mean, colour = Group), inherit.aes = FALSE, shape = 95, size = ps * 3) +
    ggplot2::scale_colour_manual(values = cols, name = NULL)
  if (facet) p <- p + ggplot2::facet_wrap(~ Facet, scales = "free_y")
  droso_finalize_plot(p, sp, def_title = title, def_sub = sub, def_x = "Group", def_y = ylab, discrete_x = TRUE)
}

# 1. Body weight and water content ----------------------------------------------------------
# Wet (and dry) weight per fly from groups of flies weighed together; water content from
# wet and dry weight. The tube (or vial) is the experimental unit.
run_droso_weight <- function(df, metric = c("wet", "dry", "water"), alpha = 0.05) {
  metric <- match.arg(metric)
  if (!is.data.frame(df) || nrow(df) < 4L) stop("Body-weight table needs at least 4 rows (one per tube).", call. = FALSE)
  c_grp <- droso_pick_col(df, c("Group", "Genotype", "Diet", "Treatment"))
  c_sex <- droso_pick_col(df, c("Sex"))
  c_n   <- droso_pick_col(df, c("Flies", "N_Flies", "Flies_per_Tube", "N"))
  c_wet <- droso_pick_col(df, c("Wet_mg", "Wet_Weight_mg", "Weight_mg", "Fresh_mg", "Wet_Weight"))
  c_dry <- droso_pick_col(df, c("Dry_mg", "Dry_Weight_mg", "Dry_Weight"))
  if (is.null(c_grp) || is.null(c_wet)) stop("Body-weight table needs Group and Wet_mg (total weight of the flies in the tube) columns.", call. = FALSE)
  n <- if (is.null(c_n)) rep(1, nrow(df)) else droso_num(df, c_n)
  wet <- droso_num(df, c_wet) / n; dry <- if (is.null(c_dry)) NULL else droso_num(df, c_dry) / n
  if (metric != "wet" && is.null(dry)) stop("Dry weight and water content need a Dry_mg column (weight after drying, e.g. 24 h at 60 \u00b0C).", call. = FALSE)
  val <- switch(metric, wet = wet * 1000, dry = dry * 1000, water = 100 * (wet - dry) / wet)   # ug per fly, or %
  grp <- as.character(df[[c_grp]]); sex <- if (is.null(c_sex)) NULL else as.character(df[[c_sex]])
  ok <- is.finite(val) & !is.na(grp) & grp != ""
  d <- data.frame(Group = factor(grp[ok], levels = unique(grp[ok])), Facet = if (is.null(sex)) "" else sex[ok], Value = val[ok], stringsAsFactors = FALSE)
  lab <- c(wet = "Wet weight per fly (\u00b5g)", dry = "Dry weight per fly (\u00b5g)", water = "Water content (% of wet weight)")[[metric]]
  sm <- droso_ci_summary(d$Value, as.character(d$Group), if (is.null(sex)) NULL else d$Facet)
  cmp <- droso_compare_by(d$Value, d$Group, if (is.null(sex)) NULL else d$Facet, lab)
  refs <- c("tennessen2014", "musselman2011", "lazic2010", "welch", "holm")
  methods_txt <- sprintf("Flies were weighed in groups and %s was calculated per fly for each tube; the tube was the experimental unit (Lazic 2010).%s Groups were compared %swith Welch tests and Holm-adjusted pairwise Welch t tests (Tennessen et al. 2014; Musselman et al. 2011).",
    tolower(lab), if (metric == "water") " Water content was (wet \u2212 dry) / wet \u00d7 100." else "",
    if (is.null(sex)) "" else "separately for each sex ")
  list(data = d, summary = sm, tests = cmp$tests, pairwise = cmp$pairwise, metric = metric, y_label = lab,
       faceted = !is.null(sex), facet_name = "Sex", refs = refs, methods_text = methods_txt)
}

plot_droso_weight <- function(res, spec = NULL) {
  droso_dot_ci_plot(res$data, res$summary, droso_base_spec(spec, box = TRUE), "Body weight", "Each point = one tube; bar = mean \u00b1 95% CI",
                    res$y_label, facet = isTRUE(res$faceted))
}

# 2. Metabolites: glucose, trehalose, glycogen, TAG -----------------------------------------
# Metabolite amounts (from a colorimetric kit and its standard curve) normalised to protein or
# per fly, compared between groups separately for each assay.
run_droso_metabolites <- function(df, norm = c("protein", "fly", "none"), alpha = 0.05) {
  norm <- match.arg(norm)
  if (!is.data.frame(df) || nrow(df) < 4L) stop("Metabolite table needs at least 4 rows (one per sample).", call. = FALSE)
  c_as <- droso_pick_col(df, c("Assay", "Metabolite", "Analyte"))
  c_grp <- droso_pick_col(df, c("Group", "Genotype", "Diet", "Treatment"))
  c_amt <- droso_pick_col(df, c("Amount_ug", "Amount", "Value", "Concentration", "Conc"))
  c_pr <- droso_pick_col(df, c("Protein_ug", "Protein", "Total_Protein_ug"))
  c_n <- droso_pick_col(df, c("Flies", "N_Flies", "N"))
  if (is.null(c_grp) || is.null(c_amt)) stop("Metabolite table needs Group and Amount_ug columns (and Assay if several metabolites).", call. = FALSE)
  amt <- droso_num(df, c_amt)
  den <- switch(norm, protein = { if (is.null(c_pr)) stop("Normalising to protein needs a Protein_ug column (e.g. from a BCA or Bradford assay).", call. = FALSE); droso_num(df, c_pr) },
                fly = { if (is.null(c_n)) stop("Per-fly values need a Flies column (number of flies homogenised).", call. = FALSE); droso_num(df, c_n) },
                none = rep(1, nrow(df)))
  val <- amt / den
  assay <- if (is.null(c_as)) rep("Metabolite", nrow(df)) else as.character(df[[c_as]])
  grp <- as.character(df[[c_grp]]); ok <- is.finite(val) & den > 0 & !is.na(grp) & grp != ""
  d <- data.frame(Group = factor(grp[ok], levels = unique(grp[ok])), Facet = assay[ok], Value = val[ok], stringsAsFactors = FALSE)
  lab <- c(protein = "Amount per protein (\u00b5g / \u00b5g)", fly = "Amount per fly (\u00b5g)", none = "Amount (\u00b5g)")[[norm]]
  sm <- droso_ci_summary(d$Value, as.character(d$Group), d$Facet)
  cmp <- droso_compare_by(d$Value, d$Group, d$Facet, "Metabolite")
  refs <- c("tennessen2014", "musselman2011", "welch", "holm")
  methods_txt <- sprintf("Metabolite amounts were %s and compared between groups separately for each assay with Welch tests and Holm-adjusted pairwise Welch t tests (Tennessen et al. 2014). %d assays were tested; adjustment covers comparisons within each assay, not across assays.",
    c(protein = "normalised to total protein", fly = "expressed per fly", none = "analysed as measured")[[norm]], length(unique(d$Facet)))
  list(data = d, summary = sm, tests = cmp$tests, pairwise = cmp$pairwise, y_label = lab, facet_name = "Assay", refs = refs, methods_text = methods_txt)
}

plot_droso_metabolites <- function(res, spec = NULL) {
  droso_dot_ci_plot(res$data, res$summary, droso_base_spec(spec, box = TRUE), "Metabolites", "Each point = one sample; bar = mean \u00b1 95% CI",
                    res$y_label, facet = length(unique(res$data$Facet)) > 1)
}

# 3. Y-maze spontaneous alternation ---------------------------------------------------------
# Alternation: a run of three consecutive arm entries into three different arms. % alternation
# = alternations / (entries - 2) x 100 per fly (Lewis et al. 2017). Flies with fewer entries
# than `min_entries` are excluded and counted (a Plotwise convention; set it to your protocol).
run_droso_ymaze <- function(df, min_entries = 5, metric = c("alternation", "entries"), alpha = 0.05) {
  metric <- match.arg(metric)
  if (!is.data.frame(df) || nrow(df) < 4L) stop("Y-maze table needs at least 4 rows (one per fly).", call. = FALSE)
  c_grp <- droso_pick_col(df, c("Group", "Genotype", "Treatment"))
  c_seq <- droso_pick_col(df, c("Arm_Sequence", "Sequence", "Entries_Sequence", "Arms"))
  c_ent <- droso_pick_col(df, c("Entries", "Total_Entries", "N_Entries"))
  c_alt <- droso_pick_col(df, c("Alternations", "N_Alternations"))
  if (is.null(c_grp) || (is.null(c_seq) && (is.null(c_ent) || is.null(c_alt))))
    stop("Y-maze table needs Group and Arm_Sequence (e.g. ABCACB) columns, or Entries and Alternations.", call. = FALSE)
  if (!is.null(c_seq)) {
    arms <- lapply(toupper(as.character(df[[c_seq]])), function(s) strsplit(gsub("[^A-Z]", "", s), "")[[1]])
    bad <- vapply(arms, function(a) length(a) && length(unique(a)) > 3, TRUE)
    if (any(bad)) stop("Arm sequences should use three arm labels (e.g. A, B, C).", call. = FALSE)
    ent <- lengths(arms)
    alt <- vapply(arms, function(a) if (length(a) < 3) 0 else sum(vapply(seq_len(length(a) - 2), function(i) length(unique(a[i:(i + 2)])) == 3, TRUE)), 0)
  } else { ent <- droso_num(df, c_ent); alt <- droso_num(df, c_alt) }
  grp <- as.character(df[[c_grp]])
  keep <- is.finite(ent) & ent >= min_entries & !is.na(grp) & grp != ""
  pct <- 100 * alt / (ent - 2)
  val <- if (metric == "alternation") pct else ent
  d <- data.frame(Group = factor(grp[keep], levels = unique(grp[keep])), Facet = "", Value = val[keep], Entries = ent[keep], Alternations = alt[keep], stringsAsFactors = FALSE)
  excl <- as.data.frame(table(Group = grp[!keep & !is.na(grp) & grp != ""]), stringsAsFactors = FALSE)
  lab <- if (metric == "alternation") "Spontaneous alternation (%)" else "Total arm entries"
  sm <- droso_ci_summary(d$Value, as.character(d$Group))
  sm$Excluded_low_entries <- if (nrow(excl)) excl$Freq[match(sm$Group, excl$Group)] %||% 0 else 0
  sm$Excluded_low_entries[is.na(sm$Excluded_low_entries)] <- 0
  cmp <- droso_group_compare(d$Value, d$Group, lab)
  refs <- c("lewis2017", "lazic2010", "welch", "holm")
  methods_txt <- sprintf("Arm entries in a Y-maze were scored per fly; an alternation was three consecutive entries into three different arms, and %% alternation = alternations / (entries \u2212 2) \u00d7 100 (Lewis et al. 2017). Flies with fewer than %d entries were excluded (%d fly/flies). %s were compared between groups with Welch tests and Holm-adjusted pairwise tests. Report total entries as well: differences in activity can affect alternation.",
    min_entries, sum(!keep), if (metric == "alternation") "Alternation percentages" else "Total entries")
  list(data = d, summary = sm, tests = cmp$omnibus, pairwise = cmp$pairwise, y_label = lab, metric = metric, refs = refs, methods_text = methods_txt)
}

plot_droso_ymaze <- function(res, spec = NULL) {
  droso_dot_ci_plot(res$data, res$summary, droso_base_spec(spec, box = TRUE), "Y-maze spontaneous alternation",
                    "Each point = one fly; bar = mean \u00b1 95% CI", res$y_label)
}

# 4. Open-field locomotion ------------------------------------------------------------------
# Video-tracking summaries per fly: distance, mean speed and time in the central zone
# (centrophobism / thigmotaxis; Martin 2004; Besson & Martin 2005).
run_droso_openfield <- function(df, metric = c("distance", "speed", "centre"), alpha = 0.05) {
  metric <- match.arg(metric)
  if (!is.data.frame(df) || nrow(df) < 4L) stop("Open-field table needs at least 4 rows (one per fly).", call. = FALSE)
  c_grp <- droso_pick_col(df, c("Group", "Genotype", "Treatment"))
  c_dist <- droso_pick_col(df, c("Distance_mm", "Distance", "Path_Length_mm"))
  c_dur <- droso_pick_col(df, c("Duration_s", "Duration", "Time_s"))
  c_cen <- droso_pick_col(df, c("Centre_Time_s", "Center_Time_s", "Centre_s", "Center_s"))
  c_pct <- droso_pick_col(df, c("Pct_Centre", "Pct_Center", "Centre_Pct", "Center_Pct"))
  if (is.null(c_grp)) stop("Open-field table needs a Group column.", call. = FALSE)
  dur <- droso_num(df, c_dur)
  val <- switch(metric,
    distance = { if (is.null(c_dist)) stop("Distance needs a Distance_mm column.", call. = FALSE); droso_num(df, c_dist) },
    speed = { if (is.null(c_dist) || is.null(c_dur)) stop("Mean speed needs Distance_mm and Duration_s columns.", call. = FALSE); droso_num(df, c_dist) / dur },
    centre = { if (!is.null(c_pct)) droso_num(df, c_pct) else if (!is.null(c_cen) && !is.null(c_dur)) 100 * droso_num(df, c_cen) / dur
               else stop("Centre time needs Centre_Time_s and Duration_s (or Pct_Centre) columns.", call. = FALSE) })
  grp <- as.character(df[[c_grp]]); ok <- is.finite(val) & !is.na(grp) & grp != ""
  d <- data.frame(Group = factor(grp[ok], levels = unique(grp[ok])), Facet = "", Value = val[ok], stringsAsFactors = FALSE)
  lab <- c(distance = "Distance travelled (mm)", speed = "Mean speed (mm/s)", centre = "Time in centre (%)")[[metric]]
  sm <- droso_ci_summary(d$Value, as.character(d$Group)); cmp <- droso_group_compare(d$Value, d$Group, lab)
  refs <- c(if (metric == "centre") "besson_martin2005" else "martin2004", "lazic2010", "welch", "holm")
  methods_txt <- sprintf("Single flies were video-tracked in an open arena; %s per fly was compared between groups with Welch tests and Holm-adjusted pairwise tests (%s).",
    tolower(lab), if (metric == "centre") "centrophobism/thigmotaxis: Besson & Martin 2005" else "Martin 2004")
  list(data = d, summary = sm, tests = cmp$omnibus, pairwise = cmp$pairwise, y_label = lab, refs = refs, methods_text = methods_txt)
}

plot_droso_openfield <- function(res, spec = NULL) {
  droso_dot_ci_plot(res$data, res$summary, droso_base_spec(spec, box = TRUE), "Open-field locomotion", "Each point = one fly; bar = mean \u00b1 95% CI", res$y_label)
}

# 5. Bang sensitivity (mechanically induced seizures) ---------------------------------------
# Flies are vortexed; the share paralysed and the time to recover (censored at the end of the
# observation) are compared (Ganetzky & Wu 1982; Kuebler & Tanouye 2000).
run_droso_bang <- function(df, alpha = 0.05) {
  if (!is.data.frame(df) || nrow(df) < 4L) stop("Bang-sensitivity table needs at least 4 rows (one per fly).", call. = FALSE)
  c_grp <- droso_pick_col(df, c("Group", "Genotype", "Line"))
  c_t <- droso_pick_col(df, c("Recovery_s", "Recovery_Time_s", "Recovery_Time", "Time_s", "Time"))
  c_ev <- droso_pick_col(df, c("Recovered", "Event", "Status"))
  c_par <- droso_pick_col(df, c("Paralysed", "Paralyzed", "Seizure", "Bang_Sensitive"))
  if (is.null(c_grp) || is.null(c_t)) stop("Bang-sensitivity table needs Group and Recovery_s columns (0 for flies that were not paralysed).", call. = FALSE)
  d <- data.frame(Group = as.character(df[[c_grp]]), time = pmax(0, droso_num(df, c_t)),
                  event = if (is.null(c_ev)) 1L else as.integer(droso_num(df, c_ev)),
                  par = if (is.null(c_par)) as.integer(droso_num(df, c_t) > 0) else as.integer(droso_num(df, c_par)), stringsAsFactors = FALSE)
  d <- d[is.finite(d$time) & d$event %in% c(0L, 1L) & !is.na(d$Group) & d$Group != "", , drop = FALSE]
  lv <- unique(d$Group); d$Group <- factor(d$Group, levels = lv); d$group <- d$Group
  fit <- survival::survfit(survival::Surv(time, event) ~ group, data = d)
  sm <- do.call(rbind, lapply(lv, function(g) { s <- d[d$Group == g, ]; k <- sum(s$par == 1L); n <- nrow(s); w <- droso_wilson(k, n)
    f1 <- survival::survfit(survival::Surv(time, event) ~ 1, data = s); md <- unname(stats::quantile(f1, probs = 0.5)$quantile)
    data.frame(Group = g, n = n, Paralysed = k, Pct_Paralysed = 100 * k / n, Wilson_lo = 100 * w$lo, Wilson_hi = 100 * w$hi,
               Median_Recovery_s = md, Not_Recovered = sum(s$event == 0L), stringsAsFactors = FALSE) }))
  tests <- NULL; pairwise <- NULL
  if (length(lv) >= 2L) {
    lr <- droso_weighted_logrank(d$time, d$event, d$Group, "logrank")
    tab <- table(d$Group, factor(d$par, levels = 0:1))
    fp <- tryCatch(if (length(lv) == 2L) stats::fisher.test(tab)$p.value else stats::fisher.test(tab, simulate.p.value = TRUE, B = 1e4)$p.value, error = function(e) NA_real_)
    tests <- data.frame(Test = c("Recovery time: log-rank (Mantel-Cox)", sprintf("Share paralysed: Fisher's exact test%s", if (length(lv) > 2L) " (Monte Carlo p, 10,000 tables)" else "")),
                        Statistic = c(lr$chisq, NA), df = c(lr$df, NA), p_value = c(lr$p, fp), stringsAsFactors = FALSE)
    if (length(lv) > 2L) { prs <- utils::combn(lv, 2L)
      pv <- apply(prs, 2L, function(g) { s <- d[d$Group %in% g, ]; s$Group <- droplevels(s$Group); droso_weighted_logrank(s$time, s$event, s$Group, "logrank")$p })
      pairwise <- data.frame(Group1 = prs[1L, ], Group2 = prs[2L, ], p_raw = pv, p_adj_Holm = stats::p.adjust(pv, "holm"), stringsAsFactors = FALSE) }
  }
  refs <- c("ganetzky_wu1982", "kuebler_tanouye2000", "kaplan_meier", "mantel", "wilson1927")
  methods_txt <- sprintf("Bang sensitivity was tested by vortexing flies and recording paralysis and the time to recover (Ganetzky & Wu 1982; Kuebler & Tanouye 2000). Flies still paralysed at the end of observation were censored; recovery curves were estimated by Kaplan-Meier and compared with the log-rank test%s, and the share paralysed (Wilson 95%% CI) with Fisher's exact test.",
    if (!is.null(tests)) sprintf(" (p = %s)", format.pval(tests$p_value[1], digits = 3)) else "")
  list(data = d, fit = fit, summary = sm, tests = tests, pairwise = pairwise, refs = refs, methods_text = methods_txt)
}

plot_droso_bang <- function(res, spec = NULL) {
  sp <- droso_base_spec(spec, box = TRUE); lv <- levels(res$data$Group); cols <- group_cols(sp, lv); lw <- sp$line_width %||% 0.75
  km <- km_curves(res$fit, lv); km$group <- factor(km$group, levels = lv); km$rec_pct <- (1 - km$surv) * 100
  p <- ggplot2::ggplot(km, ggplot2::aes(time, rec_pct, colour = group)) + ggplot2::geom_step(linewidth = lw * 1.35) +
    ggplot2::scale_colour_manual(values = cols, name = NULL)
  sub <- if (!is.null(res$tests)) sprintf("Log-rank p = %s", format.pval(res$tests$p_value[1], digits = 3)) else ""
  droso_finalize_plot(p, sp, def_title = "Bang sensitivity: recovery after vortexing", def_sub = sub,
                      def_x = "Time after vortexing (s)", def_y = "Flies recovered (%)")
}

# 6. Rough-eye degeneration score -----------------------------------------------------------
# Ordinal severity scores per fly (e.g. 0 = normal to 4 = severe) compared with Kruskal-Wallis
# and Holm-adjusted Dunn tests; a continuous image score (e.g. Flynotyper, Iyer et al. 2016)
# is handled the same way.
run_droso_eye <- function(df, alpha = 0.05) {
  if (!is.data.frame(df) || nrow(df) < 4L) stop("Eye-score table needs at least 4 rows (one per fly).", call. = FALSE)
  c_grp <- droso_pick_col(df, c("Group", "Genotype", "Line"))
  c_sc <- droso_pick_col(df, c("Eye_Score", "Score", "Severity", "Flynotyper_Score", "Phenotypic_Score"))
  if (is.null(c_grp) || is.null(c_sc)) stop("Eye-score table needs Group and Eye_Score columns.", call. = FALSE)
  v <- droso_num(df, c_sc); grp <- as.character(df[[c_grp]]); ok <- is.finite(v) & !is.na(grp) & grp != ""
  d <- data.frame(Group = factor(grp[ok], levels = unique(grp[ok])), Value = v[ok], stringsAsFactors = FALSE)
  lv <- levels(d$Group)
  sm <- do.call(rbind, lapply(lv, function(g) { x <- d$Value[d$Group == g]; q <- stats::quantile(x, c(.25, .5, .75), names = FALSE)
    data.frame(Group = g, n = length(x), Median = q[2], Q1 = q[1], Q3 = q[3], Mean = mean(x), stringsAsFactors = FALSE) }))
  tests <- NULL; pairwise <- NULL
  if (length(lv) >= 2L) {
    kw <- stats::kruskal.test(Value ~ Group, data = d)
    tests <- data.frame(Test = "Kruskal-Wallis", Statistic = unname(kw$statistic), df = unname(kw$parameter), p_value = kw$p.value, stringsAsFactors = FALSE)
    if (length(lv) > 2L) { dn <- rstatix::dunn_test(d, Value ~ Group, p.adjust.method = "holm")
      pairwise <- data.frame(Group1 = dn$group1, Group2 = dn$group2, z = dn$statistic, p_raw = dn$p, p_adj_Holm = dn$p.adj, stringsAsFactors = FALSE) }
  }
  ordinal <- all(d$Value == round(d$Value)) && length(unique(d$Value)) <= 10
  refs <- c("iyer2016", "kruskal", "dunn", "holm")
  methods_txt <- sprintf("Eye degeneration was scored per fly%s and compared between groups with the Kruskal-Wallis test and Holm-adjusted Dunn tests (rank-based, suitable for ordinal scores; quantitative eye scoring: Iyer et al. 2016). Score blind to genotype where possible.",
    if (ordinal) sprintf(" on an ordinal scale (%s)", paste(range(d$Value), collapse = " to ")) else "")
  list(data = d, summary = sm, tests = tests, pairwise = pairwise, ordinal = ordinal, refs = refs, methods_text = methods_txt)
}

plot_droso_eye <- function(res, spec = NULL) {
  sp <- droso_base_spec(spec, box = TRUE); d <- res$data; lv <- levels(d$Group)
  if (isTRUE(res$ordinal)) {
    tab <- as.data.frame(prop.table(table(Group = d$Group, Score = factor(d$Value)), 1), stringsAsFactors = FALSE)
    sc <- sort(unique(d$Value)); pal <- grDevices::colorRampPalette(c("#F2F2F2", "#8C2D04"))(length(sc))
    p <- ggplot2::ggplot(tab, ggplot2::aes(Group, 100 * Freq, fill = Score)) + ggplot2::geom_col(width = 0.65, colour = "grey30", linewidth = 0.2) +
      ggplot2::scale_fill_manual(values = stats::setNames(pal, as.character(sc)), name = "Score")
    return(droso_finalize_plot(p, sp, def_title = "Eye degeneration score", def_sub = "Share of flies at each severity score",
                               def_x = "Group", def_y = "Flies (%)", discrete_x = TRUE))
  }
  sm <- res$summary; d$Facet <- ""; sm$CI_lo <- sm$Q1; sm$CI_hi <- sm$Q3; sm$Mean <- sm$Median
  droso_dot_ci_plot(d, sm, sp, "Eye degeneration score", "Each point = one fly; bar = median and IQR", "Score")
}
