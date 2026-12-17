# Two-way ANOVA & Two-way Repeated-Measures / Mixed ANOVA (Grouped table) -----------------

twoway_names <- function(l) {
  nm <- attr(l, "names_ab") %||% c("Factor 1", "Factor 2", "Value")
  list(a = nm[1], b = nm[2], y = nm[3], subj = attr(l, "subj_name") %||% "Subject")
}

# Classify repeated-measures structure from a Grouped table with optional 4th Subject column.
grouped_rm_structure <- function(l) {
  if (is.null(l$subject)) {
    return(list(kind = "independent", between = c("A", "B"), within = character(),
                complete = TRUE, has_dups = FALSE, n_subjects = 0L))
  }
  a_within <- any(tapply(as.character(l$A), l$subject, function(x) length(unique(x))) > 1)
  b_within <- any(tapply(as.character(l$B), l$subject, function(x) length(unique(x))) > 1)
  if (!a_within && !b_within) {
    return(list(kind = "independent", between = c("A", "B"), within = character(),
                complete = TRUE, has_dups = FALSE, n_subjects = nlevels(l$subject)))
  }
  if (a_within && b_within) {
    kind <- "within_both"; between <- character(); within <- c("A", "B")
    expected <- nlevels(l$A) * nlevels(l$B)
  } else {
    kind <- "mixed"; between <- if (a_within) "B" else "A"; within <- if (a_within) "A" else "B"
    expected <- nlevels(l[[within]])
  }
  cc <- table(l$subject, interaction(l$A, l$B, drop = TRUE))
  has_dups <- any(cc > 1)
  complete <- !has_dups && all(rowSums(cc == 1) == expected) && all(rowSums(cc) == expected)
  list(kind = kind, between = between, within = within, complete = complete,
       has_dups = has_dups, n_subjects = nlevels(l$subject))
}

twoway_rm_fit_lme <- function(l, st) {
  rnd <- if (st$has_dups || length(st$within) >= 2) stats::as.formula(sprintf("~ 1 | subject / %s", st$within[1])) else ~ 1 | subject
  fit <- nlme::lme(value ~ A * B, random = rnd, data = l, method = "REML",
                   contrasts = list(A = "contr.sum", B = "contr.sum"), na.action = stats::na.omit)
  list(fit = fit, random = rnd)
}

twoway_rm_checks <- function(tbl) {
  l <- grouped_long(tbl)
  nm <- twoway_names(l)
  st <- grouped_rm_structure(l)
  if (st$kind == "independent") {
    ch <- check_row("Repeated-measures structure", "no repeated factor detected", "bad",
                    "To run two-way repeated-measures / mixed ANOVA, add a 4th Subject column where the same IDs appear across at least two levels of one factor.")
    return(list(checks = ch, normal = TRUE, structure = st))
  }
  cells <- table(l$A, l$B)
  mf <- tryCatch(twoway_rm_fit_lme(l, st), error = function(e) NULL)
  res <- if (!is.null(mf)) as.numeric(stats::residuals(mf$fit)) else stats::residuals(twoway_fit(l))
  rp <- safe_shapiro(res)
  sw_ok <- is.na(rp) || rp > 0.05
  skew_val <- if (length(res) > 2 && stats::sd(res) > 0) abs(moments_shape(res)[["skew"]]) else 0
  clt_ok <- !sw_ok && min(cells) >= LARGE_N_CLT && skew_val <= 2
  normal <- sw_ok || clt_ok
  des_lbl <- if (st$kind == "mixed") sprintf("mixed: %s between subjects, %s within subjects (%d %s)",
                                             nm[[tolower(st$between)]], nm[[tolower(st$within)]], st$n_subjects, plural_word(st$n_subjects, tolower(nm$subj)))
             else sprintf("two-way within subjects (%d %s)", st$n_subjects, plural_word(st$n_subjects, tolower(nm$subj)))
  checks <- rbind(
    check_row("Repeated-measures design", des_lbl,
              if (st$complete && st$n_subjects >= 4) "ok" else "warn",
              if (!st$complete) "Some subjects are missing measurements or have replicate sub-samples: using a REML linear mixed model (Pinheiro & Bates 2000; Luke 2017) so no subject is discarded."
              else if (st$n_subjects < 4) "Very few subjects: degrees of freedom and power are low."
              else "Complete balanced repeated measurements per subject."),
    check_row("Sphericity",
              if (st$complete) "Greenhouse-Geisser correction applied automatically" else "covariance modelled via random intercept (REML)",
              "ok",
              if (st$complete) "Greenhouse-Geisser degrees-of-freedom correction is applied unconditionally without relying on Mauchly's pre-test (Greenhouse & Geisser 1959; Keselman et al. 1980; Maxwell et al. 2018)."
              else "Mixed-effects REML uses all available time points without listwise deletion."),
    check_row("Normality of residuals",
              if (is.na(rp)) "could not test" else sprintf("Shapiro-Wilk p = %s", fmt_p(rp)),
              if (is.na(rp) || clt_ok) "warn" else if (sw_ok) "ok" else "warn",
              if (is.na(rp)) "Too few observations to test residual normality."
              else if (sw_ok) "Model residuals are consistent with a normal distribution."
              else if (clt_ok) "Residual Shapiro-Wilk p <= 0.05, but with n >= 50 per cell and no extreme skew, ANOVA/mixed estimates remain reliable (Lumley et al. 2002)."
              else "Model residuals depart from normality; inspect residuals and consider whether log transformation is scientifically appropriate.")
  )
  list(checks = checks, normal = normal, structure = st, resid_p = rp)
}

run_twoway_rm <- function(tbl, alpha = 0.05, opts = list()) {
  l <- grouped_long(tbl); nm <- twoway_names(l); st <- grouped_rm_structure(l)
  if (st$kind == "independent")
    stop("Two-way repeated-measures / mixed ANOVA needs a 4th Subject/ID column with subjects measured repeatedly across at least one factor.", call. = FALSE)
  do_ph <- !identical(opts$posthoc, "none")
  src <- c(nm$a, nm$b, paste(nm$a, "\u00D7", nm$b, "(interaction)"))
  post <- NULL; post_name <- NULL
  if (st$complete) {
    dat <- data.frame(subject = factor(l$subject), A = factor(l$A), B = factor(l$B), value = l$value)
    at <- if (st$kind == "within_both") rstatix::anova_test(dat, dv = value, wid = subject, within = c(A, B))
          else if (st$between == "A") rstatix::anova_test(dat, dv = value, wid = subject, between = A, within = B)
          else rstatix::anova_test(dat, dv = value, wid = subject, between = B, within = A)
    tab <- rstatix::get_anova_table(at, correction = "GG")
    idx <- c(match("A", tab$Effect), match("B", tab$Effect), which(tab$Effect %in% c("A:B", "B:A"))[1])
    main <- data.frame(Effect = src, DFn = tab$DFn[idx], DFd = tab$DFd[idx],
                       F = tab$F[idx], `p value` = tab$p[idx], "Generalised \u03b7\u00b2" = tab$ges[idx], check.names = FALSE)
    b_paired <- "B" %in% st$within
    if (do_ph) {
      prs <- utils::combn(levels(l$B), 2)
      rows <- list()
      for (av in levels(l$A)) {
        da <- dat[dat$A == av, ]
        for (j in seq_len(ncol(prs))) {
          b1 <- prs[1, j]; b2 <- prs[2, j]
          if (b_paired) {
            d1 <- da[da$B == b1, ]; d2 <- da[da$B == b2, ]
            mrg <- merge(d1[c("subject", "value")], d2[c("subject", "value")], by = "subject")
            tt <- stats::t.test(mrg$value.y, mrg$value.x, paired = TRUE, conf.level = 1 - alpha)
            est <- mean(mrg$value.y - mrg$value.x)
          } else {
            v1 <- da$value[da$B == b1]; v2 <- da$value[da$B == b2]
            tt <- stats::t.test(v2, v1, var.equal = FALSE, conf.level = 1 - alpha)
            est <- mean(v2) - mean(v1)
          }
          rows[[length(rows) + 1]] <- data.frame(Within = av, group1 = b1, group2 = b2,
                                                 `Mean diff` = est, `CI lower` = tt$conf.int[1], `CI upper` = tt$conf.int[2],
                                                 `p (unadjusted)` = tt$p.value, check.names = FALSE)
        }
      }
      post <- do.call(rbind, rows)
      post$p_adj <- stats::p.adjust(post$`p (unadjusted)`, method = "holm")
      post_name <- sprintf("%s compared within each %s (Holm-adjusted %s t tests)", nm$b, nm$a, if (b_paired) "paired" else "Welch")
    }
    engine <- "gg_anova"
    eff <- list(name = "Generalised \u03b7\u00b2 (interaction)", value = main$"Generalised \u03b7\u00b2"[3], size = effect_label(main$"Generalised \u03b7\u00b2"[3], "eta"))
    rnd_str <- "~ 1 | subject"
  } else {
    mf <- twoway_rm_fit_lme(l, st); fit <- mf$fit
    av <- nlme::anova.lme(fit, type = "marginal")
    rows_nm <- c("A", "B", "A:B")
    main <- data.frame(Effect = src, DFn = av[rows_nm, "numDF"], DFd = av[rows_nm, "denDF"],
                       F = av[rows_nm, "F-value"], `p value` = av[rows_nm, "p-value"], check.names = FALSE)
    if (do_ph) {
      emm <- emmeans::emmeans(fit, ~ B | A, mode = "containment")
      pr <- summary(emmeans::contrast(emm, "pairwise"), by = NULL, adjust = "sidak", infer = TRUE)
      pairs_b <- utils::combn(levels(l$B), 2)
      idx_p <- rep(seq_len(ncol(pairs_b)), times = nlevels(l$A))
      post <- data.frame(Within = as.character(pr$A), group1 = pairs_b[1, idx_p], group2 = pairs_b[2, idx_p],
                         `Mean diff` = -pr$estimate, `CI lower` = -pr$upper.CL, `CI upper` = -pr$lower.CL,
                         p_adj = pr$p.value, check.names = FALSE)
      post_name <- sprintf("%s compared within each %s (Sidak-adjusted EMMs)", nm$b, nm$a)
    }
    engine <- "lme_rm"
    eff <- list(name = "Interaction F", value = main$F[3], size = "")
    rnd_str <- paste(deparse(mf$random), collapse = " ")
  }
  if (!is.null(post) && nrow(post)) {
    post$Significant <- ifelse(post$p_adj < alpha, "Yes", "No")
    post$Summary <- p_stars(post$p_adj)
    sig_pairs <- post[post$p_adj < alpha, ]
  } else {
    sig_pairs <- data.frame()
  }
  cells <- do.call(rbind, lapply(split(l, list(l$A, l$B), drop = TRUE), function(d) {
    data.frame(a = d$A[1], b = d$B[1], n = nrow(d), Mean = mean(d$value), SD = stats::sd(d$value), SEM = stats::sd(d$value) / sqrt(nrow(d)))
  }))
  names(cells)[1:2] <- c(nm$a, nm$b); rownames(cells) <- NULL
  p_int <- main$`p value`[3]
  des_w <- if (st$kind == "within_both") "two-way repeated-measures ANOVA (both factors within subjects)"
           else sprintf("mixed two-way ANOVA (%s between subjects, %s within subjects)", nm[[tolower(st$between)]], nm[[tolower(st$within)]])
  meth_note <- if (engine == "gg_anova") "Greenhouse-Geisser sphericity correction applied unconditionally (Maxwell et al. 2018)."
               else "Fitted by REML linear mixed model with a random subject intercept to handle incomplete observations (nlme)."
  eff_line <- function(i, what) sprintf("%s: F(%s, %s) = %.2f, %s.", what, fmt_num(main$DFn[i]), fmt_num(main$DFd[i]), main$F[i], p_phrase(main$`p value`[i]))
  s <- c(
    sprintf("Analysed %d subjects across %s \u00D7 %s as a %s.", st$n_subjects, nm$a, nm$b, des_w),
    meth_note,
    eff_line(3, sprintf("Interaction (%s \u00D7 %s)", nm$a, nm$b)),
    if (p_int < alpha) sprintf("The interaction is significant: the trajectory across %s differs between levels of %s.", nm$b, nm$a)
    else sprintf("No significant interaction between %s and %s.", nm$a, nm$b),
    eff_line(1, sprintf("Main effect of %s", nm$a)),
    eff_line(2, sprintf("Main effect of %s", nm$b)),
    if (!do_ph) "Omnibus main effects and interaction only (simple-effects comparisons were turned off)."
    else if (nrow(sig_pairs)) sprintf("Simple-effects comparisons: %s.", paste(sprintf("%s: %s vs %s (%s)", sig_pairs$Within, sig_pairs$group1, sig_pairs$group2, sig_pairs$Summary), collapse = "; "))
    else sprintf("Simple-effects comparisons of %s within each %s found no significant differences.", nm$b, nm$a)
  )
  rep <- sprintf("A %s (%s) showed %s %s \u00D7 %s interaction, F(%s, %s) = %.2f, %s; main effect of %s: F(%s, %s) = %.2f, %s; main effect of %s: F(%s, %s) = %.2f, %s.",
                 des_w, if (engine == "gg_anova") "Greenhouse-Geisser corrected" else "REML mixed model",
                 if (p_int < alpha) "a significant" else "no significant", nm$a, nm$b,
                 fmt_num(main$DFn[3]), fmt_num(main$DFd[3]), main$F[3], p_phrase(p_int),
                 nm$a, fmt_num(main$DFn[1]), fmt_num(main$DFd[1]), main$F[1], p_phrase(main$`p value`[1]),
                 nm$b, fmt_num(main$DFn[2]), fmt_num(main$DFd[2]), main$F[2], p_phrase(main$`p value`[2]))
  new_result("twoway_rm", main = main, posthoc = post, descriptives = cells, p = min(main$`p value`, na.rm = TRUE),
             summary = s, report = rep, effect = eff,
             extra = list(engine = engine, structure = st, random = rnd_str, posthoc_name = post_name, p_interaction = p_int))
}

twoway_fit <- function(l) {
  stats::lm(value ~ A * B, data = l, contrasts = list(A = "contr.sum", B = "contr.sum"))
}

twoway_checks <- function(tbl) {
  l <- grouped_long(tbl)
  fit <- twoway_fit(l)
  cells <- table(l$A, l$B)
  rp <- safe_shapiro(stats::residuals(fit))
  normal <- is.na(rp) || rp > 0.05
  l$cell <- interaction(l$A, l$B)
  lev <- tryCatch(car::leveneTest(value ~ cell, data = l, center = stats::median),
                  error = function(e) NULL)
  lp <- if (is.null(lev)) NA else lev[["Pr(>F)"]][1]
  res <- stats::residuals(fit)
  skew <- if (length(res) > 2 && stats::sd(res) > 0) mean((res - mean(res))^3) / stats::sd(res)^3 else 0
  pos <- all(l$value > 0)
  c_means <- tapply(l$value, l$cell, mean)
  c_sds <- tapply(l$value, l$cell, stats::sd)
  ok_c <- is.finite(c_means) & is.finite(c_sds)
  mean_sd_pos <- sum(ok_c) >= 4 && stats::sd(c_means[ok_c]) > 0 && stats::sd(c_sds[ok_c]) > 0 &&
    stats::cor(c_means[ok_c], c_sds[ok_c]) > 0.5
  rp_log <- NA_real_; lp_log <- NA_real_; log_helps <- FALSE
  if (pos) {
    l_log <- l; l_log$value <- log10(l_log$value)
    fit_log <- twoway_fit(l_log)
    rp_log <- safe_shapiro(stats::residuals(fit_log))
    lev_log <- tryCatch(car::leveneTest(value ~ cell, data = l_log, center = stats::median), error = function(e) NULL)
    lp_log <- if (is.null(lev_log)) NA_real_ else lev_log[["Pr(>F)"]][1]
    norm_improved <- !is.na(rp) && (is.na(rp_log) || rp_log > rp)
    var_improved <- !is.na(lp) && lp <= 0.05 && (is.na(lp_log) || lp_log > lp)
    log_helps <- (!normal && skew > 0.5 && norm_improved) ||
      (!is.na(lp) && lp <= 0.05 && mean_sd_pos && var_improved && (is.na(rp_log) || rp_log > 0.05 || (!is.na(rp) && rp_log >= rp)))
  }
  checks <- rbind(
    check_row("Design", sprintf("%d \u00d7 %d groups; n per group %d\u2013%d", nlevels(l$A), nlevels(l$B), min(cells), max(cells)),
              if (min(cells) == max(cells)) "ok" else "warn",
              if (min(cells) == max(cells)) "Balanced design (same n in every group): ANOVA is robust."
              else "Unbalanced design: Type III sums of squares (sum-to-zero contrasts) test unweighted cell-mean effects; if the interaction is significant, interpret simple effects within each level rather than main effects (Maxwell et al. 2018; Langsrud 2003)."),
    check_row("Normality of residuals", if (is.na(rp)) "could not test" else sprintf("Shapiro-Wilk p = %s", fmt_p(rp)),
              if (is.na(rp)) "warn" else if (normal) "ok" else "bad",
              if (normal) "Residuals are consistent with a normal distribution."
              else if (log_helps) "Residuals are not normal, and log10 transformation improves them."
              else "Residuals are not normal. There is no simple nonparametric two-way ANOVA; inspect the residuals and consider whether a log transform helps when SDs grow with the mean."),
    check_row("Equal variances (Brown-Forsythe)", if (is.na(lp)) "could not test" else sprintf("p = %s", fmt_p(lp)),
              if (is.na(lp) || lp > 0.05) "ok" else "warn",
              if (is.na(lp) || lp > 0.05) "Spread is similar across groups." else "Spread differs between groups; interpret p values with some caution."))
  list(checks = checks, normal = normal, positive = pos, skew = skew, log_helps = log_helps, rp_log = rp_log, lp_log = lp_log)
}

run_twoway <- function(tbl, test, alpha, opts = list()) {
  l <- grouped_long(tbl)
  nm <- twoway_names(l)
  do_ph <- !identical(opts$posthoc, "none")
  if (test == "twoway_log") {
    if (any(l$value <= 0)) stop("A log transform needs every value to be greater than zero.")
    l$value <- log10(l$value)
  }
  fit <- twoway_fit(l)
  av <- car::Anova(fit, type = 3)
  ss_res <- av["Residuals", "Sum Sq"]; df_res <- av["Residuals", "Df"]
  rows <- c("A", "B", "A:B")
  src <- c(nm$a, nm$b, paste(nm$a, "\u00d7", nm$b, "(interaction)"))
  main <- data.frame(Source = c(src, "Residual"), SS = av[c(rows, "Residuals"), "Sum Sq"],
                     df = av[c(rows, "Residuals"), "Df"],
                     MS = av[c(rows, "Residuals"), "Sum Sq"] / av[c(rows, "Residuals"), "Df"],
                     F = c(av[rows, "F value"], NA), `p value` = c(av[rows, "Pr(>F)"], NA),
                     "Partial \u03b7\u00b2" = c(av[rows, "Sum Sq"] / (av[rows, "Sum Sq"] + ss_res), NA),
                     check.names = FALSE, row.names = NULL)
  p_int <- main$`p value`[3]

  post <- NULL; post_name <- NULL
  if (do_ph) {
    emm <- emmeans::emmeans(fit, ~ B | A)
    pr <- summary(emmeans::contrast(emm, "pairwise"), by = NULL, adjust = "sidak", infer = TRUE)
    pairs_b <- utils::combn(levels(l$B), 2)
    idx <- rep(seq_len(ncol(pairs_b)), times = nlevels(l$A))
    post <- data.frame(Within = as.character(pr$A), group1 = pairs_b[1, idx], group2 = pairs_b[2, idx],
                       `Mean diff` = -pr$estimate, `CI lower` = -pr$upper.CL, `CI upper` = -pr$lower.CL,
                       p_adj = pr$p.value, check.names = FALSE)
    post$Significant <- ifelse(post$p_adj < alpha, "Yes", "No")
    post$Summary <- p_stars(post$p_adj)
    post_name <- sprintf("%s compared within each %s (Sidak)", nm$b, nm$a)
  }

  cells <- do.call(rbind, lapply(split(l, list(l$A, l$B), drop = TRUE), function(d) {
    x <- if (test == "twoway_log") 10^d$value else d$value
    data.frame(a = d$A[1], b = d$B[1], n = nrow(d), Mean = mean(x), SD = stats::sd(x), SEM = stats::sd(x) / sqrt(nrow(d)))
  }))
  names(cells)[1:2] <- c(nm$a, nm$b); rownames(cells) <- NULL

  eff_line <- function(i, what) sprintf("%s: F(%d, %d) = %.2f, %s, partial \u03b7\u00b2 = %.2f (%s).",
                                        what, as.integer(main$df[i]), as.integer(df_res), main$F[i],
                                        p_phrase(main$`p value`[i]), main$"Partial \u03b7\u00b2"[i],
                                        if (main$`p value`[i] < alpha) "significant" else "not significant")
  sig_pairs <- if (!is.null(post)) post[post$p_adj < alpha, ] else data.frame()
  s <- c(eff_line(3, sprintf("Interaction (%s \u00d7 %s)", nm$a, nm$b)),
         if (p_int < alpha) sprintf("The interaction is significant: the effect of %s depends on %s. Focus on the comparisons within each %s rather than on the main effects.", nm$b, nm$a, nm$a)
         else sprintf("No significant interaction: the effect of %s is similar at every level of %s, so each main effect can be read on its own.", nm$b, nm$a),
         eff_line(1, sprintf("Main effect of %s", nm$a)),
         eff_line(2, sprintf("Main effect of %s", nm$b)),
         if (!do_ph) "Omnibus main effects and interaction only (simple-effects comparisons were turned off)."
         else if (nrow(sig_pairs)) sprintf("Comparisons of %s within each %s (Sidak-adjusted) found differences in: %s.", nm$b, nm$a,
                                      paste(sprintf("%s: %s vs %s (%s)", sig_pairs$Within, sig_pairs$group1, sig_pairs$group2,
                                                    sig_pairs$Summary), collapse = "; "))
         else sprintf("Comparisons of %s within each %s found no significant differences.", nm$b, nm$a),
         if (test == "twoway_log") "Analysis used log10-transformed values, so differences correspond to ratios (fold changes) on the original scale." else NULL)
  rep <- sprintf("A two-way ANOVA%s with %s and %s as factors showed %s interaction, F(%d, %d) = %.2f, %s, partial \u03b7\u00b2 = %.2f; main effect of %s: F(%d, %d) = %.2f, %s; main effect of %s: F(%d, %d) = %.2f, %s.",
                 if (test == "twoway_log") " on log-transformed data" else "", nm$a, nm$b,
                 if (p_int < alpha) "a significant" else "no significant",
                 as.integer(main$df[3]), as.integer(df_res), main$F[3], p_phrase(p_int), main$"Partial \u03b7\u00b2"[3],
                 nm$a, as.integer(main$df[1]), as.integer(df_res), main$F[1], p_phrase(main$`p value`[1]),
                 nm$b, as.integer(main$df[2]), as.integer(df_res), main$F[2], p_phrase(main$`p value`[2]))
  new_result(test, main = main, posthoc = post, descriptives = cells, p = min(main$`p value`, na.rm = TRUE),
             summary = s, report = rep,
             extra = list(posthoc_name = post_name, p_interaction = p_int))
}

# Plot -----------------------------------------------------------------------------

# Extract unique finite numbers from factor labels (e.g. "Day 0", "Day 10", "Day 21" -> c(0, 10, 21))
parse_numeric_levels <- function(lv) {
  if (length(lv) < 2L) return(NULL)
  nums <- vapply(as.character(lv), function(s) {
    m <- regmatches(s, gregexpr("[-+]?[0-9]*\\.?[0-9]+", s, perl = TRUE))[[1]]
    if (length(m) != 1L) return(NA_real_)
    suppressWarnings(as.numeric(m[1]))
  }, numeric(1))
  if (any(!is.finite(nums)) || anyDuplicated(nums)) return(NULL)
  unname(nums)
}

plot_grouped <- function(tbl, spec, result) {
  if (identical(spec$graph_type, "grouped_heatmap")) return(plot_grouped_heatmap(tbl, spec))
  if (identical(spec$graph_type, "actogram")) return(plot_actogram(tbl, spec))
  l <- grouped_long(tbl); nm <- twoway_names(l)
  lvB <- levels(l$B); nB <- length(lvB)
  cols <- group_cols(spec, lvB)
  sm <- do.call(rbind, lapply(split(l, list(l$A, l$B), drop = TRUE), function(d) {
    b <- err_bounds(d$value, spec$center, spec$error)
    data.frame(A = d$A[1], B = d$B[1], center = b[["center"]], lo = b[["lo"]], hi = b[["hi"]])
  }))
  dw <- 0.8
  pd <- ggplot2::position_dodge(width = dw)
  gt <- spec$graph_type
  lv_col <- lvB; cols_use <- cols; x_lab <- nm$a; col_lab <- nm$b
  pts <- ggplot2::geom_point(ggplot2::aes(colour = B), size = spec$point_size, alpha = spec$point_alpha, shape = spec$point_shape,
                             stroke = spec$point_stroke %||% 0.6,
                             position = ggplot2::position_jitterdodge(jitter.width = spec$jitter, dodge.width = dw, seed = 1))
  err <- ggplot2::geom_errorbar(data = sm, inherit.aes = FALSE, ggplot2::aes(x = A, ymin = lo, ymax = hi, group = B),
                                position = pd, width = spec$err_width * dw, linewidth = spec$line_width)
  p <- ggplot2::ggplot(l, ggplot2::aes(x = A, y = value, colour = B, fill = B))
  if (gt == "interaction") {
    pd2 <- ggplot2::position_dodge(width = 0.12)
    p <- ggplot2::ggplot(sm, ggplot2::aes(x = A, y = center, colour = B, group = B)) +
      ggplot2::geom_line(linewidth = spec$line_width * 1.3, position = pd2) +
      ggplot2::geom_point(size = spec$point_size * 1.5, shape = spec$point_shape, position = pd2)
    if (spec$error != "none") p <- p + ggplot2::geom_errorbar(ggplot2::aes(ymin = lo, ymax = hi), width = 0.08,
                                                               linewidth = spec$line_width, position = pd2)
  } else if (gt == "rm_spaghetti") {
    st <- grouped_rm_structure(l)
    swap_ab <- st$kind == "mixed" && identical(st$within, "B")
    if (swap_ab) {
      lv_col <- levels(l$A); cols_use <- group_cols(spec, lv_col); x_lab <- nm$b; col_lab <- nm$a
      x_lv <- levels(l$B); sm$.x <- sm$B; l$.x <- l$B; sm$.c <- sm$A; l$.c <- l$A
      l$.traj <- l$subject
    } else {
      x_lv <- levels(l$A); sm$.x <- sm$A; l$.x <- l$A; sm$.c <- sm$B; l$.c <- l$B
      l$.traj <- if (!is.null(l$subject)) interaction(l$subject, l$B) else NULL
    }
    num_x <- if (isTRUE(spec$rm_numeric_x)) parse_numeric_levels(x_lv) else NULL
    if (!is.null(num_x)) {
      sm$.x <- num_x[match(as.character(sm$.x), x_lv)]
      l$.x  <- num_x[match(as.character(l$.x), x_lv)]
      x_span <- max(1e-6, diff(range(num_x)))
      pd2 <- ggplot2::position_dodge(width = x_span * 0.015)
      err_w <- x_span * 0.025
    } else {
      pd2 <- ggplot2::position_dodge(width = 0.12)
      err_w <- 0.08
    }
    p <- ggplot2::ggplot(sm, ggplot2::aes(x = .x, y = center, colour = .c, group = .c))
    band <- isTRUE(spec$rm_band)         # mean line with a shaded error band, no individual lines or markers
    if (band && spec$error != "none") {
      p <- p + ggplot2::geom_ribbon(ggplot2::aes(ymin = lo, ymax = hi, fill = .c, group = .c), alpha = 0.18, colour = NA, show.legend = FALSE) +
        ggplot2::scale_fill_manual(values = cols_use)
    }
    if (band) {
      NULL
    } else if (!is.null(l$subject)) {
      p <- p + ggplot2::geom_line(data = l, ggplot2::aes(x = .x, y = value, colour = .c, group = .traj),
                                  linewidth = spec$line_width * 0.6, alpha = 0.28, inherit.aes = FALSE)
    } else if (spec$show_points) {
      p <- p + ggplot2::geom_point(data = l, ggplot2::aes(x = .x, y = value, colour = .c),
                                   size = spec$point_size * 0.75, alpha = 0.35, inherit.aes = FALSE)
    }
    p <- p + ggplot2::geom_line(linewidth = spec$line_width * 1.5, position = if (band) "identity" else pd2)
    if (!band) p <- p + ggplot2::geom_point(size = spec$point_size * 1.6, shape = spec$point_shape,
                          stroke = spec$point_stroke %||% 0.6, position = pd2)
    if (spec$error != "none" && !band) {
      p <- p + ggplot2::geom_errorbar(ggplot2::aes(ymin = lo, ymax = hi), width = err_w,
                                      linewidth = spec$line_width, position = pd2)
    }
    if (!is.null(num_x) && !(band && length(num_x) > 12L)) {       # a band over many time points: let the axis choose its ticks
      p <- p + ggplot2::scale_x_continuous(breaks = num_x, labels = x_lv)
    }
  } else if (gt == "grouped_bar") {
    p <- p + outlined(ggplot2::geom_col, spec, data = sm, ggplot2::aes(x = A, y = center, fill = B, colour = B), inherit.aes = FALSE,
                               position = pd, width = dw * spec$bar_width / 0.6 * 0.9, linewidth = spec$line_width,
                               alpha = fill_alpha(spec))
    if (spec$error != "none") {
      if (isTRUE(spec$err_upper)) {
        sm_u <- transform(sm, u_lo = ifelse(center >= 0, center, lo), u_hi = ifelse(center >= 0, hi, center),
                          cap = ifelse(center >= 0, hi, lo))
        p <- p +
          ggplot2::geom_linerange(data = sm_u, inherit.aes = FALSE, ggplot2::aes(x = A, ymin = u_lo, ymax = u_hi, group = B),
                                  position = pd, linewidth = spec$line_width) +
          ggplot2::geom_errorbar(data = sm_u, inherit.aes = FALSE, ggplot2::aes(x = A, ymin = cap, ymax = cap, group = B),
                                 position = pd, width = spec$err_width * dw, linewidth = spec$line_width)
      } else {
        p <- p + err
      }
    }
    if (spec$show_points) p <- p + pts
    if (isTRUE(spec$show_values)) {
      sm$lbl <- vapply(sm$center, fmt_num, "", mode = "auto")
      sm$y_lbl <- if (spec$error != "none") sm$hi else sm$center
      rng_v <- diff(range(c(0, l$value, sm$y_lbl), na.rm = TRUE))
      if (!is.finite(rng_v) || rng_v <= 0) rng_v <- abs(sm$center[1]) %||% 1
      sm$y_lbl <- sm$y_lbl + rng_v * 0.035
      flipped <- flip_ok(spec)
      p <- p + ggplot2::geom_text(
        data = sm, ggplot2::aes(x = A, y = y_lbl, label = lbl, group = B),
        inherit.aes = FALSE, position = pd,
        hjust = if (flipped) 0 else 0.5, vjust = if (flipped) 0.5 else 0,
        size = (spec$base_size %||% 14) * 0.22, family = spec$font_family %||% "sans", colour = "#0F172A"
      )
    }
  } else if (gt == "grouped_box") {
    p <- p + outlined(ggplot2::geom_boxplot, spec, position = pd, width = dw * 0.9, linewidth = spec$line_width,
                                   alpha = fill_alpha(spec),
                                   outlier.shape = if (spec$show_points) NA else 19, outlier.fill = NA)
    if (spec$show_points) p <- p + pts
  } else if (gt == "grouped_violin") {
    p <- p + outlined(ggplot2::geom_violin, spec, position = pd, width = dw * 0.92, trim = FALSE,
                      linewidth = spec$line_width, alpha = fill_alpha(spec)) +
      ggplot2::stat_summary(fun = stats::median, geom = "point", shape = 95, size = 5, colour = "black",
                            position = pd, show.legend = FALSE)
    if (spec$show_points) p <- p + pts
  } else {
    if (spec$show_points) p <- p + pts
    if (spec$error != "none") p <- p + err
    p <- p + ggplot2::geom_errorbar(data = sm, inherit.aes = FALSE, ggplot2::aes(x = A, ymin = center, ymax = center, group = B),
                                    position = pd, width = spec$err_width * dw * 2, linewidth = spec$line_width * 1.4, colour = "black")
  }
  p <- p + colour_fill_scales(if (gt %in% c("grouped_bar", "grouped_box", "grouped_violin")) spec else utils::modifyList(spec, list(fill_style = "filled")), lv_col, cols_use, fill = gt %in% c("grouped_bar", "grouped_box", "grouped_violin"))
  if (!gt %in% c("interaction", "rm_spaghetti") && isTRUE(spec$sig_show) && !is.null(result$posthoc$Within)) {
    post <- result$posthoc
    if (isTRUE(spec$sig_custom)) {
      keys <- sig_pair_keys(post)$keys
      post <- post[keys %in% (spec$sig_pairs %||% character()), , drop = FALSE]
    }
    off <- function(b) (match(b, lvB) - (nB + 1) / 2) * dw / nB
    ai <- match(post$Within, levels(l$A))
    ok <- !is.na(ai)
    ytop <- max(c(l$value, sm$hi), na.rm = TRUE)
    if (gt == "grouped_violin") {
      ext <- unlist(lapply(split(l$value, list(l$A, l$B), drop = TRUE), function(x) {
        x <- x[is.finite(x)]
        if (length(x) >= 2 && stats::sd(x) > 0) range(x) + c(-3, 3) * stats::bw.nrd0(x) else range(x)
      }))
      ytop <- max(ytop, ext, na.rm = TRUE)
    }
    p <- draw_brackets(p, ai[ok] + off(post$group1[ok]), ai[ok] + off(post$group2[ok]), post$p_adj[ok],
                       ytop, min(c(l$value, sm$lo, if (gt == "grouped_bar") 0)), spec, inset = 0.02,
                       hide_ns = if (isTRUE(spec$sig_custom)) FALSE else isTRUE(spec$sig_hide_ns))
  }
  p <- p + ggplot2::labs(x = spec$x_title %||% x_lab, y = spec$y_title %||% nm$y, colour = col_lab,
                         fill = if (gt %in% c("interaction", "rm_spaghetti")) NULL else col_lab,
                         caption = if (!gt %in% c("grouped_box", "grouped_violin") && spec$error != "none")
                           (if (spec$center == "median") "Median with interquartile range" else ERROR_LABELS[[spec$error]]))
  y_scale(p, spec, from_zero = gt == "grouped_bar" && isTRUE(spec$y_from_zero))
}
