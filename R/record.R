# Analysis record ----------------------------------------------------------------------------
# Every analysis can be exported as something a reviewer can rerun and a methods section can
# quote (brief: work package 2):
#   * an R script that reproduces the result from the data, with the same package calls the
#     app uses (the data are embedded, so the script runs on its own);
#   * R and package versions;
#   * the rule trail: which advisor rule fired, every assumption check, any override;
#   * a methods paragraph covering the SAMPL items (Lang & Altman 2015): test, sidedness,
#     alpha, software and versions, n per group with the unit defined, effect size with CI,
#     assumption checks and the multiple-comparison method.
# The tests run each script with Rscript and compare its p value and effect size to the app's.

RECORD_PACKAGES <- list(
  welch_anova = "rstatix", kruskal = "rstatix", rm_anova = "rstatix", friedman = "rstatix",
  anova_dunnett = "emmeans",
  twoway_anova = c("car", "emmeans"), twoway_log = c("car", "emmeans"),
  twoway_rm = c("rstatix", "nlme", "emmeans"),
  km_logrank = "survival", km_gehan = "survival", reverse_km = "survival", rmst = "survival",
  roc = "pROC", roc_compare = "pROC",
  volcano = character(), cronbach_alpha = character(),
  bland_altman = character(), icc = character(), cohens_kappa = character(),
  mcnemar = character(), goodness_of_fit = character(), cochran_armitage = character(), diag_2x2 = character(),
  multi_linreg = "car", logistic = c("car", "pROC"),
  multi_cox = c("survival", "car"), poisson_reg = "car",
  negbin_reg = c("MASS", "car"), ordinal_reg = c("MASS", "car"),
  boot_diff = "boot", boot_cor = "boot", mixed_model = c("nlme", "emmeans"))

# One number that summarises the effect, for the reproduction check (NA when there is none)
record_effect <- function(res) {
  if (!is.null(res$effect$value)) return(unname(res$effect$value))
  switch(res$test,
    mixed_model = res$main$Difference %||% res$main$F,
    pearson = , spearman = , kendall = res$main[[switch(res$test, pearson = "r", spearman = "rho", kendall = "tau")]][1],
    linreg = res$main$Slope[1],
    dose_response = res$main$LogEC50[1],
    boot_diff = res$main[[2]][1],
    boot_cor = res$main$r[1],
    volcano = res$main[[res$extra$fc_name]][1],
    twoway_anova = , twoway_log = res$main$F[3],
    km_logrank = , km_gehan = if (!is.null(res$extra$tables$`Hazard ratios (Cox)`)) res$extra$tables$`Hazard ratios (Cox)`$`Hazard ratio`[1] else NA_real_,
    NA_real_)
}

# Data frame -> CSV text that reads back to exactly the same numbers
exact_csv <- function(d) {
  d <- as.data.frame(d, check.names = FALSE)
  txt <- which(!vapply(d, is.numeric, TRUE))          # only text columns are quoted
  cols <- lapply(d, function(v) {                            # a list, not d[[nm]] <- ...: fast with thousands of columns
    if (!is.numeric(v)) return(v)
    s <- format(v, digits = 15, trim = TRUE, scientific = FALSE)
    bad <- function(s) any(is.finite(v) & suppressWarnings(as.numeric(s)) != v, na.rm = TRUE)
    if (bad(s)) s <- formatC(v, digits = 17, format = "g")
    if (bad(s)) s <- sprintf("%a", v)                       # hexadecimal: always exact
    s[is.na(v)] <- "NA"; s })
  d <- structure(cols, names = names(d), class = "data.frame", row.names = .set_row_names(nrow(d)))
  f <- tempfile(fileext = ".csv"); on.exit(unlink(f))                 # a file, not a textConnection: fast for large tables
  utils::write.csv(d, f, row.names = FALSE, quote = if (length(txt)) txt else FALSE, fileEncoding = "UTF-8")
  out <- readChar(f, file.size(f), useBytes = TRUE)                   # byte for byte: keeps \r\n inside text cells
  Encoding(out) <- "UTF-8"; sub("\n$", "", out)
}

# An R raw string literal holding `txt`: r"-(...)-" with enough dashes that the closing
# marker never occurs in the text (notes can contain ")---").
raw_string <- function(txt) {
  n <- 3; while (grepl(paste0(")", strrep("-", n), "\""), txt, fixed = TRUE)) n <- n + 1
  paste0("r\"", strrep("-", n), "(", txt, ")", strrep("-", n), "\"")
}

q <- function(x) paste(deparse(x, width.cutoff = 500L), collapse = "")
fn_src <- function(name) paste0(name, " <- ", paste(deparse(get(name), width.cutoff = 500L), collapse = "\n"))

# The analysis-ready data exported with the record, and how to read it in the script.
record_data <- function(tbl, test, opts = list(), res = NULL) {
  if (tbl$type == "nested") {
    l <- nested_long(tbl)
    return(list(data = data.frame(group = as.character(l$group), unit = as.character(l$unit), value = l$value),
                note = "one row per sub-sample: group, unit and value", levels = levels(l$group)))
  }
  if (test %in% c("dose_response")) {
    pr <- dose_prep(tbl, opts$x_scale %||% "auto")
    return(list(data = data.frame(lx = pr$data$lx, y = pr$data$y, series = as.character(pr$data$series)),
                note = sprintf("one row per point; lx = %s, y = response", if (pr$scale == "conc") "log10(concentration)" else "X as entered (already log)"),
                levels = levels(pr$data$series)))
  }
  switch(TESTS[[test]]$family,
    column = { tb <- tbl; if (test %in% c("paired_t", "wilcoxon_paired", "rm_anova", "friedman", "bland_altman", "icc")) tb$paired <- TRUE
      l <- column_long(tb)
      list(data = data.frame(group = as.character(l$group), value = l$value, subject = l$subject),
           note = "one row per value: group, value and subject (row of the table; used to pair values)", levels = levels(l$group)) },
    xy = { l <- xy_long(tbl); list(data = data.frame(x = l$x, y = l$y, series = as.character(l$series)), note = "one row per XY pair", levels = levels(l$series)) },
    grouped = { l <- grouped_long(tbl)
      dd <- data.frame(A = as.character(l$A), B = as.character(l$B), value = l$value)
      if (!is.null(l$subject)) dd$subject <- as.character(l$subject)
      list(data = dd,
           note = if (is.null(l$subject)) "one row per value: factor A, factor B and value" else "one row per value: factor A, factor B, value and subject",
           levels = list(A = levels(l$A), B = levels(l$B), subject = if (!is.null(l$subject)) levels(l$subject))) },
    contingency = { m <- contingency_matrix(tbl); list(data = cbind(data.frame(group = rownames(m)), as.data.frame(m, check.names = FALSE)),
                                                       note = "counts: one row per group, one column per outcome", levels = rownames(m)) },
    survival = { l <- survival_long(tbl); list(data = data.frame(time = l$time, event = l$event, group = as.character(l$group)),
                                               note = "one row per subject: time, event (1 = event, 0 = censored) and group", levels = levels(l$group)) },
    dataset = {
      if (test == "roc_compare") {
        rc <- roc_compare_prep(tbl, opts)
        d <- data.frame(.y_bin = as.integer(rc$r1$response), x1 = as.numeric(rc$r1$predictor), x2 = as.numeric(rc$r2$predictor), check.names = FALSE)
        names(d)[2:3] <- rc$vars
        list(data = d, note = "one row per subject (complete cases): binary outcome (.y_bin = 1/0) and two biomarker columns", rc = rc)
      } else if (test == "multi_cox") {
        cf <- cox_frame(tbl); d <- cf$data
        for (c in cf$cats) d[[c]] <- as.character(d[[c]])
        list(data = d, note = "one row per subject (complete cases): survival time, 0/1 event and predictors",
             levels = lapply(stats::setNames(cf$cats, cf$cats), function(c) levels(cf$data[[c]])), frame = cf)
      } else if (test == "ordinal_reg") {
        rf <- ordinal_frame(tbl); d <- rf$data
        d[[rf$y]] <- as.character(d[[rf$y]])
        for (c in rf$cats) d[[c]] <- as.character(d[[c]])
        list(data = d, note = "one row per observation (complete cases): ordered outcome and predictors",
             order = rf$order, levels = lapply(stats::setNames(rf$cats, rf$cats), function(c) levels(rf$data[[c]])), frame = rf)
      } else {
        rf <- regression_frame(tbl, if (test == "logistic") "logistic" else "linear")
        d <- tbl$data[c(rf$y, rf$xs)]
        d <- d[stats::complete.cases(d) & Reduce(`&`, lapply(names(d), function(c) trimws(as.character(d[[c]])) != ""), TRUE), , drop = FALSE]
        for (c in names(d)) if (!(c %in% rf$cats) && !(test == "logistic" && c == rf$y)) d[[c]] <- suppressWarnings(as.numeric(d[[c]])) else d[[c]] <- trimws(as.character(d[[c]]))
        list(data = d, note = "one row per observation (complete cases): outcome and predictors",
             levels = lapply(stats::setNames(rf$cats, rf$cats), function(c) levels(rf$data[[c]])),
             event = rf$event, frame = rf)
      }
    },
    multivariable = { s <- multivariable_split(tbl); d <- s$numeric; if (!is.null(s$group)) d <- cbind(group = as.character(s$group), d)
      list(data = d, note = "one row per sample; numeric variables", levels = if (is.null(s$group)) NULL else levels(s$group)) })
}

# R code for the analysis itself (after the data have been read into `d`)
record_code <- function(tbl, test, opts, res, rd) {
  alpha <- opts$alpha %||% 0.05
  lv <- q(rd$levels)
  col_prep <- function(paired) c(
    sprintf("d$group <- factor(d$group, levels = %s)", lv),
    "long <- d",
    if (paired) "g <- lapply(split(long, long$group), function(x) x$value[order(x$subject)])   # pairs matched by subject"
    else "g <- split(long$value, long$group)",
    "a <- g[[1]]; b <- g[[2]]   # comparisons are second group minus first")
  ui <- res$unit_info
  nested_prep <- NULL
  if (tbl$type == "nested" && !identical(ui$level, "mixed") && is.null(res$override)) {
    st <- ui$structure
    nested_prep <- c(
      sprintf("d$group <- factor(d$group, levels = %s)", lv),
      sprintf("# One value per %s: the mean of its %s (avoids pseudoreplication)", table_design(tbl)$unit_name, plural_word(2, table_design(tbl)$sub_name)),
      "u <- aggregate(value ~ group + unit, data = d, FUN = mean)",
      "u <- u[order(u$group, match(u$unit, unique(d$unit))), ]   # groups in order, units in data order",
      if (st == "independent") c("long <- data.frame(group = u$group, value = u$value)", "g <- split(long$value, long$group)")
      else c(sprintf("# the same units are in every group: keep units measured in all %d groups and pair by unit", length(rd$levels)),
             "keep <- names(which(table(u$unit) == nlevels(u$group)))",
             "u <- u[u$unit %in% keep, ]",
             "long <- data.frame(group = u$group, value = u$value, subject = factor(u$unit))",
             "g <- lapply(split(long, long$group), function(x) x$value[order(x$subject)])"),
      "a <- g[[1]]; if (length(g) > 1) b <- g[[2]]")
  }
  if (tbl$type == "nested" && !is.null(res$override))
    nested_prep <- c(sprintf("d$group <- factor(d$group, levels = %s)", lv),
                     sprintf("# OVERRIDE recorded by the user: every %s treated as independent. Reason: %s", table_design(tbl)$sub_name, res$override$reason),
                     "long <- d", "g <- split(long$value, long$group)", "a <- g[[1]]; b <- g[[2]]")
  prep <- function(paired = FALSE) if (!is.null(nested_prep)) nested_prep else col_prep(paired)
  t <- res$test
  switch(t,
    describe = c(prep(), "summary_table <- do.call(rbind, lapply(g, function(x) c(n = length(x), mean = mean(x), sd = sd(x), median = median(x))))",
                 "print(summary_table)", "p <- NA; effect <- NA"),
    one_sample_t = c(prep(), sprintf("mu <- %s", q(opts$mu %||% 0)), "x <- g[[1]]", "tt <- t.test(x, mu = mu)", "print(tt)",
                     "p <- tt$p.value", "effect <- (mean(x) - mu) / sd(x)   # Cohen's d"),
    one_sample_wilcox = c(prep(), sprintf("mu <- %s", q(opts$mu %||% 0)), "x <- g[[1]]", "wt <- suppressWarnings(wilcox.test(x, mu = mu))", "print(wt)",
                          "p <- wt$p.value", "effect <- NA"),
    welch_t = , student_t = c(prep(), sprintf("tt <- t.test(b, a, var.equal = %s)", t == "student_t"), "print(tt)",
                              "sp <- sqrt(((length(a) - 1) * var(a) + (length(b) - 1) * var(b)) / (length(a) + length(b) - 2))",
                              "p <- tt$p.value", "effect <- (mean(b) - mean(a)) / sp   # Cohen's d (pooled SD)"),
    mann_whitney = c(prep(), "wt <- suppressWarnings(wilcox.test(b, a, conf.int = TRUE, exact = NULL))", "print(wt)",
                     "p <- wt$p.value", "effect <- abs(qnorm(p / 2)) / sqrt(length(a) + length(b))   # r = |z| / sqrt(N)"),
    paired_t = c(prep(TRUE), "tt <- t.test(b, a, paired = TRUE)", "print(tt)", "p <- tt$p.value", "effect <- mean(b - a) / sd(b - a)   # Cohen's dz"),
    wilcoxon_paired = c(prep(TRUE), "wt <- suppressWarnings(wilcox.test(b, a, paired = TRUE))", "print(wt)", "p <- wt$p.value",
                        "effect <- abs(qnorm(p / 2)) / sqrt(length(a))   # r = |z| / sqrt(pairs)"),
    anova = {
      ph <- opts$posthoc %||% "tukey"
      c(prep(),
        if (identical(ph, "dunnett")) sprintf("long$group <- stats::relevel(long$group, ref = %s)", q(res$extra$control)),
        "fit <- aov(value ~ group, data = long)", "tab <- summary(fit)[[1]]", "print(tab)",
        if (identical(ph, "tukey")) "print(TukeyHSD(fit))"
        else if (identical(ph, "dunnett")) c("em <- emmeans::emmeans(fit, \"group\")",
                                             "set.seed(1)   # exact Dunnett (multivariate t) integrates numerically; the seed makes it reproducible", sprintf("print(summary(emmeans::contrast(em, method = \"trt.vs.ctrl\", ref = 1), adjust = \"mvt\", infer = c(TRUE, TRUE), level = %s))", q(1 - alpha))),
        "p <- tab$`Pr(>F)`[1]", "effect <- tab$`Sum Sq`[1] / sum(tab$`Sum Sq`)   # eta squared")
    },
    anova_dunnett = c(prep(), sprintf("long$group <- stats::relevel(long$group, ref = %s)", q(res$extra$control)),
                      "fit <- aov(value ~ group, data = long)", "tab <- summary(fit)[[1]]", "print(tab)",
                      if (!identical(opts$posthoc, "none")) c("em <- emmeans::emmeans(fit, \"group\")",
                                                             "set.seed(1)   # exact Dunnett (multivariate t) integrates numerically; the seed makes it reproducible", sprintf("print(summary(emmeans::contrast(em, method = \"trt.vs.ctrl\", ref = 1), adjust = \"mvt\", infer = c(TRUE, TRUE), level = %s))", q(1 - alpha))),
                      "p <- tab$`Pr(>F)`[1]", "effect <- tab$`Sum Sq`[1] / sum(tab$`Sum Sq`)   # eta squared"),
    bland_altman = c(prep(TRUE), "# Plotwise's Bland-Altman computation (identical to the app's code)", fn_src("ba_compute"),
                     sprintf("ba <- ba_compute(a, b, alpha = %s)", q(alpha)),
                     "print(data.frame(Quantity = c('Mean bias', 'Lower LoA', 'Upper LoA', 'SD diff'), Estimate = c(ba$bias, ba$loa_lo, ba$loa_hi, ba$sd)))",
                     "p <- ba$p_bias", "effect <- ba$bias   # mean bias"),
    icc = { mdl <- if ((opts$icc_model %||% "twoway_agree") %in% c("twoway_agree", "twoway_cons", "oneway")) opts$icc_model %||% "twoway_agree" else "twoway_agree"
            unt <- if ((opts$icc_unit %||% "single") %in% c("single", "average")) opts$icc_unit %||% "single" else "single"
            c(prep(TRUE), "mat <- do.call(cbind, g)", "# Plotwise's ICC computation (identical to the app's code)", fn_src("icc_compute"),
              sprintf("ic <- icc_compute(mat, model = %s, unit = %s, alpha = %s)", q(mdl), q(unt), q(alpha)),
              "print(ic)", "p <- ic$p", "effect <- ic$icc") },
    welch_anova = c(prep(), "ow <- oneway.test(value ~ group, data = long, var.equal = FALSE)", "print(ow)",
                    if (!identical(opts$posthoc, "none")) "print(rstatix::games_howell_test(long, value ~ group))", "p <- ow$p.value", "effect <- NA"),
    kruskal = c(prep(), "kt <- kruskal.test(value ~ group, data = long)", "print(kt)",
                if (!identical(opts$posthoc, "none")) "print(rstatix::dunn_test(long, value ~ group, p.adjust.method = \"holm\"))",
                "p <- kt$p.value", "k <- nlevels(long$group); N <- nrow(long)",
                "effect <- max(0, (unname(kt$statistic) - k + 1) / (N - k))   # eta squared [H]"),
    rm_anova = c(prep(TRUE), if (is.null(nested_prep)) "long$subject <- factor(long$subject)",
                 "at <- rstatix::anova_test(long, dv = value, wid = subject, within = group)",
                 "tab <- rstatix::get_anova_table(at, correction = \"GG\")", "print(tab)",
                 if (!identical(opts$posthoc, "none")) "print(rstatix::pairwise_t_test(long, value ~ group, paired = TRUE, p.adjust.method = \"holm\"))",
                 "p <- tab$p[1]", "effect <- tab$ges[1]   # generalised eta squared"),
    friedman = c(prep(TRUE), if (is.null(nested_prep)) "long$subject <- factor(long$subject)",
                 "ft <- friedman.test(value ~ group | subject, data = long)", "print(ft)",
                 "p <- ft$p.value", "effect <- unname(ft$statistic) / (nlevels(long$subject) * (nlevels(long$group) - 1))   # Kendall's W"),
    mixed_model = { r <- res$extra$random
      c(sprintf("d$group <- factor(d$group, levels = %s)", lv), "d$unit <- factor(d$unit, levels = unique(d$unit))",
        sprintf("fit <- nlme::lme(value ~ group, random = %s, data = d, method = \"REML\")", r),
        "print(summary(fit))", "av <- nlme::anova.lme(fit)", "print(av)",
        if (length(rd$levels) > 2 && !identical(opts$posthoc, "none")) "print(summary(pairs(emmeans::emmeans(fit, \"group\", mode = \"containment\"), adjust = \"tukey\"), infer = TRUE))",
        "p <- av[\"group\", \"p-value\"]",
        if (length(rd$levels) == 2) "effect <- unname(nlme::fixef(fit)[2])   # difference (second group - first)" else "effect <- av[\"group\", \"F-value\"]") },
    pearson = , spearman = , kendall = c(sprintf("d$series <- factor(d$series, levels = %s)", lv), "p <- NA; effect <- NA",
      "for (s in levels(d$series)) {", "  x <- d[d$series == s, ]", "  if (nrow(x) < 3) next",
      sprintf("  ct <- suppressWarnings(cor.test(x$x, x$y, method = \"%s\", exact = FALSE))", t), "  cat(s, \":\\n\"); print(ct)",
      "  if (is.na(p)) { p <- ct$p.value; effect <- unname(ct$estimate) }", "}"),
    linreg = c(sprintf("d$series <- factor(d$series, levels = %s)", lv), "p <- NA; effect <- NA",
      "for (s in levels(d$series)) {", "  x <- d[d$series == s, ]", "  if (nrow(x) < 3) next",
      "  fit <- lm(y ~ x, data = x)", "  cat(s, \":\\n\"); print(summary(fit)); print(confint(fit))",
      "  if (is.na(p)) { p <- summary(fit)$coefficients[2, 4]; effect <- unname(coef(fit)[2]) }", "}"),
    chisq = c("m <- as.matrix(d[-1]); rownames(m) <- d$group", "ct <- suppressWarnings(chisq.test(m, correct = FALSE))", "print(ct)",
              "p <- ct$p.value", "effect <- sqrt(unname(ct$statistic) / (sum(m) * (min(dim(m)) - 1)))   # Cramer's V"),
    fisher = c("m <- as.matrix(d[-1]); rownames(m) <- d$group",
               "ft <- tryCatch(fisher.test(m), error = function(e) fisher.test(m, simulate.p.value = TRUE, B = 1e5))", "print(ft)",
               "p <- ft$p.value", "effect <- NA"),
    mcnemar = c("m <- as.matrix(d[-1]); rownames(m) <- d$group",
                "a <- m[1, 1]; b <- m[1, 2]; cc <- m[2, 1]; dd <- m[2, 2]; nd <- b + cc",
                "p <- if (nd == 0 || b == cc) 1 else max(0, min(1, 2 * pbinom(min(b, cc), nd, 0.5) - dbinom(min(b, cc), nd, 0.5)))   # McNemar mid-p",
                "print(suppressWarnings(mcnemar.test(m, correct = FALSE))); cat('McNemar mid-p =', p, '\\n')",
                "effect <- if (nd == 0) 1 else if (b == 0 || cc == 0) (b + 0.5) / (cc + 0.5) else b / cc   # matched odds ratio"),
    goodness_of_fit = c("m <- as.matrix(d[-1]); obs <- as.numeric(m[1, ]); N <- sum(obs)",
      sprintf("probs <- %s", q(res$extra$probs)),
      if (identical(res$extra$kind, "binom")) c(
        sprintf("bt <- binom.test(obs[1], N, p = probs[1], conf.level = %s)", q(1 - alpha)),
        "print(bt)", "p <- bt$p.value", "effect <- obs[1] / N   # observed proportion"
      ) else c(
        "ct_a <- suppressWarnings(chisq.test(obs, p = probs))", "print(ct_a)",
        if (isTRUE(res$extra$simulated)) c("set.seed(2024L)", "ct_s <- suppressWarnings(chisq.test(obs, p = probs, simulate.p.value = TRUE, B = 20000L))", "print(ct_s)", "p <- ct_s$p.value")
        else "p <- ct_a$p.value",
        "effect <- sqrt(unname(ct_a$statistic) / N)   # Cohen's w"
      )),
    cochran_armitage = c("m <- as.matrix(d[-1]); rownames(m) <- d$group",
      "x <- m[, 1]; n <- rowSums(m); sc <- seq_len(nrow(m))",
      "pt <- suppressWarnings(prop.trend.test(x, n, score = sc)); print(pt)",
      "p <- unname(pt$p.value)",
      "dir <- sign(cor(sc, x / n)); if (is.na(dir) || dir == 0) dir <- 1",
      "effect <- dir * sqrt(unname(pt$statistic))   # signed Cochran-Armitage Z"),
    diag_2x2 = c("m <- as.matrix(d[-1]); rownames(m) <- d$group",
      "tp <- m[1, 1]; fp <- m[1, 2]; fn <- m[2, 1]; tn <- m[2, 2]",
      "sens <- tp / (tp + fn); spec <- tn / (fp + tn)",
      "ft <- fisher.test(m); print(ft)",
      "cat(sprintf('Sens = %.1f%%, Spec = %.1f%%, Youden J = %.3f\\n', 100 * sens, 100 * spec, sens + spec - 1))",
      "p <- ft$p.value", "effect <- sens + spec - 1   # Youden's J"),
    cohens_kappa = c("m <- as.matrix(d[-1]); rownames(m) <- d$group",
      "# Plotwise's Cohen's kappa computation (identical to the app's code)", fn_src("kappa_compute"),
      sprintf("kp <- kappa_compute(m, weights = %s, alpha = %s)", q(res$extra$kappa$weights), q(alpha)),
      "print(kp)", "p <- kp$p", "effect <- kp$kappa"),
    twoway_anova = , twoway_log = c(
      sprintf("d$A <- factor(d$A, levels = %s); d$B <- factor(d$B, levels = %s)", q(rd$levels$A), q(rd$levels$B)),
      if (t == "twoway_log") "d$value <- log10(d$value)   # analysed on the log10 scale",
      "fit <- lm(value ~ A * B, data = d, contrasts = list(A = \"contr.sum\", B = \"contr.sum\"))",
      "av <- car::Anova(fit, type = 3)   # Type III sums of squares", "print(av)",
      if (!identical(opts$posthoc, "none")) "print(summary(emmeans::contrast(emmeans::emmeans(fit, ~ B | A), \"pairwise\"), by = NULL, adjust = \"sidak\", infer = TRUE))",
      "p <- min(av[c(\"A\", \"B\", \"A:B\"), \"Pr(>F)\"])   # smallest of the three p values, as reported by Plotwise",
      "effect <- av[\"A:B\", \"F value\"]   # interaction F"),
    twoway_rm = c(
      sprintf("d$A <- factor(d$A, levels = %s); d$B <- factor(d$B, levels = %s); d$subject <- factor(d$subject, levels = %s)",
              q(rd$levels$A), q(rd$levels$B), q(rd$levels$subject)),
      if (identical(res$extra$engine, "gg_anova")) {
        st <- res$extra$structure
        call_line <- if (st$kind == "within_both") "at <- rstatix::anova_test(d, dv = value, wid = subject, within = c(A, B))"
                     else if (st$between == "A") "at <- rstatix::anova_test(d, dv = value, wid = subject, between = A, within = B)"
                     else "at <- rstatix::anova_test(d, dv = value, wid = subject, between = B, within = A)"
        c(call_line,
          "tab <- rstatix::get_anova_table(at, correction = \"GG\")", "print(tab)",
          "idx <- c(match(\"A\", tab$Effect), match(\"B\", tab$Effect), which(tab$Effect %in% c(\"A:B\", \"B:A\"))[1])",
          "p <- min(tab$p[idx], na.rm = TRUE)", "effect <- tab$ges[idx[3]]   # generalised eta squared (interaction)")
      } else {
        c(sprintf("fit <- nlme::lme(value ~ A * B, random = %s, data = d, method = \"REML\", contrasts = list(A = \"contr.sum\", B = \"contr.sum\"), na.action = stats::na.omit)", res$extra$random),
          "av <- nlme::anova.lme(fit, type = \"marginal\")", "print(av)",
          if (!identical(opts$posthoc, "none")) "print(summary(emmeans::contrast(emmeans::emmeans(fit, ~ B | A, mode = \"containment\"), \"pairwise\"), by = NULL, adjust = \"sidak\", infer = TRUE))",
          "p <- min(av[c(\"A\", \"B\", \"A:B\"), \"p-value\"], na.rm = TRUE)", "effect <- av[\"A:B\", \"F-value\"]   # interaction F")
      }),
    km_logrank = , km_gehan = c(sprintf("d$group <- factor(d$group, levels = %s)", lv),
      sprintf("sd <- survival::survdiff(survival::Surv(time, event) ~ group, data = d, rho = %d)   # rho = 0: log-rank; 1: Peto-Peto (Peto-Prentice / Harrington-Fleming rho = 1) weighted log-rank", as.integer(t == "km_gehan")),
      "print(sd)", "print(survival::survfit(survival::Surv(time, event) ~ group, data = d))",
      if (!isFALSE(opts$include_cox)) c("cx <- survival::coxph(survival::Surv(time, event) ~ group, data = d)", "print(summary(cx))", "effect <- unname(exp(coef(cx))[1])   # hazard ratio")
      else "effect <- NA_real_   # Cox hazard ratio turned off",
      "p <- pchisq(sd$chisq, nlevels(d$group) - 1, lower.tail = FALSE)"),
    reverse_km = c("fit <- survival::survfit(survival::Surv(time, 1 - event) ~ 1, data = d)   # reverse Kaplan-Meier", "print(fit)",
                   "p <- NA; effect <- NA"),
    rmst = c(sprintf("d$group <- factor(d$group, levels = %s)", lv),
             fn_src("surv_fit"), fn_src("rmst_compute"),
             sprintf("rc <- rmst_compute(d, tau = %s, alpha = %s)", q(res$extra$tau), q(alpha)),
             "print(rc$table)",
             if (length(rd$levels) < 2) c("p <- NA_real_", "effect <- rc$rmean[1]")
             else if (length(rd$levels) == 2) c(
               "rm <- rc$rmean; se <- rc$se",
               "diff <- rm[2] - rm[1]; se_d <- sqrt(se[1]^2 + se[2]^2)",
               "p <- if (se_d > 0) 2 * pnorm(-abs(diff / se_d)) else 1",
               "effect <- diff   # RMST difference")
             else c(
               "rm <- rc$rmean; se <- rc$se; valid <- se > 0",
               "Q <- if (sum(valid) >= 2) { w <- 1 / se[valid]^2; mu_b <- sum(w * rm[valid]) / sum(w); sum(w * (rm[valid] - mu_b)^2) } else 0",
               "p <- if (sum(valid) >= 2) pchisq(Q, sum(valid) - 1L, lower.tail = FALSE) else 1",
               "effect <- Q   # overall chi-square")),
    roc = c(sprintf("d$group <- factor(d$group, levels = %s)", lv), "g <- split(d$value, d$group)   # first group = negatives, second = positives",
            "r <- pROC::roc(controls = g[[1]], cases = g[[2]], direction = \"auto\", quiet = TRUE)", "print(r)",
            "print(pROC::ci.auc(r, method = \"delong\"))",
            if (!isFALSE(opts$include_cutoff)) "print(pROC::coords(r, \"best\", best.method = \"youden\", ret = c(\"threshold\", \"sensitivity\", \"specificity\"), transpose = FALSE))",
            "p <- suppressWarnings(wilcox.test(g[[2]], g[[1]])$p.value)   # tests AUC = 0.5", "effect <- as.numeric(pROC::auc(r))"),
    roc_compare = { rc <- rd$rc; v1 <- rc$vars[1]; v2 <- rc$vars[2]
      c(sprintf("r1 <- pROC::roc(response = d$.y_bin, predictor = d[[%s]], direction = \"auto\", quiet = TRUE)", q(v1)),
        sprintf("r2 <- pROC::roc(response = d$.y_bin, predictor = d[[%s]], direction = \"auto\", quiet = TRUE)", q(v2)),
        sprintf("dt <- pROC::roc.test(r2, r1, method = \"delong\", paired = TRUE, conf.level = %s)", q(1 - alpha)),
        "print(dt)", "p <- dt$p.value",
        "effect <- as.numeric(pROC::auc(r2)) - as.numeric(pROC::auc(r1))   # AUC difference (second - first)") },
    pca = c("X <- d[vapply(d, is.numeric, TRUE)]", "X <- X[vapply(X, function(v) sd(v) > 0, TRUE)]",
            sprintf("pc <- prcomp(X, center = TRUE, scale. = %s)", isTRUE(opts$scale %||% TRUE)), "print(summary(pc))", "print(pc$rotation)",
            "p <- NA; effect <- summary(pc)$importance[2, 1]   # proportion of variance, PC1"),
    cronbach_alpha = c("X <- d[vapply(d, is.numeric, TRUE)]", "X <- X[vapply(X, function(v) sd(v) > 0, TRUE)]",
                       "# Plotwise's Cronbach's alpha computation (identical to the app's code)", fn_src("cronbach_compute"),
                       sprintf("ca <- cronbach_compute(X, alpha = %s)", q(alpha)),
                       "print(ca$items)", "p <- NA_real_", "effect <- ca$alpha"),
    multi_cox = { rf <- rd$frame
      fml <- paste(sprintf("survival::Surv(`%s`, `%s`)", rf$time, rf$event), "~", paste(sprintf("`%s`", rf$xs), collapse = " + "))
      c(vapply(rf$cats, function(c) sprintf("d[[%s]] <- factor(d[[%s]], levels = %s)   # first level = reference", q(c), q(c), q(rd$levels[[c]])), ""),
        sprintf("fit <- survival::coxph(%s, data = d)", fml),
        "sm <- summary(fit); print(sm)",
        if (length(rf$xs) >= 2) "suppressWarnings(print(car::vif(fit)))",
        "print(tryCatch(survival::cox.zph(fit), error = function(e) NULL))",
        "p <- unname(sm$logtest[\"pvalue\"])",
        "effect <- unname(sm$concordance[\"C\"])   # C-index") },
    ordinal_reg = { rf <- rd$frame
      fml <- paste(sprintf("`%s`", rf$y), "~", paste(sprintf("`%s`", rf$xs), collapse = " + "))
      c(sprintf("d[[%s]] <- ordered(d[[%s]], levels = %s)", q(rf$y), q(rf$y), q(rd$order)),
        vapply(rf$cats, function(c) sprintf("d[[%s]] <- factor(d[[%s]], levels = %s)   # first level = reference", q(c), q(c), q(rd$levels[[c]])), ""),
        sprintf("fit <- MASS::polr(%s, data = d, Hess = TRUE, method = \"logistic\")", fml),
        sprintf("fit0 <- MASS::polr(reformulate(\"1\", response = %s), data = d, Hess = TRUE, method = \"logistic\")", q(sprintf("`%s`", rf$y))),
        "print(summary(fit))",
        if (length(rf$xs) >= 2) "print(car::vif(fit))",
        "lr <- max(0, 2 * (as.numeric(logLik(fit)) - as.numeric(logLik(fit0))))",
        "p <- pchisq(lr, length(coef(fit)), lower.tail = FALSE)",
        "effect <- 1 - as.numeric(logLik(fit)) / as.numeric(logLik(fit0))   # McFadden pseudo-R2") },
    multi_linreg = , logistic = , poisson_reg = , negbin_reg = { rf <- rd$frame
      fml <- paste(sprintf("`%s`", rf$y), "~", paste(sprintf("`%s`", rf$xs), collapse = " + "))
      c(vapply(rf$cats, function(c) sprintf("d[[%s]] <- factor(d[[%s]], levels = %s)   # first level = reference", q(c), q(c), q(rd$levels[[c]])), ""),
        if (t == "logistic") sprintf("d[[%s]] <- as.integer(d[[%s]] == %s)   # 1 = the outcome event", q(rf$y), q(rf$y), q(rd$event)),
        if (t == "multi_linreg") c(sprintf("fit <- lm(%s, data = d)", fml), "print(summary(fit))", sprintf("print(confint(fit, level = %s))", q(1 - alpha)),
                                   if (length(rf$xs) >= 2) "print(car::vif(fit))", "print(car::ncvTest(fit))",
                                   "fs <- summary(fit)$fstatistic", "p <- unname(pf(fs[1], fs[2], fs[3], lower.tail = FALSE))   # overall F test",
                                   "effect <- summary(fit)$r.squared   # R squared")
        else if (t == "logistic") c(sprintf("fit <- glm(%s, data = d, family = binomial())", fml), "print(summary(fit))",
               sprintf("ci <- suppressMessages(confint(fit, level = %s))   # profile-likelihood CIs", q(1 - alpha)),
               "print(exp(cbind(OR = coef(fit), ci)))   # odds ratios", if (length(rf$xs) >= 2) "print(car::vif(fit))",
               "p <- pchisq(fit$null.deviance - fit$deviance, fit$df.null - fit$df.residual, lower.tail = FALSE)   # likelihood-ratio test",
               if (!isFALSE(opts$include_roc)) "effect <- as.numeric(pROC::auc(pROC::roc(fit$y, fitted(fit), quiet = TRUE, direction = \"<\")))   # AUC"
               else "effect <- NA_real_   # model ROC AUC turned off")
        else if (t == "poisson_reg") c(sprintf("fit <- glm(%s, data = d, family = poisson())", fml), "print(summary(fit))",
               sprintf("fit0 <- glm(reformulate(\"1\", response = %s), data = d, family = poisson())", q(sprintf("`%s`", rf$y))),
               if (length(rf$xs) >= 2) "print(car::vif(fit))",
               "p <- pchisq(fit$null.deviance - fit$deviance, fit$df.null - fit$df.residual, lower.tail = FALSE)",
               "effect <- 1 - as.numeric(logLik(fit)) / as.numeric(logLik(fit0))   # McFadden pseudo-R2")
        else c(sprintf("fit <- suppressWarnings(MASS::glm.nb(%s, data = d))", fml), "print(summary(fit))",
               sprintf("fit0 <- suppressWarnings(MASS::glm.nb(reformulate(\"1\", response = %s), data = d))", q(sprintf("`%s`", rf$y))),
               if (length(rf$xs) >= 2) "print(car::vif(fit))",
               "lr <- max(0, 2 * (as.numeric(logLik(fit)) - as.numeric(logLik(fit0))))",
               "p <- pchisq(lr, length(coef(fit)) - 1L, lower.tail = FALSE)",
               "effect <- 1 - as.numeric(logLik(fit)) / as.numeric(logLik(fit0))   # McFadden pseudo-R2")) },
    volcano = { e <- res$extra
      c(sprintf("groups <- %s   # reference group first", q(e$groups)),
        "num <- d[vapply(d, is.numeric, TRUE)]",
        "keep <- d$group %in% groups",
        "X <- as.matrix(num[keep, ]); grp <- factor(d$group[keep], levels = groups)",
        if (e$transform == "log2") "Y <- log2(X)   # fold changes on the log2 scale" else "Y <- X",
        "a <- Y[grp == groups[1], , drop = FALSE]; b <- Y[grp == groups[2], , drop = FALSE]",
        sprintf("fc <- colMeans(b) - colMeans(a)   # %s", e$fc_name),
        "p_raw <- vapply(seq_len(ncol(Y)), function(j) {",
        "  if (sd(Y[, j]) == 0) return(NA_real_)",
        if (e$method == "mann_whitney") "  suppressWarnings(wilcox.test(b[, j], a[, j])$p.value)" else "  t.test(b[, j], a[, j])$p.value   # Welch's t test",
        "}, 0)",
        sprintf("p_adj <- p.adjust(p_raw, \"%s\")", e$adjust),
        sprintf("result <- ifelse(!is.na(p_adj) & p_adj <= %s & abs(fc) >= %s, ifelse(fc > 0, \"Up\", \"Down\"), \"Not significant\")", e$q, e$fc),
        "tab <- data.frame(variable = colnames(Y), fc = fc, p = p_raw, p_adj = p_adj, result = result)",
        "tab <- tab[order(tab$p), ]; print(tab, row.names = FALSE)",
        "p <- min(p_adj, na.rm = TRUE)   # smallest adjusted p", "effect <- tab$fc[1]   # fold change of the top variable") },
    boot_diff = c(prep(isTRUE(tbl$paired) && tbl$type == "column"),
      "# Plotwise's bootstrap functions (identical to the app's code)", sprintf("BOOT_PERMS <- %d", BOOT_PERMS),
      fn_src("boot_stat_fun"), fn_src("boot_summary"), fn_src("perm_p"), fn_src("boot_pair"),
      sprintf("R <- %dL; seed <- %dL; conf <- %s; stat <- %s; paired <- %s", as.integer(opts$boot_R %||% 2000), as.integer(opts$seed %||% 2024),
              q(1 - alpha), q(res$extra$stat %||% "mean"), isTRUE(tbl$paired)),
      "lv <- names(g); k <- length(g)",
      "pairs <- if (k == 2) matrix(lv, nrow = 2) else utils::combn(lv, 2)",
      "res <- lapply(seq_len(ncol(pairs)), function(j) boot_pair(g[[pairs[1, j]]], g[[pairs[2, j]]], paired, stat, R, seed + 100 * j, conf))",
      "pv <- vapply(res, `[[`, 0, \"p\"); padj <- if (k > 2) p.adjust(pv, \"holm\") else pv",
      "print(data.frame(comparison = paste(pairs[2, ], \"-\", pairs[1, ]), estimate = vapply(res, `[[`, 0, \"est\"), lower = vapply(res, `[[`, 0, \"lo\"), upper = vapply(res, `[[`, 0, \"hi\"), p = padj))",
      "p <- if (k == 2) pv[1] else min(padj)", "effect <- res[[1]]$est"),
    boot_cor = c(sprintf("d$series <- factor(d$series, levels = %s)", lv),
      "# Plotwise's bootstrap function (identical to the app's code)", sprintf("BOOT_PERMS <- %d", BOOT_PERMS), fn_src("boot_summary"),
      sprintf("R <- %dL; seed <- %dL; conf <- %s; method <- %s", as.integer(opts$boot_R %||% 2000), as.integer(opts$seed %||% 2024), q(1 - alpha), q(opts$cor_method %||% "pearson")),
      "p <- NA; effect <- NA",
      "for (s in levels(d$series)) {", "  x <- d[d$series == s, c(\"x\", \"y\")]", sprintf("  if (nrow(x) < %d) next", BOOT_MIN_N),
      "  set.seed(seed)",
      "  bt <- boot::boot(x, function(z, i) { zi <- z[i, ]; c(cor(zi$x, zi$y, method = method), coef(lm(y ~ x, data = zi))[2]) }, R = R)",
      "  rs <- boot_summary(bt, 1, conf)", "  set.seed(seed + 1)",
      "  perms <- vapply(seq_len(BOOT_PERMS), function(j) cor(x$x, sample(x$y), method = method), 0)",
      "  ps <- (sum(abs(perms) >= abs(rs$est) - 1e-12) + 1) / (BOOT_PERMS + 1)",
      "  cat(s, \": r =\", rs$est, \" CI\", rs$lo, rs$hi, \" permutation p =\", ps, \"\\n\")",
      "  if (is.na(p)) { p <- ps; effect <- rs$est }", "}"),
    dose_response = c(sprintf("d$series <- factor(d$series, levels = %s)", lv),
      "# Plotwise's four-parameter logistic fit (identical to the app's code)", fn_src("fp4"), fn_src("fit_4pl"),
      sprintf("fix_bottom <- %s; fix_top <- %s", q(opts$fix_bottom %||% NA), q(opts$fix_top %||% NA)),
      "fits <- list()",
      "for (s in levels(d$series)) { x <- d[d$series == s, ]; if (length(unique(x$lx)) < 4) next",
      "  f <- fit_4pl(x$lx, x$y, fix_bottom, fix_top); if (is.null(f)) next; fits[[s]] <- f; cat(s, \":\\n\"); print(summary(f)) }",
      "p <- NA",
      "if (length(fits) >= 2 && is.na(fix_bottom) && is.na(fix_top)) {",
      "  dd <- d[d$series %in% names(fits), ]; dd$s <- as.integer(droplevels(dd$series)); co <- do.call(rbind, lapply(fits, coef))",
      "  g2 <- nls(y ~ bottom[s] + (top[s] - bottom[s]) / (1 + 10^((logec50 - lx) * hill[s])), data = dd,",
      "            start = list(bottom = co[, \"bottom\"], top = co[, \"top\"], hill = co[, \"hill\"], logec50 = mean(co[, \"logec50\"])), control = nls.control(maxiter = 500))",
      "  rss_sep <- sum(vapply(fits, deviance, 0)); df_sep <- sum(vapply(fits, df.residual, 0))",
      "  Fv <- ((deviance(g2) - rss_sep) / (df.residual(g2) - df_sep)) / (rss_sep / df_sep)",
      "  p <- pf(Fv, df.residual(g2) - df_sep, df_sep, lower.tail = FALSE) }",
      "effect <- unname(coef(fits[[1]])[\"logec50\"])   # LogEC50 of the first series"),
    stop("No script template for ", t))
}

# Full analysis record. advice = advise(tbl, goal) at the time of the run (optional).
analysis_record_impl <- function(tbl, test, opts = list(), res, advice = NULL) {
  rd <- record_data(tbl, if (res$test %in% c("describe", "mixed_model") && tbl$type == "nested") "describe" else res$test, opts, res)
  base_pk <- if (res$test == "twoway_rm") { if (identical(res$extra$engine, "gg_anova")) "rstatix" else c("nlme", "emmeans") }
             else if (res$test == "anova" && identical(opts$posthoc, "dunnett")) "emmeans"
             else if (res$test == "logistic" && isFALSE(opts$include_roc)) "car"
             else RECORD_PACKAGES[[res$test]] %||% character()
  pk <- unique(c(base_pk, if (tbl$type == "nested" && res$test != "mixed_model") base_pk,
                 if (is.data.frame(tbl$prep_log) && any(grepl("janitor::", tbl$prep_log$Change))) "janitor"))   # data cleaning
  ver <- data.frame(Software = c("Plotwise", "R", pk), Version = c(pw_version(), paste(R.version$major, R.version$minor, sep = "."),
                    vapply(pk, function(p) tryCatch(as.character(utils::packageVersion(p)), error = function(e) "not installed"), "")), row.names = NULL)
  code <- record_code(tbl, test, opts, res, rd)
  mp <- record_methods_parts(tbl, res, ver, opts)
  script <- c(
    "# Plotwise analysis record: reproducible R script",
    sprintf("# Created %s with Plotwise %s, %s", format(Sys.time(), "%Y-%m-%d %H:%M"), pw_version(), R.version.string),
    sprintf("# Analysis: %s", res$label),
    if (!is.null(pk) && length(pk)) sprintf("# Packages: %s", paste(sprintf("%s %s", ver$Software[-(1:2)], ver$Version[-(1:2)]), collapse = ", ")),
    sprintf("# Data (embedded below; also exported as plotwise_data.csv): %s", rd$note),
    "# Run with: Rscript this_file.R", "",
    sprintf("d <- read.csv(text = %s, check.names = FALSE, stringsAsFactors = FALSE,\n              colClasses = %s)", raw_string(exact_csv(rd$data)),
            q(vapply(rd$data, function(v) if (is.numeric(v)) "numeric" else "character", ""))),
    "", code, "",
    "# The numbers Plotwise reported (for checking):",
    "cat(sprintf(\"p value: %.6g   effect size: %.6g\\n\", p, effect))",
    "cat(sprintf(\"PLOTWISE_P=%a\\nPLOTWISE_EFFECT=%a\\n\", p, effect))   # exact (hexadecimal) values")
  list(script = paste(script, collapse = "\n"), data = rd$data, versions = ver, trail = record_trail(tbl, test, opts, res, advice),
       methods = record_methods(tbl, res, ver, opts, parts = mp), results = record_results(mp), parts = mp, p = res$p, effect = record_effect(res))
}

# Which rules fired, what was checked, what the user changed
record_trail <- function(tbl, test, opts, res, advice = NULL) {
  row <- function(step, detail) data.frame(Step = step, Detail = detail, stringsAsFactors = FALSE)
  d <- table_design(tbl)
  out <- list(row("Table type", sprintf("%s table", TABLE_TYPES[[tbl$type]]$label)),
              row("Experimental design", if (!isTRUE(d$declared) && tbl$type != "nested") "Not declared"
                  else if (tbl$type == "nested" || d$value == "subsample") sprintf("Several %s per %s (nested); unit = %s", plural_word(2, d$sub_name), d$unit_name, d$unit_name)
                  else sprintf("Each value = one independent %s", d$unit_name)))
  pl <- tbl$prep_log
  if (is.data.frame(pl) && nrow(pl))
    out <- c(out, lapply(seq_len(nrow(pl)), function(i) row("Data preparation", sprintf("%s: %s%s", pl$Column[i], pl$Change[i],
                                                                                         if (isTRUE(pl$Cells[i] > 0) && pl$Column[i] != "(table)") sprintf(" (%d cells)", pl$Cells[i]) else ""))))
  if (!is.null(advice)) {
    out <- c(out, list(row("Recommended by the advisor", TESTS[[advice$test]]$label)),
             lapply(advice$reasons, function(r) row("Advisor rule", r)))
    if (!identical(advice$test, res$test) && is.null(res$unit_info$routed_from))
      out <- c(out, list(row("Test chosen by the user", sprintf("%s (instead of the recommendation)", res$label))))
  }
  out <- c(out, list(row("Test run", res$label)))
  ui <- res$unit_info
  if (!is.null(ui)) {
    out <- c(out, list(row("Analysis level", switch(ui$level, unit = sprintf("One value per %s (unit means)", d$unit_name), mixed = "Linear mixed model (random intercept per unit)",
                                                     subsample = "Every sub-sample as independent (override)"))))
    if (!is.null(ui$routed_from)) out <- c(out, list(row("Routing", sprintf("%s replaced by %s because the same units are in every group", TESTS[[ui$routed_from]]$label, res$label))))
    if (isTRUE(ui$descriptive_only)) out <- c(out, list(row("Descriptive only", sprintf("Fewer than %d units in a group: no test", NESTED_MIN_UNITS))))
    if (length(ui$dropped_units)) out <- c(out, list(row("Units left out", paste(ui$dropped_units, collapse = ", "))))
  }
  if (!is.null(res$override)) out <- c(out, list(row("OVERRIDE", sprintf("Sub-samples analysed as independent. Reason given: \"%s\"", res$override$reason))))
  if (!is.null(res$checks) && nrow(res$checks))
    out <- c(out, lapply(seq_len(nrow(res$checks)), function(i) row(sprintf("Check: %s", res$checks$check[i]),
                                                                    sprintf("%s [%s] %s", res$checks$result[i], toupper(res$checks$status[i]), res$checks$detail[i]))))
  out <- c(out, list(row("Significance level", sprintf("alpha = %s, two-sided", opts$alpha %||% 0.05))))
  if (!is.null(opts$posthoc)) out <- c(out, list(row("Follow-up option", sprintf("posthoc = %s", opts$posthoc))))
  if (isFALSE(opts$include_cox)) out <- c(out, list(row("Follow-up option", "Cox hazard ratio turned off")))
  if (isFALSE(opts$include_ratios)) out <- c(out, list(row("Follow-up option", "Odds ratio / RR / RD turned off")))
  if (isFALSE(opts$include_cutoff)) out <- c(out, list(row("Follow-up option", "Youden cut-off turned off")))
  if (isFALSE(opts$include_roc)) out <- c(out, list(row("Follow-up option", "Model ROC AUC turned off")))
  if (!is.null(opts$study_plan)) {
    sp <- tryCatch(check_study_plan(opts$study_plan, tbl, test, opts$alpha %||% 0.05), error = function(e) NULL)
    if (!is.null(sp)) out <- c(out, list(row("Study plan", sprintf("%s [%s] %s", sp$headline, toupper(sp$status), sp$detail))))
  }
  if (!is.null(opts$run_history)) {
    ms <- tryCatch(multiplicity_summary(opts$run_history), error = function(e) NULL)
    if (!is.null(ms) && ms$n_distinct >= 2L) out <- c(out, list(row("Exploratory multiplicity", ms$label)))
  }
  do.call(rbind, out)
}

# Methods text and the numbers that belong in Results, as separate pieces.
# Methods describe what was done (unit, test, sidedness, alpha, adjustment, how assumptions were
# checked, which effect size, software). Observed numbers (n, assumption-check p values,
# estimates and CIs) go to $results, following SAMPL (Lang & Altman 2015).
record_methods_parts <- function(tbl, res, ver, opts = list()) {
  d <- table_design(tbl); alpha <- opts$alpha %||% 0.05
  counts_txt <- NULL
  unit <- if (tbl$type == "nested") {
    cn <- nested_counts(tbl)
    counts_txt <- paste(sprintf("%s: %d %s, %d %s", cn$Group, cn$Units, vapply(cn$Units, plural_word, "", d$unit_name), cn$`Sub-samples`, vapply(cn$`Sub-samples`, plural_word, "", d$sub_name)), collapse = "; ")
    sprintf("The experimental unit was the %s; several %s were measured per %s. %s",
            d$unit_name, plural_word(2, d$sub_name), d$unit_name,
            if (identical(res$unit_info$level, "unit")) sprintf("To avoid pseudoreplication, the %s of each %s were averaged and n refers to %s.", plural_word(2, d$sub_name), d$unit_name, plural_word(2, d$unit_name))
            else if (identical(res$unit_info$level, "mixed")) sprintf("All %s were analysed with a random intercept per %s.", plural_word(2, d$sub_name), d$unit_name)
            else sprintf("[The %s were analysed as independent observations (override; reason: %s).]", plural_word(2, d$sub_name), res$override$reason))
  } else if (isTRUE(d$declared)) {
    if (!is.null(res$descriptives$n)) counts_txt <- paste(sprintf("%s n = %d", res$descriptives$Group %||% res$descriptives[[1]], as.integer(res$descriptives$n)), collapse = "; ")
    sprintf("The experimental unit was the %s; each value came from a different %s.", d$unit_name, d$unit_name)
  } else {
    if (!is.null(res$descriptives$n)) counts_txt <- paste(sprintf("%s n = %d", res$descriptives$Group %||% res$descriptives[[1]], as.integer(res$descriptives$n)), collapse = "; ")
    "[State the experimental unit.]"
  }
  cc <- if (!is.null(res$checks) && nrow(res$checks)) res$checks[!grepl("^Independence|^Sample size", res$checks$check), , drop = FALSE] else NULL
  check_methods <- if (!is.null(cc) && nrow(cc)) vapply(seq_len(nrow(cc)), function(i) {
    m <- regmatches(cc$result[i], regexpr("^[A-Z][A-Za-z'\u2013 -]+?(?= (p|W|\u03c7\u00b2) ?[=<])", cc$result[i], perl = TRUE))
    if (length(m) && !grepl("(", cc$check[i], fixed = TRUE)) sprintf("%s (%s)", tolower_first(cc$check[i]), m) else tolower_first(cc$check[i])
  }, "") else character()
  check_results <- if (!is.null(cc) && nrow(cc)) sprintf("%s: %s", cc$check, cc$result) else character()
  has_ci <- all(c("CI lower", "CI upper") %in% names(res$main))
  est <- NULL
  if (!is.null(res$effect$value)) {
    ci_col <- match("CI lower", names(res$main))
    est_col <- if (!is.na(ci_col) && ci_col > 1) {
      cand <- ci_col - 1L
      if (names(res$main)[cand] %in% c("SE", "SE (for CI)") && cand > 1) cand <- cand - 1L
      if (names(res$main)[cand] %in% c("Subjects", "Respondents", "Pairs (N)", "Model", "Weights") ||
          names(res$main)[1] %in% c("Metric", "Quantity")) NA_integer_ else cand
    } else NA_integer_
    if (!is.na(est_col) && has_ci)
      est <- sprintf("The %s was %s (95%% CI %s to %s).", names(res$main)[est_col], fmt_num(res$main[[est_col]][1]), fmt_num(res$main$`CI lower`[1]), fmt_num(res$main$`CI upper`[1]))
    est <- c(est, sprintf("%s = %s%s.", res$effect$name, fmt_num(res$effect$value), if (nzchar(res$effect$size %||% "")) sprintf(" (%s)", res$effect$size) else ""))
  } else if (!is.null(res$main$Difference) && has_ci)
    est <- sprintf("The estimated difference was %s (95%% CI %s to %s).", fmt_num(res$main$Difference[1]), fmt_num(res$main$`CI lower`[1]), fmt_num(res$main$`CI upper`[1]))
  mc <- res$extra$posthoc_name %||% (if (!is.null(res$posthoc) && nrow(res$posthoc) > 1) "Tukey-adjusted pairwise comparisons" else NULL)
  pk <- if (nrow(ver) > 2) stats::setNames(ver$Version[-(1:2)], ver$Software[-(1:2)]) else character()
  list(test = res$test, label = res$label, descriptive = is.na(res$p), alpha = alpha, unit = unit,
       mc = if (!is.na(res$p)) mc, checks = check_methods, effect = res$effect$name, ci = has_ci || !is.null(est),
       r_version = ver$Version[2], packages = pk,
       counts = counts_txt, check_results = check_results, estimate = est, report = res$report)
}

# Methods paragraph covering the SAMPL items (no observed numbers; see record_results)
record_methods <- function(tbl, res, ver, opts = list(), parts = record_methods_parts(tbl, res, ver, opts)) {
  p <- parts
  sw <- sprintf("Analyses were performed in Plotwise %s (R %s%s).", pw_version(), p$r_version,
                if (length(p$packages)) paste0("; packages ", paste(sprintf("%s %s", names(p$packages), p$packages), collapse = ", ")) else "")
  paste(c(p$unit,
          if (p$descriptive) sprintf("Data were summarised descriptively (%s); no hypothesis test was performed.", p$label)
          else sprintf("Groups were compared with %s; all tests were two-sided with a significance level of %s.", tolower_first(p$label), p$alpha),
          if (!is.null(p$mc)) sprintf("Multiple comparisons: %s.", p$mc),
          if (length(p$checks)) sprintf("Assumptions were checked as follows: %s.", paste(p$checks, collapse = "; ")),
          if (!is.null(p$effect)) sprintf("The effect size is reported as %s%s.", p$effect, if (isTRUE(p$ci)) " with its 95% CI" else ""),
          "Data are presented as mean \u00b1 SD unless stated otherwise.", sw,
          "The analysis can be reproduced with the exported R script and data."), collapse = " ") |> gsub(pattern = "  +", replacement = " ")
}

# The observed numbers that belong in the Results section (n, assumption checks, estimates)
record_results <- function(parts) {
  p <- parts
  paste(c(p$report,
          if (!is.null(p$counts) && !grepl("n = [0-9]", p$report %||% "")) sprintf("Sample sizes: %s.", p$counts),
          p$estimate,
          if (length(p$check_results)) sprintf("Assumption checks: %s.", paste(p$check_results, collapse = "; "))), collapse = " ") |>
    gsub(pattern = "  +", replacement = " ")
}

# One Statistical-analysis paragraph for several analyses run in a session.
# entries: list of record_methods_parts() results, each with $data_key (which table it used).
# Repeated sentences are written once; analyses on the same data are flagged as multiple testing.
combined_methods <- function(entries) {
  entries <- Filter(Negate(is.null), entries)
  if (!length(entries)) return("")
  uniq <- function(x) unique(unlist(x))
  units <- uniq(lapply(entries, `[[`, "unit"))
  tested <- Filter(function(e) !isTRUE(e$descriptive), entries)
  desc <- Filter(function(e) isTRUE(e$descriptive), entries)
  join <- function(x) if (length(x) <= 1) x else paste0(paste(x[-length(x)], collapse = ", "), " and ", x[length(x)])
  analyses <- if (length(tested)) {
    labs <- vapply(tested, function(e) tolower_first(e$label), "")
    sprintf("%s %s.", if (length(labs) == 1) "The analysis was" else "The analyses were", join(unique(labs)))
  }
  alphas <- uniq(lapply(tested, `[[`, "alpha"))
  alpha_txt <- if (length(alphas) == 1) sprintf("All tests were two-sided with a significance level of %s.", alphas)
               else if (length(alphas) > 1) sprintf("All tests were two-sided; significance levels: %s.",
                                                    paste(vapply(tested, function(e) sprintf("%s for %s", e$alpha, tolower_first(e$label)), ""), collapse = "; "))
  mcs <- uniq(lapply(tested, `[[`, "mc"))
  checks <- uniq(lapply(tested, `[[`, "checks"))
  effs <- uniq(lapply(entries, `[[`, "effect"))
  pk <- unlist(lapply(entries, function(e) if (length(e$packages)) sprintf("%s %s", names(e$packages), e$packages)))
  pk <- sort(unique(pk))
  keys <- vapply(tested, function(e) e$data_key %||% "", "")
  same <- table(keys[nzchar(keys)])
  mult <- if (length(same) && max(same) >= 2)
    sprintf("%d analyses were performed on the same data set; they should be read as exploratory unless one was specified in advance, and the number of analyses performed is reported here so readers can judge the risk of chance findings.", max(same))
  paste(c(units, analyses,
          if (length(desc)) sprintf("Descriptive summaries: %s.", join(unique(vapply(desc, function(e) tolower_first(e$label), "")))),
          alpha_txt,
          if (length(mcs)) sprintf("Multiple comparisons were adjusted as follows: %s.", paste(mcs, collapse = "; ")),
          if (length(checks)) sprintf("Assumptions were checked as follows: %s.", paste(checks, collapse = "; ")),
          if (length(effs)) sprintf("Effect sizes are reported as %s, with 95%% CIs where available.", join(effs)),
          mult,
          "Data are presented as mean \u00b1 SD unless stated otherwise.",
          sprintf("Analyses were performed in Plotwise %s (R %s%s).", pw_version(), entries[[1]]$r_version,
                  if (length(pk)) paste0("; packages ", paste(pk, collapse = ", ")) else ""),
          "Each analysis can be reproduced with its exported R script and data."), collapse = " ") |> gsub(pattern = "  +", replacement = " ")
}

# A key identifying which data an analysis used (same table -> same key)
data_key <- function(tbl) {
  d <- tbl$data
  num <- vapply(d, is.numeric, TRUE)
  paste(tbl$type, nrow(d), ncol(d), paste(names(d), collapse = "|"),
        format(sum(vapply(d[num], function(v) sum(v, na.rm = TRUE), 0)), digits = 12), sep = "#")
}

# Lower-case the first letter of an analysis label inside a sentence, except for names and
# acronyms ("Kruskal-Wallis", "Welch's", "ROC" stay as they are).
LOWER_FIRST_WORDS <- c("Descriptive", "One-sample", "Unpaired", "Paired", "One-way", "Repeated-measures", "Intraclass",
                       "Simple", "Chi-square", "Goodness-of-fit", "Bootstrap", "Dose-response", "Two-way", "Median",
                       "Restricted", "Principal", "Linear", "Volcano", "Multiple", "Logistic", "Multivariable",
                       "Negative-binomial", "Ordinal", "Normality", "Equal", "Sample", "Independence", "Proportional",
                       "Residual", "Linearity", "Homogeneity", "Spread", "Outliers", "Collinearity", "Expected", "Parallel")
tolower_first <- function(x) {
  first <- sub("[ (:].*", "", x)
  ifelse(first %in% LOWER_FIRST_WORDS | grepl("^[A-Z][a-z]+$", first) & !first %in% c("Pearson", "Spearman", "Friedman", "Wilcoxon", "Poisson", "Cox", "Fisher", "Kendall", "Welch", "Tukey", "Dunn", "Holm", "Bonferroni", "Shapiro", "Levene", "Brown"),
         paste0(tolower(substr(x, 1, 1)), substring(x, 2)), x)
}

# Plain-text record (methods, rule trail, versions) for download
record_text <- function(rec) {
  paste(c("PLOTWISE ANALYSIS RECORD", strrep("=", 24), "",
          "METHODS (SAMPL items)", strwrap(rec$methods, 90), "",
          if (!is.null(rec$results)) c("RESULTS (observed values; report these in Results, not Methods)", strwrap(rec$results, 90), ""),
          "RULE TRAIL", sprintf("- %s: %s", rec$trail$Step, rec$trail$Detail), "",
          "SOFTWARE", sprintf("- %s %s", rec$versions$Software, rec$versions$Version), "",
          sprintf("RESULT: p = %s; effect = %s", format(rec$p, digits = 6), format(rec$effect, digits = 6)), "",
          "Files: plotwise_analysis.R (reproduces the result; data embedded) and plotwise_data.csv (the analysed data)."), collapse = "\n")
}
