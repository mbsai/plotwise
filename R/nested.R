# Unit-aware analysis: experimental units and sub-samples ------------------------------------
# Pseudoreplication = treating several measurements from the same experimental unit (cells
# from one animal, wells from one culture, repeated readings of one sample) as if they were
# independent replicates (Hurlbert 1984; Lazic 2010). The experimental unit is the entity that
# was independently assigned to a group (Festing & Altman 2002; Lazic et al. 2018).
#
# Every table carries a `design`:
#   value     "unit"       one value = one independent unit (the usual case)
#             "subsample"  several values come from the same unit
#   unit_name what a unit is, e.g. "animal", "culture", "lot" (used in reports: n = 4 animals)
#   sub_name  what a sub-sample is, e.g. "cell", "well", "reading"
#   declared  TRUE once the user has answered the design questions
#
# Sub-sampled data use the "nested" table type: one row per measurement with Group, Unit and
# Value columns. Analyses then default to one value per unit (the mean of its sub-samples),
# which gives the right n (Lazic 2010; Aarts et al. 2014). A linear mixed model with a random
# intercept per unit (nlme; Pinheiro & Bates 2000) is offered as an alternative. A test on the
# raw sub-samples is possible only with a recorded reason (an "override").

DESIGN_DEFAULT <- list(value = "unit", unit_name = "unit", sub_name = "measurement", declared = FALSE)
NESTED_MIN_UNITS <- 3L     # fewer units than this in a group: descriptive output only

# The table's design, with defaults filled in
table_design <- function(tbl) utils::modifyList(DESIGN_DEFAULT, tbl$design %||% list())

#' Declare what one value is
#'
#' Records the experimental unit: whether each value comes from a different, independently
#' treated unit (`"unit"`) or several values come from the same unit (`"subsample"`). A column
#' table declared as sub-sampled is converted to a nested table (Group, Unit, Value), whose Unit
#' column then has to be filled in. [run_analysis()] refuses to treat declared sub-samples as
#' independent unless a reason is given in `opts$override_reason`.
#'
#' @param tbl A `pw_table`.
#' @param value `"unit"` or `"subsample"`.
#' @param unit_name What one unit is (for example `"mouse"`, `"culture"`).
#' @param sub_name What the repeated values within a unit are (for example `"cell"`, `"well"`).
#' @return The table with its `design` set.
#' @examples
#' tb <- declare_design(example_table("plantgrowth"), "unit", unit_name = "plant")
#' tb$design
#' @export
declare_design <- function(tbl, value = c("unit", "subsample"), unit_name = NULL, sub_name = NULL) {
  value <- match.arg(value)
  d <- table_design(tbl)
  d$value <- value; d$declared <- TRUE
  if (!is.null(unit_name) && nzchar(trimws(unit_name))) d$unit_name <- trimws(unit_name)
  if (!is.null(sub_name) && nzchar(trimws(sub_name))) d$sub_name <- trimws(sub_name)
  if (value == "subsample" && tbl$type == "column") tbl <- column_to_nested(tbl)
  if (value == "unit" && tbl$type == "nested") d$value <- "subsample"   # a nested table is sub-sampled by definition
  tbl$design <- d
  tbl
}

# Nested table -> long data.frame(group, unit, value, .row, .col). Blank rows dropped.
nested_long <- function(tbl) {
  d <- tbl$data
  if (ncol(d) < 3) stop("A nested table needs three columns: Group, Unit and Value.", call. = FALSE)
  g <- trimws(as.character(d[[1]])); u <- trimws(as.character(d[[2]])); v <- suppressWarnings(as.numeric(d[[3]]))
  keep <- !is.na(g) & g != "" & !is.na(u) & u != "" & is.finite(v)
  out <- data.frame(group = factor(g[keep], levels = ord_levels(unique(g[keep]), tbl$level_order)),
                    unit = factor(u[keep], levels = unique(u[keep])), value = v[keep],
                    .row = which(keep), .col = rep(names(d)[3], sum(keep)), check.names = FALSE)
  attr(out, "names_guv") <- names(d)[1:3]
  out
}

# Column table (one column per group) -> nested table. The Unit column is filled from
# `units` if given (a vector as long as the number of rows), otherwise left for the user.
column_to_nested <- function(tbl, units = NULL) {
  d <- tbl$data
  rows <- list()
  for (j in seq_along(d)) {
    v <- suppressWarnings(as.numeric(d[[j]])); ok <- which(is.finite(v))
    if (!length(ok)) next
    rows[[length(rows) + 1]] <- data.frame(Group = names(d)[j], Unit = if (is.null(units)) "" else as.character(units[ok]),
                                           Value = v[ok], stringsAsFactors = FALSE)
  }
  out <- if (length(rows)) do.call(rbind, rows) else data.frame(Group = character(), Unit = character(), Value = numeric())
  list(type = "nested", paired = FALSE, data = out, design = utils::modifyList(table_design(tbl), list(value = "subsample")))
}

#' One value per experimental unit
#'
#' Averages the sub-samples of each unit in a nested table, the default way Plotwise avoids
#' pseudoreplication. The number of sub-samples and their SD are kept for reporting.
#'
#' @param x A nested `pw_table`, or a data frame with columns `group`, `unit` and `value`.
#' @param fun The summary of each unit's values (default [mean()]).
#' @return A data frame with `group`, `unit`, `value`, `n_sub` and `sd_sub`, one row per unit.
#' @examples
#' cells <- data.frame(Genotype = rep(c("WT", "KO"), each = 6),
#'                     Mouse = rep(paste("Mouse", 1:6), each = 2),
#'                     Length = c(51, 48, 55, 47, 50, 52, 41, 44, 40, 45, 43, 39))
#' aggregate_to_units(pw_table(cells, "nested", unit = "mouse", subsample = "cell"))
#' @export
aggregate_to_units <- function(x, fun = mean) {
  l <- if (is.data.frame(x)) x else nested_long(x)
  key <- interaction(l$group, l$unit, drop = TRUE, lex.order = TRUE)
  sp <- split(l$value, key)
  first <- !duplicated(key)
  out <- data.frame(group = l$group[first], unit = l$unit[first],
                    value = vapply(as.character(key[first]), function(k) fun(sp[[k]]), 0),
                    n_sub = vapply(as.character(key[first]), function(k) length(sp[[k]]), 0L),
                    sd_sub = vapply(as.character(key[first]), function(k) if (length(sp[[k]]) > 1) stats::sd(sp[[k]]) else NA_real_, 0),
                    row.names = NULL)
  out[order(out$group, out$unit), , drop = FALSE]
}

# How units relate to groups: "independent" (each unit in one group), "crossed" (each unit in
# every group: paired / repeated measures) or "partial" (some units in several groups).
nested_structure <- function(x) {
  l <- if (is.data.frame(x)) x else nested_long(x)
  per_unit <- tapply(as.character(l$group), l$unit, function(g) length(unique(g)))
  k <- nlevels(droplevels(l$group))
  if (all(per_unit == 1)) "independent" else if (all(per_unit == k)) "crossed" else "partial"
}

# Units per group and sub-samples per group (for reporting: n = 4 animals (37 cells))
nested_counts <- function(tbl) {
  l <- nested_long(tbl); a <- aggregate_to_units(l)
  data.frame(Group = levels(l$group),
             Units = as.integer(table(factor(a$group, levels = levels(l$group)))),
             `Sub-samples` = as.integer(table(l$group)),
             `Sub-samples per unit (range)` = vapply(levels(l$group), function(g) { n <- a$n_sub[a$group == g]
               if (!length(n)) "" else if (min(n) == max(n)) as.character(n[1]) else sprintf("%d\u2013%d", min(n), max(n)) }, ""),
             check.names = FALSE, row.names = NULL)
}

# Unit means as an ordinary Column table. Independent units: one column per group.
# Crossed units: one row per unit (paired = TRUE), keeping only units measured in every group.
units_to_column <- function(tbl) {
  l <- nested_long(tbl); a <- aggregate_to_units(l); st <- nested_structure(l)
  lv <- levels(l$group)
  if (st == "independent") {
    d <- wide_by(a$value, a$group, lv)
    out <- list(type = "column", paired = FALSE, data = d, unit_ids = split(as.character(a$unit), factor(a$group, levels = lv)))
  } else {
    m <- tapply(a$value, list(a$unit, factor(a$group, levels = lv)), mean)
    complete <- stats::complete.cases(m)
    d <- as.data.frame(m[complete, , drop = FALSE], check.names = FALSE); rownames(d) <- NULL
    out <- list(type = "column", paired = TRUE, data = d, unit_ids = rownames(m)[complete],
                dropped_units = rownames(m)[!complete])
  }
  out$structure <- st
  dz <- table_design(tbl)
  out$design <- list(value = "unit", unit_name = dz$unit_name, sub_name = dz$sub_name, declared = TRUE, from_nested = TRUE)
  out
}

# Unpaired tests have a paired / repeated-measures counterpart for units measured in every group
PAIRED_EQUIVALENT <- c(welch_t = "paired_t", student_t = "paired_t", mann_whitney = "wilcoxon_paired",
                       anova = "rm_anova", welch_anova = "rm_anova", anova_dunnett = "rm_anova", kruskal = "friedman")

# "1 cell", "2 cells", "3 wells", "4 colonies"
PLURAL_IRREGULAR <- c(mouse = "mice", person = "people", child = "children", fish = "fish", sheep = "sheep", deer = "deer",
                      leaf = "leaves", calf = "calves", tooth = "teeth", foot = "feet", goose = "geese", louse = "lice", ox = "oxen",
                      series = "series", species = "species", nucleus = "nuclei", larva = "larvae", embryo = "embryos")
plural_word <- function(n, w) if (n == 1) w else if (tolower(w) %in% names(PLURAL_IRREGULAR)) PLURAL_IRREGULAR[[tolower(w)]] else if (grepl(" ", w)) sub("(\\S+)$", plural_word(2, sub(".* ", "", w)), w) else if (grepl("(s|x|ch|sh)$", w)) paste0(w, "es") else if (grepl("[^aeiou]y$", w)) sub("y$", "ies", w) else paste0(w, "s")

# Plain-language n: "4 animals (37 cells)"
n_units_phrase <- function(units, subs, design)
  sprintf("%d %s (%d %s)", units, plural_word(units, design$unit_name), subs, plural_word(subs, design$sub_name))

# Run an analysis on a nested table.
#   opts$level = "unit" (default: tests on unit means), "mixed" (or test = "mixed_model"),
#   or "subsample" (override: the test treats every sub-sample as independent; needs
#   opts$override_reason).
run_nested <- function(tbl, test, opts = list()) {
  alpha <- opts$alpha %||% 0.05
  design <- table_design(tbl)
  l <- nested_long(tbl); a <- aggregate_to_units(l); st <- nested_structure(l)
  counts <- nested_counts(tbl)
  level <- if (identical(test, "mixed_model")) "mixed" else opts$level %||% "unit"
  info <- list(level = level, structure = st, counts = counts, design = design,
               n_units = sum(!duplicated(l$unit)), n_sub = nrow(l))

  # too few units: descriptive only, whatever was asked
  if (min(counts$Units) < NESTED_MIN_UNITS && test != "describe") {
    res <- nested_describe(tbl, alpha)
    res$summary <- c(sprintf("No statistical test: %s %s fewer than %d %s. With so few independent units a p value is not meaningful, so only descriptive results are given.",
                             paste(counts$Group[counts$Units < NESTED_MIN_UNITS], collapse = ", "),
                             if (sum(counts$Units < NESTED_MIN_UNITS) == 1) "has" else "have", NESTED_MIN_UNITS,
                             plural_word(NESTED_MIN_UNITS, design$unit_name)), res$summary)
    res$unit_info <- utils::modifyList(info, list(descriptive_only = TRUE, requested = test))
    return(res)
  }
  if (test == "describe") { res <- nested_describe(tbl, alpha); res$unit_info <- info; return(res) }
  if (level == "mixed") { res <- run_mixed(tbl, alpha, opts); res$unit_info <- info; return(res) }

  if (level == "subsample") {
    reason <- trimws(opts$override_reason %||% "")
    if (!nzchar(reason)) stop("Analysing sub-samples as if they were independent needs a written reason (it is recorded in the result).", call. = FALSE)
    if (st != "independent") stop("The sub-sample override is only available when each unit belongs to one group.", call. = FALSE)
    ct <- list(type = "column", paired = FALSE, data = wide_by(l$value, l$group, levels(l$group)), data_dec = data_decimals(list(data = tbl$data[3])))
    res <- run_analysis(ct, test, opts)
    res$override <- list(reason = reason, level = "subsample", n_values = nrow(l), n_units = info$n_units)
    res$summary <- c(sprintf("Warning: this test treats all %d %s as independent, although they come from %d %s. The p value is likely too small (pseudoreplication). Reason given: \"%s\".",
                             nrow(l), plural_word(nrow(l), design$sub_name), info$n_units, plural_word(info$n_units, design$unit_name), reason), res$summary)
    res$report <- paste(override_report(nrow(l), info$n_units, design, reason), res$report)
    res$extra$tables <- c(res$extra$tables, nested_tables(a, counts, design))
    res$unit_info <- info
    return(res)
  }

  # default: one value per unit
  ct <- units_to_column(tbl)
  ct$data_dec <- data_decimals(list(data = tbl$data[3]))
  routed <- NULL
  if (ct$structure != "independent" && test %in% names(PAIRED_EQUIVALENT)) { routed <- test; test <- PAIRED_EQUIVALENT[[test]] }
  res <- run_analysis(ct, test, opts)
  info$routed_from <- routed
  info$dropped_units <- ct$dropped_units
  info$unit_values <- a
  res$unit_info <- info
  lead <- sprintf("Analysed with one value per %s (the mean of its %ss): %s.", design$unit_name, design$sub_name,
                  paste(sprintf("%s n = %s", counts$Group, mapply(function(u, s) n_units_phrase(u, s, design), counts$Units, counts$`Sub-samples`)), collapse = "; "))
  if (!is.null(routed)) lead <- c(lead, sprintf("The same %ss were measured in every group, so the paired version (%s) was used instead of %s.",
                                               design$unit_name, TESTS[[test]]$label, TESTS[[routed]]$label))
  if (length(ct$dropped_units)) lead <- c(lead, sprintf("%d %s(s) not measured in every group were left out of this paired analysis: %s.",
                                                       length(ct$dropped_units), design$unit_name, paste(utils::head(ct$dropped_units, 6), collapse = ", ")))
  res$summary <- c(lead, res$summary)
  res$report <- paste(res$report, nested_report_n(counts, design, paired = ct$structure != "independent"))
  res$descriptives <- nested_relabel_desc(res$descriptives, counts, design)
  res$extra$tables <- c(res$extra$tables, nested_tables(a, counts, design))
  res
}

# Sentence for the write-up: what n means
nested_report_n <- function(counts, design, paired = FALSE) {
  sprintf("Each value analysed was the mean of the %s from one %s%s (%s).", plural_word(2, design$sub_name), design$unit_name,
          if (paired) sprintf(", and the same %s were measured in every group", plural_word(2, design$unit_name)) else "",
          paste(sprintf("%s: n = %d %s, %d %s", counts$Group, counts$Units, vapply(counts$Units, plural_word, "", design$unit_name),
                        counts$`Sub-samples`, vapply(counts$`Sub-samples`, plural_word, "", design$sub_name)), collapse = "; "))
}

# Descriptive table of unit means: "n" becomes "n (lots)" plus the number of sub-samples
nested_relabel_desc <- function(desc, counts, design) {
  if (is.null(desc) || !all(c("Group", "n") %in% names(desc))) return(desc)
  i <- match(desc$Group, counts$Group)
  desc[[sprintf("%s (total)", tools::toTitleCase(plural_word(2, design$sub_name)))]] <- counts$`Sub-samples`[i]
  names(desc)[names(desc) == "n"] <- sprintf("n (%s)", plural_word(2, design$unit_name))
  desc
}

# Extra result tabs: units per group, and the value of every unit
nested_tables <- function(a, counts, design) {
  um <- data.frame(Group = a$group, Unit = a$unit, Mean = a$value, `Sub-samples` = a$n_sub, `SD within unit` = a$sd_sub, check.names = FALSE)
  names(um)[2] <- tools::toTitleCase(design$unit_name); names(um)[4] <- tools::toTitleCase(plural_word(2, design$sub_name))
  stats::setNames(list(counts, um), c("Units and sub-samples", sprintf("%s means", tools::toTitleCase(design$unit_name))))
}

# The override is always stated in the write-up, before the result
override_report <- function(n_values, n_units, design, reason)
  sprintf("[Caution: this analysis treats all %d %s as independent observations, although they come from %d %s (pseudoreplication; reason given: \"%s\"). The p value and confidence interval are therefore likely too optimistic.]",
          n_values, plural_word(n_values, design$sub_name), n_units, plural_word(n_units, design$unit_name), reason)

# Descriptives for nested data: per group, unit means summarised over units, plus counts
nested_describe <- function(tbl, alpha = 0.05) {
  design <- table_design(tbl)
  a <- aggregate_to_units(tbl); counts <- nested_counts(tbl)
  desc <- do.call(rbind, lapply(levels(a$group), function(g) { x <- a$value[a$group == g]; n <- length(x)
    s <- if (n > 1) stats::sd(x) else NA_real_; se <- s / sqrt(n); tq <- if (n > 1) stats::qt(0.975, n - 1) else NA_real_
    data.frame(Group = g, Units = n, `Sub-samples` = counts$`Sub-samples`[counts$Group == g], `Mean of unit means` = mean(x), `SD between units` = s,
               `CI lower` = mean(x) - tq * se, `CI upper` = mean(x) + tq * se, check.names = FALSE) }))
  s <- sprintf("%s: mean %s (SD between %ss %s), n = %s.", desc$Group, fmt_num(desc$`Mean of unit means`), design$unit_name,
               fmt_num(desc$`SD between units`), mapply(function(u, s) n_units_phrase(u, s, design), desc$Units, desc$`Sub-samples`))
  new_result("describe", descriptives = desc, summary = s,
             report = paste(sprintf("%s: %s \u00b1 %s (mean \u00b1 SD of %s means, n = %s)", desc$Group, fmt_num(desc$`Mean of unit means`),
                                    fmt_num(desc$`SD between units`), design$unit_name, mapply(function(u, s) n_units_phrase(u, s, design), desc$Units, desc$`Sub-samples`)), collapse = "; "))
}

# Linear mixed model: value ~ group with a random intercept per unit (REML, nlme). When the
# same units appear in several groups and have sub-samples, the unit-by-group intercept is
# added (random = ~ 1 | unit/group). Denominator degrees of freedom: nlme's containment method.
mixed_fit <- function(l) {
  st <- nested_structure(l)
  has_sub <- any(table(interaction(l$group, l$unit, drop = TRUE)) > 1)
  rnd <- if (st != "independent" && has_sub) ~ 1 | unit / group else ~ 1 | unit
  dat <- data.frame(value = l$value, group = l$group, unit = l$unit)
  fit <- nlme::lme(value ~ group, random = rnd, data = dat, method = "REML", na.action = stats::na.omit)
  list(fit = fit, random = rnd, structure = st, data = dat)
}

run_mixed <- function(tbl, alpha = 0.05, opts = list()) {
  design <- table_design(tbl)
  l <- nested_long(tbl); counts <- nested_counts(tbl)
  mf <- mixed_fit(l); fit <- mf$fit
  av <- nlme::anova.lme(fit)
  F <- av["group", "F-value"]; df1 <- av["group", "numDF"]; df2 <- av["group", "denDF"]; p <- av["group", "p-value"]
  vc <- nlme::VarCorr(fit)
  sds <- suppressWarnings(as.numeric(vc[, "StdDev"])); nm <- rownames(vc)
  s_unit <- sds[grep("Intercept", nm)[1]]; s_res <- sds[length(sds)]
  icc <- s_unit^2 / (s_unit^2 + s_res^2)
  lv <- levels(l$group)
  tt <- summary(fit)$tTable
  main <- data.frame(Effect = sprintf("Group (random intercept per %s)", design$unit_name), `F` = F, DFn = df1, DFd = df2, `p value` = p, check.names = FALSE)
  posthoc <- NULL
  if (length(lv) == 2) {
    est <- tt[2, "Value"]; se <- tt[2, "Std.Error"]; dfx <- tt[2, "DF"]; tq <- stats::qt(1 - alpha / 2, dfx)
    main$Difference <- est; main$`CI lower` <- est - tq * se; main$`CI upper` <- est + tq * se
    diff_txt <- sprintf("The estimated difference (%s \u2212 %s) is %s (95%% CI %s to %s).", lv[2], lv[1], fmt_num(est), fmt_num(est - tq * se), fmt_num(est + tq * se))
  } else if (identical(opts$posthoc, "none")) {
    diff_txt <- "Global F test only (pairwise comparisons were turned off)."
  } else {
    em <- emmeans::emmeans(fit, "group", mode = "containment")
    pr <- summary(graphics::pairs(em, adjust = "tukey"), infer = c(TRUE, TRUE))
    parts <- strsplit(as.character(pr$contrast), " - ", fixed = TRUE)
    posthoc <- data.frame(group1 = vapply(parts, `[`, "", 1), group2 = vapply(parts, `[`, "", 2), Difference = pr$estimate,
                          `CI lower` = pr$lower.CL, `CI upper` = pr$upper.CL, p_adj = pr$p.value, check.names = FALSE)
    diff_txt <- "Pairwise differences (Tukey-adjusted) are listed below."
  }
  n_txt <- paste(sprintf("%s n = %s", counts$Group, mapply(function(u, s) n_units_phrase(u, s, design), counts$Units, counts$`Sub-samples`)), collapse = "; ")
  s <- c(sprintf("Linear mixed model with a random intercept for each %s, so the %ss of one %s are not counted as independent: %s.", design$unit_name, design$sub_name, design$unit_name, n_txt),
         diff_txt, sig_sentence(p, alpha),
         sprintf("%.0f%% of the variation is between %ss (intraclass correlation %.2f).", 100 * icc, design$unit_name, icc))
  rep <- sprintf("A linear mixed model with %s as a fixed effect and a random intercept per %s (REML; nlme) showed %s effect of %s, F(%d, %d) = %.2f, %s. %s",
                 attr(l, "names_guv")[1] %||% "group", design$unit_name, if (p < alpha) "a significant" else "no significant",
                 attr(l, "names_guv")[1] %||% "group", as.integer(df1), as.integer(df2), F, p_phrase(p),
                 sub("Each value analysed was the mean of the (.*?) from one (.*?) \\(", "All \\1 were used, grouped by \\2 (", nested_report_n(counts, design)))
  new_result("mixed_model", main = main, posthoc = posthoc, p = p, summary = s, report = rep,
             descriptives = nested_describe(tbl, alpha)$descriptives,
             extra = list(icc = icc, sd_unit = s_unit, sd_residual = s_res, random = deparse(mf$random), fit = fit))
}
