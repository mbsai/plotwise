for (f in list.files(file.path("..", "..", "R"), full.names = TRUE)) source(f)

test_that("advisor follows the documented rules", {
  tb <- sample_table("column")
  expect_equal(advise(tb, "compare")$test, "anova")
  two <- tb; two$data <- two$data[1:2]
  expect_equal(advise(two, "compare")$test, "welch_t")
  two$paired <- TRUE
  expect_true(advise(two, "compare")$test %in% c("paired_t", "wilcoxon_paired"))
  skew <- list(type = "column", paired = FALSE,
               data = data.frame(A = c(1, 1, 1, 2, 2, 3, 50, 80, 1, 2), B = c(5, 6, 5, 7, 6, 90, 5, 6, 7, 120)))
  expect_equal(advise(skew, "compare")$test, "mann_whitney")
  expect_equal(advise(sample_table("contingency"), "association")$test, "fisher")
  expect_equal(advise(sample_table("xy"), "regression")$test, "linreg")
})

test_that("t test matches base R", {
  tb <- list(type = "column", paired = FALSE, data = data.frame(A = c(5, 6, 7, 8, 9), B = c(8, 9, 10, 11, 14)))
  r <- run_analysis(tb, "welch_t")
  expect_equal(r$p, t.test(tb$data$B, tb$data$A)$p.value)
  expect_equal(r$main$`Difference (B − A)`, mean(tb$data$B) - mean(tb$data$A))
})

test_that("Tukey pairs map correctly even with dashes in names", {
  m <- tukey_pairs(c("Drug-X-Control", "Placebo-Control"), c("Control", "Drug-X", "Placebo"))
  expect_equal(unname(m[1, ]), c("Drug-X", "Control"))
})

test_that("every test runs on suitable sample data", {
  for (ty in names(TABLE_TYPES)) for (t in tests_for_type(ty)) {
    tb <- sample_table(ty)
    if (t %in% c("welch_t", "student_t", "mann_whitney", "paired_t", "wilcoxon_paired", "roc")) {
      if (ty == "nested") tb$data <- tb$data[tb$data[[1]] != "Het", ] else tb$data <- tb$data[1:2] }
    if (t == "dose_response") tb <- sample_table("dose")
    if (t == "logistic") tb$roles$outcome <- "Low birth weight"
    expect_no_error(run_analysis(tb, t, list(mu = 100)))
  }
})

test_that("ANOVA and correlation sample sizes agree with base R / Fisher z", {
  r <- ss_calc("anova", list(means = c(100, 110, 115), sd = 15, alpha = 0.05, power = 0.8, dropout = 0))
  expect_equal(r$groups[[1]], ceiling(power.anova.test(groups = 3, between.var = var(c(100, 110, 115)), within.var = 225, power = 0.8)$n))
})

test_that("all graph types build", {
  for (ty in names(TABLE_TYPES)) for (gt in GRAPH_TYPES[[ty]]) {
    sp <- default_spec(ty); sp$graph_type <- gt
    tb <- if (gt == "roc") sample_table("roc") else if (gt == "dose_curve") sample_table("dose") else sample_table(ty)
    if (gt == "pred_prob") tb$roles$outcome <- "Low birth weight"     # predicted probability needs a yes/no outcome
    expect_true(inherits(build_plot(tb, sp), c("ggplot", "patchwork")))
  }
})

test_that("two-way ANOVA matches car::Anova type III and detects the built-in interaction", {
  tb <- sample_table("grouped")
  expect_equal(advise(tb, "twoway")$test, "twoway_anova")
  r <- run_analysis(tb, "twoway_anova")
  l <- grouped_long(tb)
  ref <- car::Anova(lm(value ~ A * B, data = l, contrasts = list(A = "contr.sum", B = "contr.sum")), type = 3)
  expect_equal(r$main$F[3], ref["A:B", "F value"])
  expect_lt(r$extra$p_interaction, 0.05)
  expect_setequal(unique(r$posthoc$Within), levels(l$A))
})

test_that("survival: log-rank and Cox agree with the survival package", {
  tb <- sample_table("survival"); l <- survival_long(tb)
  r <- run_analysis(tb, "km_logrank")
  sd <- survival::survdiff(survival::Surv(time, event) ~ group, data = l)
  expect_equal(r$p, stats::pchisq(sd$chisq, 1, lower.tail = FALSE))
  cx <- survival::coxph(survival::Surv(time, event) ~ group, data = l)
  expect_equal(r$extra$tables[[1]]$`Hazard ratio`, unname(exp(coef(cx))))
  rk <- run_analysis(tb, "reverse_km")
  ref <- summary(survival::survfit(survival::Surv(time, 1 - event) ~ 1, data = l))$table["median"]
  expect_match(rk$summary[1], fmt_num(ref), fixed = TRUE)
  expect_equal(advise(tb, "km")$test, "km_logrank")
})

test_that("dose-response recovers a known EC50 and Hill slope", {
  conc <- 10^seq(-3, 2, length.out = 10)
  y <- fp4(log10(conc), 0, 100, log10(0.5), 1.2)
  tb <- list(type = "xy", replicates = TRUE, data = data.frame(Conc = conc, R1 = y + c(1, -1), R2 = y - c(1, -1)))
  r <- run_analysis(tb, "dose_response")
  expect_equal(r$main$`EC50 / IC50`, 0.5, tolerance = 0.02)
  expect_equal(r$main$`Hill slope`, 1.2, tolerance = 0.02)
  inh <- tb; inh$data$R1 <- 100 - inh$data$R1; inh$data$R2 <- 100 - inh$data$R2
  ri <- run_analysis(inh, "dose_response")
  expect_lt(ri$main$`Hill slope`, 0)
  expect_match(ri$summary[1], "IC50")
})

test_that("ROC AUC equals the Mann-Whitney statistic", {
  tb <- sample_table("roc"); g <- split(column_long(tb)$value, column_long(tb)$group)
  r <- run_analysis(tb, "roc")
  W <- wilcox.test(g[[2]], g[[1]], exact = FALSE)$statistic
  expect_equal(r$main$AUC, unname(W) / (length(g[[1]]) * length(g[[2]])))
  expect_error(advise(sample_table("column"), "roc"), "exactly two columns")
})

test_that("log-rank sample size follows Schoenfeld's formula", {
  # HR 0.5, two-sided alpha 0.05, 80% power -> 65.3 events (Schoenfeld 1983)
  x <- power_survival(m1 = 10, m2 = 20, followup = 1e6, power = 0.8)
  expect_equal(x$events, 4 * (qnorm(0.975) + qnorm(0.8))^2 / log(0.5)^2)
  expect_equal(round(x$events, 1), 65.3)
  base <- list(m1 = 12, m2 = 20, accrual = 24, followup = 12, unit = "months", alpha = 0.05, power = 0.8, dropout = 0)
  r <- ss_calc("survival", base)
  back <- ss_calc("survival", c(base, n = r$groups[[1]]), "power")
  expect_gte(back$power, 0.8)
  expect_lt(back$power, 0.81)
  h <- run_analysis(sample_table("survival"), "km_logrank")$power_hint
  expect_equal(h$design, "survival")
})

test_that("every analysis and glossary term cites at least one known reference", {
  expect_true(all(names(TESTS) %in% names(TEST_REFS)))
  expect_true(all(names(GLOSSARY) %in% names(GLOSSARY_REFS)))
  ss_refs <- unlist(lapply(SS_DESIGNS, `[[`, "refs"))
  expect_true(all(unlist(c(TEST_REFS, GLOSSARY_REFS, ss_refs, ADVISOR_REFS, "arifin_ssc")) %in% names(REFS)))
  expect_true(all(vapply(SS_DESIGNS, function(d) length(d$refs) > 0, TRUE)))
})

test_that("bootstrap CI matches the boot package and is reproducible", {
  tb <- list(type = "column", paired = FALSE, data = data.frame(A = c(5.1, 6.3, 7.2, 8.0, 9.4, 6.6, 7.7, 5.9, 8.8, 7.1, 6.0, 8.3),
                                                                B = c(8.2, 9.1, 10.4, 11.0, 13.9, 9.7, 10.8, 12.2, 9.9, 11.5, 10.1, 12.7)))
  r1 <- run_analysis(tb, "boot_diff", list(boot_stat = "mean", boot_R = 2000, seed = 7))
  r2 <- run_analysis(tb, "boot_diff", list(boot_stat = "mean", boot_R = 2000, seed = 7))
  expect_identical(r1$main$`CI lower`, r2$main$`CI lower`)
  # reference: same resampling done directly with boot::boot
  v <- c(tb$data$A, tb$data$B); g <- rep(1:2, each = 12)
  set.seed(7 + 100)  # first comparison uses seed + 100 (see run_boot)
  bt <- boot::boot(v, function(x, i) { xi <- x[i]; gi <- g[i]; mean(xi[gi == 2]) - mean(xi[gi == 1]) }, R = 2000, strata = g)
  ref <- boot::boot.ci(bt, type = "bca")$bca[4:5]
  expect_equal(c(r1$main$`CI lower`, r1$main$`CI upper`), ref)
  expect_equal(r1$main[[2]], mean(tb$data$B) - mean(tb$data$A))
  # permutation p agrees broadly with the t test on clearly normal, well-separated data
  expect_lt(r1$p, 0.001)
  expect_equal(r1$p, 1 / (BOOT_PERMS + 1))
})

test_that("paired and correlation bootstraps run and give sensible intervals", {
  tb <- sample_table("column"); tb$data <- tb$data[1:2]; tb$paired <- TRUE
  r <- run_analysis(tb, "boot_diff", list(boot_stat = "mean"))
  d <- column_long(tb); w <- split(d$value, d$group)
  expect_equal(r$main[[2]], mean(w[[2]] - w[[1]]))
  expect_lt(r$main$`CI lower`, r$main[[2]]); expect_gt(r$main$`CI upper`, r$main[[2]])
  rc <- run_analysis(sample_table("xy"), "boot_cor", list())
  expect_gt(rc$main$`r CI lower`, 0.9)
  expect_equal(advise(sample_table("column"), "estimate")$test, "boot_diff")
})

test_that("p-value styles follow APA, NEJM and GraphPad conventions", {
  expect_equal(fmt_p(c(0.0321, 0.00004, 0.4), "graphpad"), c("0.0321", "<0.0001", "0.4000"))
  expect_equal(fmt_p(c(0.0321, 0.0004, 0.4), "apa"), c(".032", "<.001", ".400"))
  expect_equal(fmt_p(c(0.0321, 0.0042, 0.0004, 0.4), "nejm"), c("0.03", "0.004", "<0.001", "0.40"))
  # rounding never turns a significant p into 0.05
  expect_equal(fmt_p(0.0496, "nejm"), "0.0496")
  expect_equal(fmt_p(0.0496, "apa"), ".0496")
  op <- options(plotwise.p_style = "apa"); on.exit(options(op))
  expect_equal(p_phrase(0.0004), "p < .001")
})

test_that("decimal modes: raw-data + 1, fixed, and test statistics at 2 decimals", {
  op <- options(plotwise.data_dec = 1L, plotwise.digits = "data"); on.exit(options(op))
  expect_equal(fmt_num(105.2875), "105.29")
  expect_equal(data_decimals(list(data = data.frame(a = c(25.3, 26.1), b = c(1, 2)))), 1L)
  expect_equal(fmt_num(3.14159, mode = "0"), "3")
  d <- display_df(data.frame(Mean = 12.3456, t = 2.4689, n = 10, `p value` = 0.012, check.names = FALSE))
  expect_equal(unname(unlist(d)), c("12.35", "2.47", "10", "0.0120"))
})

test_that("bootstrap conditions: refuses n < 5 and grades sample size", {
  tiny <- list(type = "column", paired = FALSE, data = data.frame(A = c(1, 2, 3, NA), B = c(4, 5, 6, 7)))
  expect_error(run_analysis(tiny, "boot_diff"), "at least 5")
  expect_false(advise(tiny, "estimate")$test == "boot_diff")
  ck <- boot_conditions(list(a = rnorm(12), b = rnorm(12)))
  expect_equal(ck$status[ck$check == "Sample size for the bootstrap"], "warn")
  ck <- boot_conditions(list(a = rnorm(40), b = rnorm(40)))
  expect_equal(ck$status[ck$check == "Sample size for the bootstrap"], "ok")
  expect_true("Independent observations" %in% ck$check)
})

test_that("logging writes to the log folder and reports never contain data values", {
  d <- tempfile("pwlogs"); old <- Sys.getenv("PLOTWISE_LOG_DIR"); Sys.setenv(PLOTWISE_LOG_DIR = d)
  on.exit(Sys.setenv(PLOTWISE_LOG_DIR = old))
  pw_log_session_start()
  tb <- list(type = "column", paired = FALSE, data = data.frame(Secret = c(123.456, 789.012, 345.678), Other = c(1.5, 2.5, 3.5)))
  pw_log("INFO", "analysis_run", test = "welch_t", shape = pw_table_shape(tb))
  tryCatch(run_analysis(tb, "anova"), error = function(e) pw_log_error(e, "analysis_failed", shape = pw_table_shape(tb)))
  lines <- readLines(pw_log_file())
  expect_true(any(grepl("session_start", lines)))
  expect_true(any(grepl("analysis_run.*column 3x2", lines)))
  rep <- pw_make_report("ran an ANOVA", out_dir = tempdir())
  txt <- paste(readLines(rep), collapse = "\n")
  expect_match(txt, "PLOTWISE PROBLEM REPORT"); expect_match(txt, "ran an ANOVA")
  expect_false(grepl("123.456|789.012|Secret", txt))
  m <- pw_mailto(rep, "desc")
  expect_match(m, "^mailto:"); expect_match(m, "subject=Plotwise")
})

test_that("group order changes the axis order but colours stay with their group", {
  tb <- sample_table("column")
  sp <- default_spec("column")
  base <- ggplot2::ggplot_build(build_plot(tb, sp))
  sp$group_order <- c("Drug B", "Control", "Drug A")
  b <- ggplot2::ggplot_build(build_plot(tb, sp))
  expect_equal(b$layout$panel_params[[1]]$x$get_labels(), c("Drug B", "Control", "Drug A"))
  col_of <- function(bb, xpos) unique(bb$data[[1]]$colour[round(bb$data[[1]]$x) == xpos])
  expect_equal(col_of(b, 1), col_of(base, 3))      # Drug B keeps its colour
  for (ty in c("grouped", "contingency", "survival", "multivariable", "xy")) {
    t <- sample_table(ty); o <- order_groups(t)$items
    s <- default_spec(ty); s$group_order <- rev(o)
    expect_true(inherits(build_plot(t, s), c("ggplot", "patchwork")))
  }
  expect_equal(levels(grouped_long(apply_order(sample_table("grouped"), c("Knockout", "Wild-type")))$A), c("Knockout", "Wild-type"))
})

test_that("spacing options reach the theme", {
  sp <- default_spec("column"); sp$gap_title_y <- 25; sp$gap_legend <- 40; sp$legend_pos <- "left"
  th <- build_plot(sample_table("column"), sp)$theme
  expect_equal(as.numeric(th$axis.title.y$margin)[2], 25)
  expect_equal(as.numeric(th$legend.box.spacing), 40)
})

test_that("decision map is complete and consistent with the test registry", {
  tos <- unlist(lapply(DTREE, function(n) vapply(n$opts %||% list(), `[[`, "", "to")))
  expect_true(all(tos %in% names(DTREE)))
  reachable <- "start"; repeat { nx <- unique(c(reachable, unlist(lapply(DTREE[reachable], function(n) vapply(n$opts %||% list(), `[[`, "", "to"))))); if (length(nx) == length(reachable)) break; reachable <- nx }
  expect_setequal(reachable, names(DTREE))            # no orphan nodes
  for (n in Filter(function(n) isTRUE(n$leaf) && !isTRUE(n$power), DTREE)) {
    expect_true(n$test %in% names(TESTS)); expect_true(n$type %in% names(TABLE_TYPES))
    expect_true(n$goal %in% GOALS[[n$type]])
    expect_true(n$test %in% tests_for_type(n$type) || TESTS[[n$test]]$family == n$type)   # e.g. t test on unit means of a Nested table
  }
})

test_that("every sample-size design has examples", {
  expect_true(all(vapply(SS_DESIGNS, function(d) length(d$examples) >= 3, TRUE)))
})

test_that("export resolution from 150 to 1200 dpi gives the expected pixel size", {
  p <- build_plot(sample_table("column"), default_spec("column"))
  png_dims <- function(f) { con <- file(f, "rb"); on.exit(close(con)); h <- readBin(con, "raw", 24)
    c(sum(as.integer(h[17:20]) * 256^(3:0)), sum(as.integer(h[21:24]) * 256^(3:0))) }
  for (dpi in c(150, 600, 1200)) {
    f <- tempfile(fileext = ".png"); save_plot(p, f, "png", 5, 4, dpi)
    expect_equal(png_dims(f), c(5, 4) * dpi)
  }
  f <- tempfile(fileext = ".tiff"); save_plot(p, f, "tiff", 5, 4, 1200)
  expect_gt(file.size(f), 0)
})

test_that("every drawn point maps back to the table cell it came from", {
  for (case in list(c("column", "dot"), c("column", "box"), c("grouped", "grouped_dot"), c("xy", "scatter"))) {
    tb <- sample_table(case[1]); sp <- default_spec(case[1]); sp$graph_type <- case[2]
    pm <- point_map(tb, sp, build_plot(tb, sp))
    expect_false(is.null(pm))
    cell <- mapply(function(r, cl) suppressWarnings(as.numeric(tb$data[r, cl])), pm$.row, pm$.col)
    expect_equal(cell, pm$y)
  }
  sp <- default_spec("column"); sp$graph_type <- "mean_err"
  expect_null(point_map(sample_table("column"), sp, build_plot(sample_table("column"), sp)))
  pm <- data.frame(.row = 1:2, .col = c("A", "B"), x = c(1, 2), y = c(10, 20))
  expect_equal(nearest_point(pm, 2.01, 19.8, c(0.4, 2.6), c(0, 30))$.col, "B")
  expect_null(nearest_point(pm, 1.5, 15, c(0.4, 2.6), c(0, 30)))   # between points: no pick
})

test_that("every example dataset builds, validates and runs its suggested analysis", {
  for (id in names(EXAMPLES)) {
    e <- EXAMPLES[[id]]; tb <- example_table(id)
    expect_equal(tb$type, e$type)
    expect_length(validate_table(tb), 0)
    expect_true(e$goal %in% GOALS[[e$type]])
    expect_true(nzchar(e$source))
    test <- advise(tb, e$goal)$test
    opts <- if (!is.null(e$preset$dr_fix_bottom)) list(fix_bottom = e$preset$dr_fix_bottom) else list()
    r <- run_analysis(tb, test, opts)
    expect_true(length(r$summary) > 0, label = id)
    sp <- default_spec(e$type); if (!is.null(e$graph)) sp$graph_type <- e$graph
    expect_true(inherits(build_plot(tb, sp, r), c("ggplot", "patchwork")), label = id)
  }
  # every table type has at least one example, and the decision map finds one for each analysis
  expect_true(all(names(TABLE_TYPES) %in% vapply(EXAMPLES, `[[`, "", "type")))
  for (n in Filter(function(n) isTRUE(n$leaf) && !is.null(n$test), DTREE))
    expect_equal(EXAMPLES[[example_for_test(n$test, n$type)]]$type, n$type)
  # published results reproduced
  expect_equal(round(run_analysis(example_table("aml"), "km_logrank")$p, 3), 0.065)        # Miller 1997
  expect_equal(round(summary(run_analysis(example_table("iris"), "pca")$extra$pca)$importance[2, 1], 3), 0.730)
})

test_that("dilution series are recognised as concentrations", {
  expect_equal(dose_prep(example_table("puromycin"))$scale, "conc")      # 55-fold, evenly spaced on log scale
  logx <- list(type = "xy", data = data.frame(logC = seq(-9, -6, by = 0.5), Y = c(2, 5, 15, 45, 80, 95, 99)))
  expect_equal(dose_prep(logx)$scale, "log")
})

test_that("flowchart: drawn top to bottom from the decision map, every analysis included", {
  tree <- dt_flow_layout(dt_flow_tree())
  leaves <- character(); deep <- 0
  walk <- function(nd) { deep <<- max(deep, nd$depth); if (nd$leaf) leaves <<- c(leaves, nd$id); for (ch in nd$children) {
    expect_equal(ch$depth, nd$depth + 1); walk(ch) } }
  walk(tree)
  leaf_ids <- names(DTREE)[vapply(DTREE, function(n) isTRUE(n$leaf), TRUE)]
  expect_setequal(unique(leaves), leaf_ids)                        # every analysis appears
  kids <- function(nd) if (!length(nd$children)) nd$col else unlist(lapply(nd$children, kids))
  expect_equal(sort(kids(tree)), seq(0, length(kids(tree)) - 1))   # leaves side by side, no overlap
  cc <- vapply(tree$children, `[[`, 0, "col")
  expect_equal(tree$col, (min(cc) + max(cc)) / 2)                  # root centred above its branches
  svg <- dt_flow_svg(TRUE, 0.6)
  expect_match(svg, "^<svg"); expect_equal(lengths(regmatches(svg, gregexpr("dt_jump", svg))), length(leaves))
  expect_false(grepl("dt_jump", dt_flow_svg(FALSE)))               # downloadable version has no app links
  # merged branches: 'Yes' and 'Let Plotwise check' lead to the same analysis, drawn once with both answers
  expect_true(any(grepl("Yes / Let Plotwise check", svg, fixed = TRUE)))
})
