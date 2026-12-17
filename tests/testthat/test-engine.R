for (f in list.files(file.path("..", "..", "R"), full.names = TRUE)) source(f)

test_that("advisor follows the documented rules", {
  tb <- sample_table("column")
  expect_equal(advise(tb, "compare")$test, "welch_anova")
  two <- tb; two$data <- two$data[1:2]
  expect_equal(advise(two, "compare")$test, "welch_t")
  two$paired <- TRUE
  expect_true(advise(two, "compare")$test %in% c("paired_t", "wilcoxon_paired"))
  skew <- list(type = "column", paired = FALSE,
               data = data.frame(A = c(1, 1, 1, 2, 2, 3, 50, 80, 1, 2), B = c(5, 6, 5, 7, 6, 90, 5, 6, 7, 120)))
  expect_equal(advise(skew, "compare")$test, "mann_whitney")
  expect_equal(advise(sample_table("contingency"), "association")$test, "chisq")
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
    if (t %in% c("welch_t", "student_t", "mann_whitney", "paired_t", "wilcoxon_paired", "roc", "bland_altman")) {
      if (ty == "nested") tb$data <- tb$data[tb$data[[1]] != "Het", ] else tb$data <- tb$data[1:2] }
    if (t == "dose_response") tb <- sample_table("dose")
    if (t == "twoway_rm") tb <- example_table("chick_mixed")
    if (t %in% c("logistic", "roc_compare")) tb$roles$outcome <- "Low birth weight"
    if (t == "multi_cox") tb <- example_table("lung_cox")
    if (t %in% c("poisson_reg", "negbin_reg")) tb <- example_table("quine_count")
    if (t == "ordinal_reg") tb <- example_table("housing_ord")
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
    tb <- if (gt == "roc") sample_table("roc") else if (gt == "dose_curve") sample_table("dose") else if (gt == "actogram") example_table("daily_activity") else sample_table(ty)
    if (gt %in% c("pred_prob", "roc_compare")) tb$roles$outcome <- "Low birth weight"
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

test_that("flowchart: drawn left to right from the decision map, every analysis included", {
  tree <- dt_flow_layout(dt_flow_tree())
  leaves <- character(); deep <- 0
  walk <- function(nd) { deep <<- max(deep, nd$depth); if (nd$leaf) leaves <<- c(leaves, nd$id); for (ch in nd$children) {
    expect_equal(ch$depth, nd$depth + 1); walk(ch) } }
  walk(tree)
  leaf_ids <- names(DTREE)[vapply(DTREE, function(n) isTRUE(n$leaf), TRUE)]
  expect_setequal(unique(leaves), leaf_ids)                        # every analysis appears
  kids <- function(nd) if (!length(nd$children)) nd$row else unlist(lapply(nd$children, kids))
  expect_equal(sort(kids(tree)), seq(0, length(kids(tree)) - 1))   # leaves stacked in rows, no overlap
  cc <- vapply(tree$children, `[[`, 0, "row")
  expect_equal(tree$row, (min(cc) + max(cc)) / 2)                  # root centred beside its branches
  svg <- dt_flow_svg(TRUE, 0.6)
  expect_match(svg, "^<svg"); expect_equal(lengths(regmatches(svg, gregexpr("dt_jump", svg))), length(leaves))
  wh <- as.numeric(regmatches(svg, regexpr("(?<=viewBox=\"0 0 )[0-9.]+ [0-9.]+", svg, perl = TRUE)) |> strsplit(" ") |> unlist())
  expect_gt(wh[2], wh[1])                                          # horizontal tree: taller than wide
  expect_lt(wh[1], 260 * (deep + 1))                               # one column per level, not one per analysis
  expect_false(grepl("dt_jump", dt_flow_svg(FALSE)))               # downloadable version has no app links
  # merged branches: 'Yes' and 'Let Plotwise check' lead to the same analysis, drawn once with both answers
  expect_true(any(grepl("Yes / Let Plotwise check", svg, fixed = TRUE)))
  # one branch only: starts at the chosen answer and keeps the full path for the click-through
  br <- dt_flow_branches(); expect_equal(unname(br[1]), "start"); expect_true(all(br[-1] %in% names(DTREE)))
  sub <- dt_flow_svg(TRUE, 1, "cmp_what")
  expect_lt(lengths(regmatches(sub, gregexpr("dt_jump", sub))), length(leaves))
  expect_match(sub, "start|cmp_what|", fixed = TRUE)
  expect_equal(dt_flow_svg(FALSE, 1, "not-a-node"), dt_flow_svg(FALSE, 1))
})

test_that("graph options: axis text, bracket position, SuperPlot, volcano, heatmaps and forest plot", {
  tb <- sample_table("column"); r <- run_analysis(tb, "anova")
  th <- axis_text_theme(list(base_size = 10, axis_text_scale = 1.5, axis_title_scale = 2, bold_axis_text = TRUE))
  expect_equal(th$axis.text$size, 12); expect_equal(th$axis.text$face, "bold"); expect_equal(th$axis.title$size, 20)
  seg_y <- function(p) max(unlist(lapply(p$layers, function(l) if (inherits(l$geom, "GeomSegment")) l$aes_params$y %||% l$data$y)), na.rm = TRUE)
  y0 <- seg_y(build_plot(tb, list(graph_type = "dot"), r)); y1 <- seg_y(build_plot(tb, list(graph_type = "dot", sig_offset = 0.5), r))
  expect_gt(y1, y0)
  # violins: brackets start above the violin tails
  expect_gt(seg_y(build_plot(tb, list(graph_type = "violin"), r)), y0)
  nt <- example_table(names(EXAMPLES)[vapply(EXAMPLES, function(e) e$type == "nested", TRUE)][1])
  k <- superplot_keys(nt); expect_equal(length(graph_colour_items(nt, "superplot", "unit")$names), length(k$keys))
  expect_equal(graph_colour_items(nt, "superplot", "group")$names, colour_groups(nt))
  for (m in c("unit", "group", "single")) expect_s3_class(build_plot(nt, list(graph_type = "superplot", sp_colour = m, sp_show_subs = m != "single", sp_unit_shape = 23)), "ggplot")
  mt <- example_table("metabolites")
  pv <- build_plot(mt, list(graph_type = "volcano", vol_label_vars = "Glucose", volcano_labels = 0))
  expect_true("Glucose" %in% unlist(lapply(pv$layers, function(l) if (inherits(l$geom, c("GeomText", "GeomLabel", "GeomTextRepel", "GeomLabelRepel"))) l$data$Variable)))
  expect_equal(graph_colour_items(mt, "volcano")$names, c("Higher", "Lower", "Not significant"))
  expect_s3_class(build_plot(mt, list(graph_type = "heatmap", hm_rows_cluster = FALSE, hm_cols_cluster = TRUE, hm_zlim = 2, hm_row_labels = FALSE)), "patchwork")
  expect_s3_class(build_plot(mt, list(graph_type = "corr_heatmap", hm_triangle = "full", hm_values = FALSE)), "ggplot")
  dt <- example_table("birthwt_reg"); rr <- run_analysis(dt, "multi_linreg")
  pf <- build_plot(dt, list(graph_type = "forest", fo_sort = "estimate", fo_values = TRUE), rr)
  lv <- levels(pf$data$lab); expect_true(all(grepl("\\(.* to .*\\)", lv)))
  expect_equal(order(rr$main$Estimate), match(sub("   .*$", "", lv), rr$main$Term))
  expect_false(graph_panels("multivariable", "heatmap")[["Significance"]]); expect_true(graph_panels("column", "violin")[["Significance"]])
})

test_that("legend layout: one row, inside the plot, alignment, text size", {
  th <- legend_theme(list(legend_pos = "bottom", legend_layout = "row", legend_align = "start", legend_text_scale = 0.5, base_size = 10))
  expect_equal(th$legend.position, "bottom"); expect_equal(th$legend.direction, "horizontal")
  expect_equal(th$legend.justification, c(0, 0.5)); expect_equal(th$legend.text$size, 4)
  ti <- legend_theme(list(legend_pos = "inside_tl", legend_layout = "column", legend_title = FALSE))
  expect_equal(ti$legend.position, "inside"); expect_equal(ti$legend.position.inside, c(0, 1)); expect_equal(ti$legend.direction, "vertical")
  expect_s3_class(ti$legend.title, "element_blank")
  mt <- example_table("metabolites")
  for (pos in c("top", "inside_br", "none")) expect_s3_class(build_plot(mt, list(graph_type = "volcano", legend_pos = pos, legend_layout = "row")), "ggplot")
  st <- sample_table("survival")
  expect_s3_class(build_plot(st, list(graph_type = "km", legend_pos = "inside_tr")), "patchwork")
  expect_s3_class(build_plot(mt, list(graph_type = "heatmap", legend_pos = "bottom", legend_box = "horizontal")), "patchwork")
  b <- ggplot2::ggplot_build(build_plot(sample_table("column"), list(graph_type = "dot", legend_pos = "inside_tr")))
  expect_s3_class(b, "ggplot_built")
})

test_that("a one-row legend wider than the graph is shrunk to fit", {
  mt <- example_table("metabolites")
  p <- build_plot(mt, list(graph_type = "volcano", legend_pos = "top", legend_layout = "row", width = 5))
  g <- ggplot2::ggplotGrob(p); i <- grep("^guide-box-top", g$layout$name)
  expect_lte(grid::convertWidth(grid::grobWidth(g$grobs[[i]]), "in", valueOnly = TRUE), 5)
})

test_that("pattern fills and colour swatches", {
  for (ty in PATTERNS) { f <- fill_pattern(ty, "#7F7F7F"); expect_true(is.character(f) || inherits(f, "GridPattern")) }
  expect_equal(fill_pattern("empty", "red"), "#FFFFFF")
  expect_lte(sum(grDevices::col2rgb(ink_colours(c(a = "#D9D9D9")))), sum(grDevices::col2rgb("#D9D9D9")))
  expect_equal(names(ink_colours(c(a = "#000000", b = "#EEEEEE"))), c("a", "b"))
  tb <- sample_table("column"); r <- run_analysis(tb, "anova")
  for (gt in c("bar", "box", "violin")) {
    p <- build_plot(tb, list(graph_type = gt, palette = "Grayscale", fill_style = "pattern", patterns = c("dots", "crosshatch", "solid")), r)
    fv <- p$scales$get_scales("fill")$palette(3)
    expect_true(inherits(fv[[1]], "GridPattern")); expect_true(inherits(fv[[2]], "GridPattern")); expect_true(is.character(fv[[3]]))
    f <- tempfile(fileext = ".png")   # some PNG devices (Windows, cairo) warn about pattern support but still draw
    expect_no_error(suppressWarnings(ggplot2::ggsave(f, p, width = 4, height = 3, dpi = 50))); expect_gt(file.size(f), 0)
  }
  expect_s3_class(build_plot(sample_table("grouped"), list(graph_type = "grouped_bar", fill_style = "pattern")), "ggplot")
  expect_s3_class(build_plot(sample_table("contingency"), list(graph_type = "stacked_bar", fill_style = "pattern")), "ggplot")
  f <- tempfile(fileext = ".svg"); save_plot(build_plot(tb, list(graph_type = "bar", fill_style = "pattern"), r), f, "svg")
  expect_true(any(grepl("<pattern", readLines(f, warn = FALSE))))
  expect_equal(length(scheme_swatches("Grayscale")), 12); expect_true(all(grepl("^#[0-9A-F]{6}$", scheme_swatches("Classic"))))
})

test_that("distribution check recognises common shapes", {
  set.seed(1)
  expect_match(distribution_check(stats::rnorm(40, 10, 2))$Shape, "normal")
  expect_match(distribution_check(stats::rlnorm(40))$Shape, "log-normal")
  expect_match(distribution_check(stats::rpois(30, 2))$Shape, "counts")
  expect_match(distribution_check(stats::rnbinom(40, size = 1, mu = 5))$Shape, "overdispersed")
  expect_match(distribution_check(stats::runif(40))$Shape, "Proportions")
  expect_match(distribution_check(100 - stats::rexp(30))$Shape, "Left-skewed")
  expect_false(grepl("counts", distribution_check(1:10)$Shape))                      # whole-number measurements, no ties
  expect_equal(distribution_check(c(1, 2))$Shape, "Too few values")
  x <- c(stats::rnorm(30), 9); expect_equal(distribution_check(x)$Outliers, sum(x > stats::quantile(x, .75) + 1.5 * stats::IQR(x) | x < stats::quantile(x, .25) - 1.5 * stats::IQR(x)))
  # same Shapiro-Wilk p as the advisor
  tb <- sample_table("column"); dt <- distribution_table(tb); g <- split(column_long(tb)$value, column_long(tb)$group)
  expect_equal(dt$`Shapiro-Wilk p`, unname(vapply(g, safe_shapiro, 0)))
  for (ty in c("column", "grouped", "xy")) expect_s3_class(plot_distribution(sample_table(ty)), "patchwork")
  expect_true(all(c("anova", "km_logrank", "kruskal") %in% names(TEST_COMBO_WHY)))
  expect_true(all(names(TEST_COMBO_WHY) %in% names(TESTS)))
  p <- build_plot(tb, list(graph_type = "bar", outline_mode = "custom", outline_col = "#8B0000"), run_analysis(tb, "anova"))
  expect_equal(p$layers[[1]]$aes_params$colour, "#8B0000")
})

test_that("labels avoid overlaps, footnote alignment, heatmap label alignment", {
  tb <- example_table("crabs")
  lay <- function(p) vapply(p$layers, function(l) class(l$geom)[1], "")
  expect_true("GeomTextRepel" %in% lay(build_plot(tb, list(graph_type = "pca_biplot"))))
  expect_false("GeomTextRepel" %in% lay(build_plot(tb, list(graph_type = "pca_biplot", label_repel = FALSE))))
  mt <- example_table("metabolites")
  expect_true("GeomLabelRepel" %in% lay(build_plot(mt, list(graph_type = "volcano", vol_label_box = TRUE))))
  expect_equal(caption_theme(list(caption_align = "left"))$plot.caption$hjust, 0)
  expect_equal(caption_theme(list(caption_align = "right"))$plot.caption$hjust, 1)
  expect_s3_class(caption_theme(list(show_caption = FALSE))$plot.caption, "element_blank")
  expect_equal(caption_theme(list())$plot.caption.position, "plot")
  hm <- build_plot(tb, list(graph_type = "heatmap", hm_label_align = "left"))
  expect_s3_class(hm, "patchwork")
  for (pos in c("top", "bottom")) for (bx in c("auto", "horizontal"))
    expect_s3_class(build_plot(tb, list(graph_type = "heatmap", legend_pos = pos, legend_box = bx)), "patchwork")
  expect_equal(legend_rows(c("A", "B"), list(legend_pos = "right")), NULL)
  expect_gt(legend_rows(c("Blue male", "Blue female", "Orange male", "Orange female"), list(legend_pos = "bottom", width = 3)), 1)
})

test_that("advisor best-practice upgrades and residual/Cochran/CLT checks work", {
  # 1. RM-ANOVA residuals with strong condition shifts stay normal -> rm_anova
  set.seed(1)
  rm <- list(type = "column", paired = TRUE,
             data = data.frame(T0 = rnorm(12, 10, 1), T1 = rnorm(12, 20, 1), T2 = rnorm(12, 35, 1)))
  expect_equal(advise(rm, "compare")$test, "rm_anova")

  # 2. Simple linear regression checks residual normality and spread, not X normality
  set.seed(12)
  xg <- c(1, 2, 4, 8, 16, 32, 64, 128)
  xy_reg <- list(type = "xy", paired = FALSE, data = data.frame(X = xg, Y = 2 + 0.5 * xg + rnorm(8, 0, 0.5)))
  ar <- advise(xy_reg, "regression")
  expect_equal(ar$test, "linreg")
  expect_true(all(c("Normality of residuals", "Constant spread") %in% ar$checks$check))
  expect_false(any(grepl("Normality of X and Y", ar$checks$check)))
  expect_equal(ar$checks$status[ar$checks$check == "Normality of residuals"], "ok")
  expect_equal(ar$checks$status[ar$checks$check == "Constant spread"], "ok")

  # 3. Two-way ANOVA checks residual skewness (not raw value skewness) and verifies log improves fit
  set.seed(13)
  g_norm <- list(type = "grouped", paired = FALSE, data = data.frame(
    A = rep(c("A1", "A2"), each = 16), B = rep(rep(c("B1", "B2"), each = 8), 2),
    V = c(rnorm(8, 10, 1), rnorm(8, 10, 1), rnorm(8, 10, 1), rnorm(8, 40, 1))))
  expect_equal(advise(g_norm, "twoway")$test, "twoway_anova")
  g_log <- list(type = "grouped", paired = FALSE, data = data.frame(
    A = rep(c("A1", "A2"), each = 24), B = rep(rep(c("B1", "B2"), each = 12), 2),
    V = exp(c(rnorm(12, 1, 0.7), rnorm(12, 2.5, 0.7), rnorm(12, 1.5, 0.7), rnorm(12, 3.5, 0.7)))))
  expect_equal(advise(g_log, "twoway")$test, "twoway_log")

  # 4. Large-n CLT rule keeps Welch t for n >= 50 with mild/moderate skew
  set.seed(14)
  big_skew <- list(type = "column", paired = FALSE,
                   data = data.frame(A = rgamma(60, shape = 3, rate = 1), B = rgamma(60, shape = 3, rate = 1) + 1))
  ab <- advise(big_skew, "compare")
  expect_equal(ab$test, "welch_t")
  expect_equal(ab$checks$status[ab$checks$check == "Normality (each group)"], "warn")

  # 5. Contingency Cochran (1954) & 2x2 rules
  c2_big <- list(type = "contingency", data = data.frame(G = c("A", "B"), Y = c(30, 15), N = c(70, 85)))
  expect_equal(advise(c2_big, "association")$test, "chisq")
  c2_small <- list(type = "contingency", data = data.frame(G = c("A", "B"), Y = c(1, 6), N = c(7, 2)))
  expect_equal(advise(c2_small, "association")$test, "fisher")
  c3_ok <- list(type = "contingency", data = data.frame(G = c("A", "B", "C"), X1 = c(16, 16, 8), X2 = c(16, 16, 8), X3 = c(8, 8, 4)))
  expect_equal(advise(c3_ok, "association")$test, "chisq")
  c3_bad <- list(type = "contingency", data = data.frame(G = c("A", "B", "C"), X1 = c(18, 18, 2), X2 = c(18, 18, 2), X3 = c(2, 2, 0)))
  expect_equal(advise(c3_bad, "association")$test, "fisher")

  # 6. Survival non-PH stays km_logrank with warning, and km_gehan is labelled Peto-Peto
  cross_surv <- list(type = "survival", data = data.frame(
    Time = c(1, 2, 3, 4, 15, 16, 17, 18, 19, 20, 6, 7, 8, 9, 10, 11, 12, 13, 14, 14.5),
    Event = rep(1, 20), Group = rep(c("A", "B"), each = 10)))
  asv <- advise(cross_surv, "km")
  expect_equal(asv$test, "km_logrank")
  expect_equal(asv$checks$status[asv$checks$check == "Proportional hazards"], "warn")
  rp_surv <- run_analysis(cross_surv, "km_gehan")
  expect_match(rp_surv$label, "Peto-Peto")
  expect_match(rp_surv$main$Test, "Peto-Peto")
  expect_false(grepl("Gehan-Breslow", rp_surv$label))

  # 7. Bootstrap single independence check & zero-SD guard
  ae <- advise(sample_table("column"), "estimate")
  expect_equal(sum(grepl("^Independen", ae$checks$check)), 1)
  zero_sd <- list(type = "column", paired = FALSE, data = data.frame(A = rep(5, 6), B = c(4, 5, 6, 7, 8, 9)))
  expect_no_error(cc <- column_checks(zero_sd))
  expect_match(cc$checks$result[cc$checks$check == "Equal variances (Brown-Forsythe)"], "SD = 0")

  # 8. Volcano narrow-range positive warning
  logged_m <- list(type = "multivariable", data = data.frame(
    Group = rep(c("Ctrl", "Trt"), each = 4),
    V1 = c(6.1, 6.4, 6.2, 6.3, 8.1, 8.4, 8.2, 8.3),
    V2 = c(7.0, 7.2, 6.9, 7.1, 7.1, 7.3, 7.0, 7.2)))
  av <- advise(logged_m, "volcano")
  expect_equal(av$checks$status[av$checks$check == "Scale"], "warn")
  em <- advise(example_table("metabolites"), "volcano")
  expect_equal(em$checks$status[em$checks$check == "Scale"], "ok")

  # 9. RM-ANOVA unconditional Greenhouse-Geisser
  cg <- example_table("chick_growth")
  r_rm <- run_analysis(cg, "rm_anova")
  l_cg <- column_long(cg); l_cg$subject <- factor(l_cg$subject)
  ref_gg <- rstatix::get_anova_table(rstatix::anova_test(l_cg, dv = value, wid = subject, within = group), correction = "GG")
  expect_equal(r_rm$p, ref_gg$p[1])
  expect_equal(r_rm$main$DFn, ref_gg$DFn[1])
  expect_true("Sphericity" %in% advise(cg, "compare")$checks$check)

  # 10. Decision map covers registered analyses and keeps scalar alt strings
  leaves <- Filter(function(n) isTRUE(n$leaf) && !isTRUE(n$power), DTREE)
  leaf_tests <- vapply(leaves, `[[`, "", "test")
  leaf_alts <- unlist(lapply(leaves, function(n) n$alt))
  expect_true(all(vapply(leaves, function(n) is.null(n$alt) || (is.character(n$alt) && length(n$alt) == 1), TRUE)))
  expect_true(all(c(leaf_tests, leaf_alts) %in% names(TESTS)))
  expect_setequal(unique(c(leaf_tests, leaf_alts)), setdiff(names(TESTS), "student_t"))
})

test_that("advisor: normal groups with unequal spreads go to Welch's ANOVA, skew and outliers to Kruskal-Wallis", {
  col <- function(...) list(type = "column", data = data.frame(...), paired = FALSE,
                            design = list(value = "unit", unit_name = "animal", sub_name = "measurement", declared = TRUE))
  share <- function(gen, test, n = 60) { set.seed(10); mean(replicate(n, advise(gen(), "compare")$test) == test) }
  # pooled residuals of normal groups with SDs 1/4/8 look non-normal (a mixture); that must not trigger a rank test
  expect_gt(share(function() col(A = rnorm(12, 0, 1), B = rnorm(12, 1, 4), C = rnorm(12, 2, 8)), "welch_anova"), 0.85)
  expect_gt(share(function() col(A = rlnorm(12), B = rlnorm(12, .5), C = rlnorm(12, 1)), "kruskal"), 0.85)
  expect_gt(share(function() col(A = c(rnorm(11), 8), B = rnorm(12, 1), C = rnorm(12, 2)), "kruskal"), 0.95)
  set.seed(1); a <- advise(col(A = rnorm(12, 0, 1), B = rnorm(12, 1, 4), C = rnorm(12, 2, 8)), "compare")
  expect_equal(a$test, "welch_anova")
  expect_match(a$checks$detail[a$checks$check == "Normality of residuals"], "different spreads")
})
