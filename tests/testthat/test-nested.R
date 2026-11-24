for (f in list.files(file.path("..", "..", "R"), full.names = TRUE)) source(f)

# Simulated sub-sampled experiment: `units` units per group, `subs` sub-samples per unit
sim_nested <- function(units = 4, subs = 10, effect = 0, sd_unit = 1, sd_sub = 1, groups = c("Control", "Treated"), seed = 1, crossed = FALSE) {
  set.seed(seed)
  rows <- list()
  ids <- if (crossed) rep(list(sprintf("U%d", seq_len(units))), length(groups)) else lapply(seq_along(groups), function(k) sprintf("%s-%d", groups[k], seq_len(units)))
  ueff <- stats::setNames(stats::rnorm(length(unique(unlist(ids))), 0, sd_unit), unique(unlist(ids)))
  for (k in seq_along(groups)) for (u in ids[[k]])
    rows[[length(rows) + 1]] <- data.frame(Group = groups[k], Unit = u,
                                           Value = 10 + effect * (k - 1) + ueff[[u]] + stats::rnorm(subs, 0, sd_sub))
  list(type = "nested", paired = FALSE, data = do.call(rbind, rows),
       design = list(value = "subsample", unit_name = "animal", sub_name = "cell", declared = TRUE))
}

test_that("design declaration and conversion from a Column table", {
  ct <- list(type = "column", paired = FALSE, data = data.frame(A = c(1, 2, 3, NA), B = c(4, 5, 6, 7)))
  expect_equal(table_design(ct)$value, "unit"); expect_false(table_design(ct)$declared)
  nt <- declare_design(ct, "subsample", unit_name = "mouse", sub_name = "cell")
  expect_equal(nt$type, "nested"); expect_equal(names(nt$data), c("Group", "Unit", "Value"))
  expect_equal(nrow(nt$data), 7); expect_true(all(nt$data$Unit == ""))
  expect_equal(table_design(nt)[c("value", "unit_name", "sub_name", "declared")], list(value = "subsample", unit_name = "mouse", sub_name = "cell", declared = TRUE))
  expect_match(validate_table(nt), "Unit")
  u <- declare_design(ct, "unit"); expect_equal(u$type, "column"); expect_true(table_design(u)$declared)
  expect_equal(n_units_phrase(4, 37, list(unit_name = "animal", sub_name = "cell")), "4 animals (37 cells)")
  expect_equal(n_units_phrase(1, 3, list(unit_name = "colony", sub_name = "well")), "1 colony (3 wells)")
})

test_that("aggregate_to_units: one mean per unit with the count of sub-samples", {
  tb <- sim_nested(units = 3, subs = 5)
  tb$data <- tb$data[-1, ]                      # one unit now has 4 cells
  a <- aggregate_to_units(tb)
  expect_equal(nrow(a), 6)
  expect_equal(sort(unique(a$n_sub)), c(4L, 5L))
  l <- nested_long(tb)
  expect_equal(a$value[a$unit == "Control-2"], mean(l$value[l$unit == "Control-2"]))
  cn <- nested_counts(tb)
  expect_equal(cn$Units, c(3L, 3L)); expect_equal(cn$`Sub-samples`, c(14L, 15L))
})

test_that("the unit-level result equals the same test run directly on unit means", {
  tb <- sim_nested(units = 5, subs = 8, effect = 1.2, seed = 3)
  a <- aggregate_to_units(tb)
  x <- a$value[a$group == "Control"]; y <- a$value[a$group == "Treated"]
  r <- run_analysis(tb, "welch_t")
  expect_equal(r$p, t.test(y, x)$p.value)
  expect_equal(r$unit_info$level, "unit"); expect_equal(r$unit_info$n_units, 10)
  expect_match(r$summary[1], "5 animals \\(40 cells\\)")
  rs <- run_analysis(tb, "mann_whitney")
  expect_equal(rs$p, suppressWarnings(wilcox.test(y, x))$p.value)
  t3 <- sim_nested(units = 4, subs = 6, groups = c("A", "B", "C"), effect = 1, seed = 4)
  a3 <- aggregate_to_units(t3)
  r3 <- run_analysis(t3, "anova")
  expect_equal(r3$p, summary(aov(value ~ group, a3))[[1]][["Pr(>F)"]][1])
})

test_that("mixed model equals a direct nlme call, and the unit-mean test when balanced", {
  tb <- sim_nested(units = 6, subs = 7, effect = 1, sd_unit = 1.5, seed = 5)
  r <- run_analysis(tb, "mixed_model")
  d <- data.frame(value = tb$data$Value, group = factor(tb$data$Group), unit = factor(tb$data$Unit))
  fit <- nlme::lme(value ~ group, random = ~ 1 | unit, data = d, method = "REML")
  av <- nlme::anova.lme(fit)
  expect_equal(r$p, av["group", "p-value"]); expect_equal(r$main$F, av["group", "F-value"]); expect_equal(r$main$DFd, av["group", "denDF"])
  expect_equal(r$main$Difference, unname(nlme::fixef(fit)[2]))
  # balanced design with a positive between-unit variance: F = t^2 of Student's t test on unit means
  a <- aggregate_to_units(tb)
  tt <- t.test(a$value[a$group == "Treated"], a$value[a$group == "Control"], var.equal = TRUE)
  expect_equal(r$main$F, unname(tt$statistic)^2, tolerance = 1e-6)
  expect_equal(r$p, tt$p.value, tolerance = 1e-6)
  expect_gt(r$extra$icc, 0); expect_lt(r$extra$icc, 1)
  # independent check with lme4 + Kenward-Roger (balanced: same F and denominator df)
  skip_if_not_installed("lme4"); skip_if_not_installed("pbkrtest")
  m1 <- lme4::lmer(value ~ group + (1 | unit), d, REML = TRUE); m0 <- lme4::lmer(value ~ 1 + (1 | unit), d, REML = TRUE)
  kr <- pbkrtest::KRmodcomp(m1, m0)
  expect_equal(r$main$F, kr$stats$Fstat, tolerance = 1e-4); expect_equal(r$main$DFd, kr$stats$ddf, tolerance = 1e-4)
})

test_that("mixed model with three groups gives Tukey comparisons", {
  t3 <- sim_nested(units = 4, subs = 5, groups = c("A", "B", "C"), effect = 1.5, seed = 6)
  r <- run_analysis(t3, "mixed_model")
  expect_equal(nrow(r$posthoc), 3); expect_equal(r$main$DFn, 2)
})

test_that("a unit measured in more than one group is routed to the paired test", {
  tb <- sim_nested(units = 6, subs = 5, effect = 0.8, crossed = TRUE, seed = 7)
  expect_equal(nested_structure(nested_long(tb)), "crossed")
  r <- run_analysis(tb, "welch_t")
  expect_equal(r$test, "paired_t"); expect_equal(r$unit_info$routed_from, "welch_t")
  a <- aggregate_to_units(tb)
  x <- a$value[a$group == "Control"][order(a$unit[a$group == "Control"])]; y <- a$value[a$group == "Treated"][order(a$unit[a$group == "Treated"])]
  expect_equal(r$p, t.test(y, x, paired = TRUE)$p.value)
  expect_match(paste(r$summary, collapse = " "), "paired")
  expect_equal(advise(tb, "compare")$test %in% c("paired_t", "wilcoxon_paired"), TRUE)
  m <- run_analysis(tb, "mixed_model"); expect_match(m$extra$random, "unit/group")
  part <- tb; part$data <- part$data[!(part$data$Unit == "U1" & part$data$Group == "Treated"), ]
  expect_equal(advise(part, "compare")$test, "mixed_model")
  rp <- run_analysis(part, "welch_t")
  expect_equal(rp$unit_info$dropped_units, "U1")
})

test_that("fewer than 3 units in a group: descriptive output and no p value", {
  tb <- sim_nested(units = 2, subs = 20, effect = 3, seed = 8)
  for (t in c("welch_t", "mixed_model")) {
    r <- run_analysis(tb, t)
    expect_true(is.na(r$p)); expect_equal(r$test, "describe"); expect_true(r$unit_info$descriptive_only)
    expect_match(r$summary[1], "No statistical test")
  }
  expect_equal(advise(tb, "compare")$checks$status[1], "bad")
})

test_that("testing raw sub-samples needs a recorded reason", {
  tb <- sim_nested(units = 4, subs = 10, seed = 9)
  expect_error(run_analysis(tb, "welch_t", list(level = "subsample")), "reason")
  r <- run_analysis(tb, "welch_t", list(level = "subsample", override_reason = "Exploratory, cells from one litter"))
  expect_equal(r$override$reason, "Exploratory, cells from one litter"); expect_equal(r$override$n_values, 80)
  expect_match(r$summary[1], "pseudoreplication")
  l <- nested_long(tb)
  expect_equal(r$p, t.test(l$value[l$group == "Treated"], l$value[l$group == "Control"])$p.value)
})

test_that("simulation: pseudoreplication inflates false positives, unit-level analysis does not", {
  set.seed(2026)
  nsim <- 400; naive <- unit <- logical(nsim)
  for (i in seq_len(nsim)) {
    tb <- sim_nested(units = 4, subs = 15, effect = 0, sd_unit = 1, sd_sub = 1, seed = 1000 + i)
    l <- nested_long(tb); a <- aggregate_to_units(l)
    naive[i] <- t.test(l$value[l$group == "Treated"], l$value[l$group == "Control"])$p.value < 0.05
    unit[i] <- run_nested(tb, "welch_t")$p < 0.05
  }
  expect_gt(mean(naive), 0.30)                    # well above the nominal 5%
  expect_lt(abs(mean(unit) - 0.05), 0.035)        # close to 5% (Welch on 4 vs 4 is slightly conservative)
})

test_that("the Oxide example (real nested data) runs end to end", {
  tb <- example_table("oxide")
  expect_equal(nested_counts(tb)$Units, c(4L, 4L))
  expect_equal(advise(tb, "compare")$checks$check[1], "Independence (experimental unit)")
  r <- run_analysis(tb, "mixed_model")
  expect_equal(r$main$DFd, 6)
  expect_s3_class(ggplot2::ggplot_build(build_plot(tb, list(graph_type = "dot"))), "ggplot_built")
  expect_true("mixed_model" %in% tests_for_type("nested"))
})

test_that("independence check: first traffic light for column, grouped, XY and nested data", {
  pg <- example_table("plantgrowth")
  expect_equal(advise(pg, "compare")$checks$check[1], "Independence (experimental unit)")
  expect_equal(advise(pg, "compare")$checks$status[1], "ok")                  # examples declare their unit
  undeclared <- pg; undeclared$design <- NULL
  ch <- advise(undeclared, "compare")$checks[1, ]
  expect_equal(ch$status, "warn"); expect_match(ch$detail, "Nested table")
  big <- list(type = "column", paired = FALSE, data = data.frame(A = rnorm(40), B = rnorm(40)))
  expect_match(advise(big, "compare")$checks$detail[1], "pseudoreplication")
  expect_equal(advise(example_table("toothgrowth"), "twoway")$checks$check[1], "Independence (experimental unit)")
  expect_equal(advise(example_table("trees"), "correlation")$checks$check[1], "Independence (experimental unit)")
  expect_false("Independence (experimental unit)" %in% advise(example_table("birthwt"), "association")$checks$check)
  # unit means from a nested table count as independent units
  nt <- sim_nested(units = 4, subs = 6)
  expect_equal(sum(advise(nt, "compare")$checks$check == "Independence (experimental unit)"), 1)
  expect_equal(run_analysis(nt, "welch_t")$checks$status[1], "ok")
})

test_that("a Column table declared as sub-sampled cannot reach a p value without a reason", {
  ct <- list(type = "column", paired = FALSE, data = data.frame(A = rnorm(10), B = rnorm(10)),
             design = list(value = "subsample", unit_name = "mouse", sub_name = "cell", declared = TRUE))
  expect_error(run_analysis(ct, "welch_t"), "Nested table")
  expect_no_error(run_analysis(ct, "describe"))
  r <- run_analysis(ct, "welch_t", list(override_reason = "Cells are the units in this pilot"))
  expect_equal(r$override$reason, "Cells are the units in this pilot")
  expect_match(r$report, "^\\[Caution"); expect_match(r$summary[1], "pseudoreplication")
  expect_equal(advise(ct, "compare")$checks$status[1], "bad")
})

test_that("results report n as units with sub-samples, and the override is in the write-up", {
  tb <- sim_nested(units = 4, subs = 9, effect = 1, seed = 11)
  r <- run_analysis(tb, "welch_t")
  expect_match(r$report, "Control: n = 4 animals, 36 cells; Treated: n = 4 animals, 36 cells")
  expect_true(all(c("n (animals)", "Cells (total)") %in% names(r$descriptives)))
  expect_true(all(c("Units and sub-samples", "Animal means") %in% names(r$extra$tables)))
  expect_true(any(grepl("Lazic", result_refs(r))))
  m <- run_analysis(tb, "mixed_model"); expect_match(m$report, "All cells were used, grouped by animal")
  o <- run_analysis(tb, "welch_t", list(level = "subsample", override_reason = "check"))
  expect_match(o$report, "^\\[Caution: this analysis treats all 72 cells as independent observations, although they come from 8 animals")
  expect_true(any(grepl("Hurlbert", result_refs(o))))
  expect_equal(next_steps_after_analysis(o)[[1]]$id, "run:mixed_model")
  expect_true(any(vapply(next_steps_after_analysis(r), function(s) s$id == "run:mixed_model", TRUE)))
  expect_false(any(vapply(next_steps_after_analysis(r), function(s) s$id == "run:boot_diff", TRUE)))
})

test_that("decision map asks about units and leads to the nested analysis", {
  expect_equal(DTREE$cmp_what$opts[[1]]$to, "units")
  expect_equal(DTREE$L_nested$type, "nested"); expect_equal(dt_label("L_nested"), "Compare unit means (n = number of units)")
  expect_equal(example_for_test("welch_t", "nested"), "oxide")
  expect_equal(example_for_test("welch_t", "column"), "plantgrowth")
})

test_that("SuperPlot: sub-samples by unit, unit means, summary from unit means", {
  tb <- sim_nested(units = 4, subs = 7, effect = 5, seed = 21)
  r <- run_analysis(tb, "welch_t"); expect_lt(r$p, 0.05)
  p <- build_plot(tb, list(graph_type = "superplot", error = "sd"), r)
  b <- ggplot2::ggplot_build(p)
  pts <- which(vapply(p$layers, function(L) inherits(L$geom, "GeomPoint"), TRUE))
  expect_equal(nrow(b$data[[pts[1]]]), nrow(nested_long(tb)))        # every sub-sample
  expect_equal(nrow(b$data[[pts[2]]]), 8)                             # every unit mean
  a <- aggregate_to_units(tb)
  bars <- which(vapply(p$layers, function(L) inherits(L$geom, "GeomErrorbar"), TRUE))
  ctr <- b$data[[bars[2]]]                                           # centre line
  expect_equal(sort(ctr$ymin), sort(tapply(a$value, a$group, mean)), ignore_attr = TRUE)
  sd_bar <- b$data[[bars[1]]]
  expect_equal(sort(sd_bar$ymax - sd_bar$ymin), sort(2 * tapply(a$value, a$group, sd)), ignore_attr = TRUE)
  expect_true(any(vapply(p$layers, function(L) inherits(L$geom, "GeomText"), TRUE)))   # significance from the unit-level test
  expect_match(p$labels$caption, "n = animals")
  pm <- point_map(tb, list(graph_type = "superplot"), p)
  expect_equal(nrow(pm), nrow(tb$data)); expect_equal(sort(pm$.row), seq_len(nrow(tb$data)))
  expect_equal(unique(pm$.col), "Value")
  cr <- sim_nested(units = 5, subs = 4, crossed = TRUE, seed = 22)
  pc <- build_plot(cr, list(graph_type = "superplot"), NULL)
  expect_true(any(vapply(pc$layers, function(L) inherits(L$geom, "GeomLine"), TRUE)))       # units joined across groups
  expect_equal(unname(GRAPH_TYPES$nested[1]), "superplot")
  expect_equal(next_steps_after_analysis(r)[[1]]$id, "graph:superplot")
  expect_equal(plural_word(2, "mouse"), "mice"); expect_equal(plural_word(3, "guinea pig"), "guinea pigs")
})

test_that("axis break: two stacked panels, suggestions and limits", {
  ct <- example_table("insectsprays")
  expect_null(suggest_axis_break(ct))                         # no large gap: no break suggested
  big <- list(type = "column", paired = FALSE, data = data.frame(Low = c(1.2, 2.1, 1.8, 2.4), High = c(48, 55, 51, 60)))
  sg <- suggest_axis_break(big)
  expect_length(sg, 2); expect_true(sg[1] > 2.4 && sg[2] < 48 && sg[1] < sg[2])
  p <- build_plot(ct, list(graph_type = "bar", y_break = TRUE, y_break_from = 6, y_break_to = 12))
  expect_s3_class(p, "patchwork")
  expect_null(point_map(ct, list(graph_type = "bar"), p))
  expect_identical(highlight_point(p, data.frame(.row = 1, .col = "Spray A", x = 1, y = 1), list(row = 1, col = "Spray A"), list()), p)
  f <- tempfile(fileext = ".png"); save_plot(p, f, "png", 5, 4, 150); expect_gt(file.size(f), 1000)
  expect_error(axis_break(build_plot(ct, list(graph_type = "bar")), 30, 20), "inside the y axis")
  expect_false(axis_break_ok(ct, utils::modifyList(default_spec("column"), list(y_log = TRUE))))
  expect_false(inherits(build_plot(ct, list(graph_type = "bar", y_break = TRUE, y_break_from = 6, y_break_to = 12, y_log = TRUE)), "patchwork"))
  nb <- build_plot(sim_nested(units = 4, subs = 5), list(graph_type = "superplot", y_break = TRUE, y_break_from = 9.5, y_break_to = 10))
  expect_s3_class(nb, "patchwork")
})

test_that("design questions are offered for every table type that has an independence check", {
  expect_setequal(DESIGN_TYPES, c(INDEPENDENCE_TYPES, "nested"))
  ct <- list(type = "column", paired = FALSE, data = data.frame(A = 1:3, B = 4:6))
  html <- as.character(design_form("dz", ct))
  expect_match(html, "dz_value"); expect_match(html, "dz_unit"); expect_match(html, "dz_sub")
  expect_match(html, "Nested table")
  declared <- declare_design(ct, "unit", "plant")
  expect_match(as.character(design_form("dz", declared)), 'value="plant"')
})
