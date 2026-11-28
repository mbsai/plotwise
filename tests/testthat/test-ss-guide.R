for (f in list.files(file.path("..", "..", "R"), full.names = TRUE)) source(f)
# Guided sample size planner (R/ss_guide.R)

test_that("the planner gives the calculator's n and agrees with power.t.test", {
  pl <- ss_guide_plan("cells", "compare2", list(sd = 2, diff = 1.5, m = 1))
  direct <- ss_calc("two_means", list(sd = 2, diff = 1.5, m = 1, alpha = 0.05, power = 0.8, dropout = 10))
  expect_equal(pl$n_unit, direct$groups[[1]])
  pt <- power.t.test(delta = 1.5, sd = 2, power = 0.8)$n
  expect_lte(abs(pl$n_unit - ceiling(pt)), 1)
  expect_match(pl$head, sprintf("^%d independent experiments per group", pl$n_unit))
})

test_that("technical replicates only shrink the technical part of the SD", {
  expect_equal(ss_effective_sd(3, 4, 4), sqrt(9 + 16 / 4))
  set.seed(1); m <- 3; unit <- rnorm(20000, 0, 3); means <- unit + rowMeans(matrix(rnorm(20000 * m, 0, 4), ncol = m))
  expect_equal(sd(means), ss_effective_sd(3, 4, m), tolerance = 0.02)
  pl <- ss_guide_plan("cells", "compare2", list(sd = 5, diff = 3), tech_reps = 3, sd_between = 3, sd_within = 4)
  expect_equal(pl$p$sd, signif(ss_effective_sd(3, 4, 3), 4))
  tt <- pl$tech_tab
  expect_true(all(diff(tt$`Units needed per group`) <= 0))
  expect_gt(min(tt$`Units needed per group`), ss_calc("two_means", list(sd = 3, diff = 3, m = 1, alpha = 0.05, power = 0.8))$groups[[1]] - 1)
})

test_that("clusters: whole-cage treatment uses the design effect 1 + (k - 1) ICC", {
  expect_equal(ss_design_effect(5, 0.1), 1.4)
  pl <- ss_guide_plan("rodents", "compare2", list(sd = 10, diff = 10), cluster = "whole", cluster_size = 4, icc = 0.2)
  expect_equal(pl$cluster$clusters, ceiling(pl$n_unit * 1.6 / 4))
  expect_match(pl$head, "cages or litters per group")
  pl0 <- ss_guide_plan("rodents", "compare2", list(sd = 10, diff = 10), cluster = "whole", cluster_size = 4)
  expect_equal(pl0$cluster$clusters, pl0$n_unit)
  plw <- ss_guide_plan("rodents", "compare2", list(sd = 10, diff = 10), cluster = "within")
  expect_equal(plw$n_unit, pl0$n_unit); expect_match(plw$cluster$text, "block")
})

test_that("pilot values give the pooled SD and its 80% upper confidence limit", {
  a <- c(10, 12, 11, 13, 9); b <- c(15, 14, 17, 16, 13)
  p <- ss_pilot(paste(a, collapse = ", "), paste(b, collapse = " "))
  expect_equal(p$sd, summary(lm(c(a, b) ~ rep(1:2, each = 5)))$sigma)
  expect_equal(p$diff, mean(b) - mean(a))
  expect_equal(p$sd_ucl80, p$sd * sqrt(8 / qchisq(0.2, 8)))
  expect_error(ss_pilot("5"), "at least two")
})

test_that("every study system and question gives a plan with a justification, answers and real references", {
  for (s in names(SS_SYSTEMS)) for (g in names(SS_GOALS)) {
    pl <- ss_guide_plan(s, g)
    expect_true(nzchar(pl$justification), info = paste(s, g))
    expect_true(length(pl$defend) >= 2, info = paste(s, g))
    expect_true(all(pl$refs %in% names(REFS)), info = paste(s, g, setdiff(pl$refs, names(REFS))))
    expect_true(length(ss_guide_text(pl)) > 10)
  }
  pl <- ss_guide_plan("rodents", "explore")
  expect_match(pl$head, "animals per group"); expect_true(any(grepl("resource equation", pl$cautions)))
  pc <- ss_guide_plan("rodents", "compare2", effect_source = "cohen"); expect_true(any(grepl("convention", pc$cautions)))
})

test_that("sensitivity and power tables move in the right direction", {
  pl <- ss_guide_plan("rodents", "compare2", list(sd = 10, diff = 8))
  s <- pl$sensitivity; n <- s[[2]]
  expect_gt(n[s$Scenario == "Effect 25% smaller, SD 20% larger"], n[s$Scenario == "Effect as expected, SD as expected"])
  expect_lt(n[s$Scenario == "Effect 25% larger, SD 20% smaller"], n[s$Scenario == "Effect as expected, SD as expected"])
  pw <- pl$power_table; expect_true(all(diff(pw$Power) > 0))
  expect_equal(pw$Power[pw[[1]] == pl$n_unit], ss_calc("two_means", c(pl$p, list(n = pl$n_unit)), "power")$power)
})

test_that("planner UI builds with its steps", {
  h <- as.character(ui_ss_guide())
  for (id in c("ssg_system", "ssg_tech", "ssg_goal", "ssg_alpha", "ssg_plan_ui", "ssg_effect_ui")) expect_match(h, id, fixed = TRUE)
  expect_match(as.character(ui_power()), "Guided planner", fixed = TRUE)
  expect_match(h, "pw-fly-icon", fixed = TRUE); expect_false(grepl("fa-bug", h, fixed = TRUE))
})

test_that("questions and starting values follow the chosen study system", {
  expect_match(ss_example("rodents", "compare2")$hint, "Tumour|tumour")
  expect_match(ss_example("fish", "compare2")$hint, "heart rate")
  expect_match(ss_example("flies", "compare2")$hint, "climbing")
  expect_equal(ss_example("cells", "diagnostic")$hint, SS_GOALS$diagnostic$hint)
  for (s in names(SS_EXAMPLES)) for (g in setdiff(names(SS_EXAMPLES[[s]]), "outcome")) {
    ex <- SS_EXAMPLES[[s]][[g]]; D <- SS_DESIGNS[[SS_GOALS[[g]]$design]]
    expect_true(all(names(ex$inputs) %in% vapply(D$inputs, `[[`, "", "id")), info = paste(s, g))
  }
  pl <- ss_guide_plan("rodents", "compare2")
  expect_equal(pl$p$diff, 320); expect_equal(pl$p$sd, 240)
  expect_equal(pl$n_unit, ss_calc("two_means", list(diff = 320, sd = 240, m = 1, alpha = 0.05, power = 0.8))$groups[[1]])
  fl <- ss_guide_plan("flies", "survival")
  expect_match(fl$head, "flies"); expect_equal(fl$p$unit, "days"); expect_null(fl$reality)
  expect_false(grepl("flie\\b|months", fl$justification))
})

test_that("reality check compares the n with the resource-equation range", {
  expect_equal(ss_resource_range("two_means", list())[c("min", "max")], list(min = 6, max = 11))
  expect_equal(ss_resource_range("anova", list(means = 1:4))[c("min", "max")], list(min = 4, max = 6))
  ok <- ss_guide_plan("rodents", "compare2"); expect_equal(ok$reality$status, "ok")
  hi <- ss_guide_plan("rodents", "compare2", list(diff = 5, sd = 10))
  expect_equal(hi$reality$status, "high"); expect_true(length(hi$reality$tips) >= 3)
  expect_match(hi$reality$text, sprintf("about %.0f%% power", 100 * ss_calc("two_means", list(diff = 5, sd = 10, m = 1, alpha = 0.05, power = 0.8, n = 11), "power")$power))
  lo <- ss_guide_plan("cells", "compare2", list(diff = 30, sd = 5)); expect_equal(lo$reality$status, "low")
  expect_null(ss_guide_plan("humans", "compare2")$reality)
  expect_equal(ss_guide_plan("fish", "compare2")$reality$status, "near")
})

test_that("planner sample sizes agree with the pwr package", {
  skip_if_not_installed("pwr")
  for (d in c(0.8, 1.33, 2)) {
    pl <- ss_guide_plan("rodents", "compare2", list(diff = d, sd = 1))
    expect_lte(abs(pl$n_unit - ceiling(pwr::pwr.t.test(d = d, power = 0.8)$n)), 1)
  }
  pa <- ss_guide_plan("rodents", "compare_k", list(means = "14, 11, 9", sd = 2.5))
  f <- sqrt(var(c(14, 11, 9)) * 2 / 3) / 2.5
  expect_equal(pa$n_unit, ceiling(pwr::pwr.anova.test(k = 3, f = f, power = 0.8)$n))
  pp <- ss_guide_plan("rodents", "prop2", list(p0 = 0.8, p1 = 0.3, m = 1))
  expect_lte(abs(pp$n_unit - ceiling(pwr::pwr.2p.test(h = pwr::ES.h(0.8, 0.3), power = 0.8)$n)), 2)
})
