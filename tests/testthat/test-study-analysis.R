# Analysis and graph chosen from the study description (R/study_analysis.R, R/study_plot.R),
# checked against direct fits with the established packages.

roles_study <- function(d, role, kind = NA, partner = NA, unit_restart = FALSE)
  new_study(study_roles_df(names(d), role, kind, partner), unit_restart = unit_restart)

run_script <- function(r) {                 # the exported script reproduces the fitted model
  e <- new.env(); old <- options(contrasts = c("contr.treatment", "contr.poly")); on.exit(options(old))
  utils::capture.output(eval(parse(text = study_script(NULL, r)), envir = e))
  e$fit
}

test_that("one value per unit: linear model equals ANOVA", {
  pg <- data.frame(Group = rep(c("ctrl", "trt1", "trt2"), each = 10), Weight = datasets::PlantGrowth$weight)
  r <- study_analyse(pg, roles_study(pg, c("factor", "outcome"), c(NA, "number")))[[1]]
  expect_identical(r$engine, "lm")
  expect_equal(r$tests$p_value[1], oneway.test(Weight ~ Group, pg, var.equal = TRUE)$p.value, tolerance = 1e-10)
  em <- emmeans::emmeans(lm(Weight ~ Group, pg), ~ Group)
  expect_equal(r$contrasts$means$emmean, summary(em)$emmean, tolerance = 1e-10)
  expect_equal(unname(coef(run_script(r))), unname(coef(r$fit)), tolerance = 1e-10)
})

test_that("repeated measures: linear mixed model equals a direct nlme fit", {
  ck <- example_table("chick_mixed"); st <- new_study(guess_study_tbl(ck))
  r <- study_analyse(ck$data, st)[[1]]
  expect_identical(r$engine, "lme")
  d <- ck$data; names(d) <- c("Diet", "Age", "W", "Chick")
  d$Diet <- factor(d$Diet); d$Age <- factor(d$Age, levels = unique(d$Age)); d$Chick <- factor(d$Chick)
  contrasts(d$Diet) <- contr.sum(2); contrasts(d$Age) <- contr.sum(3)
  m <- nlme::lme(W ~ Diet * Age, random = ~ 1 | Chick, data = d, method = "REML")
  a <- anova(m, type = "marginal")
  expect_equal(r$tests$Statistic, a$`F-value`[-1], tolerance = 1e-8)
  expect_equal(r$tests$p_value, a$`p-value`[-1], tolerance = 1e-8)
  expect_equal(unname(nlme::fixef(run_script(r))), unname(nlme::fixef(r$fit)), tolerance = 1e-8)
  expect_s3_class(study_plot(NULL, r), "ggplot")
})

test_that("sub-samples: one random intercept per unit, n = units", {
  ox <- example_table("oxide"); r <- study_analyse(ox$data, new_study(guess_study_tbl(ox)))[[1]]
  expect_identical(r$engine, "lme"); expect_identical(r$tests$df[1], "1, 6")       # 8 lots in 2 sources: 6 denominator df
})

test_that("x out of n: binomial mixed model equals a direct lme4 fit", {
  cl <- drosophila_example("climbing"); st <- new_study(guess_study(cl))
  r <- study_analyse(cl, st)[[1]]
  expect_identical(r$engine, "glmer"); expect_identical(r$kind, "x_of_n")
  d <- cl; d$unit <- factor(paste(d$Vial, d$Group)); d$Group <- factor(d$Group, levels = unique(d$Group))
  d$Age <- factor(d$Age_Days, levels = sort(unique(d$Age_Days)))
  contrasts(d$Group) <- contr.sum(3); contrasts(d$Age) <- contr.sum(6)
  m <- suppressMessages(lme4::glmer(cbind(Passed, Total - Passed) ~ Group * Age + (1 | unit), d, binomial, control = lme4::glmerControl(optimizer = "bobyqa")))
  expect_equal(r$tests$Statistic, as.data.frame(car::Anova(m, type = 3))$Chisq[-1], tolerance = 1e-4)
  expect_true(all(r$contrasts$means$prob >= 0 & r$contrasts$means$prob <= 1))
  expect_s3_class(study_plot(NULL, r), "ggplot")
})

test_that("x out of n with one row per unit: binomial or quasi-binomial glm", {
  set.seed(4); d <- data.frame(Group = rep(c("A", "B"), each = 8), Vial = 1:16, Total = 25)
  d$Passed <- rbinom(16, 25, ifelse(d$Group == "A", plogis(rnorm(16, 0.5, 1.2)), plogis(rnorm(16, -0.5, 1.2))))
  r <- study_analyse(d, roles_study(d, c("factor", "unit", "total", "outcome"), c(NA, NA, NA, "x_of_n"), c(NA, NA, NA, "Total")))[[1]]
  expect_true(r$engine %in% c("glm", "quasibinomial"))
  g <- glm(cbind(Passed, Total - Passed) ~ Group, d, family = if (r$engine == "glm") binomial else quasibinomial)
  expect_equal(unname(fitted(r$fit)), unname(fitted(g)), tolerance = 1e-8)                    # same model (contrast coding aside)
  if (r$engine == "quasibinomial") expect_true(any(grepl("quasi-binomial", r$notes)))
})

test_that("overdispersed counts switch to negative binomial", {
  set.seed(7); d <- data.frame(Group = rep(c("A", "B"), each = 20), Animal = 1:40)
  d$Count <- MASS::rnegbin(40, mu = ifelse(d$Group == "A", 5, 12), theta = 1.2)
  r <- study_analyse(d, roles_study(d, c("factor", "unit", "outcome"), c(NA, NA, "count")))[[1]]
  expect_identical(r$engine, "glm.nb")
  dd <- d; dd$Group <- factor(dd$Group); contrasts(dd$Group) <- contr.sum(2)
  nb <- MASS::glm.nb(Count ~ Group, dd)
  expect_equal(unname(coef(r$fit)), unname(coef(nb)), tolerance = 1e-6)
})

test_that("time to event: Cox model equals a direct survival fit; empty cells drop the interaction", {
  lu <- example_table("lung_cox"); r <- study_analyse(lu$data, new_study(guess_study_tbl(lu)))[[1]]
  expect_identical(r$engine, "coxph"); expect_true(any(grepl("main effects only", r$notes)))
  d <- lu$data; d$Sex <- factor(d$Sex, levels = unique(d$Sex)); d$ECOG <- factor(d$ECOG, levels = unique(d$ECOG[!is.na(d$ECOG)]))
  contrasts(d$Sex) <- contr.sum(2); contrasts(d$ECOG) <- contr.sum(nlevels(d$ECOG))
  cx <- survival::coxph(survival::Surv(Days, Event) ~ Sex + ECOG + Age + `Weight loss (lb)`, d)
  expect_equal(unname(coef(r$fit)), unname(coef(cx)), tolerance = 1e-6)
  expect_s3_class(study_plot(NULL, r), "ggplot")
})

test_that("blocks: fewer than 5 levels fixed, 5 or more random", {
  set.seed(2); d <- data.frame(Group = rep(c("A", "B"), 20), Batch = rep(paste0("b", 1:2), each = 20), Animal = 1:40, Y = rnorm(40))
  r <- study_analyse(d, roles_study(d, c("factor", "block", "unit", "outcome"), c(NA, NA, NA, "number")))[[1]]
  expect_identical(r$engine, "lm"); expect_true(any(grepl("as a fixed effect", r$reasons)))
  d$Batch <- rep(paste0("b", 1:5), each = 8)
  r2 <- study_analyse(d, roles_study(d, c("factor", "block", "unit", "outcome"), c(NA, NA, NA, "number")))[[1]]
  expect_true(r2$engine %in% c("lme", "lmer")); expect_true(any(grepl("as a random effect", r2$reasons)))
})

test_that("several outcomes are adjusted by Holm; unsupported designs explain why", {
  set.seed(3); d <- data.frame(Group = rep(c("A", "B"), each = 10), Animal = 1:20, Y1 = rnorm(20), Y2 = rnorm(20))
  res <- study_analyse(d, roles_study(d, c("factor", "unit", "outcome", "outcome"), c(NA, NA, "number", "number")))
  p <- vapply(res, `[[`, 0, "main_p"); expect_equal(unname(vapply(res, `[[`, 0, "main_p_holm")), unname(p.adjust(p, "holm")))
  o <- data.frame(Group = rep(c("A", "B"), each = 6), Mouse = rep(1:4, each = 3), Score = rep(1:3, 4))
  r <- study_analyse(o, roles_study(o, c("factor", "unit", "outcome"), c(NA, NA, "ordinal")))[[1]]
  expect_match(r$error, "ordinal mixed model")
})

test_that("methods text and record name the model and its reasons", {
  ck <- example_table("chick_mixed"); res <- study_analyse(ck$data, new_study(guess_study_tbl(ck)))
  rec <- study_record(ck$data, res)[[1]]
  expect_match(rec$methods, "linear mixed model"); expect_match(rec$methods, "Tukey")
  expect_true(all(c("pinheiro_bates", "matthews1990") %in% rec$refs)); expect_true(all(rec$refs %in% names(REFS)))
})
