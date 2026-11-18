for (f in list.files(file.path("..", "..", "R"), full.names = TRUE)) source(f)

LALONDE_COVS <- c("age", "educ", "race", "married", "nodegree", "re74", "re75")

test_that("matching reproduces MatchIt's nearest-neighbour method exactly", {
  skip_if_not_installed("MatchIt")
  L <- MatchIt::lalonde; L <- L[!duplicated(L[LALONDE_COVS]), ]   # no tied scores, so the matches are unique
  d <- L; d$treat <- as.character(d$treat)
  settings <- list(list(1, 0.2, FALSE, "largest"), list(2, 0.2, FALSE, "largest"), list(1, NULL, FALSE, "data"),
                   list(1, 0.1, TRUE, "largest"), list(3, 0.25, FALSE, "smallest"), list(2, NULL, TRUE, "largest"))
  for (a in settings) {
    mi <- suppressWarnings(MatchIt::matchit(treat ~ age + educ + race + married + nodegree + re74 + re75, data = L, distance = "glm",
                                            link = "linear.logit", ratio = a[[1]], caliper = a[[2]], replace = a[[3]], m.order = a[[4]]))
    r <- run_psm(d, list(treat = "treat", treated = "1", covs = LALONDE_COVS, outcome = "re78", ratio = a[[1]],
                         caliper = if (is.null(a[[2]])) NA else a[[2]], replace = a[[3]], order = a[[4]]))
    expect_equal(r$lp, unname(mi$distance), tolerance = 1e-8)
    expect_equal(r$weights, unname(mi$weights), tolerance = 1e-10)
    if (requireNamespace("sandwich", quietly = TRUE)) {
      md <- MatchIt::match.data(mi); f <- stats::lm(re78 ~ treat, md, weights = weights)
      V <- if (a[[3]]) sandwich::vcovHC(f, type = "HC1") else sandwich::vcovCL(f, cluster = ~subclass, type = "HC1")
      expect_equal(unname(r$effect$estimate), unname(stats::coef(f)[2]), tolerance = 1e-8)
      expect_equal(r$effect$se, sqrt(V[2, 2]), tolerance = 1e-8)
    }
  }
})

test_that("nearest-neighbour rules: caliper, no reuse without replacement, weights", {
  dist <- c(0, 0.1, 0.5, 2, 0.05, 0.12, 0.4, 4)
  t <- c(1, 1, 1, 1, 0, 0, 0, 0)
  m <- psm_nearest(dist, t, caliper = 0.3, order = "data")
  expect_equal(unname(m$match_matrix[, 1]), c(5L, 6L, 7L, NA))     # unit 4 has no control within 0.3
  expect_equal(m$weights, c(1, 1, 1, 0, 1, 1, 1, 0))
  r <- psm_nearest(dist, t, replace = TRUE, order = "data")
  expect_equal(unname(r$match_matrix[, 1]), c(5L, 6L, 7L, 7L))     # control 7 reused
  expect_equal(r$weights[5:8], c(1, 1, 2, 0) * 3 / 4)               # scaled to the number of controls used
  two <- psm_nearest(dist, t, ratio = 2, replace = TRUE, order = "data")
  expect_true(all(apply(two$match_matrix, 1, function(x) !anyDuplicated(x))))
})

test_that("balance: SMD with the pooled SD before matching as denominator", {
  d <- data.frame(T = rep(c("Yes", "No"), c(4, 6)), x = c(5, 6, 7, 8, 1, 2, 3, 4, 5, 9), g = c("a", "b", "a", "a", "b", "b", "b", "a", "b", "b"))
  r <- run_psm(d, list(treat = "T", covs = c("x", "g"), caliper = NA))
  b <- r$balance[r$balance$Covariate == "x", ]
  s <- sqrt((var(d$x[1:4]) + var(d$x[5:10])) / 2)
  expect_equal(b$`SMD before`, (mean(d$x[1:4]) - mean(d$x[5:10])) / s)
  expect_true("g: b" %in% r$balance$Covariate)        # two-level category shown once
  expect_equal(r$prep$treated, "Yes")
})

test_that("birth-weight example: smokers vs non-smokers", {
  covs <- c("Age", "Weight (lb)", "Race", "Previous premature labours", "Hypertension", "Uterine irritability", "Physician visits")
  r <- run_psm(psm_example(), list(treat = "Smoker", covs = covs, outcome = "Birth weight (g)"))
  expect_equal(r$n[["treated"]], 74); expect_equal(r$n[["control"]], 115)
  expect_lt(r$worst, max(abs(r$balance$`SMD before`)))          # matching improved balance
  expect_lt(r$effect$estimate, 0)                                 # smoking lowers birth weight
  expect_true(r$effect$lo < r$effect$estimate && r$effect$estimate < r$effect$hi)
  expect_match(psm_sentence(r), "matched"); expect_match(psm_methods_text(r), "caliper")
  rb <- run_psm(psm_example(), list(treat = "Smoker", covs = covs, outcome = "Low birth weight"))
  expect_equal(rb$outcome_type$type, "binary"); expect_equal(rb$outcome_type$event, "Yes")
  expect_match(psm_sentence(rb), "risk difference")
  for (p in list(psm_plot_love(r), psm_plot_ps(r))) expect_s3_class(ggplot2::ggplot_build(p), "ggplot_built")
})

test_that("problems are reported", {
  d <- psm_example()
  expect_error(run_psm(d, list(treat = "Race", covs = "Age")), "exactly two values")
  expect_error(run_psm(d, list(treat = "Smoker", covs = character())), "covariate")
  d$Age[1:3] <- NA
  r <- run_psm(d, list(treat = "Smoker", covs = c("Age", "Race")))
  expect_true(any(grepl("missing values", r$notes$text)))
  expect_equal(nrow(r$matched), 186)
  sep <- data.frame(T = rep(c(1, 0), each = 10), x = c(11:20, 1:10), z = stats::rnorm(20))
  expect_error(suppressWarnings(run_psm(sep, list(treat = "T", covs = c("x", "z")))), "Fewer than two treated")
})

test_that("optimal matching minimises the total distance (as MatchIt/optmatch), Mahalanobis and exact match MatchIt", {
  skip_if_not_installed("clue")
  set.seed(2); a <- matrix(stats::rexp(60 * 120), 60)
  x <- lsap_min(a); y <- as.integer(clue::solve_LSAP(a))
  expect_equal(sum(a[cbind(1:60, x)]), sum(a[cbind(1:60, y)])); expect_equal(anyDuplicated(x), 0)
  skip_if_not_installed("MatchIt"); skip_if_not_installed("optmatch")
  L <- MatchIt::lalonde; L <- L[!duplicated(L[LALONDE_COVS]), ]; d <- L; d$treat <- as.character(d$treat)
  f <- treat ~ age + educ + race + married + nodegree + re74 + re75
  for (k in 1:2) {
    mi <- MatchIt::matchit(f, data = L, method = "optimal", distance = "glm", link = "linear.logit", ratio = k)
    r <- run_psm(d, list(treat = "treat", treated = "1", covs = LALONDE_COVS, method = "optimal", ratio = k, caliper = NA))
    dl <- unname(mi$distance)
    tot <- function(mm) { ti <- as.integer(rownames(mm)); s <- 0; for (i in seq_along(ti)) for (cc in stats::na.omit(mm[i, ])) s <- s + abs(dl[ti[i]] - dl[cc]); s }
    mmi <- matrix(match(mi$match.matrix, rownames(L)), nrow(mi$match.matrix), dimnames = list(which(L$treat == 1), NULL))
    expect_equal(tot(r$match$match_matrix), tot(mmi), tolerance = 1e-6)        # optmatch rounds distances internally
    expect_lte(tot(r$match$match_matrix), tot(mmi) + 1e-9)
    expect_equal(sum(r$weights > 0), sum(mi$weights > 0))
  }
  mi <- MatchIt::matchit(f, data = L, distance = "glm", link = "linear.logit", mahvars = ~ age + educ + race + married + nodegree + re74 + re75, caliper = 0.2)
  r <- run_psm(d, list(treat = "treat", treated = "1", covs = LALONDE_COVS, distance = "mahalanobis", caliper = 0.2))
  expect_equal(r$weights, unname(mi$weights), tolerance = 1e-10)
  mi <- suppressWarnings(MatchIt::matchit(f, data = L, distance = "glm", link = "linear.logit", exact = ~ race + married, caliper = 0.2))
  r <- run_psm(d, list(treat = "treat", treated = "1", covs = LALONDE_COVS, exact = c("race", "married"), caliper = 0.2))
  expect_equal(r$weights, unname(mi$weights), tolerance = 1e-10)
  expect_true(all(r$matched$race[r$matched$`Matched set` %in% 1:5] == ave(r$matched$race[r$matched$`Matched set` %in% 1:5], r$matched$`Matched set`[r$matched$`Matched set` %in% 1:5], FUN = function(v) v[1])))
})

test_that("optimal matching on the example ignores the caliper and says so", {
  covs <- c("Age", "Weight (lb)", "Race", "Previous premature labours", "Hypertension", "Uterine irritability", "Physician visits")
  r <- run_psm(psm_example(), list(treat = "Smoker", covs = covs, outcome = "Birth weight (g)", method = "optimal"))
  expect_equal(r$n[["treated_matched"]], 74)
  expect_true(any(grepl("no caliper", r$notes$text)))
  expect_match(psm_methods_text(r), "optimal matching")
})

test_that("PSM graphs follow the Graph-page settings (colours, patterns, titles)", {
  covs <- c("Age", "Weight (lb)", "Race", "Hypertension")
  r <- run_psm(psm_example(), list(treat = "Smoker", covs = covs))
  h <- psm_plot_ps(r, list(colors = c("#0000FF", "#FF0000"), fill_style = "pattern", patterns = c("dots", "crosshatch"), outline_mode = "black", x_title = "PS"))
  fv <- h$scales$get_scales("fill")$palette(2); expect_true(all(vapply(fv, function(f) inherits(f, "GridPattern"), TRUE))); expect_equal(h$labels$x, "PS")
  h2 <- psm_plot_ps(r, list(colors = c("#0000FF", "#FF0000")))
  pal <- h2$scales$get_scales("fill")$palette(2); expect_equal(unname(pal[grepl("^Control", names(pal))]), "#0000FF")
  l <- psm_plot_love(r, list(colors = c("#123456", "#654321"), x_title = "|SMD|"))
  expect_equal(unname(l$scales$get_scales("colour")$palette(2)), c("#123456", "#654321")); expect_equal(l$labels$x, "|SMD|")
  f <- tempfile(fileext = ".png"); expect_no_error(ggplot2::ggsave(f, h, width = 6, height = 3, dpi = 50))
  expect_equal(length(style_panels("psl_", module = TRUE, bars = FALSE, sig = FALSE)), 5)
  expect_false(grepl("psl_fill_style", as.character(htmltools::tagList(style_panels("psl_", module = TRUE, bars = FALSE)))))
})

test_that("module graph helpers exist and build their controls", {
  expect_true(exists("module_style_ui") && exists("module_style_server"))
  h <- as.character(module_style_ui("psh_", bars = TRUE))
  expect_true(grepl("psh_fill_style", h)); expect_true(grepl("psh_colour_pickers", h))
  expect_false(grepl("psh_sig_size", h))
})
