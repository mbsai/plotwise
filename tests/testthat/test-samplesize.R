for (f in list.files(file.path("..", "..", "R"), full.names = TRUE)) source(f)

# Reference values come from Arifin's own JavaScript (see fixtures/arifin_reference.json)
ref <- jsonlite::fromJSON(file.path("fixtures", "arifin_reference.json"), simplifyVector = FALSE)
T_ <- function(alpha, power, dropout) list(alpha = alpha, power = power, dropout = dropout)
E_ <- function(conf, dropout) list(conf = conf, dropout = dropout)
run <- function(id, ...) ss_calc(id, utils::modifyList(list(...)[[2]], list(...)[[1]]))
chk_single <- function(r, ref_n, ref_drop) { expect_equal(r$total, ref_n); expect_equal(r$total_drop, ref_drop) }

test_that("estimation designs match Arifin's calculator", {
  chk_single(run("one_mean", list(sd = 10, precision = 2), E_(0.95, 10)), 97, 108)
  chk_single(run("one_mean", list(sd = 3.2, precision = 0.5), E_(0.99, 0)), 272, 272)
  chk_single(run("one_prop", list(p = 0.5, precision = 0.05), E_(0.95, 10)), 385, 428)
  chk_single(run("one_prop", list(p = 0.2, precision = 0.03), E_(0.90, 5)), 481, 507)
  chk_single(run("corr_est", list(r = 0.5, precision = 0.1), E_(0.95, 10)), 219, 244)
  chk_single(run("corr_est", list(r = 0.8, precision = 0.05), E_(0.99, 0)), 349, 349)
  s <- run("snsp", list(sn = 0.9, sp = 0.85, prev = 0.2, precision = 0.05), E_(0.95, 10))
  chk_single(s, 692, 769); expect_equal(c(s$extra$n_sens, s$extra$n_spec), c(692, 245))
  chk_single(run("snsp", list(sn = 0.8, sp = 0.95, prev = 0.1, precision = 0.07), E_(0.90, 0)), 884, 884)
  chk_single(run("auroc_est", list(A = 0.8, prev = 0.5, precision = 0.05), E_(0.95, 10)), 492, 547)
  chk_single(run("auroc_est", list(A = 0.9, prev = 0.3, precision = 0.03), E_(0.95, 0)), 1284, 1284)
  chk_single(run("icc_est", list(icc = 0.8, precision = 0.1, raters = 2), E_(0.95, 10)), 51, 57)
  chk_single(run("icc_est", list(icc = 0.7, precision = 0.05, raters = 3), E_(0.95, 0)), 267, 267)
  chk_single(run("kappa_est", list(k = 0.6, precision = 0.1, p = 0.3), E_(0.95, 10)), 296, 329)
  chk_single(run("kappa_est", list(k = 0.8, precision = 0.05, p = 0.4), E_(0.95, 0)), 578, 578)
  chk_single(run("alpha_est", list(a = 0.8, precision = 0.05, items = 10), E_(0.95, 10)), 142, 158)
  chk_single(run("alpha_est", list(a = 0.7, precision = 0.1, items = 6), E_(0.95, 0)), 89, 89)
})

test_that("hypothesis-testing designs match Arifin's calculator", {
  r <- run("two_means", list(sd = 10, diff = 5, m = 1), T_(0.05, 0.8, 10))
  expect_equal(unlist(r$groups, use.names = FALSE), c(64, 64)); expect_equal(unlist(r$groups_drop, use.names = FALSE), c(72, 72)); expect_equal(r$total_drop, 144)
  r <- run("two_means", list(sd = 4.5, diff = 3, m = 2), T_(0.01, 0.9, 15))
  expect_equal(unlist(r$groups, use.names = FALSE), c(52, 104)); expect_equal(r$total_drop, 185)
  chk_single(run("paired", list(diff = 5, sd_d = 10), T_(0.05, 0.8, 10)), 32, 36)
  chk_single(run("paired", list(diff = 2.5, sd_d = 7.3), T_(0.05, 0.9, 0)), 90, 90)
  # SD of differences from pre/post SDs and their correlation
  r <- run("paired", list(diff = 5, sd_d = NA, sd_pre = 12, sd_post = 14, r_prepost = 0.6), T_(0.05, 0.8, 0))
  expect_equal(round(r$extra$sd_d, 3), 11.764)
  r <- run("rm", list(sd = 10, diff = 5, r = 3, rho = 0.5, base = 0), T_(0.05, 0.8, 10)); expect_equal(c(r$groups[[1]], r$groups_drop[[1]]), c(43, 48))
  r <- run("rm", list(sd = 10, diff = 5, r = 4, rho = 0.6, base = 1), T_(0.05, 0.9, 0)); expect_equal(r$groups[[1]], 32)
  r <- run("two_props", list(p0 = 0.3, p1 = 0.5, m = 1), T_(0.05, 0.8, 10)); expect_equal(c(r$total, r$total_drop), c(186, 208))
  r <- run("two_props", list(p0 = 0.1, p1 = 0.25, m = 3), T_(0.05, 0.9, 0)); expect_equal(unlist(r$groups, use.names = FALSE), c(83, 249))
  chk_single(run("mcnemar", list(p0 = 0.3, p1 = 0.5), T_(0.05, 0.8, 10)), 96, 107)
  chk_single(run("mcnemar", list(p0 = 0.2, p1 = 0.35), T_(0.01, 0.9, 0)), 267, 267)
  chk_single(run("corr_test", list(r = 0.3), T_(0.05, 0.8, 10)), 84, 94)
  chk_single(run("corr_test", list(r = 0.6), T_(0.01, 0.9, 0)), 34, 34)
  chk_single(run("auroc_test", list(A0 = 0.5, A = 0.75, prev = 0.5), T_(0.05, 0.8, 10)), 58, 65)
  chk_single(run("auroc_test", list(A0 = 0.7, A = 0.85, prev = 0.2), T_(0.05, 0.9, 0)), 410, 410)
  chk_single(run("icc_test", list(icc0 = 0.6, icc1 = 0.8, raters = 2), T_(0.05, 0.8, 10)), 49, 55)
  chk_single(run("icc_test", list(icc0 = 0.5, icc1 = 0.7, raters = 3), T_(0.05, 0.9, 0)), 67, 67)
  chk_single(run("kappa_test", list(k0 = 0.4, k1 = 0.6, p = 0.3), T_(0.05, 0.8, 10)), 191, 213)
  chk_single(run("kappa_test", list(k0 = 0.6, k1 = 0.8, p = 0.5), T_(0.05, 0.9, 0)), 169, 169)
  chk_single(run("alpha_test", list(a0 = 0.7, a1 = 0.8, items = 10), T_(0.05, 0.8, 10)), 109, 122)
  chk_single(run("alpha_test", list(a0 = 0.6, a1 = 0.75, items = 5), T_(0.05, 0.9, 0)), 121, 121)
})

test_that("rule-based designs match Arifin's calculator", {
  r <- run("logistic", list(k = 3, epv = 10, p = 0.3), list(dropout = 10)); expect_equal(c(r$extra$events, r$total, r$total_drop), c(40, 134, 149))
  r <- run("logistic", list(k = 5, epv = 15, p = 0.7), list(dropout = 0)); expect_equal(c(r$extra$events, r$total), c(90, 300))
  r <- run("cox", list(k = 3, epv = 10, p = 0.3), list(dropout = 10)); expect_equal(c(r$total, r$total_drop), c(134, 149))
  r <- run("cox", list(k = 6, epv = 20, p = 0.45), list(dropout = 0)); expect_equal(r$total, 312)
  an <- function(k, r, s) run("animal", list(k = k, r = r, sacrifice = s), list(dropout = 0))$extra
  a <- an(4, 1, 0); expect_equal(c(a$nmin, a$nmax, a$Nmin, a$Nmax), c(4, 6, 16, 24))
  a <- an(1, 4, 0); expect_equal(c(a$nmin, a$nmax, a$Nmin, a$Nmax), c(5, 7, 5, 7))
  a <- an(3, 3, 1); expect_equal(c(a$nmin, a$nmax, a$Nmin, a$Nmax), c(3, 3, 27, 27))
  a <- an(2, 1, 1); expect_equal(c(a$nmin, a$nmax, a$Nmin, a$Nmax), c(6, 11, 12, 22))
})

test_that("power for a given n inverts the sample-size formula", {
  p <- list(sd = 10, diff = 5, m = 1, alpha = 0.05, power = 0.8, dropout = 0)
  n <- ss_calc("two_means", p)$groups[[1]]
  pw <- ss_calc("two_means", utils::modifyList(p, list(n = n)), "power")$power
  expect_gte(pw, 0.8); expect_lt(pw, 0.82)
  expect_null(ss_check("two_means", p))
  expect_match(ss_check("two_means", utils::modifyList(p, list(diff = 0))), "nothing to detect")
})

test_that("every design runs with its default inputs", {
  for (id in names(SS_DESIGNS)) {
    d <- SS_DESIGNS[[id]]
    p <- stats::setNames(lapply(d$inputs, `[[`, "value"), vapply(d$inputs, `[[`, "", "id"))
    if (!is.null(p$means)) p$means <- as.numeric(strsplit(p$means, ",")[[1]])
    p <- c(p, list(alpha = 0.05, power = 0.8, conf = 0.95, dropout = 10))
    expect_null(ss_check(id, p))
    r <- ss_calc(id, p)
    expect_gt(r$total, 0); expect_true(nzchar(r$sentence))
  }
})
