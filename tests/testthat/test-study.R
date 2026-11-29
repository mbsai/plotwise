# Describing a study (R/study.R): guessing roles, reading the design back, design checks.

role_of <- function(g, col) g$role[g$column == col]
check_status <- function(ck, name) ck$status[ck$check == name]

test_that("roles are guessed for common lab layouts", {
  cl <- drosophila_example("climbing")
  g <- guess_study(cl)
  expect_identical(c(role_of(g, "Age_Days"), role_of(g, "Group"), role_of(g, "Vial"), role_of(g, "Passed"), role_of(g, "Total")),
                   c("repeated", "factor", "unit", "outcome", "total"))
  expect_identical(g$kind[g$column == "Passed"], "x_of_n"); expect_identical(g$partner[g$column == "Passed"], "Total")
  expect_true(attr(g, "unit_restart"))                                     # V1-V3 restart in every group

  bw <- ADV_METHODS$an_bodyweight$example()$data; g2 <- guess_study(bw)
  expect_identical(c(role_of(g2, "Mouse"), role_of(g2, "Group"), role_of(g2, "Day"), role_of(g2, "Weight (g)")), c("unit", "factor", "repeated", "outcome"))
  expect_false(attr(g2, "unit_restart"))

  nest <- data.frame(Genotype = rep(c("WT", "KO"), each = 30), Mouse = rep(paste0("M", 1:6), each = 10), Cell = rep(1:10, 6), Length = seq_len(60) / 7)
  g3 <- guess_study(nest)
  expect_identical(c(role_of(g3, "Mouse"), role_of(g3, "Cell"), role_of(g3, "Length")), c("unit", "subunit", "outcome"))

  sv <- data.frame(Treatment = rep(c("A", "B"), 10), Months = 1:20, Status = rep(0:1, 10))
  g4 <- guess_study(sv); expect_identical(g4$kind[g4$column == "Months"], "time_event"); expect_identical(role_of(g4, "Status"), "event")

  g5 <- guess_study(MASS::birthwt)                                           # wide data without a unit: one outcome guessed, the rest covariates
  expect_identical(sum(g5$role == "outcome"), 1L); expect_false("repeated" %in% g5$role)
})

test_that("the design is read back with units, not rows", {
  cl <- drosophila_example("climbing"); st <- new_study(guess_study(cl))
  s <- study_structure(cl, st)
  expect_identical(s$n_units, 9L); expect_identical(as.integer(s$per_cell), c(3L, 3L, 3L)); expect_identical(s$n_repeated, 6L)
  txt <- describe_study(cl, st, s)
  expect_true(any(grepl("9 vials; 3 per group", txt))); expect_true(any(grepl("6 values of Age_Days", txt)))
  st2 <- st; st2$unit_restart <- FALSE                                         # labels taken literally: V1 would be in every group
  s2 <- study_structure(cl, st2); expect_identical(s2$n_units, 3L); expect_identical(s2$within, "Group")
  lv <- study_levels(cl, st, s); expect_identical(vapply(lv, `[[`, "", "label"), c("Groups", "Unit", "Within each unit", "Measured"))
})

test_that("design checks catch the common mistakes", {
  conf <- data.frame(Group = rep(c("A", "B"), each = 6), Batch = rep(c("d1", "d2"), each = 6), Animal = 1:12, Y = 1:12 / 3)
  ck <- study_checks(conf, new_study(guess_study(conf)))
  expect_identical(check_status(ck, "Batch confounded"), "bad")

  few <- data.frame(Group = rep(c("A", "B"), each = 2), Animal = 1:4, Y = 1:4)
  expect_identical(check_status(study_checks(few, new_study(guess_study(few))), "Units per group"), "bad")

  ok <- data.frame(Group = rep(c("A", "B"), each = 8), Batch = rep(c("d1", "d2"), 8), Animal = 1:16, Y = 1:16)
  ck2 <- study_checks(ok, new_study(guess_study(ok)))
  expect_identical(check_status(ck2, "Units per group"), "ok"); expect_false(any(ck2$status == "bad"))

  bad_n <- data.frame(Group = rep(c("A", "B"), each = 4), Vial = 1:8, Passed = c(5, 6, 30, 4, 3, 2, 1, 0), Total = 25)
  expect_identical(check_status(study_checks(bad_n, new_study(guess_study(bad_n))), "Counts out of a total"), "bad")

  miss <- data.frame(Genotype = rep(c("WT", "KO", "WT"), each = 4), Sex = rep(c("F", "F", "M"), each = 4), Mouse = 1:12, Y = 1:12)
  expect_identical(check_status(study_checks(miss, new_study(guess_study(miss))), "Missing combinations"), "warn")

  lab <- data.frame(Group = c("A", "A", "B", "B", "A", "B"), Mouse = c(1, 1, 2, 2, 3, 3), Y = 1:6)   # mouse 3 in both groups only
  st <- new_study(guess_study(lab)); st$unit_restart <- FALSE
  expect_identical(check_status(study_checks(lab, st), "Labelling"), "bad")

  none <- data.frame(Group = rep(c("A", "B"), 5), Y = 1:10)
  expect_identical(check_status(study_checks(none, new_study(guess_study(none))), "Experimental unit"), "warn")
})

test_that("the study description is saved in .plotwise projects", {
  cl <- drosophila_example("climbing")
  tb <- list(type = "dataset", paired = FALSE, data = cl, roles = list(outcome = "Passed", predictors = "Group"))
  tb$study <- new_study(guess_study(cl), unit_name = "vial")
  out <- tempfile(fileext = ".plotwise")
  save_plotwise_project(out, list(tbl = tb))
  back <- load_plotwise_project(out)$tbl$study
  expect_identical(back$roles$role, tb$study$roles$role)
  expect_identical(back$roles$partner, tb$study$roles$partner)
  expect_identical(back$unit_name, "vial"); expect_true(back$unit_restart)
})

test_that("Plotwise table layouts give their known roles", {
  ox <- example_table("oxide"); g <- guess_study_tbl(ox); nm <- names(ox$data)
  expect_identical(g$role[match(nm, g$column)], c("factor", "unit", "outcome"))
  s <- study_structure(ox$data, new_study(g)); expect_identical(s$n_units, 8L)
  lu <- example_table("lung"); g2 <- guess_study_tbl(lu); expect_identical(g2$kind[1], "time_event"); expect_identical(g2$partner[1], names(lu$data)[2])
  bw <- example_table("birthwt_reg"); g3 <- guess_study_tbl(bw); expect_identical(g3$role[g3$column == bw$roles$outcome], "outcome")
})

test_that("repeated measures without a unit are flagged, not described", {
  d <- data.frame(Diet = rep(c("A", "B"), each = 6), Age = rep(c(0, 10, 21), 4), Y = 1:12)
  st <- new_study(study_roles_df(names(d), c("factor", "repeated", "outcome"), c(NA, NA, "number")))
  expect_identical(check_status(study_checks(d, st), "Repeated without a unit"), "bad")
  expect_true(any(grepl("no unit is chosen", describe_study(d, st))))
  expect_false("Within each unit" %in% vapply(study_levels(d, st), `[[`, "", "label"))
})
