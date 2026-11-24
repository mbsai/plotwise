for (f in list.files(file.path("..", "..", "R"), full.names = TRUE)) source(f)

messy <- function() data.frame(
  `Mouse ID` = sprintf("M%d", 1:10),
  Sex = c("Male", "male ", "Female", "female", "Male", "Female", "MALE", "Female", "Male", "Female"),
  Treatment = rep(c("Control", "Drug"), 5),
  `Weight (g)` = c("25,1", "27.3", "n/a", "24.8", "26 g", "28.0", "25.5", "<10", "26.2", "ND"),
  Glucose = c(5.1, 6.2, 5.8, 7.1, 5.0, 6.9, 5.3, 7.4, 5.6, 7.0),
  Responder = c("yes", "no", "no", "yes", "no", "yes", "no", "yes", "no", "yes"),
  Severity = c("mild", "severe", "none", "moderate", "mild", "severe", "none", "moderate", "mild", "severe"),
  Visit = c("2026-01-03", "2026-01-04", "2026-01-05", "2026-01-06", "2026-01-07", "2026-01-08", "2026-01-09", "2026-01-10", "2026-01-11", "2026-01-12"),
  Notes = c("ok", "clumped cells in well 3", "", "fine", "re-measured on day 2", "ok", "see notebook p.12", "ok", "tube cracked, re-run", "fine"),
  check.names = FALSE, stringsAsFactors = FALSE)

test_that("column types are detected", {
  p <- profile_dataset(messy())
  ty <- vapply(p, `[[`, "", "type")
  expect_equal(unname(ty), c("id", "binary", "binary", "number", "number", "binary", "ordinal", "date", "text"))
  expect_equal(p$Severity$order, c("none", "mild", "moderate", "severe"))
  expect_equal(p$Sex$levels, c("Male", "Female"))
  cnt <- profile_dataset(data.frame(`Colony count` = c(0, 3, 12, 5, 7), Score = c(1, 3, 2, 5, 4), check.names = FALSE))
  expect_equal(cnt$`Colony count`$type, "count"); expect_equal(cnt$Score$type, "ordinal")
  expect_equal(nrow(profile_table(p)), 9)
})

test_that("problem cells are found and fixed, with a log", {
  d <- messy(); p <- profile_dataset(d)
  kinds <- vapply(p$`Weight (g)`$problems, `[[`, "", "kind")
  expect_setequal(kinds, c("decimal_comma", "units", "censored", "below_lod", "missing_words"))
  expect_equal(p$Sex$problems[[1]]$kind, "case_variants"); expect_equal(p$Sex$problems[[1]]$n, 3)   # "male ", "female", "MALE" change
  fx <- default_fixes(p); af <- apply_fixes(d, p, fx)
  expect_equal(af$data$`Weight (g)`, c(25.1, 27.3, NA, 24.8, 26, 28, 25.5, NA, 26.2, NA))
  expect_setequal(unique(af$data$Sex), c("Male", "Female"))
  expect_true(all(c("Decimal commas read as points", "Units removed from cells", "Spelling variants merged") %in% af$log$Change))
  half <- fx; half$option[half$kind == "censored"] <- "half"
  expect_equal(apply_fixes(d, p, half)$data$`Weight (g)`[8], 5)
  # codes that may be categories are asked about, not fixed automatically
  b <- MASS::birthwt; pb <- profile_dataset(b)
  expect_true("coded_category" %in% vapply(pb$race$problems, `[[`, "", "kind"))
  expect_false("coded_category" %in% default_fixes(pb)$kind)
  pb2 <- set_column_type(pb, b, "race", "category"); expect_equal(pb2$race$type, "category"); expect_equal(pb2$race$levels, c("1", "2", "3"))
})

test_that("recommendations follow the types and roles, and build valid tables", {
  d <- apply_fixes(messy(), profile_dataset(messy()), default_fixes(profile_dataset(messy())))$data; p <- profile_dataset(d)
  run <- function(roles) { r <- recommend_dataset(d, p, roles); tb <- if (r$ready) build_from_dataset(d, p, roles, r); list(r = r, tb = tb) }
  x <- run(list(outcome = "Glucose", predictors = "Treatment", id = "Mouse ID"))
  expect_equal(x$r$key, "compare"); expect_equal(x$tb$type, "column"); expect_equal(names(x$tb$data), c("Control", "Drug"))
  expect_equal(advise(x$tb, "compare")$test, "welch_t")
  x <- run(list(outcome = "Responder", predictors = "Treatment"))
  expect_equal(x$r$key, "association"); expect_equal(x$tb$type, "contingency"); expect_equal(sum(as.matrix(x$tb$data[-1])), 10)
  x <- run(list(outcome = "Responder", predictors = "Glucose")); expect_equal(x$r$key, "roc"); expect_equal(x$tb$type, "column")
  x <- run(list(outcome = "Severity", predictors = "Treatment")); expect_equal(x$r$test, "mann_whitney")
  expect_equal(sort(unique(unlist(x$tb$data))), c(1, 2, 3, 4))              # ordered codes: none = 1 ... severe = 4
  x <- run(list(outcome = "Glucose", predictors = "Weight (g)")); expect_equal(x$r$key, "xy"); expect_equal(nrow(x$tb$data), 7)
  expect_match(paste(x$r$reasons, collapse = " "), "3 of 10 rows have a missing value")
  x <- run(list(outcome = "Glucose", predictors = c("Treatment", "Sex"))); expect_equal(x$r$key, "twoway"); expect_equal(x$tb$type, "grouped")
  x <- run(list(outcome = "Glucose", predictors = c("Treatment", "Weight (g)"))); expect_equal(x$r$key, "linear_regression"); expect_true(x$r$ready)
  x <- run(list(outcome = "Responder", predictors = c("Treatment", "Glucose"))); expect_equal(x$r$key, "logistic_regression")
  x <- run(list(outcome = "Notes", predictors = "Treatment")); expect_false(x$r$ready)
  x <- run(list(outcome = NULL, predictors = "Treatment")); expect_equal(x$r$key, "multivariable"); expect_equal(x$tb$type, "multivariable")
  expect_equal(guess_reference(c("Drug A", "Placebo", "Drug B")), "Placebo"); expect_equal(guess_reference(c("Low", "High")), "Low")
  expect_equal(guess_reference(c("2", "3", "1")), "1")
  # 3-category outcome with multiple predictors is flagged as not supported (not routed to binary logistic)
  d3 <- d; d3$Outcome3 <- rep(c("Low", "Med", "High"), length.out = nrow(d3)); p3 <- profile_dataset(d3)
  rmul <- recommend_dataset(d3, p3, list(outcome = "Outcome3", predictors = c("Treatment", "Glucose")))
  expect_false(rmul$ready); expect_equal(rmul$key, "multinomial")
  # ordinal outcome with multiple predictors recommends ordinal logistic regression
  rord <- recommend_dataset(d, p, list(outcome = "Severity", predictors = c("Treatment", "Glucose")))
  expect_equal(rord$key, "ordinal_regression")
  expect_equal(rord$test, "ordinal_reg")
  expect_true(rord$ready)
  # multivariable Cox regression, count regression, and paired ROC comparison alternative
  lg <- example_table("lung_cox")
  rlg <- recommend_dataset(lg$data, profile_dataset(lg$data), lg$roles)
  expect_equal(rlg$key, "cox_regression"); expect_equal(rlg$test, "multi_cox"); expect_true(rlg$ready)
  tlg <- build_from_dataset(lg$data, profile_dataset(lg$data), lg$roles, rlg)
  expect_equal(tlg$roles$time, "Days"); expect_equal(tlg$roles$event, "Event")
  qc <- example_table("quine_count")
  pqc <- set_column_type(profile_dataset(qc$data), qc$data, "Days absent", "count")
  rqc <- recommend_dataset(qc$data, pqc, qc$roles)
  expect_equal(rqc$key, "count_regression"); expect_equal(rqc$test, "negbin_reg"); expect_true(rqc$ready)
  br <- example_table("birthwt_reg"); br$roles$outcome <- "Low birth weight"
  rbr <- recommend_dataset(br$data, profile_dataset(br$data), br$roles)
  expect_equal(rbr$key, "logistic_regression")
  expect_true("roc_compare" %in% vapply(rbr$alternatives, `[[`, "", "test"))
})

test_that("an ID column decides independent, paired or nested", {
  set.seed(3)
  long <- data.frame(Patient = rep(sprintf("P%d", 1:6), each = 2), Time = rep(c("Before", "After"), 6), Score = round(rnorm(12, 50, 5), 1))
  p <- profile_dataset(long)
  r <- recommend_dataset(long, p, list(outcome = "Score", predictors = "Time", id = "Patient"))
  expect_match(paste(r$reasons, collapse = " "), "paired"); tb <- build_from_dataset(long, p, list(outcome = "Score", predictors = "Time", id = "Patient"), r)
  expect_true(tb$paired); expect_equal(nrow(tb$data), 6); expect_equal(names(tb$data), c("Before", "After"))
  cells <- data.frame(Mouse = rep(sprintf("m%d", 1:6), each = 5), Genotype = rep(c("WT", "KO"), each = 15), Length = round(rnorm(30, 40, 6), 1))
  pc <- profile_dataset(cells)
  rc <- recommend_dataset(cells, pc, list(outcome = "Length", predictors = "Genotype", id = "Mouse"))
  expect_equal(rc$table_type, "nested"); tbc <- build_from_dataset(cells, pc, list(outcome = "Length", predictors = "Genotype", id = "Mouse"), rc)
  expect_equal(tbc$type, "nested"); expect_equal(nested_counts(tbc)$Units, c(3L, 3L))
  expect_equal(id_structure(c("a", "b", "c")), "unique")
})

test_that("long and wide layouts convert both ways", {
  w <- data.frame(Mouse = c("A", "B", "C"), Sex = c("F", "M", "F"), `Day 0` = c(20, 21, 19), `Day 7` = c(22, 24, 21), `Day 14` = c(25, 27, 22), check.names = FALSE)
  expect_equal(suggest_long(w), c("Day 0", "Day 7", "Day 14"))
  l <- reshape_to_long(w, c("Mouse", "Sex"), c("Day 0", "Day 7", "Day 14"), "Day", "Weight")
  expect_equal(nrow(l), 9); expect_equal(l$Weight[1:3], c(20, 22, 25)); expect_equal(names(l), c("Mouse", "Sex", "Day", "Weight"))
  back <- reshape_to_wide(l, "Mouse", "Day", "Weight")
  expect_equal(back, w, ignore_attr = TRUE)
  dup <- rbind(l, data.frame(Mouse = "A", Sex = "F", Day = "Day 0", Weight = 30))
  expect_error(reshape_to_wide(dup, "Mouse", "Day", "Weight"), "more than one value")
  avg <- reshape_to_wide(dup, "Mouse", "Day", "Weight", summarise = "mean")
  expect_equal(avg$`Day 0`[1], 25); expect_equal(attr(avg, "averaged"), 1)
  # group/value long data (no ID) to one column per group, like a Column table
  gv <- data.frame(Group = c("a", "b", "a", "b", "a"), Value = 1:5)
  expect_equal(reshape_to_wide(gv, NULL, "Group", "Value"), data.frame(a = c(1, 3, 5), b = c(2, 4, NA)), ignore_attr = TRUE)
  expect_equal(suggest_long(data.frame(Before = 1:3, After = 4:6)), c("Before", "After"))
})

test_that("decision-map regression leaves run on their example, and assistant changes reach the record", {
  for (id in c("L_multireg", "L_logistic")) {
    n <- DTREE[[id]]; tb <- example_table(example_for_test(n$test, n$type))
    if (n$test == "logistic") { tb$roles$outcome <- "Low birth weight"; tb$reference[["Low birth weight"]] <- "Yes" }
    r <- run_analysis(tb, n$test)
    expect_equal(r$test, n$test); expect_true(nrow(r$main) > 1)
  }
  expect_true("multi" %in% vapply(DTREE$start$opts, `[[`, "", "to"))
  raw <- data.frame(ID = 1:12, Group = rep(c("ctrl", "trt"), 6), Weight = c("10", "11", "12,5", "13", "n/a", "15", "9", "12", "11", "14", "10", "16"))
  p <- profile_dataset(raw); af <- apply_fixes(raw, p, default_fixes(p)); p2 <- profile_dataset(af$data)
  rec <- recommend_dataset(af$data, p2, list(outcome = "Weight", predictors = "Group", id = "ID"))
  tb <- build_from_dataset(af$data, p2, list(outcome = "Weight", predictors = "Group", id = "ID"), rec); tb$prep_log <- af$log
  test <- if (is.na(rec$test %||% NA)) advise(tb, GOAL_FOR_TABLE[[tb$type]])$test else rec$test
  res <- run_analysis(tb, test)
  tr <- record_trail(tb, test, list(alpha = 0.05), res)
  expect_true(any(tr$Step == "Data preparation")); expect_true(any(grepl("Weight", tr$Detail[tr$Step == "Data preparation"])))
})

test_that("two factors with a repeated ID: routes to two-way RM/mixed ANOVA, sub-samples are averaged", {
  rm <- data.frame(Mouse = rep(1:6, each = 3), Treatment = rep(c("Control", "Drug"), each = 9), Day = rep(c("D0", "D7", "D14"), 6), W = 20 + (1:18) / 3)
  p <- profile_dataset(rm); ro <- list(outcome = "W", predictors = c("Treatment", "Day"), id = "Mouse")
  rec <- recommend_dataset(rm, p, ro)
  expect_true(rec$ready); expect_equal(rec$test, "twoway_rm"); expect_equal(rec$table_type, "grouped")
  tb_rm <- build_from_dataset(rm, p, ro, rec)
  expect_equal(tb_rm$type, "grouped"); expect_equal(ncol(tb_rm$data), 4); expect_true(isTRUE(tb_rm$paired))
  a <- rec$alternatives[[1]]; expect_equal(a$group, "Treatment")
  tb <- build_from_dataset(rm, p, ro, utils::modifyList(rec, a))
  expect_equal(tb$type, "nested"); expect_setequal(as.character(unique(nested_long(tb)$unit)), as.character(1:6))
  # sub-samples: 2 wells per mouse, each mouse in one Treatment x Sex cell
  ss <- data.frame(Mouse = rep(1:8, each = 2), Treatment = rep(c("C", "D"), each = 8), Sex = rep(rep(c("F", "M"), each = 4), 2), W = 1:16)
  p2 <- profile_dataset(ss); ro2 <- list(outcome = "W", predictors = c("Treatment", "Sex"), id = "Mouse")
  rec2 <- recommend_dataset(ss, p2, ro2); expect_true(rec2$ready); expect_equal(rec2$test, "twoway_anova")
  tb2 <- build_from_dataset(ss, p2, ro2, rec2); expect_equal(nrow(tb2$data), 8); expect_equal(tb2$data$W, tapply(ss$W, ss$Mouse, mean)[order(unique(ss$Mouse))], ignore_attr = TRUE)
})
