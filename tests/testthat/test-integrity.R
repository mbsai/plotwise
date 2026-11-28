for (f in list.files(file.path("..", "..", "R"), full.names = TRUE)) source(f)

wide <- data.frame(ID = sprintf("P%02d", 1:6), Group = rep(c("Control", "Drug"), 3),
                   Baseline = c(120, 135, 115, NA, 128, 131), Month1 = c(110, 128, 112, 118, 120, 125),
                   stringsAsFactors = FALSE)

test_that("wide to long keeps every unit and value and flags repeated observations", {
  l <- reshape_to_long(wide, c("ID", "Group"), c("Baseline", "Month1"), "Visit", "Value")
  ch <- transform_check(wide, l, "long", id_cols = "ID", value_cols = c("Baseline", "Month1"), values_to = "Value", names_to = "Visit")
  t <- ch$table
  expect_equal(t$After[t$Check == "Units (ID)"], "6")
  expect_equal(t$Status[t$Check == "Measured values (non-missing)"], "ok")
  expect_equal(t$Before[t$Check == "Missing measurements"], t$After[t$Check == "Missing measurements"])
  expect_equal(t$After[grepl("^Duplicate", t$Check)], "0")
  expect_equal(ch$status, "ok")
  expect_match(ch$notes, "12 rows are repeated observations of 6 units", fixed = TRUE)
  expect_match(transform_check_summary(ch), "Checks passed")
  # a broken reshape (a value altered) is caught
  l2 <- l; l2$Value[1] <- 999
  expect_equal(transform_check(wide, l2, "long", "ID", c("Baseline", "Month1"), "Value", names_to = "Visit")$status, "warn")
})

test_that("long to wide with averaging is flagged as a decision", {
  l <- reshape_to_long(wide, c("ID", "Group"), c("Baseline", "Month1"), "Visit", "Value")
  dbl <- rbind(l, transform(l, Value = Value + 1))
  w <- reshape_to_wide(dbl, "ID", "Visit", "Value", "mean")
  ch <- transform_check(dbl, w, "wide", id_cols = "ID", values_from = "Value", names_from = "Visit")
  expect_equal(ch$status, "warn")
  expect_match(ch$table$Note[ch$table$Check == "Measured values (non-missing)"], "averaged")
  expect_match(paste(ch$notes, collapse = " "), "technical replicates")
  # no averaging: values kept
  w1 <- reshape_to_wide(l, "ID", "Visit", "Value")
  expect_equal(transform_check(l, w1, "wide", "ID", values_from = "Value")$status, "ok")
})

test_that("cleaning that removes rows reports units lost and uneven removal by group", {
  d <- wide[!(wide$Group == "Control" & is.na(wide$Baseline) | wide$ID %in% c("P01", "P03")), ]
  ch <- transform_check(wide, d, "clean", id_cols = "ID")
  t <- ch$table
  expect_equal(t$Status[t$Check == "Rows"], "warn")
  expect_match(t$Note[t$Check == "Units (ID)"], "2 units no longer in the data")
  expect_true("Rows removed by Group" %in% t$Check)
  expect_equal(t$Status[t$Check == "Rows removed by Group"], "warn")      # 2 of 3 controls vs 0 of 3 drug
  # cell-level cleaning: same rows, codes to missing
  d2 <- wide; d2$Baseline[2] <- NA
  t2 <- transform_check(wide, d2, "clean")$table
  expect_equal(t2$After[t2$Check == "Cells changed"], "1")
  expect_equal(t2$Status[t2$Check == "Numeric values (non-missing)"], "info")
  expect_equal(transform_check(wide, wide, "clean")$status, "ok")
})

test_that("decision topics have valid references and match free text", {
  for (k in names(DECISION_TOPICS)) {
    t <- DECISION_TOPICS[[k]]
    expect_true(all(t$refs %in% names(REFS)), info = k)
    expect_true(all(c("title", "keywords", "why", "instead", "where") %in% names(t)), info = k)
    expect_true(nzchar(decision_where_label(t$where)) || t$where == "none", info = k)
  }
  expect_equal(decision_topics_match("How do I remove outliers?"), "outliers")
  expect_true("missing" %in% decision_topics_match("impute"))
  expect_true("normalise" %in% decision_topics_match("normalize"))
  expect_length(decision_topics_match("ab"), 0)
  ch <- decision_choices(); expect_true(all(startsWith(ch, "dec:"))); expect_length(ch, length(DECISION_TOPICS))
})

test_that("methods text has no observed numbers; results text has them", {
  t <- sample_table("column"); r <- run_analysis(t, "anova")
  rec <- analysis_record(t, "anova", list(alpha = 0.05), r)
  expect_false(grepl("p = 0", rec$methods, fixed = TRUE))
  expect_false(grepl("n = ", rec$methods, fixed = TRUE))
  expect_match(rec$methods, "normality of residuals (Shapiro-Wilk)", fixed = TRUE)
  expect_match(rec$methods, "significance level of 0.05", fixed = TRUE)
  expect_match(rec$results, "Shapiro-Wilk p = ", fixed = TRUE)
  expect_match(rec$results, "Control n = 8", fixed = TRUE)
  expect_match(rec$results, r$report, fixed = TRUE)
  expect_match(record_text(rec), "RESULTS (observed values", fixed = TRUE)
  expect_identical(tolower_first(c("Kruskal-Wallis test", "One-way ANOVA", "Welch's ANOVA")), c("Kruskal-Wallis test", "one-way ANOVA", "Welch's ANOVA"))
})

test_that("combined methods write shared sentences once and flag analyses on the same data", {
  t <- sample_table("column"); t2 <- example_table("oxide")
  part <- function(tb, test) { r <- run_analysis(tb, test); x <- analysis_record(tb, test, list(alpha = 0.05), r)$parts; x$data_key <- data_key(tb); x }
  one <- combined_methods(list(part(t, "anova")))
  expect_false(grepl("same data set", one))
  e <- list(part(t, "anova"), part(t, "kruskal"), part(t2, "welch_t"))
  m <- combined_methods(e)
  expect_equal(lengths(regmatches(m, gregexpr("significance level of 0.05", m, fixed = TRUE))), 1L)
  expect_equal(lengths(regmatches(m, gregexpr("Analyses were performed in Plotwise", m, fixed = TRUE))), 1L)
  expect_match(m, "one-way ANOVA", fixed = TRUE); expect_match(m, "Kruskal-Wallis", fixed = TRUE); expect_match(m, "Welch", fixed = TRUE)
  expect_match(m, "2 analyses were performed on the same data set", fixed = TRUE)
  expect_match(m, "n refers to lots", fixed = TRUE)
  expect_match(m, "rstatix", fixed = TRUE)
  expect_false(grepl("p = 0", m, fixed = TRUE))
  expect_identical(data_key(t), data_key(t)); expect_false(identical(data_key(t), data_key(t2)))
  expect_equal(combined_methods(list()), "")
})
