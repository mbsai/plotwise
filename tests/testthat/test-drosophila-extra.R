for (f in list.files(file.path("..", "..", "R"), full.names = TRUE, pattern = "[.]R$")) if (!startsWith(basename(f), "._")) source(f)
options(plotwise.root = normalizePath(file.path("..", "..")))

test_that("body weight: per-fly weights, water content and tube-level tests", {
  d <- data.frame(Group = rep(c("C", "HS"), each = 3), Sex = "F", Tube = 1:6, Flies = 10, Wet_mg = c(10, 11, 10.5, 12, 12.5, 12.2), Dry_mg = c(3, 3.2, 3.1, 4, 4.1, 4.0))
  r <- run_droso_weight(d); expect_equal(r$data$Value, d$Wet_mg / 10 * 1000)
  expect_equal(r$tests$p_value, t.test(d$Wet_mg[4:6] * 100, d$Wet_mg[1:3] * 100)$p.value)
  w <- run_droso_weight(d, "water"); expect_equal(w$data$Value, 100 * (d$Wet_mg - d$Dry_mg) / d$Wet_mg)
  expect_error(run_droso_weight(d[, -6], "dry"), "Dry_mg")
  ex <- run_droso_weight(drosophila_example("body_weight")); expect_setequal(unique(ex$data$Facet), c("Female", "Male"))
  expect_equal(nrow(ex$tests), 2)                                   # one comparison per sex
  expect_s3_class(plot_droso_weight(ex), "ggplot")
})

test_that("metabolites: normalisation and per-assay comparisons", {
  ex <- drosophila_example("metabolites"); r <- run_droso_metabolites(ex)
  expect_equal(r$data$Value, ex$Amount_ug / ex$Protein_ug)
  expect_equal(nrow(r$tests), 4); expect_match(r$methods_text, "4 assays")
  expect_equal(run_droso_metabolites(ex, "fly")$data$Value, ex$Amount_ug / ex$Flies)
  expect_error(run_droso_metabolites(ex[, setdiff(names(ex), "Protein_ug")]), "Protein_ug")
  expect_s3_class(plot_droso_metabolites(r), "ggplot")
})

test_that("Y-maze: alternation counts triplets of three different arms", {
  d <- data.frame(Fly_ID = 1:5, Group = c("A", "A", "B", "B", "B"),
                  Arm_Sequence = c("ABCABAC", "A B C A", "ABABAB", "ACB", "abcbca"))
  r <- run_droso_ymaze(d, min_entries = 3)
  expect_equal(r$data$Value, c(80, 100, 0, 100, 50))              # ABC BCA CAB ABA BAC = 4/5; ABAB.. = 0; abcbca: abc bcb cbc bca = 2/4
  expect_equal(r$data$Entries, c(7, 4, 6, 3, 6))
  r5 <- run_droso_ymaze(d, min_entries = 5); expect_equal(nrow(r5$data), 3); expect_match(r5$methods_text, "excluded \\(2 fly")
  expect_error(run_droso_ymaze(data.frame(Group = "A", Arm_Sequence = c("ABCD", "ABC", "ABC", "ABC"))), "three arm labels")
  expect_s3_class(plot_droso_ymaze(run_droso_ymaze(drosophila_example("ymaze"))), "ggplot")
})

test_that("open field, bang sensitivity and eye score match base R", {
  of <- drosophila_example("openfield")
  expect_equal(run_droso_openfield(of, "speed")$data$Value, of$Distance_mm / of$Duration_s)
  expect_equal(run_droso_openfield(of, "centre")$data$Value, 100 * of$Centre_Time_s / of$Duration_s)
  bg <- drosophila_example("bang"); rb <- run_droso_bang(bg)
  expect_equal(rb$tests$Statistic[1], survival::survdiff(survival::Surv(Recovery_s, Recovered) ~ Group, bg)$chisq, tolerance = 1e-8)
  k <- rb$summary$Paralysed[2]; n <- rb$summary$n[2]
  expect_equal(rb$summary$Wilson_lo[2], 100 * prop.test(k, n, correct = FALSE)$conf.int[1], tolerance = 1e-8)
  ey <- drosophila_example("eye_score"); re <- run_droso_eye(ey)
  expect_equal(re$tests$p_value, kruskal.test(Eye_Score ~ factor(Group), ey)$p.value)
  expect_true(re$ordinal)
  for (p in list(plot_droso_openfield(run_droso_openfield(of)), plot_droso_bang(rb), plot_droso_eye(re))) expect_no_error(ggplot2::ggplotGrob(p))
  # group names containing dots survive the per-facet summary
  s <- droso_ci_summary(c(1, 2, 3, 4), c("v1.2", "v1.2", "B", "B"), c("F", "F", "F", "F")); expect_setequal(s$Group, c("v1.2", "B"))
  expect_true(all(c("tennessen2014", "lewis2017", "iyer2016", "kuebler_tanouye2000") %in% names(REFS)))
})
