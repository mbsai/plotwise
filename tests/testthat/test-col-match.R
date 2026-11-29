# Flexible module tables (R/col_match.R): column operations, matching a lab's own column names
# to what an assay needs, and groups made of several columns.

DR_FUNS <- c(lifespan = "run_droso_lifespan", dam_ld_dd = "run_droso_dam", climbing = "run_droso_climbing", cafe = "run_droso_cafe",
             tmaze = "run_droso_tmaze", courtship = "run_droso_courtship", ccrt = "run_droso_ccrt", body_weight = "run_droso_weight",
             metabolites = "run_droso_metabolites", ymaze = "run_droso_ymaze", openfield = "run_droso_openfield", bang = "run_droso_bang",
             eye_score = "run_droso_eye", development = "run_droso_dev", fecundity = "run_droso_fecundity", smurf = "run_droso_smurf",
             cross_viability = "run_droso_viability", cross_recomb = "run_droso_recomb")

test_that("df_col_op inserts, removes and renames columns safely", {
  d <- data.frame(A = 1:2, B = c("x", "y"))
  r <- df_col_op(d, "insert_left", 1); expect_identical(names(r$data), c("New column", "A", "B")); expect_true(all(is.na(r$data[[1]])))
  r <- df_col_op(d, "insert_right", 2, "Sex"); expect_identical(names(r$data), c("A", "B", "Sex")); expect_identical(r$col, 3L)
  r2 <- df_col_op(r$data, "insert_right", 3, "Sex"); expect_identical(names(r2$data)[4], "Sex 2")
  r <- df_col_op(d, "remove", 1); expect_identical(names(r$data), "B")
  expect_false(df_col_op(data.frame(A = 1), "remove", 1)$changed)
  r <- df_col_op(d, "rename", 2, "Genotype"); expect_identical(names(r$data), c("A", "Genotype")); expect_identical(r$data$Genotype, d$B)
  expect_false(df_col_op(d, "rename", 2, "A")$changed)
  expect_false(df_col_op(d, "rename", 2, "  ")$changed)
  expect_false(df_col_op(d, "remove", 9)$changed)
})

test_that("assay schemas are read from every Drosophila analysis and fit its own example", {
  for (k in names(DR_FUNS)) {
    s <- assay_schema(DR_FUNS[[k]])
    expect_gt(nrow(s), 0)
    ex <- drosophila_example(k)
    g <- guess_col_map(ex, s)
    found <- vapply(s$role, function(r) nzchar(g[[r]]), TRUE)
    in_ex <- vapply(s$candidates, function(c) any(tolower(c) %in% tolower(names(ex))), TRUE)
    expect_identical(unname(found), unname(in_ex), info = k)                       # every role the example has is found
    expect_identical(apply_col_map(ex, s, g), as.data.frame(ex, check.names = FALSE, stringsAsFactors = FALSE), info = k)   # unchanged
  }
})

test_that("a lab's own headers give the same results as the template headers", {
  s <- assay_schema("run_droso_climbing")
  ex <- drosophila_example("climbing")
  lab <- ex; names(lab) <- c("Age (days)", "Line", "Vial no.", "No. passed", "Flies tested", "Height")[seq_along(lab)]
  g <- guess_col_map(lab, s)
  expect_identical(unname(unlist(g[c("Age_Days", "Group", "Vial", "Passed", "Total")])), c("Age (days)", "Line", "Vial no.", "No. passed", "Flies tested"))
  expect_equal(run_droso_climbing(apply_col_map(lab, s, g))$summary, run_droso_climbing(ex)$summary)

  s2 <- assay_schema("run_droso_weight"); ex2 <- drosophila_example("body_weight")
  lab2 <- ex2; names(lab2)[names(lab2) == "Group"] <- "Strain"
  expect_equal(run_droso_weight(apply_col_map(lab2, s2, guess_col_map(lab2, s2)))$summary, run_droso_weight(ex2)$summary)
})

test_that("the user's choice wins over a column that only looks right", {
  s <- assay_schema("run_droso_climbing")
  ex <- drosophila_example("climbing")
  ex$Total2 <- ex$Total * 2
  m <- guess_col_map(ex, s); m$Total <- "Total2"
  out <- apply_col_map(ex, s, m)
  expect_identical(out$Total, ex$Total2)
  expect_true("Total (not used)" %in% names(out))
  expect_identical(droso_pick_col(out, c("Total", "N")), "Total")
})

test_that("several columns can define the groups", {
  s <- assay_schema("run_droso_climbing")
  ex <- drosophila_example("climbing"); ex$Sex <- rep(c("Female", "Male"), length.out = nrow(ex))
  m <- guess_col_map(ex, s); m$Group <- c("Group", "Sex")
  out <- apply_col_map(ex, s, m)
  expect_identical(length(unique(out$Group)), length(unique(ex$Group)) * 2L)
  expect_true(all(grepl(" / ", out$Group)))
  expect_match(col_map_notes(s, m), "combinations of Group and Sex")
  r <- run_droso_climbing(out)
  expect_identical(length(unique(r$summary$Group)), 6L)

  cg <- combine_group_role(data.frame(G = c("a", "b"), S = c("F", "M")), list(group = c("G", "S")))
  expect_identical(cg$roles$group, "G × S"); expect_identical(cg$data[[cg$roles$group]], c("a / F", "b / M"))
  expect_null(combine_group_role(data.frame(G = 1), list(group = "G"))$note)
})

test_that("registry analyses accept groups made of two columns", {
  e <- ADV_METHODS$an_rotarod$example()
  d <- e$data; ids <- d[[e$roles$id]]; d$Sex <- ifelse(match(ids, unique(ids)) %% 2 == 0, "F", "M")   # one sex per animal
  r <- run_adv("an_rotarod", d, utils::modifyList(e$roles, list(group = c(e$roles$group, "Sex"))), list())
  expect_true(any(grepl("combinations of", r$notes)))
  one <- run_adv("an_rotarod", d, e$roles, e$opts %||% list())
  expect_false(any(grepl("combinations of", one$notes)))
})

test_that("enzyme-kinetics analyses get column matching too (by name and by position)", {
  bc <- c(bradford = "run_protein_assay", progress = "extract_initial_velocities", kinetics_mm = "run_enzyme_kinetics",
          tm_melt = "run_tm_melting", arrhenius = "run_arrhenius", debye = "run_debye")
  for (k in names(bc)) {
    s <- assay_schema(bc[[k]]); expect_gt(nrow(s), 0, label = k)
    ex <- biochem_example(k)
    expect_identical(apply_col_map(ex, s, guess_col_map(ex, s)), as.data.frame(ex, check.names = FALSE, stringsAsFactors = FALSE), info = k)
  }
  # melting curve typed with the signal first: matched by name and moved to where the analysis looks
  s <- assay_schema("run_tm_melting"); ex <- biochem_example("tm_melt")
  sw <- ex[, c(2, 1)]; names(sw) <- c("Fluorescence ratio", "Temp (C)")
  g <- guess_col_map(sw, s)
  expect_identical(g$temp_col, "Temp (C)"); expect_identical(g$resp_col, "Fluorescence ratio")
  expect_equal(run_tm_melting(apply_col_map(sw, s, g))$tm, run_tm_melting(ex)$tm)
  # kinetics with units in the header
  s <- assay_schema("run_enzyme_kinetics"); ex <- biochem_example("kinetics_mm")
  lab <- ex[, c(2, 3, 1, 4)]; names(lab)[3] <- "Substrate (mM)"
  expect_identical(guess_col_map(lab, s)$Substrate, "Substrate (mM)")
  expect_equal(run_enzyme_kinetics(apply_col_map(lab, s, guess_col_map(lab, s)))$params, run_enzyme_kinetics(ex)$params)
})

test_that("organism and advanced methods pre-fill their columns from the user's headers", {
  m <- ADV_METHODS$an_rotarod; e <- m$example()
  d <- e$data; names(d)[match(c(e$roles$id, e$roles$group, e$roles$latency), names(d))] <- c("Animal no.", "Genotype", "Latency to fall (s)")
  g <- guess_roles(d, m$roles)
  expect_identical(c(g$id, g$group, g$latency), c("Animal no.", "Genotype", "Latency to fall (s)"))
  m2 <- ADV_METHODS$an_bodyweight; e2 <- m2$example(); g2 <- guess_roles(e2$data, m2$roles)
  expect_identical(g2[c("id", "group", "time")], e2$roles[c("id", "group", "time")])
  for (r in m2$roles) if (!is.null(g2[[r$id]])) expect_true(g2[[r$id]] %in% adv_cols_for(e2$data, r$type))   # types respected
  expect_length(unique(unlist(g2)), length(unlist(g2)))                                                  # one column, one role
})
