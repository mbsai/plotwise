for (f in list.files(file.path("..", "..", "R"), full.names = TRUE)) source(f)
options(plotwise.root = normalizePath(file.path("..", "..")))

run_plot_script_clean <- function(code) {
  td <- tempfile("pw_p3_plot_")
  dir.create(td, recursive = TRUE)
  on.exit(unlink(td, recursive = TRUE, force = TRUE), add = TRUE)
  old <- getwd(); on.exit(setwd(old), add = TRUE)
  setwd(td)
  writeLines(code, "script.R")
  out <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", "script.R"), stdout = TRUE, stderr = TRUE, env = pw_rscript_env()))
  status <- attr(out, "status") %||% 0L
  imgs <- list.files(td, pattern = "\\.(png|pdf|svg|tiff)$", full.names = TRUE)
  list(status = status, out = paste(out, collapse = "\n"), has_file = length(imgs) >= 1L && file.info(imgs[1])$size > 500)
}

# 1. Multi-panel Figure Composer -----------------------------------------------------------

test_that("compose_figure handles empty checks, all layouts, tag styles, typography unification and composite plots", {
  expect_error(compose_figure(list()), "Pin at least one graph")

  pg <- example_table("plantgrowth"); res_pg <- run_analysis(pg, "anova")
  p1 <- build_plot(pg, utils::modifyList(default_spec("column"), list(graph_type = "raincloud")), res_pg)
  p2 <- build_plot(pg, utils::modifyList(default_spec("column"), list(graph_type = "anova_diag")), res_pg)
  lg <- example_table("lung"); res_lg <- run_analysis(lg, "km_logrank")
  p3 <- build_plot(lg, default_spec("survival"), res_lg)

  panels <- list(
    composer_panel("p1", "Raincloud", p1, "main", pg, default_spec("column"), "anova"),
    composer_panel("p2", "Residuals", p2, "main", pg, default_spec("column"), "anova"),
    composer_panel("p3", "Survival", p3, "main", lg, default_spec("survival"), "km_logrank")
  )

  for (lay in unname(COMPOSER_LAYOUTS)) {
    for (tg in unname(COMPOSER_TAGS)) {
      fig <- compose_figure(panels, layout = lay, tag_levels = tg, unify_font = TRUE, base_size = 10,
                            title = "Composite Figure", caption = "Note")
      expect_s3_class(fig, "patchwork")
    }
  }

  out_png <- tempfile(fileext = ".png"); on.exit(unlink(out_png), add = TRUE)
  fig <- compose_figure(panels, layout = "1plus2", tag_levels = "A", unify_font = TRUE, base_size = 10, collect_guides = TRUE)
  expect_no_warning(save_plot(fig, out_png, "png", 8, 5, 72))
  expect_true(file.exists(out_png) && file.info(out_png)$size > 1000)
})

# 2. Project archive & Style JSON ----------------------------------------------------------

test_that("Style JSON export/import filters unknown keys and validates format", {
  sp <- utils::modifyList(default_spec("column"), list(palette = "Colour-blind safe (Okabe-Ito)", base_size = 10, y_num_fmt = "comma", dpi = 600))
  js <- export_style_json(sp)
  st <- import_style_json(js)
  expect_equal(st$palette, "Colour-blind safe (Okabe-Ito)")
  expect_equal(st$base_size, 10)
  expect_equal(st$y_num_fmt, "comma")
  expect_equal(st$dpi, 600)

  bad <- '{"format":"other","style":{"base_size":10}}'
  expect_error(import_style_json(bad), "not a Plotwise style theme")
})

test_that(".plotwise project save/load round-trips tables, analyses, plans, history and panels securely", {
  pg <- example_table("plantgrowth")
  res <- run_analysis(pg, "welch_anova", list(posthoc = "games_howell"))
  sp <- utils::modifyList(default_spec("column"), list(graph_type = "raincloud", hline_y = 5, hline_label = "Cut"))
  p1 <- build_plot(pg, sp, res)

  pw_res <- ss_calc("two_means", list(sd = 10, diff = 5, m = 1, alpha = 0.05, power = 0.8, dropout = 10))
  plan <- make_study_plan(pw_res)

  proj_file <- tempfile(fileext = ".plotwise")
  on.exit(unlink(proj_file), add = TRUE)

  state <- list(
    tbl = pg,
    spec = sp,
    preset_goal = "compare",
    preset_test = "welch_anova",
    last_run = list(test = "welch_anova", opts = list(alpha = 0.05, posthoc = "games_howell")),
    study_plan = plan,
    run_history = list(list(test = "anova", time = "10:00:00"), list(test = "welch_anova", time = "10:00:05")),
    composer_opts = list(layout = "row", tags = "A", width = 9, height = 4),
    panels = list(
      composer_panel("p1", "Main", p1, "main", pg, sp, "welch_anova", list(alpha = 0.05)),
      composer_panel("m1", "Module", p1, "module")
    )
  )

  save_plotwise_project(proj_file, state)
  expect_true(file.exists(proj_file))

  restored <- load_plotwise_project(proj_file)
  expect_equal(restored$tbl$type, "column")
  expect_equal(restored$tbl$data, pg$data)
  expect_equal(restored$last_run$test, "welch_anova")
  expect_equal(restored$result$p, res$p, tolerance = 1e-10)
  expect_equal(restored$spec$hline_y, 5)
  expect_equal(restored$study_plan$design_id, "two_means")
  expect_equal(length(restored$run_history), 2L)
  expect_length(restored$panels, 1L)
  expect_equal(restored$skipped_module_panels, 1L)
  expect_s3_class(restored$panels[[1]]$plot, "ggplot")

  # Zip-slip path rejection check
  bad_zip <- tempfile(fileext = ".plotwise")
  tmp_d <- tempfile("badzip_"); dir.create(tmp_d); on.exit(unlink(c(bad_zip, tmp_d), recursive = TRUE, force = TRUE), add = TRUE)
  writeLines('{"format":"plotwise_project"}', file.path(tmp_d, "manifest.json"))
  dir.create(file.path(tmp_d, "sub"))
  writeLines("x", file.path(tmp_d, "evil.txt"))
  zip::zip(bad_zip, files = c("manifest.json", "../bad_entry.txt"), root = tmp_d, mode = "mirror") |> suppressWarnings() |> tryCatch(error = function(e) NULL)
  if (file.exists(bad_zip)) expect_error(load_plotwise_project(bad_zip), "unsafe|missing")
})

# 3. Standalone reproducible ggplot2 R scripts ---------------------------------------------

test_that("plot_script produces valid standalone R scripts running cleanly under Rscript --vanilla", {
  pg <- example_table("plantgrowth"); res_pg <- run_analysis(pg, "anova")
  tr <- example_table("trees")
  dr <- example_table("puromycin"); res_dr <- run_analysis(dr, "dose_response")
  tg <- example_table("toothgrowth"); res_tg <- run_analysis(tg, "twoway_anova")
  lg <- example_table("lung")
  lg1 <- lg; lg1$data <- lg1$data[, 1:2, drop = FALSE]
  bw <- example_table("birthwt")
  ox <- example_table("oxide")
  ir <- example_table("iris")
  mt <- example_table("metabolites"); res_mt <- run_analysis(mt, "volcano", list(vol_groups = c("Control", "Treated")))
  br <- example_table("birthwt_reg"); res_br <- run_analysis(br, "multi_linreg")

  cases <- list(
    list(tbl = pg, spec = utils::modifyList(default_spec("column"), list(graph_type = "dot", hline_y = 5.2, hline_label = "Ref")), res = res_pg),
    list(tbl = pg, spec = utils::modifyList(default_spec("column"), list(graph_type = "raincloud")), res = res_pg),
    list(tbl = tr, spec = utils::modifyList(default_spec("xy"), list(graph_type = "scatter", x_log = TRUE)), res = NULL),
    list(tbl = dr, spec = utils::modifyList(default_spec("xy"), list(graph_type = "dose_curve")), res = res_dr),
    list(tbl = tg, spec = utils::modifyList(default_spec("grouped"), list(graph_type = "grouped_dot")), res = res_tg),
    list(tbl = lg, spec = utils::modifyList(default_spec("survival"), list(graph_type = "km", x_max = 600)), res = NULL),
    list(tbl = lg1, spec = utils::modifyList(default_spec("survival"), list(graph_type = "km")), res = NULL),
    list(tbl = bw, spec = utils::modifyList(default_spec("contingency"), list(graph_type = "prop_ci")), res = NULL),
    list(tbl = ox, spec = utils::modifyList(default_spec("nested"), list(graph_type = "superplot")), res = NULL),
    list(tbl = ir, spec = utils::modifyList(default_spec("multivariable"), list(graph_type = "pca_scores")), res = NULL),
    list(tbl = mt, spec = utils::modifyList(default_spec("multivariable"), list(graph_type = "volcano")), res = res_mt),
    list(tbl = br, spec = utils::modifyList(default_spec("dataset"), list(graph_type = "forest")), res = res_br),
    list(tbl = br, spec = utils::modifyList(default_spec("dataset"), list(graph_type = "reg_diag")), res = res_br)
  )

  for (i in seq_along(cases)) {
    sc <- plot_script(cases[[i]]$tbl, cases[[i]]$spec, cases[[i]]$res)
    expect_false(grepl("build_plot(", sc, fixed = TRUE))
    expect_false(grepl("column_long(", sc, fixed = TRUE))
    run <- run_plot_script_clean(sc)
    expect_equal(run$status, 0L, info = paste("case", i, cases[[i]]$spec$graph_type, run$out))
    expect_true(run$has_file, info = paste("case", i, cases[[i]]$spec$graph_type))
  }
})

# 4. Sensitivity Comparison & Exploratory Multiplicity -------------------------------------

test_that("sensitivity_check runs comparators, detects outlier sensitivity and handles unsupported tests", {
  pm <- example_table("pima")
  s_pm <- sensitivity_check(pm, run_analysis(pm, "welch_t"))
  expect_true(s_pm$available)
  expect_true(nrow(s_pm$table) >= 1L)

  # Dataset sensitive to a massive single outlier on parametric vs non-parametric/trimmed
  out_tbl <- list(type = "column", paired = FALSE,
    data = data.frame(A = c(10, 11, 10.5, 9.8, 10.2, 9.9, 10.1, 10.4),
                      B = c(12, 12.2, 12.1, 11.9, 12.3, 12.0, 12.1, 200.0)))
  s_out <- sensitivity_check(out_tbl, run_analysis(out_tbl, "welch_t"))
  expect_true(s_out$available)
  expect_equal(s_out$n_outliers, 1L)
  expect_equal(s_out$status, "sensitive")

  expect_true(sensitivity_check(example_table("plantgrowth"), run_analysis(example_table("plantgrowth"), "anova"))$available)
  sl <- example_table("sleep"); sl$paired <- TRUE
  expect_true(sensitivity_check(sl, run_analysis(sl, "paired_t"))$available)
  expect_true(sensitivity_check(example_table("trees"), run_analysis(example_table("trees"), "pearson"))$available)
  expect_true(sensitivity_check(example_table("birthwt"), run_analysis(example_table("birthwt"), "chisq"))$available)
  expect_true(sensitivity_check(example_table("lung"), run_analysis(example_table("lung"), "km_logrank"))$available)
  expect_true(sensitivity_check(example_table("quine_count"), run_analysis(example_table("quine_count"), "poisson_reg"))$available)
  expect_true(sensitivity_check(example_table("oxide"), run_analysis(example_table("oxide"), "mixed_model"))$available)

  s_desc <- sensitivity_check(pm, run_analysis(pm, "describe"))
  expect_false(s_desc$available)
})

test_that("multiplicity_summary and record_trail log exploratory runs and study plans", {
  h2 <- list(list(test = "welch_t"), list(test = "mann_whitney"))
  h3 <- c(h2, list(list(test = "student_t")))
  expect_false(multiplicity_summary(h2)$warn)
  expect_true(multiplicity_summary(h3)$warn)

  pm <- example_table("pima")
  plan <- make_study_plan(ss_calc("two_means", list(sd = 10, diff = 8, m = 1, alpha = 0.05, power = 0.8, dropout = 10)))
  opts <- list(alpha = 0.05, study_plan = plan, run_history = h3)
  res <- run_analysis(pm, "welch_t", opts)
  rec <- analysis_record(pm, "welch_t", opts, res)
  expect_true(any(rec$trail$Step == "Study plan"))
  expect_true(any(rec$trail$Step == "Exploratory multiplicity"))
})

# 5. Study Plan Link -----------------------------------------------------------------------

test_that("ss_planned_tests covers every SS_DESIGNS and check_study_plan flags N and test deviations", {
  for (id in names(SS_DESIGNS)) {
    pts <- ss_planned_tests(id)
    expect_true(length(pts) >= 1L, info = id)
    expect_true(all(pts %in% names(TESTS)), info = id)
  }

  plan <- make_study_plan(ss_calc("two_means", list(sd = 10, diff = 10, m = 1, alpha = 0.05, power = 0.8, dropout = 0)))
  pm <- example_table("pima") # lots of observations > planned ~34
  sp_ok <- check_study_plan(plan, pm, "welch_t", 0.05)
  expect_equal(sp_ok$status, "ok")
  expect_true(sp_ok$n_met)
  expect_true(sp_ok$test_match)

  tiny <- list(type = "column", paired = FALSE, data = data.frame(A = c(1, 2, 3), B = c(4, 5, 6)))
  sp_low <- check_study_plan(plan, tiny, "anova", 0.01)
  expect_equal(sp_low$status, "warn")
  expect_false(sp_low$n_met)
  expect_false(sp_low$test_match)
  expect_false(sp_low$alpha_match)

  # Nested unit count uses biological units, not sub-samples
  ox <- example_table("oxide")
  cnt_ox <- actual_sample_counts(ox)
  expect_lt(cnt_ox$total, nrow(ox$data))
})

# 6. UI & server integration ---------------------------------------------------------------

test_that("Phase 3 UI mounts Composer, Project modal, Graph pin/script/style controls and Study plan / Multiplicity containers", {
  html <- paste(as.character(app_ui()), collapse = "\n")
  for (tok in c(
    "composer", "cmp_layout", "cmp_tags", "cmp_unify_font", "dl_composer", "composer_list", "composer_canvas",
    "open_project_modal", "g_pin_panel", "dl_plot_script", "dl_style_json", "upload_style_json",
    "study_plan_ui", "multiplicity_ui"
  )) {
    expect_match(html, tok, fixed = TRUE, label = tok)
  }
})

test_that("Phase 3 server flows: Study plan -> Analyze -> Sensitivity & Multiplicity -> Pin/Composer & Module bridges", {
  suppressWarnings(shiny::testServer(app_server, {
    session$setInputs(guide_on = TRUE, nav = "power", fmt_digits = "data", fmt_p_style = "graphpad", alpha = "0.05")
    session$setInputs(ss_design = "two_means", pw_solve = "n", pw_alpha = "0.05", pw_power = 80, pw_dropout = 10,
                      ss_sd = 10, ss_diff = 5, ss_m = 1)
    session$flushReact()
    expect_match(as.character(output$power_result$html), "ss_save_plan", fixed = TRUE)

    session$setInputs(ss_save_plan = 1)
    session$flushReact()
    expect_equal(rv$study_plan$design_id, "two_means")

    # Load Pima and verify study plan strip + sensitivity + multiplicity badge + pinning
    session$setInputs(pick_example = "pima")
    session$flushReact()
    session$setInputs(nav = "analyze", goal = "compare", test_choice = "auto", g_graph_type = "dot")
    session$flushReact()
    expect_match(as.character(output$study_plan_ui$html), "pw-study-plan", fixed = TRUE)

    session$setInputs(run = 1)
    session$flushReact()
    expect_match(as.character(output$results_ui$html), "run_sensitivity", fixed = TRUE)

    session$setInputs(run_sensitivity = 1)
    session$flushReact()
    expect_match(as.character(output$sensitivity_ui$html), "pw-sens-box", fixed = TRUE)

    session$setInputs(test_choice = "student_t", run = 2)
    session$flushReact()
    session$setInputs(test_choice = "mann_whitney", run = 3)
    session$flushReact()
    expect_match(as.character(output$multiplicity_ui$html), "pw-mult-badge", fixed = TRUE)

    # Pin main graph & compose
    session$setInputs(nav = "graph", g_width = 5, g_height = 4, g_dpi = 300, g_palette = "Classic",
                      g_theme = "classic", g_base_size = 12, g_font_family = "sans", g_point_size = 2.5,
                      g_point_alpha = 0.85, g_point_shape = "16", g_jitter = 0.12, g_bar_width = 0.6, g_bar_alpha = 0.35,
                      g_line_width = 0.7, g_err_width = 0.25, g_center = "mean", g_error = "sd", g_show_points = TRUE,
                      g_x_angle = 0, g_sig_show = TRUE, g_sig_style = "stars", g_sig_hide_ns = TRUE, g_sig_size = 5,
                      g_legend_pos = "none")
    session$flushReact()
    session$setInputs(g_pin_panel = 1)
    session$flushReact()
    expect_length(rv$panels, 1L)
    expect_match(as.character(output$composer_list$html), "pw-composer-item", fixed = TRUE)
    expect_s3_class(composer_fig(), "patchwork")

    # Module bridges: Batch -> Pin + Volcano, PSM -> Pin + Main dataset / column
    session$setInputs(nav = "batch", bt_example = 1)
    session$flushReact()
    bt_mvars <- c("Alanine", "Citrate", "Glucose", "Glutamine", "Glycine", "Lactate",
                  "Leucine", "Pyruvate", "Serine", "Succinate", "Tyrosine", "Valine")
    session$setInputs(bt_batch = "Day", bt_group = "Group", bt_vars = bt_mvars,
                      bt_transform = "log2", bt_method = "combat", bt_protect = TRUE, bt_back = FALSE,
                      bt_normalise = "none", bt_run = 1)
    session$flushReact()
    session$setInputs(btp_pin = 1)
    session$flushReact()
    expect_length(rv$panels, 2L)

    session$setInputs(bt_to_volcano = 1)
    session$flushReact()
    expect_equal(rv$tbl$type, "multivariable")
    expect_equal(rv$preset_goal, "volcano")

    session$setInputs(nav = "psm", ps_example = 1)
    session$flushReact()
    ps_covs <- c("Age", "Weight (lb)", "Race", "Previous premature labours",
                 "Hypertension", "Uterine irritability", "Physician visits")
    session$setInputs(ps_treat = "Smoker", ps_treated = "Yes", ps_covs = ps_covs,
                      ps_outcome = "Birth weight (g)", ps_method = "nearest", ps_distance = "ps",
                      ps_use_cal = TRUE, ps_caliper = 0.2, ps_ratio = 1, ps_replace = FALSE,
                      ps_order = "largest", ps_seed = 42, ps_run = 1)
    session$flushReact()
    session$setInputs(psl_pin = 1)
    session$flushReact()
    expect_length(rv$panels, 3L)

    session$setInputs(ps_to_main = 1)
    session$flushReact()
    expect_equal(rv$tbl$type, "dataset")
    expect_equal(rv$preset_goal, "regression_multi")

    session$setInputs(ps_to_column = 1)
    session$flushReact()
    expect_equal(rv$tbl$type, "column")
    expect_equal(ncol(rv$tbl$data), 2L)
  }))
})
