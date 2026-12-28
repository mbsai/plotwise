for (f in list.files(file.path("..", "..", "R"), full.names = TRUE)) source(f)
options(plotwise.root = normalizePath(file.path("..", "..")))

run_script_clean <- function(code) {
  tf <- tempfile(fileext = ".R")
  on.exit(unlink(tf), add = TRUE)
  writeLines(code, tf)
  out <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", tf), stdout = TRUE, stderr = TRUE, env = pw_rscript_env()))
  list(status = attr(out, "status") %||% 0L, out = paste(out, collapse = "\n"))
}

# 1. Direct Jump catalogue & starter templates ----------------------------------------------

test_that("quick_jump_catalog, choices, default graphs, examples and templates cover every test", {
  cat_ids <- quick_jump_catalog()
  expect_setequal(cat_ids, names(TESTS))

  ch <- quick_jump_choices()
  expect_true(is.list(ch))
  flat_vals <- unlist(ch, use.names = FALSE)
  expect_setequal(flat_vals, c(names(TESTS), names(QUICK_JUMP_MODULES)))

  for (t in names(TESTS)) {
    fam <- TESTS[[t]]$family
    dg <- default_graph_for_test(t)
    expect_true(dg %in% unname(GRAPH_TYPES[[fam]]), info = paste(t, "default graph", dg))

    ex <- quick_jump_example(t)
    expect_true(ex %in% names(EXAMPLES), info = paste(t, "example", ex))

    tpl <- template_for_test(t)
    expect_identical(tpl$type, fam, info = t)
    expect_true(is.data.frame(tpl$data), info = t)
    expect_true(nrow(tpl$data) >= 1 && ncol(tpl$data) >= 1, info = t)

    expect_true(nzchar(quick_jump_hint(t)), info = t)
  }
})

# 2. Composable primary test + opt-in add-ons + R script reproducibility --------------------

test_that("test_addons and combo_parts adapt dynamically to user toggles", {
  pg <- example_table("plantgrowth")
  ads_anova <- test_addons("anova", pg)
  expect_length(ads_anova, 1L)
  expect_equal(ads_anova[[1]]$id, "posthoc")
  expect_true(all(c("tukey", "dunnett", "none") %in% unname(ads_anova[[1]]$choices)))

  expect_false(is.null(combo_parts("anova", pg, list(posthoc = "tukey"))))
  expect_match(combo_parts("anova", pg, list(posthoc = "dunnett"))$title, "Dunnett")
  expect_null(combo_parts("anova", pg, list(posthoc = "none")))

  expect_identical(test_addons("welch_t", example_table("pima")), list())
  lg1 <- example_table("lung"); lg1$data <- lg1$data[, 1:2, drop = FALSE]
  expect_identical(test_addons("km_logrank", lg1), list())
  expect_length(test_addons("km_logrank", example_table("lung")), 1L)

  expect_length(test_addons("chisq", example_table("birthwt")), 1L)
  expect_length(test_addons("roc", example_table("pima")), 1L)
  expect_length(test_addons("logistic", NULL), 1L)
})

test_that("composable opt-in add-ons control statistical outputs and exported R scripts", {
  pg <- example_table("plantgrowth")

  res_none <- run_analysis(pg, "anova", list(posthoc = "none"))
  expect_null(res_none$posthoc)
  rec_none <- analysis_record(pg, "anova", list(posthoc = "none"), res_none)
  expect_false(grepl("TukeyHSD", rec_none$script, fixed = TRUE))
  expect_equal(run_script_clean(rec_none$script)$status, 0L)

  res_dun <- run_analysis(pg, "anova", list(posthoc = "dunnett", control_group = "Control"))
  expect_false(is.null(res_dun$posthoc))
  expect_equal(nrow(res_dun$posthoc), 2L)
  expect_match(res_dun$extra$posthoc_name, "Dunnett")
  rec_dun <- analysis_record(pg, "anova", list(posthoc = "dunnett", control_group = "Control"), res_dun)
  expect_match(rec_dun$script, "emmeans", fixed = TRUE)
  expect_equal(run_script_clean(rec_dun$script)$status, 0L)

  expect_null(run_analysis(pg, "welch_anova", list(posthoc = "none"))$posthoc)
  expect_null(run_analysis(pg, "kruskal", list(posthoc = "none"))$posthoc)

  ch <- example_table("chick_growth"); ch$paired <- TRUE
  expect_null(run_analysis(ch, "rm_anova", list(posthoc = "none"))$posthoc)
  expect_null(run_analysis(ch, "friedman", list(posthoc = "none"))$posthoc)

  tg <- example_table("toothgrowth")
  expect_null(run_analysis(tg, "twoway_anova", list(posthoc = "none"))$posthoc)
  expect_null(combo_parts("twoway_anova", tg, list(posthoc = "none")))

  cm <- example_table("chick_mixed")
  expect_null(run_analysis(cm, "twoway_rm", list(posthoc = "none"))$posthoc)

  nested3 <- list(type = "nested", paired = FALSE,
    data = data.frame(
      Group = rep(c("Ctrl", "Low", "High"), each = 12),
      Unit = rep(paste0("U", 1:12), each = 3),
      Value = c(rnorm(12, 10, 1), rnorm(12, 11, 1), rnorm(12, 14, 1)),
      stringsAsFactors = FALSE))
  expect_null(run_analysis(nested3, "mixed_model", list(posthoc = "none"))$posthoc)
  expect_null(combo_parts("mixed_model", nested3, list(posthoc = "none")))

  lg <- example_table("lung")
  res_km <- run_analysis(lg, "km_logrank", list(include_cox = FALSE))
  expect_null(res_km$extra$cox)
  expect_false(any(grepl("Hazard ratio", res_km$main$Quantity)))
  rec_km <- analysis_record(lg, "km_logrank", list(include_cox = FALSE), res_km)
  expect_false(grepl("coxph", rec_km$script, fixed = TRUE))
  expect_equal(run_script_clean(rec_km$script)$status, 0L)

  bw <- example_table("birthwt")
  expect_null(run_analysis(bw, "chisq", list(include_ratios = FALSE))$extra$ratios)
  expect_null(run_analysis(bw, "fisher", list(include_ratios = FALSE))$extra$ratios)

  pm <- example_table("pima")
  res_roc <- run_analysis(pm, "roc", list(include_cutoff = FALSE))
  expect_null(res_roc$extra$cutoff)
  p_roc <- plot_roc(pm, default_spec("column"), res_roc)
  expect_s3_class(p_roc, "ggplot")
  rec_roc <- analysis_record(pm, "roc", list(include_cutoff = FALSE), res_roc)
  expect_equal(run_script_clean(rec_roc$script)$status, 0L)

  br <- example_table("birthwt_reg"); br$roles$outcome <- "Low birth weight"
  res_log <- run_analysis(br, "logistic", list(include_roc = FALSE))
  expect_false(isTRUE(res_log$extra$include_roc))
  expect_null(res_log$effect)
  expect_false("AUC" %in% names(res_log$extra$tables[["Model fit"]]))
})

# 3. Plotting upgrades ---------------------------------------------------------------------

test_that("raincloud, anova_diag, X scales, Y number formats, ref lines, selective brackets & SVG gallery work", {
  pg <- example_table("plantgrowth")
  res_pg <- run_analysis(pg, "anova")

  # Raincloud (column, log Y, nested)
  p_rc <- build_plot(pg, utils::modifyList(default_spec("column"), list(graph_type = "raincloud")), res_pg)
  expect_s3_class(p_rc, "ggplot")
  expect_no_warning(ggplot2::ggplot_build(p_rc))

  p_rc_log <- build_plot(pg, utils::modifyList(default_spec("column"), list(graph_type = "raincloud", y_log = TRUE)), res_pg)
  expect_no_warning(ggplot2::ggplot_build(p_rc_log))

  ox <- example_table("oxide")
  p_rc_nest <- build_plot(ox, utils::modifyList(default_spec("nested"), list(graph_type = "raincloud")))
  expect_no_warning(ggplot2::ggplot_build(p_rc_nest))

  # Residual diagnostics (column + grouped)
  p_diag1 <- build_plot(pg, utils::modifyList(default_spec("column"), list(graph_type = "anova_diag")), res_pg)
  expect_s3_class(p_diag1, "patchwork")
  tf1 <- tempfile(fileext = ".png"); on.exit(unlink(tf1), add = TRUE)
  expect_no_warning(save_plot(p_diag1, tf1, "png", 5, 3.5, 72))

  tg <- example_table("toothgrowth")
  res_tg <- run_analysis(tg, "twoway_anova")
  p_diag2 <- build_plot(tg, utils::modifyList(default_spec("grouped"), list(graph_type = "anova_diag")), res_tg)
  expect_s3_class(p_diag2, "patchwork")

  # All Y number formats
  for (fmt in unname(Y_NUM_FMTS)) {
    pf <- build_plot(pg, utils::modifyList(default_spec("column"), list(graph_type = "dot", y_num_fmt = fmt)), res_pg)
    expect_no_warning(ggplot2::ggplot_build(pf))
  }

  # Reference lines on discrete & continuous axes
  p_ref_disc <- build_plot(pg, utils::modifyList(default_spec("column"),
    list(graph_type = "dot", hline_y = 5.2, hline_label = "Baseline", vline_x = 1.5, vline_label = "Split")), res_pg)
  expect_no_warning(ggplot2::ggplot_build(p_ref_disc))

  # X min / X max / X log across continuous plots
  tr <- example_table("trees")
  p_xy <- build_plot(tr, utils::modifyList(default_spec("xy"),
    list(graph_type = "scatter", x_min = 8, x_max = 22, x_log = TRUE, hline_y = 30, hline_label = "Cut", vline_x = 14, vline_label = "Mid")))
  expect_no_warning(ggplot2::ggplot_build(p_xy))

  lg <- example_table("lung")
  p_km <- build_plot(lg, utils::modifyList(default_spec("survival"), list(graph_type = "km", x_min = 0, x_max = 600, hline_y = 50)),
                     run_analysis(lg, "km_logrank"))
  expect_true(inherits(p_km, "ggplot"))

  dr <- example_table("puromycin")
  p_dr <- build_plot(dr, utils::modifyList(default_spec("xy"), list(graph_type = "dose_curve", x_min = 0.01, x_max = 2)),
                     run_analysis(dr, "dose_response"))
  expect_no_warning(ggplot2::ggplot_build(p_dr))

  sl <- example_table("sleep"); sl$paired <- TRUE
  p_ba <- build_plot(sl, utils::modifyList(default_spec("column"), list(graph_type = "bland_altman", x_min = -1, x_max = 6)),
                     run_analysis(sl, "bland_altman"))
  expect_no_warning(ggplot2::ggplot_build(p_ba))

  mt <- example_table("metabolites")
  p_vo <- build_plot(mt, utils::modifyList(default_spec("multivariable"), list(graph_type = "volcano", x_min = -4, x_max = 4, y_num_fmt = "comma")),
                     run_analysis(mt, "volcano", list(vol_groups = c("Control", "Treated"))))
  expect_no_warning(ggplot2::ggplot_build(p_vo))

  # Selective significance brackets (specific pair vs empty selection)
  pk <- sig_pair_keys(res_pg$posthoc)
  expect_true(length(pk$keys) == 3L)
  p_base <- build_plot(pg, utils::modifyList(default_spec("column"), list(graph_type = "dot", sig_show = FALSE)), res_pg)
  p_one  <- build_plot(pg, utils::modifyList(default_spec("column"), list(graph_type = "dot", sig_custom = TRUE, sig_pairs = pk$keys[2])), res_pg)
  p_zero <- build_plot(pg, utils::modifyList(default_spec("column"), list(graph_type = "dot", sig_custom = TRUE, sig_pairs = character(0))), res_pg)
  expect_equal(length(p_zero$layers), length(p_base$layers))
  expect_gt(length(p_one$layers), length(p_zero$layers))

  # Visual SVG gallery metadata covers every table type cleanly
  for (ty in names(TABLE_TYPES)) {
    gm <- graph_gallery_meta(ty)
    expect_equal(length(gm), length(GRAPH_TYPES[[ty]]), info = ty)
    for (it in gm) {
      expect_true(it$id %in% unname(GRAPH_TYPES[[ty]]), info = paste(ty, it$id))
      expect_true(nzchar(it$label), info = paste(ty, it$id))
      expect_match(it$svg, "<svg", fixed = TRUE, info = paste(ty, it$id))
    }
  }
})

# 4. UI & server integration ---------------------------------------------------------------

test_that("Phase 2 UI exposes Quick Jump, Start icon cards, Add-ons container, SVG Graph Gallery, X/Y controls, Ref lines and Selective brackets", {
  html <- paste(as.character(app_ui()), collapse = "\n")
  for (tok in c(
    "start_views", "start_opt_tests", "start_opt_layouts", "start_pick_test",
    "pw-start-lanes", "pw-start-modules", "pw-test-card", "start_assistant_quick",
    "start_power", "start_advanced", "start_qpcr", "start_batch",
    "open_quick_jump", "addons_ui", "graph_gallery", "pw-hidden-select",
    "g_x_min", "g_x_max", "g_x_log", "g_y_num_fmt",
    "g_hline_y", "g_hline_label", "g_vline_x", "g_vline_label",
    "g_sig_custom", "sig_pairs_ui"
  )) {
    expect_match(html, tok, fixed = TRUE, label = tok)
  }
})

test_that("Phase 2 server flows: Quick Jump blank/example/module, add-on toggles, gallery & sig pair picker", {
  suppressWarnings(shiny::testServer(app_server, {
    session$setInputs(guide_on = TRUE, nav = "start", fmt_digits = "data", fmt_p_style = "graphpad", alpha = "0.05")
    session$flushReact()

    # 1. Jump to Bland-Altman blank table
    session$setInputs(start_jump_test = "bland_altman", start_jump_go = 1)
    session$flushReact()
    expect_equal(rv$tbl$type, "column")
    expect_true(isTRUE(rv$tbl$paired))
    expect_equal(names(rv$tbl$data), c("Method A", "Method B"))
    expect_equal(rv$preset_goal, "agreement")
    expect_equal(rv$preset_test, "bland_altman")
    expect_equal(rv$guide$page, "data")
    expect_match(as.character(output$guide_bar_data$html), "jump_example:bland_altman", fixed = TRUE)

    # 2. Jump to Bland-Altman with example and run immediately
    session$setInputs(start_jump_example = 2)
    session$flushReact()
    expect_true(nrow(rv$tbl$data) > 0 && !anyNA(rv$tbl$data[[1]]))
    session$setInputs(nav = "analyze", goal = rv$preset_goal, test_choice = "bland_altman", g_graph_type = "bland_altman")
    session$flushReact()
    session$setInputs(run = 1)
    session$flushReact()
    expect_equal(rv$result$test, "bland_altman")

    # 3. Quick Jump to specialised module from modal inputs
    expect_no_error(session$setInputs(qj_test = "mod:qpcr", qj_go = 1))
    session$flushReact()

    # 4. Jump to ANOVA with example, toggle add-on posthoc = none -> no posthoc table
    session$setInputs(start_jump_test = "anova", start_jump_example = 3)
    session$flushReact()
    expect_equal(rv$preset_test, "anova")
    session$setInputs(nav = "analyze", goal = rv$preset_goal, g_graph_type = "dot")
    session$flushReact()
    expect_match(as.character(output$test_choice_ui$html), 'option value="anova" selected', fixed = TRUE)
    session$setInputs(test_choice = "anova")
    session$flushReact()
    expect_match(as.character(output$addons_ui$html), "addon_posthoc", fixed = TRUE)

    session$setInputs(addon_posthoc = "none", run = 2)
    session$flushReact()
    expect_equal(rv$result$test, "anova")
    expect_null(rv$result$posthoc)

    # Turn Tukey back on and check selective bracket UI & visual gallery
    session$setInputs(addon_posthoc = "tukey", run = 3)
    session$flushReact()
    expect_false(is.null(rv$result$posthoc))
    expect_match(as.character(output$graph_gallery$html), "raincloud", fixed = TRUE)
    expect_match(as.character(output$graph_gallery$html), "anova_diag", fixed = TRUE)

    session$setInputs(g_sig_custom = TRUE)
    session$flushReact()
    expect_match(as.character(output$sig_pairs_ui$html), "g_sig_pairs", fixed = TRUE)
    expect_match(as.character(output$sig_pairs_ui$html), "Treatment 1||Treatment 2", fixed = TRUE)
  }))
})
