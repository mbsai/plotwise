for (f in list.files(file.path("..", "..", "R"), full.names = TRUE)) source(f)
options(plotwise.root = normalizePath(file.path("..", "..")))

test_that("GRAPH_PRESETS and apply_graph_preset configure valid publication plots", {
  expected_ids <- c("default", "nature_single", "nature_double", "nejm_lancet", "slide", "bw_print")
  expect_setequal(names(GRAPH_PRESETS), expected_ids)

  base <- default_spec("column")
  expect_identical(apply_graph_preset(base, ""), base)
  expect_identical(apply_graph_preset(base, NULL), base)
  expect_identical(apply_graph_preset(base, "nonexistent"), base)

  tbl <- example_table("plantgrowth")
  res <- run_analysis(tbl, "anova")
  for (pid in expected_ids) {
    sp <- apply_graph_preset(base, pid)
    expect_equal(sp$width, GRAPH_PRESETS[[pid]]$width, label = pid)
    expect_equal(sp$height, GRAPH_PRESETS[[pid]]$height, label = pid)
    expect_equal(sp$dpi, GRAPH_PRESETS[[pid]]$dpi, label = pid)
    p <- build_plot(tbl, sp, res)
    expect_s3_class(p, "ggplot")
  }
  bw <- apply_graph_preset(base, "bw_print")
  expect_equal(bw$fill_style, "pattern")
  expect_equal(bw$palette, "Grayscale")
  expect_equal(bw$outline_mode, "black")
})

test_that("result_headline produces valid tiles across diverse analyses", {
  pg <- example_table("plantgrowth")
  sl <- example_table("sleep"); sl$paired <- TRUE
  ox <- example_table("oxide")
  lg <- example_table("lung")
  am <- example_table("aml")
  bw <- example_table("birthwt")
  et <- example_table("esoph_trend")
  ir <- example_table("iris")
  mt <- example_table("metabolites")
  pm <- example_table("pima")
  br <- example_table("birthwt_reg")
  br_bin <- br; br_bin$roles$outcome <- "Low birth weight"
  qc <- example_table("quine_count")
  lc <- example_table("lung_cox")
  ho <- example_table("housing_ord")
  k3 <- list(type = "contingency", data = data.frame(R1 = c("Low", "Med", "High"), Low = c(8, 1, 0), Med = c(1, 9, 1), High = c(0, 1, 7)))

  runs <- list(
    run_analysis(pg, "anova"),
    run_analysis(pg, "welch_anova"),
    run_analysis(pg, "kruskal"),
    run_analysis(pg, "boot_diff"),
    run_analysis(sl, "paired_t"),
    run_analysis(sl, "welch_t"),
    run_analysis(sl, "bland_altman"),
    run_analysis(sl, "icc"),
    run_analysis(ox, "welch_t"),
    run_analysis(ox, "mixed_model"),
    run_analysis(lg, "km_logrank"),
    run_analysis(lg, "reverse_km"),
    run_analysis(am, "rmst", list(rmst_tau = 40)),
    run_analysis(bw, "chisq"),
    run_analysis(bw, "diag_2x2"),
    run_analysis(et, "cochran_armitage"),
    run_analysis(k3, "cohens_kappa"),
    run_analysis(ir, "pca"),
    run_analysis(ir, "cronbach_alpha"),
    run_analysis(mt, "volcano", list(vol_groups = c("Control", "Treated"))),
    run_analysis(pm, "roc"),
    run_analysis(br, "multi_linreg"),
    run_analysis(br_bin, "logistic"),
    run_analysis(br_bin, "roc_compare", list(roc_vars = c("Age (years)", "Weight (lb)"))),
    run_analysis(qc, "poisson_reg"),
    run_analysis(qc, "negbin_reg"),
    run_analysis(lc, "multi_cox"),
    run_analysis(ho, "ordinal_reg")
  )

  valid_tones <- c("ok", "warn", "bad", "info", "neutral")
  for (i in seq_along(runs)) {
    tiles <- result_headline(runs[[i]])
    expect_true(length(tiles) >= 2 && length(tiles) <= 3, label = runs[[i]]$test)
    for (tl in tiles) {
      expect_true(nzchar(tl$label), label = runs[[i]]$test)
      expect_true(nzchar(tl$value), label = runs[[i]]$test)
      expect_true(nzchar(tl$detail), label = runs[[i]]$test)
      expect_true(tl$tone %in% valid_tones, label = runs[[i]]$test)
    }
  }

  ox_tiles <- result_headline(run_analysis(ox, "welch_t"), ox)
  expect_match(ox_tiles[[length(ox_tiles)]]$value, "lots")
  po_tiles <- result_headline(run_analysis(qc, "poisson_reg"), qc)
  expect_equal(po_tiles[[length(po_tiles)]]$tone, "bad")
})

test_that("Phase 1 UI renders without legacy clutter and keeps all containers mounted", {
  html <- paste(as.character(app_ui()), collapse = "\n")
  for (token in c(
    "g_view_mode", "g_preset", "g_toggle_data", "g_close_drawer", "pw-graph-drawer",
    "an_settings", "pw-override-details", "run_override_banner",
    "guide_bar_data", "guide_bar_analyze", "guide_bar_graph",
    "qp_guide_bar", "bt_guide_bar", "ps_guide_bar",
    "Guided hints", "pw-more"
  )) {
    expect_match(html, token, fixed = TRUE, label = token)
  }
  expect_false(grepl("an_step3", html, fixed = TRUE))
  expect_false(grepl("Guidance pop-ups", html, fixed = TRUE))
})

test_that("Phase 1 server flows: inline guidance bars, override reset, drawer toggle and presets", {
  suppressWarnings(shiny::testServer(app_server, {
    session$setInputs(guide_on = TRUE, nav = "start", fmt_digits = "data", fmt_p_style = "graphpad", alpha = "0.05")
    session$flushReact()

    session$setInputs(pick_example = "plantgrowth")
    session$flushReact()
    expect_equal(rv$guide$page, "data")
    expect_match(as.character(output$guide_bar_data$html), "pw-guide-bar", fixed = TRUE)

    session$setInputs(guide_dismiss = 1)
    session$flushReact()
    expect_null(rv$guide)
    expect_null(output$guide_bar_data)

    session$setInputs(nav = "analyze", goal = "compare", test_choice = "auto", g_graph_type = "dot")
    session$flushReact()
    session$setInputs(run = 1)
    session$flushReact()
    expect_false(is.null(rv$result))
    expect_equal(rv$guide$page, "analyze")
    expect_match(as.character(output$guide_bar_analyze$html), "pw-guide-bar", fixed = TRUE)
    expect_match(as.character(output$results_ui$html), "pw-headline", fixed = TRUE)

    session$setInputs(test_choice = "kruskal")
    session$flushReact()
    expect_match(as.character(output$run_override_banner$html), "reset_test_choice", fixed = TRUE)
    session$setInputs(reset_test_choice = 1)
    session$flushReact()

    session$setInputs(guide_on = FALSE)
    session$flushReact()
    expect_null(output$guide_bar_analyze)

    session$setInputs(guide_on = TRUE, nav = "graph")
    session$flushReact()
    expect_equal(rv$guide$page, "graph")
    expect_match(as.character(output$guide_bar_graph$html), "pw-guide-bar", fixed = TRUE)

    expect_false(isTRUE(drawer_open()))
    session$setInputs(g_toggle_data = 1)
    session$flushReact()
    expect_true(isTRUE(drawer_open()))
    session$setInputs(g_close_drawer = 1)
    session$flushReact()
    expect_false(isTRUE(drawer_open()))

    expect_no_error(session$setInputs(g_preset = "nature_single"))
    session$flushReact()

    # Specialised module inline guidance bars (qPCR & Batch)
    session$setInputs(nav = "qpcr", qp_example = 1)
    session$flushReact()
    expect_match(as.character(output$qp_guide_bar$html), "qPCR example loaded", fixed = TRUE)
    session$setInputs(mod_guide_dismiss = 1)
    session$flushReact()
    expect_null(output$qp_guide_bar)

    session$setInputs(nav = "batch", bt_example = 1)
    session$flushReact()
    expect_match(as.character(output$bt_guide_bar$html), "Batch example loaded", fixed = TRUE)
    session$setInputs(mod_guide_dismiss = 2)
    session$flushReact()
    expect_null(output$bt_guide_bar)
  }))
})
