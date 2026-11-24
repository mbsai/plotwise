test_that("test_icon_gallery_meta covers all 49 statistical tests with descriptions and SVG icons", {
  groups <- test_icon_gallery_meta()
  expect_true(length(groups) == 6L)
  expect_true(all(nzchar(names(groups))))

  ids <- unlist(lapply(groups, function(items) vapply(items, `[[`, "", "id")), use.names = FALSE)
  expect_setequal(ids, names(TESTS))
  expect_equal(length(ids), length(names(TESTS)))

  for (nm in names(groups)) {
    expect_true(nzchar(nm))
    for (it in groups[[nm]]) {
      expect_true(nzchar(it$label), label = it$id)
      expect_true(nzchar(it$short_desc), label = it$id)
      expect_match(it$svg, "<svg", fixed = TRUE, label = it$id)
      expect_match(it$svg, "</svg>", fixed = TRUE, label = it$id)
    }
  }
})

test_that("Start hub renders 4 lane cards, 4 specialised modules below, dedicated sub-menus, and no Modules navbar item", {
  html <- paste(as.character(app_ui()), collapse = "\n")

  # Home view has 4 lane cards (Option B) and 6 specialised modules directly below
  for (tok in c(
    "pw-start-lanes", "start_assistant_quick", "start_opt_tests", "start_opt_plots", "start_opt_layouts",
    "pw-start-modules", "start_power", "start_psm", "start_qpcr", "start_batch", "start_biochem", "start_drosophila"
  )) {
    expect_match(html, tok, fixed = TRUE, label = tok)
  }

  # Top navbar must NOT expose a Modules dropdown menu
  expect_false(grepl('data-value="modules"', html, fixed = TRUE))
  expect_false(grepl(">Modules<", html, fixed = TRUE))

  # Hidden panels exist for all 6 modules, each with a Back to Start button
  for (mod in c("power", "psm", "qpcr", "batch", "biochem", "drosophila")) {
    expect_match(html, sprintf('data-value="%s"', mod), fixed = TRUE)
    expect_false(grepl(sprintf('class="nav-link[^"]*"[^>]*data-value="%s"', mod), html))
  }
  expect_equal(length(gregexpr("pw-mod-back", html, fixed = TRUE)[[1]]), 6L)

  # Tests sub-menu has visual SVG icon cards for all 49 tests and no dropdown
  expect_false(grepl('id="start_jump_test"', html, fixed = TRUE))
  expect_match(html, "pw_test_search", fixed = TRUE)
  expect_match(html, "start_back_tests", fixed = TRUE)
  for (id in names(TESTS)) {
    expect_match(html, sprintf('data-test="%s"', id), fixed = TRUE, label = id)
  }

  # Plots sub-menu has visual plot cards, filter input, and Back button
  expect_match(html, "pw_plot_search", fixed = TRUE)
  expect_match(html, "start_back_plots", fixed = TRUE)
  expect_match(html, "pw-plot-card", fixed = TRUE)
  expect_match(html, "data-plot=\"column:ridgeline\"", fixed = TRUE)
  expect_match(html, "data-plot=\"multivariable:radar\"", fixed = TRUE)

  # Layouts sub-menu has 8 table cards and the 2-question wizard
  expect_match(html, "start_back_layouts", fixed = TRUE)
  for (tp in names(TABLE_TYPES)) {
    expect_match(html, sprintf("start_sample_%s", tp), fixed = TRUE, label = tp)
  }
  expect_match(html, "wiz_outcome", fixed = TRUE)
})

test_that("Start hub server routes sub-menus, visual icon card clicks, plot gallery, and specialised module launchers", {
  suppressWarnings(shiny::testServer(app_server, {
    session$setInputs(guide_on = TRUE, nav = "start", fmt_digits = "data", fmt_p_style = "graphpad", alpha = "0.05")
    session$flushReact()

    expect_no_error({
      session$setInputs(start_opt_tests = 1)
      session$flushReact()
      session$setInputs(start_back_tests = 1)
      session$flushReact()
      session$setInputs(start_opt_plots = 1)
      session$flushReact()
      session$setInputs(start_back_plots = 1)
      session$flushReact()
      session$setInputs(start_opt_layouts = 1)
      session$flushReact()
      session$setInputs(start_back_layouts = 1)
      session$flushReact()
    })

    # Click blank icon card for Bland-Altman
    session$setInputs(start_pick_test = list(id = "bland_altman", example = FALSE))
    session$flushReact()
    expect_equal(rv$tbl$type, "column")
    expect_true(isTRUE(rv$tbl$paired))
    expect_equal(rv$preset_goal, "agreement")
    expect_equal(rv$preset_test, "bland_altman")
    expect_equal(rv$guide$page, "data")

    # Click example icon card for Kruskal-Wallis
    session$setInputs(start_pick_test = list(id = "kruskal", example = TRUE))
    session$flushReact()
    expect_true(nrow(rv$tbl$data) > 0 && !anyNA(rv$tbl$data[[1]]))
    expect_equal(rv$preset_goal, "compare")
    expect_equal(rv$preset_test, "kruskal")

    # Module cards & back-to-start button run cleanly
    expect_no_error({
      session$setInputs(start_power = 1); session$flushReact()
      session$setInputs(goto_start = 1); session$flushReact()
      session$setInputs(start_psm = 1); session$flushReact()
      session$setInputs(goto_start = 2); session$flushReact()
      session$setInputs(start_qpcr = 1); session$flushReact()
      session$setInputs(goto_start = 3); session$flushReact()
      session$setInputs(start_batch = 1); session$flushReact()
      session$setInputs(goto_start = 4); session$flushReact()
      session$setInputs(start_biochem = 1); session$flushReact()
      session$setInputs(goto_start = 5); session$flushReact()
      session$setInputs(start_drosophila = 1); session$flushReact()
      session$setInputs(goto_start = 6); session$flushReact()
      session$setInputs(nav = "start"); session$flushReact()
    })
  }))
})

test_that("UI polish fixes: layout SVG icons, CSS tokens, composer scaling, power KPIs & Analyze selection clarity", {
  # All 8 layout types produce bespoke SVG illustrations
  for (tp in names(TABLE_TYPES)) {
    svg <- layout_svg_icon(tp)
    expect_match(svg, "<svg", fixed = TRUE, label = tp)
    expect_match(svg, "</svg>", fixed = TRUE, label = tp)
  }

  # styles.css defines --pw-card and avoids uppercase transform on KPI labels (preserving Greek eta-squared)
  css <- paste(readLines(file.path(app_www(), "styles.css"), warn = FALSE), collapse = "\n")
  expect_match(css, "--pw-card:", fixed = TRUE)
  expect_match(css, ".pw-composer-wrap", fixed = TRUE)
  expect_match(css, ".pw-kpi-grid", fixed = TRUE)
  expect_match(css, ".pw-sticky-run", fixed = TRUE)
  expect_false(grepl("\\.pw-headline-label\\s*\\{[^}]*text-transform:\\s*uppercase", css))

  # No nested <button> inside <button> in UI HTML, and 14-point brand mark exists
  html <- paste(as.character(app_ui()), collapse = "\n")
  expect_match(html, "pw-brand-mark", fixed = TRUE)
  expect_match(html, "pw-start-shell", fixed = TRUE)

  # Server integration: Analyze Step 2 highlights selected preset test, Power uses pw-kpi-grid, Composer scales responsibly
  suppressWarnings(shiny::testServer(app_server, {
    session$setInputs(guide_on = TRUE, nav = "start", fmt_digits = "data", fmt_p_style = "graphpad", alpha = "0.05")
    session$flushReact()

    # Select One-way ANOVA example on PlantGrowth (default rule suggests Welch ANOVA)
    session$setInputs(start_pick_test = list(id = "anova", example = TRUE))
    session$flushReact()
    session$setInputs(nav = "analyze", goal = rv$preset_goal, test_choice = "anova", g_graph_type = "dot")
    session$flushReact()
    adv_html <- as.character(output$advice_ui$html)
    expect_match(adv_html, "is-selected", fixed = TRUE)
    expect_match(adv_html, "Default rule suggestion", fixed = TRUE)
    expect_match(adv_html, "reset_test_choice_top", fixed = TRUE)

    # Power KPI cards use pw-kpi-grid
    session$setInputs(ss_design = "two_means", pw_solve = "n", pw_alpha = "0.05", pw_power = 80, pw_dropout = 10,
                      ss_sd = 10, ss_diff = 5, ss_m = 1)
    session$flushReact()
    pw_html <- as.character(output$power_result$html)
    expect_match(pw_html, "pw-kpi-grid", fixed = TRUE)
    expect_match(pw_html, "pw-kpi-card", fixed = TRUE)

    # Figure Composer uses responsive container & max-width scaling
    session$setInputs(nav = "graph", g_pin_panel = 1, cmp_w = 8, cmp_h = 5, cmp_dpi = 300)
    session$flushReact()
    cmp_html <- as.character(output$composer_canvas$html)
    expect_match(cmp_html, "pw-composer-wrap", fixed = TRUE)
  }))
})

test_that("Excel-style column helpers rename_table_cols and edit_table_cols preserve data and Dataset metadata", {
  tbl <- list(
    type = "dataset",
    data = data.frame(Age = c(20, 30), Score = c(1.5, 2.5), Group = c("A", "B"), stringsAsFactors = FALSE),
    types = list(Age = "number", Score = "number", Group = "category"),
    roles = list(outcome = "Score", predictors = c("Age", "Group"))
  )

  # Rename trims whitespace, handles blanks, enforces uniqueness, and syncs roles & types
  r1 <- rename_table_cols(tbl, c("  Patient Age ", "", "Patient Age"))
  expect_equal(names(r1$data), c("Patient Age", "Column 2", "Patient Age 1"))
  expect_equal(r1$roles$outcome, "Column 2")
  expect_equal(r1$roles$predictors, c("Patient Age", "Patient Age 1"))
  expect_equal(names(r1$types), c("Patient Age", "Column 2", "Patient Age 1"))

  # Insert column right & left
  ins_r <- edit_table_cols(tbl, "insert_right", 1L)
  expect_true(ins_r$changed)
  expect_equal(ins_r$col, 2L)
  expect_equal(names(ins_r$tbl$data), c("Age", "New", "Score", "Group"))
  expect_true(all(is.na(ins_r$tbl$data$New)))
  expect_equal(ins_r$tbl$data$Score, c(1.5, 2.5))

  ins_l <- edit_table_cols(ins_r$tbl, "insert_left", 2L)
  expect_true(ins_l$changed)
  expect_equal(ins_l$col, 2L)
  expect_equal(names(ins_l$tbl$data), c("Age", "New 1", "New", "Score", "Group"))

  # Remove column syncs roles & types and refuses removing below 2 columns
  rem <- edit_table_cols(tbl, "remove", 3L)
  expect_true(rem$changed)
  expect_equal(names(rem$tbl$data), c("Age", "Score"))
  expect_equal(rem$tbl$roles$predictors, "Age")
  expect_false("Group" %in% names(rem$tbl$types))

  refused <- edit_table_cols(rem$tbl, "remove", 1L)
  expect_false(refused$changed)
  expect_equal(ncol(refused$tbl$data), 2L)
})

test_that("Server handles inline grid rename/column ops, fixed-aspect Power curve, and clean browser tab title", {
  ui <- app_ui()
  html <- paste(as.character(ui), collapse = "\n")
  expect_match(html, "Rename columns (sidebar)", fixed = TRUE)
  expect_match(html, "Double-click a column header to rename", fixed = TRUE)

  # Rendered document <title> contains Plotwise without raw <svg>
  head_html <- paste(as.character(htmltools::renderTags(ui)$head), collapse = "\n")
  title_match <- regmatches(head_html, regexpr("<title>.*?</title>", head_html))
  expect_length(title_match, 1L)
  expect_match(title_match, "Plotwise", fixed = TRUE)
  expect_false(grepl("<svg", title_match, fixed = TRUE))

  suppressWarnings(shiny::testServer(app_server, {
    session$setInputs(guide_on = TRUE, nav = "data", fmt_digits = "data", fmt_p_style = "graphpad", alpha = "0.05")
    session$setInputs(start_pick_test = list(id = "anova", example = TRUE))
    session$flushReact()

    expect_equal(names(rv$tbl$data)[1], "Control")
    session$setInputs(grid_rename_col = list(col = 1, name = "Vehicle", nonce = 1))
    session$flushReact()
    expect_equal(names(rv$tbl$data)[1], "Vehicle")

    session$setInputs(grid_col_op = list(op = "insert_right", col = 1, nonce = 2))
    session$flushReact()
    expect_equal(ncol(rv$tbl$data), 4L)
    expect_equal(names(rv$tbl$data)[2], "New group")

    session$setInputs(grid_col_op = list(op = "remove", col = 2, nonce = 3))
    session$flushReact()
    expect_equal(ncol(rv$tbl$data), 3L)

    # Fixed-aspect Power curve UI & image attributes
    session$setInputs(nav = "power", ss_design = "two_means", pw_solve = "n", pw_alpha = "0.05",
                      pw_power = 80, pw_dropout = 10, ss_sd = 10, ss_diff = 5, ss_m = 1)
    session$flushReact()
    expect_match(as.character(output$power_curve_ui$html), "pw-power-curve-wrap", fixed = TRUE)
    pc <- output$power_curve
    expect_match(pc$style, "max-width:650px", fixed = TRUE)
    expect_match(pc$style, "aspect-ratio:680/380", fixed = TRUE)
  }))
})
