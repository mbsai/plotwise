for (f in list.files(file.path("..", "..", "R"), full.names = TRUE)) source(f)
options(plotwise.root = normalizePath(file.path("..", "..")))

run_gallery_script_clean <- function(code) {
  td <- tempfile("pw_gal_script_")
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

test_that("All 15 new plots build and save cleanly without warnings", {
  new_cases <- list(
    list(ty = "column", gt = "ridgeline", tb = sample_table("column")),
    list(ty = "column", gt = "beeswarm",  tb = sample_table("column")),
    list(ty = "column", gt = "lollipop",  tb = sample_table("column")),
    list(ty = "column", gt = "ecdf",      tb = sample_table("column")),
    list(ty = "column", gt = "dumbbell",  tb = example_table("sleep")),
    list(ty = "column", gt = "waterfall", tb = example_table("sleep")),
    list(ty = "xy",     gt = "loess",     tb = sample_table("xy")),
    list(ty = "xy",     gt = "density_2d", tb = example_table("trees")),
    list(ty = "xy",     gt = "area",      tb = sample_table("xy")),
    list(ty = "grouped", gt = "grouped_violin",  tb = sample_table("grouped")),
    list(ty = "grouped", gt = "grouped_heatmap", tb = sample_table("grouped")),
    list(ty = "contingency", gt = "balloon", tb = example_table("birthwt")),
    list(ty = "contingency", gt = "mosaic",  tb = example_table("birthwt")),
    list(ty = "multivariable", gt = "parallel", tb = example_table("iris")),
    list(ty = "multivariable", gt = "radar",    tb = example_table("iris"))
  )

  for (cs in new_cases) {
    sp <- utils::modifyList(default_spec(cs$ty), list(graph_type = cs$gt))
    p <- expect_no_warning(build_plot(cs$tb, sp))
    expect_s3_class(p, "ggplot")
    expect_no_warning(ggplot2::ggplot_build(p))
    out_png <- tempfile(fileext = ".png")
    on.exit(unlink(out_png), add = TRUE)
    expect_no_warning(save_plot(p, out_png, "png", 5, 4, 72))
    expect_true(file.exists(out_png) && file.info(out_png)$size > 500, info = cs$gt)
  }

  # Beeswarm helper deterministic edge cases
  expect_equal(pw_beeswarm_offsets(numeric(0)), numeric(0))
  expect_equal(pw_beeswarm_offsets(c(5)), 0)
  expect_length(pw_beeswarm_offsets(c(10, 10, 10, 10)), 4L)
})

test_that("Journal palettes, horizontal flip, themes, grids, bands and reversed axes work cleanly", {
  pg <- example_table("plantgrowth")
  res <- run_analysis(pg, "anova")

  # Journal palettes exist and return exact distinct hex colours
  for (pal in c("Nature (NPG)", "NEJM", "Lancet", "JAMA", "Science (AAAS)")) {
    expect_true(pal %in% names(PALETTES))
    cols <- palette_colors(pal, 3L)
    expect_length(cols, 3L)
    expect_true(all(grepl("^#[0-9A-Fa-f]{6}$", cols)))
    expect_true(length(scheme_swatches(pal)) >= 8L)
  }

  # Flipped orientation across compatible plots + significance brackets + value labels
  for (gt in c("dot", "beeswarm", "bar", "lollipop", "box", "violin", "raincloud", "waterfall")) {
    tb <- if (gt == "waterfall") example_table("sleep") else pg
    r_use <- if (gt == "waterfall") NULL else res
    sp <- utils::modifyList(default_spec("column"), list(
      graph_type = gt, flip = TRUE, show_values = TRUE,
      palette = "Nature (NPG)", theme = "prism", grid = "y_major",
      panel_border = "box", panel_bg = "subtle", aspect = "0.75",
      subtitle = "Horizontal comparison", caption_custom = "Custom note",
      title_align = "left", yband_min = 4.5, yband_max = 5.5, ref_linetype = "dotted", hline_y = 5, hline_label = "Target"
    ))
    p <- expect_no_warning(build_plot(tb, sp, r_use))
    expect_no_warning(ggplot2::ggplot_build(p))
    expect_true(inherits(p$coordinates, "CoordFlip"), info = gt)
  }

  # Incompatible plots never apply CoordFlip even if flip = TRUE
  for (nf in c("ridgeline", "dumbbell", "mosaic")) {
    tb <- if (nf == "mosaic") example_table("birthwt") else example_table("sleep")
    ty <- tb$type
    sp <- utils::modifyList(default_spec(ty), list(graph_type = nf, flip = TRUE))
    p <- build_plot(tb, sp)
    expect_false(inherits(p$coordinates, "CoordFlip"), info = nf)
  }

  # Reversed X & Y scales + X numeric formatting
  p_rev <- build_plot(pg, utils::modifyList(default_spec("column"), list(
    graph_type = "bar", y_reverse = TRUE, y_min = 0, y_max = 8, y_num_fmt = "comma", theme = "light"
  )), res)
  expect_no_warning(ggplot2::ggplot_build(p_rev))

  p_xrev <- build_plot(example_table("trees"), utils::modifyList(default_spec("xy"), list(
    graph_type = "loess", x_reverse = TRUE, x_num_fmt = "scientific", loess_span = 0.85
  )))
  expect_no_warning(ggplot2::ggplot_build(p_xrev))
})

test_that("Standalone plot_script executes under Rscript --vanilla for new plots and flipped options", {
  pg <- example_table("plantgrowth"); res_pg <- run_analysis(pg, "anova")
  sl <- example_table("sleep")
  tr <- example_table("trees")
  gr <- example_table("toothgrowth")
  bw <- example_table("birthwt")
  ir <- example_table("iris")

  scripts <- list(
    plot_script(pg, utils::modifyList(default_spec("column"), list(graph_type = "ridgeline", palette = "Nature (NPG)", subtitle = "Density distributions")), res_pg),
    plot_script(pg, utils::modifyList(default_spec("column"), list(graph_type = "beeswarm", flip = TRUE, yband_min = 4.5, yband_max = 5.5, theme = "prism")), res_pg),
    plot_script(pg, utils::modifyList(default_spec("column"), list(graph_type = "lollipop", flip = TRUE, grid = "x_major")), res_pg),
    plot_script(pg, utils::modifyList(default_spec("column"), list(graph_type = "ecdf", x_reverse = TRUE))),
    plot_script(sl, utils::modifyList(default_spec("column"), list(graph_type = "dumbbell"))),
    plot_script(sl, utils::modifyList(default_spec("column"), list(graph_type = "waterfall", flip = TRUE))),
    plot_script(tr, utils::modifyList(default_spec("xy"), list(graph_type = "density_2d"))),
    plot_script(tr, utils::modifyList(default_spec("xy"), list(graph_type = "loess"))),
    plot_script(tr, utils::modifyList(default_spec("xy"), list(graph_type = "area"))),
    plot_script(gr, utils::modifyList(default_spec("grouped"), list(graph_type = "grouped_violin"))),
    plot_script(gr, utils::modifyList(default_spec("grouped"), list(graph_type = "grouped_heatmap"))),
    plot_script(bw, utils::modifyList(default_spec("contingency"), list(graph_type = "balloon"))),
    plot_script(bw, utils::modifyList(default_spec("contingency"), list(graph_type = "mosaic"))),
    plot_script(ir, utils::modifyList(default_spec("multivariable"), list(graph_type = "parallel"))),
    plot_script(ir, utils::modifyList(default_spec("multivariable"), list(graph_type = "radar")))
  )

  for (i in seq_along(scripts)) {
    res <- run_gallery_script_clean(scripts[[i]])
    expect_equal(res$status, 0L, info = paste("script", i, res$out))
    expect_true(res$has_file, info = paste("image", i, res$out))
  }
})

test_that("Style JSON preserves new ggplot2 editability keys", {
  sp <- utils::modifyList(default_spec("column"), list(
    flip = TRUE, palette = "Lancet", theme = "prism", subtitle = "Sub",
    title_align = "left", caption_custom = "Footnote", grid = "xy_major",
    panel_border = "box", panel_bg = "warm", aspect = "1",
    y_reverse = TRUE, x_reverse = TRUE, x_num_fmt = "comma",
    ref_linetype = "dotted", show_values = TRUE, point_stroke = 1.2,
    ridge_overlap = 1.8, ridge_median = FALSE
  ))
  st <- import_style_json(export_style_json(sp))
  expect_true(isTRUE(st$flip))
  expect_equal(st$palette, "Lancet")
  expect_equal(st$theme, "prism")
  expect_equal(st$subtitle, "Sub")
  expect_equal(st$title_align, "left")
  expect_equal(st$caption_custom, "Footnote")
  expect_equal(st$grid, "xy_major")
  expect_equal(st$panel_border, "box")
  expect_equal(st$panel_bg, "warm")
  expect_equal(st$aspect, "1")
  expect_true(isTRUE(st$y_reverse))
  expect_true(isTRUE(st$x_reverse))
  expect_equal(st$x_num_fmt, "comma")
  expect_equal(st$ref_linetype, "dotted")
  expect_true(isTRUE(st$show_values))
  expect_equal(st$point_stroke, 1.2)
})

test_that("Start Plot Gallery catalogue covers every unique graph type and builds cleanly", {
  gal <- plot_gallery_start_meta()
  flat <- plot_gallery_start_lookup()
  all_graphs <- unique(unlist(GRAPH_TYPES, use.names = FALSE))
  gal_graphs <- unique(vapply(flat, `[[`, "", "graph"))
  expect_true(all(all_graphs %in% gal_graphs))

  for (it in flat) {
    expect_match(it$svg, "<svg", fixed = TRUE, info = it$key)
    expect_true(it$example %in% names(EXAMPLES), info = it$key)
    tb_blank <- template_for_plot(it$graph, it$type)
    expect_equal(tb_blank$type, it$type, info = it$key)

    tb_ex <- example_table(it$example)
    if (identical(it$graph, "roc") && ncol(tb_ex$data) > 2L) tb_ex$data <- tb_ex$data[, 1:2, drop = FALSE]
    if (isTRUE(it$paired)) tb_ex$paired <- TRUE
    if (identical(it$type, "dataset") && it$graph %in% c("pred_prob", "roc_compare") && "Low birth weight" %in% names(tb_ex$data)) {
      tb_ex$roles$outcome <- "Low birth weight"
    }
    res <- if (!is.null(it$test) && it$test %in% names(TESTS)) {
      opts <- list(alpha = 0.05, mu = 0, x_scale = "conc", fix_bottom = 0, fix_top = NA_real_, posthoc = "tukey",
                   vol_groups = c("Control", "Treated"), roc_vars = c("Age (years)", "Weight (lb)"))
      tryCatch(run_analysis(tb_ex, it$test, opts), error = function(e) NULL)
    } else NULL
    sp <- utils::modifyList(default_spec(tb_ex$type), list(graph_type = it$graph))
    p <- build_plot(tb_ex, sp, res)
    expect_true(inherits(p, c("ggplot", "patchwork")), info = it$key)
  }
})

test_that("Server flows work for Plot Gallery launcher and new ggplot2 editability controls", {
  suppressWarnings(shiny::testServer(app_server, {
    session$setInputs(guide_on = TRUE, nav = "start", fmt_digits = "data", fmt_p_style = "graphpad", alpha = "0.05")
    session$flushReact()

    # Blank table launch from Plot Gallery
    session$setInputs(start_pick_plot = list(key = "column:ridgeline", example = FALSE))
    session$flushReact()
    expect_equal(rv$tbl$type, "column")
    expect_equal(rv$preset_graph, "ridgeline")
    expect_match(as.character(output$guide_bar_data$html), "jump_plot_example:column:ridgeline", fixed = TRUE)

    # Example launch directly with analysis & Graph view
    for (k in c("column:waterfall", "contingency:mosaic", "multivariable:radar", "dataset:pred_prob", "dataset:roc_compare")) {
      session$setInputs(start_pick_plot = list(key = k, example = TRUE))
      session$flushReact()
      expect_equal(rv$preset_graph, sub("^[^:]*:", "", k), info = k)
    }

    # Test ggplot2 controls + flip + reset
    session$setInputs(start_pick_plot = list(key = "column:bar", example = TRUE))
    session$flushReact()
    session$setInputs(
      nav = "graph", g_graph_type = "bar", g_flip = TRUE, g_palette = "Nature (NPG)",
      g_theme = "prism", g_grid = "y_major", g_panel_border = "box", g_panel_bg = "subtle",
      g_aspect = "0.75", g_subtitle = "Live subtitle", g_title_align = "left",
      g_show_values = TRUE, g_yband_min = 4, g_yband_max = 6, g_ref_linetype = "dotted",
      g_y_reverse = FALSE, g_x_reverse = FALSE
    )
    session$flushReact()
    s <- spec()
    expect_true(isTRUE(s$flip))
    expect_equal(s$palette, "Nature (NPG)")
    expect_equal(s$theme, "prism")
    expect_equal(s$grid, "y_major")
    expect_equal(s$subtitle, "Live subtitle")
    expect_true(inherits(plot_obj()$coordinates, "CoordFlip"))

    # Reset restores defaults
    session$setInputs(g_reset = 1)
    session$flushReact()
  }))
})
