for (f in list.files(file.path("..", "..", "R"), full.names = TRUE)) source(f)
options(plotwise.root = normalizePath(file.path("..", "..")))

run_bc_script_clean <- function(code) {
  td <- tempfile("pw_bc_script_")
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

test_that("Protein assays (Bradford/BCA linear, quadratic, 4PL) and A280 Beer-Lambert compute accurately", {
  # Linear Bradford with dilution recovery on Sample_A_1x vs Sample_A_5x
  df_br <- biochem_example("bradford")
  res_lin <- run_protein_assay(df_br, method = "linear", blank_zero = TRUE)
  expect_true(res_lin$r2 > 0.999)
  expect_equal(nrow(res_lin$unknowns), 4L)
  expect_true(all(res_lin$unknowns$Range_Flag == "In range"))
  # Sample_A_1x and Sample_A_5x represent the same stock (~600 ug/mL)
  expect_equal(res_lin$unknowns$Final_Conc[1], 600, tolerance = 35)
  expect_equal(res_lin$unknowns$Final_Conc[2], 600, tolerance = 60)

  # Quadratic and 4PL fits on nonlinear BCA data
  df_bca <- biochem_example("bca")
  res_q <- run_protein_assay(df_bca, method = "quadratic", blank_zero = TRUE)
  expect_true(res_q$r2 > 0.995)
  res_4pl <- run_protein_assay(df_bca, method = "4pl", blank_zero = TRUE)
  expect_true(res_4pl$r2 > 0.999)
  expect_true(all(is.finite(res_4pl$unknowns$Final_Conc)))

  # Plots build cleanly with zero warnings
  p_ass <- expect_no_warning(plot_protein_assay(res_4pl, show_unknowns = TRUE))
  expect_no_warning(ggplot2::ggplot_build(p_ass))

  # Beer-Lambert A280 (1.22 / 65000 * 72426 Da = 1.359 mg/mL)
  a280 <- calc_a280(1.22, eps = 65000, path_len = 1, dilution = 2, mw = 72426, mw_unit = "Da")
  expect_equal(a280$Conc_M, (1.22 / 65000) * 2, tolerance = 1e-8)
  expect_equal(a280$Conc_uM, a280$Conc_M * 1e6, tolerance = 1e-5)
  expect_equal(a280$Conc_mg_mL, a280$Conc_M * 72426, tolerance = 1e-5)

  a280_kda <- calc_a280(1.22, eps = 65000, dilution = 2, mw = 72.426, mw_unit = "kDa")
  expect_equal(a280_kda$Conc_mg_mL, a280$Conc_mg_mL, tolerance = 1e-6)

  expect_error(calc_a280(1.0, eps = 0), "epsilon")
  expect_error(calc_a280(1.0, eps = 50000, path_len = -1), "Path length")
})

test_that("Initial velocity extraction, enzyme kinetics models and AIC inhibition selection work accurately", {
  # Progress curves -> initial slopes + substrate concentration parsing
  prog <- biochem_example("progress")
  vel <- extract_initial_velocities(prog, t_min = 0, t_max = 40)
  expect_true(nrow(vel$summary) >= 8L)
  dop_rows <- vel$summary[grepl("^DOP_", vel$summary$Series), ]
  expect_true(all(diff(dop_rows$Slope) > 0))
  expect_equal(dop_rows$Substrate_Hint[1], 0.03)
  p_prog <- expect_no_warning(plot_progress_curves(prog, t_min = 0, t_max = 40, vary_shapes = TRUE))
  expect_no_warning(ggplot2::ggplot_build(p_prog))

  # Michaelis-Menten
  mm_df <- biochem_example("kinetics_mm")
  r_mm <- run_enzyme_kinetics(mm_df, model = "mm", e_tot = 0.05)
  expect_true(r_mm$r2 > 0.995)
  expect_true("kcat (Vmax/[E])" %in% r_mm$params$Parameter)
  expect_true("kcat/Km" %in% r_mm$params$Parameter)

  # Hill & Substrate inhibition
  r_hill <- run_enzyme_kinetics(biochem_example("kinetics_hill"), model = "hill")
  expect_true(r_hill$coefs[["h"]] > 1.8)
  r_sub <- run_enzyme_kinetics(biochem_example("kinetics_sub_inh"), model = "substrate_inh")
  expect_true(r_sub$r2 > 0.98)

  # Competitive inhibition AIC model selection recovers competitive + Ki ~ 2.0
  inh_df <- biochem_example("kinetics_inh")
  r_inh <- run_enzyme_kinetics(inh_df, model = "inhibition", inh_type = "auto")
  expect_equal(r_inh$sub_model, "competitive")
  expect_equal(unname(r_inh$coefs[["Ki"]]), 2.0, tolerance = 0.35)
  expect_equal(unname(r_inh$coefs[["Km"]]), 1.2, tolerance = 0.25)
  expect_equal(unname(r_inh$coefs[["Vmax"]]), 12.0, tolerance = 0.5)
  expect_equal(nrow(r_inh$compare), 4L)

  for (vw in c("saturation", "lineweaver_burk", "eadie_hofstee")) {
    pk <- expect_no_warning(plot_kinetics(r_inh, view = vw))
    expect_no_warning(ggplot2::ggplot_build(pk))
  }
})

test_that("Boltzmann Tm melting and DLS Debye Mw/A2 models and plots are accurate", {
  r_tm <- run_tm_melting(biochem_example("tm_melt"), normalise = TRUE)
  expect_equal(unname(r_tm$Tm), 78.0, tolerance = 1.5)
  expect_true(r_tm$r2 > 0.99)
  p_tm <- expect_no_warning(plot_tm_melting(r_tm, label = "TgH at pH 6.0"))
  expect_no_warning(ggplot2::ggplot_build(p_tm))

  r_deb <- run_debye(biochem_example("debye"))
  expect_true(is.finite(r_deb$Mw_kda) && r_deb$Mw_kda > 1000)
  expect_true(is.finite(r_deb$A2))
  p_deb <- expect_no_warning(plot_debye(r_deb))
  expect_no_warning(ggplot2::ggplot_build(p_deb))

  bad_deb <- data.frame(C = c(0.5, 1.0, 2.0), KCR = c(-1e-7, -2e-7, -3e-7))
  expect_error(run_debye(bad_deb), "strictly positive")
})

test_that("Four new XY plot types and Origin-style ggplot2 controls build without warnings and export standalone scripts", {
  skip_if_not_installed("png")
  # Prepare temp PNG asset for image inset and external panel tests
  tmp_png <- tempfile(fileext = ".png")
  on.exit(unlink(tmp_png), add = TRUE)
  arr <- array(0.5, dim = c(24, 36, 3))
  arr[, 1:18, 1] <- 0.2; arr[, 19:36, 3] <- 0.85
  png::writePNG(arr, tmp_png)

  # 1. Spectrum + peak callouts + annotations + raster inset
  tb_uv <- example_table("uvvis_spectrum")
  sp_uv <- utils::modifyList(default_spec("xy"), list(
    graph_type = "spectrum", panel_border = "box", frame_lwd = 1.2, minor_ticks = TRUE,
    peak_auto = TRUE, peak_n = 3, peak_arrow = TRUE, legend_pos = "none",
    annotations = list(list(id = "a1", text = "Cofactor band", x = 340, y = 0.52, xto = 340, yto = 0.34, arrow = TRUE, linetype = "dashed", colour = "#B91C1C", bold = TRUE)),
    inset_img = list(path = tmp_png, pos = "tr", size = 0.3)
  ))
  p_uv <- expect_no_warning(build_plot(tb_uv, sp_uv))
  expect_no_warning(ggplot2::ggplot_build(p_uv))

  # 2. Dual-Y (2 Y cols + top secondary X axis + inside custom legend + frame) + 1-Y-col fallback
  tb_fplc <- example_table("fplc_dual_y")
  sp_fplc <- utils::modifyList(default_spec("xy"), list(
    graph_type = "dual_y", panel_border = "box", frame_lwd = 1.1, minor_ticks = TRUE,
    legend_pos = "inside_custom", legend_x = 0.94, legend_y = 0.94, legend_frame = TRUE,
    top_x_label = "Fraction", top_x_scale = 0.6, top_x_offset = 0,
    y2_title = "Buffer-B (%)", y2_linetype = "dotted"
  ))
  p_fplc <- expect_no_warning(build_plot(tb_fplc, sp_fplc))
  expect_no_warning(ggplot2::ggplot_build(p_fplc))
  p_fplc_1col <- expect_no_warning(build_plot(example_table("trees"), utils::modifyList(default_spec("xy"), list(graph_type = "dual_y"))))
  expect_no_warning(ggplot2::ggplot_build(p_fplc_1col))

  # 3. Threshold-coloured line (exact crossing helper + pLDDT preset + custom)
  segs <- split_threshold_segments(c(1, 2, 3), c(95, 45, 85), c(50, 70, 90))
  expect_equal(nrow(segs), 7L) # (95->90->70->50->45) + (45->50->70->85) = 4 + 3 sub-segments
  expect_equal(segs$band_idx, c(4L, 3L, 2L, 1L, 1L, 2L, 3L))
  p_plddt <- expect_no_warning(build_plot(example_table("alphafold_plddt"),
                                          utils::modifyList(default_spec("xy"), list(graph_type = "threshold_line", thresh_preset = "plddt"))))
  expect_no_warning(ggplot2::ggplot_build(p_plddt))
  p_plddt_c <- expect_no_warning(build_plot(example_table("alphafold_plddt"),
                                            utils::modifyList(default_spec("xy"), list(graph_type = "threshold_line", thresh_preset = "custom", thresh_breaks = "60, 85", thresh_cols = "#EF4444, #F59E0B, #10B981"))))
  expect_no_warning(ggplot2::ggplot_build(p_plddt_c))

  # 4. Nonlinear curve fit (Boltzmann, MM, Quad)
  for (cm in c("boltzmann", "quad")) {
    p_cf <- expect_no_warning(build_plot(example_table("boltzmann_melt"),
                                         utils::modifyList(default_spec("xy"), list(graph_type = "curve_fit", curve_model = cm))))
    expect_no_warning(ggplot2::ggplot_build(p_cf))
  }

  # 5. Bar enhancements (connect polyline + upper errorbars + significance shade + grouped upper err + sci_math)
  pg <- example_table("plantgrowth"); res_pg <- run_analysis(pg, "anova")
  sp_bar <- utils::modifyList(default_spec("column"), list(
    graph_type = "bar", err_upper = TRUE, bar_connect = TRUE, bar_connect_col = "#DC2626",
    bar_sig_shade = TRUE, y_num_fmt = "sci_math", minor_ticks = TRUE, frame_lwd = 1.0,
    legend_pos = "inside_tr", legend_frame = TRUE
  ))
  p_bar <- expect_no_warning(build_plot(pg, sp_bar, res_pg))
  expect_no_warning(ggplot2::ggplot_build(p_bar))

  gr <- example_table("toothgrowth"); res_gr <- run_analysis(gr, "twoway_anova")
  p_gbar <- expect_no_warning(build_plot(gr, utils::modifyList(default_spec("grouped"), list(graph_type = "grouped_bar", err_upper = TRUE)), res_gr))
  expect_no_warning(ggplot2::ggplot_build(p_gbar))

  # 6. Vary shapes & custom linetypes
  tb_prog <- list(type = "xy", paired = FALSE, data = biochem_example("progress"))
  sp_prog <- utils::modifyList(default_spec("xy"), list(
    graph_type = "line", vary_shapes = TRUE, custom_linetypes = TRUE,
    linetypes = c("solid", "dashed", "dotted"), legend_pos = "inside_custom", legend_x = 0.05, legend_y = 0.95, legend_frame = TRUE
  ))
  p_pr <- expect_no_warning(build_plot(tb_prog, sp_prog))
  expect_no_warning(ggplot2::ggplot_build(p_pr))

  # 7. Standalone plot_script execution for new XY plots & Origin enhancements
  scripts <- list(
    plot_script(tb_uv, sp_uv),
    plot_script(tb_fplc, sp_fplc),
    plot_script(example_table("alphafold_plddt"), utils::modifyList(default_spec("xy"), list(graph_type = "threshold_line"))),
    plot_script(example_table("boltzmann_melt"), utils::modifyList(default_spec("xy"), list(graph_type = "curve_fit", curve_model = "boltzmann"))),
    plot_script(pg, sp_bar, res_pg),
    plot_script(tb_prog, sp_prog)
  )
  for (i in seq_along(scripts)) {
    sr <- run_bc_script_clean(scripts[[i]])
    expect_equal(sr$status, 0L, info = paste("script", i, sr$out))
    expect_true(sr$has_file, info = paste("image", i, sr$out))
  }

  # 8. Style JSON preserves new Origin/XY keys
  st_rt <- import_style_json(export_style_json(sp_bar))
  expect_true(isTRUE(st_rt$bar_connect))
  expect_true(isTRUE(st_rt$err_upper))
  expect_true(isTRUE(st_rt$bar_sig_shade))
  expect_equal(st_rt$y_num_fmt, "sci_math")
  expect_equal(st_rt$frame_lwd, 1.0)
  expect_true(isTRUE(st_rt$minor_ticks))
  expect_true(isTRUE(st_rt$legend_frame))

  # 9. External raster image panel in Figure Composer
  pn_img <- composer_image_panel(tmp_png, label = "SDS-PAGE Gel")
  expect_equal(pn_img$source, "upload")
  pn_gg <- composer_panel("p1", "UV Spectrum", p_uv, source = "main")
  fig <- expect_no_warning(compose_figure(list(pn_gg, pn_img), layout = "row", tag_levels = "A"))
  out_fig <- tempfile(fileext = ".png")
  on.exit(unlink(out_fig), add = TRUE)
  expect_no_warning(save_plot(fig, out_fig, "png", 8, 4, 72))
  expect_true(file.exists(out_fig) && file.info(out_fig)$size > 1000)
})

test_that("Shiny server handles biochem module, Graph Origin controls & Composer image upload cleanly", {
  skip_if_not_installed("png")
  tmp_png <- tempfile(fileext = ".png")
  on.exit(unlink(tmp_png), add = TRUE)
  png::writePNG(array(0.6, dim = c(20, 30, 3)), tmp_png)

  suppressWarnings(shiny::testServer(app_server, {
    session$setInputs(guide_on = TRUE, nav = "start", fmt_digits = "data", fmt_p_style = "graphpad", alpha = "0.05")
    session$flushReact()

    # Open Biochem module and exercise assay, A280, kinetics & biophysics outputs
    session$setInputs(
      start_biochem = 1,
      bc_tabs = "assay", bc_example = "bca", bc_assay_method = "4pl", bc_assay_blank = TRUE, bc_assay_show_unk = TRUE,
      bc_a280_val = 1.22, bc_a280_eps = 65000, bc_a280_path = 1, bc_a280_dil = 1, bc_a280_mw = 72426, bc_a280_mw_unit = "Da",
      bc_prog_tmin = 0, bc_prog_tmax = 40,
      bc_kin_model = "inhibition", bc_kin_inh = "auto", bc_kin_view = "lineweaver_burk",
      bc_bp_mode = "tm", bc_tm_norm = TRUE, bc_tm_label = "TgH"
    )
    session$flushReact()
    session$setInputs(bc_load_ex = 1)
    session$flushReact()
    expect_match(output$bc_assay_tbl$html, "4PL", fixed = TRUE)
    expect_match(output$bc_a280_out$html, "1.359 mg/mL", fixed = TRUE)
    expect_match(output$bc_kin_tbl$html, "Model:", fixed = TRUE)
    expect_match(output$bc_kin_tbl$html, "95% CI low", fixed = TRUE)
    expect_match(output$bc_bp_tbl$html, "Boltzmann fit", fixed = TRUE)

    # Pin from biochem + open the FPLC dual-Y example from the plot gallery (the former template)
    session$setInputs(bc_pin_assay = 1, start_pick_plot = list(key = "xy:dual_y", example = TRUE))
    session$flushReact()
    expect_equal(rv$tbl$type, "xy")
    expect_length(rv$panels, 1L)

    # Exercise Graph Origin controls + annotation add/clear
    session$setInputs(
      g_graph_type = "dual_y", g_panel_border = "box", g_frame_lwd = 1.3, g_minor_ticks = TRUE,
      g_legend_pos = "inside_custom", g_legend_x = 0.92, g_legend_y = 0.92, g_legend_frame = TRUE,
      g_ann_text = "Peak 1", g_ann_x = 68, g_ann_y = 150, g_ann_arrow = TRUE, g_ann_xto = 68, g_ann_yto = 120, g_ann_lt = "dashed",
      g_ann_col = "#B91C1C", g_ann_bold = TRUE
    )
    session$setInputs(g_ann_add = 1)
    session$flushReact()
    expect_length(rv$annotations, 1L)
    expect_true(inherits(plot_obj(), "ggplot"))

    session$setInputs(g_ann_clear = 1, g_reset = 1)
    session$flushReact()
    expect_length(rv$annotations, 0L)

    # Upload external image into Composer
    session$setInputs(cmp_upload_img = data.frame(name = "gel.png", size = file.info(tmp_png)$size, type = "image/png", datapath = tmp_png, stringsAsFactors = FALSE))
    session$flushReact()
    expect_length(rv$panels, 2L)
    expect_equal(rv$panels[[2]]$source, "upload")
  }))
})

test_that("Every biochem plot reflects colour, shape, axis limits and titles via ggplot_build()", {
  expect_editable <- function(mk_plot, col_keys, xlim, ylim) {
    cm <- stats::setNames(rep("#7C3AED", length(col_keys)), col_keys)
    sp <- list(
      palette = "Classic", color_map = cm, point_shape = 17L, point_size = 3.2,
      line_width = 1.1, title = "Custom Plot Title", subtitle = "Custom Sub",
      x_title = "Custom X", y_title = "Custom Y",
      x_min = xlim[1], x_max = xlim[2], y_min = ylim[1], y_max = ylim[2]
    )
    p <- expect_no_warning(mk_plot(sp))
    gb <- expect_no_warning(ggplot2::ggplot_build(p))
    expect_equal(p$labels$title, "Custom Plot Title")
    expect_equal(p$labels$x, "Custom X")
    expect_equal(p$labels$y, "Custom Y")
    all_cols <- unlist(lapply(gb$data, function(d) if ("colour" %in% names(d)) as.character(d$colour) else character()))
    expect_true("#7c3aed" %in% tolower(all_cols))
    all_sh <- unlist(lapply(gb$data, function(d) if ("shape" %in% names(d)) suppressWarnings(as.integer(d$shape)) else integer()))
    expect_true(17L %in% all_sh)
    expect_equal(gb$layout$panel_scales_x[[1]]$limits, xlim)
    expect_equal(gb$layout$panel_scales_y[[1]]$limits, ylim)
  }

  r_4pl <- run_protein_assay(biochem_example("bca"), method = "4pl", blank_zero = TRUE)
  expect_editable(function(sp) plot_protein_assay(r_4pl, spec = sp, view = "calibration"), c("Standards", "Unknowns"), c(0, 2200), c(-0.1, 2.5))
  expect_editable(function(sp) plot_protein_assay(r_4pl, spec = sp, view = "recovery"), c("Standards", "Unknowns"), c(0, 2200), c(70, 130))

  prog <- biochem_example("progress")
  expect_editable(function(sp) plot_progress_curves(prog, t_min = 0, t_max = 40, spec = sp, show_tangents = TRUE, vary_shapes = FALSE), names(prog)[-1], c(0, 180), c(-0.05, 0.8))

  r_mm <- run_enzyme_kinetics(biochem_example("kinetics_mm"), model = "mm")
  for (vw in c("saturation", "residuals", "lineweaver_burk", "hanes_woolf", "eadie_hofstee", "hill_plot")) {
    expect_editable(function(sp) plot_kinetics(r_mm, view = vw, spec = sp), "Velocity", c(-1, 20), c(-2, 20))
  }

  r_inh <- run_enzyme_kinetics(biochem_example("kinetics_inh"), model = "inhibition", inh_type = "auto")
  s_keys <- paste0("[S] = ", sort(unique(r_inh$long$S[r_inh$long$S > 0])))
  for (vw in c("dixon", "cornish_bowden")) {
    expect_editable(function(sp) plot_kinetics(r_inh, view = vw, spec = sp), s_keys, c(-3, 8), c(0, 3))
  }

  r_tm <- run_tm_melting(biochem_example("tm_melt"), normalise = TRUE)
  for (vw in c("sigmoidal", "derivative")) {
    expect_editable(function(sp) plot_tm_melting(r_tm, spec = sp, view = vw), c("Observed", "Fitted"), c(5, 100), c(-0.1, 1.2))
  }

  r_arr <- run_arrhenius(biochem_example("arrhenius"), temp_unit = "C")
  expect_editable(function(sp) plot_arrhenius(r_arr, spec = sp), c("Observed", "Fitted"), c(2.9, 3.6), c(-3, 2))

  r_deb <- run_debye(biochem_example("debye"))
  expect_editable(function(sp) plot_debye(r_deb, spec = sp), c("Observed", "Fitted"), c(0, 5), c(3e-7, 8e-7))
})

test_that("Recovery QC, Cheng-Prusoff, Arrhenius and repeated-measures upgrades work accurately", {
  # Recovery QC metrics
  r_br <- run_protein_assay(biochem_example("bradford"), method = "linear", blank_zero = TRUE)
  pos_idx <- r_br$standards$Concentration > 0
  pos_rec <- r_br$standards$Recovery_pct[pos_idx]
  expect_true(all(is.finite(r_br$standards$Residual)))
  expect_true(all(is.finite(pos_rec)))
  expect_true(all(pos_rec[r_br$standards$Concentration[pos_idx] >= 125] > 95 & pos_rec[r_br$standards$Concentration[pos_idx] >= 125] < 105))
  r_4pl_qc <- run_protein_assay(biochem_example("bca"), method = "4pl", blank_zero = TRUE)
  bca_rec <- r_4pl_qc$standards$Recovery_pct[r_4pl_qc$standards$Concentration > 0]
  expect_true(all(is.finite(bca_rec) & bca_rec >= 85 & bca_rec <= 115))

  # Cheng-Prusoff Ki converter
  cp <- calc_cheng_prusoff(ic50 = 12.5, substrate = 50, km = 25)
  expect_equal(cp$Ki[grepl("^Competitive", cp$Mechanism)], 12.5 / 3, tolerance = 1e-8)
  expect_equal(cp$Ki[grepl("^Non-competitive", cp$Mechanism)], 12.5, tolerance = 1e-8)
  expect_equal(cp$Ki[grepl("^Uncompetitive", cp$Mechanism)], 12.5 / 1.5, tolerance = 1e-8)

  # Arrhenius C vs K parity
  df_c <- biochem_example("arrhenius")
  r_c <- run_arrhenius(df_c, temp_unit = "C")
  df_k <- df_c; df_k[[1]] <- df_k[[1]] + 273.15
  r_k <- run_arrhenius(df_k, temp_unit = "K")
  expect_true(r_c$Ea_kJ_mol > 30 && r_c$r2 > 0.99)
  expect_equal(r_c$Ea_kJ_mol, r_k$Ea_kJ_mol, tolerance = 1e-6)
  expect_equal(r_c$Ea_kcal, r_k$Ea_kcal, tolerance = 1e-6)

  # Repeated-measures helpers & plots
  expect_equal(parse_numeric_levels(c("Day 0", "Day 10", "Day 21")), c(0, 10, 21))
  expect_null(parse_numeric_levels(c("Baseline", "Week 1")))

  tb_cg <- example_table("chick_growth")
  sp_ba <- utils::modifyList(default_spec("column"), list(graph_type = "before_after", ba_mean = TRUE))
  p_ba <- expect_no_warning(build_plot(tb_cg, sp_ba))
  expect_no_warning(ggplot2::ggplot_build(p_ba))
  expect_true(length(p_ba$layers) >= 4L)
  sc_ba <- run_bc_script_clean(plot_script(tb_cg, sp_ba))
  expect_equal(sc_ba$status, 0L, info = sc_ba$out)
  expect_true(sc_ba$has_file, info = sc_ba$out)

  tb_cm <- example_table("chick_mixed")
  sp_rm <- utils::modifyList(default_spec("grouped"), list(graph_type = "rm_spaghetti", rm_numeric_x = TRUE))
  p_rm <- expect_no_warning(build_plot(tb_cm, sp_rm))
  gb_rm <- expect_no_warning(ggplot2::ggplot_build(p_rm))
  xsc_rm <- gb_rm$layout$panel_scales_x[[1]]
  expect_true(inherits(xsc_rm, "ScaleContinuousPosition"))
  expect_equal(xsc_rm$get_breaks(), c(0, 10, 21))
  expect_equal(range(xsc_rm$range$range), c(0, 21), tolerance = 1.5)
  sc_rm <- run_bc_script_clean(plot_script(tb_cm, sp_rm))
  expect_equal(sc_rm$status, 0L, info = sc_rm$out)
  expect_true(sc_rm$has_file, info = sc_rm$out)

  rt_rm <- import_style_json(export_style_json(list(ba_mean = TRUE, rm_numeric_x = TRUE)))
  expect_true(isTRUE(rt_rm$ba_mean))
  expect_true(isTRUE(rt_rm$rm_numeric_x))
})

test_that("Per-tab biochem style panels remain completely isolated with zero cross-tab bleed", {
  ctx <- list(
    load_table = function(...) {},
    pin_plot   = function(...) {},
    apply_spec = function(...) {}
  )
  suppressWarnings(shiny::testServer(function(input, output, session) {
    bc <- biochem_server(input, output, session, ctx)
  }, {
    session$setInputs(
      bc_tabs = "assay", bc_assay_method = "4pl", bc_assay_blank = TRUE, bc_assay_show_unk = TRUE, bc_assay_view = "recovery",
      bca_title = "Assay Custom", bca_y_max = 135, bca_point_shape = 17,
      bcp_title = "", bck_title = "", bcb_title = "",
      bc_prog_tmin = 0, bc_prog_tmax = 40, bc_prog_tangents = TRUE, bc_prog_vary_shapes = FALSE,
      bc_example = "kinetics_inh", bc_kin_model = "inhibition", bc_kin_inh = "auto", bc_kin_view = "dixon",
      bc_kin_reps = TRUE, bc_kin_guides = TRUE, bc_kin_eq = TRUE, bc_kin_extend = TRUE,
      bc_cp_ic50 = 12.5, bc_cp_s = 50, bc_cp_km = 25,
      bc_bp_mode = "tm", bc_tm_norm = TRUE, bc_tm_label = "TgH", bc_tm_view = "derivative",
      bc_tm_guides = TRUE, bc_tm_labels = TRUE, bc_arr_unit = "C"
    )
    session$flushReact()

    expect_equal(bc$assay_plot()$labels$title, "Assay Custom")
    expect_equal(bc$get_bca_spec()$point_shape, 17L)

    # Zero bleed into Kinetics or Biophysics specs/plots
    expect_identical(bc$get_bck_spec()$title, "")
    expect_identical(bc$get_bcb_spec()$title, "")
    expect_false(identical(bc$kin_plot()$labels$title, "Assay Custom"))
    expect_false(identical(bc$bp_plot()$labels$title, "Assay Custom"))

    # Cheng-Prusoff and Derivative Tm outputs render
    expect_match(output$bc_cp_out$html, "Competitive", fixed = TRUE)
    expect_match(bc$bp_plot()$labels$title, "derivative", fixed = TRUE)

    # Switch to Arrhenius mode
    session$setInputs(bc_bp_mode = "arrhenius")
    session$flushReact()
    expect_match(output$bc_bp_tbl$html, "Ea =", fixed = TRUE)
    expect_false(identical(bc$bp_plot()$labels$title, "Assay Custom"))
  }))
})

test_that("kinetics and biophysics report 95% confidence intervals and units", {
  k <- run_enzyme_kinetics(biochem_example("kinetics_mm"), s_unit = "mM", v_unit = "uM/min")
  sm <- summary(k$fit)$coefficients; q <- stats::qt(0.975, stats::df.residual(k$fit))
  km <- k$params[k$params$Parameter == "Km", ]
  expect_equal(km$`95% CI low`, sm["Km", "Estimate"] - q * sm["Km", "Std. Error"], tolerance = 1e-10)
  expect_equal(km$`95% CI high`, sm["Km", "Estimate"] + q * sm["Km", "Std. Error"], tolerance = 1e-10)
  expect_equal(km$Unit, "mM"); expect_equal(k$params$Unit[k$params$Parameter == "Vmax"], "uM/min")
  # the Arrhenius slope interval equals confint() of the straight-line fit
  a <- run_arrhenius(biochem_example("arrhenius"))
  ci <- stats::confint(a$fit)["inv_t_1000", ]
  row <- a$summary[a$summary$Metric == "Arrhenius slope (-Ea / (1000 R))", ]
  expect_equal(unname(c(row$`95% CI low`, row$`95% CI high`)), unname(ci), tolerance = 1e-10)
  # Tm has its interval; the kinetics example column check no longer asks for an Inhibitor column
  t <- run_tm_melting(biochem_example("tm_melt"))
  expect_true(all(is.finite(unlist(t$params[t$params$Parameter == "Tm", c("95% CI low", "95% CI high")]))))
  expect_setequal(names(BC_ITEMS), c("assay", "progress", "kinetics", "inhibition", "tm", "arrhenius", "debye"))
  for (k2 in names(BC_ITEMS)) expect_true(all(BC_ITEMS[[k2]]$examples %in% BIOCHEM_EXAMPLES), info = k2)
})
