# Enzyme kinetics, protein assays & biophysics UI + server ---------------------

ui_biochem <- function() {
  bc_tpl_card <- function(id, icon_name, title, desc) {
    shiny::tags$button(
      id = id, type = "button", class = "action-button pw-mod-card",
      shiny::span(class = "pw-mod-icon", shiny::icon(icon_name)),
      shiny::div(
        shiny::div(class = "pw-mod-title", title),
        shiny::div(class = "pw-mod-desc", desc)
      )
    )
  }
  bslib::nav_panel("Enzyme kinetics & protein assays", value = "biochem", icon = shiny::icon("flask-vial"),
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(width = 305, title = "Enzyme kinetics & protein assays",
        shiny::tags$button(type = "button", class = "btn btn-sm btn-link pw-mod-back",
                           onclick = "Shiny.setInputValue('goto_start', Date.now(), {priority: 'event'})",
                           shiny::icon("arrow-left"), " Back to Start"),
        shiny::p(class = "small text-muted",
          "Bradford/BCA calibration & recovery QC, Beer-Lambert A280, progress-curve slopes, enzyme kinetics & inhibition diagnostics, Boltzmann Tm, Arrhenius Ea, DLS Debye Mw and templates."),
        shiny::selectInput("bc_example", "Example dataset", BIOCHEM_EXAMPLES, selected = "bradford"),
        shiny::div(class = "d-flex gap-1 mb-2",
          shiny::actionButton("bc_load_ex", "Load example", class = "btn-sm btn-outline-primary", icon = shiny::icon("flask")),
          shiny::actionButton("bc_blank_tbl", "Blank template", class = "btn-sm btn-outline-secondary")),
        shiny::fileInput("bc_import", "Import CSV / Excel table", accept = c(".csv", ".xlsx", ".xls", ".txt")),
        shiny::hr(class = "my-2"),
        shiny::p(class = "small text-muted mb-0",
          "Use each plot card's ", shiny::strong("Adjust the graph"), " panel to customise colours, point shapes, axis limits, titles, legends and themes independently.")
      ),
      bslib::navset_card_tab(id = "bc_tabs",
        bslib::nav_panel("Protein Assays & A280", value = "assay",
          bslib::layout_column_wrap(width = 1 / 2, fill = FALSE,
            bslib::card(
              bslib::card_header("Standard Curve Calibration (Bradford / BCA / Lowry)"),
              bslib::card_body(
                shiny::fluidRow(
                  shiny::column(6, shiny::selectInput("bc_assay_method", "Calibration model",
                    c("Linear (Beer's law)" = "linear", "Quadratic" = "quadratic", "4-parameter logistic (4PL)" = "4pl"))),
                  shiny::column(6, shiny::textInput("bc_assay_xunit", "Concentration unit", "\u00B5g/mL"))),
                shiny::fluidRow(
                  shiny::column(6, shiny::textInput("bc_assay_ylabel", "Signal axis label", "Absorbance (595 nm)")),
                  shiny::column(6, shiny::div(class = "pt-2",
                    shiny::checkboxInput("bc_assay_blank", "Subtract Blank / 0-std", TRUE),
                    shiny::checkboxInput("bc_assay_show_unk", "Highlight unknowns", TRUE)))),
                shiny::p(class = "small text-muted mb-1", "Edit plate replicates directly below (right-click to add/remove rows)."),
                shiny::uiOutput("bc_assay_hot_match"),
                rhandsontable::rHandsontableOutput("bc_assay_hot"),
                shiny::uiOutput("bc_assay_tbl"),
                shiny::div(class = "mt-2", shiny::downloadButton("bc_assay_xlsx", "Export results to Excel", class = "btn-sm btn-outline-primary"))
              )
            ),
            bslib::card(
              bslib::card_header("Calibration Curve & Beer-Lambert A280"),
              bslib::card_body(
                shiny::radioButtons("bc_assay_view", "Plot view",
                  c("Calibration curve" = "calibration", "Standard % recovery QC" = "recovery"),
                  selected = "calibration", inline = TRUE),
                preview_output("bc_assay_preview"),
                export_ui("bc_assay_plot", w = 6.5, h = 4.2, pin_id = "bc_pin_assay"),
                module_style_ui("bca_", palette = "Colour-blind safe (Okabe-Ito)", base_size = 13, bars = FALSE, sig = FALSE, order = FALSE, x_limits = TRUE),
                shiny::hr(class = "my-2"),
                shiny::h6(class = "fw-bold mb-2", "Direct UV A280 Quantification (Beer-Lambert)"),
                shiny::fluidRow(
                  shiny::column(6, shiny::numericInput("bc_a280_val", "A280 absorbance", 1.22, min = 0, step = 0.01)),
                  shiny::column(6, shiny::numericInput("bc_a280_eps", "Extinction coeff. (\u03B5, M\u207B\u00B9cm\u207B\u00B9)", 65000, min = 1, step = 100))),
                shiny::fluidRow(
                  shiny::column(6, shiny::numericInput("bc_a280_path", "Path length (cm)", 1.0, min = 0.01, step = 0.1)),
                  shiny::column(6, shiny::numericInput("bc_a280_dil", "Dilution factor", 1, min = 0.001, step = 0.5))),
                shiny::fluidRow(
                  shiny::column(6, shiny::numericInput("bc_a280_mw", "Molecular weight (optional)", 72426, min = 0, step = 100)),
                  shiny::column(6, shiny::selectInput("bc_a280_mw_unit", "MW unit", c("Da (g/mol)" = "Da", "kDa" = "kDa")))),
                shiny::uiOutput("bc_a280_out")
              )
            )
          )
        ),

        bslib::nav_panel("Enzyme Kinetics", value = "kinetics",
          bslib::accordion(open = FALSE, class = "mb-3",
            bslib::accordion_panel("Step 1 (optional): Extract Initial Velocities (v\u2080) from Progress Curves", icon = shiny::icon("stopwatch"),
              shiny::fluidRow(
                shiny::column(2, shiny::numericInput("bc_prog_tmin", "t min", 0, step = 5)),
                shiny::column(2, shiny::numericInput("bc_prog_tmax", "t max", 60, step = 5)),
                shiny::column(2, shiny::numericInput("bc_prog_eps", "\u03B5 (M\u207B\u00B9cm\u207B\u00B9)", NA, min = 1)),
                shiny::column(3, shiny::div(class = "pt-2",
                  shiny::checkboxInput("bc_prog_tangents", "Show linear-window tangents", TRUE),
                  shiny::checkboxInput("bc_prog_vary_shapes", "Distinct symbols per trace", FALSE))),
                shiny::column(3, shiny::div(class = "pt-2 d-flex flex-wrap gap-1",
                  shiny::actionButton("bc_prog_to_kin", "Send v\u2080 to Kinetics", class = "btn-sm btn-primary", icon = shiny::icon("arrow-right")),
                  shiny::actionButton("bc_open_prog", "Open in Graph", class = "btn-sm btn-outline-secondary", icon = shiny::icon("up-right-from-square"))))),
              bslib::layout_column_wrap(width = 1 / 2, fill = FALSE,
                shiny::div(
                  shiny::uiOutput("bc_prog_hot_match"),
                rhandsontable::rHandsontableOutput("bc_prog_hot"),
                  shiny::uiOutput("bc_prog_tbl")),
                shiny::div(
                  preview_output("bc_prog_preview"),
                  export_ui("bc_prog_plot", w = 7, h = 4.2, pin_id = "bc_pin_prog"),
                  module_style_ui("bcp_", palette = "Colour-blind safe (Okabe-Ito)", base_size = 13, bars = FALSE, sig = FALSE, order = FALSE, x_limits = TRUE))
              )
            )
          ),
          bslib::layout_column_wrap(width = 1 / 2, fill = FALSE,
            bslib::card(
              bslib::card_header("Kinetic Data & Model Selection"),
              bslib::card_body(
                shiny::fluidRow(
                  shiny::column(6, shiny::selectInput("bc_kin_model", "Kinetic model",
                    c("Michaelis-Menten" = "mm",
                      "Allosteric (Hill sigmoidal)" = "hill",
                      "Substrate inhibition" = "substrate_inh",
                      "Enzyme inhibition (multi-[I])" = "inhibition"))),
                  shiny::column(6, shiny::selectInput("bc_kin_view", "Plot view",
                    c("Saturation curve (v\u2080 vs [S])" = "saturation",
                      "Residuals (fit diagnostic)" = "residuals",
                      "Lineweaver-Burk (1/v\u2080 vs 1/[S])" = "lineweaver_burk",
                      "Hanes-Woolf ([S]/v\u2080 vs [S])" = "hanes_woolf",
                      "Eadie-Hofstee (v\u2080 vs v\u2080/[S])" = "eadie_hofstee",
                      "Dixon plot (1/v\u2080 vs [I])" = "dixon",
                      "Cornish-Bowden ([S]/v\u2080 vs [I])" = "cornish_bowden",
                      "Hill plot (log[v/(Vmax-v)] vs log[S])" = "hill_plot")))),
                shiny::fluidRow(
                  shiny::column(6, shiny::conditionalPanel("input.bc_kin_model == 'inhibition'",
                    shiny::selectInput("bc_kin_inh", "Inhibition mechanism",
                      c("Auto (select lowest AIC)" = "auto",
                        "Competitive" = "competitive",
                        "Non-competitive" = "noncompetitive",
                        "Uncompetitive" = "uncompetitive",
                        "Mixed" = "mixed")))),
                  shiny::column(6, shiny::numericInput("bc_kin_etot", "Total enzyme [E]\u209C (for kcat, optional)", NA, min = 0))),
                shiny::div(class = "d-flex flex-wrap gap-3 mb-2",
                  shiny::checkboxInput("bc_kin_reps", "Show replicates", TRUE),
                  shiny::checkboxInput("bc_kin_guides", "Show Km / Vmax guides", TRUE),
                  shiny::checkboxInput("bc_kin_eq", "Show fit equation", TRUE),
                  shiny::checkboxInput("bc_kin_extend", "Extend linear axes to intercepts", TRUE)),
                shiny::uiOutput("bc_kin_hot_match"),
                rhandsontable::rHandsontableOutput("bc_kin_hot"),
                shiny::uiOutput("bc_kin_tbl"),
                shiny::div(class = "mt-2 d-flex flex-wrap gap-2",
                  shiny::downloadButton("bc_kin_xlsx", "Export kinetics to Excel", class = "btn-sm btn-outline-primary"),
                  shiny::actionButton("bc_open_kin", "Open in Graph Editor", class = "btn-sm btn-outline-secondary", icon = shiny::icon("up-right-from-square")))
              )
            ),
            bslib::card(
              bslib::card_header("Kinetics Plot & Cheng-Prusoff Calculator"),
              bslib::card_body(
                preview_output("bc_kin_preview"),
                export_ui("bc_kin_plot", w = 6.5, h = 4.2, pin_id = "bc_pin_kin"),
                module_style_ui("bck_", palette = "Colour-blind safe (Okabe-Ito)", base_size = 13, bars = FALSE, sig = FALSE, order = FALSE, x_limits = TRUE),
                shiny::hr(class = "my-2"),
                shiny::h6(class = "fw-bold mb-2", "Cheng-Prusoff IC\u2085\u2080 \u2192 K\u1D62 Converter"),
                shiny::fluidRow(
                  shiny::column(4, shiny::numericInput("bc_cp_ic50", "IC\u2085\u2080 (\u00B5M)", 12.5, min = 1e-9, step = 0.5)),
                  shiny::column(4, shiny::numericInput("bc_cp_s", "Substrate [S] (\u00B5M)", 50, min = 0, step = 5)),
                  shiny::column(4, shiny::numericInput("bc_cp_km", "Km (\u00B5M)", 25, min = 1e-9, step = 5))),
                shiny::uiOutput("bc_cp_out")
              )
            )
          )
        ),

        bslib::nav_panel("Protein Biophysics (Tm, Arrhenius & DLS)", value = "biophys",
          bslib::layout_column_wrap(width = 1 / 2, fill = FALSE,
            bslib::card(
              bslib::card_header("Biophysics Dataset & Model"),
              bslib::card_body(
                shiny::radioButtons("bc_bp_mode", "Analysis",
                  c("Thermal melting Tm (Boltzmann two-state fit)" = "tm",
                    "Arrhenius activation energy (Ea from ln k vs 1/T)" = "arrhenius",
                    "DLS Debye plot (Molecular mass Mw & A2)" = "debye"),
                  inline = FALSE),
                shiny::conditionalPanel("input.bc_bp_mode == 'tm'",
                  shiny::fluidRow(
                    shiny::column(6, shiny::checkboxInput("bc_tm_norm", "Normalise to Fraction Native [0..1]", TRUE)),
                    shiny::column(6, shiny::textInput("bc_tm_label", "Protein name", "TgH at pH 6.0"))),
                  shiny::fluidRow(
                    shiny::column(6, shiny::radioButtons("bc_tm_view", "Tm plot view",
                      c("Melting curve" = "sigmoidal", "First derivative (-dY/dT)" = "derivative"),
                      selected = "sigmoidal", inline = TRUE)),
                    shiny::column(6, shiny::div(class = "pt-2",
                      shiny::checkboxInput("bc_tm_guides", "Show Tm drop-line guides", TRUE),
                      shiny::checkboxInput("bc_tm_labels", "Show Tm & state labels", TRUE))))),
                shiny::conditionalPanel("input.bc_bp_mode == 'arrhenius'",
                  shiny::radioButtons("bc_arr_unit", "Input temperature unit",
                    c("Celsius (\u00B0C)" = "C", "Kelvin (K)" = "K"), selected = "C", inline = TRUE)),
                shiny::uiOutput("bc_bp_hot_match"),
                rhandsontable::rHandsontableOutput("bc_bp_hot"),
                shiny::uiOutput("bc_bp_tbl"),
                shiny::div(class = "mt-2",
                  shiny::actionButton("bc_open_bp", "Open in Graph Editor", class = "btn-sm btn-outline-secondary", icon = shiny::icon("up-right-from-square")))
              )
            ),
            bslib::card(
              bslib::card_header("Biophysics Publication Plot"),
              bslib::card_body(
                preview_output("bc_bp_preview"),
                export_ui("bc_bp_plot", w = 6.5, h = 4.2, pin_id = "bc_pin_bp"),
                module_style_ui("bcb_", palette = "Colour-blind safe (Okabe-Ito)", base_size = 13, bars = FALSE, sig = FALSE, order = FALSE, x_limits = TRUE)
              )
            )
          )
        ),

        bslib::nav_panel("Plot Templates", value = "templates",
          bslib::card_body(
            shiny::p(class = "small text-muted mb-3",
              "Launch any publication biochemistry template directly in the main Graph editor with pre-configured axes, box frames, minor ticks and legends."),
            shiny::div(class = "pw-mod-grid",
              bc_tpl_card("bc_tpl_uvvis", "wave-square", "UV-Vis Spectrum + Peak Arrows",
                "Wavelength scan (280/340 nm) with automatic peak detection, dashed callout arrows and minor ticks."),
              bc_tpl_card("bc_tpl_fplc", "chart-line", "FPLC Dual-Y Chromatogram",
                "Absorbance (mAu) left axis + Buffer-B (% B) right axis + top Fraction X-axis + inside framed legend."),
              bc_tpl_card("bc_tpl_plddt", "dna", "AlphaFold Predicted LDDT",
                "Continuous confidence curve dynamically coloured by <50, 50-70, 70-90 and >90 cut-off bands."),
              bc_tpl_card("bc_tpl_progress", "shapes", "Multi-Series Progress Curves",
                "Enzyme time-course traces with 15 distinct point symbols, solid lines and inside-frame legend."),
              bc_tpl_card("bc_tpl_tm", "temperature-half", "Boltzmann Thermal Melting Curve",
                "Two-state melting curve with dashed crosshair drop-line to Tm and embedded fit summary box."),
              bc_tpl_card("bc_tpl_bar", "chart-bar", "Thermal Stability Bar + Trendline",
                "Significance-shaded grey bars, upper-only error bars and red top-centre connecting polyline.")
            )
          )
        )
      )
    )
  )
}

biochem_server <- function(input, output, session, ctx) {
  shiny::observeEvent(input$start_biochem, bslib::nav_select("nav", "biochem"))

  # Mutable state per module sub-workflow
  rv_bc <- shiny::reactiveValues(
    assay     = biochem_example("bradford"),
    prog      = biochem_example("progress"),
    kin       = biochem_example("kinetics_mm"),
    tm        = biochem_example("tm_melt"),
    arrhenius = biochem_example("arrhenius"),
    debye     = biochem_example("debye")
  )

  # Independent style state per plot panel (zero cross-tab bleed)
  bca_items <- shiny::reactive(c("Standards", "Unknowns"))
  bcp_items <- shiny::reactive({
    d <- rv_bc$prog
    if (is.data.frame(d) && ncol(d) >= 2L) names(d)[-1] else "Trace"
  })
  bck_items <- shiny::reactive({
    r <- tryCatch(kin_res(), error = function(e) NULL)
    if (!is.null(r) && is.null(r$.err)) {
      vw <- input$bc_kin_view %||% "saturation"
      if (vw %in% c("dixon", "cornish_bowden") && identical(r$model, "inhibition")) {
        s_vals <- sort(unique(r$long$S[is.finite(r$long$S) & r$long$S > 0]))
        if (length(s_vals)) return(paste0("[S] = ", s_vals))
      }
      return(levels(r$long$Series))
    }
    "Velocity"
  })
  bcb_items <- shiny::reactive(c("Observed", "Fitted"))

  get_bca_spec <- module_style_server(input, output, "bca_", bca_items, palette = "Colour-blind safe (Okabe-Ito)")
  get_bcp_spec <- module_style_server(input, output, "bcp_", bcp_items, palette = "Colour-blind safe (Okabe-Ito)")
  get_bck_spec <- module_style_server(input, output, "bck_", bck_items, palette = "Colour-blind safe (Okabe-Ito)")
  get_bcb_spec <- module_style_server(input, output, "bcb_", bcb_items, palette = "Colour-blind safe (Okabe-Ito)")

  # Load selected bundled example into matching sub-workflow and focus that tab
  shiny::observeEvent(input$bc_load_ex, {
    id <- input$bc_example %||% "bradford"
    d <- biochem_example(id)
    if (id %in% c("bradford", "bca")) {
      rv_bc$assay <- d
      shiny::updateSelectInput(session, "bc_assay_method", selected = if (id == "bca") "4pl" else "linear")
      bslib::nav_select("bc_tabs", "assay")
    } else if (id == "progress") {
      rv_bc$prog <- d
      bslib::nav_select("bc_tabs", "kinetics")
    } else if (startsWith(id, "kinetics_")) {
      rv_bc$kin <- d
      mod_map <- c(kinetics_mm = "mm", kinetics_hill = "hill", kinetics_sub_inh = "substrate_inh", kinetics_inh = "inhibition")
      shiny::updateSelectInput(session, "bc_kin_model", selected = mod_map[[id]] %||% "mm")
      bslib::nav_select("bc_tabs", "kinetics")
    } else if (id == "tm_melt") {
      rv_bc$tm <- d
      shiny::updateRadioButtons(session, "bc_bp_mode", selected = "tm")
      bslib::nav_select("bc_tabs", "biophys")
    } else if (id == "arrhenius") {
      rv_bc$arrhenius <- d
      shiny::updateRadioButtons(session, "bc_bp_mode", selected = "arrhenius")
      bslib::nav_select("bc_tabs", "biophys")
    } else if (id == "debye") {
      rv_bc$debye <- d
      shiny::updateRadioButtons(session, "bc_bp_mode", selected = "debye")
      bslib::nav_select("bc_tabs", "biophys")
    }
    shiny::showNotification(sprintf("Loaded example: %s", names(BIOCHEM_EXAMPLES)[match(id, BIOCHEM_EXAMPLES)] %||% id), duration = 2.5)
  })

  # Reset blank template for active tab
  shiny::observeEvent(input$bc_blank_tbl, {
    tab <- input$bc_tabs %||% "assay"
    if (tab == "assay") {
      rv_bc$assay <- data.frame(
        Role = c(rep("Standard", 6), rep("Unknown", 3)),
        Name = c(paste0("Std_", 1:6), paste0("Sample_", 1:3)),
        Concentration = c(0, 50, 100, 250, 500, 1000, NA_real_, NA_real_, NA_real_),
        Dilution = rep(1, 9), Rep1 = rep(NA_real_, 9), Rep2 = rep(NA_real_, 9), stringsAsFactors = FALSE)
    } else if (tab == "kinetics") {
      rv_bc$kin <- if (identical(input$bc_kin_model, "inhibition")) {
        data.frame(Substrate = rep(NA_real_, 8), Inhibitor = rep(NA_real_, 8), Rep1 = rep(NA_real_, 8), Rep2 = rep(NA_real_, 8))
      } else {
        data.frame(Substrate = rep(NA_real_, 8), Rep1 = rep(NA_real_, 8), Rep2 = rep(NA_real_, 8))
      }
    } else if (tab == "biophys") {
      mode <- input$bc_bp_mode %||% "tm"
      if (mode == "debye") rv_bc$debye <- data.frame(Concentration = rep(NA_real_, 5), KC_R = rep(NA_real_, 5))
      else if (mode == "arrhenius") rv_bc$arrhenius <- data.frame(Temperature_C = seq(20, 45, by = 5), Rate_k = rep(NA_real_, 6))
      else rv_bc$tm <- data.frame(Temperature = seq(20, 90, by = 5), Response = rep(NA_real_, 15))
    }
  })

  # Import CSV / Excel file into active tab
  shiny::observeEvent(input$bc_import, {
    f <- input$bc_import; shiny::req(f)
    df <- tryCatch(read_any(f$datapath, f$name), error = function(e) {
      shiny::showNotification(paste("Import failed:", conditionMessage(e)), type = "error", duration = 6); NULL
    })
    shiny::req(is.data.frame(df), nrow(df) > 0)
    tab <- input$bc_tabs %||% "assay"
    if (tab == "assay") rv_bc$assay <- df
    else if (tab == "kinetics") rv_bc$kin <- df
    else {
      mode <- input$bc_bp_mode %||% "tm"
      if (mode == "debye") rv_bc$debye <- df
      else if (mode == "arrhenius") rv_bc$arrhenius <- df
      else rv_bc$tm <- df
    }
    shiny::showNotification(sprintf("Imported %s (%d rows).", f$name, nrow(df)), duration = 3)
  })

  # 1. Protein Assay + A280 ----------------------------------------------------
  output$bc_assay_hot <- rhandsontable::renderRHandsontable({
    mod_grid(rv_bc$assay, height = 270)
  })
  shiny::observeEvent(input$bc_assay_hot, {
    d <- tryCatch(rhandsontable::hot_to_r(input$bc_assay_hot), error = function(e) NULL)
    if (is.data.frame(d)) rv_bc$assay <- d
  })

  assay_res <- shiny::reactive({
    tryCatch(
      run_protein_assay(
        bc_mapped("assay"),
        method = input$bc_assay_method %||% "linear",
        blank_zero = isTRUE(input$bc_assay_blank),
        x_unit = input$bc_assay_xunit %||% "\u00B5g/mL",
        y_label = input$bc_assay_ylabel %||% "Absorbance"
      ),
      error = function(e) list(.err = conditionMessage(e))
    )
  })
  assay_plot_obj <- shiny::reactive({
    r <- assay_res()
    if (!is.null(r$.err)) {
      return(ggplot2::ggplot() + ggplot2::annotate("text", 0, 0, label = r$.err) + ggplot2::theme_void())
    }
    tryCatch(
      plot_protein_assay(r, spec = get_bca_spec(),
        show_unknowns = isTRUE(input$bc_assay_show_unk),
        view = input$bc_assay_view %||% "calibration"),
      error = function(e) ggplot2::ggplot() + ggplot2::annotate("text", 0, 0, label = conditionMessage(e)) + ggplot2::theme_void()
    )
  })
  output$bc_assay_preview <- preview_image(assay_plot_obj, input, session, "bc_assay_plot")
  output$bc_assay_plot_dl <- export_handler(input, "bc_assay_plot", assay_plot_obj, "protein_assay_curve")
  shiny::observeEvent(input$bc_pin_assay, ctx$pin_plot("Protein calibration curve", assay_plot_obj(), list(source = "biochem")))

  output$bc_assay_tbl <- shiny::renderUI({
    r <- assay_res()
    if (!is.null(r$.err)) return(shiny::div(class = "alert alert-warning mt-2 mb-0 small", r$.err))
    rec_vals <- r$standards$Recovery_pct
    rec_vals <- rec_vals[is.finite(rec_vals)]
    rec_txt <- if (length(rec_vals)) sprintf(" | Std recovery: %.1f\u2013%.1f%%", min(rec_vals), max(rec_vals)) else ""
    show_rec <- identical(input$bc_assay_view %||% "calibration", "recovery")
    shiny::tagList(
      shiny::p(class = "small text-muted mt-2 mb-1",
               sprintf("Fit: %s | R\u00B2 = %.4f | RMSE = %.4f%s | %s",
                       toupper(r$method), r$r2 %||% NA_real_, r$rmse %||% NA_real_, rec_txt, r$blank_note)),
      if (show_rec) shiny::tagList(
        shiny::strong(class = "small d-block mt-1 mb-1", "Standard back-calculated recovery QC (85\u2013115% bioanalytical acceptance band)"),
        shiny::HTML(knitr_table(mod_fmt(
          r$standards[, intersect(c("Name", "Concentration", "Mean_Signal", "Back_Calc_Conc", "Recovery_pct", "Residual"), names(r$standards)), drop = FALSE],
          list(Mean_Signal = 3, Back_Calc_Conc = 2, Recovery_pct = 1, Residual = 4))))
      ) else if (nrow(r$unknowns) > 0) shiny::HTML(knitr_table(mod_fmt(r$unknowns, list(
        Raw_Mean = 3, Corrected_Mean = 3, SD = 3, CV_pct = 1, Interpolated_Conc = 2, Final_Conc = 2
      ))))
      else shiny::p(class = "small text-muted", "Add Unknown sample rows to compute interpolated concentrations.")
    )
  })
  output$bc_assay_xlsx <- shiny::downloadHandler(
    filename = function() "protein_assay_results.xlsx",
    content = function(file) {
      r <- assay_res()
      if (!is.null(r$.err)) stop(r$.err)
      writexl::write_xlsx(list(Unknowns = r$unknowns, Standards = r$standards, Parameters = r$params), file)
    }
  )

  a280_res <- shiny::reactive({
    tryCatch(
      calc_a280(
        input$bc_a280_val, input$bc_a280_eps,
        path_len = input$bc_a280_path %||% 1,
        dilution = input$bc_a280_dil %||% 1,
        mw = input$bc_a280_mw %||% NA_real_,
        mw_unit = input$bc_a280_mw_unit %||% "Da"
      ),
      error = function(e) list(.err = conditionMessage(e))
    )
  })
  output$bc_a280_out <- shiny::renderUI({
    r <- a280_res()
    if (!is.null(r$.err)) return(shiny::div(class = "alert alert-warning small mb-0", r$.err))
    mg_txt <- if (is.finite(r$Conc_mg_mL)) sprintf(" | <strong>%.3f mg/mL</strong>", r$Conc_mg_mL) else ""
    shiny::div(class = "alert alert-info py-2 px-3 small mb-0",
      shiny::HTML(sprintf("Calculated concentration: <strong>%.2f \u00B5M</strong> (%.3e M)%s",
                          r$Conc_uM, r$Conc_M, mg_txt)))
  })

  # 2. Enzyme Progress & Kinetics ----------------------------------------------
  output$bc_prog_hot <- rhandsontable::renderRHandsontable({
    mod_grid(rv_bc$prog, height = 220)
  })
  shiny::observeEvent(input$bc_prog_hot, {
    d <- tryCatch(rhandsontable::hot_to_r(input$bc_prog_hot), error = function(e) NULL)
    if (is.data.frame(d)) rv_bc$prog <- d
  })
  prog_res <- shiny::reactive({
    tryCatch(
      extract_initial_velocities(
        bc_mapped("prog"),
        t_min = input$bc_prog_tmin %||% 0,
        t_max = input$bc_prog_tmax %||% Inf,
        eps   = input$bc_prog_eps %||% NA_real_
      ),
      error = function(e) list(.err = conditionMessage(e))
    )
  })
  prog_plot_obj <- shiny::reactive({
    tryCatch(
      plot_progress_curves(bc_mapped("prog"), t_min = input$bc_prog_tmin, t_max = input$bc_prog_tmax,
        spec = get_bcp_spec(),
        vary_shapes = isTRUE(input$bc_prog_vary_shapes),
        show_tangents = isTRUE(input$bc_prog_tangents)),
      error = function(e) ggplot2::ggplot() + ggplot2::annotate("text", 0, 0, label = conditionMessage(e)) + ggplot2::theme_void()
    )
  })
  output$bc_prog_preview <- preview_image(prog_plot_obj, input, session, "bc_prog_plot")
  output$bc_prog_plot_dl <- export_handler(input, "bc_prog_plot", prog_plot_obj, "reaction_progress")
  shiny::observeEvent(input$bc_pin_prog, ctx$pin_plot("Reaction progress curves", prog_plot_obj(), list(source = "biochem")))
  shiny::observeEvent(input$bc_open_prog, {
    shiny::req(is.data.frame(rv_bc$prog), ncol(rv_bc$prog) >= 2L)
    launch_tpl(
      list(type = "xy", paired = FALSE, data = rv_bc$prog),
      bc_to_graph_spec(get_bcp_spec(), list(
        graph_type = "line", vary_shapes = isTRUE(input$bc_prog_vary_shapes),
        panel_border = get_bcp_spec()$panel_border %||% "box", minor_ticks = TRUE))
    )
  })
  output$bc_prog_tbl <- shiny::renderUI({
    r <- prog_res()
    if (!is.null(r$.err)) return(shiny::div(class = "alert alert-warning mt-2 small", r$.err))
    shiny::HTML(knitr_table(mod_fmt(r$summary, list(Slope = 5, SE = 5, R2 = 4, Converted_Rate = 4))))
  })
  shiny::observeEvent(input$bc_prog_to_kin, {
    r <- prog_res(); shiny::req(is.null(r$.err))
    sm <- r$summary
    keep <- sm[is.finite(sm$Substrate_Hint) & is.finite(sm$Converted_Rate) & sm$Substrate_Hint > 0, , drop = FALSE]
    if (nrow(keep) < 3L) {
      shiny::showNotification("Need at least 3 progress columns with numeric substrate concentrations in their names (e.g. DOP_0.03_mM).", type = "warning", duration = 5)
      return()
    }
    rv_bc$kin <- data.frame(Substrate = keep$Substrate_Hint, v0 = keep$Converted_Rate, stringsAsFactors = FALSE)
    shiny::updateSelectInput(session, "bc_kin_model", selected = "mm")
    shiny::showNotification(sprintf("Sent %d initial velocities to the Enzyme Kinetics table.", nrow(keep)), duration = 3)
  })

  output$bc_kin_hot <- rhandsontable::renderRHandsontable({
    mod_grid(rv_bc$kin, height = 260)
  })
  shiny::observeEvent(input$bc_kin_hot, {
    d <- tryCatch(rhandsontable::hot_to_r(input$bc_kin_hot), error = function(e) NULL)
    if (is.data.frame(d)) rv_bc$kin <- d
  })
  kin_res <- shiny::reactive({
    tryCatch(
      run_enzyme_kinetics(
        bc_mapped("kin"),
        model = input$bc_kin_model %||% "mm",
        inh_type = input$bc_kin_inh %||% "auto",
        e_tot = input$bc_kin_etot %||% NA_real_
      ),
      error = function(e) list(.err = conditionMessage(e))
    )
  })
  kin_plot_obj <- shiny::reactive({
    r <- kin_res()
    if (!is.null(r$.err)) {
      return(ggplot2::ggplot() + ggplot2::annotate("text", 0, 0, label = r$.err) + ggplot2::theme_void())
    }
    tryCatch(
      plot_kinetics(r,
        view = input$bc_kin_view %||% "saturation",
        spec = get_bck_spec(),
        show_reps = isTRUE(input$bc_kin_reps),
        show_guides = isTRUE(input$bc_kin_guides),
        show_eq = isTRUE(input$bc_kin_eq),
        extend_axes = isTRUE(input$bc_kin_extend)),
      error = function(e) ggplot2::ggplot() + ggplot2::annotate("text", 0, 0, label = conditionMessage(e)) + ggplot2::theme_void()
    )
  })
  output$bc_kin_preview <- preview_image(kin_plot_obj, input, session, "bc_kin_plot")
  output$bc_kin_plot_dl <- export_handler(input, "bc_kin_plot", kin_plot_obj, "enzyme_kinetics")
  shiny::observeEvent(input$bc_pin_kin, ctx$pin_plot("Enzyme kinetics", kin_plot_obj(), list(source = "biochem")))
  shiny::observeEvent(input$bc_open_kin, {
    r <- kin_res()
    if (!is.null(r$.err)) {
      shiny::showNotification(r$.err, type = "warning", duration = 4)
      return()
    }
    if (identical(r$model, "inhibition")) {
      sm <- r$summary
      lv <- levels(r$long$Series)
      wide <- data.frame(Substrate = sort(unique(sm$S)), check.names = FALSE)
      for (sr in lv) {
        sub <- sm[as.character(sm$Series) == sr, , drop = FALSE]
        wide[[sr]] <- sub$Mean[match(wide$Substrate, sub$S)]
      }
      launch_tpl(
        list(type = "xy", paired = FALSE, data = wide),
        bc_to_graph_spec(get_bck_spec(), list(graph_type = "line", panel_border = get_bck_spec()$panel_border %||% "box", minor_ticks = TRUE))
      )
    } else {
      gt_open <- if (identical(input$bc_kin_model, "mm") || identical(input$bc_kin_model, "hill")) "curve_fit" else "scatter"
      cm_open <- if (identical(input$bc_kin_model, "hill")) "hill" else "mm"
      launch_tpl(
        list(type = "xy", paired = FALSE, data = rv_bc$kin),
        bc_to_graph_spec(get_bck_spec(), list(
          graph_type = gt_open, curve_model = cm_open,
          panel_border = get_bck_spec()$panel_border %||% "box", minor_ticks = TRUE))
      )
    }
  })
  output$bc_kin_tbl <- shiny::renderUI({
    r <- kin_res()
    if (!is.null(r$.err)) return(shiny::div(class = "alert alert-warning mt-2 mb-0 small", r$.err))
    shiny::tagList(
      shiny::p(class = "small text-muted mt-2 mb-1",
               sprintf("Selected model: %s | R\u00B2 = %.4f | RMSE = %.4f | AIC = %.1f", r$model_label, r$r2 %||% NA_real_, r$rmse %||% NA_real_, r$aic %||% NA_real_)),
      shiny::HTML(knitr_table(mod_fmt(r$params, list(Estimate = 4, SE = 4)))),
      if (!is.null(r$compare) && nrow(r$compare) > 1L) shiny::tagList(
        shiny::strong(class = "small d-block mt-2 mb-1", "Model comparison (AIC)"),
        shiny::HTML(knitr_table(mod_fmt(r$compare, list(AIC = 1, Delta_AIC = 2, Weight = 3, R2 = 4, RMSE = 4))))
      )
    )
  })
  output$bc_cp_out <- shiny::renderUI({
    r <- tryCatch(
      calc_cheng_prusoff(input$bc_cp_ic50, input$bc_cp_s, input$bc_cp_km),
      error = function(e) list(.err = conditionMessage(e))
    )
    if (!is.null(r$.err)) return(shiny::div(class = "alert alert-warning small mb-0", r$.err))
    shiny::HTML(knitr_table(mod_fmt(r, list(Ki = 4))))
  })
  output$bc_kin_xlsx <- shiny::downloadHandler(
    filename = function() "enzyme_kinetics_results.xlsx",
    content = function(file) {
      r <- kin_res()
      if (!is.null(r$.err)) stop(r$.err)
      sheets <- list(Parameters = r$params, Comparison = r$compare, Data = r$long)
      writexl::write_xlsx(sheets, file)
    }
  )

  # 3. Protein Biophysics (Tm, Arrhenius & DLS Debye) --------------------------
  bp_data <- shiny::reactive({
    switch(input$bc_bp_mode %||% "tm",
      debye     = rv_bc$debye,
      arrhenius = rv_bc$arrhenius,
      rv_bc$tm
    )
  })
  output$bc_bp_hot <- rhandsontable::renderRHandsontable({
    mod_grid(bp_data(), height = 270)
  })
  # Match your columns (R/col_match.R): each analysis' columns are read from its code
  BC_FUN <- c(assay = "run_protein_assay", prog = "extract_initial_velocities", kin = "run_enzyme_kinetics",
              tm = "run_tm_melting", arrhenius = "run_arrhenius", debye = "run_debye")
  bc_schemas <- lapply(BC_FUN, assay_schema)
  bc_mapped <- function(k) col_match_data(input, "bcmap_", k, rv_bc[[k]], bc_schemas[[k]])$data
  for (gk in list(c("bc_assay_hot", "assay"), c("bc_prog_hot", "prog"), c("bc_kin_hot", "kin"))) local({
    g <- gk[1]; k <- gk[2]
    col_match_server(input, output, g, function() k, function(x) rv_bc[[x]], function(x) bc_schemas[[x]], "bcmap_")
  })
  # right-click column menu on every assay table (R/app_modules.R, mod_grid_edit())
  mod_grid_edit(input, output, session, "bc_assay_hot", function() rv_bc$assay, function(d) rv_bc$assay <- d)
  mod_grid_edit(input, output, session, "bc_prog_hot", function() rv_bc$prog, function(d) rv_bc$prog <- d)
  mod_grid_edit(input, output, session, "bc_kin_hot", function() rv_bc$kin, function(d) rv_bc$kin <- d)
  bp_key <- function() switch(input$bc_bp_mode %||% "tm", debye = "debye", arrhenius = "arrhenius", "tm")
  mod_grid_edit(input, output, session, "bc_bp_hot", function() rv_bc[[bp_key()]], function(d) rv_bc[[bp_key()]] <- d)
  col_match_server(input, output, "bc_bp_hot", bp_key, function(x) rv_bc[[x]], function(x) bc_schemas[[x]], "bcmap_")
  shiny::observeEvent(input$bc_bp_hot, {
    d <- tryCatch(rhandsontable::hot_to_r(input$bc_bp_hot), error = function(e) NULL)
    if (is.data.frame(d)) {
      mode <- input$bc_bp_mode %||% "tm"
      if (mode == "debye") rv_bc$debye <- d
      else if (mode == "arrhenius") rv_bc$arrhenius <- d
      else rv_bc$tm <- d
    }
  })
  bp_res <- shiny::reactive({
    mode <- input$bc_bp_mode %||% "tm"
    tryCatch(
      switch(mode,
        debye     = run_debye(bc_mapped("debye")),
        arrhenius = run_arrhenius(bc_mapped("arrhenius"), temp_unit = input$bc_arr_unit %||% "C"),
        run_tm_melting(bc_mapped("tm"), normalise = isTRUE(input$bc_tm_norm))
      ),
      error = function(e) list(.err = conditionMessage(e))
    )
  })
  bp_plot_obj <- shiny::reactive({
    r <- bp_res()
    if (!is.null(r$.err)) {
      return(ggplot2::ggplot() + ggplot2::annotate("text", 0, 0, label = r$.err) + ggplot2::theme_void())
    }
    mode <- input$bc_bp_mode %||% "tm"
    tryCatch(
      switch(mode,
        debye     = plot_debye(r, spec = get_bcb_spec()),
        arrhenius = plot_arrhenius(r, spec = get_bcb_spec()),
        plot_tm_melting(r, spec = get_bcb_spec(),
          label = input$bc_tm_label %||% "Protein",
          view = input$bc_tm_view %||% "sigmoidal",
          show_guides = isTRUE(input$bc_tm_guides),
          show_labels = isTRUE(input$bc_tm_labels))
      ),
      error = function(e) ggplot2::ggplot() + ggplot2::annotate("text", 0, 0, label = conditionMessage(e)) + ggplot2::theme_void()
    )
  })
  output$bc_bp_preview <- preview_image(bp_plot_obj, input, session, "bc_bp_plot")
  output$bc_bp_plot_dl <- export_handler(input, "bc_bp_plot", bp_plot_obj, "biophysics_plot")
  shiny::observeEvent(input$bc_pin_bp, ctx$pin_plot("Protein biophysics", bp_plot_obj(), list(source = "biochem")))
  shiny::observeEvent(input$bc_open_bp, {
    mode <- input$bc_bp_mode %||% "tm"
    sp <- get_bcb_spec()
    if (mode == "debye") {
      launch_tpl(list(type = "xy", paired = FALSE, data = rv_bc$debye),
        bc_to_graph_spec(sp, list(graph_type = "scatter", fit_line = TRUE, panel_border = sp$panel_border %||% "box", minor_ticks = TRUE)))
    } else if (mode == "arrhenius") {
      r <- bp_res()
      if (!is.null(r$.err)) { shiny::showNotification(r$.err, type = "warning", duration = 4); return() }
      df_arr <- data.frame(`1000/T (1/K)` = r$data$invT_1000, `ln(k)` = r$data$ln_k, check.names = FALSE)
      launch_tpl(list(type = "xy", paired = FALSE, data = df_arr),
        bc_to_graph_spec(sp, list(graph_type = "scatter", fit_line = TRUE, panel_border = sp$panel_border %||% "box", minor_ticks = TRUE)))
    } else {
      launch_tpl(list(type = "xy", paired = FALSE, data = rv_bc$tm),
        bc_to_graph_spec(sp, list(graph_type = "curve_fit", curve_model = "boltzmann",
          curve_drop_mid = TRUE, curve_eq_box = TRUE,
          panel_border = sp$panel_border %||% "box", minor_ticks = TRUE)))
    }
  })
  output$bc_bp_tbl <- shiny::renderUI({
    r <- bp_res()
    if (!is.null(r$.err)) return(shiny::div(class = "alert alert-warning mt-2 mb-0 small", r$.err))
    mode <- input$bc_bp_mode %||% "tm"
    if (mode == "debye") {
      shiny::tagList(
        shiny::p(class = "small text-muted mt-2 mb-1", sprintf("Mw = %.1f \u00B1 %.1f kDa | R\u00B2 = %.4f", r$Mw_kda, r$Mw_SE / 1000, r$r2 %||% NA_real_)),
        shiny::HTML(knitr_table(mod_fmt(r$summary, list(Estimate = "g", SE = "g"))))
      )
    } else if (mode == "arrhenius") {
      shiny::tagList(
        shiny::p(class = "small text-muted mt-2 mb-1",
                 sprintf("Arrhenius fit: Ea = %.2f \u00B1 %.2f kJ/mol (%.2f kcal/mol) | R\u00B2 = %.4f",
                         r$Ea_kJ_mol, r$Ea_SE_kJ, r$Ea_kcal, r$r2 %||% NA_real_)),
        shiny::HTML(knitr_table(mod_fmt(r$summary, list(Estimate = 4, SE = 4))))
      )
    } else {
      shiny::tagList(
        shiny::p(class = "small text-muted mt-2 mb-1", sprintf("Boltzmann fit: Tm = %.2f \u00B1 %.2f \u00B0C | R\u00B2 = %.4f", r$Tm, r$Tm_SE %||% NA_real_, r$r2 %||% NA_real_)),
        shiny::HTML(knitr_table(mod_fmt(r$params, list(Estimate = 4, SE = 4))))
      )
    }
  })

  # 4. One-click Protein & Origin Plot Templates -> 4 Graph ---------------------
  bc_to_graph_spec <- function(sp, extra) {
    keep <- intersect(c("palette", "theme", "font_family", "base_size", "panel_border", "frame_lwd",
                        "minor_ticks", "grid", "legend_pos", "legend_x", "legend_y", "legend_frame",
                        "point_size", "point_alpha", "point_shape", "point_stroke", "line_width",
                        "x_min", "x_max", "y_min", "y_max"), names(sp))
    st <- sp[keep]
    for (k in c("title", "subtitle", "x_title", "y_title")) {
      val <- sp[[k]]
      if (is.character(val) && length(val) == 1L && nzchar(val)) st[[k]] <- val
    }
    utils::modifyList(st, extra)
  }
  launch_tpl <- function(tbl, st) {
    ctx$load_table(tbl, popup = FALSE, goal = NULL, graph = st$graph_type)
    if (!is.null(ctx$apply_spec)) ctx$apply_spec(st)
    bslib::nav_select("nav", "graph")
  }
  shiny::observeEvent(input$bc_tpl_uvvis, {
    launch_tpl(example_table("uvvis_spectrum"), list(
      graph_type = "spectrum", show_points = FALSE, panel_border = "box", minor_ticks = TRUE,
      peak_auto = TRUE, peak_n = 4, peak_arrow = TRUE, legend_pos = "none",
      title = "UV-Vis Absorbance Spectrum"))
  })
  shiny::observeEvent(input$bc_tpl_fplc, {
    launch_tpl(example_table("fplc_dual_y"), list(
      graph_type = "dual_y", show_points = FALSE, palette = "Colour-blind safe (Okabe-Ito)",
      panel_border = "box", minor_ticks = TRUE,
      legend_pos = "inside_tr", legend_frame = TRUE, y2_linetype = "dotted",
      top_x_label = "Fraction", top_x_scale = 0.6, top_x_offset = 0,
      title = "FPLC Elution Profile & Buffer-B Gradient"))
  })
  shiny::observeEvent(input$bc_tpl_plddt, {
    launch_tpl(example_table("alphafold_plddt"), list(
      graph_type = "threshold_line", show_points = FALSE, panel_border = "box", minor_ticks = TRUE,
      thresh_preset = "plddt", legend_pos = "right",
      title = "Predicted LDDT Confidence Profile"))
  })
  shiny::observeEvent(input$bc_tpl_progress, {
    tb <- list(type = "xy", paired = FALSE, data = biochem_example("progress"))
    launch_tpl(tb, list(
      graph_type = "line", vary_shapes = TRUE, panel_border = "box", minor_ticks = TRUE,
      legend_pos = "inside_tl", legend_frame = TRUE,
      title = "Substrate Reaction Progress Curves"))
  })
  shiny::observeEvent(input$bc_tpl_tm, {
    launch_tpl(example_table("boltzmann_melt"), list(
      graph_type = "curve_fit", curve_model = "boltzmann", curve_drop_mid = TRUE, curve_eq_box = TRUE,
      panel_border = "box", minor_ticks = TRUE, legend_pos = "none",
      title = "Melting Temperature (Tm) Determination"))
  })
  shiny::observeEvent(input$bc_tpl_bar, {
    tb <- list(
      type = "column", paired = FALSE,
      data = data.frame(
        Control       = c(0.1, 0.2, 0.0),
        `Native TgH`  = c(0.2, 0.1, 0.2),
        `TgH 25 C`    = c(99.1, 98.4, 99.6),
        `TgH 40 C`    = c(94.2, 96.1, 93.8),
        `TgH 55 C`    = c(97.5, 98.0, 96.9),
        `TgH 65 C`    = c(87.4, 89.2, 90.1),
        `TgH 75 C`    = c(16.2, 18.1, 17.4),
        `TgH 85 C`    = c(0.0, 0.1, 0.0),
        check.names = FALSE
      )
    )
    launch_tpl(tb, list(
      graph_type = "bar", show_points = FALSE, err_upper = TRUE, bar_connect = TRUE,
      bar_connect_col = "#DC2626", bar_sig_shade = TRUE, x_angle = 45,
      legend_pos = "inside_tr", legend_frame = TRUE,
      title = "Thermal Stability Activity Profile"))
  })
  invisible(list(
    assay_plot = assay_plot_obj, prog_plot = prog_plot_obj,
    kin_plot = kin_plot_obj, bp_plot = bp_plot_obj,
    get_bca_spec = get_bca_spec, get_bcp_spec = get_bcp_spec,
    get_bck_spec = get_bck_spec, get_bcb_spec = get_bcb_spec
  ))
}
