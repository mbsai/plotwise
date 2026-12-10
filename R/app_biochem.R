# Enzyme kinetics, protein assays & biophysics UI + server ---------------------

ui_biochem <- function() {
  bslib::nav_panel("Enzyme kinetics & protein assays", value = "biochem", icon = shiny::icon("flask-vial"),
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(width = 305, title = "Enzyme kinetics & protein assays",
        shiny::tags$button(type = "button", class = "btn btn-sm btn-link pw-mod-back",
                           onclick = "Shiny.setInputValue('goto_start', Date.now(), {priority: 'event'})",
                           shiny::icon("arrow-left"), " Back to Start"),
        shiny::div(class = "pw-mod-nav", role = "tablist", `aria-label` = "Analyses",
          shiny::div(class = "pw-mod-nav-head", "Analyses"),
          lapply(names(BC_ITEMS), function(k) shiny::tags$button(type = "button", class = paste("pw-mod-nav-item", if (k == "assay") "active"),
            `data-value` = k, onclick = sprintf("pwModNav('bc_item', '%s', this)", k),
            shiny::icon(BC_ITEMS[[k]]$icon), shiny::span(BC_ITEMS[[k]]$label)))),
        shiny::selectInput("bc_example", "Example dataset", bc_examples_for("assay"), selected = "bradford"),
        shiny::div(class = "d-flex gap-1 mb-2",
          shiny::actionButton("bc_load_ex", "Load example", class = "btn-sm btn-outline-primary", icon = shiny::icon("flask")),
          shiny::actionButton("bc_blank_tbl", "Blank table", class = "btn-sm btn-outline-secondary")),
        shiny::fileInput("bc_import", "Import a CSV or Excel table", accept = c(".csv", ".xlsx", ".xls", ".txt")),
        shiny::p(class = "small text-muted mb-0", "The example, blank table and import apply to the analysis selected above.")
      ),
      bslib::navset_hidden(id = "bc_tabs",
        bslib::nav_panel("Protein assay and A280", value = "assay",
          bslib::layout_column_wrap(width = 1 / 2, fill = FALSE,
            bslib::card(
              bslib::card_header("Standard curve (Bradford, BCA or Lowry)"),
              bslib::card_body(
                shiny::fluidRow(
                  shiny::column(6, shiny::selectInput("bc_assay_method", "Calibration model",
                    c("Linear (Beer's law)" = "linear", "Quadratic" = "quadratic", "4-parameter logistic (4PL)" = "4pl"))),
                  shiny::column(6, shiny::textInput("bc_assay_xunit", "Concentration unit", "\u00B5g/mL"))),
                shiny::fluidRow(
                  shiny::column(6, shiny::textInput("bc_assay_ylabel", "Signal axis label", "Absorbance (595 nm)")),
                  shiny::column(6, shiny::div(class = "pt-2",
                    shiny::checkboxInput("bc_assay_blank", "Subtract the blank (0 standard)", TRUE),
                    shiny::checkboxInput("bc_assay_show_unk", "Highlight unknowns", TRUE)))),
                shiny::p(class = "small text-muted mb-1", "Edit plate replicates directly below (right-click to add/remove rows)."),
                shiny::uiOutput("bc_assay_hot_match"),
                rhandsontable::rHandsontableOutput("bc_assay_hot"),
                shiny::uiOutput("bc_assay_tbl"),
                shiny::div(class = "mt-2", shiny::downloadButton("bc_assay_xlsx", "Export results to Excel", class = "btn-sm btn-outline-primary"))
              )
            ),
            bslib::card(
              bslib::card_header("Calibration curve (Beer-Lambert A280)"),
              bslib::card_body(
                shiny::radioButtons("bc_assay_view", "Plot view",
                  c("Calibration curve" = "calibration", "Standard % recovery QC" = "recovery"),
                  selected = "calibration", inline = TRUE),
                preview_output("bc_assay_preview"),
                export_ui("bc_assay_plot", w = 6.5, h = 4.2, pin_id = "bc_pin_assay", open_id = "bc_open_assay"),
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

        bslib::nav_panel("Enzyme kinetics", value = "kinetics",
          bslib::accordion(id = "bc_prog_acc", open = FALSE, class = "mb-3",
            bslib::accordion_panel("Step 1 (optional): initial velocities (v\u2080) from progress curves", value = "prog", icon = shiny::icon("stopwatch"),
              shiny::fluidRow(
                shiny::column(2, shiny::numericInput("bc_prog_tmin", "t min", 0, step = 5)),
                shiny::column(2, shiny::numericInput("bc_prog_tmax", "t max", 60, step = 5)),
                shiny::column(2, shiny::numericInput("bc_prog_eps", "\u03B5 (M\u207B\u00B9cm\u207B\u00B9)", NA, min = 1)),
                shiny::column(3, shiny::div(class = "pt-2",
                  shiny::checkboxInput("bc_prog_tangents", "Show linear-window tangents", TRUE),
                  shiny::checkboxInput("bc_prog_vary_shapes", "Distinct symbols per trace", FALSE))),
                shiny::column(3, shiny::div(class = "pt-2 d-flex flex-wrap gap-1",
                  shiny::actionButton("bc_prog_to_kin", "Send v\u2080 to Kinetics", class = "btn-sm btn-primary", icon = shiny::icon("arrow-right"))))),
              bslib::layout_column_wrap(width = 1 / 2, fill = FALSE,
                shiny::div(
                  shiny::uiOutput("bc_prog_hot_match"),
                rhandsontable::rHandsontableOutput("bc_prog_hot"),
                  shiny::uiOutput("bc_prog_tbl")),
                shiny::div(
                  preview_output("bc_prog_preview"),
                  export_ui("bc_prog_plot", w = 7, h = 4.2, pin_id = "bc_pin_prog", open_id = "bc_open_prog"),
                  module_style_ui("bcp_", palette = "Colour-blind safe (Okabe-Ito)", base_size = 13, bars = FALSE, sig = FALSE, order = FALSE, x_limits = TRUE))
              )
            )
          ),
          bslib::layout_column_wrap(width = 1 / 2, fill = FALSE,
            bslib::card(
              bslib::card_header("Kinetic data and model"),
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
                  shiny::column(6,
                    shiny::conditionalPanel("input.bc_kin_model == 'inhibition'",
                      shiny::selectInput("bc_kin_inh", "Inhibition mechanism",
                        c("Auto (lowest AIC)" = "auto",
                          "Competitive" = "competitive",
                          "Non-competitive" = "noncompetitive",
                          "Uncompetitive" = "uncompetitive",
                          "Mixed" = "mixed"))),
                    shiny::textInput("bc_kin_s_unit", "Substrate unit", "mM", placeholder = "e.g. mM")),
                  shiny::column(6,
                    shiny::numericInput("bc_kin_etot", "Total enzyme [E]\u209C (for kcat, optional)", NA, min = 0),
                    shiny::textInput("bc_kin_v_unit", "Velocity unit", "", placeholder = "e.g. \u00B5M/min"))),
                shiny::div(class = "d-flex flex-wrap gap-3 mb-2",
                  shiny::checkboxInput("bc_kin_reps", "Show replicates", TRUE),
                  shiny::checkboxInput("bc_kin_guides", "Show Km and Vmax guides", TRUE),
                  shiny::checkboxInput("bc_kin_eq", "Show fit equation", TRUE),
                  shiny::checkboxInput("bc_kin_extend", "Extend linear axes to intercepts", TRUE)),
                shiny::uiOutput("bc_kin_hot_match"),
                rhandsontable::rHandsontableOutput("bc_kin_hot"),
                shiny::uiOutput("bc_kin_tbl"),
                shiny::div(class = "mt-2 d-flex flex-wrap gap-2",
                  shiny::downloadButton("bc_kin_xlsx", "Export kinetics to Excel", class = "btn-sm btn-outline-primary"))
              )
            ),
            bslib::card(
              bslib::card_header("Kinetics graph and Cheng-Prusoff calculator"),
              bslib::card_body(
                preview_output("bc_kin_preview"),
                export_ui("bc_kin_plot", w = 6.5, h = 4.2, pin_id = "bc_pin_kin", open_id = "bc_open_kin"),
                module_style_ui("bck_", palette = "Colour-blind safe (Okabe-Ito)", base_size = 13, bars = FALSE, sig = FALSE, order = FALSE, x_limits = TRUE),
                shiny::hr(class = "my-2"),
                shiny::h6(class = "mb-1", "Cheng-Prusoff: IC\u2085\u2080 to K\u1D62"),
                shiny::p(class = "small text-muted mb-2", "Km starts from the fit above. Enter IC\u2085\u2080 and [S] in the same unit as Km; K\u1D62 is in that unit too."),
                shiny::fluidRow(
                  shiny::column(4, shiny::numericInput("bc_cp_ic50", "IC\u2085\u2080", 12.5, min = 1e-9, step = 0.5)),
                  shiny::column(4, shiny::numericInput("bc_cp_s", "Substrate [S]", 50, min = 0, step = 5)),
                  shiny::column(4, shiny::numericInput("bc_cp_km", "Km", 25, min = 1e-9, step = 5))),
                shiny::uiOutput("bc_cp_out")
              )
            )
          )
        ),

        bslib::nav_panel("Protein biophysics", value = "biophys",
          bslib::layout_column_wrap(width = 1 / 2, fill = FALSE,
            bslib::card(
              bslib::card_header("Biophysics data and model"),
              bslib::card_body(
                # the analysis is picked in the sidebar list; this input keeps the server logic unchanged
                shiny::div(class = "d-none", shiny::radioButtons("bc_bp_mode", NULL,
                  c("Thermal melting Tm (Boltzmann two-state fit)" = "tm",
                    "Arrhenius activation energy (Ea from ln k vs 1/T)" = "arrhenius",
                    "DLS Debye plot (Molecular mass Mw & A2)" = "debye"),
                  inline = FALSE)),
                shiny::uiOutput("bc_bp_heading"),
                shiny::conditionalPanel("input.bc_bp_mode == 'tm'",
                  shiny::fluidRow(
                    shiny::column(6, shiny::checkboxInput("bc_tm_norm", "Scale to fraction native (0 to 1)", TRUE)),
                    shiny::column(6, shiny::textInput("bc_tm_label", "Protein name", "TgH at pH 6.0"))),
                  shiny::fluidRow(
                    shiny::column(6, shiny::radioButtons("bc_tm_view", "Tm plot view",
                      c("Melting curve" = "sigmoidal", "First derivative (-dY/dT)" = "derivative"),
                      selected = "sigmoidal", inline = TRUE)),
                    shiny::column(6, shiny::div(class = "pt-2",
                      shiny::checkboxInput("bc_tm_guides", "Show Tm guide lines", TRUE),
                      shiny::checkboxInput("bc_tm_labels", "Show Tm and state labels", TRUE))))),
                shiny::conditionalPanel("input.bc_bp_mode == 'arrhenius'",
                  shiny::radioButtons("bc_arr_unit", "Input temperature unit",
                    c("Celsius (\u00B0C)" = "C", "Kelvin (K)" = "K"), selected = "C", inline = TRUE)),
                shiny::uiOutput("bc_bp_hot_match"),
                rhandsontable::rHandsontableOutput("bc_bp_hot"),
                shiny::uiOutput("bc_bp_tbl"),
                shiny::div(class = "mt-2")
              )
            ),
            bslib::card(
              bslib::card_header("Biophysics graph"),
              bslib::card_body(
                preview_output("bc_bp_preview"),
                export_ui("bc_bp_plot", w = 6.5, h = 4.2, pin_id = "bc_pin_bp", open_id = "bc_open_bp"),
                module_style_ui("bcb_", palette = "Colour-blind safe (Okabe-Ito)", base_size = 13, bars = FALSE, sig = FALSE, order = FALSE, x_limits = TRUE)
              )
            )
          )
        )
      )
    )
  )
}

biochem_server <- function(input, output, session, ctx) {
  shiny::observeEvent(input$start_biochem, bslib::nav_select("nav", "biochem"))

  # Sidebar list: each analysis opens its page (tab + mode) and offers its own examples
  bc_item <- shiny::reactiveVal("assay")
  bc_select_item <- function(k, load_if_needed = TRUE) {
    it <- BC_ITEMS[[k]]; shiny::req(it)
    bc_item(k)
    bslib::nav_select("bc_tabs", it$tab)
    if (!is.null(it$mode)) shiny::updateRadioButtons(session, "bc_bp_mode", selected = it$mode)
    if (identical(k, "progress")) bslib::accordion_panel_open("bc_prog_acc", "prog")
    if (identical(k, "inhibition")) shiny::updateSelectInput(session, "bc_kin_model", selected = "inhibition")
    else if (identical(k, "kinetics") && identical(input$bc_kin_model, "inhibition")) shiny::updateSelectInput(session, "bc_kin_model", selected = "mm")
    ex <- bc_examples_for(k); shiny::updateSelectInput(session, "bc_example", choices = ex, selected = ex[[1]])
    # inhibition needs an Inhibitor column: start from its example if the current table has none
    if (load_if_needed && identical(k, "inhibition") && is.na(pick_col(rv_bc$kin, c("Inhibitor", "I", "[I]", "Inh")) %||% NA)) {
      rv_bc$kin <- biochem_example("kinetics_inh")
      shiny::showNotification("Loaded the inhibition example (the table needs an Inhibitor column).", duration = 4)
    }
    shinyjs::runjs(sprintf("document.querySelectorAll('.pw-mod-nav-item[onclick*=\"bc_item\"]').forEach(function(b){ b.classList.toggle('active', b.getAttribute('data-value') === '%s'); });", k))
  }
  shiny::observeEvent(input$bc_item_pick, bc_select_item(input$bc_item_pick))
  output$bc_bp_heading <- shiny::renderUI(shiny::h6(class = "mb-2", BC_ITEMS[[bc_item()]]$label %||% ""))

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
      shiny::updateTextInput(session, "bc_kin_s_unit", value = "mM")   # the bundled kinetics examples are in mM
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
      shiny::updateTextInput(session, "bc_kin_s_unit", value = ""); shiny::updateTextInput(session, "bc_kin_v_unit", value = "")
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
    else if (tab == "kinetics") { rv_bc$kin <- df
      shiny::updateTextInput(session, "bc_kin_s_unit", value = ""); shiny::updateTextInput(session, "bc_kin_v_unit", value = "") }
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
  # the standards (blank-corrected means) as an XY table with the same fit, for the Graph editor
  shiny::observeEvent(input$bc_open_assay, {
    r <- assay_res(); if (!is.null(r$.err)) { shiny::showNotification(r$.err, type = "warning"); return() }
    st <- r$standards; shiny::req(is.data.frame(st), nrow(st) >= 3)
    d <- stats::setNames(data.frame(st$Concentration, st$Mean_Signal), c(sprintf("Concentration (%s)", r$x_unit), r$y_label %||% "Signal"))
    four <- identical(r$method, "4pl")
    launch_tpl(list(type = "xy", paired = FALSE, data = d),
      bc_to_graph_spec(get_bca_spec(), list(graph_type = if (four) "curve_fit" else "scatter", curve_model = if (four) "4pl" else NULL,
                                            fit_line = !four, panel_border = "box", minor_ticks = TRUE)), p = assay_plot_obj())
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
    , p = prog_plot_obj())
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
        e_tot = input$bc_kin_etot %||% NA_real_,
        s_unit = input$bc_kin_s_unit %||% "", v_unit = input$bc_kin_v_unit %||% ""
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
    if (!identical(input$bc_kin_view %||% "saturation", "saturation"))
      shiny::showNotification("The Graph page draws the saturation curve (v\u2080 against [S]); the linear and diagnostic views stay in this module.", duration = 6)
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
      , p = kin_plot_obj())
    } else {
      gt_open <- if (identical(input$bc_kin_model, "mm") || identical(input$bc_kin_model, "hill")) "curve_fit" else "scatter"
      cm_open <- if (identical(input$bc_kin_model, "hill")) "hill" else "mm"
      launch_tpl(
        list(type = "xy", paired = FALSE, data = rv_bc$kin),
        bc_to_graph_spec(get_bck_spec(), list(
          graph_type = gt_open, curve_model = cm_open,
          panel_border = get_bck_spec()$panel_border %||% "box", minor_ticks = TRUE))
      , p = kin_plot_obj())
    }
  })
  output$bc_kin_tbl <- shiny::renderUI({
    r <- kin_res()
    if (!is.null(r$.err)) return(shiny::div(class = "alert alert-warning mt-2 mb-0 small", r$.err))
    shiny::tagList(
      shiny::p(class = "small text-muted mt-2 mb-1",
               sprintf("Model: %s. R\u00B2 = %.4f, RMSE = %.4g, AIC = %.1f. Intervals are 95%% Wald intervals (t on the residual degrees of freedom).",
                       r$model_label, r$r2 %||% NA_real_, r$rmse %||% NA_real_, r$aic %||% NA_real_)),
      shiny::HTML(knitr_table(mod_fmt(r$params, list(Estimate = "g", SE = "g", `95% CI low` = "g", `95% CI high` = "g")))),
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
    u <- trimws(input$bc_kin_s_unit %||% "")
    if (nzchar(u)) names(r)[names(r) == "Ki"] <- sprintf("Ki (%s)", u)
    shiny::HTML(knitr_table(mod_fmt(r, stats::setNames(list("g"), names(r)[2]))))
  })
  # Km for the calculator follows the fitted Km (or K_half), so the two never disagree silently
  shiny::observeEvent(kin_res(), {
    r <- kin_res(); if (!is.null(r$.err)) return()
    km <- r$coefs[["Km"]] %||% r$coefs[["K_half"]]
    if (is.numeric(km) && is.finite(km)) shiny::updateNumericInput(session, "bc_cp_km", value = signif(km, 4))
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
  bc_schema <- function(k) { sc <- bc_schemas[[k]]
    if (identical(k, "kin") && !identical(input$bc_kin_model, "inhibition") && is.data.frame(sc)) sc <- sc[sc$role != "Inhibitor", , drop = FALSE]
    sc }
  bc_mapped <- function(k) col_match_data(input, "bcmap_", k, rv_bc[[k]], bc_schema(k))$data
  for (gk in list(c("bc_assay_hot", "assay"), c("bc_prog_hot", "prog"), c("bc_kin_hot", "kin"))) local({
    g <- gk[1]; k <- gk[2]
    col_match_server(input, output, g, function() k, function(x) rv_bc[[x]], bc_schema, "bcmap_")
  })
  # right-click column menu on every assay table (R/app_modules.R, mod_grid_edit())
  mod_grid_edit(input, output, session, "bc_assay_hot", function() rv_bc$assay, function(d) rv_bc$assay <- d)
  mod_grid_edit(input, output, session, "bc_prog_hot", function() rv_bc$prog, function(d) rv_bc$prog <- d)
  mod_grid_edit(input, output, session, "bc_kin_hot", function() rv_bc$kin, function(d) rv_bc$kin <- d)
  bp_key <- function() switch(input$bc_bp_mode %||% "tm", debye = "debye", arrhenius = "arrhenius", "tm")
  mod_grid_edit(input, output, session, "bc_bp_hot", function() rv_bc[[bp_key()]], function(d) rv_bc[[bp_key()]] <- d)
  col_match_server(input, output, "bc_bp_hot", bp_key, function(x) rv_bc[[x]], bc_schema, "bcmap_")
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
    if (identical(input$bc_bp_mode, "tm") && identical(input$bc_tm_view, "derivative"))
      shiny::showNotification("The Graph page draws the melting curve with its fit; the first-derivative view stays in this module.", duration = 6)
    mode <- input$bc_bp_mode %||% "tm"
    sp <- get_bcb_spec()
    if (mode == "debye") {
      launch_tpl(list(type = "xy", paired = FALSE, data = rv_bc$debye),
        bc_to_graph_spec(sp, list(graph_type = "scatter", fit_line = TRUE, panel_border = sp$panel_border %||% "box", minor_ticks = TRUE)), p = bp_plot_obj())
    } else if (mode == "arrhenius") {
      r <- bp_res()
      if (!is.null(r$.err)) { shiny::showNotification(r$.err, type = "warning", duration = 4); return() }
      df_arr <- data.frame(`1000/T (1/K)` = r$data$invT_1000, `ln(k)` = r$data$ln_k, check.names = FALSE)
      launch_tpl(list(type = "xy", paired = FALSE, data = df_arr),
        bc_to_graph_spec(sp, list(graph_type = "scatter", fit_line = TRUE, panel_border = sp$panel_border %||% "box", minor_ticks = TRUE)), p = bp_plot_obj())
    } else {
      launch_tpl(list(type = "xy", paired = FALSE, data = rv_bc$tm),
        bc_to_graph_spec(sp, list(graph_type = "curve_fit", curve_model = "boltzmann",
          curve_drop_mid = TRUE, curve_eq_box = TRUE,
          panel_border = sp$panel_border %||% "box", minor_ticks = TRUE)), p = bp_plot_obj())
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

  # Hand-off to the Graph editor (shared by the Edit in Graph editor buttons) ------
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
  # p: the module graph as drawn, so its titles travel with it; the Graph page links back to this tab
  launch_tpl <- function(tbl, st, p = NULL) {
    if (inherits(p, "ggplot")) for (nm in c("title", "subtitle", "x_title", "y_title")) {
      lab <- p$labels[[c(title = "title", subtitle = "subtitle", x_title = "x", y_title = "y")[[nm]]]]
      if (is.null(st[[nm]]) && is.character(lab) && length(lab) == 1L && nzchar(lab)) st[[nm]] <- lab
    }
    ctx$load_table(tbl, popup = FALSE, goal = NULL, graph = st$graph_type)
    if (!is.null(ctx$apply_spec)) ctx$apply_spec(st)
    k <- bc_item()
    if (is.function(ctx$came_from)) ctx$came_from(sprintf("Enzyme kinetics: %s", BC_ITEMS[[k]]$label), "biochem", list(bc_tabs = BC_ITEMS[[k]]$tab),
      sprintf("Shiny.setInputValue('bc_item_pick', '%s', {priority: 'event'});", k))
    bslib::nav_select("nav", "graph")
  }
  invisible(list(
    assay_plot = assay_plot_obj, prog_plot = prog_plot_obj,
    kin_plot = kin_plot_obj, bp_plot = bp_plot_obj,
    get_bca_spec = get_bca_spec, get_bcp_spec = get_bcp_spec,
    get_bck_spec = get_bck_spec, get_bcb_spec = get_bcb_spec
  ))
}
