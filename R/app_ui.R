# UI -------------------------------------------------------------------------------

colour_input <- function(id, label, value) {
  shiny::div(class = "pw-colour",
    shiny::tags$input(id = id, type = "color", class = "pw-color", value = value),
    shiny::tags$label(`for` = id, label))
}

help_tip <- function(term) {
  bslib::tooltip(shiny::span(class = "pw-help", shiny::icon("circle-question")), GLOSSARY[[term]])
}

start_card <- function(type) {
  t <- TABLE_TYPES[[type]]
  bslib::card(class = "pw-type-card",
    bslib::card_body(
      shiny::div(class = "pw-type-icon", t$icon),
      shiny::h4(t$label),
      shiny::p(class = "small", t$what),
      shiny::p(class = "small text-muted", shiny::strong("Example: "), t$example),
      shiny::p(class = "small text-muted", shiny::strong("Use for: "), t$goals)
    ),
    bslib::card_footer(
      shiny::actionButton(paste0("start_sample_", type), "Try an example", class = "btn-primary btn-sm"),
      shiny::actionButton(paste0("start_empty_", type), "Enter my own data", class = "btn-outline-primary btn-sm"),
      if (type == "xy") shiny::actionButton("start_sample_dose", "Enzyme-kinetics curve", class = "btn-outline-secondary btn-sm"),
      if (type == "dataset") shiny::actionButton("start_assistant", "Data assistant", class = "btn-outline-secondary btn-sm", icon = shiny::icon("wand-magic-sparkles")),
      if (type == "column") shiny::actionButton("start_sample_roc", "Diagnostic test (ROC)", class = "btn-outline-secondary btn-sm")
    )
  )
}

ui_start <- function() {
  bslib::nav_panel("1  Start", value = "start", icon = shiny::icon("house"),
    shiny::div(class = "pw-hero",
      shiny::h2("What does your data look like?"),
      shiny::p("Choose the layout that matches your experiment. Plotwise then suggests suitable tests and graphs, and explains each step in plain language.")
    ),
    bslib::layout_column_wrap(width = "230px", !!!lapply(names(TABLE_TYPES), start_card)),
    bslib::layout_columns(col_widths = c(7, 5),
      bslib::card(
        bslib::card_header(shiny::icon("compass"), " Not sure? Answer two questions"),
        shiny::radioButtons("wiz_outcome", "1. What did you measure for each sample, replicate or subject?", width = "100%",
          choices = c("A number (e.g. concentration, absorbance, mass, enzyme activity, gene expression, yield)" = "number",
                      "A category or yes/no result (e.g. germinated or not, colour change, genotype, contaminated or clean)" = "category",
                      "The time until something happens (e.g. cell death, germination, bacterial growth, material failure)" = "time",
                      "Many numbers per sample (e.g. a panel of metabolites, elemental composition, peak areas from a spectrum)" = "many"),
          selected = character()),
        shiny::conditionalPanel("input.wiz_outcome == 'number'",
          shiny::radioButtons("wiz_compare", "2. What do you want to find out?", width = "100%",
            choices = c("Whether groups differ (e.g. control vs treated, three fertilisers, two synthesis methods)" = "groups",
                        "Whether groups differ when two factors are varied (e.g. strain \u00D7 temperature, catalyst \u00D7 solvent)" = "grouped",
                        "How well the measurement identifies a condition (e.g. an assay or biomarker vs a reference method)" = "roc",
                        "How it changes with another number (e.g. over time, with temperature, a calibration curve)" = "xy",
                        "A dose-response or concentration-response curve (EC50, IC50)" = "dose"),
            selected = character())),
        shiny::uiOutput("wiz_answer")
      ),
      shiny::div(
        bslib::card(
          bslib::card_header(shiny::icon("calculator"), " Planning a study?"),
          shiny::p("Work out how many samples, replicates, animals or participants you need before you start, or check whether a finished experiment had enough power."),
          shiny::actionButton("start_power", "Open sample-size calculator", class = "btn-outline-primary")
        ),
        bslib::card(
          bslib::card_header(shiny::icon("puzzle-piece"), " Specialised modules"),
          shiny::p(shiny::strong("qPCR gene expression: "), "efficiency-corrected relative quantification, reference-gene validation and a MIQE 2.0 report."),
          shiny::p(shiny::strong("Batch correction: "), "remove day, plate or kit-lot effects (ComBat or linear model), with before/after PCA."),
          shiny::p(shiny::strong("Propensity score matching: "), "compare treated and untreated subjects in observational data after matching them on baseline characteristics."),
          shiny::div(class = "d-flex gap-2",
            shiny::actionButton("start_qpcr", "Open qPCR", class = "btn-outline-primary btn-sm", icon = shiny::icon("dna")),
            shiny::actionButton("start_batch", "Open batch correction", class = "btn-outline-primary btn-sm", icon = shiny::icon("layer-group")),
            shiny::actionButton("start_psm", "Open matching", class = "btn-outline-primary btn-sm", icon = shiny::icon("people-arrows")))
        )
      )
    )
  )
}

ui_data <- function() {
  bslib::nav_panel("2  Data", value = "data", icon = shiny::icon("table"),
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(width = 300, title = "Data table",
        shiny::uiOutput("data_type_badge"),
        shiny::uiOutput("design_ui"),
        shiny::uiOutput("undo_ui_data"),
        shiny::uiOutput("paired_ui"),
        shiny::hr(),
        shiny::strong("Column names"),
        shiny::uiOutput("colnames_ui"),
        shiny::actionButton("apply_names", "Apply names", class = "btn-sm btn-outline-primary w-100 mb-2"),
        shiny::div(class = "d-flex gap-1",
          shiny::actionButton("add_col", "+ Column", class = "btn-sm btn-outline-secondary"),
          shiny::actionButton("del_col", "− Column", class = "btn-sm btn-outline-secondary"),
          shiny::actionButton("add_rows", "+5 Rows", class = "btn-sm btn-outline-secondary")),
        shiny::hr(),
        shiny::fileInput("import", "Import CSV / Excel", accept = c(".csv", ".xlsx", ".xls", ".txt")),
        shiny::p(class = "small text-muted",
                 "Tip: you can also copy cells in Excel and paste them straight into the grid (Ctrl/Cmd+V).")
      ),
      shiny::uiOutput("assistant_ui"),
      shiny::uiOutput("data_messages"),
      bslib::card(full_screen = TRUE,
        bslib::card_header("Enter or paste your values"),
        rhandsontable::rHandsontableOutput("grid")),
      shiny::uiOutput("data_summary"),
      shiny::div(class = "text-end",
        shiny::actionButton("data_next", "Next: analyze →", class = "btn-primary"))
    )
  )
}

ui_analyze <- function() {
  bslib::nav_panel("3  Analyze", value = "analyze", icon = shiny::icon("magnifying-glass-chart"),
    bslib::layout_columns(col_widths = c(5, 7),
      shiny::div(
        bslib::card(
          bslib::card_header("Step 1 — What do you want to find out?"),
          shiny::uiOutput("goal_ui"),
          shiny::conditionalPanel("input.goal == 'dose_response'",
            shiny::selectInput("dr_scale", "X values are",
              c("Detect automatically" = "auto", "Concentrations / doses (log-transform them)" = "conc",
                "Already log(concentration)" = "log")),
            shiny::fluidRow(
              shiny::column(6, shiny::numericInput("dr_fix_bottom", "Fix Bottom at (optional)", NA)),
              shiny::column(6, shiny::numericInput("dr_fix_top", "Fix Top at (optional)", NA))),
            shiny::p(class = "small text-muted", "Leave blank to fit them. For data normalised to 0\u2013100%, fix Bottom = 0 and Top = 100.")),
          shiny::conditionalPanel("input.goal == 'estimate' || input.test_choice == 'boot_diff'",
            shiny::selectInput("boot_stat", "Bootstrap the",
              c("Automatic (mean if data look normal, otherwise median)" = "auto", "Mean" = "mean", "Median" = "median"))),
          shiny::conditionalPanel("input.test_choice == 'boot_cor'",
            shiny::selectInput("cor_method", "Correlation", c("Pearson r" = "pearson", "Spearman \u03C1 (rank-based)" = "spearman"))),
          shiny::conditionalPanel("input.goal == 'estimate' || ['boot_diff','boot_cor'].includes(input.test_choice)",
            shiny::fluidRow(
              shiny::column(6, shiny::selectInput("boot_R", shiny::span("Resamples ", help_tip("Bootstrap")),
                                                  c("2,000 (standard)" = 2000, "5,000" = 5000, "10,000 (more precise, slower)" = 10000))),
              shiny::column(6, shiny::numericInput("boot_seed", "Random seed", 2024, min = 1, step = 1))),
            shiny::p(class = "small text-muted", "The seed makes results exactly reproducible: the same data and seed always give the same interval.")),
          shiny::conditionalPanel("input.goal == 'volcano'",
            shiny::selectizeInput("vol_groups", "Compare (reference group first)", choices = NULL, multiple = TRUE, options = list(maxItems = 2)),
            shiny::fluidRow(
              shiny::column(6, shiny::selectInput("vol_transform", "Scale", c("Automatic (log2 if all values > 0)" = "auto", "log2 (fold changes)" = "log2", "No transform (differences)" = "none"))),
              shiny::column(6, shiny::selectInput("vol_method", "Test per variable", c("Welch's t test" = "welch", "Mann-Whitney" = "mann_whitney")))),
            shiny::fluidRow(
              shiny::column(4, shiny::selectInput("vol_adjust", shiny::span("Adjust p ", help_tip("False discovery rate")),
                                                  c("Benjamini-Hochberg (FDR)" = "BH", "Holm" = "holm", "Bonferroni" = "bonferroni", "None" = "none"))),
              shiny::column(4, shiny::numericInput("vol_q", "Adjusted p \u2264", 0.05, min = 0.001, max = 0.5, step = 0.01)),
              shiny::column(4, shiny::numericInput("vol_fc", "|log2 FC| \u2265", 1, min = 0, max = 10, step = 0.25)))),
          shiny::conditionalPanel("input.goal == 'roc'",
            shiny::div(class = "alert alert-info small", shiny::icon("circle-info"),
              " Put the negatives / controls (without the condition) in the first column and the positives (with it) in the second.")),
          shiny::conditionalPanel("input.goal == 'one_sample'",
            shiny::numericInput("mu", "Compare to this value (e.g. a normal reference value)", value = 0)),
          shiny::selectInput("alpha", shiny::span("Significance level (α) ", help_tip("p value")),
                             c("0.05 (standard)" = 0.05, "0.01 (strict)" = 0.01, "0.10 (lenient)" = 0.10)),
          shiny::tags$details(class = "pw-method",
            shiny::tags$summary(shiny::icon("hashtag"), " Number format (decimal places & p values)"),
            shiny::selectInput("fmt_digits", "Means, SDs, differences and CIs", DIGIT_MODES, width = "100%"),
            shiny::selectInput("fmt_p_style", "p values", P_STYLES, width = "100%"),
            shiny::p(class = "small text-muted",
              "Test statistics (t, F, \u03C7\u00B2) and effect sizes always use 2 decimals (APA). Excel exports keep full precision. ",
              "See 'How many decimal places?' on the Learn page."))
        ),
        bslib::card(
          bslib::card_header("Step 2 — Recommended analysis"),
          shiny::uiOutput("advice_ui"),
          shiny::uiOutput("test_choice_ui"),
          shiny::uiOutput("nest_level_ui"),
          shiny::actionButton("run", "Run analysis", class = "btn-primary btn-lg w-100", icon = shiny::icon("play"))
        )
      ),
      shiny::div(shiny::uiOutput("results_ui"))
    )
  )
}

graph_controls <- function() {
  bslib::accordion(id = "graph_acc", open = c("Graph type"), multiple = TRUE,
    bslib::accordion_panel("Graph type", icon = shiny::icon("chart-column"),
      shiny::selectInput("g_graph_type", NULL, choices = GRAPH_TYPES$column),
      shiny::conditionalPanel("['dot','bar','mean_err','superplot'].includes(input.g_graph_type)",
        shiny::selectInput("g_error", shiny::span("Error bars ", help_tip("SD vs SEM")),
          c("Standard deviation (SD) — shows spread" = "sd", "Standard error (SEM)" = "sem",
            "95% confidence interval" = "ci95", "None" = "none")),
        shiny::radioButtons("g_center", "Centre line", c("Mean" = "mean", "Median (with IQR)" = "median"), inline = TRUE)),
      shiny::conditionalPanel("input.g_graph_type == 'scatter'",
        shiny::checkboxInput("g_fit_line", "Show fitted regression line", TRUE),
        shiny::checkboxInput("g_fit_ci", "Show 95% confidence band", TRUE)),
      shiny::conditionalPanel("input.g_graph_type == 'volcano'",
        shiny::sliderInput("g_volcano_labels", "Label the top variables", 0, 40, 10, step = 1),
        shiny::p(class = "small text-muted", "Thresholds and the test are set on the Analyze page (goal: volcano plot).")),
      shiny::conditionalPanel("['heatmap','corr_heatmap'].includes(input.g_graph_type)",
        shiny::conditionalPanel("input.g_graph_type == 'heatmap'",
          shiny::radioButtons("g_hm_scale", "Colours show", c("z-score per variable" = "row", "Original values" = "none"), inline = TRUE),
          shiny::selectInput("g_hm_dist", "Distance", c("Euclidean" = "euclidean", "Correlation (1 \u2212 r)" = "correlation")),
          shiny::radioButtons("g_hm_palette", "Colour scale", c("Blue-white-red" = "diverging", "Viridis" = "viridis"), inline = TRUE)),
        shiny::conditionalPanel("input.g_graph_type == 'corr_heatmap'",
          shiny::radioButtons("g_hm_cor", "Correlation", c("Pearson" = "pearson", "Spearman" = "spearman"), inline = TRUE)),
        shiny::checkboxInput("g_hm_cluster", "Reorder by hierarchical clustering", TRUE),
        shiny::selectInput("g_hm_link", "Linkage", c("Average" = "average", "Complete" = "complete", "Ward" = "ward.D2"))),
      shiny::conditionalPanel("['pca_scores','pca_biplot'].includes(input.g_graph_type)",
        shiny::checkboxInput("g_ellipses", "Draw 95% ellipse around each group", TRUE),
        shiny::checkboxInput("g_point_labels", "Label points with row number", FALSE)),
      shiny::conditionalPanel("['km','cum_incidence','reverse_km'].includes(input.g_graph_type)",
        shiny::checkboxInput("g_km_risk", "Show number-at-risk table", TRUE),
        shiny::checkboxInput("g_km_censor", "Mark censored subjects (+)", TRUE),
        shiny::checkboxInput("g_km_ci", "Show 95% confidence bands", FALSE),
        shiny::checkboxInput("g_km_median", "Draw median lines", FALSE),
        shiny::checkboxInput("g_km_percent", "Y axis in percent", TRUE)),
      shiny::conditionalPanel("input.g_graph_type == 'dose_curve'",
        shiny::checkboxInput("g_dose_ec50", "Mark the EC50 / IC50", TRUE),
        shiny::p(class = "small text-muted", "Run the dose-response analysis first to use its settings (e.g. fixed Top/Bottom)."))
    ),
    bslib::accordion_panel("Group order", icon = shiny::icon("sort"),
      shiny::uiOutput("order_ui")),
    bslib::accordion_panel("Colours", icon = shiny::icon("palette"),
      shiny::selectInput("g_palette", "Colour scheme", names(PALETTES)),
      shiny::uiOutput("colour_pickers"),
      shiny::radioButtons("g_fill_style", "Bars / boxes", c("Filled" = "filled", "Outline only" = "outline"), inline = TRUE),
      shiny::sliderInput("g_bar_alpha", "Fill transparency", 0, 1, 0.35, step = 0.05)
    ),
    bslib::accordion_panel("Points & lines", icon = shiny::icon("circle-dot"),
      shiny::checkboxInput("g_show_points", "Show individual data points", TRUE),
      shiny::sliderInput("g_point_size", "Point size", 0.5, 8, 2.5, step = 0.25),
      shiny::selectInput("g_point_shape", "Point shape",
        c("Filled circle" = 16, "Open circle" = 1, "Filled square" = 15, "Open square" = 0,
          "Filled triangle" = 17, "Open triangle" = 2, "Diamond" = 18)),
      shiny::sliderInput("g_point_alpha", "Point opacity", 0.1, 1, 0.85, step = 0.05),
      shiny::sliderInput("g_jitter", "Horizontal spread of points", 0, 0.4, 0.12, step = 0.01),
      shiny::sliderInput("g_bar_width", "Bar / box width", 0.2, 1, 0.6, step = 0.05),
      shiny::sliderInput("g_line_width", "Line thickness", 0.2, 2, 0.7, step = 0.1),
      shiny::sliderInput("g_err_width", "Error-bar cap width", 0, 0.6, 0.25, step = 0.05)
    ),
    bslib::accordion_panel("Axes & titles", icon = shiny::icon("ruler-combined"),
      shiny::textInput("g_title", "Graph title", ""),
      shiny::textInput("g_y_title", "Y-axis title", placeholder = "automatic"),
      shiny::textInput("g_x_title", "X-axis title", placeholder = "automatic"),
      shiny::fluidRow(shiny::column(6, shiny::numericInput("g_y_min", "Y min", NA)),
                      shiny::column(6, shiny::numericInput("g_y_max", "Y max", NA))),
      shiny::checkboxInput("g_y_from_zero", "Bars start at zero", TRUE),
      shiny::checkboxInput("g_y_log", "Logarithmic Y axis", FALSE),
      shiny::checkboxInput("g_y_break", "Break the Y axis", FALSE),
      shiny::conditionalPanel("input.g_y_break",
        shiny::fluidRow(shiny::column(6, shiny::numericInput("g_y_break_from", "Break from", NA)),
                        shiny::column(6, shiny::numericInput("g_y_break_to", "Break to", NA))),
        shiny::sliderInput("g_y_break_upper", "Height of the upper part", 0.15, 0.7, 0.35, step = 0.05),
        shiny::uiOutput("y_break_note")),
      shiny::sliderInput("g_x_angle", "Rotate X labels", 0, 90, 0, step = 15),
      shiny::strong(class = "small", "Spacing (points)"),
      shiny::sliderInput("g_gap_title_x", "X numbers \u2194 X-axis title", 0, 40, 6, step = 1),
      shiny::sliderInput("g_gap_title_y", "Y numbers \u2194 Y-axis title", 0, 40, 6, step = 1),
      shiny::sliderInput("g_gap_ticks", "Axis line \u2194 axis numbers", 0, 20, 3, step = 1)
    ),
    bslib::accordion_panel("Text & style", icon = shiny::icon("font"),
      shiny::selectInput("g_theme", "Overall style",
        c("Classic (axes only, like most journals)" = "classic", "Boxed with grid" = "bw",
          "Minimal grid" = "minimal", "Compact journal" = "journal")),
      shiny::sliderInput("g_base_size", "Font size", 8, 28, 14),
      shiny::selectInput("g_font_family", "Font", c("Sans-serif (Arial/Helvetica)" = "sans", "Serif (Times)" = "serif", "Monospace" = "mono")),
      shiny::checkboxInput("g_bold_titles", "Bold axis titles", TRUE),
      shiny::selectInput("g_legend_pos", "Legend", c("Hidden" = "none", "Right" = "right", "Left" = "left", "Bottom" = "bottom", "Top" = "top")),
      shiny::sliderInput("g_gap_legend", "Space between plot (or Y-axis title) and legend", 0, 60, 11, step = 1)
    ),
    bslib::accordion_panel("Significance", icon = shiny::icon("star"),
      shiny::checkboxInput("g_sig_show", "Show significance from my analysis", TRUE),
      shiny::radioButtons("g_sig_style", NULL, c("Stars (*, **, ***)" = "stars", "Exact p values" = "p"), inline = TRUE),
      shiny::checkboxInput("g_sig_hide_ns", "Hide non-significant comparisons", TRUE),
      shiny::sliderInput("g_sig_size", "Label size", 2, 10, 5, step = 0.5),
      shiny::p(class = "small text-muted", "Stars: * p<0.05, ** p<0.01, *** p<0.001, **** p<0.0001")
    ),
    bslib::accordion_panel("Size & export", icon = shiny::icon("download"),
      shiny::fluidRow(shiny::column(6, shiny::numericInput("g_width", "Width (in)", 5, 1, 20, 0.5)),
                      shiny::column(6, shiny::numericInput("g_height", "Height (in)", 4, 1, 20, 0.5))),
      shiny::sliderInput("g_dpi", "Resolution (dpi)", min = 150, max = 1200, value = 300, step = 50, ticks = FALSE),
      shiny::uiOutput("dpi_note"),
      shiny::selectInput("g_format", "File type", c("PNG" = "png", "TIFF (journals)" = "tiff", "PDF (vector)" = "pdf", "SVG (vector, editable)" = "svg")),
      shiny::downloadButton("dl_plot", "Export graph", class = "btn-primary w-100")
    )
  )
}

ui_graph <- function() {
  bslib::nav_panel("4  Graph", value = "graph", icon = shiny::icon("chart-simple"),
    # fixed-height layout: the controls scroll on their own, so the graph stays in view
    bslib::layout_sidebar(class = "pw-graph-layout", height = "calc(100vh - 120px)", fillable = FALSE,
      sidebar = bslib::sidebar(width = 340, title = "Fine-tune your graph", graph_controls(),
                               shiny::actionButton("g_reset", "Reset to defaults", class = "btn-sm btn-outline-secondary mt-2")),
      shiny::uiOutput("graph_note"),
      bslib::layout_columns(col_widths = c(8, 4), fill = FALSE,
        shiny::div(
          bslib::card(class = "pw-iplot-card",
            bslib::card_header(shiny::icon("hand-pointer"), " Interactive view \u2014 click a group to edit its values"),
            shiny::plotOutput("iplot", click = "iplot_click", height = "auto")),
          shiny::div(class = "pw-plot-toolbar mt-3",
            shiny::span(shiny::strong("Export preview "), shiny::uiOutput("plot_size_label", inline = TRUE)),
            shiny::downloadButton("dl_plot_quick", "Export", class = "btn-sm btn-primary")),
          shiny::div(class = "pw-plot-wrap", shiny::imageOutput("plot", height = "auto", inline = TRUE))),
        bslib::card(class = "pw-data-panel",
          bslib::card_header(shiny::icon("table"), " Data"),
          shiny::uiOutput("undo_ui_graph"),
          shiny::uiOutput("sel_choice_ui"),
          rhandsontable::rHandsontableOutput("sel_grid"),
          shiny::uiOutput("sel_note")))
    )
  )
}

ui_power <- function() {
  bslib::nav_panel("Sample size & power", value = "power", icon = shiny::icon("calculator"),
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(width = 380, title = "Plan your study",
        shiny::selectInput("ss_design", "What kind of study are you planning?", ss_choices(), selected = "two_means", width = "100%"),
        shiny::uiOutput("ss_what"),
        shiny::uiOutput("ss_inputs"),
        shiny::hr(),
        shiny::uiOutput("ss_common")
      ),
      shiny::uiOutput("power_result"),
      shiny::uiOutput("power_curve_ui"),
      bslib::card(class = "pw-muted-card",
        bslib::card_body(
          shiny::p(shiny::strong("Where do the expected values come from? "),
            "Use a pilot study, published studies of similar samples, or the ",
            shiny::em("smallest difference that would matter"),
            ". If unsure, be conservative: a smaller effect or a larger SD means you need more samples."),
          shiny::p(class = "small text-muted mb-0",
            "The calculators follow Wan Nor Arifin's Sample Size Calculator (wnarifin.github.io), using the same formulas and rounding, ",
            "so results can be checked against it. Designs marked 'Additional' are not part of that calculator.")))
    )
  )
}

ref_list <- function(keys, class = "pw-refs") {
  shiny::tags$ol(class = class, lapply(cite(keys), shiny::tags$li))
}

ui_learn <- function() {
  core <- c("motulsky_ib", "altman_psmr", "kirkwood", "maxwell", "collett", "motulsky_fit", "cohen1988", "hosmer")
  bslib::nav_panel("Learn", value = "learn", icon = shiny::icon("graduation-cap"),
    bslib::navset_card_tab(id = "dt_tabs",
      title = shiny::span(shiny::icon("sitemap"), " Which analysis should I use?"),
      bslib::nav_panel("Step by step", shiny::uiOutput("dt_step")),
      bslib::nav_panel("Flowchart",
        shiny::div(class = "d-flex flex-wrap align-items-center gap-3 mb-2",
          shiny::p(class = "small text-muted mb-0", shiny::span(class = "pw-key q", "Question"), " ", shiny::span(class = "pw-key leaf", "Analysis"), " ",
                   shiny::span(class = "pw-key power", "Planning"), " Blue text = your answer. Click an analysis to see why, its assumptions and an example."),
          shiny::div(class = "ms-auto d-flex align-items-center gap-2",
            shiny::sliderInput("dt_zoom", "Zoom", min = 0.3, max = 1.2, value = 0.6, step = 0.1, ticks = FALSE, width = "170px"),
            shiny::downloadButton("dt_flow_dl", "SVG", class = "btn-sm btn-outline-secondary"))),
        shiny::div(class = "pw-flow", shiny::uiOutput("dt_flow"))),
      bslib::nav_panel("Full decision map",
        shiny::p(class = "small text-muted", "Every path from your question to the analysis. Bold = your answer; grey = the next question; \u2192 = the recommended analysis and the table type to use."),
        dt_outline())),
    bslib::layout_columns(col_widths = c(6, 6),
      bslib::card(bslib::card_header("Key ideas in plain language"),
        bslib::accordion(open = FALSE, !!!lapply(names(GLOSSARY), function(k)
          bslib::accordion_panel(k, shiny::p(GLOSSARY[[k]]),
            if (length(GLOSSARY_REFS[[k]])) shiny::div(class = "pw-src", shiny::strong("Source: "),
              paste(cite(GLOSSARY_REFS[[k]]), collapse = " \u2022 ")))))),
      bslib::card(bslib::card_header("Which test? (the rules Plotwise follows)"),
        shiny::tags$table(class = "table table-sm pw-rules",
          shiny::tags$thead(shiny::tags$tr(shiny::tags$th("Your situation"), shiny::tags$th("Normal data"), shiny::tags$th("Not normal / ranks"))),
          shiny::tags$tbody(
            shiny::tags$tr(shiny::tags$td("2 independent groups"), shiny::tags$td("Welch t test"), shiny::tags$td("Mann-Whitney")),
            shiny::tags$tr(shiny::tags$td("2 paired groups"), shiny::tags$td("Paired t test"), shiny::tags$td("Wilcoxon matched-pairs")),
            shiny::tags$tr(shiny::tags$td("3+ independent groups"), shiny::tags$td("One-way ANOVA + Tukey (Welch ANOVA if SDs differ)"), shiny::tags$td("Kruskal-Wallis + Dunn")),
            shiny::tags$tr(shiny::tags$td("3+ repeated measures"), shiny::tags$td("Repeated-measures ANOVA"), shiny::tags$td("Friedman")),
            shiny::tags$tr(shiny::tags$td("Several values per unit (cells per animal, wells per culture)"), shiny::tags$td(colspan = 2, "Same tests on one value per unit (unit means); or a linear mixed model with a random intercept per unit")),
            shiny::tags$tr(shiny::tags$td("Groups defined by two factors"), shiny::tags$td("Two-way ANOVA + Sidak"), shiny::tags$td("Two-way ANOVA on log values (if positive & skewed)")),
            shiny::tags$tr(shiny::tags$td("One group vs a known value"), shiny::tags$td("One-sample t test"), shiny::tags$td("Wilcoxon signed-rank")),
            shiny::tags$tr(shiny::tags$td("Two numeric variables"), shiny::tags$td("Pearson r / linear regression"), shiny::tags$td("Spearman \u03C1")),
            shiny::tags$tr(shiny::tags$td("Dose / concentration vs response"), shiny::tags$td(colspan = 2, "4-parameter logistic curve (EC50 / IC50)")),
            shiny::tags$tr(shiny::tags$td("Counts in categories"), shiny::tags$td(colspan = 2, "Fisher's exact (2\u00D72 or small counts), otherwise chi-square")),
            shiny::tags$tr(shiny::tags$td("Time to an event"), shiny::tags$td(colspan = 2, "Kaplan-Meier + log-rank (Gehan-Breslow-Wilcoxon if hazards not proportional); Cox hazard ratio")),
            shiny::tags$tr(shiny::tags$td("Diagnostic test vs disease"), shiny::tags$td(colspan = 2, "ROC curve, AUC, Youden cut-off")),
            shiny::tags$tr(shiny::tags$td("Many variables per subject"), shiny::tags$td(colspan = 2, "PCA (standardised)"))
          )),
        shiny::div(class = "pw-src", shiny::strong("Based on: "), paste(cite(ADVISOR_REFS), collapse = " \u2022 ")))
    ),
    bslib::card(bslib::card_header(shiny::icon("scale-balanced"), " Thresholds and rules of thumb, and where they come from"),
      shiny::p(class = "small text-muted", "Statistics has conventions, not laws. These are the cut-offs Plotwise uses for its advice. Items marked 'Plotwise convention' are pragmatic defaults without a single authoritative source."),
      shiny::tags$table(class = "table table-sm pw-rules",
        shiny::tags$thead(shiny::tags$tr(shiny::tags$th("Rule"), shiny::tags$th("Source"))),
        shiny::tags$tbody(lapply(seq_len(nrow(RULES_OF_THUMB)), function(i)
          shiny::tags$tr(shiny::tags$td(RULES_OF_THUMB$Rule[i]), shiny::tags$td(RULES_OF_THUMB$Source[i])))))),
    bslib::layout_columns(col_widths = c(6, 6),
      bslib::card(bslib::card_header(shiny::icon("shuffle"), " When can I use the bootstrap?"),
        shiny::p("The bootstrap estimates uncertainty by resampling your own data, so it only works if your data are a good miniature of the population. Use it when:"),
        shiny::tags$ul(
          shiny::tags$li(shiny::strong("Observations are independent: "), "each value comes from a different subject (or, for paired data, each pair does). Average repeated or clustered measurements (several cells per animal, several visits per patient) per subject first."),
          shiny::tags$li(shiny::strong("The sample is random or representative: "), "the bootstrap cannot correct a biased sample."),
          shiny::tags$li(shiny::strong("The sample is large enough: "), "see the table below."),
          shiny::tags$li(shiny::strong("The statistic is a smooth summary: "), "means and differences work well; medians need larger samples with few ties; extremes such as the minimum or maximum should not be bootstrapped.")),
        shiny::tags$table(class = "table table-sm pw-rules",
          shiny::tags$thead(shiny::tags$tr(shiny::tags$th("Values per group"), shiny::tags$th("Plotwise says"), shiny::tags$th("What to expect"))),
          shiny::tags$tbody(lapply(seq_len(nrow(BOOT_TIERS)), function(i) shiny::tags$tr(
            shiny::tags$td(BOOT_TIERS$n[i]), shiny::tags$td(shiny::span(class = paste("pw-tier", BOOT_TIERS$status[i]), BOOT_TIERS$verdict[i])),
            shiny::tags$td(BOOT_TIERS$detail[i]))))),
        shiny::p(class = "small text-muted", "The cut-offs are Plotwise's conventions, based on the evidence below; skewed data or medians need the larger end of each range."),
        shiny::div(class = "pw-src", shiny::strong("Sources: "), paste(cite(c("hesterberg", "efron_tib", "davison")), collapse = " \u2022 "))),
      bslib::card(bslib::card_header(shiny::icon("hashtag"), " How many decimal places should I report?"),
        shiny::p("More digits do not make a result more accurate; they make it harder to read. Plotwise's defaults follow these rules, and you can change them under 'Number format' on the Analyze page."),
        shiny::tags$table(class = "table table-sm pw-rules",
          shiny::tags$thead(shiny::tags$tr(shiny::tags$th("What"), shiny::tags$th("How many decimals"), shiny::tags$th("Example"))),
          shiny::tags$tbody(
            shiny::tags$tr(shiny::tags$td("Means, SDs, medians, differences, CIs"), shiny::tags$td("One more than your raw measurements"), shiny::tags$td("Weights recorded as 25.3 g \u2192 mean 25.27 g")),
            shiny::tags$tr(shiny::tags$td("Test statistics (t, F, \u03C7\u00B2), r, effect sizes"), shiny::tags$td("2"), shiny::tags$td("t(18) = 2.47, d = 0.81")),
            shiny::tags$tr(shiny::tags$td("p values \u2014 APA style"), shiny::tags$td("Exact, 2\u20133 decimals, no leading zero"), shiny::tags$td("p = .032, p < .001")),
            shiny::tags$tr(shiny::tags$td("p values \u2014 NEJM / medical journals"), shiny::tags$td("2 decimals; 3 if below 0.01"), shiny::tags$td("P = 0.03, P = 0.004, P<0.001")),
            shiny::tags$tr(shiny::tags$td("p values \u2014 GraphPad style"), shiny::tags$td("4 decimals"), shiny::tags$td("P = 0.0321, P<0.0001")),
            shiny::tags$tr(shiny::tags$td("Counts (n, events)"), shiny::tags$td("0"), shiny::tags$td("n = 24")))),
        shiny::tags$ul(class = "small",
          shiny::tags$li("Always give the exact p value rather than just 'p < 0.05' or 'NS'; never write 'p = 0.000'."),
          shiny::tags$li("Use your target journal's style. If it has none, APA (psychology, nursing, many health sciences) or NEJM-style (medicine) are safe choices."),
          shiny::tags$li("Plotwise never lets rounding push a p value up to 0.05: p = 0.0496 is shown as 0.0496, not 0.05."),
          shiny::tags$li("The 'one more decimal than the raw data' rule is a widely used convention, not a formal standard.")),
        shiny::div(class = "pw-src", shiny::strong("Sources: "), paste(cite(c("apa7", "nejm2019", "graphpad_p", "cole2015")), collapse = " \u2022 ")))),
    bslib::layout_columns(col_widths = c(6, 6),
      bslib::card(bslib::card_header(shiny::icon("book"), " Recommended textbooks"),
        shiny::p(class = "small text-muted", "Plotwise's explanations and test-choice rules follow these standard texts. Start with Motulsky for intuition and Altman or Kirkwood & Sterne for medical statistics."),
        ref_list(core)),
      bslib::card(bslib::card_header(shiny::icon("file-lines"), " Method papers"),
        ref_list(setdiff(names(REFS), core))))
  )
}

app_ui <- function() {
  shiny::addResourcePath("pw", app_www())
  bslib::page_navbar(
    id = "nav", fillable = FALSE, title = shiny::span(shiny::strong("Plotwise"), shiny::span(class = "pw-tag", "guided statistics")),
    theme = bslib::bs_theme(version = 5, primary = "#2457C5", secondary = "#5B6B82",
                            base_font = bslib::font_collection("-apple-system", "Segoe UI", "Roboto", "Helvetica Neue", "Arial", "sans-serif"),
                            "navbar-bg" = "#FFFFFF"),
    header = shiny::tagList(
      shinyjs::useShinyjs(),
      # ?v= changes whenever the file changes, so browsers never run a stale copy after an update
      shiny::tags$link(rel = "stylesheet", href = www_url("styles.css")),
      shiny::tags$script(src = www_url("app.js"))
    ),
    ui_start(), ui_data(), ui_analyze(), ui_graph(), ui_modules(), ui_learn(),
    bslib::nav_spacer(),
    bslib::nav_item(bslib::input_switch("guide_on", "Guidance pop-ups", value = TRUE)),
    bslib::nav_item(shiny::actionLink("report_problem", shiny::span(shiny::icon("bug"), " Report a problem"), class = "nav-link"))
  )
}

www_url <- function(f) sprintf("pw/%s?v=%s", f, format(as.numeric(file.mtime(file.path(app_www(), f))), scientific = FALSE))

app_www <- function() {
  p <- system.file("www", package = "plotwise")
  if (nzchar(p)) p else normalizePath(file.path(getOption("plotwise.root", "."), "inst", "www"))
}
