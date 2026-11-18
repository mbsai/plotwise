# UI -------------------------------------------------------------------------------

colour_input <- function(id, label, value) {
  shiny::div(class = "pw-colour",
    shiny::tags$input(id = id, type = "color", class = "pw-color", value = value),
    shiny::tags$label(`for` = id, label))
}

#' A card whose body can be collapsed from its header (Bootstrap collapse; open by default)
collapse_card <- function(id, title, ..., open = TRUE, class = NULL) {
  bslib::card(class = paste("pw-ccard", class),
    bslib::card_header(shiny::tags$button(type = "button", class = paste("pw-ccard-toggle", if (!open) "collapsed"),
                                          `data-bs-toggle` = "collapse", `data-bs-target` = paste0("#", id),
                                          `aria-expanded` = if (open) "true" else "false", `aria-controls` = id,
                                          shiny::span(title), shiny::icon("chevron-down", class = "pw-ccard-chev"))),
    shiny::div(id = id, class = paste("collapse", if (open) "show"), bslib::card_body(...)))
}

#' A "?" with a tooltip of free text
info_tip <- function(text) bslib::tooltip(shiny::span(class = "pw-help", tabindex = "0", shiny::icon("circle-question")), text)

#' A test's name, with a "?" explaining why it is a combination of methods (when it is one)
test_label_ui <- function(test, label = TESTS[[test]]$label %||% test) {
  why <- TEST_COMBO_WHY[[test]]
  if (is.null(why)) label else shiny::tagList(label, " ", info_tip(why))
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
      shiny::div(class = "pw-data-toolbar d-flex flex-wrap gap-2 align-items-center mb-3",
        shiny::actionButton("data_clean", "Clean data\u2026", class = "btn-sm btn-outline-secondary", icon = shiny::icon("broom"),
                            title = "Remove empty rows, tidy names and spellings, missing-value codes, duplicates (janitor)"),
        shiny::actionButton("data_flip", "Flip rows \u2194 columns\u2026", class = "btn-sm btn-outline-secondary", icon = shiny::icon("rotate"),
                            title = "For gene / protein lists with one row per feature (Multivariable tables)"),
        shiny::actionButton("data_reshape", "Change layout (long \u2194 wide)\u2026", class = "btn-sm btn-outline-secondary", icon = shiny::icon("right-left")),
        shiny::actionButton("data_assistant", "Data assistant", class = "btn-sm btn-outline-secondary", icon = shiny::icon("wand-magic-sparkles"),
                            title = "Check column types, fix problem cells, choose an outcome and predictors"),
        shiny::actionButton("data_next", "Next: analyze →", class = "btn-primary ms-auto")),
      shiny::uiOutput("assistant_ui"),
      shiny::uiOutput("data_messages"),
      bslib::card(full_screen = TRUE,
        bslib::card_header("Enter or paste your values"),
        shiny::uiOutput("grid_note"),
        rhandsontable::rHandsontableOutput("grid")),
      shiny::uiOutput("data_summary"),
      shiny::uiOutput("dist_ui")
    )
  )
}

ui_analyze <- function() {
  bslib::nav_panel("3  Analyze", value = "analyze", icon = shiny::icon("magnifying-glass-chart"),
    bslib::layout_columns(col_widths = c(5, 7),
      shiny::div(
        collapse_card("an_step1", "Step 1 — What do you want to find out?",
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
        collapse_card("an_step2", "Step 2 — Recommended analysis",
          shiny::uiOutput("advice_ui"),
          shiny::uiOutput("nest_level_ui"),
          shiny::actionButton("run", "Run analysis", class = "btn-primary btn-lg w-100", icon = shiny::icon("play"))
        ),
        collapse_card("an_step3", "Optional — Choose a different test",
          shiny::p(class = "small text-muted", "Plotwise recommends a test from your data and goal. Choose another only if you have a reason (for example, your analysis plan named it). The choice is kept in the analysis record."),
          shiny::uiOutput("test_choice_ui"),
          shiny::uiOutput("test_choice_why"),
          shiny::tags$button(type = "button", class = "btn btn-outline-primary w-100", onclick = "document.getElementById('run').click()",
                             shiny::icon("play"), " Run analysis with this test")
        )
      ),
      shiny::div(shiny::uiOutput("results_ui"))
    )
  )
}

#' The graph-style panels of the Graph page (colours, points & lines, axes & titles, text & style,
#' legend, significance), as accordion panels. prefix = input-name prefix: "g_" for the Graph page
#' (unchanged ids), another prefix (e.g. "qpe_") for a module graph. module = TRUE leaves out the
#' controls that only apply to the Graph page (log axis, axis break, bracket spacing...).
style_panels <- function(prefix = "g_", module = FALSE, palette = NULL, base_size = 14, bars = TRUE, sig = TRUE, order = FALSE) {
  id <- function(x) paste0(prefix, x)
  js <- function(cond) gsub("input.g_", paste0("input.", prefix), cond, fixed = TRUE)
  oid <- function(x) if (prefix == "g_") x else paste0(prefix, x)
  Filter(Negate(is.null), list(
    if (order) bslib::accordion_panel("Group order", icon = shiny::icon("sort"), shiny::uiOutput(oid("order_ui"))),
    bslib::accordion_panel("Colours", icon = shiny::icon("palette"),
      shiny::selectInput(id("palette"), "Colour scheme", names(PALETTES), selected = palette),
      shiny::conditionalPanel(js("input.g_palette == 'Grayscale'"),
        shiny::p(class = "small text-muted", shiny::icon("lightbulb"), " For black-and-white printing, choose 'Patterns' below to tell groups apart by hatching as well as shade.")),
      shiny::uiOutput(oid("colour_pickers")),
      if (bars) shiny::radioButtons(id("fill_style"), "Bars / boxes / violins", c("Filled" = "filled", "Outline only" = "outline", "Patterns" = "pattern"), inline = TRUE),
      if (bars) shiny::conditionalPanel(js("input.g_fill_style == 'filled'"),
        shiny::sliderInput(id("bar_alpha"), "Fill transparency", 0, 1, 0.35, step = 0.05)),
      shiny::radioButtons(id("outline_mode"), "Outline (stroke) of bars / boxes / violins",
                          c("Group colour" = "group", "Black" = "black", "One colour:" = "custom"), inline = TRUE),
      shiny::conditionalPanel(js("input.g_outline_mode == 'custom'"),
        shiny::div(class = "pw-colours", colour_input(id("outline_col"), "Outline colour", "#000000"))),
      if (bars) shiny::conditionalPanel(js("input.g_fill_style == 'pattern'"),
        shiny::uiOutput(oid("pattern_pickers")),
        shiny::sliderInput(id("pattern_spacing"), "Pattern density (tile size, mm; smaller = denser)", 1, 6, 2.2, step = 0.2),
        shiny::sliderInput(id("pattern_lwd"), "Pattern line width", 0.3, 2.5, 0.8, step = 0.1),
        shiny::p(class = "small text-muted mb-0", "Patterns are drawn in each group's colour (light colours are darkened so the lines stay visible). They are kept in PNG, TIFF, PDF and SVG exports."))
    ),
    bslib::accordion_panel("Points & lines", icon = shiny::icon("circle-dot"),
      shiny::conditionalPanel(js("input.g_graph_type == 'superplot'"),
        shiny::p(class = "small text-muted", "SuperPlot points are set under 'Graph type'.")),
      shiny::conditionalPanel(js("input.g_graph_type != 'superplot'"),
        if (!module) shiny::checkboxInput(id("show_points"), "Show individual data points", TRUE),
        shiny::sliderInput(id("point_size"), "Point size", 0.5, 8, 2.5, step = 0.25),
        shiny::selectInput(id("point_shape"), "Point shape",
          c("Filled circle" = 16, "Open circle" = 1, "Filled square" = 15, "Open square" = 0,
            "Filled triangle" = 17, "Open triangle" = 2, "Diamond" = 18)),
        shiny::sliderInput(id("point_alpha"), "Point opacity", 0.1, 1, 0.85, step = 0.05),
        shiny::sliderInput(id("jitter"), "Horizontal spread of points", 0, 0.4, 0.12, step = 0.01),
        shiny::sliderInput(id("bar_width"), "Bar / box width", 0.2, 1, 0.6, step = 0.05)),
      shiny::sliderInput(id("line_width"), "Line thickness", 0.2, 2, 0.7, step = 0.1),
      shiny::sliderInput(id("err_width"), "Error-bar cap width", 0, 0.6, 0.25, step = 0.05)
    ),
    bslib::accordion_panel("Axes & titles", icon = shiny::icon("ruler-combined"),
      shiny::textInput(id("title"), "Graph title", ""),
      shiny::textInput(id("y_title"), "Y-axis title", placeholder = "automatic"),
      shiny::textInput(id("x_title"), "X-axis title", placeholder = "automatic"),
      shiny::fluidRow(shiny::column(6, shiny::numericInput(id("y_min"), "Y min", NA)),
                      shiny::column(6, shiny::numericInput(id("y_max"), "Y max", NA))),
      if (!module) shiny::checkboxInput(id("y_from_zero"), "Bars start at zero", TRUE),
      if (!module) shiny::checkboxInput(id("y_log"), "Logarithmic Y axis", FALSE),
      if (!module) shiny::checkboxInput(id("y_break"), "Break the Y axis", FALSE),
      if (!module) shiny::conditionalPanel(js("input.g_y_break"),
        shiny::fluidRow(shiny::column(6, shiny::numericInput(id("y_break_from"), "Break from", NA)),
                        shiny::column(6, shiny::numericInput(id("y_break_to"), "Break to", NA))),
        shiny::sliderInput(id("y_break_upper"), "Height of the upper part", 0.15, 0.7, 0.35, step = 0.05),
        shiny::uiOutput(oid("y_break_note"))),
      shiny::sliderInput(id("x_angle"), "Rotate X labels", 0, 90, 0, step = 15),
      shiny::strong(class = "small", "Spacing (points)"),
      shiny::sliderInput(id("gap_title_x"), "X numbers \u2194 X-axis title", 0, 40, 6, step = 1),
      shiny::sliderInput(id("gap_title_y"), "Y numbers \u2194 Y-axis title", 0, 40, 6, step = 1),
      shiny::sliderInput(id("gap_ticks"), "Axis line \u2194 axis numbers", 0, 20, 3, step = 1)
    ),
    bslib::accordion_panel("Text & style", icon = shiny::icon("font"),
      shiny::selectInput(id("theme"), "Overall style",
        c("Classic (axes only, like most journals)" = "classic", "Boxed with grid" = "bw",
          "Minimal grid" = "minimal", "Compact journal" = "journal")),
      shiny::sliderInput(id("base_size"), "Font size", 8, 28, base_size),
      shiny::selectInput(id("font_family"), "Font", c("Sans-serif (Arial/Helvetica)" = "sans", "Serif (Times)" = "serif", "Monospace" = "mono")),
      shiny::sliderInput(id("axis_title_scale"), "Axis title size (% of font size)", 50, 250, 100, step = 5, post = "%"),
      shiny::sliderInput(id("axis_text_scale"), "Axis label size: numbers & group names (%)", 50, 250, 100, step = 5, post = "%"),
      shiny::checkboxInput(id("bold_titles"), "Bold axis titles", TRUE),
      shiny::checkboxInput(id("bold_axis_text"), "Bold axis labels (numbers & group names)", FALSE),
      shiny::checkboxInput(id("show_caption"), "Show the footnote under the graph", TRUE),
      shiny::conditionalPanel(js("input.g_show_caption"),
        shiny::radioButtons(id("caption_align"), "Footnote aligned", c("Left" = "left", "Centre" = "center", "Right" = "right"), inline = TRUE)),
      if (!module) shiny::checkboxInput(id("label_repel"), "Labels inside the plot: move them apart so they don't overlap", TRUE),
      if (!module) shiny::sliderInput(id("label_scale"), "Size of labels inside the plot", 50, 250, 100, step = 10, post = "%"),
    ),
    bslib::accordion_panel("Legend", icon = shiny::icon("list"),
      shiny::selectInput(id("legend_pos"), "Position",
        c("Hidden" = "none", "Right" = "right", "Left" = "left", "Bottom" = "bottom", "Top" = "top",
          "Inside the plot: top right" = "inside_tr", "Inside the plot: top left" = "inside_tl",
          "Inside the plot: bottom right" = "inside_br", "Inside the plot: bottom left" = "inside_bl")),
      shiny::radioButtons(id("legend_layout"), "Items",
        c("Automatic" = "auto", "In one row (side by side)" = "row", "In one column (stacked)" = "column")),
      shiny::radioButtons(id("legend_align"), "Alignment", c("Start (left / top)" = "start", "Centre" = "center", "End (right / bottom)" = "end"),
                          selected = "center"),
      shiny::radioButtons(id("legend_box"), "Several legends (e.g. group and colour scale)",
        c("Automatic" = "auto", "Side by side" = "horizontal", "Stacked" = "vertical"), inline = FALSE),
      shiny::sliderInput(id("legend_text_scale"), "Legend text size", 50, 200, 100, step = 5, post = "%"),
      shiny::checkboxInput(id("legend_title"), "Show legend titles", TRUE),
      shiny::sliderInput(id("gap_legend"), "Space between plot (or Y-axis title) and legend", 0, 60, 11, step = 1),
      shiny::p(class = "small text-muted mb-0", "'In one row' (above or below the plot): if the row is wider than the graph, the legend text is made smaller to fit. Up to 5 items per line; with more, widen the graph (Size & export). A legend inside the plot can cover data: pick the emptiest corner.")
    ),
    if (sig) bslib::accordion_panel("Significance", icon = shiny::icon("star"),
      if (!module) shiny::checkboxInput(id("sig_show"), "Show significance from my analysis", TRUE),
      shiny::radioButtons(id("sig_style"), NULL, c("Stars (*, **, ***)" = "stars", "Exact p values" = "p"), inline = TRUE),
      if (!module) shiny::checkboxInput(id("sig_hide_ns"), "Hide non-significant comparisons", TRUE),
      shiny::sliderInput(id("sig_size"), "Label size", 2, 10, 5, step = 0.5),
      shiny::sliderInput(id("sig_offset"), if (module) "Move stars down / up (% of the data range)" else "Move brackets down / up (% of the data range)", -40, 80, 0, step = 2, post = "%"),
      if (!module) shiny::sliderInput(id("sig_spacing"), "Gap between stacked brackets", 0.4, 2.5, 1, step = 0.1, post = "×"),
      shiny::p(class = "small text-muted", "If a bracket overlaps a bar, box or violin, move it up; set Y max on 'Axes & titles' if it is cut off."),
      shiny::p(class = "small text-muted", "Stars: * p<0.05, ** p<0.01, *** p<0.001, **** p<0.0001")
    )
  ))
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
      shiny::conditionalPanel("input.g_graph_type == 'superplot'",
        shiny::div(class = "pw-gopts",
          shiny::radioButtons("g_sp_colour", "Colour points by", c("Unit (animal, culture...)" = "unit", "Group" = "group", "One colour" = "single"), inline = TRUE),
          shiny::checkboxInput("g_sp_show_subs", "Show every sub-sample (small points)", TRUE),
          shiny::conditionalPanel("input.g_sp_show_subs",
            shiny::sliderInput("g_sp_sub_size", "Sub-sample point size", 0.2, 5, 1.4, step = 0.1),
            shiny::sliderInput("g_sp_sub_alpha", "Sub-sample opacity", 0.05, 1, 0.5, step = 0.05),
            shiny::sliderInput("g_sp_sub_spread", "Sub-sample horizontal spread", 0, 0.45, 0.19, step = 0.01)),
          shiny::sliderInput("g_sp_unit_size", "Unit-mean point size", 1, 10, 4.25, step = 0.25),
          shiny::selectInput("g_sp_unit_shape", "Unit-mean shape", c("Circle" = 21, "Square" = 22, "Diamond" = 23, "Triangle" = 24)),
          shiny::checkboxInput("g_sp_lines", "Join each unit's means across groups (when the same units are in every group)", TRUE),
          shiny::checkboxInput("g_sp_legend", "Legend of units (when the same units are in every group)", TRUE),
          shiny::checkboxInput("g_sp_caption", "Explain the points in a caption", TRUE),
          shiny::p(class = "small text-muted mb-0", "Error bars and the centre line above are computed from the unit means (n = units). Colours for each unit: 'Colours' panel."))),
      shiny::conditionalPanel("input.g_graph_type == 'volcano'",
        shiny::div(class = "pw-gopts",
          shiny::sliderInput("g_volcano_labels", "Label the top significant variables", 0, 40, 10, step = 1),
          shiny::textAreaInput("g_vol_label_vars", "Also label these variables (comma-separated)", "", rows = 2, placeholder = "e.g. Lactate, Citrate"),
          shiny::sliderInput("g_vol_label_size", "Label size", 0.4, 2.5, 1, step = 0.1, post = "×"),
          shiny::checkboxInput("g_vol_label_box", "Labels in white boxes", FALSE),
          shiny::checkboxInput("g_vol_lines", "Dashed threshold lines (and caption)", TRUE),
          shiny::p(class = "small text-muted mb-0", "Point colours: 'Colours' panel. Point size and opacity: 'Points & lines'. Y min / max on 'Axes & titles'. The thresholds and the test are set on the Analyze page."))),
      shiny::conditionalPanel("['heatmap','corr_heatmap'].includes(input.g_graph_type)",
        shiny::div(class = "pw-gopts",
          shiny::conditionalPanel("input.g_graph_type == 'heatmap'",
            shiny::radioButtons("g_hm_scale", "Colours show", c("z-score per variable" = "row", "Original values" = "none"), inline = TRUE),
            shiny::fluidRow(shiny::column(6, shiny::checkboxInput("g_hm_rows_cluster", "Cluster variables", TRUE)),
                            shiny::column(6, shiny::checkboxInput("g_hm_cols_cluster", "Cluster samples", TRUE))),
            shiny::selectInput("g_hm_dist", "Distance", c("Euclidean" = "euclidean", "Correlation (1 − r)" = "correlation")),
            shiny::numericInput("g_hm_zlim", "Cap the colour scale at ± (z-score; 0 = no cap)", 0, min = 0, max = 10, step = 0.5)),
          shiny::conditionalPanel("input.g_graph_type == 'corr_heatmap'",
            shiny::radioButtons("g_hm_cor", "Correlation", c("Pearson" = "pearson", "Spearman" = "spearman"), inline = TRUE),
            shiny::checkboxInput("g_hm_cluster", "Order variables by clustering", TRUE),
            shiny::radioButtons("g_hm_triangle", "Show", c("Lower triangle" = "lower", "Full matrix" = "full"), inline = TRUE),
            shiny::checkboxInput("g_hm_values", "Print r in each cell (up to 25 variables)", TRUE),
            shiny::sliderInput("g_hm_value_size", "Size of the r values", 40, 250, 100, step = 10, post = "%")),
          shiny::selectInput("g_hm_top", "Variables shown (the most variable; for gene lists)", c("25" = 25, "50" = 50, "100" = 100, "250" = 250, "500" = 500, "1,000" = 1000, "2,000" = 2000), selected = 50),
          shiny::selectInput("g_hm_link", "Linkage", c("Average" = "average", "Complete" = "complete", "Ward" = "ward.D2")),
          shiny::radioButtons("g_hm_palette", "Colour scale", c("Diverging (choose colours)" = "diverging", "Viridis" = "viridis"), inline = TRUE),
          shiny::conditionalPanel("input.g_hm_palette == 'diverging'",
            shiny::div(class = "pw-colours", colour_input("g_hm_low", "Low / negative", "#2166AC"), colour_input("g_hm_mid", "Middle (0)", "#FFFFFF"),
                       colour_input("g_hm_high", "High / positive", "#B2182B"))),
          shiny::checkboxInput("g_hm_borders", "White lines between cells", FALSE),
          shiny::fluidRow(shiny::column(6, shiny::checkboxInput("g_hm_row_labels", "Row labels", TRUE)),
                          shiny::column(6, shiny::checkboxInput("g_hm_col_labels", "Column labels", TRUE))),
          shiny::sliderInput("g_hm_row_size", "Row (variable) label size", 40, 250, 100, step = 10, post = "%"),
          shiny::conditionalPanel("input.g_graph_type == 'heatmap'",
            shiny::radioButtons("g_hm_label_align", "Row labels aligned", c("Left" = "left", "Centre" = "center", "Right" = "right"), inline = TRUE)),
          shiny::sliderInput("g_hm_col_size", "Column (sample) label size", 40, 250, 100, step = 10, post = "%"),
          shiny::p(class = "small text-muted mb-0", "Group colours (bar above the heatmap): 'Colours' panel. Dendrogram line width: 'Line thickness'."))),
      shiny::conditionalPanel("input.g_graph_type == 'forest'",
        shiny::div(class = "pw-gopts",
          shiny::radioButtons("g_fo_sort", "Order of terms", c("As in the model" = "model", "By size of the effect" = "estimate"), inline = TRUE),
          shiny::checkboxInput("g_fo_values", "Write the estimate and 95% CI next to each term", FALSE),
          shiny::checkboxInput("g_fo_ref_line", "Dashed line at no effect (0, or odds ratio 1)", TRUE),
          shiny::p(class = "small text-muted mb-0", "Point fill for significant / not significant terms: 'Colours' panel. Point size and shape, line thickness and cap width: 'Points & lines'. Y min / max on 'Axes & titles' set the range of the effect axis."))),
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
    !!!style_panels("g_"),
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
            shiny::tags$tr(shiny::tags$td("p values \u2014 four-decimal style (Plotwise default)"), shiny::tags$td("4 decimals"), shiny::tags$td("P = 0.0321, P<0.0001")),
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
    if (isTRUE(getOption("plotwise.desktop")))   # the desktop shell intercepts this address and checks for a new version
      bslib::nav_item(shiny::tags$a(href = "/__plotwise/check-for-updates", class = "nav-link", title = "Check for a new version of Plotwise",
                                    `aria-label` = "Check for updates", shiny::icon("rotate"))),
    bslib::nav_item(shiny::actionLink("report_problem", shiny::span(shiny::icon("bug"), " Report a problem"), class = "nav-link"))
  )
}

www_url <- function(f) sprintf("pw/%s?v=%s", f, format(as.numeric(file.mtime(file.path(app_www(), f))), scientific = FALSE))

app_www <- function() {
  p <- system.file("www", package = "plotwise")
  if (nzchar(p)) p else normalizePath(file.path(getOption("plotwise.root", "."), "inst", "www"))
}
