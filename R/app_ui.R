# UI -------------------------------------------------------------------------------

colour_input <- function(id, label, value) {
  shiny::div(class = "pw-colour",
    shiny::tags$input(id = id, type = "color", class = "pw-color", value = value),
    shiny::tags$label(`for` = id, label))
}

# A card whose body can be collapsed from its header (Bootstrap collapse; open by default)
collapse_card <- function(id, title, ..., open = TRUE, class = NULL, actions = NULL) {
  tgl <- shiny::tags$button(type = "button", class = paste("pw-ccard-toggle", if (!open) "collapsed"),
                            `data-bs-toggle` = "collapse", `data-bs-target` = paste0("#", id),
                            `aria-expanded` = if (open) "true" else "false", `aria-controls` = id,
                            shiny::span(title), shiny::icon("chevron-down", class = "pw-ccard-chev"))
  head <- if (is.null(actions)) bslib::card_header(tgl)
          else bslib::card_header(class = "pw-ccard-head", tgl, shiny::div(class = "pw-ccard-actions", actions))
  bslib::card(class = paste("pw-ccard", class), head,
    shiny::div(id = id, class = paste("collapse", if (open) "show"), bslib::card_body(...)))
}

# A "?" with a tooltip of free text
info_tip <- function(text) bslib::tooltip(shiny::span(class = "pw-help", tabindex = "0", shiny::icon("circle-question")), text)

# A test's name, with a "?" explaining why it is a combination of methods (when it is one)
test_label_ui <- function(test, label = TESTS[[test]]$label %||% test) {
  why <- TEST_COMBO_WHY[[test]]
  if (is.null(why)) label else shiny::tagList(label, " ", info_tip(why))
}

# Directly visible structured breakdown of why combined methods work together for this data
combo_why_ui <- function(test, tbl = NULL, compact = FALSE, opts = list()) {
  cp <- combo_parts(test, tbl, opts)
  if (is.null(cp)) return(NULL)
  shiny::div(class = paste("pw-combo-why", if (compact) "compact"),
    shiny::div(class = "pw-combo-title", shiny::icon("layer-group"), " ", cp$title),
    shiny::tags$ul(class = "pw-combo-list", lapply(cp$parts, function(p)
      shiny::tags$li(shiny::strong(paste0(p$step, ": ")), p$detail))),
    shiny::p(class = "pw-combo-summary", cp$why_together))
}

help_tip <- function(term) {
  bslib::tooltip(shiny::span(class = "pw-help", shiny::icon("circle-question")), GLOSSARY[[term]])
}

start_card <- function(type) {
  t <- TABLE_TYPES[[type]]
  bslib::card(class = "pw-type-card h-100",
    bslib::card_body(
      shiny::div(class = "pw-type-icon", shiny::HTML(layout_svg_icon(type))),
      shiny::h4(t$label),
      shiny::p(class = "small", t$what),
      shiny::p(class = "small text-muted", shiny::strong("Example: "), t$example),
      shiny::p(class = "small text-muted mb-0", shiny::strong("Use for: "), t$goals)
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
  lane_card <- function(id, icon_name, title, desc, cta, accent = "indigo") {
    shiny::tags$button(
      id = id, type = "button", class = paste("action-button pw-lane-card", paste0("pw-lane-", accent)),
      shiny::span(class = "pw-lane-icon", shiny::icon(icon_name)),
      shiny::div(class = "pw-lane-title", title),
      shiny::div(class = "pw-lane-desc", desc),
      shiny::span(class = "pw-lane-cta", cta, " ", shiny::icon("arrow-right"))
    )
  }
  mod_card <- function(id, icon_name, title, desc, details = NULL) {
    shiny::tags$button(
      id = id, type = "button", class = "action-button pw-mod-card", title = details %||% desc,
      shiny::span(class = "pw-mod-icon", shiny::icon(icon_name)),
      shiny::div(
        shiny::div(class = "pw-mod-title", title),
        shiny::div(class = "pw-mod-desc", desc)
      )
    )
  }
  gal_groups <- test_icon_gallery_meta()
  test_cards_ui <- lapply(names(gal_groups), function(grp) {
    items <- gal_groups[[grp]]
    shiny::div(class = "pw-test-group",
      shiny::div(class = "pw-test-group-title", grp),
      shiny::div(class = "pw-test-grid", lapply(items, function(it) {
        shiny::div(
          role = "button", tabindex = "0", class = "pw-test-card",
          `data-test` = it$id, `data-search` = it$keywords,
          onclick = sprintf("Shiny.setInputValue('start_pick_test', {id: '%s', example: false}, {priority: 'event'})", it$id),
          shiny::div(class = "pw-test-svg", shiny::HTML(it$svg)),
          shiny::div(class = "pw-test-name", it$label),
          shiny::div(class = "pw-test-desc", it$short_desc),
          shiny::div(class = "pw-test-foot",
            shiny::span(class = "pw-test-blank", "Blank table \u2192"),
            shiny::tags$button(type = "button", class = "pw-test-ex",
              title = sprintf("Open %s with an example dataset", it$label),
              onclick = sprintf("event.stopPropagation(); Shiny.setInputValue('start_pick_test', {id: '%s', example: true}, {priority: 'event'})", it$id),
              shiny::icon("flask"), " Example"))
        )
      }))
    )
  })

  plot_gal_groups <- plot_gallery_start_meta()
  n_plots_gal <- sum(lengths(plot_gal_groups))
  plot_cards_ui <- lapply(names(plot_gal_groups), function(grp) {
    items <- plot_gal_groups[[grp]]
    shiny::div(class = "pw-plot-group",
      shiny::div(class = "pw-test-group-title", grp),
      shiny::div(class = "pw-plot-grid", lapply(items, function(it) {
        shiny::div(
          role = "button", tabindex = "0", class = "pw-plot-card",
          `data-plot` = it$key, `data-search` = it$keywords,
          onclick = sprintf("Shiny.setInputValue('start_pick_plot', {key: '%s', example: false}, {priority: 'event'})", it$key),
          shiny::div(class = "pw-test-svg", shiny::HTML(it$svg)),
          shiny::div(class = "pw-plot-meta",
            shiny::span(class = "pw-plot-badge", it$type_label),
            if (isTRUE(it$is_new)) shiny::span(class = "pw-plot-new", "New")),
          shiny::div(class = "pw-test-name", it$label),
          shiny::div(class = "pw-test-desc", it$desc),
          shiny::div(class = "pw-test-foot",
            shiny::span(class = "pw-test-blank", "Blank table \u2192"),
            shiny::tags$button(type = "button", class = "pw-test-ex pw-plot-ex",
              title = sprintf("Open %s directly with example data", it$label),
              onclick = sprintf("event.stopPropagation(); Shiny.setInputValue('start_pick_plot', {key: '%s', example: true}, {priority: 'event'})", it$key),
              shiny::icon("flask"), " Example"))
        )
      }))
    )
  })

  bslib::nav_panel("1  Start", value = "start", icon = shiny::icon("house"),
    bslib::navset_hidden(id = "start_views", selected = "home",
      bslib::nav_panel_hidden("home",
        shiny::div(class = "pw-start-shell",
          shiny::div(class = "pw-hero",
            shiny::h2("How would you like to start?"),
            shiny::p("Import your data, pick a test, start from a graph, or start from a table layout."),
            start_search_ui()
          ),
          shiny::div(class = "pw-start-lanes",
            lane_card("start_assistant_quick", "file-import", "Import or paste your data",
              "Upload CSV or Excel, or paste from a spreadsheet. Data Assistant detects columns and reshapes automatically.",
              "Open Data Assistant", accent = "teal"),
            lane_card("start_opt_tests", "bolt", "I know which test I want",
              "Browse all 49 statistical tests visually with icons and launch directly with a starter table or worked example.",
              "Browse all 49 tests", accent = "indigo"),
            lane_card("start_opt_plots", "chart-area", "Choose a plot / figure",
              sprintf("Browse all %d publication graphs, from dot plots and raincloud plots to survival curves and volcano plots.", n_plots_gal),
              sprintf("Browse all %d plots", n_plots_gal), accent = "amber"),
            lane_card("start_opt_layouts", "table-cells", "Start from my data layout",
              "Choose from the 8 Plotwise table layouts (Column, XY, Grouped, Survival, Nested\u2026) or answer two quick questions.",
              "Choose layout (8 options)", accent = "violet")
          ),
          shiny::div(class = "pw-start-modules",
            shiny::h5(class = "pw-section-subhead", "Specialised modules"),
            shiny::div(class = "pw-mod-groups",
              shiny::div(class = "pw-mod-group",
                shiny::div(class = "pw-mod-group-head", shiny::icon("compass-drafting"), " Plan"),
                mod_card("start_power", "calculator", "Sample size & power", "Guided planner or calculator",
                         "A step-by-step planner (study system, what counts as n, the question, the expected effect) that explains and justifies the sample size, plus calculators for 30 designs and power for a given n.")),
              shiny::div(class = "pw-mod-group pw-mod-group-wide",
                shiny::div(class = "pw-mod-group-head", shiny::icon("flask"), " Lab workflows"),
                shiny::div(class = "pw-mod-grid",
                  mod_card("start_qpcr", "dna", "qPCR", "Relative expression, MIQE 2.0",
                           "Efficiency-corrected relative expression, reference-gene checks and a MIQE 2.0 report."),
                  mod_card("start_biochem", "flask-vial", "Enzyme kinetics & proteins", "Assays, kinetics, Tm, DLS",
                           "Bradford/BCA/A280 protein assays, Michaelis-Menten/Hill/Ki kinetics, thermal Tm, Arrhenius and DLS Debye plots."),
                  mod_card("start_animal", "otter", "Model organisms", "Mouse, zebrafish & Drosophila",
                           "Mouse and rat: body weight, tumour growth, glucose and insulin tolerance, rotarod, water maze, elevated plus maze and open field. Zebrafish: embryo toxicity (LC50), survival, hatching and malformation rates, larval light-dark locomotion and heart rate. Drosophila: lifespan, sleep and circadian rhythms, behaviour, metabolism, neurological assays, development and crosses. Plus the ARRIVE 2.0 checklist."),
                  mod_card("start_batch", "layer-group", "Batch correction", "Remove plate, day or lot effects",
                           "Remove day, plate or kit-lot effects with ComBat, a linear model or reference samples, and export the corrected data."))),
              shiny::div(class = "pw-mod-group",
                shiny::div(class = "pw-mod-group-head", shiny::icon("diagram-project"), " Statistics"),
                mod_card("start_advanced", "diagram-project", "Advanced analyses", "Prediction, survival, causal, omics",
                         "Prediction models with validation, time-dependent Cox, competing risks, mixed models, GEE, multiple imputation, propensity score matching and weighting, PLS-DA/OPLS-DA, meta-analysis and more.")))
          )
        )
      ),
      bslib::nav_panel_hidden("tests",
        shiny::div(class = "pw-sub-shell",
          shiny::div(class = "pw-sub-head",
            shiny::actionButton("start_back_tests", "Back to Start", icon = shiny::icon("arrow-left"), class = "btn-sm btn-outline-secondary"),
            shiny::h3(class = "pw-sub-title", "Choose a statistical test"),
            shiny::tags$input(id = "pw_test_search", type = "search", class = "form-control form-control-sm pw-test-search",
                              placeholder = "Filter tests (e.g. Kruskal, paired, Cox, ROC)\u2026",
                              oninput = "pwFilterTests(this.value)")
          ),
          shiny::p(class = "small text-muted mb-3", "Click any test card for a pre-labelled starter table, or click 'Example' to explore with published data."),
          test_cards_ui,
          shiny::div(id = "pw-test-empty", class = "alert alert-light text-center text-muted", style = "display:none;",
            "No statistical tests match your filter.")
        )
      ),
      bslib::nav_panel_hidden("plots",
        shiny::div(class = "pw-sub-shell",
          shiny::div(class = "pw-sub-head",
            shiny::actionButton("start_back_plots", "Back to Start", icon = shiny::icon("arrow-left"), class = "btn-sm btn-outline-secondary"),
            shiny::h3(class = "pw-sub-title", "Choose a publication plot"),
            shiny::tags$input(id = "pw_plot_search", type = "search", class = "form-control form-control-sm pw-test-search",
                              placeholder = "Filter plots (e.g. ridgeline, beeswarm, volcano, survival)\u2026",
                              oninput = "pwFilterPlots(this.value)")
          ),
          shiny::p(class = "small text-muted mb-3", "Click any plot card for a matching starter table, or click 'Example' to inspect the live figure right away."),
          plot_cards_ui,
          shiny::div(id = "pw-plot-empty", class = "alert alert-light text-center text-muted", style = "display:none;",
            "No publication plots match your filter.")
        )
      ),
      bslib::nav_panel_hidden("layouts",
        shiny::div(class = "pw-sub-shell",
          shiny::div(class = "pw-sub-head",
            shiny::actionButton("start_back_layouts", "Back to Start", icon = shiny::icon("arrow-left"), class = "btn-sm btn-outline-secondary"),
            shiny::h3(class = "pw-sub-title", "Start from your data layout")
          ),
          shiny::p(class = "small text-muted mb-3", "Choose the table layout that matches your experiment, or answer two questions below if you are not sure."),
          bslib::layout_column_wrap(width = "280px", !!!lapply(names(TABLE_TYPES), start_card)),
          bslib::card(class = "mt-4 pw-wiz-card",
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
          )
        )
      )
    )
  )
}

ui_data <- function() {
  bslib::nav_panel("2  Data", value = "data", icon = shiny::icon("table"),
    bslib::layout_sidebar(
      # Redesign 9 Dec 2026: grouped as Get data / Your table / Design, undo and redo in the header.
      # Adding, removing and renaming columns live on the table itself (right-click, double-click).
      sidebar = bslib::sidebar(width = 300, title = NULL, class = "pw-side",
        shiny::div(class = "pw-side-head", shiny::span(class = "pw-side-title", "Data"), shiny::uiOutput("undo_ui_data", inline = TRUE)),
        shiny::div(class = "pw-side-sec",
          shiny::div(class = "pw-side-label", "Get data"),
          shiny::fileInput("import", NULL, accept = c(".csv", ".xlsx", ".xls", ".txt"), buttonLabel = "Choose a file",
                           placeholder = "CSV or Excel"),
          shiny::p(class = "pw-side-note", "Or copy cells in Excel and paste them into the table (Ctrl/Cmd+V).")),
        shiny::div(class = "pw-side-sec",
          shiny::div(class = "pw-side-label", "Your table"),
          shiny::uiOutput("data_type_badge"),
          shiny::uiOutput("paired_ui")),
        shiny::div(class = "pw-side-sec",
          shiny::div(class = "pw-side-label", "Design"),
          shiny::uiOutput("design_ui"),
          shiny::uiOutput("data_study_summary"))
      ),
      shiny::div(class = "pw-data-toolbar d-flex flex-wrap gap-2 align-items-center mb-3",
        shiny::actionButton("data_clean", "Clean data", class = "btn-sm btn-outline-secondary", icon = shiny::icon("broom"),
                            title = "Remove empty rows, tidy names and spellings, missing-value codes, duplicates"),
        shiny::actionButton("data_flip", "Transpose", class = "btn-sm btn-outline-secondary", icon = shiny::icon("rotate"),
                            title = "Flip rows and columns (for gene/protein lists with features in rows)"),
        shiny::actionButton("data_reshape", "Reshape", class = "btn-sm btn-outline-secondary", icon = shiny::icon("right-left"),
                            title = "Change layout between long and wide formats"),
        shiny::actionButton("data_stratify", "Make groups", class = "btn-sm btn-outline-secondary", icon = shiny::icon("layer-group"),
                            title = "Split a variable (e.g. a gene's expression or fold change) into groups such as high / low, and use them as the grouping"),
        shiny::uiOutput("data_study_btn", inline = TRUE),
        shiny::uiOutput("data_time_btn", inline = TRUE),
        shiny::actionButton("data_assistant", "Data assistant", class = "btn-sm btn-outline-secondary", icon = shiny::icon("wand-magic-sparkles"),
                            title = "Check column types, fix problem cells, choose an outcome and predictors"),
        shiny::actionButton("data_next", "Next: analyze \u2192", class = "btn-primary btn-sm ms-auto pw-next-cta")),
      shiny::div(class = "pw-notes",
        shiny::uiOutput("back_to_start_data"),
        shiny::uiOutput("guide_bar_data"),
        shiny::uiOutput("assistant_ui"),
        shiny::uiOutput("data_messages")),
      bslib::card(full_screen = TRUE,
        bslib::card_header(class = "d-flex flex-wrap align-items-center justify-content-between gap-2",
          shiny::span("Your values"),
          shiny::span(class = "pw-grid-hint", "Right-click to add or remove rows and columns \u00B7 double-click a header to rename")),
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
        collapse_card("an_step1", "Step 1: What do you want to find out?",
          actions = shiny::tags$button(type = "button", class = "btn btn-sm pw-gear-btn",
                                       `data-bs-toggle` = "collapse", `data-bs-target` = "#an_settings",
                                       `aria-expanded` = "false", `aria-controls` = "an_settings",
                                       shiny::icon("sliders"), " \u03B1 & format"),
          shiny::div(id = "an_settings", class = "collapse pw-settings-tray mb-2",
            shiny::selectInput("alpha", shiny::span("Significance level (\u03B1) ", help_tip("p value")),
                               c("0.05 (standard)" = 0.05, "0.01 (strict)" = 0.01, "0.10 (lenient)" = 0.10), width = "100%"),
            shiny::selectInput("fmt_digits", "Means, SDs, differences and CIs", DIGIT_MODES, width = "100%"),
            shiny::selectInput("fmt_p_style", "p values", P_STYLES, width = "100%"),
            shiny::p(class = "small text-muted mb-0",
              "Test statistics (t, F, \u03C7\u00B2) and effect sizes always use 2 decimals (APA). Excel exports keep full precision. ",
              "See 'How many decimal places?' on the Learn page.")),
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
          shiny::conditionalPanel("input.goal == 'agreement' || input.test_choice == 'bland_altman'",
            shiny::div(class = "alert alert-info small", shiny::icon("circle-info"),
              " Put method A (reference) in column 1 and method B (new) in column 2. Differences are computed as column 2 \u2212 column 1.")),
          shiny::conditionalPanel("input.goal == 'compare_control' || input.test_choice == 'anova_dunnett' || input.addon_posthoc == 'dunnett'",
            shiny::selectInput("dunnett_ctrl", "Control group (reference)", choices = NULL)),
          shiny::conditionalPanel("input.goal == 'icc' || input.test_choice == 'icc'",
            shiny::fluidRow(
              shiny::column(6, shiny::selectInput("icc_model", "ICC model",
                c("Two-way, absolute agreement" = "twoway_agree", "Two-way, consistency" = "twoway_cons", "One-way random" = "oneway"))),
              shiny::column(6, shiny::selectInput("icc_unit", "Unit rated",
                c("Single rater / measure" = "single", "Average of raters / repeats" = "average")))),
            shiny::p(class = "small text-muted", "Koo & Li (2016): grade reliability using the 95% CI limits (<0.50 poor, 0.50\u20130.75 moderate, 0.75\u20130.90 good, >0.90 excellent).")),
          shiny::conditionalPanel("input.goal == 'goodness_of_fit' || input.test_choice == 'goodness_of_fit'",
            shiny::textInput("gof_expected", "Expected proportions or ratios (optional; blank = equal)", "", placeholder = "e.g. 3, 1 or 0.5, 0.25, 0.25")),
          shiny::conditionalPanel("input.goal == 'agreement_cat' || input.test_choice == 'cohens_kappa'",
            shiny::selectInput("kappa_weights", "Weights (3\u00D73+ ordered categories)",
              c("Unweighted (nominal)" = "unweighted", "Linear weights (equal steps)" = "linear", "Quadratic weights (penalise extreme disagreement)" = "quadratic"))),
          shiny::conditionalPanel("input.goal == 'diagnostic_2x2' || input.test_choice == 'diag_2x2'",
            shiny::div(class = "alert alert-info small", shiny::icon("circle-info"),
              " Layout: row 1 = test positive, row 2 = test negative; column 1 = condition positive, column 2 = condition negative.")),
          shiny::conditionalPanel("input.goal == 'rmst' || input.test_choice == 'rmst'",
            shiny::numericInput("rmst_tau", "Truncation time horizon \u03C4 (blank = automatic)", NA, min = 0)),
          shiny::conditionalPanel("input.goal == 'roc_compare' || input.test_choice == 'roc_compare'",
            shiny::selectizeInput("roc_vars", "Two numeric markers / scores to compare", choices = NULL, multiple = TRUE, options = list(maxItems = 2))),
          shiny::conditionalPanel("input.goal == 'one_sample'",
            shiny::numericInput("mu", "Compare to this value (e.g. a normal reference value)", value = 0))
        ),
        collapse_card("an_step2", "Step 2: Analysis plan",
          shiny::uiOutput("advice_ui"),
          shiny::uiOutput("nest_level_ui"),
          shiny::tags$details(id = "pw-override-details", class = "pw-override-box mb-3",
            shiny::tags$summary(shiny::icon("shuffle"), " Choose a different test (optional)"),
            shiny::div(class = "pw-override-body",
              shiny::p(class = "small text-muted mb-2", "Plotwise recommends a test from your data and goal. Choose another only if you have a reason (for example, your analysis plan named it). The choice is kept in the analysis record."),
              shiny::uiOutput("test_choice_ui"),
              shiny::uiOutput("test_choice_why"))),
          shiny::uiOutput("addons_ui")
        ),
        # pinned to the bottom of the window while the steps above scroll (UX review: Run was 2 screens down)
        shiny::div(class = "pw-run-bar",
          shiny::uiOutput("run_override_banner"),
          shiny::div(class = "d-flex align-items-center gap-2",
            shiny::uiOutput("run_bar_label", class = "pw-run-label"),
            shiny::actionButton("run", "Run analysis", class = "btn-primary btn-lg pw-run-btn", icon = shiny::icon("play"))))
      ),
      shiny::div(shiny::uiOutput("guide_bar_analyze"), shiny::uiOutput("study_plan_ui"), shiny::uiOutput("multiplicity_ui"), shiny::uiOutput("results_ui"))
    )
  )
}

# The graph-style panels of the Graph page (colours, points & lines, axes & titles, text & style,
# legend, significance), as accordion panels. prefix = input-name prefix: "g_" for the Graph page
# (unchanged ids), another prefix (e.g. "qpe_") for a module graph. module = TRUE leaves out the
# controls that only apply to the Graph page (log axis, axis break, bracket spacing...).
style_panels <- function(prefix = "g_", module = FALSE, palette = NULL, base_size = 14, bars = TRUE, sig = TRUE, order = FALSE, x_limits = FALSE) {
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
      if (bars) shiny::radioButtons(id("outline_mode"), "Outline (stroke) of bars / boxes / violins",
                          c("Group colour" = "group", "Black" = "black", "One colour:" = "custom"), inline = TRUE),
      if (bars) shiny::conditionalPanel(js("input.g_outline_mode == 'custom'"),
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
            "Filled triangle" = 17, "Open triangle" = 2, "Diamond" = 18))),
      if (!module) shiny::conditionalPanel(
        js("['bar','lollipop','waterfall','dumbbell','grouped_bar','stacked_bar','percent_bar','balloon','grouped_heatmap'].includes(input.g_graph_type)"),
        shiny::checkboxInput(id("show_values"), "Show numeric value labels on plot", FALSE)),
      shiny::sliderInput(id("line_width"), "Line thickness", 0.2, 2, 0.7, step = 0.1),
      if (!module) shiny::conditionalPanel(js("['scatter','line','spectrum','curve_fit'].includes(input.g_graph_type)"),
        shiny::checkboxInput(id("vary_shapes"), "Distinct point shape per series (B&W friendly)", FALSE)),
      if (!module) shiny::conditionalPanel(js("['line','spectrum'].includes(input.g_graph_type)"),
        shiny::checkboxInput(id("custom_linetypes"), "Per-series line types (solid / dashed / dotted)", FALSE),
        shiny::conditionalPanel(js("input.g_custom_linetypes"), shiny::uiOutput("linetype_pickers"))),
      if (!module) shiny::conditionalPanel(js("['bar','grouped_bar'].includes(input.g_graph_type)"),
        shiny::checkboxInput(id("err_upper"), "Upper-only error bars (Origin style)", FALSE),
        shiny::conditionalPanel(js("input.g_graph_type == 'bar'"),
          shiny::checkboxInput(id("bar_connect"), "Connect bar tops with polyline", FALSE),
          shiny::conditionalPanel(js("input.g_bar_connect"),
            shiny::div(class = "pw-colours", colour_input(id("bar_connect_col"), "Connecting line colour", "#DC2626"))),
          shiny::checkboxInput(id("bar_sig_shade"), "Shade bars by significance (dark grey = sig.)", FALSE))),
      shiny::tags$details(class = "pw-more",
        shiny::tags$summary("Spread, width, stroke & opacity"),
        shiny::conditionalPanel(js("input.g_graph_type != 'superplot'"),
          shiny::sliderInput(id("point_alpha"), "Point opacity", 0.1, 1, 0.85, step = 0.05),
          shiny::sliderInput(id("point_stroke"), "Point outline thickness", 0, 2, 0.6, step = 0.2),
          if (!module || bars) shiny::sliderInput(id("jitter"), "Horizontal spread of points", 0, 0.4, 0.12, step = 0.01),
          if (!module || bars) shiny::sliderInput(id("bar_width"), "Bar / box width", 0.2, 1, 0.6, step = 0.05)),
        shiny::sliderInput(id("err_width"), "Error-bar cap width", 0, 0.6, 0.25, step = 0.05))
    ),
    bslib::accordion_panel("Axes & titles", icon = shiny::icon("ruler-combined"),
      shiny::textInput(id("title"), "Graph title", ""),
      shiny::textInput(id("subtitle"), "Subtitle (optional)", ""),
      shiny::textInput(id("y_title"), "Y-axis title", placeholder = "automatic"),
      shiny::textInput(id("x_title"), "X-axis title", placeholder = "automatic"),
      shiny::fluidRow(shiny::column(6, shiny::numericInput(id("y_min"), "Y min", NA)),
                      shiny::column(6, shiny::numericInput(id("y_max"), "Y max", NA))),
      if (module && isTRUE(x_limits)) shiny::fluidRow(
        shiny::column(6, shiny::numericInput(id("x_min"), "X min", NA)),
        shiny::column(6, shiny::numericInput(id("x_max"), "X max", NA))),
      if (!module) shiny::conditionalPanel(js("['scatter','loess','density_2d','area','line','spectrum','dual_y','threshold_line','curve_fit','dose_curve','ridgeline','ecdf','dumbbell','bland_altman','km','cum_incidence','rmst','reverse_km','pca_scores','pca_biplot','volcano'].includes(input.g_graph_type)"),
        shiny::fluidRow(shiny::column(6, shiny::numericInput(id("x_min"), "X min", NA)),
                        shiny::column(6, shiny::numericInput(id("x_max"), "X max", NA))),
        shiny::selectInput(id("x_num_fmt"), "X number format", Y_NUM_FMTS, selected = "auto"),
        shiny::checkboxInput(id("x_reverse"), "Reverse X axis", FALSE),
        shiny::conditionalPanel(js("['scatter','loess','density_2d','area','line','spectrum','threshold_line','curve_fit','ridgeline','ecdf','bland_altman','pca_scores','pca_biplot'].includes(input.g_graph_type)"),
          shiny::checkboxInput(id("x_log"), "Logarithmic X axis (base 10)", FALSE))),
      if (!module) shiny::selectInput(id("y_num_fmt"), "Y number format", Y_NUM_FMTS, selected = "auto"),
      if (!module) shiny::checkboxInput(id("y_from_zero"), "Bars start at zero", TRUE),
      if (!module) shiny::checkboxInput(id("y_log"), "Logarithmic Y axis", FALSE),
      if (!module) shiny::checkboxInput(id("y_reverse"), "Reverse Y axis (top \u2192 bottom)", FALSE),
      if (!module) shiny::checkboxInput(id("y_break"), "Break the Y axis", FALSE),
      if (!module) shiny::conditionalPanel(js("input.g_y_break"),
        shiny::fluidRow(shiny::column(6, shiny::numericInput(id("y_break_from"), "Break from", NA)),
                        shiny::column(6, shiny::numericInput(id("y_break_to"), "Break to", NA))),
        shiny::sliderInput(id("y_break_upper"), "Height of the upper part", 0.15, 0.7, 0.35, step = 0.05),
        shiny::uiOutput(oid("y_break_note"))),
      shiny::sliderInput(id("x_angle"), "Rotate X labels", 0, 90, 0, step = 15),
      shiny::tags$details(class = "pw-more",
        shiny::tags$summary("Plot area: gridlines, frame, background & aspect ratio"),
        shiny::selectInput(id("grid"), "Gridlines",
          c("Automatic (follow style)" = "auto", "None" = "none", "Horizontal major only" = "y_major",
            "Vertical major only" = "x_major", "Major X & Y grid" = "xy_major", "Major + minor grid" = "xy_both")),
        shiny::radioButtons(id("panel_border"), "Plot frame", c("Automatic" = "auto", "Full box" = "box", "Axes only" = "axes"), inline = TRUE),
        shiny::sliderInput(id("frame_lwd"), "Frame / axis line thickness (0 = auto)", 0, 3, 0, step = 0.1),
        shiny::checkboxInput(id("minor_ticks"), "Show minor tick marks", FALSE),
        shiny::radioButtons(id("panel_bg"), "Plot background", c("White" = "white", "Soft grey" = "subtle", "Warm" = "warm", "Transparent" = "transparent"), inline = TRUE),
        shiny::selectInput(id("aspect"), "Panel aspect ratio",
          c("Automatic (fill canvas)" = "auto", "Square (1:1)" = "1", "Classic (4:3)" = "0.75",
            "Widescreen (16:9)" = "0.5625", "Wide banner (2:1)" = "0.5", "Tall (3:4)" = "1.333"))),
      if (!module) shiny::tags$details(class = "pw-more",
        shiny::tags$summary("Reference lines & bands (cut-offs / ranges)"),
        shiny::selectInput(id("ref_linetype"), "Reference line style", c("Dashed" = "dashed", "Dotted" = "dotted", "Solid" = "solid")),
        shiny::fluidRow(shiny::column(5, shiny::numericInput(id("hline_y"), "Horizontal Y", NA)),
                        shiny::column(7, shiny::textInput(id("hline_label"), "Label (optional)", ""))),
        shiny::fluidRow(shiny::column(5, shiny::numericInput(id("vline_x"), "Vertical X", NA)),
                        shiny::column(7, shiny::textInput(id("vline_label"), "Label (optional)", ""))),
        shiny::fluidRow(shiny::column(6, shiny::numericInput(id("yband_min"), "Shaded band Y min", NA)),
                        shiny::column(6, shiny::numericInput(id("yband_max"), "Shaded band Y max", NA)))),
      shiny::tags$details(class = "pw-more",
        shiny::tags$summary("Fine spacing (axis & tick gaps)"),
        shiny::sliderInput(id("gap_title_x"), "X numbers \u2194 X-axis title (pt)", 0, 40, 6, step = 1),
        shiny::sliderInput(id("gap_title_y"), "Y numbers \u2194 Y-axis title (pt)", 0, 40, 6, step = 1),
        shiny::sliderInput(id("gap_ticks"), "Axis line \u2194 axis numbers (pt)", 0, 20, 3, step = 1))
    ),
    bslib::accordion_panel("Text & style", icon = shiny::icon("font"),
      shiny::selectInput(id("theme"), "Overall style",
        c("Classic (journal axes)" = "classic",
          "Prism-style (crisp bold axes)" = "prism",
          "Editorial light grid" = "light",
          "Boxed with grid" = "bw",
          "Minimal grid" = "minimal",
          "Compact journal" = "journal")),
      shiny::sliderInput(id("base_size"), "Font size", 8, 28, base_size),
      shiny::selectInput(id("font_family"), "Font", c("Sans-serif (Arial/Helvetica)" = "sans", "Serif (Times)" = "serif", "Monospace" = "mono")),
      shiny::checkboxInput(id("bold_titles"), "Bold axis titles", TRUE),
      shiny::checkboxInput(id("show_caption"), "Show the footnote under the graph", TRUE),
      shiny::tags$details(class = "pw-more",
        shiny::tags$summary("Fine typography & label sizing"),
        shiny::radioButtons(id("title_align"), "Title & subtitle aligned", c("Left" = "left", "Centre" = "center", "Right" = "right"), selected = "center", inline = TRUE),
        shiny::sliderInput(id("axis_title_scale"), "Axis title size (% of font size)", 50, 250, 100, step = 5, post = "%"),
        shiny::sliderInput(id("axis_text_scale"), "Axis label size: numbers & group names (%)", 50, 250, 100, step = 5, post = "%"),
        shiny::checkboxInput(id("bold_axis_text"), "Bold axis labels (numbers & group names)", FALSE),
        shiny::conditionalPanel(js("input.g_show_caption"),
          shiny::radioButtons(id("caption_align"), "Footnote aligned", c("Left" = "left", "Centre" = "center", "Right" = "right"), inline = TRUE),
          if (!module) shiny::textInput(id("caption_custom"), "Custom footnote override (optional)", "")),
        if (!module) shiny::checkboxInput(id("label_repel"), "Labels inside the plot: move them apart so they don't overlap", TRUE),
        if (!module) shiny::sliderInput(id("label_scale"), "Size of labels inside the plot", 50, 250, 100, step = 10, post = "%"))
    ),
    bslib::accordion_panel("Legend", icon = shiny::icon("list"),
      # modules start with the legend on the right (a module graph has no server update that sets it;
      # without this the first choice, Hidden, would apply and multi-group graphs would lose their key)
      shiny::selectInput(id("legend_pos"), "Position", selected = if (module) "right" else NULL,
        choices = c("Hidden" = "none", "Right" = "right", "Left" = "left", "Bottom" = "bottom", "Top" = "top",
          "Inside the plot: top right" = "inside_tr", "Inside the plot: top left" = "inside_tl",
          "Inside the plot: bottom right" = "inside_br", "Inside the plot: bottom left" = "inside_bl",
          "Inside the plot: custom (X, Y)" = "inside_custom")),
      shiny::conditionalPanel(js("input.g_legend_pos == 'inside_custom'"),
        shiny::fluidRow(shiny::column(6, shiny::sliderInput(id("legend_x"), "Inside X (0-1)", 0, 1, 0.96, step = 0.02)),
                        shiny::column(6, shiny::sliderInput(id("legend_y"), "Inside Y (0-1)", 0, 1, 0.96, step = 0.02)))),
      shiny::checkboxInput(id("legend_frame"), "Draw box frame around legend", FALSE),
      shiny::radioButtons(id("legend_layout"), "Items",
        c("Automatic" = "auto", "In one row (side by side)" = "row", "In one column (stacked)" = "column")),
      shiny::tags$details(class = "pw-more",
        shiny::tags$summary("Alignment, sizing & spacing"),
        shiny::radioButtons(id("legend_align"), "Alignment", c("Start (left / top)" = "start", "Centre" = "center", "End (right / bottom)" = "end"),
                            selected = "center"),
        shiny::radioButtons(id("legend_box"), "Several legends (e.g. group and colour scale)",
          c("Automatic" = "auto", "Side by side" = "horizontal", "Stacked" = "vertical"), inline = FALSE),
        shiny::sliderInput(id("legend_text_scale"), "Legend text size", 50, 200, 100, step = 5, post = "%"),
        shiny::checkboxInput(id("legend_title"), "Show legend titles", TRUE),
        shiny::sliderInput(id("gap_legend"), "Space between plot (or Y-axis title) and legend", 0, 60, 11, step = 1),
        shiny::p(class = "small text-muted mb-0", "'In one row' (above or below the plot): if the row is wider than the graph, the legend text is made smaller to fit. Up to 5 items per line; with more, widen the graph (Size & export). A legend inside the plot can cover data: pick the emptiest corner."))
    ),
    if (sig) bslib::accordion_panel("Significance", icon = shiny::icon("star"),
      if (!module) shiny::checkboxInput(id("sig_show"), "Show significance from my analysis", TRUE),
      shiny::radioButtons(id("sig_style"), NULL, c("Stars (*, **, ***)" = "stars", "Exact p values" = "p"), inline = TRUE),
      if (!module) shiny::conditionalPanel(js("!input.g_sig_custom"),
        shiny::checkboxInput(id("sig_hide_ns"), "Hide non-significant comparisons", TRUE)),
      if (!module) shiny::checkboxInput(id("sig_custom"), "Select specific pairs only", FALSE),
      if (!module) shiny::conditionalPanel(js("input.g_sig_custom"), shiny::uiOutput("sig_pairs_ui")),
      shiny::sliderInput(id("sig_size"), "Label size", 2, 10, 5, step = 0.5),
      shiny::sliderInput(id("sig_offset"), if (module) "Move stars down / up (% of the data range)" else "Move brackets down / up (% of the data range)", -40, 80, 0, step = 2, post = "%"),
      if (!module) shiny::sliderInput(id("sig_spacing"), "Gap between stacked brackets", 0.4, 2.5, 1, step = 0.1, post = "\u00d7"),
      shiny::p(class = "small text-muted", "If a bracket overlaps a bar, box or violin, move it up; set Y max on 'Axes & titles' if it is cut off."),
      shiny::p(class = "small text-muted", "Stars: * p<0.05, ** p<0.01, *** p<0.001, **** p<0.0001")
    ),
    if (!module) bslib::accordion_panel("Annotations & inset", icon = shiny::icon("comment-dots"),
      shiny::div(class = "pw-howto small",
        shiny::strong("Add a text label (callout) to the graph"),
        shiny::tags$ol(class = "mb-1 ps-3",
          shiny::tags$li("Type the text, e.g. ", shiny::tags$em("p = 0.03"), " or ", shiny::tags$em("EC50 = 1.9 mM"), "."),
          shiny::tags$li("Click ", shiny::strong("Pick on graph"), ", then click the graph where the text should go."),
          shiny::tags$li("Optional: tick ", shiny::strong("Draw an arrow"), " and pick the point it should point to."),
          shiny::tags$li("The label appears on the graph straight away. Click ", shiny::strong("Keep it & add another"), " for more; remove one with \u00D7 in the list."))),
      shiny::textInput("g_ann_text", "1. Text", "", placeholder = "e.g. p = 0.03 or CMC = 1.88 mM"),
      shiny::div(class = "d-flex align-items-end gap-2",
        shiny::actionButton("g_ann_pick_text", "Pick on graph", icon = shiny::icon("crosshairs"), class = "btn-sm btn-outline-primary mb-3",
                            onclick = "pwAnnPick('text')"),
        shiny::numericInput("g_ann_x", "Text X", NA, width = "90px"), shiny::numericInput("g_ann_y", "Text Y", NA, width = "90px")),
      shiny::checkboxInput("g_ann_arrow", "Draw an arrow from the text to a point", FALSE),
      shiny::conditionalPanel("input.g_ann_arrow",
        shiny::div(class = "d-flex align-items-end gap-2",
          shiny::actionButton("g_ann_pick_tip", "Pick arrow tip", icon = shiny::icon("crosshairs"), class = "btn-sm btn-outline-primary mb-3",
                              onclick = "pwAnnPick('tip')"),
          shiny::numericInput("g_ann_xto", "Tip X", NA, width = "90px"), shiny::numericInput("g_ann_yto", "Tip Y", NA, width = "90px")),
        shiny::selectInput("g_ann_lt", "Arrow line style", c("Dashed" = "dashed", "Solid" = "solid", "Dotted" = "dotted"))),
      shiny::fluidRow(shiny::column(7, colour_input("g_ann_col", "Callout colour", "#0F172A")),
                      shiny::column(5, shiny::div(class = "pt-4", shiny::checkboxInput("g_ann_bold", "Bold", TRUE)))),
      shiny::div(class = "d-flex gap-1 mb-2",
        shiny::actionButton("g_ann_add", "Keep it & add another", icon = shiny::icon("plus"), class = "btn-sm btn-primary"),
        shiny::actionButton("g_ann_clear", "Clear all", class = "btn-sm btn-outline-secondary")),
      shiny::uiOutput("ann_list_ui"),
      shiny::hr(class = "my-2"),
      shiny::div(class = "pw-howto small", shiny::strong("Picture inset"), shiny::p(class = "mb-0", "Put a small image (a gel, a structure, a photo) in a corner of the graph.")),
      shiny::fileInput("g_inset_file", "Image file (PNG, JPEG, TIFF)", accept = c(".png", ".jpg", ".jpeg", ".tif", ".tiff")),
      shiny::fluidRow(shiny::column(6, shiny::selectInput("g_inset_pos", "Corner", c("Top-left" = "tl", "Top-right" = "tr", "Bottom-left" = "bl", "Bottom-right" = "br"))),
                      shiny::column(6, shiny::sliderInput("g_inset_size", "Width", 0.15, 0.70, 0.36, step = 0.02))),
      shiny::actionButton("g_inset_clear", "Remove inset image", class = "btn-sm btn-outline-secondary")
    )
  ))
}

# Graph settings navigator: search box, Essentials view and a one-line rail of sections.
# Works on top of the accordion built by graph_controls() (client side, inst/www/app.js), so every
# input keeps its id. GRAPH_SECTIONS maps rail labels to accordion panel titles.
# Redesign 9 Dec 2026: one thin vertical rail beside one section panel. The graph type is chosen in
# the canvas header (its own options show under "Essentials"), and export has one entry point: the
# Export dialog opened from the canvas header.
GRAPH_SECTIONS <- c(Essentials = "", Order = "Group order", Colours = "Colours", Points = "Points & lines",
                    Axes = "Axes & titles", Text = "Text & style", Legend = "Legend", Significance = "Significance",
                    Annotate = "Annotations & inset", Export = "Export")
GRAPH_SECTION_ICONS <- c(Essentials = "star", Order = "sort", Colours = "palette", Points = "circle-dot", Axes = "ruler-combined",
                         Text = "font", Legend = "list", Significance = "asterisk", Annotate = "comment-dots", Export = "download")
GRAPH_TYPE_SECTION <- "Options for this graph"
graph_settings_rail <- function() {
  shiny::div(class = "pw-gs-rail", role = "tablist", `aria-label` = "Graph settings sections", `aria-orientation` = "vertical",
    lapply(names(GRAPH_SECTIONS), function(k) shiny::tags$button(type = "button", class = paste("pw-gs-tab", if (k == "Essentials") "active"),
      `data-section` = GRAPH_SECTIONS[[k]], `data-key` = k, role = "tab",
      title = if (k == "Essentials") "Options for this graph and the settings used most often" else GRAPH_SECTIONS[[k]],
      onclick = sprintf("pwGraphSection('%s')", if (k == "Essentials") "*essentials*" else GRAPH_SECTIONS[[k]]),
      shiny::icon(GRAPH_SECTION_ICONS[[k]]), shiny::span(k))))
}
graph_settings_nav <- function() {
  shiny::div(class = "pw-gs-nav",
    shiny::div(class = "pw-gs-search",
      shiny::icon("magnifying-glass"),
      shiny::tags$input(id = "pw-gs-q", type = "search", class = "form-control form-control-sm", autocomplete = "off",
                        placeholder = "Search settings", `aria-label` = "Search graph settings",
                        oninput = "pwGraphSearch(this.value)")),
    shiny::div(id = "pw-gs-heading", class = "pw-gs-heading", "Essentials"),
    shiny::div(id = "pw-gs-empty", class = "small text-muted pw-gs-empty", "No setting matches. Try another word, or pick a section on the left."))
}

graph_controls <- function() {
  bslib::accordion(id = "graph_acc", open = c(GRAPH_TYPE_SECTION), multiple = TRUE,
    bslib::accordion_panel(GRAPH_TYPE_SECTION, icon = shiny::icon("chart-column"),
      shiny::conditionalPanel("['heatmap','volcano','pca_scores','pca_biplot','parallel','radar'].includes(input.g_graph_type)", shiny::uiOutput("mv_group_ui")),
      shiny::div(class = "pw-hidden-select",
        shiny::selectInput("g_graph_type", NULL, choices = GRAPH_TYPES$column, selectize = FALSE)),
      shiny::conditionalPanel(
        "!['ridgeline','dumbbell','heatmap','corr_heatmap','grouped_heatmap','radar','anova_diag','reg_diag','estimation','mosaic','roc','roc_compare','km','cum_incidence','rmst','reverse_km','dual_y'].includes(input.g_graph_type)",
        shiny::checkboxInput("g_flip", "Flip X \u2194 Y axes (horizontal)", FALSE)),
      shiny::conditionalPanel("['grouped_dot','grouped_bar','grouped_box','grouped_violin','interaction','rm_spaghetti'].includes(input.g_graph_type)",
        shiny::uiOutput("g_group_by_ui")),
      shiny::conditionalPanel("['grouped_dot','grouped_bar','grouped_box','grouped_violin','interaction'].includes(input.g_graph_type)",
        shiny::checkboxInput("g_panels", "Split into panels by the first factor (each with its own Y axis)", FALSE)),
      shiny::conditionalPanel("input.g_graph_type == 'before_after'",
        shiny::checkboxInput("g_ba_mean", "Overlay group mean \u00B1 error trendline", FALSE)),
      shiny::conditionalPanel("input.g_graph_type == 'actogram'",
        shiny::checkboxInput("g_actogram_double", "Double plot (each row shows two days, 48 h)", TRUE),
        shiny::numericInput("g_actogram_ymax", "Maximum counts displayed (blank = tallest value)", NA_real_, min = 0),
        shiny::checkboxInput("g_actogram_one_colour", "One colour for every column", FALSE)),
      shiny::conditionalPanel("input.g_graph_type == 'rm_spaghetti'",
        shiny::checkboxInput("g_rm_numeric_x", "Space X axis proportionally by numeric timepoints (e.g. Day 0, Day 10, Day 21)", FALSE),
        shiny::checkboxInput("g_rm_band", "Mean line with a shaded error band (no individual lines or markers)", FALSE)),
      shiny::conditionalPanel("['dot','beeswarm','bar','lollipop','mean_err','superplot','rm_spaghetti','interaction'].includes(input.g_graph_type) || (input.g_graph_type == 'before_after' && input.g_ba_mean)",
        shiny::selectInput("g_error", shiny::span("Error bars ", help_tip("SD vs SEM")),
          c("SD (data spread)" = "sd", "SEM (mean precision)" = "sem",
            "95% CI" = "ci95", "None" = "none")),
        shiny::radioButtons("g_center", "Centre line", c("Mean" = "mean", "Median (with IQR)" = "median"), inline = TRUE)),
      shiny::conditionalPanel("['scatter','density_2d'].includes(input.g_graph_type)",
        shiny::checkboxInput("g_fit_line", "Show fitted regression line", TRUE)),
      shiny::conditionalPanel("['scatter','density_2d','loess'].includes(input.g_graph_type)",
        shiny::checkboxInput("g_fit_ci", "Show 95% confidence band", TRUE)),
      shiny::conditionalPanel("input.g_graph_type == 'loess'",
        shiny::sliderInput("g_loess_span", "LOESS smoothness (span)", 0.25, 1.5, 0.75, step = 0.05)),
      shiny::conditionalPanel("input.g_graph_type == 'ridgeline'",
        shiny::sliderInput("g_ridge_overlap", "Ridge overlap / height", 0.6, 2.5, 1.4, step = 0.1),
        shiny::checkboxInput("g_ridge_median", "Draw median lines inside ridges", TRUE),
        shiny::checkboxInput("g_ridge_overlay", "Overlay all curves on one baseline (density plot)", FALSE)),
      shiny::conditionalPanel("input.g_graph_type == 'waterfall'",
        shiny::radioButtons("g_waterfall_mode", "Bar heights show",
          c("% change (col 2 vs col 1)" = "pct", "Raw difference (col 2 \u2212 col 1)" = "diff", "Column 1 values" = "raw"), inline = FALSE)),
      shiny::conditionalPanel("input.g_graph_type == 'dumbbell'",
        shiny::radioButtons("g_dumbbell_sort", "Sort rows",
          c("By paired change (\u0394)" = "delta", "By starting value" = "start", "Data order" = "data"), inline = TRUE)),
      shiny::conditionalPanel("input.g_graph_type == 'parallel'",
        shiny::radioButtons("g_parallel_scale", "Variable scale",
          c("Standardised (z-score)" = "zscore", "Min\u2013max (0 to 1)" = "minmax", "Original values" = "raw"), inline = FALSE)),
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
          shiny::sliderInput("g_vol_label_size", "Label size", 0.4, 2.5, 1, step = 0.1, post = "\u00d7"),
          shiny::checkboxInput("g_vol_label_box", "Labels in white boxes", FALSE),
          shiny::checkboxInput("g_vol_lines", "Dashed threshold lines (and caption)", TRUE),
          shiny::p(class = "small text-muted mb-0", "Point colours: 'Colours' panel. Point size and opacity: 'Points & lines'. Y min / max on 'Axes & titles'. The thresholds and the test are set on the Analyze page."))),
      shiny::conditionalPanel("['heatmap','corr_heatmap'].includes(input.g_graph_type)",
        shiny::div(class = "pw-gopts",
          shiny::conditionalPanel("input.g_graph_type == 'heatmap'",
            shiny::radioButtons("g_hm_scale", "Colours show", c("z-score per variable" = "row", "Original values" = "none"), inline = TRUE),
            shiny::fluidRow(shiny::column(6, shiny::checkboxInput("g_hm_rows_cluster", "Cluster variables", TRUE)),
                            shiny::column(6, shiny::div(class = "pt-1 small text-muted", "Samples: see below"))),
            shiny::radioButtons("g_hm_col_order", "Order of samples (columns)",
              c("Cluster all samples" = "cluster", "Group by the grouping column, cluster within each group" = "group_cluster",
                "Group by the grouping column, keep table order" = "group", "Table order (no clustering)" = "none")),
            shiny::selectInput("g_hm_dist", "Distance", c("Euclidean" = "euclidean", "Correlation (1 \u2212 r)" = "correlation")),
            shiny::numericInput("g_hm_zlim", "Cap the colour scale at \u00b1 (z-score; 0 = no cap)", 0, min = 0, max = 10, step = 0.5)),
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
        shiny::p(class = "small text-muted", "Run the dose-response analysis first to use its settings (e.g. fixed Top/Bottom).")),
      shiny::conditionalPanel("input.g_graph_type == 'spectrum'",
        shiny::div(class = "pw-gopts",
          shiny::checkboxInput("g_peak_auto", "Detect & label prominent peaks automatically", TRUE),
          shiny::conditionalPanel("input.g_peak_auto",
            shiny::fluidRow(
              shiny::column(6, shiny::numericInput("g_peak_n", "Max peaks", 5, min = 1, max = 30, step = 1)),
              shiny::column(6, shiny::sliderInput("g_peak_prom", "Prominence", 0.01, 0.5, 0.05, step = 0.01))),
            shiny::checkboxInput("g_peak_arrow", "Draw dashed arrows down to peaks", TRUE)))),
      shiny::conditionalPanel("input.g_graph_type == 'dual_y'",
        shiny::div(class = "pw-gopts",
          shiny::textInput("g_y2_title", "Right Y-axis title", "", placeholder = "automatic (column 2)"),
          shiny::fluidRow(
            shiny::column(6, shiny::numericInput("g_y2_min", "Right Y min", NA)),
            shiny::column(6, shiny::numericInput("g_y2_max", "Right Y max", NA))),
          shiny::selectInput("g_y2_linetype", "Right Y trace style", LINE_TYPES, selected = "dotted"),
          shiny::textInput("g_top_x_label", "Top secondary X-axis title (optional)", "", placeholder = "e.g. Fraction"),
          shiny::conditionalPanel("input.g_top_x_label && input.g_top_x_label.trim().length > 0",
            shiny::fluidRow(
              shiny::column(6, shiny::numericInput("g_top_x_scale", "Top X multiplier", 1, step = 0.1)),
              shiny::column(6, shiny::numericInput("g_top_x_offset", "Top X offset", 0, step = 1)))))),
      shiny::conditionalPanel("input.g_graph_type == 'threshold_line'",
        shiny::div(class = "pw-gopts",
          shiny::radioButtons("g_thresh_preset", "Threshold bands", c("AlphaFold pLDDT (50, 70, 90)" = "plddt", "Custom cut-offs" = "custom"), inline = TRUE),
          shiny::conditionalPanel("input.g_thresh_preset == 'custom'",
            shiny::textInput("g_thresh_breaks", "Cut-off Y thresholds (comma-separated)", "50, 70, 90"),
            shiny::textInput("g_thresh_cols", "Band hex colours (low to high)", "#FF7D45, #FFDB13, #65CBF3, #0053D6")))),
      shiny::conditionalPanel("['heatmap','volcano','pca_scores','pca_biplot','parallel','radar','corr_heatmap'].includes(input.g_graph_type)",
        shiny::actionLink("g_stratify", shiny::span(shiny::icon("layer-group"), " Make groups from a variable (e.g. high / low expression of one gene)"), class = "small d-block mb-2")),
      shiny::conditionalPanel("['sankey','alluvial'].includes(input.g_graph_type)",
        shiny::div(class = "pw-gopts",
          shiny::conditionalPanel("input.g_graph_type == 'alluvial'", shiny::uiOutput("alluvial_cols_ui"),
            shiny::p(class = "small text-muted", "Pick 2 or more categorical columns; drag to reorder. Each row (subject) flows from stage to stage.")),
          shiny::radioButtons("g_alluvial_colour", "Colour the flows by", c("First stage" = "first", "Last stage" = "last", "The category they leave" = "source"), inline = FALSE),
          shiny::p(class = "small text-muted mb-0", "Colours: 'Colours' panel (colour scheme). Transparency: 'Fill transparency'."))),
      shiny::conditionalPanel("input.g_graph_type == 'curve_fit'",
        shiny::div(class = "pw-gopts",
          shiny::selectInput("g_curve_model", "Curve model",
            c("Boltzmann sigmoidal (Tm)" = "boltzmann",
              "Michaelis-Menten" = "mm",
              "Hill sigmoidal" = "hill",
              "4-parameter logistic (4PL)" = "4pl",
              "Exponential association" = "exp_assoc",
              "Exponential decay" = "exp_decay",
              "Quadratic polynomial" = "quad")),
          shiny::checkboxInput("g_curve_drop_mid", "Dashed drop-line at midpoint (Tm / Km / EC50)", TRUE),
          shiny::checkboxInput("g_curve_eq_box", "Show fit parameter box inside plot", TRUE)))
    ),
    bslib::accordion_panel("Group order", icon = shiny::icon("sort"),
      shiny::uiOutput("order_ui")),
    !!!style_panels("g_"),
    graph_export_panel()
  )
}

# The one place to export a graph: size, resolution, file type, the ggplot2 script and the style file.
# The last section of the graph settings; opening it switches the canvas to the print preview, so the
# graph is shown at exactly the size it will be saved (pwGraphSection() in app.js).
graph_export_panel <- function() {
  bslib::accordion_panel("Export", icon = shiny::icon("download"),
    shiny::div(class = "pw-export-body",
      shiny::fluidRow(shiny::column(6, shiny::numericInput("g_width", "Width (in)", 5, 1, 20, 0.5)),
                      shiny::column(6, shiny::numericInput("g_height", "Height (in)", 4, 1, 20, 0.5))),
      shiny::sliderInput("g_dpi", "Resolution (dpi)", min = 150, max = 1200, value = 300, step = 50, ticks = FALSE, width = "100%"),
      shiny::uiOutput("dpi_note"),
      shiny::selectInput("g_format", "File type", c("PNG" = "png", "TIFF (journals)" = "tiff", "PDF (vector)" = "pdf", "SVG (vector, editable)" = "svg"), width = "100%"),
      shiny::p(class = "pw-side-note", "The graph on the right is shown at exactly this size."),
      shiny::downloadButton("dl_plot", "Download graph", class = "btn-primary w-100 mt-3"),
      shiny::tags$details(class = "pw-more mt-3",
        shiny::tags$summary("R script and style file"),
        shiny::div(class = "d-flex flex-column gap-2 mt-2",
          shiny::downloadButton("dl_plot_script", "ggplot2 R script (.R)", class = "btn-outline-secondary btn-sm"),
          shiny::downloadButton("dl_style_json", "Save style (.json)", class = "btn-sm btn-outline-secondary"),
          shiny::fileInput("upload_style_json", "Apply a saved style (.json)", accept = ".json")))))
}
pw_open_export <- "pwGraphSection('Export'); return false;"

ui_graph <- function() {
  bslib::nav_panel("4  Graph", value = "graph", icon = shiny::icon("chart-simple"),
    # fixed-height layout: the controls scroll on their own, so the graph stays in view
    bslib::layout_sidebar(class = "pw-graph-layout", height = "calc(100vh - 120px)", fillable = FALSE,
      sidebar = bslib::sidebar(width = 400, class = "pw-gset", title = NULL,
        graph_settings_rail(),
        shiny::div(class = "pw-gs-panel",
          graph_settings_nav(),
          shiny::div(class = "pw-preset-bar pw-gs-essential-extra",
            shiny::selectInput("g_preset", "Journal or output preset",
              choices = c("Choose a preset\u2026" = "", stats::setNames(names(GRAPH_PRESETS), vapply(GRAPH_PRESETS, `[[`, "", "label"))),
              width = "100%")),
          graph_controls(),
          shiny::actionButton("g_reset", "Reset to defaults", class = "btn-sm btn-outline-secondary pw-gs-reset"))),
      shiny::div(class = "pw-notes",
        shiny::uiOutput("back_to_start_graph"),
        shiny::uiOutput("guide_bar_graph"),
        shiny::uiOutput("graph_note")),
      shiny::div(class = "pw-graph-stage",
        shiny::div(class = "pw-graph-canvas",
          bslib::card(class = "pw-canvas-card",
            bslib::card_header(class = "pw-canvas-head",
              shiny::tags$button(type = "button", class = "btn btn-sm pw-type-btn", `data-bs-toggle` = "collapse",
                                 `data-bs-target` = "#pw-type-drawer", `aria-expanded` = "false", `aria-controls` = "pw-type-drawer",
                                 shiny::icon("chart-column"), shiny::span(id = "pw-type-name", "Scatter dot"), shiny::icon("chevron-down", class = "pw-type-caret")),
              shiny::actionButton("g_about", NULL, icon = shiny::icon("circle-info"), class = "btn-sm btn-link pw-about-btn",
                                  title = "About this graph: what it shows, how to read it, when to use it"),
              # the view follows the settings section (Export shows the print preview); kept as a hidden input
              shiny::div(class = "d-none", `aria-hidden` = "true",
                shiny::radioButtons("g_view_mode", NULL, c("Interactive" = "interactive", "Print preview" = "print"),
                                    selected = "interactive", inline = TRUE)),
              shiny::div(class = "d-flex align-items-center gap-2 ms-auto pw-canvas-actions",
                shiny::actionButton("g_pin_panel", "Pin", icon = shiny::icon("thumbtack"), class = "btn-sm btn-outline-secondary",
                                    title = "Pin this graph to the figure (5 Figure)"),
                shiny::actionButton("g_toggle_data", "Data", icon = shiny::icon("table"), class = "btn-sm btn-outline-secondary",
                                    title = "Show the values behind the graph"),
                shiny::tags$button(type = "button", class = "btn btn-sm btn-primary", onclick = pw_open_export,
                                   shiny::icon("download"), " Export"))),
            shiny::div(id = "pw-type-drawer", class = "collapse pw-type-drawer", shiny::uiOutput("graph_gallery")),
            shiny::div(class = "pw-mode-banner",
              shiny::conditionalPanel("input.g_view_mode != 'print'", class = "pw-mode-i",
                shiny::span("Click a point to edit its value, or a title, an axis or the legend to open its settings. Sizes are approximate here: ",
                  shiny::tags$a(href = "#", onclick = pw_open_export, "Export"), " shows the graph at its saved size."),
                shiny::tags$button(type = "button", class = "btn-close pw-hint-close", `aria-label` = "Hide this hint", onclick = "pwHideHint()")),
              shiny::conditionalPanel("input.g_view_mode == 'print'", class = "pw-mode-p",
                shiny::span("Print preview at the export size: ", shiny::uiOutput("plot_size_label", inline = TRUE), " ",
                  shiny::tags$a(href = "#", onclick = "pwGraphSection('*essentials*'); return false;", "Back to editing")))),
            bslib::card_body(class = "pw-canvas-body",
              shiny::conditionalPanel("input.g_view_mode != 'print'",
                shiny::div(class = "pw-iplot-wrap", shiny::plotOutput("iplot", click = "iplot_click", height = "auto"))),
              shiny::conditionalPanel("input.g_view_mode == 'print'",
                shiny::div(class = "pw-paper-desk", shiny::div(class = "pw-plot-wrap pw-paper", shiny::imageOutput("plot", height = "auto", inline = TRUE))),
                shiny::p(class = "small text-muted mb-0 mt-2 pw-canvas-hint",
                  shiny::icon("ruler-combined"), " Drawn at the export size (96 px per inch on screen). Scroll if it is larger than the window."))))),
        shiny::div(id = "pw-graph-drawer", class = "pw-graph-drawer",
          bslib::card(class = "pw-data-panel",
            bslib::card_header(class = "d-flex align-items-center justify-content-between",
              shiny::span(shiny::icon("table"), " Data"),
              shiny::actionButton("g_close_drawer", NULL, icon = shiny::icon("xmark"),
                                  class = "btn-sm btn-link text-muted p-0 pw-drawer-close",
                                  title = "Hide data panel", `aria-label` = "Hide data panel")),
            shiny::uiOutput("undo_ui_graph"),
            shiny::uiOutput("sel_choice_ui"),
            rhandsontable::rHandsontableOutput("sel_grid"),
            shiny::uiOutput("sel_note"))))
    )
  )
}

ui_power <- function() {
  bslib::nav_panel("Sample size & power", value = "power", icon = shiny::icon("calculator"),
    bslib::navset_underline(id = "ss_mode",
      bslib::nav_panel("Guided planner", value = "guide", icon = shiny::icon("route"), shiny::div(class = "pt-3", ui_ss_guide())),
      bslib::nav_panel("Calculator", value = "calc", icon = shiny::icon("sliders"), shiny::div(class = "pt-3",
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(width = 380, title = "Plan your study",
        shiny::tags$button(type = "button", class = "btn btn-sm btn-link pw-mod-back",
                           onclick = "Shiny.setInputValue('goto_start', Date.now(), {priority: 'event'})",
                           shiny::icon("arrow-left"), " Back to Start"),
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
            shiny::em("smallest difference that would matter."),
            " If unsure, be conservative: a smaller effect or a larger SD means you need more samples."),
          shiny::p(class = "small text-muted mb-0",
            "The calculators follow Wan Nor Arifin's Sample Size Calculator (wnarifin.github.io), using the same formulas and rounding, ",
            "so results can be checked against it. Designs marked 'Additional' are not part of that calculator.")))
    ))))
  )
}

ref_list <- function(keys, class = "pw-refs") {
  shiny::tags$ol(class = class, lapply(cite(keys), shiny::tags$li))
}

ui_learn <- function() {
  core <- c("motulsky_ib", "altman_psmr", "kirkwood", "maxwell", "collett", "motulsky_fit", "cohen1988", "hosmer", "harrell2015")
  bslib::nav_panel("Learn", value = "learn", icon = shiny::icon("graduation-cap"),
    bslib::navset_tab(id = "learn_tabs",
      bslib::nav_panel("Lessons", icon = shiny::icon("chalkboard-user"), shiny::div(class = "pt-3", ui_learn_lessons())),
      bslib::nav_panel("Graphs explained", value = "graphs", icon = shiny::icon("chart-simple"), shiny::div(class = "pt-3", ui_learn_graphs())),
      bslib::nav_panel("Which analysis?", icon = shiny::icon("sitemap"), shiny::div(class = "pt-3",
    bslib::navset_card_tab(id = "dt_tabs",
      title = shiny::span(shiny::icon("sitemap"), " Which analysis should I use?"),
      bslib::nav_panel("Step by step", shiny::uiOutput("dt_step")),
      bslib::nav_panel("Flowchart",
        shiny::div(class = "d-flex flex-wrap align-items-center gap-3 mb-2",
          shiny::p(class = "small text-muted mb-0", shiny::span(class = "pw-key q", "Question"), " ", shiny::span(class = "pw-key leaf", "Analysis"), " ",
                   shiny::span(class = "pw-key power", "Planning"), " Blue text = your answer. Click an analysis to see why, its assumptions and an example."),
          shiny::div(class = "ms-auto d-flex align-items-center gap-2",
            shiny::selectInput("dt_branch", "Show branch", choices = dt_flow_branches(), selected = "start", width = "260px"),
            shiny::sliderInput("dt_zoom", "Zoom", min = 0.3, max = 1.2, value = 0.8, step = 0.1, ticks = FALSE, width = "170px"),
            shiny::downloadButton("dt_flow_dl", "SVG", class = "btn-sm btn-outline-secondary"))),
        shiny::div(class = "pw-flow", shiny::uiOutput("dt_flow"))),
      bslib::nav_panel("Full decision map",
        shiny::p(class = "small text-muted", "Every path from your question to the analysis. Bold = your answer; grey = the next question; \u2192 = the recommended analysis and the table type to use."),
        dt_outline())),
      bslib::card(bslib::card_header("Which test? (the rules Plotwise follows)"),
        shiny::tags$table(class = "table table-sm pw-rules",
          shiny::tags$thead(shiny::tags$tr(shiny::tags$th("Your situation"), shiny::tags$th("Normal data"), shiny::tags$th("Not normal / ranks"))),
          shiny::tags$tbody(
            shiny::tags$tr(shiny::tags$td("2 independent groups"), shiny::tags$td("Welch t test"), shiny::tags$td("Mann-Whitney")),
            shiny::tags$tr(shiny::tags$td("2 paired groups"), shiny::tags$td("Paired t test"), shiny::tags$td("Wilcoxon matched-pairs")),
            shiny::tags$tr(shiny::tags$td("3+ independent groups"), shiny::tags$td("Welch's ANOVA + Games-Howell (or one-way ANOVA + Tukey, or Dunnett vs control)"), shiny::tags$td("Kruskal-Wallis + Dunn")),
            shiny::tags$tr(shiny::tags$td("3+ repeated measures"), shiny::tags$td("Repeated-measures ANOVA + Holm paired t tests (GG corrected)"), shiny::tags$td("Friedman + Holm Wilcoxon")),
            shiny::tags$tr(shiny::tags$td("Several values per unit (cells per animal, wells per culture)"), shiny::tags$td(colspan = 2, "Same tests on one value per unit (unit means); or a linear mixed model with a random intercept per unit (default when units are incomplete across groups)")),
            shiny::tags$tr(shiny::tags$td("Groups defined by two factors"), shiny::tags$td("Two-way ANOVA + Sidak (or two-way RM/mixed ANOVA when a Subject column repeats)"), shiny::tags$td("Two-way ANOVA on log values + Sidak (if positive & log improves fit)")),
            shiny::tags$tr(shiny::tags$td("Method comparison / reliability / scale consistency"), shiny::tags$td(colspan = 2, "Bland-Altman bias & LoA, Intraclass correlation (ICC), Cohen's kappa (categories), Cronbach's alpha (scale items)")),
            shiny::tags$tr(shiny::tags$td("One group vs a known value"), shiny::tags$td("One-sample t test"), shiny::tags$td("Wilcoxon signed-rank")),
            shiny::tags$tr(shiny::tags$td("Two numeric variables"), shiny::tags$td("Pearson r / linear regression (residual checks)"), shiny::tags$td("Spearman \u03C1 (or Kendall's \u03C4_b for small samples / many ties)")),
            shiny::tags$tr(shiny::tags$td("Dose / concentration vs response"), shiny::tags$td(colspan = 2, "4-parameter logistic curve (EC50 / IC50)")),
            shiny::tags$tr(shiny::tags$td("Counts in categories"), shiny::tags$td(colspan = 2, "Pearson chi-square / Fisher's exact (R\u00D7C), McNemar mid-p (paired 2\u00D72), Cochran-Armitage (trend), binomial/chi-square GOF")),
            shiny::tags$tr(shiny::tags$td("Time to an event"), shiny::tags$td(colspan = 2, "Kaplan-Meier + log-rank (Peto-Peto for early separation), RMST (no PH required), Cox HR, reverse KM follow-up")),
            shiny::tags$tr(shiny::tags$td("Diagnostic test vs disease"), shiny::tags$td(colspan = 2, "ROC curve & DeLong AUC, paired DeLong ROC comparison, or 2\u00D72 sensitivity/specificity/PPV/NPV/LR")),
            shiny::tags$tr(shiny::tags$td("Several predictors + one outcome"), shiny::tags$td(colspan = 2, "Linear, logistic, ordinal proportional-odds, Poisson / negative-binomial (counts), or Cox regression")),
            shiny::tags$tr(shiny::tags$td("Many variables per subject"), shiny::tags$td(colspan = 2, "PCA (standardised), volcano analysis (Welch / Mann-Whitney + Benjamini-Hochberg FDR), or Cronbach's alpha"))
          )),
        shiny::div(class = "pw-src", shiny::strong("Based on: "), paste(cite(ADVISOR_REFS), collapse = " \u2022 "))))),
      bslib::nav_panel("Key ideas", icon = shiny::icon("book-open"), shiny::div(class = "pt-3",
      bslib::card(bslib::card_header("Key ideas in plain language"),
        bslib::accordion(open = FALSE, !!!lapply(names(GLOSSARY), function(k)
          bslib::accordion_panel(k, shiny::p(GLOSSARY[[k]]),
            if (length(GLOSSARY_REFS[[k]])) shiny::div(class = "pw-src", shiny::strong("Source: "),
              paste(cite(GLOSSARY_REFS[[k]]), collapse = " \u2022 ")))))))),
      bslib::nav_panel("Rules & conventions", icon = shiny::icon("scale-balanced"), shiny::div(class = "pt-3",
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
        shiny::div(class = "pw-src", shiny::strong("Sources: "), paste(cite(c("apa7", "nejm2019", "graphpad_p", "cole2015")), collapse = " \u2022 ")))))),
      bslib::nav_panel("Books & papers", icon = shiny::icon("book"), shiny::div(class = "pt-3",
    bslib::layout_columns(col_widths = c(6, 6),
      bslib::card(bslib::card_header(shiny::icon("book"), " Recommended textbooks"),
        shiny::p(class = "small text-muted", "Plotwise's explanations and test-choice rules follow these standard texts. Start with Motulsky for intuition and Altman or Kirkwood & Sterne for medical statistics."),
        ref_list(core)),
      bslib::card(bslib::card_header(shiny::icon("file-lines"), " Method papers"),
        ref_list(setdiff(names(REFS), core))))))))
}

ui_composer <- function() {
  bslib::nav_panel("5  Figure", value = "composer", icon = shiny::icon("table-cells-large"),
    bslib::layout_sidebar(class = "pw-graph-layout", height = "calc(100vh - 120px)", fillable = FALSE,
      sidebar = bslib::sidebar(width = 340, title = "Compose figure",
        shiny::fileInput("cmp_upload_img", "Add an image (PNG, JPG, TIFF): a plot from other software, a photo, a gel or a micrograph",
                         accept = c(".png", ".jpg", ".jpeg", ".tif", ".tiff"), multiple = TRUE, buttonLabel = "Upload\u2026"),
        shiny::strong("Panels"),
        shiny::uiOutput("composer_list"),
        shiny::hr(),
        shiny::selectInput("cmp_layout", "Layout", COMPOSER_LAYOUTS, selected = "auto", width = "100%"),
        shiny::selectInput("cmp_tags", "Panel labels", COMPOSER_TAGS, selected = "A", width = "100%"),
        shiny::checkboxInput("cmp_unify_font", "Unify font & base size across panels", FALSE),
        shiny::conditionalPanel("input.cmp_unify_font",
          shiny::fluidRow(
            shiny::column(6, shiny::numericInput("cmp_base_size", "Font size (pt)", 11, 6, 24, 1)),
            shiny::column(6, shiny::selectInput("cmp_font_family", "Font", c("Sans (Arial)" = "sans", "Serif (Times)" = "serif", "Mono (Courier)" = "mono"))))),
        shiny::checkboxInput("cmp_collect_guides", "Combine shared legends", FALSE),
        shiny::tags$details(class = "pw-more",
          shiny::tags$summary("Title, subtitle & caption"),
          shiny::textInput("cmp_title", "Figure title", ""),
          shiny::textInput("cmp_subtitle", "Subtitle", ""),
          shiny::textInput("cmp_caption", "Caption", "")),
        shiny::hr(),
        shiny::fluidRow(
          shiny::column(6, shiny::numericInput("cmp_w", "Width (in)", 8, 2, 24, 0.5)),
          shiny::column(6, shiny::numericInput("cmp_h", "Height (in)", 5, 2, 24, 0.5))),
        shiny::sliderInput("cmp_dpi", "Resolution (dpi)", min = 150, max = 1200, value = 300, step = 50, ticks = FALSE),
        shiny::selectInput("cmp_fmt", "Export format", c("PNG" = "png", "TIFF (journals)" = "tiff", "PDF (vector)" = "pdf", "SVG (vector)" = "svg")),
        shiny::div(class = "d-flex gap-2 mb-2",
          shiny::uiOutput("dl_composer_btn", class = "flex-grow-1 d-flex"),
          shiny::actionButton("cmp_clear", "Clear", class = "btn-outline-secondary btn-sm")),
      ),
      shiny::uiOutput("composer_canvas")
    )
  )
}

app_ui <- function() {
  shiny::addResourcePath("pw", app_www())
  brand_svg <- paste0(
    '<svg class="pw-brand-mark" viewBox="0 0 24 24" width="22" height="22" aria-hidden="true">',
    '<rect x="1.5" y="1.5" width="21" height="21" rx="6" fill="#EEF2FF" stroke="#C7D2FE" stroke-width="1"/>',
    '<line x1="6" y1="17.5" x2="18.5" y2="17.5" stroke="#94A3B8" stroke-width="1.2" stroke-linecap="round"/>',
    '<line x1="6" y1="6.5" x2="6" y2="17.5" stroke="#94A3B8" stroke-width="1.2" stroke-linecap="round"/>',
    '<path d="M7.5 14.8 L11.8 11.2 L16.8 8.2" fill="none" stroke="#254EDB" stroke-width="1.7" stroke-linecap="round"/>',
    '<circle cx="7.5" cy="14.8" r="1.8" fill="#0D7A72"/>',
    '<circle cx="11.8" cy="11.2" r="1.8" fill="#254EDB"/>',
    '<circle cx="16.8" cy="8.2" r="1.8" fill="#0D7A72"/>',
    '</svg>'
  )
  bslib::page_navbar(
    id = "nav", lang = "en", fillable = FALSE, window_title = "Plotwise \u2014 guided statistics",
    title = shiny::span(class = "pw-brand", shiny::HTML(brand_svg), shiny::strong("Plotwise"), shiny::span(class = "pw-tag", "guided statistics")),
    theme = bslib::bs_theme(version = 5, primary = "#254EDB", secondary = "#5A677D",
                            base_font = bslib::font_collection("-apple-system", "BlinkMacSystemFont", "Segoe UI", "Inter", "Roboto", "Helvetica Neue", "Arial", "sans-serif"),
                            "navbar-bg" = "#FFFFFF", "body-bg" = "#F5F6F8"),
    header = shiny::tagList(
      shinyjs::useShinyjs(),
      # ?v= changes whenever the file changes, so browsers never run a stale copy after an update
      shiny::tags$link(rel = "stylesheet", href = www_url("styles.css")),
      shiny::tags$script(src = www_url("app.js"))
    ),
    ui_start(), ui_data(), ui_analyze(), ui_graph(), ui_composer(), ui_learn(),
    bslib::nav_menu("Modules", value = "modules_menu", icon = shiny::icon("puzzle-piece"), align = "left",
      "Plan", ui_power(), "----",
      "Lab workflows", ui_qpcr(), ui_biochem(), ui_animal(), ui_drosophila(), ui_batch(), "----",
      "Statistics", ui_advanced(), ui_psm()),   # PSM is reached from Advanced analyses (its menu item is hidden by CSS)
    bslib::nav_spacer(),
    bslib::nav_item(shiny::actionLink("open_project_modal",
      shiny::span(shiny::icon("folder-open"), shiny::span(class = "pw-lbl", " Project")),
      class = "nav-link pw-util-link", title = "Save or load a .plotwise project file")),
    bslib::nav_item(shiny::actionLink("open_quick_jump",
      shiny::span(shiny::icon("bolt"), shiny::span(class = "pw-lbl", " Quick Jump "), shiny::tags$kbd(class = "pw-kbd", "\u2318K")),
      class = "nav-link pw-quickjump-nav", title = "Jump straight to any test or tool (Cmd/Ctrl+K)")),
    bslib::nav_item(shiny::div(class = "pw-hints-nav", bslib::input_switch("guide_on", "Guided hints", value = TRUE))),
    if (isTRUE(getOption("plotwise.desktop")))   # the desktop shell intercepts this address and checks for a new version
      bslib::nav_item(shiny::tags$a(href = "/__plotwise/check-for-updates", class = "nav-link pw-icon-link", title = "Check for a new version of Plotwise",
                                    `aria-label` = "Check for updates", shiny::icon("rotate"))),
    bslib::nav_item(shiny::actionLink("report_problem", shiny::icon("bug"),
                                      class = "nav-link pw-icon-link", title = "Report a problem", `aria-label` = "Report a problem"))
  )
}

www_url <- function(f) sprintf("pw/%s?v=%s", f, format(as.numeric(file.mtime(file.path(app_www(), f))), scientific = FALSE))

app_www <- function() {
  p <- system.file("www", package = "plotwise")
  if (nzchar(p)) p else normalizePath(file.path(getOption("plotwise.root", "."), "inst", "www"))
}
