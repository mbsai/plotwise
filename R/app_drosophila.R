# Drosophila Experimental Assays UI + Server ---------------------------------

ui_drosophila <- function() {
  dr_tpl_card <- function(id, icon_name, title, desc) {
    shiny::tags$button(
      id = id, type = "button", class = "action-button pw-mod-card",
      shiny::span(class = "pw-mod-icon", shiny::icon(icon_name)),
      shiny::div(
        shiny::div(class = "pw-mod-title", title),
        shiny::div(class = "pw-mod-desc", desc)
      )
    )
  }

  bslib::nav_panel_hidden("drosophila",
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(width = 310, title = "Drosophila experimental assays",
        shiny::tags$button(type = "button", class = "btn btn-sm btn-link pw-mod-back",
                           onclick = "Shiny.setInputValue('goto_start', Date.now(), {priority: 'event'})",
                           shiny::icon("arrow-left"), " Back to Start"),
        shiny::p(class = "small text-muted",
          "Lifespan & Gompertz mortality, TriKinetics DAM sleep & circadian periodograms, RING climbing, CAFE feeding, behaviour, development, Smurf and fly crosses — each with primary method citations."),
        shiny::selectInput("dr_example", "Example dataset", DROSO_EXAMPLES, selected = "lifespan"),
        shiny::div(class = "d-flex gap-1 mb-2",
          shiny::actionButton("dr_load_ex", "Load example", class = "btn-sm btn-outline-primary", icon = shiny::icon("bug")),
          shiny::actionButton("dr_blank_tbl", "Blank template", class = "btn-sm btn-outline-secondary")),
        shiny::fileInput("dr_import", "Import CSV / Excel / DAM .txt", accept = c(".csv", ".xlsx", ".xls", ".txt")),
        shiny::hr(class = "my-2"),
        shiny::p(class = "small text-muted mb-0",
          "Each plot card has its own ", shiny::strong("Adjust the graph"), " panel (colours, shapes, axes and legend) plus a ",
          shiny::strong("Methods & what to cite"), " panel listing original primary papers.")
      ),
      bslib::navset_card_tab(id = "dr_tabs",

        # 1. Lifespan & Stress Survival ---------------------------------------
        bslib::nav_panel("Lifespan & Stress Survival", value = "lifespan",
          bslib::layout_column_wrap(width = 1 / 2, fill = FALSE,
            bslib::card(
              bslib::card_header("Lifespan / Stress Tally & Survival Models"),
              bslib::card_body(
                shiny::fluidRow(
                  shiny::column(6, shiny::selectInput("dr_life_weight", "Survival curve test",
                    c("Log-rank (Mantel-Cox)" = "logrank",
                      "Gehan-Breslow-Wilcoxon (early)" = "gehan",
                      "Tarone-Ware (intermediate)" = "tarone_ware",
                      "Harrington-Fleming late (1 - S)" = "fleming_late"))),
                  shiny::column(6, shiny::selectInput("dr_life_view", "Plot view",
                    c("Kaplan-Meier survival curve" = "km",
                      "Gompertz log-mortality (ln u)" = "mortality",
                      "Median vs Max lifespan quantile" = "max_lifespan")))),
                shiny::fluidRow(
                  shiny::column(6, shiny::sliderInput("dr_life_pct", "Wang-Allison max lifespan quantile", 75, 95, 90, step = 5, post = "%")),
                  shiny::column(6, shiny::div(class = "pt-3",
                    shiny::checkboxInput("dr_life_ci", "Show 95% confidence band", TRUE),
                    shiny::checkboxInput("dr_life_censor", "Mark censored flies (+)", TRUE)))),
                shiny::p(class = "small text-muted mb-1", "Use vial tallies (Day/Hour, Group, Vial, Dead, Censored) or individual Event (0/1) rows."),
                rhandsontable::rHandsontableOutput("dr_life_hot"),
                shiny::uiOutput("dr_life_tbl"),
                shiny::div(class = "mt-2 d-flex flex-wrap gap-2",
                  shiny::downloadButton("dr_life_xlsx", "Export Excel + citations", class = "btn-sm btn-outline-primary"),
                  shiny::actionButton("dr_open_life", "Open in Graph Editor", class = "btn-sm btn-outline-secondary", icon = shiny::icon("up-right-from-square")))
              )
            ),
            bslib::card(
              bslib::card_header("Survival, Max Lifespan & Gompertz Mortality Plot"),
              bslib::card_body(
                preview_output("dr_life_preview"),
                export_ui("dr_life_plot", w = 6.5, h = 4.2, pin_id = "dr_pin_life"),
                module_style_ui("drl_", palette = "Colour-blind safe (Okabe-Ito)", base_size = 13, bars = FALSE, sig = FALSE, order = FALSE, x_limits = TRUE),
                shiny::uiOutput("dr_refs_lifespan")
              )
            )
          )
        ),

        # 2. Sleep & Circadian (TriKinetics DAM) ------------------------------
        bslib::nav_panel("Sleep & Circadian (DAM)", value = "dam",
          bslib::layout_column_wrap(width = 1 / 2, fill = FALSE,
            bslib::card(
              bslib::card_header("Activity Counts & Circadian Parameters"),
              bslib::card_body(
                shiny::fluidRow(
                  shiny::column(6, shiny::selectInput("dr_dam_view", "Plot view",
                    c("24 h Sleep profile (LD)" = "sleep_profile",
                      "24 h Activity profile (LD)" = "activity_profile",
                      "Double-plotted actogram (48 h)" = "actogram",
                      "Circadian periodogram (DD)" = "periodogram"))),
                  shiny::column(6, shiny::selectInput("dr_dam_period", "Periodogram method",
                    c("Sokolove-Bushell chi-square" = "chisq",
                      "Lomb-Scargle periodogram" = "lomb_scargle")))),
                shiny::fluidRow(
                  shiny::column(6, shiny::numericInput("dr_dam_pmin", "Period scan min (h)", 16, min = 8, max = 24, step = 1)),
                  shiny::column(6, shiny::numericInput("dr_dam_pmax", "Period scan max (h)", 32, min = 24, max = 48, step = 1))),
                shiny::p(class = "small text-muted mb-1", "Edit binned DAM counts below (or import a raw 42-column TriKinetics Monitor.txt file)."),
                rhandsontable::rHandsontableOutput("dr_dam_hot"),
                shiny::uiOutput("dr_dam_tbl"),
                shiny::div(class = "mt-2",
                  shiny::downloadButton("dr_dam_xlsx", "Export Excel + citations", class = "btn-sm btn-outline-primary"))
              )
            ),
            bslib::card(
              bslib::card_header("Sleep Profile, Actogram & Periodogram"),
              bslib::card_body(
                preview_output("dr_dam_preview"),
                export_ui("dr_dam_plot", w = 6.8, h = 4.4, pin_id = "dr_pin_dam"),
                module_style_ui("drd_", palette = "Colour-blind safe (Okabe-Ito)", base_size = 13, bars = FALSE, sig = FALSE, order = FALSE, x_limits = TRUE),
                shiny::uiOutput("dr_refs_dam")
              )
            )
          )
        ),

        # 3. Locomotion, Feeding & Behaviour ----------------------------------
        bslib::nav_panel("Locomotion, Feeding & Behaviour", value = "behavior",
          bslib::layout_column_wrap(width = 1 / 2, fill = FALSE,
            bslib::card(
              bslib::card_header("Assay Selection & Replicate Data"),
              bslib::card_body(
                shiny::radioButtons("dr_beh_mode", "Behaviour / feeding workflow",
                  c("Climbing / RING negative geotaxis (A50)" = "climbing",
                    "CAFE capillary feeding (evaporation blank)" = "cafe",
                    "T-maze Preference / Learning Index (PI vs 0)" = "tmaze",
                    "Courtship conditioning (CI, LI & Latency)" = "courtship",
                    "Chill coma recovery time (CCRT, censored)" = "ccrt"),
                  inline = FALSE),
                shiny::conditionalPanel("input.dr_beh_mode == 'climbing'",
                  shiny::radioButtons("dr_climb_metric", "Climbing endpoint",
                    c("% passing threshold" = "pct_passed", "Mean climbing height (cm)" = "height"),
                    selected = "pct_passed", inline = TRUE)),
                shiny::conditionalPanel("input.dr_beh_mode == 'cafe'",
                  shiny::fluidRow(
                    shiny::column(7, shiny::radioButtons("dr_cafe_view", "CAFE plot view",
                      c("Daily intake" = "daily", "Cumulative" = "cumulative", "2-choice PI" = "preference"),
                      selected = "daily", inline = TRUE)),
                    shiny::column(5, shiny::numericInput("dr_cafe_ul_mm", "Capillary uL / mm", round(5 / 32, 4), min = 0.001, step = 0.01)))),
                shiny::conditionalPanel("input.dr_beh_mode == 'courtship'",
                  shiny::radioButtons("dr_court_view", "Courtship plot view",
                    c("Courtship Index (CI)" = "ci", "Copulation latency" = "latency"),
                    selected = "ci", inline = TRUE)),
                rhandsontable::rHandsontableOutput("dr_beh_hot"),
                shiny::uiOutput("dr_beh_tbl"),
                shiny::div(class = "mt-2 d-flex flex-wrap gap-2",
                  shiny::downloadButton("dr_beh_xlsx", "Export Excel + citations", class = "btn-sm btn-outline-primary"),
                  shiny::actionButton("dr_open_beh", "Open in Graph Editor", class = "btn-sm btn-outline-secondary", icon = shiny::icon("up-right-from-square")))
              )
            ),
            bslib::card(
              bslib::card_header("Behavioural Assay Plot & Citations"),
              bslib::card_body(
                preview_output("dr_beh_preview"),
                export_ui("dr_beh_plot", w = 6.5, h = 4.2, pin_id = "dr_pin_beh"),
                module_style_ui("drb_", palette = "Colour-blind safe (Okabe-Ito)", base_size = 13, bars = FALSE, sig = FALSE, order = FALSE, x_limits = TRUE),
                shiny::uiOutput("dr_refs_behavior")
              )
            )
          )
        ),

        # 4. Development, Fecundity & Smurf -----------------------------------
        bslib::nav_panel("Development, Fecundity & Smurf", value = "dev",
          bslib::layout_column_wrap(width = 1 / 2, fill = FALSE,
            bslib::card(
              bslib::card_header("Developmental Kinetics, Reproduction & Gut Aging"),
              bslib::card_body(
                shiny::radioButtons("dr_dev_mode", "Assay workflow",
                  c("Developmental timing (Pupariation & Eclosion T50)" = "development",
                    "Fecundity & hatchability (Eggs / female / day & AUC)" = "fecundity",
                    "Smurf intestinal barrier dysfunction (% Smurf & S50)" = "smurf"),
                  inline = FALSE),
                shiny::conditionalPanel("input.dr_dev_mode == 'development'",
                  shiny::radioButtons("dr_dev_view", "Development view",
                    c("Cumulative timing curves" = "timing", "Egg-to-adult viability (%)" = "viability"),
                    selected = "timing", inline = TRUE)),
                shiny::conditionalPanel("input.dr_dev_mode == 'fecundity'",
                  shiny::radioButtons("dr_fec_view", "Fecundity view",
                    c("Daily rate (eggs/female/day)" = "daily", "Cumulative lifetime AUC" = "cumulative"),
                    selected = "daily", inline = TRUE)),
                rhandsontable::rHandsontableOutput("dr_dev_hot"),
                shiny::uiOutput("dr_dev_tbl"),
                shiny::div(class = "mt-2",
                  shiny::downloadButton("dr_dev_xlsx", "Export Excel + citations", class = "btn-sm btn-outline-primary"))
              )
            ),
            bslib::card(
              bslib::card_header("Development, Fecundity & Smurf Plot"),
              bslib::card_body(
                preview_output("dr_dev_preview"),
                export_ui("dr_dev_plot", w = 6.5, h = 4.2, pin_id = "dr_pin_dev"),
                module_style_ui("drv_", palette = "Colour-blind safe (Okabe-Ito)", base_size = 13, bars = FALSE, sig = FALSE, order = FALSE, x_limits = TRUE),
                shiny::uiOutput("dr_refs_dev")
              )
            )
          )
        ),

        # 5. Fly Crosses & Main-Graph Templates -------------------------------
        bslib::nav_panel("Fly Crosses & Templates", value = "cross",
          bslib::layout_column_wrap(width = 1 / 2, fill = FALSE,
            bslib::card(
              bslib::card_header("Genetics Cross Ratios & Linkage Mapping"),
              bslib::card_body(
                shiny::radioButtons("dr_cross_mode", "Genetics analysis",
                  c("Balancer / Mendelian segregation & Relative Viability (%)" = "viability",
                    "3-point testcross mapping (Sturtevant / Haldane / Kosambi cM)" = "recomb"),
                  inline = FALSE),
                rhandsontable::rHandsontableOutput("dr_cross_hot"),
                shiny::uiOutput("dr_cross_tbl"),
                shiny::div(class = "mt-2",
                  shiny::downloadButton("dr_cross_xlsx", "Export Excel + citations", class = "btn-sm btn-outline-primary"))
              )
            ),
            bslib::card(
              bslib::card_header("Cross Segregation / Linkage Map Plot"),
              bslib::card_body(
                preview_output("dr_cross_preview"),
                export_ui("dr_cross_plot", w = 6.5, h = 4.0, pin_id = "dr_pin_cross"),
                module_style_ui("drc_", palette = "Colour-blind safe (Okabe-Ito)", base_size = 13, bars = FALSE, sig = FALSE, order = FALSE, x_limits = TRUE),
                shiny::uiOutput("dr_refs_cross")
              )
            )
          ),
          shiny::hr(class = "my-3"),
          shiny::h6(class = "fw-bold mb-1", "One-Click Drosophila Presets -> 4 Graph Editor"),
          shiny::p(class = "small text-muted mb-2", "Open pre-configured fly designs directly in Plotwise's main Graph Editor (SuperPlots, 4PL PER curves, longitudinal trajectories and paired lines)."),
          shiny::div(class = "pw-mod-grid",
            dr_tpl_card("dr_tpl_nested", "layer-group", "Vial-Nested SuperPlot",
              "Wing/larval measurements colour-coded by replicate vial so flies sharing a vial are never pseudoreplicated (Lord 2020; Lazic 2010)."),
            dr_tpl_card("dr_tpl_per", "droplet", "PER Taste Dose-Response (EC50)",
              "Proboscis Extension Reflex (%) across log sucrose molarities fitted via 4-parameter logistic curve (Shiraiwa & Carlson 2007)."),
            dr_tpl_card("dr_tpl_long", "chart-line", "Longitudinal Climbing (Proportional Days)",
              "Repeated-vial trajectories (Subject column) across Day 5, Day 15, Day 30 and Day 45 with proportional numeric time X spacing."),
            dr_tpl_card("dr_tpl_paired", "arrows-left-right", "Paired Pre vs Post + Mean Trendline",
              "Paired fly-cohort response linking individual cohorts with group mean +/- SD summary overlay.")
          )
        )
      )
    )
  )
}

drosophila_server <- function(input, output, session, ctx) {
  shiny::observeEvent(input$start_drosophila, bslib::nav_select("nav", "drosophila"))

  rv_dr <- shiny::reactiveValues(
    lifespan    = drosophila_example("lifespan"),
    dam         = drosophila_example("dam_ld_dd"),
    climbing    = drosophila_example("climbing"),
    cafe        = drosophila_example("cafe"),
    tmaze       = drosophila_example("tmaze"),
    courtship   = drosophila_example("courtship"),
    ccrt        = drosophila_example("ccrt"),
    development = drosophila_example("development"),
    fecundity   = drosophila_example("fecundity"),
    smurf       = drosophila_example("smurf"),
    viability   = drosophila_example("cross_viability"),
    recomb      = drosophila_example("cross_recomb")
  )

  # Dynamic citation box renderer
  droso_cite_box <- function(r) {
    if (is.null(r) || !is.null(r$.err) || !length(r$refs)) return(NULL)
    shiny::tags$details(class = "mt-2 pt-2 border-top", open = NA,
      shiny::tags$summary(class = "small fw-bold text-primary", shiny::icon("book"), " Methods & what to cite (original sources)"),
      if (!is.null(r$methods_text) && nzchar(r$methods_text)) shiny::p(class = "small text-muted mt-1 mb-2", r$methods_text),
      ref_list(r$refs)
    )
  }

  droso_xlsx_sheets <- function(sheets, r) {
    c(sheets, list(
      Methods    = data.frame(Methods = r$methods_text %||% "", stringsAsFactors = FALSE),
      References = data.frame(Reference = cite(r$refs %||% character()), stringsAsFactors = FALSE)
    ))
  }

  droso_to_graph_spec <- function(sp, extra) {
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

  launch_dr_tpl <- function(tbl, st) {
    ctx$load_table(tbl, popup = FALSE, goal = NULL, graph = st$graph_type)
    if (!is.null(ctx$apply_spec)) ctx$apply_spec(st)
    bslib::nav_select("nav", "graph")
  }

  # Independent style pickers per tab (zero cross-tab bleed)
  drl_items <- shiny::reactive({
    r <- tryCatch(life_res(), error = function(e) NULL)
    if (!is.null(r) && is.null(r$.err)) levels(r$indiv$group) else "Cohort"
  })
  drd_items <- shiny::reactive({
    r <- tryCatch(dam_res(), error = function(e) NULL)
    if (!is.null(r) && is.null(r$.err)) r$groups else c("Control", "Clock_Mutant")
  })
  drb_items <- shiny::reactive({
    r <- tryCatch(beh_res(), error = function(e) NULL)
    mode <- input$dr_beh_mode %||% "climbing"
    if (!is.null(r) && is.null(r$.err)) {
      if (mode == "courtship") return(levels(r$data$Series))
      return(levels(r$data$Group))
    }
    "Group"
  })
  drv_items <- shiny::reactive({
    r <- tryCatch(dev_res(), error = function(e) NULL)
    if (!is.null(r) && is.null(r$.err)) levels(r$data$Group) else "Group"
  })
  drc_items <- shiny::reactive({
    if (identical(input$dr_cross_mode %||% "viability", "recomb")) c("Observed", "Fitted")
    else c("Observed", "Expected")
  })

  get_drl_spec <- module_style_server(input, output, "drl_", drl_items, palette = "Colour-blind safe (Okabe-Ito)")
  get_drd_spec <- module_style_server(input, output, "drd_", drd_items, palette = "Colour-blind safe (Okabe-Ito)")
  get_drb_spec <- module_style_server(input, output, "drb_", drb_items, palette = "Colour-blind safe (Okabe-Ito)")
  get_drv_spec <- module_style_server(input, output, "drv_", drv_items, palette = "Colour-blind safe (Okabe-Ito)")
  get_drc_spec <- module_style_server(input, output, "drc_", drc_items, palette = "Colour-blind safe (Okabe-Ito)")

  # Load example router
  shiny::observeEvent(input$dr_load_ex, {
    id <- input$dr_example %||% "lifespan"
    d <- drosophila_example(id)
    if (id %in% c("lifespan", "starvation")) {
      rv_dr$lifespan <- d; bslib::nav_select("dr_tabs", "lifespan")
    } else if (id == "dam_ld_dd") {
      rv_dr$dam <- d; bslib::nav_select("dr_tabs", "dam")
    } else if (id %in% c("climbing", "cafe", "tmaze", "courtship", "ccrt")) {
      rv_dr[[id]] <- d
      shiny::updateRadioButtons(session, "dr_beh_mode", selected = id)
      bslib::nav_select("dr_tabs", "behavior")
    } else if (id %in% c("development", "fecundity", "smurf")) {
      rv_dr[[id]] <- d
      shiny::updateRadioButtons(session, "dr_dev_mode", selected = id)
      bslib::nav_select("dr_tabs", "dev")
    } else if (id %in% c("cross_viability", "cross_recomb")) {
      m <- if (id == "cross_viability") "viability" else "recomb"
      rv_dr[[m]] <- d
      shiny::updateRadioButtons(session, "dr_cross_mode", selected = m)
      bslib::nav_select("dr_tabs", "cross")
    }
    shiny::showNotification(sprintf("Loaded example: %s", names(DROSO_EXAMPLES)[match(id, DROSO_EXAMPLES)] %||% id), duration = 2.5)
  })

  # Reset blank template for active tab
  shiny::observeEvent(input$dr_blank_tbl, {
    tab <- input$dr_tabs %||% "lifespan"
    if (tab == "lifespan") {
      rv_dr$lifespan <- data.frame(Day = seq(5, 40, by = 5), Group = rep("Control", 8), Vial = rep("V1", 8),
                                   Dead = rep(0L, 8), Censored = rep(0L, 8), stringsAsFactors = FALSE)
    } else if (tab == "dam") {
      rv_dr$dam <- data.frame(Day = 1L, ZT_h = seq(0, 23.5, by = 0.5), Phase = "LD",
                              Light = ifelse(seq(0, 23.5, by = 0.5) < 12, 1L, 0L),
                              Fly_ID = "Fly_1", Group = "Control", Counts = rep(0L, 48), Sleep_min = rep(NA_real_, 48),
                              stringsAsFactors = FALSE)
    } else if (tab == "behavior") {
      m <- input$dr_beh_mode %||% "climbing"
      rv_dr[[m]] <- switch(m,
        climbing  = data.frame(Age_Days = rep(c(5, 15, 30), 2), Group = rep(c("Control", "Mutant"), each = 3), Vial = "V1", Passed = NA_integer_, Total = 25L, Mean_Height_cm = NA_real_, stringsAsFactors = FALSE),
        cafe      = data.frame(Day = c(1, 1, 1), Group = c("Evap_Blank", "Control", "Treatment"), Vial = c("B1", "C1", "T1"), Flies = c(0L, 10L, 10L), Displacement_mm = NA_real_, stringsAsFactors = FALSE),
        tmaze     = data.frame(Replicate = 1:4, Group = rep(c("Control", "Mutant"), each = 2), OdorA_N = NA_integer_, OdorB_N = NA_integer_, stringsAsFactors = FALSE),
        courtship = data.frame(Fly_ID = paste0("F", 1:4), Group = "Control", Training = rep(c("Naive", "Trained"), each = 2), Obs_Window_s = 600, Courtship_Time_s = NA_real_, stringsAsFactors = FALSE),
        ccrt      = data.frame(Group = rep(c("Control", "Mutant"), each = 3), Vial = "V1", Recovery_Min = NA_real_, Recovered = 1L, stringsAsFactors = FALSE)
      )
    } else if (tab == "dev") {
      m <- input$dr_dev_mode %||% "development"
      rv_dr[[m]] <- switch(m,
        development = data.frame(Hours_AEL = seq(108, 228, by = 24), Group = "Control", Vial = "V1", Initial_Eggs = 50L, Pupariated = 0L, Eclosed_Male = 0L, Eclosed_Female = 0L, stringsAsFactors = FALSE),
        fecundity   = data.frame(Day = c(1, 3, 5, 7), Group = "Control", Vial = "V1", Live_Females = 5L, Eggs = NA_integer_, Hatched = NA_integer_, stringsAsFactors = FALSE),
        smurf       = data.frame(Age_Days = c(10, 20, 30, 40), Group = "Control", Vial = "V1", Smurf_N = NA_integer_, Total_Alive = 25L, stringsAsFactors = FALSE)
      )
    } else if (tab == "cross") {
      m <- input$dr_cross_mode %||% "viability"
      rv_dr[[m]] <- if (m == "recomb") {
        data.frame(Phenotype = paste("Class", 1:8), Allele_Pattern = c("+ + +", "a b c", "a + +", "+ b c", "+ + c", "a b +", "+ b +", "a + c"), Count = rep(0L, 8), stringsAsFactors = FALSE)
      } else {
        data.frame(Class = c("Balancer_Control", "Mutant_Test"), Observed = c(NA_integer_, NA_integer_), Expected_Ratio = c(2, 1), Role = c("Control", "Test"), stringsAsFactors = FALSE)
      }
    }
  })

  # Import CSV / Excel / raw TriKinetics DAM .txt
  shiny::observeEvent(input$dr_import, {
    f <- input$dr_import; shiny::req(f)
    tab <- input$dr_tabs %||% "lifespan"
    df <- NULL
    if (tab == "dam" && grepl("\\.txt$", tolower(f$name))) {
      df <- tryCatch(parse_dam_monitor_file(f$datapath), error = function(e) NULL)
    }
    if (is.null(df)) {
      df <- tryCatch(read_any(f$datapath, f$name), error = function(e) {
        shiny::showNotification(paste("Import failed:", conditionMessage(e)), type = "error", duration = 6); NULL
      })
    }
    shiny::req(is.data.frame(df), nrow(df) > 0)
    if (tab == "lifespan") rv_dr$lifespan <- df
    else if (tab == "dam") rv_dr$dam <- df
    else if (tab == "behavior") rv_dr[[input$dr_beh_mode %||% "climbing"]] <- df
    else if (tab == "dev") rv_dr[[input$dr_dev_mode %||% "development"]] <- df
    else rv_dr[[input$dr_cross_mode %||% "viability"]] <- df
    shiny::showNotification(sprintf("Imported %s (%d rows).", f$name, nrow(df)), duration = 3)
  })

  # 1. Lifespan & Stress Survival ----------------------------------------------
  output$dr_life_hot <- rhandsontable::renderRHandsontable(mod_grid(rv_dr$lifespan, height = 250))
  shiny::observeEvent(input$dr_life_hot, {
    d <- tryCatch(rhandsontable::hot_to_r(input$dr_life_hot), error = function(e) NULL)
    if (is.data.frame(d)) rv_dr$lifespan <- d
  })
  life_res <- shiny::reactive({
    tryCatch(
      run_droso_lifespan(rv_dr$lifespan,
        weight = input$dr_life_weight %||% "logrank",
        max_pct = (input$dr_life_pct %||% 90) / 100),
      error = function(e) list(.err = conditionMessage(e))
    )
  })
  life_plot_obj <- shiny::reactive({
    r <- life_res()
    if (!is.null(r$.err)) return(ggplot2::ggplot() + ggplot2::annotate("text", 0, 0, label = r$.err) + ggplot2::theme_void())
    tryCatch(
      plot_droso_lifespan(r, view = input$dr_life_view %||% "km", spec = get_drl_spec(),
        show_ci = isTRUE(input$dr_life_ci), show_censor = isTRUE(input$dr_life_censor)),
      error = function(e) ggplot2::ggplot() + ggplot2::annotate("text", 0, 0, label = conditionMessage(e)) + ggplot2::theme_void()
    )
  })
  output$dr_life_preview <- preview_image(life_plot_obj, input, session, "dr_life_plot")
  output$dr_life_plot_dl <- export_handler(input, "dr_life_plot", life_plot_obj, "drosophila_lifespan")
  shiny::observeEvent(input$dr_pin_life, ctx$pin_plot("Drosophila lifespan", life_plot_obj(), list(source = "drosophila")))
  shiny::observeEvent(input$dr_open_life, {
    r <- life_res()
    if (!is.null(r$.err)) { shiny::showNotification(r$.err, type = "warning"); return() }
    df_s <- data.frame(Time = r$indiv$time, Event = r$indiv$event, Group = as.character(r$indiv$group), stringsAsFactors = FALSE)
    launch_dr_tpl(list(type = "survival", paired = FALSE, data = df_s),
      droso_to_graph_spec(get_drl_spec(), list(graph_type = "km", km_ci = isTRUE(input$dr_life_ci), km_censor = isTRUE(input$dr_life_censor))))
  })
  output$dr_life_tbl <- shiny::renderUI({
    r <- life_res()
    if (!is.null(r$.err)) return(shiny::div(class = "alert alert-warning mt-2 mb-0 small", r$.err))
    shiny::tagList(
      if (!is.null(r$omnibus)) shiny::p(class = "small text-muted mt-2 mb-1",
        sprintf("%s | chi^2 = %.2f (df = %d) | p = %s", r$omnibus$Test, r$omnibus$Chi_sq, r$omnibus$df, format.pval(r$omnibus$p_value, digits = 3))),
      shiny::HTML(knitr_table(mod_fmt(r$summary, list(Median = 1, Q10 = 1, Q25 = 1, Q75 = 1, Q_Max = 1, Mean_RMST = 2, SE_RMST = 2)))),
      if (!is.null(r$max_lifespan)) shiny::tagList(
        shiny::strong(class = "small d-block mt-2 mb-1", sprintf("Wang-Allison / Boschloo Max Lifespan (%.0f%% quantile)", r$max_pct * 100)),
        shiny::HTML(knitr_table(mod_fmt(r$max_lifespan, list(Cutoff_Time = 1, Pct_Above_1 = 1, Pct_Above_2 = 1, Boschloo_p = 4, Fisher_p = 4, p_adj_Holm = 4))))
      ),
      if (!is.null(r$gompertz) && nrow(r$gompertz)) shiny::tagList(
        shiny::strong(class = "small d-block mt-2 mb-1", "Gompertz Mortality Model (a = IMR, b = aging slope, MRDT = doubling time)"),
        shiny::HTML(knitr_table(mod_fmt(r$gompertz, list(a_IMR = 5, ln_a = 3, b_Slope = 4, SE_b = 4, MRDT = 2, logLik = 1))))
      ),
      if (!is.null(r$vial_check) && nrow(r$vial_check)) shiny::tagList(
        shiny::strong(class = "small d-block mt-2 mb-1", "Within-group vial heterogeneity check"),
        shiny::HTML(knitr_table(mod_fmt(r$vial_check, list(Vial_Chi_sq = 2, p_value = 3))))
      )
    )
  })
  output$dr_refs_lifespan <- shiny::renderUI(droso_cite_box(life_res()))
  output$dr_life_xlsx <- shiny::downloadHandler(
    filename = function() "drosophila_lifespan_results.xlsx",
    content = function(file) {
      r <- life_res(); if (!is.null(r$.err)) stop(r$.err)
      sh <- list(Summary = r$summary, Survival_Test = r$omnibus, Pairwise = r$pairwise,
                 Wang_Allison_Max = r$max_lifespan, Gompertz = r$gompertz, Vial_Check = r$vial_check)
      sh <- Filter(Negate(is.null), sh)
      writexl::write_xlsx(droso_xlsx_sheets(sh, r), file)
    }
  )

  # 2. Sleep & Circadian (TriKinetics DAM) -------------------------------------
  output$dr_dam_hot <- rhandsontable::renderRHandsontable(mod_grid(utils::head(rv_dr$dam, 200L), height = 220))
  shiny::observeEvent(input$dr_dam_hot, {
    d <- tryCatch(rhandsontable::hot_to_r(input$dr_dam_hot), error = function(e) NULL)
    if (is.data.frame(d) && nrow(d) == min(200L, nrow(rv_dr$dam))) {
      rv_dr$dam[seq_len(nrow(d)), ] <- d
    } else if (is.data.frame(d) && nrow(rv_dr$dam) <= 200L) {
      rv_dr$dam <- d
    }
  })
  dam_res <- shiny::reactive({
    tryCatch(
      run_droso_dam(rv_dr$dam, period_method = input$dr_dam_period %||% "chisq",
        p_min = input$dr_dam_pmin %||% 16, p_max = input$dr_dam_pmax %||% 32),
      error = function(e) list(.err = conditionMessage(e))
    )
  })
  dam_plot_obj <- shiny::reactive({
    r <- dam_res()
    if (!is.null(r$.err)) return(ggplot2::ggplot() + ggplot2::annotate("text", 0, 0, label = r$.err) + ggplot2::theme_void())
    tryCatch(plot_droso_dam(r, view = input$dr_dam_view %||% "sleep_profile", spec = get_drd_spec()),
      error = function(e) ggplot2::ggplot() + ggplot2::annotate("text", 0, 0, label = conditionMessage(e)) + ggplot2::theme_void())
  })
  output$dr_dam_preview <- preview_image(dam_plot_obj, input, session, "dr_dam_plot")
  output$dr_dam_plot_dl <- export_handler(input, "dr_dam_plot", dam_plot_obj, "drosophila_circadian_dam")
  shiny::observeEvent(input$dr_pin_dam, ctx$pin_plot("Drosophila sleep & circadian", dam_plot_obj(), list(source = "drosophila")))
  output$dr_dam_tbl <- shiny::renderUI({
    r <- dam_res()
    if (!is.null(r$.err)) return(shiny::div(class = "alert alert-warning mt-2 mb-0 small", r$.err))
    shiny::tagList(
      if (!is.null(r$sleep_note)) shiny::div(class = "alert alert-warning small py-2 px-3 mt-2 mb-1", r$sleep_note),
      shiny::strong(class = "small d-block mt-2 mb-1", sprintf("Genotype Sleep & Circadian Summary (%s)",
        switch(r$sleep_rule %||% "5min", imported = "sleep minutes from your data", coarse = sprintf("approximate: empty %g-min bins", r$bin_min), "5-min immobility definition"))),
      shiny::HTML(knitr_table(mod_fmt(r$summary, list(Total_Sleep_mean = 1, Total_Sleep_SD = 1, Day_Sleep_mean = 1, Night_Sleep_mean = 1, Sleep_Bouts_mean = 1, Bout_Len_mean = 1, Pct_Rhythmic = 1, Tau_h_mean = 2, Tau_h_SD = 2)))),
      if (!is.null(r$tests) && nrow(r$tests)) shiny::tagList(
        shiny::strong(class = "small d-block mt-2 mb-1", "Between-group statistical tests"),
        shiny::HTML(knitr_table(mod_fmt(r$tests, list(Statistic = 2, p_value = 4, Nonparam_p = 4))))
      )
    )
  })
  output$dr_refs_dam <- shiny::renderUI(droso_cite_box(dam_res()))
  output$dr_dam_xlsx <- shiny::downloadHandler(
    filename = function() "drosophila_dam_sleep_circadian.xlsx",
    content = function(file) {
      r <- dam_res(); if (!is.null(r$.err)) stop(r$.err)
      sh <- Filter(Negate(is.null), list(Group_Summary = r$summary, Group_Tests = r$tests, Per_Fly_Metrics = r$fly_metrics))
      writexl::write_xlsx(droso_xlsx_sheets(sh, r), file)
    }
  )

  # 3. Locomotion, Feeding & Behavior -----------------------------------------
  beh_data <- shiny::reactive(rv_dr[[input$dr_beh_mode %||% "climbing"]])
  output$dr_beh_hot <- rhandsontable::renderRHandsontable(mod_grid(beh_data(), height = 240))
  shiny::observeEvent(input$dr_beh_hot, {
    d <- tryCatch(rhandsontable::hot_to_r(input$dr_beh_hot), error = function(e) NULL)
    if (is.data.frame(d)) rv_dr[[input$dr_beh_mode %||% "climbing"]] <- d
  })
  beh_res <- shiny::reactive({
    m <- input$dr_beh_mode %||% "climbing"
    tryCatch(
      switch(m,
        climbing  = run_droso_climbing(rv_dr$climbing, metric = input$dr_climb_metric %||% "pct_passed"),
        cafe      = run_droso_cafe(rv_dr$cafe, ul_per_mm = input$dr_cafe_ul_mm %||% (5 / 32)),
        tmaze     = run_droso_tmaze(rv_dr$tmaze),
        courtship = run_droso_courtship(rv_dr$courtship),
        ccrt      = run_droso_ccrt(rv_dr$ccrt)
      ),
      error = function(e) list(.err = conditionMessage(e))
    )
  })
  beh_plot_obj <- shiny::reactive({
    r <- beh_res()
    if (!is.null(r$.err)) return(ggplot2::ggplot() + ggplot2::annotate("text", 0, 0, label = r$.err) + ggplot2::theme_void())
    m <- input$dr_beh_mode %||% "climbing"
    tryCatch(
      switch(m,
        climbing  = plot_droso_climbing(r, spec = get_drb_spec()),
        cafe      = plot_droso_cafe(r, view = input$dr_cafe_view %||% "daily", spec = get_drb_spec()),
        tmaze     = plot_droso_tmaze(r, spec = get_drb_spec()),
        courtship = plot_droso_courtship(r, view = input$dr_court_view %||% "ci", spec = get_drb_spec()),
        ccrt      = plot_droso_ccrt(r, spec = get_drb_spec())
      ),
      error = function(e) ggplot2::ggplot() + ggplot2::annotate("text", 0, 0, label = conditionMessage(e)) + ggplot2::theme_void()
    )
  })
  output$dr_beh_preview <- preview_image(beh_plot_obj, input, session, "dr_beh_plot")
  output$dr_beh_plot_dl <- export_handler(input, "dr_beh_plot", beh_plot_obj, "drosophila_behavior")
  shiny::observeEvent(input$dr_pin_beh, ctx$pin_plot("Drosophila behavior assay", beh_plot_obj(), list(source = "drosophila")))
  shiny::observeEvent(input$dr_open_beh, {
    r <- beh_res(); if (!is.null(r$.err)) { shiny::showNotification(r$.err, type = "warning"); return() }
    m <- input$dr_beh_mode %||% "climbing"; sp <- get_drb_spec()
    if (m == "ccrt") {
      df_s <- data.frame(Time = r$data$time, Event = r$data$event, Group = as.character(r$data$Group), stringsAsFactors = FALSE)
      launch_dr_tpl(list(type = "survival", paired = FALSE, data = df_s), droso_to_graph_spec(sp, list(graph_type = "cum_incidence")))
    } else if (m == "tmaze") {
      cols_w <- split(r$data$PI, r$data$Group)
      mx <- max(lengths(cols_w))
      wide <- as.data.frame(lapply(cols_w, function(x) c(x, rep(NA_real_, mx - length(x)))), check.names = FALSE)
      launch_dr_tpl(list(type = "column", paired = FALSE, data = wide), droso_to_graph_spec(sp, list(graph_type = "dot", hline_y = 0)))
    } else if (m == "climbing") {
      df_g <- data.frame(Age = paste("Day", r$vial_data$Age_Days), Group = as.character(r$vial_data$Group), Value = r$vial_data$Value, Subject = r$vial_data$Vial, stringsAsFactors = FALSE)
      launch_dr_tpl(list(type = "grouped", paired = FALSE, data = df_g), droso_to_graph_spec(sp, list(graph_type = "rm_spaghetti", rm_numeric_x = TRUE)))
    } else {
      shiny::showNotification("Opened raw summary data in Plotwise Data tab.", duration = 2.5)
      ctx$load_table(list(type = "dataset", paired = FALSE, data = r$summary), popup = FALSE, goal = NULL)
      bslib::nav_select("nav", "data")
    }
  })
  output$dr_beh_tbl <- shiny::renderUI({
    r <- beh_res()
    if (!is.null(r$.err)) return(shiny::div(class = "alert alert-warning mt-2 mb-0 small", r$.err))
    m <- input$dr_beh_mode %||% "climbing"
    shiny::tagList(
      shiny::strong(class = "small d-block mt-2 mb-1", "Summary metrics"),
      shiny::HTML(knitr_table(mod_fmt(r$summary, list(Mean = 2, SD = 2, SEM = 2, Daily_uL_Fly_Mean = 3, Cumulative_uL_Fly_Mean = 2, Pref_Index_Mean = 3, Mean_PI = 3, CI_lo = 3, CI_hi = 3, p_vs_0_t = 4, p_adj_Holm = 4, Mean_CI = 3, SD_CI = 3, Pct_Recovered = 1, Median_Recovery_Min = 1)))),
      if (m == "climbing" && !is.null(r$a50) && nrow(r$a50)) shiny::tagList(
        shiny::strong(class = "small d-block mt-2 mb-1", "Locomotor decline A50 estimates"),
        shiny::HTML(knitr_table(mod_fmt(r$a50, list(Peak_Perf = 1, A50_Days = 1, Decline_Slope = 4))))
      ),
      if (m == "courtship" && !is.null(r$learning) && nrow(r$learning)) shiny::tagList(
        shiny::strong(class = "small d-block mt-2 mb-1", "Courtship Learning / Suppression Index (LI) with bootstrap 95% CI"),
        shiny::HTML(knitr_table(mod_fmt(r$learning, list(Naive_CI = 3, Trained_CI = 3, Learning_Index = 3, LI_Boot_95lo = 3, LI_Boot_95hi = 3, Mann_Whitney_p = 4))))
      ),
      if (!is.null(r$tests) && nrow(r$tests)) shiny::tagList(
        shiny::strong(class = "small d-block mt-2 mb-1", "Statistical tests"),
        shiny::HTML(knitr_table(mod_fmt(r$tests, list(F_val = 2, Statistic = 2, Chi_sq = 2, p_value = 4, Nonparam_p = 4))))
      )
    )
  })
  output$dr_refs_behavior <- shiny::renderUI(droso_cite_box(beh_res()))
  output$dr_beh_xlsx <- shiny::downloadHandler(
    filename = function() sprintf("drosophila_%s.xlsx", input$dr_beh_mode %||% "behavior"),
    content = function(file) {
      r <- beh_res(); if (!is.null(r$.err)) stop(r$.err)
      sh <- Filter(Negate(is.null), list(Summary = r$summary, A50 = r$a50, Learning_Index = r$learning,
                                          Vial_Summary = r$vial_summary, Tests = r$tests, Pairwise = r$pairwise))
      writexl::write_xlsx(droso_xlsx_sheets(sh, r), file)
    }
  )

  # 4. Development, Fecundity & Smurf -----------------------------------------
  dev_data <- shiny::reactive(rv_dr[[input$dr_dev_mode %||% "development"]])
  output$dr_dev_hot <- rhandsontable::renderRHandsontable(mod_grid(dev_data(), height = 240))
  shiny::observeEvent(input$dr_dev_hot, {
    d <- tryCatch(rhandsontable::hot_to_r(input$dr_dev_hot), error = function(e) NULL)
    if (is.data.frame(d)) rv_dr[[input$dr_dev_mode %||% "development"]] <- d
  })
  dev_res <- shiny::reactive({
    m <- input$dr_dev_mode %||% "development"
    tryCatch(
      switch(m,
        development = run_droso_dev(rv_dr$development),
        fecundity   = run_droso_fecundity(rv_dr$fecundity),
        smurf       = run_droso_smurf(rv_dr$smurf)
      ),
      error = function(e) list(.err = conditionMessage(e))
    )
  })
  dev_plot_obj <- shiny::reactive({
    r <- dev_res()
    if (!is.null(r$.err)) return(ggplot2::ggplot() + ggplot2::annotate("text", 0, 0, label = r$.err) + ggplot2::theme_void())
    m <- input$dr_dev_mode %||% "development"
    tryCatch(
      switch(m,
        development = plot_droso_dev(r, view = input$dr_dev_view %||% "timing", spec = get_drv_spec()),
        fecundity   = plot_droso_fecundity(r, view = input$dr_fec_view %||% "daily", spec = get_drv_spec()),
        smurf       = plot_droso_smurf(r, spec = get_drv_spec())
      ),
      error = function(e) ggplot2::ggplot() + ggplot2::annotate("text", 0, 0, label = conditionMessage(e)) + ggplot2::theme_void()
    )
  })
  output$dr_dev_preview <- preview_image(dev_plot_obj, input, session, "dr_dev_plot")
  output$dr_dev_plot_dl <- export_handler(input, "dr_dev_plot", dev_plot_obj, "drosophila_development")
  shiny::observeEvent(input$dr_pin_dev, ctx$pin_plot("Drosophila dev/fecundity/Smurf", dev_plot_obj(), list(source = "drosophila")))
  output$dr_dev_tbl <- shiny::renderUI({
    r <- dev_res()
    if (!is.null(r$.err)) return(shiny::div(class = "alert alert-warning mt-2 mb-0 small", r$.err))
    shiny::tagList(
      shiny::strong(class = "small d-block mt-2 mb-1", "Summary"),
      shiny::HTML(knitr_table(mod_fmt(r$summary, list(T50_Pup_Mean_h = 1, T50_Ecl_Mean_h = 1, T50_Ecl_SD = 2, Egg_Pupa_pct = 1, Egg_Adult_pct = 1, Sex_Ratio_PctM = 1, Sex_Ratio_Binom_p = 4, Cumulative_AUC_Mean = 1, AUC_SD = 1, Daily_Mean = 2, Hatchability_pct = 1, S50_Days = 1, Logistic_Slope = 4, Max_Pct_Smurf = 1)))),
      if (!is.null(r$tests) && nrow(r$tests)) shiny::tagList(
        shiny::strong(class = "small d-block mt-2 mb-1", "Statistical tests"),
        shiny::HTML(knitr_table(mod_fmt(r$tests, list(Statistic = 2, Deviance = 2, p_value = 4, Nonparam_p = 4))))
      )
    )
  })
  output$dr_refs_dev <- shiny::renderUI(droso_cite_box(dev_res()))
  output$dr_dev_xlsx <- shiny::downloadHandler(
    filename = function() sprintf("drosophila_%s.xlsx", input$dr_dev_mode %||% "dev"),
    content = function(file) {
      r <- dev_res(); if (!is.null(r$.err)) stop(r$.err)
      sh <- Filter(Negate(is.null), list(Summary = r$summary, Vial_Summary = r$vial_summary, Age_Summary = r$age_summary, Tests = r$tests))
      writexl::write_xlsx(droso_xlsx_sheets(sh, r), file)
    }
  )

  # 5. Fly Crosses & Main-Graph Templates --------------------------------------
  cross_data <- shiny::reactive(rv_dr[[input$dr_cross_mode %||% "viability"]])
  output$dr_cross_hot <- rhandsontable::renderRHandsontable(mod_grid(cross_data(), height = 220))
  shiny::observeEvent(input$dr_cross_hot, {
    d <- tryCatch(rhandsontable::hot_to_r(input$dr_cross_hot), error = function(e) NULL)
    if (is.data.frame(d)) rv_dr[[input$dr_cross_mode %||% "viability"]] <- d
  })
  cross_res <- shiny::reactive({
    m <- input$dr_cross_mode %||% "viability"
    tryCatch(
      if (m == "recomb") run_droso_recomb(rv_dr$recomb) else run_droso_viability(rv_dr$viability),
      error = function(e) list(.err = conditionMessage(e))
    )
  })
  cross_plot_obj <- shiny::reactive({
    r <- cross_res()
    if (!is.null(r$.err)) return(ggplot2::ggplot() + ggplot2::annotate("text", 0, 0, label = r$.err) + ggplot2::theme_void())
    tryCatch(
      if (identical(input$dr_cross_mode %||% "viability", "recomb")) plot_droso_recomb(r, spec = get_drc_spec())
      else plot_droso_viability(r, spec = get_drc_spec()),
      error = function(e) ggplot2::ggplot() + ggplot2::annotate("text", 0, 0, label = conditionMessage(e)) + ggplot2::theme_void()
    )
  })
  output$dr_cross_preview <- preview_image(cross_plot_obj, input, session, "dr_cross_plot")
  output$dr_cross_plot_dl <- export_handler(input, "dr_cross_plot", cross_plot_obj, "drosophila_genetics")
  shiny::observeEvent(input$dr_pin_cross, ctx$pin_plot("Drosophila genetics cross", cross_plot_obj(), list(source = "drosophila")))
  output$dr_cross_tbl <- shiny::renderUI({
    r <- cross_res()
    if (!is.null(r$.err)) return(shiny::div(class = "alert alert-warning mt-2 mb-0 small", r$.err))
    shiny::tagList(
      shiny::strong(class = "small d-block mt-2 mb-1", "Genetics Summary"),
      shiny::HTML(knitr_table(mod_fmt(r$summary, list(Expected_Count = 1, Rel_Viability_pct = 1, CI_95_lo = 1, CI_95_hi = 1, Expected_DCO = 2, CoC = 3, Interference = 3)))),
      if (!is.null(r$intervals)) shiny::tagList(
        shiny::strong(class = "small d-block mt-2 mb-1", "3-Point Map Distances (Sturtevant, Haldane & Kosambi cM)"),
        shiny::HTML(knitr_table(mod_fmt(r$intervals, list(Recomb_Fraction = 4, Sturtevant_cM = 2, Haldane_cM = 2, Kosambi_cM = 2))))
      ),
      if (!is.null(r$tests)) shiny::tagList(
        shiny::strong(class = "small d-block mt-2 mb-1", "Goodness-of-fit test"),
        shiny::HTML(knitr_table(mod_fmt(r$tests, list(Chi_sq = 3, p_value = 4))))
      )
    )
  })
  output$dr_refs_cross <- shiny::renderUI(droso_cite_box(cross_res()))
  output$dr_cross_xlsx <- shiny::downloadHandler(
    filename = function() sprintf("drosophila_%s.xlsx", input$dr_cross_mode %||% "cross"),
    content = function(file) {
      r <- cross_res(); if (!is.null(r$.err)) stop(r$.err)
      sh <- Filter(Negate(is.null), list(Summary = r$summary, Map_Intervals = r$intervals, Goodness_of_Fit = r$tests))
      writexl::write_xlsx(droso_xlsx_sheets(sh, r), file)
    }
  )

  # One-click templates -> Main Graph Editor
  shiny::observeEvent(input$dr_tpl_nested, {
    df_n <- data.frame(
      Group = rep(c("Control", "Mutant", "Rescue"), each = 15),
      Vial  = rep(paste0("V", 1:3), each = 5, times = 3),
      Value = c(
        2.12,2.15,2.10,2.14,2.18, 2.09,2.13,2.11,2.08,2.12, 2.16,2.14,2.12,2.15,2.11,
        1.88,1.91,1.85,1.87,1.90, 1.84,1.86,1.89,1.85,1.87, 1.92,1.90,1.88,1.91,1.86,
        2.08,2.10,2.07,2.11,2.09, 2.05,2.08,2.06,2.07,2.09, 2.11,2.12,2.09,2.10,2.13
      ),
      stringsAsFactors = FALSE
    )
    launch_dr_tpl(list(type = "nested", paired = FALSE, data = df_n,
                       design = list(value = "subsample", unit_name = "vial", sub_name = "fly", declared = TRUE)),
                  list(graph_type = "superplot", sp_colour = "unit", title = "Drosophila Wing Length (Nested by Replicate Vial)"))
  })

  shiny::observeEvent(input$dr_tpl_per, {
    df_p <- data.frame(
      Sucrose_mM = c(0.1, 1, 10, 50, 100, 500, 1000),
      Control_PER_pct = c(4, 9, 26, 58, 79, 94, 97),
      Taste_Mutant_PER_pct = c(2, 4, 8, 22, 46, 78, 89),
      stringsAsFactors = FALSE
    )
    launch_dr_tpl(list(type = "xy", paired = FALSE, data = df_p),
                  list(graph_type = "dose_curve", palette = "Colour-blind safe (Okabe-Ito)", title = "Proboscis Extension Reflex (PER) Sucrose Sensitivity"))
  })

  shiny::observeEvent(input$dr_tpl_long, {
    df_l <- data.frame(
      Age = rep(c("Day 5", "Day 15", "Day 30", "Day 45"), each = 6),
      Group = rep(c("Control", "Mutant"), each = 3, times = 4),
      Value = c(94,96,92, 88,85,90,  89,91,87, 62,58,66,  74,78,72, 31,28,35,  52,55,48, 12,15,9),
      Subject = rep(paste0("Vial_", 1:6), times = 4),
      stringsAsFactors = FALSE
    )
    launch_dr_tpl(list(type = "grouped", paired = FALSE, data = df_l),
                  list(graph_type = "rm_spaghetti", rm_numeric_x = TRUE, title = "Longitudinal Climbing Pass Rate (Proportional Days)"))
  })

  shiny::observeEvent(input$dr_tpl_paired, {
    df_ba <- data.frame(
      Baseline = c(42.1, 39.8, 45.2, 41.0, 43.5, 40.2, 44.8, 41.6),
      Post_Treatment = c(58.4, 54.1, 61.2, 56.8, 59.0, 55.3, 62.5, 57.1),
      stringsAsFactors = FALSE
    )
    launch_dr_tpl(list(type = "column", paired = TRUE, data = df_ba),
                  list(graph_type = "before_after", ba_mean = TRUE, title = "Paired Fly Cohort Response (Before vs After)"))
  })

  invisible(list(
    life_plot = life_plot_obj, dam_plot = dam_plot_obj, beh_plot = beh_plot_obj,
    dev_plot = dev_plot_obj, cross_plot = cross_plot_obj,
    get_drl_spec = get_drl_spec, get_drd_spec = get_drd_spec, get_drb_spec = get_drb_spec,
    get_drv_spec = get_drv_spec, get_drc_spec = get_drc_spec
  ))
}
