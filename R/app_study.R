# "Describe your study" (docs/STUDY_DESIGN_ENGINE.md, phase 2): the user says what each column
# is; Plotwise reads the design back in plain words, draws it, and checks it. Engine: R/study.R.

STUDY_TABLE_TYPES <- c("dataset", "nested", "grouped", "survival", "multivariable")

study_levels_ui <- function(lv) {
  shiny::div(class = "pw-study-levels", lapply(seq_along(lv), function(i) shiny::tagList(
    shiny::div(class = "pw-study-level", shiny::span(class = "pw-study-lab", lv[[i]]$label), shiny::span(lv[[i]]$text)),
    if (i < length(lv)) shiny::div(class = "pw-study-arrow", "\u2193"))))
}

study_checks_ui <- function(ck) {
  if (!nrow(ck)) return(NULL)
  icon_of <- c(ok = "circle-check", warn = "circle-exclamation", bad = "circle-xmark")
  shiny::div(class = "pw-checks", lapply(seq_len(nrow(ck)), function(i) shiny::div(class = paste("pw-check", ck$status[i]),
    shiny::icon(icon_of[[ck$status[i]]] %||% "circle-info"), shiny::div(class = "small", shiny::strong(ck$check[i]), ": ", ck$detail[i]))))
}

study_readback_ui <- function(d, st) {
  s <- tryCatch(study_structure(d, st), error = function(e) NULL)
  if (is.null(s)) return(shiny::div(class = "alert alert-warning small", "Choose the roles of the columns."))
  shiny::tagList(
    shiny::h6("Your study in words"),
    shiny::tags$ul(class = "small mb-2", lapply(describe_study(d, st, s), shiny::tags$li)),
    shiny::h6("Design"), study_levels_ui(study_levels(d, st, s)),
    shiny::h6(class = "mt-2", "Checks"), study_checks_ui(study_checks(d, st, s)),
    shiny::p(class = "pw-src small mt-1", shiny::strong("Sources: "), paste(cite(c("lazic2018", "lazic2010", if (any(st$roles$kind %in% "x_of_n")) "warton2011")), collapse = " \u2022 ")))
}

study_server <- function(input, output, session, rv, ctx) {
  sr <- shiny::reactiveValues(guess = NULL)
  study_ok <- function(tb) !is.null(tb) && tb$type %in% STUDY_TABLE_TYPES

  output$data_study_btn <- shiny::renderUI({
    tb <- rv$tbl; if (!study_ok(tb)) return(NULL)
    shiny::actionButton("data_study", if (is.null(tb$study)) "Describe your study" else "Your study", class = "btn-sm btn-outline-primary",
                        icon = shiny::icon("sitemap"), title = "Say what each column is (outcome, groups, unit, time, batch): Plotwise reads your design back and checks it")
  })
  # compact read-back on the Data page once the study is described
  output$data_study_summary <- shiny::renderUI({
    tb <- rv$tbl; shiny::req(study_ok(tb), tb$study)
    s <- tryCatch(study_structure(tb$data, tb$study), error = function(e) NULL); shiny::req(s)
    ck <- study_checks(tb$data, tb$study, s); n_bad <- sum(ck$status == "bad"); n_warn <- sum(ck$status == "warn")
    shiny::div(class = "pw-design mb-2",
      shiny::strong(shiny::icon("sitemap"), " Your study"),
      shiny::tags$ul(class = "small mb-1 ps-3", lapply(describe_study(tb$data, tb$study, s), shiny::tags$li)),
      if (n_bad + n_warn) shiny::div(class = paste("small", if (n_bad) "text-danger" else "text-warning"),
        sprintf("%d problem%s, %d warning%s: open 'Your study' to see them.", n_bad, if (n_bad == 1) "" else "s", n_warn, if (n_warn == 1) "" else "s")),
      shiny::actionButton("study_run", "Analyse this design", icon = shiny::icon("play"), class = "btn-sm btn-primary w-100 mt-2"))
  })

  shiny::observeEvent(input$data_study, {
    tb <- rv$tbl; shiny::req(study_ok(tb))
    d <- tb$data; g <- if (!is.null(tb$study)) tb$study$roles else guess_study_tbl(tb)
    restart <- if (!is.null(tb$study)) isTRUE(tb$study$unit_restart) else isTRUE(attr(g, "unit_restart"))
    sr$guess <- g
    cols <- names(d)
    ex <- function(c) { v <- unique(stats::na.omit(trimws(as.character(d[[c]])))); paste(utils::head(v, 3), collapse = ", ") }
    row_ui <- function(i) {
      c <- cols[i]; r <- g[g$column == c, , drop = FALSE]
      shiny::tags$tr(
        shiny::tags$td(shiny::strong(c), shiny::div(class = "text-muted small", ex(c))),
        shiny::tags$td(shiny::selectInput(paste0("sr_role_", i), NULL, STUDY_ROLES, selected = r$role %||% "ignore", width = "100%")),
        shiny::tags$td(shiny::conditionalPanel(sprintf("input.sr_role_%d == 'outcome'", i),
          shiny::selectInput(paste0("sr_kind_", i), NULL, OUTCOME_KINDS, selected = if (!is.na(r$kind)) r$kind else "number", width = "100%"),
          shiny::conditionalPanel(sprintf("input.sr_kind_%d == 'x_of_n' || input.sr_kind_%d == 'time_event'", i, i),
            shiny::selectInput(paste0("sr_partner_", i), NULL, c("(Total or Event column)" = "", setdiff(cols, c)),
                               selected = if (!is.na(r$partner)) r$partner else "", width = "100%")))))
    }
    shiny::showModal(shiny::modalDialog(title = shiny::span(shiny::icon("sitemap"), " Describe your study"), size = "xl", easyClose = TRUE,
      shiny::p(class = "small text-muted", "Say what each column is. Plotwise has guessed from the names and the data; check every row. Nothing is analysed yet: Plotwise reads the design back and checks it, so you can catch problems before choosing an analysis."),
      bslib::layout_columns(col_widths = c(7, 5),
        shiny::div(class = "pw-study-roles",
          shiny::tags$table(class = "table table-sm align-middle", shiny::tags$thead(shiny::tags$tr(shiny::tags$th("Column"), shiny::tags$th("What it is"), shiny::tags$th("Outcome type"))),
            shiny::tags$tbody(lapply(seq_along(cols), row_ui))),
          shiny::fluidRow(
            shiny::column(6, shiny::textInput("sr_unit_name", "One unit is a\u2026", tb$study$unit_name %||% new_study(g)$unit_name, placeholder = "vial, mouse, patient")),
            shiny::column(6, shiny::textInput("sr_sub_name", "One sub-unit is a\u2026", tb$study$sub_name %||% new_study(g)$sub_name %||% "", placeholder = "cell, fly, well"))),
          shiny::checkboxInput("sr_restart", "Unit labels restart in each group (V1 in Control is a different vial from V1 in Mutant)", restart)),
        shiny::uiOutput("sr_readback")),
      footer = shiny::tagList(shiny::actionButton("sr_reguess", "Guess again", class = "btn-outline-secondary"), shiny::modalButton("Cancel"),
                              shiny::actionButton("sr_save", "Save the description", class = "btn-outline-primary"),
                              shiny::actionButton("sr_save_run", "Save and analyse", icon = shiny::icon("play"), class = "btn-primary"))))
  })

  current_study <- shiny::reactive({
    tb <- rv$tbl; shiny::req(study_ok(tb), sr$guess); cols <- names(tb$data)
    role <- vapply(seq_along(cols), function(i) input[[paste0("sr_role_", i)]] %||% "ignore", "")
    kind <- vapply(seq_along(cols), function(i) if (role[i] == "outcome") input[[paste0("sr_kind_", i)]] %||% "number" else NA_character_, "")
    partner <- vapply(seq_along(cols), function(i) { p <- input[[paste0("sr_partner_", i)]] %||% ""; if (role[i] == "outcome" && kind[i] %in% c("x_of_n", "time_event") && nzchar(p)) p else NA_character_ }, "")
    new_study(study_roles_df(cols, role, kind, partner), unit_name = trimws(input$sr_unit_name %||% "") %||% NULL,
              sub_name = { x <- trimws(input$sr_sub_name %||% ""); if (nzchar(x)) x else NULL }, unit_restart = isTRUE(input$sr_restart))
  })
  output$sr_readback <- shiny::renderUI({
    st <- current_study(); if (!nzchar(st$unit_name %||% "")) st$unit_name <- "unit"
    study_readback_ui(rv$tbl$data, st)
  })
  shiny::observeEvent(input$sr_reguess, {
    g <- guess_study_tbl(rv$tbl); cols <- names(rv$tbl$data)
    for (i in seq_along(cols)) { r <- g[i, ]
      shiny::updateSelectInput(session, paste0("sr_role_", i), selected = r$role)
      if (!is.na(r$kind)) shiny::updateSelectInput(session, paste0("sr_kind_", i), selected = r$kind)
      if (!is.na(r$partner)) shiny::updateSelectInput(session, paste0("sr_partner_", i), selected = r$partner) }
    shiny::updateCheckboxInput(session, "sr_restart", value = isTRUE(attr(g, "unit_restart")))
  })
  save_study <- function() {
    st <- current_study(); if (!nzchar(st$unit_name %||% "")) st$unit_name <- "unit"
    ctx$remember("describe the study")
    rv$tbl$study <- st
    shiny::removeModal()
    pw_log("INFO", "study_described", outcomes = sum(st$roles$role == "outcome"), factors = sum(st$roles$role == "factor"))
  }
  shiny::observeEvent(input$sr_save, { save_study(); shiny::showNotification("Study description saved with the table (and in .plotwise projects).", duration = 4) })
  shiny::observeEvent(input$sr_save_run, { save_study(); run_study() })

  # ---- phase 3 + 4: analysis and graph chosen from the description ----------------------------
  sa <- shiny::reactiveValues(res = NULL, rec = NULL)
  run_study <- function() {
    tb <- rv$tbl; shiny::req(tb$study)
    res <- tryCatch(shiny::withProgress(message = "Fitting the model\u2026", study_analyse(tb$data, tb$study)),
                    error = function(e) { shiny::showNotification(conditionMessage(e), type = "error", duration = 8); NULL })
    shiny::req(res)
    sa$res <- res; sa$rec <- study_record(tb$data, res)
    pw_log("INFO", "study_analysed", outcomes = length(res), engines = paste(vapply(res, function(r) r$engine %||% "error", ""), collapse = "+"))
    shiny::showModal(shiny::modalDialog(title = shiny::span(shiny::icon("sitemap"), " Analysis of your study design"), size = "xl", easyClose = TRUE,
      shiny::uiOutput("study_results"), footer = shiny::modalButton("Close")))
  }
  shiny::observeEvent(input$study_run, run_study())
  study_pick <- shiny::reactive({ res <- sa$res; shiny::req(res); k <- input$study_outcome %||% names(res)[1]; if (!k %in% names(res)) k <- names(res)[1]; k })
  output$study_results <- shiny::renderUI({
    res <- sa$res; shiny::req(res)
    shiny::tagList(
      if (length(res) > 1) shiny::radioButtons("study_outcome", "Outcome", names(res), inline = TRUE),
      shiny::uiOutput("study_one"))
  })
  tbl_html <- function(x, digits = 4) { if (is.null(x) || !nrow(x)) return(NULL); x[] <- lapply(x, function(v) if (is.numeric(v)) signif(v, digits) else v)
    shiny::div(class = "table-responsive small", shiny::HTML(knitr_table(x))) }
  output$study_one <- shiny::renderUI({
    r <- sa$res[[study_pick()]]; shiny::req(r)
    if (!is.null(r$error)) return(shiny::div(class = "alert alert-warning", shiny::icon("circle-exclamation"), " ", r$error))
    rec <- sa$rec[[study_pick()]]
    ct <- r$contrasts; tests <- r$tests; tests$p_value <- fmt_p(tests$p_value)
    bslib::navset_card_underline(
      bslib::nav_panel("Results", icon = shiny::icon("square-poll-vertical"),
        shiny::h6(r$model_label), shiny::tags$code(class = "d-block small mb-2", r$formula),
        shiny::tags$ul(class = "pw-summary", lapply(r$summary, shiny::tags$li)),
        shiny::strong(class = "small", "Why this model"), shiny::tags$ul(class = "small", lapply(r$reasons, shiny::tags$li)),
        if (length(r$notes)) shiny::div(class = "pw-checks", lapply(r$notes, function(n) shiny::div(class = "pw-check warn", shiny::icon("circle-exclamation"), shiny::div(class = "small", n)))),
        shiny::strong(class = "small d-block mt-2", "Tests of each term (Type III)"), tbl_html(tests),
        if (!is.null(ct)) shiny::tagList(shiny::strong(class = "small d-block mt-2", sprintf("Estimated %s by %s%s (95%% CI)", if (r$engine %in% c("lm", "lme", "lmer")) "means" else "values", ct$main, if (!is.null(ct$by)) paste(" at each", ct$by) else "")),
          tbl_html(ct$means), shiny::strong(class = "small d-block mt-2", "Pairwise comparisons (Tukey-adjusted)"), tbl_html(ct$pairs)),
        shiny::strong(class = "small d-block mt-2", "Checks"), study_checks_ui(r$checks)),
      bslib::nav_panel("Graph", icon = shiny::icon("chart-line"),
        module_style_ui("stps_"),
        preview_output("study_plot_img"), export_ui("stp", 7, 4.5, pin_id = "stp_pin")),
      bslib::nav_panel("Methods & R script", icon = shiny::icon("file-lines"),
        shiny::div(class = "pw-report small", id = "pw-study-methods", rec$methods),
        shiny::div(class = "d-flex flex-wrap gap-1 mt-1 mb-2",
          shiny::tags$button(class = "btn btn-sm btn-outline-secondary", onclick = "pwCopy('pw-study-methods')", shiny::icon("copy"), " Copy methods"),
          shiny::downloadButton("study_script_dl", "R script", class = "btn-sm btn-outline-secondary"),
          shiny::downloadButton("study_xlsx", "Results to Excel", class = "btn-sm btn-outline-secondary")),
        shiny::tags$ol(class = "pw-refs", lapply(cite(rec$refs), shiny::tags$li)),
        shiny::tags$details(shiny::tags$summary(class = "small", "Show the R script"), shiny::tags$pre(class = "small", rec$script))))
  })
  study_plot_raw <- shiny::reactive({ r <- sa$res[[study_pick()]]; shiny::req(r, is.null(r$error)); study_plot(rv$tbl$data, r) })
  study_style <- module_style_server(input, output, "stps_", shiny::reactive(plot_discrete_levels(study_plot_raw())))
  study_plot_obj <- shiny::reactive(restyle_plot(study_plot_raw(), study_style()))   # "Adjust the graph" (R/restyle.R)
  output$study_plot_img <- preview_image(study_plot_obj, input, session, "stp")
  output$stp_dl <- export_handler(input, "stp", study_plot_obj, "plotwise_study")
  shiny::observeEvent(input$stp_pin, { if (!is.null(ctx$pin_plot)) ctx$pin_plot(sprintf("Study: %s", study_pick()), study_plot_obj(), list(source = "study")) })
  output$study_script_dl <- shiny::downloadHandler(filename = function() sprintf("plotwise_study_%s.R", make.names(study_pick())),
    content = function(file) writeLines(sa$rec[[study_pick()]]$script, file))
  output$study_xlsx <- shiny::downloadHandler(filename = function() "plotwise_study_analysis.xlsx", content = function(file) {
    r <- sa$res[[study_pick()]]; rec <- sa$rec[[study_pick()]]
    writexl::write_xlsx(Filter(Negate(is.null), list(Tests = r$tests, Means = r$contrasts$means, Pairwise = r$contrasts$pairs, Checks = r$checks,
      Methods = data.frame(Methods = rec$methods), References = data.frame(Reference = cite(rec$refs)))), file) })

  # ---- phase 5: a module table opened on the study path, with its roles pre-set ----------------
  session$userData$pw_open_study <- function(d, label = "assay") {
    tb <- list(type = "dataset", paired = FALSE, data = as.data.frame(d, check.names = FALSE, stringsAsFactors = FALSE))
    g <- guess_study(tb$data); st <- new_study(g)
    oc <- g$column[g$role == "outcome" & g$kind %in% c("number", "count", "binary", "ordinal")][1]
    tb$roles <- list(outcome = if (!is.na(oc)) oc else NULL, predictors = g$column[g$role %in% c("factor", "covariate", "repeated")],
                     id = g$column[g$role == "unit"][1] %||% NULL)
    tb$study <- st
    ctx$load_table(tb, popup = FALSE)
    rv$tbl$study <- st
    bslib::nav_select("nav", "data", session = session)
    shiny::showNotification(sprintf("The %s table is on the Data page with its design pre-filled. Check it under 'Your study', then 'Analyse this design'.", label), duration = 8)
  }
  invisible(NULL)
}
