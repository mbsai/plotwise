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
        sprintf("%d problem%s, %d warning%s: open 'Your study' to see them.", n_bad, if (n_bad == 1) "" else "s", n_warn, if (n_warn == 1) "" else "s")))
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
                              shiny::actionButton("sr_save", "Save the description", class = "btn-primary"))))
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
  shiny::observeEvent(input$sr_save, {
    st <- current_study(); if (!nzchar(st$unit_name %||% "")) st$unit_name <- "unit"
    ctx$remember("describe the study")
    rv$tbl$study <- st
    shiny::removeModal()
    shiny::showNotification("Study description saved with the table (and in .plotwise projects).", duration = 4)
    pw_log("INFO", "study_described", outcomes = sum(st$roles$role == "outcome"), factors = sum(st$roles$role == "factor"))
  })
  invisible(NULL)
}
