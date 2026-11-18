# Experimental design in the interface ------------------------------------------------------
# The Data page asks what one value is; the Analyze page asks again before the first analysis
# if it was never answered; nested data get an "analysis level" choice; and a test on raw
# sub-samples needs a written reason (override), which is stored with the result.

DESIGN_TYPES <- c("column", "grouped", "xy", "multivariable", "dataset", "nested")

design_form <- function(prefix, tbl) {
  d <- table_design(tbl)
  shiny::tagList(
    shiny::radioButtons(paste0(prefix, "_value"), "What is one value in your table?", width = "100%",
      choices = c("One independent unit: each value comes from a different animal, patient, plant, culture or batch" = "unit",
                  "One of several measurements from the same unit: e.g. cells from one animal, wells from one culture, repeated readings" = "subsample"),
      selected = if (isTRUE(d$declared)) d$value else character()),
    shiny::textInput(paste0(prefix, "_unit"), "What is one unit? (the thing independently assigned to a group)",
                     value = if (isTRUE(d$declared)) d$unit_name else "", placeholder = "e.g. mouse, patient, plant, culture, batch"),
    shiny::conditionalPanel(sprintf("input.%s_value == 'subsample'", prefix),
      shiny::textInput(paste0(prefix, "_sub"), "What is one measurement within a unit?", value = if (isTRUE(d$declared) && d$value == "subsample") d$sub_name else "",
                       placeholder = "e.g. cell, well, field of view, reading"),
      if (tbl$type == "column") shiny::div(class = "small text-muted", "Your table will become a Nested table (Group, Unit, Value) so each unit counts once. You then fill in which unit each value came from.")
      else if (tbl$type != "nested") shiny::div(class = "small text-warning", "This table type has no Unit column. Average the measurements of each unit first, or use a Nested table (one factor).")))
}

design_server <- function(input, output, session, rv, ctx) {
  # ---- Data page card ---------------------------------------------------------------------
  editing <- shiny::reactiveVal(FALSE)
  output$design_ui <- shiny::renderUI({
    tb <- rv$tbl; shiny::req(tb, tb$type %in% DESIGN_TYPES)
    d <- table_design(tb)
    if (tb$type == "nested") {
      return(shiny::div(class = "pw-design mb-2",
        shiny::strong(shiny::icon("sitemap"), " Experimental design"),
        shiny::p(class = "small mb-1", sprintf("One row = one %s from one %s. Analyses use one value per %s.", d$sub_name, d$unit_name, d$unit_name)),
        shiny::fluidRow(shiny::column(6, shiny::textInput("dz_unit_n", "Unit", d$unit_name)), shiny::column(6, shiny::textInput("dz_sub_n", "Measurement", d$sub_name))),
        shiny::actionButton("dz_save_names", "Save names", class = "btn-sm btn-outline-primary w-100")))
    }
    if (isTRUE(d$declared) && !editing())
      return(shiny::div(class = "pw-design mb-2",
        shiny::strong(shiny::icon("sitemap"), " Experimental design"),
        shiny::p(class = "small mb-1", if (d$value == "unit") sprintf("Each value = one independent %s.", d$unit_name)
                                       else sprintf("Several %s per %s (sub-samples).", plural_word(2, d$sub_name), d$unit_name)),
        shiny::actionLink("dz_edit", "Change")))
    shiny::div(class = "pw-design mb-2 p-2",
      shiny::strong(shiny::icon("sitemap"), " Experimental design"),
      shiny::p(class = "small text-muted mb-1", "Tests count independent units. Say what one value is so n is right ", help_tip("Experimental unit"), "."),
      design_form("dz", tb),
      shiny::actionButton("dz_save", "Save", class = "btn-sm btn-primary w-100"))
  })
  shiny::observeEvent(input$dz_edit, editing(TRUE))
  shiny::observeEvent(input$dz_save, { if (apply_design("dz")) editing(FALSE) })
  shiny::observeEvent(input$dz_save_names, {
    shiny::req(rv$tbl, rv$tbl$type == "nested")
    ctx$remember("design names")
    nz <- function(x, d) { x <- trimws(x %||% ""); if (nzchar(x)) x else d }
    rv$tbl$design <- utils::modifyList(table_design(rv$tbl), list(unit_name = nz(input$dz_unit_n, "unit"), sub_name = nz(input$dz_sub_n, "measurement"), declared = TRUE))
    ctx$rerun_last()
    shiny::showNotification("Names saved.", duration = 2)
  })

  #' Read a design form and apply it. Returns TRUE when the table was updated.
  apply_design <- function(prefix) {
    v <- input[[paste0(prefix, "_value")]]; u <- trimws(input[[paste0(prefix, "_unit")]] %||% ""); s <- trimws(input[[paste0(prefix, "_sub")]] %||% "")
    if (is.null(v) || !length(v)) { shiny::showNotification("Choose what one value is.", type = "warning"); return(FALSE) }
    if (!nzchar(u)) { shiny::showNotification("Say what one unit is (e.g. mouse, patient, culture).", type = "warning"); return(FALSE) }
    if (v == "subsample" && !nzchar(s)) { shiny::showNotification("Say what one measurement is (e.g. cell, well, reading).", type = "warning"); return(FALSE) }
    tb <- rv$tbl
    new <- declare_design(tb, v, u, if (nzchar(s)) s else NULL)
    pw_log("INFO", "design_declared", type = tb$type, value = v)
    if (new$type != tb$type) {          # Column -> Nested: a new table
      ctx$load_table(new, popup = FALSE, graph = "superplot")
      bslib::nav_select("nav", "data")
      shiny::showModal(shiny::modalDialog(title = shiny::span(shiny::icon("sitemap"), " Now a Nested table"), easyClose = TRUE,
        shiny::p(sprintf("Each value is now one row with its group. Fill in the Unit column: which %s each %s came from (e.g. %s 1, %s 2).", u, s, u, u)),
        shiny::p(class = "small text-muted", sprintf("Plotwise will then average the %s of each %s and count %s, not %s.", plural_word(2, s), u, plural_word(2, u), plural_word(2, s))),
        footer = shiny::modalButton("OK")))
    } else {
      ctx$remember("experimental design")
      rv$tbl$design <- new$design
      ctx$rerun_last()
    }
    TRUE
  }

  # ---- before the first analysis: ask if never answered -------------------------------------
  ask_design_then_run <- function() {
    shiny::showModal(shiny::modalDialog(title = shiny::span(shiny::icon("sitemap"), " Before the analysis: what is one value?"), size = "l",
      shiny::p("Statistical tests assume that each value is an independent experimental unit. Counting cells, wells or repeated readings from the same animal or culture as separate values makes n too large and p values too small (pseudoreplication).",
               help_tip("Pseudoreplication")),
      design_form("dzm", rv$tbl),
      footer = shiny::tagList(shiny::modalButton("Cancel"), shiny::actionButton("dzm_save", "Save and continue", class = "btn-primary"))))
  }
  shiny::observeEvent(input$dzm_save, {
    before <- rv$tbl$type
    if (!apply_design("dzm")) return()
    shiny::removeModal()
    if (identical(rv$tbl$type, before)) shinyjs::delay(200, shinyjs::click("run"))
  })

  # ---- analysis level for nested data, and the override ---------------------------------------
  output$nest_level_ui <- shiny::renderUI({
    tb <- rv$tbl; shiny::req(tb, tb$type == "nested")
    d <- table_design(tb)
    shiny::div(class = "pw-design mb-2",
      shiny::radioButtons("nest_level", "Analyse", width = "100%", selected = shiny::isolate(input$nest_level) %||% "unit",
        choices = stats::setNames(c("unit", "mixed", "subsample"),
          c(sprintf("One value per %s: the mean of its %s (recommended)", d$unit_name, plural_word(2, d$sub_name)),
            sprintf("Mixed model: every %s, with a random effect per %s", d$sub_name, d$unit_name),
            sprintf("Every %s as if independent (pseudoreplication; needs a reason)", d$sub_name)))),
      if (!is.null(rv$override_reason) && identical(input$nest_level, "subsample"))
        shiny::div(class = "small text-danger", shiny::icon("triangle-exclamation"), sprintf(" Override recorded: \"%s\" ", rv$override_reason),
                   shiny::actionLink("override_edit", "edit")))
  })
  reason_modal <- function(what) shiny::showModal(shiny::modalDialog(title = shiny::span(shiny::icon("triangle-exclamation"), " Analyse sub-samples as independent?"),
    shiny::p(sprintf("This treats every %s as an independent replicate. Values from the same %s are usually more alike than values from different ones, so the p value will be too small and the confidence interval too narrow (Lazic 2010).",
                     what$sub, what$unit)),
    shiny::p("This is rarely correct. Acceptable reasons are uncommon, e.g. the sub-samples really were independently treated, or you are reproducing a published analysis to show the difference."),
    shiny::textAreaInput("override_reason_txt", "Your reason (written into the result and the report)", value = rv$override_reason %||% "", width = "100%", rows = 3),
    footer = shiny::tagList(shiny::actionButton("override_cancel", "Keep the recommended analysis"),
                            shiny::actionButton("override_ok", "Record reason and continue", class = "btn-danger"))))
  design_words <- function() { d <- table_design(rv$tbl); list(unit = d$unit_name, sub = d$sub_name) }
  shiny::observeEvent(input$nest_level, if (identical(input$nest_level, "subsample") && is.null(rv$override_reason)) reason_modal(design_words()), ignoreInit = TRUE)
  shiny::observeEvent(input$override_edit, reason_modal(design_words()))
  shiny::observeEvent(input$override_cancel, {
    shiny::removeModal(); rv$override_reason <- NULL
    if (identical(input$nest_level, "subsample")) shiny::updateRadioButtons(session, "nest_level", selected = "unit")
  })
  shiny::observeEvent(input$override_ok, {
    r <- trimws(input$override_reason_txt %||% "")
    if (nchar(r) < 10) { shiny::showNotification("Please write a reason (at least a short sentence).", type = "warning"); return() }
    rv$override_reason <- r; shiny::removeModal()
    pw_log("INFO", "override_recorded", type = rv$tbl$type)
    if (isTRUE(rv$run_after_reason)) { rv$run_after_reason <- FALSE; shinyjs::delay(200, shinyjs::click("run")) }
  })

  #' Called by the Run button. Returns NULL (stop: a dialog is open) or extra options for run_analysis.
  list(prepare_run = function(test) {
    tb <- rv$tbl; d <- table_design(tb)
    if (tb$type %in% DESIGN_TYPES && !isTRUE(d$declared) && tb$type != "nested") { ask_design_then_run(); return(NULL) }
    extra <- list()
    if (tb$type == "nested") {
      lvl <- input$nest_level %||% "unit"
      extra$level <- lvl
      if (lvl == "mixed") extra$test <- "mixed_model"
      if (lvl == "subsample") {
        if (is.null(rv$override_reason)) { rv$run_after_reason <- TRUE; reason_modal(design_words()); return(NULL) }
        extra$override_reason <- rv$override_reason
      }
    } else if (isTRUE(d$declared) && d$value == "subsample" && test != "describe") {
      if (is.null(rv$override_reason)) { rv$run_after_reason <- TRUE; reason_modal(design_words()); return(NULL) }
      extra$override_reason <- rv$override_reason
    }
    extra
  })
}
