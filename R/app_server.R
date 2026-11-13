# Server -----------------------------------------------------------------------------


same_data <- function(a, b) {
  if (is.null(a) || is.null(b) || !identical(dim(a), dim(b)) || !identical(names(a), names(b))) return(FALSE)
  norm <- function(d) vapply(d, function(v) { v <- as.character(v); v[is.na(v) | v == "NA"] <- ""; v }, character(nrow(d)))
  identical(norm(a), norm(b))
}

#' Read an imported file; for Column tables, convert long (group, value) layouts to wide.
read_import <- function(path, name, type) {
  ext <- tolower(tools::file_ext(name))
  d <- if (ext %in% c("xlsx", "xls")) as.data.frame(readxl::read_excel(path), check.names = FALSE)
       else utils::read.csv(path, check.names = FALSE, stringsAsFactors = FALSE,
                            sep = if (ext == "txt") "\t" else ",")
  if (type == "column" && ncol(d) == 2) {
    is_txt <- vapply(d, function(v) !is.numeric(v), logical(1))
    if (sum(is_txt) == 1) {
      g <- as.character(d[[which(is_txt)]]); v <- d[[which(!is_txt)]]
      sp <- split(v, factor(g, levels = unique(g)))
      n <- max(lengths(sp))
      d <- as.data.frame(lapply(sp, function(x) c(x, rep(NA, n - length(x)))), check.names = FALSE)
      attr(d, "converted") <- TRUE
    }
  }
  d
}

app_server <- function(input, output, session) {
  # ---- logging (no data values or file names are ever written) ----------------------
  pw_log_session_start()
  if (!isTRUE(getOption("plotwise.unhandled_hook"))) {
    shiny::onUnhandledError(function(err) pw_log_error(err, "unhandled_error"))
    options(plotwise.unhandled_hook = TRUE)
  }
  session$onSessionEnded(function() pw_log("INFO", "session_end"))
  report_link <- function() shiny::actionLink("report_problem_notif", "Report this problem")

  rv <- shiny::reactiveValues(tbl = NULL, result = NULL, graph_seen = FALSE, preset_goal = NULL)
  grid_version <- shiny::reactiveVal(0)
  refresh_grid <- function() grid_version(grid_version() + 1)

  # ---- guidance pop-ups -------------------------------------------------------
  show_next <- function(title, intro, steps, force = FALSE) {
    if (!isTRUE(input$guide_on) && !force) return(invisible())
    btns <- lapply(steps, function(s) {
      shiny::tags$button(type = "button", class = "btn pw-step",
        onclick = sprintf("Shiny.setInputValue('next_step', '%s', {priority: 'event'})", s$id),
        shiny::div(class = "pw-step-label", s$label), shiny::div(class = "pw-step-why", s$why))
    })
    shiny::showModal(shiny::modalDialog(
      title = shiny::span(shiny::icon("lightbulb"), " ", title), easyClose = TRUE, size = "m",
      shiny::p(intro), shiny::div(class = "pw-steps", btns),
      footer = shiny::tagList(
        shiny::span(class = "small text-muted me-auto", "You can switch these tips off in the top-right corner."),
        shiny::modalButton("Not now"))))
  }

  steps_card <- function(steps) {
    bslib::card(class = "pw-next-card",
      bslib::card_header(shiny::icon("route"), " What next?"),
      shiny::div(class = "pw-steps pw-steps-inline", lapply(steps, function(s) {
        shiny::tags$button(type = "button", class = "btn pw-step",
          onclick = sprintf("Shiny.setInputValue('next_step', '%s', {priority: 'event'})", s$id),
          shiny::div(class = "pw-step-label", s$label), shiny::div(class = "pw-step-why", s$why))
      })))
  }

  shiny::observeEvent(input$next_step, {
    shiny::removeModal()
    id <- input$next_step
    if (id %in% c("go_data", "go_analyze", "go_graph", "go_power")) {
      if (id == "go_power") prefill_power()
      bslib::nav_select("nav", sub("go_", "", id))
    } else if (startsWith(id, "run:")) {
      shiny::updateSelectInput(session, "test_choice", selected = sub("run:", "", id))
      shinyjs::delay(150, shinyjs::click("run"))
    } else if (startsWith(id, "graph:")) {
      shiny::updateSelectInput(session, "g_graph_type", selected = sub("graph:", "", id))
      bslib::nav_select("nav", "graph")
    } else if (startsWith(id, "goal:")) {
      shiny::updateRadioButtons(session, "goal", selected = sub("goal:", "", id))
      bslib::nav_select("nav", "analyze")
    } else if (id == "toggle_paired") {
      shiny::updateCheckboxInput(session, "paired", value = TRUE)
    } else if (id == "copy_report") {
      shinyjs::runjs("pwCopy('pw-report')")
      shiny::showNotification("Write-up copied to clipboard.", type = "message")
    } else if (id == "tune_colors") {
      shiny::updateSelectInput(session, "g_palette", selected = "Colour-blind safe (Okabe-Ito)")
    } else if (id == "export") {
      bslib::accordion_panel_open("graph_acc", "Size & export")
    }
  })

  # ---- start page ------------------------------------------------------------
  load_table <- function(tbl, popup = TRUE, goal = NULL, graph = NULL) {
    pw_log("INFO", "table_loaded", shape = pw_table_shape(tbl), sample = popup)
    rv$tbl <- tbl; rv$result <- NULL; rv$preset_goal <- goal
    refresh_grid()
    shiny::updateCheckboxInput(session, "paired", value = isTRUE(tbl$paired))
    shiny::updateCheckboxInput(session, "replicates", value = isTRUE(tbl$replicates))
    shiny::updateSelectInput(session, "g_graph_type", choices = GRAPH_TYPES[[tbl$type]],
                             selected = graph %||% unname(GRAPH_TYPES[[tbl$type]][1]))
    bslib::nav_select("nav", "data")
    if (popup) show_next(sprintf("Your %s table is ready", TABLE_TYPES[[tbl$type]]$label),
                         "Edit the values in the grid, or paste them from Excel. When you're ready:",
                         next_steps_after_data(tbl))
  }
  lapply(names(TABLE_TYPES), function(ty) {
    shiny::observeEvent(input[[paste0("start_sample_", ty)]], load_table(sample_table(ty)))
    shiny::observeEvent(input[[paste0("start_empty_", ty)]], load_table(empty_table(ty), popup = FALSE))
  })
  shiny::observeEvent(input$start_power, bslib::nav_select("nav", "power"))
  load_dose <- function(tbl = sample_table("dose"), popup = TRUE) load_table(tbl, popup, goal = "dose_response", graph = "dose_curve")
  load_roc <- function(tbl = sample_table("roc"), popup = TRUE) load_table(tbl, popup, goal = "roc", graph = "roc")
  shiny::observeEvent(input$start_sample_dose, load_dose())
  shiny::observeEvent(input$start_sample_roc, load_roc())

  wiz_choice <- shiny::reactive({
    o <- input$wiz_outcome; shiny::req(o)
    if (o == "category") return("contingency")
    if (o == "many") return("multivariable")
    if (o == "time") return("survival")
    shiny::req(input$wiz_compare)
    switch(input$wiz_compare, xy = "xy", grouped = "grouped", roc = "roc", dose = "dose", "column")
  })
  output$wiz_answer <- shiny::renderUI({
    ch <- wiz_choice()
    type <- switch(ch, roc = "column", dose = "xy", ch)
    t <- TABLE_TYPES[[type]]
    extra <- switch(ch, roc = " Put the controls in column 1 and the patients in column 2; then choose the ROC goal.",
                    dose = " Put concentrations in X and responses (replicates side by side) in the Y columns.", "")
    shiny::div(class = "alert alert-primary mt-2",
      shiny::strong(sprintf("Use a %s table.", t$label)), " ", t$what, extra,
      shiny::div(class = "mt-2",
        shiny::actionButton("wiz_sample", "Try sample data", class = "btn-sm btn-primary"), " ",
        shiny::actionButton("wiz_empty", "Enter my data", class = "btn-sm btn-outline-primary")))
  })
  shiny::observeEvent(input$wiz_sample, {
    ch <- wiz_choice()
    if (ch == "roc") load_roc() else if (ch == "dose") load_dose() else load_table(sample_table(ch))
  })
  shiny::observeEvent(input$wiz_empty, {
    ch <- wiz_choice()
    if (ch == "roc") load_roc(empty_table("column"), FALSE)
    else if (ch == "dose") { e <- empty_table("xy"); e$replicates <- TRUE
      e$data <- data.frame(Concentration = rep(NA_real_, 10), `Rep 1` = NA_real_, `Rep 2` = NA_real_, `Rep 3` = NA_real_, check.names = FALSE)
      load_dose(e, FALSE) }
    else load_table(empty_table(ch), popup = FALSE)
  })

  # ---- data page ---------------------------------------------------------------
  output$data_type_badge <- shiny::renderUI({
    if (is.null(rv$tbl)) return(shiny::div(class = "alert alert-warning small",
      "No table yet. ", shiny::actionLink("goto_start", "Choose a table type on the Start page.")))
    t <- TABLE_TYPES[[rv$tbl$type]]
    shiny::div(shiny::span(class = "badge bg-primary", paste(t$label, "table")),
               shiny::p(class = "small text-muted mt-1", t$what))
  })
  shiny::observeEvent(input$goto_start, bslib::nav_select("nav", "start"))

  output$paired_ui <- shiny::renderUI({
    shiny::req(rv$tbl)
    switch(rv$tbl$type,
      column = shiny::checkboxInput("paired", shiny::span("Each row is the same subject or sample (paired / repeated measures) ",
                                                          help_tip("Paired data")), isTRUE(shiny::isolate(rv$tbl$paired))),
      xy = shiny::checkboxInput("replicates", "Y columns are replicates of the same measurement (fit one curve)",
                                isTRUE(shiny::isolate(rv$tbl$replicates))),
      survival = shiny::div(class = "alert alert-light small", shiny::strong("Event column: "),
                            "1 = the event happened (e.g. died, germinated, failed); 0 = censored: the event had not happened by the end of observation, or the sample was lost ",
                            help_tip("Censoring")),
      grouped = shiny::div(class = "alert alert-light small",
                           "Type one measurement per row. Rename the first two headers to your factors (e.g. Strain, Temperature) and the third to your outcome."),
      NULL)
  })
  shiny::observeEvent(input$replicates, {
    shiny::req(rv$tbl)
    if (!identical(isTRUE(rv$tbl$replicates), isTRUE(input$replicates))) { rv$tbl$replicates <- isTRUE(input$replicates); rv$result <- NULL }
  }, ignoreInit = TRUE)
  shiny::observeEvent(input$paired, {
    shiny::req(rv$tbl)
    if (!identical(isTRUE(rv$tbl$paired), isTRUE(input$paired))) { rv$tbl$paired <- isTRUE(input$paired); rv$result <- NULL }
  }, ignoreInit = TRUE)

  output$grid <- rhandsontable::renderRHandsontable({
    grid_version(); shiny::req(rv$tbl)
    d <- shiny::isolate(rv$tbl$data)
    rhandsontable::rhandsontable(d, rowHeaders = TRUE, stretchH = "all", height = 380, useTypes = TRUE) |>
      rhandsontable::hot_context_menu(allowRowEdit = TRUE, allowColEdit = FALSE) |>
      rhandsontable::hot_cols(colWidths = 110)
  })
  shiny::observeEvent(input$grid, {
    d <- rhandsontable::hot_to_r(input$grid)
    if (!same_data(d, rv$tbl$data)) { rv$tbl$data <- as.data.frame(d, check.names = FALSE); rv$result <- NULL }
  })

  output$colnames_ui <- shiny::renderUI({
    grid_version(); shiny::req(rv$tbl)
    nm <- names(shiny::isolate(rv$tbl$data))
    lapply(seq_along(nm), function(i) shiny::textInput(paste0("cn_", i), NULL, nm[i]))
  })
  shiny::observeEvent(input$apply_names, {
    shiny::req(rv$tbl)
    n <- ncol(rv$tbl$data)
    nm <- vapply(seq_len(n), function(i) trimws(input[[paste0("cn_", i)]] %||% names(rv$tbl$data)[i]), "")
    nm[nm == ""] <- paste0("Column ", which(nm == ""))
    nm <- make.unique(nm, sep = " ")
    names(rv$tbl$data) <- nm; rv$result <- NULL; refresh_grid()
  })
  shiny::observeEvent(input$add_col, {
    shiny::req(rv$tbl)
    nm <- make.unique(c(names(rv$tbl$data), switch(rv$tbl$type, column = "New group", xy = "Y", "New")), sep = " ")
    rv$tbl$data[[nm[length(nm)]]] <- NA_real_; refresh_grid()
  })
  shiny::observeEvent(input$del_col, {
    shiny::req(rv$tbl, ncol(rv$tbl$data) > 2)
    rv$tbl$data <- rv$tbl$data[-ncol(rv$tbl$data)]; rv$result <- NULL; refresh_grid()
  })
  shiny::observeEvent(input$add_rows, {
    shiny::req(rv$tbl)
    d <- rv$tbl$data
    extra <- d[rep(NA_integer_, 5), , drop = FALSE]; rownames(extra) <- NULL
    rv$tbl$data <- rbind(d, extra); rownames(rv$tbl$data) <- NULL; refresh_grid()
  })
  shiny::observeEvent(input$import, {
    shiny::req(rv$tbl)
    d <- tryCatch(read_import(input$import$datapath, input$import$name, rv$tbl$type),
                  error = function(e) {
                    pw_log_error(e, "import_failed", ext = tolower(tools::file_ext(input$import$name)), type = rv$tbl$type)
                    shiny::showNotification(paste("Could not read file:", conditionMessage(e)), type = "error", action = report_link()); NULL })
    if (!is.null(d)) pw_log("INFO", "import_ok", ext = tolower(tools::file_ext(input$import$name)), rows = nrow(d), cols = ncol(d))
    shiny::req(d)
    if (isTRUE(attr(d, "converted"))) shiny::showNotification("Your file had one group column and one value column, so it was rearranged into one column per group.", duration = 8)
    attr(d, "converted") <- NULL
    rv$tbl$data <- d; rv$result <- NULL; refresh_grid()
  })

  valid_msgs <- shiny::reactive({ shiny::req(rv$tbl); tryCatch(validate_table(rv$tbl), error = function(e) conditionMessage(e)) })
  table_ok <- shiny::reactive(length(valid_msgs()) == 0)

  output$data_messages <- shiny::renderUI({
    m <- valid_msgs()
    if (!length(m)) return(NULL)
    shiny::div(class = "alert alert-warning", shiny::icon("triangle-exclamation"), " ",
               shiny::tags$ul(class = "mb-0", lapply(m, shiny::tags$li)))
  })

  output$data_summary <- shiny::renderUI({
    shiny::req(table_ok(), rv$tbl$type == "column")
    desc <- describe_groups(column_long(rv$tbl))
    bslib::card(bslib::card_header("Quick look"),
      shiny::HTML(knitr_table(display_df(desc[, c("Group", "n", "Mean", "SD", "SEM", "Median", "Min", "Max")]))))
  })
  shiny::observeEvent(input$data_next, {
    if (!is.null(rv$tbl) && table_ok()) bslib::nav_select("nav", "analyze")
    else shiny::showNotification("Please fix the data problems shown above first.", type = "warning")
  })

  # ---- analyze -------------------------------------------------------------------
  output$goal_ui <- shiny::renderUI({
    shiny::req(rv$tbl)
    shiny::radioButtons("goal", NULL, GOALS[[rv$tbl$type]], width = "100%",
                        selected = if (isTRUE(rv$preset_goal %in% GOALS[[rv$tbl$type]])) rv$preset_goal else NULL)
  })

  advice <- shiny::reactive({
    shiny::req(rv$tbl, input$goal, table_ok())
    shiny::req(input$goal %in% GOALS[[rv$tbl$type]])
    tryCatch(advise(rv$tbl, input$goal), error = function(e) list(error = conditionMessage(e)))
  })

  output$advice_ui <- shiny::renderUI({
    if (is.null(rv$tbl)) return(shiny::p("Start by choosing a table type and entering data."))
    if (!table_ok()) return(shiny::div(class = "alert alert-warning", "Fix the data problems on the Data page first."))
    a <- advice()
    if (!is.null(a$error)) return(shiny::div(class = "alert alert-danger", a$error))
    shiny::tagList(
      shiny::div(class = "pw-reco", shiny::icon("circle-check"), " ", shiny::strong(TESTS[[a$test]]$label)),
      shiny::tags$ul(class = "pw-reasons", lapply(a$reasons, shiny::tags$li)),
      checks_ui(a$checks),
      shiny::tags$details(class = "pw-method mb-2", shiny::tags$summary("Why these rules? (sources)"),
        ref_list(unique(c(ADVISOR_REFS, TEST_REFS[[a$test]]))))
    )
  })

  output$test_choice_ui <- shiny::renderUI({
    shiny::req(rv$tbl)
    a <- advice()
    ch <- tests_for_type(rv$tbl$type)
    if (rv$tbl$type == "column") {
      k <- nlevels(column_long(rv$tbl)$group)
      two <- c("welch_t", "student_t", "mann_whitney", "paired_t", "wilcoxon_paired", "roc")
      many <- c("anova", "welch_anova", "kruskal", "rm_anova", "friedman")
      ch <- ch[!ch %in% (if (k == 2) many else if (k > 2) two else c(two, many))]
    }
    if (!is.null(a$test)) ch <- c(stats::setNames("auto", paste0("Recommended: ", TESTS[[a$test]]$label)), ch[ch != a$test])
    shiny::selectInput("test_choice", "Or choose a different test (advanced)", ch)
  })

  shiny::observeEvent(input$run, {
    shiny::req(rv$tbl, table_ok())
    test <- if (is.null(input$test_choice) || input$test_choice == "auto") advice()$test else input$test_choice
    opts <- list(alpha = as.numeric(input$alpha), mu = input$mu %||% 0, x_scale = input$dr_scale %||% "auto",
                 fix_bottom = input$dr_fix_bottom %||% NA, fix_top = input$dr_fix_top %||% NA,
                 boot_stat = input$boot_stat %||% "auto", boot_R = as.integer(input$boot_R %||% 2000),
                 seed = if (isTRUE(input$boot_seed > 0)) as.integer(input$boot_seed) else 2024L,
                 cor_method = input$cor_method %||% "pearson")
    res <- tryCatch(shiny::withProgress(message = if (startsWith(test, "boot")) "Resampling your data\u2026" else "Analysing\u2026",
                                        run_analysis(rv$tbl, test, opts)),
                    error = function(e) {
                      pw_log_error(e, "analysis_failed", test = test, shape = pw_table_shape(rv$tbl))
                      shiny::showNotification(conditionMessage(e), type = "error", duration = 15, action = report_link()); NULL })
    shiny::req(res)
    pw_log("INFO", "analysis_run", test = test, shape = pw_table_shape(rv$tbl))
    rv$result <- res
    rv$last_run <- list(test = test, opts = opts)
    g <- switch(test, roc = "roc", boot_diff = if (nlevels(column_long(rv$tbl)$group) >= 2) "estimation" else NULL, boot_cor = "boot_dist", dose_response = "dose_curve", reverse_km = "reverse_km", km_logrank = , km_gehan = "km",
                twoway_anova = , twoway_log = if (isTRUE(res$extra$p_interaction < res$alpha)) "interaction" else NULL, NULL)
    if (!is.null(g)) shiny::updateSelectInput(session, "g_graph_type", selected = g)
    else if (rv$tbl$type == "column" && identical(input$g_graph_type, "roc")) shiny::updateSelectInput(session, "g_graph_type", selected = "dot")
    show_next(if (isTRUE(res$significant)) "Significant result" else if (is.na(res$p)) "Analysis complete" else "No significant difference found",
              res$summary[1], next_steps_after_analysis(res))
  })

  # number format: applies to every table/sentence; re-run the last analysis so its text updates
  shiny::observeEvent(list(input$fmt_digits, input$fmt_p_style), {
    options(plotwise.digits = input$fmt_digits %||% "data", plotwise.p_style = input$fmt_p_style %||% "graphpad")
    lr <- shiny::isolate(rv$last_run)
    if (!is.null(shiny::isolate(rv$result)) && !is.null(lr)) {
      res <- tryCatch(run_analysis(shiny::isolate(rv$tbl), lr$test, lr$opts), error = function(e) NULL)
      if (!is.null(res)) rv$result <- res
    }
  })

  output$results_ui <- shiny::renderUI({
    r <- rv$result
    if (is.null(r)) return(bslib::card(class = "pw-placeholder", bslib::card_body(
      shiny::icon("chart-line", class = "fa-2x text-muted"),
      shiny::p(class = "text-muted mt-2", "Results will appear here. Each one includes a plain-language summary and a ready-to-use sentence for your report."))))
    verdict <- if (is.na(r$p)) NULL else if (isTRUE(r$significant))
      shiny::span(class = "badge bg-success fs-6", paste("Significant ·", p_phrase(r$p)))
      else shiny::span(class = "badge bg-secondary fs-6", paste("Not significant ·", p_phrase(r$p)))
    shiny::tagList(
      bslib::card(
        bslib::card_header(shiny::div(class = "d-flex justify-content-between align-items-center",
                                      shiny::strong(r$label), verdict)),
        shiny::h6("What this means"),
        shiny::tags$ul(class = "pw-summary", lapply(r$summary, shiny::tags$li)),
        if (!is.null(r$effect)) shiny::p(class = "small", help_tip("Effect size"), " ",
                                         sprintf("%s = %s (%s effect)", r$effect$name, fmt_num(r$effect$value), r$effect$size)),
        shiny::h6(class = "mt-3", "How to report it"),
        shiny::div(class = "pw-report", id = "pw-report", r$report),
        shiny::div(class = "mt-1",
          shiny::tags$button(class = "btn btn-sm btn-outline-secondary", onclick = "pwCopy('pw-report')",
                             shiny::icon("copy"), " Copy"),
          shiny::downloadButton("dl_results", "Results to Excel", class = "btn-sm btn-outline-secondary")),
        shiny::tags$details(class = "pw-method mt-3", shiny::tags$summary(shiny::icon("book"), " Method & references (cite these in your methods section)"),
          shiny::p(class = "small mt-2", sprintf("Analysis: %s, performed in Plotwise using R.", r$label)),
          shiny::tags$ol(class = "pw-refs", lapply(result_refs(r), shiny::tags$li)))
      ),
      bslib::navset_card_tab(
        bslib::nav_panel("Main result", shiny::HTML(knitr_table(display_df(r$main)))),
        if (!is.null(r$posthoc) && nrow(r$posthoc) > 0 && !r$test %in% c("welch_t", "student_t", "mann_whitney", "paired_t", "wilcoxon_paired"))
          bslib::nav_panel("Which groups differ?", shiny::p(class = "small text-muted", r$extra$posthoc_name,
                                                            " — p values adjusted for multiple comparisons ", help_tip("Multiple comparisons")),
                           shiny::HTML(knitr_table(display_df(rename_padj(r$posthoc))))),
        if (!is.null(r$extra$ratios)) bslib::nav_panel("Odds ratio & risk", shiny::HTML(knitr_table(display_df(r$extra$ratios)))),
        if (!is.null(r$extra$percent)) bslib::nav_panel("Row percentages", shiny::HTML(knitr_table(r$extra$percent))),
        if (!is.null(r$extra$loadings)) bslib::nav_panel("Loadings", shiny::HTML(knitr_table(display_df(r$extra$loadings)))),
        !!!lapply(names(r$extra$tables), function(nm) bslib::nav_panel(nm, shiny::HTML(knitr_table(display_df(r$extra$tables[[nm]]))))),
        if (!is.null(r$descriptives)) bslib::nav_panel(if (r$test %in% c("km_logrank", "km_gehan")) "Median survival" else "Descriptive statistics",
                                                       shiny::HTML(knitr_table(display_df(r$descriptives)))),
        if (!is.null(r$checks)) bslib::nav_panel("Assumption checks", checks_ui(r$checks))
      ),
      steps_card(next_steps_after_analysis(r))
    )
  })

  output$dl_results <- shiny::downloadHandler(
    filename = function() paste0("plotwise_", rv$result$test, ".xlsx"),
    content = function(file) {
      r <- rv$result
      sheets <- list(Summary = data.frame(Summary = c(r$label, r$summary, "", "Report:", r$report)),
                     `Main result` = r$main)
      if (!is.null(r$posthoc)) sheets$`Multiple comparisons` <- rename_padj(r$posthoc)
      if (!is.null(r$descriptives)) sheets$Descriptives <- r$descriptives
      if (!is.null(r$extra$ratios)) sheets$`Odds and risk` <- r$extra$ratios
      if (!is.null(r$extra$loadings)) sheets$Loadings <- r$extra$loadings
      sheets$References <- data.frame(Reference = result_refs(r))
      for (nm in names(r$extra$tables)) sheets[[substr(gsub("[^A-Za-z0-9 ()-]", "", nm), 1, 31)]] <- r$extra$tables[[nm]]
      writexl::write_xlsx(Filter(Negate(is.null), sheets), file)
    })

  # ---- graph -----------------------------------------------------------------------
  group_names <- shiny::reactive({
    shiny::req(rv$tbl, table_ok())
    switch(rv$tbl$type,
      column = levels(column_long(rv$tbl)$group),
      xy = levels(xy_long(rv$tbl)$series),
      contingency = colnames(contingency_matrix(rv$tbl)),
      grouped = levels(grouped_long(rv$tbl)$B),
      survival = levels(survival_long(rv$tbl)$group),
      multivariable = { g <- multivariable_split(rv$tbl)$group; if (is.null(g)) "Points" else levels(g) })
  })

  output$colour_pickers <- shiny::renderUI({
    nm <- group_names(); cols <- palette_colors(input$g_palette, length(nm))
    shiny::div(class = "pw-colours", lapply(seq_along(nm), function(i) colour_input(paste0("g_col_", i), nm[i], cols[i])))
  })

  spec <- shiny::reactive({
    shiny::req(rv$tbl)
    blank <- function(x) if (is.null(x) || !nzchar(trimws(x))) NULL else x
    n <- length(group_names())
    s <- list(
      graph_type = input$g_graph_type, error = input$g_error, center = input$g_center,
      show_points = input$g_show_points, point_size = input$g_point_size, point_alpha = input$g_point_alpha,
      point_shape = as.integer(input$g_point_shape), jitter = input$g_jitter, bar_width = input$g_bar_width,
      bar_alpha = input$g_bar_alpha, fill_style = input$g_fill_style, line_width = input$g_line_width,
      err_width = input$g_err_width, palette = input$g_palette,
      colors = vapply(seq_len(n), function(i) input[[paste0("g_col_", i)]] %||% NA_character_, ""),
      theme = input$g_theme, base_size = input$g_base_size, font_family = input$g_font_family,
      bold_titles = input$g_bold_titles, title = input$g_title %||% "",
      y_min = input$g_y_min %||% NA, y_max = input$g_y_max %||% NA, y_log = input$g_y_log,
      y_from_zero = input$g_y_from_zero, x_angle = input$g_x_angle, legend_pos = input$g_legend_pos,
      sig_show = input$g_sig_show, sig_style = input$g_sig_style, sig_hide_ns = input$g_sig_hide_ns,
      sig_size = input$g_sig_size, fit_line = input$g_fit_line, fit_ci = input$g_fit_ci,
      ellipses = input$g_ellipses, point_labels = input$g_point_labels,
      km_ci = input$g_km_ci, km_censor = input$g_km_censor, km_risk = input$g_km_risk, km_median = input$g_km_median,
      km_percent = input$g_km_percent, dose_ec50 = input$g_dose_ec50,
      width = max(1, input$g_width %||% 5), height = max(1, input$g_height %||% 4), dpi = as.numeric(input$g_dpi))
    s <- Filter(Negate(is.null), s)
    s$x_title <- blank(input$g_x_title); s$y_title <- blank(input$g_y_title)
    if (!s$graph_type %in% GRAPH_TYPES[[rv$tbl$type]]) s$graph_type <- unname(GRAPH_TYPES[[rv$tbl$type]][1])
    s
  })

  # only use the analysis result for graphs if it was a test on the current table type
  plot_obj <- shiny::reactive({
    shiny::req(rv$tbl, table_ok())
    res <- rv$result
    tryCatch(build_plot(rv$tbl, spec(), res), error = function(e) {
      pw_log_error(e, "plot_failed", graph = spec()$graph_type, shape = pw_table_shape(rv$tbl))
      ggplot2::ggplot() + ggplot2::annotate("text", 0, 0, label = paste("Cannot draw this graph:\n", conditionMessage(e))) + ggplot2::theme_void()
    })
  })

  # Preview = an image drawn at the exact export size (in inches x 96 px). Using renderImage
  # (not renderPlot) stops the browser from stretching it to the panel width on resize.
  output$plot <- shiny::renderImage({
    p <- plot_obj(); s <- spec()
    pr <- min(3, max(1, session$clientData$pixelratio %||% 1))   # sharp on high-DPI screens
    f <- tempfile(fileext = ".png")
    ggplot2::ggsave(f, p, width = s$width, height = s$height, dpi = 96 * pr, device = "png", bg = "white")
    list(src = f, contentType = "image/png", alt = "Graph preview",
         style = sprintf("width:%dpx;height:%dpx;max-width:none;", round(96 * s$width), round(96 * s$height)))
  }, deleteFile = TRUE)

  output$plot_size_label <- shiny::renderUI({
    s <- spec()
    shiny::span(class = "small text-muted", sprintf("%s \u00D7 %s in \u00B7 %s dpi \u00B7 %s \u2014 preview shown at actual size",
                                                    fmt_num(s$width, mode = "auto"), fmt_num(s$height, mode = "auto"), s$dpi,
                                                    toupper(input$g_format %||% "png")))
  })

  output$graph_note <- shiny::renderUI({
    if (is.null(rv$tbl)) return(shiny::div(class = "alert alert-info", "Load some data first (Start page)."))
    if (!table_ok()) return(shiny::div(class = "alert alert-warning", "Fix the data problems on the Data page first."))
    if (rv$tbl$type == "column" && is.null(rv$result))
      return(shiny::div(class = "alert alert-light small", shiny::icon("circle-info"),
        " Tip: run an analysis first and significance stars are added to this graph automatically."))
    NULL
  })

  shiny::observeEvent(input$nav, {
    if (input$nav == "graph" && !rv$graph_seen && !is.null(rv$tbl)) {
      rv$graph_seen <- TRUE
      show_next("Make it publication-ready", "Use the panel on the left to adjust every detail. The preview is shown at the exact export size.",
                next_steps_after_graph())
    }
  })

  shiny::observeEvent(input$g_reset, {
    d <- default_spec(rv$tbl$type %||% "column")
    for (k in c("error", "center", "fill_style", "sig_style")) shiny::updateRadioButtons(session, paste0("g_", k), selected = d[[k]])
    for (k in c("point_size", "point_alpha", "jitter", "bar_width", "bar_alpha", "line_width", "err_width", "base_size", "x_angle", "sig_size"))
      shiny::updateSliderInput(session, paste0("g_", k), value = d[[k]])
    for (k in c("show_points", "bold_titles", "y_log", "y_from_zero", "sig_show", "sig_hide_ns", "fit_line", "fit_ci", "ellipses", "point_labels"))
      shiny::updateCheckboxInput(session, paste0("g_", k), value = d[[k]])
    for (k in c("palette", "theme", "font_family", "legend_pos")) shiny::updateSelectInput(session, paste0("g_", k), selected = d[[k]])
    shiny::updateSelectInput(session, "g_point_shape", selected = d$point_shape)
    for (k in c("title", "x_title", "y_title")) shiny::updateTextInput(session, paste0("g_", k), value = "")
    shiny::updateNumericInput(session, "g_y_min", value = NA); shiny::updateNumericInput(session, "g_y_max", value = NA)
    shiny::updateNumericInput(session, "g_width", value = 5); shiny::updateNumericInput(session, "g_height", value = 4)
  })
  shiny::observeEvent(rv$tbl$type, {
    shiny::updateSelectInput(session, "g_legend_pos", selected = default_spec(rv$tbl$type)$legend_pos)
  })

  output$dl_plot_quick <- shiny::downloadHandler(
    filename = function() paste0("plotwise_graph.", input$g_format %||% "png"),
    content = function(file) { s <- spec(); pw_log("INFO", "export", format = input$g_format %||% "png", graph = s$graph_type)
      tryCatch(save_plot(plot_obj(), file, input$g_format %||% "png", s$width, s$height, s$dpi),
               error = function(e) { pw_log_error(e, "export_failed", format = input$g_format); stop(e) }) })

  output$dl_plot <- shiny::downloadHandler(
    filename = function() paste0("plotwise_graph.", input$g_format),
    content = function(file) {
      s <- spec(); pw_log("INFO", "export", format = input$g_format, graph = s$graph_type)
      tryCatch(save_plot(plot_obj(), file, input$g_format, s$width, s$height, s$dpi),
               error = function(e) { pw_log_error(e, "export_failed", format = input$g_format); stop(e) })
    })

  # ---- report a problem -----------------------------------------------------------------
  show_report_dialog <- function() {
    pw_log("INFO", "report_dialog_opened", screen = input$nav)
    shiny::showModal(shiny::modalDialog(
      title = shiny::span(shiny::icon("bug"), " Report a problem"), easyClose = TRUE,
      shiny::p("Plotwise will save a report file and open your email app so you can send it to the Plotwise team."),
      shiny::textAreaInput("report_desc", "What were you doing when the problem happened? (optional)", width = "100%", rows = 4,
                           placeholder = "e.g. I ran a two-way ANOVA and then changed the graph type to Interaction plot"),
      shiny::div(class = "small text-muted",
        shiny::strong("What is included: "), "app, R and operating-system versions; which screens, tests and graph types you used; table types and sizes; error messages. ",
        shiny::strong("Never included: "), "your data values, column contents or file names. You can open the report and read it before sending."),
      footer = shiny::tagList(shiny::modalButton("Cancel"),
                              shiny::actionButton("report_create", "Create report & open email", class = "btn-primary", icon = shiny::icon("envelope")))))
  }
  shiny::observeEvent(input$report_problem, show_report_dialog())
  shiny::observeEvent(input$report_problem_notif, show_report_dialog())
  shiny::observeEvent(input$report_create, {
    desc <- input$report_desc %||% ""
    path <- tryCatch(pw_make_report(desc), error = function(e) { pw_log_error(e, "report_failed"); NULL })
    shiny::removeModal()
    if (is.null(path)) { shiny::showNotification("Could not create the report file.", type = "error"); return() }
    pw_open(dirname(path))
    mailed <- pw_open(pw_mailto(path, desc))
    shiny::showModal(shiny::modalDialog(title = "Report created", easyClose = TRUE,
      shiny::p("The report was saved as:"), shiny::tags$code(path),
      shiny::p(class = "mt-3", if (mailed) "Your email app should now be open. Please attach the report file above before sending."
               else "Please email the file above to the person who gave you Plotwise."),
      if (!nzchar(pw_support_email())) shiny::p(class = "small text-muted", "No support address is set in this build, so please fill in the recipient."),
      footer = shiny::modalButton("Done")))
  })

  # ---- sample size & power -----------------------------------------------------------
  ss_prefill <- shiny::reactiveVal(NULL)

  prefill_power <- function() {
    h <- rv$result$power_hint
    if (is.null(h)) return()
    vals <- switch(h$design,
      two_means = list(id = "two_means", diff = signif(abs(h$mean2 - h$mean1), 4), sd = signif(h$sd, 4), m = 1),
      paired = list(id = "paired", diff = signif(abs(h$diff), 4), sd_d = signif(h$sd, 4)),
      anova = list(id = "anova", means = paste(signif(h$means, 4), collapse = ", "), sd = signif(h$sd, 4)),
      two_props = list(id = "two_props", p1 = round(h$p1, 3), p0 = round(h$p2, 3), m = 1),
      correlation = list(id = "corr_test", r = round(h$r, 2)),
      survival = list(id = "survival", m1 = signif(h$m1, 3), m2 = signif(h$m2, 3), unit = h$unit %||% "months"))
    if (is.null(vals)) return()
    ss_prefill(vals)
    shiny::updateSelectInput(session, "ss_design", selected = vals$id)
    shiny::updateRadioButtons(session, "pw_solve", selected = "n")
    shiny::showNotification("Filled in using the effect observed in your analysis.", type = "message")
  }

  ss_design <- shiny::reactive(input$ss_design %||% "two_means")

  output$ss_what <- shiny::renderUI({
    d <- SS_DESIGNS[[ss_design()]]
    shiny::div(class = "alert alert-light small mb-2", d$what)
  })

  output$ss_inputs <- shiny::renderUI({
    id <- ss_design(); d <- SS_DESIGNS[[id]]
    pre <- ss_prefill(); if (!identical(pre$id, id)) pre <- NULL
    shiny::tagList(lapply(d$inputs, function(inp) {
      val <- pre[[inp$id]] %||% inp$value
      txt <- sub(" \\(1 = yes, 0 = no\\)", "", inp$label)
      lab <- if (is.null(inp$help)) txt else shiny::span(txt, " ",
               bslib::tooltip(shiny::span(class = "pw-help", shiny::icon("circle-question")), inp$help))
      if (isTRUE(inp$text)) shiny::textInput(paste0("ss_", inp$id), lab, val)
      else if (identical(inp$min, 0) && identical(inp$max, 1) && identical(inp$step, 1))
        shiny::radioButtons(paste0("ss_", inp$id), lab, c("No" = 0, "Yes" = 1), selected = val, inline = TRUE)
      else shiny::numericInput(paste0("ss_", inp$id), lab, val,
                               min = if (is.na(inp$min)) NA else inp$min, max = if (is.na(inp$max)) NA else inp$max,
                               step = if (is.na(inp$step)) NA else inp$step)
    }))
  })

  output$ss_common <- shiny::renderUI({
    d <- SS_DESIGNS[[ss_design()]]
    shiny::tagList(
      if (d$kind == "test") shiny::tagList(
        shiny::radioButtons("pw_solve", "I want to calculate",
          c("How many subjects/samples I need" = "n", "The power of a given sample size" = "power"),
          selected = shiny::isolate(input$pw_solve) %||% "n"),
        shiny::selectInput("pw_alpha", "Significance level (\u03B1, two-sided)", c(0.05, 0.01, 0.10),
                           selected = shiny::isolate(input$pw_alpha) %||% 0.05),
        shiny::conditionalPanel("input.pw_solve == 'n'",
          shiny::sliderInput("pw_power", shiny::span("Desired power (%) ", help_tip("Power")), 50, 99,
                             shiny::isolate(input$pw_power) %||% 80, 1)),
        shiny::conditionalPanel("input.pw_solve == 'power'",
          shiny::numericInput("pw_n", "Sample size you have (main group / per group)", shiny::isolate(input$pw_n) %||% 20, 2))),
      if (d$kind == "estimate") shiny::selectInput("pw_conf", "Confidence level", c("95%" = 0.95, "90%" = 0.90, "99%" = 0.99),
                                                   selected = shiny::isolate(input$pw_conf) %||% 0.95),
      if (ss_design() != "animal")
        shiny::sliderInput("pw_dropout", "Expected dropout or failed samples (%)", 0, 50, shiny::isolate(input$pw_dropout) %||% 10))
  })

  # build the inputs even while the sidebar is collapsed (small screens), so results always appear
  for (o in c("ss_what", "ss_inputs", "ss_common")) shiny::outputOptions(output, o, suspendWhenHidden = FALSE)

  ss_params <- shiny::reactive({
    id <- ss_design(); d <- SS_DESIGNS[[id]]
    vals <- lapply(d$inputs, function(inp) {
      v <- input[[paste0("ss_", inp$id)]]
      if (isTRUE(inp$text)) v else suppressWarnings(as.numeric(v %||% NA))
    })
    names(vals) <- vapply(d$inputs, `[[`, "", "id")
    if (!is.null(vals$means)) { m <- suppressWarnings(as.numeric(strsplit(vals$means %||% "", "[,; ]+")[[1]])); vals$means <- m[!is.na(m)] }
    if (!is.null(vals$unit) && !nzchar(trimws(vals$unit %||% ""))) vals$unit <- "months"
    c(vals, list(alpha = as.numeric(input$pw_alpha %||% 0.05), power = (input$pw_power %||% 80) / 100,
                 conf = as.numeric(input$pw_conf %||% 0.95), dropout = input$pw_dropout %||% 10, n = input$pw_n))
  })

  power_res <- shiny::reactive({
    id <- ss_design(); p <- ss_params(); d <- SS_DESIGNS[[id]]
    shiny::req(all(vapply(d$inputs, function(inp) !is.null(input[[paste0("ss_", inp$id)]]), TRUE)))
    msg <- ss_check(id, p)
    if (!is.null(msg)) return(list(error = msg))
    solve <- if (d$kind == "test" && identical(input$pw_solve, "power")) "power" else "n"
    if (solve == "power" && !isTRUE(p$n >= 2)) return(list(error = "Enter the sample size you have (at least 2)."))
    tryCatch(ss_calc(id, p, solve), error = function(e) list(error = conditionMessage(e)))
  })

  output$power_result <- shiny::renderUI({
    r <- power_res()
    if (!is.null(r$error)) return(shiny::div(class = "alert alert-warning", r$error))
    d <- SS_DESIGNS[[r$id]]
    boxes <- if (!is.null(r$power)) list(bslib::value_box(title = "Power", value = sprintf("%.0f%%", 100 * r$power),
                                                          theme = if (r$power >= 0.8) "success" else "warning"))
    else if (r$id == "animal") list(
      bslib::value_box(title = "Per group", value = sprintf("%d\u2013%d", r$extra$nmin, r$extra$nmax), theme = "primary"),
      bslib::value_box(title = "Total animals / units", value = sprintf("%d\u2013%d", r$extra$Nmin, r$extra$Nmax)))
    else c(
      lapply(names(r$groups), function(nm) bslib::value_box(title = nm, value = fmt_int(r$groups[[nm]]), theme = "primary")),
      if (length(r$groups) > 1 || is.numeric(r$extra$per_group)) list(bslib::value_box(title = "Total", value = fmt_int(r$total))),
      if ((r$p$dropout %||% 0) > 0) list(bslib::value_box(title = sprintf("Total with %s%% dropout", r$p$dropout), value = fmt_int(r$total_drop))),
      if (!is.null(r$extra$events) && r$id %in% c("survival", "cox", "logistic"))
        list(bslib::value_box(title = if (r$id == "logistic") "Needed in smaller outcome group" else "Events needed",
                              value = fmt_int(r$extra$events), theme = "info")))
    src <- c("arifin_ssc", d$refs)
    shiny::tagList(
      do.call(bslib::layout_columns, Filter(Negate(is.null), boxes)),
      bslib::card(bslib::card_body(shiny::p(class = "pw-power-sentence", r$sentence),
        shiny::tags$button(class = "btn btn-sm btn-outline-secondary", onclick = "pwCopy('pw-power-text')",
                           shiny::icon("copy"), " Copy for protocol / ethics application"),
        shiny::div(id = "pw-power-text", class = "d-none",
                   paste(r$sentence, sprintf("Sample size was calculated with Plotwise following %s.",
                                             if (is.null(d$page)) "standard methods" else "Arifin's sample size calculator"))),
        shiny::tags$details(class = "pw-method mt-2", shiny::tags$summary(shiny::icon("book"), " Method & references"),
          if (!is.null(d$page)) shiny::p(class = "small mt-2", "Formula and rounding follow ",
            shiny::tags$a(href = paste0(SSC_URL, d$page), target = "_blank", "Arifin's online calculator for this design"),
            ", so you can cross-check the result there.")
          else shiny::p(class = "small mt-2", "This design is not part of Arifin's calculator; it uses the methods cited below."),
          ref_list(if (is.null(d$page)) d$refs else src))))
    )
  })

  output$power_curve_ui <- shiny::renderUI({
    r <- power_res()
    if (!is.null(r$error) || is.null(r$curve)) return(NULL)
    bslib::card(bslib::card_header("How power changes with sample size"), shiny::plotOutput("power_curve", height = "320px"))
  })

  output$power_curve <- shiny::renderPlot({
    r <- power_res(); shiny::req(is.null(r$error), r$curve)
    d <- r$curve[is.finite(r$curve$n), ]
    nn <- if (!is.null(r$power)) r$p$n else r$groups[[1]]
    lab <- names(r$groups)[1]
    ggplot2::ggplot(d, ggplot2::aes(n, power)) +
      ggplot2::geom_hline(yintercept = 0.8, linetype = 2, colour = "grey50") +
      ggplot2::geom_line(linewidth = 1, colour = "#2457C5") +
      ggplot2::geom_vline(xintercept = nn, colour = "#D55E00") +
      ggplot2::annotate("label", x = nn, y = 0.1, label = paste("n =", nn), colour = "#D55E00") +
      ggplot2::scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
      ggplot2::coord_cartesian(xlim = c(0, max(nn * 2, stats::quantile(d$n, 0.9, na.rm = TRUE)))) +
      ggplot2::labs(x = paste("Sample size \u2014", tolower(lab)), y = "Power") + ggplot2::theme_classic(base_size = 14)
  }, res = 96)
}

# small helpers for rendering tables/checks -------------------------------------------

knitr_table <- function(df) {
  if (is.null(df) || !nrow(df)) return("<p class='text-muted small'>Nothing to show.</p>")
  esc <- function(x) htmltools::htmlEscape(as.character(x))
  head <- paste0("<tr>", paste0("<th>", esc(names(df)), "</th>", collapse = ""), "</tr>")
  body <- paste0(apply(df, 1, function(r) paste0("<tr>", paste0("<td>", esc(ifelse(is.na(r), "", r)), "</td>", collapse = ""), "</tr>")), collapse = "")
  paste0("<div class='table-responsive'><table class='table table-sm table-hover pw-table'><thead>", head, "</thead><tbody>", body, "</tbody></table></div>")
}

rename_padj <- function(df) {
  names(df)[names(df) == "group1"] <- "Group 1"
  names(df)[names(df) == "group2"] <- "Group 2"
  names(df)[names(df) == "p_adj"] <- "p (adjusted)"
  df
}

checks_ui <- function(ch) {
  if (is.null(ch) || !nrow(ch)) return(NULL)
  icon_for <- c(ok = "circle-check", warn = "circle-exclamation", bad = "circle-xmark")
  shiny::div(class = "pw-checks", shiny::h6("Checks on your data"),
    lapply(seq_len(nrow(ch)), function(i) shiny::div(class = paste("pw-check", ch$status[i]),
      shiny::icon(icon_for[[ch$status[i]]]),
      shiny::div(shiny::strong(ch$check[i]), shiny::span(class = "small text-muted", paste0(" — ", ch$result[i])),
                 shiny::div(class = "small", ch$detail[i])))))
}
