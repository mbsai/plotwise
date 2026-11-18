# Data assistant (interface) -----------------------------------------------------------------------
# Three steps on the Data page: (1) check the columns: types, problem cells and fixes, reshaping;
# (2) choose roles: outcome, predictors, ID, time + event, reference levels; (3) the
# recommendation with its reasons, and "Build this analysis", which loads the matching table
# into the usual Analyze / Graph workflow. The engine is R/dataset.R.

GOAL_FOR_TABLE <- c(column = "compare", nested = "compare", grouped = "twoway", contingency = "association", survival = "km",
                    multivariable = "pca", dataset = "regression_multi")

assistant_server <- function(input, output, session, rv, ctx) {
  as <- shiny::reactiveValues(active = FALSE, raw = NULL, data = NULL, prof = NULL, log = NULL, name = NULL, types = list(), ver = 0)
  close_notif <- function() NULL

  start <- function(d, name, why = NULL) {
    d <- as.data.frame(d, check.names = FALSE, stringsAsFactors = FALSE)
    names(d) <- make.unique(ifelse(is.na(names(d)) | names(d) == "", "Column", names(d)), sep = " ")
    as$raw <- d; as$data <- d; as$name <- name; as$types <- list(); as$active <- TRUE
    as$log <- data.frame(Column = character(), Change = character(), Cells = integer(), stringsAsFactors = FALSE)
    reprofile(); bslib::nav_select("nav", "data")
    pw_log("INFO", "assistant_open", rows = nrow(d), cols = ncol(d), from = why %||% "file")
  }
  reprofile <- function() {
    p <- profile_dataset(as$data)
    for (c in intersect(names(as$types), names(p))) p <- set_column_type(p, as$data, c, as$types[[c]])
    as$prof <- p; as$ver <- as$ver + 1
  }

  # ---- entry points -----------------------------------------------------------------------
  open_blank <- function() { as$active <- TRUE; as$data <- NULL; as$prof <- NULL; as$name <- NULL; bslib::nav_select("nav", "data") }
  shiny::observeEvent(input$dt_use_assistant, open_blank())
  shiny::observeEvent(input$start_assistant, { as$active <- TRUE; as$data <- NULL; as$prof <- NULL; bslib::nav_select("nav", "data") })
  shiny::observeEvent(input$as_example, {
    b <- MASS::birthwt
    start(data.frame(ID = seq_len(nrow(b)), `Low birth weight` = b$low, `Mother's age` = b$age, `Weight (lb)` = b$lwt, Race = b$race,
                     Smoker = b$smoke, `Previous premature labours` = b$ptl, Hypertension = b$ht, `Uterine irritability` = b$ui,
                     `Physician visits` = b$ftv, `Birth weight (g)` = b$bwt, check.names = FALSE), "MASS::birthwt (as coded in the R package)", "example")
  })
  shiny::observeEvent(input$as_file, {
    d <- tryCatch(read_any(input$as_file$datapath, input$as_file$name), error = function(e) {
      shiny::showNotification(paste("Could not read the file:", conditionMessage(e)), type = "error"); NULL })
    shiny::req(d); start(d, input$as_file$name)
  })
  shiny::observeEvent(input$as_from_table, { shiny::req(rv$tbl); start(rv$tbl$data, sprintf("current %s table", TABLE_TYPES[[rv$tbl$type]]$label), "table") })
  shiny::observeEvent(input$as_from_import, { shiny::req(rv$last_import); shiny::removeNotification("as_offer"); start(rv$last_import$data, rv$last_import$name, "import") })
  shiny::observeEvent(input$as_close, { as$active <- FALSE })

  # ---- the card -------------------------------------------------------------------------------
  output$assistant_ui <- shiny::renderUI({
    if (!isTRUE(as$active)) return(NULL)
    head <- bslib::card_header(class = "d-flex align-items-center", shiny::span(shiny::icon("wand-magic-sparkles"), " Data assistant",
                                                                                if (!is.null(as$name)) shiny::span(class = "text-muted small ms-2", as$name)),
                               shiny::actionLink("as_close", shiny::icon("xmark"), class = "ms-auto", title = "Close the assistant"))
    if (is.null(as$data)) return(bslib::card(class = "pw-assistant mb-3", head, bslib::card_body(
      shiny::p("Bring any table with one row per observation (animal, patient, sample) and one column per variable. Numbers and categories can be mixed. Plotwise checks every column, fixes common problems with your OK, and recommends an analysis from the outcome and predictors you choose."),
      shiny::div(class = "d-flex flex-wrap gap-2 align-items-end",
        shiny::fileInput("as_file", "Import a file (CSV / Excel)", accept = c(".csv", ".xlsx", ".xls", ".txt"), width = "320px"),
        shiny::actionButton("as_example", "Try an example (birth weight data)", class = "btn-outline-primary mb-3"),
        if (!is.null(rv$tbl)) shiny::actionButton("as_from_table", "Use my current table", class = "btn-outline-secondary mb-3")))))
    bslib::card(class = "pw-assistant mb-3", head,
      bslib::navset_pill(id = "as_step",
        bslib::nav_panel("1. Columns", value = "cols", shiny::uiOutput("as_cols")),
        bslib::nav_panel("2. Roles", value = "roles", shiny::uiOutput("as_roles")),
        bslib::nav_panel("3. Recommendation", value = "rec", shiny::uiOutput("as_rec"))))
  })

  # ---- step 1: columns ----------------------------------------------------------------------------
  output$as_cols <- shiny::renderUI({
    as$ver; p <- shiny::isolate(as$prof); d <- shiny::isolate(as$data); shiny::req(p)
    tchoices <- stats::setNames(names(COLUMN_TYPES), COLUMN_TYPES)
    rows <- lapply(seq_along(p), function(i) { c <- p[[i]]
      summ <- switch(c$type, number = , count = sprintf("%s to %s", format(signif(c$range[1], 4)), format(signif(c$range[2], 4))),
                     date = sprintf("%s to %s", c$range[1], c$range[2]),
                     category = , binary = , ordinal = paste0(paste(utils::head(c$order %||% c$levels, 6), collapse = if (c$type == "ordinal") " < " else ", "), if (length(c$levels) > 6) ", …" else ""),
                     id = sprintf("%d different", length(unique(stats::na.omit(d[[i]])))), text = "free text (not analysed)", "")
      probs <- lapply(seq_along(c$problems), function(j) { pr <- c$problems[[j]]
        shiny::div(class = "pw-prob",
          shiny::checkboxInput(sprintf("as_fix_%d_%d", i, j), shiny::span(shiny::strong(pr$fix), if (pr$n > 0) sprintf(" (%d cell%s, e.g. %s)", pr$n, if (pr$n == 1) "" else "s", pr$example) else sprintf(" (values: %s)", pr$example)),
                               value = pr$kind != "coded_category", width = "100%"),
          shiny::div(class = "small text-muted", pr$explain),
          if (pr$kind == "censored") shiny::radioButtons(sprintf("as_opt_%d_%d", i, j), NULL, c("Treat as missing" = "missing", "Use half the limit for '<' values" = "half"), inline = TRUE)) })
      shiny::tags$tr(shiny::tags$td(shiny::strong(c$name)),
                     shiny::tags$td(shiny::selectInput(sprintf("as_type_%d", i), NULL, tchoices, selected = c$type, width = "150px")),
                     shiny::tags$td(class = "small", c$missing), shiny::tags$td(class = "small", summ),
                     shiny::tags$td(if (length(probs)) probs else shiny::span(class = "small text-success", shiny::icon("check"), " fine"))) })
    wide <- suggest_long(d, p)
    shiny::tagList(
      if (length(wide)) shiny::div(class = "alert alert-info small py-2 d-flex align-items-center gap-2",
        shiny::icon("table-columns"), shiny::span(sprintf("%s look like the same measurement at different times or conditions (wide layout). Most analyses need them stacked into one column (long layout).", paste(wide, collapse = ", "))),
        shiny::actionButton("as_reshape_suggest", "Stack them", class = "btn-sm btn-primary ms-auto")),
      shiny::div(class = "table-responsive", shiny::tags$table(class = "table table-sm pw-astable align-middle",
        shiny::tags$thead(shiny::tags$tr(lapply(c("Column", "Type", "Missing", "Values", "Problems and fixes"), shiny::tags$th))),
        shiny::tags$tbody(rows))),
      shiny::div(class = "d-flex flex-wrap gap-2",
        shiny::actionButton("as_apply", "Apply fixes and types", class = "btn-primary", icon = shiny::icon("check")),
        shiny::actionButton("as_reshape", "Change layout (long ↔ wide)…", class = "btn-outline-secondary", icon = shiny::icon("right-left")),
        shiny::actionButton("as_next1", "Next: choose roles →", class = "btn-outline-primary ms-auto")),
      if (!is.null(as$log) && nrow(as$log)) shiny::div(class = "mt-3", shiny::strong(class = "small", "Changes made (kept in the analysis record):"),
                                                       shiny::HTML(knitr_table(as$log))))
  })
  shiny::observeEvent(input$as_apply, {
    p <- as$prof; d <- as$data; shiny::req(p)
    fx <- list()
    for (i in seq_along(p)) {
      nt <- input[[sprintf("as_type_%d", i)]]
      if (!is.null(nt) && nt != p[[i]]$type) { as$types[[p[[i]]$name]] <- nt
        as$log <- rbind(as$log, data.frame(Column = p[[i]]$name, Change = sprintf("Type set to %s", COLUMN_TYPES[[nt]]), Cells = 0L)) }
      for (j in seq_along(p[[i]]$problems)) { pr <- p[[i]]$problems[[j]]
        if (pr$kind != "coded_category" && isTRUE(input[[sprintf("as_fix_%d_%d", i, j)]]))
          fx[[length(fx) + 1]] <- data.frame(column = p[[i]]$name, kind = pr$kind, option = input[[sprintf("as_opt_%d_%d", i, j)]] %||% "missing", stringsAsFactors = FALSE)
        if (pr$kind == "coded_category" && isTRUE(input[[sprintf("as_fix_%d_%d", i, j)]]) && is.null(as$types[[p[[i]]$name]])) {
          as$types[[p[[i]]$name]] <- "category"
          as$log <- rbind(as$log, data.frame(Column = p[[i]]$name, Change = "Number codes treated as categories", Cells = 0L)) }
      }
    }
    if (length(fx)) { af <- apply_fixes(d, p, do.call(rbind, fx)); as$data <- af$data; as$log <- rbind(as$log, af$log) }
    reprofile()
    shiny::showNotification(if (length(fx) || length(as$types)) "Changes applied. Check the columns again, then choose roles." else "Nothing to change.", duration = 3)
  })
  shiny::observeEvent(input$as_next1, bslib::nav_select("as_step", "roles"))

  # ---- reshape dialog ---------------------------------------------------------------------------
  reshape_modal <- function(dir = "long", values = NULL) {
    d <- as$data; nm <- names(d)
    shiny::showModal(shiny::modalDialog(title = shiny::span(shiny::icon("right-left"), " Change the data layout"), size = "l", easyClose = TRUE,
      shiny::radioButtons("rs_dir", NULL, c("Wide → long: stack several columns into one" = "long", "Long → wide: spread one column into several" = "wide"), selected = dir, inline = TRUE),
      shiny::conditionalPanel("input.rs_dir == 'long'",
        shiny::p(class = "small text-muted", "Example: Mouse | Day 0 | Day 7 | Day 14  →  Mouse | Day | Weight (one row per mouse and day)."),
        bslib::layout_columns(col_widths = c(6, 6),
          shiny::selectizeInput("rs_value_cols", "Columns to stack", nm, selected = values %||% suggest_long(d, as$prof), multiple = TRUE),
          shiny::selectizeInput("rs_id_cols", "Columns to keep on every row (ID, group...)", nm, selected = setdiff(nm, values %||% suggest_long(d, as$prof)), multiple = TRUE)),
        bslib::layout_columns(col_widths = c(6, 6), shiny::textInput("rs_names_to", "Name for the new label column", "Condition"),
                              shiny::textInput("rs_values_to", "Name for the new value column", "Value"))),
      shiny::conditionalPanel("input.rs_dir == 'wide'",
        shiny::p(class = "small text-muted", "Example: Mouse | Day | Weight  →  Mouse | Day 0 | Day 7 | Day 14 (one row per mouse)."),
        bslib::layout_columns(col_widths = c(4, 4, 4),
          shiny::selectInput("rs_id", "One row per", c("(row number within each label)" = "", nm)),
          shiny::selectInput("rs_names_from", "New columns from", nm), shiny::selectInput("rs_values_from", "Values from", nm, selected = utils::tail(nm, 1))),
        shiny::radioButtons("rs_summarise", "If a cell gets several values", c("Stop and tell me" = "none", "Average them" = "mean", "Use the median" = "median"), inline = TRUE)),
      shiny::h6("Preview"), shiny::uiOutput("rs_preview"),
      footer = shiny::tagList(shiny::modalButton("Cancel"), shiny::actionButton("rs_apply", "Change layout", class = "btn-primary"))))
  }
  rs_result <- shiny::reactive({
    d <- as$data; shiny::req(d, input$rs_dir)
    tryCatch(if (input$rs_dir == "long") reshape_to_long(d, input$rs_id_cols %||% character(), input$rs_value_cols, input$rs_names_to %||% "Condition", input$rs_values_to %||% "Value")
             else reshape_to_wide(d, if (nzchar(input$rs_id %||% "")) input$rs_id else NULL, input$rs_names_from, input$rs_values_from, input$rs_summarise %||% "none"),
             error = function(e) structure(list(msg = conditionMessage(e)), class = "rs_err"))
  })
  output$rs_preview <- shiny::renderUI({
    r <- rs_result(); if (inherits(r, "rs_err")) return(shiny::div(class = "alert alert-warning small", r$msg))
    shiny::tagList(shiny::p(class = "small text-muted", sprintf("%d rows × %d columns (now %d × %d).", nrow(r), ncol(r), nrow(as$data), ncol(as$data))),
                   shiny::HTML(knitr_table(utils::head(r, 8))))
  })
  shiny::observeEvent(input$as_reshape, reshape_modal("long"))
  shiny::observeEvent(input$as_reshape_suggest, reshape_modal("long", suggest_long(as$data, as$prof)))
  shiny::observeEvent(input$rs_apply, {
    r <- rs_result(); if (inherits(r, "rs_err")) { shiny::showNotification(r$msg, type = "warning"); return() }
    msg <- if (input$rs_dir == "long") sprintf("Reshaped wide → long: %s stacked into '%s' / '%s'", paste(input$rs_value_cols, collapse = ", "), input$rs_names_to, input$rs_values_to)
           else sprintf("Reshaped long → wide: one column per '%s'%s", input$rs_names_from, if (isTRUE(attr(r, "averaged") > 0)) sprintf(" (%d duplicate cells averaged)", attr(r, "averaged")) else "")
    as$log <- rbind(as$log, data.frame(Column = "(table)", Change = msg, Cells = nrow(r)))
    as$data <- as.data.frame(r, check.names = FALSE); as$types <- list(); reprofile(); shiny::removeModal()
    pw_log("INFO", "assistant_reshape", dir = input$rs_dir)
  })

  # ---- step 2: roles ------------------------------------------------------------------------------
  output$as_roles <- shiny::renderUI({
    as$ver; p <- shiny::isolate(as$prof); shiny::req(p)
    nm <- names(p); ty <- vapply(p, `[[`, "", "type")
    usable <- nm[!ty %in% c("text", "empty", "date")]
    out_guess <- c(nm[grepl("outcome|response|result|weight|yield|score|level|concentration|survival|status", tolower(nm)) & ty %in% c("number", "count", "binary", "ordinal")], "")[1]
    shiny::tagList(
      shiny::p(class = "small text-muted", "The outcome is what you measured and want to explain or compare. Predictors are what might affect it (groups, treatments, other measurements). The ID says which rows belong to the same animal, patient or sample."),
      bslib::layout_columns(col_widths = c(4, 5, 3),
        shiny::selectInput("as_outcome", "Outcome", c("(none: explore patterns)" = "", usable[ty[usable] != "id"]), selected = out_guess),
        shiny::selectizeInput("as_predictors", "Predictor(s)", usable[ty[usable] != "id"], multiple = TRUE),
        shiny::selectInput("as_id", "ID (optional)", c("(none)" = "", nm[ty %in% c("id", "category", "number", "count")]), selected = c(nm[ty == "id"], "")[1])),
      bslib::accordion(open = FALSE, bslib::accordion_panel("Time-to-event data (survival)", icon = shiny::icon("clock"),
        bslib::layout_columns(col_widths = c(6, 6),
          shiny::selectInput("as_time", "Time column", c("(none)" = "", nm[ty %in% c("number", "count")])),
          shiny::selectInput("as_event", "Event column (1 = happened, 0 = censored)", c("(none)" = "", nm[ty %in% c("binary", "number", "count")]))))),
      shiny::uiOutput("as_refs"),
      shiny::actionButton("as_next2", "Next: recommendation →", class = "btn-outline-primary mt-2"))
  })
  output$as_refs <- shiny::renderUI({
    p <- as$prof; shiny::req(p); d <- as$data
    cats <- Filter(function(c) c %in% names(p) && p[[c]]$type %in% c("category", "binary", "ordinal"), c(input$as_predictors %||% character()))
    yb <- if (nzchar(input$as_outcome %||% "") && p[[input$as_outcome]]$type == "binary") input$as_outcome
    if (!length(cats) && is.null(yb)) return(NULL)
    lv <- function(c) { v <- trimws(as.character(d[[c]])); u <- unique(v[!is.na(v) & v != ""])
      n <- suppressWarnings(as.numeric(u)); if (length(u) && all(!is.na(n))) u[order(n)] else u }
    shiny::div(class = "pw-design mt-2",
      shiny::strong(class = "small", "Reference levels (the baseline other categories are compared with)"),
      bslib::layout_column_wrap(width = "220px",
        !!!lapply(cats, function(c) shiny::selectInput(paste0("as_ref_", make.names(c)), c, lv(c), selected = guess_reference(lv(c)))),
        if (!is.null(yb)) shiny::selectInput(paste0("as_ref_", make.names(yb)), sprintf("%s: which value is the event?", yb), lv(yb),
                                             selected = setdiff(lv(yb), guess_reference(lv(yb)))[1])))
  })
  roles <- shiny::reactive({
    p <- as$prof; shiny::req(p)
    preds <- setdiff(input$as_predictors %||% character(), input$as_outcome)
    refs <- list()
    for (c in c(preds, input$as_outcome)) { v <- input[[paste0("as_ref_", make.names(c))]]; if (!is.null(v)) refs[[c]] <- v }
    list(outcome = if (nzchar(input$as_outcome %||% "")) input$as_outcome else NULL, predictors = preds,
         id = if (nzchar(input$as_id %||% "")) input$as_id else NULL,
         time = if (nzchar(input$as_time %||% "")) input$as_time else NULL, event = if (nzchar(input$as_event %||% "")) input$as_event else NULL,
         reference = refs)
  })
  shiny::observeEvent(input$as_next2, bslib::nav_select("as_step", "rec"))

  # ---- step 3: recommendation ------------------------------------------------------------------
  rec <- shiny::reactive({ shiny::req(as$prof); tryCatch(recommend_dataset(as$data, as$prof, roles()), error = function(e) list(key = "none", title = "Cannot recommend", reasons = conditionMessage(e), ready = FALSE)) })
  output$as_rec <- shiny::renderUI({
    r <- rec()
    shiny::tagList(
      shiny::div(class = "pw-reco", shiny::icon(if (isTRUE(r$ready)) "circle-check" else "circle-info"), " ", shiny::strong(r$title)),
      shiny::tags$ul(class = "pw-reasons", lapply(Filter(Negate(is.null), r$reasons), shiny::tags$li)),
      if (isTRUE(r$ready)) shiny::div(class = "small text-muted mb-2", sprintf("Plotwise will build a %s table and open the Analyze page.", TABLE_TYPES[[r$table_type]]$label)),
      shiny::div(class = "d-flex flex-wrap gap-2",
        if (isTRUE(r$ready)) shiny::actionButton("as_build", "Build this analysis", class = "btn-primary", icon = shiny::icon("play")),
        lapply(seq_along(r$alternatives), function(k) shiny::actionButton(paste0("as_alt_", k), paste("Instead:", r$alternatives[[k]]$title), class = "btn-outline-secondary"))),
      shiny::uiOutput("as_dead_hint"))
  })
  build <- function(r) {
    ro <- roles(); tb <- build_from_dataset(as$data, as$prof, ro, r)
    if (is.null(tb)) { shiny::showNotification("This combination cannot be built yet.", type = "warning"); return() }
    tb$prep_log <- as$log
    goal <- if (r$key == "roc") "roc" else if (r$key == "xy") (if (identical(r$test, "spearman")) "correlation" else "regression") else if (r$key == "describe") "describe" else GOAL_FOR_TABLE[[tb$type]]
    graph <- switch(tb$type, nested = "superplot", dataset = "forest", NULL)
    ctx$load_table(tb, popup = FALSE, goal = goal, graph = if (r$key == "roc") "roc" else graph)
    if (!is.null(r$test) && !is.na(r$test)) rv$preset_test <- r$test
    as$active <- FALSE
    bslib::nav_select("nav", "analyze")
    pw_log("INFO", "assistant_build", key = r$key, table = tb$type)
    shiny::showNotification(sprintf("Built a %s table (%s). Check the recommendation and click 'Run analysis'.", TABLE_TYPES[[tb$type]]$label, r$title), duration = 6)
  }
  shiny::observeEvent(input$as_build, build(rec()))
  lapply(1:3, function(k) shiny::observeEvent(input[[paste0("as_alt_", k)]], {
    r <- rec(); a <- r$alternatives[[k]]; shiny::req(a)
    build(utils::modifyList(r, a))
  }))

  # offer the assistant after a multi-column import on the Data page
  list(offer = function(d, name) {
    if (ncol(d) < 3) return(invisible())
    rv$last_import <- list(data = d, name = name)
    shiny::showNotification(id = "as_offer", duration = 12, shiny::span("This file has ", ncol(d), " columns. ",
      shiny::actionLink("as_from_import", "Open it in the data assistant"), " to check its columns and get a recommended analysis."))
  })
}
