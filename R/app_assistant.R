# Data assistant (interface) -----------------------------------------------------------------------
# Steps on the Data page: (0) clean the data (R/cleaning.R); (1) check the columns: types, problem cells and fixes, reshaping;
# (2) choose roles: outcome, predictors, ID, time + event, reference levels; (3) the
# recommendation with its reasons, and "Build this analysis", which loads the matching table
# into the usual Analyze / Graph workflow. The engine is R/dataset.R.

GOAL_FOR_TABLE <- c(column = "compare", nested = "compare", grouped = "twoway", contingency = "association", survival = "km",
                    multivariable = "pca", dataset = "regression_multi")

assistant_server <- function(input, output, session, rv, ctx) {
  as <- shiny::reactiveValues(active = FALSE, raw = NULL, data = NULL, prof = NULL, log = NULL, name = NULL, types = list(), ver = 0,
                              code = character(), from = NULL, check = NULL)
  close_notif <- function() NULL

  start <- function(d, name, why = NULL) {
    d <- as.data.frame(d, check.names = FALSE, stringsAsFactors = FALSE)
    names(d) <- make.unique(ifelse(is.na(names(d)) | names(d) == "", "Column", names(d)), sep = " ")
    as$raw <- d; as$data <- d; as$name <- name; as$types <- list(); as$active <- TRUE; as$code <- character(); as$from <- why %||% "file"; as$check <- NULL
    as$log <- data.frame(Column = character(), Change = character(), Cells = integer(), stringsAsFactors = FALSE)
    reprofile(); bslib::nav_select("nav", "data")
    pw_log("INFO", "assistant_open", rows = nrow(d), cols = ncol(d), from = why %||% "file")
  }
  id_cols_of <- function() { p <- shiny::isolate(as$prof); if (is.null(p)) character() else names(p)[vapply(p, function(c) identical(c$type, "id"), TRUE)] }
  reprofile <- function() {
    p <- profile_dataset(as$data)
    for (c in intersect(names(as$types), names(p))) p <- set_column_type(p, as$data, c, as$types[[c]])
    as$prof <- p; as$ver <- as$ver + 1
  }

  # ---- entry points -----------------------------------------------------------------------
  open_blank <- function() { as$active <- TRUE; as$data <- NULL; as$prof <- NULL; as$name <- NULL; bslib::nav_select("nav", "data") }
  shiny::observeEvent(input$dt_use_assistant, open_blank())
  shiny::observeEvent(input$start_assistant, open_blank())
  shiny::observeEvent(input$start_assistant_quick, open_blank())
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
  # Data page toolbar: the current table in the assistant, optionally straight into the layout dialog
  from_table <- function() {
    if (is.null(rv$tbl)) { open_blank(); return(FALSE) }
    start(rv$tbl$data, sprintf("current %s table", TABLE_TYPES[[rv$tbl$type]]$label), "table"); TRUE
  }
  shiny::observeEvent(input$data_assistant, from_table())
  shiny::observeEvent(input$data_clean, { if (from_table()) shiny::updateTabsetPanel(session, "as_step", selected = "clean") else
    shiny::showNotification("Enter or import data first, or import a file in the assistant.", type = "warning") })
  shiny::observeEvent(input$data_reshape, {
    if (!from_table()) { shiny::showNotification("Enter or import data first (or import a file in the assistant), then change its layout.", type = "warning"); return() }
    nums <- names(as$prof)[vapply(as$prof, function(c) c$type %in% c("number", "count"), TRUE)]
    if (rv$tbl$type == "column") return(reshape_modal("long", nums, "Group", "Value"))   # every column is a group
    sg <- suggest_long(as$data, as$prof); if (!length(sg)) sg <- nums
    reshape_modal("long", if (length(sg) >= 2) sg)
  })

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
      bslib::navset_pill(id = "as_step", selected = shiny::isolate(input$as_step) %||% "clean",
        bslib::nav_panel("1. Clean", value = "clean", shiny::uiOutput("as_clean")),
        bslib::nav_panel("2. Columns", value = "cols", shiny::uiOutput("as_cols")),
        bslib::nav_panel("3. Roles", value = "roles", shiny::uiOutput("as_roles")),
        bslib::nav_panel("4. Recommendation", value = "rec", shiny::uiOutput("as_rec"))))
  })

  # ---- step 0: cleaning ----------------------------------------------------------------------------
  CLEAN_ORDER <- c("empty", "names", "squish", "na_codes", "categories", "fill_down", "excel_dates", "text_dates", "time_units", "dupes", "constant", "drop_na")
  output$as_clean <- shiny::renderUI({
    as$ver; d <- shiny::isolate(as$data); shiny::req(d)
    sc <- tryCatch(clean_scan(d), error = function(e) NULL); shiny::req(sc)
    nm <- names(d); tc <- text_cols(d)
    found <- function(txt, n) shiny::span(class = if (n > 0) "pw-found" else "text-muted", txt)
    item <- function(id, label, finding, checked, ...) shiny::div(class = "pw-clean-item",
      shiny::checkboxInput(paste0("cl_", id), shiny::span(shiny::strong(label), " ", finding), value = checked, width = "100%"),
      shiny::conditionalPanel(sprintf("input.cl_%s", id), shiny::div(class = "pw-clean-opts", ...)))
    merges <- sc$categories
    shiny::tagList(
      shiny::p(class = "small text-muted", "Tick the steps to apply, then 'Apply cleaning'. Plotwise checked the table first: what it found is shown next to each step. Every change is logged, kept in the analysis record, and can be downloaded as an R script that repeats it on the original data."),
      item("empty", "Remove empty rows and columns", found(sprintf("(%d empty row%s, %d empty column%s)", sc$empty_rows, if (sc$empty_rows == 1) "" else "s", length(sc$empty_cols), if (length(sc$empty_cols) == 1) "" else "s"),
           sc$empty_rows + length(sc$empty_cols)), sc$empty_rows + length(sc$empty_cols) > 0,
           shiny::p(class = "small text-muted mb-0", "Cells with only spaces count as empty.")),
      item("names", "Clean column names", found(sprintf("(%d with extra spaces or repeated)", sc$names_messy), sc$names_messy), sc$names_messy > 0,
           shiny::selectInput("cl_names_style", NULL, CLEAN_NAME_STYLES, width = "100%"),
           shiny::p(class = "small text-muted mb-0", "Column names become axis titles, so 'Tidy only' is usually best. The other styles (they need the R package janitor) drop symbols such as brackets and %.")),
      item("squish", "Remove extra spaces in text cells", found(sprintf("(%d cell%s)", sc$spaces, if (sc$spaces == 1) "" else "s"), sc$spaces), sc$spaces > 0,
           shiny::p(class = "small text-muted mb-0", "' Male' and 'Male ' become 'Male'.",
                    if (length(sc$free_text)) sprintf(" Free-text columns (%s) keep their line breaks; only repeated spaces are removed.", paste(sc$free_text, collapse = ", ")))),
      item("na_codes", "Treat codes as missing values", found(if (length(sc$codes)) sprintf("(possible codes: %s)", paste(unique(unlist(sc$codes)), collapse = ", ")) else "(none spotted)", length(sc$codes)), FALSE,
           shiny::textInput("cl_na_values", "Codes (comma-separated)", paste(unique(unlist(sc$codes)), collapse = ", "), placeholder = "e.g. -99, 999, ."),
           shiny::selectizeInput("cl_na_cols", "Only in these columns (empty = all)", nm, selected = names(sc$codes), multiple = TRUE),
           shiny::p(class = "small text-muted mb-0", "Check first: a value such as 999 may be a real measurement in some columns.")),
      item("categories", "Make category spellings consistent", found(if (length(merges)) sprintf("(%s)", paste(sprintf("%s: %s", names(merges), vapply(merges, function(m) paste(sprintf("'%s'", c(m$from, unique(m$to))), collapse = " / "), "")), collapse = "; ")) else "(none found)", length(merges)),
           length(merges) > 0,
           shiny::selectizeInput("cl_cat_cols", "Columns", setdiff(tc, sc$free_text), selected = names(merges), multiple = TRUE),
           shiny::radioButtons("cl_cat_target", "Merge into", c("The most common spelling" = "common", "Capitalised (Male)" = "sentence",
                                                               "lower case (male)" = "lower", "UPPER CASE (MALE)" = "upper"), inline = TRUE),
           shiny::p(class = "small text-muted mb-0", "Spellings that differ only in capitals or spaces are merged into the most common one. Typos with other letters ('Contrl') are not changed: see 'Count the values' below.")),
      item("fill_down", "Fill blank cells with the value above", found(if (length(sc$blanks_below)) sprintf("(gaps in: %s)", paste(sc$blanks_below, collapse = ", ")) else "", length(sc$blanks_below)), FALSE,
           shiny::selectizeInput("cl_fill_cols", "Columns", nm, selected = sc$blanks_below, multiple = TRUE),
           shiny::p(class = "small text-muted mb-0", "For group labels written once per block, as in merged Excel cells. Do not use it for measurements: a missing value would be copied from the row above.")),
      item("excel_dates", "Convert Excel date numbers to dates", found(if (length(sc$excel_dates)) sprintf("(looks like dates: %s)", paste(sc$excel_dates, collapse = ", ")) else "", length(sc$excel_dates)), FALSE,
           shiny::selectizeInput("cl_date_cols", "Columns", nm, selected = sc$excel_dates, multiple = TRUE),
           shiny::p(class = "small text-muted mb-0", "Excel stores 1 Jan 2023 as 44927.")),
      item("text_dates", "Convert text to dates", found(if (length(sc$text_dates)) sprintf("(looks like dates: %s)", paste(sc$text_dates, collapse = ", ")) else "", length(sc$text_dates)), length(sc$text_dates) > 0,
           shiny::selectizeInput("cl_tdate_cols", "Columns", tc, selected = sc$text_dates, multiple = TRUE),
           shiny::radioButtons("cl_tdate_order", "Dates are written", c("Day, month, year (12-09-2023, 12-Sep-23)" = "dmy", "Month, day, year (09/12/2023)" = "mdy",
                                                                     "Year, month, day (2023-09-12)" = "ymd"), inline = FALSE),
           shiny::p(class = "small text-muted mb-0", "Cells that cannot be read as a date become missing and are counted in the log (needs the R package lubridate).")),
      { tcols <- time_like_cols(list(type = "dataset", data = d)); u0 <- if (length(tcols)) guess_time_unit(tcols[1]) else NA
        item("time_units", "Convert time units (e.g. days to months)", found(if (length(tcols)) sprintf("(time columns: %s)", paste(tcols, collapse = ", ")) else "", length(tcols)), FALSE,
           shiny::selectizeInput("cl_tu_cols", "Columns", nm, selected = tcols[1], multiple = TRUE),
           shiny::fluidRow(shiny::column(6, shiny::selectInput("cl_tu_from", "From", TIME_UNIT_LABELS_CHOICES, selected = if (is.na(u0)) "days" else u0)),
                           shiny::column(6, shiny::selectInput("cl_tu_to", "To", TIME_UNIT_LABELS_CHOICES, selected = if (identical(u0, "months")) "years" else "months"))),
           shiny::radioButtons("cl_tu_mode", NULL, c("Add a new column (keep the original)" = "add", "Replace the original column" = "replace"), inline = TRUE),
           shiny::p(class = "small text-muted mb-0", "1 month = 30.4375 days and 1 year = 365.25 days (average calendar lengths; a Plotwise convention). Adding a new column keeps the original for checking.")) },
      item("dupes", "Remove duplicate rows", found(sprintf("(%d row%s identical to an earlier one)", sc$dup_rows, if (sc$dup_rows == 1) "" else "s"), sc$dup_rows), FALSE,
           shiny::selectizeInput("cl_dup_cols", "Rows count as duplicates when these columns match (empty = every column)", nm, multiple = TRUE),
           shiny::actionLink("cl_show_dupes", "Show the duplicates"),
           shiny::p(class = "small text-muted mb-0", "The first copy is kept. Identical values are not always errors: two animals can weigh the same.")),
      item("constant", "Remove columns with only one value", found(if (length(sc$constant)) sprintf("(%s)", paste(sc$constant, collapse = ", ")) else "", length(sc$constant)), FALSE,
           shiny::p(class = "small text-muted mb-0", "A column with the same value in every row cannot explain anything.")),
      item("drop_na", "Remove rows with a missing value in", found("", 0), FALSE,
           shiny::selectizeInput("cl_dropna_cols", "Columns", nm, multiple = TRUE),
           shiny::p(class = "small text-muted mb-0", "Analyses already leave out missing values where they occur; remove rows only if they should not be used at all.")),
      shiny::div(class = "d-flex flex-wrap gap-2 mt-2",
        shiny::actionButton("cl_apply", "Apply cleaning", class = "btn-primary", icon = shiny::icon("broom")),
        shiny::downloadButton("cl_script", "Cleaning script (R)", class = "btn-outline-secondary"),
        shiny::actionButton("cl_reset", "Start again from the original data", class = "btn-outline-secondary", icon = shiny::icon("rotate-left")),
        if (identical(as$from, "table") && !is.null(rv$tbl)) shiny::actionButton("cl_back", sprintf("Use the cleaned data in my %s table", TABLE_TYPES[[rv$tbl$type]]$label), class = "btn-outline-primary"),
        shiny::actionButton("cl_next", "Next: check columns \u2192", class = "btn-outline-primary ms-auto")),
      shiny::p(class = "small text-muted mt-1 mb-0", shiny::icon("lock"), " The cleaning script contains your original data, so it runs on its own. Store and share it like the original file (e.g. patient records)."),
      shiny::div(class = "mt-3", shiny::strong(class = "small", "Count the values in a column: spot typos and rare categories"),
        shiny::div(class = "d-flex gap-2 align-items-start mt-1", shiny::selectInput("cl_tabyl_col", NULL, nm, selected = c(tc, nm)[1], width = "260px"),
                   shiny::uiOutput("cl_tabyl"))),
      if (!is.null(as$log) && nrow(as$log)) shiny::div(class = "mt-3", shiny::strong(class = "small", "Changes made (kept in the analysis record):"), shiny::HTML(knitr_table(as$log))),
      transform_check_ui(as$check, "Checks on the last change"),
      decision_topics_ui())
  })
  output$cl_tabyl <- shiny::renderUI({
    d <- as$data; c <- input$cl_tabyl_col; shiny::req(d, c %in% names(d))
    t <- pw_value_counts(d[[c]])
    t$percent <- sprintf("%.1f%%", 100 * t$percent); if ("valid_percent" %in% names(t)) t$valid_percent <- ifelse(is.na(t$valid_percent), "", sprintf("%.1f%%", 100 * t$valid_percent))
    t <- t[order(-t$n), , drop = FALSE]; more <- nrow(t) - 15
    shiny::div(class = "pw-tabyl", shiny::HTML(knitr_table(utils::head(t, 15))), if (more > 0) shiny::span(class = "small text-muted", sprintf("\u2026 and %d more values", more)))
  })
  shiny::observeEvent(input$cl_show_dupes, {
    d <- as$data; keys <- input$cl_dup_cols %||% character()
    dd <- tryCatch(pw_dupes(d, if (length(keys)) intersect(keys, names(d)) else names(d)), error = function(e) NULL)
    shiny::showModal(shiny::modalDialog(title = "Duplicate rows", easyClose = TRUE, size = "l",
      if (is.null(dd) || !nrow(dd)) shiny::p("No duplicates.") else shiny::tagList(shiny::p(class = "small text-muted", sprintf("%d rows in %d groups; dupe_count = copies of that row.", nrow(dd), nrow(unique(dd[setdiff(names(dd), "dupe_count")])))),
                                                                          shiny::div(class = "table-responsive", shiny::HTML(knitr_table(utils::head(dd, 60)))))))
  })
  shiny::observeEvent(input$cl_apply, {
    d <- as$data; shiny::req(d); d0 <- d
    opts <- list(empty = list(step = "empty"), names = list(step = "names", style = input$cl_names_style %||% "tidy"), squish = list(step = "squish"),
                 na_codes = list(step = "na_codes", codes = input$cl_na_values %||% "", columns = input$cl_na_cols), categories = list(step = "categories", columns = input$cl_cat_cols, target = input$cl_cat_target %||% "common"),
                 fill_down = list(step = "fill_down", columns = input$cl_fill_cols), excel_dates = list(step = "excel_dates", columns = input$cl_date_cols),
                 text_dates = list(step = "text_dates", columns = input$cl_tdate_cols, order = input$cl_tdate_order %||% "dmy"),
                 time_units = list(step = "time_units", columns = input$cl_tu_cols, from = input$cl_tu_from %||% "days", to = input$cl_tu_to %||% "months", mode = input$cl_tu_mode %||% "add"),
                 dupes = list(step = "dupes", columns = input$cl_dup_cols), constant = list(step = "constant"), drop_na = list(step = "drop_na", columns = input$cl_dropna_cols))
    todo <- CLEAN_ORDER[vapply(CLEAN_ORDER, function(id) isTRUE(input[[paste0("cl_", id)]]), TRUE)]
    if (!length(todo)) { shiny::showNotification("Tick at least one step.", type = "warning"); return() }
    res <- tryCatch({ log <- NULL; code <- character()
      for (id in todo) { r <- clean_step(d, opts[[id]]); d <- r$data; log <- rbind(log, r$log); code <- c(code, r$code) }
      list(d = d, log = log, code = code) }, error = function(e) { pw_log_error(e, "clean_failed", steps = paste(todo, collapse = "+"))
        shiny::showNotification(paste("Cleaning failed:", conditionMessage(e), paste(deparse(conditionCall(e)), collapse = " ")), type = "error"); NULL })
    shiny::req(res)
    as$check <- tryCatch(transform_check(d0, res$d, "clean", id_cols = id_cols_of()), error = function(e) NULL)
    as$data <- res$d; as$log <- rbind(as$log, res$log); as$code <- c(as$code, res$code); as$types <- as$types[intersect(names(as$types), names(res$d))]
    reprofile(); pw_log("INFO", "clean_apply", steps = paste(todo, collapse = "+"))
    shiny::showNotification(sprintf("Cleaning applied: %d step%s, %d row%s \u00D7 %d column%s now.", length(todo), if (length(todo) == 1) "" else "s",
                                    nrow(res$d), if (nrow(res$d) == 1) "" else "s", ncol(res$d), if (ncol(res$d) == 1) "" else "s"), duration = 5)
  })
  shiny::observeEvent(input$cl_reset, {
    shiny::req(as$raw); as$data <- as$raw; as$types <- list(); as$code <- character(); as$check <- NULL
    as$log <- data.frame(Column = character(), Change = character(), Cells = integer(), stringsAsFactors = FALSE); reprofile()
    shiny::showNotification("Back to the original data; all changes undone.", duration = 4)
  })
  shiny::observeEvent(input$cl_next, bslib::nav_select("as_step", "cols"))
  shiny::observeEvent(input$cl_back, {
    shiny::req(as$data, rv$tbl)
    ctx$replace_data(as$data, as$log)
    as$active <- FALSE
    shiny::showNotification("The cleaned data are now in your table (Undo is available).", duration = 5)
  })
  output$cl_script <- shiny::downloadHandler(filename = function() "plotwise_cleaning.R", content = function(file) {
    writeLines(cleaning_script(as$raw, as$code,
      as$name %||% "original data"), file)
  })

  # ---- step 1: columns ----------------------------------------------------------------------------
  output$as_cols <- shiny::renderUI({
    as$ver; p <- shiny::isolate(as$prof); d <- shiny::isolate(as$data); shiny::req(p)
    tchoices <- stats::setNames(names(COLUMN_TYPES), COLUMN_TYPES)
    rows <- lapply(seq_along(p), function(i) { c <- p[[i]]
      summ <- switch(c$type, number = , count = sprintf("%s to %s", format(signif(c$range[1], 4)), format(signif(c$range[2], 4))),
                     date = sprintf("%s to %s", c$range[1], c$range[2]),
                     category = , binary = , ordinal = paste0(paste(utils::head(c$order %||% c$levels, 6), collapse = if (c$type == "ordinal") " < " else ", "), if (length(c$levels) > 6) ", \u2026" else ""),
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
        shiny::actionButton("as_reshape", "Change layout (long \u2194 wide)\u2026", class = "btn-outline-secondary", icon = shiny::icon("right-left")),
        shiny::actionButton("as_next1", "Next: choose roles \u2192", class = "btn-outline-primary ms-auto")),
      if (!is.null(as$log) && nrow(as$log)) shiny::div(class = "mt-3", shiny::strong(class = "small", "Changes made (kept in the analysis record):"),
                                                       shiny::HTML(knitr_table(as$log))),
      transform_check_ui(as$check, "Checks on the last change"))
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
    n0 <- nrow(as$log)
    if (length(fx)) { af <- apply_fixes(d, p, do.call(rbind, fx)); as$data <- af$data; as$log <- rbind(as$log, af$log)
                      as$check <- tryCatch(transform_check(d, af$data, "clean", id_cols = id_cols_of()), error = function(e) NULL) }
    if (nrow(as$log) > n0) as$code <- c(as$code, paste0("# Done in Plotwise (Columns step), not scripted: ", as$log$Column[(n0 + 1):nrow(as$log)], ": ", as$log$Change[(n0 + 1):nrow(as$log)]))
    reprofile()
    shiny::showNotification(if (length(fx) || length(as$types)) "Changes applied. Check the columns again, then choose roles." else "Nothing to change.", duration = 3)
  })
  shiny::observeEvent(input$as_next1, bslib::nav_select("as_step", "roles"))

  # ---- reshape dialog ---------------------------------------------------------------------------
  reshape_modal <- function(dir = "long", values = NULL, names_to = "Condition", values_to = "Value") {
    d <- as$data; nm <- names(d)
    shiny::showModal(shiny::modalDialog(title = shiny::span(shiny::icon("right-left"), " Change the data layout"), size = "l", easyClose = TRUE,
      shiny::radioButtons("rs_dir", NULL, c("Wide \u2192 long: stack several columns into one" = "long", "Long \u2192 wide: spread one column into several" = "wide"), selected = dir, inline = TRUE),
      shiny::conditionalPanel("input.rs_dir == 'long'",
        shiny::p(class = "small text-muted", "Example: Mouse | Day 0 | Day 7 | Day 14  \u2192  Mouse | Day | Weight (one row per mouse and day)."),
        bslib::layout_columns(col_widths = c(6, 6),
          shiny::selectizeInput("rs_value_cols", "Columns to stack", nm, selected = values %||% suggest_long(d, as$prof), multiple = TRUE),
          shiny::selectizeInput("rs_id_cols", "Columns to keep on every row (ID, group...)", nm, selected = setdiff(nm, values %||% suggest_long(d, as$prof)), multiple = TRUE)),
        bslib::layout_columns(col_widths = c(6, 6), shiny::textInput("rs_names_to", "Name for the new label column", names_to),
                              shiny::textInput("rs_values_to", "Name for the new value column", values_to))),
      shiny::conditionalPanel("input.rs_dir == 'wide'",
        shiny::p(class = "small text-muted", "Example: Mouse | Day | Weight  \u2192  Mouse | Day 0 | Day 7 | Day 14 (one row per mouse)."),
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
  rs_check <- shiny::reactive({
    r <- rs_result(); if (inherits(r, "rs_err")) return(NULL)
    ids <- id_cols_of()
    tryCatch(if (input$rs_dir == "long") transform_check(as$data, r, "long", id_cols = intersect(ids, input$rs_id_cols %||% character()),
                                                         value_cols = input$rs_value_cols, values_to = input$rs_values_to %||% "Value", names_to = input$rs_names_to %||% "Condition")
             else transform_check(as$data, r, "wide", id_cols = if (nzchar(input$rs_id %||% "")) input$rs_id else character(),
                                  values_from = input$rs_values_from, names_from = input$rs_names_from), error = function(e) NULL)
  })
  output$rs_preview <- shiny::renderUI({
    r <- rs_result(); if (inherits(r, "rs_err")) return(shiny::div(class = "alert alert-warning small", r$msg))
    shiny::tagList(shiny::p(class = "small text-muted", sprintf("%d rows \u00d7 %d columns (now %d \u00d7 %d).", nrow(r), ncol(r), nrow(as$data), ncol(as$data))),
                   shiny::HTML(knitr_table(utils::head(r, 8))), transform_check_ui(rs_check(), "Checks before you apply"),
                   if (identical(input$rs_dir, "wide") && !identical(input$rs_summarise %||% "none", "none")) decision_topic_ui("replicates"))
  })
  shiny::observeEvent(input$as_reshape, reshape_modal("long"))
  shiny::observeEvent(input$as_reshape_suggest, reshape_modal("long", suggest_long(as$data, as$prof)))
  shiny::observeEvent(input$rs_apply, {
    r <- rs_result(); if (inherits(r, "rs_err")) { shiny::showNotification(r$msg, type = "warning"); return() }
    msg <- if (input$rs_dir == "long") sprintf("Reshaped wide \u2192 long: %s stacked into '%s' / '%s'", paste(input$rs_value_cols, collapse = ", "), input$rs_names_to, input$rs_values_to)
           else sprintf("Reshaped long \u2192 wide: one column per '%s'%s", input$rs_names_from, if (isTRUE(attr(r, "averaged") > 0)) sprintf(" (%d duplicate cells averaged)", attr(r, "averaged")) else "")
    as$log <- rbind(as$log, data.frame(Column = "(table)", Change = msg, Cells = nrow(r)))
    as$code <- c(as$code, paste("# Done in Plotwise, not scripted:", msg))
    as$check <- rs_check()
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
      shiny::actionButton("as_next2", "Next: recommendation \u2192", class = "btn-outline-primary mt-2"))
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
    goal <- if (r$key == "roc") "roc" else if (r$key == "roc_compare") "roc_compare" else if (r$key == "xy") (if (identical(r$test, "spearman")) "correlation" else "regression") else if (r$key == "describe") "describe" else GOAL_FOR_TABLE[[tb$type]]
    graph <- switch(tb$type, nested = "superplot", dataset = "forest", NULL)
    ctx$load_table(tb, popup = FALSE, goal = goal, graph = if (r$key == "roc") "roc" else if (r$key == "roc_compare") "roc_compare" else if (r$key == "twoway_rm") "rm_spaghetti" else graph)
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

# ---- integrity checks and decision topics (UI helpers) ----------------------------------------
# Table of transform_check() results with status icons and notes
transform_check_ui <- function(chk, title = "What changed") {
  if (is.null(chk)) return(NULL)
  ic <- function(s) switch(s, ok = shiny::icon("circle-check", class = "text-success"), warn = shiny::icon("triangle-exclamation", class = "text-warning"),
                           shiny::icon("circle-info", class = "text-muted"))
  t <- chk$table
  shiny::div(class = paste("pw-integrity mt-2", if (chk$status == "warn") "pw-integrity-warn"),
    shiny::strong(class = "small", shiny::icon("scale-balanced"), " ", title),
    shiny::tags$table(class = "table table-sm small mb-1 mt-1",
      shiny::tags$thead(shiny::tags$tr(lapply(c("", "Check", "Before", "After", ""), shiny::tags$th))),
      shiny::tags$tbody(lapply(seq_len(nrow(t)), function(i) shiny::tags$tr(
        shiny::tags$td(ic(t$Status[i])), shiny::tags$td(t$Check[i]), shiny::tags$td(t$Before[i]), shiny::tags$td(t$After[i]),
        shiny::tags$td(class = "text-muted", t$Note[i]))))),
    lapply(chk$notes, function(n) shiny::p(class = "small mb-1", shiny::icon("circle-exclamation", class = "text-warning"), " ", n)),
    shiny::p(class = "small text-muted mb-0", transform_check_summary(chk)))
}

# Explanation card for one decision topic (why it is not a cleaning step, what to do instead)
decision_topic_ui <- function(key) {
  t <- DECISION_TOPICS[[key]]; if (is.null(t)) return(NULL)
  shiny::div(class = "pw-decision alert alert-warning small mt-2 mb-0",
    shiny::strong(shiny::icon("scale-balanced"), paste0(" ", t$title, ": this is an analysis decision, not a cleaning step")),
    shiny::p(class = "mb-1 mt-1", t$why),
    shiny::p(class = "mb-1", shiny::strong("Instead: "), t$instead),
    if (nzchar(decision_where_label(t$where))) shiny::p(class = "mb-1", shiny::icon("arrow-right"), " ", decision_where_label(t$where),
                                                         if (t$where != "sensitivity") " (press 'Open blank table' to go there)."),
    shiny::p(class = "pw-src mb-0", shiny::strong("Sources: "), paste(cite(t$refs), collapse = " \u2022 ")))
}

# Collapsible list of every decision topic (shown on the cleaning step)
decision_topics_ui <- function() {
  shiny::tags$details(class = "pw-method mt-3", shiny::tags$summary(shiny::icon("scale-balanced"), " Not on this list: steps that are analysis decisions"),
    shiny::p(class = "small text-muted mt-2", "Removing outliers, averaging replicates, filling in missing values, transforming to pass a normality test, normalising expression data and choosing variables by p value all change the result. Plotwise does not do them as cleaning steps. Here is why, and where each is handled:"),
    lapply(names(DECISION_TOPICS), decision_topic_ui))
}
