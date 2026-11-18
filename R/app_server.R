# Server -----------------------------------------------------------------------------


same_data <- function(a, b) {
  if (is.null(a) || is.null(b) || !identical(dim(a), dim(b)) || !identical(names(a), names(b))) return(FALSE)
  norm <- function(d) vapply(d, function(v) { v <- as.character(v); v[is.na(v) | v == "NA"] <- ""; v }, character(nrow(d)))
  identical(norm(a), norm(b))
}

#' Read an imported file; for Column tables, convert long (group, value) layouts to wide.
read_import <- function(path, name, type) {
  ext <- tolower(tools::file_ext(name))
  d <- if (ext %in% c("xlsx", "xls")) as.data.frame(readxl::read_excel(excel_path(path)), check.names = FALSE)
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
  # uploads: Shiny's default limit is 5 MB; clinical and lab exports are often larger (runs locally)
  if (is.null(getOption("shiny.maxRequestSize")) || getOption("shiny.maxRequestSize") < 300 * 1024^2) options(shiny.maxRequestSize = 300 * 1024^2)
  # ---- logging (no data values or file names are ever written) ----------------------
  pw_log_session_start()
  if (!isTRUE(getOption("plotwise.unhandled_hook"))) {
    shiny::onUnhandledError(function(err) pw_log_error(err, "unhandled_error"))
    options(plotwise.unhandled_hook = TRUE)
  }
  session$onSessionEnded(function() pw_log("INFO", "session_end"))
  report_link <- function() shiny::actionLink("report_problem_notif", "Report this problem")

  rv <- shiny::reactiveValues(tbl = NULL, result = NULL, graph_seen = FALSE, preset_goal = NULL, g_order = NULL, sel = NULL, sel_point = NULL,
                              dt_path = "start", preset_test = NULL, override_reason = NULL, run_after_reason = FALSE, last_import = NULL)
  grid_version <- shiny::reactiveVal(0)
  refresh_grid <- function() grid_version(grid_version() + 1)
  # The Data-page grid and the Graph-page data panel edit the same table. Each one is
  # redrawn only when the *other* one changed the data, so typing is never interrupted.
  main_grid_extra <- shiny::reactiveVal(0)
  panel_extra <- shiny::reactiveVal(0)

  # ---- undo / redo ----------------------------------------------------------------------
  # Every change to the table (cell edits in either grid, names, columns, rows, import,
  # paired/replicates) first saves the previous table. Undo/Redo step through those copies.
  # Loading a different table starts a fresh history. Up to 100 steps are kept.
  hist <- shiny::reactiveValues(undo = list(), redo = list())
  snapshot <- function() shiny::isolate(list(data = rv$tbl$data, paired = rv$tbl$paired, replicates = rv$tbl$replicates, design = rv$tbl$design))
  remember <- function(what) {
    hist$undo <- utils::tail(c(hist$undo, list(c(snapshot(), what = what))), 100)
    hist$redo <- list()
  }
  rerun_last <- function() {
    lr <- shiny::isolate(rv$last_run)
    rv$result <- if (!is.null(lr) && length(validate_table(rv$tbl)) == 0)
      tryCatch(run_analysis(rv$tbl, lr$test, lr$opts), error = function(e) { pw_log_error(e, "rerun_after_edit"); NULL }) else NULL
  }
  restore <- function(from, to, verb) {
    st <- shiny::isolate(hist[[from]])
    if (!length(st)) { shiny::showNotification(sprintf("Nothing to %s.", verb), duration = 2); return(invisible()) }
    s <- st[[length(st)]]
    hist[[to]] <- utils::tail(c(shiny::isolate(hist[[to]]), list(c(snapshot(), what = s$what))), 100)
    hist[[from]] <- st[-length(st)]
    rv$tbl$data <- s$data; rv$tbl$paired <- s$paired; rv$tbl$replicates <- s$replicates; rv$tbl$design <- s$design
    shiny::updateCheckboxInput(session, "paired", value = isTRUE(s$paired))
    shiny::updateCheckboxInput(session, "replicates", value = isTRUE(s$replicates))
    refresh_grid(); rerun_last()
    pw_log("INFO", verb, what = s$what)
    shiny::showNotification(sprintf("%s: %s", tools::toTitleCase(verb), s$what), duration = 2)
  }
  # the qPCR and batch pages keep their own history (see modules_server)
  on_module_page <- function() isTRUE(input$nav %in% c("qpcr", "batch", "psm"))
  shiny::observeEvent(input$pw_undo, { if (on_module_page()) return(); shiny::req(rv$tbl); restore("undo", "redo", "undo") })
  shiny::observeEvent(input$pw_redo, { if (on_module_page()) return(); shiny::req(rv$tbl); restore("redo", "undo", "redo") })
  undo_ui <- function() {
    nu <- length(hist$undo); nr <- length(hist$redo)
    key <- if (grepl("Mac", session$request$HTTP_USER_AGENT %||% "")) c("\u2318Z", "\u21E7\u2318Z") else c("Ctrl+Z", "Ctrl+Y")
    btn <- function(id, icon, label, n, tip) shiny::tags$button(type = "button", class = "btn btn-sm btn-outline-secondary",
      title = tip, disabled = if (n == 0) NA, onclick = sprintf("Shiny.setInputValue('%s', Date.now(), {priority: 'event'})", id),
      shiny::icon(icon), " ", label)
    shiny::div(class = "pw-undo d-flex gap-1 mb-2",
      btn("pw_undo", "rotate-left", "Undo", nu, sprintf("Undo (%s)%s", key[1], if (nu) paste0(": ", hist$undo[[nu]]$what) else "")),
      btn("pw_redo", "rotate-right", "Redo", nr, sprintf("Redo (%s)%s", key[2], if (nr) paste0(": ", hist$redo[[nr]]$what) else "")))
  }
  output$undo_ui_data <- shiny::renderUI(undo_ui())
  output$undo_ui_graph <- shiny::renderUI(undo_ui())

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
    rv$tbl <- tbl; rv$result <- NULL; rv$preset_goal <- goal; rv$g_order <- NULL; rv$sel <- NULL; rv$last_run <- NULL; rv$preset_test <- NULL
    hist$undo <- list(); hist$redo <- list(); rv$sel_point <- NULL   # new table: new history, no selection
    rv$override_reason <- NULL; rv$run_after_reason <- FALSE
    if (tbl$type == "nested") shiny::updateRadioButtons(session, "nest_level", selected = "unit")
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
  # ---- example datasets (real, published data shipped with R) -------------------------
  apply_presets <- function(e) {
    for (nm in names(e$preset)) {
      v <- e$preset[[nm]]
      if (is.character(v)) shiny::updateSelectInput(session, nm, selected = v) else shiny::updateNumericInput(session, nm, value = v)
    }
  }
  load_example <- function(id, popup = TRUE) {
    e <- EXAMPLES[[id]]
    pw_log("INFO", "example_loaded", example = id)
    load_table(example_table(id), popup, goal = e$goal, graph = e$graph)
    apply_presets(e)
  }
  show_example_picker <- function(type) {
    ids <- examples_for_type(type)
    go <- function(id) sprintf("Shiny.setInputValue('pick_example', '%s', {priority: 'event'})", id)
    shiny::showModal(shiny::modalDialog(
      title = sprintf("Example datasets: %s table", TABLE_TYPES[[type]]$label), easyClose = TRUE, size = "l",
      shiny::p(class = "small text-muted", "Real, published data that come with R. Cite the source if you use them in a report."),
      shiny::div(class = "pw-steps", lapply(ids, function(id) { e <- EXAMPLES[[id]]
        shiny::tags$button(type = "button", class = "btn pw-step", onclick = go(id),
          shiny::div(class = "pw-step-label", e$label, shiny::span(class = "badge bg-light text-dark ms-2", e$field)),
          shiny::div(class = "pw-step-why", e$what),
          shiny::div(class = "pw-step-why fst-italic mt-1", "Source: ", e$source)) })),
      footer = shiny::modalButton("Cancel")))
  }
  shiny::observeEvent(input$pick_example, { shiny::removeModal(); load_example(input$pick_example) })
  lapply(names(TABLE_TYPES), function(ty) {
    shiny::observeEvent(input[[paste0("start_sample_", ty)]], show_example_picker(ty))
    shiny::observeEvent(input[[paste0("start_empty_", ty)]], load_table(empty_table(ty), popup = FALSE))
  })
  shiny::observeEvent(input$start_power, bslib::nav_select("nav", "power"))
  load_dose <- function(tbl = NULL, popup = TRUE) if (is.null(tbl)) load_example("puromycin", popup) else load_table(tbl, popup, goal = "dose_response", graph = "dose_curve")
  load_roc <- function(tbl = NULL, popup = TRUE) if (is.null(tbl)) load_example("pima", popup) else load_table(tbl, popup, goal = "roc", graph = "roc")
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
    if (ch == "roc") load_roc() else if (ch == "dose") load_dose() else show_example_picker(ch)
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
    e <- if (!is.null(rv$tbl$example)) EXAMPLES[[rv$tbl$example]]
    shiny::div(shiny::span(class = "badge bg-primary", paste(t$label, "table")),
               shiny::p(class = "small text-muted mt-1", t$what),
               if (!is.null(e)) shiny::div(class = "alert alert-light small p-2",
                 shiny::strong("Example: "), e$label, shiny::br(), e$what,
                 shiny::div(class = "fst-italic mt-1", "Source: ", e$source)))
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
    if (!identical(isTRUE(rv$tbl$replicates), isTRUE(input$replicates))) { remember("replicates setting"); rv$tbl$replicates <- isTRUE(input$replicates); rerun_last() }
  }, ignoreInit = TRUE)
  shiny::observeEvent(input$paired, {
    shiny::req(rv$tbl)
    if (!identical(isTRUE(rv$tbl$paired), isTRUE(input$paired))) { remember("paired setting"); rv$tbl$paired <- isTRUE(input$paired); rerun_last() }
  }, ignoreInit = TRUE)

  # Large tables (e.g. thousands of genes) are shown as a read-only preview: a spreadsheet of every
  # cell would freeze the browser. Analyses and graphs always use the whole table.
  grid_is_preview <- shiny::reactiveVal(FALSE)
  output$grid <- rhandsontable::renderRHandsontable({
    grid_version(); main_grid_extra(); shiny::req(rv$tbl)
    d <- shiny::isolate(rv$tbl$data)
    big <- is_large_table(d); grid_is_preview(big)
    if (big) d <- d[seq_len(min(nrow(d), GRID_PREVIEW_ROWS)), seq_len(min(ncol(d), GRID_PREVIEW_COLS)), drop = FALSE]
    h <- rhandsontable::rhandsontable(d, rowHeaders = TRUE, stretchH = "all", height = 380, useTypes = TRUE, undo = FALSE, readOnly = big)
    if (big) h else h |> rhandsontable::hot_context_menu(allowRowEdit = TRUE, allowColEdit = FALSE) |> rhandsontable::hot_cols(colWidths = 110)
  })
  output$grid_note <- shiny::renderUI({
    grid_version(); shiny::req(rv$tbl); d <- rv$tbl$data
    if (!is_large_table(d)) return(NULL)
    shiny::div(class = "alert alert-info small py-2 mb-2", shiny::icon("table"),
      sprintf(" Large table: %s rows \u00D7 %s columns. Showing the first %d rows and %d columns (read-only). Analyses, graphs and exports use every value; to edit cells, change the file and import it again, or use 'Clean data'.",
              format(nrow(d), big.mark = ","), format(ncol(d), big.mark = ","), min(nrow(d), GRID_PREVIEW_ROWS), min(ncol(d), GRID_PREVIEW_COLS)))
  })
  shiny::observeEvent(input$grid, {
    if (isTRUE(grid_is_preview())) return()                   # a preview never writes back into the table
    d <- rhandsontable::hot_to_r(input$grid)
    if (!same_data(d, rv$tbl$data)) {
      remember("edit in the data table")
      rv$tbl$data <- as.data.frame(d, check.names = FALSE); panel_extra(panel_extra() + 1); rerun_last()
    }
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
    if (identical(nm, names(rv$tbl$data))) return()
    remember("rename columns"); names(rv$tbl$data) <- nm; rv$result <- NULL; refresh_grid()
  })
  shiny::observeEvent(input$add_col, {
    shiny::req(rv$tbl)
    nm <- make.unique(c(names(rv$tbl$data), switch(rv$tbl$type, column = "New group", xy = "Y", "New")), sep = " ")
    remember("add column"); rv$tbl$data[[nm[length(nm)]]] <- NA_real_; refresh_grid()
  })
  shiny::observeEvent(input$del_col, {
    shiny::req(rv$tbl, ncol(rv$tbl$data) > 2)
    remember("remove column"); rv$tbl$data <- rv$tbl$data[-ncol(rv$tbl$data)]; refresh_grid(); rerun_last()
  })
  shiny::observeEvent(input$add_rows, {
    shiny::req(rv$tbl)
    d <- rv$tbl$data
    extra <- d[rep(NA_integer_, 5), , drop = FALSE]; rownames(extra) <- NULL
    remember("add rows"); rv$tbl$data <- rbind(d, extra); rownames(rv$tbl$data) <- NULL; refresh_grid()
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
    remember("import file"); rv$tbl$data <- d; rv$result <- NULL; refresh_grid()
    raw <- tryCatch(read_any(input$import$datapath, input$import$name), error = function(e) NULL)
    if (rv$tbl$type == "multivariable" && !is.null(features_in_rows(d))) flip_modal(d)      # genes / proteins in rows
    else if (!is.null(raw)) assistant$offer(raw, input$import$name)
  })

  # ---- flip a feature table (genes in rows -> samples in rows) -----------------------------------
  flip_src <- shiny::reactiveVal(NULL)
  flip_modal <- function(d) {
    d <- as.data.frame(d, check.names = FALSE); flip_src(d)
    id <- features_in_rows(d) %||% names(d)[!vapply(d, is.numeric, TRUE)][1] %||% names(d)[1]
    txt <- names(d)[!vapply(d, is.numeric, TRUE)]
    samples <- setdiff(names(d)[vapply(d, is.numeric, TRUE)], id)
    g <- guess_sample_groups(samples) %||% rep("", length(samples))
    shiny::showModal(shiny::modalDialog(title = shiny::span(shiny::icon("rotate"), " Flip rows and columns"), size = "l", easyClose = TRUE,
      shiny::p(sprintf("This table has %s rows and %d numeric columns: it looks like one row per gene (or protein, metabolite) and one column per sample. Multivariable analyses (PCA, volcano, heatmap) need one row per sample.",
                       format(nrow(d), big.mark = ","), length(samples))),
      shiny::selectInput("flip_id", "Column with the gene / feature names", c(txt, setdiff(names(d), txt)), selected = id),
      shiny::strong("Sample groups"), shiny::p(class = "small text-muted", "Guessed from the sample names (a trailing replicate number is removed). Edit them if needed; leave all empty for no groups."),
      if (length(samples) <= 48) shiny::div(class = "pw-flip-groups", lapply(seq_along(samples), function(i)
        shiny::textInput(paste0("flip_g_", i), samples[i], g[i], width = "100%")))
      else shiny::textAreaInput("flip_g_all", sprintf("Groups for the %d samples, in order, separated by commas", length(samples)), paste(g, collapse = ", "), rows = 3, width = "100%"),
      footer = shiny::tagList(shiny::modalButton("Keep as it is"), shiny::actionButton("flip_apply", "Flip", class = "btn-primary"))))
  }
  shiny::observeEvent(input$data_flip, {
    shiny::req(rv$tbl)
    if (rv$tbl$type != "multivariable") { shiny::showNotification("Flipping is for Multivariable tables (e.g. gene lists): choose Multivariable on the Start page, then import the file.", type = "message", duration = 7); return() }
    flip_modal(rv$tbl$data)
  })
  shiny::observeEvent(input$flip_apply, {
    d <- flip_src(); shiny::req(d, input$flip_id)
    samples <- setdiff(names(d)[vapply(d, function(v) { v <- v[!is.na(v) & v != ""]; length(v) > 0 && all(!is.na(suppressWarnings(as.numeric(v)))) }, TRUE)], input$flip_id)
    g <- if (length(samples) <= 48) vapply(seq_along(samples), function(i) trimws(input[[paste0("flip_g_", i)]] %||% ""), "")
         else trimws(strsplit(input$flip_g_all %||% "", ",")[[1]])
    if (length(g) != length(samples)) { shiny::showNotification(sprintf("Give one group per sample (%d).", length(samples)), type = "warning"); return() }
    out <- tryCatch(transpose_features(d, input$flip_id, if (any(nzchar(g))) g), error = function(e) { shiny::showNotification(conditionMessage(e), type = "error"); NULL })
    shiny::req(out)
    remember("flip rows and columns"); rv$tbl$data <- out; rv$result <- NULL
    rv$tbl$prep_log <- rbind(rv$tbl$prep_log, data.frame(Column = "(table)", Change = sprintf("Rows and columns flipped: %d features as variables, %d samples as rows%s", ncol(out) - sum(!vapply(out, is.numeric, TRUE)),
                                                                                           nrow(out), if (any(nzchar(g))) sprintf("; groups: %s", paste(unique(g), collapse = ", ")) else "; no groups (sample names not kept)"), Cells = nrow(out)))
    refresh_grid(); shiny::removeModal()
    pw_log("INFO", "flip_features", features = ncol(out), samples = nrow(out))
    shiny::showNotification(sprintf("Flipped: %d samples \u00D7 %s variables.", nrow(out), format(ncol(out) - sum(!vapply(out, is.numeric, TRUE)), big.mark = ",")), duration = 5)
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
    shiny::req(table_ok(), rv$tbl$type %in% c("column", "nested"))
    if (rv$tbl$type == "nested") {
      d <- table_design(rv$tbl); cn <- nested_counts(rv$tbl)
      names(cn) <- c("Group", tools::toTitleCase(plural_word(2, d$unit_name)), tools::toTitleCase(plural_word(2, d$sub_name)),
                     sprintf("%s per %s", tools::toTitleCase(plural_word(2, d$sub_name)), d$unit_name))
      return(bslib::card(bslib::card_header("Quick look: units and sub-samples"), shiny::HTML(knitr_table(cn)),
        shiny::p(class = "small text-muted mb-0", sprintf("n for tests = number of %s (%s).", plural_word(2, d$unit_name), nested_structure(nested_long(rv$tbl)) |>
          switch(independent = "each in one group", crossed = "the same ones in every group: paired", partial = "some in several groups")))))
    }
    desc <- describe_groups(column_long(rv$tbl))
    bslib::card(bslib::card_header("Quick look"),
      shiny::HTML(knitr_table(display_df(desc[, c("Group", "n", "Mean", "SD", "SEM", "Median", "Min", "Max")]))))
  })
  # ---- distribution check (Data page) -----------------------------------------------------------
  dist_tab <- shiny::reactive({ shiny::req(rv$tbl, table_ok()); tryCatch(distribution_table(rv$tbl), error = function(e) NULL) })
  output$dist_ui <- shiny::renderUI({
    dt <- dist_tab(); if (is.null(dt) || !nrow(dt)) return(NULL)
    show <- dt; show$`Shapiro-Wilk p` <- ifelse(is.na(dt$`Shapiro-Wilk p`), "n/a", fmt_p(dt$`Shapiro-Wilk p`))
    k <- sum(dt$n >= 3); nc <- min(4, max(1, k)); rows <- ceiling(k / nc)
    note <- if (rv$tbl$type %in% c("column", "nested", "grouped"))
      "On the Analyze page, Plotwise uses the same Shapiro-Wilk test (on each group, the paired differences or the model residuals) to choose between tests that assume normality and rank-based tests. You see that check in Step 2."
      else "These are the distributions of single columns. For regression, what matters is the distribution of the residuals, which the analysis checks."
    collapse_card("dist_card", shiny::span(shiny::icon("chart-area"), " Distribution of your data: normal or not?"),
      shiny::p(class = "small text-muted", note, " Formal tests have little power with small groups and flag trivial departures with large ones, so look at the plots too ",
               info_tip(paste(cite(c("rochon", "shapiro")), collapse = " • ")), "."),
      shiny::div(class = "table-responsive", shiny::HTML(knitr_table(show))),
      if (k) shiny::plotOutput("dist_plot", height = paste0(2 * (rows * 165 + 45), "px")),
      shiny::p(class = "small text-muted mb-0", sprintf("Skewed: |skewness| > %s; heavy tails: excess kurtosis > %s; outliers: beyond 1.5 × IQR from the quartiles (Tukey's box-plot rule). These cut-offs are Plotwise conventions.", DIST_SKEW, DIST_KURT)),
      open = FALSE)
  })
  output$dist_plot <- shiny::renderPlot({ shiny::req(rv$tbl, table_ok()); plot_distribution(rv$tbl) }, res = 96)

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
      shiny::div(class = "pw-reco", shiny::icon("circle-check"), " ", shiny::strong(TESTS[[a$test]]$label), " ", if (!is.null(TEST_COMBO_WHY[[a$test]])) info_tip(TEST_COMBO_WHY[[a$test]])),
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
    pre <- shiny::isolate(rv$preset_test)
    shiny::selectInput("test_choice", "Test", ch,
                       selected = if (!is.null(pre) && pre %in% ch) pre else ch[1])
  })

  output$test_choice_why <- shiny::renderUI({
    t <- input$test_choice; shiny::req(t)
    if (t == "auto") t <- tryCatch(advice()$test, error = function(e) NULL)
    why <- TEST_COMBO_WHY[[t %||% ""]]; if (is.null(why)) return(NULL)
    shiny::div(class = "small text-muted mb-2", shiny::icon("circle-question"), " ", shiny::strong("Why two methods? "), why)
  })

  shiny::observeEvent(input$run, {
    shiny::req(rv$tbl, table_ok())
    test <- if (is.null(input$test_choice) || input$test_choice == "auto") advice()$test else input$test_choice
    extra <- dz$prepare_run(test)
    if (is.null(extra)) return()          # a design or override dialog is open
    if (!is.null(extra$test)) test <- extra$test
    extra$test <- NULL
    opts <- list(alpha = as.numeric(input$alpha), mu = input$mu %||% 0, x_scale = input$dr_scale %||% "auto",
                 fix_bottom = input$dr_fix_bottom %||% NA, fix_top = input$dr_fix_top %||% NA,
                 boot_stat = input$boot_stat %||% "auto", boot_R = as.integer(input$boot_R %||% 2000),
                 seed = if (isTRUE(input$boot_seed > 0)) as.integer(input$boot_seed) else 2024L,
                 cor_method = input$cor_method %||% "pearson",
                 vol_groups = input$vol_groups, vol_transform = input$vol_transform, vol_method = input$vol_method,
                 vol_adjust = input$vol_adjust, vol_q = input$vol_q, vol_fc = input$vol_fc)
    opts <- c(opts, extra)
    res <- tryCatch(shiny::withProgress(message = if (startsWith(test, "boot")) "Resampling your data\u2026" else "Analysing\u2026",
                                        run_analysis(rv$tbl, test, opts)),
                    error = function(e) {
                      pw_log_error(e, "analysis_failed", test = test, shape = pw_table_shape(rv$tbl))
                      shiny::showNotification(conditionMessage(e), type = "error", duration = 15, action = report_link()); NULL })
    shiny::req(res)
    pw_log("INFO", "analysis_run", test = test, shape = pw_table_shape(rv$tbl))
    rv$result <- res
    rv$last_run <- list(test = test, opts = opts, advice = tryCatch(advice(), error = function(e) NULL))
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
      bslib::navset_card_tab(
        title = shiny::div(class = "d-flex flex-wrap gap-2 align-items-center me-2", shiny::strong(r$label), if (!is.null(TEST_COMBO_WHY[[r$test]])) info_tip(TEST_COMBO_WHY[[r$test]]), verdict),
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
      bslib::card(
        bslib::card_header(shiny::span(shiny::icon("comment-dots"), " Interpretation and reporting")),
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
        shiny::tags$details(class = "pw-method mt-3", open = NA, shiny::tags$summary(shiny::icon("file-code"), " Methods paragraph & reproducible analysis"),
          shiny::div(class = "pw-report small mt-2", id = "pw-methods", shiny::textOutput("methods_text", inline = TRUE)),
          shiny::div(class = "d-flex flex-wrap gap-1 mt-1",
            shiny::tags$button(class = "btn btn-sm btn-outline-secondary", onclick = "pwCopy('pw-methods')", shiny::icon("copy"), " Copy methods"),
            shiny::downloadButton("dl_script", "R script", class = "btn-sm btn-outline-primary"),
            shiny::downloadButton("dl_rdata", "Data (CSV)", class = "btn-sm btn-outline-secondary"),
            shiny::downloadButton("dl_record", "Analysis record", class = "btn-sm btn-outline-secondary")),
          shiny::p(class = "small text-muted mt-1 mb-0", "The R script contains the data and reproduces this result exactly with the same R functions (run it with Rscript or in RStudio). The record lists the rules that chose the test, every check, any override, and the software versions. The methods paragraph covers the SAMPL reporting items.")),
        shiny::tags$details(class = "pw-method mt-3", shiny::tags$summary(shiny::icon("book"), " Method & references (cite these in your methods section)"),
          shiny::p(class = "small mt-2", sprintf("Analysis: %s, performed in Plotwise using R.", r$label)),
          shiny::tags$ol(class = "pw-refs", lapply(result_refs(r), shiny::tags$li)))
      ),
      steps_card(next_steps_after_analysis(r))
    )
  })

  # heatmaps with many variables need more height (one row per variable)
  shiny::observeEvent(input$g_graph_type, {
    shiny::req(rv$tbl, rv$tbl$type == "multivariable", input$g_graph_type %in% c("heatmap", "corr_heatmap"))
    k <- tryCatch(ncol(multivariable_split(rv$tbl)$numeric), error = function(e) 0)
    h <- min(12, round(if (input$g_graph_type == "heatmap") 2.2 + 0.16 * k else 1.5 + 0.3 * k, 1))
    if (k > 12 && (input$g_height %||% 4) < h) {
      shiny::updateNumericInput(session, "g_height", value = h)
      if (input$g_graph_type == "corr_heatmap") shiny::updateNumericInput(session, "g_width", value = h + 1)
      rv$g_auto_size <- TRUE
      shiny::showNotification(sprintf("Graph size increased to fit %d variables (Size & export).", k), duration = 4)
    }
  }, ignoreInit = TRUE)

  # volcano: which two groups (multivariable tables)
  shiny::observeEvent(list(rv$tbl, input$goal), {
    shiny::req(rv$tbl, rv$tbl$type == "multivariable", identical(input$goal, "volcano"))
    g <- tryCatch(levels(multivariable_split(rv$tbl)$group), error = function(e) NULL); shiny::req(length(g) >= 2)
    cur <- shiny::isolate(input$vol_groups)
    shiny::updateSelectizeInput(session, "vol_groups", choices = g, selected = if (length(cur) == 2 && all(cur %in% g)) cur else g[1:2])
  })
  shiny::observeEvent(rv$result, { if (identical(rv$result$test, "volcano")) shiny::updateSelectInput(session, "g_graph_type", selected = "volcano") })

  # ---- analysis record: R script, data, rule trail, methods (SAMPL) ----------------------
  output$methods_text <- shiny::renderText({ rec <- record(); if (is.null(rec)) "" else rec$methods })
  record <- shiny::reactive({
    r <- rv$result; lr <- rv$last_run; shiny::req(r, lr, rv$tbl)
    tryCatch(analysis_record(rv$tbl, lr$test, lr$opts, r, lr$advice), error = function(e) { pw_log_error(e, "record_failed", test = lr$test); NULL })
  })
  output$dl_script <- shiny::downloadHandler(filename = function() sprintf("plotwise_%s.R", rv$result$test),
    content = function(file) { rec <- record(); shiny::req(rec); pw_log("INFO", "record_export", what = "script", test = rv$result$test); writeLines(rec$script, file) })
  output$dl_rdata <- shiny::downloadHandler(filename = function() "plotwise_data.csv",
    content = function(file) { rec <- record(); shiny::req(rec); utils::write.csv(rec$data, file, row.names = FALSE) })
  output$dl_record <- shiny::downloadHandler(filename = function() sprintf("plotwise_%s_record.txt", rv$result$test),
    content = function(file) { rec <- record(); shiny::req(rec); pw_log("INFO", "record_export", what = "record", test = rv$result$test); writeLines(record_text(rec), file) })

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
      rec <- tryCatch(record(), error = function(e) NULL)
      if (!is.null(rec)) { sheets$`Methods (SAMPL)` <- data.frame(Methods = rec$methods); sheets$`Rule trail` <- rec$trail; sheets$Software <- rec$versions
                           sheets$`Analysed data` <- rec$data }
      for (nm in names(r$extra$tables)) sheets[[substr(gsub("[^A-Za-z0-9 ()-]", "", nm), 1, 31)]] <- r$extra$tables[[nm]]
      writexl::write_xlsx(Filter(Negate(is.null), sheets), file)
    })

  # ---- graph -----------------------------------------------------------------------
  colour_items <- shiny::reactive({
    shiny::req(rv$tbl, table_ok())
    gt <- input$g_graph_type %||% ""; if (!gt %in% GRAPH_TYPES[[rv$tbl$type]]) gt <- unname(GRAPH_TYPES[[rv$tbl$type]][1])
    tryCatch(graph_colour_items(rv$tbl, gt, input$g_sp_colour %||% "unit"), error = function(e) list(names = colour_groups(rv$tbl), defaults = NULL))
  })
  group_names <- shiny::reactive(colour_items()$names)

  # show only the option panels that apply to the chosen graph
  shiny::observe({
    shiny::req(rv$tbl, input$g_graph_type)
    vis <- graph_panels(rv$tbl$type, input$g_graph_type)
    for (nm in names(vis)) shinyjs::toggle(selector = sprintf("#graph_acc .accordion-item[data-value='%s']", nm), condition = vis[[nm]])
  })

  # ---- group order --------------------------------------------------------------------
  order_info <- shiny::reactive({ shiny::req(rv$tbl, table_ok()); order_groups(rv$tbl) })
  current_order <- shiny::reactive(ord_levels(order_info()$items, rv$g_order))

  output$order_ui <- shiny::renderUI({
    info <- order_info(); ord <- current_order()
    if (length(ord) < 2) return(shiny::p(class = "small text-muted", "Nothing to reorder for this graph."))
    mv <- function(i, d) sprintf("Shiny.setInputValue('g_order_move', {i: %d, d: %d}, {priority: 'event'})", i, d)
    shiny::tagList(
      shiny::p(class = "small mb-1", info$label),
      shiny::tags$ul(class = "pw-order-list", lapply(seq_along(ord), function(i) shiny::tags$li(
        shiny::span(class = "name", ord[i]),
        shiny::tags$button(type = "button", title = "Move up", onclick = mv(i, -1), disabled = if (i == 1) NA, "\u2191"),
        shiny::tags$button(type = "button", title = "Move down", onclick = mv(i, 1), disabled = if (i == length(ord)) NA, "\u2193")))),
      shiny::div(class = "d-flex gap-1",
        shiny::actionButton("g_order_rev", "Reverse", class = "btn-sm btn-outline-secondary"),
        shiny::actionButton("g_order_az", "A\u2192Z", class = "btn-sm btn-outline-secondary"),
        shiny::actionButton("g_order_reset", "Data order", class = "btn-sm btn-outline-secondary")),
      shiny::p(class = "small text-muted mt-1", "Colours stay with their group when you reorder."))
  })
  shiny::observeEvent(input$g_order_move, {
    ord <- current_order(); i <- input$g_order_move$i; j <- i + input$g_order_move$d
    if (j >= 1 && j <= length(ord)) { ord[c(i, j)] <- ord[c(j, i)]; rv$g_order <- ord }
  })
  shiny::observeEvent(input$g_order_rev, rv$g_order <- rev(current_order()))
  shiny::observeEvent(input$g_order_az, rv$g_order <- sort(current_order()))
  shiny::observeEvent(input$g_order_reset, rv$g_order <- NULL)

  output$colour_pickers <- shiny::renderUI({
    ci <- colour_items(); nm <- ci$names
    if (!length(nm)) return(shiny::p(class = "small text-muted", "This graph sets its colours below (graph type options)."))
    cols <- ci$defaults %||% palette_colors(input$g_palette, length(nm))
    if (length(nm) > 24) return(shiny::p(class = "small text-muted", sprintf("%d colours: chosen from the colour scheme.", length(nm))))
    sw <- scheme_swatches(input$g_palette %||% "Classic")
    shiny::div(class = "pw-colours pw-colours-sw",
      lapply(seq_along(nm), function(i) { id <- paste0("g_col_", i)
        shiny::div(class = "pw-colour-row", colour_input(id, nm[i], cols[i]),
          shiny::div(class = "pw-swatches", lapply(sw, function(h) shiny::tags$button(type = "button", class = "pw-swatch", title = h, `aria-label` = paste(nm[i], h),
                                                                                    style = sprintf("background:%s", h), onclick = sprintf("pwSetColour('%s','%s')", id, h))))) }),
      shiny::p(class = "small text-muted mb-0", "Click a swatch from the scheme, or the colour box for any colour."))
  })

  output$pattern_pickers <- shiny::renderUI({
    shiny::req(identical(input$g_fill_style, "pattern"))
    nm <- tryCatch(colour_groups(rv$tbl), error = function(e) character())
    if (!length(nm)) return(NULL)
    shiny::div(class = "pw-patterns", lapply(seq_along(nm), function(i)
      shiny::selectInput(paste0("g_pat_", i), nm[i], PATTERNS, selected = shiny::isolate(input[[paste0("g_pat_", i)]]) %||% rep_len(PATTERN_CYCLE, i)[i], width = "100%")))
  })

  spec <- shiny::reactive({
    shiny::req(rv$tbl)
    blank <- function(x) if (is.null(x) || !nzchar(trimws(x))) NULL else x
    n <- length(group_names())
    npat <- if (identical(input$g_fill_style, "pattern")) length(tryCatch(colour_groups(rv$tbl), error = function(e) character())) else 0
    s <- c(style_spec_from(input, "g_", n, npat), list(
      graph_type = input$g_graph_type, error = input$g_error, center = input$g_center,
      show_points = input$g_show_points, label_repel = input$g_label_repel, label_scale = (input$g_label_scale %||% 100) / 100,
      hm_label_align = input$g_hm_label_align, y_log = input$g_y_log, y_from_zero = input$g_y_from_zero,
      sig_show = input$g_sig_show, sig_hide_ns = input$g_sig_hide_ns, sig_spacing = input$g_sig_spacing,
      fit_line = input$g_fit_line, fit_ci = input$g_fit_ci,
      ellipses = input$g_ellipses, point_labels = input$g_point_labels,
      km_ci = input$g_km_ci, km_censor = input$g_km_censor, km_risk = input$g_km_risk, km_median = input$g_km_median,
      km_percent = input$g_km_percent, dose_ec50 = input$g_dose_ec50,
      sp_colour = input$g_sp_colour, sp_show_subs = input$g_sp_show_subs, sp_sub_size = input$g_sp_sub_size, sp_sub_alpha = input$g_sp_sub_alpha,
      sp_sub_spread = input$g_sp_sub_spread, sp_unit_size = input$g_sp_unit_size, sp_unit_shape = input$g_sp_unit_shape,
      sp_lines = input$g_sp_lines, sp_legend = input$g_sp_legend, sp_caption = input$g_sp_caption,
      vol_label_size = input$g_vol_label_size, vol_label_vars = input$g_vol_label_vars, vol_lines = input$g_vol_lines, vol_label_box = input$g_vol_label_box,
      hm_rows_cluster = input$g_hm_rows_cluster, hm_cols_cluster = input$g_hm_cols_cluster, hm_zlim = input$g_hm_zlim,
      hm_low = input$g_hm_low, hm_mid = input$g_hm_mid, hm_high = input$g_hm_high, hm_row_size = (input$g_hm_row_size %||% 100) / 100,
      hm_col_size = (input$g_hm_col_size %||% 100) / 100, hm_row_labels = input$g_hm_row_labels, hm_col_labels = input$g_hm_col_labels,
      hm_borders = input$g_hm_borders, hm_values = input$g_hm_values, hm_value_size = (input$g_hm_value_size %||% 100) / 100, hm_triangle = input$g_hm_triangle,
      hm_top = as.numeric(input$g_hm_top %||% 50), fo_sort = input$g_fo_sort, fo_values = input$g_fo_values, fo_ref_line = input$g_fo_ref_line,
      volcano_labels = input$g_volcano_labels, hm_scale = input$g_hm_scale, hm_dist = input$g_hm_dist, hm_link = input$g_hm_link,
      hm_cluster = input$g_hm_cluster, hm_cor = input$g_hm_cor, hm_palette = input$g_hm_palette,
      y_break = input$g_y_break, y_break_from = input$g_y_break_from %||% NA, y_break_to = input$g_y_break_to %||% NA,
      y_break_upper = input$g_y_break_upper,
      width = max(1, input$g_width %||% 5), height = max(1, input$g_height %||% 4),
      dpi = min(1200, max(150, as.numeric(input$g_dpi %||% 300)))))
    s <- Filter(Negate(is.null), s)
    s$group_order <- tryCatch(current_order(), error = function(e) NULL)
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

  # ---- y-axis break: suggest a gap, explain the trade-off ------------------------------------
  shiny::observeEvent(input$g_y_break, {
    if (!isTRUE(input$g_y_break) || !is.na(input$g_y_break_from %||% NA)) return()
    sg <- tryCatch(suggest_axis_break(rv$tbl), error = function(e) NULL)
    if (!is.null(sg)) { shiny::updateNumericInput(session, "g_y_break_from", value = sg[1]); shiny::updateNumericInput(session, "g_y_break_to", value = sg[2]) }
  })
  output$y_break_note <- shiny::renderUI({
    s <- spec(); shiny::req(rv$tbl)
    msg <- if (!axis_break_ok(rv$tbl, s)) "Not available for this graph type or with a logarithmic axis."
      else if (s$graph_type %in% c("bar", "grouped_bar")) "With a break, bar lengths are no longer proportional to the values. Show the points too, and consider a logarithmic axis instead (Cleveland 1985)."
      else "Use a break only to show a few much larger values; say so in the legend (Cleveland 1985)."
    shiny::p(class = "small text-muted mb-1", msg)
  })

  # ---- interactive view: click a group to edit its values in the data panel --------------
  # where each raw point was drawn, and which table cell it came from
  pmap <- shiny::reactive(tryCatch(point_map(rv$tbl, spec(), plot_obj()), error = function(e) NULL))

  # select a point's cell in the data panel (the panel may be redrawing, so JS retries)
  select_cell <- function(row, col, key) {
    sc <- sel_rows_cols(key, rv$tbl)
    r <- match(row, sc$rows); c <- match(col, sc$cols)
    if (!is.na(r) && !is.na(c))
      session$sendCustomMessage("pw-select-cell", list(id = "sel_grid", row = r - 1, col = c - 1, header = col))
  }

  output$iplot <- shiny::renderPlot(highlight_point(plot_obj(), pmap(), rv$sel_point, spec()), res = 96, height = function() {
    w <- session$clientData$output_iplot_width %||% 640; s <- spec()
    round(max(260, min(620, w * s$height / s$width)))
  })

  # Selections are keys: "all", "col:<group>", "a:<A>", "ab:<A>||<B>", "row:<label>",
  # "ser:<series>", "grp:<group>". sel_rows_cols() maps a key to rows/columns of the table.
  sel_choices <- shiny::reactive({
    shiny::req(rv$tbl, table_ok()); tb <- rv$tbl; d <- tb$data
    ch <- switch(tb$type,
      column = stats::setNames(paste0("col:", names(d)), names(d)),
      grouped = { l <- grouped_long(tb); a <- levels(l$A); b <- levels(l$B)
        c(stats::setNames(paste0("a:", a), paste0(a, " (all)")),
          unlist(lapply(a, function(x) stats::setNames(paste0("ab:", x, "||", b), paste(x, "\u00B7", b))))) },
      contingency = { r <- as.character(d[[1]]); r <- r[!is.na(r) & r != ""]; stats::setNames(paste0("row:", r), r) },
      xy = stats::setNames(paste0("ser:", names(d)[-1]), names(d)[-1]),
      survival = { g <- levels(survival_long(tb)$group); stats::setNames(paste0("grp:", g), g) },
      multivariable = { g <- multivariable_split(tb)$group; if (is.null(g)) character() else stats::setNames(paste0("grp:", levels(g)), levels(g)) },
      nested = { l <- nested_long(tb); g <- levels(l$group); u <- unique(paste0(as.character(l$group), "||", as.character(l$unit)))
        c(stats::setNames(paste0("grp:", g), paste0(g, " (all)")), stats::setNames(paste0("unit:", u), sub("||", " \u00B7 ", u, fixed = TRUE))) })
    c("All data" = "all", ch)
  })

  sel_rows_cols <- function(key, tb) {
    d <- tb$data; all_rows <- seq_len(nrow(d))
    txt <- function(v) trimws(as.character(v))
    if (is.null(key) || key == "all") return(list(rows = all_rows, cols = names(d), ro = character()))
    kind <- sub(":.*", "", key); val <- sub("^[^:]*:", "", key)
    switch(kind,
      col = list(rows = all_rows, cols = val, ro = character()),
      a = list(rows = which(txt(d[[1]]) == val), cols = names(d)[1:3], ro = names(d)[1:2]),
      ab = { ab <- strsplit(val, "||", fixed = TRUE)[[1]]
        list(rows = which(txt(d[[1]]) == ab[1] & txt(d[[2]]) == ab[2]), cols = names(d)[1:3], ro = names(d)[1:2]) },
      row = list(rows = which(txt(d[[1]]) == val), cols = names(d), ro = names(d)[1]),
      ser = list(rows = all_rows, cols = c(names(d)[1], val), ro = character()),
      unit = { gu <- strsplit(val, "||", fixed = TRUE)[[1]]
        list(rows = which(txt(d[[1]]) == gu[1] & txt(d[[2]]) == gu[2]), cols = names(d)[1:3], ro = names(d)[1:2]) },
      grp = { gcol <- if (tb$type == "survival") names(d)[3] else if (tb$type == "nested") names(d)[1] else multivariable_split(tb)$group_name
        list(rows = which(txt(d[[gcol]]) == val), cols = names(d), ro = gcol) },
      list(rows = all_rows, cols = names(d), ro = character()))
  }

  output$sel_choice_ui <- shiny::renderUI({
    ch <- sel_choices()
    sel <- if (!is.null(rv$sel) && rv$sel %in% ch) rv$sel else "all"
    shiny::selectInput("sel_choice", "Show values for", ch, selected = sel, width = "100%")
  })
  shiny::observeEvent(input$sel_choice, rv$sel <- input$sel_choice)

  output$sel_grid <- rhandsontable::renderRHandsontable({
    grid_version(); panel_extra(); key <- input$sel_choice %||% "all"
    shiny::req(rv$tbl)
    tb <- shiny::isolate(rv$tbl); sc <- sel_rows_cols(key, tb)
    shiny::req(length(sc$rows) > 0)
    d <- tb$data[sc$rows, sc$cols, drop = FALSE]
    if (is_large_table(d)) {                                       # large: read-only preview, like the Data page
      return(rhandsontable::rhandsontable(d[seq_len(min(nrow(d), GRID_PREVIEW_ROWS)), seq_len(min(ncol(d), GRID_PREVIEW_COLS)), drop = FALSE],
                                          rowHeaders = utils::head(sc$rows, GRID_PREVIEW_ROWS), stretchH = "all", height = 400, readOnly = TRUE, undo = FALSE))
    }
    h <- rhandsontable::rhandsontable(d, rowHeaders = sc$rows, stretchH = "all", height = min(520, 60 + 24 * nrow(d)), useTypes = TRUE,
                                      selectCallback = TRUE, undo = FALSE) |>
      rhandsontable::hot_context_menu(allowRowEdit = FALSE, allowColEdit = FALSE)
    for (cn in sc$ro) h <- rhandsontable::hot_col(h, cn, readOnly = TRUE)
    h
  })

  output$sel_note <- shiny::renderUI({
    clickable <- !is.null(rv$tbl) && rv$tbl$type %in% c("column", "grouped", "contingency", "xy", "nested") &&
      !isTRUE(input$g_graph_type %in% c("roc", "estimation", "boot_dist", "before_after"))
    shiny::p(class = "small text-muted mt-2",
      if (clickable) "Click a group (or point) in the interactive view to show its values here. " else "Choose which values to show above. ",
      "Edits are saved to your table, and the last analysis is re-run so statistics and stars stay up to date. Add rows or columns on the Data page.")
  })

  # click -> selection
  shiny::observeEvent(input$iplot_click, {
    ck <- input$iplot_click; tb <- rv$tbl
    shiny::req(tb, !is.null(ck$x), !is.null(ck$y))
    gt <- spec()$graph_type
    if (gt %in% c("roc", "estimation", "boot_dist")) return()
    hit <- nearest_point(pmap(), ck$x, ck$y, c(ck$domain$left, ck$domain$right), c(ck$domain$bottom, ck$domain$top))
    if (!is.null(hit)) {
      d <- tb$data; txt <- function(v) trimws(as.character(v))
      key <- switch(tb$type,
        column = paste0("col:", hit$.col),
        grouped = paste0("ab:", txt(d[[1]][hit$.row]), "||", txt(d[[2]][hit$.row])),
        xy = if (isTRUE(tb$replicates)) "all" else paste0("ser:", hit$.col),
        nested = paste0("unit:", txt(d[[1]][hit$.row]), "||", txt(d[[2]][hit$.row])),
        "all")
      rv$sel_point <- list(row = hit$.row, col = hit$.col)
      rv$sel <- key
      shiny::updateSelectInput(session, "sel_choice", selected = key)
      select_cell(hit$.row, hit$.col, key)
      pw_log("INFO", "graph_click_point", kind = sub(":.*", "", key))
      return()
    }
    rv$sel_point <- NULL
    key <- switch(tb$type,
      column = { lv <- ord_levels(levels(column_long(tb)$group), current_order()); i <- round(ck$x)
        if (i >= 1 && i <= length(lv)) paste0("col:", lv[i]) },
      grouped = { l <- grouped_long(apply_order(tb, current_order())); a <- levels(l$A); b <- levels(l$B); i <- round(ck$x)
        if (i >= 1 && i <= length(a)) {
          if (gt == "interaction") paste0("a:", a[i]) else {
            j <- round((ck$x - i) / (0.8 / length(b)) + (length(b) + 1) / 2)
            j <- min(max(j, 1), length(b)); paste0("ab:", a[i], "||", b[j]) } } },
      nested = { lv <- levels(nested_long(apply_order(tb, current_order()))$group); i <- round(ck$x)
        if (i >= 1 && i <= length(lv)) paste0("grp:", lv[i]) },
      contingency = { lv <- rownames(contingency_matrix(apply_order(tb, current_order()))); i <- round(ck$x)
        if (i >= 1 && i <= length(lv)) paste0("row:", lv[i]) },
      xy = { l <- xy_long(tb); if (nrow(l)) {
        xr <- diff(range(l$x)) %||% 1; yr <- diff(range(l$y)) %||% 1
        cx <- if (isTRUE(gt == "dose_curve") && all(l$x > 0)) log10(l$x) else l$x
        xr <- diff(range(cx)); if (!is.finite(xr) || xr == 0) xr <- 1; if (!is.finite(yr) || yr == 0) yr <- 1
        k <- which.min(((cx - ck$x) / xr)^2 + ((l$y - ck$y) / yr)^2)
        if (!isTRUE(tb$replicates)) paste0("ser:", as.character(l$series[k])) else "all" } },
      NULL)
    if (!is.null(key)) {
      rv$sel <- key
      shiny::updateSelectInput(session, "sel_choice", selected = key)
      pw_log("INFO", "graph_click_select", kind = sub(":.*", "", key))
    }
  })

  # selecting a cell in the data panel rings the matching point in the interactive view
  shiny::observeEvent(input$sel_grid_select, {
    s <- input$sel_grid_select$select; shiny::req(rv$tbl, !is.null(s$r), !is.null(s$c))
    sc <- sel_rows_cols(input$sel_choice %||% "all", rv$tbl)
    r <- sc$rows[as.integer(s$r)]; cn <- sc$cols[as.integer(s$c)]
    new <- if (length(r) && !is.na(r) && length(cn) && !cn %in% sc$ro) list(row = r, col = cn) else NULL
    if (!identical(new, rv$sel_point)) rv$sel_point <- new
  })

  # data panel edits -> table (+ re-run the last analysis)
  shiny::observeEvent(input$sel_grid, {
    shiny::req(rv$tbl)
    sc <- sel_rows_cols(input$sel_choice %||% "all", rv$tbl)
    if (is_large_table(rv$tbl$data[sc$rows, sc$cols, drop = FALSE])) return()       # preview only
    d <- rhandsontable::hot_to_r(input$sel_grid)
    cur <- rv$tbl$data[sc$rows, sc$cols, drop = FALSE]
    if (nrow(d) != nrow(cur) || same_data(as.data.frame(d, check.names = FALSE), cur)) return()
    nd <- rv$tbl$data
    for (cn in setdiff(sc$cols, sc$ro)) nd[sc$rows, cn] <- d[[cn]]
    remember("edit in the graph data panel")
    rv$tbl$data <- nd
    main_grid_extra(main_grid_extra() + 1)
    pw_log("INFO", "graph_panel_edit", shape = pw_table_shape(rv$tbl))
    rerun_last()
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

  # what the chosen resolution means in practice
  output$dpi_note <- shiny::renderUI({
    s <- spec(); fmt <- input$g_format %||% "png"
    px <- c(round(s$width * s$dpi), round(s$height * s$dpi))
    use <- if (s$dpi < 300) "screens and slides" else if (s$dpi < 600) "most journals (photos, colour figures)"
           else if (s$dpi < 1000) "line art and fine detail" else "line art at the highest journal requirement (1000\u20131200 dpi)"
    shiny::div(class = "small text-muted mb-2",
      sprintf("%s \u00D7 %s pixels \u2014 suits %s.", format(px[1], big.mark = ","), format(px[2], big.mark = ","), use),
      if (fmt %in% c("pdf", "svg")) shiny::div("PDF and SVG are vector formats: they stay sharp at any size, so dpi does not affect them."),
      if (s$dpi >= 900 && fmt %in% c("png", "tiff")) shiny::div("Large file: exporting may take a few seconds."))
  })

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
    for (k in c("error", "center", "fill_style", "sig_style", "outline_mode")) shiny::updateRadioButtons(session, paste0("g_", k), selected = d[[k]])
    for (k in c("point_size", "point_alpha", "jitter", "bar_width", "bar_alpha", "line_width", "err_width", "base_size", "x_angle", "sig_size",
                "gap_title_x", "gap_title_y", "gap_ticks", "gap_legend"))
      shiny::updateSliderInput(session, paste0("g_", k), value = d[[k]])
    for (k in c("sp_sub_size", "sp_sub_alpha", "sp_sub_spread", "sp_unit_size", "vol_label_size")) shiny::updateSliderInput(session, paste0("g_", k), value = d[[k]])
    for (k in c("hm_row_size", "hm_col_size", "hm_value_size")) shiny::updateSliderInput(session, paste0("g_", k), value = 100)
    for (k in c("sp_show_subs", "sp_lines", "sp_legend", "sp_caption", "vol_lines", "vol_label_box", "hm_rows_cluster", "hm_cols_cluster",
                "hm_row_labels", "hm_col_labels", "hm_borders", "hm_values", "fo_values", "fo_ref_line")) shiny::updateCheckboxInput(session, paste0("g_", k), value = d[[k]])
    for (k in c("sp_colour", "hm_triangle", "fo_sort")) shiny::updateRadioButtons(session, paste0("g_", k), selected = d[[k]])
    shiny::updateSelectInput(session, "g_sp_unit_shape", selected = d$sp_unit_shape); shiny::updateNumericInput(session, "g_hm_zlim", value = 0)
    shiny::updateTextAreaInput(session, "g_vol_label_vars", value = "")
    for (k in c("caption_align", "hm_label_align")) shiny::updateRadioButtons(session, paste0("g_", k), selected = d[[k]])
    for (k in c("show_caption", "label_repel")) shiny::updateCheckboxInput(session, paste0("g_", k), value = d[[k]])
    shiny::updateSliderInput(session, "g_label_scale", value = 100)
    for (k in c("legend_layout", "legend_align", "legend_box")) shiny::updateRadioButtons(session, paste0("g_", k), selected = d[[k]])
    shiny::updateSliderInput(session, "g_pattern_spacing", value = 2.2); shiny::updateSliderInput(session, "g_pattern_lwd", value = 0.8)
    shiny::updateSliderInput(session, "g_legend_text_scale", value = 100); shiny::updateCheckboxInput(session, "g_legend_title", value = TRUE)
    shiny::updateSliderInput(session, "g_sig_offset", value = 0); shiny::updateSliderInput(session, "g_sig_spacing", value = 1)
    shiny::updateSliderInput(session, "g_axis_title_scale", value = 100); shiny::updateSliderInput(session, "g_axis_text_scale", value = 100)
    for (k in c("show_points", "bold_titles", "bold_axis_text", "y_log", "y_from_zero", "sig_show", "sig_hide_ns", "fit_line", "fit_ci", "ellipses", "point_labels", "y_break"))
      shiny::updateCheckboxInput(session, paste0("g_", k), value = d[[k]])
    for (k in c("palette", "theme", "font_family", "legend_pos")) shiny::updateSelectInput(session, paste0("g_", k), selected = d[[k]])
    shiny::updateSelectInput(session, "g_point_shape", selected = d$point_shape)
    for (k in c("title", "x_title", "y_title")) shiny::updateTextInput(session, paste0("g_", k), value = "")
    shiny::updateNumericInput(session, "g_y_min", value = NA); shiny::updateNumericInput(session, "g_y_max", value = NA)
    shiny::updateNumericInput(session, "g_y_break_from", value = NA); shiny::updateNumericInput(session, "g_y_break_to", value = NA)
    shiny::updateNumericInput(session, "g_width", value = 5); shiny::updateNumericInput(session, "g_height", value = 4)
    shiny::updateSliderInput(session, "g_dpi", value = 300)
  })
  shiny::observeEvent(rv$tbl$type, {
    shiny::updateSelectInput(session, "g_legend_pos", selected = default_spec(rv$tbl$type)$legend_pos)
    if (isTRUE(rv$g_auto_size)) { shiny::updateNumericInput(session, "g_width", value = 5); shiny::updateNumericInput(session, "g_height", value = 4); rv$g_auto_size <- FALSE }
  })
  # a size enlarged automatically for a big heatmap goes back to the default for other graphs
  shiny::observeEvent(input$g_graph_type, {
    if (isTRUE(rv$g_auto_size) && !input$g_graph_type %in% c("heatmap", "corr_heatmap")) {
      shiny::updateNumericInput(session, "g_width", value = 5); shiny::updateNumericInput(session, "g_height", value = 4); rv$g_auto_size <- FALSE }
  }, ignoreInit = TRUE)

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

  # ---- decision map (Learn page) --------------------------------------------------------
  output$dt_step <- shiny::renderUI({
    path <- rv$dt_path; id <- utils::tail(path, 1); n <- DTREE[[id]]
    go <- function(to) sprintf("Shiny.setInputValue('dt_go', '%s', {priority: 'event'})", to)
    crumbs <- if (length(path) > 1) shiny::div(class = "pw-dt-crumbs small text-muted",
      lapply(seq_len(length(path) - 1), function(i) {
        from <- DTREE[[path[i]]]; chosen <- Filter(function(o) o$to == path[i + 1], from$opts)[[1]]
        shiny::span(class = "pw-dt-crumb", chosen$label) }))
    body <- if (!isTRUE(n$leaf)) shiny::tagList(
      shiny::h5(class = "mt-1", n$q),
      if (!is.null(n$help)) shiny::p(class = "small text-muted", n$help),
      shiny::div(class = "pw-steps", lapply(n$opts, function(o) shiny::tags$button(type = "button", class = "btn pw-step", onclick = go(o$to),
        shiny::div(class = "pw-step-label", o$label), if (!is.null(o$hint)) shiny::div(class = "pw-step-why", o$hint)))))
    else if (isTRUE(n$power)) shiny::tagList(
      shiny::h5(class = "mt-1", shiny::icon("calculator"), " Use the sample size calculator"),
      shiny::p(n$why), shiny::p(class = "small text-muted", "Example: ", n$example),
      shiny::actionButton("dt_use_power", "Open the sample size calculator", class = "btn-primary"))
    else shiny::tagList(
      shiny::div(class = "pw-reco mt-1", shiny::icon("circle-check"), " ", shiny::strong(n$label %||% TESTS[[n$test]]$label), " ", if (!is.null(TEST_COMBO_WHY[[n$test]])) info_tip(TEST_COMBO_WHY[[n$test]])),
      shiny::tags$dl(class = "pw-dt-leafinfo mt-2",
        shiny::tags$dt("Why"), shiny::tags$dd(n$why),
        shiny::tags$dt("Data layout"), shiny::tags$dd(sprintf("%s table: %s", TABLE_TYPES[[n$type]]$label, TABLE_TYPES[[n$type]]$what)),
        shiny::tags$dt("Assumptions"), shiny::tags$dd(n$assumptions),
        shiny::tags$dt("Example"), shiny::tags$dd(n$example),
        if (!is.null(n$alt)) shiny::tagList(shiny::tags$dt("If that doesn't fit"), shiny::tags$dd(TESTS[[n$alt]]$label)),
        shiny::tags$dt("References"), shiny::tags$dd(class = "small", paste(cite(TEST_REFS[[n$test]] %||% character()), collapse = " \u2022 "))),
      shiny::div(class = "d-flex gap-2 flex-wrap",
        shiny::actionButton("dt_use_sample", "Try it with sample data", class = "btn-primary"),
        shiny::actionButton("dt_use_empty", "Enter my own data", class = "btn-outline-primary"),
        if (identical(n$type, "dataset")) shiny::actionButton("dt_use_assistant", "Bring a file to the data assistant", class = "btn-outline-secondary", icon = shiny::icon("wand-magic-sparkles"))))
    shiny::tagList(crumbs, body,
      shiny::div(class = "d-flex gap-2 mt-3",
        if (length(path) > 1) shiny::actionButton("dt_back", "\u2190 Back", class = "btn-sm btn-outline-secondary"),
        if (length(path) > 1) shiny::actionButton("dt_restart", "Start again", class = "btn-sm btn-outline-secondary")))
  })
  output$dt_flow <- shiny::renderUI({
    z <- input$dt_zoom %||% 0.6
    rootx <- (12 + dt_flow_layout(dt_flow_tree())$col * 166 + 78) * z     # centre of the first question
    shiny::tagList(shiny::HTML(dt_flow_svg(TRUE, z)),
      shiny::tags$script(shiny::HTML(sprintf("setTimeout(function(){var f=document.querySelector('.pw-flow'); if(f) f.scrollLeft=Math.max(0, %g - f.clientWidth/2);}, 50);", rootx))))
  })
  output$dt_flow_dl <- shiny::downloadHandler(filename = "plotwise_which_test_flowchart.svg", content = function(file) writeLines(dt_flow_svg(FALSE, 1), file))
  shiny::observeEvent(input$dt_jump, {
    p <- strsplit(input$dt_jump, "|", fixed = TRUE)[[1]]; shiny::req(all(p %in% names(DTREE)))
    if (isTRUE(DTREE[[utils::tail(p, 1)]]$power)) { bslib::nav_select("nav", "power"); return() }
    rv$dt_path <- p; bslib::nav_select("dt_tabs", "Step by step")
  })
  shiny::observeEvent(input$dt_go, { shiny::req(input$dt_go %in% names(DTREE)); rv$dt_path <- c(rv$dt_path, input$dt_go) })
  shiny::observeEvent(input$dt_back, rv$dt_path <- utils::head(rv$dt_path, -1))
  shiny::observeEvent(input$dt_restart, rv$dt_path <- "start")
  shiny::observeEvent(input$dt_use_power, bslib::nav_select("nav", "power"))
  dt_use <- function(sample) {
    n <- DTREE[[utils::tail(rv$dt_path, 1)]]; shiny::req(isTRUE(n$leaf), !is.null(n$test))
    ex <- if (sample) example_for_test(n$test, n$type)
    tb <- if (!sample) empty_table(n$type) else example_table(ex)
    if (n$test %in% c("welch_t", "student_t", "mann_whitney", "paired_t", "wilcoxon_paired", "roc") && sample && n$type == "column" && ncol(tb$data) > 2) tb$data <- tb$data[1:2]
    if (n$test %in% c("paired_t", "wilcoxon_paired", "rm_anova", "friedman")) tb$paired <- TRUE
    if (sample && n$test == "logistic") { tb$roles$outcome <- "Low birth weight"; tb$reference[["Low birth weight"]] <- "Yes" }
    pw_log("INFO", "decision_map_used", test = n$test, sample = sample)
    load_table(tb, popup = FALSE, goal = n$goal, graph = if (n$test == "roc") "roc" else if (n$test == "dose_response") "dose_curve" else NULL)
    rv$preset_test <- n$test
    if (sample) apply_presets(EXAMPLES[[ex]])
    bslib::nav_select("nav", if (sample) "analyze" else "data")
    shiny::showNotification(sprintf("Set up for %s. %s", n$label %||% TESTS[[n$test]]$label,
                                    if (sample) "Click 'Run analysis' to see the result." else "Enter your data, then go to Analyze."), duration = 6)
  }
  shiny::observeEvent(input$dt_use_sample, dt_use(TRUE))
  shiny::observeEvent(input$dt_use_empty, dt_use(FALSE))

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
    shiny::div(class = "alert alert-light small mb-2", d$what,
      if (length(d$examples)) shiny::tags$details(class = "mt-1", open = NA, shiny::tags$summary(shiny::strong("Examples")),
        shiny::tags$ul(class = "mb-0 ps-3", lapply(d$examples, shiny::tags$li))))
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
    bslib::card(bslib::card_header("How power changes with sample size"), shiny::imageOutput("power_curve", height = "auto"))
  })

  # Drawn as an image at the panel's width and shown with a fixed aspect ratio, so the
  # browser never stretches it while the window is being resized.
  curve_width <- shiny::debounce(shiny::reactive(session$clientData$output_power_curve_width), 300)
  output$power_curve <- shiny::renderImage({
    r <- power_res(); shiny::req(is.null(r$error), r$curve)
    w <- max(400, min(1400, curve_width() %||% 700)); h <- round(min(420, max(240, w * 0.42)))
    d <- r$curve[is.finite(r$curve$n), ]
    nn <- if (!is.null(r$power)) r$p$n else r$groups[[1]]
    lab <- names(r$groups)[1]
    p <- ggplot2::ggplot(d, ggplot2::aes(n, power)) +
      ggplot2::geom_hline(yintercept = 0.8, linetype = 2, colour = "grey50") +
      ggplot2::geom_line(linewidth = 1, colour = "#2457C5") +
      ggplot2::geom_vline(xintercept = nn, colour = "#D55E00") +
      ggplot2::annotate("label", x = nn, y = 0.1, label = paste("n =", nn), colour = "#D55E00") +
      ggplot2::scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
      ggplot2::coord_cartesian(xlim = c(0, max(nn * 2, stats::quantile(d$n, 0.9, na.rm = TRUE)))) +
      ggplot2::labs(x = paste("Sample size \u2014", tolower(lab)), y = "Power") + ggplot2::theme_classic(base_size = 14)
    f <- tempfile(fileext = ".png"); pr <- min(3, max(1, session$clientData$pixelratio %||% 1))
    ggplot2::ggsave(f, p, width = w / 96, height = h / 96, dpi = 96 * pr, device = "png", bg = "white")
    list(src = f, contentType = "image/png", alt = "Power curve", style = sprintf("width:100%%;height:auto;aspect-ratio:%d/%d;", w, h))
  }, deleteFile = TRUE)

  # ---- experimental design: declaration, analysis level, override -------------------------
  dz <- design_server(input, output, session, rv, list(load_table = load_table, remember = remember, rerun_last = rerun_last))

  # ---- data assistant (mixed column types, reshaping, recommendation) -----------------------
  assistant <- assistant_server(input, output, session, rv, list(load_table = load_table,
    replace_data = function(d, log) {                       # cleaned data back into the current table (undoable)
      remember("clean data"); rv$tbl$data <- d
      rv$tbl$prep_log <- rbind(rv$tbl$prep_log, log); rv$result <- NULL; refresh_grid() }))

  # ---- specialised modules (qPCR, batch correction) --------------------------------------
  modules_server(input, output, session, list(load_table = load_table, main_table = function() shiny::isolate(rv$tbl)))
}

# small helpers for rendering tables/checks -------------------------------------------

#' The graph-style settings of style_panels(prefix) read back into a graph spec: colours (and
#' per-group colours prefix + "col_i", patterns prefix + "pat_i"), points & lines, axes & titles,
#' text, legend and significance. Shared by the Graph page ("g_") and module graphs.
style_spec_from <- function(input, prefix, n_colours = 0, n_patterns = 0) {
  i <- function(x) input[[paste0(prefix, x)]]
  blank <- function(x) if (is.null(x) || !nzchar(trimws(x))) NULL else x
  s <- list(
    palette = i("palette"), colors = vapply(seq_len(n_colours), function(k) i(paste0("col_", k)) %||% NA_character_, ""),
    fill_style = i("fill_style"), bar_alpha = i("bar_alpha"), outline_mode = i("outline_mode"), outline_col = i("outline_col"),
    patterns = if (identical(i("fill_style"), "pattern")) vapply(seq_len(n_patterns), function(k) i(paste0("pat_", k)) %||% NA_character_, "") else character(),
    pattern_spacing = i("pattern_spacing"), pattern_lwd = i("pattern_lwd"),
    point_size = i("point_size"), point_alpha = i("point_alpha"), point_shape = if (!is.null(i("point_shape"))) as.integer(i("point_shape")),
    jitter = i("jitter"), bar_width = i("bar_width"), line_width = i("line_width"), err_width = i("err_width"),
    title = i("title") %||% "", x_title = blank(i("x_title")), y_title = blank(i("y_title")),
    y_min = i("y_min") %||% NA, y_max = i("y_max") %||% NA, x_angle = i("x_angle"),
    gap_title_x = i("gap_title_x"), gap_title_y = i("gap_title_y"), gap_ticks = i("gap_ticks"),
    theme = i("theme"), base_size = i("base_size"), font_family = i("font_family"), bold_titles = i("bold_titles"),
    axis_title_scale = if (!is.null(i("axis_title_scale"))) i("axis_title_scale") / 100, axis_text_scale = if (!is.null(i("axis_text_scale"))) i("axis_text_scale") / 100,
    bold_axis_text = i("bold_axis_text"), show_caption = i("show_caption"), caption_align = i("caption_align"),
    legend_pos = i("legend_pos"), legend_layout = i("legend_layout"), legend_align = i("legend_align"), legend_box = i("legend_box"),
    legend_text_scale = if (!is.null(i("legend_text_scale"))) i("legend_text_scale") / 100, legend_title = i("legend_title"), gap_legend = i("gap_legend"),
    sig_style = i("sig_style"), sig_size = i("sig_size"), sig_offset = if (!is.null(i("sig_offset"))) i("sig_offset") / 100)
  Filter(Negate(is.null), s)
}

knitr_table <- function(df, max_rows = 300, show_rows = 200) {
  if (is.null(df) || !nrow(df)) return("<p class='text-muted small'>Nothing to show.</p>")
  note <- ""
  if (nrow(df) > max_rows) {                                         # e.g. a volcano result for 20,000 genes
    note <- sprintf("<p class='small text-muted mb-1'>Showing the first %d of %s rows (sorted as in the analysis). 'Results to Excel' has every row.</p>", show_rows, format(nrow(df), big.mark = ","))
    df <- utils::head(df, show_rows)
  }
  esc <- function(x) htmltools::htmlEscape(as.character(x))
  head <- paste0("<tr>", paste0("<th>", esc(names(df)), "</th>", collapse = ""), "</tr>")
  body <- paste0(apply(df, 1, function(r) paste0("<tr>", paste0("<td>", esc(ifelse(is.na(r), "", r)), "</td>", collapse = ""), "</tr>")), collapse = "")
  paste0(note, "<div class='table-responsive'><table class='table table-sm table-hover pw-table'><thead>", head, "</thead><tbody>", body, "</tbody></table></div>")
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
