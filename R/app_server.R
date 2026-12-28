# Server -----------------------------------------------------------------------------


same_data <- function(a, b) {
  if (is.null(a) || is.null(b) || !identical(dim(a), dim(b)) || !identical(names(a), names(b))) return(FALSE)
  norm <- function(d) vapply(d, function(v) { v <- as.character(v); v[is.na(v) | v == "NA"] <- ""; v }, character(nrow(d)))
  identical(norm(a), norm(b))
}

# Read an imported file; for Column tables, convert long (group, value) layouts to wide.
read_import <- function(path, name, type) {
  ext <- tolower(tools::file_ext(name))
  d <- if (ext %in% c("xlsx", "xls")) as.data.frame(readxl::read_excel(excel_path(path)), check.names = FALSE)
       else utils::read.csv(path, check.names = FALSE, stringsAsFactors = FALSE,
                            sep = if (ext == "txt") "\t" else ",")
  # repeated column names break the table grid: make them unique (a second "Control" becomes "Control 1")
  names(d) <- make.unique(names(d), sep = " ")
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

  rv <- shiny::reactiveValues(tbl = NULL, result = NULL, graph_seen = FALSE, preset_goal = NULL, preset_graph = NULL, g_order = NULL, sel = NULL, sel_point = NULL,
                              dt_path = "start", preset_test = NULL, override_reason = NULL, run_after_reason = FALSE, last_import = NULL, guide = NULL,
                              panels = list(), panel_seq = 0L, study_plan = NULL, run_history = list(), methods_log = list(), sensitivity = NULL,
                              annotations = list(), ann_seq = 0L, inset_img = NULL)
  pin_panel <- function(label, plot, meta = list()) {
    rv$panel_seq <- (rv$panel_seq %||% 0L) + 1L
    id <- sprintf("panel_%d", rv$panel_seq)
    pn <- composer_panel(id = id, label = label, plot = plot, source = meta$source %||% "main",
                         tbl = meta$tbl %||% NULL, spec = meta$spec %||% NULL,
                         result_test = meta$result_test %||% NULL, result_opts = meta$result_opts %||% NULL)
    rv$panels <- c(rv$panels, list(pn))
    shiny::showNotification(sprintf("Pinned '%s' (%d panel%s in Figure board).", label, length(rv$panels), if (length(rv$panels) == 1L) "" else "s"), duration = 3.5)
    invisible(id)
  }
  apply_spec_to_inputs <- function(st) {
    if (is.null(st) || !is.list(st)) return(invisible())
    if (!is.null(st$error)) shiny::updateSelectInput(session, "g_error", selected = st$error)   # a drop-down, not radio buttons
    for (k in intersect(c("center", "fill_style", "sig_style", "outline_mode", "title_align", "caption_align", "hm_label_align",
                          "legend_layout", "legend_align", "legend_box", "sp_colour", "hm_triangle", "fo_sort",
                          "panel_border", "panel_bg", "waterfall_mode", "dumbbell_sort", "parallel_scale", "thresh_preset"), names(st)))
      shiny::updateRadioButtons(session, paste0("g_", k), selected = st[[k]])
    for (k in intersect(c("point_size", "point_alpha", "point_stroke", "jitter", "bar_width", "bar_alpha", "line_width", "err_width",
                          "base_size", "x_angle", "sig_size", "gap_title_x", "gap_title_y", "gap_ticks", "gap_legend",
                          "pattern_spacing", "pattern_lwd", "dpi", "ridge_overlap", "loess_span",
                          "legend_x", "legend_y", "peak_prom"), names(st)))
      if (is.finite(suppressWarnings(as.numeric(st[[k]])))) shiny::updateSliderInput(session, paste0("g_", k), value = as.numeric(st[[k]]))
    if ("frame_lwd" %in% names(st)) {
      fw <- suppressWarnings(as.numeric(st$frame_lwd))
      shiny::updateSliderInput(session, "g_frame_lwd", value = if (length(fw) == 1L && is.finite(fw) && fw > 0) fw else 0)
    }
    if (!is.null(st$axis_title_scale)) shiny::updateSliderInput(session, "g_axis_title_scale", value = round(as.numeric(st$axis_title_scale) * 100))
    if (!is.null(st$axis_text_scale))  shiny::updateSliderInput(session, "g_axis_text_scale",  value = round(as.numeric(st$axis_text_scale) * 100))
    if (!is.null(st$legend_text_scale)) shiny::updateSliderInput(session, "g_legend_text_scale", value = round(as.numeric(st$legend_text_scale) * 100))
    if (!is.null(st$sig_spacing)) shiny::updateSliderInput(session, "g_sig_spacing", value = as.numeric(st$sig_spacing))
    if (!is.null(st$sig_offset))  shiny::updateSliderInput(session, "g_sig_offset",  value = round(as.numeric(st$sig_offset) * 100))
    for (k in intersect(c("flip", "panels", "show_points", "show_values", "bold_titles", "bold_axis_text", "show_caption", "legend_title",
                          "y_log", "x_log", "y_reverse", "x_reverse", "y_from_zero", "ridge_median", "ridge_overlay", "sig_show", "sig_hide_ns", "sig_custom",
                          "minor_ticks", "legend_frame", "vary_shapes", "custom_linetypes", "bar_connect", "err_upper", "bar_sig_shade",
                          "ba_mean", "rm_numeric_x", "rm_band", "actogram_double", "actogram_one_colour", "km_ci", "km_censor", "km_risk", "km_median",
                          "peak_auto", "peak_arrow", "curve_drop_mid", "curve_eq_box"), names(st)))
      shiny::updateCheckboxInput(session, paste0("g_", k), value = isTRUE(st[[k]]))
    for (k in intersect(c("palette", "theme", "font_family", "grid", "aspect", "legend_pos", "y_num_fmt", "x_num_fmt", "ref_linetype",
                          "point_shape", "graph_type", "y2_linetype", "curve_model"), names(st)))
      if (!is.null(st[[k]])) shiny::updateSelectInput(session, paste0("g_", k), selected = as.character(st[[k]]))
    for (k in intersect(c("title", "subtitle", "caption_custom", "x_title", "y_title", "hline_label", "vline_label",
                          "y2_title", "top_x_label", "thresh_breaks", "thresh_cols"), names(st)))
      if (!is.null(st[[k]])) shiny::updateTextInput(session, paste0("g_", k), value = as.character(st[[k]]))
    for (k in c("y_min", "y_max", "x_min", "x_max", "hline_y", "vline_x", "yband_min", "yband_max", "width", "height",
                "y2_min", "y2_max", "top_x_scale", "top_x_offset", "peak_n", "actogram_ymax")) {
      if (k %in% names(st)) shiny::updateNumericInput(session, paste0("g_", k), value = if (is.null(st[[k]]) || is.na(st[[k]])) NA else as.numeric(st[[k]]))
    }
    if (!is.null(st$bar_connect_col) && nzchar(st$bar_connect_col)) {
      shinyjs::runjs(sprintf("if (typeof pwSetColour === 'function') pwSetColour('g_bar_connect_col', '%s');", st$bar_connect_col))
    }
  }
  grid_version <- shiny::reactiveVal(0)
  refresh_grid <- function() grid_version(grid_version() + 1)
  # The Data-page grid and the Graph-page data panel edit the same table. Each one is
  # redrawn only when the *other* one changed the data, so typing is never interrupted.
  main_grid_extra <- shiny::reactiveVal(0)
  panel_extra <- shiny::reactiveVal(0)
  drawer_open <- shiny::reactiveVal(FALSE)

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
  # the qPCR, batch and biochem pages keep their own history (see modules_server / biochem_server)
  on_module_page <- function() isTRUE(input$nav %in% c("qpcr", "batch", "psm", "biochem", "drosophila"))
  shiny::observeEvent(input$pw_undo, { if (on_module_page()) return(); shiny::req(rv$tbl); restore("undo", "redo", "undo") })
  shiny::observeEvent(input$pw_redo, { if (on_module_page()) return(); shiny::req(rv$tbl); restore("redo", "undo", "redo") })
  undo_ui <- function() {
    nu <- length(hist$undo); nr <- length(hist$redo)
    key <- if (grepl("Mac", session$request$HTTP_USER_AGENT %||% "")) c("\u2318Z", "\u21E7\u2318Z") else c("Ctrl+Z", "Ctrl+Y")
    btn <- function(id, icon, label, n, tip) shiny::tags$button(type = "button", class = "btn btn-sm btn-outline-secondary",
      title = tip, disabled = if (n == 0) NA, onclick = sprintf("Shiny.setInputValue('%s', Date.now(), {priority: 'event'})", id),
      shiny::icon(icon), shiny::span(class = "pw-undo-label", paste0(" ", label)))
    shiny::div(class = "pw-undo d-flex gap-1 mb-2",
      btn("pw_undo", "rotate-left", "Undo", nu, sprintf("Undo (%s)%s", key[1], if (nu) paste0(": ", hist$undo[[nu]]$what) else "")),
      btn("pw_redo", "rotate-right", "Redo", nr, sprintf("Redo (%s)%s", key[2], if (nr) paste0(": ", hist$redo[[nr]]$what) else "")))
  }
  output$undo_ui_data <- shiny::renderUI(undo_ui())
  output$undo_ui_graph <- shiny::renderUI(undo_ui())

  # ---- non-blocking inline guidance strip -------------------------------------
  show_next <- function(title, intro, steps, page = NULL, force = FALSE) {
    if (!isTRUE(input$guide_on) && !force) return(invisible())
    rv$guide <- list(page = page %||% shiny::isolate(input$nav), title = title, intro = intro, steps = steps)
  }

  render_guide_bar <- function(page) {
    if (!isTRUE(input$guide_on)) return(NULL)
    g <- rv$guide
    if (is.null(g) || !identical(g$page, page)) return(NULL)
    shiny::div(class = "pw-guide-bar",
      shiny::div(class = "pw-guide-head",
        shiny::span(class = "pw-guide-icon", shiny::icon("lightbulb")),
        shiny::div(class = "pw-guide-copy",
          shiny::strong(g$title),
          if (nzchar(g$intro %||% "")) shiny::span(class = "pw-guide-intro", " \u2014 ", g$intro)),
        shiny::tags$button(type = "button", class = "pw-guide-dismiss", title = "Dismiss hint", `aria-label` = "Dismiss hint",
                           onclick = "Shiny.setInputValue('guide_dismiss', Date.now(), {priority: 'event'})", "\u00D7")),
      if (length(g$steps)) shiny::div(class = "pw-guide-pills", lapply(g$steps, function(s) {
        shiny::tags$button(type = "button", class = "btn btn-sm pw-guide-pill", title = s$why,
          onclick = sprintf("Shiny.setInputValue('next_step', '%s', {priority: 'event'})", s$id),
          s$label)
      })))
  }
  output$guide_bar_data <- shiny::renderUI(render_guide_bar("data"))
  output$guide_bar_analyze <- shiny::renderUI(render_guide_bar("analyze"))
  output$guide_bar_graph <- shiny::renderUI(render_guide_bar("graph"))
  shiny::observeEvent(input$guide_dismiss, { rv$guide <- NULL })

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
    rv$guide <- NULL
    id <- input$next_step
    if (id %in% c("go_data", "go_analyze", "go_graph", "go_power")) {
      if (id == "go_power") prefill_power()
      bslib::nav_select("nav", sub("go_", "", id))
    } else if (startsWith(id, "run:")) {
      shiny::updateSelectInput(session, "test_choice", selected = sub("run:", "", id))
      shinyjs::runjs("var d = document.getElementById('pw-override-details'); if (d) d.open = true;")
      shinyjs::delay(150, shinyjs::click("run"))
    } else if (startsWith(id, "graph:")) {
      shiny::updateSelectInput(session, "g_graph_type", selected = sub("graph:", "", id))
      rv$graph_seen <- TRUE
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
      shinyjs::runjs("pwGraphSection('Export');")
    } else if (startsWith(id, "jump_example:")) {
      jump_to_test(sub("jump_example:", "", id), with_example = TRUE)
    } else if (startsWith(id, "jump_plot_example:")) {
      jump_to_plot(sub("jump_plot_example:", "", id), with_example = TRUE)
    }
  })

  # ---- start page ------------------------------------------------------------
  load_table <- function(tbl, popup = TRUE, goal = NULL, graph = NULL, preset_test = NULL) {
    from_view(NULL)   # a Start pick sets it again when the page changes; other routes (Quick Jump, import) have no Start page to go back to
    came_from(NULL)   # a module or Learn hand-off sets it again right after loading
    pw_log("INFO", "table_loaded", shape = pw_table_shape(tbl), sample = popup)
    old_type <- shiny::isolate(rv$tbl$type)
    gr <- graph %||% unname(GRAPH_TYPES[[tbl$type]][1])
    rv$tbl <- tbl; rv$result <- NULL; rv$preset_goal <- goal; rv$preset_graph <- gr; rv$g_order <- NULL; rv$sel <- NULL; rv$last_run <- NULL; rv$preset_test <- preset_test
    rv$guide <- NULL; rv$run_history <- list(); rv$sensitivity <- NULL; rv$annotations <- list(); rv$inset_img <- NULL; drawer_open(FALSE)
    hist$undo <- list(); hist$redo <- list(); rv$sel_point <- NULL   # new table: new history, no selection
    rv$override_reason <- NULL; rv$run_after_reason <- FALSE
    if (tbl$type == "nested") shiny::updateRadioButtons(session, "nest_level", selected = if (identical(preset_test, "mixed_model")) "mixed" else "unit")
    refresh_grid()
    # options that change what kind of picture a graph is (set by a hand-off from a module) must not stay on for the next table;
    # a hand-off applies its own settings right after loading, so these resets come first
    for (k in c("flip", "panels", "rm_numeric_x", "rm_band", "ridge_overlay", "ba_mean", "actogram_one_colour")) shiny::updateCheckboxInput(session, paste0("g_", k), value = FALSE)
    shiny::updateCheckboxInput(session, "g_actogram_double", value = TRUE); shiny::updateNumericInput(session, "g_actogram_ymax", value = NA)
    # the same for what belongs to the previous data: titles, axis limits and reference lines (styles such as palette and fonts stay)
    for (k in c("title", "subtitle", "caption_custom", "x_title", "y_title", "hline_label", "vline_label", "y2_title", "top_x_label")) shiny::updateTextInput(session, paste0("g_", k), value = "")
    for (k in c("y_min", "y_max", "x_min", "x_max", "hline_y", "vline_x", "yband_min", "yband_max", "y_break_from", "y_break_to", "y2_min", "y2_max")) shiny::updateNumericInput(session, paste0("g_", k), value = NA)
    shiny::updateCheckboxInput(session, "paired", value = isTRUE(tbl$paired))
    shiny::updateCheckboxInput(session, "replicates", value = isTRUE(tbl$replicates))
    shiny::updateSelectInput(session, "g_graph_type", choices = GRAPH_TYPES[[tbl$type]], selected = gr)
    if (!identical(old_type, tbl$type)) {
      shiny::updateSelectInput(session, "g_legend_pos", selected = default_spec(tbl$type)$legend_pos)
    }
    bslib::nav_select("nav", "data")
    if (popup) show_next(sprintf("Your %s table is ready", TABLE_TYPES[[tbl$type]]$label),
                         "Edit values in the grid or paste from Excel. When ready:",
                         next_steps_after_data(tbl), page = "data")
  }
  jump_to_test <- function(id, with_example = FALSE) {
    shiny::req(is.character(id), length(id) == 1, nzchar(id))
    if (startsWith(id, "mod:")) {
      bslib::nav_select("nav", sub("^mod:", "", id))
      pw_log("INFO", "quick_jump", target = id, example = FALSE)
      return(invisible())
    }
    shiny::req(id %in% names(TESTS))
    gl <- goal_for_test(id)
    gr <- default_graph_for_test(id)
    if (isTRUE(with_example)) {
      ex_id <- quick_jump_example(id)
      e <- EXAMPLES[[ex_id]]
      tbl <- example_table(ex_id)
      if (id == "roc" && !is.null(tbl$data) && ncol(tbl$data) > 2) {
        tbl$data <- tbl$data[, 1:2, drop = FALSE]
      } else if (id %in% c("paired_t", "wilcoxon_paired", "bland_altman")) {
        tbl$paired <- TRUE
      } else if (id %in% c("one_sample_t", "one_sample_wilcox") && tbl$type == "column") {
        tbl$data <- tbl$data[, 1, drop = FALSE]
      } else if (id == "mcnemar" && tbl$type == "contingency") {
        tbl$data <- stats::setNames(data.frame(c("Before +", "Before \u2212"), c(28, 14), c(5, 33), check.names = FALSE), c("Before", "After +", "After \u2212"))
      } else if (id == "diag_2x2" && tbl$type == "contingency") {
        tbl$data <- stats::setNames(data.frame(c("Test +", "Test \u2212"), c(42, 8), c(6, 44), check.names = FALSE), c("Result", "Disease +", "Disease \u2212"))
      } else if (id == "cohens_kappa" && tbl$type == "contingency") {
        tbl$data <- data.frame(`Rater 1` = c("Low", "Mod", "High"), Low = c(18, 3, 1), Mod = c(2, 22, 4), High = c(0, 3, 17), check.names = FALSE)
      } else if (id == "goodness_of_fit" && tbl$type == "contingency") {
        tbl$data <- data.frame(Group = "Observed", `Cat A` = 45, `Cat B` = 32, `Cat C` = 23, check.names = FALSE)
      }
      load_table(tbl, popup = FALSE, goal = gl, graph = gr, preset_test = id)
      if (!is.null(e$preset) && identical(e$goal, gl)) apply_presets(e)
      show_next(sprintf("Ready for %s (example loaded)", TESTS[[id]]$label),
                "Inspect or edit the values, or go straight to Analyze \u2014 Plotwise has pre-selected this test.",
                list(list(id = "go_analyze", label = "Go to Analyze", why = "Review options and run the test")),
                page = "data")
    } else {
      tbl <- template_for_test(id)
      load_table(tbl, popup = FALSE, goal = gl, graph = gr, preset_test = id)
      show_next(sprintf("Starter table for %s", TESTS[[id]]$label),
                quick_jump_hint(id),
                list(list(id = paste0("jump_example:", id), label = "Load matching example instead",
                          why = "Try a worked published dataset first")),
                page = "data")
    }
    pw_log("INFO", "quick_jump", target = id, example = isTRUE(with_example))
  }
  jump_to_plot <- function(key, with_example = FALSE) {
    shiny::req(is.character(key), length(key) == 1L, nzchar(key))
    it <- plot_gallery_start_lookup()[[key]]
    shiny::req(it)
    if (isTRUE(with_example)) {
      e <- EXAMPLES[[it$example]]
      tbl <- example_table(it$example)
      if (identical(it$graph, "roc") && !is.null(tbl$data) && ncol(tbl$data) > 2L) {
        tbl$data <- tbl$data[, 1:2, drop = FALSE]
      } else if (isTRUE(it$paired)) {
        tbl$paired <- TRUE
      } else if (identical(it$type, "dataset") && it$graph %in% c("pred_prob", "roc_compare") && "Low birth weight" %in% names(tbl$data)) {
        tbl$roles$outcome <- "Low birth weight"
      }
      gl <- it$goal %||% e$goal
      load_table(tbl, popup = FALSE, goal = gl, graph = it$graph, preset_test = it$test)
      if (!is.null(e$preset) && identical(e$goal, gl)) apply_presets(e)
      if (!is.null(it$test) && it$test %in% names(TESTS)) {
        opts <- list(alpha = as.numeric(input$alpha %||% 0.05), mu = input$mu %||% 0,
                     x_scale = if (!is.null(e$preset$dr_scale)) e$preset$dr_scale else "auto",
                     fix_bottom = e$preset$dr_fix_bottom %||% NA_real_, fix_top = NA_real_,
                     posthoc = "tukey", vol_groups = c("Control", "Treated"),
                     roc_vars = if (identical(it$test, "roc_compare")) c("Age (years)", "Weight (lb)") else NULL)
        res <- tryCatch(run_analysis(tbl, it$test, opts), error = function(err) NULL)
        if (!is.null(res)) {
          rv$result <- res
          rv$last_run <- list(test = it$test, opts = opts, advice = NULL)
        }
      }
      rv$graph_seen <- TRUE
      bslib::nav_select("nav", "graph")
      show_next(sprintf("Viewing %s (example data)", it$label),
                "Fine-tune colours, orientation, theme and labels on the left, or inspect the values in 2 Data.",
                list(list(id = "go_data", label = "Replace with my data", why = "Inspect or paste values into this layout"),
                     list(id = "go_analyze", label = "View statistics", why = "See full test tables & report")),
                page = "graph")
    } else {
      tbl <- template_for_plot(it$graph, it$type)
      load_table(tbl, popup = FALSE, goal = it$goal, graph = it$graph, preset_test = it$test)
      show_next(sprintf("Starter table for %s", it$label),
                sprintf("Enter or paste your measurements (%s layout), then switch to 4 Graph or 3 Analyze.", it$type_label),
                list(list(id = paste0("jump_plot_example:", it$key), label = "Load matching example instead",
                          why = "Preview this plot immediately with worked data")),
                page = "data")
    }
    pw_log("INFO", "plot_gallery_jump", target = it$key, example = isTRUE(with_example))
  }
  shiny::observeEvent(input$start_jump_go, jump_to_test(input$start_jump_test, with_example = FALSE))
  shiny::observeEvent(input$start_jump_example, jump_to_test(input$start_jump_test, with_example = TRUE))
  # remember which Start sub-page (tests, plots, layouts) the user left from, so Data and Graph can link back to it
  START_VIEW_LABELS <- c(tests = "all tests", plots = "the plot gallery", layouts = "the data layouts")
  last_nav <- shiny::reactiveVal("start"); from_view <- shiny::reactiveVal(NULL)
  shiny::observeEvent(input$nav, {
    if (identical(last_nav(), "start") && !identical(input$nav, "start")) {
      v <- input$start_views %||% "home"; from_view(if (v %in% names(START_VIEW_LABELS)) v else NULL)
    }
    last_nav(input$nav)
  }, ignoreInit = TRUE)
  # A module page or a Learn card that sent its graph to the Graph editor: label, top-level page,
  # sub-tabs to reselect (navset id = value) and optional JavaScript (e.g. reopen a Learn card).
  came_from <- shiny::reactiveVal(NULL)
  set_came_from <- function(label, nav, subs = list(), js = NULL) came_from(list(label = label, nav = nav, subs = subs, js = js))
  back_link_ui <- function() {
    cf <- came_from()
    if (!is.null(cf)) return(shiny::div(class = "pw-backbar",
      shiny::actionLink("back_to_origin", shiny::span(shiny::icon("arrow-left"), sprintf(" Back to %s", cf$label)))))
    v <- from_view(); if (is.null(v)) return(NULL)
    shiny::div(class = "pw-backbar", shiny::actionLink("back_to_start_view", shiny::span(shiny::icon("arrow-left"), sprintf(" Back to %s", START_VIEW_LABELS[[v]])))) }
  shiny::observeEvent(input$back_to_origin, { cf <- came_from(); shiny::req(cf)
    bslib::nav_select("nav", cf$nav)
    for (k in names(cf$subs)) bslib::nav_select(k, cf$subs[[k]])
    if (length(cf$js)) shinyjs::runjs(cf$js) })
  output$back_to_start_data <- shiny::renderUI(back_link_ui())
  output$back_to_start_graph <- shiny::renderUI(back_link_ui())
  keep_start_view <- shiny::reactiveVal(FALSE)     # the Back link opens a Start sub-page, not the Start home
  shiny::observeEvent(input$back_to_start_view, { v <- from_view(); shiny::req(v)
    keep_start_view(TRUE); bslib::nav_select("start_views", v); bslib::nav_select("nav", "start") })
  shiny::observeEvent(input$start_opt_tests, bslib::nav_select("start_views", "tests"))
  shiny::observeEvent(input$start_opt_plots, bslib::nav_select("start_views", "plots"))
  shiny::observeEvent(input$start_opt_layouts, bslib::nav_select("start_views", "layouts"))
  shiny::observeEvent(input$start_back_tests, bslib::nav_select("start_views", "home"))
  shiny::observeEvent(input$start_back_plots, bslib::nav_select("start_views", "home"))
  shiny::observeEvent(input$start_back_layouts, bslib::nav_select("start_views", "home"))
  shiny::observeEvent(input$start_pick_test, {
    x <- input$start_pick_test
    shiny::req(is.list(x), is.character(x$id), length(x$id) == 1L, nzchar(x$id))
    jump_to_test(x$id, with_example = isTRUE(x$example))
  })
  shiny::observeEvent(input$start_pick_plot, {
    x <- input$start_pick_plot
    shiny::req(is.list(x), is.character(x$key), length(x$key) == 1L, nzchar(x$key))
    jump_to_plot(x$key, with_example = isTRUE(x$example))
    if (identical(x$from, "learn"))   # opened from Learn: the Graph page links back to the same card
      set_came_from("Graphs explained", "learn", list(learn_tabs = "graphs", lg_tabs = "guide"),
                    sprintf("Shiny.setInputValue('lg_pick', '%s', {priority: 'event'});", x$key))
  })
  # ---- Start page search: open whatever was picked (catalogue: start_search_catalogue()) ------------------
  js_set <- function(id, val, delay = 0) sprintf("setTimeout(function(){ Shiny.setInputValue('%s', '%s', {priority: 'event'}); }, %d);", id, val, delay)
  open_search_item <- function(a) {
    kind <- sub(":.*$", "", a); key <- sub("^[a-z]+:", "", a)
    pw_log("INFO", "start_search", target = a)
    switch(kind,
      test = jump_to_test(key, with_example = TRUE),
      plot = jump_to_plot(key, with_example = TRUE),
      mod = jump_to_test(a),
      adv = {
        m <- ADV_METHODS[[key]]; shiny::req(m)
        if (!is.null(m$workspace)) {   # e.g. Drosophila assays and propensity matching have their own page
          ws <- strsplit(m$workspace, ":", fixed = TRUE)[[1]]; bslib::nav_select("nav", ws[1])
          if (length(ws) > 1 && ws[1] == "drosophila") bslib::nav_select("dr_tabs", ws[2])
        } else if (m$family %in% ANIMAL_FAMILIES) {
          org <- names(Filter(function(o) m$family %in% (o$families %||% character()), ANIMAL_ORGS))[1] %||% "mouse"
          bslib::nav_select("nav", "animal")
          shinyjs::runjs(paste0(js_set("anm_org", org), js_set("anm_method", key, 600)))
        } else {
          bslib::nav_select("nav", "advanced"); shiny::updateSelectInput(session, "adv_method", selected = key)
        }
      },
      dr = { parts <- strsplit(key, ":", fixed = TRUE)[[1]]; key <- parts[1]                       # "behavior:dam_activity" = a tab and one of its workflows
        if (length(parts) > 1L && key == "behavior") shiny::updateRadioButtons(session, "dr_beh_mode", selected = parts[2])
        bslib::nav_select("nav", "drosophila"); bslib::nav_select("dr_tabs", key)
        shinyjs::runjs(sprintf("setTimeout(function(){ var b = Array.prototype.find.call(document.querySelectorAll('.pw-mod-nav-item[data-value=\"%s\"]'), function (x) { return /dr_tabs/.test(x.getAttribute('onclick') || ''); }); if (b) pwModNav('dr_tabs', '%s', b); }, 300);", key, key)) },
      bc = { bslib::nav_select("nav", "biochem"); shinyjs::runjs(js_set("bc_item_pick", key, 300)) },
      lesson = { bslib::nav_select("nav", "learn"); bslib::nav_select("learn_tabs", "Lessons"); bslib::nav_select("learn_lesson", key) },
      guide = { bslib::nav_select("nav", "learn"); bslib::nav_select("learn_tabs", "graphs"); bslib::nav_select("lg_tabs", "guide")
        shinyjs::runjs(paste0(js_set("lg_pick", key, 300), "setTimeout(function(){ Shiny.setInputValue('lg_go_guide', Date.now(), {priority: 'event'}); }, 500);")) },
      dec = shiny::showModal(shiny::modalDialog(title = DECISION_TOPICS[[key]]$title, easyClose = TRUE, size = "m",
        decision_topic_ui(key), footer = shiny::modalButton("Close"))),
      ex = load_example(key),
      NULL)
  }
  shiny::observeEvent(input$pw_search_pick, open_search_item(input$pw_search_pick))

  shiny::observeEvent(input$open_quick_jump, {
    shiny::showModal(shiny::modalDialog(
      title = shiny::span(shiny::icon("bolt"), " Quick Jump to any test or tool"),
      easyClose = TRUE, size = "m",
      shiny::div(class = "pw-qj-modal",
        shiny::p(class = "small text-muted", "Start directly with a pre-labelled empty table or a worked example. Plotwise pre-fills your analysis goal, test and graph."),
        shiny::selectizeInput("qj_test", "Search by test, method or question", width = "100%",
                              choices = c(quick_jump_choices(), list("Needs a decision, not a cleaning step" = decision_choices())),
                              options = list(placeholder = "Type a test name (e.g. Kruskal, Cox, bland, qpcr) or a task (outliers, impute)...")),
        shiny::uiOutput("qj_decision")),
      footer = shiny::tagList(
        shiny::modalButton("Cancel"),
        shiny::actionButton("qj_example", "Open with example", class = "btn-outline-secondary", icon = shiny::icon("flask")),
        shiny::actionButton("qj_go", "Open blank table", class = "btn-primary", icon = shiny::icon("arrow-right"))
      )
    ))
  })
  output$qj_decision <- shiny::renderUI({
    id <- input$qj_test; shiny::req(is.character(id), startsWith(id, "dec:"))
    decision_topic_ui(sub("^dec:", "", id))
  })
  go_decision <- function(where) switch(where, advisor = bslib::nav_select("nav", "analyze"), design = bslib::nav_select("nav", "data"),
                                        qpcr = bslib::nav_select("nav", "qpcr"), batch = bslib::nav_select("nav", "batch"),
                                        sensitivity = bslib::nav_select("nav", "analyze"), NULL)
  shiny::observeEvent(input$qj_go, { shiny::removeModal()
    if (isTRUE(startsWith(input$qj_test %||% "", "dec:"))) go_decision(DECISION_TOPICS[[sub("^dec:", "", input$qj_test)]]$where)
    else jump_to_test(input$qj_test, with_example = FALSE) })
  shiny::observeEvent(input$qj_example, { if (isTRUE(startsWith(input$qj_test %||% "", "dec:"))) return(); shiny::removeModal(); jump_to_test(input$qj_test, with_example = TRUE) })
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
    shiny::div(shiny::div(class = "pw-table-kind", paste(t$label, "table")),
               shiny::p(class = "pw-side-note", t$what),
               if (!is.null(e)) shiny::tags$details(class = "pw-example-note",
                 shiny::tags$summary(shiny::span(class = "text-muted", "Example: "), e$label),
                 shiny::p(class = "mb-1", e$what),
                 shiny::p(class = "mb-0 text-muted", "Source: ", e$source)))
  })
  shiny::observeEvent(input$goto_start, {
    bslib::nav_select("start_views", "home")
    bslib::nav_select("nav", "start")
  })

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
                           "Type one measurement per row. Rename the first two headers to your factors (e.g. Strain, Temperature) and the third to your outcome (add a 4th Subject/ID column for repeated measures)."),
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
    h_px <- if (big) 400L else as.integer(max(220L, min(420L, nrow(d) * 26L + 56L)))
    h <- rhandsontable::rhandsontable(d, rowHeaders = TRUE, stretchH = "all", height = h_px, useTypes = TRUE, undo = FALSE, readOnly = big)
    if (big) h else {
      col_menu <- list(
        pw_rename_col = list(
          name = "Rename column\u2026",
          callback = pw_js("function(key, selection) { window.pwGridRenameCol(this, selection); }")
        ),
        pw_col_left = list(
          name = "Insert column left",
          callback = pw_js("function(key, selection) { window.pwGridColOp(this, selection, 'insert_left'); }")
        ),
        pw_col_right = list(
          name = "Insert column right",
          callback = pw_js("function(key, selection) { window.pwGridColOp(this, selection, 'insert_right'); }")
        ),
        pw_remove_col = list(
          name = "Remove column",
          disabled = pw_js("function() { return this.countCols() <= 2; }"),
          callback = pw_js("function(key, selection) { window.pwGridColOp(this, selection, 'remove'); }")
        )
      )
      h |> rhandsontable::hot_context_menu(allowRowEdit = TRUE, allowColEdit = FALSE, customOpts = col_menu) |>
        rhandsontable::hot_cols(colWidths = 110)
    }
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
    nm <- vapply(seq_len(n), function(i) input[[paste0("cn_", i)]] %||% names(rv$tbl$data)[i], "")
    updated <- rename_table_cols(rv$tbl, nm)
    if (identical(names(updated$data), names(rv$tbl$data))) return()
    remember("rename columns"); rv$tbl <- updated; rv$result <- NULL; refresh_grid()
  })
  shiny::observeEvent(input$grid_rename_col, {
    shiny::req(rv$tbl, !isTRUE(grid_is_preview()))
    idx <- suppressWarnings(as.integer(input$grid_rename_col$col %||% NA_integer_))
    val <- as.character(input$grid_rename_col$name %||% "")
    if (!is.finite(idx) || idx < 1L || idx > ncol(rv$tbl$data)) return()
    nm <- names(rv$tbl$data); nm[idx] <- val
    updated <- rename_table_cols(rv$tbl, nm)
    if (!identical(names(updated$data), names(rv$tbl$data))) {
      remember("rename column"); rv$tbl <- updated; rv$result <- NULL; refresh_grid()
    }
    nxt <- suppressWarnings(as.integer(input$grid_rename_col$next_col %||% NA_integer_))
    if (is.finite(nxt) && nxt >= 1L && nxt <= ncol(rv$tbl$data)) {
      session$sendCustomMessage("pw-edit-col", list(col = nxt - 1L))
    }
  })
  shiny::observeEvent(input$grid_col_op, {
    shiny::req(rv$tbl, !isTRUE(grid_is_preview()))
    op <- as.character(input$grid_col_op$op %||% "")
    idx <- suppressWarnings(as.integer(input$grid_col_op$col %||% NA_integer_))
    res <- edit_table_cols(rv$tbl, op, idx)
    if (!isTRUE(res$changed)) return()
    if (op %in% c("insert_left", "insert_right")) {
      remember("insert column"); rv$tbl <- res$tbl; rv$result <- NULL; refresh_grid()
      session$sendCustomMessage("pw-edit-col", list(col = as.integer(res$col) - 1L))
    } else if (identical(op, "remove")) {
      remember("remove column"); rv$tbl <- res$tbl; refresh_grid(); rerun_last()
    }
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
  # A raw TriKinetics monitor file is instrument output (one row per minute, one column per fly channel), not a table
  # to edit here: offer the Drosophila sleep & circadian page, where it is set up (conditions, lights, days).
  pending_dam <- shiny::reactiveVal(NULL)
  shiny::observeEvent(input$import, {
    f <- input$import; shiny::req(f)
    if (dam_is_monitor_file(f$datapath)) {
      shiny::showModal(shiny::modalDialog(title = shiny::span(fly_icon(), " This is a raw TriKinetics DAM monitor file"), easyClose = TRUE, size = "m",
        shiny::p("A monitor file holds one row per reading and one column per fly channel, so it is not a table to edit here."),
        shiny::p("Open it in Drosophila: Sleep & circadian (DAM). There you name your conditions, set the lights-on time and the days to analyse, and Plotwise returns sleep, activity and circadian period for each condition."),
        footer = shiny::tagList(shiny::modalButton("Not now"), shiny::actionButton("data_open_dam", "Open in Drosophila assays", class = "btn-primary", icon = shiny::icon("arrow-right")))))
      return()
    }
    if (is.null(rv$tbl)) {   # nothing chosen yet on the Start page: start from the layout that fits the file
      d0 <- tryCatch(read_import(f$datapath, f$name, "dataset"), error = function(e) { shiny::showNotification(paste("Could not read file:", conditionMessage(e)), type = "error", action = report_link()); NULL })
      shiny::req(d0)
      load_table(list(type = if (ncol(d0) <= 3L) "column" else "dataset", paired = FALSE, data = d0), popup = FALSE)
      shiny::showNotification("No table layout was chosen yet, so the file was opened as one. Change the layout on the Start page if it does not fit.", duration = 8)
    }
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
  shiny::observeEvent(input$data_open_dam, {
    f <- input$import; shiny::req(f); shiny::removeModal()
    pending_dam(list(path = f$datapath, name = f$name))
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
      "On the Analyze page, Plotwise checks normality with Shapiro-Wilk (on each group for 1\u20132 groups, pooled residuals for 3+ groups, differences/additive residuals for paired data, or model residuals for two-way ANOVA), while keeping mean-based tests when n \u2265 50 per group without extreme skew."
      else "These are the distributions of single columns. For linear regression, what matters is the distribution and constant spread of the residuals, which the analysis checks."
    collapse_card("dist_card", shiny::span(shiny::icon("chart-area"), " Distribution of your data: normal or not?"),
      shiny::p(class = "small text-muted", note, " Formal tests have little power with small groups and flag trivial departures with large ones, so look at the plots too ",
               info_tip(paste(cite(c("rochon", "shapiro")), collapse = " \u2022 ")), "."),
      shiny::div(class = "table-responsive", shiny::HTML(knitr_table(show))),
      if (k) shiny::plotOutput("dist_plot", height = paste0(2 * (rows * 165 + 45), "px")),
      shiny::p(class = "small text-muted mb-0", sprintf("Skewed: |skewness| > %s; heavy tails: excess kurtosis > %s; outliers: beyond 1.5 \u00d7 IQR from the quartiles (Tukey's box-plot rule). These cut-offs are Plotwise conventions.", DIST_SKEW, DIST_KURT)),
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

  read_addons_for <- function(t) {
    ads <- test_addons(t, rv$tbl)
    if (!length(ads)) return(list())
    out <- list()
    for (ad in ads) {
      v <- input[[paste0("addon_", ad$id)]]
      if (identical(ad$type, "radio")) {
        ch <- unname(ad$choices)
        out[[ad$id]] <- if (!is.null(v) && as.character(v) %in% ch) as.character(v) else ad$default
      } else {
        out[[ad$id]] <- if (is.null(v)) isTRUE(ad$default) else isTRUE(v)
      }
    }
    out
  }

  active_test <- shiny::reactive({
    shiny::req(rv$tbl)
    if (identical(rv$tbl$type, "nested") && identical(input$nest_level, "mixed")) return("mixed_model")
    tc <- input$test_choice
    if (!is.null(tc) && !identical(tc, "") && !identical(tc, "auto") && tc %in% names(TESTS)) return(tc)
    if (is.null(tc) && !is.null(rv$preset_test) && rv$preset_test %in% names(TESTS)) return(rv$preset_test)
    tryCatch(advice()$test, error = function(e) NULL)
  })

  output$run_bar_label <- shiny::renderUI({
    t <- tryCatch(active_test(), error = function(e) NULL)
    if (is.null(t)) return(shiny::span(class = "text-muted small", "Choose a goal above"))
    shiny::span(shiny::span(class = "pw-run-kicker", "Selected analysis"), shiny::span(class = "pw-run-name", TESTS[[t]]$label %||% t))
  })

  active_addon_opts <- shiny::reactive({
    t <- active_test()
    if (is.null(t)) return(list())
    read_addons_for(t)
  })

  output$advice_ui <- shiny::renderUI({
    if (is.null(rv$tbl)) return(shiny::p("Start by choosing a table type and entering data."))
    if (!table_ok()) return(shiny::div(class = "alert alert-warning", "Fix the data problems on the Data page first."))
    a <- advice()
    if (!is.null(a$error)) return(shiny::div(class = "alert alert-danger", a$error))
    chosen <- active_test()
    is_override <- !is.null(chosen) && chosen %in% names(TESTS) && !identical(chosen, a$test)
    ao <- if (is_override || identical(chosen, a$test)) active_addon_opts() else list()
    top_box <- if (is_override) {
      shiny::tagList(
        shiny::div(class = "pw-reco is-selected",
          shiny::div(class = "pw-reco-kicker", "Selected analysis"),
          shiny::div(shiny::icon("circle-check"), " ", shiny::strong(TESTS[[chosen]]$label), " ",
                     if (!is.null(TEST_COMBO_WHY[[chosen]])) info_tip(TEST_COMBO_WHY[[chosen]]))),
        combo_why_ui(chosen, rv$tbl, opts = ao),
        shiny::div(class = "pw-reco-alt",
          shiny::icon("compass"), " ",
          shiny::span("Default rule suggestion: ", shiny::strong(TESTS[[a$test]]$label)), " ",
          shiny::actionLink("reset_test_choice_top", "Switch to recommended", class = "ms-1"))
      )
    } else {
      shiny::tagList(
        shiny::div(class = "pw-reco",
          shiny::div(class = "pw-reco-kicker", "Recommended analysis"),
          shiny::div(shiny::icon("circle-check"), " ", shiny::strong(TESTS[[a$test]]$label), " ",
                     if (!is.null(TEST_COMBO_WHY[[a$test]])) info_tip(TEST_COMBO_WHY[[a$test]]))),
        combo_why_ui(a$test, rv$tbl, opts = ao)
      )
    }
    shiny::tagList(
      top_box,
      shiny::tags$ul(class = "pw-reasons", lapply(a$reasons, shiny::tags$li)),
      checks_ui(a$checks),
      shiny::tags$details(class = "pw-method mb-2", shiny::tags$summary("Why these rules? (sources)"),
        ref_list(unique(c(ADVISOR_REFS, TEST_REFS[[if (is_override) chosen else a$test]]))))
    )
  })

  output$addons_ui <- shiny::renderUI({
    t <- active_test(); shiny::req(t)
    ads <- test_addons(t, rv$tbl)
    if (!length(ads)) return(NULL)
    shiny::div(class = "pw-addons-box",
      shiny::div(class = "pw-addons-title", shiny::icon("sliders"), " Optional follow-ups & add-ons"),
      lapply(ads, function(ad) {
        inp_id <- paste0("addon_", ad$id)
        cur <- shiny::isolate(input[[inp_id]])
        ctl <- if (identical(ad$type, "radio")) {
          sel <- if (!is.null(cur) && as.character(cur) %in% unname(ad$choices)) as.character(cur) else ad$default
          shiny::radioButtons(inp_id, ad$label, choices = ad$choices, selected = sel, width = "100%")
        } else {
          val <- if (is.null(cur)) isTRUE(ad$default) else isTRUE(cur)
          shiny::checkboxInput(inp_id, ad$label, value = val)
        }
        shiny::tagList(ctl, if (nzchar(ad$why %||% "")) shiny::p(class = "pw-addon-why", ad$why))
      })
    )
  })

  shiny::observeEvent(list(rv$tbl, grid_version()), {
    shiny::req(rv$tbl, rv$tbl$type %in% c("column", "nested"), table_ok())
    lv <- tryCatch(if (rv$tbl$type == "nested") levels(nested_long(rv$tbl)$group) else levels(column_long(rv$tbl)$group), error = function(e) character())
    shiny::req(length(lv) >= 2)
    cur <- shiny::isolate(input$dunnett_ctrl)
    sel <- if (!is.null(cur) && cur %in% lv) cur else guess_reference(lv)
    shiny::updateSelectInput(session, "dunnett_ctrl", choices = lv, selected = sel)
  })

  shiny::observeEvent(list(rv$tbl, input$goal), {
    shiny::req(rv$tbl, rv$tbl$type == "dataset", table_ok())
    nums <- setdiff(names(rv$tbl$data)[vapply(names(rv$tbl$data), function(c) {
      (rv$tbl$types[[c]] %||% (if (is.numeric(rv$tbl$data[[c]])) "number" else "category")) %in% c("number", "count")
    }, logical(1))], c(rv$tbl$roles$outcome, rv$tbl$roles$time, rv$tbl$roles$event, rv$tbl$roles$id))
    shiny::req(length(nums) >= 2)
    cur <- shiny::isolate(input$roc_vars)
    sel <- if (length(cur) == 2 && all(cur %in% nums)) cur else nums[1:2]
    shiny::updateSelectizeInput(session, "roc_vars", choices = nums, selected = sel)
  })

  output$test_choice_ui <- shiny::renderUI({
    shiny::req(rv$tbl)
    a <- advice()
    ch <- tests_for_type(rv$tbl$type)
    if (rv$tbl$type == "column") {
      k <- nlevels(column_long(rv$tbl)$group)
      two <- c("welch_t", "student_t", "mann_whitney", "paired_t", "wilcoxon_paired", "roc", "bland_altman")
      many <- c("anova", "anova_dunnett", "welch_anova", "kruskal", "rm_anova", "friedman")
      ch <- ch[!ch %in% (if (k == 2) many else if (k > 2) two else c(two, many))]
    }
    if (!is.null(a$test)) ch <- c(stats::setNames("auto", paste0("Recommended: ", TESTS[[a$test]]$label)), ch[ch != a$test])
    pre <- shiny::isolate(rv$preset_test)
    shiny::selectInput("test_choice", "Test", ch,
                       selected = if (!is.null(pre) && pre %in% ch) pre else ch[1])
  })
  shiny::outputOptions(output, "test_choice_ui", suspendWhenHidden = FALSE)

  output$test_choice_why <- shiny::renderUI({
    t <- input$test_choice
    if (is.null(t) || t == "auto") return(NULL)
    combo_why_ui(t, rv$tbl, compact = TRUE, opts = if (identical(active_test(), t)) active_addon_opts() else list())
  })

  output$run_override_banner <- shiny::renderUI({
    t <- input$test_choice
    if (is.null(t) || t == "auto" || !t %in% names(TESTS)) return(NULL)
    shiny::div(class = "pw-override-active mb-2",
      shiny::span(shiny::icon("shuffle"), " Will run: ", shiny::strong(TESTS[[t]]$label), " (overrides recommendation)"),
      shiny::actionLink("reset_test_choice", "Use recommended", class = "ms-2"))
  })
  shiny::observeEvent(input$reset_test_choice, {
    rv$preset_test <- NULL
    shiny::updateSelectInput(session, "test_choice", selected = "auto")
  })
  shiny::observeEvent(input$reset_test_choice_top, {
    rv$preset_test <- NULL
    shiny::updateSelectInput(session, "test_choice", selected = "auto")
  })

  shiny::observeEvent(input$run, {
    shiny::req(rv$tbl, table_ok())
    tc <- input$test_choice
    test <- if (!is.null(tc) && !identical(tc, "") && !identical(tc, "auto") && tc %in% names(TESTS)) tc
            else if (is.null(tc) && !is.null(rv$preset_test) && rv$preset_test %in% names(TESTS)) rv$preset_test
            else advice()$test
    extra <- dz$prepare_run(test)
    if (is.null(extra)) return()          # a design or override dialog is open
    if (!is.null(extra$test)) test <- extra$test
    extra$test <- NULL
    opts <- list(alpha = as.numeric(input$alpha %||% 0.05), mu = input$mu %||% 0, x_scale = input$dr_scale %||% "auto",
                 fix_bottom = input$dr_fix_bottom %||% NA, fix_top = input$dr_fix_top %||% NA,
                 boot_stat = input$boot_stat %||% "auto", boot_R = as.integer(input$boot_R %||% 2000),
                 seed = if (isTRUE(input$boot_seed > 0)) as.integer(input$boot_seed) else 2024L,
                 cor_method = input$cor_method %||% "pearson",
                 control_group = input$dunnett_ctrl,
                 icc_model = input$icc_model %||% "twoway_agree", icc_unit = input$icc_unit %||% "single",
                 gof_expected = input$gof_expected %||% "", kappa_weights = input$kappa_weights %||% "unweighted",
                 rmst_tau = input$rmst_tau %||% NA_real_, roc_vars = input$roc_vars,
                 vol_groups = input$vol_groups, vol_transform = input$vol_transform, vol_method = input$vol_method,
                 vol_adjust = input$vol_adjust, vol_q = input$vol_q, vol_fc = input$vol_fc)
    opts <- c(opts, read_addons_for(test), extra)
    next_hist <- c(shiny::isolate(rv$run_history), list(list(test = test, time = format(Sys.time(), "%H:%M:%S"))))
    opts$study_plan <- shiny::isolate(rv$study_plan)
    opts$run_history <- next_hist
    res <- tryCatch(shiny::withProgress(message = if (startsWith(test, "boot")) "Resampling your data\u2026" else "Analysing\u2026",
                                        run_analysis(rv$tbl, test, opts)),
                    error = function(e) {
                      pw_log_error(e, "analysis_failed", test = test, shape = pw_table_shape(rv$tbl))
                      shiny::showNotification(conditionMessage(e), type = "error", duration = 15, action = report_link()); NULL })
    shiny::req(res)
    pw_log("INFO", "analysis_run", test = test, shape = pw_table_shape(rv$tbl))
    rv$sensitivity <- NULL
    rv$run_history <- next_hist
    rv$result <- res
    rv$last_run <- list(test = test, opts = opts, advice = tryCatch(advice(), error = function(e) NULL))
    mp <- tryCatch({                                   # remember this analysis for the combined methods section
      ver <- analysis_record(rv$tbl, test, opts, res)$versions
      x <- record_methods_parts(rv$tbl, res, ver, opts); x$data_key <- data_key(rv$tbl); x$time <- format(Sys.time(), "%H:%M"); x
    }, error = function(e) NULL)
    if (!is.null(mp)) {
      ml <- shiny::isolate(rv$methods_log); k <- paste(mp$test, mp$data_key, opts$posthoc %||% "", sep = "@")
      ml[[k]] <- NULL; ml[[k]] <- mp; rv$methods_log <- ml
    }
    g <- switch(test, roc = "roc", roc_compare = "roc_compare", bland_altman = "bland_altman",
                boot_diff = if (nlevels(column_long(rv$tbl)$group) >= 2) "estimation" else NULL,
                boot_cor = "boot_dist", dose_response = "dose_curve",
                reverse_km = "reverse_km", rmst = "rmst", km_logrank = , km_gehan = "km",
                cochran_armitage = "prop_ci", twoway_rm = "rm_spaghetti",
                twoway_anova = , twoway_log = if (isTRUE(res$extra$p_interaction < res$alpha)) "interaction" else NULL, NULL)
    if (!is.null(g)) shiny::updateSelectInput(session, "g_graph_type", selected = g)
    else if (rv$tbl$type == "column" && identical(input$g_graph_type, "roc")) shiny::updateSelectInput(session, "g_graph_type", selected = "dot")
    show_next(if (isTRUE(res$significant)) "Significant result" else if (is.na(res$p)) "Analysis complete" else "No significant difference found",
              res$summary[1], next_steps_after_analysis(res), page = "analyze")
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

  output$study_plan_ui <- shiny::renderUI({
    plan <- rv$study_plan
    if (is.null(plan)) return(NULL)
    sp <- check_study_plan(plan, rv$tbl, tryCatch(active_test(), error = function(e) NULL), as.numeric(input$alpha %||% 0.05))
    shiny::div(class = paste("pw-study-plan", sp$status),
      shiny::div(
        shiny::icon(if (identical(sp$status, "ok")) "clipboard-check" else "triangle-exclamation"), " ",
        shiny::strong(sp$headline), " \u2014 ", shiny::span(sp$detail)
      ),
      shiny::actionLink("clear_study_plan", "Clear plan", class = "small"))
  })
  shiny::observeEvent(input$clear_study_plan, { rv$study_plan <- NULL })

  output$multiplicity_ui <- shiny::renderUI({
    ms <- multiplicity_summary(rv$run_history)
    if (!isTRUE(ms$warn)) return(NULL)
    shiny::div(class = "pw-mult-badge", shiny::icon("compass"), " ", shiny::span(ms$label))
  })

  output$results_ui <- shiny::renderUI({
    r <- rv$result
    if (is.null(r)) return(bslib::card(class = "pw-placeholder", bslib::card_body(
      shiny::icon("chart-line", class = "fa-2x text-muted"),
      shiny::p(class = "text-muted mt-2", "Results will appear here. Each one includes a plain-language summary and a ready-to-use sentence for your report."))))
    verdict <- if (is.na(r$p)) NULL else   # quiet marker: a coloured dot and plain text; the headline tile carries the result
      shiny::span(class = paste("pw-verdict", if (isTRUE(r$significant)) "is-sig" else "not-sig"),
                  if (isTRUE(r$significant)) "Significant" else "Not significant", shiny::span(class = "pw-verdict-p", p_phrase(r$p)))
    tiles <- result_headline(r, rv$tbl)
    shiny::tagList(
      if (length(tiles)) shiny::div(class = "pw-headline", lapply(tiles, function(tile)
        shiny::div(class = paste("pw-headline-tile", tile$tone),
          shiny::div(class = "pw-headline-label", tile$label),
          shiny::div(class = "pw-headline-val", tile$value),
          shiny::div(class = "pw-headline-detail", tile$detail)))),
      bslib::navset_card_tab(
        title = shiny::div(class = "d-flex flex-wrap gap-2 align-items-center me-2", shiny::strong(r$label), if (!is.null(TEST_COMBO_WHY[[r$test]])) info_tip(TEST_COMBO_WHY[[r$test]]), verdict),
        bslib::nav_panel("Main result", shiny::HTML(knitr_table(display_df(r$main)))),
        if (!is.null(r$posthoc) && nrow(r$posthoc) > 0 && !r$test %in% c("welch_t", "student_t", "mann_whitney", "paired_t", "wilcoxon_paired"))
          bslib::nav_panel("Which groups differ?", shiny::p(class = "small text-muted", r$extra$posthoc_name,
                                                            " \u2014 p values adjusted for multiple comparisons ", help_tip("Multiple comparisons")),
                           shiny::HTML(knitr_table(display_df(rename_padj(r$posthoc))))),
        if (!is.null(r$extra$ratios)) bslib::nav_panel("Odds ratio & risk", shiny::HTML(knitr_table(display_df(r$extra$ratios)))),
        if (!is.null(r$extra$percent)) bslib::nav_panel("Row percentages", shiny::HTML(knitr_table(r$extra$percent))),
        if (!is.null(r$extra$loadings)) bslib::nav_panel("Loadings", shiny::HTML(knitr_table(display_df(r$extra$loadings)))),
        !!!lapply(names(r$extra$tables), function(nm) bslib::nav_panel(nm, shiny::HTML(knitr_table(display_df(r$extra$tables[[nm]]))))),
        if (!is.null(r$descriptives)) bslib::nav_panel(if (r$test %in% c("km_logrank", "km_gehan")) "Median survival" else if (r$test == "rmst") "Group RMST" else "Descriptive statistics",
                                                       shiny::HTML(knitr_table(display_df(r$descriptives)))),
        if (!is.null(r$checks)) bslib::nav_panel("Assumption checks", checks_ui(r$checks))
      ),
      bslib::card(
        bslib::card_header(shiny::span(shiny::icon("comment-dots"), " Interpretation and reporting")),
        shiny::h6("What this means"),
        shiny::tags$ul(class = "pw-summary", lapply(r$summary, shiny::tags$li)),
        if (!is.null(r$effect)) shiny::p(class = "small", help_tip("Effect size"), " ",
          if (nzchar(r$effect$size %||% "")) {
            sfx <- switch(r$test, icc = "reliability", cohens_kappa = "agreement", cronbach_alpha = "internal consistency", "effect")
            sprintf("%s = %s (%s %s)", r$effect$name, fmt_num(r$effect$value), r$effect$size, sfx)
          } else sprintf("%s = %s", r$effect$name, fmt_num(r$effect$value))),
        shiny::h6(class = "mt-3", "How to report it"),
        shiny::div(class = "pw-report", id = "pw-report", r$report),
        shiny::div(class = "mt-1 d-flex flex-wrap gap-1 align-items-center",
          shiny::tags$button(class = "btn btn-sm btn-outline-secondary", onclick = "pwCopy('pw-report')",
                             shiny::icon("copy"), " Copy"),
          shiny::downloadButton("dl_results", "Results to Excel", class = "btn-sm btn-outline-secondary"),
          shiny::actionButton("run_sensitivity", "Check robustness", class = "btn-sm btn-outline-primary", icon = shiny::icon("shield-halved"))),
        shiny::uiOutput("sensitivity_ui"),
        shiny::tags$details(class = "pw-method mt-3", open = NA, shiny::tags$summary(shiny::icon("file-code"), " Methods paragraph & reproducible analysis"),
          shiny::p(class = "small text-muted mt-2 mb-1", "Methods: what was done, with no observed numbers."),
          shiny::div(class = "pw-report small", id = "pw-methods", shiny::textOutput("methods_text", inline = TRUE)),
          shiny::p(class = "small text-muted mt-2 mb-1", "Results: the observed numbers (sample sizes, estimates, assumption checks). Put these in your Results section, not in Methods."),
          shiny::div(class = "pw-report small", id = "pw-results-detail", shiny::textOutput("results_detail_text", inline = TRUE)),
          shiny::div(class = "d-flex flex-wrap gap-1 mt-1",
            shiny::tags$button(class = "btn btn-sm btn-outline-secondary", onclick = "pwCopy('pw-methods')", shiny::icon("copy"), " Copy methods"),
            shiny::tags$button(class = "btn btn-sm btn-outline-secondary", onclick = "pwCopy('pw-results-detail')", shiny::icon("copy"), " Copy results"),
            shiny::downloadButton("dl_script", "R script", class = "btn-sm btn-outline-primary"),
            shiny::downloadButton("dl_rdata", "Data (CSV)", class = "btn-sm btn-outline-secondary"),
            shiny::downloadButton("dl_record", "Analysis record", class = "btn-sm btn-outline-secondary")),
          shiny::p(class = "small text-muted mt-1 mb-0", "The R script contains the data and reproduces this result exactly with the same R functions (run it with Rscript or in RStudio). The record lists the rules that chose the test, every check, any override, and the software versions. The methods paragraph covers the SAMPL reporting items.")),
        shiny::uiOutput("combined_methods_ui"),
        shiny::tags$details(class = "pw-method mt-3", shiny::tags$summary(shiny::icon("book"), " Method & references (cite these in your methods section)"),
          shiny::p(class = "small mt-2", sprintf("Analysis: %s, performed in Plotwise using R.", r$label)),
          shiny::tags$ol(class = "pw-refs", lapply(result_refs(r), shiny::tags$li)))
      ),
      steps_card(next_steps_after_analysis(r))
    )
  })
  shiny::observeEvent(input$run_sensitivity, {
    shiny::req(rv$tbl, rv$result, rv$last_run)
    rv$sensitivity <- tryCatch(sensitivity_check(rv$tbl, rv$result, rv$last_run$opts %||% list()),
                               error = function(e) list(available = FALSE, reason = conditionMessage(e)))
  })
  output$sensitivity_ui <- shiny::renderUI({
    sc <- rv$sensitivity
    if (is.null(sc)) return(NULL)
    if (!isTRUE(sc$available)) {
      return(shiny::div(class = "pw-sens-box small text-muted", shiny::icon("circle-info"), " ", sc$reason))
    }
    shiny::div(class = paste("pw-sens-box", sc$status),
      shiny::div(class = "pw-sens-head",
        shiny::icon(if (identical(sc$status, "agree")) "circle-check" else "triangle-exclamation"),
        " ", sc$headline),
      shiny::p(class = "small mb-2", sc$detail),
      shiny::HTML(knitr_table(display_df(sc$table))))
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
      shiny::showNotification(sprintf("Graph size increased to fit %d variables (change it under Export).", k), duration = 4)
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
  output$results_detail_text <- shiny::renderText({ rec <- record(); if (is.null(rec)) "" else rec$results %||% "" })

  # ---- combined methods for every analysis run in this session ------------------------------
  output$combined_methods_ui <- shiny::renderUI({
    ml <- rv$methods_log
    if (length(ml) < 2) return(NULL)
    labs <- vapply(ml, function(e) sprintf("%s (%s)", e$label, e$time %||% ""), "")
    shiny::tags$details(class = "pw-method mt-3", shiny::tags$summary(shiny::icon("layer-group"), sprintf(" Combined methods for this session (%d analyses)", length(ml))),
      shiny::p(class = "small text-muted mt-2 mb-1", "One statistical-analysis paragraph for all the analyses below, with repeated sentences written once. Untick analyses you will not report; if you ran several analyses on the same data, the paragraph says so."),
      shiny::checkboxGroupInput("cm_include", NULL, stats::setNames(names(ml), labs), selected = names(ml), width = "100%"),
      shiny::div(class = "pw-report small", id = "pw-combined-methods", shiny::textOutput("combined_methods_text", inline = TRUE)),
      shiny::div(class = "d-flex flex-wrap gap-1 mt-1",
        shiny::tags$button(class = "btn btn-sm btn-outline-secondary", onclick = "pwCopy('pw-combined-methods')", shiny::icon("copy"), " Copy combined methods"),
        shiny::actionButton("cm_clear", "Start a new list", class = "btn-sm btn-outline-secondary", icon = shiny::icon("rotate-left"))))
  })
  output$combined_methods_text <- shiny::renderText({
    ml <- rv$methods_log; keep <- input$cm_include %||% names(ml)
    combined_methods(unname(ml[intersect(names(ml), keep)]))
  })
  shiny::observeEvent(input$cm_clear, { rv$methods_log <- list() })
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
      if (!is.null(rec)) { sheets$`Methods (SAMPL)` <- data.frame(Methods = rec$methods); sheets$`Results details` <- data.frame(Results = rec$results %||% ""); sheets$`Rule trail` <- rec$trail; sheets$Software <- rec$versions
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

  output$linetype_pickers <- shiny::renderUI({
    shiny::req(isTRUE(input$g_custom_linetypes), rv$tbl)
    nm <- tryCatch(colour_groups(rv$tbl), error = function(e) character())
    if (!length(nm) || length(nm) > 20L) return(shiny::p(class = "small text-muted", "Per-series line types cycle automatically for >20 series."))
    shiny::div(class = "pw-patterns", lapply(seq_along(nm), function(i)
      shiny::selectInput(paste0("g_lt_", i), nm[i], LINE_TYPES,
                         selected = shiny::isolate(input[[paste0("g_lt_", i)]]) %||% rep_len(LINETYPE_CYCLE, i)[i], width = "100%")))
  })

  # Annotate: "Pick on graph" -> the next click on the graph sets the text position or the arrow tip
  ann_pick <- shiny::reactiveVal(NULL)
  shiny::observeEvent(input$g_ann_pick, {
    ann_pick(input$g_ann_pick)
    shiny::showNotification(if (identical(input$g_ann_pick, "tip")) "Click the point the arrow should point to." else "Click the graph where the text should go.",
                            id = "ann_pick_note", duration = 6)
  })
  # the callout being edited is drawn on the graph straight away (as soon as it has text and a position);
  # "Keep it & add another" stores it and clears the fields for the next one
  ann_draft <- shiny::reactive({
    txt <- trimws(input$g_ann_text %||% "")
    ax <- suppressWarnings(as.numeric(input$g_ann_x)); ay <- suppressWarnings(as.numeric(input$g_ann_y))
    if (!nzchar(txt) || !length(ax) || !length(ay) || !is.finite(ax) || !is.finite(ay)) return(NULL)
    list(id = "draft", text = txt, x = ax, y = ay, arrow = isTRUE(input$g_ann_arrow),
         xto = suppressWarnings(as.numeric(input$g_ann_xto)), yto = suppressWarnings(as.numeric(input$g_ann_yto)),
         linetype = input$g_ann_lt %||% "dashed", colour = input$g_ann_col %||% "#0F172A", bold = isTRUE(input$g_ann_bold))
  })
  ann_draft_d <- shiny::debounce(ann_draft, 500)
  shiny::observeEvent(input$g_ann_add, {
    item <- ann_draft()
    if (is.null(item)) {
      shiny::showNotification("Type the text and click 'Pick on graph' (or enter X and Y) first.", type = "warning", duration = 4)
      return()
    }
    rv$ann_seq <- (rv$ann_seq %||% 0L) + 1L
    item$id <- sprintf("ann_%d", rv$ann_seq)
    rv$annotations <- c(rv$annotations, list(item))
    shiny::updateTextInput(session, "g_ann_text", value = "")
    for (k in c("g_ann_x", "g_ann_y", "g_ann_xto", "g_ann_yto")) shiny::updateNumericInput(session, k, value = NA)
    shiny::updateCheckboxInput(session, "g_ann_arrow", value = FALSE)
  })
  shiny::observeEvent(input$g_ann_remove, {
    id <- input$g_ann_remove
    if (!is.null(id)) rv$annotations <- Filter(function(a) !identical(a$id, id), rv$annotations)
  })
  shiny::observeEvent(input$g_ann_clear, {
    rv$annotations <- list(); shiny::updateTextInput(session, "g_ann_text", value = "")
    for (k in c("g_ann_x", "g_ann_y", "g_ann_xto", "g_ann_yto")) shiny::updateNumericInput(session, k, value = NA)
  })
  output$ann_list_ui <- shiny::renderUI({
    anns <- rv$annotations; dr <- ann_draft()
    draft_ui <- if (!is.null(dr)) shiny::p(class = "small mb-1 text-success", shiny::icon("circle-check"), sprintf(" '%s' is on the graph. Click 'Keep it & add another' to keep it and start the next one.", dr$text))
                else shiny::p(class = "small text-muted mb-1", "The label appears on the graph once it has text and a position.")
    if (!length(anns)) return(draft_ui)
    shiny::tagList(draft_ui, shiny::strong(class = "small", "Kept callouts"), shiny::tags$ul(class = "pw-composer-list", lapply(anns, function(a) {
      rm <- sprintf("Shiny.setInputValue('g_ann_remove', '%s', {priority: 'event'})", a$id)
      shiny::tags$li(class = "pw-composer-item",
        shiny::div(class = "pw-composer-lbl", sprintf("%s (%.3g, %.3g)", a$text, a$x, a$y)),
        shiny::tags$button(type = "button", class = "btn btn-sm btn-link text-danger p-0 px-1", onclick = rm, "\u00D7"))
    })))
  })

  shiny::observeEvent(input$g_inset_file, {
    f <- input$g_inset_file; shiny::req(f)
    ext <- tolower(tools::file_ext(f$name %||% "png"))
    dest <- tempfile(pattern = "pw_inset_", fileext = paste0(".", if (nzchar(ext)) ext else "png"))
    if (file.copy(f$datapath, dest, overwrite = TRUE)) {
      rv$inset_img <- list(path = dest, name = f$name)
      shiny::showNotification(sprintf("Added in-plot inset: %s", f$name), duration = 3)
    }
  })
  shiny::observeEvent(input$g_inset_clear, { rv$inset_img <- NULL })

  output$graph_gallery <- shiny::renderUI({
    shiny::req(rv$tbl)
    items <- graph_gallery_meta(rv$tbl$type)
    cur <- input$g_graph_type %||% rv$preset_graph %||% items[[1]]$id
    if (!cur %in% vapply(items, `[[`, "", "id")) cur <- items[[1]]$id
    shiny::div(class = "pw-gallery", lapply(items, function(it) {
      shiny::tags$button(type = "button",
        class = paste("pw-gal-tile", if (identical(it$id, cur)) "active"),
        `data-graph` = it$id,
        title = it$full_label,
        onclick = sprintf("pwPickGraph('%s')", it$id),
        shiny::HTML(it$svg),
        shiny::span(class = "pw-gal-label", it$label))
    }))
  })

  # ---- multivariable tables: which text column groups the samples (the first text column does) -------
  mv_text_cols <- function(d) names(d)[!vapply(d, function(v) { v2 <- v[!is.na(v) & v != ""]; length(v2) > 0 && all(!is.na(suppressWarnings(as.numeric(v2)))) }, TRUE)]
  output$mv_group_ui <- shiny::renderUI({
    shiny::req(rv$tbl, identical(rv$tbl$type, "multivariable"))
    tc <- mv_text_cols(rv$tbl$data); if (length(tc) < 2) return(NULL)
    shiny::selectInput("g_mv_group", shiny::span(shiny::icon("layer-group"), " Group samples by"), tc, selected = tc[1], width = "100%")
  })
  shiny::observeEvent(input$g_mv_group, {
    shiny::req(rv$tbl, identical(rv$tbl$type, "multivariable"))
    d <- rv$tbl$data; g <- input$g_mv_group; tc <- mv_text_cols(d)
    shiny::req(g %in% names(d), !identical(tc[1], g))
    remember("group samples by"); rv$tbl$data <- d[c(g, setdiff(names(d), g))]; rv$result <- NULL; refresh_grid()
    shiny::showNotification(sprintf("Samples are now grouped by '%s' in graphs and tests.", g), duration = 4)
  }, ignoreInit = TRUE)

  # ---- Make groups from a variable (stratify) -------------------------------------------------------
  strat_numeric_cols <- function(d) names(d)[vapply(d, function(v) { n <- suppressWarnings(as.numeric(as.character(v))); k <- !is.na(v) & nzchar(trimws(as.character(v)))
    any(k) && mean(!is.na(n[k])) > 0.95 && length(unique(stats::na.omit(n))) > 3 }, TRUE)]
  open_stratify <- function() {
    tb <- rv$tbl
    if (is.null(tb)) { shiny::showNotification("Load a table first.", type = "warning"); return() }
    if (!tb$type %in% c("dataset", "multivariable")) {
      shiny::showNotification("Making groups needs one row per sample or patient with variables in columns (a Dataset or Multivariable table). Use the Data assistant to import such data.", type = "warning", duration = 8); return() }
    cols <- strat_numeric_cols(tb$data)
    if (!length(cols)) { shiny::showNotification("No numeric column to split.", type = "warning"); return() }
    shiny::showModal(shiny::modalDialog(title = shiny::span(shiny::icon("layer-group"), " Make groups from a variable"), size = "l", easyClose = TRUE,
      shiny::p(class = "small text-muted", "Split one variable into groups (for example patients with high and low expression of a gene, or up / no change / down fold change), then use the groups to compare everything else."),
      bslib::layout_columns(col_widths = c(5, 7),
        shiny::div(
          shiny::selectizeInput("st_col", "Variable to split", cols, width = "100%"),
          shiny::radioButtons("st_method", "How", STRATIFY_METHODS),
          shiny::conditionalPanel("input.st_method == 'cutoffs'", shiny::textInput("st_cut", "Cut-off value(s), comma-separated", "", placeholder = "e.g. 2 or 1, 5")),
          shiny::conditionalPanel("input.st_method == 'fold'",
            shiny::radioButtons("st_scale", "The values are", c("Fold changes (1 = no change)" = "ratio", "log2 fold changes (0 = no change)" = "log2"), inline = FALSE),
            shiny::numericInput("st_fc", "Fold-change threshold", 2, min = 1.05, step = 0.25)),
          shiny::textInput("st_name", "Name of the new column", ""),
          if (identical(tb$type, "multivariable")) shiny::checkboxInput("st_as_group", "Use the new groups as the grouping of this table (heatmap, volcano, PCA, tests)", TRUE)),
        shiny::div(shiny::plotOutput("st_plot", height = "230px"), shiny::uiOutput("st_preview"))),
      footer = shiny::tagList(shiny::modalButton("Cancel"), shiny::actionButton("st_apply", "Add the groups", class = "btn-primary", icon = shiny::icon("check")))))
  }
  shiny::observeEvent(input$data_stratify, open_stratify())
  shiny::observeEvent(input$g_stratify, open_stratify())
  # "Group by": which of the two factors of a grouped table is the legend (colours); the other one is along the X axis
  output$g_group_by_ui <- shiny::renderUI({
    tb <- rv$tbl; shiny::req(!is.null(tb), identical(tb$type, "grouped"), ncol(tb$data) >= 3L)
    nm <- names(tb$data)[1:2]; shiny::req(!anyDuplicated(nm))
    shiny::tagList(shiny::selectInput("g_group_by", "Group by", choices = nm, selected = nm[2L]),
      shiny::p(class = "small text-muted mt-n2 mb-2", "This factor is shown in the legend (colours); the other one goes along the X axis."))
  })
  shiny::observeEvent(input$g_group_by, {
    tb <- rv$tbl; shiny::req(!is.null(tb), identical(tb$type, "grouped"), ncol(tb$data) >= 3L)
    if (!identical(names(tb$data)[1L], input$g_group_by)) shiny::req(FALSE)           # already the legend: nothing to do
    nt <- tryCatch(swap_grouped_factors(tb), error = function(e) { shiny::showNotification(conditionMessage(e), type = "warning"); NULL })
    shiny::req(nt)
    remember("change what the graph is grouped by")
    rv$tbl <- nt; rv$g_order <- NULL; rv$sel <- NULL; rv$sel_point <- NULL
    refresh_grid(); rerun_last()
  }, ignoreInit = TRUE)
  st_res <- shiny::reactive({
    shiny::req(rv$tbl, input$st_col, input$st_method)
    tryCatch(stratify_values(rv$tbl$data[[input$st_col]], input$st_method, cut = strsplit(input$st_cut %||% "", ",")[[1]],
                             fc = input$st_fc %||% 2, scale = input$st_scale %||% "ratio", name = input$st_col),
             error = function(e) structure(list(msg = conditionMessage(e)), class = "st_err"))
  })
  output$st_plot <- shiny::renderPlot({ r <- st_res(); shiny::req(!inherits(r, "st_err")); plot_stratify(r, input$st_col) }, res = 96)
  output$st_preview <- shiny::renderUI({
    r <- st_res(); if (inherits(r, "st_err")) return(shiny::div(class = "alert alert-warning small", r$msg))
    shiny::tagList(shiny::HTML(knitr_table(adv_fmt(r$summary))),
      shiny::div(class = "pw-checks", lapply(r$notes, function(n) shiny::div(class = "pw-check warn", shiny::icon("circle-exclamation"), shiny::div(class = "small", n)))),
      shiny::p(class = "pw-src small mt-1", shiny::strong("Sources: "), paste(cite(c("royston2006", "altman1994")), collapse = " \u2022 ")))
  })
  shiny::observeEvent(input$st_apply, {
    r <- st_res(); if (inherits(r, "st_err")) { shiny::showNotification(r$msg, type = "warning"); return() }
    nm <- if (nzchar(trimws(input$st_name %||% ""))) trimws(input$st_name) else sprintf("%s group", input$st_col)
    remember("make groups")
    rv$tbl <- stratify_table(rv$tbl, input$st_col, r, nm, isTRUE(input$st_as_group))
    rv$tbl$prep_log <- rbind(rv$tbl$prep_log, data.frame(Column = nm, Change = sprintf("Groups made from %s (%s): %s", input$st_col,
      names(STRATIFY_METHODS)[STRATIFY_METHODS == input$st_method], paste(sprintf("%s %d", r$summary$Group, r$summary$n), collapse = ", ")), Cells = sum(!is.na(r$groups))))
    rv$result <- NULL; refresh_grid(); shiny::removeModal()
    shiny::showNotification(sprintf("Added '%s' (%s).%s", nm, paste(sprintf("%s %d", r$summary$Group, r$summary$n), collapse = ", "),
      if (identical(rv$tbl$type, "multivariable") && isTRUE(input$st_as_group)) " It is now the grouping: graphs and tests compare these groups." else " Choose it as a predictor or group in the Data assistant or Advanced analyses."), duration = 8)
    pw_log("INFO", "stratify", method = input$st_method, groups = nrow(r$summary))
  })

  # ---- Convert time units (days -> months, ...) ----------------------------------------------------
  # Shown when the table has a time-like column. Tables with free columns (Dataset, Multivariable)
  # get a new column by default; typed layouts (e.g. Survival: Time must be column 1) convert in place.
  time_cols <- shiny::reactive({ tb <- rv$tbl; if (is.null(tb)) character() else tryCatch(time_like_cols(tb), error = function(e) character()) })
  output$data_time_btn <- shiny::renderUI({
    tc <- time_cols(); if (!length(tc)) return(NULL)
    shiny::actionButton("data_time", "Time units", class = "btn-sm btn-outline-secondary", icon = shiny::icon("clock"),
                        title = sprintf("Convert %s to other units (e.g. days to months or years)", paste(tc, collapse = ", ")))
  })
  shiny::observeEvent(input$data_time, {
    tb <- rv$tbl; tc <- time_cols(); shiny::req(tb, length(tc))
    u0 <- guess_time_unit(tc[1]); can_add <- time_convert_can_add(tb)
    shiny::showModal(shiny::modalDialog(title = shiny::span(shiny::icon("clock"), " Convert time units"), size = "m", easyClose = TRUE,
      shiny::selectInput("tu_col", "Time column", tc, width = "100%"),
      shiny::fluidRow(shiny::column(6, shiny::selectInput("tu_from", "The values are in", TIME_UNIT_LABELS_CHOICES, selected = if (is.na(u0)) "days" else u0)),
                      shiny::column(6, shiny::selectInput("tu_to", "Convert to", TIME_UNIT_LABELS_CHOICES, selected = if (identical(u0, "months")) "years" else "months"))),
      if (can_add) shiny::radioButtons("tu_mode", NULL, c("Add a new column next to it (recommended: the original stays for checking)" = "add",
                                                          "Replace the column" = "replace"))
      else shiny::div(class = "alert alert-info small py-2", shiny::icon("circle-info"),
                      sprintf(" In a %s table each column has a fixed place, so the column is converted in place and renamed. The change is logged and can be undone (Undo).", TABLE_TYPES[[tb$type]]$label)),
      shiny::textInput("tu_name", "Name of the converted column", ""),
      if (can_add && identical(tb$type, "dataset")) shiny::checkboxInput("tu_use", "Use the new column in analyses instead of the original", TRUE),
      shiny::uiOutput("tu_preview"),
      shiny::p(class = "small text-muted mb-0", "1 month = 30.4375 days and 1 year = 365.25 days (average calendar lengths; a Plotwise convention, recorded with the change)."),
      footer = shiny::tagList(shiny::modalButton("Cancel"), shiny::actionButton("tu_apply", "Convert", class = "btn-primary"))))
  })
  shiny::observeEvent(list(input$tu_col, input$tu_from, input$tu_to), {
    shiny::req(input$tu_col, input$tu_from, input$tu_to)
    shiny::updateTextInput(session, "tu_name", value = time_col_name(input$tu_col, input$tu_from, input$tu_to))
  })
  tu_mode <- function() if (time_convert_can_add(rv$tbl)) input$tu_mode %||% "add" else "replace"
  tu_res <- shiny::reactive({
    shiny::req(rv$tbl, input$tu_col %in% names(rv$tbl$data), input$tu_from, input$tu_to)
    tryCatch(convert_time_column(rv$tbl$data, input$tu_col, input$tu_from, input$tu_to, tu_mode(), input$tu_name),
             error = function(e) structure(list(msg = conditionMessage(e)), class = "tu_err"))
  })
  output$tu_preview <- shiny::renderUI({
    r <- tu_res(); if (inherits(r, "tu_err")) return(shiny::div(class = "alert alert-warning small py-2", r$msg))
    v0 <- rv$tbl$data[[input$tu_col]]; v1 <- r$data[[r$column]]
    pv <- utils::head(data.frame(a = v0, b = signif(v1, 4), check.names = FALSE), 5); names(pv) <- c(input$tu_col, r$column)
    shiny::div(class = "small", shiny::strong("First rows:"), shiny::HTML(knitr_table(pv)))
  })
  shiny::observeEvent(input$tu_apply, {
    r <- tu_res(); if (inherits(r, "tu_err")) { shiny::showNotification(r$msg, type = "warning"); return() }
    remember("convert time units")
    tb <- rv$tbl; old <- input$tu_col
    tb$data <- r$data
    if (!is.null(tb$roles)) {                                      # keep roles pointing at the right column
      if (tu_mode() == "replace" || isTRUE(input$tu_use)) tb$roles <- lapply(tb$roles, function(v) if (is.character(v)) replace(v, v == old, r$column) else v)
      if (!is.null(tb$types)) tb$types[[r$column]] <- "number"
    }
    tb$prep_log <- rbind(tb$prep_log, r$log)
    rv$tbl <- tb; rv$result <- NULL; refresh_grid(); shiny::removeModal()
    shiny::showNotification(sprintf("%s: values now in %s.", r$column, input$tu_to), duration = 4)
    pw_log("INFO", "time_units", from = input$tu_from, to = input$tu_to, mode = tu_mode())
  })

  output$alluvial_cols_ui <- shiny::renderUI({
    shiny::req(rv$tbl, identical(rv$tbl$type, "dataset")); cand <- alluvial_candidate_cols(rv$tbl$data)
    shiny::selectizeInput("g_alluvial_cols", "Stages (categorical columns, in order)", cand, selected = utils::head(cand, 4), multiple = TRUE,
                          options = list(plugins = list("drag_drop", "remove_button")))
  })

  output$sig_pairs_ui <- shiny::renderUI({
    post <- rv$result$posthoc
    pk <- sig_pair_keys(post)
    if (!length(pk$keys)) return(shiny::p(class = "small text-muted mb-2", "Run an analysis with pairwise comparisons first."))
    cur <- shiny::isolate(input$g_sig_pairs)
    sel <- if (!is.null(cur) && any(cur %in% pk$keys)) intersect(cur, pk$keys)
           else {
             sig_k <- pk$keys[!is.na(post$p_adj) & post$p_adj < (rv$result$alpha %||% 0.05)]
             if (length(sig_k)) sig_k else pk$keys
           }
    shiny::div(class = "pw-sig-pairs",
      shiny::checkboxGroupInput("g_sig_pairs", NULL, choices = stats::setNames(pk$keys, pk$labels), selected = sel))
  })

  spec <- shiny::reactive({
    shiny::req(rv$tbl)
    blank <- function(x) if (is.null(x) || !nzchar(trimws(x))) NULL else x
    n <- length(group_names())
    npat <- if (identical(input$g_fill_style, "pattern")) length(tryCatch(colour_groups(rv$tbl), error = function(e) character())) else 0
    s <- c(style_spec_from(input, "g_", n, npat), list(
      graph_type = input$g_graph_type, flip = input$g_flip, panels = isTRUE(input$g_panels), error = input$g_error, center = input$g_center,
      show_points = input$g_show_points, show_values = input$g_show_values,
      label_repel = input$g_label_repel, label_scale = (input$g_label_scale %||% 100) / 100,
      hm_label_align = input$g_hm_label_align, y_log = input$g_y_log, y_reverse = input$g_y_reverse, y_from_zero = input$g_y_from_zero,
      x_log = input$g_x_log, x_reverse = input$g_x_reverse, x_num_fmt = input$g_x_num_fmt,
      y_num_fmt = input$g_y_num_fmt, caption_custom = input$g_caption_custom %||% "",
      ref_linetype = input$g_ref_linetype,
      hline_y = input$g_hline_y %||% NA_real_, hline_label = input$g_hline_label %||% "",
      vline_x = input$g_vline_x %||% NA_real_, vline_label = input$g_vline_label %||% "",
      yband_min = input$g_yband_min %||% NA_real_, yband_max = input$g_yband_max %||% NA_real_,
      ridge_overlap = input$g_ridge_overlap, ridge_median = input$g_ridge_median, ridge_overlay = input$g_ridge_overlay,
      alluvial_cols = input$g_alluvial_cols, alluvial_colour = input$g_alluvial_colour %||% "first",
      waterfall_mode = input$g_waterfall_mode, dumbbell_sort = input$g_dumbbell_sort,
      loess_span = input$g_loess_span, parallel_scale = input$g_parallel_scale,
      sig_show = input$g_sig_show, sig_hide_ns = input$g_sig_hide_ns, sig_spacing = input$g_sig_spacing,
      sig_custom = input$g_sig_custom, sig_pairs = input$g_sig_pairs %||% character(0),
      fit_line = input$g_fit_line, fit_ci = input$g_fit_ci,
      ellipses = input$g_ellipses, point_labels = input$g_point_labels,
      km_ci = input$g_km_ci, km_censor = input$g_km_censor, km_risk = input$g_km_risk, km_median = input$g_km_median,
      km_percent = input$g_km_percent, dose_ec50 = input$g_dose_ec50,
      sp_colour = input$g_sp_colour, sp_show_subs = input$g_sp_show_subs, sp_sub_size = input$g_sp_sub_size, sp_sub_alpha = input$g_sp_sub_alpha,
      sp_sub_spread = input$g_sp_sub_spread, sp_unit_size = input$g_sp_unit_size, sp_unit_shape = input$g_sp_unit_shape,
      sp_lines = input$g_sp_lines, sp_legend = input$g_sp_legend, sp_caption = input$g_sp_caption,
      vol_label_size = input$g_vol_label_size, vol_label_vars = input$g_vol_label_vars, vol_lines = input$g_vol_lines, vol_label_box = input$g_vol_label_box,
      hm_rows_cluster = input$g_hm_rows_cluster, hm_cols_cluster = !identical(input$g_hm_col_order, "none"), hm_col_order = input$g_hm_col_order %||% "cluster", hm_zlim = input$g_hm_zlim,
      hm_low = input$g_hm_low, hm_mid = input$g_hm_mid, hm_high = input$g_hm_high, hm_row_size = (input$g_hm_row_size %||% 100) / 100,
      hm_col_size = (input$g_hm_col_size %||% 100) / 100, hm_row_labels = input$g_hm_row_labels, hm_col_labels = input$g_hm_col_labels,
      hm_borders = input$g_hm_borders, hm_values = input$g_hm_values, hm_value_size = (input$g_hm_value_size %||% 100) / 100, hm_triangle = input$g_hm_triangle,
      hm_top = as.numeric(input$g_hm_top %||% 50), fo_sort = input$g_fo_sort, fo_values = input$g_fo_values, fo_ref_line = input$g_fo_ref_line,
      volcano_labels = input$g_volcano_labels, hm_scale = input$g_hm_scale, hm_dist = input$g_hm_dist, hm_link = input$g_hm_link,
      hm_cluster = input$g_hm_cluster, hm_cor = input$g_hm_cor, hm_palette = input$g_hm_palette,
      y_break = input$g_y_break, y_break_from = input$g_y_break_from %||% NA, y_break_to = input$g_y_break_to %||% NA,
      y_break_upper = input$g_y_break_upper,
      vary_shapes = input$g_vary_shapes, custom_linetypes = input$g_custom_linetypes,
      linetypes = if (isTRUE(input$g_custom_linetypes)) vapply(seq_len(n), function(k) input[[paste0("g_lt_", k)]] %||% "solid", character(1)) else character(),
      bar_connect = input$g_bar_connect, bar_connect_col = input$g_bar_connect_col,
      err_upper = input$g_err_upper, bar_sig_shade = input$g_bar_sig_shade,
      ba_mean = input$g_ba_mean, rm_numeric_x = input$g_rm_numeric_x, rm_band = input$g_rm_band,
      actogram_double = !isFALSE(input$g_actogram_double), actogram_ymax = input$g_actogram_ymax %||% NA_real_, actogram_one_colour = isTRUE(input$g_actogram_one_colour),
      peak_auto = input$g_peak_auto, peak_n = input$g_peak_n, peak_prom = input$g_peak_prom, peak_arrow = input$g_peak_arrow,
      y2_title = input$g_y2_title %||% "", y2_min = input$g_y2_min %||% NA_real_, y2_max = input$g_y2_max %||% NA_real_, y2_linetype = input$g_y2_linetype,
      top_x_label = input$g_top_x_label %||% "", top_x_scale = input$g_top_x_scale %||% 1, top_x_offset = input$g_top_x_offset %||% 0,
      thresh_preset = input$g_thresh_preset, thresh_breaks = input$g_thresh_breaks %||% "50, 70, 90",
      thresh_cols = input$g_thresh_cols %||% "#FF7D45, #FFDB13, #65CBF3, #0053D6",
      curve_model = input$g_curve_model, curve_drop_mid = input$g_curve_drop_mid, curve_eq_box = input$g_curve_eq_box,
      annotations = c(rv$annotations, if (!is.null(ann_draft_d())) list(ann_draft_d())),
      inset_img = if (!is.null(rv$inset_img)) list(path = rv$inset_img$path, name = rv$inset_img$name, pos = input$g_inset_pos %||% "tl", size = input$g_inset_size %||% 0.36) else NULL,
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
    msg <- if (!axis_break_ok(rv$tbl, s)) "Not available for this graph type, horizontal/reversed axis, or a logarithmic axis."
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
    avail <- (input$pw_vh %||% 900) - 250            # fit the window: navbar, canvas header, hint and padding
    round(max(260, min(720, avail, w * s$height / s$width)))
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
      a = list(rows = which(txt(d[[1]]) == val), cols = names(d)[seq_len(min(4, ncol(d)))],
               ro = c(names(d)[1:2], if (ncol(d) >= 4) names(d)[4])),
      ab = { ab <- strsplit(val, "||", fixed = TRUE)[[1]]
        list(rows = which(txt(d[[1]]) == ab[1] & txt(d[[2]]) == ab[2]),
             cols = names(d)[seq_len(min(4, ncol(d)))],
             ro = c(names(d)[1:2], if (ncol(d) >= 4) names(d)[4])) },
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
      !isTRUE(input$g_graph_type %in% c("roc", "estimation", "boot_dist", "before_after", "bland_altman", "roc_compare", "rmst", "prop_ci", "rm_spaghetti"))
    shiny::p(class = "small text-muted mt-2",
      if (clickable) "Click a group (or point) in the interactive view to show its values here. " else "Choose which values to show above. ",
      "Edits are saved to your table, and the last analysis is re-run so statistics and stars stay up to date. Add rows or columns on the Data page.")
  })

  shiny::observeEvent(input$g_toggle_data, { drawer_open(!isTRUE(drawer_open())) })
  shiny::observeEvent(input$g_close_drawer, { drawer_open(FALSE) })
  shiny::observeEvent(drawer_open(), {
    open <- isTRUE(drawer_open())
    shinyjs::toggleClass(id = "pw-graph-drawer", class = "is-open", condition = open)
    shinyjs::toggleClass(id = "g_toggle_data", class = "active", condition = open)
    session$sendCustomMessage("pw-drawer-toggled", list(open = open))
  }, ignoreInit = TRUE)

  # click -> selection
  shiny::observeEvent(input$iplot_click, {
    ck <- input$iplot_click; tb <- rv$tbl; s <- spec()
    shiny::req(tb, !is.null(ck$x), !is.null(ck$y))
    if (!is.null(ann_pick())) {                      # placing a callout, not selecting a point
      fx <- if (flip_ok(s)) ck$y else ck$x; fy <- if (flip_ok(s)) ck$x else ck$y
      r4 <- function(v) signif(v, 4)
      if (identical(ann_pick(), "tip")) { shiny::updateNumericInput(session, "g_ann_xto", value = r4(fx)); shiny::updateNumericInput(session, "g_ann_yto", value = r4(fy)) }
      else { shiny::updateNumericInput(session, "g_ann_x", value = r4(fx)); shiny::updateNumericInput(session, "g_ann_y", value = r4(fy)) }
      ann_pick(NULL); shiny::removeNotification("ann_pick_note"); session$sendCustomMessage("pwAnnPicked", list())
      return()
    }
    gt <- s$graph_type
    show_all <- function() {   # graphs where a click cannot be traced to one value: show the whole table
      rv$sel_point <- NULL; rv$sel <- "all"; shiny::updateSelectInput(session, "sel_choice", selected = "all")
      if (!isTRUE(drawer_open())) drawer_open(TRUE)
      pw_log("INFO", "graph_click_select", kind = "all")
    }
    if (gt %in% c("roc", "estimation", "boot_dist", "bland_altman", "roc_compare", "rmst", "prop_ci", "ridgeline", "ecdf", "dumbbell", "waterfall", "grouped_heatmap", "balloon", "mosaic", "sankey", "alluvial", "parallel", "radar", "forest", "reg_diag", "pred_prob")) return(show_all())
    flipped <- flip_ok(s)
    cx_click <- if (flipped) ck$y else ck$x
    cy_click <- if (flipped) ck$x else ck$y
    xrange <- if (flipped) c(ck$domain$bottom, ck$domain$top) else c(ck$domain$left, ck$domain$right)
    yrange <- if (flipped) c(ck$domain$left, ck$domain$right) else c(ck$domain$bottom, ck$domain$top)
    hit <- nearest_point(pmap(), cx_click, cy_click, xrange, yrange)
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
      if (!isTRUE(drawer_open())) drawer_open(TRUE)
      pw_log("INFO", "graph_click_point", kind = sub(":.*", "", key))
      return()
    }
    rv$sel_point <- NULL
    key <- switch(tb$type,
      column = { lv <- ord_levels(levels(column_long(tb)$group), current_order()); i <- round(cx_click)
        if (i >= 1 && i <= length(lv)) paste0("col:", lv[i]) },
      grouped = { l <- grouped_long(apply_order(tb, current_order())); a <- levels(l$A); b <- levels(l$B); i <- round(cx_click)
        if (i >= 1 && i <= length(a)) {
          if (gt %in% c("interaction", "rm_spaghetti")) paste0("a:", a[i]) else {
            j <- round((cx_click - i) / (0.8 / length(b)) + (length(b) + 1) / 2)
            j <- min(max(j, 1), length(b)); paste0("ab:", a[i], "||", b[j]) } } },
      nested = { lv <- levels(nested_long(apply_order(tb, current_order()))$group); i <- round(cx_click)
        if (i >= 1 && i <= length(lv)) paste0("grp:", lv[i]) },
      contingency = { lv <- rownames(contingency_matrix(apply_order(tb, current_order()))); i <- round(cx_click)
        if (i >= 1 && i <= length(lv)) paste0("row:", lv[i]) },
      xy = { l <- xy_long(tb); if (nrow(l)) {
        xr <- diff(range(l$x)) %||% 1; yr <- diff(range(l$y)) %||% 1
        cx <- if (isTRUE(gt == "dose_curve") && all(l$x > 0)) log10(l$x) else l$x
        xr <- diff(range(cx)); if (!is.finite(xr) || xr == 0) xr <- 1; if (!is.finite(yr) || yr == 0) yr <- 1
        k <- which.min(((cx - cx_click) / xr)^2 + ((l$y - cy_click) / yr)^2)
        if (!isTRUE(tb$replicates)) paste0("ser:", as.character(l$series[k])) else "all" } },
      NULL)
    if (!is.null(key)) {
      rv$sel <- key
      shiny::updateSelectInput(session, "sel_choice", selected = key)
      if (!isTRUE(drawer_open())) drawer_open(TRUE)
      pw_log("INFO", "graph_click_select", kind = sub(":.*", "", key))
    } else show_all()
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
    shiny::span(class = "pw-meta-pill", sprintf("%s \u00D7 %s in \u00B7 %s dpi \u00B7 %s",
                                               fmt_num(s$width, mode = "auto"), fmt_num(s$height, mode = "auto"), s$dpi,
                                               toupper(input$g_format %||% "png")))
  })

  output$graph_note <- shiny::renderUI({
    if (is.null(rv$tbl)) return(shiny::div(class = "alert alert-info", "Load some data first (Start page)."))
    if (!table_ok()) return(shiny::div(class = "alert alert-warning", "Fix the data problems on the Data page first."))
    if (rv$tbl$type == "column" && is.null(rv$result))
      return(shiny::div(class = "alert alert-light small", shiny::icon("circle-info"),
        " Run an analysis first and its significance brackets appear on this graph."))
    NULL
  })

  shiny::observeEvent(input$nav, {
    if (identical(input$nav, "start")) {
      if (isTRUE(keep_start_view())) keep_start_view(FALSE) else bslib::nav_select("start_views", "home")
    }
    if (input$nav == "graph" && !rv$graph_seen && !is.null(rv$tbl)) {
      rv$graph_seen <- TRUE
      show_next("Make it publication-ready",
                "Pick a journal preset or change the settings on the left. Print preview shows the graph exactly as it will be exported.",
                next_steps_after_graph(), page = "graph")
    }
  })

  shiny::observeEvent(input$g_preset, {
    pid <- input$g_preset
    shiny::req(nzchar(pid), pid %in% names(GRAPH_PRESETS))
    p <- GRAPH_PRESETS[[pid]]
    shiny::updateNumericInput(session, "g_width", value = p$width)
    shiny::updateNumericInput(session, "g_height", value = p$height)
    shiny::updateSliderInput(session, "g_dpi", value = p$dpi)
    shiny::updateSliderInput(session, "g_base_size", value = p$base_size)
    shiny::updateSelectInput(session, "g_theme", selected = p$theme)
    shiny::updateSelectInput(session, "g_font_family", selected = p$font_family)
    shiny::updateSliderInput(session, "g_line_width", value = p$line_width)
    shiny::updateSliderInput(session, "g_point_size", value = p$point_size)
    if (!is.null(p$palette)) shiny::updateSelectInput(session, "g_palette", selected = p$palette)
    if (!is.null(p$fill_style)) shiny::updateRadioButtons(session, "g_fill_style", selected = p$fill_style)
    if (!is.null(p$outline_mode)) shiny::updateRadioButtons(session, "g_outline_mode", selected = p$outline_mode)
    rv$g_auto_size <- FALSE
    shiny::showNotification(sprintf("Applied preset: %s", p$label), duration = 2.5)
  }, ignoreInit = TRUE)

  shiny::observeEvent(input$g_reset, {
    d <- default_spec(rv$tbl$type %||% "column")
    shiny::updateSelectInput(session, "g_error", selected = d$error)
    for (k in c("center", "fill_style", "sig_style", "outline_mode", "panel_border", "panel_bg", "title_align",
                "waterfall_mode", "dumbbell_sort", "parallel_scale")) shiny::updateRadioButtons(session, paste0("g_", k), selected = d[[k]])
    for (k in c("point_size", "point_alpha", "point_stroke", "jitter", "bar_width", "bar_alpha", "line_width", "err_width", "base_size", "x_angle", "sig_size",
                "gap_title_x", "gap_title_y", "gap_ticks", "gap_legend", "ridge_overlap", "loess_span"))
      shiny::updateSliderInput(session, paste0("g_", k), value = d[[k]])
    for (k in c("sp_sub_size", "sp_sub_alpha", "sp_sub_spread", "sp_unit_size", "vol_label_size")) shiny::updateSliderInput(session, paste0("g_", k), value = d[[k]])
    for (k in c("hm_row_size", "hm_col_size", "hm_value_size")) shiny::updateSliderInput(session, paste0("g_", k), value = 100)
    for (k in c("sp_show_subs", "sp_lines", "sp_legend", "sp_caption", "vol_lines", "vol_label_box", "hm_rows_cluster", "hm_cols_cluster",
                "hm_row_labels", "hm_col_labels", "hm_borders", "hm_values", "fo_values", "fo_ref_line", "ridge_median", "ridge_overlay")) shiny::updateCheckboxInput(session, paste0("g_", k), value = d[[k]])
    for (k in c("sp_colour", "hm_triangle", "fo_sort", "hm_col_order")) shiny::updateRadioButtons(session, paste0("g_", k), selected = d[[k]])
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
    for (k in c("flip", "panels", "show_points", "show_values", "bold_titles", "bold_axis_text", "y_log", "x_log", "y_reverse", "x_reverse",
                "y_from_zero", "sig_show", "sig_hide_ns", "sig_custom", "fit_line", "fit_ci", "ellipses", "point_labels", "y_break"))
      shiny::updateCheckboxInput(session, paste0("g_", k), value = d[[k]])
    for (k in c("palette", "theme", "font_family", "grid", "aspect", "legend_pos", "y_num_fmt", "x_num_fmt", "ref_linetype"))
      shiny::updateSelectInput(session, paste0("g_", k), selected = d[[k]])
    shiny::updateSelectInput(session, "g_point_shape", selected = d$point_shape)
    for (k in c("title", "subtitle", "caption_custom", "x_title", "y_title", "hline_label", "vline_label")) shiny::updateTextInput(session, paste0("g_", k), value = "")
    shiny::updateCheckboxInput(session, "g_actogram_double", value = TRUE); shiny::updateNumericInput(session, "g_actogram_ymax", value = NA)
    shiny::updateNumericInput(session, "g_y_min", value = NA); shiny::updateNumericInput(session, "g_y_max", value = NA)
    shiny::updateNumericInput(session, "g_x_min", value = NA); shiny::updateNumericInput(session, "g_x_max", value = NA)
    shiny::updateNumericInput(session, "g_hline_y", value = NA); shiny::updateNumericInput(session, "g_vline_x", value = NA)
    shiny::updateNumericInput(session, "g_yband_min", value = NA); shiny::updateNumericInput(session, "g_yband_max", value = NA)
    shiny::updateNumericInput(session, "g_y_break_from", value = NA); shiny::updateNumericInput(session, "g_y_break_to", value = NA)
    shiny::updateNumericInput(session, "g_width", value = 5); shiny::updateNumericInput(session, "g_height", value = 4)
    shiny::updateSliderInput(session, "g_dpi", value = 300)
    shiny::updateSelectInput(session, "g_preset", selected = "")
    shiny::updateSliderInput(session, "g_frame_lwd", value = 0)
    shiny::updateSliderInput(session, "g_legend_x", value = 0.96); shiny::updateSliderInput(session, "g_legend_y", value = 0.96)
    shiny::updateSliderInput(session, "g_peak_prom", value = 0.05)
    for (k in c("minor_ticks", "legend_frame", "vary_shapes", "custom_linetypes", "bar_connect", "err_upper", "bar_sig_shade", "ba_mean", "rm_numeric_x", "rm_band", "actogram_one_colour")) {
      shiny::updateCheckboxInput(session, paste0("g_", k), value = FALSE)
    }
    for (k in c("peak_auto", "peak_arrow", "curve_drop_mid", "curve_eq_box")) shiny::updateCheckboxInput(session, paste0("g_", k), value = TRUE)
    shiny::updateSelectInput(session, "g_y2_linetype", selected = "dotted"); shiny::updateSelectInput(session, "g_curve_model", selected = "boltzmann")
    shiny::updateRadioButtons(session, "g_thresh_preset", selected = "plddt")
    shiny::updateTextInput(session, "g_y2_title", value = ""); shiny::updateTextInput(session, "g_top_x_label", value = "")
    shiny::updateNumericInput(session, "g_y2_min", value = NA); shiny::updateNumericInput(session, "g_y2_max", value = NA)
    shiny::updateNumericInput(session, "g_top_x_scale", value = 1); shiny::updateNumericInput(session, "g_top_x_offset", value = 0)
    shiny::updateNumericInput(session, "g_peak_n", value = 5)
    rv$annotations <- list(); rv$inset_img <- NULL
  })
  shiny::observeEvent(rv$tbl$type, {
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

  # ---- Pin to figure, reproducible ggplot2 script, Style JSON ------------------
  shiny::observeEvent(input$g_pin_panel, {
    shiny::req(rv$tbl, table_ok())
    s <- spec(); p <- tryCatch(plot_obj(), error = function(e) NULL); shiny::req(p)
    lr <- shiny::isolate(rv$last_run)
    lbl <- if (nzchar(trimws(s$title %||% ""))) trimws(s$title) else (GRAPH_GALLERY_LABELS[[s$graph_type]] %||% s$graph_type)
    pin_panel(lbl, p, list(source = "main", tbl = rv$tbl, spec = s,
                           result_test = lr$test %||% NULL, result_opts = lr$opts %||% NULL))
  })
  output$dl_plot_script <- shiny::downloadHandler(
    filename = function() sprintf("plotwise_graph_%s.R", spec()$graph_type %||% "plot"),
    content = function(file) {
      shiny::req(rv$tbl, table_ok())
      s <- spec(); lr <- shiny::isolate(rv$last_run)
      txt <- plot_script(rv$tbl, s, shiny::isolate(rv$result), lr$opts %||% list(), input$g_format %||% "png")
      writeLines(txt, file)
    }
  )
  output$dl_style_json <- shiny::downloadHandler(
    filename = function() sprintf("plotwise_style_%s.json", format(Sys.Date())),
    content = function(file) writeLines(export_style_json(spec()), file)
  )
  shiny::observeEvent(input$upload_style_json, {
    f <- input$upload_style_json; shiny::req(f)
    st <- tryCatch(import_style_json(f$datapath), error = function(e) {
      shiny::showNotification(conditionMessage(e), type = "error", duration = 8); NULL
    })
    shiny::req(st)
    apply_spec_to_inputs(st)
    shiny::showNotification("Style theme applied.", duration = 3)
  })

  # ---- Multi-panel Figure Composer --------------------------------------------
  composer_fig <- shiny::reactive({
    shiny::req(length(rv$panels) > 0L)
    compose_figure(
      rv$panels,
      layout = input$cmp_layout %||% "auto",
      tag_levels = input$cmp_tags %||% "A",
      unify_font = isTRUE(input$cmp_unify_font),
      base_size = input$cmp_base_size %||% 11,
      font_family = input$cmp_font_family %||% "sans",
      title = input$cmp_title %||% "",
      subtitle = input$cmp_subtitle %||% "",
      caption = input$cmp_caption %||% "",
      collect_guides = isTRUE(input$cmp_collect_guides)
    )
  })
  output$composer_list <- shiny::renderUI({
    pns <- rv$panels
    if (!length(pns)) return(shiny::p(class = "small text-muted mt-1", "No panels pinned yet. Click 'Pin to figure' on the Graph tab or any module."))
    tags_lbl <- switch(input$cmp_tags %||% "A", A = LETTERS, a = letters, `1` = as.character(seq_len(26L)), rep("", 26L))
    mv <- function(i, d) sprintf("Shiny.setInputValue('cmp_move', {i: %d, d: %d}, {priority: 'event'})", i, d)
    rmv <- function(i) sprintf("Shiny.setInputValue('cmp_remove', %d, {priority: 'event'})", i)
    shiny::tags$ul(class = "pw-composer-list", lapply(seq_along(pns), function(i) {
      shiny::tags$li(class = "pw-composer-item",
        shiny::span(class = "pw-composer-tag", if (nzchar(tags_lbl[i] %||% "")) tags_lbl[i] else as.character(i)),
        shiny::div(class = "pw-composer-lbl", pns[[i]]$label,
          shiny::div(class = "pw-composer-src", switch(pns[[i]]$source %||% "main", main = "Graph", upload = "Uploaded image", "Module"))),
        if (!is.null(pns[[i]]$image)) shiny::tags$button(type = "button", class = "btn btn-sm btn-link p-0 px-1", title = "Crop this image",
          onclick = sprintf("Shiny.setInputValue('cmp_crop', %d, {priority: 'event'})", i), shiny::icon("crop-simple")),
        shiny::tags$button(type = "button", class = "btn btn-sm btn-link p-0 px-1", title = "Move up", onclick = mv(i, -1), disabled = if (i == 1L) NA, "\u2191"),
        shiny::tags$button(type = "button", class = "btn btn-sm btn-link p-0 px-1", title = "Move down", onclick = mv(i, 1), disabled = if (i == length(pns)) NA, "\u2193"),
        shiny::tags$button(type = "button", class = "btn btn-sm btn-link text-danger p-0 px-1", title = "Remove", onclick = rmv(i), "\u00D7"))
    }))
  })
  shiny::observeEvent(input$cmp_upload_img, {
    files <- input$cmp_upload_img; shiny::req(files)
    added <- 0L
    cur <- rv$panels
    for (k in seq_len(nrow(files))) {
      ext <- tolower(tools::file_ext(files$name[k] %||% "png"))
      dest <- tempfile(pattern = "pw_cmp_", fileext = paste0(".", if (nzchar(ext)) ext else "png"))
      if (!file.copy(files$datapath[k], dest, overwrite = TRUE)) next
      pnl <- tryCatch(composer_image_panel(dest, label = tools::file_path_sans_ext(files$name[k])), error = function(e) {
        shiny::showNotification(sprintf("Could not load %s: %s", files$name[k], conditionMessage(e)), type = "error", duration = 6)
        NULL
      })
      if (!is.null(pnl)) {
        cur[[length(cur) + 1L]] <- pnl
        added <- added + 1L
      }
    }
    if (added > 0L) {
      rv$panels <- cur
      shiny::showNotification(sprintf("Added %d uploaded image%s to Figure Builder.", added, if (added == 1L) "" else "s"), duration = 3)
    }
  })
  # ---- Crop an uploaded image --------------------------------------------------------------
  crop_i <- shiny::reactiveVal(NULL)
  shiny::observeEvent(input$cmp_crop, {
    i <- input$cmp_crop; pn <- rv$panels[[i]]; shiny::req(pn$image)
    crop_i(i); cr <- round(100 * (pn$image$crop %||% c(0, 0, 0, 0)))
    sl <- function(id, lab, v) shiny::sliderInput(id, lab, 0, 100 * CROP_MAX, v, step = 1, post = "%", ticks = FALSE, width = "100%")
    shiny::showModal(shiny::modalDialog(title = shiny::span(shiny::icon("crop-simple"), sprintf(" Crop: %s", pn$label)), size = "l", easyClose = TRUE,
      bslib::layout_columns(col_widths = c(4, 8),
        shiny::div(sl("crop_l", "Left", cr[1]), sl("crop_r", "Right", cr[2]), sl("crop_t", "Top", cr[3]), sl("crop_b", "Bottom", cr[4]),
          shiny::div(class = "d-flex gap-2",
            shiny::actionButton("crop_trim", "Trim white margins", icon = shiny::icon("scissors"), class = "btn-sm btn-outline-secondary"),
            shiny::actionButton("crop_reset", "No crop", class = "btn-sm btn-outline-secondary")),
          shiny::p(class = "small text-muted mt-2", "Cut away borders, captions or panel letters that came with the image. The original file is kept, so you can change the crop later.")),
        shiny::plotOutput("crop_preview", height = "360px")),
      footer = shiny::tagList(shiny::modalButton("Cancel"), shiny::actionButton("crop_apply", "Apply crop", class = "btn-primary"))))
  })
  crop_now <- shiny::reactive(c(input$crop_l %||% 0, input$crop_r %||% 0, input$crop_t %||% 0, input$crop_b %||% 0) / 100)
  output$crop_preview <- shiny::renderPlot({
    i <- crop_i(); pn <- rv$panels[[i]]; shiny::req(pn$image)
    external_image_plot(pn$image$path, crop = crop_now()) + ggplot2::theme(plot.background = ggplot2::element_rect(colour = "#94A3B8", fill = NA))
  }, res = 96)
  set_crop <- function(cr) for (k in 1:4) shiny::updateSliderInput(session, c("crop_l", "crop_r", "crop_t", "crop_b")[k], value = round(100 * cr[k]))
  shiny::observeEvent(input$crop_trim, { pn <- rv$panels[[crop_i()]]; shiny::req(pn$image)
    set_crop(tryCatch(image_trim_bounds(read_raster_image(pn$image$path)), error = function(e) c(0, 0, 0, 0))) })
  shiny::observeEvent(input$crop_reset, set_crop(c(0, 0, 0, 0)))
  shiny::observeEvent(input$crop_apply, {
    i <- crop_i(); pns <- rv$panels; pn <- pns[[i]]; shiny::req(pn$image)
    new <- tryCatch(composer_image_panel(pn$image$path, pn$label, pn$id, crop = crop_now()), error = function(e) { shiny::showNotification(conditionMessage(e), type = "error"); NULL })
    shiny::req(new); pns[[i]] <- new; rv$panels <- pns; shiny::removeModal()
  })
  shiny::observeEvent(input$cmp_move, {
    pns <- rv$panels; m <- input$cmp_move; i <- m$i; j <- i + m$d
    if (j >= 1L && j <= length(pns)) { pns[c(i, j)] <- pns[c(j, i)]; rv$panels <- pns }
  })
  shiny::observeEvent(input$cmp_remove, {
    i <- input$cmp_remove
    if (!is.null(i) && i >= 1L && i <= length(rv$panels)) rv$panels <- rv$panels[-i]
  })
  shiny::observeEvent(input$cmp_clear, { rv$panels <- list() })

  output$composer_canvas <- shiny::renderUI({
    if (!length(rv$panels)) {
      return(bslib::card(class = "pw-placeholder", bslib::card_body(
        shiny::icon("table-cells-large", class = "fa-2x text-muted"),
        shiny::h5(class = "mt-2", "Build a multi-panel publication figure"),
        shiny::p(class = "text-muted mb-0", "Click 'Pin to figure' on the Graph tab or any module, or upload external PNG/JPG/TIFF images from the sidebar to combine them here."))))
    }
    w <- max(2, input$cmp_w %||% 8); h <- max(2, input$cmp_h %||% 5)
    bslib::card(
      bslib::card_header(class = "d-flex align-items-center justify-content-between",
        shiny::span(shiny::strong(sprintf("%d panel%s", length(rv$panels), if (length(rv$panels) == 1L) "" else "s")),
                    " \u2014 ", sprintf("%.1f \u00D7 %.1f in (%d dpi)", w, h, as.integer(input$cmp_dpi %||% 300))),
        shiny::span(class = "small text-muted", "Live composite preview")),
      bslib::card_body(shiny::div(class = "pw-composer-wrap", shiny::imageOutput("composer_plot", height = "auto"))))
  })
  output$composer_plot <- shiny::renderImage({
    fig <- tryCatch(composer_fig(), error = function(e) NULL); shiny::req(fig)
    w <- max(2, input$cmp_w %||% 8); h <- max(2, input$cmp_h %||% 5)
    pr <- min(2, max(1, session$clientData$pixelratio %||% 1))
    f <- tempfile(fileext = ".png")
    ggplot2::ggsave(f, fig, width = w, height = h, dpi = 96 * pr, device = "png", bg = "white")
    list(src = f, contentType = "image/png", alt = "Composed figure",
         style = sprintf("width:100%%;max-width:%dpx;height:auto;aspect-ratio:%s/%s;", round(w * 96), w, h))
  }, deleteFile = TRUE)
  output$dl_composer_btn <- shiny::renderUI({
    if (length(rv$panels) > 0L) shiny::downloadButton("dl_composer", "Export figure", class = "btn-primary btn-sm flex-grow-1")
    else shiny::tags$button(type = "button", class = "btn btn-primary btn-sm flex-grow-1", disabled = NA,
                            title = "Pin a graph to the Figure board first", "Export figure")
  })
  output$dl_composer <- shiny::downloadHandler(
    filename = function() sprintf("plotwise_figure.%s", input$cmp_fmt %||% "png"),
    content = function(file) {
      fig <- composer_fig()
      w <- max(2, input$cmp_w %||% 8); h <- max(2, input$cmp_h %||% 5); dpi <- min(1200, max(150, input$cmp_dpi %||% 300))
      save_plot(fig, file, input$cmp_fmt %||% "png", w, h, dpi)
    }
  )

  # ---- Project save & open (.plotwise archive) --------------------------------
  shiny::observeEvent(input$open_project_modal, {
    has_tbl <- !is.null(rv$tbl)
    n_pan <- length(rv$panels)
    shiny::showModal(shiny::modalDialog(
      title = shiny::span(shiny::icon("folder-open"), " Plotwise project (.plotwise)"),
      easyClose = TRUE, size = "m",
      shiny::div(class = "pw-project-summary",
        shiny::div(shiny::strong("Current workspace: "),
                   if (has_tbl) sprintf("%s table (%d rows \u00D7 %d cols)", TABLE_TYPES[[rv$tbl$type]]$label, nrow(rv$tbl$data), ncol(rv$tbl$data))
                   else "Empty (no data loaded)"),
        if (!is.null(rv$last_run)) shiny::div(shiny::strong("Last analysis: "), TESTS[[rv$last_run$test]]$label),
        if (!is.null(rv$study_plan)) shiny::div(shiny::strong("Study plan: "), rv$study_plan$design_label),
        shiny::div(shiny::strong("Figure board: "), sprintf("%d panel(s)", n_pan))
      ),
      shiny::h6("Save current project"),
      shiny::p(class = "small text-muted mb-2", "Saves your table, analysis settings, graph styling, study plan, run history and pinned main graphs into one portable .plotwise archive."),
      shiny::downloadButton("dl_project", "Save .plotwise project", class = "btn-primary btn-sm mb-3"),
      shiny::hr(),
      shiny::h6("Open saved project"),
      shiny::fileInput("upload_project", NULL, accept = c(".plotwise", ".zip"), buttonLabel = "Choose .plotwise file"),
      footer = shiny::modalButton("Close")
    ))
  })
  output$dl_project <- shiny::downloadHandler(
    filename = function() sprintf("plotwise_project_%s.plotwise", format(Sys.Date())),
    content = function(file) {
      st <- list(
        tbl = shiny::isolate(rv$tbl),
        spec = tryCatch(spec(), error = function(e) NULL),
        preset_goal = shiny::isolate(rv$preset_goal),
        preset_test = shiny::isolate(rv$preset_test),
        last_run = shiny::isolate(rv$last_run),
        study_plan = shiny::isolate(rv$study_plan),
        run_history = shiny::isolate(rv$run_history),
        methods_log = shiny::isolate(rv$methods_log),
        panels = shiny::isolate(rv$panels),
        composer_opts = list(
          layout = input$cmp_layout %||% "auto", tags = input$cmp_tags %||% "A",
          unify_font = isTRUE(input$cmp_unify_font), base_size = input$cmp_base_size %||% 11,
          font_family = input$cmp_font_family %||% "sans", collect_guides = isTRUE(input$cmp_collect_guides),
          title = input$cmp_title %||% "", subtitle = input$cmp_subtitle %||% "", caption = input$cmp_caption %||% "",
          width = input$cmp_w %||% 8, height = input$cmp_h %||% 5, dpi = input$cmp_dpi %||% 300
        )
      )
      save_plotwise_project(file, st)
    }
  )
  shiny::observeEvent(input$upload_project, {
    f <- input$upload_project; shiny::req(f)
    st <- tryCatch(load_plotwise_project(f$datapath), error = function(e) {
      shiny::showNotification(conditionMessage(e), type = "error", duration = 10); NULL
    })
    shiny::req(st)
    shiny::removeModal()
    if (!is.null(st$tbl)) {
      load_table(st$tbl, popup = FALSE, goal = st$preset_goal, graph = st$spec$graph_type, preset_test = st$preset_test)
    }
    rv$result <- st$result
    rv$last_run <- st$last_run
    rv$study_plan <- st$study_plan
    rv$run_history <- st$run_history %||% list()
    rv$methods_log <- st$methods_log %||% list()
    rv$panels <- st$panels %||% list()
    rv$panel_seq <- length(rv$panels)
    if (!is.null(st$spec)) apply_spec_to_inputs(st$spec)
    co <- st$composer_opts %||% list()
    if (!is.null(co$layout)) shiny::updateSelectInput(session, "cmp_layout", selected = co$layout)
    if (!is.null(co$tags)) shiny::updateSelectInput(session, "cmp_tags", selected = co$tags)
    if (!is.null(co$unify_font)) shiny::updateCheckboxInput(session, "cmp_unify_font", value = isTRUE(co$unify_font))
    if (!is.null(co$collect_guides)) shiny::updateCheckboxInput(session, "cmp_collect_guides", value = isTRUE(co$collect_guides))
    if (!is.null(co$width)) shiny::updateNumericInput(session, "cmp_w", value = co$width)
    if (!is.null(co$height)) shiny::updateNumericInput(session, "cmp_h", value = co$height)
    msg <- if (st$skipped_module_panels > 0L)
      sprintf("Project restored (%d main panel(s); %d module-only panel(s) could not be rebuilt offline).", length(rv$panels), st$skipped_module_panels)
      else "Plotwise project restored."
    shiny::showNotification(msg, duration = 6)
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
      combo_why_ui(n$test, NULL, compact = TRUE),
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
    z <- input$dt_zoom %||% 0.8; br <- input$dt_branch %||% "start"
    tr <- dt_flow_layout(dt_flow_tree(br, NULL, if (br == "start") character() else "start"))
    rooty <- (12 + tr$row * 76 + 33) * z     # first question sits on the left, centred on its branches
    shiny::tagList(shiny::HTML(dt_flow_svg(TRUE, z, br)),
      shiny::tags$script(shiny::HTML(sprintf("setTimeout(function(){var f=document.querySelector('.pw-flow'); if(f){f.scrollLeft=0; f.scrollTop=Math.max(0, %g - f.clientHeight/2);}}, 50);", rooty))))
  })
  output$dt_flow_dl <- shiny::downloadHandler(filename = "plotwise_which_test_flowchart.svg", content = function(file) writeLines(dt_flow_svg(FALSE, 1, input$dt_branch %||% "start"), file))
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
    if (n$test %in% c("welch_t", "student_t", "mann_whitney", "paired_t", "wilcoxon_paired", "roc", "bland_altman") && sample && n$type == "column" && ncol(tb$data) > 2) tb$data <- tb$data[1:2]
    if (n$test %in% c("paired_t", "wilcoxon_paired", "rm_anova", "friedman", "bland_altman", "icc")) tb$paired <- TRUE
    if (sample && n$test %in% c("logistic", "roc_compare")) { tb$roles$outcome <- "Low birth weight"; tb$reference[["Low birth weight"]] <- "Yes" }
    if (sample && n$test == "goodness_of_fit" && n$type == "contingency" && nrow(tb$data) > 1) tb$data <- tb$data[1, , drop = FALSE]
    pw_log("INFO", "decision_map_used", test = n$test, sample = sample)
    load_table(tb, popup = FALSE, goal = n$goal,
               graph = switch(n$test, roc = "roc", roc_compare = "roc_compare", bland_altman = "bland_altman",
                              dose_response = "dose_curve", volcano = "volcano", reverse_km = "reverse_km",
                              rmst = "rmst", twoway_rm = "rm_spaghetti", cochran_armitage = "prop_ci",
                              multi_cox = "forest", poisson_reg = "forest", negbin_reg = "forest", ordinal_reg = "forest",
                              if (n$type == "nested") "superplot" else NULL))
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
  ss_guide_server(input, output, session, list(prefill = function(vals) {
    ss_prefill(vals); shiny::updateSelectInput(session, "ss_design", selected = vals$id)
    shiny::updateRadioButtons(session, "pw_solve", selected = "n")
    shiny::updateSelectInput(session, "pw_alpha", selected = vals$alpha %||% input$ssg_alpha)
    shiny::updateSliderInput(session, "pw_power", value = input$ssg_power %||% 80)
    if (!is.null(input$ssg_loss)) shiny::updateSliderInput(session, "pw_dropout", value = input$ssg_loss)
    shiny::showNotification("Copied the planner's values into the calculator.", type = "message")
  }))

  prefill_power <- function() {
    h <- rv$result$power_hint
    if (is.null(h)) return()
    vals <- switch(h$design,
      two_means = list(id = "two_means", diff = signif(abs(h$mean2 - h$mean1), 4), sd = signif(h$sd, 4), m = 1),
      paired = list(id = "paired", diff = signif(abs(h$diff), 4), sd_d = signif(h$sd, 4)),
      anova = list(id = "anova", means = paste(signif(h$means, 4), collapse = ", "), sd = signif(h$sd, 4)),
      two_props = list(id = "two_props", p1 = round(h$p1, 3), p0 = round(h$p2, 3), m = 1),
      mcnemar = list(id = "mcnemar", p0 = round(h$p0, 3), p1 = round(h$p1, 3)),
      one_prop = list(id = "one_prop", p = round(h$p, 3)),
      snsp = list(id = "snsp", sn = round(h$sn, 3), sp = round(h$sp, 3), prev = round(h$prev, 3)),
      icc_est = list(id = "icc_est", icc = round(h$icc, 2), raters = h$raters),
      kappa_est = list(id = "kappa_est", k = round(h$k, 2), p = round(h$p, 3)),
      alpha_est = list(id = "alpha_est", a = round(h$a, 2), items = h$items),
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
    kpi_card <- function(title, value, tone = "neutral") {
      shiny::div(class = paste("pw-kpi-card", tone),
        shiny::div(class = "pw-kpi-label", title),
        shiny::div(class = "pw-kpi-val", value))
    }
    boxes <- if (!is.null(r$power)) list(kpi_card("Achieved power", sprintf("%.0f%%", 100 * r$power),
                                                   if (r$power >= 0.8) "ok" else "warn"))
    else if (r$id == "animal") list(
      kpi_card("Per group", sprintf("%d\u2013%d", r$extra$nmin, r$extra$nmax), "primary"),
      kpi_card("Total animals / units", sprintf("%d\u2013%d", r$extra$Nmin, r$extra$Nmax), "teal"))
    else c(
      lapply(names(r$groups), function(nm) kpi_card(nm, fmt_int(r$groups[[nm]]), "primary")),
      if (length(r$groups) > 1 || is.numeric(r$extra$per_group)) list(kpi_card("Total required", fmt_int(r$total), "teal")),
      if ((r$p$dropout %||% 0) > 0) list(kpi_card(sprintf("Total (+%s%% dropout)", r$p$dropout), fmt_int(r$total_drop), "neutral")),
      if (!is.null(r$extra$events) && r$id %in% c("survival", "cox", "logistic"))
        list(kpi_card(if (r$id == "logistic") "Smaller outcome group" else "Events needed",
                      fmt_int(r$extra$events), "info")))
    src <- c("arifin_ssc", d$refs)
    shiny::tagList(
      shiny::div(class = "pw-kpi-grid", Filter(Negate(is.null), boxes)),
      bslib::card(bslib::card_body(shiny::p(class = "pw-power-sentence", r$sentence),
        shiny::div(class = "d-flex flex-wrap gap-2 mt-1",
          shiny::tags$button(class = "btn btn-sm btn-outline-secondary", onclick = "pwCopy('pw-power-text')",
                             shiny::icon("copy"), " Copy for protocol / ethics application"),
          shiny::actionButton("ss_save_plan", "Lock as study plan", class = "btn-sm btn-outline-primary", icon = shiny::icon("clipboard-check")),
          if (length(ss_planned_tests(r$id)))
            shiny::actionButton("ss_start_table", "Start table for this plan", class = "btn-sm btn-primary", icon = shiny::icon("arrow-right"))),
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
  shiny::observeEvent(input$ss_save_plan, {
    r <- power_res(); shiny::req(is.null(r$error))
    rv$study_plan <- make_study_plan(r)
    shiny::showNotification(sprintf("Study plan locked: %s (target N = %s). Analyze will compare incoming data against this plan.",
                                    rv$study_plan$design_label, rv$study_plan$planned_total), duration = 5)
  })
  shiny::observeEvent(input$ss_start_table, {
    r <- power_res(); shiny::req(is.null(r$error))
    plan <- make_study_plan(r)
    rv$study_plan <- plan
    if (!is.null(plan$primary_test)) jump_to_test(plan$primary_test, with_example = FALSE)
  })

  output$power_curve_ui <- shiny::renderUI({
    r <- power_res()
    if (!is.null(r$error) || is.null(r$curve)) return(NULL)
    bslib::card(bslib::card_header("How power changes with sample size"),
                module_style_ui("pwcs_"),
                shiny::div(class = "pw-power-curve-wrap", preview_output("power_curve")),
                export_ui("pwc", 6.8, 3.8, pin_id = "pwc_pin"))
  })
  power_plot_raw <- shiny::reactive({
    r <- power_res(); shiny::req(is.null(r$error), r$curve)
    d <- r$curve[is.finite(r$curve$n), ]
    nn <- if (!is.null(r$power)) r$p$n else r$groups[[1]]
    lab <- names(r$groups)[1]
    ggplot2::ggplot(d, ggplot2::aes(n, power)) +
      ggplot2::geom_hline(yintercept = 0.8, linetype = 2, colour = "grey50") +
      ggplot2::geom_line(linewidth = 1, colour = "#254EDB") +
      ggplot2::geom_vline(xintercept = nn, colour = "#D55E00") +
      ggplot2::annotate("label", x = nn, y = 0.1, label = paste("n =", nn), colour = "#D55E00") +
      ggplot2::scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
      ggplot2::coord_cartesian(xlim = c(0, max(nn * 2, stats::quantile(d$n, 0.9, na.rm = TRUE)))) +
      ggplot2::labs(x = paste("Sample size:", tolower(lab)), y = "Power") + ggplot2::theme_classic(base_size = 13)
  })
  power_style <- module_style_server(input, output, "pwcs_", shiny::reactive(character()))
  power_plot_obj <- shiny::reactive(restyle_plot(power_plot_raw(), power_style()))   # "Adjust the graph" (R/restyle.R)
  output$power_curve <- preview_image(power_plot_obj, input, session, "pwc")
  output$pwc_dl <- export_handler(input, "pwc", power_plot_obj, "plotwise_power_curve")
  shiny::observeEvent(input$pwc_pin, pin_panel("Power curve", power_plot_obj(), list(source = "power")))

  # ---- experimental design: declaration, analysis level, override -------------------------
  dz <- design_server(input, output, session, rv, list(load_table = load_table, remember = remember, rerun_last = rerun_last))
  study_server(input, output, session, rv, list(remember = remember, pin_plot = pin_panel, load_table = load_table))   # describe your study (R/app_study.R)

  # ---- data assistant (mixed column types, reshaping, recommendation) -----------------------
  assistant <- assistant_server(input, output, session, rv, list(load_table = load_table,
    replace_data = function(d, log) {                       # cleaned data back into the current table (undoable)
      remember("clean data"); rv$tbl$data <- d
      rv$tbl$prep_log <- rbind(rv$tbl$prep_log, log); rv$result <- NULL; refresh_grid() }))

  # ---- specialised modules (qPCR, batch correction, enzyme kinetics & protein assays) ------
  modules_server(input, output, session, list(load_table = load_table, main_table = function() shiny::isolate(rv$tbl), pin_plot = pin_panel, came_from = set_came_from, apply_spec = apply_spec_to_inputs))
  learn_server(input, output, session, list(load_example = function(id) load_example(id)))
  learn_graphs_server(input, output, session)
  shiny::observeEvent(input$g_about, {
    shiny::req(rv$tbl); cc <- graph_concept(input$g_graph_type %||% "", rv$tbl$type)
    shiny::showModal(shiny::modalDialog(title = shiny::span(shiny::icon("circle-info"), " About this graph"), easyClose = TRUE, size = "l",
      if (is.null(cc)) shiny::p(class = "text-muted", "No explanation is available for this graph yet.") else graph_concept_card(cc$key, with_buttons = FALSE),
      footer = shiny::tagList(
        if (!is.null(cc)) shiny::tags$button(type = "button", class = "btn btn-sm btn-outline-primary",
          onclick = sprintf("Shiny.setInputValue('lg_pick', '%s', {priority: 'event'}); Shiny.setInputValue('lg_go_guide', Date.now(), {priority: 'event'})", cc$key),
          `data-bs-dismiss` = "modal", shiny::icon("graduation-cap"), " Open in Learn"),
        if (!is.null(cc) && length(cc$idea)) lapply(cc$idea, function(i) shiny::tags$button(type = "button", class = "btn btn-sm btn-outline-secondary",
          onclick = sprintf("Shiny.setInputValue('lg_idea', '%s', {priority: 'event'})", i), shiny::icon("lightbulb"), " ", GRAPH_IDEAS[[i]]$title)),
        shiny::modalButton("Close"))))
  })
  biochem_server(input, output, session, list(load_table = load_table, main_table = function() shiny::isolate(rv$tbl), pin_plot = pin_panel, apply_spec = apply_spec_to_inputs, came_from = set_came_from))
  drosophila_server(input, output, session, list(load_table = load_table, main_table = function() shiny::isolate(rv$tbl), pin_plot = pin_panel, apply_spec = apply_spec_to_inputs, came_from = set_came_from, pending_dam = pending_dam))
  advanced_server(input, output, session, list(main_table = function() shiny::isolate(rv$tbl), pin_plot = pin_panel, load_table = load_table, apply_spec = apply_spec_to_inputs, came_from = set_came_from))
  animal_server(input, output, session, list(main_table = function() shiny::isolate(rv$tbl), pin_plot = pin_panel, load_table = load_table, apply_spec = apply_spec_to_inputs, came_from = set_came_from))
}

# small helpers for rendering tables/checks -------------------------------------------

# The graph-style settings of style_panels(prefix) read back into a graph spec: colours (and
# per-group colours prefix + "col_i", patterns prefix + "pat_i"), points & lines, axes & titles,
# text, legend and significance. Shared by the Graph page ("g_") and module graphs.
style_spec_from <- function(input, prefix, n_colours = 0, n_patterns = 0) {
  i <- function(x) input[[paste0(prefix, x)]]
  blank <- function(x) if (is.null(x) || !nzchar(trimws(x))) NULL else x
  s <- list(
    palette = i("palette"), colors = vapply(seq_len(n_colours), function(k) i(paste0("col_", k)) %||% NA_character_, ""),
    fill_style = i("fill_style"), bar_alpha = i("bar_alpha"), outline_mode = i("outline_mode"), outline_col = i("outline_col"),
    patterns = if (identical(i("fill_style"), "pattern")) vapply(seq_len(n_patterns), function(k) i(paste0("pat_", k)) %||% NA_character_, "") else character(),
    pattern_spacing = i("pattern_spacing"), pattern_lwd = i("pattern_lwd"),
    point_size = i("point_size"), point_alpha = i("point_alpha"), point_stroke = i("point_stroke"),
    point_shape = if (!is.null(i("point_shape"))) as.integer(i("point_shape")),
    jitter = i("jitter"), bar_width = i("bar_width"), line_width = i("line_width"), err_width = i("err_width"),
    title = i("title") %||% "", subtitle = i("subtitle") %||% "", title_align = i("title_align"),
    x_title = blank(i("x_title")), y_title = blank(i("y_title")),
    y_min = i("y_min") %||% NA, y_max = i("y_max") %||% NA,
    x_min = i("x_min") %||% NA, x_max = i("x_max") %||% NA, x_angle = i("x_angle"),
    gap_title_x = i("gap_title_x"), gap_title_y = i("gap_title_y"), gap_ticks = i("gap_ticks"),
    theme = i("theme"), base_size = i("base_size"), font_family = i("font_family"), bold_titles = i("bold_titles"),
    grid = i("grid"), panel_border = i("panel_border"),
    frame_lwd = { fw <- suppressWarnings(as.numeric(i("frame_lwd") %||% 0)); if (length(fw) == 1L && is.finite(fw) && fw > 0) fw else NA_real_ },
    minor_ticks = i("minor_ticks"),
    panel_bg = i("panel_bg"), aspect = i("aspect"),
    axis_title_scale = if (!is.null(i("axis_title_scale"))) i("axis_title_scale") / 100, axis_text_scale = if (!is.null(i("axis_text_scale"))) i("axis_text_scale") / 100,
    bold_axis_text = i("bold_axis_text"), show_caption = i("show_caption"), caption_align = i("caption_align"),
    legend_pos = i("legend_pos"), legend_x = i("legend_x"), legend_y = i("legend_y"), legend_frame = i("legend_frame"),
    legend_layout = i("legend_layout"), legend_align = i("legend_align"), legend_box = i("legend_box"),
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
  esc <- function(x) pw_html_escape(as.character(x))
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
      shiny::div(shiny::strong(ch$check[i]), shiny::span(class = "small text-muted", paste0(" \u2014 ", ch$result[i])),
                 shiny::div(class = "small", ch$detail[i])))))
}
