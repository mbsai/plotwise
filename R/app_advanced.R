# Advanced analyses module (UI + server). The page is generic: role pickers and options are drawn
# from ADV_METHODS (R/adv_core.R), so every registered method gets the same data, results,
# graph, export, methods and references layout. adv_module_ui() / adv_module_server() build one
# page for a set of method families; the Advanced analyses page (prefix "adv") and the Animal
# models page (prefix "anm") are two instances.

adv_module_ui <- function(prefix = "adv", value = "advanced", title = "Advanced analyses", icon = "diagram-project",
                          subtitle = "", families = NULL, intro = NULL) {
  bslib::nav_panel(title, value = value, icon = shiny::icon(icon), adv_workspace_ui(prefix, title, subtitle, families, intro))
}

# The analysis workspace: sidebar (analysis picker, data, columns, options, Run) and results.
# picker = "select": a header bar and a grouped drop-down (Advanced analyses).
# picker = "list": the Model organisms layout, matching the Drosophila workspace: the sidebar holds
# the title, "Back to Model organisms", the organism switcher and the list of assays; results show
# the data and tables on the left and the graph and methods on the right.
adv_workspace_ui <- function(prefix, title, subtitle = "", families = NULL, intro = NULL, picker = c("select", "list"),
                             back = shiny::actionButton(paste0(prefix, "_back"), "Back to Start", icon = shiny::icon("arrow-left"), class = "btn-sm btn-outline-secondary"),
                             head_extra = NULL) {
  picker <- match.arg(picker); ns <- function(x) paste0(prefix, "_", x)
  ws_ids <- names(Filter(function(m) !is.null(m$workspace), ADV_METHODS))
  body <- shiny::tagList(
    shiny::uiOutput(ns("help")),
    shiny::conditionalPanel(sprintf("[%s].indexOf(input.%s) < 0", paste(sprintf("'%s'", ws_ids), collapse = ","), ns("method")),
      shiny::div(class = "d-flex flex-wrap gap-2 mb-2",
        shiny::actionButton(ns("example"), "Load example", icon = shiny::icon("flask"), class = "btn-sm btn-outline-primary"),
        shiny::actionButton(ns("from_table"), "Use my current table", icon = shiny::icon("table"), class = "btn-sm btn-outline-secondary")),
      shiny::fileInput(ns("file"), NULL, accept = c(".csv", ".xlsx", ".xls", ".txt"), placeholder = "or import CSV / Excel", width = "100%"),
      shiny::uiOutput(ns("roles")),
      shiny::uiOutput(ns("opts")),
      shiny::actionButton(ns("run"), "Run analysis", icon = shiny::icon("play"), class = "btn-primary w-100 mt-2")))
  if (picker == "list") return(shiny::div(class = "pw-org-ws",
    bslib::layout_sidebar(fillable = FALSE,
      sidebar = bslib::sidebar(width = 310, open = "always", title = shiny::div(class = "sidebar-title", shiny::textOutput(ns("ws_title"), inline = TRUE)),
        shiny::tags$button(type = "button", class = "btn btn-sm btn-link pw-mod-back",
                           onclick = sprintf("Shiny.setInputValue('%s', Date.now(), {priority: 'event'})", ns("home")),
                           shiny::icon("arrow-left"), " Back to Model organisms"),
        shiny::uiOutput(ns("org_switch")),
        shiny::uiOutput(ns("method_list")),
        body),
      shiny::uiOutput(ns("results")))))
  shiny::div(class = "pw-sub-shell",
    shiny::div(class = "pw-sub-head", back, shiny::h3(class = "pw-sub-title", title), shiny::span(class = "text-muted small", subtitle), head_extra),
    intro,
    bslib::layout_sidebar(fillable = FALSE,
      sidebar = bslib::sidebar(width = 380, open = "always",
        shiny::selectInput(ns("method"), "Analysis", choices = adv_choices(families), width = "100%"),
        body),
      shiny::uiOutput(ns("data_card")),
      shiny::uiOutput(ns("results"))))
}

# Families shown on the Advanced analyses page (everything except the animal-model families)
ADV_PAGE_FAMILIES <- function() setdiff(names(ADV_FAMILIES), ANIMAL_FAMILIES)

# Pills to switch organism (Model organisms workspaces and the Drosophila page)
org_switch_ui <- function(orgs = ANIMAL_ORGS, active = NULL, input_id = "anm_org", class = "ms-auto")
  shiny::div(class = paste("pw-org-switch", class), role = "group", `aria-label` = "Organism",
    lapply(names(orgs), function(k) shiny::tags$button(type = "button", class = paste("pw-org-pill", if (identical(k, active)) "active"),
      onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'})", input_id, k), orgs[[k]]$icon(), " ", orgs[[k]]$label)))

# Model organisms: a start view with one card per organism, then that organism's workspace
ui_animal <- function() {
  org_card <- function(key, o) shiny::tags$button(type = "button", class = paste("pw-lane-card", paste0("pw-lane-", o$accent)), `data-org` = key,
    onclick = sprintf("Shiny.setInputValue('anm_org', '%s', {priority: 'event'})", key),
    shiny::span(class = "pw-lane-icon pw-org-icon", o$icon()),
    shiny::div(class = "pw-lane-title", o$label),
    shiny::div(class = "pw-lane-desc", o$desc),
    shiny::span(class = "pw-lane-cta", o$cta, " ", shiny::icon("arrow-right")))
  bslib::nav_panel("Model organisms", value = "animal", icon = shiny::icon("otter"),
    bslib::navset_hidden(id = "anm_view", selected = "home",
      bslib::nav_panel_hidden("home",
        shiny::div(class = "pw-start-shell",
          shiny::actionButton("anm_back_home", "Back to Start", icon = shiny::icon("arrow-left"), class = "btn-sm btn-outline-secondary mb-2"),
          shiny::div(class = "pw-hero",
            shiny::h2("Which organism are you working with?"),
            shiny::p("Each organism has its own workspace with the assays used for it, worked examples, graphs, statistics, methods text and references.")),
          shiny::div(class = "pw-start-lanes", lapply(names(ANIMAL_ORGS), function(k) org_card(k, ANIMAL_ORGS[[k]]))),
          shiny::div(class = "alert alert-light small mt-3", shiny::icon("paw"),
            " In every workspace the analysis uses one value per experimental unit: repeated or technical measurements are averaged within the animal first, and when a treatment was given to a whole cage, litter, dish, clutch or vial, that group is the unit. ",
            "Plan the sample size first with the guided planner (Modules > Sample size & power).",
            shiny::tags$a(href = "#", class = "ms-1", onclick = "Shiny.setInputValue('anm_to_planner', Date.now(), {priority: 'event'}); return false;", "Open the planner")))),
      bslib::nav_panel_hidden("work",
        adv_workspace_ui("anm", "", families = ANIMAL_FAMILIES, picker = "list"))))
}

ui_advanced <- function() adv_module_ui("adv", "advanced", "Advanced analyses", "diagram-project",
  "Prediction models, advanced survival, longitudinal and missing data, omics classifiers, meta-analysis and more", ADV_PAGE_FAMILIES())

# Columns that can fill a role of the given type
adv_cols_for <- function(d, type) {
  if (is.null(d)) return(character())
  nm <- names(d); numlike <- vapply(d, function(v) { n <- adv_num(v); k <- !is.na(v) & nzchar(trimws(as.character(v))); !any(k) || mean(!is.na(n[k])) > 0.9 }, TRUE)
  switch(type, num = , multi_num = nm[numlike], nm)
}

# Display formatting for advanced result tables
adv_fmt <- function(df) {
  if (is.null(df) || !nrow(df)) return(df)
  for (nm in names(df)) { v <- df[[nm]]; if (!is.numeric(v)) next
    isp <- grepl("^p( |$|\\()|^FDR|^Overall p|Pr\\(", nm)
    df[[nm]] <- if (isp) ifelse(is.na(v), "", fmt_p(v))
      else if (nm %in% c("n", "df", "Cases", "Controls", "Events", "Minimum n", "Missing") || all(v == round(v), na.rm = TRUE) && all(abs(v) < 1e6, na.rm = TRUE)) ifelse(is.na(v), "", format(v, big.mark = ",", trim = TRUE, scientific = FALSE))
      else vapply(v, function(x) if (is.na(x)) "" else if (!is.finite(x)) as.character(x) else if (abs(x) >= 1e4) format(round(x), big.mark = ",")
                  else sub("\\.$", "", formatC(signif(x, 4), digits = 4, format = "fg", flag = "#")), "")
  }
  df
}

adv_module_server <- function(input, output, session, ctx, prefix = "adv", value = "advanced", start_id = "start_advanced", families = NULL, orgs = NULL) {
  ns <- function(x) paste0(prefix, "_", x)
  fams <- vapply(ADV_METHODS, `[[`, "", "family")
  ids_all <- names(ADV_METHODS)[if (is.null(families)) TRUE else fams %in% families]
  # organisms (Model organisms page): one workspace per organism, chosen on the start view
  ws_orgs <- if (is.null(orgs)) character() else names(orgs)[vapply(orgs, function(o) is.null(o$page), TRUE)]
  org <- shiny::reactiveVal(if (length(ws_orgs)) ws_orgs[1] else NULL)
  ids_cur <- shiny::reactive(if (is.null(orgs)) ids_all else names(ADV_METHODS)[fams %in% orgs[[org()]]$families])
  if (!is.null(orgs)) {
    show_home <- function() { bslib::nav_select("nav", value); bslib::nav_select(ns("view"), "home") }
    shiny::observeEvent(input[[ns("org")]], { o <- input[[ns("org")]]; shiny::req(o %in% names(orgs))
      if (!is.null(orgs[[o]]$page)) { bslib::nav_select("nav", orgs[[o]]$page); return() }
      org(o); bslib::nav_select("nav", value); bslib::nav_select(ns("view"), "work") })
    shiny::observeEvent(input[[ns("home")]], bslib::nav_select(ns("view"), "home"))
    shiny::observeEvent(input[[ns("back_home")]], bslib::nav_select("nav", "start"))
    shiny::observeEvent(input[[ns("to_planner")]], { bslib::nav_select("nav", "power"); bslib::nav_select("ss_mode", "guide") })
    output[[ns("ws_title")]] <- shiny::renderText(orgs[[org()]]$title %||% orgs[[org()]]$label)
    output[[ns("org_switch")]] <- shiny::renderUI(org_switch_ui(orgs, org(), ns("org"), class = "mb-2 pw-org-switch-side"))
    output[[ns("method_list")]] <- shiny::renderUI({
      cur <- method(); ids <- ids_cur()
      shiny::div(class = "pw-mod-nav", role = "tablist", `aria-label` = "Analyses",
        shiny::div(class = "pw-mod-nav-head", if (identical(org(), "arrive")) "Checklist" else "Assays"),
        lapply(ids, function(id) shiny::tags$button(type = "button", class = paste("pw-mod-nav-item", if (identical(id, cur)) "active"),
          onclick = sprintf("Shiny.setInputValue('%s', '%s')", ns("method"), id), shiny::icon(ADV_METHODS[[id]]$icon %||% "flask"), shiny::span(ADV_METHODS[[id]]$label))))
    })
  } else show_home <- function() bslib::nav_select("nav", value)
  av <- shiny::reactiveValues(data = NULL, roles = list(), opts = list(), res = NULL, from = NULL, name = NULL, ver = 0)
  shiny::observeEvent(input[[start_id]], show_home())
  shiny::observeEvent(input[[ns("back")]], bslib::nav_select("nav", "start"))
  shiny::observeEvent(input[[ns("open_ws")]], { ws <- strsplit(ADV_METHODS[[method()]]$workspace, ":", fixed = TRUE)[[1]]
    bslib::nav_select("nav", ws[1]); if (length(ws) > 1 && ws[1] == "drosophila") bslib::nav_select("dr_tabs", ws[2]) })
  shiny::observeEvent(input[[paste0("goto_", value)]], show_home())
  method <- shiny::reactive({ ids <- ids_cur(); m <- input[[ns("method")]] %||% ids[1]; if (m %in% ids) m else ids[1] })
  load_example <- function() {
    m <- ADV_METHODS[[method()]]
    if (is.null(m$example)) { av$data <- NULL; av$roles <- list(); av$opts <- list(); av$from <- "none" }
    else { e <- m$example(); av$data <- e$data; av$roles <- e$roles; av$opts <- e$opts %||% list(); av$from <- "example"; av$name <- "example" }
    av$res <- NULL; av$ver <- av$ver + 1
  }
  shiny::observeEvent(method(), { if (is.null(av$from) || av$from %in% c("example", "none") || !ADV_METHODS[[method()]]$needs_data) load_example()
                                   else { av$roles <- guess_roles(av$data, ADV_METHODS[[method()]]$roles); av$opts <- list(); av$res <- NULL; av$ver <- av$ver + 1 } })
  shiny::observeEvent(input[[ns("example")]], load_example())
  shiny::observeEvent(input[[ns("from_table")]], {
    t <- ctx$main_table(); if (is.null(t)) { shiny::showNotification("There is no table on the Data page yet.", type = "warning"); return() }
    av$data <- as.data.frame(t$data, check.names = FALSE, stringsAsFactors = FALSE); av$roles <- guess_roles(av$data, ADV_METHODS[[method()]]$roles); av$opts <- list(); av$from <- "table"; av$name <- "current table"; av$res <- NULL; av$ver <- av$ver + 1
  })
  shiny::observeEvent(input[[ns("file")]], {
    f <- input[[ns("file")]]; d <- tryCatch(read_any(f$datapath, f$name), error = function(e) { shiny::showNotification(conditionMessage(e), type = "error"); NULL })
    shiny::req(d); av$data <- as.data.frame(d, check.names = FALSE, stringsAsFactors = FALSE); av$roles <- guess_roles(av$data, ADV_METHODS[[method()]]$roles); av$opts <- list(); av$from <- "file"; av$name <- f$name; av$res <- NULL; av$ver <- av$ver + 1
    pw_log("INFO", "advanced_import", rows = nrow(d), cols = ncol(d))
  })

  output[[ns("help")]] <- shiny::renderUI({
    m <- ADV_METHODS[[method()]]; miss <- adv_missing_pkgs(method())
    if (!is.null(m$workspace)) return(shiny::tagList(shiny::p(class = "small text-muted mb-2", m$help),
      shiny::actionButton(ns("open_ws"), "Open the matching workspace", icon = shiny::icon("arrow-right"), class = "btn-primary w-100 mb-2")))
    shiny::tagList(
      if (nzchar(m$help)) shiny::p(class = "small text-muted mb-2", m$help),
      if (length(miss)) shiny::div(class = "alert alert-warning small py-2 mb-2", shiny::icon("box-open"),
        sprintf(" Needs the optional R package%s %s. Install in R with: %s", if (length(miss) > 1) "s" else "", paste(miss, collapse = ", "),
                paste(sprintf(if (any(miss %in% c("limma", "edgeR", "DESeq2", "mixOmics"))) "BiocManager::install(\"%s\")" else "install.packages(\"%s\")", miss), collapse = "; "))))
  })

  output[[ns("roles")]] <- shiny::renderUI({
    av$ver; m <- ADV_METHODS[[method()]]; d <- shiny::isolate(av$data); r0 <- shiny::isolate(av$roles)
    if (!m$needs_data || !length(m$roles)) return(NULL)
    if (is.null(d)) return(shiny::p(class = "small text-muted", "Load the example or import data to choose columns."))
    shiny::div(class = "pw-adv-roles", shiny::h6(class = "mt-2", "Match your columns"),
      if (!identical(av$from, "example")) shiny::p(class = "small text-muted mb-1", "Guessed from your column names; check each one. Add, rename or remove columns by right-clicking the table."),
      lapply(m$roles, function(r) {
        ch <- adv_cols_for(d, r$type); sel <- intersect(r0[[r$id]] %||% character(), names(d))
        lab <- shiny::span(r$label, if (!r$required) shiny::span(class = "text-muted", ""))
        if (r$type %in% c("multi", "multi_num")) shiny::selectizeInput(paste0(ns("r_"), r$id), lab, ch, selected = sel, multiple = TRUE, width = "100%")
        else if (r$type == "cat" && r$id == "group")    # several columns together define the groups (e.g. Genotype and Sex)
          shiny::selectizeInput(paste0(ns("r_"), r$id), shiny::span(r$label, shiny::span(class = "text-muted small", " (one or more columns)")), ch,
                                selected = sel, multiple = TRUE, width = "100%")
        else shiny::selectInput(paste0(ns("r_"), r$id), lab, c("(none)" = "", ch), selected = if (length(sel)) sel[1] else "", width = "100%") }))
  })
  output[[ns("opts")]] <- shiny::renderUI({
    av$ver; m <- ADV_METHODS[[method()]]; o0 <- shiny::isolate(av$opts)
    if (!length(m$options)) return(NULL)
    shiny::div(class = "pw-adv-opts", shiny::h6(class = "mt-2", "Options"),
      lapply(m$options, function(o) { id <- paste0(ns("o_"), o$id); v <- o0[[o$id]] %||% o$value
        switch(o$kind,
          select = shiny::selectInput(id, o$label, o$choices, selected = v, width = "100%"),
          numeric = shiny::numericInput(id, o$label, v, min = if (is.na(o$min)) NA else o$min, max = if (is.na(o$max)) NA else o$max, step = if (is.na(o$step)) NA else o$step, width = "100%"),
          text = shiny::textInput(id, o$label, v, width = "100%"),
          check = shiny::checkboxInput(id, o$label, isTRUE(v), width = "100%")) }))
  })

  result_card <- function(r) bslib::card(bslib::card_header(shiny::icon("square-poll-vertical"), " ", r$title),
    shiny::tags$ul(class = "pw-summary", lapply(r$summary, shiny::tags$li)),
    if (length(r$notes)) shiny::div(class = "pw-checks", lapply(r$notes, function(n) shiny::div(class = "pw-check warn", shiny::icon("circle-exclamation"), shiny::div(class = "small", n)))),
    do.call(bslib::navset_card_underline, c(list(id = ns("tabs")), lapply(names(r$tables), function(nm)
      bslib::nav_panel(nm, shiny::div(class = "table-responsive", shiny::HTML(knitr_table(adv_fmt(r$tables[[nm]])))))))))
  graph_card <- function(r) if (length(r$plots)) bslib::card(bslib::card_header(shiny::icon("chart-line"), " Graph"),
    if (length(r$plots) > 1) shiny::radioButtons(ns("plot_pick"), NULL, names(r$plots), inline = TRUE),
    module_style_ui(paste0(prefix, "st_")),
    preview_output(ns("preview")), export_ui(paste0(prefix, "p"), 7, 4.5, pin_id = ns("pin"), open_id = if (length(r$handoff)) ns("to_graph")))
  methods_card <- function(r) bslib::card(bslib::card_header(shiny::icon("file-lines"), " Methods & references"),
    shiny::div(class = "pw-report small", id = paste0("pw-", prefix, "-methods"), r$methods),
    shiny::div(class = "d-flex flex-wrap gap-1 mt-1",
      shiny::tags$button(class = "btn btn-sm btn-outline-secondary", onclick = sprintf("pwCopy('pw-%s-methods')", prefix), shiny::icon("copy"), " Copy methods"),
      shiny::downloadButton(ns("xlsx"), "Results to Excel", class = "btn-sm btn-outline-secondary")),
    shiny::tags$ol(class = "pw-refs mt-2", lapply(cite(r$refs), shiny::tags$li)))
  data_panel <- function(open = FALSE) {
    if (!ADV_METHODS[[method()]]$needs_data) return(NULL)
    d <- shiny::isolate(av$data); if (is.null(d)) return(NULL)
    bslib::accordion(open = open, class = "mb-3",
      bslib::accordion_panel(sprintf("Data: %s (%s rows \u00d7 %d columns)", av$name %||% "", format(nrow(d), big.mark = ","), ncol(d)), icon = shiny::icon("table"),
        if (!is.null(orgs)) shiny::div(class = "d-flex align-items-center gap-2 mb-2",
          shiny::actionButton(ns("study_go"), "Analyse with your study design", icon = shiny::icon("sitemap"), class = "btn-sm btn-outline-primary"),
          shiny::span(class = "small text-muted", "Opens this table on the Data page with its design filled in, for designs this assay page does not cover.")),
        if (nrow(d) * ncol(d) <= 60000) rhandsontable::rHandsontableOutput(ns("hot"))
        else shiny::p(class = "small text-muted", "Large table: not shown for editing. Edit the file and import it again.")))
  }
  output[[ns("data_card")]] <- shiny::renderUI({ av$ver; data_panel(open = FALSE) })
  shiny::observeEvent(input[[ns("study_go")]], { open <- session$userData$pw_open_study
    if (is.function(open) && is.data.frame(av$data)) open(av$data, ADV_METHODS[[method()]]$label) })
  output[[ns("hot")]] <- rhandsontable::renderRHandsontable({ av$ver; d <- shiny::isolate(av$data); shiny::req(d); mod_grid(d, height = 320) })
  mod_grid_edit(input, output, session, ns("hot"), function() av$data, function(d, info = NULL) {
    x <- collect()
    if (identical(info$op, "rename")) x$roles <- lapply(x$roles, function(v) replace(v, v == info$from, info$to))   # choices follow a renamed column
    r <- lapply(x$roles, function(v) intersect(v, names(d)))       # keep the user's column choices
    av$roles <- Filter(length, r); av$data <- d; av$res <- NULL; av$ver <- av$ver + 1 })
  shiny::observeEvent(input[[ns("hot")]], { d <- tryCatch(rhandsontable::hot_to_r(input[[ns("hot")]]), error = function(e) NULL)
    if (is.data.frame(d) && !identical(dim(d), c(0L, 0L))) av$data <- as.data.frame(d, check.names = FALSE, stringsAsFactors = FALSE) })

  collect <- function() {
    m <- ADV_METHODS[[method()]]
    roles <- stats::setNames(lapply(m$roles, function(r) { v <- input[[paste0(ns("r_"), r$id)]]; if (is.null(v)) character() else v[nzchar(v)] }), vapply(m$roles, `[[`, "", "id"))
    roles <- lapply(roles, function(v) if (length(v) == 1) v else v)
    opts <- stats::setNames(lapply(m$options, function(o) input[[paste0(ns("o_"), o$id)]]), vapply(m$options, `[[`, "", "id"))
    list(roles = Filter(function(v) length(v) > 0, roles), opts = Filter(Negate(is.null), opts))
  }
  do_run <- function(x) {
    m <- ADV_METHODS[[method()]]
    if (m$needs_data && is.null(av$data)) { shiny::showNotification("Load the example or import data first.", type = "warning"); return() }
    if (length(x$roles)) av$roles <- x$roles; if (length(x$opts)) av$opts <- x$opts
    res <- tryCatch(shiny::withProgress(message = "Running the analysis\u2026", run_adv(method(), av$data, x$roles, x$opts)),
                    error = function(e) { pw_log_error(e, "advanced_failed", method = method()); list(.err = conditionMessage(e)) })
    av$res <- res
    pw_log("INFO", "advanced_run", method = method(), ok = is.null(res$.err))
  }
  shiny::observeEvent(input[[ns("run")]], do_run(collect()))
  # organism workspaces open with the worked example already analysed, like the Drosophila workspace
  if (!is.null(orgs)) shiny::observeEvent(list(method(), input[[ns("example")]]), {
    if (identical(av$from, "example") || !ADV_METHODS[[method()]]$needs_data) do_run(list(roles = av$roles, opts = av$opts)) }, ignoreInit = FALSE, priority = -1)

  raw_plot <- shiny::reactive({ r <- av$res; shiny::req(r, is.null(r$.err), length(r$plots))
    k <- input[[ns("plot_pick")]] %||% names(r$plots)[1]; if (!k %in% names(r$plots)) k <- names(r$plots)[1]; r$plots[[k]] })
  # "Adjust the graph": the drawn graph restyled with the panel's settings (R/restyle.R)
  plot_levels <- shiny::reactive(plot_discrete_levels(raw_plot()))
  get_style <- module_style_server(input, output, paste0(prefix, "st_"), plot_levels)
  plot_obj <- shiny::reactive(restyle_plot(raw_plot(), get_style()))
  # "Edit in Graph editor": the values the analysis used (r$handoff, see an_handoff_*() in R/animal.R)
  # open on the Graph page with the graph's titles; the Graph page links back to this assay
  shiny::observeEvent(input[[ns("to_graph")]], {
    h <- av$res$handoff; shiny::req(h, is.function(ctx$load_table))
    st <- h$spec; p <- tryCatch(plot_obj(), error = function(e) NULL)
    if (inherits(p, "ggplot")) for (nm in c("title", "subtitle"))
      if (is.null(st[[nm]]) && is.character(p$labels[[nm]]) && nzchar(p$labels[[nm]] %||% "")) st[[nm]] <- p$labels[[nm]]
    ctx$load_table(h$tbl, popup = FALSE, goal = NULL, graph = st$graph_type)
    if (is.function(ctx$apply_spec)) ctx$apply_spec(st)
    if (is.function(ctx$came_from)) {
      where <- if (!is.null(orgs)) sprintf("%s: %s", orgs[[org()]]$label, ADV_METHODS[[method()]]$label) else ADV_METHODS[[method()]]$label
      ctx$came_from(where, value, if (!is.null(orgs)) stats::setNames(list("work"), ns("view")) else list())
    }
    bslib::nav_select("nav", "graph")
  })
  output[[ns("preview")]] <- preview_image(plot_obj, input, session, paste0(prefix, "p"))
  output[[paste0(prefix, "p_dl")]] <- export_handler(input, paste0(prefix, "p"), plot_obj, sprintf("plotwise_%s", method()))
  shiny::observeEvent(input[[ns("pin")]], ctx$pin_plot(sprintf("%s: %s", av$res$title %||% "Advanced", input[[ns("plot_pick")]] %||% ""), plot_obj(), list(source = "advanced")))

  output[[ns("results")]] <- shiny::renderUI({
    r <- av$res
    if (!is.null(ADV_METHODS[[method()]]$workspace)) { dr <- startsWith(ADV_METHODS[[method()]]$workspace, "drosophila")
      return(bslib::card(class = "pw-placeholder", bslib::card_body(if (dr) shiny::span(class = "fa-2x text-muted", fly_icon()) else shiny::icon("people-arrows", class = "fa-2x text-muted"),
        shiny::p(class = "text-muted mt-2", if (dr) "The Drosophila assays have their own workspace: example data, data entry, graphs, statistics and an Excel export for each assay. Use 'Open the matching workspace' on the left. Its 'Back' link returns here."
          else "Propensity score matching has its own step-by-step workspace: data, overlap, balance, treatment effect and report. Use 'Open the matching workspace' on the left. Its 'Back' link returns here.")))) }
    if (is.null(r)) return(shiny::tagList(if (!is.null(orgs)) { av$ver; data_panel(open = TRUE) }, bslib::card(class = "pw-placeholder", bslib::card_body(shiny::icon("diagram-project", class = "fa-2x text-muted"),
      shiny::p(class = "text-muted mt-2", "Choose the analysis and the columns, then 'Run analysis'. Each analysis shows its checks and cautions, results, a graph, a methods paragraph and its references.")))))
    if (!is.null(r$.err)) return(shiny::tagList(if (!is.null(orgs)) data_panel(open = TRUE), shiny::div(class = "alert alert-warning", shiny::icon("circle-exclamation"), " ", r$.err)))
    if (!is.null(orgs)) return(bslib::layout_columns(col_widths = c(6, 6),
      shiny::div(data_panel(open = TRUE), result_card(r)),
      shiny::div(graph_card(r), methods_card(r))))
    shiny::tagList(result_card(r), graph_card(r), methods_card(r))
  })
  output[[ns("xlsx")]] <- shiny::downloadHandler(filename = function() sprintf("plotwise_%s.xlsx", method()), content = function(file) {
    r <- av$res; shiny::req(r, is.null(r$.err))
    sh <- c(list(Summary = data.frame(Summary = c(r$title, r$summary, "", "Cautions:", r$notes))),
            stats::setNames(r$tables, substr(gsub("[^A-Za-z0-9 ()-]", "", names(r$tables)), 1, 31)),
            list(Methods = data.frame(Methods = r$methods), References = data.frame(Reference = cite(r$refs))))
    if (!is.null(av$data) && nrow(av$data) <= 100000) sh$`Input data` <- av$data
    writexl::write_xlsx(sh, file)
  })
}

advanced_server <- function(input, output, session, ctx) adv_module_server(input, output, session, ctx, "adv", "advanced", "start_advanced", ADV_PAGE_FAMILIES())
animal_server <- function(input, output, session, ctx) adv_module_server(input, output, session, ctx, "anm", "animal", "start_animal", ANIMAL_FAMILIES, orgs = ANIMAL_ORGS)
