# Learn page: interactive lessons (UI + server). Content and demos live in R/learn.R.

learn_control_ui <- function(id, c) {
  iid <- sprintf("learn_%s_%s", id, c$id)
  if (c$kind == "slider") shiny::sliderInput(iid, c$label, min = c$min, max = c$max, value = c$value, step = c$step, ticks = FALSE)
  else shiny::selectInput(iid, c$label, choices = c$choices, selected = c$selected)
}

learn_lesson_ui <- function(id, i) {
  L <- LESSONS[[id]]; ids <- names(LESSONS)
  bslib::nav_panel(sprintf("%d. %s", i, L$title), value = id, icon = shiny::icon(L$icon),
    shiny::div(class = "pw-lesson",
      shiny::h4(class = "mb-2", L$title),
      shiny::div(class = "pw-lesson-idea", shiny::icon("lightbulb"), " ", L$idea),
      lapply(L$body, shiny::p),
      bslib::card(class = "pw-lesson-demo",
        bslib::card_header(shiny::icon("flask"), " Try it yourself"),
        shiny::p(class = "small text-muted mb-2", L$demo_note),
        bslib::layout_columns(col_widths = c(4, 8),
          shiny::div(lapply(L$controls, function(c) learn_control_ui(id, c)),
            shiny::actionButton(sprintf("learn_%s_new", id), "New random sample", icon = shiny::icon("dice"), class = "btn-sm btn-outline-secondary")),
          shiny::div(shiny::plotOutput(sprintf("learn_plot_%s", id), height = "320px"),
            shiny::uiOutput(sprintf("learn_text_%s", id))))),
      bslib::layout_columns(col_widths = c(6, 6),
        shiny::div(class = "pw-lesson-mistake", shiny::strong(shiny::icon("triangle-exclamation"), " Common mistake"), shiny::p(class = "mb-0", L$mistake)),
        shiny::div(class = "pw-lesson-plotwise", shiny::strong(shiny::icon("circle-check"), " How Plotwise helps"), shiny::p(class = "mb-0", L$plotwise))),
      bslib::card(class = "pw-lesson-quiz",
        bslib::card_header(shiny::icon("circle-question"), " Check yourself"),
        shiny::radioButtons(sprintf("learn_q_%s", id), L$quiz$q, choices = L$quiz$options, selected = character(0), width = "100%"),
        shiny::uiOutput(sprintf("learn_fb_%s", id))),
      shiny::div(class = "d-flex flex-wrap gap-2 align-items-center mt-2",
        shiny::actionButton(sprintf("learn_try_%s", id), L$try$label, icon = shiny::icon(if (identical(L$try$action, "power")) "calculator" else "table"), class = "btn-sm btn-primary"),
        if (i < length(ids)) shiny::actionButton(sprintf("learn_next_%s", id), sprintf("Next: %s", LESSONS[[ids[i + 1]]]$title), icon = shiny::icon("arrow-right"), class = "btn-sm btn-outline-primary ms-auto")),
      shiny::div(class = "pw-src mt-3", shiny::strong("Sources: "), paste(cite(L$refs), collapse = " \u2022 "))))
}

ui_learn_lessons <- function() {
  ids <- names(LESSONS)
  shiny::tagList(
    shiny::p(class = "text-muted", "Nine short lessons on the ideas that matter most when analysing experiments. Each has a simulation to play with, a common mistake to avoid and a question to check yourself. Start at the top or pick any lesson."),
    shiny::uiOutput("learn_progress"),
    do.call(bslib::navset_pill_list, c(list(id = "learn_lesson", widths = c(3, 9), well = FALSE),
                                       lapply(seq_along(ids), function(i) learn_lesson_ui(ids[i], i)))))
}

learn_server <- function(input, output, session, ctx) {
  ids <- names(LESSONS)
  done <- shiny::reactiveVal(character())
  for (id in ids) local({
    lid <- id; L <- LESSONS[[lid]]
    seed <- shiny::reactive(1L + (input[[sprintf("learn_%s_new", lid)]] %||% 0L))
    demo <- shiny::reactive({
      p <- stats::setNames(lapply(L$controls, function(c) input[[sprintf("learn_%s_%s", lid, c$id)]] %||% learn_defaults(lid)[[c$id]]),
                           vapply(L$controls, `[[`, "", "id"))
      tryCatch(learn_demo(lid, p, seed()), error = function(e) list(plot = NULL, text = conditionMessage(e)))
    })
    output[[sprintf("learn_plot_%s", lid)]] <- shiny::renderPlot({ d <- demo(); shiny::req(d$plot); d$plot }, res = 96)
    output[[sprintf("learn_text_%s", lid)]] <- shiny::renderUI(shiny::div(class = "pw-lesson-result", lapply(demo()$text, shiny::p)))
    shiny::observeEvent(input[[sprintf("learn_q_%s", lid)]], {
      if (identical(input[[sprintf("learn_q_%s", lid)]], L$quiz$correct) && !lid %in% shiny::isolate(done())) done(c(shiny::isolate(done()), lid))
    })
    output[[sprintf("learn_fb_%s", lid)]] <- shiny::renderUI({
      a <- input[[sprintf("learn_q_%s", lid)]]; shiny::req(a)
      ok <- identical(a, L$quiz$correct)
      shiny::div(class = paste("alert py-2 px-3 small mb-0", if (ok) "alert-success" else "alert-warning"),
        shiny::strong(if (ok) "Correct. " else "Not quite. "), L$quiz$explain)
    })
    shiny::observeEvent(input[[sprintf("learn_try_%s", lid)]], {
      if (identical(L$try$action, "power")) bslib::nav_select("nav", "power") else ctx$load_example(L$try$example)
    })
    shiny::observeEvent(input[[sprintf("learn_next_%s", lid)]], {
      k <- match(lid, ids); if (k < length(ids)) bslib::nav_select("learn_lesson", ids[k + 1])
    })
  })
  output$learn_progress <- shiny::renderUI({
    n <- length(done())
    shiny::div(class = "pw-learn-progress mb-2",
      shiny::div(class = "progress", style = "height: 8px;",
        shiny::div(class = "progress-bar bg-success", role = "progressbar", style = sprintf("width: %.0f%%", 100 * n / length(ids)))),
      shiny::span(class = "small text-muted", sprintf("%d of %d check-yourself questions answered correctly", n, length(ids))))
  })
}

# Learn: graphs explained (UI + server). Content and demos live in R/learn_graphs.R. ----------

graph_idea_control_ui <- function(id, c) {
  iid <- sprintf("gi_%s_%s", id, c$id)
  if (c$kind == "slider") shiny::sliderInput(iid, c$label, min = c$min, max = c$max, value = c$value, step = c$step, ticks = FALSE)
  else shiny::selectInput(iid, c$label, choices = c$choices, selected = c$selected)
}

graph_idea_ui <- function(id, i) {
  G <- GRAPH_IDEAS[[id]]
  bslib::nav_panel(sprintf("%d. %s", i, G$title), value = id, icon = shiny::icon(G$icon),
    shiny::div(class = "pw-lesson",
      shiny::h4(class = "mb-2", G$title),
      shiny::div(class = "pw-lesson-idea", shiny::icon("lightbulb"), " ", G$idea),
      lapply(G$body, shiny::p),
      bslib::card(class = "pw-idea-demo",
        bslib::card_header(shiny::icon("flask"), " See it"),
        bslib::layout_columns(col_widths = c(4, 8),
          shiny::div(lapply(G$controls, function(c) graph_idea_control_ui(id, c)),
            shiny::actionButton(sprintf("gi_%s_new", id), "New random sample", icon = shiny::icon("dice"), class = "btn-sm btn-outline-secondary")),
          shiny::div(shiny::plotOutput(sprintf("gi_plot_%s", id), height = "320px"), shiny::uiOutput(sprintf("gi_text_%s", id))))),
      bslib::layout_columns(col_widths = c(6, 6),
        shiny::div(class = "pw-lesson-plotwise", shiny::strong(shiny::icon("circle-check"), " Do"), shiny::tags$ul(class = "mb-0", lapply(G$dos, shiny::tags$li))),
        shiny::div(class = "pw-lesson-mistake", shiny::strong(shiny::icon("triangle-exclamation"), " Avoid"), shiny::tags$ul(class = "mb-0", lapply(G$donts, shiny::tags$li)))),
      shiny::div(class = "d-flex flex-wrap gap-2 align-items-center mt-2",
        shiny::span(class = "small text-muted", "Graphs where this matters:"),
        lapply(G$graphs, function(k) { cc <- GRAPH_CONCEPTS[[k]]; it <- plot_gallery_start_lookup()[[k]]
          shiny::tags$button(type = "button", class = "btn btn-sm btn-outline-primary",
            onclick = sprintf("Shiny.setInputValue('lg_pick', '%s', {priority: 'event'}); Shiny.setInputValue('lg_go_guide', Date.now(), {priority: 'event'})", k),
            it$label %||% k) })),
      shiny::div(class = "pw-src mt-3", shiny::strong("Sources: "), paste(cite(G$refs), collapse = " \u2022 "))))
}

# Concept card body for one graph (used on the Learn page and in the Graph page's "About this graph")
graph_concept_card <- function(key, with_buttons = TRUE) {
  cc <- GRAPH_CONCEPTS[[key]]; it <- plot_gallery_start_lookup()[[key]]
  if (is.null(cc)) return(shiny::p(class = "text-muted", "No explanation is available for this graph yet."))
  sec <- function(icon, title, txt, cls = "") shiny::div(class = paste("pw-gc-sec", cls), shiny::div(class = "pw-gc-h", shiny::icon(icon), " ", title), shiny::p(class = "mb-0", txt))
  shiny::div(class = "pw-gc",
    shiny::div(class = "d-flex align-items-start gap-3 mb-2",
      if (!is.null(it$svg)) shiny::div(class = "pw-gc-icon", shiny::HTML(it$svg)),
      shiny::div(shiny::h4(class = "mb-1", it$label %||% key),
        shiny::span(class = "badge text-bg-light", sprintf("%s table", it$type_label %||% "")),
        if (nzchar(cc$analysis)) shiny::span(class = "small text-muted ms-2", shiny::icon("calculator"), " ", cc$analysis))),
    # on the Learn page the worked example is drawn beside the explanation (output lg_example)
    shiny::div(class = if (with_buttons) "pw-gc-body" else NULL,
      shiny::div(
        sec("eye", "What it shows", cc$shows),
        sec("book-open-reader", "How to read it", cc$read),
        sec("circle-check", "Use it when", cc$use, "ok"),
        sec("triangle-exclamation", "Watch out for", cc$watch, "warn")),
      if (with_buttons) shiny::div(class = "pw-gc-example",
        shiny::plotOutput("lg_example", height = "380px"),
        shiny::p(class = "pw-gc-example-note", "Example data: ", EXAMPLES[[it$example %||% ""]]$label %||% "built-in example"))),
    if (with_buttons) shiny::div(class = "d-flex flex-wrap gap-2 mt-2",
      shiny::tags$button(type = "button", class = "btn btn-sm btn-primary",
        onclick = sprintf("Shiny.setInputValue('start_pick_plot', {key: '%s', example: true, from: 'learn'}, {priority: 'event'})", key),
        shiny::icon("pen-ruler"), " Edit this graph"),
      lapply(cc$idea, function(i) shiny::tags$button(type = "button", class = "btn btn-sm btn-outline-secondary",
        onclick = sprintf("Shiny.setInputValue('lg_idea', '%s', {priority: 'event'})", i),
        shiny::icon("lightbulb"), " ", GRAPH_IDEAS[[i]]$title))),
    if (length(cc$refs)) shiny::div(class = "pw-src mt-2", shiny::strong("Sources: "), paste(cite(cc$refs), collapse = " \u2022 ")))
}

ui_learn_graphs <- function() {
  idx <- graph_concept_index(); ids <- names(GRAPH_IDEAS)
  first <- idx[[1]][[1]]$key
  shiny::tagList(
    shiny::p(class = "text-muted", sprintf("What each of Plotwise's %d graphs shows, how to read it and when to use it, plus ten ideas behind good graphs, each with a small simulation.",
                                          sum(lengths(idx)))),
    bslib::navset_underline(id = "lg_tabs",
      bslib::nav_panel("Graph guide", value = "guide", icon = shiny::icon("chart-simple"),
        shiny::div(class = "pw-lg pt-3",
          shiny::div(class = "pw-lg-list",
            shiny::tags$input(type = "search", class = "form-control form-control-sm mb-2", id = "lg_search", placeholder = "Search graphs (e.g. survival, heatmap, paired)",
                              oninput = "pwLgFilter(this.value)"),
            lapply(names(idx), function(g) shiny::div(class = "pw-lg-group",
              shiny::div(class = "pw-lg-gh", g),
              lapply(idx[[g]], function(it) shiny::tags$button(type = "button", class = paste("pw-lg-item", if (identical(it$key, first)) "active"),
                `data-key` = it$key, `data-kw` = it$keywords,
                onclick = sprintf("pwLgPick('%s')", it$key),
                shiny::span(class = "pw-lg-mini", shiny::HTML(it$svg)), shiny::span(it$label)))))),
          shiny::div(class = "pw-lg-card", shiny::uiOutput("lg_card")))),
      bslib::nav_panel("Ideas behind good graphs", value = "ideas", icon = shiny::icon("lightbulb"),
        shiny::div(class = "pt-3",
          do.call(bslib::navset_pill_list, c(list(id = "lg_idea_nav", widths = c(3, 9), well = FALSE),
                                             lapply(seq_along(ids), function(i) graph_idea_ui(ids[i], i))))))))
}

learn_graphs_server <- function(input, output, session) {
  pick <- shiny::reactive({ k <- input$lg_pick %||% ""; if (k %in% names(GRAPH_CONCEPTS)) k else names(GRAPH_CONCEPTS)[1] })
  output$lg_card <- shiny::renderUI(graph_concept_card(pick()))
  # the selected card's example graph; drawn only for the card that is open, and kept per graph
  output$lg_example <- shiny::bindCache(shiny::renderPlot({
    p <- learn_graph_example(pick())
    shiny::validate(shiny::need(!is.null(p), "This example could not be drawn here. Use Edit this graph to open it."))
    p
  }, res = 80), pick())   # a little below screen resolution so the example's text fits the card
  shiny::observeEvent(input$lg_go_guide, {
    bslib::nav_select("nav", "learn"); bslib::nav_select("learn_tabs", "graphs"); bslib::nav_select("lg_tabs", "guide")
    session$sendCustomMessage("pwLgActive", pick())
  })
  shiny::observeEvent(input$lg_idea, {
    shiny::removeModal()
    bslib::nav_select("nav", "learn"); bslib::nav_select("learn_tabs", "graphs"); bslib::nav_select("lg_tabs", "ideas"); bslib::nav_select("lg_idea_nav", input$lg_idea)
  })
  for (id in names(GRAPH_IDEAS)) local({
    gid <- id; G <- GRAPH_IDEAS[[gid]]
    seed <- shiny::reactive(1L + (input[[sprintf("gi_%s_new", gid)]] %||% 0L))
    demo <- shiny::reactive({
      p <- stats::setNames(lapply(G$controls, function(c) input[[sprintf("gi_%s_%s", gid, c$id)]] %||% graph_idea_defaults(gid)[[c$id]]), vapply(G$controls, `[[`, "", "id"))
      tryCatch(graph_idea_demo(gid, p, seed()), error = function(e) list(plot = NULL, text = conditionMessage(e)))
    })
    output[[sprintf("gi_plot_%s", gid)]] <- shiny::renderPlot({ d <- demo(); shiny::req(d$plot); d$plot }, res = 96)
    output[[sprintf("gi_text_%s", gid)]] <- shiny::renderUI(shiny::div(class = "pw-lesson-result", lapply(demo()$text, shiny::p)))
  })
}
