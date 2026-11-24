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
      shiny::div(class = "pw-src mt-3", shiny::strong("Sources: "), paste(cite(L$refs), collapse = " • "))))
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
