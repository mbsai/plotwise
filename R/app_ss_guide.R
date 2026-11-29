# Guided sample size planner (UI + server). Engine: R/ss_guide.R; calculators: R/power.R.

SSG_STEPS <- c(system = "1. Your study", unit = "2. What is n?", goal = "3. Your question", effect = "4. Expected effect", error = "5. Error rates", plan = "Your plan")

ssg_nav <- function(step, back = TRUE, next_label = "Next") {
  ids <- names(SSG_STEPS); k <- match(step, ids)
  shiny::div(class = "d-flex gap-2 mt-3 pw-ssg-nav",
    if (back && k > 1) shiny::tags$button(type = "button", class = "btn btn-sm btn-outline-secondary", onclick = sprintf("Shiny.setInputValue('ssg_go', '%s', {priority: 'event'})", ids[k - 1]),
                                          shiny::icon("arrow-left"), " Back"),
    if (k < length(ids)) shiny::tags$button(type = "button", class = "btn btn-sm btn-primary ms-auto", onclick = sprintf("Shiny.setInputValue('ssg_go', '%s', {priority: 'event'})", ids[k + 1]),
                                            next_label, " ", shiny::icon("arrow-right")))
}

ui_ss_guide <- function() {
  sys_icon <- function(i) if (identical(i, "fly")) fly_icon() else if (identical(i, "mouse")) mouse_icon() else shiny::icon(i)   # Font Awesome has no fly or mouse
  sys_names <- lapply(names(SS_SYSTEMS), function(s) shiny::span(sys_icon(SS_SYSTEMS[[s]]$icon), " ", SS_SYSTEMS[[s]]$label))
  shiny::div(class = "pw-ssg",
    shiny::p(class = "text-muted mb-2", "Answer five short questions. Plotwise works out the sample size, explains why, shows what happens if your assumptions are wrong, and writes a justification you can put in a protocol, ethics application or grant."),
    shiny::uiOutput("ssg_steps_bar"),
    bslib::navset_hidden(id = "ssg_step",
      bslib::nav_panel_hidden("system",
        bslib::card(bslib::card_header(shiny::icon("microscope"), " What are you studying?"),
          shiny::radioButtons("ssg_system", NULL, choiceNames = sys_names, choiceValues = names(SS_SYSTEMS), selected = "rodents", width = "100%"),
          shiny::textInput("ssg_outcome", "Main outcome: the one measurement the study is designed around", placeholder = "e.g. tumour volume at day 21, % larvae hatched at 72 hpf", width = "100%"),
          shiny::p(class = "small text-muted mb-0", "Choose one primary outcome. Other outcomes can be measured, but the sample size is planned for this one."),
          ssg_nav("system", back = FALSE))),
      bslib::nav_panel_hidden("unit",
        bslib::card(bslib::card_header(shiny::icon("cubes"), " What counts as one in your experiment?"),
          shiny::uiOutput("ssg_unit_explain"),
          bslib::layout_columns(col_widths = c(6, 6),
            shiny::numericInput("ssg_tech", "Technical replicates per unit (measurements of the same unit)", 1, min = 1, step = 1),
            shiny::uiOutput("ssg_cluster_ui")),
          shiny::tags$details(class = "mt-2", shiny::tags$summary(shiny::strong("Optional: how much do technical replicates help?")),
            shiny::p(class = "small text-muted mt-1", "If you know (from a pilot) the SD between units and the SD between technical replicates of one unit, Plotwise shows how many units you need for 1, 2, 3, 5 or 10 technical replicates. Only for the 'compare' and 'estimate an average' questions."),
            bslib::layout_columns(col_widths = c(6, 6),
              shiny::numericInput("ssg_sd_b", "SD between units (biological)", NA, min = 0),
              shiny::numericInput("ssg_sd_w", "SD between technical replicates of one unit", NA, min = 0))),
          ssg_nav("unit"))),
      bslib::nav_panel_hidden("goal",
        bslib::card(bslib::card_header(shiny::icon("circle-question"), " What is the main question?"),
          shiny::uiOutput("ssg_goal_ui"),
          ssg_nav("goal"))),
      bslib::nav_panel_hidden("effect",
        bslib::card(bslib::card_header(shiny::icon("bullseye"), " What effect do you want to be able to detect?"),
          shiny::uiOutput("ssg_effect_ui"),
          shiny::uiOutput("ssg_inputs"),
          ssg_nav("effect"))),
      bslib::nav_panel_hidden("error",
        bslib::card(bslib::card_header(shiny::icon("sliders"), " How sure do you want to be?"),
          bslib::layout_columns(col_widths = c(6, 6),
            shiny::div(
              shiny::selectInput("ssg_alpha", "False-positive risk (\u03b1, two-sided)", c("5% (0.05, usual)" = 0.05, "1% (0.01, stricter)" = 0.01, "10% (0.10, exploratory)" = 0.10), selected = 0.05),
              shiny::p(class = "small text-muted", "The chance of calling an effect 'significant' when there is none. 0.05 is the usual choice; use a smaller \u03b1 if several primary comparisons are made.")),
            shiny::div(
              shiny::sliderInput("ssg_power", "Power: chance of detecting the effect if it is real (%)", 70, 95, 80, 5, ticks = FALSE),
              shiny::p(class = "small text-muted", "80% is the minimum usually accepted; 90% is better when a missed effect would be costly or the experiment cannot be repeated."))),
          shiny::selectInput("ssg_conf", "Confidence level (for 'estimate' questions)", c("95%" = 0.95, "90%" = 0.90, "99%" = 0.99), selected = 0.95, width = "320px"),
          shiny::uiOutput("ssg_loss_ui"),
          ssg_nav("error", next_label = "Show my plan"))),
      bslib::nav_panel_hidden("plan", shiny::uiOutput("ssg_plan_ui"), ssg_nav("plan"))))
}

ss_guide_server <- function(input, output, session, ctx) {
  step <- shiny::reactiveVal("system")
  shiny::observeEvent(input$ssg_go, { shiny::req(input$ssg_go %in% names(SSG_STEPS)); step(input$ssg_go); bslib::nav_select("ssg_step", input$ssg_go) })
  output$ssg_steps_bar <- shiny::renderUI({
    cur <- step(); k <- match(cur, names(SSG_STEPS))
    shiny::div(class = "pw-ssg-steps", lapply(seq_along(SSG_STEPS), function(i) {
      id <- names(SSG_STEPS)[i]
      shiny::tags$button(type = "button", class = paste("pw-ssg-step", if (i == k) "active" else if (i < k) "done"),
        onclick = sprintf("Shiny.setInputValue('ssg_go', '%s', {priority: 'event'})", id),
        if (i < k) shiny::icon("check"), SSG_STEPS[[i]]) }))
  })

  sys <- shiny::reactive(SS_SYSTEMS[[input$ssg_system %||% "rodents"]])
  design <- shiny::reactive(SS_GOALS[[input$ssg_goal %||% "compare2"]]$design)

  output$ssg_unit_explain <- shiny::renderUI({
    S <- sys()
    shiny::tagList(
      shiny::div(class = "pw-lesson-idea", shiny::icon("lightbulb"), sprintf(" n is the number of %s: %s.", S$units, S$unit_def)),
      bslib::layout_columns(col_widths = c(6, 6),
        shiny::div(class = "pw-lesson-plotwise", shiny::strong(shiny::icon("circle-check"), " These count towards n (biological replicates)"), shiny::tags$ul(class = "mb-0", lapply(S$bio, shiny::tags$li))),
        shiny::div(class = "pw-lesson-mistake", shiny::strong(shiny::icon("circle-xmark"), " These do not (technical replicates)"), shiny::tags$ul(class = "mb-0", lapply(S$tech, shiny::tags$li)))),
      shiny::p(class = "small mt-2", S$note),
      shiny::p(class = "small text-muted", "Technical replicates make each unit's value more precise. They are averaged first; the test then compares the units. Counting them as n is pseudoreplication and gives false positives (see Learn \u2192 Lessons \u2192 'Count the right n')."))
  })
  output$ssg_cluster_ui <- shiny::renderUI({
    S <- sys(); if (is.null(S$cluster)) return(NULL); cn <- S$cluster
    shiny::tagList(
      shiny::radioButtons("ssg_cluster", sprintf("Are %s shared?", cn$names),
        stats::setNames(c("none", "within", "whole"), c(sprintf("No, or not relevant"), sprintf("Yes: units share %s, but each is allocated separately", cn$names),
                                                       sprintf("Yes: the whole %s gets the same treatment", cn$name))),
        selected = shiny::isolate(input$ssg_cluster) %||% "none"),
      shiny::conditionalPanel("input.ssg_cluster == 'whole'",
        shiny::numericInput("ssg_csize", sprintf("Individuals per %s", cn$name), shiny::isolate(input$ssg_csize) %||% 4, min = 1, step = 1),
        shiny::numericInput("ssg_icc", "Optional: intracluster correlation (0-1; leave empty if unknown)", shiny::isolate(input$ssg_icc) %||% NA, min = 0, max = 1, step = 0.05)))
  })

  has_diff <- shiny::reactive(design() %in% c("two_means", "paired", "anova"))
  output$ssg_effect_ui <- shiny::renderUI({
    id <- design()
    if (id == "animal") return(shiny::div(class = "alert alert-warning small", shiny::icon("triangle-exclamation"),
      " The resource equation needs only the number of groups and measurements. It does not use the effect size or the variability, so it is a last resort when no estimate exists (for example a first exploratory experiment)."))
    if (!has_diff()) return(shiny::p(class = "small text-muted", "Fill in the values below. Use the smallest effect that would matter, published values from similar studies, or a pilot study."))
    shiny::tagList(
      shiny::radioButtons("ssg_src", "Where does the expected effect come from?", SS_EFFECT_SOURCES, selected = shiny::isolate(input$ssg_src) %||% "smallest"),
      shiny::conditionalPanel("input.ssg_src == 'smallest'", shiny::p(class = "small text-muted",
        "Ask: what is the smallest difference that would change what you conclude or do next? A study powered for that difference can also detect anything larger. The SD can come from a pilot, published data or your lab's historical controls.")),
      shiny::conditionalPanel("input.ssg_src == 'literature'", shiny::p(class = "small text-muted",
        "Take the difference and the SD from a similar published experiment (same model, outcome and method). Published effects are often inflated, so check the sensitivity table on the result.")),
      shiny::conditionalPanel("input.ssg_src == 'pilot'",
        bslib::layout_columns(col_widths = c(6, 6),
          shiny::textAreaInput("ssg_pilot_a", "Pilot values, control group (one value per unit)", rows = 2, placeholder = "e.g. 10.2, 11.5, 9.8, 12.0"),
          shiny::textAreaInput("ssg_pilot_b", "Pilot values, treated group (optional)", rows = 2, placeholder = "e.g. 14.1, 13.0, 15.2")),
        shiny::actionButton("ssg_use_pilot", "Use the pilot SD (and difference)", icon = shiny::icon("arrow-down"), class = "btn-sm btn-outline-primary"),
        shiny::uiOutput("ssg_pilot_out")),
      shiny::conditionalPanel("input.ssg_src == 'cohen'",
        shiny::radioButtons("ssg_d", "Standardised effect (Cohen's d = difference / SD)", c("Small (0.2)" = 0.2, "Medium (0.5)" = 0.5, "Large (0.8)" = 0.8, "Very large (1.2)" = 1.2), selected = 0.8, inline = TRUE),
        shiny::div(class = "alert alert-warning small py-2", shiny::icon("triangle-exclamation"),
          " These labels are conventions (Cohen 1988), not a reason. Reviewers usually ask why this effect matters. Many lab experiments have large effects, but a 'large' d with small n can still miss realistic effects."),
        shiny::actionButton("ssg_use_d", "Use this effect (SD = 1)", icon = shiny::icon("arrow-down"), class = "btn-sm btn-outline-primary")))
  })

  pilot <- shiny::reactive({ shiny::req(nzchar(input$ssg_pilot_a %||% "")); tryCatch(ss_pilot(input$ssg_pilot_a, input$ssg_pilot_b), error = function(e) list(err = conditionMessage(e))) })
  output$ssg_pilot_out <- shiny::renderUI({
    pl <- pilot(); if (!is.null(pl$err)) return(shiny::div(class = "small text-danger mt-1", pl$err))
    shiny::div(class = "small mt-2", sprintf("Pilot: n = %s; pooled SD %s (upper 80%% confidence limit %s)%s.", paste(pl$n[pl$n > 0], collapse = " and "), signif(pl$sd, 3), signif(pl$sd_ucl80, 3),
                                             if (is.finite(pl$diff)) sprintf("; difference %s (d = %.2f)", signif(pl$diff, 3), pl$d) else ""),
      shiny::span(class = "text-muted d-block", "A pilot with few units gives an imprecise SD; the upper confidence limit is a cautious choice. Pilot differences tend to be overestimated: prefer the smallest difference that would matter."))
  })
  ssg_pre <- shiny::reactiveVal(list())
  shiny::observeEvent(input$ssg_use_pilot, {
    pl <- pilot(); shiny::req(is.null(pl$err)); id <- design()
    vals <- switch(id, two_means = list(sd = signif(pl$sd, 4), diff = if (is.finite(pl$diff)) signif(abs(pl$diff), 4) else NULL),
                   paired = list(sd_d = signif(pl$sd, 4), diff = if (is.finite(pl$diff)) signif(abs(pl$diff), 4) else NULL),
                   anova = list(sd = signif(pl$sd, 4)), list())
    ssg_pre(Filter(Negate(is.null), vals))
  })
  shiny::observeEvent(input$ssg_use_d, {
    d <- as.numeric(input$ssg_d %||% 0.8); id <- design()
    ssg_pre(switch(id, two_means = list(sd = 1, diff = d), paired = list(sd_d = 1, diff = d),
                   anova = list(sd = 1, means = paste(c(0, d / 2, d), collapse = ", ")), list()))
  })
  # questions, examples and starting values follow the chosen study system
  output$ssg_goal_ui <- shiny::renderUI({
    sy <- input$ssg_system %||% "rodents"
    shiny::radioButtons("ssg_goal", NULL, width = "100%", selected = shiny::isolate(input$ssg_goal) %||% "compare2", choiceValues = names(SS_GOALS),
      choiceNames = lapply(names(SS_GOALS), function(g) shiny::span(shiny::strong(SS_GOALS[[g]]$label), shiny::span(class = "text-muted small d-block", ss_example(sy, g)$hint))))
  })
  shiny::observeEvent(input$ssg_system, shiny::updateTextInput(session, "ssg_outcome", placeholder = SS_EXAMPLES[[input$ssg_system]]$outcome %||% ""))
  shiny::observeEvent(list(input$ssg_system, input$ssg_goal), ssg_pre(ss_example(input$ssg_system %||% "rodents", input$ssg_goal %||% "compare2")$inputs))

  output$ssg_inputs <- shiny::renderUI({
    id <- design(); D <- SS_DESIGNS[[id]]; pre <- ssg_pre()
    ex <- ss_example(input$ssg_system %||% "rodents", input$ssg_goal %||% "compare2")
    shiny::div(class = "pw-ssg-inputs", shiny::h6(class = "mt-2", "Values for the calculation"),
      if (length(ex$inputs)) shiny::div(class = "alert alert-light small py-2", shiny::icon("lightbulb"),
        sprintf(" Filled in with an example for %s: %s. Replace these values with your own.", tolower(SS_SYSTEMS[[input$ssg_system %||% "rodents"]]$label), sub("^e\\.g\\. ", "", ex$hint)))
      else shiny::p(class = "small text-muted", D$what),
      lapply(D$inputs, function(inp) {
        val <- pre[[inp$id]] %||% inp$value; nid <- paste0("ssg_in_", inp$id)
        txt <- sub(" \\(1 = yes, 0 = no\\)", "", inp$label)
        lab <- if (is.null(inp$help)) txt else shiny::span(txt, " ", bslib::tooltip(shiny::span(class = "pw-help", shiny::icon("circle-question")), inp$help))
        if (isTRUE(inp$text)) shiny::textInput(nid, lab, val, width = "100%")
        else if (identical(inp$min, 0) && identical(inp$max, 1) && identical(inp$step, 1)) shiny::radioButtons(nid, lab, c("No" = 0, "Yes" = 1), selected = val, inline = TRUE)
        else shiny::numericInput(nid, lab, val, min = if (is.na(inp$min)) NA else inp$min, max = if (is.na(inp$max)) NA else inp$max, step = if (is.na(inp$step)) NA else inp$step, width = "100%")
      }))
  })
  output$ssg_loss_ui <- shiny::renderUI({
    S <- sys()
    shiny::tagList(shiny::sliderInput("ssg_loss", sprintf("Expected loss: %s (%%)", S$loss_word), 0, 40, S$loss, 1, ticks = FALSE),
      shiny::p(class = "small text-muted", sprintf("The default (%s%%) is a typical starting point for this kind of study (Plotwise convention); use your own lab's experience if you have it.", S$loss)))
  })
  for (o in c("ssg_inputs", "ssg_goal_ui", "ssg_effect_ui", "ssg_cluster_ui", "ssg_loss_ui", "ssg_unit_explain")) shiny::outputOptions(output, o, suspendWhenHidden = FALSE)

  plan <- shiny::reactive({
    id <- design(); D <- SS_DESIGNS[[id]]
    vals <- lapply(D$inputs, function(inp) { v <- input[[paste0("ssg_in_", inp$id)]]; if (is.null(v)) inp$value else if (isTRUE(inp$text)) v else suppressWarnings(as.numeric(v)) })
    names(vals) <- vapply(D$inputs, `[[`, "", "id")
    if (!is.null(vals$unit) && !nzchar(trimws(vals$unit %||% ""))) vals$unit <- "months"
    pn <- tryCatch(sum(pilot()$n), error = function(e) NA)
    tryCatch(ss_guide_plan(input$ssg_system %||% "rodents", input$ssg_goal %||% "compare2", vals,
                           alpha = as.numeric(input$ssg_alpha %||% 0.05), power = (input$ssg_power %||% 80) / 100, conf = as.numeric(input$ssg_conf %||% 0.95),
                           dropout = input$ssg_loss, tech_reps = input$ssg_tech %||% 1, sd_between = input$ssg_sd_b %||% NA, sd_within = input$ssg_sd_w %||% NA,
                           cluster = if (is.null(sys()$cluster)) "none" else input$ssg_cluster %||% "none", cluster_size = input$ssg_csize %||% NA, icc = input$ssg_icc %||% NA,
                           effect_source = if (has_diff()) input$ssg_src %||% "smallest" else "literature", pilot_n = pn, outcome = trimws(input$ssg_outcome %||% "")),
             error = function(e) list(err = conditionMessage(e)))
  })

  output$ssg_plan_ui <- shiny::renderUI({
    pl <- plan()
    if (!is.null(pl$err)) return(shiny::div(class = "alert alert-warning", shiny::icon("circle-exclamation"), " ", pl$err, " Go back to step 4 to fix the values."))
    S <- pl$S %||% SS_SYSTEMS[[pl$system]]
    tbl <- function(d, digits = NULL) shiny::HTML(knitr_table(d))
    pt <- pl$power_table; if (!is.null(pt)) pt$Power <- sprintf("%.0f%%", 100 * pt$Power)
    shiny::tagList(
      bslib::card(class = "pw-ssg-result",
        bslib::card_header(shiny::icon("calculator"), " Your sample size"),
        shiny::div(class = "pw-ssg-head", pl$head),
        shiny::p(class = "mb-1", pl$loss_txt, pl$measurements),
        shiny::h6(class = "mt-3", "Why this number"),
        shiny::tags$ul(lapply(pl$why, shiny::tags$li)),
        if (length(pl$cautions)) shiny::div(class = "pw-checks", lapply(pl$cautions, function(n) shiny::div(class = "pw-check warn", shiny::icon("circle-exclamation"), shiny::div(class = "small", n))))),
      if (!is.null(pl$reality)) bslib::card(class = paste("pw-ssg-reality", pl$reality$status),
        bslib::card_header(shiny::icon(if (pl$reality$status %in% c("ok", "near")) "circle-check" else "scale-unbalanced"), " Is this a practical number?"),
        shiny::p(pl$reality$text),
        if (length(pl$reality$tips)) shiny::tagList(shiny::strong(class = "small", "What usually brings the number down (without losing power):"),
          shiny::tags$ul(class = "small mb-0", lapply(pl$reality$tips, shiny::tags$li))),
        shiny::p(class = "small text-muted mb-0 mt-2", sprintf("Resource equation for comparison: %d to %d per group (Mead 1988; Arifin & Zahiruddin 2017). It needs no estimate of the effect, so it cannot tell you whether a particular effect will be detected.",
                                                                pl$reality$range$min, pl$reality$range$max))),
      bslib::layout_columns(col_widths = c(6, 6),
        if (!is.null(pl$sensitivity)) bslib::card(bslib::card_header(shiny::icon("arrows-up-down"), " If your assumptions are wrong"),
          shiny::p(class = "small text-muted", "The n needed when the true effect or variability differs from what you expect. Plan for a less favourable row if you are unsure."), tbl(pl$sensitivity)),
        if (!is.null(pt)) bslib::card(bslib::card_header(shiny::icon("gauge"), " Power with fewer or more units"),
          shiny::p(class = "small text-muted", "The chance of detecting the expected effect for other sample sizes."), tbl(pt))),
      if (!is.null(pl$tech_tab)) bslib::card(bslib::card_header(shiny::icon("cubes"), " Technical replicates vs units"),
        shiny::p(class = "small text-muted", "More technical replicates shrink only the technical part of the variation. When most variation is between units, adding units is what helps."), tbl(pl$tech_tab)),
      bslib::card(bslib::card_header(shiny::icon("file-lines"), " Justification for your protocol, ethics application or grant"),
        shiny::div(class = "pw-report small", id = "pw-ssg-just", pl$justification),
        shiny::div(class = "d-flex flex-wrap gap-2 mt-2",
          shiny::tags$button(class = "btn btn-sm btn-outline-secondary", onclick = "pwCopy('pw-ssg-just')", shiny::icon("copy"), " Copy"),
          shiny::downloadButton("ssg_dl", "Download the full plan (.txt)", class = "btn-sm btn-outline-secondary"),
          shiny::actionButton("ssg_to_calc", "Fine-tune in the calculator", icon = shiny::icon("sliders"), class = "btn-sm btn-outline-primary"))),
      bslib::card(bslib::card_header(shiny::icon("comments"), " Questions you may be asked, and your answers"),
        bslib::accordion(open = FALSE, !!!lapply(pl$defend, function(x) bslib::accordion_panel(x$q, shiny::p(class = "mb-0", x$a))))),
      shiny::div(class = "pw-src", shiny::strong("Sources: "), paste(cite(pl$refs), collapse = " \u2022 ")))
  })
  output$ssg_dl <- shiny::downloadHandler(filename = function() "plotwise_sample_size_plan.txt",
    content = function(file) { pl <- plan(); shiny::req(is.null(pl$err)); writeLines(ss_guide_text(pl), file, useBytes = TRUE) })
  shiny::observeEvent(input$ssg_to_calc, {
    pl <- plan(); shiny::req(is.null(pl$err))
    vals <- pl$p[vapply(SS_DESIGNS[[pl$design]]$inputs, `[[`, "", "id")]
    if (!is.null(vals$means)) vals$means <- paste(vals$means, collapse = ", ")
    ctx$prefill(c(list(id = pl$design), vals))
    bslib::nav_select("ss_mode", "calc")
  })
}
