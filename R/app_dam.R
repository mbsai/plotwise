# Interface for raw TriKinetics DAM monitor files: ShinyR-DAM's settings and five analysis tabs (daily locomotor
# activity, activity profiles, sleep, actograms, circadian period) inside Drosophila -> Sleep & circadian. Engine in
# R/dam_sr.R, plots and Graph-editor hand-offs in R/dam_sr_plots.R. Called from drosophila_server().
# Portions adapted from ShinyR-DAM v3.0 (Cichewicz & Hirsh, GPL-3); see R/dam_sr.R.

# Tables offered as CSV on each page (names are the sheet names used by sheets())
DAM_SR_CSV_COMMON <- c("Condition and monitor layout" = "Fly_Layout", "List of alive flies" = "Alive_flies", "List of dead flies" = "Dead_flies")
DAM_SR_CSV_SLEEP <- c(DAM_SR_CSV_COMMON, "Average sleep profile in LD" = "Sleep_profile_LD", "Individual day and night sleep" = "Sleep_day_night_per_fly",
                      "Individual sleep and activity bouts" = "Bouts_per_fly", "Individual period peaks" = "Period_peaks", "Period summary by condition" = "Period_summary", "Individual periodograms" = "Periodograms")
DAM_SR_CSV_ACT <- c(DAM_SR_CSV_COMMON, "Daily locomotor activity summary" = "Daily_summary", "Average individual daily activity" = "Activity_per_fly", "Locomotor activity by day" = "Activity_by_day",
                    "Daytime vs nighttime activity" = "Day_night_activity", "Nighttime / daytime activity ratio" = "Night_day_ratio", "Average activity profile in LD" = "Activity_profile_LD")
DAM_SR_CSV <- c(DAM_SR_CSV_ACT, DAM_SR_CSV_SLEEP)[!duplicated(c(DAM_SR_CSV_ACT, DAM_SR_CSV_SLEEP))]

# State and analysis for the raw monitor files, shared by two pages: Drosophila -> Sleep & circadian (sleep, actograms, circadian
# period; output ids dr_dam_*) and Drosophila -> Locomotion, feeding & behaviour -> "Locomotor activity from DAM monitor files"
# (daily activity, activity profiles; output ids dr_act_*). The file settings (days, light onset, conditions, fly table) are
# common to both and sit in a "Monitor settings" dialog that either page opens.
dam_sr_server <- function(input, output, session, ctx, get_spec) {
  st <- shiny::reactiveValues(raws = NULL, setup = NULL, flies = NULL, key = NULL, example = FALSE)
  ver <- shiny::reactiveVal(0)                        # bumps when the fly table changes (the dialog's table redraws)
  loaded <- shiny::reactiveVal(0)                     # bumps when a file is loaded or cleared (the pages redraw)
  active <- shiny::reactive(!is.null(st$raws))
  bump <- function() ver(ver() + 1)
  groups <- shiny::reactiveVal(data.frame(Name = "Condition 1", Flies = 0L, stringsAsFactors = FALSE))      # one row; a loaded file sets it to all of its flies
  # what the user set in the dialog: kept here because the dialog's inputs disappear when it is closed
  cfg <- shiny::reactiveValues()
  CFG_KEYS <- c("ldd", "ld", "dd", "onset", "lhrs", "dead", "sleepdef", "order")
  for (k in CFG_KEYS) local({
    kk <- k; id <- paste0("dr_dam_", kk)
    shiny::observeEvent(input[[id]], { cfg[[kk]] <- input[[id]] }, ignoreNULL = TRUE)
  })
  use_key <- function(su) paste(su$ldd, paste(format(su$ld), collapse = "/"), paste(format(su$dd), collapse = "/"), su$onset, su$dead_threshold)

  set_raws <- function(raws, su = NULL, conds = NULL) {
    su <- su %||% dam_sr_default_setup(raws); fl <- dam_sr_flies(raws, su); use <- fl$Use
    fl <- if (is.null(conds)) dam_fill_conditions(fl, "Condition 1", nrow(fl)) else dam_fill_conditions(fl, conds$Name, conds$Flies)   # one condition to start; add the groups in the settings
    fl$Use <- use
    groups(if (is.null(conds)) data.frame(Name = "Condition 1", Flies = nrow(fl), stringsAsFactors = FALSE)       # a file you load starts as one condition holding every fly: you add the groups
           else data.frame(Name = conds$Name, Flies = as.integer(conds$Flies), stringsAsFactors = FALSE))
    for (k in CFG_KEYS) cfg[[k]] <- NULL
    st$raws <- raws; st$setup <- su; st$key <- use_key(su); st$flies <- fl[, c("Monitor", "Channel", "Fly", "Condition", "Use")]; bump(); loaded(loaded() + 1)
  }
  load <- function(paths, names) {
    raws <- tryCatch(dam_read_monitors(paths, tools::file_path_sans_ext(names)),
                     error = function(e) { shiny::showNotification(paste("Could not read the monitor file:", conditionMessage(e)), type = "error", duration = 8); NULL })
    shiny::req(raws); set_raws(raws); st$example <- FALSE
    pw_log("INFO", "dam_raw_loaded", monitors = length(raws), bins = nrow(raws[[1L]]$counts))
    shiny::showNotification(sprintf("Read %d monitor file%s. Open Monitor settings to name your conditions and check the days and the light onset.", length(raws), if (length(raws) > 1L) "s" else ""), duration = 7)
  }
  load_example <- function() {
    raws <- dam_example_raws(); d <- DAM_EXAMPLE_START + 0:7
    set_raws(raws, su = list(ldd = "Both", ld = d[c(1, 4)], dd = d[c(5, 8)], onset = 8, onset_detected = TRUE, light_hours = 12, dead_threshold = 50),
             conds = data.frame(Name = c("Control", "Short-period", "Long-period"), Flies = c(10L, 10L, 10L), stringsAsFactors = FALSE))
    st$example <- TRUE
    shiny::showNotification("Loaded the example: synthetic recordings of 30 flies in three conditions, 4 days of light-dark and 4 of constant darkness.", duration = 5)
  }
  reset <- function() { st$raws <- NULL; loaded(loaded() + 1) }

  # monitors in the order the user chose (this decides which flies get which condition)
  raws <- shiny::reactive({
    r <- st$raws; shiny::req(r); nm <- vapply(r, `[[`, "", "name"); ord <- cfg$order
    if (length(ord) == length(r) && setequal(ord, nm)) r[match(ord, nm)] else r
  })
  setup <- shiny::reactive({
    su <- st$setup; shiny::req(su)
    rng <- function(k, default) { v <- cfg[[k]]; if (is.null(v) || length(v) != 2L) default else as.Date(v) }
    onset <- as.numeric(sub(":.*", "", cfg$onset %||% sprintf("%02d:00", su$onset)))
    list(ldd = cfg$ldd %||% su$ldd, ld = rng("ld", su$ld), dd = rng("dd", su$dd), onset = onset, onset_detected = isTRUE(su$onset_detected) && identical(onset, as.numeric(su$onset)),
         light_hours = cfg$lhrs %||% su$light_hours %||% 12, dead_threshold = cfg$dead %||% su$dead_threshold)
  })
  setup_d <- shiny::debounce(setup, 500)
  # changing the days, the light onset or the dead-fly limit changes which flies are dead: "Use" starts again from that rule (not when the dialog is merely opened)
  shiny::observeEvent(setup_d(), {
    su <- setup_d(); key <- use_key(su); shiny::req(st$raws, !identical(key, st$key))
    fresh <- tryCatch(dam_sr_flies(raws(), su), error = function(e) NULL); shiny::req(fresh)
    k <- match(st$flies$Fly, fresh$Fly); st$flies$Use <- fresh$Use[k]; st$key <- key; bump()
  }, ignoreInit = TRUE)
  # the fly table in the chosen monitor order: Condition and Use are the user's, the counts and status follow the days
  fly_table <- shiny::reactive({
    shiny::req(st$raws); f <- dam_sr_flies(raws(), setup_d()); k <- match(f$Fly, st$flies$Fly)
    f$Condition <- st$flies$Condition[k]; f$Use <- st$flies$Use[k]; f
  })
  D <- shiny::reactive({ shiny::req(st$raws); dam_sr_prepare(raws(), fly_table(), setup_d()) })
  sleepdef <- shiny::reactive(cfg$sleepdef %||% "window")
  S <- shiny::reactive(dam_sr_sleep(D(), sleepdef()))
  P <- shiny::eventReactive(input$dr_dam_per_go, {
    dam_sr_periodogram(D(), input$dr_dam_prange %||% c(16, 32), input$dr_dam_pres %||% 0.5, input$dr_dam_pthr %||% 1)
  }, ignoreInit = TRUE)
  opts <- shiny::reactive(dam_sr_opts(list(
    profile_window = input$dr_act_pw %||% 30, sem = !identical(input$dr_act_sem, "No"), dates = identical(input$dr_act_dates, "Yes"), xscale = input$dr_act_xs %||% "ZT",
    panels = input$dr_act_panels %||% "one", ymax = input$dr_act_ymax %||% NA, sleep_window = input$dr_dam_sw %||% 30, sleep_ymax = input$dr_dam_smax %||% 1.2,
    page = input$dr_dam_apage %||% 1, stat = input$dr_dam_stat %||% "mean", double = !identical(input$dr_dam_dbl, "Single"), bin = input$dr_dam_abin %||% 5, actogram_ymax = input$dr_dam_amax %||% 4, threshold = input$dr_dam_pthr %||% 1)))

  views_needing <- function(k) list(S = grepl("sleep|bout", k), P = grepl("^period|periodogram", k))
  plot_now <- function(k, spec) {
    need <- views_needing(k)
    Pv <- if (need$P) { p <- tryCatch(P(), error = function(e) NULL); if (is.null(p)) stop("Press Calculate periodograms (Circadian period tab) first.", call. = FALSE); p } else NULL
    plot_dam_sr(k, D(), if (need$S) S() else NULL, Pv, opts(), spec)
  }
  plot_view <- function(k, spec) tryCatch(plot_now(k %||% "act_bar_LD", spec), error = function(e) ggplot2::ggplot() + ggplot2::annotate("text", 0, 0, label = paste(strwrap(conditionMessage(e), 48), collapse = "\n"), size = 5) + ggplot2::theme_void())
  handoff <- function(k, spec) {
    k <- k %||% "act_bar_LD"; need <- views_needing(k)
    Pv <- if (need$P) tryCatch(P(), error = function(e) NULL) else NULL
    h <- dam_sr_handoff(k, D(), if (need$S) S() else NULL, Pv, opts())
    if (is.null(h)) return(NULL)
    p <- tryCatch(plot_now(k, spec), error = function(e) NULL)
    if (inherits(p, "ggplot")) for (nm in c("title", "subtitle")) if (is.null(h$spec[[nm]]) && is.character(p$labels[[nm]]) && nzchar(p$labels[[nm]] %||% "")) h$spec[[nm]] <- p$labels[[nm]]
    h
  }
  with_text <- function(r) { if (active() && is.null(r$.err)) r$methods_text <- paste(c(dam_sr_text(raws(), D(), sleepdef()), r$methods_text), collapse = " "); r }
  long <- shiny::reactive({ d <- D(); dam_long(d, S()) })

  # ---- the interface ---------------------------------------------------------------------------------------------------------------
  tbl <- function(d, digits = list()) if (is.null(d) || !nrow(d)) NULL else shiny::HTML(knitr_table(mod_fmt(d, digits)))
  num <- function(id, label, value, ...) shiny::numericInput(id, label, value, width = "100%", ...)
  pill <- function(title, ...) bslib::nav_panel(title, shiny::div(class = "pt-2", ...))
  empty_state <- function(example_id) shiny::div(class = "pw-dam-raw",
    shiny::p("Upload the raw monitor files from the TriKinetics DAMSystem (.txt, one per monitor) with the file box in the left panel, or look at an example first."),
    shiny::p(class = "small text-muted", "You then choose the LD and DD days, the light onset and the dead-fly limit in Monitor settings, add your conditions with the number of flies in each, and read the results here."),
    shiny::actionButton(example_id, "Load the example", icon = shiny::icon("flask"), class = "btn-sm btn-outline-primary"),
    shiny::p(class = "small text-muted mt-2 mb-0", "The example is synthetic data for trying the analysis: 30 flies in three conditions, 4 days of light-dark and 4 days of constant darkness."))
  head_ui <- function(sum_id, settings_id, checks_id) shiny::tagList(
    shiny::div(class = "d-flex gap-2 align-items-start mb-2",
      shiny::div(style = "flex:1", shiny::uiOutput(sum_id)),
      shiny::actionButton(settings_id, "Monitor settings", icon = shiny::icon("sliders"), class = "btn-sm btn-outline-primary")),
    shiny::uiOutput(checks_id))
  csv_ui <- function(sel_id, dl_id, choices) shiny::div(class = "d-flex gap-2 align-items-end mb-2",
    shiny::div(style = "flex:1", shiny::selectInput(sel_id, "Download a table (.csv)", choices, width = "100%")),
    shiny::downloadButton(dl_id, "Download .csv", class = "btn-sm btn-outline-primary mb-3"))

  output$dr_dam_raw_ui <- shiny::renderUI({
    loaded(); if (is.null(shiny::isolate(st$raws))) return(empty_state("dr_dam_example"))
    shiny::div(class = "pw-dam-raw", head_ui("dr_dam_sum", "dr_dam_settings", "dr_dam_checks"), csv_ui("dr_dam_csvsel", "dr_dam_csv", DAM_SR_CSV_SLEEP),
      bslib::navset_pill(id = "dr_dam_tab",
        pill("Sleep", shiny::tagList(
          shiny::sliderInput("dr_dam_sw", "Bin sleep profile into average [min]", 1, 120, 30, step = 1, width = "100%"),
          shiny::sliderInput("dr_dam_smax", "Maximum sleep displayed", 0.1, 1.2, 1.2, step = 0.1, width = "100%"),
          shiny::uiOutput("dr_dam_t_sleep"))),
        pill("Actograms", shiny::tagList(
          shiny::fluidRow(shiny::column(6, shiny::radioButtons("dr_dam_stat", "Actogram statistic", c("Mean" = "mean", "Median" = "median"), inline = TRUE)), shiny::column(6, shiny::radioButtons("dr_dam_dbl", "Actogram type", c("Double", "Single"), inline = TRUE))),
          shiny::sliderInput("dr_dam_abin", "Bin actogram into average [min]", 1, 30, 5, step = 1, width = "100%"),
          shiny::sliderInput("dr_dam_amax", "Maximum counts displayed", 1, 50, 4, step = 1, width = "100%"),
          shiny::numericInput("dr_dam_apage", "Individual actograms: page of 12 flies", 1, min = 1, step = 1, width = "100%"),
          shiny::p(class = "small text-muted", "Choose Individual actograms of alive or dead flies in Plot view."))),
        pill("Circadian period", shiny::tagList(
          shiny::sliderInput("dr_dam_prange", "Chi-square period range [h]", 5, 40, c(16, 32), step = 1, width = "100%"),
          shiny::sliderInput("dr_dam_pres", "Period resolution [h]", 0.05, 1, 0.5, step = 0.05, width = "100%"),
          shiny::sliderInput("dr_dam_pthr", "Rhythmicity threshold (Qp.act / Qp.sig)", 0, 5, 1, step = 0.1, width = "100%"),
          shiny::actionButton("dr_dam_per_go", "Calculate periodograms", class = "btn-primary btn-sm mb-2", icon = shiny::icon("play")),
          shiny::p(class = "small text-muted mb-2", "Chi-square periodogram of the DD days at 1-min resolution, with ShinyR-DAM's significance limit; a fly is rhythmic when its highest Qp.act / Qp.sig is above the threshold."),
          shiny::uiOutput("dr_dam_t_period"))),
        pill("Plotwise tests", shiny::tagList(shiny::p(class = "small text-muted", "Plotwise's own group comparisons of sleep and period (Welch tests on fly-level values), run on the same flies and days."),
          shiny::fluidRow(
            shiny::column(6, shiny::selectInput("dr_dam_period_m", "Periodogram method", c("Sokolove-Bushell chi-square" = "chisq", "Lomb-Scargle periodogram" = "lomb_scargle"), width = "100%")),
            shiny::column(3, shiny::numericInput("dr_dam_pmin_m", "Scan min (h)", 16, min = 8, max = 24, step = 1, width = "100%")),
            shiny::column(3, shiny::numericInput("dr_dam_pmax_m", "Scan max (h)", 32, min = 24, max = 48, step = 1, width = "100%"))),
          shiny::uiOutput("dr_dam_tbl_raw")))))
  })
  output$dr_act_raw_ui <- shiny::renderUI({
    loaded(); if (is.null(shiny::isolate(st$raws))) return(empty_state("dr_act_example"))
    shiny::div(class = "pw-dam-raw", head_ui("dr_act_sum", "dr_act_settings", "dr_act_checks"), csv_ui("dr_act_csvsel", "dr_act_csv", DAM_SR_CSV_ACT),
      bslib::navset_pill(id = "dr_act_tab",
        pill("Daily activity", shiny::uiOutput("dr_act_t_daily")),
        pill("Activity profiles", shiny::tagList(
          shiny::sliderInput("dr_act_pw", "Bin activity profile into average [min]", 1, 120, 30, step = 1, width = "100%"),
          shiny::fluidRow(shiny::column(6, shiny::radioButtons("dr_act_sem", "Display SEM error bars", c("Yes", "No"), inline = TRUE)), shiny::column(6, shiny::radioButtons("dr_act_xs", "X axis time scale", c("ZT", "Clock"), inline = TRUE))),
          shiny::fluidRow(shiny::column(6, shiny::radioButtons("dr_act_panels", "Conditions on a plot", c("All on one plot" = "one", "Separate plots" = "separate"), inline = TRUE)), shiny::column(6, shiny::radioButtons("dr_act_dates", "Display dates (profiles of every day)", c("No", "Yes"), inline = TRUE))),
          num("dr_act_ymax", "Maximum counts displayed (blank = automatic)", NA_real_, min = 0)))))
  })
  # one-line summary of the files, days and conditions
  summary_ui <- function() {
    ver(); rr <- st$raws; shiny::req(rr); tm <- range(rr[[1L]]$time); su <- tryCatch(setup_d(), error = function(e) st$setup)
    cn <- fly_table()$Condition[fly_table()$Condition != ""]; cnt <- table(factor(cn, levels = unique(cn)))
    shiny::tagList(if (isTRUE(st$example)) shiny::p(class = "small mb-1", shiny::icon("flask"), shiny::strong(" Synthetic example data")),
      shiny::p(class = "small mb-1", shiny::icon("file-lines"), sprintf(" %d monitor file%s, %s readings every %g min, %s to %s.", length(rr), if (length(rr) > 1L) "s" else "",
        format(nrow(rr[[1L]]$counts), big.mark = ","), rr[[1L]]$bin_min, format(tm[1], "%d %b %Y %H:%M"), format(tm[2], "%d %b %Y %H:%M"))),
      shiny::p(class = "small text-muted mb-0", sprintf("%s%s. Light on at %02d:00. %s.", if (su$ldd != "DD") sprintf("LD %s to %s", format(su$ld[1L], "%d %b"), format(su$ld[2L], "%d %b")) else "", if (su$ldd == "Both") paste0("; ", sprintf("DD %s to %s", format(su$dd[1L], "%d %b"), format(su$dd[2L], "%d %b"))) else if (su$ldd == "DD") sprintf("DD %s to %s", format(su$dd[1L], "%d %b"), format(su$dd[2L], "%d %b")) else "",
          su$onset, if (length(cnt) && any(cnt > 0)) paste0("Conditions: ", paste(sprintf("%s (%d)", names(cnt), as.integer(cnt)), collapse = ", ")) else "No conditions yet: open Monitor settings")))
  }
  output$dr_dam_sum <- shiny::renderUI(summary_ui()); output$dr_act_sum <- shiny::renderUI(summary_ui())
  checks_ui <- function() {
    d <- tryCatch(D(), error = function(e) e)
    if (inherits(d, "error")) return(shiny::div(class = "alert alert-warning small py-2 px-3", conditionMessage(d)))
    ok <- grepl("^(Data correct|Every|LD and DD days do not)", unlist(d$checks)); ok[4] <- TRUE
    shiny::tags$details(class = "pw-more mb-2", open = if (!all(ok)) NA, shiny::tags$summary(if (all(ok)) "Data and settings checks: all fine" else "Data and settings checks: look here"),
      shiny::tags$ul(class = "small mb-1", lapply(seq_along(d$checks), function(i) shiny::tags$li(class = if (!ok[i]) "text-danger", d$checks[[i]]))))
  }
  output$dr_dam_checks <- shiny::renderUI(checks_ui()); output$dr_act_checks <- shiny::renderUI(checks_ui())

  # ---- Monitor settings (a dialog, opened from either page) ---------------------------------------------------------------------------
  settings_body <- function() {
    rr <- shiny::isolate(st$raws); su <- shiny::isolate(st$setup); nm <- vapply(rr, `[[`, "", "name")
    ldd <- shiny::isolate(cfg$ldd) %||% su$ldd; ld <- shiny::isolate(cfg$ld) %||% su$ld; dd <- shiny::isolate(cfg$dd) %||% su$dd
    on <- shiny::isolate(cfg$onset) %||% sprintf("%02d:00", su$onset)
    shiny::tagList(
      if (length(rr) > 1L) shiny::selectizeInput("dr_dam_order", "Monitor order (conditions run over the monitors in this order)", nm, selected = shiny::isolate(cfg$order) %||% nm, multiple = TRUE, width = "100%", options = list(plugins = list("remove_button"))),
      shiny::radioButtons("dr_dam_ldd", "LD DD analysis", c("LD", "DD", "Both"), selected = ldd, inline = TRUE),
      shiny::dateRangeInput("dr_dam_ld", "Date range of LD", start = ld[1L], end = ld[2L], width = "100%"),
      shiny::dateRangeInput("dr_dam_dd", "Date range of DD (leave empty if none)", start = if (anyNA(dd)) NA else dd[1L], end = if (anyNA(dd)) NA else dd[2L], width = "100%"),
      shiny::p(class = "small text-muted mb-2", "Only whole calendar days (00:00 to 24:00) are analysed. A recording that starts or ends part-way through a day cannot use that day."),
      shiny::fluidRow(
        shiny::column(4, shiny::selectInput("dr_dam_onset", "Light onset", sprintf("%02d:00", 0:23), selected = on, width = "100%")),
        shiny::column(4, num("dr_dam_lhrs", "Hours of light", shiny::isolate(cfg$lhrs) %||% su$light_hours %||% 12, min = 1, max = 23, step = 1)),
        shiny::column(4, num("dr_dam_dead", "Dead-fly limit (counts / day)", shiny::isolate(cfg$dead) %||% su$dead_threshold, min = 0, step = 10))),
      shiny::p(class = "small text-muted mb-2", if (isTRUE(su$onset_detected)) "Light onset was read from the light sensor in the file." else "The file has no usable light sensor column: set the light onset of your incubator."),
      shiny::selectInput("dr_dam_sleepdef", "Sleep is", DAM_SR_SLEEP_DEFS, selected = shiny::isolate(cfg$sleepdef) %||% "window", width = "100%"),
      shiny::strong(class = "small d-block mb-1", "Conditions"),
      shiny::p(class = "small text-muted mb-1", "Conditions run over consecutive channels (monitor 1, channels 1 to 32, then monitor 2). Add a condition for each group with its name and number of flies, then apply. You can also type a condition into the table; flies with no condition are left out."),
      shiny::uiOutput("dr_dam_groups"),
      shiny::div(class = "d-flex gap-2 mb-2",
        shiny::actionButton("dr_dam_gadd", "Add condition", icon = shiny::icon("plus"), class = "btn-sm btn-outline-secondary"),
        shiny::actionButton("dr_dam_gdel", "Remove last", class = "btn-sm btn-outline-secondary"),
        shiny::actionButton("dr_dam_fill", "Apply to channels", class = "btn-sm btn-primary")),
      shiny::p(class = "small text-muted mb-1", "Dead or inactive flies (fewer counts than the limit on any analysed day) are unticked under Use. Changing the days, the light onset or the limit starts Use again from that rule."),
      rhandsontable::rHandsontableOutput("dr_dam_flies_hot"),
      shiny::tags$details(class = "pw-more mt-2", shiny::tags$summary("Condition and monitor layout"), shiny::uiOutput("dr_dam_layout")))
  }
  open_settings <- function() {
    if (!active()) { shiny::showNotification("Upload a monitor file or load the example first.", type = "warning"); return() }
    shiny::showModal(shiny::modalDialog(title = "Monitor settings", size = "l", easyClose = TRUE, footer = shiny::modalButton("Done"), settings_body()))
  }
  shiny::observeEvent(input$dr_dam_settings, open_settings()); shiny::observeEvent(input$dr_act_settings, open_settings())
  output$dr_dam_flies_hot <- rhandsontable::renderRHandsontable({
    ver(); d <- shiny::isolate(fly_table())[, c("Monitor", "Channel", "Condition", "Use", "Counts_per_day", "Lowest_day", "Status")]
    h <- rhandsontable::rhandsontable(d, rowHeaders = NULL, stretchH = "all", height = 300, useTypes = TRUE, undo = FALSE)
    for (cn in c("Monitor", "Channel", "Counts_per_day", "Lowest_day", "Status")) h <- rhandsontable::hot_col(h, cn, readOnly = TRUE)
    rhandsontable::hot_col(h, "Use", type = "checkbox")
  })
  shiny::observeEvent(input$dr_dam_flies_hot, {
    d <- tryCatch(rhandsontable::hot_to_r(input$dr_dam_flies_hot), error = function(e) NULL)
    if (is.data.frame(d) && nrow(d) == nrow(st$flies)) { st$flies$Condition <- ifelse(is.na(d$Condition), "", as.character(d$Condition)); st$flies$Use <- !is.na(d$Use) & as.logical(d$Use) }
  })
  # conditions as a list of (name, flies) rows, as in ShinyR-DAM; the values are kept when rows are added or removed
  read_groups <- function() {
    g <- groups(); for (i in seq_len(nrow(g))) { nm <- input[[paste0("dr_dam_gn_", i)]]; fl <- input[[paste0("dr_dam_gf_", i)]]
      if (!is.null(nm)) g$Name[i] <- nm; if (!is.null(fl) && !is.na(fl)) g$Flies[i] <- as.integer(fl) }
    g
  }
  shiny::observeEvent(input$dr_dam_gadd, { g <- read_groups(); groups(rbind(g, data.frame(Name = paste("Condition", nrow(g) + 1L), Flies = g$Flies[nrow(g)], stringsAsFactors = FALSE))) })
  shiny::observeEvent(input$dr_dam_gdel, { g <- read_groups(); if (nrow(g) > 1L) groups(g[-nrow(g), , drop = FALSE]) })
  output$dr_dam_groups <- shiny::renderUI({
    g <- groups(); n_all <- if (is.null(st$flies)) NA else nrow(st$flies)
    shiny::tagList(lapply(seq_len(nrow(g)), function(i) shiny::fluidRow(
      shiny::column(8, shiny::textInput(paste0("dr_dam_gn_", i), if (i == 1L) "Condition name" else NULL, g$Name[i], width = "100%")),
      shiny::column(4, shiny::numericInput(paste0("dr_dam_gf_", i), if (i == 1L) "Number of flies" else NULL, g$Flies[i], min = 0, step = 1, width = "100%")))),
      shiny::p(class = "small text-muted mb-1", sprintf("%d flies listed, %s channels available.", sum(g$Flies, na.rm = TRUE), n_all)))
  })
  shiny::observeEvent(input$dr_dam_fill, {
    shiny::req(st$flies); g <- read_groups(); groups(g)
    if (!any(nzchar(trimws(g$Name)) & g$Flies > 0)) { shiny::showNotification("Give each condition a name and a number of flies.", type = "warning"); return() }
    if (anyDuplicated(trimws(g$Name[nzchar(trimws(g$Name))]))) { shiny::showNotification("Two conditions have the same name.", type = "warning"); return() }
    if (sum(g$Flies) > nrow(st$flies)) shiny::showNotification(sprintf("%d flies were asked for but only %d channels exist; the rest are ignored.", sum(g$Flies), nrow(st$flies)), type = "warning", duration = 8)
    st$flies <- dam_fill_conditions(fly_table(), g$Name, g$Flies)[, c("Monitor", "Channel", "Fly", "Condition", "Use")]; bump()
  })
  output$dr_dam_layout <- shiny::renderUI({ d <- tryCatch(D(), error = function(e) NULL); shiny::req(d); tbl(dam_sr_layout(d), list(Flies = 0, Alive = 0, Dead = 0)) })

  # ---- downloads and tables -------------------------------------------------------------------------------------------------------------
  csv_handler <- function(sel_id, choices) shiny::downloadHandler(
    filename = function() paste0(gsub("[^A-Za-z0-9]+", "_", input[[sel_id]] %||% "table"), ".csv"),
    content = function(file) {
      key <- input[[sel_id]] %||% "Fly_Layout"; shiny::req(key %in% choices)
      d <- sheets(keep_empty = TRUE)[[key]]
      if (is.null(d)) d <- data.frame(Message = if (grepl("^Period", key)) "No periods yet: set DD days in Monitor settings and press Calculate periodograms." else "This table is not available for these settings.")
      utils::write.csv(d, file, row.names = FALSE)
    })
  output$dr_dam_csv <- csv_handler("dr_dam_csvsel", DAM_SR_CSV_SLEEP); output$dr_act_csv <- csv_handler("dr_act_csvsel", DAM_SR_CSV_ACT)
  output$dr_act_t_daily <- shiny::renderUI({
    d <- tryCatch(D(), error = function(e) NULL); shiny::req(d)
    shiny::tagList(shiny::strong(class = "small d-block mb-1", "Daily locomotor activity per fly (mean \u00b1 SEM), by condition and light cycle"),
      tbl(dam_sr_general_summary(d), list(Mean = 1, SD = 1, SEM = 1, N_of_alive_flies = 0, N_of_dead_flies = 0, N_of_all_flies = 0)),
      shiny::strong(class = "small d-block mt-2 mb-1", "Daytime and nighttime activity in LD (counts per fly per day)"),
      tbl(tryCatch({ i <- dam_sr_day_night(d, "activity"); dam_sr_condition_phase(d, i) }, error = function(e) NULL), list(Mean = 1, SEM = 1)),
      shiny::strong(class = "small d-block mt-2 mb-1", "Nighttime / daytime activity ratio"), tbl(tryCatch(dam_sr_night_day_ratio(d)$summary, error = function(e) NULL), list(Mean_night_day_counts_ratio = 3, SEM = 3)),
      shiny::p(class = "small text-muted mt-2", "The ratio pairs each fly's own day and night counts (ShinyR-DAM 3.0 pairs them by table row, which can mix flies)."))
  })
  output$dr_dam_t_sleep <- shiny::renderUI({
    d <- tryCatch(D(), error = function(e) NULL); shiny::req(d); s <- tryCatch(S(), error = function(e) NULL); shiny::req(s)
    ph <- tryCatch(dam_sr_sleep_phase(d, s), error = function(e) NULL); b <- tryCatch(dam_sr_bouts(d, s), error = function(e) NULL); shiny::req(ph, b)
    shiny::tagList(shiny::strong(class = "small d-block mb-1", "Sleep in LD (fraction of the time), by day and night"), tbl(ph$by_condition, list(Mean = 3, SEM = 3)),
      shiny::strong(class = "small d-block mt-2 mb-1", "Minutes asleep and awake per day in LD"), tbl(b$lengths_and_ratio, list(sleep_min.Mean = 0, sleep_min.SEM = 1, activity_min.Mean = 0, activity_min.SEM = 1, activity_to_sleep.Mean = 2, activity_to_sleep.SEM = 2)),
      shiny::strong(class = "small d-block mt-2 mb-1", "Bout length (min) and number per day"), tbl(cbind(b$length, Bouts_per_day = b$number$Mean), list(Mean = 1, SEM = 1, Bouts_per_day = 1)),
      shiny::p(class = "small text-muted mt-2", "Bouts are counted within each fly and are not joined across neighbouring flies."))
  })
  output$dr_dam_t_period <- shiny::renderUI({
    p <- tryCatch(P(), error = function(e) conditionMessage(e))
    if (is.character(p)) return(shiny::div(class = "alert alert-warning small", p))
    shiny::tagList(shiny::strong(class = "small d-block mb-1", sprintf("Highest peaks of rhythmic flies (%d of %d)", nrow(p$peaks), length(unique(p$all$Fly)))),
      tbl(p$summary, list(Median_period = 2, Mean_period = 2, SEM_period = 2, N_of_rhythmic_flies = 0, Mean_Qp.act = 1, SEM_Qp.act = 1, Mean_Qp.sig = 1, Mean_Qp.act_Qp.sig = 2, SEM_Qp.act_Qp.sig = 2)))
  })
  # opening a tab shows its most useful plot
  shiny::observeEvent(input$dr_dam_tab, {
    k <- c("Sleep" = "sleep", "Actograms" = "actograms", "Circadian period" = "period")[input$dr_dam_tab]
    if (!is.na(k)) shiny::updateSelectInput(session, "dr_dam_srplot", selected = DAM_SR_TAB_DEFAULT[[k]])
  }, ignoreInit = TRUE)
  shiny::observeEvent(input$dr_act_tab, {
    k <- c("Daily activity" = "daily", "Activity profiles" = "profiles")[input$dr_act_tab]
    if (!is.na(k)) shiny::updateSelectInput(session, "dr_act_srplot", selected = DAM_SR_TAB_DEFAULT[[k]])
  }, ignoreInit = TRUE)

  # Excel / CSV: every table ShinyR-DAM offers
  sheets <- function(keep_empty = FALSE) {
    d <- D(); s <- S(); al <- dam_sr_alive_idx(d); fl <- d$flies; dead <- setdiff(seq_len(nrow(fl)), al); keep <- c("Monitor", "Channel", "Fly", "Condition")
    out <- list(Fly_Layout = fly_table(), Alive_flies = fl[al, keep], Dead_flies = fl[dead, keep], Daily_summary = dam_sr_general_summary(d), Activity_per_fly = dam_sr_summary_by_fly(d), Activity_by_day = dam_sr_by_date(d))
    ph <- tryCatch(dam_sr_day_night(d, "activity"), error = function(e) NULL); if (!is.null(ph)) out$Day_night_activity <- ph
    nd <- tryCatch(dam_sr_night_day_ratio(d), error = function(e) NULL); if (!is.null(nd)) out$Night_day_ratio <- nd$per_fly
    out$Activity_profile_LD <- tryCatch(dam_sr_activity_profile(d, input$dr_act_pw %||% 30), error = function(e) NULL)
    out$Sleep_profile_LD <- tryCatch(dam_sr_sleep_profile(d, s, input$dr_dam_sw %||% 30), error = function(e) NULL)
    sp <- tryCatch(dam_sr_sleep_phase(d, s), error = function(e) NULL); if (!is.null(sp)) { out$Sleep_day_night_per_fly <- sp$per_fly; out$Sleep_day_night_summary <- sp$by_condition }
    b <- tryCatch(dam_sr_bouts(d, s), error = function(e) NULL); if (!is.null(b)) { out$Bouts_per_fly <- b$per_fly; out$Bout_length <- b$length; out$Bout_number <- b$number }
    p <- tryCatch(P(), error = function(e) NULL); if (!is.null(p)) { out$Period_peaks <- p$peaks; out$Period_summary <- p$summary; out$Periodograms <- p$all }
    Filter(function(x) is.data.frame(x) && (keep_empty || nrow(x) > 0), out)
  }
  shiny::observeEvent(input$dr_dam_example, load_example()); shiny::observeEvent(input$dr_act_example, load_example())
  list(active = active, load = load, load_example = load_example, reset = reset, plot_view = plot_view, handoff = handoff, with_text = with_text, long = long, sheets = sheets,
       conditions = shiny::reactive(levels(D()$flies$Condition)), table = fly_table)
}
