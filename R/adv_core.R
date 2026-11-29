# Advanced analyses: shared engine (registry, roles, helpers). Shiny-free.
#
# Each method in ADV_METHODS declares the columns it needs (roles), its options, a run()
# function returning a standard result, an example dataset and its references. The module UI
# (R/app_advanced.R) is generic: it draws role pickers and options from this registry.
#
# Result of run(): list(title, summary = character(), tables = named list of data.frames,
#   plots = named list of ggplots, methods = character(1), refs = character(), notes = character())
# notes are cautions shown in amber; summary lines are the plain-language result.

ADV_METHODS <- list()

# Register an advanced method
adv_register <- function(id, label, family, roles = list(), options = list(), run, example = NULL,
                         refs = character(), pkgs = character(), help = "", needs_data = TRUE, workspace = NULL, icon = NULL) {
  ADV_METHODS[[id]] <<- list(id = id, label = label, family = family, roles = roles, options = options, run = run,
                             example = example, refs = refs, pkgs = pkgs, help = help, needs_data = needs_data, workspace = workspace, icon = icon)
  invisible(id)
}

ADV_FAMILIES <- c(pred = "Prediction models & validation", surv = "Survival: advanced",
                  long = "Repeated measures & longitudinal", miss = "Missing data",
                  omics = "Omics & multivariate classification", causal = "Observational studies (causal)", other = "Other designs",
                  mouse = "Mouse & rat experiments", zebrafish = "Zebrafish experiments", arrive = "Reporting (ARRIVE 2.0)")

# Families shown on the Animal models page instead of Advanced analyses (methods in R/animal.R)
ANIMAL_FAMILIES <- c("mouse", "zebrafish", "arrive")

# Lab mouse icon (inline SVG, follows the text colour). Font Awesome has no mouse animal.
mouse_icon <- function(class = NULL) shiny::HTML(sprintf(paste0(
  '<svg class="pw-org-svg%s" viewBox="0 0 24 24" width="1em" height="1em" aria-hidden="true" role="img" fill="none" stroke="currentColor" stroke-width="1.6" stroke-linecap="round">',
  '<circle cx="7" cy="8" r="2.6" fill="currentColor" fill-opacity="0.18"/><circle cx="11.5" cy="6.6" r="2.6" fill="currentColor" fill-opacity="0.18"/>',
  '<path d="M4.5 12.5c0-2.6 2.6-4.3 6-4.3 4.4 0 8 2.6 8 6.1 0 2.2-1.8 3.4-4.4 3.4H8.4c-2.4 0-3.9-2.1-3.9-5.2z" fill="currentColor" fill-opacity="0.18"/>',
  '<circle cx="7.4" cy="11.6" r="0.8" fill="currentColor" stroke="none"/><path d="M18.4 15.2c1.8.4 2.6 1.6 2.1 3.1-.4 1.3-1.9 1.8-3.4 1.4"/></svg>'),
  if (is.null(class)) "" else paste0(" ", class)))

# The organisms on the Model organisms start view. Each opens its own workspace: a list of its
# analyses (families) on the shared module page, or (Drosophila) its own page.
ANIMAL_ORGS <- list(
  mouse = list(label = "Mouse & rat", title = "Mouse & rat experimental assays", families = "mouse", accent = "amber", icon = function() mouse_icon(),
    desc = "Body weight over time, tumour growth (TGI, growth rate), glucose and insulin tolerance tests, rotarod, Morris water maze, elevated plus maze and open field.",
    cta = "Open the mouse & rat workspace"),
  zebrafish = list(label = "Zebrafish", title = "Zebrafish experimental assays", families = "zebrafish", accent = "teal", icon = function() shiny::icon("fish"),
    desc = "Embryo toxicity (LC50 / EC50, OECD TG 236), survival, hatching and malformation rates, larval light-dark locomotion, heart rate and body length.",
    cta = "Open the zebrafish workspace"),
  drosophila = list(label = "Drosophila", page = "drosophila", accent = "violet", icon = function() fly_icon(),
    desc = "Lifespan and stress survival, sleep and circadian rhythms (DAM), climbing, feeding and behaviour, metabolism, neurological assays, development, fecundity and crosses.",
    cta = "Open the Drosophila workspace"),
  arrive = list(label = "Report: ARRIVE 2.0", title = "ARRIVE 2.0 reporting checklist", families = "arrive", accent = "indigo", icon = function() shiny::icon("clipboard-check"),
    desc = "The Essential 10 items every animal study should report. Fill them in, see what is missing, and get a draft methods paragraph.",
    cta = "Open the checklist"))

# Small fruit-fly icon (inline SVG, follows the text colour). Font Awesome has no fly.
fly_icon <- function(class = NULL) shiny::HTML(sprintf(paste0(
  '<svg class="pw-fly-icon%s" viewBox="0 0 24 24" width="1em" height="1em" aria-hidden="true" role="img" fill="none" stroke="currentColor" stroke-width="1.6" stroke-linecap="round">',
  '<ellipse cx="7.5" cy="9" rx="4.6" ry="2.3" transform="rotate(-35 7.5 9)" fill="currentColor" fill-opacity="0.18"/>',
  '<ellipse cx="16.5" cy="9" rx="4.6" ry="2.3" transform="rotate(35 16.5 9)" fill="currentColor" fill-opacity="0.18"/>',
  '<circle cx="12" cy="6.2" r="1.9" fill="currentColor"/><ellipse cx="12" cy="13.5" rx="2.6" ry="5.2" fill="currentColor"/>',
  '<path d="M9.6 11.5 6 10.5M9.5 14 5.5 15.5M10 16.5 7 20M14.4 11.5 18 10.5M14.5 14 18.5 15.5M14 16.5 17 20"/></svg>'),
  if (is.null(class)) "" else paste0(" ", class)))

# Role and option constructors
role <- function(id, label, type = c("any", "num", "cat", "binary", "multi", "multi_num"), required = TRUE, help = NULL)
  list(id = id, label = label, type = match.arg(type), required = required, help = help)
opt_select <- function(id, label, choices, value = choices[[1]], help = NULL) list(id = id, label = label, kind = "select", choices = choices, value = value, help = help)
opt_num <- function(id, label, value, min = NA, max = NA, step = NA, help = NULL) list(id = id, label = label, kind = "numeric", value = value, min = min, max = max, step = step, help = help)
opt_text <- function(id, label, value = "", help = NULL) list(id = id, label = label, kind = "text", value = value, help = help)
opt_check <- function(id, label, value = FALSE, help = NULL) list(id = id, label = label, kind = "check", value = value, help = help)

# Default option values of a method, overridden by `opts`
adv_opts <- function(method, opts = list()) {
  def <- stats::setNames(lapply(ADV_METHODS[[method]]$options, `[[`, "value"), vapply(ADV_METHODS[[method]]$options, `[[`, "", "id"))
  utils::modifyList(def, Filter(Negate(is.null), opts))
}

# Stop with an install instruction when an optional package is missing
adv_need <- function(pkg, bioc = FALSE) {
  if (!requireNamespace(pkg, quietly = TRUE))
    stop(sprintf("This analysis needs the R package '%s', which is not installed. Install it in R with %s, then restart Plotwise.", pkg,
                 if (bioc) sprintf("BiocManager::install(\"%s\")", pkg) else sprintf("install.packages(\"%s\")", pkg)), call. = FALSE)
  invisible(TRUE)
}
adv_has <- function(pkg) requireNamespace(pkg, quietly = TRUE)

# Missing optional packages for a method (for the UI)
adv_missing_pkgs <- function(method) { p <- ADV_METHODS[[method]]$pkgs; p[!vapply(p, adv_has, TRUE)] }

# Run a registered method with role assignments and options; checks required roles first
run_adv <- function(method, data, roles = list(), opts = list()) {
  m <- ADV_METHODS[[method]]; if (is.null(m)) stop("Unknown analysis: ", method, call. = FALSE)
  if (m$needs_data) {
    data <- as.data.frame(data, check.names = FALSE, stringsAsFactors = FALSE)
    for (r in m$roles) {
      v <- roles[[r$id]]
      if (r$required && (is.null(v) || !length(v) || all(!nzchar(v)))) stop(sprintf("Choose the column(s) for '%s'.", r$label), call. = FALSE)
      if (length(v) && !all(v[nzchar(v)] %in% names(data))) stop(sprintf("Column not found for '%s': %s", r$label, paste(setdiff(v, names(data)), collapse = ", ")), call. = FALSE)
    }
  }
  cg <- if (m$needs_data && any(vapply(m$roles, function(r) r$id == "group" && r$type == "cat", TRUE))) combine_group_role(data, roles) else NULL
  if (!is.null(cg)) { data <- cg$data; roles <- cg$roles }
  res <- m$run(data, roles, adv_opts(method, opts))
  if (!is.null(cg$note)) { res$notes <- c(cg$note, res$notes); if (!is.null(res$methods)) res$methods <- paste(res$methods, cg$note) }
  res$method <- method; res$label <- res$label %||% m$label
  res$refs <- unique(c(m$refs, res$refs))
  res$notes <- res$notes %||% character()
  res$summary <- gsub("= < ", "< ", res$summary, fixed = TRUE)   # "p = < 0.0001" reads "p < 0.0001"
  res
}

# ---- data helpers -------------------------------------------------------------------------

adv_num <- function(v) if (is.numeric(v)) v else suppressWarnings(as.numeric(as.character(v)))
adv_fac <- function(v, ref = NULL) { f <- factor(as.character(v)); if (!is.null(ref) && ref %in% levels(f)) f <- stats::relevel(f, ref); f }

# 0/1 coding of a binary column; `event` = the value that counts as 1 (default: the second level / 1 / yes)
adv_binary <- function(v, event = NULL) {
  if (is.logical(v)) return(as.integer(v))
  x <- as.character(v); u <- sort(unique(stats::na.omit(x)))
  if (length(u) > 2) stop(sprintf("The outcome must have two values; found %d (%s).", length(u), paste(utils::head(u, 5), collapse = ", ")), call. = FALSE)
  if (is.null(event) || !nzchar(event)) {
    yes <- u[tolower(u) %in% c("1", "yes", "y", "true", "event", "dead", "died", "case", "positive", "pos")]
    event <- if (length(yes)) yes[1] else u[length(u)]
  }
  ifelse(is.na(x), NA_integer_, as.integer(x == event))
}

# Event coding for survival: numeric 0/1 kept; otherwise via adv_binary
adv_event <- function(v) { n <- adv_num(v); if (all(stats::na.omit(n) %in% c(0, 1))) as.integer(n) else adv_binary(v) }

# Predictor frame: numeric columns stay numeric, others become factors (first level = reference)
adv_predictors <- function(d, cols) {
  out <- lapply(cols, function(c) { v <- d[[c]]
    if (is.factor(v) || is.logical(v)) return(adv_fac(v))            # declared categories stay categories
    if (is.numeric(v)) return(v)
    n <- adv_num(v)                                                  # text: numbers only if (almost) all parse
    if (mean(!is.na(n[!is.na(v) & nzchar(trimws(as.character(v)))])) > 0.95 && length(unique(stats::na.omit(n))) > 2) n else adv_fac(v) })
  stats::setNames(as.data.frame(out, check.names = FALSE, stringsAsFactors = FALSE), cols)
}

# Complete cases with a note on how many rows were dropped
adv_complete <- function(d, what = "rows") {
  keep <- stats::complete.cases(d); n0 <- nrow(d)
  note <- if (any(!keep)) sprintf("%d of %d %s had a missing value in the variables used and were left out (complete-case analysis).", sum(!keep), n0, what) else character()
  list(data = d[keep, , drop = FALSE], note = note, dropped = sum(!keep))
}

# Back-quoted term for formulas
adv_q <- function(x) paste0("`", gsub("`", "", x), "`")

# Parse "a:b, c:d" into interaction terms that exist among the predictors
adv_interactions <- function(txt, preds) {
  if (is.null(txt) || !nzchar(trimws(txt))) return(character())
  parts <- trimws(strsplit(txt, "[,;]")[[1]]); parts <- parts[nzchar(parts)]
  out <- character()
  for (p in parts) { v <- trimws(strsplit(p, "[:*\u00d7x]")[[1]]); v <- v[nzchar(v)]
    if (length(v) == 2 && all(v %in% preds)) out <- c(out, paste(adv_q(v), collapse = ":"))
    else stop(sprintf("Interaction '%s' must name two of the chosen predictors, e.g. 'treatment:sex'.", p), call. = FALSE) }
  out
}

# Right-hand side: predictors (splines for chosen numeric ones) + interactions
adv_rhs <- function(preds, spline_vars = character(), df = 3, inter = character()) {
  terms <- vapply(preds, function(p) if (p %in% spline_vars) sprintf("splines::ns(%s, df = %d)", adv_q(p), as.integer(df)) else adv_q(p), "")
  paste(c(terms, inter), collapse = " + ")
}

# Number of model parameters (excluding intercept) for an events-per-parameter check
adv_n_params <- function(fit) length(stats::coef(fit)) - as.integer("(Intercept)" %in% names(stats::coef(fit)))

# Standard result
adv_result <- function(title, summary = character(), tables = list(), plots = list(), methods = "", refs = character(), notes = character(), ...)
  c(list(title = title, summary = summary, tables = Filter(Negate(is.null), tables), plots = Filter(Negate(is.null), plots),
         methods = methods, refs = refs, notes = notes), list(...))

# p value text
adv_p <- function(p) ifelse(is.na(p), "NA", ifelse(p < 0.0001, "< 0.0001", formatC(p, format = "f", digits = 4)))
adv_r <- function(x, d = 3) round(x, d)

# Software sentence for methods text
adv_software <- function(pkgs = character()) {
  pv <- vapply(pkgs, function(p) tryCatch(as.character(utils::packageVersion(p)), error = function(e) "?"), "")
  sprintf("Analyses were performed in Plotwise %s (R %s.%s%s).", pw_version(), R.version$major, R.version$minor,
          if (length(pkgs)) paste0("; ", paste(sprintf("%s %s", pkgs, pv), collapse = ", ")) else "")
}

# Base theme for module plots
adv_theme <- function(base = 12) ggplot2::theme_classic(base_size = base) + ggplot2::theme(legend.position = "top", plot.title = ggplot2::element_text(face = "bold", size = base))

# Seeded evaluation that restores the user's RNG state
adv_with_seed <- function(seed, expr) {
  old <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()) else NULL
  on.exit(if (is.null(old)) { if (exists(".Random.seed", envir = globalenv())) rm(".Random.seed", envir = globalenv()) } else assign(".Random.seed", old, envir = globalenv()))
  set.seed(seed); expr
}

# Methods families -> grouped choices for a select input
adv_choices <- function(families = NULL) {
  fam <- vapply(ADV_METHODS, `[[`, "", "family")
  keep <- if (is.null(families)) names(ADV_FAMILIES) else intersect(names(ADV_FAMILIES), families)
  out <- lapply(stats::setNames(keep, ADV_FAMILIES[keep]), function(f) { ids <- names(ADV_METHODS)[fam == f]
    stats::setNames(ids, vapply(ADV_METHODS[ids], `[[`, "", "label")) })
  Filter(length, out)
}

# Guess a role assignment from column names (used for examples and imported data)
adv_guess_roles <- function(method, d) {
  ex <- ADV_METHODS[[method]]$example
  if (!is.null(ex)) { e <- ex(); if (identical(names(e$data), names(d))) return(e$roles) }
  list()
}

# Every reference key the advanced analyses can cite (for docs/REFERENCES.md); kept in sync by a test
ADV_REFS_ALL <- c("harrell1996", "steyerberg2001", "vancalster2019", "heinze2018", "tibshirani1996", "friedman2010", "royston2006", "riley2020",
                  "sun1996", "firth1993", "heinze_schemper2002", "vickers2006", "pencina2008", "delong", "fisher_lin1999", "grambsch", "survival_pkg",
                  "dafni2011", "fine_gray1999", "putter2007", "austin2016", "heagerty2000", "blanche2013", "jmbayes2_pkg", "pinheiro_bates",
                  "vickers_altman2001", "liang_zeger1986", "halekoh2006", "bates2015", "vanbuuren2011", "sterne2009", "white_royston2009",
                  "austin2011", "austin_stuart2015", "schuirmann1987", "lakens2017", "dersimonian_laird1986", "higgins_thompson2002",
                  "viechtbauer2010", "imai2010", "westerhuis2008", "wold2001", "rohart2017", "trygg2002", "thevenot2015", "smyth2004",
                  "ritchie2015", "benjamini1995", "rosenbaum1983", "love2014", "robinson2010", "chen2016", "breiman2001", "wright_ziegler2017")
