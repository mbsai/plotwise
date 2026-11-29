# Describing a study (docs/STUDY_DESIGN_ENGINE.md, phase 2). Shiny-free.
# The user says what each column is: outcome (and its kind), factors, the experimental unit and
# any sub-units, what is repeated over time, blocks or batches, covariates. Plotwise guesses the
# roles from the column names and the data structure, the user confirms them, and Plotwise then
# states the design back in plain words and checks it for common mistakes. No analysis is chosen
# here; that is phase 3.

STUDY_ROLES <- c("Outcome" = "outcome", "Total for an outcome (x out of n)" = "total", "Event / status (with a time outcome)" = "event",
                 "Factor (group, treatment, genotype, sex)" = "factor", "Experimental unit (animal, vial, patient)" = "unit",
                 "Sub-unit (cell, fly, well within a unit)" = "subunit", "Repeated over (age, day, visit)" = "repeated",
                 "Block / batch (experiment day, cohort)" = "block", "Covariate (e.g. baseline value)" = "covariate", "Not used" = "ignore")
OUTCOME_KINDS <- c("Number (measurement)" = "number", "Count of events" = "count", "Yes / no" = "binary",
                   "x out of n (with a Total column)" = "x_of_n", "Score / ordered category" = "ordinal", "Time to event (with an Event column)" = "time_event")

# Words in column names (matched as whole words after splitting on non-letters, or on the
# name with spaces and punctuation removed).
STUDY_WORDS <- list(
  unit = c("vial", "vials", "cage", "mouse", "mice", "rat", "animal", "fish", "larva", "embryo", "patient", "subject", "participant",
           "culture", "flask", "dish", "tube", "bottle", "litter", "tank", "pot", "plant", "tree", "donor", "individual", "biorep",
           "replicate", "rep", "id", "animalid", "mouseid", "vialid", "subjectid", "patientid", "lot", "specimen", "colony"),
  subunit = c("cell", "cells", "field", "fov", "image", "slice", "section", "technical", "techrep", "read", "reading", "measurement", "fly", "flies", "neuron", "well", "spot", "trial"),
  repeated = c("age", "day", "days", "week", "weeks", "time", "timepoint", "visit", "session", "month", "months", "hour", "hours", "zt", "dpf", "hpf", "ael"),
  block = c("batch", "run", "experiment", "exp", "cohort", "block", "date", "round", "operator", "plate", "set", "replicateexperiment"),
  total = c("total", "n", "tested", "ntotal", "ntested", "fliestested", "nflies", "denominator", "trials"),
  event = c("event", "status", "dead", "death", "died", "censor", "censored"),
  success = c("passed", "climbed", "alive", "dead", "success", "successes", "events", "responders", "positive", "germinated", "hatched", "eclosed", "pupariated", "smurf"),
  covariate = c("baseline", "pre", "covariate", "initial", "start"))

name_words <- function(x) { w <- strsplit(tolower(x), "[^a-z0-9]+")[[1]]; c(w[nzchar(w)], norm_name(x)) }
has_word <- function(x, set) any(name_words(x) %in% set)

# One row per column: column, role, kind (outcomes only), partner (Total or Event column of an outcome).
study_roles_df <- function(column, role, kind = NA_character_, partner = NA_character_)
  data.frame(column = column, role = role, kind = kind, partner = partner, stringsAsFactors = FALSE)

# Guess the role of every column of a data frame.
guess_study <- function(d) {
  d <- as.data.frame(d, check.names = FALSE, stringsAsFactors = FALSE)
  nm <- names(d); prof <- profile_dataset(d); ty <- vapply(prof, `[[`, "", "type")
  nlev <- vapply(d, function(v) length(unique(stats::na.omit(trimws(as.character(v))))), 0L)
  role <- stats::setNames(rep("", length(nm)), nm); kind <- stats::setNames(rep(NA_character_, length(nm)), nm); partner <- kind
  free <- function() nm[role == ""]
  numeric_type <- stats::setNames(ty %in% c("number", "count", "binary", "ordinal"), nm)

  # experimental unit and sub-units: identifier-like columns; the one with fewer levels is the outer unit
  int_like <- function(c) { x <- suppressWarnings(as.numeric(as.character(d[[c]]))); all(is.na(x) | x == round(x)) }
  ids <- free()[vapply(free(), function(c) (has_word(c, STUDY_WORDS$unit) || has_word(c, STUDY_WORDS$subunit) || ty[[c]] == "id") &&
                                                nlev[[c]] > 1 && (!numeric_type[[c]] || ty[[c]] == "id" || int_like(c)), TRUE)]
  ids <- ids[!vapply(ids, function(c) has_word(c, STUDY_WORDS$repeated) || has_word(c, STUDY_WORDS$block), TRUE) | ty[ids] == "id"]
  if (length(ids)) {
    ids <- ids[order(nlev[ids])]
    role[ids[1]] <- if (has_word(ids[1], STUDY_WORDS$subunit) && !has_word(ids[1], STUDY_WORDS$unit) && length(ids) > 1) "subunit" else "unit"
    for (c in ids[-1]) {      # several values inside each unit: sub-units (their labels may restart in each unit)
      inside <- all(tapply(as.character(d[[c]]), as.character(d[[ids[1]]]), function(x) length(unique(x))) > 1)
      if (inside) role[c] <- "subunit"
    }
  }
  unit <- nm[role == "unit"][1]
  varies_within <- function(c) !is.na(unit) && any(tapply(as.character(d[[c]]), as.character(d[[unit]]), function(x) length(unique(x))) > 1)

  # an outcome counted out of a total; an event column with a time
  tot <- free()[vapply(free(), function(c) has_word(c, STUDY_WORDS$total) && ty[[c]] %in% c("number", "count"), TRUE)]
  if (length(tot)) {
    succ <- free()[vapply(free(), function(c) c != tot[1] && ty[[c]] %in% c("number", "count") && has_word(c, STUDY_WORDS$success), TRUE)]
    if (length(succ)) { role[succ[1]] <- "outcome"; kind[succ[1]] <- "x_of_n"; partner[succ[1]] <- tot[1]; role[tot[1]] <- "total" }
  }
  ev <- free()[vapply(free(), function(c) has_word(c, STUDY_WORDS$event) && ty[[c]] %in% c("binary", "number", "count") && nlev[[c]] <= 2, TRUE)]
  if (length(ev)) {
    tm <- free()[vapply(free(), function(c) c != ev[1] && ty[[c]] %in% c("number", "count") && has_word(c, c(STUDY_WORDS$repeated, "followup", "futime", "survival", "surv", "duration", "latency", "recovery")), TRUE)]
    if (length(tm)) { role[tm[1]] <- "outcome"; kind[tm[1]] <- "time_event"; partner[tm[1]] <- ev[1]; role[ev[1]] <- "event" }
  }
  # repeated over time: a time-like column that changes within a unit
  for (c in free()) if (!is.na(unit) && has_word(c, STUDY_WORDS$repeated) && nlev[[c]] >= 2 && nlev[[c]] <= 50 && varies_within(c)) { role[c] <- "repeated"; break }
  # blocks
  for (c in free()) if (has_word(c, STUDY_WORDS$block) && nlev[[c]] >= 2 && nlev[[c]] < nrow(d)) role[c] <- "block"
  # factors: categories with a few levels
  for (c in free()) if (ty[[c]] %in% c("category", "binary", "ordinal") && nlev[[c]] >= 2 && nlev[[c]] <= 12 && !(ty[[c]] == "ordinal" && numeric_type[[c]])) role[c] <- "factor"
  # covariates and outcomes among the remaining numbers
  nums <- free()[vapply(free(), function(c) numeric_type[[c]] && ty[[c]] != "id", TRUE)]
  found <- any(role == "outcome"); many <- length(nums) > 3
  for (c in nums) {
    if (has_word(c, STUDY_WORDS$covariate)) role[c] <- "covariate"
    else if (found) role[c] <- "ignore"                                   # an outcome is known: leave other numbers for the user
    else if (many && c != utils::tail(nums, 1)) role[c] <- "covariate"    # wide data: the last number is guessed as the outcome
    else { role[c] <- "outcome"; kind[c] <- switch(ty[[c]], count = "count", binary = "binary", ordinal = "ordinal", "number") }
  }
  role[role == ""] <- "ignore"
  out <- study_roles_df(nm, unname(role), unname(kind), unname(partner))
  attr(out, "unit_restart") <- guess_unit_restart(d, out)
  out
}

# Guess for a Plotwise table: the layout already says what some columns are (Nested: Group,
# Unit, Value; Grouped: two factors, Value, optional Subject; Survival: Time, Event, Group;
# Dataset: the chosen outcome, time and event). Name-based guesses fill in the rest.
guess_study_tbl <- function(tb) {
  d <- tb$data; g <- guess_study(d); nm <- names(d)
  set <- function(c, role, kind = NA_character_, partner = NA_character_) if (!is.na(c) && c %in% nm) {
    g$role[g$column == c] <<- role; g$kind[g$column == c] <<- kind; g$partner[g$column == c] <<- partner }
  restart <- attr(g, "unit_restart")
  switch(tb$type,
    nested = { set(nm[1], "factor"); set(nm[2], "unit"); set(nm[3], "outcome", "number") },
    grouped = { set(nm[1], "factor"); set(nm[2], "factor"); set(nm[3], "outcome", "number"); if (length(nm) >= 4) set(nm[4], "unit") },
    survival = { set(nm[1], "outcome", "time_event", nm[2]); set(nm[2], "event"); if (length(nm) >= 3) set(nm[3], "factor") },
    dataset = { r <- tb$roles
      if (length(r$time) && length(r$event) && nzchar(r$time %||% "")) { set(r$time, "outcome", "time_event", r$event); set(r$event, "event") }
      else if (length(r$outcome) && nzchar(r$outcome %||% "")) { k <- (tb$types %||% list())[[r$outcome]] %||% "number"
        set(r$outcome, "outcome", if (k %in% c("count", "binary", "ordinal")) k else "number") }
      if (length(r$id) && nzchar(r$id %||% "")) set(r$id, "unit")
      for (x in intersect(r$predictors %||% character(), nm)) {      # chosen predictors: categories are factors, numbers covariates
        k <- (tb$types %||% list())[[x]] %||% (if (is.numeric(d[[x]])) "number" else "category")
        set(x, if (k %in% c("number", "count")) "covariate" else "factor") } },
    NULL)
  # a factor that is time-like and changes within each unit is the repeated variable (e.g. Age in a growth study)
  u <- g$column[g$role == "unit"][1]
  if (!is.na(u) && !any(g$role == "repeated")) for (f in g$column[g$role == "factor"]) {
    if (has_word(f, STUDY_WORDS$repeated) && all(tapply(trimws(as.character(d[[f]])), trimws(as.character(d[[u]])), function(x) length(unique(x))) > 1)) { set(f, "repeated"); break }
  }
  attr(g, "unit_restart") <- if (identical(tb$type, "nested")) FALSE else guess_unit_restart(d, g) || isTRUE(restart)
  g
}

GROUP_LIKE_WORDS <- c("group", "genotype", "line", "strain", "sex", "gender", "diet", "treatment", "condition", "cross", "drug")

# Do unit labels restart in each group (V1, V2, V3 in Control and again V1, V2, V3 in Mutant)?
# Guessed TRUE when every factor that changes within a unit label is a group-like factor (a
# vial cannot change genotype); the user can say otherwise (a crossover: the same animal gets
# every treatment).
guess_unit_restart <- function(d, roles) {
  u <- roles$column[roles$role == "unit"][1]; if (is.na(u)) return(FALSE)
  fac <- roles$column[roles$role == "factor"]
  vary <- fac[vapply(fac, function(f) any(tapply(trimws(as.character(d[[f]])), trimws(as.character(d[[u]])), function(x) length(unique(x))) > 1), TRUE)]
  length(vary) > 0 && all(vapply(vary, function(f) has_word(f, GROUP_LIKE_WORDS), TRUE))
}

# The study description stored with a table: the role table plus what one unit is called.
new_study <- function(roles, unit_name = NULL, sub_name = NULL, unit_restart = attr(roles, "unit_restart") %||% FALSE) {
  force(unit_restart)
  u <- roles$column[roles$role == "unit"][1]; s <- roles$column[roles$role == "subunit"][1]
  attr(roles, "unit_restart") <- NULL
  list(roles = roles, unit_name = unit_name %||% (if (!is.na(u)) singular_name(u) else "row"),
       sub_name = sub_name %||% (if (!is.na(s)) singular_name(s) else NULL), unit_restart = isTRUE(unit_restart), declared = TRUE)
}

singular_name <- function(col) {
  w <- tolower(strsplit(col, "[^A-Za-z]+")[[1]]); w <- w[nzchar(w) & !w %in% c("id", "no", "number", "nr", "code")]
  if (!length(w)) return(tolower(col))
  x <- w[1]; if (x == "mice") "mouse" else if (x == "flies") "fly" else if (grepl("ies$", x)) sub("ies$", "y", x) else if (grepl("[^s]s$", x)) sub("s$", "", x) else x
}

cols_with <- function(st, r) st$roles$column[st$roles$role == r]

# ---- structure -------------------------------------------------------------------------------

# Counts that describe the design: units, groups (combinations of between-unit factors), what
# varies within units, repeated levels, sub-units, blocks.
study_structure <- function(d, st) {
  d <- as.data.frame(d, check.names = FALSE, stringsAsFactors = FALSE)
  ch <- function(c) trimws(as.character(d[[c]]))
  fac <- cols_with(st, "factor"); u <- cols_with(st, "unit")[1]; sub <- cols_with(st, "subunit")[1]
  rep_c <- cols_with(st, "repeated")[1]; blk <- cols_with(st, "block")
  unit_id <- if (!is.na(u)) ch(u) else as.character(seq_len(nrow(d)))
  if (!is.na(u) && isTRUE(st$unit_restart)) {          # V1 in Control is not V1 in Mutant: the unit is label + its group
    vary <- fac[vapply(fac, function(f) any(tapply(ch(f), unit_id, function(x) length(unique(x))) > 1), TRUE)]
    if (length(vary)) unit_id <- do.call(paste, c(list(unit_id), lapply(vary, ch), sep = " | "))
  }
  within <- vapply(fac, function(f) any(tapply(ch(f), unit_id, function(x) length(unique(x))) > 1), TRUE)
  partly <- vapply(fac, function(f) { k <- tapply(ch(f), unit_id, function(x) length(unique(x))); any(k > 1) && any(k == 1) }, TRUE)
  between <- fac[!within]
  cell <- if (length(between)) do.call(paste, c(lapply(between, ch), sep = " / ")) else rep("All", nrow(d))
  unit_cell <- tapply(cell, unit_id, function(x) x[1])
  per_cell <- table(factor(unit_cell, levels = unique(cell)))
  all_cells <- if (length(between)) prod(vapply(between, function(f) length(unique(ch(f))), 0L)) else 1L
  rows_per_unit <- as.integer(table(unit_id))
  list(n_rows = nrow(d), unit = u, unit_id = unit_id, n_units = length(unique(unit_id)), between = between, within = fac[within], partly_within = fac[partly],
       per_cell = per_cell, n_cells = length(per_cell), all_cells = all_cells, rows_per_unit = rows_per_unit,
       repeated = rep_c, n_repeated = if (!is.na(rep_c)) length(unique(ch(rep_c))) else 0L,
       repeated_per_unit = if (!is.na(rep_c)) as.integer(tapply(ch(rep_c), unit_id, function(x) length(unique(x)))) else integer(),
       sub = sub, sub_per_unit = if (!is.na(sub)) as.integer(tapply(ch(sub), unit_id, function(x) length(unique(x)))) else integer(),
       blocks = blk, n_blocks = vapply(blk, function(b) length(unique(ch(b))), 0L))
}

range_txt <- function(x) { x <- x[is.finite(x)]; if (!length(x)) "0" else if (min(x) == max(x)) as.character(min(x)) else sprintf("%d to %d", min(x), max(x)) }

# ---- plain-words read-back -------------------------------------------------------------------

describe_study <- function(d, st, s = study_structure(d, st)) {
  r <- st$roles; un <- st$unit_name %||% "unit"; uns <- plural_word(2, un)
  out <- character()
  oc <- r[r$role == "outcome", , drop = FALSE]
  if (nrow(oc)) for (i in seq_len(nrow(oc))) out <- c(out, sprintf("Outcome: %s", switch(oc$kind[i] %||% "number",
    x_of_n = sprintf("%s out of %s (a proportion: x out of n)", oc$column[i], oc$partner[i]),
    time_event = sprintf("time to event: %s, with %s saying whether the event happened", oc$column[i], oc$partner[i]),
    count = sprintf("%s (a count)", oc$column[i]), binary = sprintf("%s (yes / no)", oc$column[i]),
    ordinal = sprintf("%s (a score or ordered category)", oc$column[i]), sprintf("%s (a measurement)", oc$column[i]))))
  else out <- c(out, "No outcome chosen yet.")
  if (length(s$between)) out <- c(out, sprintf("Groups: %s (%d %s).", paste(s$between, collapse = " \u00d7 "), s$n_cells,
                                                if (length(s$between) == 1) plural_word(s$n_cells, "group") else plural_word(s$n_cells, "combination")))
  if (length(s$within)) out <- c(out, sprintf("Measured within each %s: %s (every %s gets more than one level).", un, paste(s$within, collapse = ", "), un))
  out <- c(out, if (is.na(s$unit)) sprintf("No experimental unit chosen: each of the %d rows is treated as an independent unit.", s$n_rows)
                else sprintf("Experimental unit: %s (%d %s; %s per group).", s$unit, s$n_units, uns, range_txt(as.integer(s$per_cell))))
  if (!is.na(s$repeated)) out <- c(out, if (is.na(s$unit)) sprintf("%s is marked as repeated, but no unit is chosen: choose the column that says which %s each row belongs to.", s$repeated, un)
                                        else sprintf("Each %s was measured at %s %s of %s (repeated measures).", un, range_txt(s$repeated_per_unit),
                                                     if (max(s$repeated_per_unit) == 1) "value" else "values", s$repeated))
  if (!is.na(s$sub)) out <- c(out, sprintf("Within each %s: %s %s (sub-units, not independent).", un, range_txt(s$sub_per_unit), plural_word(2, st$sub_name %||% "sub-unit")))
  else if (is.na(s$repeated) && !is.na(s$unit) && max(s$rows_per_unit) > 1 && !length(s$within))
    out <- c(out, sprintf("Several rows per %s (%s) and no time column: measurements of the same %s, not independent (averaged per %s, or a mixed model).", un, range_txt(s$rows_per_unit), un, un))
  if (length(s$blocks)) out <- c(out, sprintf("Blocks / batches: %s.", paste(sprintf("%s (%d)", s$blocks, s$n_blocks), collapse = ", ")))
  cv <- cols_with(st, "covariate"); if (length(cv)) out <- c(out, sprintf("Covariates: %s.", paste(cv, collapse = ", ")))
  out
}

# ---- design checks ---------------------------------------------------------------------------

study_checks <- function(d, st, s = study_structure(d, st)) {
  d <- as.data.frame(d, check.names = FALSE, stringsAsFactors = FALSE)
  un <- st$unit_name %||% "unit"; uns <- plural_word(2, un)
  ck <- list(); add <- function(check, status, detail) ck[[length(ck) + 1]] <<- data.frame(check = check, status = status, detail = detail, stringsAsFactors = FALSE)
  r <- st$roles; oc <- r[r$role == "outcome", , drop = FALSE]
  if (!nrow(oc)) add("Outcome", "bad", "Choose the column you measured (the outcome).")
  for (i in seq_len(nrow(oc))) {
    if (oc$kind[i] %in% c("x_of_n", "time_event") && (is.na(oc$partner[i]) || !oc$partner[i] %in% names(d)))
      add("Outcome", "bad", sprintf("'%s' needs its %s column.", oc$column[i], if (oc$kind[i] == "x_of_n") "Total" else "Event"))
    else if (oc$kind[i] == "x_of_n") {
      x <- suppressWarnings(as.numeric(d[[oc$column[i]]])); n <- suppressWarnings(as.numeric(d[[oc$partner[i]]]))
      bad <- sum(is.finite(x) & is.finite(n) & (x > n | x < 0 | n <= 0))
      add("Counts out of a total", if (bad) "bad" else "ok", if (bad) sprintf("%d row%s where %s is above %s, negative, or the total is 0.", bad, if (bad == 1) "" else "s", oc$column[i], oc$partner[i])
          else sprintf("%s is between 0 and %s in every row. Proportions are analysed with a binomial model, not as percentages (Warton & Hui 2011).", oc$column[i], oc$partner[i]))
    }
  }
  if (nrow(oc) > 1) add("Several outcomes", "warn", sprintf("%d outcomes: p values will be adjusted for multiple testing (Holm), or name one primary outcome.", nrow(oc)))
  if (is.na(s$unit) && !is.na(s$repeated)) add("Repeated without a unit", "bad", sprintf("%s is repeated, but without a unit column Plotwise cannot tell which rows belong to the same %s. Choose the unit (or set %s to Factor).", s$repeated, un, s$repeated))
  if (is.na(s$unit)) add("Experimental unit", "warn", "No unit chosen: each row is assumed to be a different, independently treated animal, vial, culture or patient. If rows repeat the same unit, choose its column (Lazic et al. 2018).")
  else {
    m <- if (length(s$per_cell)) min(s$per_cell) else 0
    add("Units per group", if (m < NESTED_MIN_UNITS) "bad" else if (m < 5) "warn" else "ok",
        sprintf("%s %s per group (smallest group: %d). %s", range_txt(as.integer(s$per_cell)), uns, m,
                if (m < NESTED_MIN_UNITS) sprintf("Fewer than %d %s in a group: results can only be descriptive.", NESTED_MIN_UNITS, uns)
                else if (m < 5) "Few units: effects will be estimated imprecisely." else "n counts units, not rows."))
  }
  if (length(s$partly_within)) add("Labelling", "bad", sprintf("%s changes within some %s but not others. If each %s has one %s, check the labels; if it really changes, every %s should have every level.",
                                                               paste(s$partly_within, collapse = ", "), uns, un, paste(s$partly_within, collapse = "/"), un))
  if (length(s$between) && s$n_cells < s$all_cells)
    add("Missing combinations", "warn", sprintf("Only %d of the %d combinations of %s have data: the interaction cannot be fully estimated.", s$n_cells, s$all_cells, paste(s$between, collapse = " \u00d7 ")))
  if (length(s$per_cell) > 1 && min(s$per_cell) > 0 && max(s$per_cell) / min(s$per_cell) > 2)
    add("Balance", "warn", sprintf("Group sizes differ a lot (%s %s): methods that cope with unequal groups are used.", range_txt(as.integer(s$per_cell)), uns))
  for (b in s$blocks) {
    bl <- trimws(as.character(d[[b]]))
    for (f in s$between) {
      fv <- trimws(as.character(d[[f]])); per <- tapply(fv, bl, function(x) length(unique(x)))
      if (length(per) > 1 && all(per == 1)) add("Batch confounded", "bad", sprintf("Each %s contains only one %s: the %s effect cannot be separated from batch differences. Spread every group over the batches in future experiments.", b, f, f))
      else if (any(per == 1) && length(unique(fv)) > 1) add("Batch balance", "warn", sprintf("Some %s values contain only one %s; batch and %s are partly mixed up.", b, f, f))
    }
  }
  if (!is.na(s$repeated) && length(s$repeated_per_unit) && length(unique(s$repeated_per_unit)) > 1)
    add("Repeated measures", "warn", sprintf("Not every %s was measured at every %s (%s): mixed models handle this; averaging over time would not.", un, s$repeated, range_txt(s$repeated_per_unit)))
  if (!length(ck)) return(data.frame(check = character(), status = character(), detail = character()))
  do.call(rbind, ck)
}

# ---- diagram ---------------------------------------------------------------------------------

# Levels of the design from the top (groups) down to what is measured, for a small diagram.
study_levels <- function(d, st, s = study_structure(d, st)) {
  un <- st$unit_name %||% "unit"
  oc <- st$roles[st$roles$role == "outcome", , drop = FALSE]
  lv <- list()
  if (length(s$between)) lv[[length(lv) + 1]] <- list(label = "Groups", text = sprintf("%s: %d", paste(s$between, collapse = " \u00d7 "), s$n_cells))
  if (length(s$blocks)) lv[[length(lv) + 1]] <- list(label = "Batches", text = paste(sprintf("%s: %d", s$blocks, s$n_blocks), collapse = "; "))
  lv[[length(lv) + 1]] <- list(label = "Unit", text = if (is.na(s$unit)) sprintf("each row (%d)", s$n_rows) else sprintf("%s: %d (%s per group)", un, s$n_units, range_txt(as.integer(s$per_cell))))
  if (!is.na(s$unit) && (length(s$within) || !is.na(s$repeated))) lv[[length(lv) + 1]] <- list(label = "Within each unit",
    text = paste(c(if (!is.na(s$repeated)) sprintf("%s: %s values", s$repeated, range_txt(s$repeated_per_unit)), if (length(s$within)) sprintf("%s (every level)", paste(s$within, collapse = ", "))), collapse = "; "))
  if (!is.na(s$sub)) lv[[length(lv) + 1]] <- list(label = "Sub-units", text = sprintf("%s: %s per %s", st$sub_name %||% s$sub, range_txt(s$sub_per_unit), un))
  lv[[length(lv) + 1]] <- list(label = "Measured", text = if (nrow(oc)) paste(ifelse(oc$kind == "x_of_n", sprintf("%s / %s", oc$column, oc$partner), oc$column), collapse = "; ") else "(choose the outcome)")
  lv
}
