# Table types -----------------------------------------------------------------
# A "table" is list(type, data = data.frame as the user entered it, paired = FALSE).
# Wide layouts mirror how biologists usually type data into a spreadsheet.

TABLE_TYPES <- list(
  column = list(
    label = "Column",
    icon = "\u2759\u2759\u2759",
    what = "Each column is a group; each row is one measurement.",
    example = "Plant height with three fertilisers; enzyme activity in control vs inhibitor",
    goals = "Compare groups (incl. Dunnett vs control), agreement (Bland-Altman, ICC), ROC, describe data"
  ),
  xy = list(
    label = "XY",
    icon = "\u2197",
    what = "First column is X (e.g. concentration, time, temperature); other columns are Y values.",
    example = "Absorbance vs concentration (calibration curve); growth over time",
    goals = "Correlation (Pearson, Spearman, Kendall), linear regression, dose-response curves (EC50)"
  ),
  grouped = list(
    label = "Grouped",
    icon = "\u2759\u2759 \u2759\u2759",
    what = "One row per measurement: Factor 1 (text), Factor 2 (text), Value, plus an optional 4th Subject column for repeated measures.",
    example = "Enzyme activity of two strains at three temperatures; mice weighed across diet \u00D7 day",
    goals = "Two-way ANOVA, two-way repeated-measures / mixed ANOVA"
  ),
  contingency = list(
    label = "Contingency",
    icon = "\u25a6",
    what = "Counts. Rows = groups (e.g. treated / untreated), columns = outcomes (e.g. yes / no).",
    example = "Seeds that germinated / did not, for treated vs untreated seed",
    goals = "Chi-square, Fisher's exact, McNemar, goodness-of-fit, trend, diagnostic 2\u00D72, Cohen's kappa"
  ),
  survival = list(
    label = "Survival",
    icon = "\u2510\u2510",
    what = "One row per subject or sample: Time, Event (1 = event happened, 0 = not yet / lost), optional Group.",
    example = "Days until death of insects on two diets; hours until material failure; patient survival",
    goals = "Kaplan-Meier curves, log-rank, RMST, hazard ratio, median follow-up"
  ),
  nested = list(
    label = "Nested",
    icon = "\u2237",
    what = "Several measurements from each experimental unit: one row per measurement with Group, Unit (e.g. animal, culture, lot) and Value.",
    example = "Neurite length of 30 cells from each of 4 mice per genotype; 3 wells per culture",
    goals = "Compare groups with one value per unit (no pseudoreplication), or a mixed model"
  ),
  dataset = list(
    label = "Dataset",
    icon = "\u25A4",
    what = "One row per observation, one column per variable (numbers and categories mixed). You choose the outcome and the predictors.",
    example = "Birth weight with mother's age, weight, smoking and hypertension; survival with covariates",
    goals = "Multiple linear, logistic, Cox, Poisson/negative-binomial & ordinal regression; compare two ROC curves"
  ),
  multivariable = list(
    label = "Multivariable",
    icon = "\u2637",
    what = "Each row is one sample or subject, each column a variable. An optional text column can hold group labels. Gene or protein lists with features in rows can be flipped on import.",
    example = "10 metabolites measured in 30 samples; items of a questionnaire",
    goals = "PCA, volcano & heatmaps, scale reliability (Cronbach's alpha)"
  )
)

# Sample datasets so a first-time user can explore immediately.
sample_table <- function(type) {
  set.seed(42)
  switch(type,
    column = list(type = "column", paired = FALSE, data = data.frame(
      Control = round(c(stats::rnorm(8, 100, 12), NA, NA), 1),
      `Drug A` = round(stats::rnorm(10, 124, 14), 1),
      `Drug B` = round(stats::rnorm(10, 104, 13), 1),
      check.names = FALSE
    )),
    grouped = list(type = "grouped", paired = FALSE, data = {
      g <- expand.grid(rep = 1:6, Diet = c("Chow", "High-fat"), Genotype = c("Wild-type", "Knockout"),
                       stringsAsFactors = FALSE)
      mu <- 25 + 6 * (g$Diet == "High-fat") + 1 * (g$Genotype == "Knockout") -
        5 * (g$Diet == "High-fat" & g$Genotype == "Knockout")
      data.frame(Genotype = g$Genotype, Diet = g$Diet, `Weight (g)` = round(stats::rnorm(nrow(g), mu, 2.2), 1),
                 check.names = FALSE)
    }),
    survival = list(type = "survival", paired = FALSE, data = {
      n <- 40
      grp <- rep(c("Placebo", "Drug"), each = n / 2)
      t_event <- stats::rexp(n, rate = ifelse(grp == "Drug", 1 / 30, 1 / 14))
      t_cens <- stats::runif(n, 6, 48)
      data.frame(`Months` = round(pmin(t_event, t_cens), 1), Event = as.integer(t_event <= t_cens),
                 Group = grp, check.names = FALSE)
    }),
    dose = list(type = "xy", paired = FALSE, replicates = TRUE, data = {
      conc <- c(0.001, 0.01, 0.1, 0.3, 1, 3, 10, 100)
      f <- function(x) 5 + 95 / (1 + 10^((log10(0.5) - log10(x)) * 1.2))
      data.frame(`Concentration (uM)` = conc, `Rep 1` = round(f(conc) + stats::rnorm(8, 0, 4), 1),
                 `Rep 2` = round(f(conc) + stats::rnorm(8, 0, 4), 1), `Rep 3` = round(f(conc) + stats::rnorm(8, 0, 4), 1),
                 check.names = FALSE)
    }),
    roc = list(type = "column", paired = FALSE, data = {
      h <- round(stats::rnorm(40, 2.1, 0.9), 2); dz <- round(stats::rnorm(35, 3.6, 1.1), 2)
      data.frame(`Healthy controls` = c(h, rep(NA, 0)), `Patients` = c(dz, rep(NA, 5)), check.names = FALSE)
    }),
    xy = list(type = "xy", paired = FALSE, data = {
      x <- c(1, 2, 4, 6, 8, 10, 12, 14, 16, 20)
      data.frame(`Age (weeks)` = x, `Weight (g)` = round(12 + 1.6 * x + stats::rnorm(10, 0, 2.2), 1),
                 check.names = FALSE)
    }),
    contingency = list(type = "contingency", paired = FALSE, data = data.frame(
      Group = c("Smoker", "Non-smoker"),
      Disease = c(32, 18),
      `No disease` = c(68, 132),
      check.names = FALSE
    )),
    nested = list(type = "nested", paired = FALSE,
      design = list(value = "subsample", unit_name = "mouse", sub_name = "cell", declared = TRUE), data = {
      geno <- rep(c("Wild-type", "Het", "Knockout"), each = 4)
      mice <- sprintf("%s mouse %d", c("WT", "Het", "KO")[match(geno, c("Wild-type", "Het", "Knockout"))], rep(1:4, 3))
      do.call(rbind, lapply(seq_along(mice), function(i) { n <- sample(8:14, 1); m <- 50 - 6 * (geno[i] == "Knockout") - 2 * (geno[i] == "Het") + stats::rnorm(1, 0, 4)
        stats::setNames(data.frame(geno[i], mice[i], round(stats::rnorm(n, m, 9), 1)), c("Genotype", "Mouse", "Neurite length (\u00B5m)")) }))
    }),
    dataset = { tb <- EXAMPLES$birthwt_reg$build(); tb },
    multivariable = list(type = "multivariable", paired = FALSE, data = {
      n <- 30
      grp <- rep(c("Healthy", "Diabetic", "Obese"), each = 10)
      shift <- rep(c(0, 1.4, 0.8), each = 10)
      data.frame(
        Group = grp,
        Glucose = round(90 + 25 * shift + stats::rnorm(n, 0, 8), 1),
        HbA1c = round(5.2 + 1.1 * shift + stats::rnorm(n, 0, 0.3), 2),
        BMI = round(22 + 4 * shift + stats::rnorm(n, 0, 2), 1),
        Insulin = round(8 + 5 * shift + stats::rnorm(n, 0, 2.5), 1),
        Triglycerides = round(110 + 40 * shift + stats::rnorm(n, 0, 20)),
        HDL = round(58 - 8 * shift + stats::rnorm(n, 0, 5)),
        check.names = FALSE
      )
    })
  )
}

empty_table <- function(type) {
  d <- switch(type,
    column = data.frame(`Group A` = rep(NA_real_, 10), `Group B` = rep(NA_real_, 10),
                        check.names = FALSE),
    xy = data.frame(X = rep(NA_real_, 10), Y = rep(NA_real_, 10)),
    contingency = data.frame(Group = c("Group 1", "Group 2"),
                             `Outcome 1` = c(NA_real_, NA_real_),
                             `Outcome 2` = c(NA_real_, NA_real_), check.names = FALSE),
    grouped = data.frame(`Factor 1` = rep("", 12), `Factor 2` = rep("", 12), Value = rep(NA_real_, 12),
                         check.names = FALSE),
    survival = data.frame(Time = rep(NA_real_, 12), Event = rep(NA_real_, 12), Group = rep("", 12)),
    nested = data.frame(Group = rep("", 12), Unit = rep("", 12), Value = rep(NA_real_, 12)),
    dataset = data.frame(Outcome = rep(NA_real_, 12), `Predictor 1` = rep(NA_real_, 12), `Predictor 2` = rep("", 12), check.names = FALSE),
    multivariable = data.frame(Group = rep("", 10), Var1 = rep(NA_real_, 10),
                               Var2 = rep(NA_real_, 10), Var3 = rep(NA_real_, 10))
  )
  out <- list(type = type, paired = FALSE, data = d)
  if (type == "dataset") { out$roles <- list(outcome = "Outcome", predictors = c("Predictor 1", "Predictor 2")); out$types <- list(Outcome = "number", `Predictor 1` = "number", `Predictor 2` = "category") }
  out
}

# Conversions -------------------------------------------------------------------

# Column table -> long data frame (group, value, subject). Blank cells dropped
# (for paired data, whole rows with any blank are dropped).
column_long <- function(tbl) {
  d <- tbl$data
  num <- vapply(d, function(v) suppressWarnings(as.numeric(v)), numeric(nrow(d)))
  if (is.null(dim(num))) num <- matrix(num, nrow = nrow(d))
  colnames(num) <- names(d)
  orig <- seq_len(nrow(num))                       # row of the user's table
  if (isTRUE(tbl$paired)) { keep <- stats::complete.cases(num); num <- num[keep, , drop = FALSE]; orig <- orig[keep] }
  long <- data.frame(
    subject = rep(seq_len(nrow(num)), times = ncol(num)),
    group = factor(rep(colnames(num), each = nrow(num)), levels = colnames(num)),
    value = as.vector(num),
    .row = rep(orig, times = ncol(num)),            # .row/.col: which table cell each value came from
    .col = rep(colnames(num), each = nrow(num)), check.names = FALSE
  )
  long <- long[!is.na(long$value), , drop = FALSE]
  # drop groups that are completely empty
  long$group <- droplevels(long$group)
  long
}

# XY table -> long (x, series, y)
xy_long <- function(tbl) {
  d <- tbl$data
  x <- suppressWarnings(as.numeric(d[[1]]))
  ys <- d[-1]
  out <- do.call(rbind, lapply(names(ys), function(nm) {
    data.frame(x = x, series = nm, y = suppressWarnings(as.numeric(ys[[nm]])),
               .row = seq_along(x), .col = nm, check.names = FALSE)
  }))
  out <- out[!is.na(out$x) & !is.na(out$y), , drop = FALSE]
  lv <- names(ys)
  if (isTRUE(tbl$replicates)) {  # all Y columns are replicates of one data set
    out$replicate <- out$series
    out$series <- lv <- "Response"
  }
  out$series <- factor(out$series, levels = lv)
  out
}

# Contingency table -> integer matrix with dimnames
contingency_matrix <- function(tbl) {
  d <- tbl$data
  labs <- as.character(d[[1]])
  m <- vapply(d[-1], function(v) suppressWarnings(as.numeric(v)), numeric(nrow(d)))
  if (is.null(dim(m))) m <- matrix(m, nrow = nrow(d))
  keep <- !is.na(labs) & labs != "" & rowSums(!is.na(m)) > 0
  m <- m[keep, , drop = FALSE]
  m[is.na(m)] <- 0
  dimnames(m) <- list(labs[keep], names(d)[-1])
  if (length(tbl$level_order)) m <- m[ord_levels(rownames(m), tbl$level_order), , drop = FALSE]
  m
}

# Multivariable -> list(numeric = data.frame, group = factor or NULL)
multivariable_split <- function(tbl) {
  d <- tbl$data
  is_num <- vapply(d, function(v) {
    v2 <- v[!is.na(v) & v != ""]
    length(v2) > 0 && all(!is.na(suppressWarnings(as.numeric(v2))))
  }, logical(1))
  numeric_df <- as.data.frame(lapply(d[is_num], function(v) suppressWarnings(as.numeric(v))),
                              check.names = FALSE)
  group <- NULL
  txt <- names(d)[!is_num]
  if (length(txt) >= 1) {
    g <- as.character(d[[txt[1]]])
    if (any(!is.na(g) & g != "")) group <- g
  }
  # wide tables (more variables than samples, e.g. genes): drop variables with missing values, not
  # whole samples; otherwise drop samples (rows) with a missing value
  dropped_vars <- character()
  if (ncol(numeric_df) > nrow(numeric_df)) {
    ok <- vapply(numeric_df, function(v) !anyNA(v), TRUE); dropped_vars <- names(numeric_df)[!ok]; numeric_df <- numeric_df[ok]
  }
  rows <- stats::complete.cases(numeric_df)
  if (!is.null(group)) rows <- rows & !is.na(group) & group != ""
  list(numeric = numeric_df[rows, , drop = FALSE],
       group = if (is.null(group)) NULL else factor(group[rows], levels = ord_levels(unique(group[rows]), tbl$level_order)),
       group_name = if (length(txt)) txt[1] else NULL, dropped_vars = dropped_vars)
}

# Grouped table (long) -> data.frame(A, B, value[, subject]) with factor names attached
grouped_long <- function(tbl) {
  d <- tbl$data
  a <- trimws(as.character(d[[1]])); b <- trimws(as.character(d[[2]]))
  v <- suppressWarnings(as.numeric(d[[3]]))
  keep <- !is.na(a) & a != "" & !is.na(b) & b != "" & !is.na(v)
  has_subj <- ncol(d) >= 4 && {
    sv <- trimws(as.character(d[[4]]))
    any(!is.na(sv[keep]) & sv[keep] != "")
  }
  if (has_subj) {
    sv <- trimws(as.character(d[[4]]))
    keep <- keep & !is.na(sv) & sv != ""
  }
  out <- data.frame(A = factor(a[keep], levels = ord_levels(unique(a[keep]), tbl$level_order)),
                    B = factor(b[keep], levels = unique(b[keep])), value = v[keep],
                    .row = which(keep), .col = names(d)[3], check.names = FALSE)
  if (has_subj) {
    svk <- trimws(as.character(d[[4]]))[keep]
    out$subject <- factor(svk, levels = unique(svk))
    attr(out, "subj_name") <- names(d)[4]
  }
  attr(out, "names_ab") <- names(d)[1:3]
  out
}

# Swap the two factors of a grouped table: what was along the X axis becomes the legend, and the other way round.
# The columns move with their names (so axis and legend titles follow); the saved order of the old X axis is dropped.
swap_grouped_factors <- function(tbl) {
  if (!identical(tbl$type, "grouped") || ncol(tbl$data) < 3L) stop("Swapping factors needs a grouped table with two factor columns and a value column.", call. = FALSE)
  d <- tbl$data; tbl$data <- d[, c(2L, 1L, seq_len(ncol(d))[-(1:2)]), drop = FALSE]; tbl$level_order <- NULL
  tbl
}

# Survival table -> data.frame(time, event, group)
survival_long <- function(tbl) {
  d <- tbl$data
  time <- suppressWarnings(as.numeric(d[[1]])); ev <- suppressWarnings(as.numeric(d[[2]]))
  grp <- if (ncol(d) >= 3) trimws(as.character(d[[3]])) else rep("All", nrow(d))
  grp[is.na(grp) | grp == ""] <- if (all(is.na(grp) | grp == "")) "All" else NA
  keep <- !is.na(time) & !is.na(ev) & !is.na(grp)
  out <- data.frame(time = time[keep], event = ev[keep], group = factor(grp[keep], levels = ord_levels(unique(grp[keep]), tbl$level_order)))
  attr(out, "time_name") <- names(d)[1]
  out
}

# Validation: returns a character vector of friendly problems (empty = OK) -------
#' Check a table for problems
#'
#' Returns the problems Plotwise would show before an analysis can run: too few values, missing
#' units, counts that are not whole numbers, survival events not coded 0/1, and so on.
#'
#' @param tbl A `pw_table` (see [pw_table()]).
#' @return A character vector of problems in plain words; empty when the table is ready.
#' @examples
#' validate_table(example_table("plantgrowth"))
#' validate_table(pw_table(data.frame(A = c(1, NA), B = c(2, 3)), "column"))
#' @export
validate_table <- function(tbl) {
  msgs <- character()
  switch(tbl$type,
    column = {
      long <- column_long(tbl)
      n <- table(long$group)
      if (length(n) == 0) msgs <- c(msgs, "Enter some numbers to get started.")
      if (any(n < 2)) msgs <- c(msgs, sprintf("Group '%s' has fewer than 2 values.",
                                               names(n)[n < 2]))
      if (any(duplicated(names(tbl$data)))) msgs <- c(msgs, "Two columns share the same name.")
    },
    xy = {
      l <- xy_long(tbl)
      if (nrow(l) < 3) msgs <- c(msgs, "Enter at least 3 X/Y pairs.")
    },
    contingency = {
      m <- contingency_matrix(tbl)
      if (nrow(m) < 1 || ncol(m) < 2) msgs <- c(msgs, "Need at least 1 row and 2 outcome columns.")
      if (any(m < 0) || any(m != round(m))) msgs <- c(msgs, "Contingency tables must contain whole-number counts, not percentages or means.")
    },
    grouped = {
      if (ncol(tbl$data) < 3) return("Need three columns: Factor 1, Factor 2, Value (plus an optional 4th Subject column for repeated measures).")
      l <- grouped_long(tbl)
      if (nlevels(l$A) < 2 || nlevels(l$B) < 2)
        msgs <- c(msgs, "Each factor needs at least 2 different levels (e.g. Factor 1: WT / KO; Factor 2: Control / Drug).")
      else {
        cells <- table(l$A, l$B)
        if (any(cells < 2)) msgs <- c(msgs, "Every combination of the two factors needs at least 2 values.")
      }
    },
    survival = {
      if (ncol(tbl$data) < 2) return("Need at least two columns: Time and Event.")
      l <- survival_long(tbl)
      if (nrow(l) < 3) msgs <- c(msgs, "Enter at least 3 subjects (Time and Event).")
      if (any(l$time < 0)) msgs <- c(msgs, "Times must be zero or positive.")
      if (any(!l$event %in% c(0, 1))) msgs <- c(msgs, "The Event column must contain only 1 (event happened) or 0 (censored).")
      else if (sum(l$event) < 1) msgs <- c(msgs, "No events (1s) yet: at least one event is needed to estimate survival.")
    },
    nested = {
      if (ncol(tbl$data) < 3) return("Need three columns: Group, Unit and Value.")
      l <- nested_long(tbl)
      vals <- is.finite(suppressWarnings(as.numeric(tbl$data[[3]]))); no_unit <- trimws(as.character(tbl$data[[2]])) %in% c("", NA)
      if (!nrow(l)) return(if (any(vals & no_unit)) "Fill in the Unit column: which animal, culture or sample each value came from." else "Enter some values to get started.")
      if (nlevels(l$group) < 1) msgs <- c(msgs, "Enter the group of each value.")
      miss_u <- sum(vals & no_unit)
      if (miss_u) msgs <- c(msgs, sprintf("%d value(s) have no Unit and are left out. Fill in which unit each value came from.", miss_u))
    },
    dataset = {
      r <- tbl$roles
      has_surv <- !is.null(r$time) && nzchar(r$time) && !is.null(r$event) && nzchar(r$event)
      has_out <- !is.null(r$outcome) && nzchar(r$outcome)
      if ((!has_out && !has_surv) || !length(r$predictors)) return("Choose the outcome (or Time + Event) and at least one predictor.")
      used <- unique(c(if (has_out) r$outcome, if (has_surv) c(r$time, r$event), r$predictors))
      miss <- setdiff(used, names(tbl$data))
      if (length(miss)) return(sprintf("Column(s) not found: %s.", paste(miss, collapse = ", ")))
      ok <- stats::complete.cases(tbl$data[used]) &
        Reduce(`&`, lapply(used, function(c) trimws(as.character(tbl$data[[c]])) != ""), TRUE)
      if (sum(ok) < length(r$predictors) + 3) msgs <- c(msgs, sprintf("Need at least %d complete rows for %d predictor(s).", length(r$predictors) + 3, length(r$predictors)))
    },
    multivariable = {
      s <- multivariable_split(tbl)
      if (ncol(s$numeric) < 2) msgs <- c(msgs, "Need at least 2 numeric variables.")
      if (nrow(s$numeric) < 3) msgs <- c(msgs, "Need at least 3 complete rows.")
    }
  )
  msgs
}

# Large tables -----------------------------------------------------------------------------------
GRID_PREVIEW_ROWS <- 200; GRID_PREVIEW_COLS <- 40
# Too large to edit cell by cell in the browser grid (shown as a read-only preview)
is_large_table <- function(d) !is.null(d) && (ncol(d) > 60 || as.numeric(nrow(d)) * ncol(d) > 50000)

# Rename table columns cleanly, keeping Dataset roles and types in sync
rename_table_cols <- function(tbl, new_names) {
  if (!is.list(tbl) || !is.data.frame(tbl$data) || length(new_names) != ncol(tbl$data)) return(tbl)
  old <- names(tbl$data)
  nm <- trimws(as.character(new_names))
  blank <- is.na(nm) | nm == ""
  if (any(blank)) nm[blank] <- paste0("Column ", which(blank))
  nm <- make.unique(nm, sep = " ")
  if (identical(nm, old)) return(tbl)
  map <- stats::setNames(nm, old)
  names(tbl$data) <- nm
  if (!is.null(tbl$types) && length(tbl$types)) {
    tn <- names(tbl$types)
    hit <- tn %in% names(map)
    names(tbl$types)[hit] <- unname(map[tn[hit]])
  }
  if (!is.null(tbl$roles) && is.list(tbl$roles)) {
    for (rk in intersect(c("outcome", "time", "event", "id", "predictors"), names(tbl$roles))) {
      rv <- tbl$roles[[rk]]
      if (!is.null(rv) && length(rv)) {
        hit <- rv %in% names(map)
        rv[hit] <- unname(map[rv[hit]])
        tbl$roles[[rk]] <- rv
      }
    }
  }
  tbl
}

# Insert (left/right) or remove a column at 1-based index `col`, syncing Dataset metadata
edit_table_cols <- function(tbl, op, col) {
  if (!is.list(tbl) || !is.data.frame(tbl$data) || length(col) != 1L || !is.finite(col)) {
    return(list(tbl = tbl, col = NA_integer_, changed = FALSE))
  }
  d <- tbl$data; nc <- ncol(d); idx <- as.integer(col)
  if (op %in% c("insert_left", "insert_right")) {
    if (idx < 1L || idx > nc) return(list(tbl = tbl, col = idx, changed = FALSE))
    base <- switch(tbl$type %||% "", column = "New group", xy = "Y", "New")
    nm <- utils::tail(make.unique(c(names(d), base), sep = " "), 1L)
    new_vec <- rep(NA_real_, nrow(d))
    pos <- if (identical(op, "insert_left")) idx else idx + 1L
    cols <- as.list(d)
    out <- if (pos == 1L) {
      c(stats::setNames(list(new_vec), nm), cols)
    } else if (pos > nc) {
      c(cols, stats::setNames(list(new_vec), nm))
    } else {
      c(cols[seq_len(pos - 1L)], stats::setNames(list(new_vec), nm), cols[pos:nc])
    }
    tbl$data <- as.data.frame(out, check.names = FALSE, stringsAsFactors = FALSE)
    rownames(tbl$data) <- rownames(d)
    if (!is.null(tbl$types) && is.list(tbl$types)) tbl$types[[nm]] <- "number"
    return(list(tbl = tbl, col = pos, changed = TRUE))
  }
  if (identical(op, "remove")) {
    if (nc <= 2L || idx < 1L || idx > nc) return(list(tbl = tbl, col = idx, changed = FALSE))
    drop_nm <- names(d)[idx]
    tbl$data <- d[, -idx, drop = FALSE]
    if (!is.null(tbl$types) && length(tbl$types)) {
      tbl$types <- tbl$types[setdiff(names(tbl$types), drop_nm)]
    }
    if (!is.null(tbl$roles) && is.list(tbl$roles)) {
      for (rk in intersect(c("outcome", "time", "event", "id", "predictors"), names(tbl$roles))) {
        rv <- tbl$roles[[rk]]
        if (!is.null(rv)) {
          left <- setdiff(rv, drop_nm)
          tbl$roles[[rk]] <- if (identical(rk, "predictors")) left else if (length(left)) left else NULL
        }
      }
    }
    return(list(tbl = tbl, col = min(idx, ncol(tbl$data)), changed = TRUE))
  }
  list(tbl = tbl, col = idx, changed = FALSE)
}
