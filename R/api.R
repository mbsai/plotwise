# Public R interface ----------------------------------------------------------------------
# The functions documented here are exported; everything else in the package is internal and
# may change. The Shiny application uses the same functions, so a result computed in R is the
# result the application shows. Objects are plain lists with an S3 class added
# (c("pw_<name>", "list")), so code that treats them as lists keeps working.

#' Plotwise: guided statistics and publication graphs
#'
#' A rule-guided statistics and graphing tool for students and researchers in biology and health
#' care. Plotwise asks what one experimental unit is, recommends an analysis with reasons and cited
#' rules, checks its assumptions, explains the result in plain language and draws
#' publication-quality graphs. Every analysis can be exported as an R script that reproduces it.
#' There is no artificial intelligence: all guidance comes from explicit rules with a cited source.
#'
#' The application is started with [run_app()]. The same engine can be used from R:
#'
#' * data: [pw_table()], [example_table()], [list_examples()], [validate_table()],
#'   [declare_design()], [aggregate_to_units()], [reshape_to_long()], [reshape_to_wide()];
#' * advice and analysis: [list_goals()], [advise()], [list_analyses()], [run_analysis()];
#' * graphs: [list_graphs()], [default_spec()], [build_plot()], [save_plot()];
#' * reproducibility: [analysis_record()], [write_record()];
#' * planning: [sample_size()], [list_sample_size_designs()].
#'
#' Start with `vignette("plotwise")`.
#' @keywords internal
"_PACKAGE"

TABLE_TYPE_IDS <- c("column", "xy", "grouped", "contingency", "survival", "nested", "dataset", "multivariable")

add_class <- function(x, cls) {
  class(x) <- unique(c(cls, "list"))
  x
}

stop_unknown <- function(what, value, choices, hint) {
  stop(sprintf("Unknown %s '%s'. Choose one of: %s. %s", what, value, paste(choices, collapse = ", "), hint), call. = FALSE)
}

# Tables ------------------------------------------------------------------------------------

#' Create a Plotwise data table
#'
#' Wraps a data frame in the layout Plotwise analyses use. The layouts mirror how data are usually
#' typed into a spreadsheet:
#'
#' * `"column"`: each column is a group, each row one value (columns may have different lengths;
#'   pad with `NA`);
#' * `"xy"`: first column X, the other columns Y (replicates or series);
#' * `"grouped"`: Factor 1, Factor 2, Value, and an optional fourth Subject column for repeated
#'   measures;
#' * `"contingency"`: first column the row labels, the other columns counts;
#' * `"survival"`: Time, Event (1 = event, 0 = censored) and an optional Group column;
#' * `"nested"`: Group, Unit (animal, culture, patient) and Value, several values per unit;
#' * `"dataset"`: one row per observation; `roles` names the outcome (or `time` and `event`) and
#'   the predictors;
#' * `"multivariable"`: one row per sample, one column per variable, an optional text column of
#'   group labels.
#'
#' Declaring what one value is (`unit`) matters: Plotwise analyses one value per experimental unit
#' and warns about pseudoreplication (Lazic et al. 2018).
#'
#' @param data A data frame (or something [as.data.frame()] accepts).
#' @param type The layout, one of the eight types above.
#' @param paired For `"column"` tables: are the rows matched (the same subject in every column)?
#' @param roles For `"dataset"` tables: a list with `outcome` (or `time` and `event`), `predictors`
#'   and optionally `id`, each giving column names.
#' @param reference For `"dataset"` tables: an optional named list of reference levels for
#'   categorical predictors, and the "event" level of a yes/no outcome.
#' @param unit What one value is (for example `"mouse"`); recorded as the experimental unit.
#'   For `"nested"` tables, the name of the unit in the second column.
#' @param subsample For `"nested"` tables (or column tables measured on sub-samples): what the
#'   repeated values within a unit are (for example `"cell"`).
#' @return An object of class `pw_table`: a list with `type`, `data`, `paired` and, where given,
#'   `roles`, `types`, `reference` and `design`.
#' @references Lazic SE, Clarke-Williams CJ, Munafo MR (2018). What exactly is 'N' in cell
#'   culture and animal experiments? PLOS Biology 16(4), e2005282.
#'   \doi{10.1371/journal.pbio.2005282}
#' @seealso [example_table()] for built-in examples; [validate_table()].
#' @examples
#' tb <- pw_table(data.frame(Control = c(4.1, 5.0, 4.6, 5.2),
#'                           Treated = c(6.3, 5.9, 7.1, 6.6)),
#'                type = "column", unit = "plant")
#' tb
#'
#' cells <- data.frame(Genotype = rep(c("WT", "KO"), each = 6),
#'                     Mouse = rep(paste("Mouse", 1:6), each = 2),
#'                     Length = c(51, 48, 55, 47, 50, 52, 41, 44, 40, 45, 43, 39))
#' pw_table(cells, "nested", unit = "mouse", subsample = "cell")
#' @export
pw_table <- function(data, type = TABLE_TYPE_IDS, paired = FALSE, roles = NULL, reference = NULL,
                     unit = NULL, subsample = NULL) {
  type <- match.arg(type)
  if (!is.data.frame(data)) data <- as.data.frame(data, check.names = FALSE, stringsAsFactors = FALSE)
  rownames(data) <- NULL
  tbl <- list(type = type, paired = isTRUE(paired), data = data)
  if (type == "dataset") {
    if (is.null(roles)) stop("A dataset table needs `roles`: the outcome (or time and event) and the predictors, ",
                             "for example roles = list(outcome = \"y\", predictors = c(\"a\", \"b\")).", call. = FALSE)
    miss <- setdiff(unlist(roles, use.names = FALSE), names(data))
    if (length(miss)) stop(sprintf("Column(s) named in `roles` not found in the data: %s.", paste(miss, collapse = ", ")), call. = FALSE)
    tbl$roles <- roles
    tbl$types <- lapply(profile_dataset(data), `[[`, "type")
    if (!is.null(reference)) tbl$reference <- reference
  }
  if (type == "xy" && ncol(data) > 2) tbl$replicates <- TRUE
  if (type == "nested") {
    tbl$design <- list(value = "subsample", unit_name = unit %||% "unit", sub_name = subsample %||% "measurement", declared = !is.null(unit))
  } else if (!is.null(unit)) {
    tbl <- declare_design(tbl, if (is.null(subsample)) "unit" else "subsample", unit_name = unit, sub_name = subsample)
  }
  as_pw_table(tbl)
}

as_pw_table <- function(tbl) add_class(tbl, "pw_table")

#' Built-in example datasets
#'
#' Plotwise ships with worked examples, most from R's own datasets with their published source.
#' `list_examples()` lists them; `example_table()` returns one as a [pw_table()].
#'
#' @param type Optional table type to filter by (see [pw_table()]).
#' @param id The example's identifier, from `list_examples()`.
#' @return `list_examples()`: a data frame with `id`, `type`, `label`, `field`, `goal` and
#'   `source`. `example_table()`: an object of class `pw_table`.
#' @examples
#' head(list_examples())
#' list_examples("survival")$id
#' example_table("plantgrowth")
#' @export
list_examples <- function(type = NULL) {
  ids <- names(EXAMPLES)
  out <- data.frame(id = ids,
                    type = vapply(EXAMPLES, function(e) e$type, ""),
                    label = vapply(EXAMPLES, function(e) e$label %||% "", ""),
                    field = vapply(EXAMPLES, function(e) e$field %||% "", ""),
                    goal = vapply(EXAMPLES, function(e) e$goal %||% NA_character_, ""),
                    source = vapply(EXAMPLES, function(e) e$source %||% "", ""),
                    row.names = NULL, stringsAsFactors = FALSE)
  if (!is.null(type)) out <- out[out$type %in% type, , drop = FALSE]
  rownames(out) <- NULL
  out
}

#' @rdname list_examples
#' @export
example_table <- function(id) {
  if (!is.character(id) || length(id) != 1 || !id %in% names(EXAMPLES))
    stop_unknown("example", paste(id, collapse = ","), names(EXAMPLES), "See list_examples().")
  as_pw_table(example_table_impl(id))
}

#' @export
print.pw_table <- function(x, ...) {
  tt <- TABLE_TYPES[[x$type]]
  cat(sprintf("<Plotwise %s table> %d rows x %d columns%s\n", tt$label %||% x$type, nrow(x$data), ncol(x$data),
              if (isTRUE(x$paired)) ", paired rows" else ""))
  if (!is.null(x$example)) cat(sprintf("Example: %s\n", EXAMPLES[[x$example]]$label %||% x$example))
  d <- table_design(x)
  if (isTRUE(d$declared) || x$type == "nested")
    cat(if (d$value == "subsample") sprintf("Design: several %s per %s\n", plural_word(2, d$sub_name), d$unit_name)
        else sprintf("Design: each value is one %s\n", d$unit_name))
  if (x$type == "dataset" && length(x$roles)) {
    r <- x$roles
    if (length(r$outcome) && nzchar(r$outcome)) cat(sprintf("Outcome: %s\n", r$outcome))
    if (length(r$time) && nzchar(r$time)) cat(sprintf("Time: %s; event: %s\n", r$time, r$event %||% ""))
    cat(sprintf("Predictors: %s\n", paste(r$predictors, collapse = ", ")))
  }
  print(utils::head(x$data, 6), row.names = FALSE)
  if (nrow(x$data) > 6) cat(sprintf("... %d more rows\n", nrow(x$data) - 6))
  pr <- tryCatch(validate_table(x), error = function(e) conditionMessage(e))
  if (length(pr)) cat(paste0("Problem: ", pr, collapse = "\n"), "\n", sep = "")
  invisible(x)
}

#' @export
summary.pw_table <- function(object, ...) {
  goals <- GOALS[[object$type]]
  structure(list(type = object$type, n_rows = nrow(object$data), n_cols = ncol(object$data),
                 design = table_design(object), problems = tryCatch(validate_table(object), error = function(e) conditionMessage(e)),
                 goals = goals), class = "summary.pw_table")
}

#' @export
print.summary.pw_table <- function(x, ...) {
  cat(sprintf("Plotwise %s table: %d rows x %d columns\n", TABLE_TYPES[[x$type]]$label %||% x$type, x$n_rows, x$n_cols))
  cat(if (length(x$problems)) paste0("Problems:\n", paste0("  - ", x$problems, collapse = "\n"), "\n") else "No problems found.\n")
  cat("Goals for advise():\n", paste0("  ", format(unname(x$goals)), "  ", names(x$goals), collapse = "\n"), "\n", sep = "")
  invisible(x)
}

#' @rdname plot.pw_result
#' @export
plot.pw_table <- function(x, y, ...) build_plot(x, list(...))

# Advice ------------------------------------------------------------------------------------

#' Goals and analyses available for a table type
#'
#' `list_goals()` gives the questions [advise()] can answer for a table type. `list_analyses()`
#' gives the analyses [run_analysis()] can run.
#'
#' @param type A table type (see [pw_table()]); a `pw_table` is also accepted. `NULL` lists every
#'   analysis.
#' @return `list_goals()`: a data frame with `goal` (the identifier to pass to [advise()]) and
#'   `question`. `list_analyses()`: a data frame with `test` (the identifier to pass to
#'   [run_analysis()]), `label` and `type`.
#' @examples
#' list_goals("column")
#' head(list_analyses("column"))
#' nrow(list_analyses())
#' @export
list_goals <- function(type) {
  if (inherits(type, "pw_table")) type <- type$type
  if (!type %in% names(GOALS)) stop_unknown("table type", type, names(GOALS), "")
  g <- GOALS[[type]]
  data.frame(goal = unname(g), question = names(g), row.names = NULL, stringsAsFactors = FALSE)
}

#' @rdname list_goals
#' @export
list_analyses <- function(type = NULL) {
  if (inherits(type, "pw_table")) type <- type$type
  if (is.null(type)) {
    ids <- names(TESTS)
    return(data.frame(test = ids, label = vapply(TESTS[ids], `[[`, "", "label"),
                      type = vapply(TESTS[ids], `[[`, "", "family"), row.names = NULL, stringsAsFactors = FALSE))
  }
  if (!type %in% TABLE_TYPE_IDS) stop_unknown("table type", type, TABLE_TYPE_IDS, "")
  t <- tests_for_type(type)
  data.frame(test = unname(t), label = names(t), type = type, row.names = NULL, stringsAsFactors = FALSE)
}

#' Recommend an analysis
#'
#' Applies Plotwise's rules to the data: what one value is (independence), sample size, the
#' distribution of the residuals or differences, spread, and the type of outcome. It returns the
#' recommended analysis with the reasons, the traffic-light checks and alternatives. The rules
#' and their sources are listed in the application's Learn page and in the package's reference
#' list.
#'
#' @param tbl A `pw_table` (see [pw_table()]).
#' @param goal The question, from [list_goals()]. Defaults to the first goal for the table type.
#' @return An object of class `pw_advice`: a list with `test` (the recommended analysis, for
#'   [run_analysis()]), `label`, `reasons` (character), `checks` (data frame with `check`,
#'   `result`, `status` = `"ok"`, `"warn"` or `"bad"`, and `detail`) and `alternatives`.
#' @examples
#' tb <- example_table("plantgrowth")
#' a <- advise(tb, "compare")
#' a
#' a$test
#' @export
advise <- function(tbl, goal = NULL) {
  goal <- goal %||% unname(GOALS[[tbl$type]][1])
  if (!is.character(goal) || length(goal) != 1 || !goal %in% unlist(GOALS))
    stop_unknown("goal", paste(goal, collapse = ","), unname(GOALS[[tbl$type]]), "See list_goals().")
  a <- advise_impl(tbl, goal)
  a$goal <- goal
  a$label <- TESTS[[a$test]]$label %||% a$test
  add_class(a, "pw_advice")
}

STATUS_MARK <- c(ok = "[ok]  ", warn = "[!]   ", bad = "[x]   ", info = "[i]   ")

print_checks <- function(ch) {
  if (is.null(ch) || !nrow(ch)) return(invisible())
  cat("Checks:\n")
  for (i in seq_len(nrow(ch)))
    cat(sprintf("  %s%s: %s\n", STATUS_MARK[[ch$status[i]]] %||% "      ", ch$check[i], ch$result[i]))
}

#' @export
print.pw_advice <- function(x, ...) {
  cat(sprintf("Recommended: %s  (run_analysis(tbl, \"%s\"))\n", x$label, x$test))
  if (length(x$reasons)) cat("Why:\n", paste0("  - ", x$reasons, collapse = "\n"), "\n", sep = "")
  print_checks(x$checks)
  alt <- x$alternatives
  if (length(alt)) cat("Alternatives: ", paste(if (is.character(alt) && !is.null(names(alt))) names(alt) else alt, collapse = "; "), "\n", sep = "")
  invisible(x)
}

#' @export
summary.pw_advice <- function(object, ...) {
  structure(list(test = object$test, label = object$label, checks = object$checks), class = "summary.pw_advice")
}

#' @export
print.summary.pw_advice <- function(x, ...) {
  cat(sprintf("Recommended: %s\n", x$label))
  if (!is.null(x$checks)) print(x$checks[c("check", "status", "result")], row.names = FALSE)
  invisible(x)
}

# Analysis ----------------------------------------------------------------------------------

#' Run an analysis
#'
#' Runs one of the registered analyses ([list_analyses()]) on a table and returns the estimates,
#' tests, assumption checks and a plain-language summary. Values that come from the same
#' experimental unit are analysed one value per unit (nested tables) unless the mixed model is
#' chosen.
#'
#' @param tbl A `pw_table` (see [pw_table()]).
#' @param test The analysis identifier from [list_analyses()], or a `pw_advice` object (its
#'   recommended analysis is run).
#' @param opts A list of options. Common ones: `alpha` (significance level, default 0.05);
#'   `posthoc` (`"tukey"`, `"holm"`, `"dunnett"`, `"none"`) and `control_group` for ANOVA;
#'   `mu` (hypothetical value) for one-sample tests; `n_boot` for bootstrap analyses. Options that
#'   do not apply are ignored.
#' @return An object of class `pw_result`: a list with `test`, `label`, `summary` (sentences),
#'   `report` (a sentence for the Results section), `main` (data frame of the main test),
#'   `posthoc`, `descriptives`, `p`, `significant`, `effect`, `checks` and `extra`. The table and
#'   options are kept as attributes, for [plot()][plot.pw_result] and [analysis_record()].
#' @examples
#' tb <- example_table("plantgrowth")
#' res <- run_analysis(tb, "anova")
#' res
#' res$p
#' summary(res)
#'
#' # follow the advice
#' run_analysis(tb, advise(tb, "compare"))
#' @export
run_analysis <- function(tbl, test, opts = list()) {
  if (inherits(test, "pw_advice")) test <- test$test
  if (!is.character(test) || length(test) != 1 || !test %in% names(TESTS))
    stop_unknown("analysis", paste(test, collapse = ","), names(TESTS), "See list_analyses().")
  res <- run_analysis_impl(tbl, test, opts)
  attr(res, "table") <- tbl
  attr(res, "requested") <- test
  attr(res, "opts") <- opts
  add_class(res, "pw_result")
}

fmt_df <- function(d, digits = 4) {
  if (is.null(d) || !is.data.frame(d) || !nrow(d)) return(d)
  d[] <- lapply(d, function(v) if (is.numeric(v)) signif(v, digits) else v)
  d
}

#' @export
print.pw_result <- function(x, ...) {
  cat(sprintf("<Plotwise result> %s\n", x$label))
  if (length(x$summary)) cat(paste0("  ", x$summary, collapse = "\n"), "\n", sep = "")
  if (is.data.frame(x$main) && nrow(x$main)) { cat("\n"); print(fmt_df(x$main), row.names = FALSE) }
  if (!is.na(x$p)) cat(sprintf("\np = %s\n", fmt_p(x$p)))
  cat("Use summary() for descriptives, post-hoc tests and checks; plot() for the graph.\n")
  invisible(x)
}

#' @export
summary.pw_result <- function(object, ...) {
  structure(list(label = object$label, report = object$report, main = object$main, posthoc = object$posthoc,
                 descriptives = object$descriptives, checks = object$checks, p = object$p), class = "summary.pw_result")
}

#' @export
print.summary.pw_result <- function(x, ...) {
  cat(sprintf("%s\n", x$label))
  if (nzchar(x$report %||% "")) cat("\nReport:\n", strwrap(x$report, indent = 2, exdent = 2, prefix = "\n", initial = ""), "\n", sep = "")
  for (part in c("descriptives", "main", "posthoc")) {
    d <- x[[part]]
    if (is.data.frame(d) && nrow(d)) {
      cat(sprintf("\n%s:\n", c(descriptives = "Descriptive statistics", main = "Main test", posthoc = "Post-hoc comparisons")[[part]]))
      print(fmt_df(d), row.names = FALSE)
    }
  }
  if (!is.null(x$checks) && nrow(x$checks)) { cat("\n"); print_checks(x$checks) }
  invisible(x)
}

#' Draw the default graph for a result
#'
#' `plot()` on a `pw_result` draws the graph Plotwise shows for that analysis (with significance
#' brackets where the analysis gives them); `plot()` on a `pw_table` draws the table's default
#' graph. Settings in `...` override the defaults; see [default_spec()].
#'
#' @param x A `pw_result` (from [run_analysis()]) or a `pw_table`.
#' @param y Not used.
#' @param ... Graph settings, for example `graph_type = "box"`, `title = "Growth"`.
#' @return A `ggplot` object (draw it by printing it, save it with [save_plot()]).
#' @examples
#' res <- run_analysis(example_table("plantgrowth"), "anova")
#' p <- plot(res)
#' p <- plot(res, graph_type = "box", title = "Plant growth")
#' @export
plot.pw_result <- function(x, y, ...) {
  tbl <- attr(x, "table")
  if (is.null(tbl)) stop("This result has no table attached; use build_plot(tbl, spec, result).", call. = FALSE)
  spec <- list(...)
  if (is.null(spec$graph_type)) {
    g <- default_graph_for_test(attr(x, "requested") %||% x$test)
    allowed <- unname(GRAPH_TYPES[[tbl$type]])
    spec$graph_type <- if (g %in% allowed) g else allowed[1]
  }
  build_plot(tbl, spec, x)
}

# Record ------------------------------------------------------------------------------------

#' Reproducible record of an analysis
#'
#' Builds the full record of a run: a standalone R script that reproduces the result from the
#' embedded data with base R and established packages, the rule trail (which checks were made and
#' what was chosen), software versions, a Methods paragraph and a Results paragraph. The script
#' prints the p value and effect size so they can be compared with Plotwise's.
#'
#' @param x A `pw_result` from [run_analysis()]. (The application calls this function with the
#'   table, test, options and result as separate arguments; `test`, `opts` and `res` are only
#'   used in that form.)
#' @param test,opts,res Internal form; leave out when `x` is a `pw_result`.
#' @param advice Optional `pw_advice` from [advise()] at the time of the run, for the rule trail.
#' @return An object of class `pw_record`: a list with `script` (R code, one string), `data` (the
#'   data the script embeds), `versions`, `trail`, `methods`, `results`, `p` and `effect`.
#' @seealso [write_record()] to save the script and data.
#' @examples
#' tb <- example_table("plantgrowth")
#' res <- run_analysis(tb, "anova")
#' rec <- analysis_record(res, advice = advise(tb, "compare"))
#' rec
#' cat(rec$methods)
#' @export
analysis_record <- function(x, test = NULL, opts = list(), res = NULL, advice = NULL) {
  if (inherits(x, "pw_result")) {
    res <- x; tbl <- attr(x, "table")
    test <- attr(x, "requested") %||% x$test; opts <- attr(x, "opts") %||% list()
    if (is.null(tbl)) stop("This result has no table attached.", call. = FALSE)
  } else {
    tbl <- x
    if (is.null(test) || is.null(res)) stop("Pass a result from run_analysis().", call. = FALSE)
  }
  add_class(analysis_record_impl(tbl, test, opts, res, advice), "pw_record")
}

#' @export
print.pw_record <- function(x, ...) {
  cat("<Plotwise analysis record>\n")
  cat("\nMethods:\n", paste(strwrap(x$methods, indent = 2, exdent = 2), collapse = "\n"), "\n", sep = "")
  if (nzchar(x$results %||% "")) cat("\nResults:\n", paste(strwrap(x$results, indent = 2, exdent = 2), collapse = "\n"), "\n", sep = "")
  cat("\nSoftware: ", paste(sprintf("%s %s", x$versions$Software, x$versions$Version), collapse = ", "), "\n", sep = "")
  cat(sprintf("R script: %d lines (x$script); save it with write_record().\n", length(strsplit(x$script, "\n", fixed = TRUE)[[1]])))
  invisible(x)
}

#' Save an analysis record
#'
#' Writes the record's R script (`plotwise_analysis.R`), its data (`plotwise_data.csv`) and the
#' Methods and Results text (`plotwise_methods.txt`) to a folder. Running the script with
#' `Rscript` reproduces the analysis.
#'
#' @param record A `pw_record` from [analysis_record()].
#' @param dir The folder to write to (created if needed).
#' @return The paths of the files written, invisibly.
#' @examples
#' rec <- analysis_record(run_analysis(example_table("plantgrowth"), "anova"))
#' files <- write_record(rec, file.path(tempdir(), "plantgrowth"))
#' basename(files)
#' @export
write_record <- function(record, dir) {
  if (!inherits(record, "pw_record")) stop("`record` must come from analysis_record().", call. = FALSE)
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  f <- file.path(dir, c("plotwise_analysis.R", "plotwise_data.csv", "plotwise_methods.txt"))
  writeLines(record$script, f[1], useBytes = TRUE)
  utils::write.csv(record$data, f[2], row.names = FALSE)
  writeLines(c("Methods", "", record$methods, "", "Results", "", record$results %||% ""), f[3], useBytes = TRUE)
  invisible(f)
}

# Graphs ------------------------------------------------------------------------------------

#' Graph types available for a table type
#'
#' @param type A table type (see [pw_table()]) or a `pw_table`.
#' @return A data frame with `graph_type` (the value for `spec$graph_type` in [build_plot()]) and
#'   `label`.
#' @examples
#' list_graphs("column")
#' @export
list_graphs <- function(type) {
  if (inherits(type, "pw_table")) type <- type$type
  if (!type %in% names(GRAPH_TYPES)) stop_unknown("table type", type, names(GRAPH_TYPES), "")
  g <- GRAPH_TYPES[[type]]
  data.frame(graph_type = unname(g), label = names(g), row.names = NULL, stringsAsFactors = FALSE)
}

# Sample size -------------------------------------------------------------------------------

#' Sample size and power
#'
#' Calculates the sample size (or the power for a given sample size) for the designs of Wan Nor
#' Arifin's sample size calculator and a few more (one-way ANOVA, log-rank, the resource
#' equation). `list_sample_size_designs()` lists the designs and their inputs. Plotwise's
#' results are tested against Arifin's calculator for 46 cases.
#'
#' @param design The design identifier from `list_sample_size_designs()`.
#' @param ... The design's inputs by name (for example `sd = 10, diff = 5` for `"two_means"`).
#'   Inputs not given take the default shown by `list_sample_size_designs()`.
#' @param alpha Two-sided significance level.
#' @param power Target power (0 to 1).
#' @param conf Confidence level for designs that estimate with a given precision.
#' @param dropout Percentage of subjects expected to drop out or fail; the sample size is
#'   inflated by `1 / (1 - dropout / 100)`.
#' @param n For `solve = "power"`: the sample size available (per group where the design has
#'   groups).
#' @param solve `"n"` for the sample size, `"power"` for the power with `n` subjects.
#' @return An object of class `pw_sample_size`: a list with `groups` (n per group), `total`,
#'   `groups_drop` and `total_drop` (after dropout), `power` (when solving for power), `curve`
#'   (n against power) and `sentence` (a justification sentence).
#' @references Arifin WN (2013). Introduction to sample size calculation. Education in Medicine
#'   Journal 5(2), e89-e96.
#'
#'   Machin D, Campbell MJ, Tan SB, Tan SH (2009). Sample Size Tables for Clinical Studies,
#'   3rd ed. Wiley-Blackwell, Chichester.
#' @examples
#' sample_size("two_means", sd = 10, diff = 5)
#' sample_size("two_means", sd = 10, diff = 5, n = 40, solve = "power")$power
#' head(list_sample_size_designs())
#' @export
sample_size <- function(design, ..., alpha = 0.05, power = 0.8, conf = 0.95, dropout = 10, n = NULL,
                        solve = c("n", "power")) {
  solve <- match.arg(solve)
  if (!is.character(design) || length(design) != 1 || !design %in% names(SS_DESIGNS))
    stop_unknown("design", paste(design, collapse = ","), names(SS_DESIGNS), "See list_sample_size_designs().")
  d <- SS_DESIGNS[[design]]
  given <- list(...)
  ids <- vapply(d$inputs, `[[`, "", "id")
  bad <- setdiff(names(given), ids)
  if (length(bad)) stop(sprintf("Unknown input(s) for '%s': %s. Inputs: %s.", design, paste(bad, collapse = ", "), paste(ids, collapse = ", ")), call. = FALSE)
  p <- stats::setNames(lapply(d$inputs, function(inp) inp$value), ids)
  p[names(given)] <- given
  p <- c(p, list(alpha = alpha, power = power, conf = conf, dropout = dropout, n = n))
  if (solve == "power") {
    if (d$kind != "test" || is.null(d$nraw)) stop(sprintf("'%s' cannot be solved for power.", design), call. = FALSE)
    if (!isTRUE(n >= 2)) stop("Give the sample size available as `n` (at least 2).", call. = FALSE)
  }
  msg <- ss_check(design, p)
  if (!is.null(msg)) stop(msg, call. = FALSE)
  add_class(ss_calc(design, p, solve), "pw_sample_size")
}

#' @rdname sample_size
#' @export
list_sample_size_designs <- function() {
  do.call(rbind, lapply(names(SS_DESIGNS), function(id) {
    d <- SS_DESIGNS[[id]]
    inp <- vapply(d$inputs, function(i) sprintf("%s = %s", i$id, paste(format(i$value), collapse = ",")), "")
    data.frame(design = id, group = d$group, label = d$label, kind = d$kind, inputs = paste(inp, collapse = "; "),
               stringsAsFactors = FALSE)
  }))
}

#' @export
print.pw_sample_size <- function(x, ...) {
  cat(sprintf("<Plotwise sample size> %s\n", SS_DESIGNS[[x$id]]$label))
  g <- unlist(x$groups); gd <- unlist(x$groups_drop)
  print(data.frame(Group = names(g), n = unname(g), `With dropout` = unname(gd), check.names = FALSE), row.names = FALSE)
  if (!is.null(x$power)) cat(sprintf("Power with n = %s: %.1f%%\n", x$p$n, 100 * x$power))
  cat(paste(strwrap(x$sentence), collapse = "\n"), "\n", sep = "")
  invisible(x)
}
