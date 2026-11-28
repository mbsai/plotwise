# Integrity checks for data transformations, and "this needs a decision" topics.
#
# transform_check() compares a table before and after a cleaning step or a change of layout and
# reports what changed in scientific terms: rows, experimental units, measured values, missing
# cells, rows removed per group, and repeated observations of the same unit. The checks are
# Plotwise conventions (what a reviewer would want to know), not statistical tests.
#
# DECISION_TOPICS lists requests that look like data cleaning but change the analysis (removing
# outliers, averaging replicates, imputing missing values...). Plotwise does not do these as a
# cleaning step; it explains the decision and points to the part of the app that handles it.

ic_key <- function(d, cols) do.call(paste, c(lapply(d[cols], function(v) as.character(v)), sep = "\r"))
ic_plural <- function(n, word, words = paste0(word, "s")) sprintf("%s %s", format(n, big.mark = ","), if (n == 1) word else words)

#' Columns that look like groups: text/factor columns with 2-10 distinct values
ic_group_cols <- function(d, exclude = character()) {
  nm <- setdiff(names(d), exclude)
  nm[vapply(nm, function(c) { v <- d[[c]]; (is.character(v) || is.factor(v)) && length(unique(stats::na.omit(as.character(v)))) %in% 2:10 }, TRUE)]
}

#' Numeric values of some columns, missing values dropped (for "values kept" checks)
ic_values <- function(d, cols) {
  cols <- intersect(cols, names(d)); if (!length(cols)) return(numeric())
  v <- suppressWarnings(as.numeric(unlist(lapply(d[cols], function(x) if (is.numeric(x)) x else as.numeric(as.character(x))), use.names = FALSE)))
  sort(v[!is.na(v)])
}

#' Compare a table before and after a transformation.
#'
#' kind: "clean" (any cell-level change), "long" (wide to long), "wide" (long to wide).
#' id_cols: columns that identify the experimental unit (animal, patient, sample), if known.
#' value_cols / values_to: for "long", the stacked columns and the new value column.
#' values_from / names_from: for "wide", the spread value column and the column giving new names.
#' Returns list(table = data.frame(Check, Before, After, Status, Note), notes, status), where Status
#' is "ok", "info" or "warn" and status is the worst of them.
transform_check <- function(before, after, kind = c("clean", "long", "wide"), id_cols = NULL,
                            value_cols = NULL, values_to = NULL, values_from = NULL, names_from = NULL, names_to = NULL) {
  kind <- match.arg(kind)
  before <- as.data.frame(before, check.names = FALSE, stringsAsFactors = FALSE)
  after <- as.data.frame(after, check.names = FALSE, stringsAsFactors = FALSE)
  rows <- list(); notes <- character()
  add <- function(check, b, a, status, note = "")
    rows[[length(rows) + 1L]] <<- data.frame(Check = check, Before = as.character(b), After = as.character(a),
                                             Status = status, Note = note, stringsAsFactors = FALSE)
  nb <- nrow(before); na <- nrow(after)
  add("Rows", format(nb, big.mark = ","), format(na, big.mark = ","),
      if (kind == "clean" && na < nb) "warn" else "info",
      if (kind == "clean" && na < nb) sprintf("%s removed", ic_plural(nb - na, "row"))
      else if (kind == "long") "Expected: one row per unit and condition" else if (kind == "wide") "Expected: one row per unit" else "")
  add("Columns", ncol(before), ncol(after), "info")

  # experimental units
  ids <- intersect(id_cols %||% character(), intersect(names(before), names(after)))
  if (length(ids)) {
    kb <- unique(ic_key(before, ids)); ka <- unique(ic_key(after, ids))
    lost <- setdiff(kb, ka); new <- setdiff(ka, kb)
    add(sprintf("Units (%s)", paste(ids, collapse = " + ")), length(kb), length(ka),
        if (length(lost) || length(new)) "warn" else "ok",
        if (length(lost)) sprintf("%s no longer in the data", ic_plural(length(lost), "unit"))
        else if (length(new)) sprintf("%s not in the original data", ic_plural(length(new), "unit")) else "Every unit kept")
    if (na > length(ka) && length(ka) > 0)
      notes <- c(notes, sprintf("The %s rows are repeated observations of %s, not %s independent units. Analyses must treat them as repeated measurements of the same %s.",
                                format(na, big.mark = ","), ic_plural(length(ka), "unit"), format(na, big.mark = ","), paste(ids, collapse = " + ")))
  }

  # measured values
  if (kind == "long" && length(value_cols) && !is.null(values_to) && values_to %in% names(after)) {
    vb <- ic_values(before, value_cols); va <- ic_values(after, values_to)
    same <- length(vb) == length(va) && isTRUE(all.equal(vb, va))
    add("Measured values (non-missing)", format(length(vb), big.mark = ","), format(length(va), big.mark = ","),
        if (same) "ok" else "warn", if (same) "Every value kept, none changed" else "The stacked values differ from the original columns")
    mb <- sum(is.na(unlist(before[intersect(value_cols, names(before))]))); ma <- sum(is.na(after[[values_to]]))
    add("Missing measurements", mb, ma, if (mb == ma) "ok" else "warn")
    key <- intersect(c(ids, names_to), names(after))
    if (length(key) >= 2) {
      dup <- sum(duplicated(ic_key(after, key)))
      add(sprintf("Duplicate %s keys", paste(key, collapse = " × ")), "", dup, if (dup) "warn" else "ok",
          if (dup) "Some unit has two values for the same condition" else "One value per unit and condition")
    }
  } else if (kind == "wide" && !is.null(values_from) && values_from %in% names(before)) {
    newc <- setdiff(names(after), names(before))
    vb <- ic_values(before, values_from); va <- ic_values(after, newc)
    averaged <- as.integer(attr(after, "averaged") %||% 0L)
    same <- length(vb) == length(va) && isTRUE(all.equal(vb, va))
    add("Measured values (non-missing)", format(length(vb), big.mark = ","), format(length(va), big.mark = ","),
        if (same) "ok" else if (averaged > 0) "warn" else "info",
        if (same) "Every value kept, none changed"
        else if (averaged > 0) sprintf("%s of several values each were averaged into one", ic_plural(averaged, "cell"))
        else "Cells with no value in the long table are now empty")
    if (averaged > 0)
      notes <- c(notes, "Averaging several values into one cell decides what the experimental unit is. This is right for technical replicates of one sample; it is wrong if the values come from different animals, patients or cultures.")
  } else if (kind == "clean") {
    common <- intersect(names(before), names(after))
    if (nb == na && length(common)) {
      changed <- sum(vapply(common, function(c) { x <- as.character(before[[c]]); y <- as.character(after[[c]])
        sum(xor(is.na(x), is.na(y)) | (!is.na(x) & !is.na(y) & x != y)) }, 0))
      add("Cells changed", "", format(changed, big.mark = ","), if (changed) "info" else "ok")
    }
    num <- common[vapply(common, function(c) is.numeric(before[[c]]), TRUE)]
    if (length(num) && nb == na) {
      vb <- ic_values(before, num); va <- ic_values(after, num)
      same <- length(vb) == length(va) && isTRUE(all.equal(vb, va))
      add("Numeric values (non-missing)", format(length(vb), big.mark = ","), format(length(va), big.mark = ","), if (same) "ok" else "info",
          if (same) "Unchanged" else "Some numbers became missing or changed (e.g. codes such as -99 set to missing)")
    }
    mb <- sum(is.na(before[common])); ma <- sum(is.na(after[common]))
    add("Missing cells", format(mb, big.mark = ","), format(ma, big.mark = ","), if (ma > mb) "info" else "ok")
    gone <- setdiff(names(before), names(after))
    if (length(gone)) add("Columns removed", "", paste(gone, collapse = ", "), "info")
  }

  # rows removed per group (only when rows were dropped)
  if (kind == "clean" && na < nb) {
    for (g in utils::head(intersect(ic_group_cols(before, ids), names(after)), 2)) {
      tb <- table(as.character(before[[g]])); ta <- table(factor(as.character(after[[g]]), levels = names(tb)))
      lost <- as.integer(tb) - as.integer(ta)
      if (any(lost > 0)) {
        frac <- lost / as.integer(tb)
        add(sprintf("Rows removed by %s", g), paste(sprintf("%s %d", names(tb), as.integer(tb)), collapse = ", "),
            paste(sprintf("%s %d", names(tb), as.integer(ta)), collapse = ", "),
            if (max(frac) - min(frac) > 0.1) "warn" else "info",
            if (max(frac) - min(frac) > 0.1) "Rows were removed unevenly across groups: check this does not bias the comparison" else "")
      }
    }
  }
  tab <- do.call(rbind, rows)
  status <- if (any(tab$Status == "warn")) "warn" else "ok"
  list(table = tab, notes = notes, status = status)
}

#' One-line summary of a transform_check() result
transform_check_summary <- function(chk) {
  w <- chk$table[chk$table$Status == "warn", , drop = FALSE]
  if (!nrow(w)) return("Checks passed: no units or measured values were lost or changed unexpectedly.")
  paste("Check before using these data:", paste(sprintf("%s (%s)", w$Check, ifelse(nzchar(w$Note), w$Note, paste(w$Before, "→", w$After))), collapse = "; "))
}

# ---- requests that are analysis decisions, not cleaning ------------------------------------
# where: "advisor" (Analyze page / advisor), "design" (experimental unit / Nested table),
# "qpcr" (qPCR module), "batch" (batch module), "sensitivity" (robustness check), "none".
DECISION_TOPICS <- list(
  outliers = list(
    title = "Removing outliers",
    keywords = c("outlier", "remove outliers", "exclude outliers", "extreme values", "grubbs", "abnormal values"),
    why = "Removing values because they are extreme changes which data are analysed and can create or hide an effect. Plotwise does not delete outliers as a cleaning step.",
    instead = "Check the value against the lab notebook first: fix it if it is an entry error. If it is real, keep it and use 'Check robustness' on the result, which repeats the analysis without Tukey outliers and with a rank-based test so you can report both.",
    where = "sensitivity", refs = c("kirkwood")),
  replicates = list(
    title = "Averaging replicates",
    keywords = c("average replicates", "mean of replicates", "technical replicates", "average wells", "combine replicates", "pseudoreplication", "duplicates average"),
    why = "Whether replicates should be averaged depends on what they are. Technical replicates (the same sample measured again) are averaged; biological replicates (different animals, cultures or patients) are the units of analysis and must not be averaged.",
    instead = "Declare the experimental unit (Data page, 'What is one value?'), or use a Nested table: Plotwise then averages sub-samples per unit or fits a mixed model, and records the choice.",
    where = "design", refs = c("lazic2018", "hurlbert1984")),
  missing = list(
    title = "Handling missing data",
    keywords = c("impute", "imputation", "fill missing", "replace missing", "missing values", "handle missing", "na values"),
    why = "How missing values are handled is an analysis decision. Filling them in (with the mean, the value above, or zero) makes the data look more complete than they are and narrows confidence intervals.",
    instead = "Plotwise analyses complete cases and reports how many were left out. If more than about 10% of a variable is missing, report it and consider multiple imputation in specialised software; Plotwise does not impute.",
    where = "advisor", refs = c("sterne2009")),
  transform = list(
    title = "Log-transforming to fix assumptions",
    keywords = c("log transform", "log-transform", "transform data", "make normal", "normalize distribution", "normalise distribution", "square root", "box-cox"),
    why = "A transformation changes the question: a test on log values compares geometric means (ratios), not arithmetic means. It should be chosen because of what the data are (concentrations, titres, fold changes), not to get a smaller p value.",
    instead = "Let the advisor check the data: it offers log-scale analyses where they fit (e.g. two-way ANOVA on log values), and the Distribution panel says when values look log-normal.",
    where = "advisor", refs = c("bland_altman1996")),
  normalise = list(
    title = "Normalising expression or batch data",
    keywords = c("normalize", "normalise", "normalization", "normalisation", "reference gene", "housekeeping", "batch effect", "batch correction", "delta ct", "ddct"),
    why = "Normalisation (to reference genes, to a control, or between batches) is part of the analysis model, and the wrong method changes the result.",
    instead = "Use the qPCR module for reference-gene normalisation (MIQE 2.0) or the Batch correction module for batch effects; both record the method used.",
    where = "qpcr", refs = c("vandesompele2002", "bustin2025")),
  select = list(
    title = "Selecting variables by p value",
    keywords = c("significant variables", "select variables", "variable selection", "univariate screening", "stepwise", "keep significant"),
    why = "Choosing predictors for a multivariable model because they were significant one at a time is unreliable: it misses confounded variables, keeps chance findings and makes the final p values and confidence intervals too optimistic.",
    instead = "Choose predictors from prior knowledge before looking at the outcome, keep the number of predictors in line with the number of events, and report any data-driven selection as exploratory.",
    where = "advisor", refs = c("harrell2015", "van_smeden2019")),
  significance = list(
    title = "Changing data to reach significance",
    keywords = c("make significant", "get significance", "p < 0.05", "remove samples to", "significant result"),
    why = "Removing samples, switching tests or transforming data until p falls below 0.05 makes the p value meaningless.",
    instead = "Decide the analysis before looking at the result. Plotwise records every analysis you run in the session and warns when several were tried on the same data.",
    where = "none", refs = c("wasserstein2016"))
)

#' Decision topics whose keywords match a free-text query (case-insensitive substring match)
decision_topics_match <- function(query) {
  q <- tolower(trimws(query %||% ""))
  if (nchar(q) < 3) return(character())
  names(Filter(function(t) any(vapply(t$keywords, function(k) grepl(k, q, fixed = TRUE) || grepl(q, k, fixed = TRUE), TRUE)), DECISION_TOPICS))
}

#' Plain-text where-to-go label for a decision topic
decision_where_label <- function(where) switch(where,
  advisor = "Open the advisor (Analyze page)", design = "Declare the experimental unit (Data page)",
  qpcr = "Open the qPCR module", batch = "Open Batch correction", sensitivity = "Run an analysis, then 'Check robustness'", "")

#' Quick Jump choices for the decision topics (ids "dec:<key>"); the label carries keywords so
#' typing "outlier", "impute" or "normalise" finds them.
decision_choices <- function() {
  stats::setNames(paste0("dec:", names(DECISION_TOPICS)),
                  vapply(DECISION_TOPICS, function(t) sprintf("%s: needs a decision (%s)", t$title, paste(utils::head(t$keywords, 3), collapse = ", ")), ""))
}
