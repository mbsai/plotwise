# Data assistant: tidy datasets with mixed column types ---------------------------------------
# A "dataset" is any table with one row per observation and one column per variable (as most
# spreadsheets and instrument exports are). Plotwise:
#   1. works out what each column is (number, count, yes/no, category, ordered category, date,
#      ID, free text),
#   2. finds cells that would otherwise be lost or misread ("n/a", decimal commas, "<0.1",
#      units typed into cells, spelling variants of the same category) and offers fixes that
#      are logged,
#   3. takes the roles the user gives (outcome, predictors, ID, time + event),
#   4. recommends an analysis from the types and roles, and builds the existing table type
#      for it, so the usual checks, graphs and analysis records apply.
# Nothing is dropped silently: every column and every changed or excluded cell is reported.

COLUMN_TYPES <- c(number = "Number", count = "Count", binary = "Two categories", category = "Category", ordinal = "Ordered category",
                  date = "Date", id = "ID", text = "Free text", empty = "Empty")

MISSING_WORDS <- c("", "na", "n/a", "n.a.", "nan", "null", "missing", "-", "--", "---", ".", "?", "not available", "not done", "#n/a", "#value!", "#div/0!",
                   "not stated", "not known", "unknown", "not recorded")
BELOW_LOD_WORDS <- c("nd", "n.d.", "not detected", "bdl", "<lod", "<loq", "bql", "below detection")
ORDERED_SETS <- list(
  c("none", "mild", "moderate", "severe"), c("low", "medium", "high"), c("low", "moderate", "high"), c("very low", "low", "medium", "high", "very high"),
  c("never", "rarely", "sometimes", "often", "always"), c("strongly disagree", "disagree", "neutral", "agree", "strongly agree"),
  c("poor", "fair", "good", "very good", "excellent"), c("small", "medium", "large"), c("absent", "present"),
  c("i", "ii", "iii", "iv"), c("grade 1", "grade 2", "grade 3", "grade 4"), c("stage i", "stage ii", "stage iii", "stage iv"),
  c("-", "+", "++", "+++"), c("negative", "weak", "moderate", "strong"))
ID_NAME <- "^(id|.*[ _.]id|subject|patient|participant|sample|animal|mouse|mice|rat|donor|case|code|specimen|plant|individual|record)( ?(no|nr|number|#|code))?$"
COUNT_NAME <- "(count|number|^n$|^n[ _]|cells|colonies|events|frequency|freq|cfu|seeds|eggs|offspring|visits|episodes)"
ORDINAL_NAME <- "(score|scale|grade|stage|likert|rank|rating|severity|level)"
CONTROL_LIKE <- "^(control|ctrl|ctl|placebo|vehicle|untreated|sham|mock|wild[ -]?type|wt|baseline|reference|ref|normal|healthy|no|none|negative|0|female|day 0|0 ?h|pre|before)$"

norm_txt <- function(v) tolower(gsub("\\s+", " ", trimws(as.character(v))))

# Parse numbers written in common lab ways. Returns list(value, kind) per cell where kind is
# "ok", "missing", "comma", "unit", "censored_lt", "censored_gt", "below_lod", "text".
parse_cells <- function(v) {
  s <- trimws(as.character(v)); s[is.na(s)] <- ""
  low <- tolower(s)
  kind <- rep("text", length(s)); val <- rep(NA_real_, length(s))
  plain <- suppressWarnings(as.numeric(s))
  ok <- !is.na(plain) & !grepl(",", s, fixed = TRUE)
  kind[ok] <- "ok"; val[ok] <- plain[ok]
  kind[!ok & low %in% MISSING_WORDS] <- "missing"
  kind[!ok & low %in% BELOW_LOD_WORDS] <- "below_lod"
  rest <- kind == "text"
  cm <- rest & grepl("^[-+]?[0-9]+,[0-9]+$", s)                         # 12,5  (decimal comma)
  val[cm] <- as.numeric(sub(",", ".", s[cm], fixed = TRUE)); kind[cm] <- "comma"
  th <- rest & !cm & grepl("^[-+]?[0-9]{1,3}(,[0-9]{3})+(\\.[0-9]+)?$", s)    # 1,234.5 (thousands separator)
  val[th] <- as.numeric(gsub(",", "", s[th], fixed = TRUE)); kind[th] <- "ok"
  rest <- kind == "text"
  ce <- rest & grepl("^(<|>|\u2264|\u2265|<=|>=)\\s*[-+]?[0-9]*[.,]?[0-9]+$", s)
  num <- suppressWarnings(as.numeric(sub(",", ".", gsub("^(<|>|\u2264|\u2265|<=|>=)\\s*", "", s[ce]), fixed = TRUE)))
  val[ce] <- num; kind[ce] <- ifelse(grepl("^(<|\u2264)", s[ce]), "censored_lt", "censored_gt")
  rest <- kind == "text"
  un <- rest & grepl("^[-+]?[0-9]*[.,]?[0-9]+\\s*(%|[a-zA-Z\u00b5\u03bc/]+[a-zA-Z0-9\u00b5\u03bc/^.]*)$", s)
  val[un] <- suppressWarnings(as.numeric(sub(",", ".", sub("^([-+]?[0-9]*[.,]?[0-9]+).*$", "\\1", s[un]), fixed = TRUE)))
  kind[un] <- "unit"
  list(value = val, kind = kind, text = s)
}

# Spelling variants: categories that differ only in case or spaces ("Male", "male ", "MALE")
case_variants <- function(s) {
  s <- trimws(as.character(s)); s <- s[!is.na(s) & s != ""]
  if (!length(s)) return(list())
  key <- tolower(gsub("\\s+", " ", s))
  sp <- split(s, key)
  Filter(function(x) length(unique(x)) > 1, lapply(sp, function(x) table(x)))
}

# Describe one column: its type, summary and problem cells
detect_column <- function(v, name) {
  n <- length(v)
  pc <- parse_cells(v)
  nonmiss <- pc$kind != "missing"
  nm <- sum(nonmiss)
  out <- list(name = name, n = n, missing = sum(!nonmiss), type = "empty", problems = list(), levels = NULL, order = NULL)
  if (!nm) return(out)
  numeric_like <- sum(pc$kind[nonmiss] %in% c("ok", "comma", "unit", "censored_lt", "censored_gt", "below_lod")) / nm
  dates <- if (numeric_like < 0.9) parse_dates(pc$text[nonmiss]) else NULL
  raw_txt <- pc$text[nonmiss]
  if (numeric_like >= 0.9 || (numeric_like >= 0.6 && sum(pc$kind == "ok") >= 5)) {
    x <- pc$value[nonmiss & pc$kind %in% c("ok", "comma", "unit")]
    u <- sort(unique(x))
    out$type <- if (length(u) == 2 && all(u %in% c(0, 1))) "binary"
      else if (length(u) >= 2 && all(x == round(x)) && length(u) <= 7 && all(u >= 0) && max(u) <= 10 && grepl(ORDINAL_NAME, tolower(name))) "ordinal"
      else if (length(x) && all(x == round(x)) && all(x >= 0) && grepl(COUNT_NAME, tolower(name))) "count"
      else if (grepl(ID_NAME, tolower(name)) && length(u) > 0.5 * length(x)) "id"
      else "number"
    if (out$type == "binary") out$levels <- c("0", "1")
    if (out$type == "ordinal") { out$levels <- as.character(u); out$order <- as.character(u) }
    if (out$type %in% c("number", "count")) out$range <- range(x)
  } else if (!is.null(dates) && mean(!is.na(dates)) >= 0.9) {
    out$type <- "date"; out$range <- range(dates, na.rm = TRUE)
  } else {
    key <- norm_txt(raw_txt); ul <- unique(key)
    ord <- Filter(function(set) all(ul %in% set) && length(ul) >= 2, ORDERED_SETS)
    out$type <- if (grepl(ID_NAME, tolower(name))) "id"
      else if (length(ord)) "ordinal"
      else if (length(ul) == 2) "binary"
      else if ((length(ul) > 20 && length(ul) > 0.5 * nm) || (length(ul) > 0.6 * nm && length(ul) > 4 && mean(nchar(ul)) > 10)) "text"
      else "category"
    lv <- unique(raw_txt[!duplicated(key)])
    out$levels <- lv
    if (out$type == "ordinal") { set <- ord[[1]]; out$order <- lv[order(match(norm_txt(lv), set))] }
  }
  # problems (only for columns where the cells should be numbers, or categories with variants)
  add <- function(kind, rows, example, explain, fix) out$problems[[length(out$problems) + 1]] <<-
    list(kind = kind, rows = rows, n = length(rows), example = example, explain = explain, fix = fix)
  if (out$type %in% c("number", "count", "binary", "ordinal") && numeric_like >= 0.6) {
    k <- pc$kind; ex <- function(kd) paste(utils::head(unique(pc$text[k == kd]), 3), collapse = ", ")
    if (any(k == "comma")) add("decimal_comma", which(k == "comma"), ex("comma"), "Decimal commas (e.g. 12,5) are read as text, so these values would be lost.", "Read the comma as a decimal point")
    if (any(k == "unit")) add("units", which(k == "unit"), ex("unit"), "Units typed into the cells (e.g. 5 mg) make the cells text.", "Keep the number, drop the unit (put the unit in the column name)")
    if (any(k %in% c("censored_lt", "censored_gt"))) add("censored", which(k %in% c("censored_lt", "censored_gt")), paste(ex("censored_lt"), ex("censored_gt")),
      "Values like <0.1 or >100 are outside the measurable range. They are not exact numbers; analysing them as exact would bias results. Replacing nondetects with half the limit is a rough convention that can bias spread when many values are censored (Helsel 2006).", "Treat as missing (or use half the limit for '<' values)")
    if (any(k == "below_lod")) add("below_lod", which(k == "below_lod"), ex("below_lod"), "'Not detected' entries are below the detection limit, not missing at random. Replacing nondetects with half the limit can bias spread when many values are below detection (Helsel 2006).", "Treat as missing (or enter half the detection limit)")
    xv <- pc$value[k == "ok"]; ux <- unique(xv)
    if (out$type == "number" && length(xv) >= 10 && length(ux) >= 3 && length(ux) <= 5 && all(ux == round(ux)) && !grepl(COUNT_NAME, tolower(name)))
      add("coded_category", integer(), paste(sort(ux), collapse = ", "),
          "Only a few whole-number values: these may be codes for categories (e.g. 1 = white, 2 = black, 3 = other). Codes must not be averaged.",
          "If they are codes, set the type to Category")
    if (any(k == "text")) add("text_in_numbers", which(k == "text"), ex("text"), "Text in a column of numbers cannot be analysed.", "Treat these cells as missing")
  }
  if (out$type %in% c("category", "binary", "ordinal") && numeric_like < 0.6) {
    cv <- case_variants(pc$text)
    best <- vapply(cv, function(t) names(sort(t, decreasing = TRUE))[1], "")
    if (length(cv)) add("case_variants", which(norm_txt(pc$text) %in% names(cv) & trimws(pc$text) != best[norm_txt(pc$text)]), paste(vapply(cv, function(t) paste(names(t), collapse = " / "), ""), collapse = "; "),
                        "The same category is spelled in different ways, so it would count as separate groups.", "Merge them (use the most common spelling)")
    if (out$type != "ordinal") {                      # one spelling per category (the most common), in order of appearance
      raw <- pc$text[nonmiss]; keys <- norm_txt(raw)
      out$levels <- vapply(unique(keys), function(k) names(sort(table(raw[keys == k]), decreasing = TRUE))[1], "", USE.NAMES = FALSE)
    }
  }
  wm <- which(pc$kind == "missing" & pc$text != "")
  if (length(wm)) add("missing_words", wm, paste(utils::head(unique(pc$text[wm]), 3), collapse = ", "), "Words meaning 'missing' were found.", "Treat as missing (blank)")
  out
}

parse_dates <- function(s) {
  s <- as.character(s)
  if (!length(s) || stats::median(nchar(s), na.rm = TRUE) > 30) return(NULL)            # free text, not dates
  s[!is.na(s) & nchar(s) > 40] <- NA                                                       # strptime fails on very long strings
  for (f in c("%Y-%m-%d", "%d/%m/%Y", "%d.%m.%Y", "%m/%d/%Y", "%Y/%m/%d", "%d-%m-%Y", "%d %b %Y", "%d-%b-%Y",
              "%d-%b-%y", "%d %b %y", "%d/%m/%y", "%d.%m.%y")) {
    d <- as.Date(s, format = f, optional = TRUE)
    y <- as.integer(format(d, "%Y"))
    if (mean(!is.na(d)) >= 0.9 && all(is.na(y) | (y >= 1900 & y <= 2100))) return(d)     # "12-Sep-23" is not year 23
  }
  NULL
}

# Profile every column of a data frame
profile_dataset <- function(d) {
  d <- as.data.frame(d, check.names = FALSE, stringsAsFactors = FALSE)
  cols <- lapply(names(d), function(nm) detect_column(d[[nm]], nm)); names(cols) <- names(d)
  cols
}

# Data frame of the profile, for display
profile_table <- function(prof) {
  do.call(rbind, lapply(prof, function(c) data.frame(
    Column = c$name, Type = COLUMN_TYPES[[c$type]], Missing = c$missing,
    Summary = switch(c$type, number = , count = sprintf("%s to %s", format(signif(c$range[1], 4)), format(signif(c$range[2], 4))),
                     date = sprintf("%s to %s", c$range[1], c$range[2]),
                     category = , binary = , ordinal = paste(utils::head(c$levels, 6), collapse = ", ") |> paste0(if (length(c$levels) > 6) ", \u2026" else ""),
                     id = sprintf("%d different", length(c$levels %||% NA)), ""),
    Problems = if (length(c$problems)) paste(vapply(c$problems, function(p) sprintf("%s (%d)", p$kind, p$n), ""), collapse = "; ") else "",
    check.names = FALSE, stringsAsFactors = FALSE)))
}

# Apply the chosen fixes. `fixes` is a data frame (column, kind, option); option for censored /
# below_lod is "missing" (default) or "half". Returns list(data, log).
apply_fixes <- function(d, prof, fixes) {
  d <- as.data.frame(d, check.names = FALSE, stringsAsFactors = FALSE)
  log <- data.frame(Column = character(), Change = character(), Cells = integer(), stringsAsFactors = FALSE)
  for (i in seq_len(nrow(fixes))) {
    col <- fixes$column[i]; kind <- fixes$kind[i]; opt <- fixes$option[i] %||% "missing"
    pr <- Filter(function(p) p$kind == kind, prof[[col]]$problems); if (!length(pr)) next
    rows <- pr[[1]]$rows; v <- d[[col]]; pc <- parse_cells(v)
    if (kind == "case_variants") {
      key <- norm_txt(v); best <- vapply(split(trimws(as.character(v)), key), function(x) names(sort(table(x), decreasing = TRUE))[1], "")
      d[[col]][rows] <- best[key[rows]]; msg <- "Spelling variants merged"
    } else {
      newv <- as.character(v)
      if (kind %in% c("decimal_comma", "units")) newv[rows] <- as.character(pc$value[rows])
      if (kind %in% c("missing_words", "text_in_numbers")) newv[rows] <- NA
      if (kind %in% c("censored", "below_lod")) newv[rows] <- if (opt == "half" && kind == "censored") ifelse(pc$kind[rows] == "censored_lt", as.character(pc$value[rows] / 2), NA) else NA
      d[[col]] <- newv
      msg <- switch(kind, decimal_comma = "Decimal commas read as points", units = "Units removed from cells", missing_words = "Missing-value words set to missing",
                    text_in_numbers = "Text cells set to missing", censored = if (opt == "half") "'<' values replaced by half the limit; '>' values set to missing" else "Out-of-range values (<, >) set to missing",
                    below_lod = "'Not detected' set to missing")
    }
    log <- rbind(log, data.frame(Column = col, Change = msg, Cells = length(rows), stringsAsFactors = FALSE))
  }
  # columns that are now numeric become numbers
  for (nm in names(d)) { pcv <- parse_cells(d[[nm]]); if (all(pcv$kind %in% c("ok", "missing")) && any(pcv$kind == "ok")) d[[nm]] <- pcv$value }
  list(data = d, log = log)
}

# Change a column's type by hand (e.g. numeric codes that are really categories). Recorded.
set_column_type <- function(prof, d, col, type) {
  stopifnot(type %in% names(COLUMN_TYPES))
  c <- prof[[col]]; c$type <- type; c$user_type <- TRUE
  if (type %in% c("category", "binary", "ordinal")) { v <- trimws(as.character(d[[col]])); v <- v[!is.na(v) & v != ""]
    c$levels <- if (all(!is.na(suppressWarnings(as.numeric(v))))) as.character(sort(unique(as.numeric(v)))) else unique(v)
    if (type == "ordinal") c$order <- c$levels }
  c$problems <- Filter(function(p) p$kind != "coded_category", c$problems)
  prof[[col]] <- c
  prof
}

# Default fixes: the safe choice for every problem found (type questions are left to the user)
default_fixes <- function(prof) {
  rows <- unlist(lapply(prof, function(c) lapply(Filter(function(p) p$kind != "coded_category", c$problems), function(p) data.frame(column = c$name, kind = p$kind, option = "missing", stringsAsFactors = FALSE))), recursive = FALSE)
  if (!length(rows)) return(data.frame(column = character(), kind = character(), option = character()))
  do.call(rbind, rows)
}

# Roles and recommendation -----------------------------------------------------------------
# Reference level: a control-like level if there is one, else the first in the data
guess_reference <- function(levels) {
  hit <- levels[grepl(CONTROL_LIKE, tolower(trimws(levels)))]
  if (length(hit)) return(hit[1])
  num <- suppressWarnings(as.numeric(levels))                  # number codes: the smallest (R's default); else the first seen
  if (length(num) && all(!is.na(num))) levels[order(num)][1] else levels[1]
}

# How an ID column relates to a grouping column: "none" (no ID), "unique" (one row per ID),
# "crossed" (IDs measured in several groups: paired / repeated measures) or "nested"
# (several rows per ID within the same group: sub-samples).
id_structure <- function(id, group = NULL) {
  if (is.null(id)) return("none")
  id <- as.character(id); ok <- !is.na(id) & id != ""
  if (!any(duplicated(id[ok]))) return("unique")
  if (is.null(group)) return("nested")
  g <- as.character(group)
  per <- tapply(g[ok], id[ok], function(x) length(unique(x)))
  rep_within <- any(duplicated(paste(id[ok], g[ok], sep = "\r")))
  if (any(per > 1) && !rep_within) "crossed" else if (any(per > 1) && rep_within) "crossed_sub" else "nested"
}

# Column vector as the right R type for analysis (after fixes)
as_role <- function(v, type, order = NULL) {
  if (type %in% c("number", "count")) suppressWarnings(as.numeric(v))
  else if (type == "binary" && is.numeric(v)) v
  else { s <- trimws(as.character(v)); s[s == ""] <- NA; if (!is.null(order)) factor(s, levels = order) else s }
}

# Recommend an analysis from the roles. roles = list(outcome, predictors (character), id,
# time, event). Returns list(key, title, test, table_type, reasons, alternatives, n_used,
# n_dropped, ready = TRUE/FALSE).
recommend_dataset <- function(d, prof, roles) {
  y <- roles$outcome; xs <- roles$predictors %||% character(); id <- roles$id
  ty <- function(c) prof[[c]]$type
  r <- function(key, title, test, table_type, reasons, ready = TRUE, alternatives = list())
    list(key = key, title = title, test = test, table_type = table_type, reasons = reasons, ready = ready, alternatives = alternatives)
  used <- unique(c(y, xs, id, roles$time, roles$event)); used <- used[nzchar(used)]
  cc <- stats::complete.cases(d[used]) & Reduce(`&`, lapply(used, function(c) { v <- trimws(as.character(d[[c]])); !is.na(v) & v != "" }), TRUE)
  miss_txt <- if (any(!cc)) sprintf("%d of %d rows have a missing value in a column used here and are left out (complete cases).", sum(!cc), nrow(d)) else NULL
  if (!is.null(roles$time) && nzchar(roles$time) && !is.null(roles$event) && nzchar(roles$event)) {
    ty_xs <- vapply(xs, ty, "")
    g <- xs[ty_xs %in% c("category", "binary", "ordinal")][1]
    if (length(xs) >= 2 || (length(xs) == 1 && ty_xs[1] %in% c("number", "count"))) {
      alts <- if (!is.na(g)) list(list(key = "survival", title = sprintf("Kaplan-Meier curves by '%s' (log-rank)", g),
                                        test = "km_logrank", table_type = "survival", group = g)) else list()
      return(c(r("cox_regression", "Multivariable Cox proportional hazards regression", "multi_cox", "dataset",
                 c(sprintf("'%s' is time-to-event with status '%s' and predictors %s: Cox regression estimates adjusted hazard ratios.", roles$time, roles$event, paste(xs, collapse = ", ")),
                   if (!is.null(id) && nzchar(id)) sprintf("Using ID '%s'.", id) else NULL, miss_txt),
                 alternatives = alts),
               list(n_used = sum(cc), n_dropped = sum(!cc))))
    }
    return(c(r("survival", "Kaplan-Meier curves and log-rank test", "km_logrank", "survival",
               c(sprintf("'%s' is the time and '%s' says whether the event happened.", roles$time, roles$event),
                 if (!is.na(g)) sprintf("Groups are compared by '%s'.", g) else "No group column: one survival curve is estimated.", miss_txt)),
             list(group = if (is.na(g)) NULL else g, n_used = sum(cc), n_dropped = sum(!cc))))
  }
  if (is.null(y) || !nzchar(y)) {
    nums <- names(prof)[vapply(prof, function(c) c$type %in% c("number", "count"), TRUE)]
    g <- xs[vapply(xs, function(c) ty(c) %in% c("category", "binary"), TRUE)][1]
    if (length(nums) >= 2) return(c(r("multivariable", "Patterns among many variables (PCA, heatmap)", "pca", "multivariable",
      c(sprintf("No outcome chosen, and %d numeric columns: PCA and heatmaps show how samples and variables group.", length(nums)),
        if (!is.na(g)) sprintf("Samples are coloured by '%s'; a volcano plot can compare two of its groups.", g))),
      list(group = if (is.na(g)) NULL else g, vars = nums, n_used = nrow(d), n_dropped = 0)))
    return(r("none", "Choose an outcome", NA, NA, "Pick the column you want to explain or compare (the outcome).", ready = FALSE))
  }
  ty_y <- ty(y); tx <- vapply(xs, ty, "")
  cats <- xs[tx %in% c("category", "binary", "ordinal")]; nums <- xs[tx %in% c("number", "count")]
  if (ty_y %in% c("date", "text", "id", "empty")) return(r("none", "This outcome cannot be analysed", NA, NA,
    sprintf("'%s' is a %s column. Choose a number, count, yes/no or category column as the outcome.", y, tolower(COLUMN_TYPES[[ty_y]])), ready = FALSE))
  if (!length(xs)) return(r("describe", "Describe the outcome", "describe", "column", c(sprintf("No predictor chosen: '%s' is summarised.", y), miss_txt)))
  st <- id_structure(if (!is.null(id) && nzchar(id)) d[[id]][cc] else NULL, if (length(cats) == 1) d[[cats]][cc] else NULL)
  unit_txt <- switch(st, unique = sprintf("Each row is a different '%s', so rows are independent.", id),
                     crossed = sprintf("The same '%s' appears in several groups: the comparison is paired / repeated measures.", id),
                     crossed_sub = sprintf("The same '%s' appears in several groups and several times within a group: values are averaged per %s and group, then compared as paired.", id, id),
                     nested = sprintf("Several rows share the same '%s' within a group: they are sub-samples, so they are averaged per %s (n = number of %s values).", id, id, id),
                     none = "No ID column: each row is assumed to be an independent unit (animal, patient, sample). If rows repeat the same unit, choose the ID column.")
  multi <- length(xs) >= 2 && !(length(xs) == 2 && length(cats) == 2 && ty_y %in% c("number", "count"))
  if (ty_y %in% c("number", "count", "ordinal")) {
    if (multi) {
      if (ty_y == "ordinal") {
        n_ord <- length(unique(stats::na.omit(trimws(as.character(d[[y]][cc])))))
        if (n_ord >= 3) {
          return(c(r("ordinal_regression", "Ordinal logistic regression (proportional odds)", "ordinal_reg", "dataset",
            c(sprintf("'%s' is an ordered category (%d levels) with %d predictors (%s): ordinal logistic regression estimates cumulative odds ratios without treating categories as equally spaced numbers (McCullagh 1980; Liddell & Kruschke 2018).",
                      y, n_ord, length(xs), paste(xs, collapse = ", ")),
              if (st %in% c("crossed", "nested", "crossed_sub")) "Rows repeat the same ID; ordinary regression assumes independent rows." else unit_txt, miss_txt)),
            list(n_used = sum(cc), n_dropped = sum(!cc))))
        }
      }
      if (ty_y == "count") {
        yv_num <- suppressWarnings(as.numeric(d[[y]][cc]))
        if (all(is.finite(yv_num) & yv_num >= 0 & yv_num == round(yv_num))) {
          tmp_tbl <- list(type = "dataset", data = d[cc, , drop = FALSE], roles = list(outcome = y, predictors = xs), types = lapply(prof[c(y, xs)], `[[`, "type"))
          od <- tryCatch({
            rf_c <- regression_frame(tmp_tbl, "linear")
            poisson_overdisp_test(stats::glm(rf_c$formula, data = rf_c$data, family = stats::poisson()))
          }, error = function(e) list(overdispersed = FALSE, phi = 1))
          t_cnt <- if (isTRUE(od$overdispersed)) "negbin_reg" else "poisson_reg"
          return(c(r("count_regression", if (t_cnt == "negbin_reg") "Negative-binomial count regression" else "Poisson count regression",
            t_cnt, "dataset",
            c(sprintf("'%s' is a non-negative count with %d predictors (%s): count regression estimates incidence rate ratios on the log scale.",
                      y, length(xs), paste(xs, collapse = ", ")),
              if (isTRUE(od$overdispersed)) sprintf("Counts show overdispersion (variance > mean, \u03c6 = %.2f), so negative-binomial regression is safer than Poisson (Cameron & Trivedi 1990).", od$phi)
              else "Count spread is consistent with Poisson regression (negative-binomial is also available).",
              if (st %in% c("crossed", "nested", "crossed_sub")) "Rows repeat the same ID; ordinary regression assumes independent rows." else unit_txt, miss_txt)),
            list(n_used = sum(cc), n_dropped = sum(!cc))))
        }
      }
      desc_y <- switch(ty_y,
                       count = "a count",
                       ordinal = "an ordered category (only 2 levels present here)",
                       "a number")
      return(c(r("linear_regression", "Multiple linear regression", "multi_linreg", "dataset",
        c(sprintf("'%s' is %s and there are %d predictors (%s): regression estimates each one's effect while adjusting for the others.", y,
                  desc_y, length(xs), paste(xs, collapse = ", ")),
          if (st %in% c("crossed", "nested", "crossed_sub")) "Rows repeat the same ID; ordinary regression assumes independent rows (consider averaging per ID or a mixed model)." else unit_txt, miss_txt)),
        list(n_used = sum(cc), n_dropped = sum(!cc))))
    }
    if (length(cats) == 2) {
      if (!is.null(id) && nzchar(id)) {                    # with an ID: is it repeated across the levels of a factor?
        idv <- trimws(as.character(d[[id]][cc]))
        within <- vapply(cats, function(f) { fv <- trimws(as.character(d[[f]][cc])); any(tapply(fv, idv, function(x) length(unique(x))) > 1) }, TRUE)
        if (any(within)) {
          rep_f <- cats[within]; btw <- cats[!within]
          reasons <- c(sprintf("The same '%s' is measured across levels of %s: a two-way repeated-measures / mixed ANOVA accounts for within-%s correlation (Greenhouse-Geisser when complete, or REML mixed model when incomplete).",
                               id, paste0("'", rep_f, "'", collapse = " and "), id),
                       if (length(btw) == 1) sprintf("Alternative: summarise each %s by its mean over %s and compare '%s'.", id, rep_f, btw),
                       miss_txt)
          alts <- if (length(btw) == 1) list(list(key = "compare", title = sprintf("Compare '%s' on one value per %s", btw, id), test = NA, table_type = "nested",
                                                group = btw, ordinal = FALSE, structure = "nested", n_used = sum(cc), n_dropped = sum(!cc))) else list()
          return(c(r("twoway_rm", "Two-way repeated-measures / mixed ANOVA", "twoway_rm", "grouped", reasons, ready = TRUE, alternatives = alts),
                   list(a = cats[1], b = cats[2], id_col = id, n_used = sum(cc), n_dropped = sum(!cc))))
        }
      }
      return(c(r("twoway", "Two-way ANOVA", "twoway_anova", "grouped",
        c(sprintf("'%s' compared across two factors, '%s' and '%s', including their interaction.", y, cats[1], cats[2]),
          if (st == "nested" && !is.null(id) && nzchar(id)) sprintf("Each '%s' appears in only one combination of the two factors; repeated rows are sub-samples.", id) else unit_txt, miss_txt)),
        list(a = cats[1], b = cats[2], n_used = sum(cc), n_dropped = sum(!cc))))
    }
    if (length(cats) == 1) {
      k <- length(unique(stats::na.omit(trimws(as.character(d[[cats]][cc])))))
      tbl_type <- if (st %in% c("nested", "crossed_sub")) "nested" else "column"
      why <- c(sprintf("'%s' (%s) compared between the %d groups of '%s'.", y, tolower(COLUMN_TYPES[[ty_y]]), k, cats),
               if (ty_y == "ordinal") "The outcome is an ordered category, so rank-based tests are used (Mann-Whitney / Kruskal-Wallis)." else if (ty_y == "count") "Counts are often skewed; the advisor checks normality and switches to a rank test if needed." else NULL,
               unit_txt, miss_txt)
      return(c(r("compare", if (k == 2) "Compare two groups" else sprintf("Compare %d groups", k),
                 if (ty_y == "ordinal") (if (st == "crossed") (if (k == 2) "wilcoxon_paired" else "friedman") else if (k == 2) "mann_whitney" else "kruskal") else NA, tbl_type, why),
               list(group = cats, ordinal = ty_y == "ordinal", structure = st, n_used = sum(cc), n_dropped = sum(!cc))))
    }
    if (length(nums) == 1) return(c(r("xy", "Correlation / linear regression", if (ty_y == "ordinal") "spearman" else "linreg", "xy",
      c(sprintf("Two numbers: does '%s' change with '%s'?", y, nums), if (ty_y == "ordinal") "The outcome is ordered, so Spearman's rank correlation is used." else NULL, unit_txt, miss_txt)),
      list(x = nums, n_used = sum(cc), n_dropped = sum(!cc))))
  }
  if (ty_y %in% c("binary", "category")) {
    if (ty_y == "binary" && (multi || (length(nums) >= 1 && length(xs) >= 2))) {
      alts <- if (length(nums) >= 2) list(list(key = "roc_compare", title = sprintf("Compare ROC curves (%s vs %s; DeLong)", nums[1], nums[2]),
                                               test = "roc_compare", table_type = "dataset")) else list()
      return(c(r("logistic_regression", "Logistic regression", "logistic", "dataset",
        c(sprintf("'%s' is yes/no and there are several predictors (%s): logistic regression gives an odds ratio for each, adjusted for the others.", y, paste(xs, collapse = ", ")), unit_txt, miss_txt),
        alternatives = alts), list(n_used = sum(cc), n_dropped = sum(!cc))))
    }
    if (ty_y == "category" && length(xs) >= 2) return(c(r("multinomial", "Outcome with 3+ categories and several predictors", NA, NA,
      c(sprintf("'%s' has more than two categories and there are %d predictors. Binary logistic regression only handles yes/no outcomes; multinomial logistic regression is not in Plotwise yet.", y, length(xs)),
        "Compare one categorical predictor at a time (contingency table), or combine outcome categories into two groups if scientifically justified.", miss_txt), ready = FALSE),
      list(n_used = sum(cc), n_dropped = sum(!cc))))
    if (length(cats) == 1) return(c(r("association", "Association between two categories", "fisher", "contingency",
      c(sprintf("'%s' and '%s' are both categories: a contingency table with Fisher's exact or chi-square test (odds ratio and relative risk for 2 \u00d7 2).", y, cats), unit_txt, miss_txt)),
      list(group = cats, n_used = sum(cc), n_dropped = sum(!cc))))
    if (length(nums) == 1 && ty_y == "binary") return(c(r("roc", "Does the number separate the two outcomes? (ROC)", "roc", "column",
      c(sprintf("'%s' is yes/no and '%s' is a number: the ROC curve shows how well the number separates the outcomes (AUC, best cut-off).", y, nums),
        "To estimate how the odds change per unit of the number, use logistic regression instead.", unit_txt, miss_txt),
      alternatives = list(list(key = "logistic_regression", title = "Logistic regression (odds ratio per unit)", test = "logistic", table_type = "dataset"))),
      list(x = nums, n_used = sum(cc), n_dropped = sum(!cc))))
    if (length(nums) == 1) return(c(r("compare_rev", sprintf("Compare '%s' between the categories of '%s'", nums, y), NA, "column",
      c(sprintf("'%s' has more than two categories and '%s' is a number: the number is compared between the categories.", y, nums), unit_txt, miss_txt)),
      list(group = y, outcome_num = nums, n_used = sum(cc), n_dropped = sum(!cc))))
  }
  r("none", "No recommendation for this combination", NA, NA, "Try a different outcome or predictor.", ready = FALSE)
}

# Build the existing table type for a recommendation (complete cases only).
build_from_dataset <- function(d, prof, roles, rec) {
  used <- unique(c(roles$outcome, roles$predictors, roles$id, roles$time, roles$event)); used <- used[!is.na(used) & nzchar(used)]
  ok <- Reduce(`&`, lapply(used, function(c) { v <- trimws(as.character(d[[c]])); !is.na(v) & v != "" & !(prof[[c]]$type %in% c("number", "count") & is.na(suppressWarnings(as.numeric(v)))) }), TRUE)
  d <- d[ok, , drop = FALSE]
  y <- roles$outcome; idc <- if (!is.null(roles$id) && nzchar(roles$id)) roles$id else NULL
  num <- function(c) suppressWarnings(as.numeric(d[[c]]))
  lev <- function(c) { s <- trimws(as.character(d[[c]])); o <- prof[[c]]$order; lv <- if (!is.null(o)) intersect(o, unique(s)) else unique(s)
    ref <- roles$reference[[c]] %||% guess_reference(lv); c(ref, setdiff(lv, ref)) }
  design <- list(value = "unit", unit_name = if (!is.null(idc)) tolower(idc) else "subject", sub_name = "measurement", declared = TRUE)
  outcome_val <- function() if (prof[[y]]$type == "ordinal" && is.null(prof[[y]]$range)) as.numeric(factor(trimws(as.character(d[[y]])), levels = prof[[y]]$order)) else num(y)
  tb <- switch(rec$key,
    compare = , compare_rev = {
      g <- if (rec$key == "compare_rev") y else rec$group; v <- if (rec$key == "compare_rev") num(rec$outcome_num) else outcome_val()
      gl <- lev(g); gs <- trimws(as.character(d[[g]]))
      if (identical(rec$structure, "nested") || identical(rec$structure, "crossed_sub")) {
        list(type = "nested", paired = FALSE, data = stats::setNames(data.frame(gs, trimws(as.character(d[[idc]])), v), c(g, idc, y)),
             design = list(value = "subsample", unit_name = tolower(idc), sub_name = "measurement", declared = TRUE), level_order = gl)
      } else if (identical(rec$structure, "crossed")) {
        w <- tapply(v, list(trimws(as.character(d[[idc]])), factor(gs, levels = gl)), mean)
        list(type = "column", paired = TRUE, data = as.data.frame(w, check.names = FALSE) |> (\(x) { rownames(x) <- NULL; x })(), design = design)
      } else list(type = "column", paired = FALSE, data = wide_by(v, gs, gl), design = design)
    },
    twoway = { tw <- stats::setNames(data.frame(trimws(as.character(d[[rec$a]])), trimws(as.character(d[[rec$b]])), outcome_val()), c("a", "b", "y"))
      if (!is.null(idc) && any(duplicated(paste(d[[idc]], tw$a, tw$b, sep = "\r")))) {      # sub-samples: one mean per ID and cell
        tw$id <- trimws(as.character(d[[idc]])); tw <- stats::aggregate(y ~ a + b + id, tw, mean); tw$id <- NULL }
      list(type = "grouped", paired = FALSE, design = design, level_order = lev(rec$a), data = stats::setNames(tw, c(rec$a, rec$b, y))) },
    twoway_rm = {
      tw <- data.frame(a = trimws(as.character(d[[rec$a]])), b = trimws(as.character(d[[rec$b]])), y = outcome_val(), id = trimws(as.character(d[[idc]])), stringsAsFactors = FALSE)
      if (any(duplicated(paste(tw$id, tw$a, tw$b, sep = "\r")))) tw <- stats::aggregate(y ~ a + b + id, tw, mean)
      list(type = "grouped", paired = TRUE, design = design, level_order = lev(rec$a), data = stats::setNames(tw[c("a", "b", "y", "id")], c(rec$a, rec$b, y, idc)))
    },
    xy = list(type = "xy", paired = FALSE, design = design, data = stats::setNames(data.frame(num(rec$x), outcome_val()), c(rec$x, y))),
    association = { m <- table(factor(trimws(as.character(d[[rec$group]])), levels = lev(rec$group)), factor(trimws(as.character(d[[y]])), levels = rev(lev(y))))
      list(type = "contingency", paired = FALSE, design = design, data = cbind(stats::setNames(data.frame(rownames(m)), rec$group), as.data.frame.matrix(m, check.names = FALSE))) },
    roc = { yy <- trimws(as.character(d[[y]])); lv <- lev(y)
      list(type = "column", paired = FALSE, design = design, data = wide_by(num(rec$x), yy, lv)) },
    survival = list(type = "survival", paired = FALSE, design = design,
                    data = stats::setNames(data.frame(num(roles$time), num(roles$event), if (is.null(rec$group)) "All" else trimws(as.character(d[[rec$group]]))),
                                           c(roles$time, roles$event, rec$group %||% "Group"))),
    multivariable = list(type = "multivariable", paired = FALSE, design = design,
                         data = if (is.null(rec$group)) d[rec$vars] else cbind(stats::setNames(data.frame(trimws(as.character(d[[rec$group]]))), rec$group),
                                                                            as.data.frame(lapply(d[rec$vars], function(v) suppressWarnings(as.numeric(v))), check.names = FALSE))),
    describe = list(type = "column", paired = FALSE, design = design, data = stats::setNames(data.frame(outcome_val()), y)),
    linear_regression = , logistic_regression = , count_regression = , ordinal_regression = , roc_compare = {
      keep <- unique(c(y, roles$predictors, idc))
      types <- lapply(stats::setNames(keep, keep), function(c) prof[[c]]$type)
      if (rec$key %in% c("logistic_regression", "roc_compare")) types[[y]] <- "binary"
      if (rec$key == "ordinal_regression") types[[y]] <- "ordinal"
      ref <- lapply(stats::setNames(roles$predictors, roles$predictors), function(c) if (types[[c]] %in% c("category", "binary", "ordinal")) roles$reference[[c]] %||% guess_reference(lev(c)))
      ref <- Filter(Negate(is.null), ref)
      if (rec$key %in% c("logistic_regression", "roc_compare")) ref[[y]] <- roles$reference[[y]] %||% { lv <- lev(y); setdiff(lv, guess_reference(lv))[1] }
      ord_map <- if (rec$key == "ordinal_regression") stats::setNames(list(prof[[y]]$order %||% lev(y)), y) else NULL
      list(type = "dataset", paired = FALSE, design = design, data = d[keep], roles = list(outcome = y, predictors = roles$predictors, id = idc),
           types = types, reference = ref, order = ord_map) },
    cox_regression = {
      keep <- unique(c(roles$time, roles$event, roles$predictors, idc))
      types <- lapply(stats::setNames(keep, keep), function(c) prof[[c]]$type)
      ref <- lapply(stats::setNames(roles$predictors, roles$predictors), function(c) if (types[[c]] %in% c("category", "binary", "ordinal")) roles$reference[[c]] %||% guess_reference(lev(c)))
      ref <- Filter(Negate(is.null), ref)
      list(type = "dataset", paired = FALSE, design = design, data = d[keep],
           roles = list(outcome = NULL, time = roles$time, event = roles$event, predictors = roles$predictors, id = idc),
           types = types, reference = ref) },
    NULL)
  tb
}

# Data layout: long <-> wide -----------------------------------------------------------------
#' Change the layout of a data frame
#'
#' `reshape_to_long()` stacks several value columns into rows (for example the columns Day 0,
#' Day 7 and Day 14 become a Day column and a Weight column), repeating the identifier columns.
#' `reshape_to_wide()` does the reverse: one row per identifier, one column per condition.
#' Several values for the same cell are an error unless `summarise` averages them; the number
#' averaged is kept in `attr(, "averaged")`.
#'
#' @param d A data frame.
#' @param id_cols Columns repeated on every row (for example the animal identifier).
#' @param value_cols The columns to stack.
#' @param names_to,values_to Names of the new condition and value columns.
#' @param id_col The identifier column; `NULL` numbers the rows within each condition.
#' @param names_from The column whose values become the new column names.
#' @param values_from The column holding the values.
#' @param summarise `"none"` (several values per cell are an error), `"mean"` or `"median"`.
#' @return A data frame.
#' @examples
#' w <- data.frame(Mouse = c("M1", "M2"), `Day 0` = c(20.1, 21.3), `Day 7` = c(22.0, 23.1),
#'                 check.names = FALSE)
#' long <- reshape_to_long(w, id_cols = "Mouse", value_cols = c("Day 0", "Day 7"),
#'                         names_to = "Day", values_to = "Weight")
#' long
#' reshape_to_wide(long, id_col = "Mouse", names_from = "Day", values_from = "Weight")
#' @export
reshape_to_long <- function(d, id_cols = character(), value_cols, names_to = "Condition", values_to = "Value") {
  d <- as.data.frame(d, check.names = FALSE, stringsAsFactors = FALSE)
  if (!length(value_cols) || !all(value_cols %in% names(d))) stop("Choose the columns to stack (at least one).", call. = FALSE)
  if (any(c(names_to, values_to) %in% id_cols)) stop("The new column names must differ from the columns you keep.", call. = FALSE)
  out <- do.call(rbind, lapply(value_cols, function(vc) {
    x <- d[id_cols]; x[[names_to]] <- vc; x[[values_to]] <- d[[vc]]; x }))
  if (length(id_cols)) {                    # keep each unit's rows together, in the original order
    idk <- do.call(paste, c(out[id_cols], sep = "\r"))
    out <- out[order(match(idk, unique(idk)), match(out[[names_to]], value_cols)), , drop = FALSE]
  }
  rownames(out) <- NULL
  out
}

#' @rdname reshape_to_long
#' @export
reshape_to_wide <- function(d, id_col = NULL, names_from, values_from, summarise = c("none", "mean", "median")) {
  summarise <- match.arg(summarise)
  d <- as.data.frame(d, check.names = FALSE, stringsAsFactors = FALSE)
  key <- trimws(as.character(d[[names_from]])); keys <- unique(key[!is.na(key) & key != ""])
  id <- if (is.null(id_col) || !nzchar(id_col)) stats::ave(seq_len(nrow(d)), key, FUN = seq_along) else trimws(as.character(d[[id_col]]))
  dup <- duplicated(paste(id, key, sep = "\r"))
  if (any(dup) && summarise == "none")
    stop(sprintf("%d cells have more than one value (the same %s and %s). Choose to average them, or add a column that tells them apart.",
                 sum(dup), id_col %||% "row", names_from), call. = FALSE)
  ids <- unique(id)
  f <- switch(summarise, none = function(v) v[1], mean = function(v) mean(v, na.rm = TRUE), median = function(v) stats::median(v, na.rm = TRUE))
  vals <- if (summarise == "none") d[[values_from]] else suppressWarnings(as.numeric(d[[values_from]]))
  out <- data.frame(row.names = NULL, check.names = FALSE, stringsAsFactors = FALSE, x = ids)
  names(out) <- id_col %||% "Row"
  for (k in keys) {
    sel <- key == k
    out[[k]] <- vapply(ids, function(i) { v <- vals[sel & id == i]; if (!length(v)) NA_character_ else as.character(f(v)) }, "")
    num <- suppressWarnings(as.numeric(out[[k]])); if (all(is.na(out[[k]]) | !is.na(num))) out[[k]] <- num
  }
  if (!is.null(id_col) && nzchar(id_col)) {   # carry along columns with one value per unit (e.g. Sex)
    others <- setdiff(names(d), c(id_col, names_from, values_from))
    for (o in others) { per <- tapply(trimws(as.character(d[[o]])), id, function(v) length(unique(v)))
      if (all(per == 1)) { out[[o]] <- d[[o]][match(ids, id)] } }
    out <- out[c(id_col, intersect(others, names(out)), keys)]
  }
  if (is.null(id_col) || !nzchar(id_col)) out$Row <- NULL
  attr(out, "averaged") <- if (summarise != "none") sum(dup) else 0
  out
}

# Does the table look like repeated measurements spread over columns (wide)? Returns the
# value columns that share a pattern (e.g. "Day 0", "Day 7"; "T1", "T2"; "Before", "After").
suggest_long <- function(d, prof = profile_dataset(d)) {
  nums <- names(prof)[vapply(prof, function(c) c$type %in% c("number", "count"), TRUE)]
  if (length(nums) < 2) return(character())
  stem <- sub("[ _.-]*[0-9]+[a-zA-Z]*$", "", nums)
  tab <- table(stem); pat <- names(tab)[tab >= 2 & nzchar(names(tab))]
  hit <- nums[stem %in% pat]
  pre <- nums[tolower(nums) %in% c("before", "after", "pre", "post", "baseline", "follow-up", "followup", "left", "right")]
  unique(c(hit, if (length(pre) >= 2) pre))
}
