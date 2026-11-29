# Converting time columns between units (days -> months, hours -> days, ...). Shiny-free.
# Months and years use the average Gregorian calendar: 1 year = 365.25 days and 1 month =
# 365.25 / 12 = 30.4375 days. This is a Plotwise convention (calendar months differ in length);
# it is stated in the log, the methods record and the cleaning script.

TIME_UNITS <- c(seconds = 1 / 86400, minutes = 1 / 1440, hours = 1 / 24, days = 1, weeks = 7,
                months = 365.25 / 12, years = 365.25)          # length of one unit, in days
TIME_UNIT_LABELS <- c(seconds = "Seconds", minutes = "Minutes", hours = "Hours", days = "Days", weeks = "Weeks", months = "Months", years = "Years")
TIME_UNIT_LABELS_CHOICES <- stats::setNames(names(TIME_UNIT_LABELS), TIME_UNIT_LABELS)

# Words that mark a time unit inside a column name ("Time (days)", "Survival_months", "Age_wk").
TIME_UNIT_WORDS <- list(seconds = c("seconds", "second", "secs", "sec", "s"), minutes = c("minutes", "minute", "mins", "min"),
                        hours = c("hours", "hour", "hrs", "hr", "h", "hpf"), days = c("days", "day", "d", "dpf"),
                        weeks = c("weeks", "week", "wks", "wk"), months = c("months", "month", "mo", "mos"),
                        years = c("years", "year", "yrs", "yr", "y"))
TIME_NAME_RE <- "(^|[^a-z])(time|times|day|days|week|weeks|wk|month|months|year|years|yr|hour|hours|hr|min|minute|minutes|sec|seconds|age|follow|futime|survival|surv|duration|latency|interval|dpf|hpf|ael|zt)([^a-z]|$)"

# Unit written in a column name, or NA.
guess_time_unit <- function(name) {
  w <- strsplit(tolower(name), "[^a-z]+")[[1]]; w <- w[nzchar(w)]
  for (u in names(TIME_UNIT_WORDS)) if (any(w %in% TIME_UNIT_WORDS[[u]])) return(u)
  NA_character_
}

# Numeric columns that look like time: a time word in the name, or the time column of the layout
# (column 1 of a Survival table, the time role of a Dataset table). Returns their names.
time_like_cols <- function(tbl) {
  d <- tbl$data; if (!is.data.frame(d) || !ncol(d)) return(character())
  num <- names(d)[vapply(d, function(v) { n <- suppressWarnings(as.numeric(as.character(v))); k <- !is.na(v) & nzchar(trimws(as.character(v)))
    any(k) && mean(!is.na(n[k])) > 0.95 }, TRUE)]
  by_name <- num[grepl(TIME_NAME_RE, tolower(num), perl = TRUE)]
  by_role <- c(if (identical(tbl$type, "survival")) names(d)[1], if (identical(tbl$type, "xy")) names(d)[1],
               tbl$roles$time %||% character())
  unique(c(intersect(by_role, num), by_name))
}

# Column name after conversion: the unit word in the name is swapped ("Time (days)" ->
# "Time (months)", "Days" -> "Months"); otherwise the unit is added ("Follow-up" -> "Follow-up (months)").
time_col_name <- function(name, from, to) {
  lab_to <- TIME_UNIT_LABELS[[to]]
  for (wd in TIME_UNIT_WORDS[[from]][nchar(TIME_UNIT_WORDS[[from]]) > 2]) {
    re <- sprintf("(?i)(^|[^a-z])%s([^a-z]|$)", wd)
    if (grepl(re, name, perl = TRUE)) {
      rep <- if (grepl("^[A-Z]", regmatches(name, regexpr(sprintf("(?i)%s", wd), name, perl = TRUE)))) lab_to else tolower(lab_to)
      return(sub(sprintf("(?i)(^|[^a-z])%s([^a-z]|$)", wd), sprintf("\\1%s\\2", rep), name, perl = TRUE))
    }
  }
  sprintf("%s (%s)", name, tolower(lab_to))
}

convert_time_values <- function(x, from, to) {
  if (!from %in% names(TIME_UNITS) || !to %in% names(TIME_UNITS)) stop("Unknown time unit.", call. = FALSE)
  suppressWarnings(as.numeric(as.character(x))) * TIME_UNITS[[from]] / TIME_UNITS[[to]]
}

# Can a new column be added to this table, or must the column be converted in place? Typed layouts
# (Column, XY, Grouped, Survival, Nested, Contingency) give each column position a meaning.
time_convert_can_add <- function(tbl) tbl$type %in% c("dataset", "multivariable")

# Convert one column of a data frame. mode "add" puts the converted values in a new column next to
# the original (the original stays for checking); "replace" converts in place and renames the
# column. Returns list(data, column = name of the converted column, log, code).
convert_time_column <- function(d, col, from, to, mode = c("add", "replace"), new_name = NULL) {
  mode <- match.arg(mode)
  if (!col %in% names(d)) stop(sprintf("Column '%s' not found.", col), call. = FALSE)
  if (identical(from, to)) stop("Choose a different unit to convert to.", call. = FALSE)
  v <- convert_time_values(d[[col]], from, to)
  nm <- trimws(new_name %||% ""); if (!nzchar(nm)) nm <- time_col_name(col, from, to)
  if (mode == "add") {
    nm <- unique_col_name(nm, names(d))
    j <- match(col, names(d))
    d <- cbind(d[seq_len(j)], stats::setNames(data.frame(v, check.names = FALSE), nm), d[setdiff(seq_along(d), seq_len(j))])
  } else {
    if (nm != col && nm %in% names(d)) nm <- unique_col_name(nm, names(d))
    d[[col]] <- v; names(d)[names(d) == col] <- nm
  }
  f <- TIME_UNITS[[from]] / TIME_UNITS[[to]]
  conv <- if (any(c(from, to) %in% c("months", "years"))) " (1 year = 365.25 days, 1 month = 30.4375 days; Plotwise convention)" else ""
  log <- data.frame(Column = nm, Change = sprintf("%s converted from %s to %s%s%s", col, from, to,
                                                  if (mode == "add") sprintf(" into a new column '%s'", nm) else sprintf(" in place, renamed '%s'", nm), conv),
                    Cells = sum(!is.na(v)), stringsAsFactors = FALSE)
  code <- if (mode == "add") {
    j <- match(nm, names(d))
    sprintf('d <- cbind(d[seq_len(%d)], %s = as.numeric(d[[%s]]) * %s, d[setdiff(seq_along(d), seq_len(%d))])   # %s -> %s%s', j - 1L, dq(nm), dq(col), format(f, digits = 15), j - 1L, from, to, conv)
  } else c(sprintf('d[[%s]] <- as.numeric(d[[%s]]) * %s   # %s -> %s%s', dq(col), dq(col), format(f, digits = 15), from, to, conv),
           if (nm != col) sprintf('names(d)[names(d) == %s] <- %s', dq(col), dq(nm)))
  list(data = d, column = nm, log = log, code = code)
}
