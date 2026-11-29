# Data cleaning ---------------------------------------------------------------------------------
# Point-and-click cleaning steps modelled on the janitor package (Firke 2024; REFS$janitor), done in
# base R (janitor is needed only for the optional snake/Title/Sentence name styles; lubridate only for
# reading text as dates). Every step returns the cleaned data, a log row (what changed, how many cells or rows)
# and the R code that does the same, so the cleaning can be re-run from the original data
# (cleaning_script) and is listed in the analysis record.
#
# Steps: names, empty, constant, squish, categories, fill_down, excel_dates, text_dates, na_codes, dupes,
# drop_na. Each is list(step = <id>, ...options).

CLEAN_NAME_STYLES <- c("Tidy only: trim spaces, make unique (keeps units such as '(g)')" = "tidy",
                       "snake_case (for code; janitor)" = "snake", "Title Case (janitor)" = "title", "Sentence case (janitor)" = "sentence")

bq <- function(x) paste0("`", gsub("`", "\\\\`", x), "`")          # backquoted name for generated code
dq <- function(x) encodeString(x, quote = "\"")                     # double-quoted string for generated code
code_vec <- function(x) paste0("c(", paste(vapply(x, dq, ""), collapse = ", "), ")")

text_cols <- function(d) names(d)[vapply(d, function(v) is.character(v) || is.factor(v), TRUE)]
# Free text (notes, reports): long cells or line breaks. Never merged, filled or squished flat.
is_free_text <- function(v) { v <- as.character(v); v <- v[!is.na(v)]; length(v) > 0 && (stats::median(nchar(v)) > 40 || mean(grepl("\n", v)) > 0.05) }
# Category-like text: short, with few distinct values
is_category_text <- function(v) { if (!(is.character(v) || is.factor(v)) || is_free_text(v)) return(FALSE)
  u <- unique(stats::na.omit(trimws(as.character(v)))); length(u) >= 1 && length(u) <= max(30, 0.05 * length(v)) }
# Base-R equivalents of the janitor / stringr / tidyr helpers used for cleaning (so the package
# needs no extra dependencies, and the exported cleaning script runs in plain R).
# Trim and collapse runs of whitespace to one space (as stringr::str_squish)
pw_squish <- function(x) trimws(gsub("[[:space:]]+", " ", as.character(x)))
# Drop rows, then columns, in which every value is missing (as janitor::remove_empty)
pw_remove_empty <- function(d) { d <- d[rowSums(!is.na(d)) > 0, , drop = FALSE]; d[, vapply(d, function(v) any(!is.na(v)), TRUE), drop = FALSE] }
# Names of columns with at most one distinct non-missing value (as janitor::remove_constant(na.rm = TRUE))
pw_constant_cols <- function(d) names(d)[vapply(d, function(v) length(unique(v[!is.na(v)])) <= 1, TRUE)]
# Fill missing values with the last value above (as tidyr::fill(.direction = "down"))
pw_fill_down <- function(v) { if (length(v) < 2) return(v); for (i in 2:length(v)) if (is.na(v[i])) v[i] <- v[i - 1]; v }
# Excel serial day numbers to dates (as janitor::excel_numeric_to_date, Windows 1900 system).
# Excel counts a non-existent 29 Feb 1900 as day 60: days 1-59 are one day earlier than the usual
# origin gives, and day 60 has no real date (missing).
pw_excel_date <- function(x) { x <- as.numeric(x)
  out <- as.Date(ifelse(!is.na(x) & x < 60, x + 1, x), origin = "1899-12-30"); out[!is.na(x) & x == 60] <- NA; out }

# Counts of each value with % of all rows and % of non-missing rows (as janitor::tabyl)
pw_value_counts <- function(v) {
  f <- factor(v, exclude = NULL); n <- as.integer(table(f, useNA = "ifany")); lv <- levels(f)
  out <- data.frame(Value = ifelse(is.na(lv), NA, lv), n = n, percent = n / sum(n), stringsAsFactors = FALSE, check.names = FALSE)
  if (anyNA(lv)) out$valid_percent <- ifelse(is.na(out$Value), NA, out$n / sum(out$n[!is.na(out$Value)]))
  out
}
# Rows that occur more than once in the key columns, with dupe_count (as janitor::get_dupes)
pw_dupes <- function(d, keys = names(d)) {
  k <- do.call(paste, c(lapply(d[keys], function(v) ifelse(is.na(v), "\001NA", as.character(v))), sep = "\r"))
  cnt <- table(k); hit <- k %in% names(cnt)[cnt > 1]
  out <- d[hit, , drop = FALSE]; if (!nrow(out)) return(cbind(out[keys], dupe_count = integer()))
  out <- cbind(out[keys], dupe_count = as.integer(cnt[k[hit]]), out[setdiff(names(d), keys)])
  out <- out[do.call(order, unname(as.list(out[keys]))), , drop = FALSE]; rownames(out) <- NULL; out
}

# Tidy spaces: squish short text; in free text only collapse runs of spaces and trim each line
tidy_spaces <- function(v) { v <- as.character(v)
  if (is_free_text(v)) { v <- gsub("\r\n?", "\n", v); v <- gsub("[ \t]+", " ", v); v <- gsub(" *\n *", "\n", v); trimws(v) } else pw_squish(v) }
blank_to_na <- function(v) { if (is.factor(v)) v <- as.character(v); if (is.character(v)) v[!is.na(v) & trimws(v) == ""] <- NA; v }

clean_log <- function(column, change, cells) data.frame(Column = column, Change = change, Cells = as.integer(cells), stringsAsFactors = FALSE)
clean_result <- function(d, log, code) list(data = d, log = log, code = code)

# Apply one cleaning step
clean_step <- function(d, st) {
  d <- as.data.frame(d, check.names = FALSE, stringsAsFactors = FALSE)
  switch(st$step,
    names = {
      old <- names(d); style <- st$style %||% "tidy"
      if (style == "tidy") {
        new <- make.unique(gsub("\\s+", " ", trimws(old)), sep = "_"); new[new == ""] <- "Column"; new <- make.unique(new, sep = "_")
        code <- 'names(d) <- make.unique(gsub("\\\\s+", " ", trimws(names(d))), sep = "_")'
      } else {
        if (!requireNamespace("janitor", quietly = TRUE)) stop("This naming style needs the R package 'janitor'. Install it with install.packages(\"janitor\"), or use 'Tidy only'.", call. = FALSE)
        new <- janitor::make_clean_names(old, case = style)
        code <- sprintf('d <- janitor::clean_names(d, case = "%s")', style)
      }
      names(d) <- new; ch <- old != new
      vis <- function(x) gsub(" ", "\u00B7", x)                       # make spaces visible in the log
      shown_old <- ifelse(gsub("\\s+", " ", trimws(old)) == new, vis(old), old)
      clean_result(d, clean_log("(names)", if (any(ch)) sprintf("Column names cleaned%s: %s%s", if (style == "tidy") "" else sprintf(" (janitor::clean_names, %s)", style),
        paste(utils::head(sprintf("'%s' \u2192 '%s'", old[ch], new[ch]), 6), collapse = "; "), if (sum(ch) > 6) "; \u2026" else "") else "Column names already clean", sum(ch)), code)
    },
    empty = {
      d0 <- d; d[] <- lapply(d, blank_to_na)
      d <- pw_remove_empty(d)
      gone_c <- setdiff(names(d0), names(d)); gone_r <- nrow(d0) - nrow(d)
      clean_result(d, clean_log("(table)", sprintf("Empty rows and columns removed: %d row%s, %d column%s%s", gone_r, if (gone_r == 1) "" else "s",
        length(gone_c), if (length(gone_c) == 1) "" else "s", if (length(gone_c)) paste0(" (", paste(gone_c, collapse = ", "), ")") else ""), gone_r + length(gone_c)),
        c('d[] <- lapply(d, function(v) { if (is.character(v)) v[!is.na(v) & trimws(v) == ""] <- NA; v })   # blank text = empty',
          'd <- d[rowSums(!is.na(d)) > 0, , drop = FALSE]; d <- d[, vapply(d, function(v) any(!is.na(v)), TRUE), drop = FALSE]'))
    },
    constant = {
      gone <- pw_constant_cols(d); keep <- setdiff(names(d), gone)
      d <- d[keep]
      clean_result(d, clean_log("(table)", if (length(gone)) sprintf("Columns with one value only removed: %s", paste(gone, collapse = ", ")) else "No constant columns", length(gone)),
                   'd <- d[, vapply(d, function(v) length(unique(v[!is.na(v)])) > 1, TRUE), drop = FALSE]')
    },
    squish = {
      n <- 0L; ft <- character()
      for (c in text_cols(d)) { v <- as.character(d[[c]]); if (is_free_text(v)) ft <- c(ft, c); s <- tidy_spaces(v); n <- n + sum(!is.na(v) & v != s); d[[c]] <- s }
      clean_result(d, clean_log("(text columns)", sprintf("Extra spaces removed from text cells%s",
                                if (length(ft)) sprintf("; in free text (%s) line breaks were kept (Windows line endings made plain)", paste(ft, collapse = ", ")) else ""), n),
                   c(if (length(ft)) sprintf('for (c in %s) { d[[c]] <- gsub("\\r\\n?", "\\n", d[[c]]); d[[c]] <- gsub("[ \\t]+", " ", d[[c]]); d[[c]] <- trimws(gsub(" *\\n *", "\\n", d[[c]])) }   # free text: keep line breaks', code_vec(ft)),
                     sprintf('for (c in %s) d[[c]] <- trimws(gsub("[[:space:]]+", " ", d[[c]]))', code_vec(setdiff(text_cols(d), ft)))))
    },
    text_dates = {
      ord <- st$order %||% "dmy"; logs <- list(); code <- character()
      if (length(st$columns) && !requireNamespace("lubridate", quietly = TRUE)) stop("Reading text as dates needs the R package 'lubridate'. Install it with install.packages(\"lubridate\").", call. = FALSE)
      for (c in intersect(st$columns %||% character(), names(d))) {
        v <- as.character(d[[c]]); x <- suppressWarnings(lubridate::parse_date_time(v, orders = ord, quiet = TRUE))
        d[[c]] <- as.character(as.Date(x)); bad <- sum(!is.na(v) & trimws(v) != "" & is.na(x))
        logs[[length(logs) + 1]] <- clean_log(c, sprintf("Text converted to dates (lubridate, %s order)%s", ord, if (bad) sprintf("; %d cell%s could not be read and became missing", bad, if (bad == 1) "" else "s") else ""), sum(!is.na(x)))
        code <- c(code, sprintf('d[[%s]] <- as.character(as.Date(lubridate::parse_date_time(d[[%s]], orders = "%s", quiet = TRUE)))', dq(c), dq(c), ord))
      }
      clean_result(d, if (length(logs)) do.call(rbind, logs) else clean_log("(none)", "No date columns chosen", 0L), code)
    },
    categories = {
      logs <- list(); code <- character()
      for (c in intersect(st$columns %||% character(), names(d))) {
        m <- category_merges(d[[c]], st$target %||% "common"); if (!nrow(m)) next
        v <- as.character(d[[c]]); n <- sum(v %in% m$from); v[v %in% m$from] <- m$to[match(v[v %in% m$from], m$from)]; d[[c]] <- v
        logs[[length(logs) + 1]] <- clean_log(c, sprintf("Spellings made consistent: %s", paste(sprintf("'%s' \u2192 '%s'", m$from, m$to), collapse = "; ")), n)
        code <- c(code, vapply(split(m$from, m$to), function(f) sprintf("d[[%s]][d[[%s]] %%in%% %s] <- %s", dq(c), dq(c), code_vec(f), dq(m$to[match(f[1], m$from)])), ""))
      }
      clean_result(d, if (length(logs)) do.call(rbind, logs) else clean_log("(categories)", "No inconsistent spellings found", 0L), code)
    },
    time_units = {
      cols <- intersect(st$columns %||% character(), names(d))
      if (!length(cols)) return(clean_result(d, clean_log("(none)", "No time column chosen", 0L), character()))
      logs <- list(); code <- character()
      for (c in cols) {
        from <- st$from %||% guess_time_unit(c); if (is.na(from)) from <- "days"
        r <- convert_time_column(d, c, from, st$to %||% "months", st$mode %||% "add")
        d <- r$data; logs[[length(logs) + 1]] <- r$log; code <- c(code, r$code)
      }
      clean_result(d, do.call(rbind, logs), code)
    },
    fill_down = {
      cols <- intersect(st$columns %||% character(), names(d)); if (!length(cols)) return(clean_result(d, clean_log("(none)", "No columns chosen to fill down", 0L), character()))
      before <- sum(vapply(cols, function(c) sum(is.na(blank_to_na(d[[c]]))), 0L))
      for (c in cols) d[[c]] <- blank_to_na(d[[c]])
      for (c in cols) d[[c]] <- pw_fill_down(d[[c]])
      after <- sum(vapply(cols, function(c) sum(is.na(d[[c]])), 0L))
      clean_result(d, clean_log(paste(cols, collapse = ", "), "Blank cells filled with the value above (e.g. merged cells from Excel)", before - after),
                   c(sprintf('for (c in %s) d[[c]][!is.na(d[[c]]) & trimws(d[[c]]) == ""] <- NA', code_vec(cols)),
                     sprintf('for (c in %s) for (i in seq_len(nrow(d))[-1]) if (is.na(d[[c]][i])) d[[c]][i] <- d[[c]][i - 1]', code_vec(cols))))
    },
    excel_dates = {
      logs <- list(); code <- character()
      for (c in intersect(st$columns %||% character(), names(d))) {
        x <- suppressWarnings(as.numeric(d[[c]])); ok <- !is.na(x)
        d[[c]] <- as.character(pw_excel_date(x))
        logs[[length(logs) + 1]] <- clean_log(c, "Excel date numbers converted to dates (day 1 = 1 Jan 1900)", sum(ok))
        code <- c(code, sprintf('x <- as.numeric(d[[%s]]); x[!is.na(x) & x == 60] <- NA; d[[%s]] <- as.character(as.Date(ifelse(!is.na(x) & x < 60, x + 1, x), origin = "1899-12-30"))', dq(c), dq(c)))
      }
      clean_result(d, if (length(logs)) do.call(rbind, logs) else clean_log("(none)", "No date columns chosen", 0L), code)
    },
    na_codes = {
      codes <- trimws(strsplit(st$codes %||% "", "[,;]")[[1]]); codes <- codes[nzchar(codes)]
      if (!length(codes)) return(clean_result(d, clean_log("(none)", "No missing-value codes given", 0L), character()))
      cols <- if (length(st$columns)) intersect(st$columns, names(d)) else names(d); n <- 0L
      for (c in cols) { v <- d[[c]]; hit <- !is.na(v) & trimws(as.character(v)) %in% codes; n <- n + sum(hit); v[hit] <- NA; d[[c]] <- v }
      clean_result(d, clean_log(if (length(st$columns)) paste(cols, collapse = ", ") else "(all columns)", sprintf("Missing-value codes set to missing: %s", paste(codes, collapse = ", ")), n),
                   sprintf("for (c in %s) d[[c]][!is.na(d[[c]]) & trimws(as.character(d[[c]])) %%in%% %s] <- NA",
                           if (length(st$columns)) code_vec(cols) else "names(d)", code_vec(codes)))
    },
    dupes = {
      keys <- intersect(st$columns %||% character(), names(d)); by <- if (length(keys)) keys else names(d)
      dup <- duplicated(d[by]); n <- sum(dup); d <- d[!dup, , drop = FALSE]; rownames(d) <- NULL
      clean_result(d, clean_log(if (length(keys)) paste(keys, collapse = ", ") else "(all columns)",
                                sprintf("Duplicate rows removed (the first copy kept)%s", if (length(keys)) " (same values in the key columns)" else " (identical in every column)"), n),
                   c(if (length(keys)) sprintf("d <- d[!duplicated(d[%s]), , drop = FALSE]", code_vec(keys)) else "d <- d[!duplicated(d), , drop = FALSE]", "rownames(d) <- NULL"))
    },
    drop_na = {
      cols <- intersect(st$columns %||% character(), names(d)); if (!length(cols)) return(clean_result(d, clean_log("(none)", "No columns chosen", 0L), character()))
      n0 <- nrow(d); for (c in cols) d[[c]] <- blank_to_na(d[[c]])
      d <- d[stats::complete.cases(d[cols]), , drop = FALSE]
      clean_result(d, clean_log(paste(cols, collapse = ", "), "Rows with a missing value in these columns removed", n0 - nrow(d)),
                   sprintf("d <- d[stats::complete.cases(d[%s]), , drop = FALSE]", code_vec(cols)))
    },
    stop("Unknown cleaning step: ", st$step))
}

# Spellings of one category that differ only in capitals or spaces ("Male", "male ", "MALE"),
# each mapped to the most common spelling. Returns data.frame(from, to, n).
category_merges <- function(v, target = c("common", "sentence", "lower", "upper")) {
  target <- match.arg(target)
  v <- as.character(v); v <- v[!is.na(v) & trimws(v) != ""]
  if (!length(v)) return(data.frame(from = character(), to = character(), n = integer()))
  tab <- table(v)
  out <- lapply(split(names(tab), tolower(pw_squish(names(tab)))), function(sp) {
    if (length(sp) < 2) return(NULL)
    base <- pw_squish(sp[1])
    to <- switch(target,
      # the most common spelling; on a tie, Capitalised, then one without stray spaces
      common = sp[order(-tab[sp], !grepl("^[[:upper:]][^[:upper:]]*$", pw_squish(sp)), nchar(sp) != nchar(pw_squish(sp)))][1],
      sentence = paste0(toupper(substr(tolower(base), 1, 1)), substring(tolower(base), 2)),
      lower = tolower(base), upper = toupper(base))
    from <- setdiff(sp, to); if (!length(from)) return(NULL)
    data.frame(from = from, to = to, n = as.integer(tab[from]))
  })
  out <- do.call(rbind, Filter(Negate(is.null), out))
  if (is.null(out)) data.frame(from = character(), to = character(), n = integer()) else out
}

# What each step would find, before anything is changed (for the cleaning panel)
clean_scan <- function(d) {
  d <- as.data.frame(d, check.names = FALSE, stringsAsFactors = FALSE); db <- d; db[] <- lapply(db, blank_to_na)
  tc <- text_cols(d); cc <- tc[vapply(tc, function(c) is_category_text(d[[c]]), TRUE)]
  list(
    names_messy = sum(names(d) != make.unique(gsub("\\s+", " ", trimws(names(d))), sep = "_")),
    empty_rows = sum(rowSums(!is.na(db)) == 0), empty_cols = names(db)[vapply(db, function(v) all(is.na(v)), TRUE)],
    constant = pw_constant_cols(d),
    spaces = sum(vapply(tc, function(c) { v <- as.character(d[[c]]); sum(!is.na(v) & v != tidy_spaces(v)) }, 0L)),
    free_text = tc[vapply(tc, function(c) is_free_text(d[[c]]), TRUE)],
    categories = Filter(function(m) nrow(m) > 0, lapply(stats::setNames(cc, cc), function(c) category_merges(d[[c]]))),
    # fill-down only for block labels: a category column where at least 30% of the rows below the first label are blank
    blanks_below = cc[vapply(cc, function(c) { v <- db[[c]]; i <- which(!is.na(v)); length(i) >= 2 && mean(is.na(v[min(i):length(v)])) >= 0.3 }, TRUE)],
    text_dates = tc[vapply(tc, function(c) { v <- as.character(d[[c]]); v <- v[!is.na(v) & trimws(v) != ""]
      length(v) >= 2 && !is_free_text(v) && stats::median(nchar(v)) <= 20 && !is.null(parse_dates(v)) }, TRUE)],
    excel_dates = names(d)[vapply(d, function(v) { x <- suppressWarnings(as.numeric(v)); x <- x[!is.na(x)]
      length(x) >= 2 && all(x == round(x)) && all(x > 20000 & x < 60000) }, TRUE)],
    dup_rows = sum(duplicated(d)),
    codes = Filter(function(x) length(x) > 0, lapply(d, function(v) { u <- unique(trimws(as.character(v)))
      c(intersect(u, c("-99", "-999", "999", "9999", "-9", "-1", ".", "?", "x", "X")), u[tolower(u) %in% setdiff(MISSING_WORDS, c("", ".", "?", "-"))]) })))
}

# A complete R script that repeats the cleaning on the original data (embedded, so it runs
# anywhere), ending with the cleaned table in `d`.
cleaning_script <- function(raw, code, source = "original data") {
  raw <- as.data.frame(raw, check.names = FALSE, stringsAsFactors = FALSE)
  raw[] <- lapply(raw, function(v) if (inherits(v, c("Date", "POSIXt")) || is.factor(v)) as.character(v) else v)
  # read.csv drops carriage returns inside text cells (Windows line endings): embed them as a token and restore
  has_cr <- any(vapply(raw, function(v) is.character(v) && any(grepl("\r", v, fixed = TRUE)), TRUE))
  tok <- "<CR>"; while (has_cr && any(vapply(raw, function(v) is.character(v) && any(grepl(tok, v, fixed = TRUE)), TRUE))) tok <- paste0("<", tok, ">")
  if (has_cr) raw[] <- lapply(raw, function(v) if (is.character(v)) gsub("\r", tok, v, fixed = TRUE) else v)
  c("# Plotwise data cleaning script",
    sprintf("# Source: %s; generated %s", source, format(Sys.time(), "%Y-%m-%d %H:%M")),
    { need <- c(if (any(grepl("janitor::", unlist(code), fixed = TRUE))) "janitor", if (any(grepl("lubridate::", unlist(code), fixed = TRUE))) "lubridate")
      if (length(need)) sprintf("# Packages: %s (install.packages(%s))", paste(need, collapse = ", "), code_vec(need)) else "# Needs only base R" },
    "",
    "# Original data, exactly as loaded",
    sprintf("d <- read.csv(text = %s, check.names = FALSE, stringsAsFactors = FALSE, na.strings = \"NA\",\n              colClasses = %s)",
            raw_string(exact_csv(raw)), code_vec(vapply(raw, function(v) if (is.factor(v)) "character" else class(v)[1], ""))),
    if (has_cr) sprintf("d[] <- lapply(d, function(v) if (is.character(v)) gsub(%s, \"\\r\", v, fixed = TRUE) else v)   # restore Windows line endings", dq(tok)),
    "",
    "# Cleaning steps, in the order they were applied",
    if (length(code)) code else "# (no changes)",
    "",
    "print(head(d))",
    "# write.csv(d, \"cleaned_data.csv\", row.names = FALSE)")
}
