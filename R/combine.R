# Combining run files ----------------------------------------------------------------------------
# Batches, plates and runs often come as separate files (one export per run). These functions read
# each file, bring it to one row per sample, and stack the files into one table with a batch / run
# column, reporting everything that needed a decision:
#   * layout: samples in rows, or features in rows with label rows on top (the MetaboAnalyst
#     format: "Samples" header row, then "Class" / "Label" / "Batch" rows, then one row per feature);
#   * variable names that differ only in case, spaces or trailing underscores are matched;
#   * variables missing from some files are kept (missing values there) and listed;
#   * samples that appear again with identical values (e.g. a file that already combines earlier
#     runs) are kept once; the same sample name with different values is kept twice, renamed;
#   * batch names: the file name, or the batch labels a combined file gives the same samples.

META_ROW_NAMES <- c("class", "label", "labels", "group", "groups", "condition", "batch", "run", "plate", "type", "sample type",
                    "order", "injection order", "run order", "time", "visit", "day", "subject", "sex", "factor")
SAMPLE_HEADERS <- c("samples", "sample", "sample name", "sample id", "name", "id", "sampleid", "filename", "file")

#' Read one run file as character cells (keeps the layout exactly as written)
read_cells <- function(path, name) {
  ext <- tolower(tools::file_ext(name))
  if (ext %in% c("xlsx", "xls"))
    return(as.data.frame(readxl::read_excel(excel_path(path), col_names = FALSE, col_types = "text", .name_repair = "minimal"), stringsAsFactors = FALSE))
  first <- readLines(path, n = 50, warn = FALSE)
  sep <- if (ext == "txt" || any(grepl("\t", first))) "\t" else if (sum(grepl(";", first)) > sum(grepl(",", first))) ";" else ","
  utils::read.table(path, sep = sep, header = FALSE, colClasses = "character", quote = "\"", comment.char = "", fill = TRUE,
                    na.strings = c("", "NA"), check.names = FALSE, stringsAsFactors = FALSE, encoding = "UTF-8")
}

#' One run file -> data frame with one row per sample. Returns list(data, layout).
read_run_table <- function(path, name) {
  x <- read_cells(path, name)
  x <- x[rowSums(!is.na(x) & trimws(as.matrix(x)) != "") > 0, colSums(!is.na(x) & trimws(as.matrix(x)) != "") > 0, drop = FALSE]
  lab <- tolower(trimws(as.character(x[[1]])))
  if (nrow(x) >= 3 && lab[1] %in% SAMPLE_HEADERS && lab[2] %in% META_ROW_NAMES) {
    # features in rows (MetaboAnalyst style): label rows directly under the sample header
    k <- 2; while (k < nrow(x) && lab[k + 1] %in% META_ROW_NAMES) k <- k + 1
    meta <- lapply(2:k, function(i) trimws(as.character(unlist(x[i, -1]))))
    names(meta) <- tools::toTitleCase(trimws(as.character(x[[1]][2:k])))
    feat <- trimws(as.character(x[[1]][-(1:k)]))
    vals <- as.matrix(x[-(1:k), -1, drop = FALSE])
    num <- matrix(suppressWarnings(as.numeric(gsub(",", "", vals))), nrow(vals))
    d <- data.frame(Sample = trimws(as.character(unlist(x[1, -1]))), meta, t(num), check.names = FALSE, stringsAsFactors = FALSE)
    names(d) <- c("Sample", names(meta), feat)
    return(list(data = d, layout = "Features in rows (MetaboAnalyst layout), turned to one row per sample"))
  }
  d <- read_any(path, name)
  list(data = as.data.frame(d, check.names = FALSE), layout = "One row per sample")
}

#' Key used to match variable names across files
name_key <- function(x) tolower(gsub("[_ .]+$", "", gsub("\\s+", " ", trimws(x))))

#' Stack run tables. tables = list of data frames (one row per sample), labels = one batch / run
#' name per table. Returns list(data, files (one row per file), notes, renamed (name matches)).
combine_runs <- function(tables, labels, run_col = "Batch") {
  stopifnot(length(tables) == length(labels))
  notes <- character(); add <- function(...) notes <<- c(notes, sprintf(...))
  # sample-id column of each table
  sid <- function(d) { nm <- names(d); hit <- nm[tolower(nm) %in% SAMPLE_HEADERS]; if (length(hit)) hit[1] else nm[!vapply(d, is.numeric, TRUE)][1] %||% nm[1] }
  # canonical variable names: first spelling seen
  canon <- list(); renamed <- data.frame(File = character(), From = character(), To = character(), stringsAsFactors = FALSE)
  run_key <- tolower(run_col)
  tabs <- lapply(seq_along(tables), function(i) {
    d <- as.data.frame(tables[[i]], check.names = FALSE, stringsAsFactors = FALSE)
    s <- sid(d); names(d)[names(d) == s] <- "Sample"
    own <- names(d)[tolower(names(d)) %in% c("batch", "run", "plate") & names(d) != "Sample"]
    if (length(own)) names(d)[names(d) == own[1]] <- run_col
    for (j in seq_along(d)) { nm <- names(d)[j]; if (nm %in% c("Sample", run_col)) next
      k <- name_key(nm)
      if (is.null(canon[[k]])) canon[[k]] <<- nm
      else if (canon[[k]] != nm) { renamed[nrow(renamed) + 1, ] <<- list(labels[i], nm, canon[[k]]); names(d)[j] <- canon[[k]] } }
    if (!(run_col %in% names(d)) || all(is.na(d[[run_col]]) | trimws(d[[run_col]]) == "")) d[[run_col]] <- labels[i]
    d$.file <- labels[i]; d$.fileno <- i
    d
  })
  # batch names: a combined file may give the batches their own names (e.g. B1 for batch_1.csv)
  key_of <- function(d) { v <- d[, setdiff(names(d), c("Sample", run_col, ".file", ".fileno")), drop = FALSE]
    v <- v[vapply(v, is.numeric, TRUE)]; paste(d$Sample, apply(signif(as.matrix(v), 8), 1, paste, collapse = "|")) }
  keys <- lapply(tabs, key_of)
  for (i in seq_along(tabs)) for (j in seq_along(tabs)) if (i != j) {
    hit <- match(keys[[i]], keys[[j]])
    if (sum(!is.na(hit)) >= 2 && length(unique(tabs[[i]][[run_col]])) == 1 && tabs[[i]][[run_col]][1] == labels[i]) {
      other <- unique(tabs[[j]][[run_col]][hit[!is.na(hit)]])
      if (length(other) == 1 && other != labels[i]) { tabs[[i]][[run_col]] <- other; add("Batch name for %s taken from %s: %s.", labels[i], labels[j], other) }
    }
  }
  all_cols <- unique(unlist(lapply(tabs, names)))
  d <- do.call(rbind, lapply(tabs, function(t) { for (m in setdiff(all_cols, names(t))) t[[m]] <- if (m %in% c("Sample", run_col, ".file")) NA_character_ else NA; t[all_cols] }))
  rownames(d) <- NULL
  # repeated samples
  k <- unlist(keys)
  dup <- duplicated(k)
  files <- data.frame(File = labels, Layout = vapply(tables, function(t) attr(t, "layout") %||% "", ""), Samples = vapply(tables, nrow, 0L),
                      Variables = vapply(tabs, function(t) sum(vapply(t, is.numeric, TRUE)) - 1L, 0L),
                      `Repeated samples dropped` = as.integer(tapply(dup, factor(d$.file, levels = labels), sum)), check.names = FALSE)
  if (any(dup)) {
    for (f in labels[files$`Repeated samples dropped` > 0]) {
      src <- unique(d$.file[!dup & k %in% k[dup & d$.file == f]])
      add("%s repeats %d sample(s) already in %s with identical values; each was kept once.", f, sum(dup & d$.file == f), paste(src, collapse = ", "))
    }
    d <- d[!dup, , drop = FALSE]
  }
  same_name <- d$Sample[duplicated(paste(d$Sample)) & !is.na(d$Sample)]
  if (length(same_name)) {
    clash <- d$Sample %in% same_name
    d$Sample[clash] <- sprintf("%s (%s)", d$Sample[clash], d$.file[clash])
    add("%d sample name(s) occur in more than one file with different values (%s); they were renamed with the file name.", length(unique(same_name)), paste(utils::head(unique(same_name), 5), collapse = ", "))
  }
  vars <- setdiff(names(d)[vapply(d, is.numeric, TRUE)], ".fileno")
  miss <- lapply(labels, function(f) { t <- tabs[[match(f, labels)]]; setdiff(vars, names(t)) })
  for (i in seq_along(labels)) if (length(miss[[i]])) add("%s has no %s (missing values there).", labels[i], paste(utils::head(miss[[i]], 6), collapse = ", "))
  if (nrow(renamed)) add("Variable names matched despite small differences: %s.", paste(unique(sprintf("'%s' = '%s'", renamed$From, renamed$To)), collapse = "; "))
  meta <- setdiff(names(d)[!vapply(d, is.numeric, TRUE)], c("Sample", run_col, ".file"))
  d <- d[c("Sample", run_col, meta, vars)]
  rownames(d) <- NULL
  list(data = d, files = files, notes = notes, renamed = renamed)
}

#' Read and combine several run files. paths/names as from a multiple fileInput.
read_runs <- function(paths, names, run_col = "Batch") {
  rt <- lapply(seq_along(paths), function(i) { r <- read_run_table(paths[i], names[i]); structure(r$data, layout = r$layout) })
  combine_runs(rt, tools::file_path_sans_ext(basename(names)), run_col)
}

#' Samples whose overall signal is far from the rest of their batch (e.g. a failed or diluted
#' injection): the median of log10 values per sample, compared with the median of its batch.
#' Returns data.frame(Sample, Batch, `Signal vs batch (fold)`) for samples beyond `fold`.
sample_signal_outliers <- function(X, batch, samples, fold = 5) {
  X <- as.matrix(X); X[!is.finite(X) | X <= 0] <- NA
  if (!ncol(X) || all(is.na(X))) return(data.frame(Sample = character(), Batch = character(), `Signal vs batch (fold)` = numeric(), check.names = FALSE))
  m <- apply(log10(X), 1, stats::median, na.rm = TRUE)
  ref <- stats::ave(m, batch, FUN = function(v) stats::median(v, na.rm = TRUE))
  f <- 10^(m - ref); bad <- is.finite(f) & (f < 1 / fold | f > fold)
  data.frame(Sample = samples[bad], Batch = as.character(batch)[bad], `Signal vs batch (fold)` = signif(f[bad], 2), check.names = FALSE)
}

#' Pairs of variables that are (nearly) the same measurement: the same value (within 2%) in at
#' least 95% of samples, e.g. isobaric compounds the software reported under two names.
#' Returns data.frame(A, B, `Same value in (%)`).
duplicate_variables <- function(X, tol = 0.02, share = 0.95) {
  X <- as.matrix(as.data.frame(X, check.names = FALSE)); nm <- colnames(X)
  out <- data.frame(A = character(), B = character(), `Same value in (%)` = numeric(), check.names = FALSE)
  if (ncol(X) < 2) return(out)
  med <- apply(X, 2, stats::median, na.rm = TRUE); o <- order(med); X <- X[, o, drop = FALSE]; nm <- nm[o]; med <- med[o]
  for (i in seq_len(ncol(X) - 1)) for (j in (i + 1):ncol(X)) {
    if (!is.finite(med[i]) || !is.finite(med[j]) || med[j] > med[i] * (1 + tol) + 1e-12) break      # sorted by median: later ones differ more
    a <- X[, i]; b <- X[, j]; ok <- is.finite(a) & is.finite(b); if (sum(ok) < 3) next
    same <- mean(abs(a[ok] - b[ok]) <= tol * pmax(abs(a[ok]), abs(b[ok])))
    if (same >= share) out[nrow(out) + 1, ] <- list(nm[i], nm[j], round(100 * same, 1))
  }
  out
}

#' qPCR: stack standardised well tables from several runs; a file without a Run column becomes
#' its own run (named after the file), so inter-run calibration can align them.
#' replicates says what the same sample name in different files means:
#'   "technical"  the same sample (same cDNA) re-run: names kept, so its wells are averaged;
#'   "biological" separate experiments (new cultures / animals): each file's samples get the file
#'                name ("parent (run 2)"), so they count as separate biological replicates;
#'   "different"  different samples or genes in each file: names kept (nothing is shared).
#' Inter-run calibrators (Type IRC) always keep their name: they are the same sample by design.
combine_qpcr_runs <- function(tables, labels, replicates = c("technical", "biological", "different")) {
  replicates <- match.arg(replicates)
  out <- do.call(rbind, lapply(seq_along(tables), function(i) { t <- tables[[i]]
    if (all(t$Run %in% c("", "1"))) t$Run <- labels[i] else t$Run <- paste(labels[i], t$Run, sep = ": ")
    if (replicates == "biological") { u <- t$Type == "Unknown" & t$Sample != ""; t$Sample[u] <- sprintf("%s (%s)", t$Sample[u], labels[i]) }
    t }))
  rownames(out) <- NULL; out
}

#' Sample names (wells of type Unknown) that occur in more than one of the run tables
qpcr_shared_samples <- function(tables) {
  s <- lapply(tables, function(t) unique(t$Sample[t$Type == "Unknown" & t$Sample != ""]))
  tb <- table(unlist(s)); names(tb)[tb > 1]
}
