# Flexible module tables ---------------------------------------------------------------------
# Module tables (assays, model organisms, enzyme kinetics, ...) are ordinary data frames the user
# can reshape: add, rename and remove columns, stack wide columns into rows. Assay analyses find
# their columns by name; instead of forcing the lab's headers to match, the user matches their
# own columns to what the analysis needs, and several columns can together define the groups
# (e.g. Genotype and Sex). Everything here is Shiny-free (see docs/STUDY_DESIGN_ENGINE.md, phase 1).

# ---- column operations ---------------------------------------------------------------------

# A column name not already in `existing`: "New column", "New column 2", ...
unique_col_name <- function(name, existing) {
  name <- trimws(name %||% ""); if (!nzchar(name)) name <- "New column"
  if (!name %in% existing) return(name)
  i <- 2L; while (paste(name, i) %in% existing) i <- i + 1L
  paste(name, i)
}

# Insert, remove or rename a column. `idx` is the 1-based column the user clicked.
# Returns list(data, col = index of the affected column, changed, message).
df_col_op <- function(d, op = c("insert_left", "insert_right", "remove", "rename"), idx, name = NULL) {
  op <- match.arg(op)
  d <- as.data.frame(d, check.names = FALSE, stringsAsFactors = FALSE)
  k <- ncol(d)
  if (!is.finite(idx) || idx < 1 || idx > max(1L, k)) return(list(data = d, col = NA_integer_, changed = FALSE, message = "No column selected."))
  idx <- as.integer(idx)
  if (op %in% c("insert_left", "insert_right")) {
    at <- if (op == "insert_left") idx else idx + 1L
    nm <- unique_col_name(name, names(d))
    new <- stats::setNames(data.frame(rep(NA, nrow(d)), check.names = FALSE), nm)
    left <- d[, seq_len(at - 1L), drop = FALSE]; right <- d[, setdiff(seq_len(k), seq_len(at - 1L)), drop = FALSE]
    out <- cbind(left, new, right)
    names(out) <- c(names(left), nm, names(right))
    return(list(data = out, col = at, changed = TRUE, message = sprintf("Added column '%s'.", nm)))
  }
  if (op == "remove") {
    if (k <= 1) return(list(data = d, col = idx, changed = FALSE, message = "A table needs at least one column."))
    gone <- names(d)[idx]
    return(list(data = d[, -idx, drop = FALSE], col = min(idx, k - 1L), changed = TRUE, message = sprintf("Removed column '%s'.", gone)))
  }
  new_nm <- trimws(name %||% "")
  if (!nzchar(new_nm)) return(list(data = d, col = idx, changed = FALSE, message = "A column name cannot be empty."))
  if (identical(new_nm, names(d)[idx])) return(list(data = d, col = idx, changed = FALSE, message = ""))
  if (new_nm %in% names(d)[-idx]) return(list(data = d, col = idx, changed = FALSE, message = sprintf("There is already a column called '%s'.", new_nm)))
  old <- names(d)[idx]; names(d)[idx] <- new_nm
  list(data = d, col = idx, changed = TRUE, message = sprintf("Renamed '%s' to '%s'.", old, new_nm))
}

# ---- what an assay needs -------------------------------------------------------------------

# Find a column by name (any case). Shared by every module; droso_pick_col() is the same.
pick_col <- function(df, candidates, default = NULL) {
  lo <- tolower(names(df))
  for (cnd in candidates) {
    idx <- which(lo == tolower(cnd))[1]
    if (!is.na(idx)) return(names(df)[idx])
  }
  default
}

COL_PICKERS <- c("pick_col", "droso_pick_col")

# Roles given by position (`time_col = 1`): what they are called and the names labs use.
POS_ROLES <- list(
  time = list(label = "Time", cand = c("Time", "Time_s", "Time_min", "Seconds", "Minutes", "t")),
  temp = list(label = "Temperature", cand = c("Temperature", "Temp", "Temp_C", "Temp_K", "Celsius", "Kelvin", "T")),
  resp = list(label = "Signal (response)", cand = c("Signal", "Response", "Fluorescence", "Ratio", "Absorbance", "Intensity")),
  rate = list(label = "Rate", cand = c("Rate", "Rate_constant", "k", "kobs")),
  conc = list(label = "Concentration", cand = c("Concentration", "Conc", "c")),
  kcr = list(label = "Kc/R", cand = c("Kc/R", "KcR", "Kc_R")))

# The columns an analysis function needs, read from its own code, so no list is kept by hand:
#  * every pick_col(df, c("Name", "Synonym", ...)) call is a role found by name (the first name is
#    the one the analysis uses);
#  * every argument such as `time_col = 1` is a role found by position;
#  * functions of the package that receive the same table are read too (e.g. droso_expand_lifespan).
# A role whose names include "Group" can be made from several columns (e.g. Genotype and Sex).
# Returns data.frame(role, label, candidates (list), groupable, position (NA = by name)).
assay_schema <- function(fun) {
  if (is.character(fun)) fun <- get(fun, mode = "function")
  env <- environment(fun) %||% globalenv()
  found <- list(); seen <- COL_PICKERS
  walk <- function(e, tbl) {
    if (is.call(e)) {
      f <- e[[1]]; fn <- if (is.name(f)) as.character(f) else ""
      args <- as.list(e)[-1]
      if (fn %in% COL_PICKERS && length(e) >= 3) {
        cand <- tryCatch(eval(e[[3]], baseenv()), error = function(err) NULL)
        if (is.character(cand) && length(cand)) found[[length(found) + 1L]] <<- cand
      } else if (nzchar(fn) && !fn %in% seen && any(vapply(args, function(a) identical(a, as.name(tbl)), TRUE))) {
        h <- tryCatch(get(fn, envir = env, mode = "function"), error = function(err) NULL)
        if (!is.null(h) && identical(environment(h), env)) {      # only the package's own helpers
          seen <<- c(seen, fn); fm <- names(formals(h))
          pos <- which(vapply(args, function(a) identical(a, as.name(tbl)), TRUE))[1]
          walk(body(h), if (!is.null(names(args)) && nzchar(names(args)[pos])) names(args)[pos] else fm[min(pos, length(fm))])
        }
      }
      for (i in seq_along(args)) if (!identical(args[[i]], quote(expr = ))) walk(args[[i]], tbl)
    } else if (is.pairlist(e) || is.expression(e) || is.list(e)) {
      args <- as.list(e)
      for (i in seq_along(args)) if (!identical(args[[i]], quote(expr = ))) walk(args[[i]], tbl)
    }
  }
  walk(body(fun), names(formals(fun))[1])
  first <- vapply(found, `[[`, "", 1)
  keep <- !duplicated(first); found <- found[keep]; first <- first[keep]
  out <- data.frame(role = first, label = gsub("_", " ", first), stringsAsFactors = FALSE)
  out$candidates <- found
  out$groupable <- vapply(found, function(c) "group" %in% tolower(c), TRUE)
  out$position <- rep(NA_integer_, nrow(out))
  fm <- formals(fun); pc <- names(fm)[grepl("_col$", names(fm)) & vapply(fm, function(v) is.numeric(v) && length(v) == 1, TRUE)]
  for (a in pc) {
    id <- sub("_col$", "", a); info <- POS_ROLES[[id]] %||% list(label = id, cand = id)
    row <- data.frame(role = a, label = info$label, stringsAsFactors = FALSE)
    row$candidates <- list(info$cand); row$groupable <- FALSE; row$position <- as.integer(fm[[a]])
    out <- rbind(out, row)
  }
  out
}

norm_name <- function(x) gsub("[^a-z0-9]", "", tolower(x))

# Extra names labs use for the same thing, by the kind of role (matched on normalised names).
COL_SYNONYMS <- list(
  group = c("group", "genotype", "treatment", "strain", "line", "condition", "cross", "diet", "drug"),
  vial = c("vial", "replicate", "rep", "tube", "bottle", "cage", "chamber", "biologicalreplicate", "vialno", "vialid"),
  sex = c("sex", "gender"),
  id = c("flyid", "fly", "animal", "animalid", "individual", "subject", "sampleid", "mouse", "mice", "rat", "fish", "larva", "embryo", "patient", "id", "animalno", "mouseid", "ratid"),
  event = c("event", "status", "death", "died", "dead", "censor", "censored", "outcome01"),
  replicate = c("replicate", "rep", "clutch", "dish", "plate", "well", "batch", "litter", "cage"),
  treatment = c("treatment", "treat", "treated", "exposure", "exposed", "drug", "intervention"),
  total = c("total", "n", "ntotal", "ntested", "tested", "fliestested", "nflies", "numberofflies", "flies", "alive", "totalalive"),
  passed = c("passed", "climbed", "npassed", "nclimbed", "crossed", "success", "successes"),
  dead = c("dead", "deaths", "ndead", "died"),
  age = c("age", "agedays", "ageday", "ageindays", "day", "days"))

role_kind <- function(cand) {
  nc <- norm_name(cand)
  for (k in names(COL_SYNONYMS)) if (any(nc %in% COL_SYNONYMS[[k]])) return(k)
  ""
}

# Best guess for one role among `nms`: exact name (any case), then the same name ignoring spaces,
# units and punctuation ("Age (days)" = "Age_Days"), then a name that starts with or contains an
# accepted name ("Vial no." -> "Vial", "No. passed" -> "Passed"), then lab synonyms ("Line" -> Group).
guess_one <- function(nms, cand, used = character()) {
  nn <- norm_name(nms); nc <- norm_name(cand)
  pick <- function(test) { hit <- which(test & !nms %in% used); if (length(hit)) nms[hit[1]] else NULL }
  for (cn in cand) { h <- pick(tolower(nms) == tolower(cn)); if (!is.null(h)) return(h) }
  for (x in nc) { h <- pick(nn == x); if (!is.null(h)) return(h) }
  for (x in nc[nchar(nc) >= 3]) { h <- pick(startsWith(nn, x)); if (!is.null(h)) return(h) }
  for (x in nc[nchar(nc) >= 4]) { h <- pick(grepl(x, nn, fixed = TRUE)); if (!is.null(h)) return(h) }
  k <- role_kind(cand); if (nzchar(k)) return(pick(nn %in% COL_SYNONYMS[[k]]))
  NULL
}

# Guess every role of a schema. Each user column is used for at most one role; a role found by
# position keeps the column at that position when no name fits (as the analysis did before).
# Returns a named list role -> column ("" = none).
guess_col_map <- function(df, schema) {
  nms <- names(df); used <- character(); out <- list()
  for (i in seq_len(nrow(schema))) {
    hit <- guess_one(nms, schema$candidates[[i]], used)
    p <- schema$position[i] %||% NA_integer_
    if (is.null(hit) && is.finite(p) && p <= length(nms) && !nms[p] %in% used) hit <- nms[p]
    out[[schema$role[i]]] <- hit %||% ""
    if (!is.null(hit)) used <- c(used, hit)
  }
  out
}

# Pre-fill the column roles of a registry method (Model organisms, Advanced analyses) from the
# user's own headers: candidates come from the role's id and label; types are respected.
guess_roles <- function(d, roles) {
  if (!is.data.frame(d) || !length(roles)) return(list())
  used <- character(); out <- list()
  stop_words <- c("or", "and", "of", "the", "only", "if", "a", "in", "for", "not", "optional", "continuous", "yes", "no",
                  "binary", "count", "survival", "cox", "models", "model", "unpaired", "two", "groups", "same", "every", "row",
                  "empty", "never", "repeated", "each", "end", "on", "is", "be", "with", "per", "outcome")
  for (r in roles) {
    if (r$type %in% c("multi", "multi_num")) next
    allowed <- setdiff(adv_cols_for(d, r$type), used)
    lab <- trimws(sub("\\(.*$", "", r$label))
    words <- strsplit(gsub("[()%:]", " ", r$label), "[ /,]+")[[1]]
    words <- words[nchar(norm_name(words)) >= 2 & !tolower(words) %in% stop_words]
    hit <- guess_one(allowed, unique(c(r$id, lab)), used)                     # the whole label first
    for (w in words) { if (!is.null(hit)) break; hit <- guess_one(allowed, w, used) }   # then each word, in order
    if (!is.null(hit)) { out[[r$id]] <- hit; used <- c(used, hit) }
  }
  out
}

# The table the analysis sees: each role's chosen column renamed to the name the analysis uses.
# Several chosen columns are joined into a new one ("Mutant / Female"). Other columns that the
# analysis would mistake for a role are renamed "<name> (not used)", so only the user's choice counts.
# Columns not used by any role are kept unchanged.
apply_col_map <- function(df, schema, map) {
  df <- as.data.frame(df, check.names = FALSE, stringsAsFactors = FALSE)
  if (!nrow(schema)) return(df)
  src <- df; out <- df
  chosen <- lapply(schema$role, function(r) { v <- map[[r]] %||% character(); v[nzchar(v) & v %in% names(src)] })
  names(chosen) <- schema$role
  pos0 <- schema$position %||% rep(NA_integer_, nrow(schema))
  same <- schema$role[vapply(seq_len(nrow(schema)), function(i) { r <- schema$role[i]; ch <- chosen[[r]]
    if (is.na(pos0[i])) identical(ch, r) else length(ch) == 1 && identical(match(ch, names(src)), pos0[i]) }, TRUE)]   # already right
  # names the analysis would mistake for a role the user mapped elsewhere (or to nothing)
  all_cand <- tolower(unlist(schema$candidates[!schema$role %in% same & is.na(pos0)]))
  clash <- tolower(names(out)) %in% all_cand & !names(out) %in% same
  if (!any(clash) && all(lengths(chosen[setdiff(schema$role, same)]) == 0)) return(df)   # headers already match
  names(out)[clash] <- make.unique(paste(names(out)[clash], "(not used)"), sep = " ")
  pos <- schema$position %||% rep(NA_integer_, nrow(schema))
  taken <- integer()
  for (r in setdiff(schema$role[is.na(pos)], same)) {
    ch <- chosen[[r]]
    if (!length(ch)) next
    j <- match(ch[1], names(src))
    if (length(ch) == 1 && !j %in% taken) {
      # the chosen column itself takes the analysis' name (so analyses that use "all other numeric
      # columns", e.g. kinetics replicates, do not count it twice)
      if (r %in% names(out)[-j]) names(out)[names(out) == r] <- paste(r, "(not used)")
      names(out)[j] <- r; taken <- c(taken, j)
    } else {
      out[[r]] <- if (length(ch) == 1) src[[ch]] else do.call(paste, c(lapply(src[ch], function(v) trimws(as.character(v))), sep = " / "))
    }
  }
  # roles found by position: put the chosen column where the analysis looks for it
  pr <- which(!is.na(pos) & lengths(chosen) > 0)
  if (length(pr)) {
    cur <- names(out)
    want <- vapply(pr, function(i) { ch <- chosen[[schema$role[i]]][1]; m <- match(ch, names(src)); cur[m] }, "")
    rest <- setdiff(cur, want); ord <- character(length(cur)); ord[pos[pr]] <- want
    ord[ord == ""] <- rest[seq_len(sum(ord == ""))]
    out <- out[, ord, drop = FALSE]
  }
  out
}

# Plain-words description of a column map, for methods text and notes.
col_map_notes <- function(schema, map) {
  combo <- Filter(function(v) length(v) > 1, map[schema$role])
  vapply(names(combo), function(r) sprintf("%s = combinations of %s.", gsub("_", " ", r), paste(combo[[r]], collapse = " and ")), "")
}

# Combine several group columns for the registry methods (Advanced analyses, Model organisms):
# returns list(data, roles, note) with the combined column added and the role pointing at it.
combine_group_role <- function(data, roles, role_id = "group") {
  v <- roles[[role_id]]
  if (length(v) <= 1) return(list(data = data, roles = roles, note = NULL))
  nm <- unique_col_name(paste(v, collapse = " \u00d7 "), names(data))
  data[[nm]] <- do.call(paste, c(lapply(data[v], function(x) trimws(as.character(x))), sep = " / "))
  roles[[role_id]] <- nm
  list(data = data, roles = roles, note = sprintf("Groups are the combinations of %s.", paste(v, collapse = " and ")))
}
