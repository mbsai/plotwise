# Project persistence (.plotwise archive) & Style Theme JSON ---------------------------
# Saves and restores full Plotwise sessions as portable .plotwise zip archives
# (manifest.json + exact UTF-8 CSVs via exact_csv()), plus standalone Graph Style
# presets as .json files. Requires only base R, jsonlite (with shiny) and zip.

STYLE_KEYS <- c(
  "flip", "palette", "colors", "fill_style", "bar_alpha", "outline_mode", "outline_col",
  "patterns", "pattern_spacing", "pattern_lwd",
  "point_size", "point_alpha", "point_shape", "point_stroke", "jitter", "show_values",
  "bar_width", "line_width", "err_width", "center", "error", "show_points",
  "theme", "base_size", "font_family", "bold_titles", "axis_title_scale", "axis_text_scale",
  "bold_axis_text", "subtitle", "title_align", "caption_custom", "show_caption", "caption_align",
  "grid", "panel_border", "frame_lwd", "minor_ticks", "panel_bg", "aspect",
  "legend_pos", "legend_x", "legend_y", "legend_frame", "legend_layout", "legend_box", "legend_align", "legend_text_scale", "legend_title",
  "gap_title_x", "gap_title_y", "gap_ticks", "gap_legend",
  "vary_shapes", "custom_linetypes", "linetypes",
  "bar_connect", "bar_connect_col", "err_upper", "bar_sig_shade",
  "ba_mean", "rm_numeric_x", "rm_band", "actogram_double", "actogram_ymax", "actogram_one_colour",
  "peak_auto", "peak_n", "peak_prom", "peak_arrow",
  "y2_title", "y2_linetype", "top_x_label", "top_x_scale", "top_x_offset",
  "thresh_preset", "thresh_breaks", "thresh_cols",
  "curve_model", "curve_drop_mid", "curve_eq_box",
  "y_num_fmt", "x_num_fmt", "y_reverse", "x_reverse", "ref_linetype",
  "ridge_overlap", "ridge_median", "ridge_overlay", "waterfall_mode", "dumbbell_sort", "loess_span", "parallel_scale",
  "sig_style", "sig_size", "sig_spacing", "sig_offset",
  "width", "height", "dpi"
)

# Export a graph spec's visual style settings as pretty JSON
export_style_json <- function(spec) {
  if (is.null(spec) || !is.list(spec)) spec <- list()
  keep <- intersect(names(spec), STYLE_KEYS)
  st <- spec[keep]
  # Keep vector-valued fields JSON-array safe even when length == 1
  for (k in intersect(names(st), c("colors", "patterns", "linetypes"))) {
    if (length(st[[k]])) st[[k]] <- as.list(as.character(st[[k]]))
  }
  payload <- list(
    format = "plotwise_style",
    version = 1L,
    plotwise_version = tryCatch(pw_version(), error = function(e) "dev"),
    exported_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    style = st
  )
  jsonlite::toJSON(payload, auto_unbox = TRUE, null = "null", na = "null", pretty = TRUE, digits = NA)
}

# Import a saved .json style theme (accepts file path or raw JSON text)
import_style_json <- function(path) {
  txt <- if (length(path) == 1 && is.character(path) && file.exists(path)) {
    paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  } else if (length(path) == 1 && is.character(path) && grepl("^\\s*\\{", path)) {
    path
  } else {
    stop("Style file not found or unreadable.", call. = FALSE)
  }
  obj <- tryCatch(
    jsonlite::fromJSON(txt, simplifyVector = TRUE, simplifyDataFrame = FALSE),
    error = function(e) stop("Could not parse style JSON: ", conditionMessage(e), call. = FALSE)
  )
  if (!is.list(obj) || !identical(obj$format, "plotwise_style") || !is.list(obj$style)) {
    stop("This JSON file is not a Plotwise style theme (expected format = 'plotwise_style').", call. = FALSE)
  }
  st <- obj$style
  st <- st[intersect(names(st), STYLE_KEYS)]
  for (k in intersect(names(st), c("colors", "patterns"))) {
    if (!is.null(st[[k]])) st[[k]] <- as.character(unlist(st[[k]], use.names = FALSE))
  }
  st
}

# ---- Internal table / manifest helpers --------------------------------------------------

serialize_table_meta <- function(tbl) {
  if (is.null(tbl) || !is.list(tbl) || !is.data.frame(tbl$data)) return(NULL)
  d <- tbl$data
  classes <- vapply(d, function(v) {
    if (is.integer(v)) "integer"
    else if (is.numeric(v)) "numeric"
    else if (is.logical(v)) "logical"
    else "character"
  }, character(1))
  roles <- tbl$roles
  if (!is.null(roles) && !is.null(roles$predictors)) {
    roles$predictors <- as.list(as.character(roles$predictors))
  }
  pl <- if (is.data.frame(tbl$prep_log) && nrow(tbl$prep_log)) {
    lapply(seq_len(nrow(tbl$prep_log)), function(i) as.list(tbl$prep_log[i, , drop = FALSE]))
  } else NULL
  list(
    type = tbl$type,
    paired = isTRUE(tbl$paired),
    replicates = isTRUE(tbl$replicates),
    design = tbl$design,
    roles = roles,
    types = tbl$types,
    example = tbl$example,
    level_order = if (length(tbl$level_order)) as.list(as.character(tbl$level_order)) else NULL,
    col_classes = unname(classes),
    prep_log = pl,
    study = if (is.list(tbl$study) && is.data.frame(tbl$study$roles)) list(
      roles = lapply(seq_len(nrow(tbl$study$roles)), function(i) as.list(tbl$study$roles[i, , drop = FALSE])),
      unit_name = tbl$study$unit_name, sub_name = tbl$study$sub_name, unit_restart = isTRUE(tbl$study$unit_restart)) else NULL
  )
}

# The study description back from a project's JSON (NULL if there is none).
restore_study <- function(m) {
  if (is.null(m) || !length(m$roles)) return(NULL)
  g <- function(row, k) { v <- row[[k]]; if (is.null(v) || (is.list(v) && !length(v))) NA_character_ else as.character(unlist(v))[1] }
  roles <- study_roles_df(vapply(m$roles, g, "", "column"), vapply(m$roles, g, "", "role"), vapply(m$roles, g, "", "kind"), vapply(m$roles, g, "", "partner"))
  new_study(roles, unit_name = m$unit_name, sub_name = m$sub_name, unit_restart = isTRUE(m$unit_restart))
}

write_exact_table_csv <- function(df, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  txt <- exact_csv(df)
  con <- file(path, open = "wb")
  on.exit(close(con), add = TRUE)
  writeBin(charToRaw(enc2utf8(paste0(txt, "\n"))), con)
}

read_typed_table <- function(csv_path, meta) {
  cc <- unlist(meta$col_classes, use.names = FALSE)
  d <- utils::read.csv(
    csv_path,
    check.names = FALSE,
    stringsAsFactors = FALSE,
    colClasses = if (length(cc)) cc else NA,
    fileEncoding = "UTF-8"
  )
  roles <- meta$roles
  if (!is.null(roles) && !is.null(roles$predictors)) {
    roles$predictors <- as.character(unlist(roles$predictors, use.names = FALSE))
  }
  pl <- NULL
  if (!is.null(meta$prep_log) && length(meta$prep_log)) {
    pl <- do.call(rbind, lapply(meta$prep_log, function(row) {
      as.data.frame(row, stringsAsFactors = FALSE, check.names = FALSE)
    }))
    rownames(pl) <- NULL
  }
  out <- list(
    type = meta$type,
    paired = isTRUE(meta$paired),
    replicates = isTRUE(meta$replicates),
    data = d
  )
  if (!is.null(meta$design)) out$design <- meta$design
  if (!is.null(roles)) out$roles <- roles
  if (!is.null(meta$types)) out$types <- meta$types
  if (!is.null(meta$example)) out$example <- meta$example
  if (!is.null(meta$level_order)) out$level_order <- as.character(unlist(meta$level_order, use.names = FALSE))
  if (!is.null(pl)) out$prep_log <- pl
  if (!is.null(meta$study)) out$study <- restore_study(meta$study)
  out
}

clean_spec_for_json <- function(spec) {
  if (is.null(spec) || !is.list(spec)) return(NULL)
  out <- spec
  for (k in intersect(names(out), c("colors", "patterns", "group_order", "sig_pairs"))) {
    if (!is.null(out[[k]])) out[[k]] <- as.list(as.character(out[[k]]))
  }
  out
}

restore_spec_from_json <- function(spec, type = "column") {
  if (is.null(spec) || !is.list(spec)) return(default_spec(type))
  for (k in intersect(names(spec), c("colors", "patterns", "group_order", "sig_pairs"))) {
    if (!is.null(spec[[k]])) spec[[k]] <- as.character(unlist(spec[[k]], use.names = FALSE))
  }
  merge_spec(default_spec(type), spec)
}

clean_opts_for_json <- function(opts) {
  if (is.null(opts) || !is.list(opts)) return(list())
  drop <- intersect(names(opts), c("study_plan", "run_history"))
  out <- opts[setdiff(names(opts), drop)]
  for (k in intersect(names(out), c("roc_vars", "vol_groups"))) {
    if (!is.null(out[[k]])) out[[k]] <- as.list(as.character(out[[k]]))
  }
  out
}

restore_opts_from_json <- function(opts) {
  if (is.null(opts) || !is.list(opts)) return(list())
  for (k in intersect(names(opts), c("roc_vars", "vol_groups"))) {
    if (!is.null(opts[[k]])) opts[[k]] <- as.character(unlist(opts[[k]], use.names = FALSE))
  }
  opts
}

# ---- Public Save & Load -----------------------------------------------------------------

# Save current Plotwise workspace into a portable .plotwise zip archive
save_plotwise_project <- function(file, state) {
  tmp <- tempfile("pw_proj_")
  dir.create(tmp, recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)

  files <- character()
  tbl_meta <- serialize_table_meta(state$tbl)
  if (!is.null(tbl_meta)) {
    write_exact_table_csv(state$tbl$data, file.path(tmp, "data.csv"))
    files <- c(files, "data.csv")
  }

  last_run <- NULL
  if (!is.null(state$last_run) && !is.null(state$last_run$test)) {
    last_run <- list(
      test = as.character(state$last_run$test),
      opts = clean_opts_for_json(state$last_run$opts %||% list())
    )
  }

  panels_meta <- list()
  if (length(state$panels)) {
    for (i in seq_along(state$panels)) {
      pn <- state$panels[[i]]
      pmeta <- list(
        id = as.character(pn$id %||% paste0("panel_", i)),
        label = as.character(pn$label %||% sprintf("Panel %d", i)),
        source = as.character(pn$source %||% "main"),
        spec = clean_spec_for_json(pn$spec),
        result_test = if (!is.null(pn$result_test)) as.character(pn$result_test) else NULL,
        result_opts = clean_opts_for_json(pn$result_opts %||% list()),
        restorable = FALSE
      )
      if (identical(pmeta$source, "main") && !is.null(pn$tbl) && is.data.frame(pn$tbl$data)) {
        rel <- sprintf("panels/panel_%d.csv", i)
        write_exact_table_csv(pn$tbl$data, file.path(tmp, rel))
        files <- c(files, rel)
        pmeta$csv <- rel
        pmeta$tbl_meta <- serialize_table_meta(pn$tbl)
        pmeta$restorable <- TRUE
      } else if (identical(pmeta$source, "upload") && !is.null(pn$image$path) && file.exists(pn$image$path)) {
        rel <- sprintf("panels/panel_%d.%s", i, tolower(tools::file_ext(pn$image$path)) %||% "png")
        dir.create(dirname(file.path(tmp, rel)), showWarnings = FALSE, recursive = TRUE)
        file.copy(pn$image$path, file.path(tmp, rel), overwrite = TRUE)
        files <- c(files, rel)
        pmeta$image <- rel
        pmeta$crop <- as.numeric(pn$image$crop %||% c(0, 0, 0, 0))
        pmeta$restorable <- TRUE
      }
      panels_meta[[i]] <- pmeta
    }
  }

  manifest <- list(
    format = "plotwise_project",
    version = 1L,
    plotwise_version = tryCatch(pw_version(), error = function(e) "dev"),
    saved_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    tbl_meta = tbl_meta,
    preset_goal = state$preset_goal,
    preset_test = state$preset_test,
    spec = clean_spec_for_json(state$spec),
    last_run = last_run,
    study_plan = state$study_plan,
    run_history = state$run_history %||% list(),
    composer_opts = state$composer_opts %||% list(),
    panels_meta = panels_meta
  )

  m_json <- jsonlite::toJSON(manifest, auto_unbox = TRUE, null = "null", na = "null", pretty = TRUE, digits = NA)
  con <- file(file.path(tmp, "manifest.json"), open = "wb")
  writeBin(charToRaw(enc2utf8(paste0(m_json, "\n"))), con)
  close(con)
  files <- c("manifest.json", files)

  out_abs <- normalizePath(dirname(file), mustWork = FALSE)
  dir.create(out_abs, recursive = TRUE, showWarnings = FALSE)
  target <- file.path(out_abs, basename(file))
  if (file.exists(target)) unlink(target)
  zip::zip(target, files = files, root = tmp, mode = "mirror")
  invisible(target)
}

# Load a .plotwise zip archive back into Plotwise workspace state
load_plotwise_project <- function(file) {
  if (!file.exists(file)) stop("Project file does not exist.", call. = FALSE)
  ents <- tryCatch(zip::zip_list(file)$filename, error = function(e) NULL)
  if (is.null(ents) || !"manifest.json" %in% ents) {
    stop("Not a valid .plotwise project archive (missing manifest.json).", call. = FALSE)
  }
  # Reject zip-slip / unsafe archive paths before extracting
  bad_path <- any(grepl("(^/|\\\\|\\.\\.)", ents))
  if (bad_path) {
    stop("Rejected project archive: unsafe entry path detected.", call. = FALSE)
  }

  tmp <- tempfile("pw_load_")
  dir.create(tmp, recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)
  zip::unzip(file, exdir = tmp)

  m_path <- file.path(tmp, "manifest.json")
  manifest <- tryCatch(
    jsonlite::fromJSON(paste(readLines(m_path, warn = FALSE, encoding = "UTF-8"), collapse = "\n"),
                       simplifyVector = TRUE, simplifyDataFrame = FALSE),
    error = function(e) stop("Could not read manifest.json: ", conditionMessage(e), call. = FALSE)
  )
  if (!is.list(manifest) || !identical(manifest$format, "plotwise_project")) {
    stop("Invalid .plotwise manifest format.", call. = FALSE)
  }

  tbl <- NULL
  if (!is.null(manifest$tbl_meta) && "data.csv" %in% ents) {
    tbl <- read_typed_table(file.path(tmp, "data.csv"), manifest$tbl_meta)
  }

  last_run <- NULL
  result <- NULL
  if (!is.null(manifest$last_run) && !is.null(manifest$last_run$test) && !is.null(tbl)) {
    lr_opts <- restore_opts_from_json(manifest$last_run$opts %||% list())
    result <- tryCatch(run_analysis(tbl, manifest$last_run$test, lr_opts), error = function(e) NULL)
    if (!is.null(result)) {
      last_run <- list(
        test = manifest$last_run$test,
        opts = lr_opts,
        advice = tryCatch(advise(tbl, goal_for_test(manifest$last_run$test)), error = function(e) NULL)
      )
    }
  }

  sp <- if (!is.null(manifest$spec)) {
    restore_spec_from_json(manifest$spec, if (!is.null(tbl)) tbl$type else "column")
  } else NULL

  plan <- manifest$study_plan
  if (!is.null(plan) && !is.null(plan$planned_tests)) {
    plan$planned_tests <- as.character(unlist(plan$planned_tests, use.names = FALSE))
  }

  panels <- list()
  skipped <- 0L
  if (length(manifest$panels_meta)) {
    for (pm in manifest$panels_meta) {
      if (isTRUE(pm$restorable) && !is.null(pm$csv) && file.exists(file.path(tmp, pm$csv)) && !is.null(pm$tbl_meta)) {
        ptbl <- read_typed_table(file.path(tmp, pm$csv), pm$tbl_meta)
        pspec <- restore_spec_from_json(pm$spec, ptbl$type)
        popts <- restore_opts_from_json(pm$result_opts %||% list())
        pres <- if (!is.null(pm$result_test)) tryCatch(run_analysis(ptbl, pm$result_test, popts), error = function(e) NULL) else NULL
        pplot <- tryCatch(build_plot(ptbl, pspec, pres), error = function(e) NULL)
        if (!is.null(pplot)) {
          panels[[length(panels) + 1L]] <- composer_panel(
            id = pm$id, label = pm$label, plot = pplot, source = "main",
            tbl = ptbl, spec = pspec, result_test = pm$result_test, result_opts = popts
          )
        } else {
          skipped <- skipped + 1L
        }
      } else if (isTRUE(pm$restorable) && !is.null(pm$image) && file.exists(file.path(tmp, pm$image))) {
        keep <- tempfile(pattern = "pw_cmp_", fileext = paste0(".", tools::file_ext(pm$image)))   # the unzip folder is temporary
        file.copy(file.path(tmp, pm$image), keep)
        pn <- tryCatch(composer_image_panel(keep, pm$label, pm$id, crop = as.numeric(unlist(pm$crop %||% c(0, 0, 0, 0)))), error = function(e) NULL)
        if (!is.null(pn)) panels[[length(panels) + 1L]] <- pn else skipped <- skipped + 1L
      } else {
        skipped <- skipped + 1L
      }
    }
  }

  list(
    tbl = tbl,
    result = result,
    last_run = last_run,
    spec = sp,
    preset_goal = manifest$preset_goal,
    preset_test = manifest$preset_test,
    study_plan = plan,
    run_history = manifest$run_history %||% list(),
    composer_opts = manifest$composer_opts %||% list(),
    panels = panels,
    skipped_module_panels = skipped,
    saved_at = manifest$saved_at
  )
}
