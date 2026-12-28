# Specialised modules: qPCR (MIQE 2.0) and batch correction -----------------------------------
# Each module is a self-contained page with its own data grid, settings, results, graphs and
# exports. They hand data to the main Data/Graph/Analyze pages when the general tools fit
# better (e.g. "Open in graph editor").

# ---- shared helpers -------------------------------------------------------------------------
# Format a data frame for display: numbers to `digits`, p values in the chosen style.
mod_fmt <- function(df, digits = list(), p_cols = c("p", "p value")) {
  if (is.null(df) || !nrow(df)) return(df)
  for (nm in names(df)) {
    v <- df[[nm]]; if (!is.numeric(v)) next
    df[[nm]] <- if (nm %in% p_cols) ifelse(is.na(v), "", fmt_p(v))
      else { d <- digits[[nm]] %||% 2
        ifelse(is.na(v), "", formatC(v, format = if (d == "g") "g" else "f", digits = if (d == "g") 3 else d, big.mark = ",")) }
  }
  df
}
mod_table <- function(df, ...) shiny::HTML(knitr_table(mod_fmt(df, ...)))

notes_ui <- function(notes) {
  if (is.null(notes) || !nrow(notes)) return(shiny::div(class = "pw-check ok", shiny::icon("circle-check"), shiny::div("No problems found.")))
  ic <- c(danger = "circle-xmark", warning = "circle-exclamation", info = "circle-info")
  cl <- c(danger = "bad", warning = "warn", info = "info")
  ord <- order(match(notes$level, c("danger", "warning", "info")))
  shiny::div(class = "pw-checks", lapply(ord, function(i)
    shiny::div(class = paste("pw-check", cl[[notes$level[i]]]), shiny::icon(ic[[notes$level[i]]]), shiny::div(class = "small", notes$text[i]))))
}

# Download and pin a module graph. The size and format sit behind "Size and format" so the graph,
# not its export settings, fills the card (redesign 9 Dec 2026); every input keeps its id.
export_ui <- function(id, w = 7, h = 4, pin_id = NULL, open_id = NULL) shiny::div(class = "pw-mod-export",
  shiny::div(class = "d-flex flex-wrap align-items-center gap-2",
    shiny::downloadButton(paste0(id, "_dl"), "Download graph", class = "btn-sm btn-primary"),
    if (!is.null(pin_id)) shiny::actionButton(pin_id, "Pin to figure", icon = shiny::icon("thumbtack"), class = "btn-sm btn-outline-secondary"),
    if (!is.null(open_id)) shiny::actionButton(open_id, "Edit in Graph editor", icon = shiny::icon("pen-ruler"), class = "btn-sm btn-outline-secondary",
                                               title = "Open this graph's data on the Graph page, with every setting; a link there brings you back"),
    shiny::tags$details(class = "pw-export-more",
      shiny::tags$summary("Size and format"),
      shiny::div(class = "d-flex flex-wrap gap-2 align-items-end mt-2",
        shiny::numericInput(paste0(id, "_w"), "Width (in)", w, min = 2, max = 20, step = 0.5, width = "96px"),
        shiny::numericInput(paste0(id, "_h"), "Height (in)", h, min = 2, max = 20, step = 0.5, width = "96px"),
        shiny::sliderInput(paste0(id, "_dpi"), "Resolution (dpi)", min = 150, max = 1200, value = 300, step = 50, ticks = FALSE, width = "180px"),
        shiny::selectInput(paste0(id, "_fmt"), "Format", c(PNG = "png", TIFF = "tiff", PDF = "pdf", SVG = "svg"), width = "96px")))))

export_handler <- function(input, id, plot_fun, name) shiny::downloadHandler(
  filename = function() sprintf("%s.%s", name, input[[paste0(id, "_fmt")]] %||% "png"),
  content = function(file) {
    pw_log("INFO", "module_export", plot = id, format = input[[paste0(id, "_fmt")]])
    save_plot(plot_fun(), file, input[[paste0(id, "_fmt")]] %||% "png", input[[paste0(id, "_w")]] %||% 7,
              input[[paste0(id, "_h")]] %||% 4, input[[paste0(id, "_dpi")]] %||% 300)
  })

# The Graph page's style panels for a module graph, inside one "Adjust the graph" panel.
# prefix ends with "_" (e.g. "btp_"); bars = offer bar fills and patterns; sig = significance panel.
module_style_ui <- function(prefix, palette = "Colour-blind safe (Okabe-Ito)", base_size = 12, bars = FALSE, sig = FALSE, order = FALSE, x_limits = FALSE) {
  bslib::accordion(open = FALSE, class = "mb-2 pw-mod-style",
    bslib::accordion_panel("Adjust the graph", icon = shiny::icon("sliders"),
      bslib::accordion(open = FALSE, multiple = TRUE, !!!style_panels(prefix, module = TRUE, palette = palette, base_size = base_size, bars = bars, sig = sig, order = order, x_limits = x_limits))))
}

# Colour (and pattern) pickers of a module graph: one per item, e.g. per group or batch.
# items() returns the names; returns a function giving the graph spec (spec$colors, spec$patterns, ...).
module_style_server <- function(input, output, prefix, items, palette = "Colour-blind safe (Okabe-Ito)", order_items = items, order_label = "Order of groups") {
  # group order (like the Graph page): up / down, reverse, A to Z, data order; colours stay with their group
  ord <- shiny::reactiveVal(NULL)
  current <- function() { it <- order_items() %||% character(); ord_levels(it, ord()) }
  output[[paste0(prefix, "order_ui")]] <- shiny::renderUI({
    o <- current(); if (length(o) < 2) return(shiny::p(class = "small text-muted", "Nothing to reorder."))
    mv <- function(i, d) sprintf("Shiny.setInputValue('%sorder_move', {i: %d, d: %d}, {priority: 'event'})", prefix, i, d)
    shiny::tagList(shiny::p(class = "small mb-1", order_label),
      shiny::tags$ul(class = "pw-order-list", lapply(seq_along(o), function(i) shiny::tags$li(shiny::span(class = "name", o[i]),
        shiny::tags$button(type = "button", title = "Move up", onclick = mv(i, -1), disabled = if (i == 1) NA, "\u2191"),
        shiny::tags$button(type = "button", title = "Move down", onclick = mv(i, 1), disabled = if (i == length(o)) NA, "\u2193")))),
      shiny::div(class = "d-flex gap-1",
        shiny::actionButton(paste0(prefix, "order_rev"), "Reverse", class = "btn-sm btn-outline-secondary"),
        shiny::actionButton(paste0(prefix, "order_az"), "A\u2192Z", class = "btn-sm btn-outline-secondary"),
        shiny::actionButton(paste0(prefix, "order_reset"), "Data order", class = "btn-sm btn-outline-secondary")),
      shiny::p(class = "small text-muted mt-1", "Colours stay with their group when you reorder."))
  })
  shiny::observeEvent(input[[paste0(prefix, "order_move")]], { m <- input[[paste0(prefix, "order_move")]]; o <- current(); j <- m$i + m$d
    if (j >= 1 && j <= length(o)) { o[c(m$i, j)] <- o[c(j, m$i)]; ord(o) } })
  shiny::observeEvent(input[[paste0(prefix, "order_rev")]], ord(rev(current())))
  shiny::observeEvent(input[[paste0(prefix, "order_az")]], ord(sort(current())))
  shiny::observeEvent(input[[paste0(prefix, "order_reset")]], ord(NULL))
  output[[paste0(prefix, "colour_pickers")]] <- shiny::renderUI({
    nm <- items(); shiny::req(length(nm))
    pal <- input[[paste0(prefix, "palette")]] %||% palette; cols <- palette_colors(pal, length(nm)); sw <- scheme_swatches(pal)
    shiny::div(class = "pw-colours pw-colours-sw", lapply(seq_along(nm), function(i) { id <- paste0(prefix, "col_", i)
      shiny::div(class = "pw-colour-row", colour_input(id, nm[i], cols[i]),
        shiny::div(class = "pw-swatches", lapply(sw, function(h) shiny::tags$button(type = "button", class = "pw-swatch", title = h, style = sprintf("background:%s", h),
                                                                                  onclick = sprintf("pwSetColour('%s','%s')", id, h))))) }))
  })
  output[[paste0(prefix, "pattern_pickers")]] <- shiny::renderUI({
    nm <- items(); shiny::req(length(nm), identical(input[[paste0(prefix, "fill_style")]], "pattern"))
    shiny::div(class = "pw-patterns", lapply(seq_along(nm), function(i)
      shiny::selectInput(paste0(prefix, "pat_", i), nm[i], PATTERNS, selected = shiny::isolate(input[[paste0(prefix, "pat_", i)]]) %||% rep_len(PATTERN_CYCLE, i)[i], width = "100%")))
  })
  function() {
    it <- shiny::isolate(items()) %||% character(); n <- length(it)
    s <- style_spec_from(input, prefix, n, n)
    if (n) {                                          # colours and patterns by name, so they follow their group when reordered
      s$color_map <- stats::setNames(palette_colors(s$palette %||% palette, n, s$colors), it)
      if (length(s$patterns)) s$pattern_names <- stats::setNames(s$patterns, it)
    }
    if (!is.null(ord())) s$group_order <- current()
    s
  }
}

# Preview drawn at the export size (inches, from the export controls) and scaled to fit,
# so what you see is what you download (no stretching).
preview_image <- function(obj, input, session, exp_id) shiny::renderImage({
  p <- obj(); w <- input[[paste0(exp_id, "_w")]] %||% 7; h <- input[[paste0(exp_id, "_h")]] %||% 4
  pr <- min(2, max(1, session$clientData$pixelratio %||% 1))
  f <- tempfile(fileext = ".png")
  ggplot2::ggsave(f, p, width = w, height = h, dpi = 96 * pr, device = "png", bg = "white")
  list(src = f, contentType = "image/png", alt = "Graph preview",
       style = sprintf("width:100%%;max-width:%dpx;height:auto;aspect-ratio:%s/%s;", round(w * 96), w, h))
}, deleteFile = TRUE)
preview_output <- function(id) shiny::div(class = "pw-mod-preview", shiny::imageOutput(id, height = "auto"))

# Right-click menu of a module table: rows as Handsontable does them; columns through R
# (mod_grid_edit()), so names stay unique and every analysis sees the change.
mod_col_menu <- function() {
  item <- function(name, op) list(name = name, callback = pw_js(sprintf("function(key, selection) { window.pwModColOp(this, selection, '%s'); }", op)))
  list(pw_m_rename = item("Rename column\u2026", "rename"),
       pw_m_left = item("Insert column left", "insert_left"),
       pw_m_right = item("Insert column right", "insert_right"),
       pw_m_remove = c(item("Remove column", "remove"), list(disabled = pw_js("function() { return this.countCols() <= 1; }"))),
       pw_m_sep = list(name = "---------"),
       pw_m_stack = item("Stack columns into rows\u2026", "stack"))
}

mod_grid <- function(d, height = 460, ro = character(), edit_cols = TRUE) {
  shiny::req(is.data.frame(d))
  h <- rhandsontable::rhandsontable(d, rowHeaders = TRUE, stretchH = "all", height = height, useTypes = FALSE, undo = FALSE) |>
    rhandsontable::hot_context_menu(allowRowEdit = TRUE, allowColEdit = FALSE, customOpts = if (edit_cols) mod_col_menu()) |>
    rhandsontable::hot_cols(colWidths = 82)
  for (cn in ro) h <- rhandsontable::hot_col(h, cn, readOnly = TRUE)
  h
}

# Server side of the column menu for one module table. `get()` returns the table's data frame,
# `set(d)` stores the changed one. Rename and insert ask for a name; stack opens a wide-to-long
# dialog with the before/after checks of transform_check().
mod_grid_edit <- function(input, output, session, grid_id, get, set) {
  ids <- function(x) paste0("pwmg_", grid_id, "_", x)
  pending <- shiny::reactiveVal(NULL)
  shiny::observeEvent(input$pw_modgrid_op, {
    ev <- input$pw_modgrid_op
    if (!identical(ev$grid, grid_id)) return()
    d <- get(); if (!is.data.frame(d)) return()
    idx <- suppressWarnings(as.integer(ev$col)); op <- as.character(ev$op)
    if (op == "remove") {
      r <- df_col_op(d, "remove", idx)
      if (r$changed) set(r$data)
      shiny::showNotification(r$message, type = if (r$changed) "message" else "warning", duration = 3)
      return()
    }
    pending(list(op = op, idx = idx))
    if (op == "stack") {
      nm <- names(d)
      shiny::showModal(shiny::modalDialog(title = "Stack columns into rows", size = "m", easyClose = TRUE,
        shiny::p(class = "small", "Use this when one measurement is spread over several columns, for example Day 5, Day 10 and Day 20, or Passed by 10 s and Passed by 20 s. Each chosen column becomes rows: a new column says which one it was, another holds the value."),
        shiny::selectizeInput(ids("stack_cols"), "Columns to stack", nm, multiple = TRUE, width = "100%"),
        shiny::selectizeInput(ids("stack_keep"), "Columns to repeat on every row (for example Group, Vial)", nm, multiple = TRUE, width = "100%"),
        shiny::fluidRow(shiny::column(6, shiny::textInput(ids("stack_names"), "Name of the new label column", "Condition")),
                        shiny::column(6, shiny::textInput(ids("stack_values"), "Name of the new value column", "Value"))),
        shiny::uiOutput(ids("stack_check")),
        footer = shiny::tagList(shiny::modalButton("Cancel"), shiny::actionButton(ids("stack_ok"), "Stack", class = "btn-primary"))))
      return()
    }
    cur <- if (op == "rename" && is.finite(idx) && idx <= ncol(d)) names(d)[idx] else "New column"
    shiny::showModal(shiny::modalDialog(title = if (op == "rename") "Rename column" else "New column", size = "s", easyClose = TRUE,
      shiny::textInput(ids("name"), "Column name", cur, width = "100%"),
      footer = shiny::tagList(shiny::modalButton("Cancel"), shiny::actionButton(ids("ok"), "OK", class = "btn-primary"))))
  })
  shiny::observeEvent(input[[ids("ok")]], {
    p <- pending(); d <- get(); shiny::req(p, is.data.frame(d))
    r <- df_col_op(d, p$op, p$idx, input[[ids("name")]])
    if (!r$changed && nzchar(r$message)) { shiny::showNotification(r$message, type = "warning", duration = 4); return() }
    shiny::removeModal()
    if (r$changed) { if (length(formals(set)) >= 2) set(r$data, list(op = p$op, from = names(d)[p$idx], to = names(r$data)[r$col])) else set(r$data) }
  })
  stack_preview <- shiny::reactive({
    d <- get(); vc <- input[[ids("stack_cols")]]; shiny::req(is.data.frame(d), length(vc))
    keep <- setdiff(input[[ids("stack_keep")]] %||% character(), vc)
    tryCatch(reshape_to_long(d, keep, vc, trimws(input[[ids("stack_names")]] %||% "Condition"), trimws(input[[ids("stack_values")]] %||% "Value")),
             error = function(e) structure(list(), err = conditionMessage(e)))
  })
  output[[ids("stack_check")]] <- shiny::renderUI({
    l <- stack_preview(); err <- attr(l, "err")
    if (!is.null(err)) return(shiny::div(class = "alert alert-warning small py-2", err))
    shiny::div(class = "small text-muted", sprintf("Result: %d rows \u00d7 %d columns (now %d rows). Columns not chosen are dropped.", nrow(l), ncol(l), nrow(get())))
  })
  shiny::observeEvent(input[[ids("stack_ok")]], {
    l <- stack_preview(); err <- attr(l, "err")
    if (!is.null(err) || !is.data.frame(l)) { shiny::showNotification(err %||% "Choose the columns to stack.", type = "warning"); return() }
    shiny::removeModal(); set(l)
    shiny::showNotification(sprintf("Stacked into %d rows.", nrow(l)), duration = 3)
  })
  invisible(NULL)
}

# "Match your columns" for an assay whose analysis looks columns up by name (assay_schema()).
# Shows one drop-down per column the analysis uses, pre-filled with guess_col_map(); roles that
# define groups accept several columns, which are combined (e.g. Genotype and Sex).
col_match_ui <- function(id_prefix, schema, d, map, prefix = NULL, key = NULL) {
  if (!is.data.frame(schema) || !nrow(schema) || !is.data.frame(d)) return(NULL)
  ch <- c("(not in my table)" = "", names(d))
  n_ok <- sum(vapply(schema$role, function(r) length(map[[r]]) && any(nzchar(map[[r]])), TRUE))
  bslib::accordion(open = FALSE, class = "mb-2 pw-colmatch",
    bslib::accordion_panel(sprintf("Match your columns (%d of %d found)", n_ok, nrow(schema)), icon = shiny::icon("table-columns"),
      shiny::p(class = "small text-muted mb-2", "Use your own column names: tell Plotwise which column holds what.",
               if (any(schema$groupable)) "To compare groups made of two factors (for example Genotype and Sex), choose both under Group.",
               "Add, rename or remove columns by right-clicking the table."),
      if (any(schema$groupable) && !is.null(prefix)) shiny::div(class = "d-flex align-items-center gap-2 mb-2",
        shiny::tags$button(type = "button", class = "btn btn-sm btn-outline-primary",
          onclick = sprintf("Shiny.setInputValue('%sstudy_go', '%s', {priority: 'event'})", prefix %||% "", key %||% ""),
          shiny::icon("sitemap"), " Analyse with your study design"),
        shiny::span(class = "small text-muted", "Opens this table on the Data page with its design filled in: add factors, batches or time points and Plotwise chooses the model and the graph.")),
      shiny::div(class = "row g-2", lapply(seq_len(nrow(schema)), function(i) {
        r <- schema$role[i]; id <- paste0(id_prefix, "_", i)
        shiny::div(class = "col-6",
          if (isTRUE(schema$groupable[i])) shiny::selectizeInput(id, schema$label[i], names(d), selected = intersect(map[[r]], names(d)), multiple = TRUE, width = "100%")
          else shiny::selectInput(id, schema$label[i], ch, selected = intersect(map[[r]], names(d))[1] %||% "", width = "100%"))
      }))))
}

# One "Match your columns" panel for a module table, shown in uiOutput("<grid_id>_match").
# `key()` names the current assay of that table, `get(k)` returns its data and `schema_of(k)` its
# assay_schema(). Redrawn only when the assay or the column names change, not on every cell edit.
col_match_server <- function(input, output, grid_id, key, get, schema_of, prefix) {
  shape <- shiny::reactiveVal(NULL)
  shiny::observe(shape(c(key(), names(get(key())))))
  output[[paste0(grid_id, "_match")]] <- shiny::renderUI({
    sh <- shape(); shiny::req(sh); k <- sh[1]; sc <- schema_of(k); d <- shiny::isolate(get(k))
    shiny::req(is.data.frame(sc), is.data.frame(d))
    col_match_ui(paste0(prefix, k), sc, d, shiny::isolate(col_match_value(input, paste0(prefix, k), sc, d)), prefix = prefix, key = k)
  })
  # "Analyse with your study design": this table, with the user's column matching, on the study path
  shiny::observeEvent(input[[paste0(prefix, "study_go")]], {
    k <- input[[paste0(prefix, "study_go")]]; if (!identical(k, key())) return()
    d <- col_match_data(input, prefix, k, get(k), schema_of(k))$data
    open <- shiny::getDefaultReactiveDomain()$userData$pw_open_study
    if (is.function(open) && is.data.frame(d)) open(d, gsub("_", " ", k))
  }, ignoreInit = TRUE)
  invisible(NULL)
}

# The data an analysis gets after the user's column matching, and notes for the methods text.
col_match_data <- function(input, prefix, k, d, sc) {
  if (!is.data.frame(d) || is.null(sc) || !nrow(sc)) return(list(data = d, notes = character()))
  m <- col_match_value(input, paste0(prefix, k), sc, d)
  list(data = apply_col_map(d, sc, m), notes = col_map_notes(sc, m))
}

# Current map for a schema: the user's choices where the drop-downs exist, else the guess.
col_match_value <- function(input, id_prefix, schema, d) {
  g <- guess_col_map(d, schema)
  for (i in seq_len(nrow(schema))) {
    v <- input[[paste0(id_prefix, "_", i)]]
    if (is.null(v)) next
    if (all(v %in% c("", names(d)))) g[[schema$role[i]]] <- v      # a choice of a column since renamed or removed: use the guess
  }
  g
}
as_chr_df <- function(d) { d <- as.data.frame(d, check.names = FALSE, stringsAsFactors = FALSE)
  d[] <- lapply(d, function(v) { v <- as.character(v); v[is.na(v)] <- ""; v }); d }

# Excel files written by some instrument software (e.g. Bio-Rad CFX Maestro) store their parts with
# Windows paths ("xl\\workbook.xml") and in a different letter case from the names the workbook
# refers to ("sharedstrings.xml" vs "/xl/sharedStrings.xml"). Excel accepts them; readxl does
# not. Returns `path` if readxl can open it, otherwise a repaired copy (paths with "/", part
# names in the case the workbook uses).
excel_path <- function(path) {
  if (!grepl("\\.xlsx?$", path, ignore.case = TRUE) && !identical(tolower(tools::file_ext(path)), "")) return(path)
  ok <- tryCatch({ readxl::read_excel(path, n_max = 1, .name_repair = "minimal"); TRUE }, error = function(e) FALSE)
  if (ok) return(path)
  ents <- tryCatch(zip::zip_list(path)$filename, error = function(e) NULL)
  if (is.null(ents)) return(path)                                    # not a zip (old .xls): leave it to readxl
  tmp <- tempfile("xlsx_in"); dir.create(tmp); zip::unzip(path, exdir = tmp)
  fixed <- gsub("\\", "/", ents, fixed = TRUE)
  src <- file.path(tmp, ents); miss <- !file.exists(src); src[miss] <- file.path(tmp, fixed[miss])
  # names the workbook refers to: content-type part names and relationship targets
  xml_txt <- unlist(lapply(src[grepl("(\\.rels|content_types\\].xml)$", fixed, ignore.case = TRUE)], function(f) paste(readLines(f, warn = FALSE), collapse = " ")))
  refs <- unique(sub("^/", "", sub('^(PartName|Target)="', "", unlist(regmatches(xml_txt, gregexpr('(PartName|Target)="[^"]+', xml_txt))))))   # no lookbehind: PCRE2 on Linux rejects variable-length ones
  want <- fixed
  for (i in seq_along(want)) { hit <- refs[tolower(refs) == tolower(want[i]) | tolower(paste0("xl/", refs)) == tolower(want[i])]
    if (length(hit)) want[i] <- if (startsWith(tolower(hit[1]), "xl/") || !startsWith(tolower(want[i]), "xl/")) hit[1] else paste0("xl/", hit[1]) }
  want[tolower(want) == "[content_types].xml"] <- "[Content_Types].xml"
  out_dir <- tempfile("xlsx_out"); dir.create(out_dir)
  for (i in seq_along(want)) { dst <- file.path(out_dir, want[i]); dir.create(dirname(dst), recursive = TRUE, showWarnings = FALSE); file.copy(src[i], dst) }
  out <- tempfile(fileext = ".xlsx"); zip::zip(out, files = want, root = out_dir, mode = "mirror")
  out
}

read_any <- function(path, name) {
  ext <- tolower(tools::file_ext(name))
  if (ext %in% c("xlsx", "xls")) {
    path <- excel_path(path)
    # instrument exports often have a block of run information above the table: find the header row
    raw <- as.data.frame(readxl::read_excel(path, col_names = FALSE, .name_repair = "minimal"))
    hdr <- which(apply(raw, 1, function(r) { r <- tolower(trimws(as.character(r)))
      any(r %in% unlist(QPCR_COLUMNS[c("Sample")])) && any(r %in% unlist(QPCR_COLUMNS[c("Cq", "Gene")])) }))[1]
    if (is.na(hdr)) return(as.data.frame(readxl::read_excel(path), check.names = FALSE))
    d <- raw[-(1:hdr), , drop = FALSE]; names(d) <- make.unique(as.character(unlist(raw[hdr, ])))
    d <- d[rowSums(!is.na(d)) > 0, !is.na(names(d)) & names(d) != "NA", drop = FALSE]
    rownames(d) <- NULL
    return(utils::type.convert(d, as.is = TRUE))
  }
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  sep <- if (ext == "txt" || any(grepl("\t", utils::head(lines, 50)))) "\t" else if (sum(grepl(";", utils::head(lines, 50))) > sum(grepl(",", utils::head(lines, 50)))) ";" else ","
  hdr <- which(vapply(lines, function(l) { r <- tolower(trimws(gsub('"', "", strsplit(l, sep, fixed = TRUE)[[1]])))
    any(r %in% QPCR_COLUMNS$Sample) && any(r %in% c(QPCR_COLUMNS$Cq, QPCR_COLUMNS$Gene)) }, TRUE))[1]
  utils::read.table(text = lines[if (is.na(hdr)) seq_along(lines) else hdr:length(lines)], sep = sep, header = TRUE, quote = "\"",
                    check.names = FALSE, stringsAsFactors = FALSE, fill = TRUE, comment.char = "", na.strings = c("", "NA"))
}

# Values of column `cn` that occur in every batch and look like a reference/QC sample
bt_ref_values <- function(d, cn, batch) {
  if (!(cn %in% names(d)) || !(batch %in% names(d))) return(character())
  v <- trimws(as.character(d[[cn]])); b <- trimws(as.character(d[[batch]]))
  nb <- length(unique(b[!is.na(b) & b != ""]))
  every <- names(which(tapply(b, v, function(x) length(unique(x))) == nb))
  every[grepl("qc|pool|ref|bridg|calib|irc|master|standard", tolower(every))]
}

# ---- UI --------------------------------------------------------------------------------------
ui_qpcr <- function() {
  bslib::nav_panel("qPCR (MIQE 2.0)", value = "qpcr", icon = shiny::icon("dna"),
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(width = 340, title = "qPCR gene expression",
        shiny::tags$button(type = "button", class = "btn btn-sm btn-link pw-mod-back",
                           onclick = "Shiny.setInputValue('goto_start', Date.now(), {priority: 'event'})",
                           shiny::icon("arrow-left"), " Back to Start"),
        shiny::p(class = "small text-muted", "Relative quantification with efficiency correction, validated reference genes and the MIQE 2.0 checklist."),
        shiny::div(class = "d-flex gap-1 mb-2",
          shiny::actionButton("qp_example", "Try the example", class = "btn-sm btn-outline-primary", icon = shiny::icon("flask")),
          shiny::actionButton("qp_template", "Empty template", class = "btn-sm btn-outline-secondary")),
        shiny::fileInput("qp_import", "Import instrument export(s): one file, or one per run/plate", accept = c(".csv", ".xlsx", ".xls", ".txt"), multiple = TRUE),
        shiny::uiOutput("qp_undo"),
        shiny::uiOutput("qp_data_note"),
        shiny::hr(class = "my-2"),
        shiny::selectizeInput("qp_refs", "Reference genes", choices = NULL, multiple = TRUE,
                              options = list(placeholder = "Pick 2\u20133 validated genes")),
        shiny::selectInput("qp_control", "Control group (= 1)", choices = NULL),
        shiny::radioButtons("qp_wells", "Wells with the same sample name are",
          c("Technical replicates of one sample (same cDNA)" = "tech", "Separate biological samples (cultures, animals...)" = "bio")),
        shiny::uiOutput("qp_wells_note"),
        shiny::radioButtons("qp_compare", "Compare", c("Each group with the control (Dunnett)" = "control", "All pairs of groups (Tukey)" = "all")),
        bslib::accordion(open = FALSE,
          bslib::accordion_panel("PCR efficiencies", icon = shiny::icon("percent"),
            shiny::p(class = "small text-muted", "Taken from your standard curves where present. Type a value to use an efficiency measured elsewhere (e.g. a validation run)."),
            rhandsontable::rHandsontableOutput("qp_eff")),
          bslib::accordion_panel("Quality-control settings", icon = shiny::icon("gear"),
            shiny::checkboxInput("qp_in_range", "Fit standard curves within the quantifiable range only (MIQE 2.0)", TRUE),
            shiny::numericInput("qp_rep_sd", "Flag technical replicates with SD of Cq above (cycles)", 0.5, min = 0.1, max = 2, step = 0.05),
            shiny::numericInput("qp_neg_gap", "Samples must amplify this many cycles before negative controls", 5, min = 1, max = 10, step = 0.5),
            shiny::numericInput("qp_alpha", "Significance level", 0.05, min = 0.001, max = 0.2, step = 0.005))),
        shiny::div(class = "pw-sticky-run",
          shiny::actionButton("qp_run", "Run qPCR analysis", class = "btn-primary w-100", icon = shiny::icon("play")))
      ),
      shiny::uiOutput("qp_guide_bar"),
      bslib::navset_card_tab(id = "qp_tabs",
        bslib::nav_panel("Data", value = "data", icon = shiny::icon("table"),
          shiny::uiOutput("qp_format_help"),
          rhandsontable::rHandsontableOutput("qp_grid")),
        bslib::nav_panel("Analysis plan", value = "plan", icon = shiny::icon("list-check"), shiny::uiOutput("qp_plan")),
        bslib::nav_panel("Quality control", value = "qc", icon = shiny::icon("clipboard-check"), shiny::uiOutput("qp_qc")),
        bslib::nav_panel("Reference genes", value = "refs", icon = shiny::icon("scale-balanced"), shiny::uiOutput("qp_refs_ui")),
        bslib::nav_panel("Results", value = "results", icon = shiny::icon("chart-simple"), shiny::uiOutput("qp_results")),
        bslib::nav_panel("MIQE 2.0 report", value = "report", icon = shiny::icon("file-lines"), shiny::uiOutput("qp_report")),
        bslib::nav_panel("How to present qPCR", value = "learn", icon = shiny::icon("graduation-cap"), qpcr_learn_ui()))
    ))
}

qpcr_learn_ui <- function() {
  li <- function(...) shiny::tags$li(...)
  shiny::div(class = "pw-learn",
    bslib::layout_columns(col_widths = c(6, 6),
      bslib::card(bslib::card_header(shiny::icon("circle-check"), " Do"),
        shiny::tags$ul(
          li(shiny::strong("Convert Cq to efficiency-corrected quantities first. "), "Cq is a logarithmic, threshold-dependent number; average, normalise and test quantities (or their logs), not raw Cq."),
          li(shiny::strong("Measure efficiency for every assay "), "with a dilution series of 4\u20135 orders of magnitude, \u2265 3 wells per level, and report it with its 95% confidence interval."),
          li(shiny::strong("Normalise to the geometric mean of 2\u20133 validated reference genes, "), "and show that they are stable in your samples (geNorm M, CV) and do not change with the treatment."),
          li(shiny::strong("Use one value per biological replicate "), "(cells, animals, plants, patients) for statistics. Technical replicates measure pipetting precision, not biological variation."),
          li(shiny::strong("Test on the log scale "), "(log2 normalised relative quantities) and report fold changes as ratios of geometric means with 95% CIs."),
          li(shiny::strong("Plot every biological replicate "), "on a log2 axis, with the geometric mean and 95% CI, and state n per group in the legend."),
          li(shiny::strong("Report controls: "), "NTCs on every plate, no-RT controls when a sample type is first validated, and how often and at what Cq they amplified."),
          li(shiny::strong("Share the data: "), "Cq of every well as a supplementary table, and raw fluorescence as RDML or RDES; fill in the MIQE 2.0 checklist."))),
      bslib::card(bslib::card_header(shiny::icon("circle-xmark"), " Avoid"),
        shiny::tags$ul(
          li(shiny::strong("The 2^\u2212\u0394\u0394Cq shortcut. "), "It assumes 100% efficiency for every gene; a 5% efficiency difference already distorts a fold change by about 25% at a 10-cycle \u0394Cq. MIQE 2.0 strongly recommends against relying on it."),
          li(shiny::strong("Bar graphs of fold change \u00b1 SEM of technical replicates. "), "They hide the biological variation and make n look larger than it is."),
          li(shiny::strong("Statistics on Cq or \u0394Cq values without efficiency correction."), ""),
          li(shiny::strong("A single, unvalidated reference gene "), "such as GAPDH or ACTB chosen by habit. Many 'housekeeping' genes change with treatment, tissue or disease."),
          li(shiny::strong("Reporting only fold changes. "), "Also give the normalised quantities per sample (Plotwise's Excel report has them)."),
          li(shiny::strong("Deleting 'outlier' wells silently. "), "Look at amplification and melt curves first, then report what was excluded and why."),
          li(shiny::strong("Treating 'not detected' as zero or dropping it. "), "Report it, and know your assay's limit of detection."),
          li(shiny::strong("'Ct'. "), "The standard term is Cq (quantification cycle).")))),
    bslib::card(bslib::card_header(shiny::icon("route"), " When the ideal experiment was not possible"),
      shiny::p(class = "small", "Plotwise still analyses the data, using the accepted fallback, and tells you what to state. The Analysis plan tab applies these rules to your data."),
      shiny::tags$table(class = "table table-sm pw-rules small",
        shiny::tags$thead(shiny::tags$tr(shiny::tags$th("Missing or not ideal"), shiny::tags$th("Analysis"), shiny::tags$th("How to present"))),
        shiny::tags$tbody(
          shiny::tags$tr(shiny::tags$td("No standard curve, efficiency known from a validation run or the literature"), shiny::tags$td("Efficiency-corrected with the entered values (Pfaffl 2001)"), shiny::tags$td("Cite the source of each efficiency")),
          shiny::tags$tr(shiny::tags$td("No efficiency at all"), shiny::tags$td("100% assumed: 2^\u2212\u0394\u0394Cq (Livak & Schmittgen 2001)"), shiny::tags$td("Say so; label the axis 2^\u2212\u0394\u0394Cq; give per-sample \u0394Cq; be cautious with < 2-fold changes")),
          shiny::tags$tr(shiny::tags$td("Efficiency outside 90\u2013110%"), shiny::tags$td("Corrected with the measured value"), shiny::tags$td("Report it and explain (inhibition, dilution errors, primer design)")),
          shiny::tags$tr(shiny::tags$td("One reference gene"), shiny::tags$td("Normalised to it; checked for differences between groups"), shiny::tags$td("Justify it (published validation in the same samples/treatment); show its Cq per group")),
          shiny::tags$tr(shiny::tags$td("No reference gene"), shiny::tags$td("Not normalised; absolute quantities if there is a standard curve"), shiny::tags$td("State how input was standardised (equal RNA, cells, volume); report per input unit")),
          shiny::tags$tr(shiny::tags$td("2 biological replicates per group"), shiny::tags$td("Tests run but have little power"), shiny::tags$td("Show both points; call it preliminary")),
          shiny::tags$tr(shiny::tags$td("1 biological replicate per group"), shiny::tags$td("Descriptive fold changes, no statistics"), shiny::tags$td("Bars or dots without error bars; never technical-replicate SD/SEM as error bars")),
          shiny::tags$tr(shiny::tags$td("Single wells (no technical replicates)"), shiny::tags$td("Used as they are"), shiny::tags$td("State it; repeatability not assessed")),
          shiny::tags$tr(shiny::tags$td("No NTC / no-RT"), shiny::tags$td("Contamination and gDNA cannot be checked"), shiny::tags$td("State it")),
          shiny::tags$tr(shiny::tags$td("Several plates, no calibrator"), shiny::tags$td("Plate effects cannot be removed"), shiny::tags$td("State the layout; keep each gene's samples on one plate next time"))))),
    bslib::card(bslib::card_header(shiny::icon("chart-column"), " Bar graphs: which are acceptable?"),
      shiny::tags$ul(class = "small",
        shiny::tags$li(shiny::strong("Acceptable: "), "a bar for the geometric mean of the biological replicates, with each replicate as a point and a 95% CI or geometric SD. On a log2 axis bars start at 1 (no change); on a linear axis they start at 0."),
        shiny::tags$li(shiny::strong("Acceptable: "), "fold-change bars from 1 with 95% CIs, when every gene is compared with one control."),
        shiny::tags$li(shiny::strong("Avoid: "), "fold change \u00B1 SEM, especially SEM of technical replicates, and bars without the individual values when n is small."),
        shiny::tags$li(shiny::strong("n = 1 per group: "), "bars without error bars, clearly labelled as a single experiment."))),
    bslib::card(bslib::card_header(shiny::icon("calculator"), " How Plotwise calculates"),
      shiny::tags$ol(class = "small",
        li("Efficiency E = 10^(\u22121/slope) from Cq vs log10(quantity) of the standards; %E = 100(E \u2212 1). The 95% CI comes from the slope's CI."),
        li("Quantity per well Q = E^\u2212Cq (in fluorescence units at the threshold); technical replicates are averaged as quantities."),
        li("Inter-run calibration: each plate's quantities are divided by the geometric mean ratio of its calibrator(s) to their across-plate mean (Hellemans et al. 2007)."),
        li("Normalisation factor = geometric mean of the reference genes' quantities; normalised relative quantity NRQ = Q(target) / NF."),
        li("NRQs are scaled so the control group's geometric mean is 1. Statistics use log2(NRQ), one value per biological replicate: Welch's t test for two groups; one-way ANOVA with Dunnett (vs control) or Tukey (all pairs) for three or more."),
        li("Fold change = 2^(difference in mean log2 NRQ) = ratio of geometric means, with its 95% CI."),
        li("Absolute quantities (genes with a standard curve): inverse prediction from the curve, with 95% prediction intervals (MIQE 2.0).")),
      shiny::div(class = "pw-src", shiny::strong("Sources: "), paste(cite(MODULE_REFS[[1]]), collapse = " \u2022 ")))
  )
}

ui_batch <- function() {
  bslib::nav_panel("Batch correction", value = "batch", icon = shiny::icon("layer-group"),
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(width = 340, title = "Batch correction",
        shiny::tags$button(type = "button", class = "btn btn-sm btn-link pw-mod-back",
                           onclick = "Shiny.setInputValue('goto_start', Date.now(), {priority: 'event'})",
                           shiny::icon("arrow-left"), " Back to Start"),
        shiny::p(class = "small text-muted", "Remove differences caused by measuring samples on different days, plates, kit lots, instruments or by different people."),
        bslib::accordion(id = "bt_side", multiple = TRUE, open = "data", class = "pw-side-acc",
          bslib::accordion_panel("1. Data", value = "data", icon = shiny::icon("table"),
            shiny::div(class = "d-flex flex-wrap gap-1 mb-2",
              shiny::actionButton("bt_example", "Try the example", class = "btn-sm btn-outline-primary", icon = shiny::icon("flask")),
              shiny::actionButton("bt_from_main", "Use my Multivariable table", class = "btn-sm btn-outline-secondary")),
            shiny::fileInput("bt_import", "Import CSV / Excel: one file, or one file per batch (select several)", accept = c(".csv", ".xlsx", ".xls", ".txt"), multiple = TRUE),
            shiny::p(class = "small text-muted mt-n2", "Samples in rows, or features in rows with a 'Class' row (MetaboAnalyst layout). Several files are stacked, one batch per file."),
            shiny::uiOutput("bt_undo"),
            shiny::uiOutput("bt_remove_ui")),
          bslib::accordion_panel("2. Columns", value = "cols", icon = shiny::icon("table-columns"),
            shiny::selectInput("bt_batch", "Batch column", choices = NULL),
            shiny::selectInput("bt_group", "Group column (biology to keep)", choices = NULL),
            shiny::selectizeInput("bt_vars", "Variables to correct", choices = NULL, multiple = TRUE)),
          bslib::accordion_panel("3. Before correcting", value = "prep", icon = shiny::icon("scale-balanced"),
            shiny::selectInput("bt_normalise", "Sample normalisation",
              c("None" = "none", "PQN: probabilistic quotient (metabolomics)" = "pqn", "Median of each sample" = "median", "Total signal of each sample" = "sum")),
            shiny::radioButtons("bt_transform", "Transform",
              c("None" = "none", "log2 (concentrations, intensities, expression)" = "log2", "log10" = "log10"))),
          bslib::accordion_panel("4. Method", value = "method", icon = shiny::icon("wand-magic-sparkles"),
            shiny::radioButtons("bt_method", NULL,
              c("ComBat: adjusts batch means and variances" = "combat", "Linear model: adjusts batch means only" = "lm",
                "Reference sample measured in every batch (bridging)" = "reference")),
            shiny::conditionalPanel("input.bt_method == 'reference'",
              shiny::div(class = "small text-muted mb-1", "A sample that is not part of the comparison (pooled QC, reference material, calibrator) measured in every batch. Controls are not suitable: they are needed for the comparison."),
              shiny::selectInput("bt_ref_col", "Column that identifies the reference", choices = NULL),
              shiny::selectizeInput("bt_ref_value", "Reference sample", choices = NULL)),
            shiny::conditionalPanel("input.bt_method != 'reference'",
              shiny::checkboxInput("bt_protect", "Keep group differences (recommended)", TRUE))),
          bslib::accordion_panel("5. Output", value = "out", icon = shiny::icon("file-export"),
            shiny::checkboxInput("bt_back", "Return corrected values in the original units", TRUE),
            shiny::conditionalPanel("input.bt_method == 'reference'",
              shiny::checkboxInput("bt_keep_ref", "Keep the reference rows in the corrected data", FALSE)))),
        shiny::div(class = "pw-sticky-run",
          shiny::actionButton("bt_run", "Correct batch effects", class = "btn-primary w-100", icon = shiny::icon("play")))
      ),
      shiny::uiOutput("bt_guide_bar"),
      bslib::navset_card_tab(id = "bt_tabs",
        bslib::nav_panel("Data", value = "data", icon = shiny::icon("table"),
          shiny::p(class = "small text-muted", "One row per sample: a batch column (e.g. Day), an optional group column (e.g. Treatment) and one column per measured variable."),
          shiny::uiOutput("bt_checks"),
          rhandsontable::rHandsontableOutput("bt_grid")),
        bslib::nav_panel("Design check", value = "design", icon = shiny::icon("table-cells"), shiny::uiOutput("bt_design")),
        bslib::nav_panel("Before / after", value = "compare", icon = shiny::icon("chart-simple"), shiny::uiOutput("bt_compare")),
        bslib::nav_panel("Corrected data", value = "out", icon = shiny::icon("file-export"), shiny::uiOutput("bt_out")),
        bslib::nav_panel("When to correct", value = "learn", icon = shiny::icon("graduation-cap"), batch_learn_ui()))
    ))
}

batch_learn_ui <- function() {
  li <- function(...) shiny::tags$li(...)
  shiny::div(
    bslib::layout_columns(col_widths = c(6, 6),
      bslib::card(bslib::card_header(shiny::icon("lightbulb"), " Prevent first, correct second"),
        shiny::tags$ul(
          li(shiny::strong("Spread every group over every batch "), "(randomise or block). If all controls were run on Monday and all treated samples on Tuesday, no method can separate treatment from day."),
          li(shiny::strong("Record the batch "), "of every sample: extraction day, plate, kit lot, instrument, operator."),
          li(shiny::strong("Include a reference sample in every batch "), "(a pooled QC sample or inter-run calibrator) so batch shifts can be measured directly."))),
      bslib::card(bslib::card_header(shiny::icon("triangle-exclamation"), " Testing after correction"),
        shiny::p("Correcting while protecting the group labels makes groups look more different than the data can support, so tests on corrected data are over-confident, especially when groups are unevenly spread over batches (Nygaard et al. 2016)."),
        shiny::tags$ul(
          li(shiny::strong("For p values: "), "keep the original data and put batch in the model, e.g. a two-way ANOVA with batch as a second factor (block). Use 'Test one variable with batch in the model' on the Corrected data tab."),
          li(shiny::strong("For pictures and exploration: "), "use the corrected data (PCA, clustering, heatmaps, graphs)."))),
    ),
    bslib::card(bslib::card_header(shiny::icon("calculator"), " The two methods"),
      shiny::tags$dl(class = "small",
        shiny::tags$dt("Linear model"), shiny::tags$dd("Fits each variable as group + batch and subtracts the batch part. It shifts batch means only. Same as limma::removeBatchEffect (Ritchie et al. 2015)."),
        shiny::tags$dt("ComBat"), shiny::tags$dd("Standardises each variable, then estimates every batch's shift and scale with empirical Bayes, borrowing information across variables. It adjusts means and variances and is robust for small batches when there are many variables (Johnson et al. 2007; same algorithm as sva::ComBat)."),
        shiny::tags$dt("Reference sample (bridging)"), shiny::tags$dd("The same sample (a pooled QC, a reference material, an inter-run calibrator) is measured in every batch. Each batch is shifted so its reference matches the reference's average across batches; on log values this is a ratio to the reference (Yu et al. 2023). It needs no group labels and works even when groups and batches are confounded, but only if the reference reacts to batch effects like the study samples. Do not use the control group as the reference: the controls are needed for the comparison."),
        shiny::tags$dt("Transform"), shiny::tags$dd("Batch effects in concentrations, intensities and expression values are usually multiplicative, so correct on the log scale (log2).")),
      shiny::div(class = "pw-src", shiny::strong("Sources: "), paste(cite(MODULE_REFS[["Batch correction"]]), collapse = " \u2022 ")))
  )
}


ui_psm <- function() {
  bslib::nav_panel("Propensity score matching", value = "psm", icon = shiny::icon("people-arrows"),
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(width = 340, title = "Propensity score matching",
        shiny::tags$button(type = "button", class = "btn btn-sm btn-link pw-mod-back",
                           onclick = "Shiny.setInputValue('start_advanced', Date.now(), {priority: 'event'})",
                           shiny::icon("arrow-left"), " Back to Advanced analyses"),
        shiny::p(class = "small text-muted", "Compare treated and untreated subjects in observational data, after matching them on their baseline characteristics."),
        shiny::div(class = "d-flex flex-wrap gap-1 mb-2",
          shiny::actionButton("ps_example", "Try the example", class = "btn-sm btn-outline-primary", icon = shiny::icon("flask"))),
        shiny::fileInput("ps_import", "Import CSV / Excel (one row per subject)", accept = c(".csv", ".xlsx", ".xls", ".txt")),
        shiny::uiOutput("ps_undo"),
        shiny::hr(class = "my-2"),
        shiny::selectInput("ps_treat", "Treatment / exposure column", choices = NULL),
        shiny::selectInput("ps_treated", "Which value means treated?", choices = NULL),
        shiny::selectizeInput("ps_covs", "Covariates to match on (measured before treatment)", choices = NULL, multiple = TRUE),
        shiny::selectInput("ps_outcome", "Outcome (optional)", choices = NULL),
        bslib::accordion(open = FALSE,
          bslib::accordion_panel("Matching settings", icon = shiny::icon("gear"), value = "ps_settings",
            shiny::selectInput("ps_method", "Matching method",
              c("Nearest neighbour (greedy)" = "nearest", "Optimal (smallest total distance)" = "optimal")),
            shiny::selectInput("ps_distance", "Distance",
              c("Propensity score (logit)" = "ps", "Mahalanobis distance on the covariates" = "mahalanobis")),
            shiny::selectInput("ps_ratio", "Controls per treated subject", c("1:1" = 1, "1:2" = 2, "1:3" = 3, "1:4" = 4, "1:5" = 5)),
            shiny::selectizeInput("ps_exact", "Exact matching on (optional)", choices = NULL, multiple = TRUE,
                                  options = list(placeholder = "e.g. sex, centre")),
            shiny::conditionalPanel("input.ps_method == 'nearest'",
              shiny::checkboxInput("ps_use_cal", "Use a caliper on the propensity score (recommended)", TRUE),
              shiny::conditionalPanel("input.ps_use_cal", shiny::numericInput("ps_caliper", "Caliper (SD of the logit of the score)", 0.2, min = 0.01, max = 2, step = 0.05)),
              shiny::checkboxInput("ps_replace", "Match with replacement (a control can be used more than once)", FALSE),
              shiny::selectInput("ps_order", "Order of matching treated subjects",
                c("Highest score first (default)" = "largest", "Lowest score first" = "smallest", "Random" = "random", "As in the data" = "data")),
              shiny::conditionalPanel("input.ps_order == 'random'", shiny::numericInput("ps_seed", "Random seed", 42, min = 1, step = 1))),
            shiny::uiOutput("ps_method_help"))),
        shiny::div(class = "pw-sticky-run",
          shiny::actionButton("ps_run", "Match", class = "btn-primary w-100", icon = shiny::icon("play")))
      ),
      shiny::uiOutput("ps_guide_bar"),
      bslib::navset_card_tab(id = "ps_tabs",
        bslib::nav_panel("Data", value = "data", icon = shiny::icon("table"),
          shiny::uiOutput("ps_data_help"), rhandsontable::rHandsontableOutput("ps_grid")),
        bslib::nav_panel("Overlap", value = "overlap", icon = shiny::icon("chart-column"), shiny::uiOutput("ps_overlap")),
        bslib::nav_panel("Balance", value = "balance", icon = shiny::icon("scale-balanced"), shiny::uiOutput("ps_balance")),
        bslib::nav_panel("Treatment effect", value = "effect", icon = shiny::icon("bullseye"), shiny::uiOutput("ps_effect")),
        bslib::nav_panel("Report", value = "report", icon = shiny::icon("file-lines"), shiny::uiOutput("ps_report")),
        bslib::nav_panel("How PSM works", value = "learn", icon = shiny::icon("graduation-cap"), psm_learn_ui()))
    ))
}

psm_learn_ui <- function() {
  li <- function(...) shiny::tags$li(...)
  shiny::div(
    bslib::layout_columns(col_widths = c(6, 6),
      bslib::card(bslib::card_header(shiny::icon("lightbulb"), " The idea"),
        shiny::p("In observational data, people who received a treatment (or exposure) often differ from those who did not: older, sicker, richer, more motivated. A plain comparison mixes the treatment effect with these differences (confounding)."),
        shiny::p("The ", shiny::strong("propensity score"), " is each subject's probability of being treated given their measured characteristics. Treated and untreated subjects with similar scores have, on average, similar characteristics (Rosenbaum & Rubin 1983). Matching on the score builds a comparison group that looks like the treated group at baseline."),
        shiny::p("The result estimates the ", shiny::strong("average effect in the treated"), " (ATT): what the treatment did for the kind of subjects who received it.")),
      bslib::card(bslib::card_header(shiny::icon("list-check"), " Steps and checks"),
        shiny::tags$ol(
          li(shiny::strong("Choose covariates "), "measured before treatment that affect the outcome (and ideally the treatment). Never include anything the treatment could have changed."),
          li(shiny::strong("Check overlap: "), "treated subjects with no comparable controls cannot be matched. The caliper drops them; say who was dropped."),
          li(shiny::strong("Check balance with standardised mean differences, "), "not p values: |SMD| < 0.1 for every covariate is the usual target; variance ratios between 0.5 and 2 (Austin 2009; Rubin 2001)."),
          li(shiny::strong("Only then "), "look at the outcome. Change the model or settings to improve balance, never to improve the result."),
          li(shiny::strong("Analyse the matched data "), "with standard errors that respect the matched sets (Abadie & Spiess 2022), and report the number matched and unmatched.")))),
    bslib::layout_columns(col_widths = c(6, 6),
      bslib::card(bslib::card_header(shiny::icon("triangle-exclamation"), " Limits"),
        shiny::tags$ul(
          li(shiny::strong("Unmeasured confounding remains. "), "Matching balances only what you measured; it is not a randomised trial."),
          li(shiny::strong("Dropping treated subjects changes the question. "), "With a caliper, the estimate applies to treated subjects who had comparable controls."),
          li(shiny::strong("Small samples: "), "with few treated subjects, balance is hard to achieve and estimates are imprecise."),
          li(shiny::strong("Alternatives "), "such as regression adjustment or inverse-probability weighting use all subjects; they suit different questions."))),
      bslib::card(bslib::card_header(shiny::icon("calculator"), " How Plotwise matches"),
        shiny::tags$ul(class = "small",
          li("Propensity score: logistic regression of treatment on the covariates (categories become indicator variables)."),
          li("Greedy nearest-neighbour matching on the logit of the score, in rounds (first control for every treated subject, then the second, ...), without replacement by default."),
          li("Caliper 0.2 SD of the logit of the score by default (Austin 2011)."),
          li("Methods: greedy nearest neighbour, or optimal matching (Hungarian algorithm: smallest total distance, as optmatch). Distance: logit of the propensity score, or Mahalanobis distance on the covariates within a propensity-score caliper. Optional exact matching on categories."),
          li("Same matches and weights as MatchIt (methods \"nearest\" and \"optimal\"; Ho et al. 2011), checked in Plotwise's tests."),
          li("Effect: weighted difference in means (or risks), cluster-robust standard errors by matched set; robust standard errors when matching with replacement.")),
        shiny::div(class = "pw-src", shiny::strong("Sources: "), paste(cite(MODULE_REFS[["Propensity score matching"]]), collapse = " \u2022 ")))))
}

# ---- server ----------------------------------------------------------------------------------
modules_server <- function(input, output, session, ctx) {
  # ctx: load_table(tbl, popup, goal, graph), main_table() -> current main table or NULL
  mod_guide <- shiny::reactiveVal(NULL)
  guide <- function(title, intro, steps) {
    if (!isTRUE(input$guide_on)) return(invisible())
    mod <- if (length(steps)) sub("_.*", "", steps[[1]]$id) else ""
    mod_guide(list(mod = mod, title = title, intro = intro, steps = steps))
  }
  render_mod_guide <- function(mod) {
    if (!isTRUE(input$guide_on)) return(NULL)
    g <- mod_guide()
    if (is.null(g) || !identical(g$mod, mod)) return(NULL)
    shiny::div(class = "pw-guide-bar",
      shiny::div(class = "pw-guide-head",
        shiny::span(class = "pw-guide-icon", shiny::icon("lightbulb")),
        shiny::div(class = "pw-guide-copy",
          shiny::strong(g$title),
          if (nzchar(g$intro %||% "")) shiny::span(class = "pw-guide-intro", " \u2014 ", g$intro)),
        shiny::tags$button(type = "button", class = "pw-guide-dismiss", title = "Dismiss hint", `aria-label` = "Dismiss hint",
                           onclick = "Shiny.setInputValue('mod_guide_dismiss', Date.now(), {priority: 'event'})", "\u00D7")),
      if (length(g$steps)) shiny::div(class = "pw-guide-pills", lapply(g$steps, function(s) {
        shiny::tags$button(type = "button", class = "btn btn-sm pw-guide-pill", title = s$why,
          onclick = sprintf("Shiny.setInputValue('mod_go', '%s', {priority: 'event'})", s$id),
          s$label)
      })))
  }
  output$qp_guide_bar <- shiny::renderUI(render_mod_guide("qp"))
  output$bt_guide_bar <- shiny::renderUI(render_mod_guide("bt"))
  output$ps_guide_bar <- shiny::renderUI(render_mod_guide("ps"))
  shiny::observeEvent(input$mod_guide_dismiss, { mod_guide(NULL) })
  shiny::observeEvent(input$mod_go, {
    mod_guide(NULL)
    shiny::removeModal()
    if (!grepl(":", input$mod_go, fixed = TRUE)) return()
    p <- strsplit(input$mod_go, ":", fixed = TRUE)[[1]]
    bslib::nav_select(p[1], p[2])
  }, priority = 20)
  shiny::observeEvent(input$start_qpcr, { bslib::nav_select("nav", "qpcr") })
  shiny::observeEvent(input$start_batch, { bslib::nav_select("nav", "batch") })
  shiny::observeEvent(input$start_psm, { bslib::nav_select("nav", "psm") })
  hist_btns <- function(prefix, nu, nr) shiny::div(class = "pw-undo d-flex gap-1 mb-2",
    shiny::tags$button(type = "button", class = "btn btn-sm btn-outline-secondary", disabled = if (nu == 0) NA,
      onclick = "window.pwShortcut('undo')", shiny::icon("rotate-left"), " Undo"),
    shiny::tags$button(type = "button", class = "btn btn-sm btn-outline-secondary", disabled = if (nr == 0) NA,
      onclick = "window.pwShortcut('redo')", shiny::icon("rotate-right"), " Redo"))

  # =========================== qPCR ===========================================================
  qp <- shiny::reactiveValues(data = NULL, ver = 0, res = NULL, err = NULL, eff_manual = list(), eff_shown = NULL, layout_note = NULL,
                              undo = list(), redo = list(), source = NULL, checklist = NULL)
  qp_set <- function(d, what, source = NULL, keep_history = TRUE) {
    if (keep_history && !is.null(qp$data)) { qp$undo <- utils::tail(c(qp$undo, list(qp$data)), 50); qp$redo <- list() }
    if (!keep_history) { qp$undo <- list(); qp$redo <- list() }
    qp$data <- as_chr_df(d); qp$ver <- qp$ver + 1; qp$res <- NULL; qp$err <- NULL
    if (!is.null(source)) qp$source <- source
  }
  qp_std <- shiny::reactive({ shiny::req(qp$data)
    tryCatch({ s <- qpcr_standardise(qp$data); if (identical(input$qp_wells, "bio")) qpcr_wells_as_bio(s) else s },
             error = function(e) structure(list(msg = conditionMessage(e)), class = "qp_err")) })
  shiny::observeEvent(input$qp_example, {
    qp_set(qpcr_example(), "example", source = "example", keep_history = FALSE); qp$eff_manual <- list(); qp$layout_note <- NULL
    pw_log("INFO", "qpcr_example")
    guide("qPCR example loaded", "A simulated heat-shock experiment with standard curves, controls and two plates. Check the reference genes and control group in the sidebar, then:",
          list(list(id = "qp_tabs:plan", label = "See the analysis plan", why = "What your data allow, step by step, and how to present it"),
               list(id = "qp_run_now", label = "Run the analysis", why = "Efficiency, quality control, normalisation and statistics in one go")))
  })
  shiny::observeEvent(input$qp_template, {
    qp_set(data.frame(Well = "", Run = "Plate 1", Sample = rep("", 12), Group = "", Gene = "", Type = "Unknown", Cq = "", Quantity = "", check.names = FALSE),
           "template", source = "template", keep_history = FALSE); qp$eff_manual <- list(); qp$layout_note <- NULL
  })
  shiny::observeEvent(input$qp_import, {
    f <- input$qp_import
    tabs <- lapply(seq_len(nrow(f)), function(i) {
      d <- tryCatch(read_any(f$datapath[i], f$name[i]), error = function(e) {
        pw_log_error(e, "qpcr_import_failed"); shiny::showNotification(sprintf("Could not read %s: %s", f$name[i], conditionMessage(e)), type = "error"); NULL })
      if (is.null(d)) return(NULL)
      tryCatch(qpcr_standardise(d), error = function(e) { shiny::showNotification(sprintf("%s: %s", f$name[i], conditionMessage(e)), type = "error", duration = 12); NULL }) })
    shiny::req(all(!vapply(tabs, is.null, TRUE)))
    if (length(tabs) == 1) return(qp_finish_import(tabs[[1]]))
    # several run files: what does the same sample name in different files mean?
    qp_pending(list(tabs = tabs, labels = tools::file_path_sans_ext(f$name)))
    shared <- qpcr_shared_samples(tabs)
    shiny::showModal(shiny::modalDialog(title = shiny::span(shiny::icon("layer-group"), sprintf(" %d run files", length(tabs))), size = "m",
      shiny::p(if (length(shared)) sprintf("%d sample name(s) appear in more than one file (%s). How are the files related?", length(shared), paste(utils::head(shared, 6), collapse = ", "))
               else "No sample name appears in more than one file. How are the files related?"),
      shiny::radioButtons("qp_files_rep", NULL, width = "100%", selected = if (length(shared)) character() else "different", c(
        "Technical replicates: the same samples (same RNA / cDNA) were run again in each file. Their wells are averaged; n does not increase." = "technical",
        "Biological replicates: each file is a separate experiment (new cultures, animals, extractions). Each file's samples count as separate biological replicates." = "biological",
        "Different samples or genes in each file (the plate was full). Files are simply combined." = "different")),
      shiny::p(class = "small text-muted", "Each file is treated as its own run (plate). If the same samples or genes are compared across plates, include an inter-run calibrator (Type 'IRC') on every plate so the plates can be aligned (Hellemans et al. 2007)."),
      footer = shiny::tagList(shiny::modalButton("Cancel"), shiny::actionButton("qp_files_go", "Combine", class = "btn-primary"))))
  })
  qp_pending <- shiny::reactiveVal(NULL)
  shiny::observeEvent(input$qp_files_go, {
    pend <- qp_pending(); shiny::req(pend)
    if (is.null(input$qp_files_rep) || !nzchar(input$qp_files_rep)) { shiny::showNotification("Choose how the files are related.", type = "warning"); return() }
    shiny::removeModal()
    s <- combine_qpcr_runs(pend$tabs, pend$labels, input$qp_files_rep)
    if (identical(input$qp_files_rep, "technical")) shiny::updateRadioButtons(session, "qp_wells", selected = "tech")
    qp_pending(NULL); qp_finish_import(s, sprintf("Combined %d run files (%s).", length(pend$tabs),
      c(technical = "same samples re-run: wells averaged per sample", biological = "separate experiments: each file's samples are separate biological replicates",
        different = "different samples or genes per file")[[input$qp_files_rep]]))
  })
  qp_finish_import <- function(s, msg = NULL) {
    pw_log("INFO", "qpcr_import_ok", rows = nrow(s), genes = length(unique(s$Gene)))
    lay <- attr(s, "layout_notes")
    out <- s; out$Cq <- ifelse(is.na(out$Cq), "Undetermined", format(out$Cq, trim = TRUE)); out$Quantity <- ifelse(is.na(out$Quantity), "", format(out$Quantity, trim = TRUE, scientific = FALSE))
    qp_set(out, "import", source = "import"); qp$eff_manual <- list(); qp$layout_note <- lay
    rs <- qpcr_replicate_summary(s)
    if (!is.null(rs) && rs$multi_sample) shiny::updateRadioButtons(session, "qp_wells", selected = "tech")   # sample names already identify biological replicates
    bslib::nav_select("qp_tabs", "plan")
    shiny::showNotification(paste(msg, sprintf("Read %d wells, %d genes. Check the Type column: Unknown, Standard, NTC, NoRT, IRC.", nrow(s), length(unique(s$Gene)))), duration = 10)
  }
  # undo / redo for the qPCR grid (the global shortcuts route here while this page is open)
  qp_restore <- function(from, to) {
    st <- qp[[from]]; if (!length(st)) { shiny::showNotification("Nothing to undo/redo.", duration = 2); return() }
    qp[[to]] <- c(qp[[to]], list(qp$data)); qp$data <- st[[length(st)]]; qp[[from]] <- st[-length(st)]
    qp$ver <- qp$ver + 1; qp$res <- NULL
  }
  output$qp_undo <- shiny::renderUI({ shiny::req(qp$data); hist_btns("qp", length(qp$undo), length(qp$redo)) })

  output$qp_grid <- rhandsontable::renderRHandsontable({
    qp$ver; d <- shiny::isolate(qp$data)
    if (is.null(d)) return(NULL)
    mod_grid(d, height = 480)
  })
  shiny::observeEvent(input$qp_grid, {
    d <- as_chr_df(rhandsontable::hot_to_r(input$qp_grid))
    if (!same_data(d, qp$data)) { qp$undo <- utils::tail(c(qp$undo, list(qp$data)), 50); qp$redo <- list(); qp$data <- d; qp$res <- NULL }
  })
  output$qp_format_help <- shiny::renderUI({
    intro <- shiny::div(class = "small text-muted mb-2",
      "One row per well, as your instrument exports it. Columns are recognised by name (QuantStudio, CFX, LightCycler, Rotor-Gene and similar): ",
      shiny::strong("Sample, Group, Gene"), " (or Target), ", shiny::strong("Cq"), " (or Ct/Cp; 'Undetermined' = no amplification), ",
      shiny::strong("Type"), " (Unknown, Standard, NTC, NoRT, IRC = inter-run calibrator), ", shiny::strong("Quantity"), " (standards only) and ",
      shiny::strong("Run"), " (plate).")
    if (is.null(qp$data)) return(shiny::tagList(intro, shiny::div(class = "pw-empty text-center p-4",
      shiny::icon("dna", class = "fa-2x text-muted"), shiny::p(class = "mt-2", "Load the example, start from the empty template, or import your instrument's export."))))
    info <- if (identical(qp$source, "example")) shiny::div(class = "alert alert-info small py-2", shiny::strong(QPCR_EXAMPLE_INFO$label), shiny::br(), QPCR_EXAMPLE_INFO$what, shiny::br(), shiny::em(QPCR_EXAMPLE_INFO$source))
    shiny::tagList(intro, info)
  })
  output$qp_wells_note <- shiny::renderUI({
    shiny::req(qp$data)
    s <- tryCatch(qpcr_standardise(qp$data), error = function(e) NULL); shiny::req(s)
    rs <- qpcr_replicate_summary(s)
    found <- if (!is.null(rs)) shiny::p(class = "small mb-1", shiny::icon("magnifying-glass"), " ", rs$text)
    if (identical(input$qp_wells, "bio")) {
      if (!is.null(rs) && rs$multi_sample)
        return(shiny::tagList(found, shiny::div(class = "alert alert-danger small py-2", shiny::icon("triangle-exclamation"),
          sprintf(" Your sample names already identify the biological replicates (%s per group). With this option every well would count as a separate sample, so n would be %s per group instead. Choose 'Technical replicates' unless each well really is a separate culture or animal.",
                  paste(unique(range(rs$n_bio)), collapse = "\u2013"), paste(unique(range(rs$n_bio * rs$wells)), collapse = "\u2013")))))
      return(shiny::tagList(found, shiny::p(class = "small text-muted", shiny::icon("circle-info"), " Replicate k = the k-th well (in well order) of that sample, for every gene. Check that the plate layout matches, so replicate 1 of every gene comes from the same culture or animal.")))
    }
    if (qpcr_replicates_ambiguous(s))
      return(shiny::tagList(found, shiny::div(class = "alert alert-warning small py-2", shiny::icon("triangle-exclamation"),
        " Each group has one sample name with several wells, so they are treated as technical replicates (n = 1 per group: no statistics). If the wells are separate cultures or animals, choose 'Separate biological samples'.")))
    if (!is.null(rs)) shiny::tagList(found, shiny::p(class = "small text-success mb-1", shiny::icon("circle-check"),
      sprintf(" Each sample's wells are averaged per gene; n = %s biological replicate(s) per group.", paste(unique(range(rs$n_bio)), collapse = "\u2013"))))
  })
  output$qp_data_note <- shiny::renderUI({
    s <- qp_std(); if (inherits(s, "qp_err")) return(shiny::div(class = "alert alert-warning small py-2", s$msg))
    v <- qpcr_validate(s); lay <- qp$layout_note
    tb <- table(factor(s$Type, levels = QPCR_TYPES)); tb <- tb[tb > 0]
    shiny::tagList(
      shiny::div(class = "small", shiny::strong(sprintf("%d wells", nrow(s))), " \u2022 ", sprintf("%d genes, %d samples, %d plate(s)", length(unique(s$Gene)),
        length(unique(s$Sample[s$Type == "Unknown"])), length(unique(s$Run)))),
      shiny::div(class = "small text-muted mb-1", paste(sprintf("%s %d", names(tb), tb), collapse = " \u2022 ")),
      if (length(lay)) shiny::div(class = "alert alert-info small py-2 mb-1", shiny::icon("wand-magic-sparkles"), " ", paste(lay, collapse = " ")),
      if (length(v$errors)) shiny::div(class = "alert alert-warning small py-2 mb-1", shiny::tags$ul(class = "mb-0 ps-3", lapply(v$errors, shiny::tags$li))),
      if (length(v$notes)) shiny::div(class = "small text-muted", lapply(v$notes, shiny::div)))
  })
  # settings follow the data
  shiny::observeEvent(qp_std(), {
    s <- qp_std(); if (inherits(s, "qp_err")) return()
    u <- s[s$Type == "Unknown" & s$Group != "", ]
    genes <- unique(u$Gene); groups <- unique(u$Group)
    sel <- intersect(shiny::isolate(input$qp_refs) %||% character(), genes); if (!length(sel)) sel <- qpcr_guess_refs(genes)
    shiny::updateSelectizeInput(session, "qp_refs", choices = genes, selected = sel)
    ctl <- shiny::isolate(input$qp_control); if (is.null(ctl) || !(ctl %in% groups))
      ctl <- c(groups[grepl("^(ctrl|control|untreated|vehicle|mock|wt|wild|baseline|day 0|0 ?h|naive|sham|placebo)", tolower(groups))], groups)[1]
    shiny::updateSelectInput(session, "qp_control", choices = groups, selected = ctl)
  })
  # efficiency table
  qp_eff_tab <- shiny::reactive({
    s <- qp_std(); shiny::req(!inherits(s, "qp_err"))
    genes <- unique(s$Gene[s$Type %in% c("Unknown", "Standard")])
    rows <- lapply(genes, function(g) {
      man <- qp$eff_manual[[g]]
      cv <- tryCatch(qpcr_curve(s[s$Type == "Standard" & s$Gene == g, ], isTRUE(input$qp_in_range)), error = function(e) NULL)
      if (!is.null(man)) data.frame(Gene = g, `Efficiency (%)` = round(man, 1), Source = "Entered by you", check.names = FALSE)
      else if (!is.null(cv)) data.frame(Gene = g, `Efficiency (%)` = round(cv$pct, 1), Source = sprintf("Curve (%.1f\u2013%.1f)", cv$pct_lo, cv$pct_hi), check.names = FALSE)
      else data.frame(Gene = g, `Efficiency (%)` = 100, Source = "Assumed", check.names = FALSE)
    })
    do.call(rbind, rows)
  })
  output$qp_eff <- rhandsontable::renderRHandsontable({
    t <- qp_eff_tab(); shiny::req(nrow(t)); qp$eff_shown <- t
    rhandsontable::rhandsontable(t, rowHeaders = FALSE, stretchH = "all", height = 30 + 24 * nrow(t)) |>
      rhandsontable::hot_col("Gene", readOnly = TRUE) |> rhandsontable::hot_col("Source", readOnly = TRUE) |>
      rhandsontable::hot_col("Efficiency (%)", format = "0.0") |> rhandsontable::hot_context_menu(allowRowEdit = FALSE, allowColEdit = FALSE)
  })
  shiny::observeEvent(input$qp_eff, {
    t <- rhandsontable::hot_to_r(input$qp_eff); old <- qp$eff_shown; shiny::req(old, nrow(t) == nrow(old))
    ch <- which(abs(as.numeric(t$`Efficiency (%)`) - old$`Efficiency (%)`) > 1e-9)
    for (i in ch) { v <- as.numeric(t$`Efficiency (%)`[i])
      if (is.finite(v) && v > 30 && v < 150) qp$eff_manual[[t$Gene[i]]] <- v
      else shiny::showNotification("Enter an efficiency between 30 and 150%.", type = "warning") }
    if (length(ch)) qp$res <- NULL
  })

  qp_run <- function() {
    s <- qp_std()
    if (inherits(s, "qp_err")) { shiny::showNotification(s$msg, type = "error"); return() }
    opts <- list(refs = input$qp_refs %||% character(), control = input$qp_control, compare = input$qp_compare,
                 eff = if (length(qp$eff_manual)) qp$eff_manual else NULL, in_range = isTRUE(input$qp_in_range),
                 rep_sd = input$qp_rep_sd %||% 0.5, neg_gap = input$qp_neg_gap %||% 5, alpha = input$qp_alpha %||% 0.05)
    r <- tryCatch(run_qpcr(s, opts), error = function(e) { pw_log_error(e, "qpcr_failed"); qp$err <- conditionMessage(e); NULL })
    if (is.null(r)) { shiny::showNotification(qp$err, type = "error", duration = 12); return() }
    qp$res <- r; qp$err <- NULL; qp$checklist <- r$checklist
    pw_log("INFO", "qpcr_run", genes = length(r$genes), refs = length(r$refs), groups = length(r$groups), curves = length(r$curves), runs = length(r$runs))
    n_bad <- sum(r$notes$level %in% c("danger", "warning"))
    guide("qPCR analysis finished", if (n_bad) sprintf("There are %d point(s) to check before you rely on the results.", n_bad) else "No quality problems were found.",
      list(list(id = "qp_tabs:qc", label = "1. Quality control", why = "Efficiencies, standard curves, controls, replicate agreement, plate calibration"),
           list(id = "qp_tabs:refs", label = "2. Reference genes", why = "Are they stable in your samples, and unaffected by the treatment?"),
           list(id = "qp_tabs:results", label = "3. Results", why = "Fold changes with 95% CIs, statistics and publication graph"),
           list(id = "qp_tabs:report", label = "4. MIQE 2.0 report", why = "Methods paragraph, figure legend, checklist and Excel report")))
  }
  shiny::observeEvent(input$qp_run, qp_run())
  shiny::observeEvent(input$mod_go, if (identical(input$mod_go, "qp_run_now")) { shiny::removeModal(); qp_run(); bslib::nav_select("qp_tabs", "qc") }, priority = 10)

  need_run <- function() shiny::div(class = "text-muted p-4 text-center", shiny::icon("play"), " Run the qPCR analysis (sidebar) to see this page.")

  # ---- Analysis plan tab (live: follows the data and the sidebar choices)
  output$qp_plan <- shiny::renderUI({
    s <- qp_std(); if (is.null(qp$data)) return(shiny::div(class = "text-muted p-4 text-center", "Load or import data first."))
    if (inherits(s, "qp_err")) return(shiny::div(class = "alert alert-warning", s$msg))
    a <- tryCatch(qpcr_assess(s, input$qp_refs %||% character(), qp$eff_manual, isTRUE(input$qp_in_range)), error = function(e) NULL)
    shiny::req(a)
    ic <- c(ideal = "circle-check", ok = "circle-check", limited = "circle-exclamation", missing = "circle-xmark")
    cl <- c(ideal = "ok", ok = "ok", limited = "warn", missing = "bad")
    lab <- c(ideal = "As MIQE 2.0 recommends", ok = "Acceptable", limited = "Fallback", missing = "Not possible")
    st <- a$steps
    shiny::tagList(
      shiny::p("Plotwise checks what your data contain and chooses, step by step, the analysis that is possible and how to present it. Steps marked 'Fallback' work, but the paper must say what was assumed. The plan updates when you change the data or the sidebar."),
      lapply(seq_len(nrow(st)), function(i) shiny::div(class = paste("pw-plan-step", cl[[st$Status[i]]]),
        shiny::div(class = "pw-plan-head", shiny::icon(ic[[st$Status[i]]]), shiny::strong(sprintf(" %d. %s", i, st$Step[i])),
                   shiny::span(class = paste("pw-tier", cl[[st$Status[i]]], "ms-2"), lab[[st$Status[i]]])),
        shiny::tags$dl(class = "pw-plan-body",
          shiny::tags$dt("In your data"), shiny::tags$dd(st$Found[i]),
          shiny::tags$dt("What Plotwise does"), shiny::tags$dd(st$Plan[i]),
          shiny::tags$dt("How to present it"), shiny::tags$dd(st$Present[i])))),
      shiny::actionButton("qp_run2", "Run the analysis with this plan", class = "btn-primary mt-2", icon = shiny::icon("play")))
  })
  shiny::observeEvent(input$qp_run2, qp_run())

  # ---- QC tab
  output$qp_qc <- shiny::renderUI({
    r <- qp$res; if (is.null(r)) return(need_run())
    e <- r$efficiency[, c("Gene", "Role", "Efficiency", "CI_lo", "CI_hi", "R2", "Slope", "Levels", "Orders", "Source")]
    names(e)[3:5] <- c("Efficiency (%)", "95% CI low", "95% CI high")
    lv <- if (length(r$curves)) do.call(rbind, lapply(names(r$curves), function(g) { cv <- r$curves[[g]]
      data.frame(Gene = g, LOD = cv$lod, LLOQ = cv$lloq, ULOQ = cv$uloq, `Points in fit` = cv$n_points, check.names = FALSE) })) else NULL
    flagged <- r$reps[r$reps$Flag != "", c("Type", "Run", "Sample", "Gene", "Wells", "Detected", "Mean Cq", "SD Cq", "Flag")]
    shiny::tagList(
      shiny::h5("Things to check"), notes_ui(r$notes),
      shiny::h5(class = "mt-3", "PCR efficiency"),
      mod_table(e, digits = list(`Efficiency (%)` = 1, `95% CI low` = 1, `95% CI high` = 1, R2 = 4, Slope = 3, Levels = 0, Orders = 1)),
      if (length(r$curves)) shiny::tagList(
        shiny::h5(class = "mt-3", "Standard curves"),
        shiny::p(class = "small text-muted", "Dark band: 95% confidence interval of the line (precision of the efficiency). Light band: 95% prediction interval (precision of a quantity read from the curve). Open circles: levels outside the quantifiable range, not used for the fit."),
        module_style_ui("qpcs_"),
        preview_output("qp_curve_plot"),
        export_ui("qpc", 9, 3 * ceiling(length(r$curves) / 3)),
        shiny::h6("Limits (provisional, from the dilution series)"),
        mod_table(lv, digits = list(LOD = "g", LLOQ = "g", ULOQ = "g", `Points in fit` = 0)),
        shiny::p(class = "small text-muted", "LOD: lowest level detected in \u2265 95% of replicates. LLOQ: lowest level whose back-calculated quantities have CV \u2264 35% (Forootan et al. 2017). A reliable LOD needs many replicates (e.g. 10\u201320) at low concentrations; with 3 per level treat these as rough guides.")),
      shiny::h5(class = "mt-3", "Negative controls"),
      if (is.null(r$controls)) shiny::p(class = "text-muted small", "No NTC or no-RT wells in the data.") else mod_table(r$controls, digits = list(Wells = 0, Amplified = 0, `Lowest Cq` = 2)),
      shiny::h5(class = "mt-3", "Technical replicates"),
      mod_table(r$repeatability, digits = list(`Technical replicates per sample` = 0, `Median SD of Cq` = 2, `Largest SD of Cq` = 2)),
      if (nrow(flagged)) shiny::tagList(shiny::h6(sprintf("%d flagged sample/gene combination(s)", nrow(flagged))),
        mod_table(flagged, digits = list(Wells = 0, Detected = 0, `Mean Cq` = 2, `SD Cq` = 2)),
        shiny::p(class = "small text-muted", "Nothing is removed automatically. If a well is clearly faulty (e.g. abnormal amplification or melt curve), set its Cq to 'Undetermined' on the Data tab, note why, and run again.")),
      if (!is.null(r$calibration)) shiny::tagList(shiny::h5(class = "mt-3", "Inter-run calibration"),
        shiny::p(class = "small text-muted", "Each plate's quantities were divided by its calibration factor. 'Shift' is the same correction in cycles."),
        mod_table(r$calibration, digits = list(`Calibration factor` = 3, `Shift (cycles)` = 2)),
        shiny::h6("Reproducibility between plates (calibrator, before calibration)"),
        mod_table(r$irc, digits = list(Plates = 0, `SD of Cq between plates` = 2, `CV of quantity between plates (%)` = 1))))
  })
  qp_curve_raw <- shiny::reactive({ shiny::req(qp$res, length(qp$res$curves)); qpcr_plot_curves(qp$res, list(base_size = 11)) })
  qp_curve_style <- module_style_server(input, output, "qpcs_", shiny::reactive(plot_discrete_levels(qp_curve_raw())))
  qp_curve_obj <- shiny::reactive(restyle_plot(qp_curve_raw(), qp_curve_style()))   # "Adjust the graph" (R/restyle.R)
  output$qp_curve_plot <- preview_image(qp_curve_obj, input, session, "qpc")
  output$qpc_dl <- export_handler(input, "qpc", qp_curve_obj, "plotwise_qpcr_standard_curves")

  # ---- Reference genes tab
  output$qp_refs_ui <- shiny::renderUI({
    r <- qp$res; if (is.null(r)) return(need_run())
    ri <- r$ref_info
    nf <- r$nf_test
    shiny::tagList(
      shiny::p("Normalisation divides each target's quantity by the geometric mean of the reference genes. That only works if the reference genes are stable in your samples and not affected by the treatment (MIQE 2.0; Vandesompele et al. 2002)."),
      if (is.null(ri)) shiny::div(class = "alert alert-warning", if (length(r$refs) < 2) "Stability can only be checked with two or more reference genes. Choose more reference genes in the sidebar if you measured them." else "Too few samples with all reference genes measured.")
      else shiny::tagList(
        bslib::layout_columns(col_widths = c(6, 6),
          shiny::div(
            mod_table(ri$table, digits = list(`geNorm M` = 2, `CV of normalised quantity` = 2, `Mean Cq` = 1)),
            shiny::p(class = "small", shiny::strong("Ranking (most stable first): "), paste(ri$ranking, collapse = " > ")),
            if (length(ri$V)) shiny::p(class = "small", shiny::strong("Pairwise variation: "), paste(sprintf("%s = %.3f", names(ri$V), ri$V), collapse = ", "),
              ". Values below 0.15 mean adding another reference gene changes little (Vandesompele et al. 2002)."),
            shiny::p(class = "small text-muted", "Acceptable: geNorm M < 0.5 and CV < 0.25 for similar samples (e.g. one cell line); M < 1 and CV < 0.5 for heterogeneous samples (e.g. tissues, patients) (Hellemans et al. 2007).")),
          shiny::div(module_style_ui("qprs_"), preview_output("qp_ref_plot"), export_ui("qpr", 5, 4))),
        if (!is.null(nf)) shiny::div(class = paste("alert small", if (nf$p < r$opts$alpha) "alert-warning" else "alert-success"),
          shiny::strong("Does the normalisation factor change with the treatment? "),
          sprintf("One-way ANOVA on log2 normalisation factor: F(%d, %d) = %.2f, %s; groups differ by up to %.2f-fold. ", nf$df1, nf$df2, nf$F, paste("p", p_eq(nf$p)), nf$fold),
          if (nf$p < r$opts$alpha) "The reference genes may respond to the treatment (or input differed): validate them before trusting small fold changes." else "No evidence that it does.")))
  })
  qp_ref_raw <- shiny::reactive({ shiny::req(qp$res, qp$res$ref_info); qpcr_plot_refs(qp$res, list(base_size = 12)) })
  qp_ref_style <- module_style_server(input, output, "qprs_", shiny::reactive(plot_discrete_levels(qp_ref_raw())))
  qp_ref_obj <- shiny::reactive(restyle_plot(qp_ref_raw(), qp_ref_style()))
  output$qp_ref_plot <- preview_image(qp_ref_obj, input, session, "qpr")
  output$qpr_dl <- export_handler(input, "qpr", qp_ref_obj, "plotwise_qpcr_reference_genes")

  # ---- Results tab
  output$qp_results <- shiny::renderUI({
    r <- qp$res; if (is.null(r)) return(need_run())
    st <- r$stats
    show <- if (!is.null(st)) data.frame(Gene = st$Gene, Comparison = st$Comparison, n = sprintf("%d vs %d", st$n1, st$n2),
      `Fold change` = st$FC, `95% CI` = ifelse(is.finite(st$FC_lo), sprintf("%s to %s", formatC(st$FC_lo, format = "f", digits = 2), formatC(st$FC_hi, format = "f", digits = 2)), ""),
      `log2 FC` = st$log2FC, Test = st$Test, Statistic = st$Statistic, p = st$p, check.names = FALSE) else NULL
    sm <- r$summary; names(sm)[names(sm) == "CI_lo"] <- "95% CI low"; names(sm)[names(sm) == "CI_hi"] <- "95% CI high"
    shiny::tagList(
      shiny::div(class = "small mb-2", shiny::strong("Method: "), r$mode$label, "."),
      if (any(r$notes$level == "danger")) shiny::div(class = "alert alert-danger small", shiny::icon("circle-xmark"), " Serious quality problems were found. See Quality control before using these results."),
      if (r$mode$eff == "assumed" || r$mode$norm != "multi" || r$mode$nmin < 3) shiny::div(class = "alert alert-warning small",
        shiny::strong("Not the full MIQE 2.0 analysis. "), "Some elements were not measured, so these results come from the fallback described in the Analysis plan tab. Present them as described there, and say what was assumed."),
      shiny::div(class = "pw-report mb-2", id = "qp-sentences", lapply(qpcr_sentences(r), shiny::p, class = "mb-1")),
      shiny::tags$button(class = "btn btn-sm btn-outline-secondary mb-3", onclick = "pwCopy('qp-sentences')", shiny::icon("copy"), " Copy"),
      mod_table(show, digits = list(`Fold change` = 2, `log2 FC` = 2)),
      shiny::p(class = "small text-muted", "Fold change = ratio of geometric means of normalised relative quantities; statistics on log2 values with one value per biological replicate. ",
               if (length(unique(r$targets)) > 1) "p values are adjusted within each gene, not across genes."),
      shiny::hr(),
      bslib::layout_columns(col_widths = c(4, 4, 4),
        shiny::selectInput("qp_plot_type", "Graph", c("Dots: every replicate + geometric mean" = "dots", "Bars: geometric mean + every replicate" = "bars",
                                                      "Fold change vs control (points)" = "fc", "Fold change vs control (bars from 1)" = "fcbars",
                                                      if (!is.null(r$absolute)) c("Absolute quantities (standard curve)" = "abs"))),
        shiny::selectInput("qp_error", "Error bars", c("95% confidence interval" = "ci", "Geometric SD (spread of replicates)" = "sd", "None" = "none")),
        shiny::checkboxGroupInput("qp_plot_genes", "Genes", choices = r$targets, selected = r$targets, inline = TRUE)),
      bslib::layout_columns(col_widths = c(4, 4, 4),
        shiny::conditionalPanel("input.qp_plot_type == 'bars'", shiny::radioButtons("qp_axis", "Y axis", c("log2 (bars start at 1)" = "log2", "Linear (bars start at 0)" = "linear"), inline = TRUE)),
        shiny::conditionalPanel("input.qp_plot_type == 'bars'", shiny::checkboxInput("qp_points", "Show the replicates as points", TRUE)),
        shiny::conditionalPanel("input.qp_plot_type == 'dots' || input.qp_plot_type == 'bars'", shiny::checkboxInput("qp_stars", "Show significance stars (vs control)", TRUE))),
      if (r$mode$nmin < 2) shiny::div(class = "small text-muted mb-2", "One biological replicate per group: no error bars can be shown. Technical-replicate SD or SEM must not be used instead."),
      shiny::div(class = "small text-muted mb-2", "Error bars come from the biological replicates on the log scale, so they are asymmetric. Fold change \u00B1 SEM is not offered: it hides the spread of the data and is often computed from technical replicates."),
      module_style_ui("qpe_", bars = TRUE, sig = TRUE, order = TRUE),
      preview_output("qp_expr_plot"),
      export_ui("qpe", min(12, 3.2 * length(r$targets) + 0.8), 4, pin_id = "qpe_pin", open_id = "qp_send"),
      shiny::div(class = "pw-report small mb-1", id = "qp-legend-now", shiny::uiOutput("qp_legend_now", inline = TRUE)),
      shiny::tags$button(class = "btn btn-sm btn-outline-secondary mb-3", onclick = "pwCopy('qp-legend-now')", shiny::icon("copy"), " Copy legend for this graph"),
      bslib::accordion(open = FALSE,
        bslib::accordion_panel("Group summaries", mod_table(sm, digits = list(n = 0, `Mean log2 NRQ` = 2, `SD log2 NRQ` = 2, `Relative expression` = 2, `95% CI low` = 2, `95% CI high` = 2))),
        bslib::accordion_panel("Normalised relative quantities per sample",
          shiny::p(class = "small text-muted", "Cq is the plate-calibrated mean Cq; \u0394Cq = Cq(target) \u2212 mean Cq(reference genes). With 100% efficiency assumed, relative expression = 2^\u2212(\u0394Cq \u2212 mean \u0394Cq of the control group)."),
          mod_table(r$nrq[r$nrq$Role == "Target", c("Sample", "Group", "Gene", "Cq", "dCq", "NRQ", "log2NRQ")], digits = list(Cq = 2, dCq = 2, NRQ = 3, log2NRQ = 2))),
        if (!is.null(r$absolute)) bslib::accordion_panel("Absolute quantities from the standard curves",
          shiny::p(class = "small text-muted", "Quantity per reaction in the units of your standards, with 95% prediction intervals (MIQE 2.0). Values outside the quantifiable range are marked."),
          mod_table(r$absolute, digits = list(`Mean Cq` = 2, Quantity = "g", PI_lo = "g", PI_hi = "g")))))
  })
  # colour and pattern pickers for the qPCR graph (one per group, control first)
  qpe_spec <- module_style_server(input, output, "qpe_", function() qp$res$groups, order_label = "Order of groups on the X axis")
  qp_main_plot <- shiny::reactive({
    r <- qp$res; shiny::req(r); g <- input$qp_plot_genes %||% r$targets; shiny::req(length(g))
    sp <- qpe_spec()
    switch(input$qp_plot_type %||% "dots",
      fc = qpcr_plot_foldchange(r, sp, genes = g), fcbars = qpcr_plot_foldchange(r, sp, genes = g, style = "bars"),
      abs = qpcr_plot_absolute(r, sp, genes = intersect(g, unique(r$absolute$Gene))),
      qpcr_plot_expression(r, sp, genes = g, show_stars = isTRUE(input$qp_stars), style = input$qp_plot_type %||% "dots",
                           error = input$qp_error %||% "ci", axis = if (identical(input$qp_plot_type, "bars")) input$qp_axis %||% "log2" else "log2",
                           show_points = !identical(input$qp_points, FALSE)))
  })
  output$qp_legend_now <- shiny::renderText({
    r <- qp$res; shiny::req(r); ty <- input$qp_plot_type %||% "dots"
    if (ty %in% c("fc", "fcbars")) return(sprintf("Fold change in expression relative to %s%s. %s Values are ratios of geometric means of %s; %s. n per group: %s.",
      r$control, if (r$mode$eff == "assumed") " (2^\u2212\u0394\u0394Cq, 100% efficiency assumed)" else "",
      if (ty == "fcbars") "Bars start at 1 (no change) on a log2 axis." else "", if (length(r$refs)) "normalised relative quantities" else "relative quantities (not normalised)",
      if (r$mode$nmin >= 2) "error bars are 95% confidence intervals of the fold change" else "no confidence intervals (one replicate per group)",
      paste(sprintf("%s %d", names(r$n_bio), r$n_bio), collapse = ", ")))
    if (ty == "abs") return("Quantity per reaction for each biological replicate, read from the standard curve (units of the standard), on a log10 axis; lines are geometric means. Not normalised to reference genes.")
    qpcr_legend_text(r, input$qp_plot_genes, style = ty, error = input$qp_error %||% "ci", axis = if (ty == "bars") input$qp_axis %||% "log2" else "log2")
  })
  output$qp_expr_plot <- preview_image(qp_main_plot, input, session, "qpe")
  output$qpe_dl <- export_handler(input, "qpe", qp_main_plot, "plotwise_qpcr_expression")
  shiny::observeEvent(input$qpe_pin, {
    if (!is.function(ctx$pin_plot)) return()
    p <- tryCatch(qp_main_plot(), error = function(e) NULL)
    if (!is.null(p)) ctx$pin_plot("qPCR expression", p, list(source = "module", module = "qpcr"))
  })
  # Edit in Graph editor: every gene shown, one panel each, as log2 relative quantities with a fold-change
  # axis (qpcr_handoff()), so the means and CIs are the ones on this page
  shiny::observeEvent(input$qp_send, {
    r <- qp$res; shiny::req(r)
    h <- qpcr_handoff(r, input$qp_plot_genes %||% r$targets, input$qp_error %||% "ci")
    if (is.null(h)) { shiny::showNotification("Choose at least one gene to show.", type = "warning"); return() }
    ctx$load_table(h$tbl, popup = FALSE, graph = h$spec$graph_type)
    if (is.function(ctx$apply_spec)) ctx$apply_spec(h$spec)
    if (is.function(ctx$came_from)) ctx$came_from("qPCR results", "qpcr", list(qp_tabs = "results"))
    bslib::nav_select("nav", "graph")
    shiny::showNotification("Opened as log2 relative quantities with a fold-change axis, so the means and 95% CIs match the qPCR page. Significance stays on the qPCR page, which tests log2 values within each gene.", duration = 10)
  })

  # ---- Report tab
  output$qp_report <- shiny::renderUI({
    r <- qp$res; if (is.null(r)) return(need_run())
    shiny::tagList(
      shiny::h5("Methods paragraph"),
      shiny::p(class = "small text-muted", "Assembled from what Plotwise did. Replace the [bracketed] parts with your own details."),
      shiny::div(class = "pw-report", id = "qp-methods", qpcr_methods_text(r)),
      shiny::tags$button(class = "btn btn-sm btn-outline-secondary mt-1 mb-3", onclick = "pwCopy('qp-methods')", shiny::icon("copy"), " Copy methods"),
      shiny::h5("Figure legend"),
      shiny::div(class = "pw-report", id = "qp-legend", qpcr_legend_text(r)),
      shiny::tags$button(class = "btn btn-sm btn-outline-secondary mt-1 mb-3", onclick = "pwCopy('qp-legend')", shiny::icon("copy"), " Copy legend"),
      shiny::h5("MIQE 2.0 checklist"),
      shiny::p(class = "small text-muted", "Table 1 of Bustin et al. (2025). Items Plotwise could document are pre-filled ('Plotwise (check)'): read them and adjust. Fill in the rest (Yes/No and where in the paper, or why not). Journals increasingly ask for this as a supplementary table."),
      rhandsontable::rHandsontableOutput("qp_checklist"),
      shiny::div(class = "d-flex gap-2 mt-3",
        shiny::downloadButton("qp_xlsx", "Download Excel report (all tables + checklist)", class = "btn-primary"),
        shiny::downloadButton("qp_wells_csv", "Cq per well (CSV, for supplementary data)", class = "btn-outline-secondary")),
      shiny::h6(class = "mt-4", "References"), ref_list(unique(unlist(MODULE_REFS[1:2]))))
  })
  output$qp_checklist <- rhandsontable::renderRHandsontable({
    r <- qp$res; shiny::req(r); ck <- shiny::isolate(qp$checklist) %||% r$checklist
    rhandsontable::rhandsontable(ck, rowHeaders = FALSE, stretchH = "all", height = 460) |>
      rhandsontable::hot_col("Section", readOnly = TRUE, colWidths = 120) |> rhandsontable::hot_col("Item", readOnly = TRUE, colWidths = 260) |>
      rhandsontable::hot_col("Provided", type = "dropdown", source = c("", "Yes", "No", "Not applicable"), colWidths = 90) |>
      rhandsontable::hot_col("Description / location", colWidths = 380) |> rhandsontable::hot_col("Filled by", readOnly = TRUE, colWidths = 100) |>
      rhandsontable::hot_cols(renderer = "function(instance, td, row, col, prop, value) { Handsontable.renderers.TextRenderer.apply(this, arguments); td.style.whiteSpace = 'normal'; td.style.fontSize = '0.82rem'; }") |>
      rhandsontable::hot_context_menu(allowRowEdit = FALSE, allowColEdit = FALSE)
  })
  shiny::observeEvent(input$qp_checklist, { qp$checklist <- as.data.frame(rhandsontable::hot_to_r(input$qp_checklist), check.names = FALSE) })
  output$qp_xlsx <- shiny::downloadHandler(
    filename = function() sprintf("plotwise_qpcr_report_%s.xlsx", format(Sys.Date())),
    content = function(file) { r <- qp$res; pw_log("INFO", "qpcr_report_export")
      writexl::write_xlsx(qpcr_report_sheets(r, qp$checklist %||% r$checklist, qp_std()), file) })
  output$qp_wells_csv <- shiny::downloadHandler(filename = function() "qpcr_cq_per_well.csv",
    content = function(file) utils::write.csv(qp_std(), file, row.names = FALSE, na = "Undetermined"))

  # =========================== Batch correction ===============================================
  bt <- shiny::reactiveValues(data = NULL, ver = 0, res = NULL, undo = list(), redo = list(), source = NULL, combine = NULL, removed = character())
  bt_set <- function(d, source, keep_history = TRUE) {
    if (keep_history && !is.null(bt$data)) { bt$undo <- utils::tail(c(bt$undo, list(bt$data)), 50); bt$redo <- list() } else { bt$undo <- list(); bt$redo <- list() }
    bt$data <- as.data.frame(d, check.names = FALSE, stringsAsFactors = FALSE); bt$ver <- bt$ver + 1; bt$res <- NULL; bt$source <- source
  }
  bt_restore <- function(from, to) {
    st <- bt[[from]]; if (!length(st)) { shiny::showNotification("Nothing to undo/redo.", duration = 2); return() }
    bt[[to]] <- c(bt[[to]], list(bt$data)); bt$data <- st[[length(st)]]; bt[[from]] <- st[-length(st)]; bt$ver <- bt$ver + 1; bt$res <- NULL
  }
  output$bt_undo <- shiny::renderUI({ shiny::req(bt$data); hist_btns("bt", length(bt$undo), length(bt$redo)) })
  # remove whole batches (e.g. a batch whose QC samples failed); undoable like any other edit
  output$bt_remove_ui <- shiny::renderUI({
    d <- bt$data; shiny::req(d, input$bt_batch %in% names(d))
    tb <- table(trimws(as.character(d[[input$bt_batch]]))); if (length(tb) < 3) return(NULL)
    shiny::div(class = "mt-2",
      shiny::selectizeInput("bt_remove", "Remove batch(es)", stats::setNames(names(tb), sprintf("%s (n = %d)", names(tb), as.integer(tb))), multiple = TRUE,
                            options = list(placeholder = "e.g. a batch whose QC samples failed")),
      shiny::conditionalPanel("input.bt_remove && input.bt_remove.length > 0",
        shiny::actionButton("bt_remove_go", "Remove these batches", class = "btn-sm btn-outline-danger w-100")))
  })
  shiny::observeEvent(input$bt_remove_go, {
    d <- bt$data; rm_b <- input$bt_remove; shiny::req(d, length(rm_b), input$bt_batch %in% names(d))
    b <- trimws(as.character(d[[input$bt_batch]]))
    if (length(setdiff(unique(b), rm_b)) < 2) { shiny::showNotification("At least two batches must remain.", type = "warning"); return() }
    n <- sum(b %in% rm_b); bt_set(d[!(b %in% rm_b), , drop = FALSE], "remove batch"); bt$removed <- unique(c(bt$removed, rm_b))
    shiny::showNotification(sprintf("Removed %s (%d samples). Undo restores them.", paste(rm_b, collapse = ", "), n), duration = 6)
  })
  shiny::observeEvent(input$bt_example, {
    bt$combine <- NULL; bt$removed <- character(); bt_set(batch_example(), "example", keep_history = FALSE); pw_log("INFO", "batch_example")
    shiny::updateRadioButtons(session, "bt_transform", selected = "log2")
    guide("Batch example loaded", "Twelve metabolites measured on three days, with a pooled QC sample measured twice a day. Day is the batch, Group is the biology to keep, and the values are concentrations, so log2 is selected. Try ComBat first, then the 'Reference sample' method with the pooled QC.",
          list(list(id = "bt_tabs:design", label = "Check the design", why = "Is every group present in every batch?"),
               list(id = "bt_run_now", label = "Correct batch effects", why = "ComBat on log2 values, keeping the Control vs Treated difference")))
  })
  shiny::observeEvent(input$bt_from_main, {
    tb <- ctx$main_table()
    if (is.null(tb) || tb$type != "multivariable") { shiny::showNotification("Open a Multivariable table on the Data page first (one row per sample).", type = "warning"); return() }
    bt$combine <- NULL; bt_set(tb$data, "main"); shiny::showNotification("Copied your Multivariable table. Add a batch column if it has none (right-click a column header is not needed: edit the file and import it, or type it in the grid).", duration = 8)
  })
  shiny::observeEvent(input$bt_import, {
    f <- input$bt_import
    res <- tryCatch(if (nrow(f) > 1) read_runs(f$datapath, f$name)
                    else { r <- read_run_table(f$datapath, f$name); list(data = r$data, files = data.frame(File = f$name, Layout = r$layout, Samples = nrow(r$data), check.names = FALSE), notes = character()) },
      error = function(e) { shiny::showNotification(paste("Could not read the file(s):", conditionMessage(e)), type = "error"); NULL })
    shiny::req(res); bt$combine <- res[c("files", "notes")]; bt$removed <- character(); bt_set(res$data, "import")
    pw_log("INFO", "batch_import_ok", files = nrow(f), rows = nrow(res$data), cols = ncol(res$data))
    if (nrow(f) > 1) shiny::showNotification(sprintf("Combined %d files: %d samples, %d variables.", nrow(f), nrow(res$data), sum(vapply(res$data, is.numeric, TRUE))), duration = 6)
  })
  # checks on the loaded data: how the files were combined, duplicate variables, failed injections
  output$bt_checks <- shiny::renderUI({
    d <- bt$data
    if (is.null(d)) {
      return(shiny::div(class = "pw-empty text-center p-4 mt-2",
        shiny::icon("layer-group", class = "fa-2x text-muted"),
        shiny::p(class = "text-muted mt-2 mb-0", "Load the example, use your Multivariable table, or import your CSV/Excel files.")))
    }
    cb <- bt$combine
    bcol <- input$bt_batch; nums <- names(d)[vapply(d, is.numeric, TRUE)]
    so <- if (!is.null(bcol) && bcol %in% names(d) && length(nums) >= 3) sample_signal_outliers(d[nums], d[[bcol]], as.character(d[[1]])) else NULL
    dv <- if (length(nums) >= 2 && length(nums) <= 2000) duplicate_variables(d[nums]) else NULL
    if (is.null(cb) && !NROW(so) && !NROW(dv)) return(NULL)
    shiny::div(class = "mb-3",
      if (!is.null(cb) && nrow(cb$files) > 1) shiny::div(class = "alert alert-info small py-2 mb-2",
        shiny::strong(sprintf("Combined from %d files. ", nrow(cb$files))), shiny::HTML(knitr_table(cb$files)),
        if (length(cb$notes)) shiny::tags$ul(class = "mb-0", lapply(cb$notes, shiny::tags$li))),
      if (NROW(so)) shiny::div(class = "alert alert-warning small py-2 mb-2",
        shiny::strong(sprintf("%d sample(s) with an overall signal far from the rest of their batch", nrow(so))),
        " (median of all variables, more than 5\u00D7 lower or higher). Usually a failed, diluted or wrongly loaded injection, not a batch effect. ",
        "Sample normalisation (PQN) corrects pure dilution; when only some variables collapse, the measurement failed and the sample is better left out.",
        shiny::HTML(knitr_table(so)),
        shiny::actionButton("bt_drop_outliers", "Leave these samples out (Undo is available)", class = "btn-sm btn-outline-danger")),
      if (NROW(dv)) shiny::div(class = "alert alert-secondary small py-2 mb-2",
        shiny::strong("Variables that look like the same measurement under two names"),
        " (same value within 2% in at least 95% of samples, e.g. isobaric compounds): keep one of each pair to avoid counting it twice. ",
        shiny::HTML(knitr_table(dv))))
  })
  shiny::observeEvent(input$bt_drop_outliers, {
    d <- bt$data; shiny::req(d, input$bt_batch %in% names(d)); nums <- names(d)[vapply(d, is.numeric, TRUE)]
    so <- sample_signal_outliers(d[nums], d[[input$bt_batch]], as.character(d[[1]])); shiny::req(nrow(so))
    bt_set(d[!(as.character(d[[1]]) %in% so$Sample), , drop = FALSE], "drop outliers")
    shiny::showNotification(sprintf("Left out %d sample(s): %s.", nrow(so), paste(utils::head(so$Sample, 10), collapse = ", ")), duration = 6)
  })
  output$bt_grid <- rhandsontable::renderRHandsontable({
    bt$ver; d <- shiny::isolate(bt$data); if (is.null(d)) return(NULL)
    rhandsontable::rhandsontable(d, rowHeaders = TRUE, stretchH = "all", height = 460, useTypes = TRUE, undo = FALSE) |>
      rhandsontable::hot_context_menu(allowRowEdit = TRUE, allowColEdit = FALSE, customOpts = mod_col_menu()) |> rhandsontable::hot_cols(colWidths = 90)
  })
  mod_grid_edit(input, output, session, "bt_grid", function() bt$data, function(d) { if (!is.null(bt$undo)) { bt$undo <- utils::tail(c(bt$undo, list(bt$data)), 50); bt$redo <- list() }; bt$data <- d; bt$res <- NULL; bt$ver <- bt$ver + 1 })
  shiny::observeEvent(input$bt_grid, {
    d <- as.data.frame(rhandsontable::hot_to_r(input$bt_grid), check.names = FALSE)
    if (!same_data(d, bt$data)) { bt$undo <- utils::tail(c(bt$undo, list(bt$data)), 50); bt$redo <- list(); bt$data <- d; bt$res <- NULL }
  })
  shiny::observeEvent(bt$ver, {
    d <- bt$data; shiny::req(d)
    labs <- batch_label_cols(d); nums <- names(d)[vapply(d, is.numeric, TRUE)]
    bsel <- c(labs[grepl("batch|day|plate|run|lot|operator|date|site|instrument|week|block", tolower(labs))], labs)[1]
    gsel <- setdiff(c(labs[grepl("group|treat|condition|class|genotype|diet|dose|status", tolower(labs))], labs[labs != bsel]), bsel)[1]
    shiny::updateSelectInput(session, "bt_batch", choices = labs, selected = bsel)
    shiny::updateSelectInput(session, "bt_group", choices = c("(none)" = "", setdiff(labs, bsel)), selected = gsel %||% "")
    shiny::updateSelectizeInput(session, "bt_vars", choices = setdiff(nums, c(bsel, gsel)), selected = setdiff(nums, c(bsel, gsel)))
    # reference sample: a label that occurs in every batch and looks like QC / pool / reference
    cand <- vapply(setdiff(labs, bsel), function(cn) length(bt_ref_values(d, cn, bsel)) > 0, TRUE)
    rc <- c(names(cand)[cand], setdiff(labs, bsel))[1]
    shiny::updateSelectInput(session, "bt_ref_col", choices = setdiff(names(d), bsel), selected = rc)
  })
  shiny::observeEvent(list(input$bt_ref_col, bt$ver), {
    d <- bt$data; shiny::req(d, input$bt_ref_col %in% names(d))
    v <- unique(trimws(as.character(d[[input$bt_ref_col]]))); v <- v[!is.na(v) & v != ""]
    sel <- c(bt_ref_values(d, input$bt_ref_col, input$bt_batch), v)[1]
    shiny::updateSelectizeInput(session, "bt_ref_value", choices = v, selected = sel)
  })
  bt_run <- function() {
    shiny::req(bt$data)
    r <- tryCatch(run_batch(bt$data, list(batch = input$bt_batch, group = input$bt_group, vars = input$bt_vars, transform = input$bt_transform,
                                          method = input$bt_method, protect = isTRUE(input$bt_protect), back = isTRUE(input$bt_back),
                                          ref_col = input$bt_ref_col, ref_value = input$bt_ref_value, keep_ref = isTRUE(input$bt_keep_ref),
                                          normalise = input$bt_normalise %||% "none")),
                  error = function(e) { pw_log_error(e, "batch_failed"); shiny::showNotification(conditionMessage(e), type = "error", duration = 10); NULL })
    shiny::req(r)
    gone <- setdiff(bt$removed, unique(trimws(as.character(bt$data[[input$bt_batch]]))))       # removed and still absent (not undone)
    if (length(gone)) { r$removed <- gone
      r$notes <- rbind(data.frame(level = "info", text = sprintf("Batch(es) removed before correction: %s. Report this and the reason (e.g. failed QC samples).", paste(gone, collapse = ", ")), stringsAsFactors = FALSE), r$notes) }
    bt$res <- r
    pw_log("INFO", "batch_run", method = r$method, batches = length(r$n_batches), vars = length(r$vars), confounding = r$confounding$level)
    bslib::nav_select("bt_tabs", if (r$confounding$level == "complete" && r$method != "reference") "design" else "compare")
  }
  shiny::observeEvent(input$bt_run, bt_run())
  shiny::observeEvent(input$mod_go, if (identical(input$mod_go, "bt_run_now")) { shiny::removeModal(); bt_run() }, priority = 10)

  output$bt_design <- shiny::renderUI({
    d <- bt$data; if (is.null(d)) return(shiny::div(class = "text-muted p-4 text-center", "Load or import data first."))
    shiny::req(input$bt_batch %in% names(d))
    b <- as.character(d[[input$bt_batch]]); g <- if (nzchar(input$bt_group %||% "") && input$bt_group %in% names(d)) as.character(d[[input$bt_group]]) else NULL
    ok <- !is.na(b) & b != ""; if (!is.null(g)) ok <- ok & !is.na(g) & g != ""
    tab <- if (is.null(g)) table(Batch = b[ok]) else table(b[ok], g[ok])
    conf <- batch_confounding(b[ok], g[ok] %||% NULL)
    df <- if (is.null(g)) data.frame(Batch = names(tab), Samples = as.integer(tab)) else { m <- as.data.frame.matrix(tab); cbind(Batch = rownames(m), m) }
    shiny::tagList(
      shiny::p(sprintf("Samples per %s%s:", input$bt_batch, if (is.null(g)) "" else paste(" and", input$bt_group))),
      shiny::HTML(knitr_table(df)),
      switch(conf$level,
        complete = shiny::div(class = "alert alert-danger", shiny::strong("Completely confounded. "), "Each batch holds only one group, so batch and group effects cannot be told apart from the study samples alone. ComBat and the linear model cannot correct this. Only a reference sample measured in every batch (bridging method) can, assuming it reacts to batch effects like your samples; otherwise re-run samples so every group appears in every batch."),
        partial = shiny::div(class = "alert alert-warning", shiny::strong(sprintf("Unbalanced (Cram\u00e9r's V = %.2f). ", conf$V)), "Correction is possible but relies on the model. For p values, test with batch in the model on the original data (Nygaard et al. 2016)."),
        shiny::div(class = "alert alert-success", shiny::strong("Groups are spread over the batches. "), if (!is.null(g)) sprintf("Cram\u00e9r's V = %.2f.", conf$V) else "No group column chosen.")),
      if (!is.null(bt$res)) notes_ui(bt$res$notes))
  })
  output$bt_compare <- shiny::renderUI({
    r <- bt$res; if (is.null(r)) return(shiny::div(class = "text-muted p-4 text-center", shiny::icon("play"), " Run the correction (sidebar) to compare before and after."))
    shiny::tagList(
      shiny::div(class = "pw-report mb-2", id = "bt-sentence", batch_sentence(r)),
      notes_ui(r$notes),
      shiny::h5(class = "mt-3", "PCA before and after"),
      shiny::p(class = "small text-muted", "Before correction, samples often cluster by batch. Afterwards they should mix across batches, while the groups you kept stay apart if they really differ."),
      module_style_ui("btp_", order = TRUE),
      preview_output("bt_pca_plot"), export_ui("btp", 9, 4, pin_id = "btp_pin"),
      shiny::h5(class = "mt-3", "One variable"),
      shiny::selectInput("bt_var_show", NULL, r$vars, width = "240px"),
      module_style_ui("btv_", order = TRUE),
      preview_output("bt_var_plot"), export_ui("btv", 8, 3.5, pin_id = "btv_pin"),
      if (!is.null(r$reference)) shiny::tagList(shiny::h5(class = "mt-3", sprintf("Reference sample (%s)", r$ref_label)),
        shiny::p(class = "small text-muted", "How much the reference itself differed between batches before correction (this is the batch effect being removed), and how well its replicates agreed within a batch."),
        mod_table(r$reference, digits = list(`Reference: CV between batches before (%)` = 1, `Largest batch shift (fold)` = 2, `Reference: SD within batches (analysis scale)` = 3))),
      shiny::h5(class = "mt-3", "Share of variation explained by batch"),
      shiny::p(class = "small text-muted", "Partial \u03b7\u00b2 of batch after group, for each variable (0 = no batch effect left)."),
      mod_table(transform(r$share, Before = 100 * Before, After = 100 * After) |> stats::setNames(c("Variable", "Before (%)", "After (%)")), digits = list(`Before (%)` = 1, `After (%)` = 1)))
  })
  btp_spec <- module_style_server(input, output, "btp_", function() levels(bt$res$batch), order_label = "Order of batches (legend)")
  btv_spec <- module_style_server(input, output, "btv_", function() if (is.null(bt$res$group)) "All samples" else unique(as.character(bt$res$group)),
                                  order_items = function() levels(bt$res$batch), order_label = "Order of batches on the X axis")
  bt_pca_obj <- shiny::reactive({ shiny::req(bt$res); batch_plot_pca(bt$res, btp_spec()) })
  bt_var_obj <- shiny::reactive({ shiny::req(bt$res, input$bt_var_show); batch_plot_variable(bt$res, input$bt_var_show, btv_spec()) })
  output$bt_pca_plot <- preview_image(bt_pca_obj, input, session, "btp")
  output$bt_var_plot <- preview_image(bt_var_obj, input, session, "btv")
  output$btp_dl <- export_handler(input, "btp", bt_pca_obj, "plotwise_batch_pca")
  output$btv_dl <- export_handler(input, "btv", bt_var_obj, "plotwise_batch_variable")
  shiny::observeEvent(input$btp_pin, {
    if (!is.function(ctx$pin_plot)) return()
    p <- tryCatch(bt_pca_obj(), error = function(e) NULL)
    if (!is.null(p)) ctx$pin_plot("Batch PCA (before/after)", p, list(source = "module", module = "batch"))
  })
  shiny::observeEvent(input$btv_pin, {
    if (!is.function(ctx$pin_plot)) return()
    p <- tryCatch(bt_var_obj(), error = function(e) NULL)
    if (!is.null(p)) ctx$pin_plot(sprintf("Batch: %s", input$bt_var_show %||% "Variable"), p, list(source = "module", module = "batch"))
  })
  output$bt_out <- shiny::renderUI({
    r <- bt$res; if (is.null(r)) return(shiny::div(class = "text-muted p-4 text-center", "Run the correction first."))
    shiny::tagList(
      shiny::p(sprintf("Corrected values (%s). Batch and group columns are unchanged.", if (isTRUE(r$opts$back) || r$opts$transform == "none") "original units" else paste(r$opts$transform, "scale"))),
      shiny::div(class = "d-flex flex-wrap gap-2 mb-3",
        shiny::downloadButton("bt_xlsx", "Download Excel (corrected + original + report)", class = "btn-primary btn-sm"),
        shiny::downloadButton("bt_csv", "Download corrected CSV", class = "btn-outline-secondary btn-sm"),
        shiny::actionButton("bt_to_pca", "Open corrected data as a Multivariable table (PCA)", class = "btn-outline-primary btn-sm", icon = shiny::icon("diagram-project")),
        shiny::actionButton("bt_to_volcano", "Open corrected data for Volcano plot", class = "btn-outline-primary btn-sm", icon = shiny::icon("chart-area"))),
      bslib::card(class = "pw-muted-card", bslib::card_body(
        shiny::strong("Test one variable with batch in the model"),
        shiny::p(class = "small mb-2", "Recommended for p values: loads the original (uncorrected) values into a Grouped table with group and batch as the two factors, for a two-way ANOVA."),
        shiny::div(class = "d-flex gap-2", shiny::selectInput("bt_test_var", NULL, r$vars, width = "220px"),
          shiny::actionButton("bt_to_grouped", "Open as Grouped table", class = "btn-sm btn-outline-primary", icon = shiny::icon("table-cells"))))),
      shiny::HTML(knitr_table(utils::head(mod_fmt(r$corrected, digits = stats::setNames(as.list(rep(3, length(r$vars))), r$vars)), 200))))
  })
  bt_sheets <- function(r) list(`Corrected data` = r$corrected, `Original data` = bt$data,
    `Batch effect` = transform(r$share, Before = 100 * Before, After = 100 * After),
    Design = cbind(Batch = rownames(r$design), r$design), Notes = rbind(data.frame(level = "summary", text = batch_sentence(r)), r$notes),
    References = data.frame(Reference = cite(MODULE_REFS[["Batch correction"]])))
  output$bt_xlsx <- shiny::downloadHandler(filename = function() sprintf("plotwise_batch_corrected_%s.xlsx", format(Sys.Date())),
    content = function(file) writexl::write_xlsx(bt_sheets(bt$res), file))
  output$bt_csv <- shiny::downloadHandler(filename = function() "batch_corrected.csv",
    content = function(file) utils::write.csv(bt$res$corrected, file, row.names = FALSE))
  shiny::observeEvent(input$bt_to_pca, {
    r <- bt$res; shiny::req(r)
    d <- r$corrected[c(r$group_col %||% r$batch_col, r$vars)]
    ctx$load_table(list(type = "multivariable", paired = FALSE, data = d), popup = FALSE, goal = "pca", graph = "pca_scores")
    shiny::showNotification("Corrected data loaded as a Multivariable table. Run PCA on the Analyze page.", duration = 6)
  })
  shiny::observeEvent(input$bt_to_volcano, {
    r <- bt$res; shiny::req(r)
    if (is.null(r$group_col)) { shiny::showNotification("Choose a group column first so Volcano knows which groups to compare.", type = "warning"); return() }
    d <- r$corrected[c(r$group_col, r$vars)]
    ctx$load_table(list(type = "multivariable", paired = FALSE, data = d), popup = FALSE, goal = "volcano", graph = "volcano")
    shiny::showNotification("Corrected data loaded as a Multivariable table for Volcano analysis.", duration = 6)
  })
  shiny::observeEvent(input$bt_to_grouped, {
    r <- bt$res; shiny::req(r, input$bt_test_var)
    if (is.null(r$group)) { shiny::showNotification("Choose a group column first.", type = "warning"); return() }
    d <- data.frame(as.character(r$group), as.character(r$batch), suppressWarnings(as.numeric(bt$data[[input$bt_test_var]][match(rownames(r$corrected), rownames(bt$data))])), check.names = FALSE)
    names(d) <- c(r$group_col, r$batch_col, input$bt_test_var)
    ctx$load_table(list(type = "grouped", paired = FALSE, data = d), popup = FALSE, goal = "twoway", graph = "grouped_dot")
    shiny::showNotification(sprintf("Original %s values loaded with %s and %s as factors. Run the two-way ANOVA on the Analyze page; the %s effect is the one adjusted for batch.",
                                    input$bt_test_var, r$group_col, r$batch_col, r$group_col), duration = 10)
  })


  # =========================== Propensity score matching =====================================
  ps <- shiny::reactiveValues(data = NULL, ver = 0, res = NULL, undo = list(), redo = list(), source = NULL)
  ps_set <- function(d, source, keep_history = TRUE) {
    if (keep_history && !is.null(ps$data)) { ps$undo <- utils::tail(c(ps$undo, list(ps$data)), 50); ps$redo <- list() } else { ps$undo <- list(); ps$redo <- list() }
    ps$data <- as.data.frame(d, check.names = FALSE, stringsAsFactors = FALSE); ps$ver <- ps$ver + 1; ps$res <- NULL; ps$source <- source
  }
  ps_restore <- function(from, to) {
    st <- ps[[from]]; if (!length(st)) { shiny::showNotification("Nothing to undo/redo.", duration = 2); return() }
    ps[[to]] <- c(ps[[to]], list(ps$data)); ps$data <- st[[length(st)]]; ps[[from]] <- st[-length(st)]; ps$ver <- ps$ver + 1; ps$res <- NULL
  }
  output$ps_undo <- shiny::renderUI({ shiny::req(ps$data); hist_btns("ps", length(ps$undo), length(ps$redo)) })
  shiny::observeEvent(input$ps_example, {
    ps_set(psm_example(), "example", keep_history = FALSE); pw_log("INFO", "psm_example")
    guide("Example loaded: smoking and birth weight", "Smokers differ from non-smokers in race and medical history. The covariates are pre-selected; match first and check balance before looking at birth weight.",
          list(list(id = "ps_run_now", label = "Match smokers to non-smokers", why = "1:1 nearest-neighbour matching with a 0.2 SD caliper")))
  })
  shiny::observeEvent(input$ps_import, {
    d <- tryCatch({ ext <- tolower(tools::file_ext(input$ps_import$name))
      if (ext %in% c("xlsx", "xls")) as.data.frame(readxl::read_excel(excel_path(input$ps_import$datapath)), check.names = FALSE)
      else utils::read.csv(input$ps_import$datapath, check.names = FALSE, stringsAsFactors = FALSE, sep = if (ext == "txt") "\t" else ",") },
      error = function(e) { shiny::showNotification(paste("Could not read the file:", conditionMessage(e)), type = "error"); NULL })
    shiny::req(d); ps_set(d, "import"); pw_log("INFO", "psm_import_ok", rows = nrow(d), cols = ncol(d))
  })
  output$ps_grid <- rhandsontable::renderRHandsontable({
    ps$ver; d <- shiny::isolate(ps$data); if (is.null(d)) return(NULL)
    rhandsontable::rhandsontable(d, rowHeaders = TRUE, stretchH = "all", height = 460, useTypes = TRUE, undo = FALSE) |>
      rhandsontable::hot_context_menu(allowRowEdit = TRUE, allowColEdit = FALSE, customOpts = mod_col_menu()) |> rhandsontable::hot_cols(colWidths = 95)
  })
  mod_grid_edit(input, output, session, "ps_grid", function() ps$data, function(d) { if (!is.null(ps$undo)) { ps$undo <- utils::tail(c(ps$undo, list(ps$data)), 50); ps$redo <- list() }; ps$data <- d; ps$res <- NULL; ps$ver <- ps$ver + 1 })
  shiny::observeEvent(input$ps_grid, {
    d <- as.data.frame(rhandsontable::hot_to_r(input$ps_grid), check.names = FALSE)
    if (!same_data(d, ps$data)) { ps$undo <- utils::tail(c(ps$undo, list(ps$data)), 50); ps$redo <- list(); ps$data <- d; ps$res <- NULL }
  })
  output$ps_data_help <- shiny::renderUI({
    intro <- shiny::p(class = "small text-muted", "One row per subject: a treatment column with two values (e.g. Yes/No, Drug/Placebo), the baseline covariates, and optionally an outcome (a number, or two values such as Yes/No).")
    if (is.null(ps$data)) return(shiny::tagList(intro, shiny::div(class = "pw-empty text-center p-4", shiny::icon("people-arrows", class = "fa-2x text-muted"),
      shiny::p(class = "mt-2", "Load the example or import your data."))))
    shiny::tagList(intro, if (identical(ps$source, "example")) shiny::div(class = "alert alert-info small py-2", shiny::strong(PSM_EXAMPLE_INFO$label), shiny::br(),
      PSM_EXAMPLE_INFO$what, shiny::br(), shiny::em("Source: ", PSM_EXAMPLE_INFO$source)))
  })
  shiny::observeEvent(ps$ver, {
    d <- ps$data; shiny::req(d)
    two <- names(d)[vapply(d, function(v) length(unique(stats::na.omit(v[as.character(v) != ""]))) == 2, TRUE)]
    tsel <- c(two[grepl("treat|expos|group|arm|smok|drug|interv", tolower(two))], two)[1]
    if (identical(ps$source, "example")) tsel <- "Smoker"
    shiny::updateSelectInput(session, "ps_treat", choices = names(d), selected = tsel)
    idlike <- names(d)[grepl("^(id|subject|patient|sample|name)$", tolower(names(d)))]
    out_guess <- if (identical(ps$source, "example")) "Birth weight (g)" else ""
    covs <- setdiff(names(d), c(tsel, idlike, out_guess))
    if (identical(ps$source, "example")) covs <- c("Age", "Weight (lb)", "Race", "Previous premature labours", "Hypertension", "Uterine irritability", "Physician visits")
    shiny::updateSelectizeInput(session, "ps_covs", choices = setdiff(names(d), tsel), selected = covs)
    shiny::updateSelectInput(session, "ps_outcome", choices = c("(none)" = "", setdiff(names(d), tsel)), selected = out_guess)
  })
  shiny::observeEvent(list(input$ps_covs, ps$ver), {
    d <- ps$data; shiny::req(d)
    cats <- Filter(function(cn) cn %in% names(d) && psm_is_cat(d[[cn]]), input$ps_covs %||% character())
    shiny::updateSelectizeInput(session, "ps_exact", choices = cats, selected = intersect(shiny::isolate(input$ps_exact) %||% character(), cats))
  })
  output$ps_method_help <- shiny::renderUI({
    txt <- c(nearest = "Greedy: each treated subject in turn takes the closest control still available. Fast and the most common choice; with a caliper, poorly comparable treated subjects are left unmatched.",
             optimal = "Optimal: chooses all pairs together so the total distance is as small as possible (Rosenbaum 1989). Uses every treated subject, so no caliper; often gives slightly better balance than greedy matching.")[[input$ps_method %||% "nearest"]]
    dtx <- if (identical(input$ps_distance, "mahalanobis")) " Mahalanobis: matches on the covariates directly (good with a few important continuous covariates); the propensity score is still used for the caliper and the matching order (Rubin & Thomas 2000)." else ""
    shiny::div(class = "small text-muted", txt, dtx, " Exact matching forces matched subjects to share the chosen categories.")
  })
  shiny::observeEvent(list(input$ps_treat, ps$ver), {
    d <- ps$data; shiny::req(d, input$ps_treat %in% names(d))
    lv <- sort(unique(trimws(as.character(stats::na.omit(d[[input$ps_treat]]))))); lv <- lv[lv != ""]
    shiny::updateSelectInput(session, "ps_treated", choices = lv, selected = if (length(lv) == 2) psm_guess_treated(lv) else lv[1])
  })
  ps_run <- function() {
    shiny::req(ps$data)
    r <- tryCatch(run_psm(ps$data, list(treat = input$ps_treat, treated = input$ps_treated, covs = input$ps_covs,
                                        outcome = if (nzchar(input$ps_outcome %||% "")) input$ps_outcome else NULL,
                                        method = input$ps_method %||% "nearest", distance = input$ps_distance %||% "ps", exact = input$ps_exact,
                                        ratio = as.integer(input$ps_ratio %||% 1), caliper = if (isTRUE(input$ps_use_cal) && identical(input$ps_method, "nearest")) input$ps_caliper else NA,
                                        replace = isTRUE(input$ps_replace), order = input$ps_order %||% "largest", seed = input$ps_seed %||% 42)),
                  error = function(e) { pw_log_error(e, "psm_failed"); shiny::showNotification(conditionMessage(e), type = "error", duration = 10); NULL })
    shiny::req(r); ps$res <- r
    pw_log("INFO", "psm_run", covs = length(r$prep$covs), ratio = r$opts$ratio, replace = r$opts$replace, verdict = r$verdict, outcome = !is.null(r$effect))
    guide("Matching done", sprintf("%d of %d treated subjects were matched; balance is %s (largest |SMD| = %.2f). Check overlap and balance before the treatment effect.",
                                   r$n[["treated_matched"]], r$n[["treated"]], r$verdict, r$worst),
      list(list(id = "ps_tabs:overlap", label = "1. Overlap", why = "Do treated and control subjects have comparable propensity scores?"),
           list(id = "ps_tabs:balance", label = "2. Balance", why = "Standardised mean differences before and after matching"),
           list(id = "ps_tabs:effect", label = "3. Treatment effect", why = "Effect in the matched sample, with a 95% CI"),
           list(id = "ps_tabs:report", label = "4. Report", why = "Methods paragraph and matched data for download")))
  }
  shiny::observeEvent(input$ps_run, ps_run())
  shiny::observeEvent(input$mod_go, if (identical(input$mod_go, "ps_run_now")) { shiny::removeModal(); ps_run() }, priority = 10)
  ps_need <- function() shiny::div(class = "text-muted p-4 text-center", shiny::icon("play"), " Run the matching (sidebar) to see this page.")

  output$ps_overlap <- shiny::renderUI({
    r <- ps$res; if (is.null(r)) return(ps_need())
    n <- r$n
    shiny::tagList(
      shiny::p(sprintf("Treated: %d (%d matched). Controls: %d (%d used).", n[["treated"]], n[["treated_matched"]], n[["control"]], n[["control_matched"]])),
      shiny::p(class = "small text-muted", "Treated subjects are above the line, controls below. Matching works where both groups have subjects with similar scores; treated subjects in regions without controls cannot be matched well."),
      module_style_ui("psh_", bars = TRUE), preview_output("ps_hist_plot"), export_ui("psh", 8, 4, pin_id = "psh_pin"),
      bslib::accordion(open = FALSE, bslib::accordion_panel("Propensity score model (logistic regression)",
        mod_table(data.frame(Term = names(stats::coef(r$model)), `Odds ratio` = exp(stats::coef(r$model)),
                             p = summary(r$model)$coefficients[match(names(stats::coef(r$model)), rownames(summary(r$model)$coefficients)), 4], check.names = FALSE),
                  digits = list(`Odds ratio` = 3)),
        shiny::p(class = "small text-muted", "The model only needs to balance the covariates; its p values and odds ratios are not the result of interest."))))
  })
  psh_spec <- module_style_server(input, output, "psh_", function() c(sprintf("Control (%s)", ps$res$prep$control), sprintf("Treated (%s)", ps$res$prep$treated)))
  psl_spec <- module_style_server(input, output, "psl_", function() c("Before matching", "After matching"))
  ps_hist_obj <- shiny::reactive({ shiny::req(ps$res); psm_plot_ps(ps$res, psh_spec()) })
  output$ps_hist_plot <- preview_image(ps_hist_obj, input, session, "psh")
  output$psh_dl <- export_handler(input, "psh", ps_hist_obj, "plotwise_propensity_scores")
  shiny::observeEvent(input$psh_pin, {
    if (!is.function(ctx$pin_plot)) return()
    p <- tryCatch(ps_hist_obj(), error = function(e) NULL)
    if (!is.null(p)) ctx$pin_plot("Propensity score overlap", p, list(source = "module", module = "psm"))
  })

  output$ps_balance <- shiny::renderUI({
    r <- ps$res; if (is.null(r)) return(ps_need())
    b <- r$balance[, c("Covariate", "Treated mean (before)", "Control mean (before)", "SMD before", "Treated mean (after)", "Control mean (after)", "SMD after", "Variance ratio after")]
    cls <- c(good = "alert-success", moderate = "alert-warning", poor = "alert-danger")[[r$verdict]]
    shiny::tagList(
      shiny::div(class = paste("alert small", cls), shiny::strong(sprintf("Largest |SMD| after matching: %.2f. ", r$worst)),
        switch(r$verdict, good = "All covariates are balanced (< 0.1).", moderate = "Some covariates are still imbalanced (0.1 to 0.25): adjust for them in the outcome analysis or change the settings.",
               poor = "Balance is poor (> 0.25): change the propensity model or settings before estimating the effect.")),
      notes_ui(r$notes),
      module_style_ui("psl_"), preview_output("ps_love_plot"), export_ui("psl", 6, max(3, 0.28 * nrow(b) + 1.2), pin_id = "psl_pin"),
      shiny::p(class = "small text-muted", "SMD = difference in means divided by the pooled SD before matching (the same denominator before and after). For categories, each level is shown as a proportion."),
      mod_table(b, digits = list(`Treated mean (before)` = 2, `Control mean (before)` = 2, `SMD before` = 2, `Treated mean (after)` = 2, `Control mean (after)` = 2, `SMD after` = 2, `Variance ratio after` = 2)))
  })
  ps_love_obj <- shiny::reactive({ shiny::req(ps$res); psm_plot_love(ps$res, psl_spec()) })
  output$ps_love_plot <- preview_image(ps_love_obj, input, session, "psl")
  output$psl_dl <- export_handler(input, "psl", ps_love_obj, "plotwise_balance_love_plot")
  shiny::observeEvent(input$psl_pin, {
    if (!is.function(ctx$pin_plot)) return()
    p <- tryCatch(ps_love_obj(), error = function(e) NULL)
    if (!is.null(p)) ctx$pin_plot("Covariate balance (Love plot)", p, list(source = "module", module = "psm"))
  })

  output$ps_effect <- shiny::renderUI({
    r <- ps$res; if (is.null(r)) return(ps_need())
    if (is.null(r$effect)) return(shiny::div(class = "text-muted p-4 text-center", "Choose an outcome in the sidebar and match again to estimate the treatment effect."))
    e <- r$effect; raw <- r$effect_raw; bin <- r$outcome_type$type == "binary"; k <- if (bin) 100 else 1
    tab <- data.frame(Sample = c("Before matching (all subjects)", "After matching"),
      Treated = k * c(raw$mean_t, e$mean_t), Control = k * c(raw$mean_c, e$mean_c), Difference = k * c(raw$estimate, e$estimate),
      `95% CI low` = k * c(raw$lo, e$lo), `95% CI high` = k * c(raw$hi, e$hi), p = c(raw$p, e$p), check.names = FALSE)
    shiny::tagList(
      if (r$verdict == "poor") shiny::div(class = "alert alert-danger small", "Balance is poor: do not interpret this estimate."),
      shiny::div(class = "pw-report mb-2", id = "ps-sentence", psm_sentence(r)),
      shiny::tags$button(class = "btn btn-sm btn-outline-secondary mb-3", onclick = "pwCopy('ps-sentence')", shiny::icon("copy"), " Copy"),
      mod_table(tab, digits = list(Treated = 2, Control = 2, Difference = 2, `95% CI low` = 2, `95% CI high` = 2)),
      shiny::p(class = "small text-muted", if (bin) sprintf("Values are percentages with %s = '%s' and differences are risk differences in percentage points. ", r$prep$outcome, r$outcome_type$event) else "",
        sprintf("After matching: weighted least squares with %s; %d matched sets. Before matching: Welch's t test (unadjusted, for comparison only).", e$se_type, e$n_clusters)))
  })

  output$ps_report <- shiny::renderUI({
    r <- ps$res; if (is.null(r)) return(ps_need())
    shiny::tagList(
      shiny::h5("Methods paragraph"),
      shiny::div(class = "pw-report", id = "ps-methods", psm_methods_text(r)),
      shiny::tags$button(class = "btn btn-sm btn-outline-secondary mt-1 mb-3", onclick = "pwCopy('ps-methods')", shiny::icon("copy"), " Copy methods"),
      shiny::h5("What to report"),
      shiny::tags$ul(class = "small",
        shiny::tags$li("How covariates were chosen, the propensity model, the matching method, ratio, caliper and replacement."),
        shiny::tags$li("Numbers of treated and control subjects before and after matching, and who could not be matched (a flow diagram helps)."),
        shiny::tags$li("A balance table (means/proportions and SMDs before and after) and a Love plot; no p values for balance."),
        shiny::tags$li("The estimate with its 95% CI, the estimand (effect in the treated), and the standard-error method."),
        shiny::tags$li("Observational studies: follow the STROBE checklist.")),
      shiny::div(class = "d-flex gap-2 flex-wrap",
        shiny::downloadButton("ps_xlsx", "Download Excel (matched data, balance, results)", class = "btn-primary"),
        shiny::downloadButton("ps_csv", "Matched data (CSV)", class = "btn-outline-secondary"),
        shiny::actionButton("ps_to_main", "Open matched cohort (Dataset)", class = "btn-outline-primary btn-sm", icon = shiny::icon("table")),
        if (!is.null(r$effect) && identical(r$outcome_type$type, "numeric"))
          shiny::actionButton("ps_to_column", "Compare matched outcome (Graph)", class = "btn-outline-primary btn-sm", icon = shiny::icon("chart-column"))),
      shiny::h6(class = "mt-4", "References"), ref_list(MODULE_REFS[["Propensity score matching"]]))
  })
  ps_sheets <- function(r) {
    m <- r$matched
    out <- list(README = data.frame(Item = c("Created", "Software", "Treatment", "Covariates", "Settings", "Summary", "Methods"),
      Value = c(format(Sys.time(), "%Y-%m-%d %H:%M"), sprintf("Plotwise %s, R %s.%s", pw_version(), R.version$major, R.version$minor),
                sprintf("%s = %s (treated) vs %s", r$opts$treat, r$prep$treated, r$prep$control), paste(r$prep$covs, collapse = ", "),
                sprintf("ratio 1:%d; caliper %s; %s replacement; order %s", r$opts$ratio, if (is.null(r$caliper_abs)) "none" else paste(r$opts$caliper, "SD of logit"), if (isTRUE(r$opts$replace)) "with" else "without", r$opts$order),
                psm_sentence(r), psm_methods_text(r))),
      `Matched data` = m[m$`Matching weight` > 0, , drop = FALSE], `All subjects` = m, Balance = r$balance, Notes = r$notes,
      References = data.frame(Reference = cite(MODULE_REFS[["Propensity score matching"]])))
    if (!is.null(r$effect)) out$Effect <- data.frame(Sample = c("Before matching", "After matching"),
      Estimate = c(r$effect_raw$estimate, r$effect$estimate), CI_low = c(r$effect_raw$lo, r$effect$lo), CI_high = c(r$effect_raw$hi, r$effect$hi),
      p = c(r$effect_raw$p, r$effect$p), Method = c("Welch t test (unadjusted)", paste("Weighted least squares,", r$effect$se_type)))
    out
  }
  output$ps_xlsx <- shiny::downloadHandler(filename = function() sprintf("plotwise_psm_%s.xlsx", format(Sys.Date())),
    content = function(file) writexl::write_xlsx(ps_sheets(ps$res), file))
  output$ps_csv <- shiny::downloadHandler(filename = function() "matched_data.csv",
    content = function(file) { m <- ps$res$matched; utils::write.csv(m[m$`Matching weight` > 0, , drop = FALSE], file, row.names = FALSE) })
  shiny::observeEvent(input$ps_to_main, {
    r <- ps$res; shiny::req(r)
    m <- r$matched[r$matched$`Matching weight` > 0, , drop = FALSE]
    keep <- intersect(unique(c(r$prep$outcome, r$opts$treat, r$prep$covs)), names(m))
    shiny::req(length(keep) >= 1L)
    d <- m[, keep, drop = FALSE]
    rownames(d) <- NULL
    tys <- stats::setNames(lapply(keep, function(cn) {
      v <- d[[cn]]
      uv <- unique(stats::na.omit(trimws(as.character(v))))
      if (length(uv) == 2L) "binary" else if (is.numeric(v)) "number" else "category"
    }), keep)
    preds <- setdiff(intersect(unique(c(r$opts$treat, r$prep$covs)), keep), r$prep$outcome %||% "")
    roles <- list(outcome = r$prep$outcome, predictors = preds)
    has_out <- !is.null(r$prep$outcome) && nzchar(r$prep$outcome %||% "")
    ctx$load_table(list(type = "dataset", paired = FALSE, data = d, roles = roles, types = tys), popup = FALSE,
                   goal = if (has_out) "regression_multi" else NULL, graph = if (has_out) "forest" else NULL)
    shiny::showNotification("Matched cohort loaded as a Dataset table in the main workspace.", duration = 6)
  })
  shiny::observeEvent(input$ps_to_column, {
    r <- ps$res; shiny::req(r, r$prep$outcome)
    m <- r$matched[r$matched$`Matching weight` > 0, , drop = FALSE]
    tr <- as.character(m[[r$opts$treat]]); yy <- suppressWarnings(as.numeric(m[[r$prep$outcome]]))
    c_vals <- yy[tr == r$prep$control]; t_vals <- yy[tr == r$prep$treated]
    nmax <- max(length(c_vals), length(t_vals))
    d <- stats::setNames(data.frame(c(c_vals, rep(NA_real_, nmax - length(c_vals))),
                                    c(t_vals, rep(NA_real_, nmax - length(t_vals))), check.names = FALSE),
                         c(r$prep$control, r$prep$treated))
    ctx$load_table(list(type = "column", paired = FALSE, data = d), popup = FALSE, goal = "compare", graph = "raincloud")
    if (is.function(ctx$came_from)) ctx$came_from("Propensity score matching", "psm", list(ps_tabs = input$ps_tabs %||% "data"))
    shiny::showNotification("Matched outcome loaded into the main Graph editor.", duration = 6)
  })

  # ---- route undo/redo shortcuts to the page that is open --------------------------------
  route <- function(from, to) switch(input$nav %||% "", qpcr = qp_restore(from, to), batch = bt_restore(from, to), psm = ps_restore(from, to), NULL)
  shiny::observeEvent(input$pw_undo, route("undo", "redo"))
  shiny::observeEvent(input$pw_redo, route("redo", "undo"))
}

# All qPCR tables as named sheets for the Excel report
qpcr_report_sheets <- function(r, checklist, wells) {
  sm <- r$summary
  readme <- data.frame(Item = c("Created", "Software", "Guideline", "Reference genes", "Control group", "Methods paragraph", "Figure legend"),
    Value = c(format(Sys.time(), "%Y-%m-%d %H:%M"), sprintf("Plotwise %s, R %s.%s", pw_version(), R.version$major, R.version$minor),
              "MIQE 2.0 (Bustin et al., Clin Chem 2025;71:634-651)", paste(r$refs, collapse = ", "), r$control,
              qpcr_methods_text(r), qpcr_legend_text(r)))
  out <- list(README = readme, `MIQE 2.0 checklist` = checklist, `Fold changes` = r$stats %||% data.frame(note = "No comparisons"),
              `Group summary` = sm, `NRQ per sample` = r$nrq, `Replicates (per sample)` = r$reps,
              Efficiency = r$efficiency, `Negative controls` = r$controls %||% data.frame(note = "None in data"),
              `Quality notes` = r$notes, `Cq per well` = wells)
  if (length(r$curves)) out$`Standard curve levels` <- do.call(rbind, lapply(names(r$curves), function(g) cbind(Gene = g, r$curves[[g]]$levels)))
  if (!is.null(r$ref_info)) out$`Reference genes` <- r$ref_info$table
  if (!is.null(r$calibration)) { out$`Inter-run calibration` <- r$calibration; out$`Calibrator reproducibility` <- r$irc }
  if (!is.null(r$absolute)) out$`Absolute quantities` <- r$absolute
  out$References <- data.frame(Reference = cite(unique(unlist(MODULE_REFS[1:2]))))
  out
}
