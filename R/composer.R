# Multi-panel Figure Composer -----------------------------------------------------------
# Pure-R composition helpers built on patchwork. Wraps nested patchwork panels
# (e.g. Kaplan-Meier + risk table, ANOVA/regression residual diagnostics,
# estimation plots, batch PCA before/after) with wrap_elements(full = p) so each
# pinned item keeps its internal layout and receives exactly one panel tag (A, B, ...).

COMPOSER_LAYOUTS <- c(
  "Automatic grid"         = "auto",
  "Side by side (1 row)"   = "row",
  "Stacked (1 column)"     = "col",
  "2 \u00D7 2 grid"        = "2x2",
  "1 wide top + 2 bottom"  = "1plus2",
  "2 top + 1 wide bottom"  = "2plus1",
  "1 tall left + 2 right"  = "1left2"
)

COMPOSER_TAGS <- c(
  "A, B, C\u2026" = "A",
  "a, b, c\u2026" = "a",
  "1, 2, 3\u2026" = "1",
  "None"          = "none"
)

# Read a raster image file (PNG, JPEG, TIFF, or ImageMagick-supported)
read_raster_image <- function(path) {
  if (exists("read_plot_raster", mode = "function")) {
    img <- read_plot_raster(path)
    if (!is.null(img)) return(img)
  }
  if (is.null(path) || !is.character(path) || !nzchar(path) || !file.exists(path)) {
    stop("Uploaded image file does not exist.", call. = FALSE)
  }
  stop("Unsupported or unreadable image format.", call. = FALSE)
}

# Cropping uploaded images. `crop` = fractions cut from each edge: c(left, right, top, bottom),
# each 0 to 0.45. Works on numeric image arrays (png/jpeg/tiff) and on raster matrices (magick).
CROP_MAX <- 0.45
crop_raster <- function(img, crop = c(0, 0, 0, 0)) {
  crop <- pmin(CROP_MAX, pmax(0, suppressWarnings(as.numeric(crop %||% c(0, 0, 0, 0)))))
  if (length(crop) != 4 || anyNA(crop) || all(crop == 0)) return(img)
  h <- dim(img)[1]; w <- dim(img)[2]
  r1 <- floor(h * crop[3]) + 1L; r2 <- h - floor(h * crop[4])
  c1 <- floor(w * crop[1]) + 1L; c2 <- w - floor(w * crop[2])
  if (r2 < r1 || c2 < c1) return(img)
  if (length(dim(img)) == 3L) img[r1:r2, c1:c2, , drop = FALSE] else img[r1:r2, c1:c2, drop = FALSE]
}

# Margins to trim so only the content remains: rows and columns at the edges that are (almost)
# white or fully transparent. Returns c(left, right, top, bottom) fractions, as crop_raster() takes.
image_trim_bounds <- function(img, tol = 0.03) {
  h <- dim(img)[1]; w <- dim(img)[2]
  blank <- if (length(dim(img)) == 3L) {
    nc <- dim(img)[3]; white <- matrix(TRUE, h, w)
    for (k in seq_len(min(3L, nc))) white <- white & img[, , k] >= 1 - tol
    if (nc %in% c(2L, 4L)) white | img[, , nc] <= tol else white
  } else if (inherits(img, "raster") || is.character(img)) {
    m <- grDevices::col2rgb(as.vector(as.matrix(img)), alpha = TRUE) / 255
    matrix(colSums(m[1:3, , drop = FALSE] >= 1 - tol) == 3 | m[4, ] <= tol, nrow = h, ncol = w)
  } else matrix(img >= 1 - tol, nrow = h, ncol = w)
  rows <- which(rowSums(!blank) > 0); cols <- which(colSums(!blank) > 0)
  if (!length(rows) || !length(cols)) return(c(0, 0, 0, 0))
  pmin(CROP_MAX, c((min(cols) - 1) / w, (w - max(cols)) / w, (min(rows) - 1) / h, (h - max(rows)) / h))
}

# Wrap an external raster image as a ggplot panel preserving native aspect ratio (after cropping)
external_image_plot <- function(path, title = "", crop = c(0, 0, 0, 0)) {
  img <- crop_raster(read_raster_image(path), crop)
  dm <- dim(img)
  asp <- if (!is.null(dm) && length(dm) >= 2L && dm[2] > 0) dm[1] / dm[2] else 1
  rg <- grid::rasterGrob(img, interpolate = TRUE)
  p <- ggplot2::ggplot() +
    ggplot2::annotation_custom(rg, xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf) +
    ggplot2::coord_fixed(ratio = asp, xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) +
    ggplot2::theme_void() +
    ggplot2::theme(plot.margin = ggplot2::margin(2, 2, 2, 2))
  if (nzchar(trimws(title %||% ""))) {
    p <- p + ggplot2::labs(title = title) +
      ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", hjust = 0.5, size = 11))
  }
  p
}

# Create a composer panel directly from an external image file (PNG, JPG, TIFF). The file and the
# crop are kept with the panel, so the crop can be changed later and the image saved in projects.
composer_image_panel <- function(path, label = NULL, id = NULL, crop = c(0, 0, 0, 0)) {
  lbl <- if (!is.null(label) && nzchar(trimws(label))) trimws(label) else basename(path)
  p <- external_image_plot(path, crop = crop)
  pn <- composer_panel(id = id, label = lbl, plot = p, source = "upload")
  pn$image <- list(path = path, crop = as.numeric(crop))
  pn
}

# Construct a pinned composer panel item
composer_panel <- function(id, label, plot, source = "main", tbl = NULL, spec = NULL,
                           result_test = NULL, result_opts = NULL) {
  if (is.null(plot) || (!inherits(plot, "ggplot") && !inherits(plot, "patchwork"))) {
    stop("Each pinned panel must contain a valid ggplot or patchwork object.", call. = FALSE)
  }
  list(
    id = as.character(id %||% paste0("p", sample.int(1e6, 1))),
    label = as.character(label %||% "Panel"),
    plot = plot,
    source = as.character(source %||% "main"),
    tbl = tbl,
    spec = spec,
    result_test = result_test,
    result_opts = result_opts
  )
}

# Assemble pinned panels into a single multi-panel patchwork figure
compose_figure <- function(panels, layout = "auto", tag_levels = "A", unify_font = FALSE,
                           base_size = 11, font_family = "sans", title = "",
                           subtitle = "", caption = "", collect_guides = FALSE) {
  if (is.null(panels) || !length(panels)) {
    stop("Pin at least one graph from the Graph tab or a module to compose a figure.", call. = FALSE)
  }
  blank <- function(x) {
    x <- trimws(as.character(x %||% ""))
    if (!nzchar(x)) NULL else x
  }
  bs <- suppressWarnings(as.numeric(base_size %||% 11))
  if (!is.finite(bs) || bs <= 0) bs <- 11
  ff <- if (nzchar(font_family %||% "")) font_family else "sans"

  prepared <- lapply(panels, function(item) {
    p <- if (is.list(item) && !inherits(item, "ggplot") && !inherits(item, "patchwork")) item$plot else item
    if (inherits(p, "patchwork")) {
      # Keep composite sub-figures (KM + risk table, residual 2-up, estimation) as a single tagged unit
      patchwork::wrap_elements(full = p)
    } else if (isTRUE(unify_font)) {
      p + ggplot2::theme(text = ggplot2::element_text(size = bs, family = ff))
    } else {
      p
    }
  })

  n <- length(prepared)
  lay <- layout %||% "auto"
  if (lay %in% c("1plus2", "2plus1", "1left2") && n != 3L) lay <- "auto"

  gd <- if (isTRUE(collect_guides) && n > 1L) "collect" else "keep"
  lay_arg <- switch(lay,
    row    = patchwork::plot_layout(nrow = 1L, ncol = n, guides = gd),
    col    = patchwork::plot_layout(ncol = 1L, nrow = n, guides = gd),
    `2x2`  = patchwork::plot_layout(ncol = min(2L, n), guides = gd),
    `1plus2` = patchwork::plot_layout(design = "AA\nBC", guides = gd),
    `2plus1` = patchwork::plot_layout(design = "AB\nCC", guides = gd),
    `1left2` = patchwork::plot_layout(design = "AB\nAC", guides = gd),
    patchwork::plot_layout(ncol = if (n <= 2L) n else if (n <= 4L) 2L else 3L, guides = gd)
  )

  fig <- patchwork::wrap_plots(prepared) + lay_arg
  tl <- if (identical(tag_levels, "none") || is.null(tag_levels) || !nzchar(tag_levels)) NULL else tag_levels

  fig + patchwork::plot_annotation(
    tag_levels = tl,
    title = blank(title),
    subtitle = blank(subtitle),
    caption = blank(caption),
    theme = ggplot2::theme(
      plot.tag = ggplot2::element_text(face = "bold", size = bs + 2, family = ff),
      plot.title = ggplot2::element_text(face = "bold", size = bs + 2, family = ff, hjust = 0.5),
      plot.subtitle = ggplot2::element_text(size = bs, family = ff, hjust = 0.5),
      plot.caption = ggplot2::element_text(size = max(7, bs * 0.8), family = ff, colour = "grey35")
    )
  )
}
