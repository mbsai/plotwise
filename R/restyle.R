# Restyle a finished ggplot with the settings of an "Adjust the graph" panel (module graphs whose
# builders do not take a style spec: Advanced analyses, Model organisms, the study design graph,
# the power curve and the qPCR curve and reference-gene graphs). Shiny-free; tested in
# tests/testthat/test-restyle.R.
#
# What it changes:
#   - titles and axis titles, when typed;
#   - colours of a discrete colour or fill scale (scheme, or one colour per level);
#   - point size, point shape and line thickness, only when they differ from the panel's defaults,
#     so a graph keeps its own sizes until the user moves those controls;
#   - axis limits (zoom without dropping data) on ordinary x-y graphs;
#   - overall style, font, font size, frame and legend, through apply_theme().

RESTYLE_DEFAULTS <- list(point_size = 2.5, line_width = 0.7, point_shape = 16L)
RESTYLE_LINE_GEOMS <- c("GeomLine", "GeomPath", "GeomStep", "GeomSmooth", "GeomErrorbar", "GeomErrorbarh",
                        "GeomSegment", "GeomHline", "GeomVline", "GeomAbline", "GeomLinerange", "GeomPointrange",
                        "GeomRibbon", "GeomArea", "GeomDensity", "GeomCurve")

# Levels of the plot's discrete colour or fill scale (what the colour pickers list).
plot_discrete_levels <- function(p) {
  if (!inherits(p, "ggplot")) return(character())
  b <- tryCatch(suppressWarnings(suppressMessages(ggplot2::ggplot_build(p))), error = function(e) NULL)
  if (is.null(b)) return(character())
  for (a in c("colour", "fill")) {
    sc <- b$plot$scales$get_scales(a)
    if (!is.null(sc) && inherits(sc, "ScaleDiscrete")) {
      lv <- tryCatch(sc$get_limits(), error = function(e) NULL)
      if (length(lv)) return(as.character(lv))
    }
  }
  character()
}

restyle_plot <- function(p, spec) {
  if (!inherits(p, "ggplot") || !is.list(spec) || !length(spec)) return(p)
  nz <- function(x) is.character(x) && length(x) == 1L && !is.na(x) && nzchar(trimws(x))
  num <- function(x) { v <- suppressWarnings(as.numeric(x)); if (length(v) == 1L && is.finite(v)) v else NA_real_ }
  moved <- function(k) { v <- num(spec[[k]]); is.finite(v) && abs(v - RESTYLE_DEFAULTS[[k]]) > 1e-9 }

  # titles
  if (nz(spec$title)) p$labels$title <- spec$title
  if (nz(spec$subtitle)) p$labels$subtitle <- spec$subtitle
  if (nz(spec$x_title)) p$labels$x <- spec$x_title
  if (nz(spec$y_title)) p$labels$y <- spec$y_title

  # points and lines
  shp <- num(spec$point_shape)
  for (i in seq_along(p$layers)) {
    l <- p$layers[[i]]; g <- class(l$geom)[1]
    if (g %in% c("GeomPoint", "GeomJitter") || inherits(l$geom, "GeomPoint")) {
      if (moved("point_size")) l$aes_params$size <- num(spec$point_size)
      if (is.finite(shp) && shp != RESTYLE_DEFAULTS$point_shape) l$aes_params$shape <- shp
    }
    if (g %in% RESTYLE_LINE_GEOMS && moved("line_width")) l$aes_params$linewidth <- num(spec$line_width)
    p$layers[[i]] <- l
  }

  # colours of a discrete scale
  lv <- plot_discrete_levels(p)
  if (length(lv)) {
    cols <- palette_colors(spec$palette %||% "Colour-blind safe (Okabe-Ito)", length(lv), spec$colors %||% character())
    if (length(cols) >= length(lv)) {
      vals <- stats::setNames(cols[seq_along(lv)], lv)
      b <- tryCatch(suppressWarnings(suppressMessages(ggplot2::ggplot_build(p))), error = function(e) NULL)
      has <- function(a) !is.null(b) && inherits(b$plot$scales$get_scales(a), "ScaleDiscrete")
      p <- suppressMessages({
        if (has("colour")) p <- p + ggplot2::scale_colour_manual(values = vals, name = p$labels$colour %||% ggplot2::waiver())
        if (has("fill")) p <- p + ggplot2::scale_fill_manual(values = vals, name = p$labels$fill %||% ggplot2::waiver())
        p })
    }
  }

  # axis limits: zoom, keeping every observation in the statistics already drawn
  if (inherits(p$coordinates, "CoordCartesian") && !inherits(p$coordinates, "CoordFlip") && !inherits(p$coordinates, "CoordFixed")) {
    xl <- c(num(spec$x_min), num(spec$x_max)); yl <- c(num(spec$y_min), num(spec$y_max))
    if (any(is.finite(xl)) || any(is.finite(yl))) {
      b <- tryCatch(suppressWarnings(suppressMessages(ggplot2::ggplot_build(p))), error = function(e) NULL)
      pp <- if (!is.null(b)) b$layout$panel_params[[1]] else NULL
      fill_lim <- function(l, r) if (all(is.finite(l))) l else if (!is.null(r) && is.numeric(r)) ifelse(is.finite(l), l, r) else NULL
      xr <- if (any(is.finite(xl))) fill_lim(xl, pp$x.range) else NULL
      yr <- if (any(is.finite(yl))) fill_lim(yl, pp$y.range) else NULL
      p <- suppressMessages(p + ggplot2::coord_cartesian(xlim = xr, ylim = yr, expand = is.null(xr) && is.null(yr)))
    }
  }

  # overall style, font and legend (the same theme code as the Graph page). apply_theme() takes the
  # title and subtitle from the spec, so the graph's own ones are passed in when none were typed.
  spec$title <- if (nz(spec$title)) spec$title else (p$labels$title %||% "")
  spec$subtitle <- if (nz(spec$subtitle)) spec$subtitle else (p$labels$subtitle %||% "")
  apply_theme(p, spec)
}
