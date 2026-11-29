# Make groups from a variable (stratification). Shiny-free.
# A numeric variable (a gene's expression or fold change, a marker, a score) is split into groups
# that can then be used as the grouping of the table: compare other variables, heatmaps, volcano or
# survival curves between "high" and "low", or "up", "no change" and "down".
#
# Cautions shown with every split: cutting a continuous variable into groups loses information
# (Royston et al. 2006), and choosing the cut-off after looking at the outcome inflates false
# positives (Altman et al. 1994). Median and quantile splits are conventions, not biology.

STRATIFY_METHODS <- c("Median split (low / high)" = "median", "Thirds (tertiles)" = "tertiles", "Quarters (quartiles)" = "quartiles",
                      "My own cut-offs" = "cutoffs", "Fold change: up / no change / down" = "fold")

# Split numeric values into groups.
# method: "median", "tertiles", "quartiles", "cutoffs" (cut = numeric vector), "fold"
# (fc = fold threshold, e.g. 2; scale = "ratio" (values are fold changes, 1 = no change) or
# "log2" (values are log2 fold changes, 0 = no change)). Returns list(groups (factor), summary
# (data.frame), breaks, notes).
stratify_values <- function(x, method = "median", cut = NULL, fc = 2, scale = c("ratio", "log2"), name = "Variable") {
  scale <- match.arg(scale)
  x <- suppressWarnings(as.numeric(x)); ok <- !is.na(x)
  if (sum(ok) < 4) stop("The variable needs at least 4 numeric values to make groups.", call. = FALSE)
  notes <- character()
  if (method %in% c("median", "tertiles", "quartiles")) {
    probs <- switch(method, median = c(0, .5, 1), tertiles = c(0, 1/3, 2/3, 1), quartiles = c(0, .25, .5, .75, 1))
    br <- unique(stats::quantile(x[ok], probs, names = FALSE, type = 7))
    if (length(br) < length(probs)) stop("Too many tied values to split into equal-sized groups; use your own cut-offs.", call. = FALSE)
    labs <- switch(method, median = c("Low", "High"), tertiles = c("Low", "Middle", "High"), quartiles = c("Q1 (lowest)", "Q2", "Q3", "Q4 (highest)"))
    g <- cut(x, br, labels = labs, include.lowest = TRUE, right = TRUE)
    notes <- c(notes, sprintf("Groups are split at the %s of this data set (%s), so another study would use different cut-offs.",
                              if (method == "median") "median" else "quantiles", paste(signif(br[-c(1, length(br))], 4), collapse = ", ")))
    br_in <- br[-c(1, length(br))]
  } else if (method == "cutoffs") {
    br_in <- sort(unique(suppressWarnings(as.numeric(cut)))); br_in <- br_in[is.finite(br_in)]
    if (!length(br_in)) stop("Give one or more cut-off values, e.g. 2 or 1, 5.", call. = FALSE)
    br <- c(-Inf, br_in, Inf); fmt <- function(v) format(signif(v, 4))
    labs <- vapply(seq_len(length(br) - 1), function(i) if (i == 1) sprintf("< %s", fmt(br[2])) else if (i == length(br) - 1) sprintf("\u2265 %s", fmt(br[i]))
                   else sprintf("%s to < %s", fmt(br[i]), fmt(br[i + 1])), "")
    g <- cut(x, br, labels = labs, right = FALSE)
  } else if (method == "fold") {
    if (!is.finite(fc) || fc <= 1) stop("The fold-change threshold must be above 1 (e.g. 2 for a two-fold change).", call. = FALSE)
    if (scale == "ratio" && any(x[ok] <= 0)) stop("Fold changes as ratios must be positive. If the values are log2 fold changes, choose 'log2 fold change'.", call. = FALSE)
    lx <- if (scale == "ratio") log2(x) else x; t <- log2(fc)
    g <- factor(ifelse(is.na(lx), NA, ifelse(lx >= t, "Up", ifelse(lx <= -t, "Down", "No change"))), levels = c("Down", "No change", "Up"))
    br_in <- if (scale == "ratio") c(1 / fc, fc) else c(-t, t)
    notes <- c(notes, sprintf("Up: fold change \u2265 %s; down: \u2264 1/%s; otherwise no change. This assumes the values are already %s relative to a reference.",
                              format(fc), format(fc), if (scale == "ratio") "fold changes (ratios)" else "log2 fold changes"))
  } else stop("Unknown method.", call. = FALSE)
  g <- droplevels(g)
  tab <- data.frame(Group = levels(g), n = as.integer(table(g)), check.names = FALSE)
  rng <- t(vapply(levels(g), function(l) { v <- x[!is.na(g) & g == l]; c(min(v), stats::median(v), max(v)) }, numeric(3)))
  tab$Min <- rng[, 1]; tab$Median <- rng[, 2]; tab$Max <- rng[, 3]
  if (any(tab$n < 5)) notes <- c(notes, sprintf("Some groups have fewer than 5 values (%s): comparisons will be very imprecise.", paste(tab$Group[tab$n < 5], collapse = ", ")))
  if (sum(!ok)) notes <- c(notes, sprintf("%d row(s) with no value for %s are left without a group.", sum(!ok), name))
  notes <- c(notes,
             "Splitting a continuous variable into groups throws away information and lowers power; analysing it as a number (e.g. correlation or regression) is usually better (Royston et al. 2006).",
             "Choose the cut-off before looking at the outcome. Trying several cut-offs and keeping the one with the smallest p value gives false positives (Altman et al. 1994).")
  list(groups = g, summary = tab, breaks = br_in, notes = notes, method = method, x = x)
}

# Add the groups to a table. Multivariable tables use their first text column as the grouping, so
# with as_grouping = TRUE the new column is placed first (the old grouping stays as a later column).
stratify_table <- function(tbl, column, res, new_name = NULL, as_grouping = TRUE) {
  d <- tbl$data; nm <- new_name %||% sprintf("%s group", column)
  nm <- make.unique(c(names(d), nm))[ncol(d) + 1]
  d[[nm]] <- as.character(res$groups)
  if (isTRUE(as_grouping) && identical(tbl$type, "multivariable")) d <- d[c(nm, setdiff(names(d), nm))]
  tbl$data <- d
  tbl
}

# Histogram of the variable with the cut-offs (for the preview)
plot_stratify <- function(res, name = "Variable") {
  df <- data.frame(x = res$x[!is.na(res$x)], g = res$groups[!is.na(res$x)])
  ggplot2::ggplot(df, ggplot2::aes(x, fill = g)) + ggplot2::geom_histogram(bins = max(8, min(30, ceiling(sqrt(nrow(df)) * 2))), colour = "white", boundary = 0) +
    ggplot2::geom_vline(xintercept = res$breaks, linetype = 2) + ggplot2::scale_fill_manual(values = palette_colors("Colour-blind safe (Okabe-Ito)", nlevels(df$g)), name = NULL) +
    ggplot2::labs(x = name, y = "Count") + ggplot2::theme_classic(base_size = 12) + ggplot2::theme(legend.position = "top")
}
