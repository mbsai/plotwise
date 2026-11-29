# Dose-response: 4-parameter logistic (variable slope) ---------------------------------
# Y = Bottom + (Top - Bottom) / (1 + 10^((LogEC50 - X) * HillSlope)),  X = log10(concentration)

# Decide whether X holds concentrations (to be logged) or log values already.
dose_prep <- function(tbl, x_scale = "auto") {
  l <- xy_long(tbl)
  x <- l$x
  if (x_scale == "auto") {
    pos <- x[x > 0]
    # Concentrations: all positive and either spanning >= 100-fold, or spaced evenly on a log
    # scale (dilution series: each step multiplies) rather than evenly as plain numbers.
    ux <- sort(unique(pos))
    cv <- function(v) if (length(v) > 1 && mean(v) != 0) stats::sd(v) / abs(mean(v)) else Inf
    geometric <- length(ux) >= 4 && cv(diff(log(ux))) < cv(diff(ux))
    x_scale <- if (any(x < 0) || !length(pos)) "log" else if (max(pos) / min(pos) >= 100 || geometric) "conc" else "log"
  }
  note <- NULL
  if (x_scale == "conc") {
    if (any(l$x <= 0)) {
      note <- sprintf("%d point(s) with zero concentration were left out: log(0) is undefined. Show the zero-dose control as a separate point if needed.", sum(l$x <= 0))
      l <- l[l$x > 0, ]
    }
    l$lx <- log10(l$x)
  } else l$lx <- l$x
  list(data = l, scale = x_scale, note = note)
}

fp4 <- function(x, bottom, top, logec50, hill) bottom + (top - bottom) / (1 + 10^((logec50 - x) * hill))

# Fit one curve; fixed values for bottom/top are optional (NA = fit it).
fit_4pl <- function(x, y, fix_bottom = NA, fix_top = NA) {
  d <- data.frame(x = x, y = y)
  b <- if (is.na(fix_bottom)) quote(bottom) else fix_bottom
  t <- if (is.na(fix_top)) quote(top) else fix_top
  form <- stats::as.formula(bquote(y ~ .(b) + (.(t) - .(b)) / (1 + 10^((logec50 - x) * hill))))
  mx <- tapply(y, x, mean); xs <- as.numeric(names(mx))
  slope_sign <- if (stats::cor(xs, mx) >= 0) 1 else -1
  mid <- (max(mx) + min(mx)) / 2
  best <- NULL
  for (h in slope_sign * c(1, 0.5, 2, 3)) for (shift in c(0, -0.5, 0.5)) {
    st <- list(logec50 = xs[which.min(abs(mx - mid))] + shift, hill = h)
    if (is.na(fix_bottom)) st$bottom <- min(mx)   # direction is carried by the sign of the Hill slope
    if (is.na(fix_top)) st$top <- max(mx)
    f <- tryCatch(stats::nls(form, data = d, start = st, control = stats::nls.control(maxiter = 500, warnOnly = FALSE)),
                  error = function(e) NULL)
    if (!is.null(f) && (is.null(best) || stats::deviance(f) < stats::deviance(best))) best <- f
  }
  best
}

dose_params <- function(f, fix_bottom, fix_top) {
  co <- stats::coef(f)
  se <- sqrt(diag(stats::vcov(f)))
  q <- stats::qt(0.975, stats::df.residual(f))
  get <- function(nm, fixed) if (nm %in% names(co)) c(co[[nm]], se[[nm]], co[[nm]] - q * se[[nm]], co[[nm]] + q * se[[nm]])
                             else c(fixed, NA, NA, NA)
  rbind(Bottom = get("bottom", fix_bottom), Top = get("top", fix_top),
        HillSlope = get("hill", NA), LogEC50 = get("logec50", NA))
}

run_dose <- function(tbl, opts, alpha) {
  fb <- opts$fix_bottom %||% NA; ft <- opts$fix_top %||% NA
  if (length(fb) == 0 || is.null(fb)) fb <- NA
  if (length(ft) == 0 || is.null(ft)) ft <- NA
  pr <- dose_prep(tbl, opts$x_scale %||% "auto")
  l <- pr$data
  conc <- pr$scale == "conc"
  fits <- list(); rows <- list(); ptab <- list(); s <- character(); reps <- character()
  for (sr in levels(l$series)) {
    d <- l[l$series == sr, ]
    if (length(unique(d$lx)) < 4) { s <- c(s, sprintf("%s: fewer than 4 different X values, so a 4-parameter curve cannot be fitted.", sr)); next }
    f <- fit_4pl(d$lx, d$y, fb, ft)
    if (is.null(f)) { s <- c(s, sprintf("%s: the curve could not be fitted. Try fixing Bottom and/or Top (e.g. 0 and 100 for normalised data), or check that the data show a sigmoidal shape.", sr)); next }
    fits[[sr]] <- f
    pm <- dose_params(f, fb, ft)
    r2 <- 1 - stats::deviance(f) / sum((d$y - mean(d$y))^2)
    hill <- pm["HillSlope", 1]
    lab <- if (hill < 0) "IC50" else "EC50"
    ec <- pm["LogEC50", c(1, 3, 4)]
    ecv <- if (conc) 10^ec else ec
    rows[[sr]] <- data.frame(Series = sr, Bottom = pm["Bottom", 1], Top = pm["Top", 1], `Hill slope` = hill,
                             LogEC50 = pm["LogEC50", 1], `EC50 / IC50` = ecv[1], `CI lower` = ecv[2], `CI upper` = ecv[3],
                             `R squared` = r2, `Sy.x` = sqrt(stats::deviance(f) / stats::df.residual(f)), n = nrow(d),
                             check.names = FALSE)
    ptab[[sr]] <- data.frame(Series = sr, Parameter = rownames(pm), Estimate = pm[, 1], SE = pm[, 2],
                             `CI lower` = pm[, 3], `CI upper` = pm[, 4], check.names = FALSE, row.names = NULL)
    xr <- range(d$lx)
    warn <- c(if (pm["LogEC50", 1] < xr[1] || pm["LogEC50", 1] > xr[2]) sprintf("The %s lies outside the tested range, so it is extrapolated and unreliable.", lab),
              if (!is.na(ec[2]) && (ec[3] - ec[2]) > 2) sprintf("The 95%% CI of the %s spans more than 100-fold: the data don't define it well (add concentrations around the midpoint or more replicates).", lab),
              if (abs(hill) > 5) "The Hill slope is very steep; check you have points on the steep part of the curve.")
    s <- c(s, sprintf("%s: %s = %s%s (95%% CI %s to %s). Hill slope = %.2f%s. Bottom = %s, Top = %s. R\u00b2 = %.3f.",
                      sr, lab, fmt_num(ecv[1]), if (conc) "" else " (log units)", fmt_num(ecv[2]), fmt_num(ecv[3]), hill,
                      if (abs(abs(hill) - 1) > 0.5) if (abs(hill) > 1) " (steeper than a standard curve)" else " (shallower than a standard curve)" else "",
                      fmt_num(pm["Bottom", 1]), fmt_num(pm["Top", 1]), r2), warn)
    reps <- c(reps, sprintf("%s: %s = %s (95%% CI %s\u2013%s), Hill slope = %.2f, R\u00b2 = %.2f", sr, lab, fmt_num(ecv[1]),
                            fmt_num(ecv[2]), fmt_num(ecv[3]), hill, r2))
  }
  if (!length(fits)) stop(paste(s, collapse = " "))
  main <- do.call(rbind, rows); rownames(main) <- NULL
  params <- do.call(rbind, ptab); rownames(params) <- NULL

  # Do the EC50s differ? Extra sum-of-squares F test: shared vs separate LogEC50
  p <- NA; cmp <- NULL
  if (length(fits) >= 2 && is.na(fb) && is.na(ft)) {
    d <- l[l$series %in% names(fits), ]; d$s <- as.integer(droplevels(d$series))
    co <- do.call(rbind, lapply(fits, stats::coef))
    g <- tryCatch(stats::nls(y ~ bottom[s] + (top[s] - bottom[s]) / (1 + 10^((logec50 - lx) * hill[s])), data = d,
                             start = list(bottom = co[, "bottom"], top = co[, "top"], hill = co[, "hill"],
                                          logec50 = mean(co[, "logec50"])),
                             control = stats::nls.control(maxiter = 500)), error = function(e) NULL)
    if (!is.null(g)) {
      rss_sep <- sum(vapply(fits, stats::deviance, 0)); df_sep <- sum(vapply(fits, stats::df.residual, 0))
      rss_sh <- stats::deviance(g); df_sh <- stats::df.residual(g)
      Fv <- ((rss_sh - rss_sep) / (df_sh - df_sep)) / (rss_sep / df_sep)
      p <- stats::pf(Fv, df_sh - df_sep, df_sep, lower.tail = FALSE)
      cmp <- data.frame(Question = "Is LogEC50 the same for all series?", F = Fv, `DFn` = df_sh - df_sep, `DFd` = df_sep,
                        `p value` = p, Conclusion = if (p < alpha) "No: EC50s differ" else "No evidence that EC50s differ",
                        check.names = FALSE)
      s <- c(s, sprintf("Comparing curves (extra sum-of-squares F test): F(%d, %d) = %.2f, %s. %s", df_sh - df_sep, df_sep, Fv,
                        p_phrase(p), if (p < alpha) "The EC50/IC50 values differ significantly between series." else "No significant difference in EC50/IC50 between series."))
    }
  }
  s <- c(s, pr$note,
         if (conc) "X values were treated as concentrations and log10-transformed before fitting." else "X values were treated as already log-transformed.",
         if (identical(as.character(levels(l$series)), "Response")) "The Y columns were treated as replicates and fitted together." else NULL)
  rep <- sprintf("Concentration-response data were fitted with a four-parameter logistic (variable slope) model%s. %s.",
                 if (!is.na(fb) || !is.na(ft)) sprintf(" with %s", paste(c(if (!is.na(fb)) paste("Bottom fixed at", fb), if (!is.na(ft)) paste("Top fixed at", ft)), collapse = " and ")) else "",
                 paste(reps, collapse = "; "))
  new_result("dose_response", main = main, p = p, summary = s, report = rep,
             extra = list(fits = fits, scale = pr$scale, tables = Filter(Negate(is.null), list(`All parameters` = params, `Compare curves` = cmp))))
}

# Plot -----------------------------------------------------------------------------

plot_dose <- function(tbl, spec, result) {
  res <- if (!is.null(result) && identical(result$test, "dose_response")) result
         else tryCatch(run_dose(tbl, list(), 0.05), error = function(e) NULL)
  pr <- dose_prep(tbl, res$extra$scale %||% "auto")
  l <- pr$data; conc <- pr$scale == "conc"
  lv <- levels(l$series)
  cols <- group_cols(spec, lv)
  tx <- function(v) if (conc) 10^v else v
  sm <- do.call(rbind, lapply(split(l, list(l$series, l$lx), drop = TRUE), function(d) {
    b <- err_bounds(d$y, spec$center, spec$error)
    data.frame(series = d$series[1], lx = d$lx[1], center = b[["center"]], lo = b[["lo"]], hi = b[["hi"]], n = nrow(d))
  }))
  p <- ggplot2::ggplot(sm, ggplot2::aes(tx(lx), center, colour = series))
  if (spec$show_points && any(sm$n > 1))
    p <- p + ggplot2::geom_point(data = l, ggplot2::aes(tx(lx), y, colour = series), alpha = 0.35, size = spec$point_size * 0.7, shape = 16)
  if (spec$error != "none" && any(sm$n > 1))
    p <- p + ggplot2::geom_errorbar(ggplot2::aes(ymin = lo, ymax = hi), width = if (conc) 0.06 else 0.06 * diff(range(l$lx)),
                                    linewidth = spec$line_width)
  p <- p + ggplot2::geom_point(size = spec$point_size * 1.2, shape = spec$point_shape)
  if (!is.null(res)) {
    for (sr in names(res$extra$fits)) {
      f <- res$extra$fits[[sr]]
      xr <- range(l$lx[l$series == sr]); gx <- seq(xr[1] - 0.2, xr[2] + 0.2, length.out = 200)
      cd <- data.frame(lx = gx, y = stats::predict(f, newdata = data.frame(x = gx, lx = gx)), series = factor(sr, levels = lv))
      p <- p + ggplot2::geom_line(data = cd, ggplot2::aes(tx(lx), y, colour = series), linewidth = spec$line_width * 1.3)
      if (isTRUE(spec$dose_ec50)) {
        co <- stats::coef(f); le <- co[["logec50"]]
        ye <- stats::predict(f, newdata = data.frame(x = le, lx = le))
        p <- p + ggplot2::annotate("segment", x = tx(le), xend = tx(le), y = -Inf, yend = ye, linetype = 2,
                                   colour = cols[[sr]], linewidth = spec$line_width * 0.7)
      }
    }
  }
  p <- p + ggplot2::scale_colour_manual(values = cols) +
    ggplot2::labs(x = spec$x_title %||% if (conc) names(tbl$data)[1] else paste0("log ", names(tbl$data)[1]),
                  y = spec$y_title %||% "Response", colour = NULL,
                  caption = if (spec$error != "none" && any(sm$n > 1)) ERROR_LABELS[[spec$error]] else NULL)
  if (length(lv) == 1) p <- p + ggplot2::guides(colour = "none")
  xlim <- c(spec$x_min %||% NA_real_, spec$x_max %||% NA_real_)
  if (all(is.na(xlim))) xlim <- NULL
  if (conc) {
    p <- p + ggplot2::scale_x_log10(limits = xlim, oob = scales::oob_keep,
                                    labels = function(b) format(b, scientific = FALSE, drop0trailing = TRUE, trim = TRUE)) +
      ggplot2::annotation_logticks(sides = "b", outside = FALSE, linewidth = spec$line_width * 0.5)
  } else {
    p <- x_scale(p, spec)
  }
  y_scale(p, spec)
}
