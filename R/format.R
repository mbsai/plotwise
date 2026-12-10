# Formatting helpers --------------------------------------------------------------
# Number formats follow published reporting guidance (see the Learn page and
# R/references.R): APA 7th ed., NEJM statistical guidelines, Cole (2015).
#
# Settings live in R options so every helper picks them up:
#   plotwise.p_style : "graphpad" (0.0123, <0.0001) | "apa" (.012, < .001) | "nejm" (0.01 / 0.004, <0.001)
#   plotwise.digits  : "data" (raw-data decimals + 1) | "auto" (about 4 significant digits) | "0".."4" fixed decimals
#   plotwise.data_dec: decimals found in the raw data (set by run_analysis)

P_STYLES <- c("Four decimals: P = 0.0321, P < 0.0001 (default)" = "graphpad",
              "APA 7th ed.: 3 decimals, no leading zero, < .001" = "apa",
              "NEJM / medical journals: 2 decimals (3 if < 0.01), <0.001" = "nejm")
DIGIT_MODES <- c("One more decimal than my raw data (recommended)" = "data",
                 "Automatic (about 4 significant digits)" = "auto",
                 "0 decimals" = "0", "1 decimal" = "1", "2 decimals" = "2", "3 decimals" = "3", "4 decimals" = "4")

p_style <- function() getOption("plotwise.p_style", "graphpad")
digit_mode <- function() getOption("plotwise.digits", "data")

# Round p to d decimals, adding decimals if rounding would push p < 0.05 up to 0.05
round_p <- function(x, d) {
  s <- formatC(x, format = "f", digits = d)
  while (x < 0.05 && as.numeric(s) >= 0.05 && d < 6) { d <- d + 1; s <- formatC(x, format = "f", digits = d) }
  s
}

fmt_p <- function(p, style = p_style()) {
  vapply(p, function(x) {
    if (is.na(x)) return("n/a")
    switch(style,
      apa = if (x < 0.001) "<.001" else sub("^0", "", round_p(x, 3)),
      nejm = if (x < 0.001) "<0.001" else round_p(x, if (x < 0.01) 3 else 2),
      if (x < 0.0001) "<0.0001" else round_p(x, 4))
  }, character(1))
}

# "= 0.012" or "< 0.0001" (style-aware), for use after "p"
p_eq <- function(p) {
  f <- fmt_p(p)
  ifelse(startsWith(f, "<"), paste("<", sub("^<", "", f)), paste("=", f))
}

p_phrase <- function(p) {
  vapply(p, function(x) if (is.na(x)) "p could not be computed" else paste(if (p_style() == "nejm") "P" else "p", p_eq(x)),
         character(1))
}

p_stars <- function(p) {
  ifelse(is.na(p), "", ifelse(p < 0.0001, "****", ifelse(p < 0.001, "***",
         ifelse(p < 0.01, "**", ifelse(p < 0.05, "*", "ns")))))
}

# Number of decimals actually typed in the raw data (capped at 4)
data_decimals <- function(tbl) {
  if (!is.null(tbl$data_dec)) return(tbl$data_dec)      # e.g. unit means: keep the raw data's precision
  v <- unlist(lapply(tbl$data, function(col) suppressWarnings(as.numeric(col))), use.names = FALSE)
  v <- v[is.finite(v)]
  if (!length(v)) return(1L)
  dec <- vapply(v, function(x) {
    s <- format(x, scientific = FALSE, digits = 12, drop0trailing = TRUE)
    if (grepl(".", s, fixed = TRUE)) nchar(sub("^[^.]*\\.", "", s)) else 0L
  }, integer(1))
  as.integer(min(4, max(dec)))
}

# Format estimates (means, SDs, differences, CIs...) according to the chosen mode
fmt_num <- function(x, digits = 3, mode = digit_mode()) {
  fixed <- if (mode == "data") min(4L, getOption("plotwise.data_dec", 1L) + 1L)
           else if (mode %in% as.character(0:4)) as.integer(mode) else NA
  vapply(x, function(v) {
    if (is.na(v)) return("")
    if (!is.na(fixed)) {
      a <- abs(v)
      # keep tiny values readable instead of showing 0.00
      if (a > 0 && a < 10^(-fixed)) return(formatC(v, format = "g", digits = 2))
      return(formatC(v, format = "f", digits = fixed, big.mark = ""))
    }
    if (v == 0) return("0")
    a <- abs(v)
    if (a >= 1000 || a < 0.001) return(formatC(v, format = "g", digits = digits + 1))
    d <- min(4, max(0, digits - floor(log10(a))))
    format(round(v, d), nsmall = 0, drop0trailing = TRUE, scientific = FALSE, trim = TRUE)
  }, character(1))
}

# Test statistics, correlations and effect sizes: 2 decimals (APA 7th ed.)
fmt_stat <- function(x) ifelse(is.na(x), "", formatC(x, format = "f", digits = 2))

P_COL <- "^p[ _(]|^p$| p \\(|p value| p$|mid-p|Asymptotic p|Exact binomial p|Proportional bias p|p \\(unadjusted\\)"
STAT_COL <- paste0("^(t|F|z|Z|U|V|H|Chi-square|Asymptotic \u03c7\u00b2|R squared|Pseudo R squared|r|rho|tau|Cohen's d|Cohen's dz|Cohen's w|Hedges|Effect size r|",
                   "Partial \u03b7\u00b2|Generalised \u03b7\u00b2|\u03b7\u00b2\\[H\\]|Kendall's W|Cram\u00e9r's V|ICC|Cronbach's \u03b1|Cohen's \u03ba|Standardised \u03b1|Mean inter-item r|Youden's J|",
                   "AUC|AUC 1|AUC 2|AUC difference \\(2 \u2212 1\\)|z \\(DeLong\\)|SE|Hazard ratio|Incidence rate ratio|Matched odds ratio|Proportional odds ratio|",
                   "RMST ratio|Mean \u03c1|Overall \u03c7\u00b2|Hill slope|Eigenvalue|Odds ratio|Odds ratio \\(matched\\)|Diagnostic odds ratio|",
                   "Likelihood ratio \\(\\+\\)|Corrected item-total r|Alpha if dropped|log OR|log HR|log IRR|Standardised residual)$")

COUNT_COL <- "^(n|Events|Censored|df|DFn|DFd|Pairs|Raters|Items|Score|Observed|Total|n \\(complete\\)|Events \\(in data\\))$|\\(n\\)$"

# Round numeric columns of a data frame for display
display_df <- function(df, digits = 3) {
  if (is.null(df)) return(NULL)
  for (nm in names(df)) {
    v <- df[[nm]]
    if (!is.numeric(v)) next
    df[[nm]] <- if (grepl(P_COL, nm)) fmt_p(v)
      else if (grepl("^(df|DF)(\\b|[ _])", nm)) ifelse(is.na(v), "", ifelse(abs(v - round(v)) < 1e-9, format(round(v), trim = TRUE), sprintf("%.2f", v)))   # whole df stay whole; Welch df 2 decimals
      else if (grepl(COUNT_COL, nm) && all(is.na(v) | v == round(v))) ifelse(is.na(v), "", format(v, trim = TRUE, scientific = FALSE))
      else if (grepl(STAT_COL, nm) && digit_mode() != "auto") fmt_stat(v)
      else fmt_num(v, digits)
  }
  df
}

# Build 2–3 summary tiles for the top of the Results panel
result_headline <- function(r, tbl = NULL) {
  if (is.null(r)) return(list())
  p_ok <- !is.null(r$p) && length(r$p) >= 1 && !is.na(r$p[1])
  tile1 <- if (p_ok) {
    sig <- isTRUE(r$significant)
    list(label = "Primary result",
         value = p_phrase(r$p[1]),
         detail = sprintf("%s at \u03B1 = %s", if (sig) "Significant" else "Not significant", r$alpha %||% 0.05),
         tone = if (sig) "ok" else "neutral")
  } else {
    val <- switch(r$test %||% "",
      bland_altman = "Method agreement",
      cronbach_alpha = "Internal consistency",
      pca = "Dimension reduction",
      reverse_km = "Follow-up summary",
      diag_2x2 = "Diagnostic accuracy",
      boot_diff = , boot_cor = "Bootstrap estimation",
      "Descriptive summary")
    list(label = "Analysis type", value = val, detail = "Estimate & interval shown below", tone = "info")
  }

  tile2 <- NULL
  if (!is.null(r$effect) && !is.null(r$effect$value) && length(r$effect$value) >= 1 && is.finite(r$effect$value[1])) {
    ev <- r$effect$value[1]
    enm <- r$effect$name %||% "Effect size"
    sfx <- switch(r$test %||% "", icc = "reliability", cohens_kappa = "agreement", cronbach_alpha = "internal consistency", "effect")
    esz <- r$effect$size %||% ""
    tile2 <- list(
      label = enm,
      value = if (grepl(STAT_COL, enm) && digit_mode() != "auto") fmt_stat(ev) else fmt_num(ev),
      detail = if (nzchar(esz)) paste(tools::toTitleCase(esz), sfx) else "Effect size",
      tone = "info")
  } else if (is.data.frame(r$main) && nrow(r$main) >= 1) {
    cand <- c("Bias", "Difference", "RMST difference", "RMST diff", "Slope", "LogEC50",
              "Hazard ratio", "Odds ratio", "Incidence rate ratio", "Median", "AUC", "r", "rho", "tau")
    hit <- cand[cand %in% names(r$main)]
    for (cn in hit) {
      v <- r$main[[cn]][1]
      if (is.numeric(v) && is.finite(v)) {
        tile2 <- list(
          label = cn,
          value = if (grepl(STAT_COL, cn) && digit_mode() != "auto") fmt_stat(v) else fmt_num(v),
          detail = "Primary estimate",
          tone = "info")
        break
      }
    }
  }

  sample_txt <- if (!is.null(r$unit_info) && !is.null(r$unit_info$n_units) && is.finite(r$unit_info$n_units)) {
    nu <- r$unit_info$n_units
    uname <- r$unit_info$design$unit_name %||% r$unit_info$unit_name %||% "unit"
    pl <- if (exists("plural_word", mode = "function")) plural_word(nu, uname) else paste0(uname, if (nu == 1) "" else "s")
    sprintf("%s %s", format(nu, big.mark = ","), pl)
  } else if (!is.null(r$descriptives) && is.data.frame(r$descriptives) && "n" %in% names(r$descriptives) && is.numeric(r$descriptives$n)) {
    ng <- nrow(r$descriptives)
    sprintf("n = %s (%d %s)", format(sum(r$descriptives$n, na.rm = TRUE), big.mark = ","), ng, if (ng == 1) "group" else "groups")
  } else if (!is.null(tbl) && !is.null(tbl$data)) {
    sprintf("%s rows", format(nrow(tbl$data), big.mark = ","))
  } else {
    "Data analysed"
  }

  chk_detail <- "No formal checks needed"
  chk_tone <- "neutral"
  if (!is.null(r$checks) && is.data.frame(r$checks) && nrow(r$checks) > 0) {
    n_bad <- sum(r$checks$status == "bad", na.rm = TRUE)
    n_warn <- sum(r$checks$status == "warn", na.rm = TRUE)
    if (n_bad > 0) {
      chk_detail <- sprintf("%d assumption%s flagged", n_bad, if (n_bad == 1) "" else "s")
      chk_tone <- "bad"
    } else if (n_warn > 0) {
      chk_detail <- sprintf("%d check%s to review", n_warn, if (n_warn == 1) "" else "s")
      chk_tone <- "warn"
    } else {
      chk_detail <- "All checks passed"
      chk_tone <- "ok"
    }
  }
  tile3 <- list(label = "Sample & checks", value = sample_txt, detail = chk_detail, tone = chk_tone)

  Filter(Negate(is.null), list(tile1, tile2, tile3))
}

# JavaScript code for an htmlwidget option (the same marker as htmlwidgets::JS, without the dependency)
pw_js <- function(...) structure(paste(..., collapse = "\n"), class = unique(c("JS_EVAL", oldClass(paste(...)))))
# Escape text for HTML (&, <, >, quotes), as htmltools::htmlEscape
pw_html_escape <- function(x) { x <- gsub("&", "&amp;", x, fixed = TRUE); x <- gsub("<", "&lt;", x, fixed = TRUE); x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub("\"", "&quot;", x, fixed = TRUE); gsub("'", "&#39;", x, fixed = TRUE) }
