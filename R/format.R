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

#' Round p to d decimals, adding decimals if rounding would push p < 0.05 up to 0.05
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

#' "= 0.012" or "< 0.0001" (style-aware), for use after "p"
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

#' Number of decimals actually typed in the raw data (capped at 4)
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

#' Format estimates (means, SDs, differences, CIs...) according to the chosen mode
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

#' Test statistics, correlations and effect sizes: 2 decimals (APA 7th ed.)
fmt_stat <- function(x) ifelse(is.na(x), "", formatC(x, format = "f", digits = 2))

P_COL <- "^p[ _(]|^p$| p \\(|p value| p$"
STAT_COL <- paste0("^(t|F|z|U|V|H|Chi-square|R squared|r|rho|Cohen's d|Cohen's dz|Hedges|Effect size r|",
                   "Partial η²|Generalised η²|η²\\[H\\]|Kendall's W|Cramér's V|",
                   "AUC|SE|Hazard ratio|Hill slope|Eigenvalue|Odds ratio|Likelihood ratio \\(\\+\\))$")

COUNT_COL <- "^(n|Events|Censored|df|DFn|DFd|Pairs|Events \\(in data\\))$|\\(n\\)$"

#' Round numeric columns of a data frame for display
display_df <- function(df, digits = 3) {
  if (is.null(df)) return(NULL)
  for (nm in names(df)) {
    v <- df[[nm]]
    if (!is.numeric(v)) next
    df[[nm]] <- if (grepl(P_COL, nm)) fmt_p(v)
      else if (grepl(COUNT_COL, nm) && all(is.na(v) | v == round(v))) ifelse(is.na(v), "", format(v, trim = TRUE, scientific = FALSE))
      else if (grepl(STAT_COL, nm) && digit_mode() != "auto") fmt_stat(v)
      else fmt_num(v, digits)
  }
  df
}
