# Propensity score matching ----------------------------------------------------------------
# For observational data, where the "treated" and "untreated" groups were not randomised and
# differ in their baseline characteristics. The propensity score (probability of treatment
# given the measured covariates; Rosenbaum & Rubin 1983) is estimated by logistic regression,
# and each treated subject is matched to the untreated subject(s) with the closest score
# (greedy nearest-neighbour on the logit of the score, caliper 0.2 SD; Austin 2011).
# Balance is judged by standardised mean differences, not p values (Austin 2009). The effect
# estimated is the average treatment effect in the treated (ATT), with standard errors that
# account for the matched sets (Abadie & Spiess 2022). Matching follows the same rules as
# MatchIt's method = "nearest" (Ho et al. 2011), which the tests check against when installed.
#
# PSM only removes imbalance in the covariates you give it. It cannot fix unmeasured
# confounding, and covariates must be measured before treatment.

PSM_DEFAULTS <- list(treat = NULL, treated = NULL, covs = NULL, outcome = NULL, method = "nearest", distance = "ps", exact = NULL,
                     ratio = 1, caliper = 0.2, replace = FALSE, order = "largest", seed = 42, alpha = 0.05)

#' Does this column look like a category (text, factor, logical, or numbers with <= 2 values)?
psm_is_cat <- function(v) !is.numeric(v) || length(unique(stats::na.omit(v))) <= 2

psm_prepare <- function(d, o) {
  notes <- character()
  if (is.null(o$treat) || !(o$treat %in% names(d))) stop("Choose the treatment (exposure) column.", call. = FALSE)
  covs <- setdiff(intersect(o$covs %||% character(), names(d)), c(o$treat, o$outcome))
  if (!length(covs)) stop("Choose at least one covariate (a characteristic measured before treatment).", call. = FALSE)
  tr <- trimws(as.character(d[[o$treat]])); lv <- sort(unique(tr[!is.na(tr) & tr != ""]))
  if (length(lv) != 2) stop(sprintf("The treatment column must have exactly two values (it has %d: %s).", length(lv), paste(utils::head(lv, 5), collapse = ", ")), call. = FALSE)
  treated <- if (!is.null(o$treated) && o$treated %in% lv) o$treated else psm_guess_treated(lv)
  cols <- unique(c(o$treat, covs, if (!is.null(o$outcome) && nzchar(o$outcome) && o$outcome %in% names(d)) o$outcome))
  x <- d[cols]
  for (cv in covs) if (is.character(x[[cv]]) && all(is.na(x[[cv]]) | trimws(x[[cv]]) == "" | !is.na(suppressWarnings(as.numeric(x[[cv]])))))
    x[[cv]] <- suppressWarnings(as.numeric(x[[cv]]))
  blank <- vapply(x, function(v) is.na(v) | (is.character(v) & trimws(v) == ""), logical(nrow(x)))
  ok <- rowSums(matrix(blank, nrow = nrow(x))) == 0
  if (any(!ok)) notes <- c(notes, sprintf("%d row(s) with missing values were left out (complete cases: %d).", sum(!ok), sum(ok)))
  x <- x[ok, , drop = FALSE]; idx <- which(ok)
  for (cv in covs) if (!is.numeric(x[[cv]])) x[[cv]] <- factor(trimws(as.character(x[[cv]])))
  t01 <- as.integer(trimws(as.character(x[[o$treat]])) == treated)
  if (sum(t01) < 2 || sum(1 - t01) < 2) stop("Each treatment group needs at least two complete rows.", call. = FALSE)
  list(x = x, rows = idx, t = t01, treated = treated, control = setdiff(lv, treated), covs = covs,
       outcome = if (!is.null(o$outcome) && o$outcome %in% names(x)) o$outcome else NULL, notes = notes)
}

psm_guess_treated <- function(lv) {
  hit <- lv[grepl("^(1|yes|y|true|treated|treatment|exposed|case|smoker|drug|intervention)$", tolower(lv))]
  if (length(hit)) hit[1] else lv[2]
}

#' Expanded covariate matrix for balance: numeric as is, categories as one 0/1 column per level
psm_balance_matrix <- function(x, covs) {
  out <- list()
  for (cv in covs) {
    v <- x[[cv]]
    if (is.factor(v)) {
      lv <- levels(v); if (length(lv) == 2) lv <- psm_guess_treated(lv)      # yes/no: one row is enough
      for (l in lv) out[[sprintf("%s: %s", cv, l)]] <- as.numeric(v == l) }
    else out[[cv]] <- as.numeric(v)
  }
  as.data.frame(out, check.names = FALSE)
}

wmean <- function(x, w) sum(w * x) / sum(w)
wvar <- function(x, w) { m <- wmean(x, w); sw <- sum(w); sum(w * (x - m)^2) / (sw - sum(w^2) / sw) }

#' Standardised mean differences (fixed denominator: pooled SD before matching) and variance
#' ratios, before and after matching.
psm_balance <- function(B, t, w) {
  rows <- lapply(names(B), function(nm) {
    x <- B[[nm]]; bin <- all(x %in% c(0, 1))
    s <- sqrt((stats::var(x[t == 1]) + stats::var(x[t == 0])) / 2)
    smd <- function(wt) { m1 <- wmean(x[t == 1], wt[t == 1]); m0 <- wmean(x[t == 0], wt[t == 0])
      if (!is.finite(s) || s == 0) { if (abs(m1 - m0) < 1e-12) 0 else NA_real_ } else (m1 - m0) / s }
    vr <- function(wt) if (bin) NA_real_ else wvar(x[t == 1], wt[t == 1]) / wvar(x[t == 0], wt[t == 0])
    one <- rep(1, length(x)); keep <- w > 0
    data.frame(Covariate = nm, Type = if (bin) "Binary" else "Continuous",
               `Treated mean (before)` = mean(x[t == 1]), `Control mean (before)` = mean(x[t == 0]),
               `SMD before` = smd(one), `Treated mean (after)` = wmean(x[t == 1 & keep], w[t == 1 & keep]),
               `Control mean (after)` = wmean(x[t == 0 & keep], w[t == 0 & keep]), `SMD after` = smd(w),
               `Variance ratio before` = vr(one), `Variance ratio after` = if (bin) NA_real_ else wvar(x[t == 1 & keep], w[t == 1 & keep]) / wvar(x[t == 0 & keep], w[t == 0 & keep]),
               check.names = FALSE)
  })
  do.call(rbind, rows)
}

#' Distance matrix (treated rows x control columns). Propensity score: |difference in the
#' logit of the score|. Mahalanobis: on the covariates, scaled by the pooled within-group
#' covariance. A caliper (on the logit of the score) and exact matching variables make
#' forbidden pairs infinite.
psm_distance <- function(lp, t, X = NULL, distance = "ps", caliper = NULL, exact = NULL) {
  ti <- which(t == 1); ci <- which(t == 0)
  D <- if (distance == "mahalanobis") {
    X <- as.matrix(X)
    S <- ((sum(t == 1) - 1) * stats::cov(X[ti, , drop = FALSE]) + (sum(t == 0) - 1) * stats::cov(X[ci, , drop = FALSE])) / (length(t) - 2)
    keep <- diag(S) > 0; X <- X[, keep, drop = FALSE]; S <- S[keep, keep, drop = FALSE]
    Si <- tryCatch(solve(S), error = function(e) MASS::ginv(S))
    t(vapply(ti, function(i) { dx <- sweep(X[ci, , drop = FALSE], 2, X[i, ]); sqrt(pmax(rowSums((dx %*% Si) * dx), 0)) }, numeric(length(ci))))
  } else abs(outer(lp[ti], lp[ci], "-"))
  D <- matrix(D, length(ti), length(ci))
  if (!is.null(caliper)) D[abs(outer(lp[ti], lp[ci], "-")) > caliper] <- Inf
  if (!is.null(exact)) D[outer(exact[ti], exact[ci], "!=")] <- Inf
  dimnames(D) <- list(ti, ci)
  D
}

#' Hungarian algorithm (minimum-cost assignment, rows <= columns). Returns, for each row, the
#' column assigned to it. Vectorised over columns (O(n^2 m)); fine for a few thousand subjects.
lsap_min <- function(a) {
  n <- nrow(a); m <- ncol(a)
  u <- numeric(n + 1); v <- numeric(m + 1); p <- integer(m + 1); way <- integer(m + 1)   # position 1 = column/row 0
  for (i in seq_len(n)) {
    p[1] <- i; j0 <- 1L; minv <- rep(Inf, m + 1); used <- rep(FALSE, m + 1)
    repeat {
      used[j0] <- TRUE; i0 <- p[j0]
      js <- which(!used); js <- js[js > 1]
      cur <- a[i0, js - 1] - u[i0 + 1] - v[js]
      upd <- cur < minv[js]; minv[js[upd]] <- cur[upd]; way[js[upd]] <- j0
      k <- which.min(minv[js]); delta <- minv[js][k]; j1 <- js[k]
      uj <- which(used); u[p[uj] + 1] <- u[p[uj] + 1] + delta; v[uj] <- v[uj] - delta
      nu <- which(!used); minv[nu] <- minv[nu] - delta
      j0 <- j1
      if (p[j0] == 0) break
    }
    repeat { j1 <- way[j0]; p[j0] <- p[j1]; j0 <- j1; if (j0 == 1) break }
  }
  ans <- integer(n); ans[p[-1][p[-1] > 0]] <- which(p[-1] > 0)
  ans
}

#' Optimal matching: each treated subject gets `ratio` controls (fewer if not enough),
#' minimising the total distance over all pairs (as optmatch::pairmatch, used by MatchIt's
#' method = "optimal"). Forbidden (infinite) pairs are never used.
psm_optimal_mm <- function(D, ratio = 1) {
  nt <- nrow(D); nc <- ncol(D)
  fin <- D[is.finite(D)]; big <- if (length(fin)) (max(fin) + 1) * (nt * ratio + nc + 1) else 1
  A <- D[rep(seq_len(nt), times = ratio), , drop = FALSE]; A[!is.finite(A)] <- big
  rows <- nrow(A)
  if (rows > nc) A <- cbind(A, matrix(big, rows, rows - nc))            # dummy controls = unmatched slots
  as_ <- lsap_min(A)
  mm <- matrix(NA_integer_, nt, ratio, dimnames = list(rownames(D), NULL))
  for (r in seq_len(rows)) { j <- as_[r]; tr <- (r - 1) %% nt + 1; slot <- (r - 1) %/% nt + 1
    if (j <= nc && A[r, j] < big) mm[tr, slot] <- as.integer(colnames(D)[j]) }
  # keep each row's matches in the first columns
  t(apply(mm, 1, function(x) c(sort(x[!is.na(x)]), rep(NA_integer_, sum(is.na(x)))))) |> matrix(nrow = nt, dimnames = list(rownames(D), NULL))
}

#' Greedy nearest-neighbour matching (MatchIt's method = "nearest"): matching in rounds
#' (every treated unit's 1st control, then the 2nd, ...), treated units in the chosen order of
#' the propensity score, closest available control each time.
psm_greedy_mm <- function(D, ps_order, ratio = 1, replace = FALSE) {
  nt <- nrow(D); ci <- as.integer(colnames(D)); rn <- rownames(D)
  avail <- rep(TRUE, ncol(D)); mm <- matrix(NA_integer_, nt, ratio, dimnames = list(rn, NULL)); active <- rep(TRUE, nt)
  for (r in seq_len(ratio)) for (k in ps_order) {
    if (!active[k]) next
    dd <- D[k, ]; if (!replace) dd[!avail] <- Inf
    dd[ci %in% mm[k, ]] <- Inf
    j <- which.min(dd)
    if (!length(j) || !is.finite(dd[j])) { if (r == 1) active[k] <- FALSE; next }
    mm[k, r] <- ci[j]; if (!replace) avail[j] <- FALSE
  }
  mm
}

#' Weights (ATT) and matched-set ids from a match matrix (treated rows named by their index)
psm_weights <- function(mm, t, replace = FALSE) {
  ti <- as.integer(rownames(mm))
  w <- numeric(length(t)); sub <- rep(NA_integer_, length(t))
  for (k in seq_along(ti)) { m <- stats::na.omit(mm[k, ]); if (!length(m)) next
    w[ti[k]] <- 1; sub[ti[k]] <- k
    for (cc in m) { w[cc] <- w[cc] + 1 / length(m); if (!replace) sub[cc] <- k } }
  cw <- w[t == 0]; if (sum(cw > 0)) w[t == 0] <- cw * sum(cw > 0) / sum(cw)
  list(match_matrix = mm, weights = w, subclass = sub)
}

psm_order <- function(score, order = "largest", seed = 42) {
  n <- length(score)
  switch(order, largest = order(-score), smallest = order(score),
         random = { old <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()) else NULL
                    on.exit(if (!is.null(old)) assign(".Random.seed", old, envir = globalenv()))
                    set.seed(seed); sample.int(n) },
         seq_len(n))
}

#' Nearest-neighbour matching on a single score (kept for simple use and tests)
psm_nearest <- function(dist, t, ratio = 1, caliper = NULL, replace = FALSE, order = "largest", seed = 42) {
  D <- psm_distance(dist, t, caliper = caliper)
  psm_weights(psm_greedy_mm(D, psm_order(dist[t == 1], order, seed), ratio, replace), t, replace)
}

#' Weighted least squares of y on treatment with cluster-robust (matched set) or
#' heteroscedasticity-robust (matching with replacement) standard errors.
psm_effect <- function(y, t, w, cluster = NULL, conf = 0.95) {
  keep <- w > 0; y <- y[keep]; t <- t[keep]; w <- w[keep]; cl <- if (is.null(cluster)) seq_along(y) else cluster[keep]
  X <- cbind(1, t); XtW <- t(X * w)
  bread <- solve(XtW %*% X); b <- bread %*% (XtW %*% y); e <- as.vector(y - X %*% b)
  U <- rowsum(X * (w * e), cl); G <- nrow(U); n <- length(y)
  V <- bread %*% crossprod(U) %*% bread * (G / (G - 1)) * ((n - 1) / (n - 2))
  se <- sqrt(V[2, 2]); df <- G - 1; tq <- stats::qt(1 - (1 - conf) / 2, df)
  est <- b[2]
  list(estimate = est, se = se, lo = est - tq * se, hi = est + tq * se, t = est / se, df = df,
       p = 2 * stats::pt(-abs(est / se), df), n_clusters = G,
       mean_t = wmean(y[t == 1], w[t == 1]), mean_c = wmean(y[t == 0], w[t == 0]))
}

run_psm <- function(d, opts = list()) {
  o <- utils::modifyList(PSM_DEFAULTS, opts[!vapply(opts, is.null, TRUE)])
  pr <- psm_prepare(d, o)
  notes <- data.frame(level = character(), text = character(), stringsAsFactors = FALSE)
  add <- function(level, text) notes <<- rbind(notes, data.frame(level = level, text = text, stringsAsFactors = FALSE))
  for (n in pr$notes) add("info", n)
  x <- pr$x; t <- pr$t
  fml <- stats::reformulate(sprintf("`%s`", pr$covs), response = ".t")
  md <- x; md$.t <- t
  sep <- FALSE
  fit <- withCallingHandlers(stats::glm(fml, data = md, family = stats::binomial()),
    warning = function(w) { if (grepl("fitted probabilities|converge", conditionMessage(w))) { sep <<- TRUE; invokeRestart("muffleWarning") } })
  ps <- unname(stats::fitted(fit)); lp <- unname(stats::predict(fit, type = "link"))
  if (sep) add("warning", "The propensity model separates the groups almost perfectly (some scores are 0 or 1). Treated and untreated subjects hardly overlap on these covariates, so matching will drop many subjects or fail; reconsider the covariates or the comparison.")
  if (any(is.na(stats::coef(fit)))) add("warning", "Some covariates are redundant (perfectly predicted by others) and were ignored in the propensity model.")
  cal <- if (is.null(o$caliper) || !is.finite(o$caliper) || o$caliper <= 0) NULL else o$caliper * stats::sd(lp)
  if (o$method == "optimal") {
    if (!is.null(cal)) { add("info", "Optimal matching uses every treated subject (as MatchIt and optmatch do), so no caliper was applied. Check balance and overlap; use nearest-neighbour matching with a caliper if some treated subjects have no comparable controls."); cal <- NULL }
    if (isTRUE(o$replace)) { add("info", "Optimal matching is without replacement; with replacement, optimal and nearest-neighbour matching are the same, so nearest-neighbour was used."); o$method <- "nearest" }
  }
  ex <- intersect(o$exact %||% character(), pr$covs)
  exact <- if (length(ex)) do.call(paste, c(lapply(ex, function(v) as.character(x[[v]])), sep = "\r")) else NULL
  Xm <- if (o$distance == "mahalanobis") stats::model.matrix(stats::reformulate(sprintf("`%s`", pr$covs)), x)[, -1, drop = FALSE] else NULL
  D <- psm_distance(lp, t, Xm, o$distance, cal, exact)
  if (o$method == "optimal") {
    if (sum(t == 0) < sum(t) * o$ratio) add("warning", sprintf("Only %d controls for %d treated subjects at 1:%d: some treated subjects receive fewer controls.", sum(t == 0), sum(t), o$ratio))
    mm <- psm_optimal_mm(D, o$ratio)
  } else mm <- psm_greedy_mm(D, psm_order(lp[t == 1], o$order, o$seed), o$ratio, isTRUE(o$replace))
  m <- psm_weights(mm, t, isTRUE(o$replace))
  if (length(ex)) add("info", sprintf("Exact matching on %s: treated subjects were only matched to controls with the same %s.", paste(ex, collapse = ", "), if (length(ex) == 1) "value" else "values"))
  w <- m$weights
  n_t <- sum(t); n_tm <- sum(w > 0 & t == 1); n_cm <- sum(w > 0 & t == 0)
  if (n_tm < 2) stop("Fewer than two treated subjects could be matched. Widen the caliper or check the overlap of the propensity scores.", call. = FALSE)
  if (n_tm < n_t) add("warning", sprintf("%d of %d treated subjects had no control within the caliper and were left out. The estimate then applies to treated subjects with comparable controls, not to all treated subjects; describe who was excluded.", n_t - n_tm, n_t))
  if (sum(t == 0) < sum(t) * o$ratio && !isTRUE(o$replace)) add("info", sprintf("There are fewer controls (%d) than needed for %d:1 matching of %d treated subjects without replacement.", sum(t == 0), o$ratio, sum(t)))
  B <- psm_balance_matrix(x, pr$covs)
  bal <- psm_balance(B, t, w)
  worst <- max(abs(bal$`SMD after`), na.rm = TRUE)
  verdict <- if (worst < 0.1) "good" else if (worst < 0.25) "moderate" else "poor"
  if (verdict == "moderate") add("warning", sprintf("Some covariates remain imbalanced (largest |SMD| = %.2f; target < 0.1). Adjust for them in the outcome analysis, change the caliper or ratio, or add interactions/terms to the propensity model.", worst))
  if (verdict == "poor") add("danger", sprintf("Matching left large imbalance (largest |SMD| = %.2f). Do not estimate the treatment effect from this match; change the propensity model, caliper or matching ratio.", worst))
  vr_bad <- bal$Covariate[!is.na(bal$`Variance ratio after`) & (bal$`Variance ratio after` < 0.5 | bal$`Variance ratio after` > 2)]
  if (length(vr_bad)) add("info", sprintf("Variance ratio outside 0.5–2 after matching: %s (Rubin 2001).", paste(vr_bad, collapse = ", ")))
  if (sum(t) < 20) add("info", "Fewer than 20 treated subjects: estimates will be imprecise and balance checks noisy.")
  if (length(pr$covs) > max(1, sum(t) / 10)) add("info", sprintf("%d covariate(s) for %d treated subjects: a propensity model with many covariates per treated subject can overfit (about 10 subjects in the smaller group per covariate is a common guide).", length(pr$covs), sum(t)))

  matched <- d[pr$rows, , drop = FALSE]
  matched$`Propensity score` <- ps; matched$`Matched set` <- m$subclass; matched$`Matching weight` <- w
  eff <- NULL; eff_raw <- NULL; out_type <- NULL
  if (!is.null(pr$outcome)) {
    y <- x[[pr$outcome]]
    if (!is.numeric(y)) { yl <- sort(unique(as.character(y)))
      if (length(yl) == 2) { ev <- psm_guess_treated(yl); y <- as.numeric(as.character(y) == ev); out_type <- list(type = "binary", event = ev) }
      else stop("The outcome must be numeric, or have exactly two values (event / no event).", call. = FALSE)
    } else out_type <- list(type = if (all(y %in% c(0, 1))) "binary" else "continuous", event = "1")
    cl <- if (isTRUE(o$replace)) NULL else m$subclass
    eff <- psm_effect(y, t, w, cl, conf = 1 - o$alpha)
    eff$se_type <- if (isTRUE(o$replace)) "robust (HC1) standard errors" else "cluster-robust standard errors by matched set"
    tt <- stats::t.test(y[t == 1], y[t == 0], conf.level = 1 - o$alpha)
    eff_raw <- list(estimate = mean(y[t == 1]) - mean(y[t == 0]), lo = tt$conf.int[1], hi = tt$conf.int[2], p = tt$p.value,
                    mean_t = mean(y[t == 1]), mean_c = mean(y[t == 0]))
  }
  list(opts = o, prep = pr, model = fit, ps = ps, lp = lp, caliper_abs = cal, match = m, exact = ex, distance_matrix_dim = dim(D), weights = w, balance = bal,
       worst = worst, verdict = verdict, n = c(treated = n_t, control = sum(t == 0), treated_matched = n_tm, control_matched = n_cm),
       matched = matched, effect = eff, effect_raw = eff_raw, outcome_type = out_type, notes = notes)
}

psm_fmt <- function(x, d = 2) formatC(x, format = "f", digits = d, big.mark = ",")

psm_sentence <- function(r) {
  pr <- r$prep; n <- r$n
  s <- sprintf("%d of %d %s subjects (%s = %s) were matched to %d %s subjects%s. After matching the largest standardised mean difference was %.2f (%s balance).",
               n[["treated_matched"]], n[["treated"]], "treated", r$opts$treat, pr$treated, n[["control_matched"]], "control",
               if (r$opts$ratio > 1) sprintf(" (up to %d per treated subject)", r$opts$ratio) else "", r$worst, r$verdict)
  if (!is.null(r$effect)) {
    e <- r$effect; bin <- r$outcome_type$type == "binary"
    k <- if (bin) 100 else 1; u <- if (bin) " percentage points" else ""
    d <- if (bin) 1 else min(2, data_decimals(list(type = "column", data = data.frame(y = r$prep$x[[pr$outcome]]))) + 1)
    s <- paste(s, sprintf("In the matched sample, %s was %s in treated vs %s in control subjects: %s %s%s (95%% CI %s to %s; %s). Before matching the difference was %s%s.",
      pr$outcome, if (bin) paste0(psm_fmt(100 * e$mean_t, 1), "%") else psm_fmt(e$mean_t, d), if (bin) paste0(psm_fmt(100 * e$mean_c, 1), "%") else psm_fmt(e$mean_c, d),
      if (bin) "risk difference" else "difference", psm_fmt(k * e$estimate, d), u, psm_fmt(k * e$lo, d), psm_fmt(k * e$hi, d), paste("p", p_eq(e$p)),
      psm_fmt(k * r$effect_raw$estimate, d), u))
  }
  s
}

psm_methods_text <- function(r) {
  o <- r$opts; pr <- r$prep
  paste0(
    sprintf("To reduce confounding by baseline characteristics, we used propensity score matching (Rosenbaum & Rubin, 1983). The propensity score (probability of %s = %s) was estimated by logistic regression on %s [justify the choice of covariates: measured before treatment and related to the outcome]. ",
            o$treat, pr$treated, paste(pr$covs, collapse = ", ")),
    sprintf("Each treated subject was matched to %s untreated subject%s by %s on %s%s%s%s. ",
            if (o$ratio == 1) "one" else paste("up to", o$ratio), if (o$ratio == 1) "" else "s",
            if (o$method == "optimal") "optimal matching, which minimises the total distance within matched sets (Rosenbaum, 1989)" else
              sprintf("greedy nearest-neighbour matching %s replacement (treated subjects in %s order of the score)", if (isTRUE(o$replace)) "with" else "without",
                      c(largest = "descending", smallest = "ascending", random = "random", data = "data-file")[[o$order]]),
            if (o$distance == "mahalanobis") "the Mahalanobis distance of the covariates" else "the logit of the propensity score",
            if (!is.null(r$caliper_abs)) sprintf(", within a caliper of %s standard deviations of the logit of the propensity score (Austin, 2011)", o$caliper) else "",
            if (length(r$exact)) sprintf(", with exact matching on %s", paste(r$exact, collapse = ", ")) else "", ""),
    "Balance was assessed with standardised mean differences (|SMD| < 0.1 taken to indicate negligible imbalance) and variance ratios (Austin, 2009). ",
    if (!is.null(r$effect)) sprintf("The average treatment effect in the treated was estimated as the %s in %s between matched groups, using weighted least squares with %s (Abadie & Spiess, 2022). ",
                                    if (r$outcome_type$type == "binary") "risk difference" else "mean difference", pr$outcome, r$effect$se_type) else "",
    sprintf("Analyses were performed with Plotwise %s (R %s.%s); the matching follows MatchIt's %s method (Ho et al., 2011).", pw_version(), R.version$major, R.version$minor,
            if (o$method == "optimal") "optimal" else "nearest-neighbour"))
}

# Plots -------------------------------------------------------------------------------------
psm_spec <- function(spec) utils::modifyList(utils::modifyList(default_spec("column"), list(base_size = 12, legend_pos = "top", palette = "Colour-blind safe (Okabe-Ito)")), spec)

#' Love plot: |SMD| per covariate before and after matching, with the 0.1 threshold
psm_plot_love <- function(r, spec = list()) {
  spec <- psm_spec(spec)
  b <- r$balance
  d <- data.frame(Covariate = rep(b$Covariate, 2), SMD = abs(c(b$`SMD before`, b$`SMD after`)),
                  When = factor(rep(c("Before matching", "After matching"), each = nrow(b)), levels = c("Before matching", "After matching")))
  d$Covariate <- factor(d$Covariate, levels = b$Covariate[order(abs(b$`SMD before`))])
  cols <- palette_colors(spec$palette, 2, spec$colors)
  p <- ggplot2::ggplot(d, ggplot2::aes(x = SMD, y = Covariate, colour = When, shape = When)) +
    ggplot2::geom_vline(xintercept = 0.1, linetype = "dashed", colour = "grey40") +
    ggplot2::geom_line(ggplot2::aes(group = Covariate), colour = "grey80", linewidth = spec$line_width * 0.7) +
    ggplot2::geom_point(size = spec$point_size * 1.2) +
    ggplot2::scale_colour_manual(values = stats::setNames(cols, levels(d$When))) +
    ggplot2::scale_shape_manual(values = c(1, 16)) +
    ggplot2::labs(x = spec$x_title %||% spec$y_title %||% "Absolute standardised mean difference", y = NULL, colour = NULL, shape = NULL)
  apply_theme(p, spec)
}

#' Distribution of the propensity score by group, before and after matching (mirrored histograms)
psm_plot_ps <- function(r, spec = list(), bins = 25) {
  spec <- psm_spec(spec)
  t <- r$prep$t; lab <- ifelse(t == 1, sprintf("Treated (%s)", r$prep$treated), sprintf("Control (%s)", r$prep$control))
  d <- rbind(data.frame(ps = r$ps, g = lab, t = t, w = 1, When = "Before matching"),
             data.frame(ps = r$ps, g = lab, t = t, w = r$weights, When = "After matching"))
  d <- d[d$w > 0, ]; d$When <- factor(d$When, levels = c("Before matching", "After matching"))
  br <- seq(0, 1, length.out = bins + 1)
  h <- do.call(rbind, lapply(split(d, list(d$When, d$g), drop = TRUE), function(s) {
    cnt <- tapply(s$w, cut(s$ps, br, include.lowest = TRUE), sum); cnt[is.na(cnt)] <- 0
    data.frame(When = s$When[1], g = s$g[1], t = s$t[1], mid = (br[-1] + br[-length(br)]) / 2, n = as.numeric(cnt) * if (s$t[1] == 1) 1 else -1) }))
  cols <- palette_colors(spec$palette, 2, spec$colors)                  # [1] control, [2] treated (colour pickers)
  lv <- c(unique(h$g[h$t == 0]), unique(h$g[h$t == 1])); cols <- stats::setNames(cols, lv)
  fa <- if (identical(spec$fill_style, "pattern")) 1 else if (identical(spec$fill_style, "outline")) 0 else min(1, (spec$bar_alpha %||% 0.35) + 0.5)
  p <- ggplot2::ggplot(h, ggplot2::aes(x = mid, y = n, fill = g)) +
    ggplot2::geom_col(width = 1 / bins * 0.95, alpha = fa, colour = if (identical(spec$fill_style, "filled") && identical(spec$outline_mode %||% "group", "group")) NA else outline_arg(spec)$colour %||% ink_colours(cols)[h$g],
                      linewidth = spec$line_width * 0.4) +
    ggplot2::geom_hline(yintercept = 0, colour = "grey30") +
    ggplot2::facet_wrap(~When) +
    ggplot2::scale_fill_manual(values = fill_values(utils::modifyList(spec, list(pattern_map = stats::setNames(
                                 ifelse(!is.na(spec$patterns[1:2]) & spec$patterns[1:2] %in% PATTERNS, spec$patterns[1:2], c("empty", "diagonal")), lv))), lv, cols)) +
    ggplot2::scale_y_continuous(labels = function(v) format(abs(v), trim = TRUE)) +
    ggplot2::scale_x_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.25)) +
    ggplot2::labs(x = spec$x_title %||% "Propensity score", y = spec$y_title %||% "Number of subjects (control below)", fill = NULL)
  apply_theme(p, spec) + ggplot2::theme(strip.background = ggplot2::element_blank(), strip.text = ggplot2::element_text(face = "bold", size = spec$base_size))
}

# Example ------------------------------------------------------------------------------------
#' Real data: maternal smoking and birth weight (MASS::birthwt, Hosmer & Lemeshow).
psm_example <- function() {
  b <- MASS::birthwt
  data.frame(ID = seq_len(nrow(b)), Smoker = ifelse(b$smoke == 1, "Yes", "No"), Age = b$age, `Weight (lb)` = b$lwt,
             Race = c("White", "Black", "Other")[b$race], `Previous premature labours` = b$ptl,
             Hypertension = ifelse(b$ht == 1, "Yes", "No"), `Uterine irritability` = ifelse(b$ui == 1, "Yes", "No"),
             `Physician visits` = b$ftv, `Birth weight (g)` = b$bwt, `Low birth weight` = ifelse(b$low == 1, "Yes", "No"), check.names = FALSE)
}

PSM_EXAMPLE_INFO <- list(
  label = "Maternal smoking and birth weight (MASS::birthwt)",
  what = "189 births at Baystate Medical Center, Springfield, MA (1986). Smokers and non-smokers differ in race, age and medical history; matching on these makes the comparison fairer.",
  source = "Hosmer DW, Lemeshow S. Applied Logistic Regression. New York: Wiley; 1989. Data from the R package MASS (Venables & Ripley 2002)."
)
