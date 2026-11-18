# Batch correction -----------------------------------------------------------------------
# Samples processed on different days, plates, kits, instruments or by different people
# often differ systematically ("batch effects"; Leek et al. 2010). Two corrections are offered:
#   * Linear model: removes each batch's mean shift while keeping the group differences
#     (equivalent to limma::removeBatchEffect; Ritchie et al. 2015).
#   * Reference sample ("bridging"): the same sample (a pooled QC sample, a reference material
#     or an inter-run calibrator) is measured in every batch; each batch is shifted so that its
#     reference matches the reference's average over batches. On log values this is the
#     ratio-to-reference method of Yu et al. (2023). It does not use group labels, so it also
#     works when groups and batches are confounded, and the reference must not be a study group
#     (controls are needed for the comparison).
#   * ComBat: empirical-Bayes adjustment of batch means and variances, borrowing strength
#     across variables (Johnson, Li & Rabinovic 2007; same algorithm as sva::ComBat).
# Both are implemented here in base R, so the desktop app needs no Bioconductor packages;
# the tests check them against limma and sva when those are installed.
#
# Important (Nygaard et al. 2016): when the group labels are used to protect group
# differences during correction, a later test on the corrected data is over-confident,
# especially with unbalanced designs. For p values, include batch as a factor in the model
# (e.g. two-way ANOVA with batch as a block). Use corrected data to look at and explore
# the data (PCA, clustering, heatmaps, plots).

BATCH_DEFAULTS <- list(batch = NULL, group = NULL, vars = NULL, transform = "none", method = "combat",
                       protect = TRUE, back = TRUE, ref_col = NULL, ref_value = NULL, keep_ref = FALSE,
                       normalise = "none")

ec_aprior <- function(d) { m <- mean(d); s2 <- stats::var(d); (2 * s2 + m^2) / s2 }
ec_bprior <- function(d) { m <- mean(d); s2 <- stats::var(d); (m * s2 + m^3) / s2 }
ec_postmean <- function(g.hat, g.bar, n, d.star, t2) (t2 * n * g.hat + d.star * g.bar) / (t2 * n + d.star)
ec_postvar <- function(sum2, n, a, b) (0.5 * sum2 + b) / (n / 2 + a - 1)
ec_itsol <- function(sdat, g.hat, d.hat, g.bar, t2, a, b, conv = 1e-4) {
  n <- rowSums(!is.na(sdat)); g.old <- g.hat; d.old <- d.hat; change <- 1; count <- 0
  while (change > conv && count < 1000) {
    g.new <- ec_postmean(g.hat, g.bar, n, d.old, t2)
    sum2 <- rowSums((sdat - g.new %*% t(rep(1, ncol(sdat))))^2, na.rm = TRUE)
    d.new <- ec_postvar(sum2, n, a, b)
    change <- max(abs(g.new - g.old) / g.old, abs(d.new - d.old) / d.old)
    g.old <- g.new; d.old <- d.new; count <- count + 1
  }
  list(g = g.new, d = d.new)
}

#' ComBat (parametric, Johnson et al. 2007). dat = variables x samples; mod = covariate
#' columns to protect (no intercept). Returns the corrected matrix (variables x samples).
combat_core <- function(dat, batch, mod = NULL, mean_only = FALSE, conv = 1e-4) {
  batch <- droplevels(as.factor(batch))
  batchmod <- stats::model.matrix(~ -1 + batch)
  n.batch <- nlevels(batch)
  batches <- lapply(levels(batch), function(l) which(batch == l))
  n.batches <- lengths(batches); n.array <- sum(n.batches)
  design <- cbind(batchmod, mod)
  B.hat <- solve(crossprod(design), tcrossprod(t(design), dat))
  grand.mean <- crossprod(n.batches / n.array, B.hat[seq_len(n.batch), , drop = FALSE])
  var.pooled <- ((dat - t(design %*% B.hat))^2) %*% rep(1 / n.array, n.array)
  stand.mean <- t(grand.mean) %*% t(rep(1, n.array))
  if (!is.null(mod)) { tmp <- design; tmp[, seq_len(n.batch)] <- 0; stand.mean <- stand.mean + t(tmp %*% B.hat) }
  s.data <- (dat - stand.mean) / (sqrt(var.pooled) %*% t(rep(1, n.array)))
  batch.design <- design[, seq_len(n.batch), drop = FALSE]
  gamma.hat <- solve(crossprod(batch.design), tcrossprod(t(batch.design), s.data))
  gamma.bar <- rowMeans(gamma.hat); t2 <- apply(gamma.hat, 1, stats::var)
  gamma.star <- delta.star <- matrix(NA_real_, n.batch, nrow(dat))
  if (mean_only) {
    for (i in seq_len(n.batch)) { gamma.star[i, ] <- ec_postmean(gamma.hat[i, ], gamma.bar[i], 1, 1, t2[i]); delta.star[i, ] <- 1 }
  } else {
    delta.hat <- do.call(rbind, lapply(batches, function(i) apply(s.data[, i, drop = FALSE], 1, stats::var)))
    a.prior <- apply(delta.hat, 1, ec_aprior); b.prior <- apply(delta.hat, 1, ec_bprior)
    for (i in seq_len(n.batch)) {
      s <- ec_itsol(s.data[, batches[[i]], drop = FALSE], gamma.hat[i, ], delta.hat[i, ], gamma.bar[i], t2[i], a.prior[i], b.prior[i], conv)
      gamma.star[i, ] <- s$g; delta.star[i, ] <- s$d
    }
  }
  bayes <- s.data
  for (j in seq_len(n.batch)) {
    i <- batches[[j]]
    bayes[, i] <- (bayes[, i] - t(batch.design[i, , drop = FALSE] %*% gamma.star)) / (sqrt(delta.star[j, ]) %*% t(rep(1, n.batches[j])))
  }
  bayes * (sqrt(var.pooled) %*% t(rep(1, n.array))) + stand.mean
}

#' Remove batch means with a linear model (as limma::removeBatchEffect). dat = variables x
#' samples; design = model matrix of what to keep (default: intercept only).
lm_batch_core <- function(dat, batch, design = NULL) {
  batch <- droplevels(as.factor(batch))
  design <- design %||% matrix(1, ncol(dat), 1)
  stats::contrasts(batch) <- stats::contr.sum(levels(batch))
  Xb <- stats::model.matrix(~batch)[, -1, drop = FALSE]
  X <- cbind(design, Xb)
  beta <- qr.coef(qr(X), t(dat))
  bb <- beta[-seq_len(ncol(design)), , drop = FALSE]; bb[is.na(bb)] <- 0
  dat - t(Xb %*% bb)
}

#' Is batch confounded with group? Returns "none", "partial" (Cramer's V > 0.5) or "complete"
#' (batch and group cannot be separated: the design matrix is rank-deficient).
batch_confounding <- function(batch, group) {
  if (is.null(group)) return(list(level = "none", V = NA_real_))
  batch <- droplevels(as.factor(batch)); group <- droplevels(as.factor(group))
  X <- cbind(stats::model.matrix(~batch), stats::model.matrix(~group)[, -1, drop = FALSE])
  if (qr(X)$rank < ncol(X)) return(list(level = "complete", V = 1))
  tb <- table(batch, group)
  chi <- suppressWarnings(stats::chisq.test(tb, correct = FALSE)$statistic)
  V <- sqrt(unname(chi) / (sum(tb) * (min(dim(tb)) - 1)))
  list(level = if (is.finite(V) && V > 0.5) "partial" else "none", V = V)
}

#' Share of each variable's variation explained by batch (partial eta squared after group).
batch_share <- function(X, batch, group = NULL) {
  batch <- droplevels(as.factor(batch))
  vapply(seq_len(ncol(X)), function(j) {
    df <- data.frame(y = X[, j], b = batch)
    f <- if (is.null(group)) stats::lm(y ~ b, df) else { df$g <- droplevels(as.factor(group)); stats::lm(y ~ g + b, df) }
    a <- suppressWarnings(stats::anova(f)); ssb <- a["b", "Sum Sq"]; sse <- a["Residuals", "Sum Sq"]
    if (!is.finite(ssb) || ssb + sse <= 0) NA_real_ else ssb / (ssb + sse)
  }, 0)
}

#' Sample normalisation before batch correction (one factor per sample, applied to every
#' variable): "median" or "sum" scale each sample to the same median / total; "pqn" is
#' probabilistic quotient normalisation (Dieterle et al. 2006): the factor is the median ratio of
#' the sample to a reference profile (the median of the reference / QC samples if given, otherwise
#' of all samples). Corrects dilution and injection-volume differences, which are not batch
#' effects. Returns list(X, factor) with X / factor; factor = 1 means unchanged.
batch_normalise <- function(X, how = "none", ref_rows = NULL) {
  if (identical(how, "none") || is.null(how)) return(list(X = X, factor = rep(1, nrow(X))))
  Y <- X; Y[!is.finite(Y) | Y <= 0] <- NA
  f <- switch(how,
    median = { m <- apply(Y, 1, stats::median, na.rm = TRUE); m / stats::median(m, na.rm = TRUE) },
    sum = { cs <- intersect(which(colSums(is.na(Y)) == 0), seq_len(ncol(Y)))          # totals over variables measured in every sample
            t <- rowSums(Y[, if (length(cs)) cs else seq_len(ncol(Y)), drop = FALSE], na.rm = TRUE); t / stats::median(t, na.rm = TRUE) },
    pqn = { rr <- if (length(ref_rows) && sum(ref_rows) >= 1) ref_rows else rep(TRUE, nrow(Y))
            ref <- apply(Y[rr, , drop = FALSE], 2, stats::median, na.rm = TRUE)
            apply(sweep(Y, 2, ref, "/"), 1, stats::median, na.rm = TRUE) },
    stop("Unknown normalisation: ", how))
  f[!is.finite(f) | f <= 0] <- 1
  list(X = X / f, factor = f)
}
NORM_LABEL <- c(none = "not normalised", median = "to the median of each sample", sum = "to the total signal of each sample",
                pqn = "by probabilistic quotient normalisation (PQN; Dieterle et al. 2006)")

batch_transform <- function(X, how) switch(how, log2 = log2(X), log10 = log10(X), X)
batch_untransform <- function(X, how) switch(how, log2 = 2^X, log10 = 10^X, X)

#' Columns that look like a batch / group label (text, or few distinct values)
batch_label_cols <- function(d) names(d)[vapply(d, function(v) !is.numeric(v) || length(unique(stats::na.omit(v))) <= min(10, nrow(d) / 2), TRUE)]

run_batch <- function(d, opts = list()) {
  o <- utils::modifyList(BATCH_DEFAULTS, opts[!vapply(opts, is.null, TRUE)])
  if (identical(o$method, "reference")) return(run_batch_reference(d, o))
  notes <- data.frame(level = character(), text = character(), stringsAsFactors = FALSE)
  add <- function(level, text) notes <<- rbind(notes, data.frame(level = level, text = text, stringsAsFactors = FALSE))
  if (is.null(o$batch) || !(o$batch %in% names(d))) stop("Choose the column that holds the batch (e.g. day, plate, kit lot, operator).", call. = FALSE)
  grp_col <- if (!is.null(o$group) && nzchar(o$group) && o$group %in% names(d) && o$group != o$batch) o$group else NULL
  vars <- o$vars %||% setdiff(names(d)[vapply(d, is.numeric, TRUE)], c(o$batch, grp_col))
  vars <- setdiff(intersect(vars, names(d)), c(o$batch, grp_col))
  num <- as.data.frame(lapply(d[vars], function(v) suppressWarnings(as.numeric(v))), check.names = FALSE)
  vars <- vars[vapply(num, function(v) sum(is.finite(v)) > 0, TRUE)]
  if (length(vars) < 1) stop("Choose at least one numeric variable to correct.", call. = FALSE)
  b <- trimws(as.character(d[[o$batch]])); keep <- !is.na(b) & b != ""
  g <- if (is.null(grp_col)) NULL else trimws(as.character(d[[grp_col]]))
  if (!is.null(g)) keep <- keep & !is.na(g) & g != ""
  if (any(!keep)) add("info", sprintf("%d row(s) without a batch%s label were left out.", sum(!keep), if (is.null(g)) "" else " or group"))
  X <- as.matrix(num[keep, vars, drop = FALSE]); b <- factor(b[keep], levels = unique(b[keep])); if (!is.null(g)) g <- factor(g[keep], levels = unique(g[keep]))
  if (nlevels(b) < 2) stop("Only one batch found: there is nothing to correct.", call. = FALSE)
  so <- sample_signal_outliers(X, b, as.character(d[[1]])[keep])             # before normalisation: what it has to fix
  nz <- batch_normalise(X, o$normalise %||% "none"); X <- nz$X
  if (!identical(o$normalise %||% "none", "none"))
    add("info", sprintf("Samples were normalised first %s; factors ranged from %.2f to %.2f.", NORM_LABEL[[o$normalise]], min(nz$factor), max(nz$factor)))

  # transform
  if (o$transform != "none") {
    bad <- colSums(is.finite(X) & X <= 0) > 0
    if (any(bad)) stop(sprintf("A %s transform needs positive values, but %s contain zero or negative values. Choose 'No transform'.", o$transform, paste(vars[bad], collapse = ", ")), call. = FALSE)
  }
  Xt <- batch_transform(X, o$transform)
  complete <- colSums(!is.finite(Xt)) == 0
  if (any(!complete)) add("warning", sprintf("%s ha%s missing values and %s left uncorrected.", paste(vars[!complete], collapse = ", "),
                                            if (sum(!complete) == 1) "s" else "ve", if (sum(!complete) == 1) "was" else "were"))
  nb <- table(b)
  zero_var <- vapply(seq_len(ncol(Xt)), function(j) complete[j] && any(tapply(Xt[, j], b, function(x) length(x) > 1 && stats::var(x) == 0)), TRUE)
  conf <- batch_confounding(b, g)
  design_tab <- if (is.null(g)) as.data.frame.matrix(t(table(b, dnn = NULL))) else as.data.frame.matrix(table(b, g))
  if (is.null(g)) rownames(design_tab) <- "Samples"
  method <- o$method
  if (conf$level == "complete") {
    add("danger", "Batch and group are completely confounded: every batch contains only one group (or groups and batches line up exactly). No method can tell a batch effect from a real group difference here. Correcting would remove the biology too, so nothing was corrected. Re-run samples with every group in every batch.")
    corrected <- Xt
  } else {
    if (conf$level == "partial") add("warning", sprintf("Groups are unevenly spread over batches (Cramér's V = %.2f). Correction relies heavily on the model; test group differences with batch as a factor in the model rather than on corrected data (Nygaard et al. 2016).", conf$V))
    if (is.null(g)) add("info", "No group column chosen. With unbalanced designs this can remove real group differences along with the batch effect; choose the group column if you have one.")
    mod <- if (!is.null(g) && isTRUE(o$protect) && nlevels(g) > 1) stats::model.matrix(~g)[, -1, drop = FALSE] else NULL
    if (!is.null(g) && !isTRUE(o$protect)) add("warning", "Group differences were not protected. In an unbalanced design, part of the real group effect may be removed.")
    use <- complete & !zero_var
    if (any(zero_var)) add("info", sprintf("%s ha%s identical values within a batch and %s left uncorrected.", paste(vars[zero_var], collapse = ", "), if (sum(zero_var) == 1) "s" else "ve", if (sum(zero_var) == 1) "was" else "were"))
    corrected <- Xt
    if (sum(use) >= 1) {
      dat <- t(Xt[, use, drop = FALSE])
      if (method == "combat") {
        mean_only <- any(nb < 2)
        if (mean_only) add("info", "A batch has only one sample, so ComBat adjusted batch means only (not variances).")
        if (sum(use) < 2) { add("info", "ComBat needs at least two variables to share information; the linear-model method was used instead."); method <- "lm" }
        else {
          if (sum(use) < 10) add("info", sprintf("ComBat borrows information across variables; with only %d variables the empirical-Bayes step has little to work with, and the linear-model method gives similar results.", sum(use)))
          out <- tryCatch(combat_core(dat, b, mod, mean_only = mean_only), error = function(e) NULL)
          if (is.null(out) || any(!is.finite(out))) { add("warning", "ComBat could not be fitted (too few samples per batch); the linear-model method was used instead."); method <- "lm" }
          else corrected[, use] <- t(out)
        }
      }
      if (method == "lm") {
        des <- if (is.null(mod)) NULL else cbind(1, mod)
        corrected[, use] <- t(lm_batch_core(dat, b, des))
      }
    }
    if (any(nb < 3)) add("info", sprintf("Small batch(es): %s. Batch effects are estimated less precisely with fewer than 3 samples per batch.", paste(sprintf("%s (n = %d)", names(nb)[nb < 3], nb[nb < 3]), collapse = ", ")))
  }
  if (nrow(so)) add(if (identical(o$normalise %||% "none", "none")) "warning" else "info",
    sprintf("%d sample(s) had an overall signal very different from the rest of their batch (%s). This is usually a diluted or failed injection, not a batch effect. %s",
            nrow(so), paste(utils::head(sprintf("%s %s\u00D7", so$Sample, so$`Signal vs batch (fold)`), 8), collapse = ", "),
            if (identical(o$normalise %||% "none", "none")) "Check them, and choose a sample normalisation (PQN is standard for metabolomics) before batch correction." else "Sample normalisation corrected the dilution; still check samples with very large factors."))
  share_before <- batch_share(Xt[, complete, drop = FALSE], b, if (conf$level == "complete") NULL else g)
  share_after <- batch_share(corrected[, complete, drop = FALSE], b, if (conf$level == "complete") NULL else g)
  share <- data.frame(Variable = vars[complete], Before = share_before, After = share_after, check.names = FALSE)
  out <- d[keep, , drop = FALSE]
  vals <- if (isTRUE(o$back)) batch_untransform(corrected, o$transform) else corrected
  out[vars] <- as.data.frame(vals)
  list(opts = o, method = method, vars = vars, batch = b, group = g, batch_col = o$batch, group_col = grp_col, norm_factor = nz$factor, signal_outliers = so,
       before = Xt, after = corrected, corrected = out, design = design_tab, confounding = conf, share = share,
       notes = notes, n_batches = nb, scale = if (o$transform == "none") "original units" else paste(o$transform, "scale"))
}

#' Reference-sample (bridging) correction. Every batch must contain the reference sample.
run_batch_reference <- function(d, o) {
  notes <- data.frame(level = character(), text = character(), stringsAsFactors = FALSE)
  add <- function(level, text) notes <<- rbind(notes, data.frame(level = level, text = text, stringsAsFactors = FALSE))
  if (is.null(o$batch) || !(o$batch %in% names(d))) stop("Choose the column that holds the batch (e.g. day, plate, kit lot, operator).", call. = FALSE)
  if (is.null(o$ref_col) || !(o$ref_col %in% names(d)) || is.null(o$ref_value) || !nzchar(o$ref_value))
    stop("Choose the column and the value that identify the reference (bridging) sample.", call. = FALSE)
  grp_col <- if (!is.null(o$group) && nzchar(o$group) && o$group %in% names(d) && o$group != o$batch) o$group else NULL
  vars <- o$vars %||% setdiff(names(d)[vapply(d, is.numeric, TRUE)], c(o$batch, grp_col, o$ref_col))
  vars <- setdiff(intersect(vars, names(d)), c(o$batch, grp_col, o$ref_col))
  num <- as.data.frame(lapply(d[vars], function(v) suppressWarnings(as.numeric(v))), check.names = FALSE)
  vars <- vars[vapply(num, function(v) sum(is.finite(v)) > 0, TRUE)]
  if (length(vars) < 1) stop("Choose at least one numeric variable to correct.", call. = FALSE)
  b_all <- trimws(as.character(d[[o$batch]]))
  is_ref <- trimws(as.character(d[[o$ref_col]])) == o$ref_value; is_ref[is.na(is_ref)] <- FALSE
  if (!any(is_ref)) stop(sprintf("No rows with %s = '%s' were found.", o$ref_col, o$ref_value), call. = FALSE)
  g_all <- if (is.null(grp_col)) NULL else trimws(as.character(d[[grp_col]]))
  keep <- !is.na(b_all) & b_all != ""
  study <- keep & !is_ref
  if (!is.null(g_all)) study <- study & !is.na(g_all) & g_all != ""
  if (sum(!keep)) add("info", sprintf("%d row(s) without a batch label were left out.", sum(!keep)))
  lev <- unique(b_all[keep])
  if (length(lev) < 2) stop("Only one batch found: there is nothing to correct.", call. = FALSE)
  nref <- table(factor(b_all[keep & is_ref], levels = lev))
  if (any(nref == 0)) stop(sprintf("The reference sample is missing from %s. Every batch needs at least one measurement of the reference sample.",
                                   paste(names(nref)[nref == 0], collapse = ", ")), call. = FALSE)
  X <- as.matrix(num[keep, vars, drop = FALSE])
  so <- sample_signal_outliers(X, factor(b_all[keep], levels = lev), as.character(d[[1]])[keep])
  nz <- batch_normalise(X, o$normalise %||% "none", ref_rows = is_ref[keep]); X <- nz$X
  if (!identical(o$normalise %||% "none", "none"))
    add("info", sprintf("Samples were normalised first %s%s; factors ranged from %.2f to %.2f.", NORM_LABEL[[o$normalise]],
                        if (identical(o$normalise, "pqn")) "; the reference profile is the median of the reference samples" else "", min(nz$factor), max(nz$factor)))
  if (o$transform != "none") {
    bad <- colSums(is.finite(X) & X <= 0) > 0
    if (any(bad)) stop(sprintf("A %s transform needs positive values, but %s contain zero or negative values. Choose 'No transform'.", o$transform, paste(vars[bad], collapse = ", ")), call. = FALSE)
  } else add("info", "Without a log transform, batches are corrected by subtracting differences. Concentrations, intensities and expression values usually differ between batches by a factor; for those choose log2 (ratio-to-reference correction).")
  Xt <- batch_transform(X, o$transform)
  bk <- factor(b_all[keep], levels = lev); rk <- is_ref[keep]
  refm <- vapply(vars, function(v) tapply(Xt[rk, v], bk[rk], mean, na.rm = TRUE), numeric(length(lev)))
  refm <- matrix(refm, nrow = length(lev), dimnames = list(lev, vars))
  if (any(!is.finite(refm))) add("warning", sprintf("The reference sample has no value for %s in some batches; those values were left uncorrected.",
                                                   paste(vars[colSums(!is.finite(refm)) > 0], collapse = ", ")))
  normd <- !identical(o$normalise %||% "none", "none")
  so_ref <- so[so$Sample %in% as.character(d[[1]])[keep][rk], , drop = FALSE]
  if (nrow(so_ref)) add(if (normd) "info" else "danger", sprintf("Reference measurement(s) with an overall signal very different from the rest of their batch: %s. The correction for those batches rests on them.%s",
                                          paste(sprintf("%s in %s (%s\u00D7)", so_ref$Sample, so_ref$Batch, so_ref$`Signal vs batch (fold)`), collapse = ", "),
                                          if (normd) " Sample normalisation was applied first, which removes dilution differences; check the remaining factors." else " Choose a sample normalisation (PQN) first, or leave failed injections out."))
  so_s <- so[!(so$Sample %in% so_ref$Sample), , drop = FALSE]
  if (nrow(so_s) && !normd) add("warning", sprintf("%d study sample(s) have an overall signal very different from the rest of their batch (%s): usually failed or diluted injections, not batch effects. Check them, and consider sample normalisation (e.g. to total signal) first.",
                                        nrow(so_s), paste(utils::head(sprintf("%s %s\u00D7", so_s$Sample, so_s$`Signal vs batch (fold)`), 8), collapse = ", ")))
  target <- colMeans(refm, na.rm = TRUE)
  shift <- refm - matrix(target, nrow(refm), ncol(refm), byrow = TRUE); shift[!is.finite(shift)] <- 0
  corrected <- Xt - shift[as.character(bk), , drop = FALSE]
  if (any(nref == 1)) add("info", sprintf("Only one reference measurement in %s: each batch's correction rests on that single value. Two or more replicates of the reference per batch make the correction more reliable.",
                                          paste(names(nref)[nref == 1], collapse = ", ")))
  # how much the reference itself varied between batches (original units)
  ref_lin <- batch_untransform(refm, o$transform)
  ref_tab <- data.frame(Variable = vars, `Reference: CV between batches before (%)` = apply(ref_lin, 2, function(x) 100 * stats::sd(x, na.rm = TRUE) / mean(x, na.rm = TRUE)),
                        `Largest batch shift (fold)` = if (o$transform == "none") NA_real_ else apply(shift, 2, function(x) batch_untransform(max(abs(x)), o$transform)),
                        check.names = FALSE, row.names = NULL)
  within <- vapply(vars, function(v) { x <- Xt[rk, v]; if (all(table(bk[rk]) < 2)) NA_real_ else {
    sds <- tapply(x, bk[rk], function(z) if (sum(is.finite(z)) >= 2) stats::sd(z, na.rm = TRUE) else NA_real_); sqrt(mean(sds^2, na.rm = TRUE)) } }, 0)
  ref_tab$`Reference: SD within batches (analysis scale)` <- within
  sk <- study[keep]
  bs <- droplevels(bk[sk]); gs <- if (is.null(g_all)) NULL else factor(g_all[keep][sk], levels = unique(g_all[keep][sk]))
  conf <- batch_confounding(bs, gs)
  if (conf$level == "complete") add("info", "Groups and batches are completely confounded. The reference-sample method does not use group labels, so it can still correct, but only if the reference sample responds to batch effects the same way as your study samples (Yu et al. 2023). State this assumption.")
  else if (conf$level == "partial") add("info", sprintf("Groups are unevenly spread over batches (Cramér's V = %.2f); the reference-sample method does not depend on balance.", conf$V))
  cmp <- colSums(!is.finite(Xt[sk, , drop = FALSE])) == 0
  gg <- if (conf$level == "complete") NULL else gs
  share <- data.frame(Variable = vars[cmp], Before = batch_share(Xt[sk, cmp, drop = FALSE], bs, gg), After = batch_share(corrected[sk, cmp, drop = FALSE], bs, gg), check.names = FALSE)
  out <- d[keep, , drop = FALSE]
  vals <- if (isTRUE(o$back)) batch_untransform(corrected, o$transform) else corrected
  out[vars] <- as.data.frame(vals)
  if (!isTRUE(o$keep_ref)) out <- out[!rk, , drop = FALSE]
  nb <- table(bs)
  design_tab <- if (is.null(gs)) as.data.frame.matrix(t(table(bs, dnn = NULL))) else as.data.frame.matrix(table(bs, gs))
  if (is.null(gs)) rownames(design_tab) <- "Samples"
  design_tab$`Reference measurements` <- as.integer(nref[rownames(design_tab) %||% lev])
  list(opts = o, method = "reference", vars = vars, batch = bs, group = gs, batch_col = o$batch, group_col = grp_col, norm_factor = nz$factor, signal_outliers = so,
       before = Xt[sk, , drop = FALSE], after = corrected[sk, , drop = FALSE], corrected = out, design = design_tab, confounding = conf,
       share = share, notes = notes, n_batches = nb, n_ref = nref, reference = ref_tab, ref_label = sprintf("%s = %s", o$ref_col, o$ref_value),
       scale = if (o$transform == "none") "original units" else paste(o$transform, "scale"))
}

batch_sentence <- function(res) {
  nz <- if (!identical(res$opts$normalise %||% "none", "none")) sprintf("Samples were first normalised %s. ", NORM_LABEL[[res$opts$normalise]]) else ""
  rm <- if (length(res$removed)) sprintf("Batch%s %s %s removed before correction [give the reason]. ", if (length(res$removed) > 1) "es" else "", paste(res$removed, collapse = ", "), if (length(res$removed) > 1) "were" else "was") else ""
  paste0(rm, nz, batch_sentence_core(res))
}
batch_sentence_core <- function(res) {
  if (res$method == "reference")
    return(sprintf("Each of %d batches (%s) was aligned to a reference sample measured in every batch (%s; %s measurement(s) per batch)%s: values were shifted so that the reference matched its average across batches%s (Yu et al. 2023). Across the %d variables, the median share of variation explained by batch in the study samples fell from %.0f%% to %.0f%%.",
      length(res$n_batches), res$batch_col, res$ref_label, paste(unique(as.integer(res$n_ref)), collapse = "/"),
      if (res$opts$transform != "none") sprintf(" on the %s scale", res$opts$transform) else "",
      if (res$opts$transform != "none") ", i.e. a ratio-to-reference correction" else "",
      nrow(res$share), 100 * stats::median(res$share$Before, na.rm = TRUE), 100 * stats::median(res$share$After, na.rm = TRUE)))
  if (res$confounding$level == "complete") return("Batch and group were completely confounded, so the data were not corrected.")
  m <- if (res$method == "combat") "ComBat (empirical Bayes; Johnson et al. 2007)" else "a linear model that removes batch means (as limma::removeBatchEffect; Ritchie et al. 2015)"
  sprintf("Batch effects across %d batches (%s: %s) were removed with %s%s%s. Across the %d variables, the median share of variation explained by batch fell from %.0f%% to %.0f%%.",
          length(res$n_batches), res$batch_col, paste(sprintf("%s n = %d", names(res$n_batches), res$n_batches), collapse = ", "), m,
          if (!is.null(res$group) && isTRUE(res$opts$protect)) sprintf(", keeping the differences between the %s levels (%s)", res$group_col, paste(levels(res$group), collapse = ", ")) else "",
          if (res$opts$transform != "none") sprintf(" on %s-transformed values", res$opts$transform) else "",
          nrow(res$share), 100 * stats::median(res$share$Before, na.rm = TRUE), 100 * stats::median(res$share$After, na.rm = TRUE))
}

# Plots --------------------------------------------------------------------------------------
batch_pca_scores <- function(X, which) {
  X <- X[, colSums(!is.finite(X)) == 0 & apply(X, 2, function(v) stats::sd(v) > 0), drop = FALSE]
  if (ncol(X) < 2) return(NULL)
  p <- stats::prcomp(X, scale. = TRUE)
  ve <- 100 * p$sdev^2 / sum(p$sdev^2)
  data.frame(PC1 = p$x[, 1], PC2 = p$x[, 2], When = which, ve1 = ve[1], ve2 = ve[2])
}

batch_plot_pca <- function(res, spec = list()) {
  spec <- utils::modifyList(utils::modifyList(default_spec("multivariable"), list(base_size = 12, legend_pos = "right")), spec)
  a <- batch_pca_scores(res$before, "Before correction"); z <- batch_pca_scores(res$after, "After correction")
  if (is.null(a) || is.null(z)) stop("PCA needs at least two variables without missing values.", call. = FALSE)
  d <- rbind(a, z); d$Batch <- rep(res$batch, 2)
  d$When <- factor(d$When, levels = c("Before correction", "After correction"))
  lab <- unique(d[, c("When", "ve1", "ve2")]); lab$txt <- sprintf("PC1 %.0f%%, PC2 %.0f%%", lab$ve1, lab$ve2)
  cols <- group_cols(spec, levels(res$batch))
  d$Batch <- factor(as.character(d$Batch), levels = ord_levels(levels(res$batch), spec$group_order))     # legend order
  if (!is.null(res$group)) d$Group <- rep(res$group, 2)
  p <- ggplot2::ggplot(d, ggplot2::aes(PC1, PC2, colour = Batch)) +
    ggplot2::geom_hline(yintercept = 0, colour = "grey85") + ggplot2::geom_vline(xintercept = 0, colour = "grey85")
  p <- if (!is.null(res$group)) p + ggplot2::geom_point(ggplot2::aes(shape = Group), size = spec$point_size, alpha = spec$point_alpha) + ggplot2::labs(shape = res$group_col)
       else p + ggplot2::geom_point(size = spec$point_size, alpha = spec$point_alpha, shape = spec$point_shape %||% 16)
  if (isTRUE(spec$ellipses) && all(table(res$batch) >= 4))
    p <- p + ggplot2::stat_ellipse(ggplot2::aes(group = Batch), type = "norm", level = 0.68, linewidth = spec$line_width * 0.7)
  p <- p + ggplot2::geom_text(data = lab, ggplot2::aes(x = -Inf, y = Inf, label = txt), inherit.aes = FALSE, hjust = -0.05, vjust = 1.3, size = 3, colour = "grey30") +
    ggplot2::facet_wrap(~When, scales = "free") +
    ggplot2::scale_colour_manual(values = cols, breaks = levels(d$Batch)) +
    ggplot2::labs(x = spec$x_title %||% "PC1", y = spec$y_title %||% "PC2", colour = res$batch_col)
  apply_theme(p, spec) + ggplot2::theme(strip.background = ggplot2::element_blank(), strip.text = ggplot2::element_text(face = "bold", size = spec$base_size))
}

batch_plot_variable <- function(res, var, spec = list()) {
  spec <- utils::modifyList(utils::modifyList(default_spec("column"), list(base_size = 12, legend_pos = "right")), spec)
  j <- match(var, res$vars); if (is.na(j)) stop("Unknown variable.", call. = FALSE)
  d <- data.frame(Batch = rep(res$batch, 2), y = c(res$before[, j], res$after[, j]),
                  When = factor(rep(c("Before correction", "After correction"), each = length(res$batch)), levels = c("Before correction", "After correction")))
  d$Group <- if (is.null(res$group)) "All" else rep(res$group, 2)
  cols <- group_cols(spec, unique(d$Group))
  d$Batch <- factor(as.character(d$Batch), levels = ord_levels(levels(res$batch), spec$group_order))     # X-axis order
  set.seed(1)
  p <- ggplot2::ggplot(d, ggplot2::aes(Batch, y)) +
    ggplot2::geom_boxplot(outlier.shape = NA, width = spec$bar_width * 0.92, colour = outline_arg(spec)$colour %||% "grey40", fill = NA, linewidth = spec$line_width * 0.8) +
    ggplot2::geom_jitter(ggplot2::aes(colour = Group), width = spec$jitter * 1.25, height = 0, size = spec$point_size, alpha = spec$point_alpha, shape = spec$point_shape %||% 16) +
    ggplot2::facet_wrap(~When) +
    ggplot2::scale_colour_manual(values = cols) +
    ggplot2::labs(x = spec$x_title %||% res$batch_col, y = spec$y_title %||% sprintf("%s (%s)", var, res$scale), colour = res$group_col %||% NULL)
  if (any(is.finite(c(spec$y_min, spec$y_max)))) p <- p + ggplot2::coord_cartesian(ylim = c(if (is.finite(spec$y_min %||% NA)) spec$y_min else min(d$y, na.rm = TRUE),
                                                                                         if (is.finite(spec$y_max %||% NA)) spec$y_max else max(d$y, na.rm = TRUE)))
  if (is.null(res$group)) p <- p + ggplot2::guides(colour = "none")
  apply_theme(p, spec) + ggplot2::theme(strip.background = ggplot2::element_blank(), strip.text = ggplot2::element_text(face = "bold", size = spec$base_size))
}

# Example ----------------------------------------------------------------------------------
#' Simulated teaching data: 12 metabolites in 24 samples (Control / Treated) measured on
#' three days with an unbalanced design. Day 2 reads higher; day 3 is noisier.
batch_example <- function() {
  old <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()) else NULL
  on.exit(if (!is.null(old)) assign(".Random.seed", old, envir = globalenv()))
  set.seed(7)
  day <- rep(c("Day 1", "Day 2", "Day 3"), each = 8)
  grp <- c(rep("Control", 5), rep("Treated", 3), rep("Control", 4), rep("Treated", 4), rep("Control", 3), rep("Treated", 5))
  k <- 12; nm <- c("Alanine", "Citrate", "Glucose", "Glutamine", "Glycine", "Lactate", "Leucine", "Pyruvate", "Serine", "Succinate", "Tyrosine", "Valine")
  base <- stats::runif(k, 2, 7)                                   # log2 concentration (µM)
  effect <- c(1.0, 0, -0.8, 0, 0, 1.2, 0, 0.7, 0, 0, 0, 0)        # treatment effect (log2)
  shift <- rbind(stats::rnorm(k, 0, 0.15), stats::rnorm(k, 0.9, 0.25), stats::rnorm(k, -0.4, 0.2))
  sdb <- c(0.25, 0.25, 0.45)
  X <- sapply(seq_len(k), function(j) base[j] + effect[j] * (grp == "Treated") + shift[match(day, unique(day)), j] +
                stats::rnorm(24, 0, sdb[match(day, unique(day))]))
  d <- data.frame(Sample = sprintf("S%02d", 1:24), Day = day, Group = grp, round(2^X, 2), check.names = FALSE)
  names(d)[4:(3 + k)] <- nm
  # a pooled QC sample (equal mix of all samples) measured twice on every day
  qd <- rep(unique(day), each = 2)
  Q <- sapply(seq_len(k), function(j) base[j] + 0.5 * effect[j] + shift[match(qd, unique(day)), j] + stats::rnorm(6, 0, 0.12))
  q <- data.frame(Sample = sprintf("QC-%s-%d", sub("Day ", "", qd), rep(1:2, 3)), Day = qd, Group = "Pooled QC", round(2^Q, 2), check.names = FALSE)
  names(q) <- names(d)
  rbind(d, q)
}

BATCH_EXAMPLE_INFO <- list(
  label = "Metabolites measured on three days (simulated teaching data)",
  what = "12 metabolite concentrations (µM) in 24 samples, Control vs Treated, measured on three days with an unbalanced design, plus a pooled QC sample measured twice each day (for the reference-sample method). Day 2 reads about 1.9-fold higher and Day 3 is noisier.",
  source = "Simulated by Plotwise. Not real measurements: use it to learn the workflow."
)
