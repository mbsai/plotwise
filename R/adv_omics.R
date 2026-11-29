# Omics and multivariate classification (Shiny-free).
#   plsda          PLS-DA (NIPALS PLS2 on dummy-coded groups), optional sparse PLS-DA via mixOmics;
#                  always with repeated cross-validation and a permutation test (Westerhuis et al. 2008)
#   oplsda         OPLS-DA for two groups (Trygg & Wold 2002): R2X, R2Y, Q2, VIP, S-plot, permutation test
#   limma_de       moderated t tests (limma; Smyth 2004) with Benjamini-Hochberg FDR
#   rnaseq_de      RNA-seq count differential expression (edgeR quasi-likelihood or DESeq2)
#   random_forest  random forest (ranger) with out-of-bag performance and permutation importance
#
# Data layout for all omics methods: one row per sample; a group column; feature columns (numeric).

omics_matrix <- function(d, roles) {
  g <- adv_fac(d[[roles$group]]); feats <- roles$features
  if (is.null(feats) || !length(feats)) feats <- setdiff(names(d)[vapply(d, is.numeric, TRUE)], c(roles$group, roles$id))
  X <- as.matrix(as.data.frame(lapply(d[feats], adv_num), check.names = FALSE)); colnames(X) <- feats
  k <- !is.na(g); X <- X[k, , drop = FALSE]; g <- droplevels(g[k])
  miss <- colSums(is.na(X)); drop <- miss > 0.5 * nrow(X); X <- X[, !drop, drop = FALSE]
  if (any(is.na(X))) X <- apply(X, 2, function(v) { v[is.na(v)] <- stats::median(v, na.rm = TRUE); v })
  sdv <- apply(X, 2, stats::sd); X <- X[, sdv > 0, drop = FALSE]
  list(X = X, g = g, dropped = sum(drop) + sum(sdv == 0), imputed = sum(miss[!drop] > 0))
}
omics_scale <- function(X, how) { X <- scale(X, center = TRUE, scale = FALSE); if (how == "uv") X <- X / rep(apply(X, 2, stats::sd), each = nrow(X)) else if (how == "pareto") X <- X / rep(sqrt(apply(X, 2, stats::sd)), each = nrow(X)); X }
prep_fn <- function(how) function(Xtr, Xte) { mu <- colMeans(Xtr); s <- apply(Xtr, 2, stats::sd); s[s == 0] <- 1
  sc <- switch(how, uv = s, pareto = sqrt(s), rep(1, length(s)))
  list(tr = sweep(sweep(Xtr, 2, mu), 2, sc, "/"), te = sweep(sweep(Xte, 2, mu), 2, sc, "/")) }

# ---- PLS (NIPALS, PLS2) ------------------------------------------------------------------------
pls_nipals <- function(X, Y, ncomp, tol = 1e-10, maxit = 500) {
  n <- nrow(X); p <- ncol(X); q <- ncol(Y)
  W <- P <- matrix(0, p, ncomp); C <- matrix(0, q, ncomp); Tm <- matrix(0, n, ncomp); E <- X; F <- Y
  for (a in seq_len(ncomp)) {
    u <- F[, which.max(colSums(F^2))]
    for (it in seq_len(maxit)) { w <- crossprod(E, u); w <- w / sqrt(sum(w^2)); t <- E %*% w; cc <- crossprod(F, t) / sum(t^2); u_new <- F %*% cc / sum(cc^2)
      if (sum((u_new - u)^2) / sum(u_new^2) < tol) { u <- u_new; break }; u <- u_new }
    pp <- crossprod(E, t) / sum(t^2); E <- E - t %*% t(pp); F <- F - t %*% t(cc)
    W[, a] <- w; P[, a] <- pp; C[, a] <- cc; Tm[, a] <- t
  }
  Wstar <- W %*% solve(crossprod(P, W)); B <- Wstar %*% t(C)
  list(W = W, P = P, C = C, T = Tm, Wstar = Wstar, B = B)
}
# VIP scores (Wold et al.)
pls_vip <- function(fit, Y) { ss <- colSums(fit$T^2) * colSums(fit$C^2); W2 <- sweep(fit$W^2, 2, colSums(fit$W^2), "/"); sqrt(nrow(fit$W) * (W2 %*% ss) / sum(ss))[, 1] }

plsda_cv_error <- function(X, g, ncomp, scaling, folds, reps, seed) {
  adv_with_seed(seed, { errs <- numeric(0)
    for (r in seq_len(reps)) { f <- integer(length(g)); for (lv in levels(g)) { i <- which(g == lv); f[i] <- sample(rep_len(seq_len(folds), length(i))) }
      pred <- character(length(g))
      for (k in seq_len(folds)) { te <- f == k; pr <- prep_fn(scaling)(X[!te, , drop = FALSE], X[te, , drop = FALSE])
        Y <- stats::model.matrix(~ g[!te] - 1); mY <- colMeans(Y); fit <- pls_nipals(pr$tr, sweep(Y, 2, mY), ncomp)
        yh <- sweep(pr$te %*% fit$B, 2, mY, "+"); pred[te] <- levels(g)[max.col(yh, ties.method = "first")] }
      errs <- c(errs, mean(pred != g)) }
    mean(errs) })
}

run_plsda <- function(d, roles, o) {
  om <- omics_matrix(d, roles); X <- om$X; g <- om$g
  if (nlevels(g) < 2) stop("At least two groups are needed.", call. = FALSE)
  if (min(table(g)) < 3) stop("Each group needs at least 3 samples for cross-validation.", call. = FALSE)
  nc <- min(as.integer(o$ncomp), ncol(X), nrow(X) - 1); folds <- min(as.integer(o$folds), min(table(g)))
  sparse <- isTRUE(o$sparse)
  Xs <- omics_scale(X, o$scaling); Y <- stats::model.matrix(~ g - 1); colnames(Y) <- levels(g); Yc <- scale(Y, scale = FALSE)
  if (sparse) {
    adv_need("mixOmics", bioc = TRUE)
    keep <- rep(min(as.integer(o$keepX), ncol(X)), nc)
    sp <- mixOmics::splsda(Xs, g, ncomp = nc, keepX = keep, scale = FALSE)
    scores <- sp$variates$X; sel <- unique(unlist(lapply(seq_len(nc), function(a) mixOmics::selectVar(sp, comp = a)$name)))
    vip <- stats::setNames(rep(NA_real_, ncol(X)), colnames(X)); vip[sel] <- 1
    fit <- NULL; Xuse <- X[, sel, drop = FALSE]
  } else { fit <- pls_nipals(Xs, Yc, nc); scores <- fit$T; vip <- stats::setNames(pls_vip(fit, Yc), colnames(X)); Xuse <- X }
  err <- plsda_cv_error(Xuse, g, nc, o$scaling, folds, as.integer(o$reps), o$seed)
  perm <- if (as.integer(o$nperm) > 0) adv_with_seed(o$seed + 1, vapply(seq_len(as.integer(o$nperm)), function(i) plsda_cv_error(Xuse, sample(g), nc, o$scaling, folds, 1, o$seed + 100 + i), 0)) else numeric()
  p_perm <- if (length(perm)) (sum(perm <= err) + 1) / (length(perm) + 1) else NA
  r2x <- if (!is.null(fit)) colSums(fit$T^2) * colSums(fit$P^2) / sum(Xs^2) else rep(NA, nc)
  vip_tab <- data.frame(Feature = names(vip), VIP = unname(vip), check.names = FALSE); vip_tab <- vip_tab[order(-vip_tab$VIP), , drop = FALSE]; rownames(vip_tab) <- NULL
  if (sparse) { vip_tab <- vip_tab[!is.na(vip_tab$VIP), , drop = FALSE]; names(vip_tab)[2] <- "Selected" }
  sc <- data.frame(C1 = scores[, 1], C2 = if (nc > 1) scores[, 2] else 0, Group = g)
  gs <- ggplot2::ggplot(sc, ggplot2::aes(C1, C2, colour = Group)) + ggplot2::geom_point(size = 2.5) + ggplot2::stat_ellipse(level = 0.95, show.legend = FALSE) +
    ggplot2::labs(x = sprintf("Component 1%s", if (!is.na(r2x[1])) sprintf(" (%.1f%% of X)", 100 * r2x[1]) else ""), y = sprintf("Component 2%s", if (nc > 1 && !is.na(r2x[2])) sprintf(" (%.1f%% of X)", 100 * r2x[2]) else ""),
                  colour = NULL, title = sprintf("%s scores", if (sparse) "sPLS-DA" else "PLS-DA")) + adv_theme()
  gp <- if (length(perm)) ggplot2::ggplot(data.frame(e = perm), ggplot2::aes(e)) + ggplot2::geom_histogram(bins = 20, fill = "grey70") + ggplot2::geom_vline(xintercept = err, colour = "#b2182b", linewidth = 1) +
    ggplot2::labs(x = "Cross-validated error rate", y = "Permutations", title = "Permutation test (red: observed)") + adv_theme()
  chance <- 1 - max(table(g)) / length(g)
  adv_result(if (sparse) "Sparse PLS-DA" else "PLS-DA",
             c(sprintf("%d samples, %d features, %d groups; %d components, %s scaling.", nrow(X), ncol(X), nlevels(g), nc, switch(o$scaling, uv = "unit-variance", pareto = "Pareto", "no")),
               sprintf("Cross-validated classification error %.1f%% (%d-fold, %d repeats; always guessing the largest group: %.1f%%)%s.", 100 * err, folds, as.integer(o$reps), 100 * chance,
                       if (!is.na(p_perm)) sprintf("; permutation p = %s (%d permutations)", adv_p(p_perm), length(perm)) else "")),
             list(Performance = data.frame(Measure = c("Cross-validated error rate", "Error rate of guessing the largest group", "Permutation p", "Components"), Value = c(err, chance, p_perm, nc)),
                  `Feature importance` = utils::head(vip_tab, 50)),
             list(Scores = gs, `Permutation test` = gp),
             paste(sprintf("%s was performed on %s-scaled data with %d components%s.", if (sparse) "Sparse partial least squares discriminant analysis (mixOmics::splsda)" else "Partial least squares discriminant analysis (NIPALS PLS2 on dummy-coded groups)",
                           switch(o$scaling, uv = "unit-variance", pareto = "Pareto", "mean-centred"), nc, if (sparse) sprintf(", keeping %d features per component", as.integer(o$keepX)) else ""),
                   sprintf("Performance was estimated by %d-fold cross-validation repeated %d times (scaling refitted within each fold) and tested with %d permutations of the group labels (Westerhuis et al. 2008).", folds, as.integer(o$reps), length(perm)),
                   adv_software(if (sparse) "mixOmics" else character())),
             refs = c("westerhuis2008", "wold2001", if (sparse) "rohart2017"),
             notes = c(if (om$dropped) sprintf("%d feature(s) with more than 50%% missing values or no variation were removed.", om$dropped),
                       if (om$imputed) sprintf("%d feature(s) had some missing values, replaced by the feature median.", om$imputed),
                       "PLS-DA separates groups in the score plot even when there is no real difference, so judge it by the cross-validated error and the permutation test, never by the score plot. VIP > 1 is a convention for ranking features, not a test; confirm features in independent samples."))
}

# ---- OPLS-DA (two groups) ------------------------------------------------------------------------
opls_fit <- function(X, y, north) {
  E <- X; To <- matrix(0, nrow(X), north); Po <- Wo <- matrix(0, ncol(X), north)
  for (i in seq_len(north)) {
    w <- crossprod(E, y) / sum(y^2); w <- w / sqrt(sum(w^2)); t <- E %*% w; p <- crossprod(E, t) / sum(t^2)
    wo <- p - sum(w * p) * w; wo <- wo / sqrt(sum(wo^2)); to <- E %*% wo; po <- crossprod(E, to) / sum(to^2)
    E <- E - to %*% t(po); To[, i] <- to; Po[, i] <- po; Wo[, i] <- wo
  }
  w <- crossprod(E, y) / sum(y^2); w <- w / sqrt(sum(w^2)); t <- E %*% w; p <- crossprod(E, t) / sum(t^2); cc <- sum(y * t) / sum(t^2)
  list(w = w, t = t, p = p, c = cc, To = To, Po = Po, Wo = Wo)
}
opls_predict <- function(fit, Xnew) { E <- Xnew; for (i in seq_len(ncol(fit$Wo))) { to <- E %*% fit$Wo[, i]; E <- E - to %*% t(fit$Po[, i]) }; drop(E %*% fit$w) * fit$c }
opls_q2 <- function(X, y, north, scaling, folds, seed) adv_with_seed(seed, {
  f <- sample(rep_len(seq_len(folds), length(y))); press <- 0
  for (k in seq_len(folds)) { te <- f == k; pr <- prep_fn(scaling)(X[!te, , drop = FALSE], X[te, , drop = FALSE]); my <- mean(y[!te])
    fit <- opls_fit(pr$tr, y[!te] - my, north); press <- press + sum((y[te] - my - opls_predict(fit, pr$te))^2) }
  1 - press / sum((y - mean(y))^2) })

run_oplsda <- function(d, roles, o) {
  om <- omics_matrix(d, roles); X <- om$X; g <- om$g
  if (nlevels(g) != 2) stop("OPLS-DA compares exactly two groups. Use PLS-DA for more.", call. = FALSE)
  y <- as.numeric(g == levels(g)[2]); Xs <- omics_scale(X, o$scaling); yc <- y - mean(y); north <- as.integer(o$north)
  fit <- opls_fit(Xs, yc, north)
  ssx <- sum(Xs^2); r2x_p <- sum(fit$t^2) * sum(fit$p^2) / ssx; r2x_o <- sum(vapply(seq_len(north), function(i) sum(fit$To[, i]^2) * sum(fit$Po[, i]^2), 0)) / ssx
  r2y <- 1 - sum((yc - drop(fit$t) * fit$c)^2) / sum(yc^2)
  folds <- min(as.integer(o$folds), length(y)); q2 <- opls_q2(X, y, north, o$scaling, folds, o$seed)
  perm <- if (as.integer(o$nperm) > 0) adv_with_seed(o$seed + 1, vapply(seq_len(as.integer(o$nperm)), function(i) opls_q2(X, sample(y), north, o$scaling, folds, o$seed + 100 + i), 0)) else numeric()
  p_perm <- if (length(perm)) (sum(perm >= q2) + 1) / (length(perm) + 1) else NA
  # VIP (predictive component; Galindo-Prieto et al. 2014 style for the predictive part)
  vip <- sqrt(ncol(Xs) * (fit$w^2)[, 1])
  corr <- drop(stats::cor(Xs, fit$t)); cov <- drop(crossprod(Xs, fit$t) / (nrow(Xs) - 1))
  feat <- data.frame(Feature = colnames(X), VIP = vip, `Loading p(corr)` = corr, `Covariance p` = cov, check.names = FALSE, row.names = NULL); feat <- feat[order(-feat$VIP), , drop = FALSE]; rownames(feat) <- NULL
  sc <- data.frame(t = drop(fit$t), to = fit$To[, 1], Group = g)
  gs <- ggplot2::ggplot(sc, ggplot2::aes(t, to, colour = Group)) + ggplot2::geom_point(size = 2.5) + ggplot2::geom_vline(xintercept = 0, linetype = 2, colour = "grey60") +
    ggplot2::labs(x = sprintf("Predictive component t1 (%.1f%% of X)", 100 * r2x_p), y = "Orthogonal component to1", colour = NULL, title = "OPLS-DA scores") + adv_theme()
  gsp <- ggplot2::ggplot(feat, ggplot2::aes(`Covariance p`, `Loading p(corr)`)) + ggplot2::geom_point(ggplot2::aes(colour = VIP > 1), alpha = 0.7) +
    ggplot2::scale_colour_manual(values = c(`FALSE` = "grey60", `TRUE` = "#b2182b"), labels = c("VIP \u2264 1", "VIP > 1"), name = NULL) +
    pw_text_repel(data = utils::head(feat, 10), ggplot2::aes(label = Feature), size = 3) + ggplot2::labs(title = if (o$scaling == "uv") "S-plot (a straight line under unit-variance scaling; use Pareto scaling to read it)" else "S-plot", x = "Covariance with t1", y = "Correlation with t1") + adv_theme()
  gp <- if (length(perm)) ggplot2::ggplot(data.frame(q = perm), ggplot2::aes(q)) + ggplot2::geom_histogram(bins = 20, fill = "grey70") + ggplot2::geom_vline(xintercept = q2, colour = "#b2182b", linewidth = 1) +
    ggplot2::labs(x = "Q\u00b2 with permuted labels", y = "Permutations", title = "Permutation test (red: observed Q\u00b2)") + adv_theme()
  adv_result("OPLS-DA",
             c(sprintf("%s vs %s: %d samples, %d features; 1 predictive + %d orthogonal component(s), %s scaling.", levels(g)[2], levels(g)[1], nrow(X), ncol(X), north, switch(o$scaling, uv = "unit-variance", pareto = "Pareto", "no")),
               sprintf("R\u00b2Y = %.3f, Q\u00b2 = %.3f (%d-fold CV)%s.", r2y, q2, folds, if (!is.na(p_perm)) sprintf("; permutation p (Q\u00b2) = %s", adv_p(p_perm)) else "")),
             list(`Model summary` = data.frame(Measure = c("R2X (predictive)", "R2X (orthogonal)", "R2Y", "Q2 (cross-validated)", "Permutation p (Q2)"), Value = c(r2x_p, r2x_o, r2y, q2, p_perm)),
                  `Feature importance` = utils::head(feat, 50)),
             list(Scores = gs, `S-plot` = gsp, `Permutation test` = gp),
             paste(sprintf("Orthogonal partial least squares discriminant analysis (OPLS-DA; Trygg & Wold 2002) with one predictive and %d orthogonal component(s) was performed on %s-scaled data.", north, switch(o$scaling, uv = "unit-variance", pareto = "Pareto", "mean-centred")),
                   sprintf("Predictive ability was estimated by %d-fold cross-validation (Q\u00b2, scaling refitted within each fold) and tested with %d label permutations; features were ranked by VIP and the S-plot.", folds, length(perm)), adv_software()),
             refs = c("trygg2002", "westerhuis2008", "thevenot2015"),
             notes = c(if (om$dropped) sprintf("%d feature(s) with more than 50%% missing values or no variation were removed.", om$dropped),
                       "R\u00b2Y close to 1 with a low Q\u00b2 means overfitting. Q\u00b2 above about 0.4 with a significant permutation test supports real separation in biological data (a convention). VIP > 1 is a ranking convention, not a test."))
}

# ---- limma moderated t ----------------------------------------------------------------------------
run_limma_de <- function(d, roles, o) {
  adv_need("limma", bioc = TRUE)
  om <- omics_matrix(d, roles); X <- om$X; g <- om$g
  if (nlevels(g) != 2) stop("Choose a group column with exactly two groups.", call. = FALSE)
  E <- t(X); if (identical(o$transform, "log2")) { if (any(E <= 0)) stop("log2 needs positive values.", call. = FALSE); E <- log2(E) }
  design <- stats::model.matrix(~ g); fit <- limma::eBayes(limma::lmFit(E, design), trend = isTRUE(o$trend))
  tt <- limma::topTable(fit, coef = 2, number = Inf, sort.by = "P")
  tab <- data.frame(Feature = rownames(tt), log2FC = if (identical(o$transform, "log2")) tt$logFC else NA, Difference = tt$logFC, `Average` = tt$AveExpr, `Moderated t` = tt$t, p = tt$P.Value, `FDR (BH)` = tt$adj.P.Val, check.names = FALSE, row.names = NULL)
  if (!identical(o$transform, "log2")) tab$log2FC <- NULL
  sig <- tab$`FDR (BH)` < o$fdr
  vol <- ggplot2::ggplot(tab, ggplot2::aes(Difference, -log10(p), colour = `FDR (BH)` < o$fdr)) + ggplot2::geom_point(alpha = 0.7) +
    ggplot2::scale_colour_manual(values = c(`FALSE` = "grey60", `TRUE` = "#b2182b"), labels = c("not significant", sprintf("FDR < %s", o$fdr)), name = NULL) +
    pw_text_repel(data = utils::head(tab[sig, ], 10), ggplot2::aes(label = Feature), size = 3, show.legend = FALSE) +
    ggplot2::labs(x = sprintf("%s (%s \u2212 %s)", if (identical(o$transform, "log2")) "log2 fold change" else "Difference", levels(g)[2], levels(g)[1]), y = "\u2212log10 p", title = "Volcano plot (moderated t)") + adv_theme()
  adv_result("Moderated t tests (limma)",
             sprintf("%d features, %s (n = %d) vs %s (n = %d): %d with FDR < %s.", nrow(tab), levels(g)[2], sum(g == levels(g)[2]), levels(g)[1], sum(g == levels(g)[1]), sum(sig), o$fdr),
             list(`Differential features` = tab), list(Volcano = vol),
             paste(sprintf("Differences between groups were tested feature by feature with empirical-Bayes moderated t statistics (limma; Smyth 2004; Ritchie et al. 2015)%s%s; p values were adjusted with the Benjamini-Hochberg false discovery rate.",
                           if (identical(o$transform, "log2")) " on log2-transformed values" else "", if (isTRUE(o$trend)) " with an intensity-dependent prior (trend)" else ""), adv_software("limma")),
             refs = c("smyth2004", "ritchie2015", "benjamini1995"),
             notes = c(if (om$imputed) sprintf("%d feature(s) had missing values replaced by the feature median; prefer an imputation method suited to your platform.", om$imputed)))
}

# ---- RNA-seq counts ---------------------------------------------------------------------------------
run_rnaseq_de <- function(d, roles, o) {
  g <- adv_fac(d[[roles$group]]); feats <- roles$features; if (!length(feats)) feats <- setdiff(names(d)[vapply(d, is.numeric, TRUE)], c(roles$group, roles$id))
  C <- t(round(as.matrix(as.data.frame(lapply(d[feats], adv_num))))); rownames(C) <- feats
  if (any(C < 0, na.rm = TRUE) || any(is.na(C))) stop("RNA-seq analysis needs raw counts (whole numbers \u2265 0) without missing values.", call. = FALSE)
  if (nlevels(g) != 2) stop("Choose a group column with exactly two groups.", call. = FALSE)
  eng <- o$engine
  if (eng == "deseq2") {
    adv_need("DESeq2", bioc = TRUE)
    dds <- DESeq2::DESeqDataSetFromMatrix(C, data.frame(g = g), ~ g); dds <- suppressMessages(DESeq2::DESeq(dds, quiet = TRUE)); r <- as.data.frame(DESeq2::results(dds))
    tab <- data.frame(Feature = rownames(r), `Mean count` = r$baseMean, log2FC = r$log2FoldChange, SE = r$lfcSE, p = r$pvalue, `FDR (BH)` = r$padj, check.names = FALSE, row.names = NULL)
    meth <- "DESeq2 (negative binomial GLM with median-of-ratios normalisation and Wald tests; Love et al. 2014)"; refs <- "love2014"; pk <- "DESeq2"
  } else {
    adv_need("edgeR", bioc = TRUE)
    y <- edgeR::DGEList(C, group = g); keep <- edgeR::filterByExpr(y); y <- y[keep, , keep.lib.sizes = FALSE]; y <- edgeR::normLibSizes(y)
    design <- stats::model.matrix(~ g); y <- edgeR::estimateDisp(y, design); fit <- edgeR::glmQLFit(y, design); qlf <- edgeR::glmQLFTest(fit, coef = 2)
    tt <- edgeR::topTags(qlf, n = Inf)$table
    tab <- data.frame(Feature = rownames(tt), `log2 CPM` = tt$logCPM, log2FC = tt$logFC, F = tt$F, p = tt$PValue, `FDR (BH)` = tt$FDR, check.names = FALSE, row.names = NULL)
    meth <- sprintf("edgeR quasi-likelihood F tests after filtering low counts (%d of %d genes kept) and TMM normalisation (Robinson et al. 2010; Chen et al. 2016)", sum(keep), length(keep)); refs <- c("robinson2010", "chen2016"); pk <- "edgeR"
  }
  tab <- tab[order(tab$p), , drop = FALSE]; sig <- !is.na(tab$`FDR (BH)`) & tab$`FDR (BH)` < o$fdr
  vol <- ggplot2::ggplot(tab, ggplot2::aes(log2FC, -log10(p), colour = sig)) + ggplot2::geom_point(alpha = 0.7) +
    ggplot2::scale_colour_manual(values = c(`FALSE` = "grey60", `TRUE` = "#b2182b"), labels = c("not significant", sprintf("FDR < %s", o$fdr)), name = NULL) +
    ggplot2::labs(x = sprintf("log2 fold change (%s / %s)", levels(g)[2], levels(g)[1]), y = "\u2212log10 p", title = "Volcano plot") + adv_theme()
  adv_result("RNA-seq differential expression", sprintf("%d genes tested; %d with FDR < %s.", nrow(tab), sum(sig), o$fdr), list(`Differential expression` = tab), list(Volcano = vol),
             paste("Differential expression was tested with", meth, "; p values were adjusted with the Benjamini-Hochberg method.", adv_software(pk)) |> gsub(pattern = " ;", replacement = ";"),
             refs = c(refs, "benjamini1995"), notes = "Use raw counts (not TPM/FPKM). Columns are genes and rows are samples in this layout.")
}

# ---- random forest --------------------------------------------------------------------------------
run_random_forest <- function(d, roles, o) {
  adv_need("ranger")
  surv <- !is.null(roles$time) && nzchar(roles$time) && !is.null(roles$event) && nzchar(roles$event)
  X <- adv_predictors(d, roles$predictors); names(X) <- make.names(names(X), unique = TRUE); map <- stats::setNames(roles$predictors, names(X))
  dat <- if (surv) cbind(data.frame(.time = adv_num(d[[roles$time]]), .event = adv_event(d[[roles$event]])), X) else {
    yv <- d[[roles$outcome]]; yn <- adv_num(yv); cls <- !is.numeric(yv) && (all(is.na(yn[!is.na(yv)])) || length(unique(stats::na.omit(yv))) <= 10) || length(unique(stats::na.omit(yv))) == 2
    cbind(data.frame(.y = if (cls) adv_fac(yv) else yn), X) }
  cc <- adv_complete(dat); dat <- cc$data
  f <- if (surv) survival::Surv(.time, .event) ~ . else .y ~ .
  rf <- adv_with_seed(o$seed, ranger::ranger(f, data = dat, num.trees = as.integer(o$trees), importance = "permutation", probability = !surv && is.factor(dat$.y), seed = o$seed))
  imp <- data.frame(Predictor = map[names(rf$variable.importance)], `Permutation importance` = unname(rf$variable.importance), check.names = FALSE, row.names = NULL); imp <- imp[order(-imp$`Permutation importance`), ]
  perf <- if (surv) data.frame(Measure = "Out-of-bag C-index", Value = 1 - rf$prediction.error)
          else if (is.factor(dat$.y)) { pr <- rf$predictions; cls <- colnames(pr)[max.col(pr)]
            out <- data.frame(Measure = c("Out-of-bag accuracy", "Out-of-bag Brier score"), Value = c(mean(cls == as.character(dat$.y)), rf$prediction.error))
            if (nlevels(dat$.y) == 2) out <- rbind(out, data.frame(Measure = "Out-of-bag AUC", Value = c_binary(as.integer(dat$.y == levels(dat$.y)[2]), pr[, 2]))); out }
          else data.frame(Measure = c("Out-of-bag R\u00b2", "Out-of-bag MSE"), Value = c(rf$r.squared, rf$prediction.error))
  g <- ggplot2::ggplot(utils::head(imp, 20), ggplot2::aes(`Permutation importance`, stats::reorder(Predictor, `Permutation importance`))) + ggplot2::geom_col(fill = "#2166ac") +
    ggplot2::labs(y = NULL, title = "Permutation importance (out-of-bag)") + adv_theme()
  adv_result("Random forest", c(sprintf("%s forest with %d trees on %d observations and %d predictors.", if (surv) "Survival" else if (is.factor(dat$.y)) "Classification" else "Regression", as.integer(o$trees), nrow(dat), ncol(X)),
                                paste(sprintf("%s = %.3f", perf$Measure, perf$Value), collapse = "; ")),
             list(`Out-of-bag performance` = perf, `Variable importance` = imp), list(Importance = g),
             paste(sprintf("A random forest (Breiman 2001; ranger, %d trees, default tuning) was fitted; performance was estimated from out-of-bag predictions and variables were ranked by permutation importance.", as.integer(o$trees)), adv_software("ranger")),
             refs = c("breiman2001", "wright_ziegler2017"),
             notes = c(cc$note, "Out-of-bag estimates are honest only if no tuning or variable selection was done on the same data; if you tune, use nested cross-validation. Importance measures association, not effect size or causation."))
}

# ---- registration -----------------------------------------------------------------------------------
OMICS_ROLES <- list(role("group", "Group", "cat"), role("features", "Feature columns (empty = all numeric)", "multi_num", required = FALSE))
adv_register("plsda", "PLS-DA / sparse PLS-DA (cross-validated)", "omics", roles = OMICS_ROLES,
  options = list(opt_num("ncomp", "Components", 2, 1, 10, 1), opt_select("scaling", "Scaling", c("Unit variance (autoscaling)" = "uv", "Pareto" = "pareto", "Centre only" = "none")),
                 opt_num("folds", "Cross-validation folds", 5, 2, 20, 1), opt_num("reps", "CV repeats", 10, 1, 100, 1), opt_num("nperm", "Permutations", 200, 0, 2000, 50),
                 opt_check("sparse", "Sparse PLS-DA (selects features; needs mixOmics)", FALSE), opt_num("keepX", "Features kept per component (sparse)", 20, 2, 500, 1), opt_num("seed", "Random seed", 2026, 1, NA, 1)),
  run = run_plsda, example = function() list(data = omics_class_example(), roles = list(group = "Group", features = character())))
adv_register("oplsda", "OPLS-DA (two groups; VIP, S-plot)", "omics", roles = OMICS_ROLES,
  options = list(opt_num("north", "Orthogonal components", 1, 1, 5, 1), opt_select("scaling", "Scaling", c("Unit variance (autoscaling)" = "uv", "Pareto" = "pareto", "Centre only" = "none")),
                 opt_num("folds", "Cross-validation folds", 7, 2, 20, 1), opt_num("nperm", "Permutations", 200, 0, 2000, 50), opt_num("seed", "Random seed", 2026, 1, NA, 1)),
  run = run_oplsda, example = function() list(data = omics_class_example(2), roles = list(group = "Group", features = character())))
adv_register("limma_de", "Moderated t tests (limma), omics features", "omics", roles = OMICS_ROLES,
  options = list(opt_select("transform", "Values are", c("Already on log scale" = "none", "Raw intensities: log2-transform" = "log2")), opt_check("trend", "Intensity-dependent prior (trend)", FALSE),
                 opt_num("fdr", "FDR threshold", 0.05, 0.001, 0.5, 0.01)),
  run = run_limma_de, pkgs = "limma", example = function() list(data = omics_class_example(2), roles = list(group = "Group", features = character())))
adv_register("rnaseq_de", "RNA-seq counts: differential expression", "omics", roles = OMICS_ROLES,
  options = list(opt_select("engine", "Method", c("edgeR quasi-likelihood" = "edger", "DESeq2" = "deseq2")), opt_num("fdr", "FDR threshold", 0.05, 0.001, 0.5, 0.01)),
  run = run_rnaseq_de, pkgs = c("edgeR", "DESeq2"), example = function() list(data = rnaseq_example(), roles = list(group = "Group", features = character())))
adv_register("random_forest", "Random forest (classification, regression, survival)", "omics",
  roles = list(role("outcome", "Outcome (not for survival)", "any", required = FALSE), role("time", "Time (survival forest)", "num", required = FALSE),
               role("event", "Event (survival forest)", "any", required = FALSE), role("predictors", "Predictors", "multi")),
  options = list(opt_num("trees", "Trees", 500, 50, 5000, 50), opt_num("seed", "Random seed", 2026, 1, NA, 1)),
  run = run_random_forest, pkgs = "ranger", example = function() list(data = pred_example(), roles = list(outcome = "", time = "time", event = "status", predictors = c("age", "sex", "ph.ecog", "ph.karno", "wt.loss"))))

# ---- examples ----------------------------------------------------------------------------------------
# Simulated metabolomics-like data: 60 samples, 80 features, 8 of which differ between groups
omics_class_example <- function(ngroups = 3) adv_with_seed(17, { n <- 20 * ngroups; g <- rep(c("Control", "Treated", "High dose")[seq_len(ngroups)], each = 20)
  X <- matrix(stats::rlnorm(n * 80, 2, 0.4), n, 80); colnames(X) <- sprintf("M%03d", 1:80)
  shift <- c(Control = 0, Treated = 0.35, `High dose` = 0.6)[g]; X[, 1:8] <- X[, 1:8] * exp(shift)
  data.frame(Sample = sprintf("S%02d", seq_len(n)), Group = g, round(log2(X), 4), check.names = FALSE) })
# Simulated RNA-seq counts: 6 vs 6 samples, 500 genes, 40 changed two-fold
rnaseq_example <- function() adv_with_seed(19, { n <- 12; g <- rep(c("Control", "Treated"), each = 6); mu <- stats::rlnorm(500, 4, 1.5); fc <- c(rep(2, 20), rep(0.5, 20), rep(1, 460))
  C <- sapply(seq_len(500), function(j) stats::rnbinom(n, mu = mu[j] * ifelse(g == "Treated", fc[j], 1), size = 10)); colnames(C) <- sprintf("Gene%03d", 1:500)
  data.frame(Sample = sprintf("R%02d", seq_len(n)), Group = g, C, check.names = FALSE) })
