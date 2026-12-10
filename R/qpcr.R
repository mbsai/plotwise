# qPCR module (relative and absolute quantification following MIQE 2.0) -------------------
# Bustin et al. 2025 (MIQE 2.0) asks that Cq values are converted to efficiency-corrected
# target quantities before any averaging, normalisation or statistics; that efficiencies are
# reported with confidence intervals; that standard curves give prediction intervals and a
# dynamic range; that normalisation uses the geometric mean of validated reference genes; and
# that fold changes are computed from normalised quantities per sample, with statistics on the
# per-sample values. It strongly discourages the 2^-ddCq shortcut. This file implements that
# pipeline (after Hellemans et al. 2007, qbase) without Shiny, so it is fully unit-tested.
#
# Input: one row per well (the layout every instrument exports).
#   Sample, Group, Gene, Cq, Type (Unknown / NTC / NoRT / Standard / IRC / Positive), Quantity
#   (standards only), Run (plate). Cq may be blank or "Undetermined" (= no amplification).

QPCR_COLUMNS <- list(
  Sample   = c("sample", "sample name", "samplename", "sample_name", "sample id", "biological replicate", "name"),
  Group    = c("group", "condition", "treatment", "biological group", "biogroup", "biological set name", "biological set"),
  Gene     = c("gene", "target", "target name", "targetname", "detector", "detector name", "assay", "gene name", "gene symbol"),
  Cq       = c("cq", "ct", "cp", "c(t)", "crt", "cq value", "ct value", "c\u0442"),
  Type     = c("type", "task", "content", "sample type", "role", "well type"),
  Quantity = c("quantity", "qty", "starting quantity (sq)", "starting quantity", "sq", "copies", "concentration", "conc", "copy number"),
  Run      = c("run", "plate", "plate id", "run id", "run name", "plate name", "experiment"),
  Well     = c("well", "well position", "pos", "position")
)
QPCR_TYPES <- c("Unknown", "Standard", "NTC", "NoRT", "Negative", "Positive", "IRC")
QPCR_REF_HINTS <- c("ACTB", "GAPDH", "B2M", "HPRT1", "HPRT", "RPL13A", "RPLP0", "RPS18", "18S", "RN18S1", "TBP",
                    "YWHAZ", "UBC", "PPIA", "SDHA", "HMBS", "GUSB", "PGK1", "TUBB", "EF1A", "EEF1A1", "UBQ10",
                    "ACT2", "PP2A", "GUS", "16S", "GYRB", "RPOB", "REF", "HKG",
                    # bacteria (common housekeeping genes for RT-qPCR in E. coli, Klebsiella, Acinetobacter, Pseudomonas, ...)
                    "GAPA", "RECA", "RPOD", "RHO", "PROC", "FTSZ", "GMK", "IDNT", "RRSA", "16SRRNA", "RPSL", "GYRA")

gmean <- function(x) { x <- x[is.finite(x) & x > 0]; if (length(x)) exp(mean(log(x))) else NA_real_ }
sd_or_na <- function(x) if (sum(is.finite(x)) >= 2) stats::sd(x, na.rm = TRUE) else NA_real_

# Map instrument-specific types/contents (QuantStudio "Task", CFX "Content", ...) to Plotwise types.
qpcr_type <- function(x) {
  t <- tolower(trimws(as.character(x))); t[is.na(t) | t == ""] <- "unknown"
  out <- rep("Unknown", length(t))
  out[grepl("^(std|standard)", t)] <- "Standard"
  out[grepl("^(ntc|no.?template|blank|water|h2o)", t)] <- "NTC"
  out[grepl("^(nrt|no.?rt|-rt|minus.?rt|rt-|nort|nac|no.?amp)", t)] <- "NoRT"
  out[grepl("^(neg|negative)", t)] <- "Negative"
  out[grepl("^(pos|positive)", t)] <- "Positive"
  out[grepl("^(irc|inter.?run|calibrator)", t)] <- "IRC"
  out
}

# "Undetermined", "N/A", blanks, commas as decimal mark -> numeric Cq (NA = no amplification)
qpcr_cq <- function(x) {
  v <- suppressWarnings(as.numeric(gsub(",", ".", trimws(as.character(x)), fixed = TRUE)))
  v[!is.finite(v) | v <= 0] <- NA_real_
  v
}

# Group names from sample names that end in a replicate number: "E6_Parent_2" -> "E6_Parent",
# "Ctrl-rep3" -> "Ctrl", "WT 1" -> "WT". Returns NULL unless this gives at least two groups and
# merges some samples (otherwise the names do not follow that pattern).
qpcr_group_from_names <- function(x) {
  x <- trimws(as.character(x)); ok <- x != ""
  # a separator is required before the replicate number ("WT1" or strain "E6" are left alone)
  base <- sub("[ _.-]+(rep|bio|br|r)?[ _.-]*[0-9]+$", "", x, ignore.case = TRUE)
  if (!any(ok) || any(base[ok] == "") || any(base[ok] == x[ok])) return(NULL)
  if (length(unique(base[ok])) < 2 || length(unique(base[ok])) >= length(unique(x[ok]))) return(NULL)
  base
}

# Bio-Rad CFX plate setups sometimes have the gene typed as the Sample and the sample as the
# Biological Set Name, with the Target column left empty. Recognise that layout: the "sample"
# column then holds a handful of names, each measured in several biological sets.
qpcr_gene_in_sample_layout <- function(out) {
  if (is.null(out$Sample) || is.null(out$Group)) return(FALSE)
  g <- if (is.null(out$Gene)) rep("", length(out$Sample)) else trimws(as.character(out$Gene))
  if (any(!is.na(g) & g != "")) return(FALSE)
  sm <- trimws(as.character(out$Sample)); gr <- trimws(as.character(out$Group))
  keep <- !is.na(sm) & sm != "" & !is.na(gr) & gr != ""
  if (sum(keep) < 4) return(FALSE)
  per <- tapply(gr[keep], sm[keep], function(v) length(unique(v)))
  length(per) >= 2 && all(per >= 2)
}

# Rename recognised instrument columns to the standard names; fill optional ones.
# Layout repairs are described in attr(result, "layout_notes").
qpcr_standardise <- function(d) {
  d <- as.data.frame(d, check.names = FALSE, stringsAsFactors = FALSE)
  low <- tolower(trimws(names(d)))
  out <- list(); notes <- character()
  for (std in names(QPCR_COLUMNS)) {
    hit <- which(low %in% QPCR_COLUMNS[[std]])
    if (length(hit)) out[[std]] <- d[[hit[1]]]
  }
  if (qpcr_gene_in_sample_layout(out)) {
    bio <- trimws(as.character(out$Group)); bio[is.na(bio)] <- ""
    out$Gene <- out$Sample; out$Sample <- bio
    grp <- qpcr_group_from_names(bio[bio != ""])
    out$Group <- bio; if (!is.null(grp)) out$Group[bio != ""] <- grp
    notes <- c(notes, sprintf("The Target column was empty and the Sample column held gene names, so genes were read from Sample and samples from Biological Set Name%s.",
                              if (is.null(grp)) ". Add a Group column for the conditions to compare"
                              else sprintf("; groups were taken from the sample names without their replicate number (%s)",
                                           paste(utils::head(unique(sprintf("%s \u2192 %s", bio[bio != ""], grp)), 3), collapse = ", "))))
  }
  miss <- setdiff(c("Sample", "Gene", "Cq"), names(out))
  if (length(miss)) stop(sprintf("Missing column(s): %s. A qPCR table needs at least Sample, Gene and Cq (one row per well).",
                                 paste(miss, collapse = ", ")), call. = FALSE)
  n <- length(out$Sample)
  chr <- function(v) { v <- trimws(as.character(v)); v[is.na(v)] <- ""; v }
  res <- data.frame(
    Well = if (is.null(out$Well)) as.character(seq_len(n)) else chr(out$Well),
    Run = if (is.null(out$Run)) rep("1", n) else { r <- chr(out$Run); r[r == ""] <- "1"; r },
    Sample = chr(out$Sample), Group = if (is.null(out$Group)) rep("", n) else chr(out$Group),
    Gene = chr(out$Gene), Type = if (is.null(out$Type)) rep("Unknown", n) else qpcr_type(out$Type),
    Cq = qpcr_cq(out$Cq),
    Quantity = if (is.null(out$Quantity)) rep(NA_real_, n) else suppressWarnings(as.numeric(gsub(",", ".", chr(out$Quantity), fixed = TRUE))),
    stringsAsFactors = FALSE)
  # a group column that only repeats the sample names (one sample per group): use the replicate-number pattern instead
  u <- res$Type == "Unknown" & res$Sample != ""
  if (any(u) && all(res$Group[u] == res$Sample[u] | res$Group[u] == "")) {
    grp <- qpcr_group_from_names(res$Sample[u])
    if (!is.null(grp)) { res$Group[u] <- grp; notes <- c(notes, "There was no usable Group column (each group held a single sample name, or none), so groups were taken from the sample names without their replicate number.") }
  }
  res <- res[res$Gene != "" & (res$Sample != "" | res$Type %in% c("NTC", "NoRT", "Negative", "Standard")), , drop = FALSE]
  rownames(res) <- NULL
  if (length(notes)) attr(res, "layout_notes") <- notes
  res
}

# Plain description of the replicate structure, for the panel next to the "same sample name" choice.
# Returns list(text, n_bio (named, per group), wells (median wells per sample and gene), warn).
qpcr_replicate_summary <- function(d) {
  u <- d[d$Type == "Unknown" & d$Group != "" & d$Sample != "", , drop = FALSE]
  if (!nrow(u)) return(NULL)
  nb <- tapply(u$Sample, u$Group, function(x) length(unique(x)))
  w <- stats::median(table(paste(u$Run, u$Sample, u$Gene)))
  ex <- utils::head(unique(u$Sample[u$Group == names(nb)[1]]), 3)
  txt <- sprintf("Found %d groups with %s biological sample(s) each (e.g. %s), each measured in %s well(s) per gene.",
                 length(nb), paste(unique(range(nb)), collapse = "\u2013"), paste(ex, collapse = ", "), format(w))
  list(text = txt, n_bio = nb, wells = w, multi_sample = all(nb >= 2))
}

# Wells that share a sample name, read as separate biological samples instead of technical
# replicates: the k-th well (in well order) of a sample becomes replicate k of that sample,
# for every gene, so "parent" becomes "parent #1", "parent #2", ... This assumes the same plate
# layout for every gene (replicate k of each gene comes from the same culture / cDNA).
qpcr_wells_as_bio <- function(d) {
  u <- d$Type == "Unknown" & d$Sample != ""
  if (!any(u)) return(d)
  wk <- function(w) { r <- toupper(sub("^([A-Za-z]+).*$", "\\1", w)); c <- suppressWarnings(as.integer(sub("^[A-Za-z]+0*", "", w)))
    if (all(grepl("^[A-Za-z]+[0-9]+$", w))) order(r, c) else seq_along(w) }
  idx <- integer(nrow(d))
  for (k in split(which(u), paste(d$Run[u], d$Sample[u], d$Gene[u], sep = "\r"))) idx[k[wk(d$Well[k])]] <- seq_along(k)
  d$Sample[u] <- sprintf("%s #%d", d$Sample[u], idx[u])
  d
}

# Is it unclear whether wells are technical or biological replicates? (every group has a single
# sample name, with several wells per sample and gene)
qpcr_replicates_ambiguous <- function(d) {
  u <- d[d$Type == "Unknown" & d$Group != "", ]
  if (!nrow(u)) return(FALSE)
  nb <- tapply(u$Sample, u$Group, function(x) length(unique(x)))
  all(nb == 1) && stats::median(table(paste(u$Run, u$Sample, u$Gene))) >= 2
}

# Problems that stop the analysis (errors) or deserve a look (notes), before running.
qpcr_validate <- function(d) {
  err <- character(); note <- character()
  u <- d[d$Type == "Unknown", ]
  if (!nrow(u)) err <- c(err, "No sample wells found. Mark sample wells as Type 'Unknown' (or leave Type blank).")
  if (nrow(u) && all(u$Group == "")) err <- c(err, "Add a Group column (e.g. Control, Treated) so groups can be compared.")
  if (nrow(u) && any(u$Group == "")) note <- c(note, sprintf("%d sample well(s) have no Group and are left out.", sum(u$Group == "")))
  if (nrow(u) && length(unique(u$Gene)) < 2) err <- c(err, "Only one gene found. Relative quantification needs a target gene and at least one reference gene.")
  g <- tapply(u$Group, u$Sample, function(x) length(unique(x[x != ""])))
  if (any(g > 1, na.rm = TRUE)) err <- c(err, sprintf("Sample(s) %s appear in more than one group. Each biological sample needs one group.",
                                                      paste(utils::head(names(g)[g > 1], 5), collapse = ", ")))
  if (nrow(u) && all(is.na(u$Cq))) err <- c(err, "No Cq values could be read in the sample wells.")
  # control genes that match no sample gene, e.g. "pemI" (capital i) vs "peml" (lower-case L)
  ctl <- unique(d$Gene[d$Type %in% c("NTC", "NoRT", "Negative") & d$Gene != ""]); sg <- unique(u$Gene)
  odd <- setdiff(ctl, sg)
  if (length(odd) && length(sg)) {
    canon <- function(x) gsub("[il1|]", "l", gsub("[o0]", "o", tolower(x)))
    sug <- vapply(odd, function(g) { m <- sg[canon(sg) == canon(g)]; if (length(m)) sprintf("'%s' (did you mean '%s'?)", g, m[1]) else sprintf("'%s'", g) }, "")
    note <- c(note, sprintf("Control well gene name(s) %s match no sample gene, so those controls are not used. Check the spelling (capital I and lower-case l look alike).", paste(sug, collapse = ", ")))
  }
  st <- d[d$Type == "Standard", ]
  if (nrow(st) && any(!is.finite(st$Quantity) | st$Quantity <= 0))
    note <- c(note, "Some standard wells have no positive Quantity and are ignored.")
  list(errors = err, notes = note)
}

# Standard curves ------------------------------------------------------------------------
# Fit Cq ~ log10(quantity) for one gene's dilution series. Efficiency E = 10^(-1/slope),
# %E = 100 (E - 1) (MIQE 2.0, PCR efficiency); 95% CI from the slope CI. Per-level detection
# rate and CV of back-calculated quantities give provisional LOD and LLOQ (Forootan 2017:
# LOD = lowest level detected in >= 95% of replicates; LOQ = lowest level with CV <= 35%).
# With in_range = TRUE the efficiency is refitted on the quantifiable (linear) range only,
# as MIQE 2.0 asks ("limited to those within the linear range between the LLOQ and ULOQ").
qpcr_curve <- function(s, in_range = TRUE, cv_max = 0.35, conf = 0.95) {
  s <- s[is.finite(s$Quantity) & s$Quantity > 0, , drop = FALSE]
  lev <- sort(unique(s$Quantity))
  det <- s[is.finite(s$Cq), , drop = FALSE]
  if (length(unique(det$Quantity)) < 3) return(NULL)
  per <- do.call(rbind, lapply(lev, function(q) { cq <- s$Cq[s$Quantity == q]
    data.frame(Quantity = q, n = length(cq), detected = sum(is.finite(cq)),
               mean_cq = if (any(is.finite(cq))) mean(cq, na.rm = TRUE) else NA_real_, sd_cq = sd_or_na(cq)) }))
  per$det_rate <- per$detected / per$n
  f0 <- stats::lm(Cq ~ log10(Quantity), det)
  b0 <- unname(stats::coef(f0)[1]); m0 <- unname(stats::coef(f0)[2])
  per$cv <- vapply(lev, function(q) { cq <- s$Cq[s$Quantity == q & is.finite(s$Cq)]
    if (length(cq) < 2 || !is.finite(m0) || m0 == 0) return(NA_real_)
    qq <- 10^((cq - b0) / m0); stats::sd(qq) / mean(qq) }, 0)
  per$quantifiable <- per$det_rate == 1 & !is.na(per$cv) & per$cv <= cv_max
  # quantifiable range: the contiguous block of good levels starting from the highest good one
  o <- order(per$Quantity, decreasing = TRUE); ok <- per$quantifiable[o]; rng <- integer()
  if (any(ok)) { i <- which(ok)[1]; while (i <= length(ok) && ok[i]) { rng <- c(rng, o[i]); i <- i + 1 } }
  lloq <- if (length(rng)) min(per$Quantity[rng]) else NA_real_
  uloq <- if (length(rng)) max(per$Quantity[rng]) else NA_real_
  lod <- if (any(per$det_rate >= 0.95)) min(per$Quantity[per$det_rate >= 0.95]) else NA_real_
  used <- if (in_range && length(rng) >= 3) per$Quantity[rng] else unique(det$Quantity)
  per$used <- per$Quantity %in% used
  fd <- det[det$Quantity %in% used, , drop = FALSE]
  f <- stats::lm(Cq ~ log10(Quantity), fd)
  sm <- suppressWarnings(summary(f)); co <- sm$coefficients
  m <- co[2, 1]; se <- co[2, 2]; b <- co[1, 1]; df <- f$df.residual
  tq <- if (df > 0) stats::qt(1 - (1 - conf) / 2, df) else NA_real_
  E <- 10^(-1 / m); mci <- m + c(-1, 1) * tq * se
  Eci <- sort(10^(-1 / mci))
  x <- log10(fd$Quantity)
  list(fit = f, data = fd, all = s, levels = per, slope = m, slope_se = se, intercept = b, df = df,
       r2 = sm$r.squared, sigma = sm$sigma, E = E, E_lo = Eci[1], E_hi = Eci[2],
       pct = 100 * (E - 1), pct_lo = 100 * (Eci[1] - 1), pct_hi = 100 * (Eci[2] - 1),
       n_points = nrow(fd), n_levels = length(used), orders = log10(max(used) / min(used)),
       min_reps = min(table(fd$Quantity)), xbar = mean(x), Sxx = sum((x - mean(x))^2), ybar = mean(fd$Cq),
       lod = lod, lloq = lloq, uloq = uloq, range_fit = in_range && length(rng) >= 3, conf = conf)
}

# Quantity (and prediction interval) for a mean Cq of k replicate wells, by inverse
# prediction from the standard curve (Draper & Smith 1998, ch. 3.2). The PI accounts for
# scatter of individual measurements, so it is the right measure of precision for a
# reported quantity (MIQE 2.0).
qpcr_interp <- function(cv, cq, k = 1) {
  x0 <- (cq - cv$intercept) / cv$slope
  se <- (cv$sigma / abs(cv$slope)) * sqrt(1 / k + 1 / cv$n_points + (cq - cv$ybar)^2 / (cv$slope^2 * cv$Sxx))
  tq <- stats::qt(1 - (1 - cv$conf) / 2, cv$df)
  data.frame(quantity = 10^x0, pi_lo = 10^(x0 - tq * se), pi_hi = 10^(x0 + tq * se))
}

# Confidence and prediction bands for the standard-curve plot
qpcr_curve_bands <- function(cv, n = 60) {
  xs <- seq(min(log10(cv$all$Quantity)), max(log10(cv$all$Quantity)), length.out = n)
  nd <- data.frame(Quantity = 10^xs)
  ci <- stats::predict(cv$fit, nd, interval = "confidence", level = cv$conf)
  pi <- stats::predict(cv$fit, nd, interval = "prediction", level = cv$conf)
  data.frame(Quantity = nd$Quantity, fit = ci[, 1], ci_lo = ci[, 2], ci_hi = ci[, 3], pi_lo = pi[, 2], pi_hi = pi[, 3])
}

# Reference genes ------------------------------------------------------------------------
# geNorm M (Vandesompele et al. 2002): for each reference gene, the mean SD of its log2
# ratios with every other reference gene. L = samples x genes matrix of log2 quantities.
genorm_m <- function(L) {
  k <- ncol(L); V <- matrix(NA_real_, k, k, dimnames = list(colnames(L), colnames(L)))
  for (j in seq_len(k)) for (i in seq_len(k)) if (i != j) V[j, i] <- stats::sd(L[, j] - L[, i])
  rowMeans(V, na.rm = TRUE)
}

# geNorm stepwise ranking (least stable removed first) and pairwise variation V n/n+1
genorm_rank <- function(L) {
  genes <- colnames(L); removed <- character(); steps <- list()
  cur <- L
  while (ncol(cur) > 2) {
    M <- genorm_m(cur); w <- names(which.max(M))
    steps[[length(steps) + 1]] <- M
    removed <- c(w, removed); cur <- cur[, colnames(cur) != w, drop = FALSE]
  }
  M2 <- genorm_m(cur); steps[[length(steps) + 1]] <- M2
  ranking <- c(names(sort(M2)), removed)          # most stable first
  V <- if (length(genes) >= 3) vapply(2:(length(genes) - 1), function(n)
    stats::sd(rowMeans(L[, ranking[1:n], drop = FALSE]) - rowMeans(L[, ranking[1:(n + 1)], drop = FALSE])), 0) else numeric()
  names(V) <- if (length(V)) sprintf("V%d/%d", 2:(length(genes) - 1), 3:length(genes)) else character()
  list(ranking = ranking, V = V, M_all = genorm_m(L))
}

# Main analysis --------------------------------------------------------------------------
QPCR_DEFAULTS <- list(refs = NULL, control = NULL, compare = "control", eff = NULL, in_range = TRUE,
                      rep_sd = 0.5, neg_gap = 5, irc = TRUE, alpha = 0.05, conf = 0.95)

qpcr_guess_refs <- function(genes) {
  hit <- genes[toupper(gsub("[^A-Za-z0-9]", "", genes)) %in% gsub("[^A-Z0-9]", "", QPCR_REF_HINTS)]
  if (length(hit)) hit else character()
}

qpcr_note <- function(level, text) data.frame(level = level, text = text, stringsAsFactors = FALSE)

# Run the whole MIQE 2.0 pipeline. d = standardised well table (qpcr_standardise()).
run_qpcr <- function(d, opts = list()) {
  o <- utils::modifyList(QPCR_DEFAULTS, opts[!vapply(opts, is.null, TRUE)])
  v <- qpcr_validate(d)
  if (length(v$errors)) stop(paste(v$errors, collapse = " "), call. = FALSE)
  notes <- if (length(v$notes)) qpcr_note("info", v$notes) else qpcr_note(character(), character())
  add <- function(level, text) notes <<- rbind(notes, qpcr_note(level, text))

  u_all <- d[d$Type == "Unknown" & d$Group != "", , drop = FALSE]
  genes <- unique(u_all$Gene)
  refs <- intersect(o$refs %||% qpcr_guess_refs(genes), genes)
  targets <- setdiff(genes, refs)
  groups <- unique(u_all$Group)
  control <- if (!is.null(o$control) && o$control %in% groups) o$control else groups[1]
  groups <- c(control, setdiff(groups, control))
  if (!length(targets)) stop("Every gene is marked as a reference gene. Leave at least one target gene unticked.", call. = FALSE)

  # ---- 1. standard curves and efficiencies --------------------------------------------
  curves <- list()
  for (g in unique(d$Gene[d$Type == "Standard"])) {
    cv <- tryCatch(qpcr_curve(d[d$Type == "Standard" & d$Gene == g, ], o$in_range, conf = o$conf), error = function(e) NULL)
    if (!is.null(cv)) curves[[g]] <- cv
  }
  eff <- do.call(rbind, lapply(genes, function(g) {
    cv <- curves[[g]]; man <- o$eff[[g]]
    if (!is.null(man) && is.finite(as.numeric(man))) {
      pct <- as.numeric(man); src <- if (!is.null(cv) && abs(pct - cv$pct) < 1e-6) "Standard curve" else "Entered by you"
    } else if (!is.null(cv)) { pct <- cv$pct; src <- "Standard curve" }
    else { pct <- 100; src <- "Assumed (100%)" }
    data.frame(Gene = g, Role = if (g %in% refs) "Reference" else "Target", Efficiency = pct,
               E = 1 + pct / 100, CI_lo = if (!is.null(cv) && src == "Standard curve") cv$pct_lo else NA_real_,
               CI_hi = if (!is.null(cv) && src == "Standard curve") cv$pct_hi else NA_real_,
               R2 = cv$r2 %||% NA_real_, Slope = cv$slope %||% NA_real_, Levels = cv$n_levels %||% NA_integer_,
               Orders = cv$orders %||% NA_real_, Source = src, stringsAsFactors = FALSE)
  }))
  for (i in seq_len(nrow(eff))) {
    e <- eff[i, ]; cv <- curves[[e$Gene]]
    if (!is.null(cv)) {
      if (cv$pct > 110) add("warning", sprintf("%s: efficiency %.1f%% (slope %.2f) is above 110%%. Slopes below -3.32 usually mean pipetting errors in the dilution series or inhibition in the concentrated standards (MIQE 2.0).", e$Gene, cv$pct, cv$slope))
      if (cv$pct < 90) add("warning", sprintf("%s: efficiency %.1f%% is below 90%%. Consider re-optimising primers, annealing temperature or Mg2+ concentration.", e$Gene, cv$pct))
      if (cv$orders < 4) add("info", sprintf("%s: the standard curve spans %.1f orders of magnitude; MIQE 2.0 recommends 4 to 5.", e$Gene, cv$orders))
      if (cv$min_reps < 3) add("info", sprintf("%s: some dilution levels have fewer than 3 replicate wells; MIQE 2.0 recommends at least 3.", e$Gene))
      if (cv$r2 < 0.98) add("warning", sprintf("%s: standard curve R\u00b2 = %.3f (below 0.98).", e$Gene, cv$r2))
    }
  }
  Emap <- stats::setNames(eff$E, eff$Gene)
  assumed <- eff$Gene[eff$Source == "Assumed (100%)"]
  if (length(assumed)) add("warning", sprintf("%s: no standard curve or entered efficiency, so 100%% efficiency was assumed%s. MIQE 2.0 asks for measured efficiencies; if you have them from a validation run or the literature, enter them under 'PCR efficiencies'.",
    if (length(assumed) == length(genes)) "No gene" else paste(assumed, collapse = ", "), if (length(assumed) == length(genes)) " for every gene (2^\u2212\u0394\u0394Cq method)" else ""))

  # ---- 2. controls ------------------------------------------------------------------------
  negs <- d[d$Type %in% c("NTC", "NoRT", "Negative"), , drop = FALSE]
  controls <- if (nrow(negs)) do.call(rbind, lapply(split(negs, list(negs$Gene, negs$Type), drop = TRUE), function(x)
    data.frame(Gene = x$Gene[1], Control = x$Type[1], Wells = nrow(x), Amplified = sum(is.finite(x$Cq)),
               `Lowest Cq` = if (any(is.finite(x$Cq))) min(x$Cq, na.rm = TRUE) else NA_real_, check.names = FALSE))) else NULL
  if (!is.null(controls)) { controls <- controls[order(controls$Gene, controls$Control), ]; rownames(controls) <- NULL }
  neg_min <- vapply(genes, function(g) { x <- negs$Cq[negs$Gene == g]; if (any(is.finite(x))) min(x, na.rm = TRUE) else Inf }, 0)
  no_ntc <- setdiff(genes, negs$Gene[negs$Type == "NTC"])
  if (length(no_ntc)) add("warning", sprintf("No no-template control (NTC) found for %s. MIQE 2.0 lists NTCs as indispensable.", paste(no_ntc, collapse = ", ")))
  if (!any(negs$Type == "NoRT")) add("info", "No no-RT controls found. For RNA work MIQE 2.0 asks for a no-RT control when a sample type is first validated, to rule out genomic DNA.")
  amp <- if (is.null(controls)) NULL else controls[controls$Amplified > 0, ]
  if (!is.null(amp) && nrow(amp)) for (i in seq_len(nrow(amp)))
    add("warning", sprintf("%s: %d of %d %s well(s) amplified (lowest Cq %.1f). %s",
                           amp$Gene[i], amp$Amplified[i], amp$Wells[i], amp$Control[i], amp$`Lowest Cq`[i],
                           if (amp$Control[i] == "NoRT") "This suggests genomic DNA in the RNA; check that no sample is within 5 cycles of it, use intron-spanning primers or DNase treatment."
                           else "Check the melt curve for primer-dimers, and the reagents for contamination."))

  # ---- 3. technical replicates -> efficiency-corrected quantities -------------------------
  w <- d[d$Type %in% c("Unknown", "IRC") & d$Sample != "", , drop = FALSE]
  w <- w[!(w$Type == "Unknown" & w$Group == ""), , drop = FALSE]
  w$Q <- Emap[w$Gene]^(-w$Cq)          # quantity in fluorescence units relative to the threshold
  key <- paste(w$Type, w$Run, w$Sample, w$Gene, sep = "\r")
  reps <- do.call(rbind, lapply(split(w, factor(key, levels = unique(key))), function(x)
    data.frame(Type = x$Type[1], Run = x$Run[1], Sample = x$Sample[1], Group = x$Group[1], Gene = x$Gene[1],
               Wells = nrow(x), Detected = sum(is.finite(x$Cq)),
               `Mean Cq` = if (any(is.finite(x$Cq))) mean(x$Cq, na.rm = TRUE) else NA_real_,
               `SD Cq` = sd_or_na(x$Cq), Q = if (any(is.finite(x$Q))) mean(x$Q, na.rm = TRUE) else NA_real_,
               check.names = FALSE, stringsAsFactors = FALSE)))
  rownames(reps) <- NULL
  reps$Flag <- ""
  hi_sd <- is.finite(reps$`SD Cq`) & reps$`SD Cq` > o$rep_sd
  reps$Flag[hi_sd] <- sprintf("Replicate SD %.2f > %.2f cycles", reps$`SD Cq`[hi_sd], o$rep_sd)
  part <- reps$Detected > 0 & reps$Detected < reps$Wells
  reps$Flag[part] <- trimws(paste(reps$Flag[part], sprintf("Only %d of %d wells amplified", reps$Detected[part], reps$Wells[part]), sep = "; "), whitespace = "[; ]")
  near <- reps$Type == "Unknown" & is.finite(reps$`Mean Cq`) & reps$`Mean Cq` > neg_min[reps$Gene] - o$neg_gap
  reps$Flag[near] <- trimws(paste(reps$Flag[near], sprintf("Within %g cycles of a negative control", o$neg_gap), sep = "; "), whitespace = "[; ]")
  if (any(hi_sd)) add("info", sprintf("%d sample/gene combination(s) have technical replicates more than %.2f cycles apart (see Quality control). Check those wells for pipetting errors before excluding anything.", sum(hi_sd), o$rep_sd))
  if (any(near)) add("warning", sprintf("%d sample/gene result(s) are within %g cycles of a negative control. MIQE 2.0: a sample should be considered positive only if its Cq is at least 5 cycles earlier than the negative control.", sum(near), o$neg_gap))

  # ---- 4. inter-run calibration ------------------------------------------------------------
  irc_tab <- NULL; cf_tab <- NULL
  reps$CF <- 1
  runs_by_gene <- tapply(reps$Run[reps$Type == "Unknown"], reps$Gene[reps$Type == "Unknown"], function(r) unique(r), simplify = FALSE)
  multi <- names(runs_by_gene)[lengths(runs_by_gene) > 1]
  if (length(multi)) {
    irc <- reps[reps$Type == "IRC" & is.finite(reps$Q), , drop = FALSE]
    if (!nrow(irc)) add("warning", sprintf("Samples of %s were run on %d plates without inter-run calibrators (IRC). Run-to-run differences then add to the group differences. Include the same calibrator sample on every plate (Hellemans 2007).",
                                          paste(multi, collapse = ", "), max(lengths(runs_by_gene))))
    else for (g in multi) {
      rr <- runs_by_gene[[g]]; x <- irc[irc$Gene == g, ]
      common <- names(which(tapply(x$Run, x$Sample, function(r) all(rr %in% r))))
      if (!length(common)) { add("warning", sprintf("%s: no inter-run calibrator was measured on every plate, so plates could not be calibrated for this gene.", g)); next }
      x <- x[x$Sample %in% common & x$Run %in% rr, ]
      x$ratio <- x$Q / stats::ave(x$Q, x$Sample, FUN = gmean)
      cf <- tapply(x$ratio, x$Run, gmean)
      cf_tab <- rbind(cf_tab, data.frame(Gene = g, Run = names(cf), `Calibration factor` = as.numeric(cf), `Shift (cycles)` = log(as.numeric(cf)) / log(Emap[[g]]) * -1, check.names = FALSE))
      irc_tab <- rbind(irc_tab, do.call(rbind, lapply(split(x, x$Sample), function(s)
        data.frame(Gene = g, Calibrator = s$Sample[1], Plates = nrow(s), `SD of Cq between plates` = sd_or_na(s$`Mean Cq`),
                   `CV of quantity between plates (%)` = 100 * stats::sd(s$Q) / mean(s$Q), check.names = FALSE, row.names = NULL))))
      sel <- reps$Gene == g & reps$Run %in% names(cf)
      reps$CF[sel] <- cf[reps$Run[sel]]
    }
  }
  reps$Qcal <- reps$Q / reps$CF

  # ---- 5. normalisation (geometric mean of reference genes) ------------------------------
  sam <- reps[reps$Type == "Unknown", , drop = FALSE]
  Qs <- tapply(sam$Qcal, list(sam$Sample, sam$Gene), function(q) mean(q, na.rm = TRUE))
  Qs[is.nan(Qs)] <- NA
  smeta <- unique(sam[, c("Sample", "Group")])
  smeta <- smeta[match(rownames(Qs), smeta$Sample), ]
  ref_info <- NULL; nf_test <- NULL; ref_shift <- NULL
  if (length(refs) == 0) {
    add("danger", "No reference gene selected, so quantities are not normalised. Differences in RNA input or RT yield will then look like expression changes. MIQE 2.0 recommends normalising to validated reference genes.")
    NF <- rep(1, nrow(Qs))
  } else {
    R <- Qs[, refs, drop = FALSE]
    NF <- apply(R, 1, function(r) if (any(!is.finite(r))) NA_real_ else gmean(r))
    if (any(is.na(NF))) add("warning", sprintf("Sample(s) %s lack a value for a reference gene and are left out.", paste(utils::head(rownames(Qs)[is.na(NF)], 6), collapse = ", ")))
    if (length(refs) == 1) add("warning", sprintf("Only one reference gene (%s). Its stability cannot be checked from the data; MIQE 2.0 asks you to justify the choice and number of reference genes, and Vandesompele et al. (2002) recommend at least two to three validated genes.", refs))
    ok <- stats::complete.cases(R)
    if (length(refs) >= 2 && sum(ok) >= 3) {
      L <- log2(R[ok, , drop = FALSE])
      gr <- genorm_rank(L)
      nrq_ref <- R[ok, , drop = FALSE] / NF[ok]
      cvs <- apply(nrq_ref, 2, function(x) stats::sd(x) / mean(x))
      ref_info <- list(table = data.frame(Gene = refs, `geNorm M` = gr$M_all[refs], `CV of normalised quantity` = cvs[refs],
                                          `Mean Cq` = vapply(refs, function(g) mean(sam$`Mean Cq`[sam$Gene == g], na.rm = TRUE), 0),
                                          check.names = FALSE, row.names = NULL),
                       ranking = gr$ranking, V = gr$V, n = sum(ok))
      worstM <- max(gr$M_all); worstCV <- max(cvs)
      if (worstM > 1 || worstCV > 0.5) add("warning", sprintf("Reference genes are not stable together (highest geNorm M = %.2f, CV = %.2f; acceptable: M < 1 and CV < 0.5 for heterogeneous samples, M < 0.5 and CV < 0.25 for similar samples). Consider dropping %s.", worstM, worstCV, utils::tail(gr$ranking, 1)))
      else if (worstM > 0.5 || worstCV > 0.25) add("info", sprintf("Reference gene stability is acceptable for heterogeneous samples (highest M = %.2f, CV = %.2f) but above the stricter limits for similar samples (M < 0.5, CV < 0.25).", worstM, worstCV))
    }
    if (length(refs) >= 2 && sum(ok) >= 3 && sum(ok) < 6)
      add("info", sprintf("Reference stability (geNorm M, CV) rests on only %d samples, so it is imprecise; see also how much the reference genes shift between groups.", sum(ok)))
    # descriptive check, possible even with one sample per group: how far do the reference genes move?
    refCq_grp <- sapply(refs, function(g) tapply(sam$`Mean Cq`[sam$Gene == g], factor(sam$Group[sam$Gene == g], levels = groups), mean, na.rm = TRUE))
    refCq_grp <- matrix(refCq_grp, nrow = length(groups), dimnames = list(groups, refs))
    shift <- apply(refCq_grp, 2, function(x) diff(range(x, na.rm = TRUE)))
    nf_grp <- tapply(log2(NF), factor(smeta$Group, levels = groups), mean, na.rm = TRUE)
    ref_shift <- list(cq = refCq_grp, shift = shift, nf_fold = 2^(max(nf_grp, na.rm = TRUE) - min(nf_grp, na.rm = TRUE)),
                      nf_rel = 2^(nf_grp - nf_grp[[control]]))
    n_per <- table(factor(smeta$Group, levels = groups))
    if (any(n_per < 2) && any(shift > 1, na.rm = TRUE)) add("warning", sprintf("Reference gene Cq differs between groups by up to %s cycles (%s); the normalisation factor differs up to %.1f-fold (%s). If the same amount of RNA went into every RT, the reference genes respond to the treatment and the fold changes of the targets are biased by that factor; if input differed, normalisation corrects it. MIQE 2.0: validate reference genes for each experimental condition.%s",
      formatC(max(shift, na.rm = TRUE), format = "f", digits = 1), paste(sprintf("%s %s", names(shift), formatC(shift, format = "f", digits = 1)), collapse = ", "),
      ref_shift$nf_fold, paste(sprintf("%s %.2f\u00D7", names(ref_shift$nf_rel), ref_shift$nf_rel), collapse = ", "),
      " With one sample per group this cannot be tested; with 2+ biological replicates per group Plotwise tests the normalisation factor instead."))
    # does the normalisation factor itself change with the treatment?
    nf_df <- data.frame(y = log2(NF), g = factor(smeta$Group, levels = groups))[is.finite(log2(NF)), ]
    nf_df$g <- droplevels(nf_df$g); tb <- table(nf_df$g)
    if (length(tb) >= 2 && all(tb >= 2)) {
      a <- suppressWarnings(stats::anova(stats::lm(y ~ g, nf_df)))
      gm <- tapply(nf_df$y, nf_df$g, mean)
      nf_test <- list(p = a$`Pr(>F)`[1], F = a$`F value`[1], df1 = a$Df[1], df2 = a$Df[2],
                      fold = 2^(max(gm, na.rm = TRUE) - min(gm, na.rm = TRUE)))
      if (isTRUE(nf_test$p < o$alpha)) add("warning", sprintf("The normalisation factor differs between groups (one-way ANOVA %s; up to %.2f-fold). The reference genes may respond to the treatment, or RNA input differed between groups. Validate the reference genes for this experiment.", paste("p", p_eq(nf_test$p)), nf_test$fold))
    }
  }
  NRQ <- Qs / NF
  # scale so the control group's geometric mean is 1 for every gene (relative to control)
  ctrl_rows <- smeta$Group == control
  for (g in colnames(NRQ)) { s <- gmean(NRQ[ctrl_rows, g]); if (is.finite(s)) NRQ[, g] <- NRQ[, g] / s }
  long <- do.call(rbind, lapply(colnames(NRQ), function(g) data.frame(Sample = rownames(NRQ), Group = smeta$Group, Gene = g,
    NRQ = NRQ[, g], log2NRQ = log2(NRQ[, g]), stringsAsFactors = FALSE)))
  long$Group <- factor(long$Group, levels = groups)
  long$Role <- ifelse(long$Gene %in% refs, "Reference", "Target")
  # Cq on the same footing (after plate calibration), and delta-Cq = Cq(target) - mean Cq(references):
  # the per-sample values to report when efficiencies are assumed (2^-ddCq presentation)
  CqEq <- vapply(colnames(Qs), function(g) -log(Qs[, g]) / log(Emap[[g]]), numeric(nrow(Qs)))
  CqEq <- matrix(CqEq, nrow(Qs), dimnames = dimnames(Qs))
  refCq <- if (length(refs)) rowMeans(CqEq[, refs, drop = FALSE]) else rep(NA_real_, nrow(Qs))
  long$Cq <- CqEq[cbind(match(long$Sample, rownames(Qs)), match(long$Gene, colnames(Qs)))]
  long$dCq <- ifelse(long$Role == "Target", long$Cq - refCq[match(long$Sample, rownames(Qs))], NA_real_)
  rownames(long) <- NULL
  nd <- long[long$Role == "Target" & !is.finite(long$NRQ) & is.finite(NF[match(long$Sample, rownames(Qs))]), ]
  if (nrow(nd)) add("warning", sprintf("%d sample/target combination(s) had no amplification (%s) and are left out of the statistics. If the target is truly absent, report it as 'not detected' rather than dropping it silently.",
                                     nrow(nd), paste(utils::head(unique(paste(nd$Sample, nd$Gene)), 4), collapse = ", ")))

  # ---- 6. statistics on log2 NRQ (one value per biological replicate) --------------------
  stats_tab <- NULL; summ <- NULL
  for (g in targets) {
    x <- long[long$Gene == g & is.finite(long$log2NRQ), ]
    x$Group <- droplevels(x$Group)
    n <- table(x$Group)
    summ <- rbind(summ, do.call(rbind, lapply(levels(x$Group), function(gr) { y <- x$log2NRQ[x$Group == gr]
      ci <- if (length(y) >= 2) mean(y) + c(-1, 1) * stats::qt(1 - (1 - o$conf) / 2, length(y) - 1) * stats::sd(y) / sqrt(length(y)) else c(NA, NA)
      sdv <- sd_or_na(y)
      data.frame(Gene = g, Group = gr, n = length(y), `Mean log2 NRQ` = mean(y), `SD log2 NRQ` = sdv,
                 `Relative expression` = 2^mean(y), CI_lo = 2^ci[1], CI_hi = 2^ci[2], SD_lo = 2^(mean(y) - sdv), SD_hi = 2^(mean(y) + sdv), check.names = FALSE) })))
    if (!(control %in% names(n)) || n[[control]] < 1 || length(n) < 2) next
    lv <- levels(x$Group)
    if (length(lv) == 2) {
      other <- setdiff(lv, control)
      a <- x$log2NRQ[x$Group == other]; b <- x$log2NRQ[x$Group == control]
      tt <- if (length(a) >= 2 && length(b) >= 2) tryCatch(stats::t.test(a, b, conf.level = o$conf), error = function(e) NULL) else NULL
      if (!is.null(tt)) {
        stats_tab <- rbind(stats_tab, data.frame(Gene = g, Comparison = sprintf("%s vs %s", other, control), n1 = length(a), n2 = length(b),
          log2FC = mean(a) - mean(b), FC = 2^(mean(a) - mean(b)), FC_lo = 2^tt$conf.int[1], FC_hi = 2^tt$conf.int[2],
          Test = "Welch t test", Statistic = sprintf("t(%.1f) = %.2f", tt$parameter, tt$statistic), p = tt$p.value, stringsAsFactors = FALSE))
      } else stats_tab <- rbind(stats_tab, data.frame(Gene = g, Comparison = sprintf("%s vs %s", other, control), n1 = length(a), n2 = length(b),
          log2FC = mean(a) - mean(b), FC = 2^(mean(a) - mean(b)), FC_lo = NA, FC_hi = NA, Test = "Descriptive only (fewer than 2 replicates in a group)", Statistic = "", p = NA, stringsAsFactors = FALSE))
    } else if (nrow(x) <= length(lv)) {
      mc <- mean(x$log2NRQ[x$Group == control])
      for (gr in setdiff(lv, control)) { a <- x$log2NRQ[x$Group == gr]
        stats_tab <- rbind(stats_tab, data.frame(Gene = g, Comparison = sprintf("%s vs %s", gr, control), n1 = length(a), n2 = sum(x$Group == control),
          log2FC = mean(a) - mc, FC = 2^(mean(a) - mc), FC_lo = NA, FC_hi = NA, Test = "Descriptive only (one replicate per group)", Statistic = "", p = NA, stringsAsFactors = FALSE)) }
    } else {
      x$Group <- stats::relevel(x$Group, ref = control)
      fit <- stats::lm(log2NRQ ~ Group, x)
      F <- suppressWarnings(stats::anova(fit))
      em <- emmeans::emmeans(fit, "Group")
      s <- if (o$compare == "all") summary(graphics::pairs(em, reverse = TRUE, adjust = "tukey"), infer = c(TRUE, TRUE), level = o$conf)
           else pw_dunnett(em, level = o$conf)   # exact Dunnett (multivariate t)
      lab <- if (o$compare == "all") "One-way ANOVA + Tukey" else "One-way ANOVA + Dunnett vs control"
      parts <- lapply(strsplit(as.character(s$contrast), " - ", fixed = TRUE),          # emmeans writes "AB-" as "(AB-)"
                      function(p) ifelse(!p %in% levels(x$Group) & sub("^\\((.*)\\)$", "\\1", p) %in% levels(x$Group), sub("^\\((.*)\\)$", "\\1", p), p))
      cmp <- vapply(parts, paste, "", collapse = " vs ")
      n1 <- vapply(parts, function(p) sum(x$Group == p[1]), 0); n2 <- vapply(parts, function(p) sum(x$Group == p[2]), 0)
      stats_tab <- rbind(stats_tab, data.frame(Gene = g, Comparison = cmp, n1 = n1, n2 = n2, log2FC = s$estimate, FC = 2^s$estimate,
        FC_lo = 2^s$lower.CL, FC_hi = 2^s$upper.CL, Test = lab,
        Statistic = sprintf("F(%d, %d) = %.2f; t = %.2f", F$Df[1], F$Df[2], F$`F value`[1], s$t.ratio), p = s$p.value, stringsAsFactors = FALSE))
    }
  }
  if (!is.null(stats_tab)) rownames(stats_tab) <- NULL
  nbio <- tapply(smeta$Sample, smeta$Group, length)
  if (any(nbio < 3)) add("info", sprintf("Fewer than 3 biological replicates in %s. Technical replicates do not count as independent samples.", paste(names(nbio)[nbio < 3], collapse = ", ")))

  # ---- 7. absolute quantities (genes with a standard curve) ------------------------------
  abs_tab <- NULL
  for (g in intersect(names(curves), genes)) {
    x <- reps[reps$Type == "Unknown" & reps$Gene == g & is.finite(reps$`Mean Cq`), ]
    if (!nrow(x)) next
    cq_cal <- x$`Mean Cq` + log(x$CF) / log(Emap[[g]])   # apply plate calibration in Cq units
    iq <- qpcr_interp(curves[[g]], cq_cal, k = pmax(x$Detected, 1))
    cv <- curves[[g]]
    abs_tab <- rbind(abs_tab, data.frame(Gene = g, Run = x$Run, Sample = x$Sample, Group = x$Group, `Mean Cq` = x$`Mean Cq`,
      Quantity = iq$quantity, PI_lo = iq$pi_lo, PI_hi = iq$pi_hi,
      `In range` = ifelse(is.finite(cv$lloq) & iq$quantity < cv$lloq, "Below LLOQ", ifelse(is.finite(cv$uloq) & iq$quantity > cv$uloq, "Above ULOQ", "Yes")),
      check.names = FALSE, stringsAsFactors = FALSE))
  }

  repeat_tab <- do.call(rbind, lapply(genes, function(g) { s <- reps$`SD Cq`[reps$Type == "Unknown" & reps$Gene == g]
    data.frame(Gene = g, `Technical replicates per sample` = stats::median(reps$Wells[reps$Type == "Unknown" & reps$Gene == g]),
               `Median SD of Cq` = stats::median(s, na.rm = TRUE), `Largest SD of Cq` = suppressWarnings(max(s, na.rm = TRUE)), check.names = FALSE) }))
  repeat_tab$`Largest SD of Cq`[!is.finite(repeat_tab$`Largest SD of Cq`)] <- NA

  src <- unique(eff$Source)
  mode <- list(eff = if (identical(src, "Standard curve")) "curve" else if (identical(src, "Assumed (100%)")) "assumed" else if (identical(src, "Entered by you")) "entered" else "mixed",
               norm = if (length(refs) >= 2) "multi" else if (length(refs) == 1) "single" else "none",
               nmin = min(nbio), tech = stats::median(reps$Wells[reps$Type == "Unknown"]))
  mode$label <- paste0(switch(mode$eff, curve = "Efficiency-corrected (standard curves)", entered = "Efficiency-corrected (entered efficiencies, Pfaffl model)",
                              assumed = "2^\u2212\u0394\u0394Cq (100% efficiency assumed)", mixed = "Efficiency-corrected where efficiencies are known, 100% assumed for the rest"),
                       switch(mode$norm, multi = sprintf(", normalised to %d reference genes", length(refs)), single = ", normalised to one reference gene", none = ", not normalised"))
  res <- list(opts = o, refs = refs, targets = targets, genes = genes, groups = groups, control = control, mode = mode,
              efficiency = eff, curves = curves, controls = controls, reps = reps, irc = irc_tab, calibration = cf_tab,
              ref_info = ref_info, nf_test = nf_test, ref_shift = ref_shift, nf = data.frame(Sample = rownames(Qs), Group = smeta$Group, NF = NF), nrq = long, stats = stats_tab, summary = summ, absolute = abs_tab,
              repeatability = repeat_tab, n_bio = nbio, n_wells = nrow(d), runs = unique(d$Run), notes = notes)
  res$checklist <- miqe_checklist(res)
  res
}


# Analysis plan --------------------------------------------------------------------------------
# Look at what the data contain and decide, step by step, what can be done and how it should be
# presented. Each step: status ("ideal", "ok", "limited", "missing"), what was found, what Plotwise
# will do, and how to present/report it. Follows MIQE 2.0, with the accepted fallbacks when an
# element was not measured (100% efficiency = 2^-ddCq, Livak & Schmittgen 2001; efficiencies from
# elsewhere = Pfaffl 2001; one reference gene; no statistics with n = 1).
qpcr_assess <- function(d, refs = NULL, eff_manual = list(), in_range = TRUE) {
  step <- function(Step, Status, Found, Plan, Present) data.frame(Step = Step, Status = Status, Found = Found, Plan = Plan, Present = Present, stringsAsFactors = FALSE)
  u <- d[d$Type == "Unknown" & d$Group != "", ]
  genes <- unique(u$Gene); refs <- intersect(refs %||% qpcr_guess_refs(genes), genes); targets <- setdiff(genes, refs)
  out <- list()
  # 1. efficiency
  src <- vapply(genes, function(g) {
    if (!is.null(eff_manual[[g]])) return("entered")
    st <- d[d$Type == "Standard" & d$Gene == g, ]
    cv <- if (nrow(st)) tryCatch(qpcr_curve(st, in_range), error = function(e) NULL) else NULL
    if (is.null(cv)) "none" else if (cv$pct < 90 || cv$pct > 110 || cv$r2 < 0.98) "curve_poor" else "curve" }, "")
  if (all(src == "curve")) out[[1]] <- step("PCR efficiency", "ideal", "Standard curves for every gene, efficiencies 90\u2013110%.",
      "Efficiency from each curve (with 95% CI); Cq converted to efficiency-corrected quantities.", "Report each efficiency with its 95% CI, R\u00b2, slope and the dilution range.")
  else if (all(src %in% c("curve", "curve_poor", "entered"))) out[[1]] <- step("PCR efficiency", "ok",
      sprintf("%s.", paste(c(if (any(src == "curve")) sprintf("Standard curves: %s", paste(genes[src == "curve"], collapse = ", ")),
                             if (any(src == "curve_poor")) sprintf("curves outside 90\u2013110%% or R\u00b2 < 0.98: %s", paste(genes[src == "curve_poor"], collapse = ", ")),
                             if (any(src == "entered")) sprintf("efficiencies entered: %s", paste(genes[src == "entered"], collapse = ", "))), collapse = "; ")),
      "Efficiency-corrected quantities with the available efficiencies (Pfaffl model for entered values).",
      "State where each efficiency came from (curve in this run, earlier validation, LinRegPCR, publication). Explain any efficiency outside 90\u2013110%.")
  else if (all(src == "none")) out[[1]] <- step("PCR efficiency", "limited", "No standard curves and no efficiencies entered.",
      "100% efficiency is assumed for every gene, i.e. the 2^\u2212\u0394\u0394Cq method (Livak & Schmittgen 2001). Enter efficiencies under 'PCR efficiencies' if you have them from a validation run or the literature.",
      "Say that efficiencies were not measured and 100% was assumed (2^\u2212\u0394\u0394Cq). Label the axis 'Relative expression (2^\u2212\u0394\u0394Cq)'. Give per-sample \u0394Cq values as supplementary data. MIQE 2.0 discourages this shortcut, so treat small fold changes (< 2-fold) with caution.")
  else out[[1]] <- step("PCR efficiency", "limited", sprintf("Efficiency known for %s; not for %s.", paste(genes[src != "none"], collapse = ", "), paste(genes[src == "none"], collapse = ", ")),
      "Known efficiencies are used; 100% is assumed for the others.", "Report which genes used measured and which assumed efficiencies.")
  # 2. reference genes
  shift <- vapply(refs, function(g) { m <- tapply(u$Cq[u$Gene == g], u$Group[u$Gene == g], mean, na.rm = TRUE); diff(range(m, na.rm = TRUE)) }, 0)
  moved <- if (min(tapply(u$Sample, u$Group, function(x) length(unique(x)))) < 2) refs[is.finite(shift) & shift > 1] else character()   # with 2+ per group the run tests the normalisation factor
  out[[2]] <- if (length(refs) >= 2 && length(moved)) step("Reference genes", "limited",
      sprintf("%d reference genes: %s. Their Cq differs between groups by up to %.1f cycles (%s).", length(refs), paste(refs, collapse = ", "), max(shift), paste(sprintf("%s %.1f", moved, shift[moved]), collapse = ", ")),
      "Normalise to their geometric mean, and report how much the normalisation factor differs between groups (tested when there are 2+ samples per group).",
      "Show the reference genes' Cq per group (supplement). If equal RNA went into each RT, a shift means the references respond to the treatment: validate other reference genes, or report the targets also per \u00b5g RNA, and interpret fold changes smaller than the shift with caution.")
    else if (length(refs) >= 2) step("Reference genes", "ideal", sprintf("%d reference genes: %s.", length(refs), paste(refs, collapse = ", ")),
      "Normalise to their geometric mean; check stability (geNorm M, CV) and that the normalisation factor does not change with the treatment.",
      "Name the reference genes, how they were validated (geNorm M/CV in this data set or a cited validation), and the normalisation method.")
    else if (length(refs) == 1) step("Reference genes", "limited", sprintf("One reference gene: %s.", refs),
      "Normalise to it. Its stability cannot be measured from the data, but Plotwise checks whether its quantity differs between groups (only meaningful if equal RNA amounts were used).",
      "Justify the single reference gene (cite a validation in the same sample type and treatment). Report the reference gene's Cq per group (e.g. in the supplement) to show it is unaffected.")
    else step("Reference genes", "limited", "No reference gene selected.",
      if (any(d$Type == "Standard")) "Quantities are not normalised. Genes with a standard curve are also reported as absolute quantities (per reaction)." else "Quantities are not normalised; differences in RNA input or RT efficiency will appear as expression changes.",
      "State how input was standardised instead (equal RNA mass per RT, equal cells, per \u00b5g or per volume) and report quantities in those units. Without normalisation, interpret only large differences.")
  # 3. biological replicates
  nb <- tapply(u$Sample, u$Group, function(x) length(unique(x)))
  out[[3]] <- if (min(nb) >= 3) step("Biological replicates", "ideal", paste(sprintf("%s: %d", names(nb), nb), collapse = ", "),
      "Statistics on log2 values, one value per biological replicate: Welch's t test (2 groups) or one-way ANOVA with Dunnett/Tukey (3+ groups).",
      "Show every biological replicate (dots, or bars of the geometric mean with points), with the geometric mean and 95% CI. State n per group in the legend.")
    else if (min(nb) == 2) step("Biological replicates", "limited", paste(sprintf("%s: %d", names(nb), nb), collapse = ", "),
      "Tests can be run but have very little power and unreliable confidence intervals.",
      "Show both replicates as points (no SEM bars), describe the result as preliminary, and avoid strong conclusions from p values.")
    else step("Biological replicates", "missing", paste0(paste(sprintf("%s: %d", names(nb), nb), collapse = ", "),
        if (qpcr_replicates_ambiguous(d)) ". Each group has one sample name with several wells, which Plotwise reads as technical replicates. If those wells are separate cultures or animals, choose 'Wells with the same sample name are: separate biological samples'." else ""),
      "No statistical test: fold changes are reported descriptively, without confidence intervals.",
      "Show the value of each sample (bars or dots) without error bars. Do not use technical-replicate SD or SEM as error bars: they show pipetting precision, not biological variation. Describe the experiment as preliminary / a single experiment.")
  # 4. technical replicates
  tr <- stats::median(table(paste(u$Run, u$Sample, u$Gene)))
  out[[4]] <- if (tr >= 2) step("Technical replicates", "ok", sprintf("Typically %d wells per sample and gene.", tr),
      "Averaged as quantities; replicates more than 0.5 cycles apart are flagged.", "Report the number of technical replicates and their typical SD of Cq (repeatability).")
    else step("Technical replicates", "limited", "One well per sample and gene.", "Single wells are used as they are; repeatability cannot be assessed.",
      "State that single wells were run; outlier wells cannot be detected.")
  # 5. controls
  has_ntc <- any(d$Type == "NTC"); has_nrt <- any(d$Type == "NoRT")
  out[[5]] <- step("Negative controls", if (has_ntc && has_nrt) "ideal" else if (has_ntc) "ok" else "limited",
      sprintf("NTC: %s. No-RT: %s.", if (has_ntc) "yes" else "none", if (has_nrt) "yes" else "none"),
      if (has_ntc) "Checks amplification in controls and flags samples within 5 cycles of a negative control." else "Controls cannot be checked.",
      if (has_ntc) "Report how many controls amplified and at what Cq." else "MIQE 2.0 treats NTCs as indispensable: state that none were included, or add them in future runs.")
  # 6. plates
  runs <- unique(u$Run); has_irc <- any(d$Type == "IRC")
  gene_runs <- tapply(u$Run, u$Gene, function(r) length(unique(r)))
  out[[6]] <- if (length(runs) == 1) step("Plates", "ok", "All samples on one plate.", "No inter-run calibration needed.", "\u2014")
    else if (has_irc) step("Plates", "ok", sprintf("%d plates with an inter-run calibrator.", length(runs)), "Plates are aligned with the calibrator (Hellemans et al. 2007).", "Report the calibrator and the between-plate variation (reproducibility).")
    else if (all(gene_runs == 1)) step("Plates", "ok", sprintf("%d plates; each gene was run on a single plate (sample maximisation).", length(runs)), "No calibration needed for comparisons within a gene.", "Mention the plate layout.")
    else step("Plates", "limited", sprintf("%d plates without an inter-run calibrator.", length(runs)), "Plate differences cannot be removed; they add to (or bias) group differences.",
      "Say so, and balance groups across plates in future runs (or include a calibrator on every plate).")
  steps <- do.call(rbind, out)
  list(steps = steps, refs = refs, targets = targets, genes = genes, eff_source = src, n_bio = nb,
       stats_possible = min(nb) >= 2)
}

# Plain-language results -------------------------------------------------------------------
qpcr_fmt_fc <- function(fc, lo, hi) {
  f <- function(x) formatC(x, format = "f", digits = if (abs(x) >= 10) 1 else 2)
  if (is.finite(lo)) sprintf("%s-fold (95%% CI %s to %s)", f(fc), f(lo), f(hi)) else sprintf("%s-fold", f(fc))
}

qpcr_sentences <- function(res) {
  if (is.null(res$stats)) return(character())
  s <- res$stats
  vapply(seq_len(nrow(s)), function(i) {
    r <- s[i, ]; grp <- strsplit(r$Comparison, " vs ", fixed = TRUE)[[1]]
    dir <- if (r$FC >= 1) "higher" else "lower"
    fc <- if (r$FC >= 1) qpcr_fmt_fc(r$FC, r$FC_lo, r$FC_hi) else qpcr_fmt_fc(1 / r$FC, 1 / r$FC_hi, 1 / r$FC_lo)
    sig <- if (is.na(r$p)) "(too few replicates for a test)"
           else sprintf("(%s, %s; n = %d vs %d biological replicates)", r$Test, paste("p", p_eq(r$p)), r$n1, r$n2)
    sprintf("%s expression was %s %s in %s than in %s %s.", r$Gene, fc, dir, grp[1], grp[2], sig)
  }, "")
}

# Methods paragraph for a manuscript, assembled from what was actually done.
qpcr_methods_text <- function(res) {
  e <- res$efficiency; curves <- res$curves
  ddcq <- identical(res$mode$eff, "assumed")
  eff_txt <- if (ddcq) {
    "PCR efficiencies were not determined [give the reason]; relative expression was therefore calculated with the comparative Cq (2^\u2212\u0394\u0394Cq) method, which assumes 100% efficiency for every assay (Livak & Schmittgen, 2001). MIQE 2.0 notes that this assumption biases fold changes when efficiencies differ, so results should be interpreted with caution."
  } else if (all(e$Source == "Standard curve")) {
    lv <- vapply(curves[e$Gene], function(cv) cv$n_levels, 0)
    sprintf("PCR efficiencies were estimated from %s-point dilution series of [describe the standard, e.g. purified PCR product, plasmid or pooled cDNA] measured in [n] replicate wells (efficiency = 10^(-1/slope) - 1); only dilution levels within the quantifiable range were used. Efficiencies (95%% CI) were: %s.",
            paste(unique(lv), collapse = "/"),
            paste(sprintf("%s %.1f%% (%.1f to %.1f%%; R\u00b2 = %.3f)", e$Gene, e$Efficiency, e$CI_lo, e$CI_hi, e$R2), collapse = "; "))
  } else {
    sprintf("PCR efficiencies were %s.", paste(sprintf("%s %.1f%% (%s)", e$Gene, e$Efficiency,
      c("Standard curve" = "standard curve", "Entered by you" = "[state the source]", "Assumed (100%)" = "assumed, not measured")[e$Source]), collapse = "; "))
  }
  irc <- if (!is.null(res$calibration)) " Differences between plates were removed with an inter-run calibrator measured on every plate (Hellemans et al., 2007)." else ""
  ref <- if (length(res$refs) >= 2) {
    ri <- res$ref_info
    nf_diff <- !is.null(res$nf_test) && isTRUE(res$nf_test$p < res$opts$alpha)
    moved <- is.null(res$nf_test) && !is.null(res$ref_shift) && any(res$ref_shift$shift > 1, na.rm = TRUE)
    stab <- if (!is.null(ri)) sprintf(" Their expression stability was %s in this sample set (geNorm M %.2f to %.2f; CV of normalised quantities %.2f to %.2f%s%s).%s",
      if (nf_diff || moved) "assessed" else "confirmed",
      min(ri$table$`geNorm M`), max(ri$table$`geNorm M`), min(ri$table$`CV of normalised quantity`), max(ri$table$`CV of normalised quantity`),
      if (moved) sprintf("; their Cq differed between groups by up to %.1f cycles", max(res$ref_shift$shift)) else "",
      if (!is.null(res$nf_test)) sprintf("; the normalisation factor %s between groups, %s", if (nf_diff) sprintf("differed up to %.1f-fold", res$nf_test$fold) else "did not differ", paste("p", p_eq(res$nf_test$p))) else "",
      if (nf_diff || moved) " [Explain: equal RNA input per RT, or not? If input was equal, the reference genes respond to the treatment and the fold changes below are biased; give them with this caveat or validate other reference genes.]" else "") else ""
    sprintf(" Target quantities were normalised to the geometric mean of %d reference genes (%s) (Vandesompele et al., 2002).%s", length(res$refs), paste(res$refs, collapse = ", "), stab)
  } else if (length(res$refs) == 1) sprintf(" Target quantities were normalised to %s [justify the use of a single reference gene].", res$refs)
  else " Target quantities were not normalised to reference genes [justify]."
  tests <- unique(res$stats$Test %||% character())
  formal <- tests[!grepl("^Descriptive", tests)]
  stat <- if (length(formal)) sprintf(" Statistical analysis used log2-transformed %s, with one value per biological replicate (%s); fold changes are ratios of geometric means with 95%% confidence intervals. The significance level was %s.",
                  if (ddcq) "relative expression values (equivalently, \u2212\u0394Cq)" else "normalised relative quantities", paste(formal, collapse = "; "), res$opts$alpha)
    else sprintf(" With %s biological replicate(s) per group, no statistical test was performed; results are descriptive [state that the experiment is preliminary].", paste(unique(res$n_bio), collapse = "/"))
  reps <- stats::median(res$reps$Wells[res$reps$Type == "Unknown"])
  ctrl <- if (!is.null(res$controls)) sprintf(" Each plate included %s.", paste(unique(c(NTC = "no-template controls", NoRT = "no-RT controls", Negative = "negative controls")[unique(res$controls$Control)]), collapse = " and ")) else ""
  paste0("Cq values were determined with [instrument and software, version] using [baseline correction method and threshold setting]. ",
         sprintf("Each of %s biological replicate%s per group was measured in %s.%s ", paste(unique(res$n_bio), collapse = "/"), if (all(res$n_bio == 1)) "" else "s",
                 if (reps == 1) "a single well" else sprintf("%s technical replicate wells", reps), ctrl),
         eff_txt, if (ddcq) " Technical replicates were averaged and \u0394Cq = Cq(target) \u2212 mean Cq(reference genes) was calculated per sample; per-sample \u0394Cq values are given in Supplementary Table [x]."
                  else " Cq values were converted to efficiency-corrected target quantities (Q = E^-Cq) and technical replicates were averaged as quantities.",
         irc, ref, stat,
         sprintf(" Analyses were performed with Plotwise %s (R %s) following the MIQE 2.0 guidelines (Bustin et al., 2025). Raw Cq values for every well are provided in Supplementary Table [x]; raw fluorescence data are available as [RDML/RDES file].",
                 pw_version(), paste(R.version$major, R.version$minor, sep = ".")))
}

qpcr_legend_text <- function(res, gene = NULL, style = "dots", error = "ci", axis = "log2") {
  genes <- gene %||% res$targets
  n <- paste(sprintf("%s n = %d", names(res$n_bio), res$n_bio), collapse = ", ")
  test <- unique(res$stats$Test[res$stats$Gene %in% genes]); test <- test[!grepl("^Descriptive", test)]
  what <- if (identical(res$mode$eff, "assumed")) "Relative expression (2^\u2212\u0394\u0394Cq, 100% PCR efficiency assumed)" else "Relative expression"
  norm <- if (length(res$refs)) sprintf("normalised to %s", if (length(res$refs) > 1) sprintf("the geometric mean of %s", paste(res$refs, collapse = " and ")) else res$refs) else "not normalised to a reference gene"
  err <- if (res$mode$nmin < 2) "no error bars are shown (one biological replicate per group)" else if (error == "none") "no error bars are shown" else if (error == "sd") "error bars show the geometric SD (mean \u00B1 1 SD on the log scale)" else "error bars show 95% confidence intervals"
  ctr <- if (res$mode$nmin < 2) (if (style == "bars") "bars show each group's value" else "horizontal lines mark each group's value")
         else if (style == "bars") "bars show geometric means" else "horizontal lines show geometric means"
  pts <- ""
  sprintf("%s of %s, %s and shown relative to the mean of %s (= 1) on a %s axis. Each point is one biological replicate (the mean of its technical replicates)%s; %s; %s. %s. %s",
          what, paste(genes, collapse = ", "), norm, res$control, if (axis == "linear") "linear" else "log2",
          "", ctr, paste0(err, pts), n,
          if (length(test)) sprintf("Statistics: %s on log2 values; * p < 0.05, ** p < 0.01, *** p < 0.001, **** p < 0.0001.", paste(test, collapse = "; "))
          else "No statistical test (too few biological replicates); results are descriptive.")
}

# MIQE 2.0 checklist (Bustin et al. 2025, Table 1) --------------------------------------
MIQE2_ITEMS <- data.frame(stringsAsFactors = FALSE,
  Section = c(rep("1. Reagent preparation", 8), rep("2. Sample preparation", 13), rep("3. Reverse transcription", 7),
              rep("4. qPCR protocol", 6), rep("5. Data analysis", 19)),
  Item = c(
    "Bioinformatics tools and versions and settings used to design assays", "Official gene symbol, species, and sequence accession number",
    "Location of amplicon", "Amplicon length", "Primer and probe sequences", "Location and identity of any modifications",
    "Manufacturer of oligonucleotides", "Details of optimization performed",
    "Detailed description of sample types and numbers", "Sampling procedure (including time to storage)",
    "Sample aliquoting, storage conditions and duration", "Description of extraction method including amount of sample processed",
    "Source and amount of spike-in nucleic acids added", "Volume of elution buffer used to elute/resuspend nucleic acids",
    "Number of extraction replicates", "Extraction blanks and percent yield included", "Method to evaluate quality and quantity of nucleic acids",
    "Storage conditions: temperature, concentration, duration, buffer, aliquots", "Clear description of dilution steps used to prepare working template solution",
    "Template modification (digestion, sonication, pre-amplification, DNAse treatment etc.)", "Purification after modification",
    "cDNA priming method and primer concentration", "One- or two-step protocol (include reaction details for two-step)",
    "Amount of RNA used per reaction", "Detailed reaction components and conditions", "Estimated copies measured with and without addition of RT",
    "Manufacturer of reagents, catalog number, and lot number", "Storage of cDNA: temperature, concentration/dilution, duration, buffer, aliquots",
    "Template treatment (initial heating or chemical denaturation)", "Primer and probe concentration in the reaction and source",
    "Polymerase identity and concentration, Mg2+ and dNTP concentrations", "Buffer/kit (manufacturer, catalog number and lot number)",
    "Complete thermocycling parameters including reaction volume", "Manufacturer and type of qPCR instrument",
    "Storage and submission of raw fluorescence data using RDES or RDML", "Identity of standards (synthetic, plasmid, genomic, IVT, mRNA etc.) and method of quantification",
    "Method of baseline correction and Cq determination", "qPCR analysis program (source, version)", "Details of positive and negative controls",
    "Frequency and Cq of negative controls", "Examples of positive and negative results", "PCR efficiency estimation and method for its determination",
    "Method of target quantity calculation", "Description of replicates", "Repeatability (intra-experiment variation)",
    "Reproducibility (inter-experiment/user/lab etc. variation)", "Limit of detection calculated?", "Dynamic range (limits of quantification)",
    "Method of validation of reference genes", "Description of normalization method/calculation of normalized expression",
    "Statistical methods used for analysis", "Choice of significance level and calculation of statistical power",
    "Specificity (when measuring rare mutations, pathogen sequences etc.)")
)

# Pre-fill the checklist: items Plotwise can document from the analysis get a draft answer
# (to be checked by the author); the rest are for the author to complete.
miqe_checklist <- function(res) {
  ck <- MIQE2_ITEMS; ck$Provided <- ""; ck$`Description / location` <- ""; ck$`Filled by` <- ""
  set <- function(item, provided, text) {
    i <- which(ck$Item == item); ck$Provided[i] <<- provided; ck$`Description / location`[i] <<- text; ck$`Filled by`[i] <<- "Plotwise (check)"
  }
  e <- res$efficiency; cv <- res$curves
  set("Storage and submission of raw fluorescence data using RDES or RDML", "No",
      "Plotwise exports every well's Cq (Excel). Export raw fluorescence from your instrument software as RDML or RDES and deposit it as supplementary data.")
  set("qPCR analysis program (source, version)", "Yes",
      sprintf("Cq: [instrument software, version]. Efficiency correction, normalisation and statistics: Plotwise %s (R %s.%s).", pw_version(), R.version$major, R.version$minor))
  if (!is.null(res$controls)) {
    ct <- res$controls
    set("Frequency and Cq of negative controls", "Yes", paste(sprintf("%s %s: %d well(s), %d amplified%s", ct$Gene, ct$Control, ct$Wells, ct$Amplified,
      ifelse(is.finite(ct$`Lowest Cq`), sprintf(" (lowest Cq %.1f)", ct$`Lowest Cq`), "")), collapse = "; "))
  } else set("Frequency and Cq of negative controls", "No", "No negative-control wells in the data.")
  set("PCR efficiency estimation and method for its determination", if (all(e$Source == "Assumed (100%)")) "No" else "Yes",
      paste(sprintf("%s: %.1f%%%s [%s]", e$Gene, e$Efficiency, ifelse(is.finite(e$CI_lo), sprintf(" (95%% CI %.1f to %.1f)", e$CI_lo, e$CI_hi), ""), tolower(e$Source)), collapse = "; "))
  set("Method of target quantity calculation", "Yes",
      "Efficiency-corrected quantities Q = E^-Cq per well; technical replicates averaged as quantities; normalised to the geometric mean of the reference genes (Hellemans et al. 2007).")
  set("Description of replicates", "Yes", sprintf("Biological replicates per group: %s. Technical replicates per sample: %s.",
      paste(sprintf("%s %d", names(res$n_bio), res$n_bio), collapse = ", "), paste(unique(res$repeatability$`Technical replicates per sample`), collapse = "/")))
  set("Repeatability (intra-experiment variation)", "Yes", paste(sprintf("%s: median SD of Cq between technical replicates %.2f", res$repeatability$Gene, res$repeatability$`Median SD of Cq`), collapse = "; "))
  set("Reproducibility (inter-experiment/user/lab etc. variation)", if (is.null(res$irc)) "No" else "Yes",
      if (is.null(res$irc)) "Not assessed in this data set (one plate, or no inter-run calibrator)."
      else paste(sprintf("%s (calibrator %s): CV between plates %.1f%%", res$irc$Gene, res$irc$Calibrator, res$irc$`CV of quantity between plates (%)`), collapse = "; "))
  if (length(cv)) {
    set("Identity of standards (synthetic, plasmid, genomic, IVT, mRNA etc.) and method of quantification", "Yes",
        sprintf("[Describe the standard and how its concentration was determined, e.g. digital PCR]. Dilution series for %s.", paste(names(cv), collapse = ", ")))
    set("Limit of detection calculated?", "Yes", paste(sprintf("%s: provisional LOD %s (lowest level detected in all replicates; reliable LOD estimates need many more replicates at low concentrations)",
        names(cv), vapply(cv, function(x) format(x$lod, digits = 3), "")), collapse = "; "))
    set("Dynamic range (limits of quantification)", "Yes", paste(sprintf("%s: %s to %s (LLOQ = lowest level with CV <= 35%%)", names(cv),
        vapply(cv, function(x) format(x$lloq, digits = 3), ""), vapply(cv, function(x) format(x$uloq, digits = 3), "")), collapse = "; "))
  } else {
    set("Limit of detection calculated?", "No", "No standard curve in the data.")
    set("Dynamic range (limits of quantification)", "No", "No standard curve in the data.")
  }
  ri <- res$ref_info
  set("Method of validation of reference genes", if (is.null(ri)) "No" else "Yes",
      if (is.null(ri)) "Not possible with fewer than two reference genes or three complete samples."
      else sprintf("geNorm M and CV of normalised quantities in this sample set (%s)%s.", paste(sprintf("%s M = %.2f, CV = %.2f", ri$table$Gene, ri$table$`geNorm M`, ri$table$`CV of normalised quantity`), collapse = "; "),
                   if (!is.null(res$nf_test)) sprintf("; normalisation factor vs group: %s", paste("p", p_eq(res$nf_test$p))) else ""))
  set("Description of normalization method/calculation of normalized expression", if (length(res$refs)) "Yes" else "No",
      if (length(res$refs)) sprintf("Normalised relative quantity = target quantity / geometric mean of %s; scaled so the %s group mean is 1.", paste(res$refs, collapse = ", "), res$control) else "Not normalised.")
  set("Statistical methods used for analysis", "Yes", sprintf("%s on log2 normalised relative quantities, one value per biological replicate; fold change = ratio of geometric means with 95%% CI.",
      paste(unique(res$stats$Test %||% "Descriptive only"), collapse = "; ")))
  set("Choice of significance level and calculation of statistical power", "Yes",
      sprintf("alpha = %s. [Add the sample-size calculation, e.g. from Plotwise's Sample size page: two means, with the SD of log2 expression from a pilot.]", res$opts$alpha))
  ck
}

# Plots ------------------------------------------------------------------------------------
qpcr_spec <- function(spec = list()) utils::modifyList(utils::modifyList(default_spec("column"),
  list(legend_pos = "none", base_size = 12, palette = "Colour-blind safe (Okabe-Ito)")), spec)

# Bar fill opacity in qPCR graphs: patterns opaque, outline-only empty, filled a little stronger
# than on the Graph page (bars stand alone, without a box behind them)
qpcr_bar_alpha <- function(spec) if (identical(spec$fill_style, "pattern")) 1 else if (identical(spec$fill_style, "outline")) 0 else min(1, (spec$bar_alpha %||% 0.35) + 0.3)
# Per-group patterns (Graph-style "Patterns"), in group order
qpcr_pattern_map <- function(spec, groups) {
  pt <- if (!is.null(spec$pattern_names)) unname(spec$pattern_names[groups]) else (spec$patterns %||% character())[seq_along(groups)]
  stats::setNames(ifelse(!is.na(pt) & pt %in% PATTERNS, pt, rep_len(PATTERN_CYCLE, length(groups))), groups)
}
# Y limits from "Y min / Y max" (NULL = automatic); on a log axis only positive values make sense
qpcr_ylim <- function(spec, log) {
  lo <- spec$y_min %||% NA; hi <- spec$y_max %||% NA
  if (log) { if (is.finite(lo) && lo <= 0) lo <- NA; if (is.finite(hi) && hi <= 0) hi <- NA; if (all(is.na(c(lo, hi)))) NULL else c(lo, hi) }
  else c(if (is.finite(lo)) lo else 0, hi)
}

log2_breaks <- function(lims) {
  lo <- floor(log2(lims[1])); hi <- ceiling(log2(lims[2]))
  step <- max(1, ceiling((hi - lo) / 7))
  2^(step * seq(floor(lo / step), ceiling(hi / step)))     # always includes 1 (= the control)
}
log2_labels <- function(x) ifelse(x >= 1, format(x, trim = TRUE, drop0trailing = TRUE), paste0("1/", format(1 / x, trim = TRUE, drop0trailing = TRUE)))

qpcr_ylab <- function(res, what = "Relative expression") {
  sprintf("%s%s (%s = 1)", what, if (identical(res$mode$eff, "assumed")) ", 2^\u2212\u0394\u0394Cq" else "", res$control)
}

# Main figure. style = "dots" (every biological replicate + geometric mean) or "bars" (bar = geometric
# mean, with the replicates as points); error = "ci" (95% CI), "sd" (geometric SD) or "none"; axis =
# "log2" (bars start at 1 = control) or "linear" (bars start at 0). Error bars are never SEM of
# technical replicates, and are omitted automatically when a group has a single replicate.
qpcr_plot_expression <- function(res, spec = list(), genes = NULL, show_stars = TRUE, style = "dots", error = "ci", axis = "log2", show_points = TRUE) {
  spec <- qpcr_spec(spec)
  genes <- genes %||% res$targets
  d <- res$nrq[res$nrq$Gene %in% genes & is.finite(res$nrq$NRQ), ]
  d$Gene <- factor(d$Gene, levels = genes)
  d$Group <- factor(as.character(d$Group), levels = ord_levels(levels(d$Group), spec$group_order))      # "Group order"
  s <- res$summary[res$summary$Gene %in% genes, ]
  s$Group <- factor(s$Group, levels = levels(d$Group)); s$Gene <- factor(s$Gene, levels = genes)
  s$x <- as.numeric(s$Group)
  s$lo <- switch(error, ci = s$CI_lo, sd = s$SD_lo, NA_real_); s$hi <- switch(error, ci = s$CI_hi, sd = s$SD_hi, NA_real_)
  logax <- axis != "linear"
  base <- if (logax) 1 else 0
  cols <- group_cols(spec, levels(d$Group))            # by name: colours follow their group when reordered
  ew <- spec$err_width %||% 0.25
  set.seed(1)
  p <- ggplot2::ggplot(d, ggplot2::aes(x = Group, y = NRQ, colour = Group))
  if (logax) p <- p + ggplot2::geom_hline(yintercept = 1, linetype = if (style == "bars") "solid" else "dashed", colour = if (style == "bars") "black" else "grey60", linewidth = 0.4)
  if (style == "bars") {
    w <- spec$bar_width / 2
    p <- p + ggplot2::geom_rect(data = s, ggplot2::aes(xmin = x - w, xmax = x + w, ymin = base, ymax = `Relative expression`, fill = Group),
                                inherit.aes = FALSE, colour = outline_arg(spec)$colour %||% "black", linewidth = spec$line_width * 0.8,
                                alpha = qpcr_bar_alpha(spec)) +
      ggplot2::scale_fill_manual(values = fill_values(utils::modifyList(spec, list(pattern_map = qpcr_pattern_map(spec, levels(d$Group)))), levels(d$Group), cols), guide = "none")
  }
  if (any(is.finite(s$lo)))
    p <- p + ggplot2::geom_errorbar(data = s[is.finite(s$lo), ], ggplot2::aes(x = Group, ymin = if (style == "bars") `Relative expression` else lo, ymax = hi),
                                    inherit.aes = FALSE, width = if (style == "bars") ew else ew * 0.72, linewidth = spec$line_width, colour = "black")
  if (style == "bars" && any(is.finite(s$lo)) && logax)   # on a log axis show the lower arm too (asymmetric)
    p <- p + ggplot2::geom_errorbar(data = s[is.finite(s$lo), ], ggplot2::aes(x = Group, ymin = lo, ymax = `Relative expression`),
                                    inherit.aes = FALSE, width = ew, linewidth = spec$line_width, colour = "black")
  if (style != "bars")
    p <- p + ggplot2::geom_errorbar(data = s, ggplot2::aes(x = Group, ymin = `Relative expression`, ymax = `Relative expression`), inherit.aes = FALSE,
                                    width = ew * 1.7, linewidth = spec$line_width * 1.5, colour = "black")
  if (style == "bars") { if (show_points) p <- p + ggplot2::geom_jitter(width = spec$jitter, height = 0, size = spec$point_size * 0.85, alpha = spec$point_alpha, shape = spec$point_shape, colour = "black") }
  else p <- p + ggplot2::geom_jitter(width = spec$jitter, height = 0, size = spec$point_size, alpha = spec$point_alpha, shape = spec$point_shape) +
    ggplot2::scale_colour_manual(values = cols)
  p <- p +
    (if (logax) ggplot2::scale_y_continuous(transform = "log2", breaks = log2_breaks, labels = log2_labels, oob = scales::oob_keep,
                                            limits = qpcr_ylim(spec, TRUE), expand = ggplot2::expansion(mult = c(0.08, if (show_stars) 0.18 else 0.08)))
     else ggplot2::scale_y_continuous(limits = qpcr_ylim(spec, FALSE), oob = scales::oob_keep, expand = ggplot2::expansion(mult = c(0, if (show_stars) 0.15 else 0.05)))) +
    ggplot2::labs(x = spec$x_title %||% NULL, y = spec$y_title %||% qpcr_ylab(res))
  if (length(genes) > 1) p <- p + ggplot2::facet_wrap(~Gene, scales = "free_y")
  if (show_stars && !is.null(res$stats)) {
    st <- res$stats[res$stats$Gene %in% genes & is.finite(res$stats$p) & grepl(sprintf(" vs %s$", res$control), res$stats$Comparison), ]
    if (nrow(st)) {
      st$Group <- factor(sub(" vs .*$", "", st$Comparison), levels = levels(d$Group)); st$Gene <- factor(st$Gene, levels = genes)
      fmax <- function(v) if (any(is.finite(v))) max(v[is.finite(v)]) else NA_real_
      top <- pmax(tapply(d$NRQ, d$Gene, fmax), tapply(s$hi, s$Gene, fmax), na.rm = TRUE)
      off <- spec$sig_offset %||% 0                                   # "Move stars down / up"
      st$y <- if (logax) top[as.character(st$Gene)] * 1.35 * 2^(3 * off) else top[as.character(st$Gene)] * (1.08 + off)
      st$lab <- if (identical(spec$sig_style, "p")) paste0("p ", vapply(st$p, p_eq, "")) else p_stars(st$p)
      st <- st[st$lab != "ns", ]
      if (nrow(st)) p <- p + ggplot2::geom_text(data = st, ggplot2::aes(x = Group, y = y, label = lab), inherit.aes = FALSE, size = spec$sig_size, colour = "black")
    }
  }
  p <- apply_theme(p, spec) +
    ggplot2::theme(strip.background = ggplot2::element_blank(), strip.text = ggplot2::element_text(face = "bold.italic", size = spec$base_size))
  if (length(genes) == 1 && !nzchar(spec$title %||% ""))
    p <- p + ggplot2::labs(title = genes) + ggplot2::theme(plot.title = ggplot2::element_text(face = "bold.italic", hjust = 0.5))
  p
}

# Fold change vs control for every target gene on a log2 axis: points or bars starting at 1,
# with 95% CIs (omitted when there were too few replicates for a CI).
qpcr_plot_foldchange <- function(res, spec = list(), genes = NULL, style = "points") {
  spec <- qpcr_spec(utils::modifyList(list(legend_pos = "right"), spec))
  st <- res$stats
  if (is.null(st) || !nrow(st)) stop("No comparisons to plot.", call. = FALSE)
  st <- st[grepl(sprintf(" vs %s$", res$control), st$Comparison) & st$Gene %in% (genes %||% res$targets), ]
  st$Group <- factor(sub(" vs .*$", "", st$Comparison), levels = setdiff(ord_levels(res$groups, spec$group_order), res$control))
  gl <- intersect(res$targets, st$Gene); st$Gene <- factor(st$Gene, levels = gl)
  k <- nlevels(st$Group); wd <- 0.75 / k
  st$x <- as.numeric(st$Gene) + (as.numeric(st$Group) - (k + 1) / 2) * wd
  cols <- unname(group_cols(spec, res$groups)[levels(st$Group)])
  p <- ggplot2::ggplot(st, ggplot2::aes(x = x, y = FC, colour = Group, fill = Group)) +
    ggplot2::geom_hline(yintercept = 1, linetype = if (style == "bars") "solid" else "dashed", colour = if (style == "bars") "black" else "grey50", linewidth = 0.4)
  if (style == "bars") p <- p + ggplot2::geom_rect(ggplot2::aes(xmin = x - wd * 0.45, xmax = x + wd * 0.45, ymin = 1, ymax = FC), colour = outline_arg(spec)$colour %||% "black",
                                                   linewidth = spec$line_width * 0.8, alpha = qpcr_bar_alpha(spec))
  if (any(is.finite(st$FC_lo))) p <- p + ggplot2::geom_errorbar(data = st[is.finite(st$FC_lo), ], ggplot2::aes(ymin = FC_lo, ymax = FC_hi),
                                                               width = wd * 1.6 * (spec$err_width %||% 0.25), linewidth = spec$line_width, colour = "black")
  if (style != "bars") p <- p + ggplot2::geom_point(size = spec$point_size * 1.3)
  if (style != "bars") p <- p + ggplot2::scale_colour_manual(values = stats::setNames(cols[seq_len(k)], levels(st$Group)))
  p <- p +
    ggplot2::scale_fill_manual(values = if (style == "bars") fill_values(utils::modifyList(spec, list(pattern_map = qpcr_pattern_map(spec, res$groups)[levels(st$Group)])),
                                                                         levels(st$Group), stats::setNames(cols[seq_len(k)], levels(st$Group)))
                                        else stats::setNames(cols[seq_len(k)], levels(st$Group))) +
    ggplot2::scale_x_continuous(breaks = seq_along(gl), labels = gl, expand = ggplot2::expansion(add = 0.5)) +
    ggplot2::scale_y_continuous(transform = "log2", breaks = log2_breaks, labels = log2_labels, limits = qpcr_ylim(spec, TRUE), oob = scales::oob_keep) +
    ggplot2::labs(x = NULL, y = spec$y_title %||% sprintf("Fold change vs %s%s%s", res$control, if (identical(res$mode$eff, "assumed")) " (2^\u2212\u0394\u0394Cq)" else "",
                                                        if (any(is.finite(st$FC_lo))) " (95% CI)" else ""), colour = NULL, fill = NULL)
  apply_theme(p, spec) + ggplot2::theme(axis.text.x = ggplot2::element_text(face = "italic"))
}

# Absolute quantities (genes with a standard curve): each biological replicate's quantity per
# reaction (log10 axis) with the geometric mean.
qpcr_plot_absolute <- function(res, spec = list(), genes = NULL) {
  if (is.null(res$absolute)) stop("No standard curves, so no absolute quantities.", call. = FALSE)
  spec <- qpcr_spec(spec)
  a <- res$absolute[res$absolute$Gene %in% (genes %||% unique(res$absolute$Gene)) & is.finite(res$absolute$Quantity), ]
  a <- stats::aggregate(Quantity ~ Gene + Sample + Group, a, function(q) exp(mean(log(q))))
  a$Group <- factor(a$Group, levels = ord_levels(res$groups, spec$group_order)); a$Gene <- factor(a$Gene, levels = intersect(res$genes, a$Gene))
  gm <- stats::aggregate(Quantity ~ Gene + Group, a, function(q) exp(mean(log(q))))
  cols <- group_cols(spec, res$groups)
  set.seed(1)
  p <- ggplot2::ggplot(a, ggplot2::aes(Group, Quantity, colour = Group)) +
    ggplot2::geom_errorbar(data = gm, ggplot2::aes(ymin = Quantity, ymax = Quantity), width = 0.42, linewidth = spec$line_width * 1.5, colour = "black") +
    ggplot2::geom_jitter(width = spec$jitter, height = 0, size = spec$point_size, alpha = spec$point_alpha) +
    ggplot2::scale_colour_manual(values = cols) +
    ggplot2::scale_y_log10(breaks = scales::breaks_log(6), labels = scales::label_number(big.mark = ",", drop0trailing = TRUE)) +
    ggplot2::facet_wrap(~Gene, scales = "free_y") +
    ggplot2::labs(x = NULL, y = spec$y_title %||% "Quantity per reaction (units of the standard)")
  apply_theme(p, spec) + ggplot2::theme(strip.background = ggplot2::element_blank(), strip.text = ggplot2::element_text(face = "bold.italic", size = spec$base_size))
}

# Standard curves: points, fit, 95% confidence band (dark) and prediction band (light)
qpcr_plot_curves <- function(res, spec = list(), genes = NULL) {
  spec <- qpcr_spec(spec)
  genes <- genes %||% names(res$curves)
  if (!length(genes)) stop("No standard curves in the data.", call. = FALSE)
  pts <- do.call(rbind, lapply(genes, function(g) { cv <- res$curves[[g]]; a <- cv$all[is.finite(cv$all$Cq), ]
    data.frame(Gene = g, Quantity = a$Quantity, Cq = a$Cq, Used = ifelse(a$Quantity %in% cv$levels$Quantity[cv$levels$used], "Used for the fit", "Outside quantifiable range")) }))
  bands <- do.call(rbind, lapply(genes, function(g) cbind(Gene = g, qpcr_curve_bands(res$curves[[g]]))))
  lab <- do.call(rbind, lapply(genes, function(g) { cv <- res$curves[[g]]
    data.frame(Gene = g, label = sprintf("Cq = %.2f log10(Q) + %.2f\nE = %.1f%% (95%% CI %.1f\u2013%.1f)\nR\u00b2 = %.4f",
                                         cv$slope, cv$intercept, cv$pct, cv$pct_lo, cv$pct_hi, cv$r2)) }))
  p <- ggplot2::ggplot() +
    ggplot2::geom_ribbon(data = bands, ggplot2::aes(x = Quantity, ymin = pi_lo, ymax = pi_hi), fill = "#2457C5", alpha = 0.10) +
    ggplot2::geom_ribbon(data = bands, ggplot2::aes(x = Quantity, ymin = ci_lo, ymax = ci_hi), fill = "#2457C5", alpha = 0.25) +
    ggplot2::geom_line(data = bands, ggplot2::aes(x = Quantity, y = fit), colour = "#2457C5", linewidth = spec$line_width) +
    ggplot2::geom_point(data = pts, ggplot2::aes(x = Quantity, y = Cq, shape = Used), size = spec$point_size, colour = "black") +
    ggplot2::scale_shape_manual(values = c("Used for the fit" = 16, "Outside quantifiable range" = 1), name = NULL) +
    ggplot2::geom_text(data = lab, ggplot2::aes(x = Inf, y = Inf, label = label), hjust = 1.05, vjust = 1.2, size = spec$base_size * 0.24, lineheight = 0.95) +
    ggplot2::scale_x_log10(breaks = function(l) 10^seq(floor(log10(l[1])), ceiling(log10(l[2]))),
                           labels = scales::label_log(base = 10)) +
    ggplot2::labs(x = "Starting quantity (log scale)", y = "Cq") +
    ggplot2::facet_wrap(~Gene, scales = "free")
  apply_theme(p, utils::modifyList(spec, list(legend_pos = "bottom"))) +
    ggplot2::theme(strip.background = ggplot2::element_blank(), strip.text = ggplot2::element_text(face = "bold.italic"))
}

# geNorm M per reference gene with the 0.5 / 1.0 guide lines
qpcr_plot_refs <- function(res, spec = list()) {
  ri <- res$ref_info; if (is.null(ri)) stop("Reference-gene stability needs at least two reference genes.", call. = FALSE)
  spec <- qpcr_spec(spec)
  t <- ri$table; t$Gene <- factor(t$Gene, levels = rev(ri$ranking))
  p <- ggplot2::ggplot(t, ggplot2::aes(x = Gene, y = `geNorm M`)) +
    ggplot2::geom_col(width = 0.6, fill = "#2457C5", alpha = 0.8) +
    ggplot2::geom_hline(yintercept = c(0.5, 1), linetype = c("dashed", "dotted"), colour = "grey40") +
    ggplot2::annotate("text", x = 0.5, y = c(0.5, 1), label = c("similar samples", "heterogeneous samples"), hjust = 0, vjust = -0.4, size = 3, colour = "grey30") +
    ggplot2::labs(x = "Least \u2190 \u2192 most stable", y = "geNorm M (lower = more stable)") +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.1)), limits = c(0, max(1.1, max(t$`geNorm M`) * 1.1)))
  p <- apply_theme(p, spec) + ggplot2::theme(axis.text.x = ggplot2::element_text(face = "italic"))
  # Cq of each reference gene per group: shows a treatment effect even with one sample per group
  rp <- res$reps[res$reps$Type == "Unknown" & res$reps$Gene %in% res$refs & is.finite(res$reps$`Mean Cq`), ]
  if (!nrow(rp)) return(p)
  rp$Group <- factor(rp$Group, levels = res$groups)
  cols <- stats::setNames(palette_colors(spec$palette %||% "Colour-blind safe (Okabe-Ito)", length(res$groups)), res$groups)
  q <- ggplot2::ggplot(rp, ggplot2::aes(x = Group, y = `Mean Cq`, colour = Group)) +
    ggplot2::stat_summary(fun = mean, geom = "crossbar", width = 0.5, linewidth = 0.4, colour = "black") +
    ggplot2::geom_point(size = 2.4, position = ggplot2::position_jitter(width = 0.08, height = 0, seed = 1)) +
    ggplot2::facet_wrap(~Gene, nrow = 1) + ggplot2::scale_colour_manual(values = cols, guide = "none") +
    ggplot2::scale_y_reverse() +
    ggplot2::labs(x = NULL, y = "Cq (axis reversed)", title = "Reference gene Cq by group",
                  caption = if (!is.null(res$ref_shift)) paste(strwrap(sprintf("Largest shift between groups: %.1f cycles (%s). Ideally reference genes do not change with the treatment.",
                                                                  max(res$ref_shift$shift), names(which.max(res$ref_shift$shift))), 60), collapse = "\n"))
  q <- apply_theme(q, spec) + ggplot2::theme(strip.background = ggplot2::element_blank(), strip.text = ggplot2::element_text(face = "bold.italic"),
                                              plot.title = ggplot2::element_text(size = (spec$base_size %||% 12) * 0.9))
  patchwork::wrap_plots(p, q, nrow = 1, widths = c(1, 1.6))
}

# Example ----------------------------------------------------------------------------------
# Simulated teaching data set built to show every MIQE 2.0 element: heat-shock response in
# a cell line, 3 groups x 4 biological replicates x 3 technical replicates, two target genes,
# three candidate reference genes (one slightly heat-responsive), ten-fold standard curves,
# NTC and no-RT controls, and two plates joined by an inter-run calibrator.
qpcr_example <- function() {
  old <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()) else NULL
  on.exit(if (!is.null(old)) assign(".Random.seed", old, envir = globalenv()))
  set.seed(2025)
  genes <- c("ACTB", "GAPDH", "RPL13A", "HSPA1A", "DNAJB1")
  E <- c(ACTB = 1.96, GAPDH = 1.93, RPL13A = 1.90, HSPA1A = 1.86, DNAJB1 = 1.97)
  base <- c(ACTB = 5.6, GAPDH = 5.3, RPL13A = 5.0, HSPA1A = 2.9, DNAJB1 = 3.6)       # log10 copies per reaction
  icpt <- 37.4                                                                        # Cq of a single copy (approx.)
  fold <- list(Control = c(1, 1, 1, 1, 1), `Heat 1 h` = c(1, 1, 0.85, 24, 4.5), `Heat 4 h` = c(1, 1, 0.8, 9, 2.8))
  plate_shift <- c(ACTB = 0.30, GAPDH = 0.45, RPL13A = 0.20, HSPA1A = -0.55, DNAJB1 = 0.75)   # plate 2 threshold offsets
  cq_of <- function(g, copies, plate) {
    if (copies < 1) return(NA_real_)
    icpt - log10(copies) / log10(E[[g]]) + (plate == "Plate 2") * plate_shift[[g]] + stats::rnorm(1, 0, 0.1)
  }
  rows <- list(); add <- function(...) rows[[length(rows) + 1]] <<- data.frame(..., stringsAsFactors = FALSE, check.names = FALSE)
  samples <- data.frame(Sample = c(sprintf("Ctrl-%d", 1:4), sprintf("H1-%d", 1:4), sprintf("H4-%d", 1:4)),
                        Group = rep(c("Control", "Heat 1 h", "Heat 4 h"), each = 4),
                        Plate = c(rep("Plate 1", 4), "Plate 1", "Plate 1", "Plate 2", "Plate 2", rep("Plate 2", 4)), stringsAsFactors = FALSE)
  input <- stats::rnorm(nrow(samples), 0, 0.18)                                       # RNA input / RT yield, log10
  for (i in seq_len(nrow(samples))) for (gi in seq_along(genes)) {
    g <- genes[gi]; bio <- stats::rnorm(1, 0, 0.09)
    n0 <- 10^(base[[g]] + input[i] + bio) * fold[[samples$Group[i]]][gi]
    for (r in 1:3) add(Well = "", Run = samples$Plate[i], Sample = samples$Sample[i], Group = samples$Group[i], Gene = g,
                       Type = "Unknown", Cq = round(cq_of(g, stats::rpois(1, n0), samples$Plate[i]), 2), Quantity = NA)
  }
  for (pl in c("Plate 1", "Plate 2")) for (g in genes) for (r in 1:3)
    add(Well = "", Run = pl, Sample = "IRC", Group = "", Gene = g, Type = "IRC", Cq = round(cq_of(g, stats::rpois(1, 10^(base[[g]] - 0.3)), pl), 2), Quantity = NA)
  for (g in genes) for (q in 10^(6:0)) for (r in 1:3)
    add(Well = "", Run = "Plate 1", Sample = sprintf("Std %g", q), Group = "", Gene = g, Type = "Standard",
        Cq = round(cq_of(g, stats::rpois(1, q), "Plate 1"), 2), Quantity = q)
  for (pl in c("Plate 1", "Plate 2")) for (g in genes) for (r in 1:2)
    add(Well = "", Run = pl, Sample = "NTC", Group = "", Gene = g, Type = "NTC",
        Cq = if (g == "HSPA1A" && pl == "Plate 1" && r == 2) 38.6 else NA, Quantity = NA)
  for (s in c("Ctrl-1", "H1-1")) for (g in genes)
    add(Well = "", Run = "Plate 1", Sample = s, Group = "", Gene = g, Type = "NoRT", Cq = if (g == "GAPDH") round(35.9 + stats::rnorm(1, 0, 0.3), 2) else NA, Quantity = NA)
  d <- do.call(rbind, rows)
  d$Well <- stats::ave(seq_len(nrow(d)), d$Run, FUN = function(i) { k <- seq_along(i) - 1; sprintf("%s%02d", LETTERS[k %/% 24 + 1], k %% 24 + 1) })
  d$Cq <- ifelse(is.na(d$Cq), "Undetermined", formatC(d$Cq, format = "f", digits = 2))
  d$Quantity <- ifelse(is.na(d$Quantity), "", format(d$Quantity, scientific = FALSE, trim = TRUE))
  d
}

QPCR_EXAMPLE_INFO <- list(
  label = "Heat-shock response in a human cell line (simulated teaching data)",
  what = "HSPA1A and DNAJB1 after 1 h and 4 h at 42 \u00b0C vs 37 \u00b0C; 4 biological \u00d7 3 technical replicates; ACTB, GAPDH and RPL13A as candidate reference genes; standard curves, NTC and no-RT controls; two plates linked by an inter-run calibrator.",
  source = "Simulated by Plotwise with realistic efficiencies, Poisson sampling at low copy numbers and plate-specific threshold offsets. Not real measurements: use it to learn the workflow, not as evidence."
)

# "Edit in Graph editor" for the expression graph: log2 relative quantities (control mean = 0) per
# biological sample, one panel per gene when several genes are shown. Means and 95% CIs of log2
# values are the geometric means and CIs the qPCR page draws; the axis is labelled as fold change
# (y_num_fmt = "fold_log2"). Significance stays on the qPCR page (per-gene tests on log2 values).
qpcr_handoff <- function(res, genes = NULL, error = "ci") {
  x <- res$nrq; if (is.null(x) || !nrow(x)) return(NULL)
  genes <- intersect(genes %||% res$targets, res$targets); if (!length(genes)) return(NULL)
  x <- x[x$Gene %in% genes & is.finite(x$log2NRQ), , drop = FALSE]
  ctrl <- tapply(x$log2NRQ[x$Group == res$control], as.character(x$Gene[x$Group == res$control]), mean)
  x$rel <- x$log2NRQ - unname(ctrl[as.character(x$Gene)])
  grp <- factor(as.character(x$Group), levels = unique(c(res$control, levels(factor(x$Group)))))
  spec <- list(error = switch(error, ci = "ci95", sd = "sd", none = "none", "ci95"), center = "mean", y_num_fmt = "fold_log2",
               y_title = sprintf("Relative expression (%s = 1)", res$control), hline_y = 0, y_from_zero = FALSE, sig_show = FALSE,
               caption_custom = switch(error, sd = "Geometric mean with geometric SD (log2 scale)", none = "Geometric mean (log2 scale)", "Geometric mean with 95% CI (log2 scale)"))
  if (length(genes) == 1L) {
    cols <- split(x$rel, droplevels(grp)); mx <- max(lengths(cols))
    wide <- as.data.frame(lapply(cols, function(v) c(v, rep(NA_real_, mx - length(v)))), check.names = FALSE)
    return(list(tbl = list(type = "column", paired = FALSE, data = wide), spec = c(spec, list(graph_type = "dot", title = genes))))
  }
  d <- data.frame(Gene = factor(as.character(x$Gene), levels = genes), Group = grp, Value = x$rel)
  d <- d[order(d$Gene, d$Group), ]; d$Gene <- as.character(d$Gene); d$Group <- as.character(d$Group)
  list(tbl = list(type = "grouped", paired = FALSE, data = d), spec = c(spec, list(graph_type = "grouped_dot", panels = TRUE)))
}
