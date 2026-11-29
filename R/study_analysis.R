# Analysis chosen from the study description (docs/STUDY_DESIGN_ENGINE.md, phase 3). Shiny-free.
# Explicit rules pick the model family and its terms from the declared roles; the formula is built
# from the roles (never searched for), shown to the user and written into a reproducible R script.
#
# Rules (first that applies; each with its reason and source):
#  * one value per unit, numbers      -> linear model, Type III F tests (sum-to-zero contrasts)
#  * several rows per unit, numbers   -> linear mixed model, random intercept per unit (nlme)
#                                        (Pinheiro & Bates 2000; Aarts et al. 2014)
#  * repeated over time               -> time in the model (as categories when it has 6 or fewer
#                                        values, a Plotwise convention; otherwise a straight-line
#                                        trend); summary measures as the simpler alternative (Matthews et al. 1990)
#  * x out of n                       -> binomial model on the counts, not ANOVA on percentages
#                                        (Warton & Hui 2011); unit random effect when units repeat
#  * counts                           -> Poisson; negative binomial when overdispersed
#  * yes / no                         -> logistic model; unit random effect when units repeat (Bolker et al. 2009)
#  * score / ordered category         -> proportional odds model (one row per unit only)
#  * time to event                    -> Cox model; robust (clustered) errors when a unit has several rows
#  * blocks / batches                 -> random effect when 5 or more levels, otherwise a fixed effect
#                                        (Plotwise convention, stated in the output)
#  * several outcomes                 -> main p values adjusted by Holm's method

STUDY_REPEATED_MAX_LEVELS <- 6L   # Plotwise convention: repeated times with up to 6 values are categories
STUDY_BLOCK_RANDOM_MIN <- 5L      # Plotwise convention: blocks with 5+ levels are random effects
STUDY_OVERDISP <- 1.5             # Plotwise convention: Pearson dispersion above 1.5 counts as overdispersion
STUDY_MAX_INTERACT <- 3L          # interactions among at most the first 3 design factors

safe_name <- function(x) make.names(x, unique = TRUE)

# Sum-to-zero contrasts are stored on the factors; refits inside car::Anova() and emmeans then
# say "contrasts dropped from factor ...", which is harmless. Only that message is muffled.
muffle_contrasts <- function(expr) withCallingHandlers(expr, warning = function(w)
  if (grepl("contrasts dropped from factor", conditionMessage(w), fixed = TRUE)) invokeRestart("muffleWarning"))

# Build the model frame and the formula for one outcome. Returns a list describing the model.
study_model_spec <- function(d, st, outcome = NULL) {
  d <- as.data.frame(d, check.names = FALSE, stringsAsFactors = FALSE)
  s <- study_structure(d, st); r <- st$roles
  oc <- r[r$role == "outcome", , drop = FALSE]
  if (!nrow(oc)) stop("Choose an outcome in 'Describe your study'.", call. = FALSE)
  o <- if (is.null(outcome)) oc[1, ] else oc[oc$column == outcome, , drop = FALSE][1, ]
  kind <- if (is.na(o$kind)) "number" else o$kind
  if (kind %in% c("x_of_n", "time_event") && (is.na(o$partner) || !o$partner %in% names(d)))
    stop(sprintf("'%s' needs its %s column (Describe your study).", o$column, if (kind == "x_of_n") "Total" else "Event"), call. = FALSE)
  num <- function(v) suppressWarnings(as.numeric(as.character(v)))
  fac <- function(v) { v <- trimws(as.character(v)); factor(v, levels = unique(v[!is.na(v) & v != ""])) }

  fx <- c(s$between, s$within)                         # design factors
  cov <- cols_with(st, "covariate"); blk <- cols_with(st, "block")
  rep_c <- s$repeated; reasons <- character(); refs <- character(); notes <- character()
  m <- data.frame(.unit = factor(s$unit_id), row.names = NULL)
  nm_map <- c()                                        # safe name -> original column
  add_col <- function(orig, v) { k <- safe_name(c(names(m), orig))[ncol(m) + 1]; m[[k]] <<- v; nm_map[k] <<- orig; k }
  y <- add_col(o$column, num(d[[o$column]]))
  n_col <- if (kind == "x_of_n") add_col(o$partner, num(d[[o$partner]])) else NULL
  ev_col <- if (kind == "time_event") add_col(o$partner, num(d[[o$partner]])) else NULL
  f_terms <- vapply(fx, function(f) add_col(f, fac(d[[f]])), "")
  rep_term <- NULL
  if (!is.na(rep_c)) {
    rv <- num(d[[rep_c]]); lev <- length(unique(stats::na.omit(trimws(as.character(d[[rep_c]])))))
    if (lev <= STUDY_REPEATED_MAX_LEVELS || anyNA(rv[!is.na(d[[rep_c]])])) {
      rep_term <- add_col(rep_c, fac(d[[rep_c]]))
      if (!is.factor(m[[rep_term]]) || all(!is.na(rv))) m[[rep_term]] <- factor(m[[rep_term]], levels = unique(as.character(d[[rep_c]])[order(rv)]))
      reasons <- c(reasons, sprintf("%s has %d values, so each time point is estimated separately (Plotwise convention: up to %d values are categories).", rep_c, lev, STUDY_REPEATED_MAX_LEVELS))
    } else {
      rep_term <- add_col(rep_c, rv)
      reasons <- c(reasons, sprintf("%s has %d values, so it enters as a straight-line trend (slope per group).", rep_c, lev))
    }
  }
  cov_terms <- vapply(cov, function(c) { v <- num(d[[c]]); present <- !is.na(d[[c]]) & trimws(as.character(d[[c]])) != ""
    add_col(c, if (all(!is.na(v[present]))) v else fac(d[[c]])) }, "")              # numbers stay numeric; text covariates are categories
  blk_terms <- vapply(blk, function(b) add_col(b, fac(d[[b]])), "")
  design <- c(f_terms, rep_term)
  inter <- utils::head(design, STUDY_MAX_INTERACT); extra <- setdiff(design, inter)
  rhs_fixed <- c(if (length(inter)) paste(inter, collapse = " * "), extra, cov_terms)
  rand_blk <- blk_terms[vapply(blk_terms, function(b) nlevels(m[[b]]) >= STUDY_BLOCK_RANDOM_MIN, TRUE)]
  rhs_fixed <- c(rhs_fixed, setdiff(blk_terms, rand_blk))
  if (length(blk_terms)) reasons <- c(reasons, sprintf("Batches: %s (Plotwise convention: %d or more levels are a random effect, fewer a fixed effect).",
    paste(sprintf("%s as a %s effect", nm_map[blk_terms], ifelse(blk_terms %in% rand_blk, "random", "fixed")), collapse = "; "), STUDY_BLOCK_RANDOM_MIN))
  if (!length(rhs_fixed)) rhs_fixed <- "1"
  repeated_units <- !is.na(s$unit) && max(s$rows_per_unit) > 1
  if (length(cov_terms)) reasons <- c(reasons, sprintf("Adjusted for %s.", paste(nm_map[cov_terms], collapse = ", ")))
  if (length(inter) > 1) reasons <- c(reasons, sprintf("%s are in the model with their interaction%s (does the effect of one depend on the other?).", paste(nm_map[inter], collapse = " and "), if (length(inter) > 2) "s" else ""))
  if (length(extra)) notes <- c(notes, sprintf("Only the first %d design factors interact; %s %s added without interactions.", STUDY_MAX_INTERACT, paste(nm_map[extra], collapse = ", "), if (length(extra) == 1) "is" else "are"))

  family <- switch(kind, number = "gaussian", count = "poisson", binary = "binomial", x_of_n = "binomial", ordinal = "ordinal", time_event = "cox")
  lhs <- switch(kind, x_of_n = sprintf("cbind(%s, %s - %s)", y, n_col, y), time_event = sprintf("survival::Surv(%s, %s)", y, ev_col), y)
  if (kind == "binary") { yy <- m[[y]]; if (!all(yy %in% c(0, 1, NA))) { lv <- unique(stats::na.omit(trimws(as.character(d[[o$column]])))); m[[y]] <- as.integer(trimws(as.character(d[[o$column]])) == lv[length(lv)]) } }
  if (kind == "ordinal") m[[y]] <- factor(d[[o$column]], levels = sort(unique(stats::na.omit(d[[o$column]]))), ordered = TRUE)
  engine <- if (family == "cox") "coxph" else if (family == "ordinal") "polr"
            else if (repeated_units || length(rand_blk)) (if (family == "gaussian") "lme" else "glmer") else if (family == "gaussian") "lm" else "glm"
  if (engine == "lme" && length(rand_blk)) {          # nlme handles nested random effects only
    nested <- all(tapply(as.character(m[[rand_blk[1]]]), m$.unit, function(x) length(unique(x))) == 1)
    if (!nested || length(rand_blk) > 1) engine <- "lmer"
  }
  if (family == "ordinal" && repeated_units) stop("A score with several rows per unit needs an ordinal mixed model, which Plotwise does not fit. Average or take the median per unit first, or analyse the score as a number.", call. = FALSE)
  random <- c(if (repeated_units && engine != "coxph") ".unit", rand_blk)
  keep <- stats::complete.cases(m[c(y, n_col, ev_col, f_terms, rep_term, cov_terms, blk_terms)])
  if (kind == "x_of_n") keep <- keep & m[[n_col]] > 0 & m[[y]] >= 0 & m[[y]] <= m[[n_col]]
  dropped <- sum(!keep); m <- droplevels(m[keep, , drop = FALSE])
  for (k in names(m)) if (is.factor(m[[k]]) && !is.ordered(m[[k]]) && nlevels(m[[k]]) >= 2) stats::contrasts(m[[k]]) <- stats::contr.sum(nlevels(m[[k]]))

  reasons <- c(switch(kind,
      number = if (engine %in% c("lme", "lmer")) sprintf("Several rows come from each %s, so a linear mixed model with a random intercept per %s uses every row without pseudoreplication.", st$unit_name, st$unit_name)
               else sprintf("One value per %s: a linear model (ANOVA / ANCOVA).", if (is.na(s$unit)) "row" else st$unit_name),
      count = "The outcome is a count: a Poisson model (switched to negative binomial if the counts vary more than Poisson allows).",
      binary = "The outcome is yes / no: a logistic model.",
      x_of_n = sprintf("The outcome is %s out of %s: a binomial model on the counts, which weights each row by its total, instead of ANOVA on percentages.", o$column, o$partner),
      ordinal = "The outcome is a score or ordered category: a proportional odds model.",
      time_event = sprintf("The outcome is time to event: a Cox proportional hazards model%s.", if (repeated_units) sprintf(" with robust standard errors clustered by %s", st$unit_name) else "")),
    if (engine == "glmer") sprintf("Rows from the same %s are not independent, so the %s has a random intercept per %s.", st$unit_name, if (kind == "x_of_n") "binomial model" else "model", st$unit_name),
    reasons)
  refs <- c("lazic2018", switch(engine, lme = c("pinheiro_bates", "nlme_pkg", "aarts2014"), lmer = c("bates2015", "aarts2014"), glmer = c("bates2015", "bolker2009"), coxph = c("cox", "survival_pkg"), polr = c("mccullagh1980", "venables2002"), NULL),
            if (kind == "x_of_n") "warton2011", if (!is.na(rep_c)) "matthews1990", "fox_weisberg2019", "emmeans")
  list(outcome = o$column, kind = kind, family = family, engine = engine, data = m, y = y, n_col = n_col, ev_col = ev_col,
       lhs = lhs, rhs_fixed = rhs_fixed, random = random, factors = f_terms, repeated = rep_term, covariates = cov_terms, blocks = blk_terms,
       name_map = nm_map, reasons = reasons, notes = notes, refs = unique(refs), dropped = dropped, unit_name = st$unit_name, structure = s)
}

study_formula_text <- function(sp) {
  fx <- paste(sp$lhs, "~", paste(sp$rhs_fixed, collapse = " + "))
  if (sp$engine == "coxph" && ".unit" %in% c(sp$random, if (sp$structure$n_units < sp$structure$n_rows) ".unit")) fx <- paste(fx, "+ cluster(.unit)")
  if (sp$engine %in% c("lmer", "glmer")) fx <- paste(fx, "+", paste(sprintf("(1 | %s)", sp$random), collapse = " + "))
  fx
}

# Readable formula with the user's column names.
study_formula_label <- function(sp) {
  f <- study_formula_text(sp); if (sp$engine == "lme") f <- paste0(f, sprintf("; random intercept: %s", paste(sp$random, collapse = " / ")))
  for (k in names(sp$name_map)[order(-nchar(names(sp$name_map)))]) f <- gsub(sprintf("(?<![A-Za-z0-9._])%s(?![A-Za-z0-9._])", gsub(".", "\\.", k, fixed = TRUE)), sprintf("`%s`", sp$name_map[[k]]), f, perl = TRUE)
  gsub(".unit", sp$unit_name, f, fixed = TRUE)
}

pearson_dispersion <- function(fit) { r <- stats::residuals(fit, type = "pearson"); sum(r^2, na.rm = TRUE) / max(1, stats::df.residual(fit)) }

# Fit the model; returns list(fit, engine (possibly switched), notes).
study_fit <- function(sp) {
  m <- sp$data; f <- stats::as.formula(study_formula_text(sp)); notes <- character()
  w <- character(); wh <- function(w0) { w <<- c(w, conditionMessage(w0)); invokeRestart("muffleWarning") }
  fit <- suppressMessages(withCallingHandlers(switch(sp$engine,
    lm = stats::lm(f, data = m),
    lme = { rnd <- stats::as.formula(paste("~ 1 |", paste(rev(sp$random), collapse = "/")))
            nlme::lme(f, random = rnd, data = m, method = "REML", na.action = stats::na.omit) },
    lmer = lme4::lmer(f, data = m, REML = TRUE),
    glm = stats::glm(f, data = m, family = sp$family),
    glmer = lme4::glmer(f, data = m, family = sp$family, control = lme4::glmerControl(optimizer = "bobyqa")),
    polr = MASS::polr(f, data = m, Hess = TRUE),
    coxph = survival::coxph(f, data = m)), warning = wh))
  engine <- sp$engine
  if (sp$family == "poisson") {
    dsp <- pearson_dispersion(fit)
    if (dsp > STUDY_OVERDISP) {
      notes <- c(notes, sprintf("Counts vary more than a Poisson model allows (dispersion %.2f > %.1f, Plotwise convention): a negative binomial model is used instead.", dsp, STUDY_OVERDISP))
      fit <- suppressMessages(withCallingHandlers(if (engine == "glmer") lme4::glmer.nb(f, data = m) else MASS::glm.nb(f, data = m), warning = wh))
      engine <- if (engine == "glmer") "glmer.nb" else "glm.nb"
    }
  }
  if (sp$family == "binomial" && engine == "glm" && sp$kind == "x_of_n") {
    dsp <- pearson_dispersion(fit)
    if (dsp > STUDY_OVERDISP) {
      notes <- c(notes, sprintf("Counts vary between rows more than a binomial model allows (dispersion %.2f > %.1f, Plotwise convention): a quasi-binomial model (wider confidence intervals) is used.", dsp, STUDY_OVERDISP))
      fit <- stats::glm(f, data = m, family = stats::quasibinomial()); engine <- "quasibinomial"
    }
  }
  if (engine %in% c("lmer", "glmer", "glmer.nb") && lme4::isSingular(fit)) notes <- c(notes, sprintf("The %s-to-%s variation was estimated as zero (singular fit): the random effect adds nothing, and results are close to a model without it.", sp$unit_name, sp$unit_name))
  if (length(w)) notes <- c(notes, sprintf("Model warning: %s", unique(w)[1]))
  list(fit = fit, engine = engine, notes = notes)
}

# Tests of each term: data.frame(Term, Statistic, Test, df, p_value)
study_tests <- function(fit, engine) {
  if (engine == "lme") {
    a <- stats::anova(fit, type = "marginal"); a <- a[rownames(a) != "(Intercept)", , drop = FALSE]
    return(data.frame(Term = rownames(a), Statistic = a$`F-value`, Test = "F", df = sprintf("%d, %d", a$numDF, a$denDF), p_value = a$`p-value`, row.names = NULL))
  }
  test <- switch(engine, lm = "F", glm = "LR", quasibinomial = "F", glm.nb = "LR", coxph = if (!is.null(fit$naive.var)) "Wald" else "LR", "Chisq")
  a <- if (engine %in% c("lmer", "glmer", "glmer.nb")) car::Anova(fit, type = 3) else car::Anova(fit, type = 3, test.statistic = test)
  a <- as.data.frame(a); a <- a[!rownames(a) %in% c("(Intercept)", "Residuals"), , drop = FALSE]
  stat_col <- intersect(c("F value", "F values", "LR Chisq", "Chisq", "F"), names(a))[1]
  p_col <- intersect(c("Pr(>F)", "Pr(>Chisq)"), names(a))[1]
  df_col <- intersect(c("Df", "df"), names(a))[1]
  data.frame(Term = rownames(a), Statistic = a[[stat_col]], Test = sub(" values?$", "", stat_col), df = as.character(a[[df_col]]), p_value = a[[p_col]], row.names = NULL)
}

# Estimated means (response scale) and pairwise comparisons of the main factor (within each time
# point when time is in the model), Tukey-adjusted.
study_contrasts <- function(fit, sp, engine) {
  main <- sp$factors[1]; by <- if (!is.null(sp$repeated) && is.factor(sp$data[[sp$repeated]])) sp$repeated else NULL
  if (is.na(main) || is.null(main)) { if (is.null(by)) return(NULL); main <- by; by <- NULL }
  type <- if (engine %in% c("lm", "lme", "lmer")) NULL else "response"
  em <- tryCatch(suppressWarnings(suppressMessages(emmeans::emmeans(fit, stats::as.formula(paste("~", main, if (!is.null(by)) paste("|", by))), data = sp$data))), error = function(e) NULL)
  if (is.null(em)) return(NULL)
  sm <- function(x) as.data.frame(if (is.null(type)) summary(x, infer = TRUE) else summary(x, infer = TRUE, type = type))
  means <- sm(em); means <- means[setdiff(names(means), c("t.ratio", "z.ratio", "p.value", "null"))]   # a test of "mean = 0" means nothing here
  pw <- sm(graphics::pairs(em, adjust = "tukey"))
  ren <- function(x) { for (k in intersect(names(x), names(sp$name_map))) names(x)[names(x) == k] <- sp$name_map[[k]]; x }
  list(main = sp$name_map[[main]], by = if (!is.null(by)) sp$name_map[[by]], means = ren(means), pairs = ren(pw))
}

study_checks_model <- function(fit, sp, engine) {
  out <- list(); add <- function(check, status, detail) out[[length(out) + 1]] <<- data.frame(check = check, status = status, detail = detail, stringsAsFactors = FALSE)
  if (engine %in% c("lm", "lme", "lmer")) {
    r <- stats::residuals(fit); r <- r[is.finite(r)]
    p <- if (length(r) >= 3 && length(r) <= 5000 && stats::sd(r) > 0) stats::shapiro.test(r)$p.value else NA
    add("Normality of residuals", if (is.na(p) || p > 0.05 || length(r) >= LARGE_N_CLT) "ok" else "warn",
        if (is.na(p)) "could not test" else sprintf("Shapiro-Wilk p = %s%s", fmt_p(p), if (p <= 0.05 && length(r) >= LARGE_N_CLT) " (large sample: the model is robust to this)" else if (p <= 0.05) "; consider a transformation or a different outcome type" else ""))
    grp <- if (length(sp$factors)) interaction(sp$data[sp$factors], drop = TRUE) else NULL
    if (!is.null(grp)) { sds <- tapply(r, grp[seq_along(r)], stats::sd); sds <- sds[is.finite(sds) & sds > 0]
      if (length(sds) > 1) { ratio <- max(sds) / min(sds); add("Equal spread", if (ratio <= 3) "ok" else "warn", sprintf("largest / smallest residual SD = %.2f%s", ratio, if (ratio > 3) " (above 3: spread differs a lot between groups)" else "")) } }
  }
  if (engine %in% c("glm", "glmer") && sp$family %in% c("binomial", "poisson")) {
    dsp <- pearson_dispersion(fit); add("Dispersion", if (dsp <= STUDY_OVERDISP) "ok" else "warn", sprintf("Pearson dispersion = %.2f", dsp))
  }
  if (engine == "coxph") {
    z <- tryCatch(survival::cox.zph(fit), error = function(e) NULL)
    if (!is.null(z)) { p <- z$table["GLOBAL", "p"]; add("Proportional hazards", if (p > 0.05) "ok" else "warn", sprintf("Schoenfeld global test p = %s", fmt_p(p))) }
  }
  n_u <- sp$structure$n_units; add("Units used", "ok", sprintf("%d %s, %d rows%s", n_u, plural_word(n_u, sp$unit_name), nrow(sp$data), if (sp$dropped) sprintf(" (%d rows with missing values left out)", sp$dropped) else ""))
  do.call(rbind, out)
}

ENGINE_LABEL <- c(lm = "Linear model (ANOVA / ANCOVA)", lme = "Linear mixed model (REML, nlme)", lmer = "Linear mixed model (REML, lme4)",
                  glm = "Generalized linear model", glmer = "Generalized linear mixed model (lme4)", glm.nb = "Negative binomial model",
                  glmer.nb = "Negative binomial mixed model (lme4)", quasibinomial = "Quasi-binomial model", polr = "Proportional odds model", coxph = "Cox proportional hazards model")

# Analyse one outcome. Returns the result list used by the interface, the graph and the record.
study_analyse_one <- function(d, st, outcome = NULL, alpha = 0.05) {
  sp <- study_model_spec(d, st, outcome)
  ft <- study_fit(sp)
  tests <- tryCatch(muffle_contrasts(study_tests(ft$fit, ft$engine)), error = function(e) e)
  if (inherits(tests, "error") && grepl("aliased|singular|rank", conditionMessage(tests), ignore.case = TRUE) && any(grepl("*", sp$rhs_fixed, fixed = TRUE))) {
    # some combinations of the factors have no data: the interaction cannot be estimated, so only main effects are kept
    sp$rhs_fixed <- unlist(strsplit(sp$rhs_fixed, " * ", fixed = TRUE))
    sp$notes <- c(sp$notes, "Some combinations of the factors have no data, so their interaction cannot be estimated: the model has main effects only.")
    ft <- study_fit(sp); tests <- muffle_contrasts(study_tests(ft$fit, ft$engine))
  } else if (inherits(tests, "error")) stop(conditionMessage(tests), call. = FALSE)
  for (k in names(sp$name_map)) tests$Term <- gsub(sprintf("(?<![A-Za-z0-9._])%s(?![A-Za-z0-9._])", gsub(".", "\\.", k, fixed = TRUE)), sp$name_map[[k]], tests$Term, perl = TRUE)
  tests$Term <- gsub(":", " \u00d7 ", tests$Term, fixed = TRUE)
  ct <- tryCatch(suppressWarnings(study_contrasts(ft$fit, sp, ft$engine)), error = function(e) NULL)   # emmeans notes that sum contrasts are dropped: harmless
  ck <- muffle_contrasts(study_checks_model(ft$fit, sp, ft$engine))
  main_p <- if (length(sp$factors)) tests$p_value[tests$Term == sp$name_map[[sp$factors[1]]]][1] else NA_real_
  summ <- c(sprintf("%s: %s.", sp$outcome, ENGINE_LABEL[[ft$engine]]),
            vapply(seq_len(nrow(tests)), function(i) sprintf("%s: %s, p %s%s.", tests$Term[i],
              if (tests$Test[i] == "F") sprintf("F(%s) = %.2f", tests$df[i], tests$Statistic[i]) else sprintf("%s = %.2f (df %s)", if (tests$Test[i] %in% c("LR", "LR Chisq")) "LR \u03c7\u00b2" else "\u03c7\u00b2", tests$Statistic[i], tests$df[i]),
              p_eq(tests$p_value[i]), if (!is.na(tests$p_value[i]) && tests$p_value[i] < alpha) " (significant)" else ""), ""))
  list(outcome = sp$outcome, kind = sp$kind, engine = ft$engine, model_label = ENGINE_LABEL[[ft$engine]], formula = study_formula_label(sp),
       formula_r = study_formula_text(sp), reasons = sp$reasons, notes = c(sp$notes, ft$notes), tests = tests, contrasts = ct, checks = ck,
       summary = summ, main_p = main_p, refs = sp$refs, spec = sp, fit = ft$fit, alpha = alpha)
}

# Analyse every outcome of the study; main p values (first factor) adjusted by Holm across outcomes.
study_analyse <- function(d, st, alpha = 0.05) {
  oc <- st$roles$column[st$roles$role == "outcome"]
  if (!length(oc)) stop("Choose an outcome in 'Describe your study'.", call. = FALSE)
  res <- lapply(oc, function(o) tryCatch(study_analyse_one(d, st, o, alpha), error = function(e) list(outcome = o, error = conditionMessage(e))))
  names(res) <- oc
  ok <- vapply(res, function(r) is.null(r$error) && is.finite(r$main_p %||% NA), TRUE)
  if (sum(ok) > 1) {
    adj <- stats::p.adjust(vapply(res[ok], `[[`, 0, "main_p"), "holm")
    for (k in names(adj)) { res[[k]]$main_p_holm <- adj[[k]]
      res[[k]]$notes <- c(res[[k]]$notes, sprintf("%d outcomes were analysed: the %s p value adjusted by Holm's method is %s.", sum(ok), res[[k]]$spec$name_map[[res[[k]]$spec$factors[1]]], fmt_p(adj[[k]]))) }
  }
  attr(res, "study") <- st
  res
}

# Methods paragraph for one result.
study_methods <- function(r) {
  sp <- r$spec
  paste0(sprintf("%s was analysed with a %s", sp$outcome, tolower_first(r$model_label)),
         sprintf(" (model: %s)", r$formula), ". ",
         paste(r$reasons, collapse = " "), " ",
         "Terms were tested with Type III tests using sum-to-zero contrasts", if (r$engine == "lme") " (F tests with nlme denominator degrees of freedom)" else if (r$engine %in% c("lmer", "glmer", "glmer.nb")) " (Wald chi-square tests)" else "", "; ",
         "pairwise comparisons of estimated marginal means were Tukey-adjusted (emmeans). ",
         sprintf("Analyses were performed in Plotwise %s (R %s.%s).", pw_version(), R.version$major, R.version$minor))
}

# Standalone R script reproducing one result from embedded data (base R + the model packages).
study_script <- function(d, r) {
  sp <- r$spec; m <- sp$data
  dd <- m; for (k in names(dd)) if (is.factor(dd[[k]])) dd[[k]] <- as.character(dd[[k]])
  fac_cols <- names(m)[vapply(m, function(v) is.factor(v) && !is.ordered(v), TRUE)]
  lv <- lapply(fac_cols, function(k) levels(m[[k]])); names(lv) <- fac_cols
  pk <- c(switch(r$engine, lme = "nlme", lmer = "lme4", glmer = "lme4", glmer.nb = "lme4", glm.nb = "MASS", polr = "MASS", coxph = "survival", NULL), "car", "emmeans")
  fit_line <- switch(r$engine,
    lm = sprintf("fit <- lm(%s, data = d)", r$formula_r),
    lme = sprintf("fit <- nlme::lme(%s, random = ~ 1 | %s, data = d, method = \"REML\")", r$formula_r, paste(rev(sp$random), collapse = "/")),
    lmer = sprintf("fit <- lme4::lmer(%s, data = d, REML = TRUE)", r$formula_r),
    glm = sprintf("fit <- glm(%s, data = d, family = %s)", r$formula_r, sp$family),
    quasibinomial = sprintf("fit <- glm(%s, data = d, family = quasibinomial())", r$formula_r),
    glm.nb = sprintf("fit <- MASS::glm.nb(%s, data = d)", r$formula_r),
    glmer = sprintf("fit <- lme4::glmer(%s, data = d, family = %s, control = lme4::glmerControl(optimizer = \"bobyqa\"))", r$formula_r, sp$family),
    glmer.nb = sprintf("fit <- lme4::glmer.nb(%s, data = d)", r$formula_r),
    polr = sprintf("fit <- MASS::polr(%s, data = d, Hess = TRUE)", r$formula_r),
    coxph = sprintf("fit <- survival::coxph(%s, data = d)", r$formula_r))
  test_line <- if (r$engine == "lme") "print(anova(fit, type = \"marginal\"))   # Type III F tests"
               else if (r$engine %in% c("lmer", "glmer", "glmer.nb")) "print(car::Anova(fit, type = 3))   # Type III Wald chi-square tests"
               else sprintf("print(car::Anova(fit, type = 3, test.statistic = \"%s\"))", switch(r$engine, lm = "F", quasibinomial = "F", coxph = if (!is.null(r$fit$naive.var)) "Wald" else "LR", "LR"))
  main <- sp$factors[1]; by <- if (!is.null(sp$repeated) && is.factor(m[[sp$repeated]])) sp$repeated else NULL
  em_line <- if (!is.na(main %||% NA)) sprintf("em <- emmeans::emmeans(fit, ~ %s%s%s)\nprint(summary(em, infer = TRUE%s))\nprint(summary(pairs(em, adjust = \"tukey\"), infer = TRUE%s))",
                                                main, if (!is.null(by)) paste(" |", by) else "", if (r$engine %in% c("lm", "lme", "lmer")) "" else ", type = \"response\"",
                                                if (r$engine %in% c("lm", "lme", "lmer")) "" else ", type = \"response\"", if (r$engine %in% c("lm", "lme", "lmer")) "" else ", type = \"response\"") else ""
  c("# Plotwise study analysis: reproducible R script",
    sprintf("# Created %s with Plotwise %s, %s", format(Sys.time(), "%Y-%m-%d %H:%M"), pw_version(), R.version.string),
    sprintf("# Outcome: %s; model: %s", sp$outcome, r$formula),
    sprintf("# Packages: %s", paste(unique(pk), collapse = ", ")),
    "# Column names were made syntactic (make.names); '.unit' identifies the experimental unit.",
    sprintf("d <- read.csv(text = %s, stringsAsFactors = FALSE)", raw_string(exact_csv(dd))),
    if (length(fac_cols)) c(sprintf("for (k in %s) d[[k]] <- factor(d[[k]])", code_vec(fac_cols)),
                            vapply(fac_cols, function(k) sprintf("d[[%s]] <- factor(d[[%s]], levels = %s)", dq(k), dq(k), code_vec(lv[[k]])), "")),
    if (sp$kind == "ordinal") sprintf("d[[%s]] <- factor(d[[%s]], levels = sort(unique(d[[%s]])), ordered = TRUE)", dq(sp$y), dq(sp$y), dq(sp$y)),
    "options(contrasts = c(\"contr.sum\", \"contr.poly\"))   # sum-to-zero contrasts for Type III tests",
    fit_line, test_line, em_line)
}

# The whole record of a study analysis (all outcomes): text + script for each.
study_record <- function(d, res) {
  lapply(res, function(r) if (!is.null(r$error)) list(outcome = r$outcome, error = r$error) else
    list(outcome = r$outcome, methods = study_methods(r), script = paste(study_script(d, r), collapse = "\n"), refs = r$refs))
}
