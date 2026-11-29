# Guided sample size planner -----------------------------------------------------------------
# A step-by-step layer over the calculators in R/power.R for people planning their first study.
# It asks, in order: what is being studied (study system), what one experimental unit is
# (biological vs technical replicates, cages / litters / clutches), what the main question is,
# where the expected effect comes from and how much error is acceptable. It then calls ss_calc()
# and explains the number: why this n, what happens if the assumptions are wrong (sensitivity),
# what power fewer units would give, a justification paragraph for a protocol, ethics or grant
# application, and answers to the questions reviewers usually ask. Shiny-free.
#
# Sources: sample size justification (Lakens 2022), the experimental unit and technical
# replicates (Lazic et al. 2018; Vaux et al. 2012; Blainey et al. 2014), animal experiments
# (Festing & Altman 2002; ARRIVE 2.0, Percie du Sert et al. 2020; resource equation: Arifin &
# Zahiruddin 2017), clustering and the design effect (Killip et al. 2004).

SS_SYSTEMS <- list(
  cells = list(label = "Cell culture or other in vitro work", icon = "flask",
    unit = "independent experiment", units = "independent experiments",
    unit_def = "one culture (or batch of primary cells) prepared, treated and measured independently of the others, usually on a different day or from a different passage, vial or donor",
    bio = c("Cultures started from different vials or passages and treated on different days", "Primary cells from different donors or animals", "Organoids from different starting material"),
    tech = c("Replicate wells on the same plate, treated at the same time", "Several fields or cells imaged in one well", "Triplicate qPCR wells from one RNA sample"),
    cluster = NULL, loss = 10, loss_word = "failed experiments",
    note = "Wells on one plate share the same cells, medium and day, so they are not independent: they are technical replicates. n is the number of times the whole experiment was done independently."),
  rodents = list(label = "Mice or rats", icon = "mouse",
    unit = "animal", units = "animals",
    unit_def = "one animal that received its treatment independently of the others (if the treatment is given to a whole cage or litter, for example in the food or water, the cage or litter is the unit)",
    bio = c("Different animals, each randomly allocated to a group", "Different cages, when the treatment is in the food or water"),
    tech = c("Repeated measurements of the same animal at one time point", "Several cells, sections or fields from one animal", "Duplicate assay wells from one blood sample"),
    cluster = list(name = "cage or litter", names = "cages or litters"), loss = 10, loss_word = "animals lost or excluded",
    note = "ARRIVE 2.0 asks you to state the experimental unit, how the sample size was decided, and how animals were randomised and blinded."),
  fish = list(label = "Zebrafish (embryos, larvae or adults)", icon = "fish",
    unit = "independent unit (larva, dish or clutch)", units = "independent units",
    unit_def = "the thing that was treated independently: a larva if each one is allocated separately and clutches are balanced across groups; a dish or well plate if the treatment is added to the whole dish; a tank for adults sharing water",
    bio = c("Larvae from several clutches, each clutch split across all groups", "Separate dishes or wells, each treated independently", "Separate tanks for adult fish"),
    tech = c("Several measurements of one larva (for example heart rate counted three times)", "Several larvae in one dish when the dish was treated as a whole"),
    cluster = list(name = "dish, clutch or tank", names = "dishes, clutches or tanks"), loss = 15, loss_word = "embryos lost or excluded",
    note = "Larvae from one clutch share parents and conditions. Spread each clutch across all groups, record the clutch, and repeat the experiment with at least two or three independent clutches."),
  flies = list(label = "Drosophila, worms or other small invertebrates", icon = "fly",
    unit = "vial or independent population", units = "vials or independent populations",
    unit_def = "one vial, plate or cohort that was set up and treated independently; flies or worms in the same vial share food and conditions",
    bio = c("Separate vials set up from independent crosses", "Independent cohorts collected on different days"),
    tech = c("Individual flies within one vial", "Repeated assays of the same vial"),
    cluster = list(name = "vial", names = "vials"), loss = 10, loss_word = "vials lost",
    note = "If the treatment is in the food, all flies in a vial share it, so the vial is the unit."),
  humans = list(label = "Human participants or patients", icon = "user",
    unit = "participant", units = "participants",
    unit_def = "one person (if a whole clinic, school or family is allocated to a group, that cluster is the unit)",
    bio = c("Different participants, each randomly allocated or each with their own exposure"),
    tech = c("Repeated measurements of the same participant at one visit", "Duplicate laboratory tests of one blood sample"),
    cluster = list(name = "clinic, ward or family", names = "clinics, wards or families"), loss = 15, loss_word = "dropouts or missing data",
    note = "For clinical studies, follow the relevant reporting guideline (for example CONSORT or STROBE) and register the protocol where required."),
  plants = list(label = "Plants, field or environmental samples", icon = "seedling",
    unit = "plant, pot or plot", units = "plants, pots or plots",
    unit_def = "the plant, pot or plot that received its treatment independently; leaves of one plant, or plants in one tray that was treated as a whole, are not independent",
    bio = c("Separate pots, each randomly assigned", "Separate field plots, arranged in blocks"),
    tech = c("Several leaves from one plant", "Repeated readings of one sample"),
    cluster = list(name = "tray, bench or block", names = "trays, benches or blocks"), loss = 10, loss_word = "samples lost",
    note = "Arrange pots or plots in blocks (for example by bench or field position) and allocate treatments randomly within each block."),
  chem = list(label = "Chemistry, materials or assay development", icon = "vial",
    unit = "independently prepared sample", units = "independently prepared samples",
    unit_def = "one sample or batch prepared from scratch independently of the others; repeated injections or readings of the same preparation measure instrument precision, not sample-to-sample variation",
    bio = c("Separately synthesised batches", "Independently prepared dilutions or extractions"),
    tech = c("Repeated injections of one preparation", "Replicate readings of one cuvette"),
    cluster = NULL, loss = 5, loss_word = "failed preparations",
    note = "Say whether the claim is about the method's repeatability (technical replicates are enough) or about different samples (independent preparations are needed).")
)

# Main questions, in plain words, mapped to a calculator design in SS_DESIGNS
SS_GOALS <- list(
  compare2 = list(label = "Compare a measurement between two groups", hint = "e.g. tumour volume in treated vs control mice", design = "two_means"),
  compare_k = list(label = "Compare a measurement between three or more groups", hint = "e.g. three doses and a vehicle control", design = "anova"),
  paired = list(label = "Measure the same units twice", hint = "before and after, left vs right, two conditions on the same sample", design = "paired"),
  prop2 = list(label = "Compare a yes / no outcome between two groups", hint = "e.g. % of larvae with a malformation", design = "two_props"),
  survival = list(label = "Compare the time until an event", hint = "e.g. survival, time to relapse", design = "survival"),
  corr = list(label = "Detect a relationship between two measurements", hint = "e.g. marker level vs disease score", design = "corr_test"),
  estimate = list(label = "Estimate an average precisely (no comparison)", hint = "e.g. normal range of a new assay", design = "one_mean"),
  estimate_prop = list(label = "Estimate a percentage precisely", hint = "e.g. prevalence, hatching rate", design = "one_prop"),
  diagnostic = list(label = "Check how accurate a diagnostic test is", hint = "sensitivity and specificity", design = "snsp"),
  predict = list(label = "Build a prediction model with several predictors", hint = "logistic regression", design = "logistic"),
  explore = list(label = "Exploratory animal or lab experiment with no estimate of variability", hint = "resource equation; a last resort", design = "animal")
)

# Where the expected effect comes from (only for designs with a difference and an SD)
SS_EFFECT_SOURCES <- c(
  "The smallest difference that would matter (recommended)" = "smallest",
  "A pilot experiment of my own" = "pilot",
  "A published study of a similar experiment" = "literature",
  "A standardised effect size (Cohen's d) only" = "cohen")

ss_goal_choices <- function() stats::setNames(names(SS_GOALS), vapply(SS_GOALS, `[[`, "", "label"))
ss_system_choices <- function() stats::setNames(names(SS_SYSTEMS), vapply(SS_SYSTEMS, `[[`, "", "label"))

# Mean, SD and n from pasted pilot values ("1.2, 3.4 5.6")
ss_parse_values <- function(txt) { v <- suppressWarnings(as.numeric(strsplit(trimws(txt %||% ""), "[,;[:space:]]+")[[1]])); v[is.finite(v)] }

# Pilot data for two groups -> difference, pooled SD, Cohen's d and the 80% upper confidence
# limit of the SD (pilot SDs are imprecise; see the caution text)
ss_pilot <- function(a, b = NULL) {
  a <- ss_parse_values(a); b <- if (!is.null(b)) ss_parse_values(b) else numeric()
  if (length(a) < 2) stop("Enter at least two pilot values for the first group.", call. = FALSE)
  if (length(b) >= 2) {
    df <- length(a) + length(b) - 2
    sp <- sqrt(((length(a) - 1) * stats::var(a) + (length(b) - 1) * stats::var(b)) / df)
    diff <- mean(b) - mean(a)
  } else { df <- length(a) - 1; sp <- stats::sd(a); diff <- NA_real_ }
  ucl80 <- sp * sqrt(df / stats::qchisq(0.2, df))
  list(sd = sp, diff = diff, d = if (is.finite(diff)) diff / sp else NA_real_, n = c(length(a), length(b)), df = df, sd_ucl80 = ucl80)
}

# SD of a unit's mean when each unit is measured m times (technical replicates):
# sqrt(between-unit variance + within-unit variance / m)
ss_effective_sd <- function(sd_between, sd_within, m) sqrt(sd_between^2 + sd_within^2 / m)

# Design effect for clustered allocation (Killip et al. 2004): 1 + (k - 1) * ICC
ss_design_effect <- function(k, icc) 1 + (k - 1) * icc

# Vary the effect and the SD of a design's inputs (for the sensitivity table)
ss_vary <- function(id, p, eff = 1, sdm = 1) {
  q <- p
  switch(id,
    two_means = { q$diff <- p$diff * eff; q$sd <- p$sd * sdm },
    anova = { q$means <- mean(p$means) + (p$means - mean(p$means)) * eff; q$sd <- p$sd * sdm },
    paired = { q$diff <- p$diff * eff; q$sd_d <- p$sd_d * sdm; q$sd_pre <- NA; q$sd_post <- NA },
    two_props = { q$p1 <- p$p0 + (p$p1 - p$p0) * eff },
    survival = { q$m2 <- p$m1 + (p$m2 - p$m1) * eff },
    corr_test = { q$r <- max(-0.99, min(0.99, p$r * eff)) },
    one_mean = { q$precision <- p$precision * eff; q$sd <- p$sd * sdm },
    one_prop = { q$precision <- p$precision * eff },
    NULL)
  q
}

ss_has_sd <- function(id) id %in% c("two_means", "anova", "one_mean")

# The guided plan. `inputs` are the design's own inputs (as for ss_calc); the other arguments
# come from the planner's steps. Returns the calculator result plus explanations.
ss_guide_plan <- function(system = "rodents", goal = "compare2", inputs = list(), alpha = 0.05, power = 0.8, conf = 0.95,
                          dropout = NULL, tech_reps = 1, sd_between = NA, sd_within = NA,
                          cluster = c("none", "within", "whole"), cluster_size = NA, icc = NA,
                          effect_source = "smallest", pilot_n = NA, outcome = "") {
  cluster <- match.arg(cluster)
  S <- SS_SYSTEMS[[system]]; G <- SS_GOALS[[goal]]
  if (is.null(S)) stop("Unknown study system.", call. = FALSE)
  exo <- SS_EXAMPLES[[system]][[goal]]
  if (!is.null(exo$units)) { S$units <- exo$units; S$unit <- exo$unit %||% exo$units; S$loss_word <- exo$loss %||% S$loss_word; S$cluster <- NULL }
  if (is.null(G)) stop("Unknown question.", call. = FALSE)
  id <- G$design; D <- SS_DESIGNS[[id]]
  dropout <- dropout %||% S$loss
  p <- c(inputs, list(alpha = alpha, power = power, conf = conf, dropout = dropout))
  if (!is.null(p$means) && is.character(p$means)) p$means <- ss_parse_values(p$means)
  ex <- ss_example(system, goal)$inputs
  for (inp in D$inputs) if (is.null(p[[inp$id]]) || (length(p[[inp$id]]) == 1 && !is.character(p[[inp$id]]) && is.na(p[[inp$id]]) && !grepl("^Optional", inp$label)))
    p[[inp$id]] <- ex[[inp$id]] %||% inp$value
  if (!is.null(p$means) && is.character(p$means)) p$means <- ss_parse_values(p$means)
  cautions <- character(); why <- character(); refs <- c("lakens2022", D$refs)

  # technical replicates: reduce the SD of each unit's mean when both SDs are known
  tech_reps <- max(1L, as.integer(tech_reps %||% 1))
  tech_tab <- NULL
  if (ss_has_sd(id) && is.finite(sd_between) && is.finite(sd_within) && sd_between > 0 && sd_within >= 0) {
    p$sd <- signif(ss_effective_sd(sd_between, sd_within, tech_reps), 4)
    ms <- sort(unique(c(1, 2, 3, 5, 10, tech_reps)))
    tech_tab <- data.frame(`Technical replicates per unit` = ms,
      `SD of each unit's mean` = signif(ss_effective_sd(sd_between, sd_within, ms), 3),
      `Units needed per group` = vapply(ms, function(m) { q <- p; q$sd <- ss_effective_sd(sd_between, sd_within, m)
        tryCatch(ss_calc(id, q)$groups[[1]], error = function(e) NA_real_) }, 0), check.names = FALSE)
    why <- c(why, sprintf("Each %s is measured %d time%s; with a between-%s SD of %s and a technical SD of %s, the SD of each %s's mean is %s.",
                          S$unit, tech_reps, if (tech_reps > 1) "s" else "", S$unit, signif(sd_between, 3), signif(sd_within, 3), S$unit, signif(p$sd, 3)))
    if (sd_within < sd_between) why <- c(why, "Because most of the variation is between units, more technical replicates barely reduce the number of units needed (see the table).")
  }
  msg <- ss_check(id, p); if (!is.null(msg)) stop(msg, call. = FALSE)
  res <- ss_calc(id, p)
  n_unit <- res$groups[[1]]; n_groups <- if (is.numeric(res$extra$per_group)) res$extra$per_group else length(res$groups)
  per_group_word <- if (D$kind == "test" && n_groups > 1) "per group" else "in total"

  # clustering
  clus <- NULL
  if (!is.null(S$cluster) && cluster != "none") {
    cn <- S$cluster
    if (cluster == "whole") {
      if (is.finite(cluster_size) && cluster_size >= 1) {
        if (is.finite(icc) && icc >= 0) {
          de <- ss_design_effect(cluster_size, icc)
          per_cl <- ceiling(n_unit * de / cluster_size)
          clus <- list(mode = "whole", de = de, clusters = per_cl, size = cluster_size, individuals = per_cl * cluster_size,
                       text = sprintf("The treatment is given to whole %s, so the %s, not the individual, is the experimental unit. With %s per %s and an intracluster correlation of %s, the design effect is %.2f: you need %s %s %s (%s individuals).",
                                      cn$names, cn$name, cluster_size, cn$name, icc, de, per_cl, cn$names, per_group_word, per_cl * cluster_size))
          refs <- c(refs, "killip2004")
        } else {
          clus <- list(mode = "whole", de = NA, clusters = n_unit, size = cluster_size, individuals = n_unit * cluster_size,
                       text = sprintf("The treatment is given to whole %s, so each %s counts as one unit. Without an estimate of how alike individuals in one %s are (the intracluster correlation), the safe assumption is that the %s count is the n: %s %s %s, each with %s individuals (%s individuals, whose average per %s is analysed).",
                                      cn$names, cn$name, cn$name, cn$name, n_unit, cn$names, per_group_word, cluster_size, n_unit * cluster_size, cn$name))
        }
        cautions <- c(cautions, sprintf("More %s help far more than more individuals per %s.", cn$names, cn$name))
      } else cautions <- c(cautions, sprintf("Enter how many individuals share one %s to work out the totals.", cn$name))
    } else {
      clus <- list(mode = "within", text = sprintf("Individuals are allocated separately but housed in %s. Spread every %s across all groups (block on the %s), record it, and include it in the analysis (as a block or random effect). The n stays the number of individuals.", cn$names, cn$name, cn$name))
    }
    refs <- c(refs, "lazic2018")
  }

  # totals including losses
  units_total <- res$total; units_drop <- res$total_drop
  loss_txt <- if (id == "animal") "" else sprintf("Allowing for %s%% %s, start with %s %s in total.", dropout, S$loss_word, fmt_int(units_drop), S$units)
  if (!is.null(clus) && identical(clus$mode, "whole") && is.finite(clus$size %||% NA)) {
    k <- if (D$kind == "test" && n_groups > 1) n_groups else 1
    units_total <- clus$clusters * k; units_drop <- inflate(clus$clusters, dropout) * k
    loss_txt <- sprintf("Allowing for %s%% loss, start with %s %s in total (%s individuals).", dropout, fmt_int(units_drop), S$cluster$names, fmt_int(units_drop * clus$size))
  }
  measurements <- if (tech_reps > 1) sprintf(" With %d technical replicates each, that is %s measurements, but n is still %s.", tech_reps, fmt_int(res$total * tech_reps), fmt_int(res$total)) else ""
  head <- if (id == "animal") sprintf("%s to %s %s per group.", res$extra$nmin, res$extra$nmax, S$units)
          else if (!is.null(clus) && identical(clus$mode, "whole") && is.finite(clus$size %||% NA))
            sprintf("%s %s %s (%s individuals %s).", fmt_int(clus$clusters), S$cluster$names, per_group_word, fmt_int(clus$individuals), per_group_word)
          else sprintf("%s %s %s (total %s).", fmt_int(n_unit), S$units, per_group_word, fmt_int(res$total))

  # why this number
  eff_txt <- ss_effect_sentence(id, p, effect_source, pilot_n)
  why <- c(sprintf("The %s is the experimental unit: %s.", S$unit, S$unit_def),
           if (D$kind == "test") sprintf("The test has a %s%% chance of missing an effect of the size you expect (power %s%%), and a %s chance of a false positive if there is no effect (two-sided \u03b1 = %s).",
                                         round(100 * (1 - power)), round(100 * power), sprintf("%.0f%%", 100 * alpha), alpha),
           if (nzchar(eff_txt)) eff_txt, why,
           sub(" Allowing for.*$", "", res$sentence))

  # sensitivity: effect and SD
  sens <- NULL
  if (D$kind == "test" || id %in% c("one_mean", "one_prop")) {
    effs <- c(0.75, 1, 1.25); sds <- if (ss_has_sd(id) || id == "paired") c(0.8, 1, 1.2) else 1
    grid <- expand.grid(eff = effs, sdm = sds)
    grid$n <- vapply(seq_len(nrow(grid)), function(i) tryCatch({ q <- ss_vary(id, p, grid$eff[i], grid$sdm[i]); if (!is.null(ss_check(id, q))) NA_real_ else ss_calc(id, q)$groups[[1]] }, error = function(e) NA_real_), 0)
    eff_lab <- if (id %in% c("one_mean", "one_prop")) "Precision" else "Effect"
    sens <- data.frame(Scenario = sprintf("%s %s%s", eff_lab, c("25% smaller", "as expected", "25% larger")[match(grid$eff, effs)],
                                          if (length(sds) > 1) sprintf(", SD %s", c("20% smaller", "as expected", "20% larger")[match(grid$sdm, sds)]) else ""),
                       n = grid$n, check.names = FALSE)
    names(sens)[2] <- sprintf("%s needed %s", ss_cap(S$units), per_group_word)
    sens <- sens[order(grid$sdm, grid$eff), , drop = FALSE]
  }

  # power with fewer or more units
  pw_tab <- NULL
  if (!is.null(D$nraw)) {
    ns <- unique(pmax(2, round(n_unit * c(0.5, 0.75, 1, 1.5))))
    pw_tab <- data.frame(n = ns, Power = vapply(ns, function(n) tryCatch(ss_calc(id, c(p, list(n = n)), "power")$power, error = function(e) NA_real_), 0))
    names(pw_tab) <- c(sprintf("%s %s", ss_cap(S$units), per_group_word), "Power")
  }

  # cautions
  if (identical(effect_source, "cohen")) cautions <- c(cautions, "A 'medium' or 'large' standardised effect is a convention, not a justification. Reviewers will ask why that effect matters; base it on the smallest difference that would change a conclusion, or on data (Lakens 2022).")
  if (identical(effect_source, "pilot")) {
    cautions <- c(cautions, "Effects seen in small pilot studies are usually overestimated, and their SDs are imprecise. Using the pilot's effect as the target often gives an underpowered study. Prefer the smallest difference that would matter, and use a pilot only for the SD (consider its upper 80% confidence limit).")
    refs <- c(refs, "button2013")
  }
  if (id == "animal") cautions <- c(cautions, "The resource equation does not use the size of the effect or the variability. Use it only when no estimate is available, and say so in the protocol.")
  if (D$kind == "test" && n_unit < 3) cautions <- c(cautions, "Fewer than 3 units per group gives almost no information about variability; plan at least 3 and check the assumptions.")
  if (goal == "compare_k") cautions <- c(cautions, "The ANOVA calculation is for the overall test. If the key result is one particular comparison (for example dose vs control), plan for that comparison with a two-group calculation at an adjusted \u03b1.")
  if (system %in% c("rodents", "fish")) refs <- c(refs, "arrive2020", "festing2002")
  if (system %in% c("cells", "flies", "plants", "chem") || tech_reps > 1) refs <- c(refs, "vaux2012", "blainey2014")
  if (system %in% c("rodents", "fish", "flies", "cells")) refs <- c(refs, "lazic2018")
  cautions <- c(cautions, "Plan one primary outcome. If several outcomes are equally important, the sample size should be calculated for each (or with an adjusted \u03b1), and the largest n used.")

  plan <- list(S = S, system = system, goal = goal, design = id, res = res, p = p, head = head, n_unit = n_unit, per_group_word = per_group_word,
               units_total = units_total, units_drop = units_drop, loss_txt = loss_txt, measurements = measurements, tech_reps = tech_reps,
               tech_tab = tech_tab, cluster = clus, why = why, sensitivity = sens, power_table = pw_tab, cautions = cautions,
               effect_source = effect_source, outcome = outcome, refs = unique(refs))
  plan$power_at <- function(n) if (is.null(D$nraw)) NA_real_ else tryCatch(ss_calc(id, c(p, list(n = n)), "power")$power, error = function(e) NA_real_)
  plan$reality <- ss_reality_check(plan)
  plan$justification <- ss_justification(plan)
  plan$defend <- ss_defend(plan)
  plan
}

ss_cap <- function(x) paste0(toupper(substr(x, 1, 1)), substr(x, 2, nchar(x)))

# Design described in words, for the justification paragraph
ss_design_phrase <- function(id) switch(id,
  two_means = "a comparison of two independent means", anova = "a comparison of three or more means (one-way ANOVA)",
  paired = "a comparison of paired means", rm = "a comparison of two means with repeated measurements",
  two_props = "a comparison of two independent proportions", mcnemar = "a comparison of two paired proportions (McNemar test)",
  survival = "a comparison of survival between two groups (log-rank test)", corr_test = "detecting a Pearson correlation",
  tolower(SS_DESIGNS[[id]]$label %||% id))

# "Machin et al. 2009" style short citation from REFS keys
ss_short_cite <- function(keys) vapply(keys[keys %in% names(REFS)], function(k) { t <- REFS[[k]]
  au <- sub("^([^ ,]+).*$", "\\1", t); n_au <- length(strsplit(sub("\\..*$", "", t), ",")[[1]])
  yr <- regmatches(t, regexpr("(19|20)[0-9]{2}", t))
  sprintf("%s%s %s", au, if (n_au > 1) " et al." else "", if (length(yr)) yr else "") }, "")

# One sentence on where the effect came from
ss_effect_sentence <- function(id, p, src, pilot_n = NA) {
  eff <- switch(id,
    two_means = sprintf("a difference of %s with an SD of %s (standardised effect d = %.2f)", signif(p$diff, 3), signif(p$sd, 3), abs(p$diff / p$sd)),
    paired = sprintf("a mean change of %s", signif(p$diff, 3)),
    anova = sprintf("group means of %s with an SD of %s", paste(signif(p$means, 3), collapse = ", "), signif(p$sd, 3)),
    two_props = sprintf("a change from %s%% to %s%%", signif(100 * p$p0, 3), signif(100 * p$p1, 3)),
    survival = sprintf("median times of %s and %s %s", p$m1, p$m2, p$unit %||% "months"),
    corr_test = sprintf("a correlation of %s", p$r), "")
  if (!nzchar(eff)) return("")
  switch(src %||% "smallest",
    smallest = sprintf("The target is %s, the smallest difference that would matter.", eff),
    pilot = sprintf("The target is %s, taken from a pilot experiment%s.", eff, if (is.finite(pilot_n)) sprintf(" (n = %s)", pilot_n) else ""),
    literature = sprintf("The target is %s, taken from a published study of a similar experiment.", eff),
    cohen = sprintf("The target is %s, chosen as a conventional standardised effect size.", eff), "")
}

# Paragraph for a protocol, ethics application or grant
ss_justification <- function(pl) {
  S <- pl$S %||% SS_SYSTEMS[[pl$system]]; D <- SS_DESIGNS[[pl$design]]; p <- pl$p
  out <- if (nzchar(pl$outcome %||% "")) sprintf("The primary outcome is %s.", pl$outcome) else "The primary outcome is [name the outcome]."
  whole <- !is.null(pl$cluster) && identical(pl$cluster$mode, "whole")
  out <- c(out, sprintf("The experimental unit is the %s%s.", if (whole) S$cluster$name else S$unit,
                        if (pl$tech_reps > 1) sprintf("; each %s is measured %d times and the mean of these technical replicates is analysed, so technical replicates do not add to n", S$unit, pl$tech_reps) else ""))
  if (!is.null(pl$cluster) && !whole) out <- c(out, pl$cluster$text)
  if (pl$design == "animal") {
    out <- c(out, sprintf("No estimate of variability was available, so the sample size was set with the resource equation (Mead 1988; Arifin & Zahiruddin 2017): %s.", sub("\\.$", "", pl$res$sentence)))
  } else {
    src <- ss_effect_sentence(pl$design, p, pl$effect_source)
    out <- c(out, if (D$kind == "test") sprintf("The sample size was calculated for %s with a two-sided significance level of %s and %s%% power.", ss_design_phrase(pl$design), p$alpha, round(100 * p$power))
                  else sprintf("The sample size was calculated to %s with %s%% confidence.", tolower(sub("^Estimate", "estimate", D$label)), round(100 * p$conf)),
             if (nzchar(src)) src, sub(" Allowing for.*$", "", pl$res$sentence), if (whole) pl$cluster$text, pl$loss_txt)
  }
  if (pl$system %in% c("rodents", "fish", "flies", "cells", "plants"))
    out <- c(out, sprintf("%s will be allocated to groups at random, and outcomes will be assessed by an investigator unaware of the group where possible.", ss_cap(S$units)))
  out <- c(out, sprintf("Calculations were done in Plotwise %s using the formulas of %s.", pw_version(), paste(ss_short_cite(D$refs), collapse = " and ")))
  paste(out[nzchar(out)], collapse = " ")
}

# Questions reviewers or a committee usually ask, with answers from the plan
ss_defend <- function(pl) {
  S <- pl$S %||% SS_SYSTEMS[[pl$system]]; D <- SS_DESIGNS[[pl$design]]; qa <- list()
  add <- function(q, a) qa[[length(qa) + 1]] <<- list(q = q, a = a)
  if (pl$design != "animal") add("Why this effect size?", switch(pl$effect_source %||% "smallest",
    smallest = "It is the smallest difference that would change our conclusion or be biologically meaningful. A smaller true effect would not matter; a larger one will be detected with more than the planned power.",
    pilot = "It comes from our pilot experiment. Because pilot effects tend to be overestimated, we also show the n needed if the effect is 25% smaller (sensitivity table).",
    literature = "It comes from a published study of a similar experiment. Published effects can be inflated, so the sensitivity table shows the n for a 25% smaller effect.",
    cohen = "It is a conventional standardised effect. (This is the weakest justification: replace it with the smallest difference that matters if you can.)"))
  if (!is.null(pl$power_table) && nrow(pl$power_table) >= 2) {
    pt <- pl$power_table; small <- pt[1, ]; big <- pt[nrow(pt), ]
    add("Why not use fewer?", sprintf("With %s %s %s the power would be about %.0f%%, so a real effect would often be missed and the experiment would have to be repeated.", small[[1]], S$units, pl$per_group_word, 100 * small[[2]]))
    add("Why not use more?", sprintf("With %s %s %s the power would rise only to about %.0f%%. Extra %s add cost%s without much gain.", big[[1]], S$units, pl$per_group_word, 100 * big[[2]], S$units,
                                     if (pl$system %in% c("rodents", "fish")) " and animal use (the 3Rs: reduction)" else ""))
  }
  if (!is.null(pl$sensitivity)) {
    s <- pl$sensitivity; worst <- s[which.max(s[[2]]), ]
    add("What if the variability or the effect is not as expected?", sprintf("The sensitivity table shows the n for smaller effects and larger SDs. In the least favourable case shown (%s) you would need %s %s %s.", worst[[1]], worst[[2]], S$units, pl$per_group_word))
  }
  add("Why are technical replicates not counted in n?", sprintf("Technical replicates measure the same %s again. They make each %s's value more precise but tell us nothing about how different %s vary, which is what the test needs (Vaux et al. 2012; Lazic et al. 2018).", S$unit, S$unit, S$units))
  if (!is.null(pl$cluster)) add(sprintf("Why do %s matter?", S$cluster$names), pl$cluster$text)
  if (pl$design != "animal") add("How will losses be handled?", sprintf("We start with %s%% more %s than the calculation needs. %s", pl$p$dropout, S$units, "Every exclusion will be reported with its reason, and exclusion criteria are set before the experiment."))
  if (pl$system %in% c("rodents", "fish", "flies", "cells", "plants")) add("How will you avoid bias?", "Allocation to groups is random, the order of treatments and measurements is randomised, and outcomes are assessed blind to the group where possible (ARRIVE 2.0 items 4 and 5).")
  tests <- ss_planned_tests(pl$design)
  if (length(tests)) add("Which analysis will you use?", sprintf("The primary analysis is %s, decided before the data are collected%s.", TESTS[[tests[1]]]$label %||% tests[1],
                                                               if (length(tests) > 1) sprintf(" (alternatives if the assumptions fail: %s)", paste(vapply(tests[-1], function(t) TESTS[[t]]$label %||% t, ""), collapse = ", ")) else ""))
  qa
}

# Plain-text version of the plan (for copy / download)
ss_guide_text <- function(pl) {
  S <- pl$S %||% SS_SYSTEMS[[pl$system]]
  c("Sample size plan", "================", "",
    sprintf("Study system: %s", S$label), sprintf("Question: %s", SS_GOALS[[pl$goal]]$label), "",
    sprintf("Result: %s%s", pl$head, pl$measurements), if (nzchar(pl$loss_txt)) pl$loss_txt, "",
    "Why this number", paste0("- ", pl$why), "",
    "Justification (for a protocol, ethics application or grant)", pl$justification, "",
    "Questions you may be asked", unlist(lapply(pl$defend, function(x) c(paste0("Q: ", x$q), paste0("A: ", x$a), ""))),
    if (length(pl$cautions)) c("Cautions", paste0("- ", pl$cautions), ""),
    "References", paste0("- ", cite(pl$refs)))
}

# ---- Examples for each study system ---------------------------------------------------------
# The question hints and the starting values in step 4 follow the chosen study system, so a mouse
# study starts from a mouse example. They are illustrative values (Plotwise examples), not
# recommendations: the planner asks the user to replace them with their own.
ssx <- function(hint, ..., .unit = NULL, .units = NULL, .loss = NULL) list(hint = hint, inputs = list(...), unit = .unit, units = .units, loss = .loss)
SS_EXAMPLES <- list(
  cells = list(
    outcome = "e.g. cell viability (%) at 48 h, mean of the technical wells of each experiment",
    compare2 = ssx("e.g. viability with drug vs vehicle: 100% vs 80%, SD 8% between independent experiments", diff = 20, sd = 8, m = 1),
    compare_k = ssx("e.g. viability at 0, 1 and 10 \u00b5M: 100%, 85%, 65%, SD 10%", means = "100, 85, 65", sd = 10),
    paired = ssx("e.g. each passage split into treated and untreated wells: a change of 15%, SD of the changes 10%", diff = 15, sd_d = 10),
    prop2 = ssx("e.g. % of organoids that bud: 30% in controls vs 60% with treatment", p0 = 0.3, p1 = 0.6, m = 1),
    survival = ssx("e.g. days until resistant colonies appear: median 10 vs 20 days", m1 = 10, m2 = 20, accrual = 0, followup = 40, unit = "days"),
    corr = ssx("e.g. marker expression vs proliferation across cell lines: r about 0.6", r = 0.6),
    estimate = ssx("e.g. doubling time of a new line to within \u00b12 h (SD 4 h)", sd = 4, precision = 2),
    estimate_prop = ssx("e.g. transfection efficiency of about 60% to within \u00b110 points", p = 0.6, precision = 0.1)),
  rodents = list(
    outcome = "e.g. tumour volume at day 21 (mm\u00b3), or fasting glucose after 8 weeks of diet",
    compare2 = ssx("e.g. tumour volume at day 21: vehicle 800 mm\u00b3 vs treated 480 mm\u00b3 (40% smaller), SD 240 mm\u00b3", diff = 320, sd = 240, m = 1),
    compare_k = ssx("e.g. blood glucose with vehicle and two doses: 14, 11 and 9 mmol/L, SD 2.5", means = "14, 11, 9", sd = 2.5),
    paired = ssx("e.g. grip strength in the same mice before and after treatment: +15 g, SD of the changes 15 g", diff = 15, sd_d = 15),
    prop2 = ssx("e.g. % of mice developing tumours: 80% vs 30%", p0 = 0.8, p1 = 0.3, m = 1),
    survival = ssx("e.g. survival after tumour implantation: median 20 vs 40 days", m1 = 20, m2 = 40, accrual = 0, followup = 90, unit = "days"),
    corr = ssx("e.g. body weight vs fat mass: r about 0.7", r = 0.7),
    estimate = ssx("e.g. normal fasting glucose of a strain to within \u00b10.5 mmol/L (SD 1.2)", sd = 1.2, precision = 0.5),
    estimate_prop = ssx("e.g. tumour take rate of about 80% to within \u00b115 points", p = 0.8, precision = 0.15)),
  fish = list(
    outcome = "e.g. heart rate at 72 hpf (bpm), mean of the larvae of each clutch",
    compare2 = ssx("e.g. heart rate at 72 hpf: control 150 bpm, a drop of 15 bpm matters, SD 12 bpm", diff = 15, sd = 12, m = 1),
    compare_k = ssx("e.g. body length at 5 dpf with vehicle and two doses: 3.9, 3.7 and 3.5 mm, SD 0.2 mm", means = "3.9, 3.7, 3.5", sd = 0.2),
    paired = ssx("e.g. the same larvae in light and dark: 20 mm more swimming in the dark, SD of the differences 25 mm", diff = 20, sd_d = 25),
    prop2 = ssx("e.g. % malformed larvae: 5% in controls vs 25% after exposure", p0 = 0.05, p1 = 0.25, m = 1),
    survival = ssx("e.g. larval survival after infection: median 3 vs 7 days (larvae counted individually, spread over several clutches)", m1 = 3, m2 = 7, accrual = 0, followup = 14, unit = "days",
                   .unit = "larva", .units = "larvae (from several clutches)", .loss = "larvae lost or excluded"),
    corr = ssx("e.g. concentration vs swimming distance: r about -0.5", r = -0.5),
    estimate = ssx("e.g. normal heart rate at 72 hpf to within \u00b15 bpm (SD 12)", sd = 12, precision = 5),
    estimate_prop = ssx("e.g. hatching rate of about 90% to within \u00b15 points", p = 0.9, precision = 0.05)),
  flies = list(
    outcome = "e.g. climbing index per vial, or median lifespan",
    compare2 = ssx("e.g. climbing index (vial means): control 0.70, a drop to 0.50 matters, SD 0.15", diff = 0.2, sd = 0.15, m = 1),
    compare_k = ssx("e.g. TAG per protein with control, high-sugar and high-sugar + drug: 0.6, 0.8 and 0.7, SD 0.12", means = "0.6, 0.8, 0.7", sd = 0.12),
    paired = ssx("e.g. sleep in the same flies before and after a drug: +120 min, SD of the changes 150 min", diff = 120, sd_d = 150),
    prop2 = ssx("e.g. % of flies paralysed after vortexing: 10% vs 60%", p0 = 0.1, p1 = 0.6, m = 1),
    survival = ssx("e.g. lifespan: median 40 vs 55 days; flies are counted individually (kept about 20 per vial, with several vials per group)",
                   m1 = 40, m2 = 55, accrual = 0, followup = 100, unit = "days",
                   .unit = "fly", .units = "flies (kept in several vials)", .loss = "flies lost (escaped or accidentally killed)"),
    corr = ssx("e.g. food intake vs body weight across lines: r about 0.5", r = 0.5),
    estimate = ssx("e.g. wet weight per fly to within \u00b10.02 mg (SD 0.06)", sd = 0.06, precision = 0.02),
    estimate_prop = ssx("e.g. eclosion rate of about 85% to within \u00b15 points", p = 0.85, precision = 0.05)),
  humans = list(
    outcome = "e.g. systolic blood pressure at 12 weeks (mmHg)",
    compare2 = ssx("e.g. systolic blood pressure with drug vs placebo: 8 mmHg lower, SD 14 mmHg", diff = 8, sd = 14, m = 1),
    compare_k = ssx("e.g. HbA1c with three treatments: 7.5%, 7.0%, 6.8%, SD 1.0", means = "7.5, 7.0, 6.8", sd = 1),
    paired = ssx("e.g. pain score before and after a programme: 1.5 points lower, SD of the changes 2.5", diff = 1.5, sd_d = 2.5),
    prop2 = ssx("e.g. response rate: 30% vs 50%", p0 = 0.3, p1 = 0.5, m = 1),
    survival = ssx("e.g. time to relapse: median 12 vs 20 months", m1 = 12, m2 = 20, accrual = 24, followup = 12, unit = "months"),
    corr = ssx("e.g. a biomarker vs a symptom score: r about 0.3", r = 0.3),
    estimate = ssx("e.g. mean BMI of a population to within \u00b11 kg/m\u00b2 (SD 4.5)", sd = 4.5, precision = 1),
    estimate_prop = ssx("e.g. prevalence of about 20% to within \u00b15 points", p = 0.2, precision = 0.05)),
  plants = list(
    outcome = "e.g. plant height at 6 weeks (cm)",
    compare2 = ssx("e.g. plant height at 6 weeks: 30 vs 36 cm, SD 5 cm", diff = 6, sd = 5, m = 1),
    compare_k = ssx("e.g. yield with three fertilisers: 4.0, 4.6 and 5.0 t/ha, SD 0.6", means = "4.0, 4.6, 5.0", sd = 0.6),
    paired = ssx("e.g. two halves of the same leaves: 3 SPAD units apart, SD of the differences 4", diff = 3, sd_d = 4),
    prop2 = ssx("e.g. germination: 60% vs 85%", p0 = 0.6, p1 = 0.85, m = 1),
    survival = ssx("e.g. days until wilting under drought: median 8 vs 14 days", m1 = 8, m2 = 14, accrual = 0, followup = 30, unit = "days"),
    corr = ssx("e.g. soil nitrogen vs leaf chlorophyll: r about 0.4", r = 0.4),
    estimate = ssx("e.g. leaf chlorophyll to within \u00b10.5 SPAD units (SD 2.1)", sd = 2.1, precision = 0.5),
    estimate_prop = ssx("e.g. infection rate of about 30% to within \u00b110 points", p = 0.3, precision = 0.1)),
  chem = list(
    outcome = "e.g. reaction yield (%)",
    compare2 = ssx("e.g. yield with catalyst A vs B: 4 percentage points apart, SD 3", diff = 4, sd = 3, m = 1),
    compare_k = ssx("e.g. purity with three methods: 95%, 97%, 98%, SD 1.5", means = "95, 97, 98", sd = 1.5),
    paired = ssx("e.g. the same samples by HPLC and a new sensor: mean bias 0.3, SD of the differences 0.4", diff = 0.3, sd_d = 0.4),
    prop2 = ssx("e.g. batches meeting specification: 70% vs 95%", p0 = 0.7, p1 = 0.95, m = 1),
    survival = ssx("e.g. hours until coating failure: median 100 vs 200 h", m1 = 100, m2 = 200, accrual = 0, followup = 400, unit = "hours"),
    corr = ssx("e.g. concentration vs sensor signal: r about 0.8", r = 0.8),
    estimate = ssx("e.g. concentration of a standard to within \u00b10.02 mg/L (SD 0.05)", sd = 0.05, precision = 0.02),
    estimate_prop = ssx("e.g. pass rate of about 90% to within \u00b15 points", p = 0.9, precision = 0.05)))

# Example (hint + starting values) for a study system and question; falls back to the generic hint
ss_example <- function(system, goal) {
  e <- SS_EXAMPLES[[system]][[goal]]
  if (is.null(e)) list(hint = SS_GOALS[[goal]]$hint, inputs = list()) else e
}

# Resource-equation range per group for the same design (Mead 1988; Arifin & Zahiruddin 2017):
# error degrees of freedom between 10 and 20. NULL for designs it does not apply to.
ss_resource_range <- function(id, p) {
  k <- switch(id, two_means = 2, two_props = 2, survival = 2, anova = length(p$means), NA)
  r <- if (id == "paired") 2 else 1
  if (id == "paired") k <- 1
  if (!is.finite(k)) return(NULL)
  d <- if (k > 1 && r == 1) k else if (k == 1 && r > 1) r - 1 else k * r
  nmin <- up(10 / d + 1); nmax <- max(nmin, floor(20 / d + 1))
  list(k = k, min = nmin, max = nmax)
}

# Is the planned n practical? Compares it with the resource-equation range for lab and animal
# studies and, when it is large, explains what usually brings it down.
ss_reality_check <- function(pl) {
  if (!pl$system %in% c("cells", "rodents", "fish", "flies", "plants", "chem")) return(NULL)
  rr <- ss_resource_range(pl$design, pl$p); if (is.null(rr)) return(NULL)
  if (!is.null(SS_EXAMPLES[[pl$system]][[pl$goal]]$units)) return(NULL)   # individuals counted (e.g. flies in a lifespan study): the resource equation does not apply
  S <- pl$S %||% SS_SYSTEMS[[pl$system]]; n <- pl$n_unit
  d <- switch(pl$design, two_means = abs(pl$p$diff / pl$p$sd), paired = abs(pl$p$diff / pl$p$sd_d), NA)
  dd <- if (is.finite(d)) sprintf(" (standardised effect d = %.2f: the difference is %.1f times the SD)", d, d) else ""
  status <- if (n > ceiling(1.3 * rr$max)) "high" else if (n < rr$min) "low" else if (n > rr$max) "near" else "ok"
  text <- switch(status,
    ok = sprintf("%s %s per group is within the range the resource equation gives for this design (%d to %d). The calculation and the usual practice agree.", n, S$units, rr$min, rr$max),
    near = sprintf("%s %s per group is just above the range the resource equation gives for this design (%d to %d). The two approaches agree closely; use the calculated number, because it is based on the effect you want to detect.", n, S$units, rr$min, rr$max),
    high = sprintf("%s %s per group is more than the resource equation suggests for this design (%d to %d)%s. This is not an error: the resource equation ignores the size of the effect, and the effect you expect is small compared with the variability. Using only %d per group would give about %.0f%% power, so a real effect would often be missed, and an effect that is found would tend to be exaggerated (Button et al. 2013).",
                   n, S$units, rr$min, rr$max, dd, rr$max, 100 * (pl$power_at(rr$max) %||% NA)),
    low = sprintf("%s %s per group is fewer than the resource equation's minimum for this design (%d). With so few units the variability is estimated poorly; plan at least %d per group, especially if the expected effect comes from a pilot study.",
                  n, S$units, rr$min, rr$min))
  tips <- if (status == "high") c(
    "Check the target: is this really the smallest difference that would matter? A study powered for a larger, still meaningful difference needs fewer units.",
    "Reduce the variability: use animals of the same age, sex and weight (or littermates), randomise within blocks (cage, litter, batch, day), and measure more precisely. Averaging technical replicates helps only the measurement part of the variation.",
    "Let each unit be its own control (before/after or within-animal designs) when the treatment allows it: paired comparisons usually need far fewer units.",
    "Measure the outcome as a number rather than yes/no, and over time rather than once, when that is possible.",
    "If none of this is possible, the study may need more units than planned, or a different question; a study that is too small cannot answer the question it sets.") else character()
  list(status = status, text = text, tips = tips, range = rr)
}
