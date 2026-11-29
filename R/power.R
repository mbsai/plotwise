# Sample size & power -----------------------------------------------------------------
# The calculators follow Wan Nor Arifin's Sample Size Calculator (web),
# https://wnarifin.github.io/ssc_web.html, which implements the methods of the original
# papers cited for each design (Machin et al. 2009; Naing 2003; Buderer 1996; Zhou et al. 2011;
# Walter et al. 1998; Bonett 2002; Donner & Eliasziw 1992; Arifin & Zahiruddin 2017; ...).
# Formulas, rounding (each n rounded up) and dropout handling (n / (1 - dropout)) match that
# calculator so results can be cross-checked against it. Two designs it does not cover
# (3+ group ANOVA, log-rank survival) are added separately and labelled as such.
#
# Each design defines:
#   kind   "test" (alpha + power), "estimate" (confidence level + precision) or "rule"
#   inputs list of inputs (id, label, value, min, max, step, help; text = TRUE for text)
#   calc   function(p) -> list(groups = named list of group sizes, ...)
#   nraw   for "test" designs: function(p, power) -> continuous n of the main group (power curves)

SSC_URL <- "https://wnarifin.github.io/ssc/"

z2 <- function(alpha) stats::qnorm(1 - alpha / 2)
ci_z <- function(conf) stats::qnorm(conf + (1 - conf) / 2)
up <- function(x) ceiling(x - 1e-9)     # round up, tolerant of floating-point noise
inflate <- function(n, dropout) up(n / ((100 - dropout) / 100))

num_in <- function(id, label, value, min = NA, max = NA, step = NA, help = NULL)
  list(id = id, label = label, value = value, min = min, max = max, step = step, help = help)

auroc_R <- function(prev) if ((1 - prev) / prev >= 1) (1 - prev) / prev else prev / (1 - prev)

SS_DESIGNS <- list(
  # ---- Means -----------------------------------------------------------------
  one_mean = list(group = "Means", label = "Estimate a single mean with a given precision", kind = "estimate",
    what = "How many samples to estimate an average (e.g. mean protein content) to within \u00b1 a chosen amount?",
    examples = c("Biology: average leaf chlorophyll content to within \u00b10.5 SPAD units (SD 2.1)",
                 "Chemistry: mean concentration of a reference standard to within \u00b10.02 mg/L (SD 0.08)",
                 "Health: average resting heart rate of students to within \u00b12 bpm (SD 9)"),
    inputs = list(num_in("sd", "Expected standard deviation (\u03c3)", 10, 0, help = "From a pilot study or published data."),
                  num_in("precision", "Precision (\u00b1 margin around the mean)", 2, 0)),
    calc = function(p) list(groups = list(Total = up((ci_z(p$conf) * p$sd / p$precision)^2))),
    refs = c("arifin2013", "naing2003"), page = "ss1mean.html"),
  two_means = list(group = "Means", label = "Compare 2 independent means", kind = "test",
    what = "Two separate groups, e.g. control vs treated plants, wild-type vs mutant, two synthesis methods.",
    examples = c("Biology: root length of wild-type vs mutant seedlings (difference 3 mm, SD 5 mm)",
                 "Chemistry: yield of a reaction with catalyst A vs catalyst B (difference 4%, SD 6%)",
                 "Health: blood glucose with drug vs placebo (difference 10 mg/dL, SD 18)"),
    inputs = list(num_in("sd", "Expected standard deviation (\u03c3)", 10, 0, help = "Within-group SD, from a pilot study or published data."),
                  num_in("diff", "Expected difference between the means", 5),
                  num_in("m", "Ratio of group 0 (control) to group 1 (treatment), m", 1, 0.1, step = 0.5, help = "1 = equal groups; 2 = twice as many controls.")),
    nraw = function(p, pw) { es <- p$diff / p$sd; za <- z2(p$alpha); zb <- stats::qnorm(pw)
      (1 + p$m) / p$m * (za + zb)^2 / es^2 + za^2 / (2 * (1 + p$m)) },
    calc = function(p) { n1 <- up(SS_DESIGNS$two_means$nraw(p, p$power)); n0 <- up(p$m * n1)
      list(groups = list(`Group 1 (treatment)` = n1, `Group 0 (control)` = n0)) },
    refs = c("machin2009"), page = "ss2mean.html"),
  paired = list(group = "Means", label = "Compare 2 paired means (before/after, same sample)", kind = "test",
    what = "The same subjects or samples measured twice, e.g. before and after treatment, or two instruments on the same specimens.",
    examples = c("Biology: enzyme activity in the same cell lines before and after heat shock",
                 "Chemistry: the same samples measured by HPLC and by a new sensor (mean bias 0.3, SD of differences 0.6)",
                 "Health: blood pressure of the same volunteers before and after an exercise programme"),
    inputs = list(num_in("diff", "Expected mean difference", 5),
                  num_in("sd_d", "SD of the differences (\u03c3d)", 10, 0, help = "If unknown, fill in the three optional boxes below and it is calculated for you."),
                  num_in("sd_pre", "Optional: SD before (\u03c3pre)", NA, 0),
                  num_in("sd_post", "Optional: SD after (\u03c3post)", NA, 0),
                  num_in("r_prepost", "Optional: correlation between before and after", NA, -0.99, 0.99, 0.05)),
    prep = function(p) { v <- c(p$sd_pre %||% NA, p$sd_post %||% NA, p$r_prepost %||% NA)
      if (length(v) == 3 && all(is.finite(v)))
        p$sd_d <- sqrt(p$sd_pre^2 + p$sd_post^2 - 2 * p$r_prepost * p$sd_pre * p$sd_post); p },
    nraw = function(p, pw) p$sd_d^2 * (z2(p$alpha) + stats::qnorm(pw))^2 / p$diff^2,
    calc = function(p) list(groups = list(`Pairs (subjects)` = up(SS_DESIGNS$paired$nraw(p, p$power))), sd_d = p$sd_d),
    refs = c("naing2011", "arifin2014"), page = "ss2mean_paired.html"),
  rm = list(group = "Means", label = "Compare 2 means with repeated measurements", kind = "test",
    what = "Two groups, each subject/sample measured several times (e.g. weekly growth of two strains).",
    examples = c("Biology: weekly body weight of two mouse strains over 4 weeks",
                 "Chemistry: degradation of two formulations measured at 3 time points",
                 "Ecology: growth of plants on two soils measured monthly"),
    inputs = list(num_in("sd", "Expected standard deviation (\u03c3)", 10, 0),
                  num_in("diff", "Expected difference between the group means", 5),
                  num_in("r", "Number of repeated measurements (r)", 3, 2, step = 1),
                  num_in("rho", "Correlation between repeated measurements (\u03c1)", 0.5, 0, 0.99, 0.05),
                  num_in("base", "Use the baseline measurement as a covariate? (1 = yes, 0 = no)", 0, 0, 1, 1)),
    nraw = function(p, pw) { es <- p$diff / p$sd; za <- z2(p$alpha); zb <- stats::qnorm(pw)
      r <- p$r; R <- if (isTRUE(p$base == 1)) { r <- r - 1; (1 + (r - 1) * p$rho) / r - p$rho^2 } else (1 + (r - 1) * p$rho) / r
      R * (2 * (za + zb)^2 / es^2 + za^2 / 4) },
    calc = function(p) list(groups = list(`Per group` = up(SS_DESIGNS$rm$nraw(p, p$power))), per_group = 2),
    refs = c("machin2009"), page = "ss2mean_rm.html"),
  # ---- Proportions -----------------------------------------------------------
  one_prop = list(group = "Proportions", label = "Estimate a single proportion with a given precision", kind = "estimate",
    what = "e.g. the germination rate of a seed batch, or how common a trait is, to within \u00b1 a chosen amount.",
    examples = c("Biology: germination rate of a seed batch (expected 0.8, \u00b10.05)",
                 "Chemistry/QC: proportion of tablets failing a dissolution test (expected 0.05, \u00b10.03)",
                 "Health: prevalence of a carrier allele in a population (expected 0.1, \u00b10.03)"),
    inputs = list(num_in("p", "Expected proportion (0\u20131)", 0.5, 0.001, 0.999, 0.05, "Use 0.5 if you have no idea: it gives the largest (safest) n."),
                  num_in("precision", "Precision (\u00b1, as a proportion; 0.05 = \u00b15 percentage points)", 0.05, 0.001, 0.5, 0.01)),
    calc = function(p) list(groups = list(Total = up((ci_z(p$conf) * sqrt(p$p * (1 - p$p)) / p$precision)^2))),
    refs = c("arifin2013", "naing2003"), page = "ss1prop.html"),
  two_props = list(group = "Proportions", label = "Compare 2 independent proportions", kind = "test",
    what = "e.g. % of seeds germinating with vs without treatment; % of cultures contaminated with two methods.",
    examples = c("Biology: % of seeds germinating with vs without a priming treatment (0.60 vs 0.80)",
                 "Microbiology: % of cultures contaminated with two sterilisation methods (0.15 vs 0.05)",
                 "Health: cure rate with a new vs a standard treatment (0.50 vs 0.70)"),
    inputs = list(num_in("p0", "Expected proportion in group 0 (control), p0", 0.3, 0.001, 0.999, 0.05),
                  num_in("p1", "Expected proportion in group 1 (treatment), p1", 0.5, 0.001, 0.999, 0.05),
                  num_in("m", "Ratio of group 0 to group 1, m", 1, 0.1, step = 0.5)),
    nraw = function(p, pw) { pb <- (p$p0 + p$p1) / 2; za <- z2(p$alpha); zb <- stats::qnorm(pw)
      (za * sqrt((1 + p$m) * pb * (1 - pb)) + zb * sqrt(p$m * p$p0 * (1 - p$p0) + p$p1 * (1 - p$p1)))^2 / (p$m * (p$p0 - p$p1)^2) },
    calc = function(p) { n1 <- up(SS_DESIGNS$two_props$nraw(p, p$power)); n0 <- up(p$m * n1)
      list(groups = list(`Group 1 (treatment)` = n1, `Group 0 (control)` = n0)) },
    refs = c("machin2009"), page = "ss2prop.html"),
  mcnemar = list(group = "Proportions", label = "Compare 2 paired proportions (McNemar)", kind = "test",
    what = "The same subjects/samples classified twice, e.g. positive before vs after treatment.",
    examples = c("Biology: the same plants scored diseased/healthy before and after a fungicide",
                 "Diagnostics: the same samples classified positive/negative by two staining protocols",
                 "Health: the same patients symptomatic before vs after treatment"),
    inputs = list(num_in("p0", "Proportion before (p before)", 0.3, 0.001, 0.999, 0.05),
                  num_in("p1", "Proportion after (p after)", 0.5, 0.001, 0.999, 0.05)),
    nraw = function(p, pw) { pd <- p$p1 * (1 - p$p0) + p$p0 * (1 - p$p1); or <- (p$p1 * (1 - p$p0)) / (p$p0 * (1 - p$p1))
      za <- z2(p$alpha); zb <- stats::qnorm(pw)
      (za * (or + 1) + zb * sqrt((or + 1)^2 - (or - 1)^2 * pd))^2 / ((or - 1)^2 * pd) },
    calc = function(p) list(groups = list(`Pairs (subjects)` = up(SS_DESIGNS$mcnemar$nraw(p, p$power)))),
    refs = c("machin2009"), page = "ssmcnemar.html"),
  # ---- Correlation -------------------------------------------------------------
  corr_test = list(group = "Correlation", label = "Detect a Pearson correlation (test r = 0)", kind = "test",
    what = "e.g. is enzyme activity correlated with temperature? Is leaf area related to yield?",
    examples = c("Biology: is body size correlated with metabolic rate? (expected r = 0.4)",
                 "Chemistry: is reaction rate correlated with temperature across batches? (r = 0.6)",
                 "Ecology: is species richness related to rainfall across sites? (r = 0.3)"),
    inputs = list(num_in("r", "Expected correlation (r)", 0.3, -0.99, 0.99, 0.05)),
    nraw = function(p, pw) { k <- (z2(p$alpha) + stats::qnorm(pw))^2
      n0 <- up(k / atanh(p$r)^2 + 3); u <- atanh(p$r) + p$r / (2 * (n0 - 1)); k / u^2 + 3 },
    calc = function(p) list(groups = list(Total = up(SS_DESIGNS$corr_test$nraw(p, p$power)))),
    refs = c("machin2009"), page = "sscorr.html"),
  corr_est = list(group = "Correlation", label = "Estimate a Pearson correlation with a given precision", kind = "estimate",
    what = "e.g. measure the correlation between two assays to within \u00b10.1.",
    examples = c("Method comparison: agreement in trend between two assays (r \u2248 0.9, \u00b10.05)",
                 "Biology: correlation between two gene expression markers (r \u2248 0.5, \u00b10.1)",
                 "Health: correlation between BMI and blood pressure (r \u2248 0.3, \u00b10.1)"),
    inputs = list(num_in("r", "Expected correlation (r)", 0.5, -0.99, 0.99, 0.05),
                  num_in("precision", "Precision (\u00b1 around r)", 0.1, 0.01, 0.5, 0.01)),
    calc = function(p) list(groups = list(Total = up(ci_z(p$conf)^2 * (1 - p$r^2)^2 / p$precision^2 + 1 + 6 * p$r^2))),
    refs = c("moinester2014"), page = "sscorr.html"),
  # ---- Diagnostic / assay accuracy ----------------------------------------------
  snsp = list(group = "Diagnostic or assay accuracy", label = "Sensitivity and specificity", kind = "estimate",
    what = "Validate a test or assay against a reference method by estimating its sensitivity and specificity.",
    examples = c("Diagnostics: a rapid antigen test vs PCR (sensitivity 0.9, specificity 0.95, prevalence 0.1)",
                 "Food chemistry: a colour test for adulteration vs a lab method (prevalence 0.2)",
                 "Plant pathology: visual scoring vs ELISA for virus infection (prevalence 0.3)"),
    inputs = list(num_in("sn", "Expected sensitivity", 0.9, 0.01, 0.999, 0.01),
                  num_in("sp", "Expected specificity", 0.85, 0.01, 0.999, 0.01),
                  num_in("prev", "Prevalence of the condition (p)", 0.2, 0.001, 0.999, 0.05, "Proportion of samples that truly have the condition."),
                  num_in("precision", "Precision (\u00b1)", 0.05, 0.005, 0.5, 0.01)),
    calc = function(p) { z <- ci_z(p$conf)
      n1 <- up((z^2 * p$sn * (1 - p$sn) / p$precision^2) / p$prev); n2 <- up((z^2 * p$sp * (1 - p$sp) / p$precision^2) / (1 - p$prev))
      list(groups = list(Total = max(n1, n2)), n_sens = n1, n_spec = n2) },
    refs = c("buderer1996"), page = "sssnsp.html"),
  auroc_test = list(group = "Diagnostic or assay accuracy", label = "Area under the ROC curve (test against a minimum AUC)", kind = "test",
    what = "Show that a biomarker or assay discriminates better than a minimum acceptable AUC.",
    examples = c("Biomarker: a serum protein separating diseased from healthy animals (AUC 0.8 vs 0.5)",
                 "Chemistry: a spectroscopic index separating authentic from adulterated honey",
                 "Health: a risk score predicting complications (AUC 0.75 vs a minimum of 0.6)"),
    inputs = list(num_in("A0", "Minimum acceptable AUC (H0)", 0.5, 0.5, 0.99, 0.05),
                  num_in("A", "Expected AUC (H1)", 0.75, 0.5, 0.99, 0.05),
                  num_in("prev", "Prevalence of the condition (p)", 0.5, 0.01, 0.99, 0.05)),
    nraw = function(p, pw) (z2(p$alpha) * sqrt(p$A0 * (1 - p$A0)) + stats::qnorm(pw) * sqrt(p$A * (1 - p$A)))^2 / (p$A0 - p$A)^2 * (1 + auroc_R(p$prev)),
    calc = function(p) { n_ <- up((z2(p$alpha) * sqrt(p$A0 * (1 - p$A0)) + stats::qnorm(p$power) * sqrt(p$A * (1 - p$A)))^2 / (p$A0 - p$A)^2)
      list(groups = list(Total = up(n_ * (1 + auroc_R(p$prev))))) },
    refs = c("zhou2011"), page = "ssauroc.html"),
  auroc_est = list(group = "Diagnostic or assay accuracy", label = "Area under the ROC curve (estimate with precision)", kind = "estimate",
    what = "Estimate the AUC of a biomarker or assay to within \u00b1 a chosen amount.",
    examples = c("Biomarker: estimate the AUC of a metabolite score to within \u00b10.05",
                 "Environmental: how well a sensor reading detects contaminated water samples",
                 "Health: AUC of a screening questionnaire to within \u00b10.07"),
    inputs = list(num_in("A", "Expected AUC", 0.8, 0.5, 0.99, 0.05),
                  num_in("prev", "Prevalence of the condition (p)", 0.5, 0.01, 0.99, 0.05),
                  num_in("precision", "Precision (\u00b1)", 0.05, 0.005, 0.5, 0.01)),
    calc = function(p) { n_ <- up((ci_z(p$conf) * sqrt(p$A * (1 - p$A)))^2 / p$precision^2)
      list(groups = list(Total = up(n_ * (1 + auroc_R(p$prev))))) },
    refs = c("zhou2011"), page = "ssauroc.html"),
  # ---- Regression (rules of thumb) ------------------------------------------------
  logistic = list(group = "Regression", label = "Logistic regression (events per variable)", kind = "rule",
    what = "Predict a yes/no outcome from several variables (e.g. contamination from culture conditions).",
    examples = c("Microbiology: predict contamination (yes/no) from temperature, humidity and operator",
                 "Ecology: predict species presence from altitude, soil pH and canopy cover",
                 "Health: predict infection from age, sex, smoking and diabetes"),
    inputs = list(num_in("k", "Number of predictor variables (k; a categorical variable with c categories counts as c \u2212 1)", 3, 1, step = 1),
                  num_in("epv", "Events per variable (EPV; usually 5\u201320, 10 is common)", 10, 1, step = 1),
                  num_in("p", "Proportion with the outcome (p)", 0.3, 0.01, 0.99, 0.05)),
    calc = function(p) { n1 <- (p$k + 1) * p$epv; pe <- if (p$p > 0.5) 1 - p$p else p$p
      list(groups = list(Total = up(n1 / pe)), events = n1) },
    refs = c("hosmer", "peduzzi1996", "vittinghoff2007"), page = "sslogistic.html"),
  cox = list(group = "Regression", label = "Cox regression (events per variable)", kind = "rule",
    what = "Model time-to-event (death, failure, germination) with several variables.",
    examples = c("Biology: time to death of fruit flies from diet, sex and temperature",
                 "Materials: time to failure of samples from load, thickness and coating",
                 "Health: time to relapse from treatment, age and tumour grade"),
    inputs = list(num_in("k", "Number of predictor variables (k)", 3, 1, step = 1),
                  num_in("epv", "Events per variable (EPV; usually 5\u201320, 10 is common)", 10, 1, step = 1),
                  num_in("p", "Proportion expected to have the event (p)", 0.3, 0.01, 1, 0.05)),
    calc = function(p) { n1 <- (p$k + 1) * p$epv; list(groups = list(Total = up(n1 / p$p)), events = n1) },
    refs = c("concato1995", "peduzzi1995", "vittinghoff2007"), page = "sscox.html"),
  # ---- Reliability / agreement --------------------------------------------------
  icc_test = list(group = "Reliability and agreement", label = "Intraclass correlation (ICC): test against a minimum", kind = "test",
    what = "Repeatability of a measurement, or agreement between instruments, labs or raters.",
    examples = c("Lab: repeatability of a pipetting-based assay measured twice per sample (ICC \u2265 0.75)",
                 "Chemistry: agreement between three instruments measuring the same samples",
                 "Health: two raters measuring wound size on the same patients"),
    inputs = list(num_in("icc0", "Minimum acceptable ICC (\u03c10)", 0.6, 0, 0.99, 0.05),
                  num_in("icc1", "Expected ICC (\u03c11)", 0.8, 0, 0.99, 0.05),
                  num_in("raters", "Number of raters / repeated measurements per sample (k)", 2, 2, step = 1)),
    nraw = function(p, pw) { th0 <- p$icc0 / (1 - p$icc0); th <- p$icc1 / (1 - p$icc1); C0 <- (1 + p$raters * th0) / (1 + p$raters * th)
      1 + (2 * (z2(p$alpha) + stats::qnorm(pw))^2 * p$raters) / (log(C0)^2 * (p$raters - 1)) },
    calc = function(p) list(groups = list(`Samples (subjects)` = up(SS_DESIGNS$icc_test$nraw(p, p$power)))),
    refs = c("walter1998", "arifin2018"), page = "ssicc.html"),
  icc_est = list(group = "Reliability and agreement", label = "Intraclass correlation (ICC): estimate with precision", kind = "estimate",
    what = "Estimate repeatability or agreement to within \u00b1 a chosen amount.",
    examples = c("Lab: repeatability of a plate reader (expected ICC 0.9, \u00b10.05)",
                 "Biology: consistency of two observers counting colonies (ICC 0.8, \u00b10.1)",
                 "Health: test-retest reliability of a grip-strength measurement"),
    inputs = list(num_in("icc", "Expected ICC (\u03c1)", 0.8, 0, 0.99, 0.05),
                  num_in("precision", "Precision (\u00b1)", 0.1, 0.01, 0.5, 0.01),
                  num_in("raters", "Number of raters / repeated measurements per sample (k)", 2, 2, step = 1)),
    calc = function(p) { z <- ci_z(p$conf); w <- 2 * p$precision; k <- p$raters
      list(groups = list(`Samples (subjects)` = up(8 * z^2 * (1 - p$icc)^2 * (1 + (k - 1) * p$icc)^2 / (k * (k - 1) * w^2) + 1))) },
    refs = c("bonett2002icc", "arifin2018"), page = "ssicc.html"),
  kappa_test = list(group = "Reliability and agreement", label = "Cohen's kappa (2 raters): test against a minimum", kind = "test",
    what = "Agreement between two raters or two methods classifying samples (e.g. two scorers, two staining protocols).",
    examples = c("Histology: two pathologists scoring slides positive/negative (\u03ba \u2265 0.6)",
                 "Entomology: two people classifying insect specimens to a category",
                 "Health: two clinicians diagnosing from the same X-rays"),
    inputs = list(num_in("k0", "Minimum acceptable kappa (\u03ba0)", 0.4, 0, 0.99, 0.05),
                  num_in("k1", "Expected kappa (\u03ba1)", 0.6, 0, 0.99, 0.05),
                  num_in("p", "Proportion of 'positive' outcome (p)", 0.3, 0.01, 0.99, 0.05)),
    nraw = function(p, pw) { pq <- p$p * (1 - p$p); d <- (pq * (p$k1 - p$k0))^2
      t1 <- d / (p$p^2 + pq * p$k0); t2 <- 2 * d / (pq * (1 - p$k0)); t3 <- d / ((1 - p$p)^2 + pq * p$k0)
      (z2(p$alpha) + stats::qnorm(pw))^2 / (t1 + t2 + t3) },
    calc = function(p) list(groups = list(`Samples (subjects)` = up(SS_DESIGNS$kappa_test$nraw(p, p$power)))),
    refs = c("donner1992", "arifin2018"), page = "sskappa.html"),
  kappa_est = list(group = "Reliability and agreement", label = "Cohen's kappa (2 raters): estimate with precision", kind = "estimate",
    what = "Estimate agreement between two raters or methods to within \u00b1 a chosen amount.",
    examples = c("Microbiology: agreement of two technicians reading growth / no growth",
                 "Ecology: agreement of two observers recording presence/absence of a species",
                 "Health: agreement of two triage nurses on urgent / not urgent"),
    inputs = list(num_in("k", "Expected kappa (\u03ba)", 0.6, 0, 0.99, 0.05),
                  num_in("precision", "Precision (\u00b1)", 0.1, 0.01, 0.5, 0.01),
                  num_in("p", "Proportion of 'positive' outcome (p)", 0.3, 0.01, 0.99, 0.05)),
    calc = function(p) { z <- ci_z(p$conf); w <- 2 * p$precision
      n <- (4 * z^2 / w^2) * ((1 - p$k) * ((1 - p$k) * (1 - 2 * p$k) + (p$k * (2 - p$k)) / (2 * p$p * (1 - p$p))))
      list(groups = list(`Samples (subjects)` = up(n))) },
    refs = c("shoukri2004", "arifin2018"), page = "sskappa.html"),
  alpha_test = list(group = "Reliability and agreement", label = "Cronbach's alpha: test against a minimum", kind = "test",
    what = "Internal consistency of a questionnaire or multi-item scale.",
    examples = c("Education: internal consistency of a 10-item lab-skills questionnaire",
                 "Psychology: a 6-item stress scale for students",
                 "Health: a quality-of-life questionnaire translated into a new language"),
    inputs = list(num_in("a0", "Minimum acceptable alpha (H0)", 0.7, 0, 0.99, 0.05),
                  num_in("a1", "Expected alpha (H1)", 0.8, 0, 0.99, 0.05),
                  num_in("items", "Number of items (k)", 10, 2, step = 1)),
    nraw = function(p, pw) (2 * p$items / (p$items - 1)) * (z2(p$alpha) + stats::qnorm(pw))^2 / log((1 - p$a0) / (1 - p$a1))^2 + 2,
    calc = function(p) list(groups = list(Respondents = up(SS_DESIGNS$alpha_test$nraw(p, p$power)))),
    refs = c("bonett2002alpha", "arifin2018"), page = "ssalpha.html"),
  alpha_est = list(group = "Reliability and agreement", label = "Cronbach's alpha: estimate with precision", kind = "estimate",
    what = "Estimate the internal consistency of a scale to within \u00b1 a chosen amount.",
    examples = c("Education: Cronbach's alpha of a course-feedback survey to within \u00b10.05",
                 "Public health: a knowledge-and-attitudes questionnaire",
                 "Agriculture: a farmer-practice survey with 8 items"),
    inputs = list(num_in("a", "Expected alpha", 0.8, 0, 0.99, 0.05),
                  num_in("precision", "Precision (\u00b1)", 0.05, 0.01, 0.3, 0.01),
                  num_in("items", "Number of items (k)", 10, 2, step = 1)),
    calc = function(p) { z <- ci_z(p$conf); k <- p$items; e2 <- 2 * p$precision
      e1 <- (1 - (p$a - p$precision)) / (1 - (p$a + p$precision))
      n0 <- (8 * k / (k - 1)) * (z / log(e1))^2 + 2
      s <- z * sqrt(2 * k / ((k - 1) * (n0 - 2)))
      w0 <- (1 - exp(log(1 - p$a) + s)) - (1 - exp(log(1 - p$a) - s))
      list(groups = list(Respondents = up((n0 - 2) * (w0 / e2)^2 + 2))) },
    refs = c("bonett2002alpha", "arifin2018"), page = "ssalpha.html"),
  # ---- Animal / laboratory experiments ------------------------------------------
  animal = list(group = "Animal and laboratory experiments", label = "Resource equation (animal or lab experiments)", kind = "rule",
    what = "When there is no prior estimate of SD or effect size, e.g. exploratory animal or lab experiments analysed by ANOVA.",
    examples = c("Pharmacology: 4 dose groups of rats, one measurement each",
                 "Toxicology: 1 group of mice weighed at 5 time points (no sacrifice)",
                 "Physiology: 3 diets \u00d7 3 time points, animals sacrificed at each time point"),
    inputs = list(num_in("k", "Number of groups (k)", 4, 1, step = 1),
                  num_in("r", "Number of repeated measurements per animal/unit (r)", 1, 1, step = 1),
                  num_in("sacrifice", "Are animals sacrificed at each time point? (1 = yes, 0 = no)", 0, 0, 1, 1,
                         "Yes means a separate set of animals is needed for every measurement time.")),
    calc = function(p) { k <- p$k; r <- p$r
      d <- if (k > 1 && r == 1) k else if (k == 1 && r > 1) r - 1 else if (k > 1 && r > 1) k * r else NA
      if (is.na(d)) stop("Use at least 2 groups or at least 2 repeated measurements.")
      nmin <- up(10 / d + 1); nmax <- max(nmin, floor(20 / d + 1))
      mult <- if (isTRUE(p$sacrifice == 1)) k * r else k
      design <- if (k > 1 && r == 1) "one-way ANOVA (comparing groups)" else if (k == 1) "one-way repeated-measures ANOVA (within one group)"
                else "mixed ANOVA (between groups and over repeated measurements)"
      list(groups = list(`Per group (minimum)` = nmin), nmin = nmin, nmax = nmax, Nmin = nmin * mult, Nmax = nmax * mult, design = design) },
    refs = c("arifin_zahiruddin2017", "mead1988", "charan2013"), page = "ssanimal.html"),
  # ---- Not in Arifin's calculator --------------------------------------------------
  anova = list(group = "Additional designs (not in Arifin's calculator)", label = "Compare 3 or more means (one-way ANOVA)", kind = "test",
    what = "Three or more independent groups, e.g. four fertilisers or three catalysts.",
    examples = c("Agriculture: yield with four fertilisers",
                 "Chemistry: purity with three purification methods",
                 "Microbiology: growth inhibition by three antibiotics vs control"),
    inputs = list(list(id = "means", label = "Expected group means (comma-separated)", value = "100, 110, 115", text = TRUE),
                  num_in("sd", "Expected standard deviation (\u03c3)", 15, 0)),
    nraw = function(p, pw) stats::power.anova.test(groups = length(p$means), between.var = stats::var(p$means),
                                                   within.var = p$sd^2, sig.level = p$alpha, power = pw)$n,
    calc = function(p) list(groups = list(`Per group` = up(SS_DESIGNS$anova$nraw(p, p$power))), per_group = length(p$means)),
    refs = c("cohen1988"), page = NULL),
  survival = list(group = "Additional designs (not in Arifin's calculator)", label = "Compare survival / time-to-event between 2 groups (log-rank)", kind = "test",
    what = "Time until an event (death, germination, failure) compared between two groups.",
    examples = c("Biology: days until death of insects on two diets",
                 "Materials: hours until failure of two coatings under stress",
                 "Health: months until relapse with two treatments"),
    inputs = list(num_in("m1", "Expected median time, control group", 12, 0),
                  num_in("m2", "Expected median time, treatment group", 20, 0),
                  num_in("accrual", "Recruitment / set-up period", 24, 0),
                  num_in("followup", "Extra follow-up after the last subject starts", 12, 0),
                  list(id = "unit", label = "Time unit", value = "months", text = TRUE)),
    nraw = function(p, pw) power_survival(m1 = p$m1, m2 = p$m2, accrual = p$accrual, followup = p$followup,
                                          alpha = p$alpha, power = pw)$n,
    calc = function(p) { s <- power_survival(m1 = p$m1, m2 = p$m2, accrual = p$accrual, followup = p$followup, alpha = p$alpha, power = p$power)
      list(groups = list(`Per group` = up(s$n)), per_group = 2, events = up(s$events), p_event = s$p_event, hr = s$hr) },
    refs = c("schoenfeld", "collett"), page = NULL)
)

ss_choices <- function() {
  grp <- unique(vapply(SS_DESIGNS, `[[`, "", "group"))
  stats::setNames(lapply(grp, function(g) { ids <- names(SS_DESIGNS)[vapply(SS_DESIGNS, function(d) d$group == g, TRUE)]
    stats::setNames(ids, vapply(SS_DESIGNS[ids], `[[`, "", "label")) }), grp)
}

# Validate inputs; returns NULL or a friendly message
ss_check <- function(id, p) {
  d <- SS_DESIGNS[[id]]
  for (inp in d$inputs) {
    if (isTRUE(inp$text) || grepl("^Optional", inp$label)) next
    v <- p[[inp$id]]
    if (is.null(v) || length(v) != 1 || !is.finite(v)) return(sprintf("Enter a value for '%s'.", inp$label))
    if (!is.na(inp$min) && v < inp$min) return(sprintf("'%s' must be at least %s.", inp$label, inp$min))
    if (!is.na(inp$max) && v > inp$max) return(sprintf("'%s' must be at most %s.", inp$label, inp$max))
  }
  switch(id,
    two_means = , rm = , paired = if (isTRUE(p$diff == 0)) "The expected difference is zero: there is nothing to detect.",
    two_props = , mcnemar = if (isTRUE(p$p0 == p$p1)) "The two proportions are identical: there is nothing to detect.",
    corr_test = if (isTRUE(p$r == 0)) "A correlation of 0 cannot be detected.",
    auroc_test = if (p$A <= p$A0) "The expected AUC must be larger than the minimum AUC.",
    icc_test = if (p$icc1 <= p$icc0) "The expected ICC must be larger than the minimum ICC.",
    kappa_test = if (p$k1 <= p$k0) "The expected kappa must be larger than the minimum kappa.",
    alpha_test = if (p$a1 <= p$a0) "The expected alpha must be larger than the minimum alpha.",
    anova = if (length(p$means) < 3 || stats::var(p$means) == 0) "Enter at least three group means that are not all equal.",
    survival = if (p$m1 == p$m2) "The two medians are identical: there is nothing to detect." else if (p$accrual + p$followup <= 0) "The study needs some follow-up time.",
    NULL)
}

# Main calculator. p holds the design inputs plus alpha, power, conf, dropout (%), and n (for solve = "power").
ss_calc <- function(id, p, solve = c("n", "power")) {
  solve <- match.arg(solve)
  d <- SS_DESIGNS[[id]]
  if (!is.null(d$prep)) p <- d$prep(p)
  p$dropout <- p$dropout %||% 10
  res <- d$calc(p)
  g <- res$groups
  drop <- lapply(g, inflate, dropout = p$dropout)
  k <- res$per_group %||% 1                     # per-group designs: total = n x number of groups
  out <- list(id = id, kind = d$kind, groups = g, groups_drop = drop,
              total = if (is.numeric(res$per_group)) g[[1]] * k else sum(unlist(g)),
              total_drop = if (is.numeric(res$per_group)) drop[[1]] * k else sum(unlist(drop)),
              extra = res, p = p)
  if (solve == "power" && !is.null(d$nraw)) {
    f <- function(pw) d$nraw(p, pw) - p$n
    lo <- 0.025; hi <- 0.9999
    out$power <- if (f(lo) > 0) lo else if (f(hi) < 0) hi else stats::uniroot(f, c(lo, hi), tol = 1e-8)$root
  }
  if (!is.null(d$nraw)) {
    pw <- seq(0.05, 0.99, by = 0.01)
    out$curve <- data.frame(power = pw, n = vapply(pw, function(x) tryCatch(d$nraw(p, x), error = function(e) NA_real_), 0))
  }
  out$sentence <- ss_sentence(id, out, solve)
  out
}

fmt_int <- function(n) format(n, big.mark = ",", scientific = FALSE, trim = TRUE)

ss_sentence <- function(id, r, solve) {
  p <- r$p; e <- r$extra
  conf_txt <- sprintf("%.0f%% confidence", 100 * (p$conf %||% 0.95))
  test_txt <- sprintf("%.0f%% power at a two-sided significance level of %s", 100 * (p$power %||% 0.8), p$alpha %||% 0.05)
  grp <- paste(sprintf("%s: %s", tolower(names(r$groups)), fmt_int(unlist(r$groups))), collapse = "; ")
  drop_txt <- if ((p$dropout %||% 0) > 0) {
    if (length(r$groups_drop) == 1 && !is.numeric(e$per_group))
      sprintf(" Allowing for %s%% dropout or failed samples, plan for %s in total.", p$dropout, fmt_int(r$total_drop))
    else sprintf(" Allowing for %s%% dropout or failed samples, plan for %s (total %s).", p$dropout,
                 paste(sprintf("%s: %s", tolower(names(r$groups_drop)), fmt_int(unlist(r$groups_drop))), collapse = "; "), fmt_int(r$total_drop))
  } else ""
  if (solve == "power" && !is.null(r$power))
    return(sprintf("With n = %s (%s), the study has about %.0f%% power to detect the effect described, at a two-sided significance level of %s.%s",
                   fmt_int(p$n), tolower(sub(" \\(.*\\)$", "", names(r$groups)[1])), 100 * r$power, p$alpha,
                   if (r$power < 0.8) " This is below the usual 80% target, so a real effect could easily be missed." else ""))
  core <- switch(id,
    one_mean = sprintf("To estimate the mean to within \u00b1%s with %s (SD %s), you need %s samples.", p$precision, conf_txt, p$sd, fmt_int(r$total)),
    two_means = sprintf("To detect a difference of %s between two means (SD %s; effect size %.2f) with %s, you need %s (total %s).",
                        p$diff, p$sd, abs(p$diff / p$sd), test_txt, grp, fmt_int(r$total)),
    paired = sprintf("To detect a mean difference of %s (SD of the differences %s) with %s, you need %s pairs.", p$diff, signif(e$sd_d, 4), test_txt, fmt_int(r$total)),
    rm = sprintf("To detect a difference of %s (SD %s) between two groups each measured %s times (correlation %s) with %s, you need %s per group (total %s).",
                 p$diff, p$sd, p$r, p$rho, test_txt, fmt_int(r$groups[[1]]), fmt_int(r$total)),
    one_prop = sprintf("To estimate a proportion of about %s to within \u00b1%s with %s, you need %s samples.", p$p, p$precision, conf_txt, fmt_int(r$total)),
    two_props = sprintf("To detect a change in proportion from %s to %s with %s, you need %s (total %s).", p$p0, p$p1, test_txt, grp, fmt_int(r$total)),
    mcnemar = sprintf("To detect a change in a paired proportion from %s to %s with %s, you need %s pairs.", p$p0, p$p1, test_txt, fmt_int(r$total)),
    corr_test = sprintf("To detect a correlation of r = %s with %s, you need %s subjects or samples.", p$r, test_txt, fmt_int(r$total)),
    corr_est = sprintf("To estimate a correlation of about %s to within \u00b1%s with %s, you need %s subjects or samples.", p$r, p$precision, conf_txt, fmt_int(r$total)),
    snsp = sprintf("To estimate a sensitivity of %s and a specificity of %s to within \u00b1%s with %s (prevalence %s), you need %s samples (%s for sensitivity, %s for specificity; the larger is used).",
                   p$sn, p$sp, p$precision, conf_txt, p$prev, fmt_int(r$total), fmt_int(e$n_sens), fmt_int(e$n_spec)),
    auroc_test = sprintf("To show an AUC of %s is better than %s (prevalence %s) with %s, you need %s samples.", p$A, p$A0, p$prev, test_txt, fmt_int(r$total)),
    auroc_est = sprintf("To estimate an AUC of about %s to within \u00b1%s with %s (prevalence %s), you need %s samples.", p$A, p$precision, conf_txt, p$prev, fmt_int(r$total)),
    logistic = sprintf("With %s predictor variables and %s events per variable, you need %s subjects in the smaller outcome group, so %s in total (outcome proportion %s).",
                       p$k, p$epv, fmt_int(e$events), fmt_int(r$total), p$p),
    cox = sprintf("With %s predictor variables and %s events per variable, you need %s events, so %s subjects in total (event proportion %s).",
                  p$k, p$epv, fmt_int(e$events), fmt_int(r$total), p$p),
    icc_test = sprintf("To show the ICC exceeds %s when it is expected to be %s, with %s measurements per sample and %s, you need %s samples.", p$icc0, p$icc1, p$raters, test_txt, fmt_int(r$total)),
    icc_est = sprintf("To estimate an ICC of about %s to within \u00b1%s with %s measurements per sample and %s, you need %s samples.", p$icc, p$precision, p$raters, conf_txt, fmt_int(r$total)),
    kappa_test = sprintf("To show kappa exceeds %s when it is expected to be %s (positive proportion %s) with %s, you need %s samples.", p$k0, p$k1, p$p, test_txt, fmt_int(r$total)),
    kappa_est = sprintf("To estimate a kappa of about %s to within \u00b1%s (positive proportion %s) with %s, you need %s samples.", p$k, p$precision, p$p, conf_txt, fmt_int(r$total)),
    alpha_test = sprintf("To show Cronbach's alpha exceeds %s when it is expected to be %s (%s items) with %s, you need %s respondents.", p$a0, p$a1, p$items, test_txt, fmt_int(r$total)),
    alpha_est = sprintf("To estimate a Cronbach's alpha of about %s to within \u00b1%s (%s items) with %s, you need %s respondents.", p$a, p$precision, p$items, conf_txt, fmt_int(r$total)),
    animal = sprintf("For a %s with %s group(s) and %s measurement(s), the resource equation gives %s to %s animals or units per group (total %s to %s%s). Using more than the maximum adds animals without adding useful information.",
                     e$design, p$k, p$r, e$nmin, e$nmax, e$Nmin, e$Nmax, if (isTRUE(p$sacrifice == 1)) ", with a separate set for each time point" else ""),
    anova = sprintf("To detect differences between %s group means (%s; SD %s) with %s, you need %s per group (total %s).",
                    length(p$means), paste(p$means, collapse = ", "), p$sd, test_txt, fmt_int(r$groups[[1]]), fmt_int(r$total)),
    survival = sprintf("To detect a hazard ratio of %.2f (median time %s vs %s %s) with %s (log-rank test), you need %s per group (total %s). Power depends on the number of events: about %s are needed. With %s %s of recruitment and %s %s of follow-up, about %.0f%% of subjects are expected to have the event.",
                       e$hr, p$m1, p$m2, p$unit %||% "months", test_txt, fmt_int(r$groups[[1]]), fmt_int(r$total), fmt_int(e$events),
                       p$accrual, p$unit %||% "months", p$followup, p$unit %||% "months", 100 * e$p_event))
  paste0(core, if (id == "animal") "" else drop_txt)
}

# Log-rank power / sample size, 1:1 allocation (Schoenfeld 1983 for events;
# event probability from exponential survival with uniform accrual, as in Collett).
# @param n subjects per group (NULL to solve for n)
power_survival <- function(n = NULL, m1, m2, accrual = 0, followup, alpha = 0.05, power = NULL, sides = "two.sided") {
  hr <- m1 / m2
  za <- stats::qnorm(1 - alpha / if (sides == "two.sided") 2 else 1)
  p_ev <- function(m) {
    lam <- log(2) / m
    if (accrual <= 0) return(1 - exp(-lam * followup))
    1 - (exp(-lam * followup) - exp(-lam * (accrual + followup))) / (lam * accrual)
  }
  pe <- (p_ev(m1) + p_ev(m2)) / 2
  if (is.null(n)) {
    d <- 4 * (za + stats::qnorm(power))^2 / log(hr)^2
    return(list(n = d / (2 * pe), power = power, events = d, p_event = pe, hr = hr))
  }
  d <- 2 * n * pe
  list(n = n, power = stats::pnorm(sqrt(d / 4) * abs(log(hr)) - za), events = d, p_event = pe, hr = hr)
}

# Pre-specified Study Plan (Sample Size -> Analyze link) ---------------------------------

# Map a Sample-Size design ID to matching Plotwise primary test IDs
ss_planned_tests <- function(design_id) {
  switch(design_id %||% "",
    one_mean   = c("one_sample_t", "one_sample_wilcox", "describe"),
    two_means  = c("welch_t", "student_t", "mann_whitney", "boot_diff"),
    paired     = c("paired_t", "wilcoxon_paired", "bland_altman", "boot_diff"),
    rm         = c("rm_anova", "friedman", "twoway_rm", "mixed_model"),
    one_prop   = c("goodness_of_fit"),
    two_props  = c("chisq", "fisher", "cochran_armitage"),
    mcnemar    = c("mcnemar"),
    corr_test  = c("pearson", "spearman", "kendall", "boot_cor", "linreg"),
    corr_est   = c("pearson", "spearman", "kendall", "boot_cor"),
    snsp       = c("diag_2x2"),
    auroc_test = c("roc", "roc_compare"),
    auroc_est  = c("roc", "roc_compare"),
    logistic   = c("logistic"),
    cox        = c("multi_cox"),
    icc_test   = c("icc"),
    icc_est    = c("icc"),
    kappa_test = c("cohens_kappa"),
    kappa_est  = c("cohens_kappa"),
    alpha_test = c("cronbach_alpha"),
    alpha_est  = c("cronbach_alpha"),
    animal     = c("anova", "anova_dunnett", "welch_anova", "kruskal", "rm_anova", "friedman", "twoway_anova", "twoway_rm", "mixed_model"),
    anova      = c("anova", "anova_dunnett", "welch_anova", "kruskal"),
    survival   = c("km_logrank", "km_gehan", "rmst"),
    character()
  )
}

# Build a serialisable Study Plan snapshot from ss_calc() output
make_study_plan <- function(power_res, note = "") {
  if (is.null(power_res) || !is.null(power_res$error)) {
    stop("Calculate a valid sample size before saving a study plan.", call. = FALSE)
  }
  d <- SS_DESIGNS[[power_res$id]]
  planned <- ss_planned_tests(power_res$id)
  p <- power_res$p %||% list()
  list(
    design_id = power_res$id,
    design_label = d$label %||% power_res$id,
    created_at = format(Sys.time(), "%Y-%m-%d %H:%M"),
    alpha = as.numeric(p$alpha %||% 0.05),
    power = as.numeric(p$power %||% 0.8),
    planned_total = as.numeric(power_res$total %||% NA_real_),
    planned_total_dropout = as.numeric(power_res$total_drop %||% power_res$total %||% NA_real_),
    planned_per_group = as.numeric(power_res$groups[[1]] %||% NA_real_),
    planned_tests = planned,
    primary_test = if (length(planned)) planned[1] else NULL,
    sentence = as.character(power_res$sentence %||% ""),
    note = trimws(as.character(note %||% ""))
  )
}

# Count independent experimental units in a loaded Plotwise table
actual_sample_counts <- function(tbl, design_id = NULL) {
  if (is.null(tbl) || is.null(tbl$data)) return(list(total = 0L, unit = "observations"))
  ty <- tbl$type %||% "column"
  if (identical(ty, "nested")) {
    a <- tryCatch(aggregate_to_units(nested_long(tbl)), error = function(e) NULL)
    n <- if (is.null(a)) 0L else nrow(a)
    return(list(total = n, unit = paste0(table_design(tbl)$unit_name, "s")))
  }
  if (identical(ty, "column")) {
    if (isTRUE(design_id %in% c("paired", "icc_test", "icc_est")) || isTRUE(tbl$paired)) {
      d <- tbl$data
      ok <- rowSums(!is.na(d)) == ncol(d)
      return(list(total = sum(ok), unit = "paired subjects"))
    }
    l <- tryCatch(column_long(tbl), error = function(e) NULL)
    return(list(total = if (is.null(l)) 0L else nrow(l), unit = "observations"))
  }
  if (identical(ty, "contingency")) {
    m <- tryCatch(contingency_matrix(tbl), error = function(e) NULL)
    return(list(total = if (is.null(m)) 0L else sum(m), unit = "counts"))
  }
  if (identical(ty, "survival")) {
    l <- tryCatch(survival_long(tbl), error = function(e) NULL)
    return(list(total = if (is.null(l)) 0L else nrow(l), unit = "subjects"))
  }
  if (identical(ty, "grouped")) {
    l <- tryCatch(grouped_long(tbl), error = function(e) NULL)
    if (!is.null(l) && !is.null(l$subject)) return(list(total = length(unique(l$subject)), unit = "subjects"))
    return(list(total = if (is.null(l)) 0L else nrow(l), unit = "observations"))
  }
  if (identical(ty, "xy")) {
    d <- tbl$data
    ok <- if (ncol(d) >= 2L) is.finite(suppressWarnings(as.numeric(d[[1]]))) & rowSums(!is.na(d[, -1, drop = FALSE])) > 0L else logical()
    return(list(total = sum(ok), unit = "XY rows"))
  }
  d <- tbl$data
  list(total = sum(rowSums(!is.na(d)) > 0L), unit = "rows")
}

# Compare an active table / test / alpha against a locked Study Plan
check_study_plan <- function(plan, tbl = NULL, test = NULL, alpha = NULL) {
  if (is.null(plan)) return(NULL)
  cnt <- if (!is.null(tbl)) actual_sample_counts(tbl, plan$design_id) else list(total = NA_integer_, unit = "units")
  act_n <- cnt$total
  tgt_n <- plan$planned_total
  n_met <- if (is.na(act_n) || is.na(tgt_n)) NA else isTRUE(act_n >= tgt_n)
  planned_tests <- as.character(unlist(plan$planned_tests %||% character(), use.names = FALSE))
  test_match <- if (is.null(test) || !nzchar(test) || !length(planned_tests)) NA else isTRUE(test %in% planned_tests)
  alpha_match <- if (is.null(alpha) || is.na(plan$alpha)) NA else isTRUE(abs(as.numeric(alpha) - as.numeric(plan$alpha)) < 1e-9)

  warns <- character()
  if (isFALSE(n_met)) warns <- c(warns, sprintf("Under-enrolled: actual N = %s %s vs planned N = %s", act_n, cnt$unit, tgt_n))
  if (isFALSE(test_match)) warns <- c(warns, sprintf("Test mismatch: %s runs outside planned (%s)", TESTS[[test]]$label %||% test, paste(vapply(planned_tests, function(x) TESTS[[x]]$label %||% x, ""), collapse = " / ")))
  if (isFALSE(alpha_match)) warns <- c(warns, sprintf("Alpha changed: actual %s vs planned %s", alpha, plan$alpha))

  status <- if (length(warns)) "warn" else "ok"
  headline <- sprintf("Study plan: %s (planned N = %s%s)", plan$design_label, tgt_n,
                      if (!is.na(act_n)) sprintf(", actual N = %s %s", act_n, cnt$unit) else "")
  detail <- if (length(warns)) paste(warns, collapse = "; ")
            else if (!is.na(act_n)) "Sample size, test family and significance level match your pre-specified plan."
            else "Locked from Sample Size calculator. Load or enter data to check planned vs actual N."
  list(status = status, planned_total = tgt_n, actual_total = act_n, unit = cnt$unit,
       n_met = n_met, test_match = test_match, alpha_match = alpha_match, headline = headline, detail = detail)
}
