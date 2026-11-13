# Plotwise (working name)

Plotwise is a free, open-source tool for guided statistics and publication-quality
graphs, aimed at health-care, biology and other students. R does the computing. It
works the way GraphPad Prism does: you choose the shape of your data, and the app
leads you through the analysis and the graphs. It uses no AI. All guidance comes from
explicit rules you can read in `R/advisor.R` and `R/guidance.R`.

## Run it (development)

Requires R ≥ 4.5 (the current and previous R release; see "Which R versions" in docs/DESKTOP.md) and the packages listed in `DESCRIPTION`:

```r
install.packages(c("shiny", "bslib", "shinyjs", "rhandsontable", "ggplot2", "scales",
                   "car", "rstatix", "emmeans", "survival", "patchwork", "pROC",
                   "readxl", "writexl", "svglite"))
```

Then, from this folder:

```bash
Rscript -e "shiny::runApp('app.R', launch.browser = TRUE)"
```

Run the tests:

```bash
Rscript -e "testthat::test_dir('tests/testthat')"
```

## What it does now (v0.1)

- **Start**: pick a table type (Column, XY, Grouped, Contingency, Survival, Multivariable), or answer two
  questions and let the app pick one. Sample data is provided for each type.
- **Examples**: 15 real, published datasets that ship with R (e.g. PlantGrowth, sleep, iris,
  ToothGrowth, Puromycin, MASS::birthwt, survival::lung), each shown with its field,
  description and original source. The decision map picks a fitting example for each analysis.
- **Data**: an editable grid that accepts paste from Excel, plus CSV/Excel import. A
  long-format group/value file is converted to one column per group. A "paired" toggle
  and live validation messages are included.
- **Analyze**: a rule-based recommendation with reasons, and assumption checks
  (normality, equal variances, expected counts) shown as traffic lights. You can
  override the choice. Results include a plain-language summary, effect size,
  post-hoc comparisons, a "how to report it" sentence you can copy, and an Excel export.
- **Tests**: descriptives, one-sample t / Wilcoxon, Welch / Student t, Mann-Whitney,
  paired t, Wilcoxon matched-pairs, one-way ANOVA + Tukey, Welch ANOVA + Games-Howell,
  Kruskal-Wallis + Dunn, repeated-measures ANOVA, Friedman, Pearson, Spearman, linear
  regression, chi-square, Fisher (with OR / RR / risk difference), PCA,
  **two-way ANOVA** (Type III, partial η², Sidak comparisons within each level, optional
  log transform), **survival** (Kaplan-Meier, log-rank or Gehan-Breslow-Wilcoxon, Cox hazard
  ratio, pairwise Holm comparisons, proportional-hazards check, reverse Kaplan-Meier median
  follow-up), **dose-response** (4-parameter logistic, EC50/IC50 with CI, fixed Top/Bottom,
  extra sum-of-squares comparison of EC50s), and **ROC** (AUC with DeLong CI, Youden cut-off,
  sensitivity/specificity/LR+ table), and **bootstrap** (BCa confidence intervals for
  differences in means or medians, paired or unpaired, with permutation-test p values; bootstrap
  CIs for correlation and slope; reproducible via a random seed).
- **Graph**: scatter-dot, bar + points, box, violin, mean ± error, before-after,
  XY + fit, dose-response curve on a log axis, grouped dot/bar/box and interaction plots,
  Kaplan-Meier / cumulative incidence / reverse-KM curves (censor marks, CI bands, median
  lines, number-at-risk table), ROC curve, estimation plot (differences with bootstrap distributions), bootstrap
  histogram, grouped / stacked / percent bars, PCA scores /
  biplot / scree / loadings.
  Significance brackets come from the analysis automatically. You can adjust colours
  (including a colour-blind-safe palette), points, lines, axes, fonts, legend and size.
  The preview is drawn at the export size. Export to PNG, TIFF, PDF or SVG at
  any resolution from 150 to 1200 dpi (slider; the pixel size is shown).
- **Sample size & power**: follows Wan Nor Arifin's Sample Size Calculator
  (https://wnarifin.github.io/ssc_web.html) with the same formulas and rounding: single and two
  means (independent, paired, repeated measures), single, two and paired proportions (McNemar),
  correlation, sensitivity/specificity, AUROC, logistic and Cox regression (events per
  variable), ICC, kappa, Cronbach's alpha, and the resource equation for animal and lab
  experiments. Two extra designs not in that calculator: 3+ group ANOVA and log-rank survival.
  All 46 cross-check cases in `tests/testthat/test-samplesize.R` reproduce the calculator's own
  output exactly. Values can be pre-filled from the effect you just observed.
- **Number format**: choose decimals for estimates (default: one more than the raw data)
  and the p-value style (GraphPad, APA 7th ed. or NEJM). Test statistics and effect sizes use
  2 decimals, and rounding never pushes a p value up to 0.05. Excel exports keep full precision.
- **Bootstrap safeguards**: the app checks independence, representativeness, skewness, ties
  and sample size (< 5 per group refused; 5–9 rough; 10–34 usable; ≥ 35 reliable). The Learn
  page explains when the bootstrap can be used.
- **References**: every result, recommendation and Sample size calculation has a
  "Method & references" section, and the Learn page lists the textbooks, method papers and
  the source of every threshold. The full list is in `docs/REFERENCES.md`, which is
  generated from `R/references.R` by `Rscript tools/build_references.R`.
- **Guidance pop-ups**: after each milestone, the app suggests next steps. They can be
  switched off.

## Layout

```
R/tables.R     table types, sample data, conversions, validation
R/advisor.R    test registry + recommendation rules
R/analyses.R   run_analysis(): every test, interpretation text
R/twoway.R     two-way ANOVA + grouped plots
R/survival.R   Kaplan-Meier, log-rank, Cox, reverse KM + survival plots
R/doseresponse.R  4PL fitting + dose-response plot
R/roc.R        ROC / AUC + ROC plot
R/bootstrap.R  bootstrap CIs, permutation tests, estimation plot
R/power.R      sample size / power
R/plots.R      graph spec → ggplot, export
R/guidance.R   next-step rules + glossary
R/references.R citations for every test, glossary term and rule of thumb
R/app_ui.R, R/app_server.R   Shiny front end
inst/www/      CSS + JS
docs/DESIGN.md architecture, roadmap, desktop packaging plan
```

The engine files (everything except `app_*.R`) do not depend on Shiny and are covered
by the unit tests.
