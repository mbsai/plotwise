# Plotwise (working name)

Plotwise is a free, open-source tool for guided statistics and publication-quality
graphs, aimed at health-care, biology and basic science students. R does the computing. You choose the shape of your data, and the app
leads you through the analysis and the graphs. It uses no AI. All guidance comes from
explicit rules you can read in `R/advisor.R` and `R/guidance.R`.

## Run it (development)

Requires R ≥ 4.5 (the current and previous R release; see "Which R versions" in docs/DESKTOP.md) and the packages listed in `DESCRIPTION`:

```r
install.packages(c("shiny", "bslib", "shinyjs", "rhandsontable", "ggplot2", "scales",
                   "car", "rstatix", "emmeans", "survival", "boot", "patchwork", "pROC",
                   "readxl", "writexl", "svglite", "htmltools", "nlme", "MASS", "ggrepel", "janitor"))
```

Then, from this folder:

```bash
Rscript -e "shiny::runApp('app.R', launch.browser = TRUE)"
```

Run the tests:

```bash
Rscript -e "testthat::test_dir('tests/testthat')"
```

## Counting the right n: unit-aware analysis

Plotwise asks what one value in your table is before it runs a test: one independent experimental
unit (an animal, patient, plant, culture or batch), or one of several measurements from the same unit
(cells from one animal, wells from one culture, repeated readings). Counting sub-samples as if they
were independent, called pseudoreplication, makes n too large and p values too small (Hurlbert 1984;
Lazic 2010; Lazic et al. 2018). How Plotwise handles it:

- **Design declaration**: the Data page asks the question. If it was never answered, the first Run asks
  before any test. The built-in examples declare their unit.
- **Nested table**: one row per measurement, with Group, Unit and Value columns. Declaring sub-samples
  on a Column table converts it.
- **One value per unit by default**: Nested tables are analysed on the mean of each unit. If the same
  units appear in every group, the paired or repeated-measures test is used instead. With fewer than
  3 units in a group, the output is descriptive only.
- **Mixed model**: an optional linear mixed model with a random intercept per unit (`nlme`).
- **Override**: testing raw sub-samples as if independent needs a written reason, which is printed
  at the start of the report sentence and stored in the analysis record.
- **Traffic lights and reporting**: an independence check leads the traffic lights for Column, Grouped,
  XY, Multivariable and Nested tables. Results report n as units with sub-samples, e.g.
  "n = 4 lots, 36 readings".
- **SuperPlot** (Lord et al. 2020): the default graph for nested data, showing every sub-sample coloured
  by its unit, the unit means, and the summary and brackets calculated from the unit means.
- **Decision map**: asks how many values were recorded per unit before suggesting a test.

`tests/testthat/test-nested.R` covers this:
- results match the same tests run directly on unit means;
- the mixed model matches `nlme` and `lme4` + Kenward-Roger;
- a units-in-both-groups design is routed to the paired test;
- a simulation with no true effect shows that pseudoreplication inflates false positives while the
  unit-level test stays near 5%.

## Reproducible analysis record

Every result can be exported:
- an **R script** that contains the analysed data and reproduces the result with the same R
  functions the app uses;
- the **data** as CSV;
- the **rule trail**: table type, declared design, the advisor's rules, any test you chose instead,
  routing, overrides and every assumption check;
- the **software versions**;
- a **methods paragraph** covering the SAMPL reporting items (Lang & Altman 2015).

`tests/testthat/test-record.R` runs the script for every test type with `Rscript`. The p value must be
identical to the app's and the effect size must agree to 1e-12.

## What it does now (v0.2)

- **Start**: pick a table type (Column, XY, Grouped, Contingency, Survival, Nested, Multivariable), or answer two
  questions and let the app pick one. Sample data is provided for each type.
- **Examples**: 16 real, published datasets that ship with R (e.g. PlantGrowth, sleep, iris,
  ToothGrowth, Puromycin, MASS::birthwt, survival::lung, and nlme::Oxide for nested data), each
  shown with its field, description and original source. One simulated metabolite panel, labelled
  as simulated, is included for volcano plots and heatmaps. The decision map picks a fitting example for each analysis.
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
  any resolution from 150 to 1200 dpi (slider; the pixel size is shown). The Y axis can be broken
  (two stacked panels), with a suggested gap and a warning about distorted bar lengths. Multivariable
  tables also offer a **volcano analysis**: every variable is compared between two groups (Welch or
  Mann-Whitney, on log2 values when possible) with Benjamini-Hochberg false discovery rate. There is
  also a **clustered heatmap** (z-scores, dendrograms, group bar) and a **correlation heatmap**.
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
- **qPCR module (MIQE 2.0)**: import the Cq export from any instrument (QuantStudio, CFX,
  LightCycler, Rotor-Gene and similar column names are recognised). The module:
  - estimates PCR efficiency from standard curves, with a 95% CI, LOD, LLOQ and prediction intervals;
  - checks NTC and no-RT controls (including the 5-cycle rule), technical replicates and inter-run
    calibrators;
  - validates reference genes (geNorm M, CV, whether the normalisation factor changes with the
    treatment) and normalises to their geometric mean;
  - tests log2 normalised quantities, one value per biological replicate (Welch, or ANOVA with
    Dunnett or Tukey);
  - reports fold changes with 95% CIs and draws a publication graph of every replicate on a log2 axis;
  - writes a methods paragraph, a figure legend and the MIQE 2.0 checklist (Bustin et al. 2025),
    pre-filled where the analysis can document an item, plus an Excel report;
  - adapts to what was measured. An **Analysis plan** tab checks efficiency, reference genes,
    biological and technical replicates, controls and plates, and states the analysis and
    presentation for each. Fallbacks:
    - entered efficiencies (Pfaffl);
    - 100% assumed (2^-ΔΔCq, with per-sample ΔCq);
    - one reference gene or none (absolute quantities from standard curves);
    - n = 1 per group (descriptive only, no error bars);
  - offers dot plots, bar graphs of geometric means (log2 axis from 1 or linear from 0, with 95% CI
    or geometric SD and the replicates as points), fold-change points or bars, and absolute
    quantities. It never offers fold change ± SEM.

  It deliberately does not use the 2^-ΔΔCq shortcut, which MIQE 2.0 discourages.
- **Modules menu**: Sample size & power, Propensity score matching, qPCR and Batch correction.
- **Propensity score matching module**: for observational data. Choose the treatment, the baseline
  covariates and (optionally) an outcome. The module:
  - estimates the propensity score by logistic regression;
  - matches by greedy nearest neighbour (0.2 SD caliper, with or without replacement) or optimal
    matching (Hungarian algorithm, smallest total distance), 1:1 to 1:5, on the logit of the
    propensity score or the Mahalanobis distance of the covariates, with optional exact matching on
    categories; results agree with MatchIt's `nearest` and `optimal` methods (checked in the tests);
  - checks balance with standardised mean differences and variance ratios (with a Love plot)
    and shows the overlap of propensity scores;
  - estimates the effect in the treated with cluster-robust standard errors (mean difference, or
    risk difference for yes/no outcomes);
  - writes a methods paragraph and exports the matched data to Excel.

  The example uses real data: maternal smoking and birth weight (`MASS::birthwt`).
- **Batch correction module**: ComBat (empirical Bayes), a linear model that removes batch means
  while keeping group differences, or a reference sample measured in every batch (bridging /
  ratio-to-reference, Yu et al. 2023). The reference method also works when groups and batches
  are confounded. Both are implemented in base R and match `sva::ComBat` and
  `limma::removeBatchEffect` exactly. The module includes:
  - a design check that refuses to correct when batch and group are completely confounded;
  - PCA and per-variable plots before and after correction, and the share of variation due to batch;
  - one-click hand-offs: corrected data to PCA, or the original data with batch in the model for a
    two-way ANOVA, as Nygaard et al. (2016) recommend for p values.

## Layout

```
R/tables.R     table types, sample data, conversions, validation
R/nested.R     experimental units: design, nested tables, unit means, routing, mixed model, override
R/record.R     analysis record: reproducible R script, rule trail, versions, SAMPL methods
R/omics.R      volcano analysis, clustered and correlation heatmaps
R/advisor.R    test registry + recommendation rules
R/analyses.R   run_analysis(): every test, interpretation text
R/twoway.R     two-way ANOVA + grouped plots
R/survival.R   Kaplan-Meier, log-rank, Cox, reverse KM + survival plots
R/doseresponse.R  4PL fitting + dose-response plot
R/roc.R        ROC / AUC + ROC plot
R/bootstrap.R  bootstrap CIs, permutation tests, estimation plot
R/power.R      sample size / power
R/qpcr.R       qPCR: efficiency, controls, normalisation, statistics, MIQE 2.0 checklist
R/batch.R      batch correction (ComBat, linear model), design checks, plots
R/psm.R        propensity score matching, balance, treatment effect, plots
R/plots.R      graph spec → ggplot, export
R/guidance.R   next-step rules + glossary
R/references.R citations for every test, glossary term and rule of thumb
R/app_ui.R, R/app_server.R   Shiny front end
R/app_modules.R               Modules pages: propensity score matching, qPCR, batch correction
R/app_design.R                design questions, analysis level and override dialog
inst/www/      CSS + JS
docs/DESIGN.md architecture, roadmap, desktop packaging plan
```

The engine files (everything except `app_*.R`) do not depend on Shiny and are covered
by the unit tests.

## Installing and updating the desktop app

Download the installer for your system from the
[Releases page](https://github.com/mbsai/plotwise/releases/latest). On Windows use the
`…-setup.exe` (one installer type only: an `.msi` and a `setup.exe` install would be two
separate copies). Plotwise checks for a new version once a day when it starts (and on
request, from the "Check for updates" link). When one is available it asks before doing
anything; "Install now" downloads it, installs it and restarts Plotwise. Installing a new
version over an old one keeps your settings and the R packages Plotwise already installed;
new packages a version needs are installed on its first start.

## Code signing policy

Windows releases are signed. Free code signing provided by
[SignPath.io](https://signpath.io), certificate by [SignPath Foundation](https://signpath.org).

- Committers and reviewers: [Plotwise contributors](https://github.com/mbsai/plotwise/graphs/contributors)
- Approvers: the project owner ([@mbsai](https://github.com/mbsai))

Only installers built by this repository's GitHub Actions workflow from the public source
code are signed, and every signing request is approved by hand.

Privacy: Plotwise does not send your data anywhere; all analyses run on your computer. The
only network requests are the ones you start (installing R and R packages from CRAN) and the
daily update check, which downloads a small file listing the latest version from GitHub.

## Licence

GPL-3.0-or-later. See [LICENSE](LICENSE).
