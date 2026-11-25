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
                   "readxl", "writexl", "svglite", "htmltools", "jsonlite", "htmlwidgets",
                   "lubridate", "nlme", "MASS", "ggrepel", "janitor", "tidyr", "dplyr",
                   "stringr", "rlang", "zip"))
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

- **Start Hub & Quick Jump (`⌘K`)**: four entry pathways on the Start page (**Your data** / import & Data Assistant, **Find a test**, **Start from a plot** Visual Plot Gallery, and **Pick a layout**), plus **Quick Jump (`⌘K`)** (`R/quick_jump.R`) to jump straight to any test or specialised module with starter templates. Includes `27` main example datasets (published R datasets with their source plus labelled simulated examples), `10` biochemistry examples, and `13` *Drosophila* datasets.
- **Data & Cleaning**: an editable grid that accepts paste from Excel, plus CSV/Excel import and a Data Assistant (`R/dataset.R`, `R/cleaning.R`, `R/app_assistant.R`) covering profiling, type/date conversion (`lubridate`), missing-data logs, multi-file combination (`R/combine.R`), and long ↔ wide reshaping.
- **Learn**: five tabs. *Lessons*: nine short interactive lessons (experimental unit and
  pseudoreplication; SD vs SEM vs CI; what a p value means; effect sizes and CIs; paired vs
  unpaired; normality and rank tests; multiple comparisons; power; showing the data), each with
  a simulation to play with, the common mistake, what Plotwise does about it, a check-yourself
  question, a link to a real example and verified sources. *Which analysis?*: step-by-step
  guide, a left-to-right flowchart of the decision map (narrow it to one branch; click an
  analysis to open it) and the full map. *Key ideas* (glossary), *Rules & conventions*
  (thresholds, bootstrap, decimals) and *Books & papers*. Lesson content and demos are in
  `R/learn.R`, the page in `R/app_learn.R`.
- **Analyze & Sensitivity Checks**: a rule-based recommendation with reasons, visible step-by-step explanations of why combined methods are paired (shown across Steps 2–3, Results and the Learn decision map), and assumption checks (normality, equal variances, expected counts) shown as traffic lights. You can override the choice. Results include a plain-language summary, effect size, post-hoc comparisons, natural robustness sensitivity comparators & session multiplicity tracking (`R/sensitivity.R`), a "how to report it" sentence you can copy, and an Excel export.
- **Tests** (49 registered analyses): descriptives, one-sample t / Wilcoxon, Welch / Student t, Mann-Whitney, paired t, Wilcoxon matched-pairs, Welch ANOVA + Games-Howell (default for 3+ independent groups), one-way ANOVA + Tukey, one-way ANOVA + Dunnett vs control, Kruskal-Wallis + Dunn, repeated-measures ANOVA + Holm comparisons (unconditional Greenhouse-Geisser), Friedman + Holm comparisons, **method comparison & reliability** (Bland-Altman bias & 95% limits of agreement, intraclass correlation ICC(1,1)–ICC(A,k), Cohen's kappa with linear/quadratic weights, Cronbach's alpha with Feldt CI & item-drop diagnostics), Pearson, Spearman, Kendall's tau-b, simple linear regression (residual checks), **categorical** (chi-square, Fisher with 2×2 OR/RR/RD, paired McNemar mid-p, exact binomial / chi-square goodness-of-fit, Cochran-Armitage trend, 2×2 diagnostic accuracy sensitivity/specificity/PPV/NPV/LR+/LR−), PCA, **two-way ANOVA** (Type III, partial η², Sidak comparisons, optional log transform, plus **two-way repeated-measures / mixed ANOVA** via Greenhouse-Geisser or REML mixed model), **survival** (Kaplan-Meier, log-rank or Peto-Peto weighted log-rank, restricted mean survival time RMST, Cox hazard ratio, Schoenfeld PH check, reverse KM median follow-up), **dose-response** (4PL EC50/IC50 with CI, fixed Top/Bottom, EC50 comparison), **ROC** (AUC with DeLong CI, Youden cut-off, paired DeLong ROC comparison), **dataset regressions** (multiple linear, logistic, ordinal proportional-odds, Poisson and negative-binomial count models, multivariable Cox), and **bootstrap** (BCa CIs + permutation p values). Also keeps mean-based tests at large n (≥ 50 per group) without extreme skew.
- **Graph Editor, Plot Gallery & Figure Composer**: `58` unique graph types across `69` table-type slots (`R/plots.R`, `R/plots_gallery.R`), including scatter-dot, bar + points, box, violin, raincloud, beeswarm, ridgeline, lollipop, ECDF, dumbbell, waterfall, mean ± error, before-after (with optional group mean overlay `ba_mean`), Bland-Altman, XY + fit, LOESS/area, curve fit, dual-Y overlay, pLDDT/threshold-coloured curves, spectroscopy/chromatography peaks, dose-response curve on a log axis, grouped dot/bar/box, interaction plots and repeated-measures trajectories (spaghetti + means with optional proportional numeric X axis `rm_numeric_x`), Kaplan-Meier / cumulative incidence / RMST / reverse-KM curves, single ROC & paired ROC comparison curves, estimation plot, bootstrap histogram, grouped/stacked/percent bars, mosaic/balloon plots, proportion-with-CI trend plots, regression forest/diagnostic/predicted-probability plots, parallel coordinates, radar charts, and PCA scores/biplot/scree/loadings.
  - Publication & Origin-style editing controls: X ↔ Y axis flip (horizontal orientation), inside-frame legends, box frame border thickness, additional in-plot text annotations, per-series colours and linetypes, significant-bar highlight with trend connecting overlay, Okabe-Ito colour-blind-safe palette, greyscale fill patterns, Y-axis breaks, automatic significance brackets, and export to PNG, TIFF, PDF or SVG at 150–1200 dpi drawn at export size.
  - Standalone `ggplot2` script export (`R/plot_code.R`), `.plotwise` portable project archives & reusable style JSON themes (`R/project.R`), and a **5 Figure** multi-panel Figure Composer (`R/composer.R`) combining pinned Plotwise graphs with uploaded raster images (`png`, `jpeg`, `tiff`, `magick`).
  - Multivariable tables also offer **volcano analysis** (Welch or Mann-Whitney, on log2 values when possible, with Benjamini-Hochberg FDR), **clustered heatmap** (z-scores, dendrograms, group bar), and **correlation heatmap**.
- **Sample size & power**: follows Wan Nor Arifin's Sample Size Calculator (https://wnarifin.github.io/ssc_web.html) with the same formulas and rounding: single and two means (independent, paired, repeated measures), single, two and paired proportions (McNemar), correlation, sensitivity/specificity, AUROC, logistic and Cox regression (events per variable), ICC, kappa, Cronbach's alpha, and the resource equation for animal and lab experiments. Two extra designs not in that calculator: 3+ group ANOVA and log-rank survival. All 46 cross-check cases in `tests/testthat/test-samplesize.R` reproduce the calculator's own output exactly. Values can be pre-filled from the effect you just observed.
- **Number format**: choose decimals for estimates (default: one more than the raw data) and the p-value style (GraphPad, APA 7th ed. or NEJM). Test statistics and effect sizes use 2 decimals, and rounding never pushes a p value up to 0.05. Excel exports keep full precision.
- **Bootstrap safeguards**: checks independence, representativeness, skewness, ties and sample size (< 5 per group refused; 5–9 rough; 10–34 usable; ≥ 35 reliable).
- **References**: `215` entries in `REFS`, `9` `MODULE_REFS` groups, and `47` `RULES_OF_THUMB` entries in `R/references.R`, rendered on-screen and regenerated into `docs/REFERENCES.md` via `Rscript tools/build_references.R`.
- **Guidance pop-ups**: after each milestone, the app suggests next steps (switchable on/off).
- **Specialised modules (6 standalone workflows)**: Sample size & power, Propensity score matching, qPCR (MIQE 2.0), Batch correction, Enzyme kinetics & protein assays, and *Drosophila* experimental assays.
- **qPCR module (MIQE 2.0)**: imports Cq exports (QuantStudio, CFX, LightCycler, Rotor-Gene, etc.), estimates standard-curve efficiency/LOD/LLOQ, checks NTC/no-RT/5-cycle rule/IRCs, validates reference genes (geNorm M, CV), normalises to geometric mean (with Pfaffl / 2^-ΔΔCq fallbacks when needed), tests log2 normalised quantities per biological unit, plots log2 replicates/bars, and exports MIQE 2.0 checklists & Excel reports.
- **Propensity score matching module**: greedy nearest-neighbour (0.2 SD caliper) or optimal matching (Hungarian algorithm) matching MatchIt's `nearest` and `optimal` outputs, SMD/variance-ratio balance & Love plots, ATT effect estimates with cluster-robust SEs, and Excel export.
- **Batch correction module**: ComBat (empirical Bayes), linear model batch removal, and bridging/ratio-to-reference (Yu et al. 2023), matching `sva::ComBat` and `limma::removeBatchEffect`, with confounding guards, PCA before/after diagnostics, and one-click hand-offs to PCA or batch-adjusted two-way ANOVA.
- **Enzyme kinetics & protein assays module (`R/biochem.R`, `R/app_biochem.R`)**: Bradford/BCA/Lowry/A280 standard curves (linear & 4PL) + Recovery QC, substrate progress curves & tangent initial-rate estimation, 8 enzyme kinetics & inhibition views (Michaelis–Menten, Hill, substrate inhibition, Lineweaver–Burk, Eadie–Hofstee, Hanes–Woolf, Dixon, Cornish–Bowden, Cheng–Prusoff $K_i$), thermal CD/$T_m$ derivative melting, Arrhenius activation energy ($E_a$), and DLS Debye molecular weight, each with isolated per-tab graph styling.
- **Drosophila experimental assays module (`R/drosophila.R`, `R/drosophila_extra.R`, `R/app_drosophila.R`)**: seven-tab suite. New: **Metabolism & body weight** (wet/dry weight per fly and water content from weighed groups of flies, by sex; glucose, trehalose, glycogen and TAG normalised to protein or per fly; Tennessen et al. 2014, Musselman et al. 2011) and **Neurological assays** (Y-maze spontaneous alternation from arm-entry sequences, Lewis et al. 2017; open-field distance, speed and centre time, Martin 2004, Besson & Martin 2005; bang sensitivity with censored recovery times, Ganetzky & Wu 1982, Kuebler & Tanouye 2000; eye degeneration scores with Kruskal-Wallis + Dunn, Iyer et al. 2016). The original five tabs cover (1) Lifespan & stress survival (weighted log-rank tests, Wang–Allison max lifespan with Boschloo's exact test, Gompertz mortality MLE & LRT, vial check), (2) TriKinetics DAM sleep & circadian periodograms (5-min immobility rule, Harrisingh anticipation, actograms, Sokolove–Bushell $\chi^2$ & Lomb–Scargle periodograms), (3) Climbing/RING ($A_{50}$), CAFE capillary feeding, T-maze PI, Courtship conditioning & right-censored CCRT, (4) Developmental timing ($T_{50}$), fecundity AUC, & Smurf gut barrier ($S_{50}$), and (5) Fly crosses & 3-point mapping (Sturtevant/Haldane/Kosambi cM, CoC & Interference) + one-click Graph Editor presets, dynamically surfacing 33 verified primary citations.

## Layout

```text
R/tables.R           table types, sample data, conversions, validation
R/dataset.R          data assistant, type detection, long <-> wide reshaping
R/cleaning.R         janitor-based cleaning, date parsing, reproducible cleaning script
R/distribution.R     normality, skewness & distribution summaries
R/combine.R          multi-file run combining
R/examples.R         27 built-in main datasets + provenance metadata
R/nested.R           experimental units: design, nested tables, unit means, routing, nlme, override
R/record.R           analysis record: reproducible R script, rule trail, versions, SAMPL methods
R/sensitivity.R      natural comparator robustness checks & multiplicity tracking
R/agreement.R        Bland-Altman, intraclass correlation (ICC), Cohen's kappa, Cronbach's alpha
R/categorical_ext.R  McNemar mid-p, goodness-of-fit, Cochran-Armitage trend, 2x2 diagnostics
R/omics.R            volcano analysis, clustered and correlation heatmaps
R/advisor.R          49-analysis registry, recommendation rules, combination breakdowns
R/analyses.R         run_analysis(): all 49 tests, interpretation text
R/twoway.R           two-way ANOVA, two-way RM/mixed ANOVA (GG & REML), grouped plots
R/survival.R         Kaplan-Meier, log-rank, Peto-Peto, RMST, Cox, reverse KM + survival plots
R/doseresponse.R     4PL fitting + dose-response plot
R/roc.R              ROC / AUC + paired DeLong ROC comparison + ROC plots
R/regression.R       multiple linear, logistic, Cox, Poisson, negative-binomial & ordinal models
R/bootstrap.R        bootstrap CIs, permutation tests, estimation plot
R/power.R            sample size / power (Arifin 21 designs + ANOVA + log-rank)
R/qpcr.R             qPCR: efficiency, controls, normalisation, statistics, MIQE 2.0 checklist
R/batch.R            batch correction (ComBat, linear model, reference), design checks, plots
R/psm.R              propensity score matching, balance, treatment effect, plots
R/biochem.R          protein assays, kinetics/inhibition, thermal Tm, Arrhenius, DLS Debye
R/drosophila.R       Drosophila lifespan/Gompertz, DAM circadian, behaviour, dev/Smurf, genetics
R/drosophila_extra.R Drosophila body weight & metabolites; Y-maze, open field, bang sensitivity, eye score
R/plots.R            core graph specs -> ggplot2, patterns, brackets, broken axes, export
R/plots_gallery.R    extended 58-type plot gallery builders & Start-page metadata
R/plot_code.R        standalone reproducible ggplot2 script exporter
R/composer.R         patchwork multi-panel Figure Composer + raster upload panel helpers
R/project.R          .plotwise zip project persistence & style JSON import/export
R/quick_jump.R       Quick Jump (Cmd+K) catalogue & starter templates
R/format.R           estimate & GraphPad/APA/NEJM p-value formatting
R/guidance.R         next-step suggestions, glossary
R/references.R       215 citations, 9 module reference sets, 47 threshold rules
R/logging.R          local structured logging helper
R/app_ui.R           Shiny front-end layout, 4-card Start hub, Data/Analyze/Graph/Composer UI
R/app_server.R       Shiny reactive wiring, Plot/Project/Composer/Analysis server logic
R/app_modules.R      Modules pages: power, PSM, qPCR, batch correction, shared module_style_ui/server
R/app_biochem.R      Enzyme kinetics & protein assays UI + server
R/app_drosophila.R   Drosophila experimental assays UI + server
R/app_design.R       Experimental unit design declaration & override dialogs
R/app_assistant.R    Data assistant 3-step workflow UI + server
R/run_app.R          run_app() entry point
inst/www/            CSS + JS (Quick Jump, handsontable context actions, theme)
docs/HANDOFF.md      Project snapshot, rules, repository map & session progress log
docs/EVALUATION_GUIDE.md  Third-party evaluation checklist, audit rubric & transfer guide
docs/DESIGN.md       Architecture & scope overview
docs/REFERENCES.md   Generated bibliography & threshold rule provenance
```

The engine files (`R/` excluding `app_*.R` and `run_app.R`) do not depend on Shiny and are covered by the unit tests (`20` test files in `tests/testthat/`).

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
