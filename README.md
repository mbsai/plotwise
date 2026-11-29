# Plotwise (working name)

Plotwise is a free, open-source tool for guided statistics and publication-quality
graphs, aimed at health-care, biology and basic science students. R does the computing. You choose the shape of your data, and the app
leads you through the analysis and the graphs. It uses no AI. All guidance comes from
explicit rules you can read in `R/advisor.R` and `R/guidance.R`.

## Install

**Desktop app** (no R knowledge needed): download the installer for Windows, macOS or Linux from
the [latest release](https://github.com/mbsai/plotwise/releases/latest). It installs R and the
packages it needs.

**R package**: Plotwise is also an R package (requires R ≥ 4.5). Until it is on CRAN, install it from a
copy of this repository and start the app with `run_app()`:

```r
install.packages(c("shiny", "bslib", "shinyjs", "rhandsontable", "ggplot2", "scales", "car",
                   "rstatix", "emmeans", "survival", "boot", "patchwork", "pROC", "readxl",
                   "writexl", "jsonlite", "nlme", "MASS", "zip", "lme4"))
install.packages("path/to/plotwise", repos = NULL, type = "source")
plotwise::run_app()
```

Optional packages (listed under `Suggests` in `DESCRIPTION`; Plotwise says when one is needed):
`svglite` (SVG export), `ggrepel` (labels that avoid each other), `janitor` (snake/Title/Sentence
column-name styles), `lubridate` (reading text as dates), and for advanced analyses `glmnet`, `mice`,
`geepack`, `cmprsk`, `ranger`, `JMbayes2`, `MatchIt`, `optmatch`, and the Bioconductor packages
`limma`, `sva`, `edgeR`, `DESeq2` and `mixOmics` (install with `BiocManager::install()`). The desktop
app installs the common ones automatically.

**Using Plotwise from R.** The advice, analyses, graphs and records the app shows are also
available as functions (see `vignette("plotwise")` and `help(package = "plotwise")`):

```r
library(plotwise)
tb  <- example_table("plantgrowth")          # or pw_table(your_data, "column", unit = "plant")
a   <- advise(tb, "compare")                 # recommended analysis, reasons, checks
res <- run_analysis(tb, a)                   # estimates, tests, plain-language summary
plot(res)                                    # the graph, with significance brackets
rec <- analysis_record(res, advice = a)      # Methods, Results and a reproducing R script
write_record(rec, "my_analysis")
sample_size("two_means", sd = 10, diff = 5)
```

## Run it (development)

From this folder:

```bash
Rscript -e "shiny::runApp('app.R', launch.browser = TRUE)"
```

Run the tests from the source tree, or check the package as CRAN does:

```bash
Rscript -e "testthat::test_dir('tests/testthat')"
```

```bash
R CMD build . && R CMD check --as-cran plotwise_*.tar.gz
```

## Describe your study, and let the design choose the analysis

On the Data page, **Describe your study** asks what each column is: the outcome (a measurement, a
count, yes / no, x out of n, a score, or time to event), the factors, the experimental unit and any
sub-units, what is repeated over time, batches and covariates. Plotwise guesses, you confirm; it
reads the design back in plain words, draws it and checks it (too few units per group, a batch
confounded with a group, counts above their total, missing combinations, labels that change within
a unit). **Analyse this design** then picks the model by explicit rules: a linear model, a linear
mixed model with the unit as a random effect, a binomial model for x out of n, Poisson or negative
binomial for counts, logistic for yes / no, proportional odds for scores, or Cox for time to event.
The formula is shown, terms get Type III tests, groups are compared with Tukey-adjusted estimated
means (emmeans), the graph shows one point per unit with the model estimates, and the methods text
and a standalone R script are written for you. Assay pages (Drosophila, mouse, zebrafish) can send
their table here with **Analyse with your study design** when a lab adds factors, batches or time
points that the assay page does not cover.

## Converting time units

When a table has a time column (a time word in its name, the Time column of a Survival table, or
the time role of a Dataset), **Time units** on the Data page converts it, for example days to
months or years. Where columns are free (Dataset, Multivariable, Data assistant), the converted
values go into a new column by default and the original stays for checking; in tables where each
column has a fixed place (such as Survival, where Time is column 1) the column is converted in
place and renamed. Every conversion is logged and can be undone. Months and years use average
calendar lengths (1 month = 30.4375 days, 1 year = 365.25 days), a Plotwise convention that is
written into the log and the cleaning script.

## Your own table layout in every module

Module tables (assays, model organisms, enzyme kinetics, batch correction, propensity matching)
are not fixed templates. Right-click a table to rename, add or remove columns, or to stack
columns such as Day 5 / Day 10 / Day 20 into rows. Every analysis shows **Match your columns**:
Plotwise guesses which of your columns is the age, the group, the vial, the animal, the
temperature and so on, and you can change any guess. Choose several columns as the Group (for
example Genotype and Sex) to compare every combination.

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
  Methods describe what was done (unit, test, sidedness, significance level, adjustment, how
  assumptions were checked); the observed numbers (sample sizes, estimates, assumption-check
  results) are given separately for the Results section;
- a **combined methods paragraph** for every analysis run in the session, with shared sentences
  written once and a note when several analyses were run on the same data.

`tests/testthat/test-record.R` runs the script for every test type with `Rscript`. The p value must be
identical to the app's and the effect size must agree to 1e-12.

## What it does now (v0.2)

- **Start Hub & Quick Jump (`⌘K`)**: four entry pathways on the Start page (**Your data** / import & Data Assistant, **Find a test**, **Start from a plot** Visual Plot Gallery, and **Pick a layout**), plus **Quick Jump (`⌘K`)** (`R/quick_jump.R`) to jump straight to any test or specialised module with starter templates. Includes `27` main example datasets (published R datasets with their source plus labelled simulated examples), `10` biochemistry examples, and `13` *Drosophila* datasets.
- **Data & Cleaning**: an editable grid that accepts paste from Excel, plus CSV/Excel import and a Data Assistant (`R/dataset.R`, `R/cleaning.R`, `R/app_assistant.R`) covering profiling, type/date conversion (`lubridate`), missing-data logs, multi-file combination (`R/combine.R`), and long ↔ wide reshaping. Every cleaning step and change of layout is checked (`R/integrity.R`): rows, experimental units, measured values and missing cells before and after, rows removed per group, and repeated observations of the same unit. Steps that are analysis decisions rather than cleaning (removing outliers, averaging replicates, imputing, transforming to pass a test, normalising, choosing variables by p value) are explained and routed to the part of Plotwise that handles them; they are also found by Quick Jump. **Make groups** splits a variable (median, thirds, quarters, own cut-offs, or fold change up / no change / down) into a new grouping column; on multivariable tables it can become the grouping used by heatmaps, volcano, PCA and tests (`R/stratify.R`, with cautions from Royston et al. 2006 and Altman et al. 1994).
- **Learn**: six tabs. *Graphs explained* (`R/learn_graphs.R`): a card for each of the 61 graphs in the
  plot gallery (what it shows, how to read it, when to use it, what to watch out for, the matching
  analysis, sources, and "Open with example data"), plus ten ideas behind good graphs, each with a small
  simulation (show the data; bins and smoothing; log axes; where an axis starts; heatmap scaling; two
  y-axes; colour for colour-blind readers; overplotting; correlation vs agreement; scaling before PCA).
  The same card opens from the Graph page (the (i) button next to the graph type). *Lessons*: nine short interactive lessons (experimental unit and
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
- **Graph Editor, Plot Gallery & Figure Composer**: `58` unique graph types across `69` table-type slots (`R/plots.R`, `R/plots_gallery.R`), including scatter-dot, bar + points, box, violin, raincloud, beeswarm, ridgeline, lollipop, ECDF, dumbbell, waterfall, mean ± error, before-after (with optional group mean overlay `ba_mean`), Bland-Altman, XY + fit, LOESS/area, curve fit, dual-Y overlay, pLDDT/threshold-coloured curves, spectroscopy/chromatography peaks, dose-response curve on a log axis, grouped dot/bar/box, interaction plots and repeated-measures trajectories (spaghetti + means with optional proportional numeric X axis `rm_numeric_x`), Kaplan-Meier / cumulative incidence / RMST / reverse-KM curves, single ROC & paired ROC comparison curves, estimation plot, bootstrap histogram, grouped/stacked/percent bars, mosaic/balloon plots, proportion-with-CI trend plots, regression forest/diagnostic/predicted-probability plots, parallel coordinates, radar charts, and PCA scores/biplot/scree/loadings. Sankey flow (contingency rows → columns) and alluvial plots (dataset: categorical columns as stages, flows traced by the first or last stage) are drawn without extra packages.
  - Publication & Origin-style editing controls: X ↔ Y axis flip (horizontal orientation), inside-frame legends, box frame border thickness, additional in-plot text annotations, per-series colours and linetypes, significant-bar highlight with trend connecting overlay, Okabe-Ito colour-blind-safe palette, greyscale fill patterns, Y-axis breaks, automatic significance brackets, and export to PNG, TIFF, PDF or SVG at 150–1200 dpi drawn at export size.
  - Standalone `ggplot2` script export (`R/plot_code.R`), `.plotwise` portable project archives & reusable style JSON themes (`R/project.R`), and a **5 Figure** multi-panel Figure Composer (`R/composer.R`) combining pinned Plotwise graphs with uploaded raster images (`png`, `jpeg`, `tiff`, `magick`). Uploaded images can be cropped (edge sliders, or *Trim white margins*); the original file and the crop are kept, also in saved projects.
  - Multivariable tables also offer **volcano analysis** (Welch or Mann-Whitney, on log2 values when possible, with Benjamini-Hochberg FDR), **clustered heatmap** (z-scores, dendrograms, group bar), and **correlation heatmap**.
- **Sample size & power: guided planner** (`R/ss_guide.R`, `R/app_ss_guide.R`): five short steps for people planning their first study: the study system (cell culture, mice/rats, zebrafish, Drosophila, people, plants, chemistry), what counts as n (biological vs technical replicates, with examples for that system; cages, litters, dishes or clutches treated as a whole, using the design effect 1 + (k − 1) ICC), the main question, where the expected effect comes from (smallest effect that matters, pilot data with the upper 80% confidence limit of the SD, a published study, or Cohen's d with a warning) and the error rates. The questions, the outcome hint and the starting values follow the chosen organism (for example tumour volume for mice, heart rate for zebrafish larvae, climbing for flies); they are examples to replace. For lab and animal studies a reality check compares the n with the resource-equation range for the same design and, when the n is much larger, says why and what usually brings it down (a larger smallest-relevant effect, less variability through blocking or matched animals, within-animal designs). The plan explains why this n, shows a sensitivity table (effect ±25%, SD ±20%), power for fewer or more units, how much technical replicates help, a justification paragraph for a protocol, ethics application or grant, and answers to the questions reviewers usually ask; it can be downloaded or copied into the calculator.
- **Sample size & power: calculator**: follows Wan Nor Arifin's Sample Size Calculator (https://wnarifin.github.io/ssc_web.html) with the same formulas and rounding: single and two means (independent, paired, repeated measures), single, two and paired proportions (McNemar), correlation, sensitivity/specificity, AUROC, logistic and Cox regression (events per variable), ICC, kappa, Cronbach's alpha, and the resource equation for animal and lab experiments. Two extra designs not in that calculator: 3+ group ANOVA and log-rank survival. All 46 cross-check cases in `tests/testthat/test-samplesize.R` reproduce the calculator's own output exactly. Values can be pre-filled from the effect you just observed.
- **Number format**: choose decimals for estimates (default: one more than the raw data) and the p-value style (GraphPad, APA 7th ed. or NEJM). Test statistics and effect sizes use 2 decimals, and rounding never pushes a p value up to 0.05. Excel exports keep full precision.
- **Bootstrap safeguards**: checks independence, representativeness, skewness, ties and sample size (< 5 per group refused; 5–9 rough; 10–34 usable; ≥ 35 reliable).
- **References**: `215` entries in `REFS`, `9` `MODULE_REFS` groups, and `47` `RULES_OF_THUMB` entries in `R/references.R`, rendered on-screen and regenerated into `docs/REFERENCES.md` via `Rscript tools/build_references.R`.
- **Guidance pop-ups**: after each milestone, the app suggests next steps (switchable on/off).
- **Specialised modules**, in the top-bar **Modules** menu and on the Start page, grouped as *Plan* (Sample size & power), *Lab workflows* (qPCR (MIQE 2.0), Enzyme kinetics & protein assays, Model organisms (mouse, rat, zebrafish and *Drosophila*), Batch correction) and *Statistics* (Advanced analyses). Propensity score matching sits in Advanced analyses under "Observational studies (causal)", next to IPTW and mediation, and keeps its step-by-step matching workspace.
- **Advanced analyses** (`R/adv_*.R`, `R/app_advanced.R`; 26 methods, each checked in `tests/testthat/test-advanced.R` against an established package):
  - *Prediction models*: model building with splines and interactions, stepwise AIC/BIC, lasso / ridge / elastic net (`glmnet`), bootstrap optimism correction of the whole procedure (checked against `rms::validate`), calibration, Brier score, nomogram, selection stability; unadjusted associations table; Firth logistic regression (`logistf`); decision curves (`dcurves`); added value of a marker (ΔAUC, NRI, IDI; `nricens`); Riley sample size (`pmsampsize`).
  - *Survival*: time-dependent Cox via `tmerge`, landmark analysis, competing risks (Aalen-Johansen, Gray's test, Fine-Gray, cause-specific Cox; `cmprsk`), time-dependent AUC(t) (`timeROC`), stratified / clustered / frailty Cox with time-varying effects, joint models (`JMbayes2`, optional).
  - *Repeated measures and missing data*: linear mixed models over time, ANCOVA on baseline, GEE (`geepack`), GLMM (`lme4`), multiple imputation with Rubin's rules (`mice`).
  - *Omics*: PLS-DA / sparse PLS-DA and OPLS-DA with cross-validation and permutation tests (`pls`, `ropls`), limma moderated t, RNA-seq counts (edgeR / DESeq2), random forests (`ranger`).
  - *Other designs*: IPTW with balance diagnostics and robust SE (`sandwich`), equivalence tests (TOST; `TOSTER`), meta-analysis (fixed, DL, REML; `metafor`), mediation (`mediation`).
- **qPCR module (MIQE 2.0)**: imports Cq exports (QuantStudio, CFX, LightCycler, Rotor-Gene, etc.), estimates standard-curve efficiency/LOD/LLOQ, checks NTC/no-RT/5-cycle rule/IRCs, validates reference genes (geNorm M, CV), normalises to geometric mean (with Pfaffl / 2^-ΔΔCq fallbacks when needed), tests log2 normalised quantities per biological unit, plots log2 replicates/bars, and exports MIQE 2.0 checklists & Excel reports.
- **Propensity score matching module**: greedy nearest-neighbour (0.2 SD caliper) or optimal matching (Hungarian algorithm) matching MatchIt's `nearest` and `optimal` outputs, SMD/variance-ratio balance & Love plots, ATT effect estimates with cluster-robust SEs, and Excel export.
- **Batch correction module**: ComBat (empirical Bayes), linear model batch removal, and bridging/ratio-to-reference (Yu et al. 2023), matching `sva::ComBat` and `limma::removeBatchEffect`, with confounding guards, PCA before/after diagnostics, and one-click hand-offs to PCA or batch-adjusted two-way ANOVA.
- **Enzyme kinetics & protein assays module (`R/biochem.R`, `R/app_biochem.R`)**: Bradford/BCA/Lowry/A280 standard curves (linear & 4PL) + Recovery QC, substrate progress curves & tangent initial-rate estimation, 8 enzyme kinetics & inhibition views (Michaelis–Menten, Hill, substrate inhibition, Lineweaver–Burk, Eadie–Hofstee, Hanes–Woolf, Dixon, Cornish–Bowden, Cheng–Prusoff $K_i$), thermal CD/$T_m$ derivative melting, Arrhenius activation energy ($E_a$), and DLS Debye molecular weight, each with isolated per-tab graph styling.
- **Model organisms** (`R/animal.R`; page built by the same generic code as Advanced analyses): opens on one card per organism (Mouse & rat, Zebrafish, Drosophila, ARRIVE 2.0); each has its own workspace with its assays listed in the sidebar and a switcher to change organism. One value per experimental unit (animal, or cage, litter, dish or clutch when the treatment was given to the whole group). Mouse and rat: body weight over time (% change, mixed model or average change per animal, humane end-point list), tumour growth (L × W² / 2, TGI, growth rate and doubling time from a mixed model on log volume, time to end-point volume), glucose and insulin tolerance tests (total or incremental AUC), rotarod, Morris water maze (acquisition mixed model, probe vs chance), elevated plus maze and open field. Zebrafish: embryo toxicity LC50/EC50 (binomial or quasi-binomial GLM on log concentration, OECD TG 236 control check), survival / hatching / malformation rates per replicate, larval light-dark locomotion, heart rate or other per-larva measures. The *Drosophila* assays are listed here too and open their own workspace. Plus an ARRIVE 2.0 Essential 10 checklist. Checked against `t.test`, `oneway.test`, `lmerTest`/`lme4`, `survival` and `MASS::dose.p` in `tests/testthat/test-animal.R`.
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
R/record.R           analysis record: reproducible R script, rule trail, versions, SAMPL methods,
                     results details, combined session methods
R/stratify.R         make groups from a variable (median, quantiles, cut-offs, fold change)
R/integrity.R        before/after checks for data transformations; "needs a decision" topics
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
R/adv_core.R         advanced analyses: registry, roles, shared helpers
R/adv_prediction.R   prediction models, validation, Firth, decision curves, NRI/IDI, Riley sample size
R/adv_survival.R     time-dependent Cox, landmark, competing risks, AUC(t), extended Cox, joint models
R/adv_other.R        mixed models over time, ANCOVA, GEE, GLMM, multiple imputation, IPTW, TOST, meta-analysis, mediation
R/adv_omics.R        PLS-DA, OPLS-DA, limma, RNA-seq counts, random forests
R/app_advanced.R     Advanced analyses and Model organisms pages (generic UI driven by the registry)
R/animal.R           Model organisms: mouse/rat and zebrafish analyses, ARRIVE 2.0 checklist
R/ss_guide.R         guided sample size planner (engine)
R/app_ss_guide.R     guided sample size planner (UI + server)
R/learn_graphs.R     Learn: a card per graph and ten graph ideas with simulations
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
