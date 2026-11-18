# Plotwise — design notes

Working name: **Plotwise**, a free, open-source, guided statistics and graphing tool for
students and researchers in health care and biology. The model is GraphPad Prism: you pick
the shape of your data first, then the software leads you through analysis and graphing.
Everything runs locally, nothing uses AI, and R does the computing.

## Principles

1. **Data shape first.** The user picks a table type (Column, XY, Contingency,
   Multivariable). That choice narrows the tests and graphs that make sense, which is
   most of what makes Prism easy to use.
2. **Recommend, explain, allow override.** A rule-based advisor (`R/advisor.R`) checks
   the data (group count, pairing, normality, equal variances, expected counts) and
   recommends one test, giving the reasons in plain language. Advanced users can pick
   any test.
3. **Every result says what it means.** Each analysis returns a plain-language sentence,
   a "how to report it" sentence, the assumption checks shown as traffic lights, and
   the next steps.
4. **Next-step popups.** After each milestone (data entered, analysis run, graph made)
   a modal offers the obvious next actions as buttons. They can be switched off.
5. **Fine-tuning without code.** A graph is a *spec* (a plain R list that can be saved
   as JSON). The UI edits the spec and R/ggplot2 draws it. Specs are reproducible and
   can be saved with a project.
6. **No AI, deterministic.** Guidance comes from explicit rules in code that anyone can
   review.

## Architecture

```
┌──────────────────────────── UI layer (Shiny + bslib) ────────────────────────────┐
│  Start wizard │ Data grid │ Analyze │ Graph editor │ Sample size │ popups         │
└───────────────────────────────┬───────────────────────────────────────────────────┘
                                │ calls plain R functions only
┌───────────────────────────────▼──── Engine layer (pure R, unit-tested) ───────────┐
│ tables.R    table types, validation, wide→long, sample datasets                     │
│ advisor.R   rule engine → recommended test + reasons + assumption checks            │
│ analyses.R  run_analysis(): tests, effect sizes, post-hoc, interpretation text      │
│ power.R     sample size / power for t, ANOVA, proportions, correlation              │
│ plots.R     build_plot(table, spec, result) → ggplot; default specs; export          │
│ guidance.R  next-step suggestions, glossary                                          │
└─────────────────────────────────────────────────────────────────────────────────────┘
```

The engine does not depend on Shiny, so a different front end (for example React in
Electron or Tauri, talking to R over a local HTTP API) could replace the UI later
without changing the statistics.

## Scope

| Area | v0.1 (this scaffold) | Later |
|---|---|---|
| Tables | Column, XY, Grouped, Contingency, Survival, Multivariable, Nested (Group / Unit / Value; v0.2) | |
| Descriptives | n, mean, SD, SEM, 95% CI, median, IQR, min/max | Frequency distributions |
| Normality | Shapiro–Wilk, Q-Q plot | D'Agostino, KS |
| 2 groups | Welch / Student t, paired t, Mann–Whitney, Wilcoxon, bootstrap CI + permutation test | Trimmed means |
| 3+ groups | One-way ANOVA + Tukey, Welch ANOVA + Games–Howell, Kruskal–Wallis + Dunn, RM ANOVA, Friedman, two-way ANOVA; nested data: tests on unit means, or a linear mixed model (nlme, random intercept per unit) | Two-way repeated measures |
| Relationships | Pearson, Spearman, simple linear regression, dose-response (4PL, EC50/IC50); multiple linear and logistic regression on Dataset tables (v0.2) | Other nonlinear models, Poisson and ordinal regression |
| Survival | Kaplan-Meier, log-rank, Gehan-Breslow-Wilcoxon, Cox HR, reverse KM follow-up | Multivariable Cox, log-rank for trend |
| Diagnostics | ROC, AUC (DeLong), Youden cut-off | Comparing two ROC curves |
| Categorical | Chi-square, Fisher, OR/RR (2×2) | McNemar, trend tests |
| Multivariate | PCA (scores, loadings, scree, biplot); volcano analysis (per-variable Welch or Mann-Whitney, Benjamini-Hochberg FDR); clustered heatmap and correlation heatmap | |
| Planning | Arifin's sample size calculator (21 designs: means, proportions, correlation, diagnostic accuracy, regression EPV, reliability, animal resource equation) + ANOVA and log-rank survival; power for a given n | Non-inferiority, cluster designs |
| Graphs | Dot, bar+points, box, violin, scatter+fit, stacked/grouped bar, PCA plots; significance brackets; full styling; PNG/TIFF/PDF/SVG export | Multi-panel layouts, templates library |
| Project | Session only | Save/open `.plotwise` (zip of data + specs + results as JSON) |

## Desktop packaging (later)

Options, in order of preference:

1. **Electron shell + bundled portable R.** Electron starts `Rscript -e plotwise::run_app(port=…)`
   and shows it in a window. jamovi uses this kind of setup. Installers come from
   electron-builder (.dmg, .exe/NSIS, AppImage/.deb). R is bundled per OS (R.framework on
   macOS, R-Portable on Windows, a relocatable R build on Linux) with the CRAN packages
   pre-installed.
2. **Tauri shell** instead of Electron: smaller installers, needs a Rust toolchain.
3. Interim option: publish as an R package (`remotes::install_github(...)`) with a one-line
   launcher.

The UI only talks to the engine through function calls, so packaging does not change any
app code.

## Unit-aware analysis (v0.2, in progress)

Every table has a `design` (`R/nested.R`): what one value is (an independent experimental unit, or one of
several sub-samples from a unit), and what a unit and a sub-sample are called. Sub-sampled data use the
Nested table (Group, Unit, Value). By default each analysis runs on one value per unit (the unit mean),
so n counts units. A unit measured in more than one group makes the design paired/repeated measures,
and unpaired tests are routed to their paired versions. Fewer than 3 units in a group gives descriptive
output only. A linear mixed model with a random intercept per unit (nlme) is optional. A test on the raw
sub-samples needs a written reason, which is stored with the result.

Every advice for Column, Grouped, XY and Nested tables starts with an independence traffic light
(ok when the unit is declared, warning when it is not stated, stronger wording when there are 20+ values
per group). Results on nested data report n as units with sub-samples ("n = 4 lots, 36 readings") and
list each unit's mean. An override is written at the start of the report sentence. The decision map asks
how many values were recorded per unit before choosing a test.

Nested data are drawn as a SuperPlot by default (Lord et al. 2020): every sub-sample as a small point
coloured by its unit, unit means as large points, the summary and error bar from the unit means, and
brackets from the unit-level test; units measured in every group are joined by lines. Clicking a point
selects its row in the data panel. Column, Nested, Grouped and XY graphs can break the Y axis (two stacked
panels via patchwork, with a suggested gap and a note on the distortion; Cleveland 1985).

The interface asks for the design on the Data page (what one value is; what a unit and a measurement are
called). If it was never answered, the first Run asks before analysing. Declaring sub-samples on a Column
table converts it to a Nested table. For Nested tables the Analyze page offers the analysis level: unit
means (default), mixed model, or every sub-sample as independent, which opens a dialog that requires a
written reason; the reason is stored and printed with the result. Undo/redo covers design changes.

Every result can be exported as an analysis record (`R/record.R`): an R script with the analysed data
embedded that reproduces the result with the same R calls (for the bootstrap and 4PL fits, Plotwise's own
functions are included in the script), the data as CSV, the rule trail (table type, design, advisor rules,
user's choice, routing, override, every check, alpha), software versions, and a methods paragraph covering
the SAMPL items (Lang & Altman 2015). `tests/testthat/test-record.R` runs each script with Rscript and
requires the same p value (bit for bit) and effect size for every test type, nested data and overrides.

Multivariable tables also offer a volcano analysis (every variable compared between two chosen groups,
Welch or Mann-Whitney on log2 or original values, Benjamini-Hochberg FDR by default; `R/omics.R`), a
clustered heatmap (z-scores per variable, Euclidean or correlation distance, dendrograms, group bar) and a
correlation heatmap. The volcano analysis has an analysis-record template like every other test.

Data assistant (v0.2, session 8): `R/dataset.R` detects column types and problem cells, takes roles
(outcome, predictors, ID, time + event), checks the experimental unit from the ID column, recommends an
analysis and builds the matching table; it also reshapes long <-> wide. `R/regression.R` adds the
Dataset table type with multiple linear regression (lm) and logistic regression (glm, profile CIs, LR
test, AUC), checks (events/observations per parameter, GVIF, Cook's distance, residuals, separation),
forest, diagnostic and predicted-probability graphs, and analysis-record templates.

The interface (`R/app_assistant.R`) is a three-step card on the Data page: (1) columns, types and
problem fixes, plus a long <-> wide reshape dialog with a preview; (2) roles and reference levels;
(3) the recommendation with its reasons, "Build this analysis" and alternatives. It opens from the
Dataset start card, from a decision-map leaf, or from a notification after a multi-column import.
Every fix, type change and reshape is logged and appears as "Data preparation" rows in the rule trail
of the analysis record. Two factors with an ID repeated across one factor (e.g. mouse x day) are
flagged as repeated measures (no two-way model for that yet); the offered alternative compares the
between-unit factor on one value per unit. The decision map has a "several predictors" branch
(multiple linear / logistic regression).

Later (not yet planned in detail): link a saved study plan (planned test and sample size) to the
analysis and flag deviations.
