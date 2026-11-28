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
│  4-card Start Hub & Quick Jump │ Data + Assistant │ Analyze │ 4 Graph │ 5 Figure │
│  Modules (Power + guided planner, qPCR, Batch, Biochem, Model organisms incl.     │
│  Drosophila, Advanced incl. PSM) │ Learn (lessons, graphs explained)              │
└───────────────────────────────┬───────────────────────────────────────────────────┘
                                │ calls plain R functions only
┌───────────────────────────────▼──── Engine layer (pure R, unit-tested) ───────────┐
│ tables.R, dataset.R, cleaning.R, nested.R   data shapes, cleaning & units        │
│ advisor.R, decision.R, sensitivity.R        rule engine, flowchart & checks      │
│ analyses.R, agreement.R, categorical_ext.R  49 registered analyses               │
│ twoway.R, survival.R, doseresponse.R, roc.R, regression.R, bootstrap.R, omics.R  │
│ power.R, psm.R, qpcr.R, batch.R, biochem.R, drosophila.R  specialised engines    │
│ plots.R, plots_gallery.R, plot_code.R       58 graph types + standalone R export │
│ composer.R, project.R, record.R, references.R  patchwork composer & .plotwise    │
└─────────────────────────────────────────────────────────────────────────────────────┘
```

The engine does not depend on Shiny, so a different front end (for example React in
Electron or Tauri, talking to R over a local HTTP API) could replace the UI later
without changing the statistics.

## Scope

| Area | Implemented (v0.2) | Later |
|---|---|---|
| Tables & Hub | 4-card Start Hub, Visual Plot Gallery, Quick Jump (`⌘K`); Column, XY, Grouped, Contingency, Survival, Multivariable, Nested (`Group / Unit / Value`), Dataset | |
| Descriptives | n, mean, SD, SEM, 95% CI, median, IQR, min/max | Frequency distributions |
| Normality | Shapiro–Wilk, Q-Q plot | D'Agostino, KS |
| 2 groups | Welch / Student t, paired t, Mann–Whitney, Wilcoxon, bootstrap CI + permutation test | Trimmed means |
| 3+ groups | Welch ANOVA + Games–Howell (default), one-way ANOVA + Tukey, Dunnett vs control, Kruskal–Wallis + Dunn, RM ANOVA + Holm (unconditional Greenhouse–Geisser), Friedman + Holm, two-way ANOVA (+ optional log transform) & two-way RM/mixed ANOVA (GG / REML); nested data: unit means or linear mixed model | |
| Agreement & reliability | Bland–Altman limits of agreement, ICC (1,1–A,k), Cohen's kappa (unweighted, linear, quadratic), Cronbach's alpha (Feldt CI + item-drop) | |
| Relationships | Pearson, Spearman, Kendall's tau-b, simple linear regression (residual normality & spread checks), dose-response (4PL, EC50/IC50); multiple linear, logistic, ordinal proportional-odds, Poisson & negative-binomial regression on Dataset tables | Other nonlinear models |
| Survival | Kaplan-Meier, log-rank, Peto-Peto weighted log-rank, restricted mean survival time (RMST), univariate & multivariable Cox PH regression, reverse KM follow-up | Log-rank for trend |
| Diagnostics | ROC, AUC (DeLong), Youden cut-off, paired DeLong ROC comparison, 2×2 sensitivity/specificity/PPV/NPV/LR+/LR− | |
| Categorical | Chi-square (Cochran's rule), Fisher, OR/RR/RD (2×2), paired McNemar mid-p, exact binomial / chi-square goodness-of-fit, Cochran-Armitage trend | Multinomial regression |
| Multivariate | PCA (scores, loadings, scree, biplot); volcano analysis (per-variable Welch or Mann-Whitney, Benjamini-Hochberg FDR); clustered heatmap and correlation heatmap | |
| Planning | Guided planner (`ss_guide.R`): study system, biological vs technical replicates, cluster design effect, effect source, sensitivity table, justification paragraph and reviewer Q&A; Arifin's sample size calculator (21 designs: means, proportions, correlation, diagnostic accuracy, regression EPV, reliability, animal resource equation) + ANOVA and log-rank survival; power for a given n | Non-inferiority, cluster designs |
| Specialised modules | Propensity score matching (`psm.R`), qPCR MIQE 2.0 (`qpcr.R`), Batch correction (`batch.R`), Enzyme kinetics & protein assays (`biochem.R`), *Drosophila* experimental assays (`drosophila.R`) | Reproducible `record.R` script export for standalone modules |
| Graphs & Composer | 58 unique graph types (69 table slots), Origin-style editing controls (inside-frame legends, box borders, dual-Y, pLDDT thresholds, per-series linetypes, significant-bar highlight, axis flip, paired `ba_mean`, proportional `rm_numeric_x`), Y-axis breaks, PNG/TIFF/PDF/SVG export (150–1200 dpi), standalone `ggplot2` script (`plot_code.R`), multi-panel Figure Composer (`composer.R`) with pinned plots + raster uploads | |
| Project & Reproducibility | `.plotwise` zip project archive (`project.R`), standalone style JSON import/export, SAMPL reproducible R script (`record.R`; Methods and Results text kept apart; combined session methods), `sensitivity.R` comparator & multiplicity log, transformation integrity checks and decision topics (`integrity.R`) | |
| Model organisms | Mouse/rat (body weight, tumour growth, GTT/ITT, rotarod, water maze, EPM/open field), zebrafish (FET LC50, rates per replicate, light-dark locomotion, per-larva measures), *Drosophila* workspace, ARRIVE 2.0 checklist (`animal.R`, same registry and page code as Advanced analyses) | Exported R scripts |
| Advanced analyses | 26 registered methods (`adv_*.R`) behind one generic page (`app_advanced.R`): prediction-model building and bootstrap validation, Firth, DCA, NRI/IDI, Riley sample size; time-dependent Cox, landmark, competing risks, AUC(t), extended Cox, joint models; LMM over time, ANCOVA, GEE, GLMM, multiple imputation; PLS-DA/OPLS-DA, limma, RNA-seq, random forests; IPTW, TOST, meta-analysis, mediation. Each checked against a reference package in `test-advanced.R` | Workflows linking steps (see `WORKFLOW_DESIGN.md`); exported R scripts for these methods |

## Desktop packaging (implemented via Tauri 2)

Initial design considered Electron or Tauri; the shipped desktop shell uses **Tauri 2** (`desktop/src-tauri/`), launching R locally on `127.0.0.1`, provisioning required packages into a private library (`desktop/r/setup.R`), and supporting signed daily in-app update checks (see [DESKTOP.md](DESKTOP.md) and [WINDOWS_SIGNING.md](WINDOWS_SIGNING.md)). Installable R package conversion (`NAMESPACE`, `man/`, `R CMD check --as-cran`) is tracked as the next distribution/publication milestone in [HANDOFF.md](HANDOFF.md) and [JSS_OUTLINE.md](JSS_OUTLINE.md).

## Unit-aware analysis (v0.2, in progress)

Every table has a `design` (`R/nested.R`): what one value is (an independent experimental unit, or one of
several sub-samples from a unit), and what a unit and a sub-sample are called. Sub-sampled data use the
Nested table (Group, Unit, Value). By default each analysis runs on one value per unit (the unit mean),
so n counts units. A unit measured in every group makes the design paired/repeated measures,
and unpaired tests are routed to their paired versions; partially crossed units default to the linear mixed model so no unit is dropped. Fewer than 3 units in a group gives descriptive
output only. A linear mixed model with a random intercept per unit (nlme) is also always offered. A test on the raw
sub-samples needs a written reason, which is stored with the result.

Every advice for Column, Grouped, XY and Nested tables starts with an independence traffic light
(ok when the unit is declared, warning when it is not stated, stronger wording when there are 20+ values
per group). Results on nested data report n as units with sub-samples ("n = 4 lots, 36 readings") and
list each unit's mean. An override is written at the start of the report sentence. The decision map (`R/decision.R`) stays aligned with the advisor rules (`R/advisor.R`) and asks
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
Dataset table type with multiple linear, logistic, ordinal proportional-odds, Poisson/negative-binomial count regression, multivariable Cox regression and paired ROC curve comparisons (`R/regression.R`, `R/roc.R`), checks (events/observations per parameter, GVIF, Cook's distance, residuals, separation, overdispersion, Schoenfeld PH, proportional odds), forest, diagnostic, predicted-probability and dual-ROC graphs, and analysis-record templates.

The interface (`R/app_assistant.R`) is a three-step card on the Data page: (1) columns, types and
problem fixes, plus a long <-> wide reshape dialog with a preview; (2) roles and reference levels;
(3) the recommendation with its reasons, "Build this analysis" and alternatives. It opens from the
Dataset start card, from a decision-map leaf, or from a notification after a multi-column import.
Every fix, type change and reshape is logged and appears as "Data preparation" rows in the rule trail
of the analysis record. Two factors with an ID repeated across one or both factors (e.g. mouse x day)
build directly into a 4-column Grouped table for two-way RM/mixed ANOVA (`twoway_rm`; Greenhouse-Geisser
when complete, REML linear mixed model via `nlme` when incomplete), alongside a nested unit-mean
alternative on the between-subject factor. The decision map and Analyze UI also show explicit
step-by-step combination breakdowns (`combo_parts()`, `combo_why_ui()`) directly in Steps 2–3,
Results and the Learn page.

Added in v0.2 (20–24 Nov 2026): 4-card Start Hub (`start` -> Your data / Find a test / Start from a plot / Pick a layout) + Quick Jump (`⌘K`, `R/quick_jump.R`); `58` unique graph types across `69` table-type slots (`R/plots_gallery.R`); Origin-style Graph Editor controls (inside-frame legends, box borders, dual-Y, threshold line colouring, per-series linetypes, significant-bar highlight, X ↔ Y flip, paired `ba_mean`, proportional numeric `rm_numeric_x`) + standalone `ggplot2` exporter (`R/plot_code.R`); `.plotwise` zip archives & reusable style JSON themes (`R/project.R`); multi-panel **5 Figure** Composer (`R/composer.R`) supporting pinned plots and uploaded raster images; robustness sensitivity checks & multiplicity counter (`R/sensitivity.R`); **Enzyme kinetics & protein assays** (`R/biochem.R`, `R/app_biochem.R`); and ***Drosophila* experimental assays** (`R/drosophila.R`, `R/app_drosophila.R`) with 33 primary citations.

Later (not yet planned in detail): link a saved study plan (planned test and sample size) to the
analysis and flag deviations.
