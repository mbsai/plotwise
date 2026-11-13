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
| Tables | Column, XY, Grouped, Contingency, Survival, Multivariable | Nested |
| Descriptives | n, mean, SD, SEM, 95% CI, median, IQR, min/max | Frequency distributions |
| Normality | Shapiro–Wilk, Q-Q plot | D'Agostino, KS |
| 2 groups | Welch / Student t, paired t, Mann–Whitney, Wilcoxon, bootstrap CI + permutation test | Trimmed means |
| 3+ groups | One-way ANOVA + Tukey, Welch ANOVA + Games–Howell, Kruskal–Wallis + Dunn, RM ANOVA, Friedman, two-way ANOVA | Two-way repeated measures, mixed models |
| Relationships | Pearson, Spearman, simple linear regression, dose-response (4PL, EC50/IC50) | Other nonlinear models, multiple regression, logistic regression |
| Survival | Kaplan-Meier, log-rank, Gehan-Breslow-Wilcoxon, Cox HR, reverse KM follow-up | Multivariable Cox, log-rank for trend |
| Diagnostics | ROC, AUC (DeLong), Youden cut-off | Comparing two ROC curves |
| Categorical | Chi-square, Fisher, OR/RR (2×2) | McNemar, trend tests |
| Multivariate | PCA (scores, loadings, scree, biplot) | Clustering, heatmaps |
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
