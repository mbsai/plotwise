# Prior art: IDEA (Miller, Goodin & Frieboes 2026) compared with Plotwise

Miller HA, Goodin DA, Frieboes HB. An automated software methodology for biomedical statistics,
data pre-processing, and machine learning. *Computer Methods and Programs in Biomedicine*.
2026;273:109096 (online 30 Sep 2025). doi:10.1016/j.cmpb.2025.109096. Details verified via
Crossref on 19 Nov 2026; content read from the owner's copy of the article.

## What IDEA is
"Intelligent Data Evaluation and Analytics": an R/Shiny GUI, run locally from RStudio, wrapping
caret, mice, missForest, dbnorm, gtsummary, MatchIt, cobalt, survival, survminer, mdatools and
others. Three modules: (1) preprocessing (normality/heteroscedasticity/variance/correlation
checks, clinical data clean-up, 10 scaling/normalisation methods incl. MSTUS, 12 imputation
methods, batch correction, stratified train/test split); (2) statistics (t test, Wilcoxon
rank-sum, chi-square, Fisher, odds and risk ratios, box and volcano plots, PSM with balance by SMD
and variance ratio, Kaplan-Meier + log-rank, univariable and multivariable Cox, risk scores);
(3) machine learning (any caret algorithm, tuning, feature selection incl. SHAP and PLS-DA VIP,
stacked ensembles, ROC/PR/calibration/decision curves with DeLong or bootstrap CIs). Results are
written to a folder. Demonstrated on three use cases (glioblastoma survival, glioblastoma
biomarker discovery, colorectal cancer diagnosis). ANOVA is listed as future work.

No code-availability statement was found in the article text; check whether IDEA is publicly
available before describing it as open source.

## Where it overlaps with Plotwise

| Area | IDEA | Plotwise |
|---|---|---|
| Audience and motivation | Non-data-scientists in biomedical science; no coding | Same (bench scientists, students, clinicians) |
| Technology | R + Shiny, local | R + Shiny, local, plus desktop installers |
| "Deterministic, not an LLM" argument | Yes (section 4.3) | Yes ("no AI") |
| Data checks and clean-up | Normality, heteroscedasticity, mixed types, factor levels | Data assistant, cleaning, distribution check |
| Normalisation and batch correction | MSTUS, scaling; dbnorm (ComBat, ber) | PQN/median/sum; ComBat, linear model, reference bridging (base R, matched to `sva`/`limma`) |
| Propensity score matching | MatchIt; SMD and variance-ratio balance | Own implementation matched to MatchIt; SMD, variance ratio, Love plot |
| Survival | KM + log-rank; uni/multivariable Cox | KM + log-rank/Gehan; Cox HR; reverse KM |
| Two-group tests, contingency, volcano, PCA, heatmap, ROC with DeLong CI | Yes | Yes |

So these **cannot be presented as Plotwise's novelty**: a no-code, local R/Shiny tool for
biomedical data; the anti-LLM/determinism argument; PSM and batch-correction modules as such.

## Where Plotwise differs (the claims that survive)

| Plotwise | IDEA (from the article) |
|---|---|
| **Rule-based advisor** that recommends an analysis bundle from table type, goal, design and assumption checks, and explains why | User chooses methods from menus; no recommendation or assumption-based routing described |
| **Analysis bundles** with explanations (ANOVA + Tukey, KW + Dunn, two-way + Sidak, KM + log-rank + Cox HR, bootstrap CI + permutation test …) | No ANOVA or post-hoc tests ("future work") |
| **Experimental unit required**; unit-level default; mixed model; recorded override; SuperPlot | Not addressed (pairing column for paired volcano only) |
| Everyday bench analyses: ANOVA family, repeated measures, two-way ANOVA, correlation/regression, dose-response, one-sample tests | Not in the listed functions |
| **Publication graph editor** (37 graph types, about 90 controls, analysis-linked brackets, export at chosen size and dpi, greyscale patterns) | Graphs saved as images; no interactive editing described |
| **Re-runnable R script, rule trail, versions, methods paragraph** for every analysis | Results and a console log saved to a folder; no script export described |
| **Validation against reference packages** in an automated test suite and CI | Unit testing by students acknowledged; no numerical validation reported |
| Plain-language results and report sentences; Learn page; examples | Not described |
| Desktop installers that set up R | Requires installing dependencies and opening RStudio |
| qPCR (MIQE 2.0) and sample-size modules | None |
| Multiple-testing correction by default in volcano analysis (BH) | Their use case reports uncorrected p values by design |

## Where IDEA does more (be honest in the comparison table)
- Machine learning (caret, stacking, SHAP, feature selection), model calibration and decision
  curves, PR curves.
- Imputation (12 methods incl. MICE and missForest); Plotwise uses complete cases.
- Multivariable Cox regression and risk scores; Plotwise has only the Cox HR alongside KM
  (multivariable Cox is on Plotwise's "later" list).
- Many scaling/normalisation options for omics; train/test splitting.

## What to do in the paper and the plan
1. **Cite IDEA** in the introduction and the related-software section; add a row to the
   comparison table. Reviewers in biomedical computing may know it.
2. Remove any wording that implies no integrated no-code R tool for biomedical data exists
   (the first draft's introduction is close to this; it should rest on *guidance, units,
   graphs and records*, not on "no-code" alone).
3. Position Plotwise as complementary: IDEA targets omics/clinical predictive modelling;
   Plotwise targets everyday experimental statistics and publication figures with
   design-aware guidance.
4. Venue note: IDEA was published in *Computer Methods and Programs in Biomedicine* (Elsevier).
   That journal accepts no-code biomedical analysis software and could be a fallback for
   Plotwise (check its quartile, APC and software requirements).
5. Optional roadmap items it suggests: multivariable Cox; a missing-data step (at least
   reporting and guidance); decision curves/calibration for diagnostic models. None are needed
   for the JSS paper.
