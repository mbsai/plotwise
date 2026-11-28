# Study workflows: missing analyses and feature design

Status (27 Nov 2026): the missing analyses in section 3 (priorities 1-3) are built as single analyses in the Advanced analyses module (`R/adv_*.R`); the workflow feature (section 4) is not built yet.
All references in section 6 were checked on Crossref or PubMed on 27 Nov 2026.
Package versions and licences were checked on CRAN and Bioconductor on the same day.

Contents:
1. Why workflows
2. What Plotwise has now (relevant to multi-step studies)
3. Missing analyses: gap analysis and priorities
4. Workflow feature design
5. Plan, effort, open decisions
6. References

---

## 1. Why workflows

Real studies run several analyses on one dataset, and later steps depend on earlier ones. The
owner's example (hospital admission data with follow-up visits):

1. univariable Cox models on admission values;
2. a time-dependent Cox model on follow-up measurements;
3. a multivariable model built from candidates found in 1 and 2;
4. validation of that model.

Plotwise today treats each analysis on its own. A workflow would record how the steps connect.
That makes the whole chain reproducible (one script) and lets Plotwise check the chain itself,
not just each test.

**The chain also needs checking.** Two common practices in this example give misleading results:

- **Choosing multivariable predictors because they were significant one at a time.** This keeps
  chance findings, misses predictors that matter only after adjustment, and makes the final
  p values and confidence intervals too optimistic (Sun et al. 1996; Heinze et al. 2018).
- **Validating on the same data without repeating the selection.** Internal validation must
  repeat the whole model-building procedure, including variable selection, inside each bootstrap
  sample. Otherwise it underestimates optimism (Harrell et al. 1996; Steyerberg et al. 2001).

The workflow should make the sound version the easy one: pre-specified or penalised selection,
and bootstrap validation of the whole procedure. Data-driven choices should be labelled as
exploratory, as the advisor already does for single analyses.

---

## 2. What Plotwise has now (relevant to multi-step studies)

| Area | Available | Missing |
|---|---|---|
| Regression | Multiple linear, logistic (with ROC/AUC), ordinal, Poisson, negative-binomial, multivariable Cox. Checks: VIF, Cook's distance, separation, Schoenfeld PH test, overdispersion, events per variable. Forest plots | No interactions, no non-linear terms (splines), no variable selection, no penalised models, no Firth correction for separation |
| Survival | Kaplan-Meier, log-rank / Peto-Peto, RMST, reverse KM, Cox HR | No time-dependent covariates, landmark analysis, competing risks, time-dependent ROC |
| Model performance | Apparent C-index (Cox) and AUC (logistic) | No optimism correction, calibration, Brier score, decision curves |
| Repeated / nested | Paired tests, RM-ANOVA, two-way RM/mixed ANOVA, random-intercept mixed model (`nlme`), unit-level analysis | No GEE; no mixed models for binary or count outcomes; no random slopes |
| Missing data | Complete cases, with the number left out reported (and the 10% warning) | No multiple imputation |
| Omics / multivariate | PCA, volcano (t / Welch / limma-style), clustered heatmaps, batch correction (ComBat, limma, bridging) | No PLS-DA, sPLS-DA or OPLS-DA; no cross-validation or permutation testing of classifiers |
| Observational | Propensity score matching (nearest, optimal) | No weighting (IPTW) |
| Reporting | Methods, Results, combined session methods, rule trail, R script per analysis | No reporting checklist for prediction models (TRIPOD+AI) |

---

## 3. Missing analyses: gap analysis and priorities

Priority levels:
- **P1:** needed for the prognostic-model workflow (the owner's example) or used widely in
  biomedical papers;
- **P2:** widely used, but in narrower settings;
- **P3:** specialised; may be better left to dedicated software.

"New dependency" means a package not yet in `DESCRIPTION`. Each new analysis follows the existing
rule: checked in the tests against an established R implementation.

### 3.1 Prediction and prognostic models (clinical)

| Analysis | Why it is used | How (R) | New dependency | Guard rails Plotwise should add | Priority |
|---|---|---|---|---|---|
| **Internal validation with optimism correction** (bootstrap) | The standard way to report how well a model will perform on new patients from the same population. Apparent C/AUC is too optimistic | Own loop: refit the *whole procedure* in B bootstrap samples, test on the original data, subtract the mean optimism (Harrell et al. 1996; Steyerberg et al. 2001). Check against `rms::validate` | none (`boot` already imported); `rms` in Suggests for tests | Repeat selection inside each bootstrap sample. Report the optimism-corrected C, calibration slope and Brier score | **P1** |
| **Calibration** (calibration-in-the-large, slope, smoothed curve) | Discrimination alone hides poorly calibrated risks (Van Calster et al. 2019) | Logistic: slope and intercept from logit(p); loess curve. Cox: observed vs predicted risk at time t | none | Always shown next to C/AUC | **P1** |
| **Brier score** (scaled), **C-index** with CI | Overall accuracy; C-index already partly there | Own code; check against `riskRegression::Score` | `riskRegression` (Suggests, tests only) | | **P1** |
| **Decision curve analysis** | Shows whether using the model would help decisions across risk thresholds (Vickers & Elkin 2006) | Own code (net benefit formula); check against `dcurves` | `dcurves` (Suggests, tests only) | Threshold range chosen by the user and stated | P2 |
| **Variable selection: backward / forward / both, by AIC or BIC** | Very common in published papers | `MASS::stepAIC` (MASS already imported) | none | Labelled exploratory. The final p values are shown with a warning that they ignore the selection. Bootstrap inclusion frequencies show how stable the selection is (Heinze et al. 2018). Events per parameter are checked before selection | **P1** |
| **Univariable screening** (the owner's step 1) | Common, but not recommended for selection | Already possible one model at a time; the workflow makes it one step | none | Allowed as a descriptive table ("unadjusted associations"). If used to choose predictors, it is flagged with Sun et al. 1996 and Heinze et al. 2018, and validation repeats it | **P1** |
| **Penalised regression: lasso, ridge, elastic net** (linear, logistic, Cox) | Selection and shrinkage when there are many candidate predictors (Tibshirani 1996) | `glmnet` (Friedman et al. 2010) with cross-validated λ (λmin and λ1se) | `glmnet` 5.2, GPL-2 | No p values for lasso coefficients (they are not valid after selection). Standardisation stated. Seed recorded. Validation repeats the CV inside each bootstrap sample | **P1** |
| **Non-linear terms: restricted cubic / natural splines** | Avoids assuming straight-line effects or cutting a continuous predictor into groups (Royston et al. 2006) | `splines::ns()` (base R) in every regression; effect plots | none | The advisor warns when a continuous predictor is dichotomised | **P1** |
| **Interaction terms** | Effect modification (e.g. treatment × sex) | Formula terms in the existing regressions; `emmeans` for simple effects | none | Number of interactions counted against events per parameter | **P1** |
| **Firth (bias-reduced) logistic regression** | The fix for separation, which Plotwise already detects (Firth 1993; Heinze & Schemper 2002, already cited) | `logistf` or `brglm2` | `brglm2` 1.1.1 (GPL-3) or `logistf` | Offered automatically when separation is found | P2 |
| **Nomogram / points score** | Common way to present a final model | Own ggplot; check against `rms::nomogram` | none | Only for a validated model | P2 |
| **NRI / IDI** (added value of a new marker) | Still often requested by reviewers | Own code; check against `nricens` | `nricens` (tests only) | Shown with a caution and alongside ΔC and decision curves (Pencina et al. 2008) | P3 |
| **Sample size for prediction models** | Riley et al. (2020) criteria, now expected by journals | Add to the Power module; check against `pmsampsize` | `pmsampsize` (tests only) | | P2 |

### 3.2 Survival extensions

| Analysis | Why | How (R) | New dependency | Guard rails | Priority |
|---|---|---|---|---|---|
| **Time-dependent covariates (counting-process Cox)** | Values measured at follow-up visits (Fisher & Lin 1999) | `survival::tmerge()` to build (start, stop] data from a baseline table plus a visits table; `coxph(Surv(start, stop, event) ~ ...)` | none (`survival`) | A value measured after the event is never used. Last observation carried forward between visits is stated. The model cannot be used for prediction from baseline (explained) | **P1** |
| **Time-varying effects** (non-proportional hazards) | When the Schoenfeld test fails | `coxph(..., tt = )` or step functions of time | none | Offered when the PH check fails, instead of ignoring it | P2 |
| **Landmark analysis** | Avoids immortal-time bias for exposures that start after baseline (Dafni 2011) | Subset at the landmark time, reset the clock; KM/Cox | none | Landmark time chosen before looking at results; patients with an event before the landmark are excluded and counted | **P1** |
| **Time-dependent ROC / AUC(t)** | Discrimination of a marker or model at chosen times (Heagerty et al. 2000; Blanche et al. 2013) | `timeROC` (IPCW, cumulative/dynamic) | `timeROC` 0.4.1, GPL (>= 2) | Times chosen in advance; CI shown | **P1** |
| **Competing risks: cumulative incidence (Aalen-Johansen), Gray's test, Fine-Gray model** | When another event prevents the event of interest (e.g. death before relapse). 1 − KM then overestimates risk (Putter et al. 2007; Austin et al. 2016) | `survival::survfit` (multi-state) and `survival::finegray` + `coxph`; Gray's test from `cmprsk` | none for CIF and Fine-Gray; `cmprsk` (GPL >= 2) for Gray's test | The advisor asks whether another event can prevent the outcome; if yes, KM is replaced by cumulative incidence | **P1** |
| **Stratified Cox; cluster-robust SE; frailty** | Centres, litters, recurrent events | `coxph(strata(), cluster())`, `frailty()` | none | Ties into the experimental-unit declaration | P2 |
| **Joint models** (longitudinal marker + survival) | Most rigorous for repeated biomarkers | `JMbayes2` | heavy | Out of scope; mention in Learn | P3 |

### 3.3 Repeated measures and longitudinal outcomes

| Analysis | Why | How | New dependency | Priority |
|---|---|---|---|---|
| **Linear mixed model with time** (random slopes, time × group) | Follow-up trajectories | `nlme::lme` (already used) | none | **P1** |
| **ANCOVA on follow-up, adjusting for baseline** | Recommended over change scores for randomised comparisons | Multiple linear regression template | none | **P1** |
| **GEE** (binary/count repeated outcomes; Liang & Zeger 1986) | Population-averaged effects with clustered data | `geepack` (GPL >= 3) | `geepack` | P2 |
| **Generalised linear mixed models** (binary/count) | Subject-specific effects | `lme4::glmer` (already in Suggests) | move `lme4` to Imports | P2 |

### 3.4 Missing data

| Analysis | Why | How | New dependency | Priority |
|---|---|---|---|---|
| **Multiple imputation** with Rubin's rules | Complete-case analysis is biased unless data are missing completely at random; journals increasingly ask for MI (Sterne et al. 2009, already cited) | `mice` (van Buuren & Groothuis-Oudshoorn 2011); pool every regression with `mice::pool` | `mice` 3.19.0, GPL (>= 2) | P2 (P1 if journals in the owner's field require it) |

Guard rails: the imputation model must include the outcome; the number of imputations is at least
the percentage of incomplete cases (a rule of thumb that must be verified and cited before use);
a diagnostic plot is shown; complete-case results are reported as a sensitivity analysis. In a
workflow, imputation is a step that sits before selection and validation, and they run within each
imputed dataset.

### 3.5 Omics and multivariate classification (metabolomics, proteomics)

| Analysis | Why | How | New dependency | Guard rails | Priority |
|---|---|---|---|---|---|
| **PLS-DA and sparse PLS-DA** | Standard in metabolomics papers | `mixOmics` (Rohart et al. 2017; Bioconductor 6.34.0, GPL >= 2) or `pls` (CRAN, GPL-2) | yes (Bioconductor) | Cross-validated error and Q², plus a permutation test, are always reported. Training accuracy is never shown alone: PLS-DA separates groups even in random data (Westerhuis et al. 2008) | P2 |
| **OPLS-DA** with VIP scores, S-plot, R²Y/Q² | Very common in metabolomics (Trygg & Wold 2002) | `ropls` (Thévenot et al. 2015; Bioconductor 1.42.0, CeCILL licence) | yes (Bioconductor) | Same as PLS-DA; VIP > 1 is labelled a convention, not a test | P2 |
| **Moderated t (limma) as a registered analysis** | Better than plain t tests with few replicates | `limma` (already in Suggests, used in the batch module) | none | FDR (Benjamini-Hochberg, already cited) | P2 |
| **RNA-seq count models** (DESeq2 / edgeR) | Bulk RNA-seq differential expression | Bioconductor | large | Better left to dedicated pipelines; explained in Learn | P3 |
| **Random forest / machine-learning classifiers** | Increasingly common | `ranger`, `randomForestSRC` | yes | Only with nested cross-validation; probably out of scope for a guided-statistics tool | P3 |

### 3.6 Observational comparisons and other

| Analysis | Why | How | New dependency | Priority |
|---|---|---|---|---|
| **Inverse probability of treatment weighting** (IPTW) with balance and robust SE | Complements the existing matching module | `glm` weights + `sandwich` (already in Suggests) | none | P2 |
| **Equivalence / non-inferiority (TOST)** | Showing "no meaningful difference" | Base R; check against `TOSTER` | `TOSTER` (tests only) | P2 |
| **Meta-analysis** (pooling studies or experiments) | Systematic reviews, multi-lab experiments | `metafor` | yes | P3 |
| **Mediation analysis** | Mechanism questions | `mediation` | yes | P3 |

### 3.7 Licences

Every candidate package is GPL-compatible open source, but three need a closer look:
- **GPL-2 only:** `glmnet` and `pls` are licensed "GPL-2" (version 2 only).
- **CeCILL:** `ropls` (Bioconductor) uses CeCILL, which is GPL-compatible.

Plotwise is GPL (>= 3). Packages are installed from CRAN or Bioconductor on the user's machine,
not bundled. Even so, GPL-2-only packages should be confirmed acceptable before they are added
to `Imports`. Bioconductor packages would also need a change to `desktop/r/setup.R`, which
installs from CRAN only today.

### 3.8 Recommended order

1. **Model-building core (no new dependencies):**
   - splines, interactions, stepwise AIC/BIC with stability, univariable table;
   - bootstrap optimism correction, calibration, Brier score;
   - `tmerge` time-dependent Cox, landmark, competing risks (survival only).
2. **New small dependencies:** `glmnet` (lasso / elastic net), `timeROC` (AUC(t)), Firth
   (`brglm2`), decision curves (own code).
3. **Longitudinal and missing data:** LMM with time, ANCOVA template, GEE/GLMM, `mice`.
4. **Omics classifiers:** PLS-DA / OPLS-DA with cross-validation and permutation; limma as a
   registered analysis.
5. **Other:** IPTW, TOST, then P3 items if requested.

---

## 4. Workflow feature design

### 4.1 Principles

- **Deterministic, like the rest of Plotwise.** A workflow is a list of steps with explicit
  parameters. No AI.
- **Steps are the existing analyses**, plus a few new step types for data derivation,
  selection, validation and reporting. A workflow never computes anything that a single
  analysis would compute differently.
- **Guided, not a blank canvas.** Version 1 has templates and "what can follow this step"
  buttons; the diagram is drawn for you. A free drag-and-drop canvas is a later option.
- **Checks on the chain.** Rules look at how the steps connect (selection then testing on the
  same data, information from the future, too few events for the number of candidates), not
  just at each step.
- **One reproducible output.** The whole workflow exports as one R script, plus combined
  Methods and Results and a reporting checklist.

### 4.2 Concepts and step types

A **workflow** is a directed acyclic graph of **steps**. Each step has typed inputs and
outputs.

| Step type | Input → output | Examples | Notes |
|---|---|---|---|
| **Source** | file / table → dataset | Admission table, visits table | Integrity profile stored (`profile_dataset`) |
| **Derive** | dataset(s) → dataset | Filter rows; select baseline visit; join tables by ID; reshape; `tmerge` counting-process data; landmark subset; derived variables (BMI, change from baseline, log); multiple imputation (→ *m* datasets) | Every Derive step runs `transform_check()` (from `R/integrity.R`) and stores the result. Decision topics (outliers, averaging replicates...) can't be Derive steps |
| **Analysis** | dataset → result | Any registered analysis (`TESTS`), e.g. univariable Cox for each candidate, KM, Table 1 | Uses `run_analysis()` unchanged |
| **Candidate set** | results / lists → variable list | Pre-specified list (typed by the user, with a reason); union/intersection of lists; p-value screen (flagged); lasso; stepwise AIC/BIC | A selection step is marked as part of the model-building procedure, so validation repeats it |
| **Model** | dataset + variable list → fitted model | Multivariable Cox/logistic/linear, time-dependent Cox, penalised model, with splines/interactions | Uses the regression engine (extended per section 3) |
| **Validate** | model (+ its procedure) → performance | Bootstrap optimism correction; calibration; Brier; time-dependent AUC; decision curve; external validation on a second Source | Re-runs every step marked "procedure", from the first Derive step after the Source to the Model, in each resample |
| **Report** | everything → documents | Combined Methods (`combined_methods`), Results, TRIPOD+AI checklist (Collins et al. 2024), figures to the Figure composer, R script | |

### 4.3 Data model (engine, Shiny-free)

```r
wf <- workflow_new("Prognostic model for MACE")
wf <- wf_add(wf, "admission", step_source(data = adm, id = "patient_id"))
wf <- wf_add(wf, "visits",    step_source(data = vis, id = "patient_id"))
wf <- wf_add(wf, "tv",        step_derive_tmerge(base = "admission", visits = "visits",
                                                 time = "visit_day", event = "mace"))
wf <- wf_add(wf, "uni_adm",   step_analysis("cox_univariable", data = "admission"))
wf <- wf_add(wf, "cands",     step_candidates(method = "prespecified", vars = c(...),
                                              reason = "clinical knowledge"))
wf <- wf_add(wf, "model",     step_model("cox_td", data = "tv", vars = "cands", splines = "age"))
wf <- wf_add(wf, "valid",     step_validate(model = "model", method = "bootstrap", B = 500,
                                            measures = c("c_index", "calibration", "auc_t"), times = 365))
res <- wf_run(wf)            # topological order; caches each step by a hash of inputs + parameters
wf_script(wf)                # one standalone R script
wf_methods(res)              # combined Methods; wf_results(res) for Results
wf_check(wf, res)            # chain-level rule checks (section 4.5)
```

- **Storage:** an S3 class `pw_workflow` holding steps `list(id, type, fun, params, inputs)`. It is
  saved as JSON inside `.plotwise` project archives (`R/project.R`), with the data already stored
  there.
- **Step registry:** `WORKFLOW_STEPS`, built like `TESTS`. Each entry has a label, input/output
  types, a `run()` function, a `code()` function returning R code, a `methods()` function
  returning record parts, and a `procedure` flag.
- **Caching and staleness:** each step stores a hash of its parameters and input hashes. When
  data or settings change, only that step and the steps after it are marked stale and rerun.
  This reuses the "results become stale when data change" idea from the single-analysis page.
- **Reproducibility:** `wf_script()` writes one R script with the data embedded, as
  `record.R` does now, and is checked by re-running it in the tests (the `test-record.R`
  pattern). An optional export to a `targets` pipeline (`_targets.R`) suits users who move on to
  code; `targets` 1.12.1 is MIT-licensed and needed only for that export.

### 4.4 Validation of a whole procedure

This is what makes the feature more than a sequence of buttons. For bootstrap validation:

1. Take a bootstrap sample of **units** (patients or animals, not rows, so repeated visits stay
   together).
2. Re-run every step marked `procedure` between the Source and the Model: Derive (e.g.
   `tmerge`, imputation), Candidate set (e.g. p-value screen, lasso with its own CV, stepwise
   AIC) and Model.
3. Compute performance in the bootstrap sample and in the original data; the difference is the
   optimism.
4. Report apparent, optimism, and corrected values for the C-index, calibration slope, Brier
   score and AUC(t). Also report how often each variable was selected across bootstrap samples.

Steps 1–4 follow Harrell et al. (1996) and Steyerberg et al. (2001). The implementation is
tested against `rms::validate` for models that `rms` supports.

### 4.5 Rules on the chain (examples; each needs a cited source when written)

| Situation detected | Message / action | Source |
|---|---|---|
| Candidate set uses a p-value screen and feeds a Model | Warn; offer pre-specified or lasso; if kept, validation repeats the screen and results are labelled exploratory | Sun et al. 1996; Heinze et al. 2018 |
| Candidates or parameters (including spline terms) exceed events / 10 (or per Riley criteria) | Warn; suggest fewer candidates or penalisation; show the Riley et al. sample-size calculation | Riley et al. 2020; `van_smeden2019` (already cited) |
| A time-dependent value is measured after the event, or a baseline model uses follow-up values | Block; explain look-ahead (immortal time) bias; suggest a landmark or counting-process step | Fisher & Lin 1999; Dafni 2011 |
| Another event type can prevent the outcome | Replace 1 − KM with cumulative incidence; offer Fine-Gray | Putter et al. 2007; Austin et al. 2016 |
| A continuous predictor was cut into groups by a Derive step | Warn; suggest a spline | Royston et al. 2006 |
| Validation does not repeat selection | Not possible by construction (validation always repeats `procedure` steps) | Steyerberg et al. 2001 |
| PLS-DA/OPLS-DA without cross-validation | Not possible by construction; Q² and permutation p always computed | Westerhuis et al. 2008 |
| Several Analysis steps on the same data | Counted in the combined Methods (already built) | |
| Missing data above 10% in model variables | Suggest an imputation step | `sterne2009` (already cited) |

### 4.6 User interface

A new top-level page, **Workflow**, between Analyze and Graph.

- **Start:** choose a template or "empty workflow". Templates:
  1. *Prognostic model, time to event* (the owner's example): admission + visits → univariable
     table → time-dependent Cox → candidates → multivariable model → bootstrap validation,
     calibration, AUC(t) → report;
  2. *Diagnostic/prognostic model, binary outcome* (logistic; lasso option; DCA);
  3. *Randomised or two-group study*: Table 1 → primary analysis (ANCOVA on baseline) →
     sensitivity analyses → secondary outcomes with multiplicity note;
  4. *Longitudinal follow-up*: reshape → mixed model with time × group → per-visit contrasts;
  5. *Omics biomarker discovery*: QC → normalisation/batch → volcano (limma) → PLS-DA/OPLS-DA
     with CV and permutation → ROC of the selected markers (flagged as needing external
     validation).
- **Layout:** the step list and diagram on the left. The diagram is horizontal, drawn with the
  same SVG layout code as the Learn flowchart (`dt_flow_svg`); boxes are coloured by status
  (ready, stale, warning, error). The selected step's settings and results are on the right,
  reusing the existing result cards. "Add next step" offers only the step types that fit the
  selected step's output.
- **Run:** "Run all" or "Run from here"; progress per step; stale steps are greyed.
- **Outputs:** combined Methods and Results, TRIPOD+AI checklist with the items Plotwise can
  fill in automatically marked, one R script, all figures sent to the Figure composer, and an
  Excel workbook with one sheet per step.
- **Later:** a free canvas, using a JavaScript node-editor library or `blockr.dag` (CRAN 0.1.5,
  GPL >= 3).

### 4.7 Testing

- Engine: unit tests for each step type; `wf_run` ordering, caching and staleness; and
  `wf_script` re-run equality (as in `test-record.R`).
- Methods: each new analysis is checked against its reference package, as in the audit:
  - `rms::validate` and `rms::calibrate`;
  - `timeROC`;
  - `survival::finegray` and `cmprsk::crr`;
  - `glmnet`;
  - `dcurves`;
  - `mice::pool`;
  - `ropls` and `mixOmics`.
- A worked example dataset for each template, either from R packages (e.g. `survival::pbc` and
  `pbcseq` for the time-dependent template) or simulated, with its provenance stated.

---

## 5. Plan, effort, open decisions

| Phase | Content | Rough effort (sessions) |
|---|---|---|
| 1 | Missing analyses, tier 1 (section 3.8, item 1), each as a normal single analysis first | 4–6 |
| 2 | Workflow engine (data model, registry, run/cache/stale, script export, chain rules), no UI; tests | 3–4 |
| 3 | Workflow page UI and the prognostic-model template | 3–4 |
| 4 | Tier 2 analyses (lasso, AUC(t), Firth, DCA) as workflow steps; binary-outcome template | 3 |
| 5 | Longitudinal + MI steps; RCT and longitudinal templates | 3–4 |
| 6 | Omics classifiers + omics template | 3 |

Open decisions for the owner:
1. **Scope vs the JSS paper.** Recommended: submit the current single-analysis Plotwise first
   (package conversion, as planned), and present workflows as future work or in a second paper.
   Workflows would add a lot of surface for reviewers to evaluate.
2. **Dependencies.** Is adding `glmnet`, `timeROC`, `mice`, `brglm2`, `geepack` acceptable? And
   Bioconductor (`ropls`/`mixOmics`) for PLS-DA/OPLS-DA? The alternative is the CRAN `pls`
   package plus own OPLS code, which is more work and more to validate.
3. **Licences:** whether the GPL-2-only `glmnet` and `pls` are acceptable (section 3.7).
4. **Which templates first.** Recommended: the time-to-event prognostic model (the owner's
   example) and the omics template, because both groups using Plotwise need them.
5. **Canvas.** Is a guided step list with a generated diagram enough for version 1? (Recommended.)

---

## 6. References (checked on Crossref or PubMed, 27 Nov 2026)

Already in `R/references.R` and reused: `harrell2015`, `heinze_schemper2002`, `van_smeden2019`,
`sterne2009`, `benjamini1995`, `austin2011`.

New (to be added to `REFS` when the matching feature is built):

- Austin PC, Lee DS, Fine JP. Introduction to the analysis of survival data in the presence of competing risks. Circulation. 2016;133(6):601-609. doi:10.1161/CIRCULATIONAHA.115.017719
- Blanche P, Dartigues JF, Jacqmin-Gadda H. Estimating and comparing time-dependent areas under receiver operating characteristic curves for censored event times with competing risks. Stat Med. 2013;32(30):5381-5397. doi:10.1002/sim.5958
- Collins GS, Moons KGM, Dhiman P, Riley RD, Beam AL, Van Calster B, et al. TRIPOD+AI statement: updated guidance for reporting clinical prediction models that use regression or machine learning methods. BMJ. 2024;385:e078378. doi:10.1136/bmj-2023-078378
- Dafni U. Landmark analysis at the 25-year landmark point. Circ Cardiovasc Qual Outcomes. 2011;4(3):363-371. doi:10.1161/CIRCOUTCOMES.110.957951
- Fine JP, Gray RJ. A proportional hazards model for the subdistribution of a competing risk. J Am Stat Assoc. 1999;94(446):496-509. doi:10.1080/01621459.1999.10474144
- Firth D. Bias reduction of maximum likelihood estimates. Biometrika. 1993;80(1):27-38. doi:10.1093/biomet/80.1.27
- Fisher LD, Lin DY. Time-dependent covariates in the Cox proportional-hazards regression model. Annu Rev Public Health. 1999;20:145-157. doi:10.1146/annurev.publhealth.20.1.145
- Friedman J, Hastie T, Tibshirani R. Regularization paths for generalized linear models via coordinate descent. J Stat Softw. 2010;33(1). doi:10.18637/jss.v033.i01
- Harrell FE, Lee KL, Mark DB. Multivariable prognostic models: issues in developing models, evaluating assumptions and adequacy, and measuring and reducing errors. Stat Med. 1996;15(4):361-387. doi:10.1002/(SICI)1097-0258(19960229)15:4<361::AID-SIM168>3.0.CO;2-4
- Heagerty PJ, Lumley T, Pepe MS. Time-dependent ROC curves for censored survival data and a diagnostic marker. Biometrics. 2000;56(2):337-344. doi:10.1111/j.0006-341X.2000.00337.x
- Heinze G, Wallisch C, Dunkler D. Variable selection – a review and recommendations for the practicing statistician. Biom J. 2018;60(3):431-449. doi:10.1002/bimj.201700067
- Liang KY, Zeger SL. Longitudinal data analysis using generalized linear models. Biometrika. 1986;73(1):13-22. doi:10.1093/biomet/73.1.13
- Pencina MJ, D'Agostino RB Sr, D'Agostino RB Jr, Vasan RS. Evaluating the added predictive ability of a new marker: from area under the ROC curve to reclassification and beyond. Stat Med. 2008;27(2):157-172. doi:10.1002/sim.2929
- Putter H, Fiocco M, Geskus RB. Tutorial in biostatistics: competing risks and multi-state models. Stat Med. 2007;26(11):2389-2430. doi:10.1002/sim.2712
- Riley RD, Ensor J, Snell KIE, Harrell FE Jr, Martin GP, Reitsma JB, et al. Calculating the sample size required for developing a clinical prediction model. BMJ. 2020;368:m441. doi:10.1136/bmj.m441
- Rohart F, Gautier B, Singh A, Lê Cao KA. mixOmics: an R package for 'omics feature selection and multiple data integration. PLoS Comput Biol. 2017;13(11):e1005752. doi:10.1371/journal.pcbi.1005752
- Royston P, Altman DG, Sauerbrei W. Dichotomizing continuous predictors in multiple regression: a bad idea. Stat Med. 2006;25(1):127-141. doi:10.1002/sim.2331
- Steyerberg EW, Harrell FE Jr, Borsboom GJ, Eijkemans MJ, Vergouwe Y, Habbema JD. Internal validation of predictive models: efficiency of some procedures for logistic regression analysis. J Clin Epidemiol. 2001;54(8):774-781. doi:10.1016/S0895-4356(01)00341-9
- Sun GW, Shook TL, Kay GL. Inappropriate use of bivariable analysis to screen risk factors for use in multivariable analysis. J Clin Epidemiol. 1996;49(8):907-916. doi:10.1016/0895-4356(96)00025-X
- Thévenot EA, Roux A, Xu Y, Ezan E, Junot C. Analysis of the human adult urinary metabolome variations with age, body mass index, and gender by implementing a comprehensive workflow for univariate and OPLS statistical analyses. J Proteome Res. 2015;14(8):3322-3335. doi:10.1021/acs.jproteome.5b00354
- Tibshirani R. Regression shrinkage and selection via the lasso. J R Stat Soc Series B Stat Methodol. 1996;58(1):267-288. doi:10.1111/j.2517-6161.1996.tb02080.x
- Trygg J, Wold S. Orthogonal projections to latent structures (O-PLS). J Chemom. 2002;16(3):119-128. doi:10.1002/cem.695
- van Buuren S, Groothuis-Oudshoorn K. mice: multivariate imputation by chained equations in R. J Stat Softw. 2011;45(3). doi:10.18637/jss.v045.i03
- Van Calster B, McLernon DJ, van Smeden M, Wynants L, Steyerberg EW. Calibration: the Achilles heel of predictive analytics. BMC Med. 2019;17(1):230. doi:10.1186/s12916-019-1466-7
- Vickers AJ, Elkin EB. Decision curve analysis: a novel method for evaluating prediction models. Med Decis Making. 2006;26(6):565-574. doi:10.1177/0272989X06295361
- Westerhuis JA, Hoefsloot HCJ, Smit S, Vis DJ, Smilde AK, van Velzen EJJ, et al. Assessment of PLSDA cross validation. Metabolomics. 2008;4(1):81-89. doi:10.1007/s11306-007-0099-6

Not verified and therefore not cited: the "number of imputations ≥ % incomplete cases" rule of
thumb (section 3.4). It must be checked against its source before it is used.
