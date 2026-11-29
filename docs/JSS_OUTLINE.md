# Plotwise in the Journal of Statistical Software: requirements, work plan and outline

Decided 18 Nov 2026. Read with `docs/PUBLICATION_PLAN.md` (full software description, verified
references) and `docs/DRAFT_REVIEW.md` (review of the first draft). Requirements below were read
on jstatsoft.org (authors, style and mission pages) on 18 Nov 2026.

---

## 1. What JSS requires (verified) and what it means for Plotwise

| JSS requirement | Source | What Plotwise needs |
|---|---|---|
| LaTeX with the JSS style files (`jss-article-tex.zip`, or `jss-article-rnw.zip` for Sweave/knitr); PDF submission | Style guide; authors page | Rewrite the draft in `jss.cls`; use the Rnw template so the code in the paper is run when the PDF is built |
| Submit: PDF, **source code**, **replication materials for all results** (preferably one commented standalone script) | Authors page | `replication.R` that rebuilds every figure, table and number |
| "All figures, tables, and other output … must be fully and exactly reproducible on at least one platform"; seeds for simulations; about **one hour** on a regular PC; encourage `code.html` from `knitr::spin` ending with `sessionInfo()` | Authors page | Keep simulations small; fixed seeds; produce `code.html` |
| Package-based software needs **formatted help files and easy installation**, and should be on a standard repository **like CRAN** | Authors page | **Turn the engine into an installable R package** with help pages, ideally on CRAN (see section 2) |
| Objects should use **S3 classes with print, plot, summary methods** | Authors page | Give results, advice, records and graph specs S3 classes and methods |
| GPL-2/GPL-3 or compatible | Authors page | Already GPL-3 |
| Compare with **implementations of similar scope**, with advantages and disadvantages | Authors page | A comparison section and table (Prism, JASP, jamovi, InVivoStat, R Commander, PlotsOfData/SuperPlotsOfData, esquisse, ggplotgui …) |
| **"Extensive simulation studies are discouraged"** | Authors page | One compact simulation figure at most |
| Scope: open-source implementations of statistical procedures or computational infrastructure; **no methodological innovation** | Mission page | Frame as software that implements established methods in a design-aware workflow (the draft already does) |
| Uploads up to 50 MB | Authors page | Desktop installers are not needed in the upload; link to the release |
| No page limit; > 30 pages tends to slow review | Authors page | Aim for 20–30 pages (the JASP paper is 17 pages) |
| Rejected manuscripts **cannot be resubmitted**; revisions within 6 months | Authors page | Submit only when everything below is complete |
| No author fees | Authors page | — |
| Style: sentence-style section headings, title-style title; `\proglang{}`, `\pkg{}`, `\code{}` everywhere (including references); spaces around operators; no comments inside code blocks; "$p$~value"; captions below, sentence style, ending with a period; cite R packages with `citation("pkg")` | Style guide | Apply while converting the draft |

The mission page does not mention graphical interfaces. JASP was published in JSS (Love et al.
2019; 17 pages; source code and CSV data attached), so a GUI is acceptable by precedent. The
safest framing for JSS is a **dual interface**: an R package with a documented, programmable
engine *and* a point-and-click application built on it. Statisticians can read and run the code;
non-statisticians use the app; the exported scripts connect the two.

---

## 2. Engineering work before writing (the main new work)

Plotwise today is a set of R files sourced by `app.R` and the desktop launcher; it is not an
installable package (no `NAMESPACE`, no `man/`; `DESCRIPTION` exists with
`Package: plotwise`, version 0.1.2). JSS reviewers will install and run it.

1. **Package structure.** *(Done 28 Nov 2026: hand-written `NAMESPACE`, `man/`, `R CMD check --as-cran` with no errors or warnings; Imports cut to 19. Roxygen2 comes with step 2's help pages.)* Add `NAMESPACE` (roxygen2), `man/` pages, `inst/CITATION`, and make
   `R CMD check --as-cran` pass on Windows, macOS and Linux (CI). The app files stay in the
   package; `run_app()` (already in `R/run_app.R`) launches the interface. Point the desktop
   launcher at the installed package, or keep sourcing for the desktop build; decide.
2. **A small public API** *(Done 28 Nov 2026, with steps 3-4 and a getting-started vignette: 21 exports, see `R/api.R` and `NAMESPACE`; roxygen2 now generates `man/` and `NAMESPACE`. qPCR, batch and PSM module functions are not exported yet: their input formats need their own help pages.)* (export only these; keep everything else internal). Candidates from
   existing functions (names to confirm, signatures to document):
   - tables: a constructor for users' own data (new: e.g. `pw_table(type, data, paired, design)`),
     `sample_table()`, `example_table()`, `validate_table()`, `declare_design()`;
   - advice and analysis: `advise()`, `run_analysis()`;
   - units: `aggregate_to_units()`, `run_mixed()`;
   - graphs: `default_spec()`, `build_plot()`, `save_plot()`;
   - record: `analysis_record()` (script, trail, versions, methods);
   - data preparation: `profile_dataset()`, `clean_step()`, `cleaning_script()`,
     `reshape_to_long()`, `reshape_to_wide()`;
   - modules: `run_qpcr()`, `run_batch()`, `run_psm()`, and the sample-size function
     (`ss_calc()`; consider a clearer exported name);
   - `run_app()`.
3. **S3 classes and methods:** `pw_table`, `pw_advice`, `pw_result`, `pw_record`, `pw_spec`
   with `print()`, `summary()` and `plot()` (e.g. `plot(result)` draws the default graph;
   `print(advice)` shows the recommended bundle, reasons and checks).
4. **Help pages with runnable examples** for every exported function, using the built-in
   datasets.
5. **Vignette** = the JSS paper (Rnw, `\documentclass[nojss]{jss}` inside the package).
6. **CRAN submission** (recommended before JSS submission). Watch: package size, examples
   running fast, Suggests-only packages guarded (`MatchIt`, `optmatch`, `lme4`, `pbkrtest`,
   `limma`, `sva` are already in Suggests), no writing outside `tempdir()`, the Shiny app not
   started in examples.
7. **Replication script** `replication.R` (and `code.html`) that, from a clean R with the
   package installed: runs the case studies; builds every figure; generates the validation
   table against reference packages; runs the compact simulation with a seed; prints
   `sessionInfo()`. Target < 1 hour.
8. **A clean release** for the paper (e.g. 0.2.0), from one commit, archived on Zenodo; the
   paper cites that version.
9. Real author/maintainer in `DESCRIPTION` (still a placeholder).

---

## 3. Evidence for the JSS paper (re-weighted from the publication plan)

| Evidence | In the JSS paper? | Notes |
|---|---|---|
| Validation against reference implementations (equivalence table) | **Core** | Generated by the replication script: each analysis, reference package/function, criterion, maximum absolute difference |
| Re-runnable records | **Core** | Show a record's script reproducing a result (the tests already do this for all 32 analyses) |
| Case studies on built-in datasets | **Core** | Datasets ship with R, so replication is trivial |
| Comparison with similar software | **Core (required)** | Table + text on advantages and disadvantages |
| Advisor rules | **Core** | Full rule table (appendix) with sources; the analysis-bundle table (`docs/DRAFT_REVIEW.md`, section 1) |
| Simulation of pseudoreplication | **Small** | One figure, few settings, seeded, minutes to run ("extensive simulations are discouraged") |
| Advisor benchmark vs experts | Optional, short | If done, a short subsection; otherwise future work |
| User study with non-statisticians | **Not in JSS** | Separate paper later; mention as ongoing work |

---

## 4. Section-by-section outline (JSS style), mapped to the existing draft

Title (title style), e.g. **"Plotwise: Rule-Based, Experimental-Unit-Aware Statistical Analysis
and Publication Graphics in R for Researchers without Programming Experience"**. Keep
`\pkg{plotwise}` markup in the title.

Abstract (one paragraph): what it is (R package + desktop app), what it does (data-first
guidance with analysis bundles, unit declaration, 37 graph types, re-runnable records), how it is
validated, availability (CRAN, GitHub, installers). Keywords: plain list.

### 1. Introduction
- *Keep from draft:* paragraphs on non-specialist users, pseudoreplication, graphs, reproducibility,
  and "not new estimators". Shorten the biomedical framing; JSS readers are statisticians.
- *Add:* the dual interface; the analysis bundles; a contributions list; a reading guide
  ("Section 2 … Section 9").
- *Narrow scope:* biology, biomedical and health sciences (not "physical sciences").

### 2. Related software (new; required by JSS)
- GraphPad Prism (commercial; data-first; nested t test and nested ANOVA since v8); JASP (Love et
  al. 2019); jamovi; InVivoStat (Clark et al. 2012; Bate et al. 2017); R Commander and other R GUIs
  (check); PlotsOfData / SuperPlotsOfData (Postma & Goedhart 2019; Goedhart 2021); BoxPlotR
  (Spitzer et al. 2014); esquisse and ggplotgui (CRAN); estimation statistics (Ho et al. 2019).
- IDEA (Miller et al. 2026): the closest no-code R/Shiny tool for biomedical data. Overlaps with
  Plotwise on local no-code analysis, PSM, batch correction, survival, volcano and the
  deterministic-not-LLM argument; differs in having machine learning and imputation but no test
  advisor, no unit handling, no ANOVA, no graph editor and no re-runnable script (see
  `docs/PRIOR_ART_IDEA.md`).
- Table: tool × {free/open; programmable API; data-first guidance with reasons; analysis
  bundles; unit declaration before testing; mixed model for nested data; analysis-linked graphs;
  graph editing depth; journal export; re-runnable script}. Only mark what has been checked in
  each tool's documentation (cite the version).
- Honest advantages and disadvantages (e.g. fewer models than JASP/jamovi; no Bayesian methods;
  English only; Prism more polished).

### 3. Design and architecture
- *From draft 2.1:* engine/interface/desktop shell; no AI; local computation.
- *Add:* the data model (`pw_table`: type, data, paired, design, roles); S3 classes; the API
  list; how the GUI calls the same functions (so GUI and code give identical results).
- Figure: architecture diagram.

### 4. Rule-based guidance
- *From draft 2.2–2.3, corrected* (see `docs/DRAFT_REVIEW.md`): table types; the **goal**
  question; assumption checks and thresholds (with sources); Welch by default for two groups;
  variance check for 3+ groups; Shapiro-Wilk pre-test and its debate (Rochon et al. 2012).
- **Analysis bundles** (new subsection): table of data/goal → recommended bundle → alternatives,
  with why bundles are used (whether / which / how big; protection against uncorrected multiple
  t tests; effect sizes always reported).
- Overrides recorded in the trail; the Learn-page decision map is generated from the same rules.
- Code example: `advise()` on a built-in dataset and `print()` of the advice.

### 5. Experimental units
- *From draft 2.4* (accurate; specify which table types ask the design question).
- Code example on `nlme::Oxide`: unit means vs raw sub-samples vs `run_mixed()`; reported n.
- Compact simulation figure (seeded; false-positive rate vs intraclass correlation for raw,
  unit-mean and mixed-model analyses).

### 6. Graphics
- *From draft 2.5, expanded:* the graph specification object; `default_spec()`,
  `build_plot()`, `save_plot()`; annotations taken from the result; good-practice defaults;
  pattern fills; broken axis; preview at export size; the GUI's editing panels.
- Code example: modify a spec (error bars, palette, patterns) and export.
- Figure: gallery (6–9 panels) built by the replication script.

### 7. Reproducible analysis records
- *From draft 2.6:* `analysis_record()`; script, rule trail, versions, SAMPL methods paragraph;
  show the script re-running and matching (p identical; effect to 1e-12).
- Data-preparation steps (cleaning script) in the record.

### 8. Illustrations (case studies, each in code and with one GUI screenshot)
1. `PlantGrowth`: three groups → ANOVA + Tukey bundle → graph → record.
2. `nlme::Oxide`: nested data → unit-level analysis vs mixed model → SuperPlot.
3. `survival::lung`: Kaplan-Meier + log-rank + Cox hazard ratio → KM plot with risk table.
(Optionally `MASS::birthwt` for logistic regression or matching.)

### 9. Validation
- *From draft 3.1, corrected:* test suite (counts from the release used), CI on three systems,
  R-version matrix; the equivalence table from the replication script (include `car`, `survival`,
  `pROC`, `boot`, `nlme`, `lme4`/`pbkrtest`, `MatchIt`, `sva`, `limma`, Wan Nor Arifin's
  calculator, 46 cases).

### 10. Modules (short)
Sample size; qPCR (MIQE 2.0; avoids 2^-ΔΔCq); batch correction (base-R ComBat matching `sva`);
propensity score matching (matching `MatchIt`). One paragraph each; say they export methods
text and reports (not the R-script record) unless that is added first.

### 11. Installation and availability
`install.packages("plotwise")` (once on CRAN) and `plotwise::run_app()`; desktop installers for
users without R; licence; repository; Zenodo DOI; system requirements; privacy (local only).

### 12. Summary and discussion
- *From draft 5:* limitations (rule-based advice; pre-testing; unit means vs hierarchical
  models; random-intercept only; no two-way RM model; no saved projects; English only).
- Ongoing evaluation with non-statisticians (separate study).

Computational details (JSS convention: R version, package versions, platform used for the
results); Acknowledgments; References (BibTeX, `citation()` for every package);
Appendix A: full rule table with sources; Appendix B: list of analyses with reference
implementations.

### What to drop or move from the draft
- Sections 3.3–3.4 and 4.5 (simulation and user study as large studies): shrink the simulation;
  move the user study out.
- "Results" and "Discussion" headings: JSS papers are organised by software features and
  illustrations rather than IMRaD.

---

## 5. Order of work

1. Package conversion, API, S3 classes, help pages, `R CMD check` in CI.
2. Replication script skeleton (case studies + validation table) — it also drives the figures.
3. Comparison research (section 2 of the paper).
4. Convert the draft to the JSS Rnw template, section by section, using this outline.
5. Compact simulation; gallery figure; screenshots.
6. CRAN submission; clean release + Zenodo DOI.
7. Internal review against the JSS style guide; submit (PDF + source + replication materials).

## 6. Decisions still open for the owner
- Export names and whether to rename internal functions for the public API.
- Whether to submit to CRAN before JSS (recommended).
- Whether the desktop app should load the installed package or keep sourcing files.
- Authors, maintainer and email for `DESCRIPTION` and `inst/CITATION`.
- Where the user study will be published.
