# Plotwise: plan for a peer-reviewed software paper

Written 18 November 2026 for Plotwise 0.1.2 (code at commit `986b105` on `main`; installers
from release https://github.com/mbsai/plotwise/releases/tag/v0.1.2). This document stands on its
own (for the chosen journal, JSS, read `docs/JSS_OUTLINE.md` next). It describes the software in full, who it is for, the case for it, the evidence a Q1
journal will want, candidate journals, the manuscript outline and the open decisions. Work
through it in any session or tool.

Conventions:
- **Verified** = checked against the source (PubMed, Crossref, CRAN or the journal's own page)
  on 18 Nov 2026. Every reference in section 12 is verified.
- **Check** = not verified yet; confirm before relying on it.
- Plotwise uses no AI. Keep this true in the paper; it is part of the claim (every
  recommendation can be traced to a written rule and a cited source).

---

## 1. Who it is for, and the paper in one paragraph

### Target users
- Students and researchers in biology, biomedical, health and basic sciences: bench scientists,
  clinicians, MSc/PhD students, technicians.
- **Not statisticians**, and **not programmers**: they do not know R and should never need to.
- People who need publication-ready graphs and a defensible analysis for a thesis or paper, and
  who cannot afford, or do not have, commercial software. Free matters most in teaching and in
  low-resource settings.

Not the target: statisticians who need custom models (they will use R directly; Plotwise's
exported scripts still help them review a colleague's analysis).

### The paper in one paragraph
Plotwise is a free, open-source desktop application (Windows, macOS, Linux) that takes a
non-statistician from a data table to a correct analysis and a publication-quality graph
without writing code. The user first chooses the shape of the data; Plotwise then recommends a
test with plain-language reasons, checks its assumptions, explains the result in words and
writes a sentence for the paper. Graphs are drawn from the analysis (significance brackets
included) and every element can be edited by point-and-click, then exported for journals at up
to 1200 dpi. Behind the interface, R does all the computing; every recommendation comes from an
explicit, cited rule; the experimental unit must be declared so that sub-samples are not
counted as independent n; and every analysis exports an R script that reproduces the result
exactly. No AI is used.

### Three pillars (structure the paper around these)
1. **Guidance for non-statisticians** — data shape first, a rule-based advisor that recommends
   and explains, traffic-light assumption checks, plain-language results, report sentences and
   methods paragraphs, a decision map and glossary, next-step prompts, a data assistant.
2. **Publication graphs edited without code** — 37 graph choices across 8 table types,
   about 90 point-and-click controls, statistics drawn onto the graph automatically,
   journal-ready export, good-practice defaults (every data point shown, colour-blind-safe and
   greyscale/pattern options, SuperPlots for nested data).
3. **Correct and transparent by design** — the experimental unit is a required input; unit-level
   analysis by default; recorded overrides; cited rules; a re-runnable R script, rule trail and
   versions for every result; results validated against reference R packages.

### The claim, stated honestly
Each pillar has prior art (section 4): GraphPad Prism (commercial) pioneered the data-first,
guided analysis-and-graph workflow and has nested analyses since version 8; JASP and jamovi are
free point-and-click statistics; PlotsOfData, SuperPlotsOfData and BoxPlotR are free graphing
web apps; esquisse and ggplotgui are point-and-click front ends to ggplot2; InVivoStat is free
and handles nested animal designs. **The contribution is the combination in one free, open,
offline tool aimed at non-statisticians:** data-first guidance with explained, cited rules +
full graph editing tied to the analysis + the unit requirement + a re-runnable record. Novelty
by combination is a weaker claim on its own, so **the user study (section 6D) is what makes
this a Q1 paper**: it must show that non-statisticians reach correct analyses and compliant
graphs more often, or faster, with Plotwise than with their usual tools.

Finish the prior-art comparison (section 4) before writing.

---

## 2. The need (the introduction's argument)

1. **Most researchers who analyse data are not statisticians.** Even physicians in training
   score poorly on basic biostatistics knowledge (Windish et al. 2007). Statistical errors in
   medical papers are common (Strasak et al. 2007; Makin & Orban de Xivry 2019), and methods
   sections often say too little to judge the analysis (Weissgerber et al. 2018; SAMPL
   guidelines: Lang & Altman 2015).
2. **Choosing the right test is the hard step.** Non-statisticians need to know which test fits
   their design, whether assumptions hold, and how to report it. General statistics packages
   assume the user already knows; programming in R is a further barrier.
3. **Graphs are the main output, and common graphs hide the data.** Bar graphs of means conceal
   distributions, outliers and sample sizes (Weissgerber et al. 2015, 2019); better practice is
   to show every point and the replicate structure (Lord et al. 2020; Postma & Goedhart 2019)
   and follow figure guidance (Rougier et al. 2014). Producing such graphs to a journal's
   specification (resolution, size, fonts, greyscale) without code is hard with free tools.
4. **Pseudoreplication** — counting cells, wells or repeated readings as independent n — makes p
   values too small (Hurlbert 1984; Lazic 2010; Lazic et al. 2018; Eisner 2021).
5. **Reproducibility.** Most surveyed scientists report failing to reproduce others' results
   (Baker 2016); point-and-click tools rarely leave a re-runnable record.
6. **Access.** The best-known guided tool for bench biologists is commercial; students and
   researchers in low-resource settings need a free one that teaches as it guides.

Tasks: find a citation for the cost/licensing barrier and one for how often researchers use
spreadsheets or point-and-click tools rather than code (check; none verified yet). Find a
prevalence figure for pseudoreplication (check the figure in Lazic 2010 before quoting it).

---

## 3. Complete description of the software (Methods / Design and Implementation)

### 3.1 Facts at a glance

| Item | Value |
|---|---|
| Name | Plotwise (README still says "working name") |
| Version | 0.1.2 (18 Nov 2026) |
| Licence | GPL-3.0-or-later (`LICENSE`; `DESCRIPTION`: GPL (>= 3)) |
| Repository | https://github.com/mbsai/plotwise (private until the owner makes it public) |
| Platforms | Windows 10/11 (installer, per-user, no admin rights), macOS 10.15+ (universal .dmg), Linux (.deb, .rpm, AppImage) |
| Technology | R ≥ 4.5 for all computing; Shiny + bslib interface; Rust/Tauri 2 desktop shell |
| Code size | about 950 KB of R source in 33 files under `R/` |
| Tests | 125 `test_that` blocks, 786 expectations, 12 test files, plus an app start-up test |
| CI | GitHub Actions: first-run setup from bare R + all tests on Windows, Linux, macOS; weekly R-version compatibility matrix; installers built on tags |
| AI | None; guidance is explicit rules in `R/advisor.R`, `R/guidance.R`, `R/decision.R` |
| Privacy | Runs locally (R on 127.0.0.1); no data leaves the computer; logs contain no data values or file names |
| Network | Only installing R/CRAN packages (after asking) and a daily update check against GitHub |
| User skills needed | None in R or programming; the app installs R and its packages itself |
| History | First commit 13 Nov 2026; 23 commits |

### 3.2 Architecture
- **Engine (pure R, no Shiny, unit-tested):** tables (`tables.R`), units (`nested.R`), advisor
  (`advisor.R`), analyses (`analyses.R`, `twoway.R`, `survival.R`, `doseresponse.R`, `roc.R`,
  `bootstrap.R`, `regression.R`, `omics.R`), graphs (`plots.R`), sample size (`power.R`),
  record (`record.R`), data preparation (`dataset.R`, `cleaning.R`, `distribution.R`,
  `combine.R`), modules (`qpcr.R`, `batch.R`, `psm.R`), references (`references.R`),
  number formatting (`format.R`), guidance and decision map (`guidance.R`, `decision.R`).
- **Interface:** Shiny + bslib (`app_ui.R`, `app_server.R`, `app_modules.R`, `app_design.R`,
  `app_assistant.R`).
- **Desktop shell (Rust, Tauri 2):** finds R ≥ 4.5 or offers to install it from CRAN; installs
  packages into a private library after asking; runs the app on 127.0.0.1; logs without data;
  problem reports; signed in-app updates.
- **A graph is a specification** (a plain R list) edited by the interface and drawn by ggplot2,
  so graphs are reproducible.

### 3.3 Pillar 1: guidance for non-statisticians

The workflow in the order the user meets it:
1. **Start by data shape** (as in Prism): Column, XY, Grouped (two factors), Contingency,
   Survival, Nested (Group/Unit/Value), Multivariable, Dataset (mixed columns for regression).
   Each card says what the table looks like, gives an example and lists what it is used for. Or
   answer two questions and the app chooses.
2. **Examples:** 16 real, published datasets shipped with R (PlantGrowth, sleep, iris,
   ToothGrowth, Puromycin, MASS::birthwt, survival::lung, nlme::Oxide, …) with field,
   description and source; one simulated metabolite panel labelled as simulated. Users can
   learn on real data before entering their own.
3. **Data entry:** grid with paste from Excel, CSV/Excel import, long-to-wide conversion, live
   validation messages in plain words.
4. **Data assistant** for messy real files: detects column types, flags problem cells with
   suggested fixes (logged), assigns roles and reference levels, detects a repeating ID column
   (sub-samples or repeated measures) and recommends an analysis with reasons.
5. **Data cleaning** without code (janitor-based): empty rows/columns, names, spaces, spelling
   variants, missing-value codes, fill-down, dates, duplicates; exports the cleaning as an R
   script that reproduces the cleaned table exactly.
6. **Distribution check:** normality, skew, counts, proportions, outliers, in plain words.
7. **Design question:** "What is one value?" (an independent unit, or one of several
   measurements of the same unit) — see pillar 3.
8. **Recommendation:** the advisor chooses a goal-appropriate test from the table type, number
   of groups, pairing, normality, equal variances, expected counts and the declared design, and
   **says why** in plain language. The user can pick another test; a "?" explains why some
   analyses come as pairs (e.g. Kaplan-Meier + log-rank).
9. **Assumption checks as traffic lights** (independence first), each with an explanation.
10. **Results in words:** a plain-language summary, effect size with 95% CI, post-hoc tests, a
    "how to report it" sentence ready to paste, a methods paragraph, and a "Method &
    references" section citing the source of every method and threshold.
11. **Number formatting** for journals: decimals for estimates, p-value style (four decimals
    by default, APA 7, NEJM); rounding never turns p < 0.05 into p = 0.05.
12. **Next-step prompts** after each milestone (can be switched off); **glossary tips** ("?")
    on technical terms (e.g. SD vs SEM).
13. **Learn page:** a top-to-bottom decision-map flowchart drawn from the advisor's own decision
    tree (clicking an analysis opens it with a fitting example), plus the full reference list.
14. **Modules that guide whole workflows:** sample size & power, qPCR (MIQE 2.0 analysis plan
    that adapts to what was measured), batch correction, propensity score matching (each with
    a written methods paragraph).

Analyses available: descriptives; one-sample t/Wilcoxon; Welch/Student t, Mann-Whitney, paired
t, Wilcoxon matched pairs; bootstrap BCa CIs with permutation p (with sample-size safeguards);
one-way ANOVA + Tukey, Welch ANOVA + Games-Howell, Kruskal-Wallis + Dunn, repeated-measures
ANOVA, Friedman; two-way ANOVA (Type III, partial η², Sidak); Pearson, Spearman, linear
regression; 4-parameter dose-response (EC50/IC50, comparison of EC50s); multiple linear and
logistic regression with diagnostics (EPV, GVIF, Cook's distance, separation); chi-square,
Fisher (OR, RR, risk difference); Kaplan-Meier, log-rank / Gehan-Breslow-Wilcoxon, Cox HR,
reverse-KM follow-up; ROC (AUC with DeLong CI, Youden); PCA; volcano analysis (BH FDR);
clustered and correlation heatmaps; linear mixed model for nested data.

### 3.4 Pillar 2: publication graphs edited without code

**Graph types (37 choices across the 8 table types, offered to match the table):**
- Column: scatter-dot (every point + mean and error bar), bar with points, box & whiskers,
  violin, mean & error bar, before-after (paired lines), ROC curve, estimation plot
  (differences with bootstrap 95% CIs), bootstrap distribution.
- XY: scatter + fitted line and 95% band, points joined by lines, dose-response curve on a log
  axis (EC50 marked).
- Grouped: grouped scatter-dot, grouped bars, grouped box, interaction plot.
- Survival: Kaplan-Meier (censor marks, CI bands, median lines, number-at-risk table),
  cumulative incidence, reverse Kaplan-Meier.
- Contingency: grouped, stacked and percent bars.
- Dataset: forest plot of coefficients/odds ratios, regression diagnostics, predicted
  probability.
- Nested: SuperPlot (every sub-sample coloured by unit + unit means; summary and brackets from
  unit means), and dot/bar/box of unit means.
- Multivariable: PCA scores (95% ellipses), biplot, scree, loadings; volcano (thresholds, top
  variables labelled, extra labels by name); clustered heatmap (distance, linkage, z-score cap,
  group bar); correlation heatmap (r values in cells, triangle).
- Module graphs (qPCR, batch correction, matching) use the same editing panels.

**Statistics on the graph:** significance brackets come from the analysis the user ran (stars
or p values; hide non-significant; move brackets up/down; spacing between stacked brackets);
error bars SD (default, shows spread), SEM, 95% CI or none, with a help tip on SD vs SEM;
mean or median (with IQR) centre line; fitted lines and confidence bands; an automatic
footnote that explains what the points, bars and brackets show.

**Editing panels (point-and-click; about 90 controls):**
- *Graph type & group order* (drag groups into order).
- *Colours:* schemes Classic, Colour-blind safe (Okabe-Ito), Grayscale, Pastel, Bold, Viridis,
  with swatches and a colour picker per group; fill transparency; outline (stroke) colour of
  bars/boxes/violins; **pattern fills** for black-and-white printing (solid, empty, two
  diagonals, cross-hatch, horizontal, vertical, grid, dots) with density and line width.
- *Points & lines:* point size, opacity, shape, horizontal spread, line thickness, bar/box width,
  error-bar cap width; SuperPlot sub-sample size/opacity/spread and unit-mean size/shape.
- *Axes & titles:* graph, X and Y titles; Y min/max; logarithmic Y; Y in percent; bars start at
  zero; **broken Y axis** (break from/to, height of upper part, with a warning that broken bars
  distort lengths); rotate X labels; gaps between axis numbers and titles.
- *Text & style:* overall style (Classic axes-only as in most journals, boxed with grid, minimal
  grid, compact journal), font family, font size, axis-title and axis-label size, bold titles
  and labels.
- *Legend:* position (including inside the plot), rows/columns, alignment, several legends
  side-by-side or stacked, text size, titles on/off, spacing.
- *Labels inside plots:* label points, overlap-free placement (ggrepel), label size, white
  boxes.
- *Size & export:* width and height in inches; resolution slider 150–1200 dpi with the pixel
  size shown; PNG, TIFF, PDF or SVG; **the preview is drawn at the export size**, so what you
  see is what the journal gets; reset to defaults.
- *Interactive data view:* click a point to select its cell in the data panel and the reverse;
  edit values; undo/redo for every data change.

**Good-practice defaults** (cite Weissgerber et al. 2015/2019; Lord et al. 2020): every data
point shown; SD rather than SEM by default; colour-blind-safe palette available; SuperPlot as
the default for nested data; qPCR graphs never show fold change ± SEM; broken axes come with a
warning.

### 3.5 Pillar 3: correct and transparent by design

**Unit-aware analysis.** Every table carries a design: one value = independent unit or
sub-sample, and the unit's name. Nested tables are analysed one value per unit by default;
units present in every group are routed to paired or repeated-measures tests; fewer than 3
units per group gives descriptive output only (a Plotwise convention, say so); an optional
linear mixed model (`nlme`, random intercept per unit; cross-checked against `lme4` +
Kenward-Roger). Testing raw sub-samples needs a typed reason, printed in the report sentence
and stored in the record. n is reported as units with sub-samples ("n = 4 lots, 36
readings"). A simulation in the tests shows pseudoreplicated tests inflate false positives
while the unit-level test stays near 5%.

**Cited rules.** Every recommendation, threshold and method has a source in `R/references.R`
(generated list: `docs/REFERENCES.md`); thresholds that are Plotwise conventions are labelled
as such.

**Reproducible record.** For every analysis: an R script with the data that reproduces the
result with the same functions (tested: identical p value, effect size to 1e-12 when re-run
with `Rscript`); data CSV; rule trail (table type, design, rules fired, user's choices,
routing, overrides, each assumption check, data-preparation steps); R and package versions;
SAMPL methods paragraph. Users who do not know R can still hand a reviewer a script that
re-runs.

### 3.6 Modules (detail)
- **Sample size & power:** formulas and rounding of Wan Nor Arifin's Sample Size Calculator
  (means, proportions, McNemar, correlation, sensitivity/specificity, AUROC, logistic/Cox by
  events per variable, ICC, kappa, Cronbach's alpha, resource equation) plus ANOVA and log-rank;
  46 cross-check cases reproduce the calculator exactly; can be pre-filled from an observed
  effect.
- **qPCR (MIQE 2.0; Bustin et al. 2025):** efficiency from standard curves with CI, LOD, LLOQ;
  NTC/no-RT checks (5-cycle rule); technical vs biological replicates; reference-gene
  validation (geNorm M, CV, treatment shift); tests on log2 normalised quantities per biological
  replicate; fold changes with 95% CI; adaptive analysis plan with fallbacks; methods paragraph,
  figure legend, pre-filled MIQE checklist; several run files combined. Avoids the 2^-ΔΔCq
  shortcut.
- **Batch correction:** ComBat, linear model, reference-sample bridging; base-R implementations
  matching `sva::ComBat` and `limma::removeBatchEffect`; refuses confounded designs; before/after
  PCA; failed-injection check; PQN/median/sum normalisation; remove a batch; multi-file
  combining; hand-off to two-way ANOVA with batch in the model (Nygaard et al. 2016).
- **Propensity score matching:** nearest-neighbour (caliper) or optimal, 1:1–1:5, logit PS or
  Mahalanobis, exact matching; balance (SMD, variance ratio, Love plot); effect in the treated
  with cluster-robust SE; agrees with `MatchIt`.

### 3.7 Validation (becomes the paper's equivalence table)

| Feature | Reference checked in tests |
|---|---|
| Mixed model | `nlme`; `lme4` + `pbkrtest` |
| Batch correction | `sva::ComBat`, `limma::removeBatchEffect` |
| Matching | `MatchIt` (nearest, optimal) |
| Survival | `survival` |
| Bootstrap | `boot` |
| ROC | `pROC` |
| ANOVA Type III | `car` |
| Sample size | Wan Nor Arifin's calculator (46 cases, exact) |
| Analysis record | exported script re-run: identical p, effect size to 1e-12 |
| Cleaning script | re-run reproduces the cleaned table exactly |

Task: generate this table from a script (`tools/` or `paper/`) so the paper's numbers come from
code.

### 3.8 Known limitations (state in the paper)
- No repeated-measures two-way model (flagged; unit-summary comparison offered).
- Projects cannot be saved and reopened yet.
- Installers not yet code-signed; macOS app not notarised.
- Linux users install R themselves.
- 0.1.2 Linux build: CFX Excel repair bug, fixed on `main`.
- Parametric vs non-parametric choice uses a Shapiro-Wilk pre-test: common but debated
  (Rochon et al. 2012); the user can override.
- English only.

---

## 4. Prior art and positioning (finish before writing)

For each tool record: free/paid; open source; offline; needs coding; data-first guidance with
reasons; assumption checks explained; plain-language results/report sentence; graph types and
editing depth; statistics drawn on graphs; journal export (dpi, TIFF, greyscale patterns);
unit requirement; re-runnable record.

| Tool | Known (verified) | To check |
|---|---|---|
| GraphPad Prism | Commercial; data-first tables; nested tables, nested t test and nested one-way ANOVA (mixed model) since v8 (GraphPad guides) | Guidance depth, explanations, script export, price for students |
| JASP | Free GUI for common designs (Love et al. 2019) | Test recommendation? graph editing depth; R syntax export |
| jamovi | Free GUI; R syntax mode | Recommendation? graph editing; mixed models (GAMLj) |
| InVivoStat | Free; animal experiments incl. nested designs (Clark et al. 2012; Bate et al. 2017) | Guidance, graphs, availability |
| PlotsOfData / SuperPlotsOfData | Free web apps showing all data / replicate structure (Postma & Goedhart 2019; Goedhart 2021) | Statistics offered; export options |
| BoxPlotR | Free web tool for box plots (Spitzer et al. 2014) | — |
| esquisse | CRAN package: "Explore and Visualize Your Data Interactively" (point-and-click ggplot2, inside R) | Needs R/RStudio; no statistics guidance |
| ggplotgui | CRAN package: "Create Ggplots via a Graphical User Interface" | Needs R; no statistics guidance |
| IDEA (Miller, Goodin & Frieboes 2026, Comput Methods Programs Biomed) | No-code R/Shiny GUI for biomedical data, run locally; preprocessing (scaling, MSTUS, imputation incl. MICE/missForest, batch correction via dbnorm/ComBat), t/Wilcoxon/chi-square/Fisher, OR/RR, volcano, PSM (MatchIt; SMD and variance-ratio balance), KM + log-rank, uni/multivariable Cox and risk scores, caret machine learning with stacking, SHAP, calibration, decision curves. Argues for deterministic tools over LLMs. Lists ANOVA as future work; started from RStudio; results saved to folders | Whether the code is publicly available (no availability statement found in the article text); graph editing; any test recommendation |
| DABEST / estimation stats | Estimation graphics (Ho et al. 2019) | — |
| Others | SPSS, Minitab, OriginLab, SigmaPlot, R Commander, BlueSky Statistics, Statistics Kingdom, NC3Rs Experimental Design Assistant | All |

The comparison becomes Table 1 of the paper (rows = tools, columns = the criteria above). Use
"✓ / partial / ✗" only for things you have checked in the tool or its documentation, and cite
the documentation version.

---

## 5. What the paper must show

Reviewers will ask: does it give non-statisticians correct analyses, does it produce better
graphs with less effort, and are its results right? Plan five pieces of evidence.

### A. Technical validation (ready; package it)
Equivalence table (3.7); CI matrix; test counts.

### B. Simulation: what the unit requirement prevents
Vary units per group (3–10), sub-samples per unit (3–50), intraclass correlation (0–0.5); 10,000
null datasets per cell. False-positive rate for raw sub-sample tests vs Plotwise default (unit
means) vs mixed model; power under a true effect. Figure: false-positive rate vs ICC.

### C. Advisor validation: does the advisor choose the right analysis?
Build a benchmark of scenarios (e.g. 40–60 short vignettes with data: two groups normal/skewed,
paired, 3+ groups, unequal variances, counts, survival, dose-response, nested, two factors).
Have two or three independent biostatisticians state the appropriate analysis (blinded to
Plotwise). Report agreement between Plotwise's recommendation and the experts (and between
experts). This directly supports pillar 1 and does not need human-subject ethics in most
institutions (check).

### D. User study with the target users (the key evidence; needs ethics approval)
- **Participants:** non-statisticians who do not program (biology/health MSc and PhD students,
  early researchers, technicians). Target n ≈ 30–60; base it on a power calculation for the
  primary outcome. Record prior statistics training and tools used.
- **Design:** randomised crossover (each person uses Plotwise and their usual tool — Excel,
  Prism, SPSS, JASP — on matched task sets, order counterbalanced) or parallel groups.
- **Tasks:**
  1. *Analysis tasks:* three datasets — e.g. skewed two-group data, paired before-after data,
     nested data (cells within animals). Participant chooses and runs an analysis and writes the
     result sentence.
  2. *Graph task:* produce a figure to a given journal specification (e.g. show every point,
     mean ± SD, specified group order and colours, greyscale-safe, 600 dpi TIFF at 85 mm width,
     axis titles with units, significance brackets from the analysis).
- **Primary outcome:** proportion of analyses that are appropriate, judged by blinded experts
  against the benchmark (including correct n for the nested task).
- **Secondary outcomes:** graph compliance score (checklist of the specification items, scored
  blind); time to finish; reporting completeness (SAMPL items); System Usability Scale (cite
  the original source; not yet verified); confidence before/after; free-text feedback.
- **Ethics and openness:** institutional approval and consent; anonymised data; pre-register
  on OSF; share materials and anonymised results.

### E. Showcase and uptake (supportive)
- A gallery figure: the same data drawn as a typical default bar graph vs Plotwise's default
  and edited versions; examples of journal-style exports (colour, greyscale patterns,
  SuperPlot, Kaplan-Meier with risk table, volcano, heatmap, forest plot).
- Two or three worked case studies on open published datasets (one nested), each showing the
  route from table to recommendation to graph to record. Use only openly licensed data; do not
  use the owner's clinical, qPCR or metabolomics files unless anonymised and approved.
- Uptake: release download counts (the app has no telemetry; count downloads only), teaching
  use.

---

## 6. Candidate journals

Quartiles are **to check** in the 2025 JCR/SJR for your subject category (SCImago blocks
automated reading). Requirements marked verified were read on 18 Nov 2026.

| Journal | Article type | Fit for this paper | Key requirements | Notes |
|---|---|---|---|---|
| **PLOS Computational Biology** | Software | Good: open-source tool of broad utility for biologists | Verified: OSI licence; source downloadable anonymously; build/install/usage docs; test data that reproduce the paper; archived copy < 100 MB as supplement; < 3,500 words; sections Abstract, Introduction, Design and Implementation, Results, Availability and Future Directions; cover letter on criteria; enhancements to existing tools need exceptional new capability | **Recommended first target.** Q1 expected (check). APC: check |
| **PLOS Biology** | Methods and Resources | Good if the user study (5D) shows a clear benefit; has published PlotsOfData (2019) and Lazic et al. (2018) | Verified: research-article standards (2017 editorial). Software specifics: check | Higher bar; frame around research quality and transparency |
| **eLife** | Tools and Resources | Possible: tools that enable research; software must meet the Open Source Definition (verified, 2015 editorial) | Reviewed-preprint model: check current format, fees, indexing status | Check before choosing |
| **Journal of Statistical Software** | Article | Uncertain: scope is open-source implementations of statistical methods/infrastructure; GUIs not mentioned | Verified: reproducibility mandatory; code published; comparisons with other open-source implementations; non-trivial case study; no fees | Pre-submission enquiry first |
| **Behavior Research Methods** | Check | Possible (publishes research software) | Check | Check scope, quartile |
| **GigaScience** | Technical Note | Possible (reproducibility angle) | Check | Check |
| Education journal (e.g. CBE—Life Sciences Education) | Check | Only for a separate teaching study | Check | Later, if Plotwise is used in a course |
| **Bioinformatics** (OUP) | Application Note | Weak for the whole tool (ten genomics/systems subject categories); fits a spin-off qPCR or batch-correction paper ("Gene expression") | Verified: ~4 pages (≈2,600 words, or 2,000 + 1 figure); "Availability and Implementation"; free for non-commercial use; maintained 2 years; name in title; open access (APC via SciPris: check amount) | Module spin-off only |
| SoftwareX | Original Software Publication | Good fit but **probably Q2** (most sources: Q2, Computer Science Applications; check) | Code freely available; template with code metadata | Fallback, not Q1 |
| BMC Medical Research Methodology | — | Poor: scope says it does not aim to publish method/technique description articles | — | Not recommended |

**Decision (18 Nov 2026): the owner chose the Journal of Statistical Software.** The JSS
track, with its requirements and a section-by-section outline, is in `docs/JSS_OUTLINE.md`; it
replaces sections 7–9 below where they differ. PLOS Computational Biology (Software) stays the
fallback, and the user study (5D) moves to a separate paper (PLOS Biology Methods and Resources,
PLOS Comp Biol, or an education journal), because JSS rarely publishes user studies and
discourages extensive simulations. Note: JSS does not accept resubmission of a rejected
manuscript, so submit only when the package, replication script and comparison are complete.

For each finalist confirm: quartile, APC and waivers (institutional agreements; PLOS fee
assistance: check), preprint policy, review time.

---

## 7. Manuscript outline (PLOS Comp Biol Software, < 3,500 words)

1. **Title** (app name required). Options:
   - "Plotwise: free, guided statistics and publication graphs for non-statisticians"
   - "Plotwise: from data table to correct test and publication-ready graph, without code"
2. **Abstract** (~250 words); author summary if the journal asks for one (check).
3. **Introduction:** the need (section 2) → prior art (section 4) → what Plotwise adds (the
   combination, aimed at non-statisticians, free and offline).
4. **Design and Implementation:**
   - target users and design principles (data shape first; recommend, explain, allow override;
     every result says what it means; graphs edited without code; no AI; local only);
   - architecture (engine/interface/desktop shell; graph specifications);
   - pillar 1 guidance; pillar 2 graphs; pillar 3 units, rules and record;
   - validation strategy.
5. **Results:**
   - equivalence table (5A);
   - advisor agreement with experts (5C);
   - user study (5D): correct analyses, graph compliance, time, usability;
   - simulation (5B);
   - case studies and graph gallery (5E).
6. **Availability and Future Directions:** licence, repository, Zenodo DOI, system requirements,
   installation (no R knowledge needed), limitations (3.8), roadmap (saved projects, two-way RM
   model, signing/notarisation, translations).
7. **Supplementary:** user guide; test data; full rule table with sources (`docs/REFERENCES.md`);
   all graph-editing controls; example analysis record; benchmark vignettes; user-study
   materials.

### Figures (plan)
1. Workflow for a non-statistician: table type → data → "what is one value?" → recommendation
   with reasons and traffic lights → result in words → graph → export and record (annotated
   screenshots).
2. Graph editing: the editing panels beside a graph, and one dataset shown as default bar graph
   vs Plotwise default vs edited journal figure (colour and greyscale-pattern versions).
3. Gallery of graph types (6–9 panels).
4. User study results (correct analyses; graph compliance; time; SUS).
5. Simulation: false-positive rate vs ICC.
Table 1: comparison with prior tools. Table 2: validation against reference packages.
Table 3: advisor agreement with experts by scenario type.

---

## 8. Pre-submission checklist

Software and repository:
- [ ] Make the repository public (owner's decision).
- [ ] Real author name/email in `DESCRIPTION`; ORCID.
- [ ] Final name (check for conflicts).
- [ ] `CITATION.cff`; README "How to cite".
- [ ] Zenodo archive of the release (DOI).
- [ ] Contributing guide, code of conduct, issue templates.
- [ ] User guide / documentation site written for non-statisticians (screenshots, each table
      type, each graph type, each module).
- [ ] Reproduction package: test data + script that regenerates every number and figure.
- [ ] Windows signing (SignPath) and, if possible, macOS notarisation, so reviewers can install
      easily.
- [ ] Rebuild the release with the Linux CFX fix.
- [ ] Optional before submission: saved projects (reviewers and users will ask).

Studies and manuscript:
- [ ] Prior-art comparison (section 4).
- [ ] Advisor benchmark and expert panel (5C).
- [ ] Ethics approval, pre-registration, user study (5D).
- [ ] Simulation scripts (5B); equivalence table script (5A).
- [ ] Open datasets for case studies; check licences.
- [ ] Draft in journal format; data and code availability statements.
- [ ] Preprint (bioRxiv) if allowed.
- [ ] Cover letter addressing the software criteria point by point.
- [ ] Cite R and every package used.
- [ ] Competing interests, funding, CRediT contributions.

---

## 9. Suggested timeline (ethics approval sets the pace)

| Weeks | Work |
|---|---|
| 1–2 | Prior-art comparison; decide journal, name, authorship; `CITATION.cff`; Zenodo |
| 1–4 | Ethics application and pre-registration for the user study |
| 2–5 | Advisor benchmark + expert panel; simulation; equivalence table |
| 3–6 | Documentation site; graph gallery; case studies |
| 6–11 | User study |
| 9–13 | Write; internal review; preprint; submit |

---

## 10. Reviewer questions to prepare for

- How is this different from Prism, JASP, jamovi, PlotsOfData, esquisse? (Table 1.)
- Does rule-based advice oversimplify? When can it be wrong, and how does the user find out?
  (Reasons shown; override allowed; rules cited; advisor benchmark.)
- Is the Shapiro-Wilk pre-test sound? (Acknowledge the debate, Rochon et al. 2012; override.)
- Unit means vs mixed model: when does the default lose power (unbalanced sub-samples,
  missing data)? (Simulation.)
- Can graphs be edited enough for real journals? (Graph task in the user study; gallery.)
- Is the user study fair to other tools (familiarity, task wording, learning effects)?
- Sustainability: maintenance, funding, support period.
- Accessibility: offline use, no admin rights, low-spec computers, languages.

---

## 11. Decisions for the owner

1. Authors, affiliations, ORCID, corresponding author; real name/email for `DESCRIPTION`.
2. Final software name.
3. Target journal (recommended: PLOS Computational Biology, Software).
4. Run the user study (strongly recommended for Q1) and where to seek ethics approval; who
   recruits participants.
5. Who forms the expert panel for the advisor benchmark.
6. APC budget or waivers.
7. When to make the repository public (needed for review, Zenodo and SignPath).
8. Open datasets for case studies.

---

## 12. Verified references (PubMed, Crossref or CRAN, 18 Nov 2026)

- Baker M. 1,500 scientists lift the lid on reproducibility. Nature. 2016;533(7604):452-4. doi:10.1038/533452a
- Bate ST, Clark RA, Stanford SC. Using InVivoStat to perform the statistical analysis of experiments. J Psychopharmacol. 2017;31(6):644-652. doi:10.1177/0269881116682213
- Bustin SA, Ruijter JM, van den Hoff MJB, Kubista M, Pfaffl MW, Shipley GL, et al. MIQE 2.0: revision of the Minimum Information for Publication of Quantitative Real-Time PCR Experiments guidelines. Clin Chem. 2025;71(6):634-651. doi:10.1093/clinchem/hvaf043
- Clark RA, Shoaib M, Hewitt KN, Stanford SC, Bate ST. A comparison of InVivoStat with other statistical software packages for analysis of data generated from animal experiments. J Psychopharmacol. 2012;26(8):1136-42. doi:10.1177/0269881111420313
- Eisner DA. Pseudoreplication in physiology: more means less. J Gen Physiol. 2021;153(2). doi:10.1085/jgp.202012826
- Goedhart J. SuperPlotsOfData—a web app for the transparent display and quantitative comparison of continuous data from different conditions. Mol Biol Cell. 2021;32(6):470-474. doi:10.1091/mbc.E20-09-0583
- Ho J, Tumkaya T, Aryal S, Choi H, Claridge-Chang A. Moving beyond P values: data analysis with estimation graphics. Nat Methods. 2019;16(7):565-566. doi:10.1038/s41592-019-0470-3
- Hurlbert SH. Pseudoreplication and the design of ecological field experiments. Ecol Monogr. 1984;54(2):187-211. (verified earlier for `R/references.R`)
- Lang TA, Altman DG. Basic statistical reporting for articles published in biomedical journals: the "Statistical Analyses and Methods in the Published Literature" or the SAMPL Guidelines. Int J Nurs Stud. 2015;52(1):5-9. doi:10.1016/j.ijnurstu.2014.09.006
- Lazic SE. The problem of pseudoreplication in neuroscientific studies: is it affecting your analysis? BMC Neurosci. 2010;11:5. (verified earlier for `R/references.R`)
- Miller HA, Goodin DA, Frieboes HB. An automated software methodology for biomedical statistics, data pre-processing, and machine learning. Comput Methods Programs Biomed. 2026;273:109096 (online 30 Sep 2025). doi:10.1016/j.cmpb.2025.109096 (verified via Crossref, 19 Nov 2026)
- Lazic SE, Clarke-Williams CJ, Munafò MR. What exactly is 'N' in cell culture and animal experiments? PLoS Biol. 2018;16(4):e2005282. doi:10.1371/journal.pbio.2005282
- Lord SJ, Velle KB, Mullins RD, Fritz-Laylin LK. SuperPlots: communicating reproducibility and variability in cell biology. J Cell Biol. 2020;219(6):e202001064. doi:10.1083/jcb.202001064
- Love J, Selker R, Marsman M, Jamil T, et al. JASP: graphical statistical software for common statistical designs. J Stat Softw. 2019;88(2). doi:10.18637/jss.v088.i02
- Makin TR, Orban de Xivry JJ. Ten common statistical mistakes to watch out for when writing or reviewing a manuscript. eLife. 2019;8:e48175. doi:10.7554/eLife.48175
- Nygaard V, Rødland EA, Hovig E. Methods that remove batch effects while retaining group differences may lead to exaggerated confidence in downstream analyses. Biostatistics. 2016;17:29-39. (verified earlier for `R/references.R`)
- Postma M, Goedhart J. PlotsOfData—a web app for visualizing data together with their summaries. PLoS Biol. 2019;17(3):e3000202. doi:10.1371/journal.pbio.3000202
- Rochon J, Gondan M, Kieser M. To test or not to test: preliminary assessment of normality when comparing two independent samples. BMC Med Res Methodol. 2012;12:81. doi:10.1186/1471-2288-12-81
- Rougier NP, Droettboom M, Bourne PE. Ten simple rules for better figures. PLoS Comput Biol. 2014;10(9):e1003833. doi:10.1371/journal.pcbi.1003833
- Spitzer M, Wildenhain J, Rappsilber J, Tyers M. BoxPlotR: a web tool for generation of box plots. Nat Methods. 2014;11(2):121-2. doi:10.1038/nmeth.2811
- Strasak AM, Zaman Q, Pfeiffer KP, Göbel G, Ulmer H. Statistical errors in medical research—a review of common pitfalls. Swiss Med Wkly. 2007;137(3-4):44-9. doi:10.4414/smw.2007.11587
- Weissgerber TL, Milic NM, Winham SJ, Garovic VD. Beyond bar and line graphs: time for a new data presentation paradigm. PLoS Biol. 2015;13(4):e1002128. doi:10.1371/journal.pbio.1002128
- Weissgerber TL, Garcia-Valencia O, Garovic VD, Milic NM, Winham SJ. Why we need to report more than 'Data were Analyzed by t-tests or ANOVA'. eLife. 2018;7:e36163. doi:10.7554/eLife.36163
- Weissgerber TL, Winham SJ, Heinzen EP, Milin-Lazovic JS, Garcia-Valencia O, Bukumiric Z, et al. Reveal, don't conceal: transforming data visualization to improve transparency. Circulation. 2019;140(18):1506-1518. doi:10.1161/CIRCULATIONAHA.118.037777
- Windish DM, Huot SJ, Green ML. Medicine residents' understanding of the biostatistics and results in the medical literature. JAMA. 2007;298(9):1010-22. doi:10.1001/jama.298.9.1010

Software (CRAN pages verified to exist; cite with version and authors from CRAN when writing):
- esquisse: "Explore and Visualize Your Data Interactively" — https://CRAN.R-project.org/package=esquisse
- ggplotgui: "Create Ggplots via a Graphical User Interface" — https://CRAN.R-project.org/package=ggplotgui
- R Core Team. R: A Language and Environment for Statistical Computing. https://www.R-project.org/
- Plotwise's full method reference list: `docs/REFERENCES.md` (from `R/references.R`)

Web pages read 18 Nov 2026:
- PLOS Computational Biology submission guidelines (Software): https://journals.plos.org/ploscompbiol/s/submission-guidelines
- Bioinformatics author guidelines: https://academic.oup.com/bioinformatics/pages/author-guidelines
- PLOS Biology Methods and Resources editorial: https://pmc.ncbi.nlm.nih.gov/articles/PMC6506204/
- eLife Tools and Resources editorial (2015): https://elifesciences.org/articles/07083
- Journal of Statistical Software scope: https://www.jstatsoft.org/about
- GraphPad Prism nested tables (Prism 8 guide): https://graphpad.com/guides/prism/8/user-guide/nested-tables.htm
- Wan Nor Arifin, Sample Size Calculator: https://wnarifin.github.io/ssc_web.html

Not yet verified (check before citing): System Usability Scale original source; a prevalence
figure for pseudoreplication; evidence on cost/licensing barriers and on researchers' use of
point-and-click tools vs code; jamovi citation format; current indexing of eLife and Behavior
Research Methods; BMC Medical Research Methodology scope page (read via a mirror, recheck on
the BMC site).
