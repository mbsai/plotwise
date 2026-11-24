# Review of the Plotwise paper draft (JSS draft, received 18 Nov 2026)

Checked against the code at commit `986b105` (Plotwise 0.1.2) and `docs/PUBLICATION_PLAN.md`.
Overall: **the draft is accurate in substance and appropriately cautious** (results are left as
placeholders, the claims are modest, limitations are stated). Every one of its 17 references
matches the verified versions in the publication plan. The main problems are (1) it describes
the advisor as recommending *a* procedure when most recommendations are **bundles of analyses**,
(2) a few statements are broader than what the code does, (3) much of what makes Plotwise useful
to non-statisticians is missing, and (4) the structure does not yet match the target journal.

---

## 1. The advisor recommends analysis bundles, not single tests

This is what you noticed when using the app, and the draft does not describe it. Each
recommendation is one *analysis*, but most analyses combine an overall test with follow-up
comparisons, or an estimate with a test. The results then always add descriptives, an effect size
with a 95% CI and the assumption checks. A "?" next to each bundle (`TEST_COMBO_WHY` in
`R/advisor.R`) explains why two methods are paired; the advisor also lists alternatives the user
can switch to.

What the advisor recommends (from `advise_core()` in `R/advisor.R`):

| Data and goal | Recommended analysis (bundle) | Why it is a bundle | Alternatives offered |
|---|---|---|---|
| Column, 2 independent groups, normal | Welch t test | single test (Welch chosen whatever the SDs) | Student t, Mann-Whitney, bootstrap |
| Column, 2 independent groups, not normal | Mann-Whitney | single test | Welch t, bootstrap |
| Column, 2 paired groups | Paired t or Wilcoxon matched pairs (normality of differences) | single test | the other one |
| Column, 3+ groups, normal, equal SDs | **One-way ANOVA + Tukey** | overall test says *whether* any group differs; Tukey says *which pairs* | Welch ANOVA, Kruskal-Wallis |
| Column, 3+ groups, normal, unequal SDs | **Welch ANOVA + Games-Howell** | same logic without equal SDs | ANOVA, Kruskal-Wallis |
| Column, 3+ groups, not normal | **Kruskal-Wallis + Dunn** | rank-based overall test + pairwise comparisons | ANOVA, Welch ANOVA |
| Column, 3+ paired groups | Repeated-measures ANOVA or Friedman | single test (no post-hoc in the bundle) | the other one |
| Column, one group vs a value | One-sample t or Wilcoxon | single test | the other one |
| Column, goal "estimate" | **Bootstrap CI + permutation test** | CI says *how big*; permutation test gives the p value; falls back to a small-sample test if n < 5 per group | — |
| Column, goal "diagnostic accuracy" | **ROC curve + AUC (DeLong CI) + Youden cut-off** | curve, summary and cut-off | — |
| Grouped (two factors) | **Two-way ANOVA + Sidak comparisons** (on log values if residuals are skewed and values positive) | factor and interaction tests + comparisons within levels | the log or non-log version |
| Survival, 2+ groups | **Kaplan-Meier + log-rank, with Cox hazard ratio** (Gehan-Breslow-Wilcoxon if hazards look non-proportional) | KM describes the curves, the test compares them, Cox gives the size | the other test |
| Survival, goal "follow-up" | Reverse Kaplan-Meier median follow-up | — | — |
| Contingency | Fisher's exact (2×2 or small expected counts) **with odds ratio, relative risk, risk difference** for 2×2; otherwise chi-square | test + effect measures | the other test |
| XY, relationship | Pearson or Spearman | — | Pearson/Spearman, regression, bootstrap |
| XY, prediction | Linear regression | — | Pearson, Spearman |
| XY, dose-response | **4PL fit + EC50/IC50 with CI + extra sum-of-squares comparison of EC50s** | fit, estimate, comparison | — |
| Dataset | Multiple linear or logistic regression (with model checks) | — | — |
| Nested | Test on **unit means** (routed to paired/RM when units appear in every group) | — | **linear mixed model** |
| Multivariable | PCA; **volcano: per-variable tests + Benjamini-Hochberg FDR** | many tests + multiplicity correction | — |

**What to add to the draft:**
- In 2.3, a paragraph and this table (condensed): "Recommendations are analysis bundles that
  pair an overall test with adjusted pairwise comparisons, or an estimator with a test, because
  each answers a different question (whether, which, how big). Each bundle carries a
  plain-language explanation of why its components belong together."
- In 2.3, the **goal step**: before recommending, the user states what they want to know for the
  table type (e.g. compare groups; compare with a known value; describe; estimate how big;
  diagnostic accuracy; correlation vs prediction vs dose-response; survival comparison vs
  follow-up; PCA vs volcano). The draft says the advisor uses table structure and data features
  but never mentions the goal.
- In 3.2 (advisor benchmark): score the bundle, not just the headline test. Experts should judge
  the overall test, the post-hoc method and the effect measure separately, and accept defensible
  alternatives (the draft already allows for alternatives; good).
- In the Discussion: why bundles help non-statisticians (they protect against running many
  uncorrected t tests, and against reporting a p value with no effect size).

---

## 2. Statements to correct or tighten

| Draft says | What the code does | Suggested fix |
|---|---|---|
| 2.3: "For independent comparisons, the advisor may consider distributional characteristics and heterogeneity of variances" | For **two** groups Welch's t is recommended whenever data look normal; no variance pre-test. The variance check is used only for 3+ groups (ANOVA vs Welch ANOVA) | Say so; it is a strength (Welch by default) |
| Abstract and 2.4: "Experimental units are identified before inferential analysis"; "Plotwise requires users to specify…" | The design question is asked for Column, Grouped, XY, Multivariable and Dataset tables (Nested declares units by construction). It is **not asked for Contingency or Survival** tables | Name the table types, or say "for continuous-outcome tables" |
| 2.3: "Specialized analyses include… linear mixed-effects models" | One model: random intercept per unit, for Nested tables only (`nlme`) | "a random-intercept linear mixed model for nested designs" |
| 2.3: "multivariable regression" | Multiple linear and logistic regression only | Name them |
| 2.6 and 3.1: executable script for "the" analysis; re-execution tests | Accurate for **every main analysis**: the tests re-run the exported script with `Rscript` for all 32 analyses in the registry (t tests, rank tests, ANOVAs, RM, correlation, regression incl. multiple linear and logistic, contingency, two-way, survival, ROC, PCA, bootstrap, dose-response, mixed model, volcano); p identical, effect size to 1e-12 | Say "for all analyses on the Analyze page" and list them in the validation table |
| 2.7: modules "share… reproducibility" | qPCR, batch correction, matching and sample size produce methods paragraphs, Excel reports (and the MIQE checklist), **not** the R-script analysis record | Say "documented methods and exportable reports"; or add script export to the modules first |
| 2.1: "The desktop application manages the required R environment" | On Windows/macOS it finds R ≥ 4.5 or downloads the official CRAN installer for the user to run; it installs R packages into a private library after asking. On Linux the user installs R | State this precisely |
| 3.1: "Sample-size calculations are independently cross-checked against established reference calculations" | 46 cases reproduce Wan Nor Arifin's Sample Size Calculator exactly | Name the calculator and the number of cases |
| 3.1: list of reference packages | Also `car` (Type III ANOVA). Batch correction and matching are **base-R implementations** checked against `sva::ComBat`, `limma::removeBatchEffect` and `MatchIt`; the mixed model against `lme4` + `pbkrtest` (Kenward-Roger) | Add; the base-R point matters for JSS |
| 1: "biological, biomedical, behavioral, and physical sciences" | Target users are biology, biomedical, health and basic-science researchers; examples and modules are life-science | Narrow the scope to match |
| 6: "Version described: 0.1.2" | The 0.1.2 installers were built from commit `8b667f7`; the tag now points to `986b105` (CI fix; Linux CFX Excel bug). | For the paper, cut a clean release (e.g. 0.2.0) built from one commit, archive it on Zenodo and cite that |

The rest checks out: 8 table types; 37 graph choices; about 90 controls; brackets as stars or
exact p values; SD default; PNG/TIFF/PDF/SVG up to 1200 dpi; colour-blind palette, greyscale and
pattern fills; SuperPlot; typed reason for raw sub-sample tests, kept in the record; a test chosen
instead of the recommendation is recorded ("Test chosen by the user… instead of the
recommendation"); n reported as units with measurements; < 3 units → descriptive only, labelled
as a Plotwise convention; 125 test blocks / 786 expectations in 12 files; no AI.

---

## 3. Points missing from the draft

### Guidance for non-statisticians (your first target-user point)
- **Goal question** before the recommendation (see section 1).
- **Results in words:** plain-language summary, effect size with 95% CI, "how to report it"
  sentence, methods paragraph (SAMPL items), and a **"Method & references" section on every
  result** citing the source of each method and threshold (`R/references.R` →
  `docs/REFERENCES.md`); conventions are labelled as Plotwise conventions.
- **Teaching aids:** next-step pop-ups after each milestone; glossary "?" tips (e.g. SD vs SEM);
  the **Learn page decision-map flowchart generated from the same rules** as the advisor (so the
  documentation cannot drift from the behaviour); "why two methods" explanations.
- **16 real, published example datasets** shipped with R (with sources), and the decision map
  opens a fitting example for each analysis.
- **Number formatting** for journals: p-value styles (four decimals default, APA 7, NEJM); a p
  value is never rounded to 0.05; full precision kept in Excel.
- **Bootstrap safeguards** (< 5 per group refused; 5–9 rough; 10–34 usable; ≥ 35 reliable) and the
  fallback to a small-sample test.
- **Independence traffic light** that warns when a Column table has many values per group
  (likely cells/wells), suggesting a Nested table.

### Graph editing (your second target-user point)
The draft lists controls generically. Add what is distinctive:
- **Preview drawn at the export size** (what you see is what the journal gets); pixel size shown
  with the dpi slider.
- **Journal styles** (classic axes-only, boxed, minimal, compact journal), font family and sizes,
  bold axis text.
- **Broken Y axis** with a warning that it distorts bar lengths; log axis; percent axis.
- **Pattern fills** (9 patterns, density and line width) and outline colour for greyscale print.
- **Overlap-free labels** (ggrepel) for PCA, volcano and heatmaps; legend layout (rows,
  alignment, inside the plot); footnote explaining what points/bars/brackets show.
- **Movable significance brackets** and spacing; hide non-significant comparisons.
- **Interactive data view:** click a point to select its cell and vice versa; edit values; undo
  and redo for every data change.
- Module graphs (qPCR, batch, matching) share the same editing panels; qPCR graphs never show
  fold change ± SEM.
- Good-practice defaults tied to the literature (all points shown; SD; SuperPlot for nested
  data; colour-blind palette available).

### Data preparation
- Cleaning tool (janitor-based) that exports a **cleaning script reproducing the cleaned table
  exactly** (tested), with cleaning steps in the analysis record.
- Distribution check; long ↔ wide reshaping with preview; flipping features-in-rows tables;
  large tables (gene lists) and uploads up to 300 MB; repair of instrument Excel files;
  combining several run files.

### Modules (one paragraph each is enough, but give the specifics)
- qPCR: adaptive **analysis plan** (efficiency, reference genes, replicates, controls) with
  fallbacks; geNorm M and normalisation-factor shift check; one value per biological replicate;
  fold change with 95% CI; pre-filled **MIQE 2.0 checklist**, methods paragraph and figure legend;
  **deliberately avoids the 2^-ΔΔCq shortcut**.
- Batch correction: ComBat / linear model / reference-sample bridging; refuses confounded
  designs; failed-injection check; PQN normalisation; hand-off to two-way ANOVA with batch in the
  model (Nygaard et al. 2016).
- Matching: nearest-neighbour or optimal; balance diagnostics; cluster-robust SE.
- Sample size: the calculator cross-check, pre-fill from an observed effect.

### Software engineering, privacy and distribution
- CI on Windows, Linux and macOS starting from bare R, plus a **weekly R-version compatibility
  matrix**; an app start-up test.
- **Local only**: R listens on 127.0.0.1; no telemetry; logs contain no data values or file
  names; problem reports are created by the user.
- Per-user installers without admin rights; works offline after setup; signed in-app updates.

### Prior art the reviewers will raise
- **GraphPad Prism has nested t tests and nested one-way ANOVA (mixed model) since version 8**,
  and **InVivoStat** (Clark et al. 2012; Bate et al. 2017) analyses nested animal designs. The
  draft mentions Prism only as a data-oriented workflow. Cite both and state the difference
  honestly (free; unit declared before testing; unit-level default; recorded override;
  re-runnable script).
- Graph tools without statistics guidance: BoxPlotR (Spitzer et al. 2014); esquisse and
  ggplotgui (point-and-click ggplot2 inside R). jamovi needs a proper software citation.
- A feature-comparison table (planned as Table 1 in `docs/PUBLICATION_PLAN.md`).

### References to add (all verified in `docs/PUBLICATION_PLAN.md`)
Lazic 2010 (pseudoreplication prevalence context); Clark et al. 2012 and Bate et al. 2017
(InVivoStat); Ho et al. 2019 (estimation plots); Weissgerber et al. 2018 (reporting of t tests /
ANOVA); Baker 2016 (reproducibility); Spitzer et al. 2014 (BoxPlotR); Nygaard et al. 2016 (batch);
plus citations for each statistical method (Tukey, Games-Howell, Dunn, Welch, Sidak, DeLong,
Benjamini-Hochberg, Kenward-Roger, ComBat, etc.; all are in `docs/REFERENCES.md`) and for R and
every package used (shiny, bslib, ggplot2, car, rstatix, emmeans, survival, pROC, boot, nlme,
patchwork, ggrepel, janitor, readxl, writexl, svglite) and Tauri.

### Limitations to state (some are missing)
- Welch-by-default for two groups and the Shapiro-Wilk pre-test (Rochon et al. 2012), with the
  override.
- Mixed model is random-intercept only; no two-way repeated-measures model (the data assistant
  flags such designs and offers a unit-summary comparison).
- Projects cannot be saved and reopened; English only; installers not yet signed/notarised;
  Linux users install R themselves.

---

## 4. Journal choice: Journal of Statistical Software

The draft targets JSS; the publication plan recommended PLOS Computational Biology (Software).

**For JSS:** it published JASP (Love et al. 2019), so a point-and-click statistics application is
within its scope by precedent; no author fees; Q1 in statistics categories (check the current
rank).

**Against / what JSS will expect:**
- JSS is about statistical software for a statistically literate readership. It requires
  **replication materials that reproduce every result in the paper**, a careful **comparison with
  other open-source implementations**, and a non-trivial case study (verified on jstatsoft.org).
- A **user study with non-statisticians is unusual in JSS**; it fits PLOS Comp Biol or PLOS
  Biology better. In JSS the weight would fall on design, validation against reference
  implementations, and worked case studies.
- JSS has its own LaTeX style and structure (typically: Introduction; Design/Implementation;
  Illustrations/Case studies; Comparison; Summary) rather than Results/Discussion. The current
  draft reads like a biomedical paper.
- The engine is a set of R functions inside the app, not a CRAN package. JSS reviewers may ask
  for the engine as an installable R package with documented functions (e.g.
  `advise()`, `run_analysis()`, `build_plot()`, `analysis_record()`), so the paper can show code.

**Options:**
1. **JSS:** restructure to JSS style; publish the engine as an R package (or at least document
   it); make the case studies and validation the core; drop or shorten the user study.
2. **PLOS Computational Biology (Software)** as planned: keep the user study and advisor
   benchmark as the main evidence; < 3,500 words.
Decide before writing further, because the evidence and structure differ.

---

## 5. Smaller edits
- Title: "Rule-Based, Experimental-Unit-Aware Desktop Platform" is accurate; consider naming the
  audience ("…for researchers without statistical or programming training").
- Abstract: add the analysis bundles and the plain-language reporting; keep the placeholder for
  results.
- 2.5: the list of graph types omits PCA plots, SuperPlot (mentioned later), interaction plots,
  before-after, grouped/stacked bars, correlation heatmap, broken axis.
- 2.6: say the methods paragraph covers SAMPL items (Lang & Altman 2015, already cited).
- 3.1: "development record describes" → report the counts from the release used, generated by a
  script.
- 4.2: use only openly licensed datasets (the 16 built-in examples qualify, as they ship with R).
