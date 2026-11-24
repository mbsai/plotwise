# Plotwise Third-Party Evaluation & Audit Guide

**Target software:** Plotwise (`0.2.0`, licence: `GPL (>= 3)`)  
**Prepared:** 24 Nov 2026  
**Companion document:** Read [HANDOFF.md](HANDOFF.md) first for repository status, uncommitted working-tree inventory vs `origin/main` (`986b105`), working rules, and the chronological progress log.

---

## 1. Purpose & Core Architectural Invariants

Plotwise is a deterministic, point-and-click statistical analysis and publication-graphing application built in R/Shiny and optionally wrapped in a local Tauri 2 desktop shell (`desktop/src-tauri/`). An independent evaluator or external platform should audit Plotwise against these core engineering invariants:

1. **Zero AI, deterministic rules:** No LLM, external API, or stochastic black-box recommendation is used anywhere in the product. All statistical selection, assumption checks, and follow-up suggestions derive from explicit rules in [R/advisor.R](../R/advisor.R), [R/decision.R](../R/decision.R), [R/guidance.R](../R/guidance.R), and [R/sensitivity.R](../R/sensitivity.R).
2. **Shiny-free statistical & plotting engine:** Every statistical computation, table validator, script exporter, and `ggplot2` builder lives in pure-R modules (`R/*.R` excluding `R/app_*.R` and `R/run_app.R`) so calculations can be inspected and tested without launching a browser session.
3. **Unit-aware anti-pseudoreplication design:** Sub-sampled data require explicit experimental-unit declarations (`Group`, `Unit`, `Value` in Nested tables or declared sub-samples converted from Column/Dataset tables). Default inference summarises to one value per unit (`R/nested.R`) or fits an `nlme` linear mixed model; running tests on raw sub-samples requires a typed override rationale recorded in the audit trail.
4. **Reference-package cross-verification:** Core procedures are tested directly against established CRAN/Bioconductor implementations (`stats`, `car`, `emmeans`, `survival`, `boot`, `MASS`, `nlme`, `lme4` + `pbkrtest`, `pROC`, `MatchIt`/`optmatch`, `sva::ComBat`, `limma::removeBatchEffect`) and Wan Nor Arifin's published sample-size formulas.
5. **Dual reproducibility & provenance:** Statistical analyses export standalone executable R scripts (`R/record.R`) that replay exact $p$ values and effect sizes; graphs export standalone `ggplot2` scripts (`R/plot_code.R`), style JSON themes, and full `.plotwise` zip archives (`R/project.R`); every rule threshold and statistical/domain method links to primary-source citations in [R/references.R](../R/references.R) (`docs/REFERENCES.md`).
6. **Strict local execution & privacy:** The application binds strictly to `127.0.0.1` with zero telemetry and never transmits user datasets over the network.

---

## 2. Environment Setup & Automated Verification Commands

### Prerequisites
- **R:** `>= 4.5.0` (verified on R `4.5.2`).
- **Required packages (`DESCRIPTION` `Imports`):** `shiny`, `bslib`, `shinyjs`, `rhandsontable`, `ggplot2`, `scales`, `car`, `rstatix`, `emmeans`, `survival`, `boot`, `patchwork`, `pROC`, `readxl`, `writexl`, `svglite`, `htmltools`, `jsonlite`, `htmlwidgets`, `lubridate`, `nlme`, `MASS`, `ggrepel`, `janitor`, `tidyr`, `dplyr`, `stringr`, `rlang`, `zip`.
- **Verification & optional packages (`DESCRIPTION` `Suggests`):** `testthat`, `MatchIt`, `optmatch`, `clue`, `sandwich`, `lme4`, `pbkrtest`, `limma`, `sva`, `png`, `jpeg`, `tiff`, `magick` (the last four enable external raster image panels in **5 Figure** Composer).

### Step-by-Step Verification Pipeline

Run from the repository root (`/Volumes/ExtremeSSD/Graph_output` or your transferred copy):

```bash
# 1. Remove any macOS AppleDouble files if inspecting on/from an exFAT volume
find . -name '._*' -not -path './desktop/node_modules/*' -delete

# 2. Validate DESCRIPTION metadata and version
Rscript -e 'd <- read.dcf("DESCRIPTION"); print(d[, c("Package", "Version", "Depends")])'

# 3. Verify all packages listed for the desktop private library check (no user library mutation)
Rscript desktop/r/setup.R --lib=/tmp/plotwise_eval_lib --check-only
rm -rf /tmp/plotwise_eval_lib

# 4. Regenerate docs/REFERENCES.md and confirm every MODULE_REFS / TEST_REFS key exists in REFS
Rscript tools/build_references.R
Rscript -e 'source("R/references.R"); cat("REFS:", length(REFS), "MODULE_REFS OK:", all(unlist(MODULE_REFS) %in% names(REFS)), "TEST_REFS OK:", all(unlist(TEST_REFS) %in% names(REFS)), "\n")'

# 5. Run the complete 20-file test suite (baseline on 24 Nov 2026: PASS = 4576, FAIL = 0, WARN = 0, SKIP = 0)
Rscript -e 'testthat::test_dir("tests/testthat", reporter = "progress", stop_on_failure = TRUE)'

# 6. Run live Shiny interactive session (open http://127.0.0.1:4243 in browser)
Rscript -e 'shiny::runApp("app.R", port = 4243, host = "127.0.0.1", launch.browser = FALSE)'

# 7. Optional desktop launcher smoke test (starts launcher against a local library and checks HTTP response)
Rscript tools/ci_launch_test.R <path_to_r_library>

# 8. Optional Rust/Tauri shell check (if Rust toolchain is installed on evaluator host)
cd desktop/src-tauri && CARGO_TARGET_DIR=$TMPDIR/plotwise-target cargo check
```

---

## 3. Structured Evaluation Rubric (6 Audit Domains)

### Domain A — Statistical Accuracy & Advisor Transparency
- Inspect [R/advisor.R](../R/advisor.R) (`TESTS` registry of `49` analyses, `advise()`, `combo_parts()`) and confirm every test recommendation renders its underlying logic visibly via traffic-light assumption checks and combination explanations (`combo_why_ui()`).
- Verify unit-aware handling in [R/nested.R](../R/nested.R) and `tests/testthat/test-nested.R`: sub-sampled tables must aggregate by unit or fit `nlme`, refuse significance tests at $n < 3$ units per group, route paired units appropriately, and force a typed override reason before unaggregated testing.
- Confirm numerical parity across `test-engine.R`, `test-new-analyses.R`, `test-regression.R`, `test-psm.R`, `test-batch.R`, `test-samplesize.R`, `test-biochem-plots.R`, and `test-drosophila.R`.

### Domain B — Reproducibility & Citation Provenance
- Check [R/record.R](../R/record.R) via `tests/testthat/test-record.R`: verify that generated standalone R scripts execute cleanly in `Rscript` and match the app's reported $p$ value and effect size for all `49` registered analyses, including SAMPL reporting summaries and experimental-unit overrides.
- Check [R/plot_code.R](../R/plot_code.R) (`test-phase3.R` / `test-plots-gallery.R`): verify standalone `ggplot2` scripts run cleanly under `Rscript --vanilla`.
- Check [R/project.R](../R/project.R): verify `.plotwise` zip archives round-trip datasets, specifications, analyses, plans, history, and style JSON presets cleanly, and that CSV exports preserve exact typed cell values.
- Check [R/sensitivity.R](../R/sensitivity.R): inspect sensitivity comparator execution and session multiplicity tracking in **3 Analyze**.
- Check [R/references.R](../R/references.R) & [docs/REFERENCES.md](REFERENCES.md): confirm `215` primary `REFS`, `9` `MODULE_REFS` groups, and `47` `RULES_OF_THUMB` entries carry verifiable citations/DOIs, and Plotwise pragmatic cut-offs are explicitly labelled as conventions.

### Domain C — Visualisation, Plot Gallery & Editability QA
- Navigate the **1 Start** hub (`R/app_ui.R`): confirm all four entry pathways (**Your data**, **Find a test**, **Start from a plot**, **Pick a layout**), `⌘K` Quick Jump (`R/quick_jump.R`), and all six specialised module cards load without console or Shiny errors.
- Inspect the Visual Plot Gallery (`R/plots_gallery.R`): `58` unique graph types across `69` table-type slots (`GRAPH_TYPES` in `R/plots.R`), including beeswarm, raincloud, ridgeline, lollipop, ECDF, dumbbell, waterfall, 2D density, LOESS/area, peak-annotated spectrum, dual-Y overlay, pLDDT threshold curve, fitted curve, grouped heatmap, balloon, mosaic, parallel coordinates, and radar charts.
- Verify **4 Graph** Origin-style editability (`R/plots.R`, `R/app_ui.R`): X ↔ Y axis flip, inside-frame legend placement, full box border thickness, custom text annotations, per-series colours and linetypes, significant-bar highlight with trend connecting overlay, Okabe–Ito colour-blind-safe palette, greyscale patterns, broken Y axis, `ba_mean` before–after mean trendline, and `rm_numeric_x` proportional numeric time spacing.
- Verify **5 Figure** Composer (`R/composer.R`): pin two or more plots plus upload an external `.png`/`.jpg`/`.tiff` image, unify typography, and preview/export composite plates at `150–1200 dpi`.

### Domain D — Specialised Domain Modules Walkthrough
Inspect each standalone workflow and verify per-tab style isolation (`module_style_ui()` / `module_style_server()` in [R/app_modules.R](../R/app_modules.R)) and citation boxes:
1. **Sample size & power (`R/power.R`):** Check `46` Arifin calculator benchmarks plus 3+ group ANOVA and log-rank survival.
2. **Propensity score matching (`R/psm.R`):** Run built-in `MASS::birthwt` example; inspect nearest (`0.2` SD caliper) and optimal (Hungarian algorithm) matching, Love balance plots, and cluster-robust ATT estimates.
3. **qPCR MIQE 2.0 (`R/qpcr.R`):** Inspect standard-curve efficiency CI/LOD/LLOQ, NTC/no-RT 5-cycle checks, geNorm $M$ / CV stability, geometric-mean normalisation (never raw $2^{-\Delta\Delta C_q}$ shortcut unless explicitly falling back), log2 plots, and MIQE checklist export.
4. **Batch correction (`R/batch.R`):** Compare ComBat, linear model, and bridging reference normalization; confirm confounding guard refuses confounded correction and verify PCA before/after diagnostics.
5. **Enzyme kinetics & protein assays (`R/biochem.R`, `R/app_biochem.R`):** Check all 4 tabs (**Protein Assays**, **Progress & Initial Rates**, **Kinetics & Inhibition**, **Thermal Tm, Arrhenius & DLS**) across `10` `BIOCHEM_EXAMPLES`, Recovery QC, tangent velocity extraction, Cheng–Prusoff $K_i$, and confirm `bca_`/`bcp_`/`bck_`/`bcb_` style panels never bleed across tabs.
6. ***Drosophila* experimental assays (`R/drosophila.R`, `R/app_drosophila.R`):** Check all 5 tabs across `13` `DROSO_EXAMPLES`:
   - *Tab 1:* Lifespan & starvation with `Log-rank`, `Gehan–Breslow–Wilcoxon`, `Tarone–Ware`, `Harrington–Fleming`, Wang–Allison percentile + Boschloo exact test, and Gompertz MLE ($\mu(t)=ae^{bt}$, LRT);
   - *Tab 2:* TriKinetics DAM 5-min sleep scoring, Harrisingh anticipation, actograms, and Sokolove–Bushell $\chi^2$ + Lomb–Scargle periodograms (`dam_ld_dd`: `Control` $\tau \approx 24.0\text{ h}$ vs `Clock_Mutant` $\tau \approx 26.5\text{ h}$, `100%` rhythmicity);
   - *Tab 3:* RING climbing ($A_{50}$), CAFE (evaporation-blank subtraction + 2-choice PI), T-maze PI vs 0, Courtship conditioning (CI, LI, copulation latency), right-censored CCRT;
   - *Tab 4:* Development ($T_{50}$, viability, 1:1 sex ratio), Fecundity AUC, Smurf gut barrier ($S_{50}$);
   - *Tab 5:* Balancer viability, 3-point testcross mapping (`sc - ec - cv`: Sturtevant/Haldane/Kosambi cM, CoC & Interference), plus 4 one-click **4 Graph** presets;
   - Verify dynamic **Methods & what to cite (original sources)** updates, Excel export (`Methods` & `References` sheets), and zero bleed across `drl_`/`drd_`/`drb_`/`drv_`/`drc_`.

### Domain E — Privacy, Security, Packaging & JSS Readiness
- Confirm offline/local execution (`127.0.0.1`), `GPL-3.0` licensing ([LICENSE](../LICENSE)), clean `.plotwise` zip path validation (tested in `test-phase3.R`), and cleaning script injection guards (`test-cleaning.R`).
- Review publication readiness documents ([JSS_OUTLINE.md](JSS_OUTLINE.md), [PUBLICATION_PLAN.md](PUBLICATION_PLAN.md), [DRAFT_REVIEW.md](DRAFT_REVIEW.md), [PRIOR_ART_IDEA.md](PRIOR_ART_IDEA.md)) for the planned CRAN/JSS conversion roadmap.

### Domain F — Transparent Disclosure of Known Limitations & Open Items
Evaluators should explicitly factor in these verified current gaps (not bugs concealed from documentation):
1. **Uncommitted local workspace:** Local changes since `origin/main` (`986b105`) are intentionally uncommitted pending owner approval.
2. **Stale `dist/` binaries:** Installers inside gitignored `dist/` (`0.1.0` from 13 Nov; `0.2.0` from 20 Nov) predate the 21–24 Nov Plot Gallery, Enzyme Kinetics, and *Drosophila* additions — always evaluate directly from source (`app.R`).
3. **Not yet an installable R package:** Currently sourced via `R/*.R`; `NAMESPACE`, roxygen `man/` pages, `inst/CITATION`, and `R CMD check --as-cran` packaging belong to the next JSS preparation phase ([JSS_OUTLINE.md](JSS_OUTLINE.md)).
4. **Placeholder package author:** `DESCRIPTION` currently lists `Plotwise contributors <maintainer@example.org>`; real maintainer identity, ORCID, and affiliation await owner confirmation.
5. **Module reproducible-script scope:** The six standalone specialised modules export Excel workbooks (including `Methods` & `References` sheets) rather than standalone `record.R` R scripts.
6. **Product scope boundaries:** Complete-case handling only (no multiple imputation), English-only UI (using British spelling conventions in UI prose), unsigned Windows binaries & unnotarised macOS builds pending SignPath onboarding (`docs/WINDOWS_SIGNING.md`), and Linux users install R separately.

---

## 4. Test Suite Coverage Index

Total verified baseline (24 Nov 2026, R `4.5.2`): **`20` test files, `181` `test_that` blocks, `4,576` passing assertions (`0` failures, `0` warnings, `0` skips)**.

| Test File | `test_that` Blocks | Primary Coverage |
|---|---:|---|
| [test-app.R](../tests/testthat/test-app.R) | 1 | Smoke check that `app_server` and all server modules exist |
| [test-engine.R](../tests/testthat/test-engine.R) | 34 | Advisor rules, base R / `car` / `survival` / `boot` parity, 4PL, ROC AUC, formatting, SVG/pixel exports, flowchart |
| [test-nested.R](../tests/testthat/test-nested.R) | 17 | Design declaration, unit means, `nlme`/`lme4` parity, paired routing, overrides, SuperPlot, false-positive simulation |
| [test-new-analyses.R](../tests/testthat/test-new-analyses.R) | 9 | 17 added analyses (`anova_dunnett`, `bland_altman`, `icc`, `kendall`, `twoway_rm`, `mcnemar`, `diag_2x2`, `kappa`, `rmst`, `cronbach`, count/ordinal/Cox reg, `roc_compare`) + `combo_parts` |
| [test-dataset.R](../tests/testthat/test-dataset.R) | 7 | Column type detection, role inference, long ↔ wide reshaping, repeated-ID two-way RM routing |
| [test-cleaning.R](../tests/testthat/test-cleaning.R) | 5 | Cell cleaning scan/apply, audit logs, script replay fidelity, Windows/quote safety |
| [test-regression.R](../tests/testthat/test-regression.R) | 6 | Multiple linear & logistic regression parity, separation checks, regression `record.R` replay |
| [test-omics.R](../tests/testthat/test-omics.R) | 6 | Volcano Welch + BH FDR, clustered & correlation heatmaps, gene-list formatting, `record.R` replay |
| [test-record.R](../tests/testthat/test-record.R) | 5 | End-to-end `Rscript` execution checking exact $p$-value & effect-size parity across all `49` registered analyses |
| [test-samplesize.R](../tests/testthat/test-samplesize.R) | 5 | `46` Arifin calculator benchmarks + ANOVA/log-rank/power inversion |
| [test-qpcr.R](../tests/testthat/test-qpcr.R) | 20 | QuantStudio/CFX import & XML repair, efficiency/LOD/LLOQ, geNorm, IRC, NRQ statistics, MIQE 2.0 checklist & plots |
| [test-batch.R](../tests/testthat/test-batch.R) | 12 | `sva::ComBat` & `limma::removeBatchEffect` parity, bridging reference, confounded design guards, PQN |
| [test-psm.R](../tests/testthat/test-psm.R) | 9 | `MatchIt` nearest-neighbour & optimal matching parity, SMD/variance balance, Love plots |
| [test-biochem-plots.R](../tests/testthat/test-biochem-plots.R) | 8 | Bradford/BCA/4PL/A280, kinetics & AIC inhibition, $T_m$, Arrhenius, Debye, `ggplot_build()` editability & zero bleed |
| [test-drosophila.R](../tests/testthat/test-drosophila.R) | 6 | Lifespan/Boschloo/Gompertz, DAM parser + $\chi^2$/Lomb–Scargle, behaviour/dev/Smurf/3-pt mapping, citations, editability & zero bleed |
| [test-plots-gallery.R](../tests/testthat/test-plots-gallery.R) | 6 | Extended plot types, horizontal flip, dual-Y, threshold lines, `plot_script` vanilla replay, Start gallery launcher |
| [test-start-hub.R](../tests/testthat/test-start-hub.R) | 6 | 4-card Start Hub, 6 specialised module launchers, SVG icons, inline column edit helpers, power KPI layout |
| [test-ui-phase1.R](../tests/testthat/test-ui-phase1.R) | 4 | Presets, result headline tiles, inline guidance & override reset server flows |
| [test-phase2.R](../tests/testthat/test-phase2.R) | 6 | Quick Jump (`⌘K`), dynamic add-ons, SVG gallery, selective brackets & UI flows |
| [test-phase3.R](../tests/testthat/test-phase3.R) | 9 | Figure Composer (`compose_figure`), `.plotwise` save/load security, style JSON, `plot_script`, sensitivity & study plans |

> **Execution note:** `test-start-hub.R` relies on helpers loaded by `testthat::test_dir("tests/testthat")`. Invoke filtered runs with `testthat::test_dir("tests/testthat", filter = "start-hub|...")` rather than standalone `test_file()`.

---

## 5. Safe Transfer Checklist (Handover to Another Platform)

When transferring or archiving the project for external evaluation:

- **Include:**
  - All source and configuration files (`app.R`, `DESCRIPTION`, `LICENSE`, `README.md`, `AGENTS.md`, `CLAUDE.md`, `R/`, `inst/`, `tests/`, `tools/`, `.github/`, and updated `docs/`).
  - Keep all uncommitted local changes intact (or stage onto an explicit evaluation branch/archive on the target environment rather than evaluating stale `origin/main` `986b105` alone).
- **Exclude before packaging/uploading:**
  - `docs/IMPLEMENTATION_BRIEF.md` (explicitly marked must stay untracked / local only)
  - `dist/` (large stale 13–20 Nov installers; evaluators should run from source or rebuild cleanly)
  - `desktop/node_modules/` and `desktop/src-tauri/target/` (build caches)
  - `._*`, `.DS_Store`, `.Rhistory`, `.RData`, `Rplots.pdf`, `tests/testthat/Rplots.pdf`, `.claude/`
  - Any private test workbooks in the owner's `~/Downloads/` directory (`HANDOFF.md` Section 2 Rule 4).
