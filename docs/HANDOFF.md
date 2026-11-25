# Plotwise handoff: state of the project and how to continue

**Read this first** in any tool or session (Claude Code, Codex, Cursor, Copilot, a chat app, or a
person). It is the single source of truth for where the project stands. When you stop working,
**update the snapshot (section 1) and append to the progress log (section 10)** so the next
session can pick up without re-reading the history.

Last updated: 25 Nov 2026 (numerical audit: `docs/AUDIT_2026-11-25.md`); earlier: 24 Nov 2026 — prepared for third-party evaluation (`docs/EVALUATION_GUIDE.md`) following addition of the 4-card Start Hub, Visual Plot Gallery (58 graph types), Origin-style Graph Editor controls, Multi-panel Figure Composer, `.plotwise` project archives, Quick Jump (`⌘K`), Enzyme kinetics & protein assays module, and *Drosophila* experimental assays module.

---

## 1. Snapshot

| Item | State |
|---|---|
| Project | Plotwise: free, open-source guided statistics and publication graphs (R/Shiny in a Tauri 2 desktop shell). No AI in the product |
| Version | `0.2.0` (`DESCRIPTION`, `desktop/package.json`, `desktop/src-tauri/Cargo.toml`, `desktop/src-tauri/tauri.conf.json`) |
| Evaluation guide | **[docs/EVALUATION_GUIDE.md](EVALUATION_GUIDE.md)** — setup, rubric, automated checks, coverage index and safe transfer checklist for external reviewers |
| Local path | `/Volumes/ExtremeSSD/Graph_output` (external exFAT drive) |
| Repository | https://github.com/mbsai/plotwise (**private**; the owner will make it public after more testing) |
| Branch | `main`, pushed to `origin/main` at `2791748` (25 Nov 2026: all work up to the Learn lessons committed; `docs/IMPLEMENTATION_BRIEF.md` stays untracked) |
| Codebase & test baseline | `45` R files (`26,839` lines), `49` registered analyses, `58` unique graph types (`69` table-type slots), `6` specialised modules (`power`, `psm`, `qpcr`, `batch`, `biochem`, `drosophila`), `27` main + `10` biochem + `13` *Drosophila* examples, `215` references in `REFS`, `9` `MODULE_REFS` groups, `47` `RULES_OF_THUMB`. Full `testthat::test_dir("tests/testthat")` passed on R 4.5.2 with `181` `test_that` blocks, `4,576` assertions passed, `0` failures/warnings/skips |
| Latest release | **v0.2.0** (published 25 Nov 2026, marked latest): https://github.com/mbsai/plotwise/releases/tag/v0.2.0, tag on `2791748`. Installers built locally (see progress log), with `latest.json` for the in-app updater. Local copies: `/Volumes/ExtremeSSD/plotwise_builds/0.2.0/` |
| CI | GitHub Actions jobs **did not start** on the last run: "recent account payments have failed or your spending limit needs to be increased" (owner to fix billing, or make the repo public for free minutes) |
| Uncommitted files | **Modified:** `DESCRIPTION`, `README.md`, `R/` (`advisor.R`, `analyses.R`, `app_assistant.R`, `app_modules.R`, `app_server.R`, `app_ui.R`, `bootstrap.R`, `dataset.R`, `decision.R`, `doseresponse.R`, `examples.R`, `format.R`, `guidance.R`, `nested.R`, `omics.R`, `plots.R`, `power.R`, `record.R`, `references.R`, `regression.R`, `roc.R`, `survival.R`, `tables.R`, `twoway.R`), `desktop/` (`package.json`, `package-lock.json`, `r/setup.R`, `src-tauri/Cargo.toml`, `src-tauri/Cargo.lock`, `src-tauri/tauri.conf.json`), `docs/` (`DESIGN.md`, `REFERENCES.md`), `inst/www/` (`app.js`, `styles.css`), `tests/testthat/` (`test-dataset.R`, `test-engine.R`, `test-nested.R`, `test-record.R`, `test-regression.R`), `tools/build_references.R`. **Untracked:** `AGENTS.md`, `CLAUDE.md`, `R/` (`agreement.R`, `app_biochem.R`, `app_drosophila.R`, `biochem.R`, `categorical_ext.R`, `composer.R`, `drosophila.R`, `plot_code.R`, `plots_gallery.R`, `project.R`, `quick_jump.R`, `sensitivity.R`), `docs/` (`DRAFT_REVIEW.md`, `EVALUATION_GUIDE.md`, `HANDOFF.md`, `JSS_OUTLINE.md`, `PRIOR_ART_IDEA.md`, `PUBLICATION_PLAN.md`; `docs/IMPLEMENTATION_BRIEF.md` **must stay untracked**), `tests/testthat/` (`test-biochem-plots.R`, `test-drosophila.R`, `test-new-analyses.R`, `test-phase2.R`, `test-phase3.R`, `test-plots-gallery.R`, `test-start-hub.R`, `test-ui-phase1.R`) |
| Current focus | Handover for independent **third-party evaluation** (`docs/EVALUATION_GUIDE.md`) and preparation for **Journal of Statistical Software** (JSS) submission. Next engineering step: turn the engine into an installable R package (`NAMESPACE`, `man/`, `R CMD check --as-cran`) when the owner gives the go-ahead |

---

## 2. Working rules (follow these exactly)

1. **Do not commit, push or tag until the owner says so.** Build, test and report; the owner
   tries changes in the app first and then asks for a commit. Never push or tag a release without
   being asked.
2. **No AI in the product.** All guidance comes from explicit rules in code with a cited source.
3. **Check every citation against its source** (PubMed, Crossref, the journal or CRAN page).
   Never write a DOI, page number or year from memory. Label Plotwise conventions as conventions.
4. **User data stays private and local.** The owner has tested with a clinical PTCA case file,
   a Bio-Rad CFX qPCR export and seven metabolomics batch files (in `~/Downloads`). Never copy
   them into the repository, never send them to any online service, and report only aggregates
   or patterns, never row-level values. Delete scratch copies afterwards.
5. **`DESCRIPTION` has a placeholder author and email** (`Plotwise contributors`,
   `maintainer@example.org`). Ask the owner for the real details; do not invent them.
6. **`docs/IMPLEMENTATION_BRIEF.md` stays untracked.**
7. **exFAT drive:** macOS creates `._*` files. Before tests or commits run
   `find . -name '._*' -not -path './desktop/node_modules/*' -delete`. Build Rust/Tauri with
   `CARGO_TARGET_DIR` on the internal disk (the `desktop/scripts/run-tauri.mjs` wrapper does this).
8. **Engine stays free of Shiny** and covered by unit tests; new features are checked against an
   established R implementation in the tests.
9. **New dependencies need a reason**; prefer packages that ship with R. Keep
   `DESCRIPTION`, `desktop/r/setup.R` (`PKGS`) and the README install list in sync.
10. Update `README.md` and `docs/DESIGN.md` when behaviour changes; regenerate
    `docs/REFERENCES.md` with `Rscript tools/build_references.R` after editing `R/references.R`.
11. Commit messages end with a co-author line for the AI tool used (Claude Code uses
    `Co-Authored-By: Claude Opus 5.5 <noreply@anthropic.com>`).
12. Making the repository public, adding secrets, paying for services and applying to
    SignPath are the **owner's** actions. Ask before anything outward-facing.
13. Writing style for user-facing text and docs: plain, short sentences; British spelling is
    used in the app ("colour", "normalise").

---

## 3. How to run, test and build

```bash
# run the app (development); needs R >= 4.5 and the packages in DESCRIPTION
Rscript -e "shiny::runApp('app.R', launch.browser = TRUE)"

# verify desktop/required package list without modifying user R libraries
Rscript desktop/r/setup.R --lib=/tmp/plotwise_check --check-only

# all unit tests (about 4.5-5 minutes); each test file sources ../../R
Rscript -e "testthat::test_dir('tests/testthat', reporter = 'progress', stop_on_failure = TRUE)"

# note: test-start-hub.R relies on helpers sourced by test_dir(); run filtered suites via test_dir:
Rscript -e "testthat::test_dir('tests/testthat', filter = 'drosophila|start-hub', reporter = 'progress')"

# CI smoke check starting the desktop launcher cleanly on a local port
Rscript tools/ci_launch_test.R <private_lib_dir>

# desktop shell type-check (Rust); keep the target dir off the exFAT drive
cd desktop/src-tauri && CARGO_TARGET_DIR=$TMPDIR/plotwise-target cargo check

# desktop build (installers); wrapper cleans ._ files and sets CARGO_TARGET_DIR on macOS
cd desktop && node scripts/run-tauri.mjs build
```

- Local machine: macOS, R 4.5.2. Full suite passed on 24 Nov 2026 (`181` `test_that` blocks,
  `4,576` assertions passed, `0` failures, `0` warnings, `0` skips across `20` test files,
  including `test-app.R`, `test-new-analyses.R`, `test-record.R` script re-execution for all `49`
  analyses, `test-plots-gallery.R`, `test-biochem-plots.R`, `test-drosophila.R`, and
  `test-start-hub.R`).
- CI: `.github/workflows/build.yml` (R setup + tests on Windows/Linux/macOS, installers on
  tags, draft release with `latest.json`), `.github/workflows/r-compat.yml` (R oldrel/release
  matrix, weekly).
- Release process: bump the version in `DESCRIPTION`, `desktop/package.json`,
  `desktop/package-lock.json`, `desktop/src-tauri/Cargo.toml`, `desktop/src-tauri/tauri.conf.json`;
  commit; tag `vX.Y.Z`; push the tag; CI drafts the release; publish it as a normal (not
  pre-release) release so the in-app update check and `releases/latest` find it.

---

## 4. Repository map

- `R/` (`45` files, `26,839` lines — pure-R engine + Shiny UI):
  - **tables & data:** `tables.R`, `dataset.R` (data assistant, reshaping), `cleaning.R`
    (janitor-based cleaning, `lubridate` date parsing + script), `distribution.R`, `combine.R`
    (multi-file runs), `examples.R` (`27` built-in datasets + provenance metadata);
  - **guidance:** `advisor.R` (`TESTS` registry of `49` analyses, `GOALS`, `advise()`,
    `TEST_COMBO_WHY`, data-aware `combo_parts()`), `guidance.R` (next steps, glossary),
    `decision.R` (Learn-page decision map/flowchart), `quick_jump.R` (Quick Jump `⌘K` catalogue &
    test templates);
  - **analyses:** `analyses.R` (`run_analysis()`), `agreement.R` (Bland-Altman, ICC, Cohen's
    kappa, Cronbach's alpha), `categorical_ext.R` (McNemar mid-p, GOF, Cochran-Armitage trend,
    2×2 diagnostics), `twoway.R` (two-way ANOVA + two-way RM/mixed ANOVA), `survival.R` (KM,
    log-rank, Peto-Peto, RMST, reverse KM), `doseresponse.R`, `roc.R` (single ROC + paired DeLong
    comparison), `regression.R` (linear, logistic, Cox, Poisson, neg-bin, ordinal), `bootstrap.R`,
    `omics.R` (volcano, heatmaps), `nested.R` (experimental units, `nlme`, override),
    `sensitivity.R` (natural robustness comparators & session multiplicity log);
  - **graphs, code export & composition:** `plots.R` (`GRAPH_TYPES` = `58` unique plot choices
    across `69` table-type slots, `default_spec()`, `build_plot()`, `save_plot()`, patterns,
    SuperPlot, axis break), `plots_gallery.R` (Visual Plot Gallery & extended geoms: ridgeline,
    beeswarm, lollipop, ECDF, dumbbell, waterfall, 2D density, LOESS, area, spectrum/peak,
    dual-Y, threshold line, curve fit, grouped heatmap, balloon, mosaic, parallel, radar),
    `plot_code.R` (standalone reproducible `ggplot2` script exporter), `composer.R` (`patchwork`
    multi-panel Figure Composer + external raster uploads via `png`/`jpeg`/`tiff`/`magick`);
  - **record & projects:** `record.R` (`analysis_record()`: R script, rule trail, versions,
    SAMPL methods), `project.R` (`.plotwise` zip archives & reusable style JSON themes);
  - **specialised modules:** `power.R` (sample size), `qpcr.R` (MIQE 2.0), `batch.R` (ComBat /
    LM / reference bridging), `psm.R` (nearest & optimal matching), `biochem.R` (protein assays,
    enzyme kinetics & inhibition, thermal $T_m$, Arrhenius, DLS Debye), `drosophila.R` (lifespan
    & Gompertz, DAM circadian, climbing/CAFE/T-maze/courtship/CCRT, dev/fecundity/Smurf, genetics);
  - **other:** `format.R` (number/p formatting), `references.R` (`215` `REFS`, `9` `MODULE_REFS`
    groups, `47` `RULES_OF_THUMB`), `logging.R`;
  - **UI:** `app_ui.R` (4-card Start Hub, Quick Jump, Graph/Figure UI), `app_server.R`,
    `app_modules.R` (shared `module_style_ui/server` + Power/PSM/qPCR/Batch), `app_biochem.R`,
    `app_drosophila.R`, `app_design.R` (design declaration), `app_assistant.R`, `run_app.R`.
- `tests/testthat/` (`20` test files + fixtures): `test-app.R`, `test-batch.R`,
  `test-biochem-plots.R`, `test-cleaning.R`, `test-dataset.R`, `test-drosophila.R`,
  `test-engine.R`, `test-nested.R`, `test-new-analyses.R`, `test-omics.R`, `test-phase2.R`,
  `test-phase3.R`, `test-plots-gallery.R`, `test-psm.R`, `test-qpcr.R`, `test-record.R`,
  `test-regression.R`, `test-samplesize.R`, `test-start-hub.R`, `test-ui-phase1.R`.
- `desktop/`: `r/setup.R` (package check/install), `r/launch.R`; `src-tauri/` (Rust shell:
  `src/main.rs`, `src/update.rs` daily signed update check; `tauri.conf.json` holds the updater
  public key); `scripts/run-tauri.mjs`.
- `docs/`: `DESIGN.md`, `DESKTOP.md`, `EVALUATION_GUIDE.md`, `REFERENCES.md` (generated),
  `WINDOWS_SIGNING.md`, `PUBLICATION_PLAN.md`, `JSS_OUTLINE.md`, `DRAFT_REVIEW.md`,
  `PRIOR_ART_IDEA.md`, this file; `IMPLEMENTATION_BRIEF.md` (untracked).
- `tools/`: `build_references.R`, `ci_launch_test.R`, `make_latest_json.py`.

---

## 5. What Plotwise does (short; full description in `docs/PUBLICATION_PLAN.md` section 3)

- **4-card Start Hub & Guidance:** Start page offers four clear entry points (**Your data**,
  **Find a test**, **Start from a plot**, **Pick a layout**) plus **Quick Jump (`⌘K`)** and six
  specialised modules. The rule-based advisor recommends an **analysis bundle** across `49`
  registered analyses with reasons, traffic-light assumption checks, sensitivity comparators &
  multiplicity tracking, alternatives, plain-language results, report sentence, methods paragraph
  and cited references.
- **Graphs & Figure Composer without code:** `58` unique graph choices (`69` table-type slots),
  Origin-style controls (inside-frame legends, box border thickness, text annotations, dual-Y
  overlay, pLDDT-style threshold segment colouring, per-series linetypes, significant-bar
  highlight + trend overlay, X ↔ Y flip, paired `ba_mean`, proportional numeric `rm_numeric_x`),
  brackets from the analysis, patterns for greyscale, broken axis, export PNG/TIFF/PDF/SVG at
  150–1200 dpi at export size, standalone `ggplot2` R script export (`R/plot_code.R`), and a
  **5 Figure** multi-panel Composer combining pinned graphs and uploaded raster images.
- **Correctness:** experimental unit declared for Column/Grouped/XY/Multivariable/Dataset tables
  (Nested by construction; not asked for Contingency/Survival); unit-level analysis by default;
  random-intercept mixed model (`nlme`); typed, recorded override; SuperPlot.
- **Reproducible record & Persistence:** R script reproducing every registered analysis exactly
  (tested for all `49` tests in `test-record.R`), rule trail, versions, SAMPL methods, plus
  `.plotwise` zip archives (`R/project.R`) saving data, graph specs and style JSON themes.
- **Specialised Modules:**
  - Sample size & power (`46` cases match Wan Nor Arifin's calculator);
  - qPCR (`MIQE 2.0`, no `2^-ΔΔCq` shortcut);
  - Batch correction (base-R ComBat matching `sva`, LM matching `limma`, bridging reference);
  - Propensity score matching (matching `MatchIt`);
  - Enzyme kinetics & protein assays (`biochem.R`: Bradford/BCA/A280, Recovery QC, Progress
    tangents, 8 kinetics views + Cheng–Prusoff, $T_m$ derivative, Arrhenius $E_a$, DLS Debye);
  - *Drosophila* experimental assays (`drosophila.R`: lifespan + Wang–Allison Boschloo + Gompertz,
    TriKinetics DAM sleep + Sokolove–Bushell / Lomb–Scargle periodograms, RING climbing, CAFE,
    T-maze, courtship/CCRT, development/fecundity/Smurf, crosses/3-pt mapping + 33 verified
    primary citations).
  Modules export Excel workbooks (including `Methods` & `References` sheets), not the `record.R`
  reproducible script.
- **Desktop:** installers for Windows/macOS/Linux; finds or installs R ≥ 4.5; private package
  library; local only (`127.0.0.1`); no telemetry; signed in-app updates.

Known gaps & open items: not yet converted to an installable R package (`NAMESPACE`, `man/`,
`R CMD check --as-cran`) for CRAN/JSS; local `dist/` installers are stale (20 Nov, predating
21–24 Nov changes); `DESCRIPTION` still carries placeholder author/email; standalone modules export
Excel/methods reports rather than `record.R` scripts; English only; Windows installers not yet
SignPath-signed and macOS not notarised; Linux users install R separately; complete-case only (no
multiple imputation).

---

## 6. Decisions already made (with dates)

- 17 Nov 2026: mixed model with `nlme` (cross-checked with `lme4` + `pbkrtest` in tests); raw
  sub-sample tests allowed only with a typed, recorded reason; unit means are the default.
- 17-18 Nov: data assistant scope expanded across multi-model regressions in `regression.R` (linear, logistic, ordinal, Poisson, negative-binomial, multivariable Cox); complete cases with missing data reported; reference level guessed and editable.
- 18 Nov: Windows signing via the free **SignPath Foundation** programme (not started; owner
  will apply after making the repo public). See `docs/WINDOWS_SIGNING.md`.
- 18 Nov: in-app updates via the Tauri updater plugin; private key at
  `~/.tauri/plotwise-updater.key` on the owner's Mac (**never commit it; owner to back it up**);
  GitHub secret `TAURI_SIGNING_PRIVATE_KEY` is set. Windows ships the NSIS `setup.exe` only.
- 18 Nov: v0.1.2 published from the first CI build's artifacts (owner approved).
- 18 Nov: publication target = **Journal of Statistical Software** (JSS). PLOS Computational
  Biology (Software) is the fallback. The user study moves to a separate paper.
- 19 Nov: IDEA (Miller et al. 2026) identified as overlapping prior art; claims adjusted
  (`docs/PRIOR_ART_IDEA.md`).
- 20-21 Nov: Start page restructured to a 4-card hub featuring the Visual Plot Gallery (**Start from a plot**); Origin-style Graph Editor controls and external raster upload support in **5 Figure** Composer added with zero new hard runtime dependencies (`png`/`jpeg`/`tiff`/`magick` optional).
- 21-24 Nov: Standalone **Enzyme kinetics & protein assays** and ***Drosophila* experimental assays** modules added, each using isolated `module_style_ui/server` namespaces so editing a plot on one sub-tab never bleeds into another, and surfacing primary methodological citations on-screen and in Excel exports.

---

## 7. Work streams and next steps

### A. Publication (current focus)
Documents, in reading order:
1. `docs/JSS_OUTLINE.md`: verified JSS requirements, engineering work, evidence, section-by-section
   outline mapped to the owner's draft, order of work, open decisions.
2. `docs/DRAFT_REVIEW.md`: review of the owner's first draft (accuracy, corrections, analysis
   bundles table, missing points). The draft itself is with the owner (not in the repo).
3. `docs/PRIOR_ART_IDEA.md`: closest prior art and how to position against it.
4. `docs/PUBLICATION_PLAN.md`: full software description, the need, evidence plan, journal
   table, verified references.

Next steps, in order (from `docs/JSS_OUTLINE.md` section 5). **Start step 1 only when the
owner says so.**
1. Convert to an installable R package: `NAMESPACE` (roxygen2), `man/`, `inst/CITATION`,
   small exported API, S3 classes with print/summary/plot, help pages with examples,
   `R CMD check --as-cran` clean in CI.
2. `replication.R` that rebuilds every figure, table and number (< 1 hour, seeded,
   `sessionInfo()`), including the validation table against reference packages.
3. Related-software comparison (Prism, JASP, jamovi, InVivoStat, R Commander,
   PlotsOfData/SuperPlotsOfData, BoxPlotR, esquisse, ggplotgui, IDEA); only mark checked
   features, cite documentation versions.
4. Rewrite the draft in the JSS Rnw template using the outline.
5. Compact simulation; graph gallery; screenshots.
6. CRAN submission; clean release (e.g. 0.2.0) from one commit; Zenodo DOI.
7. Internal review against the JSS style guide; submit.

### B. Software
- Rebuild a release with the Linux CFX fix once CI billing works.
- Roadmap candidates: saved projects; two-way repeated-measures model; multivariable Cox;
  missing-data guidance; translations.

### C. Distribution
- Owner: fix GitHub Actions billing; make repo public; enable 2FA; apply to SignPath; add
  `SIGNPATH_API_TOKEN` and `SIGNPATH_ORGANIZATION_ID` secrets. The workflow already signs when
  they exist.

---

## 8. Open questions for the owner
- Real author name, email, ORCID, affiliation (for `DESCRIPTION`, `inst/CITATION`, the paper).
- Final software name (README still says "working name").
- Exported API names; CRAN before JSS (recommended); should the desktop app load the installed
  package or keep sourcing files?
- Whether IDEA's code is public (no availability statement found in the article).
- Where the user study will be published, and ethics approval.

---

## 9. Notes for specific tools
- **Claude Code** also has project memory at
  `~/.claude/projects/-Volumes-ExtremeSSD-Graph-output/memory/` (commit-after-confirmation rule,
  unit-aware roadmap). This file supersedes it where they differ.
- **Other agents** (Codex, Cursor, Copilot, Gemini, etc.) read `AGENTS.md` at the repo root,
  which points here.
- **Chat-only tools** without file access: paste this file plus whichever doc in section 7 is
  relevant.
- If you work from a **fresh clone** elsewhere, note the uncommitted docs in section 1 exist only
  on the owner's drive until committed and pushed.

---

## 10. Progress log (append newest at the bottom; keep entries short)

Template:
```
### YYYY-MM-DD — <tool/platform> — <who>
- Did: ...
- Changed files: ...
- Tests: <passed/failed/not run> (command)
- Committed: <yes: hash / no>
- Next: ...
- Questions for the owner: ...
```

### 2026-11-13 to 2026-11-18 — Claude Code (desktop app)
- Built v0.1 to v0.1.2: engine, advisor, 8 table types, graphs and editing panels, units and
  mixed model, analysis record, data assistant, cleaning, regression, volcano/heatmaps,
  modules (sample size, qPCR, batch, PSM), desktop shell with installers and signed updates.
- Committed and pushed up to `986b105`; v0.1.2 released.

### 2026-11-18 to 2026-11-19 — Claude Code (desktop app)
- Did: publication planning; reviewed the owner's draft; JSS chosen; JSS requirements verified;
  IDEA prior art analysed; this handoff written.
- Changed files: `docs/PUBLICATION_PLAN.md`, `docs/JSS_OUTLINE.md`, `docs/DRAFT_REVIEW.md`,
  `docs/PRIOR_ART_IDEA.md`, `docs/HANDOFF.md`, `AGENTS.md`, `CLAUDE.md`.
- Tests: no code changed since the last full test run (passed).
- Committed: no (awaiting the owner).
- Next: wait for the owner's go-ahead on the R package conversion (section 7A step 1).

### 2026-11-19 — Antigravity — Advisor audit & upgrades
- Did: fixed RM-ANOVA additive residuals, Peto-Peto weighted log-rank labelling (`survdiff(rho = 1)`), simple linear regression residual/spread checks, two-way ANOVA residual skewness & log verification, multi-category outcome guard + ordinal warning in data assistant, bootstrap duplicate-independence & zero-SD guards, and volcano narrow-range positive warning. Applied JSS best-practice upgrades (unconditional Greenhouse-Geisser RM-ANOVA, pooled 3+ group ANOVA residuals, `n >= 50` CLT rule, Welch's ANOVA default, Cochran 1954 & 2×2 rules, no data-driven PH test switching, mixed-model default for partially crossed nested data, 10% missingness warning, apparent AUC/PCA/volcano caveats), added 31 verified academic references, updated Learn/Data UI & docs, and synced `R/decision.R` with `R/advisor.R`.
- Changed files: `R/advisor.R`, `R/analyses.R`, `R/app_server.R`, `R/app_ui.R`, `R/bootstrap.R`, `R/dataset.R`, `R/decision.R`, `R/guidance.R`, `R/omics.R`, `R/record.R`, `R/references.R`, `R/regression.R`, `R/survival.R`, `R/twoway.R`, `tools/build_references.R`, `README.md`, `docs/DESIGN.md`, `docs/REFERENCES.md`, `docs/HANDOFF.md`, `tests/testthat/test-engine.R`, `tests/testthat/test-nested.R`, `tests/testthat/test-dataset.R`, `tests/testthat/test-regression.R`.
- Tests: passed — 126 `test_that` blocks, 1,505 expectations across all 12 files (`Rscript -e "testthat::test_dir('tests/testthat', reporter = 'summary', stop_on_failure = TRUE)"`).
- Committed: no (awaiting the owner's review).
- Next: review changes in the app (`Rscript -e "shiny::runApp('app.R', launch.browser = TRUE)"`); update `docs/DRAFT_REVIEW.md` / `docs/JSS_OUTLINE.md` wording where needed when drafting the JSS paper; proceed with R package conversion when ready.

### 2026-11-19 — Antigravity — Extended general analyses (Part 1) & visible combination explanations (Part 2)
- Did: added 17 new registered analyses (expanding `TESTS` from 32 to 49 with zero new CRAN dependencies): `anova_dunnett`, `bland_altman`, `icc`, `kendall`, `twoway_rm` (complete Greenhouse-Geisser via `rstatix` + incomplete REML mixed model via `nlme`), `mcnemar` (mid-p primary), `goodness_of_fit` (exact binomial 1×2 + chi-square/Monte Carlo 1×3+), `cochran_armitage`, `diag_2x2` (sensitivity, specificity, PPV, NPV, Wilson CIs, Simel LR+/LR−, Youden's J), `cohens_kappa` (unweighted/linear/quadratic + Fleiss-Cohen-Everitt SEs), `rmst`, `cronbach_alpha` (Feldt CI + item-drop diagnostics), `multi_cox`, `poisson_reg` (Cameron-Trivedi overdispersion check), `negbin_reg`, `ordinal_reg` (`MASS::polr` proportional odds + threshold-slope check), and `roc_compare` (paired DeLong's test). Added 5 real R-shipped examples (`chick_mixed`, `esoph_trend`, `lung_cox`, `quine_count`, `housing_ord`), 5 graph types (`bland_altman`, `rm_spaghetti`, `prop_ci`, `rmst`, `roc_compare`), 23 primary-source-verified citations in `R/references.R`, updated `DTREE`, data assistant routing, Step 1 option controls, and standalone `R/record.R` script templates. Implemented Part 2: expanded `TEST_COMBO_WHY`, added data-aware `combo_parts(test, tbl)`, updated labels (`rm_anova`, `friedman`, `twoway_log`), and surfaced structured `.pw-combo-why` breakdowns directly across Step 2, Step 3, Results, and the Learn Decision Map.
- Changed files: `R/agreement.R` (new), `R/categorical_ext.R` (new), `R/advisor.R`, `R/analyses.R`, `R/app_assistant.R`, `R/app_server.R`, `R/app_ui.R`, `R/dataset.R`, `R/decision.R`, `R/examples.R`, `R/format.R`, `R/guidance.R`, `R/nested.R`, `R/plots.R`, `R/record.R`, `R/references.R`, `R/regression.R`, `R/roc.R`, `R/survival.R`, `R/tables.R`, `R/twoway.R`, `inst/www/styles.css`, `README.md`, `docs/DESIGN.md`, `docs/REFERENCES.md`, `docs/HANDOFF.md`, `tests/testthat/test-engine.R`, `tests/testthat/test-dataset.R`, `tests/testthat/test-record.R`, `tests/testthat/test-new-analyses.R` (new).
- Tests: passed — 136 `test_that` blocks, 1,931 assertions passed, 0 failures, 0 warnings, 0 skips across all 13 files (`Rscript -e 'r <- testthat::test_dir("tests/testthat", reporter = "progress", stop_on_failure = TRUE)'`).
- Committed: no (awaiting the owner's review).
- Next: review the 17 new analyses and visible combination explanations in the Shiny UI, then commit when ready.

### 2026-11-20 to 2026-11-21 — Antigravity — 4-card Start Hub, Visual Plot Gallery, Origin Controls & Persistence
- Did: restructured the Start page to 4 cards (`Your data`, `Find a test`, `Start from a plot`, `Pick a layout`), added Quick Jump (`⌘K`), added Visual Plot Gallery (`58` unique plot types across `69` slots) & Origin-style Graph Editor controls (`axis_flip`, inside-frame legends, box border thickness, text annotations, dual-Y, threshold line colouring, per-series linetypes, significant-bar highlight + trend overlay), added standalone `ggplot2` script export, `.plotwise` zip archives & style JSON themes, **5 Figure** multi-panel Composer with uploaded raster image panels, and sensitivity/multiplicity robustness checks.
- Changed files: `DESCRIPTION`, `R/app_ui.R`, `R/app_server.R`, `R/plots.R`, `R/plots_gallery.R` (new), `R/plot_code.R` (new), `R/composer.R` (new), `R/project.R` (new), `R/quick_jump.R` (new), `R/sensitivity.R` (new), `R/examples.R`, `inst/www/app.js`, `inst/www/styles.css`, `tests/testthat/test-ui-phase1.R` (new), `tests/testthat/test-phase2.R` (new), `tests/testthat/test-phase3.R` (new), `tests/testthat/test-plots-gallery.R` (new), `tests/testthat/test-start-hub.R` (new).
- Tests: passed (`testthat::test_dir("tests/testthat")` + live browser checks on `http://127.0.0.1:4243`).
- Committed: no (awaiting the owner's review; local `0.2.0` test installers placed in gitignored `dist/` on 20 Nov prior to 21–24 Nov additions).
- Next: superseded by 24 Nov work below.

### 2026-11-21 to 2026-11-24 — Antigravity — Enzyme Kinetics & Drosophila Modules + Repeated-Measures Enhancements
- Did: added paired `ba_mean` trendline and `rm_numeric_x` proportional numeric time spacing in `R/plots.R`; added and redesigned **Enzyme kinetics & protein assays** (`R/biochem.R`, `R/app_biochem.R`: Bradford/BCA/Lowry/A280 + Recovery QC, substrate progress tangents, 8 kinetics/inhibition views + Cheng–Prusoff $K_i$, thermal $T_m$ derivative, Arrhenius $E_a$, DLS Debye) with isolated `bca_`/`bcp_`/`bck_`/`bcb_` style panels; added 5-tab ***Drosophila* experimental assays** module (`R/drosophila.R`, `R/app_drosophila.R`: lifespan + Wang–Allison Boschloo + Gompertz MLE, TriKinetics DAM 5-min sleep + Sokolove–Bushell / Lomb–Scargle periodograms, RING climbing $A_{50}$, CAFE, T-maze, courtship/CCRT, development $T_{50}$/fecundity/Smurf $S_{50}$, crosses/3-point mapping + 4 **4 Graph** presets) backed by `33` verified primary citations (`R/references.R`, `docs/REFERENCES.md`) and zero new CRAN dependencies.
- Changed files: `R/biochem.R` (new), `R/app_biochem.R` (new), `R/drosophila.R` (new), `R/app_drosophila.R` (new), `R/app_modules.R`, `R/app_ui.R`, `R/app_server.R`, `R/quick_jump.R`, `R/plots.R`, `R/twoway.R`, `R/project.R`, `R/references.R`, `docs/REFERENCES.md`, `tests/testthat/test-biochem-plots.R` (new), `tests/testthat/test-drosophila.R` (new), `tests/testthat/test-start-hub.R`.
- Tests: passed — full `testthat::test_dir("tests/testthat")` -> `PASS=4576, FAIL=0, WARN=0, SKIP=0` (`181` `test_that` blocks across `20` files) plus live browser QA on port `4243`.
- Committed: no (awaiting the owner's review).
- Next: third-party evaluation handoff (see entry below).

### 2026-11-24 — Antigravity — Third-party evaluation handoff preparation
- Did: synced `DESCRIPTION` (`jsonlite`, `htmlwidgets`, `lubridate` in `Imports`; `png`, `jpeg`, `tiff`, `magick` in `Suggests`), `desktop/r/setup.R` (`PKGS`), `README.md`, `docs/DESIGN.md`, and `docs/HANDOFF.md`; created `docs/EVALUATION_GUIDE.md` covering setup, automated checks, 6-domain audit rubric, 20-file test index and safe transfer checklist; cleaned stray `Rplots.pdf` and `._*` AppleDouble files.
- Changed files: `DESCRIPTION`, `desktop/r/setup.R`, `README.md`, `docs/DESIGN.md`, `docs/HANDOFF.md`, `docs/EVALUATION_GUIDE.md` (new).
- Tests: see latest verification output from `desktop/r/setup.R --check-only`, `tools/build_references.R`, and `testthat::test_dir` following cleanup (note: no `R/*.R` files changed after the full `4,576`-assertion suite run).
- Committed: no (awaiting owner instruction).
- Next: hand over repository to third-party platform for independent evaluation using `docs/EVALUATION_GUIDE.md`, then gather feedback before committing/R package conversion.

### 2026-11-25 — Claude Code (desktop app) — Independent numerical audit
- Did: re-computed 48 of 49 analyses (166 comparisons) and the enzyme-kinetics and *Drosophila* modules against established R packages and textbook formulas; ran the full suite (181 blocks, 4,576 checks, 0 failures). Report: `docs/AUDIT_2026-11-25.md`; scripts: `tools/audit/`.
- Found: (1) chi-square periodogram inflated by a factor of P, so pure noise is always "rhythmic" (serious); (2) "Boschloo" test always returns Fisher's p; (3) advisor routes normal data with unequal SDs to Kruskal-Wallis (pooled unscaled residuals); (4) Dunnett uses the `dunnettx` approximation; (5)–(7) reporting issues (DAM coarse-bin methods text, unflagged S50 extrapolation, volcano geometric vs arithmetic means, kappa SE label, cross "Total" RF label, NaN Welch with zero variance).
- Changed files: `docs/AUDIT_2026-11-25.md` (new), `tools/audit/` (new), `docs/HANDOFF.md`. No `R/` code changed.
- Tests: passed (`testthat::test_dir("tests/testthat")`).
- Committed: no.
- Next: fix findings 1–4 (with tests against `Exact`, noise calibration, `multcomp`), then the reporting points, when the owner agrees.

### 2026-11-25 — Claude Code (desktop app) — Fixes for audit findings 1–4
- Did: fixed the chi-square periodogram formula (Sokolove & Bushell 1978), the Boschloo exact test (now equals `Exact`; Fisher fallback above 500 flies is labelled), the advisor's handling of unequal spreads for 3+ groups (Welch instead of Kruskal-Wallis when each group is normal on its own), and Dunnett (exact `mvt` via new `pw_dunnett()`, also in qPCR and exported scripts). Learn-page decision-map help updated. Details: `docs/AUDIT_2026-11-25.md` (Status section).
- Changed files: `R/drosophila.R`, `R/advisor.R`, `R/analyses.R`, `R/qpcr.R`, `R/record.R`, `R/decision.R`, `tests/testthat/test-drosophila.R`, `tests/testthat/test-new-analyses.R`, `tests/testthat/test-engine.R`, `docs/AUDIT_2026-11-25.md`, `docs/HANDOFF.md`.
- Tests: passed — 182 blocks, 4,601 checks, 0 failures/warnings (`testthat::test_dir("tests/testthat")`); independent audit re-run: Dunnett now matches `multcomp`.
- Committed: no (owner to try in the app first).
- Next: reporting findings 5–7 (DAM coarse-bin methods text, S50 extrapolation flag, volcano geometric means, kappa SE label, cross "Total" label, zero-variance Welch NaN).

### 2026-11-25 — Claude Code (desktop app) — Fixes for audit reporting findings 5–7
- Did: DAM methods text/header now state the sleep rule actually used (warning for coarse bins); A50/S50 `Note` column flags extrapolation; volcano shows geometric means with log2; kappa shows both SEs; cross row "Sum of intervals"; Drosophila group tests explain zero spread instead of NaN; development example has vial-to-vial variation.
- Changed files: `R/drosophila.R`, `R/app_drosophila.R`, `R/omics.R`, `R/agreement.R`, `R/record.R`, `tests/testthat/test-drosophila.R`, `tests/testthat/test-new-analyses.R`, `docs/AUDIT_2026-11-25.md`, `docs/HANDOFF.md`.
- Tests: passed — 184 blocks, 4,622 checks, 0 failures/warnings.
- Committed: no (owner to try in the app first).
- Next: owner review in the app; then commit when asked.

### 2026-11-25 — Claude Code (desktop app) — Learn page: lessons and horizontal flowchart
- Did: reorganised Learn into five tabs (Lessons, Which analysis?, Key ideas, Rules & conventions, Books & papers); added nine interactive lessons (`R/learn.R` content + demos, `R/app_learn.R` UI/server) with simulations, common mistakes, "How Plotwise helps", quizzes with a progress bar, "Try it" links and sources; flowchart now runs left to right with a "Show branch" selector (`dt_flow_svg(clickable, scale, root)`, `dt_flow_branches()`); 5 new references verified via Crossref (weissgerber2015, wasserstein2016, halsey2015, cumming2014, button2013).
- Changed files: `R/learn.R` (new), `R/app_learn.R` (new), `R/app_ui.R`, `R/app_server.R`, `R/decision.R`, `R/references.R`, `inst/www/styles.css`, `README.md`, `tests/testthat/test-learn.R` (new), `tests/testthat/test-engine.R` (flowchart test now checks the horizontal layout), `tools/build_references.R`, `docs/REFERENCES.md`, `docs/HANDOFF.md`.
- Tests: full suite passed (189 blocks, 4,812 checks, 0 failures/warnings), including after the final quiz-observer fix. Checked in the browser at 1280 px: all tabs, lesson demos, quiz feedback/progress, horizontal flowchart and branch focus; no server errors.
- Committed: no.
- Also: `tools/build_references.R` now lists lesson sources; `docs/REFERENCES.md` regenerated.
- Next: owner review in the app.

### 2026-11-25 — Claude Code (desktop app) — Commit, push and local 0.2.0 builds
- Did: committed everything (except `docs/IMPLEMENTATION_BRIEF.md`) as `2791748` and pushed to `origin/main`. GitHub Actions still cannot run (billing: "recent account payments have failed or your spending limit needs to be increased"), so installers were built locally with update signatures from `~/.tauri/plotwise-updater.key`:
  - macOS universal `.dmg` + `Plotwise.app.tar.gz(.sig)`: `node scripts/run-tauri.mjs build --target universal-apple-darwin`;
  - Linux `.deb`, `.rpm`, `.AppImage(.sig)`: Docker image `plotwise-linux-builder:u22` (amd64) with cache volume `plotwise-linux-cache`, source fed by `git archive HEAD`;
  - Windows NSIS `setup.exe(.sig)`: `--runner cargo-xwin --target x86_64-pc-windows-msvc --bundles nsis`; Homebrew `makensis` 3.13 crashes (std::bad_alloc in StrFunc.nsh), so the generated `installer.nsi` was compiled with NSIS 3.09 in `ubuntu:24.04` (Ubuntu 22.04's 3.08 lacks `Win\RestartManager.nsh`), mounting the same paths; then `tauri signer sign`.
  - Output: `/Volumes/ExtremeSSD/plotwise_builds/0.2.0/{macos,linux,windows}` (outside the repo). All bundles contain the 47 R files.
- Released: owner approved; v0.2.0 published with all 10 files (installers, update signatures, `latest.json`). Still not done: Windows installer not run on a Windows machine; none are code-signed/notarised; the update check works only once the repo is public.
- Committed: `2791748` (this log entry and the snapshot line are uncommitted).

### 2026-11-25 — Claude Code (desktop app) — User feedback: qPCR import, Drosophila metabolism and neurological assays
- qPCR: a Bio-Rad CFX file with the gene typed as Sample, the sample as Biological Set Name and an empty Target column was dropped entirely ("nothing detected"). `qpcr_standardise()` now recognises that layout, reads genes from Sample, samples from Biological Set Name and groups from the sample name minus a separated replicate number (`qpcr_group_from_names()`: `E6_Parent_2` -> `E6_Parent`; `WT1`/`E6` left alone), and reports the repair (`attr(, "layout_notes")`, shown in the panel). New `qpcr_replicate_summary()` explains the detected structure next to the "Wells with the same sample name are" choice, warns when "Separate biological samples" would turn wells into replicates, and the import selects "Technical replicates" when sample names already identify biological replicates. `qpcr_validate()` flags control genes that match no sample gene (e.g. NTC `pemI` vs sample `peml`). Checked on the owner's file locally (not copied into the repo): 2 groups x 2 biological samples x 3 wells, n = 2 vs 2.
- Drosophila: new `R/drosophila_extra.R` with `run_droso_weight` (wet/dry per fly, water %, by sex), `run_droso_metabolites` (glucose/trehalose/glycogen/TAG per protein or per fly), `run_droso_ymaze` (alternation = three different arms in three consecutive entries; min-entries exclusion is a Plotwise convention), `run_droso_openfield` (distance, speed, % centre), `run_droso_bang` (KM + log-rank on censored recovery, % paralysed with Wilson CI + Fisher), `run_droso_eye` (Kruskal-Wallis + Holm Dunn; stacked score plot). Two new sub-tabs ("Metabolism & Body Weight", "Neurological Assays") in `R/app_drosophila.R` via a shared `dr_assay_tab()` builder; 6 simulated examples; 8 references verified on PubMed (tennessen2014, musselman2011, lewis2017, martin2004, besson_martin2005, ganetzky_wu1982, kuebler_tanouye2000, iyer2016); two `MODULE_REFS` groups.
- Tests: `tests/testthat/test-drosophila-extra.R` (new) and qPCR layout tests in `test-qpcr.R`; full suite passed (195 blocks, 4,860 checks) before the final display-only edits; affected files re-run and passed after them. Checked in the browser: both new tabs, all assay modes render, R idle.
- Committed: no.

