# Plotwise handoff: state of the project and how to continue

**Read this first** in any tool or session (Claude Code, Codex, Cursor, Copilot, a chat app, or a
person). It is the single source of truth for where the project stands. When you stop working,
**update the snapshot (section 1) and append to the progress log (section 10)** so the next
session can pick up without re-reading the history.

Last updated: 28 Dec 2026 (0.5.3: accessibility and top-bar fixes, new logo and icons, README, credits, community files, history rewritten to the research email); earlier: 17 Dec 2026 (0.5.2: raw DAM monitor files); 10 Dec 2026 (0.5.1), 30 Nov 2026 (0.5.0, study design engine).

---

## 1. Snapshot

| Item | State |
|---|---|
| Project | Plotwise: free, open-source guided statistics and publication graphs (R/Shiny in a Tauri 2 desktop shell). No AI in the product |
| Version | `0.5.3` (`DESCRIPTION`, `desktop/package.json`, `desktop/package-lock.json`, `desktop/src-tauri/Cargo.toml`, `desktop/src-tauri/Cargo.lock`, `desktop/src-tauri/tauri.conf.json`) |
| Evaluation guide | **[docs/EVALUATION_GUIDE.md](EVALUATION_GUIDE.md)** — setup, rubric, automated checks, coverage index and safe transfer checklist for external reviewers |
| Local path | `/Volumes/ExtremeSSD/Graph_output` (external exFAT drive) |
| Repository | https://github.com/mbsai/plotwise (**public since 28 Dec 2026**; made public at the owner's request) |
| Branch | `main`, pushed to `origin/main` at `ae2d32e` (history rewritten on 28 Dec 2026 so every commit uses `mbsai.research@gmail.com`; old hashes in earlier log entries no longer exist); `docs/IMPLEMENTATION_BRIEF.md` stays untracked |
| Codebase & test baseline | `74` R files (`37,174` lines), `37` test files, `49` registered analyses + `26` advanced analyses + `10` model-organism analyses, `62` gallery graphs. Last full suite (17 Dec 2026): `332` blocks, `7,080` checks, `0` failures, `0` warnings, `9` skips (reference packages not installed); see the 17 Dec progress-log entries |
| Latest release | **v0.5.3** (published 28 Dec 2026, marked latest): https://github.com/mbsai/plotwise/releases/tag/v0.5.3. Built locally like 0.5.2; 10 files incl. `latest.json`. Local copies of 0.5.0 to 0.5.3 only: `/Volumes/ExtremeSSD/plotwise_builds/` and `dist/` (older ones deleted on 28 Dec) |
| CI | **Both workflows are manual-only since 17 Dec 2026** (`workflow_dispatch`): pushes, tags and the weekly `r-compat` schedule used up the monthly Actions minutes (a v0.5.2 push and tag ran six jobs each, macOS billed 10x, Windows 2x), and tests and installers are built locally. Start them from the Actions tab if needed. Earlier: storage was full (40 old artifacts, deleted 28 Nov; `retention-days` 1-3) and billing for minutes was failing; billing is still the owner's to check |
| Uncommitted files | Everything up to v0.5.2 is committed (`8c03e16`) except this handoff update. Untracked on purpose: `docs/IMPLEMENTATION_BRIEF.md` (**must stay untracked**) and `docs/PRESENTATION_NOTES.md` (personal notes) |
| Current focus | 0.5.3 released; the repository is public (private email removed from history; community files added); `releases/latest/download/latest.json` checked unauthenticated (0.5.3, four platforms, assets download). Next: owner checks the update prompt in an installed 0.5.2, GitHub email/topic/social-preview settings, SignPath, Zenodo DOI, CRAN. Open UX items in `docs/UX_AUDIT_2026-12-28.md`. Package/JSS work: replication script next |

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
5. **Contact email (owner, 28 Nov 2026): `mbsai.research@gmail.com`** for every software and tool
   contact and for bug reports (DESCRIPTION maintainer email, in-app "Report a problem",
   desktop shell, CRAN, papers). Never use the owner's personal address. ORCID (owner,
   28 Nov 2026): **0009-0006-0531-1838** (in `DESCRIPTION`; use for `inst/CITATION`, CRAN, JSS). The
   maintainer is **Mukkirla B. S.** (given "B. S.", family "Mukkirla"; changed by the owner on 28 Dec 2026; the README citation uses the form "Mukkirla B. S.").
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

# R package check as CRAN does it (step 1 of the package conversion, 28 Nov 2026); optional
# Suggests packages may be missing locally, hence _R_CHECK_FORCE_SUGGESTS_=false
R CMD build . && _R_CHECK_FORCE_SUGGESTS_=false R CMD check --as-cran plotwise_*.tar.gz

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
- **After every release (owner's standing instruction, 28 Nov 2026):** create `dist/<version>/`
  (e.g. `dist/0.3.0/`) and copy all the release files into it: installers, update signatures
  and `latest.json`, the same set as attached to the GitHub release. `dist/` is gitignored.
  Older releases were sorted the same way (`dist/0.1.0`, `dist/0.2.0`, `dist/0.2.1`); `dist/0.2.0`
  lacks the macOS update archive and `latest.json` (overwritten locally by 0.2.1). At the owner's
  request they were also removed from the v0.2.0 GitHub release on 28 Nov 2026, so the local
  folder and the release now match (7 files).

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
- Parked (owner, 30 Nov 2026): optional local AI assistant that fills in "Describe your study" from a plain-language description; see `docs/AI_ASSISTANT_NOTES.md` (Laya candidate, Jev rejected, Plotwise + Dryad CC0 data, training in Google Colab). Do not start without the owner.
- Parked (owner, 30 Nov 2026): tutorials (in-app task tutorials in Learn first; tours, website and videos later).
- Rebuild a release with the Linux CFX fix once CI billing works.
- Roadmap candidates: saved projects; two-way repeated-measures model; multivariable Cox;
  missing-data guidance; translations.

### C. Distribution
- Owner: fix GitHub Actions billing; make repo public; enable 2FA; apply to SignPath; add
  `SIGNPATH_API_TOKEN` and `SIGNPATH_ORGANIZATION_ID` secrets. The workflow already signs when
  they exist.

---

## 8. Open questions for the owner
- Affiliation for `inst/CITATION` and the paper (name, email and ORCID are set).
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

### 2026-11-25 — Claude Code (desktop app) — Release 0.2.1
- Did: version 0.2.1 (DESCRIPTION, package.json/lock, Cargo.toml, tauri.conf.json); full suite passed (195 blocks, 4,860 checks); committed `78d4a13` and pushed; built macOS, Linux and Windows installers locally exactly as for 0.2.0 (Windows NSIS packaged with NSIS 3.09 in `ubuntu:24.04`); all bundles contain the 48 R files incl. `drosophila_extra.R`; published v0.2.1 (10 files incl. `latest.json`, marked latest); copies in `dist/`.
- Committed: `78d4a13` (this entry and the snapshot lines are uncommitted).

### 2026-11-27 — Claude Code (desktop app) — AI evaluation; AI-free reporting and data-integrity improvements
- Evaluated two outside proposals to add a small local LLM (data wrangling code, Methods drafting). Verdict: not now. It conflicts with "no AI in the product" and the JSS positioning, and most of the value can be delivered with rules. If ever added: optional download, llama.cpp sidecar, JSON-schema output mapped to existing deterministic operations, never model-written R code. Candidates checked on Hugging Face (all Apache-2.0): Qwen3.5-0.8B (Q4_K_M 533 MB), Qwen3-0.6B (397 MB), IBM Granite 4.0-H-350M (223 MB).
- Built the four AI-free improvements:
  1. `R/integrity.R` `transform_check()`: before/after checks for cleaning steps, fixes and long/wide reshaping (rows, units, measured values kept, missing cells, duplicate unit × condition keys, rows removed per group, repeated-observation note, averaging flagged). Shown in the data assistant and in the reshape preview before applying.
  2. Combined methods: `record_methods_parts()` + `combined_methods()` + `data_key()`; every run is logged in `rv$methods_log` (saved in `.plotwise` projects); a "Combined methods for this session" panel lets the user untick analyses; shared sentences once; flags several analyses on the same data.
  3. Methods vs Results: `record_methods()` no longer contains observed numbers; new `record_results()` (report sentence, n, estimates with CI, assumption-check outcomes) shown and copied separately, in the record text and Excel export. `tolower_first()` keeps eponyms (Kruskal-Wallis, Welch's) capitalised.
  4. `DECISION_TOPICS` (outliers, averaging replicates, missing data, transforming, normalising, selecting variables by p, changing data to reach significance): explanation + where to go + existing verified references; shown on the cleaning step, when averaging in long→wide, and in Quick Jump (`dec:` entries).
  Also: distribution check no longer says count models are "not in Plotwise".
- Discussed with the owner: advisor normality logic (it checks normality/spread/skew of residuals and the CLT rule; the Distribution panel classifies shapes but does not drive test choice) and a possible analysis-workflow (pipeline) feature for multi-step studies (e.g. Cox model building). Not started.
- Tests: full suite passed (201 blocks, 4,930 checks, 0 failures/warnings). Checked in the browser: Quick Jump decision card, combined methods after ANOVA + Kruskal-Wallis, reshape preview checks, cleaning decision list; no server errors.
- Committed: no.
- Next: owner review in the app; decide on the workflow feature.


### 2026-11-27 — Claude Code (desktop app) — Study-workflow design and missing-analysis gap analysis
- Did: wrote `docs/WORKFLOW_DESIGN.md`. Part 1: gap analysis of analyses used in multi-step studies (prediction-model validation and calibration, stepwise AIC/BIC, lasso/elastic net, splines, interactions, Firth, time-dependent Cox via `tmerge`, landmark, AUC(t), competing risks, LMM with time, GEE/GLMM, multiple imputation, PLS-DA/OPLS-DA, IPTW, TOST...), with R packages, licences, guard rails and priorities. Part 2: workflow feature design (step types, `pw_workflow` data model, whole-procedure bootstrap validation, chain-level rules, UI, templates, testing, phases). 26 references checked on Crossref/PubMed; package versions and licences checked on CRAN/Bioconductor.
- Changed files: `docs/WORKFLOW_DESIGN.md` (new), `docs/HANDOFF.md`. No code changed.
- Committed: no.
- Next: owner decisions listed in section 5 of the design (JSS scope, dependencies, GPL-2-only packages, first templates, canvas).

### 2026-11-27 — Claude Code (desktop app) — Advanced analyses module (priorities 1-3 of WORKFLOW_DESIGN.md)
- Did: new module "Advanced analyses" with 26 methods in a registry (`R/adv_core.R`) and one generic page (`R/app_advanced.R`; start-page card, Quick Jump `mod:advanced`). Prediction (`adv_prediction.R`): model builder with splines, interactions, stepwise AIC/BIC, lasso/ridge/elastic net, bootstrap optimism correction of the whole procedure, calibration, IPCW Brier, nomogram, selection stability; unadjusted table; Firth (own penalised likelihood with profile CIs); DCA; NRI/IDI/ΔAUC; Riley sample size. Survival (`adv_survival.R`): time-dependent Cox (tmerge), landmark, competing risks (Aalen-Johansen, Gray, Fine-Gray, cause-specific), AUC(t) (IPCW, cases T <= t), strata/cluster/frailty/time-varying Cox, joint model (JMbayes2, optional). Other (`adv_other.R`): LMM over time, ANCOVA, GEE, GLMM, multiple imputation (mice + Rubin), IPTW (own HC0 sandwich), TOST, meta-analysis (FE/DL/REML, exact Hedges g), mediation (linear, bootstrap). Omics (`adv_omics.R`): PLS-DA (own NIPALS) / sPLS-DA (mixOmics, optional), OPLS-DA (own), limma, edgeR/DESeq2, random forest (ranger). 41 new references verified on Crossref/PubMed/CRAN (`R/references.R`; `ADV_REFS_ALL`).
- Checked against: rms::validate, MASS::stepAIC, glmnet, riskRegression (risk, Brier), logistf (in a callr subprocess: logistf loads formula.tools, which breaks formula handling for later tests), dcurves, nricens, pmsampsize, survival::tmerge, cmprsk (CIF, Gray, crr), timeROC, lme4, geepack, mice, sandwich, TOSTER, metafor/metadat, mediation, pls, ropls. Documented differences: AUC(t) follows Heagerty (cases T <= t) where timeROC uses T < t; reverse-KM tie rule differs slightly from prodlim (tolerance 2e-3); Fine-Gray vs crr within 5e-3.
- Dependencies: `glmnet`, `mice`, `geepack`, `cmprsk`, `ranger`, `lme4` added to Imports and `desktop/r/setup.R`; optional/test packages in Suggests. Owner's R library lacks `geepack` (setup.R check reports it); GEE shows an install note until installed. Licence note: glmnet is GPL-2 (see WORKFLOW_DESIGN.md 3.7).
- Tests: full suite with the reference library: 222 blocks, 5,159 checks, 0 failures/warnings/skips. Browser: module opens, examples load per method, prediction model and competing risks run and render; no server errors.
- Committed: no.
- Not done: exported R scripts for advanced analyses (Excel + methods only, like other modules); the workflow feature itself.

### 2026-11-27 — Claude Code (desktop app) — UX review and Phase 1 UI changes
- Did: UX/UI review in the browser (`docs/UX_REVIEW.md`), then Phase 1:
  - pinned Run bar on Analyze;
  - Graph settings navigator (search, Essentials, one-section rail; all input ids unchanged, so no server changes);
  - graph-type picker above the graph;
  - click the title, an axis or the legend to open its settings (client side, Shiny coordmap);
  - distinct Interactive / Print preview views (switch, coloured banner with the export size, paper look);
  - Modules menu in the top bar (module pages are now `nav_panel`s inside `nav_menu`, not hidden panels);
  - *Drosophila* assays listed in the sidebar (`navset_hidden` + `pwModNav`);
  - minimum text size 12 px.
- Changed files: `R/app_ui.R`, `R/app_server.R`, `R/app_drosophila.R`, `R/app_modules.R`, `R/app_biochem.R`, `R/app_advanced.R`, `inst/www/app.js`, `inst/www/styles.css`, `tests/testthat/test-ux-phase1.R` (new), `docs/UX_REVIEW.md` (new).
- Tests: full suite passed (see the line below); browser checks at 1440 × 900 covered each item above, with no server errors.
- Committed: no.
- Next: owner review; then Phase 2 (command palette, results tabs, one module shell) and Phase 3 (design tokens, dark mode, lazy rendering).
- Also (same day, owner request):
  - Start-page module cards shortened to one line, with the full text in a tooltip.
  - Modules grouped (Plan / Lab workflows / Statistics) on the Start page and in the menu.
  - **Propensity score matching merged into Advanced analyses** ("Observational studies (causal)" with IPTW and mediation, `workspace = "psm"` in the registry). Its workspace page is unchanged, with "Back to Advanced analyses"; there is no separate Start card, and its menu item is hidden by CSS.
  - Batch correction kept separate (a data-preparation workflow).
  - Tests updated: `test-start-hub.R` now expects the Modules menu (this reverses the earlier "no Modules navbar item" rule) and `test-phase2.R` no longer expects `start_psm`.

- Fixes after owner testing (27 Nov):
  - Graph settings sections and the data drawer now tell Shiny when they become visible (`pwVis()`, which triggers "shown" on an element inside the page; Shiny ignores it on `body`). Before this, colour pickers, group order and the data grid stayed blank or greyed until revisited.
  - Callouts were never drawn: `utils::modifyList()` drops the unnamed `annotations` list. Fixed with a new `merge_spec()` used by `build_plot()`, `point_map()`, `plot_script()` and project loading (pre-existing bug).
  - Annotate redesigned: numbered how-to, "Pick on graph" / "Pick arrow tip" (the next click on the graph fills X/Y), and the label sits above the arrow's start.
  - Canvas header wraps when the data drawer is open.
  - Full suite: 225 blocks, 5,207 checks, 0 failures.
- Annotate, second pass (owner feedback "nothing happens"): the label was only drawn after "Add callout", which sat below the fold. Now the callout being edited is drawn as soon as it has text and a position (debounced draft in `spec()`). "Keep it & add another" stores it and clears the fields; "Clear all" clears both.

### 2026-11-28 — Claude Code (desktop app) — Owner feedback round (graph, navigation, Sankey, groups)
- Did:
  - "Gridlines, frame & aspect ratio" moved from Text & style into Axes, renamed "Plot area: gridlines, frame, background & aspect ratio".
  - Back link on Data and Graph ("← Back to the plot gallery / all tests / the data layouts") after a Start sub-page pick; `keep_start_view` stops the Start tab resetting to home; the link clears when a table is loaded another way.
  - Colour-scheme error fixed (`palette_colors()` with an empty scheme while inputs load).
  - Clicking the graph now always opens the data drawer (whole table for graphs where a click cannot be traced to one value; previously 16 graph types and survival/multivariable/dataset clicks did nothing).
  - New graphs: Sankey flow (contingency) and alluvial (dataset, chosen categorical columns as stages, colour by first/last stage or the category left; flows split by path so colours stay traceable); own implementation, no new package (`R/plots_gallery.R`).
  - Make groups (`R/stratify.R`, Data toolbar and Graph link for multivariable graphs): median, thirds, quarters, own cut-offs, fold change; preview histogram, group sizes and cautions (royston2006, new verified altman1994); on multivariable tables the new column can become the grouping.
- Tests: new `tests/testthat/test-graph-extras.R`; full suite (see below).
- Committed: no.

- Full suite (28 Nov): 229 blocks, 5,221 checks, 0 failures/warnings; 8 skips = advanced-analysis comparisons whose reference packages were not installed (the scratch reference library had been cleared; reinstall per `tools/audit/README.md` to run them). Browser checks: Sankey and alluvial examples, Back to the plot gallery, Make groups on the metabolomics example (heatmap grouped High/Low), heatmap click opens the data drawer; no server errors.
- Same day, follow-up: heatmap "Order of samples" (cluster all / group by the grouping column and cluster within each group / group, table order / no clustering; `heatmap_col_order()`, `heatmap_col_mode()`; white lines between groups; also used by the R-script export). New "Group samples by" selector at the top of the Type options for heatmap, volcano, PCA, parallel and radar: moves the chosen text column first, so every multivariable graph and test uses it (with undo).

### 2026-11-28 — Claude Code (desktop app) — Learn graphs, guided sample size planner, Model organisms
- Learn → **Graphs explained** (`R/learn_graphs.R`, UI in `R/app_learn.R`): a card for each of the 61 gallery graphs (shows / how to read / use when / watch out / analysis / sources / open with example) and ten "ideas behind good graphs" with simulations. Graph page: (i) button "About this graph".
- **Guided sample size planner** (`R/ss_guide.R`, `R/app_ss_guide.R`; first tab of Sample size & power): study system, what counts as n (biological vs technical replicates; cage/litter/clutch with design effect), question, effect source (smallest effect, pilot with SD upper 80% CL, literature, Cohen's d with warning), error rates. The output covers why this n, a sensitivity table, a power table and a technical-replicate table. It also writes a justification paragraph and reviewer Q&A, offers a .txt download, and can send the values to the calculator.
- **Model organisms** module (`R/animal.R`; same registry and page code as Advanced analyses via the new `adv_module_ui()` / `adv_module_server()`):
  - Mouse/rat: body weight, tumour growth, GTT/ITT, rotarod, Morris water maze, EPM/open field.
  - Zebrafish: FET LC50/EC50, rates per replicate, light-dark locomotion, per-larva measures.
  - ARRIVE 2.0 Essential 10 checklist.
  - At the owner's request, the Drosophila assays are listed here too: each opens the existing workspace at that assay, with "Back to Model organisms". The separate Drosophila card is gone and its menu item hidden; Drosophila now has a fly icon (inline SVG).
- 30 references checked on Crossref/PubMed. One was added and then removed as unused (Kraeuter 2019).
- Fixed:
  - `pwAnnPicked` JS handler had no argument; Shiny rejected it and the error stopped the rest of `app.js` (from 27 Nov).
  - Page HTML is now cached (`cached_page_ui()` in `R/run_app.R`, used by `app.R` and `desktop/r/launch.R`). Rendering took ~2 s per request, so the preview's readiness polling kept R at 100% CPU and the app appeared frozen.
  - Summaries now say "p < 0.0001" rather than "p = < 0.0001".
- Tests: new `test-learn-graphs.R`, `test-ss-guide.R`, `test-animal.R`, checked against `t.test`, `oneway.test`, `kruskal.test`, `lmerTest`/`lme4`, `survival`, `MASS::dose.p`, `power.t.test` and simulation; updated `test-advanced.R`, `test-learn.R`, `test-start-hub.R`. Full-suite result below.
- Browser check (1440 × 900): graph guide and idea demos, planner steps and plan, Model organisms (tumour growth run), Drosophila entry → workspace → back.
- Committed: no.
- Tests: full suite 256 blocks, 6,173 checks, 0 failures/warnings; 8 skips (Advanced comparisons whose reference packages are not installed; see `tools/audit/README.md`).
- Same day, owner follow-up:
  - Model organisms now opens on organism cards (Mouse & rat, Zebrafish, Drosophila, Report: ARRIVE 2.0), styled like the Start page cards.
  - Each organism has its own workspace with its assays listed in the sidebar (no drop-down) and an organism switcher at the top. Drosophila keeps its existing workspace, which now has the same switcher.
  - Built with `adv_workspace_ui(picker = "list")` and the `orgs` argument of `adv_module_server()`; `ANIMAL_ORGS` is in `R/adv_core.R`.
  - Inline SVG icons for mouse and fly (Font Awesome has neither); the fly icon is also used in the sample size planner.
  - Full suite: 257 blocks, 6,191 checks, 0 failures/warnings, 8 skips (reference packages not installed).
- Owner feedback, second round (28 Nov):
  - The organism workspaces now share the Drosophila layout: the sidebar holds the title ("Mouse & rat experimental assays"), "Back to Model organisms", the organism switcher and an icon list of assays. Each assay opens with its worked example already analysed, with data and tables on the left and graph and methods on the right (`adv_workspace_ui(picker = "list")`).
  - Planner examples per study system (`SS_EXAMPLES`, `ss_example()`): question hints, outcome hint and starting values. Survival examples were changed to realistic effects, and fly lifespan and zebrafish survival count individuals.
  - `ss_reality_check()` compares the planned n with the resource-equation range for the same design. The result is ok, near (up to 30% above) or high/low, with advice. It is not applied to human studies or to designs that count individuals.
  - Still different from Drosophila: the generic workspaces have no "Adjust the graph" style panel (graphs export as drawn).
  - Tests: full suite 259 blocks, 6,267 checks, 0 failures/warnings after fixing two outdated expectations in test-animal.R (re-run of that file passed); 8 skips (reference packages not installed).

### 2026-11-28 — Claude Code (desktop app) — Verification and release 0.3.0
- Numerical audit re-run (see `docs/AUDIT_2026-11-25.md`, "Re-run before release 0.3.0"). All results agree with the reference packages, apart from the documented differences. Two audit-script bugs and one unsuitable comparator (`coin` for weighted log-rank with ties) were fixed in `tools/audit/`.
- Full suite with all reference packages: 260 blocks, 6,301 checks, 0 failures/warnings/skips.
- GitHub Actions storage: deleted 40 artifacts (1.34 GB); `retention-days` 1/3 in `build.yml`.
- Version 0.3.0; installers built locally as for 0.2.1, release uploaded as a **draft** (owner publishes).
- Published v0.3.0 as latest (owner approved). The in-app update check reads `latest.json` from the release, which works only once the repository is public (a private repo returns 404 to the app). CI did not run on the push: "an Actions budget is preventing further use" (minutes budget; storage is now empty).

### 2026-11-28 — Claude Code (desktop app) — Package conversion step 1 (valid R package)
- Plotwise is now an installable R package. `R CMD check --as-cran`: 0 errors, 0 warnings, 2 notes. The notes are "new submission" with two README links that 404 while the repo is private, and HTML Tidy too old on this Mac. The PDF manual builds. Under check, the tests give 6,300 passed and 1 skipped (the docs file that isn't shipped). From the source tree, 262 blocks / 6,318 checks pass.
- Added: `NAMESPACE` (exports `run_app()` only; the public API is step 2), `man/` (package page and `run_app`), `.Rbuildignore` (desktop, docs, tools, dist, app.R, LICENSE), `tests/testthat.R`, `tests/testthat/helper-plotwise.R` (sources `R/` only outside the package), `tests/testthat/setup.R` (logs to tempdir), `R/zzz_globals.R` (ggplot2 column names) and `tools/ascii_escape.R`.
- Portability: all non-ASCII characters in R code outside comments are now `\u` escapes; strings are unchanged (checked by re-parsing). The 21 backquoted non-ASCII names are now quoted strings.
- Dependencies: `Imports` went from 35 to 19.
  - Moved to `Suggests` with a check before use: glmnet, mice, geepack, cmprsk, ranger, lme4, svglite (falls back to `grDevices::svg`), ggrepel (plain labels), lubridate (text dates) and janitor (snake/Title/Sentence name styles only).
  - Replaced with base R, tested against janitor/stringr: str_squish, remove_empty, remove_constant, fill, drop_na, excel_numeric_to_date (incl. the 1900 leap-year rule), tabyl, get_dupes, htmlwidgets::JS, htmltools::htmlEscape, rlang.
  - Cleaning scripts now need only base R. The desktop app (`desktop/r/setup.R`) still installs the optional packages.
- Bugs found by the check and fixed:
  - The R-script export of the Bland-Altman graph called a function that did not exist (`bland_altman_compute`); it is now tested.
  - Unqualified `ave()`/`rnorm()`.
- Tests: bare `Rscript` replaced by `file.path(R.home("bin"), "Rscript")` (required under check). `test-cleaning` expectations were updated for base-R cleaning.
- Committed: no.
- Next: step 2 (public API with S3 classes, help pages with examples, vignette); then CRAN; the repo must be public before CRAN/JSS.

### 2026-11-28 — Claude Code (desktop app) — Package conversion step 2 (public R API)
- Did: `R/api.R` with the exported interface; roxygen2 now generates `man/` (19 pages) and `NAMESPACE` (21 exports, 13 S3 methods). Other `#'` comments in `R/` became plain `#` so roxygen only reads the API.
  - Tables: `pw_table()` (all eight layouts; `unit`/`subsample` declare the design; dataset `roles`, column types detected), `example_table()`, `list_examples()`, `validate_table()`, `declare_design()`, `aggregate_to_units()`, `reshape_to_long()`/`reshape_to_wide()`.
  - Advice and analysis: `list_goals()`, `advise()`, `list_analyses()`, `run_analysis()` (accepts the advice object).
  - Graphs: `list_graphs()`, `default_spec()`, `build_plot()`, `save_plot()`, `plot()` on results and tables.
  - Record: `analysis_record(result, advice)` (the app's 5-argument form still works), `write_record()`.
  - Planning: `sample_size()`, `list_sample_size_designs()`.
  - Classes `pw_table`, `pw_advice`, `pw_result`, `pw_record`, `pw_sample_size` = list + class, so the app and project JSON are unaffected. Engine bodies renamed `run_analysis_impl`, `advise_impl`, `analysis_record_impl`, `example_table_impl`; results identical (tested).
  - Not exported yet: qPCR, batch and PSM module functions (their input formats need their own pages); `profile_dataset()` (internal structure).
- Vignette `vignettes/plotwise.Rmd` (getting started; Lazic 2018 DOI checked on Crossref). README has an R usage section.
- Also fixed: assumption checks printed "p = <0.0001" (now "p < 0.0001", in `check_row()`).
- Tests: new `test-api.R` (71 checks: classes, methods, agreement with `oneway.test`/`kruskal.test`/`power.t.test`, exported script re-run reproduces p exactly, JSON serialisation, every export has a help page with examples). Full suite: 272 blocks, 6,355 passed, 0 failures, 9 skips (reference packages not installed); the one janitor comparator warning silenced.
- `R CMD check --as-cran`: 0 errors, 0 warnings, the same 2 environmental notes (new submission + README URLs 404 while private; old HTML Tidy). Examples, tests and vignette rebuild pass.
- Committed: no.
- Next: step 7 of `docs/JSS_OUTLINE.md` (replication script) or exporting the module functions; CRAN needs the repo public.

### 2026-11-29 — Claude Code (desktop app) — Publication timing; study design engine proposal
- Discussed JSS review time (1-2 years). Zero-fee alternatives checked online: The R Journal (no fee found; under a year to acceptance on average, per its site), hybrid journals via the subscription route (Computer Methods and Programs in Biomedicine; Behavior Research Methods), JOSS (free, but needs 6 months of public history and is reportedly not indexed in Scopus/Web of Science). Recommended: CRAN + Zenodo DOI + preprint as soon as the repository is public, then one journal. Not decided.
- Owner feedback: module tables are hard-coded (columns cannot be edited; Drosophila matches exact column names), and labs need the tool to adapt to their own designs and to suggest analyses and graphs. Wrote `docs/STUDY_DESIGN_ENGINE.md`: flexible tables, a declared study description (outcomes incl. x out of n, factors, nested units, repeated measures, blocks, covariates), design checks, rule table for analyses (LM/LMM/GLMM/counts/survival; formula shown and exported), graph rules, module templates as presets with derive steps, 5 phases, owner decisions. 5 references checked on Crossref; licences of lme4, glmmTMB, emmeans checked on CRAN.
- Changed files: `docs/STUDY_DESIGN_ENGINE.md` (new), `docs/HANDOFF.md`. No code changed.
- Committed: no.
- Next: owner decisions in section 9 of the design; phase 1 (editable module tables, Drosophila column matching) can start on its own.

### 2026-11-29 — Claude Code (desktop app) — Study design engine, phase 1: flexible module tables (all modules)
- Did (owner: "not just Drosophila, any model or study"):
  - Right-click column menu on every module table: rename, insert left/right, remove, "Stack columns into rows" (dialog with preview, `reshape_to_long()`). `mod_col_menu()`, `mod_grid_edit()` in `R/app_modules.R`; JS `pwModColOp()` in `inst/www/app.js`. Wired into Drosophila (7 tables), Model organisms + Advanced analyses, enzyme kinetics (4), batch correction, PSM (with undo). Column choices in the organism/advanced role drop-downs follow a renamed column.
  - Column matching, new `R/col_match.R` (Shiny-free): `assay_schema()` reads the columns an analysis needs from its own code (`droso_pick_col()` calls, following `droso_*` helpers); `guess_col_map()` (any case, units/punctuation ignored, starts-with/contains, lab synonyms); `apply_col_map()`; `col_map_notes()`; `combine_group_role()`; `df_col_op()`. "Match your columns" panel on all 18 Drosophila assays.
  - Groups from several columns (e.g. Genotype + Sex) in Drosophila assays and every registry method with a Group role (`run_adv()`); the methods text names the combination.
- Changed files: `R/col_match.R` (new), `R/app_modules.R`, `R/app_drosophila.R`, `R/app_advanced.R`, `R/app_biochem.R`, `R/adv_core.R`, `inst/www/app.js`, `tests/testthat/test-col-match.R` (new), `docs/STUDY_DESIGN_ENGINE.md`, `README.md`, `docs/HANDOFF.md`.
- Browser (1440 x 900): climbing example → match panel (6 of 6 found); inserted a Sex column via the menu; Group = Group + Sex gave 6 groups and the methods note; mouse rotarod: rename Group → Genotype kept the role; stack dialog preview (90 → 180 rows). No server errors.
- Tests: full suite 278 blocks, 6,436 checks, 0 failures/warnings, 9 skips (reference packages not installed).
- Committed: no.
- Not done: phases 2-5 of `docs/STUDY_DESIGN_ENGINE.md`; qPCR well table keeps fixed columns; biochem analyses still find columns by their own name lists (no match panel yet).
- Same day, owner: "why is Match your columns only for Drosophila?" Made it one mechanism for all modules: shared `pick_col()` (enzyme kinetics switched to it); `assay_schema()` also reads position roles (`*_col = 1`) and package helpers; match panels on all 6 enzyme-kinetics analyses; Model organisms / Advanced analyses role drop-downs pre-filled from the user's headers by `guess_roles()` (75/105 example roles recovered; misses are study-specific outcome names); shared `col_match_server()` / `col_match_data()`. Found and fixed while testing: a matched column was copied, so kinetics counted "Substrate (mM)" also as a velocity replicate; chosen columns are now renamed in place. Tests added to `test-col-match.R`; browser check of the kinetics panels (separate tab; the owner was using the app). Full suite: see the next line.

- Full suite after the change: 280 blocks, 6,460 checks, 0 failures/warnings, 9 skips (reference packages not installed). Committed: no.

### 2026-11-29 — Claude Code (desktop app) — Figure: upload at the top, image cropping; time-unit conversion
- Figure (5 Figure): the image upload moved to the top of the sidebar (above the panel list). Uploaded images have a crop button: edge sliders (0-45 % each), "Trim white margins" (`image_trim_bounds()`: white or transparent edges), live preview; `crop_raster()` works on png/jpeg/tiff arrays and magick rasters; the original file and crop are kept on the panel (`pn$image`). Uploaded images were previously dropped from saved projects; they are now stored in the `.plotwise` archive with their crop (`R/project.R`).
- Time units, new `R/timeunits.R`: `time_like_cols()` (time word in the name, Survival column 1, XY column 1, Dataset time role), `guess_time_unit()`, `convert_time_column()` (add new column or replace in place, renamed e.g. Days -> Months; log and exact R code), conventions 1 month = 30.4375 d, 1 year = 365.25 d (labelled as a Plotwise convention). Data page: "Time units" button appears only when a time column is found; dialog with preview; add by default for Dataset/Multivariable (option to use the new column in analyses: roles follow), in place for typed layouts. Data assistant: new cleaning step "Convert time units" (in the cleaning script).
- Answer to the owner's question (replace or add): add a new column by default where the layout allows, so the original stays for checking and the record; in fixed layouts (Survival) convert in place, logged and undoable.
- Tests: new `tests/testthat/test-figure-time.R` (crop sizes, trimming incl. transparency, project round-trip with crop, unit guesses, conversions, generated code reproduces the change, cleaning step). Browser (background tab; the owner was using the app): upload at top, crop dialog + trim on a test image, lung example Days -> Months in place; no server errors.
- Committed: no.
- Full suite after the Figure/time changes: 285 blocks, 6,496 checks, 0 failures/warnings, 9 skips.

### 2026-11-29 — Claude Code (desktop app) — Study design engine, phase 2: describe your study
- Did: `R/study.R` (Shiny-free: `guess_study()`, `guess_study_tbl()`, `guess_unit_restart()`, `new_study()`, `study_structure()`, `describe_study()`, `study_levels()`, `study_checks()`), `R/app_study.R` ("Describe your study" dialog on the Data page with one role per column, live read-back, design diagram and traffic-light checks; "Your study" summary in the sidebar). Stored as `tbl$study` and in `.plotwise` projects (`serialize_table_meta()` / `restore_study()` in `R/project.R`). New verified reference `warton2011` (Crossref, checked earlier today); `docs/REFERENCES.md` regenerated. CSS for the diagram in `inst/www/styles.css`.
- Also: non-ASCII characters that had slipped into new R files (e.g. a literal multiplication sign) were escaped with `tools/ascii_escape.R`.
- Tests: new `tests/testthat/test-study.R`. Browser (background tab): oxide example -> Lot recognised as the unit (8 lots, 4 per group), changing a role updates the read-back, Save shows the sidebar summary; no server errors.
- Not done: phase 3 (analysis chosen from the description), the panel in the modules (phase 5).
- Committed: no.

### 2026-11-29 — Claude Code (desktop app) — Release 0.4.0
- Did: before release, full suite 290 blocks, 6,532 checks, 0 failures/warnings, 9 skips; `R CMD check --as-cran` 0 errors, 0 warnings, same 2 environmental notes. Version 0.4.0 in DESCRIPTION, package.json/lock, Cargo.toml/Cargo.lock, tauri.conf.json. Committed `9b46ac1` and pushed (owner asked to commit, push and publish). Installers built locally as for 0.3.0 (macOS universal; Linux in Docker `plotwise-linux-builder:u22`; Windows via cargo-xwin, Homebrew makensis crashed again, compiled with NSIS 3.09 in `ubuntu:24.04`, then `tauri signer sign`). All bundles contain the 66 R files (Windows 68 incl. the two launcher scripts). `latest.json` written; published v0.4.0 as latest with 10 files; copies in `/Volumes/ExtremeSSD/plotwise_builds/0.4.0/` and `dist/0.4.0/`.
- Not done: installers not run on Windows/Linux machines; not code-signed/notarised; the in-app update check needs the repository to be public.
- Committed: `9b46ac1` (this entry and the snapshot lines are uncommitted).

- After release (same day): `guess_study_tbl()` marks a time-like factor that changes within each unit as Repeated (Age in the chick example) and Dataset predictors as factors/covariates; read-back no longer describes repeated measures when no unit is chosen (new check "Repeated without a unit"). Tests added to `test-study.R`. Not committed.

### 2026-11-30 — Claude Code (desktop app) — Study design engine, phases 3-5; release 0.5.0
- Owner: "Do all the phases and commit and release". Defaults used (proposed earlier, not objected to): `lme4` moved from Suggests to Imports; `glmmTMB` not used; blocks with 5+ levels random (labelled convention); the study path runs beside the module analyses.
- Phase 3, `R/study_analysis.R`: rules from the study description to the model (lm; nlme::lme or lme4::lmer with a unit random intercept; binomial/Poisson/negative-binomial/quasi-binomial GLM or GLMM; polr; coxph with clustering), formula built from the roles and shown, Type III tests with sum-to-zero contrasts, emmeans + Tukey, checks (residuals, spread, dispersion, PH, singular fit), Holm across outcomes, methods text, standalone R script, Excel. Empty factor combinations: main effects only. Ordinal outcome with repeated rows: refused with an explanation.
- Phase 4, `R/study_plot.R`: units as points (sub-samples averaged), lines per unit over time, model means with 95% CI, proportions for x out of n, panels for extra factors, Kaplan-Meier for time to event.
- Phase 5: "Analyse with your study design" in every Drosophila match panel and in the organism workspaces opens the (column-matched) table on the Data page with the study pre-filled (`session$userData$pw_open_study`).
- Interface: "Analyse this design" (sidebar) and "Save and analyse" (dialog) in `R/app_study.R`.
- References: `matthews1990`, `bolker2009` added (verified on Crossref on 29 Nov); `docs/REFERENCES.md` regenerated.
- Tests: new `tests/testthat/test-study-analysis.R` (vs `oneway.test`, direct `nlme::lme` marginal F, `lme4::glmer` + `car::Anova`, `glm`, `MASS::glm.nb`, `survival::coxph`, `emmeans`; exported scripts re-run and give the same coefficients). Full suite: 301 blocks, 6,570 checks, 0 failures/warnings, 9 skips. `R CMD check --as-cran`: 0 errors/warnings, 2 environmental notes (after declaring `.lo`/`.hi` globals).
- Browser (background tab): chick example -> Save and analyse -> linear mixed model results, graph and methods; Drosophila climbing -> Analyse with your study design -> Data page with the design read correctly -> binomial mixed model.
- Version 0.5.0; committed, pushed and released (see the next entry for the hash and files).
- Release 0.5.0: commit `3722814` pushed; installers built locally as for 0.4.0 (macOS universal, Linux in Docker, Windows via cargo-xwin + NSIS 3.09 in `ubuntu:24.04` + `tauri signer sign`); bundles contain the 68 R files (Windows 70 incl. launcher scripts); published v0.5.0 as latest with 10 files incl. `latest.json`; copies in `/Volumes/ExtremeSSD/plotwise_builds/0.5.0/` and `dist/0.5.0/`. Not run on Windows/Linux machines; not code-signed.

### 2026-11-30 — Claude Code (desktop app) — Tutorials and AI assistant discussed, both parked
- Tutorials: suggested in-app task tutorials in Learn (six worked examples with "Show me" buttons and auto-captured screenshots), page tours, then a pkgdown site and short videos once the repo is public. Owner: later.
- AI decision models (Laya, Jev): read the systemonemodels.org pages (third-party summaries, not verified against vendor docs). Conclusion: only a local, optional model that fills in the study description for the user to confirm could fit; it must not choose the test. Jev rejected (hosted, closed). Owner chose Plotwise + Dryad (CC0) data and Google Colab for training; parked for later. Notes: `docs/AI_ASSISTANT_NOTES.md` (new).
- Committed: no.


### 2026-12-09 — Claude Code (desktop app) — UI redesign (unslop review)
- Owner asked for a bigger redesign, with the graph editor first. The coloured Start cards stay, since they mark different starting points. The inspector stays on the left.
- Graph page:
  - settings are now one vertical icon rail beside one panel, with the section title and search on top;
  - "Options for this graph" is at the top of Essentials;
  - Size & export moved to an Export dialog opened from the canvas header (same input ids);
  - header: graph type, a neutral view switch, then Pin / Data / Export, with Export the only filled button;
  - the coloured banner is now a one-line hint that can be dismissed (remembered in localStorage);
  - the interactive graph fits the window height (`input$pw_vh`).
- Data sidebar is grouped as Get data / Your table / Design, with undo and redo in the header. The duplicate column buttons were removed (the table's right-click menu does this). The example note folds away, and the empty band above the table is gone.
- Modules:
  - one sidebar title style;
  - the organism switch is an even 2×2 grid;
  - "Assays" is in sentence case;
  - graph size and format sit behind "Size and format" next to Download (same ids).
- Global:
  - no uppercase or tracked labels;
  - maximum weight 600;
  - flat result tiles;
  - a quiet significance marker (dot + text) instead of the green badge;
  - whole-number df shown as integers, Welch df with 2 decimals (`display_df`);
  - the "why these work together" box is no longer repeated in the results;
  - no italic source text and no em-dash step titles;
  - explanation boxes are neutral.
- Changed files: `R/app_ui.R`, `R/app_server.R`, `R/app_modules.R`, `R/app_advanced.R`, `R/format.R`, `inst/www/app.js`, `inst/www/styles.css`.
- Browser check at 1440 × 900 (background tab): Graph rail, search, Export dialog, Data sidebar, Analyze results, Mouse workspace; no server errors.
- Tests:
  - Full suite: 301 blocks, 6,561 passed, 2 failed, 9 skips. Both failures were in `test-start-hub.R`, which expected the removed "Rename columns (sidebar)" button and the old hint text. The test was updated to the new hint.
  - The UI test files were re-run afterwards: 38 blocks, 2,267 passed, 0 failed.
- Owner feedback, same day:
  - Export is now the last rail section, below Annotate (`graph_export_panel()`; same ids). The dialog was removed.
  - The Interactive / Print preview switch was removed from the header. `g_view_mode` stays as a hidden input: opening Export shows the print preview, and any other section returns to the editable graph. The header Export button and the hint link open the Export section.
  - The selected-section accent is now a bar in the rail margin, clear of the label.
  - The grey fill behind the settings (accordion items) was removed.
  - UI and app tests: 39 blocks, 2,270 passed, 0 failed.
- Not done: README / `docs/DESIGN.md` / `docs/UX_REVIEW.md` wording on the graph settings and export.
- Committed: no.

### 2026-12-10 — Claude Code (desktop app) — Modules and Learn: editable graphs, back link, Learn examples
- Audit (details in `docs/UX_REVIEW.md`, "Modules and Learn"). A script drew every Drosophila graph twice per setting. Findings:
  - every module legend was hidden by default;
  - there was no way back from the Graph editor to the module;
  - the hand-off changed the graph;
  - the "Open in Graph Editor" button sat about 3,900 px down the page;
  - Advanced, Mouse/Zebrafish, study, power and two qPCR graphs had no edit panel;
  - Drosophila text showed "p = <2e-16".
- Owner chose a panel on every graph, a back link, and the example graph inside each Learn card.
- Did:
  - `R/restyle.R` (new): `restyle_plot()` and `plot_discrete_levels()`;
  - panels on the Advanced/organism, study, power, qPCR curve and reference-gene graphs; the power curve also has Download and Pin;
  - `came_from` back link from Drosophila, enzyme kinetics, qPCR, matching and Learn;
  - "Edit in Graph editor" next to Download, carrying titles and KM options;
  - module legend default "right";
  - sentence-case headers and titles;
  - `p_eq()` and χ² in Drosophila;
  - `learn_graph_example()` with the graph drawn in the card.
- Changed files: `R/restyle.R` (new), `R/app_ui.R`, `R/app_server.R`, `R/app_modules.R`, `R/app_advanced.R`, `R/app_study.R`, `R/app_drosophila.R`, `R/app_biochem.R`, `R/app_learn.R`, `R/learn_graphs.R`, `R/drosophila.R`, `R/drosophila_extra.R`, `R/biochem.R`, `inst/www/styles.css`, `tests/testthat/test-restyle.R` (new), `tests/testthat/test-start-hub.R`, `docs/UX_REVIEW.md`.
- Browser (background tab, 1440 × 900):
  - Drosophila lifespan → Edit in Graph editor → same graph → Back returns to the assay;
  - the Mouse body-weight panel changes the title;
  - the Learn Kaplan-Meier card draws its example; Edit this graph → Back returns to the card;
  - no server errors.
- Tests: full suite 306 blocks, 6,599 passed, 0 failed, 0 warnings, 9 skips (reference packages not installed).
- Committed: no.
- Same day, owner: "Edit in Graph editor" was missing in Mouse & rat and Zebrafish. Each organism result now carries `handoff` (the analysed values as a grouped, column or XY table; `an_handoff_time()` / `an_handoff_units()` in `R/animal.R`); the workspace shows the button and the back link returns to the assay. Test added to `test-animal.R` (all 10 assays give a valid table that draws). Browser: Zebrafish FET and Mouse rotarod round trips. Not committed.
- Enzyme kinetics audit written (`docs/UX_REVIEW.md`); changes wait for the owner.
- Enzyme kinetics, owner's choices (all fixes, sidebar list, templates to the gallery):
  - 95% intervals (`bc_add_ci()`, tested against `confint()`);
  - substrate and velocity units;
  - Cheng-Prusoff Km linked to the fit;
  - Inhibitor column optional except for inhibition;
  - Edit in Graph editor on the protein assay graph;
  - readable labels;
  - analyses listed in the sidebar (`BC_ITEMS`) with their own examples;
  - Plot Templates tab removed (its graphs are in the plot gallery);
  - sentence-case text and no em dashes.
- Start page search (owner): one box listing all tests, graphs, assays, analyses, modules, lessons, graph guides, decisions and example datasets as you type (`start_search_catalogue()`, `start_search_ui()`, `open_search_item()`, JS in `app.js`). Tests added to `test-start-hub.R` and `test-biochem-plots.R`.
- Browser (background tab): search "rotarod", "survival", "km vmax" → Enter opens Enzyme kinetics on Km/Vmax; intervals, units and Cheng-Prusoff Km shown; no server errors.
- Committed: no.
- Tests: full suite 309 blocks, 6,656 passed, 0 failed, 0 warnings, 9 skips (reference packages not installed).
- Owner: Drosophila Metabolism → Edit in Graph editor opened the Data page (the graph has panels).
  - New Graph page option "Split into panels" (`panel_split()`).
  - `droso_handoff()` (new `R/droso_handoff.R`) for every Drosophila graph view; buttons added to DAM, development and crosses.
  - Error-bar setting now carried over (drop-down bug in `apply_spec_to_inputs()` and Reset fixed).
  - qPCR "Edit in Graph editor" sends all shown genes as panels of log2 quantities with a new "Fold change (values are log2)" axis format (`qpcr_handoff()`), with means equal to the module's.
  - Tests: new `test-droso-handoff.R`; additions to `test-qpcr.R`.
  - Browser: Metabolites (4 panels) and qPCR (2 genes) round trips with back links; no server errors.
  - Not committed.
  Full suite: 312 blocks, 6,744 passed, 0 failed, 0 warnings, 9 skips.
- Release prep 0.5.1 (owner: "commit and push as 0.5.1"): version bumped in DESCRIPTION, package.json/lock, Cargo.toml/lock, tauri.conf.json. `R CMD check --as-cran`: 0 errors, 0 warnings, the same 2 environmental notes. Committed and pushed to `origin/main`; no tag or release built. `docs/PRESENTATION_NOTES.md` left untracked (personal notes).
- Release 0.5.1 (owner: "Build and publish"): installers built locally as for 0.5.0 (macOS universal; Linux in Docker `plotwise-linux-builder:u22`; Windows via cargo-xwin, Homebrew makensis crashed again, packaged with NSIS 3.09 in `ubuntu:24.04`, then `tauri signer sign`). Bundles contain the 70 R files (Windows 72 incl. launcher scripts). `latest.json` written; published v0.5.1 as latest with 10 files, tag on `463c89f`; copies in `/Volumes/ExtremeSSD/plotwise_builds/0.5.1/` and `dist/0.5.1/`. Not run on Windows/Linux machines; not code-signed or notarised; the in-app update check needs the repository to be public.

### 2026-12-17 — Claude Code (desktop app, Sonnet 5.5 with Opus 5.5 advisor) — Raw DAM monitor files, ShinyR-DAM engine and options
- Owner's raw TriKinetics file could not be used (Data page upload silent or garbled; DAM tab gave one group "Monitor", wrong ZT, uneditable grid). Reproduced with the owner's file (kept local; aggregates only). Owner then asked to clone the ShinyR-DAM engine and options, with plots connecting back to the editable Graph editor, and to cite it (GPL-3, Cichewicz & Hirsh 2018, doi:10.1038/s42003-018-0031-9, checked on Crossref).
- Did: `R/dam_raw.R` (detect/read monitor files, light onset from the light sensor, conditions added one by one with a name and number of flies each (as in ShinyR-DAM) over consecutive channels, long table for `run_droso_dam()`), `R/dam_sr.R` (calendar-day engine: daily activity, profiles, sleep with ShinyR-DAM's 5-min window or the run rule, bouts, chi-square periodogram with ShinyR-DAM's significance limit, actogram; header credits ShinyR-DAM and says it is modified), `R/dam_sr_plots.R` (28 views, 25 Graph-editor hand-offs), `R/app_dam.R` (settings, fly table, five tabs, Excel). Data page recognises monitor files; repeated column names made unique. `DESCRIPTION` lists Cichewicz and Hirsh as `ctb`/`cph`.
- Checked against ShinyR-DAM's own output on its public sample (Monitor61, run via `testServer` in scratch, since deleted): exact for daily counts, dead flies, summaries, profiles, sleep, activity bouts, all 28 peaks. Documented differences: night/day ratio, sleep bout counts (their cross-fly joining) and binned SEM rounding in ShinyR-DAM 3.0.
- Aligned with ShinyR-DAM's interface (17 Dec, second pass, checked against its UI files): condition-monitor layout table, individual actograms of alive and dead flies (12 flies per page), individual periodograms, per-table CSV download (15 tables incl. alive/dead lists). Not copied on purpose: the Start Analysis button (our results update as you change settings), pixel width/height sliders (Plotwise export sets the size) and per-condition colour pickers (Adjust the graph).
- Tests: new `tests/testthat/test-dam-raw.R` (synthetic fixture; naive loops; every view draws and hands off). Browser: owner's file -> Data page/Drosophila, two conditions, sleep profile, Edit in Graph editor and back; no server errors. Full suite: 324 blocks, 6,947 passed, 0 failed, 0 warnings, 9 skips (reference packages not installed).
- Committed: no. Owner chose the ShinyR-DAM window as the default sleep definition (17 Dec; it gives 4 fewer minutes per bout than the run rule, which stays selectable). Questions for the owner: which channels are HSD10 and HSD30; whether any days are DD (the file has a normal light cycle throughout).

### 2026-12-17 — Claude Code (desktop app, Sonnet 5.5) — Live DAM test; desktop "install R" failure on Windows
- Live test of the DAM tab with the owner's file (aggregates only): upload, conditions, layout table, tabs, plot views, CSV downloads. Every view ran in R on the real file. Found and fixed: CSV download returned 500 (menu value was the sheet name, looked up as a label); empty or unavailable tables (no dead flies, no DD days) now give a clear CSV; layout table showed "16.00" flies; DD/LD views with no such days now say so instead of "no rows to aggregate"; layout had junk row names. Not checkable with this file: periods (no DD days; engine tested on synthetic DD data and on the real file through R with LD days relabelled).
- New user report: installing R from the app did not work. Cause found for Windows: `install_r` split CRAN's `release.html` on quotes, but that page is a meta refresh (`CONTENT="0; URL=R-4.6.2-win.exe"`), so the file name became `0; URL=R-4.6.2-win.exe` and the download URL was invalid. Fix in `desktop/src-tauri/src/main.rs`: `find_installer()` (tokenises on quotes, `=`, `;`, spaces; absolute archive links skipped), three Rust unit tests (Windows redirect page, macOS index, nothing found), and a size check (an installer under 10 MB is an error page, not R). macOS parsing was checked against the live CRAN page and was already fine. Not verified: the Windows installer on a real Windows machine; ask the user for their `plotwise-problem-report` to confirm it was this failure (the log line `downloading <url>` shows the bad URL). Needs a new desktop build to reach users (0.5.2).
- Committed: no.

### 2026-12-17 — Claude Code (desktop app, Sonnet 5.5) — DAM page: one layout; hand-off fidelity
- Owner feedback: (1) the DAM page switched to a different interface after a raw upload ("overfitting"); (2) "Edit in Graph editor" opened a different graph. Owner chose "one layout always".
- Did: DAM page rebuilt as one layout before and after a file (`R/app_dam.R`, `R/app_drosophila.R`); built-in example is now a synthetic raw monitor (`dam_example_raws()` in `R/dam_raw.R`) loaded through the same path; the editable binned-count table and its column matching were removed from this page; periodogram method and scan range moved to the "Plotwise tests" tab; references show before a file is loaded. Graph page: new "Mean line with a shaded error band" option for trajectories (`rm_band`; `R/twoway.R`, `R/plot_code.R`, `R/project.R`, `R/plots.R`, `R/app_ui.R`, `R/app_server.R`); DAM hand-offs use it with SEM.
- Tests: `test-dam-raw.R` extended (band hand-off layers and exported script, example engine run). Browser: empty state, example, periods (24 h and 27 h recovered), Edit in Graph editor matches the module plot. Full suite result in the next line.
- Committed: no.
- Same day, owner: the density view opened as a violin plot. New Graph page option for the ridgeline graph, "Overlay all curves on one baseline (density plot)" (`ridge_overlay`; `R/plots_gallery.R`, `R/plot_code.R`, `R/project.R`, `R/app_ui.R`, `R/app_server.R`); the DAM density hand-off uses it (curves equal `stats::density`, density axis, same title). Test added to `test-dam-raw.R`. Browser check with the example. Not committed.
- Same day, owner asked to check the other plots too, and reported the Day/Night grouped hand-off was inverted. Found and fixed:
  1. Grouped hand-offs for Day/Night activity and sleep/activity minutes had the axis and the side-by-side groups swapped (Day/Night on the axis, conditions inside); now conditions on the axis, as in the module. The activity-to-sleep ratio view was sent as a two-state grouped bar; now a per-fly bar per condition (means equal the module). Activity by day no longer draws every fly's line (module shows means with error bars).
  2. Settings leaked from one graph to the next: loading a table did not clear options set by a hand-off, so an ordinary ridgeline opened overlaid and carried the DAM title and axis titles. `load_table()` now clears the structural options (flip, panels, rm_numeric_x, rm_band, ridge_overlay, ba_mean) and the data-specific text and limits (titles, axis limits, reference lines); styles (palette, fonts, sizes) are kept.
  3. Regression check of every graph type against the last commit (`git archive HEAD`): 71 table-type x graph-type combinations, plots and exported scripts identical (142 pairs, 0 differences). Test added for the default ridgeline and trajectories.
- Not done: the hand-offs of the other modules (Drosophila, qPCR, Mouse/Zebrafish, enzyme kinetics) were not re-audited for the same inversion; DAM Day/Night/Sleep/Activity colours are the Graph page palette, not the module's yellow/navy; the legend title on the Graph page reads "Group".
- Same day, owner asked for a way to choose what a grouped graph is grouped by (first a swap link, then at the owner's correction a drop-down). Graph page, grouped graphs (grouped dot/bar/box/violin, interaction, trajectories): "Group by" drop-down listing the two factors; the chosen one is the legend (colours) and the other goes along the X axis. `swap_grouped_factors()` in `R/tables.R` swaps the first two columns (names move with them, saved X order dropped); `R/app_server.R` (`g_group_by_ui`, observer) records it for undo (Data page) and re-runs the analysis; `R/app_ui.R`. Test in `test-dam-raw.R`. Not committed.

### 2026-12-17 — Claude Code (desktop app, Sonnet 5.5) — Re-check of the R-install fix
- Re-ran the fix against the live CRAN pages and found a regression I had introduced: the first version of `find_installer()` split on tags and spaces, so on macOS it picked up the plain-text mention `pkgutil --check-signature R-4.6.2-arm64.pkg` (earlier on the page than the link) and built a 404 URL. It now reads only quoted values (link targets, and the `URL=` value of the Windows redirect) and rejects anything with whitespace. Tests: the macOS fixture now includes the instruction text, 3 Rust tests pass, `cargo test` builds the shell.
- Verified on the live pages (HEAD requests, no download): Windows `R-4.6.2-win.exe` 91 MB, macOS arm64 `sonoma-arm64/base/R-4.6.2-arm64.pkg` 105 MB, macOS x86_64 `big-sur-x86_64/base/R-4.6.2-x86_64.pkg` 108 MB; all HTTP 200 and above the 10 MB check. Not verified: the full download and launching the installer on a real Windows or Mac machine; the fix needs a new desktop build (0.5.2) to reach users. Not committed.
- Same day, owner: if R cannot be downloaded by the app for any reason, give the download page so the user can install it by hand. `desktop/src-tauri/src/main.rs`: `r_download_page()` (CRAN page for the system: `/bin/macosx/`, `/bin/windows/base/`, `/bin/linux/`), new stage `r_download_failed` (`fail_download()` replaces `fail()` for the three download failures: CRAN not reachable, installer not found, download failed or too small), the address is also sent with the "R is needed" and "installer is open" screens (`Status.link`), and a fixed command `open_r_page` opens it in the browser (no address comes from the page). `desktop/ui/index.html`: the address is shown as text (copyable) with an "Open the R download page" button on all three screens, plus "Try the automatic download again" after a failure and an "R is needed" screen for Linux. Checked: 4 Rust tests (new: the page is a CRAN address), `cargo check`, and the window rendered with a stubbed backend (buttons and the `open_r_page` call). Not checked: the real window on Windows/macOS/Linux, or the browser actually opening (`os_open` is the existing function used for the installer and the log folder). Needs a new desktop build (0.5.2). Not committed.

- Same day, owner: the DAM page's start section differed from the other Drosophila assays (they open with a row of view selectors in the left card; DAM had its plot picker in the right card). The picker is now "Plot view" at the top of the left card (`R/app_drosophila.R`; same input id `dr_dam_srplot`). Browser check, no server errors. Not committed.

### 2026-12-17 — Claude Code (desktop app, Sonnet 5.5) — DAM analyses dispersed to their Drosophila sections
- Owner: Plot view on Sleep & circadian (DAM) listed locomotor-activity and other non-sleep views; the ShinyR-DAM analyses should sit under their equivalent Drosophila sections. Now: **Sleep & circadian (DAM)** has sleep (profiles, totals, day/night, bouts, minutes, ratio), actograms and circadian period (+ Plotwise tests); **Locomotion, feeding & behaviour** has a new workflow "Locomotor activity from DAM monitor files (ShinyR-DAM)" with daily activity (LD/DD bars, box, density, by day, day/night, ratio) and activity profiles. Search finds it (`dr:behavior:dam_activity`). `DAM_SR_VIEWS_SLEEP` / `DAM_SR_VIEWS_ACT` in `R/dam_sr_plots.R`.
- Shared state: both pages use one loaded file and one set of settings. The file settings (days, light onset, dead-fly limit, sleep definition, monitor order, conditions, fly table, layout, checks) moved into a "Monitor settings" dialog opened from either page (`R/app_dam.R`; values kept in `cfg` because the dialog's inputs vanish when it closes; "Use" is only reset when the days, onset or dead-fly limit really change, not when the dialog opens). Each page has a one-line summary (files, days, conditions), its own tabs, tables and CSV list. Uploading a monitor file while on the activity workflow keeps you there.
- Tests: view split test added to `test-dam-raw.R`. Browser: Sleep page (18 views, 4 tabs), dialog (rows and fly table), Locomotion workflow (11 views, 2 tabs, same example loaded, tables), no server errors.
- Graph editor coverage (owner asked): 22 of 29 views open in the Graph editor. These 7 do not: actogram (mean/median), individual actograms alive and dead, activity profiles of every day, sleep profiles of every day, individual periodograms; they keep "Adjust the graph". Fixing them needs a new Graph page type (date panels: actogram ribbons and per-day lines) and a per-fly line option. Not started; awaiting the owner.
- Committed: no.
- Same day, owner asked (a) to build the Graph editor versions of the 7 missing plots, (b) for the Sleep & circadian page to have workflows like Locomotion, with the earlier Shaw method back, and (c) the Plot view in the right panel.
  - (b) Sleep & circadian has a workflow choice: "Binned counts: sleep (Shaw 5-min rule) and circadian periodogram" (the original table, editable, column matching, Welch tests; default) and "Sleep & circadian from DAM monitor files (ShinyR-DAM)". A monitor file uploaded here switches to the second workflow; a table uploaded in the second workflow gets a note. The monitor workflow's own Plotwise-tests controls use the ids `dr_dam_period_m`, `dr_dam_pmin_m`, `dr_dam_pmax_m`. Excel export in the monitor workflow now adds the ShinyR-DAM sheets correctly (they were added as one unnamed list element before).
  - (c) "Plot view" moved from the left card to the top of the right card on both pages (Sleep & circadian: `dr_dam_view` / `dr_dam_srplot`; Locomotion workflow: `dr_act_srplot`).
  - (a) New Graph page type "Actogram" (grouped table: Time of day (h) | Group | Counts | Day in column 4; `plot_actogram()` in `R/plots_gallery.R`; options double plot, count cap, one colour; gallery entry, Learn card, example `daily_activity` (synthetic), script export, saved in projects). The mean/median actogram and the individual actograms (alive, dead) use it. Profiles of every day open as trajectories with a shaded band over one continuous time axis; individual periodograms open as an XY line graph with one line per rhythmic fly (colours per fly, not per condition). All 29 views now open in the Graph editor (tests build each one). Differences: individual periodograms are coloured per fly; by-day profiles show a band, the module shows error bars; the Graph page has 62 graphs.
  - Browser: Sleep page both workflows, actogram, individual actograms, by-day sleep profile and individual periodograms opened in the Graph editor, Locomotion plot view; no server errors. Not committed.
- Same day, owner: the example must load only when clicked and nothing should copy the owner's file. Checked: in a fresh session both monitor workflows show only the upload prompt; the example (synthetic) loads only from its button. Fixed a default that mirrored the owner's 2 x 16 layout: the condition rows now start as one condition holding every fly of a loaded file (`R/app_dam.R`). Test added. Not committed.
- Same day, owner: the example still looked like the owner's raw file. Replaced with clearly different made-up data (`dam_example_raws()`, `DAM_EXAMPLE_START` in `R/dam_raw.R`): 30 flies in three conditions of 10 (Control, Short-period, Long-period; channels 31 and 32 empty), 4 LD + 4 DD days from 12 May 2025, light on at 08:00, DD periods 24, 22 and 26 h, one dead fly in each of two conditions. The page shows "Example data (made up, not from an experiment)" once it is loaded, and a one-line description next to the button. Test updated (also checks that no real condition names appear). Not committed.
- Same day, owner: the loaded-example label is now just "Example data" (the made-up description stays next to the button). Not committed.
- Same day, owner: wording is "Synthetic example data" (label) and "synthetic" in the description and notification; no "made up". Server restarted. Not committed.
- Release prep 0.5.2 (owner: "commit and push as 0.5.2"): version bumped in DESCRIPTION, package.json/lock, Cargo.toml/lock, tauri.conf.json; test artefacts (`plotwise_graph.png` written when tests ran exported scripts) removed and the tests now run scripts in a temp folder. Committed and pushed to `origin/main`; no tag, no installers, no release.
- 0.5.2 checks: full suite 332 blocks, 7,080 checks, 0 failures/warnings (9 skips, reference packages not installed); Rust shell tests 4 passed; `R CMD check --as-cran` 0 errors, 0 warnings, 3 notes (new submission + README URLs 404 while private; old HTML Tidy; "unable to verify current time" from this machine). The check also found and I fixed: a test that read `R/` source files (not present in an installed package) and undefined globals in the new DAM code.
- Release 0.5.2 (owner: "build and publish"): installers built locally as for 0.5.1 with `--config '{"bundle":{"createUpdaterArtifacts":true}}'` and the updater key passed by path in `TAURI_SIGNING_PRIVATE_KEY` (empty password):
  - macOS universal: `node scripts/run-tauri.mjs build --target universal-apple-darwin` (fat binary checked with `lipo`);
  - Linux `.deb`, `.rpm`, `.AppImage(.sig)`: Docker image `plotwise-linux-builder:u22` (amd64), source from `git archive HEAD` mounted at `/build`, cache volume `plotwise-linux-cache` at `/cache` (`CARGO_HOME`, `CARGO_TARGET_DIR`, `XDG_CACHE_HOME` under it), key mounted read-only; Docker Desktop had to be started first;
  - Windows: `--runner cargo-xwin --target x86_64-pc-windows-msvc --bundles nsis`; Homebrew `makensis` crashed again (bad_alloc), so `release/nsis/x64/installer.nsi` was compiled with NSIS 3.09 in `ubuntu:24.04` with the project folder and `~/Library/Caches/{plotwise-cargo-target,tauri}` mounted at their own paths (output `nsis-output.exe`, renamed `Plotwise_0.5.2_x64-setup.exe`); signed with `node scripts/run-tauri.mjs signer sign --private-key-path ~/.tauri/plotwise-updater.key --password ""` (the environment variable form fails for `signer sign`);
  - `latest.json` from `tools/make_latest_json.py`; tag `v0.5.2` created by `gh release create --target <full commit hash>` (a short hash is rejected); published as latest with 10 files.
  - Not run on Windows/Linux/macOS machines; not code-signed or notarised; the in-app update check needs the repository to be public. This entry and the snapshot lines are uncommitted.
- CI (owner: "Yes, manual only", 17 Dec 2026): `.github/workflows/build.yml` and `r-compat.yml` now run only by hand (`workflow_dispatch`); the old triggers are written in the comments of each file. Committed and pushed with the 0.5.2 release notes in this file; no tag.

### 2026-12-28 - Claude Code (desktop app, Sonnet 5.5) - UX audit, README rewrite, demo GIFs
- Did: evaluated the app with ui-ux-pro-max and impeccable (single-context, no sub-agents), click-tested every control on Start, Data, Analyze, Graph (all 10 rail sections) and Figure, and measured layout and scroll depth for every section and module at 1360 x 880. Report: `docs/UX_AUDIT_2026-12-28.md` (Design Health 31/40, Audit 13/20). No app code changed.
- Findings to fix (not done): no `<html lang>`/`<main>`/`<h1>` and unlabelled inputs; navbar overflow at 900-1125 px; server errors from the hidden climbing table in the DAM activity workflow (`output$dr_beh_hot`, `dr_beh_hot_match`); clipboard copy has no fallback; Export figure link returns 500 with no panel; module graphs only 284-287 px high and actions far down (Advanced analyses Run at 2.3 screens, enzyme Excel export at 2.5-3 screens); Books & papers page is 15.8 screens.
- README rewritten for the public launch (hook, badges, two demo GIFs, quick start, correctness, citing); the old detail moved to `docs/FEATURES.md`; the false "Windows releases are signed" claim removed. GIFs and stills in `docs/img/` were recorded with Playwright from synthetic built-in examples only.
- Tests: not run (no code changed). Committed: no.
- Next: owner review; then fix the P1 accessibility items and the DAM server errors; suggest GitHub topics, description and a social preview image before going public (owner's action).


### 2026-12-28 - Claude Code (desktop app, Sonnet 5.5) - UX audit fixes (P1 accessibility, DAM errors)
- Fixed: `<html lang="en">` (page_navbar `lang`), `role="main"` on the tab content, brand as the level-1 heading, `aria-label` fallback for unlabelled inputs (all in `inst/www/app.js`); top bar no longer scrolls sideways at 900-1239 px (labels of Project, Quick Jump, Guided hints hidden; `inst/www/styles.css`, `.pw-lbl` in `R/app_ui.R`); larger hint-close and checkbox targets; copy buttons fall back to a selection when the clipboard is denied; Export figure is a disabled button until a panel is pinned (`dl_composer_btn`); `mod_grid()` and `col_match_ui()` ignore a missing table (DAM activity workflow server errors).
- Checked: browser at 900, 1000 and 1100 px (no horizontal scroll), DAM activity workflow (no server errors), Figure page empty state. Full suite 332 blocks, 7,079 passed, 0 failed (started before the final CSS/label edits, which are UI-only).
- Not done: module graph height and action placement, Books & papers length, remaining P2/P3 items in `docs/UX_AUDIT_2026-12-28.md`. Committed: no.
- Updater: endpoint is `releases/latest/download/latest.json`, with a GitHub-API fallback to the release page (`desktop/src-tauri/src/update.rs`, present since 0.1.2). It works for every installed version once the repository is public; verify then with `curl -sL` on that address.
- Release 0.5.3 (owner: "Make the changes and up the release as we are making the repo public"): version bumped everywhere; `R CMD check --as-cran` (run on the internal disk, since exFAT adds `._` files that cause a warning; `COPYFILE_DISABLE=1`) 0 errors, 0 warnings, 3 environmental notes; Rust tests 4 passed. New logo (`docs/img/logo.png`, `logo-icon.png`) and app icons (`tauri icon`, Android/iOS folders removed). Committed and pushed as `4393e71`. Installers built as for 0.5.2 (macOS universal; Linux in Docker; Windows via cargo-xwin, Homebrew makensis crashed, compiled with NSIS 3.09 in `ubuntu:24.04`, then `signer sign`). Published v0.5.3 as latest with 10 files; copies in `/Volumes/ExtremeSSD/plotwise_builds/0.5.3/` and `dist/0.5.3/`. Not run on Windows/Linux/macOS machines; not code-signed or notarised. Making the repo public is the owner's action; after that check `curl -sL https://github.com/mbsai/plotwise/releases/latest/download/latest.json` shows 0.5.3.

### 2026-12-28 - Claude Code (desktop app, Sonnet 5.5) - Credits, exotic-plots demo, drive errors
- Added `docs/CREDITS.md` (adapted code: ShinyR-DAM; Arifin's calculator; tested-against packages; palettes; example data; package licences read from installed DESCRIPTIONs, GPL-2-only: clue, glmnet, rstatix, not bundled) and an Acknowledgements section in the README. Second demo GIF re-recorded: clustered heatmap (grouped columns, Viridis), Sankey, radar, ridgeline, alluvial, actogram, PCA biplot, all from built-in synthetic examples.
- **Drive problem:** the external exFAT drive started returning Input/output errors (`.git/packed-refs`, `docs/IMPLEMENTATION_BRIEF.md`, `docs/PRESENTATION_NOTES.md`, `plotwise_builds/0.5.3`, `dist/0.5.3` unreadable). The work continued in a fresh clone of GitHub at `~/plotwise_safe` (internal disk); the two untracked notes were salvaged with `dd` to `~/plotwise_local_only/` (possibly with zeroed blocks). The release itself is intact on GitHub (v0.5.3). Run Disk Utility First Aid on the drive when idle and compare it with `~/plotwise_safe` before using it again.
- Committed: no (in `~/plotwise_safe`, awaiting the owner).

### 2026-12-28 - Claude Code (desktop app, Sonnet 5.5) - Public launch
- History rewritten (all commits `mbsai.research@gmail.com`, private addresses removed from commits and file contents, tags re-pushed, releases intact); community files (`inst/CITATION`, `CITATION.cff`, `CONTRIBUTING.md`, `SECURITY.md`, `CODE_OF_CONDUCT.md`, issue templates); README: citation as "Mukkirla B. S." (other files still say "Mukkirla B. S."; owner has not decided), install guide for first-launch warnings, Privacy section; old installers before 0.5.0 deleted locally.
- Repository made public at the owner's request. Unauthenticated check: repo, README images, `latest.json` (0.5.3; Windows, macOS x2, Linux with signatures), all four update assets (HTTP 200), API fallback (v0.5.3, 10 assets).
- Not verified: the update prompt in a real installed app; installers on real Windows/macOS/Linux machines.
- Note for the owner: GitHub still resolves pre-rewrite commit hashes until it garbage-collects; ask GitHub Support to purge if wanted.
- Name changed to Mukkirla B. S. (28 Dec 2026): `DESCRIPTION`, `inst/CITATION`, `CITATION.cff`, `man/plotwise-package.Rd`, `docs/EVALUATION_GUIDE.md`, README, and the author name of every commit (history rewritten a second time with `git filter-branch`; tags re-pushed, releases intact; old commit hashes in earlier log entries no longer exist).

### 2026-12-28 - Claude Code (desktop app, Sonnet 5.5) - Project website and tutorials
- Did: static website in `site/` (no build step): home page, tutorials index and six tutorials (install, first analysis, count the right n, edit and export a graph, plan a sample size, compose a figure). Screenshots are from the built-in synthetic examples only (`site/img/`, recorded with Playwright). The Download buttons point at the latest release; `site/site.js` optionally reads the GitHub releases API to show the version and pick the file for the visitor's system (no cookies, nothing sent but the request). `.github/workflows/pages.yml` deploys `site/` to GitHub Pages on changes under `site/` or by hand.
- Checked: all pages at 1360 px and 390 px, no console errors, no sideways scroll, no broken local links.
- Not done: Pages is not enabled (owner: Settings > Pages > Source = GitHub Actions; expected address https://mbsai.github.io/plotwise/); the `og:image` and links assume that address. Tutorials for qPCR, model organisms and DAM files are not written. README does not link the site yet.
- Committed: no.

### 2026-12-29 - Claude Code (desktop app, Sonnet 5.5) - CI test fixes
- Cause of the 17 Dec CI test failures: tests called optional packages (`lmerTest`, `png`) without a guard, and child `Rscript` processes did not see CI's private library. Fixed in `tests/testthat` (`skip_if_not_installed`, `R_LIBS` set in `helper-plotwise.R`); commits `19b5a35` and `95804c8`. Both workflows now use `macos-15-intel` for the macOS test jobs (the owner could not get an Arm runner).
- CI run 52356862369: Ubuntu and Windows tests pass. The macOS jobs were cancelled by GitHub ("job was not acquired by Runner of type hosted even after multiple attempts"), so macOS CI is unverified; the full suite passes locally on macOS (332 blocks, 7,079 checks).
- Committed: this entry is not.

### 2026-12-29 - Claude Code (desktop app, Sonnet 5.5) - Repo metadata and CI, modelled on the owner's slidewren repo
- Compared `mbsai/slidewren` (homepage link, 16 topics, social image, Tests badge, separate Mac tests, "try the installers" workflow, website with examples and tutorial) with Plotwise. Plan in the chat: metadata and CI first, then website upgrades, README, guide.
- Done: repo homepage set to https://mbsai.github.io/plotwise/; description and 12 topics set; `docs/img/social.png` made (owner uploads it in Settings > Social preview; the API cannot); new `tests.yml` (push/PR, Ubuntu + Windows, path-filtered), `tests-mac.yml` (tags and manual), `installers.yml` (manual: installs a release on clean Windows and Ubuntu, checks the installed files and that the installed copy serves the app, then removes it); macOS removed from the `build.yml` test matrix; README gets a Tests badge and a links row.
- Not done: website upgrades, README restructure, `docs/GUIDE.md`; the new workflows are untested until they have run on GitHub.
