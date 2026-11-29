# Study design engine: flexible tables, declared designs, rule-based analysis and graphs

Status: all five phases built (phases 1-2 on 29 Nov 2026, released in 0.4.0; phases 3-5 on 30 Nov
2026). Decisions taken with the owner's go-ahead ("do all the phases"): `lme4` moved to Imports;
`glmmTMB` not used; blocks with 5 or more levels are random effects (labelled Plotwise convention);
the study path runs beside the module analyses.

## 1. The problem

Labs change their assays all the time: they add a genotype, a sex, a diet, a second time point, a
new threshold, a batch of experiments run on another day. Today Plotwise handles this in two
different ways:

- **The Data page** already has a general path. The data assistant (`R/dataset.R`,
  `recommend_dataset()`) asks for the outcome, the predictors, an ID, or time and event. It then
  picks an analysis by rule and builds the right table type. The main grid can insert, remove and
  rename columns (`pwGridColOp`, `grid_rename_col` in `R/app_server.R` and `inst/www/app.js`).
- **The modules** (Drosophila, mouse/rat, zebrafish, qPCR, enzyme kinetics, batch, advanced) use
  fixed templates:
  - every module grid is built by `mod_grid()` (`R/app_modules.R`) with
    `allowColEdit = FALSE`, so columns cannot be added, renamed or removed (12 grids);
  - the Drosophila assays find columns by a short list of exact names (`droso_pick_col()`), so
    a lab's own headers ("Age (days)", "Line", "Vial no.") fail or are silently misread (a
    missing vial column makes every row its own vial);
  - each assay supports one fixed design (for example one pass threshold per climbing row).

Adding a template for each lab's variant does not scale, and the people asking often know *how
they measure* but not *which analysis or graph* fits. The tool should take any reasonable design,
describe it back in plain words, and choose the analysis and graph by explicit, cited rules.

Even the general path cannot describe what lab assays need:

| Missing in the current roles | Example |
|---|---|
| Several levels of units (nesting) | flies within a vial within a group; cells within a mouse |
| The same unit measured again (repeated) | each vial tested at ages 5, 10, 20 days |
| A block or batch | experiment day, cohort, plate, litter |
| An outcome "x out of n" | 18 of 25 flies passed |
| More than two factors | genotype × sex × diet |
| Several related outcomes | passed by 10 s, 20 s and 30 s |
| Covariates beside factors | baseline body weight |

## 2. Goals and non-goals

Goals:
1. Any module or Data page table can be reshaped by the user: add, rename, delete and retype
   columns, add groups and rows, import wide or long.
2. The user declares the study once: what each column is. Plotwise guesses, the user confirms.
3. Plotwise states the design back in plain words, checks it for common mistakes, and chooses
   the analysis and the graph by rules with cited sources.
4. The analysis is reproducible: the model formula is shown and exported in the R script, like
   every registered analysis (`analysis_record()`).
5. Assay templates become presets (starting columns + roles + references) on this one path, not
   separate code paths.

Non-goals (for this design):
- No AI. Guessing roles from names uses fixed word lists and data structure, nothing learned.
- No automatic model selection by p values (no stepwise choice of random effects or factors).
- Not a general formula interface for experts; experts can edit the exported R script.
- Assay-specific calculations stay where they are (section 7).

## 3. The study description (data model)

One object, stored with the table (`tbl$study`) and in `.plotwise` projects:

```r
study <- list(
  outcomes  = list(list(col = "Passed", kind = "x_of_n", total = "Total")),  # one or more
  factors   = list(list(col = "Genotype", main = TRUE, ref = "Control"),
                   list(col = "Sex")),
  units     = list(list(col = "Vial", name = "vial"),          # outermost unit first
                   list(col = "Fly",  name = "fly")),          # optional deeper levels
  repeated  = list(col = "Age_days", kind = "numeric"),        # NULL if none
  blocks    = list(list(col = "Experiment_day", how = "random")),
  covariates = character(),
  declared  = TRUE)
```

Outcome kinds and what they mean:

| Kind | Meaning | Default model family |
|---|---|---|
| `number` | continuous measurement | Gaussian (linear / mixed) |
| `count` | whole-number count of events | Poisson, negative binomial if overdispersed |
| `binary` | yes/no per unit | binomial |
| `x_of_n` | successes out of a total column | binomial with the totals |
| `ordinal` | score or ordered category | proportional odds |
| `time_event` | time + event/censoring columns | Kaplan-Meier, Cox |
| `time_to_threshold` | counts at several times (cumulative) | converted to time-to-event per unit, or summary per unit |

The existing table types become special cases: a Column table is one factor, one number outcome,
one value per unit; a Nested table is one factor and a two-level unit; a Grouped table is two
factors; and so on. Existing analyses and their records stay unchanged.

## 4. Declaring the study (interface)

A "Describe your study" panel, shown on the Data page after import and in every module:

1. **Guess.** Roles are pre-filled from column names (word lists such as vial/cage/mouse/plate
   → unit; age/day/time/week/session → repeated; batch/run/experiment/plate/litter → block;
   passed/climbed/alive/dead + total/n → x out of n) and from data structure, extending
   `detect_column()` and `id_structure()`:
   - a unit column whose values each sit in one group → nested;
   - a unit column whose values appear at several values of another column → repeated;
   - a column with the same values in every group → possible block.
2. **Confirm.** One row per column with a role dropdown (Outcome, Total for outcome, Factor,
   Unit, Sub-unit, Repeated over, Block, Covariate, Ignore). Guesses are marked as guesses.
3. **Read back.** A plain-words summary and a small diagram, for example: *"Outcome: flies that
   passed, out of the flies tested. 2 genotypes × 2 sexes. 3 vials per combination (12 vials).
   Each vial was tested at 6 ages. Flies are counted, not measured one by one. Experiments ran on
   2 days."*
4. **Design checks** (traffic lights, like the advisor's checks):
   - fewer than 3 units per group (existing `NESTED_MIN_UNITS` convention);
   - a factor confounded with a block or unit (all mutant vials tested on one day);
   - a unit that appears in more than one group when it should not (labelling error);
   - sub-samples counted as units (technical vs biological replicates; Lazic 2010, Lazic et al.
     2018);
   - too many factors and interactions for the number of units (rule of thumb, labelled as a
     Plotwise convention);
   - unbalanced or missing cells (shown as a table of units per combination);
   - several outcomes: multiplicity will be corrected.

**Built 29 Nov 2026 (phase 2).** Engine `R/study.R`, panel `R/app_study.R`:
- `guess_study()` guesses each column's role from names and structure; `guess_study_tbl()` first
  uses what a Plotwise layout already says (Nested: Group, Unit, Value; Grouped; Survival; Dataset
  roles). Unit labels that restart in each group (V1-V3 in Control and again in Mutant) are
  detected (`guess_unit_restart()`: only when every factor that changes within a label is
  group-like, e.g. genotype, line, sex; the user can say it is a crossover instead).
- Stored as `tbl$study` (role table, unit and sub-unit names, `unit_restart`), saved in
  `.plotwise` projects.
- `study_structure()`, `describe_study()` (plain words), `study_levels()` (the diagram) and
  `study_checks()`: outcome present; x out of n within 0..n (binomial model, Warton & Hui 2011);
  several outcomes (Holm); no unit chosen; units per group (< 3 bad, < 5 warn); labels that change
  within only some units; missing factor combinations; unbalanced groups; batch confounded with a
  factor; incomplete repeated measures. The planned "too many factors for the units" check was
  left out: it duplicated "units per group" and needed an invented threshold.
- Data page: "Describe your study" button (Dataset, Nested, Grouped, Survival, Multivariable
  tables), a dialog with one role per column and the live read-back, diagram and checks, and a
  "Your study" summary in the sidebar once saved. Nothing is analysed differently yet (phase 3).
- Tests: `tests/testthat/test-study.R` (lab layouts, restarted labels, nested cells, survival,
  wide data; each check on a simulated design; project round-trip; Plotwise layouts).

## 5. Choosing the analysis (rules)

Rules are a table in code (like `TESTS` and `recommend_dataset()`), each with a reason and a
source. The first matching rule wins; the reasons and the rule trail go into the record.

| Design | Analysis | Why |
|---|---|---|
| One value per unit, 1 factor | existing advisor (t test, Welch ANOVA, rank tests) | unchanged |
| Sub-samples within units | one value per unit by default; mixed model with the unit as random effect as the alternative | Lazic 2010; Aarts et al. 2014 |
| 2+ factors, independent units | linear model with interactions; `emmeans` contrasts | standard factorial analysis |
| Repeated over time within units | mixed model with a random intercept per unit; summary measure per unit (mean, slope, area under the curve) offered as the simpler alternative | Matthews et al. 1990 |
| Blocks | block as a random effect (5+ levels) or fixed effect (fewer), a Plotwise convention to be labelled | Bolker et al. 2009 |
| `x_of_n` outcome | binomial GLM on the counts, or GLMM with the unit as random effect; not ANOVA on percentages | Warton & Hui 2011 |
| Counts | Poisson; negative binomial when overdispersed (existing check) | existing rule |
| Time-to-event | Kaplan-Meier, log-rank, Cox; clustered by unit when units contain several individuals | existing survival code |
| Several outcomes | each analysed, p values adjusted (Holm), one family per study | existing Holm reference |

The engine builds the model formula from the roles, for example
`cbind(Passed, Total - Passed) ~ Genotype * Sex * Age + (1 | Vial) + (1 | Experiment_day)`, shows
it, and exports it in the R script. It never searches over formulas.

Model fitting:
- Gaussian mixed models: `nlme` (already in Imports and used by `run_mixed()`), or `lme4`.
- Binomial and count mixed models: `lme4::glmer` / `glmer.nb` (`lme4` is GPL (>= 2) and already
  in Suggests; it would move to Imports). `glmmTMB` (AGPL-3) is an alternative for zero-inflated
  or beta models; its licence needs the owner's decision.
- Contrasts and adjusted pairwise comparisons: `emmeans` (already in Imports).
- Checks per model: residuals (Gaussian), overdispersion (counts, binomial), singular fits,
  convergence warnings shown in plain words, never hidden.

**Built 30 Nov 2026 (phase 3).** `R/study_analysis.R`: `study_model_spec()` (rules -> family,
engine, terms, reasons, references), `study_fit()` (lm, nlme::lme, lme4::lmer/glmer/glmer.nb,
glm, MASS::glm.nb, quasi-binomial, MASS::polr, survival::coxph), `study_tests()` (Type III,
sum-to-zero contrasts), `study_contrasts()` (emmeans, Tukey), `study_checks_model()`,
`study_analyse()` (all outcomes, Holm across outcomes), `study_methods()`, `study_script()`
(standalone R script), `study_record()`. Conventions (labelled in the output): repeated variable
with up to 6 values as categories, otherwise a linear trend; blocks with 5+ levels random;
overdispersion above 1.5 switches Poisson to negative binomial and binomial to quasi-binomial;
interactions among the first 3 design factors; when a factor combination is empty the model keeps
main effects only. An ordinal outcome with several rows per unit is refused with an explanation.
Interface: "Analyse this design" (sidebar summary) and "Save and analyse" (dialog) open the
results: model and formula, reasons, tests, estimated means and Tukey comparisons, checks, graph,
methods, R script, Excel. Tested against direct fits (`oneway.test`, `nlme::lme`, `lme4::glmer` +
`car::Anova`, `MASS::glm.nb`, `survival::coxph`, `emmeans`) and by re-running the exported script
(`tests/testthat/test-study-analysis.R`).

**Built 30 Nov 2026 (phase 4).** `R/study_plot.R`: `study_plot()` applies the graph rules below
(units as points, sub-samples averaged, lines per unit over time, model means with 95% CI,
proportions for x-out-of-n, panels for extra factors); `study_plot_km()` for time to event.
Export, pin to figure.

## 6. Choosing the graph (rules)

From the same description:
- **x-axis:** the repeated variable if there is one, otherwise the main factor.
- **Colour:** the second factor. **Panels:** the third factor. A fourth factor → ask the user to
  pick which factors to show together.
- **Points are units**, not sub-samples. With sub-samples, a SuperPlot (sub-samples faint, unit
  means bold; Lord et al. 2020, already implemented).
- **Repeated measures:** thin lines join each unit over time; group means with error bars on top.
- **`x_of_n`:** proportions per unit with binomial confidence intervals for the group.
- **Time-to-event:** Kaplan-Meier curves (existing).
- Error bars default to the model's confidence intervals, labelled as such.

The result is a normal Plotwise graph spec, so all existing graph editing, export and the figure
composer work on it.

## 7. Flexible tables, and what modules keep

Phase 1 (independent of the rest). **Built 29 Nov 2026**, for every module, not only Drosophila:
- Right-click menu on every module table (`mod_col_menu()`, `mod_grid_edit()` in
  `R/app_modules.R`): rename, insert left/right, remove, and "Stack columns into rows" (a dialog
  around `reshape_to_long()` with a preview). Wired into Drosophila (7 tables), Model organisms and
  Advanced analyses (`adv_module_server()`), enzyme kinetics (4 tables), batch correction and
  propensity matching. qPCR keeps its fixed well table (a standardised import format).
- Column matching, one mechanism for every module (`R/col_match.R`):
  - `pick_col()` is the shared way analyses find a column by name (Drosophila's `droso_pick_col()`
    is the same; enzyme kinetics now uses it instead of its own name lists).
  - `assay_schema()` reads which columns an analysis needs from its own code: every `pick_col()`
    call is a role found by name, every `*_col = 1` argument is a role found by position, and
    package helpers that receive the same table are read too. No lists are kept by hand.
  - `guess_col_map()` / `guess_one()` match the lab's headers (any case; units and punctuation
    ignored; starts with / contains; lab synonyms such as Line/Strain -> Group, Flies tested ->
    Total, Mouse/Animal no. -> ID, status/death -> Event, clutch/dish/cage -> Replicate).
    Position roles keep the column at that position when no name fits.
  - `apply_col_map()` renames the chosen column in place (so analyses that use "all other numeric
    columns", e.g. kinetics replicates, do not count it twice), moves position roles to where the
    analysis looks, and hides look-alike columns.
  - Panels (`col_match_server()`, `col_match_ui()` in `R/app_modules.R`): all 18 Drosophila assays
    and all 6 enzyme-kinetics analyses (protein assay, progress curves, kinetics, Tm, Arrhenius,
    Debye). Model organisms and Advanced analyses already had a drop-down per column; on the user's
    own data (file, Data-page table, or after switching method) these are now pre-filled by
    `guess_roles()` from the role labels (75 of 105 roles recovered on the built-in examples; the
    rest are outcomes with study-specific names). Batch correction and propensity matching have
    their own column choices; qPCR reads instrument exports by format.
- Groups from several columns: Group accepts several columns (Genotype and Sex → "Mutant /
  Female"), in the Drosophila assays and in every registry method with a Group role (Model
  organisms, Advanced analyses; `combine_group_role()` in `run_adv()`). The methods text says
  that groups are combinations of the chosen columns.
- Tests: `tests/testthat/test-col-match.R` (lab headers give the same results as template
  headers; examples unchanged; user choice beats look-alikes; combined groups).

Originally planned:
- `mod_grid()` gets the Data page column menu (insert left/right, remove, double-click rename)
  and a type switch per column. Columns an analysis currently needs are marked; removing one
  asks for confirmation.
- Drosophila assays get a "Match your columns" panel (pre-filled from a much longer synonym list,
  editable), the same pattern the organism workspaces already use (`adv_cols_for()` roles).
- Wide data (one column per day or threshold) can be stacked with `reshape_to_long()`, with the
  existing before/after integrity checks (`transform_check()`).

Modules then split into two kinds of step:
- **Derive steps** stay specialised: reading TriKinetics DAM files and sleep bouts, periodograms,
  qPCR efficiency and ΔCq, kinetics fits, A50/LC50 curves, ComBat. Each produces a tidy table
  (one row per unit and condition) that feeds the general path.
- **Presets** replace fixed templates: starting columns, pre-set roles, outcome kind, suggested
  graph and the assay's references. A preset is a starting point; the user can add any factor or
  column and the general rules take over.

**Built 30 Nov 2026 (phase 5).** Each Drosophila "Match your columns" panel and each organism
workspace has "Analyse with your study design": the table (after the user's column matching)
opens on the Data page as a Dataset table with its study description pre-filled by
`guess_study()` (`session$userData$pw_open_study()` in `R/app_study.R`). The assay pages keep
their own analyses; the study path is for designs they do not cover (extra factors, batches,
repeated ages). Assay-specific derived measures (DAM sleep, periodograms, A50, kinetics) stay in
the modules.

## 8. Phases, tests and size

| Phase | Content | Tested against |
|---|---|---|
| 1 | Editable module tables; Drosophila column matching; wide→long in modules | testServer + browser |
| 2 | Study description object; role guessing; read-back summary and diagram; design checks | unit tests on simulated designs (nested, crossed, confounded, unbalanced) |
| 3 | Rule table; formula builder; model runner (LM, LMM, GLM, GLMM, counts, survival with clusters); `emmeans` contrasts; R-script export | `lm`, `nlme`, `lme4`, `emmeans`; scripts re-run and match exactly, as in `test-record.R` |
| 4 | Graph rules from the study | snapshot tests of specs; browser |
| 5 | Convert module templates to presets; derive steps feed the general path | existing module tests keep passing |

Phases 1 and 2 are useful on their own. Phase 3 is the largest piece of work and the main
scientific contribution: one set of rules for any declared design, rather than a list of
supported assays.

## 9. Decisions for the owner

1. Move `lme4` from Suggests to Imports (needed for binomial and count mixed models)?
2. Allow `glmmTMB` (AGPL-3) as an optional package for zero-inflated and beta outcomes, or leave
   these out?
3. Random versus fixed block effects: adopt "5 or more levels → random" as a labelled Plotwise
   convention, or always ask?
4. Should the general path replace the module analyses (with the module computing only derived
   measures), or run beside them at first?
5. Start with phase 1 now (small, independent), and phases 2–3 after the package and paper work?

## 10. References

Checked on Crossref on 29 Nov 2026 unless marked as already in `R/references.R`.

- Aarts E, Verhage M, Veenvliet JV, Dolan CV, van der Sluis S (2014). A solution to dependency:
  using multilevel analysis to accommodate nested data. *Nature Neuroscience* 17, 491-496.
  (in `R/references.R`: `aarts2014`)
- Bates D, Mächler M, Bolker B, Walker S (2015). Fitting linear mixed-effects models using lme4.
  *Journal of Statistical Software* 67(1). doi:10.18637/jss.v067.i01 (in `R/references.R`:
  `bates2015`)
- Bolker BM, Brooks ME, Clark CJ, Geange SW, et al. (2009). Generalized linear mixed models: a
  practical guide for ecology and evolution. *Trends in Ecology & Evolution* 24(3), 127-135.
  doi:10.1016/j.tree.2008.10.008
- Brooks ME, Kristensen K, van Benthem KJ, Magnusson A, et al. (2017). glmmTMB balances speed and
  flexibility among packages for zero-inflated generalized linear mixed modeling. *The R Journal*
  9(2), 378 (first page). doi:10.32614/RJ-2017-066
- Lazic SE (2010). The problem of pseudoreplication in neuroscientific studies: is it affecting
  your analysis? *BMC Neuroscience* 11, 5. (in `R/references.R`: `lazic2010`)
- Lazic SE, Clarke-Williams CJ, Munafò MR (2018). What exactly is 'N' in cell culture and animal
  experiments? *PLOS Biology* 16(4), e2005282. doi:10.1371/journal.pbio.2005282
- Lenth RV. emmeans: Estimated Marginal Means, aka Least-Squares Means. R package (version 2.0.5
  on CRAN, 29 Nov 2026). (in `R/references.R`: `emmeans`)
- Lord SJ, Velle KB, Mullins RD, Fritz-Laylin LK (2020). SuperPlots: communicating
  reproducibility and variability in cell biology. *Journal of Cell Biology* 219(6), e202001064.
  doi:10.1083/jcb.202001064
- Matthews JN, Altman DG, Campbell MJ, Royston P (1990). Analysis of serial measurements in
  medical research. *BMJ* 300(6719), 230-235. doi:10.1136/bmj.300.6719.230
- Warton DI, Hui FKC (2011). The arcsine is asinine: the analysis of proportions in ecology.
  *Ecology* 92(1), 3-10. doi:10.1890/10-0340.1

Package licences checked on CRAN (29 Nov 2026): `lme4` 2.1-0 GPL (>= 2); `glmmTMB` 1.1.15.2
AGPL-3; `emmeans` 2.0.5 GPL-2 | GPL-3.
